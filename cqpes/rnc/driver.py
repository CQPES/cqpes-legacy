"""Generic RNC-LM outer loop over an abstract residual map (M2).

This is the *algorithm* with no data, no epochs, no logging and no checkpointing
-- exactly what the classical benchmarks need.  ``trainer`` (M3) will wrap it
with batching, metrics and workspace I/O by handing it closures built from
``spec`` + data.

Method (paper Secs. 2.1, 4.2, 4.4), per outer iteration:

1. ``r = residual_fn(theta)``, ``J = dr/dtheta``; ``G = J^T J / M + lam D``;
2. ``c_1..c_K`` from the RNC recursion, reusing one Cholesky factorization;
3. split the step length from the geometry: try ``t = 1``, and on rejection
   shorten ``t`` along the *same* curve (controller Eq. 36-38), only raising
   ``lam`` and rebuilding the curve when the curve is exhausted (Eq. 40).

The objective is ``0.5 * scale * sum(r^2)`` -- with the default ``scale = 1/M``
that is ``1/2 mean(r^2)``, and with ``scale = 1`` it is the paper's
``C = 1/2 ||r||^2``.  ``loss`` and ``loss_tol`` use the same convention, so the
trust ratio ``rho = dC/dm`` is dimensionally consistent (mismatching the two
makes rho off by a factor M and the strict gate rejects everything).

``sigma = c_1^T G c_1`` and ``u_dd = c_1^T D c_1`` feed Eq. 34.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from math import factorial
from typing import Callable, List, Optional, Sequence, Union

from cqpes._env import _setup_jax

# jax_enable_x64 must be set before the first array exists
_setup_jax()

import jax  # noqa: E402
import jax.numpy as jnp

from . import geometry as G
from .controller import Controller, ControllerConfig

__all__ = [
    "MinimizeConfig",
    "History",
    "StepResult",
    "curve_point",
    "step",
    "minimize",
]

#: ``residual_fn(flat) -> (M,)``
ResidualFn = Callable[[jax.Array], jax.Array]
#: ``taylor_fn(flat, c_list) -> (R_0, (R_1, ..., R_n))``
TaylorFn = Callable[[jax.Array, Sequence[jax.Array]], tuple]
#: ``assemble(flat) -> (JJ, rhs, r)``, already scaled
Assembler = Callable[[jax.Array], tuple]


@dataclass(frozen=True)
class MinimizeConfig:
    """Settings of the outer loop (no data-dependent knobs)."""

    order: int = 2
    lam0: float = 1e-3
    controller: ControllerConfig = field(default_factory=ControllerConfig)
    fletcher: bool = False
    adaptive_scaling: bool = True  # lam is measured in units of max(diag J^T J)
    #: batch chunk size for accumulating J^T J.  The driver cannot slice an
    #: opaque ``residual_fn``, so this only takes effect when the caller passes
    #: an ``assemble`` callback (``Trainer`` does); otherwise it is an error.
    gn_chunk: Optional[int] = None
    #: compile the heavy part of an epoch (assembly, coefficients, trial loss)
    #: with ``jax.jit``.  Only ``Trainer`` implements it (the generic driver's
    #: Python control flow cannot be traced).  The jitted epoch takes the same
    #: *decisions* as the eager one (``sigma``, ``loss_t``, ``lam_scale``, the
    #: stopping criteria) but is not bit-identical over many iterations: the
    #: reduction order differs by ~1e-7 relative, which can flip a trust ratio
    #: sitting on a threshold and hence the ``lambda`` branch.  Use ``False``
    #: for bit-reproducible trajectories.
    jit: bool = False
    #: staged donated-buffer compiled execution for large parameter counts
    #: (``"auto"`` | ``True`` | ``False``).  Only ``Trainer`` implements it
    #: when ``jit=True`` and ``solve_kind="normal"``.
    low_memory: Union[bool, str] = "auto"
    scale: Optional[float] = None  # None -> 1/M (objective 1/2 mean(r^2))
    alpha_n: Optional[Sequence[float]] = None
    max_iter: int = 200
    loss_tol: Optional[float] = None  # stop when the loss drops below this
    rhs_tol: Optional[float] = None  # stop when ||J^T r / M|| < rhs_tol

    def __post_init__(self) -> None:
        if self.order < 1:
            raise ValueError(f"order must be >= 1, got {self.order}")
        if self.lam0 < 0.0:
            raise ValueError("lam0 must be non-negative")

        if self.gn_chunk is not None and int(self.gn_chunk) < 1:
            raise ValueError("gn_chunk must be a positive integer or None")
        if isinstance(self.low_memory, bool):
            pass
        elif isinstance(self.low_memory, str) and self.low_memory.strip().lower() == "auto":
            object.__setattr__(self, "low_memory", "auto")
        else:
            raise ValueError(
                f"low_memory must be 'auto', True, or False, got {self.low_memory!r}"
            )


@dataclass(frozen=True)
class StepResult:
    """One outer iteration of RNC-LM, with everything a logger needs."""

    flat: jax.Array
    r: jax.Array
    lam: float
    loss: float
    loss0: float = 0.0
    accepted: bool = False
    exhausted: bool = False
    t_acc: float = 0.0
    c_norm: tuple = ()
    gated: tuple = ()
    sigma: float = 0.0
    trials: int = 0
    stop: Optional[str] = None


@dataclass
class History:
    """Per-iteration record of a run."""

    iterations: int = 0
    loss: List[float] = field(default_factory=list)
    lam: List[float] = field(default_factory=list)
    t_acc: List[float] = field(default_factory=list)
    c_norm: List[List[float]] = field(default_factory=list)
    gated: List[tuple] = field(default_factory=list)
    trials: List[int] = field(default_factory=list)
    stopped: str = "max_iter"
    flat: Optional[jax.Array] = None  # accepted parameters at the end
    r: Optional[jax.Array] = None  # residual at the end
    lam_end: float = 0.0

    @property
    def final_loss(self) -> float:
        return self.loss[-1] if self.loss else float("nan")


def curve_point(
    flat: jax.Array,
    c_list: Sequence[jax.Array],
    t: float,
) -> jax.Array:
    """``theta(t) = theta + sum_q t^q / q! c_q``."""
    point = flat

    for q, c in enumerate(c_list, start=1):
        point = point + t**q / factorial(q) * c

    return point


def step(
    residual_fn: ResidualFn,
    taylor_fn: TaylorFn,
    flat: jax.Array,
    lam: float,
    cfg: MinimizeConfig,
    controller: Optional[Controller] = None,
    r: Optional[jax.Array] = None,
    scale: Optional[float] = None,
    assemble: Optional[Assembler] = None,
    free: Optional[jax.Array] = None,
) -> StepResult:
    """One outer iteration: normal equations -> coefficients -> curve search.

    ``lam`` is the incoming damping factor; the returned one is what the next
    step should use.  Pass ``r`` to reuse the residual of the current point
    (it is recomputed otherwise); ``scale`` must match the value used when
    ``r`` was produced.
    """
    controller = controller or Controller(cfg.controller)
    flat = jnp.reshape(jnp.asarray(flat), (-1,))
    r = jnp.reshape(residual_fn(flat), (-1,)) if r is None else jnp.reshape(r, (-1,))
    if scale is None:
        scale = (1.0 / float(r.shape[0])) if cfg.scale is None else float(cfg.scale)

    # ---- 1. normal equations at the current point ---------------------- #
    J: Optional[jax.Array] = None

    if assemble is None:
        if cfg.gn_chunk is not None:
            raise ValueError(
                "gn_chunk needs an `assemble` callback (the driver cannot slice "
                "an opaque residual_fn); pass one, e.g. Trainer.assemble."
            )

        J = jax.jacrev(residual_fn)(flat)
        JJ, rhs = G.normal_equations(J, r, scale)
    else:
        JJ, rhs, r, J = assemble(flat)

    loss0 = 0.5 * scale * float(jnp.sum(jnp.square(r)))

    if cfg.loss_tol is not None and loss0 < cfg.loss_tol:
        return StepResult(
            flat=flat, r=r, lam=lam, loss=loss0, loss0=loss0, stop="loss_tol"
        )

    if cfg.rhs_tol is not None and float(jnp.linalg.norm(rhs)) < cfg.rhs_tol:
        return StepResult(
            flat=flat, r=r, lam=lam, loss=loss0, loss0=loss0, stop="rhs_tol"
        )

    # ---- 2. curve coefficients (one factorization) --------------------- #
    # `free` restricts the unknowns (frozen transfer-learning trunk): the curve
    # is built in the full space, but only those coordinates are solved for.
    rhs_solve, JJ_solve, J_solve = rhs, JJ, J

    if free is not None:
        rhs_solve = jnp.reshape(rhs, (-1,))[free]
        JJ_solve = JJ[jnp.ix_(free, free)]
        J_solve = None if J is None else J[:, free]

    # Avoid materializing a dense (P, P) diagonal/identity matrix D:
    # u_dd = c_1^T D c_1 only needs the 1D diagonal (or ||c_1||^2 when D = I).
    d_diag = jnp.diag(JJ_solve) if cfg.fletcher else None
    # lambda is dimensionless when adaptively scaled: the regularizer is
    # `lam * max(diag(J^T J)) * D`, which keeps the damping meaningful for
    # residuals of any magnitude (MGH10's y ~ 1e4, Rosenbrock's ~ 1e6).
    lam_scale = float(jnp.max(jnp.diag(JJ_solve))) if cfg.adaptive_scaling else 1.0
    lam_eff = lam * lam_scale

    # N x N directly, or Woodbury (minimum-norm) when J has fewer rows than
    # columns -- the underdetermined case, where the plain Tikhonov solve would
    # silently disagree with classic LM.
    if J_solve is None and r.shape[0] < JJ_solve.shape[0]:
        raise ValueError(
            "underdetermined system with a chunked assembly: the Woodbury "
            "branch needs J.  Increase gn_chunk (or chunk_size=None)."
        )

    damped_factor = G.factor_damped(
        JJ_solve, lam_eff, J=J_solve, scale=scale, fletcher=cfg.fletcher
    )

    res = G.rnc_coefficients(
        taylor_fn,
        flat,
        rhs_solve,
        K=cfg.order,
        chol=damped_factor,
        scale=scale,
        alpha_n=cfg.alpha_n,
        free=free,
    )
    cs = res.c

    # A singular reduced system (e.g. rank-deficient free subspace at lambda=0)
    # gives non-finite coefficients; treat it like a failed factorization:
    # raise the damping and rebuild the direction (classic LM does the same).
    if not bool(jnp.all(jnp.isfinite(cs[0]))):
        lam_next = controller.increase(lam)

        return StepResult(
            flat=flat,
            r=r,
            lam=lam_next,
            loss=loss0,
            loss0=loss0,
            accepted=False,
            exhausted=True,
            t_acc=0.0,
            stop="lam_max" if lam_next >= controller.cfg.lam_max else None,
        )

    c1_free = res.c_free[0] if res.c_free else cs[0]

    # c_1 solves G c_1 = -rhs, so sigma = c_1^T G c_1 = -(c_1 . rhs): this holds
    # for both branches, and avoids materializing G in the augmented one.
    sigma = float(-(c1_free @ rhs_solve))
    u_dd = float(
        jnp.sum(d_diag * jnp.square(c1_free))
        if d_diag is not None
        else jnp.dot(c1_free, c1_free)
    )
    c_norm = tuple(float(jnp.linalg.norm(c)) for c in res.c_free or cs)

    # ---- 3. curve-length search along the fixed curve ------------------ #
    t = 1.0

    if cfg.controller.t_guess == "quadratic" and cfg.order >= 1:
        # R_1, R_2 of the curve (theta, c_1[, c_2]) -- one cheap Taylor pass.
        # R_1 = J c_1 and R_2 = J c_2 + (H r)[c_1, c_1] only depend on c_1, c_2,
        # so this is exact for the curve we are about to travel.
        r0g, series_g = taylor_fn(flat, cs[:2] if len(cs) >= 2 else cs)
        if len(series_g) >= 2:
            phi1 = float(r0g @ series_g[0])
            phi2 = float(series_g[0] @ series_g[0] + r0g @ series_g[1])
            t = controller.guess(phi1, phi2)

    retries = 0
    trials = 0

    while True:
        point = curve_point(flat, cs, t)
        r_t = jnp.reshape(residual_fn(point), (-1,))
        loss_t = 0.5 * scale * float(jnp.sum(jnp.square(r_t)))
        trials += 1
        decision = controller.trial(
            loss0, loss_t, sigma, lam, t, retries, u_dd, lam_scale
        )

        if decision.accept:
            lam_next = (
                float(decision.lam_next) if decision.lam_next is not None else lam
            )

            return StepResult(
                flat=point,
                r=r_t,
                lam=lam_next,
                loss=loss_t,
                loss0=loss0,
                accepted=True,
                exhausted=False,
                t_acc=t,
                c_norm=c_norm,
                gated=res.gated,
                sigma=sigma,
                trials=trials,
            )

        if decision.exhausted:
            lam_next = controller.increase(lam)

            return StepResult(
                flat=flat,
                r=r,
                lam=lam_next,
                loss=loss0,
                loss0=loss0,
                exhausted=True,
                t_acc=0.0,
                c_norm=c_norm,
                gated=res.gated,
                sigma=sigma,
                trials=trials,
                stop="lam_max" if lam_next >= controller.cfg.lam_max else None,
            )

        t = float(decision.t_next) if decision.t_next is not None else t
        retries += 1


def minimize(
    residual_fn: ResidualFn,
    taylor_fn: TaylorFn,
    flat0: jax.Array,
    cfg: MinimizeConfig = MinimizeConfig(),
    assemble: Optional[Assembler] = None,
    free: Optional[jax.Array] = None,
) -> History:
    """Run RNC-LM on an abstract residual map."""
    controller = Controller(cfg.controller)
    hist = History()

    flat = jnp.reshape(jnp.asarray(flat0), (-1,))
    r = jnp.reshape(residual_fn(flat), (-1,))
    lam = float(cfg.lam0)
    M = float(r.shape[0])
    scale = (1.0 / M) if cfg.scale is None else float(cfg.scale)

    hist.lam.append(lam)

    for _ in range(cfg.max_iter):
        result = step(
            residual_fn,
            taylor_fn,
            flat,
            lam,
            cfg,
            controller=controller,
            r=r,
            scale=scale,
            assemble=assemble,
            free=free,
        )

        # `loss` in the history is the loss *at the current point*, i.e. the
        # value the step started from (the same convention as before `step`
        # was factored out).
        hist.loss.append(result.loss0)

        if result.stop in ("loss_tol", "rhs_tol"):
            hist.stopped = result.stop
            break

        flat, r, lam = result.flat, result.r, result.lam
        hist.t_acc.append(result.t_acc)
        hist.c_norm.append(list(result.c_norm))
        hist.gated.append(result.gated)
        hist.trials.append(result.trials)
        hist.iterations += 1
        hist.lam.append(lam)

        if result.stop is not None:
            hist.stopped = result.stop
            break

        if not result.accepted and lam >= controller.cfg.lam_max:
            hist.stopped = "lam_max"
            break

    hist.flat = flat
    hist.r = r
    hist.lam_end = lam

    return hist
