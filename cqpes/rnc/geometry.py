"""Geometry of the RNC-LM step: normal equations and the coefficient recursion (M1).

This module is deliberately *model agnostic*.  It knows two things:

* how to form the damped normal equations of a nonlinear least-squares problem
  from a residual vector ``r`` and its Jacobian ``J`` -- ``G = J^T J / M + lam*D``;
* how to run the RNC recursion (arXiv:2607.07623, Eqs. 17-19) given a
  ``taylor_fn`` that returns the Taylor coefficients ``R_0 .. R_n`` of the
  residual along the curve.

The model enters only through two callables, which keeps this layer unit-testable
against analytic problems (generalized Rosenbrock) and lets the trainer swap in
``functional.residual`` / ``functional.taylor_residuals`` without touching the
numerics.

Conventions
-----------
``flat`` is the flat parameter vector (``spec.to_flat``).  ``scale`` multiplies
the Gauss-Newton matrix and every right-hand side uniformly, so the recursion is
unaffected while ``lam`` keeps a scale-free meaning.  The natural choice is
``scale = 1 / len(r)``, i.e. the objective ``1/2 * mean(r^2)``; ``assemble`` uses
that by default.

All functions are pure and ``jax.jit``-able; no mutable state, no framework
objects.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from math import comb, factorial
from typing import Callable, List, Optional, Sequence, Tuple

from cqpes._env import _setup_jax

# the cap-table convention is documented in one place; this module enforces it
from .config import CAP_INDEX_NOTE

# jax_enable_x64 must be set before the first array exists
_setup_jax()

import jax  # noqa: E402
import jax.numpy as jnp

__all__ = [
    "DampedFactor",
    "NormalEquations",
    "RNCCoefficients",
    "factor_damped",
    "solve_damped",
    "normal_equations",
    "assemble",
    "damped_matrix",
    "factor",
    "solve",
    "defect",
    "rnc_coefficients",
]

#: ``residual_fn(flat) -> (M,)``
ResidualFn = Callable[[jax.Array], jax.Array]
#: ``taylor_fn(flat, c_list) -> (R_0, (R_1, ..., R_n))`` with ``n = len(c_list) + 1``
TaylorFn = Callable[
    [jax.Array, Sequence[jax.Array]],
    Tuple[jax.Array, Tuple[jax.Array, ...]],
]


@dataclass(frozen=True)
class NormalEquations:
    """Gauss-Newton data at the current point (already scaled)."""

    JJ: jax.Array  # (N, N)
    rhs: jax.Array  # (N,)
    r: jax.Array  # (M,) weighted residual at the base point
    loss: jax.Array  # 0.5 * mean(r^2)
    scale: float = 1.0
    J: Optional[jax.Array] = None  # (M, N); None when the batch was chunked


@dataclass(frozen=True)
class DampedFactor:
    """Factorization of the damped metric, either N x N or via Woodbury.

    For ``N <= M`` the damped normal matrix ``G = scale * J^T J + lam * I`` is
    factored directly (``kind="normal"``).  For ``N > M`` that matrix is only
    made invertible by the damping (a Tikhonov solution), which is *not* the
    step classic LM takes; the Woodbury identity gives the minimum-norm step
    from an ``M x M`` factorization instead (``kind="augmented"``)::

        G^-1 b = 1/lam * (b - J^T ((lam/scale) I + J J^T)^-1 (J b))

    ``D = I`` only: Fletcher scaling would break the identity.
    """

    kind: str
    L: jax.Array
    lam_eff: float = 0.0
    scale: float = 1.0
    J: Optional[jax.Array] = None


@dataclass(frozen=True)
class RNCCoefficients:
    """Result of the RNC recursion for one damped direction."""

    c: List[jax.Array]  # [c_1, ..., c_K], full-length (zeros at frozen params)
    b: List[jax.Array] = field(default_factory=list)  # [b_2, ..., b_K]
    gated: Tuple[int, ...] = ()  # orders whose norm cap fired
    c_free: List[jax.Array] = field(default_factory=list)  # same, restricted


# --------------------------------------------------------------------------- #
# normal equations
# --------------------------------------------------------------------------- #
def normal_equations(
    J: jax.Array,
    r: jax.Array,
    scale: float = 1.0,
) -> Tuple[jax.Array, jax.Array]:
    """``(JJ, rhs) = scale * (J^T J, J^T r)``.

    ``J`` has shape ``(M, N)`` and ``r`` shape ``(M,)``.  ``scale`` should be
    ``1/M`` for the objective ``1/2 mean(r^2)``.
    """
    return scale * (J.T @ J), scale * (J.T @ r)


def assemble(
    params,
    spec,
    x: jax.Array,
    y: jax.Array,
    sample_weight: Optional[jax.Array] = None,
    scale: Optional[float] = None,
    chunk_size: Optional[int] = None,
    force_spec=None,
) -> NormalEquations:
    """Assemble ``(J^T J, J^T r)`` for the weighted residual of ``spec``.

    Args:
        params: parameter dict (``spec`` layout).
        spec: :class:`cqpes.rnc.spec.ParamSpec`.
        x, y: batch; ``sample_weight`` must already be the ``(batch, 1)`` column
            from :func:`cqpes.rnc.functional.normalise_sample_weight`.
        scale: multiplier for ``JJ``/``rhs``; defaults to ``1/len(r)``.
        chunk_size: split the batch into chunks of this many samples and
            stream-accumulate ``J^T J`` / ``J^T r`` via ``jax.lax.scan`` so the
            full ``(M, N)`` Jacobian is never materialized in memory.
        force_spec: optional :class:`cqpes.rnc.spec.ForceSpec` for packed
            energy+force residuals.
    """
    from .functional import residual_grad

    J_out: Optional[jax.Array] = None

    if chunk_size is None:
        r, J = residual_grad(
            params, spec, x, y, sample_weight, force_spec=force_spec
        )
        r = jnp.reshape(r, (-1,))
        J_out = J
        s = 1.0 / float(r.shape[0]) if scale is None else float(scale)
        JJ, rhs = normal_equations(J, r, s)
    else:
        batch = int(x.shape[0])
        n_params = spec.n_params
        n_full = batch // chunk_size
        rem = batch - n_full * chunk_size
        JJ_acc = jnp.zeros((n_params, n_params), dtype=spec.dtype)
        rhs_acc = jnp.zeros((n_params,), dtype=spec.dtype)
        r_parts: List[jax.Array] = []

        if n_full > 0:
            x_blocks = jnp.reshape(
                x[: n_full * chunk_size], (n_full, chunk_size) + x.shape[1:]
            )
            y_blocks = jnp.reshape(
                y[: n_full * chunk_size], (n_full, chunk_size) + y.shape[1:]
            )
            if sample_weight is None:

                def _scan_body(carry, block):
                    jj, rhs_c = carry
                    xb, yb = block
                    r_c, J_c = residual_grad(
                        params, spec, xb, yb, None, force_spec=force_spec
                    )
                    r_c = jnp.reshape(r_c, (-1,))
                    return (jj + J_c.T @ J_c, rhs_c + J_c.T @ r_c), r_c

                (JJ_acc, rhs_acc), r_scan = jax.lax.scan(
                    _scan_body, (JJ_acc, rhs_acc), (x_blocks, y_blocks)
                )
            else:
                sw_blocks = jnp.reshape(
                    sample_weight[: n_full * chunk_size],
                    (n_full, chunk_size) + sample_weight.shape[1:],
                )

                def _scan_body(carry, block):
                    jj, rhs_c = carry
                    xb, yb, swb = block
                    r_c, J_c = residual_grad(
                        params, spec, xb, yb, swb, force_spec=force_spec
                    )
                    r_c = jnp.reshape(r_c, (-1,))
                    return (jj + J_c.T @ J_c, rhs_c + J_c.T @ r_c), r_c

                (JJ_acc, rhs_acc), r_scan = jax.lax.scan(
                    _scan_body, (JJ_acc, rhs_acc), (x_blocks, y_blocks, sw_blocks)
                )
            r_parts.append(jnp.reshape(r_scan, (-1,)))

        if rem > 0:
            sw_rem = (
                None
                if sample_weight is None
                else sample_weight[n_full * chunk_size :]
            )
            r_c, J_c = residual_grad(
                params,
                spec,
                x[n_full * chunk_size :],
                y[n_full * chunk_size :],
                sw_rem,
                force_spec=force_spec,
            )
            r_c = jnp.reshape(r_c, (-1,))
            JJ_acc = JJ_acc + (J_c.T @ J_c)
            rhs_acc = rhs_acc + (J_c.T @ r_c)
            r_parts.append(r_c)

        r = jnp.concatenate(r_parts) if len(r_parts) > 1 else r_parts[0]
        s = 1.0 / float(r.shape[0]) if scale is None else float(scale)
        JJ, rhs = s * JJ_acc, s * rhs_acc

    return NormalEquations(
        JJ=JJ, rhs=rhs, r=r, loss=0.5 * s * jnp.sum(jnp.square(r)),
        scale=s, J=J_out,
    )


def damped_matrix(
    JJ: jax.Array,
    lam: float,
    fletcher: bool = False,
) -> jax.Array:
    """``G = JJ + lam * D`` with ``D = I`` (default) or ``diag(JJ)`` (Fletcher).

    Updates only the 1D diagonal so no dense ``(P, P)`` identity or diagonal
    matrix is materialized in memory.
    """
    idx = jnp.arange(JJ.shape[0])
    diag_add = (
        lam * jnp.diag(JJ) if fletcher else jnp.asarray(lam, dtype=JJ.dtype)
    )

    return JJ.at[idx, idx].add(diag_add)


def factor(G: jax.Array) -> jax.Array:
    """Cholesky factor of the damped matrix (``G`` must be SPD)."""
    return jnp.linalg.cholesky(G)


def solve(chol: jax.Array, rhs: jax.Array) -> jax.Array:
    """``G^{-1} rhs`` reusing the factorization (one back-substitution)."""
    return jax.scipy.linalg.cho_solve((chol, True), rhs)


def factor_damped(
    JJ: jax.Array,
    lam_eff: float,
    J: Optional[jax.Array] = None,
    scale: float = 1.0,
    fletcher: bool = False,
) -> DampedFactor:
    """Factor ``G = JJ + lam_eff * D``, choosing the branch by dimension.

    ``JJ`` must already be scaled (``scale * J^T J``).  When ``J`` is given and
    the problem is underdetermined (``J.shape[0] < J.shape[1]``) the Woodbury
    form is used, so the returned step is the *minimum-norm* LM step rather
    than a Tikhonov one.
    """
    underdetermined = J is not None and J.shape[0] < J.shape[1]

    if underdetermined:
        if fletcher:
            raise ValueError(
                "Fletcher damping (D = diag(J^T J)) is incompatible with the "
                "underdetermined (Woodbury) branch; use D = I."
            )

        # (lam/scale) I + J J^T  (M x M), adding the damping along the 1D diagonal
        A = jnp.asarray(J) @ jnp.asarray(J).T
        idx_m = jnp.arange(A.shape[0])
        A = A.at[idx_m, idx_m].add(jnp.asarray(lam_eff / scale, dtype=JJ.dtype))

        return DampedFactor(
            kind="augmented", L=jnp.linalg.cholesky(A), lam_eff=lam_eff,
            scale=scale, J=J,
        )

    return DampedFactor(
        kind="normal",
        L=factor(damped_matrix(JJ, lam_eff, fletcher=fletcher)),
        lam_eff=lam_eff, scale=scale, J=J,
    )


def solve_damped(fac: DampedFactor, rhs: jax.Array) -> jax.Array:
    """``G^{-1} rhs`` for the branch chosen by :func:`factor_damped`."""
    rhs = jnp.reshape(rhs, (-1,))

    if fac.kind == "normal":
        return jax.scipy.linalg.cho_solve((fac.L, True), rhs)

    # Woodbury: 1/lam * (b - J^T A^-1 J b)
    J = fac.J
    y = jax.scipy.linalg.cho_solve((fac.L, True), J @ rhs)

    return (rhs - J.T @ y) / fac.lam_eff


# --------------------------------------------------------------------------- #
# RNC recursion
# --------------------------------------------------------------------------- #
def defect(
    taylor_fn: TaylorFn,
    flat: jax.Array,
    c_list: Sequence[jax.Array],
    n: int,
    scale: float = 1.0,
) -> jax.Array:
    """Order-``n`` defect ``b_n = sum_k C(n-2,k) (dR_k/dtheta)^T R_{n-k}``.

    ``taylor_fn`` must return ``(R_0, (R_1, ... R_n))`` with ``c_1..c_{n-1}``
    already folded into the curve (``c_list``).  One reverse pass gives the whole
    sum: the cotangent of ``R_k`` is ``C(n-2,k) * R_{n-k}``, held fixed
    (``stop_gradient``) so that only ``dR_k/dtheta`` contributes.
    """
    if n < 2:
        raise ValueError(f"defect is defined for n >= 2, got {n}")

    if len(c_list) != n - 1:
        raise ValueError(
            f"defect n={n} needs {n - 1} known coefficients, got {len(c_list)}"
        )

    def _taylor(flat_params: jax.Array):
        return taylor_fn(flat_params, c_list)

    primal, pullback = jax.vjp(_taylor, flat)
    r0, series = primal

    if len(series) != n:
        raise ValueError(
            f"taylor_fn must return {n} series terms for n={n}, got {len(series)}"
        )

    R = [r0] + list(series)
    stop = jax.lax.stop_gradient

    cot_r0 = stop(R[n])
    cot_series = tuple(
        stop(comb(n - 2, k) * R[n - k]) if k <= n - 2 else jnp.zeros_like(R[0])
        for k in range(1, n + 1)
    )

    (grad,) = pullback((cot_r0, cot_series))

    return scale * jnp.reshape(grad, (-1,))


def rnc_coefficients(
    taylor_fn: TaylorFn,
    flat: jax.Array,
    rhs_scaled: jax.Array,
    K: int,
    chol: "jax.Array | DampedFactor",
    scale: float = 1.0,
    alpha_n: Optional[Sequence[float]] = None,
    free: Optional[jax.Array] = None,
) -> RNCCoefficients:
    """Solve ``G c_n = -b_n`` for ``n = 1..K`` reusing one factorization.

    ``rhs_scaled`` is the right-hand side *already at the scale of* ``chol``
    (i.e. what :func:`assemble` returns: ``scale * J^T r``); ``scale`` is only
    used for the defects ``b_n``, which :func:`defect` returns unscaled.

    ``c_1 = -G^{-1} rhs_scaled``; every further order costs one Taylor-mode
    evaluation, one reverse pass (:func:`defect`) and one back-substitution.

    ``free`` (optional integer index array) restricts the *unknowns* to that
    subset of the flat parameter vector -- used to freeze a transfer-learning
    trunk.  The defects are still computed over the full parameter vector (the
    curve must be built in the full space) and then restricted; the returned
    coefficients are full-length with zeros at the frozen entries.

    ``alpha_n`` is an optional per-order norm cap (``alpha_n[n-1]`` applies to
    ``||c_n|| / n!`` relative to ``||c_1||``; ``<= 0`` disables).  It exists
    because an ill-conditioned ``G`` can amplify ``b_n`` along near-null
    directions; unlike the TF engine's ``alpha_ga`` it is off by default.
    """
    if K < 1:
        raise ValueError(f"K must be >= 1, got {K}")

    # A short table used to be padded with zeros, i.e. silently reinterpreted
    # as "no caps" -- that is how a one-off indexing mistake stayed invisible
    # for two rounds.  `alpha_n[n-1]` caps order `n`, so the table must cover
    # indices up to `K - 1`; anything shorter is a caller bug, not a no-op.
    if alpha_n is not None:
        if isinstance(alpha_n, (int, float)):
            raise TypeError(
                "alpha_n must be a sequence of per-order caps (a scalar has to "
                "be broadcast by the caller, e.g. `RNCConfig.to_minimize`)"
            )

        if len(alpha_n) < K:
            raise ValueError(
                f"alpha_n has {len(alpha_n)} entries but rnc_order is {K}: "
                f"{CAP_INDEX_NOTE}, so it needs K entries."
            )

    def _solve(sys_or_chol, b):
        if isinstance(sys_or_chol, DampedFactor):
            return solve_damped(sys_or_chol, b)
        return solve(sys_or_chol, b)

    c1 = -_solve(chol, jnp.reshape(rhs_scaled, (-1,)))
    cs_free: List[jax.Array] = [c1]
    bs: List[jax.Array] = []
    gated: List[int] = []

    c1_norm = jnp.linalg.norm(c1)
    caps = [0.0] * K if alpha_n is None else list(alpha_n) + [0.0] * K

    # the curve needs full-length coefficients; solve in the free subspace
    cs_full: List[jax.Array] = []

    if free is None:
        cs_full.append(c1)
    else:
        cs_full.append(jnp.zeros_like(flat).at[free].set(c1))

    for n in range(2, K + 1):
        b_n = defect(taylor_fn, flat, cs_full, n, scale)
        b_n = b_n if free is None else jnp.reshape(b_n, (-1,))[free]
        c_n = -_solve(chol, b_n)

        cap = jnp.asarray(caps[n - 1], dtype=c_n.dtype)
        term = jnp.linalg.norm(c_n) / jnp.asarray(factorial(n), dtype=c_n.dtype)
        limit = cap * c1_norm
        over = jnp.logical_and(cap > 0.0, term > limit)
        # `jnp.where` keeps this traceable (jit-safe); the eager caller reads
        # `gated` as a tuple of integer orders.
        c_n = jnp.where(over, c_n * (limit / term), c_n)

        if alpha_n is not None and bool(over):
            gated.append(n)

        cs_free.append(c_n)
        cs_full.append(
            c_n if free is None else jnp.zeros_like(flat).at[free].set(c_n)
        )
        bs.append(b_n)

    return RNCCoefficients(c=cs_full, b=list(bs), gated=tuple(gated), c_free=cs_free)
