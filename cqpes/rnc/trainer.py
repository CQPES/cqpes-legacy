"""Trainer: one epoch = one RNC-LM iteration (M3, minimal).

This is the thin layer between the engine (``driver``/``geometry``/``functional``)
and a data set.  It builds the two closures the engine needs

* ``residual_fn(flat)`` -- the weighted residual vector,
* ``taylor_fn(flat, c_list)`` -- its Taylor coefficients along the RNC curve,

and turns a :class:`driver.StepResult` into a flat ``dict`` of log fields whose
names match the v2.4/v2.5 TensorFlow engine, so old logs remain comparable.
The damped solve has two branches (``Trainer.solve_kind``): the ``N x N`` normal
equations when residuals >= parameters, and a Woodbury form of an ``M x M``
factorization (the minimum-norm step) when parameters > residuals.

* ``loss``    -- the fitted objective, ``1/2 mean(r~^2)``;
* ``mse``     -- unweighted ``mean((y - pred)^2)`` (Keras' ``mse``);
* ``wmse``    -- weighted ``sum(w e^2) / sum(w)`` (Keras' ``wmse``);
* ``E_MAE`` / ``E_RMSE`` -- the same in physical units when ``e_unit`` is given;
* ``damping_factor``, ``t_acc``, ``c_norm`` (per order), ``gated``.

With per-split mean-1 weights (``pipeline.train._normalise_weights_per_split``)
``loss == 0.5 * wmse`` exactly, which is the property the TF engine also has.

``TrainingSession`` (lower half of this module) owns everything around the
epoch loop that the workspace contract requires: ``*_idx.txt``, ``train.json``,
one checkpoint per improvement of the monitored validation metric (same file
name as the TF engine, so ``find_best_checkpoint``/``export``/``test`` keep
working), a ``log/metrics.jsonl`` history, and early stopping with
``restore_best_weights`` semantics.

Not here yet: the ``train.json`` engine-schema migration and the CLI routing.
"""

from __future__ import annotations

import json
import os
import time
from dataclasses import asdict, dataclass, field
from math import factorial
from typing import Any, Dict, List, Optional, Sequence, Tuple

from cqpes._env import _setup_jax

# jax_enable_x64 must be set before the first array exists
_setup_jax()

import jax  # noqa: E402
import jax.numpy as jnp
import numpy as np

from . import driver as D
from . import functional as F
from .config import CAP_INDEX_NOTE, gates_anything, resolve_low_memory
from . import geometry as GEOM
from .controller import Controller
from .spec import ForceSpec, ParamSpec, Params

__all__ = [
    "Trainer",
    "TrainState",
    "EpochLogs",
    "evaluate",
    "SessionResult",
    "TrainingSession",
]


@dataclass
class TrainState:
    """Everything that must survive between epochs."""

    flat: jax.Array
    lam: float
    epoch: int = 0
    loss: float = float("inf")


@dataclass
class EpochLogs:
    """One epoch's record; ``dict``-like for logging convenience."""

    epoch: int
    loss: float
    mse: float
    wmse: float
    damping_factor: float
    t_acc: float
    accepted: bool
    exhausted: bool
    trials: int = 0
    c_norm: Tuple[float, ...] = ()
    gated: Tuple[int, ...] = ()
    physical: Dict[str, float] = field(default_factory=dict)
    stop: Optional[str] = None

    def as_dict(self) -> Dict[str, float]:
        out: Dict[str, float] = {
            "loss": self.loss,
            "mse": self.mse,
            "wmse": self.wmse,
            "damping_factor": self.damping_factor,
            "t_acc": self.t_acc,
            "accepted": float(self.accepted),
            "exhausted": float(self.exhausted),
            "n_gated": float(len(self.gated)),
            "trials": float(self.trials),
        }

        for i, value in enumerate(self.c_norm, start=1):
            out[f"c{i}_norm"] = value

        out.update(self.physical)

        return out


class Trainer:
    """Single-epoch-at-a-time RNC-LM trainer over a fixed data set."""

    def __init__(
        self,
        spec: ParamSpec,
        x: np.ndarray,
        y: np.ndarray,
        sample_weight: Optional[np.ndarray] = None,
        cfg: Optional[D.MinimizeConfig] = None,
        e_unit: Optional[float] = None,
        freeze: Optional[np.ndarray] = None,
        force_spec: Optional[ForceSpec] = None,
        f_unit: Optional[float] = None,
    ) -> None:
        """Build the closures for one data set.

        Args:
            spec: network description.
            x, y: batch arrays (``(batch, n_feat)``, ``(batch, n_out)``; packed
                when ``force_spec`` is set).
            sample_weight: optional ``(batch,)`` / ``(batch, 1)``; it is
                validated and mean-1 normalised once, here.
            cfg: engine configuration (order, damping, controller).
            e_unit: value of one scaled energy output unit in the log's
                physical unit (e.g. ``s_v * 1e3`` for meV).  ``None`` skips
                the energy physical logs.
            freeze: optional boolean mask over the flat parameter vector;
                ``True`` entries are held fixed (used by transfer learning to
                keep the trunk frozen).  The solve then runs in the free
                subspace, exactly like TF's ``layer.trainable = False``.
            force_spec: optional :class:`ForceSpec` enabling joint energy+force
                fitting through the analytical force head.
            f_unit: value of one scaled force residual unit in ``meV/A``.
        """
        self.spec = spec
        self.cfg = cfg or D.MinimizeConfig()
        self.e_unit = e_unit
        self.force_spec = force_spec
        self.f_unit = f_unit

        self.freeze = None if freeze is None else np.asarray(freeze, dtype=bool)

        if self.freeze is not None:
            if self.freeze.shape != (spec.n_params,):
                raise ValueError(
                    f"freeze mask must have shape ({spec.n_params},), "
                    f"got {self.freeze.shape}"
                )

            if self.freeze.all():
                raise ValueError("freeze mask freezes every parameter")

        self.free_idx = (
            None
            if self.freeze is None
            else jnp.asarray(np.flatnonzero(~self.freeze))
        )

        self.x = jnp.asarray(x, dtype=spec.dtype)
        self.y = jnp.asarray(y, dtype=spec.dtype)
        self.sw = F.normalise_sample_weight(
            None if sample_weight is None else jnp.asarray(sample_weight, dtype=spec.dtype),
            spec.dtype,
        )

        n_res = int(self.x.shape[0] * self.y.shape[1])
        self.scale = 1.0 / float(n_res)
        n_free = spec.n_params if self.freeze is None else int((~self.freeze).sum())
        self.n_free = n_free

        # Which branch the damped solve takes:
        #   * "normal"    -- N x N, G = scale*J^T J + lam*D (overdetermined);
        #   * "augmented" -- Woodbury with an M x M factorization, giving the
        #     *minimum-norm* LM step when there are more parameters than
        #     residuals (classic LM's J J^T form, not a Tikhonov solution).
        self.solve_kind = "augmented" if n_res < n_free else "normal"
        self.low_memory_enabled = bool(
            self.cfg.jit
            and self.solve_kind == "normal"
            and resolve_low_memory(self.cfg.low_memory, n_free)
        )

        if self.solve_kind == "augmented":
            if self.cfg.fletcher:
                raise ValueError(
                    "Fletcher damping (D = diag(J^T J)) cannot be combined with "
                    "an underdetermined system: the minimum-norm branch relies "
                    "on D = I.  Use fletcher=False or a larger batch."
                )

            if self.cfg.lam0 <= 0.0:
                raise ValueError(
                    "an underdetermined system needs positive damping "
                    f"(lam0={self.cfg.lam0}); the minimum-norm branch solves "
                    "J J^T + (lam/scale) I."
                )

    # ------------------------------------------------------------------ #
    # closures handed to the engine
    # ------------------------------------------------------------------ #
    def residual_fn(self, flat: jax.Array) -> jax.Array:
        return jnp.ravel(
            F.residual(
                self.spec.from_flat(flat),
                self.spec,
                self.x,
                self.y,
                self.sw,
                force_spec=self.force_spec,
            )
        )

    def assemble(self, flat: jax.Array):
        """Scaled ``(J^T W J, J^T W r, r)``, optionally in batch chunks.

        Chunking is driven by ``cfg.gn_chunk``: the Jacobian of the whole batch
        is never materialized, at the price of re-running the forward/backward
        pass per chunk.  The minimum-norm ("augmented") branch needs ``J``
        itself, so chunking is skipped there -- an underdetermined problem has
        a small residual dimension by definition.
        """
        chunk = None if self.solve_kind == "augmented" else self.cfg.gn_chunk

        normal = GEOM.assemble(
            self.spec.from_flat(flat),
            self.spec,
            self.x,
            self.y,
            self.sw,
            scale=self.scale,
            chunk_size=chunk,
            force_spec=self.force_spec,
        )

        return normal.JJ, normal.rhs, normal.r, normal.J

    def taylor_fn(self, flat: jax.Array, c_list: Sequence[jax.Array]):
        order = len(c_list) + 1
        r0, series = F.taylor_residuals(
            self.spec.from_flat(flat),
            self.spec,
            self.x,
            self.y,
            c_list,
            order,
            self.sw,
            force_spec=self.force_spec,
        )

        return r0, tuple(series)

    # ------------------------------------------------------------------ #
    # metrics
    # ------------------------------------------------------------------ #
    def _metrics(self, flat: jax.Array) -> Dict[str, float]:
        params = self.spec.from_flat(flat)
        pred = F.predict(params, self.spec, self.x, force_spec=self.force_spec)
        e = self.y - pred
        e2 = jnp.square(e)

        mse = float(jnp.mean(e2))
        if self.sw is None:
            wmse = mse
        else:
            wmse = float(jnp.sum(e2 * self.sw) / (jnp.sum(self.sw) * e2.shape[1]))
        r = e if self.sw is None else e * jnp.sqrt(self.sw)
        loss = 0.5 * self.scale * float(jnp.sum(jnp.square(r)))

        out = {"loss": loss, "mse": mse, "wmse": wmse}

        if self.e_unit is not None:
            e_energy = e[:, :1] if self.force_spec is not None else e
            out["E_MAE"] = float(jnp.mean(jnp.abs(e_energy))) * self.e_unit
            out["E_RMSE"] = (
                float(jnp.sqrt(jnp.mean(jnp.square(e_energy)))) * self.e_unit
            )

        if self.force_spec is not None and self.f_unit is not None:
            e_force = e[:, 1:]
            out["F_MAE(meV/A)"] = float(jnp.mean(jnp.abs(e_force))) * self.f_unit
            out["F_RMSE(meV/A)"] = (
                float(jnp.sqrt(jnp.mean(jnp.square(e_force)))) * self.f_unit
            )

        return out

    # ------------------------------------------------------------------ #
    # driving
    # ------------------------------------------------------------------ #
    def initial_state(
        self,
        params: Optional[Params] = None,
        lam: Optional[float] = None,
        init_seed: Optional[int] = None,
    ) -> TrainState:
        if params is None:
            if init_seed is None:
                raw = os.environ.get("CQPES_INIT_SEED", "0").strip()
                seed = int(raw) if raw else 0
            else:
                seed = int(init_seed)
            params = self.spec.init(jax.random.PRNGKey(seed))

        flat = self.spec.to_flat(self.spec.cast(params))
        lam0 = self.cfg.lam0 if lam is None else float(lam)
        loss = self._metrics(flat)["loss"]

        return TrainState(flat=flat, lam=lam0, epoch=0, loss=loss)

    def epoch(self, state: TrainState) -> Tuple[TrainState, EpochLogs]:
        """Run exactly one RNC-LM iteration."""
        if self.cfg.jit:
            return self._epoch_jit(state)

        result = D.step(
            self.residual_fn,
            self.taylor_fn,
            state.flat,
            state.lam,
            self.cfg,
            r=None,
            scale=self.scale,
            assemble=self.assemble,
            free=self.free_idx,
        )

        metrics = self._metrics(result.flat)

        logs = EpochLogs(
            epoch=state.epoch + 1,
            loss=metrics["loss"],
            mse=metrics["mse"],
            wmse=metrics["wmse"],
            damping_factor=float(result.lam),
            t_acc=float(result.t_acc),
            accepted=bool(result.accepted),
            exhausted=bool(result.exhausted),
            trials=int(result.trials),
            c_norm=tuple(result.c_norm),
            gated=tuple(result.gated),
            physical={k: v for k, v in metrics.items() if k.startswith(("E_", "F_"))},
            stop=result.stop,
        )

        next_state = TrainState(
            flat=result.flat,
            lam=float(result.lam),
            epoch=state.epoch + 1,
            loss=metrics["loss"],
        )

        return next_state, logs

    def fit(
        self,
        state: Optional[TrainState] = None,
        epochs: int = 1,
    ) -> Tuple[TrainState, List[EpochLogs]]:
        """Run ``epochs`` iterations (``epochs=1`` by default)."""
        state = state or self.initial_state()
        logs: List[EpochLogs] = []

        for _ in range(int(epochs)):
            state, epoch_logs = self.epoch(state)
            logs.append(epoch_logs)

            if epoch_logs.stop is not None:
                break

        return state, logs

    # ------------------------------------------------------------------ #
    # helpers
    # ------------------------------------------------------------------ #
    def params(self, state: TrainState) -> Params:
        """Accepted parameters in ``spec`` layout (dict of arrays)."""
        return {
            name: np.asarray(value)
            for name, value in self.spec.from_flat(state.flat).items()
        }

    # ------------------------------------------------------------------ #
    # jitted fast path
    # ------------------------------------------------------------------ #
    def _ensure_jit(self) -> None:
        """Compile the heavy parts of an epoch once (static shapes required).

        The controller still runs in Python (its decisions are scalars), but the
        three expensive pieces are traced: the normal-equation assembly +
        coefficient recursion, and the trial loss along the curve.  This is what
        turns the JAX engine from "eager and slower than TF" into "one compiled
        graph per epoch".
        """
        if getattr(self, "_jit_fns", None) is not None:
            return

        # an all-zero table is the documented way of saying "no caps", so only
        # a positive entry forces the eager path.  The length check mirrors
        # `geometry.rnc_coefficients` -- the jit path never passes `alpha_n`
        # on, so without it a malformed table would be rejected eagerly and
        # silently accepted here (a `MinimizeConfig` built by hand can still
        # carry one; `RNCConfig` normalises its own).
        if self.cfg.alpha_n is not None:
            if isinstance(self.cfg.alpha_n, (int, float)):
                raise TypeError(
                    "cfg.alpha_n must be a per-order sequence of caps, not a "
                    "scalar"
                )

            if len(self.cfg.alpha_n) < int(self.cfg.order):
                raise ValueError(
                    f"cfg.alpha_n has {len(self.cfg.alpha_n)} entries but order "
                    f"is {int(self.cfg.order)}: {CAP_INDEX_NOTE}, so it needs "
                    "`order` entries."
                )

        # `gates_anything` is the same predicate `RNCConfig.__post_init__` uses
        # to switch `jit` off; sharing it keeps "the config left jit on" and
        # "the trainer accepts it" consistent (two copies let a config parse
        # cleanly and then raise on the very first epoch).
        if gates_anything(self.cfg.alpha_n, self.cfg.order):
            raise ValueError(
                "cfg.jit=True does not support per-order norm caps (alpha_n): "
                "the gating bookkeeping is Python-level.  Set jit=False (a "
                "\"rnc-lm\" config with alpha_gn does that automatically)."
            )

        if self.cfg.fletcher:
            raise ValueError(
                "cfg.jit=True does not support fletcher damping "
                "(D = diag(J^T J)); set jit=False (a \"rnc-lm\" config with "
                "fletcher does that automatically) or fletcher=False."
            )

        K = int(self.cfg.order)
        adaptive = self.cfg.adaptive_scaling
        scale = self.scale
        spec = self.spec
        force_spec = self.force_spec
        free = self.free_idx
        has_sw = self.sw is not None
        dummy_sw = jnp.zeros((1,), dtype=spec.dtype) if not has_sw else self.sw

        def _taylor_with_data(f_, c_list, x, y, sw_in):
            order = len(c_list) + 1
            r0, series = F.taylor_residuals(
                spec.from_flat(f_),
                spec,
                x,
                y,
                c_list,
                order,
                sw_in,
                force_spec=force_spec,
            )
            return r0, tuple(series)

        @jax.jit
        def _a_priori(flat, stacked, x, y, sw):
            """``phi'(0)`` and ``phi''(0)`` of the objective along the curve."""
            c_list = [stacked[i] for i in range(min(2, stacked.shape[0]))]
            sw_in = sw if has_sw else None
            r0, series = _taylor_with_data(flat, c_list, x, y, sw_in)

            if len(series) < 2:
                return jnp.asarray(0.0), jnp.asarray(0.0)

            return r0 @ series[0], series[0] @ series[0] + r0 @ series[1]

        def a_priori(flat, stacked):
            sw_arg = self.sw if has_sw else dummy_sw
            return _a_priori(flat, stacked, self.x, self.y, sw_arg)

        @jax.jit
        def _trial(flat, stacked, t, x, y, sw):
            point = flat

            for q in range(1, stacked.shape[0] + 1):
                point = point + t**q / factorial(q) * stacked[q - 1]

            sw_in = sw if has_sw else None
            r_t = jnp.ravel(
                F.residual(
                    spec.from_flat(point),
                    spec,
                    x,
                    y,
                    sw_in,
                    force_spec=force_spec,
                )
            )

            return 0.5 * scale * jnp.sum(jnp.square(r_t)), point

        def trial(flat, stacked, t):
            sw_arg = self.sw if has_sw else dummy_sw
            return _trial(flat, stacked, t, self.x, self.y, sw_arg)

        if self.low_memory_enabled:
            # Staged donated-buffer execution for large parameter counts:
            # splits normal-equation accumulation, remainder update, in-place
            # 1D diagonal damping + Cholesky, and RNC back-substitution so XLA
            # never holds 3-4 simultaneous (P, P) copies, and passes (x, y, sw)
            # explicitly instead of capturing gigabytes of compile-time constants.
            batch = int(self.x.shape[0])
            n_params = spec.n_params
            n_free = self.n_free
            chunk = self.cfg.gn_chunk
            sqrt_s = float(np.sqrt(scale))
            s_val = float(scale)

            def _slice_free_j(J_c: jax.Array) -> jax.Array:
                return J_c if free is None else J_c[:, free]

            if chunk is None:
                @jax.jit
                def _assemble_full(flat, x, y, sw):
                    params = spec.from_flat(flat)
                    sw_in = sw if has_sw else None
                    r_c, J_c = F.residual_grad(
                        params, spec, x, y, sw_in, force_spec=force_spec
                    )
                    r_c = jnp.reshape(r_c, (-1,))
                    J_s = jnp.asarray(sqrt_s, dtype=spec.dtype) * _slice_free_j(J_c)
                    s_arr = jnp.asarray(s_val, dtype=spec.dtype)
                    return J_s.T @ J_s, J_c.T @ (s_arr * r_c), r_c
            else:
                chunk_i = int(chunk)
                n_full = batch // chunk_i
                rem = batch - n_full * chunk_i

                @jax.jit
                def _assemble_scan(flat, x, y, sw):
                    params = spec.from_flat(flat)
                    JJ0 = jnp.zeros((n_free, n_free), dtype=spec.dtype)
                    rhs0 = jnp.zeros((n_params,), dtype=spec.dtype)
                    sqrt_s_arr = jnp.asarray(sqrt_s, dtype=spec.dtype)
                    s_arr = jnp.asarray(s_val, dtype=spec.dtype)
                    if n_full > 0:
                        x_blocks = jnp.reshape(
                            x[: n_full * chunk_i], (n_full, chunk_i) + x.shape[1:]
                        )
                        y_blocks = jnp.reshape(
                            y[: n_full * chunk_i], (n_full, chunk_i) + y.shape[1:]
                        )
                        if has_sw:
                            sw_blocks = jnp.reshape(
                                sw[: n_full * chunk_i],
                                (n_full, chunk_i) + sw.shape[1:],
                            )

                            def _body(carry, block):
                                jj, rhs_c = carry
                                xb, yb, swb = block
                                r_c, J_c = F.residual_grad(
                                    params, spec, xb, yb, swb, force_spec=force_spec
                                )
                                r_c = jnp.reshape(r_c, (-1,))
                                J_s = sqrt_s_arr * _slice_free_j(J_c)
                                return (
                                    jj + J_s.T @ J_s,
                                    rhs_c + J_c.T @ (s_arr * r_c),
                                ), r_c

                            (JJ, rhs), r_scan = jax.lax.scan(
                                _body, (JJ0, rhs0), (x_blocks, y_blocks, sw_blocks)
                            )
                        else:

                            def _body(carry, block):
                                jj, rhs_c = carry
                                xb, yb = block
                                r_c, J_c = F.residual_grad(
                                    params, spec, xb, yb, None, force_spec=force_spec
                                )
                                r_c = jnp.reshape(r_c, (-1,))
                                J_s = sqrt_s_arr * _slice_free_j(J_c)
                                return (
                                    jj + J_s.T @ J_s,
                                    rhs_c + J_c.T @ (s_arr * r_c),
                                ), r_c

                            (JJ, rhs), r_scan = jax.lax.scan(
                                _body, (JJ0, rhs0), (x_blocks, y_blocks)
                            )
                        return JJ, rhs, jnp.reshape(r_scan, (-1,))
                    return JJ0, rhs0, jnp.zeros((0,), dtype=spec.dtype)

                @jax.jit(donate_argnums=(0, 1))
                def _assemble_rem(JJ, rhs, flat, x, y, sw):
                    params = spec.from_flat(flat)
                    xb = x[n_full * chunk_i :]
                    yb = y[n_full * chunk_i :]
                    swb = sw[n_full * chunk_i :] if has_sw else None
                    r_c, J_c = F.residual_grad(
                        params, spec, xb, yb, swb, force_spec=force_spec
                    )
                    r_c = jnp.reshape(r_c, (-1,))
                    J_s = jnp.asarray(sqrt_s, dtype=spec.dtype) * _slice_free_j(J_c)
                    s_arr = jnp.asarray(s_val, dtype=spec.dtype)
                    return JJ + J_s.T @ J_s, rhs + J_c.T @ (s_arr * r_c), r_c

            @jax.jit
            def _diag_max(JJ):
                return jnp.max(jnp.diag(JJ))

            @jax.jit(donate_argnums=(0,))
            def _factor_damped_inplace(JJ, lam_eff):
                G = GEOM.damped_matrix(JJ, lam_eff, fletcher=False)
                return GEOM.factor(G)

            @jax.jit
            def _solve_rnc_stage(L, flat, rhs_full, lam_eff, x, y, sw):
                rhs_norm = jnp.linalg.norm(rhs_full)
                rhs_solve = (
                    jnp.reshape(rhs_full, (-1,))[free]
                    if free is not None
                    else rhs_full
                )
                fac = GEOM.DampedFactor(
                    kind="normal", L=L, lam_eff=lam_eff, scale=scale, J=None
                )
                sw_in = sw if has_sw else None

                def _taylor_explicit(f_, c_list):
                    return _taylor_with_data(f_, c_list, x, y, sw_in)

                res = GEOM.rnc_coefficients(
                    _taylor_explicit,
                    flat,
                    rhs_solve,
                    K=K,
                    chol=fac,
                    scale=scale,
                    free=free,
                )
                stacked = jnp.stack(res.c)
                c1_free = res.c_free[0] if res.c_free else stacked[0]
                return (
                    stacked,
                    -(c1_free @ rhs_solve),
                    rhs_norm,
                    jnp.all(jnp.isfinite(stacked[0])),
                )

            def direction(flat, lam):
                sw_arg = self.sw if has_sw else dummy_sw
                if chunk is None:
                    JJ, rhs_full, r = _assemble_full(flat, self.x, self.y, sw_arg)
                else:
                    JJ, rhs_full, r_scan = _assemble_scan(flat, self.x, self.y, sw_arg)
                    if rem > 0:
                        JJ, rhs_full, r_rem = _assemble_rem(
                            JJ, rhs_full, flat, self.x, self.y, sw_arg
                        )
                        r = jnp.concatenate([r_scan, r_rem]) if n_full > 0 else r_rem
                    else:
                        r = r_scan
                lam_scale = (
                    _diag_max(JJ)
                    if adaptive
                    else jnp.asarray(1.0, dtype=JJ.dtype)
                )
                lam_eff = lam * lam_scale
                L = _factor_damped_inplace(JJ, lam_eff)
                stacked, dot, rhs_norm, finite = _solve_rnc_stage(
                    L, flat, rhs_full, lam_eff, self.x, self.y, sw_arg
                )
                stacked.block_until_ready()
                L.delete()
                return stacked, dot, r, lam_scale, rhs_norm, finite
        else:
            chunk_std = None if self.solve_kind == "augmented" else self.cfg.gn_chunk

            @jax.jit
            def _direction_std(flat, lam, x, y, sw):
                sw_in = sw if has_sw else None
                normal = GEOM.assemble(
                    spec.from_flat(flat),
                    spec,
                    x,
                    y,
                    sw_in,
                    scale=scale,
                    chunk_size=chunk_std,
                    force_spec=force_spec,
                )
                JJ, rhs, r, J = normal.JJ, normal.rhs, normal.r, normal.J

                # the stopping criteria of `driver.step` use the full-space rhs
                rhs_norm = jnp.linalg.norm(rhs)

                if free is not None:
                    rhs = jnp.reshape(rhs, (-1,))[free]
                    JJ = JJ[jnp.ix_(free, free)]
                    J = None if J is None else J[:, free]

                lam_scale = jnp.where(
                    adaptive, jnp.max(jnp.diag(JJ)), jnp.asarray(1.0)
                )
                lam_eff = lam * lam_scale
                fac = GEOM.factor_damped(JJ, lam_eff, J=J, scale=scale, fletcher=False)

                def _taylor_explicit(f_, c_list):
                    return _taylor_with_data(f_, c_list, x, y, sw_in)

                res = GEOM.rnc_coefficients(
                    _taylor_explicit, flat, rhs, K=K, chol=fac, scale=scale, free=free
                )
                stacked = jnp.stack(res.c)
                c1_free = res.c_free[0] if res.c_free else stacked[0]

                # the same values the eager path uses for its decisions; the
                # finiteness check is on c_1 only, exactly like `driver.step`
                return (
                    stacked,
                    -(c1_free @ rhs),
                    r,
                    lam_scale,
                    rhs_norm,
                    jnp.all(jnp.isfinite(stacked[0])),
                )

            def direction(flat, lam):
                sw_arg = self.sw if has_sw else dummy_sw
                return _direction_std(flat, lam, self.x, self.y, sw_arg)

        self._jit_fns = (
            Controller(self.cfg.controller),
            direction,
            trial,
            a_priori,
        )

    def _epoch_jit(self, state: TrainState) -> Tuple[TrainState, EpochLogs]:
        """One iteration with the compiled direction/trial, same semantics.

        "Same semantics" means the same *decisions* as :meth:`_epoch_eager`
        (the same ``sigma``, ``loss_t``, ``lam_scale`` and the same stopping
        criteria); the two paths are **not** bit-identical in long runs, because
        XLA and the eager lowering sum in different orders (~1e-7 relative on
        ``loss_t``), which a ``rho`` near a threshold can amplify into a
        different ``lambda`` branch.  See ``MinimizeConfig.jit``.
        """
        self._ensure_jit()
        controller, direction, trial, a_priori = self._jit_fns

        stacked, sigma, r, lam_scale, rhs_norm, finite = direction(
            state.flat, state.lam
        )
        sigma = float(sigma)
        lam_scale = float(lam_scale)
        loss0 = 0.5 * self.scale * float(jnp.sum(jnp.square(r)))
        norm = tuple(float(jnp.linalg.norm(stacked[i])) for i in range(stacked.shape[0]))
        u_dd = norm[0] ** 2  # D = I

        flat, lam = state.flat, state.lam

        def _exit(stop, lam_next, exhausted):
            """Return the point unchanged (the way `driver.step` reports a stop)."""
            metrics = self._metrics(flat)
            logs = EpochLogs(
                epoch=state.epoch + 1,
                loss=metrics["loss"],
                mse=metrics["mse"],
                wmse=metrics["wmse"],
                damping_factor=lam_next,
                t_acc=0.0,
                accepted=False,
                exhausted=exhausted,
                c_norm=norm,
                gated=(),
                trials=0,
                physical={k: v for k, v in metrics.items() if k.startswith(("E_", "F_"))},
                stop=stop,
            )

            return (
                TrainState(
                    flat=flat, lam=lam_next, epoch=state.epoch + 1, loss=logs.loss
                ),
                logs,
            )

        # the two early exits of `driver.step` (identical thresholds)
        if self.cfg.loss_tol is not None and loss0 < self.cfg.loss_tol:
            return _exit("loss_tol", lam, False)

        if self.cfg.rhs_tol is not None and float(rhs_norm) < self.cfg.rhs_tol:
            return _exit("rhs_tol", lam, False)

        # A singular reduced system (rank-deficient free subspace at lambda=0)
        # gives non-finite coefficients; `driver.step` treats that like a failed
        # factorization: raise the damping and rebuild the direction.
        if not bool(finite):
            lam_next = controller.increase(lam)
            stop = "lam_max" if lam_next >= controller.cfg.lam_max else None

            return _exit(stop, lam_next, True)

        t, trials = 1.0, 0

        if controller.cfg.t_guess == "quadratic":
            phi1, phi2 = a_priori(flat, stacked)
            t = controller.guess(float(phi1), float(phi2))

        retries = 0

        def _logs(point, lam_next, accepted, exhausted, t_acc, stop=None):
            # `trials` is the number of curve evaluations spent on this epoch
            n_trials = trials
            metrics = self._metrics(point)

            return EpochLogs(
                epoch=state.epoch + 1,
                loss=metrics["loss"],
                mse=metrics["mse"],
                wmse=metrics["wmse"],
                damping_factor=lam_next,
                t_acc=t_acc,
                accepted=accepted,
                exhausted=exhausted,
                c_norm=norm,
                gated=(),
                trials=n_trials,
                physical={k: v for k, v in metrics.items() if k.startswith(("E_", "F_"))},
                stop=stop,
            )

        while True:
            loss_t, point = trial(flat, stacked, jnp.asarray(t, self.spec.dtype))
            trials += 1
            decision = controller.trial(
                loss0, float(loss_t), sigma, lam, t, retries, u_dd, lam_scale
            )

            if decision.accept:
                lam_next = float(decision.lam_next if decision.lam_next is not None else lam)
                logs = _logs(point, lam_next, True, False, t)

                return (
                    TrainState(
                        flat=point, lam=lam_next, epoch=state.epoch + 1,
                        loss=logs.loss,
                    ),
                    logs,
                )

            if decision.exhausted:
                lam_next = controller.increase(lam)
                stop = "lam_max" if lam_next >= controller.cfg.lam_max else None
                logs = _logs(flat, lam_next, False, True, 0.0, stop)

                return (
                    TrainState(
                        flat=flat, lam=lam_next, epoch=state.epoch + 1,
                        loss=logs.loss,
                    ),
                    logs,
                )

            t = float(decision.t_next) if decision.t_next is not None else t
            retries += 1

    def tail_norm_ratio(self, logs: EpochLogs) -> Optional[float]:
        """``||c_K|| / K! / ||c_1||`` -- how much the top order contributed."""
        if len(logs.c_norm) < 2 or logs.c_norm[0] == 0.0:
            return None

        order = len(logs.c_norm)

        return logs.c_norm[-1] / factorial(order) / logs.c_norm[0]


# --------------------------------------------------------------------------- #
# metrics of an arbitrary batch (validation / test)
# --------------------------------------------------------------------------- #
def evaluate(
    spec: ParamSpec,
    flat: jax.Array,
    x: np.ndarray,
    y: np.ndarray,
    sample_weight: Optional[np.ndarray] = None,
    e_unit: Optional[float] = None,
    scale: Optional[float] = None,
    force_spec: Optional[ForceSpec] = None,
    f_unit: Optional[float] = None,
) -> Dict[str, float]:
    """Same metrics as :meth:`Trainer._metrics`, for any batch.

    ``sample_weight`` must already be mean-1 normalised on *this* batch (the
    session does that per split), so ``loss == 0.5 * wmse``.
    """
    xj = jnp.asarray(x, dtype=spec.dtype)
    yj = jnp.asarray(y, dtype=spec.dtype)
    sw = F.normalise_sample_weight(
        None if sample_weight is None else jnp.asarray(sample_weight, dtype=spec.dtype),
        spec.dtype,
    )

    e = yj - F.predict(spec.from_flat(flat), spec, xj, force_spec=force_spec)
    e2 = jnp.square(e)

    mse = float(jnp.mean(e2))
    if sw is None:
        wmse = mse
    else:
        wmse = float(jnp.sum(e2 * sw) / (jnp.sum(sw) * e2.shape[1]))
    n_res = float(e.size)
    s = (1.0 / n_res) if scale is None else float(scale)
    r = e if sw is None else e * jnp.sqrt(sw)
    loss = 0.5 * s * float(jnp.sum(jnp.square(r)))

    out = {"loss": loss, "mse": mse, "wmse": wmse}

    if e_unit is not None:
        e_energy = e[:, :1] if force_spec is not None else e
        out["E_MAE"] = float(jnp.mean(jnp.abs(e_energy))) * e_unit
        out["E_RMSE"] = float(jnp.sqrt(jnp.mean(jnp.square(e_energy)))) * e_unit

    if force_spec is not None and f_unit is not None:
        e_force = e[:, 1:]
        out["F_MAE(meV/A)"] = float(jnp.mean(jnp.abs(e_force))) * f_unit
        out["F_RMSE(meV/A)"] = float(jnp.sqrt(jnp.mean(jnp.square(e_force)))) * f_unit

    return out


# --------------------------------------------------------------------------- #
# session: workspace artifacts, checkpoints, early stopping
# --------------------------------------------------------------------------- #
@dataclass
class SessionResult:
    """Everything a caller needs after :meth:`TrainingSession.run`."""

    state: TrainState
    logs: List[EpochLogs]
    val: List[Dict[str, float]]
    best_val: float
    best_epoch: int
    stopped: str
    workdir: Optional[str] = None
    checkpoints: Tuple[str, ...] = ()
    last_checkpoint: Optional[str] = None


#: the metrics the 2.x Keras ``verbose=2`` line carried, in that order
_EPOCH_METRICS = (
    ("loss", "loss"),
    ("mse", "mse"),
    ("E_MAE", "E_MAE(meV)"),
    ("E_RMSE", "E_RMSE(meV)"),
)


def _format_epoch_line(
    logs: EpochLogs,
    record: Dict[str, float],
    epochs: int,
    improved: bool,
    seconds: float,
    stop: Optional[str],
) -> str:
    """One stdout line per epoch -- the v2 ``verbose=2`` metric block.

    The metric names and order follow the Keras line the 2.x engine printed
    (``loss``, ``mse``, ``E_MAE(meV)``, ``E_RMSE(meV)``, ``wmse``, then the
    ``val_*`` twins); the RNC diagnostics (``trials``, ``damp``, ``t``) are
    appended after them.  ``*`` marks a new best checkpoint -- the same
    condition that writes one.
    """
    parts = [f"  [{'EPOCH':^10}] {logs.epoch:>5d}/{epochs}"]

    for prefix in ("", "val_"):
        for key, label in _EPOCH_METRICS:
            name = f"{prefix}{key}"

            if name in record:
                parts.append(f"{prefix}{label}: {record[name]:.4e}")

        for extra in ("F_MAE(meV/A)", "F_RMSE(meV/A)"):
            name = f"{prefix}{extra}"

            if name in record:
                parts.append(f"{name}: {record[name]:.4e}")

        name = f"{prefix}wmse"

        if name in record:
            parts.append(f"{name}: {record[name]:.4e}")

    parts += [
        f"trials: {logs.trials}",
        f"damp: {logs.damping_factor:.1e}",
        f"t: {seconds:.2f}s",
    ]

    line = " - ".join(parts)

    if improved:
        line += "  *"

    if stop is not None:
        line += f"  stop: {stop}"

    return line


class TrainingSession:
    """Drive the epoch loop and maintain the on-disk workspace contract.

    Artifacts written under ``workdir`` (all optional, controlled by ``workdir``
    being set):

    * ``train_idx.txt`` / ``valid_idx.txt`` / ``test_idx.txt`` -- one index per
      line, ``%d`` format (read back by ``cqpes test``);
    * ``train.json`` -- ``asdict`` of the ``TrainConfig`` handed in (the same
      shape ``ExperimentWorkspace.backup_artifacts`` writes);
    * ``ckpt/<prefix>_epoch_{:04d}_val_mse_{val_wmse:.5e}.weights.h5`` -- one
      file per *improvement*, i.e. Keras' ``save_best_only`` naming, which is
      what ``utils.train.find_best_checkpoint`` (natsorted -> last) expects;
    * ``log/metrics.jsonl`` -- one JSON object per epoch (the v3 replacement for
      TensorBoard; same field names as ``EpochLogs.as_dict``).
    """

    def __init__(
        self,
        spec: ParamSpec,
        x: np.ndarray,
        y: np.ndarray,
        train_idx: np.ndarray,
        valid_idx: Optional[np.ndarray] = None,
        test_idx: Optional[np.ndarray] = None,
        sample_weight: Optional[np.ndarray] = None,
        cfg: Optional[D.MinimizeConfig] = None,
        workdir: Optional[str] = None,
        epochs: int = 1000,
        patience: int = 0,
        e_unit: Optional[float] = None,
        train_config: Optional[Any] = None,
        save_checkpoints: bool = True,
        save_last: bool = False,
        progress: bool = True,
        ckpt_prefix: str = "model",
        freeze: Optional[np.ndarray] = None,
        force_spec: Optional[ForceSpec] = None,
        f_unit: Optional[float] = None,
        init_seed: Optional[int] = None,
    ) -> None:
        self.spec = spec
        self.cfg = cfg or D.MinimizeConfig()
        self.workdir = None if workdir is None else os.path.abspath(workdir)
        self.epochs = int(epochs)
        self.patience = int(patience)
        self.progress = bool(progress)
        self.e_unit = e_unit
        self.force_spec = force_spec
        self.f_unit = f_unit
        self.init_seed = init_seed
        self.save_checkpoints = bool(save_checkpoints)
        self.save_last = bool(save_last)
        self.ckpt_prefix = ckpt_prefix

        self.train_idx = np.asarray(train_idx, dtype=np.int64)
        self.valid_idx = (
            None if valid_idx is None else np.asarray(valid_idx, dtype=np.int64)
        )
        self.test_idx = None if test_idx is None else np.asarray(test_idx, dtype=np.int64)

        x = np.asarray(x, dtype=np.float64)
        y = np.asarray(y, dtype=np.float64)
        w = None if sample_weight is None else np.asarray(sample_weight, dtype=np.float64)

        self.splits = {
            "train": self.train_idx,
            "valid": self.valid_idx,
            "test": self.test_idx,
        }

        # per-split mean-1 weights: only ratios matter, and it makes
        # `loss == 0.5 * wmse` hold on every split
        self.weights = {}
        for name, idx in self.splits.items():
            if idx is None:
                self.weights[name] = None
            elif w is None or idx.size == 0:
                self.weights[name] = np.ones((idx.size, 1))
            else:
                sub = w[idx].reshape(-1, 1)
                self.weights[name] = sub / max(float(sub.mean()), 1e-300)

        self.trainer = Trainer(
            spec,
            x[self.train_idx],
            y[self.train_idx],
            sample_weight=self.weights["train"],
            cfg=self.cfg,
            e_unit=e_unit,
            freeze=freeze,
            force_spec=force_spec,
            f_unit=f_unit,
        )

        self._x = x
        self._y = y
        self._train_config = train_config
        self.monitor = "val_wmse" if self.valid_idx is not None else "wmse"

        if self.workdir is not None:
            self._write_workspace()

    # ------------------------------------------------------------------ #
    # workspace
    # ------------------------------------------------------------------ #
    def _write_workspace(self) -> None:
        assert self.workdir is not None

        os.makedirs(self.workdir, exist_ok=True)
        os.makedirs(os.path.join(self.workdir, "ckpt"), exist_ok=True)
        os.makedirs(os.path.join(self.workdir, "log"), exist_ok=True)

        for name, idx in self.splits.items():
            if idx is None:
                continue

            np.savetxt(
                os.path.join(self.workdir, f"{name}_idx.txt"), idx, fmt="%d"
            )

        if self._train_config is not None:
            with open(os.path.join(self.workdir, "train.json"), "w") as f:
                json.dump(asdict(self._train_config), f, indent=4)

    def _checkpoint_path(self, epoch: int, value: float) -> str:
        assert self.workdir is not None

        return os.path.join(
            self.workdir,
            "ckpt",
            f"{self.ckpt_prefix}_epoch_{epoch:04d}"
            f"_val_mse_{value:.5e}.weights.h5",
        )

    def _last_checkpoint_path(self) -> str:
        assert self.workdir is not None
        return os.path.join(
            self.workdir,
            "ckpt",
            f"{self.ckpt_prefix}_last.weights.h5",
        )

    # ------------------------------------------------------------------ #
    # run
    # ------------------------------------------------------------------ #
    def run(
        self,
        params: Optional[Params] = None,
    ) -> SessionResult:
        """Run up to ``epochs`` LM iterations, returning the best weights."""
        import cqpes.rnc.io as IO

        state = self.trainer.initial_state(params, init_seed=self.init_seed)
        logs: List[EpochLogs] = []
        val: List[Dict[str, float]] = []
        checkpoints: List[str] = []

        best_value = float("inf")
        best_flat = state.flat
        best_epoch = 0
        since_best = 0
        stopped = "epochs"

        log_path = (
            None
            if self.workdir is None
            else os.path.join(self.workdir, "log", "metrics.jsonl")
        )
        log_file = open(log_path, "a") if log_path is not None else None

        try:
            for _ in range(self.epochs):
                t_start = time.perf_counter()
                state, epoch_logs = self.trainer.epoch(state)
                epoch_seconds = time.perf_counter() - t_start
                logs.append(epoch_logs)

                record: Dict[str, float] = dict(epoch_logs.as_dict())

                if self.valid_idx is not None:
                    metrics = evaluate(
                        self.spec,
                        state.flat,
                        self._x[self.valid_idx],
                        self._y[self.valid_idx],
                        self.weights["valid"],
                        e_unit=self.e_unit,
                        force_spec=self.force_spec,
                        f_unit=self.f_unit,
                    )
                    val.append(metrics)
                    record.update({f"val_{k}": v for k, v in metrics.items()})
                    record["val_wmse"] = metrics["wmse"]
                    value = metrics["wmse"]
                else:
                    value = epoch_logs.wmse

                if log_file is not None:
                    log_file.write(json.dumps({"epoch": epoch_logs.epoch, **record}) + "\n")
                    log_file.flush()

                improved = value < best_value

                if improved:
                    best_value = float(value)
                    best_flat = state.flat
                    best_epoch = epoch_logs.epoch
                    since_best = 0

                    if self.workdir is not None and self.save_checkpoints:
                        path = self._checkpoint_path(epoch_logs.epoch, best_value)
                        IO.save_keras_checkpoint(
                            {
                                k: np.asarray(v)
                                for k, v in self.spec.from_flat(state.flat).items()
                            },
                            self.spec,
                            path,
                            force_wrapped=(self.force_spec is not None),
                        )
                        checkpoints.append(path)
                else:
                    since_best += 1

                if self.progress:
                    print(
                        _format_epoch_line(
                            epoch_logs,
                            record,
                            epochs=self.epochs,
                            improved=improved,
                            seconds=epoch_seconds,
                            stop=epoch_logs.stop,
                        ),
                        flush=True,
                    )

                if epoch_logs.stop is not None:
                    stopped = epoch_logs.stop
                    break

                if self.patience > 0 and since_best >= self.patience:
                    stopped = "patience"
                    break
        finally:
            if log_file is not None:
                log_file.close()

        last_checkpoint: Optional[str] = None
        if self.workdir is not None and self.save_checkpoints and self.save_last and logs:
            last_checkpoint = self._last_checkpoint_path()
            IO.save_keras_checkpoint(
                {
                    k: np.asarray(v)
                    for k, v in self.spec.from_flat(state.flat).items()
                },
                self.spec,
                last_checkpoint,
                force_wrapped=(self.force_spec is not None),
            )

        # Keras' `restore_best_weights=True`: the returned state is the best one
        if best_epoch != 0 and np.any(np.asarray(best_flat) != np.asarray(state.flat)):
            state = TrainState(
                flat=best_flat,
                lam=state.lam,
                epoch=state.epoch,
                loss=self.trainer._metrics(best_flat)["loss"],
            )

        return SessionResult(
            state=state,
            logs=logs,
            val=val,
            best_val=best_value,
            best_epoch=best_epoch,
            stopped=stopped,
            workdir=self.workdir,
            checkpoints=tuple(checkpoints),
            last_checkpoint=last_checkpoint,
        )
