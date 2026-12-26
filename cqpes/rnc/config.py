"""Configuration schema of the RNC-LM engine (M3, "fields first").

The engine keeps the *config key* ``"rnc-lm"`` but the field set is rebuilt
around what the JAX engine actually needs.  Three rules:

* **keep** a field name when its meaning has not changed
  (``rnc_order``, ``eta_acc``, ``max_t_retries``, ``adaptive_scaling``,
  ``fletcher``);
* **rename** when the meaning survived but the name was tied to the old
  implementation (``jacobian_max_num_rows`` -> ``gn_chunk``,
  ``lambda_min`` -> ``lambda_floor``; the old names are accepted as aliases
  with a ``DeprecationWarning``);
* **hard-error** when the old field cannot mean anything any more
  (``fd_h_rel`` -- the engine has exact Taylor coefficients, not finite
  differences).

Two parsing modes exist because ``TrainConfig.from_json`` serves two very
different inputs:

* ``strict=True`` -- a hand-written ``train.json``: unknown or removed fields
  are errors (a silently dropped ``rnc_order`` would make the user believe they
  are running a 4th-order curve);
* ``strict=False`` -- a *workspace snapshot* written by ``asdict(TrainConfig)``
  in an older version: removed fields are dropped with a warning.  Hard errors
  here would make every pre-3.0 workspace unreadable by ``export``/``test``/
  ``transfer``.

This module is framework free (no jax, no TF): it produces
:class:`cqpes.rnc.driver.MinimizeConfig` / :class:`cqpes.rnc.controller.ControllerConfig`
and nothing else.
"""

from __future__ import annotations

import numbers
import warnings
from dataclasses import asdict, dataclass, fields
from typing import TYPE_CHECKING, Any, Dict, Mapping, Optional, Sequence, Tuple, Union

if TYPE_CHECKING:  # pragma: no cover - typing only
    from .controller import ControllerConfig
    from .driver import MinimizeConfig

__all__ = [
    "RNCConfig",
    "ALIASES",
    "REMOVED",
    "UNSUPPORTED",
    "CAP_INDEX_NOTE",
    "DEFAULT_GN_TARGET_ROWS",
    "DEFAULT_LOW_MEMORY_PARAMS",
    "gates_anything",
    "normalise_caps",
    "resolve_gn_chunk",
    "resolve_low_memory",
]

#: target residual rows per Gauss-Newton accumulation chunk when `gn_chunk="auto"`
DEFAULT_GN_TARGET_ROWS: int = 2048

#: free-parameter threshold at which `low_memory="auto"` enables the staged
#: donated-buffer compiled RNC-LM path (~2.0 GiB per FP64 (P, P) normal matrix)
DEFAULT_LOW_MEMORY_PARAMS: int = 16384


def resolve_low_memory(
    low_memory: Union[bool, str],
    n_free_params: int,
) -> bool:
    """Resolve ``low_memory`` (``"auto"`` | ``True`` | ``False``) to a boolean.

    * ``"auto"`` -> ``True`` when ``n_free_params >= DEFAULT_LOW_MEMORY_PARAMS``
      (16384, where one FP64 normal matrix exceeds 2 GiB);
    * ``True`` / ``False`` -> used verbatim.
    """
    if isinstance(low_memory, bool):
        return low_memory
    if isinstance(low_memory, str):
        if low_memory.strip().lower() == "auto":
            return int(n_free_params) >= DEFAULT_LOW_MEMORY_PARAMS
    raise ValueError(
        f"low_memory must be 'auto', True, or False, got {low_memory!r}"
    )


def resolve_gn_chunk(
    gn_chunk: Optional[Union[int, str]],
    n_residuals_per_sample: int = 1,
) -> Optional[int]:
    """Resolve ``gn_chunk`` to a concrete per-sample chunk size (or ``None``).

    * ``"auto"`` -> ``max(1, DEFAULT_GN_TARGET_ROWS // n_residuals_per_sample)``
      (2048 samples for energy-only; scales down automatically when forces add
      ``3 * N_atoms`` residuals per sample so memory stays bounded);
    * positive ``int`` -> used verbatim;
    * ``None`` -> explicit full-batch Jacobian in memory.
    """
    if gn_chunk is None:
        return None
    if isinstance(gn_chunk, str):
        if gn_chunk.strip().lower() == "auto":
            rows_per_sample = max(1, int(n_residuals_per_sample))
            return max(1, DEFAULT_GN_TARGET_ROWS // rows_per_sample)
        raise ValueError(
            f"gn_chunk must be 'auto', a positive integer, or None, got {gn_chunk!r}"
        )
    if isinstance(gn_chunk, bool) or not isinstance(gn_chunk, numbers.Integral):
        raise ValueError(
            f"gn_chunk must be 'auto', a positive integer, or None, got {gn_chunk!r}"
        )
    val = int(gn_chunk)
    if val < 1:
        raise ValueError("gn_chunk must be 'auto', a positive integer, or None")
    return val

#: legacy name -> canonical name (accepted with a DeprecationWarning)
ALIASES: Dict[str, str] = {
    "jacobian_max_num_rows": "gn_chunk",
    "lambda_min": "lambda_floor",
}

#: fields that no longer have a meaning (strict: error, lenient: dropped)
REMOVED: Dict[str, str] = {
    "fd_h_rel": (
        "the engine uses exact Taylor-mode coefficients (jax.experimental.jet), "
        "so there is no finite-difference step to tune"
    ),
}

#: field -> {legacy value: reason} (accepted only with the listed values)
UNSUPPORTED: Dict[str, Dict[str, str]] = {
    "step_control": {
        "classic": (
            "the RNC engine only implements the trust-ratio step control; for "
            "classic LM keep the 'lm' key (upstream tf_levenberg_marquardt)"
        )
    },
    "solve_method": {
        "solve": "the engine always factors G with Cholesky (factorization reuse)",
        "lstsq": "the engine always factors G with Cholesky (factorization reuse)",
    },
}

ORDERS = range(1, 7)


#: how a per-order cap table is indexed.  This module is the only framework-free
#: place both the schema and the numerical layers can import, so the wording
#: lives here and `geometry` / `trainer` import it (the reverse import would drag
#: jax into the config parser).
CAP_INDEX_NOTE = (
    "the table is indexed by n-1 (entry n-1 caps order n, entry 0 is a "
    "placeholder for the always-uncapped order 1)"
)


def normalise_caps(caps: Any, order: int) -> Optional[Tuple[float, ...]]:
    """Normalise an ``alpha_gn`` value to a ``(None | tuple[float, ...])`` table.

    A scalar is broadcast to every order ``n >= 2`` (plus the index-0
    placeholder), a 1-element sequence is read as that scalar, and any other
    length is padded / truncated to ``order`` -- both with a ``UserWarning``
    (``DeprecationWarning`` is hidden outside ``__main__``, which would make the
    correction silent).  Lives in ``__post_init__`` rather than in
    :meth:`RNCConfig.from_dict` so that direct construction, JSON parsing and
    workspace snapshots all see the same table.
    """
    if caps is None:
        return None

    # `bool` is an `int` subclass and a str is a sequence of characters: both
    # used to slip through (True -> cap 1, "0.5" -> "could not convert '.')")
    if isinstance(caps, bool) or isinstance(caps, (str, bytes, bytearray)):
        raise TypeError(
            "alpha_gn must be a number or a sequence of numbers, got "
            f"{type(caps).__name__} ({caps!r})"
        )

    if isinstance(caps, numbers.Real):  # covers int/float and numpy scalars
        return (float(caps),) * max(order, 1)

    try:
        items = tuple(caps)
    except TypeError:
        raise TypeError(
            "alpha_gn must be a number or a sequence of numbers, got "
            f"{type(caps).__name__}"
        ) from None

    bad = [type(c).__name__ for c in items if isinstance(c, bool)
           or not isinstance(c, numbers.Real)]

    if bad:
        raise TypeError(
            f"alpha_gn entries must be numbers, got {bad}"
        )

    table = tuple(float(c) for c in items)

    if len(table) == 1 and order > 1:
        warnings.warn(
            f"rnc-lm: 'alpha_gn' given as a 1-element sequence {table}: read "
            "as the scalar (all orders). Use a scalar or a full per-order list "
            "to silence this warning.",
            UserWarning,
            stacklevel=3,
        )

        return table * max(order, 1)

    if len(table) != order:
        warnings.warn(
            f"rnc-lm: 'alpha_gn' has {len(table)} entries but rnc_order is "
            f"{order}; {CAP_INDEX_NOTE}. "
            + (
                f"Padding with {order - len(table)} zeros "
                f"(orders {len(table) + 1}..{order} uncapped)."
                if len(table) < order
                else "Ignoring the extra entries."
            ),
            UserWarning,
            stacklevel=3,
        )

        return (table + (0.0,) * order)[:order]

    return table


def gates_anything(caps: Optional[Sequence[float]], order: int) -> bool:
    """Whether a cap table can gate *anything* at this order.

    Only orders ``n >= 2`` are capped (``caps[n-1]``), so the index-0
    placeholder never counts and a table at ``order == 1`` is inert whatever it
    contains.  This is the single predicate shared by the two places that must
    agree: :meth:`RNCConfig.__post_init__` (which switches ``jit`` off) and
    ``Trainer._ensure_jit`` (which refuses a gated table).  Keeping two copies
    of it is what produced a config that parsed cleanly and then raised on the
    first epoch.
    """
    if caps is None or int(order) < 2:
        return False

    entries = tuple(caps)

    return any(float(c) > 0.0 for c in entries[1:])


@dataclass(frozen=True)
class RNCConfig:
    """Canonical ``"rnc-lm"`` schema.

    Attributes:
        rnc_order: truncation order ``K`` of the RNC curve (1..6).  ``1`` is the
            plain LM step realized with the trust-ratio step control.
        accept: ``"strict"`` (paper: ``rho > eta_acc``) or ``"any_decrease"``
            (any real loss decrease; what the TF engine did for ``K = 1``).
        eta_acc: acceptance threshold for the trust ratio.
        beta_min, beta_max: curve-length contraction bounds (Eq. 38).
        max_t_retries: curve-length trials per direction before damping grows.
        inc_factor, dec_factor: damping factors (paper Eq. 40 uses 2 and 3).
        t_guess: ``"one"`` follows the paper (each new curve is first tried at
            t = 1); ``"quadratic"`` predicts the curve length from the
            objective's Taylor coefficients before the first trial (what the
            v2.4 engine did: fewer wasted curve evaluations, slightly different
            step).
        t_guess_floor: lower bound of that prediction.
        lambda_floor: floor of the ``lambda / dec_factor`` branch.
        lambda_hard_min: hard lower bound of ``lambda``; ``None`` (the default)
            automatically tracks ``min(lambda_floor / 100, 1e-10)`` so tuning
            ``lambda_floor`` never requires updating a second bound.
        lambda_max: upper bound; reaching it stops the fit.
        lam0: initial damping factor.
        adaptive_scaling: measure ``lambda`` in units of ``max(diag(J^T J))``.
        fletcher: use ``D = diag(J^T J)`` instead of ``D = I``.
        gn_scale: multiplier of ``J^T J`` and the right-hand side; ``None``
            means ``1/M`` (objective ``1/2 mean(r^2)``), ``1.0`` means the
            paper's ``C = 1/2 ||r||^2``.
        gn_chunk: sample chunk size used when accumulating ``J^T J``.  ``"auto"``
            (the default) targets ``2048`` residual rows per chunk (2048 samples
            for energy-only, scaled down automatically for force-aided fits); a
            positive integer sets the chunk size directly; ``None`` keeps the
            whole Jacobian in memory.
        jit: compile the heavy part of an epoch (assembly + coefficient
            recursion + trial loss); several times faster.  It computes the
            same quantities as the eager path -- the same ``sigma``,
            ``loss_t``, ``lam_scale`` and the same stopping criteria -- but the
            two are **not** bit-identical over long runs: XLA and the eager
            lowering sum in different orders (~1e-7 relative on ``loss_t``), and
            a trust ratio sitting on a ``rho`` threshold can then send
            ``lambda`` down a different branch.  Short runs agree to roundoff
            (pinned by a test); for bit-reproducible trajectories use
            ``jit=False``.  A positive ``alpha_gn`` or ``fletcher=True``
            switches ``jit`` off automatically (with a warning): the jit path
            cannot do the gating bookkeeping and needs ``D = I``.
        low_memory: staged donated-buffer compiled execution for large
            parameter counts (``"auto"`` | ``True`` | ``False``).  ``"auto"``
            (the default) enables the 4-stage donated pipeline whenever the
            number of free parameters reaches ``DEFAULT_LOW_MEMORY_PARAMS``
            (16384), splitting normal-equation accumulation, remainder update,
            in-place diagonal damping + Cholesky, and RNC back-substitution
            across donated buffers while passing training arrays as explicit
            arguments instead of compile-time constants.  ``True`` forces the
            staged path for any ``solve_kind="normal"`` jitted run; ``False``
            keeps the single-JIT monolithic direction graph.
        alpha_gn: optional per-order norm cap of ``||c_n|| / n!`` relative to
            ``||c_1||``.  A scalar applies to every order ``n >= 2``; a sequence
            is indexed by ``n - 1`` (entry 0 is a placeholder, 0 disables the
            cap of that order) and is normalised to ``rnc_order`` entries.  Off by default: an
            ill-conditioned ``G`` can amplify ``b_n`` along near-null
            directions, but the cap also limits the benefit of high orders.
    """

    rnc_order: int = 2
    accept: str = "strict"
    eta_acc: float = 0.1
    beta_min: float = 0.3
    beta_max: float = 0.5
    max_t_retries: int = 3
    inc_factor: float = 2.0
    dec_factor: float = 3.0
    t_guess: str = "one"
    t_guess_floor: float = 0.05
    lambda_floor: float = 1e-8
    lambda_hard_min: Optional[float] = None
    lambda_max: float = 1e10
    lam0: float = 1e-3
    adaptive_scaling: bool = True
    fletcher: bool = False
    gn_scale: Optional[float] = None
    gn_chunk: Optional[Union[int, str]] = "auto"
    jit: bool = True
    low_memory: Union[bool, str] = "auto"
    alpha_gn: Optional[Tuple[float, ...]] = None

    # ------------------------------------------------------------------ #
    # validation
    # ------------------------------------------------------------------ #
    def __post_init__(self) -> None:
        if not isinstance(self.rnc_order, int) or self.rnc_order not in ORDERS:
            raise ValueError(
                f"rnc_order must be an integer in {list(ORDERS)}, got {self.rnc_order!r}"
            )

        if self.accept not in ("strict", "any_decrease"):
            raise ValueError(
                f"accept must be 'strict' or 'any_decrease', got {self.accept!r}"
            )

        if self.eta_acc < 0.0:
            raise ValueError(f"eta_acc must be >= 0, got {self.eta_acc}")

        if not 0.0 < self.beta_min < self.beta_max < 1.0:
            raise ValueError(
                "beta bounds must satisfy 0 < beta_min < beta_max < 1, got "
                f"{self.beta_min} / {self.beta_max}"
            )

        if self.max_t_retries < 0:
            raise ValueError("max_t_retries must be >= 0")

        if self.t_guess not in ("one", "quadratic"):
            raise ValueError(
                f"t_guess must be 'one' or 'quadratic', got {self.t_guess!r}"
            )

        if not 0.0 < self.t_guess_floor < 1.0:
            raise ValueError("t_guess_floor must be in (0, 1)")

        if self.inc_factor <= 1.0 or self.dec_factor <= 1.0:
            raise ValueError(
                "inc_factor and dec_factor must be > 1 (they are multipliers / "
                f"divisors of lambda), got {self.inc_factor} / {self.dec_factor}"
            )

        if self.lam0 < 0.0:
            raise ValueError("lam0 must be non-negative")

        if self.lambda_floor < 0.0:
            raise ValueError(
                f"lambda_floor must be non-negative, got {self.lambda_floor}"
            )

        if self.lambda_hard_min is None:
            auto_hard_min = min(float(self.lambda_floor) / 100.0, 1e-10)
            object.__setattr__(self, "lambda_hard_min", auto_hard_min)

        if not 0.0 <= self.lambda_hard_min <= self.lambda_floor <= self.lambda_max:
            raise ValueError(
                "lambda bounds must satisfy 0 <= lambda_hard_min <= lambda_floor "
                f"<= lambda_max, got {self.lambda_hard_min} / {self.lambda_floor} "
                f"/ {self.lambda_max}"
            )

        if self.gn_scale is not None and self.gn_scale <= 0.0:
            raise ValueError("gn_scale must be positive or None")

        if self.gn_chunk is not None:
            if isinstance(self.gn_chunk, str):
                if self.gn_chunk.strip().lower() != "auto":
                    raise ValueError(
                        "gn_chunk must be 'auto', a positive integer, or None, "
                        f"got {self.gn_chunk!r}"
                    )
                object.__setattr__(self, "gn_chunk", "auto")
            elif isinstance(self.gn_chunk, bool) or not isinstance(
                self.gn_chunk, numbers.Integral
            ) or int(self.gn_chunk) < 1:
                raise ValueError(
                    "gn_chunk must be 'auto', a positive integer, or None"
                )
            else:
                object.__setattr__(self, "gn_chunk", int(self.gn_chunk))

        if isinstance(self.low_memory, bool):
            pass
        elif isinstance(self.low_memory, str) and self.low_memory.strip().lower() == "auto":
            object.__setattr__(self, "low_memory", "auto")
        else:
            raise ValueError(
                f"low_memory must be 'auto', True, or False, got {self.low_memory!r}"
            )

        # normalise here (not in `from_dict`) so that direct construction, JSON
        # parsing and snapshots all produce the same table -- and so that a
        # scalar cannot reach the checks below as a non-iterable float
        caps = normalise_caps(self.alpha_gn, self.rnc_order)

        if caps is not None:
            if any(c < 0.0 for c in caps):
                raise ValueError("alpha_gn entries must be non-negative")

            # (`normalise_caps` guarantees the length; `geometry` re-checks it
            # for callers that bypass this schema)
            object.__setattr__(self, "alpha_gn", caps)

        # `jit` is only a speed switch; it must never make a documented field
        # unusable.  The jitted epoch cannot do the per-order gating bookkeeping
        # and Woodbury needs `D = I`, so it silently steps aside instead of
        # raising on the first epoch (after the workspace was already created).
        # `gates_anything` is shared with `Trainer._ensure_jit`: two copies of
        # this predicate let `jit` stay on for tables the trainer then refused.
        caps_gate = gates_anything(caps, self.rnc_order)

        if self.jit and (caps_gate or self.fletcher):
            reason = (
                "alpha_gn (per-order gating is Python-level)"
                if caps_gate
                else "fletcher (its D = diag(J^T J) breaks the Woodbury identity)"
            )
            warnings.warn(
                f"rnc-lm: jit=True is not compatible with {reason}; "
                "falling back to jit=False (it is only a speed switch).",
                UserWarning,
                stacklevel=2,
            )
            # frozen dataclass: normalising in __post_init__ is the sanctioned
            # escape hatch, and it keeps the *effective* value in snapshots
            object.__setattr__(self, "jit", False)

    # ------------------------------------------------------------------ #
    # conversions
    # ------------------------------------------------------------------ #
    def to_controller(self) -> "ControllerConfig":
        # imported here so that `cqpes.types.train` can parse a config without
        # pulling jax in (this module stays framework free)
        from .controller import ControllerConfig

        return ControllerConfig(
            accept=self.accept,  # type: ignore[arg-type]
            eta_acc=self.eta_acc,
            beta_min=self.beta_min,
            beta_max=self.beta_max,
            max_t_retries=self.max_t_retries,
            inc_factor=self.inc_factor,
            dec_factor=self.dec_factor,
            t_guess=self.t_guess,
            t_guess_floor=self.t_guess_floor,
            lam_floor=self.lambda_floor,
            lam_min=self.lambda_hard_min,
            lam_max=self.lambda_max,
        )

    def to_minimize(self, n_residuals_per_sample: int = 1) -> "MinimizeConfig":
        from .driver import MinimizeConfig

        return MinimizeConfig(
            order=self.rnc_order,
            lam0=self.lam0,
            controller=self.to_controller(),
            fletcher=self.fletcher,
            adaptive_scaling=self.adaptive_scaling,
            scale=self.gn_scale,
            alpha_n=self.alpha_gn,
            gn_chunk=resolve_gn_chunk(
                self.gn_chunk,
                n_residuals_per_sample=n_residuals_per_sample,
            ),
            jit=self.jit,
            low_memory=self.low_memory,
        )

    def to_dict(self) -> Dict[str, Any]:
        """Canonical names only (aliases never leak into a new snapshot)."""
        out = asdict(self)

        if out["alpha_gn"] is not None:
            out["alpha_gn"] = list(out["alpha_gn"])

        return out

    # ------------------------------------------------------------------ #
    # parsing
    # ------------------------------------------------------------------ #
    @classmethod
    def from_dict(
        cls,
        raw: Optional[Mapping[str, Any]],
        strict: bool = True,
    ) -> "RNCConfig":
        """Parse a ``"rnc-lm"`` block.

        Args:
            raw: the JSON/dict block (``None`` or ``{}`` -> defaults).
            strict: hand-written config (errors on unknown/removed fields) vs
                workspace snapshot (drops them with a warning).

        Raises:
            ValueError: unknown field in strict mode, a removed field in strict
                mode, or a legacy value with no equivalent in the new engine.
        """
        raw = dict(raw or {})
        kwargs: Dict[str, Any] = {}

        # legacy names first, so a canonical name always wins
        for legacy, canonical in ALIASES.items():
            if legacy in raw:
                value = raw.pop(legacy)

                if canonical in raw:
                    warnings.warn(
                        f"rnc-lm: both '{legacy}' (legacy) and '{canonical}' "
                        f"given; '{canonical}' wins",
                        DeprecationWarning,
                        stacklevel=2,
                    )
                    continue

                warnings.warn(
                    f"rnc-lm: '{legacy}' is deprecated, use '{canonical}'",
                    DeprecationWarning,
                    stacklevel=2,
                )
                raw[canonical] = value

        # legacy K=2-only gate -> per-order caps
        if "alpha_ga" in raw:
            alpha_ga = float(raw.pop("alpha_ga"))
            warnings.warn(
                "rnc-lm: 'alpha_ga' is deprecated, use 'alpha_gn' (scalar or "
                "per-order list); the legacy value is applied to order 2 only",
                DeprecationWarning,
                stacklevel=2,
            )

            if "alpha_gn" not in raw:
                # `caps[n - 1]` applies to order `n`, so the legacy K=2 gate
                # lives at index 1: the list must always have room for it, even
                # when `rnc_order` is 1 (inert) or 2 (the default, where the
                # old `max(order - 1, 1)` length raised IndexError).
                order = int(raw.get("rnc_order", cls.rnc_order))
                caps = [0.0] * max(order, 1)

                if len(caps) > 1:  # K = 1 has no c_2: the gate is inert
                    caps[1] = alpha_ga

                raw["alpha_gn"] = caps

        # fields that cannot mean anything any more
        for name, reason in REMOVED.items():
            if name not in raw:
                continue

            if strict:
                raise ValueError(
                    f"rnc-lm: field '{name}' was removed ({reason}). "
                    "Delete it from the config."
                )

            warnings.warn(
                f"rnc-lm: ignoring removed field '{name}' ({reason})",
                DeprecationWarning,
                stacklevel=2,
            )
            raw.pop(name)

        # legacy *values* without an equivalent: an error when training (the
        # caller asked for something this engine cannot do), a warning when
        # reading a snapshot (the value is irrelevant for export/test)
        for name, mapping in UNSUPPORTED.items():
            if name not in raw:
                continue

            value = raw.pop(name)

            if str(value) not in mapping:
                continue

            reason = mapping[str(value)]

            if strict:
                raise ValueError(
                    f"rnc-lm: {name}={value!r} is not supported -- {reason}"
                )

            warnings.warn(
                f"rnc-lm: ignoring {name}={value!r} ({reason})",
                DeprecationWarning,
                stacklevel=2,
            )

        valid = {f.name for f in fields(cls)}

        for key, value in raw.items():
            if key not in valid:
                if strict:
                    raise ValueError(
                        f"rnc-lm: unknown field '{key}'. Valid fields: "
                        f"{sorted(valid)}"
                    )

                warnings.warn(
                    f"rnc-lm: ignoring unknown field '{key}'",
                    DeprecationWarning,
                    stacklevel=2,
                )
                continue

            kwargs[key] = value

        # `alpha_gn` is normalised by `__post_init__` (see `normalise_caps`),
        # so direct construction and this parser cannot disagree.

        return cls(**kwargs)

    @classmethod
    def from_json_file(cls, path: str, strict: bool = True) -> "RNCConfig":
        """Read a whole ``train.json`` and pick its ``"rnc-lm"`` block."""
        import json
        import os

        if not os.path.exists(path):
            raise FileNotFoundError(f"Config file not found: {path}")

        with open(path) as f:
            payload = json.load(f)

        block = payload.get("rnc-lm", payload.get("rnc_lm"))

        return cls.from_dict(block, strict=strict)

    @classmethod
    def from_file(cls, path: str, strict: bool = True) -> "RNCConfig":
        """Read a whole ``train.json`` / ``train.toml`` and pick its block."""
        from ..types.config_io import load_config_dict

        payload = load_config_dict(path)
        block = payload.get("rnc-lm", payload.get("rnc_lm"))

        return cls.from_dict(block, strict=strict)

    @classmethod
    def from_toml_file(cls, path: str, strict: bool = True) -> "RNCConfig":
        """Read a TOML config and pick its ``rnc-lm`` block."""
        return cls.from_file(path, strict=strict)
