"""Scalar trust-region / curve-length controller (M2, paper Sec. 4.4).

This module is pure Python: no jax, no numpy, no arrays.  Every decision RNC-LM
makes about a trial point is a function of a handful of scalars, so it can be
unit-tested against Eqs. 33-40 of arXiv:2607.07623 without any model.

Roles of the two knobs (paper Fig. 1 / Table 1):

* ``t`` -- how far along the *constructed* curve to travel.  Shortened first,
  reusing the same curve and the same factorization;
* ``lam`` -- how strongly the Gauss-Newton system is regularized.  Only raised
  once the curve search is exhausted, and then the curve (all ``c_n``) is
  rebuilt.

Deliberate deviations from the paper are exposed as options rather than
hard-coded, because they were validated in production on `cqpes` before the
weighted least-squares change:

* ``accept="any_decrease"`` accepts any real loss decrease instead of the
  ``rho > eta_acc`` gate (the strict gate is meaningful only for K >= 2);
* ``relax_lambda_only_on_full_step`` keeps ``lam`` from collapsing while ``t``
  crawls at its own floor (the "crawl regime" of v2.4).
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Literal, Optional

__all__ = [
    "ControllerConfig",
    "Decision",
    "trust_ratio",
    "next_curve_length",
    "update_lambda",
    "Controller",
]

AcceptPolicy = Literal["strict", "any_decrease"]


@dataclass(frozen=True)
class ControllerConfig:
    """Knobs of the outer loop.

    Attributes:
        accept: ``"strict"`` follows the paper (``rho > eta_acc``);
            ``"any_decrease"`` accepts any ``delta_c > 0``.
        eta_acc: acceptance threshold for the trust ratio.
        beta_min, beta_max: contraction bounds for the interpolated curve
            length (Eq. 38).
        max_t_retries: curve-length trials per constructed direction before
            damping is raised and the curve rebuilt.
        inc_factor, dec_factor: damping factors on increase / decrease.
            Defaults follow the paper's Eq. 40 (``2`` and ``3``); the v2.4
            engine used ``10`` and ``3`` -- pass them explicitly to reproduce
            pre-3.0 behaviour, they are not the default.
        lam_floor: lower bound of the ``lam/3`` branch.
        lam_min, lam_max: hard bounds; ``lam_max`` also stops the fit.
        relax_lambda_only_on_full_step: if an accepted point came from a
            shortened curve, do not relax ``lam``.
    """

    accept: AcceptPolicy = "strict"
    eta_acc: float = 0.1
    beta_min: float = 0.3
    beta_max: float = 0.5
    max_t_retries: int = 3
    inc_factor: float = 2.0
    dec_factor: float = 3.0
    lam_floor: float = 1e-8
    lam_min: float = 1e-10
    lam_max: float = 1e10
    relax_lambda_only_on_full_step: bool = False
    #: curve-length warm start: ``"one"`` (paper: every new curve starts at
    #: t=1) or ``"quadratic"`` (predict t from the objective's Taylor
    #: coefficients before the first trial -- what the v2.4 engine did).
    t_guess: str = "one"
    #: lower bound of the a-priori guess
    t_guess_floor: float = 0.05
    #: safety factor on the predicted minimizer (v2.4 used 0.9)
    t_guess_safety: float = 0.9

    def __post_init__(self) -> None:
        if self.accept not in ("strict", "any_decrease"):
            raise ValueError(f"unknown accept policy {self.accept!r}")
        if not 0.0 < self.beta_min < self.beta_max < 1.0:
            raise ValueError(
                "beta bounds must satisfy 0 < beta_min < beta_max < 1, got "
                f"{self.beta_min} / {self.beta_max}"
            )
        if self.eta_acc < 0.0:
            raise ValueError("eta_acc must be non-negative")

        if self.t_guess not in ("one", "quadratic"):
            raise ValueError(
                f"t_guess must be 'one' or 'quadratic', got {self.t_guess!r}"
            )

        if not 0.0 < self.t_guess_floor < 1.0:
            raise ValueError("t_guess_floor must be in (0, 1)")

        if not 0.0 < self.t_guess_safety <= 1.0:
            raise ValueError("t_guess_safety must be in (0, 1]")


@dataclass(frozen=True)
class Decision:
    """Outcome of one trial point ``t`` (accepted or rejected)."""

    accept: bool
    rho: float
    delta_c: float
    delta_m: float
    t_next: Optional[float] = None
    lam_next: Optional[float] = None
    exhausted: bool = False


def trust_ratio(
    loss0: float,
    loss_t: float,
    sigma: float,
    lam_eff: float,
    t: float,
    u_dd: float = 1.0,
) -> float:
    """``rho(t) = dC / dm`` (Eqs. 33-34).

    ``dm(t) = (t - t^2/2) * sigma + lam_eff * t^2/2 * u_dd`` with
    ``sigma = c_1^T G c_1`` and ``u_dd = c_1^T D c_1``.  Returns ``-inf`` when
    the linear model predicts no decrease (``dm <= 0``), which always counts as
    a rejected trial.
    """
    delta_c = loss0 - loss_t
    delta_m = (t - 0.5 * t * t) * sigma + 0.5 * lam_eff * t * t * u_dd

    return delta_c / delta_m if delta_m > 0.0 else float("-inf")


def next_curve_length(
    phi0: float,
    sigma: float,
    t_j: float,
    phi_t: float,
    cfg: ControllerConfig,
) -> float:
    """Quadratic interpolation along the curve, clipped (Eqs. 36-38).

    ``q(t) = phi0 - sigma t + ((phi(t_j) - phi0 + sigma t_j) / t_j^2) t^2`` has
    the minimizer ``sigma t_j^2 / (2 [phi(t_j) - phi0 + sigma t_j])``.  The
    result is clipped to ``[beta_min t_j, beta_max t_j]``; a degenerate
    denominator (the model already predicts the observed value) falls back to
    the maximum allowed contraction.
    """
    denominator = 2.0 * (phi_t - phi0 + sigma * t_j)

    if denominator > 0.0:
        t_next = sigma * t_j * t_j / denominator
    else:
        t_next = cfg.beta_max * t_j

    lo = cfg.beta_min * t_j
    hi = cfg.beta_max * t_j

    return min(max(t_next, lo), hi)


def guess_curve_length(
    phi0: float,
    sigma: float,
    phi_second: float,
    cfg: ControllerConfig,
) -> float:
    """A-priori curve length from the quadratic model of ``phi(t)``.

    ``phi(t) = 1/2 ||r(theta(t))||^2`` has ``phi'(0) = -sigma`` and
    ``phi''(0) = ||R_1||^2 + <r_0, R_2>``, so the model
    ``phi0 - sigma t + phi''(0) t^2 / 2`` is minimized at ``sigma/phi''(0)``.

    Returns ``1.0`` when the model is not convex along the curve
    (``phi'' <= 0``) or when the prediction is not a decrease; the result is
    clipped to ``[t_guess_floor, 1]`` and multiplied by ``t_guess_safety``.
    """
    del phi0  # only kept in the signature for symmetry with the interpolation

    if not (phi_second > 0.0) or not (sigma > 0.0):
        return 1.0

    t = cfg.t_guess_safety * sigma / phi_second

    return min(max(t, cfg.t_guess_floor), 1.0)


def increase_lambda(lam: float, cfg: ControllerConfig) -> float:
    """The "raise the damping" branch (``2 * lam``, Eq. 40), with one guard.

    A rejected direction multiplies ``lambda``; at ``lambda = 0`` that leaves it
    at zero and the outer loop can never escape a singular system.  The escape
    value is ``lambda = 1`` -- the textbook Marquardt starting point, and
    dimensionless when ``adaptive_scaling`` is on -- not ``lam_floor``: the
    floor is many decades below anything that can regularize a singular
    ``J^T J``, so escaping there would need ~25 doubling rounds before the
    damping does anything.
    """
    lam_next = min(cfg.inc_factor * lam, cfg.lam_max)

    if lam_next > 0.0:
        return lam_next

    return min(max(1.0, cfg.lam_floor, cfg.lam_min), cfg.lam_max)


def update_lambda(
    lam: float,
    rho: float,
    t: float,
    cfg: ControllerConfig,
) -> float:
    """Damping update of an accepted step (Eq. 40, with the v2.4 guards)."""
    if cfg.relax_lambda_only_on_full_step and t < 1.0:
        return increase_lambda(lam, cfg)

    if rho < 0.25:
        return increase_lambda(lam, cfg)

    if rho > 0.75:
        return max(lam / cfg.dec_factor, max(cfg.lam_floor, cfg.lam_min))

    return lam


class Controller:
    """State machine for one direction's curve search."""

    def __init__(self, cfg: Optional[ControllerConfig] = None) -> None:
        self.cfg = cfg or ControllerConfig()

    # -- a-priori curve length ------------------------------------------ #
    def guess(self, phi1: float, phi2: float) -> float:
        """Warm start from ``phi'(0) = phi1`` and ``phi''(0) = phi2``."""
        return guess_curve_length(0.0, -phi1, phi2, self.cfg)

    # -- acceptance ---------------------------------------------------- #
    def accepts(self, loss0: float, loss_t: float, rho: float) -> bool:
        delta_c = loss0 - loss_t

        if self.cfg.accept == "any_decrease":
            return delta_c > 0.0

        return delta_c > 0.0 and rho > self.cfg.eta_acc

    # -- damping ------------------------------------------------------- #
    def increase(self, lam: float) -> float:
        """``2 * lam`` (Eq. 40) with the ``lam = 0`` escape (see the module fn)."""
        return increase_lambda(lam, self.cfg)

    # -- one trial ----------------------------------------------------- #
    def trial(
        self,
        loss0: float,
        loss_t: float,
        sigma: float,
        lam: float,
        t: float,
        retries: int,
        u_dd: float = 1.0,
        lam_scale: float = 1.0,
    ) -> Decision:
        """Judge a single trial point.

        ``lam`` is the damping *factor* (the value the controller multiplies or
        divides); ``lam_eff = lam * lam_scale`` is what actually regularizes the
        system and appears in the predicted reduction.  With adaptive scaling
        ``lam_scale = max(diag(J^T J))``, which makes ``lam`` dimensionless and
        therefore portable across problems with different residual units.

        ``retries`` is how many curve-length trials have already been spent on
        this direction; when it reaches ``max_t_retries`` the curve is declared
        exhausted so the caller raises the damping instead.
        """
        lam_eff = lam * lam_scale
        rho = trust_ratio(loss0, loss_t, sigma, lam_eff, t, u_dd)
        delta_c = loss0 - loss_t
        delta_m = (t - 0.5 * t * t) * sigma + 0.5 * lam_eff * t * t * u_dd

        if self.accepts(loss0, loss_t, rho):
            return Decision(
                accept=True,
                rho=rho,
                delta_c=delta_c,
                delta_m=delta_m,
                lam_next=update_lambda(lam, rho, t, self.cfg)
                if lam > 0.0
                else lam,
            )

        if retries >= self.cfg.max_t_retries:
            return Decision(
                accept=False,
                rho=rho,
                delta_c=delta_c,
                delta_m=delta_m,
                exhausted=True,
            )

        t_next = next_curve_length(loss0, sigma, t, loss_t, self.cfg)

        return Decision(
            accept=False,
            rho=rho,
            delta_c=delta_c,
            delta_m=delta_m,
            t_next=t_next,
        )
