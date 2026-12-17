"""Shared, framework-free force-residual packing and scaling helpers.

Single source of truth consumed by ``train.py``, ``transfer.py``, and
``test.py`` so force normalization, ``v_p_scale``, ``dp`` validation, and
packed ``[X | dp]`` / ``[y | sqrt(w_F) * F / f_scale]`` layouts can never drift.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Optional

import numpy as np

__all__ = [
    "ForcePacking",
    "compute_force_scale",
    "compute_v_p_scale",
    "pack_force_inputs",
    "pack_force_targets",
    "build_force_packing",
]


@dataclass(frozen=True)
class ForcePacking:
    """Packed force-aided training/evaluation arrays and physical scale factors."""

    fit_x: np.ndarray
    fit_y: Optional[np.ndarray]
    n_cart: int
    f_scale: float
    v_p_scale: np.ndarray
    v_p_scale_norm: np.ndarray
    force_weight: float
    f_unit: Optional[float]


def compute_force_scale(F: np.ndarray) -> float:
    """RMS magnitude of ab initio forces (eV/A), floored to 1.0 when near zero."""
    f_scale = float(np.sqrt(np.mean(np.square(F))))
    return 1.0 if f_scale < 1.0e-12 else f_scale


def compute_v_p_scale(
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
) -> np.ndarray:
    """Derivative chain-rule factor ``(V_max - V_min) / (p_max[1:] - p_min[1:])``.

    Converts ``dy/dX`` (scaled output w.r.t. scaled non-constant PIPs) into
    ``dV/dp[1:]`` (physical eV per raw PIP unit); the factor of 2 in the
    ``[-1, 1]`` min-max mapping cancels between ``V`` and ``p``.
    """
    return (float(V_max) - float(V_min)) / (
        np.asarray(p_max[1:], dtype=np.float64)
        - np.asarray(p_min[1:], dtype=np.float64)
    )


def pack_force_inputs(X_scaled: np.ndarray, dp: np.ndarray) -> np.ndarray:
    """Concatenate scaled PIP features ``X`` with non-constant ``dp/dR``."""
    n_samples = int(X_scaled.shape[0])
    return np.concatenate(
        [
            X_scaled,
            dp[:, :, 1:].reshape((n_samples, -1)),
        ],
        axis=1,
    )


def pack_force_targets(
    y_scaled: np.ndarray,
    F: np.ndarray,
    f_scale: float,
    force_weight: float,
) -> np.ndarray:
    """Concatenate scaled energies ``y`` with normalized weighted forces."""
    n_samples = int(y_scaled.shape[0])
    return np.concatenate(
        [
            y_scaled.reshape((n_samples, 1)),
            np.sqrt(float(force_weight))
            * F.reshape((n_samples, -1))
            / float(f_scale),
        ],
        axis=1,
    )


def build_force_packing(
    *,
    X_scaled: np.ndarray,
    y_scaled: Optional[np.ndarray],
    F: np.ndarray,
    dp: Optional[np.ndarray],
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
    force_weight: float,
    data_label: str = "dataset",
) -> ForcePacking:
    """Validate ``dp`` and build all force-aided residual arrays and scales."""
    if dp is None:
        raise RuntimeError(
            f"[FATAL] Dataset has forces but no 'dp.npy' in {data_label}. "
            "Please re-run 'cqpes prepare' with the 'force' entry set."
        )

    w_f = float(force_weight)
    f_scale = compute_force_scale(F)
    n_cart = int(F.shape[1] * 3)
    v_p_scale = compute_v_p_scale(p_min, p_max, V_min, V_max)
    v_p_scale_norm = v_p_scale / f_scale
    fit_x = pack_force_inputs(X_scaled, dp)
    fit_y = (
        None
        if y_scaled is None
        else pack_force_targets(y_scaled, F, f_scale, w_f)
    )
    f_unit = float(f_scale / np.sqrt(w_f) * 1.0e3) if w_f > 0.0 else None

    return ForcePacking(
        fit_x=fit_x,
        fit_y=fit_y,
        n_cart=n_cart,
        f_scale=f_scale,
        v_p_scale=v_p_scale,
        v_p_scale_norm=v_p_scale_norm,
        force_weight=w_f,
        f_unit=f_unit,
    )
