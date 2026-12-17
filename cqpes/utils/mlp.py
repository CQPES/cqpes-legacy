"""Pure-NumPy FP64 MLP forward pass and analytic input gradient.

Framework-free evaluator matching Keras' Sequential Dense network and
``cqpes.rnc.functional`` to machine precision (~1e-15), used by ``cqpes test``
and ``CQPESMSAPot`` (MSA ``predict``/``run``) so neither imports TensorFlow.
"""

from __future__ import annotations

from typing import Sequence, Tuple

import numpy as np

__all__ = [
    "mlp_forward",
    "mlp_forward_and_grad",
]


def _apply_activation(z: np.ndarray, activation: str) -> Tuple[np.ndarray, np.ndarray]:
    """Return ``(h, dh/dz)`` for hidden activation ``activation``."""
    if activation == "linear":
        return z, np.ones_like(z)
    if activation == "tanh":
        h = np.tanh(z)
        return h, 1.0 - h * h
    if activation == "sigmoid":
        # Numerically stable logistic sigmoid
        h = np.where(
            z >= 0.0,
            1.0 / (1.0 + np.exp(-np.where(z >= 0.0, z, 0.0))),
            np.exp(np.where(z < 0.0, z, 0.0))
            / (1.0 + np.exp(np.where(z < 0.0, z, 0.0))),
        )
        return h, h * (1.0 - h)
    if activation == "isru":
        inv = 1.0 / np.sqrt(z * z + 1.0)
        h = z * inv
        return h, inv * inv * inv
    raise ValueError(
        f"Unsupported activation {activation!r} "
        "(expected 'linear', 'tanh', 'sigmoid', or 'isru')."
    )


def _split_pairs(arrays: Sequence[np.ndarray]) -> Tuple[Tuple[np.ndarray, np.ndarray], ...]:
    if len(arrays) == 0 or len(arrays) % 2 != 0:
        raise ValueError(
            f"Expected non-empty alternating [W0, b0, ...] pairs, got {len(arrays)} arrays."
        )
    return tuple(
        (
            np.asarray(arrays[2 * i], dtype=np.float64),
            np.asarray(arrays[2 * i + 1], dtype=np.float64),
        )
        for i in range(len(arrays) // 2)
    )


def mlp_forward(
    X: np.ndarray,
    arrays: Sequence[np.ndarray],
    activation: str,
) -> np.ndarray:
    """Forward pass ``(N, D) -> (N, 1)`` in FP64."""
    pairs = _split_pairs(arrays)
    a = np.asarray(X, dtype=np.float64)
    if a.ndim == 1:
        a = a[None, :]

    for W, b in pairs[:-1]:
        a, _ = _apply_activation(a @ W + b, activation)

    W_out, b_out = pairs[-1]
    return a @ W_out + b_out


def mlp_forward_and_grad(
    X: np.ndarray,
    arrays: Sequence[np.ndarray],
    activation: str,
) -> Tuple[np.ndarray, np.ndarray]:
    """Fused ``(y, dy/dX)`` with shapes ``((N, 1), (N, D))`` in FP64.

    Exact analytic reverse-mode matmul chain ``W_out^T diag(s'_{L-1}) ... W_0^T``
    supporting any depth (including 0-hidden-layer linear models).
    """
    pairs = _split_pairs(arrays)
    a = np.asarray(X, dtype=np.float64)
    if a.ndim == 1:
        a = a[None, :]

    n_samples = a.shape[0]
    act_grads = []

    for W, b in pairs[:-1]:
        a, dh = _apply_activation(a @ W + b, activation)
        act_grads.append(dh)

    W_out, b_out = pairs[-1]
    y = a @ W_out + b_out

    # Backprop dy/da from the scalar output layer (shape (N, width_{L-1}))
    g = np.broadcast_to(W_out[:, 0], (n_samples, W_out.shape[0])).copy()

    for idx in range(len(pairs) - 2, -1, -1):
        W, _ = pairs[idx]
        g = (g * act_grads[idx]) @ W.T

    return y, g
