"""Weight bridges for the RNC-LM engine (M0).

Two directions, both around the ``ParamSpec`` -> ``params`` dict:

* **Keras** -- for checkpoints and for the export path the repo already
  consumes (``ckpt/model_epoch_*_val_mse_*.weights.h5``).  The file is Keras'
  HDF5 *weight schema* (``model/layers/<layer>/vars/{0,1}``), which
  :mod:`cqpes.utils.weights` writes with :mod:`h5py` directly: importing
  TensorFlow here would create a CUDA context in the middle of a JAX fit (TF
  2.x then reserves most of the device).  :func:`checkpoint_shell` still builds
  a real ``keras.Model`` for the tests that verify the schema is
  Keras-loadable, and for callers that want a Keras object.
* **equinox / jaxpip** -- the deployment path.  ``jaxpip``'s
  ``PolynomialNeuralNetwork`` uses ``eqx.nn.Linear``, whose weight is the
  *transpose* of Keras' kernel; :func:`to_equinox_weights` does that
  explicitly so the transpose exists in exactly one place.

TensorFlow and equinox are imported lazily: ``cqpes.rnc.io`` (and therefore the
whole engine) must stay importable in a pure-JAX environment.
"""

from __future__ import annotations

from typing import Any, List, Optional, Sequence, Tuple

import numpy as np

from ..utils.weights import (
    keras2,
    load_arrays,
    load_weights_into,
    save_arrays,
    save_weights,
    wrap_model,
)
from .spec import ParamSpec, Params

__all__ = [
    "to_keras_weights",
    "from_keras_weights",
    "to_flat_weights",
    "from_flat_weights",
    "to_equinox_weights",
    "checkpoint_shell",
    "save_keras_checkpoint",
    "load_keras_checkpoint",
]


# --------------------------------------------------------------------------- #
# plain arrays (framework free)
# --------------------------------------------------------------------------- #
def to_keras_weights(params: Params, spec: ParamSpec) -> List[np.ndarray]:
    """Parameters in ``model.get_weights()`` order (W0, b0, W1, b1, ...)."""
    return [np.asarray(params[name]) for name in spec.flat_names()]


def from_keras_weights(weights: Sequence[Any], spec: ParamSpec) -> Params:
    """Inverse of :func:`to_keras_weights` (accepts TF tensors or arrays)."""
    names = spec.flat_names()
    shapes = spec.shapes()

    if len(weights) != len(names):
        raise ValueError(
            f"expected {len(names)} weight arrays for {spec}, got {len(weights)}"
        )

    params: Params = {}
    for name, array in zip(names, weights):
        array = np.asarray(array)

        if tuple(array.shape) != shapes[name]:
            raise ValueError(
                f"{name}: expected shape {shapes[name]}, got {array.shape}"
            )

        params[name] = array

    return params


def to_flat_weights(params: Params, spec: ParamSpec) -> np.ndarray:
    """1-D concatenation in :meth:`ParamSpec.flat_names` order (numpy)."""
    return np.concatenate([np.ravel(np.asarray(params[n])) for n in spec.flat_names()])


def from_flat_weights(flat: np.ndarray, spec: ParamSpec) -> Params:
    """Inverse of :func:`to_flat_weights`."""
    flat = np.asarray(flat).reshape(-1)
    slices = spec.flat_slices()
    shapes = spec.shapes()

    return {n: flat[slices[n]].reshape(shapes[n]) for n in spec.flat_names()}


def to_equinox_weights(
    params: Params,
    spec: ParamSpec,
) -> List[Tuple[np.ndarray, np.ndarray]]:
    """Per-layer ``(kernel.T, bias)`` -- ``eqx.nn.Linear``'s layout.

    This is the *only* place the transpose happens; ``jaxpip``'s export code
    does the same thing inline (``W_jax = W_keras.T``).
    """
    return [
        (np.asarray(params[f"W{i}"]).T, np.asarray(params[f"b{i}"]))
        for i in range(spec.n_layers)
    ]


# --------------------------------------------------------------------------- #
# Keras checkpoint I/O (lazy TF)
# --------------------------------------------------------------------------- #
def _build_keras_model(spec: ParamSpec) -> Any:
    keras = keras2()

    # Note the explicit ``dtype``: without it Keras falls back to the global
    # ``floatx`` (float32 unless ``_env._setup_tensorflow`` ran), and every
    # checkpoint round-trip would silently lose ~1e-8 relative precision.
    model = keras.Sequential()
    model.add(keras.Input(shape=(spec.input_dim,), dtype=spec.dtype))

    for i in range(spec.n_layers):
        model.add(
            keras.layers.Dense(
                units=spec.widths[i + 1],
                activation=spec.activation if i < spec.n_layers - 1 else "linear",
                dtype=spec.dtype,
            )
        )

    return model


def checkpoint_shell(spec: ParamSpec, model: Optional[Any] = None) -> Any:
    """A ``keras.Model`` that reproduces the legacy ``ModelWrapper`` nesting.

    Thin wrapper around :func:`cqpes.utils.weights.wrap_model` (the single owner
    of the ``model/`` naming and of the Keras-2 question); kept here because the
    RNC engine's I/O is the main caller.
    """
    inner = _build_keras_model(spec) if model is None else model
    shell = wrap_model(inner)
    shell.build((None, spec.input_dim))

    return shell


def save_keras_checkpoint(
    params: Params,
    spec: ParamSpec,
    path: str,
    *,
    force_wrapped: bool = False,
) -> str:
    """Write ``params`` as a Keras-compatible ``*.weights.h5``.

    Written with :mod:`h5py` (see :func:`cqpes.utils.weights.save_arrays`), so
    the JAX training loop never imports TensorFlow.
    """
    return save_arrays(
        path, to_keras_weights(params, spec), force_wrapped=force_wrapped
    )


def load_keras_checkpoint(path: str, spec: ParamSpec) -> Params:
    """Read a ``*.weights.h5`` (Keras nesting) into params, without TensorFlow."""
    return from_keras_weights(load_arrays(path), spec)
