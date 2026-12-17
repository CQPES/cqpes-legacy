"""Weight I/O: Keras' HDF5 weight schema, without importing Keras.

Every checkpoint CQPES writes -- by the classic ``lm`` engine (TensorFlow) and
by the JAX engine -- is a ``*.weights.h5`` file, and the two must stay
interchangeable: a workspace trained by one engine has to load in the other, and
``cqpes test`` / ``cqpes export`` / ``cqpes transfer`` must read both.

That format is *Keras 2's*, not TensorFlow's.  ``keras.Model.save_weights`` is a
thin wrapper over :mod:`h5py` that writes (no attributes anywhere)::

    /model/layers/<layer_name>/vars/0    kernel, shape (fan_in, fan_out)
    /model/layers/<layer_name>/vars/1    bias,   shape (fan_out,)
    /model/vars                          empty group
    /vars                                empty group

with layer names ``dense``, ``dense_1``, ``dense_2``, ... in model order.
Reproducing that layout with ``h5py`` directly removes the reason this project
needed TensorFlow in its *data* path: importing TF creates a CUDA context
(TF 2.x then reserves most of the device, starving the JAX engine that runs next
to it) and drags in the Keras-2/Keras-3 shim, for what amounts to eight bare
datasets.

Two layers of API:

* :func:`save_arrays` / :func:`load_arrays` -- arrays only, no framework.
  Used by the RNC engine (JAX), which is why its training loop never imports
  TensorFlow.
* :func:`keras2` / :func:`wrap_model` / :func:`save_weights` /
  :func:`load_weights_into` -- the Keras-object helpers, with TensorFlow
  imported lazily.  Kept for the paths that genuinely need a ``tf.keras.Model``
  (``cqpes test``/``export`` with the classic engine, and the
  ``ModelWrapper`` force models).

Compatibility is pinned by ``tests/test_weights.py`` in both directions: files
written by Keras load through :func:`load_arrays`, and files written by
:func:`save_arrays` load through Keras' own ``load_weights``.
"""

from __future__ import annotations

import os
import re
from typing import Any, List, Optional, Sequence

import numpy as np

__all__ = [
    "save_arrays",
    "load_arrays",
    "layer_names",
    "keras2",
    "wrap_model",
    "save_weights",
    "load_weights_into",
]

#: Keras names Dense layers ``dense``, ``dense_1``, ``dense_2``, ... in order.
_LAYER_NAME = re.compile(r"dense(?:_(\d+))?$")


def layer_names(n_layers: int) -> List[str]:
    """The layer names Keras 2 assigns to ``n_layers`` stacked Dense layers."""
    return ["dense" if i == 0 else f"dense_{i}" for i in range(int(n_layers))]


def _layer_sort_key(name: str) -> int:
    """Numeric order of a Keras Dense layer name (``dense_10`` after ``dense_2``).

    HDF5 iterates groups alphabetically by default, so sorting by the raw name
    would put ``dense_10`` before ``dense_2``; parse the suffix instead.
    """
    match = _LAYER_NAME.match(name)

    return int(match.group(1)) if (match and match.group(1)) else 0


# --------------------------------------------------------------------------- #
# arrays only (no framework) -- the RNC engine's path
# --------------------------------------------------------------------------- #
def save_arrays(
    path: str,
    arrays: Sequence[np.ndarray],
    names: Optional[Sequence[str]] = None,
    *,
    force_wrapped: bool = False,
) -> str:
    """Write a flat ``[W0, b0, W1, b1, ...]`` list as a Keras-2 weights file.

    Args:
        path: destination ``*.weights.h5``.
        arrays: kernels and biases, alternating, in ``ParamSpec.flat_names``
            order (``W0, b0, W1, b1, ...``).
        names: optional layer names; defaults to :func:`layer_names`.
        force_wrapped: when ``True``, write under ``model/network/layers/...``
            to match ``ModelWrapper(PIPNNForceModel(network))`` nesting.

    The layout is exactly what ``keras.Model.save_weights`` produces, so the
    file stays loadable by Keras and by every existing CQPES release.
    """
    import h5py

    arrays = [np.asarray(a) for a in arrays]

    if len(arrays) % 2:
        raise ValueError(
            f"expected kernel/bias pairs, got {len(arrays)} arrays"
        )

    n_layers = len(arrays) // 2
    names = layer_names(n_layers) if names is None else list(names)

    if len(names) != n_layers:
        raise ValueError(
            f"expected {n_layers} layer names, got {len(names)}"
        )

    directory = os.path.dirname(os.path.abspath(path))

    if directory:
        os.makedirs(directory, exist_ok=True)

    with h5py.File(path, "w") as handle:
        model = handle.create_group("model")
        model.create_group("vars")  # Keras writes this empty group
        if force_wrapped:
            network = model.create_group("network")
            network.create_group("vars")
            layers = network.create_group("layers")
        else:
            layers = model.create_group("layers")

        for index, name in enumerate(names):
            layer = layers.create_group(name)
            variables = layer.create_group("vars")
            variables.create_dataset("0", data=arrays[2 * index])
            variables.create_dataset("1", data=arrays[2 * index + 1])

        handle.create_group("vars")  # ... and this one at the root

    return path


def load_arrays(path: str) -> List[np.ndarray]:
    """Read a Keras-2 weights file as a flat ``[W0, b0, W1, b1, ...]`` list.

    Works on files written by Keras (any CQPES release, energy-only or
    force-wrapped) and by :func:`save_arrays`.  The number of variables per
    layer is not assumed -- every dataset under ``vars`` is returned in its
    numeric order.
    """
    import h5py

    with h5py.File(path, "r") as handle:
        if "model/layers" in handle:
            layers = handle["model/layers"]
        elif "model/network/layers" in handle:
            layers = handle["model/network/layers"]
        else:
            raise ValueError(
                f"{path}: not a Keras weights file (no 'model/layers' or "
                "'model/network/layers' group)"
            )

        names = sorted(layers.keys(), key=_layer_sort_key)
        out: List[np.ndarray] = []

        for name in names:
            variables = layers[name]["vars"]
            order = sorted(variables.keys(), key=lambda k: int(k))

            for key in order:
                out.append(np.asarray(variables[key]))

    return out


# --------------------------------------------------------------------------- #
# Keras objects (lazy TensorFlow) -- legacy paths only
# --------------------------------------------------------------------------- #
def keras2() -> Any:
    """The Keras 2 API module (``tf_keras`` when available).

    This is the *only* place that decides which Keras API to speak.  A bare
    ``import keras`` may resolve to Keras 3, whose ``save_weights`` writes
    ``layers/<model>/vars`` instead of ``model/layers/<layer>/vars`` and quietly
    breaks every ``cqpes test``/``export``/``transfer`` load.  Imported lazily:
    nothing in the JAX path needs it.
    """
    try:
        import tf_keras as keras
    except ImportError:  # pragma: no cover - plain TF installs
        from tensorflow import keras

    return keras


def wrap_model(model: Any) -> Any:
    """Wrap ``model`` one level deep so its variables live under ``model/``.

    The returned object is a ``keras.Model`` whose only sublayer is
    ``wrapper.model``; this reproduces the naming of the retired TF LM engine
    (``cqpes.lm.model.ModelWrapper``) so old checkpoints keep loading.
    """
    keras = keras2()

    class _LegacyCheckpointShell(keras.Model):
        def __init__(self, wrapped: Any) -> None:
            super().__init__()
            self.model = wrapped

        def call(self, inputs, training=None, mask=None):
            return self.model(inputs, training=training)

    shell = _LegacyCheckpointShell(model)

    input_shape = getattr(model, "input_shape", None)

    if input_shape is not None and None not in tuple(input_shape):
        shell.build((None, *tuple(input_shape)[1:]))

    return shell


def save_weights(
    model: Any,
    path: str,
    weights: Optional[Sequence[Any]] = None,
) -> str:
    """Write ``model``'s weights through Keras (legacy path).

    Args:
        model: the (bare) network.
        path: destination ``*.weights.h5``.
        weights: optional explicit weight list (``get_weights()`` order); when
            omitted the model's current weights are used.
    """
    shell = wrap_model(model)

    if weights is not None:
        shell.model.set_weights(weights)

    directory = os.path.dirname(os.path.abspath(path))

    if directory:
        os.makedirs(directory, exist_ok=True)

    shell.save_weights(path)

    return path


def load_weights_into(
    model: Any,
    path: str,
    input_shape: Optional[tuple] = None,
) -> Any:
    """Load a legacy checkpoint into ``model``; returns the wrapper that holds it.

    The wrapper is returned (not just the model) so callers can keep using
    ``wrapper(...)`` for a forward pass, exactly like the old ``ModelWrapper``.
    """
    shell = wrap_model(model)

    if input_shape is not None:
        shell.build(input_shape)

    shell.load_weights(path)

    return shell
