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

* :func:`save_arrays` / :func:`save_keras_model_h5` / :func:`load_arrays` --
  arrays only, no framework.  Used by the RNC engine (JAX), ``cqpes test``,
  ``cqpes export``, ``CQPESMSAPot``, and ``cqpes transfer`` so none of them
  ever import TensorFlow.
* :func:`keras2` / :func:`wrap_model` / :func:`save_weights` /
  :func:`load_weights_into` -- the Keras-object helpers, with TensorFlow
  imported lazily.  Kept only for legacy callers and tests that explicitly work
  with ``tf.keras.Model`` objects (classic ``lm`` training and Keras roundtrip
  verification).

Compatibility is pinned by ``tests/test_weights.py`` in both directions: files
written by Keras load through :func:`load_arrays`, and files written by
:func:`save_arrays` load through Keras' own ``load_weights``.
"""

from __future__ import annotations

import json
import os
import re
from typing import Any, List, Optional, Sequence

import numpy as np

__all__ = [
    "save_arrays",
    "save_keras_model_h5",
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


def _decode_attr_str(val: Any) -> str:
    return val.decode("utf-8") if isinstance(val, (bytes, bytearray)) else str(val)


def save_keras_model_h5(
    path: str,
    arrays: Sequence[np.ndarray],
    activation: str,
    *,
    keras_version: str = "2.18.0",
) -> str:
    """Write a full Keras-2 Sequential Dense ``model.h5`` without importing TF.

    The resulting file matches ``tf_keras.Model.save(..., save_format='h5')``:
    it loads directly via :func:`load_arrays` (no TensorFlow) AND remains 100%
    loadable by ``tf.keras.models.load_model`` for legacy external interfaces.
    """
    import h5py

    arrays = [np.asarray(a, dtype=np.float64) for a in arrays]

    if len(arrays) == 0 or len(arrays) % 2:
        raise ValueError(
            f"expected non-empty kernel/bias pairs, got {len(arrays)} arrays"
        )

    n_layers = len(arrays) // 2
    names = layer_names(n_layers)
    input_dim = int(arrays[0].shape[0])

    config_layers: List[dict] = [
        {
            "class_name": "InputLayer",
            "config": {
                "batch_input_shape": [None, input_dim],
                "dtype": "float64",
                "sparse": False,
                "ragged": False,
                "name": "input_1",
            },
        }
    ]
    for i, name in enumerate(names):
        units = int(arrays[2 * i].shape[1])
        act = "linear" if i == n_layers - 1 else str(activation)
        config_layers.append(
            {
                "class_name": "Dense",
                "config": {
                    "name": name,
                    "trainable": True,
                    "dtype": "float64",
                    "units": units,
                    "activation": act,
                    "use_bias": True,
                    "kernel_initializer": {
                        "module": "keras.initializers",
                        "class_name": "GlorotUniform",
                        "config": {"seed": None},
                        "registered_name": None,
                    },
                    "bias_initializer": {
                        "module": "keras.initializers",
                        "class_name": "Zeros",
                        "config": {},
                        "registered_name": None,
                    },
                    "kernel_regularizer": None,
                    "bias_regularizer": None,
                    "activity_regularizer": None,
                    "kernel_constraint": None,
                    "bias_constraint": None,
                },
            }
        )

    model_config = {
        "class_name": "Sequential",
        "config": {
            "name": "sequential",
            "layers": config_layers,
        },
    }

    directory = os.path.dirname(os.path.abspath(path))
    if directory:
        os.makedirs(directory, exist_ok=True)

    with h5py.File(path, "w") as handle:
        handle.attrs["backend"] = "tensorflow"
        handle.attrs["keras_version"] = keras_version
        handle.attrs["model_config"] = json.dumps(model_config)

        mw = handle.create_group("model_weights")
        mw.attrs["backend"] = "tensorflow"
        mw.attrs["keras_version"] = keras_version
        mw.attrs["layer_names"] = np.asarray(
            [n.encode("utf-8") for n in names], dtype="S"
        )

        for i, name in enumerate(names):
            lg = mw.create_group(name)
            w_names = [f"{name}/kernel:0", f"{name}/bias:0"]
            lg.attrs["weight_names"] = np.asarray(
                [wn.encode("utf-8") for wn in w_names], dtype="S"
            )
            inner = lg.create_group(name)
            inner.create_dataset("kernel:0", data=arrays[2 * i])
            inner.create_dataset("bias:0", data=arrays[2 * i + 1])

        tl = mw.create_group("top_level_model_weights")
        tl.attrs["weight_names"] = np.asarray([], dtype="S")

    return path


def load_arrays(path: str) -> List[np.ndarray]:
    """Read a Keras-2 weights or full-model ``.h5`` file as ``[W0, b0, ...]``.

    Works without importing TensorFlow on:
      * ``*.weights.h5`` written by Keras ``save_weights`` or :func:`save_arrays`
        (both energy-only ``model/layers`` and force-wrapped ``model/network/layers``);
      * full ``model.h5`` files written by Keras ``model.save`` or
        :func:`save_keras_model_h5` (``model_weights/<layer>/...``).
    """
    import h5py

    with h5py.File(path, "r") as handle:
        if "model/layers" in handle or "model/network/layers" in handle:
            layers = (
                handle["model/layers"]
                if "model/layers" in handle
                else handle["model/network/layers"]
            )
            names = sorted(layers.keys(), key=_layer_sort_key)
            out: List[np.ndarray] = []

            for name in names:
                variables = layers[name]["vars"]
                order = sorted(variables.keys(), key=lambda k: int(k))

                for key in order:
                    out.append(np.asarray(variables[key]))

            return out

        if "model_weights" in handle:
            mw = handle["model_weights"]
            if "layer_names" in mw.attrs:
                l_names = [_decode_attr_str(n) for n in mw.attrs["layer_names"]]
            else:
                l_names = sorted(
                    (k for k in mw.keys() if k != "top_level_model_weights"),
                    key=_layer_sort_key,
                )

            out = []
            for lname in l_names:
                lg = mw[lname]
                raw_wnames = lg.attrs.get("weight_names", ())
                wnames = [_decode_attr_str(w) for w in raw_wnames]
                if not wnames:
                    continue
                for wname in wnames:
                    out.append(np.asarray(lg[wname]))

            if not out:
                raise ValueError(f"{path}: 'model_weights' group contains no weights")
            return out

        raise ValueError(
            f"{path}: not a Keras weights or model file (no 'model/layers', "
            "'model/network/layers', or 'model_weights' group)"
        )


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
