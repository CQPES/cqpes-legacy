"""Direct transfer learning (TL) for a pre-trained CQPES PIP-NN PES.

This module refines a parent PES against a small high-level data set.  The
frozen trunk keeps the global configurational representation learned from the
large low-level active-learning set, while the trailing linear layer(s) adapt
the PES to the high-level (e.g. composite CCSD(T)-F12/CBS + post-CCSD(T))
energies.

Design notes
------------
* The high-level data set must be prepared with the *same* PIP basis, Morse
  ``alpha`` and atom ordering as the parent model.
* The parent's ``p_min/p_max/V_min/V_max`` scaling is reused by default.  This
  is essential: the frozen first layer only makes sense in the input space it
  was trained on, and the output scaling must stay in sync with the weights.
* Only trailing :class:`tf.keras.layers.Dense` layers are unfrozen.
* The optimizer must be given explicitly in ``transfer.json`` -- exactly one of
  ``lm`` (classic TF) or ``rnc-lm`` (the JAX engine); the parent
  ``train.json`` settings are not
  inherited, because an LM configuration tuned for the full network is not a
  valid optimizer for a linear head on frozen, strongly collinear features.
* Optional per-sample energy weights are provided by a pluggable
  ``weighting.py`` file (``cqpes transfer ... -w weighting.py``).  The
  semantics follow the engine that runs the refit, exactly as in
  ``cqpes train``:

  - ``rnc-lm`` (``cqpes.rnc``): the weights enter the residual
    (``r = sqrt(w) * (y - pred)``), i.e. a genuine weighted least squares;
    ``transfer_info.json`` records ``weighting_semantics.mode = "objective"``.
  - ``lm`` (upstream ``tf_levenberg_marquardt``): the weights only reach Keras'
    metric stream, so the fitted objective is the unweighted one and only the
    reported/monitored errors are weighted; ``mode = "log"``.  This is upstream
    behaviour, not a choice of this pipeline.

  The metrics / early stopping / ``val_wmse`` follow the same convention in
  both cases.  Both pipelines share ``train._evaluate_weights`` (validation,
  mean-1 normalisation) and ``train._normalise_weights_per_split``.
"""

import glob
import json
import os
import shutil
from typing import Any, Dict, List, Optional, Tuple

import numpy as np

from cqpes.types import CQPESData
from cqpes.types.train import (
    FitConfig,
    LMConfig,
    NetworkConfig,
    TrainConfig,
    _filter_kwargs,
)
from cqpes.types.transfer import TransferConfig
from cqpes.utils.workspace import ExperimentWorkspace


# --------------------------------------------------------------------------- #
# small helpers
# --------------------------------------------------------------------------- #
def _read_json(path: str) -> Dict[str, Any]:
    with open(path, "r") as f:
        return json.load(f)


def _find_file(root: str, patterns: List[str]) -> Optional[str]:
    for pattern in patterns:
        hits = sorted(glob.glob(os.path.join(root, pattern)))
        if hits:
            return hits[0]
    return None


def _find_basis_file(root: str) -> Optional[str]:
    """Locate a JaxPIP basis (.json.gz) or MSA engine (.so) in a workspace."""
    return _find_file(root, ["*.json.gz", "*.so"])


def _read_inc(path: str) -> np.ndarray:
    """Read a C++ header ``*.inc`` array (comma/newline separated floats)."""
    vals: List[float] = []
    with open(path, "r") as f:
        for line in f:
            s = line.strip().rstrip(",")
            if s:
                vals.append(float(s))
    return np.asarray(vals, dtype=np.float64)


def _read_cpp_header_scaling(
    header_dir: str,
) -> Tuple[np.ndarray, np.ndarray, float, float]:
    """Parent scaling from a C++ header export.

    ``pavg.inc``/``pdel.inc`` store ``[p1 .. pN, V]`` (no leading constant
    column), i.e. the same numbers as ``p_min/p_max/V_min/V_max.npy``:
    ``min = pavg - pdel``, ``max = pavg + pdel``.
    """
    pavg = _read_inc(os.path.join(header_dir, "pavg.inc"))
    pdel = _read_inc(os.path.join(header_dir, "pdel.inc"))

    p_min = np.concatenate([[1.0], pavg[:-1] - pdel[:-1]])
    p_max = np.concatenate([[1.0], pavg[:-1] + pdel[:-1]])

    return p_min, p_max, float(pavg[-1] - pdel[-1]), float(pavg[-1] + pdel[-1])


def _read_eqx_scaling(
    eqx_path: str,
    basis: str,
    alpha: float,
    network: NetworkConfig,
) -> Tuple[np.ndarray, np.ndarray, float, float]:
    """Parent scaling carried by an exported JaxPIP model (last resort).

    The JaxPIP scaler stores ``[p1 .. pN]`` *without* the leading constant
    column that the prepared dataset and ``cpp_header`` paths carry, so it is
    prepended here to keep every source in the same layout.
    """
    model = _load_eqx_model(eqx_path, basis, alpha, network)

    return (
        np.concatenate([[1.0], np.asarray(model.scaler.p_min, dtype=np.float64)]),
        np.concatenate([[1.0], np.asarray(model.scaler.p_max, dtype=np.float64)]),
        float(np.asarray(model.scaler.V_min)),
        float(np.asarray(model.scaler.V_max)),
    )


def _load_parent_scaling(
    parent: str,
    basis: Optional[str],
    alpha: float,
    network: NetworkConfig,
) -> Tuple[np.ndarray, np.ndarray, float, float]:
    """Scaling of the parent network, in preference order.

    1. ``p_min/p_max/V_min/V_max.npy`` -- what every workspace writes, and the
       only copy that survives an ``export``-only workspace.
    2. ``cpp_header/{pavg,pdel}.inc`` -- the exact same numbers, encoded for the
       C++ engine (``min = pavg - pdel``); a workspace that exported a header
       but never trained a checkpoint is still usable.
    3. the ``scaler`` inside ``export/*.eqx`` -- fallback of the fallback.
    """
    npy = {
        name: os.path.join(parent, name)
        for name in ("p_min.npy", "p_max.npy", "V_min.npy", "V_max.npy")
    }

    if all(os.path.exists(path) for path in npy.values()):
        print(f"  [{'PARENT':^10}] scaling from p_min/p_max/V_min/V_max.npy")

        return (
            np.asarray(np.load(npy["p_min.npy"]), dtype=np.float64),
            np.asarray(np.load(npy["p_max.npy"]), dtype=np.float64),
            float(np.load(npy["V_min.npy"])),
            float(np.load(npy["V_max.npy"])),
        )

    header_dirs = [
        d
        for d in (
            os.path.join(parent, "cpp_header"),
            parent,
            os.path.join(parent, "export", "cpp_header"),
        )
        if os.path.exists(os.path.join(d, "pavg.inc"))
    ]

    if header_dirs:
        print(f"  [{'PARENT':^10}] scaling from cpp_header: {header_dirs[0]}")

        return _read_cpp_header_scaling(header_dirs[0])

    eqx_path = _find_eqx_path(parent)

    if eqx_path is not None and basis is not None:
        print(f"  [{'PARENT':^10}] scaling from exported model: {eqx_path}")

        return _read_eqx_scaling(eqx_path, basis, alpha, network)

    raise RuntimeError(
        f"Cannot determine the scaling of parent '{parent}'.  Expected "
        "p_min/p_max/V_min/V_max.npy, a cpp_header with pavg.inc/pdel.inc, or "
        "an exported .eqx model (the latter also needs the PIP basis)."
    )


# --------------------------------------------------------------------------- #
# parent workspace specification
# --------------------------------------------------------------------------- #
class _ParentModel:
    """Container for everything needed to rebuild the parent network."""

    def __init__(
        self,
        path: str,
        network: NetworkConfig,
        p_min: np.ndarray,
        p_max: np.ndarray,
        V_min: float,
        V_max: float,
        alpha: float,
        ref_energy: float,
        lm: Optional[LMConfig],
        basis: Optional[str],
        train_json: Optional[Dict[str, Any]],
    ) -> None:
        self.path = path
        self.network = network
        self.p_min = p_min
        self.p_max = p_max
        self.V_min = V_min
        self.V_max = V_max
        self.alpha = alpha
        self.ref_energy = ref_energy
        self.lm = lm
        self.basis = basis
        self.train_json = train_json


#: Always written by ``prepare``/``train``/``transfer``; the scaling arrays are
#: resolved separately because ``cpp_header`` encodes the same numbers.
_REQUIRED_PARENT_FILES = (
    "train.json",
    "alpha.npy",
    "ref_energy.npy",
)


def _load_parent_model(
    parent: str,
    transfer_basis: Optional[str] = None,
) -> _ParentModel:
    """Load the parent **workspace**.

    The contract is strict on purpose: a parent is what ``cqpes prepare`` +
    ``cqpes train``/``cqpes transfer`` wrote, i.e. ``train.json`` (network),
    ``p_min/p_max/V_min/V_max`` (scaling), ``alpha.npy``, ``ref_energy.npy``
    and a PIP basis.  An ``export/`` directory or a hand-assembled folder is
    rejected with a message that names what is missing -- its scaling is not
    guessed from another file format.
    """
    if not os.path.isdir(parent):
        raise FileNotFoundError(f"Parent path '{parent}' is not a directory.")

    missing = [
        name
        for name in _REQUIRED_PARENT_FILES
        if not os.path.exists(os.path.join(parent, name))
    ]

    if missing:
        raise RuntimeError(
            f"Parent '{parent}' is not a cqpes workspace: missing "
            f"{', '.join(missing)}.  Pass the directory written by 'cqpes "
            "train' or 'cqpes transfer' (it carries train.json plus the "
            "p_min/p_max/V_min/V_max/alpha/ref_energy arrays); an 'export/' "
            "directory is not a workspace."
        )

    train_json = _read_json(os.path.join(parent, "train.json"))
    net_raw = train_json.get("network")

    if not isinstance(net_raw, dict) or not net_raw:
        raise RuntimeError(
            f"Parent '{parent}' carries no network architecture "
            f"(train.json['network'] is {net_raw!r})."
        )

    network = NetworkConfig(**_filter_kwargs(NetworkConfig, net_raw))

    basis = transfer_basis or _find_basis_file(parent)
    alpha = float(np.load(os.path.join(parent, "alpha.npy")))

    p_min, p_max, V_min, V_max = _load_parent_scaling(parent, basis, alpha, network)

    ref_energy = float(np.load(os.path.join(parent, "ref_energy.npy")))

    if p_min.ndim != 1 or p_min.shape != p_max.shape:
        raise ValueError(
            f"Parent '{parent}': p_min/p_max must be 1-D arrays of equal "
            f"length, got {p_min.shape} and {p_max.shape}."
        )

    if not V_min < V_max:
        raise ValueError(
            f"Parent '{parent}': V_min ({V_min}) must be smaller than V_max "
            f"({V_max})."
        )

    # ---- parent LM engine settings, kept for reporting only.
    # run_transfer() does not inherit them: the TL optimizer must be given
    # explicitly in transfer.json (see the #6 block below).
    lm: Optional[LMConfig] = None
    lm_raw = train_json.get("lm")

    # The parent's `rnc-lm` block is deliberately not parsed: that schema
    # belongs to the new engine and must not leak into this pipeline.
    if isinstance(lm_raw, dict) and lm_raw:
        lm = LMConfig(**_filter_kwargs(LMConfig, lm_raw))

    return _ParentModel(
        path=parent,
        network=network,
        p_min=p_min,
        p_max=p_max,
        V_min=V_min,
        V_max=V_max,
        alpha=alpha,
        ref_energy=ref_energy,
        lm=lm,
        basis=basis,
        train_json=train_json,
    )


def _find_eqx_path(root: str) -> Optional[str]:
    return _find_file(root, ["export/*.eqx", "*.eqx"])


# --------------------------------------------------------------------------- #
# weight loading (TF checkpoints, C++ header, Keras h5, JaxPIP eqx)
# --------------------------------------------------------------------------- #
# --------------------------------------------------------------------------- #
# parent weights as arrays (framework-free)
#
# The JAX engine needs the *numbers*, not a Keras model: building one imports
# TensorFlow, which creates a CUDA context in the middle of a JAX refit.  So
# every source is read into a flat ``[W0, b0, W1, b1, ...]`` list in Keras'
# ``get_weights()`` order, and only the classic engine (which *is* TF) puts them
# back into a model.  The legacy full-model ``*.h5`` is the one source that
# still needs TensorFlow -- it imports it on demand, with the GPU hidden.
# --------------------------------------------------------------------------- #
def _spec_for(parent: _ParentModel):
    from cqpes.rnc.spec import ParamSpec

    return ParamSpec.from_network_config(
        parent.network, input_dim=len(parent.p_min) - 1
    )


def _params_from_ckpt(
    parent: _ParentModel,
    spec: Any,
) -> Tuple[List[np.ndarray], str]:
    from cqpes.utils.train import find_best_checkpoint
    from cqpes.utils.weights import load_arrays

    path, _ = find_best_checkpoint(parent.path)

    return load_arrays(path), path


def _params_from_cpp_header(
    parent: _ParentModel,
    spec: Any,
) -> Tuple[List[np.ndarray], str]:
    header_dir = os.path.join(parent.path, "cpp_header")

    if not os.path.isdir(header_dir):
        header_dir = parent.path

    shapes = spec.shapes()
    arrays: List[np.ndarray] = []

    for idx in range(spec.n_layers):
        w_path = os.path.join(header_dir, f"w{idx + 1}.inc")
        b_path = os.path.join(header_dir, f"b{idx + 1}.inc")

        if not (os.path.exists(w_path) and os.path.exists(b_path)):
            raise FileNotFoundError(
                f"Missing header weights for Dense layer {idx} in {header_dir}. "
                f"Expected {spec.n_layers} pairs of w*.inc/b*.inc."
            )

        fan_in, fan_out = shapes[f"W{idx}"]
        w_flat = _read_inc(w_path)
        b = _read_inc(b_path)

        if w_flat.size != fan_in * fan_out:
            raise ValueError(
                f"Shape mismatch in {w_path}: got {w_flat.size} values, "
                f"expected {fan_in * fan_out}."
            )

        arrays += [w_flat.reshape(fan_out, fan_in).T, b]  # .inc stores (out, in)

    return arrays, header_dir


def _params_from_h5(
    parent: _ParentModel,
    spec: Any,
) -> Tuple[List[np.ndarray], str]:
    """Legacy full Keras model (``export/model.h5``) -- the only TF source.

    TensorFlow is imported here, on demand, and with its GPU hidden.  When the
    classic engine is running TF already owns the device, so the setup is
    skipped (``set_visible_devices`` after initialisation would change device
    placement mid-run).
    """
    import sys

    h5_path = _find_file(
        parent.path,
        ["export/model.h5", "model.h5", "export/*.h5", "*.h5"],
    )

    if h5_path is None:
        raise FileNotFoundError(f"No Keras .h5 model found under '{parent.path}'.")

    if "tensorflow" not in sys.modules:
        from cqpes._env import _setup_tensorflow

        _setup_tensorflow(gpu_policy="hidden")

    import tensorflow as tf

    src = tf.keras.models.load_model(h5_path, compile=False)
    weights = [np.asarray(w) for w in src.get_weights()]

    if len(weights) != 2 * spec.n_layers:
        raise ValueError(
            f"Weight count mismatch between {h5_path} and the network: "
            f"{len(weights)} vs {2 * spec.n_layers}."
        )

    return weights, h5_path


def _load_eqx_model(
    eqx_path: str,
    basis: str,
    alpha: float,
    network: NetworkConfig,
) -> Any:
    """Load a JaxPIP ``.eqx`` file.

    ``PolynomialNeuralNetwork.save`` writes a JSON hyper-parameter header
    followed by ``eqx.tree_serialise_leaves`` output, so the file must be read
    as a stream: consume the first line, then deserialise the leaves.
    """
    from cqpes._env import _setup_jax

    _setup_jax()

    import equinox as eqx
    import jax
    from jax import numpy as jnp
    from jaxpip.descriptor import PolynomialDescriptor
    from jaxpip.model import PolynomialNeuralNetwork

    with open(eqx_path, "rb") as f:
        header = json.loads(f.readline().decode("utf-8"))
        hidden_layers = [int(x) for x in header.get("hidden_layers", network.layers)]
        activation = header.get("activation", network.activation)
        eqx_alpha = float(header.get("alpha", alpha))
        decay_kernel = header.get("decay_kernel", "morse")

        descriptor = PolynomialDescriptor.from_file(
            basis_file=basis,
            alpha=eqx_alpha,
            decay_kernel=decay_kernel,
            dtype=jnp.float64,
        )
        skeleton = PolynomialNeuralNetwork(
            descriptor=descriptor,
            hidden_layers=hidden_layers,
            key=jax.random.PRNGKey(0),
            activation=activation,
        )
        model = eqx.tree_deserialise_leaves(f, skeleton)

    if hidden_layers != list(network.layers):
        raise ValueError(
            f"Exported .eqx hidden layers {hidden_layers} do not match the "
            f"parent architecture {network.layers}."
        )

    return model


def _params_from_eqx(
    parent: _ParentModel,
    spec: Any,
) -> Tuple[List[np.ndarray], str]:
    import equinox as eqx

    eqx_path = _find_eqx_path(parent.path)

    if eqx_path is None:
        raise FileNotFoundError(f"No exported .eqx model found under '{parent.path}'.")

    if parent.basis is None:
        raise RuntimeError(
            "Loading weights from an exported JaxPIP .eqx requires the basis "
            "file (.json.gz).  Set 'transfer.basis' in the config."
        )

    model = _load_eqx_model(eqx_path, parent.basis, parent.alpha, parent.network)
    linear = [
        layer for layer in model.layers.layers if isinstance(layer, eqx.nn.Linear)
    ]

    if len(linear) != spec.n_layers:
        raise ValueError(
            f"Layer count mismatch: eqx has {len(linear)} linear layers, the "
            f"network has {spec.n_layers}."
        )

    arrays: List[np.ndarray] = []

    for layer in linear:
        # eqx stores (out, in), Keras stores (in, out)
        arrays += [
            np.asarray(layer.weight, dtype=np.float64).T,
            np.asarray(layer.bias, dtype=np.float64),
        ]

    return arrays, eqx_path


def _has_ckpt(parent: _ParentModel) -> bool:
    return bool(glob.glob(os.path.join(parent.path, "ckpt", "*.h5")))


def _has_cpp_header(parent: _ParentModel) -> bool:
    return _find_file(parent.path, ["cpp_header/w1.inc", "w1.inc"]) is not None


def _has_h5(parent: _ParentModel) -> bool:
    return _find_file(
        parent.path, ["export/model.h5", "model.h5", "export/*.h5", "*.h5"]
    ) is not None


def _has_eqx(parent: _ParentModel) -> bool:
    return _find_eqx_path(parent.path) is not None


#: ``auto`` tries these in order; the first that yields weights wins
_PARENT_SOURCES = (
    ("ckpt", _params_from_ckpt, _has_ckpt),
    ("cpp_header", _params_from_cpp_header, _has_cpp_header),
    ("h5", _params_from_h5, _has_h5),
    ("jaxpip", _params_from_eqx, _has_eqx),
)


def _load_parent_arrays(
    parent: _ParentModel,
    init_from: str = "auto",
) -> Tuple[List[np.ndarray], str]:
    """Read the parent weights as a flat list (Keras ``get_weights()`` order).

    ``auto`` picks the first source that is actually present, in the documented
    precedence ``ckpt -> cpp_header -> export/model.h5 -> export/*.eqx``.  The
    probe only looks for the files; the reader then either succeeds or raises
    its own error -- errors are never swallowed.
    """
    spec = _spec_for(parent)
    readers = {name: reader for name, reader, _ in _PARENT_SOURCES}

    if init_from != "auto":
        if init_from not in readers:
            raise ValueError(
                f"Unknown init_from value {init_from!r}; choose 'auto', "
                + ", ".join(repr(name) for name in readers)
                + "."
            )

        arrays, path = readers[init_from](parent, spec)
        print(f"  [{'PARENT':^10}] Loaded weights from {init_from}: {path}")

        return arrays, path

    available = [name for name, _, probe in _PARENT_SOURCES if probe(parent)]

    if not available:
        raise RuntimeError(
            f"No parent weights found under '{parent.path}'.  Looked for "
            "ckpt/*.h5, cpp_header/w1.inc, export/model.h5 and export/*.eqx."
        )

    name = available[0]

    if len(available) > 1:
        print(
            f"  [{'PARENT':^10}] several weight sources present "
            f"({', '.join(available)}); using '{name}'"
        )

    arrays, path = readers[name](parent, spec)
    print(f"  [{'PARENT':^10}] Loaded weights from {name}: {path}")

    return arrays, path


def _load_parent_weights(net: Any, parent: _ParentModel, init_from: str) -> str:
    """Fill a Keras model with the parent weights (classic engine only)."""
    arrays, path = _load_parent_arrays(parent, init_from)
    net.set_weights(arrays)

    return path


# --------------------------------------------------------------------------- #
# frozen layers and weighted residual wrapper
# --------------------------------------------------------------------------- #
def _dense_layers(net: Any) -> List[Any]:
    return [layer for layer in net.layers if len(layer.get_weights()) > 0]


def _freeze_except_last(net: Any, unfreeze_last: int) -> List[str]:
    dense_layers = _dense_layers(net)
    if unfreeze_last > len(dense_layers):
        raise ValueError(
            f"unfreeze_last={unfreeze_last} exceeds the number of Dense layers "
            f"({len(dense_layers)})."
        )

    for layer in dense_layers:
        layer.trainable = False

    for layer in dense_layers[-unfreeze_last:]:
        layer.trainable = True

    summary = []
    for idx, layer in enumerate(dense_layers):
        status = "trainable" if layer.trainable else "frozen"
        summary.append(
            f"{idx}:{layer.input_shape[-1]}->{layer.units} {status}"
        )
    return summary


def _split_indices(
    n: int,
    split: List[float],
    seed: Optional[int] = None,
) -> Dict[str, np.ndarray]:
    """Partition ``range(n)`` exactly like ``cqpes train`` does.

    Thin wrapper around ``train._split_dataset`` so both pipelines produce the
    same train/valid/test partition for the same ``n``, ``split`` and ``seed``
    (the indices are written to ``*_idx.txt`` and consumed by ``cqpes test``).

    When ``seed`` is omitted it falls back to
    :func:`cqpes.pipeline.train._resolve_split_seed`, i.e. ``CQPES_TRAIN_SEED``.
    """
    from cqpes.pipeline.train import _resolve_split_seed, _split_dataset

    if seed is None:
        seed = _resolve_split_seed()

    return _split_dataset(np.arange(n), split, seed=seed)


def _build_transfer_data(
    source: CQPESData,
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
    ref_energy: float,
    ref_shift: float,
) -> CQPESData:
    """Re-express the high-level set in the parent's input/output scaling.

    ``ref_shift = source.ref_energy - parent.ref_energy`` moves the high-level
    V onto the parent's energy reference.  ``p_min/p_max/V_min/V_max`` are the
    scaling the frozen trunk (and the output layer) were trained with, so the
    high-level set must be mapped into the very same boxes.

    ``F`` and ``dp`` are carried over untouched: forces are differences of V,
    so the constant reference shift cancels.
    """
    V = np.asarray(source.V, dtype=np.float64) + float(ref_shift)

    return CQPESData(
        xyz=source.xyz,
        alpha=source.alpha,
        p=source.p,
        V=V,
        ref_energy=float(ref_energy),
        F=source.F,
        dp=source.dp,
        p_min=np.asarray(p_min, dtype=np.float64),
        p_max=np.asarray(p_max, dtype=np.float64),
        V_min=float(V_min),
        V_max=float(V_max),
        seed=source.seed,
    )


def _ecef_metrics(
    V_true: np.ndarray,
    V_pred: np.ndarray,
    weights: Optional[np.ndarray] = None,
) -> Dict[str, float]:
    diff = V_pred - V_true
    out: Dict[str, float] = {
        "mae_eV": float(np.mean(np.abs(diff))),
        "rmse_eV": float(np.sqrt(np.mean(diff**2))),
        "max_eV": float(np.max(np.abs(diff))),
    }
    if weights is not None:
        # Diagnostic only: the weights do not enter the fit (see the weighting
        # block in ``run_transfer``).  Standard normalized weighted RMSE,
        # sqrt(sum(w e^2)/sum(w)); the weight enters *linearly*
        # (``(w * diff) ** 2`` would square it).
        w = np.asarray(weights, dtype=np.float64)
        sw = float(np.sum(w))
        if sw > 0.0:
            out["wrmse_eV"] = float(np.sqrt(np.sum(w * diff**2) / sw))
    mask = V_true <= 0.0
    if np.any(mask):
        out["rmse_att_eV"] = float(np.sqrt(np.mean(diff[mask] ** 2)))
    return out


# --------------------------------------------------------------------------- #
# main entry point
# --------------------------------------------------------------------------- #
#: how each engine treats `-w` (kept next to the console line and the JSON)
_WEIGHTING_MODE_NOTE = {
    "objective": "weights enter the fitted residual",
    "log": "metrics + checkpoint selection only",
}


def _weighting_mode(config: "TransferConfig") -> str:
    """``"objective"`` when the weights change the fit, else ``"log"``.

    Single source of truth for the console line and
    ``transfer_info.json["weighting_semantics"]["mode"]``.
    """
    return "objective" if config.rnc_lm is not None else "log"


def _layer_summary(spec: Any, unfreeze_last: int) -> List[str]:
    """The same strings `_freeze_except_last` prints, without a Keras model."""
    first_free = max(spec.n_layers - int(unfreeze_last), 0)

    return [
        f"{i}:{spec.widths[i]}->{spec.widths[i + 1]} "
        f"{'trainable' if i >= first_free else 'frozen'}"
        for i in range(spec.n_layers)
    ]


def _freeze_mask(spec, unfreeze_last: int) -> "np.ndarray":
    """Boolean flat mask that freezes every layer but the last ``unfreeze_last``.

    Mirrors the classic path's ``layer.trainable = False``: the RNC engine then
    solves the LM system in the free subspace (see ``Trainer(freeze=...)``).
    """
    n_layers = spec.n_layers
    first_free = max(n_layers - int(unfreeze_last), 0)
    mask = np.ones(spec.n_params, dtype=bool)
    slices = spec.flat_slices()

    for i in range(n_layers):
        if i >= first_free:
            mask[slices[f"W{i}"]] = False
            mask[slices[f"b{i}"]] = False

    return mask


def _run_transfer_rnc(
    config: TransferConfig,
    opts: Any,
    parent: Any,
    dataset: Any,
    spec: Any,
    workspace: Any,
    data_out: str,
    subset_idx_map: Dict[str, np.ndarray],
    params: Dict[str, np.ndarray],
    init_source: str,
    X: np.ndarray,
    y: np.ndarray,
    V: np.ndarray,
    weights: np.ndarray,
    before: Dict[str, float],
    has_forces: bool,
    weighting: Optional[str],
    split_seed: Optional[int] = None,
) -> None:
    """Transfer learning with the JAX RNC engine (``"rnc-lm"`` block)."""
    from cqpes.pipeline.train import _warn_ignored_rnc_fit_fields
    from cqpes.rnc import functional as F
    from cqpes.rnc.spec import ForceSpec
    from cqpes.rnc.trainer import TrainingSession

    _warn_ignored_rnc_fit_fields(config.fit)

    freeze = _freeze_mask(spec, opts.unfreeze_last)
    trainable_layers = _layer_summary(spec, opts.unfreeze_last)
    n_trainable = int((~freeze).sum())

    print(f"  [{'FREEZE':^10}] {', '.join(trainable_layers)}")
    print(f"  [{'FREEZE':^10}] trainable parameters: {n_trainable}")

    force_spec = None
    f_unit = None
    if has_forces:
        if dataset.dp is None:
            raise RuntimeError(
                f"High-level data set '{config.data}' has forces but no dp.npy. "
                "Re-run 'cqpes prepare' with the 'force' entry."
            )

        f_scale = float(np.sqrt(np.mean(np.square(dataset.F))))
        if f_scale < 1.0e-12:
            f_scale = 1.0

        n_cart = int(dataset.F.shape[1] * 3)
        force_weight = float(opts.force_weight)
        fit_x = np.concatenate(
            [
                X,
                dataset.dp[:, :, 1:].reshape((dataset.n_samples, -1)),
            ],
            axis=1,
        )
        fit_y = np.concatenate(
            [
                y.reshape((-1, 1)),
                np.sqrt(force_weight)
                * dataset.F.reshape((dataset.n_samples, -1))
                / f_scale,
            ],
            axis=1,
        )
        v_p_scale = (float(dataset.V_max) - float(dataset.V_min)) / (
            dataset.p_max[1:] - dataset.p_min[1:]
        )
        force_spec = ForceSpec(
            n_feat=int(X.shape[1]),
            n_cart=n_cart,
            v_p_scale=tuple(float(v) for v in (v_p_scale / f_scale)),
            force_weight=force_weight,
        )
        f_unit = (
            float(f_scale / np.sqrt(force_weight) * 1.0e3)
            if force_weight > 0.0
            else None
        )
        print(
            f"  [{'FORCE':^10}] Force-aided TL | force_weight={force_weight:g} | "
            f"F_rms={f_scale:.4f} eV/A"
        )
    else:
        fit_x, fit_y = X, y

    print(
        f"  [{'ENGINE':^10}] cqpes.rnc RNC-LM (order={config.rnc_lm.rnc_order}, "
        f"accept={config.rnc_lm.accept})"
    )

    child_fit = FitConfig(
        lr=config.fit.lr,
        epoch=config.fit.epoch,
        batch_size=config.fit.batch_size,
        patience=config.fit.patience,
        force_weight=float(opts.force_weight) if has_forces else config.fit.force_weight,
    )
    child_train_config = TrainConfig(
        data=data_out,
        workdir=workspace.path,
        network=parent.network,
        fit=child_fit,
        lm=None,
        rnc_lm=config.rnc_lm,
        split=config.split,
        split_seed=split_seed,
    )
    workspace.backup_artifacts(data_out, child_train_config, weighting=weighting)

    s_v = (float(dataset.V_max) - float(dataset.V_min)) / 2.0
    n_residuals_per_sample = (1 + force_spec.n_cart) if force_spec is not None else 1

    session = TrainingSession(
        spec,
        fit_x,
        fit_y,
        train_idx=subset_idx_map["train"],
        valid_idx=subset_idx_map["valid"],
        test_idx=subset_idx_map["test"],
        sample_weight=weights,
        cfg=config.rnc_lm.to_minimize(n_residuals_per_sample=n_residuals_per_sample),
        workdir=workspace.path,
        epochs=config.fit.epoch,
        patience=config.fit.patience,
        e_unit=s_v * 1e3,
        train_config=child_train_config,
        freeze=freeze,
        force_spec=force_spec,
        f_unit=f_unit,
    )
    result = session.run(params={k: np.asarray(v) for k, v in params.items()})

    # physical errors after TL
    final_params = spec.from_flat(result.state.flat)
    pred_scaled = np.asarray(F.predict(final_params, spec, X)).reshape(-1)
    V_tl = float(dataset.V_min) + (pred_scaled + 1.0) * (
        float(dataset.V_max) - float(dataset.V_min)
    ) / 2.0
    after = _ecef_metrics(V, V_tl, weights)

    info = {
        "parent": parent.path,
        "data": config.data,
        "unfreeze_last": opts.unfreeze_last,
        "lm_engine": "rnc-lm",
        "lm_engine_label": (
            f"cqpes.rnc RNC-LM (order={config.rnc_lm.rnc_order}, "
            f"accept={config.rnc_lm.accept}, solve={session.trainer.solve_kind})"
        ),
        "weighting": (
            os.path.abspath(weighting) if weighting is not None else "uniform"
        ),
        "weighting_semantics": {
            "mode": _weighting_mode(config),
            "monitor": "val_wmse = sum(w * e^2) / sum(w)",
            "reported_wrmse": "sqrt(sum(w * e^2) / sum(w))",
            "note": "weights enter the fitted residual (sqrt(w) * (y - pred))",
        },
        "init_from": opts.init_from,
        "init_source": init_source,
        "n_points": int(dataset.n_samples),
        "n_trainable_parameters": int((~freeze).sum()),
        "n_frozen_parameters": int(freeze.sum()),
        "scaling": {
            "p_min": np.asarray(dataset.p_min).tolist(),
            "p_max": np.asarray(dataset.p_max).tolist(),
            "V_min": float(dataset.V_min),
            "V_max": float(dataset.V_max),
            "ref_energy": float(dataset.ref_energy),
            "alpha": float(dataset.alpha),
        },
        "before": before,
        "after": after,
        "fit": {
            "lr": config.fit.lr,
            "epoch": config.fit.epoch,
            "batch_size": config.fit.batch_size,
        },
        "split": list(config.split),
        "trainable_layers": trainable_layers,
        "stopped": result.stopped,
        "epochs_run": len(result.logs),
        "best_epoch": result.best_epoch,
        "checkpoints": [os.path.relpath(p, workspace.path) for p in result.checkpoints],
    }

    with open(os.path.join(workspace.path, "transfer_info.json"), "w") as f:
        json.dump(info, f, indent=4)

    print("-" * 80)
    print(
        f"  [{'RESULT':^10}] after TL: "
        f"MAE={after['mae_eV'] * 1e3:.4f} meV, "
        f"RMSE={after['rmse_eV'] * 1e3:.4f} meV, "
        f"wRMSE={after['wrmse_eV'] * 1e3:.4f} meV, "
        f"max={after['max_eV'] * 1e3:.4f} meV"
    )
    print(f"  [{'SAVED':^10}] {workspace.path}")
    print(f"  [{'NEXT':^10}] cqpes export -t jaxpip {workspace.path}")


def run_transfer(
    config: TransferConfig,
    weighting: Optional[str] = None,
) -> None:
    from cqpes.pipeline.train import (
        _describe_split_seed,
        _evaluate_weights,
        _load_weighting_func,
        _normalise_weights_per_split,
        _resolve_split_seed_with_source,
        _save_indices,
        _save_seeds,
    )

    opts = config.transfer

    # ------------------------------------------------------------------ #
    # 1. parent model
    # ------------------------------------------------------------------ #
    print(f"  [{'PARENT':^10}] {config.parent}")
    parent = _load_parent_model(config.parent, transfer_basis=opts.basis)

    if config.network is not None:
        if list(config.network.layers) != list(parent.network.layers):
            raise ValueError(
                "config.network does not match the parent architecture: "
                f"{config.network.layers} vs {parent.network.layers}"
            )
        parent.network = config.network

    # ------------------------------------------------------------------ #
    # 2. high-level data + parent scaling
    # ------------------------------------------------------------------ #
    source = CQPESData.from_dir(config.data)

    n_feat = len(parent.p_min) - 1
    if source.p.shape[1] != len(parent.p_min):
        raise ValueError(
            f"PIP dimension mismatch: high-level data has {source.p.shape[1]} "
            f"features (including the constant column), parent expects "
            f"{len(parent.p_min)}.  Re-run 'cqpes prepare' with the parent basis."
        )

    if abs(source.alpha - parent.alpha) > 1.0e-8:
        raise ValueError(
            f"Morse alpha mismatch: data={source.alpha}, parent={parent.alpha}. "
            "The PIP features are not comparable."
        )

    # keep the parent's energy reference convention
    ref_shift = float(source.ref_energy - parent.ref_energy)
    if abs(ref_shift) > 1.0e-12:
        print(
            f"  [{'REF':^10}] Shifting high-level V by {ref_shift:+.8f} "
            "to match the parent reference energy."
        )

    n_dense_total = len(parent.network.layers) + 1  # hidden layers + output
    if not opts.use_parent_scaling and opts.unfreeze_last < n_dense_total:
        raise ValueError(
            "transfer.use_parent_scaling=False is only allowed when all Dense "
            "layers are unfrozen (full fine-tuning).  A frozen trunk trained "
            "in the parent feature space cannot be combined with a new "
            "p_min/p_max scaling."
        )

    p_min = parent.p_min if opts.use_parent_scaling else source.p_min
    p_max = parent.p_max if opts.use_parent_scaling else source.p_max
    V_min = parent.V_min if opts.use_parent_scaling else source.V_min
    V_max = parent.V_max if opts.use_parent_scaling else source.V_max

    dataset = _build_transfer_data(
        source,
        p_min=p_min,
        p_max=p_max,
        V_min=V_min,
        V_max=V_max,
        ref_energy=parent.ref_energy,
        ref_shift=ref_shift,
    )
    if opts.use_parent_scaling:
        print(
            f"  [{'SCALE':^10}] Using parent scaling "
            f"(V: {V_min:.6f} .. {V_max:.6f} eV)"
        )

    X = dataset.X[:, 1:]
    y = dataset.y.reshape((-1, 1))
    V = dataset.V

    print(
        f"  [{'DATA':^10}] {dataset.n_samples} high-level points | "
        f"V = {V.min():.6f} .. {V.max():.6f} eV"
    )

    # ------------------------------------------------------------------ #
    # 3. optional pluggable weighting -- same *option*, engine-dependent
    #    semantics:
    #      rnc-lm  -> the weight enters the residual (a genuine WLS)
    #      lm      -> upstream `tf_levenberg_marquardt` only weights the
    #                 metric stream, so the fitted objective stays unweighted
    #    The console line and `transfer_info.json` both read the same mode.
    # ------------------------------------------------------------------ #
    weight_func = _load_weighting_func(weighting)
    weights = _evaluate_weights(weight_func, V)
    weight_mode = _weighting_mode(config)

    print(
        f"  [{'WEIGHT':^10}] mode={weight_mode} ({_WEIGHTING_MODE_NOTE[weight_mode]}) | "
        f"w in [{weights.min():g}, {weights.max():g}], "
        f"{int(np.sum(weights < 1.0))}/{len(weights)} points down-weighted"
    )

    # ------------------------------------------------------------------ #
    # 3.5 child workspace + train/valid/test split -- engine agnostic
    #
    # Same contract as `cqpes train`: the workspace exists before either
    # engine runs, and the split is drawn once, written to `*_idx.txt` once
    # and printed once, so `rnc-lm` and `lm` see exactly the same partition
    # for the same CQPES_TRAIN_SEED.
    # ------------------------------------------------------------------ #
    workspace = ExperimentWorkspace.create(config.workdir)
    print(f"  [{'WORKDIR':^10}] {workspace.path}")

    data_out = os.path.join(workspace.path, "transfer_data")
    dataset.to_dir(data_out)

    split_seed, split_seed_source = _resolve_split_seed_with_source(
        config_seed=config.split_seed,
        data_seed=source.seed,
    )
    subset_idx_map = _split_indices(dataset.n_samples, config.split, seed=split_seed)
    _save_indices(subset_idx_map, workspace.path)
    _save_seeds(
        workspace.path,
        split_seed=split_seed,
        split_seed_source=split_seed_source,
        init_seed=None,
        init_seed_source="parent",
    )
    print(
        f"  [{'SPLIT':^10}] train/valid/test = "
        f"{len(subset_idx_map['train'])}/{len(subset_idx_map['valid'])}/"
        f"{len(subset_idx_map['test'])} | "
        f"seed={_describe_split_seed(split_seed, split_seed_source)}"
    )

    # carry the PIP basis / MSA engine so that cqpes export/predict can work
    if parent.basis is not None and os.path.exists(parent.basis):
        shutil.copy2(
            parent.basis, os.path.join(data_out, os.path.basename(parent.basis))
        )

    # ------------------------------------------------------------------ #
    # 4. engine routing, before any framework object exists
    #
    # The JAX path needs the parent *numbers*, not a Keras model: importing
    # TensorFlow here would create a CUDA context (TF 2.x then reserves most of
    # the device) and force the Keras-2 shim, for what is a weight read.
    # ------------------------------------------------------------------ #
    has_forces = dataset.F is not None

    if config.rnc_lm is not None:
        from cqpes.rnc import functional as F
        from cqpes.rnc import io as rnc_io

        spec = _spec_for(parent)
        arrays, init_source = _load_parent_arrays(parent, opts.init_from)
        params = rnc_io.from_keras_weights(arrays, spec)

        V_parent = V_min + (
            np.asarray(F.predict(params, spec, X)).reshape(-1) + 1.0
        ) * (V_max - V_min) / 2.0
        before = _ecef_metrics(V, V_parent, weights)
        print(
            f"  [{'PARENT':^10}] before TL: "
            f"RMSE={before['rmse_eV'] * 1e3:.4f} meV, "
            f"wRMSE={before['wrmse_eV'] * 1e3:.4f} meV"
        )

        _run_transfer_rnc(
            config=config,
            opts=opts,
            parent=parent,
            dataset=dataset,
            spec=spec,
            workspace=workspace,
            data_out=data_out,
            subset_idx_map=subset_idx_map,
            params=params,
            init_source=init_source,
            X=X,
            y=y,
            V=V,
            weights=weights,
            before=before,
            has_forces=has_forces,
            weighting=weighting,
            split_seed=split_seed,
        )

        return

    # ------------------------------------------------------------------ #
    # 5. classic LM: TensorFlow *is* the engine, so it owns the device here
    # ------------------------------------------------------------------ #
    from cqpes._env import _setup_tensorflow

    # before ``cqpes.utils.model``: importing it imports TensorFlow, and the
    # Keras-2 binding has to be in place first
    _setup_tensorflow(use_gpu=True)

    from cqpes.utils.model import PIPNNForceModel, build_network

    import tensorflow as tf
    from tensorflow.keras.callbacks import EarlyStopping, TensorBoard

    net = build_network(
        TrainConfig(
            data=config.data,
            workdir=config.workdir,
            network=parent.network,
            fit=FitConfig(),
            lm=LMConfig(),
            split=[1.0, 0.0, 0.0],
        ),
        input_dim=n_feat,
    )
    net.build((None, n_feat))

    _load_parent_weights(net, parent, opts.init_from)

    trainable_layers = _freeze_except_last(net, opts.unfreeze_last)
    print(f"  [{'FREEZE':^10}] {', '.join(trainable_layers)}")
    n_trainable = int(
        sum(np.prod(w.shape) for w in net.trainable_weights)
    )
    print(f"  [{'FREEZE':^10}] trainable parameters: {n_trainable}")

    # parent predictions before the refit (for reporting)
    V_parent = V_min + (
        np.asarray(net.predict(X, verbose=0)).reshape(-1) + 1.0
    ) * (V_max - V_min) / 2.0
    before = _ecef_metrics(V, V_parent, weights)
    print(
        f"  [{'PARENT':^10}] before TL: "
        f"RMSE={before['rmse_eV'] * 1e3:.4f} meV, "
        f"wRMSE={before['wrmse_eV'] * 1e3:.4f} meV"
    )

    # ------------------------------------------------------------------ #
    # 5.5 packed inputs / targets (energy | force) + sqrt(w)
    # ------------------------------------------------------------------ #
    if has_forces:
        if dataset.dp is None:
            raise RuntimeError(
                f"High-level data set '{config.data}' has forces but no dp.npy. "
                "Re-run 'cqpes prepare' with the 'force' entry."
            )

        f_scale = float(np.sqrt(np.mean(np.square(dataset.F))))
        if f_scale < 1.0e-12:
            f_scale = 1.0

        n_cart = dataset.F.shape[1] * 3
        force_weight = opts.force_weight

        fit_x = np.concatenate(
            [
                X,
                dataset.dp[:, :, 1:].reshape((dataset.n_samples, -1)),
            ],
            axis=1,
        )
        fit_y = np.concatenate(
            [
                y.reshape((-1, 1)),
                np.sqrt(force_weight)
                * dataset.F.reshape((dataset.n_samples, -1))
                / f_scale,
            ],
            axis=1,
        )

        v_p_scale = (V_max - V_min) / (p_max[1:] - p_min[1:])
        inner = PIPNNForceModel(
            network=net,
            n_cart=n_cart,
            v_p_scale=v_p_scale / f_scale,
            force_weight=force_weight,
        )
        inner.build((None, fit_x.shape[1]))

        print(
            f"  [{'FORCE':^10}] Force-aided TL | force_weight={force_weight:g} | "
            f"F_rms={f_scale:.4f} eV/A"
        )
    else:
        inner = net
        fit_x = X
        fit_y = y

    # The weights are NOT folded into the data here: they are handed to keras'
    # ``fit(sample_weight=...)`` below and enter the residual inside the
    # engine (``Trainer._residuals``), exactly like ``cqpes train -w``.
    model = inner
    model.build((None, fit_x.shape[1]))

    # 6. LM engine (must be given explicitly)
    #
    # The parent's training settings are deliberately NOT inherited: the LM
    # configuration tuned for a full 8k-parameter fit (dense Jacobian, well
    # conditioned) is not a valid optimizer for a 33-65 parameter linear head
    # on frozen features, which are strongly collinear.  In particular the
    # parent's `lambda_min` is usually small enough to be a no-op (upstream
    # `tf_levenberg_marquardt` clamps the damping at its own `min_value`), and
    # silently reusing it removes the only variance control the TL fit has.
    # ------------------------------------------------------------------ #
    lm_cfg = config.lm

    if lm_cfg is None:  # pragma: no cover - TrainConfig validation guarantees one
        raise ValueError("the classic branch needs an 'lm' block")

    # classic LM only (same package as `cqpes train`)
    import tf_levenberg_marquardt as lm_module

    compile_kwargs = dict(
        damping_algorithm=lm_module.damping.DampingAlgorithm(
            adaptive_scaling=lm_cfg.adaptive_scaling,
            fletcher=lm_cfg.fletcher,
        ),
        solve_method=lm_cfg.solve_method,
        jacobian_max_num_rows=lm_cfg.jacobian_max_num_rows,
    )
    engine_label = "tf_levenberg_marquardt classic LM"

    print(f"  [{'ENGINE':^10}] {engine_label} (settings from transfer.json)")

    child_train_config = TrainConfig(
        data=data_out,
        workdir=workspace.path,
        network=parent.network,
        fit=config.fit,
        lm=lm_cfg,
        split=config.split,
        split_seed=split_seed,
    )
    workspace.backup_artifacts(data_out, child_train_config, weighting=weighting)

    # Weights are defined up to scale; normalise each split to mean 1 so the
    # engine (which normalises per batch) and Keras' metrics agree exactly.
    weights = _normalise_weights_per_split(weights, subset_idx_map)

    # ------------------------------------------------------------------ #
    # 7. compile + fit
    # ------------------------------------------------------------------ #
    # The trust-ratio (RNC) step implementation in the vendored LM engine
    # assumes an overdetermined residual system.  With very small high-level
    # sets (or unfreeze_last >= 2) there can be more trainable parameters than
    # residuals; the classic LM step handles that case correctly, so switch to
    # it explicitly.
    n_residuals = int(fit_y.shape[1] * len(subset_idx_map["train"]))
    if n_residuals < n_trainable:
        print(
            f"  [{'INFO':^10}] underdetermined problem: "
            f"{n_residuals} residuals < {n_trainable} parameters; "
            "the classic LM engine handles this natively."
        )

    wrapper = lm_module.model.ModelWrapper(model)

    # NOTE on weighting: identical to ``cqpes train -w``.  The weights reach
    # ``Trainer._residuals`` (r = sqrt(w) * (y - pred)), so the LM solve is a
    # weighted least squares; with per-split mean-1 normalisation
    # ``loss == wmse`` and ``val_loss == val_wmse``, and ``mse`` stays the
    # unweighted reference.
    wrapper.compile(
        optimizer=tf.keras.optimizers.SGD(learning_rate=config.fit.lr),
        loss=lm_module.loss.MeanSquaredError(),
        metrics=[tf.keras.metrics.MeanSquaredError(name="mse")],
        weighted_metrics=[tf.keras.metrics.MeanSquaredError(name="wmse")],
        **compile_kwargs,
    )

    callbacks = [TensorBoard(workspace.get_subpath("log"))]

    has_valid = len(subset_idx_map["valid"]) > 0
    if has_valid and config.fit.patience > 0:
        callbacks.append(
            EarlyStopping(
                monitor="val_wmse",
                patience=config.fit.patience,
                restore_best_weights=True,
            )
        )

    batch_size = (
        len(subset_idx_map["train"])
        if config.fit.batch_size == -1
        else config.fit.batch_size
    )

    print(
        f"  [{'TRAIN':^10}] unfreeze_last={opts.unfreeze_last} | "
        f"epochs={config.fit.epoch} | batch={batch_size} | "
        f"train/valid/test={len(subset_idx_map['train'])}/"
        f"{len(subset_idx_map['valid'])}/{len(subset_idx_map['test'])}"
    )
    print("-" * 80)

    fit_kwargs: Dict[str, Any] = {}
    if has_valid:
        fit_kwargs["validation_data"] = (
            fit_x[subset_idx_map["valid"]],
            fit_y[subset_idx_map["valid"]],
            weights[subset_idx_map["valid"]],
        )

    wrapper.fit(
        fit_x[subset_idx_map["train"]],
        fit_y[subset_idx_map["train"]],
        sample_weight=weights[subset_idx_map["train"]],
        batch_size=batch_size,
        epochs=config.fit.epoch,
        callbacks=callbacks,
        verbose=2,
        **fit_kwargs,
    )

    # ------------------------------------------------------------------ #
    # 8. save a child workspace that `cqpes export/test/predict` understands
    # ------------------------------------------------------------------ #
    ckpt_dir = workspace.get_subpath("ckpt")
    ckpt_path = os.path.join(
        ckpt_dir,
        "model_epoch_0000_val_mse_0.00000e+00.weights.h5",
    )

    # The exported workspace must contain the *bare* model, so that `cqpes
    # export` can rebuild it with ModelWrapper(network) /
    # ModelWrapper(PIPNNForceModel) and load by name.  Weights are log-only
    # again, so there is no sqrt(w) column and the input width is fit_x's own.
    save_wrapper = lm_module.model.ModelWrapper(inner)
    save_wrapper.build(input_shape=(None, fit_x.shape[1]))
    save_wrapper.save_weights(ckpt_path)

    # physical errors after TL
    V_tl = V_min + (
        np.asarray(net.predict(X, verbose=0)).reshape(-1) + 1.0
    ) * (V_max - V_min) / 2.0
    after = _ecef_metrics(V, V_tl, weights)

    info = {
        "parent": parent.path,
        "data": config.data,
        "unfreeze_last": opts.unfreeze_last,
        "lm_engine": "lm",
        "lm_engine_label": engine_label,
        "weighting": (
            os.path.abspath(weighting) if weighting is not None else "uniform"
        ),
        # Same policy as `cqpes train -w`: weights reach the metric stream
        # (metrics / early stopping / checkpoint selection) but not the LM
        # objective, which stays an unweighted MSE.
        "weighting_semantics": {
            "mode": _weighting_mode(config),
            "monitor": "val_wmse = sum(w * e^2) / sum(w)",
            "reported_wrmse": "sqrt(sum(w * e^2) / sum(w))",
            "note": "weights do not enter the fitted objective (same as cqpes train -w)",
        },
        "init_from": opts.init_from,
        "n_points": int(dataset.n_samples),
        "n_trainable_parameters": n_trainable,
        "scaling": {
            "p_min": p_min.tolist(),
            "p_max": p_max.tolist(),
            "V_min": float(V_min),
            "V_max": float(V_max),
            "ref_energy": float(dataset.ref_energy),
            "alpha": float(dataset.alpha),
        },
        "before": before,
        "after": after,
        "fit": {
            "lr": config.fit.lr,
            "epoch": config.fit.epoch,
            "batch_size": batch_size,
        },
        "split": list(config.split),
        "trainable_layers": trainable_layers,
        "checkpoint": os.path.relpath(ckpt_path, workspace.path),
    }
    with open(os.path.join(workspace.path, "transfer_info.json"), "w") as f:
        json.dump(info, f, indent=4)

    print("-" * 80)
    print(
        f"  [{'RESULT':^10}] after TL: "
        f"MAE={after['mae_eV'] * 1e3:.4f} meV, "
        f"RMSE={after['rmse_eV'] * 1e3:.4f} meV, "
        f"wRMSE={after['wrmse_eV'] * 1e3:.4f} meV, "
        f"max={after['max_eV'] * 1e3:.4f} meV"
    )
    print(f"  [{'SAVED':^10}] {workspace.path}")
    print(f"  [{'NEXT':^10}] cqpes export -t jaxpip {workspace.path}")
