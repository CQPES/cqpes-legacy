import glob
import json
import os
from typing import Any, Literal, Sequence

import h5py
import numpy as np

from cqpes.types import TrainConfig
from cqpes.utils.train import find_best_checkpoint, find_last_checkpoint
from cqpes.utils.weights import load_arrays, save_keras_model_h5
from cqpes.utils.workspace import ExperimentWorkspace

_ACT_MAP = {
    "linear": 0,
    "tanh": 1,
    "sigmoid": 2,
    "isru": 3,
}


def _model_to_arrays(model: Any) -> list[np.ndarray]:
    """Extract alternating ``[W0, b0, ...]`` from a Keras Sequential model."""
    out: list[np.ndarray] = []
    for layer in model.layers:
        W, b = layer.get_weights()
        out.extend([np.asarray(W, dtype=np.float64), np.asarray(b, dtype=np.float64)])
    return out


def _arrays2potfit(
    arrays: Sequence[np.ndarray],
    activation: str,
    output_dir: str,
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
) -> tuple[str, str]:
    weights_file = os.path.join(output_dir, "weights.txt")
    biases_file = os.path.join(output_dir, "biases.txt")

    n_layers = len(arrays) // 2
    input_dim = int(arrays[0].shape[0])
    output_dim = int(arrays[-2].shape[1])
    hidden_units = [int(arrays[2 * i].shape[1]) for i in range(n_layers - 1)]
    total_params = sum(int(np.asarray(a).size) for a in arrays)

    act_id = _ACT_MAP.get(activation)
    if act_id is None:
        raise ValueError(
            f"Activation '{activation}' not supported for txt export."
        )

    # weights.txt
    with open(weights_file, "w") as f:
        print(
            f"{input_dim:8d}"
            f"{(n_layers - 1):8d}"
            f"{output_dim:8d}",
            file=f,
        )

        for units in hidden_units:
            print(f"{units:8d}", end="", file=f)
        print("", file=f)

        print(f"{act_id:8d}{total_params:8d}", file=f)

        pdela = 0.5 * (
            np.concatenate((p_max[1:], [V_max]))
            - np.concatenate((p_min[1:], [V_min]))
        )

        pavga = 0.5 * (
            np.concatenate((p_max[1:], [V_max]))
            + np.concatenate((p_min[1:], [V_min]))
        )

        for x in pdela:
            print(f"{x:20.16f}\t", end="", file=f)

        print("", file=f)

        for x in pavga:
            print(f"{x:20.16f}\t", end="", file=f)

        print("", file=f)

        for i in range(n_layers):
            W = np.asarray(arrays[2 * i], dtype=np.float64)
            for w in W.T.flatten():
                print(f"{w:40.20f}", file=f)

    # biases.txt
    with open(biases_file, "w") as f:
        for i in range(n_layers):
            b = np.asarray(arrays[2 * i + 1], dtype=np.float64)
            for x in b:
                print(f"{x:40.20f}", file=f)

    return weights_file, biases_file


def _model2potfit(
    model: Any,  # tf.keras.Model
    output_dir: str,
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
) -> tuple[str, str]:
    act_name = model.layers[0].get_config()["activation"]
    return _arrays2potfit(
        _model_to_arrays(model),
        activation=act_name,
        output_dir=output_dir,
        p_min=p_min,
        p_max=p_max,
        V_min=V_min,
        V_max=V_max,
    )


def _arrays2cpp_header(
    arrays: Sequence[np.ndarray],
    output_dir: str,
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
) -> None:
    """Export NN weights/biases as .inc files for Eigen comma-initializer."""

    def _write_inc(name: str, values: np.ndarray) -> str:
        path = os.path.join(output_dir, f"{name}.inc")
        with open(path, "w") as f:
            for i, v in enumerate(values):
                comma = "," if i < len(values) - 1 else ""
                f.write(f"  {v:.20e}{comma}\n")
        return path

    pdela = 0.5 * (
        np.concatenate((p_max[1:], [V_max]))
        - np.concatenate((p_min[1:], [V_min]))
    )

    pavga = 0.5 * (
        np.concatenate((p_max[1:], [V_max]))
        + np.concatenate((p_min[1:], [V_min]))
    )

    _write_inc("pdel", pdela)
    _write_inc("pavg", pavga)

    n_layers = len(arrays) // 2
    for idx in range(n_layers):
        W = np.asarray(arrays[2 * idx], dtype=np.float64)
        b = np.asarray(arrays[2 * idx + 1], dtype=np.float64)

        _write_inc(f"w{idx + 1}", W.T.flatten())
        _write_inc(f"b{idx + 1}", b)


def _model2cpp_header(
    model: Any,  # tf.keras.Model
    output_dir: str,
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
) -> None:
    _arrays2cpp_header(
        _model_to_arrays(model),
        output_dir=output_dir,
        p_min=p_min,
        p_max=p_max,
        V_min=V_min,
        V_max=V_max,
    )


def _arrays2keras_h5(
    arrays: Sequence[np.ndarray],
    activation: str,
    output_dir: str,
    alpha: float,
    ref_energy: float,
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
) -> str:
    h5_path = os.path.join(output_dir, "model.h5")

    # write full Keras-2 Sequential HDF5 directly via h5py (TF-free)
    save_keras_model_h5(h5_path, arrays, activation=activation)

    # attach physical metadata
    with h5py.File(h5_path, "a") as f:
        g = f.require_group("phys_metadata")

        g.attrs["alpha"] = alpha
        g.attrs["ref_energy"] = ref_energy

        g.attrs["V_min"] = V_min
        g.attrs["V_max"] = V_max

        for key, val in {"p_min": p_min, "p_max": p_max}.items():
            if key in g:
                del g[key]

            g.create_dataset(name=key, data=val)

    return h5_path


def _model2keras(
    model: Any,  # tf.keras.Model
    output_dir: str,
    alpha: float,
    ref_energy: float,
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
) -> str:
    act_name = model.layers[0].get_config()["activation"]
    return _arrays2keras_h5(
        _model_to_arrays(model),
        activation=act_name,
        output_dir=output_dir,
        alpha=alpha,
        ref_energy=ref_energy,
        p_min=p_min,
        p_max=p_max,
        V_min=V_min,
        V_max=V_max,
    )


def _arrays2jaxpip(
    arrays: Sequence[np.ndarray],
    activation: str,
    basis_file: str,
    output_dir: str,
    alpha: float,
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
) -> str:
    from cqpes._env import _setup_jax

    _setup_jax()

    import equinox as eqx
    import jax
    from jax import numpy as jnp

    from jaxpip.descriptor import PolynomialDescriptor
    from jaxpip.model import FeatureScaler, PolynomialNeuralNetwork

    descriptor = PolynomialDescriptor.from_file(
        basis_file=basis_file,
        alpha=alpha,
        decay_kernel="morse",  # TODO: reciprocal
        dtype=jnp.float64,
    )

    n_layers = len(arrays) // 2
    hidden_units = [int(arrays[2 * i].shape[1]) for i in range(n_layers - 1)]

    skeleton = PolynomialNeuralNetwork(
        descriptor=descriptor,
        hidden_layers=hidden_units,
        key=jax.random.PRNGKey(114514),
        activation=activation,
    )

    new_model = skeleton

    linear_indices = [
        i
        for i, layer in enumerate(new_model.layers.layers)
        if isinstance(layer, eqx.nn.Linear)
    ]

    for k_idx, eqx_idx in enumerate(linear_indices):
        W_keras = np.asarray(arrays[2 * k_idx], dtype=np.float64)
        b_keras = np.asarray(arrays[2 * k_idx + 1], dtype=np.float64)

        # NOTE: Transpose required (Keras (in, out) -> Equinox (out, in))
        W_jax = jnp.array(W_keras.T, dtype=jnp.float64)
        b_jax = jnp.array(b_keras, dtype=jnp.float64)

        new_model = eqx.tree_at(
            where=lambda m, idx=eqx_idx: (
                m.layers.layers[idx].weight,
                m.layers.layers[idx].bias,
            ),
            pytree=new_model,
            replace=(W_jax, b_jax),
        )

    new_scaler = FeatureScaler(
        p_min=jnp.array(p_min[1:], dtype=jnp.float64),
        p_max=jnp.array(p_max[1:], dtype=jnp.float64),
        V_min=jnp.array(V_min, dtype=jnp.float64),
        V_max=jnp.array(V_max, dtype=jnp.float64),
    )

    new_model = eqx.tree_at(
        where=lambda m: m.scaler,
        pytree=new_model,
        replace=new_scaler,
    )

    eqx_path = os.path.join(output_dir, "jaxpip_network.eqx")
    new_model.save(eqx_path)

    return eqx_path


def _model2jaxpip(
    model: Any,  # tf.keras.Model
    basis_file: str,
    output_dir: str,
    alpha: float,
    p_min: np.ndarray,
    p_max: np.ndarray,
    V_min: float,
    V_max: float,
) -> str:
    act_name = model.layers[0].get_config()["activation"]
    return _arrays2jaxpip(
        _model_to_arrays(model),
        activation=act_name,
        basis_file=basis_file,
        output_dir=output_dir,
        alpha=alpha,
        p_min=p_min,
        p_max=p_max,
        V_min=V_min,
        V_max=V_max,
    )


def run_export(
    workdir_path: str,
    export_type: Literal["h5", "potfit", "jaxpip", "cpp_header"],
    checkpoint: Literal["best", "last"] = "best",
) -> None:
    # 1. existing workspace
    workspace = ExperimentWorkspace.from_existing(workdir_path)
    config_path = os.path.join(workspace.path, "train.json")

    # 2. load train config
    # workspace snapshot: tolerate fields the current engine dropped
    train_config = TrainConfig.from_json(config_path, strict_rnc=False)

    # find jaxpip basis
    basis_file = None
    if export_type == "jaxpip":
        json_files = glob.glob(os.path.join(workspace.path, "*.json.gz"))
        if not json_files:
            json_files = glob.glob(os.path.join(train_config.data, "*.json.gz"))

        if len(json_files) == 0:
            raise RuntimeError("Error: No JaxPIP basis json found")
        elif len(json_files) == 1:
            basis_file = json_files[0]
        elif len(json_files) > 1:
            raise RuntimeError(
                f"Error: Multiple JaxPIP basis json found: {json_files}"
            )

    # 3. load morse range parameter & scale factor
    alpha = np.load(os.path.join(workspace.path, "alpha.npy")).item()
    ref_energy = np.load(os.path.join(workspace.path, "ref_energy.npy")).item()

    phys_dict = {
        k: np.load(os.path.join(workspace.path, f"{k}.npy"))
        for k in ["p_min", "p_max", "V_min", "V_max"]
    }

    for k in ["V_min", "V_max"]:
        phys_dict[k] = phys_dict[k].item()

    # 4. auto detect checkpoint & load weights directly via h5py (TF-free)
    if checkpoint == "last":
        ckpt_path, ckpt_label = find_last_checkpoint(workspace.path)
    elif checkpoint == "best":
        ckpt_path, ckpt_label = find_best_checkpoint(workspace.path)
    else:
        raise ValueError(
            f"checkpoint must be 'best' or 'last', got {checkpoint!r}"
        )
    arrays = load_arrays(ckpt_path)

    input_dim = len(phys_dict["p_min"]) - 1
    if int(arrays[0].shape[0]) != input_dim:
        raise ValueError(
            f"Checkpoint input dim {arrays[0].shape[0]} != expected {input_dim} "
            f"from p_min.npy in {workspace.path}"
        )

    n_layers = len(arrays) // 2
    hidden_units = [int(arrays[2 * i].shape[1]) for i in range(n_layers - 1)]
    activation = str(train_config.network.activation)

    # 5. export
    if export_type == "cpp_header":
        export_dir = workspace.get_subpath("cpp_header")
    else:
        export_dir = workspace.get_subpath("export")
    os.makedirs(export_dir, exist_ok=True)

    if export_type == "h5":
        model_h5 = _arrays2keras_h5(
            arrays,
            activation=activation,
            output_dir=export_dir,
            alpha=alpha,
            ref_energy=ref_energy,
            **phys_dict,
        )

        print(
            f"  [{'H5':^10}] Saved Keras-compatible HDF5 model to: "
            f"{os.path.basename(model_h5)}"
        )
    elif export_type == "potfit":
        weights_path, biases_path = _arrays2potfit(
            arrays,
            activation=activation,
            output_dir=export_dir,
            **phys_dict,
        )

        print(
            f"  [{'POTFIT':^10}] Saved potfit model to "
            f"{os.path.basename(weights_path)} and "
            f"{os.path.basename(biases_path)}"
        )
    elif export_type == "jaxpip":
        assert basis_file is not None
        model_eqx = _arrays2jaxpip(
            arrays,
            activation=activation,
            basis_file=basis_file,
            output_dir=export_dir,
            alpha=alpha,
            **phys_dict,
        )

        print(
            f"  [{'JAXPIP':^10}] Saved pure Equinox model to: "
            f"{os.path.basename(model_eqx)}"
        )
    elif export_type == "cpp_header":
        _arrays2cpp_header(
            arrays,
            output_dir=export_dir,
            **phys_dict,
        )
        print(
            f"  [{'CPP_HEADER':^10}] Saved cpp header to: "
            f"{export_dir}"
        )

    meta_path = os.path.join(export_dir, "model_info.json")

    with open(meta_path, "w") as f:
        json.dump(
            {
                "alpha": alpha,
                "ref_energy": ref_energy,
                "decay_kernel": "morse",  # TODO: reciprocal
                "feature_dim": input_dim,
                "hidden_layers": hidden_units,
                "activation": activation,
                "checkpoint": checkpoint,
                "checkpoint_file": os.path.basename(ckpt_path),
                "checkpoint_label": ckpt_label,
            },
            f,
            indent=4,
        )

    print(f"  [{'DONE':^10}] Results saved to {export_dir}")
