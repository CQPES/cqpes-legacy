import os
from typing import Dict

import numpy as np
import pandas as pd
import scienceplots  # noqa: F401
from matplotlib import pyplot as plt
from sklearn.metrics import mean_absolute_error, mean_squared_error

from cqpes.types import CQPESData, TrainConfig
from cqpes.utils.forces import compute_v_p_scale
from cqpes.utils.mlp import mlp_forward, mlp_forward_and_grad
from cqpes.utils.train import find_best_checkpoint
from cqpes.utils.weights import load_arrays
from cqpes.utils.workspace import ExperimentWorkspace

# 1 eV in cm^-1 (CODATA 2022: 219474.63136314112 / 27.211386245981167).
eV_to_wavenumber = 8065.543937349212

_ERR_SCALE = {"eV": 1e3, "wavenumber": eV_to_wavenumber}
_ENE_SCALE = {"eV": 1.0, "wavenumber": eV_to_wavenumber}
_ERR_UNIT = {"eV": "meV", "wavenumber": "cm-1"}


def run_test(
    workdir_path: str,
    unit: str = "eV",
) -> None:
    if unit not in _ERR_SCALE:
        raise ValueError(f"unsupported unit: {unit!r} (choose 'eV' or 'wavenumber')")

    # 1. existing workspace
    workspace = ExperimentWorkspace.from_existing(workdir_path)
    eval_dir = workspace.get_subpath("eval")

    # 2. load metadata
    # workspace snapshot: tolerate fields the current engine dropped
    train_config = TrainConfig.from_json(
        os.path.join(
            workspace.path,
            "train.json",
        ),
        strict_rnc=False,
    )

    phys_dict = {
        k: np.load(os.path.join(workspace.path, f"{k}.npy"))
        for k in ["p_min", "p_max", "V_min", "V_max"]
    }

    subset_idx_map = {
        name: np.loadtxt(
            os.path.join(workspace.path, f"{name.lower()}_idx.txt"),
            dtype=np.int32,
        )
        for name in ["Train", "Valid", "Test"]
    }

    # 3. find best checkpoint & load weights directly via h5py (TF-free)
    best_ckpt_path, label = find_best_checkpoint(workspace.path)
    arrays = load_arrays(best_ckpt_path)

    print(f"  [{'WORKDIR':^10}] {workspace.path}")
    print(f"  [{'MODEL':^10}] Target: {os.path.basename(best_ckpt_path)}")

    # 4. evaluate energy (and analytic forces when present) in pure FP64 NumPy
    dataset = CQPESData.from_dir(train_config.data)
    X_scaled, V_true = dataset.X[:, 1:], dataset.V.reshape((-1, 1))
    activation = str(train_config.network.activation)

    has_forces = dataset.F is not None

    if has_forces:
        if dataset.dp is None:
            raise RuntimeError(
                f"[FATAL] Dataset has forces but no 'dp.npy' in "
                f"{train_config.data}. Please re-run 'cqpes prepare'."
            )

        n_cart = int(dataset.F.shape[1] * 3)
        v_p_scale = compute_v_p_scale(
            phys_dict["p_min"],
            phys_dict["p_max"],
            float(phys_dict["V_min"]),
            float(phys_dict["V_max"]),
        )
        y, dydx = mlp_forward_and_grad(X_scaled, arrays, activation)
        dV_dp = dydx * v_p_scale[None, :]
        F_pred = -np.einsum("ni,nci->nc", dV_dp, dataset.dp[:, :, 1:])
        F_true = dataset.F.reshape((-1, n_cart))
    else:
        y = mlp_forward(X_scaled, arrays, activation)

    V_pred = CQPESData.unscale(y, phys_dict["V_min"], phys_dict["V_max"])

    errors = (V_pred - V_true) * _ERR_SCALE[unit]

    file_prefix = f"{os.path.basename(workspace.path)}_{label}_{unit}"

    _export_metrics(V_true, V_pred, subset_idx_map, eval_dir, file_prefix, unit)
    _plot_diagnostics(V_true, errors, subset_idx_map, eval_dir, file_prefix, unit)

    if has_forces:
        _export_force_metrics(
            F_true, F_pred, subset_idx_map, eval_dir, file_prefix
        )

        _plot_force_scatter(
            F_true, F_pred, subset_idx_map, eval_dir, file_prefix
        )


def _export_metrics(
    V_true: np.ndarray,
    V_pred: np.ndarray,
    subset_idx_map: Dict[str, np.ndarray],
    output_dir: str,
    file_prefix: str,
    unit: str,
) -> None:
    stats = []
    eval_indices = {**subset_idx_map, "Total": np.arange(len(V_true))}

    for name, idx in eval_indices.items():
        y_t, y_p = V_true[idx] * _ERR_SCALE[unit], V_pred[idx] * _ERR_SCALE[unit]

        stats.append(
            {
                "Set": name,
                f"MAE ({_ERR_UNIT[unit]})": mean_absolute_error(y_t, y_p),
                f"RMSE ({_ERR_UNIT[unit]})": np.sqrt(mean_squared_error(y_t, y_p)),
                f"MaxErr ({_ERR_UNIT[unit]})": np.abs(y_t - y_p).max(),
            }
        )

    df = pd.DataFrame(stats)
    csv_path = os.path.join(output_dir, f"{file_prefix}_metrics.csv")
    df.to_csv(csv_path, index=False)

    print(f"  [{'METRICS':^10}] Stats saved to: {csv_path}")
    print("\n" + df.to_string(index=False) + "\n")


def _plot_error_scatter(
    V_true,
    errors,
    subset_idx_map: Dict[str, np.ndarray],
    output_dir: str,
    file_prefix: str,
    unit: str,
) -> None:
    plot_path = os.path.join(output_dir, f"{file_prefix}_scatter.png")

    print(f"  [{'PLOT':^10}] Generating scatter plot...")

    colors = {"Train": "b", "Valid": "g", "Test": "r"}

    with plt.style.context(["science", "no-latex"]):
        fig, ax = plt.subplots(figsize=(8, 6), dpi=300)

        for name, idx in subset_idx_map.items():
            ax.scatter(
                V_true[idx] * _ENE_SCALE[unit],
                errors[idx],
                c=colors[name],
                alpha=0.5,
                label=name,
                s=1.0,
            )

        ax.axhline(0, color="#c0392b", linestyle="--", linewidth=1.5)
        if unit == "eV":
            ax.set_xlabel(r"$\mathrm{Ab \ Initio \ Energy \ (eV)}$")
            ax.set_ylabel(r"$\mathrm{Error \ (meV)}$")
        elif unit == "wavenumber":
            ax.set_xlabel(r"$\mathrm{Ab \ Initio \ Energy \ (cm^{-1})}$")
            ax.set_ylabel(r"$\mathrm{Error \ (cm^{-1})}$")

        ax.legend(loc="upper right", frameon=True)

        plt.savefig(plot_path, bbox_inches="tight")
        plt.close(fig)

        print(f"  [{'SAVE':^10}] Scatter plot saved as: {plot_path}")


def _plot_error_dist(
    errors: np.ndarray,
    output_dir: str,
    file_prefix: str,
    unit: str,
) -> None:
    plot_path = os.path.join(output_dir, f"{file_prefix}_hist.png")

    print(f"  [{'PLOT':^10}] Generating histogram...")

    abs_err = np.abs(errors).flatten()
    upper_bound = float(np.percentile(abs_err, 99.5)) if abs_err.size else 0.0
    max_err = float(np.ceil(upper_bound))
    if unit == "eV":
        bin_width = 0.2 if max_err < 10.0 else 0.5
    elif unit == "wavenumber":
        n_bins = 40
        bin_width = max(max_err / n_bins, 1e-6)
    else:
        raise ValueError(f"unsupported unit: {unit!r}")

    if max_err <= 0.0:
        edges = np.array([0.0, bin_width], dtype=np.float64)
    else:
        edges = np.arange(0.0, max_err + bin_width, bin_width, dtype=np.float64)
        if edges.size < 2:
            edges = np.array([0.0, max_err + bin_width], dtype=np.float64)

    with plt.style.context(["science", "no-latex"]):
        fig, ax = plt.subplots(figsize=(7, 5), dpi=300)

        weights = np.ones_like(abs_err) / len(abs_err)

        ax.hist(
            abs_err,
            bins=edges,  # type: ignore
            weights=weights,
            color="b",
            edgecolor="white",
            linewidth=0.8,
            rwidth=0.9,
        )

        if unit == "eV":
            ax.set_xlabel(r"$\mathrm{Fitting \ Error \ (meV)}$", fontsize=12, fontweight="bold")
        elif unit == "wavenumber":
            ax.set_xlabel(r"$\mathrm{Fitting \ Error \ (cm^{-1})}$", fontsize=12, fontweight="bold")

        ax.set_ylabel(r"$\mathrm{Distribution}$", fontsize=12, fontweight="bold")

        mae = np.mean(abs_err).item()

        ax.axvline(
            mae,
            color="#e74c3c",
            linestyle="-",
            linewidth=1.5,
            label=f"MAE: {mae:.2f}",
        )

        plt.legend()

        plt.savefig(plot_path, bbox_inches="tight")
        plt.close(fig)

        print(f"  [{'SAVE':^10}] Histogram saved as: {plot_path}")


def _export_force_metrics(
    F_true: np.ndarray,
    F_pred: np.ndarray,
    subset_idx_map: Dict[str, np.ndarray],
    output_dir: str,
    file_prefix: str,
) -> None:
    # per-frame vector norms and cosine similarity
    norm_true = np.linalg.norm(F_true, axis=1)
    norm_pred = np.linalg.norm(F_pred, axis=1)

    dot = np.sum(F_pred * F_true, axis=1)
    denom = norm_pred * norm_true

    # cosine is ill-defined for (near-)stationary frames
    cos_mask = norm_true > 1.0e-02

    cos_sim = np.where(
        denom > 0.0,
        dot / np.where(denom > 0.0, denom, 1.0),
        np.nan,
    )

    stats = []
    eval_indices = {**subset_idx_map, "Total": np.arange(len(F_true))}

    for name, idx in eval_indices.items():
        f_t, f_p = F_true[idx] * 1.0e03, F_pred[idx] * 1.0e03

        mask = cos_mask[idx]

        stats.append(
            {
                "Set": name,
                "MAE (meV/A)": np.abs(f_t - f_p).mean(),
                "RMSE (meV/A)": np.sqrt(np.square(f_t - f_p).mean()),
                "MaxErr (meV/A)": np.abs(f_t - f_p).max(),
                "|dF| MAE (meV/A)": np.abs(
                    norm_pred[idx] * 1.0e03 - norm_true[idx] * 1.0e03
                ).mean(),
                "cos(F) mean": np.nanmean(np.where(mask, cos_sim[idx], np.nan)),
                "cos(F) min": np.nanmin(np.where(mask, cos_sim[idx], np.nan)),
            }
        )

    df = pd.DataFrame(stats)
    csv_path = os.path.join(output_dir, f"{file_prefix}_force_metrics.csv")
    df.to_csv(csv_path, index=False)

    n_excluded = int((~cos_mask).sum())

    print(f"  [{'METRICS':^10}] Force stats saved to: {csv_path}")

    if n_excluded:
        print(
            f"  [{'METRICS':^10}] cos(F) skips {n_excluded} frame(s) with "
            f"|F| <= 0.01 eV/A"
        )

    print("\n" + df.to_string(index=False) + "\n")


def _plot_force_scatter(
    F_true: np.ndarray,
    F_pred: np.ndarray,
    subset_idx_map: Dict[str, np.ndarray],
    output_dir: str,
    file_prefix: str,
) -> None:
    plot_path = os.path.join(output_dir, f"{file_prefix}_force_scatter.png")

    print(f"  [{'PLOT':^10}] Generating force scatter plot...")

    colors = {"Train": "b", "Valid": "g", "Test": "r"}

    f_true_mag = np.linalg.norm(F_true, axis=1)
    errors_meV_a = (F_pred - F_true) * 1.0e03
    error_mag = np.linalg.norm(errors_meV_a, axis=1)

    with plt.style.context(["science", "no-latex"]):
        fig, ax = plt.subplots(figsize=(8, 6), dpi=300)

        for name, idx in subset_idx_map.items():
            ax.scatter(
                f_true_mag[idx],
                error_mag[idx],
                c=colors[name],
                alpha=0.5,
                label=name,
                s=6.0,
            )

        ax.set_xlabel(r"$|\mathrm{Ab \ Initio \ Force}| \ \mathrm{(eV/\AA)}$")
        ax.set_ylabel(r"$|\Delta \mathbf{F}| \ \mathrm{(meV/\AA)}$")

        ax.legend(loc="upper right", frameon=True)

        plt.savefig(plot_path, bbox_inches="tight")
        plt.close(fig)

        print(f"  [{'SAVE':^10}] Force scatter plot saved as: {plot_path}")


def _plot_diagnostics(
    V_true: np.ndarray,
    errors: np.ndarray,
    subset_idx_map: Dict[str, np.ndarray],
    output_dir: str,
    file_prefix: str,
    unit: str
) -> None:
    _plot_error_scatter(
        V_true=V_true,
        errors=errors,
        subset_idx_map=subset_idx_map,
        output_dir=output_dir,
        file_prefix=file_prefix,
        unit=unit,
    )

    _plot_error_dist(
        errors=errors,
        output_dir=output_dir,
        file_prefix=file_prefix,
        unit=unit,
    )
