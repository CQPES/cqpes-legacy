"""Tests for optional final-epoch checkpoint saving (fit.save_last) and export --last."""

from __future__ import annotations

import json
import os
import subprocess
import sys
from pathlib import Path

import numpy as np
import pytest

from cqpes.pipeline.export import run_export
from cqpes.rnc.config import RNCConfig
from cqpes.rnc.spec import ParamSpec
from cqpes.rnc.trainer import TrainingSession
from cqpes.types.train import FitConfig, NetworkConfig, TrainConfig
from cqpes.utils.train import find_best_checkpoint, find_last_checkpoint
from cqpes.utils.weights import load_arrays


def _make_synthetic_session(
    tmp_path: Path,
    *,
    save_last: bool,
    epochs: int = 8,
) -> tuple[Path, TrainingSession]:
    rng = np.random.default_rng(7)
    n_train, n_val = 24, 6
    x_tr = rng.uniform(-1.0, 1.0, size=(n_train, 3))
    y_tr = np.sin(x_tr[:, :1]) + 0.3 * x_tr[:, 1:2] ** 2
    # Inject a deliberate validation outlier so val_wmse peaks early while train keeps moving
    x_va = rng.uniform(-1.0, 1.0, size=(n_val, 3))
    y_va = np.sin(x_va[:, :1]) + 0.3 * x_va[:, 1:2] ** 2
    y_va[0, 0] += 8.0

    x = np.vstack([x_tr, x_va])
    y = np.vstack([y_tr, y_va])
    train_idx = np.arange(n_train)
    valid_idx = np.arange(n_train, n_train + n_val)

    workdir = tmp_path / f"run_save_last_{save_last}"
    spec = ParamSpec.from_network_config(NetworkConfig(layers=[8], activation="tanh"), input_dim=3)
    cfg = RNCConfig(rnc_order=2, lam0=1e-2).to_minimize()
    session = TrainingSession(
        spec,
        x,
        y,
        train_idx=train_idx,
        valid_idx=valid_idx,
        cfg=cfg,
        workdir=str(workdir),
        epochs=epochs,
        save_checkpoints=True,
        save_last=save_last,
        progress=False,
        init_seed=11,
    )
    return workdir, session


def test_fit_config_save_last_default_and_validation() -> None:
    assert FitConfig().save_last is False
    assert FitConfig(save_last=True).save_last is True
    with pytest.raises(ValueError, match="fit.save_last must be a boolean"):
        FitConfig(save_last="yes")  # type: ignore[arg-type]


def test_save_last_disabled_by_default(tmp_path: Path) -> None:
    workdir, session = _make_synthetic_session(tmp_path, save_last=False, epochs=5)
    result = session.run()
    assert result.last_checkpoint is None
    assert not (workdir / "ckpt" / "model_last.weights.h5").exists()
    best_path, _ = find_best_checkpoint(str(workdir))
    assert os.path.isfile(best_path)
    with pytest.raises(FileNotFoundError, match="fit.save_last"):
        find_last_checkpoint(str(workdir))


def test_save_last_written_and_isolated_from_best(tmp_path: Path) -> None:
    workdir, session = _make_synthetic_session(tmp_path, save_last=True, epochs=10)
    result = session.run()
    assert result.last_checkpoint is not None
    assert os.path.isfile(result.last_checkpoint)
    assert os.path.basename(result.last_checkpoint) == "model_last.weights.h5"

    best_path, best_label = find_best_checkpoint(str(workdir))
    last_path, last_label = find_last_checkpoint(str(workdir))
    assert best_path != last_path
    assert not os.path.basename(best_path).endswith("_last.weights.h5")
    assert best_label.startswith("epoch_")
    assert last_label == "epoch_last"

    # Both checkpoints are valid loadable Keras-2 weight files with matching shapes
    best_arr = load_arrays(best_path)
    last_arr = load_arrays(last_path)
    assert len(best_arr) == len(last_arr) == 4
    for a, b in zip(best_arr, last_arr):
        assert a.shape == b.shape


def test_export_cli_and_run_export_last(tmp_path: Path) -> None:
    help_proc = subprocess.run(
        [sys.executable, "-m", "cqpes.cli.entries", "export", "--help"],
        capture_output=True,
        text=True,
        check=True,
    )
    assert "--last" in help_proc.stdout

    workdir, session = _make_synthetic_session(tmp_path, save_last=True, epochs=8)
    session.run()

    # Populate minimal workspace files required by run_export
    np.save(workdir / "alpha.npy", np.array(1.0))
    np.save(workdir / "ref_energy.npy", np.array(0.0))
    np.save(workdir / "p_min.npy", np.array([0.0, -1.0, -1.0, -1.0]))
    np.save(workdir / "p_max.npy", np.array([1.0, 1.0, 1.0, 1.0]))
    np.save(workdir / "V_min.npy", np.array(-2.0))
    np.save(workdir / "V_max.npy", np.array(2.0))
    data_dir = tmp_path / "dummy_data"
    data_dir.mkdir()
    train_cfg = {
        "data": str(data_dir),
        "workdir": str(workdir),
        "network": {"layers": [8], "activation": "tanh"},
        "fit": {"epoch": 8, "save_last": True},
        "lm": None,
        "rnc-lm": {"rnc_order": 2},
        "split": [0.8, 0.1, 0.1],
    }
    (workdir / "train.json").write_text(json.dumps(train_cfg), encoding="utf-8")

    run_export(str(workdir), "potfit", checkpoint="best")
    meta_best = json.loads((workdir / "export" / "model_info.json").read_text(encoding="utf-8"))
    assert meta_best["checkpoint"] == "best"
    assert not meta_best["checkpoint_file"].endswith("_last.weights.h5")

    run_export(str(workdir), "potfit", checkpoint="last")
    meta_last = json.loads((workdir / "export" / "model_info.json").read_text(encoding="utf-8"))
    assert meta_last["checkpoint"] == "last"
    assert meta_last["checkpoint_file"] == "model_last.weights.h5"
