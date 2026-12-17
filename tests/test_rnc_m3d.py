"""M3 (fourth slice): `cqpes train` routing to the new engine.

Two things are pinned here:

* ``_run_rnc_engine`` really drives ``cqpes.rnc`` (checkpoints / idx / log in the
  workspace) for both energy-only and force-aided fits;
* the ``rnc-lm`` config **does not leak into the old implementation**: the
  classic engine (``cqpes.lm``) is not even imported on the RNC path, which is
  checked in a subprocess (other tests in the same process import TensorFlow,
  so an in-process ``sys.modules`` check would be meaningless).

Run::

    python -m unittest discover -s tests -v
"""

import glob
import json
import os
import subprocess
import sys
import tempfile
import textwrap
import unittest
from types import SimpleNamespace

import numpy as np

from cqpes.pipeline.train import _run_rnc_engine
from cqpes.rnc.config import RNCConfig
from cqpes.types.train import FitConfig, NetworkConfig, TrainConfig


def _fake_dataset(n_rows, seed=0):
    """Only ``V_min``/``V_max`` are used (for the meV log scale)."""

    rng = np.random.default_rng(seed)
    x = rng.normal(size=(n_rows, 5))
    y = 0.4 * np.tanh(x[:, :1])

    return SimpleNamespace(V_min=-1.0, V_max=1.0), x, y


def _train_config(tmp, order=2, epochs=2, patience=0):
    return TrainConfig(
        data=tmp,
        workdir=os.path.join(tmp, "run"),
        network=NetworkConfig(layers=[6, 6], activation="tanh"),
        fit=FitConfig(lr=0.5, epoch=epochs, batch_size=-1, patience=patience),
        lm=None,
        rnc_lm=RNCConfig(rnc_order=order, gn_chunk=64),
        split=[0.7, 0.15, 0.15],
    )


def _split(n):
    idx = np.arange(n)
    n_train = int(0.7 * n)
    n_valid = int(0.15 * n)

    return {
        "train": idx[:n_train],
        "valid": idx[n_train : n_train + n_valid],
        "test": idx[n_train + n_valid :],
    }


class RunRncEngineTest(unittest.TestCase):
    def test_runs_and_fills_the_workspace(self):
        with tempfile.TemporaryDirectory() as tmp:
            config = _train_config(tmp, order=3, epochs=2)
            os.makedirs(config.workdir)
            dataset, x, y = _fake_dataset(80)
            split = _split(len(x))
            weights = np.ones(len(x))
            weights_obj = SimpleNamespace(path=config.workdir)

            result = _run_rnc_engine(
                config=config,
                dataset=dataset,
                fit_x=x,
                fit_y=y,
                weights=weights,
                subset_idx_map=split,
                workspace=weights_obj,
                has_forces=False,
            )

            self.assertEqual(len(result.logs), 2)
            self.assertEqual(result.stopped, "epochs")

            # workspace contract, written by the session
            ckpts = glob.glob(os.path.join(config.workdir, "ckpt", "*.weights.h5"))
            self.assertTrue(ckpts)
            self.assertTrue(
                all("_epoch_" in os.path.basename(p) and "_val_mse_" in os.path.basename(p) for p in ckpts)
            )

            for name in ("train", "valid", "test"):
                path = os.path.join(config.workdir, f"{name}_idx.txt")
                self.assertTrue(os.path.exists(path), path)
                np.testing.assert_array_equal(
                    np.loadtxt(path, dtype=int), split[name]
                )

            with open(os.path.join(config.workdir, "log", "metrics.jsonl")) as f:
                rows = [json.loads(line) for line in f]

            self.assertEqual(len(rows), 2)
            self.assertIn("val_wmse", rows[0])
            self.assertAlmostEqual(rows[0]["loss"], 0.5 * rows[0]["wmse"], places=14)

            # train.json: the *canonical* RNC schema, no legacy fields
            with open(os.path.join(config.workdir, "train.json")) as f:
                dumped = json.load(f)

            self.assertIn("rnc_lm", dumped)
            self.assertEqual(dumped["rnc_lm"]["rnc_order"], 3)
            self.assertEqual(dumped["rnc_lm"]["gn_chunk"], 64)

            for legacy in ("fd_h_rel", "alpha_ga", "lambda_min", "step_control"):
                self.assertNotIn(legacy, dumped["rnc_lm"])

    def test_force_data_trains_and_saves_wrapped_checkpoint(self):
        import h5py

        with tempfile.TemporaryDirectory() as tmp:
            config = _train_config(tmp, order=2, epochs=2)
            os.makedirs(config.workdir, exist_ok=True)
            rng = np.random.default_rng(7)
            n_rows, n_feat, n_atoms = 40, 5, 3
            n_cart = n_atoms * 3
            x = rng.normal(size=(n_rows, n_feat))
            dp = rng.normal(scale=0.3, size=(n_rows, n_cart, n_feat))
            y_e = 0.4 * np.tanh(x[:, :1])
            f_true = rng.normal(scale=0.2, size=(n_rows, n_atoms, 3))
            f_scale = float(np.sqrt(np.mean(np.square(f_true))))

            fit_x = np.concatenate([x, dp.reshape(n_rows, -1)], axis=1)
            fit_y = np.concatenate([y_e, f_true.reshape(n_rows, -1) / f_scale], axis=1)
            dataset = SimpleNamespace(
                V_min=-1.0,
                V_max=1.0,
                p_min=np.zeros(n_feat + 1),
                p_max=np.ones(n_feat + 1) * 2.0,
                F=f_true,
            )

            result = _run_rnc_engine(
                config=config,
                dataset=dataset,
                fit_x=fit_x,
                fit_y=fit_y,
                weights=np.ones(n_rows),
                subset_idx_map=_split(n_rows),
                workspace=SimpleNamespace(path=config.workdir),
                has_forces=True,
                input_dim=n_feat,
                f_scale=f_scale,
            )

            self.assertEqual(len(result.logs), 2)
            self.assertGreaterEqual(len(result.checkpoints), 1)
            with h5py.File(result.checkpoints[-1], "r") as h5:
                self.assertIn("model/network/layers", h5)

            with open(os.path.join(config.workdir, "log", "metrics.jsonl")) as f:
                rows = [json.loads(line) for line in f]
            self.assertIn("F_RMSE(meV/A)", rows[0])
            self.assertIn("val_F_RMSE(meV/A)", rows[0])
            self.assertAlmostEqual(rows[0]["loss"], 0.5 * rows[0]["wmse"], places=14)


class NoLeakIntoLegacyEngineTest(unittest.TestCase):
    """The RNC path must not even import the old training engine."""

    def test_old_engine_is_not_imported(self):
        script = textwrap.dedent(
            """
            import json, os, sys, tempfile
            from types import SimpleNamespace
            import numpy as np

            from cqpes.pipeline.train import _run_rnc_engine
            from cqpes.rnc.config import RNCConfig
            from cqpes.types.train import FitConfig, NetworkConfig, TrainConfig

            tmp = tempfile.mkdtemp()
            run = os.path.join(tmp, "run"); os.makedirs(run)
            cfg = TrainConfig(
                data=tmp, workdir=run,
                network=NetworkConfig(layers=[4], activation="tanh"),
                fit=FitConfig(epoch=1),
                lm=None, rnc_lm=RNCConfig(rnc_order=1), split=[0.7, 0.15, 0.15],
            )
            rng = np.random.default_rng(0)
            x = rng.normal(size=(24, 3))
            y = 0.3 * np.tanh(x[:, :1])
            idx = np.arange(24)
            split = {"train": idx[:16], "valid": idx[16:20], "test": idx[20:]}

            _run_rnc_engine(
                config=cfg, dataset=SimpleNamespace(V_min=-1.0, V_max=1.0),
                fit_x=x, fit_y=y, weights=np.ones(24), subset_idx_map=split,
                workspace=SimpleNamespace(path=run), has_forces=False,
            )

            import importlib.util
            print(json.dumps({
                "classic_pkg": "tf_levenberg_marquardt" in sys.modules,
                "cqpes.rnc.trainer": "cqpes.rnc.trainer" in sys.modules,
                "legacy_engine_present": importlib.util.find_spec("cqpes.lm") is not None,
                "utils_weights": "cqpes.utils.weights" in sys.modules,
            }))
            """
        )

        env = dict(os.environ, TF_CPP_MIN_LOG_LEVEL="3")
        proc = subprocess.run(
            [sys.executable, "-c", script],
            capture_output=True,
            text=True,
            env=env,
            timeout=900,
        )

        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])

        payload = json.loads(proc.stdout.strip().splitlines()[-1])

        self.assertFalse(
            payload["classic_pkg"], "the classic LM package was imported"
        )
        self.assertFalse(
            payload["legacy_engine_present"], "the retired cqpes.lm engine is back"
        )
        self.assertTrue(payload["cqpes.rnc.trainer"])
        self.assertTrue(payload["utils_weights"])  # checkpoint bridge


class CheckpointLayoutTest(unittest.TestCase):
    """A checkpoint written on the RNC path must stay loadable by the tools.

    ``cqpes.rnc.io`` must not rely on ``_env._setup_tensorflow`` having swapped
    ``sys.modules["keras"]``: without that, ``import keras`` is Keras 3, whose
    ``save_weights`` writes ``layers/<model>/vars`` instead of the legacy
    ``model/layers/<layer>/vars`` layout that ``cqpes test``/``export``/
    ``transfer`` load by name.  Checked in a fresh process so no other test can
    mask it.
    """

    def test_layout_is_legacy_compatible(self):
        script = textwrap.dedent(
            """
            import json, os, tempfile
            import h5py, numpy as np
            import sys

            from cqpes.rnc import io as IO
            from cqpes.rnc.spec import ParamSpec

            spec = ParamSpec(widths=(3, 4, 1), activation="tanh")
            params = {n: np.ones(spec.shapes()[n]) for n in spec.flat_names()}

            path = os.path.join(tempfile.mkdtemp(), "ck.weights.h5")
            IO.save_keras_checkpoint(params, spec, path)

            leaves = []

            with h5py.File(path) as f:
                top = sorted(f.keys())

                def walk(g, pre=""):
                    for k in g:
                        if isinstance(g[k], h5py.Dataset):
                            leaves.append(pre + k)
                        else:
                            walk(g[k], pre + k + "/")

                walk(f)

            back = IO.load_keras_checkpoint(path, spec)
            same = all(
                np.array_equal(np.asarray(back[n]), np.asarray(params[n]))
                for n in params
            )

            print(json.dumps({
                "top": top,
                "leaves": leaves,
                "roundtrip": bool(same),
                "keras_module": getattr(sys.modules.get("keras"), "__name__", None),
            }))
            """
        )

        proc = subprocess.run(
            [sys.executable, "-c", script],
            capture_output=True,
            text=True,
            env=dict(os.environ, TF_CPP_MIN_LOG_LEVEL="3"),
            timeout=900,
        )

        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])

        payload = json.loads(proc.stdout.strip().splitlines()[-1])

        self.assertIn("model", payload["top"], "legacy checkpoint nesting is gone")
        self.assertTrue(payload["leaves"])
        for leaf in payload["leaves"]:
            self.assertTrue(
                leaf.startswith("model/layers/"),
                f"unexpected variable path {leaf!r} (Keras 3 layout?)",
            )
        self.assertTrue(payload["roundtrip"])


class LegacyEngineStillWorksTest(unittest.TestCase):
    """The `lm` branch keeps its own config schema, untouched by RNC fields."""

    def test_lm_config_is_untouched(self):
        from cqpes.types.train import LMConfig

        cfg = LMConfig(adaptive_scaling=True, solve_method="solve")
        self.assertFalse(hasattr(cfg, "rnc_order"))
        self.assertFalse(hasattr(cfg, "accept"))


if __name__ == "__main__":
    unittest.main(verbosity=2)
