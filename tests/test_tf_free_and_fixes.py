"""Regression tests for:
1. CLI `cqpes prepare` rejecting missing or conflicting `--msa` / `--jaxpip`.
2. TensorFlow-free `run_test`, `run_export` (`h5`, `potfit`, `cpp_header`),
   `CQPESMSAPot` network evaluation, and `transfer._load_from_h5`.
3. `save_keras_model_h5` <-> `tf.keras.models.load_model` roundtrip parity
   across `tanh`, `sigmoid`, and `isru`.
4. Pure-NumPy `mlp_forward_and_grad` parity vs JAX AD (including 0 hidden layers).
5. Shared `cqpes.utils.forces.build_force_packing` contract.
6. Eliminated duplicate `c_1` Cholesky solve in `Trainer._ensure_jit`.
"""

import json
import os
import subprocess
import sys
import tempfile
import unittest

import numpy as np

from cqpes.utils.forces import build_force_packing
from cqpes.utils.mlp import mlp_forward, mlp_forward_and_grad
from cqpes.utils.weights import load_arrays, save_arrays, save_keras_model_h5


class PrepareCliValidationTest(unittest.TestCase):
    def _run_cli(self, *args: str) -> subprocess.CompletedProcess:
        return subprocess.run(
            [sys.executable, "-c", "from cqpes.cli.entries import main; main()", *args],
            capture_output=True,
            text=True,
        )

    def test_prepare_without_backend_fails_nonzero(self):
        res = self._run_cli("prepare", "dummy.json")
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("--msa", res.stderr)
        self.assertIn("--jaxpip", res.stderr)

    def test_prepare_with_both_backends_fails_nonzero(self):
        res = self._run_cli("prepare", "dummy.json", "--msa", "a.so", "--jaxpip", "b.json")
        self.assertNotEqual(res.returncode, 0)


class ForcePackingHelperTest(unittest.TestCase):
    def test_packing_shapes_and_scales(self):
        rng = np.random.default_rng(0)
        n, n_atoms, n_pip = 10, 3, 5
        n_feat = n_pip - 1
        X = rng.uniform(-1, 1, size=(n, n_feat))
        y = rng.uniform(-1, 1, size=(n, 1))
        F = rng.normal(size=(n, n_atoms, 3))
        dp = rng.normal(size=(n, 3 * n_atoms, n_pip))
        p_min = np.zeros(n_pip)
        p_max = np.array([1.0, 2.0, 3.0, 4.0, 5.0])

        fp = build_force_packing(
            X_scaled=X,
            y_scaled=y,
            F=F,
            dp=dp,
            p_min=p_min,
            p_max=p_max,
            V_min=-1.0,
            V_max=3.0,
            force_weight=4.0,
        )
        self.assertEqual(fp.n_cart, 9)
        self.assertEqual(fp.fit_x.shape, (n, n_feat + 9 * n_feat))
        self.assertEqual(fp.fit_y.shape, (n, 1 + 9))
        np.testing.assert_allclose(fp.v_p_scale, 4.0 / np.array([2.0, 3.0, 4.0, 5.0]))
        self.assertAlmostEqual(fp.f_unit, fp.f_scale / 2.0 * 1e3, places=12)

        # Near-zero forces floor f_scale to 1.0
        fp0 = build_force_packing(
            X_scaled=X,
            y_scaled=y,
            F=np.zeros_like(F),
            dp=dp,
            p_min=p_min,
            p_max=p_max,
            V_min=-1.0,
            V_max=3.0,
            force_weight=1.0,
        )
        self.assertEqual(fp0.f_scale, 1.0)

        # Missing dp raises RuntimeError
        with self.assertRaises(RuntimeError):
            build_force_packing(
                X_scaled=X,
                y_scaled=y,
                F=F,
                dp=None,
                p_min=p_min,
                p_max=p_max,
                V_min=-1.0,
                V_max=3.0,
                force_weight=1.0,
            )


class NumpyMlpAndKerasH5ParityTest(unittest.TestCase):
    def test_mlp_forward_and_grad_matches_jax_ad(self):
        import jax
        import jax.numpy as jnp

        jax.config.update("jax_enable_x64", True)
        from cqpes.rnc import functional as F
        from cqpes.rnc.spec import ParamSpec

        rng = np.random.default_rng(1)
        for layers in ((), (6,), (5, 4)):
            for act in ("tanh", "sigmoid", "isru"):
                spec = ParamSpec((4, *layers, 1), activation=act)
                params = spec.init(jax.random.PRNGKey(3))
                arrays = [np.asarray(params[k], dtype=np.float64) for k in spec.flat_names()]
                X = rng.uniform(-1.5, 1.5, size=(12, 4))

                y_np, g_np = mlp_forward_and_grad(X, arrays, act)
                y_only = mlp_forward(X, arrays, act)
                np.testing.assert_allclose(y_only, y_np, rtol=0, atol=1e-15)

                def _e_one(x_row):
                    return F.predict(params, spec, x_row[None, :])[0, 0]

                y_jax, g_jax = jax.vmap(jax.value_and_grad(_e_one))(jnp.asarray(X))
                np.testing.assert_allclose(y_np[:, 0], np.asarray(y_jax), rtol=1e-13, atol=1e-13)
                np.testing.assert_allclose(g_np, np.asarray(g_jax), rtol=1e-13, atol=1e-13)

    def test_save_keras_model_h5_roundtrip_with_tf_keras(self):
        from cqpes._env import _setup_tensorflow

        _setup_tensorflow(gpu_policy="hidden")
        import tensorflow as tf

        rng = np.random.default_rng(2)
        for act in ("tanh", "sigmoid", "isru"):
            arrays = [
                rng.normal(scale=0.3, size=(4, 6)),
                rng.normal(scale=0.1, size=(6,)),
                rng.normal(scale=0.3, size=(6, 5)),
                rng.normal(scale=0.1, size=(5,)),
                rng.normal(scale=0.3, size=(5, 1)),
                rng.normal(scale=0.1, size=(1,)),
            ]
            X = rng.uniform(-1.0, 1.0, size=(8, 4))
            with tempfile.TemporaryDirectory() as tmp:
                h5_path = os.path.join(tmp, "model.h5")
                save_keras_model_h5(h5_path, arrays, activation=act)

                # Pure h5py load matches bit-for-bit
                loaded = load_arrays(h5_path)
                self.assertEqual(len(loaded), len(arrays))
                for a, b in zip(arrays, loaded):
                    np.testing.assert_array_equal(a, b)

                # Genuine Keras load_model loads and predicts identically
                km = tf.keras.models.load_model(h5_path, compile=False)
                y_keras = km(X, training=False).numpy()
                y_np = mlp_forward(X, arrays, act)
                np.testing.assert_allclose(y_np, y_keras, rtol=1e-13, atol=1e-13)

                # Keras model.save -> load_arrays roundtrip also works
                h5_keras = os.path.join(tmp, "keras_native.h5")
                km.save(h5_keras)
                loaded2 = load_arrays(h5_keras)
                for a, b in zip(arrays, loaded2):
                    np.testing.assert_allclose(a, b, rtol=0, atol=1e-15)


class TensorFlowFreeDownstreamTest(unittest.TestCase):
    def test_export_test_and_msa_pot_never_import_tensorflow(self):
        """Fresh subprocess check: test, export (h5/potfit/cpp_header), and
        CQPESMSAPot forward/grad never import tensorflow."""
        script = r'''
import json, os, sys, tempfile
import numpy as np
from cqpes.types import CQPESData, TrainConfig
from cqpes.types.train import FitConfig, NetworkConfig
from cqpes.rnc.config import RNCConfig
from cqpes.utils.weights import load_arrays, save_arrays
from cqpes.pipeline.export import run_export
from cqpes.pipeline.test import run_test
from cqpes.interface.potential.msa import CQPESMSAPot
from cqpes.utils.mlp import mlp_forward_and_grad

rng = np.random.default_rng(42)
n, n_atoms, n_pip = 30, 3, 5
n_feat = n_pip - 1
p = np.column_stack([np.ones(n), rng.uniform(0.1, 1.0, size=(n, n_feat))])
V = np.sin(p[:, 1]) + 0.3 * p[:, 2]
F = rng.normal(scale=0.1, size=(n, n_atoms, 3))
dp = rng.normal(scale=0.1, size=(n, 3 * n_atoms, n_pip))

with tempfile.TemporaryDirectory() as tmp:
    data_dir = os.path.join(tmp, "data")
    wdir = os.path.join(tmp, "run")
    os.makedirs(os.path.join(wdir, "ckpt"), exist_ok=True)
    ds = CQPESData(xyz=rng.normal(size=(n, n_atoms, 3)), alpha=1.5, p=p, V=V, ref_energy=0.0, F=F, dp=dp)
    ds.to_dir(data_dir)
    for fn in ("alpha.npy", "ref_energy.npy", "p_min.npy", "p_max.npy", "V_min.npy", "V_max.npy", "force.npy"):
        np.save(os.path.join(wdir, fn), np.load(os.path.join(data_dir, fn)))

    np.savetxt(os.path.join(wdir, "train_idx.txt"), np.arange(0, 20), fmt="%d")
    np.savetxt(os.path.join(wdir, "valid_idx.txt"), np.arange(20, 25), fmt="%d")
    np.savetxt(os.path.join(wdir, "test_idx.txt"), np.arange(25, 30), fmt="%d")

    cfg = {
        "data": data_dir,
        "workdir": wdir,
        "network": {"layers": [5, 4], "activation": "tanh"},
        "fit": {"epoch": 2, "force_weight": 1.0},
        "rnc-lm": {"rnc_order": 2},
        "split": [0.7, 0.15, 0.15],
    }
    with open(os.path.join(wdir, "train.json"), "w") as f:
        json.dump(cfg, f)

    arrays = [
        rng.normal(scale=0.2, size=(n_feat, 5)), np.zeros(5),
        rng.normal(scale=0.2, size=(5, 4)), np.zeros(4),
        rng.normal(scale=0.2, size=(4, 1)), np.zeros(1),
    ]
    ckpt = os.path.join(wdir, "ckpt", "model_epoch_0001_val_mse_1.00000e-02.weights.h5")
    save_arrays(ckpt, arrays, force_wrapped=True)

    # 1. export all non-jaxpip formats (h5, potfit, cpp_header) without TF
    for fmt in ("h5", "potfit", "cpp_header"):
        run_export(wdir, fmt)

    # 2. run_test (with forces) without TF
    import matplotlib
    matplotlib.use("Agg")
    run_test(wdir, unit="eV")

    # 3. CQPESMSAPot loads export/model.h5 without TF
    pot = object.__new__(CQPESMSAPot)
    from cqpes.utils.workspace import ExperimentWorkspace
    pot.workspace = ExperimentWorkspace.from_existing(wdir)
    pot.force_mode = "analytical"
    pot._load_physics()
    pot._build_network()
    y, g = mlp_forward_and_grad(ds.X[:, 1:], pot._weights, pot._activation)
    assert y.shape == (n, 1) and g.shape == (n, n_feat)

    assert "tensorflow" not in sys.modules, "TensorFlow was unexpectedly imported!"
    print("OK_NO_TF")
'''
        res = subprocess.run(
            [sys.executable, "-c", script],
            capture_output=True,
            text=True,
        )
        self.assertEqual(res.returncode, 0, msg=res.stderr + "\n" + res.stdout)
        self.assertIn("OK_NO_TF", res.stdout)


class JitDirectionSingleC1SolveTest(unittest.TestCase):
    def test_direction_solves_c1_once_not_twice(self):
        import jax
        import jax.numpy as jnp

        jax.config.update("jax_enable_x64", True)
        from cqpes.rnc import driver as D
        from cqpes.rnc.spec import ParamSpec
        from cqpes.rnc.trainer import Trainer

        spec = ParamSpec((3, 4, 1), activation="tanh")
        rng = np.random.default_rng(0)
        x = rng.uniform(-1, 1, size=(20, 3))
        y = np.sin(x[:, :1])
        trainer = Trainer(spec, x, y, cfg=D.MinimizeConfig(order=1, jit=True))
        trainer._ensure_jit()
        _, direction, _, _ = trainer._jit_fns
        state = trainer.initial_state()

        jaxpr = jax.make_jaxpr(direction)(state.flat, jnp.asarray(state.lam))
        text = str(jaxpr)
        # Cholesky solve performs 2 triangular_solve calls (L y = b and L^T x = y).
        # Solving c_1 twice would emit 4 triangular_solve primitives.
        n_trisolve = text.count("triangular_solve")
        self.assertEqual(
            n_trisolve,
            2,
            f"Expected exactly 1 Cholesky solve (2 triangular_solve ops) for K=1, got {n_trisolve}",
        )


if __name__ == "__main__":
    unittest.main()
