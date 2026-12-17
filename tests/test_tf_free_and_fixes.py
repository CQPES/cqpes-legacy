"""Regression tests for:
1. CLI `cqpes prepare` rejecting missing or conflicting `--msa` / `--jaxpip`.
2. TensorFlow-free `run_test`, `run_export` (`h5`, `potfit`, `cpp_header`,
   `jaxpip`), real `CQPESMSAPot.get_energy` / `get_forces_analytical` /
   `get_energy_and_forces`, and `transfer._params_from_h5`.
3. `save_keras_model_h5` <-> `tf.keras.models.load_model` roundtrip parity
   across `linear`, `tanh`, `sigmoid`, and `isru`.
4. Pure-NumPy `mlp_forward_and_grad` parity vs JAX AD (including 0 hidden layers
   and `linear` hidden activation).
5. Shared `cqpes.utils.forces` contract: zero-span PIP columns produce
   `v_p_scale = 0.0` (never `inf` / `NaN` forces), negative/non-finite
   `force_weight` is rejected early, and `force_weight == 0.0` works uniformly
   across both JAX `rnc-lm` and classic TF `lm`.
6. Zero-error `cqpes test` histogram plotting for both `eV` and `wavenumber`.
7. Eliminated duplicate `c_1` Cholesky solve in `Trainer._ensure_jit`.
"""

import json
import os
import subprocess
import sys
import tempfile
import unittest

import numpy as np

from cqpes.types import CQPESData
from cqpes.types.train import FitConfig
from cqpes.types.transfer import TransferOptions
from cqpes.utils.forces import (
    build_force_packing,
    compute_v_p_scale,
    pack_force_targets,
)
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

    def test_zero_span_pip_column_produces_zero_scale_and_finite_forces(self):
        p_min = np.array([1.0, 0.2, 0.5, 0.1])
        p_max = np.array([1.0, 1.2, 0.5, 0.9])  # col 2 (feat 1) has zero span

        scale_skip = compute_v_p_scale(p_min, p_max, -1.0, 3.0)
        np.testing.assert_allclose(scale_skip, np.array([4.0, 0.0, 5.0]))
        self.assertTrue(np.all(np.isfinite(scale_skip)))

        scale_raw = compute_v_p_scale(
            p_min[1:], p_max[1:], -1.0, 3.0, skip_const=False
        )
        np.testing.assert_array_equal(scale_raw, scale_skip)

        # Forward rescale maps zero-span column to 0.0 even when query != p_min
        p_query = np.array([[1.0, 0.7, 0.5 + 1e-6, 0.5]])
        x_scaled = CQPESData.rescale(p_query, p_min, p_max)
        self.assertTrue(np.all(np.isfinite(x_scaled)))
        self.assertEqual(x_scaled[0, 0], 0.0)
        self.assertEqual(x_scaled[0, 2], 0.0)

        # Analytic force contraction with dp[:, :, 2] == 0 stays finite (no inf*0 NaN)
        import jax
        import jax.numpy as jnp

        jax.config.update("jax_enable_x64", True)
        from cqpes.rnc import functional as F_rnc
        from cqpes.rnc.spec import ForceSpec, ParamSpec

        rng = np.random.default_rng(7)
        n, n_atoms = 6, 3
        n_feat = 3
        p = np.column_stack(
            [
                np.ones(n),
                rng.uniform(0.2, 1.2, size=n),
                np.full(n, 0.5),  # zero-span feature
                rng.uniform(0.1, 0.9, size=n),
            ]
        )
        dp = rng.normal(size=(n, 3 * n_atoms, 4))
        dp[:, :, 0] = 0.0
        dp[:, :, 2] = 0.0
        F = rng.normal(size=(n, n_atoms, 3))
        ds = CQPESData(
            xyz=rng.normal(size=(n, n_atoms, 3)),
            alpha=1.5,
            p=p,
            V=np.linspace(-1.0, 3.0, n),
            ref_energy=0.0,
            F=F,
            dp=dp,
        )
        fp = build_force_packing(
            X_scaled=ds.X[:, 1:],
            y_scaled=ds.y.reshape(-1, 1),
            F=F,
            dp=dp,
            p_min=ds.p_min,
            p_max=ds.p_max,
            V_min=ds.V_min,
            V_max=ds.V_max,
            force_weight=1.0,
        )
        self.assertEqual(fp.v_p_scale[1], 0.0)
        self.assertTrue(np.all(np.isfinite(fp.v_p_scale_norm)))

        spec = ParamSpec((n_feat, 4, 1), activation="tanh")
        params = spec.init(jax.random.PRNGKey(0))
        fspec = ForceSpec(
            n_feat=n_feat,
            n_cart=fp.n_cart,
            v_p_scale=tuple(float(v) for v in fp.v_p_scale_norm),
            force_weight=1.0,
        )
        out = F_rnc.predict(params, spec, jnp.asarray(fp.fit_x), force_spec=fspec)
        self.assertTrue(bool(jnp.all(jnp.isfinite(out))))

    def test_force_weight_validation_and_zero_weight_parity(self):
        from cqpes.rnc.spec import ForceSpec

        for bad in (-1.0, -1e-9, float("nan"), float("inf"), True):
            with self.assertRaises(ValueError):
                FitConfig(force_weight=bad)
            with self.assertRaises(ValueError):
                TransferOptions(force_weight=bad)
            with self.assertRaises(ValueError):
                ForceSpec(n_feat=2, n_cart=6, v_p_scale=(1.0, 1.0), force_weight=bad)
            with self.assertRaises(ValueError):
                pack_force_targets(
                    np.zeros((4, 1)),
                    np.zeros((4, 2, 3)),
                    f_scale=1.0,
                    force_weight=bad,
                )
            with self.assertRaises(ValueError):
                build_force_packing(
                    X_scaled=np.zeros((4, 2)),
                    y_scaled=np.zeros((4, 1)),
                    F=np.zeros((4, 2, 3)),
                    dp=np.zeros((4, 6, 3)),
                    p_min=np.array([1.0, 0.0, 0.0]),
                    p_max=np.array([1.0, 1.0, 1.0]),
                    V_min=0.0,
                    V_max=1.0,
                    force_weight=bad,
                )

        # force_weight == 0.0 succeeds uniformly in both rnc-lm and classic TF lm
        from cqpes.pipeline.train import run_train
        from cqpes.rnc.config import RNCConfig
        from cqpes.types.train import LMConfig, NetworkConfig, TrainConfig

        rng = np.random.default_rng(11)
        n, n_atoms, n_pip = 24, 3, 4
        p = np.column_stack([np.ones(n), rng.uniform(0.1, 1.0, size=(n, n_pip - 1))])
        V = np.sin(p[:, 1]) + 0.2 * p[:, 2]
        F = rng.normal(scale=0.1, size=(n, n_atoms, 3))
        dp = rng.normal(scale=0.1, size=(n, 3 * n_atoms, n_pip))

        with tempfile.TemporaryDirectory() as tmp:
            data_dir = os.path.join(tmp, "data")
            CQPESData(
                xyz=rng.normal(size=(n, n_atoms, 3)),
                alpha=1.5,
                p=p,
                V=V,
                ref_energy=0.0,
                F=F,
                dp=dp,
            ).to_dir(data_dir)

            # 1) RNC-LM with force_weight == 0.0
            rnc_cfg = TrainConfig(
                data=data_dir,
                workdir=os.path.join(tmp, "rnc_zero_fw"),
                network=NetworkConfig(layers=[4], activation="tanh"),
                fit=FitConfig(epoch=2, force_weight=0.0),
                lm=None,
                rnc_lm=RNCConfig(rnc_order=1),
                split=[0.7, 0.15, 0.15],
                split_seed=1,
                init_seed=2,
            )
            run_train(rnc_cfg)

            # 2) Classic TF LM with force_weight == 0.0 (previously crashed on assert f_unit is not None)
            lm_cfg = TrainConfig(
                data=data_dir,
                workdir=os.path.join(tmp, "tf_zero_fw"),
                network=NetworkConfig(layers=[4], activation="tanh"),
                fit=FitConfig(epoch=1, force_weight=0.0),
                lm=LMConfig(),
                rnc_lm=None,
                split=[0.7, 0.15, 0.15],
                split_seed=1,
                init_seed=2,
            )
            run_train(lm_cfg)


class NumpyMlpAndKerasH5ParityTest(unittest.TestCase):
    def test_mlp_forward_and_grad_matches_jax_ad(self):
        import jax
        import jax.numpy as jnp

        jax.config.update("jax_enable_x64", True)
        from cqpes.rnc import functional as F
        from cqpes.rnc.spec import ParamSpec

        rng = np.random.default_rng(1)
        for layers in ((), (6,), (5, 4)):
            for act in ("linear", "tanh", "sigmoid", "isru"):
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
        for act in ("linear", "tanh", "sigmoid", "isru"):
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

        # PIPNNForceModel rejects negative / non-finite force_weight too
        from cqpes.utils.model import PIPNNForceModel

        km_small = tf.keras.Sequential(
            [
                tf.keras.Input(shape=(2,), dtype="float64"),
                tf.keras.layers.Dense(3, activation="tanh", dtype="float64"),
                tf.keras.layers.Dense(1, activation="linear", dtype="float64"),
            ]
        )
        for bad in (-0.5, float("nan"), float("inf"), True):
            with self.assertRaises(ValueError):
                PIPNNForceModel(
                    network=km_small,
                    n_cart=6,
                    v_p_scale=np.ones(2),
                    force_weight=bad,
                )


class ZeroErrorPlotTest(unittest.TestCase):
    def test_error_hist_handles_exact_zero_errors(self):
        import matplotlib

        matplotlib.use("Agg")
        from cqpes.pipeline.test import _plot_error_dist

        with tempfile.TemporaryDirectory() as tmp:
            for unit in ("eV", "wavenumber"):
                _plot_error_dist(np.zeros((16, 1)), tmp, f"zero_{unit}", unit=unit)
                out_png = os.path.join(tmp, f"zero_{unit}_hist.png")
                self.assertTrue(os.path.exists(out_png))
                self.assertGreater(os.path.getsize(out_png), 0)


class TensorFlowFreeDownstreamTest(unittest.TestCase):
    def test_export_test_and_msa_pot_never_import_tensorflow(self):
        """Fresh subprocess check: test, export (all 4 formats including
        jaxpip), and real CQPESMSAPot.get_energy/get_forces_analytical (with
        a zero-span PIP column) never import tensorflow."""
        script = r'''
import gzip, json, os, sys, tempfile, types
import numpy as np
from cqpes.types import CQPESData
from cqpes.utils.weights import save_arrays
from cqpes.pipeline.export import run_export
from cqpes.pipeline.test import run_test
import cqpes.interface.potential.msa as msa_mod
from cqpes.interface.potential.msa import CQPESMSAPot

alpha = 1.5
rng = np.random.default_rng(42)
n, n_atoms, n_pip = 30, 3, 5
n_feat = n_pip - 1

# Exact 3-atom synthetic MSA module where col 4 (feature 3) is zero-span constant
def _make_stub_msa():
    msa = types.SimpleNamespace()
    basis = types.SimpleNamespace()
    gradient = types.SimpleNamespace()
    basis.evmono = lambda y: np.asarray(y, dtype=np.float64)
    basis.evpoly = lambda m: np.array(
        [1.0, m[0], m[1] + m[2], m[0] * m[0], 0.25], dtype=np.float64
    )

    def dbemsav(drdx, mono, poly, j_1based):
        dy = -(mono / alpha) * drdx[j_1based - 1, :]
        return np.array(
            [0.0, dy[0], dy[1] + dy[2], 2.0 * mono[0] * dy[0], 0.0],
            dtype=np.float64,
        )

    gradient.dbemsav = dbemsav
    msa.basis = basis
    msa.gradient = gradient
    return msa

xyz = np.array(
    [
        [
            [0.0, 0.0, 0.0],
            [1.0 + 0.1 * rng.normal(), 0.1 * rng.normal(), 0.0],
            [0.2 * rng.normal(), 1.1 + 0.1 * rng.normal(), 0.1 * rng.normal()],
        ]
        for _ in range(n)
    ],
    dtype=np.float64,
)
p = np.column_stack(
    [
        np.ones(n),
        rng.uniform(0.1, 1.0, size=(n, n_feat - 1)),
        np.full(n, 0.25),  # zero-span feature
    ]
)
V = np.sin(p[:, 1]) + 0.3 * p[:, 2]
F = rng.normal(scale=0.1, size=(n, n_atoms, 3))
dp = rng.normal(scale=0.1, size=(n, 3 * n_atoms, n_pip))
dp[:, :, 0] = 0.0
dp[:, :, -1] = 0.0

with tempfile.TemporaryDirectory() as tmp:
    data_dir = os.path.join(tmp, "data")
    wdir = os.path.join(tmp, "run")
    os.makedirs(os.path.join(wdir, "ckpt"), exist_ok=True)
    ds = CQPESData(xyz=xyz, alpha=alpha, p=p, V=V, ref_energy=0.0, F=F, dp=dp)
    ds.to_dir(data_dir)
    for fn in ("alpha.npy", "ref_energy.npy", "p_min.npy", "p_max.npy", "V_min.npy", "V_max.npy", "force.npy"):
        np.save(os.path.join(wdir, fn), np.load(os.path.join(data_dir, fn)))

    # Write a valid 5-polynomial 3-atom JaxPIP basis for export -t jaxpip
    basis_json = [[[0, 0, 0]], [[1, 0, 0]], [[0, 1, 0], [0, 0, 1]], [[2, 0, 0]], [[0, 1, 1]]]
    with gzip.open(os.path.join(wdir, "basis.json.gz"), "wt") as gf:
        json.dump(basis_json, gf)

    # Placeholder .so so CQPESMSAPot._mount_msa finds a file; load_msa_so is patched
    open(os.path.join(wdir, "stub_msa.so"), "wb").close()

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

    # 1. export all 4 formats (h5, potfit, cpp_header, jaxpip) without TF
    for fmt in ("h5", "potfit", "cpp_header", "jaxpip"):
        run_export(wdir, fmt)
    assert os.path.exists(os.path.join(wdir, "export", "jaxpip_network.eqx"))

    # 1.5 transfer._load_parent_arrays(init_from="h5") reads export/model.h5 without TF
    from cqpes.pipeline.transfer import _load_parent_arrays, _load_parent_model
    parent = _load_parent_model(wdir)
    h5_loaded, h5_src = _load_parent_arrays(parent, init_from="h5")
    assert h5_src.endswith("model.h5") and len(h5_loaded) == len(arrays)
    for a, b in zip(arrays, h5_loaded):
        np.testing.assert_allclose(a, b, rtol=0, atol=1e-15)

    # 2. run_test (with forces + zero-span PIP column) without TF
    import matplotlib
    matplotlib.use("Agg")
    run_test(wdir, unit="eV")

    # 3. real CQPESMSAPot.__init__ + get_energy + get_forces_analytical + get_energy_and_forces
    msa_mod.load_msa_so = lambda _path: _make_stub_msa()
    pot = CQPESMSAPot(wdir, force_mode="analytical")
    assert pot._V_p_scale[-1] == 0.0 and np.all(np.isfinite(pot._V_p_scale))

    q = xyz[0]
    e_single = pot.get_energy(q)
    f_ana = pot.get_forces_analytical(q)
    e_both, f_both = pot.get_energy_and_forces(q)
    assert np.isfinite(e_single) and np.all(np.isfinite(f_ana))
    np.testing.assert_allclose(e_both, e_single, rtol=0, atol=1e-15)
    np.testing.assert_allclose(f_both, f_ana, rtol=0, atol=1e-15)

    # Central finite-difference check proves zero-span column does not poison forces
    eps = 1e-6
    f_num = np.zeros_like(q)
    for a in range(n_atoms):
        for c in range(3):
            qp = q.copy(); qp[a, c] += eps
            qm = q.copy(); qm[a, c] -= eps
            f_num[a, c] = -(pot.get_energy(qp) - pot.get_energy(qm)) / (2.0 * eps)
    np.testing.assert_allclose(f_ana, f_num, rtol=1e-6, atol=1e-7)

    leaked = [m for m in sys.modules if m.split(".")[0] in ("tensorflow", "keras", "tf_keras")]
    assert not leaked, f"TensorFlow/Keras unexpectedly imported: {leaked}"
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
