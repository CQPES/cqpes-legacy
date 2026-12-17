"""Unit tests for the JAX RNC-LM analytical force head, streaming lax.scan
Gauss-Newton assembly, force-wrapped HDF5 I/O, and PR #33 regression fixes.

Run::

    python -m unittest tests/test_rnc_force_head.py -v
"""

import os
import tempfile
import unittest
from types import SimpleNamespace

import numpy as np


class ForceHeadFunctionalTest(unittest.TestCase):
    """Exact parity between analytical predict_force and jax.grad across activations."""

    def test_force_spec_validation(self):
        from cqpes.rnc.spec import ForceSpec

        with self.assertRaises(ValueError):
            ForceSpec(n_feat=0, n_cart=9, v_p_scale=())
        with self.assertRaises(ValueError):
            ForceSpec(n_feat=4, n_cart=9, v_p_scale=(1.0, 1.0))
        with self.assertRaises(ValueError):
            ForceSpec(n_feat=2, n_cart=9, v_p_scale=(1.0, 1.0), force_weight=-0.1)

    def test_predict_force_matches_jax_grad_all_activations(self):
        import jax
        import jax.numpy as jnp

        from cqpes.rnc import functional as F
        from cqpes.rnc.spec import ForceSpec, ParamSpec

        rng = np.random.default_rng(123)
        n_batch, n_feat, n_cart = 6, 5, 9
        X = jnp.asarray(rng.normal(size=(n_batch, n_feat)), dtype=jnp.float64)
        dpdx = jnp.asarray(rng.normal(size=(n_batch, n_cart, n_feat)), dtype=jnp.float64)
        v_p_scale = tuple(float(v) for v in rng.uniform(0.5, 2.5, size=n_feat))
        fw = 1.7
        packed = jnp.concatenate([X, jnp.reshape(dpdx, (n_batch, -1))], axis=1)
        fspec = ForceSpec(n_feat=n_feat, n_cart=n_cart, v_p_scale=v_p_scale, force_weight=fw)

        for act in ("tanh", "sigmoid", "isru", "linear"):
            with self.subTest(activation=act):
                spec = ParamSpec((n_feat, 7, 5, 1), activation=act)
                params = spec.init(jax.random.PRNGKey(42))

                out = F.predict(params, spec, packed, force_spec=fspec)
                self.assertEqual(out.shape, (n_batch, 1 + n_cart))

                def energy_scalar(x_row):
                    return F.predict(params, spec, x_row[None, :])[0, 0]

                dydx = jax.vmap(jax.grad(energy_scalar))(X)
                ref_e = F.predict(params, spec, X)
                ref_f = -jnp.einsum(
                    "ni,nki->nk",
                    dydx * jnp.asarray(v_p_scale, dtype=jnp.float64),
                    dpdx,
                )
                ref = jnp.concatenate([ref_e, jnp.sqrt(fw) * ref_f], axis=1)
                np.testing.assert_allclose(np.asarray(out), np.asarray(ref), rtol=1e-13, atol=1e-14)

                # Also verify high-order Taylor-mode jet (order=4) works through AD force head
                c1 = jax.random.normal(jax.random.PRNGKey(7), (spec.n_params,)) * 0.01
                r0, series = F.taylor_residuals(
                    params, spec, packed, jnp.zeros_like(out), [c1], order=4, force_spec=fspec
                )
                self.assertEqual(len(series), 4)
                self.assertTrue(bool(jnp.all(jnp.isfinite(r0))))
                self.assertTrue(all(bool(jnp.all(jnp.isfinite(s))) for s in series))

        # 0-hidden-layer linear model also works seamlessly via AD
        lin_spec = ParamSpec((n_feat, 1), activation="linear")
        lin_params = lin_spec.init(jax.random.PRNGKey(99))
        lin_out = F.predict(lin_params, lin_spec, packed, force_spec=fspec)
        self.assertEqual(lin_out.shape, (n_batch, 1 + n_cart))
        self.assertTrue(bool(jnp.all(jnp.isfinite(lin_out))))


class StreamingScanAssembleTest(unittest.TestCase):
    """Streaming lax.scan chunked assemble matches unchunked assemble exactly."""

    def test_scan_matches_full_energy_and_force(self):
        import jax
        import jax.numpy as jnp

        from cqpes.rnc import geometry as GEOM
        from cqpes.rnc.spec import ForceSpec, ParamSpec

        rng = np.random.default_rng(9)
        n_batch, n_feat, n_cart = 23, 4, 6  # prime batch -> tests n_full + rem
        X = jnp.asarray(rng.normal(size=(n_batch, n_feat)), dtype=jnp.float64)
        dpdx = jnp.asarray(rng.normal(size=(n_batch, n_cart, n_feat)), dtype=jnp.float64)
        packed = jnp.concatenate([X, jnp.reshape(dpdx, (n_batch, -1))], axis=1)
        y_e = jnp.asarray(rng.normal(size=(n_batch, 1)), dtype=jnp.float64)
        y_ef = jnp.asarray(rng.normal(size=(n_batch, 1 + n_cart)), dtype=jnp.float64)
        sw = jnp.asarray(rng.uniform(0.3, 2.0, size=(n_batch, 1)), dtype=jnp.float64)
        sw = sw / jnp.mean(sw)

        spec = ParamSpec((n_feat, 6, 4, 1), activation="tanh")
        params = spec.init(jax.random.PRNGKey(3))
        fspec = ForceSpec(n_feat=n_feat, n_cart=n_cart, v_p_scale=(1.2, 0.8, 1.5, 0.9), force_weight=0.75)

        for label, x_in, y_in, fs in [
            ("energy", X, y_e, None),
            ("force", packed, y_ef, fspec),
        ]:
            for w_in in (None, sw):
                for chunk in (5, 23, 30):  # rem>0, exact, n_full==0
                    with self.subTest(mode=label, weighted=w_in is not None, chunk=chunk):
                        full = GEOM.assemble(params, spec, x_in, y_in, w_in, chunk_size=None, force_spec=fs)
                        part = GEOM.assemble(params, spec, x_in, y_in, w_in, chunk_size=chunk, force_spec=fs)
                        self.assertIsNone(part.J)
                        np.testing.assert_allclose(np.asarray(part.r), np.asarray(full.r), rtol=1e-12, atol=1e-13)
                        np.testing.assert_allclose(np.asarray(part.JJ), np.asarray(full.JJ), rtol=1e-12, atol=1e-13)
                        np.testing.assert_allclose(np.asarray(part.rhs), np.asarray(full.rhs), rtol=1e-12, atol=1e-13)
                        self.assertAlmostEqual(float(part.loss), float(full.loss), places=13)


class ForceTrainerParityTest(unittest.TestCase):
    """Order-2/3 JIT vs eager parity and weighted multi-column loss == 0.5 * wmse."""

    def test_jit_vs_eager_force_trainer_order2_and_3(self):
        import jax

        from cqpes.rnc import driver as D
        from cqpes.rnc.spec import ForceSpec, ParamSpec
        from cqpes.rnc.trainer import Trainer

        rng = np.random.default_rng(11)
        n_batch, n_feat, n_cart = 30, 4, 6
        X = rng.normal(size=(n_batch, n_feat))
        dpdx = rng.normal(scale=0.3, size=(n_batch, n_cart, n_feat))
        packed = np.concatenate([X, dpdx.reshape(n_batch, -1)], axis=1)
        y = rng.normal(scale=0.5, size=(n_batch, 1 + n_cart))
        sw = rng.uniform(0.5, 2.0, size=(n_batch, 1))
        spec = ParamSpec((n_feat, 5, 5, 1), activation="tanh")
        fspec = ForceSpec(n_feat=n_feat, n_cart=n_cart, v_p_scale=(1.0, 1.1, 0.9, 1.2), force_weight=1.0)
        init_params = spec.init(jax.random.PRNGKey(5))

        for order in (2, 3):
            with self.subTest(order=order):
                tr_eager = Trainer(
                    spec, packed, y, sample_weight=sw,
                    cfg=D.MinimizeConfig(order=order, jit=False, gn_chunk=10),
                    e_unit=1000.0, force_spec=fspec, f_unit=500.0,
                )
                tr_jit = Trainer(
                    spec, packed, y, sample_weight=sw,
                    cfg=D.MinimizeConfig(order=order, jit=True, gn_chunk=10),
                    e_unit=1000.0, force_spec=fspec, f_unit=500.0,
                )
                se, le = tr_eager.epoch(tr_eager.initial_state(init_params))
                sj, lj = tr_jit.epoch(tr_jit.initial_state(init_params))

                self.assertAlmostEqual(le.loss, 0.5 * le.wmse, places=13)
                self.assertAlmostEqual(lj.loss, 0.5 * lj.wmse, places=13)
                self.assertIn("F_MAE(meV/A)", le.physical)
                self.assertIn("F_RMSE(meV/A)", lj.physical)
                np.testing.assert_allclose(np.asarray(sj.flat), np.asarray(se.flat), rtol=1e-10, atol=1e-10)


class ForceWeightsAndRegressionsTest(unittest.TestCase):
    """Force-wrapped HDF5 I/O, Keras round-trip, prepare Hartree unit, isru grad, cpp_header."""

    def test_force_wrapped_hdf5_keras_roundtrip_and_cpp_header(self):
        import h5py
        import jax

        from cqpes._env import _setup_tensorflow
        _setup_tensorflow(gpu_policy="hidden")

        from cqpes.pipeline.export import _model2cpp_header
        from cqpes.rnc import functional as F
        from cqpes.rnc import io as IO
        from cqpes.rnc.spec import ForceSpec, ParamSpec
        from cqpes.types.train import NetworkConfig, TrainConfig
        from cqpes.utils.model import PIPNNForceModel, build_network
        from cqpes.utils.weights import load_arrays, load_weights_into

        n_feat, n_cart = 4, 6
        spec = ParamSpec((n_feat, 6, 4, 1), activation="tanh")
        params = spec.init(jax.random.PRNGKey(19))
        v_p_scale = np.array([1.2, 0.9, 1.1, 0.8], dtype=np.float64)
        fspec = ForceSpec(n_feat=n_feat, n_cart=n_cart, v_p_scale=tuple(v_p_scale), force_weight=1.0)

        with tempfile.TemporaryDirectory() as tmp:
            ckpt = os.path.join(tmp, "model_epoch_0001_val_mse_1.00000e-03.weights.h5")
            IO.save_keras_checkpoint(params, spec, ckpt, force_wrapped=True)

            with h5py.File(ckpt, "r") as handle:
                self.assertIn("model/network/layers", handle)

            # load_arrays reads back the exact weight arrays
            loaded = load_arrays(ckpt)
            for got, ref in zip(loaded, IO.to_keras_weights(params, spec)):
                np.testing.assert_array_equal(got, ref)

            # Keras PIPNNForceModel loads the exact same checkpoint
            cfg = TrainConfig(data=tmp, workdir=tmp, network=NetworkConfig(layers=[6, 4], activation="tanh"))
            net = build_network(cfg, input_dim=n_feat)
            eval_model = PIPNNForceModel(network=net, n_cart=n_cart, v_p_scale=v_p_scale, force_weight=1.0)
            wrapper = load_weights_into(eval_model, ckpt, input_shape=(1, n_feat + n_cart * n_feat))

            rng = np.random.default_rng(7)
            packed = rng.normal(size=(4, n_feat + n_cart * n_feat))
            y_keras = np.asarray(wrapper(packed, training=False))
            y_jax = np.asarray(F.predict(params, spec, packed, force_spec=fspec))
            np.testing.assert_allclose(y_keras, y_jax, rtol=1e-13, atol=1e-14)

            # _model2cpp_header on unwrapped `net` writes all expected .inc files
            out_inc = os.path.join(tmp, "cpp_header")
            os.makedirs(out_inc, exist_ok=True)
            _model2cpp_header(
                net,
                out_inc,
                p_min=np.zeros(n_feat + 1),
                p_max=np.ones(n_feat + 1),
                V_min=-1.0,
                V_max=1.0,
            )
            for fname in ("pdel.inc", "pavg.inc", "w1.inc", "b1.inc", "w2.inc", "b2.inc", "w3.inc", "b3.inc"):
                self.assertTrue(os.path.exists(os.path.join(out_inc, fname)), fname)

    def test_prepare_legacy_v_calc_V_converts_hartree_to_eV(self):
        from ase.units import Hartree

        from cqpes.pipeline.prepare.jaxpip import v_calc_V as v_calc_jaxpip
        from cqpes.pipeline.prepare.msa import v_calc_V as v_calc_msa

        e_ha = np.array([-10.5, -10.4, -10.0], dtype=np.float64)
        e_ref = -10.5
        expected = (e_ha - e_ref) * Hartree
        np.testing.assert_allclose(v_calc_jaxpip(e_ha, e_ref), expected, rtol=1e-15, atol=1e-15)
        np.testing.assert_allclose(v_calc_msa(e_ha, e_ref), expected, rtol=1e-15, atol=1e-15)

    def test_utils_model_isru_analytic_grad_is_exact(self):
        from cqpes._env import _setup_tensorflow
        _setup_tensorflow(gpu_policy="hidden")
        import tensorflow as tf

        from cqpes.utils.model import _activation_grad

        def _isru(x):
            return x / tf.sqrt(1.0 + x * x)

        x = np.linspace(-3.0, 3.0, 25)
        eps = 1e-6
        h = _isru(tf.constant(x, dtype=tf.float64))
        analytic = _activation_grad(_isru, h).numpy()
        fd = (
            _isru(tf.constant(x + eps, dtype=tf.float64)).numpy()
            - _isru(tf.constant(x - eps, dtype=tf.float64)).numpy()
        ) / (2.0 * eps)
        np.testing.assert_allclose(analytic, fd, rtol=1e-9, atol=1e-9)

    def test_force_aided_rnc_transfer_smoke(self):
        import h5py
        import jax

        from cqpes.pipeline.transfer import _run_transfer_rnc
        from cqpes.rnc.config import RNCConfig
        from cqpes.rnc.spec import ParamSpec
        from cqpes.types.train import FitConfig, NetworkConfig
        from cqpes.types.transfer import TransferConfig, TransferOptions

        rng = np.random.default_rng(21)
        n_rows, n_feat, n_atoms = 30, 4, 2
        n_cart = n_atoms * 3
        X = rng.normal(size=(n_rows, n_feat))
        y = 0.2 * np.tanh(X[:, :1])
        V = y.reshape(-1)
        F_arr = rng.normal(scale=0.1, size=(n_rows, n_atoms, 3))
        dp = np.zeros((n_rows, n_cart, n_feat + 1))
        dp[:, :, 1:] = rng.normal(scale=0.2, size=(n_rows, n_cart, n_feat))

        spec = ParamSpec((n_feat, 5, 4, 1), activation="tanh")
        params = {k: np.asarray(v) for k, v in spec.init(jax.random.PRNGKey(0)).items()}

        with tempfile.TemporaryDirectory() as tmp:
            run_dir = os.path.join(tmp, "tl_run")
            os.makedirs(run_dir, exist_ok=True)
            cfg = TransferConfig(
                parent=tmp,
                data=tmp,
                workdir=run_dir,
                fit=FitConfig(epoch=2, lr=0.5, batch_size=-1),
                lm=None,
                rnc_lm=RNCConfig(rnc_order=2, gn_chunk=10),
                split=[0.8, 0.2, 0.0],
                transfer=TransferOptions(unfreeze_last=1, force_weight=1.0),
            )
            parent = SimpleNamespace(
                path=tmp,
                network=NetworkConfig(layers=[5, 4], activation="tanh"),
            )
            dataset = SimpleNamespace(
                n_samples=n_rows,
                V_min=-1.0,
                V_max=1.0,
                p_min=np.zeros(n_feat + 1),
                p_max=np.ones(n_feat + 1) * 2.0,
                ref_energy=0.0,
                alpha=1.5,
                F=F_arr,
                dp=dp,
            )

            class _FakeWS:
                def __init__(self, path):
                    self.path = path

                def backup_artifacts(self, *args, **kwargs):
                    pass

            _run_transfer_rnc(
                config=cfg,
                opts=cfg.transfer,
                parent=parent,
                dataset=dataset,
                spec=spec,
                workspace=_FakeWS(run_dir),
                data_out=tmp,
                subset_idx_map={
                    "train": np.arange(24),
                    "valid": np.arange(24, 30),
                    "test": np.array([], dtype=int),
                },
                params=params,
                init_source="ckpt",
                X=X,
                y=y,
                V=V,
                weights=np.ones(n_rows),
                before={"mae_eV": 0.1, "rmse_eV": 0.1, "wrmse_eV": 0.1, "max_eV": 0.2},
                has_forces=True,
                weighting=None,
            )

            ckpts = sorted(os.listdir(os.path.join(run_dir, "ckpt")))
            self.assertGreaterEqual(len(ckpts), 1)
            with h5py.File(os.path.join(run_dir, "ckpt", ckpts[-1]), "r") as h5:
                self.assertIn("model/network/layers", h5)
            self.assertTrue(os.path.exists(os.path.join(run_dir, "transfer_info.json")))


if __name__ == "__main__":
    unittest.main()
