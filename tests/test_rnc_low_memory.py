"""Tests for RNC-LM low-memory execution mode and 1D diagonal damping."""

from __future__ import annotations

import json
import os
import tempfile
import unittest

import jax.numpy as jnp
import numpy as np

from cqpes.rnc import driver as D
from cqpes.rnc import geometry as G
from cqpes.rnc.config import (
    DEFAULT_LOW_MEMORY_PARAMS,
    RNCConfig,
    resolve_low_memory,
)
from cqpes.rnc.spec import ForceSpec, ParamSpec
from cqpes.rnc.trainer import Trainer, TrainingSession


class RncLowMemoryConfigTest(unittest.TestCase):
    def test_resolve_low_memory_and_validation(self):
        self.assertFalse(resolve_low_memory("auto", DEFAULT_LOW_MEMORY_PARAMS - 1))
        self.assertTrue(resolve_low_memory("auto", DEFAULT_LOW_MEMORY_PARAMS))
        self.assertTrue(resolve_low_memory("AUTO", DEFAULT_LOW_MEMORY_PARAMS + 100))
        self.assertTrue(resolve_low_memory(True, 10))
        self.assertFalse(resolve_low_memory(False, DEFAULT_LOW_MEMORY_PARAMS * 4))

        for bad in ("yes", "off", None, 0, 1, 16384):
            with self.assertRaises(ValueError):
                resolve_low_memory(bad, 100)  # type: ignore[arg-type]

    def test_rnc_config_low_memory_roundtrip_and_strict_validation(self):
        cfg_default = RNCConfig()
        self.assertEqual(cfg_default.low_memory, "auto")
        self.assertEqual(cfg_default.to_minimize().low_memory, "auto")

        cfg_auto_upper = RNCConfig(low_memory="  AUTO ")
        self.assertEqual(cfg_auto_upper.low_memory, "auto")

        cfg_true = RNCConfig.from_dict({"low_memory": True, "rnc_order": 3})
        self.assertIs(cfg_true.low_memory, True)
        self.assertIs(cfg_true.to_minimize().low_memory, True)
        self.assertIs(cfg_true.to_dict()["low_memory"], True)

        cfg_false = RNCConfig.from_dict({"low_memory": False})
        self.assertIs(cfg_false.low_memory, False)

        # Historical snapshots without `low_memory` keep defaulting to "auto".
        cfg_legacy = RNCConfig.from_dict({"rnc_order": 2}, strict=False)
        self.assertEqual(cfg_legacy.low_memory, "auto")

        for bad in ("invalid", 1, None):
            with self.assertRaises(ValueError):
                RNCConfig(low_memory=bad)  # type: ignore[arg-type]
            with self.assertRaises(ValueError):
                D.MinimizeConfig(low_memory=bad)  # type: ignore[arg-type]


class RncDiagonalDampingParityTest(unittest.TestCase):
    def test_damped_matrix_and_factor_damped_match_dense_reference(self):
        rng = np.random.default_rng(7)
        J_over = jnp.asarray(rng.normal(size=(24, 9)), dtype=jnp.float64)
        scale = 1.0 / 24.0
        JJ = scale * (J_over.T @ J_over)
        lam = 0.05

        for fletcher in (False, True):
            D_dense = (
                jnp.diag(jnp.diag(JJ))
                if fletcher
                else jnp.eye(JJ.shape[0], dtype=jnp.float64)
            )
            G_ref = JJ + lam * D_dense
            G_got = G.damped_matrix(JJ, lam, fletcher=fletcher)
            np.testing.assert_allclose(G_got, G_ref, rtol=1e-13, atol=1e-13)

            fac = G.factor_damped(JJ, lam, fletcher=fletcher)
            self.assertEqual(fac.kind, "normal")
            np.testing.assert_allclose(
                fac.L, jnp.linalg.cholesky(G_ref), rtol=1e-13, atol=1e-13
            )

        # Underdetermined Woodbury branch (M < P)
        J_under = jnp.asarray(rng.normal(size=(6, 15)), dtype=jnp.float64)
        s_u = 1.0 / 6.0
        JJ_u = s_u * (J_under.T @ J_under)
        A_ref = J_under @ J_under.T + (lam / s_u) * jnp.eye(6, dtype=jnp.float64)
        fac_u = G.factor_damped(JJ_u, lam, J=J_under, scale=s_u, fletcher=False)
        self.assertEqual(fac_u.kind, "augmented")
        np.testing.assert_allclose(
            fac_u.L, jnp.linalg.cholesky(A_ref), rtol=1e-13, atol=1e-13
        )


class RncLowMemoryTrainerParityTest(unittest.TestCase):
    def _make_energy_problem(self, n_samples: int = 85, n_in: int = 5):
        rng = np.random.default_rng(123)
        spec = ParamSpec((n_in, 6, 4, 1), activation="tanh")  # 69 params -> overdetermined
        x = rng.uniform(-1.0, 1.0, size=(n_samples, n_in))
        y = np.sin(x[:, :1]) + 0.3 * np.sum(x[:, 1:3] ** 2, axis=1, keepdims=True)
        sw = 0.5 + rng.uniform(0.0, 1.5, size=(n_samples, 1))
        return spec, x, y, sw

    def _run_epochs(self, trainer: Trainer, n_epochs: int = 3):
        state = trainer.initial_state(init_seed=0)
        logs = []
        for _ in range(n_epochs):
            state, ep = trainer.epoch(state)
            logs.append(ep)
        return state, logs

    def _assert_states_match(self, s_a, logs_a, s_b, logs_b):
        np.testing.assert_allclose(
            np.asarray(s_a.flat), np.asarray(s_b.flat), rtol=1e-11, atol=1e-11
        )
        self.assertAlmostEqual(s_a.loss, s_b.loss, places=11)
        self.assertAlmostEqual(s_a.lam, s_b.lam, places=11)
        for la, lb in zip(logs_a, logs_b):
            self.assertAlmostEqual(la.loss, lb.loss, places=11)
            self.assertAlmostEqual(la.wmse, lb.wmse, places=11)
            self.assertEqual(la.accepted, lb.accepted)
            self.assertEqual(la.trials, lb.trials)

    def test_energy_parity_chunked_rem_exact_full_weighted_unweighted(self):
        # Exercises remainder (85 % 16 = 5), exact multiple (80 % 16 = 0),
        # full-batch (gn_chunk=None), weighted/unweighted, and order=3 + quadratic t_guess.
        for n_samples, gn_chunk, use_sw, t_guess in [
            (85, 16, False, "one"),
            (85, 16, True, "quadratic"),
            (80, 16, True, "one"),
            (85, None, True, "one"),
        ]:
            spec, x, y, sw = self._make_energy_problem(n_samples=n_samples)
            sw_arg = sw if use_sw else None

            cfg_low = RNCConfig(
                rnc_order=3, gn_chunk=gn_chunk, t_guess=t_guess, jit=True, low_memory=True
            ).to_minimize()
            cfg_std = RNCConfig(
                rnc_order=3, gn_chunk=gn_chunk, t_guess=t_guess, jit=True, low_memory=False
            ).to_minimize()
            cfg_eager = RNCConfig(
                rnc_order=3, gn_chunk=gn_chunk, t_guess=t_guess, jit=False, low_memory=False
            ).to_minimize()

            tr_low = Trainer(spec, x, y, sample_weight=sw_arg, cfg=cfg_low)
            tr_std = Trainer(spec, x, y, sample_weight=sw_arg, cfg=cfg_std)
            tr_eager = Trainer(spec, x, y, sample_weight=sw_arg, cfg=cfg_eager)

            self.assertTrue(tr_low.low_memory_enabled)
            self.assertFalse(tr_std.low_memory_enabled)
            self.assertFalse(tr_eager.low_memory_enabled)

            s_low, l_low = self._run_epochs(tr_low, n_epochs=3)
            s_std, l_std = self._run_epochs(tr_std, n_epochs=3)
            s_eager, l_eager = self._run_epochs(tr_eager, n_epochs=3)

            self._assert_states_match(s_low, l_low, s_std, l_std)
            self._assert_states_match(s_low, l_low, s_eager, l_eager)

    def test_frozen_trunk_transfer_parity(self):
        spec, x, y, sw = self._make_energy_problem(n_samples=85, n_in=5)
        freeze = np.zeros(spec.n_params, dtype=bool)
        freeze[:36] = True  # freeze W0 (5*6) + b0 (6)

        cfg_low = RNCConfig(rnc_order=2, gn_chunk=7, jit=True, low_memory=True).to_minimize()
        cfg_std = RNCConfig(rnc_order=2, gn_chunk=7, jit=True, low_memory=False).to_minimize()

        tr_low = Trainer(spec, x, y, sample_weight=sw, cfg=cfg_low, freeze=freeze)
        tr_std = Trainer(spec, x, y, sample_weight=sw, cfg=cfg_std, freeze=freeze)
        self.assertTrue(tr_low.low_memory_enabled)

        s_low, l_low = self._run_epochs(tr_low, n_epochs=3)
        s_std, l_std = self._run_epochs(tr_std, n_epochs=3)
        self._assert_states_match(s_low, l_low, s_std, l_std)

        # Frozen parameters must remain untouched.
        s0 = tr_low.initial_state(init_seed=0)
        np.testing.assert_array_equal(
            np.asarray(s_low.flat)[freeze], np.asarray(s0.flat)[freeze]
        )

    def test_force_head_low_memory_parity(self):
        rng = np.random.default_rng(456)
        n_samples, n_feat, n_cart = 13, 4, 6  # 13 * 7 = 91 residuals > 31 params
        spec = ParamSpec((n_feat, 5, 1), activation="tanh")
        v_p_scale = tuple(float(v) for v in rng.uniform(0.5, 2.0, size=(n_feat,)))
        fspec = ForceSpec(
            n_feat=n_feat,
            n_cart=n_cart,
            v_p_scale=v_p_scale,
            force_weight=0.5,
        )
        x_feat = rng.uniform(-1.0, 1.0, size=(n_samples, n_feat))
        dp = rng.normal(scale=0.3, size=(n_samples, n_cart * n_feat))
        fit_x = np.concatenate([x_feat, dp], axis=1)
        fit_y = rng.normal(scale=0.5, size=(n_samples, 1 + n_cart))
        sw = 0.7 + rng.uniform(0.0, 0.6, size=(n_samples, 1))

        cfg_low = RNCConfig(
            rnc_order=2, gn_chunk=5, jit=True, low_memory=True
        ).to_minimize(n_residuals_per_sample=1 + n_cart)
        cfg_std = RNCConfig(
            rnc_order=2, gn_chunk=5, jit=True, low_memory=False
        ).to_minimize(n_residuals_per_sample=1 + n_cart)

        tr_low = Trainer(spec, fit_x, fit_y, sample_weight=sw, cfg=cfg_low, force_spec=fspec)
        tr_std = Trainer(spec, fit_x, fit_y, sample_weight=sw, cfg=cfg_std, force_spec=fspec)
        self.assertTrue(tr_low.low_memory_enabled)

        s_low, l_low = self._run_epochs(tr_low, n_epochs=2)
        s_std, l_std = self._run_epochs(tr_std, n_epochs=2)
        self._assert_states_match(s_low, l_low, s_std, l_std)

    def test_training_session_end_to_end_low_memory(self):
        spec, x, y, _ = self._make_energy_problem(n_samples=100, n_in=4)
        idx = np.arange(100)
        with tempfile.TemporaryDirectory() as tmp:
            res_low = TrainingSession(
                spec=spec,
                x=x,
                y=y,
                train_idx=idx[:80],
                valid_idx=idx[80:90],
                test_idx=idx[90:],
                cfg=RNCConfig(rnc_order=2, gn_chunk=17, low_memory=True).to_minimize(),
                workdir=os.path.join(tmp, "low"),
                epochs=2,
                patience=0,
                save_checkpoints=False,
                progress=False,
                init_seed=0,
            ).run()
            res_std = TrainingSession(
                spec=spec,
                x=x,
                y=y,
                train_idx=idx[:80],
                valid_idx=idx[80:90],
                test_idx=idx[90:],
                cfg=RNCConfig(rnc_order=2, gn_chunk=17, low_memory=False).to_minimize(),
                workdir=os.path.join(tmp, "std"),
                epochs=2,
                patience=0,
                save_checkpoints=False,
                progress=False,
                init_seed=0,
            ).run()
            self.assertAlmostEqual(res_low.best_val, res_std.best_val, places=11)
            np.testing.assert_allclose(
                np.asarray(res_low.state.flat),
                np.asarray(res_std.state.flat),
                rtol=1e-11,
                atol=1e-11,
            )


if __name__ == "__main__":
    unittest.main()
