"""Tests for RNC-LM ergonomic defaults, prepare energy_unit, and traceable dual seeds."""

import glob
import io
import json
import os
import tempfile
import unittest
from contextlib import redirect_stdout
from unittest.mock import patch

import numpy as np
from ase.units import Hartree

from cqpes.pipeline.prepare.jaxpip import v_calc_V as jaxpip_v_calc_V
from cqpes.pipeline.prepare.msa import v_calc_V as msa_v_calc_V
from cqpes.pipeline.train import (
    _reset_split_seed_cache,
    _resolve_init_seed_with_source,
    _resolve_split_seed_with_source,
    _split_dataset,
    run_train,
)
from cqpes.rnc.config import DEFAULT_GN_TARGET_ROWS, RNCConfig, resolve_gn_chunk
from cqpes.types import CQPESData, PrepareConfig, TrainConfig
from cqpes.types.transfer import TransferConfig


class RNCErgonomicsTest(unittest.TestCase):
    def test_auto_lambda_hard_min(self):
        cfg_def = RNCConfig()
        self.assertAlmostEqual(cfg_def.lambda_floor, 1e-8)
        self.assertAlmostEqual(cfg_def.lambda_hard_min, 1e-10)

        cfg_10 = RNCConfig(lambda_floor=1e-10)
        self.assertAlmostEqual(cfg_10.lambda_hard_min, 1e-12)

        cfg_12 = RNCConfig(lambda_floor=1e-12)
        self.assertAlmostEqual(cfg_12.lambda_hard_min, 1e-14)

        cfg_big = RNCConfig(lambda_floor=1e-2)
        self.assertAlmostEqual(cfg_big.lambda_hard_min, 1e-10)

        cfg_explicit = RNCConfig(lambda_floor=1e-8, lambda_hard_min=1e-11)
        self.assertAlmostEqual(cfg_explicit.lambda_hard_min, 1e-11)

        with self.assertRaises(ValueError):
            RNCConfig(lambda_floor=1e-8, lambda_hard_min=1e-6)

    def test_auto_gn_chunk(self):
        self.assertEqual(resolve_gn_chunk("auto", 1), DEFAULT_GN_TARGET_ROWS)
        self.assertEqual(resolve_gn_chunk("AUTO", 28), DEFAULT_GN_TARGET_ROWS // 28)
        self.assertEqual(resolve_gn_chunk("auto", 10000), 1)
        self.assertEqual(resolve_gn_chunk(64, 28), 64)
        self.assertIsNone(resolve_gn_chunk(None, 28))

        with self.assertRaises(ValueError):
            RNCConfig(gn_chunk="bogus")
        with self.assertRaises(ValueError):
            RNCConfig(gn_chunk=True)

    def test_empty_rnc_dict_alone_selects_rnc(self):
        with tempfile.TemporaryDirectory() as tmp:
            cfg_path = os.path.join(tmp, "train.json")
            with open(cfg_path, "w") as f:
                json.dump(
                    {
                        "data": tmp,
                        "workdir": os.path.join(tmp, "run"),
                        "rnc-lm": {},
                    },
                    f,
                )
            cfg = TrainConfig.from_json(cfg_path)
            self.assertIsNotNone(cfg.rnc_lm)
            self.assertIsNone(cfg.lm)
            self.assertEqual(cfg.rnc_lm.gn_chunk, "auto")


class PrepareConfigUnitAndSeedTest(unittest.TestCase):
    def test_energy_unit_defaults_and_override(self):
        with tempfile.TemporaryDirectory() as tmp:
            xyz = os.path.join(tmp, "a.xyz")
            dat = os.path.join(tmp, "e.dat")
            ext = os.path.join(tmp, "a.extxyz")
            for p in (xyz, dat, ext):
                open(p, "w").close()

            c_dat = PrepareConfig(
                xyz=xyz, energy=dat, alpha=1.0, output=os.path.join(tmp, "o1")
            )
            self.assertEqual(c_dat.resolved_energy_unit, "Hartree")

            c_dat_ev = PrepareConfig(
                xyz=xyz,
                energy=dat,
                alpha=1.0,
                output=os.path.join(tmp, "o2"),
                energy_unit="ev",
                seed=42,
            )
            self.assertEqual(c_dat_ev.resolved_energy_unit, "eV")
            self.assertEqual(c_dat_ev.seed, 42)

            c_ext = PrepareConfig(
                xyz=ext, energy=ext, alpha=1.0, output=os.path.join(tmp, "o3")
            )
            self.assertEqual(c_ext.resolved_energy_unit, "eV")

            with self.assertRaises(ValueError):
                PrepareConfig(
                    xyz=xyz,
                    energy=dat,
                    alpha=1.0,
                    output=os.path.join(tmp, "o4"),
                    energy_unit="kcal/mol",
                )
            with self.assertRaises(ValueError):
                PrepareConfig(
                    xyz=xyz,
                    energy=dat,
                    alpha=1.0,
                    output=os.path.join(tmp, "o5"),
                    seed=-1,
                )

    def test_v_calc_V_respects_energy_unit(self):
        e = np.array([-10.0, -9.5, -9.0])
        for fn in (jaxpip_v_calc_V, msa_v_calc_V):
            np.testing.assert_allclose(fn(e, -10.0, "Hartree"), (e + 10.0) * Hartree)
            np.testing.assert_allclose(fn(e, -10.0, "eV"), e + 10.0)

    def test_cqpes_data_seed_roundtrip(self):
        rng = np.random.default_rng(0)
        ds = CQPESData(
            xyz=rng.normal(size=(8, 3, 3)),
            alpha=1.5,
            p=np.column_stack([np.ones(8), rng.uniform(size=(8, 4))]),
            V=rng.uniform(size=8),
            ref_energy=-1.0,
            seed=123,
        )
        with tempfile.TemporaryDirectory() as tmp:
            ds.to_dir(tmp)
            self.assertTrue(os.path.exists(os.path.join(tmp, "seed.npy")))
            loaded = CQPESData.from_dir(tmp)
            self.assertEqual(loaded.seed, 123)
            self.assertEqual(loaded[:4].seed, 123)


class DualSeedPrecedenceAndTraceabilityTest(unittest.TestCase):
    def setUp(self):
        _reset_split_seed_cache()
        self._env = patch.dict(os.environ, {}, clear=False)
        self._env.start()
        os.environ.pop("CQPES_TRAIN_SEED", None)
        os.environ.pop("CQPES_INIT_SEED", None)

    def tearDown(self):
        self._env.stop()
        _reset_split_seed_cache()

    def test_split_seed_precedence(self):
        # 1. env wins over config and data
        with patch.dict(os.environ, {"CQPES_TRAIN_SEED": "99"}):
            seed, src = _resolve_split_seed_with_source(config_seed=55, data_seed=11)
            self.assertEqual((seed, src), (99, "env:CQPES_TRAIN_SEED"))

        # 2. config wins over data
        seed, src = _resolve_split_seed_with_source(config_seed=55, data_seed=11)
        self.assertEqual((seed, src), (55, "config:split_seed"))

        # 3. data wins over drawn
        seed, src = _resolve_split_seed_with_source(config_seed=None, data_seed=11)
        self.assertEqual((seed, src), (11, "data:seed.npy"))

        # 4. drawn fallback
        seed, src = _resolve_split_seed_with_source(config_seed=None, data_seed=None)
        self.assertEqual(src, "drawn")
        self.assertGreaterEqual(seed, 0)

    def test_init_seed_precedence(self):
        with patch.dict(os.environ, {"CQPES_INIT_SEED": "77"}):
            seed, src = _resolve_init_seed_with_source(config_seed=33)
            self.assertEqual((seed, src), (77, "env:CQPES_INIT_SEED"))

        seed, src = _resolve_init_seed_with_source(config_seed=33)
        self.assertEqual((seed, src), (33, "config:init_seed"))

        seed, src = _resolve_init_seed_with_source(config_seed=None)
        self.assertEqual(src, "drawn")
        self.assertGreaterEqual(seed, 0)

        with patch.dict(os.environ, {"CQPES_INIT_SEED": "-5"}):
            with self.assertRaises(ValueError):
                _resolve_init_seed_with_source()

    def test_train_rnc_records_seeds_and_warns_ignored_fit_fields(self):
        rng = np.random.default_rng(7)
        n = 40
        p = np.column_stack([np.ones(n), rng.uniform(-1, 1, size=(n, 4))])
        V = np.sin(p[:, 1]) + 0.2 * p[:, 2] ** 2
        ds = CQPESData(
            xyz=rng.normal(size=(n, 3, 3)),
            alpha=1.0,
            p=p,
            V=V,
            ref_energy=0.0,
            seed=2026,
        )
        with tempfile.TemporaryDirectory() as tmp:
            data_dir = os.path.join(tmp, "data")
            ds.to_dir(data_dir)
            cfg_path = os.path.join(tmp, "train.json")
            with open(cfg_path, "w") as f:
                json.dump(
                    {
                        "data": data_dir,
                        "workdir": os.path.join(tmp, "run"),
                        "network": {"layers": [4], "activation": "tanh"},
                        "fit": {"lr": 0.5, "epoch": 2, "batch_size": 16},
                        "rnc-lm": {"rnc_order": 2, "lambda_floor": 1e-10},
                        "split": [0.7, 0.15, 0.15],
                        "init_seed": 17,
                    },
                    f,
                )
            cfg = TrainConfig.from_json(cfg_path)
            buf = io.StringIO()
            with redirect_stdout(buf):
                run_train(cfg)
            out = buf.getvalue()

            self.assertIn("fit.batch_size=16 is ignored", out)
            self.assertIn("fit.lr=0.5 is ignored", out)
            self.assertIn("data/seed.npy from prepare", out)
            self.assertIn("config init_seed", out)

            wdir = sorted(glob.glob(os.path.join(tmp, "run_*")))[-1]
            with open(os.path.join(wdir, "seeds.json")) as f:
                seeds = json.load(f)
            self.assertEqual(seeds["split_seed"], 2026)
            self.assertEqual(seeds["split_seed_source"], "data:seed.npy")
            self.assertEqual(seeds["init_seed"], 17)
            self.assertEqual(seeds["init_seed_source"], "config:init_seed")

            # Verify split_idx matches _split_dataset(..., seed=2026) exactly
            want = _split_dataset(np.arange(n), [0.7, 0.15, 0.15], seed=2026)
            got_test = np.loadtxt(os.path.join(wdir, "test_idx.txt"), dtype=int)
            np.testing.assert_array_equal(got_test, want["test"])

            # Verify backed-up train.json carries concrete resolved seeds
            with open(os.path.join(wdir, "train.json")) as f:
                snap = json.load(f)
            self.assertEqual(snap["split_seed"], 2026)
            self.assertEqual(snap["init_seed"], 17)
            self.assertAlmostEqual(snap["rnc_lm"]["lambda_hard_min"], 1e-12)

            # Env var CQPES_TRAIN_SEED overrides data/seed.npy
            with patch.dict(os.environ, {"CQPES_TRAIN_SEED": "888", "CQPES_INIT_SEED": "999"}):
                cfg2 = TrainConfig.from_json(cfg_path)
                cfg2.workdir = os.path.join(tmp, "run_override")
                with redirect_stdout(io.StringIO()):
                    run_train(cfg2)
            wdir2 = sorted(glob.glob(os.path.join(tmp, "run_override_*")))[-1]
            with open(os.path.join(wdir2, "seeds.json")) as f:
                seeds2 = json.load(f)
            self.assertEqual(seeds2["split_seed"], 888)
            self.assertEqual(seeds2["split_seed_source"], "env:CQPES_TRAIN_SEED")
            self.assertEqual(seeds2["init_seed"], 999)
            self.assertEqual(seeds2["init_seed_source"], "env:CQPES_INIT_SEED")

    def test_transfer_config_parses_split_seed(self):
        with tempfile.TemporaryDirectory() as tmp:
            cfg_path = os.path.join(tmp, "transfer.json")
            with open(cfg_path, "w") as f:
                json.dump(
                    {
                        "parent": tmp,
                        "data": tmp,
                        "workdir": os.path.join(tmp, "tl"),
                        "rnc-lm": {},
                        "split_seed": 314,
                    },
                    f,
                )
            cfg = TransferConfig.from_json(cfg_path)
            self.assertEqual(cfg.split_seed, 314)
            self.assertIsNotNone(cfg.rnc_lm)


if __name__ == "__main__":
    unittest.main()
