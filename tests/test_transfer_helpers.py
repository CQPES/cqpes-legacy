"""Guards for the private helpers in ``cqpes/pipeline/transfer.py``.

These exist because the helpers are module-private and easy to delete by
accident while editing the weighting code: a missing helper is only noticed
when ``cqpes transfer`` dies at runtime, and ``py_compile`` does not catch it
(undefined globals are legal until executed).  Run::

    python -m unittest discover -s tests -v
"""

import unittest

import numpy as np

import cqpes.pipeline.transfer as T
from cqpes.types import CQPESData


class TransferHelpersExistTest(unittest.TestCase):
    def test_private_helpers_are_present(self):
        for name in (
            "_split_indices",
            "_build_transfer_data",
            "_ecef_metrics",
            "_load_parent_model",
            "_load_parent_weights",
            "_freeze_except_last",
        ):
            self.assertTrue(
                hasattr(T, name),
                f"{name} disappeared from cqpes/pipeline/transfer.py",
            )


class NoRncLeakTest(unittest.TestCase):
    """`transfer` must not carry any RNC-LM machinery (config or warnings)."""

    def test_rnc_specific_helpers_are_gone(self):
        for name in ("_warn_inert_lambda_min",):
            self.assertFalse(
                hasattr(T, name),
                f"{name} belongs to the RNC engine and must not live in transfer",
            )

    def test_transfer_rnc_field_uses_the_new_schema(self):
        """`rnc-lm` is allowed again, but only as `cqpes.rnc.config.RNCConfig`."""
        import dataclasses

        from cqpes.types.transfer import TransferConfig

        fields = {f.name: f for f in dataclasses.fields(TransferConfig)}

        self.assertIn("rnc_lm", fields)
        self.assertIn("RNCConfig", str(fields["rnc_lm"].type))  # new engine schema


class DocstringExampleTest(unittest.TestCase):
    """`cqpes/types/transfer.py`'s example must be a runnable 3.0 config."""

    def test_example_block_validates(self):
        import json

        import cqpes.types.transfer as module
        from cqpes.rnc.config import RNCConfig

        doc = module.__doc__
        start = doc.index("Typical usage::")
        block, end = json.JSONDecoder().raw_decode(doc[doc.index("{", start):])

        # the rest of the example is a JSON object: nothing may follow it
        self.assertTrue(doc[doc.index("{", start) + end:].strip())

        for key in ("parent", "data", "workdir", "fit", "split"):
            self.assertIn(key, block)

        # the engine block must be one of the two 3.0 schemas, not a 2.x leftover
        engines = [k for k in ("rnc-lm", "lm") if k in block]
        self.assertEqual(len(engines), 1)

        if engines[0] == "rnc-lm":
            cfg = RNCConfig.from_dict(block["rnc-lm"], strict=True)

            self.assertIn(cfg.rnc_order, (1, 2, 3, 4, 5, 6))
            for removed in ("fd_h_rel", "alpha_ga", "step_control", "solve_method"):
                self.assertNotIn(removed, block["rnc-lm"])

    def test_example_is_not_stale_about_removed_helpers(self):
        import cqpes.types.transfer as module

        # the docstring used to point at `_warn_inert_lambda_min`, which the
        # classic path dropped when the RNC engine moved out of transfer
        self.assertNotIn("_warn_inert_lambda_min", module.__doc__ or "")


class WeightingModeTest(unittest.TestCase):
    """C3: the console line and `transfer_info.json` must agree on the mode."""

    def _config(self, engine: str):
        import os
        import tempfile

        from cqpes.rnc.config import RNCConfig
        from cqpes.types.transfer import TransferConfig
        from cqpes.types.train import LMConfig

        engine_block = {"rnc-lm": {"rnc_lm": RNCConfig()}, "lm": {"lm": LMConfig()}}
        path = tempfile.mkdtemp()  # `parent` / `data` must exist

        self.addCleanup(__import__("shutil").rmtree, path, True)

        return TransferConfig(
            parent=path, data=path, workdir=os.path.join(path, "w"),
            **engine_block[engine],
        )

    def test_mode_follows_the_engine(self):
        from cqpes.pipeline.transfer import _weighting_mode

        self.assertEqual(_weighting_mode(self._config("rnc-lm")), "objective")
        self.assertEqual(_weighting_mode(self._config("lm")), "log")

    def test_note_table_covers_every_mode(self):
        from cqpes.pipeline.transfer import _WEIGHTING_MODE_NOTE, _weighting_mode

        for engine in ("rnc-lm", "lm"):
            self.assertIn(_weighting_mode(self._config(engine)), _WEIGHTING_MODE_NOTE)

    def test_console_and_json_share_the_helper(self):
        """Both call sites must use `_weighting_mode`, not a literal."""
        import inspect

        import cqpes.pipeline.transfer as module

        source = inspect.getsource(module)
        self.assertNotIn('"mode": "objective"', source)
        self.assertNotIn('"mode": "log"', source)
        self.assertNotIn("mode=log", source)


class SplitIndicesTest(unittest.TestCase):
    def test_partition_matches_requested_fractions(self):
        n, split = 200, [0.9, 0.05, 0.05]

        idx = T._split_indices(n, split)

        self.assertEqual(set(idx), {"train", "valid", "test"})
        sizes = {k: len(v) for k, v in idx.items()}
        self.assertEqual(sum(sizes.values()), n)
        self.assertEqual(sizes["train"], 180)
        # disjoint + covering
        union = np.sort(np.concatenate([idx["train"], idx["valid"], idx["test"]]))
        np.testing.assert_array_equal(union, np.arange(n))

    def test_matches_train_pipeline_split_semantics(self):
        from cqpes.pipeline.train import _split_dataset

        n = 50
        got = T._split_indices(n, [0.6, 0.2, 0.2])
        # `_split_dataset` is the single source of truth; sizes must agree.
        want_sizes = np.array([len(v) for v in _split_dataset(np.arange(n), [0.6, 0.2, 0.2]).values()])
        got_sizes = np.array([len(got[k]) for k in ("train", "valid", "test")])
        np.testing.assert_array_equal(got_sizes, want_sizes)


class BuildTransferDataTest(unittest.TestCase):
    def _source(self):
        rng = np.random.default_rng(0)
        n, n_pip, n_atom = 12, 4, 2

        return CQPESData(
            xyz=rng.normal(size=(n, n_atom, 3)),
            alpha=2.1,
            p=rng.normal(size=(n, n_pip)),
            V=rng.normal(size=n) * 0.01,
            ref_energy=-76.0,
            F=rng.normal(size=(n, n_atom, 3)),
            dp=rng.normal(size=(n, 3 * n_atom, n_pip)),
        )

    def test_applies_reference_shift_and_parent_scaling(self):
        src = self._source()
        p_min = np.concatenate([[1.0], src.p.min(axis=0)[1:]])
        p_max = np.concatenate([[1.0], src.p.max(axis=0)[1:]])
        shift = float(src.ref_energy - (-75.5))
        # parent-style bounds bracket the *shifted* high-level energies
        V_shifted = src.V + shift
        V_min, V_max = float(V_shifted.min()), float(V_shifted.max())

        out = T._build_transfer_data(
            src,
            p_min=p_min,
            p_max=p_max,
            V_min=V_min,
            V_max=V_max,
            ref_energy=-75.5,
            ref_shift=shift,
        )

        # V moved onto the parent reference, everything else carried over
        np.testing.assert_allclose(out.V, src.V + shift, rtol=0, atol=1e-15)
        self.assertAlmostEqual(out.ref_energy, -75.5, places=12)
        np.testing.assert_array_equal(out.F, src.F)
        np.testing.assert_array_equal(out.dp, src.dp)
        np.testing.assert_array_equal(out.p, src.p)

        # parent scaling => X/y inside the [-1, 1] boxes, X[:, 0] is dropped
        X = out.X[:, 1:]
        self.assertTrue(np.all(np.abs(X) <= 1.0 + 1e-12))
        self.assertTrue(np.all(np.abs(out.y) <= 1.0 + 1e-12))


class EcefMetricsTest(unittest.TestCase):
    def test_keys_and_attractive_subset(self):
        V_true = np.array([-1.0, 0.5, -0.2])
        V_pred = V_true + np.array([0.1, -0.1, 0.2])

        out = T._ecef_metrics(V_true, V_pred)

        self.assertEqual(
            set(out), {"mae_eV", "rmse_eV", "max_eV", "rmse_att_eV"}
        )
        self.assertAlmostEqual(out["max_eV"], 0.2, places=12)
        self.assertAlmostEqual(
            out["rmse_att_eV"], np.sqrt(np.mean([0.1**2, 0.2**2])), places=12
        )


if __name__ == "__main__":
    unittest.main(verbosity=2)
