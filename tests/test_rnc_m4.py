"""M4: the legacy engine is retired, and the on-disk contract survives it.

What is checked:

* ``cqpes.lm`` no longer exists (the vendored TF fork is gone);
* no pipeline module imports it (a grep over the sources, so a stray import
  cannot come back unnoticed);
* ``cqpes.utils.weights`` -- the replacement for its ``ModelWrapper`` -- writes
  and reads the ``model/`` nesting that every existing checkpoint uses;
* the classic ``lm`` path keeps working through the upstream package.

Run::

    python -m unittest discover -s tests -v
"""

import importlib.util
import os
import tempfile
import unittest

import numpy as np

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


class RetiredEngineTest(unittest.TestCase):
    def test_package_is_gone(self):
        self.assertIsNone(importlib.util.find_spec("cqpes.lm"))

    def test_no_source_imports_it(self):
        offenders = []

        for root, _dirs, files in os.walk(os.path.join(REPO, "cqpes")):
            for name in files:
                if not name.endswith(".py"):
                    continue

                path = os.path.join(root, name)

                with open(path, encoding="utf-8") as f:
                    text = f.read()

                for needle in ("import cqpes.lm", "from cqpes.lm", "from cqpes import lm"):
                    if needle in text:
                        offenders.append((os.path.relpath(path, REPO), needle))

        self.assertEqual(offenders, [])


class DocConsistencyTest(unittest.TestCase):
    """D5: the documented cap-table convention must match the code.

    The convention is `caps[n-1]` caps order `n` (index 0 is a placeholder).
    Three documents said "indexed by `n`" for two rounds, which is exactly the
    mistake that produced the off-by-one C1 -- so pin the wording.
    """

    #: phrases that mean the wrong (1-based) convention
    STALE = (
        "indexed by `n`",
        "indexed by ``n``",
        "Requires ``alpha_gn=None``",
        "Requires `alpha_gn=None`",
    )

    def _sources(self):
        for root, _dirs, files in os.walk(os.path.join(REPO, "cqpes")):
            for name in files:
                if name.endswith(".py"):
                    yield os.path.join(root, name)

        for doc in ("README.md", "SPEC.md", "AGENTS.md", os.path.join("skills", "cqpes", "SKILL.md")):
            path = os.path.join(REPO, doc)
            if os.path.exists(path):
                yield path

    def test_no_stale_wording(self):
        offenders = []

        for path in self._sources():
            with open(path) as f:
                text = f.read()

            for phrase in self.STALE:
                if phrase in text:
                    offenders.append((os.path.relpath(path, REPO), phrase))

        self.assertEqual(offenders, [], f"stale convention wording: {offenders}")

    def test_the_convention_is_stated_somewhere(self):
        with open(os.path.join(REPO, "README.md")) as f:
            readme = f.read()

        self.assertIn("indexed by `n - 1`", readme)

    def test_bit_identical_claim_is_scoped_to_the_classic_engine(self):
        """E1: the rewritten JAX engine cannot be bit-identical to v2.4.0."""
        with open(os.path.join(REPO, "README.md")) as f:
            readme = f.read()

        for line in readme.splitlines():
            if "bit-identical" not in line:
                continue

            for engine in ("rnc-lm", "JAX"):
                self.assertNotIn(engine, line, line)

    def test_cap_convention_has_a_single_wording(self):
        """E3: `geometry` / `trainer` must import `CAP_INDEX_NOTE`, not copy it."""
        from cqpes.rnc.config import CAP_INDEX_NOTE

        for name in ("geometry.py", "trainer.py"):
            with open(os.path.join(REPO, "cqpes", "rnc", name)) as f:
                source = f.read()

            with self.subTest(module=name):
                self.assertIn("CAP_INDEX_NOTE", source)
                self.assertNotIn(
                    "indexed by n-1 (entry n-1 caps order n)",
                    source,
                    "the convention wording must come from cqpes.rnc.config",
                )

        self.assertIn("entry n-1 caps order n", CAP_INDEX_NOTE)


class TransferFreezeMaskTest(unittest.TestCase):
    """`_freeze_mask` freezes layers exactly like `layer.trainable = False`."""

    def test_last_layers_are_free(self):
        from cqpes.pipeline.transfer import _freeze_mask
        from cqpes.rnc.spec import ParamSpec

        spec = ParamSpec(widths=(5, 8, 8, 1), activation="tanh")
        slices = spec.flat_slices()

        mask = _freeze_mask(spec, unfreeze_last=1)

        self.assertEqual(mask.shape, (spec.n_params,))
        self.assertTrue(mask[slices["W0"]].all())
        self.assertTrue(mask[slices["b0"]].all())
        self.assertTrue(mask[slices["W1"]].all())
        self.assertFalse(mask[slices["W2"]].any())
        self.assertFalse(mask[slices["b2"]].any())
        self.assertEqual(int((~mask).sum()), 8 * 1 + 1)

    def test_full_unfreeze(self):
        from cqpes.pipeline.transfer import _freeze_mask
        from cqpes.rnc.spec import ParamSpec

        spec = ParamSpec(widths=(3, 4, 1), activation="tanh")

        self.assertFalse(_freeze_mask(spec, unfreeze_last=spec.n_layers).any())
        self.assertTrue(_freeze_mask(spec, unfreeze_last=1).any())


class WeightBridgeTest(unittest.TestCase):
    """`cqpes.utils.weights` replaces `cqpes.lm.model.ModelWrapper`."""

    @classmethod
    def setUpClass(cls):
        try:
            from cqpes._env import _setup_tensorflow

            _setup_tensorflow(use_gpu=False)
        except Exception as exc:  # pragma: no cover
            raise unittest.SkipTest(f"tensorflow unavailable: {exc}")

    def _model(self):
        from cqpes.utils.weights import keras2

        keras = keras2()
        model = keras.Sequential(
            [
                keras.Input((4,), dtype="float64"),
                keras.layers.Dense(5, activation="tanh", dtype="float64"),
                keras.layers.Dense(1, dtype="float64"),
            ]
        )
        model.build((None, 4))

        return model

    def test_roundtrip_preserves_the_model_nesting(self):
        import h5py

        from cqpes.utils.weights import load_weights_into, save_weights

        model = self._model()
        weights = [np.asarray(w) for w in model.get_weights()]
        weights[0] = weights[0] + 0.123  # make it distinguishable

        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "ck.weights.h5")
            save_weights(model, path, weights=weights)

            with h5py.File(path) as f:
                self.assertIn("model", f.keys())

            fresh = self._model()
            wrapper = load_weights_into(fresh, path, (None, 4))

        for got, want in zip(wrapper.model.get_weights(), weights):
            np.testing.assert_array_equal(np.asarray(got), np.asarray(want))

    def test_classic_lm_path_is_importable(self):
        import tf_levenberg_marquardt as lm

        self.assertTrue(hasattr(lm, "model"))
        self.assertTrue(hasattr(lm.damping, "DampingAlgorithm"))


if __name__ == "__main__":
    unittest.main(verbosity=2)
