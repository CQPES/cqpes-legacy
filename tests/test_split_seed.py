"""Reproducibility of the train/valid/test partition.

``cqpes train`` and ``cqpes transfer`` draw their split with
``sklearn.train_test_split``.  Without a seed every run trains on different
data, which silently makes two fits incomparable and a published run
irreproducible.  ``CQPES_TRAIN_SEED`` pins the split; when it is unset a seed
is drawn once per process and printed, so the run can still be reproduced
afterwards.

Run::

    python -m unittest discover -s tests -v
"""

import os
import unittest
from unittest.mock import patch

import numpy as np

from cqpes.pipeline.train import (
    _describe_split_seed,
    _reset_split_seed_cache,
    _resolve_split_seed,
    _split_dataset,
)


class SplitSeedTest(unittest.TestCase):
    def setUp(self):
        _reset_split_seed_cache()
        self._env = patch.dict(os.environ, {}, clear=False)
        self._env.start()
        os.environ.pop("CQPES_TRAIN_SEED", None)

    def tearDown(self):
        self._env.stop()
        _reset_split_seed_cache()

    # ------------------------------------------------------------------ #
    def test_same_seed_is_reproducible(self):
        a = _split_dataset(np.arange(1000), [0.9, 0.05, 0.05], seed=7)
        b = _split_dataset(np.arange(1000), [0.9, 0.05, 0.05], seed=7)
        for key in ("train", "valid", "test"):
            np.testing.assert_array_equal(a[key], b[key])

    def test_different_seed_changes_partition(self):
        a = _split_dataset(np.arange(1000), [0.9, 0.05, 0.05], seed=7)
        b = _split_dataset(np.arange(1000), [0.9, 0.05, 0.05], seed=8)
        self.assertFalse(np.array_equal(a["train"], b["train"]))

    def test_partition_is_disjoint_and_complete(self):
        for seed in (0, 1, 12345):
            idx = _split_dataset(np.arange(1000), [0.9, 0.05, 0.05], seed=seed)
            parts = [idx["train"], idx["valid"], idx["test"]]
            total = np.concatenate(parts)
            self.assertEqual(len(total), 1000)
            self.assertEqual(len(np.unique(total)), 1000)  # disjoint + complete
            self.assertEqual(len(idx["train"]), 900)

    def test_default_stays_unseeded(self):
        # No seed and no env var: the historical behaviour (a fresh random
        # split per call) is preserved.  A collision over 1000 indices is not
        # a realistic flake.
        a = _split_dataset(np.arange(1000), [0.9, 0.05, 0.05])
        b = _split_dataset(np.arange(1000), [0.9, 0.05, 0.05])
        self.assertFalse(np.array_equal(a["train"], b["train"]))

    # ------------------------------------------------------------------ #
    def test_env_var_pins_seed(self):
        with patch.dict(os.environ, {"CQPES_TRAIN_SEED": "4242"}):
            _reset_split_seed_cache()
            self.assertEqual(_resolve_split_seed(), 4242)
            from_env = _split_dataset(
                np.arange(500), [0.8, 0.1, 0.1], seed=_resolve_split_seed()
            )
        explicit = _split_dataset(np.arange(500), [0.8, 0.1, 0.1], seed=4242)
        for key in ("train", "valid", "test"):
            np.testing.assert_array_equal(from_env[key], explicit[key])

    def test_env_var_is_cached_within_a_process(self):
        with patch.dict(os.environ, {"CQPES_TRAIN_SEED": "11"}):
            _reset_split_seed_cache()
            first = _resolve_split_seed()
            os.environ["CQPES_TRAIN_SEED"] = "22"
            # cached: a mid-run change must not alter the split of this run
            self.assertEqual(_resolve_split_seed(), first)

    def test_unset_env_draws_a_usable_seed(self):
        seed = _resolve_split_seed()
        self.assertIsInstance(seed, int)
        self.assertGreaterEqual(seed, 0)
        self.assertLess(seed, 2**31)
        self.assertEqual(seed, _resolve_split_seed())  # cached
        self.assertIn("drawn", _describe_split_seed(seed))
        self.assertIn(str(seed), _describe_split_seed(seed))

    def test_invalid_env_var_raises(self):
        with patch.dict(os.environ, {"CQPES_TRAIN_SEED": "abc"}):
            _reset_split_seed_cache()
            with self.assertRaises(ValueError) as ctx:
                _resolve_split_seed()
        self.assertIn("CQPES_TRAIN_SEED", str(ctx.exception))

    def test_negative_env_var_raises(self):
        with patch.dict(os.environ, {"CQPES_TRAIN_SEED": "-1"}):
            _reset_split_seed_cache()
            with self.assertRaises(ValueError):
                _resolve_split_seed()

    def test_describe_mentions_env_var_when_set(self):
        with patch.dict(os.environ, {"CQPES_TRAIN_SEED": "5"}):
            _reset_split_seed_cache()
            self.assertIn("CQPES_TRAIN_SEED", _describe_split_seed(5))


class TransferSplitSeedTest(unittest.TestCase):
    def setUp(self):
        _reset_split_seed_cache()
        self._env = patch.dict(os.environ, {}, clear=False)
        self._env.start()
        os.environ.pop("CQPES_TRAIN_SEED", None)

    def tearDown(self):
        self._env.stop()
        _reset_split_seed_cache()

    def test_wrapper_forwards_seed(self):
        from cqpes.pipeline.transfer import _split_indices

        got = _split_indices(300, [0.8, 0.1, 0.1], seed=99)
        want = _split_dataset(np.arange(300), [0.8, 0.1, 0.1], seed=99)
        for key in ("train", "valid", "test"):
            np.testing.assert_array_equal(got[key], want[key])

    def test_wrapper_uses_env_seed(self):
        from cqpes.pipeline.transfer import _split_indices

        with patch.dict(os.environ, {"CQPES_TRAIN_SEED": "3"}):
            _reset_split_seed_cache()
            got = _split_indices(300, [0.8, 0.1, 0.1])
        want = _split_dataset(np.arange(300), [0.8, 0.1, 0.1], seed=3)
        for key in ("train", "valid", "test"):
            np.testing.assert_array_equal(got[key], want[key])


if __name__ == "__main__":
    unittest.main()
