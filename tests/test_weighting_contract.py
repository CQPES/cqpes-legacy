"""Executable record of the *weighting* contract of the two engines.

Historically this file existed to settle a verbal dispute ("is ``-w`` passed into
the loss?").  After v3 the answer differs per engine, and both halves are
recorded here:

* the **classic engine** (upstream ``tf_levenberg_marquardt``, used by the
  ``"lm"`` key and by ``cqpes transfer``) fits an *unweighted* residual vector:
  weights reach Keras' metric stream and the checkpoint selection only.  That is
  upstream behaviour, and it is why the RNC engine exists;
* the **RNC engine** (``cqpes.rnc``) puts the weight into the residual
  (``r = sqrt(w) * (y - pred)``), i.e. a genuine weighted least squares.  That
  contract is pinned in ``test_rnc_m3.py``
  (``test_linear_model_first_epoch_is_the_wls_step``,
  ``test_weights_change_the_step``, ...).

This file also covers the pipeline helpers (``_evaluate_weights``,
``_normalise_weights_per_split``, ``_ecef_metrics``), which are engine agnostic.

Run with::

    python -m unittest discover -s tests -v
"""

import unittest

import numpy as np

from cqpes.pipeline.train import (
    _evaluate_weights,
    _normalise_weights_per_split,
    _split_dataset,
)
from cqpes.pipeline.transfer import _ecef_metrics

WEIGHTING_TEST_SEED = 7


class WeightValidationTest(unittest.TestCase):
    """`_evaluate_weights` is the single validation point for both pipelines."""

    def test_rejects_negative_nan_inf(self):
        V = np.zeros(4)

        for bad in (lambda v: -1.0, lambda v: np.nan, lambda v: np.inf):
            with self.assertRaises(ValueError):
                _evaluate_weights(bad, V)

    def test_rejects_all_zero(self):
        with self.assertRaises(ValueError):
            _evaluate_weights(lambda v: 0.0, np.zeros(4))

    def test_is_scale_invariant(self):
        V = np.linspace(-1.0, 1.0, 5)

        base = _evaluate_weights(lambda v: 1.0 / (1.0 + max(v, 0.0)), V)
        scaled = _evaluate_weights(lambda v: 3.0 / (1.0 + max(v, 0.0)), V)

        np.testing.assert_allclose(base, scaled, rtol=0.0, atol=1e-15)
        self.assertAlmostEqual(float(base.mean()), 1.0, places=14)

    def test_uniform_is_ones(self):
        np.testing.assert_array_equal(_evaluate_weights(lambda v: 1.0, np.zeros(3)), np.ones(3))


class PerSplitNormalisationTest(unittest.TestCase):
    """Reported and fitted numbers must share one normalisation."""

    def test_each_split_has_mean_one(self):
        rng = np.random.default_rng(0)
        w = rng.uniform(0.01, 1.0, size=300)
        idx = _split_dataset(np.arange(300), [0.8, 0.1, 0.1])

        out = _normalise_weights_per_split(w, idx)

        for name, rows in idx.items():
            self.assertAlmostEqual(float(out[rows].mean()), 1.0, places=13, msg=name)
            # ratios inside a split are preserved
            np.testing.assert_allclose(
                out[rows] / out[rows][0], w[rows] / w[rows][0], rtol=1e-13
            )

    def test_uniform_weights_are_untouched(self):
        idx = _split_dataset(np.arange(50), [0.6, 0.2, 0.2])
        np.testing.assert_allclose(
            _normalise_weights_per_split(np.ones(50), idx), np.ones(50), rtol=0, atol=0
        )


class WeightedReportTest(unittest.TestCase):
    """The weight must enter the reported wRMSE *linearly* (not squared)."""

    def test_wrmse_is_linear_in_weight(self):
        V_true = np.array([0.0, 0.0])
        V_pred = np.array([1.0, 2.0])
        w = np.array([1.0, 0.0])

        out = _ecef_metrics(V_true, V_pred, w)

        # sqrt((1*1 + 0*4) / 1) = 1.0 ; the old (w*d)**2 formula gave 0.7071
        self.assertAlmostEqual(out["wrmse_eV"], 1.0, places=12)
        self.assertAlmostEqual(out["rmse_eV"], np.sqrt(2.5), places=12)

    def test_uniform_weight_matches_rmse(self):
        V_true = np.array([0.0, 0.0])
        V_pred = np.array([1.0, 2.0])

        out = _ecef_metrics(V_true, V_pred, np.ones(2))

        self.assertAlmostEqual(out["wrmse_eV"], out["rmse_eV"], places=14)


class UpstreamLMWeightingTest(unittest.TestCase):
    """Documented behaviour of the classic engine: weights are log-only.

    This is *not* a bug report -- it is upstream ``tf_levenberg_marquardt`` as
    vendored before v2.5, kept as a reference point: any future change that
    makes ``"lm"`` weight its objective would show up here.
    """

    @classmethod
    def setUpClass(cls):
        try:
            from cqpes._env import _setup_tensorflow

            _setup_tensorflow(use_gpu=False)

            import tensorflow as tf
            import tf_levenberg_marquardt as lm
        except Exception as exc:  # pragma: no cover - env dependent
            raise unittest.SkipTest(f"tensorflow/tf_levenberg_marquardt unavailable: {exc}")

        cls.tf = tf
        cls.lm = lm

        rng = np.random.default_rng(0)
        x = rng.normal(size=(240, 5))
        y = np.tanh(x[:, :1]).reshape(-1, 1)
        w = np.ones((240, 1))
        w[:120] = 0.05

        cls.x = tf.constant(x)
        cls.y = tf.constant(y)
        cls.w = tf.constant(w)

    def _build(self, seed=7):
        from cqpes.types.train import NetworkConfig, TrainConfig
        from cqpes.utils.model import build_network

        self.tf.keras.utils.set_random_seed(seed)

        cfg = TrainConfig.__new__(TrainConfig)
        cfg.network = NetworkConfig(layers=[8, 8], activation="tanh")

        net = build_network(cfg, input_dim=5)
        wrapper = self.lm.model.ModelWrapper(net)
        wrapper.compile(
            optimizer=self.tf.keras.optimizers.SGD(learning_rate=0.5),
            loss=self.lm.loss.MeanSquaredError(),
            damping_algorithm=self.lm.damping.DampingAlgorithm(),
            solve_method="solve",
            jacobian_max_num_rows=100,
            metrics=[self.tf.keras.metrics.MeanSquaredError(name="mse")],
            weighted_metrics=[self.tf.keras.metrics.MeanSquaredError(name="wmse")],
        )
        return wrapper

    @staticmethod
    def _flat(wrapper):
        return np.concatenate(
            [np.ravel(v.numpy()) for v in wrapper.model.trainable_variables]
        )

    def test_weights_do_not_enter_the_objective(self):
        a, b = self._build(), self._build()
        a.train_step((self.x, self.y, self.w))
        b.train_step((self.x, self.y, self.tf.ones_like(self.w)))

        np.testing.assert_array_equal(self._flat(a), self._flat(b))

    def test_weights_reach_the_metric_stream(self):
        a, b = self._build(), self._build()
        log_a = a.train_step((self.x, self.y, self.w))
        log_b = b.train_step((self.x, self.y, self.tf.ones_like(self.w)))

        self.assertNotAlmostEqual(float(log_a["wmse"]), float(log_b["wmse"]), places=6)
        self.assertAlmostEqual(float(log_a["mse"]), float(log_b["mse"]), places=14)


if __name__ == "__main__":
    unittest.main(verbosity=2)
