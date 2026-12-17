"""TensorFlow GPU policy (``_env._setup_tensorflow``).

The RNC engine is JAX; TensorFlow appears there only to read/write Keras
checkpoints.  TF 2.x reserves almost the whole device on its first allocation,
which starves JAX, so the ``"hidden"`` policy must keep the GPU away from TF
**without** setting ``CUDA_VISIBLE_DEVICES`` (that variable is process wide and
would send a later JAX init to the CPU).
"""

import os
import unittest

from cqpes._env import _setup_tensorflow


class GpuPolicyTest(unittest.TestCase):
    def test_unknown_policy_is_rejected(self):
        with self.assertRaises(ValueError):
            _setup_tensorflow(gpu_policy="sometimes")

    def test_hidden_leaves_cuda_visible_devices_alone(self):
        before = os.environ.get("CUDA_VISIBLE_DEVICES")
        _setup_tensorflow(gpu_policy="hidden")
        self.assertEqual(os.environ.get("CUDA_VISIBLE_DEVICES"), before)

    def test_hidden_keeps_the_device_away_from_tf(self):
        _setup_tensorflow(gpu_policy="hidden")

        import tensorflow as tf

        self.assertEqual(tf.config.get_visible_devices("GPU"), [])

    def test_use_gpu_false_is_hidden(self):
        # historical spelling: ``use_gpu=False`` must behave like "hidden"
        _setup_tensorflow(use_gpu=False)

        import tensorflow as tf

        self.assertEqual(tf.config.get_visible_devices("GPU"), [])
        self.assertNotIn(
            os.environ.get("CUDA_VISIBLE_DEVICES"), ("-1",)
        )

    def test_growth_asks_tf_to_grow(self):
        _setup_tensorflow(use_gpu=True, gpu_policy="growth")
        self.assertEqual(os.environ.get("TF_FORCE_GPU_ALLOW_GROWTH"), "true")

    def test_keras_2_is_bound_even_if_tensorflow_came_first(self):
        """Import order must not decide whether layers are Keras 2 or 3."""
        import tensorflow as tf

        try:
            import tf_keras
        except ImportError:  # pragma: no cover - env dependent
            raise unittest.SkipTest("tf_keras unavailable")

        _setup_tensorflow(gpu_policy="hidden")

        self.assertIs(tf.keras, tf_keras)

        net = tf.keras.Sequential([tf.keras.layers.Dense(3)])
        net.build((None, 2))
        self.assertTrue(hasattr(net.layers[0], "input_shape"))


if __name__ == "__main__":
    unittest.main(verbosity=2)
