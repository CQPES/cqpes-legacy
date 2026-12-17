"""The checkpoint format: Keras' HDF5 weight schema, written without Keras.

Three properties have to hold, and each is checked in the direction that can
actually break:

1. arrays -> ``save_arrays`` -> ``load_arrays`` is bit-exact;
2. a file written by *Keras* loads through ``load_arrays`` (old workspaces);
3. a file written by ``save_arrays`` loads through *Keras* (so anything that
   still uses the TF path, or an external tool, keeps working).

The layout itself is pinned too: if someone "simplifies" the nesting, old
checkpoints silently stop loading, which is worse than a hard failure.
"""

import os
import subprocess
import sys
import tempfile
import unittest

import numpy as np

from cqpes.rnc import io as IO
from cqpes.rnc.spec import ParamSpec
from cqpes.utils.weights import layer_names, load_arrays, save_arrays


def _params(spec, seed=0):
    import jax

    return spec.init(jax.random.PRNGKey(seed))


def _flat(params, spec):
    return [np.asarray(params[name]) for name in spec.flat_names()]


class ArrayRoundTripTest(unittest.TestCase):
    def test_roundtrip_is_bit_exact(self):
        spec = ParamSpec(widths=(7, 8, 4, 1))
        params = _params(spec)

        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "ckpt", "model.weights.h5")
            save_arrays(path, _flat(params, spec))

            loaded = load_arrays(path)

        expected = _flat(params, spec)
        self.assertEqual(len(loaded), len(expected))

        for a, b in zip(expected, loaded):
            self.assertEqual(a.dtype, b.dtype)
            np.testing.assert_array_equal(a, b)

    def test_layout_matches_keras_2(self):
        import h5py

        spec = ParamSpec(widths=(7, 8, 4, 1))

        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "m.weights.h5")
            save_arrays(path, _flat(_params(spec), spec))

            with h5py.File(path, "r") as handle:
                self.assertEqual(sorted(handle.keys()), ["model", "vars"])
                self.assertEqual(sorted(handle["model"].keys()), ["layers", "vars"])
                self.assertEqual(list(handle["vars"].keys()), [])
                self.assertEqual(list(handle["model/vars"].keys()), [])

                names = list(handle["model/layers"].keys())
                self.assertEqual(names, layer_names(spec.n_layers))

                for name in names:
                    variables = handle[f"model/layers/{name}/vars"]
                    self.assertEqual(sorted(variables.keys()), ["0", "1"])
                    # Keras writes no attributes; neither do we
                    self.assertEqual(dict(handle[f"model/layers/{name}"].attrs), {})

    def test_rejects_odd_arrays(self):
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(ValueError):
                save_arrays(os.path.join(tmp, "x.h5"), [np.zeros((2, 2))])

    def test_rejects_foreign_files(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "x.h5")
            np.save(path, np.zeros(3))
            with self.assertRaises(Exception):
                load_arrays(path)


class KerasCompatibilityTest(unittest.TestCase):
    """Bidirectional compatibility with ``tf_keras`` (skipped without TF)."""

    @classmethod
    def setUpClass(cls):
        try:
            from cqpes._env import _setup_tensorflow

            _setup_tensorflow(gpu_policy="hidden")
            import tf_keras  # noqa: F401
        except Exception as exc:  # pragma: no cover - env dependent
            raise unittest.SkipTest(f"tf_keras unavailable: {exc}")

    def test_keras_written_file_loads_through_h5py(self):
        """Old workspaces: written by Keras, read by us."""
        spec = ParamSpec(widths=(7, 8, 4, 1))
        params = _params(spec, seed=1)

        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "keras.weights.h5")

            # write through Keras, exactly like every CQPES release <= 3.0.x
            from cqpes.utils.weights import save_weights

            save_weights(
                IO._build_keras_model(spec),
                path,
                weights=IO.to_keras_weights(params, spec),
            )
            loaded = IO.load_keras_checkpoint(path, spec)

        for name in spec.flat_names():
            np.testing.assert_array_equal(np.asarray(params[name]), loaded[name])

    def test_our_file_loads_through_keras(self):
        """Anything that still speaks Keras must read our checkpoints."""
        from cqpes.utils.weights import load_weights_into

        spec = ParamSpec(widths=(7, 8, 4, 1))
        params = _params(spec, seed=2)

        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "ours.weights.h5")
            IO.save_keras_checkpoint(params, spec, path)

            # a fresh Keras model with the layer names Keras itself assigns
            wrapper = load_weights_into(
                IO._build_keras_model(spec), path, (None, spec.input_dim)
            )
            weights = IO.from_keras_weights(wrapper.model.get_weights(), spec)

        for name in spec.flat_names():
            np.testing.assert_array_equal(np.asarray(params[name]), weights[name])


class NoTensorFlowInJaxTrainingTest(unittest.TestCase):
    """A JAX fit must not import TensorFlow at all (CUDA context + Keras shim)."""

    def test_rnc_training_never_imports_tensorflow(self):
        code = """
import sys, tempfile
import numpy as np
from cqpes.rnc.driver import MinimizeConfig
from cqpes.rnc.spec import ParamSpec
from cqpes.rnc.trainer import TrainingSession

spec = ParamSpec(widths=(2, 8, 4, 1))
rng = np.random.default_rng(0)
x = rng.normal(size=(80, 2))
y = np.tanh(x[:, :1])

with tempfile.TemporaryDirectory() as tmp:
    session = TrainingSession(
        spec, x, y,
        train_idx=np.arange(60), valid_idx=np.arange(60, 80),
        cfg=MinimizeConfig(order=2, lam0=1e-3),
        workdir=tmp, epochs=3,
    )
    session.run()

leaked = sorted(m for m in sys.modules if m.split(".")[0] in ("tensorflow", "keras", "tf_keras"))
assert not leaked, leaked
print("ok")
"""
        result = subprocess.run(
            [sys.executable, "-c", code],
            capture_output=True,
            text=True,
            env={**os.environ, "TF_CPP_MIN_LOG_LEVEL": "3"},
        )

        self.assertEqual(
            result.returncode,
            0,
            msg=f"stdout:\n{result.stdout[-2000:]}\nstderr:\n{result.stderr[-3000:]}",
        )
        self.assertIn("ok", result.stdout)


if __name__ == "__main__":
    unittest.main(verbosity=2)
