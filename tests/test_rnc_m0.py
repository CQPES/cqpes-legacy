"""M0 acceptance tests for the JAX RNC-LM engine (spec + functional + io).

Criteria from the plan (``~/notes/rnc-lm/plan.typ``, M0):

* forward pass agrees with Keras                       -> < 1e-13
* forward pass agrees with the deployment path (equinox / jaxpip) -> < 1e-13
* ``jet`` convention pinned by two analytic functions
* VJP agrees with ``jacrev``                            -> < 1e-12
* legacy ``ckpt/*.weights.h5`` loads strictly (name nesting preserved)

Run::

    python -m unittest discover -s tests -v
"""

import math
import os
import unittest

import numpy as np

import jax
import jax.numpy as jnp

# importing the package initialises ``jax_enable_x64`` before any array exists
from cqpes.rnc import functional as F
from cqpes.rnc import io as IO
from cqpes.rnc.spec import ParamSpec
from cqpes.types.train import NetworkConfig

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
CH4_BASIS = os.path.join(REPO_ROOT, "examples", "CH4", "MOL_1_4_4.json.gz")


def _spec(activation="tanh", width=(8, 8), input_dim=5):
    return ParamSpec.from_network_config(
        NetworkConfig(layers=list(width), activation=activation),
        input_dim=input_dim,
    )


def _params(spec, seed=0):
    return spec.init(jax.random.PRNGKey(seed))


def _data(spec, n=24, seed=1, weighted=False):
    rng = np.random.default_rng(seed)

    x = rng.normal(size=(n, spec.input_dim))
    y = rng.normal(size=(n, spec.output_dim))
    w = rng.uniform(0.05, 2.0, size=(n, 1)) if weighted else None

    return x, y, w


class SpecTest(unittest.TestCase):
    def test_flat_roundtrip(self):
        spec = _spec(width=(6, 4))
        params = _params(spec)

        flat = spec.to_flat(params)

        self.assertEqual(flat.shape, (spec.n_params,))
        for name, value in spec.from_flat(flat).items():
            np.testing.assert_array_equal(np.asarray(value), np.asarray(params[name]))

    def test_keras_weight_roundtrip(self):
        spec = _spec()
        params = _params(spec)

        weights = IO.to_keras_weights(params, spec)
        back = IO.from_keras_weights(weights, spec)

        self.assertEqual(len(weights), 2 * spec.n_layers)
        for name in spec.flat_names():
            np.testing.assert_array_equal(np.asarray(back[name]), np.asarray(params[name]))

    def test_rejects_bad_offsets_and_shapes(self):
        spec = _spec()

        with self.assertRaises(ValueError):
            IO.from_keras_weights([np.zeros((1, 1))], spec)

        with self.assertRaises(ValueError):
            ParamSpec(widths=(3,), activation="tanh")

        with self.assertRaises(ValueError):
            ParamSpec(widths=(3, 4, 1), activation="relu6")


class ForwardEquivalenceTest(unittest.TestCase):
    """The forward pass must match both consumers of the weights."""

    def test_matches_keras(self):
        try:
            from cqpes._env import _setup_tensorflow

            _setup_tensorflow(use_gpu=False)
            import tensorflow as tf
        except Exception as exc:  # pragma: no cover
            self.skipTest(f"tensorflow unavailable: {exc}")

        for activation in ("tanh", "sigmoid", "isru"):
            with self.subTest(activation=activation):
                spec = _spec(activation=activation)
                params = _params(spec)
                x, _, _ = _data(spec)

                model = IO.checkpoint_shell(spec).model
                model.set_weights(IO.to_keras_weights(params, spec))

                ours = np.asarray(F.predict(params, spec, x))
                keras = np.asarray(model(tf.constant(x), training=False))

                np.testing.assert_allclose(ours, keras, rtol=0.0, atol=1e-13)

    def test_matches_equinox_linear_layout(self):
        """``eqx.nn.Linear`` uses ``W.T`` -- the layout ``io.to_equinox_weights`` emits."""
        try:
            import equinox as eqx
        except Exception as exc:  # pragma: no cover
            self.skipTest(f"equinox unavailable: {exc}")

        spec = _spec()
        params = _params(spec)
        x, _, _ = _data(spec)

        h = jnp.asarray(x)
        for i, (kernel, bias) in enumerate(IO.to_equinox_weights(params, spec)):
            linear = eqx.nn.Linear(
                in_features=kernel.shape[1],
                out_features=kernel.shape[0],
                use_bias=True,
                key=jax.random.PRNGKey(i),
            )
            linear = eqx.tree_at(
                lambda m: (m.weight, m.bias),
                linear,
                replace=(jnp.asarray(kernel), jnp.asarray(bias)),
            )
            # eqx.nn.Linear is defined for a single vector (`W @ x`); the
            # deployment path vmaps it over configurations, so do the same.
            h = jax.vmap(linear)(h)
            if i < spec.n_layers - 1:
                h = jnp.tanh(h)

        np.testing.assert_allclose(
            np.asarray(F.predict(params, spec, x)), np.asarray(h), rtol=0.0, atol=1e-13
        )

    def test_matches_jaxpip_network(self):
        """Full deployment network: ``jaxpip.PolynomialNeuralNetwork.layers``."""
        if not os.path.exists(CH4_BASIS):
            self.skipTest(f"basis file missing: {CH4_BASIS}")

        try:
            import equinox as eqx
            from jaxpip.descriptor import PolynomialDescriptor
            from jaxpip.model import PolynomialNeuralNetwork
        except Exception as exc:  # pragma: no cover
            self.skipTest(f"jaxpip/equinox unavailable: {exc}")

        spec = _spec()
        params = _params(spec)

        descriptor = PolynomialDescriptor.from_file(
            basis_file=CH4_BASIS, alpha=1.0, decay_kernel="morse", dtype=jnp.float64
        )
        net = PolynomialNeuralNetwork(
            descriptor=descriptor,
            hidden_layers=list(spec.widths[1:-1]),
            key=jax.random.PRNGKey(114514),
            activation=spec.activation,
        )

        linear_indices = [
            i
            for i, layer in enumerate(net.layers.layers)
            if isinstance(layer, eqx.nn.Linear)
        ]

        for i, (kernel, bias) in enumerate(IO.to_equinox_weights(params, spec)):
            idx = linear_indices[i]
            net = eqx.tree_at(
                lambda m, idx=idx: (m.layers.layers[idx].weight, m.layers.layers[idx].bias),
                net,
                replace=(jnp.asarray(kernel), jnp.asarray(bias)),
            )

        # features live in [-1, 1] after the descriptor's min/max scaling
        rng = np.random.default_rng(7)
        features = rng.uniform(-1.0, 1.0, size=(11, spec.input_dim))

        np.testing.assert_allclose(
            np.asarray(F.predict(params, spec, features)),
            np.asarray(jax.vmap(net.layers)(jnp.asarray(features))),
            rtol=0.0,
            atol=1e-13,
        )


class TaylorModeTest(unittest.TestCase):
    """``jax.experimental.jet`` convention: leaves are *derivatives*."""

    def test_convention_analytic(self):
        from jax.experimental.jet import jet

        series = ((1.0, 0.0, 0.0, 0.0),)

        primal, out = jet(lambda t: t**2, (0.5,), series)
        self.assertAlmostEqual(float(primal), 0.25)
        np.testing.assert_allclose(np.asarray(out), [1.0, 2.0, 0.0, 0.0])

        primal, out = jet(jnp.sin, (0.5,), series)
        # four leaves for a degree-4 series: d/dt^k sin, k = 1..4
        np.testing.assert_allclose(
            np.asarray(out),
            [
                float(jnp.cos(0.5)),
                float(-jnp.sin(0.5)),
                float(-jnp.cos(0.5)),
                float(jnp.sin(0.5)),
            ],
            rtol=0,
            atol=1e-15,
        )

    def test_curve_coefficients_match_finite_differences(self):
        spec = _spec(width=(6, 6))
        params = _params(spec)
        x, y, w = _data(spec, weighted=True)
        sw = F.normalise_sample_weight(w, spec.dtype)

        rng = np.random.default_rng(3)
        c_list = [
            rng.normal(size=spec.n_params) * 1e-3,  # c1
            rng.normal(size=spec.n_params) * 1e-3,  # c2
        ]

        r0, series = F.taylor_residuals(params, spec, x, y, c_list, order=3, sample_weight=sw)
        r_plain = np.ravel(np.asarray(F.residual(params, spec, x, y, sw)))
        np.testing.assert_allclose(np.asarray(r0), r_plain, rtol=0, atol=1e-15)

        # reference: central differences / Richardson along the curve
        base = np.asarray(spec.to_flat(params))

        def r_at(t):
            flat = base + sum(t**q / math.factorial(q) * c for q, c in enumerate(c_list, 1))
            flat_j = jnp.asarray(flat)
            return np.ravel(
                np.asarray(F.residual(spec.from_flat(flat_j), spec, x, y, sw))
            )

        for h in (0.05, 0.025):
            r1 = (r_at(h) - r_at(-h)) / (2 * h)
            r2 = (r_at(h) - 2 * r_at(0.0) + r_at(-h)) / h**2
            r3 = (r_at(2 * h) - 2 * r_at(h) + 2 * r_at(-h) - r_at(-2 * h)) / (2 * h**3)

            if h == 0.025:
                np.testing.assert_allclose(np.asarray(series[0]), r1, rtol=0, atol=1e-5)
                np.testing.assert_allclose(np.asarray(series[1]), r2, rtol=0, atol=1e-4)
                np.testing.assert_allclose(np.asarray(series[2]), r3, rtol=0, atol=1e-3)


class GradientTest(unittest.TestCase):
    def test_vjp_matches_jacrev(self):
        spec = _spec(width=(6, 6))
        params = _params(spec)
        x, y, w = _data(spec, weighted=True)
        sw = F.normalise_sample_weight(w, spec.dtype)
        flat = spec.to_flat(params)

        def r_of_flat(v):
            return jnp.ravel(F.residual(spec.from_flat(v), spec, x, y, sw))

        r, J = F.residual_grad(params, spec, x, y, sw)
        r_ref, pullback = jax.vjp(r_of_flat, flat)

        np.testing.assert_allclose(np.asarray(r), np.asarray(r_ref), rtol=0, atol=0)
        self.assertEqual(J.shape, (r.shape[0], flat.shape[0]))

        cotangent = jnp.asarray(np.random.default_rng(5).normal(size=(r.shape[0],)))
        (vjp,) = pullback(cotangent)
        np.testing.assert_allclose(
            np.asarray(vjp), np.asarray(J.T @ cotangent), rtol=0, atol=1e-12
        )


class CheckpointBridgeTest(unittest.TestCase):
    """Legacy checkpoints must load strictly (``model/...`` nesting)."""

    @classmethod
    def setUpClass(cls):
        try:
            from cqpes._env import _setup_tensorflow

            _setup_tensorflow(use_gpu=False)
        except Exception as exc:  # pragma: no cover
            raise unittest.SkipTest(f"tensorflow unavailable: {exc}")

    def test_old_checkpoint_loads_into_new_engine(self):
        """An old ``ModelWrapper`` checkpoint (written by v2.4/v2.5) loads."""
        import tempfile

        from cqpes.utils.weights import wrap_model

        spec = _spec()
        params = _params(spec)

        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "model_epoch_0001_val_mse_1.0e-04.weights.h5")

            legacy_model = IO.checkpoint_shell(spec).model
            legacy_model.set_weights(IO.to_keras_weights(params, spec))
            wrapper = wrap_model(legacy_model)
            wrapper.build((None, spec.input_dim))
            wrapper.save_weights(path)

            loaded = IO.load_keras_checkpoint(path, spec)

        for name in spec.flat_names():
            np.testing.assert_array_equal(
                np.asarray(loaded[name]), np.asarray(params[name])
            )

    def test_new_checkpoint_loads_into_legacy_wrapper(self):
        """The reverse direction: our writer stays consumable by ``export``/``test``."""
        import tempfile

        from cqpes.utils.weights import load_weights_into

        spec = _spec()
        params = _params(spec)

        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "ckpt.weights.h5")
            IO.save_keras_checkpoint(params, spec, path)

            inner = IO.checkpoint_shell(spec).model
            wrapper = load_weights_into(inner, path, (None, spec.input_dim))

            weights = wrapper.model.get_weights()

        for got, expected in zip(weights, IO.to_keras_weights(params, spec)):
            np.testing.assert_array_equal(np.asarray(got), np.asarray(expected))


if __name__ == "__main__":
    unittest.main(verbosity=2)
