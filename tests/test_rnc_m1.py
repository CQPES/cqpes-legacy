"""M1 acceptance tests for the RNC geometry layer (normal equations + recursion).

Criteria from the plan (``~/notes/rnc-lm/plan.typ``, M1):

* Rosenbrock geodesic-defect order: ``K = 2, 3, 4`` -> ``t^1, t^2, t^3``;
* ``b_3, b_4`` agree with the polynomial-exact reference;
* the same orders survive per-sample weighting;
* one damping factorization serves every order, and ``G c_n = -b_n`` holds;
* for a linear model the coefficients reproduce the closed-form WLS step.

The geometry layer is model agnostic, so most tests plug in their own residual
map (a smooth ``sin(X theta)`` map and the generalized Rosenbrock problem)
instead of going through ``spec``/``functional`` -- that keeps the recursion
honest: it must work for *any* residual map.

Run::

    python -m unittest discover -s tests -v
"""

import unittest
from math import comb, factorial

import numpy as np

import jax
import jax.numpy as jnp
from jax.experimental.jet import jet

# importing the package initialises ``jax_enable_x64`` before any array exists
from cqpes.rnc import functional as F
from cqpes.rnc import geometry as G
from cqpes.rnc.spec import ParamSpec

DTYPE = jnp.float64


# --------------------------------------------------------------------------- #
# helpers: generic residual maps and their Taylor data
# --------------------------------------------------------------------------- #
def make_taylor(residual_fn):
    """``taylor_fn(flat, c_list) -> (R_0, (R_1, ..., R_n))`` via Taylor mode."""

    def taylor(flat, c_list):
        n = len(c_list) + 1

        def f(t):
            point = flat
            for q, c in enumerate(c_list, start=1):
                point = point + t**q / factorial(q) * c
            return residual_fn(point)

        series = ((1.0,) + (0.0,) * (n - 1),)
        r0, out = jet(f, (jnp.zeros((), DTYPE),), series)

        return r0, tuple(out)

    return taylor


def sine_problem(n_params=3, n_samples=30, seed=0, weighted=True):
    """Smooth, well-conditioned residual map: ``sqrt(w) * (sin(X0) - b)``."""
    rng = np.random.default_rng(seed)
    X = jnp.asarray(rng.normal(size=(n_samples, n_params)))
    b = jnp.asarray(rng.normal(size=n_samples))
    flat = jnp.asarray(rng.normal(size=n_params) * 0.3)

    if weighted:
        w = rng.uniform(0.2, 2.0, size=n_samples)
        sqrt_w = jnp.asarray(np.sqrt(w / w.mean()))
    else:
        sqrt_w = jnp.ones((n_samples,), dtype=DTYPE)

    def residual_fn(flat_params):
        return sqrt_w * (jnp.sin(X @ flat_params) - b)

    return residual_fn, make_taylor(residual_fn), flat, residual_fn(flat)


def defect_scale(residual_fn, flat, cs, t):
    """``||A[theta_K](t)||`` with ``A = J(theta(t))^T rdd(theta(t))``."""
    def f(tau):
        point = flat
        for q, c in enumerate(cs, start=1):
            point = point + tau**q / factorial(q) * c
        return residual_fn(point)

    # second derivative of the residual along the curve, at t
    _, out = jet(f, (jnp.asarray(t, DTYPE),), ((1.0, 0.0, 0.0),))
    rdd = out[1]

    point = flat
    for q, c in enumerate(cs, start=1):
        point = point + t**q / factorial(q) * c

    J = jax.jacrev(residual_fn)(point)

    return float(jnp.linalg.norm(J.T @ rdd))


def build_coefficients(residual_fn, taylor, flat, r, K, lam=0.0, scale=None):
    J = jax.jacrev(residual_fn)(flat)
    s = 1.0 / r.shape[0] if scale is None else scale
    JJ, rhs = G.normal_equations(J, r, s)
    chol = G.factor(G.damped_matrix(JJ, lam))

    return G.rnc_coefficients(taylor, flat, rhs, K=K, chol=chol, scale=s), JJ, rhs, chol, s


# --------------------------------------------------------------------------- #
# generalized Rosenbrock: polynomial-exact reference
# --------------------------------------------------------------------------- #
class RosenbrockReference:
    """``r(theta) = [theta1, A (theta2 - theta1^p / p)]`` (paper Eq. 6), exact."""

    def __init__(self, A=1e2, p=3):
        self.A = float(A)
        self.p = int(p)

    def residual(self, flat):
        th1, th2 = flat[0], flat[1]

        return jnp.stack([th1, self.A * (th2 - th1 ** self.p / self.p)])

    @staticmethod
    def _poly_eval(coeffs, t=0.0):
        out = 0.0

        for c in reversed(coeffs):
            out = out * t + c

        return out

    @staticmethod
    def _poly_deriv(coeffs, k):
        out = list(coeffs)

        for _ in range(k):
            out = [i * out[i] for i in range(1, len(out))] or [0.0]

        return out

    @staticmethod
    def _poly_mul(a, b):
        out = [0.0] * (len(a) + len(b) - 1)

        for i, ai in enumerate(a):
            for j, bj in enumerate(b):
                out[i + j] += ai * bj

        return out

    def curve_polys(self, theta0, cs):
        polys = [[float(theta0[i])] for i in range(2)]

        for q, c in enumerate(cs, start=1):
            for i in range(2):
                while len(polys[i]) <= q:
                    polys[i].append(0.0)
                polys[i][q] += float(c[i]) / factorial(q)

        return polys

    def second_component_poly(self, polys):
        p1 = list(polys[0])

        for _ in range(self.p - 1):
            p1 = self._poly_mul(p1, polys[0])

        scaled = [self.A / self.p * c for c in p1]
        second = [self.A * c for c in polys[1]]

        width = max(len(second), len(scaled))

        second += [0.0] * (width - len(second))
        scaled += [0.0] * (width - len(scaled))

        return [b - s for b, s in zip(second, scaled)]

    def defect(self, theta0, cs, n):
        """``b_n = sum_k C(n-2,k) J_k^T R_{n-k}`` from the exact polynomials."""
        polys = self.curve_polys(theta0, cs)
        comp1 = self.second_component_poly(polys)

        R = []
        for k in range(n + 1):
            R.append(
                np.array(
                    [
                        self._poly_eval(self._poly_deriv(polys[0], k)),
                        self._poly_eval(self._poly_deriv(comp1, k)),
                    ]
                )
            )

        # J(theta(t)) = [[1, 0], [-A theta1(t)^(p-1), A]]
        power = list(polys[0])

        for _ in range(self.p - 2):
            power = self._poly_mul(power, polys[0])

        J_entries = [
            ([1.0], [0.0]),
            ([-self.A * c for c in power], [self.A]),
        ]

        Jk = []
        for k in range(n - 1):
            Jk.append(
                np.array(
                    [
                        [
                            self._poly_eval(self._poly_deriv(J_entries[0][0], k)),
                            self._poly_eval(self._poly_deriv(J_entries[0][1], k)),
                        ],
                        [
                            self._poly_eval(self._poly_deriv(J_entries[1][0], k)),
                            self._poly_eval(self._poly_deriv(J_entries[1][1], k)),
                        ],
                    ]
                )
            )

        b = np.zeros(2)
        for k in range(n - 1):
            b += comb(n - 2, k) * (Jk[k].T @ R[n - k])

        return b


# --------------------------------------------------------------------------- #
# tests
# --------------------------------------------------------------------------- #
class NormalEquationsTest(unittest.TestCase):
    def test_matches_exact_hessian_for_linear_model(self):
        """A linear residual map makes Gauss-Newton the exact Hessian."""
        spec = ParamSpec(widths=(4, 1), activation="linear")
        params = spec.init(jax.random.PRNGKey(0))
        rng = np.random.default_rng(0)
        x = jnp.asarray(rng.normal(size=(12, 4)))
        y = jnp.asarray(rng.normal(size=(12, 1)))
        w = F.normalise_sample_weight(rng.uniform(0.1, 2.0, size=(12, 1)), spec.dtype)

        ne = G.assemble(params, spec, x, y, w)
        flat = spec.to_flat(params)

        def loss_of_flat(v):
            r = F.residual(spec.from_flat(v), spec, x, y, w)

            return 0.5 * jnp.mean(jnp.square(r))

        H = jax.hessian(loss_of_flat)(flat)

        np.testing.assert_allclose(
            np.asarray(ne.JJ), np.asarray(H), rtol=1e-12, atol=1e-14
        )

    def test_chunked_assembly_matches_single_pass(self):
        spec = ParamSpec(widths=(4, 6, 1), activation="tanh")
        params = spec.init(jax.random.PRNGKey(1))
        rng = np.random.default_rng(1)
        x = jnp.asarray(rng.normal(size=(30, 4)))
        y = jnp.asarray(rng.normal(size=(30, 1)))
        w = F.normalise_sample_weight(rng.uniform(0.5, 1.5, size=(30, 1)), spec.dtype)

        full = G.assemble(params, spec, x, y, w)
        chunked = G.assemble(params, spec, x, y, w, chunk_size=7)

        np.testing.assert_allclose(
            np.asarray(chunked.JJ), np.asarray(full.JJ), rtol=1e-12, atol=1e-14
        )
        np.testing.assert_allclose(
            np.asarray(chunked.rhs), np.asarray(full.rhs), rtol=1e-12, atol=1e-14
        )


class DefectOrderTest(unittest.TestCase):
    """The recursion must kill the tangential residual acceleration to O(t^{K-1})."""

    def _orders(self, weighted):
        residual_fn, taylor, flat, r = sine_problem(weighted=weighted)
        res, *_ = build_coefficients(residual_fn, taylor, flat, r, K=4)

        out = {}

        for K in (1, 2, 3, 4):
            a1 = defect_scale(residual_fn, flat, res.c[:K], 1e-2)
            a2 = defect_scale(residual_fn, flat, res.c[:K], 1e-3)
            # log-log slope: log10(|A(t_a)| / |A(t_b)|) with t_a / t_b = 10,
            # i.e. the power law |A(t)| ~ t^(K-1) -> the value is K - 1.
            out[K] = float(np.log10(a1 / a2))

        return out

    def test_orders_unweighted(self):
        orders = self._orders(weighted=False)

        for K in (1, 2, 3, 4):
            with self.subTest(K=K):
                self.assertAlmostEqual(orders[K], K - 1, delta=0.2)

    def test_orders_weighted(self):
        orders = self._orders(weighted=True)

        for K in (1, 2, 3, 4):
            with self.subTest(K=K):
                self.assertAlmostEqual(orders[K], K - 1, delta=0.2)

    def test_rosenbrock_defect_orders(self):
        """On Rosenbrock ``A=1e2`` the K>=3 defect is already at the roundoff
        floor (``|A| ~ 1e-9`` vs ``7e3`` for K=1), so pin the *scaling bound*
        ``|A_K(t)| <= 10 * t^(K-1) * |A_1(t)|`` plus the K=2 decay rate.
        """
        ref = RosenbrockReference(A=1e2, p=3)
        theta0 = jnp.array([1.0, 1.0 / 3.0])
        taylor = make_taylor(ref.residual)

        r = ref.residual(theta0)
        res, *_ = build_coefficients(ref.residual, taylor, theta0, r, K=4)

        # K = 1: no cancellation, the defect does not decay
        a1_big = defect_scale(ref.residual, theta0, res.c[:1], 1e-1)
        a1_small = defect_scale(ref.residual, theta0, res.c[:1], 1e-2)
        self.assertLess(abs(np.log10(a1_big / a1_small)), 0.1)

        # K = 2: |A(t)| ~ t, i.e. a factor 10 per factor 10 in t
        a2_big = defect_scale(ref.residual, theta0, res.c[:2], 1e-1)
        a2_small = defect_scale(ref.residual, theta0, res.c[:2], 1e-2)
        self.assertAlmostEqual(np.log10(a2_big / a2_small), 1.0, delta=0.15)

        # K = 3, 4: bound relative to the un-cancelled defect, and a hard drop
        for K in (3, 4):
            for t in (1e-1, 1e-2):
                with self.subTest(K=K, t=t):
                    a_k = defect_scale(ref.residual, theta0, res.c[:K], t)
                    a_1 = defect_scale(ref.residual, theta0, res.c[:1], t)
                    self.assertLessEqual(a_k, 10.0 * t ** (K - 1) * a_1)

            with self.subTest(K=K, drop="vs K=2"):
                a_k = defect_scale(ref.residual, theta0, res.c[:K], 1e-1)
                a_2 = defect_scale(ref.residual, theta0, res.c[:2], 1e-1)
                self.assertLess(a_k, 1e-5 * a_2)


class AlphaCapTableTest(unittest.TestCase):
    """The cap table must be fail-loud: `alpha_n[n-1]` caps order `n`.

    A too-short table used to be zero-padded, i.e. silently reinterpreted as
    "no caps"; that is how an off-by-one in the config broadcaster stayed
    invisible (see `tests/test_rnc_m3.py::AlphaCapTest`).
    """

    def test_short_table_is_rejected(self):
        residual_fn, taylor, flat, r = sine_problem()
        J = jax.jacrev(residual_fn)(flat)
        s = 1.0 / r.shape[0]
        JJ, rhs = G.normal_equations(J, r, s)
        chol = G.factor(G.damped_matrix(JJ, 1e-8))

        # K = 4 needs 4 entries; 3 are accepted silently before the fix
        with self.assertRaises(ValueError):
            G.rnc_coefficients(
                taylor, flat, rhs, K=4, chol=chol, scale=s,
                alpha_n=[0.0, 1e-6, 1e-6],
            )

    def test_scalar_is_rejected(self):
        residual_fn, taylor, flat, r = sine_problem()
        J = jax.jacrev(residual_fn)(flat)
        s = 1.0 / r.shape[0]
        JJ, rhs = G.normal_equations(J, r, s)
        chol = G.factor(G.damped_matrix(JJ, 1e-8))

        with self.assertRaises(TypeError):
            G.rnc_coefficients(
                taylor, flat, rhs, K=2, chol=chol, scale=s, alpha_n=1e-6
            )

    def test_full_table_still_works(self):
        residual_fn, taylor, flat, r = sine_problem()
        J = jax.jacrev(residual_fn)(flat)
        s = 1.0 / r.shape[0]
        JJ, rhs = G.normal_equations(J, r, s)
        chol = G.factor(G.damped_matrix(JJ, 1e-8))

        res = G.rnc_coefficients(
            taylor, flat, rhs, K=4, chol=chol, scale=s,
            alpha_n=[0.0, 0.0, 1e-6, 1e-6],
        )

        # entry n-1 caps order n: entries 2 and 3 -> orders 3 and 4
        self.assertEqual(sorted(res.gated), [3, 4])


class RecursionMutationTest(unittest.TestCase):
    """Mutation check: the defect-order test must be able to *fail*.

    ``b_n = sum_k C(n-2,k) (dR_k/dtheta)^T R_{n-k}`` -- if the ``k = 1`` term
    (``J_1^T R_{n-1}``, the one that makes ``K >= 3`` different from ``K = 2``)
    is silently dropped, the measured defect order must collapse from
    ``n - 1`` to about ``1``.  This pins the discriminating power of
    ``DefectOrderTest``, so a future refactor cannot make the order test
    vacuous without this one going red too.
    """

    @staticmethod
    def _order(K):
        residual_fn, taylor, flat, r = sine_problem(weighted=False)
        res, *_ = build_coefficients(residual_fn, taylor, flat, r, K=4)
        a1 = defect_scale(residual_fn, flat, res.c[:K], 1e-2)
        a2 = defect_scale(residual_fn, flat, res.c[:K], 1e-3)

        return float(np.log10(a1 / a2))

    def test_orders_degrade_without_the_k1_term(self):
        faithful = {K: self._order(K) for K in (2, 3, 4)}

        for K in (2, 3, 4):
            with self.subTest(K=K, faithful=True):
                self.assertAlmostEqual(faithful[K], K - 1, delta=0.2)

        original = G.comb
        G.comb = lambda n, k: 0 if k == 1 else original(n, k)

        try:
            mutant = {K: self._order(K) for K in (2, 3, 4)}
        finally:
            G.comb = original

        for K in (3, 4):
            with self.subTest(K=K, faithful=False):
                self.assertAlmostEqual(mutant[K], 1.0, delta=0.2)

        self.assertAlmostEqual(mutant[2], faithful[2], delta=1e-12)


class DefectFormulaTest(unittest.TestCase):
    """``b_n`` from the frozen-cotangent VJP vs the polynomial-exact formula."""

    def test_b3_b4_match_polynomial_reference(self):
        ref = RosenbrockReference(A=1e2, p=3)
        theta0 = jnp.array([1.0, 1.0 / 3.0])
        taylor = make_taylor(ref.residual)

        r = ref.residual(theta0)
        res, *_ = build_coefficients(ref.residual, taylor, theta0, r, K=4)

        flat = theta0
        for n, c_n_solved in ((3, res.c[2]), (4, res.c[3])):
            with self.subTest(n=n):
                cs = [np.asarray(c) for c in res.c[: n - 1]]
                expected = ref.defect(np.asarray(flat), cs, n)

                # the loop above must use the same c_1..c_{n-1}
                self.assertEqual(len(cs), n - 1)
                got = np.asarray(
                    G.defect(taylor, flat, [jnp.asarray(c) for c in cs], n, 1.0)
                )
                np.testing.assert_allclose(got, expected, rtol=1e-10, atol=1e-10)
                self.assertTrue(np.all(np.isfinite(np.asarray(c_n_solved))))

    def test_requires_known_coefficients(self):
        residual_fn, taylor, flat, _ = sine_problem(weighted=False)

        with self.assertRaises(ValueError):
            G.defect(taylor, flat, [], 3)

        with self.assertRaises(ValueError):
            G.defect(taylor, flat, [jnp.zeros(3)], 1)


class RecursionTest(unittest.TestCase):
    def test_single_factorisation_solves_every_order(self):
        residual_fn, taylor, flat, r = sine_problem()
        res, JJ, rhs, chol, s = build_coefficients(
            residual_fn, taylor, flat, r, K=4, lam=1e-3
        )

        Gmat = JJ + 1e-3 * np.eye(JJ.shape[0])

        # c_1 solves G c_1 = -rhs_scaled (assemble already applied `scale`)
        np.testing.assert_allclose(
            np.asarray(Gmat @ res.c[0]),
            np.asarray(-rhs),
            rtol=1e-10,
            atol=1e-13,
        )

        for n, (c_n, b_n) in enumerate(zip(res.c[1:], res.b), start=2):
            with self.subTest(n=n):
                np.testing.assert_allclose(
                    np.asarray(Gmat @ c_n),
                    np.asarray(-b_n),
                    rtol=1e-10,
                    atol=1e-13,
                )

    def test_norm_cap_limits_high_orders(self):
        residual_fn, taylor, flat, r = sine_problem()
        J = jax.jacrev(residual_fn)(flat)
        s = 1.0 / r.shape[0]
        JJ, rhs = G.normal_equations(J, r, s)
        chol = G.factor(G.damped_matrix(JJ, 1e-8))

        tight = G.rnc_coefficients(
            taylor, flat, rhs, K=4, chol=chol, scale=s, alpha_n=[0.0, 0.0, 1e-6, 1e-6]
        )

        self.assertTrue(tight.gated, "expected the cap to fire for some order")

        c1 = float(jnp.linalg.norm(tight.c[0]))
        for n in tight.gated:
            self.assertLessEqual(
                float(jnp.linalg.norm(tight.c[n - 1])) / factorial(n),
                1e-6 * c1 * (1 + 1e-12),
            )

    def test_coefficients_reproduce_closed_form_wls(self):
        """Linear model, no damping: ``c_1`` is the weighted least-squares step."""
        spec = ParamSpec(widths=(3, 1), activation="linear")
        params = spec.init(jax.random.PRNGKey(2))
        rng = np.random.default_rng(2)
        X = rng.normal(size=(80, 3))
        y = X @ np.array([1.0, -2.0, 0.5]) + 0.1 * rng.normal(size=80)
        w = rng.uniform(0.05, 2.0, size=(80, 1))

        x = jnp.asarray(X)
        yj = jnp.asarray(y[:, None])
        sw = F.normalise_sample_weight(w, spec.dtype)

        ne = G.assemble(params, spec, x, yj, sw)
        chol = G.factor(ne.JJ)  # lam = 0, J^T W J is SPD here

        def taylor(flat_params, c_list):
            r0, series = F.taylor_residuals(
                spec.from_flat(flat_params),
                spec,
                x,
                yj,
                c_list,
                len(c_list) + 1,
                sw,
            )
            return r0, tuple(series)

        flat = spec.to_flat(params)
        res = G.rnc_coefficients(
            taylor, flat, ne.rhs, K=1, chol=chol, scale=ne.scale
        )

        w_col = np.asarray(sw).reshape(-1)
        # the model is affine: y_hat = X @ W + b, so the design matrix is [X | 1]
        design = np.concatenate([X, np.ones((X.shape[0], 1))], axis=1)
        theta0 = np.concatenate(
            [np.asarray(params["W0"]).reshape(-1), np.asarray(params["b0"]).reshape(-1)]
        )
        wls_step = np.linalg.solve(
            design.T @ (w_col[:, None] * design),
            design.T @ (w_col * (y - design @ theta0)),
        )

        np.testing.assert_allclose(
            np.asarray(res.c[0]), wls_step, rtol=1e-10, atol=1e-12
        )


if __name__ == "__main__":
    unittest.main(verbosity=2)
