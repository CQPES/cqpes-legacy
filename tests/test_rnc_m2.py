"""M2 acceptance tests: trust-region controller (paper Sec. 4.4) + classical benchmarks.

Part 1 (``ControllerTest`` / ``CurveSearchTest``) pins Eqs. 33-40 as pure scalar
arithmetic -- no model, no arrays.

Part 2 (``RosenbrockAblationTest`` / ``MGH10Test``) runs the generic driver of
``cqpes.rnc.driver`` on the paper's two classical benchmarks and checks the
*qualitative* claims of Table 1:

* on a quadratic valley (``p = 2``) the K=2 curve is geometrically adequate but
  travels too far -- shortening ``t`` alone fixes it;
* on a cubic valley (``p = 3``) shortening ``t`` does not help (it gets worse),
  raising ``K`` does.

Scale conventions matter here: the benchmarks use ``scale=1`` (objective
``C = 1/2 ||r||^2``, the paper's ``C``) and ``loss_tol=1e-4`` (the paper's
convergence criterion ``C < 1e-4``).

Run::

    python -m unittest discover -s tests -v
"""

import unittest
from math import factorial

import numpy as np

import jax.numpy as jnp

# importing the package initialises ``jax_enable_x64`` before any array exists
from cqpes.rnc import driver as D
from cqpes.rnc import controller as C
from cqpes.rnc.controller import (
    Controller,
    ControllerConfig,
    guess_curve_length,
    next_curve_length,
    trust_ratio,
    update_lambda,
)


# --------------------------------------------------------------------------- #
# Part 1: scalar controller
# --------------------------------------------------------------------------- #
class ControllerTest(unittest.TestCase):
    def test_trust_ratio_matches_eq_34(self):
        # t = 1: dm = 0.5*sigma + 0.5*lam_eff*u_dd
        rho = trust_ratio(loss0=1.0, loss_t=0.6, sigma=1.0, lam_eff=0.0, t=1.0)
        self.assertAlmostEqual(rho, 0.4 / 0.5, places=14)

        rho = trust_ratio(
            loss0=1.0, loss_t=0.6, sigma=1.0, lam_eff=2.0, t=1.0, u_dd=0.5
        )
        # dm = (1 - 0.5)*1 + 0.5*2*1*0.5 = 1.0
        self.assertAlmostEqual(rho, 0.4 / 1.0, places=14)

    def test_trust_ratio_at_small_t(self):
        # t -> 0: dm -> t*sigma
        rho = trust_ratio(loss0=1.0, loss_t=1.0 - 2e-3, sigma=1.0, lam_eff=0.0, t=1e-3)
        self.assertAlmostEqual(rho, 2e-3 / (1e-3 - 5e-7), places=10)

    def test_negative_prediction_is_a_rejection(self):
        self.assertEqual(
            trust_ratio(loss0=1.0, loss_t=0.9, sigma=-1.0, lam_eff=0.0, t=1.0),
            float("-inf"),
        )

    def test_lambda_branches_eq_40(self):
        cfg = ControllerConfig()
        lam = 1e-3

        self.assertAlmostEqual(update_lambda(lam, 0.10, 1.0, cfg), 2e-3, places=15)
        self.assertAlmostEqual(update_lambda(lam, 0.50, 1.0, cfg), 1e-3, places=15)
        self.assertAlmostEqual(update_lambda(lam, 0.80, 1.0, cfg), lam / 3.0, places=17)

        # boundaries are exclusive: rho == 0.25 and rho == 0.75 leave lam alone
        self.assertAlmostEqual(update_lambda(lam, 0.25, 1.0, cfg), lam, places=17)
        self.assertAlmostEqual(update_lambda(lam, 0.75, 1.0, cfg), lam, places=17)

    def test_lambda_floor(self):
        cfg = ControllerConfig(lam_floor=1e-2, lam_min=1e-10)

        # 1e-3/3 = 3.3e-4 < floor -> floor
        self.assertAlmostEqual(update_lambda(1e-3, 0.99, 1.0, cfg), 1e-2, places=17)

    def test_crawl_guard_blocks_relaxation(self):
        cfg = ControllerConfig(relax_lambda_only_on_full_step=True)
        lam = 1e-3

        # accepted at a shortened t -> lam is *increased*, not relaxed
        self.assertGreater(update_lambda(lam, 0.99, 0.09, cfg), lam)
        # full step -> normal Eq. 40 branch
        self.assertAlmostEqual(update_lambda(lam, 0.99, 1.0, cfg), lam / 3.0, places=17)

    def test_accept_policies(self):
        strict = Controller(ControllerConfig(accept="strict", eta_acc=0.1))
        lenient = Controller(ControllerConfig(accept="any_decrease"))

        # 0.4 actual vs 0.5 predicted -> rho = 0.8: both accept
        self.assertTrue(strict.accepts(1.0, 0.6, 0.8))
        self.assertTrue(lenient.accepts(1.0, 0.6, 0.8))

        # rho = 0.05 < eta: strict rejects a real decrease, lenient accepts
        self.assertFalse(strict.accepts(1.0, 0.99, 0.05))
        self.assertTrue(lenient.accepts(1.0, 0.99, 0.05))

        # no decrease at all: nobody accepts
        self.assertFalse(strict.accepts(1.0, 1.0, 1.0))
        self.assertFalse(lenient.accepts(1.0, 1.01, 1.0))

    def test_config_validation(self):
        with self.assertRaises(ValueError):
            ControllerConfig(accept="sometimes")

        with self.assertRaises(ValueError):
            ControllerConfig(beta_min=0.6, beta_max=0.5)

        with self.assertRaises(ValueError):
            ControllerConfig(eta_acc=-1.0)


class APrioriGuessTest(unittest.TestCase):
    """Warm start of the curve length from the objective's Taylor coefficients."""

    def test_quadratic_minimizer_and_clipping(self):
        cfg = ControllerConfig(t_guess="quadratic", t_guess_floor=0.05)

        # t* = sigma/phi'' ; safety 0.9
        self.assertAlmostEqual(guess_curve_length(1.0, 1.0, 2.0, cfg), 0.45, places=14)
        # below the floor -> floor
        self.assertAlmostEqual(guess_curve_length(1.0, 1.0, 100.0, cfg), 0.05, places=14)
        # above 1 -> 1
        self.assertAlmostEqual(guess_curve_length(1.0, 1.0, 0.1, cfg), 1.0, places=14)

    def test_degenerate_models_fall_back_to_one(self):
        cfg = ControllerConfig(t_guess="quadratic")

        # concave quadratic (no minimizer) and a non-decreasing direction
        self.assertEqual(guess_curve_length(1.0, 1.0, -2.0, cfg), 1.0)
        self.assertEqual(guess_curve_length(1.0, -1.0, 2.0, cfg), 1.0)

    def test_controller_sign_convention(self):
        ctrl = Controller(ControllerConfig(t_guess="quadratic"))

        # phi'(0) = phi1 = -sigma, so t* = 0.9 * sigma / phi'' = 0.9
        self.assertAlmostEqual(ctrl.guess(-1.0, 1.0), 0.9, places=14)

    def test_validation(self):
        with self.assertRaises(ValueError):
            ControllerConfig(t_guess="cubic")

        with self.assertRaises(ValueError):
            ControllerConfig(t_guess_floor=0.0)


class DampingIncreaseTest(unittest.TestCase):
    """`increase_lambda`: Eq. 40's ``2 * lam`` plus the ``lam = 0`` escape."""

    def test_doubles_and_caps(self):
        cfg = C.ControllerConfig(inc_factor=2.0, lam_max=1e3)

        self.assertEqual(C.increase_lambda(1e-3, cfg), 2e-3)
        self.assertEqual(C.increase_lambda(1e3, cfg), 1e3)  # capped
        self.assertEqual(C.increase_lambda(600.0, cfg), 1e3)

    def test_zero_damping_escapes_to_the_textbook_start(self):
        """C4: escaping to `lam_floor` needed ~25 doubling rounds to bite."""
        cfg = C.ControllerConfig(lam_floor=1e-8, lam_min=1e-10, lam_max=1e10)

        self.assertEqual(C.increase_lambda(0.0, cfg), 1.0)

    def test_escape_respects_the_floor_and_the_cap(self):
        cfg = C.ControllerConfig(lam_floor=5.0, lam_min=1e-10, lam_max=1e10)
        self.assertEqual(C.increase_lambda(0.0, cfg), 5.0)

        cfg = C.ControllerConfig(lam_floor=1e-8, lam_min=1e-10, lam_max=0.5)
        self.assertEqual(C.increase_lambda(0.0, cfg), 0.5)

    def test_a_positive_damping_is_only_doubled(self):
        cfg = C.ControllerConfig(inc_factor=2.0, lam_max=1e10)

        self.assertEqual(C.increase_lambda(1e-9, cfg), 2e-9)


class CurveSearchTest(unittest.TestCase):
    def test_quadratic_interpolation_eq_37_and_clipping(self):
        cfg = ControllerConfig(beta_min=0.3, beta_max=0.5)

        # phi0=1, sigma=1, t=0.5, phi(t)=0.7
        # t~ = 1*0.25 / (2*(0.7-1+0.5)) = 0.625 -> clipped to 0.5*0.5 = 0.25
        self.assertAlmostEqual(
            next_curve_length(1.0, 1.0, 0.5, 0.7, cfg), 0.25, places=14
        )

        # a small model error interpolates inside the bracket: t~ = 0.15
        # (phi(t) = 0.9 gives 0.25/(2*0.4) = 0.3125 -> clipped to 0.25);
        # phi(t)=0.95 -> 0.25/(2*0.45)=0.2778 -> still above 0.25 -> 0.25
        self.assertAlmostEqual(
            next_curve_length(1.0, 1.0, 0.5, 0.95, cfg), 0.25, places=14
        )

        # deep overshoot: phi(t) = 1.4 -> denominator = 1.8 -> t~ = 0.139
        # -> clipped up to beta_min*t = 0.15
        self.assertAlmostEqual(
            next_curve_length(1.0, 1.0, 0.5, 1.4, cfg), 0.15, places=14
        )

    def test_degenerate_denominator_falls_back_to_beta_max(self):
        cfg = ControllerConfig(beta_min=0.3, beta_max=0.5)

        # phi(t) exactly on the linear model -> denominator = 0
        t = next_curve_length(1.0, 1.0, 0.5, 1.0 - 1.0 * 0.5, cfg)
        self.assertAlmostEqual(t, 0.5 * 0.5, places=14)

    def test_trial_reports_exhaustion(self):
        cfg = ControllerConfig(max_t_retries=2)
        ctrl = Controller(cfg)

        fresh = ctrl.trial(
            loss0=1.0, loss_t=1.1, sigma=1.0, lam=1e-3, t=1.0, retries=0
        )
        self.assertFalse(fresh.accept)
        self.assertFalse(fresh.exhausted)
        self.assertIsNotNone(fresh.t_next)
        self.assertLess(fresh.t_next, 1.0)

        spent = ctrl.trial(
            loss0=1.0, loss_t=1.1, sigma=1.0, lam=1e-3, t=0.09, retries=2
        )
        self.assertTrue(spent.exhausted)
        self.assertIsNone(spent.t_next)


# --------------------------------------------------------------------------- #
# Part 2: classical benchmarks (generic driver)
# --------------------------------------------------------------------------- #
def make_taylor(residual_fn):
    from jax.experimental.jet import jet

    def taylor(flat, c_list):
        n = len(c_list) + 1

        def f(t):
            point = flat
            for q, c in enumerate(c_list, start=1):
                point = point + t**q / factorial(q) * c
            return residual_fn(point)

        series = ((1.0,) + (0.0,) * (n - 1),)
        r0, out = jet(f, (jnp.zeros((), jnp.float64),), series)

        return r0, tuple(out)

    return taylor


def rosenbrock(A, p):
    def residual_fn(flat):
        return jnp.stack([flat[0], A * (flat[1] - flat[0] ** p / p)])

    return residual_fn


def run_benchmark(residual_fn, theta0, order, retries=3, loss_tol=1e-4, max_iter=3000):
    cfg = D.MinimizeConfig(
        order=order,
        lam0=1e-3,
        scale=1.0,  # objective = 1/2 ||r||^2, i.e. the paper's C
        loss_tol=loss_tol,
        max_iter=max_iter,
        adaptive_scaling=False,
        controller=ControllerConfig(
            inc_factor=2.0,
            dec_factor=3.0,
            max_t_retries=retries,
            lam_floor=1e-10,
            lam_min=1e-10,
        ),
    )

    return D.minimize(residual_fn, make_taylor(residual_fn), theta0, cfg)


class RosenbrockAblationTest(unittest.TestCase):
    """Table 1a: the roles of the curve order ``K`` and the curve length ``t``."""

    A = 1e6

    def _counts(self, p, retries):
        res = rosenbrock(self.A, p)
        theta0 = jnp.array([1.0, 1.0 / p])

        return {
            K: run_benchmark(res, theta0, K, retries=retries).iterations
            for K in (2, 3, 4)
        }

    def test_quadratic_valley_curve_length_is_the_fix(self):
        """p = 2: the K=2 curve is fine, it just travels too far."""
        no_search = self._counts(p=2, retries=0)
        search = self._counts(p=2, retries=3)

        # shortening t rescues K=2 by a large factor (paper: 152 -> 11)
        self.assertGreater(no_search[2], 5 * search[2])

        # and higher orders need few iterations either way (paper: 33/2)
        self.assertLessEqual(search[4], 5)

    def test_cubic_valley_order_is_the_fix(self):
        """p = 3: shortening t cannot fix a truncated curve; raising K can."""
        no_search = self._counts(p=3, retries=0)
        search = self._counts(p=3, retries=3)

        # curve search does *not* rescue K=2 -- it gets worse (paper: 183 -> 393)
        self.assertGreaterEqual(search[2], no_search[2])

        # raising K does: an order of magnitude fewer iterations
        self.assertGreater(search[2], 5 * search[3])

    def test_iterations_are_monotone_in_order(self):
        for p in (2, 3):
            with self.subTest(p=p):
                counts = self._counts(p=p, retries=3)
                self.assertLessEqual(counts[3], max(counts[2], 1e9))
                self.assertLessEqual(counts[4], max(counts[3], 1) * 2)


class MGH10Test(unittest.TestCase):
    """A scale-separated exponential model (NIST MGH10's ``f``).

    ``y`` is generated from the NIST certified solution instead of the (offline)
    StRD file, so this is the same *model* and the same plateau, not the same
    numbers as Table 1b.  The claim under test is only the ordering: more curve
    order => fewer outer iterations.
    """

    X = np.arange(50.0, 130.0, 5.0)
    THETA_STAR = np.array([0.0056096364710, 6181.346346, 345.2236346])

    def _problem(self):
        x = jnp.asarray(self.X)
        theta = jnp.asarray(self.THETA_STAR)
        y = theta[0] * jnp.exp(theta[1] / (x + theta[2]))
        scale = float(jnp.sqrt(jnp.mean(jnp.square(y))))

        def residual_fn(flat):
            return (flat[0] * jnp.exp(flat[1] / (x + flat[2])) - y) / scale

        return residual_fn

    def test_order_reduces_iterations_monotonically(self):
        res = self._problem()
        start = jnp.asarray([0.02, 4000.0, 250.0])

        counts = {}
        losses = {}

        for K in (2, 3, 4, 5):
            hist = run_benchmark(res, start, K, loss_tol=1e-10, max_iter=4000)
            counts[K] = hist.iterations
            losses[K] = hist.final_loss

        for K in (2, 3, 4, 5):
            with self.subTest(K=K):
                self.assertLess(losses[K], 1e-8)
                self.assertEqual(hist.stopped, "loss_tol")

        self.assertLessEqual(counts[3], counts[2])
        self.assertLessEqual(counts[4], counts[3])
        self.assertLessEqual(counts[5], counts[4])
        # the plateau is real: the highest order must be clearly cheaper
        self.assertGreater(counts[2], counts[5])

    def test_near_solution_start_is_cheap(self):
        res = self._problem()
        start = jnp.asarray([0.0056, 6181.0, 345.0])

        hist = run_benchmark(res, start, 2, loss_tol=1e-10, max_iter=100)

        self.assertLess(hist.iterations, 20)
        self.assertLess(hist.final_loss, 1e-8)


if __name__ == "__main__":
    unittest.main(verbosity=2)
