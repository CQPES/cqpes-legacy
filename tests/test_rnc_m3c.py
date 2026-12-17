"""M3 (third slice): the ``"rnc-lm"`` config schema.

Two parsing modes, because ``TrainConfig.from_json`` serves hand-written configs
and workspace snapshots alike:

* ``strict=True``  -- training: unknown / removed / unsupported fields are errors;
* ``strict=False`` -- ``export``/``test``/``transfer`` reading an old snapshot:
  everything unusable is dropped with a ``DeprecationWarning``.

The field rules are: keep unchanged names, rename the ones whose meaning survived
(``jacobian_max_num_rows`` -> ``gn_chunk``, ``lambda_min`` -> ``lambda_floor``),
hard-error on the ones that lost their meaning (``fd_h_rel``).

Run::

    python -m unittest discover -s tests -v
"""

import json
import os
import tempfile
import unittest
import warnings

from cqpes.rnc.config import RNCConfig
from cqpes.rnc.controller import ControllerConfig
from cqpes.rnc.driver import MinimizeConfig

#: the block documented for v2.4 (README "rnc-lm" example + transfer example)
LEGACY_BLOCK = {
    "adaptive_scaling": True,
    "fletcher": False,
    "solve_method": "solve",
    "jacobian_max_num_rows": 500,
    "step_control": "trust_ratio",
    "rnc_order": 4,
    "eta_acc": 0.1,
    "max_t_retries": 3,
    "fd_h_rel": 1e-05,
    "alpha_ga": 0.75,
    "lambda_min": 1e-08,
}


def _parse(raw, strict):
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        cfg = RNCConfig.from_dict(raw, strict=strict)

    return cfg, [str(w.message) for w in caught]


class DefaultsTest(unittest.TestCase):
    def test_matches_engine_defaults(self):
        cfg = RNCConfig()
        mini = cfg.to_minimize()
        default = MinimizeConfig()

        self.assertEqual(mini.order, default.order)
        self.assertEqual(mini.lam0, default.lam0)
        self.assertEqual(mini.fletcher, default.fletcher)
        self.assertEqual(mini.adaptive_scaling, default.adaptive_scaling)
        self.assertEqual(mini.scale, default.scale)
        self.assertEqual(mini.alpha_n, default.alpha_n)
        self.assertEqual(mini.controller, default.controller)

        # `jit` is a Trainer feature (the generic driver cannot trace its
        # Python control flow), so the engine defaults to compiling while the
        # bare `MinimizeConfig` does not.
        self.assertTrue(mini.jit)
        self.assertFalse(default.jit)

    def test_roundtrip_is_canonical(self):
        cfg = RNCConfig(rnc_order=3, accept="any_decrease", gn_chunk=64)
        dumped = cfg.to_dict()

        for legacy in ("jacobian_max_num_rows", "lambda_min", "alpha_ga", "fd_h_rel"):
            self.assertNotIn(legacy, dumped)

        self.assertEqual(RNCConfig.from_dict(dumped), cfg)

    def test_to_minimize_wires_everything(self):
        cfg = RNCConfig(
            rnc_order=4,
            accept="any_decrease",
            eta_acc=0.2,
            beta_min=0.2,
            beta_max=0.4,
            max_t_retries=2,
            inc_factor=4.0,
            dec_factor=5.0,
            lambda_floor=1e-6,
            lambda_hard_min=1e-12,
            lambda_max=1e8,
            lam0=1e-2,
            adaptive_scaling=False,
            fletcher=True,
            gn_scale=1.0,
            alpha_gn=(0.0, 0.5, 0.5, 0.0),
        )
        mini = cfg.to_minimize()

        self.assertEqual(mini.order, 4)
        self.assertEqual(mini.lam0, 1e-2)
        self.assertFalse(mini.adaptive_scaling)
        self.assertTrue(mini.fletcher)
        self.assertEqual(mini.scale, 1.0)
        self.assertEqual(tuple(mini.alpha_n), (0.0, 0.5, 0.5, 0.0))
        self.assertEqual(
            mini.controller,
            ControllerConfig(
                accept="any_decrease",
                eta_acc=0.2,
                beta_min=0.2,
                beta_max=0.4,
                max_t_retries=2,
                inc_factor=4.0,
                dec_factor=5.0,
                lam_floor=1e-6,
                lam_min=1e-12,
                lam_max=1e8,
            ),
        )


class ParsingTest(unittest.TestCase):
    def test_legacy_block_in_lenient_mode(self):
        cfg, messages = _parse(LEGACY_BLOCK, strict=False)

        self.assertEqual(cfg.rnc_order, 4)
        self.assertEqual(cfg.gn_chunk, 500)
        self.assertEqual(cfg.lambda_floor, 1e-08)
        # alpha_ga applied to order 2 only: index 1 of a length-K table
        self.assertEqual(cfg.alpha_gn, (0.0, 0.75, 0.0, 0.0))
        # fd_h_rel dropped, solve_method ignored, three renames, and the jit
        # fallback (the legacy gate is a positive cap, which jit cannot honour)
        self.assertEqual(len(messages), 6)
        self.assertTrue(any("falling back to jit=False" in m for m in messages))
        self.assertFalse(cfg.jit)
        self.assertTrue(any("fd_h_rel" in m for m in messages))
        self.assertTrue(any("solve_method" in m for m in messages))

    def test_legacy_block_in_strict_mode_names_the_offending_field(self):
        with self.assertRaises(ValueError) as ctx:
            _parse(LEGACY_BLOCK, strict=True)

        self.assertIn("fd_h_rel", str(ctx.exception))

    def test_removed_field_only_fails_in_strict_mode(self):
        cfg, messages = _parse({"fd_h_rel": 1e-3, "rnc_order": 2}, strict=False)

        self.assertEqual(cfg.rnc_order, 2)
        self.assertTrue(any("fd_h_rel" in m for m in messages))

    def test_unknown_field(self):
        with self.assertRaises(ValueError):
            _parse({"rnc_order": 2, "mystery": 1}, strict=True)

        cfg, messages = _parse({"rnc_order": 2, "mystery": 1}, strict=False)

        self.assertEqual(cfg.rnc_order, 2)
        self.assertTrue(any("mystery" in m for m in messages))

    def test_canonical_name_wins_over_alias(self):
        cfg, messages = _parse(
            {"lambda_min": 1e-2, "lambda_floor": 1e-4}, strict=True
        )

        self.assertEqual(cfg.lambda_floor, 1e-4)
        self.assertTrue(any("wins" in m for m in messages))

    def test_step_control_trust_ratio_is_silent(self):
        cfg, messages = _parse({"step_control": "trust_ratio"}, strict=True)

        self.assertEqual(messages, [])

    def test_classic_step_control_is_rejected_when_training(self):
        with self.assertRaises(ValueError) as ctx:
            _parse({"step_control": "classic"}, strict=True)

        self.assertIn("lm", str(ctx.exception))

        cfg, messages = _parse({"step_control": "classic"}, strict=False)

        self.assertEqual(cfg.rnc_order, 2)
        self.assertTrue(any("classic" in m for m in messages))

    def test_alpha_ga_alias_works_for_every_order(self):
        """B2: the legacy K=2 gate must not IndexError on short cap lists."""
        for order in range(1, 7):
            with self.subTest(order=order):
                cfg, messages = _parse(
                    {"rnc_order": order, "alpha_ga": 0.75}, strict=True
                )

                self.assertEqual(cfg.rnc_order, order)
                # caps[n-1] applies to order n, so the legacy value sits at
                # index 1; the table itself is normalised to `order` entries
                self.assertEqual(len(cfg.alpha_gn), order)

                if order == 1:  # K = 1 has no c_2: the gate is inert
                    self.assertEqual(sum(1 for v in cfg.alpha_gn if v), 0)
                else:
                    self.assertEqual(cfg.alpha_gn[1], 0.75)
                    self.assertEqual(sum(1 for v in cfg.alpha_gn if v), 1)
                self.assertTrue(any("alpha_ga" in m for m in messages))

    def test_alpha_ga_alias_does_not_mask_the_fd_h_rel_error(self):
        """B2: the friendly 'removed field' error must still be reachable."""
        with self.assertRaises(ValueError) as ctx:
            _parse({"rnc_order": 2, "alpha_ga": 0.75, "fd_h_rel": 1e-5}, strict=True)

        self.assertIn("fd_h_rel", str(ctx.exception))

    def test_scalar_alpha_gn_broadcasts_to_the_full_table(self):
        """C1: `caps[n-1]` caps order `n`, so the table needs `order` entries
        (the old broadcast produced ``order - 1`` and silently dropped the cap
        of the *highest* order -- and for the default order 2 it produced a
        single entry on the placeholder, i.e. a no-op)."""
        for order in range(1, 7):
            with self.subTest(order=order):
                cfg, _ = _parse({"rnc_order": order, "alpha_gn": 1.5}, strict=True)

                self.assertEqual(cfg.alpha_gn, (1.5,) * max(order, 1))
                self.assertEqual(len(cfg.alpha_gn), order)

    def test_single_entry_sequence_is_read_as_the_scalar(self):
        """C5: a 1-element list used to land on the placeholder and do nothing."""
        cfg, messages = _parse({"rnc_order": 3, "alpha_gn": [0.75]}, strict=True)

        self.assertEqual(cfg.alpha_gn, (0.75, 0.75, 0.75))
        self.assertTrue(any("1-element sequence" in m for m in messages))

    def test_short_and_long_sequences_are_normalised_with_a_warning(self):
        """C5: padding / truncation is announced, never silent."""
        cfg, messages = _parse({"rnc_order": 4, "alpha_gn": [0.0, 0.5]}, strict=True)

        self.assertEqual(cfg.alpha_gn, (0.0, 0.5, 0.0, 0.0))
        self.assertTrue(any("has 2 entries" in m and "Padding" in m for m in messages))

        cfg, messages = _parse(
            {"rnc_order": 2, "alpha_gn": [0.0, 0.5, 0.0, 0.0]}, strict=True
        )

        self.assertEqual(cfg.alpha_gn, (0.0, 0.5))
        self.assertTrue(any("Ignoring the extra entries" in m for m in messages))

    def test_direct_construction_matches_from_dict(self):
        """R1: `RNCConfig(alpha_gn=0.75)` must behave like the parsed form.

        `__post_init__` used to iterate the raw field, so a directly
        constructed config raised `TypeError: 'float' object is not iterable`
        while `from_dict` accepted the same value.
        """
        cases = (
            {"rnc_order": 3, "alpha_gn": 0.75},
            {"rnc_order": 3, "alpha_gn": (0.75, 0.75, 0.75)},
            {"rnc_order": 3, "alpha_gn": (0.0, 0.75)},
            {"rnc_order": 4, "alpha_gn": (0.0, 0.75, 0.25, 0.5)},
            {"rnc_order": 2, "alpha_gn": 0.0},
        )

        for raw in cases:
            with self.subTest(raw=raw):
                with warnings.catch_warnings():
                    warnings.simplefilter("ignore")
                    direct = RNCConfig(**raw)
                    parsed = RNCConfig.from_dict(raw, strict=True)

                self.assertEqual(direct, parsed)
                self.assertEqual(len(direct.alpha_gn), raw["rnc_order"])
                self.assertEqual(direct.jit, parsed.jit)

    def test_order_one_never_needs_the_jit_fallback(self):
        """E5: K = 1 has no c_2, so a cap cannot do anything there."""
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            cfg = RNCConfig(rnc_order=1, alpha_gn=0.75)

        self.assertTrue(cfg.jit)
        self.assertEqual(len(caught), 0)

        # a positive *placeholder* (index 0) is meaningless at any order
        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            cfg = RNCConfig(rnc_order=3, alpha_gn=(0.75, 0.0, 0.0))

        self.assertTrue(cfg.jit)
        self.assertEqual(len(caught), 0)

    def test_a_parsed_config_is_always_trainable(self):
        """F1: the config's `jit` fallback and `_ensure_jit` share one predicate.

        Both cases below parsed cleanly (no warning, `jit` left on) and then
        raised on the first epoch: the config only counts caps for orders
        ``n >= 2``, the trainer counted every positive entry.  Any config that
        parses must be trainable -- that is the property, not the internals.
        """
        import numpy as np

        from cqpes.rnc.spec import ParamSpec
        from cqpes.rnc.trainer import Trainer

        rng = np.random.default_rng(0)
        spec = ParamSpec(widths=(2, 8, 1))
        x = rng.normal(size=(200, 2))
        y = np.sin(2.0 * x[:, :1])

        for kwargs in (
            {"rnc_order": 1, "alpha_gn": 0.75},  # 1: no c_2 to cap
            {"rnc_order": 3, "alpha_gn": (0.5, 0.0, 0.0)},  # placeholder only
            {"rnc_order": 2, "alpha_gn": (0.0, 0.5)},  # real gating
            {"rnc_order": 3, "alpha_gn": (0.0, 0.0, 0.0)},  # explicitly none
            {"rnc_order": 4, "alpha_gn": (0.0, 0.0, 0.5, 0.0)},
        ):
            with self.subTest(kwargs=kwargs):
                cfg = RNCConfig(**kwargs)
                trainer = Trainer(spec, x, y, cfg=cfg.to_minimize())
                state, logs = trainer.fit(trainer.initial_state(), epochs=1)

                self.assertEqual(len(logs), 1)
                self.assertTrue(np.all(np.isfinite(np.asarray(state.flat))))

    def test_non_numeric_caps_are_rejected_clearly(self):
        """E6: numpy scalars work, str/bool/garbage get a readable error."""
        import numpy as np

        cfg = RNCConfig(rnc_order=3, alpha_gn=np.int64(1))

        self.assertEqual(cfg.alpha_gn, (1.0, 1.0, 1.0))

        for bad in ("0.5", True, object(), [0.0, "x"], [0.0, True]):
            with self.subTest(bad=bad):
                with self.assertRaises(TypeError) as ctx:
                    RNCConfig(rnc_order=3, alpha_gn=bad)

                message = str(ctx.exception)
                self.assertIn("alpha_gn", message)
                self.assertNotIn("could not convert", message)

    def test_jit_steps_aside_for_alpha_gn_and_fletcher(self):
        """C2: `jit` is a speed switch; it must not make a field unusable."""
        for raw in ({"fletcher": True}, {"alpha_gn": 0.5}):
            with self.subTest(raw=raw):
                cfg, messages = _parse(raw, strict=True)

                self.assertFalse(cfg.jit)
                self.assertTrue(any("falling back to jit=False" in m for m in messages))

        # an all-zero table disables the gating, so jit may stay on
        cfg, messages = _parse({"alpha_gn": 0.0}, strict=True)

        self.assertTrue(cfg.jit)
        self.assertEqual(messages, [])

        # ... and an explicit `jit: false` is silent
        cfg, messages = _parse({"fletcher": True, "jit": False}, strict=True)

        self.assertFalse(cfg.jit)
        self.assertEqual(messages, [])

    def test_empty_and_missing_blocks(self):
        for raw in (None, {}):
            self.assertEqual(RNCConfig.from_dict(raw), RNCConfig())

    def test_from_json_file(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "train.json")

            with open(path, "w") as f:
                json.dump({"rnc-lm": {"rnc_order": 3, "gn_chunk": 128}}, f)

            cfg = RNCConfig.from_json_file(path)

            self.assertEqual(cfg.rnc_order, 3)
            self.assertEqual(cfg.gn_chunk, 128)

            # the dataclass-field spelling is accepted too (asdict snapshots)
            with open(path, "w") as f:
                json.dump({"rnc_lm": {"rnc_order": 5}}, f)

            self.assertEqual(RNCConfig.from_json_file(path).rnc_order, 5)


class ValidationTest(unittest.TestCase):
    def test_order_bounds(self):
        for order in (0, 7, -1, 2.5, "2"):
            with self.subTest(order=order):
                with self.assertRaises(ValueError):
                    RNCConfig(rnc_order=order)  # type: ignore[arg-type]

        for order in (1, 2, 3, 4, 5, 6):
            self.assertEqual(RNCConfig(rnc_order=order).rnc_order, order)

    def test_beta_bounds(self):
        with self.assertRaises(ValueError):
            RNCConfig(beta_min=0.6, beta_max=0.5)

        with self.assertRaises(ValueError):
            RNCConfig(beta_min=0.0, beta_max=0.5)

        with self.assertRaises(ValueError):
            RNCConfig(beta_min=0.3, beta_max=1.0)

    def test_lambda_bound_ordering(self):
        with self.assertRaises(ValueError):
            RNCConfig(lambda_hard_min=1e-2, lambda_floor=1e-8)

        with self.assertRaises(ValueError):
            RNCConfig(lambda_floor=1e12, lambda_max=1e10)

    def test_misc(self):
        with self.assertRaises(ValueError):
            RNCConfig(accept="always")

        with self.assertRaises(ValueError):
            RNCConfig(eta_acc=-1.0)

        with self.assertRaises(ValueError):
            RNCConfig(inc_factor=1.0)

        with self.assertRaises(ValueError):
            RNCConfig(gn_chunk=0)

        with self.assertRaises(ValueError):
            RNCConfig(gn_scale=0.0)

        with self.assertRaises(ValueError):
            RNCConfig(alpha_gn=(0.0, -1.0))

        with self.assertRaises(ValueError):
            RNCConfig(lam0=-1e-3)


class TrainConfigWiringTest(unittest.TestCase):
    """`TrainConfig.from_json` parses "rnc-lm" into the *new* schema."""

    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.tmp = self._tmp.name

    def tearDown(self):
        self._tmp.cleanup()

    def _write(self, block, name="train.json"):
        path = os.path.join(self.tmp, name)

        with open(path, "w") as f:
            json.dump({"data": self.tmp, "workdir": self.tmp, **block}, f)

        return path

    def test_rnc_block_becomes_rnc_config(self):
        from cqpes.rnc.config import RNCConfig
        from cqpes.types.train import TrainConfig

        path = self._write({"rnc-lm": {"rnc_order": 4, "gn_chunk": 128}})
        cfg = TrainConfig.from_json(path)

        self.assertIsInstance(cfg.rnc_lm, RNCConfig)
        self.assertEqual(cfg.rnc_lm.rnc_order, 4)
        self.assertEqual(cfg.rnc_lm.gn_chunk, 128)
        self.assertIsNone(cfg.lm)  # the legacy engine is not in play

    def test_strict_flag_is_threaded_through(self):
        from cqpes.types.train import TrainConfig

        path = self._write({"rnc-lm": {"fd_h_rel": 1e-5, "rnc_order": 2}})

        with self.assertRaises(ValueError) as ctx:
            TrainConfig.from_json(path, strict_rnc=True)

        self.assertIn("fd_h_rel", str(ctx.exception))

        with warnings.catch_warnings(record=True) as caught:
            warnings.simplefilter("always")
            cfg = TrainConfig.from_json(path, strict_rnc=False)

        self.assertEqual(cfg.rnc_lm.rnc_order, 2)
        self.assertTrue(any("fd_h_rel" in str(w.message) for w in caught))

    def test_mutual_exclusion_and_empty_blocks(self):
        from cqpes.types.train import TrainConfig

        path = self._write({"lm": {"solve_method": "solve"}, "rnc-lm": {"rnc_order": 2}})

        with self.assertRaises(ValueError):
            TrainConfig.from_json(path)

        # empty dicts are treated as absent (v2.4 behaviour kept)
        path = self._write({"lm": {}, "rnc-lm": {}, "workdir": self.tmp})

        cfg = TrainConfig.from_json(path)

        self.assertIsNone(cfg.rnc_lm)
        self.assertIsNotNone(cfg.lm)

    def test_snapshot_roundtrip_uses_canonical_names(self):
        from dataclasses import asdict

        from cqpes.rnc.config import RNCConfig
        from cqpes.types.train import TrainConfig

        cfg = TrainConfig(
            data=self.tmp, workdir=self.tmp, lm=None, rnc_lm=RNCConfig(rnc_order=3)
        )
        snapshot = os.path.join(self.tmp, "snapshot.json")

        with open(snapshot, "w") as f:
            json.dump(asdict(cfg), f)

        with open(snapshot) as f:
            dumped = json.load(f)

        self.assertIn("rnc_lm", dumped)  # asdict uses the dataclass field name
        self.assertNotIn("fd_h_rel", dumped["rnc_lm"])

        back = TrainConfig.from_json(snapshot, strict_rnc=False)

        self.assertEqual(back.rnc_lm.rnc_order, 3)

    def test_transfer_accepts_rnc_lm_with_the_new_schema(self):
        from cqpes.rnc.config import RNCConfig
        from cqpes.types.transfer import TransferConfig

        path = os.path.join(self.tmp, "transfer.json")

        with open(path, "w") as f:
            json.dump(
                {
                    "parent": self.tmp,
                    "data": self.tmp,
                    "workdir": self.tmp,
                    "rnc-lm": {"rnc_order": 3, "lam0": 1e-2},
                },
                f,
            )

        cfg = TransferConfig.from_json(path)

        self.assertIsInstance(cfg.rnc_lm, RNCConfig)
        self.assertEqual(cfg.rnc_lm.rnc_order, 3)
        self.assertIsNone(cfg.lm)

        # ... and the legacy schema is not smuggled in through it
        with open(path, "w") as f:
            json.dump(
                {
                    "parent": self.tmp,
                    "data": self.tmp,
                    "workdir": self.tmp,
                    "rnc-lm": {"rnc_order": 2, "fd_h_rel": 1e-5},
                },
                f,
            )

        with self.assertRaises(ValueError):
            TransferConfig.from_json(path)

    def test_transfer_still_accepts_lm(self):
        from cqpes.types.transfer import TransferConfig

        path = os.path.join(self.tmp, "transfer.json")

        with open(path, "w") as f:
            json.dump(
                {
                    "parent": self.tmp,
                    "data": self.tmp,
                    "workdir": self.tmp,
                    "lm": {"solve_method": "solve"},
                },
                f,
            )

        cfg = TransferConfig.from_json(path)

        self.assertIsNotNone(cfg.lm)
        self.assertIsNone(cfg.rnc_lm)

    def test_transfer_needs_exactly_one_engine(self):
        from cqpes.types.transfer import TransferConfig

        path = os.path.join(self.tmp, "transfer.json")

        for block in ({}, {"lm": {"solve_method": "solve"}, "rnc-lm": {"rnc_order": 2}}):
            with open(path, "w") as f:
                json.dump(
                    {"parent": self.tmp, "data": self.tmp, "workdir": self.tmp, **block},
                    f,
                )

            with self.subTest(block=block):
                with self.assertRaises(ValueError):
                    TransferConfig.from_json(path)


if __name__ == "__main__":
    unittest.main(verbosity=2)
