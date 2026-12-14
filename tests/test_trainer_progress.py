"""The per-epoch stdout line of the JAX trainer.

The 2.x engine ran through Keras ``fit(..., verbose=2)`` and therefore printed
one line per epoch.  Replacing it with the JAX ``TrainingSession`` (v3.0.0)
dropped that output, leaving only the banner and the final ``[ RESULT ]`` --
these tests pin the line down again, including the ``*`` improvement marker.

Run::

    python -m unittest discover -s tests -v
"""

import contextlib
import io
import re
import unittest
from unittest.mock import patch

import numpy as np

from cqpes.rnc import driver as D
from cqpes.rnc.spec import ParamSpec
from cqpes.rnc.trainer import TrainingSession
from cqpes.types.train import NetworkConfig

EPOCH_HEAD = re.compile(r"^\s+\[  EPOCH   \] +\d+/\d+ - ")


def _metrics(value):
    return re.compile(rf" - {re.escape(value)}: \d\.\d{{4}}e[+-]\d+")


# the metric block the 2.x Keras ``verbose=2`` line carried, in that order
TRAIN_METRICS = ("loss", "mse", "E_MAE(meV)", "E_RMSE(meV)", "wmse")
VAL_METRICS = tuple("val_" + m for m in TRAIN_METRICS)
TAIL_FIELDS = ("trials", "damp", "t")


def _spec():
    return ParamSpec.from_network_config(
        NetworkConfig(layers=[8, 8], activation="tanh"), input_dim=5
    )


def _data(spec, n=200, seed=0):
    rng = np.random.default_rng(seed)
    x = rng.normal(size=(n, spec.input_dim))
    y = 0.4 * np.tanh(x[:, :1]) + 0.05 * np.cos(x[:, 1:2])

    return x, y


def _run(progress, epochs=4, with_valid=True):
    spec = _spec()
    x, y = _data(spec)
    train_idx = np.arange(0, 140)
    valid_idx = np.arange(140, 180) if with_valid else None

    session = TrainingSession(
        spec,
        x,
        y,
        train_idx=train_idx,
        valid_idx=valid_idx,
        test_idx=np.arange(180, 200),
        cfg=D.MinimizeConfig(order=2, lam0=1e-3),
        workdir=None,
        epochs=epochs,
        save_checkpoints=False,
        e_unit=1000.0,          # meV per scaled unit -> E_MAE(meV) is logged
        progress=progress,
    )

    buffer = io.StringIO()

    with contextlib.redirect_stdout(buffer):
        session.run()

    return [line for line in buffer.getvalue().splitlines() if line.strip()]


class EpochProgressTest(unittest.TestCase):
    def test_one_line_per_epoch_with_valid(self):
        lines = _run(progress=True)

        self.assertEqual(len(lines), 4)

        for line in lines:
            self.assertRegex(line, EPOCH_HEAD)

            for name in TRAIN_METRICS + VAL_METRICS:
                self.assertRegex(line, _metrics(name))

            for name in TAIL_FIELDS:
                self.assertIn(f" - {name}: ", line)

    def test_metric_order_matches_the_2x_line(self):
        line = _run(progress=True)[0]
        names = TRAIN_METRICS + VAL_METRICS
        positions = [line.index(f" - {name}: ") for name in names]

        self.assertEqual(positions, sorted(positions))

    def test_without_validation_split(self):
        lines = _run(progress=True, with_valid=False)

        self.assertEqual(len(lines), 4)

        for line in lines:
            for name in TRAIN_METRICS:
                self.assertRegex(line, _metrics(name))

            self.assertNotIn("val_", line)

    def test_improvement_marker(self):
        lines = _run(progress=True)

        # the first epoch always improves on ``inf``; the marker must be there
        self.assertTrue(lines[0].rstrip().endswith("*"))
        # and at least one more line carries it (the run keeps improving here)
        self.assertGreaterEqual(sum(line.rstrip().endswith("*") for line in lines), 1)

    def test_progress_can_be_switched_off(self):
        self.assertEqual(_run(progress=False), [])

    def test_epoch_counter_runs_to_the_budget(self):
        lines = _run(progress=True, epochs=3)
        counters = [re.search(r"\d+/\d+", line).group(0) for line in lines]

        self.assertEqual(counters, ["1/3", "2/3", "3/3"])


if __name__ == "__main__":
    unittest.main()
