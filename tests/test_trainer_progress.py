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

EPOCH_LINE = re.compile(
    r"^\s+\[  EPOCH   \] +\d+/\d+  loss=\d\.\d{4}e[+-]\d+"
    r"(  val=\d\.\d{4}e[+-]\d+)?  trials=\d+  damp=\d\.\de[+-]\d+  t=\d+\.\d\ds"
    r"(  \*)?\s*$"
)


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
            self.assertRegex(line, EPOCH_LINE)
            self.assertIn("val=", line)

    def test_without_validation_split(self):
        lines = _run(progress=True, with_valid=False)

        self.assertEqual(len(lines), 4)

        for line in lines:
            self.assertNotIn("val=", line)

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
