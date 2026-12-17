"""M3 (second slice): workspace artifacts, checkpoints, early stopping.

The contract under test is the one the existing tools rely on:

* ``{train,valid,test}_idx.txt`` -- read back by ``cqpes test``;
* ``ckpt/<prefix>_epoch_{:04d}_val_mse_{val_wmse:.5e}.weights.h5`` -- one file
  per improvement, so that ``cqpes.utils.train.find_best_checkpoint``
  (``natsorted(...)[-1]``) picks the best epoch, and ``export``/``test`` can
  rebuild the model from it;
* ``train.json`` -- ``asdict(TrainConfig)``;
* ``log/metrics.jsonl`` -- one JSON object per epoch.

Plus the training-policy bits: ``val_wmse`` is the monitored quantity, early
stopping has ``restore_best_weights`` semantics, and ``loss == 0.5 * wmse`` on
both splits (per-split mean-1 weights).

Run::

    python -m unittest discover -s tests -v
"""

import json
import os
import re
import tempfile
import unittest
from dataclasses import dataclass

import numpy as np

import jax.numpy as jnp

# importing the package initialises ``jax_enable_x64`` before any array exists
from cqpes.rnc import driver as D
from cqpes.rnc import io as IO
from cqpes.rnc.spec import ParamSpec
from cqpes.rnc.trainer import TrainingSession, evaluate
from cqpes.types.train import NetworkConfig

CKPT_RE = re.compile(r"^model_epoch_(\d{4})_val_mse_([\d.]+e[+-]\d+)\.weights\.h5$")


def _spec(activation="tanh", width=(8, 8), input_dim=5):
    return ParamSpec.from_network_config(
        NetworkConfig(layers=list(width), activation=activation), input_dim=input_dim
    )


def _sine_data(spec, n=200, seed=0):
    rng = np.random.default_rng(seed)
    x = rng.normal(size=(n, spec.input_dim))
    y = 0.4 * np.tanh(x[:, :1]) + 0.05 * np.cos(x[:, 1:2])

    return x, y


def _linear_data(n=120, seed=1):
    rng = np.random.default_rng(seed)
    X = rng.normal(size=(n, 3))
    y = (X @ np.array([1.0, -2.0, 0.5]) + 0.05 * rng.normal(size=n)).reshape(-1, 1)

    return X, y


def _split(n, seed=2):
    rng = np.random.default_rng(seed)
    idx = rng.permutation(n)
    n_train = int(0.7 * n)
    n_valid = int(0.15 * n)

    return idx[:n_train], idx[n_train : n_train + n_valid], idx[n_train + n_valid :]


@dataclass
class _FakeTrainConfig:
    """Stand-in for ``TrainConfig``: only ``asdict`` matters here."""

    data: str
    workdir: str
    split: list


class WorkspaceContractTest(unittest.TestCase):
    def test_writes_indices_train_json_and_log(self):
        spec = _spec()
        x, y = _sine_data(spec)
        train_idx, valid_idx, test_idx = _split(len(x))

        with tempfile.TemporaryDirectory() as tmp:
            cfg = _FakeTrainConfig(data="/data", workdir=tmp, split=[0.7, 0.15, 0.15])
            session = TrainingSession(
                spec,
                x,
                y,
                train_idx=train_idx,
                valid_idx=valid_idx,
                test_idx=test_idx,
                cfg=D.MinimizeConfig(order=2, lam0=1e-3),
                workdir=tmp,
                epochs=3,
                train_config=cfg,
            )
            result = session.run()

            # indices round-trip exactly (cqpes test reads them with loadtxt)
            for name, idx in (
                ("train", train_idx),
                ("valid", valid_idx),
                ("test", test_idx),
            ):
                path = os.path.join(tmp, f"{name}_idx.txt")
                self.assertTrue(os.path.exists(path), path)
                np.testing.assert_array_equal(np.loadtxt(path, dtype=int), idx)

            # train.json is asdict(TrainConfig)
            with open(os.path.join(tmp, "train.json")) as f:
                dumped = json.load(f)

            self.assertEqual(dumped["data"], "/data")
            self.assertEqual(dumped["split"], [0.7, 0.15, 0.15])
            self.assertEqual(dumped["workdir"], tmp)

            # jsonl history: one line per epoch with the expected field names
            with open(os.path.join(tmp, "log", "metrics.jsonl")) as f:
                lines = [json.loads(line) for line in f]

            self.assertEqual(len(lines), len(result.logs))
            first = lines[0]

            for key in (
                "epoch",
                "loss",
                "mse",
                "wmse",
                "damping_factor",
                "t_acc",
                "c1_norm",
                "val_wmse",
                "val_mse",
            ):
                self.assertIn(key, first)

            self.assertAlmostEqual(first["loss"], 0.5 * first["wmse"], places=14)
            self.assertAlmostEqual(
                first["val_loss"], 0.5 * first["val_wmse"], places=14
            )

    def test_checkpoint_names_and_selection(self):
        spec = _spec()
        x, y = _sine_data(spec)
        train_idx, valid_idx, _ = _split(len(x))

        with tempfile.TemporaryDirectory() as tmp:
            session = TrainingSession(
                spec,
                x,
                y,
                train_idx=train_idx,
                valid_idx=valid_idx,
                cfg=D.MinimizeConfig(order=3, lam0=1e-3),
                workdir=tmp,
                epochs=6,
            )
            result = session.run()

            ckpt_dir = os.path.join(tmp, "ckpt")
            files = sorted(os.listdir(ckpt_dir))

            self.assertTrue(files, "no checkpoint written")
            for name in files:
                self.assertRegex(name, CKPT_RE)

            # one file per improvement, last one = best epoch
            self.assertEqual(len(files), len(result.checkpoints))

            last = files[-1]
            match = CKPT_RE.match(last)
            self.assertIsNotNone(match)
            self.assertEqual(int(match.group(1)), result.best_epoch)
            # the name carries the value at `%.5e` precision, so compare the
            # formatted string (not the float)
            self.assertEqual(match.group(2), f"{result.best_val:.5e}")

            # the file loads back into the engine and matches the best weights
            loaded = IO.load_keras_checkpoint(os.path.join(ckpt_dir, last), spec)
            flat = spec.to_flat({k: jnp.asarray(v) for k, v in loaded.items()})
            np.testing.assert_allclose(
                np.asarray(flat), np.asarray(result.state.flat), rtol=0, atol=1e-12
            )

    def test_find_best_checkpoint_picks_it(self):
        from cqpes.utils.train import find_best_checkpoint

        spec = _spec()
        x, y = _sine_data(spec)
        train_idx, valid_idx, _ = _split(len(x))

        with tempfile.TemporaryDirectory() as tmp:
            session = TrainingSession(
                spec,
                x,
                y,
                train_idx=train_idx,
                valid_idx=valid_idx,
                cfg=D.MinimizeConfig(order=2, lam0=1e-3),
                workdir=tmp,
                epochs=4,
            )
            result = session.run()

            best_path, _label = find_best_checkpoint(tmp)

            self.assertEqual(os.path.abspath(best_path), os.path.abspath(result.checkpoints[-1]))


class EarlyStoppingTest(unittest.TestCase):
    def test_patience_stops_and_restores_best(self):
        # linear model, zero damping: the first epoch is already the exact WLS
        # solution, so the monitored metric stops improving immediately
        spec = ParamSpec(widths=(3, 1), activation="linear")
        X, y = _linear_data()
        train_idx, valid_idx, _ = _split(len(X))

        session = TrainingSession(
            spec,
            X,
            y,
            train_idx=train_idx,
            valid_idx=valid_idx,
            cfg=D.MinimizeConfig(order=1, lam0=0.0, adaptive_scaling=False),
            epochs=50,
            patience=2,
        )
        result = session.run()

        self.assertEqual(result.stopped, "patience")
        self.assertLess(len(result.logs), 50)

        # restore_best_weights: the returned state is the best epoch's
        val_curve = [v["wmse"] for v in result.val]
        best = int(np.argmin(val_curve))

        self.assertEqual(result.best_epoch, best + 1)
        self.assertAlmostEqual(result.best_val, min(val_curve), places=15)
        self.assertAlmostEqual(result.state.loss, result.logs[best].loss, places=12)

    def test_no_valid_set_monitors_train_wmse(self):
        spec = _spec()
        x, y = _sine_data(spec)
        train_idx = np.arange(len(x))

        session = TrainingSession(
            spec,
            x,
            y,
            train_idx=train_idx,
            cfg=D.MinimizeConfig(order=2, lam0=1e-3),
            epochs=3,
        )
        result = session.run()

        self.assertEqual(session.monitor, "wmse")
        self.assertEqual(result.val, [])
        self.assertEqual(result.stopped, "epochs")
        self.assertEqual(len(result.logs), 3)
        self.assertTrue(all(np.isfinite(lg.loss) for lg in result.logs))

    def test_evaluate_matches_trainer_metrics(self):
        spec = _spec()
        x, y = _sine_data(spec)
        train_idx, valid_idx, _ = _split(len(x))
        session = TrainingSession(
            spec, x, y, train_idx=train_idx, valid_idx=valid_idx, epochs=1
        )
        state = session.trainer.initial_state()

        ours = evaluate(
            spec, state.flat, x[valid_idx], y[valid_idx], session.weights["valid"]
        )
        trainer_metrics = session.trainer._metrics(state.flat)

        # same point, different batch -> losses differ, but the identity holds
        self.assertAlmostEqual(ours["loss"], 0.5 * ours["wmse"], places=14)
        self.assertAlmostEqual(
            trainer_metrics["loss"], 0.5 * trainer_metrics["wmse"], places=14
        )


if __name__ == "__main__":
    unittest.main(verbosity=2)
