"""Tests for the format-agnostic config loader (JSON / TOML)."""

import json
import os
import subprocess
import sys
import tempfile
import unittest
import warnings
from pathlib import Path
from unittest.mock import patch

from cqpes.rnc.config import RNCConfig
from cqpes.types import PrepareConfig, TrainConfig, TransferConfig
from cqpes.types.config_io import (
    detect_config_format,
    load_config_dict,
)
from cqpes.utils.workspace import ExperimentWorkspace


class ConfigFormatDetectionTest(unittest.TestCase):
    def test_known_extensions(self):
        self.assertEqual(detect_config_format("prepare.json"), "json")
        self.assertEqual(detect_config_format("train.toml"), "toml")
        self.assertEqual(detect_config_format("CONFIG.TOML"), "toml")
        self.assertEqual(detect_config_format(Path("a/b/cert.JSON")), "json")

    def test_unknown_or_missing_extension_is_rejected(self):
        for path in ("config.yaml", "config.ini", "config"):
            with self.subTest(path=path):
                with self.assertRaises(ValueError) as ctx:
                    detect_config_format(path)
                message = str(ctx.exception)
                self.assertIn("Unsupported config file extension", message)
                self.assertIn(".json", message)
                self.assertIn(".toml", message)


class ConfigLoadingTest(unittest.TestCase):
    def test_json_and_toml_nested_structures_are_equivalent(self):
        payload = {
            "data": "data",
            "workdir": "runs/test",
            "split": [0.9, 0.05, 0.05],
            "split_seed": 42,
            "init_seed": None,
            "network": {"layers": [20, 60], "activation": "tanh"},
            "fit": {"epoch": 500, "patience": 50, "save_last": True},
            "rnc-lm": {
                "rnc_order": 4,
                "lambda_floor": 1e-10,
                "adaptive_scaling": True,
                "fletcher": False,
            },
        }

        toml_text = """
data = "data"
workdir = "runs/test"
split = [0.90, 0.05, 0.05]
split_seed = 42

[network]
layers = [20, 60]
activation = "tanh"

[fit]
epoch = 500
patience = 50
save_last = true

[rnc-lm]
rnc_order = 4
lambda_floor = 1.0e-10
adaptive_scaling = true
fletcher = false
"""

        with tempfile.TemporaryDirectory() as tmp:
            json_path = os.path.join(tmp, "train.json")
            toml_path = os.path.join(tmp, "train.toml")

            with open(json_path, "w", encoding="utf-8") as f:
                json.dump(payload, f)
            with open(toml_path, "w", encoding="utf-8") as f:
                f.write(toml_text)

            json_data = load_config_dict(json_path)
            toml_data = load_config_dict(toml_path)

        # ``init_seed: null`` has no TOML spelling: the key is simply omitted.
        expected_toml = dict(payload)
        expected_toml.pop("init_seed")

        self.assertEqual(toml_data, expected_toml)
        self.assertNotIn("init_seed", toml_data)
        self.assertIsNone(payload["init_seed"])
        self.assertEqual(json_data, payload)

    def test_toml_omitted_optional_keys_are_absent(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "prepare.toml")
            with open(path, "w", encoding="utf-8") as f:
                f.write(
                    'xyz = "a.xyz"\n'
                    'energy = "b.dat"\n'
                    "alpha = 1.0\n"
                    'output = "data"\n'
                )

            data = load_config_dict(path)

        self.assertEqual(
            data,
            {"xyz": "a.xyz", "energy": "b.dat", "alpha": 1.0, "output": "data"},
        )
        for key in ("ref_energy", "energy_unit", "force", "seed"):
            self.assertNotIn(key, data)

    def test_toml_gn_chunk_none_sentinel_is_normalised(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "train.toml")
            with open(path, "w", encoding="utf-8") as f:
                f.write(
                    'data = "data"\n'
                    'workdir = "run"\n'
                    "[rnc-lm]\n"
                    'gn_chunk = "none"\n'
                )

            data = load_config_dict(path)

        self.assertIsNone(data["rnc-lm"]["gn_chunk"])

    def test_toml_gn_chunk_sentinel_is_case_insensitive_and_alias_aware(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "train.toml")
            with open(path, "w", encoding="utf-8") as f:
                f.write(
                    'data = "data"\n'
                    'workdir = "run"\n'
                    "rnc_lm = { gn_chunk = ' NONE ' }\n"
                )

            data = load_config_dict(path)

        self.assertIsNone(data["rnc_lm"]["gn_chunk"])

    def test_toml_normal_values_are_not_rewritten(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "train.toml")
            with open(path, "w", encoding="utf-8") as f:
                f.write(
                    'data = "data"\n'
                    'workdir = "run"\n'
                    "[rnc-lm]\n"
                    'gn_chunk = "auto"\n'
                    "\n"
                    "[lm]\n"
                    "solve_method = \"solve\"\n"
                )

            data = load_config_dict(path)

        self.assertEqual(data["rnc-lm"]["gn_chunk"], "auto")
        self.assertEqual(data["lm"]["solve_method"], "solve")

    def test_json_gn_chunk_string_is_left_untouched(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "train.json")
            with open(path, "w", encoding="utf-8") as f:
                json.dump(
                    {"data": "data", "workdir": "run", "rnc-lm": {"gn_chunk": "none"}},
                    f,
                )

            data = load_config_dict(path)

        self.assertEqual(data["rnc-lm"]["gn_chunk"], "none")


class ConfigLoadingErrorTest(unittest.TestCase):
    def test_missing_file_raises_file_not_found(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "missing.toml")
            with self.assertRaises(FileNotFoundError) as ctx:
                load_config_dict(path)
            self.assertIn(path, str(ctx.exception))

    def test_unsupported_extension_via_loader(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "config.yaml")
            with open(path, "w", encoding="utf-8") as f:
                f.write("data: data\n")
            with self.assertRaises(ValueError) as ctx:
                load_config_dict(path)
            self.assertIn("Unsupported config file extension", str(ctx.exception))

    def test_invalid_toml_reports_path(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "broken.toml")
            with open(path, "w", encoding="utf-8") as f:
                f.write('data = "unterminated\n')
            with self.assertRaises(ValueError) as ctx:
                load_config_dict(path)
            message = str(ctx.exception)
            self.assertIn("Invalid TOML config", message)
            self.assertIn(path, message)

    def test_invalid_json_reports_path(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "broken.json")
            with open(path, "w", encoding="utf-8") as f:
                f.write('{"data": ')
            with self.assertRaises(ValueError) as ctx:
                load_config_dict(path)
            message = str(ctx.exception)
            self.assertIn("Invalid JSON config", message)
            self.assertIn(path, message)

    def test_non_mapping_json_root_is_rejected(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "list.json")
            with open(path, "w", encoding="utf-8") as f:
                json.dump([1, 2, 3], f)
            with self.assertRaises(ValueError) as ctx:
                load_config_dict(path)
            message = str(ctx.exception)
            self.assertIn("must be a table/object", message)
            self.assertIn(path, message)


class ConfigLoaderFrameworkIsolationTest(unittest.TestCase):
    def test_import_does_not_pull_tensorflow_or_jax(self):
        code = (
            "import sys\n"
            "from cqpes.types.config_io import load_config_dict\n"
            "loaded = [m for m in ('tensorflow', 'tf_keras', 'jax') "
            "if m in sys.modules]\n"
            "assert not loaded, loaded\n"
        )
        result = subprocess.run(
            [sys.executable, "-c", code],
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertEqual(result.returncode, 0, result.stderr)


class PrepareConfigTomlTest(unittest.TestCase):
    def test_json_and_toml_produce_the_same_config(self):
        with tempfile.TemporaryDirectory() as tmp:
            xyz = os.path.join(tmp, "system.xyz")
            energy = os.path.join(tmp, "energies.dat")
            output = os.path.join(tmp, "data")
            Path(xyz).write_text("1\n\nH 0 0 0\n", encoding="utf-8")
            Path(energy).write_text("0.0\n", encoding="utf-8")

            json_path = os.path.join(tmp, "prepare.json")
            toml_path = os.path.join(tmp, "prepare.toml")

            with open(json_path, "w", encoding="utf-8") as f:
                json.dump(
                    {
                        "xyz": xyz,
                        "energy": energy,
                        "output": output,
                        "alpha": 1.0,
                        "ref_energy": -40.5,
                        "energy_unit": "Hartree",
                        "seed": 42,
                        "force": None,
                    },
                    f,
                )

            with open(toml_path, "w", encoding="utf-8") as f:
                f.write(
                    f'xyz = "{xyz}"\n'
                    f'energy = "{energy}"\n'
                    f'output = "{output}"\n'
                    "alpha = 1.0\n"
                    "ref_energy = -40.5\n"
                    'energy_unit = "Hartree"\n'
                    "seed = 42\n"
                )

            cfg_json = PrepareConfig.from_json(json_path)
            cfg_toml = PrepareConfig.from_toml(toml_path)
            self.assertEqual(cfg_toml, cfg_json)
            self.assertEqual(PrepareConfig.from_file(json_path), cfg_json)
            self.assertEqual(PrepareConfig.from_file(toml_path), cfg_json)
            self.assertEqual(cfg_toml.resolved_energy_unit, "Hartree")

    def test_toml_force_extxyz_and_energy_unit_normalisation(self):
        with tempfile.TemporaryDirectory() as tmp:
            extxyz = os.path.join(tmp, "system.extxyz")
            output = os.path.join(tmp, "data")
            Path(extxyz).write_text("1\n\nH 0 0 0\n", encoding="utf-8")
            path = os.path.join(tmp, "prepare.toml")
            with open(path, "w", encoding="utf-8") as f:
                f.write(
                    f'xyz = "{extxyz}"\n'
                    f'energy = "{extxyz}"\n'
                    f'force = "{extxyz}"\n'
                    f'output = "{output}"\n'
                    "alpha = 1.5\n"
                    'energy_unit = "EV"\n'
                )

            cfg = PrepareConfig.from_toml(path)

        self.assertTrue(cfg.use_extxyz)
        self.assertEqual(cfg.resolved_energy_unit, "eV")

    def test_prepare_from_file_rejects_unknown_extension(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "prepare.yaml")
            Path(path).write_text("alpha: 1.0\n", encoding="utf-8")
            with self.assertRaises(ValueError) as ctx:
                PrepareConfig.from_file(path)
            self.assertIn("Unsupported config file extension", str(ctx.exception))


class TrainConfigTomlTest(unittest.TestCase):
    def test_json_and_toml_produce_the_same_config(self):
        with tempfile.TemporaryDirectory() as tmp:
            data_dir = os.path.join(tmp, "data")
            os.makedirs(data_dir)
            workdir = os.path.join(tmp, "run")

            payload = {
                "data": data_dir,
                "workdir": workdir,
                "network": {"layers": [20, 60], "activation": "tanh"},
                "fit": {
                    "lr": 0.001,
                    "epoch": 500,
                    "batch_size": -1,
                    "patience": 50,
                    "force_weight": 1.0,
                    "save_last": True,
                },
                "rnc-lm": {
                    "rnc_order": 4,
                    "lambda_floor": 1e-10,
                    "adaptive_scaling": True,
                    "fletcher": False,
                    "gn_chunk": "auto",
                },
                "split": [0.9, 0.05, 0.05],
                "split_seed": 7,
                "init_seed": 11,
            }

            json_path = os.path.join(tmp, "train.json")
            toml_path = os.path.join(tmp, "train.toml")
            with open(json_path, "w", encoding="utf-8") as f:
                json.dump(payload, f)
            with open(toml_path, "w", encoding="utf-8") as f:
                f.write(
                    f'data = "{data_dir}"\n'
                    f'workdir = "{workdir}"\n'
                    "split = [0.90, 0.05, 0.05]\n"
                    "split_seed = 7\n"
                    "init_seed = 11\n"
                    "\n[network]\n"
                    "layers = [20, 60]\n"
                    'activation = "tanh"\n'
                    "\n[fit]\n"
                    "lr = 0.001\n"
                    "epoch = 500\n"
                    "batch_size = -1\n"
                    "patience = 50\n"
                    "force_weight = 1.0\n"
                    "save_last = true\n"
                    "\n[rnc-lm]\n"
                    "rnc_order = 4\n"
                    "lambda_floor = 1.0e-10\n"
                    "adaptive_scaling = true\n"
                    "fletcher = false\n"
                    'gn_chunk = "auto"\n'
                )

            cfg_json = TrainConfig.from_json(json_path)
            cfg_toml = TrainConfig.from_toml(toml_path)
            self.assertEqual(cfg_toml, cfg_json)
            self.assertEqual(TrainConfig.from_file(toml_path), cfg_json)
            self.assertIsNone(cfg_toml.lm)
            self.assertIsNotNone(cfg_toml.rnc_lm)
            self.assertEqual(cfg_toml.rnc_lm.rnc_order, 4)

    def test_toml_gn_chunk_none_matches_json_null(self):
        with tempfile.TemporaryDirectory() as tmp:
            data_dir = os.path.join(tmp, "data")
            os.makedirs(data_dir)
            workdir = os.path.join(tmp, "run")

            json_path = os.path.join(tmp, "train.json")
            toml_path = os.path.join(tmp, "train.toml")
            with open(json_path, "w", encoding="utf-8") as f:
                json.dump(
                    {
                        "data": data_dir,
                        "workdir": workdir,
                        "rnc-lm": {"gn_chunk": None},
                    },
                    f,
                )
            with open(toml_path, "w", encoding="utf-8") as f:
                f.write(
                    f'data = "{data_dir}"\n'
                    f'workdir = "{workdir}"\n'
                    "[rnc-lm]\n"
                    'gn_chunk = "none"\n'
                )

            cfg_json = TrainConfig.from_json(json_path)
            cfg_toml = TrainConfig.from_toml(toml_path)

        self.assertEqual(cfg_toml, cfg_json)
        self.assertIsNone(cfg_toml.rnc_lm.gn_chunk)

    def test_toml_strict_rnc_unknown_field_and_alias(self):
        with tempfile.TemporaryDirectory() as tmp:
            data_dir = os.path.join(tmp, "data")
            os.makedirs(data_dir)
            workdir = os.path.join(tmp, "run")
            path = os.path.join(tmp, "train.toml")
            with open(path, "w", encoding="utf-8") as f:
                f.write(
                    f'data = "{data_dir}"\n'
                    f'workdir = "{workdir}"\n'
                    "[rnc-lm]\n"
                    "unknown_field = 1\n"
                )

            with self.assertRaises(ValueError) as ctx:
                TrainConfig.from_toml(path)
            self.assertIn("unknown field 'unknown_field'", str(ctx.exception))

            with open(path, "w", encoding="utf-8") as f:
                f.write(
                    f'data = "{data_dir}"\n'
                    f'workdir = "{workdir}"\n'
                    "[rnc-lm]\n"
                    "lambda_min = 1.0e-6\n"
                    "rnc_lm_alias = 1\n"
                )

            # Lenient mode (workspace snapshot) drops the unknown key but still
            # maps the deprecated alias.
            with warnings.catch_warnings(record=True) as caught:
                warnings.simplefilter("always")
                cfg = TrainConfig.from_toml(path, strict_rnc=False)

            self.assertAlmostEqual(cfg.rnc_lm.lambda_floor, 1e-6)
            self.assertTrue(
                any("deprecated" in str(w.message) for w in caught)
            )

    def test_toml_accepts_legacy_underscore_key(self):
        with tempfile.TemporaryDirectory() as tmp:
            data_dir = os.path.join(tmp, "data")
            os.makedirs(data_dir)
            workdir = os.path.join(tmp, "run")
            path = os.path.join(tmp, "train.toml")
            with open(path, "w", encoding="utf-8") as f:
                f.write(
                    f'data = "{data_dir}"\n'
                    f'workdir = "{workdir}"\n'
                    "[rnc_lm]\n"
                    "rnc_order = 3\n"
                )

            cfg = TrainConfig.from_toml(path)

        self.assertIsNotNone(cfg.rnc_lm)
        self.assertEqual(cfg.rnc_lm.rnc_order, 3)


class TransferConfigTomlTest(unittest.TestCase):
    def _paths(self, tmp):
        parent = os.path.join(tmp, "parent")
        data_dir = os.path.join(tmp, "data")
        os.makedirs(parent)
        os.makedirs(data_dir)
        return parent, data_dir, os.path.join(tmp, "run_tl")

    def test_json_and_toml_produce_the_same_config(self):
        with tempfile.TemporaryDirectory() as tmp:
            parent, data_dir, workdir = self._paths(tmp)

            payload = {
                "parent": parent,
                "data": data_dir,
                "workdir": workdir,
                "transfer": {
                    "unfreeze_last": 1,
                    "init_from": "auto",
                    "use_parent_scaling": True,
                    "force_weight": 1.0,
                },
                "fit": {"lr": 0.5, "epoch": 1000, "batch_size": -1},
                "rnc-lm": {
                    "rnc_order": 2,
                    "accept": "strict",
                    "adaptive_scaling": False,
                    "lam0": 1e-2,
                    "lambda_floor": 1e-2,
                    "eta_acc": 0.1,
                    "max_t_retries": 3,
                },
                "split": [0.9, 0.05, 0.05],
                "split_seed": 42,
                "network": {"layers": [20, 20], "activation": "tanh"},
            }

            json_path = os.path.join(tmp, "transfer.json")
            toml_path = os.path.join(tmp, "transfer.toml")
            with open(json_path, "w", encoding="utf-8") as f:
                json.dump(payload, f)
            with open(toml_path, "w", encoding="utf-8") as f:
                f.write(
                    f'parent = "{parent}"\n'
                    f'data = "{data_dir}"\n'
                    f'workdir = "{workdir}"\n'
                    "split = [0.90, 0.05, 0.05]\n"
                    "split_seed = 42\n"
                    "\n[transfer]\n"
                    "unfreeze_last = 1\n"
                    'init_from = "auto"\n'
                    "use_parent_scaling = true\n"
                    "force_weight = 1.0\n"
                    "\n[fit]\n"
                    "lr = 0.5\n"
                    "epoch = 1000\n"
                    "batch_size = -1\n"
                    "\n[rnc-lm]\n"
                    "rnc_order = 2\n"
                    'accept = "strict"\n'
                    "adaptive_scaling = false\n"
                    "lam0 = 1.0e-2\n"
                    "lambda_floor = 1.0e-2\n"
                    "eta_acc = 0.1\n"
                    "max_t_retries = 3\n"
                    "\n[network]\n"
                    "layers = [20, 20]\n"
                    'activation = "tanh"\n'
                )

            cfg_json = TransferConfig.from_json(json_path)
            cfg_toml = TransferConfig.from_toml(toml_path)
            self.assertEqual(cfg_toml, cfg_json)
            self.assertEqual(TransferConfig.from_file(json_path), cfg_json)
            self.assertEqual(TransferConfig.from_file(toml_path), cfg_json)
            self.assertIsNone(cfg_toml.lm)
            self.assertIsNotNone(cfg_toml.rnc_lm)

    def test_toml_requires_exactly_one_engine(self):
        with tempfile.TemporaryDirectory() as tmp:
            parent, data_dir, workdir = self._paths(tmp)
            missing = os.path.join(tmp, "missing_engine.toml")
            with open(missing, "w", encoding="utf-8") as f:
                f.write(
                    f'parent = "{parent}"\n'
                    f'data = "{data_dir}"\n'
                    f'workdir = "{workdir}"\n'
                )

            with self.assertRaises(ValueError):
                TransferConfig.from_toml(missing)

            rnc = os.path.join(tmp, "rnc.toml")
            with open(rnc, "w", encoding="utf-8") as f:
                f.write(
                    f'parent = "{parent}"\n'
                    f'data = "{data_dir}"\n'
                    f'workdir = "{workdir}"\n'
                    "[rnc-lm]\n"
                )
            cfg = TransferConfig.from_toml(rnc)
            self.assertIsNotNone(cfg.rnc_lm)
            self.assertIsNone(cfg.lm)

            lm = os.path.join(tmp, "lm.toml")
            with open(lm, "w", encoding="utf-8") as f:
                f.write(
                    f'parent = "{parent}"\n'
                    f'data = "{data_dir}"\n'
                    f'workdir = "{workdir}"\n'
                    "[lm]\n"
                    'solve_method = "lstsq"\n'
                )
            cfg = TransferConfig.from_toml(lm)
            self.assertIsNotNone(cfg.lm)
            self.assertIsNone(cfg.rnc_lm)
            self.assertEqual(cfg.lm.solve_method, "lstsq")


class RNCConfigTomlTest(unittest.TestCase):
    def test_from_file_matches_json_and_handles_gn_chunk_sentinel(self):
        with tempfile.TemporaryDirectory() as tmp:
            json_path = os.path.join(tmp, "train.json")
            toml_path = os.path.join(tmp, "train.toml")
            with open(json_path, "w", encoding="utf-8") as f:
                json.dump(
                    {
                        "rnc-lm": {
                            "rnc_order": 3,
                            "gn_chunk": None,
                            "alpha_gn": [0.0, 0.5, 0.0],
                        }
                    },
                    f,
                )
            with open(toml_path, "w", encoding="utf-8") as f:
                f.write(
                    "[rnc-lm]\n"
                    "rnc_order = 3\n"
                    'gn_chunk = "none"\n'
                    "alpha_gn = [0.0, 0.5, 0.0]\n"
                )

            cfg_json = RNCConfig.from_json_file(json_path)
            cfg_toml = RNCConfig.from_toml_file(toml_path)
            self.assertEqual(cfg_toml, cfg_json)
            self.assertEqual(RNCConfig.from_file(toml_path), cfg_json)
            self.assertIsNone(cfg_toml.gn_chunk)
            self.assertEqual(cfg_toml.alpha_gn, (0.0, 0.5, 0.0))

    def test_from_file_strict_unknown_field(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = os.path.join(tmp, "train.toml")
            Path(path).write_text(
                "[rnc-lm]\nnot_a_field = 1\n", encoding="utf-8"
            )
            with self.assertRaises(ValueError) as ctx:
                RNCConfig.from_toml_file(path)
            self.assertIn("unknown field 'not_a_field'", str(ctx.exception))


class CliTomlSupportTest(unittest.TestCase):
    def test_help_lists_toml_for_config_commands(self):
        for command in ("prepare", "train", "transfer"):
            with self.subTest(command=command):
                result = subprocess.run(
                    [
                        sys.executable,
                        "-m",
                        "cqpes.cli.entries",
                        command,
                        "--help",
                    ],
                    capture_output=True,
                    text=True,
                    check=False,
                )
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIn(".toml", result.stdout)
                self.assertIn(".json", result.stdout)

    def test_train_command_loads_toml_config(self):
        from cqpes.cli import entries

        with tempfile.TemporaryDirectory() as tmp:
            data_dir = os.path.join(tmp, "data")
            os.makedirs(data_dir)
            workdir = os.path.join(tmp, "run")
            path = os.path.join(tmp, "train.toml")
            Path(path).write_text(
                f'data = "{data_dir}"\n'
                f'workdir = "{workdir}"\n'
                "[rnc-lm]\n"
                "rnc_order = 3\n",
                encoding="utf-8",
            )

            with patch.object(
                sys, "argv", ["cqpes", "train", path]
            ), patch(
                "cqpes.pipeline.train.run_train"
            ) as run_train:
                entries.main()

            run_train.assert_called_once()
            cfg, = run_train.call_args.args
            self.assertEqual(cfg.rnc_lm.rnc_order, 3)
            self.assertEqual(cfg.workdir, os.path.abspath(workdir))
            self.assertEqual(run_train.call_args.kwargs["source_config"], path)

    def test_transfer_command_loads_toml_config(self):
        from cqpes.cli import entries

        with tempfile.TemporaryDirectory() as tmp:
            parent = os.path.join(tmp, "parent")
            data_dir = os.path.join(tmp, "data")
            os.makedirs(parent)
            os.makedirs(data_dir)
            workdir = os.path.join(tmp, "run_tl")
            path = os.path.join(tmp, "transfer.toml")
            Path(path).write_text(
                f'parent = "{parent}"\n'
                f'data = "{data_dir}"\n'
                f'workdir = "{workdir}"\n'
                "[rnc-lm]\n"
                "rnc_order = 2\n",
                encoding="utf-8",
            )

            with patch.object(
                sys, "argv", ["cqpes", "transfer", path]
            ), patch(
                "cqpes.pipeline.transfer.run_transfer"
            ) as run_transfer:
                entries.main()

            run_transfer.assert_called_once()
            cfg, = run_transfer.call_args.args
            self.assertIsNotNone(cfg.rnc_lm)
            self.assertIsNone(cfg.lm)
            self.assertEqual(
                run_transfer.call_args.kwargs["source_config"], path
            )

    def test_prepare_command_loads_toml_config(self):
        from cqpes.cli import entries

        with tempfile.TemporaryDirectory() as tmp:
            xyz = os.path.join(tmp, "system.xyz")
            energy = os.path.join(tmp, "energies.dat")
            Path(xyz).write_text("1\n\nH 0 0 0\n", encoding="utf-8")
            Path(energy).write_text("0.0\n", encoding="utf-8")
            output = os.path.join(tmp, "data")
            path = os.path.join(tmp, "prepare.toml")
            Path(path).write_text(
                f'xyz = "{xyz}"\n'
                f'energy = "{energy}"\n'
                f'output = "{output}"\n'
                "alpha = 1.0\n",
                encoding="utf-8",
            )

            class _Summary:
                def log(self):
                    pass

            with patch.object(
                sys, "argv", ["cqpes", "prepare", path, "--jaxpip", "basis.json.gz"]
            ), patch(
                "cqpes.pipeline.prepare.jaxpip.run_prepare_jaxpip",
                return_value=_Summary(),
            ) as run_prepare:
                entries.main()

            run_prepare.assert_called_once()
            cfg, basis_file = run_prepare.call_args.args
            self.assertEqual(cfg.alpha, 1.0)
            self.assertEqual(basis_file, "basis.json.gz")


class WorkspaceSourceConfigTest(unittest.TestCase):
    def test_backup_artifacts_copies_source_config_alongside_train_json(self):
        with tempfile.TemporaryDirectory() as tmp:
            data_dir = os.path.join(tmp, "data")
            os.makedirs(data_dir)
            base = os.path.join(tmp, "run")
            ws = ExperimentWorkspace.create(base)
            cfg = TrainConfig(
                data=data_dir,
                workdir=ws.path,
                lm=None,
                rnc_lm=RNCConfig(rnc_order=2),
                split_seed=5,
                init_seed=6,
            )
            source = os.path.join(tmp, "train.toml")
            content = 'data = "data"\nworkdir = "run"\n'
            Path(source).write_text(content, encoding="utf-8")

            ws.backup_artifacts(data_dir, cfg, source_config=source)

            copied = os.path.join(ws.path, "source_config.toml")
            self.assertTrue(os.path.exists(copied))
            self.assertEqual(Path(copied).read_text(encoding="utf-8"), content)

            # The canonical snapshot remains JSON with resolved seeds.
            with open(os.path.join(ws.path, "train.json"), encoding="utf-8") as f:
                snapshot = json.load(f)
            self.assertEqual(snapshot["split_seed"], 5)
            self.assertEqual(snapshot["init_seed"], 6)
            self.assertEqual(snapshot["rnc_lm"]["rnc_order"], 2)

    def test_backup_artifacts_preserves_json_extension_for_source(self):
        with tempfile.TemporaryDirectory() as tmp:
            data_dir = os.path.join(tmp, "data")
            os.makedirs(data_dir)
            base = os.path.join(tmp, "run")
            ws = ExperimentWorkspace.create(base)
            cfg = TrainConfig(
                data=data_dir,
                workdir=ws.path,
                rnc_lm=RNCConfig(rnc_order=2),
                lm=None,
            )
            source = os.path.join(tmp, "train.json")
            Path(source).write_text("{}", encoding="utf-8")

            ws.backup_artifacts(data_dir, cfg, source_config=source)

            self.assertTrue(
                os.path.exists(os.path.join(ws.path, "source_config.json"))
            )
            # The backed-up snapshot must never be overwritten by the source.
            with open(os.path.join(ws.path, "train.json"), encoding="utf-8") as f:
                snapshot = json.load(f)
            self.assertEqual(snapshot["lm"], None)


if __name__ == "__main__":
    unittest.main()
