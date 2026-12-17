"""The ``cqpes transfer`` parent contract, and a guard against dangling helpers.

A parent is whatever ``cqpes prepare`` + ``cqpes train``/``cqpes transfer``
wrote: ``train.json``, ``alpha.npy`` and ``ref_energy.npy`` are required, while
weights and scaling are each resolved by preference -- ``ckpt``/``npy`` first,
then ``cpp_header``, then ``export/``.  An ``export/`` directory on its own is
still rejected: it has no architecture and no scaling.  These tests pin the contract down and, separately, fail if a private
helper is called but no longer defined (which is exactly how
``_read_eqx_scaling`` and ``_load_eqx_model`` rotted: the call sites survived a
refactor that deleted the definitions).

Run::

    python -m unittest discover -s tests -v
"""

import ast
import builtins
import glob
import json
import os
import tempfile
import unittest

import numpy as np

import cqpes.pipeline.transfer as T
from cqpes.types.train import NetworkConfig


def _workspace(root, *, alpha=True, scaling=True, network=True):
    """Write a minimal, syntactically valid parent workspace."""
    cfg = {"network": {"layers": [64, 64, 32], "activation": "tanh"}}

    with open(os.path.join(root, "train.json"), "w") as fh:
        json.dump(cfg if network else {}, fh)

    if scaling:
        np.save(os.path.join(root, "p_min.npy"), np.zeros(8))
        np.save(os.path.join(root, "p_max.npy"), np.ones(8))
        np.save(os.path.join(root, "V_min.npy"), np.array(0.0))
        np.save(os.path.join(root, "V_max.npy"), np.array(1.0))

    if alpha:
        np.save(os.path.join(root, "alpha.npy"), np.array(2.1))

    np.save(os.path.join(root, "ref_energy.npy"), np.array(0.0))


class ParentContractTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.root = self._tmp.name

    def tearDown(self):
        self._tmp.cleanup()

    def test_valid_workspace_loads(self):
        _workspace(self.root)
        parent = T._load_parent_model(self.root)

        self.assertEqual(parent.network.layers, [64, 64, 32])
        self.assertAlmostEqual(parent.alpha, 2.1)
        self.assertEqual(len(parent.p_min), 8)
        self.assertAlmostEqual(parent.V_max, 1.0)

    def test_missing_scaling_is_rejected(self):
        _workspace(self.root, scaling=False)

        with self.assertRaises(RuntimeError) as ctx:
            T._load_parent_model(self.root)

        message = str(ctx.exception)
        self.assertIn("Cannot determine the scaling", message)
        self.assertIn("p_min/p_max/V_min/V_max.npy", message)
        self.assertIn("cpp_header", message)

    def test_scaling_from_cpp_header(self):
        # a workspace that exported a C++ header but never trained ckpt/*.h5
        _workspace(self.root, scaling=False)

        p_avg = np.array([0.0, 1.0, 2.0, 3.0, 4.0, 5.0, 6.0, 0.5])
        p_del = np.array([0.0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.25])
        os.makedirs(os.path.join(self.root, "cpp_header"))
        for name, values in (("pavg.inc", p_avg), ("pdel.inc", p_del)):
            with open(os.path.join(self.root, "cpp_header", name), "w") as fh:
                fh.write("\n".join(repr(float(v)) for v in values) + "\n")

        parent = T._load_parent_model(self.root)

        np.testing.assert_allclose(
            parent.p_min, np.concatenate([[1.0], p_avg[:-1] - p_del[:-1]])
        )
        np.testing.assert_allclose(
            parent.p_max, np.concatenate([[1.0], p_avg[:-1] + p_del[:-1]])
        )
        self.assertAlmostEqual(parent.V_min, p_avg[-1] - p_del[-1])
        self.assertAlmostEqual(parent.V_max, p_avg[-1] + p_del[-1])

    def test_scaling_prefers_npy_over_cpp_header(self):
        _workspace(self.root)  # npy: p_min = 0, p_max = 1

        os.makedirs(os.path.join(self.root, "cpp_header"))
        for name in ("pavg.inc", "pdel.inc"):
            with open(os.path.join(self.root, "cpp_header", name), "w") as fh:
                fh.write("\n".join(["9.0"] * 8) + "\n")

        parent = T._load_parent_model(self.root)

        np.testing.assert_allclose(parent.p_min, np.zeros(8))
        np.testing.assert_allclose(parent.p_max, np.ones(8))

    def test_missing_alpha_is_rejected(self):
        _workspace(self.root, alpha=False)

        with self.assertRaises(RuntimeError) as ctx:
            T._load_parent_model(self.root)

        self.assertIn("alpha.npy", str(ctx.exception))

    def test_missing_network_is_rejected(self):
        _workspace(self.root, network=False)

        with self.assertRaises(RuntimeError):
            T._load_parent_model(self.root)

    def test_export_directory_is_not_a_parent(self):
        # what `cqpes export -t jaxpip` writes: no scaling arrays at all
        os.makedirs(os.path.join(self.root, "export"))
        with open(os.path.join(self.root, "export", "model_info.json"), "w") as fh:
            json.dump({"hidden_layers": [64, 64, 32]}, fh)
        open(os.path.join(self.root, "export", "jaxpip_network.eqx"), "wb").close()

        with self.assertRaises(RuntimeError) as ctx:
            T._load_parent_model(self.root)

        message = str(ctx.exception)
        self.assertIn("not a cqpes workspace", message)
        self.assertIn("train.json", message)


class EqxScalingShapeTest(unittest.TestCase):
    def test_eqx_scaler_gets_the_constant_column(self):
        class _Scaler:
            p_min = np.zeros(7)
            p_max = np.ones(7)
            V_min = -0.5
            V_max = 0.5

        class _Model:
            scaler = _Scaler()

        original = T._load_eqx_model
        T._load_eqx_model = lambda *a, **k: _Model()

        try:
            p_min, p_max, V_min, V_max = T._read_eqx_scaling(
                "unused.eqx", "unused.json.gz", 2.1, None
            )
        finally:
            T._load_eqx_model = original

        self.assertEqual(p_min.shape, (8,))
        self.assertEqual(p_max.shape, (8,))
        self.assertEqual(p_min[0], 1.0)
        self.assertAlmostEqual(V_min, -0.5)
        self.assertAlmostEqual(V_max, 0.5)


class WeightSourceProbeTest(unittest.TestCase):
    def setUp(self):
        self._tmp = tempfile.TemporaryDirectory()
        self.root = self._tmp.name
        self.parent = T._ParentModel(
            path=self.root,
            network=NetworkConfig(layers=[64, 64, 32], activation="tanh"),
            p_min=np.zeros(8),
            p_max=np.ones(8),
            V_min=0.0,
            V_max=1.0,
            alpha=2.1,
            ref_energy=0.0,
            lm=None,
            basis=None,
            train_json=None,
        )

    def tearDown(self):
        self._tmp.cleanup()

    def test_probes_detect_nothing_in_an_empty_workspace(self):
        self.assertFalse(T._has_ckpt(self.parent))
        self.assertFalse(T._has_cpp_header(self.parent))
        self.assertFalse(T._has_h5(self.parent))
        self.assertFalse(T._has_eqx(self.parent))

    def test_probes_prefer_ckpt_then_cpp_header(self):
        os.makedirs(os.path.join(self.root, "cpp_header"))
        open(os.path.join(self.root, "cpp_header", "w1.inc"), "w").close()
        self.assertTrue(T._has_cpp_header(self.parent))
        self.assertFalse(T._has_ckpt(self.parent))

        os.makedirs(os.path.join(self.root, "ckpt"))
        open(os.path.join(self.root, "ckpt", "model_epoch_1_val_mse_1.0.h5"), "w").close()
        self.assertTrue(T._has_ckpt(self.parent))

    def test_auto_without_weights_names_every_location(self):
        with self.assertRaises(RuntimeError) as ctx:
            T._load_parent_arrays(self.parent)

        message = str(ctx.exception)
        for needle in ("ckpt/*.h5", "cpp_header/w1.inc", "export/model.h5", "export/*.eqx"):
            self.assertIn(needle, message)


class NoDanglingHelperTest(unittest.TestCase):
    """Every name starting with ``_`` that the module calls must be defined."""

    def _check_module(self, path):
        src = open(path).read()
        tree = ast.parse(src)

        defined = set(dir(builtins))

        for node in ast.walk(tree):
            if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                defined.add(node.name)
                for arg in getattr(node.args, "args", []) if hasattr(node, "args") else []:
                    defined.add(arg.arg)
            elif isinstance(node, (ast.Import, ast.ImportFrom)):
                for alias in node.names:
                    defined.add((alias.asname or alias.name).split(".")[0])
            elif isinstance(node, ast.Name) and isinstance(node.ctx, ast.Store):
                defined.add(node.id)
            elif isinstance(node, ast.arg):
                defined.add(node.arg)

        called = {
            node.id
            for node in ast.walk(tree)
            if isinstance(node, ast.Name)
            and isinstance(node.ctx, ast.Load)
            and node.id.startswith("_")
            and not node.id.startswith("__")
        }

        return sorted(called - defined)

    def test_pipeline_modules_have_no_undefined_private_names(self):
        modules = sorted(
            glob.glob(os.path.join(os.path.dirname(T.__file__), "*.py"))
        )
        self.assertTrue(modules)

        problems = {}
        for module in modules:
            dangling = self._check_module(module)

            if dangling:
                problems[os.path.basename(module)] = dangling

        self.assertEqual({}, problems)


if __name__ == "__main__":
    unittest.main()
