# AGENTS.md

Engineering guidelines for coding agents maintaining and extending **CQPES** (`cqpes-legacy`).
For authoritative mathematical contracts, unit rules, RNC-LM equations, dual-seed precedence, and on-disk schemas, read [SPEC.md](SPEC.md) first.
For end-user PES fitting workflows when *using* CQPES in external research projects, see [skills/cqpes/SKILL.md](skills/cqpes/SKILL.md).

## Repository Map

| Path | Responsibility |
| :--- | :--- |
| `cqpes/_env.py` | Lazy TF (`hidden`/`growth`/`full`, Keras 2 binding, FP64) and JAX (`x64`, `XLA_PYTHON_CLIENT_PREALLOCATE=false`) setup. |
| `cqpes/types/` | Framework-free config & data schemas: `CQPESData`, `PrepareConfig`, `TrainConfig`, `TransferConfig`, plus the JSON/TOML config loader (`config_io.py`). |
| `cqpes/rnc/` | Pure-JAX RNC-LM engine: `spec.py` (`ParamSpec`, `ForceSpec`), `functional.py` (`vmap` residual/Jacobian/jet), `geometry.py` (`lax.scan` normal equations & RNC recursion), `controller.py`, `driver.py`, `config.py`, `trainer.py`, `io.py`. |
| `cqpes/pipeline/prepare/` | Dataset packing (`extxyz.py`, `jaxpip.py`, `msa.py`) with `energy_unit`, `dp/dxyz`, and optional `seed.npy`. |
| `cqpes/pipeline/train.py` | Unified `train` pipeline: dual-seed resolution (`seeds.json`), WLS normalization, force packing, routing between `rnc-lm` and classic TF `lm`. |
| `cqpes/pipeline/transfer.py` | Transfer learning (`cqpes transfer`): parent workspace probing, trunk freezing, parent scaling reuse, JAX & TF routing. |
| `cqpes/pipeline/{test,export,predict,run}.py` | Evaluation/plots (`-u eV\|wavenumber`), multi-format export (`h5`, `jaxpip`, `potfit`, `cpp_header`), ASE prediction & Opt/TS/Freq/MD. |
| `cqpes/interface/` | Runtime potential wrappers (`CQPESPot`, `CQPESCalculator`, `potential/{jaxpip,msa,dispatch}.py`). |
| `cqpes/utils/` | Shared force packing (`forces.py`), pure-NumPy FP64 MLP evaluator (`mlp.py`), direct `h5py` Keras-2 weight/model I/O (`weights.py`), TF model & force wrapper (`model.py`), workspace backup (`workspace.py`), checkpoint/MSA helpers. |
| `cqpes/cli/entries.py` | `cqpes` CLI entrypoint with line-buffered stdout. |
| `skills/cqpes/SKILL.md` | Operational Agent Skill for users fitting and exporting PIP-NN PESs with CQPES. |
| `tests/` | Unit & integration test suite covering RNC-LM (M0–M4, force head), config/seeds, WLS, transfer contracts, HDF5 parity, and TF isolation. |

## Environment & Verification Commands

Run the full test suite before committing any change:

```bash
pytest -v tests/
```

Targeted test runs by subsystem:

- RNC-LM math, `jet`, `vmap` Jacobian, `lax.scan`, controller, JIT/eager parity: `pytest -q tests/test_rnc_m0.py tests/test_rnc_m1.py tests/test_rnc_m2.py tests/test_rnc_m3.py tests/test_rnc_m3b.py tests/test_rnc_m3c.py tests/test_rnc_m3d.py tests/test_rnc_m4.py`
- JAX analytic force head, streaming scan, `isru` derivative, `cpp_header`, Hartree conversion: `pytest -q tests/test_rnc_force_head.py`
- Auto `gn_chunk`, auto `lambda_hard_min`, `prepare.energy_unit`, dual-seed precedence & `seeds.json`: `pytest -q tests/test_config_and_seeds.py tests/test_split_seed.py`
- WLS weighting contract & transfer parent contracts: `pytest -q tests/test_weighting_contract.py tests/test_transfer_helpers.py tests/test_transfer_parent_contract.py`
- Keras-2 HDF5 weight roundtrip & TF-free JAX training guard: `pytest -q tests/test_weights.py tests/test_env.py tests/test_cli_stream.py`

## Hard Invariants (Do Not Break)

1. **Strict JAX / TensorFlow isolation**:
   - `cqpes/rnc/*`, `cqpes/types/*`, `rnc-lm` training/transfer, `cqpes test`, `cqpes export` (all four targets), and `CQPESMSAPot` (MSA `predict`/`run`) must never import TensorFlow (`tests/test_weights.py::NoTensorFlowInJaxTrainingTest`, `tests/test_tf_free_and_fixes.py`).
   - `_setup_tensorflow(gpu_policy="hidden")` hides GPUs via `tf.config.set_visible_devices([], "GPU")`; **never** set `CUDA_VISIBLE_DEVICES=-1` (that disables GPU for JAX too).
2. **Double precision & unit contracts**:
   - Keep `float64` across both stacks; never silently downcast features, residuals, weights, or gradients to `float32`.
   - Separate `.xyz + .dat` inputs in `prepare` must default to `"Hartree"` (`* ase.units.Hartree`); `extxyz` defaults to `"eV"`. Never silently drop the Hartree conversion.
   - Column 0 of `p` is the constant orbit (`p[:, 0] == 1.0`) and is stripped before network input (`X[:, 1:]`); atom order is bound 1:1 to `triu_indices` and must never be reordered.
3. **Performance & memory invariants in `cqpes/rnc/`**:
   - Keep per-sample `jax.vmap(jax.value_and_grad)` / `jax.vmap(jax.jacrev)` in `functional.py:residual_grad` — never revert to batch-wide `jax.jacrev` over chunks (introduces $\mathcal{O}(\text{chunk}^2)$ zero cross-terms).
   - Keep streaming `jax.lax.scan` accumulation in `geometry.py:assemble` — never concatenate per-chunk Jacobians into memory.
   - Keep `gn_chunk="auto"` defaulting to `DEFAULT_GN_TARGET_ROWS = 2048` residual rows (scaled by `1 + 3*N_atoms` for forces) so large datasets and force fits do not OOM by default.
4. **Explicit configuration & backward-compatible snapshots**:
   - Keep `RNCConfig` fields explicit and transparent — **do not** add opaque `"preset"` bundles that obscure active hyperparameters.
   - Hand-written configs use `strict_rnc=True`; workspace snapshots (`test`, `export`, `transfer`) must keep `strict_rnc=False` so pre-3.0 workspaces remain readable.
   - `prepare` / `train` / `transfer` accept `.json` or `.toml` inputs (extension-dispatched through `cqpes/types/config_io.py`, stdlib `tomllib`); workspace snapshots (`train.json`, `seeds.json`, `transfer_info.json`) remain JSON. TOML has no `null`: omit optional keys; `rnc-lm.gn_chunk = "none"` maps to `None`.
   - Keep `h5py` weight serialization (`cqpes/utils/weights.py`) bit-compatible with Keras 2 for both plain and `force_wrapped` (`PIPNNForceModel`) checkpoints; unwrap `model_wrapper.model` cleanly during `cpp_header` export.
5. **Reproducible, traceable dual seeds**:
   - `cqpes prepare` must **never** shuffle frame order; `prepare.seed` writes `data/seed.npy` only.
   - Preserve precedence: `CQPES_TRAIN_SEED` > JSON `split_seed` > `data/seed.npy` > drawn; `CQPES_INIT_SEED` > JSON `init_seed` > drawn (applied to both JAX and TF Xavier initialization; never pinned by `prepare`).
   - Always record resolved seeds and provenance in `workdir/seeds.json` and backed-up `workdir/train.json`.
6. **WLS & transfer contracts**:
   - Per-split mean-1 weight normalization must keep `loss == 0.5 * wmse` and scale invariance $w \mapsto c\,w$ (`tests/test_weighting_contract.py`).
   - `cqpes transfer` must never silently inherit parent optimizer settings (`lm` / `rnc-lm` must be explicit in `transfer.json`).
7. **Repository hygiene**:
   - Never commit trained weights (`*.h5`, `*.eqx`, `*.npz`), private datasets, personal filesystem paths, or temporary run directories (`model_2026*`).

## Change Workflow

1. Read `SPEC.md` before changing units, residual definitions, RNC numerics, weight layouts, or config schemas.
2. Add or update unit tests covering edge cases, numerical parity (`float64`, `rtol/atol <= 1e-12` where exact), and backward compatibility.
3. Sync documentation: update `SPEC.md`, `README.md`, and `skills/cqpes/SKILL.md` whenever CLI flags, config fields, schemas, or recommended training practices change.
4. Run `pytest -v tests/` and verify `git status` is clean before committing with Conventional Commits (`feat(...)`, `fix(...)`, `perf(...)`, `docs(...)`, `test(...)`).
