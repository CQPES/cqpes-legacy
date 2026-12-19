---
name: cqpes
description: Prepare ab initio datasets, train energy-only or force-aided PIP-NN potential energy surfaces (PESs) with the JAX RNC-LM engine or classic LM, run weighted least-squares and transfer learning, evaluate errors, and export models to JaxPIP (.eqx), Keras (.h5), potfit, or C++ headers using the CQPES CLI. Activate when building, tuning, debugging, or deploying molecular PES fitting workflows with CQPES.
---

# Using CQPES for PIP-NN PES Development

Use this skill when setting up `prepare.json`, `train.json`, `transfer.json` (or their `.toml` equivalents), weighting scripts, Slurm ensemble sweeps, or model exports with `cqpes`.
For authoritative mathematical contracts, schemas, and invariants, consult [SPEC.md](../../SPEC.md).

---

## 1. Mandatory Pre-Flight Checklist

Verify these four items **before** running `cqpes prepare` or `cqpes train`:

1. **Atom order is immutable**: PIP / SC-PIP / FI descriptors expand pairwise distances in `np.triu_indices(N_atoms, k=1)` order. Your `.xyz` / `.extxyz` atom ordering must match the basis block order (e.g., `H H H H C` for `(4, 1)`) **1:1**—never let a dataloader sort species.
2. **Verify input energy units**:
   - Separate `.xyz` + `.dat` files default to **Hartree** (`"energy_unit": "Hartree"`). If your `.dat` file is already in eV, set `"energy_unit": "eV"` explicitly in the prepare config (`prepare.json` / `prepare.toml`)—otherwise energies are silently multiplied by `27.2114`.
   - Self-describing `.extxyz` (`xyz == energy`, mandatory for force-aided fitting) defaults to **eV** (ASE convention, taken verbatim as $V$).
3. **Use `activation: "tanh"`**: Always default to `"tanh"` for smooth, physically well-behaved PESs and clean second derivatives; avoid `"isru"` unless reproducing a legacy benchmark.
4. **RNC-LM safety rules**: Always keep `"adaptive_scaling": true`, `"fletcher": false`, `"accept": "strict"`, `"t_guess": "one"`, `"alpha_gn": null`, `"gn_chunk": "auto"` (auto-chunks to ~2048 residual rows to avoid GPU/RAM OOM), and `"low_memory": "auto"` (auto-enables the 4-stage donated-buffer pipeline once free parameters reach `16384`, or set `true`/`false` explicitly).

---

## 2. Choosing `rnc-lm` Hyperparameters by PES Regime

Empirically validated across near-equilibrium, non-reactive, clean-bounded reactive, and wide-range heavy-tail reactive PESs (all FP64 `tanh`):

| PES Regime | `rnc_order` | `lambda_floor` | `patience` | Guidance |
| :--- | :---: | :---: | :---: | :--- |
| **Clean-bounded energy-only** (non-reactive *or* capped reactive, narrow/moderate energy range) | **`4`** (or `3`) | **`1e-10`** | `0` or `50` | Lowering `lambda_floor` to `1e-10` removes the `1e-8` damping floor with smooth, monotonic validation descent. |
| **Heavy-tail wide-range reactive energy-only** (wide energy span with sparse repulsive tail) | **`3`** (safe)<br>**`4`** (aggressive) | **`1e-8`** (safe)<br>`1e-10` (with early stop) | **`30`–`50`** *(mandatory)* | **Avoid `rnc_order=2` with `1e-10`** (stalls/degrades). `K=3, 1e-8` gives the cleanest validation curve; `K=3/4, 1e-10` improves low-energy accuracy further but requires early stopping (and/or `-w` weighting) against high-energy validation bounce. |
| **Force-aided (energy + forces)** | **`2`** or **`3`** | **`1e-10`**–**`1e-12`** | `30`–`50` | `gn_chunk: "auto"` scales down automatically by `1 + 3*N_atoms`. |
| **Transfer learning (frozen trunk)** | **`2`** | **`1e-2`** (`lam0: 1e-2`) | `30`–`50` | Frozen penultimate features are strongly collinear ($\kappa \sim 10^8$); strong damping is essential to prevent overfitting. |

> **Important notes**:
> - **`lambda_hard_min` is automatic**: omitting it sets `min(lambda_floor / 100, 1e-10)` automatically—you only need to tune `lambda_floor`.
> - **Early warm-up at `rnc_order >= 3`**: 3rd/4th-order curves can hold a brief plateau for the first ~10–18 epochs before dropping sharply past `K=2`. Keep `patience >= 30` so early stopping never triggers during warm-up.
> - **Omit `fit.lr` and `fit.batch_size` under `rnc-lm`**: RNC-LM always runs full-batch Gauss-Newton controlled by `lam0` and trust ratios (non-default `lr`/`batch_size` are logged as ignored).

---

## 3. Standard 5-Step PES Workflow

### Step 1: Prepare Dataset (`cqpes prepare`)

#### Template A — Energy-Only (`.xyz` + `.dat`)

```json
{
    "xyz": "rawdata/system.xyz",
    "energy": "rawdata/energies.dat",
    "ref_energy": null,
    "energy_unit": "Hartree",
    "alpha": 1.0,
    "seed": 42,
    "output": "data"
}
```

#### Template B — Force-Aided (Single `.extxyz`, eV & eV/Å)

```json
{
    "xyz": "rawdata/system.extxyz",
    "energy": "rawdata/system.extxyz",
    "force": "rawdata/system.extxyz",
    "alpha": 1.5,
    "seed": 42,
    "output": "data"
}
```

Run with either backend:

```bash
cqpes prepare config/prepare.json --jaxpip basis.json.gz
# or legacy MSA-2.0:
cqpes prepare config/prepare.json --msa msa.cpython-*.so
```

`seed` in `prepare.json` / `prepare.toml` **never shuffles frame order**; it stores `data/seed.npy` so all subsequent training comparisons share an identical `train/valid/test` split by default while keeping `*_idx.txt` aligned 1:1 with raw `.xyz` frames.

> **TOML configs**: every `prepare` / `train` / `transfer` config may be written as `.toml` and selected automatically by extension. TOML has no `null`: omit optional keys (`ref_energy`, `energy_unit`, `force`, `seed`, `split_seed`, `init_seed`, `alpha_gn`, `lambda_hard_min`, ...) to use defaults; write `gn_chunk = "none"` for `gn_chunk = null`. Use tables such as `[network]`, `[fit]`, `[lm]`, `[rnc-lm]`, `[transfer]`. Workspace snapshots remain JSON (`train.json`, `seeds.json`, `transfer_info.json`), and the CLI archives the original input as `source_config.toml` / `source_config.json`.

---

### Step 2: Train Model (`cqpes train`)

#### Template A — Clean-Bounded Pure-Energy (`rnc-lm`, `K=4`)

```json
{
    "data": "data",
    "network": { "layers": [20, 60], "activation": "tanh" },
    "fit":     { "epoch": 500, "patience": 50 },
    "rnc-lm":  { "rnc_order": 4, "lambda_floor": 1e-10 },
    "split":   [0.90, 0.05, 0.05],
    "workdir": "runs/clean_k4"
}
```

#### Template B — Heavy-Tail Wide-Range Reactive Pure-Energy (`K=3`, optional `-w`)

```json
{
    "data": "data",
    "network": { "layers": [20, 60], "activation": "tanh" },
    "fit":     { "epoch": 500, "patience": 40 },
    "rnc-lm":  { "rnc_order": 3, "lambda_floor": 1e-8 },
    "split":   [0.90, 0.05, 0.05],
    "workdir": "runs/reactive_k3"
}
```

To downweight >6–10 eV repulsive-wall points on wide reactive surfaces, pass `-w weighting.py`:

```python
# weighting.py — v is relative energy in eV (normalized to mean 1 per split automatically)
def weighting(v: float) -> float:
    e_cut = 4.0  # eV
    return 1.0 if v <= e_cut else (e_cut / v) ** 2
```

```bash
cqpes train config/train.json -w weighting.py
```

#### Template C — Force-Aided Fitting (`E + F`)

```json
{
    "data": "data",
    "network": { "layers": [16, 32], "activation": "tanh" },
    "fit":     { "epoch": 400, "patience": 50, "force_weight": 1.0 },
    "rnc-lm":  { "rnc_order": 3, "lambda_floor": 1e-10 },
    "split":   [0.90, 0.05, 0.05],
    "workdir": "runs/ef_k3"
}
```

#### TOML Template (Equivalent Input)

```toml
data = "data"
workdir = "runs/clean_k4"
split = [0.90, 0.05, 0.05]

[network]
layers = [20, 60]
activation = "tanh"

[fit]
epoch = 500
patience = 50

[rnc-lm]
rnc_order = 4
lambda_floor = 1.0e-10
```

```bash
cqpes train config/train.toml -w weighting.py
```

---

### Step 3: Reproducible Ensembles & Slurm Sweeps (Dual Seeds)

CQPES separates **data splitting** (`split_seed` / `CQPES_TRAIN_SEED`) from **Xavier weight initialization** (`init_seed` / `CQPES_INIT_SEED`):

- **Compare optimizers/architectures fairly**: Pin `seed` in `prepare.json` / `prepare.toml` (or `split_seed` in `train.json` / `train.toml` / `CQPES_TRAIN_SEED`) and fix `CQPES_INIT_SEED=0`.
- **Train a 5-member committee on the same split**: Pin `CQPES_TRAIN_SEED=42` and vary `CQPES_INIT_SEED` (or omit `init_seed` so each run draws a fresh random initialization):

```bash
for s in 0 1 2 3 4; do
    CQPES_TRAIN_SEED=42 CQPES_INIT_SEED=$s cqpes train config/train.json
done
```

Every completed workspace records exact resolved values and sources in **`workdir/seeds.json`** and **`workdir/train.json`** so any run can be reproduced verbatim.

---

### Step 4: Transfer Learning (`cqpes transfer`, Optional)

Prepare the small high-level dataset with the **exact same basis and `alpha`** as the parent, then run:

```json
{
    "parent": "runs/low_level_20261217_120000",
    "data":   "high_level_data",
    "workdir": "runs/high_level_tl",
    "transfer": { "unfreeze_last": 1 },
    "fit":      { "epoch": 300, "patience": 40 },
    "rnc-lm":   { "rnc_order": 2, "lam0": 1e-2, "lambda_floor": 1e-2 },
    "split":    [0.90, 0.05, 0.05],
    "split_seed": 42
}
```

```bash
cqpes transfer config/transfer.json [-w weighting.py]
# or: cqpes transfer config/transfer.toml [-w weighting.py]
```

---

### Step 5: Evaluate, Export & Hand Off to Dynamics (`JaxCWDMC` / `JaxQCT`)

```bash
# Evaluate train/valid/test errors and generate diagnostic plots (eV or wavenumber)
cqpes test runs/clean_k4_20261217_120000/ -u eV
cqpes test runs/clean_k4_20261217_120000/ -u wavenumber

# Export for downstream dynamics engines
cqpes export runs/clean_k4_20261217_120000/ -t jaxpip      # -> export/jaxpip_network.eqx
cqpes export runs/clean_k4_20261217_120000/ -t cpp_header  # -> export/*.inc
cqpes export runs/clean_k4_20261217_120000/ -t potfit      # -> export/{weights,biases}.txt
cqpes export runs/clean_k4_20261217_120000/ -t h5          # -> export/model.h5
```

#### Ecosystem Hand-Off (`JaxPIP` → `JaxCWDMC` & `JaxQCT`)

An exported `jaxpip_network.eqx` + archived `*.json.gz` loads directly in FP64 for pure-JAX dynamics (set `JAX_ENABLE_X64=1` and `jax_default_matmul_precision="highest"` before importing `jax`):

```python
import jax
jax.config.update("jax_enable_x64", True)
jax.config.update("jax_default_matmul_precision", "highest")

from jaxpip.model import PolynomialNeuralNetwork

model = PolynomialNeuralNetwork.from_file(
    basis_file="runs/clean_k4_20261217_120000/basis.json.gz",
    model_file="runs/clean_k4_20261217_120000/export/jaxpip_network.eqx",
)
# JaxQCT callbacks:   energy_fn = model.get_energy (Å -> eV)
#                     eaf_fn    = jax.vmap(model.get_energy_and_forces) (Å -> eV, eV/Å)
# JaxCWDMC callback:  convert xyz_bohr * BOHR_TO_ANGSTROM -> (v_ev - v_min) / HARTREE_TO_EV
```

---

## 4. Troubleshooting Quick Reference

| Symptom | Root Cause | Fix |
| :--- | :--- | :--- |
| Energies off by `27.2114×` after `cqpes prepare` | `.dat` energies were in eV while separate-file mode defaults to `"Hartree"` (or vice versa) | Set `"energy_unit": "eV"` or `"Hartree"` explicitly in the prepare config (`prepare.json` / `prepare.toml`) and re-prepare |
| TOML config cannot express `null` (e.g. `gn_chunk = null`) | TOML has no null value | Omit optional keys to use defaults; write `gn_chunk = "none"` for full-batch `None`; workspace snapshots remain JSON |
| `ValueError: rnc-lm: field 'fd_h_rel' was removed` (or `solve_method` / `step_control`) | Pre-3.0 `train.json` passed to strict 3.0 `RNCConfig` parser | Remove `fd_h_rel`, `solve_method`, `step_control`; rename `lambda_min` → `lambda_floor`, `jacobian_max_num_rows` → `gn_chunk`, `alpha_ga` → `alpha_gn` |
| GPU / host OOM during `rnc-lm` | Explicit `"gn_chunk": null` materialized `(M, P)`, or a very large parameter count ($P \gtrsim 16\text{k}$–$63\text{k}$) hit XLA multi-copy `(P, P)` buffering | Keep `"gn_chunk": "auto"` (or set e.g. `50` for forces / `128`–`1024` for large `P`) and keep `"low_memory": "auto"` (or set `"low_memory": true` with `XLA_PYTHON_CLIENT_ALLOCATOR=platform`) |
| `K=2` stalls or degrades badly on a >10 eV reactive PES | `lambda_floor=1e-10` with `rnc_order=2` overshoots along sparse high-energy directions | Use `rnc_order: 3, lambda_floor: 1e-8`, or `rnc_order: 3/4, lambda_floor: 1e-10` with `patience: 40` and `-w` |
| Validation RMSE bounces upward mid-training on a reactive PES | Sparse ultra-high-energy frames cause late-epoch overfitting | Enable `fit.patience: 30..50` (keep `>= 30` for `K >= 3` warm-up) and/or downweight high energies via `-w` |
| Acceptance rate collapses (`< 10%`) or training stalls immediately | `fletcher: true` or `adaptive_scaling: false` enabled | Set `"adaptive_scaling": true` and `"fletcher": false` |
| `UserWarning: jit=True is not compatible with alpha_gn` | `alpha_gn` gating or `fletcher=true` requires Python-level eager control | Set `"alpha_gn": null` and `"fletcher": false` to run compiled `jit: true` |
| Force errors huge (`> 1 eV/Å`) on a well-trained model | Atom order in `.xyz` differs from basis symmetry blocks, or `float32`/TF32 used at inference | Verify 1:1 atom ordering against basis; enforce `jax_enable_x64=True` and `jax_default_matmul_precision="highest"` |
| `cqpes transfer` rejects `parent` directory | Pointed `parent` at `export/` instead of the training workspace root | Point `parent` at the full workspace containing `train.json`, `alpha.npy`, `ref_energy.npy`, and scaling files |
