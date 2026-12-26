# CQPES (ChongQing Potential Energy Surface)

[![DOI](https://img.shields.io/badge/DOI-10.3390/chemistry7060201-B31B1B)](https://doi.org/10.3390/chemistry7060201)
[![PyPI version](https://img.shields.io/pypi/v/cqpes)](https://pypi.org/project/cqpes/)
[![GitHub license](https://img.shields.io/github/license/CQPES/cqpes-legacy)](https://github.com/CQPES/cqpes-legacy/blob/main/LICENSE)
[![Ask DeepWiki](https://deepwiki.com/badge.svg)](https://deepwiki.com/CQPES/cqpes-legacy)
[![zread](https://img.shields.io/badge/Ask_Zread-_.svg?style=flat&color=00b0aa&labelColor=000000&logo=data%3Aimage%2Fsvg%2Bxml%3Bbase64%2CPHN2ZyB3aWR0aD0iMTYiIGhlaWdodD0iMTYiIHZpZXdCb3g9IjAgMCAxNiAxNiIgZmlsbD0ibm9uZSIgeG1sbnM9Imh0dHA6Ly93d3cudzMub3JnLzIwMDAvc3ZnIj4KPHBhdGggZD0iTTQuOTYxNTYgMS42MDAxSDIuMjQxNTZDMS44ODgxIDEuNjAwMSAxLjYwMTU2IDEuODg2NjQgMS42MDE1NiAyLjI0MDFWNC45NjAxQzEuNjAxNTYgNS4zMTM1NiAxLjg4ODEgNS42MDAxIDIuMjQxNTYgNS42MDAxSDQuOTYxNTZDNS4zMTUwMiA1LjYwMDEgNS42MDE1NiA1LjMxMzU2IDUuNjAxNTYgNC45NjAxVjIuMjQwMUM1LjYwMTU2IDEuODg2NjQgNS4zMTUwMiAxLjYwMDEgNC45NjE1NiAxLjYwMDFaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik00Ljk2MTU2IDEwLjM5OTlIMi4yNDE1NkMxLjg4ODEgMTAuMzk5OSAxLjYwMTU2IDEwLjY4NjQgMS42MDE1NiAxMS4wMzk5VjEzLjc1OTlDMS42MDE1NiAxNC4xMTM0IDEuODg4MSAxNC4zOTk5IDIuMjQxNTYgMTQuMzk5OUg0Ljk2MTU2QzUuMzE1MDIgMTQuMzk5OSA1LjYwMTU2IDE0LjExMzQgNS42MDE1NiAxMy43NTk5VjExLjAzOTlDNS42MDE1NiAxMC42ODY0IDUuMzE1MDIgMTAuMzk5OSA0Ljk2MTU2IDEwLjM5OTlaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik0xMy43NTg0IDEuNjAwMUgxMS4wMzg0QzEwLjY4NSAxLjYwMDEgMTAuMzk4NCAxLjg4NjY0IDEwLjM5ODQgMi4yNDAxVjQuOTYwMUMxMC4zOTg0IDUuMzEzNTYgMTAuNjg1IDUuNjAwMSAxMS4wMzg0IDUuNjAwMUgxMy43NTg0QzE0LjExMTkgNS42MDAxIDE0LjM5ODQgNS4zMTM1NiAxNC4zOTg0IDQuOTYwMVYyLjI0MDFDMTQuMzk4NCAxLjg4NjY0IDE0LjExMTkgMS42MDAxIDEzLjc1ODQgMS42MDAxWiIgZmlsbD0iI2ZmZiIvPgo8cGF0aCBkPSJNNCAxMkwxMiA0TDQgMTJaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik00IDEyTDEyIDQiIHN0cm9rZT0iI2ZmZiIgc3Ryb2tlLXdpZHRoPSIxLjUiIHN0cm9rZS1saW5lY2FwPSJyb3VuZCIvPgo8L3N2Zz4K&logoColor=ffffff)](https://zread.ai/CQPES/cqpes-legacy)

A GPU-aided Python toolkit for developing full-dimensional molecular Potential Energy Surfaces (PESs) with Permutation-Invariant Polynomial Neural Networks (PIP-NN).

Provide *ab initio* geometries and energies (plus optional forces) alongside an MSA or JaxPIP basis; `CQPES` handles descriptor packing, double-precision Levenberg–Marquardt optimization (pure-JAX higher-order RNC-LM or classic TensorFlow LM), weighted least squares, transfer learning, error diagnostics, multi-format model export, and ASE-backed dynamics.

> **Citation**: Li, J.; Song, K.; Li, J. CQPES: A GPU-Aided Software Package for Developing Full-Dimensional Accurate Potential Energy Surfaces by Permutation-Invariant-Polynomial Neural Network. _Chemistry (Basel)_ **2025**, _7_ (6), 201. https://doi.org/10.3390/chemistry7060201.

## Installation & Environment

### Option 1: Pre-Packaged Environment Installers (Recommended)

Download the pre-built CPU or CUDA installer from [Releases](https://github.com/cqpes/cqpes-legacy/releases):

```bash
# CPU environment
bash ./cqpes-cpu-2.3.0-Linux-x86_64.sh

# CUDA environment
cat cqpes-cu129-2.3.0-Linux-x86_64.sh.part* > cqpes-cu129-2.3.0-Linux-x86_64.sh
bash ./cqpes-cu129-2.3.0-Linux-x86_64.sh
```

### Option 2: Install CQPES via `pip`

```bash
conda activate /path/to/cqpes-env

# From PyPI
pip install cqpes

# Or from source
git clone https://github.com/CQPES/cqpes-legacy.git
cd cqpes-legacy
pip install -e .
```

Verify the CLI:

```bash
cqpes -h
```

> **Units at a glance**: Coordinates are in **Å** (`alpha` in **Å**), internal energies `V` in **eV**, and forces in **eV/Å**. In `cqpes prepare`, separate `.xyz + .dat` inputs default to **Hartree** (`"energy_unit": "Hartree"`, override with `"eV"` if needed), while self-describing `.extxyz` files default to **eV** (ASE convention). See [SPEC.md](SPEC.md) for the complete unit and scaling contract.

## Architecture & Data Flow

```text
Raw ab initio data (.xyz + .dat [Hartree|eV], or .extxyz [eV + optional forces])
  + PIP basis (--jaxpip basis.json[.gz]  |  --msa msa.so)
       │
       ▼  cqpes prepare
Prepared CQPESData (data/*.npy: xyz, p [col0=1], V, [force, dp], scalers, [seed.npy])
       │
       ▼  cqpes train [-w weighting.py]   /   cqpes transfer [-w weighting.py]
       ├─ "rnc-lm" -> Pure-JAX RNC-LM (vmap Jacobian + lax.scan + jet order K=1..6, TF-free)
       └─ "lm"     -> Classic TensorFlow / Keras-2 LM (tf_levenberg_marquardt)
       │
       ├──► workdir/ckpt/*.weights.h5     (Keras-2 HDF5 layout, shared across engines)
       ├──► workdir/{train,seeds}.json    (resolved split_seed & init_seed provenance)
       ├──► workdir/{train,valid,test}_idx.txt
       └──► workdir/log/metrics.jsonl     (per-epoch loss, E_RMSE/MAE, F_RMSE/MAE, damp, trials)
                 │
                 ├──► cqpes test <workdir> [-u eV|wavenumber]       (error tables & plots)
                 ├──► cqpes export <workdir> -t jaxpip|cpp_header|potfit|h5
                 └──► cqpes predict / cqpes run                     (ASE Opt, TS, Freq, MD)
```

## Quickstart Workflow

Try these steps in `examples/CH4` or `examples/CH4-with-forces`.

> **Configuration inputs**: `prepare`, `train`, and `transfer` accept `.json` or `.toml` config files, selected automatically by extension. TOML has no `null`: omit optional keys (`ref_energy`, `energy_unit`, `force`, `seed`, `init_seed`, `alpha_gn`, ...) to use defaults, and write `gn_chunk = "none"` where JSON would use `"gn_chunk": null`. Workspace snapshots remain JSON (`workdir/train.json`); CLI runs also archive the original input as `source_config.toml` / `source_config.json`.

### 1. Basis & Dataset Preparation

Build or obtain a PIP basis via [`JaxPIP`](https://github.com/CQPES/JaxPIP) / [JaxPIP Basis Library](https://github.com/CQPES/JaxPIP-Basis-Library) (modern XLA backend) or [`PyMSA-Builder`](https://github.com/CQPES/PyMSA-Builder) (legacy MSA-2.0 Fortran wrapper).

```json
// config/prepare.json (separate xyz + Hartree .dat; for extxyz E+F, point xyz/energy/force to the same .extxyz)
{
    "xyz": "rawdata/CH4.xyz",
    "energy": "rawdata/CH4_CCSD-T.dat",
    "ref_energy": null,
    "energy_unit": "Hartree",
    "alpha": 1.0,
    "seed": 42,
    "output": "data"
}
```

```bash
cqpes prepare config/prepare.json --jaxpip MOL_4_1_5.json.gz
# or: cqpes prepare config/prepare.json --msa msa.cpython-310-x86_64-linux-gnu.so
```

### 2. Model Training (`rnc-lm`)

```json
// config/train.json (fit.lr and fit.batch_size are unused by rnc-lm and may be omitted)
{
    "data": "data",
    "network": { "layers": [20, 60], "activation": "tanh" },
    "fit":     { "epoch": 500, "patience": 50 },
    "rnc-lm":  { "rnc_order": 4, "lambda_floor": 1e-10 },
    "split":   [0.9, 0.05, 0.05],
    "workdir": "model"
}
```

```bash
cqpes train config/train.json [-w weighting.py]
```

The same configuration as TOML (`config/train.toml`):

```toml
data = "data"
workdir = "model"
split = [0.9, 0.05, 0.05]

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
cqpes train config/train.toml [-w weighting.py]
```

#### Recommended `rnc-lm` Configurations

Keep `activation: "tanh"`, `adaptive_scaling: true`, `fletcher: false`, `accept: "strict"`, `t_guess: "one"`, `alpha_gn: null`, `gn_chunk: "auto"` (targets 2048 residual rows), and `low_memory: "auto"` (automatically activates staged donated-buffer execution when free parameters `>= 16384`; override with `true`/`false` if needed; `lambda_hard_min` tracks `min(lambda_floor / 100, 1e-10)` automatically):

| PES Regime | `rnc_order` | `lambda_floor` | `patience` | Notes |
| :--- | :---: | :---: | :---: | :--- |
| **Clean-bounded energy-only** (non-reactive or capped reactive, narrow/moderate energy range) | **`4`** (or `3`) | **`1e-10`** | `0` or `50` | Lowering `lambda_floor` to `1e-10` removes the `1e-8` damping floor with monotonic validation convergence |
| **Heavy-tail wide-range reactive energy-only** (wide energy span with sparse repulsive tail) | **`3`** (safe) or **`4`** | **`1e-8`** (safe) or `1e-10` | **`30`–`50`** *(required)* | Avoid `K=2 + 1e-10`; `K=3, 1e-8` gives the cleanest validation curve; `K=3/4, 1e-10` improves low-energy accuracy with early stopping and/or `-w` |
| **Force-aided (energy + forces)** | **`2`** or **`3`** | **`1e-10`**–**`1e-12`** | `30`–`50` | `gn_chunk: "auto"` scales down automatically by `1 + 3*N_atoms` |
| **Transfer learning (frozen trunk)** | **`2`** | **`1e-2`** (`lam0: 1e-2`) | `30`–`50` | Strong damping regularizes collinear frozen penultimate features |

> `rnc_order >= 3` often holds a short warm-up plateau for the first ~10–18 epochs before dropping sharply; keep `patience >= 30`. Optional `alpha_gn` caps (off by default) accept a scalar or a per-order list indexed by `n - 1` (entry `0` is a placeholder for order 1, entry `n - 1` caps order `n`, and enabling it disables `jit`). Override seeds from the shell with `CQPES_TRAIN_SEED` (split) and `CQPES_INIT_SEED` (Xavier initialization).

### 3. Transfer Learning, Evaluation, Export & Dynamics

```bash
# Transfer learning on a prepared high-level dataset (requires explicit "rnc-lm" or "lm" in transfer.json / transfer.toml)
cqpes transfer config/transfer.json [-w examples/transfer/weighting.py]
cqpes transfer config/transfer.toml [-w examples/transfer/weighting.py]

# Evaluate train/valid/test errors and plot diagnostics (eV or wavenumber)
cqpes test model_20261217_120000/ -u eV

# Export trained PES (jaxpip .eqx, C++ header .inc, potfit Fortran text, or Keras h5)
cqpes export model_20261217_120000/ -t jaxpip

# Predict energies/forces or run ASE Opt / TS / Freq / MD
cqpes predict model_20261217_120000/ traj.xyz -o predicted.xyz
cqpes run model_20261217_120000/ ch4.xyz --opt min --freq
```

## Supported Interfaces & Ecosystem

- **Python / ASE**: `from cqpes import CQPESPot, CQPESCalculator`
- **Pure-JAX Dynamics**: Export `-t jaxpip` (`.eqx` + `*.json.gz`) for direct FP64 use in `JaxCWDMC` (vibrational DMC & hole mining) and `JaxQCT` (batched QCT scattering & kinetics)
- **Fortran / C++ / Quantum-Chemistry Drivers**: [`Fortran`](https://github.com/CQPES/cqpes-legacy/tree/main/examples/CH4/interface/Fortran), [`Gaussian`](https://github.com/CQPES/cqpes-legacy/tree/main/examples/CH4/interface/Gaussian), [`Polyrate`](https://github.com/CQPES/cqpes-legacy-polyrate), [`VENUS96C`](https://github.com/CQPES/cqpes-legacy/tree/main/examples/CH4/interface/VENUS96C), and `cpp_header` (`.inc`)

## Documentation

| Document | Audience & Scope |
| :--- | :--- |
| [SPEC.md](SPEC.md) | Authoritative mathematical formulation, unit/scaling contracts, RNC-LM engine spec, dual-seed precedence, and file schemas. |
| [AGENTS.md](AGENTS.md) | Engineering guardrails, `DO` / `DO NOT` invariants, repository map, and test workflow for coding agents maintaining CQPES. |
| [skills/cqpes/SKILL.md](skills/cqpes/SKILL.md) | Operational Agent Skill with end-to-end templates, tuning guidelines, ensemble recipes, dynamics hand-off, and troubleshooting. |

## Testing

```bash
pytest -v tests/
```

## License

BSD-2-Clause License — see [LICENSE](LICENSE).

## References

- (1) Xie, Z.; Bowman, J. M. Permutationally Invariant Polynomial Basis for Molecular Energy Surface Fitting via Monomial Symmetrization. _J. Chem. Theory Comput._ **2010**, _6_ (1), 26–34. https://doi.org/10.1021/ct9004917.
- (2) Nandi, A.; Qu, C.; Bowman, J. M. Using Gradients in Permutationally Invariant Polynomial Potential Fitting: A Demonstration for CH4 Using as Few as 100 Configurations. _J. Chem. Theory Comput._ **2019**, _15_ (5), 2826–2835. https://doi.org/10.1021/acs.jctc.9b00043.
- (3) Jiang, B.; Guo, H. Permutation Invariant Polynomial Neural Network Approach to Fitting Potential Energy Surfaces. _J. Chem. Phys._ **2013**, _139_ (5). https://doi.org/10.1063/1.4817187.
- (4) Li, J.; Jiang, B.; Guo, H. Permutation Invariant Polynomial Neural Network Approach to Fitting Potential Energy Surfaces. II. Four-Atom Systems. _J. Chem. Phys._ **2013**, _139_ (20). https://doi.org/10.1063/1.4832697.
- (5) Li, J.; Song, K.; Li, J. CQPES: A GPU-Aided Software Package for Developing Full-Dimensional Accurate Potential Energy Surfaces by Permutation-Invariant-Polynomial Neural Network. _Chemistry (Basel)_ **2025**, _7_ (6), 201. https://doi.org/10.3390/chemistry7060201.
- (6) Liu, J.; Zhang, D. H. Higher-Order Geometric Updates for Levenberg-Marquardt Method via Riemann Normal Coordinates. arXiv [cs.LG], 2026. https://doi.org/10.48550/arXiv.2607.07623.
- (7) Nie, J.; Li, Y.; Wang, Z.; Zhang, X.; Li, H. A Physics-Constrained Synergetic Active- and Transfer-Learning Framework for Constructing a Spectroscopically Accurate Full-Dimensional Potential Energy Surface of H2O-N2 Complex. _J. Chem. Theory Comput._ **2026**, _22_ (19), 10352–10365. https://doi.org/10.1021/acs.jctc.6c01295.
