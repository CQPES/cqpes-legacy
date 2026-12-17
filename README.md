# CQPES (ChongQing Potential Energy Surface)

[![DOI](https://img.shields.io/badge/DOI-10.3390/chemistry7060201-B31B1B)](https://doi.org/10.3390/chemistry7060201)
[![PyPI version](https://img.shields.io/pypi/v/cqpes)](https://pypi.org/project/cqpes/)
[![GitHub license](https://img.shields.io/github/license/CQPES/cqpes-legacy)](https://github.com/CQPES/cqpes-legacy/blob/main/LICENSE)
[![Ask DeepWiki](https://deepwiki.com/badge.svg)](https://deepwiki.com/CQPES/cqpes-legacy)
[![zread](https://img.shields.io/badge/Ask_Zread-_.svg?style=flat&color=00b0aa&labelColor=000000&logo=data%3Aimage%2Fsvg%2Bxml%3Bbase64%2CPHN2ZyB3aWR0aD0iMTYiIGhlaWdodD0iMTYiIHZpZXdCb3g9IjAgMCAxNiAxNiIgZmlsbD0ibm9uZSIgeG1sbnM9Imh0dHA6Ly93d3cudzMub3JnLzIwMDAvc3ZnIj4KPHBhdGggZD0iTTQuOTYxNTYgMS42MDAxSDIuMjQxNTZDMS44ODgxIDEuNjAwMSAxLjYwMTU2IDEuODg2NjQgMS42MDE1NiAyLjI0MDFWNC45NjAxQzEuNjAxNTYgNS4zMTM1NiAxLjg4ODEgNS42MDAxIDIuMjQxNTYgNS42MDAxSDQuOTYxNTZDNS4zMTUwMiA1LjYwMDEgNS42MDE1NiA1LjMxMzU2IDUuNjAxNTYgNC45NjAxVjIuMjQwMUM1LjYwMTU2IDEuODg2NjQgNS4zMTUwMiAxLjYwMDEgNC45NjE1NiAxLjYwMDFaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik00Ljk2MTU2IDEwLjM5OTlIMi4yNDE1NkMxLjg4ODEgMTAuMzk5OSAxLjYwMTU2IDEwLjY4NjQgMS42MDE1NiAxMS4wMzk5VjEzLjc1OTlDMS42MDE1NiAxNC4xMTM0IDEuODg4MSAxNC4zOTk5IDIuMjQxNTYgMTQuMzk5OUg0Ljk2MTU2QzUuMzE1MDIgMTQuMzk5OSA1LjYwMTU2IDE0LjExMzQgNS42MDE1NiAxMy43NTk5VjExLjAzOTlDNS42MDE1NiAxMC42ODY0IDUuMzE1MDIgMTAuMzk5OSA0Ljk2MTU2IDEwLjM5OTlaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik0xMy43NTg0IDEuNjAwMUgxMS4wMzg0QzEwLjY4NSAxLjYwMDEgMTAuMzk4NCAxLjg4NjY0IDEwLjM5ODQgMi4yNDAxVjQuOTYwMUMxMC4zOTg0IDUuMzEzNTYgMTAuNjg1IDUuNjAwMSAxMS4wMzg0IDUuNjAwMUgxMy43NTg0QzE0LjExMTkgNS42MDAxIDE0LjM5ODQgNS4zMTM1NiAxNC4zOTg0IDQuOTYwMVYyLjI0MDFDMTQuMzk4NCAxLjg4NjY0IDE0LjExMTkgMS42MDAxIDEzLjc1ODQgMS42MDAxWiIgZmlsbD0iI2ZmZiIvPgo8cGF0aCBkPSJNNCAxMkwxMiA0TDQgMTJaIiBmaWxsPSIjZmZmIi8%2BCjxwYXRoIGQ9Ik00IDEyTDEyIDQiIHN0cm9rZT0iI2ZmZiIgc3Ryb2tlLXdpZHRoPSIxLjUiIHN0cm9rZS1saW5lY2FwPSJyb3VuZCIvPgo8L3N2Zz4K&logoColor=ffffff)](https://zread.ai/CQPES/cqpes-legacy)

This package is a Python implementation of potential energy surface (PES) fitting with permutational invariant polynomials neural network (PIP-NN).

Paper: [CQPES: A GPU-Aided Software Package for Developing Full-Dimensional Accurate Potential Energy Surfaces by Permutation-Invariant-Polynomial Neural Network](https://doi.org/10.3390/chemistry7060201)

If CQPES helps your work, please cite correctly.

> Li, J.; Song, K.; Li, J. CQPES: A GPU-Aided Software Package for Developing Full-Dimensional Accurate Potential Energy Surfaces by Permutation-Invariant-Polynomial Neural Network. _Chemistry (Basel)_ **2025**, _7_ (6), 201. https://doi.org/10.3390/chemistry7060201.

## Installation

We provide pre-packaged installers including all dependencies (TensorFlow, CUDA, etc.). This is the most stable way to use CQPES.

### Step 1: Deploy the Environment

Download the installer from [Releases](https://github.com/cqpes/cqpes-legacy/releases).

Run the installer:

```bash
# cpu version
$ bash ./cqpes-cpu-2.3.0-Linux-x86_64.sh
# cuda version
$ cat cqpes-cu129-2.3.0-Linux-x86_64.sh.part* > cqpes-cu129-2.3.0-Linux-x86_64.sh
$ bash ./cqpes-cu129-2.3.0-Linux-x86_64.sh
```

### Step 2: Install CQPES

Activate your environment first:

```
$ conda activate /path/to/cqpes-env
```

For standard users, simply install via `pip`:

```bash
(cqpes-env)$ pip install cqpes
```

For beginners and developers, or offline environments, clone the repository and install from source:

```bash

(cqpes-env)$ git clone https://github.com/CQPES/cqpes-legacy.git
(cqpes-env)$ cd cqpes-legacy
# For users
(cqpes-env)$ pip install .
# For developers
(cqpes-env)$ pip install -e .
```

### Step 3: Verify the installation

```bash
(cqpes-env)$ cqpes -h
usage: cqpes [-h] [-v] {prepare,train,transfer,test,export,predict,run} ...

CQPES: GPU-Aided Potential Energy Surface Development Toolkit

positional arguments:
  {prepare,train,transfer,test,export,predict,run}
                        Sub-commands
    prepare             Prepare dataset from raw files
    train               Train PIP-NN model via Keras & TensorFlow
    transfer            Refine a trained PIP-NN PES by transfer learning
    test                Evaluate model performance and plot errors
    export              Export trained model for dynamics interfaces
    predict             Predict energies for a given XYZ trajectory
    run                 Run tasks (Opt, TS, Freq, MD) using trained PES via ASE

options:
  -h, --help            show this help message and exit
  -v, --version         show program's version number and exit
```

## The CQPES Workflow

CQPES provides a unified Command Line Interface (CLI) for the entire PES development lifecycle: from data preparation and training, to model evaluation and dynamic simulations.

You can try the following steps in directory `examples/CH4`!

## Step 0. Choose Your Backend

CQPES now supports two powerful backends to balance compatibility and performance:

| Feature | **MSA (Legacy)** | **JaxPIP (Modern)** |
| :---: | :---: | :---: |
| **Core Engine** | TensorFlow + Keras | JAX + Equinox |
| **PIP Logic** | `f2py` Dynamic Linking Library (wrapper for MSA-2.0) | Native JaxPIP Implementation |
| **Derivatives** | Analytical (Hybrid Fortran-based & Tensorflow) | Automatic Differentiation |
| **Performance** | Baseline | Extreme (XLA Optimized) |

### Step 1. Generate PIP Basis

#### MSA Backend

We provide a wrapper for MSA-2.0 to generate the PIP basis. Clone the builder repository:

```bash
(cqpes-env)$ git clone https://github.com/CQPES/PyMSA-Builder.git
(cqpes-env)$ cd PyMSA-Builder
(cqpes-env)$ python3 build.py
```

Follow the interactive prompts to configure your molecular system (e.g., `4 1` for an A<sub>4</sub>B system like CH<sub>4</sub>). Once built, copy the generated .so library into your working directory.

#### JaxPIP Backend

1. **Basis Conversion**: Convert your existing PIP definitions to JaxPIP JSON format using the cli tool [`jaxpip bas2json`](https://github.com/CQPES/JaxPIP).
2. **Library**: You can also find pre-computed basis sets in the [JaxPIP Basis Library](https://github.com/CQPES/JaxPIP-Basis-Library).


### Step 2: Prepare Dataset

Two input formats are supported for the raw data:

**Legacy plain-text** - a standard xyz file plus a plain-text file of absolute electronic energies (one per frame, in **Hartree**). A reference energy is subtracted (`ref_energy` in the config, default: the dataset minimum) and the dataset stores `V = (E - E_ref)` in eV together with the reference:

```json
{
    "xyz": "rawdata/CH4.xyz",
    "energy": "rawdata/CH4_CCSD-T.dat",
    "ref_energy": null,
    "alpha": 1.0,
    "output": "data"
}
```

**extxyz** - a single self-describing extxyz file; point `xyz` and `energy` at the same file and the embedded energies (in **eV**, ASE convention) are used **as-is**: they are V, the quantity the PES reproduces verbatim - no reference is subtracted and `ref_energy` is ignored:

```json
{
    "xyz": "rawdata/CH4.extxyz",
    "energy": "rawdata/CH4.extxyz",
    "alpha": 1.0,
    "output": "data"
}
```

Pack them into efficient NumPy arrays using the prepare command:

`MSA`:

```bash
(cqpes-env)$ cqpes prepare config/prepare.json --msa msa.cpython-310-x86_64-linux-gnu.so
```

`JaxPIP`:

```bash
(cqpes-env)$ cqpes prepare config/prepare.json --jaxpip MOL_x_y_z_k.json
```

This handles the Morse-like variable transformations and structural unpacking automatically based on your JSON configuration.

### Step 3: Model Training

Train the PIP-NN model using Levenberg-Marquardt (LM) or other optimizers defined in your configuration file:

```bash
(cqpes-env)$ cqpes train config/train.json
```

The trained models and training logs will be saved in a timestamped output path for model, e.g., `model_20260315_123751`.

The training log reports physical-unit errors alongside the scaled LM loss: `E_MAE/E_RMSE` in meV and, for force-aided fits, `F_MAE/F_RMSE` in meV/Angstrom.
 
#### Weighting Function
 
By default, all samples are weighted equally. To emphasize specific energy regions (e.g., near the potential well), provide a custom weighting function via the `-w` / `--weighting` flag:
 
```bash
(cqpes-env)$ cqpes train config/train.json -w weighting.py
```

If the flag is omitted, CQPES reports that uniform weighting is active.

> **What the weights do depends on the engine.** With `rnc-lm` (the JAX engine), `-w` defines a **weighted least-squares** problem: the weight enters the residual (`r = sqrt(w) * (y - pred)`), so it changes the Jacobian (`JᵀWJ`), the RNC solution and the fitted objective — exactly as `∑ w·(y−pred)²`. Weights are normalised to mean 1 (per split), which makes an overall rescaling of the weighting function a no-op (important because `λ·D` does not scale with `w`) and makes `loss == wmse` and `val_loss == val_wmse`; `mse` remains the unweighted reference. `val_wmse` drives early stopping and the checkpoint selection (`monitor="val_wmse"`, `save_best_only`). Without `-w` every weight is 1, i.e. the plain unweighted problem; the engine was rewritten in 3.0, so its numbers are not bit-comparable with pre-3.0 runs.
>
> With the classic `lm` engine, `-w` keeps its upstream behaviour: the weights only reach Keras' metric stream, so the **fitted objective stays unweighted** and only the reported/monitored errors are weighted. That engine (upstream `tf_levenberg_marquardt`) is untouched by 3.0: without `-w` its results are bit-identical to v2.4.0. `transfer_info.json` records which convention applied (`weighting_semantics.mode` = `objective` vs `log`).

#### Force-Aided Fitting (Gradients)

CQPES can fit energies and forces simultaneously. Force-aided fitting uses a **single extxyz file**: point `xyz`, `energy` and `force` at the same file in your `prepare.json`:

```json
{
    "xyz": "rawdata/CH4.extxyz",
    "energy": "rawdata/CH4.extxyz",
    "force": "rawdata/CH4.extxyz",
    "alpha": 1.0,
    "output": "data"
}
```

Coordinates, energies and forces are extracted from the file, following ASE conventions: energies in eV, forces in eV/Angstrom. The energy values are used **as-is** (they are V, the quantity the PES reproduces verbatim - no reference is subtracted, and `ref_energy` is ignored in this mode). Structures with a periodic boundary are rejected unless the cell is a vacuum box much larger than the molecule (a warning is printed).

Any tool that writes extxyz works - for a DeePMD-kit dataset, four lines of `dpdata` produce it:

```python
import dpdata
from ase.io import write
frames = [dpdata.LabeledSystem(d, fmt="deepmd/npy").to_ase_structure()
          for d in ["00.data/training_data", "00.data/validation_data"]]
write("dataset.extxyz", [a for split in frames for a in split])
```

During `prepare`, the PIP Jacobian `dp/dxyz` is stored in the dataset (`dbemsav` for the `MSA` backend, forward-mode AD for `JaxPIP`). During training, the force residuals

```
F = -dV/dxyz = -(dV/dy · dX/dp · dp/dxyz) · (dy/dX)
```

are assembled per sample — `dy/dX` via an analytic matmul chain, the constant factors folded into a scale vector — and appended to the LM residual vector, so `tf_levenberg_marquardt` fits energies and forces in one shot (fully FP64).

Both residual blocks are normalized to O(1) before fitting: energies via the min-max scaling to `[-1, 1]`, forces by their dataset RMS (DeePMD-style `sigma_F`), so the loss is

```
loss = MSE(ΔE / s_E) + force_weight · MSE(ΔF / F_rms)
```

and `fit.force_weight` in `train.json` is a dataset-independent relative weight (`1` balances the two relative errors). The "physical" balance where a 1 meV/Å force error counts the same as a 1 meV energy error corresponds to `force_weight = (F_rms / s_E)²` with `s_E = (V_max - V_min) / 2` — about `98` for the CH₄ example below.

See [`examples/CH4-with-forces`](examples/CH4-with-forces) (DeePMD data) and [`examples/CH4-MSA-2.0`](examples/CH4-MSA-2.0) (MSA-2.0 `geom.inp` data) for complete runs.

#### Optimizer Engines: `lm` vs `rnc-lm`

The `train.json` config selects the engine by top-level key. The two keys are
**mutually exclusive** (specifying both raises a `ValueError`); if neither is
present the `lm` defaults are used, so old configs keep working.

- `"lm"` -- classic damped LM with retry, through the upstream
  [`tf_levenberg_marquardt`](https://github.com/fyusr/tf_levenberg_marquardt)
  package (TensorFlow).  Unchanged.
- `"rnc-lm"` -- the **JAX RNC-LM engine** (`cqpes.rnc`, Ref. (6)): the LM
  direction is carried along an order-`K` Riemann-normal-coordinate curve
  `theta(t) = theta + sum_q t^q/q! c_q`, with the Taylor coefficients solved
  from the geodesic defect recursion using one Cholesky factorization, exact
  Taylor-mode derivatives (`jax.experimental.jet`) and the weighted residual
  `sqrt(w) * (y - pred)`.  Curve length `t` and damping `lambda` are controlled
  separately (paper Sec. 4.4).  Small data sets (parameters > residuals) take
  the minimum-norm branch (Woodbury factorization of `J Jᵀ`), announced as
  `solve=augmented` in the `[ENGINE]` line.

The engine is announced in the training log (`[ENGINE] tf_levenberg_marquardt`
or `[ENGINE] cqpes.rnc`).  The config **schema is engine specific** -- RNC
fields are never read by the `lm` engine, and vice versa.

> **GPU usage.** `rnc-lm` fits in JAX, and its checkpoints are Keras'
> HDF5 *weight schema* (`model/layers/<layer>/vars/{0,1}`) written directly with
> `h5py` (`cqpes.utils.weights.save_arrays`), so a JAX fit imports no
> TensorFlow at all. Where TF is used next to JAX (`cqpes transfer` loading a
> parent, `cqpes test`/`export` reading a checkpoint) it is initialised with its
> GPU *hidden* (`tf.config.set_visible_devices([], "GPU")`), so it cannot
> reserve the card the JAX engine is running on. `lm` keeps the GPU for
> TensorFlow, which *is* that engine. No environment variables
> (`TF_FORCE_GPU_ALLOW_GROWTH`, `XLA_PYTHON_CLIENT_*`) are needed for either
> path, and checkpoints stay interchangeable with every earlier release.  The two engines live
in different stacks: `cqpes.rnc` is JAX-only (TensorFlow is touched only to
serialize the checkpoint), `lm` is the classic TensorFlow path.  The old
vendored TF fork of RNC-LM (v2.4/v2.5 `cqpes.lm`) has been **removed** in 3.0;
its checkpoints still load, because both engines write the same
`model/layers/...` HDF5 layout (`cqpes.utils.weights`).

Example `rnc-lm` section (defaults shown; any field may be omitted):

```json
{
    "network": { "layers": [32, 64], "activation": "tanh" },
    "fit":     { "lr": 0.5, "epoch": 1000, "batch_size": -1 },
    "rnc-lm": {
        "rnc_order": 2,
        "accept": "strict",
        "eta_acc": 0.1,
        "beta_min": 0.3,
        "beta_max": 0.5,
        "max_t_retries": 3,
        "inc_factor": 2.0,
        "dec_factor": 3.0,
        "lam0": 1e-3,
        "lambda_floor": 1e-8,
        "lambda_hard_min": 1e-10,
        "lambda_max": 1e10,
        "adaptive_scaling": true,
        "fletcher": false,
        "gn_scale": null,
        "gn_chunk": null,
        "alpha_gn": null
    }
}
```

Field notes:

- `rnc_order` -- truncation order `K` (1..6).  `1` = the plain LM direction
  realized with the trust-ratio control; `2` adds the geodesic correction
  `c2 = G^-1 (-J^T R2)` (this is LM-GA); `3,4` add the moving-tangent-space
  terms.  All orders reuse the same factorization.
- `accept` -- `"strict"` follows the paper (`rho > eta_acc`); `"any_decrease"`
  accepts any real loss decrease.
- `max_t_retries` -- curve-length trials per direction.  When the curve search
  is exhausted only then is `lambda` raised and the curve rebuilt, so `t` and
  `lambda` stay separate knobs.
- `inc_factor` / `dec_factor` -- damping factors (paper Eq. 40: 2 and 3).
- `lambda_floor` -- floor of the `lambda / dec_factor` branch;
  `lambda_hard_min` / `lambda_max` are the hard bounds (reaching `lambda_max`
  stops the fit).
- `gn_scale` -- multiplier of `J^T J` and the right-hand side: `null` (default)
  means `1/M`, i.e. the objective `1/2 mean(r^2)`; `1.0` reproduces the paper's
  `C = 1/2 ||r||^2`.
- `gn_chunk` -- batch chunk size when accumulating `J^T J` (bounds peak memory;
  `null` = one pass).
- `jit` -- compile the heavy part of an epoch (default `true`). The jitted and
  eager paths take the same decisions (`sigma`, `loss_t`, the damping scale, the
  stopping criteria) but are **not** bit-identical over long runs: XLA and the
  eager lowering sum in a different order (~1e-7 relative on the trial loss), and
  a trust ratio sitting on a `rho` threshold can then send `lambda` down a
  different branch. Short runs agree to roundoff; set `"jit": false` for
  bit-reproducible trajectories (it costs several times the wall clock).
- `t_guess` -- `"one"` (default, the paper: every new curve is first tried at
  `t = 1`) or `"quadratic"` (warm start from the objective's Taylor
  coefficients; fewer wasted curve evaluations for `rnc_order <= 2`, but it
  under-estimates the length a high-order curve can afford).
- `alpha_gn` -- optional per-order norm cap `||c_n||/n! <= alpha * ||c_1||`.
  A scalar applies to every order `n >= 2`; a list is indexed by `n - 1` (entry
  0 is an unused placeholder for order 1, entry `n-1` caps order `n`, `0`
  disables that order) and is normalised to `rnc_order` entries -- a 1-element
  list is read as the scalar and a short/long list is padded/truncated with a
  warning.  Off by default; useful when a nearly singular `G` amplifies
  high-order coefficients.  A positive table (like `fletcher: true`) switches
  `jit` off automatically.

Upgrading a pre-3.0 config: `fd_h_rel` is gone (the engine uses exact Taylor
coefficients) and is a hard error when training; `alpha_ga`,
`jacobian_max_num_rows` and `lambda_min` are accepted as deprecated aliases
(`alpha_gn`, `gn_chunk`, `lambda_floor`).  Snapshots written by older versions
still load for `export`/`test` (those fields are dropped with a warning).

### Step 4: Transfer Learning (Optional)

`cqpes transfer` refines an already trained PES against a small high-level data set (e.g. a composite CCSD(T)-F12/CBS plus post-CCSD(T) correction). The frozen trunk keeps the global representation learned from the large low-level data set, while the trailing Dense layer(s) adapt the PES to the high-level energies. This is useful when:

- the low-level PES already covers the full configuration space;
- the high-level correction is small and smooth;
- high-level single points are expensive, so the high-level set is much smaller than the low-level training set.

The high-level data set is prepared like any other data set, but it **must use the same PIP basis, `alpha` and atom ordering as the parent**:

```json
{
    "xyz": "rawdata/high_level.xyz",
    "energy": "rawdata/high_level_energy.dat",
    "ref_energy": 0.0,
    "alpha": 2.1,
    "output": "high_data"
}
```

```bash
(cqpes-env)$ cqpes prepare config/prepare_high.json --jaxpip MOL_basis.json.gz
```

Point `transfer.json` at the parent workspace and at the prepared high-level data:

```json
{
    "parent": "runs/F1_20261202_001621",
    "data":   "runs/high_level/data",
    "workdir": "runs/F1_TL",
    "transfer": {
        "unfreeze_last": 1
    },
    "fit": {"lr": 0.5, "epoch": 1000, "batch_size": -1},
    "rnc-lm": { "rnc_order": 2, "lam0": 1e-2, "lambda_floor": 1e-2 },
    "split": [0.9, 0.05, 0.05]
}
```

> **An engine block is mandatory.** It is *not* inherited from the parent `train.json`. A configuration tuned for the full network (thousands of parameters, dense well-conditioned Jacobian) does not regularize a 33-65 parameter linear head on frozen features: the penultimate-feature matrix has condition number ~4e8, so an unregularized least squares gives a good in-sample fit and a much worse held-out one.
>
> **Either engine works for transfer.** `"lm"` runs the classic TensorFlow LM;
> `"rnc-lm"` runs the JAX engine with the trunk frozen through a parameter mask
> (the solve happens in the free subspace, i.e. exactly the last
> `unfreeze_last` Dense layer(s) are trained). The `[ENGINE]` line announces the
> choice and `transfer_info.json` records the frozen/trainable counts.

```bash
(cqpes-env)$ cqpes transfer transfer.json
```

Optional sample weighting uses the same pluggable mechanism as `cqpes train -w`:

```bash
(cqpes-env)$ cqpes transfer transfer.json -w examples/transfer/weighting.py
```

The weighting file defines `def weighting(v): ...`, where `v` is the high-level target energy in eV. Without `-w`, all high-level points are weighted equally. See [`examples/transfer/weighting.py`](examples/transfer/weighting.py) for a SynATL-style example.

> **Same semantics as `cqpes train -w`.** The weights enter the fitted objective through the residual (`r = sqrt(w) · (y − y_hat)`), i.e. the TL fit is a genuine weighted least squares; they are not merely a metric. Per-split mean-1 normalisation keeps `loss == wmse` and `val_loss == val_wmse`, and the reported `wRMSE` uses the weight linearly, normalised as `sqrt(Σ w e² / Σ w)`; `transfer_info.json` records this under `weighting_semantics`. (Until v2.4 the two pipelines disagreed — `transfer` weighted the fit, `train` only the metrics; they are now aligned on the weighted fit.)

The command reuses the parent's input/output scaling and PIP basis, and writes a normal CQPES workspace:

```text
runs/F1_TL_<timestamp>/
    ckpt/                 # fine-tuned weights
    train.json            # child config (data, network, LM engine)
    transfer_data/        # high-level data with parent scaling
    transfer_info.json    # frozen layers, engine, before/after errors
```

The engine is always the upstream `tf_levenberg_marquardt` package (classic LM), announced in the `[ENGINE]` log line and recorded in `transfer_info.json`. An underdetermined fit (more trainable parameters than residuals) is handled by the classic engine natively.

The result can be evaluated and exported exactly like a normal model:

```bash
(cqpes-env)$ cqpes test runs/F1_TL_<timestamp>/
(cqpes-env)$ cqpes export -t jaxpip runs/F1_TL_<timestamp>/
```

Notes:

- `unfreeze_last: 1` trains only the output layer (e.g. 71 parameters for a 44-70-70-1 network); `2` also unfreezes the last hidden layer and usually needs more high-level points.
- The high-level set must be large enough for the number of unfrozen parameters and must cover the variability of the correction. Check the held-out split with `cqpes test` before production use.
- The parent must be a cqpes workspace (`train.json`, `alpha.npy` and `ref_energy.npy` are required). An `export/` directory on its own is *not* a parent: it carries neither the architecture nor the scaling.
- Parent **weights** come from `ckpt/*.h5`, else `cpp_header/*.inc`, else `export/model.h5`, else `export/*.eqx` (first source that is present wins; `transfer.init_from` picks one explicitly).
- The parent **scaling** comes from `p_min/p_max/V_min/V_max.npy`, else `cpp_header/{pavg,pdel}.inc` (`min = pavg - pdel`, the same numbers), else the `scaler` of an exported `.eqx`. A workspace that exported a C++ header but never wrote a checkpoint is therefore still a valid parent.
- Because the parent scaling is reused, do not re-scale or re-normalize the high-level data.

### Step 5. Model Evaluation

Evaluate the accuracy of your trained PES against the test set:

```bash
(cqpes-env)$ cqpes test model_20260315_123751/
```

This will automatically compute MAE, MSE, and RMSE for your training, validation, and test subsets. Additionally, fitting error scatter plots and histograms will be generated and saved in the model path for visual diagnostics.

For datasets with forces, a second table reports force MAE/RMSE/MaxErr (meV/Angstrom) together with the per-frame force-norm error and the cosine similarity between predicted and reference force vectors.

### Step 6. Model Export

CQPES can be exported in 2 formats:

- Standard Keras `h5` format, required by `predict` and `run` commands if `MSA` backend used.
- Experimental `JaxPIP` format, required by `predict` and `run` commands if `JaxPIP` backend used.
- Legacy `potfit` plain text format, compatible with fortran interface for software like Polyrate, VENUS96C, or Caracal.

```bash
(cqpes-env)$ cqpes export -t h5 model_20260315_123751/
(cqpes-env)$ cqpes export -t jaxpip model_20260315_123751/
(cqpes-env)$ cqpes export -t potfit model_20260315_123751/
```

The exported files will be stored in model path.

### Step 7. Property Prediction

```bash
(cqpes-env)$ cqpes predict model_20260315_123751 new_trajectory.xyz --output predictions.xyz
```

### Step 8. Running Simulations

CQPES is fully integrated with the Atomic Simulation Environment (ASE). You can perform high-level computational chemistry tasks directly via the CLI:

```bash
# Geometry optimization followed by analytical frequency analysis
(cqpes-env)$ cqpes run model_20260315_123751 ch4.xyz --opt min --freq

# Transition State (TS) search (requires Sella)
(cqpes-env)$ cqpes run model_20260315_123751 guess_ts.xyz --opt ts --freq

# Molecular Dynamics (NVT ensemble at 300K)
(cqpes-env)$ cqpes run model_20260315_123751 input.xyz --md nvt --temp 300.0 --dt 1.0 --steps 5000 -o md.xyz
```

## Supported Interfaces & Interoperability

### Python

```python
from cqpes import CQPESPot, CQPESCalculator
```

### Fortran

[`examples/CH4/interface/Fortran`](https://github.com/CQPES/cqpes-legacy/tree/main/examples/CH4/interface/Fortran)

### Gaussian

[`examples/CH4/interface/Gaussian`](https://github.com/CQPES/cqpes-legacy/tree/main/examples/CH4/interface/Gaussian)

### Polyrate

[CQPES Legacy + Polyrate](https://github.com/CQPES/cqpes-legacy-polyrate)

### VENUS96

[`examples/CH4/interface/VENUS96C`](https://github.com/CQPES/cqpes-legacy/tree/main/examples/CH4/interface/VENUS96C)

### Caracal

## Reference

- (1) Xie, Z.; Bowman, J. M. Permutationally Invariant Polynomial Basis for Molecular Energy Surface Fitting via Monomial Symmetrization. _J. Chem. Theory Comput._ **2010**, _6_ (1), 26–34. https://doi.org/10.1021/ct9004917.
- (2) Nandi, A.; Qu, C.; Bowman, J. M. Using Gradients in Permutationally Invariant Polynomial Potential Fitting: A Demonstration for CH4 Using as Few as 100 Configurations. _J. Chem. Theory Comput._ **2019**, _15_ (5), 2826–2835. https://doi.org/10.1021/acs.jctc.9b00043.
- (3) Jiang, B.; Guo, H. Permutation Invariant Polynomial Neural Network Approach to Fitting Potential Energy Surfaces. _J. Chem. Phys._ **2013**, _139_ (5). https://doi.org/10.1063/1.4817187.
- (4) Li, J.; Jiang, B.; Guo, H. Permutation Invariant Polynomial Neural Network Approach to Fitting Potential Energy Surfaces. II. Four-Atom Systems. _J. Chem. Phys._ **2013**, _139_ (20). https://doi.org/10.1063/1.4832697.
- (5) Li, J.; Song, K.; Li, J. CQPES: A GPU-Aided Software Package for Developing Full-Dimensional Accurate Potential Energy Surfaces by Permutation-Invariant-Polynomial Neural Network. _Chemistry (Basel)_ **2025**, _7_ (6), 201. https://doi.org/10.3390/chemistry7060201.
- (6) Liu, J.; Zhang, D. H. Higher-Order Geometric Updates for Levenberg-Marquardt Method via Riemann Normal Coordinates. arXiv [cs.LG], 2026. https://doi.org/10.48550/arXiv.2607.07623.
