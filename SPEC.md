# CQPES Technical Specification

This document is the authoritative mathematical, algorithmic, and architectural specification for **CQPES** (`cqpes-legacy`). Anyone designing, modifying, reviewing, or extending code in this repository must preserve the contracts and invariants defined below.

---

## 1. Mission, Architecture, and Framework Isolation

`CQPES` is an end-to-end toolkit for developing full-dimensional molecular Potential Energy Surfaces (PESs) with Permutation-Invariant Polynomial Neural Networks (PIP-NN). Its lifecycle spans raw *ab initio* data preparation (`prepare`), energy-only or force-aided Levenberg–Marquardt training (`train`), transfer learning (`transfer`), quantitative evaluation (`test`), multi-format model export (`export`), and ASE-backed property prediction / dynamics (`predict`, `run`).

Core architectural principles:

1. **Dual Descriptor Backends**:
   - **MSA (`--msa`)**: Legacy Fortran-compiled `f2py` shared libraries (MSA-2.0 `basis.evmono`, `basis.evpoly`, `gradient.dbemsav`).
   - **JaxPIP (`--jaxpip`)**: Native JAX/Equinox `PolynomialDescriptor` consuming `.json` / `.json.gz` `InvariantBasis` files (including MSA, FI, and Global SC-PIP bases) with exact forward-mode AD (`jax.jacfwd`) for $\partial p / \partial \mathbf{R}$.
2. **Strict JAX / TensorFlow Stack Isolation (`cqpes/_env.py`)**:
   - **`rnc-lm` (JAX RNC-LM engine, `cqpes/rnc/`) + downstream tools (`test`, `export`, MSA `predict`/`run`)**: Completely **TensorFlow-free**. Checkpoints and Keras-2-compatible `export/model.h5` are read/written directly via `h5py` (`cqpes/utils/weights.py`), while `cqpes test` and `CQPESMSAPot` evaluate the MLP and its analytic input gradient in pure `float64` NumPy (`cqpes/utils/mlp.py`). Enforced by `tests/test_weights.py::NoTensorFlowInJaxTrainingTest` and `tests/test_tf_free_and_fixes.py`.
   - **`lm` (Classic TensorFlow LM)**: Uses upstream `tf_levenberg_marquardt` and Keras 2 (`tf_keras`), imported lazily only when `"lm"` is explicitly selected.
   - **GPU Policy**: `_setup_tensorflow` supports `"hidden"` (hides GPUs from TF via `tf.config.set_visible_devices([], "GPU")` without touching `CUDA_VISIBLE_DEVICES`), `"growth"`, and `"full"`. `_setup_jax` defaults `XLA_PYTHON_CLIENT_PREALLOCATE="false"` and enables `jax_enable_x64=True`.
3. **Double Precision Everywhere**:
   - Both stacks enforce IEEE-754 `float64` (`jax_enable_x64=True`, `tf.keras.backend.set_floatx("float64")`). PIP features amplified by min-max scaling and analytic gradients degrade catastrophically in `float32` / `TF32`.
4. **Explicit, Transparent Configuration**:
   - All optimizer parameters in `RNCConfig` are explicit fields (no hidden preset bundles). Hand-written configs are validated strictly (`strict=True`), while historical workspace snapshots are loaded leniently (`strict_rnc=False`) so pre-3.0 workspaces always remain readable by `test`, `export`, and `transfer`.
   - Hand-written `prepare` / `train` / `transfer` configs may be JSON or TOML (`.json` / `.toml`, dispatched by extension; TOML is read with the Python 3.11 standard-library `tomllib`). Workspace snapshots remain JSON.

---

## 2. Units, Coordinates, and Scaling Contracts

### 2.1 Physical Units

| Quantity | Storage / Internal Unit | Notes & Boundaries |
| :--- | :--- | :--- |
| Cartesian coordinates (`xyz`) | Ångström ($\text{\AA}$) | Atom order is bound 1:1 to upper-triangular pair order `np.triu_indices(N_atoms, k=1)`. **Never reorder atoms.** |
| Morse range parameter (`alpha`) | Ångström ($\text{\AA}$) | Enters Morse-like variables $y_{ij} = \exp(-r_{ij} / \alpha)$. |
| PIP vector (`p`) | Dimensionless | Shape `(N, N_pip)` with **constant orbit in column 0** (`p[:, 0] == 1.0`). Network consumes `X[:, 1:]` (`N_feat = N_pip - 1`). |
| PIP Jacobian (`dp`) | $\text{\AA}^{-1}$ | Shape `(N, 3 * N_atoms, N_pip)`, ordered identically to `p`; optional (present only for force-aided datasets). |
| Potential energy (`V`) | $\text{eV}$ | Relative to `ref_energy` in separate-file mode; taken as-is in `extxyz` mode. |
| Reference energy (`ref_energy`) | Matches `energy_unit` (`Hartree` or `eV`) | `0.0` for `extxyz`; dataset minimum or configured `ref_energy` for separate `.xyz + .dat`. |
| Atomic forces (`F`) | $\text{eV}/\text{\AA}$ | Physical force $\mathbf{F} = -\partial V / \partial \mathbf{R}$, shape `(N, N_atoms, 3)`. |
| Training & test error logs | $\text{meV}$, $\text{meV}/\text{\AA}$ (or $\text{cm}^{-1}$) | `cqpes test -u eV \| wavenumber` controls plot/report energy unit; conversion constant `ase.units.Hartree` (CODATA). |

### 2.2 Input Energy Unit Resolution (`PrepareConfig`)

- **Separate files (`xyz` + plain-text `energy` `.dat`)**: `resolved_energy_unit` defaults to `"Hartree"` and computes $V = (E - E_{\text{ref}}) \times \text{Hartree}$ via `ase.units.Hartree`. Setting `"energy_unit": "eV"` disables the Hartree multiplier ($V = E - E_{\text{ref}}$).
- **Single self-describing `extxyz` (`xyz == energy`, required when `force` is set)**: `resolved_energy_unit` defaults to `"eV"` (ASE convention); embedded energies are taken verbatim as $V$ with `ref_energy = 0.0` (if `"energy_unit": "Hartree"` is explicitly set, energies are multiplied by `Hartree`).
- Force-aided fitting requires pointing `xyz`, `energy`, and `force` at the **same** `extxyz` file.

### 2.3 Min-Max Scaling (`CQPESData`)

All features `p` and energies `V` are rescaled linearly into $[-1, 1]$ using dataset bounds $(p_{\min}, p_{\max})$ and $(V_{\min}, V_{\max})$:

$$
X = \frac{2\,(p - p_{\min})}{p_{\max} - p_{\min}} - 1, \qquad
y = \frac{2\,(V - V_{\min})}{V_{\max} - V_{\min}} - 1, \qquad
V = V_{\min} + \frac{y + 1}{2}\,(V_{\max} - V_{\min}).
$$

Zero-span columns ($p_{\max} = p_{\min}$, including constant column `p[:, 0] == 1.0`) map safely to `0.0` with zero chain-rule derivative ($\mathbf{v}_{p,\text{scale}} = 0$); the network strictly takes `X[:, 1:]` as input.

---

## 3. Mathematical Formulation: WLS Objective and Analytic Force Head

### 3.1 Weighted Least Squares (WLS)

Given an optional weighting script (`-w weighting.py` defining `weighting(v) -> float` with $v$ in eV):

1. Raw weights $w_i$ are validated once (finite, non-negative, strictly positive mean).
2. Weights are normalized to **mean 1 per split** (`train`, `valid`, `test`): $\tilde{w}_i = w_i / \bar{w}_{\text{split}}$.
3. Weights enter the residual directly:

$$
r_i(\boldsymbol{\theta}) = \sqrt{\tilde{w}_i}\,\bigl(\mathbf{y}_i - \hat{\mathbf{y}}_i(\boldsymbol{\theta})\bigr).
$$

Consequences enforced by `tests/test_weighting_contract.py`:
- Uniform rescaling $w \mapsto c\,w$ ($c > 0$) leaves the normal equations, RNC coefficients, damping $\lambda D$, and optimization trajectory invariant.
- Under `rnc-lm`, `loss == 0.5 * wmse` (with default `gn_scale = 1/M`) and `val_wmse` drives checkpoint selection (`save_best_only`) and early stopping (`fit.patience`).
- Under upstream classic `lm` (`tf_levenberg_marquardt`), sample weights reach the Keras metric stream (`val_wmse`) while the upstream LM solver itself solves the unweighted residual (documented explicitly in `transfer_info.json` as `weighting_semantics.mode = "log"` vs `"objective"` for `rnc-lm`).

### 3.2 Force-Aided Packed Residual and Analytic Force Head

When `force.npy` and `dp.npy` are present, each sample $i$ contributes $1 + 3 N_{\text{atoms}}$ residuals in `fit_y`:

$$
\mathbf{y}_i^{\text{packed}} = \Bigl[\,y_i \;\Big|\; \sqrt{w_F}\,\frac{\mathbf{F}_i}{f_{\text{scale}}}\,\Bigr], \qquad
f_{\text{scale}} = \sqrt{\frac{1}{3 N N_{\text{atoms}}}\sum_{i,a,\alpha} F_{i,a,\alpha}^2},
$$

with packed input `fit_x` $= \bigl[\,X_i[:, 1:] \;\big|\; \operatorname{vec}(\partial p_i / \partial \mathbf{R})[:, 1:]\,\bigr]$. Using the chain rule on the min-max scaling:

$$
\mathbf{v}_{p,\text{scale}} = \frac{V_{\max} - V_{\min}}{p_{\max}[1:] - p_{\min}[1:]}, \qquad
\frac{\partial V}{\partial \mathbf{R}} = \left(\frac{\partial \hat{y}}{\partial X} \odot \mathbf{v}_{p,\text{scale}}\right) \left(\frac{\partial p}{\partial \mathbf{R}}\right)^\top,
$$

the predicted scaled force block is

$$
\hat{\mathbf{y}}_{i,\text{force}} = -\sqrt{w_F}\,\frac{1}{f_{\text{scale}}}\,\frac{\partial V}{\partial \mathbf{R}}
= -\sqrt{w_F}\left(\frac{\partial \hat{y}}{\partial X} \odot \frac{\mathbf{v}_{p,\text{scale}}}{f_{\text{scale}}}\right) \left(\frac{\partial p}{\partial \mathbf{R}}\right)^\top.
$$

- **JAX `rnc-lm` (`cqpes/rnc/spec.py::ForceSpec`, `functional.py`)**: Evaluates $(\hat{y}_i, \partial \hat{y}_i / \partial X)$ via `jax.vmap(jax.value_and_grad(_energy_one))`—supporting arbitrary hidden depths (including 0-hidden-layer models) and exact Taylor-mode AD (`jax.experimental.jet`) through order $K = 6$.
- **Classic TF `lm` (`cqpes/utils/model.py::PIPNNForceModel`)**: Evaluates $\partial \hat{y} / \partial X$ via an explicit differentiable matmul chain (`input_grad_from_activations`) using analytic activation derivatives: $\tanh'(z) = 1 - h^2$, $\sigma'(z) = h(1 - h)$, and $\operatorname{isru}'(z) = (1 - h^2)^{3/2}$ where $\operatorname{isru}(z) = z / \sqrt{z^2 + 1}$.
- **Physical-unit display factors**: `e_unit = ((V_max - V_min) / 2) * 1e3` ($\text{meV}$ per scaled unit); `f_unit = (f_scale / sqrt(w_F)) * 1e3` ($\text{meV}/\text{\AA}$ per scaled unit).

---

## 4. JAX RNC-LM Engine (`cqpes/rnc/`)

### 4.1 Parameter Specification & Weight Bridges (`spec.py`, `io.py`, `utils/weights.py`)

- `ParamSpec(widths, activation)` stores dense parameters `{"W0", "b0", ..., "W{L-1}", "b{L-1}"}` in **Keras `(fan_in, fan_out)` layout**.
- `flat_names()` flattens strictly as `[W0, b0, W1, b1, ...]`, matching Keras `model.get_weights()`.
- **Xavier / Glorot-Uniform initialization**: $W_i \sim \text{Uniform}[-\text{limit}, +\text{limit}]$ with $\text{limit} = \sqrt{6 / (\text{fan\_in} + \text{fan\_out})}$, $b_i = 0$.
- **Single transpose boundary**: `cqpes/rnc/io.py` is the sole location performing `W.T` conversion between Keras layout and Equinox / `JaxPIP` `eqx.nn.Linear` (`(out, in)`).
- **HDF5 compatibility**: `utils/weights.save_arrays` writes standard Keras-2 `model/layers/dense[_k]/vars/{0,1}` (or `model/network/layers/dense[_k]/vars/{0,1}` when `force_wrapped=True`), guaranteeing full interchangeability between `rnc-lm`, classic `lm`, `test`, `export`, and `transfer`.

### 4.2 Streaming Normal Equations and High-Order RNC Recursion (`functional.py`, `geometry.py`)

Let $\mathbf{r}(\boldsymbol{\theta}) \in \mathbb{R}^M$ be the flattened weighted residual vector and $\mathbf{J} = \partial \mathbf{r} / \partial \boldsymbol{\theta} \in \mathbb{R}^{M \times P}$ its Jacobian.

1. **Per-Sample `vmap` Jacobian (`functional.residual_grad`)**:
   - Energy-only uses `jax.vmap(jax.value_and_grad)` per sample; multi-output (force-aided) uses `jax.vmap(jax.jacrev)` per sample. Never run batch-wide `jax.jacrev` over `(chunk, ...)` (which wastes $\mathcal{O}(\text{chunk}^2)$ work on zero cross-sample entries).
2. **Streaming Chunked Assembly (`geometry.assemble`)**:
   - When `gn_chunk` is set, full chunks of size `gn_chunk` accumulate $\mathbf{J}^\top \mathbf{J}$, $\mathbf{J}^\top \mathbf{r}$, and $\sum r^2$ inside `jax.lax.scan` (plus one remainder call if $N \bmod \text{gn\_chunk} \neq 0$), bounding peak memory strictly by $\mathcal{O}(\text{gn\_chunk} \cdot R_{\text{sample}} \cdot P)$ without ever materializing full $(M, P)$.
3. **Metric Factorization & Subspace Masking**:
   - Overdetermined ($P_{\text{free}} \le M$): Cholesky factorization of $G = \text{scale}\,\mathbf{J}^\top\mathbf{J} + \lambda D$ (`kind="normal"`), where `scale` defaults to $1/M$ and $D = I$ (or $\operatorname{diag}(\mathbf{J}^\top\mathbf{J})$ if `fletcher=True`). With `adaptive_scaling=True`, $\lambda$ is scaled by $\max(\operatorname{diag}(\text{scale}\,\mathbf{J}^\top\mathbf{J}))$. Damping updates only the 1D diagonal (`JJ.at[idx, idx].add(...)`) and `driver.step` computes $\mathbf{c}_1^\top D \mathbf{c}_1$ in $\mathcal{O}(P)$ without ever materializing a dense $(P, P)$ identity or diagonal matrix.
   - Underdetermined ($P_{\text{free}} > M$, `fletcher=False`): Woodbury minimum-norm solve (`kind="augmented"`) via an $M \times M$ Cholesky factor (likewise damped along the 1D diagonal).
   - Frozen parameters (`freeze` boolean mask for transfer learning) restrict solves and updates cleanly to the free subspace.
4. **Riemann Normal Coordinate Curve ($K \in \{1, \dots, 6\}$)**:
   - Reusing the **single** factorization of $G$, higher-order curve coefficients $\mathbf{c}_1, \dots, \mathbf{c}_K$ follow arXiv:2607.07623 Eqs. 17–19 using exact Taylor-mode residual coefficients $(R_0, R_1, \dots, R_n)$ from `jax.experimental.jet`:

   $$
   \boldsymbol{\theta}(t) = \boldsymbol{\theta}_0 + \sum_{n=1}^{K} \frac{t^n}{n!}\,\mathbf{c}_n,
   $$

   with optional per-order norm capping `alpha_gn` ($\|\mathbf{c}_n\| / n! \le \alpha_n \|\mathbf{c}_1\|$; when given as a sequence it is indexed by `n - 1` — entry `0` is an unused placeholder for order 1 and entry `n - 1` caps order `n`).

### 4.3 Trust-Ratio Controller, `jit` Semantics, and Configuration Schema (`controller.py`, `driver.py`, `config.py`)

- **Step control**: Evaluates curve length $t$ (starting from `t_guess = "one"` or `"quadratic"`) up to `max_t_retries` contractions (`beta_min`, `beta_max`) before raising $\lambda \leftarrow \lambda \cdot \text{inc\_factor}$ and rebuilding the curve. On acceptance (`rho > eta_acc` for `"strict"`, or any loss decrease for `"any_decrease"`), $\lambda \leftarrow \max(\lambda / \text{dec\_factor}, \lambda_{\text{floor}})$. Hard termination occurs when $\lambda > \lambda_{\max}$.
- **`jit` vs `eager`**: `jit=True` (default) compiles the epoch loop inside JAX. Eager and XLA reduction orders differ by $\sim 10^{-7}$ relative on trial losses; over long trajectories a borderline $\rho$ can take a different branch (short runs agree to roundoff). Enabling `alpha_gn` or `fletcher=True` automatically switches `jit=False` with a `UserWarning`.
- **Ergonomic defaults (`RNCConfig`)**:
  - `gn_chunk`: defaults to `"auto"`, resolved by `resolve_gn_chunk(gn_chunk, n_residuals_per_sample)` to `max(1, 2048 // n_residuals_per_sample)` (`2048` for energy-only; automatically scaled down by $1 + 3 N_{\text{atoms}}$ for forces). Accepts positive `int` or `None` (full batch).
  - `low_memory`: defaults to `"auto"`, resolved by `resolve_low_memory(low_memory, n_free_params)` to `True` when $P_{\text{free}} \ge 16\,384$ (`DEFAULT_LOW_MEMORY_PARAMS`, where one FP64 normal matrix exceeds $2\,\text{GiB}$), or overridden explicitly via `true` / `false`. When active under `jit=True` and `solve_kind="normal"`, `Trainer` executes a 4-stage donated-buffer pipeline (scaled scan accumulation with $\sqrt{\text{scale}}$ folded into each chunk Jacobian $\to$ donated remainder accumulation $\to$ donated in-place 1D diagonal damping + Cholesky $\to$ RNC solve + immediate `L.delete()`), while passing `(x, y, sw)` as explicit JIT arguments rather than compile-time constants—avoiding multi-copy $(P, P)$ XLA buffer blowup on large-parameter GPU fits.
  - `lambda_hard_min`: defaults to `None` and resolves in `__post_init__` to $\min(\lambda_{\text{floor}} / 100,\; 10^{-10})$. Explicit overrides must satisfy $0 \le \lambda_{\text{hard\_min}} \le \lambda_{\text{floor}} \le \lambda_{\max}$.
  - Standalone `"rnc-lm": {}` (when `"lm"` is absent) selects default `RNCConfig()`. When both `"lm": {}` and `"rnc-lm": {}` are present (legacy placeholder pattern), both are treated as absent and classic `LMConfig()` is selected.
  - Under `rnc-lm`, non-default `fit.lr` or `fit.batch_size != -1` are ignored with an explicit `[INFO]` log line.
- **Strict vs Lenient Parsing (`TrainConfig.from_json(..., strict_rnc=...)`)**:
  - Hand-written configs (`strict_rnc=True`): removed fields (`fd_h_rel`), unsupported legacy values (`solve_method`, `step_control="classic"`), and unknown keys raise `ValueError`. Deprecated aliases (`lambda_min -> lambda_floor`, `jacobian_max_num_rows -> gn_chunk`, `alpha_ga -> alpha_gn`) map with a `DeprecationWarning`.
  - Workspace snapshots (`strict_rnc=False`): legacy/removed fields are dropped with a warning so pre-3.0 workspaces remain usable.

---

## 5. Transfer Learning (`cqpes transfer`)

1. **Parent Workspace Contract**: `parent` must be a CQPES workspace containing `train.json`, `alpha.npy`, `ref_energy.npy`, and scaling arrays (`p_min/p_max/V_min/V_max.npy`, falling back to `cpp_header/{pavg,pdel}.inc` or exported `.eqx` scaler). Standalone `export/` directories are rejected.
2. **Weight Probing Order (`init_from="auto"`)**: `ckpt/*.h5` → `cpp_header/*.inc` → `export/model.h5` → `export/*.eqx`.
3. **Scaling & Reference Alignment**: High-level data must match parent `N_pip` and `alpha` ($|\Delta\alpha| \le 10^{-8}$). `V` is shifted by `ref_shift = source.ref_energy - parent.ref_energy`; `use_parent_scaling=True` is mandatory whenever any trunk layer remains frozen (`unfreeze_last < n_dense_total`).
4. **Explicit Optimizer Requirement**: the transfer config (`transfer.json` or `transfer.toml`) must specify **exactly one** of `"rnc-lm"` or `"lm"`; parent optimizer settings are never inherited (frozen-trunk linear heads have strongly collinear features and require stronger damping, e.g., `lam0 = lambda_floor = 1e-2`).

---

## 6. Reproducibility and Dual-Seed Contract

Two independent non-negative integer seeds govern every training run:

| Seed | Scope | Precedence (Highest → Lowest) |
| :--- | :--- | :--- |
| **`split_seed`** | `train / valid / test` partition (`sklearn.model_selection.train_test_split`) | `CQPES_TRAIN_SEED` env var → `split_seed` in `train.json` / `transfer.json` (or equivalent `.toml` input) → `seed` in `data/seed.npy` (written by `cqpes prepare`) → randomly drawn once per process |
| **`init_seed`** | Xavier/Glorot-Uniform weight initialization (both JAX `rnc-lm` and TF `lm`) | `CQPES_INIT_SEED` env var → `init_seed` in `train.json` (or `train.toml`) → randomly drawn per run (never pinned by `prepare`, so repeated fits on the same split produce independent ensemble members) |

Invariants:
- `cqpes prepare` **never shuffles** frame order (`xyz`, `p`, `V`, `F`, `dp` stay 1:1 aligned with raw `.xyz` frames); `prepare.seed` only persists `data/seed.npy`.
- Every `train` and `transfer` run logs both resolved seeds with their provenance and persists them to **`workdir/seeds.json`** (`split_seed`, `split_seed_source`, `init_seed`, `init_seed_source`) as well as the backed-up **`workdir/train.json`** snapshot, guaranteeing 100% traceability for `train_idx.txt`, `valid_idx.txt`, and `test_idx.txt`. CLI runs additionally archive the original input file as `source_config.toml` / `source_config.json` without altering the canonical snapshot.
- Low-level `Trainer.initial_state(params=None, lam=None, init_seed=None)` keeps deterministic fallback `CQPES_INIT_SEED` (default `0`) for unit-test stability when invoked directly outside the CLI pipeline.

---

## 7. On-Disk Schemas, Export Formats, and CLI Contract

### 7.1 Prepared Dataset Directory (`data/`)

| File | Presence | Shape & Dtype | Description |
| :--- | :--- | :--- | :--- |
| `xyz.npy` | Always | `(N, N_atoms, 3)` `float64` | Cartesian coordinates in $\text{\AA}$ |
| `p.npy` | Always | `(N, N_pip)` `float64` | PIP descriptors (`p[:, 0] == 1.0`) |
| `V.npy` | Always | `(N,)` `float64` | Potential energies in $\text{eV}$ |
| `alpha.npy` | Always | scalar `float64` | Morse range parameter in $\text{\AA}$ |
| `ref_energy.npy` | Always | scalar `float64` | Reference energy (`0.0` for `extxyz`) |
| `p_min.npy`, `p_max.npy` | Always | `(N_pip,)` `float64` | Feature bounds |
| `V_min.npy`, `V_max.npy` | Always | scalar `float64` | Energy bounds in $\text{eV}$ |
| `force.npy`, `dp.npy` | Force-aided | `(N, N_atoms, 3)`, `(N, 3*N_atoms, N_pip)` | Physical forces ($\text{eV}/\text{\AA}$) and $\partial p / \partial \mathbf{R}$ ($\text{\AA}^{-1}$) |
| `seed.npy` | Optional | scalar `int64` | Dataset-level default `split_seed` from `prepare.json` / `prepare.toml` |
| `*.json.gz` or `*.so` | Always | Basis artifact | Archived JaxPIP basis or compiled MSA library |

### 7.2 Training Workspace (`<workdir>_<YYYYMMDD_HHMMSS>/`)

- `train.json` — backed-up `TrainConfig` with concrete resolved `split_seed` and `init_seed` (always JSON, even when training was launched from TOML).
- `source_config.json` / `source_config.toml` — optional copy of the original CLI input config (provenance only).
- `seeds.json` — resolved seeds and exact provenance strings (`env:...`, `config:...`, `data:seed.npy`, `drawn`, `parent`).
- `train_idx.txt`, `valid_idx.txt`, `test_idx.txt` — 0-based frame indices (`%d`), directly matching raw `.xyz` order.
- `ckpt/<prefix>_epoch_XXXX_val_mse_<val>.weights.h5` — best-checkpoint history (`find_best_checkpoint` selects the latest via natural sort).
- `log/metrics.jsonl` (`rnc-lm`) or TensorBoard logs (`lm`) — per-epoch scalar loss, physical-unit RMSE/MAE, damping, trials, and wall time.
- `transfer_data/` & `transfer_info.json` — transfer-learning workspace metadata (`cqpes transfer` only).
- Copied scaling/basis artifacts (`*.npy`, `*.json.gz` / `*.so`, optional weighting script).

### 7.3 Export Formats (`cqpes export <workdir> -t <type>`)

| Format (`-t`) | Output Artifact(s) | Target Ecosystem |
| :--- | :--- | :--- |
| `h5` | `export/model.h5`, `export/model_info.json` | Keras/MSA `predict` and `run` |
| `jaxpip` | `export/jaxpip_network.eqx`, `export/model_info.json` | `JaxPIP` (`PolynomialNeuralNetwork`), `JaxCWDMC`, `JaxQCT`, ONNX |
| `potfit` | `export/weights.txt`, `export/biases.txt` | Fortran dynamics interfaces (Polyrate, VENUS96C, Caracal) |
| `cpp_header` | `export/{w*,b*,pavg,pdel,vavg,vdel,...}.inc` | C++ inline PES headers (unwraps `PIPNNForceModel` cleanly) |

### 7.4 Configuration Input Formats (`prepare` / `train` / `transfer`)

- `.json` and `.toml` are auto-detected by extension. The JSON object keys and TOML tables are identical (`[network]`, `[fit]`, `[lm]`, `[rnc-lm]` / `[rnc_lm]`, `[transfer]`).
- TOML has no `null`: omit optional keys (`ref_energy`, `energy_unit`, `force`, `seed`, `split_seed`, `init_seed`, `alpha_gn`, `lambda_hard_min`, `basis`, ...) to use defaults.
- `rnc-lm.gn_chunk = "none"` (case-insensitive) is normalised to `None` (full-batch Jacobian); omitting `gn_chunk` keeps the default `"auto"`.
- Workspace snapshots (`train.json`, `seeds.json`, `transfer_info.json`) remain JSON. The CLI copies the original input as `source_config.<ext>` into the workspace.
- Existing JSON parsing semantics (`strict_rnc`, deprecated aliases, engine selection) are shared unchanged by TOML inputs.

### 7.5 CLI Subcommands (`cqpes`)

`cqpes` enables line-buffered `stdout` on startup so redirected logs flush per epoch:
- `cqpes prepare <prepare.{json,toml}> (--msa <lib.so> | --jaxpip <basis.json[.gz]>)`
- `cqpes train <train.{json,toml}> [-w <weighting.py>]`
- `cqpes transfer <transfer.{json,toml}> [-w <weighting.py>]`
- `cqpes test <workdir> [-u eV|wavenumber]`
- `cqpes export <workdir> [-t h5|potfit|jaxpip|cpp_header]`
- `cqpes predict <workdir> <xyz> [--no-forces] [--force-mode analytical|numerical] [-o out.xyz] [--au]`
- `cqpes run <workdir> <xyz> [--opt min|ts] [--freq] [--md ...]`
