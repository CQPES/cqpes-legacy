import importlib.util
import inspect
import json
import os
from dataclasses import replace
from typing import Any, Callable, Dict, List, Optional, Tuple

import numpy as np
from sklearn.model_selection import train_test_split

from cqpes.types import CQPESData, TrainConfig
from cqpes.types.train import FitConfig
from cqpes.utils.forces import (
    ForcePacking,
    _validate_force_weight,
    build_force_packing,
    compute_force_scale,
    compute_v_p_scale,
)
from cqpes.utils.workspace import ExperimentWorkspace


def _load_weighting_func(
    weighting_path: Optional[str],
) -> Callable:
    def default_weighting(
        v: float,
    ) -> float:
        return 1.0

    if weighting_path is None:
        print(
            f"  [{'WEIGHT':^10}] Uniform weighting (no --weighting specified)"
        )
        print()

        return default_weighting

    weight_path = os.path.abspath(weighting_path)

    if not os.path.exists(weight_path):
        raise FileNotFoundError(
            f"[FATAL] Weighting file not found: {weight_path}"
        )

    spec = importlib.util.spec_from_file_location(
        name="weighting_module",
        location=weight_path,
    )

    if spec and spec.loader:
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)

        if hasattr(module, "weighting"):
            func = module.weighting
        else:
            raise AttributeError(
                f"[FATAL] Found custom weighting file at '{weight_path}', "
                "but it does NOT define the required 'weighting' function.\n"
                "Please define 'def weighting(v):' "
                "or remove the file to use defaults."
            )

        print(f"  [{'WEIGHT':^10}] Active weighting function:")
        print()

        for line in inspect.getsource(func).strip().split("\n"):
            print(f"             {line}")

        print()

        return func

    raise ImportError(f"[FATAL] Failed to load module from '{weight_path}'.")


def _evaluate_weights(
    weighting_func: Callable[[float], float],
    V: np.ndarray,
) -> np.ndarray:
    """Evaluate a pluggable weighting function on the target energies.

    Single source of truth for ``cqpes train -w`` and ``cqpes transfer -w``
    so the two pipelines cannot drift in how weights are *validated*: every
    weight must be finite and non-negative (a negative weight would make the
    transfer objective non-PSD, and ``sqrt(w)`` NaN).

    NOTE: the two pipelines still *use* the weights differently -- `train`
    passes them to keras as ``sample_weight`` (metrics only, see the call site
    in ``run_train``), while ``transfer`` folds ``sqrt(w)`` into the residual
    (a genuine weighted least squares).  See the weighting block in
    ``pipeline/transfer.py`` for the full explanation.
    """
    weights = np.fromiter(
        (weighting_func(v) for v in V),
        dtype=np.float64,
        count=len(V),
    )

    if weights.shape != (len(V),):
        raise ValueError(
            f"The weighting function returned {weights.size} weights for "
            f"{len(V)} samples."
        )

    if not np.all(np.isfinite(weights)) or np.any(weights < 0.0):
        finite = weights[np.isfinite(weights)]
        lo = f"{finite.min():g}" if finite.size else "n/a"
        hi = f"{finite.max():g}" if finite.size else "n/a"
        raise ValueError(
            "The weighting function must return finite, non-negative weights "
            f"(got min={lo}, max={hi})."
        )

    mean = float(weights.mean()) if weights.size else 0.0

    if mean <= 0.0:
        raise ValueError(
            "The weighting function returned all-zero weights: the weighted "
            "problem is degenerate (no residual carries any information)."
        )

    # A weighting function is defined only up to a constant factor, so we
    # normalise to mean 1.  This is a no-op for every current consumer (Keras'
    # weighted mean and `_ecef_metrics`' wRMSE both use weight *ratios*), and
    # it is what makes the transition to objective-level weighting safe: the
    # damped normal equations become J^T W J + lambda D, which scales with
    # w while lambda*D does not, so the absolute scale of w must not be free.
    return weights / mean


def _normalise_weights_per_split(
    weights: np.ndarray,
    subset_idx_map: Dict[str, np.ndarray],
) -> np.ndarray:
    """Normalise the weights of each split to mean 1.

    A weighting function is defined only up to a constant factor.  The LM
    engine normalises whatever batch it receives (``Trainer._as_sample_weight``),
    so for full-batch fits the *fitted* loss already uses mean-1 weights; this
    helper makes the *reported* numbers agree with it as well: with mean-1
    weights per split, Keras' weighted mean ``sum(w e^2)/sum(w)`` and the
    trainer's ``mean(w e^2)`` are the same number, so
    ``loss == wmse`` and ``val_loss == val_wmse``.
    """
    w = np.array(weights, dtype=np.float64, copy=True)

    for idx in subset_idx_map.values():
        if len(idx) == 0:
            continue

        mean = float(w[idx].mean())

        if mean > 0.0:
            w[idx] /= mean

    return w


_SPLIT_SEED: Optional[int] = None


def _resolve_split_seed() -> int:
    """Seed for the train/valid/test partition.

    ``CQPES_TRAIN_SEED`` pins the partition: every run that exports the same
    value sees exactly the same train/valid/test sets, which is what makes two
    fits comparable (and a run reproducible).  When the variable is unset a
    seed is drawn once per process and printed by the pipelines, so a run can
    be reproduced afterwards by exporting the printed value.

    The value is cached because ``cqpes transfer`` resolves the seed in more
    than one place and every caller within a single run must agree.
    """
    global _SPLIT_SEED

    if _SPLIT_SEED is None:
        raw = os.environ.get("CQPES_TRAIN_SEED", "").strip()
        if raw:
            try:
                seed = int(raw)
            except ValueError:
                raise ValueError(
                    f"CQPES_TRAIN_SEED must be an integer, got {raw!r}"
                ) from None
            if seed < 0:
                raise ValueError(
                    f"CQPES_TRAIN_SEED must be non-negative, got {seed}"
                )
        else:
            seed = int(np.random.SeedSequence().entropy % (2**31))
        _SPLIT_SEED = seed

    return _SPLIT_SEED


def _reset_split_seed_cache() -> None:
    """Forget the cached seed (tests only)."""
    global _SPLIT_SEED
    _SPLIT_SEED = None


def _parse_env_seed(env_name: str) -> Optional[int]:
    raw = os.environ.get(env_name, "").strip()
    if not raw:
        return None
    try:
        seed = int(raw)
    except ValueError:
        raise ValueError(
            f"{env_name} must be an integer, got {raw!r}"
        ) from None
    if seed < 0:
        raise ValueError(
            f"{env_name} must be non-negative, got {seed}"
        )
    return seed


def _resolve_split_seed_with_source(
    config_seed: Optional[int] = None,
    data_seed: Optional[int] = None,
) -> Tuple[int, str]:
    """Resolve the train/valid/test split seed and its provenance.

    Precedence (highest -> lowest):
      1. ``CQPES_TRAIN_SEED`` environment variable
      2. ``split_seed`` in ``train.json`` / ``transfer.json``
      3. ``seed`` saved by ``cqpes prepare`` in ``data/seed.npy``
      4. Fresh random seed drawn once per process
    """
    env_seed = _parse_env_seed("CQPES_TRAIN_SEED")
    if env_seed is not None:
        return env_seed, "env:CQPES_TRAIN_SEED"
    if config_seed is not None:
        return int(config_seed), "config:split_seed"
    if data_seed is not None:
        return int(data_seed), "data:seed.npy"
    return _resolve_split_seed(), "drawn"


def _describe_split_seed(seed: int, source: Optional[str] = None) -> str:
    """Human-readable provenance for ``seed`` (log lines only)."""
    if source is None:
        if os.environ.get("CQPES_TRAIN_SEED", "").strip():
            return f"{seed} (CQPES_TRAIN_SEED)"
        return f"{seed} (drawn; export CQPES_TRAIN_SEED={seed} to reproduce)"
    if source == "env:CQPES_TRAIN_SEED":
        return f"{seed} (CQPES_TRAIN_SEED)"
    if source == "config:split_seed":
        return f"{seed} (config split_seed)"
    if source == "data:seed.npy":
        return f"{seed} (data/seed.npy from prepare)"
    return f"{seed} (drawn; export CQPES_TRAIN_SEED={seed} to reproduce)"


def _resolve_init_seed_with_source(
    config_seed: Optional[int] = None,
) -> Tuple[int, str]:
    """Resolve the weight initialization seed and its provenance.

    Precedence (highest -> lowest):
      1. ``CQPES_INIT_SEED`` environment variable
      2. ``init_seed`` in ``train.json``
      3. Fresh random seed drawn per run (never fixed by ``prepare`` so
         ensemble runs on the same split get independent weight initializations)
    """
    env_seed = _parse_env_seed("CQPES_INIT_SEED")
    if env_seed is not None:
        return env_seed, "env:CQPES_INIT_SEED"
    if config_seed is not None:
        return int(config_seed), "config:init_seed"
    drawn = int(np.random.SeedSequence().entropy % (2**31))
    return drawn, "drawn"


def _describe_init_seed(seed: int, source: str) -> str:
    if source == "env:CQPES_INIT_SEED":
        return f"{seed} (CQPES_INIT_SEED)"
    if source == "config:init_seed":
        return f"{seed} (config init_seed)"
    return f"{seed} (drawn; export CQPES_INIT_SEED={seed} to reproduce)"


def _save_seeds(
    workdir: str,
    split_seed: int,
    split_seed_source: str,
    init_seed: Optional[int],
    init_seed_source: str,
) -> None:
    payload = {
        "split_seed": int(split_seed),
        "split_seed_source": split_seed_source,
        "init_seed": None if init_seed is None else int(init_seed),
        "init_seed_source": init_seed_source,
    }
    with open(os.path.join(workdir, "seeds.json"), "w") as f:
        json.dump(payload, f, indent=4)


def _warn_ignored_rnc_fit_fields(fit: FitConfig) -> None:
    """Tell the user explicitly when TF-only fit knobs are ignored by rnc-lm."""
    if fit.batch_size != -1:
        print(
            f"  [{'INFO':^10}] rnc-lm uses full-batch Gauss-Newton "
            f"(chunked by rnc-lm.gn_chunk); fit.batch_size={fit.batch_size} is ignored."
        )
    if fit.lr != FitConfig.lr:
        print(
            f"  [{'INFO':^10}] rnc-lm controls step size via damping (lam0) "
            f"and trust ratio; fit.lr={fit.lr} is ignored."
        )


def _split_dataset(
    indices: np.ndarray,
    split_ratio: List[float],
    seed: Optional[int] = None,
) -> Dict[str, np.ndarray]:
    """Partition ``indices`` into train/valid/test.

    ``seed`` is forwarded to :func:`sklearn.model_selection.train_test_split`
    as ``random_state``: the same seed always yields the same partition, and
    ``None`` (the default) keeps the historical, unseeded behaviour.
    """
    r_train, r_valid, r_test = split_ratio

    train_idx, valid_idx = train_test_split(
        indices, test_size=(1 - r_train), random_state=seed
    )

    valid_idx, test_idx = train_test_split(
        valid_idx, test_size=(r_test / (1 - r_train)), random_state=seed
    )

    return {
        "train": train_idx,
        "valid": valid_idx,
        "test": test_idx,
    }


def _save_indices(
    subset_idx_map: Dict[str, np.ndarray],
    workdir: str,
) -> None:
    for key, val in subset_idx_map.items():
        np.savetxt(
            os.path.join(workdir, f"{key}_idx.txt"),
            val,
            fmt="%d",
        )


def _run_rnc_engine(
    config: TrainConfig,
    dataset: CQPESData,
    fit_x: np.ndarray,
    fit_y: np.ndarray,
    weights: np.ndarray,
    subset_idx_map: Dict[str, np.ndarray],
    workspace: ExperimentWorkspace,
    has_forces: bool,
    input_dim: Optional[int] = None,
    f_scale: Optional[float] = None,
    force_packing: Optional[ForcePacking] = None,
    init_seed: Optional[int] = None,
) -> Any:
    """Train with the JAX RNC-LM engine (``cqpes.rnc``).

    Supports both energy-only and force-aided fitting without importing
    TensorFlow: checkpoints are written directly to Keras' HDF5 layout via
    :mod:`h5py` (``cqpes.utils.weights.save_arrays``), so a JAX fit owns the
    GPU alone.
    """
    from cqpes.rnc.spec import ForceSpec, ParamSpec
    from cqpes.rnc.trainer import TrainingSession

    n_feat = int(fit_x.shape[1]) if input_dim is None else int(input_dim)
    spec = ParamSpec.from_network_config(config.network, input_dim=n_feat)

    # one scaled output unit in meV (same convention as the classic path)
    s_v = (dataset.V_max - dataset.V_min) / 2.0
    e_unit = s_v * 1.0e3

    force_spec = None
    f_unit = None
    if has_forces:
        if force_packing is not None:
            n_cart = force_packing.n_cart
            v_p_scale_norm = force_packing.v_p_scale_norm
            force_weight = force_packing.force_weight
            f_unit = force_packing.f_unit
        else:
            if dataset.F is None:
                raise ValueError("has_forces=True requires dataset.F to be present.")
            force_weight = _validate_force_weight(config.fit.force_weight)
            n_cart = int(dataset.F.shape[1] * 3)
            eff_f_scale = compute_force_scale(dataset.F) if f_scale is None else float(f_scale)
            v_p_scale_norm = (
                compute_v_p_scale(
                    dataset.p_min, dataset.p_max, dataset.V_min, dataset.V_max
                )
                / eff_f_scale
            )
            f_unit = (
                float(eff_f_scale / np.sqrt(force_weight) * 1.0e3)
                if force_weight > 0.0
                else None
            )
        force_spec = ForceSpec(
            n_feat=n_feat,
            n_cart=n_cart,
            v_p_scale=tuple(float(v) for v in v_p_scale_norm),
            force_weight=force_weight,
        )

    _warn_ignored_rnc_fit_fields(config.fit)

    n_residuals_per_sample = (1 + force_spec.n_cart) if force_spec is not None else 1
    min_cfg = config.rnc_lm.to_minimize(n_residuals_per_sample=n_residuals_per_sample)

    mode_label = "forces + energy" if has_forces else "energy"
    print(
        f"  [{'NETWORK':^10}] PIP-NN ({mode_label}) {spec.widths} "
        f"({spec.activation}) | params={spec.n_params}"
    )
    session = TrainingSession(
        spec,
        fit_x,
        fit_y,
        train_idx=subset_idx_map["train"],
        valid_idx=subset_idx_map.get("valid"),
        test_idx=subset_idx_map.get("test"),
        sample_weight=weights,
        cfg=min_cfg,
        workdir=workspace.path,
        epochs=config.fit.epoch,
        patience=config.fit.patience,
        e_unit=e_unit,
        train_config=config,
        save_last=config.fit.save_last,
        force_spec=force_spec,
        f_unit=f_unit,
        init_seed=init_seed,
    )

    trainer = session.trainer
    print(
        f"  [{'ENGINE':^10}] cqpes.rnc RNC-LM (order={config.rnc_lm.rnc_order}, "
        f"accept={config.rnc_lm.accept}, solve={trainer.solve_kind}, "
        f"gn_chunk={min_cfg.gn_chunk}, low_memory={trainer.low_memory_enabled})"
    )

    result = session.run()

    print(
        f"  [{'RESULT':^10}] stopped={result.stopped} | "
        f"epochs={len(result.logs)} | best epoch={result.best_epoch} | "
        f"best {session.monitor}={result.best_val:.6e} | "
        f"checkpoints={len(result.checkpoints)}"
    )

    return result


def run_train(
    config: TrainConfig,
    weighting: Optional[str] = None,
    source_config: Optional[str] = None,
) -> None:
    """Train a PIP-NN PES.

    Two engines, selected by the config key:

    * ``"lm"``     -- classic LM through the upstream ``tf_levenberg_marquardt``
      package (the TensorFlow path; imported only when this engine is chosen);
    * ``"rnc-lm"`` -- the JAX RNC-LM engine (``cqpes.rnc``): completely
      TensorFlow-free.  The fit runs in JAX, **no RNC field is ever handed to
      the TF code**, and checkpoints are written directly via ``h5py``
      (``cqpes.utils.weights.save_arrays``) in the same Keras-2
      ``.weights.h5`` layout the rest of the toolchain reads.
    """

    # 1. create context
    workspace = ExperimentWorkspace.create(config.workdir)

    print(f"  [{'WORKDIR':^10}] {workspace.path}")

    weighting_func = _load_weighting_func(weighting)

    # 2. data load & seed resolution
    print(f"  [{'LOAD':^10}] Loading dataset from {config.data}...")

    dataset = CQPESData.from_dir(config.data)
    X, y, V = dataset.X[:, 1:], dataset.y.reshape(-1, 1), dataset.V

    split_seed, split_seed_source = _resolve_split_seed_with_source(
        config_seed=config.split_seed,
        data_seed=dataset.seed,
    )
    init_seed, init_seed_source = _resolve_init_seed_with_source(
        config_seed=config.init_seed,
    )
    resolved_config = replace(
        config,
        split_seed=split_seed,
        init_seed=init_seed,
    )

    # 3. backup (records concrete resolved seeds in workdir/train.json & seeds.json)
    workspace.backup_artifacts(
        config.data,
        resolved_config,
        weighting=weighting,
        source_config=source_config,
    )
    _save_seeds(
        workspace.path,
        split_seed=split_seed,
        split_seed_source=split_seed_source,
        init_seed=init_seed,
        init_seed_source=init_seed_source,
    )

    n_samples = len(X)

    indices = np.arange(n_samples)
    subset_idx_map = _split_dataset(indices, config.split, seed=split_seed)
    _save_indices(subset_idx_map, workspace.path)
    print(
        f"  [{'SPLIT':^10}] train/valid/test = "
        f"{len(subset_idx_map['train'])}/{len(subset_idx_map['valid'])}/"
        f"{len(subset_idx_map['test'])} | "
        f"seed={_describe_split_seed(split_seed, split_seed_source)}"
    )
    print(
        f"  [{'INIT':^10}] GlorotUniform (Xavier) | "
        f"seed={_describe_init_seed(init_seed, init_seed_source)}"
    )

    # 3.5 force-aided fitting context
    # residual layout: [y | sqrt(force_weight) * F / f_scale] per sample.
    # Both blocks are brought to O(1) (energy via min-max scaling, forces
    # via their own RMS), so force_weight is a dataset-independent relative
    # weight:  loss = MSE(dy) + force_weight * MSE(F / f_scale)
    # F/f_scale is assembled inside PIPNNForceModel by folding 1/f_scale
    # into v_p_scale; dp/dxyz is the constant packed input.
    has_forces = dataset.F is not None
    force_packing: Optional[ForcePacking] = None

    if has_forces:
        force_packing = build_force_packing(
            X_scaled=X,
            y_scaled=y,
            F=dataset.F,
            dp=dataset.dp,
            p_min=dataset.p_min,
            p_max=dataset.p_max,
            V_min=dataset.V_min,
            V_max=dataset.V_max,
            force_weight=config.fit.force_weight,
            data_label=config.data,
        )
        fit_x, fit_y = force_packing.fit_x, force_packing.fit_y
        assert fit_y is not None

        print(
            f"  [{'FORCE':^10}] Force-aided fitting enabled | "
            f"force_weight: {force_packing.force_weight} | "
            f"force RMS: {force_packing.f_scale:.4f} eV/A | "
            f"residuals per sample: {1 + force_packing.n_cart}"
        )
    else:
        fit_x, fit_y = X, y

    # 4. weighting -- a genuine weighted least-squares problem.
    # The weight enters the residual inside the engine
    # (``Trainer._residuals``: r = sqrt(w) * (y - pred)), so it changes the
    # Jacobian, J^T W J, the RNC coefficients and the fitted objective; the
    # metrics / early stopping / checkpoint selection follow automatically
    # (`monitor="val_wmse"` keeps its contract).
    weights = _evaluate_weights(weighting_func, V)
    weights = _normalise_weights_per_split(weights, subset_idx_map)

    # 4.5 engine routing: the RNC-LM engine is a separate, TensorFlow-free path
    if config.rnc_lm is not None:
        _run_rnc_engine(
            config=resolved_config,
            dataset=dataset,
            fit_x=fit_x,
            fit_y=fit_y,
            weights=weights,
            subset_idx_map=subset_idx_map,
            workspace=workspace,
            has_forces=has_forces,
            input_dim=int(X.shape[1]),
            force_packing=force_packing,
            init_seed=init_seed,
        )

        return

    # 5. classic LM (TensorFlow): imported here so the RNC path stays JAX-only
    from cqpes._env import _setup_tensorflow

    _setup_tensorflow(use_gpu=True)

    import tensorflow as tf
    from tensorflow.keras.callbacks import EarlyStopping  # type: ignore
    from tensorflow.keras.callbacks import ModelCheckpoint  # type: ignore
    from tensorflow.keras.callbacks import TensorBoard  # type: ignore

    from cqpes.utils.model import (
        PhysicalResidualMetric,
        PIPNNForceModel,
        build_network,
    )

    # build network
    if has_forces:
        assert force_packing is not None
        print(f"  [{'NETWORK':^10}] Constructing PIP-NN (forces + energy) with LM Optimizer...")

        model = PIPNNForceModel(
            network=build_network(config, input_dim=X.shape[1], init_seed=init_seed),
            n_cart=force_packing.n_cart,
            v_p_scale=force_packing.v_p_scale_norm,
            force_weight=force_packing.force_weight,
        )

        model.build(input_shape=(None, fit_x.shape[1]))
    else:
        print(f"  [{'NETWORK':^10}] Constructing PIP-NN with LM Optimizer...")

        model = build_network(config, input_dim=X.shape[1], init_seed=init_seed)

    # classic LM only: the upstream package, untouched
    import tf_levenberg_marquardt as lm

    lm_cfg = config.lm
    compile_kwargs = dict(
        damping_algorithm=lm.damping.DampingAlgorithm(
            adaptive_scaling=lm_cfg.adaptive_scaling,
            fletcher=lm_cfg.fletcher,
        ),
        solve_method=lm_cfg.solve_method,
        jacobian_max_num_rows=lm_cfg.jacobian_max_num_rows,
    )
    print(f"  [{'ENGINE':^10}] {lm.__name__}")

    model_wrapper = lm.model.ModelWrapper(model)  # type: ignore

    # physical-unit progress metrics (the LM loss itself stays in scaled
    # units): dV = dy * s_v, and the force block is sqrt(w) * F / f_scale
    s_v = (dataset.V_max - dataset.V_min) / 2.0

    e_unit = s_v * 1.0e3  # meV per scaled unit

    metrics = [
        tf.keras.metrics.MeanSquaredError(name="mse"),
        PhysicalResidualMetric((0, 1), e_unit, "E_MAE(meV)"),
        PhysicalResidualMetric((0, 1), e_unit, "E_RMSE(meV)", reduction="rmse"),
    ]

    if has_forces:
        assert force_packing is not None
        if force_packing.f_unit is not None:
            f_unit = force_packing.f_unit  # meV/A per scaled unit

            metrics += [
                PhysicalResidualMetric((1, None), f_unit, "F_MAE(meV/A)"),
                PhysicalResidualMetric(
                    (1, None), f_unit, "F_RMSE(meV/A)", reduction="rmse"
                ),
            ]

    model_wrapper.compile(
        optimizer=tf.keras.optimizers.SGD(learning_rate=config.fit.lr),
        loss=lm.loss.MeanSquaredError(),
        metrics=metrics,
        weighted_metrics=[tf.keras.metrics.MeanSquaredError(name="wmse")],
        **compile_kwargs,
    )

    # 6. config callbacks
    ckpt_dir = workspace.get_subpath("ckpt")
    log_dir = workspace.get_subpath("log")

    ckpt = ModelCheckpoint(
        filepath=os.path.join(
            ckpt_dir,
            "model_epoch_{epoch:04d}_val_mse_{val_wmse:.5e}.weights.h5",
        ),
        monitor="val_wmse",
        save_best_only=True,
        save_weights_only=True,
    )

    tensorboard = TensorBoard(log_dir)

    callbacks = [tensorboard, ckpt]

    if config.fit.save_last:
        last_ckpt_path = os.path.join(ckpt_dir, "model_last.weights.h5")

        class _SaveLastWeights(tf.keras.callbacks.Callback):
            def __init__(self, path: str) -> None:
                super().__init__()
                self._path = path

            def on_epoch_end(self, epoch: int, logs=None) -> None:
                self.model.save_weights(self._path)

        callbacks.append(_SaveLastWeights(last_ckpt_path))

    if config.fit.patience > 0:
        early_stop = EarlyStopping(
            monitor="val_wmse",
            patience=config.fit.patience,
            restore_best_weights=True,
        )
        callbacks.append(early_stop)

    # 7. start
    batch_size = (
        len(subset_idx_map["train"])
        if config.fit.batch_size == -1
        else config.fit.batch_size
    )

    print(
        f"  [{'TRAIN':^10}] Starting LM training loop | "
        f"Epochs: {config.fit.epoch} | "
        f"Batch Size: {batch_size}"
    )

    print("-" * 80)

    model_wrapper.fit(
        fit_x[subset_idx_map["train"]],
        fit_y[subset_idx_map["train"]],
        batch_size=batch_size,
        epochs=config.fit.epoch,
        sample_weight=weights[subset_idx_map["train"]],
        validation_data=(
            fit_x[subset_idx_map["valid"]],
            fit_y[subset_idx_map["valid"]],
            weights[subset_idx_map["valid"]],
        ),
        callbacks=callbacks,
        verbose=2,  # type: ignore
    )
