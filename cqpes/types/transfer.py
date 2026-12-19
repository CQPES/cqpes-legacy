"""Configuration types for direct transfer learning (TL) of a CQPES PES.

The TL stage starts from a trained (parent) PIP-NN and refines it against a
small high-level data set while keeping the global representation learned by
the parent model.  In the default configuration only the final linear layer
is unfrozen, i.e. the high-level correction must be expressible (to a good
approximation) as an affine map of the frozen penultimate features.

Typical usage::

    {
        "parent": "runs/F1_20261202_001621",
        "data":   "runs/high_level/data",
        "workdir": "runs/F1_TL",
        "transfer": {
            "unfreeze_last": 1
        },
        "fit": {"lr": 0.5, "epoch": 1000, "batch_size": -1},
        "rnc-lm": {
            "rnc_order": 2,
            "accept": "strict",
            "adaptive_scaling": false,
            "lam0": 1e-02,
            "lambda_floor": 1e-02,
            "eta_acc": 0.1,
            "max_t_retries": 3
        },
        "split": [0.9, 0.05, 0.05]
    }

Optional energy weighting is provided by a pluggable ``weighting.py`` file
(same file format and same semantics as ``cqpes train -w``), not by fields in
this config.  The weights enter the residual (``r = sqrt(w) * (y - pred)``), so
the fit is a weighted least squares -- identical to ``cqpes train``::

    cqpes transfer transfer.json -w weighting.py

The engine must be specified here, as exactly one of ``rnc-lm`` (the JAX
engine, ``cqpes.rnc.config.RNCConfig``) or ``lm`` (classic TensorFlow LM,
``cqpes.types.train.LMConfig``): the parent ``train.json`` settings are
**not** inherited.  A configuration tuned for the full network (thousands of
parameters, dense and well-conditioned Jacobian) is not a valid optimizer for
a 33-65 parameter linear head on frozen, strongly collinear features.  In
particular the parent's ``lambda_min`` is typically small enough to be a
no-op (the classic engine clamps the damping at its own ``min_value``), which
silently removes the only variance control the transfer fit has.

Two semantics differ between the engines with ``-w`` (see the module docstring
of ``cqpes.pipeline.transfer``): ``rnc-lm`` fits a weighted least squares,
``lm`` only weights the reported/monitored errors.
"""

import json
import math
import os
import warnings
from dataclasses import dataclass, field, fields
from typing import Any, Dict, List, Literal, Optional

from cqpes.rnc.config import RNCConfig

from .config_io import load_config_dict
from .train import (
    FitConfig,
    LMConfig,
    NetworkConfig,
    _filter_kwargs,
)


@dataclass
class TransferOptions:
    """Options controlling which part of the parent network is refined."""

    # number of trailing Dense layers to unfreeze:
    #   1 -> only the output Dense(hidden -> 1)  (paper default)
    #   2 -> the last hidden Dense + the output Dense
    unfreeze_last: int = 1

    # Optional per-sample weighting is not configured here: pass a
    # ``weighting.py`` file with ``cqpes transfer ... -w weighting.py``
    # (same mechanism as ``cqpes train -w``).  Without it, uniform weighting
    # is used.

    # where to take the parent weights from (the parent itself must be a
    # cqpes workspace -- see `transfer.py::_load_parent_model`):
    #   "auto"      -> the first of ckpt/*.h5, cpp_header/*.inc,
    #                  export/model.h5, export/*.eqx that is present
    #   "ckpt" | "cpp_header" | "h5" | "jaxpip"
    init_from: Literal["auto", "ckpt", "cpp_header", "h5", "jaxpip"] = "auto"

    # Optional JaxPIP basis (.json.gz) used only when the parent weights are
    # loaded from an exported .eqx file.  Normally auto-detected next to the
    # parent workspace.
    basis: Optional[str] = None

    # Re-use the parent p_min/p_max/V_min/V_max scaling.  This must stay True
    # for transfer learning: the frozen trunk was fitted in that scaled space.
    use_parent_scaling: bool = True

    # Optional relative weight of a force block (only used when the
    # high-level data contains forces).
    force_weight: float = 1.0

    def __post_init__(self) -> None:
        if isinstance(self.force_weight, bool):
            raise ValueError(
                f"transfer.force_weight must be a finite number >= 0, got {self.force_weight!r}"
            )
        w_f = float(self.force_weight)
        if not math.isfinite(w_f) or w_f < 0.0:
            raise ValueError(
                f"transfer.force_weight must be a finite number >= 0, got {self.force_weight!r}"
            )
        self.force_weight = w_f


@dataclass
class TransferConfig:
    parent: str = field(metadata={"must_exist": True})
    data: str = field(metadata={"must_exist": True})
    workdir: str = field(metadata={"must_not_exist": False})

    transfer: TransferOptions = field(default_factory=TransferOptions)

    # optimizer settings for the TL refit: exactly one of `lm` (classic TF) /
    # `rnc-lm` (the JAX engine, `cqpes.rnc`) is required; the parent's engine
    # configuration is never inherited.
    fit: FitConfig = field(
        default_factory=lambda: FitConfig(lr=0.5, epoch=1000, batch_size=-1)
    )
    lm: Optional[LMConfig] = None
    rnc_lm: Optional[RNCConfig] = None

    split: List[float] = field(default_factory=lambda: [0.9, 0.05, 0.05])
    # optional split seed (overridden by CQPES_TRAIN_SEED; falls back to data/seed.npy)
    split_seed: Optional[int] = None

    # optional parent network override (otherwise read from parent train.json
    # or export/model_info.json)
    network: Optional[NetworkConfig] = None

    def __post_init__(self) -> None:
        for f in fields(self):
            val = getattr(self, f.name)

            if not isinstance(val, str):
                continue

            if ("must_exist" in f.metadata) or ("must_not_exist" in f.metadata):
                abs_val = os.path.abspath(val)
                setattr(self, f.name, abs_val)

                if f.metadata.get("must_exist") and not os.path.exists(abs_val):
                    raise FileNotFoundError(
                        f"[{f.name}] Path '{abs_val}' not found."
                    )

        if len(self.split) != 3:
            raise ValueError(
                f"split must contain exactly 3 elements "
                f"(Train, Valid, Test), got {len(self.split)}"
            )

        if abs(sum(self.split) - 1.0) > 1.0e-8:
            raise ValueError(
                f"split fractions must sum to 1.0, got {sum(self.split)}"
            )

        if self.transfer.unfreeze_last <= 0:
            raise ValueError("transfer.unfreeze_last must be a positive integer.")

        if self.split_seed is not None:
            if (
                isinstance(self.split_seed, bool)
                or not isinstance(self.split_seed, int)
                or self.split_seed < 0
            ):
                raise ValueError(
                    f"split_seed must be a non-negative integer, got {self.split_seed!r}"
                )

        if (self.lm is None) == (self.rnc_lm is None):
            raise ValueError(
                "transfer.json must contain exactly one of 'lm' (classic "
                "TensorFlow LM) or 'rnc-lm' (the JAX RNC engine).  The parent "
                "train.json optimizer settings are not inherited: a "
                "full-network configuration does not regularize a small linear "
                "head on frozen (collinear) features."
            )

    @classmethod
    def from_json(
        cls,
        config_json: str,
    ) -> "TransferConfig":
        if not os.path.exists(config_json):
            raise FileNotFoundError(f"Config file not found: {config_json}")

        with open(config_json, "r") as f:
            d: Dict[str, Any] = json.load(f)

        return cls._from_mapping(d)

    @classmethod
    def from_toml(
        cls,
        config_toml: str,
    ) -> "TransferConfig":
        return cls._from_mapping(load_config_dict(config_toml))

    @classmethod
    def from_file(
        cls,
        config_path: str,
    ) -> "TransferConfig":
        return cls._from_mapping(load_config_dict(config_path))

    @classmethod
    def _from_mapping(
        cls,
        d: Dict[str, Any],
    ) -> "TransferConfig":
        has_lm_key = "lm" in d and d["lm"] is not None
        lm_raw = d.get("lm")

        if isinstance(lm_raw, dict) and not lm_raw:
            lm_raw = None

        # `rnc-lm` is parsed with the *new* engine's schema and routed to
        # `cqpes.rnc`; nothing RNC-related ever reaches the classic TF path.
        rnc_raw = d.get("rnc-lm", d.get("rnc_lm"))

        if isinstance(rnc_raw, dict) and not rnc_raw and has_lm_key:
            rnc_raw = None

        lm = LMConfig(**_filter_kwargs(LMConfig, lm_raw)) if lm_raw else None
        rnc_lm = (
            RNCConfig.from_dict(rnc_raw, strict=True)
            if rnc_raw is not None
            else None
        )

        network_raw = d.get("network")
        network = (
            NetworkConfig(**_filter_kwargs(NetworkConfig, network_raw))
            if network_raw
            else None
        )

        transfer_raw = d.get("transfer", {})
        unknown = sorted(
            set(transfer_raw) - {f.name for f in fields(TransferOptions)}
        )
        if unknown:
            warnings.warn(
                "Unknown key(s) in 'transfer' ignored: "
                + ", ".join(unknown)
                + ".  Sample weighting is now supplied via "
                "'cqpes transfer ... -w weighting.py'."
            )

        return cls(
            parent=d["parent"],
            data=d["data"],
            workdir=d["workdir"],
            transfer=TransferOptions(
                **_filter_kwargs(TransferOptions, transfer_raw)
            ),
            fit=FitConfig(**_filter_kwargs(FitConfig, d.get("fit", {}))),
            lm=lm,
            rnc_lm=rnc_lm,
            split=d.get("split", [0.9, 0.05, 0.05]),
            split_seed=d.get("split_seed"),
            network=network,
        )
