import os
from dataclasses import dataclass
from typing import Any, Optional, Union

import numpy as np


@dataclass
class CQPESData:
    xyz: np.ndarray  # (N, Natoms, 3)
    alpha: float
    p: np.ndarray  # (N, Npip)
    V: np.ndarray  # (N,)
    ref_energy: float

    # forces in eV/Angstrom, F = -dV/dxyz
    F: Optional[np.ndarray] = None
    # d(p)/d(xyz) in 1/Angstrom, same PIP ordering as p
    dp: Optional[np.ndarray] = None

    p_min: Optional[np.ndarray] = None
    p_max: Optional[np.ndarray] = None
    V_min: Optional[float] = None
    V_max: Optional[float] = None
    # optional dataset-level default split seed recorded by `cqpes prepare`
    # (never shuffles frame order; overridden by train.json or CQPES_TRAIN_SEED)
    seed: Optional[int] = None

    def __post_init__(self) -> None:
        n_samples = self.p.shape[0]
        if self.V.shape[0] != n_samples:
            raise ValueError(
                f"V size ({self.V.shape[0]}) mismatch with "
                f"p size ({n_samples})."
            )
        if self.xyz.size > 0 and self.xyz.shape[0] != n_samples:
            raise ValueError(
                f"xyz size ({self.xyz.shape[0]}) mismatch with "
                f"p size ({n_samples})."
            )
        if self.F is not None and self.F.shape != self.xyz.shape:
            raise ValueError(
                f"F size {self.F.shape} mismatch with "
                f"xyz size {self.xyz.shape}."
            )
        if self.dp is not None and (
            self.dp.shape[0] != n_samples
            or self.dp.shape[2] != self.p.shape[1]
        ):
            raise ValueError(
                f"dp size {self.dp.shape} mismatch with "
                f"(n_samples={n_samples}, n_pip={self.p.shape[1]})."
            )

        if self.p_min is None:
            self.p_min = self.p.min(axis=0)

        if self.p_max is None:
            self.p_max = self.p.max(axis=0)

        if self.V_min is None:
            self.V_min = self.V.min().item()

        if self.V_max is None:
            self.V_max = self.V.max().item()

    @staticmethod
    def rescale(
        t: np.ndarray,
        t_min: Union[np.ndarray, float],
        t_max: Union[np.ndarray, float],
    ) -> np.ndarray:
        t_arr = np.asarray(t, dtype=np.float64)
        lo = np.asarray(t_min, dtype=np.float64)
        hi = np.asarray(t_max, dtype=np.float64)
        span = hi - lo
        safe_span = np.where(span > 0.0, span, 1.0)
        return np.where(span > 0.0, 2.0 * (t_arr - lo) / safe_span - 1.0, 0.0)

    @staticmethod
    def unscale(
        scaled_t: np.ndarray,
        t_min: Union[np.ndarray, float],
        t_max: Union[np.ndarray, float],
    ) -> np.ndarray:

        return t_min + (scaled_t + 1) * (t_max - t_min) / 2

    @property
    def X(self) -> np.ndarray:
        assert (self.p_min is not None) and (self.p_max is not None)

        return self.rescale(self.p, self.p_min, self.p_max)

    @property
    def y(self) -> np.ndarray:
        assert (self.V_min is not None) and (self.V_max is not None)

        return self.rescale(self.V, self.V_min, self.V_max)

    @property
    def n_samples(self) -> int:
        return self.p.shape[0]

    @classmethod
    def from_dir(
        cls,
        path: str,
    ) -> "CQPESData":
        def _load(name: str):
            f_path = os.path.join(path, name)

            if not os.path.exists(f_path):
                raise FileNotFoundError(f"Missing: {f_path}")

            return np.load(f_path)

        def _load_optional(name: str):
            f_path = os.path.join(path, name)

            if not os.path.exists(f_path):
                return None

            return np.load(f_path)

        seed_arr = _load_optional("seed.npy")
        seed = None if seed_arr is None else int(seed_arr.item())

        return cls(
            xyz=_load("xyz.npy"),
            alpha=_load("alpha.npy").item(),
            p=_load("p.npy"),
            V=_load("V.npy"),
            ref_energy=_load("ref_energy.npy").item(),
            F=_load_optional("force.npy"),
            dp=_load_optional("dp.npy"),
            p_min=_load("p_min.npy"),
            p_max=_load("p_max.npy"),
            V_min=_load("V_min.npy").item(),
            V_max=_load("V_max.npy").item(),
            seed=seed,
        )

    def to_dir(
        self,
        path: str,
    ) -> str:
        if not os.path.exists(path):
            os.makedirs(path, exist_ok=True)

        payload = {
            "xyz.npy": self.xyz,
            "alpha.npy": self.alpha,
            "p.npy": self.p,
            "V.npy": self.V,
            "ref_energy.npy": self.ref_energy,
            "p_min.npy": self.p_min,
            "p_max.npy": self.p_max,
            "V_min.npy": self.V_min,
            "V_max.npy": self.V_max,
        }

        if self.F is not None:
            payload["force.npy"] = self.F

        if self.dp is not None:
            payload["dp.npy"] = self.dp

        if self.seed is not None:
            payload["seed.npy"] = np.asarray(int(self.seed), dtype=np.int64)

        for filename, data in payload.items():
            np.save(os.path.join(path, filename), data)

        return os.path.abspath(path)

    def __getitem__(
        self,
        index: Any,
    ) -> "CQPESData":
        if isinstance(index, (int, np.integer)):
            index = [index]

        return CQPESData(
            xyz=self.xyz[index],
            alpha=self.alpha,
            p=self.p[index],
            V=self.V[index],
            ref_energy=self.ref_energy,
            F=None if self.F is None else self.F[index],
            dp=None if self.dp is None else self.dp[index],
            p_min=self.p_min,
            p_max=self.p_max,
            V_min=self.V_min,
            V_max=self.V_max,
            seed=self.seed,
        )
