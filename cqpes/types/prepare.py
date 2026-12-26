import json
import os
import warnings
from dataclasses import dataclass, field, fields
from typing import Literal, Optional, Tuple

from .config_io import load_config_dict


@dataclass
class PrepareConfig:
    # path
    xyz: str = field(metadata={"must_exist": True})
    energy: str = field(metadata={"must_exist": True})
    output: str = field(metadata={"must_not_exist": True})

    # phys
    alpha: float
    ref_energy: Optional[float] = None

    # forces (optional), plain text (N x 3*Natoms) in eV/Angstrom
    force: Optional[str] = field(default=None, metadata={"must_exist": True})

    # optional energy unit of the input file:
    #   None (default) -> "eV" for extxyz, "Hartree" for separate xyz + .dat
    #   "Hartree" / "eV" -> explicit override
    energy_unit: Optional[Literal["Hartree", "eV"]] = None

    # optional dataset-level default split seed saved into `data/seed.npy`
    # (does NOT shuffle frame order; overridden by train.json or CQPES_TRAIN_SEED)
    seed: Optional[int] = None

    def __post_init__(
        self,
    ) -> None:
        for f in fields(self):
            val = getattr(self, f.name)

            if val is None:
                continue

            # to abs path
            if ("must_exist" in f.metadata) or ("must_not_exist" in f.metadata):
                val = os.path.abspath(val)
                setattr(self, f.name, val)

            # check xyz and energy
            if f.metadata.get("must_exist") and not os.path.exists(val):
                raise FileNotFoundError(
                    f"[{f.name}] Input file '{val}' not found."
                )

            # check output
            if f.metadata.get("must_not_exist") and os.path.exists(val):
                raise FileExistsError(
                    f"[{f.name}] Output directory '{val}' already exists."
                )

        # check if reference energy exists
        # (extxyz input is taken as V directly - no reference is applied)
        if self.ref_energy is None and not self.use_extxyz:
            warnings.warn("Use minimum energy as reference energy.")
        elif self.ref_energy is not None and self.use_extxyz:
            warnings.warn(
                "[extxyz] 'ref_energy' is ignored: extxyz energies are "
                "used as-is (V), no reference is subtracted."
            )

        # check if alpha > 0
        if self.alpha <= 0:
            raise ValueError(f"alpha must be greater than 0, got {self.alpha}.")

        if self.energy_unit is not None:
            norm = str(self.energy_unit).strip().lower()
            if norm == "hartree":
                self.energy_unit = "Hartree"
            elif norm == "ev":
                self.energy_unit = "eV"
            else:
                raise ValueError(
                    f"energy_unit must be 'Hartree' or 'eV', got {self.energy_unit!r}."
                )

        if self.seed is not None:
            if isinstance(self.seed, bool) or not isinstance(self.seed, int) or self.seed < 0:
                raise ValueError(
                    f"seed must be a non-negative integer, got {self.seed!r}."
                )

        # input-format rules:
        #   force set    -> force-aided fitting; xyz, energy and force must
        #                   be the SAME extxyz file (coordinates, energies
        #                   and forces are extracted from it)
        #   force absent -> energy-only: separate xyz + Hartree energy .dat,
        #                   OR a single extxyz file when xyz == energy
        if self.force is not None and not (self.xyz == self.energy == self.force):
            raise ValueError(
                "[force] Force-aided fitting requires a single extxyz file. "
                "Point 'xyz', 'energy' and 'force' at the same file; "
                "coordinates, energies (eV) and forces (eV/Angstrom) are "
                "extracted from it."
            )

    @property
    def use_extxyz(self) -> bool:
        return self.force is not None or self.xyz == self.energy

    @property
    def resolved_energy_unit(self) -> Literal["Hartree", "eV"]:
        if self.energy_unit is not None:
            return self.energy_unit
        return "eV" if self.use_extxyz else "Hartree"

    @classmethod
    def _from_mapping(
        cls,
        config_dict,
    ) -> "PrepareConfig":
        valid_keys = {f.name for f in fields(cls)}
        filtered_kwargs = {
            k: v for k, v in config_dict.items() if k in valid_keys
        }

        return cls(**filtered_kwargs)

    @classmethod
    def from_json(
        cls,
        config_json: str,
    ) -> "PrepareConfig":
        if not os.path.exists(config_json):
            raise FileNotFoundError(f"Config file '{config_json}' not found.")

        with open(config_json, "r") as f:
            config_dict = json.load(f)

        return cls._from_mapping(config_dict)

    @classmethod
    def from_toml(
        cls,
        config_toml: str,
    ) -> "PrepareConfig":
        return cls._from_mapping(load_config_dict(config_toml))

    @classmethod
    def from_file(
        cls,
        config_path: str,
    ) -> "PrepareConfig":
        return cls._from_mapping(load_config_dict(config_path))


@dataclass(frozen=True)
class PrepareSummary:
    n_samples: int
    n_atoms: int
    alpha: float
    n_pip: int
    ref_energy: float
    v_range: Tuple[float, float]
    output_dir: str
    energy_unit: str = "Hartree"
    seed: Optional[int] = None

    def log(self) -> None:
        WIDTH = 80

        print(f"  {'Samples:':<16} {self.n_samples}")
        print(f"  {'Atoms:':<16} {self.n_atoms}")
        print(f"  {'Morse Alpha:':<16} {self.alpha:<16.4f}")
        print(f"  {'PIP Dimension:':<16} {self.n_pip}")
        if self.seed is not None:
            print(f"  {'Default Seed:':<16} {self.seed}")

        print(f"  {'-' * (WIDTH - 4)}")

        print(f"  {'Ref Energy:':<16} {self.ref_energy:<16.8f} {self.energy_unit}")
        print(f"  {'V_min (eV):':<16} {self.v_range[0]:<16.4f}")
        print(f"  {'V_max (eV):':<16} {self.v_range[1]:<16.4f}")

        print(f"  {'-' * (WIDTH - 4)}")

        print(f"  {'Output Dir:':<16}")
        print(f"    {self.output_dir}")

        print("=" * WIDTH)
