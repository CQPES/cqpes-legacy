import glob
import os
import re
from typing import Tuple

from natsort import natsorted


def find_best_checkpoint(
    workdir: str,
) -> Tuple[str, str]:
    ckpt_dir = os.path.join(workdir, "ckpt")
    h5_files = [
        p
        for p in natsorted(glob.glob(os.path.join(ckpt_dir, "*.h5")))
        if not os.path.basename(p).endswith("_last.weights.h5")
    ]

    if not h5_files:
        raise FileNotFoundError(f"No weights found in {ckpt_dir}")

    best_path = h5_files[-1]

    match = re.search(
        r"epoch_(\d+)_val_mse_([\d.e-]+)",
        os.path.basename(best_path),
    )

    label = match.group(0) if match else "epoch_unknown"

    return best_path, label


def find_last_checkpoint(
    workdir: str,
) -> Tuple[str, str]:
    """Locate the final-epoch checkpoint saved when ``fit.save_last=True``."""
    ckpt_dir = os.path.join(workdir, "ckpt")
    last_files = natsorted(
        glob.glob(os.path.join(ckpt_dir, "*_last.weights.h5"))
    )

    if not last_files:
        raise FileNotFoundError(
            f"No final-epoch checkpoint (*_last.weights.h5) found in {ckpt_dir}. "
            "Enable 'fit.save_last': true in train.json to save final-epoch weights."
        )

    return last_files[-1], "epoch_last"
