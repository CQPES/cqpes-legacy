"""Format-agnostic configuration loading for CQPES.

Only ``.json`` and ``.toml`` are supported.  TOML is read with the Python 3.11
standard library :mod:`tomllib`, so no extra dependency is required.

TOML has no ``null`` value.  Optional fields that are ``null`` in JSON are
represented by omitting the key.  A small number of fields have a meaningful
``None`` value that is *not* the same as the default; for those, TOML accepts
an explicit string sentinel (currently ``gn_chunk = "none"`` -> ``None``).

This module must stay framework free: it is imported by the configuration
dataclasses and must never pull in TensorFlow or JAX.
"""

from __future__ import annotations

import json
import os
import tomllib
from typing import Any, Dict, Mapping, Union

PathLike = Union[str, os.PathLike]

SUPPORTED_FORMATS = ("json", "toml")

#: TOML string sentinel that maps to ``None`` for ``rnc-lm.gn_chunk``
#: (``gn_chunk = None`` disables chunking, i.e. keeps the full Jacobian).
_TOML_NONE = "none"


def detect_config_format(path: PathLike) -> str:
    """Return ``"json"`` or ``"toml"`` from the file extension.

    Raises:
        ValueError: if the extension is not supported.
    """
    path_str = os.fspath(path)
    ext = os.path.splitext(path_str)[1].lower()

    if ext == ".json":
        return "json"
    if ext == ".toml":
        return "toml"

    supported = ", ".join(f".{fmt}" for fmt in SUPPORTED_FORMATS)
    raise ValueError(
        f"Unsupported config file extension '{ext or '<none>'}' for "
        f"'{path_str}'. Supported formats: {supported}."
    )


def _normalise_toml_config(config: Mapping[str, Any]) -> Dict[str, Any]:
    """Normalise TOML-only sentinels into the Python values JSON can express.

    The input mapping is not mutated in place.
    """
    out: Dict[str, Any] = dict(config)

    for key in ("rnc-lm", "rnc_lm"):
        block = out.get(key)

        if not isinstance(block, Mapping):
            continue

        block_copy = dict(block)
        gn_chunk = block_copy.get("gn_chunk")

        if isinstance(gn_chunk, str) and gn_chunk.strip().lower() == _TOML_NONE:
            block_copy["gn_chunk"] = None

        out[key] = block_copy

    return out


def load_config_dict(path: PathLike) -> Dict[str, Any]:
    """Load a ``.json`` or ``.toml`` config file into a plain dictionary.

    Args:
        path: path to the configuration file.

    Returns:
        The parsed top-level table/object as a ``dict``.  TOML-only sentinels
        are normalised before returning.

    Raises:
        FileNotFoundError: if ``path`` does not exist.
        ValueError: unsupported extension, malformed file, or a non-mapping
            root node.
    """
    path_str = os.fspath(path)

    if not os.path.exists(path_str):
        raise FileNotFoundError(f"Config file '{path_str}' not found.")

    fmt = detect_config_format(path_str)

    if fmt == "json":
        try:
            with open(path_str, "r", encoding="utf-8") as f:
                data = json.load(f)
        except json.JSONDecodeError as exc:
            raise ValueError(
                f"Invalid JSON config '{path_str}': {exc}"
            ) from exc
    else:  # fmt == "toml"
        try:
            with open(path_str, "rb") as f:
                data = tomllib.load(f)
        except tomllib.TOMLDecodeError as exc:
            raise ValueError(
                f"Invalid TOML config '{path_str}': {exc}"
            ) from exc

    if not isinstance(data, dict):
        raise ValueError(
            f"Config root in '{path_str}' must be a table/object, "
            f"got {type(data).__name__}."
        )

    if fmt == "toml":
        return _normalise_toml_config(data)

    return data
