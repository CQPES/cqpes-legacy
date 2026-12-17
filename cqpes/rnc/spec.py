"""Model specification for the RNC-LM engine (M0).

A ``ParamSpec`` is *pure data*: it says what the network is, not what it is
made of.  ``functional`` builds the forward pass from it, ``io`` converts
between it and Keras/equinox weights.  Keeping the spec free of framework
objects is what lets the same description feed training (JAX) and deployment
(``jaxpip``/equinox) without two code paths.

Only fully-connected stacks are described, matching ``utils.model.build_network``:
``widths = (n_feat, h1, ..., hk, n_out)`` with one activation shared by the
hidden layers and a linear output layer.

Parameter layout
----------------
``params`` is a plain ``dict`` of ``jax`` arrays::

    {"W0": (in, out), "b0": (out,), "W1": ..., "b1": ..., ...}

i.e. Keras' convention (weights are ``(fan_in, fan_out)``); the equinox /
``jaxpip`` deployment path uses the transpose, which ``io.to_equinox_weights``
applies explicitly.  The linear algebra of the LM step needs a single flat
vector, so the ordering is spelled out by :meth:`ParamSpec.flat_names` instead
of relying on ``ravel_pytree``'s ordering.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Dict, List, Sequence, Tuple

from cqpes._env import _setup_jax

# jax_enable_x64 must be set before the first array exists
_setup_jax()

import jax  # noqa: E402
import jax.numpy as jnp
import numpy as np

__all__ = [
    "ACTIVATIONS",
    "ForceSpec",
    "ParamSpec",
    "Params",
]

Params = Dict[str, jax.Array]


def _isru(x: jax.Array) -> jax.Array:
    """``x / sqrt(x^2 + 1)`` -- the custom activation registered in ``_env``."""
    return x / jnp.sqrt(jnp.square(x) + 1.0)


#: Activation name -> callable.  Names match ``NetworkConfig.activation``.
ACTIVATIONS = {
    "linear": lambda x: x,
    "tanh": jnp.tanh,
    "sigmoid": jax.nn.sigmoid,
    "isru": _isru,
}


@dataclass(frozen=True)
class ForceSpec:
    """Pure-data descriptor for the analytical force head in RNC-LM.

    Mirrors :class:`cqpes.utils.model.PIPNNForceModel`:
    input rows are packed as ``[X | flatten(dp/dxyz)]`` and output rows as
    ``[y | sqrt(force_weight) * F_norm]``.
    """

    n_feat: int
    n_cart: int
    v_p_scale: Tuple[float, ...]
    force_weight: float = 1.0

    def __post_init__(self) -> None:
        if int(self.n_feat) <= 0 or int(self.n_cart) <= 0:
            raise ValueError(
                f"n_feat and n_cart must be positive, got {self.n_feat}, {self.n_cart}"
            )
        if len(self.v_p_scale) != int(self.n_feat):
            raise ValueError(
                f"v_p_scale length {len(self.v_p_scale)} != n_feat {self.n_feat}"
            )
        if (
            isinstance(self.force_weight, bool)
            or not np.isfinite(float(self.force_weight))
            or float(self.force_weight) < 0.0
        ):
            raise ValueError(
                f"force_weight must be a finite number >= 0, got {self.force_weight!r}"
            )


@dataclass(frozen=True)
class ParamSpec:
    """Pure-data description of a dense network.

    Attributes:
        widths: ``(n_feat, h1, ..., hk, n_out)``; at least one hidden layer.
        activation: name in :data:`ACTIVATIONS`, applied to every hidden layer.
        dtype: array dtype (the engine is float64 throughout).
    """

    widths: Tuple[int, ...]
    activation: str = "tanh"
    dtype: str = "float64"

    def __post_init__(self) -> None:
        if len(self.widths) < 2:
            raise ValueError(
                f"widths must contain input and output dims, got {self.widths}"
            )
        if any(int(w) <= 0 for w in self.widths):
            raise ValueError(f"widths must be positive, got {self.widths}")
        if self.activation not in ACTIVATIONS:
            raise ValueError(
                f"unknown activation {self.activation!r}; "
                f"choose from {sorted(ACTIVATIONS)}"
            )

    # ------------------------------------------------------------------ #
    # constructors
    # ------------------------------------------------------------------ #
    @classmethod
    def from_network_config(
        cls,
        network,
        input_dim: int,
        activation: str | None = None,
    ) -> "ParamSpec":
        """Build from ``cqpes.types.train.NetworkConfig`` (+ the output layer)."""
        layers = tuple(int(h) for h in network.layers)

        return cls(
            widths=(int(input_dim),) + layers + (1,),
            activation=activation or str(network.activation),
        )

    # ------------------------------------------------------------------ #
    # shape bookkeeping
    # ------------------------------------------------------------------ #
    @property
    def n_layers(self) -> int:
        return len(self.widths) - 1

    @property
    def input_dim(self) -> int:
        return self.widths[0]

    @property
    def output_dim(self) -> int:
        return self.widths[-1]

    def names(self) -> List[str]:
        out: List[str] = []
        for i in range(self.n_layers):
            out += [f"W{i}", f"b{i}"]
        return out

    def shapes(self) -> Dict[str, Tuple[int, ...]]:
        out: Dict[str, Tuple[int, ...]] = {}
        for i in range(self.n_layers):
            out[f"W{i}"] = (self.widths[i], self.widths[i + 1])
            out[f"b{i}"] = (self.widths[i + 1],)
        return out

    @property
    def n_params(self) -> int:
        return sum(int(np.prod(s)) for s in self.shapes().values())

    #: Order used to flatten/unflatten; identical to Keras' ``get_weights()``.
    def flat_names(self) -> List[str]:
        return self.names()

    def flat_slices(self) -> Dict[str, slice]:
        out: Dict[str, slice] = {}
        start = 0
        for name in self.flat_names():
            size = int(np.prod(self.shapes()[name]))
            out[name] = slice(start, start + size)
            start += size
        return out

    # ------------------------------------------------------------------ #
    # init / conversions
    # ------------------------------------------------------------------ #
    def init(self, key: jax.Array) -> Params:
        """Glorot-uniform weights, zero biases (Keras' ``Dense`` defaults).

        The RNG differs from Keras', so this does *not* reproduce Keras'
        initial values bit for bit -- comparisons inject explicit weights.
        """
        params: Params = {}
        keys = jax.random.split(key, self.n_layers)

        for i, (fan_in, fan_out) in enumerate(
            zip(self.widths[:-1], self.widths[1:])
        ):
            limit = np.sqrt(6.0 / (fan_in + fan_out))
            params[f"W{i}"] = jax.random.uniform(
                keys[i],
                (fan_in, fan_out),
                minval=-limit,
                maxval=limit,
                dtype=self.dtype,
            )
            params[f"b{i}"] = jnp.zeros((fan_out,), dtype=self.dtype)

        return params

    def to_flat(self, params: Params) -> jax.Array:
        """Concatenate the parameters in :meth:`flat_names` order."""
        return jnp.concatenate(
            [jnp.ravel(params[name]) for name in self.flat_names()]
        )

    def from_flat(self, flat: jax.Array) -> Params:
        """Inverse of :meth:`to_flat`."""
        flat = jnp.reshape(flat, (-1,))
        slices = self.flat_slices()
        shapes = self.shapes()

        return {
            name: jnp.reshape(flat[slices[name]], shapes[name])
            for name in self.flat_names()
        }

    def cast(self, params: Params) -> Params:
        """Cast every leaf to ``self.dtype``."""
        return {k: jnp.asarray(v, dtype=self.dtype) for k, v in params.items()}

    # ------------------------------------------------------------------ #
    # interop keys
    # ------------------------------------------------------------------ #
    def equinox_shapes(self) -> Sequence[Tuple[Tuple[int, ...], Tuple[int, ...]]]:
        """Per-layer ``(kernel.T shape, bias shape)`` for the equinox stack."""
        return tuple(
            ((self.widths[i + 1], self.widths[i]), (self.widths[i + 1],))
            for i in range(self.n_layers)
        )
