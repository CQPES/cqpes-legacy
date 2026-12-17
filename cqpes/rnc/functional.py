"""Pure-function forward pass, residual map and Taylor coefficients (M0).

Everything here is a function of ``(params, spec, ...)`` only -- no Keras
objects, no mutable state.  That is what makes ``jax.vjp`` / ``jax.jvp`` /
``jax.experimental.jet`` composable, which is the whole point of the v3 engine.

Residual convention
-------------------
The engine's residual is the *weighted* one (v2.5.0 semantics)::

    r = sqrt(w) * (y - predict(params, x))

so ``G = J^T W J``, ``J^T W r`` and the RNC coefficients all follow from it
without any extra plumbing:

    >>> R0, series = taylor_residuals(params, spec, x, y, c_list, order, w)
    >>> # series[k - 1] is R_k = d^k/dt^k r(theta(t)) at t = 0
"""

from __future__ import annotations

from math import factorial
from typing import List, Optional, Sequence, Tuple

from cqpes._env import _setup_jax

# jax_enable_x64 must be set before the first array exists
_setup_jax()

import jax  # noqa: E402
import jax.numpy as jnp

from .spec import ACTIVATIONS, ForceSpec, ParamSpec, Params

__all__ = [
    "predict",
    "predict_force",
    "residual",
    "residual_grad",
    "normalise_sample_weight",
    "taylor_residuals",
]


def _activate(name: str, x: jax.Array) -> jax.Array:
    return ACTIVATIONS[name](x)


def predict_force(
    params: Params,
    spec: ParamSpec,
    x: jax.Array,
    force_spec: ForceSpec,
) -> jax.Array:
    """Packed energy+force forward pass: ``(batch, n_feat*(1+n_cart)) -> (batch, 1+n_cart)``.

    Uses ``jax.vmap(jax.value_and_grad(...))`` to compute ``(y, dy/dX)`` directly,
    supporting every differentiable activation and composing cleanly with
    ``jax.jit``, ``jax.jacrev``, and ``jax.experimental.jet``.
    """
    packed = jnp.asarray(x, dtype=spec.dtype)
    n_feat = force_spec.n_feat
    n_cart = force_spec.n_cart
    X = packed[:, :n_feat]
    dpdx = jnp.reshape(packed[:, n_feat:], (-1, n_cart, n_feat))

    def _energy_one(xi: jax.Array) -> jax.Array:
        h = xi
        for i in range(spec.n_layers):
            h = h @ params[f"W{i}"] + params[f"b{i}"]
            if i < spec.n_layers - 1:
                h = _activate(spec.activation, h)
        return jnp.squeeze(h, axis=-1)

    y, g = jax.vmap(jax.value_and_grad(_energy_one))(X)
    v_p_scale = jnp.asarray(force_spec.v_p_scale, dtype=spec.dtype)
    forces = -jnp.einsum("ni,nki->nk", g * v_p_scale, dpdx)
    force_scale = jnp.sqrt(jnp.asarray(force_spec.force_weight, dtype=spec.dtype))
    return jnp.concatenate([y[:, None], force_scale * forces], axis=1)


def predict(
    params: Params,
    spec: ParamSpec,
    x: jax.Array,
    force_spec: Optional[ForceSpec] = None,
) -> jax.Array:
    """Network forward pass: energy-only or packed energy+force when ``force_spec`` is set."""
    if force_spec is not None:
        return predict_force(params, spec, x, force_spec)

    h = jnp.asarray(x, dtype=spec.dtype)

    for i in range(spec.n_layers):
        h = h @ params[f"W{i}"] + params[f"b{i}"]

        if i < spec.n_layers - 1:  # linear output layer
            h = _activate(spec.activation, h)

    return h


def normalise_sample_weight(
    sample_weight: Optional[jax.Array],
    dtype: str,
) -> Optional[jax.Array]:
    """Validate and normalise a per-sample weight to a ``(batch, 1)`` column.

    Same contract as the TF engine (v2.5.0): ``None``, ``(batch,)`` or
    ``(batch, 1)`` accepted; the result is mean-1 normalised (only weight
    *ratios* carry information, because ``lambda*D`` does not scale with ``w``)
    and validated to be non-negative with a positive mean.

    *Eager only*: it does a Python-level check, so call it once per training
    step (as the trainer does) and pass the returned column to
    :func:`residual`, which stays traceable by ``jet``/``vjp``.
    """
    if sample_weight is None:
        return None

    sw = jnp.asarray(sample_weight, dtype=dtype)

    if sw.ndim == 1:
        sw = sw[:, None]

    if sw.ndim != 2 or sw.shape[1] != 1:
        raise ValueError(
            f"sample_weight must have shape (batch,) or (batch, 1); got {sw.shape}"
        )

    mean = jnp.mean(sw)

    if not bool(jnp.all(mean > 0.0)):
        raise ValueError("sample_weight must be non-negative with a positive mean.")

    if not bool(jnp.all(sw >= 0.0)):
        raise ValueError("sample_weight must be non-negative.")

    return sw / mean


def residual(
    params: Params,
    spec: ParamSpec,
    x: jax.Array,
    y: jax.Array,
    sample_weight: Optional[jax.Array] = None,
    force_spec: Optional[ForceSpec] = None,
) -> jax.Array:
    """Weighted residual vector ``sqrt(w) * (y - predict)``, shape ``(batch, n_out)``.

    ``sample_weight`` must already be the ``(batch, 1)`` column returned by
    :func:`normalise_sample_weight` (``None`` means unweighted).  No validation
    happens here, so the function is traceable by ``jet``/``vjp``/``jacrev``.
    """
    r = jnp.asarray(y, dtype=spec.dtype) - predict(
        params, spec, x, force_spec=force_spec
    )

    return r if sample_weight is None else r * jnp.sqrt(sample_weight)


def residual_grad(
    params: Params,
    spec: ParamSpec,
    x: jax.Array,
    y: jax.Array,
    sample_weight: Optional[jax.Array] = None,
    force_spec: Optional[ForceSpec] = None,
) -> Tuple[jax.Array, Params]:
    """Residual and its Jacobian w.r.t. the *flat* parameter vector.

    Returns ``(r, J)`` with ``r`` of shape ``(batch * n_out,)`` and ``J`` of
    shape ``(batch * n_out, n_params)`` -- the layout the LM normal equations
    use.  Differentiates per sample via ``jax.vmap`` so reverse-mode AD never
    builds a cross-sample ``(batch*n_out) x (batch*n_out)`` identity cotangent.
    """
    flat = spec.to_flat(params)
    xj = jnp.asarray(x, dtype=spec.dtype)
    yj = jnp.asarray(y, dtype=spec.dtype)
    if yj.ndim == 1:
        yj = yj[:, None]
    swj = (
        None
        if sample_weight is None
        else jnp.asarray(sample_weight, dtype=spec.dtype)
    )

    scalar_out = (force_spec is None) and (int(yj.shape[1]) == 1)

    if swj is None:
        if scalar_out:

            def _r_one(flat_params: jax.Array, xi: jax.Array, yi: jax.Array) -> jax.Array:
                return residual(
                    spec.from_flat(flat_params), spec, xi[None, :], yi[None, :], None
                )[0, 0]

            r, J = jax.vmap(
                jax.value_and_grad(_r_one, argnums=0), in_axes=(None, 0, 0)
            )(flat, xj, yj)
            return r, J

        def _r_vec(flat_params: jax.Array, xi: jax.Array, yi: jax.Array) -> jax.Array:
            return residual(
                spec.from_flat(flat_params),
                spec,
                xi[None, :],
                yi[None, :],
                None,
                force_spec=force_spec,
            )[0]

        r_b = jax.vmap(_r_vec, in_axes=(None, 0, 0))(flat, xj, yj)
        J_b = jax.vmap(jax.jacrev(_r_vec, argnums=0), in_axes=(None, 0, 0))(
            flat, xj, yj
        )
        return jnp.reshape(r_b, (-1,)), jnp.reshape(J_b, (-1, flat.shape[0]))

    if scalar_out:

        def _r_one_w(
            flat_params: jax.Array, xi: jax.Array, yi: jax.Array, swi: jax.Array
        ) -> jax.Array:
            return residual(
                spec.from_flat(flat_params),
                spec,
                xi[None, :],
                yi[None, :],
                swi[None, :],
            )[0, 0]

        r, J = jax.vmap(
            jax.value_and_grad(_r_one_w, argnums=0), in_axes=(None, 0, 0, 0)
        )(flat, xj, yj, swj)
        return r, J

    def _r_vec_w(
        flat_params: jax.Array, xi: jax.Array, yi: jax.Array, swi: jax.Array
    ) -> jax.Array:
        return residual(
            spec.from_flat(flat_params),
            spec,
            xi[None, :],
            yi[None, :],
            swi[None, :],
            force_spec=force_spec,
        )[0]

    r_b = jax.vmap(_r_vec_w, in_axes=(None, 0, 0, 0))(flat, xj, yj, swj)
    J_b = jax.vmap(jax.jacrev(_r_vec_w, argnums=0), in_axes=(None, 0, 0, 0))(
        flat, xj, yj, swj
    )
    return jnp.reshape(r_b, (-1,)), jnp.reshape(J_b, (-1, flat.shape[0]))


def _curve_points(
    params: Params,
    spec: ParamSpec,
    c_list: Sequence[jax.Array],
):
    """``t -> theta(t) = theta + sum_q t^q / q! * c_q`` with ``c_q`` as flat vectors."""
    base = spec.to_flat(params)
    coeffs = [jnp.reshape(jnp.asarray(c, dtype=spec.dtype), (-1,)) for c in c_list]

    def point(t: jax.Array) -> Params:
        flat = base
        for q, c in enumerate(coeffs, start=1):
            flat = flat + (t**q) / factorial(q) * c
        return spec.from_flat(flat)

    return point


def taylor_residuals(
    params: Params,
    spec: ParamSpec,
    x: jax.Array,
    y: jax.Array,
    c_list: Sequence[jax.Array],
    order: int,
    sample_weight: Optional[jax.Array] = None,
    force_spec: Optional[ForceSpec] = None,
) -> Tuple[jax.Array, List[jax.Array]]:
    """Taylor coefficients of the residual along the RNC curve.

    ``c_list = [c_1, ..., c_{n-1}]`` are flat parameter-space vectors (the
    already-solved RNC coefficients), ``order = n``.  Returns ``(R_0, [R_1, ...,
    R_order])`` where ``R_k = d^k/dt^k r(theta(t))|_{t=0}``.

    Convention (pinned by ``tests/test_rnc_m0.py``): ``jax.experimental.jet``
    returns **derivatives**, i.e. leaf ``k-1`` is ``R_k`` -- not Taylor
    coefficients ``R_k / k!``.
    """
    from jax.experimental.jet import jet

    point = _curve_points(params, spec, c_list)

    def f(t: jax.Array) -> jax.Array:
        return jnp.ravel(
            residual(
                point(t),
                spec,
                x,
                y,
                sample_weight,
                force_spec=force_spec,
            )
        )

    series = ((1.0,) + (0.0,) * (order - 1),)
    r0, out = jet(f, (jnp.zeros((), dtype=spec.dtype),), series)

    return r0, list(out)
