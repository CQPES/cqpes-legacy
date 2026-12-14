"""RNC-LM v3 engine -- the JAX training path.

This package produces the ``"rnc-lm"`` engine of ``cqpes train``.  It provides:

* :mod:`cqpes.rnc.spec` -- a pure-data network description,
* :mod:`cqpes.rnc.functional` -- forward / (weighted) residual / Taylor
  coefficients along an RNC curve,
* :mod:`cqpes.rnc.io` -- Keras checkpoint and equinox/``jaxpip`` weight bridges,
* :mod:`cqpes.rnc.geometry` -- damped normal equations + the RNC recursion,
* :mod:`cqpes.rnc.config` -- the ``"rnc-lm"`` schema (with legacy aliases),
* :mod:`cqpes.rnc.controller` -- the scalar trust-region rules (Eqs. 33-40),
* :mod:`cqpes.rnc.driver` -- the outer loop over an abstract residual map,
* :mod:`cqpes.rnc.trainer` -- one epoch = one LM iteration on a data set.

Why JAX: ``jax.experimental.jet`` gives exact high-order derivatives along the
curve, which TF cannot do (nested ``ForwardAccumulator`` returns first order
only).  See ``~/notes/rnc-lm/plan.typ`` for the full rationale.

The jax-based submodules initialise ``jax_enable_x64`` themselves, before their
first array is created; the two framework-free ones (``config``, ``controller``)
can be imported without pulling JAX in, which is what lets
``cqpes.types.train`` parse an ``"rnc-lm"`` block cheaply.
"""

from importlib import import_module

__version__ = "3.0.4"

#: Submodules are imported lazily: ``cqpes.rnc.config`` and
#: ``cqpes.rnc.controller`` are pure Python, so importing them (e.g. from
#: ``cqpes.types.train``) must not pull jax in.  The jax-based modules call
#: ``_setup_jax()`` themselves, before their first array is created.
_SUBMODULES = (
    "config",
    "controller",
    "driver",
    "functional",
    "geometry",
    "io",
    "spec",
    "trainer",
)

__all__ = list(_SUBMODULES)


def __getattr__(name: str):
    if name in _SUBMODULES:
        module = import_module(f".{name}", __name__)
        globals()[name] = module

        return module

    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")
