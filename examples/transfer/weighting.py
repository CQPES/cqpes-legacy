"""Pluggable sample-weighting function for CQPES.

Use with::

    cqpes transfer transfer.json -w examples/transfer/weighting.py

The function receives the target interaction energy ``v`` in eV and returns
a non-negative sample weight.  The example below reproduces the SynATL
weight used for the H2O-N2 PES:

    w = 1                         v <= 0
    w = A / (A + v)               v > 0,  A = 50 cm^-1

It keeps full weight on the attractive/well region and smoothly down-weights
the repulsive wall.  Increase ``A_CM`` for a milder weight, or just return
1.0 from ``weighting`` to recover uniform weighting.
"""

CM_PER_EV = 8065.543937349212  # CODATA 2022
A_CM = 50.0


def weighting(v: float) -> float:
    e_cm = float(v) * CM_PER_EV
    if e_cm <= 0.0:
        return 1.0
    return A_CM / (A_CM + e_cm)
