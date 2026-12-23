"""Mineral patches: three variants of a heavy crystal cluster growing out of broken rock (node radius 0.6 tiles)."""

import math
import random
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

# Per variant: seed and the main crystals as (x, y, radius, height, lean outward in degrees)
VARIANTS = {
    "minerals_a": (11, [(0.00, 0.06, 0.235, 1.20, 5), (0.27, -0.12, 0.185, 0.92, 24), (-0.27, -0.10, 0.195, 0.86, 26),
                        (-0.10, 0.36, 0.165, 0.80, 28), (0.26, 0.30, 0.140, 0.62, 34)]),
    "minerals_b": (23, [(-0.16, 0.00, 0.225, 1.08, 12), (0.18, 0.12, 0.215, 1.14, 13), (0.08, -0.32, 0.175, 0.76, 30),
                        (-0.38, 0.26, 0.145, 0.62, 36), (0.44, -0.12, 0.140, 0.58, 38)]),
    "minerals_c": (37, [(0.08, -0.04, 0.250, 1.02, 8), (-0.24, 0.20, 0.200, 0.98, 22), (-0.26, -0.24, 0.160, 0.72, 32),
                        (0.38, 0.18, 0.165, 0.74, 32), (0.24, -0.36, 0.145, 0.60, 36)]),
}


def outward(x, y, degrees):
    """Euler rotation tilting +Z away from the middle of the cluster."""
    return 0.0, math.radians(degrees), math.atan2(y, x)


for name, (seed, crystals) in VARIANTS.items():
    rng = random.Random(seed)
    kit.reset_scene()
    patch = kit.Part("minerals")
    patch.rock((0.0, 0.0, 0.02), (0.62, 0.56, 0.20), rng)
    for i in range(9):
        a = math.tau * i / 9 + rng.uniform(-0.2, 0.2)
        size = rng.uniform(0.12, 0.23)
        spot = (math.cos(a) * 0.56, math.sin(a) * 0.52, size * 0.25)
        patch.rock(spot, (size, size * 0.85, size * 0.75), rng, mat=rng.choice(("Rock", "Rock", "RockLight")), detail=1)
    for x, y, radius, height, lean in crystals:
        patch.crystal((x, y, 0.02), radius, height, outward(x, y, lean), rng)
    for i in range(11):  # small shards filling the gaps around the rim
        a = math.tau * i / 11 + rng.uniform(-0.25, 0.25)
        x, y = math.cos(a) * rng.uniform(0.40, 0.58), math.sin(a) * rng.uniform(0.38, 0.54)
        patch.crystal((x, y, 0.04), rng.uniform(0.055, 0.095), rng.uniform(0.24, 0.44),
                      outward(x, y, rng.uniform(22, 48)), rng)
    kit.export(name, [patch])
