"""Gas geyser: cracked rock mound with three open vents over glowing gas (node radius 0.6 tiles).

The rising vapor is a particle effect that belongs to the game, so it is not part of the model.
"""

import math
import random
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

VENTS = [(-0.10, 0.10, 0.36, 0.56), (0.34, -0.14, 0.25, 0.38), (-0.20, -0.38, 0.21, 0.29)]  # x, y, foot radius, height

rng = random.Random(5)
kit.reset_scene()
geyser = kit.Part("geyser")
geyser.rock((0.0, 0.0, 0.0), (0.76, 0.72, 0.17), rng, rough=0.10)

for x, y, foot, height in VENTS:
    lip, throat = foot * 0.60, foot * 0.44
    # Rock chimney that turns back down inside itself, so the vent is really open
    geyser.lathe([(foot * 1.25, 0.0), (foot, height * 0.32), (foot * 0.78, height * 0.70), (lip, height),
                  (throat, height * 0.97), (throat * 0.82, height * 0.66)], (x, y, 0.02), "Rock", rng, rough=0.10)
    geyser.cylinder(throat * 0.92, 0.02, (x, y, 0.02 + height * 0.74), "GasGlow", sides=12, bevel=0.0)
    # Mineral crust: a ragged collar fused to the lip
    geyser.lathe([(foot * 0.80, height * 0.74), (lip * 1.16, height * 1.01), (lip * 0.96, height * 1.05),
                  (throat * 0.97, height * 0.99), (throat * 0.97, height * 0.80)], (x, y, 0.02), "Sulfur", rng, rough=0.10,
                 tube=True)

for i in range(12):  # boulders around the rim
    a = math.tau * i / 12 + rng.uniform(-0.18, 0.18)
    size = rng.uniform(0.09, 0.19)
    geyser.rock((math.cos(a) * 0.68, math.sin(a) * 0.64, size * 0.3), (size, size * 0.85, size * 0.8), rng,
                mat=rng.choice(("Rock", "RockLight")), detail=1)
for x, y, radius in ((0.12, 0.44, 0.085), (0.02, -0.16, 0.060), (0.46, 0.22, 0.065), (-0.50, -0.06, 0.070)):
    # Small bubbling pools between the vents
    geyser.lathe([(radius * 1.7, 0.0), (radius * 1.25, 0.10), (radius, 0.09), (radius * 0.9, 0.05)], (x, y, 0.09),
                 "Sulfur", rng, sides=9, rough=0.10)
    geyser.cylinder(radius * 0.96, 0.015, (x, y, 0.162), "GasGlow", sides=9, bevel=0.0)

kit.export("gas_geyser", [geyser])
