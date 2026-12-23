"""Supply Depot: fenced stack of shipping containers, crates and fuel on a 2x2-tile pad."""
import math
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

SIDES = (-1, 1)

kit.reset_scene()
body = kit.Part("body")
body.box((1.92, 1.92, 0.08), (0.0, 0.0, 0.04), "Concrete", bevel=0.025)
for i in (-0.48, 0.48):
    body.box((0.012, 1.88, 0.004), (i, 0.0, 0.081), "HullDark", bevel=0.0)
    body.box((1.88, 0.012, 0.004), (0.0, i, 0.081), "HullDark", bevel=0.0)


def container(x, y, z, mat, length=0.96, width=0.38, height=0.36):
    """Ribbed shipping container lying along X, doors at +X."""
    body.box((length, width, height), (x, y, z + height / 2), mat, bevel=0.010)
    for i in range(9):
        for s in SIDES:
            body.box((0.045, 0.014, height - 0.08), (x - length * 0.43 + i * length * 0.1075, y + s * width / 2, z + height / 2),
                     mat, bevel=0.0)
    for sx in SIDES:
        for s in SIDES:
            body.box((0.032, 0.032, height + 0.012), (x + sx * (length / 2 - 0.010), y + s * (width / 2 - 0.010), z + height / 2),
                     "HullDark", bevel=0.0)
    for s in SIDES:
        body.strut((x + length / 2 + 0.008, y + s * 0.06, z + 0.03), (x + length / 2 + 0.008, y + s * 0.06, z + height - 0.03),
                   0.008, "Steel", sides=4)


container(-0.32, 0.62, 0.08, "Armor")
container(-0.32, 0.18, 0.08, "Team")
container(-0.26, 0.40, 0.45, "Team")
container(-0.36, -0.30, 0.08, "Sand")

# Crates, drums and a pallet of ammunition
for x, y, z, size in ((0.50, 0.66, 0.08, 0.24), (0.76, 0.62, 0.08, 0.22), (0.60, 0.64, 0.32, 0.20), (0.62, 0.34, 0.08, 0.22)):
    body.box((size, size, size), (x, y, z + size / 2), "Fatigues", bevel=0.010)
    body.box((size * 1.02, size * 0.14, size * 1.02), (x, y, z + size / 2), "HullDark", bevel=0.0)
for i in range(6):
    x, y = -0.66 + (i % 3) * 0.15, -0.68 - (i // 3) * 0.15
    body.cylinder(0.064, 0.20, (x, y, 0.18), "Hazard" if i == 1 else "Armor", sides=12, bevel=0.0)
    body.cylinder(0.067, 0.014, (x, y, 0.18), "HullDark", sides=12, bevel=0.0)

# Control booth with a roof light
body.box((0.40, 0.40, 0.44), (0.60, -0.58, 0.30), "Armor", bevel=0.018, taper=(0.94, 0.94))
body.box((0.392, 0.392, 0.12), (0.60, -0.58, 0.40), "Glass", bevel=0.0)
body.box((0.46, 0.46, 0.04), (0.60, -0.58, 0.54), "HullDark", bevel=0.010)
body.box((0.30, 0.30, 0.012), (0.60, -0.58, 0.566), "Team", bevel=0.003)
body.cylinder(0.024, 0.05, (0.72, -0.46, 0.59), "GlowWarm", sides=8, bevel=0.0)
body.strut((0.48, -0.70, 0.56), (0.48, -0.70, 1.02), 0.007, "GunMetal")
for x, y in ((-0.88, 0.88), (-0.88, -0.88), (0.88, 0.88), (0.88, -0.88)):  # corner bollards
    body.cylinder(0.034, 0.24, (x, y, 0.19), "Hazard", sides=8, bevel=0.0)

kit.export("supply_depot", [body])
