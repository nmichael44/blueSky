"""Barracks: arched troop hall with an armored entrance on a 3x3-tile concrete pad."""
import math
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

SIDES = (-1, 1)

kit.reset_scene()
body = kit.Part("body")
body.box((2.90, 2.90, 0.10), (0.0, 0.0, 0.05), "Concrete", bevel=0.03)
for i in (-0.72, 0.0, 0.72):
    body.box((0.012, 2.84, 0.004), (i, 0.0, 0.101), "HullDark", bevel=0.0)
    body.box((2.84, 0.012, 0.004), (0.0, i, 0.101), "HullDark", bevel=0.0)


def arch(x0, x1, radius, y, z, mat, squash=0.92, steps=10):
    """Half-barrel roof running along X."""
    ring = [(math.cos(math.pi * i / steps) * radius, math.sin(math.pi * i / steps) * radius * squash)
            for i in range(steps + 1)]
    body.solid([(x, y + a, z + b) for x in (x0, x1) for a, b in ring], mat, bevel=0.0)


# Main hall with ribs, a team stripe and end walls
HALL_Y = 0.38
body.box((2.10, 1.62, 0.26), (-0.22, HALL_Y, 0.23), "Armor", bevel=0.02)
arch(-1.24, 0.80, 0.78, HALL_Y, 0.34, "Armor")
for i in range(7):
    x = -1.20 + i * 0.325
    arch(x - 0.025, x + 0.025, 0.805, HALL_Y, 0.34, "HullDark")
arch(-0.62, -0.30, 0.800, HALL_Y, 0.34, "Team")
arch(0.36, 0.66, 0.800, HALL_Y, 0.34, "Team")
for y in (-0.36, 0.0, 0.36):  # ridge vents
    body.cylinder(0.065, 0.10, (y - 0.22, HALL_Y, 1.09), "Steel", sides=10, bevel=0.0)
    body.cylinder(0.085, 0.025, (y - 0.22, HALL_Y, 1.15), "HullDark", sides=10, bevel=0.0)
for s in SIDES:  # side windows
    for i in range(5):
        body.box((0.16, 0.020, 0.09), (-1.00 + i * 0.39, HALL_Y + s * 0.812, 0.24),
                 "GlowCool" if i in (1, 3) else "Glass", bevel=0.0)

# Armored entrance facing +X
body.solid([(x, HALL_Y + s * y, z) for s in SIDES for x, y, z in (
    (0.72, 0.50, 0.10), (1.24, 0.46, 0.10), (0.72, 0.44, 0.74), (1.12, 0.40, 0.70))], "Armor", bevel=0.025)
body.box((0.05, 0.50, 0.44), (1.21, HALL_Y, 0.34), "Bore", bevel=0.0, rot=(0.0, -0.18, 0.0))
for s in SIDES:
    body.box((0.05, 0.225, 0.42), (1.225, HALL_Y + s * 0.118, 0.34), "Steel", bevel=0.008, rot=(0.0, -0.18, 0.0))
    body.box((0.06, 0.05, 0.05), (1.195, HALL_Y + s * 0.32, 0.56), "GlowWarm", bevel=0.0)
body.box((0.34, 0.66, 0.018), (0.92, HALL_Y, 0.728), "Team", bevel=0.004, rot=(0.0, 0.10, 0.0))

# Training yard: command hut, obstacle wall, target boards and crates
body.box((0.72, 0.52, 0.42), (-0.90, -0.92, 0.31), "Armor", bevel=0.02, taper=(0.94, 0.94))
body.box((0.78, 0.58, 0.05), (-0.90, -0.92, 0.545), "HullDark", bevel=0.012)
body.box((0.44, 0.34, 0.014), (-0.90, -0.92, 0.576), "Team", bevel=0.003)
body.box((0.012, 0.26, 0.12), (-0.538, -0.92, 0.38), "GlowCool", bevel=0.0)
body.strut((-1.15, -0.74, 0.56), (-1.15, -0.74, 1.30), 0.009, "GunMetal")
for i in range(3):
    x = 0.02 + i * 0.36
    body.box((0.05, 0.52, 0.18 + i * 0.09), (x, -0.98, 0.19 + i * 0.045), "Sand", bevel=0.010)
    body.box((0.058, 0.54, 0.022), (x, -0.98, 0.275 + i * 0.09), "HullDark", bevel=0.0)
for y in (-1.22, -0.98, -0.74):
    body.strut((1.18, y, 0.10), (1.18, y, 0.34), 0.010, "GunMetal")
    body.box((0.016, 0.12, 0.16), (1.18, y, 0.40), "Hazard", bevel=0.0)
for x, y, z in ((-0.30, -1.22, 0.18), (-0.30, -1.02, 0.18), (-0.30, -1.12, 0.34)):
    body.box((0.17, 0.17, 0.16), (x, y, z), "Fatigues", bevel=0.010)
for x, y in ((1.30, -1.32), (1.30, 1.32), (-1.32, 1.32)):
    body.cylinder(0.016, 0.72, (x, y, 0.46), "GunMetal", sides=6, bevel=0.0)
    body.box((0.10, 0.10, 0.05), (x, y, 0.83), "GlowWarm", bevel=0.0)

kit.export("barracks", [body])
