"""Factory: vehicle plant with a sawtooth roof, roller door, stacks and gantry crane on a 3x3-tile pad."""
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

# Assembly hall
X0, X1, Y0, Y1, WALL = -1.30, 0.62, -0.92, 1.30, 0.86
mid_x, mid_y, len_x, len_y = (X0 + X1) / 2, (Y0 + Y1) / 2, X1 - X0, Y1 - Y0
body.box((len_x, len_y, WALL), (mid_x, mid_y, 0.10 + WALL / 2), "Armor", bevel=0.025)
body.box((len_x + 0.06, len_y + 0.06, 0.12), (mid_x, mid_y, 0.16), "HullDark", bevel=0.015)
body.box((len_x + 0.03, len_y + 0.03, 0.09), (mid_x, mid_y, 0.86), "Team", bevel=0.010)
for i in range(6):  # wall buttresses
    x = X0 + 0.16 + i * (len_x - 0.32) / 5
    for y in (Y0 - 0.02, Y1 + 0.02):
        body.box((0.07, 0.07, WALL - 0.06), (x, y, 0.10 + WALL / 2), "Armor", bevel=0.010)
# Sawtooth roof with skylights facing south
TEETH = 4
depth = len_y / TEETH
for i in range(TEETH):
    y = Y0 + i * depth
    body.solid([(x, y + a, 0.96 + b) for x in (X0 + 0.03, X1 - 0.03) for a, b in
                ((0.02, 0.0), (depth - 0.01, 0.0), (0.06, 0.27), (0.12, 0.29))], "HullDark", bevel=0.008)
    for k in range(5):
        body.box((0.29, 0.012, 0.17), (X0 + 0.24 + k * 0.36, y + 0.032, 1.105),
                 "GlowWarm" if (k + i) % 3 == 0 else "Glass", bevel=0.0, rot=(-0.15, 0.0, 0.0))

# Vehicle door facing +X, with a hazard frame and apron
door_y = 0.19
body.box((0.05, 1.10, 0.66), (X1 + 0.005, door_y, 0.44), "Bore", bevel=0.0)
for i in range(6):
    body.box((0.045, 1.04, 0.094), (X1 + 0.022, door_y, 0.17 + i * 0.104), "Steel", bevel=0.008)
for s in SIDES:
    body.box((0.10, 0.09, 0.74), (X1 + 0.03, door_y + s * 0.58, 0.47), "HullDark", bevel=0.010)
    for i in range(4):
        body.box((0.012, 0.092, 0.06), (X1 + 0.084, door_y + s * 0.58, 0.19 + i * 0.15), "Hazard", bevel=0.0)
    for i in range(6):
        body.box((0.06, 0.05, 0.004), (X1 + 0.16 + i * 0.12, door_y + s * 0.58, 0.103), "Hazard", bevel=0.0)
body.box((0.13, 1.26, 0.08), (X1 + 0.03, door_y, 0.85), "HullDark", bevel=0.012)

# Exhaust stacks
for x, height in ((-1.06, 1.02), (-0.74, 0.86)):
    body.cylinder(0.115, height, (x, -1.17, 0.10 + height / 2), "Steel", top=0.090, sides=14, bevel=0.0)
    body.cylinder(0.108, 0.07, (x, -1.17, 0.10 + height * 0.72), "Hazard", sides=14, bevel=0.0)
    body.cylinder(0.105, 0.05, (x, -1.17, 0.12 + height), "GunMetal", sides=14, bevel=0.0)
    body.cylinder(0.075, 0.006, (x, -1.17, 0.148 + height), "Bore", sides=14, bevel=0.0)
    body.strut((x, -1.10, 0.62), (x, -0.90, 0.62), 0.040, "GunMetal", sides=8)

# Gantry crane over the parts yard
for x in (-0.36, 0.98):
    for y in (-1.34, -1.04):
        body.strut((x, y, 0.10), (x, -1.19, 0.98), 0.024, "Hazard", sides=6)
body.box((1.50, 0.07, 0.08), (0.31, -1.19, 1.00), "Hazard", bevel=0.010)
body.box((0.13, 0.13, 0.10), (0.44, -1.19, 0.92), "HullDark", bevel=0.012)
body.strut((0.44, -1.19, 0.90), (0.44, -1.19, 0.48), 0.007, "GunMetal")
body.box((0.40, 0.18, 0.12), (0.44, -1.19, 0.42), "Armor", bevel=0.015)
for i in range(3):
    body.box((0.30, 0.10, 0.035), (0.78, -1.19, 0.13 + i * 0.045), "Steel", bevel=0.0, rot=(0.0, 0.0, 0.06 * i))
for x, y in ((1.30, 1.30), (1.30, -0.72)):
    body.cylinder(0.018, 0.84, (x, y, 0.52), "GunMetal", sides=6, bevel=0.0)
    body.box((0.10, 0.16, 0.05), (x, y, 0.95), "GlowWarm", bevel=0.0)

kit.export("factory", [body])
