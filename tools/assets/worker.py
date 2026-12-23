"""Worker: compact tracked engineering loader with a cab, front grapple and rear cargo tray (radius 1/3 tile)."""
import math
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

SIDES = (-1, 1)

kit.reset_scene()
body = kit.Part("body")
body.box((0.50, 0.26, 0.12), (-0.02, 0.0, 0.17), "Armor", bevel=0.02)
for s in SIDES:
    y = s * 0.185
    body.profile([(-0.31, 0.10), (-0.25, 0.02), (0.21, 0.02), (0.28, 0.10), (0.22, 0.19), (-0.26, 0.19)],
                 0.10, (0.0, y, 0.0), "Rubber", bevel=0.012)
    for x in (-0.20, -0.07, 0.06, 0.18):
        body.cylinder(0.052, 0.112, (x, y, 0.085), "Armor", sides=12, axis="Y", bevel=0.0)
        body.cylinder(0.020, 0.122, (x, y, 0.085), "HullDark", sides=8, axis="Y", bevel=0.0)
    for i in range(9):  # track cleats
        body.box((0.022, 0.104, 0.012), (-0.22 + i * 0.053, y, 0.194), "HullDark", bevel=0.0)
    body.box((0.46, 0.11, 0.014), (-0.02, y, 0.214), "Armor", bevel=0.004)
# Cab with wrap-around glass and a team roof
body.box((0.19, 0.21, 0.09), (0.09, 0.0, 0.27), "Armor", bevel=0.012)
body.box((0.17, 0.19, 0.11), (0.09, 0.0, 0.365), "Glass", bevel=0.008, taper=(0.88, 0.90))
for sx in SIDES:
    for s in SIDES:
        body.strut((0.09 + sx * 0.084, s * 0.094, 0.31), (0.09 + sx * 0.075, s * 0.085, 0.42), 0.009, "Armor", sides=4)
body.box((0.20, 0.215, 0.028), (0.09, 0.0, 0.43), "Team", bevel=0.008)
body.cylinder(0.018, 0.028, (0.05, 0.07, 0.457), "Hazard", sides=8, bevel=0.0)
for s in SIDES:
    body.box((0.012, 0.036, 0.024), (0.194, s * 0.075, 0.43), "GlowWarm", bevel=0.0)
# Cargo tray, engine cover and exhaust
body.box((0.23, 0.25, 0.018), (-0.15, 0.0, 0.245), "HullDark", bevel=0.0)
for s in SIDES:
    body.box((0.23, 0.016, 0.065), (-0.15, s * 0.125, 0.275), "Team", bevel=0.004)
body.box((0.016, 0.25, 0.065), (-0.262, 0.0, 0.275), "Armor", bevel=0.004)
body.cylinder(0.014, 0.15, (-0.018, 0.095, 0.315), "GunMetal", sides=8, bevel=0.0)
# Loader arms and two-finger grapple
for s in SIDES:
    body.strut((0.13, s * 0.115, 0.235), (0.27, s * 0.095, 0.215), 0.020, "Hazard", sides=6)
    body.strut((0.27, s * 0.095, 0.215), (0.335, s * 0.075, 0.125), 0.017, "Hazard", sides=6)
    body.strut((0.10, s * 0.115, 0.17), (0.25, s * 0.098, 0.19), 0.010, "Steel", sides=6)
    body.solid([(0.325, s * 0.02, 0.15), (0.325, s * 0.12, 0.15), (0.40, s * 0.03, 0.06), (0.40, s * 0.11, 0.06),
                (0.325, s * 0.02, 0.10), (0.325, s * 0.12, 0.10)], "Steel", bevel=0.004)
body.cylinder(0.016, 0.24, (0.33, 0.0, 0.135), "GunMetal", sides=8, axis="Y", bevel=0.0)

kit.export("worker", [body])
