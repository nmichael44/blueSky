"""Refinery: capped geyser with a wellhead tower, two storage tanks, pipes and a flare on a 3x3-tile pad."""
import math
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

SIDES = (-1, 1)

kit.reset_scene()
body = kit.Part("body")

# Pad with an open well in the middle, where the geyser glows through a grating
body.cylinder(1.62, 0.10, (0.0, 0.0, 0.05), "Concrete", top=1.56, sides=8, bevel=0.03, turn=math.pi / 8)
body.cylinder(0.84, 0.10, (-0.10, 0.10, 0.14), "HullDark", top=0.78, sides=16, bevel=0.015)
body.cylinder(0.68, 0.02, (-0.10, 0.10, 0.195), "GasGlow", sides=16, bevel=0.0)
for i in range(-3, 4):
    half = math.sqrt(0.70 ** 2 - (i * 0.19) ** 2)
    body.box((0.035, half * 2, 0.035), (-0.10 + i * 0.19, 0.10, 0.22), "GunMetal", bevel=0.0)

# Wellhead: a banded dome on six legs, with a glowing gas chamber under it
for i in range(6):
    a = math.tau * i / 6 + math.pi / 6
    foot = (-0.10 + math.cos(a) * 0.74, 0.10 + math.sin(a) * 0.74, 0.16)
    knee = (-0.10 + math.cos(a) * 0.46, 0.10 + math.sin(a) * 0.46, 0.66)
    body.strut(foot, knee, 0.050, "Armor", sides=6)
    body.box((0.17, 0.17, 0.07), foot, "HullDark", bevel=0.012, rot=(0.0, 0.0, a))
body.cylinder(0.34, 0.36, (-0.10, 0.10, 0.40), "GasGlow", top=0.30, sides=14, bevel=0.0)
for i in range(7):
    a = math.tau * i / 7
    x, y = -0.10 + math.cos(a) * 0.35, 0.10 + math.sin(a) * 0.35
    body.strut((x, y, 0.20), (x, y, 0.62), 0.022, "GunMetal", sides=4)
body.cylinder(0.52, 0.16, (-0.10, 0.10, 0.68), "Armor", sides=16, bevel=0.02)
body.cylinder(0.535, 0.07, (-0.10, 0.10, 0.69), "Team", sides=16, bevel=0.0)
body.cylinder(0.50, 0.20, (-0.10, 0.10, 0.86), "Armor", top=0.26, sides=16, bevel=0.02)
body.cylinder(0.20, 0.34, (-0.10, 0.10, 1.10), "Steel", top=0.17, sides=12, bevel=0.012)
body.cylinder(0.215, 0.06, (-0.10, 0.10, 1.08), "Hazard", sides=12, bevel=0.0)
body.cylinder(0.13, 0.02, (-0.10, 0.10, 1.275), "GasGlow", sides=12, bevel=0.0)


def tank(x, y, radius, height):
    """Upright storage tank with a domed lid, team band, sight glass and ladder."""
    top = 0.10 + height
    body.cylinder(radius + 0.04, 0.07, (x, y, 0.13), "HullDark", sides=18, bevel=0.010)
    body.cylinder(radius, height, (x, y, 0.10 + height / 2), "Hull", sides=18, bevel=0.0)
    body.cylinder(radius, 0.11, (x, y, top + 0.055), "Hull", top=radius * 0.55, sides=18, bevel=0.0)
    body.cylinder(radius * 0.30, 0.07, (x, y, top + 0.13), "HullDark", sides=10, bevel=0.0)
    body.cylinder(radius + 0.012, 0.13, (x, y, 0.10 + height * 0.72), "Team", sides=18, bevel=0.0)
    for z in (0.32, 0.94):
        body.cylinder(radius + 0.014, 0.022, (x, y, 0.10 + height * z), "GunMetal", sides=18, bevel=0.0)
    body.box((0.030, 0.055, height * 0.42), (x + radius, y, 0.10 + height * 0.40), "GasGlow", bevel=0.0)
    for s in SIDES:
        body.strut((x + s * 0.05, y - radius - 0.03, 0.12), (x + s * 0.05, y - radius - 0.03, top), 0.009, "GunMetal", 4)
    for i in range(6):
        z = 0.20 + i * (height - 0.12) / 6
        body.box((0.10, 0.012, 0.012), (x, y - radius - 0.03, z), "GunMetal", bevel=0.0)


tank(0.98, 0.62, 0.36, 0.80)
tank(0.98, -0.24, 0.36, 0.80)
body.strut((0.98, 0.62, 1.03), (0.98, -0.24, 1.03), 0.030, "Steel", sides=8)

# Insulated main from the wellhead to the tanks, with flanges
for a, b in (((0.30, 0.10, 0.70), (0.62, 0.10, 0.70)), ((0.62, 0.10, 0.70), (0.62, 0.10, 0.20)),
             ((0.62, 0.10, 0.20), (0.80, 0.42, 0.20)), ((0.62, 0.10, 0.20), (0.80, -0.08, 0.20))):
    body.strut(a, b, 0.055, "Steel", sides=8)
body.cylinder(0.080, 0.05, (0.47, 0.10, 0.70), "Hazard", sides=10, axis="X", bevel=0.0)
body.cylinder(0.080, 0.10, (0.62, 0.10, 0.70), "GunMetal", sides=10, bevel=0.0)
body.cylinder(0.080, 0.04, (0.62, 0.10, 0.40), "GunMetal", sides=10, bevel=0.0)

# Pump house in the south-west corner
body.box((0.66, 0.50, 0.44), (-0.72, -0.92, 0.32), "Armor", bevel=0.022, taper=(0.94, 0.92))
body.box((0.70, 0.54, 0.05), (-0.72, -0.92, 0.56), "HullDark", bevel=0.010)
body.box((0.46, 0.32, 0.02), (-0.72, -0.92, 0.592), "Team", bevel=0.004)
for i in range(3):
    body.box((0.13, 0.012, 0.09), (-0.92 + i * 0.20, -1.162, 0.40), "GlowWarm", bevel=0.0)
body.strut((-0.60, -0.68, 0.34), (-0.42, -0.36, 0.34), 0.045, "Steel", sides=8)

# Flare stack with guy wires
body.cylinder(0.060, 1.22, (0.18, -1.06, 0.71), "Steel", top=0.042, sides=10, bevel=0.0)
body.cylinder(0.085, 0.05, (0.18, -1.06, 0.13), "HullDark", sides=10, bevel=0.0)
for z in (0.72, 0.98):
    body.cylinder(0.058, 0.09, (0.18, -1.06, z), "Hazard", sides=10, bevel=0.0)
body.cylinder(0.070, 0.08, (0.18, -1.06, 1.35), "GunMetal", top=0.085, sides=10, bevel=0.0)
body.cylinder(0.055, 0.03, (0.18, -1.06, 1.40), "GasGlow", sides=10, bevel=0.0)
for a in (0.4, 2.5, 4.6):
    body.strut((0.18, -1.06, 1.02), (0.18 + math.cos(a) * 0.36, -1.06 + math.sin(a) * 0.36, 0.10), 0.006, "GunMetal", 4)

# Valve wheels, drums and corner bollards
for x, y in ((-0.98, 0.98), (-1.16, 0.74)):
    body.cylinder(0.085, 0.26, (x, y, 0.23), "Hazard" if x > -1.0 else "Fatigues", sides=12, bevel=0.0)
    body.cylinder(0.089, 0.018, (x, y, 0.23), "HullDark", sides=12, bevel=0.0)
for i in range(4):
    a = math.pi / 4 + i * math.pi / 2
    x, y = math.cos(a) * 1.46, math.sin(a) * 1.46
    body.cylinder(0.034, 0.22, (x, y, 0.20), "Hazard", sides=8, bevel=0.0)
    body.cylinder(0.036, 0.03, (x, y, 0.32), "GlowWarm", sides=8, bevel=0.0)

kit.export("refinery", [body])
