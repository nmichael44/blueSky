"""Refinery: capped geyser with a wellhead tower, two storage tanks, pipes and a flare on a 3x3-tile pad."""
import math
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

SIDES = (-1, 1)
PAD_TOP = 0.10
WELL_X, WELL_Y = -0.10, 0.10  # center of the wellhead
GRATING_RADIUS, GRATING_SPACING = 0.70, 0.19
LEG_COUNT, LEG_FOOT_RADIUS, LEG_KNEE_RADIUS = 6, 0.74, 0.46
CAGE_BAR_COUNT, CAGE_RADIUS = 7, 0.35
TANK_X, TANK_YS, TANK_RADIUS, TANK_HEIGHT = 0.98, (0.62, -0.24), 0.36, 0.80
PIPE_X, PIPE_HIGH, PIPE_LOW, FLANGE_RADIUS = 0.62, 0.70, 0.20, 0.080  # where the main turns down, and its heights
PUMP_X, PUMP_Y = -0.72, -0.92
FLARE_X, FLARE_Y, FLARE_WIRE_RADIUS = 0.18, -1.06, 0.36
BOLLARD_COUNT, BOLLARD_RADIUS = 4, 1.46


def around(x, y, radius, angle):
    """Point at `angle` on the circle of `radius` around (x, y)."""
    return x + math.cos(angle) * radius, y + math.sin(angle) * radius


kit.reset_scene()
body = kit.Part("body")

# Pad with an open well in the middle, where the geyser glows through a grating
body.cylinder(1.62, 0.10, (0.0, 0.0, 0.05), "Concrete", top=1.56, sides=8, bevel=0.03, turn=math.pi / 8)
body.cylinder(0.84, 0.10, (WELL_X, WELL_Y, 0.14), "HullDark", top=0.78, sides=16, bevel=0.015)
body.cylinder(0.68, 0.02, (WELL_X, WELL_Y, 0.195), "GasGlow", sides=16, bevel=0.0)
for i in range(-3, 4):
    offset = i * GRATING_SPACING
    half = math.sqrt(GRATING_RADIUS ** 2 - offset ** 2)
    body.box((0.035, half * 2, 0.035), (WELL_X + offset, WELL_Y, 0.22), "GunMetal", bevel=0.0)

# Wellhead: a banded dome on six legs, with a glowing gas chamber under it
for i in range(LEG_COUNT):
    a = math.tau * (i + 0.5) / LEG_COUNT
    foot = (*around(WELL_X, WELL_Y, LEG_FOOT_RADIUS, a), 0.16)
    knee = (*around(WELL_X, WELL_Y, LEG_KNEE_RADIUS, a), 0.66)
    body.strut(foot, knee, 0.050, "Armor", sides=6)
    body.box((0.17, 0.17, 0.07), foot, "HullDark", bevel=0.012, rot=(0.0, 0.0, a))
body.cylinder(0.34, 0.36, (WELL_X, WELL_Y, 0.40), "GasGlow", top=0.30, sides=14, bevel=0.0)
for i in range(CAGE_BAR_COUNT):
    x, y = around(WELL_X, WELL_Y, CAGE_RADIUS, math.tau * i / CAGE_BAR_COUNT)
    body.strut((x, y, 0.20), (x, y, 0.62), 0.022, "GunMetal", sides=4)
body.cylinder(0.52, 0.16, (WELL_X, WELL_Y, 0.68), "Armor", sides=16, bevel=0.02)
body.cylinder(0.535, 0.07, (WELL_X, WELL_Y, 0.69), "Team", sides=16, bevel=0.0)
body.cylinder(0.50, 0.20, (WELL_X, WELL_Y, 0.86), "Armor", top=0.26, sides=16, bevel=0.02)
body.cylinder(0.20, 0.34, (WELL_X, WELL_Y, 1.10), "Steel", top=0.17, sides=12, bevel=0.012)
body.cylinder(0.215, 0.06, (WELL_X, WELL_Y, 1.08), "Hazard", sides=12, bevel=0.0)
body.cylinder(0.13, 0.02, (WELL_X, WELL_Y, 1.275), "GasGlow", sides=12, bevel=0.0)


def tank(x, y, radius, height):
    """Upright storage tank with a domed lid, team band, sight glass and ladder."""
    top = PAD_TOP + height
    ladder_y = y - radius - 0.03
    body.cylinder(radius + 0.04, 0.07, (x, y, 0.13), "HullDark", sides=18, bevel=0.010)
    body.cylinder(radius, height, (x, y, PAD_TOP + height / 2), "Hull", sides=18, bevel=0.0)
    body.cylinder(radius, 0.11, (x, y, top + 0.055), "Hull", top=radius * 0.55, sides=18, bevel=0.0)
    body.cylinder(radius * 0.30, 0.07, (x, y, top + 0.13), "HullDark", sides=10, bevel=0.0)
    body.cylinder(radius + 0.012, 0.13, (x, y, PAD_TOP + height * 0.72), "Team", sides=18, bevel=0.0)
    for z in (0.32, 0.94):
        body.cylinder(radius + 0.014, 0.022, (x, y, PAD_TOP + height * z), "GunMetal", sides=18, bevel=0.0)
    body.box((0.030, 0.055, height * 0.42), (x + radius, y, PAD_TOP + height * 0.40), "GasGlow", bevel=0.0)
    for s in SIDES:
        rail_x = x + s * 0.05
        body.strut((rail_x, ladder_y, 0.12), (rail_x, ladder_y, top), 0.009, "GunMetal", 4)
    for i in range(6):
        z = 0.20 + i * (height - 0.12) / 6
        body.box((0.10, 0.012, 0.012), (x, ladder_y, z), "GunMetal", bevel=0.0)


for tank_y in TANK_YS:
    tank(TANK_X, tank_y, TANK_RADIUS, TANK_HEIGHT)
body.strut(*((TANK_X, tank_y, 1.03) for tank_y in TANK_YS), 0.030, "Steel", sides=8)

# Insulated main from the wellhead to the tanks, with flanges
elbow = (PIPE_X, WELL_Y, PIPE_HIGH)
fork = (PIPE_X, WELL_Y, PIPE_LOW)
for start, end in (((0.30, WELL_Y, PIPE_HIGH), elbow), (elbow, fork),
                   (fork, (0.80, 0.42, PIPE_LOW)), (fork, (0.80, -0.08, PIPE_LOW))):
    body.strut(start, end, 0.055, "Steel", sides=8)
body.cylinder(FLANGE_RADIUS, 0.05, (0.47, WELL_Y, PIPE_HIGH), "Hazard", sides=10, axis="X", bevel=0.0)
body.cylinder(FLANGE_RADIUS, 0.10, elbow, "GunMetal", sides=10, bevel=0.0)
body.cylinder(FLANGE_RADIUS, 0.04, (PIPE_X, WELL_Y, 0.40), "GunMetal", sides=10, bevel=0.0)

# Pump house in the south-west corner
body.box((0.66, 0.50, 0.44), (PUMP_X, PUMP_Y, 0.32), "Armor", bevel=0.022, taper=(0.94, 0.92))
body.box((0.70, 0.54, 0.05), (PUMP_X, PUMP_Y, 0.56), "HullDark", bevel=0.010)
body.box((0.46, 0.32, 0.02), (PUMP_X, PUMP_Y, 0.592), "Team", bevel=0.004)
for i in range(3):
    body.box((0.13, 0.012, 0.09), (-0.92 + i * 0.20, -1.162, 0.40), "GlowWarm", bevel=0.0)
body.strut((-0.60, -0.68, 0.34), (-0.42, -0.36, 0.34), 0.045, "Steel", sides=8)

# Flare stack with guy wires
body.cylinder(0.060, 1.22, (FLARE_X, FLARE_Y, 0.71), "Steel", top=0.042, sides=10, bevel=0.0)
body.cylinder(0.085, 0.05, (FLARE_X, FLARE_Y, 0.13), "HullDark", sides=10, bevel=0.0)
for z in (0.72, 0.98):
    body.cylinder(0.058, 0.09, (FLARE_X, FLARE_Y, z), "Hazard", sides=10, bevel=0.0)
body.cylinder(0.070, 0.08, (FLARE_X, FLARE_Y, 1.35), "GunMetal", top=0.085, sides=10, bevel=0.0)
body.cylinder(0.055, 0.03, (FLARE_X, FLARE_Y, 1.40), "GasGlow", sides=10, bevel=0.0)
for a in (0.4, 2.5, 4.6):
    body.strut((FLARE_X, FLARE_Y, 1.02), (*around(FLARE_X, FLARE_Y, FLARE_WIRE_RADIUS, a), 0.10), 0.006,
               "GunMetal", 4)

# Valve wheels, drums and corner bollards
for x, y in ((-0.98, 0.98), (-1.16, 0.74)):
    body.cylinder(0.085, 0.26, (x, y, 0.23), "Hazard" if x > -1.0 else "Fatigues", sides=12, bevel=0.0)
    body.cylinder(0.089, 0.018, (x, y, 0.23), "HullDark", sides=12, bevel=0.0)
for i in range(BOLLARD_COUNT):
    x, y = around(0.0, 0.0, BOLLARD_RADIUS, math.tau * (i + 0.5) / BOLLARD_COUNT)
    body.cylinder(0.034, 0.22, (x, y, 0.20), "Hazard", sides=8, bevel=0.0)
    body.cylinder(0.036, 0.03, (x, y, 0.32), "GlowWarm", sides=8, bevel=0.0)

kit.export("refinery", [body])
