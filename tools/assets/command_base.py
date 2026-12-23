"""Command Base: hardened 4x4-tile field headquarters with a vehicle bay, command deck, mast and search radar."""

import math
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

SIDES = (-1, 1)
FRONT, LEFT, REAR, RIGHT = 0, 1, 2, 3  # wall index, in quarter turns from +X

# Bunker: center x, half sizes at the foot, foot height, roof height and how far the walls lean in
CENTER_X, HALF_X, HALF_Y, FOOT, ROOF, LEAN = -0.22, 1.42, 1.28, 0.12, 0.98, 0.17
TILT = math.atan2(LEAN, ROOF - FOOT)

kit.reset_scene()
body = kit.Part("body")


def block(x0, x1, half_y, z0, z1, lean, mat, y=0.0, bevel=0.03):
    """Block with walls leaning in by `lean` toward its top."""
    body.solid([(x, y + s * (half_y - inset), z) for s in SIDES for inset, z in ((0.0, z0), (lean, z1))
                for x in (x0 + inset, x1 - inset)], mat, bevel=bevel)


def on_wall(wall, along, z, width, height, depth, mat, bevel=0.0):
    """Plate `depth` thick lying on a sloped bunker wall."""
    turn = wall * math.pi / 2
    out = (HALF_X if wall in (FRONT, REAR) else HALF_Y) - LEAN * (z - FOOT) / (ROOF - FOOT) + depth * 0.4
    x = CENTER_X + math.cos(turn) * out - math.sin(turn) * along
    y = math.sin(turn) * out + math.cos(turn) * along
    body.box((depth, width, height), (x, y, z), mat, bevel=bevel, rot=(0.0, -TILT, turn))


# ---------------------------------------------------------------- foundation
body.box((3.90, 3.90, 0.12), (0.0, 0.0, 0.06), "Concrete", bevel=0.03)
for i in (-1.17, -0.39, 0.39, 1.17):  # expansion joints
    body.box((0.014, 3.84, 0.004), (i, 0.0, 0.121), "HullDark", bevel=0.0)
    body.box((3.84, 0.014, 0.004), (0.0, i, 0.121), "HullDark", bevel=0.0)

# ---------------------------------------------------------------- bunker
block(CENTER_X - HALF_X, CENTER_X + HALF_X, HALF_Y, FOOT, ROOF, LEAN, "Armor", bevel=0.04)
for wall, count, half in ((LEFT, 5, HALF_X), (RIGHT, 5, HALF_X), (REAR, 4, HALF_Y)):
    step = (half * 2 - 0.36) / count
    for i in range(count):  # bolted armor plates with a dark gap between them
        along = (i - (count - 1) / 2) * step
        on_wall(wall, along, 0.42, step - 0.035, 0.46, 0.05, "Armor", bevel=0.010)
        for s in SIDES:
            on_wall(wall, along + s * (step / 2 - 0.05), 0.60, 0.022, 0.022, 0.075, "HullDark")
    on_wall(wall, 0.0, 0.755, half * 2 - 0.42, 0.100, 0.035, "Team")
    on_wall(wall, 0.0, 0.185, half * 2 - 0.10, 0.090, 0.070, "HullDark", bevel=0.010)
for along in (-0.85, 0.85):  # louvered intakes at the rear
    on_wall(REAR, along, 0.42, 0.36, 0.30, 0.075, "Bore")
    for i in range(6):
        on_wall(REAR, along, 0.31 + i * 0.044, 0.37, 0.014, 0.100, "Armor")
for s in SIDES:  # rear access ladder
    on_wall(REAR, s * 0.10, 0.58, 0.018, 0.86, 0.130, "GunMetal")
for i in range(9):
    on_wall(REAR, 0.0, 0.20 + i * 0.092, 0.20, 0.014, 0.130, "GunMetal")

# Roof slab and parapet
roof_x, roof_y = HALF_X - LEAN, HALF_Y - LEAN
body.box((roof_x * 2 - 0.10, roof_y * 2 - 0.10, 0.02), (CENTER_X, 0.0, ROOF + 0.005), "Pad", bevel=0.0)
for s in SIDES:
    body.box((roof_x * 2 + 0.06, 0.09, 0.13), (CENTER_X, s * roof_y, ROOF + 0.035), "Armor", bevel=0.015)
    body.box((0.09, roof_y * 2 + 0.06, 0.13), (CENTER_X + s * roof_x, 0.0, ROOF + 0.035), "Armor", bevel=0.015)

# ---------------------------------------------------------------- vehicle bay
block(1.00, 1.74, 0.70, FOOT, 0.90, 0.05, "Armor", bevel=0.03)
body.box((0.06, 0.98, 0.60), (1.710, 0.0, 0.42), "Bore", bevel=0.0)
for i in range(6):  # segmented blast door
    body.box((0.05, 0.92, 0.084), (1.730, 0.0, 0.175 + i * 0.094), "Steel", bevel=0.008)
for s in SIDES:
    body.box((0.10, 0.07, 0.68), (1.735, s * 0.510, 0.46), "HullDark", bevel=0.012)
    for i in range(4):
        body.box((0.012, 0.072, 0.055), (1.788, s * 0.510, 0.20 + i * 0.13), "Hazard", bevel=0.0)
    body.box((0.05, 0.10, 0.045), (1.745, s * 0.280, 0.815), "GunMetal", bevel=0.006)
    body.box((0.012, 0.08, 0.028), (1.772, s * 0.280, 0.812), "GlowWarm", bevel=0.0)
    for i in range(5):  # guide stripes on the apron
        body.box((0.030, 0.060, 0.004), (1.790 + i * 0.034, s * 0.530, 0.123), "Hazard", bevel=0.0)
body.box((0.12, 1.12, 0.07), (1.735, 0.0, 0.765), "HullDark", bevel=0.012)
body.box((0.50, 1.10, 0.025), (1.395, 0.0, 0.908), "Team", bevel=0.006)

# ---------------------------------------------------------------- command deck
DECK_X, DECK_Y = -0.62, 0.34
block(DECK_X - 0.62, DECK_X + 0.62, 0.60, 0.98, 1.36, 0.04, "Armor", y=DECK_Y, bevel=0.025)
# Observation windows lean outward under the roof overhang
body.box((1.12, 1.08, 0.20), (DECK_X, DECK_Y, 1.44), "Glass", bevel=0.0, taper=(1.09, 1.09))
for s in SIDES:
    for i in range(6):
        t = -0.50 + i * 0.20
        body.strut((DECK_X + t * 1.10, DECK_Y + s * 0.545, 1.34), (DECK_X + t * 1.20, DECK_Y + s * 0.592, 1.54),
                   0.016, "Armor", sides=4)
        body.strut((DECK_X + s * 0.565, DECK_Y + t * 1.06, 1.34), (DECK_X + s * 0.613, DECK_Y + t * 1.16, 1.54),
                   0.016, "Armor", sides=4)
for y in (-0.23, 0.0, 0.45):  # a few lit consoles behind the front glass
    body.box((0.010, 0.13, 0.075), (DECK_X + 0.592, DECK_Y + y, 1.43), "GlowCool", bevel=0.0, rot=(0.0, 0.24, 0.0))
for x in (-0.23, 0.23):
    body.box((0.13, 0.010, 0.075), (DECK_X + x, DECK_Y - 0.572, 1.43), "GlowCool", bevel=0.0, rot=(0.24, 0.0, 0.0))
body.box((1.40, 1.36, 0.09), (DECK_X, DECK_Y, 1.585), "Armor", bevel=0.025)
body.box((0.66, 1.06, 0.020), (DECK_X + 0.24, DECK_Y, 1.636), "Team", bevel=0.005)
body.box((0.26, 0.34, 0.12), (DECK_X - 0.40, DECK_Y - 0.36, 1.685), "HullDark", bevel=0.015)
for i in range(5):
    body.box((0.27, 0.018, 0.012), (DECK_X - 0.40, DECK_Y - 0.48 + i * 0.06, 1.750), "Armor", bevel=0.0)

# Lattice mast with crossbars, whip antennas and a warning light
MAST_X, MAST_Y, MAST_FOOT, MAST_TOP = DECK_X - 0.42, DECK_Y + 0.40, 1.63, 2.72
LEVELS = 6


def mast_point(corner, level):
    f = level / LEVELS
    half = 0.105 * (1.0 - f) + 0.032 * f
    sx, sy = ((1, 1), (-1, 1), (-1, -1), (1, -1))[corner % 4]
    return MAST_X + sx * half, MAST_Y + sy * half, MAST_FOOT + (MAST_TOP - MAST_FOOT) * f


for corner in range(4):
    body.strut(mast_point(corner, 0), mast_point(corner, LEVELS), 0.012, "Steel")
    for level in range(LEVELS):
        body.strut(mast_point(corner, level), mast_point(corner + 1, level + 1), 0.007, "Steel", sides=4)
body.box((0.028, 0.56, 0.022), (MAST_X, MAST_Y, 2.42), "Steel", bevel=0.0)
for y in (-0.26, -0.13, 0.13, 0.26):
    body.strut((MAST_X, MAST_Y + y, 2.32), (MAST_X, MAST_Y + y, 2.62), 0.008, "GunMetal")
for z, turn in ((2.12, 0.6), (2.24, 3.4)):  # microwave drums
    x, y = MAST_X + math.cos(turn) * 0.13, MAST_Y + math.sin(turn) * 0.13
    body.strut((MAST_X, MAST_Y, z), (x + math.cos(turn) * 0.05, y + math.sin(turn) * 0.05, z), 0.075, "Concrete", sides=12)
body.strut((MAST_X, MAST_Y, MAST_TOP), (MAST_X, MAST_Y, 3.05), 0.009, "GunMetal")
body.cylinder(0.026, 0.05, (MAST_X, MAST_Y, 2.745), "GlowWarm", sides=8, bevel=0.0)

# ---------------------------------------------------------------- roof equipment
for x in (-1.10, -0.62):  # air handlers with fans
    body.box((0.40, 0.40, 0.20), (x, -0.76, 1.10), "Concrete", bevel=0.015)
    body.cylinder(0.155, 0.020, (x, -0.76, 1.206), "HullDark", sides=18, bevel=0.0)
    body.cylinder(0.140, 0.006, (x, -0.76, 1.219), "Bore", sides=18, bevel=0.0)
    for i in range(4):
        body.box((0.27, 0.014, 0.008), (x, -0.76, 1.226), "Steel", bevel=0.0, rot=(0.0, 0.0, math.pi * i / 4))
    body.cylinder(0.035, 0.014, (x, -0.76, 1.230), "Steel", sides=8, bevel=0.0)
    body.box((0.32, 0.012, 0.10), (x, -0.965, 1.10), "HullDark", bevel=0.0)
body.box((0.10, 0.12, 0.10), (-0.86, -0.76, 1.06), "Steel", bevel=0.0)
for y in (0.34, 0.52, 0.70):  # exhaust stacks
    body.cylinder(0.055, 0.34, (0.32, y, 1.14), "Steel", sides=12, bevel=0.0)
    body.cylinder(0.066, 0.035, (0.32, y, 1.32), "GunMetal", sides=12, bevel=0.0)
    body.cylinder(0.046, 0.006, (0.32, y, 1.340), "Bore", sides=12, bevel=0.0)
body.box((0.24, 0.24, 0.05), (0.72, 0.78, 1.02), "HullDark", bevel=0.010)  # roof hatch
body.strut((0.64, 0.78, 1.055), (0.80, 0.78, 1.055), 0.010, "Hazard")
for x in (0.10, 0.22):  # cable conduit from the radar to the command deck
    body.strut((x, -0.46, 1.00), (x, 0.20, 1.00), 0.016, "GunMetal")
body.box((0.44, 0.44, 0.08), (0.46, -0.52, 1.03), "Concrete", bevel=0.012)
body.cylinder(0.150, 0.20, (0.46, -0.52, 1.15), "Armor", top=0.110, sides=12, bevel=0.010)

# ---------------------------------------------------------------- yard
# Diesel generators along the right side
for x in (-0.98, -0.12):
    body.box((0.70, 0.34, 0.06), (x, -1.62, 0.15), "HullDark", bevel=0.0)
    body.box((0.66, 0.32, 0.32), (x, -1.62, 0.34), "Armor", bevel=0.015)
    body.box((0.24, 0.012, 0.20), (x - 0.17, -1.782, 0.34), "Bore", bevel=0.0)
    for i in range(5):
        body.box((0.25, 0.022, 0.012), (x - 0.17, -1.784, 0.26 + i * 0.040), "Steel", bevel=0.0)
    body.box((0.16, 0.012, 0.16), (x + 0.16, -1.782, 0.36), "HullDark", bevel=0.0)
    body.box((0.030, 0.014, 0.018), (x + 0.12, -1.788, 0.40), "GlowCool", bevel=0.0)
    body.cylinder(0.028, 0.16, (x + 0.22, -1.62, 0.57), "GunMetal", sides=8, bevel=0.0)
    body.box((0.22, 0.20, 0.012), (x - 0.14, -1.62, 0.504), "HullDark", bevel=0.0)
# Fuel tanks on cradles along the left side
for y in (1.46, 1.76):
    body.cylinder(0.130, 1.10, (-0.66, y, 0.30), "Concrete", sides=16, axis="X", bevel=0.030)
    for x in (-1.02, -0.66, -0.30):
        body.cylinder(0.136, 0.025, (x, y, 0.30), "Steel", sides=16, axis="X", bevel=0.0)
    for x in (-1.02, -0.30):
        body.box((0.07, 0.22, 0.10), (x, y, 0.17), "HullDark", bevel=0.0)
    body.cylinder(0.035, 0.05, (-0.50, y, 0.44), "Hazard", sides=8, bevel=0.0)
body.strut((-0.10, 1.46, 0.26), (-0.10, 1.76, 0.26), 0.018, "Steel")
# Supply crates and drums
for x, y, z, size, turn in ((0.28, 1.62, 0.22, 0.20, 0.1), (0.52, 1.58, 0.22, 0.20, -0.2), (0.38, 1.61, 0.42, 0.18, 0.5)):
    body.box((size, size, size * 0.96), (x, y, z), "Fatigues", bevel=0.010, rot=(0.0, 0.0, turn))
    body.box((size * 1.02, size * 0.16, size * 0.98), (x, y, z), "HullDark", bevel=0.0, rot=(0.0, 0.0, turn))
for x, y in ((0.46, -1.56), (0.60, -1.66), (0.46, -1.72)):
    body.cylinder(0.062, 0.18, (x, y, 0.21), "Armor", sides=12, bevel=0.0)
    body.cylinder(0.066, 0.012, (x, y, 0.21), "HullDark", sides=12, bevel=0.0)
# Earth-filled blast barriers guarding the front corners
for s in SIDES:
    for x, y in ((1.76, 1.76), (1.76, 1.47), (1.76, 1.18), (1.47, 1.76), (1.18, 1.76)):
        body.box((0.27, 0.27, 0.34), (x, s * y, 0.29), "Sand", bevel=0.012)
        body.box((0.21, 0.21, 0.02), (x, s * y, 0.462), "RockLight", bevel=0.0)
        for cx in SIDES:
            for cy in SIDES:
                body.box((0.012, 0.012, 0.36), (x + cx * 0.136, s * y + cy * 0.136, 0.30), "GunMetal", bevel=0.0)
        for z in (0.22, 0.34):
            body.box((0.278, 0.278, 0.008), (x, s * y, z), "GunMetal", bevel=0.0)
# Floodlight poles
for x, y, turn in ((1.40, 1.40, math.pi / 4), (1.40, -1.40, -math.pi / 4), (-1.80, 1.80, math.pi * 3 / 4),
                   (-1.80, -1.80, -math.pi * 3 / 4)):
    body.cylinder(0.018, 1.06, (x, y, 0.65), "GunMetal", sides=6, bevel=0.0)
    body.box((0.06, 0.24, 0.09), (x, y, 1.20), "HullDark", bevel=0.010, rot=(0.0, 0.35, turn))
    lamp = (x + math.cos(turn) * 0.034, y + math.sin(turn) * 0.034, 1.188)
    body.box((0.010, 0.20, 0.060), lamp, "GlowWarm", bevel=0.0, rot=(0.0, 0.35, turn))

# ---------------------------------------------------------------- search radar, spins about its pivot
RX, RY = 0.46, -0.52
radar = kit.Part("radar", pivot=(RX, RY, 1.25), parent=body)
radar.cylinder(0.085, 0.08, (RX, RY, 1.29), "HullDark", sides=12, bevel=0.0)
radar.box((0.20, 0.16, 0.14), (RX - 0.02, RY, 1.39), "Armor", bevel=0.015)


def reflector_x(y):
    return RX + 0.04 + 0.34 * y * y


for i in range(-7, 8):  # curved slatted reflector, concave toward +X
    y = i * 0.072
    radar.box((0.012, 0.050, 0.36), (reflector_x(y), RY + y, 1.64), "Concrete", bevel=0.0,
              rot=(0.0, 0.0, -math.atan(0.68 * y)))
for z in (1.47, 1.64, 1.81):
    for i in range(-7, 7):
        a, b = i * 0.072, (i + 1) * 0.072
        radar.strut((reflector_x(a) - 0.016, RY + a, z), (reflector_x(b) - 0.016, RY + b, z), 0.012, "Steel", sides=4)
for s in SIDES:
    radar.strut((RX - 0.08, RY + s * 0.05, 1.44), (reflector_x(0.30) - 0.02, RY + s * 0.30, 1.80), 0.014, "Steel")
    radar.strut((RX + 0.06, RY + s * 0.05, 1.42), (RX + 0.42, RY, 1.58), 0.011, "Steel")
radar.box((0.07, 0.11, 0.08), (RX + 0.42, RY, 1.60), "HullDark", bevel=0.010)
radar.box((0.030, 0.34, 0.030), (reflector_x(0.0) + 0.004, RY, 1.835), "Team", bevel=0.0)

kit.export("command_base", [body, radar])
