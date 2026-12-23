"""Scout: twin-fan reconnaissance aircraft (radius 2/5 tile). The game adds the flight altitude."""
import math
import random
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

SIDES = (-1, 1)

kit.reset_scene()
body = kit.Part("body")
# Faceted fuselage with a glazed nose
body.solid([(x, s * y, z) for s in SIDES for x, y, z in (
    (0.40, 0.025, 0.115), (0.24, 0.075, 0.075), (0.22, 0.070, 0.165), (-0.12, 0.095, 0.070), (-0.12, 0.080, 0.205),
    (-0.30, 0.045, 0.110), (-0.30, 0.035, 0.185))], "Armor", bevel=0.008)
body.solid([(x, s * y, z) for s in SIDES for x, y, z in (
    (0.30, 0.020, 0.150), (0.20, 0.058, 0.165), (0.10, 0.050, 0.225), (-0.02, 0.055, 0.205))], "Glass", bevel=0.004)
body.box((0.17, 0.10, 0.012), (-0.13, 0.0, 0.210), "Team", bevel=0.003)
# Ducted lift fans on stub wings
for s in SIDES:
    body.solid([(x, s * y, z) for x, y, z in (
        (0.10, 0.07, 0.125), (-0.12, 0.07, 0.125), (0.06, 0.18, 0.135), (-0.09, 0.18, 0.135),
        (0.10, 0.07, 0.160), (-0.12, 0.07, 0.160), (0.06, 0.18, 0.155), (-0.09, 0.18, 0.155))], "Armor", bevel=0.0)
    fan = (-0.015, s * 0.285)
    body.lathe([(0.118, -0.030), (0.132, 0.0), (0.122, 0.034), (0.104, 0.030), (0.104, -0.026)],
               (*fan, 0.145), "Team", random.Random(1), sides=20, tube=True)
    body.cylinder(0.104, 0.004, (*fan, 0.128), "Bore", sides=20, bevel=0.0)
    for i in range(5):
        body.box((0.20, 0.016, 0.005), (*fan, 0.150), "Steel", bevel=0.0, rot=(0.10, 0.0, math.pi * i / 5))
    body.cylinder(0.024, 0.040, (*fan, 0.150), "HullDark", sides=10, bevel=0.0)
    body.box((0.030, 0.012, 0.014), (-0.015, s * 0.422, 0.145), "GlowWarm", bevel=0.0)
    # Tail fins and skids
    body.solid([(-0.24, s * 0.030, 0.175), (-0.34, s * 0.030, 0.175), (-0.33, s * 0.120, 0.275), (-0.385, s * 0.120, 0.275),
                (-0.24, s * 0.040, 0.165), (-0.34, s * 0.040, 0.165)], "Armor", bevel=0.0)
    body.strut((-0.14, s * 0.085, 0.012), (0.17, s * 0.085, 0.012), 0.008, "GunMetal")
    for x in (-0.08, 0.10):
        body.strut((x, s * 0.050, 0.085), (x, s * 0.085, 0.012), 0.006, "GunMetal")
# Sensor ball and engine glow
body.cylinder(0.032, 0.036, (0.235, 0.0, 0.062), "GunMetal", sides=10, bevel=0.006)
body.box((0.006, 0.026, 0.018), (0.268, 0.0, 0.060), "GlowCool", bevel=0.0)
body.cylinder(0.026, 0.020, (-0.305, 0.0, 0.148), "GlowCool", sides=10, axis="X", bevel=0.0)
body.strut((-0.18, 0.0, 0.21), (-0.22, 0.0, 0.31), 0.004, "GunMetal")

kit.export("scout", [body])
