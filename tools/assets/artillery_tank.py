"""Artillery Tank: modeled on the Leopard 2A6 (simulation radius 0.75 tiles).

Long low hull on seven road wheels, linked tracks, heavy front skirts, arrowhead turret armor and a smoothbore gun.
Widths are slightly exaggerated so the silhouette reads from the RTS camera.
"""

import math
import sys
from pathlib import Path

from mathutils.geometry import convex_hull_2d

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

SIDES = (-1, 1)
TRACK_Y, TRACK_WIDTH = 0.385, 0.180
WHEEL_X = [-0.48 + 0.16 * i for i in range(7)]
WHEEL_Z, WHEEL_RADIUS = 0.112, 0.086
LINKS = 54


def track_path():
    """Evenly spaced `(x, z, angle)` of every link around the sprocket, idler and road wheels."""
    wheels = [(0.655, 0.215, 0.085), (-0.655, 0.215, 0.085), (0.50, WHEEL_Z, 0.094), (-0.50, WHEEL_Z, 0.094)]
    steps = [2.0 * math.pi * i / 32 for i in range(32)]
    points = [(x + r * math.cos(a), z + r * math.sin(a)) for x, z, r in wheels for a in steps]
    loop = [points[i] for i in convex_hull_2d(points)]
    edges = list(zip(loop, loop[1:] + loop[:1]))
    spacing = sum(math.dist(a, b) for a, b in edges) / LINKS
    placed, travelled, target = [], 0.0, 0.0
    for a, b in edges:
        length = math.dist(a, b)
        while target < travelled + length and len(placed) < LINKS:
            f = (target - travelled) / length
            angle = -math.atan2(b[1] - a[1], b[0] - a[0])
            placed.append((a[0] + (b[0] - a[0]) * f, a[1] + (b[1] - a[1]) * f, angle))
            target += spacing
        travelled += length
    return placed, spacing


kit.reset_scene()

# ---------------------------------------------------------------- hull
hull = kit.Part("hull")
hull.profile([(-0.75, 0.20), (-0.77, 0.45), (0.27, 0.468), (0.80, 0.335), (0.74, 0.23), (0.58, 0.12), (-0.66, 0.12)],
             0.56, (0.0, 0.0, 0.0), "Armor", bevel=0.012)
hull.profile([(-0.75, 0.345), (-0.75, 0.448), (0.27, 0.466), (0.70, 0.358), (0.70, 0.335)],
             0.95, (0.0, 0.0, 0.0), "Armor", bevel=0.010)

links, spacing = track_path()
for s in SIDES:
    y = s * TRACK_Y
    for x, z, angle in links:
        hull.box((spacing * 0.86, TRACK_WIDTH, 0.020), (x, y, z), "Rubber", bevel=0.0, rot=(0.0, angle, 0.0))
        hull.box((spacing * 0.30, TRACK_WIDTH * 0.84, 0.030), (x, y, z), "HullDark", bevel=0.0, rot=(0.0, angle, 0.0))
    for x in WHEEL_X:
        hull.cylinder(WHEEL_RADIUS, 0.150, (x, y, WHEEL_Z), "Rubber", sides=16, axis="Y", bevel=0.0)
        hull.cylinder(WHEEL_RADIUS * 0.74, 0.158, (x, y, WHEEL_Z), "Armor", sides=16, axis="Y", bevel=0.0)
        hull.cylinder(WHEEL_RADIUS * 0.50, 0.162, (x, y, WHEEL_Z), "HullDark", sides=12, axis="Y", bevel=0.0)
        hull.cylinder(WHEEL_RADIUS * 0.26, 0.176, (x, y, WHEEL_Z), "Armor", sides=8, axis="Y", bevel=0.0)
    for x, sides in ((-0.655, 10), (0.655, 14)):  # toothed drive sprocket at the rear, idler at the front
        hull.cylinder(0.074, 0.156, (x, y, 0.215), "Steel", sides=sides, axis="Y", bevel=0.0)
        hull.cylinder(0.030, 0.172, (x, y, 0.215), "Armor", sides=8, axis="Y", bevel=0.0)

    # Side skirts: thick composite modules over the front wheels, thin panels behind
    for i in range(3):
        hull.box((0.168, 0.046, 0.190), (0.585 - i * 0.176, s * 0.486, 0.315), "Armor", bevel=0.010)
        hull.box((0.100, 0.008, 0.012), (0.585 - i * 0.176, s * 0.511, 0.372), "HullDark", bevel=0.0)
    for i in range(5):
        x = 0.060 - i * 0.172
        hull.profile([(x - 0.081, 0.408), (x + 0.081, 0.408), (x + 0.081, 0.262), (x + 0.050, 0.232),
                      (x - 0.050, 0.232), (x - 0.081, 0.262)], 0.018, (0.0, s * 0.482, 0.0), "Armor", bevel=0.0)
        hull.box((0.020, 0.012, 0.024), (x, s * 0.493, 0.392), "HullDark", bevel=0.0)
    hull.box((0.120, 0.180, 0.014), (0.745, y, 0.322), "Rubber", bevel=0.0, rot=(0.0, 0.42, 0.0))
    hull.box((0.014, 0.180, 0.110), (-0.770, y, 0.325), "Rubber", bevel=0.0)

    # Light clusters, mirrors, tow hooks and tow cables
    hull.box((0.036, 0.074, 0.040), (0.690, s * 0.345, 0.386), "HullDark", bevel=0.006)
    hull.cylinder(0.014, 0.010, (0.711, s * 0.328, 0.388), "GlowWarm", sides=10, axis="X", bevel=0.0)
    hull.box((0.010, 0.022, 0.018), (0.709, s * 0.362, 0.386), "Hazard", bevel=0.0)
    hull.box((0.050, 0.022, 0.034), (0.775, s * 0.200, 0.285), "Steel", bevel=0.005)
    hull.cylinder(0.008, 0.560, (0.020, s * 0.440, 0.468), "GunMetal", sides=6, axis="X", bevel=0.0)

    # Cooling fans on the engine deck
    fan = (-0.590, s * 0.190)
    hull.cylinder(0.122, 0.018, (*fan, 0.458), "Armor", sides=20, bevel=0.004)
    hull.cylinder(0.104, 0.004, (*fan, 0.469), "Bore", sides=20, bevel=0.0)
    for i in range(6):
        a = math.pi * i / 6
        hull.box((0.206, 0.007, 0.006), (*fan, 0.473), "Steel", bevel=0.0, rot=(0.0, 0.0, a))
    hull.cylinder(0.026, 0.012, (*fan, 0.474), "Armor", sides=10, bevel=0.0)

    # Rear exhaust louvers, lights and stowage
    hull.box((0.012, 0.210, 0.090), (-0.772, s * 0.165, 0.372), "Bore", bevel=0.0)
    for i in range(5):
        hull.box((0.022, 0.216, 0.007), (-0.776, s * 0.165, 0.336 + i * 0.018), "Armor", bevel=0.0, rot=(0.0, 0.5, 0.0))
    hull.box((0.012, 0.030, 0.018), (-0.774, s * 0.300, 0.405), "Hazard", bevel=0.0)
    hull.box((0.200, 0.080, 0.040), (-0.300, s * 0.420, 0.468), "Armor", bevel=0.008)

# Engine deck panels and intake grille
hull.box((0.170, 0.100, 0.010), (-0.590, 0.0, 0.458), "HullDark", bevel=0.0)
for i in range(7):
    hull.box((0.010, 0.100, 0.012), (-0.662 + i * 0.024, 0.0, 0.462), "Armor", bevel=0.0)
# Driver's hatch with periscopes, and spare track links across the nose
hull.box((0.150, 0.150, 0.018), (0.285, -0.170, 0.468), "Armor", bevel=0.006, rot=(0.0, 0.10, 0.0))
for i in (-1, 0, 1):
    hull.box((0.016, 0.034, 0.018), (0.362, -0.170 + i * 0.044, 0.456), "GunMetal", bevel=0.0, rot=(0.0, 0.0, i * -0.3))
for i in range(6):
    hull.box((0.056, 0.056, 0.020), (0.655, -0.165 + i * 0.066, 0.380), "HullDark", bevel=0.004, rot=(0.0, 0.245, 0.0))
hull.box((0.200, 0.300, 0.012), (0.480, 0.110, 0.416), "Team", bevel=0.003, rot=(0.0, 0.245, 0.0))

# ---------------------------------------------------------------- turret
turret = kit.Part("turret", pivot=(-0.06, 0.0, 0.47), parent=hull)
turret.cylinder(0.255, 0.040, (-0.06, 0.0, 0.478), "HullDark", sides=24, bevel=0.0)
turret.solid([(x, s * y, z) for s in SIDES for x, y, z in (
    (0.20, 0.27, 0.500), (0.16, 0.25, 0.690), (-0.30, 0.30, 0.500), (-0.30, 0.27, 0.706),
    (-0.58, 0.27, 0.545), (-0.58, 0.25, 0.700))], "Armor", bevel=0.010)
for s in SIDES:
    # Arrowhead applique armor: a knife edge at mid height, swept back from the gun
    turret.solid([(0.455, s * 0.095, 0.588), (0.225, s * 0.335, 0.592), (0.150, s * 0.095, 0.704),
                  (0.040, s * 0.335, 0.696), (0.200, s * 0.095, 0.502), (0.060, s * 0.335, 0.508),
                  (0.040, s * 0.260, 0.700)], "Team", bevel=0.006)
    turret.solid([(x, s * y, z) for x, y, z in (
        (0.030, 0.265, 0.512), (0.030, 0.337, 0.518), (0.030, 0.337, 0.686), (0.030, 0.265, 0.700),
        (-0.240, 0.265, 0.512), (-0.240, 0.345, 0.530), (-0.240, 0.345, 0.676), (-0.240, 0.265, 0.704))],
        "Armor", bevel=0.007)
    # Bustle stowage boxes and smoke grenade launchers
    turret.box((0.250, 0.050, 0.110), (-0.440, s * 0.300, 0.620), "Armor", bevel=0.008)
    turret.box((0.010, 0.054, 0.020), (-0.440, s * 0.300, 0.650), "HullDark", bevel=0.0)
    for row in range(2):
        for i in range(4):
            turret.cylinder(0.014, 0.062, (-0.268 - i * 0.036, s * 0.348, 0.632 + row * 0.036), "GunMetal", sides=8,
                            axis="Y", bevel=0.0)
    # Antennas
    turret.cylinder(0.012, 0.030, (-0.530, s * 0.205, 0.718), "GunMetal", sides=8, bevel=0.0)
    turret.cylinder(0.0045, 0.430, (-0.530, s * 0.205, 0.940), "GunMetal", sides=5, bevel=0.0)

# Rear basket: bar frame holding rolled tarps and a crate
for z in (0.560, 0.610, 0.660):
    turret.box((0.008, 0.500, 0.008), (-0.700, 0.0, z), "GunMetal", bevel=0.0)
    for s in SIDES:
        turret.box((0.120, 0.008, 0.008), (-0.640, s * 0.246, z), "GunMetal", bevel=0.0)
for i in range(6):
    turret.box((0.008, 0.008, 0.108), (-0.700, -0.246 + i * 0.0984, 0.610), "GunMetal", bevel=0.0)
turret.box((0.112, 0.500, 0.008), (-0.640, 0.0, 0.556), "HullDark", bevel=0.0)
turret.cylinder(0.040, 0.250, (-0.640, 0.105, 0.605), "Fatigues", sides=10, axis="Y", bevel=0.006)
turret.box((0.085, 0.150, 0.075), (-0.640, -0.145, 0.600), "Leather", bevel=0.007)

# Roof: team panel, commander's cupola and panoramic sight, gunner's sight, loader's hatch and machine gun
turret.box((0.150, 0.400, 0.010), (-0.460, 0.0, 0.709), "Team", bevel=0.003)
turret.cylinder(0.082, 0.026, (-0.160, -0.140, 0.712), "Armor", sides=18, bevel=0.004)
turret.cylinder(0.060, 0.016, (-0.160, -0.140, 0.732), "HullDark", sides=16, bevel=0.004)
for i in range(7):
    a = math.radians(-105 + i * 35)
    turret.box((0.014, 0.026, 0.018), (-0.160 + math.cos(a) * 0.079, -0.140 + math.sin(a) * 0.079, 0.730),
               "GunMetal", bevel=0.0, rot=(0.0, 0.0, a))
turret.cylinder(0.034, 0.060, (-0.020, -0.120, 0.725), "Armor", sides=12, bevel=0.004)
turret.box((0.062, 0.062, 0.052), (-0.020, -0.120, 0.778), "Armor", bevel=0.008)
turret.box((0.006, 0.040, 0.028), (0.012, -0.120, 0.780), "GlowCool", bevel=0.0)
turret.box((0.120, 0.090, 0.050), (0.085, -0.215, 0.712), "Armor", bevel=0.008)
turret.box((0.006, 0.064, 0.028), (0.146, -0.215, 0.716), "GlowCool", bevel=0.0)
turret.cylinder(0.076, 0.024, (-0.180, 0.130, 0.712), "Armor", sides=18, bevel=0.004)
turret.cylinder(0.056, 0.014, (-0.180, 0.130, 0.729), "HullDark", sides=16, bevel=0.004)
turret.cylinder(0.010, 0.060, (-0.090, 0.150, 0.740), "GunMetal", sides=6, bevel=0.0)
turret.box((0.120, 0.024, 0.030), (-0.080, 0.150, 0.778), "GunMetal", bevel=0.004)
turret.box((0.044, 0.036, 0.032), (-0.080, 0.180, 0.772), "Fatigues", bevel=0.004)
turret.muzzle(0.0075, 0.0045, 0.150, (0.052, 0.150, 0.780), "GunMetal", sides=8)

# ---------------------------------------------------------------- gun
barrel = kit.Part("barrel", pivot=(0.16, 0.0, 0.595), parent=turret)
barrel.box((0.200, 0.160, 0.150), (0.225, 0.0, 0.597), "Armor", bevel=0.016, taper=(0.9, 0.9))
barrel.cylinder(0.056, 0.060, (0.350, 0.0, 0.597), "HullDark", sides=16, axis="X", bevel=0.004)
barrel.cylinder(0.039, 0.300, (0.520, 0.0, 0.597), "Armor", sides=14, axis="X", bevel=0.0)
barrel.cylinder(0.053, 0.190, (0.745, 0.0, 0.597), "Armor", sides=16, axis="X", bevel=0.012)
barrel.cylinder(0.035, 0.440, (1.055, 0.0, 0.597), "Armor", sides=14, axis="X", bevel=0.0)
for x in (0.460, 0.560, 0.930, 1.060, 1.190):  # thermal sleeve clamps
    barrel.cylinder(0.042, 0.012, (x, 0.0, 0.597), "HullDark", sides=14, axis="X", bevel=0.0)
barrel.muzzle(0.036, 0.024, 0.120, (1.330, 0.0, 0.597), "GunMetal", sides=16)
barrel.box((0.036, 0.020, 0.020), (1.350, 0.0, 0.637), "GunMetal", bevel=0.003)

kit.export("artillery_tank", [hull, turret, barrel])
