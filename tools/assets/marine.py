"""Marine: a human soldier in fatigues, body armor and an open-faced helmet (simulation radius 0.375 tiles).

The body follows human proportions (about 7 heads tall) in a braced, knees-bent stance with the rifle at low ready.
It is a static pose: walking needs a skeleton, which can be generated from the same joint positions.
"""

import math
import sys
from pathlib import Path

from mathutils import Matrix

sys.path.insert(0, str(Path(__file__).resolve().parent))
import kit

kit.reset_scene()

# Joints: +X forward, +Y left
HIP = {1: (0.0, 0.052, 0.50), -1: (-0.005, -0.052, 0.50)}
KNEE = {1: (0.105, 0.085, 0.292), -1: (0.015, -0.090, 0.275)}
ANKLE = {1: (0.050, 0.095, 0.070), -1: (-0.115, -0.110, 0.070)}
TOE = {1: (0.140, 0.112, 0.024), -1: (-0.035, -0.145, 0.024)}
SHOULDER = {1: (0.045, 0.128, 0.762), -1: (0.005, -0.130, 0.757)}
ELBOW = {1: (0.150, 0.105, 0.618), -1: (0.000, -0.198, 0.612)}
HAND = {1: (0.306, -0.046, 0.682), -1: (0.146, -0.092, 0.655)}
HEAD = (0.062, 0.0, 0.880)

fatigues = kit.Organic("fatigues", "Fatigues", voxel=0.008, smooth=5, triangles=1700)
fatigues.ellipsoid((-0.005, 0.0, 0.515), (0.066, 0.086, 0.060))
fatigues.ellipsoid((0.005, 0.0, 0.590), (0.054, 0.072, 0.070))
fatigues.ellipsoid((0.020, 0.0, 0.700), (0.074, 0.116, 0.094))
fatigues.limb((0.025, -0.095, 0.768, 0.040), (0.028, 0.0, 0.795, 0.042), (0.025, 0.095, 0.768, 0.040))
for s in (1, -1):
    fatigues.limb((*HIP[s], 0.066), (*KNEE[s], 0.047))
    calf = tuple(k * 0.68 + a * 0.32 for k, a in zip(KNEE[s], ANKLE[s]))
    fatigues.limb((*KNEE[s], 0.045), (calf[0] - 0.012, calf[1], calf[2], 0.049), (*ANKLE[s], 0.038))
    fatigues.limb((*SHOULDER[s], 0.047), (*ELBOW[s], 0.037))
    wrist = tuple(e * 0.2 + h * 0.8 for e, h in zip(ELBOW[s], HAND[s]))
    fatigues.limb((*ELBOW[s], 0.037), (*wrist, 0.028))

skin = kit.Organic("face", "Skin", fatigues, voxel=0.005, smooth=3, triangles=700)
hx, hy, hz = HEAD
skin.limb((0.030, 0.0, 0.790, 0.036), (0.050, 0.0, 0.850, 0.034))
skin.ellipsoid((hx - 0.004, hy, hz + 0.012), (0.056, 0.046, 0.056))
skin.ellipsoid((hx + 0.018, hy, hz - 0.024), (0.036, 0.034, 0.036))
skin.ellipsoid((hx + 0.040, hy, hz - 0.046), (0.013, 0.016, 0.011))
skin.limb((hx + 0.050, hy, hz + 0.006, 0.0065), (hx + 0.060, hy, hz - 0.013, 0.0095))
for s in (1, -1):
    skin.ellipsoid((hx + 0.004, s * 0.047, hz - 0.006), (0.011, 0.007, 0.016))

# Eyes and brows under the helmet rim
eyes = kit.Organic("eyes", "Leather", fatigues, voxel=0.0025, smooth=1, triangles=120)
for s in (1, -1):
    eyes.ellipsoid((hx + 0.0475, s * 0.0175, hz + 0.001), (0.006, 0.0075, 0.0042))

helmet = kit.Organic("helmet", "Team", fatigues, voxel=0.006, smooth=3, triangles=500)
helmet.ellipsoid((hx - 0.010, 0.0, hz + 0.038), (0.076, 0.066, 0.054))
helmet.ellipsoid((hx - 0.034, 0.0, hz + 0.008), (0.052, 0.062, 0.052))
helmet.limb((hx + 0.040, -0.034, hz + 0.026, 0.009), (hx + 0.058, 0.0, hz + 0.029, 0.009),
            (hx + 0.040, 0.034, hz + 0.026, 0.009))
strap = kit.Organic("straps", "Leather", fatigues, voxel=0.004, smooth=1, triangles=400)
strap.limb((hx + 0.008, 0.050, hz + 0.010, 0.005), (hx + 0.022, 0.034, hz - 0.044, 0.005),
           (hx + 0.022, -0.034, hz - 0.044, 0.005), (hx + 0.008, -0.050, hz + 0.010, 0.005))
strap.limb((hx + 0.012, 0.064, hz + 0.044, 0.009), (hx + 0.052, 0.040, hz + 0.050, 0.013),
           (hx + 0.052, -0.040, hz + 0.050, 0.013), (hx + 0.012, -0.064, hz + 0.044, 0.009))  # goggles on the helmet
for s in (1, -1):  # gloves
    x, y, z = HAND[s]
    strap.ellipsoid((x - 0.006, y, z - 0.004), (0.036, 0.030, 0.030))

vest = kit.Organic("vest", "Team", fatigues, voxel=0.008, smooth=5, triangles=700)
vest.ellipsoid((0.022, 0.0, 0.690), (0.092, 0.122, 0.092))
vest.ellipsoid((0.012, 0.0, 0.620), (0.080, 0.102, 0.066))
for s in (1, -1):
    vest.limb((-0.050, s * 0.062, 0.770, 0.022), (0.022, s * 0.062, 0.819, 0.022), (0.085, s * 0.058, 0.755, 0.022))

armor = kit.Organic("armor", "Hull", fatigues, voxel=0.007, smooth=4, triangles=1100)
for s in (1, -1):
    x, y, z = SHOULDER[s]
    # Shoulder plate hugging the upper arm
    armor.ellipsoid((x, y + s * 0.022, z + 0.006), (0.060, 0.036, 0.056), (s * -0.55, 0.0, 0.0))
    x, y, z = KNEE[s]
    armor.ellipsoid((x + 0.018, y, z), (0.036, 0.042, 0.046))
    ax, ay, az = ANKLE[s]
    armor.limb((x * 0.80 + ax * 0.20 + 0.012, y * 0.8 + ay * 0.2, z * 0.80 + az * 0.20, 0.044),
               (x * 0.25 + ax * 0.75 + 0.010, y * 0.25 + ay * 0.75, z * 0.25 + az * 0.75, 0.038))

boots = kit.Organic("boots", "Leather", fatigues, voxel=0.007, smooth=2, triangles=600)
for s in (1, -1):
    ax, ay, az = ANKLE[s]
    tx, ty, tz = TOE[s]
    boots.limb((ax, ay, az + 0.045, 0.043), (ax - 0.004, ay, 0.042, 0.041))
    boots.limb((ax - 0.012, ay, 0.036, 0.036), (tx, ty, tz + 0.009, 0.033))

gear = kit.Part("gear", parent=fatigues)
gear.box((0.075, 0.150, 0.170), (-0.104, 0.0, 0.700), "Leather", bevel=0.022, taper=(0.85, 0.9))
gear.cylinder(0.026, 0.150, (-0.104, 0.0, 0.800), "Fatigues", sides=12, axis="Y", bevel=0.008)
for y in (-0.052, 0.0, 0.052):  # magazine pouches
    gear.box((0.030, 0.040, 0.052), (0.092, y, 0.612), "Leather", bevel=0.009)
for s in (1, -1):
    gear.box((0.050, 0.030, 0.055), (0.0, s * 0.106, 0.520), "Leather", bevel=0.010)

# Rifle, modeled along +X from its grip and then turned across the chest
GRIP = (0.155, -0.088, 0.700)
rifle = kit.Part("rifle", pivot=GRIP, parent=fatigues)


def at(x, y, z):
    return (GRIP[0] + x, GRIP[1] + y, GRIP[2] + z)


rifle.box((0.190, 0.030, 0.034), at(0.035, 0.0, 0.012), "GunMetal", bevel=0.005)
rifle.box((0.130, 0.026, 0.028), at(0.015, 0.0, -0.014), "GunMetal", bevel=0.004)
rifle.box((0.045, 0.032, 0.012), at(0.045, 0.0, 0.014), "Steel", bevel=0.002)  # ejection port
rifle.box((0.024, 0.022, 0.058), at(-0.014, 0.0, -0.050), "Rubber", bevel=0.005, rot=(0.0, 0.30, 0.0))
rifle.box((0.042, 0.006, 0.005), at(0.022, 0.0, -0.043), "GunMetal", bevel=0.0)
gx, gy, gz = GRIP
rifle.profile([(gx + 0.045, gz - 0.020), (gx + 0.082, gz - 0.020), (gx + 0.090, gz - 0.060), (gx + 0.108, gz - 0.100),
               (gx + 0.072, gz - 0.108), (gx + 0.054, gz - 0.062)], 0.020, (0.0, gy, 0.0), "Steel", bevel=0.003)
rifle.profile([(gx - 0.055, gz + 0.022), (gx - 0.055, gz - 0.012), (gx - 0.135, gz - 0.046), (gx - 0.155, gz - 0.046),
               (gx - 0.155, gz + 0.022)], 0.024, (0.0, gy, 0.0), "GunMetal", bevel=0.005)
# Vented handguard, rail, gas tube and barrel
rifle.box((0.150, 0.036, 0.040), at(0.203, 0.0, 0.006), "Rubber", bevel=0.007)
for i in range(4):
    rifle.box((0.018, 0.0375, 0.010), at(0.152 + i * 0.034, 0.0, 0.012), "Bore", bevel=0.0)
rifle.box((0.270, 0.014, 0.008), at(0.140, 0.0, 0.031), "GunMetal", bevel=0.0)
rifle.cylinder(0.006, 0.060, at(0.300, 0.0, 0.022), "GunMetal", sides=8, axis="X", bevel=0.0)
rifle.cylinder(0.0095, 0.120, at(0.325, 0.0, 0.004), "GunMetal", sides=10, axis="X", bevel=0.0)
rifle.box((0.012, 0.008, 0.036), at(0.330, 0.0, 0.024), "GunMetal", bevel=0.002, taper=(0.5, 1.0))
rifle.muzzle(0.0165, 0.0095, 0.056, at(0.405, 0.0, 0.004), "GunMetal")
for x in (0.388, 0.402):
    rifle.box((0.007, 0.0335, 0.010), at(x, 0.0, 0.004), "Bore", bevel=0.0)
# Scope
for x in (0.030, 0.075):
    rifle.box((0.010, 0.012, 0.020), at(x, 0.0, 0.042), "GunMetal", bevel=0.0)
rifle.cylinder(0.011, 0.090, at(0.050, 0.0, 0.058), "GunMetal", sides=10, axis="X", bevel=0.0)
rifle.cylinder(0.0155, 0.026, at(0.104, 0.0, 0.058), "GunMetal", sides=10, axis="X", bevel=0.002)
rifle.cylinder(0.012, 0.002, at(0.118, 0.0, 0.058), "GlowCool", sides=10, axis="X", bevel=0.0)
rifle.bm.transform(Matrix.Rotation(math.radians(14.0), 4, "Z"))
kit.export("marine", [fatigues, skin, eyes, helmet, strap, vest, armor, boots, gear, rifle])
