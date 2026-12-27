"""Map decoration: trees, plants, rocks, cliff pieces and landmarks (written for Blender 5.3.1).

Usage: blender --background --python doodads.py -- <output-dir> [name ...]

Materials whose name starts with "Leaf" sway in the wind and are lit as foliage. Their normals point away from the
middle of the plant instead of off each leaf, so a crown is shaded as one soft volume and not as confetti. Rock and
metal are neutral grey here: the game tints them per map theme, and lays snow on them on winter maps.
"""

import math
import random
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import bpy
from mathutils import Matrix, Vector

import kit

kit.PALETTE.update({
    "Bark": ((0.105, 0.070, 0.045), 0.0, 0.95, 0.0),
    "BarkPale": ((0.215, 0.170, 0.120), 0.0, 0.95, 0.0),
    "BarkChar": ((0.022, 0.019, 0.019), 0.0, 0.9, 0.0),
    "LeafDark": ((0.016, 0.050, 0.014), 0.0, 0.8, 0.0),
    "LeafMid": ((0.042, 0.125, 0.024), 0.0, 0.7, 0.0),
    "LeafLight": ((0.105, 0.225, 0.040), 0.0, 0.65, 0.0),
    "LeafPalm": ((0.062, 0.165, 0.030), 0.0, 0.55, 0.0),
    "LeafNeedleDark": ((0.012, 0.038, 0.024), 0.0, 0.85, 0.0),
    "LeafNeedle": ((0.026, 0.078, 0.042), 0.0, 0.8, 0.0),
    "LeafNeedleTip": ((0.060, 0.135, 0.066), 0.0, 0.75, 0.0),
    "LeafGrassDark": ((0.050, 0.105, 0.022), 0.0, 0.8, 0.0),
    "LeafGrass": ((0.115, 0.205, 0.042), 0.0, 0.75, 0.0),
    "LeafStraw": ((0.300, 0.240, 0.110), 0.0, 0.85, 0.0),
    "LeafPetalA": ((0.80, 0.62, 0.12), 0.0, 0.6, 0.0),
    "LeafPetalB": ((0.72, 0.66, 0.78), 0.0, 0.6, 0.0),
    "StoneDark": ((0.120, 0.120, 0.120), 0.0, 0.93, 0.0),
    "Stone": ((0.210, 0.210, 0.210), 0.0, 0.92, 0.0),
    "StoneLight": ((0.310, 0.310, 0.310), 0.0, 0.9, 0.0),
    "Plate": ((0.120, 0.126, 0.136), 0.45, 0.48, 0.0),
    "PlateDark": ((0.070, 0.075, 0.085), 0.5, 0.45, 0.0),
    "PlateEdge": ((0.215, 0.218, 0.220), 0.55, 0.40, 0.0),
    "Ice": ((0.300, 0.560, 0.720), 0.0, 0.14, 0.10),
    "IceDeep": ((0.090, 0.300, 0.480), 0.0, 0.12, 0.12),
    "Ember": ((1.0, 0.18, 0.02), 0.0, 0.5, 1.1),
    "Beacon": ((0.08, 0.55, 0.90), 0.0, 0.4, 1.3),
})

UP = Vector((0.0, 0.0, 1.0))


class Foliage:
    """Leaves as single bent quads with chosen normals, gathered into one mesh."""

    def __init__(self, name, center):
        self.name, self.center = name, Vector(center)
        self.verts, self.faces, self.normals, self.face_mats, self.mats = [], [], [], [], []

    def leaf(self, base, direction, side, length, width, mat, droop=0.0, lift=0.35):
        """A pointed leaf from `base` along `direction`; `droop` bends its tip down by that share of the length."""
        base, direction, side = Vector(base), Vector(direction).normalized(), Vector(side).normalized()
        belly = base + direction * length * 0.45 - UP * droop * length * 0.22
        tip = base + direction * length - UP * droop * length
        start = len(self.verts)
        self.verts += [base, belly - side * width * 0.5, tip, belly + side * width * 0.5]
        self.faces.append((start, start + 1, start + 2, start + 3))
        for p in self.verts[start:]:
            away = p - self.center
            soft = (away.normalized() if away.length > 1e-4 else UP) + UP * lift
            self.normals.append(soft.normalized())
        if mat not in self.mats:
            self.mats.append(mat)
        self.face_mats.append(self.mats.index(mat))

    def build(self):
        mesh = bpy.data.meshes.new(self.name)
        mesh.from_pydata([tuple(v) for v in self.verts], [], self.faces)
        for name in self.mats:
            mesh.materials.append(kit.material(name))
        mesh.polygons.foreach_set("material_index", self.face_mats)
        mesh.polygons.foreach_set("use_smooth", [True] * len(self.faces))
        mesh.update()
        mesh.normals_split_custom_set([tuple(self.normals[loop.vertex_index]) for loop in mesh.loops])
        obj = bpy.data.objects.new(self.name, mesh)
        bpy.context.scene.collection.objects.link(obj)
        return obj


def on_sphere(rng, low=-1.0):
    z, a = rng.uniform(low, 1.0), rng.uniform(0.0, math.tau)
    r = math.sqrt(max(0.0, 1.0 - z * z))
    return Vector((r * math.cos(a), r * math.sin(a), z))


def tangent(direction, rng):
    other = Vector((rng.uniform(-1, 1), rng.uniform(-1, 1), rng.uniform(-0.4, 0.4)))
    side = direction.cross(other)
    return side.normalized() if side.length > 1e-4 else Vector((1.0, 0.0, 0.0))


def limb(part, points, radii, mat, sides=6):
    """Tapered tube through `points`."""
    for (a, b), (ra, rb) in zip(zip(points, points[1:]), zip(radii, radii[1:])):
        a, b = Vector(a), Vector(b)
        prim = kit.bmesh.new()
        kit.bmesh.ops.create_cone(prim, cap_ends=True, cap_tris=False, segments=sides, radius1=ra, radius2=rb,
                                  depth=(b - a).length * 1.06)
        part._commit(prim, mat, 0.0, (a + b) / 2, (b - a).to_track_quat("Z", "Y").to_euler())


def clump(leaves, core, center, radius, count, rng, size, flat=0.8):
    """Ball of outward leaves around a dark core that hides the see-through middle."""
    center = Vector(center)
    core.rock(tuple(center), (radius * 0.70, radius * 0.70, radius * 0.70 * flat), rng, mat="LeafDark", rough=0.12,
              detail=1)
    for _ in range(count):
        out = on_sphere(rng, -0.55)
        spot = center + Vector((out.x, out.y, out.z * flat)) * radius * rng.uniform(0.62, 0.95)
        heading = (out + on_sphere(rng) * 0.75 + UP * 0.10).normalized()
        light = out.z * 0.62 + rng.uniform(-0.42, 0.42)
        mat = "LeafLight" if light > 0.36 else "LeafMid" if light > -0.22 else "LeafDark"
        length = size * rng.uniform(0.75, 1.25)
        leaves.leaf(spot, heading, tangent(heading, rng), length, length * rng.uniform(0.50, 0.66), mat,
                    droop=rng.uniform(0.1, 0.5))


def broadleaf(seed, height, spread, clumps):
    rng = random.Random(seed)
    wood, core = kit.Part("trunk"), kit.Part("core")
    lean = Vector((rng.uniform(-0.16, 0.16), rng.uniform(-0.16, 0.16), 0.0))
    fork = Vector((lean.x * 0.6, lean.y * 0.6, height * 0.46))
    limb(wood, [(0, 0, -0.15), (lean.x * 0.2, lean.y * 0.2, height * 0.22), fork], [0.135, 0.085, 0.066], "Bark", 7)
    for i in range(4):  # roots
        a = math.tau * i / 4 + rng.uniform(-0.4, 0.4)
        limb(wood, [(0, 0, 0.12), (math.cos(a) * 0.25, math.sin(a) * 0.25, -0.05)], [0.06, 0.022], "Bark", 4)
    leaves = Foliage("leaves", (lean.x, lean.y, height * 0.60))
    for i in range(clumps):
        a = math.tau * i / (clumps - 1) + rng.uniform(-0.35, 0.35)
        top = i == clumps - 1
        reach = 0.0 if top else spread * rng.uniform(0.62, 0.86)
        z = height * (0.86 if top else rng.uniform(0.56, 0.76))
        middle = Vector((lean.x + math.cos(a) * reach, lean.y + math.sin(a) * reach, z))
        limb(wood, [tuple(fork), tuple(fork.lerp(middle, 0.85))], [0.050, 0.020], "Bark", 5)
        clump(leaves, core, middle, spread * (0.60 if top else rng.uniform(0.44, 0.56)), 78, rng, 0.21)
    return [wood, core, leaves]


def palm(seed, height, bend):
    rng = random.Random(seed)
    wood = kit.Part("trunk")
    steps = 7
    path = [Vector((bend * (i / steps) ** 2, 0.0, -0.1 + (height + 0.1) * i / steps)) for i in range(steps + 1)]
    limb(wood, path, [0.105 - 0.052 * (i / steps) for i in range(steps + 1)], "BarkPale", 7)
    crown = path[-1]
    for i in range(3):
        a = math.tau * i / 3
        wood.rock(tuple(crown + Vector((math.cos(a) * 0.07, math.sin(a) * 0.07, -0.05))), (0.05, 0.05, 0.055), rng,
                  mat="Bark", detail=1)
    leaves = Foliage("leaves", tuple(crown - UP * 0.45))
    fronds = 13
    for i in range(fronds):
        a = math.tau * i / fronds * 1.0 + rng.uniform(-0.14, 0.14)
        inner = i % 3 == 0
        rise, reach = (0.78, 0.72) if inner else (rng.uniform(0.18, 0.42), rng.uniform(0.95, 1.15))
        out = Vector((math.cos(a), math.sin(a), 0.0))
        side = Vector((-out.y, out.x, 0.0))
        spine = []
        joints = 11
        for j in range(joints + 1):
            t = j / joints
            spine.append(crown + out * reach * t * (1.0 - 0.12 * t) + UP * (rise * t - (rise + 0.62) * t * t))
        for j in range(joints):
            here, along = spine[j], (spine[j + 1] - spine[j]).normalized()
            t = (j + 0.5) / joints
            length = 0.36 * math.sin(math.pi * min(1.0, 0.16 + t * 0.88)) + 0.05
            for s in (-1.0, 1.0):
                heading = (side * s + along * (0.55 + t * 0.9) - UP * 0.18).normalized()
                mat = "LeafLight" if rng.random() < 0.28 else "LeafPalm" if rng.random() < 0.72 else "LeafMid"
                leaves.leaf(here, heading, along, length, 0.085, mat, droop=0.42, lift=0.6)
        leaves.leaf(spine[-2], (spine[-1] - spine[-2]), side, 0.22, 0.07, "LeafPalm", droop=0.3)
    return [wood, leaves]


def pine(seed, height, radius, tiers):
    rng = random.Random(seed)
    wood = kit.Part("trunk")
    limb(wood, [(0, 0, -0.15), (0, 0, height * 0.55), (0, 0, height * 0.96)], [0.105, 0.060, 0.012], "Bark", 6)
    leaves = Foliage("leaves", (0.0, 0.0, height * 0.30))
    for tier in range(tiers):
        t = tier / (tiers - 1)
        z = height * (0.17 + 0.77 * t)
        reach = radius * (1.0 - t) ** 0.82 + 0.07
        branches = max(5, round(11 - 5 * t))
        turn = rng.uniform(0.0, math.tau)
        for b in range(branches):
            a = turn + math.tau * b / branches + rng.uniform(-0.16, 0.16)
            r = reach * rng.uniform(0.82, 1.14)
            out = Vector((math.cos(a), math.sin(a), 0.0))
            side = Vector((-out.y, out.x, 0.0))
            sag = 0.34 + 0.20 * (1.0 - t)
            sprays = max(2, round(5 * r / radius) + 1)
            for j in range(sprays):
                f = (j + 0.35) / sprays
                here = Vector((0.0, 0.0, z)) + out * r * f - UP * r * sag * f * f
                along = (out - UP * sag * 1.5 * f).normalized()
                size = r * 0.46 * (1.0 - 0.42 * f) + 0.05
                mat = "LeafNeedleDark" if f < 0.36 else "LeafNeedle" if f < 0.76 else "LeafNeedleTip"
                for s in (-1.0, 1.0):
                    heading = (side * s * 0.85 + along).normalized()
                    leaves.leaf(here, heading, along.cross(heading).cross(heading), size, size * 0.42, mat, droop=0.22,
                                lift=0.55)
                leaves.leaf(here, along, side, size * 1.05, size * 0.40, mat, droop=0.16, lift=0.55)
    leaves.leaf((0, 0, height * 0.90), UP, (1, 0, 0), height * 0.12, 0.05, "LeafNeedleTip")
    leaves.leaf((0, 0, height * 0.90), UP, (0, 1, 0), height * 0.12, 0.05, "LeafNeedleTip")
    return [wood, leaves]


def dead_tree(seed, height):
    rng = random.Random(seed)
    wood = kit.Part("trunk")

    def grow(start, heading, length, radius, depth):
        points, radii = [start], [radius]
        for i in range(3):
            heading = (heading + on_sphere(rng) * 0.26 + UP * 0.05).normalized()
            points.append(points[-1] + heading * length / 3)
            radii.append(radius * (1.0 - 0.22 * (i + 1)))
        limb(wood, points, radii, "BarkChar", 6 if depth > 1 else 4)
        if depth > 0:
            for _ in range(3 if depth > 1 else 2):
                turned = (heading + on_sphere(rng) * 0.95 + UP * 0.2).normalized()
                grow(points[rng.choice((2, 3))], turned, length * rng.uniform(0.46, 0.66), radii[-1] * 0.72, depth - 1)

    grow(Vector((0, 0, -0.12)), Vector((rng.uniform(-0.2, 0.2), 0.1, 1.0)).normalized(), height * 0.55, 0.12, 3)
    for i in range(5):
        a = math.tau * i / 5 + rng.uniform(-0.3, 0.3)
        limb(wood, [(0, 0, 0.10), (math.cos(a) * 0.28, math.sin(a) * 0.28, -0.05)], [0.055, 0.016], "BarkChar", 4)
    return [wood]


def bush(seed, radius, count):
    rng = random.Random(seed)
    core = kit.Part("core")
    leaves = Foliage("leaves", (0.0, 0.0, -0.05))
    for i in range(count):
        a = math.tau * i / count + rng.uniform(-0.5, 0.5)
        reach = radius * (0.0 if i == 0 else rng.uniform(0.42, 0.66))
        r = radius * rng.uniform(0.44, 0.62)
        clump(leaves, core, (math.cos(a) * reach, math.sin(a) * reach, r * 0.62), r, 46, rng, 0.17, flat=0.86)
    return [core, leaves]


def fern(seed, reach, fronds):
    rng = random.Random(seed)
    leaves = Foliage("leaves", (0.0, 0.0, -0.18))
    for i in range(fronds):
        a = math.tau * i / fronds + rng.uniform(-0.25, 0.25)
        out, side = Vector((math.cos(a), math.sin(a), 0.0)), Vector((-math.sin(a), math.cos(a), 0.0))
        r, rise = reach * rng.uniform(0.75, 1.1), rng.uniform(0.75, 1.05)
        joints = 7
        for j in range(joints):
            t = (j + 0.4) / joints
            here = out * r * t + UP * r * (rise * t - rise * 1.02 * t * t)
            size = r * 0.36 * math.sin(math.pi * (0.14 + 0.80 * t)) + 0.012
            mat = "LeafLight" if t > 0.62 else "LeafMid" if t > 0.25 else "LeafDark"
            for s in (-1.0, 1.0):
                leaves.leaf(here, side * s + out * 0.55, out, size, size * 0.46, mat, droop=0.25, lift=0.8)
    return [leaves]


def grass(seed, blades, reach, tall, mats):
    rng = random.Random(seed)
    leaves = Foliage("leaves", (0.0, 0.0, -0.6))
    for _ in range(blades):
        a, r = rng.uniform(0.0, math.tau), reach * math.sqrt(rng.random())
        base = Vector((math.cos(a) * r, math.sin(a) * r, -0.01))
        heading = (Vector((math.cos(a), math.sin(a), 0.0)) * rng.uniform(0.2, 0.8) + on_sphere(rng) * 0.2 + UP).normalized()
        length = tall * rng.uniform(0.6, 1.15)
        leaves.leaf(base, heading, tangent(heading, rng), length, 0.036, rng.choice(mats), droop=rng.uniform(0.05, 0.3),
                    lift=1.4)
    return leaves


def flowers(seed, petal):
    rng = random.Random(seed)
    leaves = grass(seed, 16, 0.24, 0.15, ("LeafGrassDark", "LeafGrass"))
    for _ in range(9):
        a, r = rng.uniform(0.0, math.tau), 0.26 * math.sqrt(rng.random())
        top = Vector((math.cos(a) * r, math.sin(a) * r, rng.uniform(0.10, 0.19)))
        for i in range(4):
            b = math.tau * i / 4 + a
            leaves.leaf(top, (math.cos(b), math.sin(b), 0.35), (-math.sin(b), math.cos(b), 0.0), 0.042, 0.038, petal,
                        lift=2.0)
    return [leaves]


def chunk(part, center, size, rng, mat, points=15, lean=0.0, bevel=0.018):
    """Chiselled block: the hull of random points in a box, so its faces are flat and its edges hard."""
    spin = Matrix.Rotation(rng.uniform(0.0, math.tau), 3, "Z") @ Matrix.Rotation(lean, 3, "X")
    corners = []
    for _ in range(points):
        p = on_sphere(rng)
        p = Vector(math.copysign(abs(c) ** 0.62, c) for c in p) * rng.uniform(0.88, 1.0)
        corners.append(tuple(Vector(center) + spin @ Vector((p.x * size[0], p.y * size[1], p.z * size[2]))))
    part.solid(corners, mat, bevel=bevel)


def stone(rng):
    return rng.choice(("StoneDark", "Stone", "Stone", "StoneLight"))


def boulder(seed, size, companions):
    rng = random.Random(seed)
    rock = kit.Part("rock")
    chunk(rock, (0, 0, size * 0.34), (size * 0.62, size * 0.50, size * 0.50), rng, "Stone", 20, rng.uniform(-0.3, 0.3))
    for i in range(companions):
        a = math.tau * i / companions + rng.uniform(-0.5, 0.5)
        s = size * rng.uniform(0.18, 0.36)
        chunk(rock, (math.cos(a) * size * 0.62, math.sin(a) * size * 0.56, s * 0.35), (s, s * 0.8, s * 0.7), rng,
              stone(rng), 12)
    return [rock]


def pebbles(seed):
    rng = random.Random(seed)
    rock = kit.Part("rock")
    for _ in range(9):
        a, r, s = rng.uniform(0.0, math.tau), 0.34 * math.sqrt(rng.random()), rng.uniform(0.025, 0.075)
        chunk(rock, (math.cos(a) * r, math.sin(a) * r, s * 0.25), (s, s * 0.8, s * 0.6), rng, stone(rng), 9, bevel=0.0)
    return [rock]


def cliff(seed, width, height, slabs):
    """Piece of broken cliff face: upright slabs of uneven height; +X points out of the cliff."""
    rng = random.Random(seed)
    rock = kit.Part("rock")
    for i in range(slabs):
        t = (i + 0.5) / slabs - 0.5
        h = height * rng.uniform(0.74, 1.04) * (1.0 - 0.45 * abs(t))
        w = width / slabs * rng.uniform(0.62, 0.85)
        chunk(rock, (rng.uniform(-0.06, 0.08), t * width, h * 0.46), (rng.uniform(0.20, 0.30), w, h * 0.56), rng,
              stone(rng), 18, rng.uniform(-0.10, 0.10), 0.022)
    for _ in range(slabs + 2):  # ledges and rubble in front
        s = rng.uniform(0.09, 0.20)
        spot = (rng.uniform(0.16, 0.34), rng.uniform(-0.5, 0.5) * width, rng.uniform(0.02, height * 0.26))
        chunk(rock, spot, (s, s * 1.2, s * 0.8), rng, stone(rng), 12)
    return [rock]


def columns(seed, radius, height, count):
    """Hexagonal basalt columns, tallest in the middle."""
    rng = random.Random(seed)
    rock = kit.Part("rock")
    pitch = 0.21
    cells = sorted(((q + r / 2) * pitch * 1.02, r * pitch * 0.883) for q in range(-5, 6) for r in range(-5, 6))
    cells = sorted(cells, key=lambda c: math.hypot(*c))[:count]
    for x, y in cells:
        d = math.hypot(x, y) / radius
        h = max(0.10, height * (1.0 - d * d * 0.8) * rng.uniform(0.70, 1.06))
        rock.cylinder(pitch * 0.565, h + 0.2, (x, y, h / 2 - 0.1), stone(rng), sides=6, bevel=0.014, turn=math.pi / 6)
    return [rock]


def spire(seed, height, count):
    rng = random.Random(seed)
    rock = kit.Part("rock")
    for i in range(count):
        a = math.tau * i / count + rng.uniform(-0.4, 0.4)
        reach = 0.0 if i == 0 else rng.uniform(0.20, 0.34)
        h = height * (1.0 if i == 0 else rng.uniform(0.34, 0.66))
        r = 0.27 if i == 0 else rng.uniform(0.13, 0.19)
        x, y = math.cos(a) * reach, math.sin(a) * reach
        tip = (x * 1.7 + rng.uniform(-0.08, 0.08), y * 1.7 + rng.uniform(-0.08, 0.08), h)
        points = [tip]
        for level, share in ((-0.15, 1.0), (h * 0.34, 0.80), (h * 0.66, 0.46)):
            f = max(0.0, level / h)
            for k in range(6):
                b = math.tau * k / 6 + rng.uniform(-0.3, 0.3)
                q = r * share * rng.uniform(0.82, 1.1)
                points.append((x + (tip[0] - x) * f + math.cos(b) * q, y + (tip[1] - y) * f + math.sin(b) * q, level))
        rock.solid(points, stone(rng), bevel=0.012)
    return [rock]


def shards(seed, mats, count, height, base):
    """Leaning crystals growing out of a little rubble."""
    rng = random.Random(seed)
    part = kit.Part("shards")
    for i in range(count):
        a = math.tau * i / count + rng.uniform(-0.4, 0.4)
        first = i == 0
        h, r = height * (1.0 if first else rng.uniform(0.35, 0.7)), 0.12 if first else rng.uniform(0.05, 0.09)
        reach, lean = (0.0, 0.06) if first else (rng.uniform(0.12, 0.26), rng.uniform(0.3, 0.75))
        x, y = math.cos(a) * reach, math.sin(a) * reach
        out = Vector((math.cos(a) * lean, math.sin(a) * lean, 1.0)).normalized()
        side = out.cross(Vector((0.3, 0.8, 0.1))).normalized()
        other = out.cross(side)
        points = [Vector((x, y, -0.05)) + out * h]
        for level, share in ((0.0, 0.8), (0.70, 1.0)):
            for k in range(5):
                b = math.tau * k / 5
                points.append(Vector((x, y, -0.05)) + out * h * level + (side * math.cos(b) + other * math.sin(b)) * r * share)
        part.solid([tuple(p) for p in points], rng.choice(mats), bevel=0.0)
    for _ in range(6):
        a, s = rng.uniform(0.0, math.tau), rng.uniform(0.06, 0.12)
        chunk(part, (math.cos(a) * 0.28, math.sin(a) * 0.28, s * 0.3), (s, s, s * 0.7), rng, base, 10, bevel=0.0)
    return [part]


def buttress():
    """Armored support standing against a base's outer wall; +X points out of the wall."""
    part = kit.Part("buttress")
    part.profile([(-0.35, -0.10), (0.34, -0.10), (0.34, 0.30), (0.17, 0.52), (0.17, 1.30), (0.06, 1.52), (-0.35, 1.52)],
                 0.46, (0, 0, 0), "Plate", bevel=0.03)
    part.box((0.20, 0.62, 0.30), (0.20, 0.0, 0.06), "PlateDark", bevel=0.03)
    part.box((0.44, 0.58, 0.10), (-0.10, 0.0, 1.49), "PlateEdge", bevel=0.025)
    for y in (-0.27, 0.27):
        part.box((0.34, 0.07, 1.30), (-0.05, y, 0.66), "PlateDark", bevel=0.02)
    part.box((0.03, 0.20, 0.44), (0.185, 0.0, 0.92), "PlateDark", bevel=0.01)
    for z in (0.80, 0.92, 1.04):
        part.box((0.03, 0.14, 0.05), (0.20, 0.0, z), "GlowWarm", bevel=0.0)
    return [part]


def lamp():
    """Low marker light set into the rim of a base."""
    part = kit.Part("lamp")
    part.cylinder(0.13, 0.12, (0, 0, 0.05), "PlateDark", top=0.10, sides=8, bevel=0.015)
    part.cylinder(0.065, 0.08, (0, 0, 0.13), "Beacon", top=0.045, sides=8, bevel=0.0)
    return [part]


def ruin_pillar(seed, height):
    rng = random.Random(seed)
    part = kit.Part("pillar")
    part.box((0.62, 0.62, 0.22), (0, 0, 0.06), "StoneDark", bevel=0.035)
    part.box((0.50, 0.50, 0.12), (0, 0, 0.22), "Stone", bevel=0.03)
    z = 0.28
    while z < height:
        h = rng.uniform(0.20, 0.30)
        part.cylinder(0.185, h * 0.97, (rng.uniform(-0.012, 0.012), rng.uniform(-0.012, 0.012), z + h / 2), stone(rng),
                      sides=10, bevel=0.022, turn=rng.uniform(0, 1))
        z += h
    chunk(part, (0.02, 0.0, z + 0.02), (0.17, 0.17, 0.12), rng, "StoneLight", 12)
    for _ in range(4):
        a = rng.uniform(0.0, math.tau)
        chunk(part, (math.cos(a) * 0.5, math.sin(a) * 0.5, 0.05), (0.13, 0.10, 0.09), rng, stone(rng), 12)
    return [part]


def landmark_dome():
    """Ancient observatory: stepped plinth, ribbed dome and a glowing lantern."""
    part = kit.Part("dome")
    for r, z, h, mat in ((1.42, 0.05, 0.36, "StoneDark"), (1.24, 0.30, 0.20, "Stone"), (1.06, 0.48, 0.20, "StoneLight")):
        part.cylinder(r, h, (0, 0, z), mat, top=r * 0.965, sides=16, bevel=0.03)
    rings = [(0.92 * math.cos(t), 0.56 + 0.98 * math.sin(t)) for t in (math.radians(d) for d in (0, 16, 32, 48, 62, 74))]
    part.lathe(rings, (0, 0, 0), "Plate", random.Random(1), sides=24)
    for i in range(8):
        a = math.tau * i / 8
        for (r0, z0), (r1, z1) in zip(rings, rings[1:]):
            part.strut((math.cos(a) * (r0 + 0.02), math.sin(a) * (r0 + 0.02), z0),
                       (math.cos(a) * (r1 + 0.02), math.sin(a) * (r1 + 0.02), z1), 0.045, "PlateEdge", sides=5)
        b = a + math.tau / 16
        x, y = math.cos(b), math.sin(b)
        part.cylinder(0.085, 0.70, (x * 1.13, y * 1.13, 0.72), "StoneLight", top=0.07, sides=8, bevel=0.012)
        part.box((0.20, 0.20, 0.07), (x * 1.13, y * 1.13, 1.09), "Stone", bevel=0.015, rot=(0, 0, b))
        part.box((0.05, 0.17, 0.26), (x * 0.90, y * 0.90, 0.78), "Beacon", bevel=0.0, rot=(0, 0, b))
    part.cylinder(0.30, 0.12, (0, 0, 1.54), "PlateEdge", sides=12, bevel=0.02)
    part.cylinder(0.17, 0.30, (0, 0, 1.72), "Beacon", top=0.13, sides=8, bevel=0.0)
    part.cylinder(0.24, 0.22, (0, 0, 1.96), "PlateDark", top=0.02, sides=8, bevel=0.0)
    return [part]


def landmark_monolith():
    """Black obelisk split by a burning seam, guarded by four fangs."""
    rng = random.Random(5)
    part = kit.Part("monolith")
    part.cylinder(1.20, 0.34, (0, 0, 0.05), "StoneDark", top=1.12, sides=8, bevel=0.03)
    part.cylinder(0.90, 0.20, (0, 0, 0.30), "Stone", top=0.84, sides=8, bevel=0.03)
    for s in (-1.0, 1.0):
        part.box((0.29, 0.62, 2.30), (s * 0.185, 0.0, 1.50), "StoneDark", bevel=0.035, taper=(0.72, 0.62))
        part.solid([(s * x, y, z) for x, y, z in ((0.06, -0.19, 2.62), (0.06, 0.19, 2.62), (0.26, -0.17, 2.62),
                                                  (0.26, 0.17, 2.62), (0.07, 0.0, 3.05))], "StoneDark", bevel=0.01)
    part.box((0.07, 0.42, 2.10), (0, 0, 1.44), "Ember", bevel=0.0, taper=(1.0, 0.62))
    for z in (0.95, 1.45, 1.95):
        part.box((0.70 - z * 0.08, 0.10, 0.035), (0, -0.30 + z * 0.045, z), "Ember", bevel=0.0)
    for i in range(4):
        a = math.tau * (i + 0.5) / 4
        x, y = math.cos(a), math.sin(a)
        base = [(x * r + -y * w, y * r + x * w, 0.18) for r in (0.80, 1.10) for w in (-0.13, 0.13)]
        middle = [(x * r + -y * w, y * r + x * w, 0.75) for r in (0.86, 1.06) for w in (-0.09, 0.09)]
        part.solid(base + middle + [(x * 0.62, y * 0.62, 1.42)], "Stone", bevel=0.015)
        chunk(part, (x * 1.25, y * 1.25, 0.10), (0.17, 0.14, 0.12), rng, "StoneDark", 12)
    return [part]


def landmark_beacon():
    """Relay tower: tripod base, ringed mast and a bright core."""
    part = kit.Part("beacon")
    part.cylinder(0.92, 0.30, (0, 0, 0.04), "StoneDark", top=0.84, sides=12, bevel=0.03)
    part.cylinder(0.58, 0.30, (0, 0, 0.30), "Plate", top=0.44, sides=12, bevel=0.03)
    for i in range(3):
        a = math.tau * i / 3 + 0.4
        x, y = math.cos(a), math.sin(a)
        part.strut((x * 0.74, y * 0.74, 0.16), (x * 0.13, y * 0.13, 1.30), 0.058, "PlateEdge", sides=6)
        part.box((0.24, 0.24, 0.16), (x * 0.74, y * 0.74, 0.22), "PlateDark", bevel=0.03, rot=(0, 0, a))
        part.solid([(x * r - y * w, y * r + x * w, z) for r, w, z in (
            (0.16, 0.05, 1.86), (0.16, -0.05, 1.86), (0.44, 0.04, 2.12), (0.44, -0.04, 2.12), (0.34, 0.0, 2.86),
            (0.22, 0.03, 2.10), (0.22, -0.03, 2.10))], "Plate", bevel=0.012)
    part.cylinder(0.125, 1.60, (0, 0, 1.15), "PlateDark", top=0.095, sides=8, bevel=0.012)
    for z, r in ((0.80, 0.21), (1.30, 0.19), (1.80, 0.23)):
        part.cylinder(r, 0.07, (0, 0, z), "PlateEdge", sides=12, bevel=0.015)
    for z in (0.92, 1.42):
        part.cylinder(0.135, 0.05, (0, 0, z), "Beacon", sides=8, bevel=0.0)
    part.solid([(0, 0, 1.92), (0, 0, 2.66)] + [(math.cos(math.tau * i / 6) * 0.15, math.sin(math.tau * i / 6) * 0.15, 2.24)
                                              for i in range(6)], "Beacon", bevel=0.0)
    return [part]


ASSETS = {
    "tree_broadleaf_a": lambda: broadleaf(3, 2.45, 0.74, 7),
    "tree_broadleaf_b": lambda: broadleaf(17, 2.05, 0.66, 6),
    "tree_palm_a": lambda: palm(5, 2.20, 0.38),
    "tree_palm_b": lambda: palm(9, 1.70, -0.24),
    "tree_pine_a": lambda: pine(4, 2.90, 0.74, 12),
    "tree_pine_b": lambda: pine(21, 2.20, 0.64, 9),
    "tree_dead": lambda: dead_tree(8, 2.0),
    "bush": lambda: bush(6, 0.46, 5),
    "fern": lambda: fern(2, 0.44, 11),
    "grass_green": lambda: [grass(1, 30, 0.22, 0.20, ("LeafGrassDark", "LeafGrass", "LeafGrass"))],
    "grass_dry": lambda: [grass(12, 26, 0.20, 0.21, ("LeafStraw", "LeafStraw", "LeafGrassDark"))],
    "flowers_gold": lambda: flowers(7, "LeafPetalA"),
    "flowers_pale": lambda: flowers(19, "LeafPetalB"),
    "rock_a": lambda: boulder(2, 0.62, 4),
    "rock_b": lambda: boulder(14, 0.46, 5),
    "pebbles": lambda: pebbles(3),
    "cliff_a": lambda: cliff(4, 1.30, 1.42, 4),
    "cliff_b": lambda: cliff(15, 1.00, 1.30, 3),
    "basalt_columns": lambda: columns(6, 0.56, 1.35, 19),
    "rock_spire": lambda: spire(10, 2.3, 6),
    "ice_shards": lambda: shards(3, ("Ice", "Ice", "IceDeep"), 8, 0.95, "Stone"),
    "ember_shards": lambda: shards(8, ("StoneDark", "StoneDark", "Ember"), 9, 0.70, "StoneDark"),
    "buttress": buttress,
    "lamp": lamp,
    "ruin_pillar": lambda: ruin_pillar(4, 1.35),
    "landmark_dome": landmark_dome,
    "landmark_monolith": landmark_monolith,
    "landmark_beacon": landmark_beacon,
}

wanted = kit.script_args()[1:] or list(ASSETS)
for asset in wanted:
    kit.reset_scene()
    kit.export(asset, ASSETS[asset]())
