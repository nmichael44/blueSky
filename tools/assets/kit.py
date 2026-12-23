"""Shared low-poly modelling kit for BlueSky's procedural Blender assets (written for Blender 5.3.1).

Conventions: 1 Blender unit = 1 map tile, +X is forward (facing 0 in the simulation), +Z is up, and the model
stands on z = 0. Every `Part` becomes one named object whose origin is its pivot, so the game can animate rigid
parts by name. Faces using the `Team` material are recolored per player by the game.
"""

import math
import sys
from pathlib import Path

import bmesh
import bpy
from mathutils import Euler, Matrix, Vector

TEAM_MATERIAL = "Team"
SHARP_EDGE_RADIANS = math.radians(40.0)

# name: (linear RGB, metallic, roughness, emission strength)
PALETTE = {
    TEAM_MATERIAL: ((0.03, 0.27, 0.85), 0.0, 0.62, 0.0),
    "Hull": ((0.42, 0.45, 0.48), 0.1, 0.62, 0.0),
    "HullDark": ((0.13, 0.15, 0.18), 0.35, 0.55, 0.0),
    "Steel": ((0.27, 0.29, 0.32), 0.7, 0.38, 0.0),
    "Rubber": ((0.03, 0.033, 0.04), 0.0, 0.85, 0.0),
    "Pad": ((0.21, 0.22, 0.24), 0.05, 0.8, 0.0),
    "Hazard": ((0.85, 0.42, 0.03), 0.0, 0.55, 0.0),
    "Skin": ((0.55, 0.29, 0.18), 0.0, 0.6, 0.0),
    "Fatigues": ((0.15, 0.145, 0.105), 0.0, 0.9, 0.0),
    "Leather": ((0.05, 0.035, 0.025), 0.0, 0.75, 0.0),
    "Armor": ((0.20, 0.215, 0.185), 0.05, 0.68, 0.0),
    "Concrete": ((0.27, 0.262, 0.235), 0.0, 0.9, 0.0),
    "Sand": ((0.30, 0.235, 0.145), 0.0, 0.95, 0.0),
    "Glass": ((0.02, 0.035, 0.045), 0.2, 0.12, 0.0),
    "Rock": ((0.105, 0.092, 0.082), 0.0, 0.92, 0.0),
    "RockLight": ((0.19, 0.165, 0.135), 0.0, 0.92, 0.0),
    "CrystalDeep": ((0.010, 0.085, 0.36), 0.1, 0.22, 0.12),
    "Crystal": ((0.025, 0.27, 0.78), 0.1, 0.16, 0.25),
    "CrystalLight": ((0.07, 0.46, 0.92), 0.05, 0.14, 0.3),
    "Sulfur": ((0.36, 0.38, 0.09), 0.0, 0.85, 0.0),
    "GasGlow": ((0.03, 0.85, 0.10), 0.0, 0.4, 1.3),
    "GunMetal": ((0.05, 0.055, 0.063), 0.8, 0.36, 0.0),
    "Bore": ((0.002, 0.002, 0.002), 0.0, 1.0, 0.0),
    "GlowWarm": ((1.0, 0.62, 0.22), 0.0, 0.4, 5.0),
    "GlowCool": ((0.25, 0.85, 1.0), 0.0, 0.4, 4.0),
}


def reset_scene():
    bpy.ops.wm.read_factory_settings(use_empty=True)


def material(name):
    existing = bpy.data.materials.get(name)
    if existing:
        return existing
    color, metallic, roughness, emission = PALETTE[name]
    mat = bpy.data.materials.new(name)
    mat.use_nodes = True
    shader = next(n for n in mat.node_tree.nodes if n.type == "BSDF_PRINCIPLED")
    shader.inputs["Base Color"].default_value = (*color, 1.0)
    shader.inputs["Metallic"].default_value = metallic
    shader.inputs["Roughness"].default_value = roughness
    if emission > 0.0:
        shader.inputs["Emission Color"].default_value = (*color, 1.0)
        shader.inputs["Emission Strength"].default_value = emission
    return mat


class Part:
    """One rigid, named model part assembled from beveled primitives given in model space."""

    def __init__(self, name, pivot=(0.0, 0.0, 0.0), parent=None):
        self.name = name
        self.pivot = Vector(pivot)
        self.parent = parent
        self.bm = bmesh.new()
        self.materials = []

    def _commit(self, prim, mat, bevel, loc, rot):
        """Adds `prim`; `mat` is a material name, or a function choosing one for each face of the untransformed prim."""
        bmesh.ops.recalc_face_normals(prim, faces=prim.faces[:])
        if bevel > 0.0:
            sharp = [e for e in prim.edges if e.is_manifold and e.calc_face_angle(0.0) > SHARP_EDGE_RADIANS]
            bmesh.ops.bevel(
                prim, geom=sharp, offset=bevel, offset_type="OFFSET", segments=1, profile=0.5,
                affect="EDGES", clamp_overlap=True,
            )
        for face in prim.faces:
            name = mat(face) if callable(mat) else mat
            if name not in self.materials:
                self.materials.append(name)
            face.material_index = self.materials.index(name)
        prim.transform(Matrix.Translation(Vector(loc) - self.pivot) @ Euler(rot).to_matrix().to_4x4())
        mesh = bpy.data.meshes.new("primitive")
        prim.to_mesh(mesh)
        prim.free()
        self.bm.from_mesh(mesh)
        bpy.data.meshes.remove(mesh)
        return self

    def box(self, size, loc, mat, bevel=0.02, rot=(0.0, 0.0, 0.0), taper=(1.0, 1.0)):
        """Box of `size` centered at `loc`; `taper` scales its top face in x and y."""
        prim = bmesh.new()
        bmesh.ops.create_cube(prim, size=1.0)
        for v in prim.verts:
            tx, ty = taper if v.co.z > 0.0 else (1.0, 1.0)
            v.co = Vector((v.co.x * size[0] * tx, v.co.y * size[1] * ty, v.co.z * size[2]))
        return self._commit(prim, mat, bevel, loc, rot)

    def cylinder(self, radius, depth, loc, mat, top=None, sides=12, axis="Z", bevel=0.015, turn=0.0):
        """Cylinder or cone frustum (`top` = radius at the far end) along `axis`."""
        prim = bmesh.new()
        bmesh.ops.create_cone(
            prim, cap_ends=True, cap_tris=False, segments=sides,
            radius1=radius, radius2=radius if top is None else top, depth=depth,
        )
        prim.transform(Matrix.Rotation(turn, 4, "Z"))
        rot = {"X": (0.0, math.pi / 2, 0.0), "Y": (math.pi / 2, 0.0, 0.0), "Z": (0.0, 0.0, 0.0)}[axis]
        return self._commit(prim, mat, bevel, loc, rot)

    def solid(self, points, mat, bevel=0.01):
        """Convex solid spanning `points`, given in model space."""
        prim = bmesh.new()
        bmesh.ops.convex_hull(prim, input=[prim.verts.new(p) for p in points])
        return self._commit(prim, mat, bevel, (0.0, 0.0, 0.0), (0.0, 0.0, 0.0))

    def strut(self, a, b, radius, mat, sides=5):
        """Thin rod between two points."""
        a, b = Vector(a), Vector(b)
        rot = (b - a).to_track_quat("Z", "Y").to_euler()
        prim = bmesh.new()
        bmesh.ops.create_cone(
            prim, cap_ends=True, cap_tris=False, segments=sides, radius1=radius, radius2=radius, depth=(b - a).length,
        )
        return self._commit(prim, mat, 0.0, (a + b) / 2, rot)

    def rock(self, center, radii, rng, mat="Rock", rough=0.16, detail=2):
        """Faceted boulder: an ellipsoid with every vertex pushed in or out at random."""
        prim = bmesh.new()
        bmesh.ops.create_icosphere(prim, subdivisions=detail, radius=1.0)
        for v in prim.verts:
            v.co = Vector(c * r for c, r in zip(v.co * rng.uniform(1.0 - rough, 1.0 + rough), radii))
        return self._commit(prim, mat, 0.0, center, (0.0, 0.0, rng.uniform(0.0, math.tau)))

    def lathe(self, rings, loc, mat, rng, sides=12, rough=0.0, tube=False):
        """Solid through `rings` of (radius, z), able to turn back inside for craters; `tube` joins last ring to first."""
        prim = bmesh.new()
        wobble = [rng.uniform(1.0 - rough, 1.0 + rough) for _ in range(sides)]
        loops = []
        for radius, z in rings:
            loop = []
            for i in range(sides):
                a, r = math.tau * i / sides, radius * wobble[i] * rng.uniform(1.0 - rough * 0.5, 1.0 + rough * 0.5)
                loop.append(prim.verts.new((r * math.cos(a), r * math.sin(a), z * (1.0 + (wobble[i] - 1.0) * 0.7))))
            loops.append(loop)
        for near, far in zip(loops, loops[1:] + loops[:1] if tube else loops[1:]):
            for i in range(sides):
                j = (i + 1) % sides
                prim.faces.new((near[i], near[j], far[j], far[i]))
        if not tube:
            prim.faces.new(loops[0])
            prim.faces.new(loops[-1])
        return self._commit(prim, mat, 0.0, loc, (0.0, 0.0, 0.0))

    def crystal(self, loc, radius, height, lean, rng):
        """Six-sided crystal with a faceted point; each side has its own shade, so it reads as cut facets."""
        prim = bmesh.new()
        ring = [(math.tau * i / 6 + rng.uniform(-0.16, 0.16), rng.uniform(0.82, 1.12)) for i in range(6)]
        shoulder = height * rng.uniform(0.62, 0.74)
        levels = ((0.74, 0.0), (0.86, shoulder * 0.42), (1.0, shoulder))
        loops = [[prim.verts.new((math.cos(a) * r * radius * s, math.sin(a) * r * radius * s, z)) for a, r in ring]
                 for s, z in levels]
        for near, far in zip(loops, loops[1:]):
            for i in range(6):
                j = (i + 1) % 6
                prim.faces.new((near[i], near[j], far[j], far[i]))
        tip = prim.verts.new((rng.uniform(-0.3, 0.3) * radius, rng.uniform(-0.3, 0.3) * radius, height))
        for i in range(6):
            prim.faces.new((loops[-1][i], loops[-1][(i + 1) % 6], tip))
        prim.faces.new(loops[0])

        body = rng.sample(("CrystalDeep", "Crystal", "Crystal", "CrystalLight", "Crystal", "CrystalDeep"), 6)
        point = rng.sample(("Crystal", "CrystalLight", "CrystalLight", "Crystal", "CrystalLight", "CrystalLight"), 6)

        def shade(face):
            center = face.calc_center_median()
            side = int(math.atan2(center.y, center.x) % math.tau / math.tau * 6) % 6
            return (point if center.z > shoulder else body)[side]

        return self._commit(prim, shade, radius * 0.07, loc, lean)

    def muzzle(self, radius, bore, depth, loc, mat, sides=12):
        """Open-ended barrel tip along +X: a real hollow bore, black at the bottom."""
        prim = bmesh.new()
        recess = depth / 2 - bore * 1.6
        rings = []
        for r, z in ((radius, -depth / 2), (radius, depth / 2), (bore, depth / 2), (bore, recess)):
            angles = [2.0 * math.pi * i / sides for i in range(sides)]
            rings.append([prim.verts.new((r * math.cos(a), r * math.sin(a), z)) for a in angles])
        for near, far in zip(rings, rings[1:]):
            for i in range(sides):
                j = (i + 1) % sides
                prim.faces.new((near[i], near[j], far[j], far[i]))
        prim.faces.new(rings[0])
        prim.faces.new(rings[-1])
        self._commit(prim, mat, 0.0, loc, (0.0, math.pi / 2, 0.0))
        floor = (loc[0] + recess + bore * 0.1, loc[1], loc[2])
        return self.cylinder(bore * 0.99, bore * 0.1, floor, "Bore", sides=sides, axis="X", bevel=0.0)

    def profile(self, points, width, loc, mat, bevel=0.02, rot=(0.0, 0.0, 0.0)):
        """Side silhouette `points` (x, z) extruded to `width` along y."""
        prim = bmesh.new()
        face = prim.faces.new([prim.verts.new((x, -width / 2, z)) for x, z in points])
        extruded = bmesh.ops.extrude_face_region(prim, geom=[face])
        verts = [g for g in extruded["geom"] if isinstance(g, bmesh.types.BMVert)]
        bmesh.ops.translate(prim, verts=verts, vec=(0.0, width, 0.0))
        return self._commit(prim, mat, bevel, loc, rot)

    def build(self):
        mesh = bpy.data.meshes.new(self.name)
        self.bm.to_mesh(mesh)
        self.bm.free()
        for name in self.materials:
            mesh.materials.append(material(name))
        obj = bpy.data.objects.new(self.name, mesh)
        bpy.context.scene.collection.objects.link(obj)
        origin = self.pivot
        if self.parent:
            obj.parent = bpy.data.objects[self.parent.name]
            origin = self.pivot - self.parent.pivot
        obj.location = origin
        return obj


class Organic:
    """Smooth body part: overlapping capsules and ellipsoids fused into one continuous, smooth-shaded surface."""

    def __init__(self, name, mat, parent=None, voxel=0.008, smooth=6, triangles=800):
        self.name, self.mat, self.parent = name, mat, parent
        self.voxel, self.smooth, self.triangles = voxel, smooth, triangles
        self.pivot = Vector((0.0, 0.0, 0.0))
        self.bm = bmesh.new()

    def ellipsoid(self, center, radii, rot=(0.0, 0.0, 0.0)):
        matrix = Matrix.Translation(Vector(center)) @ Euler(rot).to_matrix().to_4x4() @ Matrix.Diagonal((*radii, 1.0))
        bmesh.ops.create_uvsphere(self.bm, u_segments=20, v_segments=12, radius=1.0, matrix=matrix)
        return self

    def limb(self, *joints):
        """Tapered tube through `joints`, each `(x, y, z, radius)`."""
        for (ax, ay, az, ra), (bx, by, bz, rb) in zip(joints, joints[1:]):
            a, b = Vector((ax, ay, az)), Vector((bx, by, bz))
            steps = max(2, math.ceil((b - a).length / (min(ra, rb) * 0.35)))
            for i in range(steps + 1):
                f = i / steps
                r = ra + (rb - ra) * f
                self.ellipsoid(a.lerp(b, f), (r, r, r))
        return self

    def build(self):
        mesh = bpy.data.meshes.new(self.name)
        self.bm.to_mesh(mesh)
        self.bm.free()
        obj = bpy.data.objects.new(self.name, mesh)
        bpy.context.scene.collection.objects.link(obj)
        remesh = obj.modifiers.new("fuse", "REMESH")
        remesh.mode, remesh.voxel_size = "VOXEL", self.voxel
        if self.smooth:
            relax = obj.modifiers.new("relax", "SMOOTH")
            relax.factor, relax.iterations = 0.5, self.smooth
        count = sum(len(p.vertices) - 2 for p in self._evaluated(obj).polygons)
        reduce = obj.modifiers.new("reduce", "DECIMATE")
        reduce.ratio = min(1.0, self.triangles / count)
        final = self._evaluated(obj)
        obj.modifiers.clear()
        obj.data = final
        final.materials.append(material(self.mat))
        final.polygons.foreach_set("use_smooth", [True] * len(final.polygons))
        if self.parent:
            obj.parent = bpy.data.objects[self.parent.name]
        return obj

    @staticmethod
    def _evaluated(obj):
        graph = bpy.context.evaluated_depsgraph_get()
        return bpy.data.meshes.new_from_object(obj.evaluated_get(graph))


def script_args():
    return sys.argv[sys.argv.index("--") + 1:] if "--" in sys.argv else []


def export(name, parts):
    """Builds `parts` (parents first) and writes `<out>/<name>.glb`; `<out>` is the first argument after `--`."""
    args = script_args()
    if not args:
        raise SystemExit("usage: blender --background --python <model>.py -- <output-dir>")
    out = Path(args[0])
    out.mkdir(parents=True, exist_ok=True)
    objects = [part.build() for part in parts]
    triangles = sum(len(p.vertices) - 2 for o in objects for p in o.data.polygons)
    bpy.ops.export_scene.gltf(filepath=str(out / f"{name}.glb"), export_format="GLB", export_yup=True)
    print(f"ASSET {name}: {triangles} triangles, parts: {', '.join(o.name for o in objects)}")
