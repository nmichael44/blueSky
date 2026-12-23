"""Renders the style-test scene from the generated .glb files, seen from the planned RTS camera.

Usage: blender --background --python style_preview.py -- <asset-dir> <output.png> <view>
Views: battle, tank, tank_rear, base, base_rear, resources, refinery, roster, marine, rifle.
The terrain here is a quick stand-in; the game generates its own in 7b.
"""

import math
import random
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
import bpy
from mathutils import Vector

import kit

RTS_PITCH = math.radians(56.0)
TEAM_COLORS = {"blue": (0.008, 0.13, 0.72), "red": (0.80, 0.045, 0.03)}

assets, output, view = Path(kit.script_args()[0]), kit.script_args()[1], kit.script_args()[2]

kit.PALETTE.update({
    "Low": ((0.085, 0.082, 0.062), 0.0, 0.95, 0.0),
    "High": ((0.20, 0.165, 0.11), 0.0, 0.95, 0.0),
    "Cliff": ((0.085, 0.08, 0.08), 0.0, 0.95, 0.0),
    "Ring": ((0.12, 1.0, 0.3), 0.0, 0.5, 2.0),
})

kit.reset_scene()
scene = bpy.context.scene


def place(name, team, x, y, z, heading, turret=0.0):
    before = set(bpy.data.objects)
    bpy.ops.import_scene.gltf(filepath=str(assets / f"{name}.glb"))
    added = [o for o in bpy.data.objects if o not in before]
    for obj in added:
        obj.rotation_mode = "XYZ"
        for slot in obj.material_slots:
            base_name = slot.material.name.split(".")[0]
            if base_name == kit.TEAM_MATERIAL:
                key = f"Team_{team}"
                mat = bpy.data.materials.get(key)
                if mat is None:
                    mat = slot.material.copy()
                    mat.name = key
                    shader = next(n for n in mat.node_tree.nodes if n.type == "BSDF_PRINCIPLED")
                    shader.inputs["Base Color"].default_value = (*TEAM_COLORS[team], 1.0)
                slot.material = mat
        if obj.name.startswith("turret"):
            obj.rotation_euler.z = turret
    root = next(o for o in added if o.parent is None)
    root.location += Vector((x, y, z))  # the root pivot may sit above the ground (e.g. hips)
    root.rotation_euler.z = heading


def terrain():
    ground = kit.Part("ground")
    ground.box((80.0, 80.0, 1.0), (0.0, 0.0, -0.5), "Low", bevel=0.0)
    # High-ground plateau behind the base, with a ramp down to the battlefield
    ground.box((40.0, 14.0, 1.0), (-8.0, 13.0, 0.5), "Cliff", bevel=0.0)
    ground.box((39.7, 13.7, 0.06), (-8.0, 13.0, 1.02), "High", bevel=0.02)
    rng = random.Random(7)
    for i in range(58):  # broken rock along the cliff foot
        size = rng.uniform(0.35, 0.95)
        ground.cylinder(
            size * 0.6, rng.uniform(0.5, 1.12), (-24.0 + i * 0.62, 6.0 + rng.uniform(-0.18, 0.1), 0.4), "Cliff",
            top=size * 0.4, sides=6, bevel=0.05, turn=rng.uniform(0.0, 3.0),
        )
    for _ in range(90):
        size = rng.uniform(0.04, 0.16)
        spot = (rng.uniform(-14.0, 14.0), rng.uniform(-9.0, 5.0), size * 0.3)
        ground.cylinder(size, size, spot, "Cliff", top=size * 0.6, sides=5, bevel=0.0, turn=rng.uniform(0.0, 3.0))
    ground.build()


def selection_ring(x, y, radius):
    ring = kit.Part("ring")
    steps = 40
    for i in range(steps):
        a = 2.0 * math.pi * i / steps
        ring.box(
            (0.035, 2.0 * math.pi * radius / steps * 1.05, 0.012),
            (x + math.cos(a) * radius, y + math.sin(a) * radius, 0.02), "Ring", bevel=0.0, rot=(0.0, 0.0, a),
        )
    ring.build()


def camera(target, distance, pitch, yaw=0.0, fov=35.0):
    data = bpy.data.cameras.new("camera")
    data.angle = math.radians(fov)
    obj = bpy.data.objects.new("camera", data)
    scene.collection.objects.link(obj)
    back = Vector((-math.sin(yaw) * math.cos(pitch), -math.cos(yaw) * math.cos(pitch), math.sin(pitch)))
    obj.location = Vector(target) + back * distance
    obj.rotation_euler = (-back).to_track_quat("-Z", "Y").to_euler()
    scene.camera = obj


def lighting():
    for name, energy, color, rotation, angle in (
        ("sun", 4.2, (1.0, 0.93, 0.82), (math.radians(48), 0.0, math.radians(-48)), 1.5),
        ("rim", 1.3, (0.55, 0.72, 1.0), (math.radians(62), 0.0, math.radians(150)), 8.0),
    ):
        data = bpy.data.lights.new(name, "SUN")
        data.energy, data.color, data.angle = energy, color, math.radians(angle)
        data.use_shadow = name == "sun"
        obj = bpy.data.objects.new(name, data)
        obj.rotation_euler = rotation
        scene.collection.objects.link(obj)
    world = bpy.data.worlds.new("sky")
    scene.world = world
    world.use_nodes = True
    background = next(n for n in world.node_tree.nodes if n.type == "BACKGROUND")
    background.inputs["Color"].default_value = (0.32, 0.42, 0.58, 1.0)
    background.inputs["Strength"].default_value = 0.55


terrain()
lighting()
if view == "battle":
    place("command_base", "blue", -4.6, 0.4, 0.0, 0.0)
    for i in range(5):  # same 2-tile spacing as the skirmish map
        place(f"minerals_{'abcab'[i]}", "blue", -9.9, -3.6 + i * 2.0, 0.0, math.radians(i * 67))
    place("gas_geyser", "blue", -7.8, -4.9, 0.0, 0.0)
    place("gas_geyser", "blue", -7.6, 4.7, 0.0, math.radians(140))
    for x, y, heading, turret in (
        (0.4, 1.6, -5, 4), (0.9, -0.6, -12, 10), (0.2, -2.8, 6, 2), (2.6, 0.6, -4, 0), (2.9, -1.8, 4, 6),
    ):
        place("artillery_tank", "blue", x, y, 0.0, math.radians(heading), math.radians(turret))
        selection_ring(x, y, 0.95)
    for x, y, heading, turret in ((8.2, 1.5, 184, -6), (8.8, -0.9, 176, 5), (7.6, -3.0, 168, 8)):
        place("artillery_tank", "red", x, y, 0.0, math.radians(heading), math.radians(turret))
    for i in range(10):  # two loose ranks of marines in front of the tanks, facing a red squad
        x, y = 4.7 + (i % 2) * 0.95 + 0.12 * (i % 3), 2.2 - (i // 2) * 1.0 - 0.3 * (i % 2)
        place("marine", "blue", x, y, 0.0, math.radians((i * 7) % 17 - 8))
        selection_ring(x, y, 0.46)
    for i in range(6):
        x, y = 6.9 - (i % 2) * 0.35, 2.1 - i * 0.95
        place("marine", "red", x, y, 0.0, math.radians(180 + (i * 5) % 13 - 6))
    camera((-0.7, 0.6, 0.0), 35.0, RTS_PITCH)
elif view == "rifle":
    place("marine", "blue", 0.0, 0.0, 0.0, math.radians(-50))
    camera((0.15, -0.22, 0.72), 1.35, math.radians(18))
elif view == "marine":
    place("marine", "blue", -0.55, 0.0, 0.0, math.radians(-62))
    place("marine", "blue", 0.35, 0.25, 0.0, math.radians(-15))
    place("marine", "red", 1.15, -0.05, 0.0, math.radians(125))
    camera((0.3, 0.0, 0.45), 4.2, math.radians(26))
elif view == "tank":
    place("artillery_tank", "blue", 0.0, 0.0, 0.0, math.radians(-35), math.radians(18))
    camera((0.12, -0.1, 0.38), 4.0, math.radians(27))
elif view == "tank_rear":
    place("artillery_tank", "red", 0.0, 0.0, 0.0, math.radians(125), math.radians(-12))
    camera((0.0, 0.0, 0.38), 4.0, math.radians(35))
elif view == "resources":
    for i, name in enumerate(("minerals_a", "minerals_b", "minerals_c")):
        place(name, "blue", -2.5 + i * 1.65, 0.1 * (i % 2), 0.0, 0.0)
    place("gas_geyser", "blue", 2.55, 0.0, 0.0, 0.0)
    camera((0.05, 0.0, 0.35), 11.5, math.radians(36))
elif view == "refinery":
    place("refinery", "blue", -1.8, 0.0, 0.0, 0.0)
    place("refinery", "red", 1.8, 0.0, 0.0, math.radians(180))
    place("gas_geyser", "blue", 4.6, 0.0, 0.0, 0.0)
    place("worker", "blue", -1.2, -2.0, 0.0, math.radians(90))
    camera((0.9, 0.0, 0.4), 12.0, math.radians(42))
elif view == "roster":
    for name, x, y, turn in (("barracks", -3.2, 0.6, -35), ("factory", 0.4, 0.6, -35), ("supply_depot", 3.4, 0.9, -35),
                             ("worker", -1.6, -2.1, -40), ("worker", -0.7, -2.2, 140), ("scout", 1.0, -2.1, -40),
                             ("scout", 2.1, -2.2, 60), ("artillery_tank", 3.6, -1.7, -40)):
        place(name, "blue", x, y, 0.0, math.radians(turn))
    camera((0.1, -0.3, 0.3), 14.0, math.radians(40))
elif view == "base_rear":
    place("command_base", "red", 0.0, 0.0, 0.0, math.radians(125))
    camera((0.0, 0.0, 0.7), 9.5, math.radians(38))
elif view == "base":
    place("command_base", "blue", 0.0, 0.0, 0.0, math.radians(-40))
    camera((0.0, 0.0, 0.8), 9.5, math.radians(36))
else:
    raise SystemExit(f"unknown view: {view}")

scene.render.engine = "BLENDER_EEVEE"
scene.eevee.taa_render_samples = 48
scene.eevee.use_raytracing = True
scene.render.resolution_x, scene.render.resolution_y = (1600, 900) if view == "battle" else (1200, 800)
scene.view_settings.view_transform = "AgX"
scene.view_settings.look = "AgX - Medium High Contrast"
scene.render.filepath = output
bpy.ops.render.render(write_still=True)
print(f"PREVIEW {output}")
