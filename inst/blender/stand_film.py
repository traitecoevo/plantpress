"""Render a plantpress stand as a film in Blender.

Reads the bundle plantpress writes (`write_stand_json()`, the same data the
three.js viewer embeds) and builds a scene of the stand: one point cloud per
species, whose points carry each tree's position, scale, tilt and colour, and a
geometry-nodes modifier that puts a stem on every point. A model with crowns
draws them as foliage (a second point cloud per species, one point per cluster
of every tree, on which a cluster is put) or, with `--crowns solid`, as the
species' crown outline on the tree's own point. A frame-change handler refills the points
for the model time each film frame shows, so the same scene renders headless,
or can be scrubbed in Blender's own window.

The script knows nothing of plant. Every size is the bundle's: what the model
computed, sampled into trees by plantpress. Positions are plantpress's seeded
visual device, not model output.

Usage (arguments after `--` are this script's):

    blender -b --factory-startup --python stand_film.py -- \\
        --stand stand.json --out film.mp4

    # one still at year 60
    blender -b --factory-startup --python stand_film.py -- \\
        --stand stand.json --still 60 --out year60.png

    # build the scene in Blender's window, to look around and scrub
    blender --factory-startup --python stand_film.py -- --stand stand.json

Run with `--help` for every option. `plantpress::render_film()` calls this.
"""

import argparse
import base64
import json
import math
import os
import sys

import bmesh
import bpy
import numpy as np

# The viewer's palette, so a film and the page agree.
SPECIES_COLOURS = ["#9bc53d", "#2f6e43", "#d0922f", "#4f86ae", "#8c5aa8", "#c2554b"]
RAMP_LIGHT = ["#1e3a2b", "#4f8c46", "#e4e86c"]
RAMP_HEIGHT = ["#264d63", "#3f9068", "#d9d56a"]
RAMP_DIVERGING = ["#8a5a2b", "#e9e4cf", "#2f7d4a"]
RAMP_SEQUENTIAL = ["#2a3f5f", "#3f8f7a", "#dcd56a"]
RAMP_GROUND = ["#33402a", "#5d7a3c", "#93ad57"]
GROUND_PLAIN = "#d8d2bd"
BACKDROP = "#e9ede6"
BARK = "#6b5440"
# Height of a stem disc (m), for a model with no height (K93).
DISC = 0.05
# Golden angle: spreads the directions trees fall in and turns each tree about
# its stem, as the viewer does.
GOLDEN = 2.39996
# A foliage cluster's height over its width.
FLAT = 0.78


def parse_args(argv):
    argv = argv[argv.index("--") + 1:] if "--" in argv else []
    p = argparse.ArgumentParser(prog="stand_film.py",
                                description="Render a plantpress stand in Blender.")
    p.add_argument("--stand", required=True,
                   help="the stand bundle, from plantpress::write_stand_json()")
    p.add_argument("--out", help="output: a .mp4 film, a folder (or a path with ####) "
                   "for PNG frames, or with --still a .png. Without it the scene is "
                   "built and nothing is rendered.")
    p.add_argument("--still", type=float, metavar="YEAR",
                   help="render one frame at this model time")
    p.add_argument("--years", type=float, nargs=2, metavar=("FROM", "TO"),
                   help="model time span the film covers (default: all of it)")
    p.add_argument("--seconds", type=float, default=20, help="film length (default 20)")
    p.add_argument("--fps", type=int, default=24)
    p.add_argument("--resolution", default="1920x1080", help="WIDTHxHEIGHT")
    p.add_argument("--engine", choices=["eevee", "cycles"], default="eevee")
    p.add_argument("--samples", type=int, default=32)
    p.add_argument("--crowns", choices=["foliage", "solid"], default="foliage",
                   help="foliage clusters shaded by the light at their height, or the "
                   "solid crown outline shaded by the light at its centre")
    p.add_argument("--colour", default="species",
                   help="species (darkened by the light, as --crowns says), light, height, "
                   "or a column the bundle carries as a colour")
    p.add_argument("--orbit", type=float, default=60,
                   help="degrees the camera turns about the stand over the film")
    p.add_argument("--sun", type=float, default=2.5, help="sun strength (default 2.5)")
    p.add_argument("--sky", type=float, default=0.15,
                   help="strength of the sky's light (default 0.15)")
    p.add_argument("--tiles", type=int, default=2,
                   help="rings of copies of the patch around it (0 for none); "
                   "positions were drawn on a torus, so copies join without a seam")
    p.add_argument("--no-label", action="store_true", help="leave out the year")
    p.add_argument("--dump-foliage", metavar="CSV",
                   help="write the centre and size of every foliage cluster at each "
                   "whole model frame and quit (a check of where clusters are put)")
    p.add_argument("--dump", metavar="CSV",
                   help="write each tree's drawn size at every model frame and quit "
                   "(a check that this script reads the bundle as plantpress wrote it)")
    return p.parse_args(argv)


# ---- the bundle -------------------------------------------------------------

def unpack(packed):
    """A variable packed by plantpress's pack_u16(): min + q * scale."""
    q = np.frombuffer(base64.b64decode(packed["data"]), dtype="<u2")
    return packed["min"] + q.astype(np.float64) * packed["scale"]


class Stand:
    """The bundle, decoded, with the drawn state at any fractional frame.

    Follows the viewer's rules: a tree grows in during the frame before its
    first, sizes are linear between frames, and a tree falls (or, with no
    crown, shrinks away) during the frame after its last, unless that is the
    run's end.
    """

    def __init__(self, path):
        with open(path) as f:
            d = json.load(f)
        self.meta = d["meta"]
        self.crowned = bool(self.meta["has_crown"])
        self.side = float(self.meta["side"])
        self.times = np.asarray(d["times"], dtype=float)
        self.species = d["species"]
        t = d["trees"]
        self.sp = np.asarray(t["species"], dtype=int)
        self.x = np.asarray(t["x"], dtype=float) - self.side / 2
        self.y = np.asarray(t["y"], dtype=float) - self.side / 2
        self.birth = np.asarray(t["birth"], dtype=int)
        self.death = self.birth + np.asarray(t["frames"], dtype=int)
        self.offset = np.asarray(t["offset"], dtype=int)
        r = d["rows"]
        self.size = unpack(r["size"])
        self.stem = unpack(r["stem_diameter"])
        self.crown = unpack(r["crown_scale"]) if self.crowned else None
        self.extras = {c["column"]: c for c in d.get("colour", [])}
        for c in self.extras.values():
            c["values"] = unpack(c)
            c["lo"], c["hi"] = c["min"], c["min"] + c["scale"] * 65535
        self.light_grid = np.asarray(d["light"]["height"], dtype=float)
        self.light = np.asarray(d["light"]["value"], dtype=float)
        self.top = self.light_grid[-1]

    @property
    def n_frames(self):
        return len(self.times)

    def frame_at(self, year):
        """The fractional frame index at a model time."""
        return float(np.interp(year, self.times, np.arange(self.n_frames)))

    def light_at(self, t, z):
        f = min(int(math.floor(t)), self.n_frames - 1)
        w = t - f
        f1 = min(f + 1, self.n_frames - 1)
        row = self.light[f] * (1 - w) + self.light[f1] * w
        return np.interp(z, self.light_grid, row)

    def state(self, t, k=None):
        """Trees visible at fractional frame t (of species k): their index and
        drawn sizes, with how far each has grown in and fallen."""
        nF = self.n_frames
        f = min(int(math.floor(t)), nF - 1)
        w = t - f
        f1 = min(f + 1, nF - 1)
        b, d = self.birth, self.death
        vis = (f >= b - 1) & (f < d)
        if k is not None:
            vis &= self.sp == k
        j = np.nonzero(vis)[0]
        b, d, off = b[j], d[j], self.offset[j]
        appearing = f == b - 1
        last = (f == d - 1) & ~appearing
        middle = ~appearing & ~last
        # Rows to read: at the first frame for a tree growing in, at its last
        # frame for one about to go, else at f and f + 1.
        i0 = off + np.where(appearing, b, f) - b
        i1 = off + np.where(middle, f1, np.where(appearing, b, f)) - b

        def value(v):
            return v[i0] * (1 - w) + v[i1] * w if w else v[i0]

        grow = np.where(appearing, w, 1.0)
        fall = np.where(last & (d < nF), w, 0.0)
        out = {"tree": j, "size": value(self.size), "stem": value(self.stem),
               "crown": value(self.crown) if self.crowned else None,
               "grow": grow, "fall": fall, "f": f, "w": w}
        for col, c in self.extras.items():
            out[col] = value(c["values"])
        return out


# ---- colours ----------------------------------------------------------------

def srgb_to_linear(c):
    c = np.asarray(c, dtype=float)
    return np.where(c <= 0.04045, c / 12.92, ((c + 0.055) / 1.055) ** 2.4)


def hex_rgb(h):
    h = h.lstrip("#")
    return srgb_to_linear([int(h[i:i + 2], 16) / 255 for i in (0, 2, 4)])


def ramp(stops, u):
    """Colours along a ramp, interpolated in linear light as the viewer's
    (three.js keeps colours linear)."""
    u = np.clip(np.asarray(u, dtype=float), 0, 1) * (len(stops) - 1)
    i = np.minimum(np.floor(u).astype(int), len(stops) - 2)
    s = np.array([hex_rgb(h) for h in stops])
    r = (u - i)[:, None]
    return s[i] * (1 - r) + s[i + 1] * r


def shade_of(light):
    """How much light darkens a crown in species colour, as the viewer's
    shadeOf(): from 0.62 in full shade to 1 in full sun."""
    return 0.62 + 0.38 * light


def tree_colours(stand, st, k, by, solid=False):
    n = len(st["tree"])
    sp = stand.species[k]
    z = st["size"] * sp["eta_c"] if stand.crowned else st["size"]
    if by == "species":
        # Foliage is shaded cluster by cluster (foliage_points()), a solid
        # crown by the light at its centre; a stem map's discs, seen from
        # above, keep their species' colour.
        shade = shade_of(stand.light_at(st["f"] + st["w"], z)) \
            if stand.crowned and solid else np.ones(n)
        return hex_rgb(SPECIES_COLOURS[k % len(SPECIES_COLOURS)])[None, :] * shade[:, None]
    if by == "light":
        return ramp(RAMP_LIGHT, stand.light_at(st["f"] + st["w"], z))
    if by == "height":
        return ramp(RAMP_HEIGHT, st["size"] / stand.top)
    c = stand.extras[by]
    v, lo, hi = st[by], c["lo"], c["hi"]
    if lo < 0 < hi:
        u = 0.5 + 0.5 * np.where(v < 0, -v / lo, v / hi)
        return ramp(RAMP_DIVERGING, u)
    u = (v - lo) / (hi - lo) if hi > lo else np.full(n, 0.5)
    return ramp(RAMP_SEQUENTIAL, u)


# ---- rotations ----------------------------------------------------------------

def turn_z(theta):
    """Quaternions (w, x, y, z) turning by theta about the vertical."""
    theta = np.asarray(theta, dtype=float)
    z = np.zeros_like(theta)
    return np.column_stack([np.cos(theta / 2), z, z, np.sin(theta / 2)])


def quat_mul(a, b):
    """Row-wise Hamilton products a b: b's turn, then a's."""
    w1, x1, y1, z1 = a.T
    w2, x2, y2, z2 = b.T
    return np.column_stack([w1 * w2 - x1 * x2 - y1 * y2 - z1 * z2,
                            w1 * x2 + x1 * w2 + y1 * z2 - z1 * y2,
                            w1 * y2 - x1 * z2 + y1 * w2 + z1 * x2,
                            w1 * z2 + x1 * y2 - y1 * x2 + z1 * w2])


def quat_rotate(q, v):
    """Each row of v turned by the unit quaternion in the same row of q."""
    w, r = q[:, :1], q[:, 1:]
    t = 2 * np.cross(r, v)
    return v + w * t + np.cross(r, t)


def tree_rotation(j, fall):
    """Each tree's turn: about its stem by a golden-angle step of its index,
    then, for a dying tree, toppling about a horizontal axis. The bundle's
    plane is the viewer's mirrored, so each turn's sign is the opposite of the
    viewer's."""
    angle = -fall * fall * math.pi * 0.48
    phi = j * GOLDEN
    topple = np.column_stack([np.cos(angle / 2), np.cos(phi) * np.sin(angle / 2),
                              np.sin(phi) * np.sin(angle / 2), np.zeros(len(j))])
    return quat_mul(topple, turn_z(j * GOLDEN))


def foliage_points(stand, st, k, quat, rgb, colour):
    """Each foliage cluster of the trees in state st (of species k), as the
    viewer's foliageVertex places them: a cluster's centre scales with the
    crown, the cluster by crown_scale alone, and no cluster rises above the
    tree's height. In species colour each is shaded by the light at its
    centre; otherwise it takes its tree's colour. quat and rgb are the trees'
    rotations and colours."""
    cl = stand.species[k]["clusters"]
    cu, cr, ca, cw, tone = (np.asarray(cl[v], dtype=float)
                            for v in ("u", "r", "a", "s", "tone"))
    grow = st["grow"]
    cs, h = st["crown"] * grow, st["size"] * grow
    seen = h > 0
    j, quat, rgb, cs, h = st["tree"][seen], quat[seen], rgb[seen], cs[seen], h[seen]
    n, m = len(j), len(cu)
    u = np.minimum(cu[None, :], 1 - FLAT * cw[None, :] * (cs / h)[:, None])
    local = np.stack([cr * np.cos(ca) * cs[:, None], cr * np.sin(ca) * cs[:, None],
                      u * h[:, None]], axis=-1)
    q = np.repeat(quat, m, axis=0)
    centre = np.column_stack([np.repeat(stand.x[j], m), np.repeat(stand.y[j], m),
                              np.zeros(n * m)]) + quat_rotate(q, local.reshape(-1, 3))
    if colour == "species":
        light = stand.light_at(st["f"] + st["w"], (u * h[:, None]).ravel())
        col = np.repeat(rgb, m, axis=0) * (shade_of(light) * np.tile(tone, n))[:, None]
    else:
        col = np.repeat(rgb, m, axis=0)
    return {"tree": np.repeat(j, m), "cluster": np.tile(np.arange(m), n),
            "centre": centre, "rotation": quat_mul(q, turn_z(np.tile(ca, n))),
            "size": (cw[None, :] * cs[:, None]).ravel(), "colour": col}


# ---- scene ------------------------------------------------------------------

def material(name, colour=None, attribute=None, roughness=0.8):
    """A diffuse material, its colour fixed or read from the instancing point."""
    m = bpy.data.materials.new(name)
    nt = m.node_tree
    bsdf = nt.nodes["Principled BSDF"]
    bsdf.inputs["Roughness"].default_value = roughness
    if attribute:
        a = nt.nodes.new("ShaderNodeAttribute")
        a.attribute_type = "INSTANCER"
        a.attribute_name = attribute
        nt.links.new(a.outputs["Color"], bsdf.inputs["Base Color"])
    else:
        bsdf.inputs["Base Color"].default_value = (*colour, 1)
    return m


def blob(name):
    """A foliage cluster: an icosphere of 80 faces and unit radius, drawn
    flat. The viewer draws the same clusters with 20 faces."""
    bm = bmesh.new()
    bmesh.ops.create_icosphere(bm, subdivisions=2, radius=1.0)
    mesh = bpy.data.meshes.new(name)
    bm.to_mesh(mesh)
    bm.free()
    return mesh


def lathe(name, u, r, segments=16):
    """A solid crown: the profile (relative radius r against relative height
    u) turned about the z axis, unit height, base at the origin."""
    u, r = np.asarray(u, float), np.asarray(r, float)
    a = np.linspace(0, 2 * math.pi, segments, endpoint=False)
    verts = [(ri * math.cos(t), ri * math.sin(t), ui) for ui, ri in zip(u, r) for t in a]
    faces = []
    for i in range(len(u) - 1):
        for s in range(segments):
            p, q = i * segments + s, i * segments + (s + 1) % segments
            faces.append((p, q, q + segments, p + segments))
    mesh = bpy.data.meshes.new(name)
    mesh.from_pydata(verts, [], faces)
    mesh.validate()
    for poly in mesh.polygons:
        poly.use_smooth = True
    return mesh


def cylinder(name, r_bottom, r_top, segments, cap):
    """A unit-height cylinder, base at the origin."""
    a = np.linspace(0, 2 * math.pi, segments, endpoint=False)
    verts = [(r_bottom * math.cos(t), r_bottom * math.sin(t), 0) for t in a] + \
            [(r_top * math.cos(t), r_top * math.sin(t), 1) for t in a]
    faces = [(s, (s + 1) % segments, segments + (s + 1) % segments, segments + s)
             for s in range(segments)]
    if cap:
        faces.append(tuple(range(segments - 1, -1, -1)))
        faces.append(tuple(range(segments, 2 * segments)))
    mesh = bpy.data.meshes.new(name)
    mesh.from_pydata(verts, [], faces)
    mesh.validate()
    return mesh


def template(name, mesh, mat, collection):
    obj = bpy.data.objects.new(name, mesh)
    mesh.materials.append(mat)
    collection.objects.link(obj)
    obj.hide_render = True
    return obj


def instancer_tree(name, parts):
    """Geometry nodes: on every point, each part's object, scaled by the
    point's vector attribute of that part's name and turned by `rotation`."""
    ng = bpy.data.node_groups.new(name, "GeometryNodeTree")
    ng.interface.new_socket("Geometry", in_out="INPUT", socket_type="NodeSocketGeometry")
    ng.interface.new_socket("Geometry", in_out="OUTPUT", socket_type="NodeSocketGeometry")
    nodes, links = ng.nodes, ng.links
    gin = nodes.new("NodeGroupInput")
    gout = nodes.new("NodeGroupOutput")
    join = nodes.new("GeometryNodeJoinGeometry")
    rot = nodes.new("GeometryNodeInputNamedAttribute")
    rot.data_type = "QUATERNION"
    rot.inputs["Name"].default_value = "rotation"
    for attr, obj in parts:
        info = nodes.new("GeometryNodeObjectInfo")
        info.inputs["Object"].default_value = obj
        scale = nodes.new("GeometryNodeInputNamedAttribute")
        scale.data_type = "FLOAT_VECTOR"
        scale.inputs["Name"].default_value = attr
        inst = nodes.new("GeometryNodeInstanceOnPoints")
        links.new(gin.outputs[0], inst.inputs["Points"])
        links.new(info.outputs["Geometry"], inst.inputs["Instance"])
        links.new(rot.outputs["Attribute"], inst.inputs["Rotation"])
        links.new(scale.outputs["Attribute"], inst.inputs["Scale"])
        links.new(inst.outputs["Instances"], join.inputs["Geometry"])
    links.new(join.outputs["Geometry"], gout.inputs[0])
    return ng


class Scene:
    def __init__(self, stand, args):
        self.stand = stand
        self.args = args
        self.colour = args.colour
        self.solid = args.crowns == "solid"
        if self.colour not in ("species", "light", "height") and \
                self.colour not in stand.extras:
            offered = ", ".join(["species", "light", "height", *stand.extras])
            sys.exit(f"--colour {self.colour}: not in the bundle; it offers {offered}")
        self.build()

    def build(self):
        s = self.stand
        bpy.ops.wm.read_factory_settings(use_empty=True)
        scene = bpy.context.scene
        self.scene = scene
        side = s.side
        parts = bpy.data.collections.new("parts")
        scene.collection.children.link(parts)
        stand = bpy.data.collections.new("stand")
        scene.collection.children.link(stand)

        coloured = material("tree", attribute="colour")
        bark = material("bark", colour=hex_rgb(BARK))
        self.points = []
        self.foliage = []

        def cloud(name, parts_k):
            obj = bpy.data.objects.new(name, bpy.data.meshes.new(name))
            stand.objects.link(obj)
            mod = obj.modifiers.new("instances", "NODES")
            mod.node_group = instancer_tree(name, parts_k)
            return obj

        for k, sp in enumerate(s.species):
            if s.crowned:
                stem = template(f"stem {k + 1}", cylinder(f"stem {k + 1}", 0.5, 0.32, 7, False),
                                bark, parts)
                if self.solid:
                    crown = template(f"crown {k + 1}",
                                     lathe(f"crown {k + 1}", sp["profile"]["u"],
                                           sp["profile"]["r"]), coloured, parts)
                    self.points.append(cloud(f"species {k + 1}",
                                             [("crown", crown), ("stem", stem)]))
                else:
                    self.points.append(cloud(f"species {k + 1}", [("stem", stem)]))
                    cluster = template(f"cluster {k + 1}", blob(f"cluster {k + 1}"),
                                       coloured, parts)
                    self.foliage.append(cloud(f"foliage {k + 1}", [("blob", cluster)]))
            else:
                disc = template(f"disc {k + 1}", cylinder(f"disc {k + 1}", 0.5, 0.5, 24, True),
                                coloured, parts)
                self.points.append(cloud(f"species {k + 1}", [("stem", disc)]))

        # The patch's copies, which share its trees.
        for a in range(-self.args.tiles, self.args.tiles + 1):
            for b in range(-self.args.tiles, self.args.tiles + 1):
                if a == 0 and b == 0:
                    continue
                e = bpy.data.objects.new(f"tile {a} {b}", None)
                e.instance_type = "COLLECTION"
                e.instance_collection = stand
                e.location = (a * side, b * side, 0)
                scene.collection.objects.link(e)

        extent = side * (2 * self.args.tiles + 1)
        ground_mesh = bpy.data.meshes.new("ground")
        h = extent / 2
        ground_mesh.from_pydata([(-h, -h, 0), (h, -h, 0), (h, h, 0), (-h, h, 0)], [],
                                [(0, 1, 2, 3)])
        self.ground_mat = material("ground", colour=hex_rgb(GROUND_PLAIN), roughness=1)
        ground_mesh.materials.append(self.ground_mat)
        scene.collection.objects.link(bpy.data.objects.new("ground", ground_mesh))

        self.lighting(scene)
        self.camera(scene)
        self.label = None if self.args.no_label else self.year_label(scene)
        self.render_settings(scene)

    def lighting(self, scene):
        """A sun and the sky it sits in light the stand; the camera sees a pale
        backdrop rather than the sky, as the viewer's page does."""
        world = bpy.data.worlds.new("sky")
        scene.world = world
        nt = world.node_tree
        elevation, azimuth = math.radians(40), math.radians(35)
        sky = nt.nodes.new("ShaderNodeTexSky")
        sky.sky_type = "MULTIPLE_SCATTERING"
        sky.sun_elevation = elevation
        sky.sun_rotation = azimuth
        sky.sun_disc = False
        lit = nt.nodes["Background"]
        lit.inputs["Strength"].default_value = self.args.sky
        nt.links.new(sky.outputs["Color"], lit.inputs["Color"])
        seen = nt.nodes.new("ShaderNodeBackground")
        seen.inputs["Color"].default_value = (*hex_rgb(BACKDROP), 1)
        path = nt.nodes.new("ShaderNodeLightPath")
        mix = nt.nodes.new("ShaderNodeMixShader")
        nt.links.new(path.outputs["Is Camera Ray"], mix.inputs["Fac"])
        nt.links.new(lit.outputs[0], mix.inputs[1])
        nt.links.new(seen.outputs[0], mix.inputs[2])
        nt.links.new(mix.outputs[0], nt.nodes["World Output"].inputs["Surface"])
        sun = bpy.data.lights.new("sun", "SUN")
        sun.energy = self.args.sun
        sun.angle = math.radians(2)
        sun.color = tuple(hex_rgb("#fff6e2"))
        obj = bpy.data.objects.new("sun", sun)
        # A sun lamp shines down its own -z: aim it from the sky's sun.
        obj.rotation_euler = (math.pi / 2 - elevation, 0, azimuth + math.pi / 2)
        scene.collection.objects.link(obj)
        # The viewer's palette as it is, not a film look's.
        scene.view_settings.view_transform = "Standard"

    def camera(self, scene):
        s = self.stand
        side, top = s.side, s.top
        cam = bpy.data.cameras.new("camera")
        cam.lens = 35
        cam.clip_end = side * 50
        obj = bpy.data.objects.new("camera", cam)
        scene.collection.objects.link(obj)
        scene.camera = obj
        target = bpy.data.objects.new("target", None)
        scene.collection.objects.link(target)
        track = obj.constraints.new("TRACK_TO")
        track.target = target
        track.track_axis = "TRACK_NEGATIVE_Z"
        track.up_axis = "UP_Y"
        # Outside the tiled copies, looking down over the canopy.
        reach = side * (self.args.tiles + 0.5)
        if s.crowned:
            target.location = (0, 0, top * 0.3)
            self.cam_radius = reach + side * 0.9
            self.cam_height = top * 0.9 + reach * 0.75
        else:
            # A stem map is seen from almost directly above.
            target.location = (0, 0, 0)
            self.cam_radius = side * 0.3
            self.cam_height = side * 1.4
        self.cam = obj

    def year_label(self, scene):
        curve = bpy.data.curves.new("year", "FONT")
        curve.size = 0.04
        curve.align_x = "LEFT"
        obj = bpy.data.objects.new("year", curve)
        obj.parent = self.cam
        aspect = self.width() / self.height()
        # Lower left of the view, 1 m in front of a 35 mm lens on a 36 mm sensor.
        half_w = 0.5 * 36 / 35
        obj.location = (-half_w * 0.9, -half_w / aspect * 0.85, -1)
        m = bpy.data.materials.new("label")
        nt = m.node_tree
        nt.nodes.remove(nt.nodes["Principled BSDF"])
        em = nt.nodes.new("ShaderNodeEmission")
        # Light over a canopy, dark over a stem map's bare ground.
        ink = (1, 1, 1) if self.stand.crowned else tuple(hex_rgb("#2b3328"))
        em.inputs["Color"].default_value = (*ink, 1)
        em.inputs["Strength"].default_value = 1.5
        nt.links.new(em.outputs[0], nt.nodes["Material Output"].inputs["Surface"])
        curve.materials.append(m)
        scene.collection.objects.link(obj)
        return curve

    def width(self):
        return int(self.args.resolution.lower().split("x")[0])

    def height(self):
        return int(self.args.resolution.lower().split("x")[1])

    def render_settings(self, scene):
        r = scene.render
        r.resolution_x, r.resolution_y = self.width(), self.height()
        r.resolution_percentage = 100
        r.fps = self.args.fps
        # The frame handler rebuilds meshes; rendering from Blender's window
        # must not let the interface read them meanwhile.
        r.use_lock_interface = True
        if self.args.engine == "cycles":
            import addon_utils
            addon_utils.enable("cycles", default_set=True)
            r.engine = "CYCLES"
            scene.cycles.samples = self.args.samples
            scene.cycles.use_denoising = True
        else:
            r.engine = "BLENDER_EEVEE"
            scene.eevee.taa_render_samples = self.args.samples

    # -- time ------------------------------------------------------------------

    def frames(self):
        """Film frames, and the model frame (fractional) each shows."""
        s = self.stand
        if self.args.still is not None:
            return [s.frame_at(self.args.still)]
        y0, y1 = self.args.years or (s.times[0], s.times[-1])
        n = max(2, int(round(self.args.seconds * self.args.fps)))
        # Even in years: the run's last frame interval can be shorter.
        return [s.frame_at(y) for y in np.linspace(y0, y1, n)]

    def show(self, t, turn):
        """Draw the stand at fractional model frame t, the camera `turn` of
        the way round its orbit."""
        s = self.stand
        for k, obj in enumerate(self.points):
            st = s.state(t, k)
            rot, rgb = self.fill(obj.data, st, k)
            if self.foliage:
                self.fill_foliage(self.foliage[k].data, st, k, rot, rgb)
        if s.crowned:
            light = float(s.light_at(t, 0.0))
            col = ramp(RAMP_GROUND, [light])[0]
        else:
            col = hex_rgb(GROUND_PLAIN)
        bsdf = self.ground_mat.node_tree.nodes["Principled BSDF"]
        bsdf.inputs["Base Color"].default_value = (*col, 1)
        a = math.radians(-35 + self.args.orbit * turn)
        self.cam.location = (self.cam_radius * math.cos(a), self.cam_radius * math.sin(a),
                             self.cam_height)
        if self.label is not None:
            year = float(np.interp(t, np.arange(s.n_frames), s.times))
            self.label.body = f"year {year:.0f}"

    def fill(self, mesh, st, k):
        s = self.stand
        j = st["tree"]
        n = len(j)
        grow = st["grow"].copy()
        fall = st["fall"].copy()
        if not s.crowned:
            # A stem disc shrinks away rather than falling.
            grow = np.where(fall > 0, 1 - fall, grow)
            fall[:] = 0
        mesh.clear_geometry()
        mesh.vertices.add(n)
        co = np.column_stack([s.x[j], s.y[j], np.zeros(n)])
        mesh.vertices.foreach_set("co", co.ravel())
        quat = tree_rotation(j, fall)
        self.attribute(mesh, "rotation", "QUATERNION", quat)
        sd, h = st["stem"] * grow, st["size"] * grow
        if s.crowned:
            if self.solid:
                cs = st["crown"] * grow
                self.attribute(mesh, "crown", "FLOAT_VECTOR", np.column_stack([cs, cs, h]))
            self.attribute(mesh, "stem", "FLOAT_VECTOR", np.column_stack([sd, sd, h]))
        else:
            self.attribute(mesh, "stem", "FLOAT_VECTOR",
                           np.column_stack([sd, sd, np.full(n, DISC) * grow]))
        rgb = tree_colours(s, st, k, self.colour, self.solid) if n else np.zeros((0, 3))
        self.attribute(mesh, "colour", "FLOAT_COLOR",
                       np.column_stack([rgb, np.ones(n)]) if n else np.zeros((0, 4)))
        mesh.update()
        return quat, rgb

    def fill_foliage(self, mesh, st, k, quat, rgb):
        """One point per foliage cluster of each tree (foliage_points())."""
        p = foliage_points(self.stand, st, k, quat, rgb, self.colour)
        n = len(p["size"])
        mesh.clear_geometry()
        mesh.vertices.add(n)
        mesh.vertices.foreach_set("co", p["centre"].ravel())
        self.attribute(mesh, "rotation", "QUATERNION", p["rotation"])
        self.attribute(mesh, "blob", "FLOAT_VECTOR",
                       np.column_stack([p["size"], p["size"], FLAT * p["size"]]))
        self.attribute(mesh, "colour", "FLOAT_COLOR", np.column_stack([p["colour"], np.ones(n)]))
        mesh.update()

    @staticmethod
    def attribute(mesh, name, kind, values):
        a = mesh.attributes.new(name, kind, "POINT")
        key = {"FLOAT_COLOR": "color", "FLOAT_VECTOR": "vector"}.get(kind, "value")
        a.data.foreach_set(key, np.ascontiguousarray(values, dtype=np.float32).ravel())


# ---- driving it ---------------------------------------------------------------

def dump(stand, path):
    """Every drawn tree at each whole and half model frame (0-based, so a
    tree growing in or falling shows at a half frame), as the scene draws it."""
    with open(path, "w") as f:
        cols = ["t", "tree", "size", "stem_diameter", "grow", "fall"] + \
            (["crown_scale"] if stand.crowned else [])
        f.write(",".join(cols) + "\n")
        for t in np.arange(0, stand.n_frames - 0.75, 0.5):
            st = stand.state(float(t))
            # A tree due next frame is listed at grow 0, which draws nothing.
            seen = st["grow"] > 0
            n = int(seen.sum())
            vals = [np.full(n, t), st["tree"][seen] + 1, st["size"][seen],
                    st["stem"][seen], st["grow"][seen], st["fall"][seen]] + \
                ([st["crown"][seen]] if stand.crowned else [])
            for row in zip(*vals):
                f.write(f"{row[0]:g},{int(row[1])}," +
                        ",".join(f"{v:.9g}" for v in row[2:]) + "\n")


def dump_foliage(stand, path):
    """Every foliage cluster at each whole model frame, as the scene places
    it. At a whole frame every tree drawn is standing whole."""
    with open(path, "w") as f:
        f.write("t,tree,cluster,x,y,z,size\n")
        for t in range(stand.n_frames):
            for k in range(len(stand.species)):
                st = stand.state(float(t), k)
                n = len(st["tree"])
                p = foliage_points(stand, st, k, tree_rotation(st["tree"], st["fall"]),
                                   np.zeros((n, 3)), "height")
                for row in zip(p["tree"] + 1, p["cluster"] + 1, *p["centre"].T, p["size"]):
                    f.write(f"{t},{int(row[0])},{int(row[1])}," +
                            ",".join(f"{v:.9g}" for v in row[2:]) + "\n")


def main():
    args = parse_args(sys.argv)
    stand = Stand(args.stand)
    if args.dump:
        dump(stand, args.dump)
        return
    if args.dump_foliage:
        if not stand.crowned:
            sys.exit("--dump-foliage: the stand has no crowns")
        dump_foliage(stand, args.dump_foliage)
        return
    film = Scene(stand, args)
    frames = film.frames()
    scene = film.scene
    scene.frame_start, scene.frame_end = 1, len(frames)

    def on_frame(sc, *_):
        i = min(max(sc.frame_current, 1), len(frames)) - 1
        film.show(frames[i], i / max(len(frames) - 1, 1))

    bpy.app.handlers.frame_change_pre.clear()
    bpy.app.handlers.frame_change_pre.append(on_frame)
    scene.frame_set(1)
    if not args.out:
        return
    out = os.path.abspath(args.out)
    image = scene.render.image_settings
    if args.still is not None:
        image.file_format = "PNG"
        scene.render.filepath = out
        bpy.ops.render.render(write_still=True)
    elif out.lower().endswith((".mp4", ".mov", ".mkv")):
        image.media_type = "VIDEO"
        image.file_format = "FFMPEG"
        ff = scene.render.ffmpeg
        ff.format = "MPEG4"
        ff.codec = "H264"
        ff.constant_rate_factor = "HIGH"
        scene.render.filepath = out
        scene.render.use_file_extension = False
        bpy.ops.render.render(animation=True)
    else:
        image.file_format = "PNG"
        scene.render.filepath = out if "#" in out else os.path.join(out, "frame-####")
        bpy.ops.render.render(animation=True)


if __name__ == "__main__":
    main()
