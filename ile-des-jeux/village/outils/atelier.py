"""The workshop of the village: small tools to model with Blender (bpy), bake real light, and write one light file.

Three kinds of things:
  murs    big flat faces (walls). Light goes into a picture (lumiere-murs.webp), one place per face.
  petits  everything small or cut into small faces (tiles, shutters, benches…). Light goes into the colour of each corner.
  mobiles things that move or are repeated (wheel, trees, hens). They keep their normals; the page lights them.
Blender axes: x east, y NORTH, z up. The page: x east, y up, z SOUTH. ecrire() turns one into the other.
"""
import functools, gzip, json, math, struct
import bpy, bmesh
import numpy as np
from mathutils import Matrix, Vector, Euler, noise

pi = math.pi


def lin(c):
    c = c.lstrip('#')
    f = lambda u: u / 12.92 if u <= 0.04045 else ((u + 0.055) / 1.055) ** 2.4
    return [f(int(c[i:i + 2], 16) / 255) for i in (0, 2, 4)]


def nuance(c, k):
    """The same colour, k times lighter (or darker below 1)."""
    c = c.lstrip('#')
    return '#' + ''.join('%02x' % max(0, min(255, round(int(c[i:i + 2], 16) * k))) for i in (0, 2, 4))


def T(x=0, y=0, z=0, rz=0, rx=0, ry=0):
    return Matrix.Translation((x, y, z)) @ Euler((rx, ry, rz)).to_matrix().to_4x4()


def _petit(faire):
    """A shape made once by Blender, kept as plain lists: points and faces."""
    bm = bmesh.new(); faire(bm); bm.verts.index_update(); r = np.array([v.co[:] for v in bm.verts]), [[v.index for v in f.verts] for f in bm.faces]; bm.free(); return r


@functools.lru_cache(maxsize=None)
def f_boite(lx, ly, lz, rond, coupe, seg):
    def faire(bm):
        bmesh.ops.create_cube(bm, size=1, matrix=Matrix.Diagonal((lx, ly, lz, 1)))
        if coupe:
            for ax, long in enumerate((lx, ly, lz)):
                n = int(long / coupe)
                for k in range(1, n + 1):
                    co = [0, 0, 0]; no = [0, 0, 0]; co[ax] = -long / 2 + long * k / (n + 1); no[ax] = 1
                    bmesh.ops.bisect_plane(bm, geom=bm.verts[:] + bm.edges[:] + bm.faces[:], plane_co=co, plane_no=no)
        if rond:
            bm.normal_update(); bmesh.ops.bevel(bm, geom=[e for e in bm.edges if e.calc_face_angle(0) > .5], offset=min(rond, min(lx, ly, lz) * .45), segments=seg, affect='EDGES', profile=.5, clamp_overlap=True)
    return _petit(faire)


@functools.lru_cache(maxsize=None)
def f_cone(n, r1, r2, h, bouts=True): return _petit(lambda bm: bmesh.ops.create_cone(bm, cap_ends=bouts, cap_tris=False, segments=n, radius1=r1, radius2=r2, depth=h))


@functools.lru_cache(maxsize=None)
def f_boule(sub): return _petit(lambda bm: bmesh.ops.create_icosphere(bm, subdivisions=sub, radius=1))


@functools.lru_cache(maxsize=None)
def police():
    """The letters of the site (Baloo 2, OFL), bold, turned into a file Blender can read. Needs: pip install fonttools brotli."""
    import os, tempfile
    from fontTools.ttLib import TTFont
    from fontTools.varLib.instancer import instantiateVariableFont
    f = TTFont(os.path.join(os.path.dirname(os.path.abspath(__file__)), '../../lib/baloo2-latin.woff2')); f.flavor = None; f = instantiateVariableFont(f, {'wght': 700}); p = os.path.join(tempfile.mkdtemp(), 'baloo.ttf'); f.save(p); return bpy.data.fonts.load(p)


@functools.lru_cache(maxsize=None)
def f_texte(s, taille, ep, gras):
    cu = bpy.data.curves.new('t', 'FONT'); cu.body, cu.size, cu.extrude, cu.align_x, cu.align_y, cu.resolution_u, cu.offset = s, taille * 1.12, ep / 2, 'CENTER', 'CENTER', 2, gras * .2; cu.font = police()
    ob = bpy.data.objects.new('t', cu); bpy.context.scene.collection.objects.link(ob); me = bpy.data.meshes.new_from_object(ob.evaluated_get(bpy.context.evaluated_depsgraph_get()))
    P = np.array([v.co[:] for v in me.vertices]); P[:, 1] -= (P[:, 1].min() + P[:, 1].max()) / 2 if not set(s) & set('ÉÈÀgjpqy') else taille * .22; r = P, [list(p.vertices) for p in me.polygons]; bpy.data.objects.remove(ob); bpy.data.meshes.remove(me); return r


r4 = lambda *a: [round(float(v), 4) for v in a]


class Tas:
    """A heap of painted faces, kept as lists. `ici` is the current frame: everything is placed relative to it."""

    def __init__(self): self.v, self.f, self.c, self.n, self.ici, self.sens = [], [], [], 0, Matrix.Identity(4), set()      # sens: faces already turned the right way

    def met(self, P, faces, c, m=None):
        """Points P (n x 3), their faces, one colour (or one for each face)."""
        M = np.array(self.ici if m is None else self.ici @ m); P = np.asarray(P, float); self.v.append(P @ M[:3, :3].T + M[:3, 3]); o = self.n; self.n += len(P); i0 = len(self.f)
        self.f.extend([[i + o for i in f] for f in faces]); self.c.extend([c] * len(faces) if isinstance(c, str) else c); return i0

    def face(self, pts, c): self.sens.add(self.met([tuple(p) for p in pts], [range(len(pts))], c))

    def boite(self, c, x, y, z, lx, ly, lz, rz=0, rx=0, ry=0, rond=0.0, coupe=0, seg=1):
        """A box standing on z, centred in x, y. rond: rounded edges. coupe: cut every `coupe` metres (so light can change along it)."""
        self.met(*f_boite(*r4(lx, ly, lz, rond, coupe), seg), c, T(x, y, z + lz / 2, rz, rx, ry))

    def cyl(self, c, x, y, z, r, h, n=10, r2=None, rz=0, rx=0, ry=0): self.met(*f_cone(n, *r4(r, r if r2 is None else max(r2, 1e-3), h)), c, T(x, y, z + h / 2, rz, rx, ry))

    def tube(self, c, a, b, r, r2=None, n=6, bouts=True):
        a, b = Vector(a), Vector(b); d = b - a; q = Vector((0, 0, 1)).rotation_difference(d.normalized()); self.met(*f_cone(n, *r4(r, r if r2 is None else max(r2, 1e-3), d.length), bouts), c, Matrix.Translation((a + b) / 2) @ q.to_matrix().to_4x4())

    def boule(self, c, x, y, z, r, sub=1, ex=1, ey=1, ez=1, rz=0, bosse=0.0):
        P, F = f_boule(sub)
        if bosse: P = np.array([p * (1 + bosse * noise.noise(Vector(p) * 1.7 + Vector((x * 3.1, y * 2.3, z)))) for p in P])
        self.met(P * r, F, c, T(x, y, z, rz) @ Matrix.Diagonal((ex, ey, ez, 1)))

    def tore(self, c, x, y, z, R, r, n=18, m=6, rx=0, ry=0, rz=0):
        P = [((R + r * math.cos(b)) * math.cos(a), (R + r * math.cos(b)) * math.sin(a), r * math.sin(b)) for a in (2 * pi * i / n for i in range(n)) for b in (2 * pi * j / m for j in range(m))]
        self.met(P, [(i * m + j, (i + 1) % n * m + j, (i + 1) % n * m + (j + 1) % m, i * m + (j + 1) % m) for i in range(n) for j in range(m)], c, T(x, y, z, rz, rx, ry))

    def prisme(self, c, pts, ep, x=0, y=0, z=0, rx=0, ry=0, rz=0):
        """A flat shape standing up (points x, z; seen from -y), ep thick."""
        n = len(pts); self.met([(p, -ep / 2, q) for p, q in pts] + [(p, ep / 2, q) for p, q in pts], [list(range(n)), list(range(2 * n - 1, n - 1, -1))] + [(k, k + n, (k + 1) % n + n, (k + 1) % n) for k in range(n)], c, T(x, y, z, rz, rx, ry))

    def lathe(self, c, prof, x=0, y=0, z=0, n=14, cols=None):
        """A turned shape: prof = [(radius, height)…] from the bottom up."""
        P = [(r * math.cos(2 * pi * i / n), r * math.sin(2 * pi * i / n), h) for r, h in prof for i in range(n)]; K = len(prof) - 1; F = [(k * n + i, k * n + (i + 1) % n, (k + 1) * n + (i + 1) % n, (k + 1) * n + i) for k in range(K) for i in range(n)] + [range(K * n, K * n + n), range(n - 1, -1, -1)]
        self.met(P, F, [(cols or [c] * (K + 1))[k] for k in range(K) for i in range(n)] + [cols[-1] if cols else c, cols[0] if cols else c], T(x, y, z))

    def texte(self, c, s, x, y, z, taille, ep=0.05, gras=0.02, rz=0): i = self.met(*f_texte(s, taille, ep, gras), c, T(x, y, z, rz) @ T(rx=pi / 2)); self.sens.update(range(i, len(self.f)))

    def objet(self, nom, ferme=True, lisse=False):
        me = bpy.data.meshes.new(nom); me.from_pydata(np.concatenate(self.v).tolist(), [], [list(f) for f in self.f]); bm = bmesh.new(); bm.from_mesh(me); col = bm.loops.layers.float_color.new('Col'); memo = {}
        for f, c in zip(bm.faces, self.c):
            q = memo.get(c) or memo.setdefault(c, lin(c) + [1.0])
            for l in f.loops: l[col] = q
        if ferme: bmesh.ops.recalc_face_normals(bm, faces=[f for i, f in enumerate(bm.faces) if i not in self.sens])
        bm.to_mesh(me); bm.free(); me.materials.append(matiere())
        me.polygons.foreach_set('use_smooth', [lisse] * len(me.polygons)); ob = bpy.data.objects.new(nom, me); bpy.context.scene.collection.objects.link(ob); return ob


_M = {}


def matiere(nom='peint'):
    """Blender's paint: the colour of each corner, matt."""
    if nom not in _M:
        m = _M[nom] = bpy.data.materials.new(nom); m.use_nodes = True; nt = m.node_tree
        b = next(n for n in nt.nodes if n.type == 'BSDF_PRINCIPLED'); a = nt.nodes.new('ShaderNodeVertexColor'); a.layer_name = 'Col'
        nt.links.new(a.outputs['Color'], b.inputs['Base Color']); b.inputs['Roughness'].default_value = 1.0
        for k in ('Specular IOR Level',):
            if k in b.inputs: b.inputs[k].default_value = 0.0
    return _M[nom]


def blanc():
    m = bpy.data.materials.new('blanc'); m.use_nodes = True; b = next(n for n in m.node_tree.nodes if n.type == 'BSDF_PRINCIPLED'); b.inputs['Base Color'].default_value = (.8, .8, .8, 1); b.inputs['Roughness'].default_value = 1.0; b.inputs['Specular IOR Level'].default_value = 0.0; return m


# ---------- the light ----------
def lumiere(soleil=3.0, ciel=0.62, spp=48):
    s = bpy.context.scene; s.render.engine = 'CYCLES'; s.cycles.device = 'CPU'; s.cycles.samples = spp; s.cycles.max_bounces = 4; s.cycles.diffuse_bounces = 3
    s.cycles.use_adaptive_sampling = False; s.cycles.sample_clamp_indirect = 3
    w = bpy.data.worlds.new('ciel'); s.world = w; w.use_nodes = True; b = w.node_tree.nodes['Background']; b.inputs[0].default_value = (0.74, 0.87, 1.0, 1); b.inputs[1].default_value = ciel
    l = bpy.data.lights.new('soleil', 'SUN'); l.energy = soleil; l.color = (1.0, 0.92, 0.78); l.angle = 0.05
    o = bpy.data.objects.new('soleil', l); s.collection.objects.link(o); o.rotation_euler = SOLEIL.to_track_quat('Z', 'Y').to_euler(); return o


SOLEIL = Vector((-0.62, -0.62, 0.92)).normalized()      # towards the sun: south-west, the middle of the afternoon


def seul(ob):
    bpy.ops.object.select_all(action='DESELECT'); ob.select_set(True); bpy.context.view_layer.objects.active = ob


def cuire_image(ob, L, H, marge=6, im=None):
    """Bakes the light received by ob (its colour set aside) into a picture; returns it as rows of numbers, bottom row first."""
    suite = im is not None
    if not suite: im = bpy.data.images.new('lum_' + ob.name, L, H, float_buffer=True, alpha=False); im.colorspace_settings.name = 'Non-Color'
    m = ob.data.materials[0].copy(); ob.data.materials[0] = m; n = m.node_tree.nodes.new('ShaderNodeTexImage'); n.image = im; m.node_tree.nodes.active = n
    r = bpy.context.scene.render.bake; r.use_pass_direct = r.use_pass_indirect = True; r.use_pass_color = False; r.margin = marge; r.use_clear = not suite; r.target = 'IMAGE_TEXTURES'
    seul(ob); bpy.ops.object.bake(type='DIFFUSE'); a = np.empty(L * H * 4, dtype=np.float32); im.pixels.foreach_get(a); return a.reshape(H, L, 4)[:, :, :3], im


def terne(ob, k=.4):
    """While the walls are baked, the grass sends back a quieter green: else every shaded wall turns olive."""
    m = ob.data.materials[0].copy(); nt = m.node_tree; b = next(n for n in nt.nodes if n.type == 'BSDF_PRINCIPLED'); l = b.inputs['Base Color'].links[0]; s = l.from_socket; h = nt.nodes.new('ShaderNodeHueSaturation'); h.inputs['Saturation'].default_value = k; nt.links.new(s, h.inputs['Color']); nt.links.new(h.outputs['Color'], b.inputs['Base Color']); ob.data.materials[0] = m


def cuire_coins(vrai, creux=.1):
    """The light at each corner of each face. A corner often sits against another shape, in the dark: so the light is read on a copy
    whose faces are apart, drawn in a little towards their middle and lifted by a hair."""
    a = vrai.data; n = len(a.loops); lv = np.empty(n, dtype=np.int64); a.loops.foreach_get('vertex_index', lv); co = np.empty(len(a.vertices) * 3); a.vertices.foreach_get('co', co); q = co.reshape(-1, 3)[lv]
    nf = len(a.polygons); deb, tot = np.empty(nf, dtype=np.int64), np.empty(nf, dtype=np.int64); a.polygons.foreach_get('loop_start', deb); a.polygons.foreach_get('loop_total', tot); no = np.empty(nf * 3); a.polygons.foreach_get('normal', no); de = np.repeat(np.arange(nf), tot)
    c = np.zeros((nf, 3)); np.add.at(c, de, q); c /= tot[:, None]; d = c[de] - q; L = np.linalg.norm(d, axis=1, keepdims=True); q = q + d * np.minimum(.3, creux / np.maximum(L, 1e-6)) + no.reshape(-1, 3)[de] * .004
    me = bpy.data.meshes.new('cible'); me.from_pydata(q.tolist(), [], [list(range(s, s + t)) for s, t in zip(deb.tolist(), tot.tolist())]); me.materials.append(blanc()); ob = bpy.data.objects.new('cible', me); bpy.context.scene.collection.objects.link(ob)
    lum = me.color_attributes.new('Lum', 'FLOAT_COLOR', 'CORNER'); me.color_attributes.active_color = lum
    r = bpy.context.scene.render.bake; r.use_pass_direct = r.use_pass_indirect = True; r.use_pass_color = False; r.target = 'VERTEX_COLORS'
    seul(ob); bpy.ops.object.bake(type='DIFFUSE'); a = np.empty(len(me.loops) * 4, dtype=np.float32); me.color_attributes['Lum'].data.foreach_get('color', a); bpy.data.objects.remove(ob); return a.reshape(-1, 4)[:, :3]


def plancher(l, f):
    """Shade never goes to black: f is the least light, reached softly, a little cool like the sky."""
    m = l.max(1 if l.ndim == 2 else 2, keepdims=True); return l + ((m ** 4 + f ** 4) ** .25 - m) * np.array([.94, .97, 1.0], np.float32)


def image(a, chemin, echelle, flou=0.6, qualite=82):
    """Writes light as an 8-bit picture: the square root of light / echelle (the page does the reverse)."""
    from PIL import Image, ImageFilter
    v = (np.sqrt(np.clip(a[::-1] / echelle, 0, 1)) * 255 + 0.5).astype('uint8'); im = Image.fromarray(v, 'RGB')
    im = im.filter(ImageFilter.MedianFilter(3)) if flou else im
    im = im.filter(ImageFilter.GaussianBlur(flou)) if flou else im
    im.save(chemin, quality=qualite, method=6)


# ---------- the file ----------
class Fichier:
    """One binary file: a JSON heading, then the numbers. Positions on 16 bits, colours on 8, faces on 16 or 32."""

    def __init__(self):
        self.t, self.d = {'pieces': {}}, bytearray()

    def mets(self, a):
        while len(self.d) % 4:
            self.d.append(0)
        o = len(self.d); self.d += a.tobytes(); return o

    def piece(self, nom, me, couleurs, uv=None, normales=False, alpha=None, plus=None, tranche=None, vue=None):
        """me: a Blender mesh; couleurs: n corners x 3 (0 to 1, already the value to write)."""
        me.calc_loop_triangles(); nt = len(me.loop_triangles); tl = np.empty(nt * 3, dtype=np.int64); me.loop_triangles.foreach_get('loops', tl)
        lv = np.empty(len(me.loops), dtype=np.int64); me.loops.foreach_get('vertex_index', lv); co = np.empty(len(me.vertices) * 3, dtype=np.float64); me.vertices.foreach_get('co', co); co = co.reshape(-1, 3)
        P = co[lv][:, [0, 2, 1]]; P[:, 2] *= -1
        if vue is not None: m = vue[tl].reshape(-1, 3).max(1) > .004; tl = tl.reshape(-1, 3)[m].reshape(-1)      # a face without any light is against another one: nobody can see it
        if tranche: m = P[tl].reshape(-1, 3, 3)[:, :, 0].mean(1); tl = tl.reshape(-1, 3)[(m >= tranche[0]) & (m < tranche[1])].reshape(-1)
        bas, haut = P[tl].min(0), P[tl].max(0); P = np.clip(P, bas, haut); e = max((haut - bas).max(), 1e-6) / 65534; q = np.round((P - bas) / e).astype(np.uint16)
        C = np.clip(np.round(np.asarray(couleurs) * 255), 0, 255).astype(np.uint8); A = np.full((len(q), 1), 255, np.uint8) if alpha is None else np.clip(np.round(alpha * 255), 0, 255).astype(np.uint8).reshape(-1, 1)
        cle = [q.astype(np.int64), (C.astype(np.int64) + 1) // 3, A.astype(np.int64)]; info = dict(plus or {})      # nearly the same colour at the same place: one point
        if uv is not None:
            U = np.clip(np.round(uv * 65535), 0, 65535).astype(np.uint16); cle.append(U.astype(np.int64))
        if normales:
            N = np.empty(len(me.loops) * 3, dtype=np.float32); me.corner_normals.foreach_get('vector', N); N = N.reshape(-1, 3)[:, [0, 2, 1]]; N[:, 2] *= -1; N = np.round(N * 127).astype(np.int8); cle.append(N.astype(np.int64))
        _, un, inv = np.unique(np.concatenate(cle, 1), axis=0, return_index=True, return_inverse=True); inv = inv.reshape(-1); F = inv[tl]
        # points in the order the faces use them: squeezes better, draws faster
        vus, premier = np.unique(F, return_index=True); ordre = vus[np.argsort(premier)]; rang = np.empty(len(un), dtype=np.int64); rang[ordre] = np.arange(len(ordre)); F = rang[F]; un = un[ordre]; n = len(un)
        info.update(n=n, i=len(F), bas=[round(float(v), 5) for v in bas], e=float(e))
        q4 = np.zeros((n, 4), np.uint16); q4[:, :3] = q[un]; info['p'] = self.mets(q4); info['c'] = self.mets(np.concatenate([C[un], A[un]], 1))
        if uv is not None: info['u'] = self.mets(U[un])
        if normales:
            n4 = np.zeros((n, 4), np.int8); n4[:, :3] = N[un]; info['nn'] = self.mets(n4)
        info['f'] = self.mets(F.astype(np.uint16 if n < 65536 else np.uint32)); info['g'] = 0 if n < 65536 else 1
        self.t['pieces'][nom] = info; return n, len(F) // 3

    def ecrire(self, chemin):
        j = json.dumps(self.t, separators=(',', ':')).encode(); j += b' ' * (-(len(j) + 4) % 4); brut = struct.pack('<I', len(j)) + j + bytes(self.d)
        open(chemin + '.gz', 'wb').write(gzip.compress(brut, 9, mtime=0)); return len(brut)
