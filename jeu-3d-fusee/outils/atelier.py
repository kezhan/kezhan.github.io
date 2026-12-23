"""Atelier de modélisation pour « Mission fusée » (Blender en Python : pip install bpy).

Une Forme accumule des sommets coloriés et des faces ; on la remplit avec des solides de révolution (tour),
des boîtes, des tubes, des boules, des prismes, puis on en fait un objet Blender. Pas de texture : la couleur
est portée par les sommets, et le nom de la matière (peint, metal, verre, lum…) dit au jeu comment la rendre.
Repère Blender : z vers le haut, en mètres. (glTF tourne le tout : dans three.js le haut est +Y.)
"""
import math
import os

import bpy
from mathutils import Matrix, Vector

SORTIE = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'modeles'))
TAU = math.tau
I = Matrix.Identity(4)


def hexa(h):
    """'#rrggbb' (sRGB) -> couleur linéaire, comme l'attend glTF."""
    h = h.lstrip('#')
    def lin(c):
        c = c / 255.0
        return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4
    return tuple(lin(int(h[i:i + 2], 16)) for i in (0, 2, 4))


def mel(a, b, t):
    t = max(0.0, min(1.0, t))
    return tuple(a[i] + (b[i] - a[i]) * t for i in range(3))


def T(x=0, y=0, z=0):
    return Matrix.Translation((x, y, z))


def R(axe, deg):
    return Matrix.Rotation(math.radians(deg), 4, axe)


def E(x, y=None, z=None):
    y = x if y is None else y
    z = x if z is None else z
    return Matrix.Diagonal((x, y, z, 1))


def vers(a, b):
    """Matrice qui pose l'axe z local sur le segment a -> b (origine en a)."""
    a, b = Vector(a), Vector(b)
    d = (b - a).normalized()
    q = Vector((0, 0, 1)).rotation_difference(d)
    return T(*a) @ q.to_matrix().to_4x4()


def hasard(i, j=0, k=0):
    """Un nombre entre 0 et 1, toujours le même pour les mêmes entiers."""
    n = (i * 374761393 + j * 668265263 + k * 2147483647) & 0xffffffff
    n = ((n ^ (n >> 13)) * 1274126177) & 0xffffffff
    return ((n ^ (n >> 16)) & 0xffff) / 65535.0


def bruit(x, y, f=1.0, graine=0):
    """Bruit de valeur lissé, entre 0 et 1."""
    x, y = x * f, y * f
    i, j = math.floor(x), math.floor(y)
    u, v = x - i, y - j
    u, v = u * u * (3 - 2 * u), v * v * (3 - 2 * v)
    a, b = hasard(i, j, graine), hasard(i + 1, j, graine)
    c, d = hasard(i, j + 1, graine), hasard(i + 1, j + 1, graine)
    return a + (b - a) * u + (c - a) * v + (a - b - c + d) * u * v


class Forme:
    def __init__(s):
        s.v, s.c, s.f, s.m = [], [], [], []

    def som(s, p, c):
        s.v.append((float(p[0]), float(p[1]), float(p[2]))); s.c.append(c)
        return len(s.v) - 1

    def face(s, idx, mat='peint'):
        s.f.append(tuple(idx)); s.m.append(mat)

    def facettes(s, f0):
        """Les faces ajoutées depuis f0 ne partagent plus leurs sommets : arêtes vives."""
        for i in range(f0, len(s.f)):
            s.f[i] = tuple(s.som(s.v[j], s.c[j]) for j in s.f[i])

    def peins(s, fn, v0=0):
        for i in range(v0, len(s.v)):
            s.c[i] = fn(s.v[i], s.c[i])

    def tour(s, profil, n=24, mat='peint', M=I, a0=0.0, a1=TAU, plat=False, seuil=32):
        """Solide de révolution autour de z. profil : [(r, z[, couleur])], parcouru dans le sens trigonométrique
        du plan (r, z) (monter par l'extérieur). Un point répété ou un angle vif coupe le lissage."""
        pts, c = [], None
        for p in profil:
            if len(p) > 2: c = p[2]
            pts.append((p[0], p[1], c))
        ferme = abs((a1 - a0) - TAU) < 1e-6
        k = n if ferme else n + 1
        f0 = len(s.f)
        ann, segs = [], []
        def anneau(p):
            r, z, col = p
            if r < 1e-7: ann.append([s.som(M @ Vector((0, 0, z)), col)])
            else: ann.append([s.som(M @ Vector((r * math.cos(a0 + (a1 - a0) * j / n), r * math.sin(a0 + (a1 - a0) * j / n), z)), col) for j in range(k)])
            return len(ann) - 1
        prec = anneau(pts[0])
        for i in range(1, len(pts)):
            p, q = pts[i - 1], pts[i]
            if abs(p[0] - q[0]) < 1e-9 and abs(p[1] - q[1]) < 1e-9:
                prec = anneau(q); continue
            cur = anneau(q)
            segs.append((prec, cur))
            prec = cur
            if i < len(pts) - 1:
                nx = pts[i + 1]
                if abs(nx[0] - q[0]) > 1e-9 or abs(nx[1] - q[1]) > 1e-9:
                    a = math.atan2(q[1] - p[1], q[0] - p[0]); b = math.atan2(nx[1] - q[1], nx[0] - q[0])
                    d = abs((b - a + math.pi) % TAU - math.pi)
                    if math.degrees(d) > seuil: prec = anneau(q)
        m = n
        for a, b in segs:
            A, B = ann[a], ann[b]
            for j in range(m):
                j2 = (j + 1) % k if ferme else j + 1
                if len(A) == 1 and len(B) == 1: continue
                if len(A) == 1: s.face((A[0], B[j2], B[j]), mat)
                elif len(B) == 1: s.face((A[j], A[j2], B[0]), mat)
                else: s.face((A[j], A[j2], B[j2], B[j]), mat)
        if plat: s.facettes(f0)
        return s

    def boite(s, centre, taille, c, M=I, mat='peint'):
        x, y, z = (t / 2 for t in taille)
        P = [(-x, -y, -z), (x, -y, -z), (x, y, -z), (-x, y, -z), (-x, -y, z), (x, -y, z), (x, y, z), (-x, y, z)]
        M2 = M @ T(*centre)
        for q in ((0, 3, 2, 1), (4, 5, 6, 7), (0, 1, 5, 4), (1, 2, 6, 5), (2, 3, 7, 6), (3, 0, 4, 7)):
            s.face([s.som(M2 @ Vector(P[i]), c) for i in q], mat)
        return s

    def tube(s, a, b, r, c, n=10, r2=None, mat='peint', M=I, bouts=True):
        L = (Vector(b) - Vector(a)).length
        r2 = r if r2 is None else r2
        pr = [(r, 0, c), (r2, L)]
        if bouts: pr = [(0, 0, c)] + pr + [(0, L)]
        return s.tour(pr, n, mat, M @ vers(a, b))

    def boule(s, centre, r, c, n=16, m=8, ech=(1, 1, 1), mat='peint', M=I, c2=None, t0=-90, t1=90):
        """c2 : couleur du haut (dégradé). t0, t1 : latitudes de début et de fin (calotte)."""
        pr = []
        for i in range(m + 1):
            t = math.radians(t0 + (t1 - t0) * i / m)
            col = c if c2 is None else mel(c, c2, i / m)
            pr.append((max(0.0, r * math.cos(t)) if abs(abs(math.degrees(t)) - 90) > 1e-6 else 0.0, r * math.sin(t), col))
        return s.tour(pr, n, mat, M @ T(*centre) @ E(*ech), seuil=999)

    def prisme(s, poly, z0, z1, c, M=I, mat='peint'):
        """Polygone (x, y) tourné dans le sens trigonométrique, extrudé de z0 à z1."""
        n = len(poly)
        s.face([s.som(M @ Vector((x, y, z1)), c) for x, y in poly], mat)
        s.face([s.som(M @ Vector((x, y, z0)), c) for x, y in reversed(poly)], mat)
        for i in range(n):
            (x0, y0), (x1, y1) = poly[i], poly[(i + 1) % n]
            s.face([s.som(M @ Vector(p), c) for p in ((x0, y0, z0), (x1, y1, z0), (x1, y1, z1), (x0, y0, z1))], mat)
        return s

    def objet(s, nom, parent=None, pos=(0, 0, 0)):
        """Crée l'objet Blender. pos : son origine (les sommets sont donnés dans le repère du parent)."""
        me = bpy.data.meshes.new(nom)
        o = Vector(pos)
        me.from_pydata([tuple(Vector(v) - o) for v in s.v], [], s.f)
        me.polygons.foreach_set('use_smooth', [True] * len(s.f))
        col = me.color_attributes.new('Col', 'FLOAT_COLOR', 'POINT')
        for i, c in enumerate(s.c): col.data[i].color = (c[0], c[1], c[2], 1.0)
        me.color_attributes.active_color = col
        noms = sorted(set(s.m))
        for n in noms: me.materials.append(matiere(n))
        me.polygons.foreach_set('material_index', [noms.index(m) for m in s.m])
        me.update()
        ob = bpy.data.objects.new(nom, me)
        ob.location = o
        bpy.context.scene.collection.objects.link(ob)
        if parent is not None: ob.parent = parent
        return ob


def vide(nom, pos=(0, 0, 0), parent=None):
    ob = bpy.data.objects.new(nom, None)
    ob.location = pos
    bpy.context.scene.collection.objects.link(ob)
    if parent is not None: ob.parent = parent
    return ob


def matiere(nom):
    m = bpy.data.materials.get(nom)
    if m is None:
        m = bpy.data.materials.new(nom)
        m.use_nodes = True
    return m


def neuf():
    bpy.ops.wm.read_factory_settings(use_empty=True)


def exporte(nom):
    os.makedirs(SORTIE, exist_ok=True)
    chemin = os.path.join(SORTIE, nom + '.glb')
    bpy.ops.export_scene.gltf(filepath=chemin, export_format='GLB', export_yup=True, export_apply=False,
                              export_vertex_color='ACTIVE', export_all_vertex_colors=False, export_animations=False,
                              export_cameras=False, export_lights=False, export_texcoords=False)
    tri = sum(len(p.vertices) - 2 for o in bpy.data.objects if o.type == 'MESH' for p in o.data.polygons)
    print('%-12s %6d triangles %7.0f ko' % (nom, tri, os.path.getsize(chemin) / 1024))
