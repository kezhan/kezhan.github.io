# L'atelier de modélisation des « secrets de la pyramide ».
# Tourne avec Blender en Python (pip install bpy). Tout est fabriqué par le code : chaque pièce est une liste de
# polygones qui portent leur matière (un nom, que le jeu habille au chargement), leurs normales, leurs coordonnées
# de texture EN MÈTRES et une couleur par sommet. Blender sert à fondre les corps (remaillage en voxels, lissage,
# réduction), à creuser (booléens) et à lancer les rayons de l'ombre douce (occlusion) cuite dans les couleurs.
# Repère Blender : x vers l'est, y vers le nord, z vers le haut, en mètres. Les personnages regardent le sud (-y).
import bpy, math
import numpy as np
from mathutils import Vector
from mathutils.bvhtree import BVHTree

TAU = math.pi * 2
X, Y, Z = np.array([1.0, 0, 0]), np.array([0, 1.0, 0]), np.array([0, 0, 1.0])


def lin(h):
    """'#rrggbb' (sRGB) -> triplet linéaire, comme l'attend glTF."""
    h = h.lstrip('#')
    def f(c):
        c = int(c, 16) / 255
        return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4
    return np.array([f(h[0:2]), f(h[2:4]), f(h[4:6])])


def doux(t):
    t = max(0.0, min(1.0, t))
    return t * t * (3 - 2 * t)


def unit(v):
    v = np.asarray(v, float)
    n = np.linalg.norm(v)
    return v / n if n > 1e-9 else v


def _h(i, j, k=0):
    n = (i * 374761393 + j * 668265263 + k * 1274126177) & 0xffffffff
    n = ((n ^ (n >> 13)) * 1274126177) & 0xffffffff
    return ((n ^ (n >> 16)) & 0xffff) / 65535.0


def bruit(x, y, z=0.0):
    """Bruit de valeur lissé, entre 0 et 1."""
    i, j, k = math.floor(x), math.floor(y), math.floor(z)
    u, v, w = doux(x - i), doux(y - j), doux(z - k)
    def L(a, b, t): return a + (b - a) * t
    return L(L(L(_h(i, j, k), _h(i + 1, j, k), u), L(_h(i, j + 1, k), _h(i + 1, j + 1, k), u), v),
             L(L(_h(i, j, k + 1), _h(i + 1, j, k + 1), u), L(_h(i, j + 1, k + 1), _h(i + 1, j + 1, k + 1), u), v), w)


def tr(x=0, y=0, z=0):
    M = np.eye(4); M[:3, 3] = (x, y, z); return M


def rz(a):
    c, s = math.cos(a), math.sin(a)
    M = np.eye(4); M[0, 0] = c; M[0, 1] = -s; M[1, 0] = s; M[1, 1] = c; return M


def rx(a):
    c, s = math.cos(a), math.sin(a)
    M = np.eye(4); M[1, 1] = c; M[1, 2] = -s; M[2, 1] = s; M[2, 2] = c; return M


def ry(a):
    c, s = math.cos(a), math.sin(a)
    M = np.eye(4); M[0, 0] = c; M[0, 2] = s; M[2, 0] = -s; M[2, 2] = c; return M


def ech(x, y=None, z=None):
    M = np.eye(4); M[0, 0] = x; M[1, 1] = x if y is None else y; M[2, 2] = x if z is None else z; return M


def nuance(base, force=0.1, echelle=0.4):
    base = lin(base) if isinstance(base, str) else np.asarray(base, float)
    def f(p):
        return base * (1 - force + 2 * force * bruit(p[0] * echelle, p[1] * echelle + 3, p[2] * echelle))
    return f


class Piece:
    """Une pièce en construction : des polygones, avec matière, normales, uv (mètres) et couleur par coin."""
    def __init__(s, nom):
        s.nom = nom
        s.v, s.f, s.n, s.uv, s.c, s.m = [], [], [], [], [], []
        s.mats = []
        s.M = np.eye(4); s.pile = []

    def pousse(s, *Ms):
        s.pile.append(s.M)
        for M in Ms: s.M = s.M @ M
        return s

    def tire(s):
        s.M = s.pile.pop()

    def poly(s, mat, pts, col, n=None, lisses=None, uv=None):
        pts = [np.asarray(p, float) for p in pts]
        k = len(pts)
        g = np.zeros(3)
        for i in range(k):
            a, b = pts[i], pts[(i + 1) % k]
            g += np.cross(a, b)
        g = unit(g)
        if n is not None and np.dot(g, n) < 0:
            pts = pts[::-1]; g = -g
            if lisses is not None: lisses = lisses[::-1]
            if uv is not None: uv = uv[::-1]
        if uv is None:
            t = np.cross(Z, g)
            t = X.copy() if np.linalg.norm(t) < 0.2 else unit(t)
            b = np.cross(g, t)
            uv = [(float(np.dot(p, t)), float(np.dot(p, b))) for p in pts]
        R = s.M[:3, :3]; T = s.M[:3, 3]
        det = np.linalg.det(R)
        Rn = np.linalg.inv(R).T
        W = [R @ p + T for p in pts]
        N = [unit(Rn @ (g if lisses is None else np.asarray(lisses[i], float))) for i in range(k)]
        C = [np.asarray(col(w) if callable(col) else col, float)[:3] for w in W]
        U = list(uv)
        if det < 0:
            W, N, C, U = W[::-1], N[::-1], C[::-1], U[::-1]
        if mat not in s.mats: s.mats.append(mat)
        i0 = len(s.v)
        s.v += [tuple(w) for w in W]; s.n += [tuple(x) for x in N]; s.c += [tuple(np.clip(c, 0, 1)) for c in C]; s.uv += U
        s.f.append(tuple(range(i0, i0 + k))); s.m.append(s.mats.index(mat))

    # ---------------------------------------------------------------- les formes
    def boite(s, mat, a, b, col, sans=''):
        x0, y0, z0 = a; x1, y1, z1 = b
        if x0 > x1: x0, x1 = x1, x0
        if y0 > y1: y0, y1 = y1, y0
        if z0 > z1: z0, z1 = z1, z0
        F = {'x-': ([(x0, y0, z0), (x0, y1, z0), (x0, y1, z1), (x0, y0, z1)], -X),
             'x+': ([(x1, y0, z0), (x1, y1, z0), (x1, y1, z1), (x1, y0, z1)], X),
             'y-': ([(x0, y0, z0), (x1, y0, z0), (x1, y0, z1), (x0, y0, z1)], -Y),
             'y+': ([(x0, y1, z0), (x1, y1, z0), (x1, y1, z1), (x0, y1, z1)], Y),
             'z-': ([(x0, y0, z0), (x1, y0, z0), (x1, y1, z0), (x0, y1, z0)], -Z),
             'z+': ([(x0, y0, z1), (x1, y0, z1), (x1, y1, z1), (x0, y1, z1)], Z)}
        for k, (pts, n) in F.items():
            if k in sans: continue
            m = mat.get(k, mat.get('*')) if isinstance(mat, dict) else mat
            c = col.get(k, col.get('*')) if isinstance(col, dict) else col
            s.poly(m, pts, c, n)

    def cyl(s, mat, c, r0, r1, z0, z1, col, n=24, a0=0.0, a1=TAU, rangs=1, haut=None, bas=None, hmat=None):
        """Tronc de cône d'axe z. haut/bas : couleur du couvercle (None = ouvert)."""
        cx, cy = c
        pente = (r0 - r1) / (z1 - z0)
        for j in range(rangs):
            ta, tb = j / rangs, (j + 1) / rangs
            ra, rb = r0 + (r1 - r0) * ta, r0 + (r1 - r0) * tb
            za, zb = z0 + (z1 - z0) * ta, z0 + (z1 - z0) * tb
            ru = max(r0, r1)
            L = math.hypot(z1 - z0, r1 - r0)
            for i in range(n):
                aa, ab = a0 + (a1 - a0) * i / n, a0 + (a1 - a0) * (i + 1) / n
                def P(a, r, z): return (cx + r * math.cos(a), cy + r * math.sin(a), z)
                def N(a): return unit((math.cos(a), math.sin(a), pente))
                pts = [P(aa, ra, za), P(ab, ra, za), P(ab, rb, zb), P(aa, rb, zb)]
                nor = [N(aa), N(ab), N(ab), N(aa)]
                uv = [(aa * ru, z0 + L * ta), (ab * ru, z0 + L * ta), (ab * ru, z0 + L * tb), (aa * ru, z0 + L * tb)]
                if rb < 1e-6: pts, nor, uv = pts[:3], nor[:3], uv[:3]
                if ra < 1e-6: pts, nor, uv = pts[1:], nor[1:], uv[1:]
                s.poly(mat, pts, col, lisses=nor, uv=uv, n=N((aa + ab) / 2))
        if haut is not None and r1 > 1e-6:
            s.poly(hmat or mat, [(cx + r1 * math.cos(a0 + (a1 - a0) * i / n), cy + r1 * math.sin(a0 + (a1 - a0) * i / n), z1) for i in range(n)], haut, Z)
        if bas is not None and r0 > 1e-6:
            s.poly(hmat or mat, [(cx + r0 * math.cos(a0 + (a1 - a0) * i / n), cy + r0 * math.sin(a0 + (a1 - a0) * i / n), z0) for i in range(n)], bas, -Z)

    def anneau(s, mat, c, ri, ro, z0, z1, col, n=24, a0=0.0, a1=TAU, dessous=False, dessus=True, dedans=True, dmat=None):
        """Secteur d'anneau plein (un mur courbe épais)."""
        cx, cy = c
        ferme = abs((a1 - a0) - TAU) < 1e-6
        def P(a, r, z): return (cx + r * math.cos(a), cy + r * math.sin(a), z)
        for i in range(n):
            aa, ab = a0 + (a1 - a0) * i / n, a0 + (a1 - a0) * (i + 1) / n
            na, nb = (math.cos(aa), math.sin(aa), 0), (math.cos(ab), math.sin(ab), 0)
            s.poly(mat, [P(aa, ro, z0), P(ab, ro, z0), P(ab, ro, z1), P(aa, ro, z1)], col, lisses=[na, nb, nb, na],
                   uv=[(aa * ro, z0), (ab * ro, z0), (ab * ro, z1), (aa * ro, z1)], n=na)
            if dedans and ri > 1e-6:
                ma, mb = tuple(-x for x in na), tuple(-x for x in nb)
                s.poly(mat, [P(aa, ri, z0), P(ab, ri, z0), P(ab, ri, z1), P(aa, ri, z1)], col, lisses=[ma, mb, mb, ma],
                       uv=[(aa * ro, z0), (ab * ro, z0), (ab * ro, z1), (aa * ro, z1)], n=ma)
            if dessus: s.poly(dmat or mat, [P(aa, ri, z1), P(ab, ri, z1), P(ab, ro, z1), P(aa, ro, z1)], col, Z)
            if dessous: s.poly(dmat or mat, [P(aa, ri, z0), P(ab, ri, z0), P(ab, ro, z0), P(aa, ro, z0)], col, -Z)
        if not ferme:
            for a, sg in ((a0, -1), (a1, 1)):
                n_ = np.array([-math.sin(a), math.cos(a), 0]) * sg
                s.poly(mat, [P(a, ri, z0), P(a, ro, z0), P(a, ro, z1), P(a, ri, z1)], col, n_)

    def dalle(s, mat, pts, ep, col, dessous=None, dmat=None, bords=True):
        """Une plaque épaisse : 4 points du dessus (dans l'ordre), extrudée vers le bas de `ep` selon sa normale."""
        pts = [np.asarray(p, float) for p in pts]
        g = np.zeros(3)
        for i in range(len(pts)): g += np.cross(pts[i], pts[(i + 1) % len(pts)])
        g = unit(g)
        if g[2] < 0: pts = pts[::-1]; g = -g
        bas = [p - g * ep for p in pts]
        s.poly(mat, pts, col, g)
        s.poly(dmat or mat, bas, dessous if dessous is not None else col, -g)
        if bords:
            k = len(pts)
            for i in range(k):
                j = (i + 1) % k
                nn = np.cross(pts[j] - pts[i], g)
                s.poly(dmat or mat, [pts[i], pts[j], bas[j], bas[i]], dessous if dessous is not None else col, nn)

    def toit2(s, mat, x0, x1, y0, y1, z, h, col, axe='x', debord=0.45, ep=0.16, pmat=None, pcol=None, dmat='bois', dcol=None):
        """Toit à deux pans sur le rectangle [x0,x1]x[y0,y1], faîtage selon `axe`, avec ses pignons."""
        dcol = dcol if dcol is not None else lin('#6b4a30')
        if axe == 'x':
            ym = (y0 + y1) / 2; k = h / (ym - y0); d = debord
            s.dalle(mat, [(x0 - d, y0 - d, z - d * k), (x1 + d, y0 - d, z - d * k), (x1 + d, ym, z + h), (x0 - d, ym, z + h)], ep, col, dcol, dmat)
            s.dalle(mat, [(x1 + d, y1 + d, z - d * k), (x0 - d, y1 + d, z - d * k), (x0 - d, ym, z + h), (x1 + d, ym, z + h)], ep, col, dcol, dmat)
            if pmat:
                s.poly(pmat, [(x0, y0, z), (x0, y1, z), (x0, ym, z + h - ep)], pcol, -X)
                s.poly(pmat, [(x1, y0, z), (x1, y1, z), (x1, ym, z + h - ep)], pcol, X)
        else:
            xm = (x0 + x1) / 2; k = h / (xm - x0); d = debord
            s.dalle(mat, [(x0 - d, y0 - d, z - d * k), (xm, y0 - d, z + h), (xm, y1 + d, z + h), (x0 - d, y1 + d, z - d * k)], ep, col, dcol, dmat)
            s.dalle(mat, [(x1 + d, y1 + d, z - d * k), (xm, y1 + d, z + h), (xm, y0 - d, z + h), (x1 + d, y0 - d, z - d * k)], ep, col, dcol, dmat)
            if pmat:
                s.poly(pmat, [(x0, y0, z), (x1, y0, z), (xm, y0, z + h - ep)], pcol, -Y)
                s.poly(pmat, [(x0, y1, z), (x1, y1, z), (xm, y1, z + h - ep)], pcol, Y)

    def tube(s, mat, pts, rayons, col, n=8, bouts=(True, True), aplat=1.0, cote=None):
        """Un tuyau lisse le long d'une ligne brisée ; rayons : un par point. aplat : écrase la section selon `cote`."""
        pts = [np.asarray(p, float) for p in pts]
        k = len(pts)
        if not hasattr(rayons, '__len__'): rayons = [rayons] * k
        tang = [unit(pts[min(i + 1, k - 1)] - pts[max(i - 1, 0)]) for i in range(k)]
        ref = np.asarray(cote, float) if cote is not None else (X if abs(tang[0][0]) < 0.9 else Y)
        u = unit(np.cross(tang[0], ref)); cadres = []
        for i in range(k):
            t = tang[i]
            u = unit(u - t * np.dot(u, t))
            v = np.cross(t, u)
            cadres.append((u, v))
        def P(i, j):
            a = TAU * j / n; u, v = cadres[i]
            return pts[i] + (u * math.cos(a) + v * math.sin(a) * aplat) * rayons[i]
        def N(i, j):
            a = TAU * j / n; u, v = cadres[i]
            return unit(u * math.cos(a) * aplat + v * math.sin(a))
        for i in range(k - 1):
            for j in range(n):
                q = [P(i, j), P(i, j + 1), P(i + 1, j + 1), P(i + 1, j)]
                nn = [N(i, j), N(i, j + 1), N(i + 1, j + 1), N(i + 1, j)]
                if rayons[i + 1] < 1e-6: q, nn = q[:3], nn[:3]
                elif rayons[i] < 1e-6: q, nn = q[1:], nn[1:]
                s.poly(mat, q, col, lisses=nn, n=nn[0] + nn[-1])
        if bouts[0] and rayons[0] > 1e-6: s.poly(mat, [P(0, j) for j in range(n)], col, -tang[0])
        if bouts[1] and rayons[-1] > 1e-6: s.poly(mat, [P(k - 1, j) for j in range(n)], col, tang[-1])

    def boule(s, mat, c, r, col, n=12, m=8, z0=-1.0, z1=1.0):
        """Ellipsoïde lisse (r : un rayon ou trois). z0, z1 : on peut n'en garder qu'une tranche (-1 = bas, 1 = haut)."""
        c = np.asarray(c, float)
        r = np.array([r, r, r], float) if not hasattr(r, '__len__') else np.asarray(r, float)
        p0, p1 = math.asin(max(-1, min(1, z0))), math.asin(max(-1, min(1, z1)))
        def P(i, j):
            ph = p0 + (p1 - p0) * j / m; a = TAU * i / n
            d = np.array([math.cos(ph) * math.cos(a), math.cos(ph) * math.sin(a), math.sin(ph)])
            return c + d * r, unit(d / r)
        for j in range(m):
            for i in range(n):
                A, B, C_, D = P(i, j), P(i + 1, j), P(i + 1, j + 1), P(i, j + 1)
                q = [A, B, C_, D]
                if j == 0 and z0 <= -1: q = [A, C_, D]
                if j == m - 1 and z1 >= 1: q = [A, B, D] if not (j == 0 and z0 <= -1) else [A, C_, D]
                s.poly(mat, [x[0] for x in q], col, lisses=[x[1] for x in q], n=sum(x[1] for x in q))

    # ---------------------------------------------------------------- les corps fondus par Blender
    def organique(s, mat, dessine, col, voxel=0.03, lisse=6, tris=1200, force=0.5):
        """dessine(T) pose des boules et des tubes fermés dans T ; Blender les fond en une seule peau lisse."""
        T = Piece('_t'); dessine(T)
        ob = T.maillage()
        m = ob.modifiers.new('r', 'REMESH'); m.mode = 'VOXEL'; m.voxel_size = voxel
        if lisse:
            m = ob.modifiers.new('l', 'SMOOTH'); m.factor = force; m.iterations = lisse
        fin = _evalue(ob)
        arbre = BVHTree.FromPolygons([v.co for v in fin.vertices], [tuple(p.vertices) for p in fin.polygons])
        nf = [p.normal.copy() for p in fin.polygons]; vn = [v.normal.copy() for v in fin.vertices]
        faces = [tuple(p.vertices) for p in fin.polygons]
        n = sum(len(p.vertices) - 2 for p in fin.polygons)
        m = ob.modifiers.new('d', 'DECIMATE'); m.ratio = min(1.0, tris / max(1, n))
        bas = _evalue(ob); bas.calc_loop_triangles()
        def normale(p):
            _, _, i, _ = arbre.find_nearest(p)
            g = Vector((0, 0, 0))
            co = fin.vertices
            for k in faces[i]: g += vn[k] / (0.0001 + (co[k].co - p).length)
            return np.array(g.normalized())
        N = [normale(v.co) for v in bas.vertices]
        for t in bas.loop_triangles:
            pts = [np.array(bas.vertices[k].co) for k in t.vertices]
            if np.linalg.norm(np.cross(pts[1] - pts[0], pts[2] - pts[0])) < 1e-10: continue
            s.poly(mat, pts, col, n=np.array(t.normal), lisses=[N[k] for k in t.vertices])
        bpy.data.objects.remove(ob)

    def maillage(s):
        """Un objet Blender fait des polygones de la pièce, sommets soudés."""
        ou, soudes, faces = {}, [], []
        for f in s.f:
            g = []
            for j in f:
                k = tuple(round(c * 5000) for c in s.v[j])
                if k not in ou: ou[k] = len(soudes); soudes.append(s.v[j])
                if ou[k] not in g: g.append(ou[k])
            if len(g) > 2: faces.append(g)
        me = bpy.data.meshes.new(s.nom); me.from_pydata(soudes, [], faces); me.update()
        ob = bpy.data.objects.new(s.nom, me); bpy.context.scene.collection.objects.link(ob)
        return ob

    def ombre(s, portee, force=0.62, rayons=28, sol=None):
        """L'ombre douce dans les creux et au contact du sol, cuite dans les couleurs des sommets."""
        V = [Vector(v) for v in s.v]
        polys = [tuple(f) for f in s.f]
        if sol is not None:
            k = len(V); R = portee * 30
            V += [Vector((-R, -R, sol)), Vector((R, -R, sol)), Vector((R, R, sol)), Vector((-R, R, sol))]
            polys.append((k, k + 1, k + 2, k + 3))
        arbre = BVHTree.FromPolygons(V, polys, all_triangles=False)
        dirs = []
        for i in range(rayons):
            u = (i + 0.5) / rayons; r = math.sqrt(u); a = i * 2.39996
            dirs.append((r * math.cos(a), r * math.sin(a), math.sqrt(1 - u)))
        memo = {}
        for i, (p, n) in enumerate(zip(s.v, s.n)):
            cle = tuple(round(c * 400) for c in p) + tuple(round(c * 6) for c in n)
            if cle not in memo:
                N = Vector(n); T = N.orthogonal().normalized(); B = N.cross(T); o = Vector(p) + N * portee * 0.012
                occ = 0.0
                for x, y, z in dirs:
                    h = arbre.ray_cast(o, T * x + B * y + N * z, portee)
                    if h[0] is not None: occ += 1 - (h[3] / portee) ** 0.8
                memo[cle] = 1 - force * occ / rayons * 1.35
            k = max(0.18, memo[cle])
            c = s.c[i]
            s.c[i] = (c[0] * k, c[1] * (k * 0.985 + 0.0), c[2] * k)       # l'ombre reste chaude
        return s

    def tris(s):
        return sum(len(f) - 2 for f in s.f)


def _evalue(ob):
    dg = bpy.context.evaluated_depsgraph_get(); dg.update()
    return bpy.data.meshes.new_from_object(ob.evaluated_get(dg), depsgraph=dg)


def vide():
    bpy.ops.wm.read_factory_settings(use_empty=True)


TEXTUREES = {'calcaire', 'brique', 'bois', 'coupe', 'natte', 'granit', 'parement', 'pierre'}


def exporte(sortie, pieces):
    """Écrit un GLB serré : positions sur 16 bits (le nœud porte l'échelle), normales et couleurs sur 8 bits, uv sur 16 bits
    en 1/256 de mètre (le jeu les remet en mètres)."""
    import json, struct
    J = {'asset': {'version': '2.0', 'generator': 'jeu-3d-egypte/outils (Blender %s)' % bpy.app.version_string},
         'extensionsUsed': ['KHR_mesh_quantization'], 'extensionsRequired': ['KHR_mesh_quantization'],
         'scene': 0, 'scenes': [{'nodes': []}], 'nodes': [], 'meshes': [], 'materials': [], 'accessors': [], 'bufferViews': [], 'buffers': []}
    B = bytearray(); mats = {}
    def vue(x, cible, pas=None):
        while len(B) % 4: B.append(0)
        v = {'buffer': 0, 'byteOffset': len(B), 'byteLength': x.nbytes, 'target': cible}
        if pas: v['byteStride'] = pas
        B.extend(x.tobytes()); J['bufferViews'].append(v); return len(J['bufferViews']) - 1
    def acc(**k): J['accessors'].append(k); return len(J['accessors']) - 1
    total = 0
    for P in pieces:
        V = np.array(P.v)[:, [0, 2, 1]] * [1, 1, -1]; N = np.array(P.n)[:, [0, 2, 1]] * [1, 1, -1]      # y vers le haut
        C, U = np.array(P.c), np.array(P.uv, float)
        a, b = V.min(0), V.max(0); mil = (a + b) / 2; e = max((b - a).max() / 2, 1e-6) / 32000
        q = np.zeros((len(V), 4), '<i2'); q[:, :3] = np.round((V - mil) / e)
        n8 = np.zeros((len(V), 4), 'i1'); n8[:, :3] = np.round(np.clip(N, -1, 1) * 127)
        c8 = np.full((len(V), 4), 255, 'u1'); c8[:, :3] = np.round(np.clip(C, 0, 1) * 255)
        u16 = np.round(np.clip(U, -127, 127) * 256).astype('<i2')
        prims = []
        for im, mat in enumerate(P.mats):
            tri = []
            for f, m in zip(P.f, P.m):
                if m == im: tri += [k for i in range(1, len(f) - 1) for k in (f[0], f[i], f[i + 1])]
            if not tri: continue
            tri = np.array(tri); avec = mat in TEXTUREES
            cles = np.concatenate([q[tri, :3], n8[tri, :3], c8[tri, :3], u16[tri] if avec else np.zeros((len(tri), 2), 'i2')], axis=1).astype(np.int32)
            _, prem, inv = np.unique(cles, axis=0, return_index=True, return_inverse=True)
            ordre = np.argsort(prem); rang = np.empty(len(ordre), int); rang[ordre] = np.arange(len(ordre)); g = tri[prem[ordre]]; idx = rang[inv.reshape(-1)]
            t3 = idx.reshape(-1, 3); idx = t3[(t3[:, 0] != t3[:, 1]) & (t3[:, 1] != t3[:, 2]) & (t3[:, 0] != t3[:, 2])].reshape(-1)
            nb = len(g); qq = q[g]; assert nb < 65536
            at = {'POSITION': acc(bufferView=vue(qq, 34962, 8), componentType=5122, count=nb, type='VEC3', min=[int(x) for x in qq[:, :3].min(0)], max=[int(x) for x in qq[:, :3].max(0)]),
                  'NORMAL': acc(bufferView=vue(n8[g], 34962, 4), componentType=5120, normalized=True, count=nb, type='VEC3'),
                  'COLOR_0': acc(bufferView=vue(c8[g], 34962), componentType=5121, normalized=True, count=nb, type='VEC4')}
            if avec: at['TEXCOORD_0'] = acc(bufferView=vue(u16[g], 34962), componentType=5122, count=nb, type='VEC2')
            if mat not in mats: mats[mat] = len(J['materials']); J['materials'].append({'name': mat})
            prims.append({'attributes': at, 'indices': acc(bufferView=vue(idx.astype('<u2'), 34963), componentType=5123, count=len(idx), type='SCALAR'), 'material': mats[mat]})
        J['scenes'][0]['nodes'].append(len(J['nodes']))
        J['nodes'].append({'name': P.nom, 'mesh': len(J['meshes']), 'translation': [float(x) for x in mil], 'scale': [float(e)] * 3})
        J['meshes'].append({'name': P.nom, 'primitives': prims}); total += P.tris()
        print('  %-16s %6d triangles' % (P.nom, P.tris()))
    J['buffers'] = [{'byteLength': len(B)}]
    js = json.dumps(J, separators=(',', ':')).encode(); js += b' ' * (-len(js) % 4)
    while len(B) % 4: B.append(0)
    with open(sortie, 'wb') as f:
        f.write(struct.pack('<III', 0x46546C67, 2, 28 + len(js) + len(B)))
        f.write(struct.pack('<II', len(js), 0x4E4F534A)); f.write(js); f.write(struct.pack('<II', len(B), 0x004E4942)); f.write(B)
    print('%s : %d triangles, %d Ko' % (sortie.split('/')[-1], total, (28 + len(js) + len(B)) // 1024))
