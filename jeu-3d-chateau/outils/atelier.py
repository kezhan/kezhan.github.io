# L'atelier de modélisation du « château fort ».
# Tourne avec Blender en Python (pip install bpy). Tout est fabriqué par le code : chaque pièce est une liste
# de polygones qui portent leur matière (un nom, que le jeu habille d'une texture dessinée au chargement),
# leurs normales, leurs coordonnées de texture EN MÈTRES et une couleur par sommet (teinte, salissures, ombre
# au pied des murs). Blender assemble les maillages et les exporte en GLB.
# Repère Blender : x vers l'est, y vers le nord, z vers le haut, en mètres. La porte du château regarde le sud.
import bpy, math
import numpy as np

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


def pierre(base, pied=0.0, haut=4.0, mousse=True, grain=0.07):
    """Teinte de pierre : plus sombre au pied des murs, un peu de mousse près de l'eau, des nuances."""
    base = lin(base) if isinstance(base, str) else np.asarray(base, float)
    vert = lin('#6f7f4a')
    def f(p):
        t = doux((p[2] - pied) / haut)
        c = base * (0.66 + 0.34 * t)
        c = c * (1 - grain + 2 * grain * bruit(p[0] * 0.23 + 7, p[1] * 0.23, p[2] * 0.31))
        if mousse:
            m = (1 - doux((p[2] - pied + 0.6) / 1.6)) * 0.55
            c = c * (1 - m) + vert * 0.7 * m
        return c
    return f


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

    def merlons_ronds(s, mat, c, ri, ro, z0, z1, col, nb, plein=0.58, n=3, phase=0.0):
        for i in range(nb):
            a = phase + TAU * i / nb
            w = TAU / nb * plein
            s.anneau(mat, c, ri, ro, z0, z1, col, n=n, a0=a - w / 2, a1=a + w / 2)

    def merlons_droits(s, mat, a, b, z0, z1, ep, col, pas=2.0, plein=0.58, cote=1):
        """Des merlons le long du segment a -> b (points x,y) ; l'épaisseur part du côté `cote` (gauche = +1)."""
        a, b = np.asarray(a, float), np.asarray(b, float)
        L = np.linalg.norm(b - a); d = (b - a) / L
        nrm = np.array([-d[1], d[0]]) * cote
        nb = max(1, int(round(L / pas)))
        pas = L / nb
        ang = math.atan2(d[1], d[0])
        s.pousse(tr(a[0], a[1], 0), rz(ang))
        for i in range(nb):
            x0 = i * pas + pas * (1 - plein) / 2
            s.boite(mat, (x0, 0, z0), (x0 + pas * plein, ep * cote, z1), col, sans='z-')
        s.tire()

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

    # ---------------------------------------------------------------- vers Blender
    def objet(s, origine=(0, 0, 0)):
        o = np.asarray(origine, float)
        me = bpy.data.meshes.new(s.nom)
        # on soude les sommets au même endroit : l'export ne garde alors qu'un sommet là où tout est pareil
        ou, soudes, renvoi = {}, [], []
        for v in s.v:
            k = (round(v[0] * 2000), round(v[1] * 2000), round(v[2] * 2000))
            if k not in ou: ou[k] = len(soudes); soudes.append(tuple(np.asarray(v) - o))
            renvoi.append(ou[k])
        faces = []
        garde = []
        for i, f in enumerate(s.f):
            g = [renvoi[j] for j in f]
            if len(set(g)) == len(g): faces.append(g); garde.append(i)
        s.f = [s.f[i] for i in garde]; s.m = [s.m[i] for i in garde]
        me.from_pydata(soudes, [], faces)
        uv = me.uv_layers.new(name='UVMap')
        col = me.color_attributes.new(name='Col', type='FLOAT_COLOR', domain='CORNER')
        k = 0
        for nf, f in enumerate(s.f):
            utile = s.mats[s.m[nf]] in TEXTUREES
            for i in f:
                uv.data[k].uv = s.uv[i] if utile else (0.0, 0.0)
                col.data[k].color = (*s.c[i], 1.0)
                k += 1
        for nom in s.mats:
            m = bpy.data.materials.get(nom) or bpy.data.materials.new(nom)
            me.materials.append(m)
        me.polygons.foreach_set('material_index', s.m)
        me.polygons.foreach_set('use_smooth', [True] * len(s.f))
        me.normals_split_custom_set([s.n[i] for f in s.f for i in f])
        me.color_attributes.active_color = col
        me.update()
        ob = bpy.data.objects.new(s.nom, me)
        ob.location = tuple(o)
        bpy.context.scene.collection.objects.link(ob)
        return ob

    def tris(s):
        return sum(len(f) - 2 for f in s.f)


def vide():
    bpy.ops.wm.read_factory_settings(use_empty=True)


def exporte(sortie):
    bpy.ops.export_scene.gltf(filepath=sortie, export_format='GLB', export_yup=True, export_apply=False,
                              export_vertex_color='ACTIVE', export_all_vertex_colors=False, export_animations=False,
                              export_cameras=False, export_lights=False, export_texcoords=True, export_normals=True,
                              export_materials='EXPORT')


TEXTUREES = {'pierre', 'ardoise', 'tuile', 'chaume', 'bois', 'crepi', 'herbe', 'terre', 'ble', 'labour', 'eau'}


def allege(chemin):
    """Réécrit un GLB en plus léger : couleurs sur 8 bits, normales sur 8 bits (KHR_mesh_quantization)."""
    import json, struct
    d = open(chemin, 'rb').read()
    lj = struct.unpack_from('<I', d, 12)[0]
    J = json.loads(d[20:20 + lj])
    B = d[20 + lj + 8:]
    couleurs, normales = set(), set()
    for m in J.get('meshes', []):
        for p in m['primitives']:
            if 'COLOR_0' in p['attributes']: couleurs.add(p['attributes']['COLOR_0'])
            if 'NORMAL' in p['attributes']: normales.add(p['attributes']['NORMAL'])
    for m in J.get('meshes', []):          # les matières unies n'ont pas besoin de coordonnées de texture
        for p in m['primitives']:
            nom = J['materials'][p['material']]['name'] if 'material' in p else ''
            if nom not in TEXTUREES: p['attributes'].pop('TEXCOORD_0', None)
    utiles = set()
    for m in J.get('meshes', []):
        for p in m['primitives']:
            utiles |= set(p['attributes'].values()) | {p['indices']}
    NC = {'SCALAR': 1, 'VEC2': 2, 'VEC3': 3, 'VEC4': 4}
    DT = {5120: 'i1', 5121: 'u1', 5122: '<i2', 5123: '<u2', 5125: '<u4', 5126: '<f4'}
    sortie = bytearray(); vues = []
    for i, a in enumerate(J['accessors']):
        if i not in utiles:
            a.update(count=1, bufferView=0); a.pop('byteOffset', None); a.pop('min', None); a.pop('max', None); a['_vide'] = 1
            continue
        v = J['bufferViews'][a['bufferView']]
        assert 'byteStride' not in v
        n = NC[a['type']]
        x = np.frombuffer(B, DT[a['componentType']], a['count'] * n, v.get('byteOffset', 0) + a.get('byteOffset', 0)).reshape(a['count'], n)
        if i in couleurs and a['componentType'] == 5126:
            c = np.clip(x[:, :3], 0, 1)
            x = np.concatenate([np.round(c * 255), np.full((len(c), 1), 255)], axis=1).astype('u1')
            a.update(componentType=5121, normalized=True, type='VEC4'); a.pop('min', None); a.pop('max', None)
        elif i in normales and a['componentType'] == 5126:
            x = np.concatenate([np.round(np.clip(x, -1, 1) * 127), np.zeros((len(x), 1))], axis=1).astype('i1')
            a.update(componentType=5120, normalized=True)
            nv = {'buffer': 0, 'byteOffset': len(sortie), 'byteLength': x.nbytes, 'byteStride': 4}
            if 'target' in v: nv['target'] = v['target']
            vues.append(nv); a['bufferView'] = len(vues) - 1; a.pop('byteOffset', None)
            sortie += x.tobytes()
            continue
        nv = {'buffer': 0, 'byteOffset': len(sortie), 'byteLength': x.nbytes}
        if 'target' in v: nv['target'] = v['target']
        vues.append(nv); a['bufferView'] = len(vues) - 1; a.pop('byteOffset', None)
        sortie += x.tobytes()
        while len(sortie) % 4: sortie += b'\0'
    for a in J['accessors']:
        if a.pop('_vide', 0): a.update(componentType=5126, type='SCALAR', count=1)
    J['bufferViews'] = vues
    J['buffers'] = [{'byteLength': len(sortie)}]
    for k in ('extensionsUsed', 'extensionsRequired'):
        J[k] = sorted(set(J.get(k, [])) | {'KHR_mesh_quantization'})
    js = json.dumps(J, separators=(',', ':')).encode()
    while len(js) % 4: js += b' '
    with open(chemin, 'wb') as f:
        f.write(struct.pack('<III', 0x46546C67, 2, 12 + 8 + len(js) + 8 + len(sortie)))
        f.write(struct.pack('<II', len(js), 0x4E4F534A)); f.write(js)
        f.write(struct.pack('<II', len(sortie), 0x004E4942)); f.write(sortie)
