# Bibliothèque de modélisation pour « Le grand safari ».
# Tourne avec Blender en Python (pip install bpy numpy). Tout est fabriqué par le code : un corps « lofté » le long
# de la colonne (anneaux elliptiques, de la pointe de la queue au bout du museau), des pattes, des oreilles, des cornes,
# une armature et des poids de peau. Les animations (marche, tête, queue) sont jouées par le jeu sur ces os.
# Repère Blender : x vers l'avant (le museau), y vers la gauche, z vers le haut, en mètres.
import bpy, bmesh, math
import numpy as np
from mathutils import Matrix, Vector

Y = np.array([0.0, 1.0, 0.0])
TAU = math.pi * 2


def lin(h):
    """'#rrggbb' (sRGB) -> triplet linéaire, comme l'attend glTF."""
    h = h.lstrip('#')
    def f(c):
        c = int(c, 16) / 255
        return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4
    return (f(h[0:2]), f(h[2:4]), f(h[4:6]))


def mel(a, b, t):
    t = max(0.0, min(1.0, t))
    return tuple(a[i] + (b[i] - a[i]) * t for i in range(3))


def doux(t):
    t = max(0.0, min(1.0, t))
    return t * t * (3 - 2 * t)


def unit(v):
    v = np.array(v, float)
    n = np.linalg.norm(v)
    return v / n if n > 1e-9 else v


def spline(P, u):
    """Catmull-Rom sur les points de contrôle P, u en unités d'indice de contrôle."""
    k = len(P)
    u = max(0.0, min(k - 1.0, u))
    j = min(int(u), k - 2)
    t = u - j
    p0, p1, p2, p3 = P[max(j - 1, 0)], P[j], P[j + 1], P[min(j + 2, k - 1)]
    return 0.5 * (2 * p1 + (-p0 + p2) * t + (2 * p0 - 5 * p1 + 4 * p2 - p3) * t * t + (-p0 + 3 * p1 - 3 * p2 + p3) * t ** 3)


def poids_chaine(os, u):
    """os : [(nom, a, b)] en unités de contrôle. Mélange doux entre os voisins le long de la chaîne."""
    iv = sorted([(min(a, b), max(a, b), n) for n, a, b in os])
    k = 0
    for i, (lo, hi, n) in enumerate(iv):
        if u >= lo: k = i
    lo, hi, n = iv[k]
    s = max(0.0, min(1.0, (u - lo) / (hi - lo)))
    if s < 0.5 and k > 0: return {n: 0.5 + s, iv[k - 1][2]: 0.5 - s}
    if s >= 0.5 and k < len(iv) - 1: return {n: 1.5 - s, iv[k + 1][2]: s - 0.5}
    return {n: 1.0}


class Forme:
    """Un maillage en construction : sommets, couleur et poids par sommet, faces (lisses ou à facettes)."""
    def __init__(s):
        s.v, s.c, s.p, s.f, s.l = [], [], [], [], []
        s.fixe = set()      # les faces dont le sens est déjà le bon (les pastilles posées sur la peau) : Blender n'y touche pas

    def som(s, p, c, poids=None):
        s.v.append((float(p[0]), float(p[1]), float(p[2]))); s.c.append(c); s.p.append(poids or {})
        return len(s.v) - 1

    def face(s, idx, lisse=True, fixe=False):
        if fixe: s.fixe.add(len(s.f))
        s.f.append(tuple(idx)); s.l.append(lisse)

    def miroir(s, depuis, renomme=None):
        """Recopie en miroir (y -> -y) tout ce qui a été ajouté depuis l'indice de sommet `depuis`."""
        nv, nf = len(s.v), len(s.f)
        f0 = next((i for i, f in enumerate(s.f) if min(f) >= depuis), nf)
        for i in range(depuis, nv):
            x, y, z = s.v[i]
            p = s.p[i]
            if renomme: p = {renomme(k): w for k, w in p.items()}
            s.som((x, -y, z), s.c[i], p)
        for i in range(f0, nf):
            s.face([j - depuis + nv for j in reversed(s.f[i])], s.l[i], i in s.fixe)

    def objet(s, nom, mat, centre=False):
        me = bpy.data.meshes.new(nom)
        v = np.array(s.v, float)
        o = np.zeros(3)
        if centre and len(v):
            o = (v.min(0) + v.max(0)) / 2
            v = v - o
        me.from_pydata([tuple(p) for p in v], [], s.f)
        bm = bmesh.new(); bm.from_mesh(me)
        bm.faces.ensure_lookup_table()
        bmesh.ops.recalc_face_normals(bm, faces=[f for f in bm.faces if f.index not in s.fixe])
        bm.to_mesh(me); bm.free()
        me.polygons.foreach_set('use_smooth', s.l)
        col = me.color_attributes.new('Col', 'FLOAT_COLOR', 'POINT')
        for i, c in enumerate(s.c): col.data[i].color = (c[0], c[1], c[2], c[3] if len(c) > 3 else 1.0)      # la quatrième valeur dit la matière : 1 le pelage, 0 la truffe, l'ongle, le sabot
        me.color_attributes.active_color = col
        me.materials.append(mat)
        ob = bpy.data.objects.new(nom, me)
        ob.location = tuple(o)
        bpy.context.scene.collection.objects.link(ob)
        noms = sorted({k for p in s.p for k in p})
        for n in noms:
            g = ob.vertex_groups.new(name=n)
            for i, p in enumerate(s.p):
                if n in p: g.add([i], p[n], 'REPLACE')
        return ob

    def tris(s):
        return sum(len(f) - 2 for f in s.f)


def tube(F, C, W, H=None, cote=Y, n=8, e=2.0, coul=None, poids=None, bouts=(True, True), lisse=True, H2=None):
    """Loft le long des centres C : anneaux de demi-largeur W (selon `cote`) et demi-hauteur H (H2 vers le bas)."""
    C = np.array(C, float); N = len(C)
    W = np.broadcast_to(np.array(W, float), (N,))
    H = W if H is None else np.broadcast_to(np.array(H, float), (N,))
    H2 = H if H2 is None else np.broadcast_to(np.array(H2, float), (N,))
    cote = np.array(cote, float)
    an = []
    for i in range(N):
        t = unit(C[min(i + 1, N - 1)] - C[max(i - 1, 0)])
        sd = unit(cote - t * np.dot(cote, t))
        up = np.cross(t, sd)
        r = []
        for k in range(n):
            a = TAU * k / n
            ca, sa = math.cos(a), math.sin(a)
            cx = math.copysign(abs(ca) ** (2 / e), ca); cy = math.copysign(abs(sa) ** (2 / e), sa)
            p = C[i] + sd * W[i] * cx + up * (H[i] if cy >= 0 else H2[i]) * cy
            r.append(F.som(p, coul(i, cy, p) if coul else (1, 1, 1), poids(i, p) if poids else None))
        an.append(r)
    for i in range(N - 1):
        for k in range(n):
            F.face([an[i][k], an[i][(k + 1) % n], an[i + 1][(k + 1) % n], an[i + 1][k]], lisse)
    for bout, i in ((bouts[0], 0), (bouts[1], N - 1)):
        if bout:
            F.face(an[i] if i else list(reversed(an[i])), lisse and n > 6)
    return an


def boule(F, c, r, coul, poids=None, n=8, m=5, rot=None, lisse=True):
    """Ellipsoïde de centre c et de rayons r (3), éventuellement tourné par la matrice 3x3 `rot`."""
    c = np.array(c, float); r = np.broadcast_to(np.array(r, float), (3,))
    R = np.eye(3) if rot is None else np.array(rot, float)
    def pt(v): return c + R @ (np.array(v) * r)
    haut = F.som(pt((0, 0, 1)), coul, poids); bas = F.som(pt((0, 0, -1)), coul, poids)
    an = []
    for j in range(1, m):
        ph = math.pi * j / m
        an.append([F.som(pt((math.sin(ph) * math.cos(TAU * k / n), math.sin(ph) * math.sin(TAU * k / n), math.cos(ph))), coul, poids) for k in range(n)])
    for k in range(n):
        F.face([haut, an[0][k], an[0][(k + 1) % n]], lisse, True)      # déjà tournée vers le dehors : le recalcul de Blender se trompe sur une boule à demi enfoncée
        F.face([bas, an[-1][(k + 1) % n], an[-1][k]], lisse, True)
        for j in range(len(an) - 1):
            F.face([an[j][k], an[j + 1][k], an[j + 1][(k + 1) % n], an[j][(k + 1) % n]], lisse, True)


def pointe(F, a, b, r, coul, poids=None, n=6, courbe=None, coul2=None, lisse=True, cote=Y, aplat=1.0):
    """Corne, dent, griffe : de la base a à la pointe b, rayon r à la base. `courbe` décale le milieu."""
    a = np.array(a, float); b = np.array(b, float)
    cb = np.zeros(3) if courbe is None else np.array(courbe, float)
    ts = [0, 0.35, 0.7, 1.0]
    C = [a + (b - a) * t + cb * math.sin(math.pi * t) for t in ts]
    W = [r * (1 - t) ** 0.8 + min(.001, r * .06) for t in ts]      # le bout suit la taille : un millimètre, c'est une corne de vipère coupée net
    c2 = coul2 or coul
    tube(F, C, W, [w * aplat for w in W], cote=cote, n=n, coul=lambda i, cy, p: mel(coul, c2, ts[i]), poids=(lambda i, p: poids) if poids else None, lisse=lisse)


class Corps:
    """La ligne du corps, de la pointe de la queue au bout du museau, et tout ce qui se mesure dessus."""
    def __init__(s, spec):
        s.spec = spec
        st = spec['corps']
        s.K = len(st)
        s.P = np.array([a[:5] for a in st], float)
        s.E = np.array([a[5] if len(a) > 5 else 2.0 for a in st], float)
        s.os = [(n, a, b) for n, a, b, _ in spec['os']]

    def val(s, u):
        v = spline(s.P, u)
        v[2:] = np.maximum(v[2:], 0.004)
        return v

    def centre(s, u):
        v = s.val(u)
        return np.array([v[0], 0.0, v[1]])

    def repere(s, u):
        t = unit(s.centre(min(u + 0.03, s.K - 1)) - s.centre(max(u - 0.03, 0)))
        return t, np.cross(t, Y)

    def point(s, u, lat, haut):
        """Point dans l'anneau u : lat et haut entre -1 et 1 (fractions de la demi-largeur, de la demi-hauteur)."""
        v = s.val(u); t, up = s.repere(u)
        return s.centre(u) + Y * v[2] * lat + up * (v[3] if haut >= 0 else v[4]) * haut

    def surface(s, u, ang, k=1.0):
        """Point de la peau à l'angle ang (degrés : 0 = flanc gauche, 90 = dos, -90 = ventre)."""
        a = math.radians(ang); e = float(np.interp(u, range(s.K), s.E))
        ca, sa = math.cos(a), math.sin(a)
        return s.point(u, k * math.copysign(abs(ca) ** (2 / e), ca), k * math.copysign(abs(sa) ** (2 / e), sa))

    def poids(s, u):
        return poids_chaine(s.os, u)

    def haut_colonne(s, u):
        cc = s.spec['colonne']
        return float(np.interp(u, [c[0] for c in cc], [c[1] for c in cc]))

    def vertebre(s, u):
        return s.point(u, 0, s.haut_colonne(u))


# ------------------------------------------------------------------ l'animal vivant

def couleur_peau(spec, u, cy, p=None):
    pal = spec['coul']
    t = (cy + 1) / 2
    c = mel(pal['ventre'], pal['flanc'], doux(t / 0.42)) if t < 0.42 else mel(pal['flanc'], pal['dos'], doux((t - 0.42) / 0.4))
    if 'peau' in spec: c = spec['peau'](c, u, cy, p)
    return c


def os_armature(spec, C):
    """[(nom, tête, queue, parent)] : la colonne, les pattes des deux côtés, le souffle, les os en plus."""
    L = []
    for n, a, b, par in spec['os']:
        L.append((n, C.centre(a), C.centre(b), par))
    if spec.get('souffle'):
        m = C.centre((spec['souffle'][0] + spec['souffle'][1]) / 2)
        L.append(('souffle', m, m + np.array([0.3, 0, 0]), spec['souffle'][2]))
    for pat in spec['pattes']:
        P = np.array([p[:3] for p in pat['pts']], float)
        for cote, sy in (('G', 1), ('D', -1)):
            par = pat['parent']
            for b, a, c in pat['os']:
                nom = f"{b}_{pat['nom']}.{cote}"
                L.append((nom, P[a] * (1, sy, 1), P[c] * (1, sy, 1), par)); par = nom
    for n, a, b, par in spec.get('os_plus', []):
        L.append((n, np.array(a, float), np.array(b, float), par))
    return L


def armature(nom, os):
    arm = bpy.data.armatures.new(nom)
    ob = bpy.data.objects.new(nom, arm)
    bpy.context.scene.collection.objects.link(ob)
    bpy.context.view_layer.objects.active = ob
    bpy.ops.object.mode_set(mode='EDIT')
    for n, a, b, par in os:
        eb = arm.edit_bones.new(n)
        eb.head = tuple(a); eb.tail = tuple(b)
        if par: eb.parent = arm.edit_bones[par]
        eb.use_connect = False
    bpy.ops.object.mode_set(mode='OBJECT')
    return ob




# ------------------------------------------------------------------ les détails

def rot_vers(d, haut=(0, 0, 1)):
    """Matrice 3x3 dont l'axe z local pointe vers d (pour orienter une boule aplatie)."""
    z = unit(d); x = unit(np.cross(haut, z)) if abs(np.dot(unit(haut), z)) < 0.98 else np.array([1.0, 0, 0])
    y = np.cross(z, x)
    return np.stack([x, y, z], axis=1)


def oreille(F, base, d, long, larg, ep, coul, dedans, poids, n=8, m=5, face=(1, 0, 0)):
    """Une oreille gauche : une boule aplatie de la base vers d, l'intérieur (plus clair) tourné vers `face`."""
    d = unit(d); f = unit(np.array(face, float) - d * np.dot(face, d))
    R = np.stack([np.cross(f, d), f, d], axis=1)
    c = np.array(base, float) + d * long * 0.9
    boule(F, c, (larg, ep, long), coul, poids, n=n, m=m, rot=R)
    boule(F, c + f * ep * 0.75 - d * long * 0.05, (larg * 0.68, ep * 0.5, long * 0.74), dedans, poids, n=n, m=4, rot=R)


def crete(F, C, u0, u1, n, haut, larg, coul, dents=0.0, h0=1.0):
    """Une crinière ou une crête le long du dos, de u0 à u1. `dents` > 0 la découpe en pointes."""
    pts, W, H, us = [], [], [], []
    for i in range(n):
        t = i / (n - 1); u = u0 + (u1 - u0) * t
        k = math.sin(math.pi * (0.08 + 0.84 * t)) ** 0.5
        if dents: k *= 1 - dents * (i % 2)
        hh = haut(t) if callable(haut) else haut
        _, up = C.repere(u)
        pts.append(C.point(u, 0, h0 * 0.9) + up * hh * k * 0.5); W.append(larg * (0.5 + 0.5 * k)); H.append(hh * k * 0.5 + 0.005); us.append(u)
    tube(F, pts, W, H, cote=Y, n=6, coul=lambda i, cy, p: coul(i / (n - 1), cy) if callable(coul) else coul,
         poids=lambda i, p: C.poids(us[i]))


def exporte(sortie):
    bpy.ops.export_scene.gltf(filepath=sortie, export_format='GLB', export_yup=True, export_apply=False,
                              export_vertex_color='ACTIVE', export_all_vertex_colors=False, export_skins=True,
                              export_animations=False, export_cameras=False, export_lights=False, export_texcoords=False)


def chaine(noms, idx, parent):
    L = []
    for n, (a, b) in zip(noms, zip(idx, idx[1:])):
        L.append((n, a, b, parent)); parent = n
    return L


def materiau(nom, rug=0.8):
    m = bpy.data.materials.new(nom)
    m.use_nodes = True
    m.node_tree.nodes.get('Principled BSDF').inputs['Roughness'].default_value = rug
    return m
