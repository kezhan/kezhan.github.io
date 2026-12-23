# Bibliothèque de modélisation pour « Le musée des dinosaures ».
# Tourne avec Blender en Python (pip install bpy). Tout est fabriqué par le code :
#   - l'animal vivant : un corps « lofté » le long de la colonne (anneaux elliptiques), des pattes, une
#     armature, des poids de peau, deux animations (marche, repos) ;
#   - son squelette : des pièces séparées (crâne, cou, dos, bassin, queue, pattes…), calculées à partir
#     du même corps, donc le squelette tient exactement dans l'animal.
# Repère Blender : x vers l'avant (le museau), y vers la gauche, z vers le haut, en mètres.
import bpy, bmesh, math, os, tempfile
import numpy as np
from mathutils import Matrix, Vector

Y = np.array([0.0, 1.0, 0.0])
BLANC = (0.5, 0.012)        # un coin tout blanc de l'image de peau : là, seule la couleur du sommet compte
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
        s.v, s.c, s.p, s.f, s.l, s.uv, s.fuv = [], [], [], [], [], [], {}

    def som(s, p, c, poids=None, uv=None):
        s.v.append((float(p[0]), float(p[1]), float(p[2]))); s.c.append(c); s.p.append(poids or {}); s.uv.append(uv or BLANC)
        return len(s.v) - 1

    def face(s, idx, lisse=True, uvs=None):
        """uvs : pour une face à cheval sur la couture de l'image, la place de chaque coin dans l'image."""
        if uvs: s.fuv[len(s.f)] = uvs
        s.f.append(tuple(idx)); s.l.append(lisse)

    def miroir(s, depuis, renomme=None):
        """Recopie en miroir (y -> -y) tout ce qui a été ajouté depuis l'indice de sommet `depuis`."""
        nv, nf = len(s.v), len(s.f)
        f0 = next((i for i, f in enumerate(s.f) if min(f) >= depuis), nf)
        for i in range(depuis, nv):
            x, y, z = s.v[i]
            p = s.p[i]
            if renomme: p = {renomme(k): w for k, w in p.items()}
            s.som((x, -y, z), s.c[i], p, s.uv[i])
        for i in range(f0, nf):
            s.face([j - depuis + nv for j in reversed(s.f[i])], s.l[i], list(reversed(s.fuv[i])) if i in s.fuv else None)

    def objet(s, nom, mat, centre=False):
        me = bpy.data.meshes.new(nom)
        v = np.array(s.v, float)
        o = np.zeros(3)
        if centre and len(v):
            o = (v.min(0) + v.max(0)) / 2
            v = v - o
        me.from_pydata([tuple(p) for p in v], [], s.f)
        bm = bmesh.new(); bm.from_mesh(me)
        bmesh.ops.recalc_face_normals(bm, faces=bm.faces)
        bm.to_mesh(me); bm.free()
        me.polygons.foreach_set('use_smooth', s.l)
        col = me.color_attributes.new('Col', 'FLOAT_COLOR', 'POINT')
        for i, c in enumerate(s.c): col.data[i].color = (c[0], c[1], c[2], 1.0)
        me.color_attributes.active_color = col
        if any(u != BLANC for u in s.uv):
            uvl = me.uv_layers.new(name='UVMap')
            for pol in me.polygons:
                fu = dict(zip(s.f[pol.index], s.fuv[pol.index])) if pol.index in s.fuv else None
                for j, li in enumerate(pol.loop_indices):
                    vi = me.loops[li].vertex_index
                    uvl.data[li].uv = fu[vi] if fu and vi in fu else s.uv[vi]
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


def tube(F, C, W, H=None, cote=Y, n=8, e=2.0, coul=None, poids=None, bouts=(True, True), lisse=True, H2=None, uv=None):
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
            r.append(F.som(p, coul(i, cy, p) if coul else (1, 1, 1), poids(i, p) if poids else None, uv(i, k / n) if uv else None))
        an.append(r)
    for i in range(N - 1):
        for k in range(n):
            F.face([an[i][k], an[i][(k + 1) % n], an[i + 1][(k + 1) % n], an[i + 1][k]], lisse,
                   [uv(i, k / n), uv(i, 1.0), uv(i + 1, 1.0), uv(i + 1, k / n)] if uv and k == n - 1 else None)
    for bout, i in ((bouts[0], 0), (bouts[1], N - 1)):
        if bout:
            F.face(an[i] if i else list(reversed(an[i])), lisse and n > 6)
    return an


def boule(F, c, r, coul, poids=None, n=8, m=5, rot=None, lisse=True, uv=None):
    """Ellipsoïde de centre c et de rayons r (3), éventuellement tourné par la matrice 3x3 `rot`."""
    c = np.array(c, float); r = np.broadcast_to(np.array(r, float), (3,))
    R = np.eye(3) if rot is None else np.array(rot, float)
    def pt(v): return c + R @ (np.array(v) * r)
    haut = F.som(pt((0, 0, 1)), coul, poids, uv); bas = F.som(pt((0, 0, -1)), coul, poids, uv)
    an = []
    for j in range(1, m):
        ph = math.pi * j / m
        an.append([F.som(pt((math.sin(ph) * math.cos(TAU * k / n), math.sin(ph) * math.sin(TAU * k / n), math.cos(ph))), coul, poids, uv) for k in range(n)])
    for k in range(n):
        F.face([haut, an[0][k], an[0][(k + 1) % n]], lisse)
        F.face([bas, an[-1][(k + 1) % n], an[-1][k]], lisse)
        for j in range(len(an) - 1):
            F.face([an[j][k], an[j + 1][k], an[j + 1][(k + 1) % n], an[j][(k + 1) % n]], lisse)


def pointe(F, a, b, r, coul, poids=None, n=6, courbe=None, coul2=None, lisse=True, cote=Y, aplat=1.0, ts=(0, 0.35, 0.7, 1.0), bouts=(True, True)):
    """Corne, dent, griffe : de la base a à la pointe b, rayon r à la base. `courbe` décale le milieu."""
    a = np.array(a, float); b = np.array(b, float)
    cb = np.zeros(3) if courbe is None else np.array(courbe, float)
    C = [a + (b - a) * t + cb * math.sin(math.pi * t) for t in ts]
    W = [r * (1 - t) ** 0.8 + 0.001 for t in ts]
    c2 = coul2 or coul
    tube(F, C, W, [w * aplat for w in W], cote=cote, n=n, coul=lambda i, cy, p: mel(coul, c2, ts[i]), poids=(lambda i, p: poids) if poids else None, lisse=lisse, bouts=bouts)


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

    def peau(s, u, ang, k=1.0):
        """Comme `surface`, plus les bosses de la chair (cuisses, épaules, joues, arcades…) : le squelette, lui, les ignore.
        Une bosse : (u, angle, étendue en u, étendue en degrés, hauteur en mètres) ; elle existe des deux côtés."""
        p = s.surface(u, ang, k)
        B = s.spec.get('bosses')
        if not B: return p
        h = 0.0
        a = (ang + 90) % 360 - 90               # entre -90 et 270
        for ub, ab, du, da, hb in B:
            if abs(u - ub) > 2.6 * du: continue
            for am in (ab, 180 - ab):
                d = abs(a - ((am + 90) % 360 - 90)); d = min(d, 360 - d)
                if d < 2.6 * da: h += hb * math.exp(-((u - ub) / du) ** 2 - (d / da) ** 2)
                if ab == 90 or ab == -90: break
        if h == 0: return p
        c = s.centre(u)
        return p + unit(p - c) * h

    def poids(s, u):
        return poids_chaine(s.os, u)

    def haut_colonne(s, u):
        cc = s.spec['colonne']
        return float(np.interp(u, [c[0] for c in cc], [c[1] for c in cc]))

    def vertebre(s, u):
        return s.point(u, 0, s.haut_colonne(u))


# ------------------------------------------------------------------ l'animal vivant

def _h(i, j, k):
    x = math.sin(i * 127.1 + j * 311.7 + k * 74.7) * 43758.5453
    return x - math.floor(x)


def bruit(p, s=1.0):
    """Bruit lisse entre 0 et 1 au point p (3 nombres), de taille de grain s (en mètres)."""
    x, y, z = p[0] / s, p[1] / s, p[2] / s
    i, j, k = math.floor(x), math.floor(y), math.floor(z)
    fx, fy, fz = doux(x - i), doux(y - j), doux(z - k)
    def L(a, b, t): return a + (b - a) * t
    return L(L(L(_h(i, j, k), _h(i + 1, j, k), fx), L(_h(i, j + 1, k), _h(i + 1, j + 1, k), fx), fy),
             L(L(_h(i, j, k + 1), _h(i + 1, j, k + 1), fx), L(_h(i, j + 1, k + 1), _h(i + 1, j + 1, k + 1), fx), fy), fz)


def motifs(spec, c, p, u, cy):
    """Les motifs peints sur la peau : raies, taches, grain. p : le point (le côté droit est peint comme le gauche)."""
    pal = spec['coul']; T = spec.get('taille_motif', 1.0)
    q = (p[0], abs(p[1]), p[2])
    g = bruit(q, .16 * T) - .5 + (bruit(q, .07 * T) - .5) * .6
    k = 1 + pal.get('grain', .05) * g
    return (c[0] * k, c[1] * k, c[2] * k)


def couleur_peau(spec, u, cy, p=None):
    pal = spec['coul']
    t = (cy + 1) / 2
    c = mel(pal['ventre'], pal['flanc'], doux((t - .12) / 0.36)) if t < 0.48 else mel(pal['flanc'], pal['dos'], doux((t - 0.48) / 0.36))
    if 'echine' in pal: c = mel(c, pal['echine'], doux((cy - .86) / .14) * .8)
    if p is not None: c = motifs(spec, c, p, u, cy)
    for cle, sens in (('bec', 1), ('bout', -1)):          # le bec (ou le bout de la queue) change de couleur
        if cle in pal:
            k = doux(sens * (u - pal[cle + '_u']) / pal.get(cle + '_l', .5))
            if k > 0: c = mel(c, pal[cle], k * pal.get(cle + '_force', 1))
    return c


# L'image de peau : 512 x 256 points. En haut (les trois quarts), le corps déroulé : de la queue (à gauche) au museau,
# et du ventre (en bas) au dos (au milieu) puis au ventre de l'autre côté. En bas, une bande pour les pattes (du haut
# de la patte, à gauche, au pied) et un liseré blanc. L'image multiplie la couleur des sommets : blanc = rien.
TW, TH = 512, 256
V_CORPS = (.27, .995); V_PATTE = (.035, .25); PW = 160


def uv_corps(C, u, a):
    return (.002 + .996 * u / (C.K - 1), V_CORPS[0] + (V_CORPS[1] - V_CORPS[0]) * a)


def uv_patte(t, a):
    return (.012 + .29 * t, V_PATTE[0] + (V_PATTE[1] - V_PATTE[0]) * a)


def uv_plus(x, y):
    """La zone libre, en bas à droite de l'image : pour une collerette, une aile, des plaques… (x, y entre 0 et 1)."""
    return (.35 + .64 * x, V_PATTE[0] + (V_PATTE[1] - V_PATTE[0]) * y)


class Toile:
    def __init__(s, spec, graine=5):
        s.spec = spec; s.K = len(spec['corps']); s.rnd = np.random.RandomState(graine)
        s.h = int(round((V_CORPS[1] - V_CORPS[0]) * TH)); s.hp = int(round((V_PATTE[1] - V_PATTE[0]) * TH))
        s.img = np.ones((TH, TW, 3))
        a = (np.arange(s.h) + .5) / s.h
        s.U, s.A = np.meshgrid((np.arange(TW) + .5) / TW * (s.K - 1), a)
        s.CY = -np.cos(TAU * s.A)                       # -1 au ventre, 1 sur le dos
        s.corps = np.ones((s.h, TW, 3)); s.patte = np.ones((s.hp, PW, 3)); s.plus = np.ones((s.hp, TW - 170, 3))
        s.T, _ = np.meshgrid((np.arange(PW) + .5 - .012 * TW) / (.29 * TW), np.arange(s.hp))
        s.PX, s.PY = np.meshgrid((np.arange(TW - 170) + .5 - (.35 * TW - 170)) / (.64 * TW), (np.arange(s.hp) + .5) / s.hp)

    def bruit(s, nu, na, forme=None):
        """Bruit lisse (0..1), le même des deux côtés de l'animal ; nu, na : nombre de grains en long et en travers."""
        from PIL import Image
        h, w = forme or (s.h, TW)
        g = s.rnd.rand(max(2, na // 2 + 2), max(2, nu + 2)).astype(np.float32)
        im = np.asarray(Image.fromarray(g).resize((w, (h + 1) // 2), Image.BICUBIC))
        if forme: return np.clip(np.asarray(Image.fromarray(g).resize((w, h), Image.BICUBIC)), 0, 1)
        return np.clip(np.vstack([im, im[::-1]])[:h], 0, 1)

    @staticmethod
    def doux(x): x = np.clip(x, 0, 1); return x * x * (3 - 2 * x)

    def teinte(s, masque, coul, zone='corps'):
        z = getattr(s, zone)
        z *= 1 - masque[..., None] * (1 - np.clip(np.array(coul), 0, 1)[None, None, :])

    def raies(s, f, coul, u=(0, 99), bas=-.2, long=.8, penche=.1, ondule=.25, large=.5, bord=.14, force=1.0, dec=0.0):
        """Des raies en travers du dos, qui s'affinent en descendant sur les flancs."""
        ph = s.U * f + dec + penche * (1 - s.CY) + ondule * (s.bruit(int(s.K * 1.2), 6) - .5) + .08 * (s.bruit(s.K * 5, 24) - .5)
        k = .5 + .5 * np.sin(ph * TAU)
        haut = s.doux((s.CY - bas) / long)
        m = s.doux((k - (1 - large * haut)) / bord) * s.doux((s.U - u[0]) / .5) * s.doux((u[1] - s.U) / .5)
        s.teinte(m * force, coul)

    def taches(s, coul, grain=(40, 16), seuil=.58, bord=.06, bas=-.6, haut=2.0, u=(0, 99), force=1.0):
        k = s.bruit(*grain) * .7 + s.bruit(grain[0] * 2, grain[1] * 2) * .3
        m = s.doux((k - seuil) / bord) * s.doux((s.CY - bas) / .4) * s.doux((haut - s.CY) / .3) * s.doux((s.U - u[0]) / .5) * s.doux((u[1] - s.U) / .5)
        s.teinte(m * force, coul)

    def bande_dos(s, coul, large=.25, force=1.0, u=(0, 99)):
        s.teinte(s.doux((s.CY - (1 - large)) / (large * .7)) * force * s.doux((s.U - u[0]) / .5) * s.doux((u[1] - s.U) / .5), coul)

    def anneaux_pattes(s, coul, n=4, de=.25, force=.8, large=.45):
        k = .5 + .5 * np.sin((s.T * n + .3 * (s.bruit(6, 4, (s.hp, PW)) - .5)) * TAU)
        s.teinte(s.doux((k - (1 - large)) / .15) * s.doux((s.T - de) / .15) * force, coul, 'patte')

    def ecailles(s, taille=7, force=.16, zone='corps'):
        """Un pavage de petites écailles rondes : le bord de chacune est un peu plus sombre."""
        z = getattr(s, zone); h, w = z.shape[:2]
        ny, nx = h // taille + 3, w // taille + 3
        px = (np.arange(nx)[None, :] + s.rnd.rand(ny, nx) * .8 + .1) * taille - taille
        py = (np.arange(ny)[:, None] + s.rnd.rand(ny, nx) * .8 + .1) * taille - taille
        ton = s.rnd.rand(ny, nx)
        X, Yy = np.meshgrid(np.arange(w) + .5, np.arange(h) + .5)
        ci, cj = (Yy // taille).astype(int) + 1, (X // taille).astype(int) + 1
        d1 = np.full((h, w), 1e9); d2 = np.full((h, w), 1e9); t1 = np.zeros((h, w))
        for di in (-1, 0, 1):
            for dj in (-1, 0, 1):
                i = np.clip(ci + di, 0, ny - 1); j = np.clip(cj + dj, 0, nx - 1)
                d = np.hypot(X - px[i, j], Yy - py[i, j])
                pres = d < d1
                d2 = np.where(pres, d1, np.minimum(d2, d)); t1 = np.where(pres, ton[i, j], t1); d1 = np.where(pres, d, d1)
        bordure = 1 - s.doux((d2 - d1) / (taille * .32))
        z *= (1 - force * bordure - force * .45 * (t1 - .5))[..., None]

    def grain(s, force=.05, zone='corps'):
        z = getattr(s, zone); z *= (1 + force * (s.rnd.rand(*z.shape[:2]) - .5) * 2)[..., None]

    def image(s, chemin):
        from PIL import Image
        v0 = TH - int(round(V_CORPS[1] * TH)); s.img[v0:v0 + s.h] = s.corps[::-1]          # dans le fichier, le haut de l'image est v = 1
        p0 = TH - int(round(V_PATTE[1] * TH)); s.img[p0:p0 + s.hp, :PW] = s.patte[::-1]; s.img[p0:p0 + s.hp, 170:] = s.plus[::-1]
        s.img[v0 + s.h:p0] = s.corps[0][None]; s.img[:v0] = s.corps[-1][None]              # pas de liseré entre les zones
        Image.fromarray((np.clip(s.img, 0, 1) * 255).astype(np.uint8)).save(chemin, quality=88)
        return chemin


def motif_defaut(T):
    T.ecailles(); T.ecailles(zone='patte'); T.grain()


def peau_fine(T, taille=6, force=.16):
    T.ecailles(taille, force); T.ecailles(taille, force, zone='patte'); T.ecailles(taille, force * .7, zone='plus'); T.grain()


def ombre_creux(ob, rayon, force=.55, n=20, graine=3):
    """Assombrit les creux (dessous du ventre, plis des pattes, pied des plaques) : pour chaque sommet, la part de
    ciel cachée par le reste de l'animal dans un rayon donné. Donne du volume sans rien coûter au jeu."""
    from mathutils.bvhtree import BVHTree
    import random
    me = ob.data
    V = [v.co.copy() for v in me.vertices]
    arbre = BVHTree.FromPolygons(V, [tuple(p.vertices) for p in me.polygons])
    rnd = random.Random(graine)
    dirs = []
    while len(dirs) < n:
        d = Vector((rnd.uniform(-1, 1), rnd.uniform(-1, 1), rnd.uniform(-1, 1)))
        if 0.2 < d.length < 1: dirs.append(d.normalized())
    col = me.color_attributes['Col'].data
    N = [v.normal.copy() for v in me.vertices]
    occ = []
    for i, v in enumerate(V):
        nrm = N[i]; cache = 0; tot = 0
        for d in dirs:
            k = d.dot(nrm)
            if k < 0: d = -d; k = -k
            if k < .15: continue
            tot += k
            if arbre.ray_cast(v + nrm * rayon * .04, d, rayon)[0] is not None: cache += k
        occ.append(cache / tot if tot else 0)
    # un petit lissage entre voisins, pour une ombre douce
    vois = [[] for _ in V]
    for e in me.edges: a, b = e.vertices; vois[a].append(b); vois[b].append(a)
    for _ in range(2):
        occ = [.5 * occ[i] + .5 * (sum(occ[j] for j in vois[i]) / len(vois[i]) if vois[i] else occ[i]) for i in range(len(V))]
    for i, o in enumerate(occ):
        k = 1 - force * doux(o * 1.25)
        c = col[i].color
        col[i].color = (c[0] * k, c[1] * k * (1 - .04 * o), c[2] * k, 1.0)


def patte_chair(F, spec, pat, cote, C=None):
    """Une patte du côté gauche (y > 0) ; l'appelant la recopie en miroir."""
    pal = spec['coul']
    P = np.array([p[:5] for p in pat['pts']], float)
    K = len(P)
    N = pat.get('anneaux', 4 * (K - 1) + 1)
    us = np.linspace(0, K - 1, N)
    V = np.array([spline(P, u) for u in us])
    V[:, 3:] = np.maximum(V[:, 3:], 0.01)
    if pat.get('arrondi', True):      # le haut de la cuisse s'arrondit en dôme et rentre dans le corps
        d1 = V[0].copy(); d1[2] += d1[3] * 0.2; d1[1] -= d1[4] * 0.22; d1[3:] *= 0.82
        d0 = V[0].copy(); d0[2] += d0[3] * 0.34; d0[1] -= d0[4] * 0.4; d0[3:] *= 0.45
        V = np.vstack([d0, d1, V]); us = np.concatenate([[0.0, 0.0], us]); N += 2
    os = [(f"{b}_{pat['nom']}.G", a, c) for b, a, c in pat['os']]
    racine = pat.get('racine')
    def poids(i, p):
        w = poids_chaine(os, us[i])
        if racine and us[i] < 0.5:   # le haut de la patte reste accroché au corps
            k = 1 - us[i] / 0.5
            w = {n: x * (1 - 0.6 * k) for n, x in w.items()}; w[racine] = 0.6 * k
        return w
    bas = pal.get('patte', mel(pal['flanc'], pal['dos'], 0.7))
    haut_cy = pat.get('cy', .1)
    xs = [st[0] for st in spec['corps']]
    suit = C is not None and all(b > a for a, b in zip(xs, xs[1:]))
    def coul(i, cy, p):
        t = us[i] / (K - 1)
        if suit:                        # en haut, la patte porte les mêmes couleurs et les mêmes raies que le flanc qu'elle touche
            ul = float(np.interp(p[0], xs, range(len(xs)))); v = C.val(ul)
            ce = (p[2] - v[1]) / (v[3] if p[2] > v[1] else v[4])
            c = couleur_peau(spec, ul, max(-.05 - .2 * t, min(1.0, ce)), p)
        else:
            c = couleur_peau(spec, None, haut_cy - .25 * t, p)
        dedans = doux((V[i][1] - p[1]) / max(V[i][4], .01) * 1.2)          # la face interne est plus claire, comme le ventre
        c = mel(c, pal['ventre'], .5 * dedans * (1 - .5 * t))
        c = mel(c, bas, doux((t - .3) / .7) * pal.get('patte_force', .55))
        return c
    tube(F, V[:, :3], V[:, 4], V[:, 3], cote=Y, n=pat.get('cotes', 10), coul=coul, poids=poids, uv=lambda i, a: uv_patte(us[i] / (K - 1), a))
    fin = V[-1]; w_pied = {os[-1][0]: 1.0}
    c_pied = coul(N - 1, 0, (fin[0], fin[1] + fin[4], fin[2]))
    ongle = pal.get('ongle', lin('#3a3230'))
    r = fin[3]
    if pat['pied'] == 'rond':          # un pied en colonne, comme celui d'un éléphant, avec ses ongles devant
        boule(F, (fin[0] + r * 0.2, fin[1], r * 0.5), (r * 1.32, r * 1.2, r * 0.56), mel(c_pied, bas, .5), w_pied, n=10, m=4)
        ng = pat.get('ongles', 3)
        if ng == 1:                     # diplodocus : une seule grande griffe, au pouce
            a = np.array([fin[0] + r * .9, fin[1] - r * .7, r * .5])
            pointe(F, a, a + np.array([r * .9, -r * .35, -r * .42]), r * .36, ongle, w_pied, n=6, courbe=(0, 0, r * .2))
        else:
            for k in range(ng):
                a = (k - (ng - 1) / 2) * (1.9 / max(ng, 3))
                boule(F, (fin[0] + r * 0.2 + r * 1.22 * math.cos(a), fin[1] + r * 1.12 * math.sin(a), r * 0.3), (r * 0.34, r * 0.3, r * 0.34), ongle, w_pied, n=6, m=4)
    elif pat['pied'] == 'griffes':     # trois doigts posés à plat, chacun fini par une griffe, et un petit doigt en arrière
        L = pat.get('doigt', r * 4)
        for k in (-1, 0, 1):
            a = np.array([fin[0] - r * .2, fin[1], max(fin[2], r * 0.8)])
            d = np.array([math.cos(k * 0.42), math.sin(k * 0.42), 0.0])
            Ld = L * (1 - 0.16 * abs(k))
            pts = [a, a + d * Ld * .3 + (0, 0, -r * .15), a + d * Ld * .62, a + d * Ld * .8]
            for q in pts[1:]: q[2] = r * .46
            pts[3][2] = r * .36
            tube(F, pts, [r * .7, r * .62, r * .52, r * .36], [r * .6, r * .5, r * .44, r * .32], n=7, cote=np.cross(d, (0, 0, 1)),
                 coul=lambda i, cy, p: mel(c_pied, bas, .3 + .15 * i), poids=lambda i, p: w_pied, bouts=(False, True))
            b = pts[3] + d * Ld * .3; b[2] = r * .05
            pointe(F, pts[3], b, r * .34, ongle, w_pied, n=6, courbe=(0, 0, r * .3))
        a = np.array([fin[0], fin[1], max(fin[2], r)])
        pointe(F, a, a + np.array([-L * 0.36, -r * 1.1, -r * .3]), r * 0.42, c_pied, w_pied, n=5, coul2=ongle)
    elif pat['pied'] == 'main':
        L = pat.get('doigt', r * 2.5)
        d = unit(V[-1][:3] - V[-2][:3])
        boule(F, fin[:3] + d * r * .3, r * 1.15, c_pied, w_pied, n=7, m=4)
        for k in pat.get('doigts', (-1, 1)):
            a = fin[:3] + Y * k * r * .5
            pointe(F, a, a + d * L + Y * k * L * 0.38, r * 0.62, c_pied, w_pied, n=6, coul2=ongle, courbe=(0, 0, -L * 0.3))


def oeil_place(spec, C):
    """(centre du globe, direction du regard, rayon) de l'œil gauche."""
    uo, ao, ro = spec['oeil']
    ro = ro * spec.get('oeil_k', 1.45)
    p = C.peau(uo, ao, 0.97); t, up = C.repere(uo)
    nrm = p - C.centre(uo); nrm = unit(nrm - t * np.dot(nrm, t))
    d = unit(nrm * .55 + Y * .6 + t * .12)
    return p - d * ro * .28, d, ro, t


def tete_chair(F, C, spec):
    """Les yeux (iris, pupille, reflet, paupière qui cligne), l'arcade, les narines, la bouche, les dents."""
    pal = spec['coul']
    noir, blanc = lin('#120e0c'), lin('#ffffff')
    c, d, ro, t = oeil_place(spec, C)
    uo = spec['oeil'][0]
    wt = C.poids(uo)
    a = unit(t - d * np.dot(t, d)); b = np.cross(d, a)
    R = np.column_stack([a, b, d])
    peau = couleur_peau(spec, uo, .75)
    sombre = mel(peau, noir, 0.55)
    boule(F, c - d * ro * .12, (ro * 1.3, ro * 1.3, ro * .9), sombre, wt, n=10, m=4, rot=R)            # le tour de l'œil
    iris = pal.get('iris', lin('#f2a81d'))
    boule(F, c, ro, iris, wt, n=10, m=6, rot=R)
    boule(F, c + d * ro * .62, (ro * .56, ro * .62, ro * .42), noir, wt, n=8, m=4, rot=R)             # la pupille
    boule(F, c + d * ro * .88 + b * ro * -.3 + a * ro * .26, ro * .2, blanc, wt, n=6, m=3)             # le reflet : un œil vivant
    boule(F, c, ro * .5, mel(peau, noir, .3), {'paupiere.G': 1.0}, n=10, m=6, rot=R)                   # la paupière, cachée dans l'œil ; elle gonfle pour cligner
    _, up = C.repere(uo)
    k = spec.get('arcade', 1.0)
    if k:
        boule(F, c + up * ro * 1.02 + d * ro * .1 + t * ro * .15, (ro * 1.75 * k, ro * .8 * k, ro * .62 * k), mel(peau, pal['dos'], .5), wt, n=8, m=4,
              rot=np.column_stack([unit(t - up * .16), d, np.cross(unit(t - up * .16), d)]))
    if 'narine' in spec:
        un, a_n, rn = spec['narine']
        pn = C.peau(un, a_n, 0.99); tn, _ = C.repere(un)
        boule(F, pn, (rn * 1.5, rn, rn), mel(pal['dos'], noir, 0.75), C.poids(un), n=6, m=3, rot=np.column_stack([tn, Y, np.cross(tn, Y)]))
    if 'bouche' in spec:
        u0, u1, a0, a1, rb = spec['bouche'][:5]
        nb = 10
        us = [u0 + (u1 - u0) * i / (nb - 1) for i in range(nb)]
        sourire = spec.get('sourire', 10)
        angs = [a0 + (a1 - a0) * (i / (nb - 1)) ** 1.6 + sourire * max(0, 1 - i / 2.2) ** 2 for i in range(nb)]
        pts = [C.peau(us[i], angs[i], 1.005) for i in range(nb)]
        tube(F, pts, [rb * (0.45 + 0.55 * math.sin(math.pi * (0.12 + 0.86 * i / (nb - 1)))) for i in range(nb)], n=5,
             coul=lambda i, cy, p: mel(pal['ventre'], noir, 0.78), poids=lambda i, p: C.poids(us[i]))
        dn = spec.get('dents_chair')
        if dn:
            for i in range(dn['n']):
                f = (i + .5) / dn['n']; u = dn['u'][0] + (dn['u'][1] - dn['u'][0]) * f
                ang = float(np.interp(u, us, angs)) + dn.get('da', 2)
                q = C.peau(u, ang, 1.0); _, upq = C.repere(u)
                Ld = dn['long'] * (.6 + .4 * math.sin(math.pi * (.15 + .8 * f))) * (1 if i % 2 else .78)
                pointe(F, q, q - upq * Ld + Y * Ld * .12, dn['r'], lin('#fffbee'), C.poids(u), n=5, ts=(0, .5, 1.0), bouts=(False, True))


def chair(spec):
    C = Corps(spec); F = Forme()
    pal = spec['coul']
    N, n = spec.get('anneaux', 46), spec.get('cotes', 13)       # assez d'anneaux et de côtés pour un corps bien rond et des motifs nets
    us = np.linspace(0, C.K - 1, N)
    an = []
    ssouf = spec.get('souffle')
    for u in us:
        w = C.poids(u)
        if ssouf and ssouf[0] < u < ssouf[1]:
            k = 0.5 * math.sin(math.pi * (u - ssouf[0]) / (ssouf[1] - ssouf[0])) ** 2
            w = {a: b * (1 - k) for a, b in w.items()}; w['souffle'] = k
        r = []
        for k in range(n):
            ang = -90 + 360 * k / n           # on part du ventre : la couture de l'image de peau est dessous
            cy = math.sin(math.radians(ang))
            p = C.peau(u, ang)
            r.append(F.som(p, couleur_peau(spec, u, cy, p), w, uv_corps(C, u, k / n)))
        an.append(r)
    for i in range(N - 1):
        for k in range(n):
            F.face([an[i][k], an[i][(k + 1) % n], an[i + 1][(k + 1) % n], an[i + 1][k]], True,
                   [uv_corps(C, us[i], k / n), uv_corps(C, us[i], 1.0), uv_corps(C, us[i + 1], 1.0), uv_corps(C, us[i + 1], k / n)] if k == n - 1 else None)
    F.face(list(reversed(an[0]))); F.face(an[-1])
    renomme = lambda nom: nom.replace('.G', '.D')
    d0 = len(F.v)
    tete_chair(F, C, spec)
    F.miroir(d0, renomme)
    for pat in spec['pattes']:
        d0 = len(F.v)
        (pat.get('chair_fait') or (lambda F, C, pat: patte_chair(F, spec, pat, 1, C)))(F, C, pat)
        F.miroir(d0, renomme)
    if 'extras' in spec: spec['extras'](F, C, True)
    return F, C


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
    c, d, ro, t = oeil_place(spec, C)                    # une paupière de chaque côté : le jeu la fait cligner
    for cote, sy in (('G', 1), ('D', -1)):
        L.append((f'paupiere.{cote}', c * (1, sy, 1), (c + d * ro) * (1, sy, 1), 'tete'))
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


def rot_monde(rx=0.0, ry=0.0, rz=0.0):
    return Matrix.Rotation(rz, 3, 'Z') @ Matrix.Rotation(ry, 3, 'Y') @ Matrix.Rotation(rx, 3, 'X')


def animer(arm, nom, T, pose):
    """pose(phase) -> {os: dict(r=(rx, ry, rz) en repère monde, d=(dx, dy, dz), e=échelle)} ; une image par pas."""
    bpy.context.view_layer.objects.active = arm
    bpy.ops.object.mode_set(mode='POSE')
    for pb in arm.pose.bones:
        pb.rotation_mode = 'QUATERNION'
    touches = set()
    for f in range(T + 1):
        P = pose(TAU * f / T)
        touches |= set(P)
    for f in range(T + 1):
        P = pose(TAU * (f % T) / T)
        for n in touches:
            pb = arm.pose.bones[n]; d = P.get(n, {})
            B = pb.bone.matrix_local.to_3x3()
            R = rot_monde(*d.get('r', (0, 0, 0)))
            pb.rotation_quaternion = (B.inverted() @ R @ B).to_quaternion()
            pb.keyframe_insert('rotation_quaternion', frame=f)
            if any('d' in pose(TAU * g / T).get(n, {}) for g in (0, 1)):
                pb.location = B.inverted() @ Vector(d.get('d', (0, 0, 0)))
                pb.keyframe_insert('location', frame=f)
            if any('e' in pose(TAU * g / T).get(n, {}) for g in (0, 1)):
                e = d.get('e', 1.0); pb.scale = (e, e, e)
                pb.keyframe_insert('scale', frame=f)
    bpy.ops.object.mode_set(mode='OBJECT')
    ad = arm.animation_data
    act = ad.action; act.name = nom
    tr = ad.nla_tracks.new(); tr.name = nom
    tr.strips.new(nom, 0, act)
    ad.action = None
    for pb in arm.pose.bones:
        pb.rotation_quaternion = (1, 0, 0, 0); pb.location = (0, 0, 0); pb.scale = (1, 1, 1)


def pose_marche(spec):
    """Une marche en boucle. Quadrupède : les quatre pattes se suivent ; bipède : une patte puis l'autre."""
    quad = spec['allure'] == 'quadrupede'
    A = spec.get('pas', 0.34)
    queue = [n for n, a, b, p in spec['os'] if n.startswith('queue')]
    cou = [n for n, a, b, p in spec['os'] if n.startswith('cou')]
    def pose(ph):
        P = {}
        for pat in spec['pattes']:
            av = pat['nom'] == 'av'
            if av and not quad:
                for c, sg in (('G', 1), ('D', -1)):
                    P[f"haut_av.{c}"] = dict(r=(0, 0.08 * math.sin(ph * 2 + sg), 0))
                continue
            for c, dec in (('G', 0.0), ('D', math.pi)):
                p = ph + dec + (math.pi / 2 if av else 0)
                s, co = math.sin(p), math.cos(p)
                lever = max(0.0, co) ** 1.5
                h = -A * s
                b = (-1 if av else 1) * (0.75 if quad else 0.95) * A * 2 * lever
                P[f"haut_{pat['nom']}.{c}"] = dict(r=(0, h - (0.25 * b if not av else 0.3 * b), 0))
                P[f"bas_{pat['nom']}.{c}"] = dict(r=(0, b, 0))
                if any(o[0] == 'pied' for o in pat['os']):
                    P[f"pied_{pat['nom']}.{c}"] = dict(r=(0, -(h + 0.6 * b) * 0.7 - (0.5 * lever if not quad else 0), 0))
        k = spec.get('rebond', 0.02)
        P['bassin'] = dict(d=(0, 0, -k * math.cos(2 * ph) * (1 if not quad else 0.6)), r=(0.02 * math.sin(ph), 0, 0.02 * math.sin(ph)))
        for i, n in enumerate(queue):
            P[n] = dict(r=(0, 0.02 * math.sin(2 * ph - i * 0.7), spec.get('queue_bal', 0.07) * math.sin(ph - 0.6 - i * 0.6)))
        for i, n in enumerate(cou):
            P[n] = dict(r=(0, 0.025 * math.sin(2 * ph - i * 0.5), -0.03 * math.sin(ph - i * 0.4)))
        P['tete'] = dict(r=(0, 0.04 * math.sin(2 * ph - 1.2), -0.03 * math.sin(ph - 1.0)))
        return P
    return pose


def pose_repos(spec):
    """Respirer, regarder autour de soi, balancer doucement la queue."""
    queue = [n for n, a, b, p in spec['os'] if n.startswith('queue')]
    cou = [n for n, a, b, p in spec['os'] if n.startswith('cou')]
    def pose(ph):
        P = {}
        if spec.get('souffle'): P['souffle'] = dict(e=1 + 0.07 * (0.5 - 0.5 * math.cos(2 * ph)))
        for i, n in enumerate(queue):
            P[n] = dict(r=(0, 0, 0.06 * math.sin(ph - i * 0.7)))
        for i, n in enumerate(cou):
            P[n] = dict(r=(0, -0.02 * math.sin(2 * ph), 0.05 * math.sin(ph + 0.4) / max(1, len(cou) / 2)))
        P['tete'] = dict(r=(0.03 * math.sin(ph), 0.03 * math.sin(2 * ph - 0.5), 0.1 * math.sin(ph + 0.9)))
        return P
    return pose


# ------------------------------------------------------------------ le squelette

OS = lin('#efe4c8'); OS2 = lin('#cdbd97'); CREUX = lin('#3b2f26')


def os_long(F, a, b, r, n=6, tetes=(1.5, 1.5), cote=Y):
    a = np.array(a, float); b = np.array(b, float)
    ts = [0, 0.1, 0.28, 0.72, 0.9, 1.0]
    ks = [tetes[0] * 0.9, tetes[0], 0.8, 0.8, tetes[1], tetes[1] * 0.9]
    tube(F, [a + (b - a) * t for t in ts], [r * k for k in ks], n=n, cote=cote, coul=lambda i, cy, p: mel(OS, OS2, 0.5 - 0.5 * cy))


def colonne_os(F, C, u0, u1, nv, epine=1.0, chevron=0.0, ech=1.0):
    """nv vertèbres entre u0 et u1 : un corps de vertèbre, une épine vers le haut, parfois un chevron vers le bas."""
    for k in range(nv):
        u = u0 + (k + 0.5) / nv * (u1 - u0)
        du = 0.36 / nv * (u1 - u0)
        a, b, c = C.vertebre(u - du), C.vertebre(u + du), C.vertebre(u)
        v = C.val(u); t, up = C.repere(u)
        rc = max(0.012, ech * 0.16 * min(v[2], (v[3] + v[4]) / 2))
        tube(F, [a, a + (b - a) * 0.2, b - (b - a) * 0.2, b], [rc, rc * 0.8, rc * 0.8, rc], n=6, coul=lambda i, cy, p: mel(OS, OS2, 0.5 - 0.5 * cy))
        long = np.linalg.norm(b - a)
        if epine > 0:
            he = max(rc * 1.2, (v[3] * (1 - C.haut_colonne(u)) - rc) * 0.9 * epine)
            s0 = c + up * rc * 0.7; s1 = c + up * (rc * 0.7 + he) - t * long * 0.25
            tube(F, [s0, s1], [rc * 0.28, rc * 0.2], [long * 0.42, long * 0.3], cote=Y, n=4, coul=lambda i, cy, p: OS if i else OS2, lisse=False)
        if chevron > 0:
            hc = max(rc, (v[4] * 0.6) * chevron)
            s0 = c - up * rc * 0.7; s1 = c - up * (rc * 0.7 + hc) - t * long * 0.5
            tube(F, [s0, s1], [rc * 0.22, rc * 0.1], [long * 0.25, long * 0.12], cote=Y, n=4, coul=lambda i, cy, p: OS2, lisse=False)


def cotes_os(F, C, u0, u1, nv, a_fin=(-72, -25), k=0.86, recul=0.25):
    """Une paire de côtes par vertèbre du dos : elles suivent la peau, un peu en dedans."""
    for j in range(nv):
        u = u0 + (j + 0.5) / nv * (u1 - u0)
        fin = a_fin[0] + (a_fin[1] - a_fin[0]) * (1 - j / max(1, nv - 1)) ** 1.5
        v = C.val(u)
        r = max(0.012, 0.03 * (v[3] + v[4]))
        pts = [C.vertebre(u)]
        deb = math.degrees(math.asin(min(0.95, C.haut_colonne(u) + 0.15)))
        for i in range(1, 7):
            ang = deb + 12 + (fin - deb - 12) * (i / 6)
            pts.append(C.surface(u - recul * (i / 6) * (u1 - u0) / nv, ang, k))
        d0 = len(F.v)
        tube(F, pts, [r * (1 - 0.5 * i / 6) for i in range(7)], [r * 0.6 * (1 - 0.5 * i / 6) for i in range(7)], cote=(1, 0, 0), n=4,
             coul=lambda i, cy, p: mel(OS, OS2, i / 8))
        F.miroir(d0)


def patte_os(F, spec, pat):
    """Les os d'une patte gauche, d'après les articulations de l'armature."""
    P = np.array([p[:5] for p in pat['pts']], float)
    arts = [pat['os'][0][1]] + [o[2] for o in pat['os']]
    J = [P[i][:3].copy() for i in arts]
    r = pat.get('r_os', min(P[arts[1]][3], P[arts[1]][4]) * 0.33)
    os_long(F, J[0], J[1], r, tetes=(1.7, 1.5))
    d = unit(J[2] - J[1]); av = unit(np.cross(Y, d))
    os_long(F, J[1] + av * r * 0.45, J[2] + av * r * 0.3, r * 0.72)
    os_long(F, J[1] - av * r * 0.75, J[2] - av * r * 0.6, r * 0.42)
    fin = J[-1]
    if pat['pied'] == 'griffes':
        os_long(F, J[2], J[3], r * 0.75, tetes=(1.2, 1.5))
        L = pat.get('doigt', P[-1][3] * 4)
        for k in (-1, 0, 1):
            a = np.array([fin[0], fin[1], max(fin[2], r * 0.6)])
            b = a + np.array([L * (1 - 0.18 * abs(k)) * math.cos(k * 0.45), L * math.sin(k * 0.45), 0]); b[2] = r * 0.4
            m = a + (b - a) * 0.6; m[2] = r * 0.5
            os_long(F, a, m, r * 0.35, n=5)
            pointe(F, m, b, r * 0.4, OS, n=5, coul2=OS2, courbe=(0, 0, r * 0.3))
    elif pat['pied'] == 'rond':
        if len(J) > 3: os_long(F, J[2], J[3], r * 0.7, tetes=(1.2, 1.3))
        a = np.array([fin[0], fin[1], max(fin[2], r * 0.9)])
        for k in (-1.5, -0.5, 0.5, 1.5):
            m = a + np.array([r * 1.4, k * r * 0.75, 0]); m[2] = r * 0.7
            b = m + np.array([r * 1.5, k * r * 0.3, 0]); b[2] = r * 0.35
            os_long(F, a + np.array([0, k * r * 0.4, 0]), m, r * 0.33, n=5)
            pointe(F, m, b, r * 0.4, OS, n=5, coul2=OS2)
    elif pat['pied'] == 'main':
        L = pat.get('doigt', P[-1][3] * 2.5)
        d = unit(P[-1][:3] - P[-2][:3])
        for k in pat.get('doigts', (-1, 1)):
            pointe(F, fin, fin + d * L + Y * k * L * 0.35, r * 0.5, OS, n=5, coul2=OS2, courbe=(0, 0, -L * 0.25))
    return J


def bassin_os(F, C, spec):
    u = spec['hanche']; v = C.val(u)
    Hh = v[3] + v[4]; t, up = C.repere(u)
    ar = next(p for p in spec['pattes'] if p['nom'] == 'ar')
    art = np.array(ar['pts'][0][:3], float)
    d0 = len(F.v)
    c = C.vertebre(u) + Y * v[2] * 0.42 - up * Hh * 0.06
    boule(F, c, (Hh * 0.42, v[2] * 0.1, Hh * 0.16), mel(OS, OS2, 0.3), n=8, m=4)
    j = np.array([art[0], v[2] * 0.6, c[2] - Hh * 0.12])
    os_long(F, j, j + np.array([Hh * 0.26, -v[2] * 0.25, -Hh * 0.42]), Hh * 0.035, tetes=(1.3, 1.8))
    os_long(F, j, j + np.array([-Hh * 0.34, -v[2] * 0.25, -Hh * 0.3]), Hh * 0.03, tetes=(1.3, 1.4))
    F.miroir(d0)


def omoplate_os(F, C, pat, long, r):
    a = np.array(pat['pts'][0][:3], float)
    b = a + np.array([-long * 0.75, -a[1] * 0.25, long * 0.66])
    tube(F, [a, a + (b - a) * 0.3, a + (b - a) * 0.7, b], [r * 0.5, r * 0.45, r * 0.4, r * 0.3], [r * 1.5, r * 1.2, r * 1.7, r * 1.5], cote=Y, n=6,
         coul=lambda i, cy, p: mel(OS, OS2, 0.4))


def crane_os(F, C, spec):
    """Le crâne : une boîte crânienne, une mâchoire, des orbites sombres, et les dents qui disent le régime."""
    cr = spec['crane']
    u0, u1 = cr['u']
    N = cr.get('anneaux', 9); n = 10
    us = np.linspace(u0, u1, N)
    kb = cr.get('haut_machoire', 0.3)     # où passe la limite entre les deux mâchoires (fraction du bas)
    # la boîte du haut : du dessus du crâne jusqu'à la rangée de dents
    an = []
    for u in us:
        r = []
        for k in range(n):
            ang = -8 + 196 * k / (n - 1)      # du flanc gauche, par-dessus, au flanc droit
            p = C.surface(u, ang, 0.9)
            r.append(F.som(p, mel(OS, OS2, 0.25 + 0.3 * (k in (0, n - 1))), None))
        an.append(r)
    for i in range(N - 1):
        for k in range(n - 1):
            F.face([an[i][k], an[i][k + 1], an[i + 1][k + 1], an[i + 1][k]])
        F.face([an[i][n - 1], an[i][0], an[i + 1][0], an[i + 1][n - 1]])   # le palais
    F.face(list(reversed(an[0]))); F.face(an[-1])
    # la mâchoire du bas
    um0, um1 = cr.get('machoire', (u0 + 0.1, u1 - 0.12))
    pts, W, H = [], [], []
    for i in range(7):
        u = um0 + (um1 - um0) * i / 6
        v = C.val(u)
        pts.append(C.point(u, 0, -(kb + (1 - kb) * 0.5) - cr.get('ouvert', 0.12) * (i / 6)))
        W.append(v[2] * 0.82 * (1 - 0.25 * (i / 6) ** 2)); H.append(v[4] * (1 - kb) * 0.4 * (1 - 0.35 * i / 6))
    tube(F, pts, W, H, n=8, coul=lambda i, cy, p: mel(OS, OS2, 0.35 - 0.2 * cy))
    d0 = len(F.v)
    for u, ang, r in cr.get('trous', []):
        p = C.surface(u, ang, 0.9)
        rr = np.broadcast_to(np.array(r, float), (2,)) if not np.isscalar(r) else (r, r)
        t, _ = C.repere(u); nrm = p - C.centre(u); nrm = unit(nrm - t * np.dot(nrm, t))
        # un disque sombre couché sur l'os, presque à fleur : une orbite, pas une verrue
        boule(F, p, (rr[0], min(rr) * 0.16, rr[1]), CREUX, n=8, m=3, rot=np.column_stack([t, nrm, np.cross(t, nrm)]))
    d = cr.get('dents')
    if d:
        ud0, ud1 = d['u']
        for i in range(d['n']):
            f = (i + 0.5) / d['n']; u = ud0 + (ud1 - ud0) * f
            L = d['long'] * (0.65 + 0.35 * math.sin(math.pi * (0.1 + 0.8 * f)))
            a = C.surface(u, -6, 0.86)
            av = np.array([d.get('avance', 0.0) * L, 0, 0])
            pointe(F, a, a + np.array([0, 0, -L]) + av, d['r'], OS, n=5, coul2=lin('#fff8e6'), lisse=d.get('lisse', True))
            if d.get('bas', True) and i % 2 == 0:
                b = C.point(u, 0.72, -(kb + 0.1))
                pointe(F, b, b + np.array([0, 0, L * 0.6]) + av * 0.6, d['r'] * 0.8, OS, n=5, coul2=lin('#fff8e6'), lisse=d.get('lisse', True))
    F.miroir(d0)
    if 'plus' in cr: cr['plus'](F, C)


def squelette(spec, C, mat):
    """Renvoie les objets Blender des pièces : os_crane, os_cou, os_dos, os_bassin, os_queue, os_av_G…"""
    R = spec['regions']; nv = spec['vertebres']
    pieces = {}
    F = Forme(); crane_os(F, C, spec); pieces['crane'] = F
    F = Forme(); colonne_os(F, C, *R['cou'], nv['cou'], epine=spec.get('epine_cou', 0.5)); pieces['cou'] = F
    F = Forme(); colonne_os(F, C, *R['dos'], nv['dos'], epine=spec.get('epine_dos', 1.0))
    cotes_os(F, C, *R['dos'], nv['dos'], **spec.get('cotes_os', {})); pieces['dos'] = F
    F = Forme(); colonne_os(F, C, *R['bassin'], nv['bassin'], epine=spec.get('epine_dos', 1.0)); bassin_os(F, C, spec); pieces['bassin'] = F
    F = Forme(); colonne_os(F, C, *R['queue'], nv['queue'], epine=spec.get('epine_queue', 0.8), chevron=spec.get('chevron', 0.8)); pieces['queue'] = F
    for pat in spec['pattes']:
        F = Forme()
        if pat.get('os_fait'): pat['os_fait'](F, C, pat)
        else:
            patte_os(F, spec, pat)
            if pat['nom'] == 'av' and spec.get('omoplate'): omoplate_os(F, C, pat, *spec['omoplate'])
        n0, f0 = len(F.v), len(F.f)
        M = Forme(); M.v, M.c, M.p, M.f, M.l, M.uv = list(F.v), list(F.c), list(F.p), list(F.f), list(F.l), list(F.uv)
        M.miroir(0)
        D = Forme(); D.v, D.c, D.p, D.uv = M.v[n0:], M.c[n0:], M.p[n0:], M.uv[n0:]
        D.f = [tuple(i - n0 for i in f) for f in M.f[f0:]]; D.l = M.l[f0:]
        pieces[pat['nom'] + '_G'] = F; pieces[pat['nom'] + '_D'] = D
    if 'pieces_plus' in spec:
        for nom, fait in spec['pieces_plus'].items():
            F = pieces.get(nom) or Forme(); fait(F, C); pieces[nom] = F
    obs = []
    for nom, F in pieces.items():
        if len(F.v): obs.append(F.objet('os_' + nom, mat, centre=True))
    return obs, {k: f.tris() for k, f in pieces.items()}


# ------------------------------------------------------------------ assemblage et export

def materiau(nom, rug=0.8):
    m = bpy.data.materials.new(nom)
    m.use_nodes = True
    b = m.node_tree.nodes.get('Principled BSDF')
    b.inputs['Roughness'].default_value = rug
    return m


def fabrique(spec, sortie, avec_squelette=True):
    bpy.ops.wm.read_factory_settings(use_empty=True)
    F, C = chair(spec)
    peau = materiau('peau'); osm = materiau('os', 0.6)
    T = Toile(spec); spec.get('motif', motif_defaut)(T)
    img = bpy.data.images.load(T.image(os.path.join(tempfile.gettempdir(), 'peau_' + spec['nom'] + '.jpg')))
    nt = peau.node_tree; tex = nt.nodes.new('ShaderNodeTexImage'); tex.image = img
    nt.links.new(tex.outputs['Color'], nt.nodes['Principled BSDF'].inputs['Base Color'])
    ob = F.objet('chair', peau)
    if spec.get('ao', True): ombre_creux(ob, spec.get('ao_rayon', .09 * (max(p[0] for p in spec['corps']) - min(p[0] for p in spec['corps'])) ** .75 + .2), spec.get('ao_force', .5))
    arm = armature('animal', os_armature(spec, C))
    ob.parent = arm
    mod = ob.modifiers.new('Armature', 'ARMATURE'); mod.object = arm
    T = spec.get('duree', 32)
    animer(arm, 'marche', T, spec.get('pose_marche', pose_marche)(spec))
    animer(arm, 'repos', spec.get('duree_repos', 96), spec.get('pose_repos', pose_repos)(spec))
    stats = {'chair': F.tris()}
    if avec_squelette:
        obs, st = squelette(spec, C, osm); stats.update(st)
    bpy.ops.export_scene.gltf(filepath=sortie, export_format='GLB', export_animation_mode='NLA_TRACKS', export_yup=True,
                              export_apply=False, export_vertex_color='ACTIVE', export_all_vertex_colors=False,
                              export_skins=True, export_force_sampling=True, export_optimize_animation_size=True,
                              export_optimize_animation_keep_anim_armature=False, export_cameras=False, export_lights=False,
                              export_texcoords=True, export_image_format='JPEG', export_jpeg_quality=82)
    return stats
