#!/usr/bin/env python3
"""Sculpte les créatures d'Académia en 3D : python3 academia/outils3d/creatures.py [matty1 plumix1 …]   (numpy, scipy, scikit-image)

Une créature est une seule peau continue sur un squelette, plus des parties lumineuses, deux yeux et des bouches.
Ce fichier est l'outil ; chaque famille a le sien (creatures_<famille>.py) avec une fonction par clé, qui rend une Creature :

    from creatures import *
    def matty1():
        C = Creature(taille=1.0)                       # hauteur du modèle : creatures3d.js la ramène à celle du contrat
        C.os('torse', (0, .36, 0)); C.os('cou', (0, .45, .15), 'torse'); C.os('tete', (0, .55, .2), 'cou')
        C.chair += [F(ell((0, .36, 0), (.16, .15, .24)), '#4fa3f7', 'torse'), ...]    # des formes fondues ensemble
        C.yeux(...); C.bouche(...); return C

Mesures : y vers le haut, la créature regarde vers +z, pieds à 0, x > 0 à droite de l'image quand elle nous regarde.
Os connus de creatures3d.js (tous facultatifs sauf torse et tete) :
    torse, cou, tete, oreilleG/D, avG avG2 avG3 (épaule, coude, poignet), avD…, arG arG2 arG3 (hanche, genou, jarret), arD…,
    queue1, queue2… (en chaîne), meche* (mèches et pétales qui frémissent), aileG/D, orbite1… (solides qui tournent autour),
    sourcilG/D (infos['sourcils'] : d le déplacement, r la rotation, une fois détendus), larme1… (rétrécit quand la créature est consolée ; infos['larmes'] : à quelle taille, sinon rien).
infos facultatives lues par creatures3d.js : couchee, orbite, faces (les orbites tournées vers la caméra), bras (os : quaternion, une fois consolée), retenue (part des gestes que suivent les bras au repos).
C.pas : finesse de la découpe ; C.erreur et C.garde : tolérance de l'allègement et part des triangles toujours gardée (.2) ;
si le fichier dépasse 400 Ko, baisser C.garde (.14).
Avec MESHOPT=/chemin/node_modules/meshoptimizer, chaque fichier est ensuite allégé par outils-jeux/simplifier-glb.js."""
import importlib, json, os, re, struct, subprocess, sys
import numpy as np
from scipy.spatial import ConvexHull, SphericalVoronoi
from skimage.measure import marching_cubes
ICI = os.path.dirname(os.path.abspath(__file__)); RACINE = os.path.abspath(os.path.join(ICI, '..', '..')); SORTIE = os.path.join(RACINE, 'academia', 'assets', '3d')
sys.dont_write_bytecode = True
sys.path[:0] = [ICI, os.path.join(RACINE, 'joueurs', 'outils')]
from modeles import V, L, hexa, lin, smin, tourne, ell, boule, cone, boite, tore, moins, et, miroir      # les champs de distance de l'atelier
S2 = ((-1, 'G'), (1, 'D'))
U_ = lambda v: np.asarray(v, float) / np.sqrt((np.asarray(v, float) ** 2).sum())
doux = lambda t: np.clip(t, 0, 1) ** 2 * (3 - 2 * np.clip(t, 0, 1))

# ---------- les couleurs : un code, ou un dégradé rendu par l'une de ces fonctions ----------
def degrade(axe, a, b, *cs):                   # du premier code au dernier quand la coordonnée axe (0, 1, 2) va de a à b
    k = np.stack([hexa(c) for c in cs])
    def f(p): t = np.clip((p[..., axe] - a) / (b - a), 0, 1) * (len(k) - 1); i = np.minimum(t.astype(int), len(k) - 2); u = doux(t - i)[..., None]; return k[i] * (1 - u) + k[i + 1] * u
    return f
def couleur(c, p): return c(p) if callable(c) else np.broadcast_to(hexa(c), p.shape)

# ---------- les formes ----------
class F:
    """une forme de la chair : champ, couleur, os (un nom, ou une fonction p -> [(nom, poids)…]) et k, la largeur du fondu avec les autres"""
    def __init__(s, champ, c, os, k=.06): s.f, s.c, s.os, s.k = champ, c, os, k
    def poids(s, p): return s.os(p) if callable(s.os) else [(s.os, 1.)]
def tube(pts, rs, n=12):                       # un membre souple qui passe par les points, et sa grosseur
    p = np.array(pts, float); q = np.vstack([2 * p[0] - p[1], p, 2 * p[-1] - p[-2]]); T = np.linspace(0, len(p) - 1, n); c = []
    for t in T:
        i = min(int(t), len(p) - 2); t -= i; a, b, d, e = q[i:i + 4]; c.append(.5 * (2 * b + (d - a) * t + (2 * a - 5 * b + 4 * d - e) * t * t + (3 * b - a - 3 * d + e) * t ** 3))
    c = np.array(c); r = np.interp(T, np.linspace(0, len(p) - 1, len(rs)), rs); fs = [cone(c[i], c[i + 1], r[i], r[i + 1]) for i in range(n - 1)]
    def f(p):
        d = fs[0](p)
        for g in fs[1:]: d = smin(d, g(p), .012)
        return d
    return f
def lame(o, dirn, face, l, w, ep=.018, courbe=0., cote=0., cs=('#ffffff',), os=None, ventre=.45, bout=1., k=.012, nervure=None, creux=0., dedans=None):
    """la pièce à tout faire : mèche, plume, pétale, feuille, flamme. o l'attache, dirn la direction, face celle où elle regarde ; l, w, ep : longueur,
    demi-largeur, demi-épaisseur ; courbe : se plie vers face ; cote : se couche de côté ; cs : le dégradé de l'attache à la pointe ;
    ventre : où elle est le plus large (0 à 1) ; bout : plus grand, pointe plus fine ; nervure : sa couleur ; creux : en gouttière ; dedans : la couleur du creux d'une oreille ; os : un nom ou (attache, pointe)"""
    o, a = V(*o), U_(dirn); n = V(*face); n = U_(n - (n @ a) * a); b = np.cross(n, a); ks = np.stack([hexa(c) for c in cs]); q = np.log(.5) / np.log(ventre)
    def loc(p): d = p - o; x = d @ a; t = np.clip(x / l, 0, 1); return x, t, d @ b - cote * l * t * t, d @ n - courbe * l * t * t
    def large(t): m = np.sin(np.pi * t ** q); h = w * (.1 + .9 * np.where(t ** q > .5, m ** bout, np.maximum(m, .55 * (1 - t)))); return np.maximum(h * np.sqrt(np.clip((1 - t) * 14, 0, 1)), .0025)
    def f(p):
        x, t, y, z = loc(p); z = z - creux * (y / w) ** 2 * w; h = large(t); e = np.minimum(np.maximum(ep * (.6 + .4 * h / w), .0098), h)      # les bords restent ronds : pas d'arête tranchante
        d = (np.hypot(np.maximum(np.abs(y) - (h - e), 0), z / (.86 + .3 * np.clip(1 - (y / h) ** 2, 0, 1))) - e) * .82
        if nervure: d = d + .003 * np.exp(-(y / .006) ** 2)
        s = np.maximum(-x, x - l); return np.where(s > 0, np.hypot(s, np.maximum(d, 0)), d)
    def c(p):
        x, t, y, z = loc(p); r = np.clip(t, 0, .9999) * (len(ks) - 1); i = r.astype(int) if len(ks) > 1 else np.zeros(t.shape, int); u = doux(r - i)[..., None]; q_ = ks[i] * (1 - u) + ks[np.minimum(i + 1, len(ks) - 1)] * u
        if nervure: g = (np.exp(-(y / .012) ** 2) * doux((.88 - t) * 6) * .8)[..., None]; q_ = q_ * (1 - g) + hexa(nervure) * g
        if dedans: g = (doux((.74 - np.abs(y) / large(t)) * 5) * doux(1.25 - 1.4 * t + .3) * (z - creux * (y / w) ** 2 * w > 0))[..., None]; q_ = q_ * (1 - g) + hexa(dedans) * g
        return q_
    if isinstance(os, tuple): os_ = lambda p: (lambda t: [(os[0], 1 - t), (os[1], t)])(doux(loc(p)[1] * 1.2 - .1))
    else: os_ = os
    return F(f, c, os_, k)
def patte(s, nom, hanche, genou, cheville, pied, r, c, c_pied=None, t=(.062, .045, .08), doigts=3, k=.05, griffe=None, dr=.026):
    """un membre à trois os : cuisse, jambe, pied à doigts ; r : grosseurs à la hanche, au genou, à la cheville ; t : demi-mesures du pied"""
    P = [V(s * a[0], a[1], a[2]) for a in (hanche, genou, cheville, pied)]; q = c_pied or c; x, y, z = P[3]
    l = [F(cone(P[0], P[1], r[0], r[1]), c, nom, k), F(cone(P[1], P[2], r[1], r[2]), c, nom + '2', k * .8), F(cone(P[2], (x, y, z - t[2] * .2), r[2], r[2]), q, nom + '3', k * .8), F(sol(ell((x, y, z), t)), q, nom + '3', .035)]
    for i in range(doigts):
        u = (i - (doigts - 1) / 2) / max((doigts - 1) / 2, 1); d = (x + u * t[0] * .68, dr * 1.02, z + t[2] * (.86 - .26 * abs(u))); l.append(F(sol(ell(d, (dr, dr, dr * 1.25))), q, nom + '3', .012))
        if griffe: l.append(F(cone((d[0], dr * .75, d[2] + dr * .8), (d[0] + u * .006, dr * .4, d[2] + dr * 1.75), dr * .42, dr * .12), griffe, nom + '3', .004))
    return l
def sol(f): return lambda p: -smin(-f(p), p[..., 1], .02)     # une forme posée à plat au sol

# ---------- les tracés à plat, posés sur la chair ----------
def seg2(a, b, r):
    a, b = V(*a), V(*b); d = b - a
    def f(x, y): h = np.clip(((x - a[0]) * d[0] + (y - a[1]) * d[1]) / max(d @ d, 1e-9), 0, 1); return np.hypot(x - a[0] - h * d[0], y - a[1] - h * d[1]) - r
    return f
def ligne2(pts, r): n = len(pts) - 1; r = np.broadcast_to(r, n); s = [seg2(pts[i], pts[i + 1], r[i]) for i in range(n)]; return lambda x, y: np.min([f(x, y) for f in s], 0)
def spirale2(R, r, tours=1.6, sens=1): a = np.linspace(.6, tours * 2 * np.pi, 26); q = R * a / a[-1]; return ligne2(np.stack([q * np.cos(a) * sens, q * np.sin(a)], 1), r * (.45 + .55 * np.sin(np.linspace(.25, np.pi - .15, 25))))
def oval2(cx, cy, rx, ry):
    def f(x, y): u, v = x - cx, y - cy; k0 = np.hypot(u / rx, v / ry); k1 = np.hypot(u / rx ** 2, v / ry ** 2); return np.where(k1 > 1e-9, k0 * (k0 - 1) / np.maximum(k1, 1e-9), -min(rx, ry))
    return f
def u2(*fs): return lambda x, y: np.min([f(x, y) for f in fs], 0)
def i2(*fs): return lambda x, y: np.max([f(x, y) for f in fs], 0)
def dep2(f, dx, dy, deg=0): c, s = np.cos(np.radians(deg)), np.sin(np.radians(deg)); return lambda x, y: f((x - dx) * c + (y - dy) * s, -(x - dx) * s + (y - dy) * c)
def pose(base, f2, o, n=(0, 0, 1), haut=(0, 1, 0), ep=.005, prof=.12):
    """le tracé f2(x, y) projeté le long de n sur le champ base, en relief de ep ; y suit haut"""
    o, n = V(*o), U_(n); h = V(*haut); h = U_(h - (h @ n) * n); w = np.cross(h, n)
    def f(p): q = p - o; g = f2(q @ w, q @ h); b = base(p); d = -smin(-g, -(b - ep), ep * .8); return np.maximum(np.maximum(d, -b - ep * 1.6 - .004), np.abs(q @ n) - prof)
    return f
def surface(f, o, d):                          # le point de la chair rencontré depuis o dans la direction d, et sa normale
    p, d = V(*o), U_(d)
    for _ in range(300): p = p + d * f(p[None])[0] * .7
    return p, normales(f, p[None])[0]
def normales(f, p, e=.0025): n = np.stack([f(p + V(*(e if i == j else 0 for j in range(3)))) - f(p - V(*(e if i == j else 0 for j in range(3)))) for i in range(3)], -1); return n / np.maximum(L(n), 1e-9)[..., None]

# ---------- des triangles : la chair, puis les facettes ----------
def mailler(f, pas, boite_=None):
    """découpe la surface f = 0 ; on ne calcule finement que près d'elle"""
    G = 4; g = pas * G
    if boite_ is None: X = np.stack(np.meshgrid(*[np.arange(a, b, .05) for a, b in ((-1.6, 1.6), (-.15, 2.2), (-1.8, 1.6))], indexing='ij'), -1); m = X[f(X) < .055]; boite_ = (m.min(0) - .03, m.max(0) + .03)
    a, b = V(*boite_[0]), V(*boite_[1]); n = np.ceil((b - a) / g).astype(int) + 1; axes = [a[i] + np.arange(n[i]) * g for i in range(3)]; gros = f(np.stack(np.meshgrid(*axes, indexing='ij'), -1))
    N = (n - 1) * G + 1; d = np.repeat(np.repeat(np.repeat(gros, G, 0), G, 1), G, 2)[:N[0], :N[1], :N[2]].astype(np.float32); pres = np.zeros(n - 1, bool); c = [gros[i:n[0] - 1 + i, j:n[1] - 1 + j, k:n[2] - 1 + k] for i in (0, 1) for j in (0, 1) for k in (0, 1)]; pres = np.min(np.abs(c), 0) < g * 1.8
    d = np.where(d == 0, 1e-6, d); I = np.argwhere(pres); r = np.arange(G + 1); loc = np.stack(np.meshgrid(r, r, r, indexing='ij'), -1).reshape(-1, 3); T = (I[:, None] * G + loc[None]).reshape(-1, 3)
    cle = np.unique(T[:, 0] * N[1] * N[2] + T[:, 1] * N[2] + T[:, 2]); i, j, k = cle // (N[1] * N[2]), cle // N[2] % N[1], cle % N[2]; q = a + np.stack([i, j, k], -1) * pas; val = np.concatenate([f(z) for z in np.array_split(q, max(1, len(q) // 150000))]); d[i, j, k] = val
    v, t, _, _ = marching_cubes(d, 0, spacing=(pas,) * 3); v = v + a
    for _ in range(3): v = v - normales(f, v) * np.clip(f(v), -pas, pas)[:, None] * .85
    x = np.cross(v[t[:, 1]] - v[t[:, 0]], v[t[:, 2]] - v[t[:, 0]]); nn = normales(f, v); t = t[:, ::-1] if ((x * nn[t[:, 0]]).sum(-1) < 0).mean() > .5 else t; bon = L(np.cross(v[t[:, 1]] - v[t[:, 0]], v[t[:, 2]] - v[t[:, 0]])) > 1e-10
    return v, nn, t[bon]
class Facettes:
    """des faces planes à arêtes claires : cristaux, plaques, solides. polys : listes de points ; c et bord : couleurs (ou une par face) ; vers : le centre, pour l'orientation"""
    def __init__(s, polys, c, os, vers, bord=None, retrait=.12, creux=0.): s.polys, s.c, s.os, s.vers, s.bord, s.retrait, s.creux = polys, c, os, V(*vers), bord, retrait, creux
    def mailler(s):
        A = [[], [], [], []]; k = 0
        for i, P in enumerate(s.polys):
            P = np.array(P, float); m = P.mean(0); n = sum(np.cross(P[j] - m, P[(j + 1) % len(P)] - m) for j in range(len(P)))
            if L(n) < 1e-9: continue
            n = U_(n)
            if n @ (m - s.vers) < 0: P, n = P[::-1], -n
            if not s.creux:      # face plane : un éventail suffit, le liseré est un second contour
                N = len(P); c = s.c[i % len(s.c)] if isinstance(s.c, (list, tuple)) else s.c; dd = P + (m - P) * s.retrait; v = np.concatenate([P, dd, dd]) if s.bord else P; q = 2 * N if s.bord else 0
                t = [(q, q + j, q + j + 1) for j in range(1, N - 1)] + ([z for j in range(N) for z in ((j, (j + 1) % N, N + (j + 1) % N), (j, N + (j + 1) % N, N + j))] if s.bord else [])
                A[0].append(v); A[1].append(np.broadcast_to(n, v.shape)); A[2].append(np.concatenate([couleur(s.bord, P)] * 2 + [couleur(c, dd)]) if s.bord else couleur(c, P)); A[3].append(np.array(t) + k); k += len(v); continue
            N = len(P); c = s.c[i % len(s.c)] if isinstance(s.c, (list, tuple)) else s.c; dedans = P + (m - P) * s.retrait; c1 = couleur(c, dedans); c0 = couleur(s.bord, P) if s.bord else c1; v = [P, dedans, dedans, m[None] + n * s.creux]; cc = [c0, c0, c1, couleur(c, m[None])]
            t = [(j, (j + 1) % N, N + (j + 1) % N) for j in range(N)] + [(j, N + (j + 1) % N, N + j) for j in range(N)] + [(2 * N + j, 2 * N + (j + 1) % N, 3 * N) for j in range(N)]
            v = np.concatenate(v); A[0].append(v); A[1].append(np.broadcast_to(n, v.shape)); A[2].append(np.concatenate(cc)); A[3].append(np.array(t) + k); k += len(v)
        return [np.concatenate(a) for a in A]
def enveloppe(pts):                            # les faces planes de l'enveloppe convexe d'un nuage de points
    pts = np.array(pts, float); H = ConvexHull(pts); faces = {}
    for q, e in zip(H.simplices, H.equations): faces.setdefault(tuple(np.round(e, 3)), set()).update(q)
    r = []
    for e, q in faces.items(): P = pts[list(q)]; n = U_(e[:3]); m = P.mean(0); u = U_(P[0] - m); w = np.cross(n, u); r.append(P[np.argsort(np.arctan2((P - m) @ w, (P - m) @ u))])
    return r
def repere(d): d = U_(d); u = U_(np.cross(d, V(0, 0, 1) if abs(d[2]) < .9 else V(1, 0, 0))); return u, np.cross(d, u), d
def cristal(o, d, l, r, cs, os, n=6, pointe=.35, bord='#ffffff', tour=0., plat=1.):   # un cristal taillé : une colonne à pans et sa pointe
    u, w, d = repere(d); o = V(*o); a = np.arange(n) * 2 * np.pi / n + tour; an = lambda h, q: [o + d * h + (u * np.cos(x) + w * np.sin(x) * plat) * q for x in a]
    P = an(0, r * .72) + an(l * (1 - pointe), r) + [o + d * l]; cc = [hexa(c) for c in cs]; c = lambda p: (lambda t: cc[0] * (1 - t) + cc[-1] * t)(np.clip(((p - o) @ d) / l, 0, 1)[..., None]); return Facettes(enveloppe(P), c, os, o + d * l * .5, bord, .14)
def solide(genre, o, r, cs, os, bord='#ffffff', deg=(20, 30, 0)):
    g = (1 + 5 ** .5) / 2; P = {'cube': [(x, y, z) for x in (-1, 1) for y in (-1, 1) for z in (-1, 1)], 'octaedre': [(0, 0, s * 1.25) for s in (-1, 1)] + [(s, 0, 0) for s in (-1, 1)] + [(0, s, 0) for s in (-1, 1)], 'tetraedre': [(1, 1, 1), (1, -1, -1), (-1, 1, -1), (-1, -1, 1)],
        'dodecaedre': [(x, y, z) for x in (-1, 1) for y in (-1, 1) for z in (-1, 1)] + [q for a in (-g, g) for b in (-1 / g, 1 / g) for q in ((0, b, a), (b, a, 0), (a, 0, b))],
        'icosaedre': [q for a in (-1, 1) for b in (-g, g) for q in ((0, a, b), (a, b, 0), (b, 0, a))]}[genre]
    P = np.array(P, float); P = P / L(P).max() * r
    for ax, d in zip('xyz', deg): P = tourne(P, ax, d)
    return Facettes(enveloppe(P + V(*o)), list(cs), os, o, bord, .13)
def alveoles(n, graine=1, tours=12):           # n plaques bien réparties sur une sphère : une suite de contours, sur la sphère unité
    i = np.arange(n) + .5; y = 1 - 2 * i / n; a = i * np.pi * (3 - 5 ** .5) + graine; P = np.stack([np.cos(a) * np.sqrt(1 - y * y), y, np.sin(a) * np.sqrt(1 - y * y)], 1)
    for _ in range(tours): S = SphericalVoronoi(P); S.sort_vertices_of_regions(); P = np.array([U_(S.vertices[r].mean(0)) for r in S.regions])
    return [S.vertices[r] for r in S.regions]

class Creature:
    def __init__(s, taille): s.taille, s._os, s.chair, s.peint, s.facettes, s.lueurs, s.bouches, s._yeux, s.infos, s.pas, s.erreur, s.garde = taille, [], [], [], [], [], {}, None, {}, .0105, .0022, .2
    def os(s, nom, p, parent=None): s._os.append((nom, V(*p), parent)); return nom
    def f(s, p):
        d = None
        for x in s.chair: q = x.f(p); d = q if d is None else smin(d, q, x.k)
        return d
    def yeux(s, x, y, rx, ry, iris, z0=1.2, regard=.45, coin=.18, penche=0., bombe=.35, lourd=.24, os='tete', peau=None):
        """deux yeux posés sur la chair : centre (x, y), demi-mesures ; iris : trois couleurs (haut, milieu, bas) ; regard : 0 suit la joue, 1 droit devant ;
        coin : pointe du coin extérieur ; penche : degrés, coins extérieurs relevés ; lourd : paupière déjà un peu baissée (0 à 1) ; peau : couleur des paupières"""
        s._yeux = dict(x=x, y=y, rx=rx, ry=ry, iris=iris, z0=z0, regard=regard, coin=coin, penche=penche, bombe=bombe, lourd=lourd, os=os, peau=peau)
    def _mailler_yeux(s):
        Y = s._yeux; A = [[], [], [], []]; k = 0; nr, na = 9, 28; s.infos['oeil'] = {'iris': Y['iris'], 'lourd': Y['lourd'], 'os': Y['os'], 'rapport': Y['ry'] / Y['rx']}
        for c in (-1, 1):
            o, n = surface(s.f, (c * Y['x'], Y['y'], Y['z0']), (0, 0, -1)); n = U_(n * (1 - Y['regard']) + V(0, 0, Y['regard'])); a = np.radians(Y['penche']) * c; h = U_(V(-np.sin(a), np.cos(a), 0) - (V(-np.sin(a), np.cos(a), 0) @ n) * n); w = np.cross(h, n)
            R, T = np.meshgrid(np.linspace(0, 1, nr) ** .8, np.arange(na) * 2 * np.pi / na, indexing='ij'); u, v = R * np.cos(T), R * np.sin(T); ext = np.clip(u * c, 0, 1); vy = v * (1 - Y['coin'] * ext ** 2) + Y['coin'] * .5 * ext ** 2 * R; q = o + (u * Y['rx'])[..., None] * w + (vy * Y['ry'])[..., None] * h + n * .15; p = q.reshape(-1, 3)
            for _ in range(120): p = p - n * np.clip(s.f(p), -.05, .05)[:, None] * .75
            b = Y['bombe'] * min(Y['rx'], Y['ry']); r2 = (R ** 2).reshape(-1); p = p + n * (b * (1 - r2) ** .6 * .6 + .0035 - .008 * (r2 > .98))[:, None]; g = p.reshape(nr, na, 3); nb = U_n(n + (w * (u * .55)[..., None] + h * (v * .55)[..., None]).reshape(-1, 3))
            t = [(i * na + j, (i + 1) * na + j, (i + 1) * na + (j + 1) % na) for i in range(nr - 1) for j in range(na)] + [(i * na + j, (i + 1) * na + (j + 1) % na, i * na + (j + 1) % na) for i in range(nr - 1) for j in range(na)]; t = np.array(t); z = np.cross(p[t[:, 1]] - p[t[:, 0]], p[t[:, 2]] - p[t[:, 0]]); t = t[L(z) > 1e-12]
            if (z @ n).mean() < 0: t = t[:, ::-1]
            A[0].append(p); A[1].append(nb); A[2].append(np.stack([(u + 1 + (4 if c > 0 else 0)).reshape(-1) / 8, (v.reshape(-1) + 1) / 8], 1)); A[3].append(t + k); k += len(p)      # uv : l'œil gauche dans u < 1/4, le droit au-delà
            if c > 0: s._bord = o + w * Y['rx'] * 1.25, n
        return [np.concatenate(a) for a in A]
    def bouche(s, y, l, creux=.35, haut=.5, c='#4a2230', langue='#ff7d92', os='tete', forme='sourire', z0=1.2, ep=.004, trait=.0042, base=None, x0=0., z=.55, prof=.42):
        """trois bouches posées de face : fermée (sourire ou museau en « w »), ouverte, petite ronde ; y sa hauteur, l sa demi-largeur ;
        z et prof : on ne peint que la chair entre z - prof et z + prof (à resserrer autour du museau quand la tête est loin devant)"""
        g = base or s.f; o = (x0, y, z); P = lambda f2, c, e=ep: (pose(g, f2, o, (0, 0, 1), ep=e, prof=prof), c)
        def arc(a, b, h, n=9): return [(a + (b - a) * i / (n - 1), -h * (1 - (2 * i / (n - 1) - 1) ** 2)) for i in range(n)]
        s.infos['bouche'] = os; f = u2(ligne2(arc(-l, 0, l * creux), trait), ligne2(arc(0, l, l * creux), trait), seg2((0, 0), (0, l * .35), trait * .9)) if forme == 'museau' else ligne2(arc(-l, l, l * creux), trait)
        if creux < 0: l *= 1.2      # qui boude au repos rit d'autant plus largement
        go = i2(oval2(0, l * .1, l * .82, l * (haut * 2)), lambda x, y_: y_ - l * .1 + .15 * x * x / l); s.bouches = {'boucheFermee': [P(f, c)], 'boucheOuverte': [P(go, c), P(i2(dep2(go, 0, l * .06), oval2(0, -l * haut * 1.65, l * .55, l * haut * .95)), langue, ep * 1.6)], **({'boucheSourire': [P(ligne2(arc(-l * 1.1, l * 1.1, l * .68, 13), trait * 1.15), c)]} if creux < 0 else {}), 'boucheRonde': [P(oval2(0, -l * .1, l * .24, l * .28), c)]}

    # ---------- l'assemblage ----------
    def _peau(s):
        v, n, t = mailler(s.f, s.pas); D = np.stack([x.f(v) for x in s.chair], -1); w = np.exp(-(D - D.min(-1, keepdims=True)) / np.array([.02 if x.k >= .05 else np.clip(.17 * x.k, .002, .009) for x in s.chair])); w[w < 1e-4] = 0; w /= w.sum(-1, keepdims=True); c = np.zeros(v.shape)
        for i, x in enumerate(s.chair): m = w[:, i] > 0; c[m] += w[m, i:i + 1] * couleur(x.c, v[m])
        for m, q in s.peint: a = np.clip(m(v, n), 0, 1)[:, None]; c = c * (1 - a) + couleur(q, v) * a
        o = np.zeros(len(v))
        for h, k in ((.025, .22), (.06, .3), (.13, .32)): o += k * np.clip((h - s.f(v + n * h)) / h, 0, 1)
        sol_ = np.clip(.10 - v[:, 1], 0, .1) * 1.5 * np.clip(-n[:, 1] + .4, 0, 1); a = np.clip(o + sol_, 0, 1)[:, None]; c = lin(c); c = c * (1 - a * V(.62, .66, .56)) * (.94 + .1 * np.clip(n[:, 1:2], -1, 1))      # creux légèrement teintés, jamais gris
        noms = [o[0] for o in s._os]; Q = np.zeros((len(v), len(noms))); W = np.exp(-(D - D.min(-1, keepdims=True)) / .022); W[W < 1e-3] = 0
        for i, x in enumerate(s.chair):
            m = W[:, i] > 0
            for q, z in x.poids(v[m]): Q[m, noms.index(q)] += W[m, i] * z
        return v, n, c, t, Q / Q.sum(-1, keepdims=True)
    def _rigide(s, l, pas=.0055, ombre=False):  # les facettes, et des formes (champ, couleur, os[, pas]) hors de la peau
        noms = [o[0] for o in s._os]; A = [[], [], [], [], []]; k = 0
        for x in l:
            if isinstance(x, Facettes): v, n, c, t = x.mailler(); os_ = x.os
            else:
                if isinstance(x, F): x = (x.f, x.c, x.os)
                v, n, t = mailler(x[0], x[3] if len(x) > 3 else pas); c = couleur(x[1], v); os_ = x[2]
            Q = np.zeros((len(v), len(noms))); 
            for q, z in (os_(v) if callable(os_) else [(os_, 1.)]): Q[:, noms.index(q)] += z
            c = lin(np.array(c))
            if ombre: c = c * (1 - .5 * np.clip((.05 - s.f(v + n * .05)) / .05, 0, 1))[:, None]
            for a, b in zip(A, (v, n, c, t + k, Q)): a.append(b)
            k += len(v)
        return [np.concatenate(a) for a in A]
    def ecrire(s, nom):
        B, vues, acc, mail, noeuds = bytearray(), [], [], [], []
        def vue(a, cible, pas=None):
            B.extend(b'\0' * (-len(B) % 4)); vues.append({'buffer': 0, 'byteOffset': len(B), 'byteLength': a.nbytes, 'target': cible, **({'byteStride': pas} if pas else {})}); B.extend(a.tobytes()); return len(vues) - 1
        def attr(a, ct, ty, norm, pas, bornes=False): acc.append({'bufferView': vue(a, 34962, pas), 'componentType': ct, 'count': len(a), 'type': ty, **({'normalized': True} if norm else {}), **({'min': a[:, :3].min(0).tolist(), 'max': a[:, :3].max(0).tolist()} if bornes else {})}); return len(acc) - 1
        def maille(n_, v, n, c, t, Q=None, uv=None):
            g = np.unique(t); r = np.zeros(len(v), int); r[g] = np.arange(len(g)); t = r[t]; v, n = v[g], n[g]; e = np.abs(v).max() * 1.001; q = np.zeros((len(v), 4), np.int16); q[:, :3] = np.round(v / e * 32767); m = np.zeros((len(v), 4), np.int8); m[:, :3] = np.round(n * 127); a = len(acc)
            q3 = q; attr(q3, 5122, 'VEC3', 1, 8, True); attr(m, 5120, 'VEC3', 1, 4); A = {'POSITION': a, 'NORMAL': a + 1}
            if c is not None: k = np.full((len(v), 4), 255, np.uint8); k[:, :3] = np.round(np.clip(c[g], 0, 1) * 255); A['COLOR_0'] = attr(k, 5121, 'VEC4', 1, 4)
            if uv is not None: A['TEXCOORD_0'] = attr(np.round(np.clip(uv[g], 0, 1) * 65535).astype(np.uint16), 5123, 'VEC2', 1, 4)
            if Q is not None:
                i = np.argsort(-Q[g], 1)[:, :4]; w = np.take_along_axis(Q[g], i, 1); w = np.round(w / w.sum(1, keepdims=True) * 255); w[:, 0] += 255 - w.sum(1); i = np.where(w > 0, i, 0)
                if i.shape[1] < 4: i, w = [np.pad(x, ((0, 0), (0, 4 - x.shape[1]))) for x in (i, w)]
                A['JOINTS_0'] = attr(i.astype(np.uint8), 5121, 'VEC4', 0, 4); A['WEIGHTS_0'] = attr(w.astype(np.uint8), 5121, 'VEC4', 1, 4)
            court = len(v) < 65536; acc.append({'bufferView': vue(t.astype(np.uint16 if court else np.uint32).ravel(), 34963), 'componentType': 5123 if court else 5125, 'count': int(t.size), 'type': 'SCALAR'})
            mail.append({'primitives': [{'attributes': A, 'indices': len(acc) - 1}]}); noeuds.append({'name': n_, 'mesh': len(mail) - 1, 'scale': [float(e)] * 3}); return len(t)
        v, n, c, t, Q = s._peau()
        if s.facettes: r = s._rigide(s.facettes, ombre=True); t = np.concatenate([t, r[3] + len(v)]); v, n, c, Q = [np.concatenate(z) for z in ((v, r[0]), (n, r[1]), (c, r[2]), (Q, r[4]))]
        maille('peau', v, n, c, t, Q)
        if s.lueurs: r = s._rigide(s.lueurs); maille('lueur', r[0], r[1], r[2], r[3], r[4])
        if s._yeux:
            y = s._mailler_yeux(); maille('yeux', y[0], y[1], None, y[3], uv=y[2]); i = np.argmin(L(v - s._bord[0])); q = np.clip(c[i], 0, 1) if s._yeux['peau'] is None else lin(hexa(s._yeux['peau'])); s.infos['oeil']['peau'] = [round(float(z), 4) for z in q]
        for b, l in s.bouches.items(): r = s._rigide([(f, c, s.infos['bouche'], .0042) for f, c in l]); maille(b, r[0], r[1], r[2], r[3])
        s.infos.update(taille=s.taille, os=[{'nom': a, 'p': p.round(4).tolist(), **({'parent': b} if b else {})} for a, p, b in s._os], ventre=round(float(v[(np.abs(v[:, 0]) < .022) & (np.abs(v[:, 2] + .02) < .08)][:, 1].min()), 3)); s.infos.setdefault('couchee', coucher(s._os, s.infos['ventre'])); B.extend(b'\0' * (-len(B) % 4))
        J = {'asset': {'version': '2.0', 'generator': 'academia/outils3d/creatures.py'}, 'extensionsUsed': ['KHR_mesh_quantization'], 'extensionsRequired': ['KHR_mesh_quantization'], 'scene': 0, 'scenes': [{'nodes': list(range(len(noeuds))), 'extras': s.infos}], 'nodes': noeuds, 'meshes': mail, 'accessors': acc, 'bufferViews': vues, 'buffers': [{'byteLength': len(B)}]}
        j = json.dumps(J, separators=(',', ':')).encode(); j += b' ' * (-len(j) % 4); f = os.path.join(SORTIE, f'creature_{nom}.glb')
        with open(f, 'wb') as h: h.write(struct.pack('<III', 0x46546C67, 2, 28 + len(j) + len(B)) + struct.pack('<II', len(j), 0x4E4F534A) + j + struct.pack('<II', len(B), 0x004E4942) + bytes(B))
        print(f'{nom} : {sum(len(m) for m in [t])} triangles de peau, {os.path.getsize(f) // 1024} Ko, haut de {v[:, 1].max():.2f}')
        if os.environ.get('MESHOPT'): print('  ', subprocess.run(['node', os.path.join(RACINE, 'outils-jeux', 'simplifier-glb.js'), f'--erreur={s.erreur}', f'--garde={s.garde}', '--relief=0.35', '--couleur=0.7', f], capture_output=True, text=True).stdout.strip().split(' : ')[-1])
def coucher(os, ventre):
    """les angles des pattes de la créature couchée : le corps descend jusqu'à terre, les pieds restent posés au sol ; avant étendu, arrière replié"""
    P = {n: p for n, p, _ in os}; r = {}; a, b = np.meshgrid(np.arange(-1.75, .05, .025), np.arange(-.7, 2.9, .025), indexing='ij')
    for g, a0, b0 in (('av', -1.2, -.1), ('ar', -1.15, 1.7)):
        if g + 'D3' not in P: continue
        H, K, C = P[g + 'D'], P[g + 'D2'], P[g + 'D3']; u, v = K - H, C - K; ky = H[1] - (ventre - .015) + u[1] * np.cos(a) - u[2] * np.sin(a); cy = ky + v[1] * np.cos(a + b) - v[2] * np.sin(a + b)
        e = 900 * (cy - C[1]) ** 2 + 900 * np.minimum(ky - .085, 0) ** 2 + (a - a0) ** 2 + .5 * (b - b0) ** 2; i = np.unravel_index(e.argmin(), e.shape); r[g] = [round(float(a[i]), 3), round(float(b[i]), 3)]
    return r
def U_n(a): return a / np.maximum(L(a), 1e-9)[..., None]

if __name__ == '__main__':
    os.makedirs(SORTIE, exist_ok=True)
    cles = sys.argv[1:] or [f + n for f in ('matty', 'plumix', 'barli', 'leiwchen', 'cavalin', 'poussik') for n in '1234' if hasattr(importlib.import_module('creatures_' + f), f + n)]
    for cle in cles: m = importlib.import_module('creatures_' + re.sub(r'\d+$', '', cle)); getattr(m, cle)().ecrire(cle)
