# La fonte : les pièces d'un animal (tronc, pattes, joues, doigts…) sont fondues en une seule peau, lissée aux jointures, puis réduite à quelques milliers de sommets.
# Chaque sommet final reprend la couleur, les poids d'os et la normale de la peau fine : peu de triangles, mais une lumière douce et des plis sans couture.
# Repère Blender : x vers l'avant, y vers la gauche, z vers le haut, en mètres. Voir animaux.py pour les mesures, safarilib.py pour les formes de base.
import bpy, math
import numpy as np
from scipy import sparse
from scipy.spatial import cKDTree
from mathutils.bvhtree import BVHTree
from safarilib import *


class Pieces:
    """Les pièces à fondre (fondre()) et celles qui restent posées dessus (F) : griffes, dents, cornes, oreilles fines."""
    def __init__(s, spec, C):
        s.spec, s.C, s.L, s.F, s.yeux = spec, C, [], Forme(), []

    def fondre(s):
        f = Forme(); s.L.append(f); return f

    def deux(s, fait):
        """La même pièce des deux côtés ; `fait(F)` dessine le côté gauche (y > 0)."""
        f = s.fondre(); fait(f); g = s.fondre()
        g.v = [(x, -y, z) for x, y, z in f.v]; g.c = list(f.c); g.l = list(f.l)
        g.p = [{k.replace('.G', '.D'): w for k, w in p.items()} for p in f.p]; g.f = [tuple(reversed(q)) for q in f.f]


def zone(os, u, k=.32):
    """Poids le long d'une chaîne d'os [(nom, a, b)] : chaque os est ferme en son milieu et ne se mélange qu'autour de la jointure."""
    for i, (n, a, b) in enumerate(os):
        if u <= b or i == len(os) - 1:
            L = (b - a) * k
            if i < len(os) - 1 and u > b - L: t = .5 * doux((u - b + L) / L) ; return {n: 1 - t, os[i + 1][0]: t} if t > 0 else {n: 1.0}
            if i and u < a + L: t = .5 * (1 - doux((u - a) / L)); return {n: 1 - t, os[i - 1][0]: t} if t > 0 else {n: 1.0}
            return {n: 1.0}


def boule_f(F, c, r, coul, poids, rot=None): boule(F, c, r, coul, poids, n=22, m=14, rot=rot)


def membre(nom, parent, pts, **k):
    """Une patte : sept points (x, y, z, demi-épaisseur d'avant en arrière, demi-largeur) — haut, cuisse, genou (ou coude), jambe, cheville (ou poignet), pied, bout."""
    return dict(nom=nom, parent=parent, pts=pts, os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 6)], **k)


def chair_membre(P, pat):
    spec = P.spec; pal = spec['coul']; V0 = np.array(pat['pts'], float); K = len(V0)
    us = np.linspace(0, K - 1, 73); V = np.array([spline(V0, u) for u in us]); V[:, 3:] = np.maximum(V[:, 3:], .003)
    os = [(f"{b}_{pat['nom']}.G", a, c) for b, a, c in pat['os']]
    def coul(i, cy, p):
        c = mel(pal['flanc'], pal['ventre'], .35 * doux((V[i][1] - p[1]) / max(V[i][4], 1e-3))); c = mel(c, pal['dos'], doux(us[i] / (K - 1)) * pal.get('patte_sombre', .3))
        return spec['peau_patte'](c, us[i] / (K - 1), p, pat) if 'peau_patte' in spec else c
    def fait(F):
        tube(F, V[:, :3], V[:, 4], V[:, 3], cote=Y, n=26, coul=coul, poids=lambda i, p: zone(os, us[i]))
        b = V[0]; boule_f(F, b[:3], (b[3] * .98, b[4] * .98, b[3] * .8), coul(0, 0, b[:3] + Y * b[4]), {os[0][0]: 1.0})
        if 'bout' in pat: pat['bout'](F, V0[-1], coul(72, 0, V0[-1][:3]), {os[-1][0]: 1.0})
    P.deux(fait)
    if pat.get('dessus'):
        d0 = len(P.F.v); pat['dessus'](P.F, V0[-1], {os[-1][0]: 1.0}); P.F.miroir(d0, lambda n: n.replace('.G', '.D'))


def patte_large(long, large, haut, doigts=4, avance=.0, coul=None):
    """Une patte à coussins : la paume et ses doigts, posés à plat au sol. Le bout de la patte est au milieu de la paume."""
    def f(F, b, c, w):
        c = coul or c; x, y = b[0] + avance, b[1]
        boule_f(F, (x, y, haut * .52), (long * .5, large * .47, haut * .52), c, w)
        for i in range(doigts):
            t = (i / (doigts - 1) - .5) * 2
            boule_f(F, (x + long * (.42 - .12 * t * t), y + t * large * .36, haut * .36), (long * .2, large * .62 / doigts, haut * .36), c, w)
    return f

def griffes(long, large, haut, L, r, coul, doigts=4, avance=.0):
    def f(F, b, w):
        for i in range(doigts):
            t = (i / (doigts - 1) - .5) * 2; a = np.array([b[0] + avance + long * (.56 - .12 * t * t), b[1] + t * large * .36, haut * .36])
            pointe(F, a, a + (L, t * L * .15, -haut * .3), r, coul, w, n=5, courbe=(0, 0, L * .18))
    return f

def sabot(r, haut, coul, k=1.3, fendu=False):
    """Le sabot : un ongle qui entoure le bout du doigt. `fendu` : deux doigts (girafe)."""
    def f(F, b, w):
        for s in ((-1, 1) if fendu else (0,)):
            q = .58 if fendu else 1; y = b[1] + s * r * k * .5
            tube(F, [(b[0] - r * .05, y, haut * 1.08), (b[0] + r * .12, y, haut * .55), (b[0] + r * .28, y, 0.0)], [r * 1.0 * q, r * k * .98 * q, r * k * 1.1 * q], [r * 1.05, r * k * 1.02, r * k * 1.18], cote=Y, n=11, e=2.2, coul=lambda i, cy, p: coul, poids=lambda i, p: w)
    return f


# ------------------------------------------------------------------ la fonte
def _lisse(T, n):
    """Moyenne des voisins, en matrice creuse."""
    E = np.unique(np.sort(np.vstack([T[:, [0, 1]], T[:, [1, 2]], T[:, [2, 0]]]), 1), axis=0); i = np.r_[E[:, 0], E[:, 1]]; j = np.r_[E[:, 1], E[:, 0]]
    A = sparse.csr_matrix((np.ones(len(i)), (i, j)), (n, n)); d = np.maximum(np.asarray(A.sum(1)).ravel(), 1); return sparse.diags(1 / d) @ A

def _normales(V, T):
    n = np.cross(V[T[:, 1]] - V[T[:, 0]], V[T[:, 2]] - V[T[:, 0]]); N = np.zeros_like(V)
    for k in range(3): np.add.at(N, T[:, k], n)
    return N / np.maximum(np.linalg.norm(N, axis=1, keepdims=True), 1e-12)

def _objet(nom, V, T):
    me = bpy.data.meshes.new(nom); me.from_pydata(V.tolist(), [], [tuple(map(int, t)) for t in T]); ob = bpy.data.objects.new(nom, me); bpy.context.scene.collection.objects.link(ob); return ob

def _applique(ob):
    me = bpy.data.meshes.new_from_object(ob.evaluated_get(bpy.context.evaluated_depsgraph_get())); me.calc_loop_triangles()
    V = np.empty(len(me.vertices) * 3); me.vertices.foreach_get('co', V); T = np.empty(len(me.loop_triangles) * 3, np.int32); me.loop_triangles.foreach_get('vertices', T); return V.reshape(-1, 3), T.reshape(-1, 3)

def fond(P, cible, finesse=170, rayon=.05, net=None):
    """Rend (sommets, triangles, normales, couleurs, poids {os: colonne}) de la peau réduite, et la peau fine (pour poser les yeux)."""
    V, T, C, W, Q, noms = [], [], [], [], [], sorted({k for f in P.L for p in f.p for k in p}); ix = {n: i for i, n in enumerate(noms)}; o = 0
    for q, f in enumerate(P.L):
        V += f.v; C += [(tuple(c) + (1.0,))[:4] for c in f.c]; w = np.zeros((len(f.v), len(noms)), np.float32)
        for i, p in enumerate(f.p):
            for k, x in p.items(): w[i, ix[k]] = x
        W.append(w); Q += [q] * len(f.v)
        for g in f.f:
            for k in range(1, len(g) - 1): T.append((g[0] + o, g[k] + o, g[k + 1] + o))
        o += len(f.v)
    V, T, C, W, Q = np.array(V), np.array(T), np.array(C), np.vstack(W), np.array(Q); taille = float((V.max(0) - V.min(0)).max())
    ob = _objet('pieces', V, T); m = ob.modifiers.new('r', 'REMESH'); m.mode = 'VOXEL'; m.voxel_size = taille / finesse; m.use_smooth_shade = True; D, DT = _applique(ob); bpy.data.objects.remove(ob)
    # on ne garde que la peau du dehors
    n, lab = sparse.csgraph.connected_components(sparse.csr_matrix((np.ones(len(DT) * 2), (np.r_[DT[:, 0], DT[:, 1]], np.r_[DT[:, 1], DT[:, 2]])), (len(D), len(D))), False)
    if n > 1: g = np.argmax(np.bincount(lab)); garde = lab == g; nv = np.cumsum(garde) - 1; DT = nv[DT[garde[DT[:, 0]]]]; D = D[garde]
    # les jointures : là où deux pièces affleurent ensemble
    d = np.stack([cKDTree(V[Q == q]).query(D, distance_upper_bound=rayon * taille * 3)[0] for q in range(len(P.L))], 1); d.sort(1); d[~np.isfinite(d)] = 9
    J = np.clip(1 - (d[:, 1] - d[:, 0]) / (rayon * taille), 0, 1) if d.shape[1] > 1 else np.zeros(len(D)); J = (J * J * (3 - 2 * J))[:, None]
    A = _lisse(DT, len(D)); kd = cKDTree(V); dd, ii = kd.query(D, k=4); p = 1 / (dd + taille * 2e-4) ** 2; p /= p.sum(1, keepdims=True)
    c = (C[ii] * p[..., None]).sum(1); w = (W[ii] * p[..., None]).sum(1)
    for _ in range(4): D = D + .5 * (A @ D - D)
    for _ in range(22): D = D + .6 * J * (A @ D - D)
    for _ in range(18): w = w + (.08 + .8 * J) * (A @ w - w)
    if 'tete' in ix:                                   # la face est d'un seul bloc : sinon la peau du museau glisse devant la truffe quand la tête tourne
        t = w[:, ix['tete']]; n_ = np.clip((t - .12) / .68, 0, 1); r = (1 - n_) / np.maximum(1 - t, 1e-6); w = w * r[:, None]; w[:, ix['tete']] = n_
    if net is None:
        for _ in range(10): c = c + (.05 + .6 * J) * (A @ c - c)
    if 'teinte' in P.spec: c = np.array([P.spec['teinte'](c[i], D[i]) for i in range(len(D))])      # des limites nettes : un visage, une calotte
    N = _normales(D, DT); centre = D.mean(0)
    if np.sum((D - centre) * N) < 0: N = -N; DT = DT[:, ::-1]
    # la réduction, plus serrée sur la tête et les pieds
    ob = _objet('fine', D, DT); g = ob.vertex_groups.new(name='serre'); fin = np.zeros(len(D))
    for k, i in ix.items():
        if k == 'tete' or k.startswith('pied'): fin += w[:, i]
    fin = np.clip(fin, 0, 1)
    for k in range(11): s = np.nonzero(np.round(fin * 10) == k)[0]; g.add(s.tolist(), 1 - P.spec.get('serre', .6) * k / 10, 'REPLACE')
    m = ob.modifiers.new('d', 'DECIMATE'); m.use_symmetry = True; m.symmetry_axis = 'Y'; m.vertex_group = 'serre'; m.vertex_group_factor = 1; part = min(1, cible * 2 / len(DT))
    for _ in range(4):                                 # la part gardée se cherche : le poids des sommets la fausse un peu
        m.ratio = part; n = len(ob.evaluated_get(bpy.context.evaluated_depsgraph_get()).data.vertices)
        if abs(n - cible) < cible * .03: break
        part = max(1e-4, min(1, part * cible / n))
    R, RT_ = _applique(ob); bpy.data.objects.remove(ob); dd, ii = cKDTree(D).query(R, k=3); p = 1 / (dd + taille * 1e-4); p /= p.sum(1, keepdims=True)
    n = (N[ii] * p[..., None]).sum(1); n /= np.linalg.norm(n, axis=1, keepdims=True)
    return dict(V=R, T=RT_, N=n, C=(c[ii] * p[..., None]).sum(1), W=(w[ii] * p[..., None]).sum(1), noms=noms), (R, n, BVHTree.FromPolygons(R.tolist(), RT_.tolist()))

def touche(fine, o, d):
    """Le premier point de la peau réduite rencontré depuis o vers d, et sa normale douce ; à défaut, le plus proche de o."""
    R, N, arbre = fine; p = arbre.ray_cast(o, d)[0]; p = np.array(p if p is not None else arbre.find_nearest(o)[0]); e = ((R - p) ** 2).sum(1); L = np.argsort(e)[:4]; w = 1 / (e[L] + 1e-9); return p, unit((N[L] * w[:, None]).sum(0))

def sur_peau(fine, x, z, cote=1):
    """Le point de la peau du côté gauche à (x, z), et sa normale : là où se pose un œil, une narine, le trait de la bouche."""
    R, N, arbre = fine; q = arbre.ray_cast((x, 9, z), (0, -1, 0))[0]
    return touche(fine, (x, 9, z), (0, -1, 0)) if q is not None and q[1] > 0 else touche(fine, (x, float(np.ptp(R[:, 1])) * .01, z), (0, 0, 0))

def truffe(F, fine, z, r, coul, n=11, m=7, sort=.35, narines=None):
    """Le bout du nez : posé sur la pointe du museau, à la hauteur z, où qu'elle soit après la réduction. `narines` : leur couleur, deux virgules ouvertes sur les côtés."""
    p, _ = touche(fine, (99, 0, z), (-1, 0, 0)); c = np.array((p[0] - r[0] * (1 - 2 * sort), 0, z)); r = np.array(r, float); boule(F, c, r, coul, {'tete': 1.0}, n=n, m=m)
    if narines is not None:
        for s in (1, -1): d = unit((.80, s * .56, -.10)); boule(F, c + d * r * .93, r * (.20, .24, .25), narines, {'tete': 1.0}, n=6, m=4)

def naseau(F, fine, x, z, long, haut, angle, sombre, bord, vers=None):
    """Un naseau (le côté gauche) : une fente sombre moulée sur la peau, plus large devant, et l'aile du nez qui la borde. angle : de combien elle monte vers l'avant, en degrés."""
    p, n = sur_peau(fine, x, z); d = unit(n if vers is None else vers); g = unit(np.cross((0, 0, 1), d)); h = np.cross(d, g); a_ = math.radians(angle); ca, sa = math.cos(a_), math.sin(a_)
    def contour(a): u, v = math.cos(a) * long, math.sin(a) * haut * (1 - .45 * math.cos(a)); return u * ca + v * sa, v * ca - u * sa      # u va vers l'arrière
    colle(F, fine, p, d, contour, haut * .10, lambda k, a: sombre if k < .9 else tuple(mel(sombre, bord, .5))[:3] + (sombre[3] if len(sombre) > 3 else 1.0,), n=12, m=[.6, 1], bosse=6, bord=haut * .06)
    L = [p + g * u * 1.16 + h * v * 1.3 for u, v in (contour(math.radians(t)) for t in (215, 170, 120, 80, 40, 5, -35))]; trait(F, fine, L, haut * .55, bord, enfonce=.25, n=9)


def _range(V, T):
    """Triangles voisins à la suite, sommets numérotés dans l'ordre où ils servent : la compression y gagne un cinquième."""
    from collections import defaultdict, deque
    a = defaultdict(list); [a[int(v)].append(i) for i, t in enumerate(T) for v in t]; vu = np.zeros(len(T), bool); ordre = []
    for d in np.argsort(V[T].mean(1)[:, 0]):
        if vu[d]: continue
        file = deque([d]); vu[d] = True
        while file:
            i = file.popleft(); ordre.append(i)
            for v in T[i]:
                for j in a[int(v)]:
                    if not vu[j]: vu[j] = True; file.append(j)
    T = T[ordre]; nv = {}
    for v in T.ravel(): nv.setdefault(int(v), len(nv))
    vieux = np.array(list(nv)); return vieux, np.array([[nv[int(v)] for v in t] for t in T])


def fabrique_fondu(spec, sortie):
    bpy.ops.wm.read_factory_settings(use_empty=True); C = Corps(spec); P = Pieces(spec, C); pal = spec['coul']
    f = P.fondre(); us = np.linspace(0, C.K - 1, 200); an = []; so = spec.get('souffle')
    for u in us: an.append([f.som(C.surface(u, 360 * k / 48), couleur_peau(spec, u, math.sin(TAU * k / 48), C.surface(u, 360 * k / 48)), C.poids(u)) for k in range(48)])
    for i in range(len(us) - 1):
        for k in range(48): f.face([an[i][k], an[i][(k + 1) % 48], an[i + 1][(k + 1) % 48], an[i + 1][k]])
    f.face(list(reversed(an[0]))); f.face(an[-1])
    for pat in spec['pattes']: chair_membre(P, pat)
    if 'volumes' in spec: spec['volumes'](P, C)
    B, fine = spec['tisse'](spec, C) if 'tisse' in spec else fond(P, spec['cible'], spec.get('finesse', 170), spec.get('rayon', .05), spec.get('net'))
    os = [(n, a, b, p) for n, a, b, p in os_armature(spec, C)]
    for i, y in enumerate(spec.get('yeux', [])):      # (x, z, rayon[, enfoncé, vers l'avant, y]) : y, pour un œil de face ; un os par œil, au centre, dont la longueur est le rayon et la direction le regard
        x, z, r = y[:3]; p, n = sur_peau(fine, x, z) if len(y) < 6 else touche(fine, (9, y[5], z), (-1, 0, 0)); n = unit(n * (1, 1, .4) + (y[4] if len(y) > 4 else .25, 0, 0)); c = p - n * r * (y[3] if len(y) > 3 else .45)
        for s, sy in (('G', 1), ('D', -1)): os.append((f'oeil.{s}', c * (1, sy, 1), (c + n * r) * (1, sy, 1), 'tete'))
    if 'extras' in spec: spec['extras'](P.F, C, fine)
    F = P.F; vieux, T = _range(B['V'], B['T'])
    for i in vieux:
        w = B['W'][i]; L = np.argsort(w)[::-1][:4]; s = w[L].sum(); F_ = {B['noms'][k]: float(w[k] / s) for k in L if w[k] / s > .02}
        B.setdefault('i', []).append((B['V'][i], tuple(B['C'][i]), F_, B['N'][i]))
    d0 = len(F.v); nb = len(F.f)
    for v, c, w, n in B['i']: F.som(v, c, w)
    for t in T: F.face([int(k) + d0 for k in t], True, True)
    noms = {o[0] for o in os}; assert all(k in noms for p in F.p for k in p), {k for p in F.p for k in p} - noms
    tot = len(F.v); ob = F.objet('chair', materiau('peau')); me = ob.data
    N = np.empty(len(me.vertices) * 3); me.vertices.foreach_get('normal', N); N = N.reshape(-1, 3); N[d0:] = [b[3] for b in B['i']]
    me.normals_split_custom_set_from_vertices(N.tolist()); arm = armature('animal', os); ob.parent = arm
    for i, y in enumerate(spec.get('yeux', [])):
        for s in 'GD': arm.pose.bones[f'oeil.{s}']['r'] = y[2]          # sur l'os de pose, le seul que l'export garde (sinon le jeu prend un centième de la longueur) : le rayon de l'œil : le jeu pose le globe (betes.js)
    m = ob.modifiers.new('Armature', 'ARMATURE'); m.object = arm
    if 'phase' in spec:
        uv = me.uv_layers.new(name='uv'); q = [(a, 1 - b) for a, b in map(spec['phase'], F.v)]      # l'export retourne la seconde valeur
        if 'uv' in B: q = [(0, 0)] * d0 + [(a, 1 - b) for a, b in B['uv'][vieux]]
        for l in me.loops: uv.data[l.index].uv = q[l.vertex_index] if l.vertex_index >= d0 or l.vertex_index in getattr(F, 'raye', ()) else (0, 0 if 'uv' in B else 1)      # F.raye : les pièces ajoutées qui portent aussi le motif (une crinière)
    bpy.ops.export_scene.gltf(filepath=sortie, export_format='GLB', export_yup=True, export_apply=False, export_vertex_color='ACTIVE', export_all_vertex_colors=False, export_skins=True, export_animations=False, export_cameras=False, export_lights=False, export_texcoords='phase' in spec, export_extras=True)
    return F.tris(), len(F.v)


# ------------------------------------------------------------------ les oreilles, la bouche
def pavillon(F, base, d, face, long, larg, profil, creux, dehors, dedans, poids, bord=None, n=7, m=6, ep=.12, rond=1, mat=1.0, pointe_=None):
    """Une oreille creuse : une feuille en cornet, de la base vers d, ouverte vers `face`. profil(s) : la demi-largeur de 0 (base) à 1 (bout) ; creux : la profondeur ; rond > 1 : des rangs plus serrés vers le bout, pour qu'il soit arrondi ; mat < .5 : une oreille nue, où le jeu ne sème pas de poils ; pointe_ : (couleur, où elle commence), le bout de l'oreille."""
    d = unit(d); f = unit(np.array(face, float) - d * np.dot(face, d)); s_ = np.cross(d, f); G = []
    for cote, q in ((1, 0), (-1, ep)):
        g = []
        for i in range(m + 1):
            s = 1 - (1 - i / m) ** rond; L = []
            for j in range(n + 1):
                t = j / n * 2 - 1; lw = larg * profil(s); pr = creux * (1 - t * t) * math.sin(math.pi * min(1, .25 + s * .75)) ** .8
                p = np.array(base, float) + d * long * s + s_ * lw * t - f * (pr + q * larg * (1 - t ** 4) * (1 - s ** 6))
                L.append(F.som(p, (mel(dedans, bord or dehors, doux((abs(t) - .55) / .4) if s < .93 else 1) if cote > 0 else dehors if pointe_ is None else mel(dehors, pointe_[0], doux((s - pointe_[1]) / .12)))[:3] + (mat,), poids))
            g.append(L)
        G.append(g)
        for i in range(m):
            for j in range(n):
                q4 = [g[i][j], g[i][j + 1], g[i + 1][j + 1], g[i + 1][j]]; a, b, c = (np.array(F.v[k]) for k in q4[:3]); nrm = np.cross(b - a, c - a)
                F.face(q4 if np.dot(nrm, f) * cote > 0 else list(reversed(q4)), True, True)

def trait(F, fine, pts, r, coul, poids={'tete': 1.0}, enfonce=.3, n=11, pointu=.65):
    """Un trait fin posé sur la peau : pts, des points (x, y, z) à peu près sur elle ; chacun rejoint la peau la plus proche."""
    X = np.array(pts, float); L = []; R, N, arbre = fine
    for u in np.linspace(0, len(X) - 1, n):
        q = spline(X, u); p = np.array(arbre.find_nearest(q)[0]); L.append(p + (N[np.argmin(((R - p) ** 2).sum(1))]) * r * enfonce)
    L = np.array(L)
    for _ in range(2): L[1:-1] = L[1:-1] * .5 + (L[:-2] + L[2:]) * .25
    for i in range(n): q, m = arbre.find_nearest(L[i])[:2]; L[i] = np.array(q) + N[np.argmin(((R - np.array(q)) ** 2).sum(1))] * r * enfonce      # le lissage l'avait fait rentrer sous la peau : le trait se coupait
    tube(F, L, [r * (1 - pointu + pointu * math.sin(math.pi * (.12 + .8 * i / (n - 1)))) for i in range(n)], n=4, coul=lambda i, cy, p: coul, poids=lambda i, p: poids)

def bouche(F, fine, pts, r, coul, poids={'tete': 1.0}, enfonce=.3, y=None, n=11):
    """La fente de la bouche, du milieu du museau (le premier point) au coin des lèvres. pts : (x, z)."""
    P3 = [(x, 0 if i == 0 else sur_peau(fine, x, z)[0][1], z) for i, (x, z) in enumerate(pts)]; P3[0] = tuple(touche(fine, (99, 0, pts[0][1]), (-1, 0, 0))[0]); trait(F, fine, P3, r, coul, poids, enfonce, n)

def colle(F, fine, centre, vers, contour, ep, coul, poids={'tete': 1.0}, n=12, m=3, bosse=2.0, bord=.0):
    """Une pièce fine moulée sur la peau (truffe, peau nue autour d'un œil) : contour(a) rend (en travers, en haut) vu depuis `vers` ; ep : son épaisseur au milieu."""
    c = np.array(centre, float); d = unit(vers); g = unit(np.cross((0, 0, 1), d)); h = np.cross(d, g); an = []
    def pt(k, a): u, v = contour(a); q = c + g * u * k + h * v * k; p, nn = touche(fine, q + d * .5, -d); return F.som(p + nn * (ep * (1 - k ** bosse) + bord - ep * .15 * (k == 1)), coul(k, a) if callable(coul) else coul, poids)
    mil = pt(0, 0)
    if isinstance(m, int): m = [j / m for j in range(1, m + 1)]
    for k in m: an.append([pt(k, TAU * i / n) for i in range(n)])
    for i in range(n):
        F.face([mil, an[0][i], an[0][(i + 1) % n]], True, True)
        for j in range(len(m) - 1): F.face([an[j][i], an[j + 1][i], an[j + 1][(i + 1) % n], an[j][(i + 1) % n]], True, True)

def nez_felin(F, fine, z, l, h, coul, sombre, ep):
    """La truffe d'un félin : large en haut, en pointe vers la lèvre, deux narines en virgule sur les côtés."""
    p, _ = touche(fine, (99, 0, z), (-1, 0, 0)); vers = (1, 0, .35)
    def contour(a): s = math.sin(a); return math.copysign(abs(math.cos(a)) ** .7, math.cos(a)) * l * (.62 + .38 * s if s > -.2 else .55 * (1 + s) / .8 + .06), s * h * (1 if s < 0 else .72)
    colle(F, fine, p, vers, contour, ep, coul, n=16, m=3, bosse=4)
    paire2 = [(p[0] + ep * .2, sy * l * .62, z - h * .10) for sy in (1, -1)]
    for q in paire2: t, nn = touche(fine, (9, q[1], q[2]), (-1, 0, 0)); boule(F, t + nn * ep * .15, (l * .14, l * .20, h * .15), sombre, {'tete': 1.0}, n=6, m=4, rot=rot_vers((0, 0, 1)))

def vibrisses(F, fine, poils, r, coul, seg=6):
    """Des moustaches fines et souples : poils = [(x, z, direction, longueur, retombée)], du côté gauche. Une courbe régulière, qui s'affine jusqu'au bout."""
    for x, z, d, L, bas in poils:
        p, n = sur_peau(fine, x, z); d = unit(d); ts = [i / seg for i in range(seg + 1)]
        tube(F, [p + d * L * (t - .02) + np.array((-.18 * t * t * L, 0, -bas * t * t * L)) for t in ts], [r * (1 - t) ** .7 + r * .05 for t in ts], n=3, coul=lambda i, cy, p: coul, poids=lambda i, p: {'tete': 1.0})

def moustaches(F, fine, x, z, L, r, coul, rangs=4, pas=.1):
    """De longs poils raides, plantés dans les babines, qui partent de côté et retombent un peu (le côté gauche)."""
    for i in range(rangs):
        p, n = sur_peau(fine, x - (i % 2) * L * .09, z - i * L * pas); d = unit((-.25 - .1 * i, 1, .12 - .16 * i)); tube(F, [p - d * L * .02, p + d * L * .5 + (0, 0, L * .03), p + d * L * (.92 - .08 * i) + (0, 0, -L * .08)], [r, r * .8, r * .15], n=3, coul=lambda i, cy, p: coul, poids=lambda i, p: {'tete': 1.0})
