#!/usr/bin/env python3
"""Sculpte les personnages en 3D : python3 joueurs/outils/modeles.py [renard chat … habits]   (numpy et scikit-image)
Chaque pièce est un champ de distance (boules, ellipsoïdes, cônes arrondis fondus ensemble), découpé en triangles, peint et ombré
point par point, puis écrit en .glb compact. Pièces articulées : corps, tete, brasG, brasD, jambeG, jambeD. Mesures : 1 = la largeur d'une tête, y vers le haut, z vers nous."""
# Après chaque export : node outils-jeux/simplifier-glb.js (voir son en-tête) retire les deux tiers des triangles, sans différence visible ; et min/max
# doivent y être en valeurs entières de l'accesseur, sinon three.js croit les pièces minuscules et les cache au bord de l'écran.
import json, os, struct, sys
import numpy as np
from skimage.measure import marching_cubes
ICI = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'modeles')
V = lambda *a: np.array(a, float)
def hexa(c): return np.array([int(c[i:i + 2], 16) / 255 for i in (1, 3, 5)])
def lin(c): return np.where(c <= .04045, c / 12.92, ((c + .055) / 1.055) ** 2.4)
def L(p): return np.sqrt((p * p).sum(-1))
def tourne(p, ax, deg):
    a = np.radians(deg); c, s = np.cos(a), np.sin(a); q = p.copy(); i, j = {'x': (1, 2), 'y': (2, 0), 'z': (0, 1)}[ax]
    q[..., i] = c * p[..., i] + s * p[..., j]; q[..., j] = -s * p[..., i] + c * p[..., j]; return q
def ell(c, r, rot=()):
    c, r = V(*c), V(*r)
    def f(p):
        q = p - c
        for ax, d in rot: q = tourne(q, ax, d)
        k0 = L(q / r); k1 = L(q / (r * r)); return np.where(k1 > 1e-9, k0 * (k0 - 1) / np.maximum(k1, 1e-9), -r.min())
    return f
def boule(c, r): c = V(*c); return lambda p: L(p - c) - r
def cone(a, b, ra, rb, plat=1.0, ax=2):
    """cône arrondi de a à b ; plat < 1 : aplati selon l'axe ax"""
    a, b = V(*a), V(*b); e = np.ones(3); e[ax] = plat; a2, b2 = a / e, b / e; d = b2 - a2
    def f(p):
        q = p / e; h = np.clip(((q - a2) @ d) / (d @ d), 0, 1); return (L(q - a2 - h[..., None] * d) - (ra + (rb - ra) * h)) * min(1, plat)
    return f
def chaine(pts, rs): return union([cone(pts[i], pts[i + 1], rs[i], rs[i + 1]) for i in range(len(pts) - 1)], .03)
def smin(a, b, k): h = np.maximum(k - np.abs(a - b), 0) / k; return np.minimum(a, b) - h * h * k * .25
def union(fs, k=.08):
    def f(p):
        d = fs[0](p)
        for g in fs[1:]: d = smin(d, g(p), k)
        return d
    return f
def boite(c, r, a, rot=()):
    c, r = V(*c), V(*r)
    def f(p):
        q = p - c
        for ax, d in rot: q = tourne(q, ax, d)
        q = np.abs(q) - r + a; return L(np.maximum(q, 0)) + np.minimum(q.max(-1), 0) - a
    return f
def tore(c, R, r, rot=(), sy=1.0):
    c = V(*c)
    def f(p):
        q = p - c
        for ax, d in rot: q = tourne(q, ax, d)
        x = np.sqrt(q[..., 0] ** 2 + q[..., 2] ** 2) - R; return np.sqrt(x * x + (q[..., 1] / sy) ** 2) * min(1, sy) - r * min(1, sy)
    return f
def moins(f, g, k=.03): return lambda p: -smin(-f(p), g(p), k)
def et(f, g, k=.02): return lambda p: -smin(-f(p), -g(p), k)
def miroir(f): return lambda p: f(np.stack([np.abs(p[..., 0]), p[..., 1], p[..., 2]], -1))
def flou(d, l=.02): return np.clip(.5 - d / (2 * l), 0, 1)

class Piece:
    """formes : liste de (champ, couleur) fondues ; peintures : (masque(p) ou champ, couleur) posées dessus"""
    def __init__(s, formes, boite_, pas, pivot=(0, 0, 0), k=.08, peint=(), ao=1.0, kc=.03):
        s.formes, s.b, s.pas, s.pivot, s.k, s.peint, s.ao, s.kc = formes, boite_, pas, V(*pivot), k, peint, ao, kc
        s.f = union([f for f, _ in formes], k) if k else (lambda p: np.min([f(p) for f, _ in formes], 0))
    def normale(s, p, e=.004):
        n = np.stack([s.f(p + V(*(e if i == j else 0 for j in range(3)))) - s.f(p - V(*(e if i == j else 0 for j in range(3)))) for i in range(3)], -1); return n / np.maximum(L(n), 1e-9)[..., None]
    def mailler(s, autres=()):
        a, b = V(*s.b[0]), V(*s.b[1])
        for _ in range(12):      # la boîte s'agrandit du côté où la pièce la touche
            n = np.ceil((b - a) / s.pas).astype(int) + 1; g = np.stack(np.meshgrid(*[a[i] + np.arange(n[i]) * s.pas for i in range(3)], indexing='ij'), -1); d = s.f(g); ok = True
            for i in range(3):
                if np.take(d, 0, i).min() <= 0: a[i] -= .08; ok = False
                if np.take(d, -1, i).min() <= 0: b[i] += .08; ok = False
            if ok: break
        assert ok and d.min() < 0
        v, t, _, _ = marching_cubes(d, 0, spacing=(s.pas,) * 3); v = v + a
        for _ in range(3): v = v - s.normale(v) * s.f(v)[:, None] * .9      # les points se posent exactement sur la forme
        n = s.normale(v)
        ds = np.stack([f(v) for f, _ in s.formes], -1); w = np.exp(-(ds - ds.min(-1, keepdims=True)) / s.kc * 3); w /= w.sum(-1, keepdims=True); c = w @ np.stack([hexa(x) for _, x in s.formes])
        for m, x in s.peint: q = m(v); q = q if m.__name__ == 'masque' else flou(q); c = c * (1 - q[:, None]) + hexa(x) * q[:, None]
        o = np.zeros(len(v)); tout = [s.f] + list(autres)
        for h, k in ((.04, .3), (.09, .35), (.18, .35)): o += k * np.clip((h - np.min([f(v + n * h) for f in tout], 0)) / h, 0, 1)
        c = lin(c) * (1 - .62 * s.ao * np.clip(o, 0, 1))[:, None]
        # sens des triangles : vers l'extérieur
        x = np.cross(v[t[:, 1]] - v[t[:, 0]], v[t[:, 2]] - v[t[:, 0]]); 
        if ((x * n[t[:, 0]]).sum(-1) < 0).mean() > .5: t = t[:, ::-1]
        x = L(np.cross(v[t[:, 1]] - v[t[:, 0]], v[t[:, 2]] - v[t[:, 0]])); t = t[x > 1e-9]
        return v - s.pivot, n, c, t.astype(np.uint32)

class Cape:      # une étoffe : une simple nappe de points, vue des deux côtés
    pivot = V(0, .3, 0); f = staticmethod(lambda p: np.full(p.shape[:-1], 9.))
    def pos(s, u, h):
        l = .23 + .33 * h ** .8; return np.stack([u * l, .90 - .79 * h - .012 * np.cos(u * 14) * h, -.225 - .30 * h - .05 * h * h + u * u * (.20 + .10 * h) + .032 * h * np.sin(u * 9.5 + .6)], -1)
    def mailler(s, autres=()):
        u, h = np.meshgrid(np.linspace(-1, 1, 45), np.linspace(0, 1, 27)); v = s.pos(u, h); e = 1e-3; n = np.cross(s.pos(u, h + e) - v, s.pos(u + e, h) - v); n /= L(n)[..., None]; n = np.where(n[..., 2:] > 0, -n, n)
        c = lin(np.ones(v.shape)) * (.80 + .20 * np.clip(.5 - np.sin(u * 9.5 + .6) * .8, 0, 1) * h + .1 * (1 - h))[..., None]; k = np.arange(45 * 27).reshape(27, 45); a, b, d, f = [x.ravel() for x in (k[:-1, :-1], k[:-1, 1:], k[1:, :-1], k[1:, 1:])]
        return v.reshape(-1, 3) - s.pivot, n.reshape(-1, 3), np.clip(c, 0, 1).reshape(-1, 3), np.concatenate([np.stack([a, b, d], 1), np.stack([b, f, d], 1)]).astype(np.uint32)

def ecrire(nom, pieces, extras=None, autres=True):
    bin_, vues, acc, mail, noeuds = b'', [], [], [], []
    def vue(a, cible, pas=None):
        nonlocal bin_; bin_ += b'\0' * (-len(bin_) % 4); o = len(bin_); bin_ += a.tobytes(); v = {'buffer': 0, 'byteOffset': o, 'byteLength': a.nbytes, 'target': cible}
        if pas: v['byteStride'] = pas
        vues.append(v); return len(vues) - 1
    tot = 0
    for n, p in pieces.items():
        v, no, c, t = p.mailler([q.f for m, q in pieces.items() if m != n] if autres else ()); e = np.abs(v).max() * 1.001; tot += len(v)
        q = np.zeros((len(v), 4), np.int16); q[:, :3] = np.round(v / e * 32767); m = np.zeros((len(v), 4), np.int8); m[:, :3] = np.round(no * 127); k = np.full((len(v), 4), 255, np.uint8); k[:, :3] = np.round(np.clip(c, 0, 1) * 255)
        a = len(acc); court = len(v) < 65536
        acc += [{'bufferView': vue(q, 34962, 8), 'componentType': 5122, 'normalized': True, 'count': len(v), 'type': 'VEC3', 'min': (q[:, :3].min(0) / 32767).tolist(), 'max': (q[:, :3].max(0) / 32767).tolist()},
                {'bufferView': vue(m, 34962, 4), 'componentType': 5120, 'normalized': True, 'count': len(v), 'type': 'VEC3'}, {'bufferView': vue(k, 34962, 4), 'componentType': 5121, 'normalized': True, 'count': len(v), 'type': 'VEC4'},
                {'bufferView': vue(t.astype(np.uint16 if court else np.uint32).ravel(), 34963), 'componentType': 5123 if court else 5125, 'count': t.size, 'type': 'SCALAR'}]
        mail.append({'primitives': [{'attributes': {'POSITION': a, 'NORMAL': a + 1, 'COLOR_0': a + 2}, 'indices': a + 3, 'material': 0}]})
        noeuds += [{'name': n, 'translation': p.pivot.tolist(), 'children': [len(noeuds) + 1]}, {'mesh': len(mail) - 1, 'scale': [float(e)] * 3}]
    bin_ += b'\0' * (-len(bin_) % 4)
    g = {'asset': {'version': '2.0', 'generator': 'joueurs/outils/modeles.py'}, 'extensionsUsed': ['KHR_mesh_quantization'], 'extensionsRequired': ['KHR_mesh_quantization'], 'scene': 0, 'scenes': [{'nodes': list(range(0, len(noeuds), 2)), 'extras': extras or {}}],
         'nodes': noeuds, 'meshes': mail, 'materials': [{'pbrMetallicRoughness': {'metallicFactor': 0, 'roughnessFactor': .6}}], 'accessors': acc, 'bufferViews': vues, 'buffers': [{'byteLength': len(bin_)}]}
    j = json.dumps(g, separators=(',', ':')).encode(); j += b' ' * (-len(j) % 4)
    open(os.path.join(ICI, nom + '.glb'), 'wb').write(struct.pack('<III', 0x46546C67, 2, 28 + len(j) + len(bin_)) + struct.pack('<II', len(j), 0x4E4F534A) + j + struct.pack('<II', len(bin_), 0x004E4942) + bin_)
    print(f'{nom} : {tot} points, {(28 + len(j) + len(bin_)) // 1024} Ko')

# ---------- les animaux. Le cou est en y = 0,86 ; la tête est décrite autour de son centre (0 ; 1,32 ; 0) ----------
COU = (0, .88, 0); T = V(0, 1.34, 0)
def t(x, y, z): return (x, y + 1.34, z)                      # un point de la tête, depuis son centre
def corps(c, ventre, plus=(), peint=(), large=1.0):
    f = [(ell((0, .56, 0), (.33 * large, .37, .285 * large)), c), (ell((0, .40, .01), (.36 * large, .27, .31 * large)), c)] + list(plus)
    v = ell((0, .50, .30 * large), (.235 * large, .30, .14)); return Piece(f, ((-.75, .05, -1.15), (.75, 1.02, .5)), .027, (0, .3, 0), .1, [(v, ventre)] + list(peint))
def bras(c, s, bout=None):
    a, b, m = (s * .27, .74, .02), (s * .47, .47, .07), (s * .49, .43, .085)
    return Piece([(cone(a, b, .095, .10), c), (boule(m, .112), bout or c)], ((min(0, s * .7), .24, -.2), (max(0, s * .7), .92, .32)), .024, a, .05)
def jambe(c, s, bout=None):
    return Piece([(cone((s * .17, .28, 0), (s * .18, .14, .01), .135, .125), c), (ell((s * .185, .09, .075), (.135, .092, .19)), bout or c)], ((min(-.02, s * .4), -.03, -.2), (max(.02, s * .4), .48, .34)), .025, (s * .17, .28, 0), .06)
def oreilles(f, c): return (miroir(f), c)
def yeux_sur(tete, x, y, r, plus=0):
    """pose un œil sur la surface : rayon tiré de face vers la tête"""
    p = V(*t(x, y, 1.2)); d = V(-x * .35, 0, -1); d /= L(d)
    for _ in range(200): p = p + d * tete.f(p[None])[0] * .7
    n = tete.normale(p[None])[0]; return {'p': (p - tete.pivot + n * plus).round(4).tolist(), 'n': n.round(4).tolist(), 'r': r}
def trait(tete, pts, dehors=.004):
    r = []
    for x, y in pts:
        p = V(*t(x, y, 1.2))
        for _ in range(200): p = p + V(0, 0, -1) * tete.f(p[None])[0] * .7
        r.append((p + tete.normale(p[None])[0] * dehors - tete.pivot).round(4).tolist())
    return r
def arc(x0, x1, y, creux, n=9): return [(x0 + (x1 - x0) * i / (n - 1), y - creux * (1 - (2 * i / (n - 1) - 1) ** 2)) for i in range(n)]
def tete(formes, peint, pas=.022, boite_=None, k=.08): return Piece(formes, boite_ or ((-.85, .72, -.65), (.85, 2.45, .95)), pas, COU, k, peint)
CRANE = (.555, .475, .47)
def animal(nom):
    y = (.215, .055, .088); nez = None; bouche = None; joues = None; moust = None; dents = None; chapeau = (0, 0, 0, 1)
    if nom == 'renard':
        o, b, n = '#ef7d2e', '#fff4e6', '#4a2a22'
        T_ = tete([(ell(t(0, 0, 0), CRANE), o), (cone(t(0, -.14, .28), t(0, -.165, .62), .22, .10), o), (miroir(ell(t(.31, -.15, .12), (.25, .21, .26))), o), oreilles(cone(t(.33, .30, -.04), t(.47, .74, -.05), .19, .035, .55), o)],
            [(miroir(ell(t(.31, -.25, .34), (.30, .235, .40))), b), (ell(t(0, -.31, .50), (.24, .165, .42)), b), (miroir(cone(t(.365, .42, .09), t(.445, .62, .05), .088, .02, .9)), n), (lambda p: np.maximum(boule(t(.47, .78, -.05), .16)(np.stack([np.abs(p[..., 0]), p[..., 1], p[..., 2]], -1)), -1), n)])
        q = [(0, .30, -.22), (.12, .30, -.50), (.30, .44, -.74), (.34, .68, -.86)]
        C = corps(o, b, [(chaine(q, [.07, .15, .185, .05]), o)], [(boule((.36, .74, -.88), .20), b)]); B = [bras(o, s, n) for s in (-1, 1)]; J = [jambe(o, s, n) for s in (-1, 1)]
        nez = (0, -.115, .10, .066, '#2a1a1c'); bouche = [arc(-.082, 0, -.208, .022), arc(0, .082, -.208, .022)]
    elif nom == 'chat':
        g, b, r = '#8f98ad', '#f5f6fa', '#4d5468'
        mz = miroir(ell(t(.085, -.16, .42), (.125, .095, .11)))
        T_ = tete([(ell(t(0, 0, 0), CRANE), g), (miroir(ell(t(.29, -.14, .10), (.25, .22, .28))), g), (mz, b), oreilles(cone(t(.34, .30, -.03), t(.45, .66, -.04), .185, .04, .55), g)],
            [(miroir(cone(t(.365, .40, .10), t(.43, .56, .06), .085, .02, .9)), '#f2a0b4'), (ell(t(0, -.27, .44), (.20, .16, .20)), b)] + [(cone(t(x, .22 + abs(x) * .2, .42), t(x * 1.2, .40, .27), .024, .03, 1), r) for x in (-.13, 0, .13)] + [(miroir(cone(t(.53, z, .12), t(.40, z - .01, .33), .03, .012)), r) for z in (.02, -.09)])
        q = [(0, .28, -.24), (.10, .26, -.48), (.28, .36, -.62), (.34, .60, -.62), (.26, .76, -.60)]
        C = corps(g, b, [(chaine(q, [.07, .07, .07, .068, .062]), g)], [(boule((.25, .78, -.60), .10), r)]); B = [bras(g, s, b) for s in (-1, 1)]; J = [jambe(g, s, b) for s in (-1, 1)]
        nez = (0, -.095, .5, .040, '#e8839a'); bouche = [arc(-.12, 0, -.19, .035), arc(0, .12, -.19, .035)]; moust = 1; y = (.225, .055, .094)
    elif nom == 'lapin':
        w, b, r = '#efe6dc', '#ffffff', '#f4a9b8'
        T_ = tete([(ell(t(0, 0, 0), (.53, .475, .47)), w), (miroir(ell(t(.095, -.17, .41), (.135, .11, .12))), b), (miroir(ell(t(.28, -.15, .10), (.25, .23, .28))), w), oreilles(cone(t(.17, .36, -.04), t(.30, 1.02, -.10), .105, .115, .6), w)],
            [(miroir(cone(t(.18, .50, .04), t(.295, .98, -.02), .045, .062, 1)), r), (miroir(ell(t(.40, -.13, .36), (.09, .065, .14))), '#f7c3cb')], boite_=((-.8, .72, -.65), (.8, 2.62, .75)))
        C = corps(w, b, [(boule((0, .34, -.36), .15), b)]); B = [bras(w, s, b) for s in (-1, 1)]; J = [jambe(w, s, b) for s in (-1, 1)]
        nez = (0, -.095, .5, .040, '#e8839a'); bouche = [arc(-.12, 0, -.20, .035), arc(0, .12, -.20, .035)]; dents = (0, -.275, .5); chapeau = (0, .02, .10, .92)
    elif nom == 'ours':
        m, b, r = '#a9713f', '#f3d9b3', '#8a5529'
        T_ = tete([(ell(t(0, 0, 0), CRANE), m), (ell(t(0, -.155, .37), (.235, .175, .20)), b), (miroir(ell(t(.28, -.13, .08), (.26, .24, .28))), m), oreilles(ell(t(.42, .36, -.03), (.175, .175, .10)), m)], [(miroir(ell(t(.425, .365, .07), (.10, .10, .07))), b)])
        C = corps(m, b, [(boule((0, .34, -.33), .10), m)], large=1.08); B = [bras(m, s, r) for s in (-1, 1)]; J = [jambe(m, s, r) for s in (-1, 1)]; nez = (0, -.075, .5, .072, '#2d1c18'); bouche = [arc(-.12, 0, -.215, .04), arc(0, .12, -.215, .04)]
    elif nom == 'panda':
        w, n = '#fbfaf7', '#2b2d3b'
        T_ = tete([(ell(t(0, 0, 0), (.57, .485, .47)), w), (ell(t(0, -.16, .38), (.20, .145, .16)), w), (miroir(ell(t(.29, -.13, .08), (.26, .24, .28))), w), oreilles(ell(t(.43, .36, -.03), (.18, .18, .105)), n)], [(miroir(ell(t(.212, .035, .45), (.108, .150, .16), (('z', -26),))), n)])
        C = corps(w, w, [(boule((0, .34, -.33), .10), w)], [(lambda p: np.abs(p[..., 1] - .79) - .115, n)], 1.08); B = [bras(n, s) for s in (-1, 1)]; J = [jambe(n, s) for s in (-1, 1)]; nez = (0, -.095, .5, .058, '#1d1d28'); bouche = [arc(-.11, 0, -.205, .035), arc(0, .11, -.205, .035)]; y = (.200, .06, .078)
    elif nom == 'grenouille':
        v, b, f = '#6cc24a', '#eaf7c6', '#4fa032'
        T_ = tete([(ell(t(0, -.03, 0), (.60, .40, .46)), v), (miroir(boule(t(.30, .30, .10), .205)), v), (ell(t(0, -.17, .10), (.53, .22, .42)), v)], [(lambda p: np.maximum(ell(t(0, -.36, .10), (.55, .24, .52))(p), -1), b), (miroir(ell(t(.44, -.08, .33), (.085, .055, .12))), '#f59aa5')])
        C = corps(v, b); B = [bras(v, s, f) for s in (-1, 1)]; J = [jambe(v, s, f) for s in (-1, 1)]; bouche = [arc(-.34, .34, -.115, .085, 17)]; y = (.30, .31, .115); chapeau = (0, .16, -.02, .80)
    elif nom == 'lion':
        c, b, m = '#f5bd4b', '#fff1d2', '#b65f27'
        cr = [boule(t(np.sin(a) * .56, np.cos(a) * .52 + .02, -.10), .185) for a in np.linspace(0, 2 * np.pi, 15)[:-1]]
        T_ = tete([(ell(t(0, 0, .04), (.49, .44, .45)), c), (ell(t(0, .0, -.16), (.60, .56, .30)), m)] + [(g, m) for g in cr] + [(miroir(ell(t(.095, -.165, .43), (.135, .11, .12))), b), oreilles(ell(t(.37, .36, .07), (.13, .13, .09)), c)], [(miroir(ell(t(.375, .365, .155), (.07, .07, .05))), b), (ell(t(0, -.30, .44), (.15, .12, .16)), b)], boite_=((-.9, .55, -.65), (.9, 2.2, .75)), k=.06)
        q = [(0, .28, -.24), (.12, .25, -.50), (.30, .38, -.66), (.36, .62, -.66)]
        C = corps(c, b, [(chaine(q, [.06, .055, .055, .05]), c), (ell((.37, .70, -.66), (.12, .15, .12)), m)]); B = [bras(c, s) for s in (-1, 1)]; J = [jambe(c, s) for s in (-1, 1)]; nez = (0, -.075, .5, .062, '#5a2c1d'); bouche = [arc(-.12, 0, -.20, .035), arc(0, .12, -.20, .035)]; chapeau = (0, .10, 0, 1.0)
    else:
        v, b, o = '#8b6cb5', '#f1e7fa', '#f4a62a'
        T_ = tete([(ell(t(0, 0, 0), (.56, .48, .45)), v), oreilles(cone(t(.30, .32, .03), t(.48, .60, .02), .15, .035, .8), v), (miroir(ell(t(.215, .02, .33), (.235, .245, .15))), b)], [], k=.035)
        T_.formes.append((cone(t(0, -.05, .46), t(0, -.17, .53), .075, .02), o)); T_ = tete(T_.formes, [], k=.03)
        pl = [(miroir(ell((x, h, .32), (.042, .030, .2))), '#bfa5dc') for h, xs in ((.65, (.0,)), (.55, (.075,)), (.45, (.0, .15)), (.35, (.075,))) for x in xs]
        C = corps(v, b, [(cone((0, .32, -.2), (0, .22, -.42), .13, .06, 1.6, 0), '#6d4f97')], pl); B = [Piece([(ell((s * .40, .56, -.01), (.10, .26, .17), (('z', s * 18),)), v), (ell((s * .47, .40, -.03), (.07, .16, .13), (('z', s * 24),)), '#6d4f97')], ((min(0, s * .75), .1, -.3), (max(0, s * .75), .95, .3)), .024, (s * .30, .76, 0), .05) for s in (-1, 1)]
        J = [Piece([(cone((s * .16, .24, 0), (s * .16, .10, .02), .10, .06), v)] + [(cone((s * .16, .06, .02), (s * .16 + d, .045, .19), .05, .042), o) for d in (-.09, 0, .09)], ((min(-.05, s * .42), -.03, -.15), (max(.05, s * .42), .4, .3)), .022, (s * .16, .28, 0), .03) for s in (-1, 1)]; y = (.215, .03, .125)
    e = {'yeux': [yeux_sur(T_, s * y[0], y[1], y[2]) for s in (-1, 1)], 'joie': [trait(T_, [(s * y[0] + d, yy) for d, yy in [(-y[2] * 1.05 * np.cos(a), y[1] - y[2] * .35 + y[2] * .95 * np.sin(a)) for a in np.linspace(0, np.pi, 9)]], .012) for s in (-1, 1)], 'bouche': [trait(T_, l) for l in bouche or []], 'chapeau': chapeau}
    if nez: e['nez'] = {**yeux_sur(T_, 0, nez[1], nez[3]), 'c': nez[4]}
    if dents: e['dents'] = trait(T_, [(0, dents[1])])[0]
    if moust: e['moustaches'] = [yeux_sur(T_, s * .30, h, .01)['p'] for s in (-1, 1) for h in (-.15, -.21)]
    if nom == 'grenouille': e['blanc'] = 1
    ecrire(nom, {'corps': C, 'tete': T_, 'brasG': B[0], 'brasD': B[1], 'jambeG': J[0], 'jambeD': J[1]}, e)

# ---------- les habits : « _t » prend la couleur du joueur, « _f » garde la sienne ----------
def habits():
    W, OR, N = '#ffffff', '#f6c445', '#2b2d3b'; P = {}
    tours = lambda R, r, y, **k: tore((0, y, 0), R, r, **k)
    cou = lambda f, b, pas=.02, **k: Piece(f, b, pas, (0, .3, 0), k.pop('k', .03), k.pop('peint', ()), .8)
    P['noeud_t'] = cou([(miroir(cone((.03, .85, .33), (.19, .85, .31), .035, .095, .55)), W)], ((-.4, .68, .2), (.4, 1.02, .46))); P['noeud_f'] = cou([(ell((0, .85, .345), (.052, .06, .05)), '#fff8ec')], ((-.1, .75, .24), (.1, .95, .45)), .014)
    P['echarpe_t'] = cou([(tore((0, .86, .01), .27, .092, (('x', 6),), .9), W), (boite((.13, .66, .345), (.085, .20, .038), .03, (('x', 7), ('z', 6))), W), (boule((.10, .85, .31), .085), W)], ((-.5, .38, -.42), (.5, 1.05, .5)), .022, peint=[(lambda p: np.where(p[..., 2] > .28, np.abs(((p[..., 1] - .44) % .13) - .065) - .02, 1), '#d9d9d9')])
    P['medaille_t'] = cou([(miroir(cone((.20, .90, .17), (.02, .60, .335), .032, .032, .7)), W)], ((-.4, .5, .0), (.4, 1.02, .5)), .016)
    et5 = [(np.cos(a) * r, np.sin(a) * r) for i, a in enumerate(np.linspace(np.pi / 2, np.pi * 2.5, 11)[:-1]) for r in [.075 if i % 2 == 0 else .033]]
    P['medaille_f'] = cou([(ell((0, .53, .36), (.125, .125, .035)), OR)], ((-.2, .36, .25), (.2, .7, .46)), .012, peint=[(union([cone((0, .53, .39), (x, y + .53, .39), .03, .012) for x, y in et5[::2]], .01), '#fff3c4')])
    P['cape_t'] = Cape(); P['cape_col_t'] = cou([(tore((0, .87, 0), .245, .05, (('x', 8),)), W)], ((-.4, .7, -.4), (.4, 1.05, .42)), .022); P['cape_f'] = cou([(boule((0, .84, .27), .055), OR)], ((-.1, .74, .15), (.1, .94, .4)), .014)
    pl = [((.10, .70, -.27), (.34 + .30 * np.cos(np.radians(a)), .70 + l * np.sin(np.radians(a)), -.40 - .05 * i), .075 - .006 * i) for i, (a, l) in enumerate(((62, .52), (38, .52), (12, .50), (-16, .46), (-42, .40)))]
    P['ailes_f'] = cou([(miroir(cone(a, b, r + .035, .088, .5)), '#eaf5ff') for a, b, r in pl] + [(miroir(ell((.27, .80, -.36), (.25, .25, .075), (('z', 20),))), '#ffffff')], ((-.9, .2, -.8), (.9, 1.45, -.02)), .024, k=.02)
    # la tête : décrits comme si le crâne était au centre (0 ; 1,34 ; 0)
    hat = lambda f, b, pas=.022, **k: Piece(f, b, pas, COU, k.pop('k', .03), k.pop('peint', ()), .8)
    dome = lambda r, y: et(ell(t(0, .02, -.02), (.565 * r, .60 * r, .50 * r)), lambda p: (1.34 + y) - p[..., 1], .03)
    P['casquette_t'] = hat([(dome(1.02, .22), W), (et(ell(t(0, .20, .42), (.42, .055, .38)), lambda p: .22 - p[..., 2], .03), W)], ((-.75, 1.4, -.7), (.75, 2.15, .95)), .024); P['casquette_f'] = hat([(boule(t(0, .635, -.02), .045), '#fff8ec'), (ell(t(0, .39, .445), (.12, .10, .03), (('x', -28),)), '#fff8ec')], ((-.2, 1.6, -.15), (.2, 2.1, .6)), .014)
    P['magicien_t'] = hat([(cone(t(0, .42, -.03), t(.03, .92, -.10), .31, .10), W), (cone(t(.03, .92, -.10), t(.17, 1.12, -.16), .10, .035), W), (ell(t(0, .33, -.02), (.66, .05, .62)), W)], ((-.85, 1.5, -.8), (.85, 2.65, .8)), .026, k=.05)
    P['magicien_f'] = hat([(et(ell(t(0, .425, -.03), (.352, .06, .352)), lambda p: np.abs(p[..., 1] - 1.765) - .05, .02), OR)] + [(union([cone(t(x0, y0, z0), t(x0 + x * 1.1, y0 + y * 1.1, z0 - .02 - .25 * y), .022, .012) for x, y in et5[::2]], .012), OR) for x0, y0, z0 in ((.02, .62, .245),)], ((-.5, 1.6, -.5), (.5, 2.2, .5)), .016)
    py = lambda p: (p[..., 1] - 1.34 - .52 - .13 * np.abs(((np.arctan2(p[..., 0], p[..., 2]) / (2 * np.pi) * 7 + .5) % 1) - .5) * 2 * 1.0) * .75
    def bande(p): r = np.sqrt((p[..., 0] / 1.0) ** 2 + ((p[..., 2] + .03) / .95) ** 2) - (.36 + .18 * (p[..., 1] - 1.72)); return -smin(-(np.abs(r) - .026), -np.maximum(py(p), 1.68 - p[..., 1]), .03)
    bij = [(boule(t(np.sin(a) * .385, .415, -.03 + np.cos(a) * .37), .036), c) for a, c in zip(np.linspace(0, 2 * np.pi, 8)[:-1], ('#e2543b', '#2f8fd0', '#3fa66a', '#e2543b', '#2f8fd0', '#3fa66a', '#7a5bd0'))]
    P['couronne_f'] = hat([(bande, OR), (tore(t(0, .345, -.03), .365, .028), OR)] + bij + [(boule(t(np.sin(a) * .43, .665, -.03 + np.cos(a) * .41), .032), '#fff0b8') for a in np.linspace(0, 2 * np.pi, 8)[:-1] + np.pi / 7], ((-.6, 1.55, -.6), (.6, 2.15, .55)), .0145, k=.012)
    
    for h in sorted({n.split('_')[0] for n in P}): ecrire('habit-' + h, {n: q for n, q in P.items() if n.split('_')[0] == h}, autres=False)
# ---------- le décor du Sentier des calculs (jeu-3d-sentier/modeles/decor.glb) ----------
def decor():
    global ICI
    V_, O, P = '#7cc65a', (0, 0, 0), {}
    ang = lambda p: np.arctan2(p[..., 2], p[..., 0])
    def herbe(p):
        a = ang(p); r = np.sqrt(p[..., 0] ** 2 + p[..., 2] ** 2); R = 1.12 + .06 * np.sin(3 * a + .5) + .035 * np.sin(5 * a); b = .13 + .055 * np.sin(7 * a) + .04 * np.sin(11 * a + 1); h = p[..., 1] + b / 2
        q = np.stack([r - (R - .07), np.abs(h) - (b / 2 - .06)], -1); return (L(np.maximum(q, 0)) + np.minimum(q.max(-1), 0) - .07) * .8
    roc = union([ell((0, -.50, 0), (1.02, .52, .98)), ell((.12, -1.0, .05), (.66, .55, .62)), cone((.05, -1.3, 0), (-.08, -1.95, .05), .36, .07), ell((-.55, -.75, .30), (.34, .42, .34)), ell((.62, -.72, -.25), (.30, .40, .33)), ell((.25, -.85, .60), (.30, .36, .26))], .12)
    P['herbe'] = Piece([(herbe, W_)], ((-1.4, -.45, -1.4), (1.4, .15, 1.4)), .05, O, 0, ao=.7)
    P['roche'] = Piece([(moins(roc, lambda p: -.10 - p[..., 1]), '#b08a68')], ((-1.3, -2.2, -1.3), (1.3, .05, 1.3)), .06, O, 0, [(lambda p: np.abs(((p[..., 1] + .06 * np.sin(p[..., 0] * 4)) % .42) - .21) - .05, '#9a7457')])
    P['arbre'] = Piece([(cone((0, 0, 0), (.03, .62, 0), .10, .07), '#8a5a35'), (ell((0, 1.0, 0), (.40, .36, .38)), '#5fb04a'), (ell((.24, .84, .10), (.26, .23, .25)), '#5fb04a'), (ell((-.25, .88, .02), (.27, .24, .26)), '#58a744'), (ell((.02, 1.24, -.02), (.26, .22, .25)), '#74c25a')], ((-.7, -.15, -.6), (.7, 1.6, .6)), .042, O, .05)
    P['sapin'] = Piece([(cone((0, 0, 0), (0, .3, 0), .085, .075), '#7b5233')] + [(cone((0, y, 0), (0, y + h, 0), r, .03), '#3f9a5c') for y, h, r in ((.42, .42, .30), (.72, .40, .235), (1.0, .38, .165))], ((-.5, -.15, -.5), (.5, 1.55, .5)), .04, O, .02)
    P['champignon'] = Piece([(cone((0, 0, 0), (0, .20, 0), .075, .055), '#fff3df'), (et(ell((0, .20, 0), (.19, .17, .19)), lambda p: .19 - p[..., 1], .03), '#e2543b')], ((-.3, -.12, -.3), (.3, .45, .3)), .02, O, 0, [(boule((np.sin(a) * .13, .29, np.cos(a) * .13), .036), '#ffffff') for a in (0, 1.6, 3.1, 4.7)] + [(boule((0, .375, 0), .04), '#ffffff')])
    P['fleur'] = Piece([(cone((0, 0, 0), (0, .20, 0), .014, .012), '#4c9a3e')] + [(ell((np.sin(a) * .055, .22, np.cos(a) * .055), (.038, .022, .038)), W_) for a in np.linspace(0, 2 * np.pi, 6)[:-1]] + [(boule((0, .232, 0), .030), '#f6c445')], ((-.14, -.04, -.14), (.14, .3, .14)), .011, O, .008, kc=.004)
    P['pierre'] = Piece([(ell((0, .05, 0), (.17, .12, .13)), '#a9a6b5'), (ell((.13, .03, .06), (.09, .07, .08)), '#bdbac8')], ((-.3, -.12, -.25), (.3, .25, .25)), .025, O, .03)
    P['nuage'] = Piece([(ell((x, y, z), (r * 1.15, r, r)), '#ffffff') for x, y, z, r in ((0, 0, 0, .50), (.55, -.08, .05, .36), (-.55, -.10, 0, .38), (.22, .18, -.05, .36), (-.95, -.18, .02, .22), (.95, -.18, 0, .22))], ((-1.4, -.7, -.7), (1.4, .75, .7)), .07, O, .12, ao=.35)
    bois, fer = '#a4683a', '#f6c445'
    P['coffre'] = Piece([(boite((0, .17, 0), (.34, .17, .23), .035), bois)], ((-.45, -.08, -.35), (.45, .42, .35)), .022, O, 0, [(boite((x, .17, 0), (.032, .3, .4), .01), fer) for x in (-.24, .24)])
    P['couvercle'] = Piece([(et(ell((0, .34, 0), (.36, .21, .245)), lambda p: .335 - p[..., 1], .02), bois)], ((-.45, .28, -.35), (.45, .62, .35)), .020, (0, .34, -.23), 0, [(boite((x, .4, 0), (.032, .3, .4), .01), fer) for x in (-.24, .24)])
    P['mat'] = Piece([(cone((0, 0, 0), (0, 1.75, 0), .035, .028), '#fff3df'), (boule((0, 1.80, 0), .06), fer)], ((-.12, -.08, -.12), (.12, 1.92, .12)), .02, O, .01)
    g = ICI; ICI = os.path.join(g, '..', '..', 'jeu-3d-sentier', 'modeles'); os.makedirs(ICI, exist_ok=True); ecrire('decor', P, autres=False); ICI = g
W_ = '#ffffff'
if __name__ == '__main__':
    os.makedirs(ICI, exist_ok=True)
    for n in sys.argv[1:] or ['renard', 'chat', 'lapin', 'ours', 'panda', 'grenouille', 'lion', 'hibou', 'habits']: {'habits': habits, 'decor': decor}.get(n, lambda: animal(n))()
