#!/usr/bin/env python3
"""Sculpte les humains d'Académia en 3D : python3 academia/outils3d/humains.py [corps tete_m coif_afro …]   (numpy et scikit-image)
Les dessins 2D sont faits de pièces partagées ; ici de même. Chaque pièce n'a pas de couleur à elle : js/jeu3d/humains3d.js la teinte et l'assemble.
Canaux gardés par point : rouge = ombre douce, vert = part de la 2e teinte (reflet, oreille), bleu = part de la 3e (joues).
Mesures : un enfant fait 1,6 de haut, pieds à y = 0, regard vers +z. Une pièce en « _d » est décrite du côté x > 0 et retournée pour l'autre côté.
Après chaque export (obligatoire : retire les triangles inutiles et corrige min/max), avec MESHOPT=…/node_modules/meshoptimizer :
  corps, manteau, chap_* : node outils-jeux/simplifier-glb.js --garde=0.05 --erreur=0.011 --relief=0.25 …
  tete_*, coif_*, barbe_* : --garde=0.05 --erreur=0.006 --relief=0.3 …      fin_* (yeux, bouches, fils) : --garde=0.6 --erreur=0.0008 …"""
import os, sys
import numpy as np
sys.dont_write_bytecode = True
RACINE = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '..')
sys.path.insert(0, os.path.join(RACINE, 'joueurs', 'outils'))
import modeles as M
from modeles import V, L, ell, boule, cone, chaine, union, boite, tore, moins, et, miroir, smin, flou
from skimage.measure import marching_cubes
M.ICI = os.path.join(RACINE, 'academia', 'assets', '3d')
X, Y, Z = (lambda p: p[..., 0]), (lambda p: p[..., 1]), (lambda p: p[..., 2])

# ---------- outils ----------
gonfle = lambda f, e: (lambda p: f(p) - e)
dessus = lambda y: (lambda p: y - p[..., 1])                    # garde ce qui est au-dessus de y
dessous = lambda y: (lambda p: p[..., 1] - y)
def plan(a, n):
    a, n = V(*a), V(*n); n = n / L(n); return lambda p: (p - a) @ n
def lame(a, n, e): f = plan(a, n); return lambda p: np.abs(f(p)) - e
def ourlet(f, g, r): return lambda p: np.sqrt(f(p) ** 2 + g(p) ** 2) - r      # un bourrelet le long de la rencontre de deux surfaces
def relief(f, motif, e=.012):
    """une bande d'étoffe posée sur la surface f, aux bords ronds"""
    a = e * .9
    def g(p): q = np.stack([np.abs(f(p)) - e + a, motif(p) + a], -1); return L(np.maximum(q, 0)) + np.minimum(q.max(-1), 0) - a
    return g
def boucle_lisse(pts, rs, n=5):
    """une mèche : la chaîne de boules passe en douceur par les points donnés"""
    P, R = np.array(pts, float), np.array(rs, float); T = np.arange(len(P)); u = np.linspace(0, len(P) - 1, (len(P) - 1) * n + 1); Q = np.c_[P, R]; E = np.r_[[2 * Q[0] - Q[1]], Q, [2 * Q[-1] - Q[-2]]]; o = []
    for x in u:
        i = min(int(x), len(P) - 2); t = x - i; a, b, c, d = E[i:i + 4]; o.append(.5 * (2 * b + (c - a) * t + (2 * a - 5 * b + 4 * c - d) * t * t + (3 * b - a - 3 * c + d) * t ** 3))
    o = np.array(o); o[:, 3] = np.maximum(o[:, 3], min(rs)); k = [cone(o[i, :3], o[i + 1, :3], o[i, 3], o[i + 1, 3]) for i in range(len(o) - 1)]; return lambda p: np.min([g(p) for g in k], 0)
def tour(rayon, pente=.8, sz=1.0): return lambda p: (np.sqrt(p[..., 0] ** 2 + (p[..., 2] / sz) ** 2) - rayon(p[..., 1])) * pente
def surface(f, x, y, z0=1.0):
    """le point de la surface vu de face en (x, y)"""
    p = np.stack([x, y, np.full(np.shape(x), z0)], -1).astype(float)
    for _ in range(90): p[..., 2] -= f(p) * .75
    return p
def pente(f, p, e=.004): return np.stack([f(p + e * V(*(i == j for j in range(3)))) - f(p - e * V(*(i == j for j in range(3)))) for i in range(3)], -1)

class Solide(M.Piece):
    """une pièce pleine d'une seule teinte ; voisins : ce qui lui fait de l'ombre ; t2, t3 : masques des autres teintes"""
    def __init__(s, f, boite_, pas=.02, voisins=(), t2=None, t3=None, ao=1.0):
        s.f, s.b, s.pas, s.voisins, s.t2, s.t3, s.ao, s.pivot = f, boite_, pas, voisins, t2, t3, ao, V(0, 0, 0)
    def mailler(s, autres=()):
        a, b = V(*s.b[0]), V(*s.b[1])
        for _ in range(14):
            n = np.ceil((b - a) / s.pas).astype(int) + 1; g = np.stack(np.meshgrid(*[a[i] + np.arange(n[i]) * s.pas for i in range(3)], indexing='ij'), -1); d = s.f(g); ok = True
            for i in range(3):
                if np.take(d, 0, i).min() <= 0: a[i] -= .06; ok = False
                if np.take(d, -1, i).min() <= 0: b[i] += .06; ok = False
            if ok: break
        assert ok and d.min() < 0, (ok, d.min())
        v, t, _, _ = marching_cubes(d, 0, spacing=(s.pas,) * 3); v = v + a
        for _ in range(3): v = v - s.normale(v) * np.clip(s.f(v), -s.pas, s.pas)[:, None] * .8
        n = s.normale(v); o = np.zeros(len(v)); tout = [s.f] + list(s.voisins)
        for h, k in ((.03, .28), (.07, .34), (.14, .38)): o += k * np.clip((h - np.min([f(v + n * h) for f in tout], 0)) / h, 0, 1)
        c = np.stack([1 - .60 * s.ao * np.clip(o, 0, 1)] + [m(v, n) if m else np.zeros(len(v)) for m in (s.t2, s.t3)], -1)
        x = np.cross(v[t[:, 1]] - v[t[:, 0]], v[t[:, 2]] - v[t[:, 0]])
        if ((x * n[t[:, 0]]).sum(-1) < 0).mean() > .5: t = t[:, ::-1]
        t = t[L(x) > 1e-9]; return v, n, np.clip(c, 0, 1), t.astype(np.uint32)

class Nappes:
    """des coussinets posés sur le visage (yeux, sourcils, bouche) : grilles (x, y, épaisseur) plaquées sur la surface f"""
    pivot = V(0, 0, 0)
    def __init__(s, f, grilles): s.f, s.g = f, grilles
    def mailler(s, autres=()):
        Vs, Ns, Ts, k = [], [], [], 0
        for x, y, h in s.g:
            p = surface(s.f, x, y); n = pente(s.f, p); n /= L(n)[..., None]; q = p + n * h[..., None]
            du, dv = np.gradient(q, axis=0), np.gradient(q, axis=1); m = np.cross(du, dv); l = L(m)
            m = np.where((l > 1e-9)[..., None], m / np.maximum(l, 1e-9)[..., None], n); m = np.where((m * n).sum(-1, keepdims=True) < 0, -m, m)
            a, b = x.shape; i = np.arange(a * b).reshape(a, b); A, B, C, D = [u.ravel() for u in (i[:-1, :-1], i[:-1, 1:], i[1:, :-1], i[1:, 1:])]
            t = np.concatenate([np.stack([A, B, C], 1), np.stack([B, D, C], 1)]); q = q.reshape(-1, 3); m = m.reshape(-1, 3)
            w = np.cross(q[t[:, 1]] - q[t[:, 0]], q[t[:, 2]] - q[t[:, 0]]); g = L(w) > 1e-10; r = (w * m[t[:, 0]]).sum(-1) < 0; t[r] = t[r][:, ::-1]
            Vs.append(q); Ns.append(m); Ts.append(t[g] + k); k += a * b
        v = np.concatenate(Vs); c = np.zeros(v.shape); c[:, 0] = 1; return v, np.concatenate(Ns), c, np.concatenate(Ts).astype(np.uint32)
def disque(cx, cy, rx, ry, h0, h1, rot=0, na=20, nr=5):
    u, a = np.meshgrid(np.linspace(0, 1, nr) ** .8, np.linspace(0, 2 * np.pi, na), indexing='ij'); x, y = u * np.cos(a) * rx, u * np.sin(a) * ry; r = np.radians(rot)
    h = h1(cx + x * np.cos(r) - y * np.sin(r), cy + x * np.sin(r) + y * np.cos(r)) if callable(h1) else h1
    return cx + x * np.cos(r) - y * np.sin(r), cy + x * np.sin(r) + y * np.cos(r), h0 * np.sqrt(np.maximum(1 - u * u, 0)) + h
def bande(ligne, large, epais, n=12, m=5, dh=0):
    """un trait bombé : ligne(u) → x, y ; large(u) → demi-largeur ; bouts arrondis"""
    u, v = np.meshgrid(np.linspace(0, 1, n), np.linspace(-1, 1, m), indexing='ij'); x, y = ligne(u); e = 1e-3; x2, y2 = ligne(u + e); dx, dy = x2 - x, y2 - y; l = np.hypot(dx, dy); w = large(u)
    return x - dy / l * v * w, y + dx / l * v * w, epais * np.sqrt(np.maximum(1 - v * v, 0)) * np.minimum(1, np.sin(np.pi * np.clip(u, .0, 1)) * 3 + .2) - .003 + dh
def fente(x0, x1, haut, bas, h, n=12, m=5):
    u, v = np.meshgrid(np.linspace(0, 1, n), np.linspace(0, 1, m), indexing='ij'); return x0 + (x1 - x0) * u, bas(u) * (1 - v) + haut(u) * v, np.full(u.shape, h)

class Fil:
    """un tube le long d'une courbe"""
    pivot = V(0, 0, 0)
    def __init__(s, courbes, r, n=7): s.c, s.r, s.n = courbes, r, n
    def mailler(s, autres=()):
        Vs, Ns, Ts, k = [], [], [], 0
        for c in s.c:
            c = np.array(c, float); m = len(c); ferme = L(c[0] - c[-1]) < 1e-6; d = np.gradient(c, axis=0)
            if ferme: d[0] = d[-1] = c[1] - c[-2]
            d /= L(d)[:, None]; ref = V(0, 0, 1) if np.abs(d[:, 2]).max() < .95 else V(1, .3, 0); a = np.cross(d, ref); a /= L(a)[:, None]; b = np.cross(d, a)
            w = np.linspace(0, 2 * np.pi, s.n + 1)[:-1]; n = a[:, None] * np.cos(w)[None, :, None] + b[:, None] * np.sin(w)[None, :, None]; r = np.full(m, s.r)
            v = c[:, None] + n * r[:, None, None]; i = np.arange(m * s.n).reshape(m, s.n); j = np.roll(i, -1, 1); A, B, C, D = [q.ravel() for q in (i[:-1], j[:-1], i[1:], j[1:])]
            t = np.concatenate([np.stack([A, B, C], 1), np.stack([B, D, C], 1)]); v, n = v.reshape(-1, 3), n.reshape(-1, 3)
            if not ferme:
                v = np.concatenate([v, [c[0] - d[0] * s.r * .7, c[-1] + d[-1] * s.r * .7]]); n = np.concatenate([n, [-d[0], d[-1]]]); z = m * s.n; q = np.arange(s.n); q2 = np.roll(q, -1)
                t = np.concatenate([t, np.stack([q, q2, np.full(s.n, z)], 1), np.stack([q + z - s.n, q2 + z - s.n, np.full(s.n, z + 1)], 1)])
            w = np.cross(v[t[:, 1]] - v[t[:, 0]], v[t[:, 2]] - v[t[:, 0]]); f = (w * n[t].sum(1)).sum(-1) < 0; t[f] = t[f][:, ::-1]
            Vs.append(v); Ns.append(n); Ts.append(t + k); k += len(v)
        v = np.concatenate(Vs); c = np.zeros(v.shape); c[:, 0] = 1; return v, np.concatenate(Ns), c, np.concatenate(Ts).astype(np.uint32)

# ---------- la tête nue : « m », mâchoire carrée ; « f », ronde ----------
CM, CF = V(0, 1.155, 0), V(0, 1.175, 0)
CRANE = {'m': union([boite(CM, (.325, .37, .30), .235), ell((0, 1.10, .02), (.335, .30, .295))], .05), 'f': union([ell(CF, (.372, .355, .325)), ell((0, 1.09, .02), (.345, .25, .30))], .06)}
OR = {'m': V(.375, 1.075, -.02), 'f': V(.395, 1.10, -.02)}
oreilles = lambda q: miroir(ell(OR[q], (.088, .108, .055), (('y', -18),)))
FACE = {'m': dict(xo=.132, yo=1.065, rx=.077, ry=.090, nez=.992, bouche=.905, sourcil=1.195), 'f': dict(xo=.142, yo=1.105, rx=.080, ry=.100, nez=1.022, bouche=.945, sourcil=1.245)}
def joue(q):
    F = FACE[q]; return lambda v, n: np.clip(1.25 - np.sqrt(((np.abs(v[:, 0]) - .215) / .062) ** 2 + ((v[:, 1] - F['bouche'] - .035) / .042) ** 2), 0, 1) * (v[:, 2] > 0)
def creux(q):
    c = OR[q]; f = miroir(ell(c + V(.012, 0, .05), (.052, .068, .045))); return lambda v, n: flou(f(v), .015)

# ---------- les cheveux : une calotte qui épouse le crâne, ouverte devant ----------
def calotte(q, e=.05, front=1.27, large=.262, z0=.06, patte=1.0, nuque=.90, frange=None, oreille=True):
    h = frange or (lambda x: front - .10 * x * x * 4)
    trou = lambda p: np.maximum(np.maximum((Y(p) - h(X(p))) * .8, np.abs(X(p)) - large), z0 - Z(p))
    bas = lambda p: nuque + (patte - nuque) * np.clip((Z(p) + .10) / .12, 0, 1) - Y(p)
    f = moins(et(gonfle(CRANE[q], e), lambda p: bas(p) * .7, .05), trou, .025)
    return moins(f, miroir(ell(OR[q] + V(.03, -.015, .005), (.13, .118, .078))), .03) if oreille else f
reflet = lambda y0, y1: (lambda v, n: np.clip((v[:, 1] - y0) / (y1 - y0), 0, 1) ** 1.5 * .9)
BT = ((-.55, .7, -.5), (.55, 1.75, .5))
def frange_f(x): return 1.338 - .16 * np.clip((x + .055) / .16, 0, 1) ** .9 + .105 * np.clip((x - .105) / .14, 0, 1) ** .7 - .085 * np.clip((-.055 - x) / .22, 0, 1) ** .8
def coiffures():
    P = {}
    S = lambda nom, f, q='m', b=BT, pas=.018, r=(1.38, 1.62), ao=1.0: P.setdefault(nom, {}).update({'cheveux': Solide(f, b, pas, [CRANE[q], oreilles(q)], reflet(*r), ao=ao)})
    # la mèche : une banane et une grande pointe à droite de l'image
    S('meche', union([calotte('m', .045, 1.262), ell((0, 1.47, .06), (.385, .145, .32), (('z', -4),)), boucle_lisse([(-.16, 1.45, .10), (-.36, 1.485, .08), (-.505, 1.555, .03)], [.150, .095, .014]), boucle_lisse([(.10, 1.48, .06), (.27, 1.60, .04), (.345, 1.76, .0), (.330, 1.90, -.04)], [.190, .150, .080, .012])], .09), r=(1.45, 1.80), b=((-.6, .8, -.45), (.6, 1.95, .5)))
    # la brosse : plate dessus, plus large en haut, avec son petit cran
    br = lambda p: boite((0, 1.435, -.005), (.350, .195, .322), .150)(np.stack([X(p) / (1 + .30 * (Y(p) - 1.42)), Y(p) - .16 * X(p) ** 2, Z(p) / (1 + .16 * (Y(p) - 1.42))], -1)) * .88
    cran = moins(union([calotte('m', .045, 1.268), br], .07), cone((.185, 1.665, .5), (.215, 1.665, -.5), .072, .072), .045)
    stries = lambda p: np.min([np.abs((X(p) - x0 - k * (Y(p) - 1.3)) + .03 * np.sin(Y(p) * 9)) for x0, k in ((-.27, -.10), (-.15, -.06), (-.035, 0), (.075, .05), (.285, .10))], 0)      # quelques mèches peignées vers le haut
    S('brosse', lambda p: cran(p) + .016 * np.exp(-(stries(p) / .016) ** 2) * np.clip((Y(p) - 1.29) / .07, 0, 1), r=(1.50, 1.60), pas=.0155)
    S('court', et(calotte('m', .042, 1.275), dessous(1.40), .03))   # toujours sous un chapeau
    S('couronne', et(calotte('m', .030, 1.60, large=.285, z0=-.02, patte=1.215, nuque=1.17, oreille=False), dessous(1.415), .03), r=(1.36, 1.6))
    # le bol et son épi
    dents = lambda x: 1.268 - .10 * x * x * 4 - .022 * np.abs(np.cos(x * np.pi / .098))
    S('bol', union([calotte('m', .058, frange=dents, nuque=.955, patte=1.0), ell((0, 1.40, -.01), (.395, .235, .355))], .05), b=((-.5, .8, -.5), (.5, 1.75, .5)), pas=.0165, r=(1.45, 1.68))
    P['bol']['epi'] = Solide(boucle_lisse([(.02, 1.57, 0), (.035, 1.68, 0), (.09, 1.765, 0), (.185, 1.80, 0)], [.070, .055, .036, .007]), ((-.1, 1.5, -.1), (.25, 1.85, .1)), .013)
    # l'afro : des boules sur une grosse boule
    b = []; g = np.pi * (3 - 5 ** .5)
    for i in range(62):
        y = 1 - 2 * (i + .5) / 62; r = np.sqrt(1 - y * y); d = V(np.cos(g * i) * r, y, np.sin(g * i) * r); c = V(0, 1.395, -.045) + d * V(.375, .285, .325)
        if not (d[2] > .25 and c[1] < 1.335): b.append(boule(c, .108))
    S('afro', union([et(ell((0, 1.40, -.05), (.41, .32, .36)), lambda p: np.where(Z(p) > .05, 1.29 - Y(p), -1.), .03)] + b, .022), b=((-.6, .95, -.55), (.6, 1.85, .45)), pas=.02, r=(1.45, 1.8))
    # les cheveux longs de la première héroïne : tout droits jusqu'au milieu du dos, une mèche claire en travers du front
    long_ = lambda p: 1.345 - .03 * np.clip((p + .04) / .3, 0, 1) - .185 * np.clip((-.04 - p) / .24, 0, 1) ** 1.05
    # une lame de cheveux posée sur le front : large au milieu, pointue au bout, qui frôle le sourcil
    def lam(x): return np.clip((x + .045) / .385, 0, 1)
    mch = lambda p: np.maximum.reduce([Y(p) - (1.425 - .245 * lam(X(p)) ** 1.6), (1.352 - .200 * lam(X(p)) ** .85) - Y(p), -.050 - X(p), X(p) - .335, .02 - Z(p)]) * .8
    meche2 = relief(gonfle(CRANE['f'], .055), mch, .019)
    dome = ell((0, 1.29, -.03), (.415, .355, .365))
    haut = et(dome, lambda p: np.where(Z(p) > .06, 1.31 - Y(p), 1.22 - Y(p)) * .8, .04)
    dos = union([ell((0, 1.05, -.215), (.365, .43, .155)), ell((0, .80, -.225), (.315, .25, .115))], .08)
    S('long', union([calotte('f', .05, frange=long_, nuque=.86, patte=1.10), haut, dos], .05), 'f', ((-.55, .5, -.5), (.55, 1.75, .5)), r=(1.45, 1.68))
    P['long']['meche'] = Solide(meche2, ((-.1, 1.1, .0), (.45, 1.45, .45)), .0125, [CRANE['f']])
    # les cheveux évasés : pincés à la nuque puis relevés en deux pointes
    pattes = miroir(boucle_lisse([(.300, 1.31, .185), (.322, 1.20, .165), (.330, 1.105, .145)], [.040, .040, .024]))
    ev = miroir(boucle_lisse([(.17, 1.13, -.215), (.245, .98, -.215), (.345, .86, -.18), (.520, .785, -.13)], [.160, .125, .095, .012]))
    fond = ell((0, 1.06, -.215), (.29, .17, .125)); vide = lambda f: moins(f, lambda p: np.maximum((Y(p) + 1.05 * np.abs(X(p)) - .975) * .69, Z(p) + .06), .04)
    hf = [calotte('f', .05, frange=frange_f, large=.285, nuque=.92, patte=1.19), haut, pattes]
    S('evase', vide(union(hf + [ev, fond], .05)), 'f', ((-.6, .7, -.5), (.6, 1.75, .5)), r=(1.45, 1.68))
    # sous un chapeau, la même sans le dessus
    S('evase_bas', vide(union([calotte('f', .042, frange=frange_f, large=.285, nuque=.92, patte=1.19), pattes, ev, fond], .05)), 'f', ((-.6, .7, -.5), (.6, 1.75, .5)), r=(1.9, 2.0))
    carre = et(ell((0, 1.10, -.10), (.405, .42, .315)), lambda p: np.maximum(.885 - Y(p), Z(p) - .02), .05)
    S('chignon', union(hf + [carre], .05), 'f', r=(1.45, 1.68)); P['chignon']['cheveux'].f = moins(P['chignon']['cheveux'].f, miroir(ell(OR['f'] + V(.03, 0, .01), (.12, .12, .075))), .03)
    P['chignon']['boule'] = Solide(ell((0, 1.755, -.05), (.150, .135, .145)), ((-.2, 1.55, -.25), (.2, 1.95, .15)), .018, [dome], reflet(1.78, 1.9)); P['chignon']['elastique'] = Solide(tore((0, 1.645, -.045), .088, .030), ((-.2, 1.55, -.25), (.2, 1.75, .15)), .015)
    S('couettes', union([calotte('f', .05, frange=long_, nuque=.86, patte=1.10), haut, carre], .05), 'f', r=(1.45, 1.68)); P['couettes']['cheveux'].f = moins(P['couettes']['cheveux'].f, miroir(ell(OR['f'] + V(.03, 0, .01), (.12, .12, .075))), .03)
    P['couettes']['meche'] = P['long']['meche']
    P['couettes']['couette_d'] = Solide(boucle_lisse([(.44, 1.40, -.05), (.545, 1.415, -.05), (.645, 1.31, -.04), (.685, 1.15, -.03), (.660, .99, -.01), (.590, .835, .01)], [.055, .092, .112, .104, .072, .022]), ((.35, .8, -.2), (.8, 1.55, .15)), .018, [dome], reflet(1.33, 1.5)); P['couettes']['noeud_d'] = Solide(ell((.425, 1.40, -.045), (.052, .078, .075)), ((.3, 1.3, -.15), (.52, 1.5, .1)), .013)
    a = np.radians(33); arc_ = lame((0, 1.16, -.02), (0, -np.sin(a), np.cos(a)), .040)
    P['bandeau'] = {'bandeau': Solide(et(relief(union([dome, gonfle(CRANE['f'], .05)], .05), arc_, .016), dessus(1.24), .01), ((-.5, 1.1, -.2), (.5, 1.75, .45)), .0135)}
    return P, union([gonfle(CRANE['f'], .05), dome], .05)

# ---------- barbes et moustaches ----------
def pose_z(f, pts, dz=0): return [tuple(surface(f, np.array([x]), np.array([y]))[0] + V(0, 0, dz)) for x, y in pts]
def barbes():
    m = CRANE['m']; P = {}
    bas = lambda p: Y(p) - (.955 + .45 * np.maximum(np.abs(X(p)) - .13, 0) + .03 * (np.abs(X(p)) < .1)); ras = lambda p: Y(p) - (.935 + .9 * np.maximum(np.abs(X(p)) - .20, 0))
    def poil(e, plus, coupe=None): f = et(et(gonfle(m, e), coupe or bas, .03), lambda p: .045 - Z(p), .02); return union([f] + plus, .07) if plus else f
    B = ((-.45, .3, -.05), (.45, 1.2, .55))
    P['barbe_ronde'] = poil(.035, [ell((0, .845, .215), (.275, .175, .145))]); P['barbe_longue'] = poil(.035, [ell((0, .84, .215), (.265, .16, .145)), boucle_lisse([(0, .80, .230), (0, .64, .262), (0, .455, .275)], [.205, .135, .020])]); P['barbe_courte'] = poil(.024, [], ras)
    return {k[6:]: Solide(f, B, .0165, [m], (lambda v, n: np.clip((.80 - v[:, 1]) / .2, 0, 1) * .6) if k != 'barbe_courte' else None) for k, f in P.items()}
def moustache(f, y=.945, l=.155, r=.036):
    p = pose_z(f, [(.012, y + .008), (.062, y + .010), (.112, y - .012), (l, y - .040)], .006); return Solide(miroir(chaine(p, [r * .8, r, r * .75, .010])), ((-.25, y - .12, .1), (.25, y + .1, .5)), .0115, [f])

# ---------- le visage : tout est plaqué sur la peau, ou sur la barbe ----------
def visage(q, P):
    f, F = CRANE[q], FACE[q]; xo, yo, rx, ry = F['xo'], F['yo'], F['rx'], F['ry']
    bosse = lambda c: (lambda x, y: .030 * np.sqrt(np.maximum(1 - ((x - c) / rx) ** 2 - ((y - yo) / ry) ** 2, 0)))
    def pose(dx, dy, a, b, h0, h1): return Nappes(f, [disque(s * xo + (s * dx[0] + dx[1]), yo + dy, a, b, h0, (lambda c: lambda x, y: bosse(c)(x, y) + h1)(s * xo)) for s in (-1, 1)])
    P['oeil_blanc'] = Nappes(f, [disque(s * xo, yo, rx, ry, .030, -.002, na=26, nr=6) for s in (-1, 1)])
    P['oeil_iris'] = pose((-.012, 0), -.004, rx * .70, ry * .74, .003, .003); P['oeil_pupille'] = pose((-.012, 0), -.006, rx * .42, ry * .48, .002, .0085)
    P['oeil_reflet'] = Nappes(f, [disque(s * (xo - .012) + dx * rx, yo + dy * ry, r * rx, r * rx, .003, (lambda c: lambda x, y: bosse(c)(x, y) + .0125)(s * xo), na=12, nr=3) for s in (-1, 1) for dx, dy, r in ((-.26, .30, .25), (.24, -.36, .12))])
    if q == 'f':      # les cils, tirés vers l'extérieur
        P['cils'] = Nappes(f, [bande(lambda u, s=s: (s * (xo + rx * 1.03 * -np.cos(np.radians(40 + 118 * u))), yo + ry * 1.03 * np.sin(np.radians(40 + 118 * u))), lambda u: .005 + .009 * u, .010, 12, 5, .004) for s in (-1, 1)] + [bande(lambda u, s=s, d=d: (s * (xo + rx * .90 + u * .040), yo + ry * (.42 + d) + u * .024), lambda u: .0095 * (1 - u) + .002, .009, 7, 5, .004) for s in (-1, 1) for d in (0, .28)])
    P['oeil_clos'] = Nappes(f, [bande(lambda u, s=s: (s * xo + (u * 2 - 1) * rx * .92, yo - .012 - .030 * (1 - (u * 2 - 1) ** 2)), lambda u: .0095 + 0 * u, .012, 11, 5) for s in (-1, 1)])
    P['oeil_joie'] = Nappes(f, [bande(lambda u, s=s: (s * xo + (u * 2 - 1) * rx * .95, yo - .025 + .058 * (1 - (u * 2 - 1) ** 2)), lambda u: .0115 + 0 * u, .013, 11, 5) for s in (-1, 1)])
    ys = F['sourcil']; ep = .016 if q == 'm' else .0125
    P['sourcils'] = Nappes(f, [bande(lambda u, s=s: (s * (xo - .062 + .130 * u), ys + .020 * np.sin(np.pi * np.clip(u, 0, 1) ** .8) - .012 * u), lambda u: ep * (1.05 - .45 * u), .014, 9, 5) for s in (-1, 1)])
    P['sourcils_epais'] = Nappes(f, [bande(lambda u, s=s: (s * (xo - .066 + .140 * u), ys - .002 + .018 * np.sin(np.pi * np.clip(u, 0, 1) ** .8) - .012 * u), lambda u: .023 * (1.05 - .35 * u), .019, 9, 5) for s in (-1, 1)])
    P['nez'] = Solide(ell(surface(f, np.array([0.]), np.array([F['nez']]))[0] + V(0, 0, .006), (.050, .037, .034)), ((-.1, F['nez'] - .08, .2), (.1, F['nez'] + .08, .42)), .013, [f], ao=.6)
def bouches(f, y, P, suf='', l=.088, dz=0):
    c = lambda u: 1 - (2 * u - 1) ** 2; r = lambda u: np.sqrt(np.maximum(1 - np.abs(2 * u - 1) ** 2.6, 0))
    # le sourire de tous les jours, ouvert, avec les dents ; puis la bouche qui parle ; puis la petite moue
    P['sourire' + suf] = Nappes(f, [fente(-l, l, lambda u: y + .016 - .014 * c(u), lambda u: y + .016 - .014 * c(u) - .060 * r(u), .004 + dz)]); P['sourire_dents' + suf] = Nappes(f, [fente(-l * .80, l * .80, lambda u: y + .0125 - .012 * c(u * .8 + .1), lambda u: y + .0125 - .012 * c(u * .8 + .1) - .020 * r(u) ** .5, .0065 + dz)])
    P['sourire_langue' + suf] = Nappes(f, [disque(0, y - .044, l * .42, .0125, .002, .006 + dz, na=16, nr=4)])
    P['parle' + suf] = Nappes(f, [fente(-l * .78, l * .78, lambda u: y + .014 - .012 * c(u), lambda u: y + .014 - .012 * c(u) - .078 * r(u), .004 + dz)]); P['parle_dents' + suf] = Nappes(f, [fente(-l * .60, l * .60, lambda u: y + .010 - .011 * c(u * .8 + .1), lambda u: y + .010 - .011 * c(u * .8 + .1) - .019 * r(u) ** .5, .0065 + dz)]); P['parle_langue' + suf] = Nappes(f, [disque(0, y - .054, l * .38, .015, .002, .006 + dz, na=16, nr=4)])
    P['moue' + suf] = Nappes(f, [bande(lambda u: (-.040 + .080 * u, y - .022 + .017 * c(u)), lambda u: .0085 + 0 * u, .009, 12, 6, dz)])
    P['trait' + suf] = Nappes(f, [bande(lambda u: ((-.056 + .112 * u), y - .002 - .026 * c(u)), lambda u: .0095 + 0 * u, .009, 14, 6, dz)])
def tete(q):
    f = CRANE[q]; P = {'peau': Solide(union([f, oreilles(q)], .03), ((-.55, .7, -.4), (.55, 1.6, .4)), .0165, [calotte(q, .05, FACE[q]['sourcil'] + .075)], creux(q), joue(q), .75)}
    F = {}; visage(q, F); P['nez'] = F.pop('nez')
    if q == 'm': P['moustache'] = moustache(f)
    else: P['boucle_d'] = Solide(cone((.440, 1.005, .012), (.428, .935, .012), .027, .027), ((.36, .88, -.06), (.5, 1.06, .08)), .012)
    return P
def figure(q):
    P = {}; f = CRANE[q]; visage(q, P); del P['nez']; bouches(f, FACE[q]['bouche'], P)
    if q == 'm': bouches(f, .872, P, '_m', .060)
    else:
        z = surface(f, np.array([.142]), np.array([1.105]))[0][2] + .052; R = .118; a = np.linspace(0, 2 * np.pi, 31)
        P['lunettes'] = Fil([np.stack([s * .142 + np.cos(a) * R, 1.105 + np.sin(a) * R, z - .03 * np.maximum(s * np.cos(a), 0)], -1) for s in (-1, 1)] + [[(-.027, 1.125, z), (0, 1.137, z + .008), (.027, 1.125, z)]] + [[(s * .258, 1.12, z - .028), (s * .345, 1.135, z - .13), (s * .395, 1.135, z - .30)] for s in (-1, 1)], .0115)
    return P
def barbe(n, b):
    P = {'barbe': b}; g = union([CRANE['m'], b.f], .01); bouches(g, .880, P, '', .062, .002); P['moustache'] = moustache(g, .950, .150, .038); return P

# ---------- le corps et les habits ----------
TORSE = union([boite((0, .60, 0), (.232, .20, .170), .125), ell((0, .715, -.005), (.265, .095, .160))], .06)
BASSIN = boite((0, .385, 0), (.238, .092, .176), .080)
EP, CO, MA = V(.245, .705, 0), V(.348, .545, .012), V(.372, .385, .045)
AX = (CO - EP) / L(CO - EP)
def corps():
    P = {}; B = ((-.4, .2, -.35), (.4, .95, .35)); bras_v = miroir(cone(EP, CO, .11, .11)); tete_v = ell((0, 1.14, 0), (.33, .34, .29))
    P['torse'] = Solide(TORSE, B, .021, [bras_v, tete_v]); P['cou'] = Solide(cone((0, .70, -.01), (0, .90, -.01), .130, .125), B, .02, [tete_v, TORSE]); P['bassin'] = Solide(BASSIN, B, .021, [TORSE])
    P['ceinture'] = Solide(boite((0, .455, 0), (.250, .036, .188), .034), B, .0175); P['boucle'] = Solide(boite((0, .455, .188), (.046, .034, .014), .012), ((-.1, .38, .1), (.1, .52, .26)), .0115)
    # le tee-shirt à col rond, le col de chemise, les bretelles, la bandoulière
    rond = ell((0, .862, .055), (.178, .190, .190))
    P['col_rond'] = Solide(ourlet(gonfle(TORSE, .004), rond, .0185), B, .012, [tete_v]); P['encolure_ronde'] = Solide(et(gonfle(TORSE, .007), rond, .01), B, .0165, [tete_v])
    P['encolure'] = Solide(relief(TORSE, lambda p: np.maximum(np.maximum(np.abs(X(p)) * 1.0 + (.775 - Y(p)) * .9 - .115, .665 - Y(p)), -Z(p)), .006), B, .0125, [tete_v])
    def pan(p): x = np.abs(X(p)); y = Y(p); return np.maximum.reduce([x * .62 + (.775 - y) - .150, -(x * .85 + (.775 - y)) + .098, x - .185, -Z(p) + .02]) * .7
    P['col'] = Solide(relief(gonfle(TORSE, .010), lambda p: pan(p) - .006, .014), B, .0115, [tete_v])
    bande_ = lambda p: np.abs(np.abs(X(p)) - .148 - .10 * (Y(p) - .6)) - .026
    P['bretelles'] = Solide(et(relief(gonfle(TORSE, .006), bande_, .011), dessus(.44), .01), B, .0125, [tete_v])
    P['bandouliere'] = Solide(et(relief(gonfle(TORSE, .010), lame((.015, .615, 0), (.72, .69, 0), .032), .013), dessus(.42), .01), B, .0125, [tete_v])
    P['sacoche'] = Solide(union([boite((.262, .395, .055), (.034, .075, .085), .030, (('z', 6),)), ], .01), ((.18, .28, -.08), (.36, .52, .2)), .014, [BASSIN])
    # le gilet ouvert sur la chemise
    gl = gonfle(union([TORSE, boite((0, .50, 0), (.240, .085, .178), .08)], .05), .017); ouvert = lambda p: np.maximum(np.abs(X(p)) - (.040 + .62 * np.maximum(Y(p) - .655, 0)), -Z(p)) * .85
    nuque = lambda p: np.maximum(ell((0, .84, -.1), (.155, .115, .3))(p), Z(p))
    G = lambda f: moins(moins(f, ouvert, .015), nuque, .015)
    P['gilet'] = Solide(et(G(gl), dessus(.435), .02), B, .0175, [bras_v, tete_v]); P['gilet_bas'] = Solide(et(G(gonfle(gl, .008)), lame((0, .452, 0), (0, 1, 0), .030), .015), B, .0145)
    P['pan'] = Solide(et(G(gonfle(gl, .004)), lame((0, .452, 0), (0, 1, 0), .034), .015), B, .0145)      # le bas d'un manteau
    # les bras
    Bb = ((.1, .2, -.2), (.6, .9, .25)); au = lambda k: plan(EP + (CO - EP) * k, AX)
    m1, m0 = cone(EP - AX * .02, CO, .108, .118), cone(EP, CO + V(.012, -.07, .008), .100, .121)
    avant = union([cone(EP, CO, .080, .086), cone(CO, MA, .088, .100), ell(MA + V(.004, -.028, .004), (.100, .105, .104)), cone(MA + V(-.045, .01, .07), MA + V(-.085, -.04, .095), .036, .032)], .035)
    P['bras_d'] = Solide(avant, Bb, .0185, [TORSE]); P['manche_d'] = Solide(et(m1, au(.80), .03), Bb, .0185, [TORSE, tete_v]); P['revers_d'] = Solide(ourlet(m1, au(.80), .021), Bb, .0135)
    P['sous_manche_d'] = Solide(et(m0, lambda p: np.maximum(au(1.22)(p), -au(.79)(p)), .025), Bb, .0185, [m1])
    lg = union([cone(EP - AX * .02, CO, .108, .110), cone(CO, MA + V(0, .035, 0), .110, .118)], .03); fin = plan(MA + V(0, .035, 0), MA - CO)
    P['manche_longue_d'] = Solide(et(lg, fin, .025), Bb, .0185, [TORSE, tete_v]); P['revers_long_d'] = Solide(ourlet(lg, fin, .022), Bb, .0135); P['main_d'] = Solide(et(gonfle(avant, .004), lambda p: -fin(p) - .03, .02), Bb, .0165)
    P['pli_d'] = Solide(ourlet(lg, au(.62), .016), Bb, .0125)
    # les jambes : le haut se cache dans le bassin
    Bj = ((-.05, -.05, -.25), (.32, .5, .35)); x = .122; jb = lambda r0, r1, y: cone((x, .35, 0), (x + .006, y, .0), r0, r1)
    pt = jb(.112, .118, .10); P['pantalon_d'] = Solide(et(pt, dessus(.14), .02), Bj, .02, [BASSIN]); P['ourlet_d'] = Solide(et(gonfle(pt, .008), lame((0, .215, 0), (0, 1, 0), .036), .015), Bj, .0145)
    P['short_d'] = Solide(et(jb(.114, .126, .20), dessus(.262), .03), Bj, .0185, [BASSIN]); P['cuisse_d'] = Solide(jb(.090, .092, .12), Bj, .02, [et(jb(.114, .126, .20), dessus(.262), .03)])
    ch = union([cone((x + .008, .165, -.012), (x + .008, .07, -.005), .119, .122), ell((x + .013, .065, .075), (.122, .092, .165))], .05); sol = lambda p: -Y(p)
    P['chaussure_d'] = Solide(et(ch, lambda p: np.maximum(sol(p), Y(p) - .178), .02), Bj, .0185, [pt]); P['semelle_d'] = Solide(et(gonfle(ch, .009), lambda p: np.maximum(sol(p), Y(p) - .055), .015), Bj, .0145)
    P['botte_haut_d'] = Solide(ourlet(ch, dessous(.172), .019), Bj, .0125)
    # ce que portent Kleeschen et Houseker
    a = np.linspace(0, 1, 30); c0 = V(-.045, 1.585, 0); th = np.pi * (-.02 + 1.75 * a); sp = c0 + np.stack([np.cos(th) * (.092 - .052 * a), np.sin(th) * (.092 - .052 * a), 0 * a], -1)
    P['crosse'] = Fil([np.concatenate([[(.047, y, 0) for y in np.linspace(.03, 1.5, 6)], sp])], .021, 9); P['crosse_noeud'] = Solide(union([ell((.047, 1.44, 0), (.040, .030, .040)), boule((.047, .035, 0), .028)] + [boule(sp[-1], .030)], .005), ((-.12, .0, -.08), (.12, 1.65, .08)), .012)
    P['fagot'] = Fil([[(-.235, .43, .10), (x1, y1, z1)] for x1, y1, z1 in ((-.52, .93, .02), (-.45, .96, .10), (-.40, .92, .16), (-.50, .86, .12))], .0165)
    return P

# ---------- les chapeaux ----------
def chapeaux():
    P = {}; B = ((-.6, 1.2, -.6), (.6, 1.9, .7)); m = CRANE['m']; q = CRANE['f']
    anneau = lambda y, R, e, sz=1.0, dy=None: (lambda p: (np.sqrt((np.sqrt(X(p) ** 2 + (Z(p) / sz) ** 2) * (np.sqrt(X(p) ** 2 + (Z(p) / sz) ** 2) > R) - R * (np.sqrt(X(p) ** 2 + (Z(p) / sz) ** 2) > R)) ** 2 + (Y(p) - y - (dy(p) if dy else 0)) ** 2) - e) * .85)
    def haut(f, b=.03): return et(f, dessus(1.40), b)
    c = et(tour(lambda y: .325 - .06 * (y - 1.4), .95, .95), lambda p: np.maximum(Y(p) - 1.665, 1.40 - Y(p)), .05); ruban = lambda f, y, e: relief(f, lame((0, y, 0), (0, 1, 0), e), .013); ond = lambda p: .012 * np.cos(np.arctan2(X(p), Z(p)) * 2)
    P['canotier'] = {'paille': Solide(union([c, anneau(1.405, .535, .022, .96)], .03), B, .0185, [], reflet(1.60, 1.68)), 'ruban': Solide(ruban(c, 1.485, .045), B, .0145), 'noeud': Solide(union([ell((-.215, 1.485, .265), (.040, .040, .035)), chaine([(-.225, 1.48, .28), (-.265, 1.42, .33)], [.026, .014]), chaine([(-.23, 1.49, .265), (-.315, 1.515, .235)], [.028, .032])], .02), ((-.4, 1.35, .1), (-.1, 1.6, .45)), .0125)}
    d = haut(ell((0, 1.40, -.01), (.335, .295, .325))); P['paille'] = {'paille': Solide(union([d, anneau(1.40, .565, .022, .96, ond)], .04), B, .0185, [], reflet(1.60, 1.70)), 'ruban': Solide(ruban(d, 1.475, .045), B, .0145)}
    d = et(ell((0, 1.335, -.01), (.440, .400, .425)), dessus(1.335), .02); P['casque'] = {'coque': Solide(union([d, anneau(1.340, .435, .020, 1.0, lambda p: 0 * Y(p)), et(ell((0, 1.335, .33), (.32, .024, .235)), lambda p: .2 - Z(p), .02)], .02), B, .0185, [], reflet(1.55, 1.75)), 'arete': Solide(et(relief(gonfle(d, .006), lambda p: np.abs(X(p)) - .062, .016), dessus(1.355), .01), B, .0145)}
    d = et(ell((0, 1.395, -.02), (.400, .285, .385)), dessus(1.39), .03); bd = tour(lambda y: .420, 1, .97); motif = lambda *f: union(list(f), .004)
    seg = lambda a, b, r=.0125: (lambda p: cone((*a, 0), (*b, 0), r, r)(np.stack([X(p), Y(p), 0 * X(p)], -1)))
    devant = lambda f, g: (lambda p: np.maximum(g(p), .05 - Z(p)))
    t = np.linspace(np.pi * 1.12, np.pi * 1.88, 7); A = [(np.cos(u) * .075, 1.545 + np.sin(u) * .075) for u in t]
    ancre = motif(seg((0, 1.585), (0, 1.47)), seg((-.032, 1.567), (.032, 1.567)), *[seg(A[i], A[i + 1]) for i in range(6)])
    P['marin'] = {'coiffe': Solide(d, B, .0185, [], reflet(1.55, 1.70)), 'bande': Solide(et(bd, lame((0, 1.395, 0), (0, 1, 0), .042), .02), B, .0165), 'visiere': Solide(et(ell((0, 1.372, .30), (.300, .026, .235), (('x', 10),)), lambda p: .16 - Z(p), .02), B, .0145), 'motif': Solide(relief(gonfle(d, .004), devant(d, ancre), .013), ((-.15, 1.4, .2), (.15, 1.7, .45)), .0085)}
    H = lambda y: .398 * np.maximum(1 - np.clip((y - 1.36) / .50, 0, 1) ** 1.7, 1e-4) ** .9; mt = lambda p: et(tour(H, .62, .90), dessus(1.36), .02)(p)
    croix = lambda p: np.minimum(np.maximum(np.abs(X(p)) - .022, np.abs(Y(p) - 1.575) - .108), np.maximum(np.abs(X(p)) - .075, np.abs(Y(p) - 1.605) - .022))
    P['mitre'] = {'coiffe': Solide(mt, ((-.45, 1.3, -.4), (.45, 1.9, .4)), .0165, [], reflet(1.65, 1.95)), 'bande': Solide(et(tour(lambda y: .416, 1, .92), lame((0, 1.385, 0), (0, 1, 0), .038), .02), B, .0165), 'croix': Solide(relief(mt, devant(mt, croix), .014), ((-.12, 1.43, .1), (.12, 1.7, .4)), .0095),
        'fanons': Solide(miroir(boite((.085, 1.235, -.375), (.040, .135, .012), .012, (('x', -3), ('z', 4)))), ((-.2, 1.05, -.42), (.2, 1.4, -.31)), .0125), 'bouts': Solide(miroir(boite((.0945, 1.105, -.3815), (.043, .018, .016), .012, (('x', -3), ('z', 4)))), ((-.2, 1.05, -.42), (.2, 1.4, -.31)), .0115)}
    ouv = ell((0, 1.105, .46), (.325, .335, .50)); cg = union([gonfle(CRANE['m'], .095), ell((0, 1.17, -.05), (.497, .455, .405)), ell((0, .93, -.06), (.42, .20, .32)), boucle_lisse([(.02, 1.42, -.04), (.07, 1.60, -.10), (.13, 1.73, -.20)], [.30, .19, .085])], .12)
    P['capuche'] = {'capuche': Solide(moins(et(cg, dessus(.83), .04), ouv, .03), ((-.55, .75, -.55), (.55, 1.9, .5)), .0215, [m]), 'bord': Solide(et(ourlet(cg, ouv, .034), dessus(.82), .02), ((-.55, .75, -.55), (.55, 1.9, .5)), .0165)}
    bl = [ell((np.sin(a) * .25, 1.60, np.cos(a) * .235 - .01), (.165, .135, .16)) for a in np.linspace(0, 2 * np.pi, 8)[:-1]] + [ell((x, 1.715, -.01), (.175, .130, .19)) for x in (-.115, .115)]
    P['toque'] = {'bouffant': Solide(union([ell((0, 1.60, -.01), (.33, .15, .32))] + bl, .035), B, .021), 'bande': Solide(et(tour(lambda y: .385 + .06 * (y - 1.4), 1, .95), lambda p: np.abs(Y(p) - 1.445) - .085, .025), B, .0185), 'lisere': Solide(ourlet(tour(lambda y: .386, 1, .95), dessus(1.365), .018), B, .0125)}
    d = et(ell((0, 1.355, -.01), (.428, .370, .405)), dessus(1.33), .03); P['bonnet'] = {'coiffe': Solide(d, B, .0185, [], reflet(1.5, 1.72)), 'bande': Solide(et(gonfle(ell((0, 1.355, -.01), (.428, .370, .405)), .026), lame((0, 1.355, 0), (0, 1, 0), .062), .04), B, .0185), 'pompon': Solide(boule((0, 1.765, -.01), .098), ((-.15, 1.6, -.15), (.15, 1.9, .15)), .0165, [d], reflet(1.76, 1.86))}
    P['beret'] = {'beret': Solide(union([ell((.02, 1.50, 0), (.470, .115, .435), (('z', -4),)), et(tour(lambda y: .372, 1, .94), lame((0, 1.425, 0), (0, 1, 0), .036), .02)], .03), B, .0185, [], reflet(1.55, 1.62)), 'tige': Solide(chaine([(.02, 1.59, 0), (.03, 1.65, 0), (.045, 1.68, 0)], [.030, .022, .018]), ((-.08, 1.55, -.08), (.12, 1.75, .08)), .0115)}
    c = et(tour(lambda y: .322 + .16 * (y - 1.4), .97, .97), lambda p: np.maximum(1.385 - Y(p), Y(p) - 1.735), .035)
    note = lambda p: np.minimum(motif(seg((.030, 1.56), (.030, 1.665), .0105), seg((.030, 1.665), (.082, 1.64), .0155))(p), ell((.005, 1.555, 0), (.036, .027, 1.), (('z', 20),))(np.stack([X(p), Y(p), 0 * X(p)], -1)))
    P['shako'] = {'coiffe': Solide(c, B, .0185), 'dessus': Solide(et(gonfle(c, .010), dessus(1.722), .012), B, .0145), 'bande': Solide(ruban(c, 1.435, .042), B, .0145), 'visiere': Solide(et(ell((0, 1.385, .27), (.285, .024, .225), (('x', 10),)), lambda p: .16 - Z(p), .02), B, .0145), 'motif': Solide(relief(c, devant(c, note), .015), ((-.1, 1.48, .2), (.15, 1.72, .45)), .0085)}
    return P

MANTEAU = ('main_d', 'manche_longue_d', 'revers_long_d', 'pli_d', 'fagot', 'boucle')
def exporter(nom, pieces): M.ecrire('humain_' + nom, pieces, autres=False)
if __name__ == '__main__':
    os.makedirs(M.ICI, exist_ok=True); veut = sys.argv[1:]; ok = lambda n: not veut or any(n == v or (v.endswith('*') and n.startswith(v[:-1])) for v in veut)
    if any(map(ok, ('corps', 'manteau', 'fin_crosse'))):
        C = corps(); exporter('fin_crosse', {n: C.pop(n) for n in ('crosse', 'crosse_noeud')}); exporter('manteau', {n: C.pop(n) for n in MANTEAU}); exporter('corps', C)
    for q in 'mf':
        if ok('tete_' + q): exporter('tete_' + q, tete(q)); exporter('fin_visage_' + q, figure(q))
    for prefixe, lot in (('barbe_', {n: barbe(n, b) for n, b in barbes().items()}), ('coif_', coiffures()[0]), ('chap_', chapeaux())):
        for n, p in lot.items():
            if ok(prefixe + n): exporter(prefixe + n, p)
