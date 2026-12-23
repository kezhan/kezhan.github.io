"""L'île volcanique : relief, mer, socle, coupe peinte (chambre magmatique, cheminée), coulées, végétation.
    python3 outils/ile.py   ->  modeles/ile.glb
Le plan de coupe est le plan y = 0 de Blender (z = 0 dans le jeu) ; la moitié y < 0 est celle qu'on enlève.
"""
import math
import os
import random
import sys

import numpy as np
from PIL import Image, ImageFilter

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from atelier import *  # noqa

R = 10.0          # rayon du socle
FOND = -6.0       # dessous du socle
RC = 0.72         # rayon du cratère
CH = (0.0, -3.7, 3.1, 1.2)   # chambre magmatique dans le plan de coupe : centre x, centre z, demi-axes
COULEES = [-50, -140, 65, 125]   # directions des coulées (degrés) ; les deux premières sont devant


def rayon_ile(a):
    return 6.0 + 0.7 * np.sin(2 * a + 0.6) + 0.45 * np.sin(3 * a + 2.1) + 0.3 * np.sin(5 * a + 1.0)


def hauteur(x, y):
    x = np.asarray(x, float); y = np.asarray(y, float)
    r = np.hypot(x, y); a = np.arctan2(y, x)
    t = r / rayon_ile(a)
    base = 0.45 * lisse(1.08, 0.72, t)
    fond = -1.7 * lisse(0.97, 1.5, t)
    cone = 4.3 * np.maximum(0, 1 - r / 4.6) ** 1.75
    rav = 0.17 * np.sin(a * 13 + 2.2 * bruit(x * 0.5, y * 0.5, 3)) * lisse(0.7, 1.7, r) * lisse(4.4, 2.6, r)
    rav = rav + 0.07 * np.sin(a * 29 + 3.0 * bruit(x * 0.9, y * 0.9, 6)) * lisse(0.8, 1.5, r) * lisse(3.4, 2.0, r)     # des ravines plus fines, vers le haut
    rav = rav + 0.05 * fbm(x * 1.7, y * 1.7, 3, 21) * lisse(0.75, 1.3, r) * lisse(4.6, 3.0, r)                      # la roche n'est jamais lisse
    bord = 4.3 * (1 - RC / 4.6) ** 1.75
    creux = bord - 0.72 * (1 - np.minimum(r / RC, 1) ** 2)
    k = lisse(RC * 0.8, RC * 1.25, r)
    c = creux * (1 - k) + (cone + rav) * k
    relief = 0.2 * fbm(x * 0.45, y * 0.45, 3, 5) * lisse(1.15, 0.8, t) * lisse(0.8, 2.0, r)
    # une petite colline (un ancien cône) et un cap rocheux, pour que l'île ait un visage de chaque côté
    colline = 0.55 * np.exp(-((x + 3.9) ** 2 + (y - 2.6) ** 2) / 0.9)
    cap = 0.5 * np.exp(-((x - 4.6) ** 2 + (y - 3.9) ** 2) / 0.5) * lisse(1.2, 0.9, t)
    return base + fond + c + relief + colline + cap


def cheminee_x(z, haut):
    t = np.clip((np.asarray(z, float) + 2.75) / (haut + 2.75), 0, 1)
    return 0.15 * np.sin(t * math.tau)


def chemin_coulee(k, n=40):
    """Points (x, y) d'une coulée, du bord du cratère jusqu'au rivage (et un peu dans l'eau)."""
    a0 = math.radians(COULEES[k]); pts = []
    r1 = float(rayon_ile(a0)) + 0.25
    for i in range(n):
        r = 0.55 + (r1 - 0.55) * i / (n - 1)
        a = a0 + 0.10 * math.sin(r * 1.3 + k * 2.1) * float(lisse(0.8, 2.5, r))
        pts.append((r * math.cos(a), r * math.sin(a), r))
    return pts


def couleur_terrain(x, y, h):
    r = np.hypot(x, y)
    n = fbm(x * 0.9, y * 0.9, 3, 11)
    sable = np.array(rvb('#efd9a0')); fondc = np.array(rvb('#b9b08a')); herbe = np.array(rvb('#74b84c'))
    foret = np.array(rvb('#3f9140')); roche = np.array(rvb('#6f5b4e')); sombre = np.array(rvb('#3a3232')); rouge = np.array(rvb('#8a3f2a'))
    c = mel(fondc, sable, lisse(-0.9, -0.05, h))
    c = mel(c, herbe, lisse(0.16, 0.34, h + 0.05 * n))
    c = mel(c, foret, lisse(0.2, 0.9, h + 0.5 * n) * 0.75)
    c = mel(c, roche, lisse(1.2, 1.9, h + 0.35 * n))
    c = mel(c, sombre, lisse(2.3, 3.0, h + 0.2 * n))
    c = mel(c, rouge, lisse(3.25, 3.6, h) * 0.8)
    c = mel(c, np.array(rvb('#2a2223')), lisse(RC * 0.95, RC * 0.5, r))
    # anciennes coulées refroidies : des langues sombres
    a = np.arctan2(y, x)
    for k, deg in enumerate(COULEES):
        a0 = math.radians(deg)
        am = a0 + 0.10 * np.sin(r * 1.3 + k * 2.1) * lisse(0.8, 2.5, r)
        d = np.abs(np.angle(np.exp(1j * (a - am)))) * r
        w = 0.20 + 0.07 * r
        c = mel(c, np.array(rvb('#3b3536')), lisse(w * 1.25, w * 0.7, d) * lisse(0.4, 0.9, r) * lisse(-0.25, 0.1, h) * 0.9)
    # les pentes raides restent en roche nue ; le sable est plus sombre là où la vague le mouille
    e = 0.12
    pente = np.hypot(hauteur(x + e, y) - hauteur(x - e, y), hauteur(x, y + e) - hauteur(x, y - e)) / (2 * e)
    c = mel(c, roche * 0.95, lisse(0.55, 1.0, pente) * lisse(0.3, 0.7, h) * lisse(2.4, 1.6, h) * 0.75)
    c = mel(c, np.array(rvb('#cdb27a')), lisse(0.1, 0.0, h) * lisse(-0.25, -0.02, h) * 0.8)
    c = mel(c, np.array(rvb('#8fd9d2')), lisse(-0.15, -0.6, h) * lisse(-1.3, -0.7, h) * (0.35 + 0.3 * lisse(0.0, 0.4, fbm(x * 1.4, y * 1.4, 2, 31))))   # les hauts-fonds clairs
    # l'ombre des creux et la lumière des crêtes, peintes : le relief se lit même sans ombres portées
    moy = 0
    for k in range(8):
        ang = math.tau * k / 8
        moy = moy + hauteur(x + 0.3 * np.cos(ang), y + 0.3 * np.sin(ang))
    creux = np.clip((h - moy / 8) * 2.6, -0.3, 0.22) * lisse(0.25, 0.9, h)
    grain = 0.05 * fbm(x * 5.0, y * 5.0, 2, 41) * lisse(0.9, 1.8, h)
    return np.clip(c * (1 + 0.07 * n[..., None]) * (1 + creux + grain)[..., None], 0, 1)


def terrain():
    nr, na = 76, 144
    S = [(0, 0, float(hauteur(0, 0)))]; F = []
    rs = R * (np.arange(1, nr + 1) / nr) ** 1.3
    for r in rs:
        for j in range(na):
            a = math.tau * j / na
            S.append((r * math.cos(a), r * math.sin(a), 0))
    S = np.array(S)
    S[:, 2] = hauteur(S[:, 0], S[:, 1])
    for j in range(na):
        F.append((0, 1 + j, 1 + (j + 1) % na))
    for i in range(nr - 1):
        for j in range(na):
            a = 1 + i * na + j; b = 1 + i * na + (j + 1) % na
            F.append((a, a + na, b + na, b))
    objet('terrain', S, F, couleur_terrain(S[:, 0], S[:, 1], S[:, 2]), mat='sol')


def palette(idx, couleurs):
    cs = np.array([rvb(c) for c in couleurs])
    return cs[np.mod(idx, len(cs)).astype(int)]


def peins_coupe():
    """L'image de la coupe : x de -R à R, z de FOND à 4."""
    W, H = 2048, 1024
    x = np.linspace(-R, R, W)[None, :].repeat(H, 0)
    z = np.linspace(4.0, FOND, H)[:, None].repeat(W, 1)
    top = hauteur(x, np.zeros_like(x))
    d = np.maximum(top - z, 0)
    ondule = lisse(9.6, 8.0, np.abs(x))
    s = z + ondule * (0.28 * np.sin(x * 0.5 + 1) + 0.16 * fbm(x * 0.5, z * 1.5, 3, 2))
    prof = palette(np.floor(s / 0.5), ['#806553', '#6f5647', '#8e7058', '#674c40', '#99795f', '#755b4b'])
    s2 = d + 0.06 * fbm(x * 1.6, z * 1.6, 3, 4)
    cone = palette(np.floor(s2 / 0.21), ['#4f4441', '#7f6a5c', '#423937', '#917a67'])
    c = mel(prof, cone, lisse(-1.0, 0.2, z))
    c = mel(c, np.array(rvb('#dcc88f')), (top < 0.02) * lisse(0.22, 0.12, d))          # sédiments du fond marin
    c = mel(c, np.array(rvb('#4f8a3a')), (top > 0.2) * (top < 2.0) * lisse(0.09, 0.05, d))  # la terre et l'herbe
    c = mel(c, np.array(rvb('#3a3030')), lisse(-4.2, -6.0, z) * 0.35)
    grain = fbm(x * 9, z * 9, 2, 9)
    c = c * (1 + 0.06 * grain[..., None])
    # la chaleur autour du magma
    cx, cz, rx, rz = CH
    th = np.arctan2((z - cz) / rz, (x - cx) / rx)
    e = np.hypot((x - cx) / rx, (z - cz) / rz) / (1 + 0.06 * np.sin(3 * th) + 0.04 * np.sin(5 * th + 1))
    dch = (e - 1) * rz
    haut0 = float(hauteur(0, 0))
    larg = 0.16 + 0.18 * lisse(-2.2, -2.75, z)
    dco = np.abs(x - cheminee_x(z, haut0)) - larg
    dco = np.where((z > -2.9) & (z < top), dco, 9)
    # un filon : une petite cheminée secondaire qui part vers le flanc
    ax, az, bx, bz = 1.6, -2.75, 2.75, 0.95
    t = np.clip(((x - ax) * (bx - ax) + (z - az) * (bz - az)) / ((bx - ax) ** 2 + (bz - az) ** 2), 0, 1)
    dfi = np.hypot(x - (ax + t * (bx - ax)), z - (az + t * (bz - az))) - 0.05
    dist = np.minimum(np.minimum(dch, dco), dfi + 0.25)
    c = mel(c, np.array(rvb('#d8522a')), np.exp(-np.maximum(dist, 0) / 0.42) * 0.72)
    c = mel(c, np.array(rvb('#ff8f24')), lisse(0.02, -0.02, dch))
    c = mel(c, np.array(rvb('#5a2418')), lisse(0.02, -0.02, dco))            # la cheminée vide : le jeu y fait monter le magma
    c = mel(c, np.array(rvb('#f07a22')), lisse(0.02, -0.02, dfi))
    c = np.clip(c, 0, 1)
    im = Image.fromarray((c * 255).astype(np.uint8), 'RGB').filter(ImageFilter.GaussianBlur(0.7))
    chemin = os.path.join(TMP, 'coupe.png'); im.save(chemin)
    return chemin, haut0


def coupe():
    image, haut0 = peins_coupe()
    n = 240
    xs = np.linspace(-R, R, n)
    hs = hauteur(xs, np.zeros(n))
    S = []; UV = []; F = []
    for i in range(n):
        S.append((xs[i], 0, hs[i])); S.append((xs[i], 0, FOND))
        u = (xs[i] + R) / (2 * R)
        UV.append((u, (hs[i] - FOND) / (4 - FOND))); UV.append((u, 0.002))
    for i in range(n - 1):
        a = 2 * i; F.append((a, a + 1, a + 3, a + 2))
    objet('coupe', S, F, uv=UV, mat='coupe', image=image)
    # la mer vue en coupe
    S = []; F = []
    for i in range(n):
        S.append((xs[i], -0.015, 0.0)); S.append((xs[i], -0.015, min(hs[i], 0.0)))
    for i in range(n - 1):
        if hs[i] < 0 or hs[i + 1] < 0:
            a = 2 * i; F.append((a, a + 1, a + 3, a + 2))
    objet('mer_coupe', S, F, np.tile(rvb('#2f8fd0'), (len(S), 1)), mat='eau')
    # le magma : la chambre, la cheminée (v = 0 en bas, 1 en haut), le lac du cratère
    cx, cz, rx, rz = CH
    S = [(cx, -0.03, cz)]; UV = [(0.5, 0.5)]; F = []; m = 72
    for j in range(m):
        th = math.tau * j / m
        k = 1 + 0.06 * math.sin(3 * th) + 0.04 * math.sin(5 * th + 1)
        S.append((cx + rx * k * math.cos(th), -0.03, cz + rz * k * math.sin(th)))
        UV.append((0.5 + 0.5 * math.cos(th), 0.5 + 0.5 * math.sin(th)))
    for j in range(m):
        F.append((0, 1 + (j + 1) % m, 1 + j))
    objet('chambre', S, F, uv=UV, mat='magma')
    S = []; UV = []; F = []; m = 48
    for i in range(m + 1):
        t = i / m; z = -2.85 + (haut0 + 0.03 + 2.85) * t
        w = 0.16 + 0.18 * float(lisse(-2.2, -2.75, z)); xc = float(cheminee_x(z, haut0))
        S.append((xc - w, -0.035, z)); S.append((xc + w, -0.035, z)); UV.append((0, t)); UV.append((1, t))
    for i in range(m):
        a = 2 * i; F.append((a, a + 2, a + 3, a + 1))
    objet('cheminee', S, F, uv=UV, mat='magma')
    S = [(0, 0, haut0 + 0.1)]; UV = [(0.5, 0.5)]; F = []; m = 32
    for j in range(m):
        th = math.tau * j / m
        S.append((0.6 * math.cos(th), 0.6 * math.sin(th), haut0 + 0.1)); UV.append((0.5 + 0.5 * math.cos(th), 0.5 + 0.5 * math.sin(th)))
    for j in range(m):
        F.append((0, 1 + j, 1 + (j + 1) % m))
    objet('lac', S, F, uv=UV, mat='magma')
    repere('p_cratere', (0, 0, haut0 + 0.75))


def socle_et_mer():
    na = 96; nz = 2
    S = []; UV = []; F = []
    for j in range(na + 1):
        a = math.tau * j / na; x = R * math.cos(a); y = R * math.sin(a); h = float(hauteur(x, y))
        u = 0.998
        S.append((x, y, h)); UV.append((u, (h - FOND) / (4 - FOND)))
        S.append((x, y, FOND)); UV.append((u, 0.002))
    for j in range(na):
        a = 2 * j; F.append((a, a + 1, a + 3, a + 2))
    objet('socle', S, F, uv=UV, mat='coupe')
    S = []; F = []
    for j in range(na + 1):
        a = math.tau * j / na; x = R * math.cos(a); y = R * math.sin(a); h = float(hauteur(x, y))
        S.append((x, y, 0.0)); S.append((x, y, h))
    for j in range(na):
        a = 2 * j; F.append((a, a + 1, a + 3, a + 2))
    objet('mer_bord', S, F, np.tile(rvb('#2f8fd0'), (len(S), 1)), mat='eau')
    S = [(0, 0, 0)]; F = []; C = [rvb('#3aa6dc') + (0.0,)]
    anneaux = [3.5, 4.4] + [4.7 + 0.17 * i for i in range(21)] + [8.4, 9.1, R]
    for r in anneaux:
        for j in range(na):
            a = math.tau * j / na; x = r * math.cos(a); y = r * math.sin(a)
            S.append((x, y, 0.0))
            prof = max(0.0, -float(hauteur(x, y)))
            col = mel(np.array(rvb('#6fe0e0')), np.array(rvb('#1f7fd0')), lisse(0.0, 1.3, prof))
            C.append(tuple(col) + (min(1.0, prof / 2.0),))     # 4e valeur : profondeur / 2 m (0 = le rivage)
    for j in range(na):
        F.append((0, 1 + j, 1 + (j + 1) % na))
    for i in range(len(anneaux) - 1):
        for j in range(na):
            a = 1 + i * na + j; b = 1 + i * na + (j + 1) % na
            F.append((a, a + na, b + na, b))
    objet('mer', S, F, np.array(C), mat='eau')


def coulees():
    for k in range(len(COULEES)):
        pts = chemin_coulee(k)
        S = []; UV = []; F = []
        lon = [0.0]
        for i in range(1, len(pts)):
            lon.append(lon[-1] + math.hypot(pts[i][0] - pts[i - 1][0], pts[i][1] - pts[i - 1][1]))
        for i, (x, y, r) in enumerate(pts):
            a = pts[min(i + 1, len(pts) - 1)]; b = pts[max(i - 1, 0)]
            dx, dy = a[0] - b[0], a[1] - b[1]; n = math.hypot(dx, dy); nx, ny = -dy / n, dx / n
            w = 0.13 + 0.055 * r
            for j, (e, lev) in enumerate([(-1, 0.0), (-0.5, 0.07), (0, 0.1), (0.5, 0.07), (1, 0.0)]):
                px, py = x + nx * w * e, y + ny * w * e
                S.append((px, py, max(float(hauteur(px, py)), -0.02) + lev + 0.015)); UV.append((j / 4, lon[i] / lon[-1]))
        for i in range(len(pts) - 1):
            for j in range(4):
                a = i * 5 + j; F.append((a, a + 1, a + 6, a + 5))
        objet('coulee%d' % (k + 1), S, F, uv=UV, mat='magma')
        # la terre neuve : un éventail de lave refroidie posé sur la mer, au bout de la coulée
        x0, y0, r0 = pts[-1]; a0 = math.atan2(y0, x0)
        cx, cy = (r0 + 0.25) * math.cos(a0), (r0 + 0.25) * math.sin(a0)
        S = [(0, 0, 0.26)]; C = [rvb('#3a3434')]; F = []; m = 22
        for i, rr in enumerate([0.45, 0.85, 1.15]):
            for j in range(m):
                th = math.tau * j / m
                kk = 1 + 0.16 * math.sin(3 * th + k) + 0.1 * math.sin(7 * th + 2 * k)
                zz = [0.2, 0.09, -0.25][i] + 0.03 * math.sin(5 * th + i)
                S.append((rr * kk * math.cos(th) * 1.1, rr * kk * math.sin(th), zz))
                C.append(rvb(['#403a39', '#2f2b2c', '#262324'][i]))
        for j in range(m):
            F.append((0, 1 + j, 1 + (j + 1) % m))
        for i in range(2):
            for j in range(m):
                a = 1 + i * m + j; b = 1 + i * m + (j + 1) % m
                F.append((a, a + m, b + m, b))
        ob = objet('delta%d' % (k + 1), S, F, np.array(C), mat='sol')
        ob.location = (cx, cy, 0); ob.rotation_euler = (0, 0, a0)


def vegetation():
    random.seed(7)
    f = Formes()
    VERTS = ['#2f8a3c', '#3c9a44', '#4bab4c', '#5bb552', '#2a7d45', '#6fbf4f']

    def palmier(x, y, h, t):
        """Un cocotier : tronc courbé et annelé, une couronne de palmes retombantes pliées en V, des noix."""
        a0 = random.uniform(0, math.tau); courbe = random.uniform(0.12, 0.3) * t
        haut = 0.95 * t; n = 6
        pts = [(x + math.cos(a0) * courbe * (i / n) ** 2, y + math.sin(a0) * courbe * (i / n) ** 2, h - 0.06 + haut * i / n) for i in range(n + 1)]
        f.tube(pts, [0.06 * t * (1 - 0.45 * i / n) * (1.12 if i % 2 else 1.0) for i in range(n + 1)], ['#8f6f48' if i % 2 else '#7c5d3b' for i in range(n + 1)], seg=6, bout=False)
        sx, sy, sz = pts[-1]
        for j in range(3):
            aj = math.tau * j / 3 + a0
            f.boule((sx + 0.05 * t * math.cos(aj), sy + 0.05 * t * math.sin(aj), sz - 0.04 * t), 0.04 * t, '#6a4a2a', seg=5, ann=3)
        nb = 7
        for j in range(nb):
            a = math.tau * j / nb + random.uniform(-0.25, 0.25)
            ca, sa = math.cos(a), math.sin(a); L = random.uniform(0.5, 0.68) * t; w = 0.11 * t
            leve = random.uniform(0.12, 0.3) * t
            us = (0.0, 0.35, 0.72, 1.0)
            axe = [(sx + ca * L * u, sy + sa * L * u, sz + leve * math.sin(u * 2.2) - 0.42 * t * u * u) for u in us]
            larg = [0.25, 1.0, 0.8, 0.05]
            col = ['#3f9c41', '#4fae4a', '#5cba50', '#48a546'][j % 4]; col2 = '#2f8338'
            for i in range(3):
                p0, p1 = axe[i], axe[i + 1]
                for cote in (-1, 1):                                    # deux pans, pliés en V le long de la nervure
                    q0 = (p0[0] - sa * w * larg[i] * cote, p0[1] + ca * w * larg[i] * cote, p0[2] - 0.045 * t * larg[i])
                    q1 = (p1[0] - sa * w * larg[i + 1] * cote, p1[1] + ca * w * larg[i + 1] * cote, p1[2] - 0.045 * t * larg[i + 1])
                    f.plaque([p0, p1, q1, q0] if cote > 0 else [p0, q0, q1, p1], col if cote > 0 else col2)

    def arbre(x, y, h, t):
        """Un arbre de la forêt : tronc, puis un houppier fait de plusieurs touffes inégales, plus claires en haut."""
        ht = random.uniform(0.28, 0.42) * t
        f.tube([(x, y, h - 0.06), (x + 0.02 * t, y, h + ht * 0.6), (x, y, h + ht)], [0.055 * t, 0.045 * t, 0.035 * t], '#6b4d33', seg=5, bout=False)
        k = random.randrange(len(VERTS) - 2)
        nb = random.choice((4, 5, 5))
        for i in range(nb):
            if i == 0: dx, dy, dz, r = 0, 0, 0.1, 0.25
            else:
                a = math.tau * i / (nb - 1) + random.uniform(-0.4, 0.4); d = random.uniform(0.13, 0.2)
                dx, dy, dz, r = d * math.cos(a), d * math.sin(a), random.uniform(-0.08, 0.04), random.uniform(0.15, 0.2)
            f.boule((x + dx * t, y + dy * t, h + ht + (0.12 + dz) * t), (r * t, r * t, r * 0.82 * t), VERTS[k + (0 if i == 0 else 1 + i % 2)], seg=6, ann=4, dessous='#1f5f2e',
                    rot=rot_z(random.uniform(0, 3)))

    def buisson(x, y, h, t):
        for i in range(random.choice((2, 3))):
            f.boule((x + random.uniform(-0.12, 0.12) * t, y + random.uniform(-0.12, 0.12) * t, h + 0.07 * t), (0.15 * t, 0.15 * t, 0.11 * t), VERTS[2 + i], seg=6, ann=4, dessous='#226a31')
        if random.random() < 0.35:                                        # quelques fleurs
            for i in range(3):
                f.boule((x + random.uniform(-0.15, 0.15) * t, y + random.uniform(-0.15, 0.15) * t, h + 0.17 * t), 0.03 * t, random.choice(('#ff6fa0', '#ffd23f', '#ffffff')), seg=5, ann=3)

    def rocher(x, y, h, t):
        for i in range(random.choice((1, 2))):
            f.boule((x + 0.14 * t * i, y + 0.05 * t * i, h + 0.04), (0.17 * t / (1 + i * 0.5), 0.13 * t / (1 + i * 0.5), 0.12 * t / (1 + i * 0.5)), random.choice(('#5a5152', '#4b4444', '#6a5f5a')), seg=6, ann=4, dessous='#2f2a2b',
                    rot=rot_z(random.uniform(0, 3)) @ rot_x(random.uniform(-0.3, 0.3)))
    libre = []
    essais = 0
    while len(libre) < 128 and essais < 20000:
        essais += 1
        a = random.uniform(0, math.tau); r = random.uniform(1.7, 6.9)
        x, y = r * math.cos(a), r * math.sin(a); h = float(hauteur(x, y))
        if abs(y) < 0.4 or h < 0.16 or h > 2.2: continue
        if any(abs((math.degrees(a) - d + 180) % 360 - 180) * r / 57.3 < 0.5 + 0.07 * r for d in COULEES): continue
        if any(math.hypot(x - q[0], y - q[1]) < (0.3 if h > 0.5 else 0.42) for q in libre): continue
        if h > 1.0 and random.random() < (h - 1.0) * 0.75: continue          # la forêt s'éclaircit en montant
        libre.append((x, y, h))
    for x, y, h in libre:
        t = random.uniform(0.85, 1.3)
        if h < 0.42: (palmier if random.random() < 0.8 else buisson)(x, y, h, t * 1.15)
        elif h < 1.25: (arbre if random.random() < 0.72 else buisson if random.random() < 0.7 else rocher)(x, y, h, t)
        elif h < 1.7: (buisson if random.random() < 0.5 else rocher)(x, y, h, t)
        else: rocher(x, y, h, t * 1.3)
    for i in range(14):                                                   # des blocs noirs sur la plage et dans l'eau, au pied des coulées
        a = math.radians(COULEES[i % 4]) + random.uniform(-0.35, 0.35); r = float(rayon_ile(a)) + random.uniform(-0.5, 0.35)
        x, y = r * math.cos(a), r * math.sin(a)
        if abs(y) < 0.4: continue
        rocher(x, y, max(float(hauteur(x, y)), -0.05), random.uniform(0.8, 1.5))
    f.objet('vegetation', mat='sol')
    # où poser les animaux et le bateau
    noms = ['tortue', 'crabe', 'oiseau', 'chevre', 'lezard']
    for nom, (deg, rr) in zip(noms, [(-20, -0.55), (150, -0.5), (80, 3.1), (-120, 3.0), (30, 4.2)]):
        a = math.radians(deg); r = rr if rr > 0 else float(rayon_ile(a)) + rr
        x, y = r * math.cos(a), r * math.sin(a)
        repere('p_' + nom, (x, y, float(hauteur(x, y))), a + math.pi if rr > 0 else a)
    a = math.radians(-78)
    repere('p_bateau', (8.0 * math.cos(a), 8.0 * math.sin(a), 0), 0.3)


if __name__ == '__main__':
    vide()
    terrain(); coupe(); socle_et_mer(); coulees(); vegetation()
    exporte('ile', uv=True)
