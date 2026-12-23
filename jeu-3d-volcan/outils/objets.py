"""Les animaux de l'île, le bateau, les trois roches et les plaques.
    python3 outils/objets.py   ->  modeles/animaux.glb, modeles/roches.glb, modeles/plaques.glb
Chaque animal regarde vers +x, posé sur z = 0, long d'environ 1 (le jeu choisit la taille).
"""
import math
import os
import random
import sys

import numpy as np
import bpy
import bmesh

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from atelier import *  # noqa

NOIR = '#1d1b1f'


def yeux(f, x, y, z, r=0.035):
    for s in (-1, 1):
        f.boule((x, s * y, z), r, '#ffffff', seg=7, ann=4)
        f.boule((x + r * 0.55, s * y * 1.03, z + r * 0.1), r * 0.6, NOIR, seg=6, ann=4)


def tortue():
    f = Formes()
    f.boule((0, 0, 0.2), (0.4, 0.33, 0.2), '#4f8f45', seg=14, ann=8, dessous='#d9c27a')
    for a in range(6):
        t = math.tau * a / 6
        f.boule((0.2 * math.cos(t), 0.17 * math.sin(t), 0.32), (0.11, 0.1, 0.06), '#3d7438', seg=7, ann=4)
    f.boule((0, 0, 0.37), (0.12, 0.11, 0.05), '#3d7438', seg=7, ann=4)
    f.boule((0.46, 0, 0.2), (0.14, 0.11, 0.11), '#9bcf62', seg=10, ann=6)
    yeux(f, 0.54, 0.075, 0.25)
    for sx, sy in ((0.24, 1), (0.24, -1), (-0.24, 1), (-0.24, -1)):
        f.boule((sx, sy * 0.33, 0.07), (0.17 if sx > 0 else 0.12, 0.09, 0.04), '#9bcf62', seg=8, ann=4, rot=rot_z(sy * (0.6 if sx > 0 else -0.6)))
    f.boule((-0.42, 0, 0.1), (0.08, 0.035, 0.03), '#9bcf62', seg=6, ann=4)
    f.objet('tortue')


def crabe():
    f = Formes()
    f.boule((0, 0, 0.2), (0.26, 0.36, 0.14), '#e4543a', seg=14, ann=7, dessous='#f3a37c')
    for s in (-1, 1):
        f.tube([(0.2, s * 0.12, 0.28), (0.24, s * 0.13, 0.42)], [0.02, 0.02], '#e4543a', seg=5)
        f.boule((0.24, s * 0.13, 0.45), 0.05, '#ffffff', seg=8, ann=5)
        f.boule((0.275, s * 0.13, 0.455), 0.028, NOIR, seg=6, ann=4)
        f.tube([(0.12, s * 0.33, 0.2), (0.3, s * 0.48, 0.24)], [0.045, 0.04], '#d2452f', seg=6)
        f.boule((0.4, s * 0.5, 0.27), (0.14, 0.09, 0.08), '#f0684a', seg=9, ann=5, rot=rot_z(-s * 0.5))
        f.boule((0.47, s * 0.42, 0.33), (0.08, 0.035, 0.03), '#f0684a', seg=6, ann=4, rot=rot_z(-s * 0.9))
        for k in range(3):
            x = 0.08 - 0.13 * k
            f.tube([(x, s * 0.3, 0.17), (x - 0.03, s * 0.5, 0.2), (x - 0.06, s * 0.6, 0.0)], [0.03, 0.025, 0.012], '#d2452f', seg=5)
    f.objet('crabe')


def oiseau():
    f = Formes()
    f.boule((0, 0, 0.36), (0.17, 0.16, 0.22), '#2f8fd6', seg=12, ann=8, dessous='#ffd95a', rot=rot_y(-0.25))
    f.boule((0.08, 0, 0.62), 0.13, '#2f8fd6', seg=12, ann=7)
    f.tube([(0.17, 0, 0.62), (0.3, 0, 0.58)], [0.055, 0.004], '#f59a23', seg=7, bout=False)
    yeux(f, 0.15, 0.085, 0.67, 0.032)
    for s in (-1, 1):
        f.boule((-0.03, s * 0.16, 0.37), (0.13, 0.035, 0.17), '#1f6fb4', seg=8, ann=5, rot=rot_y(-0.5))
        f.tube([(0.02, s * 0.06, 0.18), (0.03, s * 0.06, 0.02)], [0.018, 0.014], '#f59a23', seg=5)
        f.boule((0.06, s * 0.06, 0.012), (0.06, 0.035, 0.012), '#f59a23', seg=6, ann=3)
    f.boule((-0.2, 0, 0.2), (0.14, 0.06, 0.03), '#1f6fb4', seg=7, ann=4, rot=rot_y(0.6))
    f.boule((0.03, 0, 0.76), (0.03, 0.02, 0.06), '#ffd95a', seg=6, ann=4, rot=rot_y(-0.5))
    f.objet('oiseau')


def chevre():
    f = Formes()
    f.boule((0, 0, 0.42), (0.3, 0.17, 0.17), '#f3eee4', seg=12, ann=7, dessous='#d9cfbf')
    f.tube([(0.22, 0, 0.5), (0.34, 0, 0.66)], [0.09, 0.075], '#f3eee4', seg=8)
    f.boule((0.4, 0, 0.7), (0.13, 0.085, 0.09), '#f3eee4', seg=10, ann=6, rot=rot_y(0.35))
    f.boule((0.5, 0, 0.66), (0.045, 0.05, 0.04), '#e8b9a4', seg=7, ann=4)
    yeux(f, 0.44, 0.075, 0.74, 0.026)
    for s in (-1, 1):
        f.tube([(0.36, s * 0.045, 0.78), (0.3, s * 0.07, 0.9), (0.22, s * 0.08, 0.92)], [0.028, 0.02, 0.006], '#8a7458', seg=5, bout=False)
        f.boule((0.33, s * 0.12, 0.74), (0.03, 0.07, 0.025), '#e8d9c4', seg=6, ann=4)
        for x in (0.2, -0.2):
            f.tube([(x, s * 0.09, 0.36), (x, s * 0.09, 0.05)], [0.045, 0.03], '#f3eee4', seg=6)
            f.tube([(x, s * 0.09, 0.05), (x, s * 0.09, 0.0)], [0.034, 0.034], '#4a3f38', seg=6)
    f.tube([(0.46, 0, 0.62), (0.47, 0, 0.5)], [0.03, 0.004], '#d9cfbf', seg=5, bout=False)
    f.boule((-0.31, 0, 0.5), (0.06, 0.03, 0.03), '#f3eee4', seg=6, ann=4, rot=rot_y(0.7))
    f.objet('chevre')


def lezard():
    f = Formes()
    f.boule((0, 0, 0.12), (0.27, 0.1, 0.085), '#57b56a', seg=12, ann=6, dessous='#e6e08a')
    f.boule((0.31, 0, 0.15), (0.12, 0.085, 0.07), '#57b56a', seg=10, ann=6, dessous='#e6e08a')
    yeux(f, 0.34, 0.07, 0.2, 0.03)
    pts = [(-0.2 - 0.09 * i, 0.07 * math.sin(i * 0.8), 0.1 - 0.012 * i) for i in range(7)]
    f.tube(pts, [0.07 - 0.0105 * i for i in range(7)], '#4aa35e', seg=7)
    for i in range(6):
        f.boule((0.2 - 0.09 * i, 0, 0.21 - 0.004 * i), (0.035, 0.012, 0.035), '#f08a3c', seg=5, ann=3)
    for s in (-1, 1):
        for x in (0.16, -0.14):
            f.tube([(x, s * 0.07, 0.1), (x + 0.03, s * 0.2, 0.09), (x + 0.07, s * 0.24, 0.0)], [0.03, 0.024, 0.015], '#4aa35e', seg=5)
            f.boule((x + 0.09, s * 0.24, 0.012), (0.05, 0.035, 0.012), '#4aa35e', seg=6, ann=3)
    f.objet('lezard')


def bateau():
    f = Formes()
    S = []; C = []; F = []; n = 14; m = 7
    for i in range(n + 1):
        t = i / n; x = -1.25 + 2.5 * t
        larg = 0.52 * math.sin(math.pi * min(1, t * 1.15 + 0.1)) ** 0.6 * (1 - 0.75 * max(0, t - 0.7) / 0.3)
        haut = 0.34 + 0.16 * max(0, t - 0.6) / 0.4
        for j in range(m + 1):
            a = math.pi * j / m
            y = -math.cos(a) * larg; z = haut - math.sin(a) ** 0.7 * (haut + 0.22)
            S.append((x, y, z)); C.append(rvb('#b5723d') if z > 0.18 else rvb('#8f5327'))
    for i in range(n):
        for j in range(m):
            a = i * (m + 1) + j; F.append((a, a + m + 1, a + m + 2, a + 1))
    f._ajoute(S, F, C)
    f.plaque([(-1.2, -0.4, 0.2), (0.9, -0.44, 0.2), (1.15, 0, 0.2), (0.9, 0.44, 0.2), (-1.2, 0.4, 0.2)], '#e3bf85')
    f.tube([(-0.95, 0, 0.2), (-0.95, 0, 1.75)], [0.045, 0.03], '#7a5230', seg=6)
    f.plaque([(-0.9, 0, 0.55), (-0.2, 0, 0.6), (-0.9, 0, 1.7)], '#fff6e6')
    f.plaque([(-0.95, 0.0, 1.6), (-1.25, 0.0, 1.68), (-0.95, 0.0, 1.76)], '#e8483a')
    f.objet('bateau')


def roche(nom, forme, couleur, doux=True):
    """Une pierre : une boule déformée ; forme(x, y, z, direction) rend le rayon et la couleur."""
    bm = bmesh.new()
    bmesh.ops.create_icosphere(bm, subdivisions=4 if doux else 2, radius=1.0)
    S = []; C = []
    for v in bm.verts:
        d = np.array(v.co) / v.co.length
        r, c = forme(d)
        S.append(tuple(d * r * np.array([1.0, 0.8, 0.68]))); C.append(c)
    F = [[v.index for v in fa.verts] for fa in bm.faces]
    bm.free()
    objet(nom, S, F, np.array(C), doux=doux)


def roches():
    def b3(d, f, g):
        return float(bruit(d[0] * f + d[2] * 1.7, d[1] * f - d[2] * 0.9, g))
    def basalte(d):
        r = 0.5 + 0.07 * b3(d, 1.6, 1) + 0.03 * b3(d, 4, 2)
        r = min(r, 0.5 + 0.2 * abs(d[0]) * 0 + 0.05)                 # des méplats : une roche dense, compacte
        trou = b3(d, 9, 3) > 0.55
        c = np.array(rvb('#45484d')) * (1 + 0.12 * b3(d, 5, 4))
        return (r - (0.012 if trou else 0), tuple(c * (0.6 if trou else 1)))
    def ponce(d):
        n = b3(d, 7, 6); n2 = b3(d, 14, 8)
        trou = max(0.0, n - 0.15) * 0.12 + max(0.0, n2 - 0.3) * 0.06
        r = 0.5 + 0.05 * b3(d, 1.3, 5) - trou
        c = np.array(rvb('#d9d2c2')) * (1 - 5.5 * trou) * (1 + 0.05 * b3(d, 3, 9))
        return (r, tuple(np.clip(c, 0, 1)))
    random.seed(4)
    pics = [np.array([random.gauss(0, 1) for _ in range(3)]) for _ in range(9)]
    pics = [p / np.linalg.norm(p) for p in pics]
    def obsidienne(d):
        r = 0.36 + 0.2 * max(float(np.dot(d, p)) for p in pics) ** 3
        return (r, rvb('#17151c'))
    roche('basalte', basalte, None)
    roche('ponce', ponce, None)
    roche('obsidienne', obsidienne, None, doux=False)


def plaques():
    def bloc(nom, x0, x1, vert, graine):
        nx, ny = 16, 10; y0, y1 = -1.7, 1.7; bas = -1.3
        S = []; C = []; F = []
        def haut(x, y): return 0.05 * float(fbm(x * 0.8, y * 0.8, 3, graine))
        for i in range(nx + 1):
            for j in range(ny + 1):
                x = x0 + (x1 - x0) * i / nx; y = y0 + (y1 - y0) * j / ny
                S.append((x, y, haut(x, y)))
                C.append(tuple(np.array(rvb(vert)) * (1 + 0.1 * float(bruit(x * 2, y * 2, graine)))))
        for i in range(nx):
            for j in range(ny):
                a = i * (ny + 1) + j; F.append((a, a + ny + 1, a + ny + 2, a + 1))
        # les quatre côtés, en strates
        bord = [(x0 + (x1 - x0) * i / nx, y0) for i in range(nx + 1)] + [(x1, y0 + (y1 - y0) * j / ny) for j in range(1, ny + 1)] + \
               [(x1 - (x1 - x0) * i / nx, y1) for i in range(1, nx + 1)] + [(x0, y1 - (y1 - y0) * j / ny) for j in range(1, ny)]
        niveaux = [(0.0, '#6b4a33'), (-0.12, '#6b4a33'), (-0.13, '#9a7654'), (-0.5, '#8a6748'), (-0.51, '#6f5a52'), (-0.9, '#62504b'), (-0.91, '#4f4343'), (bas, '#453b3d')]
        n0 = len(S); nb = len(bord)
        for k, (z, col) in enumerate(niveaux):
            for (x, y) in bord:
                S.append((x, y, haut(x, y) + z if k == 0 else z)); C.append(rvb(col))
        for k in range(len(niveaux) - 1):
            for i in range(nb):
                a = n0 + k * nb + i; b = n0 + k * nb + (i + 1) % nb
                F.append((a, b, b + nb, a + nb))
        objet(nom, S, F, np.array(C))
    bloc('plaque_g', -4.0, 0.0, '#7dbb52', 1)
    bloc('plaque_d', 0.0, 4.0, '#8fc45a', 2)
    f = Formes()
    f.tube([(0, 0, 0), (0, 0, 0.34)], [0.3, 0.3], '#f6e7c8', seg=4)
    f.tube([(0, 0, 0.34), (0, 0, 0.6)], [0.36, 0.02], '#d9533a', seg=4, bout=False)
    f.plaque([(0.215, -0.05, 0.0), (0.215, 0.05, 0.0), (0.215, 0.05, 0.2), (0.215, -0.05, 0.2)], '#7a5230')
    f.objet('maison', doux=False)
    f = Formes()
    f.tube([(0, 0, 0), (0, 0, 0.3)], [0.05, 0.035], '#6f5238', seg=5, bout=False)
    for i in range(3):
        f.boule((0, 0, 0.36 + 0.13 * i), ((0.26 - 0.05 * i), (0.26 - 0.05 * i), 0.2), ['#2f8a3c', '#3c9a44', '#4bab4c'][i], seg=8, ann=5, dessous='#226a31')
    f.objet('arbre')
    # la chaîne de montagnes qui se soulève quand deux plaques se rapprochent
    S = []; C = []; F = []; nx, ny = 14, 22
    for i in range(nx + 1):
        for j in range(ny + 1):
            x = -0.9 + 1.8 * i / nx; y = -1.7 + 3.4 * j / ny
            h = max(0.0, 1 - (x / 0.9) ** 2) * (0.75 + 0.45 * float(bruit(y * 1.6, 3.0, 8)) + 0.25 * float(bruit(x * 4, y * 4, 9)))
            S.append((x, y, h)); C.append(tuple(mel(np.array(rvb('#7c6a58')), np.array(rvb('#ffffff')), lisse(0.75, 0.95, h))))
    for i in range(nx):
        for j in range(ny):
            a = i * (ny + 1) + j; F.append((a, a + ny + 1, a + ny + 2, a + 1))
    objet('montagne', S, F, np.array(C))


if __name__ == '__main__':
    vide(); tortue(); crabe(); oiseau(); chevre(); lezard(); bateau(); exporte('animaux')
    vide(); roches(); exporte('roches')
    vide(); plaques(); exporte('plaques')
