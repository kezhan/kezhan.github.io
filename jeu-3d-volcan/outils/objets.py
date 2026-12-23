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


def yeux(f, x, y, z, r=0.035, dx=1.0, dy=0.0, noir=0.62):
    """Deux yeux ronds : le blanc, la pupille tournée vers (dx, dy), et un petit reflet qui les rend vivants."""
    n = math.hypot(dx, dy); dx, dy = dx / n, dy / n
    for s in (-1, 1):
        f.boule((x, s * y, z), r, '#ffffff', seg=10, ann=6)
        k = 1.1 - noir                                   # la pupille dépasse juste du blanc
        f.boule((x + dx * r * k, s * (y + dy * r * k), z + r * 0.06), r * noir, NOIR, seg=9, ann=6)
        f.boule((x + dx * r * 0.96, s * (y + dy * r * 0.96) - r * 0.25, z + r * 0.4), r * 0.22, '#ffffff', seg=5, ann=3)


def tortue():
    """Une tortue de mer : carapace bombée à écailles, plastron clair, quatre palettes, une tête ronde."""
    p = Pate(0.03)
    vert, clair = '#6fae5a', '#a9d67c'
    p.boule((0.0, 0, 0.17), (0.4, 0.33, 0.13), '#3f7a40')                       # la dossière
    p.boule((0.0, 0, 0.26), (0.3, 0.25, 0.11), '#3f7a40')
    p.boule((0.0, 0, 0.1), (0.36, 0.28, 0.07), '#e4d08a')                       # le plastron
    p.boudin([(0.36, 0, 0.17), (0.5, 0, 0.21)], [0.075, 0.07], clair, n=2)      # le cou
    p.boule((0.57, 0, 0.23), (0.115, 0.1, 0.095), clair)                        # la tête
    p.boule((0.66, 0, 0.2), (0.06, 0.07, 0.05), clair)
    for s in (-1, 1):                                                           # palettes avant (longues) et arrière
        p.boudin([(0.24, s * 0.26, 0.12), (0.3, s * 0.44, 0.08), (0.16, s * 0.6, 0.05)], [0.06, 0.055, 0.035], vert, n=3)
        p.boule((0.22, s * 0.5, 0.06), (0.11, 0.1, 0.028), vert, rot=rot_z(s * 0.5))
        p.boudin([(-0.28, s * 0.2, 0.1), (-0.42, s * 0.3, 0.06)], [0.05, 0.035], vert, n=2)
        p.boule((-0.4, s * 0.29, 0.055), (0.09, 0.06, 0.025), vert, rot=rot_z(-s * 0.6))
    p.dur.boule((-0.42, 0, 0.11), (0.075, 0.03, 0.025), clair, seg=7, ann=4)   # la queue
    yeux(p.dur, 0.61, 0.082, 0.285, 0.034, 1, 0.5)

    def peint(q, c, n):
        x, y, z = q
        e = math.hypot(x / 0.4, y / 0.33)
        if z > 0.155 and e < 1.02 and abs(x) < 0.41:                            # les écailles de la dossière
            a = math.atan2(y / 0.33, x / 0.4)
            if e < 0.42:                                                         # la rangée du milieu
                trait = min(abs(((x + 0.9) % 0.17) - 0.085) / 0.085, abs(e - 0.42) / 0.12)
            else:
                trait = min(abs(((a + 9) % (math.tau / 9)) - math.tau / 18) / (math.tau / 18), abs(e - 0.42) / 0.12, abs(e - 0.84) / 0.1 if e < 0.84 else 1)
            base = np.array(rvb('#4d8f47')) * (1.0 + 0.25 * (1 - e)) if e < 0.84 else np.array(rvb('#3a6f3c'))
            return tuple(mel(np.array(rvb('#27522f')), base, float(lisse(0.0, 0.22, trait))))
        if z < 0.155 and e < 1.05 and n[2] < 0.2 and abs(x) < 0.4: return rvb('#e4d08a')
        if c[1] > 0.6 and float(bruit(x * 26, y * 26 + z * 19, 3)) > 0.35: return tuple(np.array(c) * 0.8)   # peau tachetée
        return tuple(c)
    p.objet('tortue', peint=peint, garde=0.9)


def crabe():
    """Un crabe rouge : carapace large et plate, deux grosses pinces, huit pattes pointues, des yeux au bout de tiges."""
    p = Pate(0.026)
    rouge, fonce, clair = '#e2513a', '#c23a2a', '#f7b48c'
    p.boule((0, 0, 0.2), (0.24, 0.36, 0.115), rouge)
    p.boule((0.02, 0, 0.16), (0.2, 0.3, 0.08), clair)
    p.boule((-0.06, 0, 0.25), (0.16, 0.25, 0.07), rouge)
    for s in (-1, 1):
        p.boudin([(0.14, s * 0.3, 0.19), (0.3, s * 0.42, 0.22), (0.4, s * 0.36, 0.26)], [0.055, 0.05, 0.06], fonce, n=3)   # le bras
        p.boule((0.5, s * 0.31, 0.29), (0.15, 0.1, 0.1), '#ee6247', rot=rot_z(-s * 0.35))                                  # la pince
        p.dur.tube([(0.56, s * 0.28, 0.34), (0.66, s * 0.22, 0.37), (0.74, s * 0.17, 0.34)], [0.055, 0.04, 0.006], '#f4795c', seg=7)   # doigt du haut
        p.dur.tube([(0.56, s * 0.31, 0.25), (0.66, s * 0.25, 0.24), (0.73, s * 0.18, 0.27)], [0.045, 0.032, 0.006], '#f79a80', seg=7)   # doigt du bas
        for k in range(4):
            x = 0.1 - 0.1 * k; a = s * (0.25 - 0.22 * k)
            g = (x + 0.02 * math.cos(a), s * 0.45 + 0.012 * k * s, 0.265 - 0.01 * k)
            p.dur.tube([(x, s * 0.27, 0.17), g, (g[0] - 0.03 - 0.03 * k, g[1] + s * 0.11, 0.0)], [0.04, 0.036, 0.01], [fonce, rouge, '#8a2a20'], seg=6)
            p.dur.boule(g, 0.033, rouge, seg=6, ann=4)
        p.dur.tube([(0.2, s * 0.11, 0.27), (0.25, s * 0.12, 0.4)], [0.02, 0.018], rouge, seg=6)
        p.dur.boule((0.26, s * 0.12, 0.435), 0.055, '#ffffff', seg=10, ann=6)
        p.dur.boule((0.297, s * 0.12, 0.44), 0.033, NOIR, seg=8, ann=5)
        p.dur.boule((0.31, s * 0.105, 0.458), 0.011, '#ffffff', seg=5, ann=3)

    def peint(q, c, n):
        x, y, z = q
        if z > 0.24 and abs(y) < 0.3 and float(bruit(x * 22, y * 22, 5)) > 0.45: return tuple(np.array(c) * 1.18)   # carapace granuleuse
        return tuple(c)
    p.objet('crabe', peint=peint, ventre=clair)


def oiseau():
    """Un perroquet bleu et jaune (un ara) : bec crochu, joues blanches, longues plumes de queue."""
    p = Pate(0.026)
    bleu, fonce, jaune = '#2a8fe0', '#1c64b0', '#ffd23f'
    p.boule((0.0, 0, 0.4), (0.17, 0.15, 0.2), bleu, rot=rot_y(-0.35))            # le corps, dressé
    p.boule((0.07, 0, 0.36), (0.12, 0.12, 0.17), jaune, rot=rot_y(-0.35))        # le poitrail jaune
    p.boule((0.1, 0, 0.66), (0.125, 0.12, 0.125), bleu)                          # la tête
    p.boule((0.16, 0, 0.64), (0.07, 0.1, 0.075), '#f6f4ee')                      # les joues blanches
    p.boule((0.04, 0, 0.75), (0.08, 0.07, 0.05), '#35b06a')                      # le front vert
    for s in (-1, 1):
        p.boule((-0.06, s * 0.14, 0.4), (0.15, 0.04, 0.19), fonce, rot=rot_y(-0.55))            # l'aile repliée
        p.boule((-0.17, s * 0.115, 0.25), (0.11, 0.03, 0.07), '#174f96', rot=rot_y(-0.85))   # les grandes plumes
        p.dur.tube([(0.03, s * 0.065, 0.24), (0.04, s * 0.065, 0.02)], [0.026, 0.018], '#5a5a66', seg=6)   # les pattes
        for a in (-0.5, 0, 0.5):
            p.dur.tube([(0.04, s * 0.065, 0.02), (0.04 + 0.085 * math.cos(a), s * 0.065 + 0.085 * math.sin(a), 0.012)], [0.016, 0.008], '#4a4a55', seg=5)
    for k, (dy, col) in enumerate([(0, '#1c64b0'), (-0.04, '#e0483a'), (0.04, '#e0483a')]):    # la queue : trois longues plumes épaisses
        p.dur.boule((-0.29, dy * 1.6, 0.155 + 0.015 * (k == 0)), (0.25 - 0.03 * (k > 0), 0.036, 0.016), col, seg=10, ann=6, rot=rot_y(0.54))
    # le bec crochu : la mandibule du haut, grande et courbe, celle du bas, petite
    p.dur.tube([(0.2, 0, 0.67), (0.28, 0, 0.665), (0.33, 0, 0.62), (0.335, 0, 0.56)], [0.06, 0.052, 0.036, 0.006], '#2c2a30', seg=8)
    p.dur.tube([(0.2, 0, 0.6), (0.26, 0, 0.575), (0.3, 0, 0.56)], [0.036, 0.028, 0.006], '#3a383f', seg=7)
    yeux(p.dur, 0.185, 0.094, 0.69, 0.03, 1, 0.9, noir=0.55)

    def peint(q, c, n):
        x, y, z = q
        if abs(y) > 0.11 and 0.22 < z < 0.5 and x < 0.05:                       # le bord des plumes de l'aile
            if ((z * 1.0 - x * 0.7) * 17) % 1 < 0.16: return tuple(np.array(c) * 0.72)
        return tuple(c)
    p.objet('oiseau', peint=peint)


def chevre():
    """Une chèvre blanche tachée de roux : cornes en arrière, barbiche, oreilles tombantes, sabots noirs."""
    p = Pate(0.028)
    blanc, creme, roux = '#f4efe6', '#e4d8c6', '#b8794a'
    p.boule((0.02, 0, 0.47), (0.3, 0.15, 0.16), blanc)                           # le corps
    p.boule((-0.16, 0, 0.48), (0.17, 0.155, 0.165), blanc)                       # la croupe
    p.boule((0.17, 0, 0.47), (0.15, 0.14, 0.16), blanc)                          # le poitrail
    p.boule((-0.05, 0.02, 0.56), (0.17, 0.13, 0.08), roux)                       # une grande tache sur le dos
    p.boudin([(0.26, 0, 0.55), (0.36, 0, 0.72)], [0.085, 0.07], blanc, n=3)      # le cou
    p.boule((0.41, 0, 0.78), (0.1, 0.085, 0.085), blanc)                         # la tête
    p.boudin([(0.45, 0, 0.76), (0.56, 0, 0.7)], [0.065, 0.045], [blanc, '#eac4b2'], n=3)   # le museau
    p.boule((0.38, 0, 0.84), (0.06, 0.07, 0.03), roux)                           # le toupet
    for s in (-1, 1):
        for x, ar in ((0.19, 0), (-0.2, 1)):
            haut = (x, s * 0.085, 0.4); genou = (x + (0.02 if ar else 0.0), s * 0.09, 0.2); pied = (x + (-0.02 if ar else 0.01), s * 0.09, 0.04)
            p.boudin([haut, genou, pied], [0.06 if ar else 0.05, 0.034, 0.028], [blanc, blanc, creme], n=3)
            p.dur.tube([(pied[0], pied[1], 0.055), (pied[0] + 0.012, pied[1], 0.0)], [0.03, 0.036], '#3f3632', seg=7)
        p.boule((0.35, s * 0.13, 0.765), (0.045, 0.1, 0.028), '#e8cdb6', rot=rot_x(s * 0.55))          # l'oreille
        pts = [(0.39, s * 0.04, 0.85), (0.35, s * 0.065, 0.95), (0.27, s * 0.085, 1.0), (0.2, s * 0.09, 0.98)]
        p.dur.tube(pts, [0.03, 0.025, 0.017, 0.005], ['#9a8468', '#8a7458', '#7a664c', '#6a583f'], seg=6)   # la corne
    p.dur.boule((0.5, 0, 0.635), (0.026, 0.024, 0.075), creme, seg=7, ann=5, rot=rot_y(0.2))   # la barbiche
    p.boudin([(-0.32, 0, 0.56), (-0.4, 0, 0.64)], [0.035, 0.02], blanc, n=2)     # la petite queue dressée
    yeux(p.dur, 0.455, 0.078, 0.815, 0.026, 1, 0.7)
    p.dur.boule((0.585, 0, 0.705), (0.02, 0.032, 0.02), '#6b4a44', seg=7, ann=4)   # le nez
    p.objet('chevre', ventre=creme)


def lezard():
    """Un lézard vert (un gecko) : gros yeux, bandes sombres, doigts écartés, longue queue qui ondule."""
    p = Pate(0.024)
    vert, fonce, ventre = '#58b868', '#2f8a4c', '#eee79a'
    axe = [(0.3 - 0.075 * i, 0.05 * math.sin(i * 0.9 + 0.6), 0.115) for i in range(8)]
    p.boudin(axe, [0.085, 0.1, 0.105, 0.1, 0.09, 0.075, 0.06, 0.05], vert, n=2)                        # le corps
    queue = [(-0.225 - 0.07 * i, 0.05 * math.sin((i + 7) * 0.9 + 0.6) + 0.012 * i * i * 0.3, 0.1 - 0.008 * i) for i in range(8)]
    p.boudin(queue, [0.05, 0.045, 0.04, 0.034, 0.028, 0.022, 0.016, 0.008], vert, n=2)
    p.boule((0.42, 0.02, 0.14), (0.12, 0.1, 0.07), vert)                         # la tête, large et plate
    p.boule((0.5, 0.02, 0.125), (0.07, 0.075, 0.05), vert)
    for s in (-1, 1):
        p.boule((0.41, 0.02 + s * 0.075, 0.185), 0.045, vert)                    # les arcades des yeux
        for x, av in ((0.2, 1), (-0.13, 0)):
            y0 = 0.05 * math.sin((0.3 - x) / 0.075 * 0.9 + 0.6)
            coude = (x + (0.05 if av else -0.04), y0 + s * 0.19, 0.11); main = (x + (0.1 if av else 0.02), y0 + s * 0.27, 0.02)
            p.boudin([(x, y0 + s * 0.07, 0.1), coude, main], [0.04, 0.03, 0.024], vert, n=3)
            for a in (-0.7, -0.2, 0.3, 0.8):                                     # les doigts à ventouses
                d = (main[0] + 0.075 * math.cos(a) * (1 if av else 0.8), main[1] + s * 0.075 * math.sin(a + 0.9), 0.008)
                p.dur.tube([main, d], [0.012, 0.01], '#4aa35e', seg=5)
                p.dur.boule(d, (0.019, 0.019, 0.008), '#8fd88a', seg=6, ann=3)
    yeux(p.dur, 0.45, 0.085, 0.195, 0.04, 1, 0.8, noir=0.6)
    for s in (-1, 1): p.dur.boule((0.565, 0.02 + s * 0.022, 0.14), 0.006, NOIR, seg=4, ann=3)

    def peint(q, c, n):
        x, y, z = q
        if n[2] > 0.25 and -0.75 < x < 0.33:
            if ((x + 2) * 9.5) % 1 < 0.3: return tuple(mel(np.array(c), np.array(rvb(fonce)), 0.8))   # les bandes du dos
            if float(bruit(x * 75, y * 75, 2)) > 0.62: return rvb('#f6c04a')                             # petits points dorés
        return tuple(c)
    p.objet('lezard', peint=peint, ventre=ventre, garde=0.8)


def bateau():
    """Une barque en bois à voile : coque bordée à clins, plat-bord, bancs, mât, voile gonflée, fanion."""
    f = Formes()
    n, m = 22, 16; L = 1.3

    def coupe_coque(t, a, ep=0.0):
        """Point de la coque : t le long (0 = poupe, 1 = proue), a de 0 (bâbord en haut) à pi (tribord en haut)."""
        x = -L + 2 * L * t
        larg = 0.56 * (math.sin(math.pi * min(1.0, t * 0.78 + 0.2)) ** 0.55) * (1 - 0.9 * max(0.0, t - 0.72) / 0.28) ** 0.8 + 0.012
        haut = 0.36 + 0.26 * max(0.0, t - 0.55) ** 2 / 0.2 + 0.06 * max(0.0, 0.2 - t) / 0.2      # la proue et la poupe relevées
        fond = -0.24 * (1 - 0.7 * max(0.0, t - 0.6) / 0.4)
        y = -math.cos(a) * (larg - ep); z = haut - (math.sin(a) ** 0.62) * (haut - fond - ep)
        return x + (0.18 * max(0.0, t - 0.85) / 0.15 if t > 0.85 else 0), y, z, haut
    for ep, int_ in ((0.0, False), (0.045, True)):                                # l'extérieur puis l'intérieur
        S = []; C = []; F = []
        for i in range(n + 1):
            for j in range(m + 1):
                x, y, z, haut = coupe_coque(i / n, math.pi * j / m, ep)
                S.append((x, y, z if not int_ else max(z, -0.1)))
                rang = min(j, m - j)                                              # les bordés : une planche sur deux plus claire
                col = np.array(rvb('#b06c3c' if (rang // 1) % 2 else '#99592e')) * (1.0 if z > -0.02 else 0.85)
                if rang == 0 and not int_: col = np.array(rvb('#f6efe0'))         # le liston blanc
                if rang == 1 and not int_: col = np.array(rvb('#3f7fb8'))         # et une bande bleue
                if int_: col = np.array(rvb('#c79a63')) * (0.82 + 0.3 * min(1.0, max(0.0, z + 0.1) / 0.4))
                S[-1] = tuple(S[-1]); C.append(tuple(col))
        for i in range(n):
            for j in range(m):
                a = i * (m + 1) + j; q = (a, a + m + 1, a + m + 2, a + 1)
                F.append(q[::-1] if int_ else q)
        f._ajoute(S, F, C)
    for i in range(n):                                                             # le plat-bord, qui ferme l'épaisseur
        for j in (0, m):
            a = coupe_coque(i / n, math.pi * j / m); b = coupe_coque((i + 1) / n, math.pi * j / m)
            a2 = coupe_coque(i / n, math.pi * j / m, 0.045); b2 = coupe_coque((i + 1) / n, math.pi * j / m, 0.045)
            f.plaque([a[:3], b[:3], (b2[0], b2[1], b[2]), (a2[0], a2[1], a[2])], '#7a4a26')
    # le tableau arrière, le plancher, deux bancs
    tb = [coupe_coque(0, math.pi * j / m)[:3] for j in range(m + 1)]
    f.plaque(tb, '#8a5229')
    f.plaque([(-1.24, -0.3, -0.07), (0.3, -0.36, -0.07), (0.85, -0.14, -0.02), (0.85, 0.14, -0.02), (0.3, 0.36, -0.07), (-1.24, 0.3, -0.07)], '#d2a66c')
    for x in (-0.75, 0.25):
        w = 0.5
        f.plaque([(x - 0.11, -w, 0.2), (x + 0.11, -w, 0.2), (x + 0.11, w, 0.2), (x - 0.11, w, 0.2)], '#b98a55')
        f.plaque([(x + 0.11, -w, 0.2), (x + 0.11, w, 0.2), (x + 0.11, w, 0.15), (x + 0.11, -w, 0.15)], '#8f6638')
    # le mât, la bôme, la voile gonflée (une surface courbe), le fanion
    mx = 0.5
    f.tube([(mx, 0, -0.08), (mx, 0, 2.15)], [0.05, 0.03], '#7a5230', seg=8)
    f.tube([(mx, 0, 0.5), (-0.95, 0.1, 0.56)], [0.03, 0.022], '#7a5230', seg=6)
    S = []; C = []; F = []; nu, nv = 8, 10
    for i in range(nv + 1):
        v = i / nv; z = 0.6 + 1.42 * v
        for j in range(nu + 1):
            u = j / nu; long = 1.4 * (1 - v) ** 0.9
            x = mx - 0.04 - long * u; ventre = 0.2 * math.sin(math.pi * u) * math.sin(math.pi * min(1.0, v * 1.1 + 0.08))
            S.append((x, 0.1 * u * (1 - v) + ventre, z))
            C.append(tuple(np.array(rvb('#fff8ea')) * (0.9 + 0.1 * math.sin(math.pi * u)) if int(v * 5) % 2 == 0 or True else rvb('#ffffff')))
            if abs(v - 0.34) < 0.045 or abs(v - 0.62) < 0.035: C[-1] = rvb('#f08a4c')         # deux bandes orange
    for i in range(nv):
        for j in range(nu):
            a = i * (nu + 1) + j; F.append((a, a + 1, a + nu + 2, a + nu + 1))
    f._ajoute(S, F, C)
    f.plaque([(mx, 0.0, 2.0), (mx - 0.36, 0.03, 2.07), (mx, 0.0, 2.14)], '#e8483a')
    f.tube([(1.3, 0, 0.56), (mx, 0, 2.05)], [0.008, 0.008], '#5a4636', seg=4, bout=False)     # l'étai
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
        nx, ny = 28, 22; y0, y1 = -1.7, 1.7; bas = -1.3
        S = []; C = []; F = []
        def haut(x, y): return 0.07 * float(fbm(x * 0.7, y * 0.7, 3, graine)) + 0.015 * float(bruit(x * 5, y * 5, graine + 3))
        pre = np.array(rvb(vert)); sombre = np.array(rvb('#4f9a45')); paille = np.array(rvb('#c9c873')); terre = np.array(rvb('#b08a5a'))
        for i in range(nx + 1):
            for j in range(ny + 1):
                x = x0 + (x1 - x0) * i / nx; y = y0 + (y1 - y0) * j / ny
                S.append((x, y, haut(x, y)))
                # des prés, des coins d'herbe plus sombre, des champs clairs, un chemin de terre qui serpente
                c = mel(pre, sombre, lisse(0.5, 0.75, float(fbm(x * 0.9 + 7, y * 0.9, 3, graine + 5))))
                c = mel(c, paille, 0.55 * lisse(0.6, 0.8, float(fbm(x * 0.6 - 4, y * 1.3, 2, graine + 9))))
                chemin = abs(y - 0.35 * math.sin(x * 1.3 + graine) - 0.1 * math.sin(x * 3.1))
                c = mel(c, terre, 0.85 * (1 - lisse(0.05, 0.11, chemin)))
                C.append(tuple(c * (1 + 0.07 * float(bruit(x * 6, y * 6, graine)))))
        for i in range(nx):
            for j in range(ny):
                a = i * (ny + 1) + j; F.append((a, a + ny + 1, a + ny + 2, a + 1))
        # les quatre côtés : de la terre, puis des strates de roche qui ondulent un peu
        bord = [(x0 + (x1 - x0) * i / nx, y0) for i in range(nx + 1)] + [(x1, y0 + (y1 - y0) * j / ny) for j in range(1, ny + 1)] + \
               [(x1 - (x1 - x0) * i / nx, y1) for i in range(1, nx + 1)] + [(x0, y1 - (y1 - y0) * j / ny) for j in range(1, ny)]
        niveaux = [(0.0, '#5a8f3c'), (-0.035, '#5a8f3c'), (-0.04, '#6b4a33'), (-0.13, '#6b4a33'), (-0.14, '#a8845c'), (-0.3, '#9a7654'), (-0.31, '#b08f68'), (-0.42, '#a38260'),
                   (-0.43, '#8a6748'), (-0.6, '#7d5f47'), (-0.61, '#6f5a52'), (-0.78, '#6a5650'), (-0.79, '#7a6660'), (-0.9, '#6c5a56'), (-0.91, '#4f4343'), (-1.1, '#4a4042'), (bas, '#3f3638')]
        n0 = len(S); nb = len(bord)
        for k, (z, col) in enumerate(niveaux):
            for (x, y) in bord:
                onde = 0.0 if k < 2 or k == len(niveaux) - 1 else 0.035 * float(bruit((x + y) * 1.1, z * 3.0, graine + 20)) + 0.012 * math.sin((x - y) * 4 + z * 20)
                grain = 1 + 0.08 * float(bruit((x + y) * 9, z * 30, graine + 30))
                S.append((x, y, haut(x, y) + z if k < 3 else z + onde)); C.append(tuple(np.minimum(1.0, np.array(rvb(col)) * grain * (1.0 if k < 2 else 1.45))))
        for k in range(len(niveaux) - 1):
            for i in range(nb):
                a = n0 + k * nb + i; b = n0 + k * nb + (i + 1) % nb
                F.append((a, b, b + nb, a + nb))
        objet(nom, S, F, np.array(C))
    bloc('plaque_g', -4.0, 0.0, '#7dbb52', 1)
    bloc('plaque_d', 0.0, 4.0, '#8fc45a', 2)
    # une maison : murs clairs, toit de tuiles qui déborde, porte, fenêtres, cheminée
    f = Formes()
    f.tube([(0, 0, 0), (0, 0, 0.32)], [0.3, 0.3], '#f6e7c8', seg=4)
    f.tube([(0, 0, 0.3), (0, 0, 0.36), (0, 0, 0.62)], [0.41, 0.38, 0.02], '#d9533a', seg=4, bout=False)
    f.tube([(0.12, 0.08, 0.4), (0.12, 0.08, 0.62)], [0.045, 0.045], '#b9a08a', seg=4)
    # les murs sont à 45° des axes (les coins du tube sont sur les axes) : porte et fenêtres se posent dans ce repère
    def pan(face, u0, u1, z0, z1, col):
        a = math.pi / 4 + face * math.pi / 2; n = (math.cos(a), math.sin(a)); t = (-n[1], n[0]); k = 0.3 * math.cos(math.pi / 4) + 0.004
        f.plaque([(n[0] * k + t[0] * u, n[1] * k + t[1] * u, z) for (u, z) in ((u0, z0), (u1, z0), (u1, z1), (u0, z1))], col)
    pan(0, -0.05, 0.05, 0.0, 0.2, '#7a5230')
    for face, us in ((0, (-0.17, -0.09)), (0, (0.09, 0.17)), (1, (-0.06, 0.06)), (3, (-0.06, 0.06)), (2, (-0.14, -0.04)), (2, (0.04, 0.14))):
        pan(face, us[0], us[1], 0.12, 0.23, '#8fd0f0')
    f.objet('maison', doux=False)
    # un arbre : tronc et trois étages de feuillage
    f = Formes()
    f.tube([(0, 0, 0), (0, 0, 0.3)], [0.055, 0.035], '#6f5238', seg=6, bout=False)
    for i in range(3):
        f.boule((0.02 * (i - 1), 0.015 * i, 0.36 + 0.13 * i), ((0.27 - 0.055 * i), (0.27 - 0.055 * i), 0.19), ['#2f8a3c', '#3c9a44', '#4bab4c'][i], seg=10, ann=6, dessous='#226a31')
    f.objet('arbre')
    # la chaîne de montagnes qui se soulève quand deux plaques se rapprochent : crêtes, ravines, neige au sommet
    S = []; C = []; F = []; nx, ny = 22, 40
    roc = np.array(rvb('#7c6a58')); roc2 = np.array(rvb('#5f5148')); herbe = np.array(rvb('#6fae4c')); neige = np.array(rvb('#ffffff'))
    def hm(x, y):
        profil = max(0.0, 1 - (x / 0.9) ** 2) ** 0.8
        crete = 0.72 + 0.5 * float(bruit(y * 1.6, 3.0, 8)) + 0.16 * float(bruit(y * 4.3, 1.0, 11))
        ravine = 1 - 0.3 * abs(float(bruit(x * 5 + 2, y * 5, 9))) - 0.12 * abs(float(bruit(x * 11, y * 11, 12)))
        return profil * crete * ravine
    for i in range(nx + 1):
        for j in range(ny + 1):
            x = -0.9 + 1.8 * i / nx; y = -1.7 + 3.4 * j / ny
            h = hm(x, y); pente = abs(hm(x + 0.05, y) - hm(x - 0.05, y)) / 0.1
            c = mel(herbe, roc, lisse(0.08, 0.3, h)); c = mel(c, roc2, 0.6 * lisse(0.9, 1.6, pente))
            c = mel(c, neige, lisse(0.68, 0.8, h + 0.05 * float(bruit(x * 8, y * 8, 4))) * (1 - 0.5 * lisse(1.3, 2.0, pente)))
            S.append((x, y, h)); C.append(tuple(c))
    for i in range(nx):
        for j in range(ny):
            a = i * (ny + 1) + j; F.append((a, a + ny + 1, a + ny + 2, a + 1))
    objet('montagne', S, F, np.array(C))


if __name__ == '__main__':
    import sys
    quoi = sys.argv[1:] or ['animaux', 'roches', 'plaques']      # python3 objets.py plaques : ne refait que ce fichier
    if 'animaux' in quoi: vide(); tortue(); crabe(); oiseau(); chevre(); lezard(); bateau(); exporte('animaux')
    if 'roches' in quoi: vide(); roches(); exporte('roches')
    if 'plaques' in quoi: vide(); plaques(); exporte('plaques')
