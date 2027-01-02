#!/usr/bin/env python3
"""The Eiffel Tower, for the second district of Paris (villes/eiffel.js), drawn beam by beam from its measures, as jeu-3d-tour/monde.js does it, with fewer beams: an open city must stay light.
Called by fabriquer.py when villes.json says "formes": "eiffel". Nothing is run here. One walks under it: only the four blocks of stone at its feet stop the feet.

What is true: the heights of the three floors and of the top, the width between the feet, the arches (the numbers of jeu-3d-tour/secrets.js, sources.md), the place and the way it is turned (the map, ODbL).
What is ours: the number of crossed beams, their thickness, the exact curve between two floors."""
import math
import numpy as np
from shapely.geometry import Polygon

PLAT = 6
PIED, ENTRE, ETAGES, HAUT = 124.9, 74.24, (57.63, 115.73, 276.13), 330
COURBE = [(0, PIED / 2), (57.63, 33.4), (115.73, 18.6), (155, 12.4), (196, 8.7), (276, 5)]
EPAIS = [(0, (PIED - ENTRE) / 2), (57.63, 15.2), (115.73, 9.9), (190, 9.1), (276, 5)]


def suivre(P, y):      # the same smooth curve as the game: cubic on the logarithms
    i = 0
    while i < len(P) - 2 and y > P[i + 1][0]: i += 1
    a, b = P[i], P[i + 1]; h = b[0] - a[0]; k = min(1, max(0, (y - a[0]) / h)); pente = lambda j: (lambda u, v: (math.log(v[1]) - math.log(u[1])) / (v[0] - u[0]))(P[max(0, j - 1)], P[min(len(P) - 1, j + 1)]); k2, k3 = k * k, k ** 3
    return math.exp((2 * k3 - 3 * k2 + 1) * math.log(a[1]) + (k3 - 2 * k2 + k) * h * pente(i) + (3 * k2 - 2 * k3) * math.log(b[1]) + (k3 - k2) * h * pente(i + 1))


def formes(c):
    tuile, face, sol, empreintes, noms = (c[k] for k in ('tuile', 'face', 'sol', 'empreintes', 'noms')); fait = []

    def tour(E, b, n, pied, parties):
        if fait: return
        fait.append(1); R = np.array(E.minimum_rotated_rectangle.exterior.coords[:3]); ua = (R[1] - R[0]) / np.linalg.norm(R[1] - R[0]); ub = np.array([-ua[1], ua[0]]); o = np.array(E.centroid.coords[0]); ref = float(np.median([sol(*(o + ua * s * 50 + ub * t * 50)) for s in (-1, 1) for t in (-1, 1)]))
        V = lambda x, y, z: np.array((o[0] + ua[0] * x + ub[0] * z, ref + y, o[1] + ua[1] * x + ub[1] * z)); T = tuile(*o)
        large = lambda y: suivre(COURBE, y); epais = lambda y: suivre(EPAIS, y); nb = [0]

        def teinte(y): k = min(1, max(0, (y - ref) / 260)); return tuple(int(a + (b_ - a) * k) for a, b_ in zip((125, 87, 58), (177, 138, 99)))
        def quad(P, dehors, t):
            ids = face(T, [(*p, 0, 0) for p in P], PLAT, t); n_ = np.cross(P[1] - P[0], P[2] - P[0]); J = (0, 1, 2, 0, 2, 3) if n_ @ dehors > 0 else (0, 2, 1, 0, 3, 2); T['i'] += [ids[j] for j in J]
        def barre(p, q, e):
            nb[0] += 1; u = (q - p) / np.linalg.norm(q - p); k = np.cross(u, (0, 1, 0)); k = k / np.linalg.norm(k) if np.linalg.norm(k) > .01 else np.array((ua[0], 0, ua[1])); m = np.cross(u, k); t = teinte((p[1] + q[1]) / 2)
            for x, y in ((k, m), (m, -k), (-k, -m), (-m, k)): quad([p + (x + y) * e / 2, q + (x + y) * e / 2, q + (x - y) * e / 2, p + (x - y) * e / 2], x, t)
        def boite(x, y, z, w, h, d, t):
            C = lambda i, j, k: V(x + i * w / 2, y + j * h / 2, z + k * d / 2); Z = V(x, y, z)
            for P in ([C(-1, 1, -1), C(1, 1, -1), C(1, 1, 1), C(-1, 1, 1)], [C(-1, -1, -1), C(1, -1, -1), C(1, -1, 1), C(-1, -1, 1)], *[[C(s, -1, -1), C(s, -1, 1), C(s, 1, 1), C(s, 1, -1)] for s in (-1, 1)], *[[C(-1, -1, s), C(1, -1, s), C(1, 1, s), C(-1, 1, s)] for s in (-1, 1)]): quad(P, sum(P) / 4 - Z, t)
        def panneau(A, B, C_, D, e): barre(A, C_, e); barre(B, D, e); barre(D, C_, e)

        # the four legs, each a tube of four uprights and crossed beams, up to where they meet
        Y = [3, 17, 30.5, 43, 52, 57.6, 69, 80, 90.5, 100, 108.5, 115.7, 128, 140, 152, 164, 176, 189]
        for sx in (-1, 1):
            for sz in (-1, 1):
                def coins(y): g = large(y); i = max(0, g - epais(y)); return [V(sx * g, y, sz * g), V(sx * i, y, sz * g), V(sx * i, y, sz * i), V(sx * g, y, sz * i)]
                for y, y2 in zip(Y, Y[1:]):
                    a, b_ = coins(y), coins(y2); e = .34 + epais(y) * .022
                    for k in range(4): barre(a[k], b_[k], e * 1.9); panneau(a[k], a[(k + 1) % 4], b_[(k + 1) % 4], b_[k], e)
        y = 189
        while y < 267:      # then one single spire
            h = min(7.5, 268 - y); q = lambda Y_: [V(s * large(Y_), Y_, t * large(Y_)) for s, t in ((-1, -1), (1, -1), (1, 1), (-1, 1))]; a, b_ = q(y), q(y + h)
            for k in range(4): barre(a[k], b_[k], .9); panneau(a[k], a[(k + 1) % 4], b_[(k + 1) % 4], b_[k], .5)
            y += h
        # the four arches and the great beams that cross above them
        for F in (lambda u, y, d: V(u, y, d), lambda u, y, d: V(-u, y, -d), lambda u, y, d: V(d, y, -u), lambda u, y, d: V(-d, y, u)):
            r, N = ENTRE / 2, 18; pt = lambda k, R_: F(math.cos(math.pi * k / N) * R_, 2 + math.sin(math.pi * k / N) * R_, large(2 + math.sin(math.pi * k / N) * R_) - .2)
            for k in range(N): barre(pt(k, r), pt(k + 1, r), .9); barre(pt(k, r + 3.4), pt(k + 1, r + 3.4), .9); barre(pt(k, r), pt(k + 1, r + 3.4), .35); barre(pt(k + 1, r), pt(k, r + 3.4), .35)
            for y0, y1, m in ((43.2, 52.4, 9), (106, 113, 5)):
                a, b_ = large(y0) - .1, large(y1) - .1
                for k in range(m): u, v = -1 + 2 * k / m, -1 + 2 * (k + 1) / m; barre(F(u * a, y0, a), F(v * a, y0, a), .8); panneau(F(u * a, y0, a), F(v * a, y0, a), F(v * b_, y1, b_), F(u * b_, y1, b_), .5)
        # the floors: rings at the first and the second, rooms, the top and its mast
        fer, clair, verre, pierre = (141, 101, 70), (169, 130, 89), (84, 104, 122), (207, 194, 168)
        for y, d, l, h in ((57.1, 35.4, 11, 1.1), (115.2, 20.5, 8, 1.1)):
            for s in (-1, 1): boite(0, y, s * (d - l / 2), d * 2, h, l, fer); boite(s * (d - l / 2), y, 0, l, h, (d - l) * 2, fer); boite(0, y + 1.6, s * d, d * 2, .25, .25, fer); boite(s * d, y + 1.6, 0, .25, .25, d * 2, fer); boite(0, y - 2.2, s * (d + .1), d * 2, 3, .4, clair); boite(s * (d + .1), y - 2.2, 0, .4, 3, d * 2, clair)
        for s in (-1, 1): boite(s * 27, 60.8, 0, 9, 5, 38, verre); boite(s * 27, 63.6, 0, 10.5, .7, 40, clair); boite(s * 13.4, 117.5, 0, 6.4, 3.6, 12, verre); boite(s * 13.4, 119.5, 0, 7.4, .4, 13, clair)
        for y, w, h, t in ((272, 11.5, 8, fer), (276.2, 16.4, 1, fer), (278.6, 12, 3.4, verre), (280.8, 13.6, .8, clair), (283.6, 8, 5, fer), (286.3, 9, .6, clair), (290, 5.6, 7, fer), (294.5, 4, 3, clair), (300, 2, 9, clair), (309.5, 1.5, 11, clair), (322.5, .9, 15, clair)): boite(0, y, 0, w, h, w, t)
        for sx in (-1, 1):
            for sz in (-1, 1):
                k = (PIED - (PIED - ENTRE) / 2) / 2; boite(sx * k, 1, sz * k, 26, 5.6, 26, pierre); e = np.array([[-13, -13], [13, -13], [13, 13], [-13, 13]]) + (sx * k, sz * k); P = Polygon([o + ua * x + ub * z for x, z in e]); empreintes.append(P); noms.setdefault(n, []).append((P, ref, HAUT)); g = P.centroid.coords[0] - o; noms.setdefault('Pilier ' + (('Est' if g[0] > 0 else 'Ouest') if abs(g[0]) > abs(g[1]) else ('Sud' if g[1] > 0 else 'Nord')), []).append((P, ref - .3, 6))
        print('   the tower:', nb[0], 'beams, foot at', round(ref, 1))
    return {'Tour Eiffel': tour}
