#!/usr/bin/env python3
"""The famous buildings of Shanghai, drawn one by one: the generic builder only knows boxes, and the skyline is what this city is known by.
Called by fabriquer.py when villes.json says "formes": "tours". Nothing is run here.

What is true (the map, ODbL, and sources.md « Curiopolis : Shanghai »): the place and the outline of each building, the heights written by the mappers
(the tower of the Oriental Pearl piece by piece: its three columns, its three slanted legs, its balls and their heights ; 632 m, 492 m, 420.5 m for the three towers).
What is ours, a drawing and never a fact to tell: the exact curve of each tower, the number of steps of the Jin Mao tower, the size of the clock, the dome and the pyramid on the Bund."""
import math
import numpy as np
from shapely.geometry import Polygon

HAUSS, VERRE, MUR, PLAT = 1, 2, 3, 6      # MUR: the stone of the Bund
BETON, ROSE, PIERRE, VERT = (226, 222, 214), (206, 96, 128), (208, 200, 184), (86, 140, 116)

from shapely.geometry import Point


def formes(c):
    tuile, face, tri, bloc, sol, empreintes, noms = (c[k] for k in ('tuile', 'face', 'tri', 'bloc', 'sol', 'empreintes', 'noms'))

    def pose(T, P, I, style, t, centre):      # P: rows x y z u v ; I: triangles ; each face looks away from centre(middle of the face)
        ids = face(T, P, style, t)
        for a, b, d in I:
            n = np.cross(np.subtract(P[b][:3], P[a][:3]), np.subtract(P[d][:3], P[a][:3])); m = (np.array(P[a][:3]) + P[b][:3] + P[d][:3]) / 3
            if not n.any(): continue
            T['i'] += [ids[a], ids[b], ids[d]] if n @ (m - centre(m)) > 0 else [ids[a], ids[d], ids[b]]

    def loft(T, rings, style, t, pied, axe, toit=(188, 184, 176), bas=None):      # rings of the same number of points (x, y, z), from the bottom up ; walls, ledges, and a lid
        n = len(rings[0]); P = []; I = []
        for r in rings:
            u = 0
            for i in range(n + 1):
                p = r[i % n]
                if i: u += math.dist((p[0], p[2]), (r[i - 1][0], r[i - 1][2])) / 2.7
                P.append((p[0], p[1], p[2], u, p[1] - pied))
        for k in range(len(rings) - 1):
            for i in range(n): a = k * (n + 1) + i; I += [(a, a + 1, a + n + 2), (a, a + n + 2, a + n + 1)]
        pose(T, P, I, style, t, lambda m: np.array((axe[0], m[1] - 3, axe[1])))
        for r, sens in ((rings[-1], -1), (bas and rings[0], 1)):
            if not r: continue
            try: J = [tuple(x) for x in tri([(p[0], p[2]) for p in r])]
            except Exception: continue
            pose(T, [(p[0], p[1], p[2], 0, 0) for p in r], J, PLAT, toit, lambda m: np.array((m[0], m[1] + sens * 5, m[2])))

    def boule(T, x, y, z, r, t, n=14, m=9):
        P = [(x + r * math.sin(math.pi * j / m) * math.cos(2 * math.pi * i / n), y + r * math.cos(math.pi * j / m), z + r * math.sin(math.pi * j / m) * math.sin(2 * math.pi * i / n), 0, 0) for j in range(m + 1) for i in range(n)]
        I = [q for j in range(m) for i in range(n) for q in ((j * n + i, j * n + (i + 1) % n, (j + 1) * n + (i + 1) % n), (j * n + i, (j + 1) * n + (i + 1) % n, (j + 1) * n + i))]
        pose(T, P, I, PLAT, t, lambda _: np.array((x, y, z)))

    def rond(x, z, r, y, n=12, a0=0): return [(x + r * math.cos(a0 + 2 * math.pi * i / n), y, z + r * math.sin(a0 + 2 * math.pi * i / n)) for i in range(n)]
    def carre(x, z, d, y, a0=0): return rond(x, z, d * math.sqrt(2) / 2, y, 4, a0 + math.pi / 4)
    def noter(n, E, pied, haut): empreintes.append(E); noms.setdefault(n, []).append((E, pied, haut))

    def perle(E, b, n, pied, parts):      # the Oriental Pearl: three columns, three slanted legs, two large balls, small ones between, a last one near the top, the mast
        x, z = E.centroid.x, E.centroid.y; T = tuile(x, z); bloc(E, b, 0, 9, PLAT, PLAT, BETON, BETON, pied, 0, 0)
        for dx, dz in ((9.1, -1.1), (-3.4, 9.0), (-5.5, -6.8)): loft(T, [rond(x + dx, z + dz, 4.7, pied), rond(x + dx, z + dz, 4.7, pied + 275)], PLAT, BETON, pied, (x + dx, z + dz))
        for dx, dz in ((36.8, 41.2), (-54.3, 8.3), (20.6, -50.3)):      # the legs: from the ground, far out, up to the lower ball
            d = math.hypot(dx, dz); ux, uz = dx / d, dz / d; loft(T, [rond(x + dx, z + dz, 3.3, pied), rond(x + ux * 7, z + uz * 7, 3.3, pied + 88)], PLAT, BETON, pied, (x + dx / 2, z + dz / 2)); boule(T, x + dx, pied + 4, z + dz, 5.5, ROSE, 10, 6)
        boule(T, x, pied + 96.4, z, 24.5, ROSE, 20, 12); boule(T, x, pied + 275, z, 22.1, ROSE, 20, 12); boule(T, x, pied + 347.7, z, 7.3, ROSE, 12, 8)
        for y in (145, 167.4, 189.9, 212.3, 234.8): boule(T, x, pied + y, z, 7, ROSE, 12, 7)
        loft(T, [rond(x, z, 4.7, pied + 275), rond(x, z, 4.2, pied + 341)], PLAT, BETON, pied, (x, z)); loft(T, [rond(x, z, 2.6, pied + 354), rond(x, z, 2.2, pied + 406), rond(x, z, 1.2, pied + 406), rond(x, z, .5, pied + 468)], PLAT, (236, 232, 226), pied, (x, z))
        noter(n, E, pied, 468)

    def centre(E, b, n, pied, parts):      # the Shanghai Tower: a rounded triangle that turns as it rises and gets thinner ; its top is cut on the slant
        bloc(E, b, 0, 34, VERRE, PLAT, (176, 204, 220), (188, 184, 176), pied, 0, 0); tops = [Polygon(p.exterior).centroid for p, q in parts if (q.get('h') or 0) > 300 and p.area > 1500]
        x, z = (np.mean([p.x for p in tops]), np.mean([p.y for p in tops])) if tops else (E.centroid.x, E.centroid.y); T = tuile(x, z); H = b.get('h') or 632; N = 30; R = []
        for k in range(49):
            y = 34 + (H - 52 - 34) * k / 48; s = 1 - .46 * y / H; a0 = math.radians(120) * y / H
            R.append([(x + 41 * s * (.87 + .13 * math.cos(3 * (2 * math.pi * i / N))) * math.cos(a0 + 2 * math.pi * i / N), pied + y, z + 41 * s * (.87 + .13 * math.cos(3 * (2 * math.pi * i / N))) * math.sin(a0 + 2 * math.pi * i / N)) for i in range(N)])
        R.append([(p[0], pied + H - 52 + 52 * (.5 - .5 * math.cos(2 * math.pi * i / N)), p[2]) for i, p in enumerate(R[-1])]); loft(T, R, VERRE, (170, 202, 214), pied, (x, z), toit=(150, 170, 180)); noter(n, E, pied, H)

    def bouteille(E, b, n, pied, parts):      # the World Financial Center: a square at the ground, a blade at the top along one diagonal, and a hole through the blade
        R4 = np.array(E.minimum_rotated_rectangle.exterior.coords[:4]); m = R4.mean(0); H = b.get('h') or 492; T = tuile(*m)
        bas_ = [Polygon(p.exterior).centroid for p, q in parts if q.get('h') == 430 and 300 < p.area < 800]; A = max(R4, key=lambda p: -min(math.dist(p, (q.x, q.y)) for q in bas_)) if bas_ else R4[0]      # the corners that the mappers gave as lower are the ones cut away: the blade joins the two others
        u = (A - m) / np.linalg.norm(A - m); w = np.array((-u[1], u[0])); D = np.linalg.norm(A - m); Y0, Y1 = 398, 448
        large = lambda y: max(7.5, D * (1 - (y / (H * .94)) ** 1.55))      # half the thickness of the blade at this height
        def coupe(y, s0=None):      # the square cut by two lines along the diagonal ; or only its part between two places along the diagonal
            l = min(large(y), D - .01); P = [(D, 0), (D - l, l), (-(D - l), l), (-D, 0), (-(D - l), -l), (D - l, -l)]
            if s0 is not None: P = [(k * a, t) for k in (s0 / abs(s0),) for a, t in ((abs(s0), -l), (D - l, -l), (D, 0), (D - l, l), (abs(s0), l))]      # one leg beside the hole, from |s0| to the tip
            return [(m[0] + u[0] * s + w[0] * t, pied + y, m[1] + u[1] * s + w[1] * t) for s, t in P]
        ys = [Y0 * k / 16 for k in range(17)]; loft(T, [coupe(y) for y in ys], VERRE, (150, 186, 210), pied, m, toit=(150, 170, 186))
        trou = lambda y: 15 + 9 * (y - Y0) / (Y1 - Y0)      # half the width of the hole: wider at the top
        for sens in (1, -1):
            loft(T, [coupe(y, sens * trou(y)) for y in (Y0, (Y0 + Y1) / 2, Y1)], VERRE, (150, 186, 210), pied, m + u * sens * (D + 24) / 2, toit=(150, 170, 186))
        loft(T, [coupe(y) for y in (Y1, (Y1 + H) / 2, H)], VERRE, (150, 186, 210), pied, m, toit=(150, 170, 186), bas=True); noter(n, E, pied, H)

    def etages(E, b, n, pied, parts):      # the Jin Mao tower: steps that get shorter as they rise, like an old pagoda, a crown and a needle
        x, z = E.centroid.x, E.centroid.y; T = tuile(x, z); H = b.get('h') or 420.5; bloc(E, b, 0, 22, VERRE, PLAT, (190, 200, 206), (188, 184, 176), pied, 0, 0)
        croix = lambda s, y: [(x + s * p, pied + y, z + s * q) for p, q in ((28, -17), (28, 17), (17, 17), (17, 28), (-17, 28), (-17, 17), (-28, 17), (-28, -17), (-17, -17), (-17, -28), (17, -28), (17, -17))]
        pas = [.88 ** k for k in range(13)]; tot = sum(pas); y = 22; R = []
        for k, p in enumerate(pas): s = 1 - .033 * k; y2 = y + p / tot * (342 - 22); R += [croix(s, y), croix(s * 1.02, y2 - 1.2), croix(s * 1.02, y2)]; y = y2
        for k in range(5): s = .58 - .09 * k; R += [croix(s, 342 + 8 * k), croix(s, 350 + 8 * k)]
        loft(T, R, VERRE, (176, 188, 196), pied, (x, z), toit=(170, 176, 180)); loft(T, [rond(x, z, 2.2, pied + 382, 8), rond(x, z, .4, pied + H, 8)], PLAT, (214, 216, 220), pied, (x, z)); noter(n, E, pied, H)

    def douane(E, b, n, pied, parts):      # the Custom House: a block of stone and, on the river side, a square tower with a clock on each face
        bloc(E, b, 0, 33, MUR, PLAT, PIERRE, (150, 150, 146), pied, 0, 0); x0, z0, x1, z1 = E.bounds; x, z = x1 - 9, (z0 + z1) / 2; T = tuile(x, z)
        loft(T, [carre(x, z, 13, pied + 33), carre(x, z, 13, pied + 60), carre(x, z, 11, pied + 60), carre(x, z, 11, pied + 71), carre(x, z, 8, pied + 71), carre(x, z, 8, pied + 75), carre(x, z, 4, pied + 79.2)], PLAT, (214, 206, 190), pied, (x, z))
        for dx, dz in ((1, 0), (-1, 0), (0, 1), (0, -1)):      # the four dials: white discs
            cx, cz = x + dx * 5.62, z + dz * 5.62; P = [(cx + dz * 2.7 * math.cos(a), pied + 65.5 + 2.7 * math.sin(a), cz + dx * 2.7 * math.cos(a), 0, 0) for a in (2 * math.pi * i / 16 for i in range(16))]
            pose(T, P, [(0, i, i + 1) for i in range(1, 15)], PLAT, (250, 248, 240), lambda _: np.array((x, pied + 65.5, z)))
        noter(n, E, pied, 79.2)

    def dome(E, b, n, pied, parts):      # the bank with the dome, on the Bund
        bloc(E, b, 0, 30, MUR, PLAT, (214, 208, 194), (150, 150, 146), pied, 0, 0); x0, z0, x1, z1 = E.bounds; x, z = x1 - 24, (z0 + z1) / 2; T = tuile(x, z); gris = (156, 168, 160)
        R = [rond(x, z, 11, pied + 30, 16), rond(x, z, 11, pied + 38, 16)] + [rond(x, z, 10.5 * math.cos(a), pied + 38 + 10.5 * math.sin(a), 16) for a in (math.pi / 2 * k / 6 for k in range(6))] + [rond(x, z, 1.2, pied + 48.6, 16), rond(x, z, 1.2, pied + 52, 16)]
        loft(T, R[:2], PLAT, (214, 208, 194), pied, (x, z)); loft(T, R[1:], PLAT, gris, pied, (x, z), toit=gris); noter(n, E, pied, 52)

    def pyramide(E, b, n, pied, parts):      # the hotel with the green pyramid, at the corner of the Bund
        h = (b.get('e') or 11) * 3.2 + 1.2; bloc(E, b, 0, h, MUR, PLAT, (196, 186, 170), (150, 150, 146), pied, 0, 0); x0, z0, x1, z1 = E.bounds; pts = [p for p in E.exterior.coords if p[0] > x1 - 12]; x, z = x1 - 12, float(np.mean([p[1] for p in pts])); T = tuile(x, z)
        loft(T, [carre(x, z, 19, pied + h), carre(x, z, 19, pied + 58), carre(x, z, 16, pied + 58), carre(x, z, 16, pied + 63)], PLAT, (196, 186, 170), pied, (x, z)); loft(T, [carre(x, z, 16, pied + 63), carre(x, z, .6, pied + 77)], PLAT, VERT, pied, (x, z), toit=VERT); noter(n, E, pied, 77)

    def pagode(E, b, n, pied, parts):      # a pagoda of Jiangxin island (Wenzhou): six sides, seven storeys that get thinner, a dark eave over each, a spire. Its height (30 m) is ours: the sources give 28 or 32 m
        m = E.centroid; x, z = m.x, m.y; T = tuile(x, z); pierre, tuiles = (222, 214, 198), (96, 92, 98); y = pied
        if E.area > 150: loft(T, [rond(x, z, 9, pied, 6), rond(x, z, 9, pied + 1.2, 6)], PLAT, (198, 192, 180), pied, (x, z), toit=(198, 192, 180)); y = pied + 1.2      # a wide footprint on the map: a terrace under the pagoda
        for k in range(7):
            r = 4.3 - k * .24; loft(T, [rond(x, z, r, y, 6), rond(x, z, r, y + 3.1, 6)], MUR if k == 0 else PLAT, pierre, pied, (x, z), toit=pierre)
            loft(T, [rond(x, z, r + 1.5, y + 3.0, 6), rond(x, z, r * .8, y + 3.7, 6)], PLAT, tuiles, pied, (x, z), toit=tuiles, bas=True); y += 3.7
        loft(T, [rond(x, z, .5, y, 6), rond(x, z, .12, y + 4.1, 6)], PLAT, (150, 120, 60), pied, (x, z), toit=(150, 120, 60)); noter(n, Point(x, z).buffer(9 if E.area > 150 else 5, 3), pied, y + 4.1 - pied)

    return {'东方明珠电视塔': perle, '上海中心大厦': centre, '上海环球金融中心': bouteille, '金茂大厦': etages, '上海海关': douane, '上海浦东发展银行': dome, '和平饭店': pyramide, '东塔': pagode, '西塔': pagode}
