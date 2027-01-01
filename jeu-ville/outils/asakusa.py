#!/usr/bin/env python3
"""The famous buildings of Asakusa, in Tokyo, drawn one by one: the gate with the great red lantern, the second gate, the pagoda of five storeys, the main hall, and the tall broadcasting tower across the river.
Called by fabriquer.py when villes.json says "formes": "asakusa". Nothing is run here.

What is true (the map, ODbL, and sources.md « Curiopolis : Tokyo »): the place and the outline of each building (the outline is the edge of the roof), the heights written by the mappers
(11.7 m, 21.7 m, 53.32 m, 29.4 m, 634 m ; the two decks of the tower between 290 and 350 m and between 410 and 450 m), five storeys, red walls and grey roofs,
the lantern: 3.9 m high and 3.3 m wide, with the two signs 雷門 on its front.
What is ours, a drawing and never a fact to tell: the curve of each roof, the width of the passages, the size of each storey of the pagoda, the shape of its spire,
the strokes of the two signs (simplified), the exact outline of the tower."""
import math
import numpy as np
from shapely.geometry import Polygon

MUR, HALLE, TUILE, PLAT, VERRE = 11, 12, 13, 6, 2
ROUGE, GRIS, BLANC, OR, NOIR, PIERRE, LANTERNE, ACIER = (176, 44, 34), (92, 98, 106), (236, 230, 218), (206, 166, 64), (34, 30, 30), (186, 180, 168), (204, 36, 30), (226, 232, 236)
# two signs drawn with straight strokes, in a square of 10 by 10 (x to the right, y up): 雷 thunder, 門 gate
SIGNES = {
    '雷': [(1.5, 9.6, 8.5, 9.6), (.5, 8.3, 9.5, 8.3), (.5, 8.3, .5, 6.7), (9.5, 8.3, 9.5, 6.7), (5, 9.6, 5, 5.7), (2.2, 7.4, 3.8, 7.4), (6.2, 7.4, 7.8, 7.4), (2.2, 6.4, 3.8, 6.4), (6.2, 6.4, 7.8, 6.4),
          (1.8, 4.8, 8.2, 4.8), (1.8, .5, 8.2, .5), (1.8, 4.8, 1.8, .5), (8.2, 4.8, 8.2, .5), (1.8, 2.65, 8.2, 2.65), (5, 4.8, 5, .5)],
    '門': [(1, 9.5, 1, .5), (1, 9.5, 4.2, 9.5), (1, 7.8, 4.2, 7.8), (1, 6.1, 4.2, 6.1), (4.2, 9.5, 4.2, 6.1), (9, 9.5, 9, .5), (5.8, 9.5, 9, 9.5), (5.8, 7.8, 9, 7.8), (5.8, 6.1, 9, 6.1), (5.8, 9.5, 5.8, 6.1), (9, .5, 8, .9)]}


def formes(c):
    tuile, face, tri, sol, empreintes, noms = (c[k] for k in ('tuile', 'face', 'tri', 'sol', 'empreintes', 'noms'))

    def pose(T, P, I, style, t, centre):      # P: rows x y z u v ; I: triangles ; each face looks away from centre(middle of the face)
        ids = face(T, P, style, t)
        for a, b, d in I:
            n = np.cross(np.subtract(P[b][:3], P[a][:3]), np.subtract(P[d][:3], P[a][:3])); m = (np.array(P[a][:3]) + P[b][:3] + P[d][:3]) / 3
            if not n.any(): continue
            T['i'] += [ids[a], ids[b], ids[d]] if n @ (m - centre(m)) > 0 else [ids[a], ids[d], ids[b]]

    def loft(T, rings, style, t, pied, axe, toit=None, bas=None, travee=2.7, dessous=3):      # rings of the same number of points (x, y, z), from the bottom up ; walls, and lids if asked
        n = len(rings[0]); P = []; I = []
        for r in rings:
            u = 0
            for i in range(n + 1):
                p = r[i % n]
                if i: u += math.dist((p[0], p[2]), (r[i - 1][0], r[i - 1][2])) / travee
                P.append((p[0], p[1], p[2], u, p[1] - pied))
        for k in range(len(rings) - 1):
            for i in range(n): a = k * (n + 1) + i; I += [(a, a + 1, a + n + 2), (a, a + n + 2, a + n + 1)]
        pose(T, P, I, style, t, lambda m: np.array((axe[0], m[1] - dessous, axe[1])))
        for r, sens, tt in ((rings[-1], -1, toit), (rings[0], 1, bas)):
            if not tt: continue
            try: J = [tuple(x) for x in tri([(p[0], p[2]) for p in r])]
            except Exception: continue
            pose(T, [(p[0], p[1], p[2], 0, 0) for p in r], J, PLAT, tt, lambda m: np.array((m[0], m[1] + sens * 5, m[2])))

    def repere(E):      # the middle, the long axis and its half-length, the short axis (turned to the south) and its half-length
        r = list(E.minimum_rotated_rectangle.exterior.coords)[:4]; m = np.mean(r, axis=0); u, v = np.subtract(r[1], r[0]), np.subtract(r[2], r[1]); a, b = np.linalg.norm(u) / 2, np.linalg.norm(v) / 2; u, v = u / (2 * a), v / (2 * b)
        if a < b: u, v, a, b = v, u, b, a
        if v[1] < 0: v = -v
        if u[0] < 0: u = -u
        return m, u, a, v, b

    def cadre(R, ha, hb, y, leve=0, s0=0, q0=0):      # a rectangle of eight points in the frame R, its four corners lifted (the turned-up corners of a roof)
        m, u, _, v, _ = R; return [(m[0] + u[0] * (s0 + s * ha) + v[0] * (q0 + q * hb), y + (leve if s and q else 0), m[1] + u[1] * (s0 + s * ha) + v[1] * (q0 + q * hb)) for s, q in ((-1, -1), (0, -1), (1, -1), (1, 0), (1, 1), (0, 1), (-1, 1), (-1, 0))]

    def poly(R, ha, hb, s0=0, q0=0): return Polygon([(p[0], p[2]) for p in cadre(R, ha, hb, 0, 0, s0, q0)][::2])

    def toit(T, R, ha, hb, y, h, pied, ia=None, ib=.12, leve=.7, t=GRIS, courbe=1.7, n=5):      # a roof that sweeps up: from the eaves (ha, hb) to a ridge along the long axis (half-length ia) or to what stands above (ia, ib)
        ia = max(ha - hb, .12) if ia is None else ia; rings = []
        for k in range(n + 1): f = k / n; rings.append(cadre(R, ha + (ia - ha) * f, hb + (ib - hb) * f, y + h * f ** courbe, leve * (1 - f) ** 2))
        loft(T, rings, TUILE, t, pied, R[0], toit=t, bas=tuple(int(x * .8) for x in BLANC), travee=.55, dessous=30)

    def boite(T, R, ha, hb, y0, y1, style, t, pied, s0=0, q0=0, toit=None, bas=None): loft(T, [cadre(R, ha, hb, y0, 0, s0, q0)[::2], cadre(R, ha, hb, y1, 0, s0, q0)[::2]], style, t, pied, (R[0][0] + R[1][0] * s0 + R[3][0] * q0, R[0][1] + R[1][1] * s0 + R[3][1] * q0), toit=toit, bas=bas)

    def lanterne(T, R, y0, haut, rayon, signes=''):      # a paper lantern: a red barrel, a black ring above and below, a band of gold ; on its south face, the signs, one under the other
        m = R[0]; r_ = lambda f: rayon * (.74 + .26 * math.sin(math.pi * f) ** .8); rond = lambda r, y, n=16: [(m[0] + r * math.cos(2 * math.pi * i / n), y, m[1] + r * math.sin(2 * math.pi * i / n)) for i in range(n)]
        loft(T, [rond(r_(k / 8), y0 + haut * (.08 + .84 * k / 8)) for k in range(9)], PLAT, LANTERNE, y0, m)
        loft(T, [rond(rayon * .72, y0), rond(rayon * .76, y0 + haut * .08)], PLAT, NOIR, y0, m, bas=OR); loft(T, [rond(rayon * .76, y0 + haut * .92), rond(rayon * .72, y0 + haut)], PLAT, NOIR, y0, m, toit=NOIR)
        loft(T, [rond(rayon * .77, y0 + haut * .035), rond(rayon * .77, y0 + haut * .06)], PLAT, OR, y0, m)
        u, v = R[1], R[3]; cote = haut * .84 / (len(signes) + .35) if signes else 0
        def ici(s, y):      # a point on the skin of the lantern, s metres to the east of its middle, at the height y
            r = r_(min(1, max(0, (y - y0 - haut * .08) / (haut * .84)))) + .03; d = math.sqrt(max(r * r - s * s, 0)); return (m[0] + u[0] * s + v[0] * d, y, m[1] + u[1] * s + v[1] * d)
        for k, g in enumerate(signes):
            haut_ = y0 + haut * .92 - cote * (k + .18)
            for x0, z0, x1, z1 in SIGNES[g]:
                L = math.hypot(x1 - x0, z1 - z0); pas = max(1, round(L * cote / 10 / .25)); e = .052 * cote; dx, dz = (x1 - x0) / L, (z1 - z0) / L
                for i in range(pas):
                    P = []
                    for f, w in ((i / pas, -1), ((i + 1) / pas, -1), ((i + 1) / pas, 1), (i / pas, 1)):
                        x = x0 + (x1 - x0) * f - dz * w * e / cote * 10 + (dx * e / cote * 10 * (-1 if f == 0 else 1 if f == 1 else 0)); z = z0 + (z1 - z0) * f + dx * w * e / cote * 10 + (dz * e / cote * 10 * (-1 if f == 0 else 1 if f == 1 else 0))
                        P.append((*ici((x - 5) * cote / 10, haut_ - (10 - z) * cote / 10), 0, 0))
                    pose(T, P, [(0, 1, 2), (0, 2, 3)], PLAT, NOIR, lambda _: np.array((m[0], y0 + haut / 2, m[1])))

    def noter(n, E, pied, haut, murs): empreintes.extend(murs); noms.setdefault(n, []).append((E, pied, haut))

    def porte(E, b, n, pied, parts):      # the gate of thunder: two closed bays (the two gods stand there), the way through between them, the lantern above the heads, one wide roof
        R = repere(E); T = tuile(*R[0]); a, bb = R[2], R[4]; H = b.get('h') or 11.7; A, B, p = min(5.7, a * .68), min(2.8, bb * .5), 2.3; murs = []
        for k in (-1, 1): boite(T, R, (A - p) / 2, B, pied, pied + 6.2, MUR, ROUGE, pied, s0=k * (A + p) / 2); murs.append(poly(R, (A - p) / 2, B, s0=k * (A + p) / 2))
        boite(T, R, A + .3, B + .3, pied + 6.2, pied + 7.1, PLAT, BLANC, pied, bas=ROUGE); toit(T, R, a, bb, pied + 7.1, H - 7.1, pied)
        lanterne(T, R, pied + 2.75, 3.9, 1.65, '雷門'); noter(n, E, pied, H, murs)

    def porte2(E, b, n, pied, parts):      # the second gate, of two storeys: three ways through, a lantern in the middle one, a roof at each storey
        R = repere(E); T = tuile(*R[0]); a, bb = R[2], R[4]; H = b.get('h') or 21.7; A, B = a * .73, bb * .44; murs = []
        for s0, l in ((-(A - 2), 2), (A - 2, 2), (-3.1, .45), (3.1, .45)): boite(T, R, l, B, pied, pied + 7, MUR, ROUGE, pied, s0=s0); murs.append(poly(R, l, B, s0=s0))
        boite(T, R, A + .3, B + .3, pied + 7, pied + 7.9, PLAT, BLANC, pied, bas=ROUGE); toit(T, R, a - 1.2, bb - 1.2, pied + 7.9, 2.4, pied, ia=A - 1, ib=B - .6, leve=.5)
        boite(T, R, A - 1, B - .6, pied + 10.3, pied + 14.4, HALLE, ROUGE, pied + 10.3); toit(T, R, a, bb, pied + 14.4, H - 14.4, pied)
        lanterne(T, R, pied + 3.1, 3.4, 1.35); noter(n, E, pied, H, murs)

    def porte3(E, b, n, pied, parts):      # a small gate at the east of the court: two closed bays, one way through, one roof (its height is ours)
        R = repere(E); T = tuile(*R[0]); a, bb = R[2], R[4]; H = 8.5; A, B, p = a * .78, bb * .45, 1.9; murs = []
        for k in (-1, 1): boite(T, R, (A - p) / 2, B, pied, pied + 4.6, MUR, ROUGE, pied, s0=k * (A + p) / 2); murs.append(poly(R, (A - p) / 2, B, s0=k * (A + p) / 2))
        boite(T, R, A + .2, B + .2, pied + 4.6, pied + 5.3, PLAT, BLANC, pied, bas=ROUGE); toit(T, R, a, bb, pied + 5.3, H - 5.3, pied, leve=.5); noter(n, E, pied, H, murs)

    def pagode(E, b, n, pied, parts):      # five storeys, each with its own roof, smaller and smaller ; a spire of rings at the top
        R = repere(E); R = (R[0], R[1], R[2], R[3], R[2]); T = tuile(*R[0]); a = R[2]; H = b.get('h') or 53.32; N = b.get('e') or 5; y = pied + 1.6; pas = (H * .69 - 1.6) / N
        boite(T, R, a * .68, a * .68, pied, y, PLAT, PIERRE, pied, toit=PIERRE)
        for k in range(N):
            w, w2, e = a * (.5 - .045 * k), a * (.5 - .045 * (k + 1)), a * (1 - .085 * k); boite(T, R, w, w, y, y + pas * .64, HALLE if k == 0 else MUR, ROUGE, y); boite(T, R, w + .25, w + .25, y + pas * .56, y + pas * .64, PLAT, BLANC, pied)
            toit(T, R, e, e, y + pas * .64, pas * .36 if k < N - 1 else pas * .62, pied, ia=w2 if k < N - 1 else .12, ib=w2 if k < N - 1 else .12, leve=.6); y += pas
        y += pas * .26; m = R[0]; rond = lambda r, h, k=8: [(m[0] + r * math.cos(2 * math.pi * i / k), h, m[1] + r * math.sin(2 * math.pi * i / k)) for i in range(k)]; reste = pied + H - y; rings = [rond(.75, y - .6), rond(.75, y)]
        for k in range(9): h0 = y + reste * (.08 + .07 * k); rings += [rond(.28, h0), rond(.95 - .05 * k, h0 + reste * .012), rond(.95 - .05 * k, h0 + reste * .03), rond(.28, h0 + reste * .042)]
        rings += [rond(.28, y + reste * .8), rond(.6, y + reste * .86), rond(.12, pied + H)]; loft(T, rings, PLAT, OR, pied, m); noter(n, E, pied, H, [poly(R, a * .68, a * .68)])

    def halle(E, b, n, pied, parts):      # the main hall: a red front of columns and lattice doors, and a very large and steep roof
        R = repere(E); T = tuile(*R[0]); a, bb = R[2], R[4]; H = b.get('h') or 29.4; A, B = a * .7, bb * .68
        boite(T, R, A + 1.5, B + 1.5, pied, pied + 1.3, PLAT, PIERRE, pied, toit=PIERRE); boite(T, R, A, B, pied + 1.3, pied + 10.5, HALLE, ROUGE, pied + 1.3); boite(T, R, A + .4, B + .4, pied + 9.6, pied + 10.5, PLAT, BLANC, pied, bas=ROUGE)
        toit(T, R, a, bb, pied + 10.5, H - 10.5, pied, ia=a * .42, ib=.15, leve=1.1, courbe=1.45, n=7); noter(n, E, pied, H, [poly(R, A + 1.5, B + 1.5)])

    def tour(E, b, n, pied, parts):      # the broadcasting tower: three feet at the ground, a triangle that turns into a circle as it rises, two decks, a mast
        x, z = E.centroid.x, E.centroid.y; T = tuile(x, z); H = b.get('h') or 634; N = 24; R0 = math.sqrt(E.area / 2.6) * .98
        def anneau(y, r, rond_):      # rond_: 0 a triangle with round corners, 1 a circle
            return [(x + r * ((1 - rond_) * (.80 + .20 * math.cos(3 * t)) + rond_) * math.cos(t + math.pi / 2), pied + y, z + r * ((1 - rond_) * (.80 + .20 * math.cos(3 * t)) + rond_) * math.sin(t + math.pi / 2)) for t in (2 * math.pi * i / N for i in range(N))]
        bas = [(0, R0, 0), (40, R0 * .82, .15), (100, R0 * .62, .42), (170, R0 * .47, .72), (240, R0 * .38, .93), (290, R0 * .34, 1)]
        loft(T, [anneau(*p) for p in bas], PLAT, ACIER, pied, (x, z)); loft(T, [anneau(y, r, 1) for y, r in ((290, R0 * .34), (305, R0 * .52), (318, R0 * .60))], PLAT, ACIER, pied, (x, z))
        loft(T, [anneau(y, r, 1) for y, r in ((318, R0 * .60), (350, R0 * .60))], PLAT, (120, 160, 190), pied + 318, (x, z), toit=ACIER); loft(T, [anneau(y, r, 1) for y, r in ((350, R0 * .26), (410, R0 * .24), (420, R0 * .40))], PLAT, ACIER, pied, (x, z))
        loft(T, [anneau(y, r, 1) for y, r in ((420, R0 * .40), (450, R0 * .42))], PLAT, (120, 160, 190), pied + 420, (x, z), toit=ACIER); loft(T, [anneau(y, r, 1) for y, r in ((450, R0 * .20), (495, R0 * .17), (497, R0 * .10), (560, R0 * .085), (562, R0 * .05), (H, R0 * .03))], PLAT, ACIER, pied, (x, z), toit=ACIER)
        noter(n, E, pied, H, [Polygon([(p[0], p[2]) for p in anneau(0, R0, 0)])])

    return {'雷門': porte, '宝蔵門': porte2, '五重塔': pagode, '本殿': halle, '東京スカイツリー': tour, '二天門': porte3}
