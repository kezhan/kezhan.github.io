#!/usr/bin/env python3
"""One real bridge is one bridge: the map cuts it into two or three pieces that overlap (the roadway, the pavements), and each piece had its own deck and its own walls. This joins them, builds each bridge again with its true number of arches, and says where the parapets go (drawn by ponts.js).
  pip install --target /tmp/py shapely numpy mapbox_earcut ; PYTHONPATH=/tmp/py python3 jeu-ville/outils/ponts.py luxembourg paris        after fabriquer.py and poser.py ; running it twice changes nothing more
In the heading: ponts [{p outline, a, u, l, y, c, n, t kind of parapet}], gardes [{t, k: its bridge or -1 for a quay, p: [[x, z], …]}]."""
import sys, os, json, gzip, struct, math
import numpy as np, mapbox_earcut as ec
from shapely.geometry import Polygon, LineString, Point, box
from shapely.ops import unary_union, linemerge
ICI = os.path.dirname(os.path.abspath(__file__)) + '/../villes/'; PLAT, PONT = 6, 10; TABLE = (176, 174, 170)
# what is known of the real ones: (a piece of the name or a point on it) -> kind of parapet, number of arches, metal arches or stone
VRAIS = {'paris': [((-650, -230), 'pierre', 3, 0, 'Pont du Carrousel'), ('Arts', 'fer', 7, 1), ('Double', 'fer', 1, 1), ('Petit-Pont', 'pierre', 1, 0), ('Saint-Michel', 'balustre', 3, 0), ((-90, 110), 'pierre', 5, 0, 'Pont Neuf'), ((0, 0), 'pierre', 7, 0, 'Pont Neuf'), ('Change', 'balustre', 3, 0), ('Notre-Dame', 'fer', 3, 1), ('Arcole', 'fer', 1, 1), ('Saint-Louis', 'fer', 1, 1)],
         'luxembourg': [('Adolphe', 'balustre', 0, 0), ('Schlass', 'pierre', 2, 0), ('Viaduc', 'fer', 0, 0)],
         'londres': [('Westminster', 'fer', 7, 1), ('Hungerford', 'fer', 0, 1), ('Jubilee', 'fer', 0, 1)],
         'tokyo': [('吾妻橋', 'fer', 3, 1), ('駒形橋', 'fer', 3, 1), ('言問橋', 'fer', 0, 1), ('隅田川橋梁', 'fer', 0, 1)]}

# a deck whose end the rule puts too high: the rule takes the highest ground beyond the end, and the bridge of the Chemin de la Corniche over Rue Large ends against the rock of the upper town, 10 m above its street.
# In Tokyo, 東武橋 stops short of both banks of its canal: its ends were taken half way down the bank, and the street dipped 3 m to the deck.
# (a point on the bridge) -> the points where its street leaves it: the end on that side takes the height of the street there, and the bridge is not made longer
RUE_AU_BOUT = {'luxembourg': [((276, 99), (263, 112))], 'tokyo': [((542, 172), (542, 154), (542, 188))]}

# a viaduct that flies over streets and rails in reality, and that the game cannot fly: the map gives it as one deck 600 m long lying on the ground, humped like a bridge over a river, 1.4 m above the streets that cross it.
# It is left out: its streets are then plain streets on the ground
SANS = {'oslo': ['Nylandsbrua']}

FRANGE = {'eiffel'}; SEC = {'londres': 1.5, 'tokyo': 1.5}      # the cities where a square lower than the water, plus this margin in metres (the slope of the bank), is shut to the feet (Paris and Luxembourg were built and checked before this: they stay as they are)

def axe(P):
    R = list(P.minimum_rotated_rectangle.exterior.coords); a, b, c, d = R[:4]
    if math.dist(a, b) < math.dist(b, c): a, b, c, d = b, c, d, a
    L = math.dist(a, b); return a, d, L, ((b[0] - a[0]) / L, (b[1] - a[1]) / L)
def prolonger(P, sol):      # the outline of the map sometimes stops where the ground still goes down: the bridge goes on up to the bank, 32 m at most
    a, d, L, u = axe(P); v = (d[0] - a[0], d[1] - a[1]); m = lambda q, e: (a[0] + v[0] * e + u[0] * q, a[1] + v[1] * e + u[1] * q); plus = []
    for s0, sens in ((0, -1), (L, 1)):
        h = [sol(*m(s0 + sens * k, .5)) for k in range(0, 33)]; haut = max(h); k = next(i for i, x in enumerate(h) if x > haut - .4)
        if haut < max(h[1:9]) + 2 and haut < h[4] + 2.5: continue
        c = LineString([m(s0 - sens * 6, -.5), m(s0 - sens * 6, 1.5)]).intersection(P); x0, z0, x1, z1 = *c.coords[0], *c.coords[-1]; w = (sens * u[0], sens * u[1]); plus.append(Polygon([(x0, z0), (x0 + w[0] * (k + 7), z0 + w[1] * (k + 7)), (x1 + w[0] * (k + 7), z1 + w[1] * (k + 7)), (x1, z1)])); print('   made longer by', k, 'm, up to', round(haut, 1))
    return Polygon(unary_union([P, *plus]).exterior).simplify(.12) if plus else P

def ponts(ident):
    brut = gzip.open(ICI + ident + '.bin.gz').read(); n0 = struct.unpack_from('<I', brut)[0]; T = json.loads(brut[4:4 + n0]); O = 4 + n0; W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz')); lire = lambda t, n, o: np.frombuffer(brut, t, n, O + o)
    ht = lire('<u2', nx * nz, T['sol']).reshape(nz, nx) / 50.; g = lire('u1', 4 * W * H, T['grille']).reshape(2 * H, 2 * W)
    def sol(x, z):
        x, z = max(-W, min(W, x)), max(-H, min(H, z)); a, b = (x + W) / pas, (z + H) / pas; i, j = min(max(int(a), 0), nx - 2), min(max(int(b), 0), nz - 2); u, v = a - i, b - j; A, B, C, E = ht[j, i], ht[j, i + 1], ht[j + 1, i], ht[j + 1, i + 1]
        return A + (B - A) * u + (C - A) * v if u + v <= 1 else E + (C - E) * (1 - u) + (B - E) * (1 - v)
    niv = T['niveau']
    # the pieces of one bridge: same direction, and they touch
    L0 = [(Polygon(p['p']).buffer(0), p) for p in T['ponts']]; lot = list(range(len(L0)))
    for i, (P, p) in enumerate(L0):
        for j, (Q, q) in enumerate(L0[:i]):
            if abs(p['u'][0] * q['u'][0] + p['u'][1] * q['u'][1]) > .93 and P.buffer(1).intersection(Q.buffer(1)).area > .12 * min(P.area, Q.area): a, b = lot[i], lot[j]; lot = [b if k == a else k for k in lot]
    neufs, tuiles, gardes = [], [], []
    def nouvelle(cx, cz): tuiles.append(dict(v=[], i=[])); return tuiles[-1]
    def pose(t, pts, tri, st, c): k = len(t['v']); t['v'] += [(x, y, z, 0, 50, st, *c) for x, y, z in pts]; t['i'] += [k + int(a) for a in tri]
    def tri(anneaux): P = np.array([p for r in anneaux for p in r], dtype=np.float64); return ec.triangulate_float64(P, np.cumsum([len(r) for r in anneaux]).astype(np.uint32)) if len(P) > 2 else []
    def polys(q): return [x for x in getattr(q, 'geoms', [q]) if x.geom_type == 'Polygon' and x.area > .03]
    for k in sorted(set(lot)):
        lp = [L0[i] for i in range(len(L0)) if lot[i] == k]; P = unary_union([a.buffer(1.4) for a, _ in lp]).buffer(-1.4); P = max(polys(P), key=lambda q: q.area); P = Polygon(P.exterior).simplify(.12)
        noms = [p.get('n') for _, p in lp if p.get('n')]; nom = max(noms, key=len) if noms else None; 
        if nom in SANS.get(ident, []): print('   left out:', nom); continue
        fixe = next((r for r in RUE_AU_BOUT.get(ident, []) if P.distance(Point(r[0])) < 5), None); P = P if fixe else prolonger(P, sol); R = list(P.minimum_rotated_rectangle.exterior.coords); a, b, c = R[:3]; r3 = R[3]
        if math.dist(a, b) < math.dist(b, c): a, b, c, r3 = b, c, R[3], R[0]
        L, l = math.dist(a, b), math.dist(b, c); u = ((b[0] - a[0]) / L, (b[1] - a[1]) / L); v = (r3[0] - a[0], r3[1] - a[1]); s = lambda x, z: (x - a[0]) * u[0] + (z - a[1]) * u[1]
        genre, n, metal = 'pierre', 0, 0
        for r in VRAIS.get(ident, []):
            if (isinstance(r[0], str) and any(r[0] in m for m in noms)) or (not isinstance(r[0], str) and P.distance(Point(r[0])) < 25 and not (nom and 'Arts' in nom)): genre, n, metal = r[1:4]; nom = r[4] if len(r) > 4 else nom; break
        riv = bool(niv is not None and lp[0][1]['c']); bord = list(P.exterior.coords)
        m = lambda q, e: (a[0] + v[0] * e + u[0] * q, a[1] + v[1] * e + u[1] * q)
        y0, y1 = [max(sol(*m(q, e)) for e in (.3, .5, .7) for q in ((-1, -4, -8) if not f else (L + 1, L + 4, L + 8))) for f in (0, 1)]
        if fixe: y0, y1 = [next((sol(*q) for q in fixe[1:] if f == (s(*q) > L / 2)), y) for f, y in ((0, y0), (1, y1))]
        fond = niv - 1 if riv else min(sol(*m(L * q / 20, .5)) for q in range(21)); fle = .9 if riv else 0
        if fle and L > 90: fle = 1.3
        tab = lambda q: y0 + (y1 - y0) * min(1, max(0, q / L)) + fle * math.sin(math.pi * min(1, max(0, q / L)))
        neufs.append(dict(p=[[round(x, 1), round(z, 1)] for x, z in bord[:-1]], a=[round(a[0], 2), round(a[1], 2)], u=[round(u[0], 5), round(u[1], 5)], l=round(L, 1), y=[round(float(y0), 2), round(float(y1), 2)], c=fle, n=nom, t=genre)); ip = len(neufs) - 1
        t = nouvelle(0, 0); pierre, fer = (212, 200, 178), (74, 92, 84); ton = fer if metal else pierre; ep = .9 if metal else 1.3
        # arches: seen from the side, the same all the way through
        arcs, piles = [], []; dq0, dq1 = 3, L - 3
        if 'Adolphe' in (nom or ''):
            for x0, x1, ho in ((L * .235, L * .765, 1), (L * .05, L * .19, .5), (L * .81, L * .95, .5)): arcs.append([(x0 + (x1 - x0) * q / 24, tab(x0) - 4 - (1 - ho) * 3 - (tab(x0) - 4 - fond + 1) * (1 - (1 - abs(q / 12 - 1) ** 2.2) ** .6) if 0 < q < 24 else fond - 6) for q in range(25)])
        else:
            n = n or max(1, round(L / (26 if riv else 15))); lp2 = (1.5 if metal else 3.4 if riv else 2.2)
            for q in range(n):
                x0, x1 = dq0 + (dq1 - dq0) * q / n + lp2 / 2, dq0 + (dq1 - dq0) * (q + 1) / n - lp2 / 2; som = tab((x0 + x1) / 2) - ep; ha = min((x1 - x0) / 2, (som - fond) * (.62 if metal else .8)); arcs.append([(x0, fond - 6)] + [(x0 + (x1 - x0) * i / 20, som - ha + ha * math.sin(math.pi * i / 20) ** (.8 if metal else .62)) for i in range(21)] + [(x1, fond - 6)])
                if q: piles.append((dq0 + (dq1 - dq0) * q / n, lp2, som - ha * .55))
        vide = unary_union([Polygon(q).buffer(0) for q in arcs])
        # the sides, on the outline
        for p, q in zip(bord, bord[1:]):
            sp, sq = s(*p), s(*q); d = math.dist(p, q)
            if d < .1: continue
            if abs(sq - sp) < .5 * d:      # an end: only a low wall, against the bank
                k0 = [(p[0], tab(sp), p[1]), (q[0], tab(sq), q[1]), (q[0], tab(sq) - 1.6, q[1]), (p[0], tab(sp) - 1.6, p[1])]; pose(t, k0, [0, 1, 2, 0, 2, 3], PONT, ton); continue
            n2 = max(1, int(d / 6)); X = [min(sp, sq) + abs(sq - sp) * i / n2 for i in range(n2 + 1)]
            for f in polys(Polygon([(x, tab(x)) for x in X] + [(X[-1], fond - 2), (X[0], fond - 2)]).buffer(0).difference(vide)):
                an = [list(r.coords)[:-1] for r in [f.exterior, *f.interiors]]; pose(t, [(p[0] + (q[0] - p[0]) * (x - sp) / (sq - sp), y, p[1] + (q[1] - p[1]) * (x - sp) / (sq - sp)) for r in an for x, y in r], tri(an), PONT, ton)
        # the deck and the underside of the arches, by slices, so that they follow the curve
        larg = lambda q0, q1: polys(P.intersection(Polygon([m(q0, -.5), m(q1, -.5), m(q1, 1.5), m(q0, 1.5)])))
        nt = max(2, round(L / 5))
        for i in range(nt):
            for f in larg(L * i / nt, L * (i + 1) / nt): an = [list(r.coords)[:-1] for r in [f.exterior, *f.interiors]]; pose(t, [(x, tab(s(x, z)) + .04, z) for r in an for x, z in r], tri(an), PLAT, (150, 132, 112) if 'Arts' in (nom or '') else TABLE)
        for q in arcs:
            for (x0, h0), (x1, h1) in zip(q, q[1:]):
                if x1 - x0 < .05: 
                    continue
                for f in larg(x0, x1): an = [list(r.coords)[:-1] for r in [f.exterior, *f.interiors]]; pose(t, [(x, h0 + (h1 - h0) * min(1, max(0, (s(x, z) - x0) / (x1 - x0))), z) for r in an for x, z in r], tri(an), PONT, tuple(int(c * .72) for c in ton))
        # the piers, with a point against the current
        cotes = []
        for x, ep2, haut in piles:
            c0 = LineString([m(x, -1), m(x, 2)]).intersection(P); c0 = max(getattr(c0, 'geoms', [c0]), key=lambda q: q.length)
            if c0.length < 2: continue
            e0, e1 = c0.coords[0], c0.coords[-1]; w = ((e1[0] - e0[0]) / c0.length, (e1[1] - e0[1]) / c0.length); hy = min(haut, tab(x) - 2)
            tour = [(e0, 0, -1)] and [(e0[0] - u[0] * ep2 / 2, e0[1] - u[1] * ep2 / 2), (e0[0] - w[0] * ep2 * .75, e0[1] - w[1] * ep2 * .75), (e0[0] + u[0] * ep2 / 2, e0[1] + u[1] * ep2 / 2), (e1[0] + u[0] * ep2 / 2, e1[1] + u[1] * ep2 / 2), (e1[0] + w[0] * ep2 * .75, e1[1] + w[1] * ep2 * .75), (e1[0] - u[0] * ep2 / 2, e1[1] - u[1] * ep2 / 2)]
            for (p, q) in zip(tour, tour[1:] + tour[:1]): pose(t, [(p[0], fond - 2, p[1]), (q[0], fond - 2, q[1]), (q[0], hy, q[1]), (p[0], hy, p[1])], [0, 1, 2, 0, 2, 3], PONT, pierre)
            pose(t, [(p[0], hy, p[1]) for p in tour], tri([tour]), PONT, pierre)
        # the parapets: along the two sides, where the deck is above the ground
        lignes = []; dedans = P.buffer(-.28, join_style=2); dedans = max(polys(dedans), key=lambda q: q.area)
        B = list(dedans.simplify(.1).segmentize(3).exterior.coords)[:-1]; ok = []
        for i, p in enumerate(B):
            q = B[(i + 1) % len(B)]; d = math.dist(p, q); ok.append(d < .05 or abs(s(*q) - s(*p)) > .5 * d or 6 < s(*p) < L - 6)
        i0 = next(i for i in range(len(B)) if not ok[i]); cour = []
        for i in range(i0 + 1, i0 + 1 + len(B)):
            i %= len(B)
            if ok[i]: cour = cour or [B[i]]; cour.append(B[(i + 1) % len(B)])
            elif cour: lignes.append(cour); cour = []
        if cour: lignes.append(cour)
        for li in lignes:
            S1 = LineString(li)
            if S1.length > 5: gardes.append(dict(t=genre, k=ip, p=[[round(x, 2), round(z, 2)] for x, z in S1.simplify(.06).coords]))
    # where two bridges meet (the two arms of the Pont Neuf), no parapet of the one on the deck of the other
    G = []
    for ga in gardes:
        li = LineString(ga['p']).difference(unary_union([Polygon(q['p']).buffer(0).buffer(-.9) for k, q in enumerate(neufs) if k != ga['k']]))
        G += [dict(ga, p=[[round(x, 2), round(z, 2)] for x, z in m.coords]) for m in getattr(li, 'geoms', [li]) if m.geom_type == 'LineString' and m.length > 3]
    gardes[:] = G
    # where a street crosses a deck that lies on the ground (Nylandsbrua in Oslo: a viaduct in reality, drawn at the level of the streets it flies over), no parapet across its lanes
    def niveau_tablier(q, x, z): e = min(1, max(0, ((x - q['a'][0]) * q['u'][0] + (z - q['a'][1]) * q['u'][1]) / q['l'])); return q['y'][0] + (q['y'][1] - q['y'][0]) * e + q['c'] * math.sin(math.pi * e)
    G = []; coupes = 0
    for ga in gardes:
        li = LineString(ga['p']); q = neufs[ga['k']]; trous = []
        for r in T.get('rues', []):
            if len(r['p']) < 2: continue
            R = LineString(r['p']); I = R.intersection(li)
            for c in ([] if I.is_empty else getattr(I, 'geoms', [I])):
                if c.geom_type != 'Point' or abs(niveau_tablier(q, c.x, c.y) - sol(c.x, c.y)) > 1: continue
                a1, a2 = R.interpolate(max(0, R.project(c) - 1)), R.interpolate(R.project(c) + 1); b1, b2 = li.interpolate(max(0, li.project(c) - 1)), li.interpolate(li.project(c) + 1)
                d1, d2 = (a2.x - a1.x, a2.y - a1.y), (b2.x - b1.x, b2.y - b1.y); co = abs(d1[0] * d2[0] + d1[1] * d2[1]) / ((math.hypot(*d1) * math.hypot(*d2)) or 1)
                if co < .8: trous.append(R.buffer(r['l'] / 2 + 1).intersection(c.buffer(r['l'] / 2 + 4)))
        if trous: li = li.difference(unary_union(trous)); coupes += len(trous)
        G += [dict(ga, p=[[round(x, 2), round(z, 2)] for x, z in m.coords]) for m in getattr(li, 'geoms', [li]) if m.geom_type == 'LineString' and m.length > 3]
    gardes[:] = G
    if coupes: print('   parapets opened where a street crosses at the level of the deck:', coupes)
    # the quays: a stone parapet along the high ones, stopped at the bridges
    if niv is not None:
        tout = unary_union([Polygon(p['p']).buffer(.2) for p in neufs]); cadre = box(-W + 3, -H + 3, W - 3, H - 3)
        toutes = [Polygon(r).buffer(0) for r in T['berges']]
        for r in T['berges']:
            E = Polygon(r).buffer(0); ile = any(q.area > 2 * E.area and q.buffer(1).contains(E) for q in toutes)
            if E.is_empty: continue
            S1 = LineString(r).segmentize(4); ok, cour = [], []; L1 = list(S1.coords)
            haut = lambda p: sol(*p) - niv > 4.3
            morceaux = []
            for p in L1:
                if haut(p): cour.append(p)
                else:
                    if len(cour) > 2: morceaux.append(cour)
                    cour = []
            if len(cour) > 2: morceaux.append(cour)
            for li in morceaux:
                # on the side of the land
                q = LineString(li); mi = q.interpolate(.5, normalized=True); w = q.interpolate(min(q.length, q.project(mi) + .5)); dx, dz = w.x - mi.x, w.y - mi.y; n = math.hypot(dx, dz) or 1
                def terreferme(k): x, z = mi.x - dz / n * k, mi.y + dx / n * k; c, l = int(x + W), int(z + H); return 0 <= c < 2 * W and 0 <= l < 2 * H and g[l, c] != 4
                cote = 1 if terreferme(1.6) else -1; q = q.offset_curve(.28 * cote, join_style=2).intersection(cadre).difference(tout)
                for f in getattr(q, 'geoms', [q]):
                    if f.geom_type == 'LineString' and f.length > 6: gardes.append(dict(t='quai', k=-1, i=int(ile), p=[[round(x, 2), round(z, 2)] for x, z in f.simplify(.08).segmentize(6).coords]))
    # the file again: the old pieces out, the new ones in, one tile each
    blocs, o = [], 0
    def mets(b):
        nonlocal o; b = bytes(b); b += b'\0' * (-len(b) % 4); blocs.append(b); r = o; o += len(b); return r
    TU = []
    for t in T['tuiles']:
        if t.get('pont'): continue
        P = lire('<i2', t['n'] * 3, t['p']).reshape(-1, 3); U = lire('<i2', t['n'] * 2, t['u']).reshape(-1, 2); Q = lire('u1', t['n'] * 4, t['s']).reshape(-1, 4); I = lire('<u4' if t['g'] else '<u2', t['i'], t['x']).reshape(-1, 3).astype(np.int64)
        vieux = (Q[:, 0] == PONT) | (Q[:, 0] == PLAT) & (Q[:, 1:] == TABLE).all(1); I = I[~vieux[I[:, 0]]]
        if not len(I): continue
        us = np.unique(I); nv = np.zeros(t['n'], int); nv[us] = np.arange(len(us)); I = nv[I]; gr = int(len(us) > 65535)
        TU.append(dict(n=len(us), i=I.size, p=mets(P[us].tobytes()), u=mets(U[us].tobytes()), s=mets(Q[us].tobytes()), x=mets(I.astype('<u4' if gr else '<u2').tobytes()), g=gr))
    for t in tuiles:
        K = np.array(t['v'], dtype=float); I = np.array(t['i']); TU.append(dict(n=len(K), i=len(I), p=mets(np.round(K[:, :3] * 20).astype('<i2').tobytes()), u=mets(K[:, 3:5].astype('<i2').tobytes()), s=mets(K[:, 5:9].astype('u1').tobytes()), x=mets(I.astype('<u2').tobytes()), g=0, pont=1))
    grille = brut[O + T['grille']:O + T['grille'] + 4 * W * H]
    if ident in SEC and niv is not None:      # a square open to the feet, lower than the water and on no deck, is shut: the fringe along a bridge, where the deck ends before the opening of the map does
        import shapely; tabliers = unary_union([Polygon(q['p']).buffer(-.2) for q in neufs]) if neufs else Polygon(); shapely.prepare(tabliers); g2 = g.copy(); zz, xx = np.nonzero(g2 > 0); noye = np.zeros(len(xx), bool)
        for ex in (0, .5, 1):      # the corners and the middle of the square: the page rounds where this file counts from the corner
            for ez in (0, .5, 1): noye |= (np.array([sol(x - W + ex, z - H + ez) for x, z in zip(xx, zz)]) < niv + SEC[ident]) & ~shapely.contains_xy(tabliers, xx - W + ex, zz - H + ez)
        g2[zz[noye], xx[noye]] = 0; grille = g2.astype('u1').tobytes(); print('   squares under water shut:', int(noye.sum()))
    if ident in FRANGE and neufs:      # the same fringe where the quays themselves are low (Paris, the tower): a strip one or two metres wide, along a deck and well under it, is shut ; a true quay is wider, and stays
        import shapely; from scipy import ndimage as nd
        g2 = np.frombuffer(bytes(grille), 'u1').reshape(2 * H, 2 * W).copy(); dehors = g2 > 0; dehors &= g2 != 4; zz, xx = np.nonzero(dehors); ferme = []
        for q in neufs:
            E = Polygon(q['p']).buffer(0); pres = E.buffer(4); shapely.prepare(E); shapely.prepare(pres); c = shapely.contains_xy(pres, xx - W + .5, zz - H + .5); dehors[zz[c], xx[c]] &= ~shapely.contains_xy(E, xx[c] - W + .5, zz[c] - H + .5)
            ferme.append((q, c))
        large = nd.binary_dilation(nd.binary_erosion(dehors, np.ones((4, 4))), np.ones((6, 6))); n = 0
        for q, c in ferme:
            for x, z in zip(xx[c], zz[c]):
                if dehors[z, x] and not large[z, x] and niveau_tablier(q, x - W + .5, z - H + .5) - sol(x - W + .5, z - H + .5) > 1.2: g2[z, x] = 0; n += 1
        grille = g2.tobytes(); print('   squares of the fringe of the decks shut:', n)
    N = {k: v for k, v in T.items() if k not in ('tuiles', 'ponts', 'gardes')}; tailles = dict(sol=(nx * nz * 2, 'sol'), grille=(4 * W * H, 'grille')); N['sol'] = mets(brut[O + T['sol']:O + T['sol'] + nx * nz * 2]); N['grille'] = mets(grille)
    for k, oct in (('arbres', 8), ('lampes', 6), ('zebres', 20)): n, d = T[k]; N[k] = [n, mets(brut[O + d:O + d + max(1, n) * oct])]
    N.update(ponts=neufs, gardes=gardes, tuiles=TU); j = json.dumps(N, ensure_ascii=False, separators=(',', ':')).encode(); j += b' ' * (-len(j) % 4)
    open(ICI + ident + '.bin.gz', 'wb').write(gzip.compress(struct.pack('<I', len(j)) + j + b''.join(blocs), 9, mtime=0))
    print(ident, len(L0), 'pieces ->', len(neufs), 'bridges'); [print('  ', p['n'], p['t'], p['l'], p['y'], sum(round(LineString(q['p']).length) for q in gardes if q['k'] == i), 'm of parapet') for i, p in enumerate(neufs)]; print('   quays', round(sum(LineString(q['p']).length for q in gardes if q['k'] < 0)), 'm ;', sum(len(t['i']) // 3 for t in tuiles), 'triangles')

for v in sys.argv[1:] or ['luxembourg', 'paris']: ponts(v)
