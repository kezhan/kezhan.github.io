#!/usr/bin/env python3
"""The buildings of a city whose mappers described the roofs one by one (Beijing: every hall of the Forbidden City has its eaves, its terrace and its stairs on OpenStreetMap).
Called by fabriquer.py when villes.json says "batir": "orient". Nothing is run here.

What is true: the outline of each piece, its height, the shape, the direction and the colour of its roof, stone or wood: all written by the mappers (ODbL).
What is ours, and must never be told as a fact: the houses nobody described (a low grey house with a tiled roof in a lane, a plain block elsewhere, a common height),
the place of the passages through the gates (their number is the true one), the drawing of the walls.

A terrace is a floor one walks on, its stairs are slopes: both go to the page as decks, like bridges (sol.js), so that a child climbs to the great hall by the true stairs."""
import math
import numpy as np
from shapely.geometry import Polygon, LineString, Point, box
from shapely.ops import unary_union
from shapely.strtree import STRtree
from shapely import affinity

ROUGE, HALLE, TUILE, MARBRE, BRIQUE, MODERNE, PLAT = 11, 12, 13, 14, 15, 16, 6      # the new ones are drawn by monde.js
VOIES = dict(trunk=15, primary=11, secondary=10, tertiary=8, residential=6.5, unclassified=6.5, living_street=6)
JAUNE, GRIS_TUILE, ROUGE_MUR, BOIS, BLANC, PIERRE_GRISE, BRIQUE_GRISE = (236, 168, 52), (112, 116, 120), (164, 52, 40), (158, 44, 34), (236, 232, 222), (150, 154, 158), (150, 150, 148)
_nuance = __import__('random').Random(7)
def gris(c, a, b): k = _nuance.uniform(a, b); return tuple(int(x * k) for x in c)      # one shade for a whole house: lighter or darker, never greener
# the gates one walks through: how many passages (true), and which way they run (z: north-south)
PORTES = {'天安门': (5, 'z'), '端门': (5, 'z'), '午门': (3, 'z'), '神武门': (3, 'z'), '东华门': (3, 'x'), '西华门': (3, 'x')}


def couleur(c, defaut):
    if not c or not c.startswith('#') or len(c) != 7: return defaut
    r, g, b = (int(c[i:i + 2], 16) for i in (1, 3, 5)); return JAUNE if (r, g, b) == (251, 153, 77) else (r, g, b)


def rect(P):
    """centre, long axis, half-length, short axis, half-width of the smallest rectangle around P"""
    r = list(P.minimum_rotated_rectangle.exterior.coords)[:4]
    if len(r) < 4: c = P.centroid; return (c.x, c.y), (1, 0), 1, (0, 1), 1
    c = (sum(p[0] for p in r) / 4, sum(p[1] for p in r) / 4); a, b = math.dist(r[0], r[1]), math.dist(r[1], r[2]); e1 = ((r[1][0] - r[0][0]) / (a or 1), (r[1][1] - r[0][1]) / (a or 1)); e2 = ((r[2][0] - r[1][0]) / (b or 1), (r[2][1] - r[1][1]) / (b or 1))
    return (c, e1, a / 2, e2, b / 2) if a >= b else (c, e2, b / 2, e1, a / 2)


def batir(o):
    V, D, W, H, base, sol, dans, hasard, over, tuile, face, tri, empreintes, noms = (o[k] for k in 'V D W H base sol dans hasard over tuile face tri empreintes noms'.split())
    stats = dict(pieces=0, maisons=0, blocs=0, terrasses=0, escaliers=0, percees=0); cotes = []
    polys = lambda g: [q for q in getattr(g, 'geoms', [g]) if q.geom_type == 'Polygon' and q.area > .05]
    anneaux = lambda P: [list(P.exterior.coords)[:-1]] + [list(r.coords)[:-1] for r in P.interiors]

    def plat(P, y, style, t, T=None, v=0):
        for q in polys(P):
            R = anneaux(q); Tq = T or tuile(q.centroid.x, q.centroid.y); ids = face(Tq, [(x, y, z, 0, v) for r in R for x, z in r], style, t); Tq['i'] += [ids[i] for i in tri(R[0], R[1:]).ravel()]

    def murs(P, y0, y1, style, t, v0, T=None, travee=3.0, ht=None):
        """walls around P from y0 up to y1, or up to ht(x, z) when the roof leans on them ; v counts the metres above v0"""
        for q in polys(P):
            Tq = T or tuile(q.centroid.x, q.centroid.y)
            for r in anneaux(q):
                for a, b in zip(r, r[1:] + r[:1]):
                    L = math.dist(a, b)
                    if L < .05: continue
                    ya, yb = (ht(*a), ht(*b)) if ht else (y1, y1)
                    if max(ya, yb) - y0 < .04: continue
                    m = max(1, round(L / travee)) if L > travee * .6 else 0; ids = face(Tq, [(a[0], y0, a[1], 0, y0 - v0), (b[0], y0, b[1], m, y0 - v0), (b[0], yb, b[1], m, yb - v0), (a[0], ya, a[1], 0, ya - v0)], style, t); Tq['i'] += [ids[0], ids[2], ids[1], ids[0], ids[3], ids[2]]

    def toit(P, y1, th, forme, td, to, style, t, T):
        """the roof as pieces that each lean one way ; returns the height of the roof above any point of the outline"""
        c, e1, a, e2, b = rect(P); loc = lambda x, z: ((x - c[0]) * e1[0] + (z - c[1]) * e1[1], (x - c[0]) * e2[0] + (z - c[1]) * e2[1]); glo = lambda s, q: (c[0] + e1[0] * s + e2[0] * q, c[1] + e1[1] * s + e2[1] * q)
        if forme == 'gabled' and to == 'across': e1, a, e2, b = e2, b, e1, a
        if forme == 'skillion':
            d = (math.sin(math.radians(td or 0)), -math.cos(math.radians(td or 0))); S = [x * d[0] + z * d[1] for x, z in P.exterior.coords]; s0, s1 = min(S), max(S); L = max(s1 - s0, .01); pieces = [(P, lambda x, z: th * (s1 - (x * d[0] + z * d[1])) / L, d)]
        elif forme == 'gabled':
            G = 4 * max(a, b) + 9; pieces = [(P.intersection(Polygon([glo(-G, 0), glo(G, 0), glo(G, k * G), glo(-G, k * G)])), lambda x, z, k=k: th * max(0, 1 - abs(loc(x, z)[1]) / b), (e2[0] * k, e2[1] * k)) for k in (1, -1)]
        else:
            r = b if forme == 'hipped' else a; pieces = []      # hipped: a ridge ; pyramidal: a point
            for k in (1, -1):
                pieces.append((P.intersection(Polygon([glo(-a, k * b), glo(a, k * b), glo(a - r, 0), glo(-a + r, 0)]).buffer(0)), lambda x, z: th * max(0, 1 - abs(loc(x, z)[1]) / b), (e2[0] * k, e2[1] * k)))
                pieces.append((P.intersection(Polygon([glo(k * a, -b), glo(k * a, b), glo(k * (a - r), 0)]).buffer(0)), lambda x, z, r=r: th * max(0, (a - abs(loc(x, z)[0])) / r), (e1[0] * k, e1[1] * k)))
        for Q, f, d in pieces:
            for q in polys(Q):
                R = anneaux(q); e = (-d[1], d[0]); U = [x * e[0] + z * e[1] for x, z in R[0]]; Vv = [-(x * d[0] + z * d[1]) for x, z in R[0]]; u0, v0 = min(U), min(Vv); k = min(1, 300 / ((max(U) - u0) / .5 + 1))
                ids = face(T, [(x, y1 + f(x, z), z, (x * e[0] + z * e[1] - u0) / .5 * k, -(x * d[0] + z * d[1]) - v0) for r in R for x, z in r], style, t); T['i'] += [ids[i] for i in tri(R[0], R[1:]).ravel()]
        def ht(x, z):
            p = Point(x, z); m = None
            for Q, f, d in pieces:
                if not Q.is_empty and Q.distance(p) < .02: v = f(x, z); m = v if m is None else max(m, v)
            return y1 + (m or 0)
        return ht

    # ---------- the pieces: who stands on what
    entiers = [(p, b) for p, b in over if not b.get('part') and not p.is_empty]; morceaux = [(p, b) for p, b in over if b.get('part') and not p.is_empty and p.area > .5]; arbre = STRtree([p for p, _ in morceaux])
    douve = [Polygon(e['p'], e.get('trous')).buffer(0) for e in D['eau'] if e.get('c') == 'moat']; palais = [e.convex_hull for e in douve]      # inside the moat: the palace
    jardins = [box(*r) for r in V.get('imperial', [])]; imperial = lambda p: any(z.contains(p) for z in palais + jardins)
    ponts, cases, peindre, fermer = [], [], [], []
    def pont(P, y0, y1=None, d=None):
        for q in polys(P):
            q = q.simplify(.15); r = [[round(x, 1), round(z, 1)] for x, z in list(q.exterior.coords)[:-1]]
            if y1 is None: ponts.append(dict(p=r, a=r[0], u=[1, 0], l=1, y=[round(y0 - base, 2)] * 2, c=0, n=None, P=q))
            else: S = [x * d[0] + z * d[1] for x, z in q.exterior.coords]; s0, s1 = min(S), max(S); ponts.append(dict(p=r, a=[round(d[0] * s0, 2), round(d[1] * s0, 2)], u=[round(d[0], 4), round(d[1], 4)], l=round(max(s1 - s0, .1), 2), y=[round(y0 - base, 2), round(y1 - base, 2)], c=0, n=None, P=q))

    COUCHES = ((0, .68, 1), (.68, .88, .72), (.88, 1, .38))
    def percer(P, bandes, y0, y1, ya, style, t, v0, T):
        """walls of P from y0 to y1, with passages open up to ya, narrower near the top like an arch ; bandes: [(line, width)]"""
        fin = lambda k: unary_union([l.buffer(w * k / 2, cap_style=2) for l, w in bandes]); sombre = tuple(int(x * .62) for x in t)
        for i, (k0, k1, large) in enumerate(COUCHES):
            S = fin(large); murs(P.difference(S), y0 + (ya - y0) * k0, y0 + (ya - y0) * k1, style, t, v0, T); plat((S.difference(fin(COUCHES[i + 1][2])) if i < 2 else S).intersection(P), y0 + (ya - y0) * k1, style, sombre, T)
        murs(P, ya, y1, style, t, v0, T)
        for l, w in bandes: cases.append((l.intersection(P.buffer(1.5)).buffer(w / 2, cap_style=2), 1)); stats['percees'] += 1
    def passage(p, large):
        """a line through the middle of p, across its long side"""
        cr, e1, a, e2, bb = rect(p); m = p.centroid; return (LineString([(m.x - e2[0] * 80, m.y - e2[1] * 80), (m.x + e2[0] * 80, m.y + e2[1] * 80)]), min(large, a))
    # a footpath of the map that goes through a building or a wall: there is a gate
    voies = unary_union([LineString(c['p']).buffer(VOIES[c['c']] / 2, cap_style=2) for c in D['chemins'] if c.get('c') in VOIES and len(c['p']) > 1] or [Point(1e6, 0).buffer(1)])      # where cars drive, as wide as fabriquer.py paints them
    sentes = [LineString(c['p']) for c in D['chemins'] if c.get('c') in ('footway', 'pedestrian', 'path', 'steps') and len(c['p']) > 1]; asentes = STRtree(sentes)
    def traverse(p, large=3.2):
        B = []; mince = p.buffer(-1.3).is_empty
        for i in asentes.query(p.buffer(1.5)):
            l = sentes[i]; d = l.intersection(p)
            if d.length > 1.2 and d.length < l.length - 1.5 and not p.contains(Point(l.coords[0])) | p.contains(Point(l.coords[-1])):
                for g in getattr(l.intersection(p.buffer(2.5)), 'geoms', [l.intersection(p.buffer(2.5))]):
                    if g.geom_type == 'LineString' and g.intersection(p).length > 1.2: B.append((g, min(large, max(1.6, p.area ** .5 * .45))))
            elif mince and l.length > 2:      # a path that stops at a thin wall: the gate is there
                for a, b in ((l.coords[0], l.coords[1]), (l.coords[-1], l.coords[-2])):
                    d = math.dist(a, b)
                    if d > .1 and p.distance(Point(a)) < 1.5: u = ((a[0] - b[0]) / d, (a[1] - b[1]) / d); B.append((LineString([(a[0] - u[0] * 2, a[1] - u[1] * 2), (a[0] + u[0] * 5, a[1] + u[1] * 5)]), 2.8))
        return B
    est_porte = lambda n: bool(n) and n.endswith('门') and n not in PORTES

    for E, b in entiers:
        if E.area < 4 or not dans(E.centroid.coords[0]): continue
        if E.geom_type != 'Polygon': E = max(E.geoms, key=lambda g: g.area)
        n = b.get('n'); c = E.representative_point(); pied = min(sol(*p) for p in list(E.exterior.coords)[::2]) - .3; T = tuile(c.x, c.y); imp = imperial(c)
        parts = [morceaux[i] for i in arbre.query(E) if morceaux[i][0].intersection(E).area > .6 * morceaux[i][0].area]
        if not parts: parts = [(E, b)] if b.get('h') or b.get('toit') or b.get('fm') else []
        if not parts:      # nobody described it: a house of the lanes, a hall of the palace, or a plain block
            if voies.intersects(E):      # the map draws the houses of a lane wider than the lane leaves room for: the street wins, cars must pass
                E = E.difference(voies); E = max(polys(E), key=lambda g: g.area, default=None)
                if E is None or E.area < 12: continue
            cr, e1, a, e2, bb = rect(E); plein = E.area > .7 * 4 * a * bb
            if imp or E.area < 320 and (b.get('e') or 1) <= 2 and not b.get('h'):
                hm = hasard.uniform(3.1, 3.7) if not imp else hasard.uniform(3.6, 4.6); th = min(2.6, max(1.1, bb * .55)) if plein else 0; st, t, tt = (ROUGE, ROUGE_MUR, JAUNE) if imp else (BRIQUE, gris(BRIQUE_GRISE, .9, 1.06), gris(GRIS_TUILE, .86, 1.08))
                B = (traverse(E, 2.6) or ([passage(E, 3)] if est_porte(n) else [])) if imp else []; Eo = E
                for l, w in B: Eo = Eo.difference(l.buffer(w / 2, cap_style=2)); cases.append((l.intersection(E.buffer(1.5)).buffer(w / 2, cap_style=2), 1)); stats['percees'] += 1
                if th: ht = toit(E.buffer(.45, join_style=2), pied + hm, th, 'gabled', 0, 'along', TUILE, tt, T); murs(Eo, pied, 0, st, t, pied, T, ht=lambda x, z: min(ht(x, z), pied + hm + th))
                else: murs(Eo, pied, pied + hm, st, t, pied, T); plat(E, pied + hm, TUILE, tt, T)
                stats['maisons'] += 1; haut = hm + th
            else:
                haut = b.get('h') or (b['e'] * 3.2 + 1.2 if b.get('e') else hasard.uniform(10, 17) if E.area > 500 else hasard.uniform(6, 10)); t = hasard.choice([(206, 200, 190), (190, 186, 180), (214, 206, 192), (184, 178, 170), (200, 190, 176)])
                murs(E, pied, pied + haut, MODERNE, t, pied, T); plat(E, pied + haut, PLAT, (168, 166, 162), T); stats['blocs'] += 1
            empreintes.append(E)
            if n: noms.setdefault(n, []).append((E, pied, haut))
            continue
        # ---------- a building described piece by piece
        corps = [(p, q) for p, q in parts if not q.get('toit') and not (q.get('min') or 0)]; sommet = 0; clos = []; porte = PORTES.get(n); dalles = []
        for p, q in parts:
            h = q.get('h') or (q['e'] * 3.2 + 1.2 if q.get('e') else 6); mn = q.get('min') or 0; forme = q.get('toit'); th = min(q.get('th') or 0, h - mn) if forme and forme != 'flat' else 0; fm = q.get('fm'); pierre = fm == 'stone'; sommet = max(sommet, h)
            if p.geom_type != 'Polygon': p = max(p.geoms, key=lambda g: g.area)
            if not forme and not mn:      # a body: it starts on top of the widest lower body that holds it (a hall on its terrace, a tower on its gate)
                sous = [q2.get('h') or 0 for p2, q2 in corps if q2 is not q and (q2.get('h') or 0) < h and p2.area > 1.1 * p.area and p2.intersection(p).area > .9 * p.area]; mn = max(sous, default=0)
            y0, y1 = pied + mn, pied + h - th; stats['pieces'] += 1
            if forme and forme != 'flat' and th > 0:
                tt = couleur(q.get('tc'), PIERRE_GRISE if pierre else GRIS_TUILE if q.get('tm') == 'slate' or not imp else JAUNE); escalier = pierre and forme == 'skillion'
                ht = toit(p, y1, th, forme, q.get('td'), q.get('to'), MARBRE if escalier else TUILE, BLANC if escalier else tt, T)
                st, t = (MARBRE, BLANC) if pierre else (HALLE, BOIS) if fm == 'wood' else (ROUGE, ROUGE_MUR)
                B = traverse(p) if not escalier and not mn and y1 - y0 > 2.6 and p.area < 2600 else []
                if not B and est_porte(n) and st == HALLE and not mn and p.area > 20 and y1 - y0 > 3.4: B = [passage(p, 4)]
                if B: percer(p, B, y0, y1, y0 + min(4.6, y1 - y0 - .4), st, t, y0, T); murs(p, y1, 0, st, t, y0, T, ht=ht)
                else: murs(p, y0, 0, st, t, y0, T, ht=ht)
                if mn > .5 and not escalier: plat(p, y0, ROUGE, (96, 44, 34), T)      # under the eaves
                if escalier:
                    d = (math.sin(math.radians(q.get('td') or 0)), -math.cos(math.radians(q.get('td') or 0))); pont(p.buffer(.6, join_style=2), y1 + th, y1, d); dalles.append(('e', p, y1 + th)); stats['escaliers'] += 1      # a little wider than drawn: no sliver of void between the stair and its terrace
                    for a2, b2 in zip(list(p.exterior.coords), list(p.exterior.coords)[1:]):      # the two sides of a stair are shut: nobody walks in under the steps
                        d2 = math.dist(a2, b2)
                        if d2 > .6 and abs((b2[0] - a2[0]) * d[0] + (b2[1] - a2[1]) * d[1]) > .75 * d2: cotes.append(LineString([a2, b2]).buffer(.7, cap_style=2))
                elif not mn and h - th > 1.2: clos.append(p)
            else:
                if pierre and h <= 9.6 and not (q.get('min') or 0) and imp and not porte and not traverse(p):      # a terrace, or the tier of one that stands on a wider tier: one walks on it
                    murs(p, y0, y1, MARBRE, BLANC, y0, T, travee=2.4); plat(p, y1, MARBRE, (226, 222, 212), T, v=-1); pont(p, y1); dalles.append(('t', p, y1)); stats['terrasses'] += 1
                else:
                    st, t = (ROUGE, couleur(q.get('fc'), ROUGE_MUR)) if fm == 'concrete' else (MARBRE, couleur(q.get('fc'), BLANC)) if pierre else (HALLE, BOIS) if fm == 'wood' or imp else (MODERNE, (204, 198, 188))
                    if q.get('fc') == '#778899': st, t = MARBRE, PIERRE_GRISE
                    if porte and fm == 'concrete' and p.area > .5 * E.area:      # the great gate: passages through its base
                        nb, sens = porte; cr, e1, a, e2, bb = rect(p); m = E.centroid; L = 2 * a; ecart = min(L * .13, 12); B = []
                        for k in range(nb):
                            dx = (k - nb // 2) * ecart; B.append((LineString([(m.x + dx, m.y - 80), (m.x + dx, m.y + 80)] if sens == 'z' else [(m.x - 80, m.y + dx), (m.x + 80, m.y + dx)]), 5.6 if k == nb // 2 else 4.4))
                        percer(p, B, y0, y1, pied + (7.5 if nb == 5 else 6.7), st, t, y0, T); plat(p, y1, PLAT, (176, 170, 160), T); clos.append(p)
                    elif y1 - y0 > 2.6 and p.area < 2600 and (traverse(p) or est_porte(n) and st == HALLE and p.area > 20 and y1 - y0 > 4):      # a gate: one walks through it
                        B = traverse(p) or [passage(p, 5)]; percer(p, B, y0, y1, y0 + min(4.6, y1 - y0 - .8), st, t, y0, T); plat(p, y1, PLAT if st != MARBRE else MARBRE, (176, 170, 160) if st != MARBRE else (226, 222, 212), T); clos.append(p)
                    else:
                        murs(p, y0, y1, st, t, y0, T, travee=3.6 if st == HALLE else 3.0); plat(p, y1, PLAT if st != MARBRE else MARBRE, (176, 170, 160) if st != MARBRE else (226, 222, 212), T)
                        if not mn or mn < 9.7: clos.append(p)
        # the edge of each terrace is a balustrade, open where a stair arrives
        marches = unary_union([p for k, p, y in dalles if k == 'e']) if any(k == 'e' for k, p, y in dalles) else None
        for k, p, y in dalles:
            if k != 't': continue
            L = p.exterior if marches is None else p.exterior.difference(marches.buffer(.1))
            for l in getattr(L, 'geoms', [L]):
                if l.geom_type not in ('LineString', 'LinearRing') or l.length < .8: continue      # a terrace without a stair keeps its whole ring
                r = list(l.coords)
                for a2, b2 in zip(r, r[1:]):
                    d2 = math.dist(a2, b2); fermer.append(LineString([a2, b2]).buffer(.55, cap_style=3))      # piece by piece: a ring would be filled whole
                    if d2 > .05: m = d2 / 1.5; ids = face(T, [(a2[0], y, a2[1], 0, 20), (b2[0], y, b2[1], m, 20), (b2[0], y + 1.05, b2[1], m, 21.05), (a2[0], y + 1.05, a2[1], 0, 21.05)], MARBRE, BLANC); T['i'] += [ids[0], ids[2], ids[1], ids[0], ids[3], ids[2]]
        if marches is not None: cases.append((marches, 1))
        if clos:
            U = unary_union(clos)
            for g in polys(U): empreintes.append(g)
            if n: noms.setdefault(n, []).append((max(polys(U), key=lambda g: g.area), pied, sommet))
    # ---------- the walls drawn as lines on the map (the courts of the palace): red, with a cap of tiles
    for p in D['points']:
        if p.get('c') != 'wall' or 'l' not in p or len(p['l']) < 2: continue
        L = LineString(p['l']).intersection(box(-W + 3, -H + 3, W - 3, H - 3)); L = L.difference(unary_union([sentes[i] for i in asentes.query(L)] or [Point(1e6, 0)]).buffer(1.7)).difference(voies)
        for l in getattr(L, 'geoms', [L]):
            if l.geom_type != 'LineString' or l.length < 2: continue
            M = l.buffer(.45, cap_style=2, join_style=2); c = l.interpolate(.5, normalized=True); imp = imperial(c); pied = sol(c.x, c.y) - .3; hm = 3.6 if imp else 2.6; T = tuile(c.x, c.y)
            for g in polys(M): murs(g, pied, pied + hm, ROUGE if imp else BRIQUE, ROUGE_MUR if imp else BRIQUE_GRISE, pied, T, travee=4); plat(g.buffer(.25, join_style=2), pied + hm, TUILE, JAUNE if imp else GRIS_TUILE, T); empreintes.append(g)
    # the small gates in those walls stay open: a wall must not shut a court for ever
    for f in fermer: cases.append((f, 0))
    for k, P in [(1, q['P'].buffer(-.6, join_style=2)) for q in ponts if q['y'][0] != q['y'][1]]: cases.append((P, 1))      # as wide as drawn
    for f in cotes: cases.append((f, 0))
    # the small bridges over a stream level with its banks: open, and painted
    for t in D['terrains']:
        if t.get('c') == 'bridge' and len(t['p']) > 2: P = Polygon(t['p']).buffer(0); cases.append((P.buffer(.6), 1)); peindre.append((P.buffer(.4), (226, 220, 206)))
    # the bridges over the moat or a lake: that water is dug and filled, so the bridge is a stone deck level with the banks (without it one walked on the bed, under the water)
    creuse = [Polygon(e['p'], e.get('trous')).buffer(0) for e in D['eau'] if e.get('c') in V.get('fleuve', ['river']) and len(e['p']) > 2]
    for t in D['terrains']:
        if t.get('c') != 'bridge' or len(t['p']) < 3: continue
        P = Polygon(t['p']).buffer(0); surleau = sum(P.intersection(e).area for e in creuse)
        if surleau < .3 * P.area: continue
        rive = sorted(sol(x, z) for x, z in list(P.buffer(3).exterior.coords) if not any(e.contains(Point(x, z)) for e in creuse)) or [V.get('niveau', 0) + .5]
        sec = [v for v in rive if v > V.get('niveau', 0) + .8] or rive; y1 = max(sec[len(sec) // 2], V.get('niveau', 0) + .5); c = P.representative_point(); T = tuile(c.x, c.y); print('   bridge over the moat', [round(v) for v in c.coords[0]], 'banks', [round(v - base, 1) for v in rive[::max(1, len(rive) // 6)]], 'deck', round(y1 - base, 1))
        murs(P, y1 - 3, y1, MARBRE, BLANC, y1 - 3, T, travee=2.4); plat(P, y1, MARBRE, (226, 222, 212), T, v=-1); n0 = len(ponts); pont(P.buffer(.6, join_style=2), y1); [q.update(rive=True) for q in ponts[n0:]]; stats['ponts'] = stats.get('ponts', 0) + 1; t['c'] = 'pont-fait'      # so that fabriquer.py does not build its own arched bridge on top
    print('  ', V['nom'], stats, len(ponts), 'decks')
    ponts.sort(key=lambda q: max(q['y']))      # the lowest first: where terraces stand one on another, sol.js then finds the one under the feet
    hauts = []      # what stands more than a step above its ground: a flat terrace whole, a stair from the place where it is that high
    for q in ponts:
        if q.pop('rive', None): continue      # a bridge between two banks is entered from its ends: shutting the ground around it would put an invisible wall across the street
        c = q['P'].representative_point(); t = sol(c.x, c.y) - base + 1.5; y = q['y']
        if min(y) > t: hauts.append(q['P'])
        elif max(y) > t and y[0] != y[1]:
            k = (t - y[0]) / (y[1] - y[0]); a, u, l = q['a'], q['u'], q['l']; m = (a[0] + u[0] * l * k, a[1] + u[1] * l * k); s = 1 if y[1] > y[0] else -1
            hauts.append(q['P'].intersection(Polygon([(m[0] - u[1] * 9000, m[1] + u[0] * 9000), (m[0] + u[1] * 9000, m[1] - u[0] * 9000), (m[0] + u[1] * 9000 + s * u[0] * 9000, m[1] - u[0] * 9000 + s * u[1] * 9000), (m[0] - u[1] * 9000 + s * u[0] * 9000, m[1] + u[0] * 9000 + s * u[1] * 9000)])))
    return dict(ponts=ponts, cases=cases, peindre=peindre, hauts=[h for h in hauts if not h.is_empty])
