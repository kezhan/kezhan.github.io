#!/usr/bin/env python3
"""What stands around Notre-Dame: the river, the island, its streets, bridges, houses and trees. Writes modeles/ile.bin.gz (one minute).

  pip install --target /tmp/py shapely pyarrow numpy ; export PYTHONPATH=/tmp/py
  python3 outils-jeux/lieux/extraire.py 2.3385,48.8495,2.3605,48.8585 cite.json      (the island and its banks)
  python3 outils-jeux/lieux/extraire.py 2.3240,48.8420,2.3760,48.8660 paris.json     (the roofs far away)
  python3 jeu-3d-notredame/outils/ile.py cite.json paris.json

Frame of the game: metres, 0 under the spire, x along the cathedral towards the apse, z towards its south side, y = 0 on the forecourt.
Everything is turned with the cathedral (tete['angle']). Outlines: OpenStreetMap / Overture (ODbL). A house without a measured height gets an ordinary Paris height (15 to 19 m): the page says so.
Houses are written as jeu-3d-tour/ville.js reads them (immeubles)."""
import json, math, sys, os, gzip, struct, random
import numpy as np
from shapely.geometry import Polygon, MultiPolygon, Point, LineString, box
from shapely.ops import unary_union
from shapely.prepared import prep
ICI = os.path.dirname(os.path.abspath(__file__)); C, A = json.load(open(sys.argv[1])), json.load(open(sys.argv[2])); random.seed(7)
nom = {b['n']: b for b in C['batiments'] if b.get('part') and b.get('n')}; s, n = (Polygon(nom[k]['p']).centroid for k in ('Tour Sud', 'Tour Nord'))
v = (s.x - n.x, s.y - n.y); l = math.hypot(*v); v = (v[0] / l, v[1] / l); u = (v[1], -v[0]); f = [b for b in C['batiments'] if b.get('h') == 96][0]['p']; f = (sum(q[0] for q in f) / len(f), sum(q[1] for q in f) / len(f))
kx, kz = 111320 * math.cos(math.radians(C['centre'][1])), 111195
def ici(p, D=C): x = p[0] + (D['centre'][0] - C['centre'][0]) * kx - f[0]; z = p[1] + (C['centre'][1] - D['centre'][1]) * kz - f[1]; return (x * u[0] + z * u[1], x * v[0] + z * v[1])
def poly(t, D=C):
    g = Polygon([ici(q, D) for q in t['p']], [[ici(q, D) for q in h] for h in t.get('trous', []) if len(h) > 2]); return g if g.is_valid else g.buffer(0)
def simples(g): return [x for x in getattr(g, 'geoms', [g]) if x.geom_type == 'Polygon' and x.area > .5]
PRES = 430; R = 800; cadre = Point(-40, 0).buffer(R, 24); T = C['terrains']
seine = unary_union([poly(t, A) for t in A['eau'] if t.get('c') == 'river']).intersection(cadre).simplify(.5); terre = cadre.difference(seine)
ponts = [(t.get('n') or '', poly(t)) for t in T if t.get('c') == 'bridge']; ponts = [(a, g) for a, g in ponts if g.area > 120 and g.intersection(seine).area > 90 and g.intersects(cadre)]
# one drawing per bridge: the same bridge can be drawn twice, named and not named
ponts.sort(key=lambda t: (t[0] == '', -t[1].area)); garde = []
for a, g in ponts:
    if all(g.intersection(h).area < .4 * g.area for _, h in garde): garde.append((a, g))
ponts = garde; tabliers = unary_union([g for _, g in ponts]).intersection(cadre)
LARGE = {'primary': 12, 'secondary': 11, 'tertiary': 9, 'residential': 6.5, 'unclassified': 6.5, 'living_street': 5, 'service': 3.6}
routes = unary_union([LineString([ici(q) for q in t['p']]).buffer(LARGE[t['c']] / 2, 4) for t in C['chemins'] if t.get('c') in LARGE and len(t['p']) > 1])
sol = unary_union([terre, tabliers]); bati = unary_union([poly(b) for b in C['batiments'] if not b.get('part')])
herbe = unary_union([poly(t) for t in T if t.get('c') in ('grass', 'flowerbed', 'garden', 'scrub', 'wood', 'hedge')]).difference(bati); parc = unary_union([poly(t) for t in T if t.get('c') in ('park', 'playground')])
grand = box(-190, -75, -60, 62); parvis = unary_union([poly(t) for t in T if t.get('c') in ('pedestrian', 'plaza')]).intersection(grand)
# the island itself is drawn whole, up to its western point
ile = max(simples(terre), key=lambda q: q.area * (1 if q.contains(Point(-90, 0)) else 0)).buffer(4)
couches = {}; reste = sol
for k, g in (('route', routes), ('herbe', herbe), ('parvis', parvis), ('sable', parc)): couches[k] = g.intersection(reste); reste = reste.difference(g)
couches['trottoir'] = reste; formes = {k: [[[[round(x, 1), round(z, 1)] for x, z in r.coords[:-1]] for r in [q.exterior, *q.interiors] if Polygon(r).area > 3] for q in simples(g.simplify(.35)) if q.area > 3] for k, g in couches.items()}
print({k: (len(l), sum(len(r) for q in l for r in q)) for k, l in formes.items()})
# houses, as ville.js reads them
bt, an, pts, dessines = [], [], [], []; emprise = unary_union([poly(b) for b in C['batiments'] if b.get('n') == 'Cathédrale Notre-Dame de Paris']).buffer(1.5)
GRAND = ('hospital', 'government', 'public', 'civic', 'church', 'cathedral', 'train_station', 'theatre', 'museum', 'chapel', 'courthouse')
def maison(g, h, mn, st, zinc):
    g = g.simplify(.45); 
    for q in simples(g):
        q = Polygon(q.exterior, [i for i in q.interiors if Polygon(i).area > 14]); d, ht = (0, 0)
        if zinc and q.area > 60 and h > 9:
            i = q.buffer(-1.9, join_style=2)
            if i.geom_type == 'Polygon' and len(i.exterior.coords) == len(q.exterior.coords) and all(math.dist(a, b) > 3.1 for r in [q.exterior, *q.interiors] for a, b in zip(r.coords, r.coords[1:])): d, ht = 1.7, 3.4
        H = h - ht; fl = max(1, round((H - mn) / 3.2)); rs = [q.exterior, *q.interiors]; bt.append([0, round(mn * 10), round(H * 10), round(ht * 10), round(d * 10), st, fl, random.randint(0, 255), len(rs)])
        for k, r in enumerate(rs):
            c = [(round(x * 10), round(z * 10)) for x, z in r.coords[:-1]]; a = sum(p[0] * o[1] - o[0] * p[1] for p, o in zip(c, c[1:] + c[:1]))
            if (a > 0) != (k == 0): c = c[::-1]
            an.append(len(c)); x = z = 0
            for p in c: pts.append((p[0] - x, p[1] - z)); x, z = p
parts = [(poly(b), b) for b in C['batiments'] if b.get('part') and b.get('h')]; nb = 0; hauts = []
for b in C['batiments']:
    if b.get('part') or len(b['p']) < 3: continue
    g = poly(b); c = g.centroid
    if g.is_empty or g.area < 25 or not cadre.contains(c) or emprise.contains(c) or b.get('n') == 'Sacristie' or g.difference(sol).area > .5 * g.area: continue
    d = math.hypot(c.x + 40, c.y); proches = d < PRES or ile.contains(c)
    if not proches or (d > 300 and g.area < 70): continue
    dessines.append(g)
    st = 2 if b.get('c') in GRAND or (b.get('n') and g.area > 2200) else 1 if random.random() < .04 else 0; h = b.get('h') or (b['e'] * 3.1 + 3 if b.get('e') else 4 if g.area < 45 else random.uniform(15, 19.5)); h = max(3, min(h, 34)); maison(g, h, 0, st, st == 0); nb += 1
    if d < 480:
        for q, p in parts:
            if p['h'] > h + 2 and g.contains(q.centroid) and p['h'] < 70 and q.area > 6: maison(q, p['h'], max(0, min(p.get('min') or 0, h - .5)), 2, False); hauts.append(p['h'])
print(nb, 'houses', len(hauts), 'higher parts', len(pts), 'corners')
# trees
B = []; vus = set(); bu = prep(bati.buffer(.6))
for t in C['points']:
    if t.get('c') != 'tree': continue
    x, z = ici(t['p']); k = (round(x / 3), round(z / 3))
    if not cadre.contains(Point(x, z)) or k in vus or bu.contains(Point(x, z)) or not sol.contains(Point(x, z)) or math.hypot(x + 40, z) > 430: continue
    vus.add(k); B.append((round(x * 10), round(z * 10), random.randint(70, 120)))
print(len(B), 'trees')
# the roofs far away: simple boxes
M = []; deja = prep(unary_union(dessines))
for b in A['batiments']:
    if b.get('part') or len(b['p']) < 3: continue
    g = poly(b, A)
    if g.is_empty: continue
    c = g.centroid; d = math.hypot(c.x + 40, c.y)
    if d < PRES - 5 or d > 1750 or g.area < (150 if d < 700 else 260 if d < 950 else 460) or ile.contains(c) or (d < PRES + 60 and deja.contains(c)): continue
    q = list(g.minimum_rotated_rectangle.exterior.coords); w, e = math.dist(q[0], q[1]), math.dist(q[1], q[2]); k = math.sqrt(g.area / (w * e)); h = min(b.get('h') or random.uniform(15, 21), 60)
    M.append((round(c.x * 10), round(c.y * 10), round(w * k * 10), round(e * k * 10), round(math.atan2(q[1][1] - q[0][1], q[1][0] - q[0][0]) * 1000), round(h * 10)))
print(len(M), 'far houses')
loin = unary_union([poly(t, A) for t in A['eau'] if t.get('c') == 'river']).difference(Point(-40, 0).buffer(R - 3, 24)).intersection(Point(-40, 0).buffer(2300)).simplify(4)
# where one can walk, by squares of half a metre: the ground and the bridges, without the houses ; the cathedral is taken off by mesures.js
X0, Z0, X1, Z1 = -215, -125, 125, 175; PAS = .5; W, H = int((X1 - X0) / PAS), int((Z1 - Z0) / PAS); ok = sol.buffer(-.8).intersection(box(X0 + 1, Z0 + 1, X1 - 1, Z1 - 1)).difference(unary_union([poly(b) for b in C['batiments'] if not b.get('part') and b.get('n') != 'Cathédrale Notre-Dame de Paris']).buffer(.45)); ok = prep(ok)
g = np.array([[ok.contains(Point(X0 + (i + .5) * PAS, Z0 + (j + .5) * PAS)) for i in range(W)] for j in range(H)], np.uint8); print('walk', g.mean())
ring = lambda l: [[round(x, 1), round(z, 1)] for x, z in l.coords[:-1]]
S = [[ring(q.exterior), *[ring(i) for i in q.interiors if Polygon(i).area > 30]] for q in simples(seine)]
tete = {'angle': round(math.atan2(u[1], u[0]), 5), 'origine': [C['centre'][0] + f[0] / kx, C['centre'][1] - f[1] / kz], 'rayon': R, 'formes': formes, 'seine': S, 'loin': [[ring(q.exterior), *[ring(i) for i in q.interiors]] for q in simples(loin)], 'ponts': [[a, ring(max(simples(g.simplify(.4)), key=lambda q: q.area).exterior)] for a, g in ponts], 'pas': [X0, Z0, PAS, W, H], 'source': C['source'], 'tableaux': {}}
print([p[0] for p in tete['ponts']])
D = {'bat': np.array(bt, '<i2'), 'anneaux': np.array(an, '<u2'), 'points': np.array(pts, '<i2'), 'arbres': np.array(B, '<i2'), 'maisons': np.array(M, '<i2'), 'marche': np.packbits(g.reshape(-1))}; corps = b''
for k, a in D.items():
    a = a.reshape(-1); b = a.tobytes(); tete['tableaux'][k] = [a.dtype.name, len(corps), len(a)]; corps += b + b'\0' * (-len(b) % 4)
t = json.dumps(tete, separators=(',', ':'), ensure_ascii=False).encode(); t += b' ' * (-(len(t) + 4) % 4); o = gzip.compress(struct.pack('<I', len(t)) + t + corps, 9, mtime=0); open(os.path.join(ICI, '../modeles/ile.bin.gz'), 'wb').write(o); print(len(o) // 1024, 'KB')
