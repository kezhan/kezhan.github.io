#!/usr/bin/env python3
"""The whole city around the one we walk in, for the large map: rivers, parks, main roads, in the same metres and from the same centre as the 3D city.
  PYTHONPATH=/tmp/py python3 jeu-ville/outils/grandeville.py paris        (some minutes) writes jeu-ville/villes/paris-plan.json
{ eau: [[x, z, …] …], vert: […], bati: … , rues: [[width, x, z, …] …] }, whole numbers of 2 m. Data: Overture Maps, (c) OpenStreetMap contributors, ODbL."""
import sys, os, json, math, concurrent.futures as F
from shapely.geometry import box; from shapely.ops import unary_union, linemerge
R = os.path.dirname(os.path.abspath(__file__)); source = open(R + '/../../outils-jeux/lieux/extraire.py', encoding='utf8').read().rsplit('\nmain()', 1)[0]; exec(compile(source, 'extraire.py', 'exec'))
LIEUX = {'luxembourg': ((6.1215, 49.6065, 6.1390, 49.6148), (6.085, 49.585, 6.185, 49.640)), 'paris': ((2.3300, 48.8515, 2.3540, 48.8630), (2.215, 48.810, 2.425, 48.908))}
LIEUX.update({k: (tuple(v['cadre']), tuple(v['grand'])) for k, v in json.load(open(os.path.dirname(os.path.abspath(__file__)) + '/villes.json')).items() if 'grand' in v})       # the cities that came later
nom = sys.argv[1]; b, B = LIEUX[nom]; version = sorted(lister('release/', 'dossier'))[-1]; X0, Z0 = (b[0] + b[2]) / 2, (b[1] + b[3]) / 2; kx = 111320 * math.cos(math.radians(Z0)); cadre = box(*B); G = 1 / 111195
def tout(t, garde):
    with F.ThreadPoolExecutor(10) as e: return [x for l in e.map(lambda q: [y for y in lire(q[0], q[1], B) if garde(*y)], lister(version + 'theme=' + t + '/')) for x in l]
pt = lambda c: (round((c[0] - X0) * kx / 2), round((Z0 - c[1]) * 111195 / 2)); plat = lambda l: [v for i, c in enumerate(l) if not i or pt(c) != pt(l[i - 1]) for v in pt(c)]
def zones(l, aire, simple):      # in square metres and metres
    u = unary_union([g.intersection(cadre).buffer(0) for g in l]); r = []
    for p in getattr(u, 'geoms', [u]):
        if p.geom_type == 'Polygon' and p.area / G / G * math.cos(math.radians(Z0)) > aire: q = p.simplify(simple * G); r.append([plat(q.exterior.coords)] + [plat(h.coords) for h in q.interiors if box(*h.bounds).area / G / G > aire * 2])
    return r
eau = tout('base/type=water', lambda g, p: 'Polygon' in g.geom_type); vert = tout('base/type=land_use', lambda g, p: 'Polygon' in g.geom_type and (p.get('class') in ('park', 'garden', 'cemetery', 'recreation_ground', 'nature_reserve') or p.get('subtype') == 'park')) + tout('base/type=land', lambda g, p: 'Polygon' in g.geom_type and p.get('subtype') in ('forest',))
L = {'motorway': 5, 'trunk': 5, 'primary': 4, 'secondary': 3, 'tertiary': 2}; r = tout('transportation/type=segment', lambda g, p: p.get('class') in L and g.geom_type == 'LineString'); rues = []
for c, w in L.items():
    m = linemerge([g for g, p in r if p['class'] == c]); m = getattr(m, 'geoms', [m])
    for g in m:
        g = g.simplify(7 * G)
        if g.length / G > (30 if w > 2 else 120): rues.append([w] + plat(g.coords))
q = {'source': 'Overture Maps ' + version.split('/')[1] + ', © OpenStreetMap contributors, ODbL', 'cadre': [*pt((B[0], B[3])), *pt((B[2], B[1]))], 'eau': zones([g for g, _ in eau], 2500, 5), 'vert': zones([g for g, _ in vert], 9000 if nom == 'paris' else 5000, 9), 'rues': rues}
s = json.dumps(q, separators=(',', ':'), ensure_ascii=False); open(f'{R}/../villes/{nom}-plan.json', 'w').write(s); print(nom, len(s) // 1000, 'KB', {k: len(v) for k, v in q.items() if k != 'source'})
