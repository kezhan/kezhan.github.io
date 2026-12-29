#!/usr/bin/env python3
"""Makes jeu-zoom/cartes.js: the true outlines behind the big zoom.
   python3 jeu-zoom/outils/cartes.py FOLDER      (pip install shapely ; FOLDER holds the files below, not kept in the repository)
Natural Earth, public domain (github.com/nvkelso/natural-earth-vector, geojson/): ne_50m_admin_0_countries, ne_10m_admin_0_countries,
ne_10m_rivers_lake_centerlines, ne_10m_urban_areas, ne_10m_populated_places. Plate boundaries: PB2002_boundaries.json, Peter Bird 2003 and
Hugo Ahlenius, ODC-BY (github.com/fraxen/tectonicplates). A line is [lon, lat, dlon, dlat…] in thousandths of a degree."""
import json, os, sys
from shapely.geometry import shape, box, Point
from shapely.ops import unary_union
D, OUT = sys.argv[1], os.path.join(os.path.dirname(__file__), '..', 'cartes.js')
lire = lambda n: json.load(open(os.path.join(D, n + '.json')))['features']
def ligne(c):
    o, a, b = [], 0, 0
    for p in c:
        x, y = round(p[0] * 1000), round(p[1] * 1000)
        if o and x == a and y == b: continue
        o += [x - a, y - b] if o else [x, y]; a, b = x, y
    return o
def morceaux(g): return [g] if g.geom_type in ('Polygon', 'LineString') else [p for p in getattr(g, 'geoms', []) if p.geom_type in ('Polygon', 'LineString')]
FIN = {'LUX': .0015, 'FRA': .005, 'BEL': .004, 'DEU': .005, 'NLD': .008, 'CHE': .008}
pays, fin = [], {f['properties']['ADM0_A3']: f for f in lire('ne_10m_admin_0_countries')}
NOMS = {'CHN': ['Chine', 'China'], 'USA': ['États-Unis', 'United States'], 'CZE': ['Tchéquie', 'Czechia'], 'COD': ['Congo (Kinshasa)', 'Congo (Kinshasa)'], 'COG': ['Congo (Brazzaville)', 'Congo (Brazzaville)']}
METRO = box(-6, 41, 10, 52)
# the borders the United Nations recognise: the source draws who holds the ground (Crimea, the north of Cyprus, Somaliland)
MONDE = lire('ne_50m_admin_0_countries'); G = {f['properties']['ADM0_A3']: shape(f['geometry']) for f in MONDE}
crimee = [k for k in morceaux(G['RUS']) if box(32, 44, 37, 46.5).contains(k)]; G['RUS'] = unary_union([k for k in morceaux(G['RUS']) if k not in crimee]); G['UKR'] = unary_union([G['UKR']] + [k.buffer(.01) for k in crimee])
for petit, grand in (('CYN', 'CYP'), ('SOL', 'SOM')): G[grand] = unary_union([G[grand].buffer(.02), G.pop(petit).buffer(.02)])
for f in MONDE:
    p = f['properties']; a = p['ADM0_A3']; tol = FIN.get(a, .06)
    if a not in G: continue
    g = G[a]
    if a in FIN:
        d = shape(fin[a]['geometry']); g = d if a != 'FRA' else unary_union([d.intersection(METRO), g.difference(METRO)])
    if a in ('KAS', 'HMD'): continue
    q = []
    for k in morceaux(g):
        t = .06 if a == 'FRA' and not METRO.intersects(k) else tol
        if k.area < (.0004 if a in FIN and t < .02 else .02 if a not in ('MCO', 'VAT', 'SMR', 'AND', 'LIE', 'MLT') else 0): continue
        s = k.simplify(t if a not in ('MCO', 'VAT', 'SMR', 'AND', 'LIE') else .002)
        for t in morceaux(s): q.append(ligne(t.exterior.coords))
    if not q: continue
    big = max(morceaux(g), key=lambda k: k.area); c = big.representative_point() if a not in ('FRA',) else Point(2.6, 46.6)
    pays.append([a, NOMS.get(a, [p['NAME_FR']])[0][:1].upper() + NOMS.get(a, [p['NAME_FR']])[0][1:].replace("'", '’'), NOMS.get(a, [0, p['NAME_EN']])[1], round(p['LABEL_X'], 2), round(p['LABEL_Y'], 2), int(p['LABELRANK']), sorted(q, key=len, reverse=True)])
FEN, riv = box(-5, 42, 14, 54), []
GARDE = {'Seine': 'La Seine', 'Marne': 'La Marne', 'Loire': 'La Loire', 'Rhône': 'Le Rhône', 'Rhein': 'Le Rhin', 'Rhin': 'Le Rhin', 'Rhine': 'Le Rhin', 'Moselle': 'La Moselle', 'Mosel': 'La Moselle', 'Meuse': 'La Meuse', 'Maas': 'La Meuse', 'Garonne': 'La Garonne', 'Dordogne': 'La Dordogne', 'Oise': 'L’Oise', 'Yonne': 'L’Yonne', 'Saône': 'La Saône', 'Donau': 'Le Danube', 'Danube': 'Le Danube', 'Main': 'Le Main', 'Aisne': 'L’Aisne', 'Elbe': 'L’Elbe', 'Sûre': 'La Sûre', 'Our': 'L’Our'}
for f in lire('ne_10m_rivers_lake_centerlines'):
    p = f['properties']; n = p.get('name') or ''
    if not f['geometry']: continue
    g = shape(f['geometry']).intersection(FEN)
    if g.is_empty or (n not in GARDE and (p['scalerank'] or 99) > 8): continue
    for k in morceaux(g.simplify(.008)): riv.append(ligne(k.coords))
villes = []
for f in lire('ne_10m_populated_places'):
    p = f['properties']; x, y = p['LONGITUDE'], p['LATITUDE']; r = p['SCALERANK']; cap = p['ADM0CAP'] == 1
    eu = -5 < x < 14 and 42 < y < 54; pres = 1.5 < x < 9 and 47.5 < y < 51.5
    if not ((cap and (p['POP_MAX'] > 2e6 or eu)) or r <= 1 or (eu and r <= 6) or (pres and r <= 10)): continue
    villes.append([p['NAME_FR'] or p['NAME'], p['NAME_EN'] or p['NAME'], round(y, 3), round(x, 3), 0 if cap else r, round(p['POP_MAX'] / 1000)])
villes.sort(key=lambda v: (v[4], -v[5])); vus = set(); villes = [v for v in villes if not (v[0] in vus or vus.add(v[0]))]
PRES, bati = [Point(2.342, 48.857).buffer(1.6), Point(6.13, 49.61).buffer(1.2)], []
for f in lire('ne_10m_urban_areas'):
    g = shape(f['geometry'])
    if not any(z.intersects(g) for z in PRES): continue
    for k in morceaux(g):
        if k.area > .0012: bati += [ligne(t.exterior.coords) for t in morceaux(k.simplify(.006)) if t.area > .001]
plaques = []
for f in lire('PB2002_boundaries'):
    for k in morceaux(shape(f['geometry']).simplify(.22)): plaques.append(ligne([(round(a, 2), round(b, 2)) for a, b in k.coords]))
j = lambda v: json.dumps(v, ensure_ascii=False, separators=(',', ':'))
open(OUT, 'w').write('/* Made by outils/cartes.py: do not edit. Natural Earth (public domain) ; plates: Bird 2003, Ahlenius (ODC-BY). */\nexport const PAYS = %s;\nexport const FLEUVES = %s;\nexport const VILLES = %s;\nexport const BATI = %s;\nexport const PLAQUES = %s;\n' % tuple(map(j, ([p[:2] + p[3:] for p in pays], riv, [v[:1] + v[2:] for v in villes], bati, plaques))))
print(os.path.getsize(OUT), len(pays), len(riv), len(villes), len(bati), len(plaques), [len(j(v)) for v in (pays, riv, villes, bati, plaques)])
# every known volcano that has erupted since the last ice age: the dots of the « Volcans » layer (Smithsonian, Global Volcanism Program, copy published by plotly/datasets, volcano_db.csv)
import csv
S = os.path.join(sys.argv[1], 'v.csv'); pts = []
for r in csv.DictReader(open(S, encoding='utf-8', errors='replace')):
    if r['Status'] in ('Uncertain', 'Holocene?', 'Pleistocene', 'Pleistocene-Fumarol'): continue
    pts.append([round(float(r['Longitude']) * 100), round(float(r['Latitude']) * 100)])
pts.sort(); plat = [n for p in pts for n in p]
open(OUT.replace('cartes.js', 'volcans.js'), 'w').write('/* Made by outils/cartes.py: do not edit. lon, lat in hundredths of a degree ; Global Volcanism Program, Smithsonian. */\nexport const TOUS = %s;\n' % j(plat))
print(len(pts), 'volcanoes')
# the English names, for the translation (joueurs/textes/en/)
noms = {}
for p in pays: noms.setdefault(p[1], p[2])
for v in villes: noms.setdefault(v[0], v[1])
open(os.path.join(os.path.dirname(OUT), '..', 'joueurs', 'textes', 'en', 'noms-cartes.js'), 'w').write('/* Made by jeu-zoom/outils/cartes.py: the countries and the towns of the map, in English. Do not edit. */\nLangues.textes(\'en\', \'noms-cartes\', {\n' + ',\n'.join('  %s: %s' % (j(a.replace("'", '’')), j(b)) for a, b in sorted(noms.items())) + '\n}, { sources: [\'jeu-zoom/cartes.js\'], pages: [], composes: [\'.\'], pareil: %s });\n' % j([a for a, b in sorted(noms.items()) if a == b]))
