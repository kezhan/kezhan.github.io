#!/usr/bin/env python3
"""Fabrique ../terres.js : les pays, leurs voisins et les morceaux du puzzle, en kilomètres vrais.
   python3 jeu-pays/outils/terres.py DOSSIER      (besoin de shapely)
DOSSIER contient les fichiers de Natural Earth (domaine public, naturalearthdata.com), dépôt nvkelso/natural-earth-vector, dossier geojson :
   c10.json = ne_10m_admin_0_countries, c50.json = ne_50m_admin_0_countries, r10.json = ne_10m_rivers_lake_centerlines, l10.json = ne_10m_lakes
Projection de Lambert, équivalente : à la même échelle, deux surfaces égales sur l'écran sont égales en vrai."""
import json, math, os, sys
from shapely.geometry import shape, Point, Polygon, MultiPolygon, box
from shapely.ops import transform, unary_union
from shapely.validation import make_valid

D = sys.argv[1]; lire = lambda f: json.load(open(os.path.join(D, f)))['features']
C10, C50, R10, L10 = lire('c10.json'), lire('c50.json'), lire('r10.json'), lire('l10.json')

def laea(lon0, lat0):
    a0, b0 = math.radians(lon0), math.radians(lat0)
    def f(x, y, z=None):
        try: return tuple(zip(*[un(p, q) for p, q in zip(x, y)]))
        except TypeError: return un(x, y)
    def un(x, y):
        a, b = math.radians(x) - a0, math.radians(y)
        k = math.sqrt(2 / max(1e-9, 1 + math.sin(b0) * math.sin(b) + math.cos(b0) * math.cos(b) * math.cos(a)))
        return 6371.007 * k * math.cos(b) * math.sin(a), -6371.007 * k * (math.cos(b0) * math.sin(b) - math.sin(b0) * math.cos(b) * math.cos(a))
    return f

def polys(g):
    if g.geom_type == 'Polygon': return [g]
    return [p for q in getattr(g, 'geoms', []) for p in polys(q)]
def pays(src, nom):
    return make_valid(shape(next(f for f in src if f['properties']['ADMIN'] == nom)['geometry']))
def trace(g, tol, mini=0, dec=1):      # un chemin SVG, au dixième de kilomètre ou moins
    s = ''; q = lambda v: ('%.*f' % (dec, v)).rstrip('0').rstrip('.') if dec else '%d' % round(v)
    for p in polys(g.simplify(tol)):
        if p.is_empty or p.area < mini: continue
        for r in [p.exterior] + [i for i in p.interiors if Polygon(i).area > max(mini, tol * tol * 12)]:
            s += 'M' + ' '.join(q(x) + ',' + q(y) for x, y in r.coords[:-1]) + 'z'
    return s
def ligne(g, tol, dec=1):
    s = ''
    for l in ([g] if g.geom_type == 'LineString' else [x for x in getattr(g, 'geoms', []) if x.geom_type == 'LineString']):
        s += 'M' + ' '.join('%.*f,%.*f' % (dec, x, dec, y) for x, y in l.simplify(tol).coords)
    return s

# nom, cadre (ouest, sud, est, nord) qui écarte les îles lointaines, tolérance, plus petite île gardée (km²), fleuves dessinés, lacs, capitale
PAYS = {
 'nl': ('Netherlands', (3, 50.5, 7.5, 54), .7, 12, ['Rhine', 'Rhein', 'Maas', 'Waal', 'Lek', 'Meuse', 'Nederrijn', 'IJssel'], ['IJsselmeer'], (4.9, 52.37)),
 'lu': ('Luxembourg', (5, 49, 7, 51), .5, 1, ['Moselle', 'Mosel', 'Sauer', 'Alzette', 'Sûre'], [], (6.13, 49.61)),
 'mc': ('Monaco', (7, 43, 8, 44), .02, 0, [], [], (7.42, 43.73)),
 'id': ('Indonesia', (94, -12, 142, 7), 6, 500, [], ['Danau Toba'], (106.83, -6.18)),
 'no': ('Norway', (4, 57, 32, 72), 3, 90, ['Glomma', 'Glåma'], ['Mjøsa'], (10.75, 59.91)),
 'is': ('Iceland', (-25, 63, -13, 67), 1.6, 20, ['Þjórsá', 'Thjórsá'], [], (-21.93, 64.15)),
 'ro': ('Romania', (20, 43, 30, 49), 3, 20, ['Danube', 'Dunărea', 'Donau', 'Olt', 'Mureș'], [], (26.10, 44.43)),
 'td': ('Chad', (13, 7, 25, 24), 5, 50, ['Chari', 'Logone'], ['Lake Chad', 'Lac Tchad'], (15.05, 12.11)),
 'au': ('Australia', (112, -44.5, 155, -9), 14, 900, ['Murray', 'Darling'], ['Lake Eyre North', 'Lake Torrens', 'Lake Gairdner'], (149.13, -35.31)),
 'nz': ('New Zealand', (166, -47.6, 179.5, -34), 3.5, 200, ['Waikato'], ['Lake Taupo'], (174.78, -41.29)),
 'sn': ('Senegal', (-18, 12, -11, 17), 2.5, 10, ['Sénégal', 'Senegal', 'Gambia', 'Gambie', 'Casamance'], [], (-17.45, 14.69)),
 'ml': ('Mali', (-13, 10, 5, 26), 5, 10, ['Niger', 'Sénégal', 'Senegal', 'Bani'], [], (-8.0, 12.65)),
 'ie': ('Ireland', (-11, 51, -5, 56), 2, 20, ['Shannon'], ['Lough Ree', 'Lough Derg'], (-6.26, 53.35)),
 'ci': ('Ivory Coast', (-9, 4, -2, 11), 3, 20, ['Bandama', 'Sassandra', 'Komoé'], ['Lac de Kossou', 'Lac de Buyo'], (-5.28, 6.82)),
 'dk': ('Denmark', (7, 54, 15.5, 58), 1.6, 25, [], [], (12.57, 55.68)),
 'ch': ('Switzerland', (5, 45, 11, 48), 1.4, 5, ['Rhine', 'Rhein', 'Rhône'], ['Lake Geneva', 'Bodensee'], (7.45, 46.95)),
 'co': ('Colombia', (-80, -5, -66, 13), 6, 60, ['Magdalena', 'Cauca'], [], (-74.08, 4.65)),
 'ec': ('Ecuador', (-82, -5.1, -75, 2), 4, 60, ['Napo'], [], (-78.51, -0.22)),
}
TUILES = {'nl': 'lu', 'no': 'is', 'td': 'ro', 'au': 'nz', 'ml': 'sn', 'ci': 'ie', 'co': 'ec'}
# les cartes des environs : centre, demi-largeur et demi-hauteur en km, source, tolérance, pays nommés
ENVIRONS = {'nl-lu': (5.6, 51.3, 420, 420, C10, 1.6), 'no-is': (-2, 64.5, 1500, 1200, C50, 6), 'sn-ml': (-6.5, 16.5, 1500, 1250, C50, 6),
            'ie-ci': (-3, 31, 2300, 3100, C50, 14), 'dk-ch': (9.5, 51.4, 760, 720, C50, 3), 'co-ec': (-74.5, 4, 1250, 1200, C50, 6)}

def puzzle(terre, part):
    """Des morceaux tous de la même surface : un diagramme de puissance dont on règle les poids. Le dernier est ce qui reste."""
    b = terre.bounds; n = max(1, math.ceil(terre.area / part - 1e-6)); cible = [part] * (n - 1) + [terre.area - part * (n - 1)]
    pas = math.sqrt(terre.area / 2600); pts = [(b[0] + pas * (i + .5), b[1] + pas * (j + .5)) for i in range(int((b[2] - b[0]) / pas) + 1) for j in range(int((b[3] - b[1]) / pas) + 1)]
    pts = [p for p in pts if terre.contains(Point(p))]; g = [pts[int((i + .5) * len(pts) / n)] for i in range(n)]
    for _ in range(40):      # des centres bien étalés
        l = [[] for _ in g]
        for p in pts: l[min(range(n), key=lambda i: (p[0] - g[i][0]) ** 2 + (p[1] - g[i][1]) ** 2)].append(p)
        g = [(sum(x for x, _ in q) / len(q), sum(y for _, y in q) / len(q)) if q else g[i] for i, q in enumerate(l)]
    # le petit reste va au bord, en bas
    k = max(range(n), key=lambda i: g[i][1]); g[k], g[-1] = g[-1], g[k]; w = [0.0] * n; G = 10 * max(b[2] - b[0], b[3] - b[1])
    def cellules():
        r = []
        for i in range(n):
            c = terre
            for j in range(n):
                if i == j: continue
                a, d = g[j][0] - g[i][0], g[j][1] - g[i][1]; L = math.hypot(a, d); a /= L; d /= L
                t = (L * L + w[i] - w[j]) / (2 * L); x, y = g[i][0] + a * t, g[i][1] + d * t
                c = c.intersection(Polygon([(x - d * G, y + a * G), (x + d * G, y - a * G), (x + d * G - a * G, y - a * G - d * G), (x - d * G - a * G, y + a * G - d * G)]))
                if c.is_empty: break
            r.append(c)
        return r
    for t in range(160):
        c = cellules(); e = [x.area - cible[i] for i, x in enumerate(c)]
        if max(map(abs, e)) < part * .012: break
        w = [w[i] - e[i] * (.55 if t < 60 else .3) for i in range(n)]
    print('   puzzle', n, 'morceaux, plus grand écart', round(max(map(abs, e)) / part * 100, 1), '%')
    return c

sortie, brut = {}, {}
for k, (nom, cadre, tol, mini, riv, lacs, cap) in PAYS.items():
    g = pays(C10, nom).intersection(box(*cadre)); ctr = g.centroid; P = laea(ctr.x, ctr.y); t = transform(P, g)
    eau = [transform(P, make_valid(shape(f['geometry'])).intersection(box(*cadre))) for f in L10 if f['properties']['name'] in lacs]
    eau = unary_union(eau).intersection(t) if eau else Polygon(); terre = unary_union([p for p in polys(t.difference(eau))])
    fl = [transform(P, shape(f['geometry']).intersection(g)) for f in R10 if f['geometry'] and f['properties'].get('name') in riv and shape(f['geometry']).intersects(g)]
    b = t.bounds; dec = 3 if k == 'mc' else 1 if k in ('nl', 'lu') else 0
    sortie[k] = {'d': trace(t, tol, mini, dec), 'eau': trace(eau, tol, 0, dec), 'fl': ''.join(ligne(x, tol, dec) for x in fl), 'b': [round(x, 3 if k == 'mc' else 1) for x in b], 'cap': [round(x, 3 if k == 'mc' else 1) for x in P(*cap)]}
    brut[k] = terre; print(k, 'terre', round(terre.area, 2), 'eau', round(eau.area), 'contour', len(sortie[k]['d']), 'fleuves', len(fl))
for grand, petit in TUILES.items():
    c = puzzle(brut[grand], brut[petit].area); c.sort(key=lambda x: (x.area < brut[petit].area * .97, round(-x.centroid.y / 60), x.centroid.x))
    sortie[grand]['tuiles'] = [trace(x, PAYS[grand][2], PAYS[grand][3], 1 if grand == 'nl' else 0) for x in c]; sortie[grand]['fois'] = round(brut[grand].area / brut[petit].area, 2)
env = {}
for k, (lon, lat, l, h, src, tol) in ENVIRONS.items():
    P = laea(lon, lat); cadre = box(-l, -h, l, h); v = {}
    for f in src:
        q = make_valid(shape(f['geometry'])); b = q.bounds
        if b[2] < lon - 60 or b[0] > lon + 60 or b[3] < lat - 45 or b[1] > lat + 45: continue
        q = make_valid(transform(P, q.intersection(box(lon - 60, lat - 45, lon + 60, min(88, lat + 45))))).intersection(cadre)
        d = trace(q, tol, tol * tol * 6, 0)
        if d: v[f['properties']['ISO_A2_EH']] = d
    env[k] = {'l': l, 'h': h, 'pays': v, 'cap': {x: [round(n) for n in P(*PAYS[x][6])] for x in k.split('-')}}; print(k, {a: len(b) for a, b in v.items()})
open(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'terres.js'), 'w').write(
 '/* Fabriqué par outils/terres.py : ne pas modifier à la main. Natural Earth, domaine public (naturalearthdata.com). Kilomètres, projection équivalente de Lambert, y vers le bas.\n'
 ' * pays : d le contour, eau les grands lacs, fl les fleuves, b le cadre, cap la capitale, tuiles : des morceaux aussi grands que l\'autre pays (le dernier est le reste), fois : combien de fois il y tient.\n'
 ' * environs : les voisins, à petite échelle ; frontières telles que Natural Earth les dessine, à titre indicatif. */\n'
 '(function (R) { var T = ' + json.dumps({'pays': sortie, 'environs': env}, separators=(',', ':'), ensure_ascii=False) + "; R.Terres = T; if (typeof module !== 'undefined' && module.exports) module.exports = T; })(typeof window !== 'undefined' ? window : globalThis);\n")
