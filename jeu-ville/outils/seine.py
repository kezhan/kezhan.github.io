#!/usr/bin/env python3
"""The Seine between the two districts of Paris, for the boat ride (jeu-ville/seine.js, ticket GR48): its true course, its two banks and its bridges, in metres from the centre of the city « paris » (x to the east, z to the south).
  python3 jeu-ville/outils/seine.py DIR      DIR keeps what was fetched (seine.pkl), so that a second run is quick. Needs pyarrow and shapely.
Writes jeu-ville/villes/seine.json { source, axe: [x, z, left bank, right bank, …] one point every 20 m going down with the stream (distances to the axis, in metres), ponts: [{ n, s, l, w }] name, metres from the start, length, width }.
Water: villes/paris-plan.json. Bridges: Overture Maps, (c) OpenStreetMap contributors, ODbL."""
import sys, os, json, math, pickle, concurrent.futures as F
from shapely.geometry import Polygon, LineString, Point
R = os.path.dirname(os.path.abspath(__file__)); DIR = sys.argv[1]; X0, Z0 = 2.342, 48.85725; kx = 111320 * math.cos(math.radians(Z0)); cache = DIR + '/seine.pkl'
if not os.path.exists(cache):
    exec(compile(open(R + '/../../outils-jeux/lieux/extraire.py', encoding='utf8').read().rsplit('\nmain()', 1)[0], 'extraire.py', 'exec')); B = (2.284, 48.850, 2.358, 48.868); v = sorted(lister('release/', 'dossier'))[-1]
    with F.ThreadPoolExecutor(10) as e: L = [x for l in e.map(lambda q: [y for y in lire(q[0], q[1], B) if y[0].geom_type == 'Polygon' and y[1].get('class') == 'bridge'], lister(v + 'theme=base/type=infrastructure/')) for x in l]
    pickle.dump((v, L), open(cache, 'wb'))
v, L = pickle.load(open(cache, 'rb')); m = lambda g: Polygon([((c[0] - X0) * kx, (Z0 - c[1]) * 111195) for c in g.exterior.coords])
eau = max(json.load(open(R + '/../villes/paris-plan.json', encoding='utf8'))['eau'], key=lambda w: Polygon(list(zip(w[0][::2], w[0][1::2]))).area); P = lambda l: [(l[i] * 2, l[i + 1] * 2) for i in range(0, len(l), 2)]; E = Polygon(P(eau[0]), [P(h) for h in eau[1:]]).buffer(0)
# the bridges one passes, going down ; the first guess of the way goes through their middles
NOMS = ['Pont au Change', 'Pont Neuf', 'Pont des Arts', 'Pont du Carrousel', 'Pont Royal', 'Passerelle Léopold-Sédar-Senghor', 'Pont de la Concorde', 'Pont Alexandre III', 'Pont des Invalides', 'Pont de l\'Alma', 'Passerelle Debilly', 'Pont d\'Iéna', 'Pont de Bir-Hakeim']
gros = lambda g: max(getattr(g, 'geoms', [g]), key=lambda q: q.area); ponts = []
for n in NOMS:
    g = max((m(g) for g, p in L if (p.get('names') or {}).get('primary') == n), key=lambda q: gros(q.intersection(E)).area); r = g.minimum_rotated_rectangle.exterior.coords; c = gros(g.intersection(E)).centroid; ponts.append((n, g, c, sorted((math.dist(r[0], r[1]), math.dist(r[1], r[2])))))
def pas(l, d): l = LineString(l); n = round(l.length / d); return [l.interpolate(l.length * i / n).coords[0] for i in range(n + 1)]
def travers(p, a, b):      # the two banks, straight across from p
    d = math.hypot(b[0] - a[0], b[1] - a[1]); u = (-(b[1] - a[1]) / d, (b[0] - a[0]) / d); c = LineString([(p[0] - u[0] * 260, p[1] - u[1] * 260), (p[0] + u[0] * 260, p[1] + u[1] * 260)]).intersection(E); q = min((q for q in getattr(c, 'geoms', [c]) if q.geom_type == 'LineString'), key=lambda q: q.distance(Point(p)))
    e = sorted((x[0] - p[0]) * u[0] + (x[1] - p[1]) * u[1] for x in (q.coords[0], q.coords[-1])); return u, e
A = pas([(p[2].x, p[2].y) for p in ponts], 20)
for tour in range(12):      # pull the way to the middle, then smooth it
    B_ = [];
    for i, p in enumerate(A): u, e = travers(p, A[max(0, i - 2)], A[min(len(A) - 1, i + 2)]); k = (e[0] + e[1]) / 2 * .6; B_.append((p[0] + u[0] * k, p[1] + u[1] * k))
    A = [B_[i] if i in (0, len(B_) - 1) else tuple(sum(B_[max(0, min(len(B_) - 1, i + j))][k] for j in range(-3, 4)) / 7 for k in (0, 1)) for i in range(len(B_))]; A = pas(A, 20)
axe = []; T = LineString(A)
for i, p in enumerate(A): u, e = travers(p, A[max(0, i - 2)], A[min(len(A) - 1, i + 2)]); axe += [round(p[0]), round(p[1]), round(e[0]), round(e[1])]      # u points to the right of someone who goes down: e[1] is the right bank
q = {'source': 'Overture Maps ' + v.split('/')[1] + ', © OpenStreetMap contributors, ODbL', 'long': round(T.length), 'axe': axe, 'ponts': [{'n': n.replace("'", '’'), 's': round(T.project(T.intersection(g).centroid if T.intersects(g) else c)), 'l': round(l[1]), 'w': round(l[0])} for n, g, c, l in ponts]}
open(R + '/../villes/seine.json', 'w', encoding='utf8').write(json.dumps(q, ensure_ascii=False, separators=(',', ':'))); assert travers(A[40], A[38], A[42])[0][1] < 0, 'going west, the right hand is the north'; print(q['long'], len(axe) // 4, 'points'); [print(p) for p in q['ponts']]; print(min(axe[2::4]), max(axe[2::4]), min(axe[3::4]), max(axe[3::4]), axe[:12], axe[-8:])
