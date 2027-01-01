#!/usr/bin/env python3
"""The real names of the streets, squares, bridges and quays of a city, and where they run.

  pip install --target /tmp/py shapely pyarrow ; export PYTHONPATH=/tmp/py
  python3 jeu-ville/outils/rues.py luxembourg & python3 jeu-ville/outils/rues.py paris ; wait       (one minute) writes jeu-ville/villes/ID-rues.json

{ source, r: [[name, [x, z, x, z, …], …more lines], …] } in metres, x = east, z = south: same centres as fabriquer.py. Real north is therefore -z.
Data: Overture Maps, © OpenStreetMap contributors, ODbL."""
import sys, os, json, math, collections, concurrent.futures as F
R = os.path.dirname(os.path.abspath(__file__)); source = open(R + '/../../outils-jeux/lieux/extraire.py', encoding='utf8').read().rsplit('\nmain()', 1)[0]; exec(compile(source, 'extraire.py', 'exec'))
import re
from shapely.geometry import LineString, MultiLineString
from shapely.ops import linemerge
LIEUX = {k: tuple(v['boite']) for k, v in json.load(open(R + '/villes.json', encoding='utf8')).items()}      # the box of each city: villes.json

SERVICE = re.compile(r'(?i)^(livraison|entr[ée]e|sortie|parking|acc[eè]ss?|desserte|rampe|escalators?|r[ée]sidence|\d)')
nom = sys.argv[1]; B = LIEUX[nom]; AUSSI = json.load(open(R + '/villes.json', encoding='utf8')).get(nom, {}).get('noms_aussi'); X0, Z0 = (B[0] + B[2]) / 2, (B[1] + B[3]) / 2; kz = 111195; kx = 111320 * math.cos(math.radians(Z0)); cadre = box(*B)
version = sorted(lister('release/', 'dossier'))[-1]; rues = collections.defaultdict(list); autres = collections.defaultdict(collections.Counter)
with F.ThreadPoolExecutor(12) as e: L = [x for l in e.map(lambda q: lire(q[0], q[1], B), lister(version + 'theme=transportation/type=segment/')) for x in l]
for g, p in L:
    n = (p.get('names') or {}).get('primary')
    if not n or p.get('subtype') != 'road': continue
    if nom not in ('paris', 'luxembourg') and SERVICE.match(n.strip()): continue      # « Livraison B1 », « Sortie P1-P2 » : the door of a car park is not the name of a street
    if AUSSI:      # a city whose names are not written in our letters: the name as the map gives it in another language, after the true one
        c = (p.get('names') or {}).get('common') or {}; c = dict(c) if not isinstance(c, dict) else c; a = c.get(AUSSI)
        if a and a != n: autres[n.strip()][a.strip()] += 1
    if any('is_tunnel' in (f.get('values') or []) for f in p.get('road_flags') or []) or nom not in ('paris', 'luxembourg') and sous(p): continue      # a street under the ground is not the one we stand in
    g = g.intersection(cadre)
    for l in getattr(g, 'geoms', [g]):
        if l.geom_type == 'LineString' and l.length > 0: rues[n.strip()].append(LineString([((c[0] - X0) * kx, (Z0 - c[1]) * kz) for c in l.coords]))
sortie = []
for n, l in sorted(rues.items()):
    m = linemerge(MultiLineString(l)) if len(l) > 1 else l[0]; m = m.simplify(1); q = [[round(v) for c in x.coords for v in c] for x in getattr(m, 'geoms', [m]) if x.length > 3]
    if q: sortie.append([n + (' · ' + autres[n].most_common(1)[0][0] if n in autres else ''), *q])
f = R + '/../villes/' + nom + '-rues.json'; json.dump({'source': 'Overture Maps ' + version.split('/')[1] + ', © OpenStreetMap contributors, ODbL', 'r': sortie}, open(f, 'w', encoding='utf8'), ensure_ascii=False, separators=(',', ':')); print(nom, len(sortie), os.path.getsize(f))
