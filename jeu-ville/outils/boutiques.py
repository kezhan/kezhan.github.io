#!/usr/bin/env python3
"""The real shops of the two cities: where they stand and what kind they are. Never their names: no brand on the screens of the games.
  PYTHONPATH=/tmp/py python3 jeu-ville/outils/boutiques.py paris DIR        (one minute) writes DIR/paris-boutiques.json: [[x, z, kind], …]
Same centres and metres as fabriquer.py. Data: Overture Maps, places (CDLA Permissive 2.0)."""
import sys, os, json, math, collections, concurrent.futures as F
R = os.path.dirname(os.path.abspath(__file__)); source = open(R + '/../../outils-jeux/lieux/extraire.py', encoding='utf8').read().rsplit('\nmain()', 1)[0]; exec(compile(source, 'extraire.py', 'exec'))
LIEUX = {'luxembourg': (6.1215, 49.6065, 6.1390, 49.6148), 'paris': (2.3300, 48.8515, 2.3540, 48.8630)}
LIEUX.update({k: tuple(v['cadre']) for k, v in json.load(open(os.path.dirname(os.path.abspath(__file__)) + '/villes.json')).items() if 'cadre' in v})       # the cities that came later: their box is in villes.json
nom = sys.argv[1]; B = LIEUX[nom]; version = sorted(lister('release/', 'dossier'))[-1]; X0, Z0 = (B[0] + B[2]) / 2, (B[1] + B[3]) / 2; kx = 111320 * math.cos(math.radians(Z0)); L = lister(version + 'theme=places/type=place/')
with F.ThreadPoolExecutor(12) as e: T = [x for l in e.map(lambda q: lire(q[0], q[1], B), L) for x in l]
vus = collections.Counter(); r = []
for g, p in T:
    t = p.get('taxonomy') or {}; c = t.get('primary') or p.get('basic_category') or ''; vus[c] += 1
    if (p.get('confidence') or 0) >= .6: r.append([round((g.x - X0) * kx, 1), round((Z0 - g.y) * 111195, 1), c])
json.dump({'source': 'Overture Maps ' + version.split('/')[1], 'l': r}, open(f'{sys.argv[2]}/{nom}-boutiques.json', 'w'), separators=(',', ':')); print(nom, len(T), len(r), vus.most_common(90))
