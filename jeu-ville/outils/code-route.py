#!/usr/bin/env python3
"""What the map really knows about driving in the two cities: car parks, traffic lights, stop and give-way signs, one-way streets, speed limits, and what stands on the pavements (benches, bins, letter boxes…).

  pip install --target /tmp/py shapely pyarrow ; export PYTHONPATH=/tmp/py
  python3 jeu-ville/outils/code-route.py luxembourg DIR & python3 jeu-ville/outils/code-route.py paris DIR ; wait        (one minute) writes DIR/ID-code.json
  node jeu-ville/outils/code-route.mjs DIR            hangs them on the streets of the game: jeu-ville/villes/ID-code.json

Same places, same centres and same metres as fabriquer.py. Data: Overture Maps, © OpenStreetMap contributors, ODbL."""
import sys, os, json, math, re, collections, concurrent.futures as F
R = os.path.dirname(os.path.abspath(__file__)); sys.path.insert(0, R + '/../../outils-jeux/lieux')
source = open(R + '/../../outils-jeux/lieux/extraire.py', encoding='utf8').read().rsplit('\nmain()', 1)[0]; exec(compile(source, 'extraire.py', 'exec'))
LIEUX = {k: tuple(v['boite']) for k, v in json.load(open(R + '/villes.json', encoding='utf8')).items()}      # the box of each city: villes.json
MEUBLES = ('bench', 'waste_basket', 'recycling', 'post_box', 'fire_hydrant', 'bollard', 'bus_stop', 'drinking_water')      # what really stands on the pavement
version = sorted(lister('release/', 'dossier'))[-1]; sortie = {'source': 'Overture Maps ' + version.split('/')[1] + ', © OpenStreetMap contributors, ODbL'}


def prendre(t, B):
    a, b = t.split('/'); L = lister(version + 'theme=' + a + '/type=' + b + '/')
    with F.ThreadPoolExecutor(12) as e: return [x for l in e.map(lambda q: lire(q[0], q[1], B), L) for x in l]


for nom, B in [(sys.argv[1], LIEUX[sys.argv[1]])]:
    X0, Z0 = (B[0] + B[2]) / 2, (B[1] + B[3]) / 2; kz = 111195; kx = 111320 * math.cos(math.radians(Z0)); vus = collections.Counter()
    pt = lambda c: [round((c[0] - X0) * kx, 1), round((Z0 - c[1]) * kz, 1)]; q = {'parkings': [], 'signes': [], 'rues': [], 'meubles': []}
    for t in ('base/infrastructure', 'base/land_use'):
        for g, p in prendre(t, B):
            c = p.get('class') or ''; vus[c] += 1
            if c in ('parking', 'parking_space', 'parking_entrance', 'charging_station', 'bicycle_rental', 'car_sharing'): m = g.centroid; q['parkings'].append([*pt((m.x, m.y)), c])
            elif c in MEUBLES and g.geom_type == 'Point': q['meubles'].append([*pt((g.x, g.y)), c])
            elif c in ('traffic_signals', 'stop', 'give_way', 'stop_sign'): m = g.centroid; q['signes'].append([*pt((m.x, m.y)), c])
    for g, p in prendre('transportation/segment', B):
        if p.get('subtype') != 'road' or g.geom_type != 'LineString': continue
        v = next((round(s['max_speed']['value'] * 1.609 / 10) * 10 if s['max_speed'].get('unit') == 'mph' else round(s['max_speed']['value']) for s in p.get('speed_limits') or [] if s.get('max_speed')), 0)      # miles per hour (United Kingdom): the game counts in km/h, to the nearest ten (20 mph, 32 km/h, is shown as 30)
        sens = next((1 if (w.get('heading') == 'backward') else -1 for a in p.get('access_restrictions') or [] for w in [a.get('when') or {}] if a.get('access_type') == 'denied' and w.get('heading') and not w.get('mode')), 0)
        if v or sens: q['rues'].append({'v': v, 's': sens, 'p': [pt(c) for c in g.coords], 'n': ((p.get('names') or {}).get('primary') or '')})
    print(nom, {k: len(v) for k, v in q.items()}, collections.Counter(a[2] for a in q['parkings']), collections.Counter(a[2] for a in q['signes']), collections.Counter(r['v'] for r in q['rues']), collections.Counter(r['s'] for r in q['rues'])); sortie.update(q)
json.dump(sortie, open(sys.argv[2] + '/' + sys.argv[1] + '-code.json', 'w', encoding='utf8'), ensure_ascii=False, separators=(',', ':'))
