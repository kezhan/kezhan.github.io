#!/usr/bin/env python3
"""What lies around a city, as far as its « rayon » (villes.json): the houses, the water, the woods and the parks, for loin.py.
  PYTHONPATH=/tmp/py python3 jeu-ville/outils/autour.py ID DIR        (some minutes) writes DIR/loin/ID-building.pkl, -water.pkl, -land.pkl, -land_use.pkl, -land_cover.pkl: lists of (geometry in WKB, properties), longitude and latitude
Data: Overture Maps, © OpenStreetMap contributors, ODbL. The relief of the same square comes from sol.py."""
import sys, os, json, math, pickle
R = os.path.dirname(os.path.abspath(__file__)); source = open(R + '/../../outils-jeux/lieux/extraire.py', encoding='utf8').read().rsplit('\nmain()', 1)[0]; exec(compile(source, 'extraire.py', 'exec'))
ident, D = sys.argv[1], sys.argv[2] + '/loin'; V = json.load(open(R + '/villes.json', encoding='utf8'))[ident]; b = V['boite']; lon, lat = (b[0] + b[2]) / 2, (b[1] + b[3]) / 2; r = V.get('rayon', 3600); B = (lon - r / 111320 / math.cos(math.radians(lat)), lat - r / 111195, lon + r / 111320 / math.cos(math.radians(lat)), lat + r / 111195)
version = sorted(lister('release/', 'dossier'))[-1]; os.makedirs(D, exist_ok=True)
for t, u in (('buildings', 'building'), ('base', 'water'), ('base', 'land'), ('base', 'land_use'), ('base', 'land_cover')):
    with F.ThreadPoolExecutor(12) as e: L = [x for l in e.map(lambda a: lire(a[0], a[1], B), lister(version + 'theme=' + t + '/type=' + u + '/')) for x in l]
    garde = ('class', 'subtype', 'names', 'height', 'num_floors'); pickle.dump([(g.wkb, {k: p.get(k) for k in garde}) for g, p in L], open(f'{D}/{ident}-{u}.pkl', 'wb')); print(u, len(L), flush=True)
