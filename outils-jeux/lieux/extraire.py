#!/usr/bin/env python3
"""Real places: takes the true outlines of a small area from Overture Maps (which holds OpenStreetMap) and writes them in metres.

  pip install --target /tmp/py shapely pyarrow ; export PYTHONPATH=/tmp/py
  python3 outils-jeux/lieux/extraire.py 6.0265,49.6272,6.0375,49.6345 campus.json     (west,south,east,north; two or three minutes)

Reads the public files by pieces over https, no account. In the result: x = east, z = south, in metres from the middle of the area.
{centre, source, rails (the tracks: c narrow_gauge, subway…, t: 1 in a tunnel), batiments:[{n name, c class, h height or null, e floors or null, p:[[x,z],...], part 1 and min for a piece of a building, toit the shape of the roof, td th to tc tm fc fm: its direction, height, ridge, colour, material, and those of the walls}], chemins (t: 1 when under the ground or under a roof), terrains, eau, points}
`h` null means that nobody measured it: a height chosen by us must never be told as a fact.
Licence of the data: ODbL. The page that shows them says « © OpenStreetMap contributors » (Overture's own additions: CDLA Permissive 2.0 / ODbL)."""
import sys, json, re, io, math, urllib.request, urllib.parse, concurrent.futures as F
import pyarrow as pa, pyarrow.parquet as pq, shapely.wkb as W
from shapely.geometry import box

HOTE = 'https://overturemaps-us-west-2.s3.amazonaws.com/'
PLUS = dict(td='roof_direction', th='roof_height', to='roof_orientation', tc='roof_color', tm='roof_material', fc='facade_color', fm='facade_material', niv='level', sous='is_underground')      # what a mapper wrote about the roof and the walls, when somebody did
TYPES = ['buildings/building', 'buildings/building_part', 'base/land_use', 'base/infrastructure', 'base/land', 'base/water', 'transportation/segment']


class Morceaux(io.RawIOBase):
    """A distant file read by ranges, so that a file of 1 GB costs a few hundred KB."""
    def __init__(self, url, n): self.u, self.n, self.p = url, n, 0
    def readable(self): return True
    def seekable(self): return True
    def tell(self): return self.p
    def seek(self, o, w=0): self.p = o if w == 0 else self.p + o if w == 1 else self.n + o; return self.p
    def read(self, k=-1):
        k = self.n - self.p if k < 0 else min(k, self.n - self.p)
        if k <= 0: return b''
        for essai in range(4):
            try:
                d = urllib.request.urlopen(urllib.request.Request(self.u, headers={'Range': f'bytes={self.p}-{self.p + k - 1}'}), timeout=60).read(); self.p += len(d); return d
            except (OSError, __import__('http.client').client.HTTPException):
                if essai == 3: raise


def lister(prefixe, quoi='Key'):
    r, suite = [], ''
    while True:
        x = urllib.request.urlopen(HOTE + '?list-type=2&prefix=' + urllib.parse.quote(prefixe) + ('&delimiter=/' if quoi == 'dossier' else '') + (('&continuation-token=' + urllib.parse.quote(suite)) if suite else ''), timeout=60).read().decode()
        r += re.findall(r'<CommonPrefixes><Prefix>([^<]+)', x) if quoi == 'dossier' else re.findall(r'<Key>([^<]+)</Key>.*?<Size>(\d+)</Size>', x)
        m = re.search(r'<NextContinuationToken>([^<]+)', x)
        if not m: return r
        suite = m[1]


def lire(cle, n, B):
    f = pq.ParquetFile(pa.PythonFile(Morceaux(HOTE + cle, int(n)), 'r')); md = f.metadata; ix = {md.schema.column(i).path: i for i in range(md.num_columns)}; L = []
    for g in range(md.num_row_groups):
        s = {c: md.row_group(g).column(ix['bbox.' + c]).statistics for c in ('xmin', 'xmax', 'ymin', 'ymax')}
        if s['xmin'].min > B[2] or s['xmax'].max < B[0] or s['ymin'].min > B[3] or s['ymax'].max < B[1]: continue
        for r in f.read_row_group(g, columns=[c for c in f.schema_arrow.names if c not in ('sources', 'version', 'theme')]).to_pylist():
            b = r.pop('bbox')
            if b['xmin'] > B[2] or b['xmax'] < B[0] or b['ymin'] > B[3] or b['ymax'] < B[1]: continue
            L.append((W.loads(r.pop('geometry')), r))
    return L


def sous(p):      # a road under the ground or under a roof: a tunnel, a covered or indoor way, a level below zero
    return any(v in ('is_tunnel', 'is_covered', 'is_indoor') for f in p.get('road_flags') or [] for v in f.get('values') or []) or any((f.get('value') or 0) < 0 for f in p.get('level_rules') or [])


def main():
    B, sortie = tuple(map(float, sys.argv[1].split(','))), sys.argv[2]; version = lister('release/', 'dossier')[-1]; X0, Z0 = (B[0] + B[2]) / 2, (B[1] + B[3]) / 2; kx, kz = 111320 * math.cos(math.radians(Z0)), 111195
    pt = lambda c: [round((c[0] - X0) * kx, 1), round((Z0 - c[1]) * kz, 1)]; nom = lambda p: (p.get('names') or {}).get('primary') if p.get('names') else None; cadre = box(*B)
    R = {'centre': [X0, Z0], 'source': 'Overture Maps ' + version.split('/')[1] + ', © OpenStreetMap contributors, ODbL', 'batiments': [], 'terrains': [], 'eau': [], 'chemins': [], 'rails': [], 'points': []}
    def anneaux(g): return [g] if g.geom_type == 'Polygon' else [x for x in getattr(g, 'geoms', []) if x.geom_type == 'Polygon']
    for t in TYPES:
        with F.ThreadPoolExecutor(12) as e: L = [x for l in e.map(lambda a: lire(a[0], a[1], B), lister(version + 'theme=' + t.split('/')[0] + '/type=' + t.split('/')[1] + '/')) for x in l]
        for g, p in L:
            u = t.split('/')[1]; o = {'n': nom(p), 'c': p.get('class') or p.get('subtype')}; o = {k: v for k, v in o.items() if v}
            if u in ('land_use', 'land', 'water'): g = g.intersection(cadre)
            if g.is_empty: continue
            if g.geom_type == 'Point':
                if o.get('c') in ('tree', 'bench', 'street_lamp', 'crossing', 'fountain', 'bus_stop', 'bicycle_parking', 'traffic_signals', 'waste_basket', 'viewpoint'): R['points'].append({'c': o['c'], 'p': pt(g.coords[0])})
                continue
            if g.geom_type in ('LineString', 'MultiLineString'):
                if u == 'segment' and p.get('subtype') == 'road': R['chemins'].append({**o, 'p': [pt(c) for c in g.coords], **({'t': 1} if sous(p) else {})})
                elif u == 'segment' and p.get('subtype') == 'rail': R['rails'].append({**o, 'p': [pt(c) for x in getattr(g, 'geoms', [g]) for c in x.coords], **({'t': 1} if any(v in ('is_tunnel', 'is_covered') for f in p.get('rail_flags') or [] for v in f.get('values') or []) or any((f.get('value') or 0) < 0 for f in p.get('level_rules') or []) else {})})
                elif u in ('water', 'infrastructure', 'land') and o.get('c') in ('stream', 'river', 'fence', 'hedge', 'retaining_wall', 'wall', 'tree_row'): R['points'].append({'c': o['c'], 'l': [pt(c) for x in getattr(g, 'geoms', [g]) for c in x.coords]})
                continue
            for a in anneaux(g):
                q = {**o, 'p': [pt(c) for c in a.exterior.coords[:-1]]}
                if a.interiors: q['trous'] = [[pt(c) for c in i.coords[:-1]] for i in a.interiors]
                if u.startswith('building'): R['batiments'].append({**q, 'h': p.get('height'), 'e': p.get('num_floors'), **({'part': 1, 'min': p.get('min_height') or 0} if u == 'building_part' else {}), **({'toit': p['roof_shape']} if p.get('roof_shape') else {}), **{k: p[c] for k, c in PLUS.items() if p.get(c) is not None}})
                elif u == 'water': R['eau'].append(q)
                else: R['terrains'].append(q)
        print(t, len(L), flush=True)
    json.dump(R, open(sortie, 'w', encoding='utf8'), ensure_ascii=False, separators=(',', ':')); print(sortie, {k: len(v) for k, v in R.items() if isinstance(v, list)})


main()
