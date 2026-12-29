#!/usr/bin/env python3
"""The official 3D buildings of Luxembourg (2023, version 2, Administration du cadastre et de la topographie, licence CC0): true roofs, true heights, and a photo of each wall and roof taken from a plane.

  pip install --target /tmp/py pyproj lxml numpy pillow shapely ; export PYTHONPATH=/tmp/py
  python3 outils-jeux/lieux/luxembourg3d.py mamer jeu-3d-luxembourg/donnees/kinneksbond.json /tmp/campus

Takes the town, a place written by extraire.py (for its middle and the names of its buildings) and a folder. Writes FOLDER/batiments.json and FOLDER/tex/*.jpg:
[{id, n name or null, g height of the ground above the sea, h height in metres, a area in m2, f: [{k 'R' roof or 'W' wall, q: [[x,y,z],...], ho: holes, t: photo, uv: [u,v,...]}]}]
x = east, z = south, in metres from the middle of the place, as in extraire.py (the two grids turn by 0.1 degree: less than a metre over 300 m); y = above the sea.
Only the buildings that have a name keep their photos: the houses around are people's homes, they stay plain. The photos are heavy (1 to 4 MB a building) and dark in the shade: to reduce, brighten and pack before showing them.
Page of the data: https://data.public.lu/fr/datasets/base-de-donnees-nationale-des-batiments-3d-2023/ ; the same files are read here from the server that keeps them."""
import sys, io, os, re, json, zipfile, tempfile, urllib.request
from lxml import etree
from pyproj import Transformer
from shapely.geometry import Polygon

HOTE, DOSSIER = 'https://s3.eu-central-1.amazonaws.com/download.data.public.lu/', 'resources/base-de-donnees-nationale-des-batiments-3d-2023/'
B, G, A = '{http://www.opengis.net/citygml/building/2.0}', '{http://www.opengis.net/gml}', '{http://www.opengis.net/citygml/appearance/2.0}'


class Distant(io.RawIOBase):
    """A file on a server, read by pieces: the archive of a town weighs up to 1 GB, we need a few MB of it."""
    def __init__(self, u): self.u, self.p = u, 0; self.n = int(urllib.request.urlopen(urllib.request.Request(u, method='HEAD'), timeout=60).headers['Content-Length'])
    def readable(self): return True
    def seekable(self): return True
    def tell(self): return self.p
    def seek(self, o, w=0): self.p = o + (0, self.p, self.n)[w]; return self.p
    def readinto(self, b):
        if self.p >= self.n: return 0
        d = urllib.request.urlopen(urllib.request.Request(self.u, headers={'Range': f'bytes={self.p}-{min(self.p + len(b), self.n) - 1}'}), timeout=120).read(); b[:len(d)] = d; self.p += len(d); return len(d)


def main():
    ville, lieu, sortie = sys.argv[1:4]; R = json.load(open(lieu, encoding='utf8')); rayon = max(abs(c) for b in R['batiments'] for p in b['p'] for c in p); suite = cle = ''
    while not cle:
        x = urllib.request.urlopen(HOTE + '?list-type=2&prefix=' + DOSSIER + (('&continuation-token=' + urllib.request.quote(suite, safe='')) if suite else ''), timeout=60).read().decode()
        m = re.findall(r'<Key>([^<]*bati3d-' + re.escape(ville) + r'\.zip)</Key>', x); cle = sorted(m)[-1] if m else ''; s = re.search(r'<NextContinuationToken>([^<]+)', x)
        if not cle and not s: sys.exit('no file for ' + ville)
        suite = s[1] if s else ''
    Z = zipfile.ZipFile(io.BufferedReader(Distant(HOTE + cle), 4 << 20)); E0, N0 = Transformer.from_crs(4326, 2169, always_xy=True).transform(*R['centre']); noms = [(Polygon(b['p']).buffer(0), b['n']) for b in R['batiments'] if b.get('n')]
    nu = lambda s: s.replace('\\', '/').split('/')[-1]; fichiers = {nu(i.filename): i for i in Z.infolist()}; os.makedirs(sortie + '/tex', exist_ok=True)
    def anneau(e): v = [float(c) for c in e.text.split()]; return [(v[i + 1] - E0, v[i + 2], N0 - v[i]) for i in range(0, len(v) - 3, 3)]      # the file says north, east, altitude
    photos, tous, voulus = {}, [], set()
    with tempfile.TemporaryFile() as f:
        f.write(Z.read(next(i for n, i in fichiers.items() if n.endswith('.gml')))); f.seek(0)
        for _, e in etree.iterparse(f, tag=[B + 'Building', A + 'ParameterizedTexture']):
            if e.tag != B + 'Building':
                for c in e.iter(A + 'textureCoordinates'): photos[c.get('ring').lstrip('#')] = (nu(e.findtext(A + 'imageURI')), [round(float(v), 4) for v in c.text.split()])
                continue
            F = [(k[0], p.find(G + 'exterior/' + G + 'LinearRing').get(G + 'id'), anneau(p.find(G + 'exterior/' + G + 'LinearRing/' + G + 'posList')), [anneau(h) for h in p.findall(G + 'interior/' + G + 'LinearRing/' + G + 'posList')]) for k in ('RoofSurface', 'WallSurface', 'GroundSurface') for s in e.iter(B + k) for p in s.iter(G + 'Polygon')]
            P = [p for s in F for p in s[2]]
            if P and max(abs(sum(p[0] for p in P)), abs(sum(p[2] for p in P))) / len(P) < rayon: tous.append((e.get(G + 'id'), F, P))
    res = []
    for i, F, P in tous:
        sol = [Polygon([(p[0], p[2]) for p in q]).buffer(0) for k, _, q, _ in F if k == 'G']; aire = sum(p.area for p in sol); bas = min(p[1] for k, _, q, _ in F if k == 'G' or not sol for p in q)
        part, nom = max(((sum(p.intersection(o).area for p in sol), n) for o, n in noms), default=(0, None)); nom = nom if aire and part > 0.3 * aire else None; faces = []
        for k, r, q, trous in F:
            if k == 'G': continue
            t = photos.get(r) if nom else None; t and voulus.add(t[0]); a = lambda l: [[round(c, 2) for c in p] for p in l]
            faces.append({'k': k, 'q': a(q), **({'ho': [a(h) for h in trous]} if trous else {}), **({'t': t[0], 'uv': t[1]} if t else {})})
        res.append({'id': i, 'n': nom, 'g': round(bas, 1), 'h': round(max(p[1] for p in P) - bas, 1), 'a': round(aire), 'f': faces})
    json.dump(res, open(sortie + '/batiments.json', 'w', encoding='utf8'), ensure_ascii=False, separators=(',', ':'))
    for t in voulus: open(sortie + '/tex/' + t, 'wb').write(Z.read(fichiers[t]))
    print(len(res), 'buildings,', len(voulus), 'photos,', cle.split('/')[-2]); [print(' ', b['n'], b['h'], 'm high,', b['a'], 'm2') for b in res if b['n']]


main()
