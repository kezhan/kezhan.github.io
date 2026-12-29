#!/usr/bin/env python3
"""What stands around the Parthenon: the rock, the true relief, the houses of Athens, the trees. Writes modeles/autour.bin.gz (one minute).

  pip install --target /tmp/py shapely pyarrow numpy pillow ; export PYTHONPATH=/tmp/py
  python3 outils-jeux/lieux/extraire.py 23.7235,37.9695,23.7295,37.9735 parthenon.json     (the temple, piece by piece, and the hill)
  python3 outils-jeux/lieux/extraire.py 23.708,37.957,23.750,37.985 athenes.json           (the city)
  python3 jeu-3d-parthenon/outils/autour.py parthenon.json athenes.json

Frame of the game: metres, 0 in the middle of the temple, x along its length towards the east front, z towards its south side, y = 0 on the ground of the hill.
The temple is not laid exactly west to east: everything is turned with it. Outlines: OpenStreetMap / Overture (ODbL); relief: AWS Terrain Tiles.
A house without a measured height gets one from its floors, else an ordinary one: only the look of a far city depends on it."""
import json, math, sys, os, io, gzip, struct, urllib.request, random
import numpy as np
from PIL import Image
from shapely.geometry import Polygon, Point, box
from shapely.ops import unary_union
ICI = os.path.dirname(os.path.abspath(__file__)); P, A = json.load(open(sys.argv[1])), json.load(open(sys.argv[2])); random.seed(4)
S = [b for b in P['batiments'] if b.get('h') == 1.8 and b.get('min') == 1.3][0]['p']      # the top step
cx, cz = sum(p[0] for p in S) / 4, sum(p[1] for p in S) / 4; a, b = max(((S[i], S[(i + 1) % 4]) for i in range(4)), key=lambda s: math.dist(*s)); u = [(b[0] - a[0]), (b[1] - a[1])]; n = math.hypot(*u) * (1 if u[0] > 0 else -1); u = [u[0] / n, u[1] / n]
kx, kz = 111320 * math.cos(math.radians(P['centre'][1])), 111195
def ici(p, C): x = p[0] + (C[0] - P['centre'][0]) * kx - cx; z = p[1] + (P['centre'][1] - C[1]) * kz - cz; return (x * u[0] + z * u[1], -x * u[1] + z * u[0])
def geo(x, z): X, Z = x * u[0] - z * u[1] + cx, x * u[1] + z * u[0] + cz; return P['centre'][0] + X / kx, P['centre'][1] - Z / kz
# the rock: what the old walls enclose, with the gate house
mur = [Polygon([ici(q, P['centre']) for q in t['p']]).buffer(0) for t in P['terrains'] if t.get('c') == 'city_wall']; porte = [Polygon([ici(q, P['centre']) for q in t['p']]).buffer(0) for t in P['batiments'] if t.get('n') == 'Προπύλαια' and len(t['p']) > 21]
r = unary_union(mur + porte).buffer(9).buffer(-9); r = max(getattr(r, 'geoms', [r]), key=lambda g: Polygon(g.exterior).area); roc = Polygon(r.exterior).simplify(1.2); print('rock', round(roc.area), 'm2', len(roc.exterior.coords), [round(v) for v in roc.bounds])
# relief, every 60 m
Z = 13; N = 2 ** Z; tx = lambda l: (l + 180) / 360 * N; ty = lambda l: (1 - math.asinh(math.tan(math.radians(l))) / math.pi) / 2 * N; T = {}
def alt(x, z):
    lo, la = geo(x, z); X, Y = tx(lo) * 256 - .5, ty(la) * 256 - .5; i, j = int(X), int(Y); f, g = X - i, Y - j; v = []
    for dj in (0, 1):
        for di in (0, 1):
            k = ((i + di) // 256, (j + dj) // 256)
            if k not in T: t = np.asarray(Image.open(io.BytesIO(urllib.request.urlopen('https://s3.amazonaws.com/elevation-tiles-prod/terrarium/%d/%d/%d.png' % (Z, *k), timeout=60).read())).convert('RGB')).astype(float); T[k] = t[:, :, 0] * 256 + t[:, :, 1] + t[:, :, 2] / 256 - 32768
            v.append(T[k][(j + dj) % 256, (i + di) % 256])
    return (v[0] * (1 - f) + v[1] * f) * (1 - g) + (v[2] * (1 - f) + v[3] * f) * g
haut = max(alt(x, z) for x in range(-60, 61, 20) for z in range(-20, 21, 20)); print('ground of the hill in the relief', round(haut, 1)); D, PAS = 4200, 60; L = 2 * D // PAS + 1; loin = roc.buffer(20); H = []
for j in range(L):
    for i in range(L):
        x, z = -D + i * PAS, -D + j * PAS; y = alt(x, z) - haut; d = roc.distance(Point(x, z))
        H.append(round(10 * min(y, -20 - min(26, d * .32) if d < 120 else y)))      # under the walls, the ground is well below the top
sol = lambda x, z: (lambda i, j, f, g: (H[j * L + i] * (1 - f) * (1 - g) + H[j * L + i + 1] * f * (1 - g) + H[(j + 1) * L + i] * (1 - f) * g + H[(j + 1) * L + i + 1] * f * g) / 10)(int((x + D) // PAS), int((z + D) // PAS), (x + D) % PAS / PAS, (z + D) % PAS / PAS)
M = []
for t in A['batiments']:
    if t.get('part') or len(t['p']) < 3: continue
    g = Polygon([ici(q, A['centre']) for q in t['p']]); g = g if g.is_valid else g.buffer(0)
    if g.is_empty or g.area < 70 or g.distance(roc) < 4: continue
    d = math.hypot(g.centroid.x, g.centroid.y)
    if d > 1900 or (d > 1200 and g.area < 130): continue
    q = list(g.minimum_rotated_rectangle.exterior.coords); w, e = math.dist(q[0], q[1]), math.dist(q[1], q[2]); k = math.sqrt(g.area / (w * e)); h = t.get('h') or (t['e'] * 3.1 if t.get('e') else random.choice((6, 7, 9, 10, 12, 13, 15) if d > 420 else (4, 5, 6, 7))); an = math.atan2(q[1][1] - q[0][1], q[1][0] - q[0][0])
    M.append((round(g.centroid.x * 10), round(g.centroid.y * 10), round(w * k * 10), round(e * k * 10), round(an * 1000), round(min(h, 40) * 10)))
print(len(M), 'houses')
def semer(g, pas, out, m):
    x0, z0, x1, z1 = g.bounds; x = x0
    while x < x1:
        z = z0
        while z < z1:
            q = Point(x + random.uniform(-.4, .4) * pas, z + random.uniform(-.4, .4) * pas)
            if g.contains(q) and roc.distance(q) > 7: out.append((round(q.x * 10), round(q.y * 10), random.randint(45, 95)))
            z += pas
        x += pas
B = []; bois = [Polygon([ici(q, A['centre']) for q in t['p']]).buffer(0) for t in A['terrains'] if t.get('c') in ('wood', 'park', 'garden', 'scrub', 'orchard') and len(t['p']) > 3]
for g in bois:
    d = g.distance(Point(0, 0))
    if d < 1500: semer(g, 11 if d < 400 else 24, B, 0)
random.shuffle(B); B = sorted(B, key=lambda t: math.hypot(t[0], t[1]) * random.uniform(.6, 1.4))[:1500]; print(len(B), 'trees')
def anneau(nom): return [[round(v, 1) for v in ici(q, P['centre'])] for t in P['batiments'] if t.get('n') == nom for q in t['p']]
tete = {'relief': [D, PAS, L], 'maisons': len(M), 'arbres': len(B), 'roc': [[round(x, 1), round(z, 1)] for x, z in list(roc.exterior.coords)[:-1]], 'erechtheion': anneau('Ερέχθειο'), 'nike': anneau('Ναός Αθηνάς Νίκης'), 'propylees': [[round(v, 1) for v in ici(q, P['centre'])] for t in P['batiments'] if t.get('n') == 'Προπύλαια' and len(t['p']) > 21 for q in t['p']],
        'fûts': [[round(sum(ici(q, P['centre'])[k] for q in t['p']) / len(t['p']), 1) for k in (0, 1)] for t in P['batiments'] if t.get('n') == 'Προπύλαια' and len(t['p']) <= 21], 'angle': round(math.atan2(u[1], u[0]), 4)}
t = json.dumps(tete, separators=(',', ':'), ensure_ascii=False).encode(); t += b' ' * (-(len(t) + 4) % 4); corps = np.array(H, '<i2').tobytes() + np.array(M, '<i2').tobytes() + np.array(B, '<i2').tobytes()
o = gzip.compress(struct.pack('<I', len(t)) + t + corps, 9, mtime=0); open(os.path.join(ICI, '../modeles/autour.bin.gz'), 'wb').write(o); print(len(o) // 1024, 'KB')
