#!/usr/bin/env python3
"""What one sees beyond the map, for a city whose ground is flat (Beijing): the blocks of houses, the streets that go on, the parks, the lakes. villes/ID-loin.bin.gz and villes/ID-loin.webp, read by loin.js.
The older cousin, loin.py, does the same for Paris and Luxembourg with their relief.
  python3 …/outils-jeux/lieux/extraire.py WEST,SOUTH,EAST,NORTH ID-grand.json      a box around the centre of the city, R metres each way (two minutes)
  PYTHONPATH=/tmp/py python3 jeu-ville/outils/loin-ville.py FOLDER ID R               FOLDER holds ID-grand.json ; half a minute
A house whose height nobody wrote gets a common one, and the ground is flat: it is a landscape, never a fact to tell. Metres, x = east, z = south, y above the base of the city."""
import sys, os, json, gzip, struct, math
import numpy as np, mapbox_earcut as ec
from shapely.geometry import Polygon, LineString, box, Point
from shapely.ops import unary_union
from PIL import Image, ImageDraw
ICI = os.path.dirname(os.path.abspath(__file__)) + '/../villes/'; D0, ident, R = sys.argv[1] + '/', sys.argv[2], int(sys.argv[3]); ECH = 8
HERBE = {'grass', 'garden', 'park', 'pitch', 'flowerbed', 'meadow', 'village_green', 'scrub', 'shrubbery', 'cemetery', 'recreation_ground', 'hedge'}; BOIS = {'forest', 'wood'}
LARGE = dict(trunk=26, primary=20, secondary=14, tertiary=10, residential=6.5, unclassified=6.5, living_street=6)
brut = gzip.open(ICI + ident + '.bin.gz').read(); n0 = struct.unpack_from('<I', brut)[0]; T = json.loads(brut[4:4 + n0]); O = 4 + n0; W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz'))
SOL = float(np.median(np.frombuffer(brut, '<u2', nx * nz, O + T['sol']) / 50.)); D = json.load(open(D0 + ident + '-grand.json', encoding='utf8')); carte, cadre = box(-W, -H, W, H), box(-R, -R, R, R)
poly = lambda b: Polygon(b['p'], b.get('trous')).buffer(0) if len(b['p']) > 2 else Polygon()
# the picture of the ground: the paving, the parks, the streets ; the water is a hole, the lake of loin.js shows through
N = 1536; im = Image.new('RGBA', (N, N), (203, 193, 172, 255)); dr = ImageDraw.Draw(im); pt = lambda p: ((p[0] + R) * N / 2 / R, (p[1] + R) * N / 2 / R)
def peins(g, c):
    for q in getattr(g, 'geoms', [g]):
        if q.geom_type == 'Polygon' and not q.is_empty:
            dr.polygon([pt(p) for p in q.exterior.coords], fill=c)
            for i in q.interiors: dr.polygon([pt(p) for p in i.coords], fill=(203, 193, 172, 255))
verts = [(poly(b), b['c']) for b in D['terrains'] if b['c'] in HERBE | BOIS]
for g, c in verts: peins(g, (92, 124, 66, 255) if c in BOIS else (128, 156, 88, 255))
for b in D['chemins']:
    if b['c'] in LARGE and len(b['p']) > 1: dr.line([pt(p) for p in b['p']], fill=(112, 112, 116, 255), width=max(2, round(LARGE[b['c']] * N / 2 / R)))
eau = [poly(b) for b in D['eau'] if not b.get('sous') and b['c'] not in ('swimming_pool', 'fountain')]
for g in eau:
    if g.area > 300: peins(g, (72, 116, 126, 0))
a = np.array(im); im.close(); dossier = ICI + ident + '-loin.webp'; Image.fromarray(a).save(dossier, quality=76, method=6, exact=True)
# the blocks: each house near the map, whole blocks further
bat = []
for b in D['batiments']:
    g = poly(b)
    if g.is_empty or g.area < 25 or b.get('sous') or carte.buffer(-2).contains(g.centroid) or not cadre.contains(g.centroid): continue
    h = b.get('h') or (b['e'] * 3.15 + 1.5 if b.get('e') else 0) or (4.2 if g.area < 260 else 16 if g.area < 2500 else 24); bat.append((g, min(h, 215)))
bord = lambda g: math.hypot(max(0, abs(g.centroid.x) - W), max(0, abs(g.centroid.y) - H)); PRES = 260; lots = {}
for g, h in bat:
    d = bord(g); k = min((4, 7, 11, 16, 24, 34, 50, 80, 130, 220), key=lambda q: abs(q - h)) if d < PRES or h > 34 else (5 if h < 8 else 16 if h < 26 else 30); lots.setdefault((d < PRES, k, int((g.centroid.x + R) // 600), int((g.centroid.y + R) // 600)), []).append((g, h))
V, I = [], []
def mur(pol, y0, y1, st, c, pied):
    for an in [pol.exterior] + list(pol.interiors):
        L = list(an.coords)
        for p, q in zip(L, L[1:]):
            d = math.dist(p, q)
            if d < .4: continue
            n = len(V); u = max(1, round(d / 3)) if d > 2 else .3
            for s, y in ((0, y0), (1, y0), (1, y1), (0, y1)): w = q if s else p; V.append((w[0], y, w[1], s * u * 100, (y - pied) * 50, st, *c))
            I.extend((n, n + 1, n + 2, n, n + 2, n + 3))
def toit(pol, y, st, c): an = [list(r.coords)[:-1] for r in [pol.exterior, *pol.interiors]]; P = np.array([p for r in an for p in r]); n = len(V); V.extend((x, y, z, 0, 50, st, *c) for x, z in P); I.extend(n + int(k) for k in ec.triangulate_float64(P, np.cumsum([len(r) for r in an]).astype(np.uint32)))
GRIS = [(150, 150, 148), (142, 144, 140), (158, 156, 150), (136, 138, 140)]; CLAIR = [(204, 198, 188), (196, 192, 184), (212, 206, 194), (188, 186, 182)]; nb = 0
for (pr, k, _, _), l in sorted(lots.items(), key=lambda a: a[0]):
    g, h = [q for q, _ in l], float(np.average([q for _, q in l], weights=[q.area for q, _ in l])); m = .8 if pr else 7 if h < 34 else 1; U = unary_union([q.buffer(m, join_style=2) for q in g]).buffer(-m, join_style=2)
    for q in getattr(U, 'geoms', [U]):
        if q.geom_type != 'Polygon' or q.area < (40 if pr else 500 if h < 34 else 90): continue
        q = q.simplify(1.2 if pr else 7 if h < 34 else 2); q = Polygon(q.exterior, [i for i in q.interiors if Polygon(i).area > (400 if pr else 4000)]).buffer(0)
        if q.geom_type != 'Polygon' or q.is_empty: continue
        nb += 1; bas_ = h < 8; tour = h > 34      # low: the grey brick of the lanes (style 15) under a roof the colour of grey tiles ; else a plain modern block (16)
        st, c = (15, GRIS[nb % 4]) if bas_ else (2, (150, 160, 170)) if tour else (16, CLAIR[nb % 4]); mur(q, SOL - 1.5, SOL + h, st, c, SOL); toit(q, SOL + h, 5, (112, 116, 120) if bas_ else (160, 160, 158))
# the ground: small squares near the map, large ones far away, none under the map
def axe(p):
    f = [p]; q = 40
    while f[-1] < R: f.append(min(R, f[-1] + q)); q = min(300, q * 1.4)
    return [-x for x in f[:0:-1]] + [-p, p] + f[1:]
ax, az = axe(W), axe(H); X, Z = np.meshgrid(ax, az); S0 = np.stack([X, np.full(X.shape, SOL), Z], -1).reshape(-1, 3); SI = []; m = len(ax)
for j in range(len(az) - 1):
    for i in range(m - 1):
        if ax[i] >= -W and ax[i + 1] <= W and az[j] >= -H and az[j + 1] <= H: continue
        a = j * m + i; SI += [a, a + m, a + 1, a + 1, a + m, a + m + 1]
us = np.unique(SI); nv = np.zeros(len(S0), int); nv[us] = np.arange(len(us)); SI = nv[SI]; S0 = S0[us]
# the trees the map gives one by one, and those of the parks
rng = np.random.default_rng(4); A = []; dehors = lambda x, z: math.hypot(max(0, abs(x) - W), max(0, abs(z) - H))
for b in D['points']:
    if b['c'] == 'tree' and 1 < dehors(*b['p'][0] if isinstance(b['p'][0], list) else b['p']) < 700: x, z = b['p'][0] if isinstance(b['p'][0], list) else b['p']; A.append((x, z, 8 + rng.random() * 5))
occupe = unary_union([g for g, _ in bat]) if bat else Polygon()
for g, c in verts:
    if c in ('pitch', 'hedge') or g.is_empty: continue
    g = g.intersection(cadre).difference(occupe)
    if g.is_empty: continue
    x0, z0, x1, z1 = g.bounds; n = int(g.area / (260 if c in BOIS else 700))
    for x, z in zip(rng.uniform(x0, x1, n * 2), rng.uniform(z0, z1, n * 2)):
        d = dehors(x, z)
        if 1 < d < 1500 and rng.random() < 1 - d / 1700 and g.contains(Point(x, z)): A.append((x, z, 9 + rng.random() * 7))
if len(A) > 3600: A = [A[i] for i in rng.choice(len(A), 3600, replace=False)]
A = np.array(A).reshape(-1, 3); A = np.column_stack([A[:, 0], np.full(len(A), SOL), A[:, 1], A[:, 2]])
blocs, o = [], 0
def mets(b):
    global o; b = bytes(b); b += b'\0' * (-len(b) % 4); blocs.append(b); r = o; o += len(b); return r
K = np.array(V, dtype=float); I = np.array(I).reshape(-1, 3); m3 = K[I].mean(1); sec = (np.floor((m3[:, 0] + 9600) / 1200) * 16 + np.floor((m3[:, 2] + 9600) / 1200)).astype(int); q = []
for k in np.unique(sec):
    J = I[sec == k]; us = np.unique(J); nv = np.zeros(len(K), int); nv[us] = np.arange(len(us))
    q.append(dict(n=len(us), i=J.size, p=mets(np.round(K[us, :3] * ECH).astype('<i2').tobytes()), u=mets(np.clip(K[us, 3:5], -32000, 32000).astype('<i2').tobytes()), s=mets(K[us, 5:9].astype('u1').tobytes()), x=mets(nv[J].astype('<u4').tobytes())))
tete = dict(R=R, ech=ECH, q=q, sol=[len(S0), mets(np.round(S0 * [ECH, 32, ECH]).astype('<i2').tobytes()), len(SI), mets(np.array(SI, '<u2' if len(S0) < 65536 else '<u4').tobytes())], arbres=[len(A), mets(np.round(A * ECH).astype('<i2').tobytes())], monuments=[])
j = json.dumps(tete, separators=(',', ':')).encode(); j += b' ' * (-len(j) % 4); gz = gzip.compress(struct.pack('<I', len(j)) + j + b''.join(blocs), 9, mtime=0); open(ICI + ident + '-loin.bin.gz', 'wb').write(gz)
print(ident, nb, 'blocks', len(I), 'triangles', len(SI) // 3, 'ground', len(A), 'trees', round(len(gz) / 1e3), 'KB', round(os.path.getsize(dossier) / 1e3), 'KB picture')
