#!/usr/bin/env python3
"""What one sees beyond the map: the true relief, the blocks of houses at their true heights, the river that goes on, the woods. villes/ID-loin.bin.gz and villes/ID-loin.webp, read by loin.js.
  PYTHONPATH=/tmp/py python3 jeu-ville/outils/loin.py FOLDER paris luxembourg         (a city that came later: its centre, « rayon », « grands » [drawing of loin.js, latitude, longitude] and « loin_sans » are in villes.json ; FOLDER is made by autour.py and sol.py)
         FOLDER holds ID-building.pkl, ID-water.pkl, ID-land.pkl, ID-land_use.pkl, ID-land_cover.pkl (Overture, by extraire.py) and ID-mnt.npy (relief, 20 m, Terrain Tiles)
A house whose height nobody wrote gets a common one: it is a landscape, never a fact to tell. Metres, x = east, z = south, y above the base of the city."""
import sys, os, json, gzip, struct, math, pickle
import numpy as np, mapbox_earcut as ec, shapely, shapely.wkb as wkb
from shapely.geometry import Polygon, box, Point
from shapely.ops import unary_union
from shapely.strtree import STRtree
from PIL import Image, ImageDraw
from scipy import ndimage as nd
ICI = os.path.dirname(os.path.abspath(__file__)) + '/../villes/'; D = sys.argv[1] + '/'
VJ = json.load(open(os.path.dirname(os.path.abspath(__file__)) + '/villes.json', encoding='utf8')); CENTRE = {k: ((v['boite'][0] + v['boite'][2]) / 2, (v['boite'][1] + v['boite'][3]) / 2, v.get('rayon', 3600)) for k, v in VJ.items()}; CENTRE.update(paris=(2.342, 48.85725, 3600), luxembourg=(6.13025, 49.61065, 3200)); ECH = 8      # an eighth of a metre
SANS = dict(paris=['Tour Eiffel', 'Panthéon', 'Sacré', 'Dôme des Invalides', 'Arc de triomphe', 'Arc de Triomphe'], luxembourg=[])
HERBE = {'grass', 'garden', 'park', 'pitch', 'flowerbed', 'meadow', 'village_green', 'allotments', 'scrub', 'heath', 'grassland', 'cemetery', 'golf_course', 'recreation_ground', 'grave_yard', 'farmland', 'crop', 'shrub'}; BOIS = {'forest', 'wood'}

def loin(ident):
    cx, cz, R = CENTRE[ident]; kx, kz = 111320 * math.cos(math.radians(cz)), 111195; lux = ident == 'luxembourg'; vers = lambda g: shapely.transform(g, lambda q: np.column_stack([(q[:, 0] - cx) * kx, (cz - q[:, 1]) * kz]))
    brut = gzip.open(ICI + ident + '.bin.gz').read(); n0 = struct.unpack_from('<I', brut)[0]; T = json.loads(brut[4:4 + n0]); O = 4 + n0; W, H, pas, nx, nz, base = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz', 'base')); ht = np.frombuffer(brut, '<u2', nx * nz, O + T['sol']).reshape(nz, nx) / 50.
    if T.get('niveau') is None: T['niveau'] = VJ[ident].get('niveau', 26.6) - base      # no river on the map itself (a garden), but one further away: its level comes from villes.json
    mnt = np.load(D + ident + '-mnt.npy'); r0 = (mnt.shape[0] - 1) * 10; mnt = nd.gaussian_filter(mnt, 1.2)
    # the relief of the city itself at its edge, the other one further: they are measured differently, so the difference is spread over 500 m
    ville = lambda x, z: nd.map_coordinates(ht, [(np.clip(z, -H, H) + H) / pas, (np.clip(x, -W, W) + W) / pas], order=1, mode='nearest'); autre = lambda x, z: nd.map_coordinates(mnt, [(z + r0) / 20, (x + r0) / 20], order=1, mode='nearest') - base
    def sol(x, z): x, z = np.asarray(x, float), np.asarray(z, float); X, Z = np.clip(x, -W, W), np.clip(z, -H, H); d = np.hypot(x - X, z - Z); k = np.clip(1 - d / 500, 0, 1) ** 1.5; return autre(x, z) + (ville(X, Z) - autre(X, Z)) * k
    carte, cadre = box(-W, -H, W, H), box(-R, -R, R, R)
    lis = lambda t: [(g2, r) for g, r in pickle.load(open(D + ident + '-' + t + '.pkl', 'rb')) if (g2 := vers(wkb.loads(g))).intersects(cadre)]
    # the water, the parks, the woods
    eau = [g.buffer(0) for g, r in lis('water') if g.geom_type.endswith('Polygon') and (r['class'] or r['subtype']) in ('river', 'canal', 'lake', 'water', 'pond', 'basin', 'reservoir') and g.area > 300]; fleuve = unary_union([g.buffer(0) for g, r in lis('water') if g.geom_type.endswith('Polygon') and r['class'] == 'river']).buffer(0) if not lux else Polygon()
    verts, bois, arbres = [], [], []
    for t in ('land_cover', 'land_use', 'land'):
        for g, r in lis(t):
            c = r['class'] or r['subtype']
            if g.geom_type == 'Point': arbres.append((g.x, g.y)) if c == 'tree' else None
            elif g.geom_type.endswith('Polygon'): bois.append(g) if c in BOIS else verts.append(g) if c in HERBE and (lux or t != 'land_cover') else None
    N = 1536; im = Image.new('RGBA', (N, N), (196, 188, 172, 255) if not lux else (168, 176, 128, 255)); dr = ImageDraw.Draw(im); pt = lambda p: ((p[0] + R) * N / 2 / R, (p[1] + R) * N / 2 / R)
    def peins(l, c):
        for g in l:
            for q in getattr(g, 'geoms', [g]):
                if q.geom_type == 'Polygon': dr.polygon([pt(p) for p in q.exterior.coords], fill=c)
    # the blocks
    bat = []; noms = SANS.get(ident) or VJ[ident].get('loin_sans', [])
    for g, r in lis('building'):
        n = (r['names'] or {}).get('primary') or ''; g = g.buffer(0)
        if g.area < 25 or carte.buffer(-2).contains(g.centroid) or not cadre.contains(g.centroid) or any(k in n for k in noms) and g.area > 100: continue
        h = r['height'] or (r['num_floors'] * 3.15 + 1.5 if r['num_floors'] else 0) or ((17 if g.area > 90 else 6) if not lux else (9 if g.area < 260 else 13)); bat.append((g, min(h, 215)))
    peins(verts, (122, 150, 84, 255) if not lux else (134, 160, 88, 255)); peins(bois, (74, 104, 56, 255)); rue = unary_union([g.buffer(14) for g, _ in bat]); peins(getattr(rue, 'geoms', [rue]) if lux else [], (190, 184, 170, 255)); peins(verts if lux else [], (134, 160, 88, 255)); peins(eau, (72, 116, 126, 255) if lux else (72, 116, 126, 0))
    a = np.array(im); im.close(); dossier = ICI + ident + '-loin.webp'; Image.fromarray(a).save(dossier, quality=78, method=6, exact=True)
    pres, loins = [], []; bord = lambda g: math.hypot(max(0, abs(g.centroid.x) - W), max(0, abs(g.centroid.y) - H)); PRES = 260
    lots = {}
    for g, h in bat:
        d = bord(g)
        if d > (1000 if not lux else 1700) and h < 34 and float(sol([g.centroid.x], [g.centroid.y])[0]) < (22 if not lux else 60): continue      # low houses behind the others: nobody sees them
        k = min((9, 14, 19, 24, 31, 45, 70, 110, 220), key=lambda q: abs(q - h)) if d < PRES or h > 34 else (8 if h < 11 else 18 if h < 26 else 30); lots.setdefault((d < PRES, k, int((g.centroid.x + R) // 600), int((g.centroid.y + R) // 600)), []).append((g, h))
    V, I = [], []; HT = [0, 0]
    def mur(pol, y0, y1, st, c, pied):
        for an in [pol.exterior] + [i for i in pol.interiors]:
            L = list(an.coords); 
            for p, q in zip(L, L[1:]):
                d = math.dist(p, q)
                if d < .4: continue
                n = len(V); u = max(1, round(d / 3)) if d > 2 else .3
                for s, y in ((0, y0), (1, y0), (1, y1), (0, y1)): w = q if s else p; V.append((w[0], y, w[1], s * u * 100, (y - pied) * 50, st, *c))
                I.extend((n, n + 1, n + 2, n, n + 2, n + 3))
    def toit(pol, y, st, c): an = [list(r.coords)[:-1] for r in [pol.exterior, *pol.interiors]]; P = np.array([p for r in an for p in r]); n = len(V); V.extend((x, y, z, 0, 50, st, *c) for x, z in P); I.extend(n + int(k) for k in ec.triangulate_float64(P, np.cumsum([len(r) for r in an]).astype(np.uint32)))
    CREME = [(234, 222, 198), (226, 214, 190), (240, 230, 208), (222, 208, 182), (230, 220, 202)] if not lux else [(236, 222, 196), (242, 232, 214), (229, 205, 170), (222, 214, 200), (216, 204, 190)]; nb = 0
    for (pr, k, _, _), l in sorted(lots.items(), key=lambda a: a[0]):
        g, h = [q for q, _ in l], float(np.average([q for _, q in l], weights=[q.area for q, _ in l])); m = .8 if pr else 7 if h < 34 else 1; U = unary_union([q.buffer(m, join_style=2) for q in g]).buffer(-m, join_style=2)
        for q in getattr(U, 'geoms', [U]):
            if q.geom_type != 'Polygon' or q.area < (70 if pr else 500 if h < 34 else 90): continue
            q = q.simplify(2 if pr else 7 if h < 34 else 2); q = Polygon(q.exterior, [i for i in q.interiors if Polygon(i).area > (400 if pr else 4000)]).buffer(0)
            if q.geom_type != 'Polygon' or q.is_empty: continue
            nb += 1; e = np.array(q.exterior.coords); y = sol(e[:, 0], e[:, 1]); pied, bas = float(np.median(y)), float(y.min()) - 1.5; c = CREME[nb % 5]; tour = h > 34; st = 2 if tour else 1 if not lux else 0
            if tour: c = (150, 160, 170)
            comble = 0 if tour or not pr or h < 12 else 3.2; corps = pied + h - comble; mur(q, bas, corps, st, c, pied); toit(q, corps, 5, (148, 152, 158) if not lux else (104, 106, 114))
            if comble:
                q2 = q.buffer(-1.7, join_style=2); [(mur(z, corps - .1, pied + h, 5, (128, 134, 144) if not lux else (92, 94, 104), pied), toit(z, pied + h, 5, (150, 154, 160) if not lux else (104, 106, 114))) for z in getattr(q2, 'geoms', [q2]) if z.geom_type == 'Polygon' and z.area > 30]
    # the banks of the river, outside the map
    if not fleuve.is_empty:
        b = fleuve.simplify(3).boundary.intersection(cadre).difference(carte.buffer(1))
        for l in getattr(b, 'geoms', [b]):
            L = list(l.coords)
            for p, q in zip(L, L[1:]): n = len(V); y0, y1 = (float(v) for v in sol([p[0], q[0]], [p[1], q[1]])); [V.append((w[0], y, w[1], 0, 50, 10, 214, 202, 180)) for w, y in ((p, T['niveau'] - 1), (q, T['niveau'] - 1), (q, y1 + .4), (p, y0 + .4))]; I.extend((n, n + 1, n + 2, n, n + 2, n + 3))
        f = D + ident + '-infrastructure.pkl'
        if os.path.exists(f):      # its other bridges: a deck and round piers in between
            P0 = [q for g, r in lis('infrastructure') if g.geom_type.endswith('Polygon') and (r['class'] or r['subtype']) == 'bridge' and g.area > 200 and g.intersects(fleuve) and not carte.buffer(-20).intersects(g.centroid) for q in [g.buffer(1)]]; U = unary_union(P0); 
            for q in getattr(U, 'geoms', [U]):
                q = Polygon(q.exterior).buffer(-1).simplify(1)
                if q.geom_type != 'Polygon' or q.area < 300: continue
                e = np.array(q.exterior.coords); y = float(np.percentile(sol(e[:, 0], e[:, 1]), 80)) + .8; mur(q, y - 1.8, y + .9, 10, (212, 200, 178), y); toit(q, y, 6, (176, 174, 170)); R4 = list(q.minimum_rotated_rectangle.exterior.coords); a4, b4, c4 = R4[:3]
                if math.dist(a4, b4) < math.dist(b4, c4): a4, b4, c4 = b4, c4, R4[3]
                n = max(2, round(math.dist(a4, b4) / 30))
                for k in range(1, n): x, z = a4[0] + (b4[0] - a4[0]) * k / n, a4[1] + (b4[1] - a4[1]) * k / n; dx, dz = (b4[0] - a4[0]) / math.dist(a4, b4) * 2.4, (b4[1] - a4[1]) / math.dist(a4, b4) * 2.4; vx, vz = c4[0] - b4[0], c4[1] - b4[1]; p = Polygon([(x - dx, z - dz), (x + dx, z + dz), (x + dx + vx, z + dz + vz), (x - dx + vx, z - dz + vz)]); mur(p, T['niveau'] - 1, y - 1.5, 10, (212, 200, 178), y)
    # the relief: small squares near the map, large ones far away
    def axe(M, p):
        f = [p]; q = 25
        while f[-1] < R: f.append(min(R, f[-1] + q)); q = min(150, q * 1.25)
        return [-x for x in f[:0:-1]] + list(np.arange(-p, p + 1, pas * 2 if 2 * p % (pas * 2) == 0 else pas)) + f[1:]
    ax, az = axe(R, W), axe(R, H); X, Z = np.meshgrid(ax, az); Y = sol(X, Z); S0 = np.stack([X, Y, Z], -1).reshape(-1, 3); SI = []; m = len(ax)
    for j in range(len(az) - 1):
        for i in range(m - 1):
            if ax[i] >= -W and ax[i + 1] <= W and az[j] >= -H and az[j + 1] <= H: continue
            a = j * m + i; SI += [a, a + m, a + 1, a + 1, a + m, a + m + 1]
    us = np.unique(SI); nv = np.zeros(len(S0), int); nv[us] = np.arange(len(us)); SI = nv[SI]; S0 = S0[us]
    # the trees: those of the map near it, and the woods
    rng = np.random.default_rng(4); A = []; UB = STRtree([g for g, _ in bat]); 
    for x, z in arbres:
        d = math.hypot(max(0, abs(x) - W), max(0, abs(z) - H))
        if 1 < d < 520 and rng.random() < (1 if d < 180 else .45): A.append((x, z, 9 + rng.random() * 5))
    for g in bois:
        g = g.buffer(0).intersection(box(-W - 1500, -H - 1500, W + 1500, H + 1500))
        if g.is_empty: continue
        shapely.prepare(g); x0, z0, x1, z1 = g.bounds; n = int(g.area / (260 if lux else 500))
        for x, z in zip(rng.uniform(x0, x1, n * 2), rng.uniform(z0, z1, n * 2)):
            d = math.hypot(max(0, abs(x) - W), max(0, abs(z) - H))
            if 1 < d < 1500 and rng.random() < 1 - d / 1700 and g.contains(Point(x, z)): A.append((x, z, 12 + rng.random() * 8))
    if len(A) > 3600: A = [A[i] for i in rng.choice(len(A), 3600, replace=False)]
    A = np.array(A); A = np.column_stack([A[:, 0], sol(A[:, 0], A[:, 1]), A[:, 1], A[:, 2]])
    blocs, o = [], 0
    def mets(b):
        nonlocal o; b = bytes(b); b += b'\0' * (-len(b) % 4); blocs.append(b); r = o; o += len(b); return r
    # by squares of 1,200 m, so that what is behind the eye is not drawn
    K = np.array(V, dtype=float); I = np.array(I).reshape(-1, 3); m3 = K[I].mean(1); sec = (np.floor((m3[:, 0] + 9600) / 1200) * 16 + np.floor((m3[:, 2] + 9600) / 1200)).astype(int); q = []
    for k in np.unique(sec):
        J = I[sec == k]
        if not len(J): continue
        us = np.unique(J); nv = np.zeros(len(K), int); nv[us] = np.arange(len(us)); q.append(dict(n=len(us), i=J.size, p=mets(np.round(K[us, :3] * ECH).astype('<i2').tobytes()), u=mets(np.clip(K[us, 3:5], -32000, 32000).astype('<i2').tobytes()), s=mets(K[us, 5:9].astype('u1').tobytes()), x=mets(nv[J].astype('<u4').tobytes())))
    tete = dict(R=R, ech=ECH, q=q, sol=[len(S0), mets(np.round(S0 * [ECH, 32, ECH]).astype('<i2').tobytes()), len(SI), mets(np.array(SI, '<u2' if len(S0) < 65536 else '<u4').tobytes())], arbres=[len(A), mets(np.round(A * ECH).astype('<i2').tobytes())], monuments=[[n, round((lo - cx) * kx, 1), round((cz - la) * kz, 1), round(float(sol([(lo - cx) * kx], [(cz - la) * kz])[0]), 1)] for n, la, lo in (MON.get(ident) or VJ[ident].get('grands', []))])
    j = json.dumps(tete, separators=(',', ':')).encode(); j += b' ' * (-len(j) % 4); gz = gzip.compress(struct.pack('<I', len(j)) + j + b''.join(blocs), 9, mtime=0); open(ICI + ident + '-loin.bin.gz', 'wb').write(gz)
    print(ident, nb, 'blocks', len(I), 'triangles', len(SI) // 3, 'ground', len(A), 'trees', round(len(gz) / 1e3), 'KB', round(os.path.getsize(dossier) / 1e3), 'KB picture', tete['monuments'])

MON = dict(paris=[('eiffel', 48.85837, 2.29448), ('invalides', 48.855, 2.31255), ('pantheon', 48.84622, 2.34641), ('sacre', 48.8867, 2.3431), ('arc', 48.87379, 2.29504)], luxembourg=[])
for v in sys.argv[2:]: loin(v)
