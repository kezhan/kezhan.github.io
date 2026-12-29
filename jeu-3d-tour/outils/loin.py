#!/usr/bin/env python3
"""The far city, seen from the top: blocks of houses, high buildings, streets, parks and the Seine over 11 km by 8, for both places.

  python3 jeu-3d-tour/outils/loin.py prendre FOLDER      (reads Overture Maps / OpenStreetMap; needs pyarrow, shapely; one minute)
  python3 jeu-3d-tour/outils/loin.py faire FOLDER        (numpy scipy shapely pillow; one minute) -> villes/loin.bin.gz, villes/loin-sol.webp
Frame: x east, z south, in metres from the middle of the Eiffel Tower; ville.js turns it for each place. Heights: measured, else floors, else the neighbours."""
import sys, os, json, math, gzip, struct, time, io, urllib.request, collections
import concurrent.futures as F
ICI = os.path.dirname(os.path.abspath(__file__)); OUT = os.path.join(ICI, '../villes'); quoi, DOS = sys.argv[1], sys.argv[2]
B = (2.222, 48.832, 2.372, 48.902); LON, LAT = 2.2945, 48.85826; t0 = time.time(); dit = lambda *a: print('%4.0f s' % (time.time() - t0), *a, flush=True)
if quoi == 'prendre':
    src = open(os.path.join(ICI, '../../outils-jeux/lieux/extraire.py'), encoding='utf8').read().rsplit('\nmain()', 1)[0]; exec(src); version = lister('release/', 'dossier')[-1]
    for t in ('base/water', 'base/land_use', 'transportation/segment', 'buildings/building'):
        with F.ThreadPoolExecutor(12) as e: L = [x for l in e.map(lambda a: lire(a[0], a[1], B), lister(version + 'theme=' + t.split('/')[0] + '/type=' + t.split('/')[1] + '/')) for x in l]
        out = []; arr = lambda c: [[round(x, 6), round(y, 6)] for x, y in c]
        for g, p in L:
            c = p.get('class') or p.get('subtype'); n = (p.get('names') or {}).get('primary') if p.get('names') else None
            if t.endswith('segment') and (p.get('subtype') != 'road' or c in ('footway', 'path', 'steps', 'cycleway', 'service', 'pedestrian', 'track', 'bridleway')): continue
            if g.geom_type in ('Polygon', 'MultiPolygon'): out += [{'n': n, 'c': c, 'h': p.get('height'), 'e': p.get('num_floors'), 'p': arr(a.exterior.coords), 't': [arr(i.coords) for i in a.interiors]} for a in ([g] if g.geom_type == 'Polygon' else g.geoms)]
            elif g.geom_type == 'LineString': out.append({'n': n, 'c': c, 'p': arr(g.coords)})
        json.dump(out, open(os.path.join(DOS, 'loin-' + t.split('/')[1] + '.json'), 'w'), ensure_ascii=False); dit(t, len(out))
    sys.exit()
import numpy as np
from PIL import Image, ImageDraw
from scipy import ndimage as ND
from shapely.geometry import Polygon
from shapely import unary_union, STRtree
from shapely.geometry import LineString, Point
import multiprocessing
Image.MAX_IMAGE_PIXELS = None
KX, KZ = 111320 * math.cos(math.radians(LAT)), 111195; m = lambda p: ((p[0] - LON) * KX, (LAT - p[1]) * KZ); lis = lambda n: json.load(open(os.path.join(DOS, 'loin-%s.json' % n)))
CAD = (*m((B[0], B[3])), *m((B[2], B[1]))); PRES = ((2.279, 48.8475, 2.311, 48.868), (2.226, 48.8845, 2.2515, 48.8965)); PR = [(*m((b[0], b[3])), *m((b[2], b[1]))) for b in PRES]
# what is not a building standing in the street: the outline of an underground station (no height, no floors, under the road), and the monuments that the game draws itself
RUES = [LineString([m(q) for q in o['p']]).buffer(5) for o in lis('segment') if o['c'] in ('motorway', 'trunk', 'primary', 'secondary', 'tertiary', 'residential', 'unclassified') and len(o['p']) > 1]; ARBRE = STRtree(RUES)
FAITS = [Point(*m(p)).buffer(12) for p in ((2.29504, 48.87378), (2.34303, 48.88672))]      # the Arc de Triomphe, the Sacré-Cœur
def fantome(g, o):
    if any(g.contains(f) for f in FAITS) and g.area < 9000: return True
    if o['h'] or o['e']: return False
    if o['c'] == 'transportation': return True
    i = ARBRE.query(g); return not o['c'] and len(i) > 0 and unary_union([RUES[k] for k in i]).intersection(g).area > .4 * g.area
C = 260; par = collections.defaultdict(list); hauts = []
for o in lis('building'):
    p = [m(q) for q in o['p']]; g = Polygon(p, [[m(q) for q in t] for t in o['t']]); g = g if g.is_valid else g.buffer(0)
    if g.is_empty or g.area < 40: continue
    if fantome(g, o): print('left out:', o['n'], round(g.area)); continue
    h = o['h'] or (o['e'] * 3.05 + 2.5 if o['e'] else None); c = g.centroid
    if h and h > 44: hauts.append((g, h, o['e'] or 0)); continue
    par[int(c.x // C), int(c.y // C)].append((g, h))
def bloc(a):
    k, l = a; H = [h for g, h in l if h and g.area > 90]; med = float(np.median(H)) if H else 16; r = []; u = unary_union([g.buffer(2.6, join_style=2) for g, _ in l]).buffer(-2.6, join_style=2).simplify(4.5)
    for g in getattr(u, 'geoms', [u]):
        if g.is_empty or g.geom_type != 'Polygon' or g.area < 260: continue
        d = math.hypot(g.centroid.x, g.centroid.y); d2 = math.hypot(g.centroid.x + 4300, g.centroid.y + 3800)
        if min(d, d2) > 3600: g = g.simplify(8)
        if min(d, d2) > 3600 and g.area < 700: continue
        hh = [(h, x.area) for x, h in l if h and g.intersects(x)]; r.append((g if g.is_valid else g.buffer(0), round(sum(a * b for a, b in hh) / sum(b for _, b in hh), 1) if hh else med))
    return r
if __name__ == '__main__':
    with multiprocessing.get_context('fork').Pool(4) as P: blocs = [x for r in P.imap(bloc, par.items(), 16) for x in r]
    dit(len(blocs), 'blocks,', len(hauts), 'high buildings')
    # ground height, every 90 m, zero at the tower
    z = 13; n = 2 ** z; tx = lambda l: (l + 180) / 360 * n; ty = lambda a: (1 - math.asinh(math.tan(math.radians(a))) / math.pi) / 2 * n; X0, X1, Y0, Y1 = int(tx(B[0])), int(tx(B[2])), int(ty(B[3])), int(ty(B[1])); G = np.zeros(((Y1 - Y0 + 1) * 256, (X1 - X0 + 1) * 256))
    def tuile(k): return k, np.asarray(Image.open(io.BytesIO(urllib.request.urlopen('https://s3.amazonaws.com/elevation-tiles-prod/terrarium/%d/%d/%d.png' % (z, *k), timeout=60).read())).convert('RGB')).astype(float)
    with F.ThreadPoolExecutor(8) as e:
        for (x, y), t in e.map(tuile, [(x, y) for x in range(X0, X1 + 1) for y in range(Y0, Y1 + 1)]): G[(y - Y0) * 256:(y - Y0 + 1) * 256, (x - X0) * 256:(x - X0 + 1) * 256] = t[:, :, 0] * 256 + t[:, :, 1] + t[:, :, 2] / 256 - 32768
    G = ND.gaussian_filter(ND.grey_erosion(G, size=(5, 5)), 4); alt = lambda x, y: float(G[min(G.shape[0] - 1, int((ty(LAT - y / KZ) - Y0) * 256)), min(G.shape[1] - 1, int((tx(LON + x / KX) - X0) * 256))]); ref = alt(0, 0)
    NX, NZ = 124, 88; HS = [round((alt(CAD[0] + (CAD[2] - CAD[0]) * i / (NX - 1), CAD[1] + (CAD[3] - CAD[1]) * j / (NZ - 1)) - ref) * 10) for j in range(NZ) for i in range(NX)]
    U = .4; q = lambda v: round(v / U); ccw = lambda p: p if sum(a[0] * b[1] - b[0] * a[1] for a, b in zip(p, p[1:] + p[:1])) > 0 else p[::-1]
    bt, an, pt = [], [], []; rng = np.random.default_rng(3)
    for g, h, haut, e in [(g, h, 0, 0) for g, h in blocs] + [(g.simplify(1.5), h, 1, e) for g, h, e in hauts]:
        if g.is_empty or g.geom_type != 'Polygon': continue
        A = [ccw([(q(x), q(z)) for x, z in g.exterior.coords[:-1]])] + [ccw([(q(x), q(z)) for x, z in i.coords[:-1]])[::-1] for i in g.interiors if Polygon(i).area > 350]; A = [[p for i, p in enumerate(a) if p != a[i - 1]] for a in A]
        if any(len(a) < 3 for a in A) or len(A) > 200: A = A[:1]
        if len(A[0]) < 3: continue
        y = min(alt(x, z_) for x, z_ in list(g.exterior.coords)[::3]) - ref; bt += [round(y * 10), 0, round(h * 10), 0, 0, 3 if haut else 7, max(1, int(e or round(h / 3.1))), int(rng.integers(256)), len(A)]
        for a in A:
            an.append(len(a)); px = pz = 0
            for i, (x, z_) in enumerate(a): pt += [x - px, z_ - pz]; px, pz = x, z_
    dit(len(bt) // 9, 'volumes,', len(pt) // 2, 'points')
    # the ground: red roads, green parks, blue water
    W, H, K = 2048, round(2048 * (CAD[3] - CAD[1]) / (CAD[2] - CAD[0])), 3; T = [Image.new('L', (W * K, H * K), 0) for _ in range(3)]; d = [ImageDraw.Draw(t) for t in T]; e = W * K / (CAD[2] - CAD[0]); P = lambda l: [((x - CAD[0]) * e, (z_ - CAD[1]) * e) for x, z_ in map(m, l)]
    for o in lis('land_use'):
        if o['c'] in ('park', 'garden', 'grass', 'wood', 'forest', 'cemetery', 'meadow', 'scrub', 'golf_course', 'recreation_ground', 'grassland', 'pitch', 'nature_reserve') and len(o['p']) > 2 and 't' in o: d[1].polygon(P(o['p']), fill=255)
    L_ = dict(motorway=18, trunk=16, primary=18, secondary=15, tertiary=12, residential=8, unclassified=8, living_street=7)
    for o in lis('segment'):
        if o['c'] in L_: d[0].line(P(o['p']), fill=255, width=max(1, round(L_[o['c']] * e)))
    for o in lis('water'):
        if 't' in o and len(o['p']) > 2: d[2].polygon(P(o['p']), fill=255); [d[2].polygon(P(t), fill=0) for t in o['t'] if len(t) > 2]
    Image.merge('RGB', [t.resize((W, H), Image.BOX) for t in T]).save(os.path.join(OUT, 'loin-sol.webp'), quality=52, method=6)
    AR = {'bat': np.array(bt, np.int16), 'anneaux': np.array(an, np.uint16), 'points': np.array(pt, np.int16), 'relief': np.array(HS, np.int16)}; tete = {'cadre': [round(v, 1) for v in CAD], 'unite': U, 'grille': [NX, NZ], 'origine': [LON, LAT], 'pres': {'tour': [round(v) for v in PR[0]], 'defense': [round(v) for v in PR[1]]}, 'tableaux': {}}; o_ = 0; corps = b''
    for k, a in AR.items(): b = a.tobytes(); tete['tableaux'][k] = [a.dtype.name, o_, a.size]; b += b'\0' * (-len(b) % 4); corps += b; o_ += len(b)
    t = json.dumps(tete, separators=(',', ':')).encode(); t += b' ' * (-len(t) % 4); z_ = gzip.compress(struct.pack('<I', len(t)) + t + corps, 9, mtime=0); open(os.path.join(OUT, 'loin.bin.gz'), 'wb').write(z_); dit('written', len(z_) // 1024, 'KB +', os.path.getsize(os.path.join(OUT, 'loin-sol.webp')) // 1024, 'KB')
