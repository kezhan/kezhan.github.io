#!/usr/bin/env python3
"""A true piece of city for the game: footprints and heights from open map data, real light baked with Blender, one small file.

  1. python3 outils-jeux/lieux/extraire.py 2.279,48.8475,2.311,48.868 tour.json      (La Défense: 2.226,48.8845,2.2515,48.8965 defense.json)
  2. pip install bpy numpy scipy shapely pillow      (checked with bpy 5.3)
  3. python3 jeu-3d-tour/outils/ville.py tour tour.json      or      defense defense.json      [--spp=48] [--sec: no light, one minute less]

Writes in villes/: <place>.bin.gz (buildings, trees, lamps, benches, river, bridges, ground height), <place>-sol.webp and <place>-pres.webp
(what the ground is: red road, green grass, blue path, as distances to the edge, so that the page draws sharp edges from a small picture),
<place>-lum.webp and <place>-lumpres.webp (red: sky seen from the ground; green: sun; blue: water), <place>-pas.png (where one can walk).
The ground heights come from the public Terrain Tiles on AWS (terrarium). Heights nobody measured are estimated from the neighbours: never told as facts.
Frames: the data is x east, z south around its middle; the game is turned so that its axis is z (tower: the river at -z; La Défense: the Arche at -z)."""
import multiprocessing, sys, os, json, math, gzip, struct, random, io, time, urllib.request
import concurrent.futures as F
import numpy as np
from PIL import Image, ImageDraw
from scipy import ndimage as ND
from shapely.geometry import Polygon, Point, LineString, box
from shapely.strtree import STRtree
from shapely.validation import make_valid
from shapely import affinity
t0 = time.time(); dit = lambda *a: print('%4.0f s' % (time.time() - t0), *a, flush=True)
ICI = os.path.dirname(os.path.abspath(__file__)); OUT = os.path.join(ICI, '../villes')
opt = dict(a[2:].split('=', 1) if '=' in a else (a[2:], '1') for a in sys.argv[1:] if a.startswith('--')); arg = [a for a in sys.argv[1:] if not a.startswith('--')]
QUOI, SRC = arg[0], arg[1]; SPP = int(opt.get('spp', 48)); SEC = 'sec' in opt; R = random.Random(5)
rad = math.radians
# origine: lon, lat ; tourne: degrees between the data and the game ; soleil: where the light comes from (game x, y, z) ; pres: x0, z0, x1, z1 walked zone ; plat: always flat there
LIEUX = {
    'tour': dict(origine=None, tourne=45.8, soleil=None, pres=(-256, -352, 256, 768), haut=14, plat=[(-256, -345, 256, 768)], terrasse=(-52, -720, 52, -572)),
    'defense': dict(origine=(2.23587, 48.89256), tourne=None, soleil=(.55, .95, .62), pres=(-190, -80, 190, 720), haut=0, plat=[(-9e3, -9e3, 9e3, 9e3)], terrasse=None)}
L = LIEUX[QUOI]; D = json.load(open(SRC, encoding='utf8'))
lon0, lat0 = D['centre']; kx, kz = 111320 * math.cos(rad(lat0)), 111195
vers = lambda lon, lat: ((lon - lon0) * kx, (lat0 - lat) * kz)
if QUOI == 'tour': O = (-36.55, -56.75); A = rad(L['tourne'])
else:
    O = vers(*L['origine']); a = vers(2.29504, 48.87378); dx, dz = a[0] - O[0], a[1] - O[1]; A = math.atan2(dx, dz); dit('axis turned by', round(math.degrees(A), 2))      # +z goes to the Arc de Triomphe
ca, sa = math.cos(A), math.sin(A)
def jeu(p): x, z = p[0] - O[0], p[1] - O[1]; return (x * ca - z * sa, x * sa + z * ca)
def data(p): return (p[0] * ca + p[1] * sa + O[0], -p[0] * sa + p[1] * ca + O[1])
if QUOI == 'tour':      # the sun of secrets.js, 2.2 hours after noon in June
    la, de, H = rad(48.86), rad(23.44), 2.2 * rad(15); se = math.sin(la) * math.sin(de) + math.cos(la) * math.cos(de) * math.cos(H); el = math.asin(se)
    az = math.atan2(math.cos(de) * math.sin(H) / math.cos(el), (se * math.sin(la) - math.sin(de)) / (math.cos(el) * math.cos(la))); L['soleil'] = (-math.cos(az - rad(45)) * math.cos(el), math.sin(el), -math.sin(az - rad(45)) * math.cos(el))
SOL = np.array(L['soleil']) / np.linalg.norm(L['soleil'])

# ---------- ground height ----------
def relief():
    z = 14; n = 2 ** z; tx = lambda l: (l + 180) / 360 * n; ty = lambda a: (1 - math.asinh(math.tan(rad(a))) / math.pi) / 2 * n; b = (lon0 - .024, lat0 - .017, lon0 + .024, lat0 + .017); X0, X1, Y0, Y1 = int(tx(b[0])), int(tx(b[2])), int(ty(b[3])), int(ty(b[1]))
    def g(k): return k, np.asarray(Image.open(io.BytesIO(urllib.request.urlopen('https://s3.amazonaws.com/elevation-tiles-prod/terrarium/%d/%d/%d.png' % (z, *k), timeout=60).read())).convert('RGB')).astype(float)
    G = np.zeros(((Y1 - Y0 + 1) * 256, (X1 - X0 + 1) * 256))
    with F.ThreadPoolExecutor(8) as e:
        for (x, y), t in e.map(g, [(x, y) for x in range(X0, X1 + 1) for y in range(Y0, Y1 + 1)]): G[(y - Y0) * 256:(y - Y0 + 1) * 256, (x - X0) * 256:(x - X0 + 1) * 256] = t[:, :, 0] * 256 + t[:, :, 1] + t[:, :, 2] / 256 - 32768
    G0 = G; G = ND.gaussian_filter(ND.grey_erosion(G, size=(9, 9)), 7)      # roofs are in the measure: keep the low points, then smooth
    lire = lambda x, z_, G=G: G[min(G.shape[0] - 1, max(0, int((ty(lat0 - z_ / kz) - Y0) * 256))), min(G.shape[1] - 1, max(0, int((tx(lon0 + x / kx) - X0) * 256)))]
    lire.point = lambda x, z_: lire(x, z_, G0); return lire
N = 97; DEMI = 1240; brut = relief() if QUOI == 'tour' else None      # a square grid in the game frame
def ecart(p, q): return math.hypot(max(q[0] - p[0], 0, p[0] - q[2]), max(q[1] - p[1], 0, p[1] - q[3]))
def hauteur_sol():
    H = np.zeros((N, N)); 
    if brut is None: return H
    ref = brut(*O)
    for j in range(N):
        for i in range(N):
            p = (-DEMI * 1.42 + i * DEMI * 2.84 / (N - 1), -DEMI * 1.42 + j * DEMI * 2.84 / (N - 1)); h = brut(*data(p)) - ref; h = math.copysign(max(0, abs(h) - 2), h); h = max(h, -1); d = min(ecart(p, q) for q in L['plat']); h *= min(1, d / 90)
            H[j, i] = h
    return H
HS = hauteur_sol(); PAS = DEMI * 2.84 / (N - 1); TERR = None
def sol(x, z):
    u, v = (x + DEMI * 1.42) / PAS, (z + DEMI * 1.42) / PAS; i, j = min(N - 2, max(0, int(u))), min(N - 2, max(0, int(v))); f, g = min(1, max(0, u - i)), min(1, max(0, v - j)); return float((HS[j, i] * (1 - f) + HS[j, i + 1] * f) * (1 - g) + (HS[j + 1, i] * (1 - f) + HS[j + 1, i + 1] * f) * g)
if L['terrasse']:
    q = L['terrasse']; TERR = round(float(brut.point(*data((0, -640))) - brut(*O)) - 2, 1); dit('terrace at', TERR)
    for j in range(N):
        for i in range(N):
            p = (-DEMI * 1.42 + i * PAS, -DEMI * 1.42 + j * PAS); d = ecart(p, (q[0] - 20, q[1], q[2] + 20, q[3])); k = min(1, d / 70); HS[j, i] = TERR * (1 - k) + HS[j, i] * k if p[1] < -500 else min(HS[j, i], TERR * max(0, (-352 - p[1]) / 190))

# ---------- buildings ----------
def poly(o):
    p = Polygon([jeu(q) for q in o['p']], [[jeu(q) for q in t] for t in o.get('trous', [])]); p = p if p.is_valid else make_valid(p); p = p if p.geom_type == 'Polygon' else max((g for g in getattr(p, 'geoms', []) if g.geom_type == 'Polygon'), key=lambda g: g.area, default=None); return p
ps = lambda o: (o.get('n') or '')
B = []; parts = []
for o in D['batiments']:
    g = poly(o)
    if g is None or g.area < 20: continue
    (parts if o.get('part') else B).append(dict(o, g=g))
arbreP = STRtree([p['g'] for p in parts]) if parts else None; garde = []
for o in B:
    c = o['g'].representative_point(); n = ps(o)
    if QUOI == 'tour' and (max(abs(c.x), abs(c.y)) < 80 or 'Carrousel' in n and o['g'].area < 900 or c.x ** 2 + (c.y - 118) ** 2 < 60 ** 2 or abs(c.x) < 46 and 90 < c.y < 800 or abs(c.x) < 78 and -575 < c.y < -330): continue      # the aquarium is under the gardens; the lawns are open
    if QUOI == 'defense' and (n.startswith('Grande Arche') or n == 'CNIT'): continue
    ix = [i for i in arbreP.query(o['g']) if parts[i]['g'].intersection(o['g']).area > .6 * parts[i]['g'].area and parts[i]['h']] if parts else []
    if n == 'CNIT' or QUOI == 'tour': ix = []
    if ix and sum(parts[i]['g'].area for i in ix) > .7 * o['g'].area:
        for i in ix:
            if parts[i]['h'] - (parts[i].get('min') or 0) > 1.5: garde.append(dict(parts[i], n=o.get('n'), e=None))
    else: garde.append(o)
if QUOI == 'defense':
    special = [o['g'] for o in B if ps(o).startswith('Grande Arche') or ps(o) == 'CNIT']; garde = [o for o in garde if not any(o['g'].intersection(s).area > .5 * o['g'].area for s in special)]
B = garde; arbreB = STRtree([o['g'] for o in B]); connus = [(o['h'] if o['h'] else o['e'] * 3.05 + 2.5 if o['e'] else None) for o in B]; mesures = 0
for i, o in enumerate(B):
    a = o['g'].area; h = connus[i]; mesures += o['h'] is not None; o['pres'] = ecart((o['g'].centroid.x, o['g'].centroid.y), L['pres'])
    if h is None:
        v = [connus[j] for j in arbreB.query(o['g'].buffer(45)) if connus[j] and connus[j] < 45 and B[j]['g'].area > 90]; h = float(np.median(v)) if v else (19 if QUOI == 'tour' else 14); h = min(h, 4 + a ** .5 * 1.25) + R.uniform(-1, 1)
        if a < 60: h = min(h, 5)
    o['H'] = max(2.6, h)
dit(len(B), 'buildings,', mesures, 'measured,', sum(o['e'] is not None for o in B), 'with their number of floors')

def ccw(p): return p if sum(a[0] * b[1] - b[0] * a[1] for a, b in zip(p, p[1:] + p[:1])) > 0 else p[::-1]
def retrait(p, d):      # every corner moves inside by d, along its two walls
    n = len(p); out = []
    for i in range(n):
        a, b, c = p[i - 1], p[i], p[(i + 1) % n]; u = (b[0] - a[0], b[1] - a[1]); v = (c[0] - b[0], c[1] - b[1]); lu, lv = math.hypot(*u) or 1, math.hypot(*v) or 1; nu, nv = (-u[1] / lu, u[0] / lu), (-v[1] / lv, v[0] / lv); m = (nu[0] + nv[0], nu[1] + nv[1]); k = 1 + nu[0] * nv[0] + nu[1] * nv[1]
        if k < .3: return None
        out.append((b[0] + m[0] / k * d, b[1] + m[1] / k * d))
    return out
def simple(g, tol):
    s = g.simplify(tol); s = s if s.geom_type == 'Polygon' and s.is_valid and not s.is_empty else g; ext = [(round(x, 1), round(z, 1)) for x, z in s.exterior.coords[:-1]]; ext = [p for i, p in enumerate(ext) if p != ext[i - 1]]
    T = [[(round(x, 1), round(z, 1)) for x, z in t.coords[:-1]] for t in s.interiors if Polygon(t).area > 30]; return [ccw(ext)] + [ccw(t)[::-1] for t in T if len(t) > 2]
sortis = []
for o in B:
    pr = o['pres']
    if pr > 250 and o['g'].area < 45 or pr > 700 and o['g'].area < 90: continue
    an = simple(o['g'], .35 if pr < 120 else .8 if pr < 500 else 1.4)
    if len(an[0]) < 3 or len(an[0]) > 250: continue
    n = ps(o); H = o['H']; mn = float(o.get('min') or 0); e = o['e'] or 0; ancien = QUOI == 'tour' and H < 34 and (H > 11 or o['g'].area > 80)
    if 'Chaillot' in n and H > 20: st, d = 2, 0
    elif H >= 36: st, d = 3, 0
    elif ancien and H > 10: st, d = 0, 1
    elif QUOI == 'defense' and H < 24 and H > 7 and o['g'].area < 900: st, d = 0, 1
    else: st, d = 1, 0
    if H < 6 and o['g'].area < 260: st = 6
    if o['g'].area > 3500 and st == 0 and len(an) == 1: st, d = 2, 0
    toit = 0
    if d:
        for d in (1.9, 1.2, .7):
            q = [retrait(a, d) for a in an]
            if any(x is None for x in q): continue
            P = Polygon(q[0], q[1:]) if len(q[0]) > 2 else None
            if P is not None and P.is_valid and P.area > .3 * o['g'].area and Polygon(q[0]).exterior.is_ccw: toit = d; break
    ht = min(4.2, H * .2) if toit else 0; cx, cz = o['g'].centroid.x, o['g'].centroid.y; bas = min(sol(x, z) for x, z in an[0])
    sortis.append(dict(an=an, mur=H - ht, ht=ht, d=toit, y=bas, mn=mn, st=st, e=int(e or max(1, round((H - ht) / (3.05 if st == 0 else 3.6)))), t=R.randrange(256), n=n, pr=pr))
# walls hidden by a neighbour of the same height or more: not drawn, and a chimney stands there
polys = [Polygon(s['an'][0]) for s in sortis]; polys = [p if p.is_valid else p.buffer(0) for p in polys]; AR = STRtree(polys); caches = 0
for i, s in enumerate(sortis):
    s['cache'] = []
    for a in s['an']:
        c = []
        for p, q in zip(a, a[1:] + a[:1]):
            l = math.hypot(q[0] - p[0], q[1] - p[1]) or 1; nx, nz = (q[1] - p[1]) / l * .7, -(q[0] - p[0]) / l * .7; k = 0
            for f in (.12, .5, .88):
                pt = Point(p[0] + (q[0] - p[0]) * f + nx, p[1] + (q[1] - p[1]) * f + nz); k += any(j != i and polys[j].contains(pt) and sortis[j]['mur'] + sortis[j]['y'] >= s['mur'] + s['y'] - 1.2 and sortis[j]['mn'] <= s['mn'] for j in AR.query(pt))
            c.append(k == 3); caches += k == 3
        s['cache'].append(c)
aretes = sum(len(a) for s in sortis for a in s['an']); dit(len(sortis), 'kept,', aretes, 'walls,', caches, 'hidden')

# ---------- trees, lamps, benches ----------
eaux = [poly(o) for o in D['eau']]; eaux = [e for e in eaux if e is not None]; seine = [poly(o) for o in D['eau'] if o.get('n') == 'La Seine']; ponts = [(ps(o), poly(o)) for o in D['terrains'] if o.get('c') == 'bridge' and poly(o) is not None and seine and poly(o).intersection(seine[0]).area > 200]
libres = [(24, 112, 13), (-26, 108, 12), (0, 125, 12), (37, 108, 12), (4, 142, 7), (0, 0, 66)] if QUOI == 'tour' else []
arbres, objets = [], []
def planter(x, z):
    if any(math.hypot(x - a, z - b) < r for a, b, r in libres) or QUOI == 'tour' and abs(x) < 7 and 60 < z < 420: return
    p = Point(x, z)
    if any(polys[j].contains(p) for j in AR.query(p)): return
    arbres.append((x, z, R.uniform(8.5, 13.5) if QUOI == 'tour' else R.uniform(6, 10)))
for o in D['points']:
    if o['c'] == 'tree': planter(*jeu(o['p']))
    elif o['c'] in ('street_lamp', 'bench') and ecart(jeu(o['p']), L['pres']) < 1: objets.append((0 if o['c'] == 'street_lamp' else 1, *jeu(o['p'])))
    elif o['c'] == 'tree_row' and 'l' in o:
        l = LineString([jeu(p) for p in o['l']]); [planter(*l.interpolate(k * 8).coords[0]) for k in range(int(l.length / 8) + 1)] if l.length > 4 else 0
dit(len(arbres), 'trees,', len(objets), 'lamps and benches,', len(ponts), 'bridges', [n for n, _ in ponts])

# ---------- what the ground is ----------
LARG = dict(motorway=16, primary=13, secondary=12, tertiary=10, residential=7.5, unclassified=7, living_street=6, service=4.5, busway=6, unknown=0); W2 = max(D and [1240])
def classes(cadre, tourne, pas):      # three pictures, four times finer than the result
    k = 2; w, h = int((cadre[2] - cadre[0]) / pas), int((cadre[3] - cadre[1]) / pas); T = [Image.new('L', (w * k, h * k), 0) for _ in range(4)]; d = [ImageDraw.Draw(t) for t in T]
    ici = (lambda p: jeu(p)) if tourne else (lambda p: p); P = lambda l: [((x - cadre[0]) / pas * k, (z - cadre[1]) / pas * k) for x, z in (ici(p) for p in l)]
    def aire(o, i, v=255):
        q = P(o['p']); 
        if len(q) > 2: d[i].polygon(q, fill=v)
        for t in o.get('trous', []): len(t) > 2 and d[i].polygon(P(t), fill=255 - v)
    vert = ('park', 'garden', 'grass', 'meadow', 'scrub', 'flowerbed', 'wood', 'forest', 'cemetery', 'pitch', 'recreation_ground', 'dog_park', 'allotments')
    aireD = lambda o: abs(sum(a[0] * b[1] - b[0] * a[1] for a, b in zip(o['p'], o['p'][1:] + o['p'][:1])))
    for o in sorted(D['terrains'], key=lambda o: -aireD(o)):
        c = o.get('c')
        if c in vert: aire(dict(p=o['p']), 1); aire(dict(p=o['p']), 2, 0)
        elif c in ('pedestrian', 'plaza', 'playground', 'platform', 'track') and o.get('p'): aire(dict(p=o['p']), 2); aire(dict(p=o['p']), 1, 0)
    parcs = [Polygon(o['p']) for o in D['terrains'] if o.get('c') in ('park', 'garden') and len(o['p']) > 2 and aireD(o) > 1500]; parcs = [p if p.is_valid else p.buffer(0) for p in parcs]; AP = STRtree(parcs)
    def trait(o, l, i, v):
        q = P(o['p']); r = l / pas * k; d[i].line(q, fill=v, width=max(1, round(r)), joint='curve')
        for x, z in (q[0], q[-1]): d[i].ellipse((x - r / 2, z - r / 2, x + r / 2, z + r / 2), fill=v)
    for o in D['chemins']:
        c = o.get('c')
        if c in ('footway', 'path', 'steps', 'pedestrian', 'cycleway', 'track'):
            m = Point(o['p'][len(o['p']) // 2])
            if c == 'pedestrian' or any(parcs[j].contains(m) for j in AP.query(m)): l = 7 if c == 'pedestrian' else 3.4; trait(o, l, 2, 255); trait(o, l, 1, 0)
        elif LARG.get(c): trait(o, LARG[c], 0, 255); trait(o, LARG[c], 1, 0); trait(o, LARG[c], 2, 0)
    for o in D['eau']: aire(o, 3)
    if QUOI == 'tour':      # the bridges are objects, not ground
        for i in range(3): [d[i].polygon(P(o['p']), fill=0) for o in D['eau'] if o.get('n') == 'La Seine']
    return [np.asarray(t) > 127 for t in T], k
def bords(a):      # signed distance to the edge, 0.5 on the edge
    m, k, pas = a; rayon = 3.0; s = ND.distance_transform_edt(m) - ND.distance_transform_edt(~m); s = ND.uniform_filter(s, k)[k // 2::k, k // 2::k] / k * pas; return np.clip(127.5 + s / (pas * rayon) * 127.5, 0, 255).astype(np.uint8)
GR = (-1240, -1240, 1240, 1240); TL = 2048; pasG = 2480 / TL; PR = L['pres']; pasP = .5
sorties = {}; BASSIN = multiprocessing.get_context('fork').Pool(4)
for nom, cadre, tourne, pas in (('sol', GR, False, pasG), ('pres', PR, True, pasP)):
    m, k = classes(cadre, tourne, pas); sorties[nom] = BASSIN.map(bords, [(x, k, pas) for x in m]); dit('ground', nom, sorties[nom][0].shape); Image.fromarray(np.dstack(sorties[nom][:3])).save(os.path.join(OUT, f'{QUOI}-{nom}.webp'), quality=82, method=6)
BASSIN.close()
# where one can walk, a point every metre
w, h = int(PR[2] - PR[0]), int(PR[3] - PR[1]); M = Image.new('L', (w, h), 255); d = ImageDraw.Draw(M); Q = lambda c: [(x - PR[0], z - PR[1]) for x, z in c]
for e in eaux: d.polygon(Q(e.exterior.coords), fill=0)
for n, p in ponts: d.polygon(Q(p.buffer(-1.6).exterior.coords), fill=255) if p.buffer(-1.6).geom_type == 'Polygon' else 0
for s in sortis:
    if s['pr'] < 5 and s['mn'] < 2.5: d.polygon(Q(s['an'][0]), fill=0)
M = Image.fromarray(np.where(np.asarray(M) > 127, ND.minimum_filter(np.asarray(M), 3), 0).astype(np.uint8)).convert('1'); M.save(os.path.join(OUT, f'{QUOI}-pas.png'), optimize=True)

# ---------- light, baked by Cycles ----------
EP = []      # one probe: a tiny triangle in front of the wall
for s in sortis:
    for a, c in zip(s['an'], s['cache']):
        for p, q in zip(a, a[1:] + a[:1]):
            l = math.hypot(q[0] - p[0], q[1] - p[1]) or 1; ux, uz = (q[0] - p[0]) / l, (q[1] - p[1]) / l; nx, nz = uz, -ux; e = min(.8, l * .3)
            for f, y in ((e, s['mn'] + .7), (l - e, s['mn'] + .7), (l - e, s['mur'] - .5), (e, s['mur'] - .5)): EP.append((p[0] + ux * f + nx * .25, s['y'] + y, p[1] + uz * f + nz * .25, nx, nz))
EP = np.array(EP, dtype=float); lum = np.full((len(EP), 2), 255, np.uint8)
def cuire():
    import bpy
    bpy.ops.wm.read_factory_settings(use_empty=True); S = bpy.context.scene; S.render.engine = 'CYCLES'; S.cycles.samples = SPP; S.cycles.use_denoising = False; S.cycles.device = 'CPU'; S.world = bpy.data.worlds.new('w'); S.world.light_settings.distance = 70
    B3 = lambda x, y, z: (x, -z, y)      # game to Blender
    mat = bpy.data.materials.new('m'); mat.use_nodes = True; nt = mat.node_tree; nt.nodes.clear(); so = nt.nodes.new('ShaderNodeOutputMaterial'); di = nt.nodes.new('ShaderNodeBsdfDiffuse'); di.inputs[0].default_value = (1, 1, 1, 1); nt.links.new(di.outputs[0], so.inputs[0]); im = nt.nodes.new('ShaderNodeTexImage'); nt.nodes.active = im
    def objet(nom, V, Fa): me = bpy.data.meshes.new(nom); me.from_pydata(V, [], Fa); me.materials.append(mat); o = bpy.data.objects.new(nom, me); S.collection.objects.link(o); return o
    V, Fa = [], []
    for s in sortis:
        for a in s['an']:
            n = len(a); b = len(V); V += [B3(x, s['y'] + s['mn'], z) for x, z in a] + [B3(x, s['y'] + s['mur'], z) for x, z in a]; Fa += [(b + i, b + (i + 1) % n, b + n + (i + 1) % n, b + n + i) for i in range(n)]
        P = Polygon(s['an'][0], s['an'][1:])
        import shapely
        for t in shapely.constrained_delaunay_triangles(P if P.is_valid else P.buffer(0)).geoms: b = len(V); V += [B3(x, s['y'] + s['mur'] + s['ht'] * .6, z) for x, z in t.exterior.coords[:3]]; Fa.append((b, b + 1, b + 2))
    objet('ville', V, Fa)
    if QUOI == 'defense':      # the Arche and the vault, as rough volumes
        def bloc(x0, y0, z0, x1, y1, z1, tour=0): c = [(x0, y0, z0), (x1, y0, z0), (x1, y0, z1), (x0, y0, z1), (x0, y1, z0), (x1, y1, z0), (x1, y1, z1), (x0, y1, z1)]; r = rad(tour); objet('b', [B3(x * math.cos(r) - z * math.sin(r), y, x * math.sin(r) + z * math.cos(r)) for x, y, z in c], [(0, 1, 2, 3), (4, 5, 6, 7), (0, 1, 5, 4), (1, 2, 6, 5), (2, 3, 7, 6), (3, 0, 4, 7)])
        g = [s_ for s_ in special]; q = max(g, key=lambda x: x.area if x.centroid.y > 20 else 0); ar = min(g, key=lambda x: math.hypot(x.centroid.x, x.centroid.y)); r = list(ar.minimum_rotated_rectangle.exterior.coords); dit('arche rectangle', [(round(x, 1), round(z, 1)) for x, z in r]); dit('cnit', [(round(x, 1), round(z, 1)) for x, z in q.simplify(6).exterior.coords])
        tr = [r[0], r[1], r[2], r[3]]; t_ = -6.33; [bloc(*b, t_) for b in ((-53, 0, -56, -35, 110, 56), (35, 0, -56, 53, 110, 56), (-53, 92, -56, 53, 110, 56))]
        cc = q.centroid; pts = list(q.simplify(6).exterior.coords)[:-1]; objet('cnit', [B3(x, 1, z) for x, z in pts] + [B3(cc.x, 48, cc.y)], [(i, (i + 1) % len(pts), len(pts)) for i in range(len(pts))])
    # trees: rough balls, for the shade on the lawns
    V, Fa = [], []; ico = [(0, 1, 0), (0, -1, 0)] + [(math.cos(k * math.pi / 3) * .9, .25 if k % 2 else -.25, math.sin(k * math.pi / 3) * .9) for k in range(6)]; fi = [(0, 2 + k, 2 + (k + 1) % 6) for k in range(6)] + [(1, 2 + (k + 1) % 6, 2 + k) for k in range(6)]
    for x, z, h_ in arbres: y = sol(x, z); r = h_ * .29; b = len(V); V += [B3(x + a * r, y + h_ * .62 + c * h_ * .37, z + e * r) for a, c, e in ico]; Fa += [tuple(b + i for i in f) for f in fi]
    A3 = objet('arbres', V, Fa)
    so_ = bpy.data.lights.new('s', 'SUN'); so_.energy = math.pi; so_.angle = rad(1.2); lo = bpy.data.objects.new('s', so_); S.collection.objects.link(lo); from mathutils import Vector; lo.rotation_mode = 'QUATERNION'; lo.rotation_quaternion = Vector(B3(*SOL)).to_track_quat('Z', 'Y')
    pro = np.zeros((len(EP), 3, 3)); n = EP[:, 3:5]; c = EP[:, :3]; t = np.stack([-n[:, 1], np.zeros(len(n)), n[:, 0]], 1) * .02; u = np.array([0, .02, 0])
    pro[:, 0], pro[:, 1], pro[:, 2] = c - t, c + t, c + u; W = np.stack([pro[:, :, 0], -pro[:, :, 2], pro[:, :, 1]], 2).reshape(-1, 3); nrm = np.cross(W[1::3] - W[0::3], W[2::3] - W[0::3]); sens = (nrm[:, 0] * n[:, 0] - nrm[:, 1] * n[:, 1]) < 0
    I = np.arange(len(W)).reshape(-1, 3); I[sens] = I[sens][:, ::-1]; Po = objet('sondes', W.tolist(), I.tolist()); at = Po.data.color_attributes.new('c', 'FLOAT_COLOR', 'POINT'); Po.data.color_attributes.active_color = at
    def bake(o, quoi, cible):
        bpy.ops.object.select_all(action='DESELECT'); o.select_set(True); bpy.context.view_layer.objects.active = o
        if quoi == 'AO': bpy.ops.object.bake(type='AO', target=cible, margin=0)
        else: bpy.ops.object.bake(type='DIFFUSE', pass_filter={'DIRECT'}, target=cible, margin=0)
    Po.visible_shadow = Po.visible_diffuse = False
    for k, q in ((0, 'AO'), (1, 'SOLEIL')):
        bake(Po, q, 'VERTEX_COLORS'); v = np.zeros(len(W) * 4, np.float32); at.data.foreach_get('color', v); v = v.reshape(-1, 3, 4)[:, :, 0].mean(1)
        if k: cs = n[:, 0] * SOL[0] + n[:, 1] * SOL[2]; v = np.where(cs > .03, v / np.maximum(cs, .03), 0)
        lum[:, k] = np.clip(v * 255, 0, 255); dit('walls', q, round(float(v.mean()), 3))
    bpy.data.objects.remove(Po)
    for nom, cadre, tourne, pas in (('lum', GR, False, pasG), ('lumpres', PR, True, pasP)):
        fin_ = nom == 'lumpres'; w_, h_ = sorties['pres' if fin_ else 'sol'][0].shape[::-1]; w_, h_ = (w_, h_) if fin_ else (w_ // 2, h_ // 2); S.cycles.samples = max(8, SPP // 2) if fin_ else SPP; nx_, nz_ = 60, 60; V, Fa, UV = [], [], []
        for j in range(nz_ + 1):
            for i in range(nx_ + 1): x, z = cadre[0] + (cadre[2] - cadre[0]) * i / nx_, cadre[1] + (cadre[3] - cadre[1]) * j / nz_; X, Z = (x, z) if tourne else jeu((x, z)); V.append(B3(X, sol(X, Z) + .03, Z))
        for j in range(nz_):
            for i in range(nx_): a = j * (nx_ + 1) + i; Fa.append((a, a + nx_ + 1, a + nx_ + 2, a + 1))
        o = objet(nom, V, Fa); uv = o.data.uv_layers.new(name='u'); 
        for l_ in o.data.loops: i, j = l_.vertex_index % (nx_ + 1), l_.vertex_index // (nx_ + 1); uv.data[l_.index].uv = (i / nx_, 1 - j / nz_)
        c_ = []
        for q in ('AO', 'SOLEIL'):
            img = bpy.data.images.new(nom + q, w_, h_, float_buffer=True, is_data=True); im.image = img; bake(o, q, 'IMAGE_TEXTURES'); a = np.zeros(w_ * h_ * 4, np.float32); img.pixels.foreach_get(a); a = a.reshape(h_, w_, 4)[::-1, :, 0]; a = a / SOL[1] if q == 'SOLEIL' else a; c_.append(ND.gaussian_filter(np.clip(a, 0, 1), .6)); dit(nom, q, round(float(a.mean()), 3))
        bpy.data.objects.remove(o); Image.fromarray(np.dstack([(c_[0] * 255).astype(np.uint8), (c_[1] * 255).astype(np.uint8), sorties['pres'][3] if fin_ else np.asarray(Image.fromarray(sorties['sol'][3]).resize((w_, h_), Image.BOX))])).save(os.path.join(OUT, f'{QUOI}-{nom}.webp'), quality=72, method=6)
if not SEC: cuire()
else:
    for nom, s_ in (('lum', 'sol'), ('lumpres', 'pres')): e = sorties[s_][3]; Image.fromarray(np.dstack([np.full_like(e, 230), np.full_like(e, 255), e])).save(os.path.join(OUT, f'{QUOI}-{nom}.webp'), quality=72)

# ---------- one file ----------
# a header in JSON (its length first, uint32), then the arrays it names, one after the other
A_ = {}; f1 = lambda v: round(float(v) * 10)
bt, an, pts, ar = [], [], [], []; k = 0; q4 = lambda v: (np.asarray(v, int) + 8) // 17
for s in sortis:
    bt += [f1(s['y']), f1(s['mn']), f1(s['mur']), f1(s['ht']), f1(s['d']), s['st'], min(255, s['e']), s['t'], len(s['an'])]
    for a, c in zip(s['an'], s['cache']):
        an.append(len(a)); px, pz = 0, 0
        for (x, z), h_ in zip(a, c):
            X, Z = f1(x), f1(z); pts += [X - px, Z - pz] if (px or pz) else [X, Z]; px, pz = X, Z; v = q4(lum[k:k + 4]); k += 4; ar += [int(v[i][0]) * 16 + int(v[i][1]) for i in range(4)]; ar.append(int(h_))
A_['bat'] = np.array(bt, np.int16); A_['anneaux'] = np.array(an, np.uint16); A_['points'] = np.array(pts, np.int16); A_['murs'] = np.array(ar, np.uint8).reshape(-1, 5).T.reshape(-1).copy()
A_['arbres'] = np.array([v for x, z, h_ in arbres for v in (f1(x), f1(z), f1(h_))], np.int16); A_['objets'] = np.array([v for t, x, z in objets for v in (t, f1(x), f1(z))], np.int16); A_['relief'] = np.array([f1(v) for v in HS.reshape(-1)], np.int16)
def lignes(g): return [[[round(x, 1), round(z, 1)] for x, z in r.coords[:-1]] for r in [g.simplify(.8).exterior, *[i for i in g.simplify(.8).interiors]]]
T = {'lieu': QUOI, 'source': D['source'], 'tourne': round(math.degrees(A), 3), 'origine': [round(lon0 + O[0] / kx, 6), round(lat0 - O[1] / kz, 6)], 'dansData': [round(O[0], 2), round(O[1], 2)], 'soleil': [round(float(v), 4) for v in SOL], 'terrasse': TERR, 'grille': [N, round(DEMI * 1.42, 2)], 'grand': GR, 'pres': PR,
     'noms': [[s['n'], round(sum(p[0] for p in s['an'][0]) / len(s['an'][0])), round(sum(p[1] for p in s['an'][0]) / len(s['an'][0])), round(s['mur'] + s['ht'])] for s in sortis if s['n'] and s['mur'] > 60], 'seine': [lignes(s) for s in seine], 'ponts': [[n, lignes(p)[0]] for n, p in ponts], 'bassins': [[round(min(sol(x, z) for x, z in lignes(b)[0]), 1), lignes(b)] for o, b in zip([o for o in D['eau'] if poly(o) is not None], eaux) if o.get('n') != 'La Seine' and b.area > 12], 'mesures': [len(sortis), mesures], 'tableaux': {}}
if QUOI == 'defense': T['special'] = [lignes(s) for s in special]
o_ = 0; corps = b''
for n, a in A_.items(): b = a.tobytes(); T['tableaux'][n] = [a.dtype.name, o_, a.size]; b += b'\0' * (-len(b) % 4); corps += b; o_ += len(b)
tete = json.dumps(T, ensure_ascii=False, separators=(',', ':')).encode(); tete += b' ' * (-len(tete) % 4); z = gzip.compress(struct.pack('<I', len(tete)) + tete + corps, 9, mtime=0); open(os.path.join(OUT, QUOI + '.bin.gz'), 'wb').write(z)
dit('written', len(z) // 1024, 'KB', {f: os.path.getsize(os.path.join(OUT, f)) // 1024 for f in sorted(os.listdir(OUT)) if f.startswith(QUOI)})
