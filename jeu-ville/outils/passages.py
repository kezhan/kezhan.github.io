#!/usr/bin/env python3
"""A street never ends in a wall. The map draws a street straight through the building that spans it (a porch, an arch, a house built as a bridge between two blocks, a covered lane):
in the game the street stopped against a front, and the cars of the traffic drove through it.
  python3 jeu-ville/outils/passages.py [--dire] berlin seville …        on the built file, after poser.py and ponts.py ; running it twice changes nothing more ; --dire only tells
For each street, along its line, on the built file alone:
  - a passage: the line goes in through a wall and out through another, less than LONG metres further, and the building stands across the whole street there.
    Every wall in the way is cut open (the width of the street and a pavement, HAUT metres high, less under a low building), the sides and the ceiling of the passage are built in stone (style 11),
    the squares are opened to the feet and to the cars, and the ground picture gets its roadway ;
  - an underground road (its name says « Souterrain » or « Tunnel », and it meets a wall): it is not a street of the surface. It leaves the list: no car drives through the houses above it ;
  - a street whose end stands inside a building: it stops 1.5 m before the wall ;
  - a line that only clips the corner of a house is left alone and told (poser.py --ruelle is for that) ;
  - a street shut to the feet though nothing is built on its line, between houses (a lane narrower than the squares of 1 m, or a street the map wrapped in the outline of a block): an invisible wall.
    Its squares are opened where no roof stands. A district without houses (the far bank of a river, left unbuilt) stays shut.
Needs shapely, numpy, mapbox_earcut, pillow."""
import sys, os, json, gzip, struct, math, re
import numpy as np, mapbox_earcut as ec
from shapely.geometry import Polygon, LineString, Point, box
from shapely.ops import substring
from shapely.strtree import STRtree
cx = lambda a, b: a[0] * b[1] - a[1] * b[0]
ICI = os.path.dirname(os.path.abspath(__file__)) + '/../villes/'; MURS = [0, 1, 2, 3, 7]; PONT, PASSAGE = 10, 11; HAUT, LONG = 4.5, 120


def lire(ident):
    brut = gzip.open(ICI + ident + '.bin.gz').read(); n0 = struct.unpack_from('<I', brut)[0]; T = json.loads(brut[4:4 + n0]); O = 4 + n0; W, H, nx, nz = (T[k] for k in ('W', 'H', 'nx', 'nz'))
    f = lambda t, n, o: np.frombuffer(brut, t, n, O + o).copy()
    for t in T['tuiles']: t['P'] = f('<i2', t['n'] * 3, t['p']).reshape(-1, 3); t['U'] = f('<i2', t['n'] * 2, t['u']).reshape(-1, 2); t['S'] = f('u1', t['n'] * 4, t['s']).reshape(-1, 4); t['I'] = f('<u4' if t['g'] else '<u2', t['i'], t['x']).reshape(-1, 3).astype(np.int64)
    B = dict(sol=f('<u2', nx * nz, T['sol']), grille=f('u1', 4 * W * H, T['grille']).reshape(2 * H, 2 * W))
    for k, oct in (('arbres', 8), ('lampes', 6), ('zebres', 20)): B[k] = bytes(brut[O + T[k][1]:O + T[k][1] + max(1, T[k][0]) * oct])
    return T, B


def lointain(ident, W, H):
    """Where the houses of the landscape (villes/ID-loin.bin.gz) stand inside the map, and half a metre around them: one square of 1 m each (see lisiere.py)."""
    from PIL import Image, ImageDraw
    from scipy import ndimage as nd
    f = ICI + ident + '-loin.bin.gz'; im = Image.new('L', (4 * W, 4 * H), 0); dr = ImageDraw.Draw(im)
    if not os.path.exists(f): return np.zeros((2 * H, 2 * W), bool)
    b = gzip.open(f).read(); n = struct.unpack_from('<I', b)[0]; L = json.loads(b[4:4 + n]); o = 4 + n
    for q in L['q']:
        P = np.frombuffer(b, '<i2', q['n'] * 3, o + q['p']).reshape(-1, 3) / L['ech']; t = P[np.frombuffer(b, '<u4', q['i'], o + q['x']).reshape(-1, 3)]
        t = t[(np.abs(t[..., 0]).min(1) < W) & (np.abs(t[..., 2]).min(1) < H)]; nn = np.cross(t[:, 1] - t[:, 0], t[:, 2] - t[:, 0]); t = t[np.abs(nn[:, 1]) > .05 * (np.linalg.norm(nn, axis=1) + 1e-9)]      # the roofs
        for a in t: dr.polygon([((x + W) * 2, (z + H) * 2) for x, _, z in a], fill=255)
    return nd.binary_dilation(np.asarray(im) > 0).reshape(2 * H, 2, 2 * W, 2).any((1, 3))


def ecrire(ident, T, B):
    blocs, o = [], 0
    def mets(b):
        nonlocal o; b = bytes(b); b += b'\0' * (-len(b) % 4); blocs.append(b); r = o; o += len(b); return r
    TU = []
    for t in T['tuiles']:
        g = int(len(t['P']) > 65535); d = dict(n=len(t['P']), i=int(t['I'].size), p=mets(t['P'].astype('<i2').tobytes()), u=mets(t['U'].astype('<i2').tobytes()), s=mets(t['S'].astype('u1').tobytes()), x=mets(t['I'].astype('<u4' if g else '<u2').tobytes()), g=g)
        if t.get('pont'): d['pont'] = 1
        TU.append(d)
    N = {k: v for k, v in T.items() if k != 'tuiles'}; N['sol'] = mets(B['sol'].astype('<u2').tobytes()); N['grille'] = mets(B['grille'].astype('u1').tobytes())
    for k in ('arbres', 'lampes', 'zebres'): N[k] = [T[k][0], mets(B[k])]
    N['tuiles'] = TU; j = json.dumps(N, ensure_ascii=False, separators=(',', ':')).encode(); j += b' ' * (-len(j) % 4)
    open(ICI + ident + '.bin.gz', 'wb').write(gzip.compress(struct.pack('<I', len(j)) + j + b''.join(blocs), 9, mtime=0))


def a_moi(t):
    """the faces of a bridge, and those this tool built (style 11 without picture coordinates: the red walls of Beijing are style 11 too, with theirs)"""
    I = t['I']; s = t['S'][I[:, 0], 0]; return (s == PONT) | (s == PASSAGE) & ~t['U'][I].reshape(len(I), -1).any(1)


def passages(ident, dire, portes=()):
    """portes: gates on foot, asked by murs.py: [{'n': name, 'l': width, 'p': [[x, z], [x, z]], 'pied': 1}], each a line across a wall or a hall, cut like a street's passage but for the feet only."""
    T, B = lire(ident); W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz')); ht = B['sol'].reshape(nz, nx) / 50; gr = B['grille']
    def sol(x, z):
        a, b = (x + W) / pas, (z + H) / pas; i, j = min(max(int(a), 0), nx - 2), min(max(int(b), 0), nz - 2); u, v = min(max(a - i, 0), 1), min(max(b - j, 0), 1); A, Bq, C, E = ht[j, i], ht[j, i + 1], ht[j + 1, i], ht[j + 1, i + 1]
        return float(A + (Bq - A) * u + (C - A) * v if u + v <= 1 else E + (C - E) * (1 - u) + (Bq - E) * (1 - v))
    case = lambda x, z: int(gr[int(math.floor(z)) + H, int(math.floor(x)) + W]) if abs(x) < W - 1 and abs(z) < H - 1 else -1
    # ---------- every upright triangle, as a segment seen from above
    segs, qui = [], []
    for k, t in enumerate(T['tuiles']):
        if t.get('pont'): continue
        P = t['P'] / 20; I = t['I']; a, b, c = P[I[:, 0]], P[I[:, 1]], P[I[:, 2]]; n = np.cross(b - a, c - a); droit = (abs(n[:, 1]) < .05 * np.linalg.norm(n, axis=1)) & (np.linalg.norm(n, axis=1) > .01) & ~a_moi(t)      # not the flat slivers a roof leaves
        for f in np.nonzero(droit)[0]:
            q = P[I[f]][:, [0, 2]]; d = [np.hypot(*(q[i] - q[j])) for i, j in ((0, 1), (1, 2), (2, 0))]; m = int(np.argmax(d))
            if d[m] > .2: i, j = ((0, 1), (1, 2), (2, 0))[m]; segs.append(LineString([q[i], q[j]])); qui.append((k, int(f)))
    def ici(q3, p):      # the lowest and the highest point of an upright triangle above the point p of its line on the ground (a wall already cut open stands above its passage)
        y = []
        for i, j in ((0, 1), (1, 2), (2, 0)):
            a, b = q3[i], q3[j]; d = b[[0, 2]] - a[[0, 2]]; n2 = d @ d
            if n2 < 1e-6: y += [a[1], b[1]] if np.hypot(a[0] - p.x, a[2] - p.y) < .06 else []; continue
            e = ((p.x - a[0]) * d[0] + (p.y - a[2]) * d[1]) / n2
            if -1e-6 <= e <= 1 + 1e-6: y.append(a[1] + (b[1] - a[1]) * e)
        return (min(y), max(y)) if y else (1e9, -1e9)
    A = STRtree(segs); ouverts, retires, coupes, dits = [], [], [], []
    # ---------- under a roof: every triangle that is not upright, seen from above, twice a metre
    from PIL import Image, ImageDraw
    im = Image.new('L', (4 * W, 4 * H), 0); dr = ImageDraw.Draw(im)
    for t in T['tuiles']:
        if t.get('pont'): continue
        P = t['P'] / 20; I = t['I']; a, b, c = P[I[:, 0]], P[I[:, 1]], P[I[:, 2]]; n = np.cross(b - a, c - a); toit = (abs(n[:, 1]) > .05 * (np.linalg.norm(n, axis=1) + 1e-9)) & ~a_moi(t)
        for q in P[I[toit]]: dr.polygon([((x + W) * 2, (z + H) * 2) for x, _, z in q], fill=255)
    toits = np.asarray(im) > 0; sous_toit = lambda x, z: bool(toits[int((z + H) * 2), int((x + W) * 2)]) if abs(x) < W - 1 and abs(z) < H - 1 else False
    perces = {}; LT = lointain(ident, W, H); zz, xx = np.ogrid[:2 * H, :2 * W]; from scipy import ndimage as nd
    LT = LT | nd.binary_dilation(LT, iterations=30) & ((np.abs(xx - W) > W - 45) | (np.abs(zz - H) > H - 45))      # no lane is opened under a house of the landscape, nor among them at the very edge of the map: lisiere.py shuts what they cut off
    for r in list(T['rues']) + list(portes):
        if len(r['p']) < 2: continue
        pied = bool(r.get('pied'))
        L = LineString(r['p']); n = int(L.length * 2) + 2; D = np.linspace(0, L.length, n); X = [L.interpolate(d) for d in D]; c = np.array([case(p.x, p.y) for p in X]); sous = np.array([sous_toit(p.x, p.y) for p in X]); nom = str(r['n'])
        murs, tous = [], []      # where the line goes through a wall that stands on the ground
        for i in A.query(L):
            if not segs[i].intersects(L): continue
            p = segs[i].intersection(L); p = p if p.geom_type == 'Point' else p.centroid; k, f = qui[i]; t = T['tuiles'][k]; g = sol(p.x, p.y); bas, haut = ici(t['P'][t['I'][f]] / 20, p)
            if pied or t['S'][t['I'][f, 0], 0] in MURS: tous.append((L.project(p), float(haut)))
            if abs(p.x) < W - 14 and abs(p.y) < H - 14 and bas < g + 1.5 and haut > g + 1.5 and (pied or t['S'][t['I'][f, 0], 0] in MURS): murs.append((L.project(p), i, float(haut)))
        if pied:      # a gate is cut through a bare wall as through a hall
            for d_, _, _ in murs: sous |= abs(D - d_) < .7
        if murs and not pied and re.search(r'souterrain|tunnel|unterf|túnel|トンネル', nom, re.I): retires.append((r, round(sous.sum() / 2), round(sous.mean(), 2))); continue
        murs.sort(); murs = [(d, i_, max(h for e, h in tous if abs(e - d) < .4)) for d, i_, h in murs]; i = 0      # a wall is two triangles, one under the other along its diagonal: its top is the top of both
        while i < n and murs:      # the runs under a roof, each with its walls
            if not sous[i]: i += 1; continue
            j = i
            while j + 1 < n and (sous[j + 1] or j + 2 < n and sous[j + 2]): j += 1
            d0, d1 = D[i], D[j]; i = j + 1; m = [q for q in murs if d0 - 1.2 <= q[0] <= d1 + 1.2]
            if not m: continue
            a, b = m[0][0], m[-1][0]; milieu = L.interpolate((a + b) / 2); u = L.interpolate(min(L.length, (a + b) / 2 + .5)); u = np.array([u.x - milieu.x, u.y - milieu.y]); u /= np.hypot(*u) + 1e-9; hw = r['l'] / 2 if pied else max(r['l'], 5) / 2 + .6
            if (d0 < 1 or d1 > L.length - 1) and not pied:      # the end of the street is inside the building
                coupes.append((r, a if d0 >= 1 else b, d0 < 1)); continue
            if b - a > LONG: dits.append((nom, round(milieu.x), round(milieu.y), 'under a building for %d m: neither a passage nor named a tunnel, left' % (b - a))); continue
            en_travers = np.mean([sous_toit(milieu.x - u[1] * e, milieu.y + u[0] * e) for e in np.linspace(-hw + .5, hw - .5, 9)]) if b - a > .8 else 1
            if en_travers < .7 and len(m) > 1 and not pied: dits.append((nom, round(milieu.x), round(milieu.y), 'the line clips a corner (%d %% of the width is under the roof), left' % (100 * en_travers))); continue
            ouverts.append(dict(r=r, L=L, a=a, b=b, hw=hw, murs=m, haut=min(q[2] for q in m)))
        if pied: continue
        # a lane narrower than the squares of 1 m: closed to the feet though nothing is built on its line. It is opened, a metre each side of the line, where no roof stands
        e = max(.9, r['l'] / 2 - .5); k0 = len(perces); R = r['l'] / 2 + 6; miens = [(q['a'], q['b']) for q in ouverts if q['r'] is r]; i = 0
        ferme = (c == 0) & ~sous & np.array([abs(p.x) < W - 8 and abs(p.y) < H - 8 for p in X])
        while i < n:      # the runs shut with no roof over them ; one that touches neither the open town nor a passage of this street is a district left shut on purpose (the far bank of Seville)
            if not ferme[i]: i += 1; continue
            j = i
            while j + 1 < n and ferme[j + 1]: j += 1
            touche = i > 0 and 0 < c[i - 1] < 4 or j + 1 < n and 0 < c[j + 1] < 4 or any(a - 2 <= D[j] + .5 and D[i] - .5 <= b + 2 for a, b in miens)
            for k in range(i, j + 1) if touche else ():
                p = X[k]; q = X[k + 1] if k + 1 < n else X[k - 1]; u = np.array([q.x - p.x, q.y - p.y]); u /= np.hypot(*u) + 1e-9
                if not all(any(sous_toit(p.x - u[1] * t * g, p.y + u[0] * t * g) for t in np.arange(1, R, .5)) for g in (-1, 1)): continue      # houses on both sides
                for dx in range(-int(e) - 1, int(e) + 2):
                    for dz in range(-int(e) - 1, int(e) + 2):
                        x, z = math.floor(p.x) + dx, math.floor(p.y) + dz
                        if (x, z) not in perces and not LT[z + H, x + W] and case(x + .5, z + .5) == 0 and not sous_toit(x + .5, z + .5) and not sous_toit(x + .2, z + .2) and not sous_toit(x + .8, z + .8) and L.distance(Point(x + .5, z + .5)) < e: perces[(x, z)] = 1
            i = j + 1
        for k in range(n):      # and a lane where one square only stayed open between two rows of houses: the feet need two, a metre each side of the line, where no roof stands
            p = X[k]
            if sous[k] or not ferme[k] and not 0 < c[k] < 4 or abs(p.x) > W - 8 or abs(p.y) > H - 8: continue
            q = X[k + 1] if k + 1 < n else X[k - 1]; u = np.array([q.x - p.x, q.y - p.y]); u /= np.hypot(*u) + 1e-9
            if not all(any(sous_toit(p.x - u[1] * t * g, p.y + u[0] * t * g) for t in (1, 1.5, 2, 2.5, 3)) for g in (-1, 1)): continue
            for dx in (-2, -1, 0, 1, 2):
                for dz in (-2, -1, 0, 1, 2):
                    x, z = math.floor(p.x) + dx, math.floor(p.y) + dz
                    if (x, z) not in perces and not LT[z + H, x + W] and case(x + .5, z + .5) == 0 and not sous_toit(x + .5, z + .5) and L.distance(Point(x + .5, z + .5)) < 1.25: perces[(x, z)] = 1
        if len(perces) - k0 > 25: print('   closed though nothing is built, opened:', r['n'], len(perces) - k0, 'squares, near', [round(v) for v in list(perces)[k0]])
    if not dire:
        for x, z in perces: gr[z + H, x + W] = 2
    perces = len(perces)
    # ---------- what is told
    for r, s, p in retires: print('   underground, leaves the streets:', r['n'], s, 'm under buildings,', int(p * 100), '% of it')
    for r, d, debut in coupes: print('   ends inside a building, cut at the wall:', r['n'], [round(v) for v in LineString(r['p']).interpolate(d).coords[0]])
    for q in dits: print('   told only:', *q)
    if not dire:
        for r, s, p in retires: T['rues'].remove(r)
        for r, d, debut in coupes:
            if r.get('pied'): continue
            L = LineString(r['p']); g = substring(L, d + 1.5, L.length) if debut else substring(L, 0, d - 1.5)
            if g.length < 6: T['rues'].remove(r)
            else: r['p'] = [[round(x, 1), round(z, 1)] for x, z in g.coords]
    peint, trous, faits = [], {}, 0
    for q in ouverts:
        r, L, a, b, hw = q['r'], q['L'], q['a'], q['b'], q['hw']; g = [sol(*L.interpolate(d).coords[0]) + r.get('sur', 0) for d in np.linspace(a, b, 8)];      # (a gate through a hall on its terrace: the floor is the terrace)
        h = min(HAUT, q['haut'] - max(g) - .8); yc = max(g) + h
        pa, pb = L.interpolate(a), L.interpolate(b)
        if h < 2.6 and r.get('pied'): h = 2.6; yc = q['haut'] + 1      # a low wall: the gate is a gap in it
        elif h < 2.6: print('   told only:', r['n'], round(pa.x), round(pa.y), 'the building over the street is %.1f m high: too low for a passage, left' % (q['haut'] - max(g))); continue
        C = substring(L, max(0, a - .7), min(L.length, b + .7)).buffer(hw, cap_style='flat')
        # the walls in the way: each upright triangle loses what is inside the passage, below its ceiling
        touches = {}
        for i in A.query(C):
            if segs[i].intersects(C): touches.setdefault(qui[i][0], []).append((qui[i][1], i))
        nb = 0; teinte = None      # the holes are only noted here: one wall crossed by two passages is cut once, with both (see below)
        for k, l in touches.items():
            t = T['tuiles'][k]; P, S, I = t['P'], t['S'], t['I']
            for f, i in l:
                q3 = P[I[f]] / 20
                if q3[:, 1].min() > yc - .05 or r.get('sur') and q3[:, 1].max() < min(g) + .15: continue      # (the step of a terrace stays under its gate)
                A0 = np.array(segs[i].coords[0]); w = np.array(segs[i].coords[1]) - A0; w /= np.hypot(*w); ic = segs[i].intersection(C); n_ = 0
                for c in getattr(ic, 'geoms', [ic]):
                    if c.geom_type == 'LineString': s0, s1 = sorted([(np.array(c.coords[0]) - A0) @ w, (np.array(c.coords[-1]) - A0) @ w]); trous.setdefault((k, f), (A0, w, []))[2].append(box(s0, -1e4, s1, yc)); n_ = 1
                nb += n_; teinte = teinte if teinte is not None or not n_ else S[I[f, 0], 1:].copy()
        # the sides and the ceiling, between the first wall and the last
        if b - a > .5 and touches:
            def demi(d, vers):      # the half of the world on the passage's side of the wall crossed at d
                i = min((m for m in q['murs']), key=lambda m: abs(m[0] - d))[1]; s = np.array(segs[i].coords); w = s[1] - s[0]; w /= np.hypot(*w); nrm = np.array([-w[1], w[0]]); p0 = np.array(L.interpolate(d).coords[0])
                if (np.array(vers) - p0) @ nrm < 0: nrm = -nrm
                return Polygon([p0 + w * 200, p0 - w * 200, p0 - w * 200 + nrm * 400, p0 + w * 200 + nrm * 400])
            mil = L.interpolate((a + b) / 2).coords[0]; R = substring(L, max(0, a - 6), min(L.length, b + 6)).buffer(hw, cap_style='flat').intersection(demi(a, mil)).intersection(demi(b, mil)); R = max(getattr(R, 'geoms', [R]), key=lambda g_: g_.area)
            if R.geom_type == 'Polygon' and R.area > 1:
                R = R.simplify(.05); c = np.array(R.exterior.coords[:-1]); k = next(iter(touches)); t = T['tuiles'][k]; base = len(t['P']); NP, NI = [], []; col = (np.array(teinte if teinte is not None else [200, 190, 170]) * .86).astype(int)
                for x, z in c: NP.append([x * 20, yc * 20, z * 20])
                for tr in ec.triangulate_float64(c, np.array([len(c)], np.uint32)).reshape(-1, 3): NI.append(base + tr)
                la, lb = demi(a, mil).exterior, demi(b, mil).exterior
                for i in range(len(c)):
                    p, p2 = c[i], c[(i + 1) % len(c)]; m = Point((p + p2) / 2)
                    if la.distance(m) < .08 or lb.distance(m) < .08 or np.hypot(*(p2 - p)) < .05: continue      # the openings of the passage
                    n0 = base + len(NP); NP += [[p[0] * 20, (sol(*p) - .8) * 20, p[1] * 20], [p2[0] * 20, (sol(*p2) - .8) * 20, p2[1] * 20], [p2[0] * 20, yc * 20, p2[1] * 20], [p[0] * 20, yc * 20, p[1] * 20]]; NI += [[n0, n0 + 1, n0 + 2], [n0, n0 + 2, n0 + 3]]
                if not dire:
                    t['P'] = np.concatenate([t['P'], np.round(np.array(NP)).astype('<i2').reshape(-1, 3)]); t['U'] = np.concatenate([t['U'], np.zeros((len(NP), 2), '<i2')]); t['S'] = np.concatenate([t['S'], np.tile(np.array([PASSAGE, *col], 'u1'), (len(NP), 1))]); t.setdefault('plus', []).extend(NI)
        # the squares, and the roadway in the picture of the ground
        R2 = substring(L, max(0, a - 1.2), min(L.length, b + 1.2)).buffer(hw - .3, cap_style='flat'); x1, z1, x2, z2 = R2.bounds; m = 0
        for z in range(int(math.floor(z1)), int(math.ceil(z2)) + 1):
            for x in range(int(math.floor(x1)), int(math.ceil(x2)) + 1):
                p = Point(x + .5, z + .5)
                if case(x + .5, z + .5) == 0 and R2.contains(p): gr[z + H, x + W] = 2 if L.distance(p) < r['l'] / 2 and not r.get('pied') else 1; m += 1
        if not r.get('pied'): peint.append((L, a, b, r['l'], hw))
        faits += 1
        print('   passage:', r['n'], [round(pa.x), round(pa.y)], '%.1f m long, %.1f m wide, %.1f m high:' % (b - a, 2 * hw, h), nb, 'wall triangles cut,', m, 'squares opened')
    if peint:
        f = ICI + ident + '-sol.webp'; im = Image.open(f); px = np.asarray(im); e = im.size[0] / (2 * W); d = ImageDraw.Draw(im); xy = lambda p: ((p[0] + W) * e, (p[1] + H) * e)
        def couleur(L, d0, ecart):      # what the picture shows on the street just outside the passage (the middle of the roadway, or its pavement)
            l = []
            for s in np.linspace(d0 - 9, d0 - 3, 7) if d0 > 9 else np.linspace(d0 + 3, d0 + 9, 7):
                p = L.interpolate(max(0, min(L.length, s))); p2 = L.interpolate(max(0, min(L.length, s + .5))); u = np.array([p2.x - p.x, p2.y - p.y]); u /= np.hypot(*u) + 1e-9; x, y = xy((p.x - u[1] * ecart, p.y + u[0] * ecart))
                if 0 <= int(y) < px.shape[0] and 0 <= int(x) < px.shape[1] and case(p.x - u[1] * ecart, p.y + u[0] * ecart) > 0: l.append(px[int(y), int(x), :3])
            return tuple(int(v) for v in np.median(l, axis=0)) if l else None
        for L, a, b, l, hw in peint:
            g = substring(L, max(0, a - 1.5), min(L.length, b + 1.5)); route = couleur(L, a, 0) or couleur(L, b + 12, 0) or (108, 106, 112); trottoir = couleur(L, a, l / 2 + 1) or couleur(L, b + 12, l / 2 + 1) or (214, 204, 186)
            d.polygon([xy(p) for p in g.buffer(hw - .2, cap_style='flat').exterior.coords], fill=trottoir); d.polygon([xy(p) for p in g.buffer(max(1.5, l / 2 - .2), cap_style='flat').exterior.coords], fill=route)
        if not dire: im.save(f, quality=80, method=6, exact=True)      # as bords.py, the last tool that wrote it
    print(ident, ':', len(peint), 'passages opened,', len(retires), 'underground roads left out,', len(coupes), 'street ends cut back,', perces, 'squares of narrow lanes opened,', len(dits), 'told only')
    for (k, f), (A0, w, l) in trous.items():      # each wall in the way loses what is inside its passages: what is left is cut into triangles again, with the windows where they were
        t = T['tuiles'][k]; P, U, S, I = t['P'].astype(float), t['U'].astype(float), t['S'], t['I']; q3 = P[I[f]] / 20; s3 = (q3[:, [0, 2]] - A0) @ w; tri = Polygon(np.stack([s3, q3[:, 1]], 1)); NP, NU, NS, NI = [], [], [], []
        if not tri.is_valid or tri.area < 1e-4: continue
        reste = tri
        for b_ in l: reste = reste.difference(b_)
        if reste.area > tri.area - 1e-4: continue
        M = np.array([[s3[0], s3[1], s3[2]], [q3[0, 1], q3[1, 1], q3[2, 1]], [1, 1, 1]]); Mi = np.linalg.inv(M); sens = np.sign(cx([s3[1] - s3[0], q3[1, 1] - q3[0, 1]], [s3[2] - s3[0], q3[2, 1] - q3[0, 1]]))
        for piece in getattr(reste, 'geoms', [reste]):
            if piece.geom_type != 'Polygon' or piece.area < 1e-4: continue
            c = np.array(piece.exterior.coords[:-1]); ti = ec.triangulate_float64(c, np.array([len(c)], np.uint32)).reshape(-1, 3); bary = (Mi @ np.stack([c[:, 0], c[:, 1], np.ones(len(c))])).T; base = len(t['P']) + len(NP)
            for v, (s_, y_) in enumerate(c): NP.append([(A0[0] + w[0] * s_) * 20, y_ * 20, (A0[1] + w[1] * s_) * 20]); NU.append(bary[v] @ U[I[f]]); NS.append(S[I[f, 0]])
            for tr in ti:
                e1, e2 = c[tr[1]] - c[tr[0]], c[tr[2]] - c[tr[0]]; NI.append(base + (tr if np.sign(cx(e1, e2)) == sens else tr[::-1]))
        t.setdefault('ote', set()).add(f); t.setdefault('plus', []).extend(NI)
        if NP: t['P'] = np.concatenate([t['P'], np.round(np.array(NP)).astype('<i2').reshape(-1, 3)]); t['U'] = np.concatenate([t['U'], np.round(np.array(NU)).astype('<i2').reshape(-1, 2)]); t['S'] = np.concatenate([S, np.array(NS, 'u1').reshape(-1, 4)])
    for t in T['tuiles']:
        if 'plus' in t: garde = np.ones(len(t['I']), bool); garde[list(t.pop('ote', ()))] = False; t['I'] = np.concatenate([t['I'][garde], np.array(t.pop('plus'), np.int64).reshape(-1, 3)])
    if not dire and (faits or retires or coupes or perces): ecrire(ident, T, B)
    return perces


if __name__ == '__main__':
    dire = '--dire' in sys.argv
    for v in [a for a in sys.argv[1:] if a[0] != '-']:
        while passages(v, dire) and not dire: pass      # a lane opened makes the lane that crosses it touch the open town: again, until nothing more opens
