#!/usr/bin/env python3
"""Sets every house on the ground: a wall whose foot hangs above the ground goes down into it, and a wall whose foot is under the ground counts its floors from the street (doors and shop windows on the pavement, plain stone below).
  python3 jeu-ville/outils/poser.py [--dire] luxembourg paris        after fabriquer.py ; running it twice changes nothing more ; --dire only measures
  python3 jeu-ville/outils/poser.py --aplanir luxembourg              first lays every street flat across its width (see aplanir) and puts the trees back on the ground, then sets the houses ; the ground once only: the head of the file then says « plat »
The true model of the State gives one flat foot to a house on a slope, and our ground is a net of a few metres: that is where the holes come from."""
import sys, os, json, gzip, struct
import numpy as np
from scipy.sparse import coo_matrix
from scipy.sparse.csgraph import connected_components
ICI = os.path.dirname(os.path.abspath(__file__)) + '/../villes/'; MURS = [0, 1, 2, 3, 7]

def aplanir(T, ht, sol):
    """Every street flat across its width. The map draws a street a few metres beside the flat band the height model holds, on the rock face next to it (Montée de Clausen), and the ground is a net of 4 m:
    the street then leaned sideways like the hill. Each metre of street takes the height of the flat band found across its width and 3 m beyond (the real roadway ; on an even slope, its middle), smoothed along the street ;
    the ground takes that height as far as 3.5 m beyond the edge, and comes back to the hill within 8 m. Nothing moves near a bridge: its deck keeps its ends. Returns the new heights."""
    from scipy.spatial import cKDTree
    from shapely.geometry import Polygon, Point
    W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz')); ponts = [Polygon(p['p']).buffer(0) for p in T['ponts']]
    X, Z, L, N, Q = [], [], [], [], []
    for r in T['rues']:
        p = np.array(r['p'], float); d = np.hypot(*np.diff(p, axis=0).T); s = np.concatenate([[0], np.cumsum(d)])
        if s[-1] < 1: continue
        t = np.linspace(0, s[-1], int(s[-1]) + 2); x, z = np.interp(t, s, p[:, 0]), np.interp(t, s, p[:, 1]); ux, uz = np.gradient(x), np.gradient(z); n = np.hypot(ux, uz) + 1e-9
        X.append(x); Z.append(z); L.append(np.full(len(x), r['l'] / 2)); N.append(np.stack([-uz / n, ux / n], 1)); Q.append(np.full(len(x), len(Q)))
    X, Z, L, N, Q = np.concatenate(X), np.concatenate(Z), np.concatenate(L), np.concatenate(N), np.concatenate(Q)
    pres = np.array([min([q.distance(Point(x, z)) for q in ponts] or [99]) for x, z in zip(X, Z)]); garde = pres > 0; X, Z, L, N, Q, pres = X[garde], Z[garde], L[garde], N[garde], Q[garde], pres[garde]
    gr = np.frombuffer(T['_g'], 'u1').reshape(2 * H, 2 * W); e = np.linspace(-1, 1, 21)[None] * (L[:, None] + 3); cx, cz = X[:, None] + N[:, :1] * e, Z[:, None] + N[:, 1:] * e; C = sol(cx, cz); maison = gr[np.clip(np.floor(cz).astype(int) + H, 0, 2 * H - 1), np.clip(np.floor(cx).astype(int) + W, 0, 2 * W - 1)] == 0      # across the street and a little beyond: the flat place nearest to the middle is the roadway ; on an even slope, the middle
    pente = np.abs(C[:, 2:] - C[:, :-2]) / (2 * (L[:, None] + 3) / 10); loin = np.abs(np.linspace(-1, 1, 21))[None, 1:-1] + 9 * ((pente > .25) | maison[:, 1:-1]); Y = C[np.arange(len(C)), loin.argmin(1) + 1]
    for q in np.unique(Q): i = np.nonzero(Q == q)[0]; Y[i] = [np.median(Y[i[max(0, k - 10):k + 11]]) for k in range(len(i))]; Y[i] = [np.mean(Y[i[max(0, k - min(k, len(i) - 1 - k, 7)):k + min(k, len(i) - 1 - k, 7) + 1]]) for k in range(len(i))]      # one metre of street that found another terrace: the level of its 20 m of street
    A = cKDTree(np.stack([X, Z], 1))
    for q in np.unique(Q):      # a street that leaves its crossing down a face (the stub of a viaduct the map cuts, without its deck): it starts at the level of the crossing and comes back to its own no steeper than 1 in 5
        i = np.nonzero(Q == q)[0]; k = np.arange(len(i))
        for b in (0, -1):
            v = [a for a in A.query_ball_point([X[i[b]], Z[i[b]]], 2.5) if Q[a] != q]
            if len(v) > 1 and abs(np.median(Y[v]) - Y[i[b]]) > 3 and np.ptp(Y[v]) < 1.5: c = float(np.median(Y[v])); e = abs(k - k[b]) * .2; Y[i] = np.maximum(Y[i], c - e) if c > Y[i[b]] else np.minimum(Y[i], c + e)
    for _ in range(2):      # along the street: the mean of the street within 7 m, without the other level of a hairpin bend
        Y2 = Y.copy()
        for i, l in enumerate(A.query_ball_point(np.stack([X, Z], 1), 7)): y = Y[l]; Y2[i] = y[abs(y - Y[i]) < 3].mean()
        Y = Y2
    gx, gz = np.meshgrid(-W + np.arange(nx) * pas, -H + np.arange(nz) * pas); G = np.stack([gx.ravel(), gz.ravel()], 1); V = A.query_ball_point(G, 19); neuf = ht.copy().ravel(); vieux = neuf.copy(); fait = 0
    g = gr == 0; bati = np.array([g[max(0, int(z) + H - 1):int(z) + H + 1, max(0, int(x) + W - 1):int(x) + W + 1].any() for x, z in G])
    for k in range(len(G)):
        if not V[k]: continue
        i = np.array(V[k]); ec = np.hypot(X[i] - G[k, 0], Z[i] - G[k, 1]) - L[i]
        if ec.min() > 8: continue
        e0 = ec.min(); m = ec.argmin() if e0 <= 1 or e0 > 3.5 else (abs(Y[i] - vieux[k]) + 99 * (ec > 3.5)).argmin()      # on a street: that street ; beside two streets (the top of a cliff, a street at its foot): the street of its own level
        pr = (ec < ec[m] + 3) & (abs(Y[i] - Y[i[m]]) < 3); w = np.exp(-((ec[pr] - ec[m]) / 1.5) ** 2); but = float((Y[i][pr] * w).sum() / w.sum())
        f = 1 if ec[m] <= 3.5 else .5 + .5 * np.cos(np.pi * (ec[m] - 3.5) / 4.5); f *= min(1, max(0, (pres[i[m]] - 4) / 10)); d = f * (but - vieux[k]); neuf[k] = vieux[k] + (max(-2, min(2, d)) if bati[k] and ec[m] > 1 else d); fait += f > .5      # under a house beside the street, 2 m at most: a house is not buried to its roof
    if '--dire' in sys.argv:
        for k in np.argsort(-abs(neuf - vieux))[:12]: print('     ', G[k], round(vieux[k], 1), '->', round(neuf[k], 1))
    print('   streets laid flat:', fait, 'points of the ground of', len(neuf), ', moved by', round(float(abs(neuf - vieux).mean()), 2), 'm on average,', round(float(abs(neuf - vieux).max()), 1), 'm at most')
    return neuf.reshape(nz, nx)

def peindre(ident, T, ht, dire):
    """The picture of the ground, where the pavement it shows lies on a slope nobody would pave (more than 0.4 m per metre: a bank, the side of an embankment): grass instead. Those were ragged white heaps beside the streets.
    Painted pixels are no longer pale, so a second run changes nothing."""
    from PIL import Image
    from scipy import ndimage as nd
    f = ICI + ident + '-sol.webp'; im = Image.open(f); B = np.asarray(im).astype(float); h, w = B.shape[:2]; gz, gx = np.gradient(ht, T['pas']); yy, xx = np.mgrid[0:h, 0:w]; e = w / (2 * T['W']) * T['pas']
    pente = nd.map_coordinates(np.hypot(gx, gz), [yy / e, xx / e], order=1); r, g, b = B[..., 0], B[..., 1], B[..., 2]; pale = (r > 165) & (abs(r - g) < 22) & (r - b > 6) & (r - b < 50)
    m = nd.gaussian_filter(((pente > .4) & pale).astype(float), 1.2); m = np.clip(m * 1.6, 0, 1); bruit = nd.gaussian_filter(np.random.default_rng(5).normal(size=(h, w)), 3); bruit /= abs(bruit).max()
    B[..., :3] = B[..., :3] * (1 - m[..., None]) + (np.array([133., 166., 94.]) * (1 + .12 * bruit[..., None])) * m[..., None]; print('   pavement on a slope painted as grass:', int((m > .5).sum() * (2 * T['W'] / w) ** 2), 'm2')
    if not dire: Image.fromarray(np.clip(B, 0, 255).astype('uint8'), im.mode).save(f, quality=74, method=6, exact=True)

def poser(ident, dire, plat=False):
    brut = bytearray(gzip.open(ICI + ident + '.bin.gz').read()); n0 = struct.unpack_from('<I', brut)[0]; T = json.loads(brut[4:4 + n0]); O = 4 + n0; W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz'))
    ht = np.frombuffer(brut, '<u2', nx * nz, O + T['sol']).reshape(nz, nx) / 50
    def sol(x, z):
        a, b = (np.asarray(x) + W) / pas, (np.asarray(z) + H) / pas; i, j = np.clip(a.astype(int), 0, nx - 2), np.clip(b.astype(int), 0, nz - 2); u, v = np.clip(a - i, 0, 1), np.clip(b - j, 0, 1); A, B, C, E = ht[j, i], ht[j, i + 1], ht[j + 1, i], ht[j + 1, i + 1]
        return np.where(u + v <= 1, A + (B - A) * u + (C - A) * v, E + (C - E) * (1 - u) + (B - E) * (1 - v))
    if plat and not T.get('plat'):
        T['_g'] = bytes(brut[O + T['grille']:O + T['grille'] + 4 * W * H])
        ht = np.maximum(aplanir(T, ht, sol), 0)
        if not dire:
            struct.pack_into('<%dH' % (nx * nz), brut, O + T['sol'], *np.round(ht * 50).astype(int).ravel()); T['plat'] = 1; del T['_g']; tete = json.dumps(T, ensure_ascii=False, separators=(',', ':')).encode(); tete += b' ' * (-len(tete) % 4)
            brut = bytearray(struct.pack('<I', len(tete)) + tete + bytes(brut[O:])); O = 4 + len(tete)
    if plat: peindre(ident, T, ht, dire)
    for c in [a.split('=')[1] for a in sys.argv if a.startswith('--culee=')]:      # --culee=x,z : the banks at both ends of the bridge at that point come up to the street (an abutment). Where a deck stops short of the bank, one walked from the slope beside it to under the deck, below the water
        from shapely.geometry import Polygon, Point
        gr = np.frombuffer(bytes(brut[O + T['grille']:O + T['grille'] + 4 * W * H]), 'u1').reshape(2 * H, 2 * W); x0, z0 = map(float, c.split(','));  P = next(Polygon(p['p']) for p in T['ponts'] if Polygon(p['p']).distance(Point(x0, z0)) < 3); ht = ht.copy(); autour = [(j, i) for j in range(nz) for i in range(nx) if P.distance(Point(-W + i * pas, -H + j * pas)) < 7]
        haut = max(ht[j, i] for j, i in autour); seuil = T['niveau'] + 1.5; n = 0
        for j, i in autour:
            x, z = -W + i * pas, -H + j * pas
            if seuil < ht[j, i] < haut or ht[j, i] < haut and gr[z + H, x + W] == 2 and P.exterior.distance(Point(x, z)) < 4.5: ht[j, i] = haut; n += 1      # and the street itself, where the outline of the deck stops a metre or two before the bank
        print('   abutments of the bridge at', c, ':', n, 'points of the ground raised to', round(float(haut), 1))
        if not dire: struct.pack_into('<%dH' % (nx * nz), brut, O + T['sol'], *np.round(ht * 50).astype(int).ravel())
    for c in [a.split('=')[1] for a in sys.argv if a.startswith('--bouts=')]:      # --bouts=x,z : the two ends of the bridge at that point are joined to the street again. Its outline stops a few metres before the bank ; ponts.py (SEC) then shut every square of that gap, lower than the water: the deck of Westminster Bridge was an island, nobody walked onto it
        from shapely.geometry import Polygon, Point, LineString
        from shapely.affinity import translate
        from shapely.ops import unary_union
        x0, z0 = map(float, c.split(',')); q = next(p for p in T['ponts'] if Polygon(p['p']).distance(Point(x0, z0)) < 3); P = Polygon(q['p']); u = q['u']; B = unary_union([translate(P, u[0] * d, u[1] * d) for d in (-9, -6, -3, 3, 6, 9)]).difference(P.buffer(.6)); B = unary_union([g for g in getattr(B, 'geoms', [B]) if g.area > 20]); ht = ht.copy()
        haut = max(q['y']); n = 0; rues = [(LineString(r['p']), r['l']) for r in T['rues'] if len(r['p']) > 1 and LineString(r['p']).distance(P) < 12]; gr = np.frombuffer(bytes(brut[O + T['grille']:O + T['grille'] + 4 * W * H]), 'u1').reshape(2 * H, 2 * W).copy(); m = 0
        for j in range(nz):
            for i in range(nx):
                x, z = -W + i * pas, -H + j * pas; e = min(1, max(0, ((x - q['a'][0]) * u[0] + (z - q['a'][1]) * u[1]) / q['l'])); haut = q['y'][0] + (q['y'][1] - q['y'][0]) * e      # the height of the deck at that end
                if abs(ht[j, i] - haut) > .05 and ht[j, i] < haut + 1.5 and B.distance(Point(x, z)) < 2.9 and not P.buffer(-3).contains(Point(x, z)): ht[j, i] = haut; n += 1
        x1, z1, x2, z2 = B.bounds
        for z in range(int(z1) - 1, int(z2) + 2):
            for x in range(int(x1) - 1, int(x2) + 2):
                if gr[z + H, x + W] == 0 and B.distance(Point(x + .5, z + .5)) < 1.6: gr[z + H, x + W] = 2 if any(l.distance(Point(x + .5, z + .5)) < w / 2 for l, w in rues) else 1; m += 1
        print('   ends of the bridge at', c, ':', n, 'points of the ground put at the height of the deck,', m, 'squares opened again')
        if not dire: struct.pack_into('<%dH' % (nx * nz), brut, O + T['sol'], *np.round(ht * 50).astype(int).ravel()); brut[O + T['grille']:O + T['grille'] + 4 * W * H] = gr.tobytes()
    for c in [a.split('=')[1] for a in sys.argv if a.startswith('--percer=')]:      # --percer=x,z : the street at that point is opened to the feet, 1.3 m each side of its line, where the squares of its houses left only a thread (Rue du Rham in Luxembourg: the whole Rham plateau was an island once the rock faces were shut)
        from shapely.geometry import LineString, Point
        x0, z0 = map(float, c.split(',')); r = min(T['rues'], key=lambda r: LineString(r['p']).distance(Point(x0, z0)) if len(r['p']) > 1 else 1e9); l = LineString(r['p']); gr = np.frombuffer(bytes(brut[O + T['grille']:O + T['grille'] + 4 * W * H]), 'u1').reshape(2 * H, 2 * W).copy(); m = 0
        x1, z1, x2, z2 = l.buffer(2).bounds
        for z in range(int(z1) - 1, int(z2) + 2):
            for x in range(int(x1) - 1, int(x2) + 2):
                if gr[z + H, x + W] == 0 and l.distance(Point(x + .5, z + .5)) < 1.3: gr[z + H, x + W] = 2; m += 1
        print('   opened through its houses:', r['n'], m, 'squares')
        if not dire: brut[O + T['grille']:O + T['grille'] + 4 * W * H] = gr.tobytes()
    if plat and T['arbres'][0]:      # the trees keep the height they were given when the city was built: those the flattened ground left in the air or buried come back to the ground
        n, o = T['arbres']; A = np.frombuffer(brut, '<i2', n * 4, O + o).reshape(-1, 4).astype(float) / 20; g = sol(A[:, 0], A[:, 1]); mal = abs(A[:, 2] - g) > .3; A[mal, 2] = g[mal]; print('   trees put back on the ground:', int(mal.sum()), 'of', n)
        if not dire: struct.pack_into('<%dh' % (n * 4), brut, O + o, *np.round(A * 20).astype(int).ravel())
    for c in [a.split('=')[1] for a in sys.argv if a.startswith('--ruelle=')]:      # --ruelle=x,z : the street at that point is narrower between its houses than the map says (Rue des Orfèvres in Paris: 3 to 4 m): it takes 4.5 m, and under 5 m no traffic drives in it. A car passed through the corner of a wall there
        from shapely.geometry import LineString, Point
        x0, z0 = map(float, c.split(',')); r = min(T['rues'], key=lambda r: LineString(r['p']).distance(Point(x0, z0)) if len(r['p']) > 1 else 1e9); print('   a lane now, no traffic:', r['n'], r['l'], '-> 4.5'); r['l'] = 4.5
        if not dire: tete = json.dumps(T, ensure_ascii=False, separators=(',', ':')).encode(); tete += b' ' * (-len(tete) % 4); brut = bytearray(struct.pack('<I', len(tete)) + tete + bytes(brut[O:])); O = 4 + len(tete)
    trous, enterres, murs, pire = 0, 0, 0, 0; reste = 0
    for t in T['tuiles']:
        P = np.frombuffer(brut, '<i2', t['n'] * 3, O + t['p']).reshape(-1, 3).astype(float) / 20; U = np.frombuffer(brut, '<i2', t['n'] * 2, O + t['u']).reshape(-1, 2).astype(float); U[:, 1] /= 50
        st = np.frombuffer(brut, 'u1', t['n'] * 4, O + t['s']).reshape(-1, 4)[:, 0]; I = np.frombuffer(brut, '<u4' if t['g'] else '<u2', t['i'], O + t['x']).reshape(-1, 3).astype(int); I = I[np.isin(st[I[:, 0]], MURS)]
        if not len(I): continue
        e = np.concatenate([I[:, [0, 1]], I[:, [1, 2]], I[:, [2, 0]]]); _, C = connected_components(coo_matrix((np.ones(len(e)), (e[:, 0], e[:, 1])), (t['n'], t['n'])), directed=False)
        ordre = np.argsort(C[e[:, 0]], kind='stable'); e = e[ordre]; c = C[e[:, 0]]; bornes = np.concatenate([[0], np.nonzero(np.diff(c))[0] + 1, [len(c)]])
        for d0, d1 in zip(bornes[:-1], bornes[1:]):
            E = e[d0:d1]; k = np.unique(E); y = P[k, 1]; bas = y.min(); pied = set(k[y < bas + .12]); B = [(a, b) for a, b in {tuple(sorted(q)) for q in E.tolist()} if a in pied and b in pied]
            if not B or U[k, 1].min() > .3 and U[k, 1].min() > 0: continue      # a wall that stands on a roof
            murs += 1; X, Z = [], []
            for a, b in B: m = max(2, int(np.hypot(*(P[a] - P[b])[[0, 2]]) / 1.5) + 2); s = np.linspace(0, 1, m); X.append(P[a, 0] + (P[b, 0] - P[a, 0]) * s); Z.append(P[a, 2] + (P[b, 2] - P[a, 2]) * s)
            g = sol(np.concatenate(X), np.concatenate(Z)); f = list(pied); trou = bas - g.min(); pire = max(pire, trou)
            if trou > -.25: trous += trou > .05; baisse = trou + .5; P[f, 1] -= baisse; U[f, 1] -= baisse
            # the street: where the foot of this wall is mostly
            rue = float(np.percentile(g, 60)); zero = float(np.median(P[k, 1] - U[k, 1])); d = rue - zero
            if abs(d) > .7 and y.max() - rue > 2.2: enterres += 1; U[k, 1] -= d
        if not dire: struct.pack_into('<%dh' % (t['n'] * 3), brut, O + t['p'], *np.round(P * 20).astype(int).ravel()); struct.pack_into('<%dh' % (t['n'] * 2), brut, O + t['u'], *np.round(U * [1, 50]).astype(int).ravel())
    print(ident, murs, 'walls on the ground,', trous, 'hung above it (worst', round(pire, 1), 'm),', enterres, 'count their floors from the street now')
    if not dire: open(ICI + ident + '.bin.gz', 'wb').write(gzip.compress(bytes(brut), 9, mtime=0))

dire = '--dire' in sys.argv
for v in [a for a in sys.argv[1:] if a[0] != '-'] or ['luxembourg', 'paris']: poser(v, dire, '--aplanir' in sys.argv)
