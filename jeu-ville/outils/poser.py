#!/usr/bin/env python3
"""Sets every house on the ground: a wall whose foot hangs above the ground goes down into it, and a wall whose foot is under the ground counts its floors from the street (doors and shop windows on the pavement, plain stone below).
  python3 jeu-ville/outils/poser.py [--dire] luxembourg paris        after fabriquer.py ; running it twice changes nothing more ; --dire only measures
The true model of the State gives one flat foot to a house on a slope, and our ground is a net of a few metres: that is where the holes come from."""
import sys, os, json, gzip, struct
import numpy as np
from scipy.sparse import coo_matrix
from scipy.sparse.csgraph import connected_components
ICI = os.path.dirname(os.path.abspath(__file__)) + '/../villes/'; MURS = [0, 1, 2, 3, 7]

def poser(ident, dire):
    brut = bytearray(gzip.open(ICI + ident + '.bin.gz').read()); n0 = struct.unpack_from('<I', brut)[0]; T = json.loads(brut[4:4 + n0]); O = 4 + n0; W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz'))
    ht = np.frombuffer(brut, '<u2', nx * nz, O + T['sol']).reshape(nz, nx) / 50
    def sol(x, z):
        a, b = (np.asarray(x) + W) / pas, (np.asarray(z) + H) / pas; i, j = np.clip(a.astype(int), 0, nx - 2), np.clip(b.astype(int), 0, nz - 2); u, v = np.clip(a - i, 0, 1), np.clip(b - j, 0, 1); A, B, C, E = ht[j, i], ht[j, i + 1], ht[j + 1, i], ht[j + 1, i + 1]
        return np.where(u + v <= 1, A + (B - A) * u + (C - A) * v, E + (C - E) * (1 - u) + (B - E) * (1 - v))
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
for v in [a for a in sys.argv[1:] if a[0] != '-'] or ['luxembourg', 'paris']: poser(v, dire)
