#!/usr/bin/env python3
"""A thin wall that stands on open squares: the child walked through it (Beijing, the red wall of the palace at (-390, 467): the squares are 1 m wide, the wall is thinner,
and the plan of the feet was drawn from the blocks of houses only).
Every upright face that reaches the ground and is taller than a child is followed on the ground ; where the square under it is open and the squares one metre before and behind
it are open too, it is shut. A house front is not touched (behind it the squares are shut already), nor a wall cut open by passages.py (it stands above its passage).
A wall that has no gate at all is left as it was, and told: shutting it would lock a courtyard nobody could enter any more (Beijing: the courts of the palace, whose walls
the map draws without their gates). (The feet need two squares side by side: the court is counted by that rule.)
  python3 jeu-ville/outils/murs.py [--dire] ID…        after passages.py ; running it twice changes nothing more ; --dire only tells
Needs numpy, scipy."""
import sys, os
import numpy as np
from scipy import ndimage as nd
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__))); from passages import lire, ecrire


def murs(ident, dire):
    T, B = lire(ident); W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz')); ht = B['sol'].reshape(nz, nx) / 50; gr = B['grille']; ferme = np.zeros_like(gr, bool)
    sol = lambda x, z: ht[np.clip(((z + H) / pas + .5).astype(int), 0, nz - 1), np.clip(((x + W) / pas + .5).astype(int), 0, nx - 1)]
    case = lambda x, z: (np.floor(z).astype(int) + H, np.floor(x).astype(int) + W)
    for t in T['tuiles']:
        if t.get('pont') or not len(t['I']): continue
        P = t['P'] / 20; I = t['I']; q = P[I]; n = np.cross(q[:, 1] - q[:, 0], q[:, 2] - q[:, 0]); ln = np.linalg.norm(n, axis=1); droit = (abs(n[:, 1]) < .05 * ln) & (ln > .01) & (t['S'][I[:, 0], 0] != 10); q = q[droit]
        if not len(q): continue
        d = np.stack([np.hypot(*(q[:, i] - q[:, j])[:, [0, 2]].T) for i, j in ((0, 1), (1, 2), (2, 0))], 1); m = d.argmax(1); r = np.arange(len(q)); a = q[r, m][:, [0, 2]]; b = q[r, (m + 1) % 3][:, [0, 2]]; L = d[r, m]
        bas, haut = q[:, :, 1].min(1), q[:, :, 1].max(1); mi = (a + b) / 2; s0 = sol(mi[:, 0], mi[:, 1]); ok = (L > .3) & (bas < s0 + .8) & (haut > s0 + 1.6) & (np.abs(mi[:, 0]) < W - 3) & (np.abs(mi[:, 1]) < H - 3) & (np.abs(a).max(1) < min(W, H) - 2) & (np.abs(b).max(1) < min(W, H) - 2)
        a, b, L = a[ok], b[ok], L[ok]
        if not len(a): continue
        u = (b - a) / L[:, None]; nrm = np.stack([-u[:, 1], u[:, 0]], 1)
        for s in np.arange(0, L.max() + .25, .25):
            v = s <= L; p = a[v] + u[v] * s; c = case(p[:, 0], p[:, 1]); c1 = case(*(p + nrm[v]).T); c2 = case(*(p - nrm[v]).T); o = (gr[c] != 0) & (gr[c] != 2) & (gr[c1] != 0) & (gr[c2] != 0); ferme[c[0][o], c[1][o]] = True      # never the roadway: cars drive there, and a wall across a street is the business of passages.py
    # what the shut walls would lock: those walls stay as they were
    # (the feet stand where the four squares around them are open, sol.js passe: a way one square wide is no way)
    def grand(g): l, _ = nd.label(nd.binary_erosion((g != 0) & (g != 4), np.ones((2, 2), bool))); t = np.bincount(l.ravel()); t[0] = 0; return (l == t.argmax()) | (l == 0)      # (a place where nobody stands is not locked)
    avant = grand(gr) & nd.binary_erosion((gr != 0) & (gr != 4), np.ones((2, 2), bool)); cours = []; miettes = np.zeros_like(ferme)
    for _ in range(20):
        g2 = gr.copy(); g2[ferme] = 0; perdu = avant & ~grand(g2); l, n = nd.label(perdu)
        if not n: break
        t = np.bincount(l.ravel()); t[0] = 0; gros = np.isin(l, np.nonzero(t >= 20)[0]); miettes = perdu & ~gros
        if not gros.any(): break
        l2, n2 = nd.label(gros); cours += [(int(c[1]) - W, int(c[0]) - H, int(a)) for c, a in zip(nd.center_of_mass(gros, l2, range(1, n2 + 1)), nd.sum(gros, l2, range(1, n2 + 1)))]; ferme &= ~nd.binary_dilation(gros, np.ones((3, 3), bool), iterations=3)
    g2 = gr.copy(); g2[ferme] = 0; reste = int((avant & ~grand(g2)).sum()); assert reste < 400, 'the walls would still lock %d m2' % reste
    cours = list({(c[0] // 8, c[1] // 8): c for c in cours}.values())
    if cours: print('  ', len(cours), 'courts whose wall has no gate, left as they were:', ' '.join('(%d, %d) %d m2' % c for c in sorted(cours, key=lambda c: -c[2])[:8]))
    zz, xx = np.nonzero(ferme); print(ident, ':', int(ferme.sum()), 'open squares under a thin wall' + (', around (%d, %d)' % (np.median(xx) - W, np.median(zz) - H) if len(xx) else ''), '' if dire else ': shut')
    if dire or not ferme.any(): return
    gr[ferme] = 0; ecrire(ident, T, B)


if __name__ == '__main__':
    for v in [a for a in sys.argv[1:] if a[0] != '-']: murs(v, '--dire' in sys.argv)
