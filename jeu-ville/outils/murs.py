#!/usr/bin/env python3
"""Nobody walks through a wall: the thin walls, the halls and the courts that the plan of the feet forgot (Beijing: the red walls and the halls of the palace ; a garden wall elsewhere).
The squares are 1 m wide and the plan of the feet was drawn from the blocks of houses only: a wall thinner than a square, or a hall described roof by roof, stood on open squares.

1. Every upright face that reaches the ground and is taller than a child is followed on the ground ; where the square under it is open and the squares one metre before and
   behind it are open too, it is shut. A house front is not touched (behind it the squares are shut already), nor the roadway (cars drive there: passages.py).
2. What those walls lock, counted by the game's own rule (sol.js passe: the feet stand where the four squares around them are open):
   - under a roof: the inside of a hall. Shut, like every house.
   - less than 30 m2 in the open: a nook between two walls. Shut.
   - a court in the open: it gets a GATE, cut through its wall (or through the hall that closes it) by passages.py, 3.2 m wide: where a street of the map arrives at the wall,
     else on the south side, in the middle, else where the wall is thinnest. Ours, never to be told as a fact: the place of these gates.
   A court inside another one gets its gate at the next turn. A gate through a hall that stands on its terrace is the last choice: its floor is the terrace, and it is cut only where one
   arrives level at both ends (from a ramp to a ramp) or where the terrace is one step high.
   A court that no straight gate of less than 40 m can reach: under 200 m2 it is shut, else it is left as it was, and told.
  python3 jeu-ville/outils/murs.py [--dire] ID…        last of step 7 (GR43.md) ; running it twice changes nothing more ; --dire only tells (the first ring of gates)
Needs numpy, scipy, pillow, shapely."""
import sys, os
import numpy as np
from scipy import ndimage as nd
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__))); import passages as PS
from passages import lire, ecrire

LARGE, LOIN, PETIT = 3.2, 40, 30
SENS = [(0, 1, 'south'), (0, -1, 'north'), (1, 0, 'east'), (-1, 0, 'west')]      # (dx, dz): z grows to the south


def noeuds(g):
    """the points where the feet stand: the corner of four open squares"""
    o = (g != 0) & (g != 4); n = np.zeros_like(o); n[1:, 1:] = o[1:, 1:] & o[:-1, 1:] & o[1:, :-1] & o[:-1, :-1]; return n


def cases(n):
    """the squares around a set of such points"""
    c = n.copy(); c[:-1] |= n[1:]; c[:, :-1] |= n[:, 1:]; c[:-1, :-1] |= n[1:, 1:]; return c


def lecture(ident):
    """the squares under a thin wall, and those under a roof"""
    from PIL import Image, ImageDraw
    T, B = lire(ident); W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz')); ht = B['sol'].reshape(nz, nx) / 50; gr = B['grille']; OBST = np.full(gr.shape, -1e9, 'f4'); PLAF = np.full(gr.shape, 1e9, 'f4')
    sol = lambda x, z: ht[np.clip(((z + H) / pas + .5).astype(int), 0, nz - 1), np.clip(((x + W) / pas + .5).astype(int), 0, nx - 1)]
    case = lambda x, z: (np.floor(z).astype(int) + H, np.floor(x).astype(int) + W)
    ta = Image.new('F', (2 * W, 2 * H), 0); dr = ImageDraw.Draw(ta)      # the decks (terraces, stairs, bridges) and their height: a gate through a hall that stands on one has its floor up there
    for p in sorted(T.get('ponts', []), key=lambda p: max(p['y'])):
        if len(p['p']) > 2: dr.polygon([(x + W, z + H) for x, z in p['p']], fill=float(max(p['y'])))
    ta = np.asarray(ta); zz, xx = np.nonzero(ta); ta = ta.copy(); ta[zz, xx] = np.maximum(ta[zz, xx] - sol(xx - W + .5, zz - H + .5), .1)
    im = Image.new('L', (2 * W, 2 * H), 0); dr = ImageDraw.Draw(im)
    for t in T['tuiles']:
        if t.get('pont') or not len(t['I']): continue
        P = t['P'] / 20; I = t['I']; q = P[I]; n = np.cross(q[:, 1] - q[:, 0], q[:, 2] - q[:, 0]); ln = np.linalg.norm(n, axis=1); droit = (abs(n[:, 1]) < .05 * ln) & (ln > .01) & (t['S'][I[:, 0], 0] != 10)
        c = q.mean(1); haut = (abs(n[:, 1]) > .05 * (ln + 1e-9)) & (c[:, 1] > sol(c[:, 0], c[:, 2]) + ta[case(np.clip(c[:, 0], -W, W - 1), np.clip(c[:, 2], -H, H - 1))] + 2.2)      # a roof: above the head of one who stands there, on the ground or on a terrace
        for f in q[haut]: dr.polygon([(x + W, z + H) for x, _, z in f], fill=255)
        q = q[droit]
        if not len(q): continue
        d = np.stack([np.hypot(*(q[:, i] - q[:, j])[:, [0, 2]].T) for i, j in ((0, 1), (1, 2), (2, 0))], 1); m = d.argmax(1); r = np.arange(len(q)); a = q[r, m][:, [0, 2]]; b = q[r, (m + 1) % 3][:, [0, 2]]; L = d[r, m]
        ok = (L > .3) & (np.abs(a[:, 0]) < W - 3) & (np.abs(b[:, 0]) < W - 3) & (np.abs(a[:, 1]) < H - 3) & (np.abs(b[:, 1]) < H - 3) & (q[:, :, 1].max(1) - q[:, :, 1].min(1) > 1.2); q, a, b, L = q[ok], a[ok], b[ok], L[ok]
        if not len(a): continue
        u = (b - a) / L[:, None]; nrm = np.stack([-u[:, 1], u[:, 0]], 1); sv = np.einsum('ijk,ik->ij', q[:, :, [0, 2]] - a[:, None, :], u); yv = q[:, :, 1]      # each corner along the wall, and its height
        for s in np.arange(0, L.max() + .25, .25):
            v = s <= L; p = a[v] + u[v] * s; bas = np.full(v.sum(), 1e9); haut = np.full(v.sum(), -1e9)      # the wall at this very place: a wall cut open by a gate stands above it
            for i, j in ((0, 1), (1, 2), (2, 0)):
                si, sj, yi, yj = sv[v, i], sv[v, j], yv[v, i], yv[v, j]; e = (np.minimum(si, sj) - 1e-6 <= s) & (s <= np.maximum(si, sj) + 1e-6) & (np.abs(sj - si) > 1e-6); y = yi + (yj - yi) * (s - si) / np.where(np.abs(sj - si) > 1e-6, sj - si, 1); bas = np.where(e, np.minimum(bas, y), bas); haut = np.where(e, np.maximum(haut, y), haut)
            c = case(p[:, 0], p[:, 1]); s0 = sol(p[:, 0], p[:, 1]) + ta[c];      # (from the floor of a terrace where there is one: its own edge is a step, not a wall)
            c1 = case(*(p + nrm[v]).T); c2 = case(*(p - nrm[v]).T); o = (haut > -1e8) & (gr[c] != 0) & (gr[c] != 2) & (gr[c1] != 0) & (gr[c2] != 0); b_, h_ = (bas - s0)[o], (haut - s0)[o]; du_sol = b_ < 1.2; np.maximum.at(OBST, (c[0][o][du_sol], c[1][o][du_sol]), h_[du_sol]); np.minimum.at(PLAF, (c[0][o][~du_sol], c[1][o][~du_sol]), b_[~du_sol])      # what rises from the ground, and the lowest thing above: a wall is two triangles, one over the other along its diagonal
    # a wall: it rises 1.6 m from the ground, or leaves less than 1.8 m under what hangs above (a gate keeps the step of its terrace under its lintel: no wall)
    return T, B, (OBST > 1.6) | (PLAF < 1e8) & (PLAF - np.maximum(OBST, 0) < 1.8), np.asarray(im) > 0, ta


def murs(ident, dire):
    faites = 0; deja = set(); avant = None; compte = [0, 0, 0]
    for tour in range(10):
        T, B, mur, toit, tablier = lecture(ident); W, H = T['W'], T['H']; gr = B['grille']; autour = nd.grey_dilation(tablier, size=(3, 3))
        if avant is None: l0, _ = nd.label(noeuds(gr)); t0 = np.bincount(l0.ravel()); t0[0] = 0; avant = l0 == t0.argmax(); depart = gr.copy(); par_nous = np.zeros_like(mur)      # where one could go before this tool
        g2 = gr.copy(); g2[mur] = 0; lab, nb = nd.label(noeuds(g2)); t = np.bincount(lab.ravel()); t[0] = 0; grand = int(t.argmax())
        halles = np.zeros_like(mur); recoins = np.zeros_like(mur); cours = []; objets = nd.find_objects(lab)
        for k in range(1, nb + 1):
            if k == grand or objets[k - 1] is None: continue
            sl = objets[k - 1]; r = lab[sl] == k
            if not (r & avant[sl]).any(): continue      # nobody came here before either
            if toit[sl][r].mean() >= .5: halles[sl] |= r
            elif t[k] < PETIT: recoins[sl] |= r
            else: cours.append(k)
        ouvert = (gr != 0) & (gr != 4); ferme = (mur | cases(halles) | cases(recoins)) & ouvert | mur & (gr == 4);      # (a wall in the water: no boat through it either)
        par_nous |= mur & ouvert
        compte[0] += int((mur & ouvert).sum()); compte[1] += int((cases(halles) & ferme & ~mur).sum()); compte[2] += int((cases(recoins) & ferme & ~mur).sum())
        # ---------- a gate for each court that touches the town (or a court that has its gate already)
        portes, sans = [], []; rues = None
        for k in cours:
            sl = objets[k - 1]; z0, x0 = sl[0].start, sl[1].start; r = lab[sl] == k; zs, xs = np.nonzero(r); zs += z0; xs += x0; cz, cx = zs.mean(), xs.mean(); choix = []
            for si, (dx, dz, nom) in enumerate(SENS):
                bord = lab[np.clip(zs + dz, 0, 2 * H - 1), np.clip(xs + dx, 0, 2 * W - 1)] != k; z, x = zs[bord], xs[bord]; vivant = np.ones(len(z), bool); trouve = {}; monte = np.zeros(len(z), bool)
                for e in range(1, LOIN + 1):
                    zz, xx = z + dz * e, x + dx * e; vivant &= (zz > 2) & (zz < 2 * H - 2) & (xx > 2) & (xx < 2 * W - 2); zc, xc = np.clip(zz, 0, 2 * H - 1), np.clip(xx, 0, 2 * W - 1); l = lab[zc, xc]
                    for i in np.nonzero(vivant & (l == grand))[0]: trouve[(int(z[i]), int(x[i]))] = e + 100 * monte[i]
                    monte |= autour[zc, xc] > 0
                    vivant &= (l == 0) | halles[zc, xc] | recoins[zc, xc]      # through a wall, a hall, a nook: never through another court, over water or a roadway ; through a hall on its terrace only if nothing else (e + 100)
                    vivant &= (gr[zc, xc] != 4) & (gr[zc, xc] != 2)
                    if not vivant.any(): break
                # a gate needs its width: the two points on each side go through as well, about as far
                bons = [(p, e) for p, e in trouve.items() if all(abs(trouve.get((p[0] + abs(dx) * j, p[1] + abs(dz) * j), 99) - e) <= 2 for j in (-2, -1, 1, 2))]
                def palier(p, e):      # over a terrace: its height ; no gate if one would have to climb more than a step at either end (a gate hall is entered from its ramps)
                    h = [float(autour[p[0] + dz * i, p[1] + dx * i]) for i in range(0, (e % 100) + 1)]; return max(h) <= 1.3 or min(h[0], h[-1]) >= max(h) - .6
                bons = [(p, e) for p, e in bons if e < 100 or palier(p, e)]
                if not bons: continue
                emin = min(e for _, e in bons); haut_ = emin >= 100; bons = [(p, e % 100) for p, e in bons if (e >= 100) == haut_]; emin %= 100; bons = [(p, e) for p, e in bons if e <= emin + 1]; p, e = min(bons, key=lambda q: abs(q[0][0] - cz) * abs(dx) + abs(q[0][1] - cx) * abs(dz))
                a = (p[1] - W - dx * 6, p[0] - H - dz * 6); b = (p[1] - W + dx * (e + 6), p[0] - H + dz * (e + 6)); mil = ((a[0] + b[0]) / 2, (a[1] + b[1]) / 2)
                if rues is None: from shapely.geometry import LineString, Point; from shapely.strtree import STRtree; rues = [LineString(q['p']) for q in T['rues'] if len(q['p']) > 1]; arbre = STRtree(rues) if rues else None
                pres = bool(rues) and any(rues[i].distance(Point(mil)) < 4 for i in arbre.query(Point(mil).buffer(4)))
                choix.append(((haut_, not pres, e > 25, si if e <= 25 else e, e), a, b, nom, e, pres, haut_, dx, dz))
            choix = [c for c in choix if (c[1], c[2]) not in deja]
            if not choix: sans.append((int(cx) - W, int(cz) - H, int(t[k]), k)); continue
            _, a, b, nom, e, pres, haut_, dx_, dz_ = min(choix); deja.add((a, b)); portes.append(dict(n='porte', l=LARGE, p=[list(a), list(b)], pied=1, sur=float(max(autour[int(round(a[1] + dz_ * i)) + H, int(round(a[0] + dx_ * i)) + W] for i in range(6, e + 7))) + .05 if haut_ else 0)); print('   gate: court of %d m2 at (%d, %d), on the %s side%s, through %d m%s' % (t[k], cx - W, cz - H, nom, ' where a street arrives' if pres else '', e, ', over a terrace' if haut_ else ''))
        if dire: break
        if ferme.any(): gr[ferme] = 0; ecrire(ident, T, B)
        if not portes: break
        PS.passages(ident, False, portes); faites += len(portes)
    if sans:      # a court left without a gate: a small one is shut like a nook, a large one keeps its walls as they were and is told
        petites = [c for c in sans if c[2] < 200]; sans = [c for c in sans if c[2] >= 200]
        if petites:
            print('  ', len(petites), 'small courts that no straight gate reaches, shut:', ' '.join('(%d, %d) %d m2' % c[:3] for c in petites)); m = cases(np.isin(lab, [c[3] for c in petites])) & (gr != 0) & (gr != 4); compte[2] += int(m.sum())
            if not dire and m.any(): gr[m] = 0; ecrire(ident, T, B)
    if sans:
        print('  ', len(sans), 'courts that no straight gate reaches, left as they were:', ' '.join('(%d, %d) %d m2' % c[:3] for c in sorted(sans, key=lambda c: -c[2])[:8]))
        m = nd.binary_dilation(np.isin(lab, [c[3] for c in sans]), np.ones((3, 3), bool), iterations=3) & par_nous
        if not dire and m.any(): gr[m] = depart[m]; ecrire(ident, T, B)
        compte[0] -= int(m.sum())
    print(ident, ':', faites, 'gates cut,', compte[0], 'open squares under a thin wall,', compte[1], 'inside halls,', compte[2], 'in nooks', '(the first ring of gates only)' if dire else ': shut')


if __name__ == '__main__':
    for v in [a for a in sys.argv[1:] if a[0] != '-']: murs(v, '--dire' in sys.argv)
