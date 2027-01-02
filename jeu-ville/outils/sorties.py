#!/usr/bin/env python3
"""A street that leaves a bridge through its side. The Pont Neuf of Paris is drawn as one deck from bank to bank, over the tip of the island, 2.2 m above its ground ; the Place du Pont-Neuf leaves the deck
there, in the middle: the street fell 2.2 m under the side wall of the deck, the parapet ran across it, and a car on the deck hid behind the wall (the camera stood in the square below).
Where a street crosses the side of a deck (not its two ends) with a step of 1.2 to 2.8 m (less is a kerb, more is a street that passes under the bridge), the ground of the street comes up to the deck:
level with it for 14 m, then down to the ground at 7 cm a metre, as wide as the street and its pavements ; under the deck the ground comes up just below it ; the parapet is opened as wide as the street ; the trees follow the ground.
  python3 jeu-ville/outils/sorties.py [--dire] ID…        after ponts.py, before poser.py (the houses near are set on the new ground) ; running it twice changes nothing more ; --dire only tells
Needs shapely, numpy."""
import sys, os, math
import numpy as np
from shapely.geometry import LineString, Point, Polygon
from shapely.ops import substring
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__))); from passages import lire, ecrire
PLAT, PENTE = 14, .07


def sorties(ident, dire):
    T, B = lire(ident); W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz')); ht = B['sol'].reshape(nz, nx) / 50; h0 = ht.copy(); gr = B['grille']; fait = 0
    tablier = lambda p, x, z: (lambda s: p['y'][0] + (p['y'][1] - p['y'][0]) * s + p['c'] * math.sin(math.pi * s))(min(1, max(0, ((x - p['a'][0]) * p['u'][0] + (z - p['a'][1]) * p['u'][1]) / p['l'])))
    noeud = lambda x, z: float(h0[min(nz - 1, max(0, round((z + H) / pas))), min(nx - 1, max(0, round((x + W) / pas)))])
    ponts = [(k, p, Polygon(p['p']).buffer(0)) for k, p in enumerate(T['ponts']) if 'a' in p and p.get('n') != 'bac']
    for k, p, P in ponts:
        for r in T['rues']:
            L = LineString(r['p'])
            if not L.intersects(P.exterior): continue
            I = L.intersection(P.exterior)
            for q in [g for g in getattr(I, 'geoms', [I]) if g.geom_type == 'Point']:
                s = ((q.x - p['a'][0]) * p['u'][0] + (q.y - p['a'][1]) * p['u'][1]) / p['l']; e = L.project(q); d = tablier(p, q.x, q.y)
                sens = next((g for g in (1, -1) if 0 <= e + 3 * g <= L.length and not P.contains(L.interpolate(e + 3 * g))), 0)
                if not .1 < s < .9 or not sens: continue
                g0 = noeud(*L.interpolate(e + 3 * sens).coords[0])
                if not 1.2 < d - g0 < 2.8: continue
                long = PLAT + (d - g0) / PENTE; dehors = substring(L, e, min(L.length, e + long)) if sens > 0 else substring(L, e, max(0, e - long)); R = r['l'] / 2 + 2.5; n = 0
                if dehors.length < 6: continue
                for j in range(nz):
                    for i in range(nx):
                        x, z = -W + i * pas, -H + j * pas; pt = Point(x, z); a = dehors.distance(pt)
                        if a > R + pas or gr[min(2 * H - 1, z + H), min(2 * W - 1, x + W)] == 4: continue
                        if any(Q.contains(pt) for _, _, Q in ponts):      # under a deck: just below it
                            but = min(tablier(pp, x, z) for _, pp, Q in ponts if Q.contains(pt)) - .3
                        else: m = dehors.project(pt); but = d - max(0, m - PLAT) * PENTE
                        but = h0[j, i] + (but - h0[j, i]) * min(1, max(0, (R + pas - a) / pas))      # and back to the ground of the square within one mesh of the net
                        if but > ht[j, i] + .05: ht[j, i] = but; n += 1
                # the parapet of that bridge, opened as wide as the street
                for g in [g for g in T['gardes'] if g.get('k') == k]:
                    G = LineString(g['p'])
                    if G.distance(q) > 1.5: continue
                    m = G.project(q); l2 = r['l'] / 2 + 1.2; bouts = [substring(G, 0, m - l2)] if m - l2 > 1 else []; bouts += [substring(G, m + l2, G.length)] if G.length - m - l2 > 1 else []
                    g['p'] = [[round(x, 1), round(z, 1)] for x, z in bouts[0].coords] if bouts else g['p'][:1] * 2
                    for b in bouts[1:]: T['gardes'].append(dict(g, p=[[round(x, 1), round(z, 1)] for x, z in b.coords]))
                fait += n > 0; print('   ', p.get('n'), ':', r['n'], 'leaves the side of the deck at', round(q.x), round(q.y), '; the deck is at %.1f, the ground at %.1f ;' % (d, g0), n, 'points of the ground raised')
    print(ident, ':', fait, 'streets brought up to their bridge')
    if dire or not fait: return
    def sol(x, z):
        a, b = (x + W) / pas, (z + H) / pas; i, j = min(max(int(a), 0), nx - 2), min(max(int(b), 0), nz - 2); u, v = a - i, b - j; A, Bq, C, E = ht[j, i], ht[j, i + 1], ht[j + 1, i], ht[j + 1, i + 1]
        return A + (Bq - A) * u + (C - A) * v if u + v <= 1 else E + (C - E) * (1 - u) + (Bq - E) * (1 - v)
    if T['arbres'][0]:
        A = np.frombuffer(B['arbres'], '<i2', T['arbres'][0] * 4).reshape(-1, 4).copy(); n = 0
        for a in A:
            x, z = a[0] / 20, a[1] / 20; j, i = int((z + H) / pas), int((x + W) / pas)
            if 0 <= j < nz - 1 and 0 <= i < nx - 1 and (ht[j:j + 2, i:i + 2] != h0[j:j + 2, i:i + 2]).any(): a[2] = round(sol(x, z) * 20); n += 1
        B['arbres'] = A.astype('<i2').tobytes(); print('   ', n, 'trees follow the ground')
    B['sol'] = np.round(ht * 50).astype('<u2').reshape(-1); ecrire(ident, T, B)


if __name__ == '__main__':
    for v in [a for a in sys.argv[1:] if a[0] != '-']: sorties(v, '--dire' in sys.argv)
