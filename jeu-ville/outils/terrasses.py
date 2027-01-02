#!/usr/bin/env python3
"""Two streets side by side on two terraces (Montée du Grund and the Chemin de la Corniche in Luxembourg: 5 m apart, 9 m of height between them). The ground is a net of 4 m: the rock face between them
takes one whole mesh of the net, and the map draws both streets nearer to each other than that. Each street then lay half on its terrace, half on the face: it leaned like the hill.
The ground is right, the lines are a few metres off: every stretch of street that leans is moved sideways onto the flat band the ground holds beside it (5 m at most, eased in and out over 4 m for each metre moved,
never at its two ends, never into a house, onto water or a bridge), the ground picture gets its roadway there and grass where it was, the crossings painted on it follow, and the kerb picture is drawn again.
  python3 jeu-ville/outils/terrasses.py [--dire] luxembourg        after poser.py --aplanir, ponts.py and passages.py ; running it twice changes nothing more ; --dire only tells
Needs shapely, numpy, scipy, pillow."""
import sys, os, math, struct
import numpy as np
from shapely.geometry import LineString, Point, Polygon
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__))); from passages import lire, ecrire, ICI
PENCHE, PLAT, LOIN = .12, .06, 5


def bords(ident, T):
    """villes/ID-bord.webp again, as bords.py draws it (the distance to the edge of the roadway, twice a metre), without softening the ground picture a second time."""
    from PIL import Image
    from scipy import ndimage as nd
    W, H = T['W'], T['H']; im = Image.open(ICI + ident + '-sol.webp'); w, h = im.size; e = w / (2 * W); R = 3.2; m = np.full((h, w), -R, 'f4')
    for r in T['rues']:
        l = r.get('l0', r['l'])
        for a, b in zip(r['p'], r['p'][1:]):
            x0, x1 = sorted((a[0], b[0])); z0, z1 = sorted((a[1], b[1])); g = l / 2 + R; i0, i1 = max(0, int((x0 - g + W) * e)), min(w, int((x1 + g + W) * e) + 2); j0, j1 = max(0, int((z0 - g + H) * e)), min(h, int((z1 + g + H) * e) + 2)
            if i1 <= i0 or j1 <= j0: continue
            X, Z = np.meshgrid((np.arange(i0, i1) + .5) / e - W, (np.arange(j0, j1) + .5) / e - H); ux, uz = b[0] - a[0], b[1] - a[1]; n = ux * ux + uz * uz or 1; t = np.clip(((X - a[0]) * ux + (Z - a[1]) * uz) / n, 0, 1); m[j0:j1, i0:i1] = np.maximum(m[j0:j1, i0:i1], l / 2 - np.hypot(X - a[0] - ux * t, Z - a[1] - uz * t))
    A = np.asarray(im.convert('RGB')).astype('f4'); eau = nd.binary_opening((A[..., 2] - A[..., 0] > 28), iterations=2)
    de = nd.distance_transform_edt(~eau) / e; m = np.minimum(np.clip(m, -R, R), np.where(eau.any(), np.clip(de - .6, -R, R), R)); m = nd.gaussian_filter(m, .9)
    Image.fromarray(np.clip(128 + m * 40 + .5, 0, 255).astype('uint8')).save(ICI + ident + '-bord.webp', lossless=True, quality=100, method=6)


def terrasses(ident, dire):
    T, B = lire(ident); W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz')); ht = B['sol'].reshape(nz, nx) / 50; gr = B['grille']; ponts = [Polygon(p['p']).buffer(0) for p in T['ponts']]
    def sol(x, z):
        a, b = (x + W) / pas, (z + H) / pas; i, j = min(max(int(a), 0), nx - 2), min(max(int(b), 0), nz - 2); u, v = min(max(a - i, 0), 1), min(max(b - j, 0), 1); A, Bq, C, E = ht[j, i], ht[j, i + 1], ht[j + 1, i], ht[j + 1, i + 1]
        return float(A + (Bq - A) * u + (C - A) * v if u + v <= 1 else E + (C - E) * (1 - u) + (Bq - E) * (1 - v))
    case = lambda x, z: int(gr[int(math.floor(z)) + H, int(math.floor(x)) + W]) if abs(x) < W - 1 and abs(z) < H - 1 else 0
    def penche(x, z, n, l):      # how much the ground leans across the street at that point, as outils/defauts.js measures it, and over its whole width
        e = l * .4; y = [sol(x + n[0] * t, z + n[1] * t) for t in np.linspace(-l / 2, l / 2, 9)]; return max(abs(sol(x - n[0] * e, z - n[1] * e) - sol(x + n[0] * e, z + n[1] * e)) / (2 * e), (max(y) - min(y)) / l * .5)
    deplaces, avant, apres = [], 0, 0
    for r in T['rues']:
        if len(r['p']) < 2: continue
        L = LineString(r['p']); l = r['l']
        if L.length < 12: continue
        n = int(L.length) + 1; D = np.linspace(0, L.length, n); X = np.array([L.interpolate(d).coords[0] for d in D]); U = np.gradient(X, axis=0); U /= np.hypot(*U.T)[:, None] + 1e-9; N = np.stack([-U[:, 1], U[:, 0]], 1)
        libre = np.array([abs(x) < W - 14 and abs(z) < H - 14 and all(q.distance(Point(x, z)) > 12 for q in ponts) for x, z in X]); k0 = np.array([penche(x, z, nn, l) if f else 0 for (x, z), nn, f in zip(X, N, libre)])
        if not (k0 > PENCHE).any(): continue
        o = np.zeros(n); vide = lambda i, e: all(case(X[i, 0] + N[i, 0] * (e + t), X[i, 1] + N[i, 1] * (e + t)) not in (0, 4) for t in np.linspace(-l / 2 - 1, l / 2 + 1, 9))      # no house and no water under the street there, nor within a metre
        for i in np.nonzero(k0 > PENCHE)[0]:
            for e in sorted(np.arange(-LOIN, LOIN + .1, .5), key=abs):
                x, z = X[i] + N[i] * e
                if penche(x, z, N[i], l) < PLAT and vide(i, e): o[i] = e; break
        if not o.any(): continue
        o = np.array([np.median(o[max(0, i - 4):i + 5]) for i in range(n)])      # one metre that found another band: the move of its 9 m of street
        i_ = np.arange(n); plus = np.array([max(np.maximum(o, 0) - .25 * abs(i_ - i)) for i in i_]); moins = np.array([max(np.maximum(-o, 0) - .25 * abs(i_ - i)) for i in i_]); o = np.maximum(plus, 0) - np.maximum(moins, 0)
        o = np.sign(o) * np.minimum(abs(o), .25 * np.minimum(i_, n - 1 - i_))      # the two ends stay where the other streets meet them
        for _ in range(12):      # eased, the move must still keep out of the houses: where it does not, less of it, and the easing again
            g = [i for i in range(n) if abs(o[i]) > .2 and not vide(i, o[i])]
            if not g: break
            for i in g: o[i] -= np.sign(o[i]) * .5
            m = np.array([min(abs(o) + .25 * abs(i_ - i)) for i in i_]); o = np.sign(o) * np.minimum(abs(o), m)
        Y = X + N * o[:, None]; k1 = np.array([penche(x, z, nn, l) if f else 0 for (x, z), nn, f in zip(Y, N, libre)]); a, b = int((k0 > PENCHE).sum()), int((k1 > PENCHE).sum())
        if b >= a or abs(o).max() < .5: continue
        neuve = LineString(Y).simplify(.2); deplaces.append((r, L, neuve, D, o, X, N)); avant += a; apres += b
        print('   moved onto its terrace:', r['n'], 'near', [round(v) for v in X[int(np.argmax(abs(o)))]], '%.1f m at most over %d m ; leaning %d m -> %d m' % (abs(o).max(), int((abs(o) > .5).sum()), a, b))
    print(ident, ':', len(deplaces), 'streets moved, leaning', avant, 'm ->', apres, 'm')
    if dire or not deplaces: return
    # ---------- the crossings painted on the streets that moved
    n_, d_ = T['zebres']; Z = np.frombuffer(B['zebres'], '<f4', n_ * 5).reshape(-1, 5).copy(); nb = 0
    for r, L, neuve, D, o, X, N in deplaces:
        for q in Z:
            p = Point(q[0], q[1])
            if L.distance(p) < 1.5: i = int(np.argmin(np.hypot(X[:, 0] - q[0], X[:, 1] - q[1]))); q[0] += N[i, 0] * o[i]; q[1] += N[i, 1] * o[i]; nb += abs(o[i]) > .3
    B['zebres'] = Z.astype('<f4').tobytes() if n_ else B['zebres']
    # ---------- the picture of the ground: grass where the street was, its roadway where it is
    from PIL import Image, ImageDraw
    f = ICI + ident + '-sol.webp'; im = Image.open(f); px = np.asarray(im).copy(); e = im.size[0] / (2 * W); d = ImageDraw.Draw(im); xy = lambda p: ((p[0] + W) * e, (p[1] + H) * e); morceaux = []
    for r, L, neuve, D, o, X, N in deplaces:
        i = 0
        while i < len(o):
            if abs(o[i]) < .7: i += 1; continue
            j = i
            while j + 1 < len(o) and abs(o[j + 1]) >= .7: j += 1
            if j - i >= 2: morceaux.append((r['l'], LineString(X[i:j + 1]), LineString(X[i:j + 1] + N[i:j + 1] * o[i:j + 1, None])))
            i = j + 1
        c = [px[int(y), int(x), :3] for x, y in (xy(q) for q, v in zip(X, o) if abs(v) < .2) if 0 <= int(y) < px.shape[0] and 0 <= int(x) < px.shape[1]]; r['_c'] = tuple(int(v) for v in np.median(c, axis=0)) if len(c) > 4 else (112, 110, 116)
    for l, vieux, neuf in morceaux: d.polygon([xy(p) for p in vieux.buffer(l / 2 + 1.6, cap_style='flat').exterior.coords], fill=(133, 166, 94))
    for (l, vieux, neuf), (r, *_) in zip(morceaux, [q for q in deplaces for _ in range(sum(1 for m in morceaux if m[1].distance(q[1]) < .01 and m[0] == q[0]['l']))] or deplaces):
        d.polygon([xy(p) for p in neuf.buffer(l / 2 + 1.1, cap_style='flat').exterior.coords], fill=(214, 206, 190)); d.polygon([xy(p) for p in neuf.buffer(l / 2 - .3, cap_style='flat').exterior.coords], fill=r.get('_c', (112, 110, 116)))
    for r, L, neuve, *_ in deplaces: r.pop('_c', None); r['p'] = [[round(x, 1), round(z, 1)] for x, z in neuve.coords]
    from PIL import ImageFilter
    im = Image.composite(im.filter(ImageFilter.GaussianBlur(.8)), im, Image.fromarray(((np.asarray(im) != px).any(2) * 255).astype('uint8')).filter(ImageFilter.MaxFilter(5)))      # soft edges, as the rest of the picture, only where it was painted
    im.save(f, quality=80, method=6, exact=True); ecrire(ident, T, B); bords(ident, T); print('   ', nb, 'crossings followed their street ; ground picture and kerbs drawn again')


if __name__ == '__main__':
    for v in [a for a in sys.argv[1:] if a[0] != '-']: terrasses(v, '--dire' in sys.argv)
