#!/usr/bin/env python3
"""Two streets side by side on two terraces (Montée du Grund and the Chemin de la Corniche in Luxembourg: 5 m apart, 9 m of height between them). The ground is a net of 4 m: the rock face between them
takes one whole mesh of the net, and the map draws both streets nearer to each other than that. Each street then lay half on its terrace, half on the face: it leaned like the hill.
The ground is right, the lines are a few metres off: every stretch of street that leans is moved sideways onto the flat band the ground holds beside it (5 m at most, eased in and out over 4 m for each metre moved,
never at its two ends, never into a house, onto water or a bridge), the ground picture gets its roadway there and grass where it was, the crossings painted on it follow, and the kerb picture is drawn again.
  python3 jeu-ville/outils/terrasses.py [--dire] luxembourg        after poser.py --aplanir, ponts.py and passages.py ; running it twice changes nothing more ; --dire only tells
Second stage, the places of PLACES (ticket GR73): where no flat band is wide enough, the net itself is laid flat under the street, and the street moves first if its neighbour needs the same points of the net (see niveler).
Then sorties.py, poser.py, lisiere.py and murs.py again.
Needs shapely, numpy, scipy, pillow."""
import sys, os, math, struct
import numpy as np
from shapely.geometry import LineString, Point, Polygon
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__))); from passages import lire, ecrire, ICI
PENCHE, PLAT, LOIN = .12, .06, 5
# The places of the second stage: (name of the street, a point A on its line, a point B on its line, what replaces the line between A and B: None, the line stays ; else its new points [x, z] or [x, z, height of the street there]).
# The lines and the heights are ours, a few metres from the map, chosen so that each street has its own three rows of the net: nothing here is a fact to teach. In the order given ; a point of the net belongs to the first street that takes it.
PLACES = {'luxembourg': [
    ('Chemin de la Corniche', (291.9, 81.0), (287.5, 90.0), None),      # where the Corniche comes onto its bridge: the row of 284 m is its abutment
    ('Rue Large', (278.7, 79.6), (279.7, 103.5), [[277.3, 84.5], [277.3, 96]]),      # under that bridge the street lay in a gutter, one point of the net wide: 1.4 m to the west, on the rows of 272 to 280 m
    ('Chemin de la Corniche', (265.5, 177.7), (265.1, 201.8), [[265.5, 190]]),      # its bulge to the east took the row of the lane below: straight
    ('Chemin de la Corniche', (261.2, 144.5), (265.5, 177.7), [[261.2, 148], [264.4, 156.3], [265.2, 162], [265.5, 166]]),      # no further east than 265.5 m: the row of 268 m is its own from 144 to 176, the row of 272 m is not
    ('Chemin de la Corniche', (268.7, 99.3), (261.2, 131.4), [[261.8, 106.3], [261.3, 110, 45.3], [261.3, 123.4], [260.9, 127.5]]),      # north of that, the row of 268 m is the lane's: the Corniche stays on its bridge 6 m more, then on the rows of 256 to 264 m, cut into the hill
    ('Montée du Grund', (270.8, 127.9), (280.3, 193.2), [[273.5, 140], [274.5, 144], [274.6, 160, 40.5], [274.6, 172], [276.5, 180]])]}      # the lane below the Corniche: 3.7 m to the east, on the rows of 272 to 280 m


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


def niveler(ident, dire):
    """Two streets 6 m wide, 6.5 m apart, 6 m of height between them, on a net of 4 m: each needs three rows of the net to lie flat, and the face between them a fourth mesh. No move of 5 m finds that.
    For each place of PLACES: the line of the street is replaced between A and B, if the place says so ; every point of the net that the street stands on (the corners of the meshes under 0.4 of its width each side, what defauts.js measures)
    takes the height of the street there, which goes evenly from the ground at A to the ground at B, through the heights the place gives. A point already taken by a street before it in the list stays (told: the two are still too near).
    Under a house the ground moves 2 m at most. Once only: the head of the file then says « terrasses », as it says « plat ». Then the squares (the roadway where the street is, pavement or grass where it was ; grass too on the edge of a roadway left hanging over a face), the picture of the ground, the kerbs, and the trees back on the ground."""
    from shapely.ops import substring, unary_union
    from PIL import Image, ImageDraw, ImageFilter
    from scipy import ndimage as nd
    T, B = lire(ident); W, H, pas, nx, nz = (T[k] for k in ('W', 'H', 'pas', 'nx', 'nz')); ht = B['sol'].reshape(nz, nx) / 50; h0 = ht.copy(); gr = B['grille']; g0 = gr.copy(); pris = {}; bouge = []; faites = []
    if T.get('terrasses') or ident not in PLACES: return print(ident, ': the places of the second stage are done already (the head of the file says « terrasses »)' if T.get('terrasses') else ': no place for the second stage')
    def sol(x, z):
        a, b = (x + W) / pas, (z + H) / pas; i, j = min(max(int(a), 0), nx - 2), min(max(int(b), 0), nz - 2); u, v = min(max(a - i, 0), 1), min(max(b - j, 0), 1); A, Bq, C, E = ht[j, i], ht[j, i + 1], ht[j + 1, i], ht[j + 1, i + 1]
        return float(A + (Bq - A) * u + (C - A) * v if u + v <= 1 else E + (C - E) * (1 - u) + (Bq - E) * (1 - v))
    def coins(x, z):      # the three points of the net that carry the ground at (x, z)
        a, b = (x + W) / pas, (z + H) / pas; i, j = min(max(int(a), 0), nx - 2), min(max(int(b), 0), nz - 2); return [(j, i + 1), (j + 1, i), (j, i) if a - i + b - j <= 1 else (j + 1, i + 1)]
    def penche(r):      # metres of that street that lean, as outils/defauts.js counts them
        L = LineString(r['p']); e = r['l'] * .4; n = 0
        for d in np.arange(0, L.length, 2):
            (x, z), (x2, z2) = L.interpolate(d).coords[0], L.interpolate(min(d + .5, L.length)).coords[0]; u = np.hypot(x2 - x, z2 - z) or 1; ux, uz = (x2 - x) / u, (z2 - z) / u
            if abs(x) < W - 14 and abs(z) < H - 14 and not any(q.contains(Point(x, z)) for q in ponts): n += 2 * (abs(sol(x - uz * e, z + ux * e) - sol(x + uz * e, z - ux * e)) / (2 * e) > PENCHE)
        return n
    def tablier(p, x, z):      # the height of a deck, as sol.js reads it
        s = min(1, max(0, ((x - p['a'][0]) * p['u'][0] + (z - p['a'][1]) * p['u'][1]) / p['l'])); return p['y'][0] + (p['y'][1] - p['y'][0]) * s + p.get('c', 0) * np.sin(np.pi * s)
    ponts = [Polygon(p['p']).buffer(0) for p in T['ponts']]; rues = [r for r in T['rues'] if len(r['p']) > 1]; avant = [penche(r) for r in rues]
    for nom, A, Bb, entre in PLACES.get(ident, []):
        r = min((r for r in rues if r['n'] == nom), key=lambda r: LineString(r['p']).distance(Point(A)) + LineString(r['p']).distance(Point(Bb))); L = LineString(r['p']); l = r['l']; da, db = L.project(Point(A)), L.project(Point(Bb))
        if da > db: da, db = db, da; entre = entre and entre[::-1]
        pa, pb = L.interpolate(da).coords[0], L.interpolate(db).coords[0]; vieux = substring(L, da, db); neuf = LineString([pa] + [q[:2] for q in entre] + [pb]) if entre is not None else vieux
        if entre is not None:
            p = [list(q) for q in L.coords if L.project(Point(q)) < da - .05] + [list(q) for q in neuf.coords] + [list(q) for q in L.coords if L.project(Point(q)) > db + .05]; p = [[round(x, 1), round(z, 1)] for x, z in p]
            if p != r['p']: bouge.append((r, vieux, neuf, l))
            r['p'] = p
        faites.append((vieux, neuf, l))
        # the heights along the new line: the ground at A and at B, and the heights the place gives
        K = [(0., sol(*pa))] + [(neuf.project(Point(q[:2])), q[2]) for q in (entre or []) if len(q) > 2] + [(neuf.length, sol(*pb))]; cible = {}
        for s in np.arange(0, neuf.length + .01, .5):
            (x, z), (x2, z2) = neuf.interpolate(s).coords[0], neuf.interpolate(min(s + .5, neuf.length)).coords[0]
            if (x, z) == (x2, z2): x, z = neuf.interpolate(s - .5).coords[0]
            u = np.hypot(x2 - x, z2 - z) or 1; nx_, nz_ = -(z2 - z) / u, (x2 - x) / u
            for t in np.linspace(-l * .4, l * .4, 9): cible.update((c, 0) for c in coins(x + nx_ * t, z + nz_ * t))
        n, haut, bas, autre, maison = 0, 0., 0., 0, 0
        for j, i in sorted(cible):
            x, z = -W + i * pas, -H + j * pas; y = float(np.interp(neuf.project(Point(x, z)), [k[0] for k in K], [k[1] for k in K]))      # the height of the street where that point of the net is nearest to it
            for q, pg in zip(T['ponts'], ponts):      # where the street is the deck's, the ground stays under the deck: the two never take turns. Not at the foot of the hill that buries the deck: there the ground takes over
                t = tablier(q, x, z)
                if pg.contains(Point(x, z)) and abs(y - t) < 1 and not any(c not in cible and h0[c] > t + 1 for c in ((j - 1, i), (j + 1, i), (j, i - 1), (j, i + 1))): y = min(y, t - .35)
            if (j, i) in pris:
                if abs(pris[j, i][0] - y) > .5: autre += 1; print('      !! the point (%d, %d) is held at %.1f m by %s: %s wants it at %.1f m' % (x, z, *pris[j, i], nom, y))
                continue
            pris[j, i] = (y, nom); d = y - ht[j, i]
            if (g0[max(0, z + H - 1):z + H + 1, max(0, x + W - 1):x + W + 1] == 0).any() and abs(d) > 2: d = 2. * np.sign(d); maison += 1
            if abs(d) > .25: ht[j, i] += d; n += 1; haut = max(haut, d); bas = min(bas, d)      # a point within 25 cm of its height stays
        print('   %s, %d m near (%d, %d): %s, %d points of the net laid flat (%.1f m up, %.1f m down at most)%s%s' % (nom, neuf.length, *neuf.interpolate(neuf.length / 2).coords[0], 'moved %.1f m at most' % max(Point(q).distance(neuf) for q in vieux.coords) if entre is not None else 'where it was', n, haut, -bas, ', %d under a house: 2 m at most' % maison if maison else '', ', %d kept by another street' % autre if autre else ''))
    apres = [penche(r) for r in rues]; print(ident, ': leaning', sum(avant), 'm ->', sum(apres), 'm')
    for r, a, b in zip(rues, avant, apres):
        if b != a: print('      %s near (%d, %d): %d m -> %d m%s' % (r['n'], *r['p'][len(r['p']) // 2], a, b, ' !! worse' if b > a else ''))
    if dire: return
    B['sol'] = np.round(ht * 50).astype('<u2').ravel(); change = nd.binary_dilation(abs(ht - h0) > .05, iterations=1)
    # ---------- the squares: the roadway where the street is now ; where it was, pavement, or grass on a slope
    lignes = [(LineString(r['p']), r['l']) for r in rues]; nb = 0
    for r, vieux, neuf, l in bouge:
        x1, z1, x2, z2 = unary_union([vieux, neuf]).buffer(l / 2 + 2).bounds
        for z in range(int(z1) - 1, int(z2) + 2):
            for x in range(int(x1) - 1, int(x2) + 2):
                c = Point(x + .5, z + .5); k = gr[z + H, x + W]
                if k in (1, 3) and neuf.distance(c) <= l / 2: gr[z + H, x + W] = 2; nb += 1
                elif k == 2 and vieux.distance(c) <= l / 2 + 1 and all(q.distance(c) > w / 2 for q, w in lignes): gr[z + H, x + W] = 3 if np.hypot(sol(x + 1, z + .5) - sol(x, z + .5), sol(x + .5, z + 1) - sol(x + .5, z)) > .4 else 1; nb += 1
    # ---------- the edge of a roadway that hangs over the face beside it (beyond 0.4 of the width of every street, on ground steeper than stairs): grass, shut by its slope. One walked from there down the face
    def raide(x, z): a, b = (x + W) / pas, (z + H) / pas; i, j = min(max(int(a), 0), nx - 2), min(max(int(b), 0), nz - 2); A, Bq, C, E = ht[j, i], ht[j, i + 1], ht[j + 1, i], ht[j + 1, i + 1]; return (np.hypot(Bq - A, C - A) if a - i + b - j <= 1 else np.hypot(E - C, E - Bq)) > .85 * pas
    coupe = np.zeros(gr.shape, bool)
    for vieux, neuf, l in faites:
        x1, z1, x2, z2 = unary_union([vieux, neuf]).buffer(l / 2 + 2.5).bounds
        for z in range(int(z1) - 1, int(z2) + 2):
            for x in range(int(x1) - 1, int(x2) + 2):
                c = Point(x + .5, z + .5)
                if gr[z + H, x + W] == 2 and raide(x + .5, z + .5) and min(vieux.distance(c), neuf.distance(c)) < l / 2 + 2.5 and all(q.distance(c) > w * .4 for q, w in lignes) and not any(q.contains(c) for q in ponts): gr[z + H, x + W] = 3; coupe[z + H, x + W] = True; nb += 1
    # ---------- the picture of the ground: where the street was, grass ; where it is, its kerb and its roadway ; on the new faces, grass instead of pavement
    f = ICI + ident + '-sol.webp'; im = Image.open(f); px = np.asarray(im).copy(); e = im.size[0] / (2 * W); xy = lambda p: ((p[0] + W) * e, (p[1] + H) * e)
    def masque(formes):
        m = Image.new('L', im.size, 0); d = ImageDraw.Draw(m)
        for g in formes:
            for q in getattr(g, 'geoms', [g]):
                if not q.is_empty: d.polygon([xy(p) for p in q.exterior.coords], fill=255)
        return np.asarray(m) > 0
    herbe = np.array([133, 166, 94]); trottoir = np.array([214, 206, 190]); P = px[..., :3].astype(float)
    for r, vieux, neuf, l in bouge:
        c = [px[int(y), int(x), :3] for x, y in (xy(vieux.interpolate(d).coords[0]) for d in np.arange(0, vieux.length, 1))]; gris = np.median(c, axis=0)
        ailleurs = masque([q.buffer(w / 2 + 1.1) for q, w in lignes if q.distance(vieux) < 30 and q is not next(a for a, _ in lignes if a.equals(LineString(r['p'])))]); chaussees = masque([q.buffer(w / 2 - .3) for q, w in lignes if q.distance(neuf) < 30 and not q.equals(LineString(r['p']))])
        P[masque([vieux.buffer(l / 2 + 1.6, cap_style='flat')]) & ~ailleurs] = herbe; P[masque([neuf.buffer(l / 2 + 1.1, cap_style='flat')]) & ~chaussees] = trottoir; P[masque([neuf.buffer(l / 2 - .3, cap_style='flat')])] = gris
    gz, gx = np.gradient(ht, pas); hh, ww = px.shape[:2]; yy, xx = np.mgrid[0:hh, 0:ww]; k = ww / (2 * W) * pas; pente = nd.map_coordinates(np.hypot(gx, gz), [yy / k, xx / k], order=1); ici = nd.map_coordinates(change.astype(float), [yy / k, xx / k], order=1) > .3
    P[nd.zoom(coupe.astype('u1'), e, order=0)[:hh, :ww] > 0] = herbe
    rr, gg, bb = P[..., 0], P[..., 1], P[..., 2]; pale = (rr > 165) & (abs(rr - gg) < 22) & (rr - bb > 6) & (rr - bb < 50); P[ici & pale & (pente > .4)] = herbe
    zone = unary_union([n_.buffer(30) for _, n_, _ in faites]); sous = unary_union(ponts); rue = masque([q.difference(sous).buffer(w / 2 + .5) for q, w in lignes if q.intersects(zone) and not sous.contains(q)]); P[ici & ~rue & (pente > .85) & (abs(rr - gg) < 14) & (abs(gg - bb) < 14) & (rr < 150)] = herbe      # and no roadway left hanging on a new face (the abutment under the bridge of the Corniche: the street above it is the deck's)
    neuve = px.copy(); neuve[..., :3] = np.clip(P, 0, 255).astype('uint8'); diff = (neuve != px).any(2); im2 = Image.fromarray(neuve, im.mode)
    im2 = Image.composite(im2.filter(ImageFilter.GaussianBlur(.8)), im2, Image.fromarray((diff * 255).astype('uint8')).filter(ImageFilter.MaxFilter(5))); im2.save(f, quality=80, method=6, exact=True)
    # ---------- the trees back on the ground where it moved
    n_ = T['arbres'][0]; A = np.frombuffer(B['arbres'], '<i2', n_ * 4).reshape(-1, 4).astype(float) / [20, 20, 20, 1]; na = 0
    for a in A:
        y = sol(a[0], a[1])
        if abs(a[2] - y) > .1 and abs(a[0]) < W - 4 and abs(a[1]) < H - 4 and change[min(nz - 1, int((a[1] + H) / pas + .5)), min(nx - 1, int((a[0] + W) / pas + .5))]: a[2] = y; na += 1
    if n_: B['arbres'] = np.round(A * [20, 20, 20, 1]).astype('<i2').tobytes()
    T['terrasses'] = len(PLACES[ident]); ecrire(ident, T, B); bords(ident, T); print('   ', nb, 'squares changed,', int(diff.sum() / e / e), 'm2 of the ground picture painted again,', na, 'trees put back on the ground, kerbs drawn again')


if __name__ == '__main__':
    for v in [a for a in sys.argv[1:] if a[0] != '-']: terrasses(v, '--dire' in sys.argv); niveler(v, '--dire' in sys.argv)
