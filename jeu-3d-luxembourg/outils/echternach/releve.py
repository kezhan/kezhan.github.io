#!/usr/bin/env python3
"""Echternach, from the State's raw data to three small files kept here: relief.json (the ground and the trees, measured by laser in 2019), batiments.json (3D buildings of 2023, without their photos, each roof with its colour), sol-vu.png (what covers the ground, one dot a metre: g grass, s sand, p paving, a asphalt).
    pip install numpy pillow shapely scipy
    python3 releve.py FOLDER      FOLDER holds bat/batiments.json (outils-jeux/lieux/luxembourg3d.py echternach) and ciel/mnt.npy, ciel/mns.npy, ete.png (outils-jeux/lieux/ciel.py; the summer photo here covers x -250..250, z -300..190, 10 cm a dot)
The photo itself is not kept: people's gardens are on it. Licence of all three: CC0 (see outils-jeux/sources.md)."""
import json, math, os, sys
import numpy as np
from PIL import Image, ImageDraw
from scipy import ndimage as N
from shapely.geometry import Polygon, Point, LineString
from shapely.ops import unary_union
from shapely.prepared import prep
ICI = os.path.dirname(os.path.abspath(__file__)); F = sys.argv[1]; LIEU = json.load(open(os.path.join(ICI, '../../donnees/echternach.json'), encoding='utf8'))
S, C = np.load(F + '/ciel/mnt.npy'), np.load(F + '/ciel/mns.npy'); r = 490; S[S < 0] = np.nan; C[C < 0] = np.nan
i = N.distance_transform_edt(np.isnan(S), return_distances=False, return_indices=True); S = S[tuple(i)]; C = np.where(np.isnan(C), S, C)
at = lambda A, x, z: A[min(1959, max(0, int((z + r) * 2))), min(1959, max(0, int((x + r) * 2)))]
lisse = N.gaussian_filter(S, 3)
def grille(x0, z0, x1, z1, p, A): return [[round(float(at(A, x0 + i * p, z0 + j * p)), 2) for i in range(int((x1 - x0) / p) + 1)] for j in range(int((z1 - z0) / p) + 1)]
eau = unary_union([Polygon(e['p']).buffer(0) for e in LIEU['eau']]); niveau = float(np.median([at(S, x, z) for x in range(-300, 300, 10) for z in range(-350, 200, 10) if eau.buffer(-8).contains(Point(x, z))])); print('water', niveau)
B = json.load(open(F + '/bat/batiments.json')); photo = np.asarray(Image.open(F + '/ete.png').convert('RGB')).astype(float); emp = []; R = []
for b in B:
    P = [p for f in b['f'] for p in f['q']]; cx, cz = np.mean([p[0] for p in P]), np.mean([p[2] for p in P])
    for f in b['f']:
        if f['k'] == 'R' and len(f['q']) > 2: emp.append(Polygon([(p[0], p[2]) for p in f['q']]).buffer(.05))
    if not (-330 < cx < 350 and -430 < cz < 250): continue
    v = [f for f in b['f'] if f['k'] == 'R']; m = Image.new('L', (5000, 4900), 0); d = None; coul = None
    x0, x1, z0, z1 = [int(v_) for v_ in (min(p[0] for p in P), max(p[0] for p in P) + 1, min(p[2] for p in P), max(p[2] for p in P) + 1)]
    if x0 > -249 and x1 < 249 and z0 > -299 and z1 < 189:
        w = Image.new('L', ((x1 - x0) * 10, (z1 - z0) * 10), 0); D = ImageDraw.Draw(w); [D.polygon([((p[0] - x0) * 10, (p[2] - z0) * 10) for p in f['q']], fill=1) for f in v]
        t = photo[(z0 + 300) * 10:(z1 + 300) * 10, (x0 + 250) * 10:(x1 + 250) * 10][np.asarray(w) > 0]
        if len(t): l = t.sum(1); t = t[l >= np.percentile(l, 55)]; coul = [int(c) for c in np.median(t, 0)]      # the sunlit half
    n = b['n']; n = n if n and (n.startswith('Abbaye') or n in ('Denzelt', 'Orangerie', 'Pavillon', 'Trifolion', 'Basilique Saint-Willibrord', 'Saints-Pierre-et-Paul', 'Chapelle Saint-Nicolas', "Administration communale d'Echternach")) else None      # shops and homes keep no name
    R.append({'n': n, 'g': b['g'], 'h': b['h'], 'a': b['a'], 'c': coul, 'f': [[f['k'], [[round(c, 2 if n else 1) for c in p] for p in f['q']]] + ([[[[round(c, 2) for c in p] for p in h] for h in f['ho']]] if f.get('ho') else []) for f in b['f']]})
E_ = unary_union(emp).buffer(1.2); pe = prep(E_); H = N.gaussian_filter(np.clip(C - S, 0, 40), 1.6); M = (H == N.maximum_filter(H, 9)) & (H > 2.6); arbres = []; pl = prep(eau)
for j, i in sorted(zip(*np.nonzero(M)), key=lambda q: -H[q]):
    x, z = i / 2 - r + .25, j / 2 - r + .25; h = float((C - S)[max(0, j - 2):j + 3, max(0, i - 2):i + 3].max())
    if math.hypot(x, z + 60) > 420 or h > 38 or pe.contains(Point(x, z)): continue
    c = max(1.6, min(5.5, h * .27)); k = .72 if h > 5 else .6
    if any((x - a[0]) ** 2 + (z - a[1]) ** 2 < (k * (c + a[3])) ** 2 for a in arbres): continue
    arbres.append((round(x, 1), round(z, 1), round(h, 1), round(c, 1)))
murs = []      # the walls of the map that the laser saw standing: [height, [x, z], ...]
for q in LIEU['points']:
    if q['c'] in ('wall', 'retaining_wall') and all(-240 < a < 250 and -340 < b < 150 for a, b in q['l']):
        L = LineString(q['l']); v = [max(float(at(C, p.x + dx, p.y + dz)) for dx in (-.5, 0, .5) for dz in (-.5, 0, .5)) - float(at(lisse, p.x, p.y)) for p in (L.interpolate(k) for k in np.arange(.5, L.length, 1))]; v = [a for a in v if a < 6]
        if len(v) > 1 and .5 < np.median(v) < 5: murs.append([round(float(np.median(v)), 1)] + [list(c) for c in q['l']])
print(len(R), 'buildings', len(arbres), 'trees', len(murs), 'walls')
json.dump({'source': 'Administration du cadastre et de la topographie, LiDAR 2019', 'pas': 4, 'x': -240, 'z': -340, 'l': 124, 'h': 124, 'eau': round(niveau, 2), 'sol': grille(-240, -340, 252, 152, 4, lisse), 'loin': {'pas': 14, 'x': -476, 'z': -476, 'l': 69, 'h': 69, 'sol': grille(-476, -476, 476, 476, 14, lisse)}, 'arbres': arbres, 'murs': murs}, open(ICI + '/relief.json', 'w'), separators=(',', ':'))
json.dump({'source': 'Administration du cadastre et de la topographie, bâtiments 3D 2023, CC0', 'b': R}, open(ICI + '/batiments.json', 'w', encoding='utf8'), ensure_ascii=False, separators=(',', ':'))
p = photo[:4900 // 10 * 10, :5000 // 10 * 10].reshape(490, 10, 500, 10, 3); m = np.median(p.reshape(490, 10, 500, 30) if 0 else p.transpose(0, 2, 1, 3, 4).reshape(490, 500, 100, 3), 2); a, g, b_ = m[..., 0], m[..., 1], m[..., 2]
k = np.zeros((490, 500), np.uint8); k[:] = 2; k[(a - b_ > 22) & (a > 120)] = 1; k[(a < 125) & (g < 125)] = 3; k[(2 * g - a - b_ > 14)] = 0; k = N.median_filter(k, 3); im = Image.fromarray(k); im.putpalette([143, 179, 95, 226, 205, 160, 215, 208, 196, 150, 150, 155]); im.save(ICI + '/sol-vu.png', optimize=True)
[print(os.path.getsize(ICI + '/' + f), f) for f in ('relief.json', 'batiments.json', 'sol-vu.png')]
