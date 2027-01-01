#!/usr/bin/env python3
"""The ground of any city, from the open height tiles (Terrarium, Mapzen/AWS, 30 m at best): ID-mnt.npy, one value every 4 m, for fabriquer.py.
  PYTHONPATH=/tmp/py python3 jeu-ville/outils/sol-ville.py pekin 704 924 moat,lake 2.6 plat        in the folder that holds pekin.json (extraire.py) ; half-sizes in metres, as "mnt" in villes.json
The tiles see roofs and trees: the low values around each point are kept, then smoothed. In a flat city the water is level with its banks in these tiles:
the classes named are dug by the depth given, and the level of the water is printed (the "niveau" of villes.json).
"dedans": the water is dug only 8 m and more from its banks, so that a quay stays level to its very edge (Shanghai: the promenades along the river were seen under the water).
"plat": a city on a plain, where the tiles only see the roofs (Beijing: 45 to 52 m in the tiles, one metre of true slope): one height everywhere. A depth chosen by us is a landscape, never a fact to tell."""
import io, sys, json, math, urllib.request, numpy as np
from concurrent.futures import ThreadPoolExecutor
from PIL import Image, ImageDraw
from scipy import ndimage as nd
ident, MW, MH = sys.argv[1], int(sys.argv[2]), int(sys.argv[3]); creuse = sys.argv[4].split(',') if len(sys.argv) > 4 else []; fond = float(sys.argv[5]) if len(sys.argv) > 5 else 2.5; plat = 'plat' in sys.argv[6:]
D = json.load(open(ident + '.json', encoding='utf8')); lon, lat = D['centre']; Z = 15; n = 2 ** Z; kx, kz = 111320 * math.cos(math.radians(lat)), 111195
tx = lambda lo: (lo + 180) / 360 * n; ty = lambda la: (1 - math.asinh(math.tan(math.radians(la))) / math.pi) / 2 * n
X = range(int(tx(lon - (MW + 200) / kx)), int(tx(lon + (MW + 200) / kx)) + 1); Y = range(int(ty(lat + (MH + 200) / kz)), int(ty(lat - (MH + 200) / kz)) + 1); A = np.zeros((256 * len(Y), 256 * len(X)))
def prendre(a): return a, np.array(Image.open(io.BytesIO(urllib.request.urlopen(f'https://elevation-tiles-prod.s3.amazonaws.com/terrarium/{Z}/{a[0]}/{a[1]}.png', timeout=40).read())).convert('RGB')).astype(float)
with ThreadPoolExecutor(8) as e:
    for (x, y), t in e.map(prendre, [(x, y) for x in X for y in Y]): A[(y - Y[0]) * 256:(y - Y[0] + 1) * 256, (x - X[0]) * 256:(x - X[0] + 1) * 256] = t[..., 0] * 256 + t[..., 1] + t[..., 2] / 256 - 32768
B = nd.gaussian_filter(nd.percentile_filter(A[::2, ::2], 20, 31), 14); x, z = np.meshgrid(np.arange(-MW, MW, 4) + 2, np.arange(-MH, MH, 4) + 2); lo, la = lon + x / kx, lat - z / kz
c = ((lo + 180) / 360 * n - X[0]) * 128 - .5; l = ((1 - np.arcsinh(np.tan(np.radians(la))) / math.pi) / 2 * n - Y[0]) * 128 - .5; M = nd.map_coordinates(B, [l, c], order=1)
if plat: print('flat: the tiles said', round(float(M.min()), 1), 'to', round(float(M.max()), 1), 'm ; kept', round(float(np.median(M)), 1)); M = np.full_like(M, float(np.median(M)))
if creuse:
    im = Image.new('L', (M.shape[1] * 2, M.shape[0] * 2), 0); d = ImageDraw.Draw(im); pt = lambda p: ((p[0] + MW) / 2, (p[1] + MH) / 2)
    for e in D['eau']:
        if e.get('c') in creuse and len(e['p']) > 2: d.polygon([pt(p) for p in e['p']], fill=255); [d.polygon([pt(p) for p in t], fill=0) for t in e.get('trous', [])]
    E = np.asarray(im.resize((M.shape[1], M.shape[0]), Image.BOX)).astype(float) / 255; bord = nd.binary_dilation(E > .5, iterations=3) & ~(E > .5); E = nd.binary_erosion(E > .99, iterations=2).astype(float) if 'dedans' in sys.argv[6:] else E; rive = float(np.median(M[bord])) if bord.any() else float(np.median(M))
    M = np.where(E > 0, np.minimum(M, rive) - fond * np.minimum(1, E * 1.5), M); print('water level (niveau):', round(rive - 1.1, 1))
np.save(ident + '-mnt.npy', M); print(M.shape, round(float(M.min()), 1), round(float(M.max()), 1))
