#!/usr/bin/env python3
"""The ground of any city of villes.json, from the open height tiles (Terrarium, Mapzen/AWS: registry.opendata.aws/terrain-tiles). They see roofs too, so the low values around each point are kept, then smoothed.
  PYTHONPATH=/tmp/py python3 jeu-ville/outils/sol.py ID [DIR]        (half a minute) writes DIR/FILE-mnt.npy, one height every 4 m, for fabriquer.py, and DIR/loin/ID-mnt.npy, every 20 m as far as « rayon », for loin.py
Paris and Luxembourg were made before this tool (sol-paris.py, sol-lux.py): it is for the cities that came after. « plancher » in villes.json: no ground lower than this (the level of a river that the tiles see badly)."""
import io, json, math, os, sys, urllib.request, numpy as np
from concurrent.futures import ThreadPoolExecutor
from PIL import Image
from scipy import ndimage as nd
ICI = os.path.dirname(os.path.abspath(__file__)); ident = sys.argv[1]; D = sys.argv[2] if len(sys.argv) > 2 else '.'; V = json.load(open(ICI + '/villes.json', encoding='utf8'))[ident]; b = V['boite']; lon, lat = (b[0] + b[2]) / 2, (b[1] + b[3]) / 2; kx, kz = 111320 * math.cos(math.radians(lat)), 111195
def prendre(a):
    for essai in range(4):
        try: return a, np.array(Image.open(io.BytesIO(urllib.request.urlopen(f'https://elevation-tiles-prod.s3.amazonaws.com/terrarium/{a[0]}/{a[1]}/{a[2]}.png', timeout=40).read())).convert('RGB')).astype(float)
        except OSError:
            if essai == 3: raise
def releve(Z, mx, mz, pas, filtre):      # heights on a grid of « pas » metres, from -mx to mx and -mz to mz
    n = 2 ** Z; tx = lambda lo: (lo + 180) / 360 * n; ty = lambda la: (1 - math.asinh(math.tan(math.radians(la))) / math.pi) / 2 * n
    X = range(int(tx(lon - (mx + 400) / kx)), int(tx(lon + (mx + 400) / kx)) + 1); Y = range(int(ty(lat + (mz + 400) / kz)), int(ty(lat - (mz + 400) / kz)) + 1); A = np.zeros((256 * len(Y), 256 * len(X)))
    with ThreadPoolExecutor(8) as e:
        for (_, x, y), t in e.map(prendre, [(Z, x, y) for x in X for y in Y]): A[(y - Y[0]) * 256:(y - Y[0] + 1) * 256, (x - X[0]) * 256:(x - X[0] + 1) * 256] = t[..., 0] * 256 + t[..., 1] + t[..., 2] / 256 - 32768
    B, k = filtre(A); x, z = np.meshgrid(np.arange(-mx, mx, pas) + pas / 2, np.arange(-mz, mz, pas) + pas / 2) if pas == 4 else np.meshgrid(np.arange(-mx, mx + 1, pas), np.arange(-mz, mz + 1, pas)); lo, la = lon + x / kx, lat - z / kz
    c = (tx(lo) - X[0]) * 256 / k - .5; l = ((1 - np.arcsinh(np.tan(np.radians(la))) / math.pi) / 2 * n - Y[0]) * 256 / k - .5; return nd.map_coordinates(B, [l, c], order=1, mode='nearest')
W, H = V['demi']; bas = V.get('plancher', -1e9)
M = releve(15, W + 84, H + 84, 4, lambda A: (nd.gaussian_filter(np.maximum(nd.percentile_filter(A[::2, ::2], 20, 31), bas), 14), 2)); np.save(f"{D}/{V['fichier']}-mnt.npy", M); print('city', M.shape, round(float(M.min()), 1), round(float(M.max()), 1))
R = V.get('rayon', 3600); os.makedirs(D + '/loin', exist_ok=True)
L = releve(13, R, R, 20, lambda A: (np.maximum(nd.percentile_filter(A, 25, 9), bas), 1)); np.save(f'{D}/loin/{ident}-mnt.npy', L); print('far', L.shape, round(float(L.min()), 1), round(float(L.max()), 1))
