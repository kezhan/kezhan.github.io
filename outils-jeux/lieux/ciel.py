#!/usr/bin/env python3
"""A place of Luxembourg seen from the sky, and its true ground: the State's aerial photo (10 cm a dot, 2025) and its heights measured by laser (50 cm, 2019). Same frame as extraire.py: x = east, z = south, in metres from the middle of the place.

  pip install --target /tmp/py2 rasterio pyproj numpy pillow ; export PYTHONPATH=/tmp/py2
  python3 outils-jeux/lieux/ciel.py mamer jeu-3d-luxembourg/donnees/kinneksbond.json FOLDER [half-width, 260]

Writes FOLDER/ete.png and hiver.png (summer with leaves, winter without: together they show the ground), mnt.npy (the ground, metres above the sea) and mns.npy (what stands on it: roofs, trees), one value every 50 cm, north first.
The photos (about 600 MB a town) are fetched whole, in 8 pieces, 10 s; read bit by bit they take over 5 minutes. The heights are read straight from the 30 GB file, 2 minutes.
Use them as a model to draw from; they show people's gardens, so no photo goes on a page. A tree hides the ground, roofs lean a little. Licence: the 2025 summer photo is CC0 (its INSPIRE record); check the page of the others on data.public.lu before showing them."""
import json, os, re, sys, subprocess, urllib.request
os.environ.update(GDAL_DISABLE_READDIR_ON_OPEN='EMPTY_DIR', VSI_CACHE='TRUE', GDAL_NUM_THREADS='2')
import numpy as np, rasterio
from concurrent.futures import ThreadPoolExecutor
from rasterio.windows import from_bounds
from pyproj import Transformer
from PIL import Image

HOTE = 'https://s3.eu-central-1.amazonaws.com/download.data.public.lu/'
PHOTOS = {'ete': 'orthophoto-officielle-du-grand-duche-de-luxembourg-edition-ete-2025', 'hiver': 'orthophoto-officielle-du-grand-duche-de-luxembourg-edition-hiver-2025'}
SOLS = {'mnt': 'lidar-2019-modele-numerique-du-terrain/20200310-102030/MNT_ACT2019_50cm_flotage_20m_forest_10m_sites.tif', 'mns': 'lidar-2019-modele-numerique-de-la-surface/20200310-083030/MNS_ACT2019_50cm_sites_10m_EPSG2169.tif'}


def cle(dossier, ville):
    x = urllib.request.urlopen(HOTE + '?list-type=2&prefix=resources/' + dossier, timeout=60).read().decode(); m = re.findall(r'<Key>([^<]*rgb-' + re.escape(ville) + r'\.jp2)</Key>', x)
    if not m: sys.exit('no photo for ' + ville)
    return sorted(m)[-1]


def chercher(u, f):
    n = int(urllib.request.urlopen(urllib.request.Request(u, method='HEAD'), timeout=60).headers['Content-Length']); p = n // 8 + 1
    def bout(i): return urllib.request.urlopen(urllib.request.Request(u, headers={'Range': f'bytes={i * p}-{min(n, i * p + p) - 1}'}), timeout=300).read()
    with ThreadPoolExecutor(8) as t, open(f, 'wb') as s: [s.write(b) for b in t.map(bout, range(8))]
    assert os.path.getsize(f) == n


def main():
    ville, lieu, D = sys.argv[1:4]; R = float(sys.argv[4]) if len(sys.argv) > 4 else 260; os.makedirs(D, exist_ok=True); E, N = Transformer.from_crs(4326, 2169, always_xy=True).transform(*json.load(open(lieu, encoding='utf8'))['centre'])
    lire = lambda f, r: (lambda d: d.read(window=from_bounds(E - r, N - r, E + r, N + r, d.transform)))(rasterio.open(f))
    def photo(k): f = f'{D}/{k}.jp2'; os.path.exists(f) or chercher(HOTE + cle(PHOTOS[k], ville), f); Image.fromarray(lire(f, R)[:3].transpose(1, 2, 0)).save(f'{D}/{k}.png'); print(k, flush=True)
    def sol(k): np.save(f'{D}/{k}.npy', lire('/vsicurl/' + HOTE + 'resources/' + SOLS[k], R + 160)[0]); print(k, flush=True)
    with ThreadPoolExecutor(4) as t: [f.result() for f in [t.submit(photo, k) for k in PHOTOS] + [t.submit(sol, k) for k in SOLS]]


main()
