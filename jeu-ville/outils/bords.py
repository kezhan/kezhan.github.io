"""The edge of the streets, smooth: villes/ID-bord.webp holds, twice a metre, the distance to the edge of the roadway (128 = the edge, +40 per metre inside), computed from the lines of the streets. monde.js draws the kerb with it, sharp from any distance.
  python3 bords.py DIR [ID …] ; DIR holds ID-l.json (W, H, rues: from sol.js lire) and ID-sol.webp, the ground painted by fabriquer.py. Also softens the other borders of the ground (grass, squares), which were drawn like stairs."""
import json, os, sys, numpy as np
from PIL import Image
from scipy import ndimage as nd
D = sys.argv[1]; ICI = os.path.dirname(os.path.abspath(__file__))
for c in sys.argv[2:] or ('paris', 'luxembourg'):
    d = json.load(open(f'{D}/{c}-l.json')); W, H = d['W'], d['H']; im = Image.open(f'{D}/{c}-sol.webp'); w, h = im.size; e = w / (2 * W); R = 3.2; m = np.full((h, w), -R, 'f4')
    for r in d['rues']:
        l = r.get('l0', r['l'])
        for a, b in zip(r['p'], r['p'][1:]):
            x0, x1 = sorted((a[0], b[0])); z0, z1 = sorted((a[1], b[1])); g = l / 2 + R; i0, i1 = max(0, int((x0 - g + W) * e)), min(w, int((x1 + g + W) * e) + 2); j0, j1 = max(0, int((z0 - g + H) * e)), min(h, int((z1 + g + H) * e) + 2)
            if i1 <= i0 or j1 <= j0: continue
            X, Z = np.meshgrid((np.arange(i0, i1) + .5) / e - W, (np.arange(j0, j1) + .5) / e - H); ux, uz = b[0] - a[0], b[1] - a[1]; n = ux * ux + uz * uz or 1; t = np.clip(((X - a[0]) * ux + (Z - a[1]) * uz) / n, 0, 1); m[j0:j1, i0:i1] = np.maximum(m[j0:j1, i0:i1], l / 2 - np.hypot(X - a[0] - ux * t, Z - a[1] - uz * t))
    A = np.asarray(im.convert('RGB')).astype('f4'); eau = nd.binary_opening((A[..., 2] - A[..., 0] > 28), iterations=2); gris = (np.abs(A[..., 0] - A[..., 1]) < 9) & (A[..., 2] >= A[..., 0] - 1) & ~eau; print(c, 'inside the lines, painted as a street', round(gris[m > .6].mean(), 3), '; outside, painted as a street', round(gris[m < -.6].mean(), 4))
    de = nd.distance_transform_edt(~eau) / e; m = np.minimum(np.clip(m, -R, R), np.where(eau.any(), np.clip(de - .6, -R, R), R)); m = nd.gaussian_filter(m, .9)      # rounds the inner corners a little
    Image.fromarray(np.clip(128 + m * 40 + .5, 0, 255).astype('uint8')).save(f'{ICI}/../villes/{c}-bord.webp', lossless=True, quality=100, method=6)
    B = np.asarray(im).astype('f4'); B = np.dstack([nd.gaussian_filter(B[..., k], .85) for k in range(B.shape[2])]); Image.fromarray(np.clip(B + .5, 0, 255).astype('uint8')).save(f'{ICI}/../villes/{c}-sol.webp', quality=80, method=6, exact=True)
    print('  ', [os.path.getsize(f'{ICI}/../villes/{c}-{k}.webp') // 1024 for k in ('sol', 'bord')], 'KB')
