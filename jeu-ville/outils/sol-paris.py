"""The ground of the middle of Paris, from the open height tiles (Terrarium, Mapzen/AWS): they see roofs too, so the low values around each point are kept, then smoothed. Writes paris-mnt.npy, one value every 4 m."""
import io, json, math, urllib.request, numpy as np
from concurrent.futures import ThreadPoolExecutor
from PIL import Image
from scipy import ndimage as nd
lon, lat = json.load(open('paris.json'))['centre']; Z = 15; n = 2 ** Z; X = range(16595, 16600); Y = range(11271, 11275); A = np.zeros((256 * len(Y), 256 * len(X)))
def prendre(a): return a, np.array(Image.open(io.BytesIO(urllib.request.urlopen(f'https://elevation-tiles-prod.s3.amazonaws.com/terrarium/{Z}/{a[0]}/{a[1]}.png', timeout=40).read())).convert('RGB')).astype(float)
with ThreadPoolExecutor(8) as e:
    for (x, y), t in e.map(prendre, [(x, y) for x in X for y in Y]): A[(y - Y[0]) * 256:(y - Y[0] + 1) * 256, (x - X[0]) * 256:(x - X[0] + 1) * 256] = t[..., 0] * 256 + t[..., 1] + t[..., 2] / 256 - 32768
B = nd.gaussian_filter(np.maximum(nd.percentile_filter(A[::2, ::2], 20, 31), 32.5), 14); kx, kz = 111320 * math.cos(math.radians(lat)), 111195; x, z = np.meshgrid(np.arange(-960, 960, 4) + 2, np.arange(-720, 720, 4) + 2); lo, la = lon + x / kx, lat - z / kz
c = ((lo + 180) / 360 * n - X[0]) * 128 - .5; l = ((1 - np.arcsinh(np.tan(np.radians(la))) / math.pi) / 2 * n - Y[0]) * 128 - .5; M = nd.map_coordinates(B, [l, c], order=1); np.save('paris-mnt.npy', M); print(M.shape, M.min(), M.max())
