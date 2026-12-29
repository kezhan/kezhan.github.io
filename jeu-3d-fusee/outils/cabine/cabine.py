#!/usr/bin/env python3
"""La vraie cabine d'Apollo 11, du musée au téléphone. Modèle : module de commande Columbia, Smithsonian, National Air and Space Museum, CC0 (outils-jeux/sources.md).
  python3 -m venv V && V/bin/pip install numpy scipy pillow DracoPy ; npm i meshoptimizer (hors du dépôt)
  MESHOPT=…/node_modules/meshoptimizer V/bin/python jeu-3d-fusee/outils/cabine/cabine.py DOSSIER     DOSSIER, hors du dépôt : les scans du musée y sont téléchargés une fois (20 Mo)
Quatre scans séparés (la coque, les sièges, le tableau de bord, les écritures) : formes et images viennent des versions à 25 000 triangles ;
la face du tableau de bord, que l'enfant regarde de près, est repeinte bien droite d'après la version fine (210 000 triangles, image de 4096 points) : on y lit les chiffres du clavier.
Ce que fait l'atelier : sépare le siège du milieu (des morceaux entiers du scan), calcule la lumière de la lampe et l'ombre des recoins sommet par sommet, avec et sans ce siège
(lumiere.c), range, écrit modeles/cabine/cabine.glb.gz et textures/cabine-*.webp. Repère : centimètres du musée, y vers la pointe, -z vers le coin navigation, +x à droite. Rien n'est inventé ni retouché, sauf la lumière."""
import sys, os, json, struct, gzip, subprocess, tempfile, urllib.request, io
import numpy as np, DracoPy
from PIL import Image
from scipy.sparse import coo_matrix
from scipy.sparse.csgraph import connected_components
ICI = os.path.dirname(os.path.abspath(__file__)); JEU = os.path.dirname(os.path.dirname(ICI)); D = sys.argv[1]
URL = 'https://smithsonian-open-access.s3-us-west-2.amazonaws.com/3d/d8c63e8a-4ebc-11ea-b77f-2e728ce88125/x3d-cm-interior-'
FORMES = {'coque': 'hull-uvs-25k-2048_draco', 'sieges': 'seats-uvs-25k-2048_draco', 'panneau': 'panel-uvs-25k-2048_draco', 'mots': 'graffiti-uvs-150k-2048-high'}
IMAGES = {'coque': (FORMES['coque'], 2048, 78), 'sieges': (FORMES['sieges'], 2048, 74), 'panneau': (FORMES['panneau'], 2048, 74), 'mots': (FORMES['mots'], 2048, 84)}
# la face du tableau de bord : sa normale (vers l'enfant), le sens du haut, son cadre en cm (x, puis le long du tableau), points par cm
FACE = {'n': np.array([0, -.9571, .2898]), 'v': np.array([0, .2898, .9571]), 'x': (-66, 66), 'h': (82, 142), 'fond': (-198, -174), 'px': 2048 / 132}
# x, y, z, force, grosseur (cm) : la lampe près de la tête de l'enfant, une au coin navigation, une dans le tunnel
LAMPES = [(0, 188, 62, 1.15, 9), (0, 196, -22, .85, 12), (0, 262, 5, .5, 12), (0, 112, 88, .35, 12)]

def scan(n):
    f = os.path.join(D, 'x3d-cm-interior-' + n + '.glb')
    if not os.path.exists(f): os.makedirs(D, exist_ok=True); urllib.request.urlretrieve(URL + n + '.glb', f)
    b = open(f, 'rb').read(); k = struct.unpack_from('<I', b, 12)[0]; j = json.loads(b[20:20 + k]); o = 28 + k
    vue = lambda i: b[o + j['bufferViews'][i].get('byteOffset', 0):][:j['bufferViews'][i]['byteLength']]; return j, vue
def forme(n):
    j, vue = scan(n); m = DracoPy.decode(vue(j['meshes'][0]['primitives'][0]['extensions']['KHR_draco_mesh_compression']['bufferView']))
    return np.asarray(m.points, np.float32), np.asarray(m.normals, np.float32), np.asarray(m.tex_coord, np.float32), np.asarray(m.faces, np.int32)
def morceaux(P, F):
    _, i = np.unique(np.round(P / .05).astype(np.int64), axis=0, return_inverse=True); G = i.ravel()[F]; n = G.max() + 1
    return connected_components(coo_matrix((np.ones(len(F) * 2), (np.r_[G[:, 0], G[:, 1]], np.r_[G[:, 1], G[:, 2]])), shape=(n, n)), False)[1][G[:, 0]]
def milieu(P, F):      # les morceaux qui tiennent tout entiers dans la largeur du siège du milieu
    L = morceaux(P, F); s = np.zeros(len(F), bool)
    for c in np.unique(L):
        t = L == c; p = P[F[t].ravel()]; a, b = p.min(0), p.max(0)
        if a[0] > -29 and b[0] < 29 and a[1] > 119 and b[1] < 191 and a[2] > -52 and b[2] < 112: s |= t
    return s
def serrer(P, N, U, F): u, i = np.unique(F.ravel(), return_inverse=True); return P[u], N[u], U[u], i.reshape(-1, 3).astype(np.int32)

def droite():      # la version fine du tableau, vue bien en face : une image, sans perspective
    j, vue = scan('panel-uvs-150k-4096-high'); P, N, U, F = forme('panel-uvs-150k-4096-high'); tex = np.asarray(Image.open(io.BytesIO(vue(j['images'][0]['bufferView']))).convert('RGB')); c = tex.shape[0]
    A = P[F]; X = (A[..., 0] - FACE['x'][0]) * FACE['px']; Y = (FACE['h'][1] - A @ FACE['v']) * FACE['px']; Z = A @ FACE['n']; W, H = [int(round((FACE[k][1] - FACE[k][0]) * FACE['px'])) for k in 'xh']; z0 = np.full((H, W), -1e9); im = np.zeros((H, W, 3), np.uint8)
    for t in np.nonzero((X.max(1) > 0) & (X.min(1) < W) & (Y.max(1) > 0) & (Y.min(1) < H) & (Z.min(1) > FACE['fond'][0] - 6) & (Z.max(1) < FACE['fond'][1] + 4))[0]:
        x, y, z = X[t], Y[t], Z[t]; x0, x1, y0, y1 = max(0, int(x.min())), min(W - 1, int(x.max()) + 1), max(0, int(y.min())), min(H - 1, int(y.max()) + 1); d = (x[1] - x[0]) * (y[2] - y[0]) - (x[2] - x[0]) * (y[1] - y[0])
        if abs(d) < 1e-9 or x1 < x0 or y1 < y0: continue
        gx, gy = np.meshgrid(np.arange(x0, x1 + 1), np.arange(y0, y1 + 1)); b = ((gx + .5 - x[0]) * (y[2] - y[0]) - (x[2] - x[0]) * (gy + .5 - y[0])) / d; g = ((x[1] - x[0]) * (gy + .5 - y[0]) - (gx + .5 - x[0]) * (y[1] - y[0])) / d; a = 1 - b - g
        p = a * z[0] + b * z[1] + g * z[2]; k = (a > -.001) & (b > -.001) & (g > -.001) & (p > z0[gy, gx]); q = a[k][:, None] * U[F[t, 0]] + b[k][:, None] * U[F[t, 1]] + g[k][:, None] * U[F[t, 2]]; q = np.clip(q * c, 0, c - 1).astype(int); z0[gy[k], gx[k]] = p[k]; im[gy[k], gx[k]] = tex[q[:, 1], q[:, 0]]
    return Image.fromarray(im)
def face(P, F):      # les triangles du tableau tournés vers l'enfant
    A = P[F]; n = np.cross(A[:, 1] - A[:, 0], A[:, 2] - A[:, 0]); n /= np.linalg.norm(n, axis=1)[:, None] + 1e-9; h, z = A @ FACE['v'], A @ FACE['n']
    return (n @ FACE['n'] > .72) & (A[..., 0].min(1) > FACE['x'][0]) & (A[..., 0].max(1) < FACE['x'][1]) & (h.min(1) > FACE['h'][0]) & (h.max(1) < FACE['h'][1]) & (z.min(1) > FACE['fond'][0]) & (z.max(1) < FACE['fond'][1])

M = {k: forme(n) for k, n in FORMES.items()}; s = milieu(M['sieges'][0], M['sieges'][3]); P, N, U, F = M.pop('sieges')
M['sieges'] = serrer(P, N, U, F[~s]); M['milieu'] = serrer(P, N, U, F[s]); P, N, U, F = M['panneau']; t = face(P, F); M['panneau'] = serrer(P, N, U, F[~t])
M['tableau'] = serrer(P, N, np.c_[(P[:, 0] - FACE['x'][0]) / (FACE['x'][1] - FACE['x'][0]), (FACE['h'][1] - P @ FACE['v']) / (FACE['h'][1] - FACE['h'][0])].astype(np.float32), F[t]); noms = list(M); print({k: (len(m[0]), len(m[3])) for k, m in M.items()})
T = tempfile.mkdtemp(); subprocess.check_call(['cc', '-O3', '-march=native', '-fopenmp', os.path.join(ICI, 'lumiere.c'), '-lm', '-o', T + '/lumiere'], stderr=subprocess.DEVNULL)
de = np.cumsum([0] + [len(M[k][0]) for k in noms]); tous = np.concatenate([M[k][3] + de[i] for i, k in enumerate(noms)]).astype(np.int32); groupe = np.concatenate([np.full(len(M[k][3]), k == 'milieu', np.int32) for k in noms])
with open(T + '/e', 'wb') as f: f.write(struct.pack('<iii', de[-1], len(tous), len(LAMPES))); f.write(np.float32(LAMPES).tobytes()); [f.write(np.concatenate([M[k][q] for k in noms]).astype(np.float32).tobytes()) for q in (0, 1)]; f.write(tous.tobytes()); f.write(groupe.tobytes())
subprocess.check_call([T + '/lumiere', T + '/e', T + '/s']); R = np.fromfile(T + '/s', np.float32).reshape(-1, 4)
print('lampe', np.percentile(R[:, 0], [5, 50, 95]).round(2), 'recoins', np.percentile(R[:, 1], [5, 50, 95]).round(2))

bas = np.concatenate([M[k][0] for k in noms]).min(0); pas = float((np.concatenate([M[k][0] for k in noms]).max(0) - bas).max() / 65535)
j = {'asset': {'version': '2.0', 'copyright': 'Smithsonian, National Air and Space Museum, CC0'}, 'extensionsUsed': ['KHR_mesh_quantization'], 'extensionsRequired': ['KHR_mesh_quantization'], 'scene': 0, 'scenes': [{'nodes': []}], 'nodes': [], 'meshes': [], 'accessors': [], 'bufferViews': [], 'buffers': []}; bin_ = b''
def poser(a, type_, compo, cible, norme=False, bornes=False):
    global bin_; a = np.ascontiguousarray(a); v = {'buffer': 0, 'byteOffset': len(bin_), 'byteLength': a.nbytes, 'target': cible}
    if cible == 34962: v['byteStride'] = a.shape[1] * a.itemsize
    j['bufferViews'].append(v); bin_ += a.tobytes() + b'\0' * (-a.nbytes % 4); c = {'bufferView': len(j['bufferViews']) - 1, 'componentType': compo, 'count': len(a), 'type': type_}
    if norme: c['normalized'] = True
    if bornes: c['min'], c['max'] = a[:, :3].min(0).tolist(), a[:, :3].max(0).tolist()
    j['accessors'].append(c); return len(j['accessors']) - 1
for i, k in enumerate(noms):
    P, N, U, F = M[k]; r = R[de[i]:de[i + 1]]; open(T + '/f', 'wb').write(F.astype(np.uint32).tobytes())
    subprocess.check_call(['node', os.path.join(ICI, 'ranger.mjs'), T + '/f', str(len(P)), T + '/g']); g = np.fromfile(T + '/g', np.uint32); F, ordre = g[:len(F) * 3], g[len(F) * 3:]; nv = int(F.max()) + 1; inv = np.zeros(nv, np.int64); v = ordre != 0xffffffff; inv[ordre[v]] = np.nonzero(v)[0]
    p = np.zeros((nv, 4), np.uint16); p[:, :3] = np.round((P[inv] - bas) / pas); l = np.round(np.clip(r[inv] / [2, 1, 2, 1], 0, 1) * 255).astype(np.uint8)
    j['meshes'].append({'name': k, 'primitives': [{'attributes': {'POSITION': poser(p, 'VEC3', 5123, 34962, False, True), 'TEXCOORD_0': poser(np.round(np.clip(U[inv], 0, 1) * 65535).astype(np.uint16), 'VEC2', 5123, 34962, True), '_LUM': poser(l, 'VEC4', 5121, 34962, True)}, 'indices': poser(F.astype(np.uint16 if nv < 65536 else np.uint32), 'SCALAR', 5123 if nv < 65536 else 5125, 34963)}]})
    j['nodes'].append({'name': k, 'mesh': i, 'translation': [round(float(x), 4) for x in bas], 'scale': [pas] * 3}); j['scenes'][0]['nodes'].append(i)
j['buffers'].append({'byteLength': len(bin_)}); t = json.dumps(j, separators=(',', ':')).encode(); t += b' ' * (-len(t) % 4)
glb = struct.pack('<4sIII4s', b'glTF', 2, 28 + len(t) + len(bin_), len(t), b'JSON') + t + struct.pack('<I4s', len(bin_), b'BIN\0') + bin_
z = gzip.compress(glb, 9, mtime=0); open(os.path.join(JEU, 'modeles/cabine/cabine.glb.gz'), 'wb').write(z); total = len(z); print('modeles/cabine/cabine.glb.gz', len(z))
for k, (n, cote, q) in IMAGES.items():
    sj, vue = scan(n); im = Image.open(io.BytesIO(vue(sj['images'][0]['bufferView']))).convert('RGB')
    if im.width != cote: im = im.resize((cote, cote), Image.LANCZOS)
    o = os.path.join(JEU, 'textures/cabine-%s.webp' % k); im.save(o, quality=q, method=6); total += os.path.getsize(o); print(o[len(JEU) + 1:], os.path.getsize(o))
o = os.path.join(JEU, 'textures/cabine-tableau.webp'); droite().save(o, quality=80, method=6); total += os.path.getsize(o); print(o[len(JEU) + 1:], os.path.getsize(o))
print('en tout', total)
