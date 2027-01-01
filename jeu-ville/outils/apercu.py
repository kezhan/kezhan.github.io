#!/usr/bin/env python3
"""A picture of a built city without the game: reads villes/ID.bin.gz and draws its walls, roofs and ground heights seen from the sky, at an angle.
To check shapes (a hollow arch, a vault, a dome) before looking in the game.

  python3 apercu.py ID out.png [cap_degrees [x0 z0 x1 z1 [scale]]]      cap: where the eye looks to (0 = north, 90 = east)
"""
import sys, json, gzip, struct, math
import numpy as np
from PIL import Image, ImageDraw
ident, out = sys.argv[1:3]; cap = math.radians(float(sys.argv[3]) if len(sys.argv) > 3 else 0); boite = [float(v) for v in sys.argv[4:8]] if len(sys.argv) > 7 else None; k = float(sys.argv[8]) if len(sys.argv) > 8 else 1.5
ici = __file__.rsplit('/', 1)[0] + '/../villes/'; b = gzip.open(ici + ident + '.bin.gz').read(); n = struct.unpack('<I', b[:4])[0]; T = json.loads(b[4:4 + n]); d = b[4 + n:]
W, H, nx, nz, pas = T['W'], T['H'], T['nx'], T['nz'], T['pas']; sol = np.frombuffer(d, '<u2', nx * nz, T['sol']).reshape(nz, nx) / 50
COUL = {0: (228, 214, 190), 1: (232, 222, 200), 2: (150, 190, 220), 3: (236, 232, 222), 4: (110, 120, 132), 5: (160, 170, 178), 6: (196, 192, 186), 7: (230, 234, 238), 8: (190, 220, 232), 9: (120, 130, 142), 10: (200, 196, 188)}
c, s = math.cos(cap), math.sin(cap)
def vers(x, y, z):      # the eye looks to `cap`, 40 degrees down
    u = x * c + z * s; v = -x * s + z * c; return u, v * .64 - y * .77, v * .77 + y * .64      # screen x, screen y, nearness to the eye
tris = []
for t in T['tuiles']:
    P = np.frombuffer(d, '<i2', t['n'] * 3, t['p']).reshape(-1, 3) / 20; S = np.frombuffer(d, 'u1', t['n'] * 4, t['s']).reshape(-1, 4); I = np.frombuffer(d, '<u4' if t['g'] else '<u2', t['i'], t['x']).reshape(-1, 3)
    for a, b2, c2 in I:
        p = P[[a, b2, c2]]
        if boite and not (boite[0] < p[:, 0].mean() < boite[2] and boite[1] < p[:, 2].mean() < boite[3]): continue
        nrm = np.cross(p[1] - p[0], p[2] - p[0]); L = np.linalg.norm(nrm) or 1; nrm = nrm / L; lum = .62 + .38 * abs(nrm @ np.array([.4, .8, .45])); st = S[a]
        col = tuple(int(min(255, (COUL.get(int(st[0]), (200, 200, 200))[i] * .35 + st[1 + i] * .65) * lum)) for i in range(3)); tris.append((p, col))
pas2 = max(1, int(round(2 / pas)))
for j in range(0, nz - pas2, pas2):      # the ground
    for i in range(0, nx - pas2, pas2):
        x0, z0 = -W + i * pas, -H + j * pas; x1, z1 = x0 + pas * pas2, z0 + pas * pas2
        if boite and not (boite[0] < x0 < boite[2] and boite[1] < z0 < boite[3]): continue
        q = np.array([(x0, sol[j, i], z0), (x1, sol[j, i + pas2], z0), (x1, sol[j + pas2, i + pas2], z1), (x0, sol[j + pas2, i], z1)]); g = int(150 + min(90, max(-40, (q[:, 1].mean() - sol.mean()) * 6))); tris.append((q, (g, g - 6, g - 22)))
Q = [(np.array([vers(*v) for v in p]), col) for p, col in tris]; Q.sort(key=lambda t: t[0][:, 2].mean() - 1e-3 * 0)
xs = np.concatenate([q[:, 0] for q, _ in Q]); ys = np.concatenate([q[:, 1] for q, _ in Q]); x0, y0 = xs.min(), ys.min(); im = Image.new('RGB', (int((xs.max() - x0) * k) + 2, int((ys.max() - y0) * k) + 2), (190, 214, 236)); D = ImageDraw.Draw(im)
for q, col in Q: D.polygon([((x - x0) * k, (y - y0) * k) for x, y, _ in q], fill=col)
im.save(out); print(out, im.size, len(Q), 'faces')
