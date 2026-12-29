"""Builds the Kinneksbond campus: ../../modeles/campus.bin.gz, sol.webp (ground and roofs, flat colours), lumiere-sol.webp, lumiere-murs.webp.
    pip install bpy numpy pillow shapely mapbox_earcut        (checked with bpy 5.3)
    python3 campus.py [--garder: keeps the two big pictures of light, when no wall and no big shape moved: 40 s instead of 3 min] [--spp=48] [--rendu=picture.png --vues='x,y,z>x,y,z;…'] [--vite]
True: outlines, heights and roofs (batiments.json, the State's 3D buildings, CC0), the ground (relief.json, measured by laser), trees where the laser saw them, the drawing of the ground (plan.py, after the photos). Windows were drawn again after the photos of the walls.
Heights here: 0 is 295 m above the sea. Method: atelier.py, from the 3D village."""
import json, math, os, random, sys, time
ICI = os.path.dirname(os.path.abspath(__file__)); sys.path.insert(0, ICI)
import bpy
import numpy as np
from mathutils import Matrix, Vector, geometry
from shapely.geometry import Polygon, Point, LineString, box
from shapely.ops import unary_union
from shapely.prepared import prep
import atelier as A, jeux as J, plan as P2
from atelier import Tas, T, nuance, pi
opt = dict(a[2:].split('=', 1) if '=' in a else (a[2:], '1') for a in sys.argv[1:] if a.startswith('--')); SPP = int(opt.get('spp', 48)); VITE = 'vite' in opt
t0 = time.time(); dit = lambda *a: print('%5.0f s' % (time.time() - t0), *a, flush=True)
bpy.ops.wm.read_factory_settings(use_empty=True); R = random.Random(15); ECH = 1.6; Z0 = 295; CADRE = P2.CADRE
REL = json.load(open(os.path.join(ICI, 'relief.json'))); BAT = json.load(open(os.path.join(ICI, 'batiments.json')))['b']
G = np.array(REL['sol']) - Z0; GP, GX, GZ = REL['pas'], REL['x'], REL['z']; F_ = REL['loin']; GL = np.array(F_['sol']) - Z0


def H(x, z):
    """The ground at x, z: the same triangles as the mesh and as the page."""
    u, v = (x - GX) / GP, (z - GZ) / GP; i, j = int(max(0, min(G.shape[1] - 2, math.floor(u)))), int(max(0, min(G.shape[0] - 2, math.floor(v)))); u, v = max(0, min(1, u - i)), max(0, min(1, v - j)); a, b, c, d = G[j, i], G[j, i + 1], G[j + 1, i], G[j + 1, i + 1]
    return float(a + (b - a) * u + (c - a) * v if u + v <= 1 else d + (c - d) * (1 - u) + (b - d) * (1 - v))


def HL(x, z): u, v = (x - F_['x']) / F_['pas'], (z - F_['z']) / F_['pas']; i, j = int(max(0, min(GL.shape[1] - 2, u))), int(max(0, min(GL.shape[0] - 2, v))); u, v = u - i, v - j; return float((GL[j, i] * (1 - u) + GL[j, i + 1] * u) * (1 - v) + (GL[j + 1, i] * (1 - u) + GL[j + 1, i + 1] * u) * v)


# ---------- buildings ----------
# colours: the middle colour of each building's sunlit walls in the State's photos, windows left out, all lightened by the same 1.15 (measured on 29 December 2026: school 174 159 150, its high wing 181 187 181, early cycle 195 185 173, pre-school 199 185 174, Maison Relais 196 182 169, sports hall 189 192 182, theatre 120 120 125, its prow 135 100 98)
BRIQUE, PALE, CLAIR, ROSE, RELAIS, PAN, GRIS, ROUGE, CADREF, VERRE = '#c9b4a9', '#d0d2ca', '#e0d5c7', '#e4d5c8', '#e1d1c2', '#efebe2', '#84868d', '#94675f', '#454a54', '#5f8698'
STYLE = {'École primaire Kinneksbond': (BRIQUE, 'toit'), 'Cycle 1 Précoce Kinneksbond': (CLAIR, 'toit2'), 'Centre sportif du Kinneksbond': ('#dcdedb', 'toit'), 'École préscolaire Kinneksbond': (ROSE, 'toit'), 'Maison Relais': (RELAIS, 'toit'), 'Kinneksbond': (GRIS, 'toit2')}
# windows, wall by wall: (x, z of its first corner, length) -> rows (low, high in metres above its foot) and spans (from, to in hundredths of the wall; 'p' a white panel, 'd' a door, 'c' a canopy)
F2 = ((1.0, 2.7), (4.4, 6.1)); F3 = ((.9, 2.6), (4.6, 6.3), (8.2, 9.9))
FEN = {(-151, -40, 70): (F2, [(3, 14.5), (14.5, 18, 'p'), (18, 22.5), (22.5, 26, 'p'), (26, 37.5), (52, 65), (65, 68.5, 'p'), (68.5, 73), (73, 76, 'p'), (76, 88.5)]), (-148, -54, 50): (F3, [(14, 31), (31, 35, 'p'), (35, 42), (42, 46.5, 'p'), (46.5, 63), (63, 67, 'p'), (67, 74.5), (74.5, 78, 'p'), (78, 95)]), (-86, -58, 44): (F3, [(2.5, 21), (26, 34), (39, 58), (62, 72.5), (76, 95)]),
       (-163, -22, 34): (F2, [(5, 29), (29, 35, 'p'), (35, 46), (46, 52, 'p'), (52, 77)]), (-167, 15, 26): (F2, [(33, 52), (52, 59, 'p'), (59, 90)]), (-176, 37, 26): (F2, [(9, 21), (33, 50), (50, 60, 'p'), (60, 77), (79, 95)]), (-147, -15, 26): (F2, [(23, 50), (50, 58, 'p'), (58, 90)]), (-135, 5, 19): (F2, [(9, 52), (52, 64, 'p'), (64, 92)]), (-176, 11, 15): (((4.6, 6),), [(3, 78)]),
       (-163, -22, 35): (((.9, 6.3),), [(2, 41)]), (-135, 5, 22): (((.3, 6.4),), [(44, 55)]), (-121, -28, 22): (((.3, 6.4),), [(45, 56)]), (-191, 5, 24): (((.3, 7),), [(51, 61)]), (-187, -54, 21): (((4.4, 7),), [(44, 54)]), (-158, 19, 19): (((.4, 5.4),), [(4, 26), (27, 50), (51, 74), (75, 97)]),
       (92, 127, 27): (((3.6, 5.2),), [(12, 21), (26, 30), (48, 57), (88, 99)]), (70, 84, 21): (((2.6, 6),), [(3, 22), (76, 97)]), (77, 99, 17): (((3, 5.2),), [(20, 27), (30, 36), (39, 45), (77, 99)]), (77, 146, 16): (((3.2, 5.6),), [(9, 16), (20, 27), (30, 37)]), (94, 143, 15): (((3.2, 5.6),), [(68, 75), (78, 85), (88, 95)]), (52, 96, 14): (((3.4, 5.6),), [(13, 19), (25, 31)]),
       (-87, 111, 34): (((1.7, 2.8),), [(46, 53), (54.5, 61), (62, 77)]), (-59, 79, 29): (((.6, 3.4),), [(18, 34), (61, 91)]), (-88, 73, 26): (((.4, 3),), [(30, 39), (39, 49, 'p'), (49, 90)]), (-43, 61, 25): (((.9, 3.2),), [(8, 30), (36, 58), (64, 92)]), (-58, 41, 24): (((.5, 3.2),), [(50, 76), (80, 96)]), (-57, 114, 22): (((.3, 2.3),), [(40, 60), (83, 95)]), (-24, 89, 22): (((.6, 2.4),), [(40, 62)]), (-57, 82, 21): (((.3, 3.2),), [(2, 26), (27, 50), (51, 74), (75, 98)]), (-66, 68, 21): (((.3, 3),), [(12, 18), (54, 71), (88, 93)]), (-34, 78, 19): (((.8, 3.2),), [(8, 32), (40, 64), (72, 94)]), (-24, 89, 15): (((.8, 3.2),), [(10, 45), (55, 90)]), (-57, 114, 15): (((.5, 3.3),), [(16, 32), (32, 46, 'p'), (46, 70)]),
       (-3, 153, 34): (((1.0, 3.2),), [(6, 20), (26, 42), (47, 57), (63, 78), (84, 96)]), (-41, 146, 15): (((4.6, 5.8),), [(10, 25), (36, 51), (60, 75)]), (-43, 150, 15): (((5.0, 6),), [(7, 28), (39, 60), (60, 72)]), (-48, 131, 13): (((4.7, 5.9),), [(3, 53)]), (-41, 119, 10): (((.4, 3),), [(45, 92)]), (-30, 126, 10): (((.4, 3),), [(45, 92)]),
       (-37, 177, 34): (((1.8, 3.2),), [(12, 23), (29, 40), (46, 57), (66, 76), (85, 96)]), (-32, 196, 30): (((.6, 2.6), (4.8, 6.4)), [(7, 20), (24, 36), (43, 57), (59, 64, 'p'), (64, 77), (82, 98)]), (-65, 181, 26): (((.4, 3.2), (4.8, 6.4)), [(5, 22), (25, 42), (47, 65)]), (-9, 193, 21): (((.6, 2.6), (4.8, 6.4)), [(5, 22), (27, 47), (54, 74), (78, 95)]), (-17, 182, 21): (((.7, 1.9),), [(18, 84)]),
       (-74, 264, 31): (((10.6, 11),), [(39, 56), (74, 91)]), (4, 218, 29): (((4.4, 7),), [(69, 73), (79, 84), (90, 95)]), (-15, 243, 27): (((4.6, 7),), [(6, 17), (25, 36), (44, 56), (64, 75), (83, 94)]), (-46, 226, 26): (((2.6, 5.8),), [(4, 15), (24, 34), (42, 53), (62, 73)]), (-17, 214, 26): (((4.4, 9.4),), [(25, 58, 'p'), (58, 87)]), (-57, 249, 21): (((8, 9.6),), [(19, 66)]),
       (-72, 267, 25): (((.6, 1.7),), [(13, 24), (27, 38), (42, 52), (54, 62), (66, 76), (81, 91)]), (-65, 303, 19): (((.6, 1.7),), [(11, 24), (43, 54), (56, 66), (84, 94)]), (-47, 283, 19): (((.6, 1.7),), [(60, 80), (84, 96)])}
VUS, TOITS, OMBRES = set(), [], []; MURS, PETITS, LOIN, TOIT_M = Tas(), Tas(), Tas(), []
vb = lambda x, y, z: (x, -z, y)      # page -> Blender


def mur(q, c, nom, pied):
    q = np.array(q); d = [math.hypot(p[0] - q[0][0], p[2] - q[0][2]) for p in q]; far = q[int(np.argmax(d))]; L = max(d)
    if L < .05: return
    e = (far - q[0]) * [1, 0, 1] / L; n = sum((np.cross(q[i], q[(i + 1) % len(q)]) for i in range(len(q))), np.zeros(3)); n = n / (np.linalg.norm(n) or 1); s = [float((p - q[0]) @ e) for p in q]; s0, L = min(s), max(s) - min(s); poly = Polygon(list(zip(s, q[:, 1]))).buffer(0)
    pt = lambda a, y, k=0: vb(q[0][0] + e[0] * a + n[0] * k, y, q[0][2] + e[2] * a + n[2] * k); g = e[0] * n[2] - e[2] * n[0] > 0      # is s going right seen from outside?
    a0, y0, a1, y1 = poly.bounds; na, ny = max(1, math.ceil((a1 - a0) / 9)), max(1, math.ceil((y1 - y0) / 7))
    for i in range(na):
        for j in range(ny):
            r = poly.intersection(box(a0 + (a1 - a0) * i / na, y0 + (y1 - y0) * j / ny, a0 + (a1 - a0) * (i + 1) / na, y0 + (y1 - y0) * (j + 1) / ny))
            for k in getattr(r, 'geoms', [r]):
                if k.geom_type != 'Polygon' or k.area < .01: continue
                l = list(k.exterior.coords)[:-1]; m = [pt(*p) for p in l]; w = sum(((Vector(m[i2]).cross(Vector(m[(i2 + 1) % len(m)]))) for i2 in range(len(m))), Vector()); MURS.face(m if w.dot(Vector((n[0], -n[2], n[1]))) > 0 else m[::-1], c)
    if not nom: return
    best = min(FEN, key=lambda k: abs(k[0] - q[0][0]) + abs(k[1] - q[0][2]) + 2 * abs(k[2] - L)); 
    if abs(best[0] - q[0][0]) + abs(best[1] - q[0][2]) > 2.2 or abs(best[2] - L) > 1.1: return
    VUS.add(best); rows, spans = FEN[best]; rz = math.atan2(-e[2], e[0]); y0 = q[:, 1].min(); W = PETITS
    for lo, hi in rows:
        for sp in spans:
            a, b = s0 + sp[0] * L / 100, s0 + sp[1] * L / 100; m = (a + b) / 2; l = b - a; pan = len(sp) > 2; x, yy, _ = pt(m, 0, .03); bx = lambda c, dx, h0, lx, hh, ep, k=.0: W.boite(c, *pt(m + dx, 0, k)[:2], y0 + h0, lx, ep, hh, rz=rz)
            if pan: bx(PAN, 0, lo - .1, l, hi - lo + .2, .1); continue
            VERRES.face([pt(a, y0 + lo, .05), pt(b, y0 + lo, .05), pt(b, y0 + hi, .05), pt(a, y0 + hi, .05)][::1 if g else -1], VERRE)
            bx(CADREF, 0, lo - .07, l + .12, .07, .22); bx(CADREF, 0, hi, l + .12, .07, .16); [bx(CADREF, s * l / 2, lo, .07, hi - lo, .16) for s in (-1, 1)]; k = max(1, round(l / 1.6)); [bx(CADREF, -l / 2 + l * i / k, lo, .05, hi - lo, .12) for i in range(1, k)]
            if hi - lo > 3.4: [bx(CADREF, 0, lo + (hi - lo) * i / 4, l, .05, .12) for i in (1, 2, 3)]


VERRES = Tas(); CAMPUS = Polygon(P2.LIMITES).buffer(6)
def triangles(q, ho):
    pts = [Vector((p[0], -p[2], p[1])) for p in q]; rings = [pts] + [[Vector((p[0], -p[2], p[1])) for p in h] for h in ho]; tout = [p for r in rings for p in r]; return [[tout[i] for i in t] for t in geometry.tessellate_polygon(rings)]


for b in BAT:
    pts = [p for f in b['f'] for p in f[1]]; cx, cz = np.mean([p[0] for p in pts]), np.mean([p[2] for p in pts]); bassin = b['a'] == 2019; ici = b['n'] in STYLE or bassin or (CAMPUS.contains(Point(cx, cz)) and b['h'] < 5)
    if any((b['n'] or '') == n for n in ('HITEC Luxembourg', 'Tragelux')): b['n'] = None
    for f in b['f']:
        q = [[p[0], p[1] - Z0, p[2]] for p in f[1]]
        if not ici:      # people's homes, and what lies around: plain volumes
            c = '#eee6d9' if f[0] == 'W' else ('#a9705c', '#7d828d', '#96665a', '#8b8f98')[int(abs(cx * 7 + cz * 3)) % 4]
            for t in triangles(q, []):
                n = (t[1] - t[0]).cross(t[2] - t[0]); n.normalize() if n.length else None
                if f[0] == 'R' and n.z < 0: t = t[::-1]; n = -n
                if f[0] == 'W':
                    m = sum((Vector((p[0], -p[2], p[1])).cross(Vector((r[0], -r[2], r[1]))) for p, r in zip(q, q[1:] + q[:1])), Vector())
                    if n.dot(m) < 0: t = t[::-1]; n = -n
                LOIN.face(t, nuance(c, .62 + .42 * max(0, n.dot(A.SOLEIL)) + .1 * max(0, n.z)))
            continue
        nom = b['n'] or ''; c, ct = STYLE.get(nom, ('#8b929b', 'toit2') if bassin else (BRIQUE, 'toit'))
        if nom == 'Kinneksbond' and cx: xm, zm = np.mean([p[0] for p in q]), np.mean([p[2] for p in q]); avant = zm - 262 > .62 * (xm + 77) - 1; c = ROUGE if avant and f[0] == 'W' and max(p[1] for p in q) < 302.6 - Z0 else c; ct = 'gravier' if avant else ct
        if nom == 'École primaire Kinneksbond' and f[0] == 'W':      # the high wing's long sides, and the hall on the street, are pale grey
            L_ = max(math.hypot(p[0] - q[0][0], p[2] - q[0][2]) for p in q); c = PALE if (max(p[1] for p in q) > 312 - Z0 and L_ > 40) or (abs(q[0][0] + 163) < 1.5 and abs(q[0][2] + 22) < 1.5 and 34.4 < L_ < 36) else c
        if f[0] == 'W':
            if cz and q: pied = min(p[1] for p in q); low = min(H(p[0], p[2]) for p in q); q = [[p[0], min(p[1], low - .6) if abs(p[1] - pied) < .05 and abs(pied - (b['g'] - Z0)) < .3 else p[1], p[2]] for p in q]
            mur(q, c, nom, b['g'] - Z0)
        else:
            po = Polygon([(p[0], p[2]) for p in q], [[(p[0], p[2]) for p in h] for h in (f[2] if len(f) > 2 else [])]).buffer(0); TOITS.append((ct, max((k for k in getattr(po, 'geoms', [po])), key=lambda k: k.area))); TOIT_M.extend(triangles(q, [[[p[0], p[1] - Z0, p[2]] for p in h] for h in (f[2] if len(f) > 2 else [])]))
            for p, r in zip(q, q[1:] + q[:1]):      # a low edge all around
                d = math.dist(p, r)
                if d > .6: PETITS.boite('#bfc0be', (p[0] + r[0]) / 2, -(p[2] + r[2]) / 2, (p[1] + r[1]) / 2 - .12, d + .24, .3, .42, rz=math.atan2(-(r[2] - p[2]), r[0] - p[0]), coupe=8)
dit('buildings', len(MURS.f), 'pieces of wall', len(VERRES.f), 'panes; windows not placed:', set(FEN) - VUS)

# ---------- the ground ----------
EMPRISE = unary_union([p.buffer(.01) for _, p in TOITS]); SOL = Tas(); x0, z0, x1, z1 = CADRE
xs = [x0] + [GX + i * GP for i in range(G.shape[1]) if x0 < GX + i * GP < x1] + [x1]; zs = [z0] + [GZ + i * GP for i in range(G.shape[0]) if z0 < GZ + i * GP < z1] + [z1]
for a, b in zip(xs, xs[1:]):
    for c, d in zip(zs, zs[1:]):
        p = [Vector(vb(x, H(x, z), z)) for x, z in ((a, c), (b, c), (a, d), (b, d))]; SOL.face([p[0], p[2], p[1]], P2.C['herbe']); SOL.face([p[1], p[2], p[3]], P2.C['herbe'])
for i in range(F_['l'] - 1):
    for j in range(F_['h'] - 1):
        a, c = F_['x'] + i * 14, F_['z'] + j * 14
        if a >= x0 and a + 14 <= x1 and c >= z0 and c + 14 <= z1: continue
        y = lambda x, z: HL(x, z) - (.0 if not (x0 - 1 < x < x1 + 1 and z0 - 1 < z < z1 + 1) else .5); p = [Vector(vb(x, y(x, z), z)) for x, z in ((a, c), (a + 14, c), (a, c + 14), (a + 14, c + 14))]
        for t in ([0, 2, 1], [1, 2, 3]):
            LOIN.sens; TERRE = P2.C['champ'] if (a < -140 and c < 40) or c < -120 or (a > 0 and c < -90) else P2.C['herbe']; SOL2 = globals().setdefault('SOL2', Tas()); SOL2.face([p[k] for k in t], TERRE)

# ---------- what stands ----------
K = PETITS; DURS, MOB = [], []; en = lambda x, z, a=0, y=None: setattr(K, 'ici', T(x, -z, H(x, z) if y is None else y, math.radians(a)))
def dur(*l): DURS.extend(l)
def poser(f, x, z, a, *r, **k): en(x, z, a); f(K, *r, **k)
def mobile(nom, x, y, z, a): MOB.append([nom, round(x, 2), round(H(x, z) + y, 3), round(z, 2), round(math.radians(a), 4)])
# the winding playground
poser(J.bateau, 1.2, 114.2, 32); dur((1.2, 114.2, 1.7), (-.2, 113.3, 1.2), (2.7, 115, 1.2)); SW = [(2.9, 121.6, 15, 7.4)]; poser(J.portique, 2.9, 121.6, -15)
for s in (-1.85, 1.85): c, d = math.cos(math.radians(15)), math.sin(math.radians(15)); mobile('siege' if s < 0 else 'nid', 2.9 + s * c, 2.55, 121.6 + s * d, -15)
for s in (-3.7, 0, 3.7): c, d = math.cos(math.radians(15)), math.sin(math.radians(15)); [dur((2.9 + s * c - k * d, 121.6 + s * d + k * c, .2)) for k in (-1, 1)]
for x, z, a in ((2.6, 130.4, 0), (1.2, 134.4, -55), (5.6, 133.4, 42)): en(x, z, a); K.boite(J.BOIS, 0, 0, .28, 3.4, .32, .16, rond=.05); [K.cyl(J.BOIS_F, s * 1.2, 0, -.2, .1, .5, 7) for s in (-1, 1)]; dur((x, z, .7))
en(18, 125.6, -25); J.tour(K, 0, 0, 0, 1.7, 1.55, n=5); J.tour(K, 1.6, -1.9, 0, 1.3, 1.1, n=4, toit=.8); J.toboggan(K, -.9, .35, 1.55, 3.1, rz=-pi / 2); J.echelle(K, .2, 1.0, 1.5, rz=pi); J.filet(K, (1.0, .2, 0), (2.3, -.9, 0), 1.5); dur((18, 125.6, 1.3), (20.2, 126.6, 1.1)); TOB = [18, 125.6]
[poser(J.ressort, x, z, a, c) for x, z, a, c in ((16.6, 120.4, 20, J.ROUGE), (20.2, 120.8, -30, J.JAUNE), (16.4, 133.2, 60, J.VERT))]; dur((16.6, 120.4, .5), (20.2, 120.8, .5), (16.4, 133.2, .5))
poser(J.portique, 25.2, 137.4, 18, 3.4, 2.5, 1); mobile('nid', 25.2, 2.5, 137.4, 18); dur((23.7, 137.9, .5), (26.8, 136.9, .5)); [(en(x, z, 72), J.ruche(K), dur((x, z, .7))) for x, z in ((28.6, 118.6), (29.6, 122.4), (30.4, 125), (31, 127.4), (31.4, 129.6))]; poser(J.table, 23.4, 110.6, 12); dur((23.4, 110.6, .9)); en(12.4, 102.5); K.boite('#8d6a48', -1.6, .7, 0, .5, .5, .42, rond=.05)
# the wooded playground
en(-35.6, 20.6, 35); J.tour(K, 0, 0, 0, 1.7, 1.6); J.toboggan(K, 0, -.85, 1.6, 3.2); J.echelle(K, 0, .85, 1.6, rz=pi); J.tour(K, -2.3, .3, 0, 1.4, 1.15, n=5, toit=.8); dur((-35.6, 20.6, 1.4), (-37.4, 19.2, 1.2)); [(en(x, z), K.cyl(J.BOIS, 0, 0, -.2, .17, .2 + h, 8), dur((x, z, .2))) for x, z, h in ((-40, 22.6, .35), (-39, 23.3, .5), (-38, 23.9, .65), (-36.8, 24.3, .5))]
poser(J.pont, -26, 26.2, -28); dur((-27.8, 25.2, .5), (-24.2, 27.2, .5)); poser(J.portique, -21.6, 30.4, -55, 3.2, 2.4, 1); mobile('siege', -21.6, 2.4, 30.4, -55)
en(-16.4, 43, -78); J.tour(K, 0, 0, 0, 1.6, 1.5); J.tour(K, 2.7, 0, 0, 1.5, 1.2, n=5); J.filet(K, (.8, -.4, 0), (2, -.4, 0), 1.4); J.toboggan(K, -.8, 0, 1.5, 3, rz=-pi / 2); dur((-16.4, 43, 1.2), (-15.8, 45.7, 1.1)); poser(J.cordes, -10, 54, 10); dur((-10, 54, .6)); en(-6.8, 59.5, -40); J.pont(K, 3.6, .9); dur((-8.2, 58.3, .5), (-5.4, 60.7, .5))
en(-4.2, 77, 5); J.tour(K, 0, 0, 0, 1.7, 1.7); J.toboggan(K, 0, .85, 1.7, 3.6, rz=pi); J.echelle(K, 0, -.85, 1.7); J.filet(K, (.9, -.8, 0), (.9, .8, 0), 1.6); dur((-4.2, 77, 1.4)); poser(J.portique, -14.6, 81.6, 10, 3.6, 2.4, 1); mobile('siege', -15.4, 2.4, 81.5, 10); mobile('siege', -13.8, 2.4, 81.8, 10); poser(J.table, -34, 58, 25); poser(J.table, -39.6, 53.6, 0); dur((-34, 58, .9), (-39.6, 53.6, .9)); en(-33.4, 49.8, 25); [K.boite(J.BOIS, x, y, -.1, a, b, .34, rond=.04) for x, y, a, b in ((0, 1.2, 3.2, .16), (0, -1.2, 3.2, .16), (1.52, 0, .16, 2.4), (-1.52, 0, .16, 2.4))]; K.boite('#5f7f92', 0, 0, -.05, 3, 2.3, .22)      # a dark square with a wooden edge in the photo: what it is, nobody here knows
# the big yard
en(-111, -17.4, 62); J.tour(K, 0, 0, 0, 1.6, 1.7, n=5); J.pont(K, 0, 0) if 0 else None; J.echelle(K, 0, .9, 1.7, rz=pi); J.filet(K, (-.9, -.7, 0), (-3, -.7, 0), 2.1); J.toboggan(K, .8, 0, 1.7, 3.2, rz=pi / 2); [J.poteau(K, x, y, 2.3) for x, y in ((-3, -.7), (-3, .8))]; dur((-111, -17.4, 1.3), (-112.4, -14.8, .6))
for i, (x, z, l) in enumerate(((-146.4, -3, 1), (-147.4, -.4, 0), (-145.2, -1.6, 0), (-144.2, 0, 1))): en(x, z, 20); K.cyl(('#e8c25a', '#3c414d')[l], 0, 0, 0, .2, .34, 12)
for t in (P2.TERRAIN_S, P2.TERRAIN_N):      # goals at both ends, baskets
    a, b, c, d = t; m = lambda p, q: ((p[0] + q[0]) / 2, (p[1] + q[1]) / 2); e = [(m(a, b), m(c, d)), (m(c, d), m(a, b))] if t is P2.TERRAIN_S else [(m(a, d), m(b, c)), (m(b, c), m(a, d))]
    for p, q in e:
        L = math.dist(p, q); x, z = p[0] + (q[0] - p[0]) * 1.6 / L, p[1] + (q[1] - p[1]) * 1.6 / L; en(x, z, 90 - math.degrees(math.atan2(-(q[1] - p[1]), q[0] - p[0])) + 0 if 0 else math.degrees(math.atan2(-(q[1] - p[1]), q[0] - p[0])) + 90)
        for s in (-1.5, 1.5): K.boite('#f4f3ee', s, 0, 0, .1, .1, 2); K.tube(J.METAL, (s, .9, 0), (s, 0, 2), .03, n=4)
        K.boite('#f4f3ee', 0, 0, 1.95, 3.1, .1, .1); K.boite('#d9563c', 0, .02, .9, .02, .02, .02); dur((x, z, .4))
[(en(*p, a), J.lampe(K), dur((*p, .25))) for p, a in [(P2.cote(P2.PROMENADE, -3.2)[i], 0) for i in range(16, len(P2.PROMENADE) - 6, 26)] + [((-122, -20), 0), ((-104, 0), 0), ((-20, 113), 0), ((36.6, 122), 0), ((8, 112.4), 0), ((-84, -62), 0), ((-60, 219), 0), ((-26, 258), 0), ((-6, 248), 0)] + [(P2.cote(P2.LONG, -2)[i], 0) for i in range(12, len(P2.LONG), 28)]]
for i in range(10, len(P2.PROMENADE) - 20, 34): p = P2.cote(P2.PROMENADE, 3.0)[i]; q = P2.PROMENADE[i + 1]; r_ = P2.PROMENADE[i]; poser(J.banc, *p, math.degrees(math.atan2(-(q[1] - r_[1]), q[0] - r_[0])) + 180); dur((*p, .8))
[(poser(J.banc, *b['p'], a), dur((*b['p'], .8))) for b, a in zip([q for q in P2.LIEU['points'] if q['c'] == 'bench' and CAMPUS.contains(Point(q['p']))], (0, -40, -50, -20, 60, 0))]
for i in range(9): u = i / 9; en(-108 - 38 * u + 1.2, 1 + 46 * u - 1.4, 50); K.boite('#d6cfc0', 0, 0, -.1, 2.6, .5, .52, rond=.03); dur((-108 - 38 * u + 1.2, 1 + 46 * u - 1.4, .6)) if i % 2 == 0 else None
# the sharp concrete frames between the school and the pool, and the pointed shelter
def cadre(pts, y, l, c='#d9d2c3'):
    for a, b in zip(pts, pts[1:] + pts[:1]): d = math.dist(a, b); en((a[0] + b[0]) / 2, (a[1] + b[1]) / 2, math.degrees(math.atan2(-(b[1] - a[1]), b[0] - a[0]))); K.boite(c, 0, 0, y, d + l, l, .45, coupe=2)
    for p in pts: en(*p); K.boite(c, 0, 0, -.3, l, l, y + .3); dur((*p, .5))
cadre([(-83.4, -58), (-79.4, -65), (-70.4, -63.6), (-76, -52.6)], 2.7, .6)
# hedges: round clumps, close to each other, drawn like the bushes
PL = {k: [] for k in ('arbre', 'arbre_loin', 'rougeatre', 'buisson', 'haie', 'touffe', 'fleur')}
for l, w in P2.HAIES:
    for a, b in zip(l, l[1:]):
        d = math.dist(a, b); n = max(1, round(d / .85))
        for i in range(n): u = (i + .5) / n; h = 1.22 * R.uniform(.92, 1.08); PL['haie'].append((a[0] + (b[0] - a[0]) * u, a[1] + (b[1] - a[1]) * u, R.uniform(0, 6.28), h, (w * .5 + .32) / .6 / h))

# ---------- trees: where the laser saw them ----------
LIM = Polygon(P2.LIMITES); dedans = prep(LIM); large = prep(LIM.buffer(45)); route = unary_union([LineString(P2.AVENUE).buffer(3.6), LineString(P2.SERVICE).buffer(2.4), LineString(P2.LONG).buffer(1.4), LineString(P2.TRAVERSE).buffer(1.9), LineString(P2.PROMENADE).buffer(2.6)] + [Polygon(t) for t in (P2.TERRAIN_S, P2.TERRAIN_N, P2.COPEAUX_O, P2.COPEAUX_E)] + [EMPRISE.buffer(1.4)]); pr = prep(route); n0 = 0
for x, z, h, r in REL['arbres']:
    if pr.contains(Point(x, z)): continue
    p = Point(x, z)
    if large.contains(p) and h > 3: PL['rougeatre' if (int(x * 3 + z) % 41 == 0) else 'arbre'].append((x, z, R.uniform(0, 6.28), h * 1.05, max(.75, min(1.5, r / (h * .3))))); dedans.contains(p) and dur((x, z, .4))
    elif large.contains(p): PL['buisson'].append((x, z, R.uniform(0, 6.28), h * .62, 1)); dedans.contains(p) and dur((x, z, .7))
    elif h > 5 and math.hypot(x + 70, z - 110) < 330 and n0 < 420: n0 += 1; PL['arbre_loin'].append((x, z, R.uniform(0, 6.28), h * 1.05, max(.8, min(1.5, r / (h * .3)))))
im1, _, _ = P2.peindre(.25); px = np.asarray(im1).astype(int); vert = lambda x, z: (lambda c: c[1] > c[0] + 25 and c[1] > c[2] + 60)(px[min(px.shape[0] - 1, max(0, int((z - z0) * P2.PPM * .25))), min(px.shape[1] - 1, max(0, int((x - x0) * P2.PPM * .25)))]); emp = prep(EMPRISE.buffer(.3)); fait = {'touffe': 0, 'fleur': 0}
while min(fait['touffe'] / 1500, fait['fleur'] / 420) < 1:
    x, z = R.uniform(-215, 62), R.uniform(-70, 262); k = 'touffe' if fait['touffe'] < 1500 else 'fleur'
    if vert(x, z) and dedans.contains(Point(x, z)) and not emp.contains(Point(x, z)): PL[k].append((x, z, R.uniform(0, 6), R.uniform(.8, 1.5), 1)); fait[k] += 1
dit('trees', {k: len(v) for k, v in PL.items()}, 'small faces', len(K.f), 'far', len(LOIN.f))

# ---------- objects, and the picture of the ground ----------
SORTIE = os.path.join(ICI, '../../modeles'); os.makedirs(SORTIE, exist_ok=True); NB = opt.get('sortie', SORTIE)
peint, _, _ = P2.peindre(1.0, TOITS); peint.save(os.path.join(NB, 'sol.webp'), quality=88, method=5) if 'rendu' not in opt else None; dit('ground picture', peint.size)
O_SOL = SOL.objet('sol', False); O_SOL2 = SOL2.objet('loin', False); O_MAISONS = LOIN.objet('maisons', False); O_MURS = MURS.objet('murs', False); O_VERRES = VERRES.objet('verres', False); O_PETITS = PETITS.objet('petits')
TT = Tas(); [TT.face(t if (t[1] - t[0]).cross(t[2] - t[0]).z > 0 else t[::-1], '#9a8f70') for t in TOIT_M if (t[1] - t[0]).cross(t[2] - t[0]).length > 1e-4]; O_TOITS = TT.objet('toits', False)
MOD = {n: f().objet('m_' + n, lisse=n in ('arbre', 'arbre_moyen', 'arbre_loin', 'rougeatre', 'buisson', 'haie', 'renard')) for n, f in J.MODELES.items()}
for ob in MOD.values(): ob.hide_render = True
for k in ('arbre', 'rougeatre', 'buisson', 'haie'):
    for x, z, a, h, w in PL[k]: o = bpy.data.objects.new('i', MOD[k].data); bpy.context.scene.collection.objects.link(o); o.matrix_world = T(x, -z, H(x, z), a) @ Matrix.Diagonal((h * w, h * w, h, 1))
for n, x, y, z, a in MOB: o = bpy.data.objects.new('i', MOD[n].data); bpy.context.scene.collection.objects.link(o); o.matrix_world = T(x, -z, y, a)


def uv_plan(ob):
    me = ob.data; uv = me.uv_layers.new(name='UV'); lv = np.empty(len(me.loops), dtype=np.int64); me.loops.foreach_get('vertex_index', lv); co = np.empty(len(me.vertices) * 3); me.vertices.foreach_get('co', co); co = co.reshape(-1, 3)[lv]
    u = np.stack([(co[:, 0] - x0) / (x1 - x0), 1 - (-co[:, 1] - z0) / (z1 - z0)], 1).astype(np.float32); uv.data.foreach_set('uv', u.ravel())


uv_plan(O_SOL); uv_plan(O_TOITS); A.lumiere(spp=SPP)
def texturer(ob):      # the painted ground also sends its colours back to the walls
    m = bpy.data.materials.new('sol'); m.use_nodes = True; b = next(n for n in m.node_tree.nodes if n.type == 'BSDF_PRINCIPLED'); t = m.node_tree.nodes.new('ShaderNodeTexImage'); f = os.path.join(bpy.app.tempdir, 'sol.png'); os.path.exists(f) or peint.save(f); t.image = bpy.data.images.load(f, check_existing=True); m.node_tree.links.new(t.outputs['Color'], b.inputs['Base Color']); b.inputs['Roughness'].default_value = 1; b.inputs['Specular IOR Level'].default_value = 0; ob.data.materials[0] = m
texturer(O_SOL); texturer(O_TOITS)
if 'rendu' in opt:
    s = bpy.context.scene; c = bpy.data.cameras.new('c'); c.lens = float(opt.get('lens', 26)); c.clip_end = 2000; o = bpy.data.objects.new('c', c); s.collection.objects.link(o); s.camera = o
    for i, vue in enumerate(opt['vues'].split(';')):
        e, v = [Vector((lambda q: (q[0], -q[2], q[1] + (H(q[0], q[2]) if q[1] < 30 else 0)))([float(u) for u in w.split(',')])) for w in vue.split('>')]; o.location = e; o.rotation_euler = (v - e).to_track_quat('-Z', 'Y').to_euler()
        s.render.resolution_x, s.render.resolution_y = 1000, 640; s.view_settings.view_transform = 'Standard'; s.cycles.samples = 12; s.cycles.use_denoising = True; s.render.filepath = opt['rendu'].replace('.png', '-%d.png' % i); bpy.ops.render.render(write_still=True); dit('picture', i)
    sys.exit()

# ---------- light ----------
def coins(ob): a = np.empty(len(ob.data.loops) * 4, dtype=np.float32); ob.data.color_attributes['Col'].data.foreach_get('color', a); return a.reshape(-1, 4)[:, :3]
O_VERRES.hide_render = True; GARDER = 'garder' in opt; LX = 1024 if VITE else 2048; LY = round(LX * (z1 - z0) / (x1 - x0)); 
if not GARDER: im, lum0 = A.cuire_image(O_SOL, LX, LY); im, _ = A.cuire_image(O_TOITS, LX, LY, 2, lum0); A.image(A.plancher(im, .42), os.path.join(NB, 'lumiere-sol.webp'), ECH, .7, 80); dit('light on the ground', np.median(im))
O_MURS.data.uv_layers.new(name='UV'); A.seul(O_MURS); bpy.ops.object.mode_set(mode='EDIT'); bpy.ops.mesh.select_all(action='SELECT'); bpy.ops.uv.lightmap_pack(PREF_CONTEXT='ALL_FACES', PREF_PACK_IN_ONE=True, PREF_NEW_UVLAYER=False, PREF_BOX_DIV=24, PREF_MARGIN_DIV=.25); bpy.ops.object.mode_set(mode='OBJECT')
if not GARDER: im, _ = A.cuire_image(O_MURS, 1024, 1024, 8); A.image(A.plancher(im, .5), os.path.join(NB, 'lumiere-murs.webp'), ECH, .7); dit('light on the walls')
lum = A.cuire_coins(O_PETITS); dit('light on the small things', np.median(lum))

# ---------- write ----------
F = A.Fichier(); racine = lambda a: np.sqrt(np.clip(a, 0, 1)); F.piece('sol', O_SOL.data, racine(coins(O_SOL))); F.piece('toits', O_TOITS.data, racine(coins(O_TOITS))); F.piece('loin', O_SOL2.data, racine(coins(O_SOL2))); F.piece('maisons', O_MAISONS.data, racine(coins(O_MAISONS)))
uv = np.empty(len(O_MURS.data.loops) * 2, np.float32); O_MURS.data.uv_layers['UV'].data.foreach_get('uv', uv); F.piece('murs', O_MURS.data, racine(coins(O_MURS)), uv=uv.reshape(-1, 2)); F.piece('verres', O_VERRES.data, racine(coins(O_VERRES)), normales=True)
cp = racine(coins(O_PETITS) * A.plancher(lum, .5) / ECH); bornes = [-1e9, -130, -85, -40, 0, 1e9]
for i in range(5): F.piece('petits%d' % i, O_PETITS.data, cp, tranche=bornes[i:i + 2], vue=lum.max(1))
def ombre(ob, feuille): me = ob.data; lv = np.empty(len(me.loops), dtype=np.int64); me.loops.foreach_get('vertex_index', lv); co = np.empty(len(me.vertices) * 3); me.vertices.foreach_get('co', co); z = co.reshape(-1, 3)[lv][:, 2]; t = (z - z.min()) / max(z.max() - z.min(), 1e-6); return (.75 + .25 * np.clip(t * 1.5, 0, 1))[:, None] * (np.array([.92, .92, .8]) + np.array([.3, .2, .05]) * t[:, None] if feuille else 1)
for n, ob in MOD.items(): F.piece('m_' + n, ob.data, racine(coins(ob) * ombre(ob, n in ('arbre', 'arbre_moyen', 'arbre_loin', 'rougeatre', 'buisson', 'haie'))), normales=True)
# where one can walk: one figure for each half metre (chemin.js)
PAS = .5; bx0, bz0, bx1, bz1 = [int(v) for v in LIM.bounds]; bx0 -= 2; bz0 -= 2; W, HH = int((bx1 + 4 - bx0) / PAS), int((bz1 + 4 - bz0) / PAS); from PIL import Image, ImageDraw
im = Image.new('L', (W, HH), 0); D = ImageDraw.Draw(im); q = lambda l: [((x - bx0) / PAS, (z - bz0) / PAS) for x, z in l]; D.polygon(q(P2.LIMITES), fill=2)
for l, w in ((P2.PROMENADE, 6), (P2.LONG, 3), (P2.TRAVERSE, 4), (P2.OUEST1, 3), (P2.SERPENT, 2), (P2.VALLON, 2), (P2.PENTE, 2), (P2.BAS, 4)): D.polygon(q(LineString(l).buffer(w / 2).intersection(LIM).exterior.coords) if LineString(l).buffer(w / 2).intersection(LIM).geom_type == 'Polygon' else [(0, 0), (0, 0), (0, 0)], fill=1)
for g_ in getattr(EMPRISE.buffer(.55), 'geoms', [EMPRISE.buffer(.55)]):
    D.polygon(q(g_.exterior.coords), fill=0)
    for h in g_.interiors:
        t = Polygon(h)
        if t.area > 60: D.polygon(q(h.coords), fill=0)
for l, w in P2.HAIES: D.line(q(l), fill=0, width=max(2, round((w + .6) / PAS)))
for x, z, r in DURS: r += .3; D.ellipse([(x - r - bx0) / PAS, (z - r - bz0) / PAS, (x + r - bx0) / PAS, (z + r - bz0) / PAS], fill=0)
g = np.asarray(im).astype(np.uint8); F.t.update(echelle=ECH, cadre=CADRE, plantes={k: [round(v, 2) for a in l for v in (a[0], H(a[0], a[1]), a[1], a[2], a[3], a[3] * a[4])] for k, l in PL.items() if k != 'arbre_loin'}, mobiles=MOB); F.t['plantes']['arbre_loin'] = [round(v, 2) for a in PL['arbre_loin'] for v in (a[0], H(a[0], a[1]) if x0 < a[0] < x1 and z0 < a[1] < z1 else HL(a[0], a[1]), a[1], a[2], a[3], a[3] * a[4])]
F.t['grille'] = {'l': W, 'h': HH, 'pas': PAS, 'x': bx0, 'z': bz0, 'o': F.mets(g.copy())}; F.t['relief'] = {'l': G.shape[1], 'h': G.shape[0], 'pas': GP, 'x': GX, 'z': GZ, 'o': F.mets(np.round((G + 20) * 200).astype(np.uint16))}
# how high the roofs are, metre by metre: the camera keeps out of them
hx, hz = int(x1 - x0), int(z1 - z0); ih = Image.new('L', (hx, hz), 0); dh = ImageDraw.Draw(ih)
for b in BAT:
    for f in b['f']:
        if f[0] == 'R': dh.polygon([(p[0] - x0, p[2] - z0) for p in f[1]], fill=int(max(0, min(255, (sum(p[1] for p in f[1]) / len(f[1]) - Z0 + 10) * 5))))
F.t['toits'] = {'l': hx, 'h': hz, 'x': x0, 'z': z0, 'o': F.mets(np.asarray(ih).astype(np.uint8).copy())}
o = F.ecrire(os.path.join(NB, 'campus.bin')); dit('written', o, 'bytes'); [print('  %-14s %6d faces %6d points' % (k, v['i'] / 3, v['n'])) for k, v in F.t['pieces'].items()]; [print('  %8d' % os.path.getsize(os.path.join(NB, f)), f) for f in sorted(os.listdir(NB))]
