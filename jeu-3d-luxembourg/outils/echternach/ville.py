"""Builds Echternach: ../../modeles/echternach.bin.gz, and three pictures: echternach-sol.webp (the ground, flat colours), echternach-lumsol.webp, echternach-lummurs.webp (the light).
    pip install bpy numpy pillow shapely mapbox_earcut        (checked with bpy 5.3)
    python3 ville.py [--spp=48] [--vite: small pictures of light] [--rendu=picture.png --vues='x,y,z>x,y,z;…']
True: outlines, heights, roofs (batiments.json, the State's 3D buildings of 2023, CC0), the colour of each roof, the ground, the trees and the height of the garden walls (relief.json, laser 2019). The windows of the basilica, the abbey, the Denzelt, the town hall, the Orangerie and the pavilion were measured on the State's photos of each wall and drawn again.
Ours: windows, doors and colours of the houses (people's homes), the furniture of the square, the faces of the statues, the form of the Justice Cross.
Heights: 0 is 162 m above the sea. Tools: ../kinneksbond/atelier.py and jeux.py."""
import json, math, os, random, sys, time
ICI = os.path.dirname(os.path.abspath(__file__)); sys.path[:0] = [ICI]; sys.path.append(os.path.join(ICI, '../kinneksbond'))
import bpy
import numpy as np
import plan as P2      # ours, before the other plan.py of the campus
import atelier as A, jeux as J
from atelier import Tas, T, nuance, pi
from mathutils import Matrix, Vector, geometry
from shapely.geometry import Polygon, Point, LineString, box
from shapely.ops import unary_union
from shapely.prepared import prep
from shapely.strtree import STRtree
opt = dict(a[2:].split('=', 1) if '=' in a else (a[2:], '1') for a in sys.argv[1:] if a.startswith('--')); SPP = int(opt.get('spp', 48)); VITE = 'vite' in opt
t0 = time.time(); dit = lambda *a: print('%5.0f s' % (time.time() - t0), *a, flush=True)
bpy.ops.wm.read_factory_settings(use_empty=True); R = random.Random(20); ECH = 1.6; Z0 = 162; CADRE = P2.CADRE; x0, z0, x1, z1 = CADRE
REL = json.load(open(ICI + '/relief.json')); BAT = json.load(open(ICI + '/batiments.json', encoding='utf8'))['b']; NIV = REL['eau'] - Z0
G = np.array(REL['sol']) - Z0; GP, GX, GZ = REL['pas'], REL['x'], REL['z']; F_ = REL['loin']; GL = np.array(F_['sol']) - Z0; EAU = P2.EAU
lit = lambda x, z: EAU.contains(Point(x, z)) and min(1.6, .25 * EAU.exterior.distance(Point(x, z)) if EAU.geom_type == 'Polygon' else 1.6)
for j in range(G.shape[0]):
    for i in range(G.shape[1]): d = lit(GX + i * GP, GZ + j * GP); G[j, i] = min(G[j, i], NIV - d) if d else max(G[j, i], NIV + .12)
for j in range(GL.shape[0]):
    for i in range(GL.shape[1]): d = lit(F_['x'] + i * 14, F_['z'] + j * 14); GL[j, i] = min(GL[j, i], NIV - 1.5) if d else max(GL[j, i], NIV + .4)


def rentre(g, d):
    """A polygon shrunk by d: its largest part."""
    return max(getattr(g.buffer(-d), 'geoms', [g.buffer(-d)]), key=lambda p: p.area)


def H(x, z):
    """The ground at x, z: the same triangles as the mesh and as the page."""
    u, v = (x - GX) / GP, (z - GZ) / GP; i, j = int(max(0, min(G.shape[1] - 2, math.floor(u)))), int(max(0, min(G.shape[0] - 2, math.floor(v)))); u, v = max(0, min(1, u - i)), max(0, min(1, v - j)); a, b, c, d = G[j, i], G[j, i + 1], G[j + 1, i], G[j + 1, i + 1]
    return float(a + (b - a) * u + (c - a) * v if u + v <= 1 else d + (c - d) * (1 - u) + (b - d) * (1 - v))


def HL(x, z): u, v = (x - F_['x']) / 14, (z - F_['z']) / 14; i, j = int(max(0, min(GL.shape[1] - 2, u))), int(max(0, min(GL.shape[0] - 2, v))); u, v = u - i, v - j; return float((GL[j, i] * (1 - u) + GL[j, i + 1] * u) * (1 - v) + (GL[j + 1, i] * (1 - u) + GL[j + 1, i + 1] * u) * v)


# ---------- where one walks, reached from the market square ----------
from PIL import Image, ImageDraw
PAS = .5; DEPART = (-128, 86); EMP = unary_union([Polygon([(p[0], p[2]) for p in f[1]]).buffer(.05) for b in BAT for f in b['f'] if f[0] == 'R' and len(f[1]) > 2])
MURETS = [(m[0], m[1:]) for m in REL['murs']]
# ---------- buildings ----------
SCHOOL, STYLE = '#d9bd98', {'Basilique Saint-Willibrord': '#dccfb4', 'Abbaye, grande cour': '#dcbc92', 'Abbaye, aile du nord': '#e0cba8', 'Abbaye, annexe': '#e2d0b0', 'Denzelt': '#ecdfca', "Administration communale d'Echternach": '#f1ead6', 'Orangerie': '#f0e2b8', 'Pavillon': '#e6eadb', 'Saints-Pierre-et-Paul': '#dcbfa2', 'Chapelle Saint-Nicolas': '#d9c2a6', 'Trifolion': '#dfe0dc'}
MAISONS = ['#f1e6d0', '#efd9b4', '#f4efe4', '#e9c9a8', '#f0dcc6', '#e3dccb', '#f2e2a9', '#e5b9a0', '#dfe3d6', '#f0cfc0', '#d9dfe4', '#e8d7b8']
PIERRE, OCRE, BLANC, BOIS, VERRE, NOIR = '#d9c8aa', '#c3a67c', '#f3f1ea', '#7d5a3c', '#55788a', '#3b4048'
MURS, PETITS, VERRES, LOIN, TOITS = Tas(), Tas(), Tas(), Tas(), Tas(); COMPTE = {}
vb = lambda x, y, z: (x, -z, y)      # page -> Blender
# every roof, to know what hides a piece of wall
RT = []
for b in BAT:
    for f in b['f']:
        if f[0] != 'R' or len(f[1]) < 3: continue
        q = np.array(f[1]); n = sum((np.cross(q[i] - q[0], q[(i + 1) % len(q)] - q[0]) for i in range(len(q))), np.zeros(3)); L = np.linalg.norm(n)
        if L < 1e-6 or abs(n[1]) / L < .02: continue
        po = Polygon([(p[0], p[2]) for p in q]).buffer(0)
        if not po.is_empty: RT.append((po, q[0] - [0, Z0, 0], n / n[1]))
ARBRE = STRtree([r[0] for r in RT])
def cache(x, y, z):
    """Is this point inside a building?"""
    p = Point(x, z)
    for i in ARBRE.query(p):
        po, q, n = RT[i]
        if po.contains(p) and q[1] - n[0] * (x - q[0]) - n[2] * (z - q[2]) > y: return True
    return False


def contour(u, y, w, h, genre, plus=0.0):
    """The outline of an opening: u its middle, y its foot; plus: how much wider (its stone frame)."""
    a, b = u - w / 2 - plus, u + w / 2 + plus; y -= plus if genre != 'porte' else 0; H_ = h + plus * (2 if genre != 'porte' else 1)
    if genre in ('rect', 'porte'): return [(a, y), (b, y), (b, y + H_), (a, y + H_)]
    if genre == 'rose': return [(u + (w / 2 + plus) * math.cos(2 * pi * i / 20), y + w / 2 + plus * 0 + (w / 2 + plus) * math.sin(2 * pi * i / 20)) for i in range(20)]
    k = w / 2 + plus
    if genre == 'seg': m = .22 * k; return [(a, y), (b, y), (b, y + H_ - m), (u + k * .5, y + H_ - m * .25), (u, y + H_), (u - k * .5, y + H_ - m * .25), (a, y + H_ - m)]
    if genre == 'ogive': m = 1.5 * k; c = [(u + k * (1 - s), y + H_ - m + m * math.sin(s * pi / 2) ** .8) for s in (0, .25, .5, .75, 1)]; return [(a, y)] + [(b, y)] + c + [(2 * u - p, r) for p, r in c[-2::-1]]
    return [(a, y), (b, y)] + [(u + k * math.cos(pi * i / 8), y + H_ - k + k * math.sin(pi * i / 8)) for i in range(9)]


def ouvertures(nom, L, h, n, g, near, cx, cz, yb):
    """The openings of a wall, seen from outside: [middle, foot, width, height, form, (frame colour, glass or 'n' niche / 'v' dark / 'b' wood, panes across, down)], and its bands of stone [(height, thick, out)]."""
    O, B_ = [], []; rang = lambda k, e=0: [e + (L - 2 * e) * (i + .5) / k for i in range(k)]; col = lambda pas, e=0: rang(max(1, round((L - 2 * e) / pas)), e)
    if nom == 'Basilique Saint-Willibrord':
        c = L / 2; o = lambda u, y, w, h_, ge='rond', *r: O.append((u, y, w, h_, ge, (r[0] if r else PIERRE, 'v', 0, 0)))
        if n[0] < -.6 and n[2] < -.4 and L > 9.5 and h > 20:      # the great front: door, nine small arches, the rose
            o(c, 0, 2.6, 5.6, 'rond'); [o(c + (i - 4) * .98, 7.2, .62, 1.9) for i in range(9)]; o(c, 11.8, 5.4, 5.4, 'rose', '#cfbd9c'); B_ += [(6.7, .22, .16), (9.7, .22, .16)]
        elif h > 34:
            for y in (33.9, 29.4): [o(c + s * .85, y, 1.05, 2.7) for s in (-1, 1)]
            o(c, 25, .6, 1.6); o(c, 17, .6, 2.2); B_ += [(28.4, .35, .3), (37.1, .3, .28), (32.9, .16, .12)]
            [o(c + (i - 2) * .75, 6.4, .5, 3.0 - abs(i - 2) * .22) for i in range(5)] if abs(n[0]) < .7 else o(c, 0, 1.3, 2.9, 'porte')
        elif h > 29 and L < 9: [o(c + s * .95, 26.4, 1.25, 3.7) for s in (-1, 1)]; o(c, 21.6, .7, 1.5); o(c, 7, 1.3, 7.8); B_ += [(25.6, .3, .26), (h - .4, .25, .22)]
        elif L > 35 and yb > 12: [o(u + s * .62, h - 3.7, .85, 2.3) for u in col(6.9, .6) for s in (-1, 1)]; B_ += [(h - .5, .3, .25)]
        elif L > 9 and h > 24: [o(c + i * 2.7, 9.3, 1.25, 8.6 - abs(i)) for i in (-1, 0, 1)]; o(c, 22, 1, 1, 'rose')
        elif h > 14 and L > 5: o(c, 7 if yb < 5 else 1.5, 1.3, 7.6 if yb < 5 else 5) if h < 30 else 0
        elif h > 8 and L > 6: [o(u + (i - 2) * .8, 5.9, .55, 3.1 - abs(i - 2) * .2) for u in col(8) for i in range(5)]; B_ += [(5.2, .18, .12)]
        elif h > 7 and L > 2.4: o(c, 6, .95, 2)
        B_ += [(.7, .5, .12)] if yb < 3 else []; return O, B_
    if nom == 'Abbaye, grande cour':
        if h < 14: return O, B_
        f = ('#b3936e', None, 2, 3)
        for u in col(3.9): O.extend([(u, 1.5, .85, 1.1, 'rect', ('#a68c6c', 'v', 0, 0)), (u, 5.3, 1.5, 3.3, 'seg', f), (u, 10.2, 1.4, 2.8, 'seg', f), (u, 14.9, .85, .85, 'rect', ('#a68c6c', None, 2, 1))])
        return O, [(4.3, .35, .16), (9.4, .22, .12), (14.1, .32, .28), (h - .35, .35, .35), (0, 4.2, .06, '#b29f86')]
    if nom == 'Abbaye, aile du nord':
        if h > 9.5 and math.hypot(cx + 74, cz + 70) < 5: return [(L / 2, 0, 3.3, 5.4, 'rond', ('#c9ad84', 'v', 0, 0))], [(h - .3, .3, .25), (6.6, .25, .2)]
        if h < 6: return O, B_
        f = ('#c9ab80', None, 2, 2)
        for u in col(2.35, .5): O.extend([(u, 2.3, 1, 1.75, 'rect', f), (u, min(5.45, h - 2.25), 1, 1.75, 'rect', f)])
        return O, [(4.9, .2, .1), (h - .3, .3, .25), (0, 1.6, .06, '#bba888')]
    if nom == 'Abbaye, annexe':
        if h < 6: return O, B_
        for u in col(4.1, 1): O.extend([(u, 3.0, .85, 1.3, 'rect', (OCRE, None, 2, 2)), (u, 6.2, .95, 1.9, 'rect', (OCRE, None, 2, 2)), (u, 9.4, .85, 1.05, 'rect', (OCRE, None, 2, 1))])
        return O, [(h - .3, .3, .25), (0, 2, .06, '#c4ad88')]
    if nom == 'Denzelt':
        f = ('#cdb796', None, 1, 2)
        if n[0] > .6 and n[2] > .3 and L > 7:
            [O.append((u, .15, 1.6, 3.2, 'ogive', ('#d6c3a3', 'v', 0, 0))) for u in rang(4)]; [O.append((L * s + i * .85, 5.1, .62, 2.4, 'rect', f)) for s in (.24, .76) for i in (-1, 0, 1)]; [O.append((L * s + i * .85, 9.1, .62, 2.3, 'rect', f)) for s in (.24, .76) for i in (-.5, .5)]
            [O.append((u, 5.0 if i % 2 else 9.0, .75, 2.1, 'rond', ('#d9c8a8', 'n', 0, 0))) for i, u in enumerate((L * .5, L * .5))][:0]; O += [(L * .5, 5.1, .8, 2.2, 'rond', ('#d9c8a8', 'n', 0, 0)), (L * .5, 9.0, .8, 2.2, 'rond', ('#d9c8a8', 'n', 0, 0))]
        elif L > 4: [O.extend([(u, .15, 1.6, 3.2, 'ogive', ('#d6c3a3', 'v', 0, 0)), (u, 5.2, .8, 2.3, 'rect', f), (u, 9.1, .8, 2.3, 'rect', f)]) for u in rang(2)]
        return O, [(4.3, .2, .14), (8.4, .16, .12), (h - .25, .25, .22)] if L > 3 else []
    if nom == "Administration communale d'Echternach":
        if L < 6 or h < 6: return O, B_
        for i, u in enumerate(rang(max(3, round(L / 2.9)))): O += [(u, h - 6.4, 1.15, 2.1, 'rect', ('#d8c8a0', None, 2, 3)), (u, h - 3, 1.1, 1.8, 'rect', ('#d8c8a0', None, 2, 3))]
        return O, [(h - 3.7, .2, .14), (h - .25, .28, .28)]
    if nom == 'Orangerie':
        f = ('#c9a867', None, 2, 5)
        if L > 18 and n[2] > .5:
            for i, u in enumerate((3.3, 7.1, 11.1, 15.1, 19.0)): u = u / 22 * L; O += [(u, .15 if i == 2 else 1.1, 1.6, 4.1 if i == 2 else 3.2, 'seg', f), (u, 5.9, 1.05, .95, 'seg', ('#c9a867', None, 2, 1))]
            O += [(u / 22 * L, 1.15, 1.0, 2.7, 'rond', ('#d2b679', 'n', 0, 0)) for u in (5.2, 9.1, 13.2, 17.2)]
        elif L > 4: [O.extend([(u, 1.1, 1.3, 2.8, 'seg', f), (u, 5.9, 1, .95, 'seg', ('#c9a867', None, 2, 1))]) for u in col(4.2)]
        return O, [(5.25, .22, .15), (h - .25, .3, .3), (0, .8, .08, '#d2b679')]
    if nom == 'Pavillon':
        if L < 5 or h < 9: return O, [(5.6, .25, .2), (h - .3, .3, .25)]
        f = ('#f4f4ec', None, 2, 4); O += [(u, 8, 1.55, 2.7, 'rond', f) for u in rang(2 if L > 9 else 1, 1)] + ([(L / 2, 1.3, 1.7, 3, 'rond', f)])
        return O, [(5.6, .3, .22), (7.1, .16, .12), (h - .3, .3, .3)] if h < 13 or 1 else []
    if nom in ('Saints-Pierre-et-Paul', 'Chapelle Saint-Nicolas'):
        if h > 18: [O.append((L / 2 + s * .7, h - 4.4, .8, 2.4, 'rond', (PIERRE, 'v', 0, 0))) for s in (-1, 1)]; B_ += [(h - .3, .3, .22)]
        [O.append((u, 4.4, .95, 3, 'rond', (PIERRE, 'v', 0, 0))) for u in col(5)] if h > 7.6 and L > 3 else 0; return O, B_
    if nom == 'Trifolion': return ([(u, 1 + 3.4 * k, 1.5, 2.3, 'rect', ('#a8adb0', None, 1, 1)) for u in col(3.2) for k in range(int((h - 1) / 3.4))] if L > 4 and h > 4 else []), [(h - .3, .3, .2)]
    # a house: ours
    if L < 2.6 or h < 3: return O, B_
    et = max(1, round((h - .5) / 3.1)); pas = R.uniform(2.1, 2.7); us = col(pas, .35); d = R.randrange(len(us)) if near else -1; ca = R.choice([PIERRE, OCRE, '#c9b79a', '#cfc6b6', '#b98f73']); vol = R.choice([None, None, None, '#6d8a72', '#8b4a3c', '#5d7486', '#e8e2d2']); ha = (h - .5) / et
    for k in range(et):
        for i, u in enumerate(us):
            if k == 0 and i == d: O.append((u, .02, 1.05, 2.25, R.choice(['porte', 'porte', 'rond']), (ca, R.choice(['b', 'r', 'w']), 0, 0))); continue
            O.append((u, .95 + ha * k, .95, min(1.55, ha - 1.35), 'rect', (ca, None, 2, 2, vol if k else None) + (() if near else (0,))))
    return O, [(h - .22, .22, .2)] + ([(0, .75, .06, nuance(ca, .92))] if near else [])


def baie(pt, g, u, y, w, h, genre, f):
    ca, quoi, nx, ny = f[:4]; rev = lambda l: l if g else l[::-1]
    PETITS.face([pt(a, b, .045) for a, b in rev(contour(u, y, w, h, genre, .16 if quoi != 'n' else .13))], ca); COMPTE['f'] = COMPTE.get('f', 0) + 1
    c = [pt(a, b, .085) for a, b in rev(contour(u, y, w, h, genre))]
    if quoi == 'n':      # a niche and its statue
        PETITS.face(c, '#a08d72'); K = '#f0eadb'; x, zz, yy = pt(u, y, .2); PETITS.lathe(K, [(.3, 0), (.32, .12), (.2, .16), (.24, .3), (.2, h * .5), (.23, h * .66), (.09, h * .73)], x, zz, yy, 9); PETITS.boule(K, x, zz, yy + h * .8, .13, 1); return
    if quoi in ('b', 'r', 'w'):
        PETITS.face(c, {'b': BOIS, 'r': '#7c3a33', 'w': '#47685c'}[quoi]); [PETITS.face([pt(a, b, .1) for a, b in rev([(u + s - .018, y + .1), (u + s + .018, y + .1), (u + s + .018, y + h * .8), (u + s - .018, y + h * .8)])], NOIR) for s in (0,)]; return
    VERRES.face(c, '#2d3a44' if quoi == 'v' else VERRE); trait = lambda a, b, c_, d: PETITS.face([pt(p, q, .115) for p, q in rev([(a, b), (c_, b), (c_, d), (a, d)])], BLANC)
    top = y + h * (.97 if genre == 'rect' else .86)
    if genre == 'rose':      # twelve petals of stone
        for i in range(12): a = 2 * pi * i / 12; m, v = (math.cos(a), math.sin(a)), (-math.sin(a) * .07, math.cos(a) * .07); r0, r1, cy = w * .11, w * .48, y + w / 2; PETITS.face([pt(p, q, .12) for p, q in rev([(u + m[0] * r0 - v[0], cy + m[1] * r0 - v[1]), (u + m[0] * r1 - v[0], cy + m[1] * r1 - v[1]), (u + m[0] * r1 + v[0], cy + m[1] * r1 + v[1]), (u + m[0] * r0 + v[0], cy + m[1] * r0 + v[1])])], ca)
        for r_ in (.12, .3): PETITS.tore(ca, *(lambda q: (q[0], q[1], q[2]))(pt(u, y + w / 2, .13)), w * r_, .06, 16, 4, rx=pi / 2, rz=math.atan2(pt(1, 0)[1] - pt(0, 0)[1], pt(1, 0)[0] - pt(0, 0)[0]))
        return
    for i in range(1, nx): m = u - w / 2 + w * i / nx; trait(m - .035, y, m + .035, top)
    for i in range(1, ny): m = y + h * i / ny; trait(u - w / 2, m - .025, u + w / 2, m + .025)
    if nx and len(f) < 6: trait(u - w / 2, y, u + w / 2, y + .07); trait(u - w / 2, y, u - w / 2 + .06, top); trait(u + w / 2 - .06, y, u + w / 2, top)
    if len(f) > 4 and f[4]:
        for s in (-1, 1): m = u + s * (w / 2 + .33); PETITS.face([pt(p, q, .1) for p, q in rev([(m - .23, y), (m + .23, y), (m + .23, y + h), (m - .23, y + h)])], f[4])


def mur(q, c, nom, near, loin=False):
    q = np.array(q, float); d = [math.hypot(p[0] - q[0][0], p[2] - q[0][2]) for p in q]; far = q[int(np.argmax(d))]; L = max(d)
    if L < .05: return
    e = (far - q[0]) * [1, 0, 1] / L; n = sum((np.cross(q[i] - q[0], q[(i + 1) % len(q)] - q[0]) for i in range(len(q))), np.zeros(3)); n = n / (np.linalg.norm(n) or 1); s = [float((p - q[0]) @ e) for p in q]; s0, s1 = min(s), max(s); po = Polygon(list(zip(s, q[:, 1]))).buffer(0)
    g = e[0] * n[2] - e[2] * n[0] > 0; pt = lambda a, y, k=0.0: vb(q[0][0] + e[0] * a + n[0] * k, y, q[0][2] + e[2] * a + n[2] * k)
    if not (q[:, 1].max() > -90) or po.is_empty: return
    # a wall that leans on a neighbour is never seen
    a0, y0, a1, y1 = po.bounds; na, ny = max(1, math.ceil((a1 - a0) / 7)), max(1, math.ceil((y1 - y0) / 6)); cible = LOIN if loin else MURS
    for i in range(na):
        for j in range(ny):
            r = po.intersection(box(a0 + (a1 - a0) * i / na, y0 + (y1 - y0) * j / ny, a0 + (a1 - a0) * (i + 1) / na, y0 + (y1 - y0) * (j + 1) / ny))
            for k in getattr(r, 'geoms', [r]):
                if k.geom_type != 'Polygon' or k.area < .02: continue
                b = k.bounds; test = [(b[0] * (1 - u) + b[2] * u, b[1] * (1 - v) + b[3] * v) for u in (.08, .5, .92) for v in (.1, .5, .95)]
                if all(cache(q[0][0] + e[0] * a + n[0] * .35, y, q[0][2] + e[2] * a + n[2] * .35) for a, y in test): continue
                l = list(k.exterior.coords)[:-1]; m = [pt(*p) for p in l]; w = sum(((Vector(m[i2]) - Vector(m[0])).cross(Vector(m[(i2 + 1) % len(m)]) - Vector(m[0])) for i2 in range(len(m))), Vector()); nn = Vector((n[0], -n[2], n[1])); cc = c
                if loin: cc = nuance(c, .6 + .4 * max(0, nn.dot(A.SOLEIL)))
                cible.face(m if w.dot(nn) > 0 else m[::-1], cc)
    if loin: return
    sol_ = H(*(lambda p: (p[0], -p[1]))(pt((s0 + s1) / 2, 0))); base = max(y0, sol_) if y0 < sol_ + 3 else y0; h = y1 - base; L = s1 - s0; cx, cz = [(lambda p: (p[0], -p[1]))(pt((s0 + s1) / 2, 0))][0]
    O, BA = ouvertures(nom, L, h, n, g, near, cx, cz, base); gros = po.buffer(-.02)
    for o in O:
        u, y, w, ho, genre, f = o; u = s0 + u if g else s1 - u; k = box(u - w / 2, base + y + .05, u + w / 2, base + y + ho)
        if ho < .5 or not gros.contains(k): continue
        if any(cache(q[0][0] + e[0] * a + n[0] * .5, yy, q[0][2] + e[2] * a + n[2] * .5) for a in (u - w * .4, u + w * .4) for yy in (base + y + .3, base + y + ho - .1)): continue
        baie(pt, g, u, base + y, w, ho, genre, f)
    for ba in BA:      # bands and cornices, only where the wall is
        y, ep, out = base + ba[0], ba[1], ba[2]; r = po.intersection(box(s0 - 1, y, s1 + 1, y + ep))
        for k in getattr(r, 'geoms', [r]):
            if k.geom_type != 'Polygon' or k.area < .6 * ep: continue
            a, _, b, _ = k.bounds; m = max(1, round((b - a) / 6))
            for i in range(m):
                u = a + (b - a) * (i + .5) / m
                if cache(q[0][0] + e[0] * u + n[0] * .5, y, q[0][2] + e[2] * u + n[2] * .5): continue
                x, zz, yy = pt(u, y, out / 2 - .05); PETITS.boite(ba[3] if len(ba) > 3 else nuance(c, .93), x, zz, yy, (b - a) / m + (out if m == 1 else 0), out + .1, ep, rz=math.atan2(-e[2], e[0]))


def triangles(q, ho):
    rings = [[Vector((p[0], -p[2], p[1])) for p in r] for r in [q] + ho]; tout = [p for r in rings for p in r]; return [[tout[i] for i in t] for t in geometry.tessellate_polygon(rings)]


def toit(q, ho, c, loin):
    q = np.array(q, float); n = sum((np.cross(q[i] - q[0], q[(i + 1) % len(q)] - q[0]) for i in range(len(q))), np.zeros(3)); L = np.linalg.norm(n)
    if L < .02: return
    n = n / L; n = n if n[1] > 0 else -n; nv = Vector((n[0], -n[2], n[1]))
    if loin:
        for t in triangles(q, ho): LOIN.face(t if (t[1] - t[0]).cross(t[2] - t[0]).dot(nv) > 0 else t[::-1], nuance(c, .72 + .4 * max(0, nv.dot(A.SOLEIL))))
        return
    if n[1] < .2:
        for t in triangles(q, ho): TOITS.face(t if (t[1] - t[0]).cross(t[2] - t[0]).dot(nv) > 0 else t[::-1], c)
        return
    po = Polygon([(p[0], p[2]) for p in q], [[(p[0], p[2]) for p in h] for h in ho]).buffer(0); a0, b0, a1, b1 = po.bounds; pa = 5.5; Y = lambda x, z: q[0][1] - (n[0] * (x - q[0][0]) + n[2] * (z - q[0][2])) / n[1]
    na, nb = max(1, math.ceil((a1 - a0) / pa)), max(1, math.ceil((b1 - b0) / pa))
    for i in range(na):
        for j in range(nb):
            r = po.intersection(box(a0 + (a1 - a0) * i / na, b0 + (b1 - b0) * j / nb, a0 + (a1 - a0) * (i + 1) / na, b0 + (b1 - b0) * (j + 1) / nb))
            for k in getattr(r, 'geoms', [r]):
                if k.geom_type != 'Polygon' or k.area < .02: continue
                for t in triangles([(x, Y(x, z), z) for x, z in list(k.exterior.coords)[:-1]], [[(x, Y(x, z), z) for x, z in list(h.coords)[:-1]] for h in k.interiors]): TOITS.face(t if (t[1] - t[0]).cross(t[2] - t[0]).z > 0 else t[::-1], c)


PRES = prep(P2.MARCHE.buffer(38)); TRES = prep(P2.MARCHE.buffer(9)); VU = P2.MARCHE
for bi, b in enumerate(BAT):
    pts = [p for f in b['f'] for p in f[1]]; cx, cz = np.mean([p[0] for p in pts]), np.mean([p[2] for p in pts]); nom = b['n'] or ''; loin = not nom and not PRES.contains(Point(cx, cz)); near = not loin and TRES.contains(Point(cx, cz)); R.seed(bi)
    c = STYLE.get(nom) or MAISONS[(bi * 7 + int(abs(cx))) % len(MAISONS)]; k = b['c'] or [150, 155, 165]; m = sum(k) / 3; k = [m + max(-14, min(26 if v == k[0] else 12, (v - m) * 1.1)) for v in k]; f_ = 128 / max(90, m); ct = '#' + ''.join('%02x' % int(max(40, min(235, v * (.55 + .45 * f_) * .92))) for v in k)
    if nom.startswith(('Abb', 'Bas', 'Den', 'Saint', 'Chap')): ct = '#737b88'
    for f in b['f']:
        q = [[p[0], p[1] - Z0, p[2]] for p in f[1]]; ho = [[[p[0], p[1] - Z0, p[2]] for p in h] for h in (f[2] if len(f) > 2 else [])]
        if f[0] == 'W': pied = min(p[1] for p in q); bas = abs(pied - (b['g'] - Z0)) < .6; q = [[p[0], min(p[1], H(p[0], p[2]) - .8) if bas and abs(p[1] - pied) < .05 else p[1], p[2]] for p in q]; mur(q, c, nom, near, loin)
        else: toit(q, ho, ct, loin)
# the front of the pavilion: the State's model bends it in the middle, so its door and its window are laid by hand
_e, _n = np.array([.835, 0, .551]), np.array([-.551, 0, .835]); _pt = lambda a, y, k=0.0: vb(136.5 + _e[0] * a + _n[0] * (k + .17), y, -242.55 + _e[2] * a + _n[2] * (k + .17)); _s = H(136, -241)
baie(_pt, True, 0, _s, 1.9, 3.6, 'rond', ('#f4f4ec', 'b', 0, 0)); baie(_pt, True, 0, _s + 7.4, 1.6, 2.6, 'rond', ('#f4f4ec', None, 2, 4))
dit('buildings: walls', len(MURS.f), 'roofs', len(TOITS.f), 'panes', len(VERRES.f), 'small', len(PETITS.f), 'far', len(LOIN.f), COMPTE)

# ---------- the ground ----------
SOL, SOL2 = Tas(), Tas()
xs = [x0] + [GX + i * GP for i in range(G.shape[1]) if x0 < GX + i * GP < x1] + [x1]; zs = [z0] + [GZ + i * GP for i in range(G.shape[0]) if z0 < GZ + i * GP < z1] + [z1]
for a, b in zip(xs, xs[1:]):
    for c, d in zip(zs, zs[1:]): p = [Vector(vb(x, H(x, z), z)) for x, z in ((a, c), (b, c), (a, d), (b, d))]; SOL.face([p[0], p[2], p[1]], P2.C['herbe']); SOL.face([p[1], p[2], p[3]], P2.C['herbe'])
for i in range(F_['l'] - 1):
    for j in range(F_['h'] - 1):
        a, c = F_['x'] + i * 14, F_['z'] + j * 14
        if a >= x0 and a + 14 <= x1 and c >= z0 and c + 14 <= z1: continue
        y = lambda x, z: HL(x, z) - (.5 if x0 - 1 < x < x1 + 1 and z0 - 1 < z < z1 + 1 else 0); p = [Vector(vb(x, y(x, z), z)) for x, z in ((a, c), (a + 14, c), (a, c + 14), (a + 14, c + 14))]; u = math.hypot(a, c + 60)
        [SOL2.face([p[k] for k in t], P2.C['champ'] if (i * 7 // 9 + j * 5 // 8) % 3 == 0 and c < -330 else '#8aa865' if c < -330 or a > 260 else '#b9b89c') for t in ([0, 2, 1], [1, 2, 3])]
RIV = Tas(); ea = EAU.intersection(box(-470, -470, 470, 470)).simplify(.4)
for k in getattr(ea, 'geoms', [ea]):
    for i in range(24):
        for j in range(24):
            r = k.intersection(box(-480 + i * 40, -480 + j * 40, -440 + i * 40, -440 + j * 40))
            for m in getattr(r, 'geoms', [r]):
                if m.geom_type == 'Polygon' and m.area > .1: [RIV.face(t if (t[1] - t[0]).cross(t[2] - t[0]).z > 0 else t[::-1], '#5f8a86') for t in triangles([(x, NIV, z) for x, z in list(m.exterior.coords)[:-1]], [])]

# ---------- what stands ----------
K = PETITS; DURS = []; en = lambda x, z, a=0, y=None: setattr(K, 'ici', T(x, -z, H(x, z) if y is None else y, math.radians(a)))
dur = lambda *l: DURS.extend(l)
for h, l in MURETS:      # garden walls, at the height the laser saw
    for a, b in zip(l, l[1:]):
        L = math.dist(a, b); n = max(1, round(L / 3))
        for i in range(n):
            x, z = a[0] + (b[0] - a[0]) * (i + .5) / n, a[1] + (b[1] - a[1]) * (i + .5) / n
            if cache(x, H(x, z) + .5, z) or P2.TOUR.distance(Point(x, z)) < 2.6: continue      # a gate where one walks
            en(x, z, math.degrees(math.atan2(-(b[1] - a[1]), b[0] - a[0]))); K.boite('#cbb894', 0, 0, -.6, L / n + .06, .42, h + .5); K.boite('#d9ccb0', 0, 0, h - .12, L / n + .06, .56, .16)
# the garden: low box hedges round the lawns, a basin in the middle
for g in P2.PELOUSES:
    if g.area < 150 or g.area / g.convex_hull.area < .8: continue
    l = list(rentre(g, .7).simplify(.3).exterior.coords)
    for a, b in zip(l, l[1:]):
        L = math.dist(a, b)
        if L < .8: continue
        en((a[0] + b[0]) / 2, (a[1] + b[1]) / 2, math.degrees(math.atan2(-(b[1] - a[1]), b[0] - a[0]))); K.boite('#5f8f45', 0, 0, -.1, L + .3, .34, .46, rond=.07, coupe=3)
JC = max(((P2.SABLE.intersection(Point(x, z).buffer(5)).area, x, z) for x in range(-100, -78, 1) for z in range(-146, -122, 1)))[1:]; JC = (P2.JARDIN.centroid.x, P2.JARDIN.centroid.y)
en(*JC); K.lathe('#d9ccb0', [(2.6, -.2), (2.6, .45), (2.3, .5), (2.25, .3), (0.3, .28)], n=24); K.lathe('#d9ccb0', [(.35, .2), (.2, .5), (.18, 1.1), (.7, 1.25), (.75, 1.4), (.1, 1.42)], n=14); dur((*JC, 2.8))
# the market square: the Justice Cross (rebuilt in 1982; its exact form is ours), parasols, tables, trees in pots
CROIX = (-141, 73); en(*CROIX, 20); [K.boite('#d5c6a8', 0, 0, .28 * i - (.3 if i == 0 else 0), 3.4 - i * .8, 3.4 - i * .8, .28 + (.3 if i == 0 else 0)) for i in range(3)]; K.boite('#dccdb0', 0, 0, .84, .95, .95, 1.1, rond=.05); K.cyl('#dccdb0', 0, 0, 1.94, .24, 3.2, 12, .19); K.boite('#d2c19f', 0, 0, 5.1, .62, .62, .3, rond=.06); K.boite('#dccdb0', 0, 0, 5.4, .2, .2, 1.5); K.boite('#dccdb0', 0, 0, 6.2, .95, .2, .2); dur((*CROIX, 1.9))
PARASOLS = [(-156, 84.5), (-152.6, 88), (-158.4, 88.4), (-163, 77), (-159, 75.5), (-131, 76.5), (-134.5, 78), (-108, 52), (-104.5, 49.6), (-101, 47.4)]
for i, (x, z) in enumerate(PARASOLS):
    en(x, z, i * 31); K.cyl('#8a7458', 0, 0, 0, .05, 2.6, 8); K.lathe('#f3e6c6' if i % 3 else '#d9a15c', [(1.7, 2.25), (.05, 2.95)], n=8); K.cyl('#c9b28a', 0, 0, .68, .55, .06, 12); dur((x, z, .8))
    for a in (0, 2.1, 4.2): K.boite('#8a6a48', .95 * math.cos(a), .95 * math.sin(a), 0, .4, .4, .45, rz=a); K.boite('#8a6a48', 1.12 * math.cos(a), 1.12 * math.sin(a), .4, .07, .4, .5, rz=a)
en(-94.8, 46.7); K.lathe('#cfc0a2', [(1.6, -.2), (1.6, .55), (1.35, .6), (1.3, .42), (.2, .42)], n=20); K.cyl('#cfc0a2', 0, 0, .3, .22, 1.5, 10); K.boule('#cfc0a2', 0, 0, 1.9, .28, 2); dur((-94.8, 46.7, 1.8))
RONDS = [(-63.5, -46), (-64, -50.5), (-64.2, -55), (-63.6, -60), (-62.6, -64.5), (-58.5, -69), (-55, -71.4), (-51, -73.2), (-47, -74.6), (-43.4, -75.4)]      # the ten round trees of the great yard, seen from the plane
[dur((x, z, .8)) for x, z in RONDS]
MA = prep(P2.MARCHE.buffer(1))
for p in LIEU_P if (LIEU_P := [q for q in P2.LIEU['points'] if q['c'] in ('bench', 'street_lamp') and 'p' in q]) else []:
    x, z = p['p']
    if x0 < x < x1 and z0 < z < z1 and P2.VILLE.buffer(12).contains(Point(x, z)) and not cache(x, H(x, z) + .4, z):
        en(x, z, R.choice([0, 30, 70, -40])); (J.banc if p['c'] == 'bench' else J.lampe)(K); dur((x, z, .8 if p['c'] == 'bench' else .25))
for x, z in ((-150, 60), (-122, 82), (-112, 60), (-86, 24), (-62, -30), (-40, -20), (-8, -66), (-120, -170), (-75, -178)): en(x, z); J.lampe(K); dur((x, z, .25))
K.ici = Matrix.Identity(4)

# ---------- trees: where the laser saw them ----------
PL = {k: [] for k in ('arbre', 'arbre_loin', 'rougeatre', 'buisson', 'haie', 'touffe', 'fleur', 'boule')}; tout = prep(EMP.buffer(1)); voie = prep(P2.ALLEES.union(P2.COUR.buffer(-1)).union(P2.PLACE.buffer(-2)).union(P2.JARDIN)); dedans = prep(P2.MARCHE); large = prep(P2.MARCHE.buffer(40)); n0 = 0
for x, z, h, r in REL['arbres']:
    if tout.contains(Point(x, z)) or EAU.contains(Point(x, z)): continue
    p = Point(x, z)
    if voie.contains(p): continue
    if large.contains(p) and h > 3.4: PL['rougeatre' if int(x * 3 + z) % 37 == 0 else 'arbre'].append((x, z, R.uniform(0, 6.28), h * 1.02, max(.75, min(1.5, r / (h * .3))))); dur((x, z, .45))
    elif large.contains(p): PL['buisson'].append((x, z, R.uniform(0, 6.28), h * .6, 1)); dur((x, z, .7))
    elif h > 5 and n0 < 420: n0 += 1; PL['arbre_loin'].append((x, z, R.uniform(0, 6.28), h * 1.02, max(.8, min(1.5, r / (h * .3)))))
for x, z in RONDS: PL['boule'].append((x, z, R.uniform(0, 6), 3.4, 1))
im1, _, _ = P2.peindre(.25); px = np.asarray(im1).astype(int); s4 = P2.PPM * .25; vert = lambda x, z: (lambda c: c[1] > c[0] + 25 and c[1] > c[2] + 60)(px[min(px.shape[0] - 1, max(0, int((z - z0) * s4))), min(px.shape[1] - 1, max(0, int((x - x0) * s4)))])
for g in P2.PELOUSES:      # roses along the lawns
    a = rentre(g, 1.35).exterior
    for i in range(int(a.length / 1.7)): p = a.interpolate(i * 1.7); PL['fleur'].append((p.x, p.y, R.uniform(0, 6), R.uniform(1.7, 2.3), 1))
n1 = 0
while n1 < 1500:
    x, z = R.uniform(-20, 245), R.uniform(-285, 20)
    if vert(x, z) and dedans.contains(Point(x, z)): PL['touffe' if n1 % 5 else 'fleur'].append((x, z, R.uniform(0, 6), R.uniform(.8, 1.5), 1)); n1 += 1
dit('trees', {k: len(v) for k, v in PL.items()}, 'small faces', len(K.f))


def boule(): w = Tas(); w.cyl('#94765a', 0, 0, -.05, .022, .62, 7, .016); w.boule('#8fb668', 0, 0, .74, .25, 2, bosse=.08); return w
def souris():
    """The mouse who copies books (imagined, and says so): grey, big ears, a red scarf, golden paws, 0.9 m high."""
    w = Tas(); o, b, n, or_ = '#9a94a0', '#e9d9d6', '#33262a', '#e8b93a'; w.boule(o, 0, .08, .36, .27, 2, ey=1.1, ez=1.15); w.boule(b, 0, -.1, .34, .2, 2); w.boule(o, 0, -.14, .82, .24, 2); w.boule(o, 0, -.36, .76, .12, 2, ey=1.4); w.boule('#e58f96', 0, -.53, .78, .04, 1); w.tore('#c8413b', 0, -.06, .61, .19, .06, 16, 6)
    for s in (-1, 1): w.boule(o, s * .21, -.04, 1.05, .17, 2, ey=.35); w.boule('#e5a9ab', s * .21, -.085, 1.05, .115, 2, ey=.35); w.boule(n, s * .1, -.34, .87, .034, 1); w.boule(or_, s * .16, -.34, .42, .065, 1); w.tube(o, (s * .22, -.05, .5), (s * .16, -.32, .42), .055, .05, 7); w.boule(or_, s * .13, -.14, .05, .09, 1, ey=1.5, ez=.6)
    w.tube('#d99a9c', (0, .3, .2), (.12, .62, .12), .045, .035, 7); w.tube('#d99a9c', (.12, .62, .12), (.02, .95, .3), .035, .012, 7); return w
MODELES = {k: v for k, v in J.MODELES.items() if k not in ('siege', 'nid', 'renard', 'haie')}; MODELES.update(boule=boule, souris=souris); PL.pop('haie')

# ---------- objects, and the picture of the ground ----------
def plan_vu(k=2.0):
    """The town from above, for the map of the page: the ground, the trees, the roofs in light and shade."""
    im, _, _ = P2.peindre(k / P2.PPM); D = ImageDraw.Draw(im); q = lambda x, z: ((x - x0) * k, (z - z0) * k)
    for l in ('arbre', 'rougeatre', 'arbre_loin'):
        for a in PL[l]: r = a[3] * .3 * k; c = q(a[0], a[1]); D.ellipse([c[0] - r, c[1] - r, c[0] + r, c[1] + r], fill='#6f9a48'); D.ellipse([c[0] - r, c[1] - r, c[0] + r * .4, c[1] + r * .4], fill='#7fac54')
    l = []
    for b in BAT:
        for f in b['f']:
            if f[0] != 'R' or len(f[1]) < 3: continue
            p = np.array(f[1]); n = sum((np.cross(p[i] - p[0], p[(i + 1) % len(p)] - p[0]) for i in range(len(p))), np.zeros(3)); n = n / (np.linalg.norm(n) or 1); n = n if n[1] > 0 else -n; v = .72 + .36 * max(0, float(n @ [-.49, .73, .49])); l.append((p[:, 1].mean(), [q(a[0], a[2]) for a in p], tuple(int(min(255, u * v)) for u in ((132, 140, 154) if n[1] > .2 else (150, 145, 140)))))
    for _, p, c in sorted(l, key=lambda a: a[0]): D.polygon(p, fill=c)
    im.save(os.path.join(opt.get('sortie', os.path.join(ICI, '../../modeles')), 'echternach-plan.webp'), quality=80, method=6)
SORTIE = os.path.join(ICI, '../../modeles'); NB = opt.get('sortie', SORTIE); peint, _, _ = P2.peindre(6 / P2.PPM); peint.save(os.path.join(NB, 'echternach-sol.webp'), quality=86, method=5) if 'rendu' not in opt else None; plan_vu(); dit('ground picture', peint.size)
O_SOL = SOL.objet('sol', False); O_SOL2 = SOL2.objet('loin', False); O_MAISONS = LOIN.objet('maisons', False); O_MURS = MURS.objet('murs', False); O_VERRES = VERRES.objet('verres', False); O_PETITS = PETITS.objet('petits'); O_TOITS = TOITS.objet('toits', False); O_EAU = RIV.objet('eau', False)
FEUILLES = ('arbre', 'arbre_moyen', 'arbre_loin', 'rougeatre', 'buisson', 'boule'); MOD = {n: f().objet('m_' + n, lisse=n in FEUILLES + ('souris',)) for n, f in MODELES.items()}
for ob in MOD.values(): ob.hide_render = True
for k in ('arbre', 'rougeatre', 'buisson', 'boule'):
    for x, z, a, h, w in PL[k]: o = bpy.data.objects.new('i', MOD['arbre_moyen' if k == 'arbre' else k].data); bpy.context.scene.collection.objects.link(o); o.matrix_world = T(x, -z, H(x, z), a) @ Matrix.Diagonal((h * w, h * w, h, 1))


def uv_plan(ob):
    me = ob.data; uv = me.uv_layers.new(name='UV'); lv = np.empty(len(me.loops), dtype=np.int64); me.loops.foreach_get('vertex_index', lv); co = np.empty(len(me.vertices) * 3); me.vertices.foreach_get('co', co); co = co.reshape(-1, 3)[lv]
    uv.data.foreach_set('uv', np.stack([(co[:, 0] - x0) / (x1 - x0), 1 - (-co[:, 1] - z0) / (z1 - z0)], 1).astype(np.float32).ravel())


uv_plan(O_SOL); A.lumiere(spp=SPP)
m = bpy.data.materials.new('sol'); m.use_nodes = True; b = next(n for n in m.node_tree.nodes if n.type == 'BSDF_PRINCIPLED'); t = m.node_tree.nodes.new('ShaderNodeTexImage'); f = os.path.join(bpy.app.tempdir, 'sol.png'); peint.resize((peint.width // 3, peint.height // 3)).save(f); t.image = bpy.data.images.load(f); m.node_tree.links.new(t.outputs['Color'], b.inputs['Base Color']); b.inputs['Roughness'].default_value = 1; b.inputs['Specular IOR Level'].default_value = 0; O_SOL.data.materials[0] = m
if 'rendu' in opt:
    s = bpy.context.scene; c = bpy.data.cameras.new('c'); c.lens = float(opt.get('lens', 26)); c.clip_end = 3000; o = bpy.data.objects.new('c', c); s.collection.objects.link(o); s.camera = o
    for i, vue in enumerate(opt['vues'].split(';')):
        e, v = [Vector((lambda q: (q[0], -q[2], q[1] + (H(q[0], q[2]) if q[1] < 40 else 0)))([float(u) for u in w.split(',')])) for w in vue.split('>')]; o.location = e; o.rotation_euler = (v - e).to_track_quat('-Z', 'Y').to_euler()
        s.render.resolution_x, s.render.resolution_y = 1000, 640; s.view_settings.view_transform = 'Standard'; s.cycles.samples = 10; s.cycles.use_denoising = True; s.render.filepath = opt['rendu'].replace('.png', '-%d.png' % i); bpy.ops.render.render(write_still=True); dit('picture', i)
    sys.exit()

# ---------- light ----------
def coins(ob): a = np.empty(len(ob.data.loops) * 4, dtype=np.float32); ob.data.color_attributes['Col'].data.foreach_get('color', a); return a.reshape(-1, 4)[:, :3]
O_VERRES.hide_render = True; LX = 1024 if VITE else 2048; LM = 1024 if VITE else 2048
im, _ = A.cuire_image(O_SOL, LX, LX); A.image(A.plancher(im, .42), os.path.join(NB, 'echternach-lumsol.webp'), ECH, .7, 76); dit('light on the ground', np.median(im)); A.terne(O_SOL)
O_MURS.data.uv_layers.new(name='UV'); A.seul(O_MURS); bpy.ops.object.mode_set(mode='EDIT'); bpy.ops.mesh.select_all(action='SELECT'); bpy.ops.uv.lightmap_pack(PREF_CONTEXT='ALL_FACES', PREF_PACK_IN_ONE=True, PREF_NEW_UVLAYER=False, PREF_BOX_DIV=24, PREF_MARGIN_DIV=.25); bpy.ops.object.mode_set(mode='OBJECT')
O_PETITS.hide_render = True      # the frames of the windows would leave stains on the plaster
im, _ = A.cuire_image(O_MURS, LM, LM, 8); O_PETITS.hide_render = False; A.image(A.plancher(im, .5), os.path.join(NB, 'echternach-lummurs.webp'), ECH, .7, 76); dit('light on the walls')
lum = A.cuire_coins(O_PETITS); dit('light on the small things', np.median(lum)); lumT = A.cuire_coins(O_TOITS, .5); dit('light on the roofs', np.median(lumT))

# ---------- write ----------
F = A.Fichier(); racine = lambda a: np.sqrt(np.clip(a, 0, 1)); F.piece('sol', O_SOL.data, racine(coins(O_SOL) * 0 + 1)); F.piece('loin', O_SOL2.data, racine(coins(O_SOL2))); F.piece('maisons', O_MAISONS.data, racine(coins(O_MAISONS))); F.piece('eau', O_EAU.data, racine(coins(O_EAU))); F.piece('toits', O_TOITS.data, racine(coins(O_TOITS) * A.plancher(lumT, .5) / ECH), normales=True)
uv = np.empty(len(O_MURS.data.loops) * 2, np.float32); O_MURS.data.uv_layers['UV'].data.foreach_get('uv', uv); F.piece('murs', O_MURS.data, racine(coins(O_MURS)), uv=uv.reshape(-1, 2)); F.piece('verres', O_VERRES.data, racine(coins(O_VERRES)), normales=True)
cp = racine(coins(O_PETITS) * A.plancher(lum, .5) / ECH); bornes = [-1e9, -150, -110, -70, -30, 30, 1e9]
for i in range(6): F.piece('petits%d' % i, O_PETITS.data, cp, tranche=bornes[i:i + 2], vue=lum.max(1))
def ombre(ob, feuille): me = ob.data; lv = np.empty(len(me.loops), dtype=np.int64); me.loops.foreach_get('vertex_index', lv); co = np.empty(len(me.vertices) * 3); me.vertices.foreach_get('co', co); z = co.reshape(-1, 3)[lv][:, 2]; t = (z - z.min()) / max(z.max() - z.min(), 1e-6); return (.75 + .25 * np.clip(t * 1.5, 0, 1))[:, None] * (np.array([.92, .92, .8]) + np.array([.3, .2, .05]) * t[:, None] if feuille else 1)
for n, ob in MOD.items(): F.piece('m_' + n, ob.data, racine(coins(ob) * ombre(ob, n in FEUILLES)), normales=True)
W = HH = int((x1 - x0) / PAS); im = Image.new('L', (W, HH), 0); D = ImageDraw.Draw(im); q = lambda l: [((x - x0) / PAS, (z - z0) / PAS) for x, z in l]
def aplat(g, v):
    for p in getattr(g, 'geoms', [g]):
        if p.geom_type != 'Polygon' or p.is_empty: continue
        if p.interiors: m = Image.new('L', im.size, 0); d = ImageDraw.Draw(m); d.polygon(q(p.exterior.coords), fill=255); [d.polygon(q(h.coords), fill=0) for h in p.interiors]; im.paste(v, mask=m)
        else: D.polygon(q(p.exterior.coords), fill=v)
aplat(P2.MARCHE, 1); aplat(P2.MARCHE.intersection(P2.PARC.union(unary_union(P2.PELOUSES))), 2); aplat(P2.MARCHE.intersection(P2.ALLEES), 1); aplat(unary_union([l for l in P2.rue('secondary', 'primary', 'residential')]).buffer(2.6).intersection(P2.MARCHE).difference(P2.PLACE), 3); aplat(EMP.buffer(.5), 0)
PIEDS = LineString; [D.line(q(l), fill=0, width=3) for _, l in MURETS]; ch = P2.TOUR.buffer(1.6).difference(EMP.buffer(.5)); aplat(ch, 1)
for x, z, r in DURS: r += .3; D.ellipse([(x - r - x0) / PAS, (z - r - z0) / PAS, (x + r - x0) / PAS, (z + r - z0) / PAS], fill=0)
for g in P2.PELOUSES:
    if g.area < 150 or g.area / g.convex_hull.area < .8: continue
    D.line(q(rentre(g, .7).exterior.coords), fill=0, width=1); aplat(g.buffer(-.7), 0)
from scipy import ndimage as N
g = np.asarray(im).astype(np.uint8).copy(); lab, _ = N.label(g > 0); d = lab[int((DEPART[1] - z0) / PAS), int((DEPART[0] - x0) / PAS)]; assert d, 'the start is not on the ground'; g[lab != d] = 0; dit('one can walk on', round(float((g > 0).sum()) * PAS * PAS), 'm2'); Image.fromarray(g * 80).save(os.path.join(bpy.app.tempdir, 'marche.png')); 'marche' in opt and Image.fromarray(g * 80).save(opt['marche'])
F.t.update(echelle=ECH, cadre=CADRE, eau=round(NIV, 2), jardin=[round(v, 1) for v in JC], croix=CROIX, plantes={k: [round(v, 2) for a in l for v in (a[0], H(a[0], a[1]) if x0 < a[0] < x1 and z0 < a[1] < z1 else HL(a[0], a[1]), a[1], a[2], a[3], a[3] * a[4])] for k, l in PL.items()})
F.t['grille'] = {'l': W, 'h': HH, 'pas': PAS, 'x': x0, 'z': z0, 'o': F.mets(g)}; F.t['relief'] = {'l': G.shape[1], 'h': G.shape[0], 'pas': GP, 'x': GX, 'z': GZ, 'o': F.mets(np.round((G + 20) * 200).astype(np.uint16))}
hx, hz = int(x1 - x0), int(z1 - z0); ih = Image.new('L', (hx, hz), 0); dh = ImageDraw.Draw(ih); L_ = []
for b in BAT: L_ += [(sum(p[1] for p in f[1]) / len(f[1]) - Z0, f[1]) for f in b['f'] if f[0] == 'R']
for y, l in sorted(L_, key=lambda a: a[0]): dh.polygon([(p[0] - x0, p[2] - z0) for p in l], fill=int(max(1, min(255, (y + 10) * 4))))
F.t['toits'] = {'l': hx, 'h': hz, 'x': x0, 'z': z0, 'o': F.mets(np.asarray(ih).astype(np.uint8).copy())}
o = F.ecrire(os.path.join(NB, 'echternach.bin')); dit('written', o, 'bytes'); [print('  %-14s %6d faces %6d points' % (k, v['i'] / 3, v['n'])) for k, v in F.t['pieces'].items()]; [print('  %8d' % os.path.getsize(os.path.join(NB, f)), f) for f in sorted(os.listdir(NB)) if f.startswith('echt')]
