"""The four small sets of the bread story: the mill cut open, the bakehouse, the shop, the table of the yellow house.
Each is a model seen from the front (south), its light baked in the corners; what moves is written apart (av_…).
Usage: python ateliers.py [--spp=48] [--rendu=out.png]   ->  ../modeles/ateliers.bin.gz"""
import math, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import bpy, numpy as np
import atelier as A
from atelier import Tas, T, nuance, pi
from batiments import BOIS, BOIS_F, PIERRE, BLANC, NOIR, ROUGE, JAUNE, BLEU, VERT, ORANGE, VERRE, VERRE_C, pain, sac

ICI = os.path.dirname(os.path.abspath(__file__)); opt = dict(a[2:].split('=', 1) if '=' in a else (a[2:], '1') for a in sys.argv[1:]); ECH = 1.6
bpy.ops.wm.read_factory_settings(use_empty=True)
CROUTE, MIE, FARINE = '#d0893c', '#f7e3b4', '#fbf5e6'


def sol(P, x0, x1, y0, y1, c, n, z=0, ep=.25, sens='y'):
    """A floor of boards or of tiles."""
    P.boite(nuance(c, .72), (x0 + x1) / 2, (y0 + y1) / 2, z - ep, x1 - x0, y1 - y0, ep - .04, coupe=1.2); w = (x1 - x0) / n
    for i in range(n): P.boite(nuance(c, 1 + .07 * math.sin(i * 2.3)), x0 + w * (i + .5), (y0 + y1) / 2, z - .04, w - .015, y1 - y0, .04, coupe=.8)


def mur(P, x0, x1, y, h, c, z=0, bas=None, trous=(), ep=.2):
    """A back wall, cut into tiles so that the shade is soft; trous: windows [x0, x1, z0, z1]."""
    X = sorted({x0, x1, *[t[k] for t in trous for k in (0, 1)]}); Z = sorted({z, z + h, *[t[k] for t in trous for k in (2, 3)]})
    for a, b in zip(X, X[1:]):
        for u, v in zip(Z, Z[1:]):
            if any(t[0] <= (a + b) / 2 <= t[1] and t[2] <= (u + v) / 2 <= t[3] for t in trous): continue
            P.boite(c, (a + b) / 2, y + ep / 2, u, b - a, ep, v - u, coupe=.45)
    if bas: P.boite(bas, (x0 + x1) / 2, y - .03, z, x1 - x0, .06, .16, coupe=.8)
    P.boite(nuance(c, .8), (x0 + x1) / 2, y + ep / 2, z + h, x1 - x0 + .06, ep + .06, .08, rond=.02, coupe=.8)


def cote(P, x, y0, y1, h, c, ep=.2):
    P.boite(c, x, (y0 + y1) / 2, 0, ep, y1 - y0, h, coupe=.45); P.boite(nuance(c, .8), x, (y0 + y1) / 2, h, ep + .06, y1 - y0 + .06, .08, rond=.02, coupe=.8)


def baie(P, x, z, w, h, y, rideau=None):
    """A real window: sky behind, a frame, a sill."""
    P.boite('#bfe6f7', x, y + .3, z, w + .3, .04, h + .3); P.boule('#8fce62', x - w * .2, y + .26, z - .05, .42, 2, ey=.1); P.boule('#7fbf57', x + w * .3, y + .26, z - .1, .36, 2, ey=.1)
    for a, b, lx, lz in ((0, -.05, w + .2, .1), (0, h - .05, w + .2, .1), (-w / 2, 0, .1, h), (w / 2, 0, .1, h), (0, 0, .06, h)): P.boite(BLANC, x + a, y, z + b, lx, .14, lz)
    P.boite(BOIS, x, y - .12, z - .14, w + .4, .3, .08, rond=.02)
    if rideau:
        P.tube(BOIS_F, (x - w / 2 - .25, y - .1, z + h + .14), (x + w / 2 + .25, y - .1, z + h + .14), .03)
        for s in (-1, 1):
            for i in range(4): P.boite(nuance(rideau, 1 + .1 * (i % 2)), x + s * (w / 2 + .12 - i * .09), y - .1 - .03 * (i % 2), z + .05, .1, .06, h + .06, rond=.02)


def miche(w, x=0, y=0, z=0, r=.3, c=CROUTE):
    w.boule(c, x, y, z + r * .52, r, 3, ez=.62)
    for k in (-1, 0, 1): w.boite('#f3d3a0', x + k * r * .42, y, z + r * (1.12 if k == 0 else 1.0), r * .07, r * (1.1 if k == 0 else .8), r * .06, rz=.25)


def baguette(w, x, y, z, rz=0, L=.85):
    n = 9; o = w.ici; w.ici = o @ T(x, y, z + .06, rz, ry=pi / 2)
    w.lathe(CROUTE, [(.02 if i in (0, n) else .075 * (1 - (abs(i / n * 2 - 1)) ** 4) ** .5 + .005, L * (i / n - .5)) for i in range(n + 1)], n=9); w.ici = o @ T(x, y, z, rz)
    for k in range(4): w.boite('#f0cd96', (k - 1.5) * L * .2, 0, .125, .13, .02, .012, rz=.6)
    w.ici = o


# ---------- the mill, cut open ----------
def moulin():
    P = Tas(); M = {}
    # the stream: banks, bed; the wall of the mill; two floors
    P.boite('#8d8a63', -2.6, .3, -.75, 1.9, 5.4, .2, coupe=.8); P.boite('#86bf57', -4.0, .3, -.7, 1.1, 5.4, .75, coupe=.7, rond=.05); P.boite(PIERRE, -3.42, .3, -.7, .14, 5.4, .82, coupe=.6); P.boite(PIERRE, -1.75, .3, -.7, .2, 5.4, .72, coupe=.6)
    sol(P, -1.65, 2.9, -1.5, 2.2, '#cbbfa9', 7); mur(P, -1.65, 2.9, 2.2, 4.6, '#f3e2c2', bas=PIERRE, trous=((1.0, 1.9, .9, 1.9), (1.0, 1.9, 3.2, 4.1))); baie(P, 1.45, .9, .9, 1.0, 2.2); baie(P, 1.45, 3.2, .9, .9, 2.2); cote(P, -1.75, .55, 2.4, 4.6, '#e8d6b4')
    for i in range(6): P.boite(nuance(PIERRE, 1 + .06 * (i % 3)), -1.75, .52, .05 + i * .76, .3, .16, .5, rond=.03)
    sol(P, -1.1, 2.9, -.95, 2.2, BOIS, 9, z=2.62, ep=.16); [P.boite(BOIS_F, x, .6, 2.3, .14, 3.1, .16) for x in (.55, 2.7)]; [P.boite(BOIS_F, 2.7, y, 0, .16, .16, 2.3) for y in (-.8, 1.9)]
    # the ladder, sacks of grain upstairs
    for s in (-1, 1): P.tube(BOIS, (2.25 + s * .2, -.6, 0), (2.25 + s * .2, .5, 2.7), .04)
    for i in range(8): k = (i + .7) / 8.4; P.tube(BOIS, (2.05, -.6 + 1.1 * k, 2.7 * k), (2.45, -.6 + 1.1 * k, 2.7 * k), .03)
    [sac(P, x, y, 2.62, .9, c='#d9b67c') if False else None for x, y in ()]
    for x, y, z, c in ((1.5, 1.3, 2.62, '#d8b47a'), (2.1, 1.5, 2.62, '#cfa869'), (2.35, 1.0, 2.62, '#d8b47a'), (.6, 1.7, 0, '#efe6d2'), (1.15, 1.75, 0, '#f4ecda')): P.lathe(c, [(.2, 0), (.27, .1), (.28, .4), (.2, .6), (.08, .68), (.14, .8)], x, y, z, 12)
    # bearings of the shaft, frame of the gate
    P.boite(PIERRE, -1.45, 0, 0, .3, .4, 1.2, rond=.04); P.boite(PIERRE, .12, 0, 0, .3, .4, 1.2, rond=.04)
    for x in (-3.45, -1.75): P.boite(BOIS, x, 1.95, -.5, .16, .2, 2.7, rond=.02)
    P.boite(BOIS, -2.6, 1.95, 2.1, 2.1, .24, .18, rond=.03)
    # the stone that does not move, its tub, the hopper on its legs, the chute
    P.cyl(PIERRE, -.45, 0, 2.62, .86, .26, 28); [P.boite(BOIS_F, -.45 + a, b, 2.62, .09, .09, 1.05) for a in (-.95, .95) for b in (-.5, .5)]; [P.boite(BOIS_F, -.45, b, 3.62, 2.0, .09, .09) for b in (-.5, .5)]
    q = [(-.62, -.5), (.62, -.5), (.62, .5), (-.62, .5)]; r = [(-.14, -.12), (.14, -.12), (.14, .12), (-.14, .12)]
    for i in range(4): j = (i + 1) % 4; f = lambda a, z: (a[0] - .45, a[1], z); P.face([f(r[i], 3.5), f(r[j], 3.5), f(q[j], 4.25), f(q[i], 4.25)], BOIS); P.face([f(q[i], 4.22), f(q[j], 4.22), f(r[j], 3.52), f(r[i], 3.52)], nuance(BOIS, .85))
    P.face([(-1.0, -.42, 4.1), (.1, -.42, 4.1), (.1, .42, 4.1), (-1.0, .42, 4.1)], '#e3b24c'); [P.boule('#edbf5a', -.45 + .42 * math.cos(i * 2.4) * (i / 14) ** .5, .32 * math.sin(i * 2.4) * (i / 14) ** .5, 4.1, .05, 1, ex=1.6) for i in range(22)]
    a, b = (.42, -.15, 2.55), (1.4, -.35, 1.35); [P.tube(BOIS, (a[0], a[1] + s * .12, a[2]), (b[0], b[1] + s * .12, b[2]), .035, n=4) for s in (-1, 1)]; P.face([(a[0], a[1] - .12, a[2] - .03), (b[0], b[1] - .12, b[2] - .03), (b[0], b[1] + .12, b[2] - .03), (a[0], a[1] + .12, a[2] - .03)], nuance(BOIS, 1.1))
    P.lathe('#f4ecda', [(.26, 0), (.34, .12), (.35, .55), (.3, .85), (.34, .95), (.31, .95), (.27, .84), (.02, .84)], 1.5, -.4, 0, 16, cols=['#f4ecda'] * 5 + [FARINE] * 3)
    # what turns
    w = Tas(); w.tore(BOIS_F, 0, -.38, 0, 1.3, .06, 24, 5, rx=0); w.v.clear(); w.f.clear(); w.c.clear(); w.n = 0; w.sens.clear()
    for s in (-.4, .4):
        for i in range(20): a0, a1 = 2 * pi * i / 20, 2 * pi * (i + 1) / 20; w.tube(BOIS_F, (s, 1.25 * math.cos(a0), 1.25 * math.sin(a0)), (s, 1.25 * math.cos(a1), 1.25 * math.sin(a1)), .07, n=4)
        for i in range(8): a0 = 2 * pi * i / 8; w.tube(BOIS, (s, 0, 0), (s, 1.25 * math.cos(a0), 1.25 * math.sin(a0)), .055, n=4)
    for i in range(16): a0 = 2 * pi * i / 16; w.boite(BOIS, 0, 0, 1.08, .98, .05, .42, rx=0) if False else w.met(*A.f_boite(.98, .05, .42, 0, 0, 1), BOIS, T(0, 0, 0, rx=a0) @ T(0, 0, 1.31))
    w.tube(BOIS_F, (-.75, 0, 0), (2.6, 0, 0), .1, n=8); w.tube('#5b5f68', (-.62, 0, 0), (-.5, 0, 0), .14, n=8)
    # the wheel with pegs, on the same shaft
    x0 = 1.8
    for i in range(20): a0, a1 = 2 * pi * i / 20, 2 * pi * (i + 1) / 20; w.tube(BOIS, (x0, .72 * math.cos(a0), .72 * math.sin(a0)), (x0, .72 * math.cos(a1), .72 * math.sin(a1)), .085, n=4)
    for i in range(4): a0 = pi * i / 4 * 2; w.tube(BOIS, (x0, 0, 0), (x0, .7 * math.cos(a0), .7 * math.sin(a0)), .06, n=4)
    for i in range(24): a0 = 2 * pi * i / 24; w.tube('#e9c98f', (x0 + .06, .72 * math.cos(a0), .72 * math.sin(a0)), (x0 + .3, .72 * math.cos(a0), .72 * math.sin(a0)), .035, n=5)
    M['roue'] = (w, T(-2.6, 0, 1.35))
    w = Tas(); [w.cyl(BOIS, 0, 0, z, .25, .07, 14) for z in (-.24, .2)]; [w.cyl('#e9c98f', .19 * math.cos(i * pi / 4), .19 * math.sin(i * pi / 4), -.2, .033, .42, 6) for i in range(8)]; w.cyl(BOIS_F, 0, 0, -.35, .06, 1.6, 8); M['lanterne'] = (w, T(-.36, 0, 2.06))
    w = Tas(); w.lathe('#d9d0c0', [(.8, 0), (.84, .04), (.84, .24), (.8, .28), (.16, .28), (.13, .2), (.01, .2)], n=28, cols=['#cfc6b6', '#e6decf', '#cfc6b6', '#e6decf', '#e6decf', '#6d665c', '#6d665c']); [w.boite('#b3a998', .48 * math.cos(i * pi / 4), .48 * math.sin(i * pi / 4), .28, .5, .05, .012, rz=i * pi / 4) for i in range(8)]; M['meule'] = (w, T(-.45, 0, 2.92))
    w = Tas(); [w.boite(nuance(BOIS, 1 + .08 * (i % 2)), -.6 + i * .3, 0, 0, .29, .09, 1.15, rond=.015) for i in range(5)]; [w.boite(BOIS_F, 0, -.07, z, 1.5, .06, .1) for z in (.2, .85)]; w.boite(BOIS_F, 0, 0, 1.15, .14, .1, 1.1); w.boite(ROUGE, 0, 0, 2.2, .7, .16, .16, rond=.06); M['vanne'] = (w, T(-2.6, 1.95, -.55))
    return P, M


# ---------- the bakehouse ----------
def fournil():
    P = Tas(); M = {}; sol(P, -3.2, 3.2, -1.7, 1.7, '#c98d66', 9); mur(P, -3.2, 3.2, 1.7, 3.0, '#f8e7c6', bas=BOIS, trous=((-2.5, -1.4, 1.2, 2.2),)); baie(P, -1.95, 1.2, 1.1, 1.0, 1.7, '#e8705a'); cote(P, -3.3, .1, 1.9, 3.0, '#f1dcb4')
    # the oven
    B = '#c9694a'
    for r in range(9):
        for i in range(8):
            z = r * .3; x = .75 + (i + (.5 if r % 2 else 0)) * .32
            if .28 + 1.05 < x - .02 < 2.85 and 0.9 < z + .1 < 1.75 and abs(x - 1.95) < .62: continue
            if x > 3.15: continue
            P.boite(nuance(B, 1 + .1 * math.sin(i * 3.1 + r * 1.7)), x, .55, z, .3, .5, .28, rond=.02)
    P.boite(nuance(B, .9), 1.95, 1.25, 0, 2.5, .9, 2.7, coupe=.6); P.boite(PIERRE, 1.95, .28, .84, 1.7, .5, .1, rond=.02); P.boite('#3a2620', 1.95, .7, .92, 1.25, .2, .85); P.prisme(PIERRE, [((.62 + k) * math.cos(a), .45 + (.46 + k) * math.sin(a)) for k, l in ((.14, 1), (0, -1)) for a in [pi * i / 12 for i in (range(13) if l > 0 else range(12, -1, -1))]], .2, x=1.95, y=.3, z=.9)
    P.boite(PIERRE, 1.95, .8, 2.7, 2.7, 1.9, .12, rond=.03, coupe=.8); P.boite(nuance(B, 1.05), 1.95, 1.2, 2.82, .9, .8, .5, coupe=.4)
    for i in range(7): P.cyl(['#8a5f3c', '#a3714a', '#79502f'][i % 3], 1.45 + (i % 4) * .3 + (.15 if i > 3 else 0), .28, .12 + .24 * (i // 4), .12, .5, 8, rx=pi / 2)
    # the table
    P.boite('#e2b479', -.75, -.45, .82, 2.9, 1.35, .1, rond=.03, coupe=.4); [P.boite(BOIS_F, -.75 + a, -.45 + b, 0, .13, .13, .82) for a in (-1.25, 1.25) for b in (-.5, .5)]; P.boite(BOIS, -.75, -.45, .3, 2.5, 1.0, .06, coupe=.6)
    P.lathe('#4f9ad0', [(.12, 0), (.26, .16), (.28, .2), (.24, .19), (.02, .06)], -1.75, -.05, .92, 14); P.boule(FARINE, -1.75, -.05, 1.05, .2, 2, ez=.5)
    P.lathe('#f4ecda', [(.24, 0), (.32, .12), (.32, .5), (.27, .72), (.31, .82), (.27, .82), (.24, .7), (.02, .7)], -2.55, .75, 0, 14, cols=['#f4ecda'] * 5 + [FARINE] * 3); P.lathe('#f4ecda', [(.24, 0), (.3, .12), (.3, .5), (.2, .68), (.09, .74), (.15, .86)], -2.0, 1.15, 0, 14)
    P.lathe('#bfe3ef', [(.1, 0), (.12, .05), (.1, .3), (.12, .36), (.1, .36), (.02, .34)], .4, .0, .92, 12)
    # shelf with loaves; the frame of the clock
    P.boite(BOIS, -.25, 1.5, 1.5, 1.7, .4, .07, rond=.015, coupe=.5); [miche(P, x, 1.48, 1.57, .2, nuance(CROUTE, k)) for x, k in ((-.85, 1), (-.4, 1.08), (.05, .95))]; [baguette(P, .4, 1.42 + i * .09, 1.57, .1) for i in range(1)]
    P.cyl(BOIS_F, -.2, 1.66, 2.4, .36, .1, 28, rx=pi / 2); P.cyl(BLANC, -.2, 1.61, 2.4, .31, .1, 28, rx=pi / 2); [P.boite(NOIR, -.2 + .2 * math.sin(i * pi / 6), 1.555, 2.45 + .2 * math.cos(i * pi / 6) - .02, .02, .02, .04, ry=i * pi / 6) for i in range(12)]
    w = Tas(); w.boule('#f6e3b8', 0, 0, .27, .34, 3, ez=.8); M['pate'] = (w, T(-.75, -.45, .92))
    w = Tas(); miche(w, r=.42); M['miche'] = (w, T(-.75, -.45, .92))
    w = Tas(); w.boule('#f7e6c0', 0, 0, .42 * .52, .42, 3, ez=.62); [w.boite('#d9b98a', k * .18, 0, .45 if k == 0 else .41, .025, .45, .03, rz=.25) for k in (-1, 0, 1)]; M['cru'] = (w, T(-.75, -.45, .92))
    w = Tas(); n = 12
    for i in range(n):
        for j in range(n):
            h = lambda a, b: .62 * max(0, 1 - ((a - 6) ** 2 + (b - 6) ** 2) / 30) ** .6 + .015 * math.sin(a * 2 + b); c = '#7fb2dd' if (i // 2 + j // 2) % 2 else '#f4f8fb'; g = lambda a, b: ((a - 6) * .11, (b - 6) * .1, h(a, b)); w.face([g(i, j), g(i + 1, j), g(i + 1, j + 1), g(i, j + 1)], c); w.face([g(i, j + 1), g(i + 1, j + 1), g(i + 1, j), g(i, j)], c)
    M['torchon'] = (w, T(-.75, -.45, .92))
    w = Tas(); w.boite('#d9a765', 0, .0, 0, .95, .9, .045, rond=.02); w.tube('#d9a765', (0, -.4, .02), (0, -2.3, .02), .035, n=7); M['pelle'] = (w, T(1.95, -.7, .96))
    w = Tas(); w.boule('#ffb23e', 0, 0, 0, .24, 2, ez=1.5); w.boule('#ff7a2e', .2, 0, -.04, .17, 2, ez=1.4); w.boule('#ffd45c', -.05, -.06, -.06, .13, 2, ez=1.5); M['feu'] = (w, T(1.5, .66, 1.1))
    return P, M


# ---------- the shop ----------
def boutique():
    P = Tas(); M = {}; sol(P, -3, 3, -1.6, 1.7, '#e6d3b0', 10); mur(P, -3, 3, 1.7, 3.0, '#f9ddb8', bas=BOIS)
    for z in (.95, 1.55, 2.15): P.boite(BOIS, 0, 1.45, z, 5.2, .5, .07, rond=.015, coupe=.5)
    [P.boite(BOIS_F, x, 1.45, 0, .1, .52, 2.5) for x in (-2.6, -.87, .87, 2.6)]; P.boite(BOIS_F, 0, 1.45, 2.5, 5.4, .56, .1, rond=.02, coupe=.6)
    for k, z in enumerate((1.02, 1.62, 2.22)):
        for c in range(3):
            x = (c - 1) * 1.73
            if (c + k) % 3 == 0: [miche(P, x + i * .48, 1.42, z, .2, nuance(CROUTE, 1 + .08 * math.sin(i + k))) for i in (-1, 0, 1)]
            elif (c + k) % 3 == 1: [baguette(P, x, 1.3 + i * .12, z + (.0 if i % 2 else .02), 0, 1.25) for i in range(3)]
            else: [(P.boule('#dd9a45', x + i * .3, 1.36, z + .08, .12, 2, ex=1.2, ez=.75), P.boule('#e7ad5c', x + i * .3, 1.36, z + .14, .07, 1, ex=1.2, ez=.7)) for i in (-2, -1, 0, 1, 2)]
    # the counter
    P.boite(BOIS, 0, -.35, 0, 4.4, .8, .92, rond=.02, coupe=.5); [P.boite(nuance(BOIS, 1.18), x, -.76, .12, .92, .05, .66, rond=.02) for x in (-1.6, -.53, .53, 1.6)]; P.boite('#f3e6cf', 0, -.35, .92, 4.7, 1.0, .09, rond=.03, coupe=.4)
    P.boite('#caa06a', -1.55, -.3, 1.01, .9, .6, .06, rond=.02); [baguette(P, -1.55, -.48 + i * .16, 1.07 + .02 * i, .05 * i, .8) for i in range(3)]
    P.lathe('#4f9ad0', [(.2, 0), (.3, .05), (.33, .07), (.28, .06), (.02, .03)], .75, -.52, 1.01, 18); P.boite('#d9574a', 1.75, -.25, 1.01, .62, .5, .3, rond=.05); P.boite('#f3e6cf', 1.75, -.42, 1.31, .5, .18, .2, rx=.5, rond=.02)
    for i in range(3): P.boite(BLANC, 1.6 + i * .15, -.51, 1.1, .1, .03, .07, rond=.01)
    P.boite('#2f3b38', 0, 1.18, 2.72, 1.7, .06, .5, rond=.02); P.texte(BLANC, 'LE PAIN', 0, 1.13, 2.97, .34, .02)
    w = Tas(); miche(w, r=.34); M['achat'] = (w, T(-.15, -.45, 1.01))
    return P, M


# ---------- the table of the yellow house ----------
def table():
    P = Tas(); M = {}; sol(P, -2.8, 2.8, -1.7, 1.7, '#d7a874', 9); mur(P, -2.8, 2.8, 1.7, 3.0, '#fbe3a0', bas=BLANC, trous=((-.75, .75, 1.25, 2.35),)); baie(P, 0, 1.25, 1.5, 1.1, 1.7, '#ef8a6a')
    P.cyl('#e7bd84', 0, -.2, .8, 1.3, .1, 32); P.cyl(nuance('#e7bd84', .85), 0, -.2, .74, 1.22, .06, 24); P.cyl(BOIS_F, 0, -.2, 0, .14, .76, 10); P.cyl(BOIS_F, 0, -.2, 0, .5, .08, 14)
    P.cyl('#c78a4e', 0, -.2, .9, .52, .05, 28)
    for a in (0, pi / 2, pi, 3 * pi / 2):
        x, y = .92 * math.cos(a + pi / 4), -.2 + .92 * math.sin(a + pi / 4); P.lathe(BLANC, [(.16, 0), (.27, .035), (.29, .045), (.25, .035), (.02, .02)], x, y, .9, 20, cols=[BLANC, BLANC, '#6fb1dd', BLANC, BLANC])
    for x, y, rz in ((-1.75, .1, -pi / 2), (1.75, .1, pi / 2), (0, 1.25, pi)):
        o = P.ici; P.ici = T(x, y, 0, rz); P.boite('#5d9fcf', 0, 0, .45, .55, .5, .07, rond=.03); P.boite('#5d9fcf', 0, -.24, .52, .55, .06, .62, rond=.03) if False else P.boite('#5d9fcf', 0, -.24, .52, .55, .06, .62, rond=.03); [P.boite(BOIS_F, a, b, 0, .06, .06, .46) for a in (-.22, .22) for b in (-.2, .2)]; P.ici = o
    P.boite(BOIS, 2.15, 1.4, 0, 1.0, .5, .95, rond=.02, coupe=.5); [P.boite(nuance(BOIS, 1.15), 2.15 + s * .24, 1.13, .1, .42, .04, .7, rond=.02) for s in (-1, 1)]; P.lathe('#e8705a', [(.12, 0), (.2, .12), (.16, .34), (.1, .4), (.13, .46)], 2.3, 1.4, .95, 14); [P.tube(VERT, (2.3, 1.4, 1.35), (2.3 + a, 1.4, 1.35 + b), .015, n=4) for a, b in ((-.15, .4), (0, .5), (.16, .38))]; [P.boule(c, 2.3 + a, 1.4, 1.35 + b, .08, 1) for a, b, c in ((-.15, .4, JAUNE), (0, .5, ROUGE), (.16, .38, BLANC))]
    P.lathe('#bfe3ef', [(.12, 0), (.14, .06), (.12, .36), (.15, .42), (.12, .42), (.02, .4)], -.35, .62, .9, 14); P.boite('#e0a35c', -2.2, 1.55, 1.5, .8, .25, .05); [P.lathe(c, [(.08, 0), (.1, .03), (.1, .2), (.08, .2), (.01, .05)], -2.45 + i * .24, 1.52, 1.55, 10) for i, c in enumerate((BLEU, ORANGE, VERT))]
    # a quarter of a round loaf: crust outside, crumb where it was cut
    w = Tas(); n, m, R, H = 8, 6, .44, .36; Q = lambda i, j: (R * math.cos(j * pi / 2 / m) ** .55 * math.cos(i * pi / 2 / n), R * math.cos(j * pi / 2 / m) ** .55 * math.sin(i * pi / 2 / n), H * math.sin(j * pi / 2 / m))
    for i in range(n):
        for j in range(m): w.face([Q(i, j), Q(i + 1, j), Q(i + 1, j + 1), Q(i, j + 1)] if j < m - 1 else [Q(i, j), Q(i + 1, j), Q(i, m)], nuance(CROUTE, 1.06 + .12 * (j / m) ** 2))
    for i, s in ((0, 1), (n, -1)):
        f = [(0, 0, 0)] + [Q(i, j) for j in range(m + 1)]; w.face(f if s > 0 else f[::-1], MIE); q = [(p[0] * .88 + (.012 if False else 0), p[1] * .88, p[2] * .86 + .015) for p in f]
    w.face([(0, 0, 0)] + [Q(i, 0) for i in range(n, -1, -1)], CROUTE)
    M['quart'] = (w, T(0, -.2, .95))
    return P, M


A.lumiere(soleil=2.6, ciel=.95, spp=int(opt.get('spp', 40))); bpy.data.objects['soleil'].rotation_euler = __import__('mathutils').Vector((-.5, -.95, 1.05)).normalized().to_track_quat('Z', 'Y').to_euler()
racine = lambda a: np.sqrt(np.clip(a, 0, 1)); F = A.Fichier(); F.t['echelle'] = ECH; F.t['mobiles'] = {}


def coins(ob): a = np.empty(len(ob.data.loops) * 4, dtype=np.float32); ob.data.color_attributes['Col'].data.foreach_get('color', a); return a.reshape(-1, 4)[:, :3]


for nom, f in (('moulin', moulin), ('fournil', fournil), ('boutique', boutique), ('table', table)):
    P, M = f(); ob = P.objet(nom); obs = []
    for n, (w, m) in M.items(): o = w.objet('av_' + n, lisse=n in ('pate', 'miche', 'cru', 'achat', 'quart', 'torchon')); o.matrix_world = m; obs.append((n, o, m)); o.hide_render = not opt.get('rendu')
    if opt.get('rendu'):
        s = bpy.context.scene; c = bpy.data.cameras.new('c'); c.lens = 34; o = bpy.data.objects.new('c', c); s.collection.objects.link(o); s.camera = o; V = A.Vector; e, v = {'moulin': ((-3.2, -9.5, 4.0), (-.6, 0, 2.0)), 'table': ((0, -4.6, 3.4), (0, .1, 1.0))}.get(nom, ((-.2, -6, 2.6), (0, .2, 1.35))); o.location = e; o.rotation_euler = (V(v) - V(e)).to_track_quat('-Z', 'Y').to_euler(); s.render.resolution_x, s.render.resolution_y = 900, 675; s.view_settings.view_transform = 'Standard'; s.cycles.use_denoising = True; s.render.filepath = opt['rendu'].replace('.png', '-' + nom + '.png'); bpy.ops.render.render(write_still=True)
    else:
        lum = A.cuire_coins(ob, .05); print(nom, len(ob.data.polygons), 'light', round(float(np.median(lum)), 3), F.piece(nom, ob.data, racine(coins(ob) * A.plancher(lum, .3) / ECH), vue=lum.max(1)))
        for n, o, m in obs:
            print('  ', n, F.piece('av_' + n, o.data, racine(coins(o)), normales=True)); p = m.to_translation(); F.t['mobiles'][n] = [round(p.x, 3), round(p.z, 3), round(-p.y, 3)]
    for _, o, _ in obs: bpy.data.objects.remove(o)
    bpy.data.objects.remove(ob)
if not opt.get('rendu'): p = os.path.join(ICI, '../modeles/ateliers.bin'); print(F.ecrire(p), os.path.getsize(p + '.gz'))
