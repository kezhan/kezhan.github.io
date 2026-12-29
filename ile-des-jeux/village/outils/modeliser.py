"""Models the whole village and writes modeles/village.bin(.gz), lumiere-sol.webp, lumiere-murs.webp.
    pip install bpy numpy pillow        (checked with bpy 5.3)
    python3 modeliser.py [--spp=64] [--gris] [--rendu=picture.png --oeil=x,y,z --vers=x,y,z]
--gris: grey blocks only, no doors nor windows. The addresses come from ../plan.js; light and shade are real (Cycles) and baked once."""
import json, math, os, random, sys, time
ICI = os.path.dirname(os.path.abspath(__file__)); sys.path.insert(0, ICI)
import bpy, bmesh
import numpy as np
from mathutils import Matrix, Vector, noise, geometry
import atelier as A
from atelier import Tas, T, nuance, lin, pi
import batiments as Bt
from batiments import BOIS, BOIS_F, PIERRE, BLANC, NOIR, ROUGE, JAUNE, BLEU, VERT, ORANGE, FLEURS, VERRE_C, barriere, haie
import modeles as Mo

opt = dict(a[2:].split('=', 1) if '=' in a else (a[2:], '1') for a in sys.argv[1:] if a.startswith('--')); SPP = int(opt.get('spp', 64)); GRIS = 'gris' in opt
t0 = time.time(); dit = lambda *a: print('%5.0f s' % (time.time() - t0), *a, flush=True)
bpy.ops.wm.read_factory_settings(use_empty=True)
brut = open(os.path.join(ICI, '../plan.js'), encoding='utf8').read(); V = json.loads(brut[brut.index('= {') + 2:].strip().rstrip(';'))
R = random.Random(2026); ECH = 1.6                       # light is written divided by ECH
CADRE = (-90, -66, 112, 62)                              # x, z of the ground picture


# ---------- lines ----------
def lisse(pts, pas=1.0):
    """The curve through the points (Catmull-Rom), the same as in monde.js."""
    out = []; n = len(pts)
    for i in range(n - 1):
        p0, p1, p2, p3 = pts[max(0, i - 1)], pts[i], pts[i + 1], pts[min(n - 1, i + 2)]; k = max(2, round(math.dist(p1, p2) / pas))
        for j in range(k):
            t = j / k; out.append(tuple(.5 * (2 * p1[a] + (p2[a] - p0[a]) * t + (2 * p0[a] - 5 * p1[a] + 4 * p2[a] - p3[a]) * t * t + (3 * p1[a] - p0[a] - 3 * p2[a] + p3[a]) * t ** 3) for a in (0, 1)))
    return out + [tuple(pts[-1])]


def normales(l):
    r = []
    for i in range(len(l)):
        a, b = l[max(0, i - 1)], l[min(len(l) - 1, i + 1)]; d = math.hypot(b[0] - a[0], b[1] - a[1]) or 1; r.append((-(b[1] - a[1]) / d, (b[0] - a[0]) / d))
    return r


def ecart(x, z, l):
    """Distance from a point to a line of points."""
    P = np.asarray(l); a, b = P[:-1], P[1:]; d = b - a; t = np.clip(((x - a[:, 0]) * d[:, 0] + (z - a[:, 1]) * d[:, 1]) / np.maximum((d ** 2).sum(1), 1e-9), 0, 1)
    return float(np.sqrt(((a[:, 0] + d[:, 0] * t - x) ** 2 + (a[:, 1] + d[:, 1] * t - z) ** 2).min()))


ROUTES = {k: lisse(r['pts']) for k, r in V['routes'].items()}; RIV = lisse(V['riviere']['pts']); RAIL = lisse(V['rail']['pts']); DR = V['riviere']['l'] / 2
CHAMP, PLACE, POTAGER, PRE = V['champ'], V['place'], V['potager'], V['pre']; BAT = V['batiments']


def dans(x, z, q, m=0): return q[0] - m < x < q[2] + m and q[1] - m < z < q[3] + m


def dans_bat(x, z, B, m=0):
    a = math.radians(B['a']); dx, dz = x - B['c'][0], z - B['c'][1]; u = dx * math.cos(a) - dz * math.sin(a); v = dx * math.sin(a) + dz * math.cos(a); return abs(u) < B['l'] / 2 + m and abs(v) < B['p'] / 2 + m


def porte(B, plus=0):
    a = math.radians(B['a']); u, v = B['porte'][0], B['p'] / 2 + B['porte'][1] + plus; return B['c'][0] + u * math.cos(a) + v * math.sin(a), B['c'][1] - u * math.sin(a) + v * math.cos(a)


def pres(x, z, m=0):
    """On or near a road? m: the margin beyond its edge."""
    return any(ecart(x, z, ROUTES[k]) < r['l'] / 2 + r['t'] + m for k, r in V['routes'].items())


def libre(x, z, m=1.0):
    return not (pres(x, z, m) or any(dans_bat(x, z, B, m + .6) for B in BAT) or ecart(x, z, RIV) < DR + 1 + m * .6 or ecart(x, z, RAIL) < 1.8 + m or dans(x, z, CHAMP, m) or dans(x, z, PLACE, m) or dans(x, z, POTAGER, m)
                or dans(x, z, PRE, m) or any(math.dist((x, z), porte(B, .8)) < 1.6 + m for B in BAT) or dans(x, z, (-20, -36, 4, -29), m) or dans(x, z, (63, -16, 90, -8), m * .4))


# ---------- the ground ----------
SORTES = dict(herbe=255, bitume=215, dalle=175, pave=135, terre=95, labour=55, peinture=15)      # written in the alpha of the ground: the page draws their grain
douce = lambda t: (lambda u: u * u * (3 - 2 * u))(max(0, min(1, t)))
SOMMETS = [(78, -196, 66, 62), (28, -205, 46, 50), (120, -184, 44, 52), (-20, -190, 26, 46), (160, -150, 24, 45)]


def cote(x, z): return 1 - math.hypot((x - 6) / 158, (z + 66) / 158) + .035 * noise.noise((x * .02, z * .02, 3))


def hauteur(x, z):
    d = cote(x, z); r = ecart(x, z, RIV) if -115 < z < 100 and -10 < x < 90 else 99; h = 0
    if d < .1: h -= 5.5 * (1 - douce(d / .1)) if d > 0 else 5.5
    v = douce((r - 9) / 22); bord = max(-z - 62, 0) / 40 + max(x - 112, 0) / 60 + max(-x - 92, 0) / 70
    if d > .02 and bord: h += v * douce(bord) * douce((d - .02) / .1) * (3 + 5.5 * (noise.noise((x * .022, z * .022, 0)) + .35))
    for a, b, H, L in SOMMETS:
        q = 1 - math.hypot(x - a, z - b) / L
        if q > 0: h += H * q ** 1.25 * (1 + .25 * noise.noise((x * .06, z * .06, 7)))
    lit = -1.75
    if r < DR + 1.3: h = min(h, lit) if r < DR - .7 else h + (lit - h) * douce((DR + 1.3 - r) / 2.0)
    return h


def terrain():
    pts, bords = [], []
    x0, z0, x1, z1 = CADRE
    def ligne(l, ferme=False):
        i0 = len(pts); pts.extend(l); bords.extend((i0 + i, i0 + i + 1) for i in range(len(l) - 1)); ferme and bords.append((len(pts) - 1, i0))
    nr = normales(RIV)
    for d in (0, DR - .75, DR - .3, DR + .2, DR + .7, DR + 1.35): 
        for s in ((-1, 1) if d else (1,)): ligne([(p[0] + n[0] * d * s, p[1] + n[1] * d * s) for p, n in zip(RIV, nr)][::2 if d else 4])
    ligne([(x0 + (x1 - x0) * i / 24, z0) for i in range(24)] + [(x1, z0 + (z1 - z0) * i / 16) for i in range(16)] + [(x1 - (x1 - x0) * i / 24, z1) for i in range(24)] + [(x0, z1 - (z1 - z0) * i / 16) for i in range(16)], True)
    for i in range(27):
        for j in range(17): x, z = -86 + i * 7.5, -62 + j * 7.5; ecart(x, z, RIV) > DR + 4 and pts.append((x, z))
    for i in range(64):
        for j in range(60):
            x, z = -175 + i * 6 + (j % 2) * 3, -240 + j * 6
            if not dans(x, z, CADRE, 3) and ecart(x, z, RIV) > DR + 4 and cote(x, z) > -.08: pts.append((x + R.uniform(-1, 1), z + R.uniform(-1, 1)))
    v2, _, tri, *_ = geometry.delaunay_2d_cdt([Vector(p) for p in pts], bords, [], 0, 1e-4)
    H = [hauteur(*p) for p in v2]; S = A.SOLEIL; dedans, dehors = Tas(), Tas()
    for f in tri:
        P = [Vector((v2[i].x, -v2[i].y, H[i])) for i in f]; n = (P[1] - P[0]).cross(P[2] - P[0]).normalized()
        if n.z < 0: P = P[::-1]; n = -n
        c = sum(P, Vector()) / 3; x, z = c.x, -c.y; d = cote(x, z); k = 1 + .07 * noise.noise((x * .05, z * .05, 1)); r = ecart(x, z, RIV) if dans(x, z, (-10, -115, 90, 100)) else 99
        col = nuance('#86bf57', k)
        if d < .075: col = nuance('#f1dca4', k)
        if r < DR + .8: col = nuance('#b7a273' if r > DR - .2 else '#8d8a63', k)
        if c.z > 17 + 5 * noise.noise((x * .08, z * .08, 2)): col = nuance('#9c978f', 1 + .12 * noise.noise((x * .2, z * .2, 5)))
        elif c.z > 8: col = nuance('#6ea355', k)
        if c.z > 39 + 6 * noise.noise((x * .1, z * .1, 4)): col = '#fbfdff'
        ici = all(CADRE[0] - .01 <= p.x <= CADRE[2] + .01 and CADRE[1] - .01 <= -p.y <= CADRE[3] + .01 for p in P); w = dedans if ici else dehors
        if not ici: s = max(0, n.dot(S)) / S.z; col = nuance(col, .42 + .58 * min(1.25, s))      # far away the sun is counted here, there is no picture
        w.face(P, col)
    return dedans, dehors


class Sol(Tas):
    """Roads, paving: flat faces just above the grass, each with its kind."""
    def __init__(self): super().__init__(); self.sortes = []
    def pose(self, pts, c, sorte, h):      # faces cut small enough for the grain and the shade
        P = [Vector((p[0], -p[1], h)) for p in pts]; a = sum(P[i].x * P[(i + 1) % len(P)].y - P[(i + 1) % len(P)].x * P[i].y for i in range(len(P)))
        self.face(P if a > 0 else P[::-1], c); self.sortes.append(SORTES[sorte])
    def ruban(self, l, g, d, c, sorte, h):
        n = normales(l); a = [(p[0] + q[0] * g, p[1] + q[1] * g) for p, q in zip(l, n)]; b = [(p[0] + q[0] * d, p[1] + q[1] * d) for p, q in zip(l, n)]
        for i in range(len(l) - 1): self.pose([a[i], a[i + 1], b[i + 1], b[i]], c, sorte, h)
    def rect(self, q, c, sorte, h): self.pose([(q[0], q[1]), (q[2], q[1]), (q[2], q[3]), (q[0], q[3])], c, sorte, h)
    def rond(self, x, z, r, c, sorte, h, n=28, plat=1):
        k = [1 + .05 * noise.noise((math.cos(2 * pi * i / n) * 1.7, math.sin(2 * pi * i / n) * 1.7, x)) for i in range(n)]; p = [(x + r * k[i] * math.cos(2 * pi * i / n), z + r * plat * k[i] * math.sin(2 * pi * i / n)) for i in range(n)]
        for i in range(n): self.pose([(x, z), p[i], p[(i + 1) % n]], c, sorte, h)


BIT, DAL = '#8b8d97', '#d9d3c6'
PASSAGES = [(-8, -5.0, 0, 4.8), (-8, 5.0, 0, 4.8), (-13.1, 0, 90, 5.6), (-2.9, 0, 90, 5.6), (15, 0, 90, 5.6), (29.6, 0, 90, 5.6), (-8, -26.5, 0, 4.8), (54.5, 0, 90, 5.6)]      # x, z, the way one walks (0: along x), the width of the road


def sol():
    s = Sol(); G = V['routes']
    for k, r in G.items():
        l = ROUTES[k]
        if r['t']: v = [p for p in l if r['de'] <= p[0] <= r['a'] or k != 'grande']; e = r['l'] / 2 + r['t']; s.ruban(v, -e, e, DAL, 'dalle', .03 + .002 * list(G).index(k))
    s.rect(PLACE, '#dcc6a0', 'pave', .035); s.rect((-19, -36, 3, -30.6), '#dcc6a0', 'pave', .035); s.rect((-17, 23, 1, 27), DAL, 'dalle', .034); s.rect((8.5, 2.8, 24, 5.4), DAL, 'dalle', .034)
    for k in ('ferme', 'moulin', 'stade', 'arts', 'ecole', 'gare', 'grande'):
        r = G[k]; e = r['l'] / 2; s.ruban(ROUTES[k], -e, e, '#cfae7c' if r.get('terre') else BIT, 'terre' if r.get('terre') else 'bitume', .05 + .006 * ('ferme moulin stade arts ecole gare grande'.split().index(k)))
    s.rond(51, -9.0, 4.6, '#cfae7c', 'terre', .045, 30, .5); s.rond(77, -13.4, 11.5, '#cfae7c', 'terre', .044, 40, .4)
    B = next(b for b in BAT if b['id'] == 'maison7'); p = porte(B, -.6); q = min(ROUTES['arts'], key=lambda q: math.dist(p, q)); s.ruban([p, ((p[0] + q[0]) / 2, (p[1] + q[1]) / 2), q], -.8, .8, DAL, 'dalle', .04)
    q = CHAMP; s.rect((q[0] - .6, q[1] - .4, q[2] + .6, q[3] + .6), '#c79a4e', 'labour', .03); s.rect(POTAGER, '#8f6a45', 'labour', .03)
    s.ruban(RAIL, -1.35, 1.35, '#a59c8f', 'terre', .06); s.rect((-20, 33.9, 6, 36.2), DAL, 'dalle', .04)
    # paint: middle line, crossings, stop lines, hopscotch
    P = '#fbfaf4'; l = ROUTES['grande']; n = normales(l)
    for i in range(6, len(l) - 5, 5):
        if abs(l[i][0] + 7) < 9 or any(z == 0 and abs(l[i][0] - x) < 3.4 for x, z, _, _ in PASSAGES) or l[i][0] < -80: continue
        s.ruban(l[i:i + 3], -.07, .07, P, 'peinture', .1)
    for x, z, a, L in PASSAGES:
        for i in range(5 if L < 5 else 6):
            u = (i - (2 if L < 5 else 2.5)) * .92; w = .27; q = (x + u - w, z - 1.2, x + u + w, z + 1.2) if a == 0 else (x - 1.2, z + u - w, x + 1.2, z + u + w); s.rect(q, P, 'peinture', .1)
    for x0, z0, x1, z1 in ((-14.9, .15, -14.6, 2.6), (-1.4, -2.6, -1.1, -.15), (-10.2, -6.9, -8.15, -6.6), (-7.85, 6.6, -5.8, 6.9)): s.rect((x0, z0, x1, z1), P, 'peinture', .1)
    for i, (a, b) in enumerate(((0, 0), (0, 1), (-.5, 2), (.5, 2), (0, 3), (-.5, 4), (.5, 4), (0, 5))): x, z = -15.6 + b * .8, -32.8 + a * .8; s.rect((x - .36, z - .36, x + .36, z + .36), FLEURS[i % 4], 'peinture', .1)
    return s


# ---------- everything standing in the streets ----------
class Kit:
    def __init__(self): self.m, self.p, self.q, self.r, self.reperes, self.mobiles = Tas(), Tas(), Tas(), random.Random(7), [], []      # q: low things lying on the ground, which must not darken it
    def ici(self, M): self.m.ici = self.p.ici = self.q.ici = M
    def mob(self, nom, tas, m): self.mobiles.append((nom, tas, self.p.ici @ m))


K = Kit(); ARBRES = {k: [] for k in ('arbre', 'arbre_loin', 'peuplier', 'sapin', 'sapin_loin', 'fruitier', 'buisson', 'ble', 'touffe', 'fleur')}; DURS = []      # DURS: round things one walks around [x, z, radius]


def plante(k, x, z, e=1.0, dur=.45): ARBRES[k].append((x, z, R.uniform(0, 6.28), e)); dur and DURS.append((x, z, dur))


def en(x, z, a=0): K.ici(T(x, -z, 0, math.radians(a)))


def lampadaire(x, z, a=0):
    en(x, z, a); P = K.p; P.cyl('#3f5a52', 0, 0, 0, .14, .5, 8, .09); P.cyl('#3f5a52', 0, 0, .5, .055, 2.9, 7); P.tube('#3f5a52', (0, 0, 3.3), (0, -.55, 3.55), .035, n=5); P.cyl('#3f5a52', 0, -.55, 3.45, .24, .16, 8, .06); P.cyl('#fff3c4', 0, -.55, 3.17, .13, .28, 8, .19); DURS.append((x, z, .25))


def banc(x, z, a=0):
    en(x, z, a); P = K.p; [P.boite(BOIS, 0, -.2 + i * .19, .44, 1.7, .16, .06, rond=.015) for i in range(3)]; [P.boite(BOIS, 0, .28, .62 + i * .2, 1.7, .05, .15, rx=-.12, rond=.015) for i in range(2)]; [P.boite('#3f5a52', s * .65, .02, 0, .08, .5, .44) for s in (-1, 1)]; [P.boite('#3f5a52', s * .65, .3, .44, .07, .06, .52, rx=-.12) for s in (-1, 1)]; DURS.append((x, z, .8))


def poteau(x, z, a, h=2.4): en(x, z, a); K.p.cyl('#aeb4bc', 0, .04, 0, .04, h, 6); DURS.append((x, z, .2))


def panneau(x, z, a, texte, c='#2f7f5f', cote=1):
    """A signpost shaped like an arrow: cote 1 points to its right."""
    poteau(x, z, a, 2.3); P = K.p; L = .34 * len(texte) * .62 + .7; q = [(-L / 2, 0), (L / 2, 0), (L / 2 + .3, .26), (L / 2, .52), (-L / 2, .52)]; P.prisme(c, q if cote > 0 else [(-u, v) for u, v in q][::-1], .08, y=-.05, z=1.72); P.texte(BLANC, texte, 0, -.11, 1.97, .34, .03)


def feu(x, z, a, nom):
    poteau(x, z, a, 3.0); P = K.p; P.boite('#33343d', 0, -.1, 1.95, .34, .26, .98, rond=.05); [P.cyl('#4a4c57', 0, -.24, 2.08 + i * .3 - .02, .11, .05, 10, rx=pi / 2) for i in range(3)]; K.reperes.append({'nom': nom, 'm': K.p.ici @ T(0, -.28, 2.1), 'r': .11})


def rues():
    P = K.p
    # kerbs: low stones along the pavements, open at each crossing and each junction
    for k, r in V['routes'].items():
        if not r['t']: continue
        l = ROUTES[k]; n = normales(l); e = r['l'] / 2 + .07
        for i in range(len(l) - 1):
            if k == 'grande' and not r['de'] <= l[i][0] <= r['a'] - 1: continue
            for s in (-1, 1):
                x, z = (l[i][0] + l[i + 1][0]) / 2 + n[i][0] * e * s, (l[i][1] + l[i + 1][1]) / 2 + n[i][1] * e * s
                if any(ecart(x, z, ROUTES[o]) < q['l'] / 2 + .3 for o, q in V['routes'].items() if o != k) or any((abs(x - a) < 1.5 and abs(z - b) < 3.4) if d else (abs(z - b) < 1.5 and abs(x - a) < 3) for a, b, d, _ in PASSAGES): continue
                if k == 'grande' and s > 0 and (8 < x < 15.4): continue      # the fire engines drive out here
                en(x, z, -math.degrees(math.atan2(l[i + 1][1] - l[i][1], l[i + 1][0] - l[i][0]))); K.q.boite('#c9c3b6', 0, 0, 0, math.dist(l[i], l[i + 1]) + .07, .16, .13)
    # the crossroads: four lights, four signs, the lollipop
    feu(-11.6, 3.6, -90, 'feu_o'); feu(-4.4, -3.6, 90, 'feu_e'); feu(-11.3, -3.7, 180, 'feu_n'); feu(-4.6, 3.7, 0, 'feu_s')
    for x, z, a in ((-19.5, 3.7, -90), (3.4, -3.7, 90)): poteau(x, z, a); P.prisme(ROUGE, [(-.42, 1.7), (.42, 1.7), (0, 2.45)], .05, y=-.02); P.prisme(BLANC, [(-.29, 1.78), (.29, 1.78), (0, 2.29)], .05, y=-.045); P.boule(NOIR, -.05, -.08, 2.05, .05, 1); P.boite(NOIR, -.05, -.08, 1.83, .05, .03, .17); P.boule(NOIR, .08, -.08, 1.99, .04, 1); P.boite(NOIR, .08, -.08, 1.83, .04, .03, .12)
    for x, z, a in ((-4.9, -23.6, 0), (-11.2, 8.4, 180)): poteau(x, z, a); P.cyl('#9aa0a8', 0, .01, 1.76, .36, .03, 18, rx=pi / 2); P.cyl(ROUGE, 0, -.02, 1.75, .38, .05, 18, rx=pi / 2); P.cyl(BLANC, 0, -.045, 1.75, .28, .05, 18, rx=pi / 2); P.texte(NOIR, '30', 0, -.09, 1.78, .34, .02)
    for x, z, a, t, c, s in ((-70.2, 36.5, -45, 'PORT', BLEU, -1), (-46.6, -5, 60, 'MUSÉE', '#8a55a8', 1), (91.8, -4.4, 0, 'STADE', '#5a9a2f', 1), (97, -9, 0, 'FORÊT', '#2f7f4f', 1), (-3.9, 21, -90, 'GARE', '#7a3f34', -1), (47.6, -4.1, 0, 'MOULIN', '#8a5a34', 1), (72.4, -5.5, 0, 'FERME', '#c0502f', 1), (-12, 5.6, 180, 'ÉCOLE', '#2f7f86', 1)): panneau(x, z, a, t, c, s)
    for x, z, a in ((-20, -3.15, 0), (-29.6, -2.9, 0), (-28.6, 5.6, 180), (3.0, 3.15, 180), (22.6, 3.15, 180), (31.8, -3.15, 0), (8.6, -3.15, 0), (-11.4, -12, 90), (-4.6, -14.2, -90), (-11.4, 14, 90), (-4.7, 20, -90), (-46, 17.6, 135), (-61, 24.6, 135), (46.6, 3.15, 180), (68, 3.2, 180), (-46.6, -18, -90), (6.6, -24.4, 0), (23.4, -24.6, 0), (-13.3, 25.6, 180)): lampadaire(x, z, a)
    # the square: fountain, planes, benches, market stall
    en(14.4, -14.6); P.lathe(PIERRE, [(2.25, 0), (2.25, .5), (2.35, .55), (2.35, .66), (2.0, .66), (1.98, .4), (0.02, .4)], n=24, cols=[PIERRE, PIERRE, '#ded4c2', '#ded4c2', PIERRE, '#58b4dc', '#58b4dc']); P.lathe(PIERRE, [(.42, .4), (.26, .6), (.2, 1.3), (.3, 1.42), (.95, 1.62), (1.0, 1.74), (.8, 1.7), (.02, 1.68)], n=16, cols=[PIERRE, PIERRE, PIERRE, PIERRE, '#ded4c2', '#ded4c2', '#58b4dc', '#58b4dc']); P.lathe(PIERRE, [(.12, 1.6), (.09, 2.1), (.2, 2.2), (.06, 2.42)], n=10); DURS.append((14.4, -14.6, 2.7)); K.reperes.append({'nom': 'jet', 'm': T(14.4, 14.6, 2.35), 'r': 1})
    for x, z in ((8.0, -8.4), (8.0, -20.8), (20.2, -23.0)): plante('arbre', x, z, 1.15); en(x, z); P.tore(PIERRE, 0, 0, .06, .95, .1, 16, 5); P.cyl('#8f6a45', 0, 0, 0, .9, .08, 16)
    for x, z, a in ((8.0, -10.9, 0), (10.3, -14.6, 90), (14.4, -18.8, 180), (8.0, -18.5, 180), (-18, -31.6, 0), (0.9, -31.6, 0), (-12.4, 34.6, 0), (-3.2, 34.6, 0), (47.9, -4.6, 180), (21.6, -5.4, 0)): banc(x, z, a)
    etal(14.2, -8.4, 176); 
    for i, (x, z) in enumerate(((22.4, -20.2), (22.7, -17.4))):      # the tables of the pizzeria
        en(x, z); P.cyl('#4b6a5e', 0, 0, 0, .06, .78, 6); P.cyl(BLANC, 0, 0, .74, .62, .07, 16); P.cyl('#4b6a5e', 0, 0, .8, .035, 1.7, 6); DURS.append((x, z, 1.0))
        for k in range(8): a0, a1 = k * pi / 4, (k + 1) * pi / 4; P.face([(1.35 * math.cos(a0), 1.35 * math.sin(a0), 2.2), (1.35 * math.cos(a1), 1.35 * math.sin(a1), 2.2), (0, 0, 2.62)], ROUGE if k % 2 else BLANC); P.face([(0, 0, 2.58), (1.35 * math.cos(a1), 1.35 * math.sin(a1), 2.17), (1.35 * math.cos(a0), 1.35 * math.sin(a0), 2.17)], '#a8493c')
        for s in (-1, 1): P.boite(BOIS, 0, s * .95, .42, .42, .42, .06, rond=.02); P.boite(BOIS, 0, s * 1.15, .46, .42, .05, .5, rond=.02); [P.boite(BOIS_F, u, s * .95 + v, 0, .05, .05, .42) for u in (-.17, .17) for v in (-.17, .17)]
    for x in (6.4, 10.2, 18.6, 22.6): en(x, -4.9); K.p.cyl('#3f5a52', 0, 0, 0, .1, .75, 8, .08); K.p.boule('#3f5a52', 0, 0, .8, .12, 1); DURS.append((x, -4.9, .2))
    # the school yard: fence, gate, slide, trees
    for a, b in (((-20, -29.6), (-10.6, -29.6)), ((-5.4, -29.6), (4, -29.6)), ((-20, -29.6), (-20, -36)), ((4, -29.6), (4, -36))): en(0, 0); barriere(P, (a[0], -a[1], 0), (b[0], -b[1], 0), '#4f9ad0' if a[1] == b[1] else BLANC, .95)
    for x in (-10.5, -5.5): en(x, -29.6); P.boite('#f3e3c0', 0, 0, 0, .4, .4, 1.5, rond=.03); P.boule(JAUNE, 0, 0, 1.65, .2, 1); DURS.append((x, -29.6, .3))
    plante('arbre', -17.6, -33.8, .95); plante('arbre', 2.0, -33.6, .95); toboggan(-1.8, -33)
    # the bridge
    en(39, 0)
    for s in (-1, 1):
        P.boite(PIERRE, 0, s * 3.75, -.12, 13.4, .45, .95, rond=.04, coupe=1); P.boite('#e1d8c6', 0, s * 3.75, .83, 13.8, .62, .14, rond=.03, coupe=1); [P.boite('#e1d8c6', x, s * 3.75, 0, .7, .75, 1.15, rond=.05) for x in (-6.8, 6.8)]
        arc = [(4.6 * math.cos(pi * i / 14), -1.55 + 1.5 * math.sin(pi * i / 14)) for i in range(15)]; pts = [(-6.6, -1.9), (-4.6, -1.9)] + arc[::-1] + [(4.6, -1.9), (6.6, -1.9), (6.6, .02), (-6.6, .02)]
        for i in range(14): (x0, z0), (x1, z1) = arc[i], arc[i + 1]; P.prisme(nuance(PIERRE, .93 + .1 * (i % 2)), [(x1, z1), (x0, z0), (x0 * 1.04, .02), (x1 * 1.04, .02)], .3, y=s * 3.7)
        [P.prisme(nuance(PIERRE, .95), [(a, -1.9), (b, -1.9), (b, .02), (a, .02)], .3, y=s * 3.7) for a, b in ((-6.6, -4.7), (4.7, 6.6))]
    for s in (-1, 1): K.q.boite(DAL, 0, s * 3.17, -.1, 13.2, .72, .22, coupe=1)
    K.q.boite(BIT, 0, 0, -.25, 13.2, 5.6, .29, coupe=1.5)
    # railway: sleepers, rails, bridge, level crossing
    n = normales(RAIL); en(0, 0)
    for i in range(18, len(RAIL) - 6):
        (x, z), q = RAIL[i], n[i]; a = math.atan2(-q[1], q[0]); eau = ecart(x, z, RIV) < DR + 2.5; route = ecart(x, z, ROUTES['grande']) < 3
        if not route: P.boite('#7d5a40' if not eau else BOIS_F, x, -z, .06, 2.0, .3, .12, rz=a)
        if i % 3 == 0 and i + 3 < len(RAIL):
            (x1, z1), q1 = RAIL[i + 3], n[i + 3]
            for s in (-.62, .62): P.tube('#6d7078', (x + q[0] * s, -z - q[1] * s, .23), (x1 + q1[0] * s, -z1 - q1[1] * s, .23), .05, n=4)
        if eau and i % 2 == 0: [P.boite(BOIS, x + q[0] * s, -z - q[1] * s, -.12, .16, 2.1, .5, rz=a) for s in (-1.15, 1.15)]
        if eau and i % 5 == 0: [P.cyl(BOIS_F, x + q[0] * s, -z - q[1] * s, -1.9, .16, 1.9, 7) for s in (-1, 1)]
    en(-7, 34.0); K.q.boite(DAL, 0, -1.2, .0, 26, 2.3, .24, coupe=1.5); K.q.boite(JAUNE, 0, -2.15, .245, 26, .14, .01, coupe=2)
    for x, z, a in ((-73.6, 42.2, 45), (-65.8, 40.0, 225)): en(x, z, a); P.cyl('#aeb4bc', 0, 0, 0, .07, 2.6, 7); P.boite(BLANC, 0, -.08, 2.2, 1.1, .05, .16, ry=.7); P.boite(BLANC, 0, -.08, 2.2, 1.1, .05, .16, ry=-.7); P.boite('#d9d3c6', 0, .1, 0, .5, .4, .9, rond=.05); K.reperes.append({'nom': 'bras%d' % (x > -70), 'm': P.ici @ T(0, .1, .85), 'r': 1}); DURS.append((x, z, .4))


def etal(x, z, a):
    en(x, z, a); P = K.p; DURS.extend(((x - .7, z, .9), (x + .7, z, .9))); [P.boite(BOIS_F, u, v, 0, .08, .08, 2.3 if v < 0 else 2.6) for u in (-1.45, 1.45) for v in (-.75, .75)]; P.boite(BOIS, 0, -.1, .72, 3.0, 1.3, .08, coupe=1); P.boite('#e9dcc0', 0, -.76, .2, 3.0, .04, .54, coupe=1)
    n = 8
    for i in range(n): xa = -1.65 + i * 3.3 / n; xb = xa + 3.3 / n; c = VERT if i % 2 else BLANC; P.face([(xa, -1.1, 2.2), (xb, -1.1, 2.2), (xb, .95, 2.68), (xa, .95, 2.68)], c); P.face([(xa, .95, 2.65), (xb, .95, 2.65), (xb, -1.1, 2.17), (xa, -1.1, 2.17)], nuance(c, .75)); P.prisme(c, [(0, 0), (0, -.14), (.1, -.22), (.31, -.22), (.41, -.14), (.41, 0)], .03, x=xa, y=-1.1, z=2.2)
    for i, c in enumerate(('#e2492f', '#f39a2c', '#7bb441', '#f2cf3f', '#8f4a9a')):
        P.boite(BOIS_F, -1.18 + i * .59, -.25, .8, .52, .8, .14, rx=.12)
        for k in range(9): P.boule(c, -1.34 + i * .59 + (k % 3) * .16, -.48 + (k // 3) * .22, .98 + (k // 3) * .03, .095, 1)


def toboggan(x, z):
    en(x, z, 90); P = K.p; DURS.append((x, z, 1.4)); [P.boite('#e4a02f', u, .9 + v, 0, .09, .09, 1.95) for u in (-.35, .35) for v in (0, .6)]; P.boite('#4f9ad0', 0, 1.2, 1.2, .8, .75, .08); [P.boite('#4f9ad0', s * .37, 1.2, 1.28, .05, .75, .5) for s in (-1, 1)]; [P.boite('#e4a02f', 0, 1.62 + i * .02, .2 + i * .28, .7, .07, .06) for i in range(4)]
    a = (0, .85, 1.26), (0, -.9, .28), (0, -1.5, .2)
    for p, q in zip(a, a[1:]): d = Vector(q) - Vector(p); m = (Vector(p) + Vector(q)) / 2; rx = math.atan2(d.z, d.y) if d.y > 0 else math.atan2(-d.z, -d.y); P.boite(ROUGE, 0, m.y, m.z - .03, .62, d.length + .04, .06, rx=rx); [P.boite(nuance(ROUGE, 1.1), s * .33, m.y, m.z - .02, .05, d.length + .04, .2, rx=rx) for s in (-1, 1)]


def campagne():
    P = K.p; en(0, 0); q = CHAMP
    # the field: fence with a wide gate on the road side, sheaves, scarecrow
    for a, b in (((q[0] - 1, q[1] - .8), (57, q[1] - .8)), ((63, q[1] - .8), (q[2] + 1, q[1] - .8)), ((q[0] - 1, q[1] - .8), (q[0] - 1, q[3] + 1)), ((q[2] + 1, q[1] - .8), (q[2] + 1, q[3] + 1))): cloture(a, b)
    z = q[1] + 1.2
    while z < q[3]:
        x = q[0] + .6
        while x < q[2]:
            if not (57 < x < 63 and z < q[1] + 5.5): ARBRES['ble'].append((x + R.uniform(-.16, .16), z + R.uniform(-.12, .12), R.uniform(-.5, .5), R.uniform(.95, 1.2)))
            x += .92
        z += .92
    en(66, 11); P.cyl(BOIS_F, 0, 0, 0, .06, 2.0, 6); P.boite(BOIS_F, 0, 0, 1.35, 1.8, .08, .08); P.boite('#c0523c', 0, 0, .85, .62, .3, .72, rond=.1); [P.boite('#c0523c', s * .52, 0, 1.24, .7, .2, .24, rond=.07) for s in (-1, 1)]; P.boule('#f3d9a4', 0, 0, 1.8, .24, 2); P.cyl('#d9ae45', 0, 0, 1.94, .44, .06, 14); P.cyl('#d9ae45', 0, 0, 1.98, .24, .3, 12, .12); [P.boule(NOIR, s * .09, -.21, 1.84, .03, 1) for s in (-1, 1)]; [P.boule('#d9ae45', s * .92, 0, 1.38, .12, 1) for s in (-1, 1)]
    # kitchen garden
    x0, z0, x1, z1 = POTAGER; en(0, 0); [barriere(P, (a, -b, 0), (c, -d, 0), '#e9d3a8', .7) for a, b, c, d in ((x0 - .5, z0 - .5, x1 + .5, z0 - .5), (x0 - .5, z0 - .5, x0 - .5, z1 + .5), (x0 - .5, z1 + .5, x0 + 3, z1 + .5), (x1 - 3, z1 + .5, x1 + .5, z1 + .5))]
    for i in range(5):
        for j in range(9):
            x, zz = x0 + 1 + j * .78, z0 + 1.1 + i * 1.7
            if i == 0: P.boule('#8cc152', x, -zz, .14, .24, 1, ez=.75)
            elif i == 1: P.cyl(ORANGE, x, -zz, 0, .08, .1, 6); [P.boule('#5da24b', x + .07 * k, -zz, .2, .09, 1, ez=1.6) for k in (-1, 1)]
            elif i == 2: j % 2 or (P.boule(ORANGE, x, -zz, .2, .28, 1, ez=.8), P.cyl('#5d8a3f', x, -zz, .38, .04, .12, 5))
            elif i == 3: P.cyl(BOIS_F, x, -zz, 0, .025, 1.1, 4); P.boule('#4f9a4a', x, -zz, .5, .2, 1, ez=1.7); [P.boule(ROUGE, x + .16 * math.cos(k * 2.1), -zz + .16 * math.sin(k * 2.1), .35 + .22 * k, .075, 1) for k in range(3)]
            else: P.boule('#6a4f8f' if j % 2 else '#b9d58a', x, -zz, .13, .2, 1)
    # the hen house, hay, tractor, the meadow
    en(87.6, -12.4, -50); P.boite('#e7b464', 0, 0, .45, 1.8, 1.4, 1.15); Bt.toit2(K, 1.8, 1.4, 1.6, .7, '#b9472f', .25, n=4); P.boite('#4a3428', 0, -.72, .5, .45, .05, .6); P.boite(BOIS, 0, -1.2, .22, .4, 1.15, .05, rx=.42); [P.boite(BOIS_F, a, b, 0, .1, .1, .5) for a in (-.75, .75) for b in (-.55, .55)]; DURS.append((87.6, -12.4, 1.2))
    en(0, 0); [Bt.botte(P, 66.4 + i * .1, 12.2 + i * 1.25, 0, .1 * i) for i in range(3)]; Bt.botte(P, 66.45, 12.8, .95, 0); DURS.append((66.4, -13, 1.4)); tracteur(83, -12.4, 60)
    x0, z0, x1, z1 = PRE
    for a, b in (((x0, z1), (x1, z1)), ((x0, z0), (x1, z0)), ((x0, z0), (x0, z1)), ((x1, z0), (x1, z1))): cloture(a, b)
    # washing in the garden behind the yellow house, sand pit
    en(-20.2, -17.4, 0); [P.cyl(BLANC, s * 2, 0, 0, .05, 1.9, 6) for s in (-1, 1)]; P.tube('#f4f0e6', (-2, 0, 1.8), (2, 0, 1.8), .012, n=3)
    for i, (c, w, h) in enumerate(((ROUGE, .5, .6), (BLANC, .9, 1.0), (BLEU, .42, .75), (JAUNE, .55, .55), ('#8cc7b8', .4, .7))): P.boite(c, -1.5 + i * .74, .0, 1.8 - h, w, .03, h, rx=.05)
    DURS.extend(((-22.2, -17.4, .2), (-18.2, -17.4, .2)))
    en(-13.6, -17.0); P.boite(BOIS, 0, 0, 0, 1.9, 1.9, .24, rond=.03); P.boite('#efd9a0', 0, 0, .1, 1.6, 1.6, .17); P.cyl(ROUGE, .3, .2, .27, .14, .2, 8, .18); P.cyl('#efd9a0', -.3, -.2, .26, .2, .22, 8, .1); DURS.append((-13.6, -17.0, 1.1))
    # a rowing boat by the bank
    en(33.9, 9.4)


def cloture(a, b):
    P = K.p; en(0, 0); n = max(1, round(math.dist(a, b) / 2.2)); q = [(a[0] + (b[0] - a[0]) * i / n, a[1] + (b[1] - a[1]) * i / n) for i in range(n + 1)]; [P.boite(BOIS_F, x, -z, 0, .14, .14, 1.0, rond=.02) for x, z in q]
    for u, v in zip(q, q[1:]): [P.tube(BOIS, (u[0], -u[1], z), (v[0], -v[1], z), .045, n=5) for z in (.45, .8)]
    CLOTURES.append((a, b))


CLOTURES = []


def tracteur(x, z, a):
    en(x, z, a); P = K.p; c = '#3f9a52'; DURS.append((x, z, 1.5)); P.boite(c, 0, -.75, .62, .8, 1.7, .66, rond=.12, seg=2); P.boite('#fff0b0', 0, -1.61, .85, .6, .04, .2); P.boite(c, 0, .55, .7, 1.0, .9, .5, rond=.1); [P.boite('#33343d', s * .5, .5 + v, 1.2, .06, .06, 1.1) for s in (-1, 1) for v in (-.4, .4)]; P.boite(c, 0, .5, 2.28, 1.3, 1.25, .1, rond=.04); P.boite('#33343d', 0, .7, 1.2, .5, .4, .12, rond=.04); P.cyl(NOIR, .22, -1.1, 1.25, .05, .7, 6)
    for s in (-1, 1): Bt.roue_v(P, s * .68, .55, .72, .36); Bt.roue_v(P, s * .52, -1.15, .4, .26); P.cyl(JAUNE, s * .68, .55, .72 - .2, .33, .4, 12, ry=pi / 2)


def semer():
    """Trees, bushes and flowers: in gardens, along the roads, then the woods all around."""
    for x, z, k, e in ((-12.9, -19, 'arbre', .95), (-27, -16.6, 'fruitier', 1.1), (-34.5, -15, 'arbre', 1.05), (-20.6, 17.4, 'fruitier', 1.1), (-29.8, 18.6, 'arbre', 1.0), (-12.6, 18.4, 'arbre', .95), (2, -26.6, 'arbre', .9), (32.8, -26.6, 'peuplier', 1), (35.4, -30.5, 'peuplier', 1.1), (6.6, 19.4, 'arbre', 1.05), (16, 20.6, 'arbre', 1.1), (22, 23.4, 'peuplier', 1), (1.8, 17.6, 'fruitier', 1), (-19.6, 23.4, 'arbre', 1.1), (57.6, -17, 'arbre', 1.05), (45.6, 9, 'peuplier', 1), (44.4, 17, 'peuplier', 1.1), (43, 24, 'peuplier', .95), (24.4, -30.6, 'arbre', 1), (-23, -26, 'arbre', 1.1), (92, -14.6, 'arbre', 1.1)): plante(k, x, z, e)
    for i in range(3):
        for j in range(3): plante('fruitier', 57.6 + i * 4.4, -31.6 + j * 4.6, R.uniform(.95, 1.15))
    l = ROUTES['grande']; n = normales(l)
    for i in range(20, 66, 7):      # poplars beside the harbour road
        for s in (-1, 1):
            x, z = l[i][0] + n[i][0] * 5.4 * s, l[i][1] + n[i][1] * 5.4 * s
            if libre(x, z, .8): plante('peuplier', x, z, R.uniform(.9, 1.15))
    for x, z in ((-20.2, -13.6), (-28.7, -12), (-20.8, 12.6), (-13.3, -14.9), (5, -16), (36, -7.2), (35, 6.6), (46.8, -20.2), (56, -11.6), (-33, 24), (-13, 28.4), (-2.5, 14.3), (5.9, 13.5), (-17.6, 30), (1.6, 30.4), (68, -24), (79, -24.6), (-54, -17), (-52.6, -6), (-41.2, 24)): libre(x, z, -.3) and plante('buisson', x, z, R.uniform(.8, 1.3), .5)
    # by the hundred
    for k, nb, dedans in (('arbre', 46, 1), ('buisson', 60, 1), ('arbre_loin', 190, 0), ('sapin', 22, 1), ('sapin_loin', 210, 0)):
        fait = essais = 0
        while fait < nb and essais < 9000:
            essais += 1; x, z = (R.uniform(-88, 110), R.uniform(-62, 60)) if dedans else (R.uniform(-150, 160), R.uniform(-150, 90))
            if not dedans and dans(x, z, CADRE, 0): continue
            if cote(x, z) < .085 or not libre(x, z, 1.6 if dedans else 1.0) or ecart(x, z, RIV) < 9: continue
            if dedans and dans(x, z, (-38, -44, 58, 32)): continue
            nord = z < -44 or x > 86; bois = noise.noise((x * .035, z * .035, 11 if 'sapin' in k else 5))
            if ('sapin' in k and not nord) or bois < (-.05 if nord else .04): continue
            if any(math.dist((x, z), (a[0], a[1])) < (2.6 if k != 'buisson' else 1.6) for n_ in ('arbre', 'arbre_loin', 'sapin', 'sapin_loin') for a in ARBRES[n_]): continue
            e = R.uniform(.85, 1.35) * (1.25 if not dedans else 1); plante(k, x, z, e, .5 if dedans else 0); fait += 1
    for k, nb in (('touffe', 760), ('fleur', 300)):
        fait = 0
        while fait < nb:
            x, z = R.uniform(-80, 104), R.uniform(-46, 40)
            if k == 'fleur' and noise.noise((x * .11, z * .11, 9)) < .12: continue
            if libre(x, z, .15) and (min(ecart(x, z, l) for l in ROUTES.values()) < 11): ARBRES[k].append((x, z, R.uniform(0, 6), R.uniform(.8, 1.5))); fait += 1


# ---------- where one can walk ----------
PAS = .5
def grille():
    """One figure for each half metre: 0 no way, 1 pavement and square, 2 lanes, 3 roadway, 4 grass."""
    x0, z0, x1, z1 = V['limites']; W, H = int((x1 - x0) / PAS), int((z1 - z0) / PAS); X, Z = np.meshgrid(x0 + (np.arange(W) + .5) * PAS, z0 + (np.arange(H) + .5) * PAS); g = np.full((H, W), 4, np.uint8); r = .36
    def loin(l):
        P = np.asarray(l)[::1]; d = np.full(X.shape, 1e9)
        for a, b in zip(P[:-1], P[1:]): v = b - a; t = np.clip(((X - a[0]) * v[0] + (Z - a[1]) * v[1]) / max((v ** 2).sum(), 1e-9), 0, 1); d = np.minimum(d, (X - a[0] - v[0] * t) ** 2 + (Z - a[1] - v[1] * t) ** 2)
        return np.sqrt(d)
    rect = lambda q, m=0: (X > q[0] - m) & (X < q[2] + m) & (Z > q[1] - m) & (Z < q[3] + m)
    L = {k: loin(l) for k, l in ROUTES.items()}; G = V['routes']
    for k, q in G.items(): g[L[k] < q['l'] / 2 + (q['t'] if k != 'grande' else 0)] = 1 if q['t'] else 2
    m = (X > -37) & (X < 47) & (L['grande'] < 4.45); g[m] = 1; g[rect(PLACE) | rect((-19, -36, 3, -29.4)) | rect((-17, 22, 1, 27)) | rect((-20, 33.4, 6, 36)) | rect((8.5, 2.8, 24, 5.4))] = 1; g[rect((47, -10.6, 56, -7.4)) | rect((66, -16.8, 89, -9))] = 2
    for k in ('grande', 'ecole', 'gare'): c = L[k] < G[k]['l'] / 2; g[c & (X > -37) & (X < 56)] = 3
    for x, z, a, w in PASSAGES: g[(abs(X - x) < (w / 2 + .3 if a == 0 else 1.2)) & (abs(Z - z) < (1.2 if a == 0 else w / 2 + .3))] = 1
    rv = loin(RIV); g[(rv < DR + .7) & ~((L['grande'] < 3.3))] = 0; g[(rv < DR + 2.6) & (L['grande'] >= 3.3) & (L['grande'] < 4.3)] = 0
    ra = loin(RAIL); g[(ra < 1.3) & ~(L['grande'] < 3)] = 0
    for B in BAT:
        a = math.radians(B['a']); u = (X - B['c'][0]) * math.cos(a) - (Z - B['c'][1]) * math.sin(a); v = (X - B['c'][0]) * math.sin(a) + (Z - B['c'][1]) * math.cos(a); dev = {'ecole': 1.3, 'mairie': 1.3, 'gare': .5, 'pompiers': 0}.get(B['genre'], .1)
        g[(abs(u) < B['l'] / 2 + r) & (v > -B['p'] / 2 - r) & (v < B['p'] / 2 + r + (dev * (abs(u) < 3.2)))] = 0
        if B['genre'] == 'pompiers': g[(u > 1.4) & (u < 6) & (v > 0) & (v < 9.2)] = 0 if False else g[(u > 1.4) & (u < 6) & (v > 0) & (v < 9.2)]
        if B['genre'] == 'moulin': g[(u > -6.4) & (u < 0) & (abs(v) < 4)] = 0
    for x, z, q in DURS: g[(X - x) ** 2 + (Z - z) ** 2 < (q + r * .8) ** 2] = 0
    q = CHAMP; g[rect((q[0] - 1.2, q[1] - 1.0, q[2] + 1.2, q[3] + 1.2)) & ~rect((57.4, 2, 62.6, q[1] + 4.6))] = 0; g[rect((57.4, 4, 62.6, q[1] + 4.6))] = 2; g[rect(POTAGER, .6)] = 0; g[rect(PRE, .3)] = 0
    for a, b in (((-20, -29.6), (-10.6, -29.6)), ((-5.4, -29.6), (4, -29.6)), ((-20, -29.6), (-20, -36)), ((4, -29.6), (4, -36))): g[(X > min(a[0], b[0]) - .3) & (X < max(a[0], b[0]) + .3) & (Z > min(a[1], b[1]) - .3) & (Z < max(a[1], b[1]) + .3)] = 0
    for B in BAT:      # gardens: their hedges stop the walker, the gate lets through
        if B['genre'] in ('maison', 'fermier'):
            a = math.radians(B['a']); u = (X - B['c'][0]) * math.cos(a) - (Z - B['c'][1]) * math.sin(a); v = (X - B['c'][0]) * math.sin(a) + (Z - B['c'][1]) * math.cos(a) - B['p'] / 2 - 1.3; g[(abs(v) < .45) & (abs(u) < B['l'] / 2 + .5) & (abs(u - B['porte'][0]) > .8)] = 0; k = (abs(u - B['porte'][0]) < .8) & (v > -1) & (v < 2); g[k & (g == 4)] = 1
    for S in ((-84, 47), (108, 40)): pass
    return g, W, H


# ---------- build ----------
dedans, dehors = terrain(); dit('ground'); surf = sol()
for B in BAT:
    en(B['c'][0], B['c'][1], B['a'])
    if GRIS: g = '#c9c9c9'; Bt.murs(K, g, B['l'], B['p'], B['h'], pignon=2.4, coins=False, socle=None); Bt.toit2(K, B['l'], B['p'], B['h'], 2.4, '#9a9a9a', n=1); Bt.porte(K, B['porte'][0], '#6f6f6f', y=-B['p'] / 2)
    else: Bt.GENRES[B['genre']](K, B)
rues(); campagne(); semer(); dit('village', len(K.m.f), 'big faces,', len(K.p.f), 'small ones')
O_SOL = dedans.objet('sol', False); O_LOIN = dehors.objet('loin', False); O_MURS = K.m.objet('murs', False); O_BAS = K.q.objet('bas'); O_PETITS = K.p.objet('petits'); sorte = surf.sortes; O_SURF = surf.objet('surf', False)
MOB = {n: w.objet('m_' + n, lisse=False) for n, w, _ in K.mobiles}; MOD = {n: f().objet('m_' + n, lisse=n in Mo.LISSES) for n, f in Mo.TOUT.items()}
for ob in list(MOD.values()): ob.hide_render = True
for n, w, m in K.mobiles: MOB[n].matrix_world = m
# trees stand in the scene to cast their shadows
for k in ('arbre', 'peuplier', 'sapin', 'fruitier', 'buisson', 'ble'):
    for x, z, a, e in ARBRES[k]:
        o = bpy.data.objects.new('i', MOD[k].data); bpy.context.scene.collection.objects.link(o); o.matrix_world = T(x, -z, 0, a) @ Matrix.Scale(e, 4)
A.lumiere(spp=SPP); O_SURF.hide_render = True

if 'rendu' in opt:      # a picture straight from Blender, to judge the shapes
    O_SURF.hide_render = False; s = bpy.context.scene; c = bpy.data.cameras.new('c'); c.lens = float(opt.get('lens', 26)); o = bpy.data.objects.new('c', c); s.collection.objects.link(o); s.camera = o
    for i, vue in enumerate(opt.get('vues', '-30,2.4,3>0,2.5,-2').split(';')):
        e, v = [Vector((lambda q: (q[0], -q[2], q[1]))([float(u) for u in w.split(',')])) for w in vue.split('>')]; o.location = e; o.rotation_euler = (v - e).to_track_quat('-Z', 'Y').to_euler()
        s.render.resolution_x, s.render.resolution_y = 960, 600; s.view_settings.view_transform = 'Standard'; s.cycles.use_denoising = True; s.render.filepath = opt['rendu'].replace('.png', '-%d.png' % i); bpy.ops.render.render(write_still=True); dit('picture', i)
    sys.exit()

# ---------- light ----------
def uv_plan(ob):
    me = ob.data; uv = me.uv_layers.new(name='UV'); lv = np.empty(len(me.loops), dtype=np.int64); me.loops.foreach_get('vertex_index', lv); co = np.empty(len(me.vertices) * 3); me.vertices.foreach_get('co', co); co = co.reshape(-1, 3)[lv]
    u = np.stack([(co[:, 0] - CADRE[0]) / (CADRE[2] - CADRE[0]), 1 - (-co[:, 1] - CADRE[1]) / (CADRE[3] - CADRE[1])], 1).astype(np.float32); uv.data.foreach_set('uv', u.ravel()); return u


def coins(ob, couche='Col'): a = np.empty(len(ob.data.loops) * 4, dtype=np.float32); ob.data.color_attributes[couche].data.foreach_get('color', a); return a.reshape(-1, 4)[:, :3]


OMBRE = .5      # the least light, where the sun gives about 1.2
SORTIE = os.path.join(ICI, '../modeles'); os.makedirs(SORTIE, exist_ok=True)
pont = Tas(); [pont.face([(x, -3.4, .04), (x + 1.4, -3.4, .04), (x + 1.4, 3.4, .04), (x, 3.4, .04)], BIT) for x in [32.2 + 1.36 * i for i in range(10)]]; O_PONT = pont.objet('pont', False); uv_plan(O_PONT); O_PONT.hide_render = True
uv_plan(O_SOL); L, H = (1024, 640) if 'vite' in opt else (2048, 1280); O_BAS.hide_render = True; im, lum0 = A.cuire_image(O_SOL, L, H); O_PONT.hide_render = False; im, _ = A.cuire_image(O_PONT, L, H, 2, lum0); O_PONT.hide_render = True; O_BAS.hide_render = False; A.image(A.plancher(im, .4), os.path.join(SORTIE, 'lumiere-sol.webp'), ECH, .8); dit('light on the ground, middle', np.median(im), 'max', np.percentile(im, 99))
A.terne(O_SOL); A.terne(O_SURF, .8); O_SURF.hide_render = False; O_MURS.data.uv_layers.new(name='UV'); A.seul(O_MURS); bpy.ops.object.mode_set(mode='EDIT'); bpy.ops.mesh.select_all(action='SELECT'); bpy.ops.uv.lightmap_pack(PREF_CONTEXT='ALL_FACES', PREF_PACK_IN_ONE=True, PREF_NEW_UVLAYER=False, PREF_BOX_DIV=24, PREF_MARGIN_DIV=.25); bpy.ops.object.mode_set(mode='OBJECT')
n = 1024; im, _ = A.cuire_image(O_MURS, n, n, 8); A.image(A.plancher(im, OMBRE), os.path.join(SORTIE, 'lumiere-murs.webp'), ECH, .7); dit('light on the walls')
lum = A.cuire_coins(O_PETITS); lumb = A.cuire_coins(O_BAS); dit('light on the small things', np.median(lum))

# ---------- write ----------
F = A.Fichier(); racine = lambda a: np.sqrt(np.clip(a, 0, 1))
F.piece('sol', O_SOL.data, racine(coins(O_SOL))); F.piece('loin', O_LOIN.data, racine(coins(O_LOIN)))
al = np.empty(len(O_SURF.data.loops), np.float32)
for p in O_SURF.data.polygons: al[p.loop_start:p.loop_start + p.loop_total] = sorte[p.index] / 255 if len(sorte) == len(O_SURF.data.polygons) else 1
F.piece('surf', O_SURF.data, racine(coins(O_SURF)), alpha=al)
uv = np.empty(len(O_MURS.data.loops) * 2, np.float32); O_MURS.data.uv_layers['UV'].data.foreach_get('uv', uv); F.piece('murs', O_MURS.data, racine(coins(O_MURS)), uv=uv.reshape(-1, 2))
cp = racine(coins(O_PETITS) * A.plancher(lum, OMBRE) / ECH); bornes = [-1e9, -46, -21, 3, 25, 47, 68, 1e9]      # in slices from west to east, so that the camera can skip those behind it
for i in range(7): F.piece('petits%d' % i, O_PETITS.data, cp, tranche=bornes[i:i + 2], vue=lum.max(1))
F.piece('bas', O_BAS.data, racine(coins(O_BAS) * A.plancher(lumb, OMBRE) / ECH), vue=lumb.max(1))
FEUILLUS = ('arbre', 'arbre_loin', 'peuplier', 'sapin', 'sapin_loin', 'fruitier', 'buisson')
def ombre(ob, k=.42, nom=''):      # a soft shade towards the foot of what the page lights itself
    me = ob.data; lv = np.empty(len(me.loops), dtype=np.int64); me.loops.foreach_get('vertex_index', lv); co = np.empty(len(me.vertices) * 3); me.vertices.foreach_get('co', co); z = co.reshape(-1, 3)[lv][:, 2]; t = (z - z.min()) / max(z.max() - z.min(), 1e-6); return (1 - k + k * np.clip(t * 1.5, 0, 1))[:, None] * (np.array([.92, .92, .8]) + np.array([.3, .2, .05]) * t[:, None] if nom in FEUILLUS else 1)
for n, ob in MOD.items(): F.piece('m_' + n, ob.data, racine(coins(ob) * ombre(ob, .15 if n == 'nuage' else .2 if n in FEUILLUS else .42, n)), normales=True)
for n, ob in MOB.items(): F.piece('m_' + n, ob.data, racine(coins(ob)), normales=True)
def place(m): p = m.to_translation(); d = m.to_3x3() @ Vector((0, -1, 0)); return [round(p.x, 3), round(p.z, 3), round(-p.y, 3), round(math.atan2(d.x, -d.y), 4)]      # x, y, z, the way it faces in the page
F.t.update(echelle=ECH, cadre=CADRE, sortes=SORTES, plantes={k: [round(v, 2) for a in l for v in a] for k, l in ARBRES.items()}, mobiles={n: place(m) for n, _, m in K.mobiles}, reperes={r['nom']: place(r['m']) + [r['r']] for r in K.reperes}, passages=PASSAGES, poteaux=[[round(x, 2), round(z, 2)] for x, z, r in DURS if r <= .25])
g, W, H = grille(); F.t['grille'] = {'l': W, 'h': H, 'pas': PAS, 'x': V['limites'][0], 'z': V['limites'][1], 'o': F.mets(g)}
o = F.ecrire(os.path.join(SORTIE, 'village.bin')); dit('written', o, 'bytes,', os.path.getsize(os.path.join(SORTIE, 'village.bin.gz')), 'squeezed')
for k, v in F.t['pieces'].items(): print('  %-16s %6d faces %6d points' % (k, v['i'] / 3, v['n']))
