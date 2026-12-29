"""The buildings of the village. Each one is drawn at the origin, its front towards -y, then placed by its address in plan.js.
K.m: big faces (walls), K.p: small ones. K.mob(nom, tas, where): a thing the page moves."""
import math, random
from mathutils import Matrix, Vector
from atelier import Tas, T, nuance, pi

BOIS, BOIS_F, PIERRE, PIERRE_F, BLANC, CREME = '#a9713f', '#6f4627', '#cfc4b0', '#a99d8a', '#fbf7ee', '#f6e9cf'
VERRE, VERRE_C, TUILE, TUILE2, ARDOISE = '#5d93b8', '#a9d3e6', '#c9573a', '#b9472f', '#5f7391'
ROUGE, JAUNE, BLEU, VERT, ORANGE, NOIR = '#d8412f', '#f5bd38', '#3d7fc4', '#4f9a4a', '#ee8a34', '#33343d'
FLEURS = ['#ef5a6f', '#ffd34f', '#f48fb1', '#ff8a4c', '#ffffff']


def pan(p, a, b, c, d, coul, n, ep=0.09, deb=0.0, pas=1.5, rng=random):
    """One side of a roof: a, b its low corners (left, right), c, d its high ones (right, left), in n rows of tiles."""
    a, b, c, d = map(Vector, (a, b, c, d)); no = (b - a).cross(d - a).normalized(); 
    for i in range(n):
        u, v = i / n, min(1, (i + 1.18) / n); k = 1 + rng.uniform(-0.05, 0.05); ct = nuance(coul, k)
        g0, d0, g1, d1 = a.lerp(d, u), b.lerp(c, u), a.lerp(d, v), b.lerp(c, v); long = (d0 - g0).length; m = max(1, round(long / pas))
        bas, haut = no * (ep * 1.15), no * (ep * 0.25)
        for j in range(m):
            s, t = j / m, (j + 1) / m; q0, q1, r1, r0 = g0.lerp(d0, s), g0.lerp(d0, t), g1.lerp(d1, t), g1.lerp(d1, s)
            p.face([q0 + bas, q1 + bas, r1 + haut, r0 + haut], ct); p.face([q0 - no * ep * .4, q1 - no * ep * .4, q1 + bas, q0 + bas], nuance(ct, .86))
        for x0, x1, s in ((g0, g1, 1), (d0, d1, -1)):
            q = [x0 - no * ep * .4, x0 + bas, x1 + haut, x1 - no * ep * .4]; p.face(q if s > 0 else q[::-1], nuance(ct, .9))
    p.face([a - no * ep * .4, d - no * ep * .4, c - no * ep * .4, b - no * ep * .4], nuance(coul, .55))      # its underside


def toit2(K, l, p, h, ht, coul, deb=0.5, x=0, y=0, n=7, cote='l', bois=BLANC, faite=True):
    """Roof with two sides. cote 'l': the gutter is along the front; 'p': the gable is on the front."""
    P = K.p; old = P.ici
    if cote == 'p':
        P.ici = old @ T(x, y, 0, pi / 2); l, p, x, y = p, l, 0, 0
    L, D = l / 2 + deb * .7, p / 2; pente = ht / D; e = D + deb; z0 = h - deb * pente
    pan(P, (x - L, y - e, z0), (x + L, y - e, z0), (x + L, y, h + ht), (x - L, y, h + ht), coul, n, rng=K.r); pan(P, (x + L, y + e, z0), (x - L, y + e, z0), (x - L, y, h + ht), (x + L, y, h + ht), coul, n, rng=K.r)
    if faite: P.boite(nuance(coul, .84), x, y, h + ht - .03, 2 * L + .1, .3, .17, rond=.05, coupe=2)
    a = math.atan2(ht, D); lon = math.hypot(e, e * pente)
    for sx in (-1, 1):
        for sy in (-1, 1):
            P.boite(bois, x + sx * (L - .05), y + sy * e / 2, (z0 + h + ht) / 2 - .2, .1, lon, .2, rx=-sy * a, coupe=2)
    P.ici = old


def toit4(K, l, p, h, ht, coul, deb=0.5, x=0, y=0, n=7, crete=0.0, z=None):
    """Roof with four sides; crete: length of the ridge."""
    L, D = l / 2 + deb, p / 2 + deb; z0 = h - deb * ht / (p / 2) * .6; c = crete / 2; P = K.p; w = .02
    A, B, C, E = (x - L, y - D, z0), (x + L, y - D, z0), (x + L, y + D, z0), (x - L, y + D, z0); F, G = (x - c - w, y, h + ht), (x + c + w, y, h + ht); H = .03
    pan(P, A, B, G, F, coul, n, rng=K.r); pan(P, C, E, F, G, coul, n, rng=K.r); pan(P, B, C, (x + c, y + H, h + ht), (x + c, y - H, h + ht), coul, n, rng=K.r); pan(P, E, A, (x - c, y - H, h + ht), (x - c, y + H, h + ht), coul, n, rng=K.r)
    for q, f in ((A, F), (B, G), (C, G), (E, F)): P.tube(nuance(coul, .84), Vector(q) + Vector((0, 0, .08)), Vector(f) + Vector((0, 0, .06)), .09, n=5)
    if crete: P.boite(nuance(coul, .84), x, y, h + ht - .05, crete + .2, .28, .16, rond=.05, coupe=2)


def murs(K, c, l, p, h, x=0, y=0, z=0, pignon=0, cote='l', socle=PIERRE, coins=True):
    """Four walls, the triangles under the roof (pignon: their height), a stone base and stone corners."""
    M = K.m; L, D = l / 2, p / 2; e = z + h
    for a, b in (((-L, -D), (L, -D)), ((L, -D), (L, D)), ((L, D), (-L, D)), ((-L, D), (-L, -D))):
        g = pignon and (a[0] == b[0]) == (cote == 'l'); pts = [(x + a[0], y + a[1], z), (x + b[0], y + b[1], z), (x + b[0], y + b[1], e)]
        if g: pts.append((x + (a[0] + b[0]) / 2, y + (a[1] + b[1]) / 2, e + pignon))
        M.face(pts + [(x + a[0], y + a[1], e)], c)
    if socle and not z:
        for a, b, lx, ly in ((0, -D, l + .12, .12), (0, D, l + .12, .12), (-L, 0, .12, p - .1), (L, 0, .12, p - .1)): K.p.boite(socle, x + a, y + b, 0, lx, ly, .5, coupe=1.6)
    if coins:
        for sx in (-1, 1):
            for sy in (-1, 1):
                for i in range(int((h - .6) / .62)):
                    k = .34 if i % 2 else .22; K.p.boite(nuance(PIERRE, 1.06), x + sx * (L - k / 2 + .03), y + sy * (D - .11 + .03), z + .55 + i * .62, k, .22, .4)


def fenetre(K, x, z, w=.95, h=1.25, y=0, volets=None, fleurs=False, cadre=BLANC, rz=0, croix=True):
    """A window on the front wall (y: where that wall is). rz turns it round the building."""
    P = K.p; old = P.ici; P.ici = old @ T(0, 0, 0, rz) @ T(x, y, z)
    for a, b, lx, lz in ((0, -.09, w + .22, .1), (0, h, w + .22, .1), (-w / 2 - .05, 0, .11, h), (w / 2 + .05, 0, .11, h)): P.boite(cadre, a, -.03, b, lx, .16, lz)
    P.boite(VERRE, 0, .02, 0, w, .06, h); P.prisme(VERRE_C, [(-w * .42, h * .3), (-w * .1, h * .3), (w * .3, h * .92), (-w * .02, h * .92)], .02, y=-.02)
    if croix: P.boite(cadre, 0, -.03, 0, .06, .07, h); P.boite(cadre, 0, -.03, h * .56, w, .07, .06)
    P.boite(PIERRE, 0, -.12, -.19, w + .4, .32, .1)
    if volets:
        for s in (-1, 1):
            vx = s * (w / 2 + .1 + w * .26); P.boite(volets, vx, -.05, -.03, w * .52, .07, h + .06)
            for i in range(4): P.boite(nuance(volets, 1.14), vx, -.09, .1 + i * (h - .08) / 4, w * .4, .04, (h - .3) / 4 * .72)
    if fleurs:
        P.boite(BOIS_F, 0, -.24, -.12, w + .1, .24, .2, rond=.04)
        for i in range(4):
            fx = -w / 2 + .12 + i * (w - .24) / 3; P.boule(VERT, fx, -.24, .12, .13, 1, ez=.8); P.boule(K.r.choice(FLEURS), fx, -.3, .22, .085, 1)
    P.ici = old


def porte(K, x, c, w=1.05, h=2.05, y=0, cadre=BLANC, vitre=True, marche=True, rz=0, z=0, rond=False):
    P = K.p; old = P.ici; P.ici = old @ T(0, 0, 0, rz) @ T(x, y, z)
    for s in (-1, 1): P.boite(cadre, s * (w / 2 + .08), -.05, 0, .16, .22, h + .02)
    if rond: P.prisme(cadre, [((w / 2 + .16) * math.cos(a), h + (w / 2 + .16) * math.sin(a)) for a in [pi * i / 10 for i in range(11)]], .2, y=-.05); P.prisme(VERRE, [(w / 2 * .82 * math.cos(a), h + .06 + w / 2 * .82 * math.sin(a)) for a in [pi * i / 10 for i in range(11)]], .06, y=-.17)
    else: P.boite(cadre, 0, -.05, h, w + .36, .24, .18)
    P.boite(c, 0, -.02, 0, w, .1, h)
    if vitre: P.boite(VERRE, 0, -.07, h * .52, w * .62, .05, h * .38); P.boite(c, 0, -.09, h * .52, .05, .05, h * .38)
    for zz in ((.14,) if vitre else (.14, h * .52)): P.boite(nuance(c, 1.16), 0, -.08, zz, w * .62, .04, h * .3)
    P.boule(JAUNE, w * .38, -.13, h * .46, .06, 1)
    if marche: P.boite(PIERRE, 0, -.42, 0, w + .7, .7, .13, rond=.03)
    P.ici = old


def store(K, x, z, w, c1, c2=BLANC, av=1.15, y=0, chute=.55):
    """A striped awning, with a scalloped edge."""
    P = K.p; n = max(4, round(w / .42)) | 1; b = w / n
    for i in range(n):
        c = c1 if i % 2 == 0 else c2; xa = x - w / 2 + i * b; P.face([(xa, y - av, z - chute), (xa + b, y - av, z - chute), (xa + b, y - .02, z), (xa, y - .02, z)], c); P.face([(xa, y - av + .02, z - chute - .02), (xa, y - .04, z - .03), (xa + b, y - .04, z - .03), (xa + b, y - av + .02, z - chute - .02)], nuance(c, .8))
        P.prisme(c, [(0, 0), (0, -.16), (b * .25, -.24), (b * .75, -.24), (b, -.16), (b, 0)], .03, x=xa, y=y - av, z=z - chute)


def vitrine(K, x, w, h=1.7, z=.55, y=0, c=BOIS, garnir=None):
    P = K.p; P.boite(c, x, y - .06, 0, w + .3, .2, z); P.boite(c, x, y - .06, z + h, w + .3, .2, .16)
    for s in (-1, 1): P.boite(c, x + s * (w / 2 + .07), y - .06, z, .14, .2, h)
    P.boite('#33506a', x, y + .03, z, w, .04, h); P.boite(nuance(c, 1.1), x, y - .1, z - .02, w + .3, .34, .08)
    if garnir:
        n = int(w / .42)
        for e in range(2):
            P.boite(nuance(BOIS, 1.2), x, y - .06, z + .12 + e * .7, w, .16, .05)
            for i in range(n): garnir(P, x - w / 2 + .25 + i * (w - .5) / max(1, n - 1), y - .1, z + .18 + e * .7, i + e * 3)


def pain(P, x, y, z, i):
    if i % 3 == 0:      # a round loaf, floury cuts on its crust
        P.boule('#cf8038', x, y, z + .13, .19, 2, ey=.7, ez=.72); [P.boite('#fbe3b4', x + k * .085, y - (.115 if k == 0 else .09), z + (.13 if k == 0 else .12), .026, .05, .11, ry=.3, rx=-.55) for k in (-1, 0, 1)]
    elif i % 3 == 1:
        for k in (-1, 0, 1): P.boite('#dd9a4a', x + k * .09, y, z, .075, .1, .46, ry=k * .12, rond=.03)
    else: P.boule('#dc9440', x, y, z + .11, .13, 2, ex=1.6, ey=.8, ez=.85); [P.boite('#fbe3b4', x + k * .1, y - .085, z + .1, .024, .05, .1, ry=.7, rx=-.5) for k in (-1, 0, 1)]


def fruit(P, x, y, z, i): P.boule(['#e2492f', '#f39a2c', '#7bb441', '#f2cf3f', '#8f4a9a'][i % 5], x, y, z + .12, .13, 1)


def colis(P, x, y, z, i): P.boite(['#c99a5e', '#f5e6c4', '#d8b27a'][i % 3], x, y, z, .28, .14, .2 + .06 * (i % 2)); P.boite(ROUGE, x, y, z, .04, .15, .2 + .06 * (i % 2) + .004)


def ecriteau(K, s, x, z, w, c, ce=BLANC, y=0, t=.52, h=.7):
    P = K.p; P.boite(nuance(c, .8), x, y - .05, z, w + .12, .1, h + .12, rond=.03); P.boite(c, x, y - .09, z + .06, w, .1, h, rond=.03); P.texte(ce, s, x, y - .15, z + .06 + h / 2, t)


def pendante(K, x, z, motif, c, y=0):
    """A sign hanging from an iron arm, square to the wall: read from the street, both ways, without letters."""
    P = K.p; P.tube(NOIR, (x, y, z), (x, y - 1.05, z), .035); P.tube(NOIR, (x, y, z - .5), (x, y - .55, z), .025); old = P.ici
    P.cyl(c, x, y - .68, z - .56, .48, .1, 18, ry=pi / 2); P.cyl(BLANC, x, y - .68, z - .56, .4, .13, 18, ry=pi / 2)
    for s in (-1, 1): P.ici = old @ T(x + s * .08, y - .68, z - .51, s * pi / 2); motif(P)
    P.ici = old


def m_pain(P): P.boule('#c87f35', 0, 0, 0, .28, 1, ey=.25, ez=.62); [P.boite('#f0c98a', k * .13, -.06, -.1, .035, .04, .2, ry=.35) for k in (-1, 0, 1)]
def m_pizza(P): P.prisme('#d98b3a', [(0, -.28), (.26, .2), (-.26, .2)], .07); P.prisme('#f6cf56', [(0, -.2), (.2, .14), (-.2, .14)], .09); [P.boule(ROUGE, a, -.05, b, .05, 1) for a, b in ((-.07, .06), (.08, .05), (0, -.07))]
def m_lettre(P): P.boite('#ffe9a8', 0, 0, -.17, .5, .05, .34); P.prisme('#e0a92c', [(-.25, .17), (0, -.02), (.25, .17)], .07)
def m_croix(P): P.boite(VERT, 0, 0, -.25, .17, .07, .5); P.boite(VERT, 0, 0, -.085, .5, .07, .17)
def m_panier(P): P.prisme('#c07a38', [(-.17, -.24), (.17, -.24), (.25, .03), (-.25, .03)], .07); [P.boule(c, a, 0, .07, .09, 1) for a, c in ((-.13, ROUGE), (.02, ORANGE), (.15, '#7bb441'))]


def cheminee(K, x, y, z, h=1.3, c='#b9674a'): K.p.boite(c, x, y, z, .62, .62, h, rond=.03); K.p.boite(PIERRE, x, y, z + h, .8, .8, .12); K.p.cyl('#c97a55', x, y, z + h + .12, .17, .3, 8)


def horloge(K, x, y, z, r, nom=None, rz=0):
    """A clock face; with nom, the page moves its hands to the real time."""
    P = K.p; old = P.ici; P.ici = old @ T(x, y, z, rz); P.cyl(nuance(PIERRE, .9), 0, 0, -.06, r * 1.16, .12, 24, rx=pi / 2); P.cyl(BLANC, 0, -.05, -.06, r, .12, 24, rx=pi / 2)
    for i in range(12): a = i * pi / 6; P.boite(NOIR, r * .68 * math.sin(a), -.12, r * .68 * math.cos(a) - r * .09, .05 if i % 3 else .08, .03, r * .18, ry=a)
    if nom: K.reperes.append({'nom': nom, 'm': P.ici.copy(), 'r': r})
    P.ici = old


def barriere(P, a, b, c=BLANC, h=.85, pas=.32):
    a, b = Vector(a), Vector(b); d = b - a; L = d.length; n = max(1, round(L / pas)); rz = math.atan2(d.y, d.x)
    for z in (.25, .58): P.boite(nuance(c, .95), *((a + b) / 2)[:2], z * h, L, .05, .09, rz=rz, coupe=2)
    for i in range(n + 1): q = a.lerp(b, i / n); P.prisme(c, [(-.07, 0), (.07, 0), (.07, h * .86), (0, h), (-.07, h * .86)], .05, x=q.x, y=q.y, rz=rz)


def haie(P, a, b, h=.8, e=.55):
    a, b = Vector(a), Vector(b); d = b - a; n = max(1, round(d.length / .8)); rz = math.atan2(d.y, d.x)
    for i in range(n): q = a.lerp(b, (i + .5) / n); P.boite(nuance('#5da24b', 1 + .07 * math.sin(i * 2.4 + a.x)), q.x, q.y, 0, d.length / n + .06, e, h * (1 + .06 * math.sin(i * 3.1)), rz=rz, rond=.2, seg=2)


# ---------- one function for each kind ----------
MAISONS = [('#f7cf67', TUILE, '#3f8f8a', '#2f6f86'), ('#f0a79a', '#a9513f', '#5d86b5', '#b5473d'), ('#a9cfe0', TUILE2, BLANC, '#d8703a'), ('#f3e3c0', TUILE, '#7a9f4e', '#4f7f3b'), ('#e8b483', '#8f4a3c', '#f6e9cf', '#7a4a2b'), ('#d9e3b6', TUILE2, '#c9603f', '#8f3f34'), ('#f6e4d2', ARDOISE, '#4d78a8', '#33567f')]


def maison(K, B):
    l, p, h, (mur, toit, vol, por) = B['l'], B['p'], B['h'], MAISONS[B['teinte']]; f = -p / 2; ht = 2.7; px = B['porte'][0]; hauts = h > 4
    murs(K, mur, l, p, h, pignon=ht); toit2(K, l, p, h, ht, toit); cheminee(K, -px * 2, .9, h + ht * .45, 1.9); porte(K, px, por, y=f)
    K.p.boite(toit, px, f - .5, 2.42, 1.9, 1.1, .1, rx=.32); [K.p.boite(BOIS, px + s * .78, f - .3, 2.0, .09, .5, .09, rx=.75) for s in (-1, 1)]
    ox = -px * 1.75; fenetre(K, ox, .95, 1.15, 1.2, f, vol, True)
    if hauts: [fenetre(K, x, 3.05, .95, 1.15, f, vol, x == -px * 1.75) for x in (px * 1.6, ox)]
    else:      # low house: a dormer window in the roof
        o = K.p.ici, K.m.ici; K.p.ici = K.m.ici = o[0] @ T(0, f * .42, h - .1); murs(K, mur, 1.6, 1.6, 1.5, pignon=.8, cote='p', socle=None, coins=False); toit2(K, 1.6, 1.6, 1.5, .8, toit, .22, n=4, cote='p'); fenetre(K, 0, .55, .8, .85, -.8); K.p.ici, K.m.ici = o
    for s, a in ((-1, -pi / 2), (1, pi / 2)):
        fenetre(K, .9, .95, .95, 1.2, -l / 2, vol, rz=a)
        if hauts: fenetre(K, -.6, 3.05, .95, 1.15, -l / 2, vol, rz=a); fenetre(K, 0, h + .55, .55, .6, -l / 2, rz=a, croix=False)
    fenetre(K, -1.4, .95, 1, 1.2, -p / 2, vol, rz=pi); porte(K, 1.5, por, y=-p / 2, rz=pi, marche=True)
    # the little garden: hedge, gate, letter box
    P = K.p; y0 = f - (B.get('jardin') or 1.3)
    if B.get('jardin', 1):
        for a, b in (((-l / 2 - .3, y0), (px - 1, y0)), ((px + 1, y0), (l / 2 + .3, y0))): (barriere if B['teinte'] % 2 else haie)(P, a + (0,), b + (0,))
    P.boite(ROUGE if B['teinte'] % 2 else BLEU, px + 1.05, y0 - .5, .8, .34, .24, .3, rond=.05); P.boite(BLANC, px + 1.05, y0 - .625, 1.0, .2, .02, .035); P.cyl(BOIS_F, px + 1.05, y0 - .5, 0, .045, .82, 6)


def ecole(K, B):
    l, p, h = B['l'], B['p'], B['h']; f = -p / 2; c = '#f4d58d'; W = 5.4
    murs(K, c, l, p, h, pignon=2.9); toit2(K, l, p, h, 2.9, TUILE, n=8)
    o = K.p.ici, K.m.ici; K.p.ici = K.m.ici = o[0] @ T(0, f - .3, 0)      # the middle part, a gable with the bell
    murs(K, '#fbe7b8', W, 1.6, h + .5, pignon=2.2, cote='p', socle=PIERRE); toit2(K, W, 3.2, h + .5, 2.2, TUILE, .4, y=.6, n=7, cote='p'); K.p.ici, K.m.ici = o
    y = f - 1.1; porte(K, 0, '#2f7f86', 1.9, 2.25, y, rond=True); ecriteau(K, 'ÉCOLE', 0, 3.75, 3.1, '#2f7f86', y=y, t=.66, h=.78); horloge(K, 0, y - .16, h + .75, .55, 'h_ecole')
    # the bell on the ridge
    z = h + 2.9; [K.p.boite(BLANC, a, b, z - .3, .13, .13, 1.45) for a in (-.45, .45) for b in (-.45, .45)]; K.p.boite(BLANC, 0, 0, z - .35, 1.2, 1.2, .3); toit4(K, 1.0, 1.0, z + 1.15, .9, ARDOISE, .25, n=4)
    K.p.lathe('#e3b23c', [(.3, 0), (.26, .08), (.18, .3), (.1, .42), (.02, .46)], 0, 0, z + .45)
    for s in (-1, 1):
        for i in range(3):
            for e in (0, 1): fenetre(K, s * (3.7 + i * 1.95), .9 + e * 2.45, 1.25, 1.45, f, cadre='#2f7f86' if e == 0 else BLANC, fleurs=e == 0 and i == 1)
        for yy in (-2, 1.6):
            for e in (0, 1): fenetre(K, yy, .9 + e * 2.45, 1.1, 1.4, -l / 2, rz=s * pi / 2)
    for i in range(6): fenetre(K, -7.5 + i * 3, 2.9, 1.2, 1.4, f, rz=pi); fenetre(K, -7.5 + i * 3, .8, 1.2, 1.4, f, rz=pi)
    # children's drawings on the ground-floor windows
    for i, q in enumerate(FLEURS[:4]): K.p.boule(q, (-1 if i < 2 else 1) * (3.5 + i % 2 * 1.95), f - .05, 1.35, .16, 1, ey=.15)


def mairie(K, B):
    l, p, h = B['l'], B['p'], B['h']; f = -p / 2; P = K.p; c = '#f3ead8'
    murs(K, c, l, p, h); toit4(K, l, p, h, 3.0, ARDOISE, .55, n=8, crete=l - p + 1); P.boite(PIERRE, 0, f - .02, 3.02, l + .1, .14, .16, coupe=2); P.boite(BLANC, 0, 0, h - .22, l + .5, p + .5, .22, coupe=2)
    # the clock tower
    o = P.ici, K.m.ici; P.ici = K.m.ici = o[0] @ T(0, f + 1.3, 0); H = h + 3.5; murs(K, '#fbf4e4', 3.5, 3.4, H, socle=PIERRE); P.boite(BLANC, 0, 0, H - .1, 3.9, 3.8, .24, coupe=2); toit4(K, 3.5, 3.4, H + .1, 3.0, ARDOISE, .3, n=7)
    P.cyl('#e3b23c', 0, 0, H + 3.0, .05, 1.0, 6); P.boule('#e3b23c', 0, 0, H + 3.25, .16, 1); P.boite('#e3b23c', .22, 0, H + 3.62, .7, .04, .22)
    horloge(K, 0, -1.72, H - 1.45, 1.05, 'h_mairie'); [horloge(K, s * 1.77, 0, H - 1.45, .95, 'h_mairie%d' % s, s * pi / 2) for s in (-1, 1)]
    P.ici, K.m.ici = o; y = f - .42; porte(K, 0, '#3d5f93', 1.7, 2.35, y, rond=True); fenetre(K, 0, 4.35, 1.3, 1.5, y); ecriteau(K, 'MAIRIE', 0, 3.42, 2.9, '#3d5f93', y=y, t=.56, h=.62)
    for i, r in enumerate((3.6, 3.0, 2.4)): P.boite(nuance(PIERRE, 1.02 + .03 * i), 0, y - r / 3.2, i * .14, r + .8, r * .62, .14, rond=.03)
    for s in (-1, 1):
        for x in (2.98, 5.2): fenetre(K, s * x, .95, .92, 1.6, f, '#6f8fb8'); fenetre(K, s * x, 3.7, .92, 1.6, f, '#6f8fb8', x > 4)
        for yy in (-2, 0, 2): fenetre(K, yy, .95, 1.1, 1.6, -l / 2, rz=s * pi / 2); fenetre(K, yy, 3.7, 1.1, 1.6, -l / 2, rz=s * pi / 2)
    for i, cc in enumerate((BLEU, BLANC, ROUGE)): P.boite(cc, 2.15, y - .7 - i * .34 + .1, 4.35, .05, .34, .75)
    P.tube(NOIR, (2.15, y + .5, 4.0), (2.15, y - 1.6, 5.1), .035); P.cyl(NOIR, 2.15, y - 1.34, 4.2, .03, 1.0, 5)


def commerce(K, B, mur, toit, c, texte, motif, garnir, st, haut=2, vx=None, t=.5):
    """A shop: door, window full of goods, awning, name, hanging sign, and the home of the shopkeeper above."""
    l, p, h = B['l'], B['p'], B['h']; f = -p / 2; ht = 2.6; px = B['porte'][0]; murs(K, mur, l, p, h, pignon=ht); toit2(K, l, p, h, ht, toit); cheminee(K, l * .3, .8, h + ht * .5, 1.7)
    libre = [(-l / 2 + .5, px - .85), (px + .85, l / 2 - .5)]; g = [q for q in libre if q[1] - q[0] > 1.2]; porte(K, px, c, 1.15, 2.1, f, cadre=nuance(c, .8))
    for a, b in g: vitrine(K, (a + b) / 2, b - a - .3, y=f, c=c, garnir=garnir)
    a, b = max(g, key=lambda q: q[1] - q[0]); store(K, (a + b) / 2, 2.68, b - a + .1, st, y=f)
    ecriteau(K, texte, 0, 2.78, l * .8, c, y=f, t=t, h=.62); pendante(K, -l / 2 + .25, 4.55, motif, c, f)
    for i in range(haut + 1): fenetre(K, -l / 2 + 1.75 + i * (l - 3.3) / haut, 3.72, .9, 1.0, f, c, True)
    for s in (-1, 1): fenetre(K, .8, 1, 1, 1.2, -l / 2, c, rz=s * pi / 2); fenetre(K, -1.2, 3.4, .9, 1.05, -l / 2, c, rz=s * pi / 2); fenetre(K, 0, h + .55, .55, .6, -l / 2, rz=s * pi / 2, croix=False)
    [fenetre(K, x, z, .95, 1.1, f, c, rz=pi) for x in (-2, 2) for z in (1, 3.4)]


def boulangerie(K, B):
    commerce(K, B, '#f7dfb4', TUILE, '#b5652c', 'BOULANGERIE', m_pain, pain, ORANGE, t=.62); l, p = B['l'], B['p']; P = K.p
    # the bakehouse door gives on the main street (the left side seen from the square is the south side); its oven has a big round chimney
    o = P.ici, K.m.ici; P.ici = K.m.ici = o[0] @ T(0, 0, 0, pi / 2) @ T(1.0, -l / 2, 0); porte(K, 0, '#8a4f28', 1.35, 2.1, vitre=False); P.boite(TUILE, 0, -.55, 2.45, 2.3, 1.2, .1, rx=.3)
    for i, (x, y, z) in enumerate(((1.5, -.5, 0), (1.95, -.45, 0), (1.72, -.5, .42))): sac(P, x, y, z, .9)
    P.ici, K.m.ici = o; P.cyl('#b9674a', -1.6, 1.8, 4.9, .55, 3.6, 12); P.cyl(PIERRE, -1.6, 1.8, 8.5, .66, .18, 12); K.reperes.append({'nom': 'fumee', 'm': P.ici @ T(-1.6, 1.8, 8.8), 'r': 1})


def sac(P, x, y, z, k=1.0, c='#efe2c4'): P.lathe(c, [(r * k, h * k) for r, h in ((.2, 0), (.27, .07), (.28, .28), (.22, .44), (.09, .5), (.13, .6))], x, y, z, 9)


def pizzeria(K, B):
    commerce(K, B, '#f3c1a5', TUILE2, '#3f7f4a', 'PIZZERIA', m_pizza, None, ROUGE, t=.6)


def poste(K, B): commerce(K, B, '#f6e6b0', ARDOISE, '#e0a321', 'POSTE', m_lettre, colis, JAUNE, 1); P = K.p; f = -B['p'] / 2; P.boite('#f2b92c', 3.05, f - .55, .0, .62, .5, 1.3, rond=.08); P.boite(NOIR, 3.05, f - .81, .92, .4, .03, .07); P.boite(BLANC, 3.05, f - .81, .45, .36, .03, .26)


def docteur(K, B):
    l, p, h = B['l'], B['p'], B['h']; f = -p / 2; murs(K, '#f4f1ea', l, p, h); toit4(K, l, p, h, 2.5, '#4f9a8f', .5, n=7, crete=1.6); porte(K, 0, '#4f9a8f', 1.2, 2.1, f); pendante(K, -l / 2 + .25, 4.4, m_croix, VERT, f)
    P = K.p; P.boite(BLANC, 0, f - .06, 2.55, 1.15, .12, 1.15, rond=.04); P.boite(VERT, 0, f - .13, 2.68, .27, .06, .9); P.boite(VERT, 0, f - .13, 2.99, .9, .06, .27)
    for s in (-1, 1): fenetre(K, s * 2.3, .95, 1.2, 1.2, f, '#8cc7b8', True); fenetre(K, s * 2.3, 3.0, 1.1, 1.05, f, '#8cc7b8'); [fenetre(K, y, z, 1, 1.1, -l / 2, '#8cc7b8', rz=s * pi / 2) for y in (-1.4, 1.4) for z in (.95, 3.0)]
    [fenetre(K, x, z, 1, 1.1, f, '#8cc7b8', rz=pi) for x in (-2, 2) for z in (.95, 3.0)]


def epicerie(K, B):
    commerce(K, B, '#cfe0b0', TUILE, '#4c8a45', 'ÉPICERIE', m_panier, fruit, VERT, t=.6); P = K.p; f = -B['p'] / 2
    for s in (-1, 1):      # crates of fruit on the pavement
        for i in range(3):
            x = s * (1.75 + i * .72); P.boite(BOIS, x, f - .72, .35, .64, .5, .22, rx=.25); P.boite(BOIS_F, x, f - .6, 0, .6, .3, .36)
            for k in range(6): P.boule(['#e2492f', '#f39a2c', '#7bb441', '#f2cf3f', '#d8703a', '#8f4a9a'][i + (s > 0) * 3], x - .2 + (k % 3) * .2, f - .82 + (k // 3) * .2, .62 + (k // 3) * .05, .1, 1)


def pompiers(K, B):
    l, p, h = B['l'], B['p'], B['h']; f = -p / 2; P = K.p; murs(K, '#e9d9c3', l, p, h); P.boite(BLANC, 0, 0, h - .2, l + .3, p + .3, .25, coupe=2); toit4(K, l, p, h, 2.6, '#a9513f', .5, n=8, crete=3)
    for x in (-3.7, .2):      # the two big doors; the left one is open on the engine
        [P.boite(BLANC, x + s * 1.7, f - .05, 0, .2, .24, 3.5) for s in (-1, 1)]; P.boite(BLANC, x, f - .05, 3.4, 3.6, .24, .2)
        if x > 0:
            P.boite(ROUGE, x, f + .02, 0, 3.2, .1, 3.4); [P.boite(nuance(ROUGE, 1.14), x, f - .05, .15 + i * .82, 3.0, .05, .68) for i in (0, 1, 3)]; [P.boite(VERRE_C, x - 1.05 + i * 1.05, f - .06, 1.86, .85, .06, .55) for i in range(3)]
        else: P.boite('#3b3a42', x, f + .01, 0, 3.2, .04, 3.4); P.boite(ROUGE, x, f - .04, 3.05, 3.2, .12, .35)
    ecriteau(K, 'POMPIERS', -1.75, 3.82, 5.2, ROUGE, y=f, t=.66, h=.76); porte(K, 4.4, '#8f2f26', 1.1, 2.1, f); fenetre(K, 4.4, 3.2, 1.1, 1.05, f)
    camion(P, -3.7, f - .35)
    # the tower where the hoses dry
    o = P.ici, K.m.ici; P.ici = K.m.ici = o[0] @ T(l / 2 - 1.6, p / 2 - 1.6, 0); murs(K, '#d9694a', 2.6, 2.6, 9, coins=False); toit4(K, 2.6, 2.6, 9, 1.6, ARDOISE, .35, n=5); [fenetre(K, 0, z, .8, 1.1, -1.3, rz=a) for z in (5.6, 7.4) for a in (0, pi / 2, -pi / 2, pi)]; P.ici, K.m.ici = o
    for s in (-1, 1): [fenetre(K, y, 1.2, 1.2, 1.3, -l / 2, rz=s * pi / 2) for y in (-2.6, 0)]
    [fenetre(K, x, 1.2, 1.3, 1.3, f, rz=pi) for x in (-1.4, 1.2, 3.8)]


def roue_v(P, x, y, r=.45, e=.32): P.cyl('#2f3038', x, y, r - e / 2, r, e, 14, ry=pi / 2); P.cyl('#c9ccd2', x, y, r - e / 2 - .01, r * .5, e + .04, 10, ry=pi / 2)


def camion(P, x, y):      # nose towards the street
    P.boite(ROUGE, x, y + .6, .5, 2.1, 3.4, 1.5, rond=.12); P.boite(nuance(ROUGE, 1.06), x, y - 1.75, .5, 2.1, 1.5, 1.75, rond=.18); P.boite(VERRE_C, x, y - 2.48, 1.35, 1.75, .12, .65, rond=.04); [P.boite(VERRE, x + s * 1.02, y - 1.8, 1.35, .08, .8, .6) for s in (-1, 1)]
    P.boite(BLANC, x, y + .3, .95, 2.14, 4.0, .16); P.boite(BLANC, x, y - 2.5, .5, 1.9, .2, .26, rond=.05); [P.cyl('#ffe58a', x + s * .72, y - 2.52, .84, .15, .1, 10, rx=pi / 2) for s in (-1, 1)]; [P.boite('#3d8fe0', x + s * .6, y - 1.6, 2.25, .4, .3, .2, rond=.06) for s in (-1, 1)]
    for s in (-1, 1): P.boite('#d5d8dd', x + s * .36, y + .4, 2.18, .08, 3.6, .1)
    for i in range(8): P.boite('#d5d8dd', x, y - 1.2 + i * .45, 2.2, .72, .07, .07)
    for a in (-1.6, 1.5): [roue_v(P, x + s * .98, y + a) for s in (-1, 1)]


def gare(K, B):
    l, p, h = B['l'], B['p'], B['h']; f = -p / 2; P = K.p; murs(K, '#f0cfa8', l, p, h, pignon=2.4); toit2(K, l, p, h, 2.4, ARDOISE, n=6)
    o = P.ici, K.m.ici; P.ici = K.m.ici = o[0]; murs(K, '#f8e3c4', 5.2, p + .8, h + 1.6, pignon=1.8, cote='p'); toit2(K, 5.2, p + .8, h + 1.6, 1.8, ARDOISE, .4, n=6, cote='p')
    for a in (0, pi):
        P.ici = K.m.ici = o[0] @ T(0, 0, 0, a); y = f - .4; porte(K, 0, '#7a3f34', 1.9, 2.3, y, rond=True); ecriteau(K, 'GARE', 0, 3.6, 2.7, '#7a3f34', y=y, t=.62, h=.7); horloge(K, 0, y - .16, 5.35, .62, 'h_gare%d' % (a > 1))
        for s in (-1, 1): [fenetre(K, s * x, .95, .95, 1.6, f, '#b0705a') for x in (4, 6.3)]; [fenetre(K, s * x, 3.05, 1.0, 1.0, f) for x in (4, 6.3)]
    P.ici, K.m.ici = o
    # the platform side: a glass roof on iron posts
    for x in (-7, -3.6, 3.6, 7): P.cyl('#4b6a5e', x, p / 2 + 3.0, 0, .08, 2.9, 8)
    P.boite('#4b6a5e', 0, p / 2 + 3.0, 2.85, 15.4, .16, .16, coupe=2); P.boite('#9fc6cf', 0, p / 2 + 1.75, 3.05, 15.4, 3.4, .08, rx=-.1, coupe=2)


def grille(P, c, x, y, z, w, h, e=.09, n=3):      # a lattice mast, standing
    for a in (-1, 1):
        for b in (-1, 1): P.boite(c, x + a * w / 2, y + b * w / 2, z, e, e, h, coupe=3)
    k = int(h / w)
    for i in range(k):
        for s in (-1, 1): P.tube(c, (x - w / 2, y + s * w / 2, z + i * h / k), (x + w / 2, y + s * w / 2, z + (i + 1) * h / k), .035, n=4); P.tube(c, (x + s * w / 2, y - w / 2, z + (i + 1) * h / k), (x + s * w / 2, y + w / 2, z + i * h / k), .035, n=4)


def chantier(K, B):
    l, p = B['l'], B['p']; P = K.p; f = -p / 2; g = '#c9c4ba'
    P.boite(g, .8, 1.8, 0, 7, 6, .3, coupe=1.5); q = K.r
    # brick walls half built, higher at the back
    for x0, y0, x1, y1, hh in ((-2.6, 4.7, 4.2, 4.7, 9), (-2.6, -1.1, -2.6, 4.7, 6), (4.2, -1.1, 4.2, 4.7, 4), (-2.6, -1.1, -.6, -1.1, 4), (1.6, -1.1, 4.2, -1.1, 2)):
        L = math.hypot(x1 - x0, y1 - y0); rz = math.atan2(y1 - y0, x1 - x0); n = round(L / .62)
        for r in range(hh):
            for i in range(n):
                if r == hh - 1 and i % 5 > 2: continue
                u = (i + (.5 if r % 2 else .2)) / n; P.boite(nuance('#d2714c', q.uniform(.9, 1.1)), x0 + (x1 - x0) * u, y0 + (y1 - y0) * u, .3 + r * .3, .58, .3, .27, rz=rz)
    for x in (-3.4, -.9, 1.6, 4.1):      # scaffolding behind
        P.cyl('#8d949e', x, 5.4, 0, .05, 4.6, 6); [P.boite(BOIS, x + 1.25 if x < 4 else x - 1.25, 5.45, z, 2.6, .7, .07) for z in (1.6, 3.2)]
    grue = Tas(); c = JAUNE; grille(P, c, -3.9, .8, .4, .8, 9.2); P.boite(g, -3.9, .8, 0, 2.2, 2.2, .45, rond=.05)
    grue.boite(c, 0, 0, -.1, 1.1, 1.1, .5); grue.boite(BLANC, .75, -.1, .35, .9, .9, 1.0, rond=.08); grue.boite(VERRE_C, 1.18, -.1, .7, .1, .7, .5)
    for s in (-1, 1): grue.boite(c, 3.4, s * .28, 1.35, 11, .09, .09)
    grue.boite(c, 3.4, 0, 1.95, 11, .09, .09)
    for i in range(14): xx = -2 + i * .78; [grue.tube(c, (xx, s * .28, 1.4), (xx + .39, 0, 1.98), .03, n=4) for s in (-1, 1)]; [grue.tube(c, (xx + .39, 0, 1.98), (xx + .78, s * .28, 1.4), .03, n=4) for s in (-1, 1)]
    grue.boite('#8f8a82', -1.7, 0, .7, .9, .8, .7); grue.boite(NOIR, 6.6, 0, 1.2, .5, .6, .15); grue.cyl(NOIR, 6.6, 0, -3.0, .02, 4.2, 4); grue.boite('#d2714c', 6.6, 0, -3.7, .9, .6, .5); grue.boite(BOIS, 6.6, 0, -3.8, 1.1, .8, .1); grue.tube(NOIR, (6.6, 0, -2.6), (6.2, 0, -3.2), .015, n=4); grue.tube(NOIR, (6.6, 0, -2.6), (7.0, 0, -3.2), .015, n=4)
    K.mob('grue', grue, T(-3.9, .8, 9.6))
    # fence with a way in, bricks, sand, barrow, notice board
    for a, b in (((-5, f), (-1.6, f)), ((1.6, f), (5, f)), ((5, f), (5, p / 2)), ((-5, f), (-5, p / 2))):
        d = Vector(b) - Vector(a); n = max(1, round(d.length / 1.7)); rz = math.atan2(d.y, d.x)
        for i in range(n):
            m = Vector(a) + d * ((i + .5) / n); L = d.length / n
            for k in range(6): P.boite(ORANGE if k % 2 else BLANC, m.x + math.cos(rz) * L * ((k + .5) / 6 - .5), m.y + math.sin(rz) * L * ((k + .5) / 6 - .5), .55, L / 6, .06, .34, rz=rz)
            [P.boite('#8d949e', m.x + math.cos(rz) * L * s * .42, m.y + math.sin(rz) * L * s * .42, 0, .07, .3, .95, rz=rz) for s in (-1, 1)]
    P.cyl('#e6c887', 3.2, -3.6, 0, 1.1, .8, 12, .15); [P.boite('#d2714c', -3.2 + i % 3 * .6, -3.4 + (i // 3) % 2 * .34, (i // 6) * .27, .56, .3, .25) for i in range(15)]
    P.boite(BLANC, 2.6, f - .12, 1.05, 1.3, .08, .95, rond=.03); P.prisme(JAUNE, [(-.4, 1.15), (.4, 1.15), (0, 1.85)], .1, x=2.6, y=f - .15); P.boite(NOIR, 2.6, f - .22, 1.38, .08, .05, .22); P.boite(NOIR, 2.6, f - .22, 1.25, .08, .05, .07)


def moulin(K, B):
    l, p, h = B['l'], B['p'], B['h']; f = -p / 2; P = K.p; M = K.m
    murs(K, '#d3c7b4', l, p, 3, coins=True); murs(K, '#f4e6cb', l + .3, p + .3, h - 3, z=3, pignon=2.9, coins=False, socle=None); toit2(K, l + .3, p + .3, h, 2.9, '#8d5a3a', .5, n=8)
    for y in (f - .16, -f + .16):      # timber frame of the upper floor
        P.boite(BOIS_F, 0, y, 2.92, l + .5, .16, .22, coupe=2); P.boite(BOIS_F, 0, y, h - .3, l + .4, .14, .18, coupe=2)
        for i in range(6): P.boite(BOIS_F, -l / 2 + i * l / 5, y, 3.1, .17, .12, h - 3.3)
        for s in (-1, 1): P.boite(BOIS_F, s * l * .4, y - .01, 3.1, .13, .1, h - 3, ry=s * .5)
    for s in (-1, 1):
        x = s * (l / 2 + .17); P.boite(BOIS_F, x, 0, 2.92, .16, p + .4, .22, coupe=2); P.boite(BOIS_F, x, 0, h - .1, .14, p + .3, .18, coupe=2); [P.boite(BOIS_F, x, -p / 2 + i * p / 4, 3.1, .12, .17, h - 3.1 + (1.3 if i in (1, 3) else 2.6 if i == 2 else 0)) for i in range(5)]
    porte(K, .4, '#7a4a2b', 1.3, 2.1, f, vitre=False); fenetre(K, 2.6, .95, .95, 1.1, f, '#4f7f8f', True); fenetre(K, -2.2, .95, .95, 1.1, f, '#4f7f8f'); [fenetre(K, x, 3.6, .9, 1.05, f - .15, fleurs=True) for x in (-1.5, 2.3)]; porte(K, .4, '#8a5a34', 1.0, 1.5, f - .15, vitre=False, marche=False, z=3.35)
    P.boite(BOIS_F, .4, f - .9, 5.2, .16, 1.7, .18); P.cyl('#8f8a82', .4, f - 1.6, 4.95, .18, .1, 10, ry=pi / 2); P.cyl('#c9a45e', .4, f - 1.6, 3.55, .025, 1.45, 5); sac(P, .4, f - 1.6, 2.95)
    [fenetre(K, y, z, .9, 1.05, -l / 2 - (.15 if z > 3 else 0), rz=pi / 2) for y in (-1.6, 1.6) for z in (.95, 3.6)]; [fenetre(K, x, z, .9, 1.05, f - (.15 if z > 3 else 0), rz=pi) for x in (-2, 2) for z in (.95, 3.6)]; fenetre(K, 1.6, 3.6, .9, 1.05, -l / 2 - .15, rz=-pi / 2)
    for i, (x, y) in enumerate(((2.0, .75), (2.5, .8), (3.0, .7), (2.3, 1.2), (2.8, 1.2))): sac(P, x, f - y, 0)
    # the wheel stands in the river, on the west wall: x of the wall is -l/2
    X = -l / 2 - 1.0; K.mob('roue', roue(), T(X, 0, 1.55)); P.boite(PIERRE, -l / 2 - 2.0, 0, -1.6, .5, 1.6, 2.7, rond=.05, coupe=1); P.boite(BOIS_F, -l / 2 - 2.0, 0, 1.1, .5, 1.0, .75, rond=.05); K.reperes.append({'nom': 'ecume', 'm': P.ici @ T(X, 0, 0), 'r': 1})


def roue(R=2.45, e=1.15, n=12):
    """The wheel: two rings, spokes, paddles. It turns around x."""
    w = Tas(); b, f = '#96643a', '#6f4627'
    for s in (-1, 1): w.tore(b, s * e / 2, 0, 0, R - .12, .11, 24, 5, ry=pi / 2); w.tore(f, s * e / 2, 0, 0, R * .62, .08, 24, 4, ry=pi / 2)
    for i in range(n):
        a = 2 * pi * i / n; c, s = math.cos(a), math.sin(a)
        for k in (-1, 1): w.tube(b, (k * e / 2, 0, 0), (k * e / 2, (R - .1) * c, (R - .1) * s), .07, n=5) if i % 2 == 0 else None
        w.boite(nuance('#b07c48', 1 + .06 * (i % 2)), 0, (R - .02) * c, (R - .02) * s - .3, e + .1, .08, .6, rx=a - pi / 2)
    w.cyl(f, 0, 0, -1.3, .2, 2.6, 10, ry=pi / 2); return w


def grange(K, B):
    l, p, h = B['l'], B['p'], B['h']; f = -p / 2; P = K.p; c = '#c9483a'; ht = 3.4
    murs(K, c, l, p, h, pignon=ht, cote='p', coins=False); toit2(K, l, p, h, ht, '#7d5a48', .55, n=8, cote='p')
    for i in range(13): x = -l / 2 + (i + .5) * l / 13; z = h + ht * (1 - abs(x) / (l / 2)) - .15; [P.boite(nuance(c, .82), x, y, .5, .06, .05, z - .5, coupe=2) for y in (f - .02, -f + .02)]
    for s in (-1, 1): P.boite(BLANC, s * l / 2, f - .03, 0, .22, .14, h)
    x = 0; P.boite('#5a3428', 0, f - .02, 0, 3.4, .08, 3.2); [P.boite(BLANC, s * 1.75, f - .08, 0, .18, .14, 3.3) for s in (-1, 1)]; P.boite(BLANC, 0, f - .08, 3.2, 3.7, .14, .18)
    for s in (-1, 1):      # the two leaves, open against the wall
        o = P.ici; P.ici = o @ T(s * 2.72, f - .12, 0); P.boite(nuance(c, 1.06), 0, 0, .05, 1.7, .1, 3.05); [P.boite(BLANC, 0, -.07, z, 1.7, .05, .16) for z in (.05, 1.5, 2.95)]; P.tube(BLANC, (-.8, -.07, .15), (.8, -.07, 1.55), .06, n=4); P.tube(BLANC, (.8, -.07, .15), (-.8, -.07, 1.55), .06, n=4); P.ici = o
    P.boite('#5a3428', 0, f - .04, h - .1, 1.3, .08, 1.4); [P.boite(BLANC, a, f - .08, b, u, .1, v) for a, b, u, v in ((-.7, h - .1, .13, 1.4), (.7, h - .1, .13, 1.4), (0, h + 1.3, 1.55, .13), (0, h - .2, 1.55, .13))]; P.boule('#e8c55a', 0, f - .02, h + .25, .55, 1, ey=.4, ez=.8)
    for s in (-1, 1): [fenetre(K, y, 1.6, 1, 1, -l / 2, rz=s * pi / 2) for y in (-2, 1)]
    for x, y, z, r in ((-3.6, -1.3, 0, 0), (-3.5, -2.3, 0, .3), (-3.6, -1.7, 1.0, .1)): botte(P, x, f + y, z, r)


def botte(P, x, y, z, rz=0): P.cyl('#e3bd55', x, y, z, .55, 1.1, 14, ry=pi / 2, rz=rz); P.cyl('#f0d27c', x, y, z, .38, 1.13, 14, ry=pi / 2, rz=rz)


def fermier(K, B): maison(K, dict(B, teinte=3))


GENRES = dict(maison=maison, ecole=ecole, mairie=mairie, boulangerie=boulangerie, pizzeria=pizzeria, poste=poste, docteur=docteur, epicerie=epicerie, pompiers=pompiers, chantier=chantier, gare=gare, moulin=moulin, grange=grange, fermier=fermier)
