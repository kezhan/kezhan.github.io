"""What stands on the campus: play structures, benches, lamps, trees. Drawn at the origin, front towards -y. Forms and places come from the photos taken from the sky; heights and colours are ours."""
import math
from mathutils import Vector
from atelier import Tas, T, nuance, pi
BOIS, BOIS_F, TOIT, METAL, CORDE, ROUGE, JAUNE, BLEU, VERT, INOX = '#c2935c', '#8f6238', '#59606c', '#9aa3ab', '#c9b48a', '#d9563c', '#f0b93a', '#3f8fc4', '#5fa55a', '#cfd8de'


def poteau(P, x, y, h, r=.09, c=BOIS, dx=0, dy=0): P.tube(c, (x, y, -.2), (x + dx, y + dy, h), r, r * .85, 7)


def bateau(P):
    """The wooden boat of the winding playground."""
    n = 9; L, l = 2.5, .95
    prof = lambda t: (l * max(.02, 1 - abs(t) ** 2.6) ** .7, .1 + .45 * t * t, .95 + .4 * abs(t) ** 2.2)      # half-width, keel, rail
    for s in (-1, 1):
        for i in range(n):
            a, b = -1 + 2 * i / n, -1 + 2 * (i + 1) / n
            for k in range(3):
                q = lambda t, u: (t * L, s * prof(t)[0] * (.45 + .55 * u ** .6), prof(t)[1] + (prof(t)[2] - prof(t)[1]) * u)
                P.met([q(a, k / 3 + .02), q(b, k / 3 + .02), q(b, (k + 1) / 3), q(a, (k + 1) / 3)], [[0, 1, 2, 3], [3, 2, 1, 0]], nuance(BOIS, (1, .9, 1.06)[k]))
            P.tube(BOIS_F, (a * L, s * prof(a)[0], prof(a)[2]), (b * L, s * prof(b)[0], prof(b)[2]), .05, n=5)
    P.boite(BOIS, 0, 0, .5, 3.6, 1.5, .06, coupe=1); P.cyl(BOIS_F, .1, 0, .4, .08, 3.4, 8, .06); P.tube(BOIS_F, (-1.0, 0, 3.2), (1.5, 0, 2.9), .045)
    P.met([(-.9, .02, 3.1), (1.4, .02, 2.82), (1.1, .25, 1.55), (-.7, .25, 1.6)], [[0, 1, 2, 3], [3, 2, 1, 0]], '#f7efdc'); P.met([(-.85, 0, 2.78), (1.33, 0, 2.5), (1.26, .1, 2.2), (-.8, .1, 2.4)], [[0, 1, 2, 3], [3, 2, 1, 0]], ROUGE); P.prisme(ROUGE, [(.1, 3.45), (.75, 3.62), (.1, 3.8)], .03); P.tore(BOIS_F, -1.75, 0, 1.45, .3, .035, 14, 5, ry=pi / 2)
    for x in (.7, 1.3): P.boite(BOIS_F, x, 0, .82, .28, 1.3, .06)


def portique(P, L=7.4, h=2.55, n=2):
    """A row of swings: leaning legs, a long beam. The seats are apart: they move."""
    for i in range(n + 1):
        x = -L / 2 + L * i / n
        for s in (-1, 1): poteau(P, x, s * 1.05, h, .085, BOIS, 0, -s * .98)
    P.tube(BOIS_F, (-L / 2 - .3, 0, h + .04), (L / 2 + .3, 0, h + .04), .09, n=8)


def siege(l=.46):      # hung at the origin, l: length of the rope is 1.95
    w = Tas()
    for s in (-1, 1): w.tube(METAL, (s * l / 2, 0, 0), (s * l / 2, 0, -1.95), .014, n=4)
    w.boite('#2f3440', 0, 0, -1.99, l + .1, .22, .05, rond=.02); return w


def nid():
    w = Tas(); R = .56; z = -1.9
    for a in range(4): t = pi / 4 + a * pi / 2; w.tube(METAL, (.5 * (1 if math.cos(t) > 0 else -1), 0, 0), (R * math.cos(t), R * math.sin(t), z), .014, n=4)
    w.tore(BLEU, 0, 0, z, R, .06, 20, 6)
    for i in range(-3, 4): d = i * .15; q = math.sqrt(R * R - d * d); w.tube(CORDE, (d, -q, z), (d, q, z - .02), .015, n=3); w.tube(CORDE, (-q, d, z), (q, d, z - .02), .015, n=3)
    return w


def tour(P, x, y, z, a=1.6, h=1.45, c=TOIT, n=4, toit=1.0):
    """A small tower: posts, a floor at height h, a pointed roof."""
    r = a / 2; H = h + 1.65
    for i in range(n): t = 2 * pi * (i + .5) / n; poteau(P, x + r * 1.25 * math.cos(t), y + r * 1.25 * math.sin(t), H, .08)
    P.boite(BOIS, x, y, h - .08, a * .92, a * .92, .1, coupe=.8, rz=0 if n == 4 else .4)
    P.cyl(c, x, y, H - .05, r * 1.75, toit, n, .04, rz=pi / n)
    for i in range(n):
        if i % 2: t0, t1 = 2 * pi * (i + .5) / n, 2 * pi * (i + 1.5) / n; [P.tube(BOIS_F, (x + r * 1.25 * math.cos(t0), y + r * 1.25 * math.sin(t0), h + k), (x + r * 1.25 * math.cos(t1), y + r * 1.25 * math.sin(t1), h + k), .035, n=5) for k in (.4, .75)]


def toboggan(P, x, y, h, L, rz=0, l=.5):
    """A steel slide, going down towards -y from the point (x, y, h)."""
    old = P.ici; P.ici = old @ T(x, y, 0, rz); n = 9; f = lambda t: h * (1 - t) if t < .82 else h * .18 * (1 - (t - .82) / .18) * .6 + .28 * (1 - .6 * (1 - (t - .82) / .18) * .6)
    q = [(-L * i / n, h - (h - .3) * min(1, i / (n - 1.4)) ** 1.02) for i in range(n + 1)]
    for (a, za), (b, zb) in zip(q, q[1:]):
        P.met([(-l / 2, a, za), (l / 2, a, za), (l / 2, b, zb), (-l / 2, b, zb)], [[0, 1, 2, 3], [3, 2, 1, 0]], INOX)
        for s in (-1, 1): P.met([(s * l / 2, a, za), (s * l / 2, b, zb), (s * l / 2, b, zb + .2), (s * l / 2, a, za + .2)], [[0, 1, 2, 3], [3, 2, 1, 0]], nuance(INOX, .9)); P.tube(METAL, (s * l / 2, a, za + .2), (s * l / 2, b, zb + .2), .025, n=5)
    for s in (-1, 1): P.tube(BOIS, (s * l / 2, -L * .55, -.2), (s * l / 2, -L * .55, h * .5), .05, n=5)
    P.ici = old


def echelle(P, x, y, h, rz=0, l=.8, pente=.7):
    old = P.ici; P.ici = old @ T(x, y, 0, rz); n = round(h / .26)
    for s in (-1, 1): P.tube(BOIS, (s * l / 2, -pente, -.1), (s * l / 2, 0, h + .1), .05, n=6)
    for i in range(1, n + 1): t = i / (n + .3); P.tube(BOIS_F, (-l / 2, -pente * (1 - t), h * t), (l / 2, -pente * (1 - t), h * t), .035, n=5)
    P.ici = old


def filet(P, a, b, h, n=6, m=5, creux=.0):
    """A climbing net between two posts a and b."""
    a, b = Vector(a), Vector(b); p = lambda u, v: a.lerp(b, u) + Vector((0, 0, .15 + (h - .15) * v - creux * 4 * u * (1 - u) * v))
    for i in range(n + 1): [P.tube(ROUGE, p(i / n, j / m), p(i / n, (j + 1) / m), .017, n=3) for j in range(m)]
    for j in range(m + 1): [P.tube(ROUGE, p(i / n, j / m), p((i + 1) / n, j / m), .017, n=3) for i in range(n)]


def pont(P, L=4, h=1.1):
    """A bridge of planks hung between two pairs of posts."""
    for x in (-L / 2, L / 2): [poteau(P, x, s * .5, h + 1, .08) for s in (-1, 1)]
    n = 11; z = lambda t: h - .35 * (1 - (2 * t - 1) ** 2)
    for i in range(n): t = (i + .5) / n; P.boite(BOIS if i % 2 else nuance(BOIS, .9), -L / 2 + L * t, 0, z(t), L / n * .8, .9, .06)
    for s in (-1, 1): [P.tube(CORDE, (-L / 2 + L * i / 6, s * .5, z(i / 6) + .85), (-L / 2 + L * (i + 1) / 6, s * .5, z((i + 1) / 6) + .85), .025, n=4) for i in range(6)]; [P.tube(CORDE, (-L / 2 + L * i / 6, s * .5, z(i / 6)), (-L / 2 + L * i / 6, s * .5, z(i / 6) + .85), .015, n=3) for i in range(1, 6)]


def ressort(P, c, rz=0):
    old = P.ici; P.ici = old @ T(0, 0, 0, rz); [P.tore('#3c414d', 0, 0, .1 + i * .08, .13, .022, 10, 4) for i in range(5)]; P.boite(c, 0, 0, .48, .22, .85, .34, rond=.1, seg=2); P.boule(c, 0, -.48, .92, .2, 1); P.tube('#3c414d', (-.25, -.3, .88), (.25, -.3, .88), .025, n=5); P.boite('#fff6e0', 0, .1, .8, .3, .34, .06, rond=.02)
    for s in (-1, 1): P.boule('#26222a', s * .1, -.64, .97, .035, 1)
    P.ici = old


def cordes(P, h=3.4, r=1.9):
    """The climbing web seen as a dark star in the wooded playground: a mast and its ropes."""
    P.cyl(METAL, 0, 0, -.2, .08, h + .2, 8, .06); n = 6
    for i in range(n):
        a, b = 2 * pi * i / n, 2 * pi * (i + 1) / n
        P.tube(BLEU, (0, 0, h), (r * math.cos(a), r * math.sin(a), .1), .022, n=4)
        for k in (.2, .4, .6, .8): q = 1 - k; P.tube(BLEU, (r * q * math.cos(a), r * q * math.sin(a), .1 + (h - .1) * k), (r * q * math.cos(b), r * q * math.sin(b), .1 + (h - .1) * k), .018, n=3)


def banc(P):
    [P.boite(BOIS, 0, -.2 + i * .19, .42, 1.8, .16, .06, rond=.015) for i in range(3)]; [P.boite('#5a6069', s * .7, -.01, -.1, .08, .5, .52) for s in (-1, 1)]; [P.boite(BOIS, 0, .27, .6 + i * .2, 1.8, .05, .15, rx=-.12, rond=.015) for i in range(2)]; [P.boite('#5a6069', s * .7, .28, .42, .06, .05, .5, rx=-.12) for s in (-1, 1)]


def table(P): P.boite(BOIS, 0, 0, .7, 1.9, .75, .07, rond=.02); [P.boite(BOIS, 0, s * .72, .42, 1.9, .28, .06, rond=.02) for s in (-1, 1)]; [P.tube(BOIS_F, (x, s * .6, -.1), (x, s * -.15, .7), .045, n=5) for x in (-.7, .7) for s in (-1, 1)]


def lampe(P): P.cyl('#6b7179', 0, 0, -.2, .07, 4.4, 8, .05); P.cyl('#6b7179', 0, 0, 4.15, .32, .08, 12); P.cyl('#fff3cf', 0, 0, 4.05, .24, .1, 12)


def ruche(P):      # vegetable boxes
    P.boite(BOIS_F, 0, 0, -.1, 1.9, .95, .5, rond=.02); P.boite('#5d4634', 0, 0, .36, 1.75, .8, .06); [P.boule((VERT, '#8cbf52', '#d9563c')[i % 3 if i % 4 else 0], -.7 + i * .28, .18 * (-1) ** i, .5, .14, 1, bosse=.2) for i in range(6)]


# ---------- what repeats ----------
def feuillage(w, c, l, sub=2):
    for x, y, z, r, k in l: w.boule(nuance(c, k), x, y, z, r, sub, ez=.88, bosse=.28)


def arbre(sub=2):      # height 1, crown radius .3
    w = Tas(); w.cyl('#94765a', 0, 0, -.05, .018, .5, 7, .011)
    (sub > 1 and feuillage(w, '#9cc474', [(0, .02, .66, .22, 1)], 3)); feuillage(w, '#9cc474', [(.15, .02, .58, .16, .94), (-.15, -.03, .6, .17, 1.02), (.02, -.15, .6, .16, 1.05), (.03, .15, .58, .16, .96), (.05, -.02, .84, .16, 1.07)] if sub > 1 else [(0, 0, .62, .31, 1)], 2 if sub > 1 else 1); return w


def arbre_moyen(): w = Tas(); w.cyl('#94765a', 0, 0, -.05, .018, .5, 5, .011); feuillage(w, '#9cc474', [(0, 0, .64, .25, 1)], 2); feuillage(w, '#9cc474', [(.16, .03, .58, .17, .96), (-.15, -.04, .6, .17, 1.03), (.04, 0, .84, .16, 1.07)], 1); return w


def rougeatre():
    w = Tas(); w.cyl('#86695a', 0, 0, -.05, .018, .5, 7, .011); feuillage(w, '#a4524f', [(0, .02, .66, .22, 1), (.14, .02, .6, .17, .92), (-.14, -.03, .6, .17, 1.05), (0, 0, .84, .16, 1.1)]); return w


def buisson(): w = Tas(); feuillage(w, '#93bd66', [(0, 0, .42, .6, 1), (.5, .1, .34, .42, .93), (-.45, -.1, .34, .45, 1.06)], 1); return w


def haie(): w = Tas(); w.boule('#93bd66', 0, 0, .42, .6, 2, ez=.95, bosse=.16); return w


def touffe():
    w = Tas()
    for i in range(4): a = i * 1.6; x, y = .07 * math.cos(a), .07 * math.sin(a); w.tube(nuance('#8cc058', 1 + .05 * i), (x, y, 0), (x * 3, y * 3, .2 + .05 * (i % 3)), .028, .004, n=3, bouts=False)
    return w


def fleur():
    w = Tas()
    for i, (x, y, h) in enumerate(((0, 0, .2), (.17, .08, .16), (-.12, .13, .18))): w.tube('#5d9f47', (x, y, 0), (x, y, h), .01, n=3, bouts=False); w.boule('#ffffff', x, y, h + .02, .05, 1, ez=.6)
    return w


def renard():      # the fox who shows the way (imagined, and says so)
    w = Tas(); o, b, n = '#e0803a', '#fff4e2', '#33262a'; w.boule(o, 0, .1, .42, .26, 2, ey=1.25); w.boule(b, 0, -.12, .4, .19, 2); w.boule(o, 0, -.2, .82, .24, 2); w.boule(b, 0, -.36, .75, .14, 2, ey=1.1); w.boule(n, 0, -.52, .79, .045, 1)
    for s in (-1, 1): w.cyl(o, s * .15, -.17, .98, .09, .22, 6, .01); w.boule(n, s * .1, -.41, .87, .032, 1); w.cyl(n, s * .11, -.16, 0, .055, .28, 7); w.cyl(n, s * .11, .28, 0, .055, .26, 7)
    w.tube(o, (0, .35, .4), (.2, .7, .6), .09, .14, 8); w.boule(b, .23, .76, .66, .13, 1); return w
MODELES = dict(arbre=arbre, arbre_moyen=arbre_moyen, arbre_loin=lambda: arbre(1), rougeatre=rougeatre, buisson=buisson, haie=haie, touffe=touffe, fleur=fleur, siege=siege, nid=nid, renard=renard)
