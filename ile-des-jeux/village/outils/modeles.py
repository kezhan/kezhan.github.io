"""What moves or is repeated: trees, animals, train, cart. Drawn at the origin, front towards -y (towards the south, +z in the page)."""
import math
from mathutils import Vector
from atelier import Tas, T, nuance, pi
from batiments import BOIS, BOIS_F, PIERRE, BLANC, VERRE, VERRE_C, ROUGE, JAUNE, BLEU, VERT, ORANGE, NOIR, FLEURS, roue_v, sac, pain, botte


def feuillage(w, c, l, sub=2):
    for x, y, z, r, k in l: w.boule(nuance(c, k), x, y, z, r, sub, ez=.88, bosse=.28)


def arbre(sub=2):
    w = Tas(); w.cyl('#8a5f3c', 0, 0, 0, .24, 1.9, 7, .15); w.tube('#8a5f3c', (0, 0, 1.3), (.6, .1, 2.2), .1, .06, 5) if sub > 1 else None
    feuillage(w, '#83c654', [(0, .1, 3.05, 1.35, 1), (1.0, .15, 2.75, .9, .95), (-.95, -.2, 2.8, .95, 1.02), (.15, -.85, 2.9, .85, 1.05), (.2, .85, 2.8, .85, .96), (.35, -.1, 3.95, .95, 1.06), (-.45, .2, 3.7, .85, 1.03)] if sub > 1 else [(0, 0, 3.1, 1.75, 1)], 2); return w


def peuplier(sub=2):
    w = Tas(); w.cyl('#8a6a48', 0, 0, 0, .18, 1.4, 6, .12)
    for z, r, k in ((1.9, .75, .92), (3.1, .95, 1), (4.5, .85, 1.05), (5.7, .55, 1.12)): w.boule(nuance('#98c656', k), 0, 0, z, r, sub, ez=1.25, bosse=.2)
    return w


def sapin(n=9):
    w = Tas(); w.cyl('#6f4b30', 0, 0, 0, .2, .9, 6)
    for z, r, h, k in ((.7, 1.45, 1.7, .9), (1.75, 1.15, 1.6, 1), (2.8, .8, 1.6, 1.1)): w.cyl(nuance('#57a870', k), 0, 0, z, r, h, n, .05)
    return w


def fruitier():
    w = Tas(); w.cyl('#86593a', 0, 0, 0, .18, 1.4, 6, .12); feuillage(w, '#98cd5c', [(0, 0, 2.2, 1.15, 1), (.55, .3, 2.0, .75, .93), (-.6, -.1, 2.05, .75, .96)])
    for i in range(9): a = i * 2.4; z = 1.75 + (i % 4) * .33; r = 1.12 if z < 2.4 else .95; w.boule('#e2432f', r * math.cos(a), r * math.sin(a), z, .12, 1)
    return w


def buisson(): w = Tas(); feuillage(w, '#74bd57', [(0, 0, .42, .6, 1), (.5, .1, .34, .42, .93), (-.45, -.1, .34, .45, 1.06)]); return w


def ble():      # a tuft of wheat: few faces, there are hundreds of them
    w = Tas()
    for i in range(5):
        a = i * 2.4; r = .08 + .06 * (i % 3); x, y = r * math.cos(a) * 1.7, r * math.sin(a) * 1.7; h = .84 + .08 * (i % 3); q = (x * 1.35 + .05, y * 1.35, h)
        w.tube('#e3bb52', (x, y, 0), q, .016, n=3, bouts=False); w.tube(nuance('#ffd766', 1 + .0 * (i % 3)), q, (q[0] + .05, q[1], h + .3), .06, .012, n=4, bouts=False)
    return w


def touffe():
    w = Tas()
    for i in range(4): a = i * 1.6; x, y = .07 * math.cos(a), .07 * math.sin(a); w.tube(nuance('#79b54f', 1 + .05 * i), (x, y, 0), (x * 3, y * 3, .26 + .05 * (i % 3)), .03, .004, n=3, bouts=False)
    return w


def fleur():      # white: the page tints each one
    w = Tas()
    for i, (x, y, h) in enumerate(((0, 0, .3), (.17, .08, .24), (-.12, .13, .27))): w.tube('#5d9f47', (x, y, 0), (x, y, h), .012, n=3, bouts=False); w.boule('#ffffff', x, y, h + .02, .07, 1, ez=.6)
    return w


def nuage(): w = Tas(); [w.boule('#ffffff', x, y, z, r, 2, ez=.72) for x, y, z, r in ((0, 0, 0, 5), (5, 1, -.8, 3.8), (-5, .5, -.9, 3.6), (1.5, -1, 2.4, 3.6), (8.8, .5, -1.6, 2.3), (-8.6, 0, -1.6, 2.2))]; return w


def bras():      # the arm of the level crossing, lying along x from its pivot
    w = Tas(); [w.boite(ROUGE if i % 2 else BLANC, .3 + i * .55, 0, -.05, .55, .07, .1) for i in range(8)]; w.boite('#33343d', -.35, 0, -.14, .7, .16, .28, rond=.04); return w


def yeux(w, x, y, z, r=.035):
    for s in (-1, 1): w.boule('#26222a', s * x, y, z, r, 1)


def vache():
    w = Tas(); b, n = '#fbf6ee', '#5a4640'; w.boite(b, 0, .1, .62, .72, 1.5, .74, rond=.24, seg=2); w.boite(n, .2, .3, .78, .42, .55, .6, rond=.18, seg=2); w.boite(n, -.24, -.2, .9, .3, .45, .48, rond=.15, seg=2)
    for x in (-.24, .24):
        for y in (-.42, .62): w.cyl(b, x, y, 0, .1, .75, 7, .12); w.cyl(n, x, y, 0, .115, .14, 7)
    w.boite(b, 0, -.92, 1.05, .5, .52, .52, rond=.17, seg=2); w.boite('#f2b3a4', 0, -1.2, 1.02, .42, .22, .28, rond=.1, seg=2); yeux(w, .18, -1.17, 1.4, .045); [w.boule('#7d4f47', s * .1, -1.31, 1.18, .03, 1) for s in (-1, 1)]
    for s in (-1, 1): w.boule(n, s * .36, -.86, 1.44, .15, 1, ez=.5, ey=.6); w.tube('#e9dcc0', (s * .16, -.88, 1.52), (s * .24, -.9, 1.7), .045, .015, 5)
    w.boule('#f2b3a4', 0, .4, .58, .2, 1, ez=.7); w.tube(n, (0, .84, 1.2), (.05, .98, .65), .03, .04, 5); return w


def mouton():
    w = Tas(); [w.boule('#fffaf0', x, y, z, r, 1) for x, y, z, r in ((0, 0, .6, .42), (0, .32, .62, .36), (.2, .1, .72, .3), (-.2, .12, .7, .3), (0, -.26, .68, .34), (0, .1, .86, .3))]; w.boite('#574b4d', 0, -.6, .66, .26, .34, .32, rond=.1, seg=2); yeux(w, .1, -.78, .87, .03); [w.boule('#574b4d', s * .19, -.52, .9, .09, 1, ez=.5) for s in (-1, 1)]; w.boule('#fffaf0', 0, -.5, 1.0, .16, 1)
    [w.cyl('#574b4d', x, y, 0, .055, .36, 6) for x in (-.18, .18) for y in (-.2, .36)]; return w


def poule(c='#f6efe2'):
    w = Tas(); w.boule(c, 0, .02, .3, .2, 2, ey=1.25, ez=.95); w.boule(c, 0, -.2, .5, .115, 2); w.tube(c, (0, -.12, .36), (0, -.2, .5), .1, .09, 7); w.prisme(nuance(c, .92), [(0, 0), (.24, .26), (.06, .3), (-.08, .08)], .13, y=.2, z=.32, rz=pi / 2); w.cyl(ORANGE, 0, -.33, .47, .035, .1, 5, .002, rx=pi / 2)
    [w.boule(ROUGE, 0, -.2 + k * .05, .62 - abs(k) * .015, .04, 1) for k in (-1, 0, 1)]; w.boule(ROUGE, 0, -.3, .42, .03, 1); yeux(w, .09, -.26, .53, .018); [w.boule(nuance(c, .9), s * .17, .04, .32, .13, 1, ex=.35, ey=1.2) for s in (-1, 1)]; [w.cyl(ORANGE, s * .07, .02, 0, .018, .14, 5) for s in (-1, 1)]; return w


def canard(): w = Tas(); w.boule('#fdfaf2', 0, .05, .1, .2, 2, ey=1.4, ez=.7); w.boule('#3e8f5a', 0, -.2, .33, .1, 2); w.tube('#fdfaf2', (0, -.13, .14), (0, -.19, .3), .07, .065, 7); w.boite(ORANGE, 0, -.33, .29, .09, .13, .035, rond=.015); yeux(w, .07, -.25, .36, .015); w.cyl('#fdfaf2', 0, .33, .14, .08, .16, 6, .01, rx=-1.1); return w


def chat():
    w = Tas(); c, b = '#f0913f', '#fff1dc'; w.boule(c, 0, .08, .2, .15, 2, ey=1.2, ez=1.1); w.boule(b, 0, -.06, .19, .1, 1, ez=1.2); w.boule(c, 0, -.1, .47, .15, 2); w.boule(b, 0, -.22, .43, .07, 1, ex=1.2); w.boule('#d8705a', 0, -.285, .45, .02, 1); yeux(w, .065, -.235, .5, .022)
    [w.cyl(c, s * .09, -.08, .56, .055, .13, 4, .004) for s in (-1, 1)]; [w.cyl(c, s * .07, -.13, 0, .04, .2, 6) for s in (-1, 1)]; w.tube(c, (0, .24, .08), (.22, .3, .06), .04, .035, 6); w.tube(c, (.22, .3, .06), (.3, .14, .07), .035, .025, 6); return w


def chien():
    w = Tas(); c, b = '#b9793f', '#fbf0de'; w.boite(c, 0, .05, .26, .28, .6, .3, rond=.11, seg=2); w.boite(c, 0, -.36, .46, .28, .3, .28, rond=.1, seg=2); w.boite(b, 0, -.52, .46, .17, .18, .15, rond=.06, seg=2); w.boule('#2a2422', 0, -.62, .57, .035, 1); yeux(w, .09, -.5, .65, .024); [w.boite('#8a5229', s * .17, -.33, .46, .06, .15, .26, rond=.03) for s in (-1, 1)]
    [w.cyl(b, x, y, 0, .055, .3, 6) for x in (-.09, .09) for y in (-.17, .27)]; w.tube(c, (0, .33, .5), (0, .5, .74), .04, .025, 6); w.tore(ROUGE, 0, -.27, .5, .15, .025, 12, 5, rx=pi / 2); return w


def voiture(c='#4f9bd6'):      # a small round car
    w = Tas(); w.boite(c, 0, 0, .32, 1.55, 3.1, .62, rond=.2, seg=2); w.boite(nuance(c, 1.08), 0, .2, .85, 1.36, 1.7, .66, rond=.22, seg=2); w.boite(VERRE, 0, -.64, .95, 1.15, .1, .42, rx=-.12); w.boite(VERRE, 0, 1.03, .97, 1.1, .08, .36); [w.boite(VERRE, s * .67, .2, .95, .06, 1.25, .4) for s in (-1, 1)]
    [w.cyl('#fff0b0', s * .5, -1.55, .56, .13, .08, 10, rx=pi / 2) for s in (-1, 1)]; [w.boite(ROUGE, s * .5, 1.54, .56, .24, .06, .13) for s in (-1, 1)]; w.boite(BLANC, 0, -1.55, .34, 1.4, .1, .12); [roue_v(w, s * .7, y, .32, .24) for s in (-1, 1) for y in (-.95, .95)]; return w


def bogie(w, y, r=.36): [w.cyl('#33343d', s * .62, y, 0, r, .14, 14, ry=pi / 2) or None for s in (-1, 1)]


def locomotive():
    w = Tas(); c = '#c8402f'; w.boite('#33343d', 0, 0, .5, 1.7, 5.6, .3, rond=.06); w.cyl(c, 0, -.9, 1.45 - 1.6, .72, 3.2, 18, rx=pi / 2) ; w.boite(c, 0, 1.75, .8, 1.8, 1.9, 1.7, rond=.08); w.boite('#33343d', 0, 1.75, 2.5, 2.1, 2.2, .16, rond=.06)
    w.cyl('#e3b23c', 0, -2.5, 1.45 - .06, .74, .12, 18, rx=pi / 2); w.cyl('#33343d', 0, -2.58, 1.45 - .05, .62, .1, 18, rx=pi / 2); w.lathe('#33343d', [(.2, 2.0), (.2, 2.6), (.34, 2.85), (.3, 2.95)], 0, -1.9, 0, 12); w.lathe('#e3b23c', [(.26, 2.05), (.26, 2.3), (.05, 2.5)], 0, -.7, 0, 12)
    [w.boite(VERRE_C, s * .91, 1.7, 1.55, .05, 1.0, .65) for s in (-1, 1)]; w.boite(VERRE_C, 0, .79, 1.6, 1.3, .06, .55); w.cyl('#ffe9a0', 0, -2.72, 1.4, .16, .14, 12, rx=pi / 2); w.boite(c, 0, -2.75, .5, 1.7, .16, .34, rond=.04); w.prisme('#4a4c57', [(-.8, 0), (.8, 0), (.45, .4), (-.45, .4)], .5, y=-2.95, z=.12)
    for y, r in ((-1.9, .3), (-1.1, .3), (.2, .46), (1.35, .46)):
        for s in (-1, 1): w.cyl('#e3b23c', s * .72, y, r - .08, r, .16, 16, ry=pi / 2); w.cyl('#33343d', s * .76, y, r - .08, r * .7, .16, 12, ry=pi / 2)
    return w


def wagon(c='#3f7fb8'):
    w = Tas(); w.boite('#33343d', 0, 0, .5, 1.7, 5.6, .25, rond=.05); w.boite(c, 0, 0, .75, 1.85, 5.5, 1.0, rond=.08); w.boite('#fbeed2', 0, 0, 1.7, 1.8, 5.45, .75, rond=.05); w.boite(nuance(c, .75), 0, 0, 2.42, 2.05, 5.8, .22, rond=.1)
    for s in (-1, 1): [w.boite(VERRE_C, s * .9, -2 + i * 1.0, 1.75, .08, .72, .56) for i in range(5)]; w.boite('#e3b23c', s * .93, 0, 1.18, .04, 5.4, .08); [w.cyl('#33343d', s * .72, y, .22, .32, .16, 14, ry=pi / 2) for y in (-1.9, -1.2, 1.2, 1.9)]
    return w


def charrette():      # the hand cart that carries the sheaf, the flour, the bread; handle towards +y (the walker pushes)
    w = Tas(); b = '#b9793f'; w.boite(b, 0, 0, .42, .8, 1.05, .07); [w.boite(nuance(b, 1.1), s * .4, 0, .47, .06, 1.1, .24) for s in (-1, 1)]; w.boite(nuance(b, 1.1), 0, -.54, .47, .8, .06, .24)
    for s in (-1, 1): w.tore('#6f4627', s * .5, 0, .34, .3, .045, 18, 5, ry=pi / 2); [w.tube('#96643a', (s * .5, .3 * math.cos(a), .34 + .3 * math.sin(a)), (s * .5, -.3 * math.cos(a), .34 - .3 * math.sin(a)), .02, n=4) for a in (0, pi / 3, 2 * pi / 3)]; w.tube(b, (s * .34, .4, .46), (s * .3, 1.12, .72), .03, n=5)
    w.tube(b, (-.32, 1.1, .71), (.32, 1.1, .71), .032, n=5); return w


def gerbe():
    w = Tas()
    for i in range(26): a = i * 2.4; r = .035 * math.sqrt(i) + .01; x, y = r * math.cos(a), r * math.sin(a); w.tube(nuance('#dcb24a', .92 + .02 * (i % 6)), (x * 1.5, y * 1.5, 0), (x * 1.7, y * 1.7, .8), .017, n=3); w.boule('#f0c552', x * 2.0, y * 2.0, .9, .05, 1, ez=2.2)
    w.tore('#a9713f', 0, 0, .42, .21, .03, 12, 5); return w


def farine(): w = Tas(); [sac(w, x, y, z, 1) for x, y, z in ((-.17, .1, 0), (.2, -.05, 0), (0, .02, .42))]; return w


def panier():
    w = Tas(); w.lathe('#b9793f', [(.24, 0), (.33, .26), (.36, .28), (.3, .24)], n=12); [w.boite('#dd9a4a', x, y, .1, .1, .12, .62, rx=a, ry=b, rond=.04) for x, y, a, b in ((-.12, 0, .1, -.16), (.02, .1, -.12, .04), (.13, -.04, .1, .2), (0, -.13, .2, 0))]; return w


TOUT = dict(arbre=arbre, arbre_loin=lambda: arbre(1), nuage=nuage, bras=bras, peuplier=peuplier, sapin=sapin, sapin_loin=lambda: sapin(6), fruitier=fruitier, buisson=buisson, ble=ble, touffe=touffe, fleur=fleur, vache=vache, mouton=mouton, poule=poule, poule_rousse=lambda: poule('#c9713a'), canard=canard, chat=chat, chien=chien,
            voiture=voiture, locomotive=locomotive, wagon=wagon, charrette=charrette, gerbe=gerbe, farine=farine, panier=panier)
LISSES = {'nuage', 'arbre', 'arbre_loin', 'peuplier', 'buisson', 'fruitier'}
