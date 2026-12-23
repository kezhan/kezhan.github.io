# Le décor : la rotonde du musée, le socle, le paysage d'il y a très longtemps, et de quoi comparer les tailles
# (un enfant de 1,20 m, un bus de 12 m, une maison de 7 m).   python3 outils/decor.py -> ../modeles/decor.glb
# Pas d'herbe ni de fleurs dans le paysage : au temps de ces animaux poussaient surtout fougères, prêles, cycas et conifères.
import sys, os, math, random
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from dinolib import *

ICI = os.path.dirname(os.path.abspath(__file__))
rnd = random.Random(7)


def P(x, y, z):
    """Écrit en repère « écran » (x, hauteur, profondeur) -> repère Blender."""
    return (x, -z, y)


def quad(F, pts, c, lisse=False):
    cs = c if isinstance(c, list) else [c] * len(pts)
    F.face([F.som(p, cs[i]) for i, p in enumerate(pts)], lisse)


def boite(F, c, d, coul, coul_haut=None):
    c = np.array(c, float); d = np.array(d, float)
    s = lambda sx, sy, sz: c + d * (sx, sy, sz)
    ch = coul_haut or coul
    for f in ([(-1, -1, -1), (1, -1, -1), (1, 1, -1), (-1, 1, -1)], [(-1, -1, 1), (1, -1, 1), (1, 1, 1), (-1, 1, 1)],
              [(-1, -1, -1), (1, -1, -1), (1, -1, 1), (-1, -1, 1)], [(-1, 1, -1), (1, 1, -1), (1, 1, 1), (-1, 1, 1)],
              [(-1, -1, -1), (-1, 1, -1), (-1, 1, 1), (-1, -1, 1)], [(1, -1, -1), (1, 1, -1), (1, 1, 1), (1, -1, 1)]):
        quad(F, [s(*v) for v in f], [ch if v[2] > 0 else coul for v in f])


def pol(r, a, y):
    return (r * math.cos(a), r * math.sin(a), y)       # Blender : z vers le haut


# ------------------------------------------------------------------ la rotonde du musée
def musee():
    """Une rotonde sombre et chaude, pour que les os clairs ressortent : sol d'ardoise, murs bleu nuit,
    colonnes de pierre claire, hautes fenêtres lumineuses, coupole étoilée. Renvoie (murs, vitres, rayons)."""
    F = Forme(); V = Forme(); Ry = Forme()
    R, Hm, NB = 34.0, 13.0, 24
    c1, c2, c3 = lin('#6f7f93'), lin('#46546a'), lin('#2c3848')
    pierre, pierre2 = lin('#efe5cf'), lin('#cdb994')
    noir = (0, 0, 0)
    ray = [0, 5, 10, 15, 20, 25, 30, 34]; ns = 48
    for i in range(len(ray) - 1):
        for k in range(ns):
            a0, a1 = TAU * k / ns, TAU * (k + 1) / ns
            c = (c1, c2)[(i + k // 2) % 2] if i < 6 else c3
            f0, f1 = 1 - .62 * doux(ray[i] / 30), 1 - .62 * doux(ray[i + 1] / 30)     # le sol s'assombrit loin du socle
            quad(F, [pol(ray[i], a0, 0), pol(ray[i + 1], a0, 0), pol(ray[i + 1], a1, 0), pol(ray[i], a1, 0)],
                 [mel(noir, c, f0), mel(noir, c, f1), mel(noir, c, f1), mel(noir, c, f0)])
    mur, mur_h, mur_bas = lin('#2c3d55'), lin('#3f5672'), lin('#1c2838')
    drap = [lin('#c2543c'), lin('#2f8f96'), lin('#dba63f'), lin('#6f9440')]
    for k in range(NB):
        a0, a1 = TAU * k / NB, TAU * (k + 1) / NB
        am = (a0 + a1) / 2
        quad(F, [pol(R, a0, 0), pol(R, a1, 0), pol(R, a1, 1.6), pol(R, a0, 1.6)], mur_bas)
        quad(F, [pol(R, a0, 1.6), pol(R, a1, 1.6), pol(R, a1, Hm), pol(R, a0, Hm)], [mur] * 2 + [mur_h] * 2)
        if k % 2 == 0:      # une haute fenêtre en arc, et son rayon de lumière
            da = (a1 - a0) * .3; r = R - .15
            ciel0, ciel1 = lin('#fff0c4'), lin('#cfeaff')
            quad(V, [pol(r, am - da, 2.6), pol(r, am + da, 2.6), pol(r, am + da, 8.6), pol(r, am - da, 8.6)], [ciel0] * 2 + [ciel1] * 2)
            larg = r * da
            centre = V.som(pol(r, am, 8.6), ciel1); arc = []
            for j in range(9):
                t = math.pi * j / 8
                arc.append(V.som(pol(r, am + da * math.cos(t), 8.6 + larg * math.sin(t)), ciel1))
            for j in range(8): V.face([centre, arc[j], arc[j + 1]], False)
            for sg in (-1, 1):
                quad(F, [pol(r - .1, am + sg * da * 1.14, 2.3), pol(r - .1, am + sg * da, 2.3), pol(r - .1, am + sg * da, 8.6), pol(r - .1, am + sg * da * 1.14, 8.6)], pierre)
            quad(F, [pol(r - .1, am - da * 1.25, 2.1), pol(r - .1, am + da * 1.25, 2.1), pol(r - .1, am + da * 1.25, 2.6), pol(r - .1, am - da * 1.25, 2.6)], pierre)
            lum = lin('#5a4a2c')
            quad(Ry, [pol(r - .3, am - da, 10.5), pol(r - .3, am + da, 10.5), pol(r - 15, am + da * 1.7, 0.05), pol(r - 15, am - da * 1.7, 0.05)], [lum, lum, noir, noir])
        else:               # une bannière
            da = (a1 - a0) * .16; r = R - .2; c = drap[(k // 2) % 4]
            quad(F, [pol(r, am - da, 4.2), pol(r, am + da, 4.2), pol(r, am + da, 10.6), pol(r, am - da, 10.6)], [mel(c, noir, .25)] * 2 + [c] * 2)
            F.face([F.som(pol(r, am - da, 4.2), mel(c, noir, .25)), F.som(pol(r, am + da, 4.2), mel(c, noir, .25)), F.som(pol(r, am, 3.2), mel(c, noir, .4))], False)
            quad(F, [pol(r - .05, am - da * .5, 7.6), pol(r - .05, am, 6.6), pol(r - .05, am + da * .5, 7.6), pol(r - .05, am, 8.6)], lin('#f6e7b4'))
    nuit0, nuit1, or_ = lin('#22304e'), lin('#121a30'), lin('#d9b45a')
    for (r0, y0, r1, y1, ca, cb) in [(R, Hm, R - 1.2, Hm + .2, pierre, pierre), (R - 1.2, Hm + .2, R - 1.2, Hm + 1.2, pierre2, pierre),
                                     (R - 1.2, Hm + 1.2, 27, 18.5, nuit0, mel(nuit0, nuit1, .4)), (27, 18.5, 17, 22.5, mel(nuit0, nuit1, .4), mel(nuit0, nuit1, .8)),
                                     (17, 22.5, 7, 24.5, mel(nuit0, nuit1, .8), nuit1)]:
        for k in range(NB):
            a0, a1 = TAU * k / NB, TAU * (k + 1) / NB
            quad(F, [pol(r0, a0, y0), pol(r0, a1, y0), pol(r1, a1, y1), pol(r1, a0, y1)], [ca, ca, cb, cb], lisse=y0 > Hm + 1)
            if y0 > Hm + 1 and k % 2 == 0:      # une nervure dorée
                e = .012
                quad(V, [pol(r0 - .1, a0 - e, y0 - .05), pol(r0 - .1, a0 + e, y0 - .05), pol(r1 - .1, a0 + e * r0 / r1, y1 - .05), pol(r1 - .1, a0 - e * r0 / r1, y1 - .05)], or_)
    for i in range(46):         # des étoiles peintes sous la coupole
        a, t = rnd.random() * TAU, rnd.random()
        r = 31 - 22 * t; y = Hm + 1.6 + (24.2 - Hm - 1.6) * (1 - ((r - 7) / 25.8) ** 1.6) - .25
        d = .16 + .14 * rnd.random()
        quad(V, [pol(r - d, a, y), pol(r, a - d / r, y), pol(r + d, a, y), pol(r, a + d / r, y)], lin('#ffe9a8'))
    for k in range(NB):
        a0, a1 = TAU * k / NB, TAU * (k + 1) / NB
        V.face([V.som(pol(0, 0, 24.5), lin('#ffffff')), V.som(pol(7, a0, 24.5), lin('#d6ecff')), V.som(pol(7, a1, 24.5), lin('#d6ecff'))], False)
    lum = lin('#4a4230')            # le puits de lumière de la coupole, sur le socle
    for k in range(12):
        a0, a1 = TAU * k / 12, TAU * (k + 1) / 12
        quad(Ry, [pol(6.5, a0, 24.4), pol(6.5, a1, 24.4), pol(11, a1, .05), pol(11, a0, .05)], [lum, lum, noir, noir])
    for k in range(12):
        a = TAU * (k + .5) / 12
        x, y, _ = pol(30.2, a, 0)
        ys = [0, .7, .7, 1.1, 11.3, 11.7, 11.7, 13.2]; rs = [1.5, 1.5, 1.15, 1.0, .85, 1.1, 1.45, 1.45]
        tube(F, [(x, y, h) for h in ys], rs, n=10, cote=(1, 0, 0), coul=lambda i, cy, p: mel(pierre, pierre2, .15 + .5 * (i < 3 or i > 4)))
    return F, V, Ry


def socle():
    """Un cylindre de rayon 1 et de hauteur 1 (le jeu l'étire à la taille de l'animal), bord doré."""
    F = Forme()
    c1, c2, or_ = lin('#7a4b3a'), lin('#5c3628'), lin('#e2b54a')
    ys = [0, .0, .55, .55, .8, .8, 1.0, 1.0]; rs = [0.001, 1.06, 1.06, 1.0, 1.0, 1.03, 1.03, 0.001]
    cs = [c2, c2, c1, c1, or_, or_, lin('#8d5a46'), lin('#9a6650')]
    tube(F, [(0, 0, h) for h in ys], rs, n=40, cote=(1, 0, 0), coul=lambda i, cy, p: cs[i], bouts=(False, False))
    return F


# ------------------------------------------------------------------ le paysage
# Un vallon d'il y a très longtemps. Tout est rangé en cercles autour de la clairière où se tiennent les animaux :
#   r < 9        rien que le sol (mousse, terre, cailloux plats) : c'est là qu'on pose la règle, le bus, la fouille ;
#   9 à 22       des touffes basses (petites fougères, prêles, cailloux) : le premier plan, jamais plus haut qu'une patte ;
#   22 à 60      fougères, cycas, rochers, troncs couchés (moins de 4 de haut) ;
#   60 à 95      fougères arborescentes et ginkgos (moins de 9 : la caméra qui suit l'animal passe au-dessus) ;
#   au-delà      les grands araucarias, la lisière de la forêt, puis les collines et les montagnes dans la brume.
# Un lac s'étend au fond (du côté où regarde la caméra), une mare de l'autre côté.
NSECT = 8
LAC = (8, 62, 36, 13); MARE = (30, -40, 8, 5)             # centre x, y, demi-axes


def dans(e, x, y, k=1.0):
    return math.hypot((x - e[0]) / (e[2] * k), (y - e[1]) / (e[3] * k))


def relief(x, y):
    r = math.hypot(x, y)
    h = doux((r - 26) / 40) * (1.2 + 2.6 * (bruit((x, y, 0), 34) - .45) + 1.2 * (bruit((x, y, 5), 15) - .5))
    h += doux((r - 95) / 55) * (7 + 9 * bruit((x, y, 9), 48))
    for e, prof in ((LAC, 1.5), (MARE, .9)):              # le creux des deux plans d'eau
        d = dans(e, x, y)
        if d < 1.5: h = h * doux((d - 1) / .5) - prof * (1 - doux(d / 1.15))
    return h


def feuille(F, a, d, long, larg, c1, c2, leve=.5, tombe=.6, seg=3, pli=.3):
    """Une palme : une lame pliée en V le long de sa nervure, qui s'élève puis retombe."""
    a = np.array(a, float); d = np.array([d[0], d[1], 0.0]); d = d / np.linalg.norm(d)
    cote = np.array([-d[1], d[0], 0.0])
    rangs = []
    for i in range(seg + 1):
        t = i / seg
        c = a + d * long * t * (1 - .15 * t) + np.array([0, 0, long * (leve * t - tombe * t * t)])
        w = larg * math.sin(math.pi * (.1 + .9 * t)) ** .8 if i < seg else 0.0
        col = mel(c1, c2, .25 + .6 * t)
        ctr = F.som(c, mel(c1, (0, 0, 0), .25))
        if i < seg: rangs.append((ctr, F.som(c + cote * w + (0, 0, w * pli), col), F.som(c - cote * w + (0, 0, w * pli), col)))
        else: rangs.append((ctr, ctr, ctr))
    for i in range(seg):
        (c0, g0, d0), (c1_, g1, d1) = rangs[i], rangs[i + 1]
        if i == seg - 1: F.face([c0, g0, c1_]); F.face([d0, c0, c1_])
        else: F.face([c0, g0, g1, c1_]); F.face([d0, c0, c1_, d1])


def couronne(F, base, nb, long, larg, c1, c2, leve=.6, tombe=.6, seg=3, a0=None):
    a0 = rnd.random() * TAU if a0 is None else a0
    for i in range(nb):
        a = a0 + TAU * (i + rnd.uniform(-.25, .25)) / nb
        feuille(F, base, (math.cos(a), math.sin(a)), long * rnd.uniform(.8, 1.15), larg, c1, c2, leve * rnd.uniform(.7, 1.3), tombe * rnd.uniform(.85, 1.2), seg)


VERTS = [lin(c) for c in ('#1f5a34', '#2f7a3c', '#4c9a44', '#7fbb52', '#a9cf63', '#356b52')]
TRONC, TRONC2 = lin('#5c4030'), lin('#8a6a4c')


def fougere(F, x, y, z, t=1.0):
    couronne(F, (x, y, z + .05 * t), 6, 1.5 * t, .32 * t, VERTS[1], VERTS[3], leve=.9, tombe=.75)
    couronne(F, (x, y, z + .05 * t), 3, .9 * t, .22 * t, VERTS[2], VERTS[4], leve=1.5, tombe=.6)


def touffe(F, x, y, z, t=1.0):
    couronne(F, (x, y, z), 5, .75 * t, .17 * t, VERTS[2], VERTS[4], leve=1.0, tombe=.7, seg=2)


def prele(F, x, y, z, n=4, h=1.0):
    """Des prêles : des tiges droites, annelées."""
    for j in range(n):
        dx, dy, hh = rnd.uniform(-.4, .4), rnd.uniform(-.4, .4), h * rnd.uniform(.6, 1.2)
        cs = [VERTS[1], VERTS[3], VERTS[4]]
        tube(F, [(x + dx, y + dy, z + hh * t) for t in (0, .55, 1.0)], [.05, .04, .012], n=3, cote=(1, 0, 0), coul=lambda i, cy, p: cs[i], bouts=(False, False), lisse=False)


def cycas(F, x, y, z, t=1.0):
    h = rnd.uniform(.9, 1.7) * t
    ts = [0, .15, .5, .85, 1.0]
    tube(F, [(x, y, z - .2 + (h + .2) * f) for f in ts], [.42 * t, .5 * t, .46 * t, .4 * t, .2 * t], n=7, cote=(1, 0, 0),
         coul=lambda i, cy, p: mel(TRONC, TRONC2, .3 + .5 * (i % 2)), bouts=(False, True), lisse=False)
    couronne(F, (x, y, z + h), 9, 2.5 * t, .3 * t, VERTS[0], VERTS[2], leve=.75, tombe=.62)
    couronne(F, (x, y, z + h), 4, 1.5 * t, .2 * t, VERTS[1], VERTS[3], leve=1.7, tombe=.5)
    pointe(F, (x, y, z + h - .05), (x, y, z + h + .55 * t), .2 * t, lin('#c9a243'), n=6, coul2=lin('#e8cf6a'), ts=(0, .5, 1.0), bouts=(False, True))


def fougere_arbre(F, x, y, z, t=1.0):
    h = rnd.uniform(3.2, 5.2) * t; px, py = rnd.uniform(-.5, .5), rnd.uniform(-.5, .5)
    pts = [(x + px * f * f, y + py * f * f, z - .3 + (h + .3) * f) for f in (0, .3, .65, 1.0)]
    tube(F, pts, [.34 * t, .25 * t, .2 * t, .17 * t], n=6, cote=(1, 0, 0), coul=lambda i, cy, p: mel(TRONC, TRONC2, .2 + .2 * i), bouts=(False, True))
    c = pts[-1]
    couronne(F, c, 8, 3.3 * t, .46 * t, VERTS[1], VERTS[3], leve=.55, tombe=.8, seg=3)
    couronne(F, c, 3, 1.6 * t, .26 * t, VERTS[2], VERTS[4], leve=1.6, tombe=.4)


def ginkgo(F, x, y, z, t=1.0):
    h = rnd.uniform(5.5, 8) * t
    tube(F, [(x, y, z - .3), (x, y, z + h * .5), (x, y, z + h * .8)], [.4 * t, .28 * t, .15 * t], n=6, cote=(1, 0, 0), coul=lambda i, cy, p: mel(TRONC, TRONC2, .5), bouts=(False, False))
    c1, c2 = lin('#6fa63c'), lin('#b9cc4e')
    for dx, dy, dz, r in ((0, 0, .78, 1.0), (.7, .3, .55, .78), (-.6, .5, .58, .8), (.1, -.75, .6, .75)):
        rr = r * h * .3
        boule(F, (x + dx * h * .3, y + dy * h * .3, z + h * dz), (rr, rr, rr * .85), mel(c1, c2, rnd.random() * .6 + .2 * dz), n=7, m=4)


def houppe(F, c, r, sombre, clair, n=6, m=3):
    """Une masse de feuillage : une boule aplatie, sombre dessous, claire dessus (la lumière vient d'en haut)."""
    d0 = len(F.v)
    r = np.broadcast_to(np.array(r, float), (3,))
    boule(F, c, r, clair, n=n, m=m)
    for i in range(d0, len(F.v)):
        F.c[i] = mel(sombre, clair, doux(.5 + (F.v[i][2] - c[2]) / (2 * r[2]) * 1.1))


def araucaria(F, x, y, z, t=1.0):
    """Le grand conifère du temps des dinosaures : un fût nu et, tout en haut, un parasol de houppes."""
    h = rnd.uniform(15, 23) * t; px, py = rnd.uniform(-.8, .8), rnd.uniform(-.8, .8)
    tube(F, [(x, y, z - .5), (x + px * .4, y + py * .4, z + h * .5), (x + px, y + py, z + h * .93)], [.75 * t, .5 * t, .22 * t], n=6, cote=(1, 0, 0),
         coul=lambda i, cy, p: mel(TRONC, TRONC2, .15 + .25 * i), bouts=(False, True))
    x, y = x + px, y + py
    R = h * rnd.uniform(.2, .26); a0 = rnd.random() * TAU
    sombre = mel(VERTS[0], (0, 0, 0), .25); clair = mel(VERTS[1], VERTS[2], rnd.uniform(.2, .7))
    houppe(F, (x, y, z + h * .97), (R * .66, R * .66, R * .4), sombre, mel(clair, VERTS[3], .3), n=7, m=4)
    for k in range(4):
        a = a0 + TAU * (k + rnd.uniform(-.2, .2)) / 4; rr = R * rnd.uniform(.56, .7)
        houppe(F, (x + R * .68 * math.cos(a), y + R * .68 * math.sin(a), z + h * (.88 + rnd.uniform(-.03, .02))), (rr, rr, rr * .6), sombre, clair, n=6, m=4)
    for k in range(1):                                      # une branche basse, plus petite
        a = a0 + 1 + 2.6 * k; zz = z + h * (.62 + .1 * k); rr = R * .34
        bx, by = x - px * .3 + R * .75 * math.cos(a), y - py * .3 + R * .75 * math.sin(a)
        tube(F, [(x - px * .3, y - py * .3, zz - R * .12), (bx, by, zz)], [.12 * t, .07 * t], n=3, cote=(0, 0, 1), coul=lambda i, cy, p: TRONC, bouts=(False, False), lisse=False)
        houppe(F, (bx, by, zz + rr * .2), (rr, rr, rr * .6), sombre, clair, n=6, m=4)


def rocher(F, x, y, z, s):
    c = mel(lin('#8f8a80'), lin('#bdb6a6'), rnd.random()); mousse = mel(c, VERTS[2], .55)
    d0 = len(F.v)
    boule(F, (x, y, z + s * .22), (s * rnd.uniform(1.0, 1.4), s * rnd.uniform(.8, 1.1), s * rnd.uniform(.55, .8)), c, n=7 if s > .4 else 5, m=4 if s > .4 else 3)
    for i in range(d0, len(F.v)):           # cabossé, et moussu sur le dessus
        vx, vy, vz = F.v[i]; k = 1 + .28 * (bruit((vx * 3, vy * 3, vz * 3), s) - .5)
        F.v[i] = (x + (vx - x) * k, y + (vy - y) * k, z + (vz - z) * k)
        F.c[i] = mel(mel(c, (0, 0, 0), .3 * (vz < z + s * .25)), mousse, doux((vz - z - s * .45) / (s * .3)))


def tronc_couche(F, x, y, z, long=3.0):
    a = rnd.random() * TAU; d = np.array([math.cos(a), math.sin(a), 0]) * long / 2
    c = np.array([x, y, z + .26])
    tube(F, [c - d, c - d * .3, c + d * .4, c + d], [.3, .28, .26, .24], n=7, cote=(0, 0, 1),
         coul=lambda i, cy, p: mel(mel(TRONC, TRONC2, .3 + .2 * i), VERTS[2], .5 * doux(cy * 2)), bouts=(True, True))


def ombre_sol(F, x, y, r, force=.42):
    """Une ombre douce peinte au sol sous une plante : un disque sombre au centre, invisible au bord."""
    c0 = F.som((x, y, relief(x, y) + .06), (force, 0, 0))
    bord = [F.som((x + r * math.cos(TAU * k / 8), y + r * math.sin(TAU * k / 8), relief(x + r * math.cos(TAU * k / 8), y + r * math.sin(TAU * k / 8)) + .06), (0, 0, 0)) for k in range(8)]
    for k in range(8): F.face([c0, bord[k], bord[(k + 1) % 8]])


def couleur_sol(x, y, r):
    mousse, herbe, terre, sable, sombre = lin('#5f9438'), lin('#86ab3f'), lin('#a8874a'), lin('#cdb372'), lin('#3f7436')
    t = bruit((x, y, 1), 9) * .6 + bruit((x, y, 2), 3.5) * .4
    t2 = bruit((x, y, 3), 14)
    c = mel(mousse, herbe, doux(t * 1.6 - .3))
    c = mel(c, terre, doux((t2 - .52) * 5) * .7 * (1 - doux((r - 30) / 20)))          # des plaques de terre nue dans la clairière
    c = mel(c, sable, .55 * math.exp(-((r - 16.2) / 2.6) ** 2))                        # la piste où marchent les animaux
    c = mel(c, sombre, doux((r - 40) / 50) * .5)
    for e in (LAC, MARE):
        d = dans(e, x, y)
        if d < 1.6: c = mel(lin('#d9c58c'), c, doux((d - 1.02) / .45))                  # une plage claire autour de l'eau
    return mel(c, lin('#8fb39a'), doux((r - 105) / 55) * .6)


# (Blender réoriente les faces à l'export : le sol peut sortir tourné vers le bas, le jeu le dessine donc des deux côtés.)
def paysage():
    """Renvoie (sol, eau, [plantes par quartier], ombres, lointain)."""
    S, E, Om, Lo = Forme(), Forme(), Forme(), Forme()
    # les plantes : celles de la clairière d'un côté, puis le tour par quartiers (le jeu ne dessine que ceux qu'on voit ;
    # un quartier qui toucherait le centre contiendrait toujours la caméra et serait toujours dessiné)
    Pls = [Forme() for _ in range(NSECT + 1)]
    def Pl_(x, y): return Pls[0] if math.hypot(x, y) < 24 else Pls[1 + int((math.atan2(y, x) % TAU) / TAU * NSECT) % NSECT]
    ray = [0, 2, 4, 6, 8, 10, 12, 14, 15.2, 17.2, 18.5, 20, 22, 25, 28, 32, 36, 41, 47, 54, 62, 72, 84, 98, 114, 132, 150]; ns = 48
    an = []
    for i, r in enumerate(ray):
        row = []
        for k in range(ns):
            a = TAU * (k + .5 * (i % 2)) / ns
            x, y = r * math.cos(a), r * math.sin(a)
            row.append(S.som((x, y, relief(x, y)), couleur_sol(x, y, r)))
            if r == 0: row = [row[0]] * ns; break
        an.append(row)
    for i in range(len(ray) - 1):
        for k in range(ns):
            k2 = (k + 1) % ns
            if i == 0: S.face([an[0][0], an[1][k2], an[1][k]])
            elif i % 2: S.face([an[i][k], an[i][k2], an[i + 1][k]]); S.face([an[i][k2], an[i + 1][k2], an[i + 1][k]])
            else: S.face([an[i][k], an[i + 1][k2], an[i + 1][k]]); S.face([an[i][k], an[i][k2], an[i + 1][k2]])
    # l'eau : claire au bord, profonde au milieu
    for e, niveau in ((LAC, -.32), (MARE, -.22)):
        c = E.som((e[0], e[1], niveau), lin('#2f86b4')); m = 28
        r1 = [E.som((e[0] + e[2] * .62 * math.cos(TAU * k / m), e[1] + e[3] * .62 * math.sin(TAU * k / m), niveau), lin('#3d9cc6')) for k in range(m)]
        r2 = [E.som((e[0] + e[2] * 1.2 * math.cos(TAU * k / m), e[1] + e[3] * 1.2 * math.sin(TAU * k / m), niveau), lin('#8fd3e2')) for k in range(m)]
        for k in range(m):
            k2 = (k + 1) % m
            E.face([c, r1[k], r1[k2]]); E.face([r1[k], r2[k], r2[k2], r1[k2]])

    def place(r0, r1, eau=1.25, piste=True, a0=0, a1=TAU):
        while True:
            a, r = a0 + (a1 - a0) * rnd.random(), math.sqrt(r0 * r0 + (r1 * r1 - r0 * r0) * rnd.random())
            x, y = r * math.cos(a), r * math.sin(a)
            if piste and 13.6 < r < 19: continue
            if dans(LAC, x, y) > eau and dans(MARE, x, y) > eau: return x, y, relief(x, y)
    # le premier plan : des touffes basses dans la clairière, hors de la piste et du centre
    for i in range(34):
        x, y, z = place(9, 22)
        if i % 5 == 0: prele(Pl_(x, y), x, y, z, 4, .8)
        elif i % 5 == 1: rocher(Pl_(x, y), x, y, z, rnd.uniform(.14, .3))
        else: touffe(Pl_(x, y), x, y, z, rnd.uniform(.7, 1.15))
    for i in range(16):                                    # quelques cailloux plats jusqu'au milieu
        x, y, z = place(3, 13, piste=False); rocher(Pl_(x, y), x, y, z - .05, rnd.uniform(.08, .16))
    # le premier plan, tout près des animaux : des touffes, de petites fougères et des prêles basses, des deux côtés
    # d'une allée laissée libre (c'est là que se tiennent les animaux, le bus, la maison)
    n = 0
    while n < 58:
        x, y, z = place(4.5, 13.4, piste=False)
        if abs(y) < 3.4: continue
        k = n % 8; n += 1
        if k < 4: touffe(Pl_(x, y), x, y, z, rnd.uniform(.55, 1.0))
        elif k < 6: t = rnd.uniform(.45, .7); fougere(Pl_(x, y), x, y, z, t); ombre_sol(Om, x, y, 1.3 * t, .28)
        elif k == 6: prele(Pl_(x, y), x, y, z, 3, .7)
        else: s = rnd.uniform(.16, .34); rocher(Pl_(x, y), x, y, z, s); ombre_sol(Om, x + .2 * s, y, 1.6 * s, .3)
    # le tour de la clairière
    for i in range(45):
        x, y, z = place(22, 60)
        k = i % 9
        if k < 4: t = rnd.uniform(.8, 1.4); fougere(Pl_(x, y), x, y, z, t); ombre_sol(Om, x, y, 1.5 * t, .3)
        elif k < 6: t = rnd.uniform(.8, 1.25); cycas(Pl_(x, y), x, y, z, t); ombre_sol(Om, x, y, 2.4 * t)
        elif k == 6: s = rnd.uniform(.5, 1.5); rocher(Pl_(x, y), x, y, z, s); ombre_sol(Om, x + .3 * s, y, 1.7 * s, .35)
        elif k == 7: prele(Pl_(x, y), x, y, z, 6, 1.7)
        else: tronc_couche(Pl_(x, y), x, y, z, rnd.uniform(2.5, 4)); fougere(Pl_(x, y), x + 1, y + .6, relief(x + 1, y + .6), .7)
    for i in range(25):
        x, y, z = place(60, 96)
        k = i % 5
        if k < 2: fougere_arbre(Pl_(x, y), x, y, z, rnd.uniform(.9, 1.3)); ombre_sol(Om, x, y, 3.6)
        elif k == 2: ginkgo(Pl_(x, y), x, y, z); ombre_sol(Om, x, y, 4.2)
        elif k == 3: cycas(Pl_(x, y), x, y, z, 1.5); ombre_sol(Om, x, y, 3.4)
        else: fougere(Pl_(x, y), x, y, z, 1.8)
    for i in range(17):                                    # les grands araucarias, loin
        x, y, z = place(99, 128, eau=1.1); araucaria(Pl_(x, y), x, y, z); ombre_sol(Om, x, y, 6, .5)
    for e, nb in ((LAC, 15), (MARE, 6)):                  # des prêles au bord de l'eau
        for i in range(nb):
            a = rnd.random() * TAU
            x, y = e[0] + e[2] * 1.22 * math.cos(a), e[1] + e[3] * 1.22 * math.sin(a)
            prele(Pl_(x, y), x, y, relief(x, y), 5, rnd.uniform(1.4, 2.4))
    # la lisière de la forêt : une frange de cimes arrondies au pied des collines, d'où dépassent quelques houppes
    nl = 120; rangs = []
    for k in range(nl):
        a = TAU * k / nl
        hh = 4.5 + 5 * bruit((math.cos(a) * 14, math.sin(a) * 14, 4), 1.0) + 2.2 * (.5 + .5 * math.sin(k * 1.05)) ** 2
        c = mel(mel(VERTS[1], VERTS[5], bruit((math.cos(a) * 9, math.sin(a) * 9, 8), 1.0)), VERTS[3], .4)
        pts = []
        for r, f, cc in ((136, 0, mel(VERTS[0], c, .2)), (137, .6, mel(VERTS[0], c, .6)), (140, 1.0, c), (148, .9, mel(c, VERTS[0], .3))):
            x, y = r * math.cos(a), r * math.sin(a)
            pts.append(Lo.som((x, y, relief(x, y) - 1 + (hh + 1) * f), cc))
        rangs.append(pts)
    for k in range(nl):
        k2 = (k + 1) % nl
        for j in range(3): Lo.face([rangs[k][j], rangs[k2][j], rangs[k2][j + 1], rangs[k][j + 1]])
    # les montagnes : deux crêtes douces, la plus lointaine plus bleue, et un volcan qui fume
    for r, h0, dh, c_bas, c_haut, graine in ((176, 12, 30, lin('#6c9a84'), lin('#a5c2b0'), 3), (222, 26, 66, lin('#86a9c2'), lin('#e4eef4'), 11)):
        nm = 72; crete = []
        for k in range(nm):
            a = TAU * k / nm
            h = h0 + dh * (bruit((math.cos(a) * 3 + graine, math.sin(a) * 3, graine), 1.0) * .6 + bruit((math.cos(a) * 9, math.sin(a) * 9, graine), 1.0) * .4)
            x, y = r * math.cos(a), r * math.sin(a)
            crete.append((Lo.som((x * .9, y * .9, 4), c_bas), Lo.som((x, y, h * .6), mel(c_bas, c_haut, .5)), Lo.som((x * 1.05, y * 1.05, h), c_haut)))
        for k in range(nm):
            k2 = (k + 1) % nm
            for j in range(2): Lo.face([crete[k][j], crete[k2][j], crete[k2][j + 1], crete[k][j + 1]])
    vx, vy = 150, 150                                       # le volcan, au fond à droite
    ts = [0, .3, .62, .9, 1.0]
    tube(Lo, [(vx, vy, 4 + 74 * t) for t in ts], [70, 42, 22, 11, 9], n=12, cote=(1, 0, 0), bouts=(False, True),
         coul=lambda i, cy, p: mel(lin('#6f7f86'), lin('#b9a9a2'), i / 4) if i < 4 else lin('#e2703a'))
    for j in range(5):                                      # sa fumée
        s = 7 + 3.5 * j
        boule(Lo, (vx + 5 * j * j * .5, vy - 3 * j, 86 + 11 * j), (s, s, s * .8), mel(lin('#d8d2cc'), lin('#ffffff'), j / 5), n=7, m=3)
    for i in range(9):                                      # des nuages
        a = TAU * (i + rnd.random() * .6) / 9; r = 150 + 60 * rnd.random(); h = 70 + 30 * rnd.random()
        x, y = r * math.cos(a), r * math.sin(a)
        for j in range(4):
            s = (9 + 7 * rnd.random()) * (1 - .25 * abs(j - 1.5))
            boule(Lo, (x + (j - 1.5) * 11 * math.sin(a), y - (j - 1.5) * 11 * math.cos(a), h + rnd.uniform(-1, 2.5)), (s, s, s * .5), mel(lin('#ffffff'), lin('#f4e3d6'), rnd.random() * .5), n=7, m=3)
    return S, E, Pls, Om, Lo


# ------------------------------------------------------------------ pour comparer les tailles
def enfant():
    """1,20 m : la taille d'un enfant de 7 ans environ. Il fait coucou."""
    F = Forme()
    peau, pull, pant, chev, chauss = lin('#f1c9a5'), lin('#e8483a'), lin('#33507a'), lin('#5a3a22'), lin('#f2f2f2')
    for sy in (1, -1):
        tube(F, [(0, sy * .075, .08), (0, sy * .08, .32), (0, sy * .08, .56)], [.05, .055, .065], n=6, cote=(1, 0, 0), coul=lambda i, cy, p: pant)
        boule(F, (.035, sy * .075, .045), (.1, .055, .045), chauss, n=6, m=3)
    tube(F, [(0, 0, .5), (0, 0, .62), (0, 0, .8), (0, 0, .9)], [.14, .15, .15, .09], [.09, .1, .1, .07], n=8, cote=Y, coul=lambda i, cy, p: pull if i else pant)
    tube(F, [(0, .16, .86), (0, .24, .7), (.02, .26, .56)], [.04, .038, .035], n=6, cote=(1, 0, 0), coul=lambda i, cy, p: pull if i < 2 else peau)
    tube(F, [(0, -.16, .86), (0, -.3, .98), (0, -.36, 1.14)], [.04, .038, .035], n=6, cote=(1, 0, 0), coul=lambda i, cy, p: pull if i < 2 else peau)
    boule(F, (0, -.37, 1.17), .045, peau, n=6, m=4); boule(F, (.02, .26, .53), .045, peau, n=6, m=4)
    tube(F, [(0, 0, .88), (0, 0, .95)], [.04, .04], n=6, cote=(1, 0, 0), coul=lambda i, cy, p: peau)
    boule(F, (0, 0, 1.06), (.125, .12, .135), peau, n=10, m=7)
    boule(F, (-.02, 0, 1.1), (.135, .13, .12), chev, n=10, m=5)
    for sy in (1, -1):
        boule(F, (.115, sy * .045, 1.06), .016, lin('#16110f'), n=5, m=3)
    tube(F, [(.118, -.035, 1.005), (.126, 0, .995), (.118, .035, 1.005)], [.007, .008, .007], n=4, cote=(1, 0, 0), coul=lambda i, cy, p: lin('#a5463a'))
    return F


def bus():
    """12 m de long, 2,5 m de large, 3 m de haut : un bus de ville."""
    F = Forme()
    jaune, gris, vitre, noir = lin('#f2b632'), lin('#3d4450'), lin('#9fd3ea'), lin('#22252b')
    xs = [-6, -5.9, 5.75, 6.0]
    tube(F, [(x, 0, 1.75) for x in xs], [1.15, 1.25, 1.25, 1.1], [1.15, 1.25, 1.25, 1.0], H2=[1.3, 1.4, 1.4, 1.3], cote=Y, n=12, e=5,
         coul=lambda i, cy, p: jaune if cy < .8 else lin('#f7f1e0'))
    for sy in (1, -1):
        boite(F, (-.2, sy * 1.255, 2.2), (5.2, .012, .45), vitre)
        boite(F, (4.6, sy * 1.262, 1.35), (.45, .012, .8), lin('#6fa8c4'))
        boite(F, (0, sy * 1.262, 1.0), (5.9, .01, .06), lin('#d8483a'))
        for x in (-3.9, 3.7):
            tube(F, [(x, sy * .95, .5), (x, sy * 1.28, .5)], [.5, .5], n=12, cote=(1, 0, 0), coul=lambda i, cy, p: noir, lisse=False)
            tube(F, [(x, sy * 1.28, .5), (x, sy * 1.3, .5)], [.24, .24], n=8, cote=(1, 0, 0), coul=lambda i, cy, p: lin('#c9ccd2'), lisse=False)
    boite(F, (6.0, 0, 2.15), (.03, 1.0, .5), vitre)
    for sy in (1, -1): boule(F, (6.02, sy * .8, .9), (.05, .16, .12), lin('#fff6c8'), n=6, m=3)
    boite(F, (6.0, 0, .55), (.06, 1.2, .1), gris)
    return F


def maison():
    """8 m de large, 7 m de haut au faîte : une maison à un étage."""
    F = Forme()
    mur, toit, porte, vitre, pierre = lin('#f3e6c8'), lin('#c2573a'), lin('#5a8a6a'), lin('#9fd3ea'), lin('#b7ab98')
    L, D, Hm, Hf = 4.0, 3.0, 4.6, 7.0
    boite(F, (0, 0, Hm / 2), (L, D, Hm / 2), mel(mur, pierre, .2), mur)
    for sx in (1, -1):
        F.face([F.som((sx * L, -D, Hm), mur), F.som((sx * L, D, Hm), mur), F.som((sx * L, 0, Hf), mur)], False)
    for sy in (1, -1):
        quad(F, [(-L - .3, sy * (D + .35), Hm - .25), (L + .3, sy * (D + .35), Hm - .25), (L + .3, 0, Hf + .05), (-L - .3, 0, Hf + .05)], [mel(toit, (0, 0, 0), .15)] * 2 + [toit] * 2)
    boite(F, (-2.2, .8, 6.6), (.35, .35, .9), pierre)
    for sy in (1, -1):
        boite(F, (0, sy * (D + .02), 1.05), (.55, .03, 1.05), porte)
        boule(F, (.35, sy * (D + .06), 1.05), .06, lin('#e2b54a'), n=5, m=3)
        for x, z in ((-2.4, 1.5), (2.4, 1.5), (-2.4, 3.6), (0, 3.6), (2.4, 3.6)):
            boite(F, (x, sy * (D + .02), z), (.6, .03, .55), vitre)
            boite(F, (x, sy * (D + .03), z - .62), (.72, .05, .06), lin('#ffffff'))
    return F


if __name__ == '__main__':
    bpy.ops.wm.read_factory_settings(use_empty=True)
    mat, lum = materiau('decor'), materiau('lumiere')
    M, Vt, Ry = musee()
    stats = {}
    S, E, Pls, Om, Lo = paysage()
    for nom, F, m in [('musee', M, mat), ('musee_vitres', Vt, lum), ('musee_rayons', Ry, lum), ('socle', socle(), mat), ('sol', S, mat), ('eau', E, mat),
                      ('ombres', Om, mat), ('lointain', Lo, mat), ('enfant', enfant(), mat), ('bus', bus(), mat), ('maison', maison(), mat)] \
                     + [('plantes%d' % i, F, mat) for i, F in enumerate(Pls)]:
        F.objet(nom, m); stats[nom] = F.tris()
    f = os.path.join(ICI, '..', 'modeles', 'decor.glb')
    bpy.ops.export_scene.gltf(filepath=f, export_format='GLB', export_yup=True, export_vertex_color='ACTIVE', export_all_vertex_colors=False,
                              export_animations=False, export_cameras=False, export_lights=False, export_texcoords=False)
    print(f"decor: {os.path.getsize(f) // 1024} Ko, triangles {stats}")
