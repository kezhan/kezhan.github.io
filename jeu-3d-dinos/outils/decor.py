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
def relief(x, y):
    r = math.hypot(x, y)
    k = doux((r - 36) / 30)
    return k * (2.5 + 2.2 * math.sin(x * .09 + 1) * math.cos(y * .07) + 1.6 * math.sin(x * .05 - y * .06 + 2))


def feuille(F, a, d, long, larg, coul, coul2, tombe=.5, n=3):
    a = np.array(a, float); d = unit(d)
    b = a + d * long; b[2] = max(a[2] - long * .2, a[2] + (b[2] - a[2]) - long * tombe * .5)
    # (trois anneaux et pas de bouchons : 12 triangles par feuille au lieu de 20, et il y en a plus de 500)
    pointe(F, a, b, larg, coul, n=n, coul2=coul2, courbe=(0, 0, long * tombe * .55), cote=np.cross(d, (0, 0, 1)), aplat=.25, ts=(0, .5, 1.0), bouts=(False, False))


def plante_feuilles(F, base, nb, long, larg, c1, c2, lever=.6, tombe=.5):
    for i in range(nb):
        a = TAU * (i + rnd.random() * .5) / nb
        d = (math.cos(a), math.sin(a), lever * (.7 + .6 * rnd.random()))
        feuille(F, base, d, long * (.8 + .4 * rnd.random()), larg, c1, c2, tombe)


# (Blender réoriente les faces à l'export : le sol peut sortir tourné vers le bas, le jeu le dessine donc des deux côtés.)
def paysage():
    F = Forme()
    herbe = [lin('#4f8a2e'), lin('#6c9c36'), lin('#8aa040'), lin('#ac8e46')]
    ray = [0, 3, 6, 9, 12, 15, 18, 21, 24, 27, 30, 33, 36, 41, 47, 55, 64, 76, 90]; ns = 48
    an = []
    for i, r in enumerate(ray):
        row = []
        for k in range(ns):
            a = TAU * k / ns
            x, y = r * math.cos(a), r * math.sin(a)
            t = .5 + .5 * math.sin(x * .13 + y * .07) * math.cos(y * .11 - 1)
            t2 = .5 + .5 * math.sin(x * .37 - y * .29 + 2) * math.sin(y * .41 + x * .08)
            c = mel(herbe[1], herbe[0], t) if r > 30 else mel(mel(herbe[3], herbe[2], doux(t2 * 1.4 - .1)), herbe[1], .6 * doux((t - .55) * 3))
            if r > 14 and r < 20: c = mel(c, lin('#b89a58'), .4)        # la piste où marchent les animaux
            if r > 80: c = mel(c, lin('#8fb3a0'), .5)
            row.append(F.som((x, y, relief(x, y)), c))
            if r == 0: row = [row[0]] * ns; break
        an.append(row)
    for i in range(len(ray) - 1):
        for k in range(ns):
            k2 = (k + 1) % ns
            if i == 0: F.face([an[0][0], an[1][k2], an[1][k]])
            else: F.face([an[i][k], an[i][k2], an[i + 1][k2], an[i + 1][k]])
    # une mare
    ex, ey = 30, -33
    c = F.som((ex, ey, relief(ex, ey) + .12), lin('#7cc4d8')); bord = []
    for k in range(16):
        a = TAU * k / 16
        x, y = ex + 9 * math.cos(a), ey + 5.5 * math.sin(a)
        bord.append(F.som((x, y, relief(ex, ey) + .12), lin('#4f9fc0')))
    for k in range(16): F.face([c, bord[k], bord[(k + 1) % 16]], False)
    # des montagnes rondes, loin
    for k in range(13):
        a = TAU * (k + rnd.random() * .5) / 13; r = 100 + 18 * rnd.random(); h = 16 + 22 * rnd.random()
        x, y = r * math.cos(a), r * math.sin(a)
        ts = [0, .35, .7, 1]
        tube(F, [(x, y, -1 + h * t) for t in ts], [h * 1.3 * (1 - t) ** .8 + .5 for t in ts], n=7, cote=(1, 0, 0), bouts=(False, True), lisse=False,
             coul=lambda i, cy, p: mel(lin('#5f8f86'), lin('#a9c6d8'), i / 3))
    # la végétation, hors de la clairière
    v1, v2, v3 = lin('#2f6b3f'), lin('#4f9a4a'), lin('#86c05a')
    tronc = lin('#6b4a34')
    def place(r0, r1, evite_mare=True):
        while True:
            a, r = rnd.random() * TAU, r0 + (r1 - r0) * rnd.random()
            x, y = r * math.cos(a), r * math.sin(a)
            if not evite_mare or math.hypot((x - ex) / 10.5, (y - ey) / 7) > 1: return x, y, relief(x, y)
    for i in range(15):        # de grands conifères en étages (comme les araucarias)
        x, y, z = place(44, 74); h = 13 + 9 * rnd.random()
        tube(F, [(x, y, z - .5), (x, y, z + h * .5), (x, y, z + h)], [.55, .4, .12], n=5, cote=(1, 0, 0), coul=lambda i, cy, p: tronc, bouts=(False, True))
        for j in range(5):
            f = j / 4; zz = z + h * (.42 + .5 * f); rr = (3.6 - 2.2 * f) * (.85 + .3 * rnd.random())
            tube(F, [(x, y, zz - rr * .28), (x, y, zz), (x, y, zz + rr * .5)], [rr, rr * .7, .05], n=7, cote=(1, 0, 0), lisse=False,
                 coul=lambda i, cy, p: mel(v1, v2, i / 2 * .7 + .15 * (j % 2)))
    for i in range(16):        # des cycas : un tronc trapu, une couronne de palmes
        x, y, z = place(38, 62); h = 1.4 + 1.6 * rnd.random()
        tube(F, [(x, y, z - .3), (x, y, z + h)], [.42, .34], n=6, cote=(1, 0, 0), coul=lambda i, cy, p: mel(tronc, lin('#8a6a4a'), i), bouts=(False, True), lisse=False)
        plante_feuilles(F, (x, y, z + h), 9, 2.9, .34, v1, v2, lever=.75, tombe=.7)
    for i in range(34):        # des fougères
        x, y, z = place(35.5, 64)
        plante_feuilles(F, (x, y, z), 7, 1.9, .3, v2, v3, lever=.9, tombe=.6)
    for i in range(30):        # de petites fougères, des cycas et des cailloux au bord de la clairière
        x, y, z = place(22, 34, False)
        if i % 4 == 0:
            h = .8 + .8 * rnd.random()
            tube(F, [(x, y, z - .2), (x, y, z + h)], [.3, .24], n=6, cote=(1, 0, 0), coul=lambda i, cy, p: mel(tronc, lin('#8a6a4a'), i), bouts=(False, True), lisse=False)
            plante_feuilles(F, (x, y, z + h), 8, 2.1, .26, v1, v2, lever=.75, tombe=.7)
        elif i % 4 == 1:
            sz = .35 + .6 * rnd.random()
            boule(F, (x, y, z + sz * .2), (sz * 1.3, sz, sz * .7), mel(lin('#9a9488'), lin('#c2bcae'), rnd.random()), n=6, m=3, lisse=False)
        else: plante_feuilles(F, (x, y, z), 6, 1.3, .22, v2, v3, lever=.9, tombe=.6)
    for i in range(9):         # des prêles au bord de l'eau
        a = rnd.random() * TAU
        x, y = ex + 10.5 * math.cos(a), ey + 6.8 * math.sin(a); z = relief(x, y)
        for j in range(5):
            dx, dy, h = rnd.uniform(-.7, .7), rnd.uniform(-.7, .7), rnd.uniform(1.6, 3.2)
            tube(F, [(x + dx, y + dy, z), (x + dx, y + dy, z + h)], [.07, .03], n=4, cote=(1, 0, 0), coul=lambda i, cy, p: mel(v2, v3, i), bouts=(False, True), lisse=False)
    for i in range(14):        # des rochers
        x, y, z = place(35, 66); s = .6 + 1.4 * rnd.random()
        boule(F, (x, y, z + s * .2), (s * 1.3, s, s * .7), mel(lin('#9a9488'), lin('#c2bcae'), rnd.random()), n=6, m=3, lisse=False)
    for i in range(7):         # des nuages
        a = TAU * (i + rnd.random() * .6) / 7; r = 70 + 40 * rnd.random(); h = 42 + 18 * rnd.random()
        x, y = r * math.cos(a), r * math.sin(a)
        for j in range(4):
            s = 5 + 4 * rnd.random()
            boule(F, (x + (j - 1.5) * 6 * math.sin(a), y - (j - 1.5) * 6 * math.cos(a), h + rnd.uniform(-1, 1.5)), (s, s, s * .55), lin('#ffffff'), n=7, m=4)
    return F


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
    for nom, F, m in (('musee', M, mat), ('musee_vitres', Vt, lum), ('musee_rayons', Ry, lum), ('socle', socle(), mat), ('paysage', paysage(), mat),
                      ('enfant', enfant(), mat), ('bus', bus(), mat), ('maison', maison(), mat)):
        F.objet(nom, m); stats[nom] = F.tris()
    f = os.path.join(ICI, '..', 'modeles', 'decor.glb')
    bpy.ops.export_scene.gltf(filepath=f, export_format='GLB', export_yup=True, export_vertex_color='ACTIVE', export_all_vertex_colors=False,
                              export_animations=False, export_cameras=False, export_lights=False, export_texcoords=False)
    print(f"decor: {os.path.getsize(f) // 1024} Ko, triangles {stats}")
