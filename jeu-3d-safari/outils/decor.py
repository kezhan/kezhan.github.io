# Le décor du grand safari : la jeep et sa roue, les arbres, les rochers, la glace.   python3 outils/decor.py -> ../modeles/decor.glb
# Chaque pièce est un petit maillage à facettes, coloré par sommet, posé à l'origine : le jeu en sème des dizaines d'exemplaires.
# Pas de cactus dans ce désert : le Sahara n'en a pas (les cactus viennent d'Amérique). On y trouve des palmiers dattiers et des buissons secs.
import sys, os, math, random
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from safarilib import *

ICI = os.path.dirname(os.path.abspath(__file__))
rnd = random.Random(11)
Z = np.array([0.0, 0.0, 1.0])


def quad(F, pts, c):
    cs = c if isinstance(c, list) else [c] * len(pts)
    F.face([F.som(p, cs[i]) for i, p in enumerate(pts)], False)


def boite(F, c, d, coul, haut=None):
    c = np.array(c, float); d = np.array(d, float)
    s = lambda v: c + d * v
    ch = haut or coul
    for f in ([(-1, 1, -1), (1, 1, -1), (1, -1, -1), (-1, -1, -1)], [(-1, -1, 1), (1, -1, 1), (1, 1, 1), (-1, 1, 1)],
              [(-1, -1, -1), (1, -1, -1), (1, -1, 1), (-1, -1, 1)], [(1, 1, -1), (-1, 1, -1), (-1, 1, 1), (1, 1, 1)],
              [(-1, 1, -1), (-1, -1, -1), (-1, -1, 1), (-1, 1, 1)], [(1, -1, -1), (1, 1, -1), (1, 1, 1), (1, -1, 1)]):
        quad(F, [s(v) for v in f], [ch if v[2] > 0 else coul for v in f])


def caillou(F, c, r, coul, coul2, n=7, m=5, bruit=.22, aplat=1.0):
    """Une boule cabossée à facettes : rocher, feuillage, bloc de glace."""
    d0 = len(F.v)
    boule(F, c, r, coul, n=n, m=m, lisse=False)
    c = np.array(c, float)
    for i in range(d0, len(F.v)):
        p = np.array(F.v[i]); k = 1 + bruit * (rnd.random() - .5) * 2
        q = c + (p - c) * k; q[2] = c[2] + (q[2] - c[2]) * aplat
        F.v[i] = tuple(q)
        t = doux((p[2] - c[2]) / (np.max(np.broadcast_to(r, (3,))) * 1.2) * .5 + .5)
        F.c[i] = mel(coul2, coul, t * (.8 + .4 * rnd.random()))


def branche(F, pts, r0, r1, coul, n=5):
    N = len(pts)
    tube(F, pts, [r0 + (r1 - r0) * i / (N - 1) for i in range(N)], n=n, cote=(0, 1, 0.01), coul=lambda i, cy, p: mel(coul, mel(coul, (0, 0, 0), .35), .5 - .5 * cy), lisse=False)


# ------------------------------------------------------------------ la jeep (x vers l'avant), sans ses roues
def jeep():
    F = Forme()
    vert, vert2, sable = lin('#5f8a3c'), lin('#48702c'), lin('#e9d9a8')
    noir, gris, rouge, cuir = lin('#26262a'), lin('#9aa0a6'), lin('#d8452e'), lin('#a8683a')
    boite(F, (0, 0, .62), (1.75, .8, .2), vert2, vert)                     # le châssis
    boite(F, (1.1, 0, 1.0), (.62, .74, .2), vert, lin('#6d9a46'))          # le capot
    boite(F, (-.35, .76, 1.0), (.85, .05, .22), vert, vert)                # les flancs
    boite(F, (-.35, -.76, 1.0), (.85, .05, .22), vert, vert)
    boite(F, (-1.25, 0, 1.0), (.08, .74, .22), vert, vert)                 # l'arrière
    boite(F, (-.2, 0, .86), (1.0, .7, .05), lin('#3a3a3a'))                # le plancher
    for y in (.34, -.34):                                                 # deux sièges à l'avant
        boite(F, (.02, y, 1.02), (.2, .24, .07), cuir); boite(F, (-.2, y, 1.3), (.06, .24, .28), cuir)
    boite(F, (-.85, 0, 1.02), (.2, .6, .07), cuir); boite(F, (-1.07, 0, 1.3), (.06, .6, .26), cuir)        # la banquette
    for y in (.72, -.72):                                                 # le cadre du pare-brise, les arceaux
        branche(F, [(.5, y, 1.2), (.42, y, 1.85)], .035, .035, noir)
        branche(F, [(-1.2, y, 1.2), (-1.2, y, 2.0), (.3, y, 2.05), (.42, y, 1.85)], .04, .04, noir)
    branche(F, [(.42, -.72, 1.85), (.42, .72, 1.85)], .035, .035, noir)
    branche(F, [(-1.2, -.72, 2.0), (-1.2, .72, 2.0)], .04, .04, noir)
    quad(F, [(-1.22, -.78, 2.05), (.34, -.78, 2.1), (.34, .78, 2.1), (-1.22, .78, 2.05)], sable)            # la toile du toit
    quad(F, [(-1.22, .78, 2.05), (.34, .78, 2.1), (.34, -.78, 2.1), (-1.22, -.78, 2.05)], mel(sable, noir, .3))
    quad(F, [(.5, -.66, 1.22), (.5, .66, 1.22), (.43, .66, 1.8), (.43, -.66, 1.8)], lin('#bfe4f2'))         # la vitre
    quad(F, [(.5, .66, 1.22), (.5, -.66, 1.22), (.43, -.66, 1.8), (.43, .66, 1.8)], lin('#bfe4f2'))
    boite(F, (1.78, 0, .6), (.08, .86, .1), gris)                         # les pare-chocs
    boite(F, (-1.78, 0, .6), (.06, .86, .09), gris)
    for y in (.5, -.5):
        boule(F, (1.72, y, 1.0), (.06, .14, .14), lin('#fff6c8'), n=8, m=4, lisse=False)                  # les phares
        boite(F, (-1.34, y * 1.2, 1.05), (.02, .08, .06), rouge)
    boite(F, (1.73, 0, .98), (.02, .3, .13), noir)                        # la calandre
    for y, s in ((.86, 1), (-.86, -1)):                                   # les garde-boue
        for x in (1.1, -1.05):
            boite(F, (x, y, .98), (.5, .12, .04), vert2)
    tube(F, [(-1.42, 0, 1.05), (-1.62, 0, 1.05)], [.36, .36], n=12, cote=(0, 1, 0), coul=lambda i, cy, p: noir, lisse=False)   # la roue de secours
    branche(F, [(.3, .34, 1.05), (.18, .34, 1.42)], .025, .025, noir)     # le volant
    tube(F, [(.2, .34, 1.4), (.16, .34, 1.44)], [.17, .17], n=10, cote=(0, 1, 0), coul=lambda i, cy, p: noir, lisse=False)
    return F


def roue():
    F = Forme()
    noir, gris = lin('#232326'), lin('#c9ccd0')
    tube(F, [(0, -.14, 0), (0, .14, 0)], [.42, .42], n=14, cote=(1, 0, 0), coul=lambda i, cy, p: noir, lisse=False)
    tube(F, [(0, -.16, 0), (0, .16, 0)], [.2, .2], n=8, cote=(1, 0, 0), coul=lambda i, cy, p: gris, lisse=False)
    return F


# ------------------------------------------------------------------ la savane
def acacia():
    """L'acacia parasol : un tronc qui se divise, une couronne plate et large."""
    F = Forme()
    bois, bois2 = lin('#7a5a3a'), lin('#5a4028')
    v1, v2 = lin('#7f9a3a'), lin('#4f6e26')
    branche(F, [(0, 0, 0), (.15, .05, 1.6), (.1, 0, 3.0)], .34, .22, bois, n=6)
    for a, L, h in ((0.3, 2.6, 5.6), (2.3, 2.9, 5.8), (4.3, 2.4, 5.5), (5.4, 1.4, 6.0)):
        b = (math.cos(a) * L, math.sin(a) * L, h)
        branche(F, [(.1, 0, 2.9), (b[0] * .45, b[1] * .45, 4.4), b], .17, .07, bois2, n=5)
        caillou(F, (b[0], b[1], h + .25), (2.3, 2.3, .55), v1, v2, n=8, m=4, bruit=.18)
    caillou(F, (0, 0, 6.3), (2.8, 2.8, .6), v1, v2, n=9, m=4, bruit=.18)
    return F


def touffe():
    F = Forme()
    c1, c2 = lin('#d9c26a'), lin('#9a8a3a')
    for i in range(7):
        a = TAU * i / 7 + rnd.random(); L = .5 + rnd.random() * .5
        b = (math.cos(a) * L * .5, math.sin(a) * L * .5, L)
        pointe(F, (math.cos(a) * .08, math.sin(a) * .08, 0), b, .06, c2, n=3, coul2=c1, courbe=(math.cos(a) * .12, math.sin(a) * .12, 0), lisse=False)
    return F


def termitiere():
    F = Forme()
    t1, t2 = lin('#b9683a'), lin('#8a4a2a')
    caillou(F, (0, 0, .7), (.9, .8, 1.0), t1, t2, bruit=.2)
    caillou(F, (.1, .1, 1.7), (.5, .5, .9), t1, t2, bruit=.2)
    caillou(F, (-.45, .2, 1.1), (.35, .35, .7), t1, t2, bruit=.2)
    return F


def rocher():
    F = Forme()
    caillou(F, (0, 0, .5), (1.3, 1.0, .85), lin('#b0a79a'), lin('#6f675e'), bruit=.3)
    caillou(F, (.9, .5, .3), (.7, .6, .5), lin('#a59c90'), lin('#6f675e'), bruit=.3)
    return F


# ------------------------------------------------------------------ la forêt
def arbre():
    """Un géant de la forêt : un tronc droit à contreforts, une couronne tout en haut, des lianes."""
    F = Forme()
    bois, bois2 = lin('#6a5440'), lin('#4a3a2c')
    v = [lin('#2f7a3a'), lin('#1f5a2c'), lin('#3f8f3f'), lin('#256a36')]
    branche(F, [(0, 0, 0), (0, 0, 4), (.2, .1, 9), (.1, 0, 13)], .75, .4, bois, n=7)
    for i in range(5):
        a = TAU * i / 5 + .3
        quad(F, [(math.cos(a) * .5, math.sin(a) * .5, 0), (math.cos(a) * 2.0, math.sin(a) * 2.0, 0), (math.cos(a) * .6, math.sin(a) * .6, 2.6)], bois2)
        quad(F, [(math.cos(a) * .6, math.sin(a) * .6, 2.6), (math.cos(a) * 2.0, math.sin(a) * 2.0, 0), (math.cos(a) * .5, math.sin(a) * .5, 0)], bois2)
    for k, (x, y, z, r) in enumerate([(0, 0, 14.5, 4.6), (3.2, 1.0, 12.8, 3.2), (-2.8, 1.8, 13.2, 3.4), (.5, -3.2, 12.6, 3.0), (-1.5, -1.5, 16.2, 2.8)]):
        caillou(F, (x, y, z), (r, r, r * .62), v[k % 4], v[(k + 1) % 4], n=8, m=5, bruit=.22)
    for a, L in ((1.0, 6.5), (3.4, 8.0), (5.0, 5.0)):
        x, y = math.cos(a) * 2.6, math.sin(a) * 2.6
        branche(F, [(x, y, 12.5), (x * 1.05, y * 1.05, 12.5 - L * .5), (x * .95, y * .95, 12.5 - L)], .05, .035, lin('#3f6a2e'), n=3)
    return F


def palmier(dattes=False):
    F = Forme()
    bois = lin('#8a6a48') if dattes else lin('#7a6248')
    v1, v2 = (lin('#6f9a4a'), lin('#4a7434')) if dattes else (lin('#3f9a44'), lin('#27702f'))
    H = 6.5
    tronc = [(0.0, 0, 0), (.35, 0, H * .35), (.5, 0, H * .7), (.4, 0, H)]
    branche(F, tronc, .3, .2, bois, n=6)
    for i in range(9):
        a = TAU * i / 9 + .2; L = 3.2 + .5 * (i % 2)
        dx, dy = math.cos(a), math.sin(a)
        pts = [(.4 + dx * L * t, dy * L * t, H + 1.1 * math.sin(math.pi * t * .9) - 1.9 * t * t) for t in (0, .25, .5, .75, 1)]
        tube(F, pts, [.06, .34, .38, .28, .03], [.03, .04, .04, .03, .01], cote=(-dy, dx, 0), n=4, coul=lambda i, cy, p: mel(v2, v1, i / 4), lisse=False)
    if dattes:
        for a in (.5, 2.6, 4.4):
            caillou(F, (.4 + math.cos(a) * .35, math.sin(a) * .35, H - .45), (.2, .2, .32), lin('#c9762a'), lin('#8a4a1a'), n=5, m=3, bruit=.1)
    return F


def fougere():
    """Une plante basse à grandes feuilles."""
    F = Forme()
    v1, v2 = lin('#4fae4a'), lin('#2a7a36')
    for i in range(8):
        a = TAU * i / 8 + rnd.random() * .4; L = 1.3 + rnd.random() * .6
        dx, dy = math.cos(a), math.sin(a)
        pts = [(dx * L * t, dy * L * t, .15 + 1.3 * math.sin(math.pi * t * .8) * .8) for t in (0, .3, .6, 1)]
        tube(F, pts, [.05, .3, .26, .02], [.02, .03, .03, .01], cote=(-dy, dx, 0), n=4, coul=lambda i, cy, p: mel(v2, v1, i / 3), lisse=False)
    return F


def perchoir():
    """Une vieille souche et sa branche : le toucan s'y pose (le dessus de la branche est à 2,2 m, au-dessus de x = 1,2)."""
    F = Forme()
    bois, mousse = lin('#6a5440'), lin('#5a8a3a')
    branche(F, [(0, 0, 0), (.1, 0, 1.4), (0, 0, 2.6)], .34, .2, bois, n=6)
    branche(F, [(0, 0, 2.0), (.7, 0, 2.12), (1.9, 0, 2.12)], .11, .07, bois, n=6)
    caillou(F, (0, 0, 2.7), (.42, .42, .3), mousse, lin('#3a6a2a'), n=6, m=4)
    for a in (0, 2.2, 4.1):
        pts = [(1.85 + math.cos(a) * .5 * t, math.sin(a) * .5 * t, 2.12 + .3 * t - .5 * t * t) for t in (0, .5, 1)]
        tube(F, pts, [.03, .14, .02], [.01, .02, .01], cote=(-math.sin(a), math.cos(a), 0), n=4, coul=lambda i, cy, p: lin('#3f9a44'), lisse=False)
    return F


# ------------------------------------------------------------------ la banquise
def iceberg():
    F = Forme()
    g1, g2, g3 = lin('#ffffff'), lin('#d4eefa'), lin('#9fd4ee')
    for (x, y, r, h, n) in ((0, 0, 3.2, 6.5, 6), (2.6, 1.2, 2.2, 4.0, 5), (-2.4, .8, 2.4, 3.2, 5), (.6, -2.4, 2.0, 2.6, 5)):
        a0 = rnd.random() * 3
        base = [(x + math.cos(a0 + TAU * i / n) * r * (.8 + .4 * rnd.random()), y + math.sin(a0 + TAU * i / n) * r * (.8 + .4 * rnd.random()), -.6) for i in range(n)]
        haut = [(x + (p[0] - x) * .32 + .3, y + (p[1] - y) * .32, h * (.8 + .3 * rnd.random())) for p in base]
        for i in range(n):
            j = (i + 1) % n
            quad(F, [base[i], base[j], haut[j], haut[i]], [g3, g3, g1, g1] if i % 2 else [g2, g2, g1, g1])
        F.face([F.som(p, g1) for p in haut], False)
    return F


def glacon():
    """Un bloc de glace posé sur la banquise."""
    F = Forme()
    caillou(F, (0, 0, .45), (1.2, .9, .7), lin('#f6fcff'), lin('#9fd0e8'), n=6, m=4, bruit=.3)
    caillou(F, (.9, .6, .25), (.6, .5, .4), lin('#ffffff'), lin('#b6dcee'), n=5, m=3, bruit=.3)
    return F


# ------------------------------------------------------------------ le désert
def buisson():
    F = Forme()
    b1, b2 = lin('#a89a5a'), lin('#7a6a3a')
    for i in range(9):
        a = TAU * i / 9 + rnd.random(); L = .6 + rnd.random() * .5
        e = .5 + rnd.random() * .5
        b = (math.cos(a) * L * e, math.sin(a) * L * e, L * (1.2 - e))
        pointe(F, (0, 0, 0), b, .05, b2, n=3, coul2=b1, courbe=(0, 0, .15), lisse=False)
    caillou(F, (0, 0, .5), (.55, .55, .35), lin('#9aa05a'), lin('#6a7038'), n=6, m=3, bruit=.3)
    return F


if __name__ == '__main__':
    bpy.ops.wm.read_factory_settings(use_empty=True)
    mat = materiau('decor', .85)
    stats = {}
    for nom, F in (('jeep', jeep()), ('roue', roue()), ('acacia', acacia()), ('touffe', touffe()), ('termitiere', termitiere()), ('rocher', rocher()),
                   ('arbre', arbre()), ('palmier', palmier()), ('dattier', palmier(True)), ('fougere', fougere()), ('perchoir', perchoir()),
                   ('iceberg', iceberg()), ('glacon', glacon()), ('buisson', buisson())):
        F.objet(nom, mat); stats[nom] = F.tris()
    f = os.path.join(ICI, '..', 'modeles', 'decor.glb')
    exporte(f)
    print(f"decor: {os.path.getsize(f) // 1024} Ko, triangles {stats}")
