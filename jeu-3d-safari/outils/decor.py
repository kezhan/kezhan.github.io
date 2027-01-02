# Le décor du grand safari : la jeep et sa roue, la termitière, le rocher.   python3 outils/decor.py -> ../modeles/decor.glb
# Chaque pièce est un petit maillage coloré par sommet, posé à l'origine. Les plantes (et le perchoir du toucan) viennent de ../joueurs/nature3d.js, la glace de monde.js.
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


def branche(F, pts, r0, r1, coul, n=8):
    N = len(pts)
    tube(F, pts, [r0 + (r1 - r0) * i / (N - 1) for i in range(N)], n=n, cote=(0, 1, 0.01), coul=lambda i, cy, p: mel(coul, mel(coul, (0, 0, 0), .35), .5 - .5 * cy))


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
        boule(F, (1.72, y, 1.0), (.06, .14, .14), lin('#fff6c8'), n=14, m=6)                  # les phares
        boite(F, (-1.34, y * 1.2, 1.05), (.02, .08, .06), rouge)
    boite(F, (1.73, 0, .98), (.02, .3, .13), noir)                        # la calandre
    for y, s in ((.86, 1), (-.86, -1)):                                   # les garde-boue
        for x in (1.1, -1.05):
            boite(F, (x, y, .98), (.5, .12, .04), vert2)
    pneu(F, (-1.52, 0, 1.05), .36, .11, noir, n=18, axe=(1, 0, 0), cote=(0, 1, 0))   # la roue de secours
    branche(F, [(.3, .34, 1.05), (.18, .34, 1.42)], .025, .025, noir)     # le volant
    tube(F, [(.2, .34, 1.4), (.16, .34, 1.44)], [.17, .17], n=16, cote=(0, 1, 0), coul=lambda i, cy, p: noir, lisse=False)
    return F


def pneu(F, c, r, l, noir, n=20, axe=(0, 1, 0), cote=(1, 0, 0)):
    """Un pneu : une bande de roulement, deux épaules arrondies, deux flancs. c : le centre ; r : le rayon ; l : la demi-largeur."""
    c = np.array(c, float); a = np.array(axe, float)
    tube(F, [c + a * (t * l) for t in (-1, -.93, -.6, .6, .93, 1)], [r * .72, r * .9, r, r, r * .9, r * .72], n=n, cote=cote, coul=lambda i, cy, p: noir)


def roue():
    F = Forme()
    noir, gris = lin('#232326'), lin('#c9ccd0')
    pneu(F, (0, 0, 0), .42, .15, noir)
    tube(F, [(0, -.165, 0), (0, -.15, 0), (0, .15, 0), (0, .165, 0)], [.15, .2, .2, .15], n=12, cote=(1, 0, 0), coul=lambda i, cy, p: gris)      # la jante
    return F


# ------------------------------------------------------------------ la savane
def butte(F, c, r, g, n=12, m=8):
    """Une flèche de terre durcie : large au pied, étroite en haut, lisse, avec les côtes que la pluie y creuse ; plus sombre au pied."""
    d0 = len(F.v); boule(F, c, r, (1, 1, 1), n=n, m=m); c = np.array(c, float); r = np.array(r, float); t1, t2, t3 = lin('#c0703e'), lin('#8a4a2a'), lin('#d08a52')
    for i in range(d0, len(F.v)):
        d = unit((np.array(F.v[i]) - c) / r); x, y, z = d; a = math.atan2(y, x); h = .5 + .5 * z
        R = (1.12 - .80 * h ** .8) * (1 if z < .55 else math.sqrt(max(0, 1 - ((z - .55) / .45) ** 2))) * (1 + .09 * math.sin(5 * a + g + 2.2 * z) * (1 - h * .5) + .05 * math.sin(9 * a - g * 2 + 3 * z))      # large au pied, étroite en haut, arrondie au sommet ; des côtes qui descendent
        e = 0 if math.hypot(x, y) < 1e-6 else 1; q = c + np.array((math.cos(a) * r[0] * R * e, math.sin(a) * r[1] * R * e, z * r[2] * (1 + .05 * math.sin(3 * a + g)))); F.v[i] = tuple(q)
        F.c[i] = mel(mel(t2, t1, doux(h * 1.6)), t3, .35 * doux((math.sin(5 * a + g + 2.2 * z) + .2) * 1.5) * h)


def termitiere():
    """Une termitière de savane : une grande flèche, deux plus petites contre elle, une cheminée. La terre, mâchée par les termites, durcit comme une brique."""
    F = Forme()
    butte(F, (0, 0, .95), (.78, .72, 1.5), 1.0, 14, 9)
    butte(F, (.42, .3, .62), (.42, .4, .95), 3.0, 10, 7)
    butte(F, (-.5, .12, .5), (.4, .38, .75), 5.0, 10, 6)
    butte(F, (.05, -.5, .38), (.32, .3, .55), 7.0, 8, 5)
    return F


def pierre(F, c, r, g, n=10, m=7):
    """Un bloc usé par le temps : une boule bosselée en grand, lisse au toucher, plus sombre et moussu vers le bas."""
    d0 = len(F.v); boule(F, c, r, (1, 1, 1), n=n, m=m); c = np.array(c, float); clair, sombre = lin('#b0a79a'), lin('#6f675e')
    for i in range(d0, len(F.v)):
        d = unit((np.array(F.v[i]) - c) / r); x, y, z = d; k = 1 + .13 * math.sin(3.1 * x + 2.3 * z + g) + .10 * math.sin(4.3 * y - 2.7 * x + g * 2) + .06 * math.sin(6.1 * z + 5 * y + g * 3) - .10 * doux((z - .55) / .4)      # le dessus un peu plat
        F.v[i] = tuple(c + d * r * k); F.c[i] = mel(sombre, clair, .5 + .45 * z + .25 * math.sin(5 * x + 7 * y + g))


def rocher():
    F = Forme(); pierre(F, (0, 0, .42), np.array((1.3, 1.0, .85)), 1.0); pierre(F, (1.0, .55, .22), np.array((.7, .6, .5)), 4.0, 8, 5)
    return F


if __name__ == '__main__':
    bpy.ops.wm.read_factory_settings(use_empty=True)
    mat = materiau('decor', .85)
    stats = {}
    for nom, F in (('jeep', jeep()), ('roue', roue()), ('termitiere', termitiere()), ('rocher', rocher())):
        F.objet(nom, mat); stats[nom] = F.tris()
    f = os.path.join(ICI, '..', 'modeles', 'decor.glb')
    exporte(f)
    print(f"decor: {os.path.getsize(f) // 1024} Ko, triangles {stats}")
