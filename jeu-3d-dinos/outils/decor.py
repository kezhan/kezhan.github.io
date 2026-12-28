# Le décor : le socle, le relief du paysage, et de quoi comparer les tailles
# (un enfant de 1,20 m, un bus de 12 m, une maison de 7 m).   python3 outils/decor.py -> ../modeles/decor.glb
# La rotonde est faite par ../musee.js ; le ciel, l'eau et les plantes par ../foret.js.
import sys, os, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from dinolib import *

ICI = os.path.dirname(os.path.abspath(__file__))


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


def socle():
    """Un cylindre de rayon 1 et de hauteur 1 (le jeu l'étire à la taille de l'animal), bord doré."""
    F = Forme()
    c1, c2, or_ = lin('#7a4b3a'), lin('#5c3628'), lin('#e2b54a')
    ys = [0, .0, .55, .55, .8, .8, 1.0, 1.0]; rs = [0.001, 1.06, 1.06, 1.0, 1.0, 1.03, 1.03, 0.001]
    cs = [c2, c2, c1, c1, or_, or_, lin('#8d5a46'), lin('#9a6650')]
    tube(F, [(0, 0, h) for h in ys], rs, n=40, cote=(1, 0, 0), coul=lambda i, cy, p: cs[i], bouts=(False, False))
    return F


# ------------------------------------------------------------------ le paysage
# Un vallon : une clairière plate au milieu, des collines au loin, deux creux pour l'eau (les mêmes places que dans ../foret.js).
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
def relief_sol():
    """Le sol, seul reste de l'ancien paysage : des anneaux de plus en plus larges."""
    S = Forme()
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
    return S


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
    mat = materiau('decor')
    stats = {}
    for nom, F, m in [('socle', socle(), mat), ('sol', relief_sol(), mat), ('enfant', enfant(), mat), ('bus', bus(), mat), ('maison', maison(), mat)]:
        F.objet(nom, m); stats[nom] = F.tris()
    f = os.path.join(ICI, '..', 'modeles', 'decor.glb')
    bpy.ops.export_scene.gltf(filepath=f, export_format='GLB', export_yup=True, export_vertex_color='ACTIVE', export_all_vertex_colors=False,
                              export_animations=False, export_cameras=False, export_lights=False, export_texcoords=False)
    print(f"decor: {os.path.getsize(f) // 1024} Ko, triangles {stats}")
