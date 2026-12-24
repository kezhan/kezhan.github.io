"""Modélise toute l'île des jeux dans Blender et l'exporte en un seul GLB.

    pip install bpy
    python3 outils/modeliser_ile.py        (écrit modeles/ile.glb et ile.glb.gz)
ou bien, avec Blender installé :
    blender --background --python outils/modeliser_ile.py
(vérifié avec Blender / bpy 5.3 ; le résultat est le même à l'octet près d'un lancement à l'autre)

Le fichier contient : le terrain, un objet « lieu_<nom> » par lieu (posé sur
l'île, façade vers la mer), le décor fixe, et des modèles « modele_<nom> » à
l'origine que la page copie et anime (arbres, train, bateaux, animaux…).
Le nœud « plan » porte en propriétés les positions utiles à la page (arbres,
moutons, lampes, voie ferrée), déjà dans le repère de three.js (y vers le haut).
"""
import gzip
import math
import os
import random
import sys
from math import ceil, atan2, cos, hypot, pi, radians, sin

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

import bpy  # avant bmesh : c'est bpy qui l'apporte
import bmesh
from mathutils import noise

from formes import Forme, lin, materiau, repere
from lieux import ILOTS_LIEUX
from lieux import (BLANC, BLEU, BOIS, BOIS_F, GRIS, JAUNE, LIBRES, LIEUX, NOIR, ORANGE, PIERRE, QUARTIERS, RIVAGE, ROSE,
                   ROUGE, SOLS, VERT, VIOLET, place, rivage)

random.seed(2026)
bpy.ops.wm.read_factory_settings(use_empty=True)

RAIL, RAIL_Z = 17.0, 2.12
ILOT = next(place(a, r) for n, a, r, _, _ in LIEUX if n == 'phare')
ILOT_TRESOR = next(place(a, r) for n, a, r, _, _ in LIEUX if n == 'tresor')
ILOTS = [(next(place(a, r) for n, a, r, _, _ in LIEUX if n == nom), ri) for nom, ri in ILOTS_LIEUX]
PONT = place(350, rivage(radians(350)) - 2.4)             # l'entrée du pont, côté île
MARE = place(145, 21.6)
PRES = [place(290, 22.3), place(27, 21)]
CENTRES = [(n, place(a, r), rad) for n, a, r, rad, _ in LIEUX] + [('libre', place(a, r), rad) for a, r, rad, _ in LIBRES]


def lisse(t):
    t = max(0.0, min(1.0, t))
    return t * t * (3 - 2 * t)


def brut(x, y):
    """Hauteur du terrain avant les terre-pleins."""
    r, a = hypot(x, y), atan2(y, x)
    d = rivage(a) - r
    if d < 0:
        h = max(-3.0, 0.45 * d)
    elif d < 5:
        h = 2 * (1 - (1 - d / 5) ** 2)
    else:
        h = 2.0 + 0.3 * lisse((d - 5) / 5) * noise.noise((x * 0.12, y * 0.12, 0.0))
    if r < 13:                                            # la montagne
        rr = max(r, 3.2)
        k = (1 - (rr / 13) ** 2) ** 2
        # des arêtes et des ravines, pour une vraie montagne et non un dôme lisse
        relief = 2.6 * noise.noise((x * 0.33, y * 0.33, 5.0)) + 1.7 * (abs(noise.noise((x * 0.62, y * 0.62, 2.0))) - 0.35)
        h += 13.5 * k + lisse((r - 3.2) / 2) * k * relief
    for (ix, iy), ri in ILOTS:                            # les îlots
        di = ri - hypot(x - ix, y - iy)
        h = max(h, 0.45 * di if di < 0 else 1.8 * (1 - (1 - min(di, 4) / 4) ** 2))
    return h


def sol(x, y):
    h = brut(x, y)
    for _, (cx, cy), rad in CENTRES:
        if rad:
            w = 1 - lisse((hypot(x - cx, y - cy) - rad) / 3)
            if w > 0:
                h += (brut(cx, cy) - h) * w
    w = 1 - lisse((hypot(x - MARE[0], y - MARE[1]) - 2.6) / 2)
    h += (2.0 - h) * w
    w = 1 - lisse((abs(hypot(x, y) - RAIL) - 1.0) / 1.2)
    return h + (RAIL_Z - h) * w


def melange(c1, c2, t):
    t = max(0.0, min(1.0, t))
    return [a + (b - a) * t for a, b in zip(c1, c2)]


HERBE, HERBE2, SABLE, SABLE_M = lin('#84CB6C'), lin('#63B869'), lin('#F6E4A6'), lin('#E3CB8B')
ROCHE, ROCHE2, NEIGE, PAVE, BALLAST = lin('#9C948F'), lin('#746E74'), lin('#F4F7FF'), lin('#EBDCB4'), lin('#C7B595')


def teinte(x, y, h):
    r, a = hypot(x, y), atan2(y, x)
    d = rivage(a) - r
    c = melange(HERBE, HERBE2, 0.5 + 0.9 * noise.noise((x * 0.2, y * 0.2, 9.0)))
    di = max(ri - hypot(x - ix, y - iy) for (ix, iy), ri in ILOTS)
    bord = max(d, di * 1.6)
    c = melange(SABLE, c, lisse((bord - 3.4) / 1.6))
    if h < 0.25:
        c = melange(SABLE_M, c, lisse((h + 0.2) / 0.45))
    if r < 13:                                            # roche puis neige
        n = noise.noise((x * 0.5, y * 0.5, 3.0))
        c = melange(c, melange(ROCHE, ROCHE2, 0.5 + 1.2 * n), lisse((h - 5.0 + n) / 2.5))
        c = melange(c, NEIGE, lisse((h - 11.9 + 2.4 * n) / 0.5))     # la neige : une limite nette, en dents de scie
    for nom, (cx, cy), rad in CENTRES:
        pave = SOLS.get(nom, PAVE)
        if rad and pave is PAVE:
            c = melange(c, PAVE, 0.85 * (1 - lisse((hypot(x - cx, y - cy) - rad + 1.2) / 1.4)))
        elif rad and pave:
            c = melange(c, lin(pave), 1 - lisse((hypot(x - cx, y - cy) - rad + 0.6) / 1.4))
    c = melange(c, BALLAST, 1 - lisse((abs(r - RAIL) - 0.7) / 0.7))
    return c


def terrain():
    # La grille doit dépasser le plus lointain des îlots, sinon son sable est coupé net. Au-delà de l'ancienne taille (76),
    # les points tirent leur hasard à part : le reste de l'île (arbres, herbes) ne bouge pas quand on l'agrandit.
    pas, dedans = 1.12, 76
    n = max(dedans, ceil(max(max(abs(ix), abs(iy)) + ri for (ix, iy), ri in ILOTS) / pas) + 2)
    loin = random.Random(7)
    bm = bmesh.new()
    col = bm.loops.layers.float_color.new('Col')
    pts = {}
    for i in range(-n, n + 1):
        for j in range(-n, n + 1):
            hasard = random if max(abs(i), abs(j)) <= dedans else loin
            x = i * pas + hasard.uniform(-0.32, 0.32)
            y = j * pas + hasard.uniform(-0.32, 0.32)
            pts[i, j] = (x, y, sol(x, y))
    verts, couleurs = {}, {}
    for i in range(-n, n):
        for j in range(-n, n):
            coins = [(i, j), (i + 1, j), (i + 1, j + 1), (i, j + 1)]
            if max(pts[k][2] for k in coins) < -0.45:
                continue
            for k in coins:
                if k not in verts:
                    x, y, h = pts[k]
                    verts[k] = bm.verts.new((x, y, max(h, -1.0)))
                    couleurs[verts[k]] = teinte(x, y, h)
            f = bm.faces.new([verts[k] for k in coins])
            for l in f.loops:
                l[col] = couleurs[l.vert]
    bmesh.ops.triangulate(bm, faces=bm.faces[:])
    f = Forme()
    f.bm.free()
    f.bm, f.col = bm, col
    return f.objet('terrain', ferme=False)


def libre(x, y, marge=1.5):
    """Vrai si rien n'est construit ici."""
    r = hypot(x, y)
    if abs(r - RAIL) < 1.9 or hypot(x - MARE[0], y - MARE[1]) < 3.6:
        return False
    if any(hypot(x - px, y - py) < 4.2 for px, py in PRES):
        return False
    for nom, (cx, cy), rad in CENTRES:
        if hypot(x - cx, y - cy) < (rad or 2.5) + marge:
            return False
    return hypot(x - PONT[0], y - PONT[1]) > 3.5


def devant(x, y, marge):
    """Vrai si un arbre planté ici cacherait un lieu à qui regarde depuis la mer."""
    r = hypot(x, y)
    return any(rad and nom != 'libre' and r > hypot(cx, cy) and hypot(x - cx, y - cy) < rad + marge
               for nom, (cx, cy), rad in CENTRES)


def y_haut(pts):
    """(x, y, z, …) de Blender vers une liste à plat x, y, z de three.js."""
    out = []
    for p in pts:
        out += [round(p[0], 2), round(p[2], 2), round(-p[1], 2)] + [round(v, 2) for v in p[3:]]
    return out


def semer():
    pins, feuillus, palmiers = [], [], []
    essais = 0
    while len(pins) + len(feuillus) < 400 and essais < 60000:
        essais += 1
        a, r = random.uniform(0, 2 * pi), (RIVAGE[0] + 2) * math.sqrt(random.random())
        x, y = r * cos(a), r * sin(a)
        d = rivage(a) - r
        if d < 5.5 or not libre(x, y) or devant(x, y, 3.0):
            continue
        h = sol(x, y)
        foret = hypot(x - place(78, 22.5)[0], y - place(78, 22.5)[1]) < 11
        if r < 13.5:
            if h > 10.2 or random.random() > 0.55:
                continue
        elif not foret and random.random() > 0.34:
            continue
        if any(hypot(x - p[0], y - p[1]) < 1.5 for p in pins + feuillus):
            continue
        t = (x, y, h, random.uniform(0.8, 1.35), random.uniform(0, 6.28))
        (pins if (r < 13.5 or (foret and random.random() < 0.5) or random.random() < 0.3) else feuillus).append(t)
    essais = 0
    while len(palmiers) < 46 and essais < 20000:
        essais += 1
        a = random.uniform(0, 2 * pi)
        r = rivage(a) - random.uniform(2.2, 4.2)
        x, y = r * cos(a), r * sin(a)
        if libre(x, y, 1.0) and not devant(x, y, 4.0) and not any(hypot(x - p[0], y - p[1]) < 2.4 for p in palmiers):
            palmiers.append((x, y, sol(x, y), random.uniform(0.85, 1.25), random.uniform(0, 6.28)))
    for k in range(5):                                    # quelques palmiers sur l'îlot
        a = 0.6 + k * 1.2
        x, y = ILOT[0] + 4.2 * cos(a), ILOT[1] + 4.2 * sin(a)
        palmiers.append((x, y, sol(x, y), 1.0, a))
    for (tx, ty), tr in ILOTS[1:]:                        # et sur les autres îlots, du côté de la grande île
        ta = atan2(ty, tx)
        for k in range(4 if tr < 6.5 else 3):
            a = ta + pi + (k - (1.5 if tr < 6.5 else 1.0)) * 0.55
            x, y = tx + (tr - 1.5) * cos(a), ty + (tr - 1.5) * sin(a)
            palmiers.append((x, y, sol(x, y), 1.05 + 0.1 * (k % 2), a))
    return pins, feuillus, palmiers


def decor(plan):
    f = Forme()
    for k in range(120):                                  # la voie ferrée
        a = k * 2 * pi / 120
        f.boite(BOIS_F, RAIL * cos(a), RAIL * sin(a), RAIL_Z, 1.5, 0.3, 0.08, rz=a)
        if k % 2 == 0:                                    # un tronçon de rail pour deux traverses : la courbe reste ronde
            for dr in (-0.42, 0.42):
                r = RAIL + dr
                f.boite('#6B6F7A', r * cos(a), r * sin(a), RAIL_Z + 0.08, 0.1, r * 2 * pi / 60 * 1.02, 0.1, rz=a)
    lampes = []
    for nom, a, r, rad, _ in LIEUX:                       # un réverbère par lieu
        if nom in ('pont', 'observatoire', 'cubes', 'volcan', 'chateau') or nom in dict(ILOTS_LIEUX[1:]):
            continue
        cx, cy = place(a, r)
        rz = radians(a) + pi / 2
        lx, ly = -rad * 0.8, -rad * 0.86
        x, y = cx + lx * cos(rz) - ly * sin(rz), cy + lx * sin(rz) + ly * cos(rz)
        z = sol(x, y)
        f.cyl(NOIR, x, y, z, 0.09, 2.3, n=6)
        f.cyl(NOIR, x, y, z, 0.2, 0.2, n=6)
        f.sphere('#FFE9A8', x, y, z + 2.5, 0.28, sub=1, vitre=True)
        f.cyl(NOIR, x, y, z + 2.72, 0.3, 0.14, n=6, r2=0.05)
        lampes.append((x, y, z + 2.5))
    plan['lampes'] = y_haut(lampes)
    mz = sol(*MARE)                                       # la mare
    f.cyl('#6EC6E8', MARE[0], MARE[1], mz + 0.03, 2.4, 0.06, n=14)
    for k in range(9):
        a = k * 0.7 + 0.2
        f.sphere(PIERRE, MARE[0] + 2.6 * cos(a), MARE[1] + 2.6 * sin(a), mz + 0.1, random.uniform(0.3, 0.5), sub=0, ez=0.6)
    for k in range(5):
        a = 4.6 + k * 0.25
        f.cyl(VERT, MARE[0] + 2.3 * cos(a), MARE[1] + 2.3 * sin(a), mz, 0.05, random.uniform(0.9, 1.4), n=4)
        f.cyl(BOIS_F, MARE[0] + 2.3 * cos(a), MARE[1] + 2.3 * sin(a), mz + 1.0, 0.09, 0.35, n=5)
    plan['mare'] = y_haut([(MARE[0], MARE[1], mz + 0.08)])
    for px, py in PRES:                                   # clôtures des prés
        for k in range(12):
            a = k * pi / 6
            if k == 3:
                continue
            x, y = px + 3.7 * cos(a), py + 3.7 * sin(a)
            z = sol(x, y)
            f.boite(BOIS, x, y, z, 0.14, 0.14, 0.8)
            f.boite(BOIS, x, y, z + 0.5, 0.08, 1.9, 0.1, rz=a)
    fleurs = [ROUGE, JAUNE, ROSE, BLANC, ORANGE, VIOLET]
    n = 0
    for (a, r, rad, quartier) in LIBRES:                  # emplacements libres : un panneau à la couleur du quartier, deux piquets
        cx, cy = place(a, r)
        rz = radians(a) + pi / 2
        z = sol(cx, cy)

        def pos(lx, ly):
            return cx + lx * cos(rz) - ly * sin(rz), cy + lx * sin(rz) + ly * cos(rz)

        x, y = pos(0, 0.6)
        f.boite(BOIS_F, x, y, z, 0.14, 0.14, 1.7, rz=rz)
        x, y = pos(0, 0.52)
        f.boite(QUARTIERS[quartier], x, y, z + 1.0, 1.5, 0.1, 0.9, rz=rz)
        x, y = pos(0, 0.45)
        f.boite(BLANC, x, y, z + 1.14, 1.2, 0.06, 0.62, rz=rz)
        for sx in (-1, 1):
            x, y = pos(sx * rad * 0.62, -rad * 0.62)
            f.boite(BOIS, x, y, z, 0.14, 0.14, 0.7, rz=rz)
            f.boite(QUARTIERS[quartier], x, y, z + 0.7, 0.2, 0.2, 0.12, rz=rz)
    plan['libres'] = y_haut([place(a, r) + (sol(*place(a, r)), rad) for a, r, rad, _ in LIBRES])
    while n < 200:                                        # fleurs et cailloux
        a, r = random.uniform(0, 2 * pi), random.uniform(14, RIVAGE[0] - 2)
        x, y = r * cos(a), r * sin(a)
        if rivage(a) - r < 5 or abs(r - RAIL) < 1.4 or not libre(x, y, 0.3):
            continue
        z = sol(x, y)
        if n % 9 == 0:
            f.sphere(PIERRE, x, y, z + 0.1, random.uniform(0.3, 0.7), sub=0, ez=0.7)
        else:
            f.cyl(fleurs[n % 6], x, y, z + 0.05, 0.16, 0.14, n=4, r2=0.05)
        n += 1
    for k in range(26):                                   # rochers sur le rivage
        a = random.uniform(0, 2 * pi)
        r = rivage(a) + random.uniform(-0.8, 1.6)
        f.sphere('#9C9894', r * cos(a), r * sin(a), 0.1, random.uniform(0.5, 1.2), sub=0, ez=0.7, rz=a * 3)
    return f.objet('decor')


def modeles():
    """Les modèles que la page copie : chacun à l'origine, l'avant vers +x."""
    f = Forme()                                           # sapin
    f.cyl(BOIS_F, 0, 0, 0, 0.16, 0.7, n=5)
    for k in range(3):                                    # trois étages pointus (r2 = 0 : deux fois moins de triangles)
        f.cyl('#2F8F5B' if k % 2 else '#3BA36A', 0, 0, 0.5 + k * 0.75, 0.95 - k * 0.24, 1.15 + 0.12 * (k == 2), n=6, r2=0.0, rz=k * 0.5)
    f.objet('modele_pin')
    f = Forme()                                           # feuillu
    f.cyl(BOIS_F, 0, 0, 0, 0.2, 1.3, n=5, r2=0.14)
    f.sphere('#5DB45C', 0, 0, 2.0, 1.1, ez=1.0)
    f.sphere('#74C566', 0.45, 0.2, 2.75, 0.7, sub=0)
    f.objet('modele_feuillu')
    f = Forme()                                           # palmier
    tronc = [(0, 0, 0), (0.25, 0, 1.0), (0.4, 0, 2.0), (0.45, 0, 2.9)]
    for i in range(3):
        f.tube('#B98B5E', tronc[i], tronc[i + 1], 0.2 - i * 0.03, 0.17 - i * 0.03, n=5)
    for k in range(7):                                    # sept palmes arquées, effilées, qui retombent
        a = k * 2 * pi / 7 + 0.2
        l, chute = (1.95, 0.55) if k % 2 else (1.65, 0.2)
        ca, sa = cos(a), sin(a)
        pts = [(0.45 + ca * d, sa * d, 2.86 + dz) for d, dz in ((0.05, 0.0), (l * 0.5, 0.34), (l, -chute))]
        f.ruban('#4FB05A' if k % 2 else '#3E9E55', pts, (0.3, 0.62, 0.08), ep=0.07)
    f.sphere('#8A5A3A', 0.45, 0, 2.8, 0.2, sub=0)
    f.sphere('#6E4429', 0.62, 0.14, 2.62, 0.14, sub=0)    # une noix de coco
    f.objet('modele_palmier')
    f = Forme()                                           # nuage
    for x, y, z, r in ((0, 0, 0, 1.6), (1.7, 0.2, -0.2, 1.2), (-1.6, -0.1, -0.25, 1.1), (0.6, 0.3, 0.8, 1.0), (2.9, 0, -0.45, 0.75)):
        f.sphere(BLANC, x, y, z, r, ez=0.72, ey=0.9)
    f.objet('modele_nuage')
    f = Forme()                                           # voilier (coque blanche : la page la teinte)
    f.boite(BLANC, 0, 0, -0.25, 2.6, 1.3, 0.75)
    f.cyl(BLANC, 1.3, 0, -0.25, 0.75, 0.75, n=3, rz=0.0)
    f.boite(BOIS, 0, 0, 0.5, 3.0, 1.4, 0.1)
    f.boite(BOIS_F, 0.2, 0, 0.5, 0.12, 0.12, 4.0)
    f.pyramide('#FFF8E6', -0.75, 0, 1.0, 1.7, 0.06, 3.3)
    f.pyramide('#FFF8E6', 1.0, 0, 1.0, 1.3, 0.06, 2.6)
    f.boite(ROUGE, 0.45, 0, 4.4, 0.5, 0.04, 0.3)
    f.objet('modele_voilier')
    f = Forme()                                           # locomotive
    f.boite(ROUGE, 0, 0, 0.35, 3.0, 1.3, 0.3)
    f.cyl('#3B7DD8', 0.4, 0, 1.1, 0.55, 1.9, n=10, ry=pi / 2)
    f.boite(ROUGE, -1.0, 0, 0.65, 1.0, 1.3, 1.5)
    f.boite(JAUNE, -1.0, 0, 2.15, 1.3, 1.5, 0.14)
    f.vitre(-1.0, -0.66, 1.35, 0.5, 0.5)
    f.vitre(-1.0, 0.66, 1.35, 0.5, 0.5, rz=pi)
    f.cyl(NOIR, 0.95, 0, 1.55, 0.2, 0.7, n=8, r2=0.3)
    f.cyl(JAUNE, 0.2, 0, 1.6, 0.16, 0.25, n=6)
    f.sphere('#FFE9A8', 1.4, 0, 1.1, 0.2, sub=0, vitre=True)
    f.boite(NOIR, 1.65, 0, 0.3, 0.3, 1.2, 0.3, ry=0.5)
    for x in (-0.95, 0.0, 0.95):
        for y in (-0.62, 0.62):
            f.cyl(NOIR, x, y, 0.4, 0.4, 0.14, n=10, rx=pi / 2)
            f.cyl(JAUNE, x, y * 1.12, 0.4, 0.16, 0.06, n=6, rx=pi / 2)
    f.objet('modele_loco')
    f = Forme()                                           # wagon (blanc : la page le teinte)
    f.boite(BLANC, 0, 0, 0.35, 2.3, 1.3, 1.0)
    f.boite(BLANC, 0, 0, 1.75, 2.4, 1.4, 0.12)
    for x in (-1.05, 1.05):
        for y in (-0.6, 0.6):
            f.boite(BLANC, x, y, 1.35, 0.1, 0.1, 0.4)
    for x in (-0.7, 0.7):
        for y in (-0.62, 0.62):
            f.cyl(NOIR, x, y, 0.4, 0.4, 0.14, n=10, rx=pi / 2)
    f.boite(NOIR, 1.3, 0, 0.5, 0.5, 0.14, 0.1)
    f.objet('modele_wagon')
    f = Forme()                                           # mouton
    f.sphere(BLANC, 0, 0, 0.62, 0.48, ex=1.3, ey=0.9, ez=0.85)
    f.sphere(NOIR, 0.62, 0, 0.78, 0.22, sub=1, ex=1.2)
    for x in (-0.3, 0.3):
        for y in (-0.2, 0.2):
            f.boite(NOIR, x, y, 0, 0.11, 0.11, 0.4)
    f.sphere(BLANC, 0.5, 0, 0.98, 0.16, sub=0)
    f.objet('modele_mouton')
    f = Forme()                                           # canard
    f.sphere(JAUNE, 0, 0, 0.16, 0.26, ex=1.3, ez=0.7)
    f.sphere(JAUNE, 0.26, 0, 0.42, 0.16, sub=1)
    f.boite(ORANGE, 0.42, 0, 0.36, 0.16, 0.1, 0.06)
    f.cyl(JAUNE, -0.3, 0, 0.16, 0.12, 0.2, n=4, r2=0.0, ry=-1.0)
    f.objet('modele_canard')
    f = Forme()                                           # baleine
    f.sphere('#3E7CB8', 0, 0, 0, 1.3, sub=2, ex=1.9, ey=1.0, ez=0.85)
    f.sphere('#DCEBF5', 0.3, 0, -0.4, 1.05, sub=1, ex=1.8, ey=0.9, ez=0.6)
    f.tube('#3E7CB8', (-1.9, 0, 0.1), (-3.2, 0, 0.5), 0.6, 0.2, n=7)
    for s in (-1, 1):
        f.boite('#3E7CB8', -3.5, s * 0.5, 0.5, 0.8, 0.9, 0.14, rz=s * 0.6)
        f.boite('#3E7CB8', 0.8, s * 1.1, -0.5, 0.7, 0.8, 0.12, rz=-s * 0.5, rx=s * 0.4)
        f.sphere(NOIR, 1.9, s * 0.62, 0.15, 0.1, sub=0)
    f.objet('modele_baleine')
    f = Forme()                                           # mouette : corps, et deux ailes qui battent
    f.sphere(BLANC, 0, 0, 0, 0.2, ex=2.0, ez=0.8, sub=1)
    f.boite(ORANGE, 0.42, 0, -0.04, 0.16, 0.06, 0.06)
    m = f.objet('modele_mouette')
    for nom, s in (('aile_g', 1), ('aile_d', -1)):
        w = Forme()
        w.boite(BLANC, 0, s * 0.42, 0, 0.36, 0.84, 0.04)
        w.boite(GRIS, -0.04, s * 0.98, 0, 0.26, 0.4, 0.04)
        w.objet(nom, (0, s * 0.06, 0.06), parent=m)
    f = Forme()                                           # l'étoile qui signale un jeu ouvert
    f.cyl(JAUNE, 0, 0, 0, 0.42, 0.55, n=4, r2=0.0, vitre=True)
    f.cyl(JAUNE, 0, 0, -0.55, 0.0, 0.55, n=4, r2=0.42, vitre=True)
    f.objet('modele_etoile')
    f = Forme()                                           # la barrière d'un lieu en chantier
    for x in (-1.1, 1.1):
        f.boite(GRIS, x, 0, 0, 0.12, 0.5, 0.1)
        f.boite(GRIS, x, 0, 0, 0.1, 0.1, 1.2)
    for k in range(6):
        f.boite(ORANGE if k % 2 == 0 else BLANC, -1.0 + k * 0.4, 0, 0.8, 0.4, 0.1, 0.34)
    f.cyl(ORANGE, 1.9, 0.2, 0, 0.3, 0.8, n=8, r2=0.05)
    f.cyl(BLANC, 1.9, 0.2, 0.3, 0.2, 0.16, n=8, r2=0.16)
    f.boite(ORANGE, 1.9, 0.2, 0, 0.7, 0.7, 0.06)
    f.objet('modele_chantier')


def construire():
    for i, (n1, (x1, y1), r1) in enumerate(CENTRES):      # garde-fou : deux terre-pleins ne se touchent pas
        for n2, (x2, y2), r2 in CENTRES[i + 1:]:
            if r1 and r2 and hypot(x1 - x2, y1 - y2) < r1 + r2 + 0.9 and 'phare' not in (n1, n2):
                print('ATTENTION : %s et %s sont trop près (%.1f pour %.1f)' % (n1, n2, hypot(x1 - x2, y1 - y2), r1 + r2 + 0.9))
    plan = {'rail': [RAIL, RAIL_Z], 'rivage': list(RIVAGE), 'ilot': [round(ILOT[0], 2), round(-ILOT[1], 2), 6.5]}
    terrain()
    for nom, a, r, rad, modele in LIEUX:
        f = Forme()
        pieces = modele(f)
        x, y = place(a, r)
        z = 0.0 if nom == 'pont' else sol(x, y)
        lieu = f.objet('lieu_' + nom, (x, y, z), 0.0 if nom == 'observatoire' else radians(a) + pi / 2)
        for nom_p, forme_p, pos, *props in pieces:
            props = dict(props[0]) if props else {}
            penche = props.pop('penche', None)            # une pièce penchée (le globe sur son axe) : la page la fait tourner sur elle-même
            if forme_p is None:
                repere(nom_p, pos, lieu, props=props)
            else:
                ob = forme_p.objet(nom_p, pos, parent=lieu, props=props)
                if penche:
                    ob.rotation_euler = penche
    decor(plan)
    pins, feuillus, palmiers = semer()
    plan['pins'], plan['feuillus'], plan['palmiers'] = y_haut(pins), y_haut(feuillus), y_haut(palmiers)
    moutons = []
    for i, (px, py) in enumerate(PRES):
        for k in range(5 - i):
            a, r = k * 1.4 + i, 1.0 + (k % 3) * 0.8
            x, y = px + r * cos(a), py + r * sin(a)
            moutons.append((x, y, sol(x, y), a))
    plan['moutons'] = y_haut(moutons)
    modeles()
    p = repere('plan', (0, 0, 0))
    for k, v in plan.items():
        p[k] = v
    return plan


def alleger(chemin):
    """Réécrit le GLB avec des couleurs sur 8 bits par composante au lieu de 16 (l'œil n'y voit rien,
    l'alpha 0 des vitres est gardé tel quel) : une centaine de kilo-octets de moins à télécharger."""
    import json
    import struct
    brut_ = open(chemin, 'rb').read()
    lj = struct.unpack_from('<I', brut_, 12)[0]
    j = json.loads(brut_[20:20 + lj])
    bin_ = brut_[20 + lj + 8:]
    couleurs = {p['attributes']['COLOR_0'] for m in j['meshes'] for p in m['primitives'] if 'COLOR_0' in p['attributes']}
    taille = {5121: 1, 5123: 2, 5125: 4, 5126: 4}
    nombre = {'SCALAR': 1, 'VEC2': 2, 'VEC3': 3, 'VEC4': 4}
    vues, sortie = [], bytearray()
    for i, a in enumerate(j['accessors']):
        v = j['bufferViews'][a['bufferView']]
        assert 'byteStride' not in v and not a.get('byteOffset'), 'tampon entrelacé : cas non prévu'
        n = a['count'] * nombre[a['type']]
        d = bin_[v.get('byteOffset', 0):v.get('byteOffset', 0) + n * taille[a['componentType']]]
        if i in couleurs and a['componentType'] == 5123 and a.get('normalized'):
            d = bytes((x * 255 + 32767) // 65535 for x in struct.unpack('<%dH' % n, d))
            a['componentType'] = 5121
        while len(sortie) % 4:
            sortie.append(0)
        vue = {'buffer': 0, 'byteOffset': len(sortie), 'byteLength': len(d)}
        if 'target' in v:
            vue['target'] = v['target']
        vues.append(vue)
        a['bufferView'] = i
        sortie += d
    while len(sortie) % 4:
        sortie.append(0)
    j['bufferViews'] = vues
    j['buffers'] = [{'byteLength': len(sortie)}]
    texte = json.dumps(j, separators=(',', ':'), ensure_ascii=False).encode('utf8')
    texte += b' ' * (-len(texte) % 4)
    total = 12 + 8 + len(texte) + 8 + len(sortie)
    with open(chemin, 'wb') as f:
        f.write(struct.pack('<4sII', b'glTF', 2, total) + struct.pack('<I4s', len(texte), b'JSON') + texte
                + struct.pack('<I4s', len(sortie), b'BIN\0') + bytes(sortie))


if __name__ == '__main__':
    plan = construire()
    sortie = os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'modeles', 'ile.glb')
    bpy.ops.export_scene.gltf(filepath=os.path.abspath(sortie), export_format='GLB', export_yup=True,
                              export_normals=False, export_texcoords=False, export_materials='EXPORT',
                              export_vertex_color='ACTIVE', export_all_vertex_colors=False,
                              export_active_vertex_color_when_no_material=True,
                              export_extras=True, export_animations=False, export_skins=False,
                              export_morph=False, export_cameras=False, export_lights=False)
    print('octets avant allègement', os.path.getsize(sortie))
    alleger(os.path.abspath(sortie))
    with open(sortie, 'rb') as f, open(sortie + '.gz', 'wb') as g:      # la copie compressée que charge la page (sans date : mêmes octets d'une fois à l'autre)
        g.write(gzip.compress(f.read(), 9, mtime=0))
    tris = sum(len(o.data.polygons) for o in bpy.data.objects if o.type == 'MESH')
    print('objets', len(bpy.data.objects), 'faces', tris, 'arbres', {k: len(v) // 5 for k, v in plan.items() if k in ('pins', 'feuillus', 'palmiers')})
    print('octets', os.path.getsize(sortie))
