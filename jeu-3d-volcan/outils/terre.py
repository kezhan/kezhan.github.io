"""La Terre ouverte : un quartier qu'on retire pour voir la croûte, le manteau, le noyau externe et le noyau interne.
    python3 outils/terre.py   ->  modeles/terre.glb
Rayons (Terre = 1) : noyau interne 0,19 (1 220 km), noyau externe 0,545 (3 480 km), manteau jusqu'à la croûte.
La croûte est dessinée bien plus épaisse qu'en vrai (2,5 % du rayon au lieu de 0,5 %) pour qu'on la voie.
"""
import math
import os
import sys

import numpy as np
from PIL import Image, ImageDraw, ImageFilter

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from atelier import *  # noqa

R_INT, R_EXT, R_MANT = 0.19, 0.545, 0.975
L0, L1 = -195.0, -105.0      # le quartier retiré : au-dessus de l'océan Pacifique
TOURNE = 60.0                # pour que le milieu du quartier regarde vers l'avant (-y Blender, +z dans le jeu)

TERRES = {
    'amerique_nord': [(-168, 66), (-156, 71), (-140, 70), (-125, 70), (-110, 68), (-95, 72), (-82, 73), (-78, 63), (-90, 58), (-80, 52), (-65, 60), (-56, 52),
                      (-66, 45), (-70, 42), (-76, 35), (-81, 31), (-80, 25), (-83, 29), (-90, 30), (-97, 26), (-97, 20), (-90, 21), (-87, 16), (-83, 10), (-78, 8),
                      (-80, 7), (-86, 12), (-95, 16), (-105, 20), (-110, 24), (-113, 31), (-117, 33), (-124, 40), (-124, 48), (-135, 58), (-150, 60), (-160, 56), (-165, 60)],
    'groenland': [(-45, 60), (-52, 65), (-55, 70), (-68, 77), (-60, 82), (-35, 83), (-20, 80), (-22, 70), (-40, 64)],
    'amerique_sud': [(-78, 8), (-72, 12), (-62, 10), (-52, 5), (-50, 0), (-36, -6), (-39, -15), (-48, -25), (-55, -34), (-63, -41), (-66, -48), (-69, -54),
                     (-74, -52), (-73, -40), (-71, -30), (-70, -18), (-76, -14), (-81, -5), (-80, 1)],
    'afrique': [(-17, 21), (-16, 12), (-12, 7), (-5, 5), (5, 5), (9, 4), (9, -1), (13, -8), (12, -17), (15, -27), (19, -34), (26, -34), (32, -28), (35, -22),
                (40, -15), (39, -6), (42, -1), (51, 11), (44, 11), (40, 16), (35, 24), (32, 31), (22, 32), (11, 34), (10, 37), (0, 36), (-6, 35), (-10, 30), (-15, 26)],
    'eurasie': [(-9, 37), (-9, 43), (-1, 44), (-4, 48), (2, 51), (8, 54), (8, 57), (12, 56), (11, 59), (5, 59), (6, 62), (14, 68), (26, 71), (40, 67), (44, 66),
                (60, 69), (70, 73), (90, 76), (105, 78), (113, 74), (130, 71), (150, 72), (170, 70), (180, 68), (180, 65), (172, 61), (163, 60), (160, 53), (156, 51),
                (155, 58), (142, 59), (135, 54), (140, 48), (132, 43), (127, 40), (129, 35), (126, 35), (122, 39), (118, 38), (121, 32), (120, 26), (113, 22),
                (108, 21), (106, 17), (109, 12), (105, 9), (100, 13), (99, 8), (103, 2), (100, 5), (98, 10), (97, 17), (92, 21), (88, 22), (80, 15), (80, 9),
                (77, 8), (73, 17), (72, 21), (67, 25), (57, 25), (52, 28), (49, 30), (51, 25), (56, 24), (59, 22), (55, 17), (45, 13), (43, 15), (39, 21), (35, 28),
                (36, 36), (30, 36), (26, 38), (23, 36), (20, 40), (13, 45), (18, 40), (16, 38), (12, 42), (8, 44), (3, 43), (0, 39), (-2, 37), (-6, 36)],
    'grande_bretagne': [(-5, 50), (1, 51), (0, 54), (-2, 56), (-3, 58), (-6, 58), (-5, 54), (-3, 53), (-5, 52)],
    'irlande': [(-10, 52), (-6, 52), (-6, 55), (-9, 54)],
    'islande': [(-24, 65), (-14, 64), (-14, 66), (-22, 66.5)],
    'japon': [(130, 31), (132, 34), (136, 34), (140, 36), (142, 40), (141, 43), (145, 44), (141, 45), (140, 41), (138, 37), (133, 36), (130, 33)],
    'sumatra': [(95, 5), (104, -5), (106, -6), (100, 2)], 'borneo': [(109, 1), (117, 7), (119, 1), (116, -4), (110, -3)],
    'java': [(105, -6.5), (114, -7.5), (114, -8.5), (106, -7.5)], 'philippines': [(120, 18), (122, 18), (124, 13), (126, 7), (122, 7), (120, 13)],
    'nouvelle_guinee': [(131, -1), (141, -3), (147, -6), (150, -10), (141, -9), (138, -8), (133, -4)],
    'australie': [(114, -22), (122, -17), (129, -15), (131, -12), (136, -12), (137, -16), (141, -17), (142, -11), (146, -19), (153, -26), (153, -31), (150, -37),
                  (146, -39), (140, -38), (136, -35), (131, -31), (124, -33), (116, -35), (115, -31), (113, -26)],
    'nz_nord': [(173, -35), (178, -38), (175, -41), (172, -41)], 'nz_sud': [(172, -41), (174, -42), (170, -46), (166, -46), (168, -44)],
    'madagascar': [(49, -12), (50, -16), (47, -25), (44, -25), (43, -17), (47, -14)],
    'cuba': [(-85, 22), (-75, 20), (-74, 20.5), (-80, 23)],
    'antarctique': [(-180, -90), (-180, -78), (-150, -76), (-120, -73), (-100, -72), (-75, -71), (-62, -64), (-57, -63), (-60, -70), (-45, -78), (-30, -76),
                    (-10, -70), (15, -69), (40, -68), (60, -67), (90, -66), (120, -66), (150, -68), (170, -72), (180, -78), (180, -90)],
}
MERS = [[(-95, 60), (-85, 64), (-78, 62), (-78, 56), (-82, 52), (-90, 57)], [(47, 46), (53, 46), (54, 38), (50, 37)], [(28, 42), (33, 45), (41, 43), (41, 41), (31, 41)]]
SECS = [(10, 23, 25, 7), (47, 24, 8, 7), (85, 42, 20, 6), (133, -25, 12, 7), (20, -24, 6, 5), (-110, 33, 8, 5)]


def peins_carte():
    W, H = 2048, 1024
    def px(p): return ((p[0] + 180) / 360 * W, (90 - p[1]) / 180 * H)
    masque = Image.new('L', (W, H), 0); d = ImageDraw.Draw(masque)
    glace = Image.new('L', (W, H), 0); dg = ImageDraw.Draw(glace)
    for nom, poly in TERRES.items():
        d.polygon([px(p) for p in poly], fill=255)
        if nom in ('groenland', 'antarctique'): dg.polygon([px(p) for p in poly], fill=255)
    for poly in MERS:
        d.polygon([px(p) for p in poly], fill=0)
    terre = np.asarray(masque.filter(ImageFilter.GaussianBlur(2.2)), float) / 255
    terre = lisse(0.42, 0.58, terre)
    cote = np.asarray(masque.filter(ImageFilter.GaussianBlur(14)), float) / 255
    gl = lisse(0.4, 0.6, np.asarray(glace.filter(ImageFilter.GaussianBlur(2.2)), float) / 255)
    lon = np.linspace(-180, 180, W)[None, :].repeat(H, 0); lat = np.linspace(90, -90, H)[:, None].repeat(W, 1)
    n = fbm(lon / 9, lat / 9, 4, 3)
    mer = mel(np.array(rvb('#1b5fae')), np.array(rvb('#2f86d2')), lisse(0.0, 0.5, cote) * 0.8 + 0.12 * n)
    sol = mel(np.array(rvb('#5aa548')), np.array(rvb('#3f8a3e')), lisse(-0.2, 0.3, n))
    sec = np.zeros_like(lon)
    for (clon, clat, sl, sa) in SECS:
        sec = np.maximum(sec, np.exp(-((lon - clon) / sl) ** 2 - ((lat - clat) / sa) ** 2))
    sol = mel(sol, np.array(rvb('#d8bf7c')), lisse(0.25, 0.7, sec + 0.15 * n))
    sol = mel(sol, np.array(rvb('#356f3f')), lisse(48, 58, lat) * lisse(72, 64, lat) * 0.7)
    sol = mel(sol, np.array(rvb('#f4f8fb')), np.maximum(gl, lisse(68, 76, lat + 3 * n)))
    c = mel(mer, sol, terre)
    c = mel(c, np.array(rvb('#eef5fa')), lisse(80, 86, lat + 3 * n) * (1 - terre) * 0.9)   # la banquise du pôle Nord
    im = Image.fromarray((np.clip(c, 0, 1) * 255).astype(np.uint8), 'RGB')
    chemin = os.path.join(TMP, 'terre.png'); im.save(chemin)
    return chemin


def point(lon, lat, r=1.0):
    a = math.radians(lon + TOURNE); b = math.radians(lat)
    return (r * math.cos(b) * math.cos(a), r * math.cos(b) * math.sin(a), r * math.sin(b))


def surface(nom, lon0, lon1, nlon, image, nlat=40):
    S = []; UV = []; F = []
    for i in range(nlat + 1):
        lat = -90 + 180 * i / nlat
        for j in range(nlon + 1):
            lon = lon0 + (lon1 - lon0) * j / nlon
            S.append(point(lon, lat)); UV.append((((lon + 180) / 360) % 1.0 if j < nlon or (lon + 180) % 360 else 1.0, (lat + 90) / 180))
    # la couture : garder u croissant le long d'une rangée
    for i in range(nlat + 1):
        base = i * (nlon + 1); prec = None
        for j in range(nlon + 1):
            u, v = UV[base + j]
            if prec is not None and u < prec - 0.5: u += 1.0
            UV[base + j] = (u, v); prec = u
    for i in range(nlat):
        for j in range(nlon):
            a = i * (nlon + 1) + j
            F.append((a, a + 1, a + nlon + 2, a + nlon + 1))
    return objet(nom, S, F, uv=UV, mat='carte', image=image)


def tranche(nom, lons, r0, r1, couleur0, couleur1, sens, nr=6, nlat=40):
    """Demi-anneaux plats dans les plans méridiens donnés (les faces de la coupe), du rayon r0 à r1."""
    S = []; C = []; F = []
    c0 = np.array(rvb(couleur0)); c1 = np.array(rvb(couleur1))
    for lon, s in zip(lons, sens):
        n0 = len(S)
        for i in range(nlat + 1):
            lat = -90 + 180 * i / nlat
            for k in range(nr + 1):
                t = k / nr; r = r0 + (r1 - r0) * t
                S.append(point(lon, lat, r))
                g = 0.04 * float(bruit(r * 30, lat / 14, 5))
                C.append(tuple(np.clip(c0 + (c1 - c0) * t + g, 0, 1)))
        for i in range(nlat):
            for k in range(nr):
                a = n0 + i * (nr + 1) + k
                q = (a, a + 1, a + nr + 2, a + nr + 1)
                F.append(q if s > 0 else q[::-1])
    return objet(nom, S, F, np.array(C), mat='craie')


if __name__ == '__main__':
    vide()
    carte = peins_carte()
    surface('croute', L1, L0 + 360, 72, carte)
    surface('quartier', L0, L1, 24, carte)
    faces = (L1, L0)
    tranche('croute_bord', faces, R_MANT, 1.0, '#7a5338', '#5d3f2c', (1, -1), nr=1)
    tranche('manteau', faces, R_EXT, R_MANT, '#c63f20', '#ee7a2c', (1, -1))
    tranche('noyau_externe', faces, R_INT * 0.9, R_EXT, '#ffb52e', '#f08a1c', (1, -1))
    # le quartier retiré porte les mêmes couches sur ses deux faces
    tranche('quartier_croute', faces, R_MANT, 1.0, '#7a5338', '#5d3f2c', (-1, 1), nr=1)
    tranche('quartier_manteau', faces, R_EXT, R_MANT, '#c63f20', '#ee7a2c', (-1, 1))
    tranche('quartier_noyau', faces, R_INT * 0.9, R_EXT, '#ffb52e', '#f08a1c', (-1, 1))
    f = Formes(); f.boule((0, 0, 0), R_INT, '#fff2a8', seg=28, ann=16); f.objet('noyau_interne')
    exporte('terre', uv=True)
