# Le château fort, ses douves, sa cour et le village : python3 outils/chateau.py  ->  modeles/chateau.glb
# Chaque objet exporté est une « zone » que le jeu sait montrer, cacher, animer ou faire toucher.
import os, sys, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from atelier import *
from atelier import _h

ICI = os.path.dirname(os.path.abspath(__file__))
C_PIERRE, C_PIERRE2, C_DALLE = '#dccfb2', '#d3c4a3', '#b9ad96'
C_ARDOISE, C_TUILE, C_CHAUME = '#5d7388', '#c0683f', '#d2b163'
C_BOIS, C_BOIS2, C_CREPI = '#8a6240', '#5a4028', '#efe3c8'
SOMBRE = lin('#1c1a22')
FER = lin('#4a4a52')
pieces = []
reperes = []


def piece(nom):
    P = Piece(nom); pieces.append(P); return P


def poutre(P, mat, a, b, e, col, l=None):
    """Une poutre de section e x l entre deux points."""
    a, b = np.asarray(a, float), np.asarray(b, float)
    d = b - a; L = np.linalg.norm(d); d = d / L
    ref = Z if abs(d[2]) < 0.9 else X
    u = unit(np.cross(ref, d)); v = np.cross(d, u)
    M = np.eye(4); M[:3, 0] = d; M[:3, 1] = u; M[:3, 2] = v; M[:3, 3] = a
    l = l or e
    P.pousse(M); P.boite(mat, (0, -e / 2, -l / 2), (L, e / 2, l / 2), col); P.tire()


def fente(P, x, z, w=0.24, h=1.7, y=0.0, cadre=True):
    """Une meurtrière sur une façade (repère local : la façade est le plan y, elle regarde -y)."""
    P.boite('sombre', (x - w / 2, y - 0.03, z), (x + w / 2, y + 0.2, z + h), SOMBRE, sans='y+')
    if cadre:
        c = pierre(C_DALLE, mousse=False)
        P.boite('pierre', (x - w / 2 - 0.16, y - 0.06, z - 0.2), (x + w / 2 + 0.16, y + 0.1, z), c)
        P.boite('pierre', (x - w / 2 - 0.16, y - 0.06, z + h), (x + w / 2 + 0.16, y + 0.1, z + h + 0.2), c)


def baie(P, x, z, w, h, y=0.0, double=False, mat='sombre', col=None):
    """Une fenêtre ou une porte en plein cintre, avec son encadrement de pierre."""
    col = SOMBRE if col is None else col
    cadre = pierre('#c4b596', mousse=False)
    def une(xc, w):
        r = w / 2; n = 8
        P.boite(mat, (xc - r, y - 0.05, z), (xc + r, y + 0.2, z + h - r), col, sans='y+z+')
        pts = [(xc + r * math.cos(math.pi * i / n), y - 0.05, z + h - r + r * math.sin(math.pi * i / n)) for i in range(n + 1)]
        P.poly(mat, pts, col, -Y)
        for i in range(n):   # l'arc de pierre
            a0, a1 = math.pi * i / n, math.pi * (i + 1) / n
            q = [(xc + rr * math.cos(a), y - 0.1, z + h - r + rr * math.sin(a)) for rr, a in ((r, a0), (r + 0.22, a0), (r + 0.22, a1), (r, a1))]
            P.poly('pierre', q, cadre, -Y)
        for sx in (-1, 1):
            P.boite('pierre', (xc + sx * r, y - 0.1, z), (xc + sx * (r + 0.22), y + 0.1, z + h - r), cadre)
    if double:
        une(x - w * 0.27, w * 0.46); une(x + w * 0.27, w * 0.46)
    else:
        une(x, w)
    P.boite('pierre', (x - w / 2 - 0.3, y - 0.14, z - 0.18), (x + w / 2 + 0.3, y + 0.1, z), cadre)


# ------------------------------------------------------------------ les tours
def tour(c, r, zt, parties, toit_h=6.6, fentes=(4.6, 9.2), drapeau=False, talus=0.8, nseg=28):
    """Une tour ronde. parties : 4 pièces [pied, fût, couronne, toit] (certaines peuvent être la même)."""
    pied, fut, cour, toit = parties
    col = pierre(C_PIERRE, pied=-1.0, haut=6.0)
    zm = 5.0
    pied.cyl('pierre', c, r + talus, r, -3.0, 2.2, col, n=nseg, rangs=3)
    pied.cyl('pierre', c, r, r, 2.2, zm, col, n=nseg, rangs=2, haut=col)
    fut.cyl('pierre', c, r, r, zm, zt - 1.3, col, n=nseg, rangs=3, haut=col)
    # les meurtrières regardent dehors
    cx, cy = c
    vers = math.atan2(cy, cx)
    for z in fentes:
        for k in (-1.0, 0.0, 1.0) if z < 6 else (-0.5, 0.5):
            a = vers + k * 0.85
            P = pied if z + 1.7 <= zm else fut
            if z < zm < z + 1.7: z = zm + 0.4
            P.pousse(tr(cx, cy, 0), rz(a + math.pi / 2), tr(0, -r - 0.012, 0)); fente(P, 0, z); P.tire()
    # la couronne : un encorbellement, le parapet, les créneaux
    cc = pierre(C_PIERRE, pied=zt - 3, haut=3, mousse=False)
    ro = r + 0.5
    cour.cyl('pierre', c, r, ro, zt - 1.3, zt - 0.7, cc, n=nseg, bas=cc)
    nb = 14
    for i in range(nb):   # les corbeaux, petits supports de pierre
        a = TAU * (i + 0.5) / nb
        cour.pousse(tr(cx, cy, 0), rz(a)); cour.boite('pierre', (r - 0.1, -0.2, zt - 1.9), (r + 0.3, 0.2, zt - 1.25), pierre(C_DALLE, mousse=False)); cour.tire()
    cour.anneau('pierre', c, ro - 0.5, ro, zt - 0.7, zt + 1.0, cc, n=nseg)
    cour.poly('pierre', [(cx + (ro - 0.5) * math.cos(TAU * i / nseg), cy + (ro - 0.5) * math.sin(TAU * i / nseg), zt) for i in range(nseg)], lin(C_DALLE) * 0.8, Z)
    cour.merlons_ronds('pierre', c, ro - 0.5, ro, zt + 1.0, zt + 2.0, cc, nb=nb // 2 + 2, plein=0.56, n=3)
    # le toit en poivrière
    if toit is not None:
        ar = nuance(C_ARDOISE, 0.1, 0.5)
        toit.cyl('pierre', c, r - 1.0, r - 1.0, zt, zt + 1.4, cc, n=nseg)
        toit.cyl('ardoise', c, r - 0.45, 0.0, zt + 1.4, zt + 1.4 + toit_h, ar, n=nseg, rangs=5)
        toit.cyl('bois', c, r - 0.45, r - 1.0, zt + 1.25, zt + 1.4, lin(C_BOIS2), n=nseg, bas=lin(C_BOIS2))
        zs = zt + 1.4 + toit_h
        toit.boule('fer', (cx, cy, zs + 0.05), 0.24, lin('#c9a23c'), n=8, m=6)
        if drapeau:
            toit.cyl('fer', c, 0.06, 0.05, zs, zs + 3.2, FER, n=6, haut=FER)
            toit.boule('fer', (cx, cy, zs + 3.25), 0.12, lin('#c9a23c'), n=8, m=6)


def mur(P, x0, x1, fentes=True):
    """Une courtine du rempart sud (les autres sont les mêmes, tournées)."""
    col = pierre(C_PIERRE, pied=-1.0, haut=6.0)
    haut = pierre(C_PIERRE, pied=6, haut=3, mousse=False)
    P.boite({'*': 'pierre'}, (x0, -21.2, -3), (x1, -18.8, 9.0), {'*': col, 'z+': lin(C_DALLE) * 0.85}, sans='z-')
    P.boite('pierre', (x0, -21.32, 8.5), (x1, -21.2, 8.85), haut)            # le bandeau
    P.boite('pierre', (x0, -21.2, 9.0), (x1, -20.7, 10.05), haut, sans='z-')    # le parapet
    P.merlons_droits('pierre', (x0, -21.2), (x1, -21.2), 10.05, 11.1, 0.5, haut, pas=2.0, plein=0.58)
    P.boite('pierre', (x0, -19.1, 9.0), (x1, -18.8, 9.3), haut, sans='z-')
    if fentes:
        n = max(1, int((x1 - x0) / 5.5))
        for i in range(n):
            P.pousse(tr(0, -21.2, 0)); fente(P, x0 + (x1 - x0) * (i + 0.5) / n, 4.4); P.tire()


def hourds(P, x0, x1):
    """Une galerie de bois accrochée en haut du mur : par son plancher troué, on surveille le pied du rempart."""
    b, b2 = nuance(C_BOIS, 0.12, 1.3), lin(C_BOIS2)
    n = int((x1 - x0) / 1.6)
    for i in range(n + 1):
        x = x0 + (x1 - x0) * i / n
        P.boite('bois', (x - 0.11, -22.75, 8.95), (x + 0.11, -21.2, 9.17), b2)        # les poutres qui sortent du mur
        poutre(P, 'bois', (x, -21.25, 8.0), (x, -22.6, 8.95), 0.14, b2)                # les jambes de force
        P.boite('bois', (x - 0.09, -22.75, 9.17), (x + 0.09, -22.57, 11.0), b2)        # les poteaux
    P.boite('bois', (x0, -22.72, 9.17), (x1, -21.2, 9.27), b)                          # le plancher
    P.boite('bois', (x0, -22.7, 9.27), (x1, -22.62, 10.25), b)                         # la paroi de planches
    for i in range(n):                                                                  # ses ouvertures de tir
        x = x0 + (x1 - x0) * (i + 0.5) / n
        P.boite('sombre', (x - 0.3, -22.72, 9.65), (x + 0.3, -22.6, 9.95), SOMBRE, sans='y+')
    P.dalle('bois', [(x0 - 0.2, -23.05, 10.85), (x1 + 0.2, -23.05, 10.85), (x1 + 0.2, -20.6, 12.05), (x0 - 0.2, -20.6, 12.05)], 0.12, nuance('#74583c', 0.12, 1.1), b2)


# ------------------------------------------------------------------ le château
def chateau():
    R = 4.2
    coins = {'so': (-20, -20), 'se': (20, -20), 'ne': (20, 20), 'no': (-20, 20)}
    for k, c in coins.items():
        if k == 'se':   # la tour qu'on reconstruit pierre par pierre : quatre pièces
            ps = [piece('tourjeu_0'), piece('tourjeu_1'), piece('tourjeu_2'), piece('tourjeu_3')]
            tour(c, R, 14.0, ps, drapeau=False)
        else:
            t, toit = piece('tour_' + k), piece('toit_' + k)
            tour(c, R, 14.0, [t, t, t, toit], drapeau=(k in ('no', 'ne')))

    P = piece('rempart')
    for q in range(4):
        P.pousse(rz(q * math.pi / 2))
        if q == 0:
            mur(P, -16.4, -3.4); mur(P, 3.4, 16.4)
        else:
            mur(P, -16.4, 16.4)
        P.tire()
    # l'escalier de pierre qui monte au chemin de ronde
    ce = pierre(C_DALLE, mousse=False)
    for i in range(18):
        x = 15.6 - i * 0.62
        P.boite('pierre', (x - 0.62, -18.8, 0), (x, -17.5, (i + 1) * 0.5), ce, sans='z-y-')
    P.boite('pierre', (15.6 - 18 * 0.62 - 1.4, -18.8, 0), (15.6 - 18 * 0.62, -17.5, 9.0), ce, sans='z-y-')

    H = piece('hourds'); hourds(H, -15.6, -8.2)

    # ---- le châtelet d'entrée
    G = piece('chatelet')
    col = pierre(C_PIERRE, pied=-1.0, haut=6.0)
    haut = pierre(C_PIERRE, pied=8, haut=3, mousse=False)
    y0, y1, zs, ra, zt = -23.5, -17.5, 3.0, 2.0, 12.0
    G.boite('pierre', (-3.5, y0, -3), (-2, y1, zs + ra), col, sans='z-z+')
    G.boite('pierre', (2, y0, -3), (3.5, y1, zs + ra), col, sans='z-z+')
    G.boite('pierre', (-3.5, y0, zs + ra), (3.5, y1, zt), {'*': col, 'z+': lin(C_DALLE) * 0.85})
    G.boite('pierre', (-2, y0, -3), (2, y1, 0.04), {'*': col, 'z+': lin(C_DALLE) * 0.8}, sans='z-')
    n = 12
    for i in range(n):   # la voûte du passage
        a0, a1 = math.pi * i / n, math.pi * (i + 1) / n
        p0 = (ra * math.cos(a0), zs + ra * math.sin(a0)); p1 = (ra * math.cos(a1), zs + ra * math.sin(a1))
        G.poly('pierre', [(p0[0], y0, p0[1]), (p1[0], y0, p1[1]), (p1[0], y1, p1[1]), (p0[0], y1, p0[1])], lin(C_PIERRE) * 0.5,
               lisses=[(-math.cos(a0), 0, -math.sin(a0)), (-math.cos(a1), 0, -math.sin(a1)), (-math.cos(a1), 0, -math.sin(a1)), (-math.cos(a0), 0, -math.sin(a0))],
               n=(-math.cos(a0), 0, -math.sin(a0)))
        for y, nn in ((y0, -Y), (y1, Y)):
            G.poly('pierre', [(p0[0], y, p0[1]), (p1[0], y, p1[1]), (p1[0], y, zs + ra), (p0[0], y, zs + ra)], col, nn)
            q = [(rr * math.cos(a), y + nn[1] * 0.08, zs + rr * math.sin(a)) for rr, a in ((ra, a0), (ra + 0.35, a0), (ra + 0.35, a1), (ra, a1))]
            G.poly('pierre', q, pierre('#c4b596', mousse=False), nn)       # les claveaux de l'arc
    # les murs sombres du passage
    for sx in (-1, 1):
        G.poly('pierre', [(sx * 2, y0, 0), (sx * 2, y1, 0), (sx * 2, y1, zs), (sx * 2, y0, zs)], lin(C_PIERRE) * 0.6, (-sx, 0, 0))
    # le haut : parapet et créneaux
    for y, cote in ((y0, 1), (y1, -1)):
        G.boite('pierre', (-3.5, y, zt), (3.5, y + cote * 0.5, zt + 1.0), haut, sans='z-')
        a, b = ((-3.5, y), (3.5, y)) if cote == 1 else ((3.5, y), (-3.5, y))
        G.merlons_droits('pierre', a, b, zt + 1.0, zt + 2.0, 0.5, haut, pas=1.75, plein=0.58)
    G.boite('pierre', (-3.62, y0 - 0.12, zt - 0.5), (3.62, y0, zt - 0.15), haut)
    # les fentes des chaînes
    for sx in (-1, 1):
        G.boite('sombre', (sx * 1.55 - 0.16, y0 - 0.02, 6.0), (sx * 1.55 + 0.16, y0 + 0.2, 6.5), SOMBRE, sans='y+')
    bl = [(-0.85, 9.95), (0.85, 9.95), (0.85, 8.9), (0, 7.85), (-0.85, 8.9)]      # le blason du seigneur (inventé) : rouge, au chevron d'or
    G.poly('uni', [(x * 1.12, y0 - 0.05, 8.95 + (z - 8.95) * 1.1) for x, z in bl], lin('#e8d9a8'), -Y)
    G.poly('uni', [(x, y0 - 0.09, z) for x, z in bl], lin('#b3262b'), -Y)
    G.poly('uni', [(-0.85, y0 - 0.12, 8.75), (0, y0 - 0.12, 9.5), (0, y0 - 0.12, 9.15), (-0.85, y0 - 0.12, 8.9 - 0.5 + 0.0)][::1], lin('#e8b93c'), -Y)
    G.poly('uni', [(0.85, y0 - 0.12, 8.75), (0, y0 - 0.12, 9.5), (0, y0 - 0.12, 9.15), (0.85, y0 - 0.12, 8.4)], lin('#e8b93c'), -Y)
    G.pousse(tr(0, y0, 0)); fente(G, -2.75, 7.2, h=1.3); fente(G, 2.75, 7.2, h=1.3); G.tire()
    G.pousse(rz(math.pi), tr(0, -y1, 0)); baie(G, 0, 7.4, 1.5, 1.9, double=True); G.tire()
    # ses deux tours
    for sx in (-1, 1):
        tg = piece('toit_g' + ('o' if sx < 0 else 'e'))
        tour((sx * 5.6, -22.0), 3.1, 12.6, [G, G, G, tg], toit_h=5.0, fentes=(4.4, 8.4), talus=0.7, nseg=22)

    # ---- la herse et le pont-levis
    Hs = piece('herse')
    bh = nuance('#4b3a2c', 0.1, 2.0)
    for i in range(9):
        x = -1.8 + i * 0.45
        Hs.boite('bois', (x - 0.07, -22.97, 0.3), (x + 0.07, -22.83, 5.3), bh)
        Hs.cyl('fer', (x, -22.9), 0.0001, 0.1, 0.02, 0.3, FER, n=4)
    for z in (0.75, 1.65, 2.55, 3.45, 4.35, 5.2):
        Hs.boite('bois', (-1.95, -23.0, z - 0.07), (1.95, -22.8, z + 0.07), bh)
        for i in range(9):
            Hs.boite('fer', (-1.8 + i * 0.45 - 0.05, -23.03, z - 0.05), (-1.8 + i * 0.45 + 0.05, -22.77, z + 0.05), FER)

    Pl = piece('pont')
    bp = nuance(C_BOIS, 0.14, 1.6)
    Pl.dalle('bois', [(-1.9, -29.3, 0.05), (1.9, -29.3, 0.05), (1.9, -23.5, 0.05), (-1.9, -23.5, 0.05)], 0.22, bp, lin(C_BOIS2))
    for sx in (-1, 1):
        Pl.boite('bois', (sx * 1.9 - 0.11, -29.3, 0.05), (sx * 1.9 + 0.11, -23.55, 0.25), lin(C_BOIS2))
        Pl.boite('fer', (sx * 1.9 - 0.14, -29.05, 0.25), (sx * 1.9 + 0.14, -28.75, 0.36), FER)
    for y in (-28.9, -26.4, -24.0):
        Pl.boite('fer', (-1.9, y - 0.06, 0.05), (1.9, y + 0.06, 0.075), FER)
        Pl.boite('bois', (-1.9, y - 0.1, -0.3), (1.9, y + 0.1, -0.17), lin(C_BOIS2))

    D = piece('pont_dormant')
    D.dalle('bois', [(-2.0, -35.2, 0.05), (2.0, -35.2, 0.05), (2.0, -29.38, 0.05), (-2.0, -29.38, 0.05)], 0.22, bp, lin(C_BOIS2))
    D.boite('pierre', (-2.3, -30.6, -3.2), (2.3, -29.45, -0.17), pierre(C_PIERRE, pied=-1.2, haut=3))
    D.boite('pierre', (-2.5, -35.4, -3.2), (2.5, -33.0, -0.17), pierre(C_PIERRE, pied=-1.2, haut=3))
    for sx in (-1, 1):
        for y in (-35.0, -33.1, -31.2, -29.6):
            D.boite('bois', (sx * 1.93 - 0.08, y - 0.08, 0.05), (sx * 1.93 + 0.08, y + 0.08, 1.15), lin(C_BOIS2))
        D.boite('bois', (sx * 1.93 - 0.06, -35.1, 1.05), (sx * 1.93 + 0.06, -29.5, 1.17), lin(C_BOIS))
        D.boite('bois', (sx * 1.93 - 0.04, -35.1, 0.55), (sx * 1.93 + 0.04, -29.5, 0.65), lin(C_BOIS))

    donjon(); cour()
    fondations()


def donjon():
    P = piece('donjon')
    cx, cy, d, zt = -7.5, 8.5, 5.0, 25.0
    col = pierre(C_PIERRE2, pied=0, haut=8.0, mousse=False)
    haut = pierre(C_PIERRE2, pied=20, haut=5, mousse=False)
    P.pousse(tr(cx, cy, 0))
    t = 1.1
    for q in range(4):
        P.pousse(rz(q * math.pi / 2))
        P.poly('pierre', [(-d - t, -d - t, -0.3), (d + t, -d - t, -0.3), (d, -d, 3.2), (-d, -d, 3.2)], col, -Y)      # le talus
        P.poly('pierre', [(-d, -d, 3.2), (d, -d, 3.2), (d, -d, zt), (-d, -d, zt)], col, -Y)
        for x in (-d + 0.85, 0.0, d - 0.85):   # les contreforts plats
            w = 0.85 if x else 0.7
            P.boite('pierre', (x - w, -d - 0.35, 3.0), (x + w, -d, zt - 2.4), col, sans='y+')
            P.poly('pierre', [(x - w, -d - 0.35, zt - 2.4), (x + w, -d - 0.35, zt - 2.4), (x + w, -d, zt - 1.7), (x - w, -d, zt - 1.7)], col, (0, -1, 1))
        P.boite('pierre', (-d - 0.3, -d - 0.3, zt - 1.5), (d + 0.3, -d, zt - 1.1), haut)                          # le bandeau
        P.boite('pierre', (-d - 0.3, -d - 0.3, zt - 1.1), (d + 0.3, -d + 0.25, zt + 0.95), haut, sans='z-')          # le parapet
        P.merlons_droits('pierre', (-d - 0.3, -d - 0.3), (d + 0.3, -d - 0.3), zt + 0.95, zt + 2.0, 0.55, haut, pas=1.9, plein=0.58)
        P.pousse(tr(0, -d, 0))
        for x in (-2.45, 2.45):
            fente(P, x, 5.2, h=1.4); fente(P, x, 10.6, h=1.5)
        baie(P, -2.45, 15.4, 1.5, 2.0, double=True); baie(P, 2.45, 15.4, 1.5, 2.0, double=True)
        baie(P, 2.45 if q % 2 else -2.45, 20.0, 0.8, 1.5)
        P.tire(); P.tire()
    P.poly('pierre', [(-d, -d, zt), (d, -d, zt), (d, d, zt), (-d, d, zt)], lin(C_DALLE) * 0.8, Z)
    # la porte est en hauteur : on y monte par un escalier de bois, qu'on peut retirer
    P.pousse(tr(0, -d, 0)); baie(P, 0, 7.0, 1.5, 2.6, mat='bois', col=nuance(C_BOIS2, 0.1, 2)); P.tire()
    P.tire()
    b, b2 = nuance(C_BOIS, 0.12, 1.4), lin(C_BOIS2)
    yb = cy - d - 0.36
    P.boite('bois', (cx - 1.5, yb - 1.9, 6.78), (cx + 1.5, yb, 6.95), b)                # le palier
    for x in (cx - 1.4, cx + 1.4):
        P.boite('bois', (x - 0.11, yb - 1.85, 0), (x + 0.11, yb - 1.63, 6.78), b2)
        P.boite('bois', (x - 0.07, yb - 1.85, 6.95), (x + 0.07, yb - 1.71, 8.0), b2)
    P.boite('bois', (cx - 1.4, yb - 1.84, 7.9), (cx + 1.4, yb - 1.72, 8.02), b)
    nm = 14
    for i in range(nm):   # les marches descendent vers l'est
        x = cx + 1.5 + i * 0.58; z = 6.78 - (i + 1) * (6.78 / (nm + 0.5))
        P.boite('bois', (x, yb - 1.85, z + 0.3), (x + 0.62, yb - 0.55, z + 0.42), b)
    for y in (yb - 1.8, yb - 0.6):
        poutre(P, 'bois', (cx + 1.5, y, 6.75), (cx + 1.5 + nm * 0.58 + 0.3, y, 0.05), 0.12, b2, 0.3)
        poutre(P, 'bois', (cx + 1.5, y, 7.95), (cx + 1.5 + nm * 0.58 + 0.3, y, 1.15), 0.08, b2, 0.1)
    for i in (4, 9):
        x = cx + 1.5 + i * 0.58
        P.boite('bois', (x, yb - 1.86, 0), (x + 0.18, yb - 1.68, 6.78 - i * 0.45), b2)
        P.boite('bois', (x, yb - 0.72, 0), (x + 0.18, yb - 0.54, 6.78 - i * 0.45), b2)
    # la tourelle de guet et son drapeau
    T = piece('toit_donjon')
    c = (cx - 3.4, cy + 3.4)
    T.cyl('pierre', c, 1.7, 1.7, zt, zt + 4.6, haut, n=16)
    T.cyl('pierre', c, 1.7, 1.95, zt + 4.0, zt + 4.6, haut, n=16)
    T.pousse(tr(c[0], c[1], 0), rz(-math.pi * 0.75 + math.pi / 2), tr(0, -1.71, 0)); fente(T, 0, zt + 1.6, h=1.3, cadre=False); T.tire()
    T.cyl('ardoise', c, 2.15, 0.0, zt + 4.6, zt + 8.4, nuance(C_ARDOISE, 0.1, 0.5), n=16, rangs=3)
    T.cyl('bois', c, 2.15, 1.7, zt + 4.5, zt + 4.6, lin(C_BOIS2), n=16, bas=lin(C_BOIS2))
    T.cyl('fer', c, 0.07, 0.05, zt + 8.3, zt + 12.0, FER, n=6, haut=FER)
    T.boule('fer', (c[0], c[1], zt + 12.05), 0.14, lin('#c9a23c'), n=8, m=6)


def tonneau(P, x, y, z=0.0, r=0.42, h=1.0):
    b = nuance('#93683f', 0.12, 3)
    P.cyl('bois', (x, y), r * 0.86, r, z, z + h / 2, b, n=12, bas=b)
    P.cyl('bois', (x, y), r, r * 0.86, z + h / 2, z + h, b, n=12, haut=lin(C_BOIS2), hmat='bois')
    for zz in (0.18, 0.82):
        P.cyl('fer', (x, y), r * 0.93 + 0.012, r * 0.93 + 0.012, z + h * zz - 0.04, z + h * zz + 0.04, FER, n=12)


def roue(P, c, r, ep=0.12):
    """Une roue de charrette dans le plan xz, d'axe y, centrée en c."""
    b = lin(C_BOIS2)
    P.pousse(tr(*c), rx(math.pi / 2))
    P.anneau('bois', (0, 0), r - 0.1, r, -ep / 2, ep / 2, b, n=16, dessous=True)
    P.cyl('bois', (0, 0), 0.12, 0.12, -ep, ep, b, n=8, haut=b, bas=b)
    for i in range(8):
        a = TAU * i / 8
        poutre(P, 'bois', (0.1 * math.cos(a), 0.1 * math.sin(a), 0), ((r - 0.08) * math.cos(a), (r - 0.08) * math.sin(a), 0), 0.06, b)
    P.tire()


def cour():
    b, b2 = nuance(C_BOIS, 0.12, 1.4), lin(C_BOIS2)
    # ---- le logis : la grande salle où vit le seigneur
    L = piece('logis')
    crepi = pierre(C_CREPI, pied=0, haut=3, mousse=False, grain=0.04)
    x0, x1, y0, y1, h = 2.5, 17.6, 11.6, 18.7, 6.4
    L.boite('crepi', (x0, y0, 0), (x1, y1, h), crepi, sans='z-z+y+')
    L.boite('pierre', (x0 - 0.12, y0 - 0.12, 0), (x1, y1, 0.9), pierre(C_PIERRE2, pied=0, haut=2, mousse=False), sans='z-y+')
    L.toit2('tuile', x0, x1, y0, y1, h, 3.9, nuance(C_TUILE, 0.12, 0.6), axe='x', pmat='crepi', pcol=crepi, debord=0.5)
    L.boite('pierre', (x1 - 1.5, y0 + 2.6, h), (x1 - 0.3, y0 + 4.0, h + 6.4), pierre(C_PIERRE2, pied=6, haut=5, mousse=False))
    L.boite('pierre', (x1 - 1.62, y0 + 2.48, h + 6.4), (x1 - 0.18, y0 + 4.12, h + 6.7), pierre(C_DALLE, mousse=False))
    L.pousse(tr(0, y0, 0))
    baie(L, 5.2, 0, 1.7, 3.0, mat='bois', col=nuance(C_BOIS2, 0.1, 2))
    for x in (9.0, 12.0, 15.0): baie(L, x, 2.3, 1.7, 2.6, double=True)
    for x in (7.3, 10.5, 13.5, 16.6):
        L.boite('pierre', (x - 0.35, -0.4, 0), (x + 0.35, 0, 4.8), pierre(C_PIERRE2, pied=0, haut=3, mousse=False), sans='y+z-')
        L.poly('pierre', [(x - 0.35, -0.4, 4.8), (x + 0.35, -0.4, 4.8), (x + 0.35, 0, 5.5), (x - 0.35, 0, 5.5)], pierre(C_PIERRE2, mousse=False, pied=0, haut=3), (0, -1, 1))
    L.tire()
    L.pousse(rz(-math.pi / 2), tr(-(y0 + y1) / 2, x0, 0)); baie(L, 0, 2.3, 1.6, 2.4, double=True); L.tire()
    tonneau(L, 3.4, 10.9); tonneau(L, 4.3, 11.0); tonneau(L, 3.8, 10.9, z=1.0, r=0.36, h=0.8)

    # ---- le puits
    W = piece('puits')
    c = (6.0, -3.0)
    W.anneau('pierre', c, 0.8, 1.15, 0, 0.95, pierre(C_PIERRE2, pied=0, haut=1.5, mousse=True, grain=0.1), n=14)
    W.poly('sombre', [(c[0] + 0.8 * math.cos(TAU * i / 14), c[1] + 0.8 * math.sin(TAU * i / 14), 0.35) for i in range(14)], lin('#16283a'), Z)
    W.anneau('pierre', c, 1.15, 1.75, 0, 0.14, lin(C_DALLE) * 0.8, n=14)
    for sx in (-1, 1):
        W.boite('bois', (c[0] + sx * 1.05 - 0.1, c[1] - 0.1, 0.9), (c[0] + sx * 1.05 + 0.1, c[1] + 0.1, 2.75), b2)
    W.toit2('bois', c[0] - 1.25, c[0] + 1.25, c[1] - 0.9, c[1] + 0.9, 2.75, 0.85, nuance('#7d5c3c', 0.14, 1.2), axe='x', debord=0.2, ep=0.1)
    W.tube('bois', [(c[0] - 1.3, c[1], 1.95), (c[0] + 1.05, c[1], 1.95)], 0.11, b, n=8)
    W.tube('fer', [(c[0] - 1.3, c[1], 1.95), (c[0] - 1.45, c[1], 1.95), (c[0] - 1.45, c[1], 1.6), (c[0] - 1.75, c[1], 1.6)], 0.035, FER, n=6)   # la manivelle
    W.tube('bois', [(c[0] + 0.2, c[1] + 0.1, 1.9), (c[0] + 0.2, c[1] + 0.1, 1.42)], 0.025, lin('#cdb98a'), n=5)                              # la corde
    W.cyl('bois', (c[0] + 0.2, c[1] + 0.1), 0.2, 0.26, 1.0, 1.36, nuance('#9a6f44', 0.1, 4), n=10, bas=b2)
    W.tube('fer', [(c[0] - 0.05, c[1] + 0.1, 1.34), (c[0] + 0.2, c[1] + 0.1, 1.46), (c[0] + 0.45, c[1] + 0.1, 1.34)], 0.02, FER, n=5)

    # ---- la forge, contre le rempart de l'ouest
    F = piece('forge')
    pf = pierre(C_PIERRE2, pied=0, haut=3, mousse=False, grain=0.1)
    x0, x1, y0, y1 = -18.75, -12.4, -13.0, -5.0
    F.boite('pierre', (x0, y0, 0), (x1 + 1.0, y0 + 0.45, 3.0), pf, sans='z-')
    F.boite('pierre', (x0, y1 - 0.45, 0), (x1 + 1.0, y1, 3.0), pf, sans='z-')
    for y in (y0 + 0.22, (y0 + y1) / 2, y1 - 0.22):
        F.boite('bois', (x1 + 0.7, y - 0.13, 0), (x1 + 0.96, y + 0.13, 3.2), b2)
    F.boite('bois', (x1 + 0.7, y0, 3.2), (x1 + 0.96, y1, 3.42), b2)
    for sy, y in ((1, y0), (-1, y1)):   # les pignons
        F.poly('pierre', [(x0, y + sy * 0.0, 3.0), (x1 + 1.0, y, 3.0), (x1 + 1.0, y, 3.25), (x0, y, 4.85)], pf, (0, -sy, 0))
        F.poly('pierre', [(x0, y + sy * 0.45, 3.0), (x1 + 1.0, y + sy * 0.45, 3.0), (x1 + 1.0, y + sy * 0.45, 3.25), (x0, y + sy * 0.45, 4.85)], pf, (0, sy, 0))
    F.dalle('tuile', [(x0 - 0.02, y0 - 0.4, 5.1), (x1 + 1.5, y0 - 0.4, 3.3), (x1 + 1.5, y1 + 0.4, 3.3), (x0 - 0.02, y1 + 0.4, 5.1)], 0.16, nuance(C_TUILE, 0.12, 0.6), b2, 'bois')
    # le foyer, sa hotte et sa cheminée
    F.boite('pierre', (x0 + 0.05, -10.4, 0), (x0 + 1.9, -7.6, 1.05), pf, sans='z-')
    F.boite('feu', (x0 + 0.35, -10.0, 1.05), (x0 + 1.6, -8.0, 1.2), lin('#ff7a1a'))
    for i in range(7):
        F.boule('feu', (x0 + 0.5 + _h(i, 3) * 1.0, -9.8 + _h(i, 7) * 1.6, 1.22), 0.16 + 0.1 * _h(i, 9), lin('#ffb347') if i % 2 else lin('#2b2424'), n=6, m=4)
    F.cyl('pierre', (x0 + 0.95, -9.0), 1.5, 0.55, 2.3, 3.9, pf, n=4, a0=math.pi / 4, a1=TAU + math.pi / 4)
    F.cyl('pierre', (x0 + 0.95, -9.0), 0.55, 0.55, 3.9, 7.4, pf, n=4, a0=math.pi / 4, a1=TAU + math.pi / 4, haut=SOMBRE)
    F.cyl('pierre', (x0 + 0.95, -9.0), 0.68, 0.68, 7.2, 7.5, pierre(C_DALLE, mousse=False), n=4, a0=math.pi / 4, a1=TAU + math.pi / 4, bas=SOMBRE)
    # l'enclume sur son billot, le tonneau d'eau, les outils
    ex, ey = -13.6, -9.3
    F.cyl('bois', (ex, ey), 0.36, 0.33, 0, 0.62, nuance('#8a6a48', 0.1, 4), n=10, haut=lin('#b79872'))
    F.boite('fer', (ex - 0.2, ey - 0.14, 0.62), (ex + 0.2, ey + 0.14, 0.72), FER)
    F.boite('fer', (ex - 0.1, ey - 0.09, 0.72), (ex + 0.1, ey + 0.09, 0.88), FER * 0.9)
    F.boite('fer', (ex - 0.3, ey - 0.15, 0.88), (ex + 0.24, ey + 0.15, 1.04), FER * 1.25)
    F.tube('fer', [(ex + 0.24, ey, 0.97), (ex + 0.62, ey, 1.0)], [0.085, 0.01], FER * 1.25, n=8)
    tonneau(F, -13.3, -6.2, r=0.45, h=0.95)
    F.poly('eau_calme', [(-13.3 + 0.38 * math.cos(TAU * i / 12), -6.2 + 0.38 * math.sin(TAU * i / 12), 0.9) for i in range(12)], lin('#3f6f8f'), Z)
    F.boite('bois', (-17.0, y1 - 0.62, 1.7), (-14.0, y1 - 0.45, 1.85), b2)      # le râtelier
    for i, x in enumerate((-16.6, -15.9, -15.2, -14.5)):
        F.boite('fer', (x - 0.03, y1 - 0.58, 0.75 + 0.1 * (i % 2)), (x + 0.03, y1 - 0.52, 1.75), FER)
        if i % 2 == 0: F.boite('fer', (x - 0.14, y1 - 0.62, 0.62), (x + 0.14, y1 - 0.48, 0.82), FER * 1.2)
    for i in range(5):   # des fers à cheval tout neufs
        F.anneau('fer', (-17.6 + i * 0.02, -11.6 - i * 0.0), 0.1, 0.16, 0.02 + i * 0.045, 0.06 + i * 0.045, FER * 1.3, n=8, a0=0.5, a1=TAU - 0.5, dessous=True)
    F.boule('uni', (-17.9, -12.1, 0.0), (0.7, 0.6, 0.45), lin('#26232a'), n=8, m=5, z0=0)       # le tas de charbon de bois

    # ---- l'écurie, contre le rempart de l'est
    E = piece('ecurie')
    x0, x1, y0, y1 = 12.3, 18.75, -15.0, -3.0
    pl = nuance('#9b7650', 0.12, 1.5)
    for y in (y0, y0 + 4, y0 + 8, y1):
        E.boite('bois', (x0 - 0.13, y - 0.13, 0), (x0 + 0.13, y + 0.13, 3.25), b2)
        E.boite('bois', (x0, y - 0.07, 0), (x1, y + 0.07, 2.0 if y not in (y0, y1) else 3.1), pl)
    for sy, y in ((1, y0), (-1, y1)):
        E.poly('bois', [(x0, y, 3.1), (x1, y, 3.1), (x1, y, 4.9)], pl, (0, -sy, 0))
        E.poly('bois', [(x0, y, 3.1), (x1, y, 3.1), (x1, y, 4.9)], pl, (0, sy, 0))
    E.boite('bois', (x0 - 0.13, y0, 3.25), (x0 + 0.13, y1, 3.45), b2)
    E.dalle('chaume', [(x1 + 0.02, y0 - 0.45, 5.25), (x0 - 0.75, y0 - 0.45, 3.3), (x0 - 0.75, y1 + 0.45, 3.3), (x1 + 0.02, y1 + 0.45, 5.25)], 0.34, nuance(C_CHAUME, 0.14, 0.7), lin('#8a7340'))
    for i, y in enumerate((y0, y0 + 4, y0 + 8)):   # les portes basses des stalles
        if i == 1: continue
        E.boite('bois', (x0 - 0.05, y + 0.25, 0.15), (x0 + 0.05, y + 3.75, 1.35), pl)
        poutre(E, 'bois', (x0 - 0.07, y + 0.3, 0.25), (x0 - 0.07, y + 3.7, 1.25), 0.05, b2, 0.14)
        E.boite('fer', (x0 - 0.08, y + 0.25, 1.1), (x0 - 0.04, y + 0.6, 1.18), FER)
    E.boule('chaume', (x0 - 1.2, y1 - 1.3, 0), (1.25, 1.1, 0.95), nuance('#dcc06a', 0.16, 2.0), n=10, m=5, z0=0)       # le tas de foin
    E.boule('chaume', (x0 + 2.5, y0 + 6.0, 0), (2.0, 1.4, 0.4), nuance('#dcc06a', 0.16, 2.0), n=10, m=4, z0=0)          # la litière
    E.boite('bois', (x0 - 1.6, y0 + 4.7, 0.3), (x0 - 0.75, y0 + 7.3, 0.75), pl)          # l'abreuvoir
    E.poly('eau_calme', [(x0 - 1.5, y0 + 4.8, 0.69), (x0 - 0.85, y0 + 4.8, 0.69), (x0 - 0.85, y0 + 7.2, 0.69), (x0 - 1.5, y0 + 7.2, 0.69)], lin('#3f6f8f'), Z)
    for y in (y0 + 4.9, y0 + 7.1):
        E.boite('bois', (x0 - 1.5, y - 0.08, 0), (x0 - 0.85, y + 0.08, 0.3), b2)
    poutre(E, 'bois', (x0 - 0.25, y1 + 0.3, 0), (x0 - 0.05, y1 + 0.3, 1.9), 0.05, lin('#b08a5a'))       # la fourche
    for d in (-0.12, 0, 0.12):
        E.boite('fer', (x0 - 0.06 + 0, y1 + 0.3 + d - 0.012, 1.9), (x0 - 0.02, y1 + 0.3 + d + 0.012, 2.3), FER)

    # ---- la vie de la cour : une charrette, la quintaine des chevaliers, du bois, des sacs
    K = piece('cour')
    cxh, cyh = -6.5, -13.5
    K.pousse(tr(cxh, cyh, 0), rz(0.5))
    K.boite('bois', (-1.3, -0.75, 0.75), (1.3, 0.75, 0.85), pl)
    for sy in (-1, 1):
        K.boite('bois', (-1.3, sy * 0.75 - 0.04, 0.85), (1.3, sy * 0.75 + 0.04, 1.3), pl)
        roue(K, (0, sy * 0.92, 0.6), 0.6)
        poutre(K, 'bois', (1.3, sy * 0.55, 0.8), (3.0, sy * 0.45, 0.35), 0.07, b2)
    K.boite('bois', (-1.3 - 0.04, -0.75, 0.85), (-1.3 + 0.04, 0.75, 1.3), pl)
    K.tube('bois', [(0, -0.98, 0.6), (0, 0.98, 0.6)], 0.06, b2, n=6)
    K.boule('chaume', (-0.1, 0, 0.85), (1.15, 0.65, 0.7), nuance('#dcc06a', 0.16, 2.0), n=10, m=5, z0=0)
    K.tire()
    # la quintaine : un mannequin qui tourne, pour s'entraîner à la lance
    qx, qy = -1.5, -7.0
    K.cyl('bois', (qx, qy), 0.13, 0.11, 0, 2.5, b2, n=8)
    K.pousse(tr(qx, qy, 0), rz(0.5))
    K.boite('bois', (-1.3, -0.07, 2.25), (1.3, 0.07, 2.4), b)
    K.boule('uni', (0, 0, 2.85), 0.3, nuance('#d9c48a', 0.1, 4), n=10, m=7)
    K.boite('uni', (-0.3, -0.16, 1.6), (0.3, 0.16, 2.5), nuance('#b9a26a', 0.12, 3))
    K.poly('uni', [(-1.6, -0.1, 2.75), (-0.95, -0.1, 2.75), (-0.95, -0.1, 2.15), (-1.27, -0.1, 1.7), (-1.6, -0.1, 2.15)], lin('#b23a2e'), -Y)
    K.poly('uni', [(-1.6, -0.09, 2.75), (-0.95, -0.09, 2.75), (-0.95, -0.09, 2.15), (-1.27, -0.09, 1.7), (-1.6, -0.09, 2.15)], lin('#7a5636'), Y)
    K.tube('bois', [(1.25, 0, 2.3), (1.25, 0, 1.75)], 0.02, lin('#cdb98a'), n=5)
    K.boule('uni', (1.25, 0, 1.6), 0.2, lin('#8d7a5a'), n=8, m=6)
    K.tire()
    # le tas de bûches
    for j in range(3):
        for i in range(5 - j):
            y = 1.5 + i * 0.4 + j * 0.2
            K.pousse(tr(-17.8, y, 0.2 + j * 0.36), ry(math.pi / 2))
            K.cyl('bois', (0, 0), 0.19, 0.19, -0.7, 0.7, nuance('#7d5a3a', 0.15, 5), n=8, haut=lin('#c9a87a'), bas=lin('#c9a87a'))
            K.tire()
    for i, (x, y) in enumerate(((0.9, 10.6), (1.5, 11.0), (0.6, 11.3))):   # des sacs de grain
        K.boule('uni', (x, y, 0), (0.42, 0.38, 0.6), nuance('#cbb58a', 0.1, 5), n=8, m=5, z0=-0.2)
    tonneau(K, 15.5, 9.5); tonneau(K, 16.4, 9.9); tonneau(K, -11.0, -17.6)
    # le potager de la cour
    for i in range(4):
        K.boite('uni', (9.0, 4.2 + i * 1.3, 0), (14.5, 5.0 + i * 1.3, 0.16), nuance('#6d5236', 0.12, 2))
        for j in range(8):
            K.boule('feuillage', (9.4 + j * 0.68, 4.6 + i * 1.3, 0.2), (0.22, 0.22, 0.2 + 0.08 * (i % 2)), nuance('#5f9a3f' if i % 2 else '#7fb24a', 0.15, 3), n=6, m=3, z0=0)


def fondations():
    """Ce qu'on voit au début du chantier : le tracé au sol et les premières assises."""
    P = piece('fondations')
    col = pierre('#b7ab92', pied=-2, haut=3, mousse=False, grain=0.1)
    for c in ((-20, -20), (20, -20), (20, 20), (-20, 20)):
        P.cyl('pierre', c, 5.0, 4.2, -3, 0.6, col, n=24, haut=col)
    for sx in (-1, 1):
        P.cyl('pierre', (sx * 5.6, -22.0), 3.8, 3.1, -3, 0.6, col, n=20, haut=col)
    for q in range(4):
        P.pousse(rz(q * math.pi / 2)); P.boite('pierre', (-16.4, -21.2, -3), (16.4, -18.8, 0.5), col, sans='z-'); P.tire()
    P.boite('pierre', (-3.5, -23.5, -3), (3.5, -17.5, 0.55), col, sans='z-')
    P.boite('pierre', (-13.6, 2.4, -0.3), (-1.4, 14.6, 0.7), col, sans='z-')
    P.boite('uni', (-12.3, 3.7, 0.7), (-2.7, 13.3, 0.72), lin('#8a7a5e'))
    # des piquets et des cordes, pour tracer le plan ; des pierres taillées qui attendent
    b = lin(C_BOIS2)
    for x, y in ((2.5, 11.6), (17.6, 11.6), (2.5, 18.6), (17.6, 18.6)):
        P.cyl('bois', (x, y), 0.07, 0.05, 0, 0.8, b, n=5, haut=b)
    for a, c_ in (((2.5, 11.6), (17.6, 11.6)), ((2.5, 11.6), (2.5, 18.6)), ((17.6, 11.6), (17.6, 18.6))):
        P.tube('uni', [(a[0], a[1], 0.6), (c_[0], c_[1], 0.6)], 0.025, lin('#e8dcb8'), n=4)
    for i in range(9):
        x, y = 4 + (i % 3) * 1.1, -6 + (i // 3) * 0.75
        P.boite('pierre', (x, y, 0.0 + (i // 6) * 0.0), (x + 0.95, y + 0.6, 0.5), pierre(C_PIERRE, pied=-3, haut=1, mousse=False, grain=0.12), sans='z-')


# ------------------------------------------------------------------ le pays autour
COEUR, EAU_L0, EAU_L1 = 17.0, 4.2, 16.0


def contour(theta, L):
    """Le point, dans la direction theta, du carré arrondi à la distance L du carré de cœur."""
    d = np.array([math.cos(theta), math.sin(theta)])
    if L <= 0:
        s = COEUR + L
        return d * (s / max(abs(d[0]), abs(d[1])))
    lo, hi = 0.0, 600.0
    for _ in range(40):
        m = (lo + hi) / 2
        q = np.maximum(np.abs(d * m) - COEUR, 0)
        if np.linalg.norm(q) < L: lo = m
        else: hi = m
    return d * lo


def niveau(x, y):
    q = np.maximum(np.abs(np.array([x, y])) - COEUR, 0)
    return float(np.linalg.norm(q)) if (abs(x) > COEUR or abs(y) > COEUR) else max(abs(x), abs(y)) - COEUR


ROUTE = [(0, -33), (0, -44), (3, -56), (1, -70), (-6, -86), (-9, -110), (-4, -150), (6, -220)]


def dist_route(x, y):
    p = np.array([x, y]); best = 1e9
    for a, b in zip(ROUTE[:-1], ROUTE[1:]):
        a, b = np.array(a, float), np.array(b, float)
        t = max(0, min(1, np.dot(p - a, b - a) / np.dot(b - a, b - a)))
        best = min(best, np.linalg.norm(p - a - (b - a) * t))
    return best


def hauteur(x, y):
    L = niveau(x, y)
    if L <= 3.2: return 0.0
    if L <= 4.3: return -3.2 * doux((L - 3.2) / 1.1)
    if L <= 13.5: return -3.2 + 0.5 * (L - 4.3) / 9.2
    if L <= 17.0: return -2.7 + 2.55 * doux((L - 13.5) / 3.5)
    amp = 7.5 * doux((L - 85) / 120) + 16 * doux((L - 200) / 200)
    h = -0.15 + 0.15 * doux((L - 17) / 6)
    h += amp * (bruit(x * 0.011 + 3.1, y * 0.011 + 1.7) * 1.3 + bruit(x * 0.03, y * 0.03 + 9) * 0.45 - 0.5)
    h += 0.35 * doux((L - 22) / 20) * (bruit(x * 0.07 + 5, y * 0.07) - 0.5) * (1 - doux(1 - dist_route(x, y) / 8))
    return h


def terrain():
    T = piece('terrain')
    NA = 144
    Ls = [-17, -11, -5, 0, 1.8, 3.2, 3.7, 4.3, 6, 9, 12, 13.5, 14.6, 15.6, 16.4, 17.2, 19, 22, 26, 31, 37, 44, 52, 61, 71, 83, 97, 114, 135, 160, 190, 230, 280, 340, 420]
    herbe, herbe2, herbe3 = lin('#86ad52'), lin('#6f9c48'), lin('#a3bb5e')
    terre, boue, loin = lin('#bfa67c'), lin('#59573f'), lin('#7fa36a')
    def couleur(x, y, L, h):
        n1 = bruit(x * 0.05 + 11, y * 0.05); n2 = bruit(x * 0.21, y * 0.21 + 4)
        c = herbe * (1 - n1) + herbe2 * n1
        c = c * (1 - 0.35 * n2) + herbe3 * 0.35 * n2
        if L < 2.5:        # la cour : de la terre battue, de l'herbe dans les coins
            k = doux((bruit(x * 0.16 + 2, y * 0.16) - 0.25) * 2.2) * 0.85
            k = max(k, 1 - doux((abs(x) - 1.5) / 4)) if y < -8 else k
            c = c * (1 - k) + terre * (0.9 + 0.2 * n2) * k
        elif L < 17.4:     # les douves : de la vase, puis la berge
            k = doux((17.4 - L) / 3.0)
            c = c * (1 - k) + boue * k
        else:
            dr = dist_route(x, y)
            k = doux(1 - (dr - 9) / 22) * doux((-y - 34) / 12) * 0.35 * n2     # la terre du village
            c = c * (1 - k) + terre * k
            f = doux((L - 150) / 200)
            c = c * (1 - f) + loin * f
        return c
    pts = {}
    for j, L in enumerate(Ls):
        for i in range(NA):
            th = TAU * i / NA
            if j == 0: p = np.zeros(2)
            else: p = contour(th, L)
            h = hauteur(p[0], p[1])
            pts[(j, i)] = (np.array([p[0], p[1], h]), couleur(p[0], p[1], L, h))
    def normale(j, i):
        p = pts[(j, i)][0]
        e = 0.6 if Ls[j] < 30 else 3.0
        hx = hauteur(p[0] + e, p[1]) - hauteur(p[0] - e, p[1]); hy = hauteur(p[0], p[1] + e) - hauteur(p[0], p[1] - e)
        return unit((-hx / (2 * e), -hy / (2 * e), 1.0))
    N = {k: normale(*k) for k in pts}
    for j in range(len(Ls) - 1):
        for i in range(NA):
            i2 = (i + 1) % NA
            ks = [(j, i), (j, i2), (j + 1, i2), (j + 1, i)] if j > 0 else [(0, 0), (1, i2), (1, i)]
            _poly_couleurs(T, 'herbe', [pts[k][0] for k in ks], [pts[k][1] for k in ks], [N[k] for k in ks])

    # l'eau des douves : un anneau à plat
    E = piece('eau')
    NE = 96
    for i in range(NE):
        a0, a1 = TAU * i / NE, TAU * (i + 1) / NE
        q = [contour(a0, 3.6), contour(a1, 3.6), contour(a1, 16.9), contour(a0, 16.9)]
        E.poly('eau', [(p[0], p[1], -0.9) for p in q], lin('#3d7f9a'), Z, uv=[(p[0], p[1]) for p in q])

    # le chemin
    Ch = piece('chemin')
    ct = lin('#cdb78c')
    prec = None
    S = []
    for a, b in zip(ROUTE[:-1], ROUTE[1:]):
        a, b = np.array(a, float), np.array(b, float)
        n = max(2, int(np.linalg.norm(b - a) / 4))
        for k in range(n): S.append(a + (b - a) * k / n)
    S.append(np.array(ROUTE[-1], float))
    for k in range(2):   # on arrondit les angles
        S = [S[0]] + [(S[i - 1] + S[i] * 2 + S[i + 1]) / 4 for i in range(1, len(S) - 1)] + [S[-1]]
    bords = []
    for i, p in enumerate(S):
        d = unit(S[min(i + 1, len(S) - 1)] - S[max(i - 1, 0)]); nr = np.array([-d[1], d[0]])
        w = 2.1 + 0.35 * math.sin(i * 1.7)
        bords.append([np.array([*(p + nr * s), hauteur(*(p + nr * s)) + 0.06]) for s in (-w - 0.9, -w, w, w + 0.9)])
    hv = lin('#86ad52')
    for i in range(len(bords) - 1):
        A, B = bords[i], bords[i + 1]
        for k, (c0, c1) in enumerate(((hv, ct), (ct, ct), (ct, hv))):
            _poly_couleurs(Ch, 'terre', [A[k], A[k + 1], B[k + 1], B[k]], [c0, c1, c1, c0], [Z] * 4)


def _poly_couleurs(P, mat, pts, cols, nors):
    """Un polygone dont chaque coin a déjà sa couleur."""
    i0 = len(P.c)
    P.poly(mat, pts, (0, 0, 0), lisses=nors, uv=[(p[0], p[1]) for p in pts], n=Z)
    k = len(pts)
    g = np.zeros(3)
    for i in range(k): g += np.cross(pts[i], pts[(i + 1) % k])
    if g[2] < 0: cols = cols[::-1]
    for i in range(k): P.c[i0 + i] = tuple(np.clip(cols[i], 0, 1))


def maison(P, x, y, ang, w=6.0, d=4.6, h=2.6, toit='chaume', cheminee=True, graine=0):
    """Une maison de village : pans de bois, torchis, toit de chaume."""
    b2 = lin('#4f3824')
    crepi = pierre('#eadcbc', pied=0, haut=2, mousse=False, grain=0.05)
    z = hauteur(x, y)
    P.pousse(tr(x, y, z), rz(ang))
    P.boite('pierre', (-w / 2 - 0.06, -d / 2 - 0.06, -0.5), (w / 2 + 0.06, d / 2 + 0.06, 0.45), pierre(C_PIERRE2, pied=-0.5, haut=1.5, mousse=False, grain=0.12), sans='z-')
    P.boite('crepi', (-w / 2, -d / 2, 0.45), (w / 2, d / 2, h), crepi, sans='z-z+')
    e = 0.16
    for sx in (-1, 1):
        for sy in (-1, 1):
            P.boite('bois', (sx * w / 2 - e / 2 * (1 + sx), sy * d / 2 - e / 2 * (1 + sy), 0.45), (sx * w / 2 + e / 2 * (1 - sx), sy * d / 2 + e / 2 * (1 - sy), h), b2)
            # (poteaux d'angle, à cheval sur le mur)
    for sy in (-1, 1):
        yy = sy * (d / 2 + 0.02)
        for zz in (0.45, h - e):
            P.boite('bois', (-w / 2, yy - 0.03, zz), (w / 2, yy + 0.03, zz + e), b2)
        nb = max(2, int(w / 1.5))
        for i in range(1, nb):
            xx = -w / 2 + w * i / nb
            P.boite('bois', (xx - e / 2, yy - 0.03, 0.45), (xx + e / 2, yy + 0.03, h), b2)
        poutre(P, 'bois', (-w / 2 + 0.1, yy, 0.55), (-w / 2 + w / nb - 0.1, yy, h - 0.15), 0.06, b2, e)
        poutre(P, 'bois', (w / 2 - 0.1, yy, 0.55), (w / 2 - w / nb + 0.1, yy, h - 0.15), 0.06, b2, e)
    for sx in (-1, 1):
        xx = sx * (w / 2 + 0.02)
        for zz in (0.45, h - e):
            P.boite('bois', (xx - 0.03, -d / 2, zz), (xx + 0.03, d / 2, zz + e), b2)
        P.boite('bois', (xx - 0.03, -e / 2, 0.45), (xx + 0.03, e / 2, h + d * 0.36), b2)
    ht = d * 0.62
    P.toit2(toit, -w / 2, w / 2, -d / 2, d / 2, h, ht, nuance(C_CHAUME if toit == 'chaume' else C_TUILE, 0.14, 0.7), axe='x', debord=0.55, ep=0.3 if toit == 'chaume' else 0.16,
            pmat='crepi', pcol=crepi, dcol=lin('#8a7340'))
    # la porte et les petites fenêtres à volets
    xd = -w / 2 + w / max(2, int(w / 1.5)) * 1.5
    P.boite('bois', (xd - 0.45, -d / 2 - 0.05, 0.3), (xd + 0.45, -d / 2 + 0.1, 2.05), nuance('#6b4a30', 0.1, 3), sans='y+')
    P.boite('pierre', (xd - 0.6, -d / 2 - 0.5, -0.3), (xd + 0.6, -d / 2, 0.3), lin(C_DALLE) * 0.85, sans='z-')
    for xx, yy, sgn in ((w / 2 - w / max(2, int(w / 1.5)) * 0.5, -d / 2, -1), (0.0, d / 2, 1)):
        P.boite('sombre', (xx - 0.3, yy + sgn * 0.05, 1.2), (xx + 0.3, yy - sgn * 0.1, 1.85), SOMBRE)
        for s2 in (-1, 1):
            P.boite('bois', (xx + s2 * 0.3, yy + sgn * 0.04, 1.2), (xx + s2 * 0.62, yy + sgn * 0.09, 1.85), nuance('#7a8a5a' if graine % 2 else '#8a5a3a', 0.1, 3))
    if cheminee:
        P.boite('pierre', (w / 2 - 1.4, -0.35, h), (w / 2 - 0.7, 0.35, h + ht + 0.7), pierre(C_PIERRE2, pied=0, haut=3, mousse=False, grain=0.12), sans='z-')
        P.boite('sombre', (w / 2 - 1.28, -0.23, h + ht + 0.7), (w / 2 - 0.82, 0.23, h + ht + 0.71), SOMBRE, sans='z-')
    P.tire()


def arbre(P, x, y, s=1.0, graine=0, sapin=False, z=None):
    z = hauteur(x, y) if z is None else z
    tronc = nuance('#6e523a', 0.12, 2)
    if sapin:
        v = nuance('#3f7a4c', 0.14, 0.5)
        P.cyl('bois_uni', (x, y), 0.3 * s, 0.2 * s, z - 0.3, z + 2.0 * s, tronc, n=6)
        for k in range(4):
            r = (2.6 - k * 0.55) * s
            P.cyl('feuillage', (x, y), r, 0.0 if k == 3 else r * 0.25, z + (1.6 + k * 1.75) * s, z + (4.4 + k * 1.75) * s, v, n=9, rangs=1, bas=lin('#2f5a3a'))
        return
    hT = (2.6 + 1.2 * _h(graine, 1)) * s
    P.tube('bois_uni', [(x, y, z - 0.3), (x + 0.1 * s, y, z + hT * 0.5), (x, y + 0.1 * s, z + hT + 0.6 * s)], [0.42 * s, 0.3 * s, 0.2 * s], tronc, n=7)
    teintes = ('#5d9b45', '#6aa84d', '#4f8f48', '#7cb052')
    base = lin(teintes[graine % 4])
    def feu(p):
        t = doux((p[2] - (z + hT - 1.5 * s)) / (4.5 * s))
        return base * (0.62 + 0.55 * t) * (0.9 + 0.2 * bruit(p[0] * 0.9, p[1] * 0.9, p[2] * 0.9))
    for k in range(4):
        a = TAU * (k / 3 + _h(graine, k + 5)); rr = 1.15 * s if k < 3 else 0
        r = (1.9 + 0.5 * _h(graine, k + 9)) * s if k < 3 else 2.1 * s
        P.boule('feuillage', (x + rr * math.cos(a), y + rr * math.sin(a), z + hT + (0.9 + 0.5 * _h(graine, k)) * s + (1.3 * s if k == 3 else 0)), (r, r, r * 0.86), feu, n=9, m=6)


def village():
    V = piece('village')
    lieux = [(-13, -51, 0.25, 6.4, 4.8), (13, -54, -0.3, 5.6, 4.4), (-11, -63, -0.1, 5.6, 4.4), (12, -66, 0.15, 6.8, 5.0),
             (-14, -77, 0.5, 6.0, 4.6), (9, -80, -0.45, 5.4, 4.2), (-22, -55, 1.3, 5.0, 4.2), (22, -58, 1.75, 5.2, 4.2)]
    for i, (x, y, a, w, d) in enumerate(lieux):
        maison(V, x, y, a, w, d, h=2.5 + 0.3 * _h(i, 2), cheminee=(i % 3 != 2), graine=i)
    # l'église du village, en pierre
    x, y = 24, -74
    z = hauteur(x, y)
    pe = pierre(C_PIERRE, pied=z, haut=4, mousse=False)
    V.pousse(tr(x, y, z), rz(0.15))
    V.boite('pierre', (-3.2, -6, -0.4), (3.2, 6, 5.0), pe, sans='z-z+')
    V.toit2('tuile', -3.2, 3.2, -6, 6, 5.0, 3.4, nuance(C_TUILE, 0.12, 0.6), axe='y', pmat='pierre', pcol=pe, debord=0.4)
    V.boite('pierre', (-2.2, -9.6, -0.4), (2.2, -6, 10.5), pe, sans='z-')
    V.cyl('tuile', (0, -7.8), 3.4, 0.0, 10.5, 15.0, nuance(C_TUILE, 0.12, 0.6), n=4, a0=math.pi / 4, a1=TAU + math.pi / 4)
    V.boite('fer', (-0.04, -7.84, 15.0), (0.04, -7.76, 16.2), FER); V.boite('fer', (-0.35, -7.84, 15.75), (0.35, -7.76, 15.83), FER)
    V.pousse(tr(0, -9.6, 0)); baie(V, 0, 0, 1.5, 2.8, mat='bois', col=nuance(C_BOIS2, 0.1, 2)); baie(V, 0, 7.2, 1.2, 1.8, double=True); V.tire()
    for yy in (-3.5, 0, 3.5):
        V.pousse(rz(-math.pi / 2), tr(-yy, -3.2, 0)); baie(V, 0, 1.8, 0.8, 2.2); V.tire()
        V.pousse(rz(math.pi / 2), tr(yy, -3.2, 0)); baie(V, 0, 1.8, 0.8, 2.2); V.tire()
    V.tire()
    # des meules de foin, des barrières
    for i, (x, y) in enumerate(((-30, -62), (-33, -66), (17, -90), (-4, -92))):
        z = hauteur(x, y)
        V.cyl('chaume', (x, y), 1.5, 1.7, z - 0.2, z + 1.3, nuance('#d9bd68', 0.14, 1.5), n=10)
        V.cyl('chaume', (x, y), 1.8, 0.0, z + 1.3, z + 3.1, nuance('#d9bd68', 0.14, 1.5), n=10)
    b2 = lin('#6a5038')
    def barriere(pts):
        for a, b in zip(pts[:-1], pts[1:]):
            a, b = np.array(a, float), np.array(b, float)
            n = max(1, int(np.linalg.norm(b - a) / 2.4))
            for k in range(n + 1):
                p = a + (b - a) * k / n; z = hauteur(*p)
                V.boite('bois', (p[0] - 0.07, p[1] - 0.07, z - 0.2), (p[0] + 0.07, p[1] + 0.07, z + 1.05), b2)
                if k < n:
                    q = a + (b - a) * (k + 1) / n; z2 = hauteur(*q)
                    for hh in (0.5, 0.9):
                        poutre(V, 'bois', (p[0], p[1], z + hh), (q[0], q[1], z2 + hh), 0.05, b2, 0.09)
    barriere([(-27, -44), (-62, -44), (-62, -84), (-27, -84)])
    barriere([(-17, -58), (-17, -66)]); barriere([(15, -72), (15, -62)])

    # les champs : du blé, des légumes, de la terre labourée
    Cz = piece('champs')
    carres = [(-60, -45.5, -44.5, -57, '#dcbf5e', 'ble'), (-43, -45.5, -28.5, -57, '#7d5f40', 'labour'), (-60, -58.5, -40, -70, '#7ea646', 'labour'),
              (-38.5, -58.5, -28.5, -70, '#dcbf5e', 'ble'), (-60, -71.5, -28.5, -83, '#93b352', 'labour'), (33, -78, 58, -98, '#dcbf5e', 'ble'), (-58, -90, -24, -108, '#7d5f40', 'labour')]
    for (xa, ya, xb, yb, c, m) in carres:
        nx, ny = 6, 4
        cc = nuance(c, 0.08, 0.25)
        for i in range(nx):
            for j in range(ny):
                q = [(xa + (xb - xa) * (i + di) / nx, ya + (yb - ya) * (j + dj) / ny) for di, dj in ((0, 0), (1, 0), (1, 1), (0, 1))]
                Cz.poly(m, [(p[0], p[1], hauteur(*p) + 0.09 + (0.45 if m == 'ble' else 0)) for p in q], cc, Z, uv=q)
        if m == 'ble':   # le blé a une épaisseur
            for (pa, pb, nn) in (((xa, ya), (xb, ya), (0, 1, 0)), ((xb, ya), (xb, yb), (1, 0, 0)), ((xb, yb), (xa, yb), (0, -1, 0)), ((xa, yb), (xa, ya), (-1, 0, 0))):
                za, zb = hauteur(*pa), hauteur(*pb)
                Cz.poly('chaume', [(pa[0], pa[1], za), (pb[0], pb[1], zb), (pb[0], pb[1], zb + 0.54), (pa[0], pa[1], za + 0.54)], lin(c) * 0.8, nn)

    # les arbres : quelques modèles, et des repères (des objets vides) là où le jeu doit les planter
    for nom, kw in (('arbre_a', dict(graine=3)), ('arbre_b', dict(graine=6)), ('arbre_c', dict(graine=9)), ('sapin', dict(sapin=True))):
        arbre(piece(nom), 0, 0, graine=kw.get('graine', 0), sapin=kw.get('sapin', False), z=0.0)
    B = piece('buisson'); B.boule('feuillage', (0, 0, 0.4), (1.2, 1.1, 0.9), nuance('#64a04a', 0.16, 1.2), n=8, m=5)
    Rc = piece('rocher'); Rc.boule('pierre_uni', (0, 0, 0), (1.3, 1.0, 0.8), nuance('#a9a394', 0.12, 1.5), n=7, m=4, z0=-0.3)
    def repere(nom, x, y, s, i):
        reperes.append((nom, x, y, hauteur(x, y), s, TAU * _h(i, 77)))
    def libre(x, y, marge=0):
        if dist_route(x, y) < 9 - marge: return False
        if -66 < x < -22 and -112 < y < -40: return False          # les champs
        if 28 < x < 62 and -102 < y < -74: return False
        if -30 < x < 32 and -96 < y < -42: return False            # le village
        if 30 < x < 78 and -70 < y < -22: return False             # le pré où campent les assaillants
        return True
    g = 0
    for i in range(520):
        a = TAU * _h(i, 21); r = 44 + 250 * _h(i, 22) ** 1.2
        x, y = r * math.cos(a), r * math.sin(a)
        if not libre(x, y): continue
        dens = bruit(x * 0.02 + 40, y * 0.02)
        if dens < 0.42 and _h(i, 23) > 0.18: continue
        g += 1
        if g > 190: break
        sap = bruit(x * 0.015, y * 0.015 + 70) > 0.56
        repere('sapin' if sap else 'arbre_' + 'abc'[i % 3], x, y, 0.85 + 0.7 * _h(i, 24), i)
    for i, (x, y) in enumerate(((-20, -47), (18, -47), (-25, -70), (30, -64), (-3, -100), (19, -84), (-36, -40), (38, 30), (-40, 22), (-44, -8), (42, -6), (10, 46), (-20, 44))):
        repere('arbre_' + 'abc'[i % 3], x, y, 0.8 + 0.3 * _h(i, 31), i + 900)
    for i in range(70):
        a = TAU * _h(i, 41); r = 36 + 120 * _h(i, 42)
        x, y = r * math.cos(a), r * math.sin(a)
        if not libre(x, y, 3): continue
        repere('rocher' if i % 3 == 0 else 'buisson', x, y, 0.7 + 0.8 * _h(i, 46), i + 2000)


def siege():
    """Le camp des assaillants : des tentes, un trébuchet. Caché, sauf pendant la mission de la défense."""
    S = piece('siege')
    b2 = lin('#5a4028')
    for i, (x, y, c) in enumerate(((46, -34, '#c94f3a'), (53, -40, '#e8dcc0'), (44, -46, '#3a6ea8'), (58, -30, '#e8dcc0'), (62, -44, '#c94f3a'), (50, -55, '#e8dcc0'))):
        z = hauteur(x, y)
        c1, c2 = lin(c), lin('#f1e8d2')
        n = 12
        for k in range(n):   # des tentes rondes à bandes
            a0, a1 = TAU * k / n, TAU * (k + 1) / n
            cc = c1 if k % 2 else c2
            S.cyl('toile', (x, y), 2.3, 2.3, z - 0.2, z + 1.5, cc, n=1, a0=a0, a1=a1)
            S.cyl('toile', (x, y), 2.5, 0.0, z + 1.5, z + 4.0, cc, n=1, a0=a0, a1=a1)
        S.cyl('fer', (x, y), 0.05, 0.05, z + 3.9, z + 5.2, FER, n=5)
        S.poly('toile', [(x, y, z + 5.2), (x + 1.1, y, z + 4.95), (x, y, z + 4.7)], c1 if c != '#e8dcc0' else lin('#c94f3a'), Y)
        S.poly('toile', [(x, y, z + 5.2), (x + 1.1, y, z + 4.95), (x, y, z + 4.7)], c1 if c != '#e8dcc0' else lin('#c94f3a'), -Y)
    # le trébuchet : une longue poutre qui bascule sous le poids d'une caisse de pierres
    x, y = 40, -40
    z = hauteur(x, y)
    S.pousse(tr(x, y, z), rz(math.atan2(0 - y, 0 - x) + 0.25))
    for sy in (-1, 1):
        S.boite('bois', (-3.2, sy * 1.3 - 0.15, 0), (3.2, sy * 1.3 + 0.15, 0.3), b2)
        poutre(S, 'bois', (-2.2, sy * 1.3, 0.3), (0, sy * 0.9, 5.2), 0.22, b2)
        poutre(S, 'bois', (2.2, sy * 1.3, 0.3), (0, sy * 0.9, 5.2), 0.22, b2)
        roue(S, (-2.6, sy * 1.55, 0.5), 0.5); roue(S, (2.6, sy * 1.55, 0.5), 0.5)
    S.boite('bois', (-3.2, -1.3, 0.05), (-2.9, 1.3, 0.3), b2); S.boite('bois', (2.9, -1.3, 0.05), (3.2, 1.3, 0.3), b2)
    S.tube('bois', [(0, -1.1, 5.2), (0, 1.1, 5.2)], 0.13, b2, n=8)
    a = np.array([1.9, 0, 3.1]); bb = np.array([-5.4, 0, 9.6])
    poutre(S, 'bois', a, bb, 0.26, lin(C_BOIS), 0.3)
    S.boite('bois', (1.2, -0.8, 1.0), (2.8, 0.8, 2.6), nuance(C_BOIS, 0.12, 2)); S.boite('fer', (1.15, -0.85, 1.7), (2.85, 0.85, 1.85), FER)
    S.tube('bois', [(1.9, -0.5, 3.1), (1.9, -0.6, 2.6)], 0.04, b2, n=4); S.tube('bois', [(1.9, 0.5, 3.1), (1.9, 0.6, 2.6)], 0.04, b2, n=4)
    S.tube('bois', [bb, bb + np.array([0.6, 0, -3.0])], 0.025, lin('#cdb98a'), n=4)
    S.boule('pierre_uni', bb + np.array([0.6, 0, -3.2]), 0.42, nuance('#a9a394', 0.1, 3), n=8, m=6)
    S.tire()
    for i in range(5):
        S.boule('pierre_uni', (x + 4 + 0.8 * (i % 3), y - 3 + 0.8 * (i // 3), z + 0.3), 0.42, nuance('#a9a394', 0.1, 3), n=8, m=6)


if __name__ == '__main__':
    vide()
    chateau(); terrain(); village(); siege()
    obs = {}
    for P in pieces:
        if not P.f: continue
        origine = (0, -23.5, 0.0) if P.nom == 'pont' else (0, 0, 0)
        obs[P.nom] = P.objet(origine)
        print('%-14s %6d triangles' % (P.nom, P.tris()))
    print('total', sum(P.tris() for P in pieces))
    import bpy
    for i, (nom, x, y, z, e, a) in enumerate(reperes):
        o = bpy.data.objects.new('I_%s_%d' % (nom, i), None)
        o.location = (x, y, z); o.scale = (e, e, e); o.rotation_euler = (0, 0, a)
        bpy.context.scene.collection.objects.link(o)
    sortie = os.path.join(ICI, '..', 'modeles', 'chateau.glb')
    os.makedirs(os.path.dirname(sortie), exist_ok=True)
    exporte(sortie); allege(sortie)
    print(sortie, os.path.getsize(sortie) // 1024, 'Ko')
