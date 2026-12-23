"""Les modèles de « Mission fusée » : python3 outils/modeles.py [fusee decor station interieur objets astronaute lunaire]
Tout est original et inventé pour le jeu : aucune fusée, station ou combinaison réelle n'est copiée."""
import math
import sys

from atelier import *

BLANC, CORAIL, NUIT, TURQ = hexa('#f4f1e8'), hexa('#e9573f'), hexa('#24345c'), hexa('#1f9a9a')
GRIS, FONCE, OR, ACIER, NOIR = hexa('#8d96a6'), hexa('#353a47'), hexa('#f0b842'), hexa('#c3cad6'), hexa('#15171d')
X, Y, Z = 'X', 'Y', 'Z'


def inv(profil):
    """Le même profil parcouru dans l'autre sens (les couleurs suivent leurs points)."""
    res, c = [], None
    for p in profil:
        if len(p) > 2: c = p[2]
        res.append((p[0], p[1], c))
    return res[::-1]


def tuyere(f, centre, k=1.0, c=FONCE):
    """Une tuyère en cloche, ouverte vers le bas ; centre = le haut de la cloche."""
    pr = [(0, -.13, hexa('#5a2a1a')), (.08, -.15), (.17, -.4), (.27, -.65, NOIR), (.30, -.75), (.33, -.75, c), (.30, -.65), (.20, -.4), (.12, -.15), (.10, 0), (0, 0)]
    f.tour([(r * k, z * k, *col) if col else (r * k, z * k) for r, z, *col in pr], 14, 'metal', T(*centre))


def anneau(f, r, z, c, e=.04, h=.05, n=32, mat='peint', M=I):
    f.tour([(r, z - h, c), (r + e, z - h * .5), (r + e, z + h * .5), (r, z + h)], n, mat, M)


# ---------------------------------------------------------------- la fusée
def fusee():
    neuf()
    # premier étage : le plus gros, cinq moteurs, quatre ailerons
    f = Forme()
    f.tour([(0, .75, FONCE), (1.0, .75), (1.15, 1.25), (1.15, 1.25, NUIT), (1.15, 2.3), (1.15, 2.3, BLANC), (1.15, 4.7), (1.15, 4.7, CORAIL), (1.15, 5.2),
            (1.15, 5.2, BLANC), (1.15, 5.9), (1.15, 5.9, FONCE), (1.13, 6.2), (1.05, 6.2), (1.05, 5.4), (0, 5.4)], 36)
    for z in (1.25, 2.3, 3.5, 4.7, 5.2, 5.9): anneau(f, 1.15, z, ACIER if z > 1.3 else FONCE, .035, .04, 36, 'metal')
    tuyere(f, (0, 0, .78))
    for k in range(4):
        a = math.radians(45 + 90 * k)
        tuyere(f, (.62 * math.cos(a), .62 * math.sin(a), .78))
        M = R(Z, 45 + 90 * k) @ R(X, 90)
        f.prisme([(1.1, .22), (2.25, .12), (2.4, .55), (1.62, 2.5), (1.1, 3.0)], -.06, .06, CORAIL, M)
        f.prisme([(2.2, .1), (2.46, .1), (2.46, .62), (2.2, .62)], -.09, .09, NUIT, M)
        f.boite((1.19, 0, 3.9), (.1, .16, 3.0), GRIS, R(Z, 90 * k))
        for j in range(3): f.boite((1.17, 0, 3.6 + j * .22), (.03, .5 - j * .12, .09), NUIT, R(Z, 22 + 90 * k))   # trois chevrons
    f.objet('etage1')

    # deux fusées d'appoint (pour les 7 ans)
    for nom, sx in (('appoint_g', -1), ('appoint_d', 1)):
        f = Forme()
        M = T(sx * 1.62, 0, 0)
        f.tour([(0, .6, FONCE), (.34, .6), (.42, .95), (.42, .95, BLANC), (.42, 1.6), (.42, 1.6, TURQ), (.42, 1.9), (.42, 1.9, BLANC), (.42, 3.9), (.42, 3.9, CORAIL),
                (.34, 4.4), (.2, 4.8), (.07, 5.0), (0, 5.02)], 20, M=M)
        tuyere(f, (sx * 1.62, 0, .62), .85)
        for z in (1.5, 3.6): f.boite((sx * 1.19, 0, z), (.16, .2, .12), FONCE)
        f.objet(nom)

    # deuxième étage : plus petit, un seul moteur caché dans la jupe du premier
    f = Forme()
    f.tour([(0, 6.2, FONCE), (1.13, 6.2), (1.15, 6.32), (1.15, 6.32, BLANC), (1.15, 7.15), (1.15, 7.15, TURQ), (1.15, 7.6), (1.15, 7.6, BLANC), (1.15, 8.45),
            (.95, 9.1), (.95, 9.1, FONCE), (.95, 9.2), (.88, 9.2), (.88, 8.75), (0, 8.75)], 36)
    for z in (6.32, 7.15, 7.6, 8.45): anneau(f, 1.15, z, ACIER, .03, .035, 36, 'metal')
    tuyere(f, (0, 0, 6.22), 1.0)
    for k in range(4): f.boite((1.18, 0, 7.4), (.08, .14, 1.7), GRIS, R(Z, 45 + 90 * k))
    for k in range(8): f.boite((1.165, 0, 8.0), (.02, .22, .22), NUIT if k % 2 else CORAIL, R(Z, 45 * k))
    f.objet('etage2')

    # le vaisseau : la capsule (où s'assoit l'équipage) sur son module de service
    f = Forme()
    f.tour([(0, 9.2, FONCE), (.86, 9.2), (.9, 9.26), (.9, 9.26, ACIER), (.9, 9.5), (.9, 9.5, TURQ), (.9, 9.62), (.9, 9.62, ACIER), (.9, 10.08), (.9, 10.08, FONCE),
            (.94, 10.12), (.94, 10.26), (.94, 10.26, BLANC), (.45, 11.12), (.45, 11.12, ACIER), (.45, 11.26), (.34, 11.3), (.34, 11.22), (0, 11.22, FONCE)], 32)
    tuyere(f, (0, 0, 9.22), .62)
    for k in range(4):
        M = R(Z, 45 + 90 * k)
        f.boule((.72, 0, 10.63), .16, NOIR, 12, 6, (.35, 1, 1.25), 'verre', M @ T(.72, 0, 10.63) @ R(Y, -30) @ T(-.72, 0, -10.63))   # hublots
        f.boite((.92, 0, 9.85), (.06, .16, .16), FONCE, R(Z, 90 * k))        # petits propulseurs
        for dz in (-.09, .09): f.tube((.93, 0, 9.85 + dz), (1.0, 0, 9.85 + dz * 1.6), .03, ACIER, 6, .045, 'metal', R(Z, 90 * k))
        f.boite((.905, 0, 9.85), (.02, .5, .34), BLANC, R(Z, 45 + 90 * k))    # radiateurs
    f.tour([(.2, 11.26, GRIS), (.26, 11.3), (.26, 11.42), (.2, 11.46), (.12, 11.46), (.12, 11.36), (0, 11.36, OR)], 16, 'metal')   # l'anneau d'amarrage
    v = f.objet('vaisseau')
    for nom, sy in (('aile_g', 1), ('aile_d', -1)):
        f = Forme()
        f.tube((0, sy * .88, 9.85), (0, sy * 1.15, 9.85), .04, GRIS, 8)
        for i in range(3):
            y = sy * (1.2 + i * .78 + .36)
            f.boite((0, y, 9.85), (.035, .72, .8), hexa('#1b2f6b'), mat='panneau')
            f.boite((0, y, 9.85), (.02, .76, .84), OR, mat='metal')
        f.objet(nom, v, (0, sy * .9, 9.85))

    # la coiffe : deux demi-coquilles pointues qui protègent le vaisseau pendant la traversée de l'air
    for nom, a0 in (('coiffe_d', -90), ('coiffe_g', 90)):
        f = Forme()
        f.tour([(.95, 9.12, FONCE), (.97, 9.2), (.97, 9.2, BLANC), (1.08, 9.5), (1.08, 10.3), (1.08, 10.3, NUIT), (1.08, 10.62), (1.08, 10.62, BLANC), (1.08, 10.95),
                (1.02, 11.5), (.88, 12.0), (.7, 12.4), (.7, 12.4, CORAIL), (.47, 12.8), (.24, 13.12), (.08, 13.3), (0, 13.34)], 18, a0=math.radians(a0), a1=math.radians(a0 + 180), seuil=999)
        f.objet(nom)
    exporte('fusee')


# ---------------------------------------------------------------- le pas de tir
SOL = -1.5

def arbre(f, x, y, k, i):
    f.tube((x, y, SOL), (x, y, SOL + 1.2 * k), .16 * k, hexa('#6b4a30'), 5, bouts=False)
    v = mel(hexa('#3f8f4a'), hexa('#6fb24f'), hasard(i, 3))
    f.boule((x, y, SOL + 2.3 * k), 1.5 * k, mel(v, NOIR, .25), 7, 4, (1, 1, 1.15), c2=v)
    f.boule((x + .7 * k, y + .3 * k, SOL + 1.9 * k), 1.0 * k, mel(v, NOIR, .3), 6, 4, c2=v)


def decor():
    neuf()
    # le sol : herbe, sable autour du pas de tir, plage et mer vers l'est
    f = Forme()
    herbe, herbe2, sable, mer, mer2 = hexa('#6aa856'), hexa('#8cbd60'), hexa('#dccb9c'), hexa('#3f9ccb'), hexa('#1d5fa3')
    NR, NA = 46, 72
    def couleur(x, y):
        r = math.hypot(x, y)
        c = mel(herbe, herbe2, bruit(x, y, .03) * .7 + bruit(x, y, .11, 5) * .3)
        c = mel(c, sable, max(0, 1 - (r - 18) / 26) * (.6 + .4 * bruit(x, y, .2, 2)))
        cote = 150 + 34 * math.sin(y / 70) + 12 * math.sin(y / 23 + 1)
        if x > cote - 26: c = mel(c, sable, (x - cote + 26) / 14)
        if x > cote: c = mel(mel(hexa('#9ad6dd'), mer, (x - cote) / 16), mer2, (x - cote - 16) / 260)
        return c
    ann = []
    for i in range(NR + 1):
        r = 9 + (i / NR) ** 2.2 * 891
        ann.append([f.som((r * math.cos(TAU * j / NA), r * math.sin(TAU * j / NA), SOL), couleur(r * math.cos(TAU * j / NA), r * math.sin(TAU * j / NA))) for j in range(NA)])
    for i in range(NR):
        for j in range(NA): f.face((ann[i][j], ann[i + 1][j], ann[i + 1][(j + 1) % NA], ann[i][(j + 1) % NA]), 'sol')
    # des collines au loin
    for i in range(16):
        a = math.radians(95 + i * 11.5 + hasard(i) * 6)
        d, rr, h = 330 + hasard(i, 1) * 260, 70 + hasard(i, 2) * 80, 18 + hasard(i, 3) * 38
        f.boule((d * math.cos(a), d * math.sin(a), SOL - 2), rr, mel(hexa('#5f9a5a'), hexa('#8fb0b0'), .2 + d / 900), 12, 4, (1, 1.3, h / rr), 'sol', t0=0, c2=mel(hexa('#7fae6a'), hexa('#a9c4c8'), d / 800))
    f.objet('sol')

    # la dalle, la table de lancement, la tour
    f = Forme()
    beton, beton2, jaune, bleu = hexa('#b9b6ad'), hexa('#8f8d88'), hexa('#f0b842'), hexa('#5d6c85')
    f.tour([(0, SOL, beton), (9.4, SOL), (9, SOL + .35), (0, SOL + .35)], 8, 'beton', R(Z, 22.5), plat=True)
    for k in range(16):                                   # le liseré jaune et noir
        f.tour([(7.6, SOL + .36, jaune if k % 2 else FONCE), (8.3, SOL + .36)], 2, 'beton', a0=TAU * k / 16, a1=TAU * (k + 1) / 16)
    f.boite((0, 0, SOL + .36), (17.5, 2.6, .03), hexa('#4a4844'), mat='beton')        # la tranchée des flammes
    f.boite((0, 0, SOL + .37), (9, 1.9, .03), hexa('#2a2826'), mat='beton')
    f.tour([(1.45, -.3, beton2), (2.9, -.3), (2.9, 0), (1.45, 0), (1.45, -.3)], 8, 'beton', R(Z, 22.5), plat=True)
    for k in range(4):
        M = R(Z, 45 + 90 * k)
        f.boite((2.35, 0, (SOL + .35 - .3) / 2), (.55, .55, -SOL - .65), beton2, M, 'beton')
        f.boite((1.38, 0, .16), (.3, .34, .34), jaune, M)                      # les pinces qui retiennent la fusée
        f.boite((1.6, 0, .06), (.5, .22, .12), FONCE, M)
    f.prisme([(-1.3, SOL + .35), (1.3, SOL + .35), (0, -.45)], -1.1, 1.1, hexa('#4d4b48'), R(X, 90), 'beton')    # le déflecteur
    # la tour de service (derrière la fusée, côté +y)
    ty, th, tl = 4.6, 15.4, 1.15
    for sx in (-1, 1):
        for sy in (-1, 1): f.tube((sx * tl, ty + sy * tl, SOL + .3), (sx * tl, ty + sy * tl, th), .1, bleu, 6)
    niv = [SOL + .35 + i * 2.1 for i in range(1, 9)]
    for i, z in enumerate(niv):
        f.boite((0, ty, z), (2 * tl + .5, 2 * tl + .5, .1), jaune if i % 2 == 0 else bleu)
        z0 = z - 2.1
        for k in range(4):
            M = T(0, ty, 0) @ R(Z, 90 * k)
            a, b = (-tl, -tl, z0 + .1), (tl, -tl, z - .1)
            if i % 2: a, b = (tl, -tl, z0 + .1), (-tl, -tl, z - .1)
            f.tube(a, b, .05, bleu, 5, M=M, bouts=False)
            f.boite((0, -tl - .22, z + .5), (2 * tl + .5, .03, .05), jaune, M)   # garde-corps
            for sx in (-1, 1): f.boite((sx * (tl + .2), -tl - .22, z + .27), (.04, .04, .5), jaune, M)
    f.boite((0, ty, (SOL + th) / 2), (.9, .9, th - SOL - .4), hexa('#46526a'))       # la cage d'ascenseur
    f.boite((0, ty, th + .1), (2.9, 2.9, .2), bleu)
    f.tube((0, ty, th), (0, ty, th + 3.6), .06, ACIER, 6, .02, 'metal')              # le paratonnerre
    f.boule((0, ty, th + .45), .2, hexa('#ff5040'), 8, 4, mat='lum')
    for i, z in enumerate((3.6, 7.4)):                                               # deux bras d'alimentation
        f.boite((.3 * (1 if i else -1), 2.55, z), (.3, 1.9, .22), bleu)
        f.tube((.3 * (1 if i else -1), 1.62, z), (.3 * (1 if i else -1), 1.24, z), .07, FONCE, 6)
    f.objet('pas')

    # la passerelle d'accès à la capsule, qui pivote avant le décollage
    f = Forme()
    f.boite((0, 2.25, 10.38), (.8, 2.5, .1), hexa('#f0b842'))
    for sx in (-1, 1):
        f.boite((sx * .4, 2.25, 10.9), (.04, 2.5, .05), bleu)
        for y in (1.1, 1.9, 2.7, 3.4): f.boite((sx * .4, y, 10.65), (.04, .04, .5), bleu)
    f.boite((0, 1.2, 10.85), (1.0, .5, 1.1), BLANC)
    f.boite((0, 1.2, 11.42), (1.06, .56, .08), CORAIL)
    f.objet('passerelle', None, (0, ty - tl, 10.38))

    # autour : réservoirs, château d'eau, projecteurs, hangar d'assemblage, salle de contrôle, arbres
    f = Forme()
    for i, (x, y) in enumerate(((15, 9), (15, 15.5))):
        f.boule((x, y, SOL + 3.4), 2.6, mel(BLANC, GRIS, .35), 18, 9, c2=BLANC)
        f.tour([(2.62, SOL + 3.25, TURQ if i else CORAIL), (2.66, SOL + 3.4), (2.62, SOL + 3.55)], 18, M=T(x, y, 0))
        for k in range(4):
            a = math.radians(45 + 90 * k)
            f.tube((x + 2.1 * math.cos(a), y + 2.1 * math.sin(a), SOL), (x + 1.7 * math.cos(a), y + 1.7 * math.sin(a), SOL + 2.2), .12, GRIS, 6)
        f.tube((x, y, SOL + .2), (x, y, SOL + 1), .25, GRIS, 8)
    f.tube((15, 9, SOL + .25), (15, 2, SOL + .25), .16, ACIER, 8, mat='metal'); f.tube((15, 2, SOL + .25), (8.5, 1.6, SOL + .45), .16, ACIER, 8, mat='metal')
    f.tour([(0, SOL + 9, BLANC), (2.2, SOL + 9), (2.9, SOL + 10), (2.9, SOL + 10, CORAIL), (2.9, SOL + 10.6), (2.9, SOL + 10.6, BLANC), (2.9, SOL + 12.4), (2.3, SOL + 13.2), (0, SOL + 13.5)], 16, M=T(-15, -11, 0))
    for k in range(4):
        a = math.radians(45 + 90 * k)
        f.tube((-15 + 2.6 * math.cos(a), -11 + 2.6 * math.sin(a), SOL), (-15 + 1.9 * math.cos(a), -11 + 1.9 * math.sin(a), SOL + 9.6), .16, GRIS, 6)
    f.tube((-15, -11, SOL), (-15, -11, SOL + 9.2), .3, GRIS, 8)
    for k in range(4):                                                               # quatre mâts de projecteurs
        a = math.radians(45 + 90 * k)
        x, y = 12.5 * math.cos(a), 12.5 * math.sin(a)
        f.tube((x, y, SOL), (x, y, SOL + 13), .14, GRIS, 6, .08)
        M = T(x, y, SOL + 13.2) @ R(Z, 45 + 90 * k)
        f.boite((0, 0, 0), (.3, 2.0, 1.0), FONCE, M)
        for u in (-.6, 0, .6):
            for w in (-.25, .25): f.boite((-.16, u, w), (.04, .46, .36), hexa('#fff6d0'), M, 'lum')
    # la route et le hangar
    f.boite((-66, 0, SOL + .03), (114, 5, .04), hexa('#77756f'), mat='beton')
    for i in range(18): f.boite((-14 - i * 6, 0, SOL + .06), (3, .25, .02), hexa('#e9e4d0'), mat='beton')
    hx, hy = -150, 6
    f.boite((hx, hy, SOL + 21), (44, 52, 42), hexa('#e6e3da'))
    f.boite((hx, hy, SOL + 42.5), (46, 54, 1.4), hexa('#9aa3b2'))
    f.boite((hx + 22.1, hy, SOL + 17), (.4, 14, 34), hexa('#5d6c85'))
    f.boite((hx + 22.15, hy - 18, SOL + 30), (.4, 9, 9), TURQ); f.boite((hx + 22.15, hy + 18, SOL + 30), (.4, 9, 9), CORAIL)
    for i in range(6): f.boite((hx + 22.2, hy, SOL + 3 + i * 5.6), (.4, 14.2, .5), hexa('#44506a'))
    f.boite((hx + 4, hy + 40, SOL + 6), (30, 24, 12), hexa('#d6d2c6')); f.boite((hx + 4, hy + 40, SOL + 12.3), (31, 25, .8), hexa('#9aa3b2'))
    cx, cy = -62, -46                                                                # la salle de contrôle et sa parabole
    f.boite((cx, cy, SOL + 3), (22, 14, 6), hexa('#e6e3da')); f.boite((cx, cy, SOL + 6.3), (23, 15, .7), TURQ)
    for i in range(7): f.boite((cx - 8.5 + i * 2.8, cy + 7.02, SOL + 3.4), (1.9, .1, 1.6), hexa('#2b4a6b'), mat='verre')
    f.tube((cx + 15, cy, SOL), (cx + 15, cy, SOL + 7), .5, GRIS, 8)
    f.tour([(0, 0, BLANC), (1.5, .25), (3, .9), (4.2, 1.9), (4.3, 1.9), (3, .8, GRIS), (1.5, .12), (0, -.15)], 20, M=T(cx + 15, cy, SOL + 8) @ R(Y, 35) @ R(X, -20), seuil=999)
    f.tube((cx + 15, cy, SOL + 8), (cx + 16.8, cy + .9, SOL + 10.3), .08, GRIS, 5)
    n = 0
    for i in range(150):
        a, d = hasard(i, 7) * TAU, 34 + hasard(i, 8) ** 1.4 * 190
        x, y = d * math.cos(a), d * math.sin(a)
        if x > 118 or (abs(y) < 7 and x < 0) or (abs(x - hx) < 34 and abs(y - hy - 10) < 52) or (abs(x - cx) < 20 and abs(y - cy) < 14): continue
        arbre(f, x, y, .9 + hasard(i, 9) * 1.3, i); n += 1
    f.objet('alentours')

    # quelques nuages (des grappes de boules)
    f = Forme()
    for i in range(16):
        a, d, h = hasard(i, 11) * TAU, 90 + hasard(i, 12) * 330, 55 + hasard(i, 13) * 120
        x, y, k = d * math.cos(a), d * math.sin(a), 8 + hasard(i, 14) * 12
        for j in range(5):
            f.boule((x + (j - 2) * k * .85, y + (hasard(i, j, 3) - .5) * k, h + (hasard(i, j, 5) - .3) * k * .3), k * (.75 + hasard(i, j, 7) * .6) * (1 - abs(j - 2) * .18), hexa('#c9d6e6'), 10, 5,
                    (1, 1, .55), 'nuage', c2=hexa('#ffffff'))
    f.objet('nuages')
    exporte('decor')


# ---------------------------------------------------------------- la station
def fenetres(f, x0, x1, r, n, axe_M=I):
    for i in range(n):
        x = x0 + (x1 - x0) * (i + .5) / n
        for a in (35, 145, -90):
            f.boule((0, 0, 0), .17, hexa('#ffe9a8'), 8, 4, (1, 1, .25), 'lum', axe_M @ T(x, 0, 0) @ R(X, a) @ T(0, 0, r - .02))
            f.tour([(.17, 0, FONCE), (.22, 0), (.22, .03), (.17, .03)], 10, 'metal', axe_M @ T(x, 0, 0) @ R(X, a) @ T(0, 0, r))


def module(f, x0, x1, r, c, bande, M=I, bout=True):
    """Un module cylindrique couché le long de x."""
    L = x1 - x0
    A = M @ T(x0, 0, 0) @ R(Y, 90)
    pr = [(r * .55, 0, ACIER), (r * .95, .12), (r, .3), (r, .3, c), (r, L * .3), (r, L * .3, bande), (r, L * .3 + .28), (r, L * .3 + .28, c), (r, L - .3), (r, L - .3, ACIER), (r * .95, L - .12), (r * .55, L)]
    if bout: pr = pr + [(0, L + .1)]
    f.tour(pr, 24, M=A)
    for z in (.3, L * .5, L - .3): anneau(f, r, z, ACIER, .04, .05, 24, 'metal', A)
    for k in range(4): f.boite((L / 2, 0, r + .03), (L * .7, .08, .05), hexa('#f0b842'), M @ T(x0, 0, 0) @ R(X, 45 + 90 * k))    # mains courantes


def station():
    neuf()
    f = Forme()
    clair = hexa('#eef0f2')
    f.boule((0, 0, 0), 1.25, clair, 24, 12, c2=BLANC)                                  # le nœud central
    for a in (0, 90, 180, 270): anneau(f, 1.0, 1.02, ACIER, .06, .08, 20, 'metal', R(X, a) if a % 180 else R(Y, a + 90))
    module(f, 1.1, 5.6, .95, clair, TURQ, bout=False)                                  # module de vie, vers le port d'amarrage (+x)
    fenetres(f, 1.8, 5.0, .95, 4)
    f.tour([(.95 * .55, 0, ACIER), (.62, .25), (.62, .25, FONCE), (.62, .55), (.62, .55, OR), (.5, .6), (.5, .5), (0, .5, FONCE)], 20, 'metal', T(5.6, 0, 0) @ R(Y, 90))     # le port
    for k in range(4): f.boite((6.0, 0, .56), (.3, .1, .12), ACIER, R(X, 45 + 90 * k), 'metal')
    module(f, -6.2, -1.1, 1.05, clair, CORAIL)                                         # le laboratoire (-x)
    fenetres(f, -5.4, -1.9, 1.05, 4)
    module(f, 1.1, 3.9, .8, clair, hexa('#f0b842'), R(Y, -90))                             # un module vers le haut (+z)
    f.tour([(.75, 0, ACIER), (.95, .12), (.95, .12, FONCE), (.62, .55), (.3, .7), (0, .72)], 6, 'verre', T(0, 0, -1.2) @ R(X, 180), plat=True)    # la coupole d'observation, dessous
    f.tour([(.95, .1, ACIER), (1.0, .1), (1.0, .2), (.95, .2)], 6, 'metal', T(0, 0, -1.2) @ R(X, 180), plat=True)
    for k in range(6): f.tube((0, 0, 0), (0, 0, 0), .01, ACIER, 3) if False else f.boite((.5, 0, .44), (.75, .05, .05), ACIER, T(0, 0, -1.2) @ R(X, 180) @ R(Z, 60 * k) @ R(Y, 30), 'metal')
    # la poutre (le long de y) qui porte les panneaux solaires et les radiateurs
    for sy in (-1, 1):
        for i in range(10):
            y = sy * (1.3 + i * .85)
            f.boite((0, y, 0), (.5, .06, .5), GRIS)
            if i < 9:
                for sx, sz in ((-1, -1), (1, -1), (1, 1), (-1, 1)): f.tube((sx * .22, y, sz * .22), (-sx * .22 if (i + (sz > 0)) % 2 else sx * .22, y + sy * .85, sz * .22), .03, ACIER, 4, mat='metal', bouts=False)
        for i in range(2):                                                             # radiateurs blancs en accordéon
            for j in range(5):
                f.boite((-.55 - j * .52, sy * (2.6 + i * 1.5), 0), (.5, 1.1, .03), BLANC, T(-.55 - j * .52, 0, 0) @ R(Y, 14 if j % 2 else -14) @ T(.55 + j * .52, 0, 0))
    # une parabole et une antenne
    f.tube((0, 0, 3.9), (0, 0, 4.9), .05, GRIS, 6)
    f.tour([(0, 0, BLANC), (.35, .06), (.7, .25), (.95, .55), (.98, .55), (.7, .2, GRIS), (.35, 0), (0, -.06)], 18, M=T(0, 0, 5.0) @ R(Y, 35), seuil=999)
    f.tube((-2.5, 0, 1.0), (-2.5, 0, 2.6), .025, ACIER, 4, mat='metal')
    f.boule((-2.5, 0, 2.65), .07, hexa('#ff5040'), 6, 3, mat='lum')
    st = f.objet('station')
    # les ailes solaires : elles tournent autour de la poutre pour faire face au Soleil
    bleu, bleu2 = hexa('#1b2f6b'), hexa('#27408a')
    for nom, sy in (('ailes_g', 1), ('ailes_d', -1)):
        f = Forme()
        for i, y0 in enumerate((sy * 9.6, sy * 12.2)):
            f.tube((0, y0, -5.2), (0, y0, 5.2), .06, GRIS, 6)
            for sz in (-1, 1):
                for j in range(6):
                    for u in (-.5, .5):
                        f.boite((0, y0 + u, sz * (.75 + j * .76 + .36)), (.03, .92, .7), bleu if (j + (u > 0)) % 2 else bleu2, mat='panneau')
                f.boite((0, y0, sz * 2.95), (.02, 2.0, 4.66), OR, mat='metal')
        f.tube((0, sy * 8.6, 0), (0, sy * 12.9, 0), .12, GRIS, 8)
        f.objet(nom, st, (0, sy * 9.0, 0))
    vide('port', (6.2, 0, 0), st)
    exporte('station')


# ---------------------------------------------------------------- l'intérieur de la station
def interieur():
    neuf()
    f = Forme()
    mur, mur2, sol_ = hexa('#e9e6dc'), hexa('#d5dbe3'), hexa('#c9cfd8')
    Rr, L = 2.3, 13.0
    A = R(Y, 90) @ R(Z, 22.5)
    # le tube à huit pans, vu de l'intérieur (les faces regardent vers l'axe) ; il s'ouvre au bout sur une grande baie
    f.tour([(Rr, L, mur), (Rr, 0), (Rr, 0, mur2), (0, -.2)], 8, 'mur', A, plat=True)
    v0 = len(f.v)
    f.peins(lambda p, c: mel(c, sol_, .0) if True else c, v0)
    for i in range(7):                                                                 # les cadres entre les tronçons
        x = .9 + i * 2.0
        f.tour([(Rr - .16, x + .1, hexa('#f0b842') if i % 2 else TURQ), (Rr - .16, x - .1), (Rr + .01, x - .1), (Rr + .01, x + .1), (Rr - .16, x + .1)], 8, 'mur', A, plat=True)
    f.tour([(Rr - .5, L - .02, ACIER), (Rr, L - .02), (Rr, L + .15), (Rr - .5, L + .15), (Rr - .5, L - .02)], 8, 'metal', A, plat=True)    # le cadre de la baie
    for k in range(4): f.boite((L + .05, 0, 0), (.1, .09, 2 * Rr - .6), ACIER, R(X, 45 * k), 'metal')
    f.tour([(.32, L - .03, ACIER), (.42, L - .03), (.42, L + .14), (.32, L + .14)], 12, 'metal', R(Y, 90))
    # des casiers colorés sur les murs, des rampes de lumière au plafond, des mains courantes bleues
    teintes = [hexa(h) for h in ('#f5f2ea', '#bcd6e8', '#f2d79a', '#f0b7a4', '#c9e3c0', '#dfe3ea', '#f5f2ea', '#a9c9c9')]
    d = Rr * math.cos(math.radians(22.5))
    for face in range(8):
        ang = 45 * face
        M = R(X, ang)
        if face == 0:                                                                  # le plafond (+z)
            for i in range(6): f.boite((1.9 + i * 2.0, 0, d - .05), (1.3, .5, .06), hexa('#fffbe6'), M, 'lum')
            continue
        if face == 4:                                                                  # le plancher : dalles et sangles
            for i in range(6): f.boite((1.9 + i * 2.0, 0, d - .04), (1.7, 1.2, .05), hexa('#aab4c2'), M, 'mur')
            continue
        for i in range(6):
            x = 1.9 + i * 2.0
            h = hasard(face, i)
            if face in (2, 6) and i in (1, 4): continue                                # place pour le sac de couchage et la table
            if face in (1, 7, 3, 5):
                f.boite((x, 0, d - .09), (1.6, 1.45, .16), teintes[int(h * 7.99)], M, 'mur')
                for k in range(2 + int(hasard(face, i, 2) * 3)):
                    u, w = (hasard(face, i, k + 5) - .5) * 1.1, (hasard(face, i, k + 9) - .5) * .9
                    f.boite((x + u, w, d - .2), (.34, .26, .08), [TURQ, CORAIL, hexa('#f0b842'), NUIT, GRIS][int(hasard(face, i, k + 20) * 4.99)], M, 'mur')
                if hasard(face, i, 30) > .5: f.boite((x - .5, .45, d - .19), (.16, .1, .03), hexa('#7dffb0'), M, 'lum')
            else:
                f.boite((x, 0, d - .07), (1.7, 1.5, .12), teintes[int(h * 7.99)], M, 'mur')
                f.boite((x, 0, d - .15), (1.2, .9, .05), hexa('#f5f2ea'), M, 'mur')
    for a in (22.5, 157.5, -22.5, -157.5, 67.5, 112.5):
        for i in range(3):
            x = 2.9 + i * 4.0
            f.tube((x - 1.1, 0, Rr - .28), (x + 1.1, 0, Rr - .28), .04, hexa('#2f6fd6'), 6, M=R(X, a))
            for u in (-1.1, 1.1): f.tube((x + u, 0, Rr - .28), (x + u, 0, Rr - .12), .03, hexa('#2f6fd6'), 5, M=R(X, a))
    f.objet('tube')
    # le coin repas : une table avec des sachets retenus par des élastiques (mur de droite, -y)
    f = Forme()
    M = R(X, 90)
    f.boite((10.0, 0, d - .5), (1.5, 1.1, .08), hexa('#e8e2d4'), M)
    for u in (-.6, .6): f.tube((10.0 + u, 0, d), (10.0 + u, 0, d - .5), .04, GRIS, 6, M=M)
    for i, c in enumerate((CORAIL, hexa('#f0b842'), TURQ)): f.boite((9.6 + i * .42, .15 - i * .12, d - .58), (.3, .24, .07), c, M)
    f.boite((10.0, 0, d - .56), (1.5, .05, .02), NUIT, M)
    f.objet('table')
    # la serre : des salades qui poussent sous une lampe rose
    f = Forme()
    M = R(X, -135)
    f.boite((6.0, 0, d - .35), (1.3, 1.0, .5), hexa('#dfe3ea'), M)
    f.boite((6.0, 0, d - .62), (1.1, .8, .04), hexa('#ff9ad5'), M, 'lum')
    for i in range(4):
        for j in range(2): f.boule((5.55 + i * .3, -.2 + j * .4, d - .72), .12, hexa('#3f9a4a'), 7, 4, (1, 1, .8), M=M, c2=hexa('#8fd06a'))
    f.objet('serre')
    exporte('interieur')


# ---------------------------------------------------------------- les objets qui flottent
def objets():
    neuf()
    rouge, vert = hexa('#d8362f'), hexa('#4f9e3f')
    f = Forme()                                                                        # la pomme
    f.tour([(0, -.2, hexa('#b3261f')), (.1, -.22), (.22, -.12), (.26, .04, rouge), (.22, .18), (.12, .22), (.03, .16), (0, .15)], 18, seuil=999)
    f.tube((0, 0, .15), (.03, 0, .3), .018, hexa('#5a3a22'), 5)
    f.boule((.11, 0, .29), .09, vert, 8, 4, (1, .45, .25), M=T(.11, 0, .29) @ R(Y, -25) @ T(-.11, 0, -.29))
    f.objet('pomme')
    f = Forme()                                                                        # la gourde souple à paille
    f.boule((0, 0, 0), .2, ACIER, 12, 8, (.95, .42, 1.3), c2=hexa('#e8ecf2'))
    f.boite((0, -.085, -.02), (.24, .012, .2), TURQ)
    f.tube((0, 0, .24), (0, 0, .33), .045, hexa('#2f6fd6'), 8)
    f.tube((0, 0, .33), (.1, 0, .46), .018, BLANC, 6)
    f.objet('gourde')
    f = Forme()                                                                        # le sachet-repas
    f.boule((0, 0, 0), .2, hexa('#f0a23c'), 10, 6, (1.1, .28, 1.35), c2=hexa('#f6c35a'))
    f.boite((0, 0, .27), (.44, .03, .06), ACIER); f.boite((0, 0, -.27), (.44, .03, .06), ACIER)
    f.boite((0, -.058, .02), (.26, .012, .2), BLANC)
    f.boule((0, -.066, .02), .06, vert, 8, 4, (1, .2, 1))
    f.objet('sachet')
    f = Forme()                                                                        # le biscuit (qui fait des miettes)
    f.tour([(0, -.035, hexa('#c98f4e')), (.2, -.035), (.22, 0), (.2, .035, hexa('#dba75e')), (0, .045)], 14, seuil=999)
    for i in range(7): f.boule((.13 * math.cos(i * 2.4) * (.4 + hasard(i) * .6), .13 * math.sin(i * 2.4) * (.4 + hasard(i, 1) * .6), .04), .028, hexa('#4a2c1a'), 6, 3)
    for i in range(5): f.boule((.26 + hasard(i, 2) * .14, (hasard(i, 3) - .5) * .3, (hasard(i, 4) - .5) * .2), .018, hexa('#dba75e'), 4, 2)
    f.objet('biscuit')
    f = Forme()                                                                        # la brosse à dents
    f.boite((0, 0, 0), (.05, .03, .46), TURQ); f.boite((0, 0, .27), (.06, .035, .12), BLANC)
    for i in range(4): f.boite((0, -.04, .23 + i * .028), (.05, .05, .018), hexa('#e8f4ff'))
    f.objet('brosse')
    f = Forme()                                                                        # la clé plate
    f.boite((0, 0, 0), (.07, .03, .42), ACIER, mat='metal')
    f.prisme([(-.1, .2), (.1, .2), (.12, .34), (.06, .36), (.05, .27), (-.05, .27), (-.06, .36), (-.12, .34)], -.02, .02, ACIER, R(X, 90), 'metal')
    f.tour([(.04, -.02, ACIER), (.09, -.02), (.09, .02), (.04, .02), (.04, -.02)], 6, 'metal', T(0, 0, -.25) @ R(X, 90), plat=True)
    f.boite((0, 0, -.05), (.075, .035, .2), CORAIL)
    f.objet('cle')
    f = Forme()                                                                        # la lampe de poche
    f.tube((0, 0, -.2), (0, 0, .1), .06, hexa('#f0b842'), 10)
    f.tour([(.06, .1, FONCE), (.11, .2), (.11, .25), (.09, .25)], 12)
    f.tour([(0, .24, hexa('#fff3b0')), (.09, .24), (0, .26)], 12, 'lum')
    f.boite((.06, 0, 0), (.02, .04, .08), CORAIL)
    f.objet('lampe')
    f = Forme()                                                                        # l'ourson en peluche
    brun, clair = hexa('#b07a4a'), hexa('#e2bd8c')
    f.boule((0, 0, -.08), .17, brun, 12, 7, (1, .85, 1.1))
    f.boule((0, -.1, -.1), .1, clair, 8, 5, (1, .5, 1.1))
    f.boule((0, 0, .2), .15, brun, 12, 7)
    f.boule((0, -.12, .17), .065, clair, 8, 5, (1, .8, .8))
    f.boule((0, -.18, .185), .022, NOIR, 6, 3)
    for sx in (-1, 1):
        f.boule((sx * .11, 0, .33), .055, brun, 8, 4, (1, .5, 1)); f.boule((sx * .11, -.02, .33), .03, clair, 6, 3, (1, .5, 1))
        f.boule((sx * .055, -.13, .24), .02, NOIR, 6, 3)
        f.boule((sx * .2, -.03, 0), .065, brun, 8, 5, (1.5, 1, 1)); f.boule((sx * .11, -.04, -.27), .075, brun, 8, 5, (1, 1.2, 1))
    f.tour([(.1, -.02, CORAIL), (.13, 0), (.1, .02)], 10, M=T(0, 0, .09))
    f.objet('ourson')
    f = Forme()                                                                        # la tablette
    f.boite((0, 0, 0), (.4, .03, .28), FONCE); f.boite((0, -.017, 0), (.35, .004, .23), hexa('#7fd0ff'), mat='lum')
    f.boite((-.08, -.02, .03), (.12, .004, .08), hexa('#ffffff'), mat='lum'); f.boite((.08, -.02, -.04), (.1, .004, .06), hexa('#ffd36a'), mat='lum')
    f.objet('tablette')
    f = Forme()                                                                        # le sac de couchage, accroché au mur
    vertf, vertc = hexa('#2f8f6a'), hexa('#57b98a')
    f.boule((0, 0, 0), .5, vertf, 14, 10, (.72, .34, 1.9), c2=vertc)
    f.boule((0, -.1, .62), .2, NOIR, 10, 5, (1, .3, 1.15))
    for z in (-.5, .1): f.boite((0, -.02, z), (.78, .34, .07), hexa('#f0b842'))
    f.boite((0, .16, 0), (.5, .06, 1.9), GRIS)
    f.boule((0, 0, .98), .22, hexa('#e8ecf2'), 10, 5, (1.2, .5, .7))
    f.objet('couchage')
    exporte('objets')


# ---------------------------------------------------------------- l'astronaute
def astronaute():
    neuf()
    peau, cheveux, sous, sous2 = hexa('#f0c39a'), hexa('#4a3020'), hexa('#2a8f9a'), hexa('#1c6f7a')
    comb, gris = hexa('#f6f4ee'), hexa('#9aa3b2')
    racine = vide('astro')
    torse = vide('torse', (0, 0, .8), racine)
    def piece(f, nom, parent): return f.objet(nom, parent)

    f = Forme()                                                                        # le corps en sous-combinaison
    f.tour([(0, -.03, sous2), (.17, -.02), (.2, .08), (.19, .25, sous), (.22, .42), (.2, .5), (.09, .56), (.075, .62, peau), (0, .62)], 16, M=E(1.12, .8, 1), seuil=999)
    f.boite((0, -.16, .38), (.12, .02, .1), OR)
    piece(f, 'torse__base', torse)
    f = Forme()                                                                        # le torse de la combinaison
    f.tour([(0, -.1, comb), (.2, -.09), (.27, 0), (.27, .04, CORAIL), (.28, .09), (.28, .09, comb), (.3, .3), (.31, .44), (.25, .54), (.2, .57), (.2, .57, gris), (.2, .63), (.15, .63), (.15, .58), (0, .58)],
           18, M=E(1.12, .86, 1), seuil=50)
    f.boite((0, -.27, .32), (.3, .09, .2), gris)
    for i, c in enumerate((hexa('#ff5040'), hexa('#ffd23c'), hexa('#57d27a'))): f.boite((-.09 + i * .09, -.32, .36), (.05, .02, .05), c, mat='lum')
    f.boite((0, -.32, .27), (.22, .02, .05), NUIT)
    piece(f, 'torse__combi', torse)
    f = Forme()                                                                        # le sac à dos : la réserve d'air
    f.boite((0, .31, .32), (.5, .24, .66), comb); f.boite((0, .31, .68), (.4, .2, .1), gris)
    for sx in (-1, 1): f.tube((sx * .2, .45, .05), (sx * .2, .45, .58), .07, gris, 8, mat='metal')
    f.boite((0, .435, .5), (.16, .02, .12), TURQ)
    f.boule((.17, .32, .76), .035, hexa('#7dffb0'), 6, 3, mat='lum')
    f.tube((.2, .2, .55), (.19, 0, .6), .03, gris, 6)
    piece(f, 'torse__sac', torse)

    tete = vide('tete', (0, 0, .6), torse)
    f = Forme()
    c0 = (0, 0, .25)
    f.boule(c0, .235, peau, 20, 12, (1, .95, 1))
    f.boule((0, .03, .29), .245, cheveux, 18, 8, (1.02, 1, 1), t0=5)                    # les cheveux : une calotte
    f.boule((0, -.12, .44), .12, cheveux, 10, 5, (1.6, .6, .5))                         # la frange
    for sx in (-1, 1):
        f.boule((sx * .085, -.205, .27), .034, NOIR, 8, 4, (1, .5, 1.25))
        f.boule((sx * .075, -.222, .285), .01, BLANC, 5, 2)
        f.boule((sx * .135, -.17, .19), .04, hexa('#f29a8a'), 8, 4, (1, .3, .7))
        f.boule((sx * .235, 0, .25), .045, peau, 8, 4, (.5, 1, 1.2))
    pts = []                                                                           # le sourire
    for i in range(9):
        t = math.radians(-56 + i * 14)
        x, z = .1 * math.sin(t), .225 - .06 * math.cos(t)
        pts.append((x, -math.sqrt(.235 ** 2 - x * x - (z - .25) ** 2) * .95 - .006, z))
    for p, q in zip(pts, pts[1:]): f.tube(p, q, .011, hexa('#8a3a2a'), 5)
    piece(f, 'tete__base', tete)
    f = Forme()                                                                        # le casque : une coque ouverte devant
    C = T(0, 0, .26) @ R(X, 90)                                                        # l'axe de la coque sort par le visage (-y)
    pr = []
    for i in range(11):
        t = math.radians(-90 + i * 13.4)                                               # du pôle arrière jusqu'au bord de l'ouverture
        pr.append((.37 * math.cos(t), .37 * math.sin(t), comb))
    r1, z1 = pr[-1][0], pr[-1][1]
    pr += [(r1, z1, CORAIL), (r1 + .03, z1 + .03), (r1 + .01, z1 + .07), (r1 - .03, z1 + .05)]
    f.tour([(0, -.37, comb)] + pr[1:], 22, M=C, seuil=60)
    f.tour([(.2, -.04, gris), (.27, -.04), (.27, .04), (.2, .04)], 18, 'metal', T(0, 0, 0))     # l'anneau du cou
    for sx in (-1, 1): f.boule((sx * .37, 0, .26), .06, gris, 8, 4, (.5, 1, 1))
    f.tube((.33, 0, .5), (.38, 0, .72), .012, ACIER, 4, mat='metal'); f.boule((.38, 0, .73), .025, CORAIL, 6, 3)
    piece(f, 'tete__casque', tete)
    f = Forme()                                                                        # la visière transparente
    pr = [(.355 * math.cos(math.radians(t)), .355 * math.sin(math.radians(t))) for t in range(44, 91, 6)]
    pr[-1] = (0, .355)
    f.tour([(r, z, hexa('#bfe6ff')) for r, z in pr], 22, 'visiere', C, seuil=999)
    piece(f, 'tete__visiere', tete)
    f = Forme()                                                                        # le pare-soleil doré, qu'on rabat
    pr = [(.385 * math.cos(math.radians(t)), .385 * math.sin(math.radians(t))) for t in range(40, 91, 6)]
    pr[-1] = (0, .385)
    f.tour([(r, z, OR) for r, z in pr[2:]], 22, 'or', C, a0=math.radians(-10), a1=math.radians(190), seuil=999)
    f.objet('tete__or', tete, (0, 0, .26))

    for cote, sx in (('g', 1), ('d', -1)):
        bras = vide('bras_' + cote, (sx * .3, 0, .47), torse)
        f = Forme()
        f.tube((0, 0, .02), (0, 0, -.5), .07, sous, 10); f.boule((0, 0, -.55), .075, peau, 10, 6)
        piece(f, 'bras_%s__base' % cote, bras)
        f = Forme()
        f.boule((0, 0, 0), .15, comb, 12, 7)
        f.tour(inv([(0, 0, comb), (.12, 0), (.115, -.2), (.115, -.2, CORAIL), (.125, -.22), (.125, -.28), (.115, -.3), (.115, -.3, comb), (.105, -.46), (0, -.46)]), 14, seuil=40)
        piece(f, 'bras_%s__combi' % cote, bras)
        f = Forme()
        f.tour(inv([(0, -.46, gris), (.13, -.46), (.13, -.4), (0, -.4)]), 14, 'metal')
        f.boule((0, 0, -.56), .105, hexa('#5d6c85'), 12, 7, (.9, 1.05, 1.15))
        f.boule((0, -.09, -.53), .045, hexa('#5d6c85'), 8, 4, (1, 1.4, 1))
        f.tour(inv([(.1, -.5, CORAIL), (.115, -.48), (.1, -.46)]), 12)
        piece(f, 'bras_%s__gant' % cote, bras)

        jambe = vide('jambe_' + cote, (sx * .12, 0, 0), torse)
        f = Forme()
        f.tube((0, 0, .02), (0, 0, -.7), .085, sous, 10, .07)
        f.boule((0, -.06, -.74), .09, hexa('#e8ecf2'), 10, 5, (1, 1.7, .75))
        piece(f, 'jambe_%s__base' % cote, jambe)
        f = Forme()
        f.tour([(0, -.56, comb), (.125, -.56), (.13, -.36), (.13, -.36, CORAIL), (.14, -.34), (.14, -.28), (.13, -.26), (.13, -.26, comb), (.145, 0), (.1, .08), (0, .1)], 14, seuil=40)
        piece(f, 'jambe_%s__combi' % cote, jambe)
        f = Forme()
        f.tour([(0, -.78, gris), (.15, -.78), (.16, -.6), (.15, -.5), (.15, -.5, CORAIL), (.165, -.48), (.15, -.45), (0, -.45)], 14, seuil=40)
        f.boule((0, -.1, -.72), .15, gris, 12, 6, (1, 1.55, .8))
        f.boite((0, -.07, -.82), (.3, .5, .07), FONCE)
        piece(f, 'jambe_%s__botte' % cote, jambe)
    exporte('astronaute')


# ---------------------------------------------------------------- le module lunaire
def lunaire():
    neuf()
    f = Forme()
    cuivre = hexa('#e0913a')
    # la cabine : un œuf blanc à gros hublots ronds
    f.boule((0, 0, 2.55), 1.2, mel(BLANC, GRIS, .25), 28, 14, (1, 1, 1.12), c2=BLANC)
    f.tour([(1.2, -.14, TURQ), (1.23, 0), (1.2, .14)], 28, M=T(0, 0, 2.55))
    def sur_coque(az, el):
        d = Vector((math.cos(math.radians(el)) * math.cos(math.radians(az)), math.cos(math.radians(el)) * math.sin(math.radians(az)), math.sin(math.radians(el))))
        p = Vector((d.x * 1.2, d.y * 1.2, 2.55 + d.z * 1.2 * 1.12))
        nrm = Vector((d.x, d.y, d.z / 1.12)).normalized()
        return vers(p - nrm * .1, p + nrm)
    for az in (-90 - 36, -90 + 36):                                                    # deux gros hublots ronds
        f.tour([(.4, 0, ACIER), (.4, .13), (.32, .16), (.32, .16, NOIR), (.2, .2), (0, .22)], 18, 'verre', sur_coque(az, 24), seuil=20)
    f.tour([(.5, 0, ACIER), (.5, .15), (.42, .18), (.42, .18, CORAIL), (0, .21)], 18, M=sur_coque(-90, -22), seuil=20)     # la porte ronde
    f.boite((0, 0, .24), (.3, .06, .06), ACIER, sur_coque(-90, -22), 'metal')
    f.tour([(.3, 3.8, ACIER), (.42, 3.8), (.42, 4.0), (.3, 4.0)], 16, 'metal'); f.tour([(0, 3.7, FONCE), (.3, 3.7), (.3, 3.95), (0, 3.95)], 16)     # l'anneau d'amarrage, dessus
    # la base cuivrée et ses quatre pieds
    f.tour([(0, 1.0, FONCE), (1.05, 1.0), (1.3, 1.08), (1.3, 1.08, cuivre), (1.36, 1.3), (1.3, 1.56), (1.3, 1.56, OR), (1.05, 1.66), (0, 1.66)], 8, 'feuille', R(Z, 22.5), plat=True)
    tuyere(f, (0, 0, 1.02), 1.15)
    for k in range(4):
        M = R(Z, 45 + 90 * k)
        f.tube((1.25, 0, 1.5), (2.35, 0, .12), .07, ACIER, 8, mat='metal', M=M)
        f.tube((1.2, 0, 1.12), (1.95, 0, .62), .045, GRIS, 6, M=M)
        for s in (-1, 1): f.tube((1.0, s * .55, 1.3), (1.9, 0, .68), .035, GRIS, 5, M=M)
        f.tour([(0, 0, OR), (.36, 0), (.4, .06), (.3, .14), (0, .16)], 14, 'feuille', M @ T(2.35, 0, 0), seuil=999)
        f.boite((1.32, 0, 2.55), (.2, .2, .2), FONCE, R(Z, 90 * k + (0 if k % 2 == 0 else 0)) @ R(Z, 0))
        for s in (-1, 1): f.tube((1.4, 0, 2.55 + s * .08), (1.52, 0, 2.55 + s * .22), .035, ACIER, 6, .05, 'metal', R(Z, 90 * k) if k != 3 else R(Z, 0))
    M = R(Z, -45)                                                                      # l'échelle, le long d'un pied
    for s in (-1, 1): f.tube((1.3, s * .2, 1.62), (2.28, s * .2, .3), .028, ACIER, 5, mat='metal', M=M)
    for i in range(6): f.tube((1.38 + i * .165, -.2, 1.5 - i * .225), (1.38 + i * .165, .2, 1.5 - i * .225), .024, ACIER, 5, mat='metal', M=M)
    # une parabole, une antenne, deux phares
    f.tube((.7, .6, 3.4), (1.0, .9, 3.95), .035, GRIS, 5)
    f.tour([(0, 0, BLANC), (.2, .04), (.4, .16), (.52, .32), (.54, .32), (.4, .13, GRIS), (.2, 0), (0, -.04)], 16, M=T(1.0, .9, 4.0) @ R(Y, 30) @ R(X, -25), seuil=999)
    f.tube((-.6, .5, 3.5), (-.75, .65, 4.6), .018, ACIER, 4, mat='metal'); f.boule((-.75, .65, 4.62), .05, hexa('#ff5040'), 6, 3, mat='lum')
    for sx in (-1, 1): f.boule((sx * .55, -1.02, 1.85), .1, hexa('#fff6d0'), 8, 4, (1, .5, 1), 'lum')
    f.objet('lunaire')
    exporte('lunaire')


if __name__ == '__main__':
    tout = dict(fusee=fusee, decor=decor, station=station, interieur=interieur, objets=objets, astronaute=astronaute, lunaire=lunaire)
    for nom in (sys.argv[1:] or tout):
        tout[nom]()
