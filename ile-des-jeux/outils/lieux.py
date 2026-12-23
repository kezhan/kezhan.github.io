"""Les lieux de l'île, un par jeu.

Chaque fonction reçoit une `Forme` vide, y modélise le lieu autour de
l'origine (sol à z = 0, façade tournée vers -y, c'est-à-dire vers la mer une
fois le lieu posé) et renvoie la liste de ses pièces mobiles :
(nom, forme, position) pour un maillage à part, (nom, None, position) pour un
simple repère (fumée, lampe).
"""
import math
from math import cos, pi, radians, sin

from formes import Forme

CREME, BLANC, PIERRE, BOIS, BOIS_F = '#F7E8C9', '#FFFFFF', '#C9C3B8', '#A9744A', '#7A4A2B'
ROUGE, BLEU, JAUNE, VERT, ORANGE, VIOLET, ROSE = '#E2574C', '#4A90D9', '#F6C85F', '#5DAA5A', '#F28C38', '#8E6BC9', '#F29CB7'
T_ROUGE, T_BLEU, T_BRUN, NOIR, GRIS = '#C8553D', '#3F6FA8', '#8A5A3A', '#2A2D3A', '#8C92A0'


def horloge(f):
    f.boite(PIERRE, 0, 0, 0, 3.6, 3.6, 0.9)
    f.boite(CREME, 0, 0, 0.9, 2.5, 2.5, 6.2)
    f.boite(T_BLEU, 0, 0, 7.1, 3.0, 3.0, 0.35)
    f.boite(CREME, 0, 0, 7.45, 2.2, 2.2, 0.9)
    f.pyramide(T_BLEU, 0, 0, 8.35, 3.0, 3.0, 2.4)
    f.sphere(JAUNE, 0, 0, 10.9, 0.3)
    f.boite(BOIS_F, 0, -1.28, 0.9, 0.9, 0.12, 1.5)
    for k in range(4):                                    # un cadran par face
        a = k * pi / 2
        f.cyl(T_BLEU, 1.3 * sin(a), -1.3 * cos(a), 5.35, 1.02, 0.12, n=16, rx=pi / 2, rz=a)
        f.cyl(BLANC, 1.36 * sin(a), -1.36 * cos(a), 5.35, 0.86, 0.12, n=16, rx=pi / 2, rz=a)
    for k in range(12):                                   # les heures, face avant
        a = k * pi / 6
        f.boite(NOIR, 0.7 * sin(a), -1.44, 5.36 + 0.7 * cos(a), 0.09, 0.05, 0.09)
    f.vitre(0, -1.28, 3.2, 0.6, 0.9)
    f.vitre(0, -1.13, 7.6, 0.9, 0.5)
    h, m = Forme(), Forme()
    h.boite(NOIR, 0, 0, -0.08, 0.14, 0.06, 0.55)
    m.boite(ROUGE, 0, 0, -0.08, 0.1, 0.06, 0.8)
    return [('aiguille_h', h, (0, -1.5, 5.41)), ('aiguille_m', m, (0, -1.56, 5.41))]


def marche(f):
    f.cyl('#E6D3A8', 0, 0, 0, 4.4, 0.12, n=14)
    etals = [(-2.4, 0.6, 0.35, ROUGE), (0, -0.6, 0.0, BLEU), (2.4, 0.6, -0.35, JAUNE)]
    fruits = [ROUGE, ORANGE, VERT, JAUNE, VIOLET]
    for i, (x, y, rz, c) in enumerate(etals):
        f.boite(BOIS, x, y, 0.12, 2.0, 1.2, 0.8, rz=rz)
        for sx in (-0.9, 0.9):
            for sy in (-0.5, 0.5):
                px = x + sx * cos(rz) - sy * sin(rz)
                py = y + sx * sin(rz) + sy * cos(rz)
                f.boite(BLANC, px, py, 0.9, 0.1, 0.1, 1.4)
        for k in range(5):                                # store rayé
            dx = (k - 2) * 0.46
            f.boite(c if k % 2 == 0 else BLANC, x + dx * cos(rz), y + dx * sin(rz), 2.25, 0.46, 1.7, 0.14, rz=rz, rx=0.22)
        for k in range(4):
            dx = (k - 1.5) * 0.42
            f.sphere(fruits[(k + i) % 5], x + dx * cos(rz), y + dx * sin(rz) - 0.2, 1.05, 0.2)
    f.cyl(PIERRE, 0, 2.3, 0.12, 1.0, 0.5, n=10)           # fontaine
    f.cyl('#6EC6E8', 0, 2.3, 0.56, 0.82, 0.08, n=10)
    f.cyl(PIERRE, 0, 2.3, 0.5, 0.16, 0.9, n=6)
    f.sphere('#6EC6E8', 0, 2.3, 1.5, 0.22)
    for x, y, c in ((-1.2, -2.6, ORANGE), (1.5, -2.4, VERT), (3.4, -1.4, ROUGE)):
        f.boite(BOIS, x, y, 0.12, 0.7, 0.7, 0.45)
        f.sphere(c, x, y, 0.7, 0.26)
    return []


def patisserie(f):
    f.maison(ROSE, T_BRUN, 4.4, 3.4, 2.6, 1.5, fen=0)
    f.vitre(1.2, -1.73, 0.8, 1.5, 1.2)
    for k in range(6):                                    # store rayé rose et blanc
        f.boite('#E86A92' if k % 2 else BLANC, 1.2 + (k - 2.5) * 0.32, -2.1, 2.1, 0.32, 0.9, 0.1, rx=-0.3)
    f.boite(BLANC, 0, -2.0, 2.75, 1.0, 0.1, 0.1)
    f.cyl(BLANC, 0, 0.2, 3.3, 1.25, 0.8, n=12, r2=1.0)    # un gros gâteau sur le toit
    f.cyl('#F7C8D8', 0, 0.2, 4.1, 0.95, 0.6, n=12, r2=0.75)
    f.cyl(BLANC, 0, 0.2, 4.7, 0.62, 0.45, n=12, r2=0.45)
    f.sphere(ROUGE, 0, 0.2, 5.4, 0.3)
    for k in range(8):
        a = k * pi / 4
        f.sphere([ROUGE, JAUNE, BLEU, VERT][k % 4], 1.05 * cos(a), 0.2 + 1.05 * sin(a), 4.12, 0.14, sub=0)
    f.boite(T_ROUGE, -1.6, 0.9, 2.9, 0.6, 0.6, 1.6)
    f.boite(BOIS, -1.3, -2.5, 0, 0.9, 0.5, 0.5)           # présentoir à cupcakes
    for k in range(3):
        f.cyl(JAUNE, -1.6 + k * 0.3, -2.5, 0.5, 0.1, 0.14, n=6, r2=0.13)
        f.sphere([ROSE, BLANC, '#9C6B4A'][k], -1.6 + k * 0.3, -2.5, 0.7, 0.14, sub=0)
    return [('fumee_patisserie', None, (-1.6, 0.9, 4.6))]


def gare(f):
    f.boite(PIERRE, 0, 0.6, 0, 8.0, 5.2, 0.3)             # quai
    f.maison(CREME, T_ROUGE, 4.6, 2.6, 2.4, 1.3, y=-0.3, z=0.3)
    f.boite(T_ROUGE, 0, 1.9, 2.7, 7.4, 2.4, 0.16, rx=-0.08)  # marquise côté voie
    for x in (-3.3, -1.1, 1.1, 3.3):
        f.boite(T_BLEU, x, 2.8, 0.3, 0.14, 0.14, 2.35)
    f.cyl(BLANC, 0, -1.7, 3.05, 0.42, 0.1, n=12, rx=pi / 2)
    f.boite(T_BLEU, 0, -1.66, 2.5, 2.4, 0.08, 0.42)
    f.boite(BOIS, -2.6, 1.4, 0.3, 1.2, 0.4, 0.35)         # banc, valises
    f.boite(ROUGE, 2.6, 1.3, 0.3, 0.6, 0.35, 0.45)
    f.boite(JAUNE, 3.1, 1.5, 0.3, 0.4, 0.3, 0.6)
    f.boite(NOIR, -3.6, -1.4, 0.3, 0.12, 0.12, 2.6)       # signal
    f.cyl(ROUGE, -3.6, -1.48, 2.6, 0.3, 0.1, n=8, rx=pi / 2, vitre=True)
    return []


def traineau(f):
    f.maison(BOIS, BLANC, 3.6, 3.0, 2.1, 1.7, x=-1.0, y=0.6)
    f.boite(T_ROUGE, -2.0, 1.0, 2.5, 0.5, 0.5, 1.5)
    f.boite(ROUGE, 2.2, -1.0, 0.35, 1.9, 1.0, 0.55)       # le traîneau
    f.boite(ROUGE, 3.0, -1.0, 0.9, 0.3, 1.0, 0.75)
    f.boite(JAUNE, 2.2, -1.0, 0.9, 1.9, 1.06, 0.08)
    for y in (-1.45, -0.55):
        f.boite(JAUNE, 2.1, y, 0.06, 2.5, 0.1, 0.1)
        f.boite(JAUNE, 0.95, y, 0.14, 0.4, 0.1, 0.1, ry=-0.7)
        for x in (1.6, 2.8):
            f.boite(JAUNE, x, y, 0.1, 0.1, 0.1, 0.3)
    f.sphere('#B4884E', 2.0, -1.0, 1.15, 0.5, ez=0.8)     # la hotte
    for x, y, c, s in ((0.6, -2.3, VERT, 0.6), (1.3, -2.5, BLEU, 0.45), (0.9, -1.9, VIOLET, 0.4)):
        f.boite(c, x, y, 0, s, s, s)
        f.boite(JAUNE, x, y, 0, s + 0.04, 0.12, s + 0.04)
        f.boite(JAUNE, x, y, 0, 0.12, s + 0.04, s + 0.04)
    return [('fumee_traineau', None, (-2.0, 1.0, 4.1))]


def flocons(f):
    f.boite('#BFD9F2', 0, 0, 0, 5.0, 3.4, 2.4)
    for k in range(3):                                    # toit en dents de scie
        x = (k - 1) * 1.66
        f.toit(T_BLEU, x + 0.2, 0, 2.4, 3.6, 1.3, 1.0, rz=pi / 2)
    f.boite(BOIS_F, -1.5, -1.73, 0, 1.2, 0.12, 1.6)
    f.vitre(0.3, -1.73, 0.9, 0.8, 0.8)
    f.vitre(1.6, -1.73, 0.9, 0.8, 0.8)
    f.cyl('#DDE8F5', 2.0, 1.0, 2.4, 0.4, 2.6, n=8, r2=0.3)
    f.boite(T_BLEU, 2.0, 1.0, 4.6, 0.75, 0.75, 0.2)
    for k in range(3):                                    # grand flocon en enseigne
        a = k * pi / 3
        f.boite(BLANC, 0, -1.9, 4.15, 2.3, 0.14, 0.2, ry=a)
        for s in (-1, 1):
            for t in (-0.5, 0.5):
                f.boite(BLANC, s * 0.82 * cos(a), -1.9, 4.25 - s * 0.82 * sin(a) - 0.1, 0.5, 0.14, 0.14, ry=a + t * 1.6 * s)
    f.boite('#BFD9F2', 0, -1.8, 2.4, 0.2, 0.2, 1.2)
    return [('fumee_flocons', None, (2.0, 1.0, 5.0))]


def circuits(f):
    f.boite('#E8E3D6', -0.8, 0.2, 0, 3.8, 3.2, 2.6)
    f.boite(JAUNE, -0.8, 0.2, 2.6, 4.2, 3.6, 0.3)
    f.boite(NOIR, -0.8, 0.2, 2.9, 3.2, 2.6, 0.12)
    f.boite(BOIS_F, -1.9, -1.43, 0, 1.0, 0.12, 1.5)
    f.vitre(-0.2, -1.43, 0.9, 1.3, 0.8)
    for dx, dz, r in ((0.25, 1.5, 0.45), (-0.2, 0.75, -0.5), (0.2, 0.0, 0.45)):   # éclair
        f.boite(JAUNE, -0.8 + dx, -1.6, 3.25 + dz, 0.4, 0.2, 1.0, ry=r)
    for k in range(5):                                    # guirlande d'ampoules
        f.sphere([ROUGE, JAUNE, VERT, BLEU, ORANGE][k], -2.4 + k * 0.8, -1.5, 2.35 - 0.12 * (2 - abs(k - 2)), 0.15, sub=0, vitre=False)
    f.cyl(BLANC, 2.6, 0.6, 0, 0.3, 6.4, n=8, r2=0.16)     # éolienne
    f.boite(BLANC, 2.6, 0.35, 6.3, 0.4, 0.9, 0.4)
    f.boite(GRIS, 1.9, -1.6, 0, 0.9, 0.7, 1.0)            # armoire électrique, piles
    f.cyl(VERT, 1.2, -2.3, 0, 0.25, 0.8, n=8)
    f.cyl(JAUNE, 1.2, -2.3, 0.8, 0.12, 0.14, n=8)
    p = Forme()
    for k in range(3):
        a = k * 2 * pi / 3
        p.boite(BLANC, 1.35 * sin(a), 0, 1.35 * cos(a) - 1.2, 0.34, 0.08, 2.4, ry=a)
    p.sphere(ROUGE, 0, 0, 0, 0.3, sub=1)
    return [('tourne_eolienne', p, (2.6, -0.2, 6.5))]


def codes(f):
    f.cyl(VIOLET, 0, 0, 0, 2.3, 3.4, n=10)
    f.cyl('#6D4FA8', 0, 0, 3.4, 2.6, 0.4, n=10)
    for k in range(10):                                   # créneaux
        a = k * pi / 5
        f.boite('#6D4FA8', 2.35 * cos(a), 2.35 * sin(a), 3.8, 0.7, 0.5, 0.5, rz=a + pi / 2)
    f.cyl(GRIS, 0, -2.25, 1.6, 1.1, 0.3, n=14, rx=pi / 2)   # porte de coffre-fort
    f.cyl('#B8BEC9', 0, -2.42, 1.6, 0.9, 0.12, n=14, rx=pi / 2)
    for k in range(4):
        f.boite(NOIR, 0, -2.52, 1.56, 1.0, 0.08, 0.1, ry=k * pi / 4)
    f.sphere(JAUNE, 0, -2.56, 1.6, 0.18, sub=0)
    f.boite(JAUNE, 1.5, -1.9, 0.3, 0.3, 0.2, 0.36)        # clavier à code
    f.boite(JAUNE, 0, 0, 3.8, 1.0, 0.5, 0.9)              # cadenas
    f.arc(GRIS, 0, 0, 4.7, 0.32, 0, pi, 5, 0.14, 0.16)
    f.boite(NOIR, 0, -0.26, 4.1, 0.16, 0.06, 0.3)
    f.boite(GRIS, 1.4, 0.8, 3.8, 0.1, 0.1, 2.2)           # antenne
    f.sphere(ROUGE, 1.4, 0.8, 6.1, 0.2, sub=0, vitre=True)
    for a in (2.2, 4.0, 5.4):
        f.vitre(2.32 * sin(a), -2.32 * cos(a), 2.3, 0.5, 0.5, rz=a)
    return []


def cubes(f):
    pile = [(0, 0, 0, 1.6, ROUGE, 0.2), (1.7, 0.2, 0, 1.6, BLEU, -0.1), (-1.6, 0.4, 0, 1.4, JAUNE, 0.5),
            (0.8, 0.1, 1.6, 1.5, VERT, 0.4), (-0.7, 0.3, 1.5, 1.3, ORANGE, -0.3), (0.1, 0.2, 3.05, 1.2, VIOLET, 0.75),
            (2.6, -1.6, 0, 1.0, ROSE, 0.9), (-2.4, -1.4, 0, 0.9, '#39C0BA', 0.2)]
    for x, y, z, s, c, rz in pile:
        f.boite(c, x, y, z, s, s, s, rz=rz)
    for x, y, z, s, t in ((0, -0.86, 0.35, 0.9, '1'), (1.72, -0.66, 0.35, 0.9, '2'), (0.6, -0.72, 1.9, 0.9, '3')):
        f.texte(BLANC, t, x, y, z, s, ep=0.16, rz=(0.2, -0.1, 0.4)[int(t) - 1])
    return []


def pont(f):
    for i in range(11):                                   # tablier en dos d'âne, le long de y
        y = -6.0 + i * 1.2
        z = 1.25 + 1.5 * (1 - (y / 6.6) ** 2)
        pente = math.atan(2 * 1.5 * y / 6.6 ** 2)
        f.boite(BOIS, 0, y, z, 2.2, 1.3, 0.22, rx=-pente)
        for x in (-1.05, 1.05):
            f.boite(ROUGE, x, y, z + 0.2, 0.12, 1.3, 0.12, rx=-pente)
            f.boite(ROUGE, x, y, z + 0.6, 0.1, 1.3, 0.1, rx=-pente)
            f.boite(ROUGE, x, y, z + 0.2, 0.1, 0.1, 0.45)
    for y in (-2.6, 2.6):                                 # deux pylônes et leurs câbles
        for x in (-1.25, 1.25):
            f.boite(T_ROUGE, x, y, -1.2, 0.4, 0.5, 7.0)
            f.pyramide(JAUNE, x, y, 5.8, 0.6, 0.7, 0.5)
        f.boite(T_ROUGE, 0, y, 4.9, 2.9, 0.4, 0.35)
    for x in (-1.25, 1.25):
        for (y1, z1, y2, z2) in ((-2.6, 5.6, -6.2, 1.9), (2.6, 5.6, 6.2, 1.9), (-2.6, 5.6, 0, 3.4), (2.6, 5.6, 0, 3.4)):
            f.tube(GRIS, (x, y1, z1), (x, y2, z2), 0.05, n=4)
    return []


def phare(f):
    f.cyl(PIERRE, 0, 0, 0, 2.0, 0.8, n=12, r2=1.8)
    for k in range(5):                                    # tour rayée rouge et blanc
        r1, r2 = 1.5 - k * 0.14, 1.5 - (k + 1) * 0.14
        f.cyl(ROUGE if k % 2 == 0 else BLANC, 0, 0, 0.8 + k * 1.5, r1, 1.5, n=12, r2=r2)
    f.cyl(NOIR, 0, 0, 8.3, 1.25, 0.2, n=12)
    for k in range(12):
        a = k * pi / 6
        f.boite(NOIR, 1.15 * cos(a), 1.15 * sin(a), 8.5, 0.06, 0.06, 0.5)
    f.cyl('#FFF3B0', 0, 0, 8.5, 0.62, 1.1, n=10, vitre=True)   # la lanterne
    f.cyl(ROUGE, 0, 0, 9.6, 0.95, 0.9, n=12, r2=0.0)
    f.sphere(JAUNE, 0, 0, 10.6, 0.16, sub=0)
    f.boite(BOIS_F, 0, -1.46, 0.8, 0.7, 0.14, 1.2)
    f.vitre(0, -1.22, 4.4, 0.4, 0.6)
    f.maison(BLANC, T_ROUGE, 2.2, 2.0, 1.5, 0.9, x=2.6, y=0.6, fen=1)
    return [('phare_lampe', None, (0, 0, 9.05))]


def musee(f):
    for k in range(3):                                    # marches
        f.boite(PIERRE, 0, -0.3 * k + 0.3, 0.2 * k, 6.0 - 0.3 * k, 4.6 - 0.6 * k + 0.6, 0.2)
    f.boite(CREME, 0, 0.7, 0.6, 5.0, 3.0, 2.8)
    for k in range(6):                                    # colonnes
        x = -2.3 + k * 0.92
        f.cyl(BLANC, x, -1.3, 0.6, 0.2, 2.8, n=8)
        f.boite(BLANC, x, -1.3, 3.3, 0.5, 0.5, 0.12)
    f.boite(BLANC, 0, 0.3, 3.4, 5.6, 4.0, 0.35)
    f.toit('#D9CBB0', 0, 0.3, 3.75, 4.0, 5.6, 1.3, rz=pi / 2)
    f.cyl(JAUNE, 0, -1.72, 4.25, 0.35, 0.1, n=10, rx=pi / 2)
    f.boite(BOIS_F, 0, -0.83, 0.6, 1.1, 0.1, 1.9)
    for x, c in ((-1.45, ROUGE), (1.45, BLEU)):           # bannières (les cartes)
        f.boite(c, x, -0.86, 1.2, 0.7, 0.08, 1.7)
        f.boite(JAUNE, x, -0.9, 2.1, 0.34, 0.06, 0.34, ry=pi / 4)
    f.sphere('#5E8FD0', -3.4, -2.0, 1.1, 0.55)            # un globe et une fusée devant
    f.cyl(BOIS_F, -3.4, -2.0, 0, 0.3, 0.6, n=8, r2=0.12)
    f.cyl(BLANC, 3.4, -2.0, 0.3, 0.3, 1.2, n=8)
    f.cyl(ROUGE, 3.4, -2.0, 1.5, 0.3, 0.6, n=8, r2=0.0)
    for a in range(3):
        f.boite(ROUGE, 3.4 + 0.33 * cos(a * 2.1), -2.0 + 0.33 * sin(a * 2.1), 0, 0.14, 0.14, 0.6)
    return []


def dinos(f):
    v, v2 = '#6CBF5A', '#4E9F4A'
    f.sphere(v, 0, 0, 2.3, 1.3, ex=1.75, ey=1.0, ez=1.0)   # corps
    for x in (-1.2, 1.2):
        for y in (-0.6, 0.6):
            f.cyl(v2, x, y, 0, 0.42, 1.9, n=7, r2=0.36)
            f.cyl(BLANC, x, y, 0, 0.45, 0.14, n=7)
    cou = [(1.8, 0, 2.7), (2.5, 0, 3.8), (3.0, 0, 5.0), (3.3, 0, 6.0)]
    for i in range(3):
        f.tube(v, cou[i], cou[i + 1], 0.62 - i * 0.12, 0.5 - i * 0.12, n=7)
    f.sphere(v, 3.75, 0, 6.2, 0.58, ex=1.5, ey=0.9, ez=0.8)   # tête
    for y in (-0.36, 0.36):
        f.sphere(BLANC, 3.9, y, 6.42, 0.15, sub=0)
        f.sphere(NOIR, 4.0, y * 1.12, 6.45, 0.08, sub=0)
    queue = [(-1.9, 0, 2.4), (-3.2, 0, 1.9), (-4.4, 0, 1.2), (-5.4, 0, 0.9)]
    for i in range(3):
        f.tube(v, queue[i], queue[i + 1], 0.7 - i * 0.2, 0.5 - i * 0.2, n=7)
    for i in range(7):                                    # plaques sur le dos
        x = -1.6 + i * 0.55
        f.cyl(ORANGE, x, 0, 3.15 + 0.2 * sin(i * 0.52), 0.24, 0.5, n=4, r2=0.0)
    f.sphere('#FFF6DC', 1.8, -2.4, 0.5, 0.55, ez=1.3)     # un œuf, des os dans le sable
    f.tube(BLANC, (-2.0, -2.6, 0.12), (-0.8, -2.2, 0.12), 0.1, n=5)
    f.sphere(BLANC, -2.0, -2.6, 0.12, 0.17, sub=0)
    f.sphere(BLANC, -0.8, -2.2, 0.12, 0.17, sub=0)
    f.boite(BOIS, 3.2, -2.6, 0, 0.1, 0.1, 1.2)            # panneau de fouilles
    f.boite(JAUNE, 3.2, -2.66, 0.75, 0.9, 0.08, 0.5)
    return []


def corps(f):
    f.boite(BLANC, 0, 0, 0, 4.4, 3.2, 2.7)
    f.boite('#7FD1C7', 0, 0, 2.7, 4.8, 3.6, 0.3)
    f.boite(BLANC, 0, 0, 3.0, 2.2, 2.0, 1.0)
    f.boite('#7FD1C7', 0, 0, 4.0, 2.5, 2.3, 0.2)
    f.boite('#7FD1C7', 0, -1.63, 0, 1.2, 0.12, 1.7)
    f.vitre(-1.45, -1.63, 0.9, 0.8, 0.9)
    f.vitre(1.45, -1.63, 0.9, 0.8, 0.9)
    f.boite(ROUGE, 0, -1.06, 3.2, 0.9, 0.14, 0.3)         # croix
    f.boite(ROUGE, 0, -1.06, 2.9, 0.3, 0.14, 0.9)
    for s in (-1, 1):                                     # un grand cœur sur le toit
        f.sphere(ROUGE, s * 0.42, 0, 5.5, 0.56, ey=0.6)
    f.cyl(ROUGE, 0, 0, 4.25, 0.0, 1.15, n=8, r2=0.86, ey=0.42)
    f.cyl(BLANC, 2.8, -1.6, 0, 0.12, 2.0, n=6)            # toise et bonhomme squelette
    f.sphere(BLANC, 2.8, -1.6, 2.2, 0.3, sub=1)
    f.boite(BLANC, 2.8, -1.6, 1.3, 1.0, 0.1, 0.1)
    return []


def couleurs(f):
    f.maison(BLANC, '#39C0BA', 3.6, 2.8, 2.2, 1.2, y=0.2)
    arc_en_ciel = [ROUGE, ORANGE, JAUNE, VERT, BLEU, VIOLET]
    for i, c in enumerate(arc_en_ciel):                   # un arc-en-ciel derrière la maison
        f.arc(c, 0, 2.2, -0.4, 5.2 - i * 0.36, 0.0, pi, 16, 0.36, 0.6)
    for k, c in enumerate([ROUGE, JAUNE, BLEU]):          # pots de peinture
        x = -1.4 + k * 1.4
        f.cyl(GRIS, x, -2.2, 0, 0.42, 0.7, n=10)
        f.cyl(c, x, -2.2, 0.7, 0.38, 0.06, n=10)
        f.sphere(c, x + 0.5, -2.6, 0.06, 0.3, ez=0.2)
    f.boite(BOIS, 2.6, -1.6, 0, 0.1, 0.1, 1.9, ry=0.12)    # chevalet
    f.boite(BOIS, 3.0, -1.6, 0, 0.1, 0.1, 1.9, ry=-0.12)
    f.boite(BLANC, 2.8, -1.7, 0.7, 1.0, 0.08, 1.1)
    f.sphere(ROUGE, 2.65, -1.76, 1.4, 0.2, ey=0.2)
    f.sphere(BLEU, 3.0, -1.76, 1.1, 0.2, ey=0.2)
    return []


def foret(f):
    f.cyl(BOIS_F, 0, 0.4, 0, 0.75, 4.2, n=8, r2=0.55)     # un grand arbre et sa cabane
    f.cyl(BOIS, 0, 0.4, 3.2, 2.3, 0.2, n=8)
    f.boite(BOIS, 0, 0.4, 3.4, 2.4, 2.2, 1.6)
    f.toit(T_ROUGE, 0, 0.4, 5.0, 3.0, 2.8, 1.1)
    f.vitre(0.5, -0.73, 3.9, 0.6, 0.6)
    f.boite(BOIS_F, -0.6, -0.73, 3.4, 0.6, 0.1, 1.1)
    for c, x, y, z, r in ((VERT, -1.9, 1.4, 5.6, 1.9), ('#4E9F4A', 1.9, 1.6, 5.9, 1.8), ('#6CBF5A', 0.2, 2.0, 7.0, 2.0)):
        f.sphere(c, x, y, z, r)
    for k in range(6):                                    # échelle
        f.boite(BOIS, -0.6, -1.5 + 0.03 * k, 0.4 + k * 0.5, 0.7, 0.08, 0.1)
    for x in (-0.95, -0.25):
        f.boite(BOIS_F, x, -1.42, 0, 0.08, 0.08, 3.3, rx=0.06)
    for x, y, s in ((2.4, -1.6, 1.0), (3.1, -0.6, 0.6), (-2.6, -1.8, 0.75)):   # champignons
        f.cyl(BLANC, x, y, 0, 0.28 * s, 0.9 * s, n=7)
        f.sphere(ROUGE, x, y, 0.95 * s, 0.8 * s, ez=0.55)
        for a in range(4):
            f.sphere(BLANC, x + 0.45 * s * cos(a * 1.7), y + 0.45 * s * sin(a * 1.7), 1.2 * s, 0.13 * s, sub=0)
    f.cyl(BOIS, -2.6, 0.2, 0, 0.5, 0.5, n=8)              # souche
    return [('fumee_foret', None, (0.9, 0.9, 6.3))]


def observatoire(f):
    f.cyl(PIERRE, 0, 0, 0, 2.7, 0.4, n=12)
    f.cyl(BLANC, 0, 0, 0.4, 2.2, 2.2, n=12)
    f.cyl(T_BLEU, 0, 0, 2.6, 2.35, 0.25, n=12)
    f.sphere('#DDE6F2', 0, 0, 2.8, 2.15, sub=2, ez=0.95)  # coupole
    f.boite(T_BLEU, 0, -1.0, 3.7, 0.7, 2.0, 1.2, rx=-0.75)   # fente
    f.tube(NOIR, (0, -0.9, 3.6), (0, -2.6, 5.0), 0.32, 0.4, n=8)   # lunette
    f.tube(JAUNE, (0, -2.5, 4.92), (0, -2.75, 5.12), 0.44, 0.44, n=8)
    f.boite(BOIS_F, 0, -2.2, 0.4, 0.8, 0.12, 1.3)
    f.vitre(1.56, -1.56, 1.3, 0.5, 0.6, rz=pi / 4)
    f.vitre(-1.56, -1.56, 1.3, 0.5, 0.6, rz=-pi / 4)
    p = Forme()                                           # petites planètes qui tournent
    p.sphere(JAUNE, 0, 0, 0, 0.55)
    for a, r, c, s in ((0.0, 1.6, BLEU, 0.3), (2.2, 2.3, ROUGE, 0.26), (4.1, 3.1, ORANGE, 0.42)):
        p.sphere(c, r * cos(a), r * sin(a), 0, s)
    p.cyl(JAUNE, 3.1 * cos(4.1), 3.1 * sin(4.1), -0.03, 0.66, 0.06, n=10)   # l'anneau
    return [('tourne_planetes', p, (0, 0, 7.2))]


def ecole(f):
    f.boite(CREME, 0, 0.4, 0, 4.6, 3.0, 3.0)
    f.toit(VIOLET, 0, 0.4, 3.0, 5.0, 3.6, 1.5)
    for x in (-2.7, 2.7):                                 # deux tours rondes
        f.cyl(CREME, x, -0.6, 0, 1.0, 4.4, n=10)
        f.cyl(VIOLET, x, -0.6, 4.4, 1.3, 1.9, n=10, r2=0.0)
        f.boite(GRIS, x, -0.6, 6.2, 0.06, 0.06, 0.9)
        f.boite(JAUNE if x < 0 else ROUGE, x + 0.3, -0.6, 6.7, 0.6, 0.05, 0.36)
        f.vitre(x, -1.6, 2.6, 0.45, 0.7)
    f.boite(BOIS_F, 0, -1.13, 0, 1.3, 0.12, 1.7)
    f.cyl(BOIS_F, 0, -1.07, 1.05, 0.65, 0.12, n=12, rx=pi / 2)
    f.vitre(-1.3, -1.13, 1.2, 0.6, 0.8)
    f.vitre(1.3, -1.13, 1.2, 0.6, 0.8)
    f.boite(CREME, 0, 0.2, 4.2, 1.0, 1.0, 1.2)            # clocheton
    f.pyramide(VIOLET, 0, 0.2, 5.4, 1.3, 1.3, 0.9)
    f.sphere(JAUNE, 0, 0.2, 5.0, 0.26, sub=0)
    f.boite(BOIS, -1.6, -2.6, 0, 0.9, 0.5, 0.5)           # un livre ouvert géant
    f.boite(BLANC, 1.2, -2.5, 0.1, 0.8, 1.0, 0.1, ry=0.25)
    f.boite(BLANC, 2.0, -2.5, 0.1, 0.8, 1.0, 0.1, ry=-0.25)
    f.boite(ROUGE, 1.6, -2.5, 0, 1.7, 1.1, 0.08)
    return []


def poste(f):
    f.maison(JAUNE, T_BLEU, 4.2, 3.0, 2.5, 1.3, y=0.5)
    f.boite(BLANC, 0, -1.2, 2.75, 1.5, 0.12, 0.95)        # une enveloppe en enseigne
    f.boite(ROUGE, -0.36, -1.28, 3.16, 0.9, 0.06, 0.07, ry=0.62)
    f.boite(ROUGE, 0.36, -1.28, 3.16, 0.9, 0.06, 0.07, ry=-0.62)
    for i, (t, c) in enumerate((('A', ROUGE), ('B', BLEU), ('C', VERT))):   # grandes lettres
        f.texte(c, t, -1.5 + i * 1.5, 0.5, 3.9 + (0.25 if i == 1 else 0), 1.7, ep=0.45)
    f.cyl(JAUNE, 2.9, -1.6, 0, 0.4, 1.2, n=10)            # boîte aux lettres
    f.sphere(JAUNE, 2.9, -1.6, 1.2, 0.4, ez=0.6)
    f.boite(NOIR, 2.9, -2.0, 0.85, 0.4, 0.06, 0.08)
    f.boite(BOIS, -2.9, -1.8, 0, 0.8, 0.6, 0.6)           # colis
    f.boite(BOIS, -2.7, -1.7, 0.6, 0.5, 0.4, 0.4)
    return []


def port(f):
    f.maison(BLANC, T_BLEU, 3.0, 2.6, 2.2, 1.2, x=-2.2, y=1.6)
    for i in range(9):                                    # la jetée avance dans la mer
        y = -0.5 - i * 1.1
        f.boite(BOIS, 1.2, y, 0.2, 2.0, 1.0, 0.16)
        if i % 2 == 0:
            for x in (0.3, 2.1):
                f.cyl(BOIS_F, x, y, -3.0, 0.14, 3.6, n=6)
    drapeaux = [ROUGE, JAUNE, VERT, BLEU, VIOLET]         # une langue, un drapeau
    for i, c in enumerate(drapeaux):
        y = -0.6 - i * 2.0
        f.boite(GRIS, 2.15, y, 0.3, 0.07, 0.07, 2.3)
        f.boite(c, 2.5, y, 2.0, 0.7, 0.05, 0.5)
    f.boite(ROUGE, -0.7, -7.6, -0.5, 1.2, 3.0, 0.8)       # la barque amarrée
    f.boite(BLANC, -0.7, -7.6, 0.3, 1.3, 3.1, 0.14)
    f.cyl(ROUGE, -0.7, -9.1, -0.5, 0.86, 0.8, n=3, rz=-pi / 2, ey=1.0)
    f.boite(BOIS_F, -0.7, -7.4, 0.3, 0.1, 0.1, 3.4)
    f.boite(BLANC, -0.7, -8.2, 1.1, 0.06, 1.5, 2.4, rx=0.0)
    f.pyramide(BLANC, -0.7, -8.3, 1.0, 0.08, 1.6, 2.6)
    for x, y, c in ((0.6, 0.9, ORANGE), (1.5, 1.2, BOIS), (0.9, 1.9, BLEU)):   # caisses, bouée
        f.boite(c, x, y, 0, 0.7, 0.7, 0.6)
    f.cyl(ROUGE, -3.6, -0.4, 0.3, 0.5, 0.2, n=10, rx=pi / 2)
    f.cyl(BLANC, -3.6, -0.44, 0.3, 0.26, 0.24, n=10, rx=pi / 2)
    return []


def kiosque(f):
    f.cyl(PIERRE, 0, 0, 0, 3.0, 0.5, n=8)
    f.cyl('#E9D8A6', 0, 0, 0.5, 2.7, 0.14, n=8)
    for k in range(8):
        a = k * pi / 4 + pi / 8
        f.cyl(BLANC, 2.4 * cos(a), 2.4 * sin(a), 0.6, 0.1, 2.7, n=6)
        b = k * pi / 4
        if k != 6:                                        # garde-corps, ouvert devant
            f.boite(ROUGE, 2.25 * cos(b), 2.25 * sin(b), 1.25, 1.8, 0.08, 0.12, rz=b + pi / 2)
    f.cyl(ROUGE, 0, 0, 3.3, 3.2, 1.5, n=8, r2=0.3)
    f.cyl(BLANC, 0, 0, 3.3, 3.25, 0.16, n=8)
    f.cyl(JAUNE, 0, 0, 4.8, 0.3, 0.5, n=8, r2=0.1)
    f.sphere(NOIR, -0.2, 0, 5.55, 0.3, ez=0.75)           # une note de musique en haut
    f.boite(NOIR, 0.06, 0, 5.55, 0.08, 0.08, 1.3)
    f.boite(NOIR, 0.3, 0, 6.55, 0.5, 0.08, 0.3, ry=0.3)
    f.cyl(ROUGE, -0.9, 0.3, 0.64, 0.5, 0.6, n=10)         # tambour, xylophone
    f.cyl(BLANC, -0.9, 0.3, 1.24, 0.52, 0.06, n=10)
    for k, c in enumerate([ROUGE, ORANGE, JAUNE, VERT, BLEU]):
        f.boite(c, 0.5 + k * 0.28, -0.2, 1.0, 0.22, 1.1 - k * 0.12, 0.08)
    f.boite(BOIS, 1.06, -0.2, 0.64, 1.5, 0.5, 0.36)
    return []


def piano(f):
    f.cyl('#B5506A', 0, 0, 0, 3.6, 0.5, n=14)             # scène ronde
    f.cyl('#E9D8A6', 0, 0, 0.5, 3.3, 0.1, n=14)
    f.boite(NOIR, 0, 0.2, 1.4, 3.2, 1.6, 0.7)             # caisse du piano à queue
    f.cyl(NOIR, 0.5, 1.3, 1.4, 1.1, 0.7, n=10, ex=1.0, ey=1.5)
    for x, y in ((-1.4, -0.4), (1.4, -0.4), (0.5, 2.3)):
        f.cyl(NOIR, x, y, 0.6, 0.1, 0.8, n=6)
    f.boite(NOIR, 0.4, 1.0, 2.5, 2.6, 2.6, 0.1, ry=-0.6)   # couvercle levé
    f.boite(BOIS, -0.6, 1.2, 2.1, 0.06, 0.06, 0.9)
    f.boite(NOIR, 0, -0.9, 1.4, 3.2, 0.7, 0.3)
    for k in range(14):                                   # touches
        f.boite(BLANC, -1.43 + k * 0.22, -0.95, 1.7, 0.19, 0.6, 0.08)
        if k % 7 not in (2, 6) and k < 13:
            f.boite(NOIR, -1.32 + k * 0.22, -0.8, 1.78, 0.12, 0.34, 0.08)
    f.cyl('#B5506A', 0, -2.0, 0.6, 0.45, 0.14, n=10)      # tabouret
    f.cyl(NOIR, 0, -2.0, 0.0, 0.08, 0.6, n=6)
    for x, z, c in ((-2.4, 3.6, ROUGE), (2.6, 4.2, BLEU), (-1.6, 4.8, JAUNE)):   # notes qui s'envolent
        f.sphere(c, x, 0.2, z, 0.26, ez=0.75)
        f.boite(c, x + 0.22, 0.2, z, 0.07, 0.07, 0.9)
        f.boite(c, x + 0.4, 0.2, z + 0.72, 0.36, 0.07, 0.2, ry=0.3)
    return []


def ballon(f):
    f.cyl(BOIS_F, 0, 0, 0, 1.1, 0.3, n=10)                # un globe terrestre
    f.cyl(BOIS_F, 0, 0, 0.3, 0.2, 0.7, n=6)
    f.sphere('#4A90D9', 0, 0, 2.3, 1.5, sub=2)
    for x, y, z, r in ((0.7, -1.0, 2.9, 0.75), (-0.9, -0.7, 2.0, 0.7), (0.3, -1.25, 1.7, 0.5), (-0.2, 1.1, 2.9, 0.8), (1.2, 0.6, 2.0, 0.6)):
        f.sphere(VERT, x * 0.86, y * 0.86, z * 0.94 + 0.14, r, ex=1.0, ey=1.0, ez=0.8)
    f.arc(JAUNE, 0, 0, 2.3, 1.75, -0.4, pi + 0.4, 10, 0.1, 0.14)
    for x, c in ((-2.6, ROUGE), (-3.3, BLEU), (-4.0, JAUNE)):   # fanions
        f.boite(GRIS, x, -1.4, 0, 0.06, 0.06, 1.8)
        f.boite(c, x + 0.3, -1.4, 1.4, 0.55, 0.05, 0.36)
    b = Forme()                                           # la montgolfière, qui flotte
    b.sphere(ROUGE, 0, 0, 3.3, 2.0, sub=2, ez=1.12)
    for k in range(6):
        a = k * pi / 3
        b.tube(JAUNE, (1.72 * cos(a), 1.72 * sin(a), 2.5), (0.45 * cos(a), 0.45 * sin(a), 0.75), 0.03, n=4)
    b.cyl(JAUNE, 0, 0, 3.0, 2.06, 0.5, n=12)
    b.cyl(BLANC, 0, 0, 4.0, 1.85, 0.4, n=12, r2=1.6)
    b.cyl(ROUGE, 0, 0, 1.0, 0.7, 0.5, n=10, r2=1.0)
    b.boite(BOIS, 0, 0, 0, 0.95, 0.95, 0.8)
    b.boite(BOIS_F, 0, 0, 0.7, 1.05, 1.05, 0.12)
    return [('flotte_ballon', b, (2.6, 0.4, 3.6))]


def avent(f):
    f.cyl(BOIS_F, 0, 0.3, 0, 0.5, 1.2, n=8)               # le grand sapin
    for k in range(4):
        f.cyl('#2F8F5B' if k % 2 else '#3BA36A', 0, 0.3, 1.0 + k * 1.5, 2.7 - k * 0.55, 2.2, n=9, r2=0.25)
    f.cyl(BLANC, 0, 0.3, 1.0, 2.75, 0.14, n=9)
    for k in range(5):                                    # étoile
        a = k * 2 * pi / 5
        f.cyl(JAUNE, 0.28 * sin(a), 0.3, 8.0 + 0.28 * cos(a) - 0.3, 0.2, 0.6, n=4, r2=0.0, ry=a, vitre=True)
    boules = [ROUGE, JAUNE, BLEU, ROSE, ORANGE]
    for k in range(14):
        niveau = k % 4
        a = k * 2.4
        r = (2.7 - niveau * 0.55) * (0.62 if k % 2 else 0.82)
        z = 1.25 + niveau * 1.5 + (0.75 if k % 2 else 0.25)
        f.sphere(boules[k % 5], r * cos(a), 0.3 + r * sin(a), z, 0.22, sub=0, vitre=(k % 3 == 0))
    cadeaux = [(-1.9, -1.9, 0.9, ROUGE), (-0.7, -2.5, 0.7, BLEU), (0.7, -2.4, 1.0, VIOLET), (1.9, -1.8, 0.75, ORANGE), (2.7, -0.6, 0.6, VERT)]
    for i, (x, y, s, c) in enumerate(cadeaux):            # des cadeaux numérotés au pied
        f.boite(c, x, y, 0, s, s, s, rz=0.2 * i)
        f.boite(JAUNE, x, y, 0, s + 0.05, 0.14, s + 0.05, rz=0.2 * i)
        f.boite(JAUNE, x, y, 0, 0.14, s + 0.05, s + 0.05, rz=0.2 * i)
    f.texte(BLANC, '24', 0.7, -2.95, 0.2, 0.7, ep=0.1)
    return []


def moulin(f):
    f.cyl(CREME, 0, 0, 0, 1.9, 4.6, n=10, r2=1.3)
    f.cyl(T_ROUGE, 0, 0, 4.6, 1.6, 1.6, n=10, r2=0.0)
    f.boite(BOIS_F, 0, -1.84, 0, 0.8, 0.14, 1.4)
    f.vitre(0, -1.55, 2.6, 0.5, 0.6)
    f.cyl(BOIS_F, 0, -1.5, 4.2, 0.16, 0.6, n=6, rx=pi / 2)
    for x, y in ((2.4, -1.0), (2.9, -0.2), (2.5, -0.5)):   # sacs de farine
        f.sphere('#EDE3CC', x, y, 0.35, 0.4, ez=1.0)
    p = Forme()
    for k in range(4):
        a = k * pi / 2
        p.boite(BOIS_F, 1.7 * sin(a), 0, 1.7 * cos(a) - 1.7, 0.12, 0.1, 3.4, ry=a)
        p.boite(BLANC, 2.1 * sin(a) + 0.4 * cos(a), 0.04, 2.1 * cos(a) - 0.4 * sin(a) - 1.2, 0.8, 0.05, 2.4, ry=a)
    return [('tourne_moulin', p, (0, -1.9, 4.2))]


def _roue(c, dents, ep=0.3):
    """Roue dentée à part, axe le long de y : le rayon suit le nombre de dents, pour que deux roues s'engrènent."""
    r = 0.105 * dents
    g = Forme()
    g.cyl(c, 0, 0, -ep / 2, r, ep, n=16, rx=pi / 2)
    for k in range(dents):
        a = k * 2 * pi / dents
        g.boite(c, (r + 0.1) * sin(a), 0, (r + 0.1) * cos(a) - 0.16, 0.3, ep, 0.32, ry=a)
    g.cyl(NOIR, 0, -0.06, -ep / 2, r * 0.28, ep, n=8, rx=pi / 2)
    for k in range(4):                                    # quatre trous peints, pour voir la roue tourner
        a = k * pi / 2 + 0.4
        g.cyl(BOIS_F, 0.58 * r * sin(a), -0.03, 0.58 * r * cos(a) - ep / 2, r * 0.17, ep, n=6, rx=pi / 2)
    return g


def engrenages(f):
    f.boite('#C9744F', 0, 0, 0, 5.6, 3.4, 4.3)            # l'atelier en briques
    f.boite(GRIS, 0, 0, 4.3, 6.0, 3.8, 0.3)
    for x in (-2.0, 0.0, 2.0):                            # lanterneaux
        f.toit('#5B6577', x, 0, 4.6, 3.0, 1.5, 0.8, rz=pi / 2)
    f.boite(BOIS_F, -2.0, -1.73, 0, 1.1, 0.12, 1.7)
    f.vitre(2.05, -1.73, 0.6, 0.8, 0.8)
    f.cyl('#8F4A35', 2.1, 0.9, 4.6, 0.42, 2.6, n=8, r2=0.32)
    f.cyl(NOIR, 2.1, 0.9, 7.2, 0.4, 0.2, n=8)
    f.boite(NOIR, 0.25, -1.76, 1.75, 4.6, 0.1, 2.5)       # le panneau qui porte les roues
    f.cyl(JAUNE, 3.6, -1.4, 0.0, 0.84, 0.3, n=12, rx=1.15)   # une roue de rechange posée contre le mur
    f.boite(BOIS, -3.9, -1.0, 0.0, 0.3, 0.3, 0.7)         # une bascule : le levier
    f.boite(ROUGE, -3.9, -1.0, 0.7, 2.6, 0.5, 0.14, ry=0.22)
    f.sphere(BLEU, -4.9, -1.0, 0.82, 0.3, sub=1)
    # 12 dents et 8 dents : la page fait tourner la petite une fois et demie plus vite, en sens contraire
    return [('tourne_roue_a', _roue(ORANGE, 12), (-0.9, -1.98, 3.0)),
            ('tourne_roue_b', _roue(JAUNE, 8), (1.5, -1.98, 3.0)),
            ('fumee_engrenages', None, (2.1, 0.9, 7.6))]


def potager(f):
    f.maison(BOIS, T_ROUGE, 2.0, 1.8, 1.7, 0.9, x=-2.2, y=1.9, fen=1)      # la cabane à outils
    for i, y in enumerate((-1.9, -0.6, 0.7)):             # trois planches de culture
        f.boite('#7A5A3C', 0.9, y, 0, 4.6, 0.9, 0.22)
        for k in range(6):
            x = -1.0 + k * 0.76
            if i == 0:                                    # carottes : la racine dépasse sous les fanes
                f.cyl(ORANGE, x, y, 0.16, 0.13, 0.22, n=6)
                for d in (-0.1, 0.0, 0.1):
                    f.cyl(VERT, x + d, y, 0.34, 0.04, 0.5, n=4, r2=0.0, ry=d * 3)
            elif i == 1:                                  # choux et citrouilles
                if k % 3 == 2:
                    f.sphere(ORANGE, x, y, 0.5, 0.36, sub=1, ez=0.75)
                    f.cyl(BOIS_F, x, y, 0.72, 0.05, 0.16, n=4)
                else:
                    f.sphere('#8FCB6B', x, y, 0.46, 0.3, sub=1, ez=0.8)
                    f.sphere(VERT, x, y, 0.36, 0.36, sub=0, ez=0.5)
            else:                                         # tomates sur tuteurs
                f.cyl(BOIS, x, y, 0.2, 0.04, 1.5, n=4)
                f.sphere(VERT, x, y, 0.95, 0.3, sub=0, ez=1.6)
                for dx, dz in ((-0.2, 0.7), (0.22, 1.0), (-0.1, 1.3)):
                    f.sphere(ROUGE, x + dx, y - 0.18, dz, 0.13, sub=0)
    for x in (-2.9, -2.2, -1.5):                          # tournesols devant la cabane
        f.cyl(VERT, x, 0.5, 0, 0.06, 2.2, n=5)
        f.cyl(JAUNE, x, 0.4, 1.95, 0.42, 0.1, n=10, rx=pi / 2)
        f.cyl(BOIS_F, x, 0.34, 2.03, 0.2, 0.1, n=8, rx=pi / 2)
    f.cyl(BOIS, 2.6, 2.1, 0, 0.07, 2.3, n=5)              # l'épouvantail
    f.boite(BOIS, 2.6, 2.1, 1.5, 1.8, 0.1, 0.1)
    f.boite(BLEU, 2.6, 2.1, 1.0, 0.8, 0.3, 0.75)
    f.sphere('#F1DFAE', 2.6, 2.1, 2.15, 0.32, sub=1)
    f.cyl(BOIS_F, 2.6, 2.1, 2.35, 0.55, 0.06, n=10)
    f.cyl(BOIS_F, 2.6, 2.1, 2.4, 0.3, 0.45, n=8, r2=0.0)
    for k in range(13):                                   # la barrière, ouverte devant
        x = -3.6 + k * 0.6
        if abs(x) > 0.7:
            f.boite(BLANC, x, -3.0, 0, 0.14, 0.1, 0.8)
    for x in (-2.25, 2.25):
        f.boite(BLANC, x, -3.0, 0.45, 2.9, 0.08, 0.12)
    f.cyl('#6FA8DC', -0.6, 2.4, 0, 0.5, 0.9, n=10)        # le tonneau d'eau de pluie
    return []


def meteo(f):
    f.cyl(PIERRE, 0, 0, 0, 2.3, 0.3, n=12, r2=2.1)
    for x in (-0.55, 0.55):                               # l'abri blanc à persiennes, sur ses pieds
        for y in (-0.45, 0.45):
            f.boite(BLANC, x - 0.4, y - 0.3, 0.3, 0.1, 0.1, 1.0)
    f.boite(BLANC, -0.4, -0.3, 1.3, 1.5, 1.2, 1.1)
    for k in range(4):
        f.boite('#C9D3E0', -0.4, -0.92, 1.42 + k * 0.24, 1.3, 0.06, 0.08)
    f.pyramide(T_BLEU, -0.4, -0.3, 2.4, 1.9, 1.6, 0.6)
    f.cyl(BLANC, 0.3, 1.2, 0.3, 0.5, 1.3, n=8)            # le radar dans sa boule
    f.sphere(BLANC, 0.3, 1.2, 2.1, 0.8, sub=2)
    f.cyl(GRIS, 1.5, -0.2, 0.3, 0.09, 4.6, n=6)           # le mât : girouette, puis anémomètre
    f.boite(ROUGE, 1.5, -0.2, 3.7, 1.3, 0.06, 0.1)
    f.cyl(ROUGE, 2.3, -0.2, 3.6, 0.2, 0.3, n=4, r2=0.0, ry=pi / 2)
    f.boite(ROUGE, 0.85, -0.2, 3.55, 0.1, 0.06, 0.4)
    f.cyl(GRIS, -1.6, 0.7, 0.3, 0.07, 3.0, n=6)           # la manche à air
    for k in range(4):
        f.cyl(ORANGE if k % 2 == 0 else BLANC, -1.6 - 0.35 - k * 0.4, 0.7, 3.0, 0.3 - k * 0.05, 0.4, n=8,
              r2=0.25 - k * 0.05, ry=-pi / 2)
    f.boite(BLANC, 0.9, -1.6, 0.3, 0.5, 0.14, 2.0)        # le grand thermomètre
    f.boite(ROUGE, 0.9, -1.69, 0.7, 0.14, 0.06, 1.0)
    f.sphere(ROUGE, 0.9, -1.69, 0.62, 0.2, sub=1)
    for k in range(5):
        f.boite(NOIR, 1.03, -1.69, 0.95 + k * 0.25, 0.14, 0.04, 0.04)
    f.cyl('#BFE3F5', -1.5, -1.3, 0.3, 0.3, 0.8, n=8, r2=0.4, vitre=True)   # le pluviomètre
    a = Forme()
    a.cyl(GRIS, 0, 0, -0.1, 0.12, 0.3, n=6)
    for k in range(3):
        t = k * 2 * pi / 3
        a.boite(GRIS, 0.4 * cos(t), 0.4 * sin(t), 0, 0.8, 0.07, 0.07, rz=t)
        a.sphere(ROUGE, 0.85 * cos(t), 0.85 * sin(t), 0.04, 0.24, sub=1)
    return [('tourne_anemometre', a, (1.5, -0.2, 4.95))]


def tresor(f):
    for x, y, r in ((-1.6, 2.2, 1.3), (0.2, 2.7, 1.7), (1.9, 2.1, 1.2)):   # les rochers du fond
        f.sphere(PIERRE, x, y, r * 0.5, r, sub=1, ez=0.9)
    f.sphere(NOIR, 0.2, 1.75, 0.6, 0.75, sub=1, ey=0.4)   # l'entrée de la grotte
    f.boite(BOIS_F, 0, -0.2, 0, 1.9, 1.2, 0.95)           # le coffre ouvert
    for x in (-0.7, 0.7):
        f.boite(JAUNE, x, -0.2, 0, 0.16, 1.26, 0.98)
    f.boite(JAUNE, 0, -0.83, 0.45, 0.3, 0.06, 0.3)
    f.boite(BOIS_F, 0, 0.62, 0.9, 1.9, 0.2, 1.1, rx=-0.35)
    for x in (-0.7, 0.7):
        f.boite(JAUNE, x, 0.62, 0.9, 0.16, 0.24, 1.12, rx=-0.35)
    for x, y, z in ((-0.5, -0.3, 1.0), (0.0, -0.1, 1.1), (0.5, -0.35, 1.0), (-0.2, -0.5, 1.05), (0.3, 0.1, 1.08)):
        f.sphere(JAUNE, x, y, z, 0.3, sub=1, ez=0.7, vitre=True)
    f.sphere(ROUGE, 0.1, -0.3, 1.32, 0.14, sub=0)
    f.sphere(BLEU, -0.4, -0.1, 1.28, 0.12, sub=0)
    for x, y in ((-1.3, -1.0), (1.2, -0.9), (0.4, -1.3)):  # des pièces tombées
        f.cyl(JAUNE, x, y, 0.02, 0.16, 0.05, n=8, vitre=True)
    for rz in (0.78, -0.78):                              # la croix rouge de la carte
        f.boite(ROUGE, -2.4, -1.6, 0.02, 1.5, 0.3, 0.06, rz=rz)
    f.cyl(BOIS, 2.2, -1.2, 0, 0.06, 1.5, n=5, ry=0.25)    # la pelle plantée
    f.boite(GRIS, 2.0, -1.2, 0.0, 0.36, 0.06, 0.45, ry=0.25)
    f.cyl(BOIS_F, -2.5, 0.8, 0, 0.09, 4.4, n=6)           # le mât et son fanion
    f.boite(ROUGE, -1.85, 0.8, 3.5, 1.3, 0.05, 0.8)
    f.boite(JAUNE, -1.85, 0.76, 3.83, 0.5, 0.05, 0.14, ry=0.78)
    f.boite(JAUNE, -1.85, 0.76, 3.83, 0.5, 0.05, 0.14, ry=-0.78)
    f.sphere(BOIS, 3.0, 0.8, 0.25, 0.6, sub=1, ex=2.2, ez=0.7, rz=0.5)    # une barque tirée sur le sable
    f.boite(BOIS_F, 3.0, 0.8, 0.45, 0.2, 1.0, 0.08, rz=0.5)
    return []


# nom du lieu, angle sur l'île (degrés), distance au centre, rayon du terre-plein, modèle
LIEUX = [
    ('horloge', 270, 25, 3.6, horloge), ('marche', 250, 31, 4.8, marche), ('patisserie', 290, 31, 4.0, patisserie),
    ('gare', 235, 21.2, 4.6, gare), ('traineau', 215, 30, 4.2, traineau), ('flocons', 232, 33, 4.2, flocons),
    ('circuits', 310, 25, 4.2, circuits), ('codes', 325, 32, 3.6, codes), ('cubes', 270, 35, 3.6, cubes),
    ('pont', 350, 47, 0, pont), ('phare', 350, 58, 4.0, phare), ('musee', 10, 27, 4.6, musee),
    ('dinos', 30, 34, 4.6, dinos), ('corps', 45, 25, 4.0, corps), ('couleurs', 65, 32, 4.6, couleurs),
    ('foret', 78, 22.5, 3.8, foret), ('observatoire', 270, 0, 3.0, observatoire), ('ecole', 100, 30, 4.4, ecole),
    ('poste', 122, 24.5, 4.0, poste), ('port', 125, 41, 3.6, port), ('kiosque', 150, 30, 3.8, kiosque),
    ('piano', 168, 23.5, 4.0, piano), ('ballon', 185, 32, 4.2, ballon), ('avent', 198, 24, 3.8, avent),
    ('moulin', 340, 24, 3.4, moulin), ('potager', 133, 33, 3.7, potager), ('engrenages', 114, 35, 3.6, engrenages),
    ('meteo', 205, 9.6, 2.4, meteo), ('tresor', 165, 54, 3.2, tresor),
]


def place(angle, r):
    a = radians(angle)
    return r * cos(a), r * sin(a)
