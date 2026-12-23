"""Les lieux de l'île, un par jeu.

Chaque fonction reçoit une `Forme` vide, y modélise le lieu autour de
l'origine (sol à z = 0, façade tournée vers -y, c'est-à-dire vers la mer une
fois le lieu posé) et renvoie la liste de ses pièces mobiles :
(nom, forme, position) pour un maillage à part, (nom, None, position) pour un
simple repère (fumée, lampe). Un quatrième élément, facultatif, donne des
propriétés que la page lit (userData) :
  - une pièce « tourne_<nom> » tourne toute seule : {'axe': 'y' ou 'z', 'vitesse': radians par seconde}
    (repère de three.js : 'y' = axe vertical, 'z' = axe qui sort de la façade) ;
  - un repère « fumee_<nom> » fume : {'taille': grosseur des bouffées} (0,3 par défaut).

Tout en bas : LIEUX (les lieux), LIBRES (les emplacements gardés pour de futurs lieux) et SOLS.
"""
import math
from math import cos, pi, radians, sin

from mathutils import Matrix, Vector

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
    return [('tourne_eolienne', p, (2.6, -0.2, 6.5), {'axe': 'z', 'vitesse': 1.6})]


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
    return [('tourne_planetes', p, (0, 0, 7.2), {'axe': 'y', 'vitesse': 0.5})]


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
    return [('tourne_moulin', p, (0, -1.9, 4.2), {'axe': 'z', 'vitesse': 0.7})]


# ----- les lieux arrivés avec l'agrandissement de l'île -----------------------

TURQUOISE, OR, ROUGE_VIF, VERRE, SABLE_C = '#39C0BA', '#E9B93A', '#D8362F', '#CFEFF2', '#E6C777'


def disque(f, c, x, y, z, r, ep=0.1, n=12, vitre=False):
    """Disque debout, face à -y, centré en x, y, z."""
    f.cyl(c, x, y, z - ep / 2, r, ep, n=n, rx=pi / 2, vitre=vitre)


def roue_dentee(f, c, c2, r, dents, ep=0.3, phase=0.0, ht=0.3):
    """Roue dentée debout autour de l'origine, axe le long de y. Une dent pointe vers l'angle `phase` (0 = en haut)."""
    f.cyl(c, 0, 0, -ep / 2, r, ep, n=dents * 2, rx=pi / 2)
    for k in range(dents):
        a = phase + k * 2 * pi / dents
        rr = r + ht / 2 - 0.05
        f.boite(c, rr * sin(a), 0, rr * cos(a) - (ht + 0.1) / 2, pi * r / dents, ep, ht + 0.1, ry=a)
    f.cyl(c2, 0, 0, -ep / 2 - 0.04, r * 0.66, ep + 0.08, n=dents, rx=pi / 2)
    f.cyl(c, 0, 0, -ep / 2 - 0.08, r * 0.24, ep + 0.16, n=6, rx=pi / 2)


def echecs(f):
    clair, sombre, pas, z0 = '#F6E7C4', '#3A3F52', 0.7, 0.37
    f.boite(BOIS_F, 0, 0, 0, 6.1, 6.1, 0.26)              # le plateau : cadre, fond sombre, cases claires
    f.boite(sombre, 0, 0, 0.26, 5.6, 5.6, 0.08)
    for i in range(8):
        for j in range(8):
            if (i + j) % 2:
                f.boite(clair, (i - 3.5) * pas, (j - 3.5) * pas, 0.28, pas, pas, 0.09)

    def pied(c, i, j, r, h):
        """Socle, corps évasé et collerette d'une pièce ; renvoie x, y et la hauteur atteinte."""
        x, y = (i - 3.5) * pas, (j - 3.5) * pas
        f.cyl(c, x, y, z0, r, 0.2, n=6)
        f.cyl(c, x, y, z0 + 0.2, r * 0.8, h, n=6, r2=r * 0.45)
        f.cyl(c, x, y, z0 + 0.2 + h, r * 0.7, 0.13, n=6)
        return x, y, z0 + 0.33 + h

    x, y, z = pied(clair, 4, 6, 0.5, 1.75)                # le roi blanc et sa croix
    f.cyl(clair, x, y, z, 0.28, 0.5, n=6, r2=0.42)
    f.boite(OR, x, y, z + 0.5, 0.13, 0.13, 0.62)
    f.boite(OR, x, y, z + 0.76, 0.46, 0.13, 0.14)
    x, y, z = pied(sombre, 2, 5, 0.48, 1.5)               # la dame noire et sa couronne
    f.cyl(sombre, x, y, z, 0.24, 0.42, n=6, r2=0.44)
    f.cyl(OR, x, y, z + 0.42, 0.44, 0.1, n=6)
    f.sphere(OR, x, y, z + 0.66, 0.2, sub=1)
    for c, i, j in ((clair, 7, 7), (sombre, 0, 6)):       # les tours
        x, y, z = pied(c, i, j, 0.46, 0.95)
        f.cyl(c, x, y, z, 0.46, 0.3, n=6)
        for k in range(4):
            a = k * pi / 2 + pi / 4
            f.boite(c, x + 0.3 * cos(a), y + 0.3 * sin(a), z + 0.3, 0.26, 0.26, 0.22, rz=a)
    x, y, z = pied(clair, 1, 3, 0.42, 1.2)                # le fou
    f.sphere(clair, x, y, z + 0.3, 0.3, sub=1, ez=1.35)
    f.sphere(OR, x, y, z + 0.78, 0.11, sub=0)
    x, y, z = pied(sombre, 5, 3, 0.44, 0.5)               # le cavalier, de profil
    f.boite(sombre, x - 0.02, y, z - 0.05, 0.44, 0.36, 1.0, ry=0.28)
    f.boite(sombre, x + 0.4, y, z + 0.62, 0.74, 0.34, 0.38, ry=0.5)
    for s in (-1, 1):
        f.cyl(sombre, x + 0.12, y + s * 0.11, z + 1.0, 0.1, 0.26, n=4, r2=0.0)
        f.sphere(clair, x + 0.42, y + s * 0.18, z + 0.84, 0.06, sub=0)
    f.boite(OR, x - 0.2, y, z + 0.1, 0.12, 0.2, 0.85, ry=0.28)
    for c, i, j in ((clair, 3, 1), (clair, 6, 2), (sombre, 6, 5), (sombre, 0, 1), (clair, 2, 0)):   # les pions
        x, y, z = pied(c, i, j, 0.34, 0.45)
        f.sphere(c, x, y, z + 0.2, 0.27, sub=1)
    for x, c in ((-3.9, ROUGE), (3.9, BLEU)):             # deux oriflammes
        f.boite(BOIS_F, x, 2.6, 0, 0.12, 0.12, 3.4)
        f.prisme(c, [(0, 0), (1.0, 0.3), (0, 0.6)], 0.06, x + 0.06, 2.6, 2.7)
    return []


def robot(f):
    corps, fonce = TURQUOISE, '#2A8F8A'
    f.boite('#C9CEDA', 0, 0, 0, 6.4, 5.4, 0.16)           # la piste : un damier où le robot avance case par case
    for i in range(5):
        for j in range(4):
            if (i + j) % 2 == 0:
                f.boite(BLANC, (i - 2) * 1.22, (j - 1.5) * 1.22, 0.16, 1.16, 1.16, 0.05)
    for x, y, a in ((-1.22, -1.83, 0.0), (0.0, -1.83, 0.0), (1.22, -1.83, pi / 2)):   # le chemin : des flèches au sol
        f.boite(JAUNE, x, y, 0.21, 0.5, 0.2, 0.05, rz=a)
        f.prisme(JAUNE, [(0, -0.3), (0.34, 0), (0, 0.3)], 0.05, x + 0.25 * cos(a), y + 0.25 * sin(a), 0.235, rx=pi / 2, rz=a)
    x, y = -0.3, 0.5
    for s in (-1, 1):                                     # chenilles
        f.boite(NOIR, x + s * 0.95, y, 0.2, 0.5, 2.0, 0.62)
        for dy in (-0.7, 0.0, 0.7):
            f.cyl(GRIS, x + s * 1.22, y + dy, 0.26, 0.24, 0.08, n=8, ry=pi / 2)
    f.boite(fonce, x, y, 0.55, 1.5, 1.5, 0.3)
    f.boite(corps, x, y, 0.85, 1.8, 1.4, 1.5)             # le corps et son tableau de bord
    f.boite(BLANC, x, y - 0.72, 1.15, 1.2, 0.08, 0.9)
    for k, c in enumerate((ROUGE, JAUNE, VERT)):
        f.sphere(c, x - 0.36 + k * 0.36, y - 0.78, 1.42, 0.13, sub=0, vitre=(k == 1))
    f.boite(NOIR, x, y - 0.78, 1.72, 0.8, 0.05, 0.12)
    f.cyl(GRIS, x, y, 2.35, 0.3, 0.25, n=8)
    f.boite(BLANC, x, y, 2.6, 1.55, 1.15, 1.05)           # la tête : deux yeux qui s'allument, un sourire
    for s in (-1, 1):
        disque(f, fonce, x + s * 0.36, y - 0.6, 3.25, 0.27, 0.08, n=10)
        disque(f, JAUNE, x + s * 0.36, y - 0.64, 3.25, 0.18, 0.08, n=10, vitre=True)
        f.cyl(ORANGE, x + s * 0.86, y, 3.0, 0.2, 0.18, n=8, ry=pi / 2)
    f.boite(NOIR, x, y - 0.6, 2.8, 0.5, 0.06, 0.09)
    for s in (-1, 1):
        f.boite(NOIR, x + s * 0.3, y - 0.6, 2.83, 0.2, 0.06, 0.09, ry=s * -0.6)
    f.boite(GRIS, x, y, 3.65, 0.08, 0.08, 0.55)
    f.sphere(ROUGE, x, y, 4.3, 0.17, sub=1, vitre=True)
    f.tube(fonce, (x - 0.95, y, 2.0), (x - 1.5, y - 0.5, 1.35), 0.14, n=6)          # un bras tient un bloc, l'autre salue
    f.sphere(ORANGE, x - 1.5, y - 0.5, 1.35, 0.22, sub=0)
    f.tube(fonce, (x + 0.95, y, 2.1), (x + 1.65, y - 0.2, 3.0), 0.14, n=6)
    f.sphere(ORANGE, x + 1.65, y - 0.2, 3.0, 0.22, sub=0)
    px, py = 2.35, 1.3                                    # le programme : trois blocs à flèche empilés
    f.boite(GRIS, px, py + 0.2, 0.16, 0.14, 0.14, 3.2)
    for k, (c, a) in enumerate(((ORANGE, 0.0), (VIOLET, 0.0), (VERT, -pi / 2))):
        z = 0.5 + k * 0.92
        f.boite(c, px, py, z, 1.3, 0.3, 0.8)
        f.boite(BLANC, px - 0.1 * sin(-a), py - 0.17, z + 0.34 - 0.1 * (a == 0), 0.14, 0.06, 0.34, ry=a)
        f.prisme(BLANC, [(-0.22, 0), (0.22, 0), (0, 0.26)], 0.06, px + (0.18 if a else 0), py - 0.17, z + (0.4 if a else 0.5), ry=-a)
    f.boite(BOIS_F, 2.44, -1.83, 0.16, 0.1, 0.1, 1.9)     # l'arrivée : un drapeau à damier, et un bogue sur la piste
    f.boite(BLANC, 2.88, -1.83, 1.4, 0.8, 0.06, 0.6)
    for i in range(4):
        for j in range(3):
            if (i + j) % 2 == 0:
                f.boite(NOIR, 2.58 + i * 0.2, -1.83, 1.4 + j * 0.2, 0.2, 0.08, 0.2)
    f.sphere(ROUGE, -2.44, -1.83, 0.4, 0.34, sub=1, ez=0.7)
    f.sphere(NOIR, -2.44, -2.12, 0.38, 0.16, sub=0)
    for dx, dy in ((-0.14, 0.05), (0.14, 0.05), (0, -0.12)):
        f.sphere(NOIR, -2.44 + dx, -1.83 + dy, 0.61, 0.07, sub=0)
    return []


def anglais(f):
    r, bx, by = ROUGE_VIF, -0.9, 0.9
    f.boite(NOIR, bx, by, 0.3, 4.6, 1.7, 0.25)            # le bus rouge à deux étages
    f.boite(r, bx, by, 0.5, 5.0, 1.9, 1.3)
    f.boite(OR, bx, by, 1.8, 5.06, 1.96, 0.14)
    f.boite(r, bx, by, 1.94, 5.0, 1.9, 1.2)
    f.boite('#B52A25', bx, by, 3.14, 4.8, 1.7, 0.16)
    for k in range(5):                                    # vitres : en bas (avec la porte), en haut
        if k < 4:
            f.vitre(bx - 2.0 + k * 1.0, by - 0.96, 1.05, 0.72, 0.55)
        f.vitre(bx - 2.0 + k * 1.0, by - 0.96, 2.3, 0.72, 0.55)
    f.boite(NOIR, bx + 2.0, by - 0.96, 0.5, 0.7, 0.08, 1.2)
    f.vitre(bx + 2.51, by, 1.05, 1.4, 0.55, rz=pi / 2)
    f.vitre(bx + 2.51, by, 2.3, 1.4, 0.55, rz=pi / 2)
    f.boite(BLANC, bx + 2.52, by, 1.86, 0.06, 1.1, 0.22)
    for s in (-1, 1):
        f.sphere('#FFE9A8', bx + 2.5, by + s * 0.65, 0.78, 0.14, sub=0, vitre=True)
        for x in (-1.6, 1.4):
            f.cyl(NOIR, bx + x, by + s * 0.82, 0.5, 0.5, 0.3, n=10, rx=pi / 2)
            f.cyl(GRIS, bx + x, by + s * 0.98, 0.5, 0.2, 0.06, n=6, rx=pi / 2)
    cx, cy = 3.0, -0.9                                    # la cabine téléphonique
    f.boite(r, cx, cy, 0, 1.1, 1.1, 2.5)
    f.boite(r, cx, cy, 2.5, 1.25, 1.25, 0.16)
    f.cyl(r, cx, cy, 2.66, 0.62, 0.3, n=4, r2=0.3, rz=pi / 4)
    f.boite(BLANC, cx, cy - 0.57, 2.12, 0.8, 0.06, 0.22)
    for a in (0, pi / 2, -pi / 2):
        for k in range(3):
            f.vitre(cx + 0.56 * sin(a), cy - 0.56 * cos(a), 0.5 + k * 0.52, 0.62, 0.36, rz=a)
    f.texte(BLEU, 'HELLO', -0.9, -2.5, 0.05, 1.45, ep=0.5, gras=0.03)   # le premier mot, en grand
    mx, my = 3.3, 1.7                                     # le drapeau
    f.boite(GRIS, mx, my, 0, 0.1, 0.1, 4.6)
    f.sphere(OR, mx, my, 4.68, 0.14, sub=0)
    dx, dz = mx + 0.8, 3.45
    f.boite('#2B4C9B', dx, my, dz, 1.5, 0.06, 0.95)
    for a in (0.56, -0.56):
        f.boite(BLANC, dx, my, dz + 0.4, 1.75, 0.09, 0.14, ry=a)
    f.boite(BLANC, dx, my, dz + 0.32, 1.5, 0.11, 0.3)
    f.boite(BLANC, dx, my, dz, 0.3, 0.11, 0.95)
    f.boite(r, dx, my, dz + 0.39, 1.5, 0.14, 0.16)
    f.boite(r, dx, my, dz, 0.16, 0.14, 0.95)
    return []


def engrenages(f):
    brique, ardoise, y0 = '#C96F4A', '#5E6472', 0.8
    f.boite(brique, 0, y0, 0, 4.2, 3.2, 2.7)              # l'atelier de brique, pignon vers la mer
    f.toit(ardoise, 0, y0, 2.7, 3.7, 4.8, 1.7, rz=pi / 2)
    f.prisme(brique, [(-2.1, 0), (2.1, 0), (0, 1.5)], 0.1, 0, y0 - 1.6, 2.7)
    f.boite(BOIS_F, -1.2, y0 - 1.63, 0, 1.0, 0.12, 1.6)
    f.vitre(0.9, y0 - 1.63, 0.8, 0.9, 0.8)
    f.boite(ardoise, 1.3, y0 + 0.9, 3.0, 0.6, 0.6, 1.9)   # cheminée
    f.boite(NOIR, 1.3, y0 + 0.9, 4.9, 0.72, 0.72, 0.14)
    f.cyl(GRIS, -0.25, y0 - 1.75, 3.05, 0.1, 0.3, n=6, rx=pi / 2)      # les axes des deux roues
    f.cyl(GRIS, 1.63, y0 - 1.75, 2.17, 0.1, 0.3, n=6, rx=pi / 2)
    g = Forme()                                           # une roue dentée posée contre le mur
    roue_dentee(g, BLEU, T_BLEU, 0.8, 8, ep=0.28)
    f.fusionne(g, Matrix.Translation((-3.0, y0 - 1.2, 0.98)) @ Matrix.Rotation(-0.28, 4, 'X'))
    # le levier : une planche sur son pivot, un poids d'un côté, une balle de l'autre
    f.prisme(OR, [(-0.4, 0), (0.4, 0), (0, 0.6)], 0.5, 2.2, -2.2, 0)
    f.boite(BOIS, 2.2, -2.2, 0.62, 2.6, 0.5, 0.1, ry=0.22)
    f.boite(GRIS, 3.15, -2.2, 0.48, 0.5, 0.45, 0.45, ry=0.22)
    f.sphere(ROUGE, 1.2, -2.2, 1.2, 0.3, sub=1)
    f.boite(BOIS_F, -3.1, 1.6, 0, 0.2, 0.2, 4.4)          # la poulie : une potence et sa caisse suspendue
    f.boite(BOIS_F, -2.5, 1.6, 4.2, 1.7, 0.2, 0.2)
    f.boite(BOIS_F, -2.75, 1.6, 3.6, 0.9, 0.14, 0.14, ry=-0.8)
    disque(f, OR, -1.8, 1.6, 4.0, 0.3, 0.14, n=10)
    f.tube(NOIR, (-1.8, 1.6, 3.75), (-1.8, 1.6, 1.9), 0.035, n=4)
    f.boite(BOIS, -1.8, 1.6, 1.2, 0.8, 0.8, 0.7)
    a1, a2 = Forme(), Forme()                             # les deux roues qui s'entraînent, en sens contraires
    th = math.atan2(1.88, -0.88)
    roue_dentee(a1, OR, ORANGE, 1.25, 12, phase=th)
    roue_dentee(a2, ROUGE, T_ROUGE, 0.6, 6, phase=th + pi + pi / 6)
    return [('fumee_engrenages', None, (1.3, y0 + 0.9, 5.2)),
            ('tourne_roue_grande', a1, (-0.25, y0 - 1.95, 3.05), {'axe': 'z', 'vitesse': 0.5}),
            ('tourne_roue_petite', a2, (1.63, y0 - 1.95, 2.17), {'axe': 'z', 'vitesse': -1.0})]


def potager(f):
    terre, feuille = '#8A5A3A', '#6CBF5A'
    sx, sy = -1.7, 1.5                                    # la serre : une maison de verre, éclairée la nuit
    f.boite(BLANC, sx, sy, 0, 3.3, 2.5, 0.3)
    f.boite(VERRE, sx, sy, 0.3, 3.1, 2.3, 1.5, vitre=True)
    f.toit(VERRE, sx, sy, 1.8, 3.1, 2.3, 0.9, vitre=True)
    for x in (-1.55, -0.52, 0.52, 1.55):
        for s in (-1, 1):
            f.boite(BLANC, sx + x, sy + s * 1.15, 0.3, 0.1, 0.1, 1.5)
            f.boite(BLANC, sx + x, sy + s * 0.6, 1.72, 0.1, 1.42, 0.1, rx=s * -0.66)
    f.boite(BLANC, sx, sy, 2.64, 3.3, 0.14, 0.12)
    for s in (-1, 1):
        f.boite(BLANC, sx, sy + s * 1.15, 1.74, 3.3, 0.12, 0.12)
    f.boite(feuille, sx + 0.8, sy - 1.18, 0.3, 0.8, 0.06, 0.9)
    f.boite(feuille, sx - 0.6, sy - 1.18, 0.3, 1.0, 0.06, 0.5)
    for k, (bx, by) in enumerate(((-1.9, -1.6), (0.9, -1.9), (2.3, 0.4))):   # trois carrés de terre bordés de bois
        lx, ly = (2.6, 1.3) if k < 2 else (1.4, 2.6)
        f.boite(BOIS, bx, by, 0, lx + 0.2, ly + 0.2, 0.22)
        f.boite(terre, bx, by, 0.05, lx, ly, 0.25)
        if k == 0:                                        # carottes : un bout orange, des fanes
            for i in range(5):
                x = bx - 1.0 + i * 0.5
                for y in (by - 0.3, by + 0.3):
                    f.cyl(ORANGE, x, y, 0.3, 0.1, 0.1, n=5)
                    f.cyl(feuille, x, y, 0.38, 0.14, 0.4, n=4, r2=0.0)
        elif k == 1:                                      # salades et citrouilles
            for i in range(3):
                f.sphere('#8FD06A', bx - 0.9 + i * 0.55, by - 0.3, 0.42, 0.26, sub=0, ez=0.7)
                f.sphere('#4E9F4A', bx - 0.9 + i * 0.55, by + 0.32, 0.42, 0.26, sub=0, ez=0.7)
            f.sphere(ORANGE, bx + 0.85, by, 0.58, 0.42, sub=1, ez=0.75)
            f.cyl(feuille, bx + 0.85, by, 0.86, 0.06, 0.16, n=4)
        else:                                             # tomates sur leurs tuteurs
            for i in range(3):
                y = by - 0.85 + i * 0.85
                f.boite(BOIS_F, bx, y, 0.3, 0.07, 0.07, 1.5)
                f.cyl(feuille, bx, y, 0.3, 0.34, 1.2, n=6, r2=0.12)
                for a in (0.4, 2.5, 4.4):
                    f.sphere(ROUGE, bx + 0.3 * cos(a + i), y + 0.3 * sin(a + i), 0.6 + 0.2 * a % 0.7, 0.13, sub=0)
    for k, x in enumerate((0.5, 1.2, 1.9)):               # tournesols
        h = 2.0 + 0.3 * (k % 2)
        f.cyl(feuille, x, 2.4, 0, 0.06, h, n=4)
        disque(f, JAUNE, x, 2.3, h, 0.42, 0.08, n=10)
        disque(f, BOIS_F, x, 2.24, h, 0.2, 0.08, n=8)
        f.boite(feuille, x + 0.2, 2.4, h * 0.5, 0.36, 0.05, 0.16, ry=-0.5)
    ex, ey = 0.1, -0.2                                    # l'épouvantail
    f.boite(BOIS_F, ex, ey, 0, 0.12, 0.12, 2.1)
    f.boite(BOIS_F, ex, ey, 1.55, 1.7, 0.1, 0.1)
    f.boite(BLEU, ex, ey, 0.95, 0.75, 0.32, 0.8)
    f.boite(BLEU, ex - 0.58, ey, 1.47, 0.5, 0.26, 0.26)
    f.boite(BLEU, ex + 0.58, ey, 1.47, 0.5, 0.26, 0.26)
    f.sphere('#F2D9A0', ex, ey, 2.12, 0.33, sub=1)
    f.cyl('#D9A441', ex, ey, 2.3, 0.56, 0.06, n=10)
    f.cyl('#D9A441', ex, ey, 2.36, 0.3, 0.34, n=8, r2=0.2)
    for s in (-1, 1):
        f.sphere(NOIR, ex + s * 0.12, ey - 0.3, 2.16, 0.05, sub=0)
    ax, ay = 3.1, -2.1                                    # l'arrosoir
    f.cyl('#4A90D9', ax, ay, 0, 0.32, 0.6, n=8)
    f.tube('#4A90D9', (ax + 0.25, ay, 0.2), (ax + 0.8, ay, 0.7), 0.07, n=5)
    f.cyl('#4A90D9', ax + 0.84, ay, 0.66, 0.14, 0.08, n=6, ry=0.8)
    f.arc('#3F6FA8', ax - 0.1, ay, 0.55, 0.26, 0.2, pi - 0.2, 4, 0.06, 0.08)
    return []


def meteo(f):
    mx, my = -1.3, 0.9
    f.maison(BLANC, T_BLEU, 3.2, 2.6, 2.2, 1.1, x=mx, y=my)
    disque(f, JAUNE, mx - 0.5, my + 0.1, 4.25, 0.72, 0.14, n=12)       # l'enseigne : le soleil derrière un nuage
    for k in range(8):
        a = k * pi / 4
        f.boite(JAUNE, mx - 0.5 + 1.0 * sin(a), my + 0.1, 4.25 + 1.0 * cos(a) - 0.17, 0.14, 0.12, 0.34, ry=a)
    for dx, dz, r in ((0.2, -0.45, 0.48), (0.8, -0.3, 0.56), (1.35, -0.5, 0.42)):
        f.sphere(BLANC, mx + dx, my - 0.1, 4.25 + dz, r, sub=1, ey=0.55)
    f.boite(GRIS, mx + 0.4, my, 3.2, 0.1, 0.1, 0.6)
    px, py = 1.5, 1.4                                     # le mât : la girouette, et tout en haut l'anémomètre
    f.cyl(GRIS, px, py, 0, 0.1, 5.3, n=6)
    f.cyl(PIERRE, px, py, 0, 0.4, 0.25, n=8)
    for a in (0, pi / 2):
        f.boite(NOIR, px, py, 3.75, 1.3, 0.06, 0.06, rz=a)
    f.texte(NOIR, 'N', px, py + 0.72, 3.62, 0.36, ep=0.06)
    f.boite(ROUGE, px + 0.1, py - 0.08, 4.3, 1.5, 0.07, 0.1, rz=0.5)   # la flèche de la girouette, tournée par le vent
    f.prisme(ROUGE, [(0, -0.22), (0.42, 0), (0, 0.22)], 0.07, px + 0.1 + 0.75 * cos(0.5), py - 0.08 + 0.75 * sin(0.5), 4.35, rz=0.5)
    f.prisme(ROUGE, [(0, -0.3), (0.3, -0.3), (0.42, 0.3), (0, 0.3)], 0.07, px + 0.1 - 0.95 * cos(0.5), py - 0.08 - 0.95 * sin(0.5), 4.35, rz=0.5)
    cx, cy = 3.0, -1.0                                    # la manche à air, rayée, gonflée par le vent
    f.cyl(BLANC, cx, cy, 0, 0.09, 3.6, n=6)
    seg = [(0.0, 3.45, 0.36), (0.5, 3.42, 0.31), (1.0, 3.36, 0.26), (1.5, 3.27, 0.21), (2.0, 3.15, 0.15)]
    for k in range(4):
        (x1, z1, r1), (x2, z2, r2) = seg[k], seg[k + 1]
        f.tube(ORANGE if k % 2 == 0 else BLANC, (cx - x1, cy, z1), (cx - x2, cy, z2), r1, r2, n=8)
    ax, ay = 0.7, -1.7                                    # l'abri blanc à persiennes
    for dx in (-0.4, 0.4):
        for dy in (-0.3, 0.3):
            f.boite(BLANC, ax + dx, ay + dy, 0, 0.08, 0.08, 1.0)
    f.boite(BLANC, ax, ay, 1.0, 1.05, 0.85, 0.85)
    for k in range(4):
        f.boite('#B8BEC9', ax, ay - 0.44, 1.1 + k * 0.18, 0.85, 0.05, 0.07)
    f.pyramide(BLANC, ax, ay, 1.85, 1.3, 1.1, 0.3)
    tx, ty = -0.6, -1.9                                   # le grand thermomètre
    f.boite(BOIS, tx, ty, 0, 0.6, 0.14, 2.5)
    f.boite(BLANC, tx, ty - 0.06, 0.3, 0.44, 0.08, 2.1)
    f.boite(ROUGE, tx, ty - 0.11, 0.7, 0.13, 0.06, 1.0)
    f.boite('#D9DEE8', tx, ty - 0.1, 1.7, 0.13, 0.05, 0.55)
    f.sphere(ROUGE, tx, ty - 0.12, 0.62, 0.17, sub=1)
    for k in range(5):
        f.boite(NOIR, tx + 0.15, ty - 0.11, 0.95 + k * 0.28, 0.1, 0.04, 0.04)
    f.cyl(VERRE, -2.4, -1.7, 0.0, 0.2, 0.7, n=8)          # le pluviomètre
    f.cyl('#4A90D9', -2.4, -1.7, 0.7, 0.3, 0.2, n=8, r2=0.2)
    p = Forme()                                           # les trois coupelles qui tournent
    for k in range(3):
        a = k * 2 * pi / 3
        p.boite(NOIR, 0.33 * cos(a), 0.33 * sin(a), -0.03, 0.66, 0.05, 0.05, rz=a)
        p.sphere(ROUGE, 0.7 * cos(a), 0.7 * sin(a), 0, 0.17, sub=0)
    p.cyl(NOIR, 0, 0, -0.1, 0.09, 0.2, n=6)
    return [('fumee_meteo', None, (mx - 1.0, my + 0.6, 3.6)), ('tourne_anemometre', p, (px, py, 5.4), {'axe': 'y', 'vitesse': 3.0})]


def volcan(f):
    r1, r2, r3, lave = '#8B7765', '#75625A', '#5F4F4C', '#FF7A1A'
    f.cyl(r1, 0, 0, -0.3, 5.7, 2.5, n=9, r2=3.9, rz=0.2)  # trois étages de roche, de plus en plus sombres
    f.cyl(r2, 0.15, 0.1, 2.2, 3.9, 2.0, n=8, r2=2.5, rz=0.5)
    f.cyl(r3, 0.25, 0.15, 4.2, 2.5, 1.7, n=7, r2=1.55, rz=0.1)
    cx, cy = 0.25, 0.15
    f.cyl(lave, cx, cy, 5.8, 1.3, 0.14, n=7, rz=0.1, vitre=True)       # le cratère plein de lave
    for k in range(7):                                    # et son bord déchiqueté
        a = k * 2 * pi / 7 + 0.3
        f.sphere(r3 if k % 2 else '#4A3D3C', cx + 1.4 * cos(a), cy + 1.4 * sin(a), 5.85, 0.5 + 0.12 * (k % 3), sub=0, ez=0.9, rz=a)

    def rayon(z):
        if z > 4.2:
            return 2.5 - (z - 4.2) / 1.7 * 0.95
        if z > 2.2:
            return 3.9 - (z - 2.2) / 2.0 * 1.4
        return 5.7 - (z + 0.3) / 2.5 * 1.8

    for a0, da, bas, l in ((-1.9, 0.3, 0.2, 0.55), (-0.75, -0.25, 1.9, 0.45), (-2.9, 0.25, 2.6, 0.4)):   # coulées de lave
        pts = []
        for k in range(7):
            z = 5.9 - (5.9 - bas) * k / 6
            a = a0 + da * k / 6 + 0.12 * sin(k * 1.7)
            r = rayon(z) * 0.965 + 0.05
            pts.append((cx * (z / 5.9) + r * cos(a), cy * (z / 5.9) + r * sin(a), z))
        f.ruban(lave, pts, [l * (0.7 + 0.12 * k) for k in range(7)], ep=0.34, vitre=True)
    f.sphere(lave, 5.25 * cos(-1.6), 5.25 * sin(-1.6), 0.05, 1.0, sub=1, ez=0.16, vitre=True)   # la lave s'étale au pied
    for a, r, s in ((-0.9, 5.6, 0.7), (-2.6, 5.5, 0.55), (0.4, 5.8, 0.6), (2.0, 5.6, 0.75), (3.4, 5.7, 0.5), (-1.25, 5.9, 0.4)):
        f.sphere('#4A3D3C' if s > 0.55 else r3, r * cos(a), r * sin(a), 0.2, s, sub=0, ez=0.8, rz=a * 2)
    px, py = -3.4, -4.3                                   # un panneau « attention »
    f.boite(BOIS_F, px, py, 0, 0.1, 0.1, 1.3)
    f.prisme(JAUNE, [(-0.5, 0), (0.5, 0), (0, 0.85)], 0.08, px, py - 0.06, 1.0)
    f.boite(NOIR, px, py - 0.12, 1.34, 0.1, 0.04, 0.3)
    f.boite(NOIR, px, py - 0.12, 1.16, 0.1, 0.04, 0.1)
    return [('fumee_volcan', None, (cx - 0.3, cy, 6.3), {'taille': 0.75}), ('fumee_volcan_2', None, (cx + 0.5, cy + 0.3, 6.1), {'taille': 0.55})]


def histoire(f):
    laiton, cuivre, lueur = OR, '#B8693A', '#7FE0E6'
    f.cyl(PIERRE, 0, 0.3, 0, 3.3, 0.3, n=12)              # le socle, trois marches
    f.cyl('#B5ADA0', 0, 0.3, 0.3, 2.7, 0.25, n=12)
    f.boite(cuivre, 0, 0.3, 0.55, 2.6, 1.3, 0.5)
    zc = 3.05                                             # la porte du temps : un grand anneau de laiton, une lueur dedans
    disque(f, laiton, 0, 0.3, zc, 2.4, 0.5, n=20)
    disque(f, cuivre, 0, 0.3, zc, 2.02, 0.58, n=20)
    disque(f, lueur, 0, 0.3, zc, 1.86, 0.66, n=20, vitre=True)
    for k in range(12):                                   # les heures sur l'anneau, deux aiguilles sur la lueur
        a = k * pi / 6
        f.boite(NOIR, 2.2 * sin(a), 0.03, zc + 2.2 * cos(a) - 0.13, 0.11 if k % 3 else 0.2, 0.06, 0.26, ry=a)
    f.boite(NOIR, 0.36, -0.06, zc - 0.07, 0.17, 0.08, 1.15, ry=0.7)
    f.boite(ROUGE, -0.3, -0.08, zc - 0.07, 0.13, 0.08, 1.5, ry=-0.4)
    f.sphere(laiton, 0, -0.08, zc, 0.17, sub=0)
    px, py = 2.7, -1.9                                    # le pupitre : un levier, trois boutons
    f.boite(cuivre, px, py, 0, 1.0, 0.7, 0.9)
    f.boite(laiton, px, py - 0.05, 0.9, 1.1, 0.8, 0.12, rx=0.3)
    f.tube(GRIS, (px - 0.25, py, 1.0), (px - 0.45, py - 0.15, 1.6), 0.05, n=5)
    f.sphere(ROUGE, px - 0.45, py - 0.15, 1.62, 0.13, sub=0)
    for k, c in enumerate((VERT, JAUNE, BLEU)):
        f.sphere(c, px + 0.05 + k * 0.2, py - 0.2, 1.1 + 0.02 * k, 0.08, sub=0, vitre=(k == 1))
    dx, dy = -2.8, -1.7                                   # les époques : un dolmen, une pyramide, un sablier
    f.boite('#A9A39A', dx - 0.6, dy, 0, 0.5, 0.7, 1.3, ry=0.08)
    f.boite('#A9A39A', dx + 0.6, dy, 0, 0.5, 0.7, 1.2, ry=-0.06)
    f.boite('#8E8980', dx, dy, 1.22, 2.1, 1.0, 0.36, ry=0.04)
    f.pyramide(SABLE_C, 2.9, 1.5, 0, 2.0, 2.0, 1.5)
    f.pyramide('#F3DDA0', 2.9, 1.5, 1.2, 0.42, 0.42, 0.32)
    sx, sy = -3.0, 1.4
    for z in (0, 1.55):
        f.cyl(BOIS_F, sx, sy, z, 0.55, 0.12, n=8)
    for k in range(3):
        a = k * 2 * pi / 3 + 0.5
        f.cyl(BOIS_F, sx + 0.45 * cos(a), sy + 0.45 * sin(a), 0.1, 0.05, 1.5, n=4)
    f.cyl(VERRE, sx, sy, 0.12, 0.42, 0.72, n=8, r2=0.06)
    f.cyl(VERRE, sx, sy, 0.84, 0.06, 0.72, n=8, r2=0.42)
    f.cyl(SABLE_C, sx, sy, 0.13, 0.36, 0.3, n=8, r2=0.2)
    f.cyl(SABLE_C, sx, sy, 1.2, 0.2, 0.34, n=8, r2=0.4)
    p = Forme()                                           # deux anneaux penchés tournent autour de la porte
    for incl, r, c, d in ((0.5, 3.15, lueur, 0.0), (-0.45, 2.9, laiton, 1.3)):
        pts = []
        for k in range(15):
            a = k * 2 * pi / 14 + d
            pts.append((r * cos(a), r * sin(a) * cos(incl), r * sin(a) * sin(incl)))
        for k in range(14):
            p.tube(laiton, pts[k], pts[k + 1], 0.09, n=4)
        p.sphere(c, *pts[0], 0.24, sub=1, vitre=True)
        p.sphere(c, *pts[7], 0.18, sub=1, vitre=True)
    return [('tourne_temps', p, (0, 0.3, zc), {'axe': 'y', 'vitesse': 0.8})]


def lumiere(f):
    ey = 1.5                                              # le théâtre d'ombres : un écran éclairé, des rideaux rouges
    f.boite(BOIS_F, 0, ey, 0, 5.4, 1.0, 0.4)
    f.boite('#FFFBEA', 0, ey, 0.6, 4.3, 0.12, 2.9, vitre=True)
    for x in (-2.3, 2.3):
        f.boite(BOIS, x, ey, 0.4, 0.24, 0.3, 3.5)
        f.boite(ROUGE, x * 0.86, ey - 0.16, 0.5, 0.95, 0.16, 3.1)
        f.boite(T_ROUGE, x * 0.72, ey - 0.2, 0.5, 0.22, 0.14, 3.1)
        f.boite(OR, x * 0.84, ey - 0.26, 1.5, 1.1, 0.08, 0.14)
    f.boite(ROUGE, 0, ey - 0.16, 3.5, 5.0, 0.34, 0.6)
    for k in range(9):
        f.cyl(OR, -2.2 + k * 0.55, ey - 0.3, 3.3, 0.16, 0.24, n=4, r2=0.0, rx=pi)
    f.cyl(GRIS, 0, ey, 4.1, 0.26, 0.3, n=8)             # la grosse ampoule, allumée la nuit
    f.sphere('#FFE27A', 0, ey, 4.95, 0.62, sub=2, ez=1.1, vitre=True)
    yo = ey - 0.09                                        # les ombres sur l'écran : un lapin, un oiseau
    disque(f, NOIR, -0.8, yo, 1.35, 0.6, 0.06, n=10)
    disque(f, NOIR, -0.3, yo, 2.05, 0.36, 0.06, n=10)
    f.boite(NOIR, -0.42, yo, 2.25, 0.16, 0.06, 0.8, ry=-0.12)
    f.boite(NOIR, -0.14, yo, 2.25, 0.16, 0.06, 0.75, ry=0.3)
    disque(f, NOIR, -1.4, yo, 1.3, 0.2, 0.06, n=6)
    f.boite(NOIR, -0.55, yo, 0.6, 0.55, 0.06, 0.2)
    f.prisme(NOIR, [(-0.75, 0.1), (0, -0.12), (0.75, 0.1), (0, 0.12)], 0.06, 1.15, yo, 2.6, ry=0.25)
    f.prisme(NOIR, [(-0.22, 0), (0.22, 0), (0, 0.6)], 0.06, 1.0, yo, 2.6, ry=-0.3)
    f.prisme(NOIR, [(0, -0.09), (0.3, 0), (0, 0.09)], 0.06, 1.75, yo, 2.42, ry=0.25)
    px, py = -2.6, -2.1                                   # le projecteur sur son trépied, tourné vers l'écran
    for a in (0.3, 2.4, 4.5):
        f.tube(NOIR, (px, py, 1.5), (px + 0.6 * cos(a), py + 0.6 * sin(a), 0), 0.05, n=4)
    d = Vector((0.55, 0.8, 0.12)).normalized()
    c = Vector((px, py, 1.75))
    f.tube(NOIR, c - d * 0.5, c + d * 0.4, 0.4, 0.52, n=10)
    f.tube('#FFE9A8', c + d * 0.4, c + d * 0.48, 0.46, 0.46, n=10, vitre=True)
    f.tube(GRIS, c - d * 0.7, c - d * 0.5, 0.24, 0.3, n=8)
    cx, cy = 2.5, -1.8                                    # le cadran solaire
    f.cyl(PIERRE, cx, cy, 0, 1.15, 0.3, n=12)
    f.cyl('#FFF6DC', cx, cy, 0.3, 1.0, 0.06, n=12)
    f.prisme(OR, [(-0.1, 0), (0.75, 0), (-0.1, 0.8)], 0.1, cx, cy, 0.36, rz=pi / 2)
    for k in range(7):
        a = pi / 2 + (k - 3) * 0.42
        f.boite(NOIR, cx + 0.8 * cos(a + pi / 2), cy + 0.8 * sin(a + pi / 2), 0.36, 0.08, 0.26, 0.03, rz=a + pi / 2 + pi / 2)
    f.boite('#B9B2A6', cx - 0.5, cy + 0.35, 0.36, 0.14, 0.95, 0.02, rz=0.9)
    qx, qy = 0.1, -2.5                                    # le prisme : un rayon blanc entre, un arc-en-ciel sort
    f.boite(PIERRE, qx, qy, 0, 0.9, 0.7, 0.8)
    f.prisme('#E4F6FB', [(-0.5, 0), (0.5, 0), (0, 0.85)], 0.6, qx, qy, 0.8, vitre=True)
    f.boite(BLANC, qx - 0.95, qy, 1.12, 1.3, 0.1, 0.08, ry=0.12)
    for k, c in enumerate((ROUGE, ORANGE, JAUNE, VERT, BLEU, VIOLET)):
        a = 0.1 + k * 0.1
        f.boite(c, qx + 0.22 + 0.72 * cos(a), qy, 1.2 - 0.72 * sin(a) - 0.04, 1.3, 0.1, 0.08, ry=a)
    return []


def gardiens(f):
    mx, my, herbe = -1.2, 1.0, '#6CBF5A'
    f.maison(BOIS, herbe, 3.6, 2.8, 2.2, 1.3, x=mx, y=my)  # la cabane au toit d'herbe et son panneau solaire
    f.boite('#27408B', mx + 0.6, my - 0.92, 2.83, 1.7, 1.25, 0.08, rx=0.653)
    for k in range(4):
        f.boite('#9FB6E8', mx + 0.6 - 0.63 + k * 0.42, my - 0.94, 2.86, 0.04, 1.25, 0.08, rx=0.653)
    for x, c in ((-1.3, ROSE), (-0.9, JAUNE), (-1.6, BLANC)):          # des fleurs sur le toit
        f.cyl(c, mx + x, my - 0.9 + (x + 1.3) * 0.5, 2.85 - (x + 1.3) * 0.2, 0.14, 0.14, n=5, r2=0.04)
    f.sphere('#4A90D9', mx, my, 4.25, 0.78, sub=2)        # la planète, en haut du toit
    for x, y, z, r in ((0.35, -0.5, 0.3, 0.42), (-0.45, -0.4, -0.15, 0.36), (0.15, -0.62, -0.3, 0.24), (-0.1, 0.5, 0.3, 0.4), (0.5, 0.3, -0.2, 0.3)):
        f.sphere(VERT, mx + x * 0.9, my + y * 0.9, 4.25 + z * 0.9, r, sub=1, ez=0.8)
    f.cyl(BOIS_F, mx, my, 3.4, 0.14, 0.2, n=6)
    ex, ey = 2.7, 1.5                                     # l'éolienne
    f.cyl(BLANC, ex, ey, 0, 0.26, 5.6, n=8, r2=0.14)
    f.boite(BLANC, ex, ey - 0.2, 5.5, 0.36, 0.8, 0.36)
    for k, c in enumerate((JAUNE, VERT, BLEU)):           # les trois bacs de tri, couvercle entrouvert
        x, y = 0.2 + k * 1.2, -2.0
        f.boite(c, x, y, 0.12, 0.95, 0.9, 1.15)
        f.boite(c, x, y + 0.06, 1.27, 1.05, 1.0, 0.14, rx=0.16)
        disque(f, BLANC, x, y - 0.46, 0.75, 0.24, 0.06, n=8)
        for s in (-1, 1):
            f.cyl(NOIR, x + s * 0.4, y + 0.4, 0.16, 0.16, 0.1, n=6, ry=pi / 2)
    f.boite('#D9B36A', 0.2, -2.9, 0, 0.5, 0.36, 0.5)      # un carton, une bouteille : à trier
    f.cyl(VERT, 1.5, -2.9, 0, 0.13, 0.42, n=6)
    f.cyl(VERT, 1.5, -2.9, 0.42, 0.13, 0.22, n=6, r2=0.05)
    ax, ay = -2.9, -1.7                                   # un jeune arbre qu'on vient de planter, et la bêche
    f.sphere('#8A5A3A', ax, ay, 0.02, 0.6, sub=0, ez=0.35)
    f.cyl(BOIS_F, ax, ay, 0, 0.08, 1.4, n=5)
    f.sphere(herbe, ax, ay, 1.75, 0.6, sub=1)
    f.boite(BOIS_F, ax + 0.26, ay, 0, 0.06, 0.06, 1.2)
    f.boite(BOIS, ax + 1.0, ay - 0.3, 0, 0.07, 0.07, 1.3, ry=0.2)
    f.boite(GRIS, ax + 0.87, ay - 0.3, -0.05, 0.3, 0.05, 0.4, ry=0.2)
    p = Forme()
    for k in range(3):
        a = k * 2 * pi / 3
        p.boite(BLANC, 1.1 * sin(a), 0, 1.1 * cos(a) - 1.0, 0.3, 0.07, 2.0, ry=a)
    p.sphere(VERT, 0, 0, 0, 0.26, sub=1)
    return [('fumee_gardiens', None, (mx - 1.2, my + 0.5, 3.4)), ('tourne_gardiens', p, (ex, ey - 0.68, 5.68), {'axe': 'z', 'vitesse': 1.3})]


def chinois(f):
    rouge, tuile, py = ROUGE_VIF, '#2F8F6B', 1.1
    f.boite(PIERRE, 0, py, 0, 4.6, 4.0, 0.4)              # la pagode : trois étages rouges, des toits verts aux coins relevés
    f.boite('#B5ADA0', 0, py - 2.2, 0, 1.6, 0.5, 0.2)
    z = 0.4
    etages = ((3.0, 1.5), (2.2, 1.2), (1.5, 1.0))
    for i, (l, h) in enumerate(etages):
        f.boite(rouge, 0, py, z, l, l, h)
        z += h
        suivant = etages[i + 1][0] if i < 2 else 0.0
        lt = l + 1.5
        f.pyramide(tuile, 0, py, z, lt, lt, 0.75, r2=(suivant + 0.1) / lt * math.sqrt(0.5))
        f.boite(OR, 0, py, z - 0.1, l + 0.5, l + 0.5, 0.1)
        for sx in (-1, 1):
            for sy in (-1, 1):
                f.cyl(OR, sx * (lt / 2 - 0.04), py + sy * (lt / 2 - 0.04), z - 0.02, 0.13, 0.5, n=4, r2=0.0)
        if i == 0:
            f.boite(BOIS_F, 0, py - l / 2 - 0.03, 0.4, 0.9, 0.1, 1.2)
            disque(f, OR, 0, py - l / 2 - 0.07, 1.6, 0.45, 0.08, n=10)
            for sx in (-1, 1):
                f.vitre(sx * 1.0, py - l / 2 - 0.03, 0.9, 0.5, 0.6)
        else:
            f.vitre(0, py - l / 2 - 0.03, z - h + 0.3, 0.6, 0.5)
        z += 0.75
    f.cyl(OR, 0, py, z, 0.14, 0.8, n=6, r2=0.03)
    f.sphere(OR, 0, py, z + 0.2, 0.2, sub=1)
    for sx in (-1, 1):                                    # deux lanternes, allumées la nuit
        f.boite(NOIR, sx * 2.05, py - 2.05, 1.5, 0.03, 0.03, 0.45)
        f.sphere(rouge, sx * 2.05, py - 2.05, 1.3, 0.24, sub=1, ez=1.2, vitre=True)
        f.cyl(OR, sx * 2.05, py - 2.05, 1.0, 0.1, 0.08, n=6)
    ax, ay = -2.2, -2.2                                   # le panda, assis, son grand pinceau à la patte
    f.sphere(BLANC, ax, ay, 0.8, 0.78, sub=2, ez=1.05)
    f.sphere(BLANC, ax, ay - 0.05, 1.9, 0.6, sub=2)
    for s in (-1, 1):
        f.sphere(NOIR, ax + s * 0.44, ay, 2.38, 0.22, sub=1)
        f.sphere(NOIR, ax + s * 0.23, ay - 0.5, 1.98, 0.15, sub=1, ey=0.5, ez=1.25, rz=s * 0.2)
        f.sphere(BLANC, ax + s * 0.22, ay - 0.57, 2.0, 0.05, sub=0)
        f.sphere(NOIR, ax + s * 0.52, ay - 0.6, 0.32, 0.32, sub=1, ey=1.2)
        f.sphere(NOIR, ax + s * 0.72, ay - 0.25, 1.15, 0.26, sub=1, ez=1.5)
    f.sphere(NOIR, ax, ay - 0.6, 1.8, 0.08, sub=0)
    bx, by = ax + 0.95, ay - 0.35
    f.tube('#C9A66B', (bx, by, 0.75), (bx + 0.25, by, 3.0), 0.09, n=6)
    f.tube(OR, (bx - 0.02, by, 0.6), (bx, by, 0.8), 0.13, n=6)
    f.tube(NOIR, (bx - 0.07, by, 0.12), (bx - 0.02, by, 0.62), 0.03, 0.17, n=6)
    f.sphere(ROUGE, bx + 0.26, by, 3.05, 0.1, sub=0)
    tx, ty = 2.2, -2.0                                    # le rouleau : le caractère 中, tracé à l'encre
    f.boite('#FFF6DC', tx, ty, 0.3, 1.7, 0.08, 2.3)
    for z in (0.22, 2.56):
        f.cyl(BOIS_F, tx, ty, z - 0.05, 0.09, 2.0, n=6, ry=pi / 2)
        f.sphere(rouge, tx - 1.0, ty, z + 0.95, 0.12, sub=0)
        f.sphere(rouge, tx + 1.0, ty, z + 0.95, 0.12, sub=0)
    e = ty - 0.06
    f.boite(NOIR, tx, e, 0.62, 0.17, 0.05, 1.7)
    f.boite(NOIR, tx, e, 1.72, 1.1, 0.05, 0.16)
    f.boite(NOIR, tx, e, 1.12, 1.1, 0.05, 0.16)
    f.boite(NOIR, tx - 0.5, e, 1.12, 0.16, 0.05, 0.76)
    f.boite(NOIR, tx + 0.5, e, 1.12, 0.16, 0.05, 0.76)
    f.boite(BOIS_F, tx - 0.75, ty + 0.3, 0, 0.1, 0.1, 2.5, rx=-0.2)
    f.boite(BOIS_F, tx + 0.75, ty + 0.3, 0, 0.1, 0.1, 2.5, rx=-0.2)
    return []


def emotions(f):
    def tete(c, x, y, z, r, humeur):
        """Une grosse tête ronde sur son socle, et son visage."""
        f.cyl(CREME, x, y, 0, r * 0.5, z - r * 0.8, n=8, r2=r * 0.62)
        f.sphere(c, x, y, z, r, sub=2)
        av = lambda dx, dz: y - math.sqrt(max(0.0, 1 - dx * dx - dz * dz)) * r    # la surface, devant
        ym = y - 0.86 * r
        if humeur == 'peur':                              # yeux ronds, sourcils en l'air, bouche en O
            for s in (-1, 1):
                f.sphere(BLANC, x + s * 0.36 * r, av(0.36, 0.25) + 0.02, z + 0.25 * r, 0.2 * r, sub=1, ey=0.5)
                f.sphere(NOIR, x + s * 0.36 * r, av(0.36, 0.25) - 0.08 * r, z + 0.25 * r, 0.09 * r, sub=0)
                f.boite(NOIR, x + s * 0.36 * r, av(0.36, 0.56) - 0.03, z + 0.52 * r, 0.3 * r, 0.1 * r, 0.07 * r, ry=s * -0.25)
            f.sphere(NOIR, x, av(0, -0.4) + 0.03, z - 0.4 * r, 0.2 * r, sub=1, ey=0.4, ez=1.25)
            return
        for s in (-1, 1):
            f.sphere(NOIR, x + s * 0.36 * r, av(0.36, 0.22) + 0.02, z + 0.22 * r, 0.13 * r, sub=1, ey=0.5, ez=1.3)
        if humeur == 'joie':                              # grand sourire, joues roses
            f.prisme(NOIR, [(0.52 * r * cos(pi + k * pi / 6), 0.46 * r * sin(pi + k * pi / 6)) for k in range(7)], 0.2 * r, x, ym, z - 0.08 * r)
            f.prisme(ROUGE, [(0.26 * r * cos(pi + k * pi / 4), 0.2 * r * sin(pi + k * pi / 4)) for k in range(5)], 0.2 * r, x, ym - 0.02 * r, z - 0.3 * r)
            for s in (-1, 1):
                f.sphere(ROSE, x + s * 0.62 * r, av(0.62, -0.08) + 0.03, z - 0.08 * r, 0.14 * r, sub=0, ey=0.4)
        elif humeur == 'tristesse':                       # bouche qui tombe, une larme
            f.arc(NOIR, x, ym, z - 0.72 * r, 0.4 * r, 0.5, pi - 0.5, 5, 0.1 * r, 0.2 * r)
            f.sphere('#BFE9FF', x + 0.4 * r, av(0.4, -0.1) - 0.02, z - 0.08 * r, 0.11 * r, sub=0, ez=1.5)
            for s in (-1, 1):
                f.boite(NOIR, x + s * 0.36 * r, av(0.36, 0.5) - 0.03, z + 0.46 * r, 0.3 * r, 0.1 * r, 0.07 * r, ry=s * -0.4)
        else:                                             # colère : sourcils froncés, bouche serrée
            f.arc(NOIR, x, ym, z - 0.66 * r, 0.34 * r, 0.6, pi - 0.6, 4, 0.1 * r, 0.2 * r)
            for s in (-1, 1):
                f.boite(NOIR, x + s * 0.34 * r, av(0.34, 0.46) - 0.04, z + 0.42 * r, 0.42 * r, 0.12 * r, 0.1 * r, ry=s * 0.5)

    f.cyl('#F3C7D6', 0, 0, 0, 4.0, 0.1, n=14)             # une place ronde, rose
    tete(JAUNE, 0, 1.2, 3.0, 1.45, 'joie')
    tete(BLEU, -2.45, -0.3, 1.6, 1.1, 'tristesse')
    tete(ROUGE, 2.45, -0.3, 1.6, 1.1, 'colere')
    tete(VIOLET, 0, -2.2, 1.15, 0.9, 'peur')
    for s in (-1, 1):                                     # un cœur de chaque côté
        hx = s * 1.75
        for t in (-1, 1):
            f.sphere(ROSE, hx + t * 0.2, -3.2, 0.74, 0.27, sub=1, ey=0.6)
        f.cyl(ROSE, hx, -3.2, 0.14, 0.0, 0.56, n=8, r2=0.42, ey=0.42)
        f.cyl(PIERRE, hx, -3.2, 0, 0.12, 0.2, n=5)
    return []


def formes(f):
    mx, my = -1.1, 1.3
    f.maison(BLANC, ORANGE, 3.8, 2.6, 2.3, 1.2, x=mx, y=my)   # l'atelier : rond, carré, triangle sur le toit
    disque(f, ROUGE, mx - 1.25, my, 4.15, 0.62, 0.3, n=14)
    f.boite(BLEU, mx, my, 3.55, 1.1, 0.3, 1.1)
    f.prisme(JAUNE, [(-0.65, 0), (0.65, 0), (0, 1.15)], 0.3, mx + 1.3, my, 3.55)
    bx, by, bz, incl = 2.1, -1.2, 1.85, -0.38             # le grand tangram, sur son plateau penché
    f.boite(BOIS, bx, by + 0.08 * cos(incl), bz - 1.6 + 0.02, 3.2, 0.12, 3.2, rx=incl)
    for s in (-1, 1):
        f.boite(BOIS_F, bx + s * 1.2, by + 0.75, 0, 0.12, 0.12, 2.6, rx=0.3)
    pieces = [(ROUGE, [(0, 0), (2, 2), (0, 4)]), (BLEU, [(0, 4), (2, 2), (4, 4)]), (VIOLET, [(4, 4), (3, 3), (4, 2)]),
              (JAUNE, [(2, 2), (3, 1), (4, 2), (3, 3)]), (ROSE, [(2, 2), (1, 1), (3, 1)]),
              (VERT, [(0, 0), (2, 0), (3, 1), (1, 1)]), (ORANGE, [(2, 0), (4, 0), (4, 2)])]
    k = 0.7
    for c, pts in pieces:
        gx, gz = sum(p[0] for p in pts) / len(pts), sum(p[1] for p in pts) / len(pts)
        pts = [((gx + (x - gx) * 0.93 - 2) * k, (gz + (z - gz) * 0.93 - 2) * k) for x, z in pts]
        f.prisme(c, pts, 0.16, bx, by - 0.06, bz, rx=incl)
    rx_, ry_ = -2.6, -1.9                                 # une fusée faite de formes
    f.boite(PIERRE, rx_, ry_, 0, 1.9, 0.8, 0.2)
    f.boite(BLEU, rx_, ry_, 0.75, 0.95, 0.34, 1.5)
    f.prisme(ROUGE, [(-0.6, 0), (0.6, 0), (0, 0.95)], 0.34, rx_, ry_, 2.25)
    for s in (-1, 1):
        f.prisme(JAUNE, [(0, 0), (s * 0.6, 0), (0, 0.8)], 0.34, rx_ + s * 0.475, ry_, 0.75)
    disque(f, BLANC, rx_, ry_ - 0.18, 1.7, 0.27, 0.08, n=10)
    f.prisme(ORANGE, [(-0.3, 0.55), (0, 0), (0.3, 0.55)], 0.3, rx_, ry_, 0.2, vitre=True)
    f.boite(VERT, 0.2, -2.7, 0, 0.7, 0.7, 0.7, rz=0.3)   # un cube, une boule, un cône : les solides
    f.sphere(ROUGE, 0.95, -3.0, 0.36, 0.36, sub=2)
    f.cyl(VIOLET, -0.6, -2.9, 0, 0.36, 0.8, n=10, r2=0.0)
    return []


def safari(f):
    girafe, tache, eleph = '#F2C14E', '#A8672E', '#9AA1AD'
    ax, ay = -2.6, 2.2                                    # l'acacia, large et plat
    f.tube(BOIS_F, (ax, ay, 0), (ax + 0.2, ay, 2.0), 0.3, 0.22, n=6)
    f.tube(BOIS_F, (ax + 0.2, ay, 1.9), (ax - 0.9, ay + 0.2, 3.3), 0.18, 0.1, n=5)
    f.tube(BOIS_F, (ax + 0.2, ay, 1.9), (ax + 1.2, ay - 0.1, 3.5), 0.18, 0.1, n=5)
    f.sphere('#7DAE4B', ax - 1.0, ay + 0.2, 3.5, 1.5, sub=1, ez=0.3)
    f.sphere('#8CBF55', ax + 1.2, ay - 0.1, 3.8, 1.9, sub=1, ez=0.28)
    f.sphere('#7DAE4B', ax + 0.1, ay + 0.6, 4.2, 1.2, sub=1, ez=0.3)
    gx, gy = 1.9, 1.9                                     # la girafe, de profil
    f.sphere(girafe, gx, gy, 2.55, 0.72, sub=1, ex=1.5, ez=0.9)
    for dx in (-0.7, 0.7):
        for dy in (-0.3, 0.3):
            f.cyl(girafe, gx + dx, gy + dy, 0.12, 0.13, 2.2, n=5, r2=0.17)
            f.cyl(tache, gx + dx, gy + dy, 0, 0.15, 0.16, n=5)
    cou = [(gx - 0.75, gy, 2.8), (gx - 1.2, gy, 4.0), (gx - 1.5, gy, 5.2)]
    f.tube(girafe, cou[0], cou[1], 0.36, 0.28, n=6)
    f.tube(girafe, cou[1], cou[2], 0.28, 0.2, n=6)
    f.sphere(girafe, gx - 1.72, gy, 5.38, 0.3, sub=1, ex=1.7, ez=0.9)
    f.sphere('#FFF1C9', gx - 2.12, gy, 5.3, 0.2, sub=0, ex=1.2)
    for s in (-1, 1):
        f.cyl(tache, gx - 1.5, gy + s * 0.12, 5.6, 0.05, 0.3, n=4)
        f.sphere(tache, gx - 1.5, gy + s * 0.12, 5.92, 0.08, sub=0)
        f.sphere(girafe, gx - 1.32, gy + s * 0.3, 5.5, 0.13, sub=0, ey=1.6)
        f.sphere(NOIR, gx - 1.9, gy + s * 0.26, 5.46, 0.06, sub=0)
        for x, z, r in ((0.4, 2.8, 0.26), (-0.3, 2.5, 0.3), (0.75, 2.35, 0.2)):
            f.sphere(tache, gx + x, gy + s * 0.56, z, r, sub=0, ey=0.45)
    for t, r in ((0.2, 0.2), (0.5, 0.18), (0.8, 0.14)):
        p = [cou[0][i] + (cou[2][i] - cou[0][i]) * t for i in range(3)]
        for s in (-1, 1):
            f.sphere(tache, p[0] + 0.03, gy + s * (0.34 - t * 0.14), p[2], r, sub=0, ey=0.45)
    f.tube(girafe, (gx + 1.0, gy, 2.8), (gx + 1.35, gy, 1.7), 0.06, n=4)
    f.sphere(tache, gx + 1.37, gy, 1.6, 0.12, sub=0)
    ex, ey = -2.3, -1.6                                   # l'éléphant
    f.sphere(eleph, ex, ey, 1.4, 1.0, sub=1, ex=1.3, ez=0.95)
    for dx in (-0.7, 0.65):
        for dy in (-0.45, 0.45):
            f.cyl(eleph, ex + dx, ey + dy, 0, 0.3, 1.1, n=6)
            f.cyl(BLANC, ex + dx, ey + dy, 0, 0.32, 0.1, n=6)
    f.sphere(eleph, ex + 1.35, ey, 1.85, 0.68, sub=1)
    for s in (-1, 1):
        f.sphere('#B6BCC6', ex + 1.05, ey + s * 0.75, 1.95, 0.62, sub=1, ex=0.3, ez=1.15, rz=s * 0.45)
        f.sphere(NOIR, ex + 1.88, ey + s * 0.33, 2.0, 0.07, sub=0)
        f.tube(BLANC, (ex + 1.75, ey + s * 0.3, 1.55), (ex + 2.3, ey + s * 0.34, 1.35), 0.09, 0.03, n=5)
    trompe = [(ex + 1.85, ey, 1.75), (ex + 2.25, ey, 1.2), (ex + 2.3, ey, 0.6), (ex + 2.65, ey, 0.4)]
    for i in range(3):
        f.tube(eleph, trompe[i], trompe[i + 1], 0.27 - i * 0.06, 0.21 - i * 0.06, n=6)
    f.tube(eleph, (ex - 1.2, ey, 1.6), (ex - 1.5, ey, 0.9), 0.05, n=4)
    jx, jy, kaki = 1.6, -2.0, '#C9A557'                   # la jeep du safari
    f.boite(kaki, jx, jy, 0.5, 3.2, 1.6, 0.62)
    f.boite(kaki, jx + 1.05, jy, 1.12, 1.1, 1.5, 0.26)
    f.boite('#A8873F', jx - 0.55, jy, 1.12, 2.0, 1.6, 0.1)
    f.boite(NOIR, jx + 1.65, jy, 0.6, 0.12, 1.2, 0.36)
    f.vitre(jx + 0.5, jy, 1.45, 1.3, 0.55, rz=pi / 2)
    for s in (-1, 1):
        f.sphere('#FFE9A8', jx + 1.62, jy + s * 0.55, 1.05, 0.15, sub=0, vitre=True)
        for x in (-1.0, 1.0):
            f.cyl(NOIR, jx + x, jy + s * 0.75, 0.5, 0.5, 0.3, n=10, rx=pi / 2)
            f.cyl(kaki, jx + x, jy + s * 0.9, 0.5, 0.2, 0.06, n=6, rx=pi / 2)
        f.boite('#6B4A2B', jx - 0.4, jy + s * 0.4, 1.22, 0.5, 0.5, 0.5)
        for x in (-1.5, 0.4):
            f.boite(NOIR, jx + x, jy + s * 0.74, 1.22, 0.08, 0.08, 1.1)
        f.boite(NOIR, jx - 0.55, jy + s * 0.74, 2.3, 2.0, 0.08, 0.08)
    for x in (-1.5, 0.4):
        f.boite(NOIR, jx + x, jy, 2.3, 0.08, 1.56, 0.08)
    f.boite('#F3E3BF', jx - 0.55, jy, 2.38, 2.1, 1.7, 0.08)
    f.cyl(NOIR, jx - 1.75, jy, 0.6, 0.46, 0.26, n=10, ry=pi / 2)
    for x, y, h in ((0.2, 0.2, 0.9), (3.4, 0.2, 0.8), (-4.0, 0.4, 0.75), (-0.2, -3.3, 0.6)):   # herbes hautes
        for k in range(3):
            f.cyl('#C9B24F', x + k * 0.16, y + (k % 2) * 0.14, 0, 0.09, h * (1 - 0.15 * k), n=3, r2=0.0)
    f.sphere('#B98B5E', 3.7, 2.6, 0.3, 0.7, sub=0, ez=1.5)   # une termitière
    return []


def ecriture(f):
    ay = 1.5                                              # l'ardoise géante, lignée comme un cahier
    for x in (-2.0, 2.0):
        f.boite(BOIS_F, x, ay + 0.35, 0, 0.18, 0.18, 3.4, rx=0.1)
    f.boite(BOIS, 0, ay, 0.7, 5.2, 0.24, 3.2)
    f.boite('#2F4A3F', 0, ay - 0.1, 0.92, 4.76, 0.1, 2.76)
    for z in (1.45, 2.3, 3.15):
        f.boite('#7FB09B', 0, ay - 0.15, z, 4.5, 0.03, 0.04)
    f.texte(BLANC, 'abc', -0.4, ay - 0.2, 1.45, 2.1, ep=0.14, gras=0.04)
    f.boite(BOIS, 0, ay - 0.3, 0.62, 5.2, 0.4, 0.1)       # la tablette : craies et éponge
    for k, c in enumerate((BLANC, ROSE, JAUNE)):
        f.boite(c, -1.6 + k * 0.5, ay - 0.36, 0.72, 0.36, 0.1, 0.1)
    f.boite(BLEU, 1.5, ay - 0.36, 0.72, 0.5, 0.26, 0.2)
    cx, cy = 0.5, -1.9                                    # le cahier ouvert, ses lignes et sa marge
    f.boite(ROUGE, cx, cy, 0, 3.5, 2.3, 0.1)
    for s in (-1, 1):
        f.boite(BLANC, cx + s * 0.85, cy, 0.14, 1.66, 2.1, 0.1, ry=s * 0.14)
        for k in range(5):
            f.boite('#8FB8E8', cx + s * 0.85, cy - 0.75 + k * 0.38, 0.23, 1.5, 0.05, 0.03, ry=s * 0.14)
        f.boite(ROUGE, cx + s * 0.85 - 0.5, cy, 0.24 + s * 0.07, 0.04, 2.0, 0.03)
    d = Vector((0.35, 0.2, 1.0)).normalized()             # le crayon géant, la pointe sur le cahier
    p0 = Vector((cx + 0.9, cy + 0.3, 0.3))
    f.tube(NOIR, p0, p0 + d * 0.22, 0.02, 0.09, n=6)
    f.tube('#F0D2A0', p0 + d * 0.22, p0 + d * 0.85, 0.09, 0.3, n=6)
    f.tube(JAUNE, p0 + d * 0.85, p0 + d * 3.2, 0.3, 0.3, n=6)
    f.tube(GRIS, p0 + d * 3.2, p0 + d * 3.5, 0.32, 0.32, n=6)
    f.tube(ROSE, p0 + d * 3.5, p0 + d * 3.85, 0.3, 0.3, n=6)
    ex, ey = -2.7, -1.6                                   # l'encrier et sa plume
    f.cyl('#2B3A67', ex, ey, 0, 0.55, 0.6, n=8, r2=0.45)
    f.cyl('#2B3A67', ex, ey, 0.6, 0.3, 0.2, n=8)
    f.cyl(OR, ex, ey, 0.8, 0.34, 0.08, n=8)
    plume = [(ex, ey, 0.7), (ex - 0.25, ey + 0.1, 1.6), (ex - 0.7, ey + 0.2, 2.5), (ex - 1.3, ey + 0.3, 3.2)]
    f.tube('#F3E3BF', plume[0], plume[1], 0.04, n=4)
    f.ruban(BLANC, plume[1:] + [(ex - 1.7, ey + 0.35, 3.5)], (0.2, 0.7, 0.6, 0.1), ep=0.08)
    f.ruban(BLEU, [(ex - 0.72, ey + 0.14, 2.52), (ex - 1.3, ey + 0.24, 3.22), (ex - 1.7, ey + 0.29, 3.52)], (0.3, 0.26, 0.06), ep=0.05)
    return []


def rivage(a):
    """Distance du centre au rivage dans la direction a (radians). La page lit les mêmes nombres dans « plan »."""
    return RIVAGE[0] + RIVAGE[1] * sin(3 * a + 1) + RIVAGE[2] * sin(5 * a + 2.3)


def cote(angle, retrait=8.5):
    """Distance au centre d'un lieu du bord de mer : à `retrait` du rivage."""
    return round(rivage(radians(angle)) - retrait, 1)


def place(angle, r):
    a = radians(angle)
    return r * cos(a), r * sin(a)


RIVAGE = (54.0, 2.6, 1.8)

# nom du lieu, angle sur l'île (degrés), distance au centre, rayon du terre-plein, modèle.
# Trois anneaux : autour de la voie ferrée (distance 21 à 27), au milieu (30 à 35), et le bord de mer (cote(angle)).
# Les quartiers se suivent autour de l'île : nombres de 205° à 350°, sciences de 350° à 85°, lettres de 85° à 140°,
# musique de 140° à 170°, monde de 170° à 205°.
LIEUX = [
    ('horloge', 270, 25, 3.6, horloge), ('marche', 250, 31, 4.8, marche), ('patisserie', 290, 31, 4.0, patisserie),
    ('gare', 235, 21.2, 4.6, gare), ('traineau', 215, 30, 4.2, traineau), ('flocons', 232, 33, 4.2, flocons),
    ('circuits', 310, 25, 4.2, circuits), ('codes', 325, 32, 3.6, codes), ('cubes', 270, 35, 3.6, cubes),
    ('pont', 350, round(rivage(radians(350)) + 3.6, 1), 0, pont), ('phare', 350, round(rivage(radians(350)) + 14.6, 1), 4.0, phare),
    ('musee', 10, 27, 4.6, musee),
    ('dinos', 30, 34, 4.6, dinos), ('corps', 45, 25, 4.0, corps), ('couleurs', 65, 32, 4.6, couleurs),
    ('foret', 78, 22.5, 3.8, foret), ('observatoire', 270, 0, 3.0, observatoire), ('ecole', 100, 30, 4.4, ecole),
    ('poste', 122, 24.5, 4.0, poste), ('port', 125, round(rivage(radians(125)) - 3, 1), 3.6, port), ('kiosque', 150, 30, 3.8, kiosque),
    ('piano', 168, 23.5, 4.0, piano), ('ballon', 185, 32, 4.2, ballon), ('avent', 198, 24, 3.8, avent),
    ('moulin', 340, 24, 3.4, moulin),
    # le bord de mer
    ('lumiere', 5, cote(5), 4.4, lumiere), ('volcan', 21, cote(21), 6.2, volcan), ('meteo', 37, cote(37), 4.2, meteo),
    ('potager', 50.5, cote(50.5), 4.6, potager), ('gardiens', 64, cote(64), 4.4, gardiens),
    ('ecriture', 89.5, cote(89.5), 4.2, ecriture), ('chinois', 103, cote(103), 4.2, chinois), ('anglais', 115.5, cote(115.5), 4.4, anglais),
    ('histoire', 176.5, cote(176.5), 4.2, histoire), ('emotions', 190, cote(190), 4.2, emotions), ('safari', 204, cote(204), 5.0, safari),
    ('echecs', 230.5, cote(230.5), 4.6, echecs), ('robot', 257, cote(257), 4.4, robot),
    ('engrenages', 270, cote(270), 4.2, engrenages), ('formes', 297, cote(297), 4.4, formes),
]

# Les emplacements libres : un terre-plein pavé, un panneau à la couleur du quartier, et rien d'autre.
# Pour y installer un jeu : écrire le modèle du lieu ci-dessus, déplacer la ligne dans LIEUX (nom, angle, distance,
# rayon, modèle), ajouter le lieu dans jeux.js (« lieux » et le jeu), puis relancer modeliser_ile.py.
# angle, distance au centre, rayon du terre-plein, quartier
LIBRES = [
    (47, 35.5, 4.0, 'sciences'), (77, cote(77), 4.0, 'sciences'), (139, cote(139), 4.0, 'lettres'), (134, 33.5, 4.0, 'lettres'),
    (151.5, cote(151.5), 4.0, 'musique'), (167.5, 33.5, 4.0, 'musique'), (164, cote(164), 4.0, 'monde'),
    (218, cote(218), 4.0, 'monde'), (244, cote(244), 4.0, 'nombres'), (283, cote(283), 4.0, 'nombres'),
    (308, 35.5, 4.0, 'nombres'), (322, cote(322), 4.0, 'nombres'), (335, cote(335), 4.0, 'nombres'),
]
QUARTIERS = {'nombres': '#F28C38', 'sciences': '#3FA66B', 'lettres': '#4A90D9', 'musique': '#C65FB0', 'monde': '#E2574C'}

# Le sol d'un terre-plein : pavé clair par défaut ; ici, les lieux qui en veulent un autre (None : l'herbe reste).
SOLS = {'observatoire': None, 'foret': None, 'potager': None, 'dinos': '#F6E4A6', 'safari': '#E8CF86', 'volcan': '#6E5F5A',
        'echecs': '#D9E6C3'}
