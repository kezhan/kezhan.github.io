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


def sentier(f):      # trois îlots flottants de plus en plus hauts, des cristaux entre eux et un drapeau au bout
    for x, y, z, r in ((-3.0, 0.4, 1.5, 1.55), (0.2, -0.5, 2.9, 1.45), (3.1, 0.5, 4.5, 1.6)):
        f.cyl('#7CC65A', x, y, z, r, 0.45, n=14)
        f.cyl('#B08A68', x, y, z - 0.75, r * 0.62, 0.75, n=10, r2=r * 0.95)
        f.cyl('#9A7457', x, y, z - 1.55, 0.12, 0.8, n=8, r2=r * 0.62)
    for x, y, z in ((-3.7, 0.9, 1.95), (0.7, 0.2, 3.35)):
        f.cyl(BOIS, x, y, z, 0.14, 0.6, n=7)
        f.sphere('#5FB04A', x, y, z + 1.0, 0.62, sub=2)
    for x, y, z in ((-1.4, -0.3, 4.0), (1.7, -0.2, 5.5), (-2.7, -0.4, 3.1)):
        f.cyl(JAUNE, x, y, z, 0.05, 0.45, n=6, r2=0.32)
        f.cyl(JAUNE, x, y, z + 0.45, 0.32, 0.45, n=6, r2=0.05)
    f.cyl(BLANC, 3.6, 0.9, 4.95, 0.07, 2.3, n=7)
    f.boite(ROUGE, 3.02, 0.9, 6.45, 1.1, 0.08, 0.7)
    f.boite(BOIS, 2.6, 0.3, 4.95, 0.95, 0.65, 0.6)
    f.boite(JAUNE, 2.6, -0.04, 5.15, 0.22, 0.08, 0.26)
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


def langues(f):
    """L'école des trois langues, et du chinois : une porte par langue, sa couleur et son drapeau ; les amis attendent devant."""
    creme, py = '#FFF3DC', 0.9
    portes = (('#D8483E', -2.1), ('#E0A02E', -0.7), ('#7C55C9', 0.7), ('#2F9E77', 2.1))
    f.boite(PIERRE, 0, py, 0, 6.0, 3.0, 0.3)
    f.boite(creme, 0, py, 0.3, 5.6, 2.6, 2.0)
    for c, x in portes:                                   # quatre portes, quatre pans de toit
        f.boite(c, x, py, 2.3, 1.4, 3.1, 0.16)
        f.pyramide(c, x, py, 2.46, 1.4, 3.1, 1.0, r2=0.1)
        f.boite(c, x, py - 1.34, 0.3, 0.76, 0.1, 1.15)
        disque(f, c, x, py - 1.34, 1.45, 0.38, 0.1, n=12)
        f.vitre(x, py - 1.4, 1.4, 0.4, 0.26)
        f.sphere(OR, x + 0.24, py - 1.42, 0.85, 0.06, sub=0)
    f.boite(creme, 0, py + 0.2, 2.3, 1.3, 1.3, 2.2)       # le clocher et sa cloche
    disque(f, BLANC, 0, py - 0.48, 3.85, 0.42, 0.08, n=14)
    f.boite(NOIR, 0, py - 0.55, 3.85, 0.06, 0.05, 0.3)
    f.boite(NOIR, 0.1, py - 0.55, 3.82, 0.24, 0.05, 0.06)
    f.pyramide(BLEU, 0, py + 0.2, 4.5, 1.8, 1.8, 1.1, r2=0.04)
    f.cyl(OR, 0, py + 0.2, 5.5, 0.06, 0.7, n=6)
    bandes = ((('#ED2939', BLANC, '#00A1DE'), -2.95), ((NOIR, '#DD0000', '#FFCE00'), -1.75), (None, 1.75), (('#DE2910',), 2.95))
    for b, x in bandes:                                   # quatre mâts : Luxembourg, Allemagne, Royaume-Uni, Chine
        y, z, l, h = py + 1.9, 3.5, 1.0, 0.66
        f.cyl(BLANC, x - l / 2, y, 0, 0.06, z + h + 0.12, n=6)
        f.sphere(OR, x - l / 2, y, z + h + 0.16, 0.1, sub=0)
        if b:
            for k, c in enumerate(b):
                f.boite(c, x, y, z + h * (len(b) - 1 - k) / len(b), l, 0.06, h / len(b))
            if len(b) == 1:
                disque(f, '#FFDE00', x - 0.27, y - 0.04, z + 0.44, 0.14, 0.04, n=5)
                for dx, dz in ((-0.06, 0.58), (0.04, 0.48), (0.04, 0.34), (-0.06, 0.24)):
                    disque(f, '#FFDE00', x + dx, y - 0.04, z + dz, 0.045, 0.04, n=5)
        else:
            f.boite('#012169', x, y, z, l, 0.05, h)
            f.boite(BLANC, x, y, z + h / 2 - 0.11, l, 0.08, 0.22)
            f.boite(BLANC, x, y, z, 0.22, 0.08, h)
            f.boite('#C8102E', x, y, z + h / 2 - 0.06, l, 0.11, 0.12)
            f.boite('#C8102E', x, y, z, 0.12, 0.11, h)
    amis = ((-2.25, '#F0A23A', '#FFE3AE'), (-0.75, '#8A5A3A', '#E3BE93'), (0.75, '#8B62D6', '#E9DCFF'), (2.25, '#3FA66B', '#F3E3A0'))
    for i, (x, c, clair) in enumerate(amis):              # le lion, l'ours, l'ami violet et le petit dragon, assis en rang
        y, fonce = -1.75, c
        f.sphere(c, x, y, 0.45, 0.42, sub=1, ez=1.1)
        f.sphere(clair, x, y - 0.24, 0.42, 0.27, sub=1, ez=1.15)
        if i == 0:                                        # la crinière en flammes
            for k in range(9):
                a = k * 2 * pi / 9
                f.sphere('#D8432B', x + 0.43 * cos(a), y + 0.12, 1.18 + 0.43 * sin(a), 0.2, sub=1)
        if i == 3:                                        # la crête et la queue du dragon
            for dy, dz in ((-0.1, 1.66), (0.2, 1.55), (0.38, 1.3), (0.42, 0.95)):
                f.sphere('#D8432B', x, y + dy, dz, 0.14, sub=1, ex=0.5, ez=1.3)
            f.tube(c, (x + 0.2, y + 0.3, 0.2), (x + 0.75, y + 0.3, 0.25), 0.14, n=6)
            f.sphere('#D8432B', x + 0.85, y + 0.3, 0.36, 0.17, sub=1)
        f.sphere(c, x, y - 0.02, 1.18, 0.44, sub=2)
        f.sphere(clair, x, y - 0.36, 1.06, 0.19, sub=1, ez=0.75)
        f.sphere(NOIR, x, y - 0.55, 1.12, 0.06, sub=0)
        for s in (-1, 1):
            if i == 2:
                f.sphere(c, x + s * 0.46, y + 0.05, 1.62, 0.17, sub=1, ez=2.2, ex=0.8)
                f.sphere('#F3B6E8', x + s * 0.46, y - 0.08, 1.62, 0.1, sub=1, ez=2.0, ex=0.8)
            elif i == 3:                                  # deux cornes dorées, deux moustaches
                f.cyl(OR, x + s * 0.24, y + 0.02, 1.48, 0.09, 0.5, n=6, r2=0.02)
                f.sphere('#D8432B', x + s * 0.43, y + 0.1, 1.42, 0.15, sub=1, ez=1.4)
                f.tube(OR, (x + s * 0.14, y - 0.48, 1.03), (x + s * 0.5, y - 0.5, 0.86), 0.025, n=4)
            else:
                f.sphere(fonce, x + s * 0.33, y, 1.55, 0.15, sub=1)
            f.sphere(NOIR, x + s * 0.17, y - 0.44, 1.27, 0.05, sub=0)
            f.sphere(fonce, x + s * 0.26, y - 0.4, 0.14, 0.15, sub=1, ey=1.2)
            f.sphere(fonce, x + s * 0.4, y - 0.12, 0.62, 0.13, sub=1, ez=1.4)
    f.cyl(BOIS_F, 3.75, -0.9, 0, 0.08, 1.5, n=6)          # à côté, sur un piquet : deux bulles dos à dos, on parle
    f.sphere(OR, 3.75, -0.9, 1.5, 0.12, sub=0)
    b = Forme()
    for s, c in ((1, BLANC), (-1, JAUNE)):
        b.sphere(c, s * 0.42, s * 0.16, 0.1 * s, 0.78, sub=2, ey=0.3, ez=0.72)
        b.cyl(c, s * 0.78, s * 0.16, -0.95 + 0.1 * s, 0.03, 0.55, n=5, r2=0.2)
        for k in (-1, 0, 1):
            for cote_ in (-1, 1):
                b.sphere(BLEU if s > 0 else ROUGE, s * 0.42 + k * 0.3, s * 0.16 + cote_ * 0.21, 0.1 * s, 0.1, sub=0)
    return [('tourne_langues', b, (3.75, -0.9, 2.55), {'axe': 'y', 'vitesse': 0.5})]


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


def cintre(f, c, cx, cy, cz, rayon, a0, a1, n, ep, larg):
    """Arc de cercle debout (plan xz), fait de n pavés qui suivent bien la courbe : arches, anses, anneaux, aimant."""
    for i in range(n):
        a = a0 + (a1 - a0) * (i + 0.5) / n
        pas = abs(a1 - a0) / n * (rayon + ep / 2) * 1.02
        f.boite(c, cx + rayon * cos(a), cy, cz + rayon * sin(a) - ep / 2, pas, larg, ep, ry=pi / 2 - a)


def roue(f, x, y, z, r, ep=0.16, c=NOIR, moyeu=GRIS, n=10):
    """Roue debout dont l'axe suit x, centrée en x, y, z, avec son moyeu des deux côtés."""
    f.cyl(c, x, y, z - ep / 2, r, ep, n=n, ry=pi / 2)
    f.cyl(moyeu, x, y, z - ep / 2 - 0.03, r * 0.45, ep + 0.06, n=6, ry=pi / 2)


def panneau(f, x, y, h=2.0):
    """Le mât d'un panneau, planté en x, y."""
    f.cyl(GRIS, x, y, 0.2, 0.06, h - 0.2, n=5)


def route(f):
    bitume, trottoir, peau = '#4E5361', '#D8D0BE', '#F2C9A0'
    f.boite(bitume, 0, 0, 0, 6.9, 2.3, 0.1)               # deux rues qui se croisent
    f.boite(bitume, 0, 0, 0, 2.3, 6.9, 0.1)
    for sx in (-1, 1):                                    # quatre coins de trottoir
        for sy in (-1, 1):
            f.boite(trottoir, sx * 2.2, sy * 2.2, 0, 2.1, 2.1, 0.22)
    for d in (1.75, 2.75):                                # la ligne du milieu, en pointillés
        f.boite(BLANC, d, 0, 0.1, 0.5, 0.1, 0.02)
        f.boite(BLANC, 0, d, 0.1, 0.1, 0.5, 0.02)
    for k in range(5):                                    # deux passages piétons
        f.boite(BLANC, (k - 2) * 0.44, -2.0, 0.1, 0.26, 1.1, 0.025)
        f.boite(BLANC, -2.0, (k - 2) * 0.44, 0.1, 1.1, 0.26, 0.025)
    x, y = 1.5, -1.5                                      # le feu tricolore, et son petit feu pour les piétons
    f.cyl(NOIR, x, y, 0.2, 0.09, 2.6, n=6)
    f.cyl(NOIR, x, y, 0.2, 0.22, 0.25, n=6)
    f.boite(NOIR, x, y, 2.7, 0.6, 0.44, 1.6)
    for k, c in enumerate((VERT, JAUNE, ROUGE_VIF)):
        disque(f, c, x, y - 0.23, 3.02 + k * 0.48, 0.19, 0.08, n=8, vitre=(k == 1))
        f.boite(NOIR, x, y - 0.33, 3.22 + k * 0.48, 0.46, 0.22, 0.05)
    f.boite(NOIR, x - 0.02, y - 0.1, 1.45, 0.36, 0.26, 0.7)
    disque(f, ROUGE_VIF, x - 0.02, y - 0.24, 1.96, 0.11, 0.06, n=6)
    disque(f, VERT, x - 0.02, y - 0.24, 1.64, 0.11, 0.06, n=6)
    x, y = -2.75, -1.45                                   # le STOP
    panneau(f, x, y, 2.2)
    f.cyl(BLANC, x, y - 0.07, 2.5 - 0.03, 0.7, 0.06, n=8, rx=pi / 2, ry=pi / 8)
    f.cyl(ROUGE_VIF, x, y - 0.11, 2.5 - 0.03, 0.62, 0.06, n=8, rx=pi / 2, ry=pi / 8)
    f.texte(BLANC, 'STOP', x, y - 0.15, 2.37, 0.36, ep=0.05, gras=0.012)
    x, y = 1.6, 1.6                                       # attention, école : le triangle rouge
    panneau(f, x, y, 1.9)
    f.prisme(ROUGE_VIF, [(-0.66, 0), (0.66, 0), (0, 1.14)], 0.07, x, y - 0.07, 1.7)
    f.prisme(BLANC, [(-0.42, 0.13), (0.42, 0.13), (0, 0.86)], 0.07, x, y - 0.1, 1.7)
    f.boite(NOIR, x, y - 0.13, 2.02, 0.1, 0.05, 0.3)
    f.boite(NOIR, x, y - 0.13, 1.88, 0.1, 0.05, 0.09)
    x, y = -1.6, 1.6                                      # passage pour piétons : le carré bleu
    panneau(f, x, y, 1.9)
    f.boite(BLEU, x, y - 0.07, 1.7, 1.0, 0.07, 1.0)
    f.prisme(BLANC, [(-0.4, 0), (0.4, 0), (0, 0.7)], 0.07, x, y - 0.1, 1.84)
    f.boite(NOIR, x, y - 0.13, 1.9, 0.09, 0.05, 0.28, ry=0.25)
    f.sphere(NOIR, x + 0.05, y - 0.13, 2.27, 0.07, sub=0)
    cx, cy, auto = -0.56, 2.25, '#3F8FD9'                 # une petite auto attend, phares allumés
    f.boite(auto, cx, cy, 0.3, 1.0, 2.0, 0.46)
    f.boite('#DCEBF5', cx, cy + 0.15, 0.76, 0.9, 1.1, 0.42)
    f.boite(auto, cx, cy + 0.15, 1.18, 0.96, 1.16, 0.08)
    f.vitre(cx, cy - 0.41, 0.82, 0.66, 0.28)
    f.boite(NOIR, cx, cy - 1.0, 0.3, 0.9, 0.08, 0.14)
    for s in (-1, 1):
        f.sphere('#FFE9A8', cx + s * 0.32, cy - 1.0, 0.58, 0.11, sub=0, vitre=True)
        for dy in (-0.62, 0.62):
            roue(f, cx + s * 0.48, cy + dy, 0.35, 0.26, 0.14, n=8)
    x, y = -1.65, -2.3                                    # un écolier attend pour traverser, cartable sur le dos
    for s in (-1, 1):
        f.boite('#3F5E9A', x + s * 0.12, y, 0.22, 0.17, 0.2, 0.5)
        f.tube(JAUNE, (x + s * 0.3, y, 1.25), (x + s * 0.42, y - 0.05, 0.8), 0.08, n=4)
        f.sphere(NOIR, x + s * 0.1, y - 0.25, 1.66, 0.04, sub=0)
    f.boite(JAUNE, x, y, 0.72, 0.52, 0.32, 0.62)
    f.sphere(peau, x, y, 1.62, 0.28, sub=1)
    f.sphere(BOIS_F, x, y + 0.06, 1.72, 0.28, sub=1, ez=0.8)
    f.boite(ROUGE, x, y + 0.26, 0.8, 0.42, 0.2, 0.48)
    x, y = 2.55, -2.45                                    # et un vélo, bien rangé sur le trottoir
    for dx in (-0.55, 0.55):
        disque(f, NOIR, x + dx, y, 0.62, 0.4, 0.07, n=10)
        disque(f, '#C9CEDA', x + dx, y, 0.62, 0.29, 0.09, n=8)
    cadre = [(-0.55, 0.62), (-0.18, 1.2), (0.38, 1.2), (0.55, 0.62), (0.02, 0.66)]
    for i, j in ((0, 1), (1, 2), (2, 3), (0, 4), (4, 1), (4, 2)):
        f.tube(ROUGE, (x + cadre[i][0], y, cadre[i][1]), (x + cadre[j][0], y, cadre[j][1]), 0.045, n=4)
    f.boite(NOIR, x - 0.22, y, 1.22, 0.34, 0.14, 0.07)
    f.tube(GRIS, (x + 0.38, y, 1.2), (x + 0.34, y, 1.42), 0.03, n=4)
    f.tube(NOIR, (x + 0.34, y - 0.26, 1.42), (x + 0.34, y + 0.26, 1.42), 0.035, n=4)
    return []


def pixel(f):
    dessin = ('..RR...RR..', '.RWRR.RRRR.', '.RWRRRRRRR.', '.RRRRRRRRR.', '..RRRRRRR..', '...RRRRR...', '....RRR....', '.....R.....')
    teintes = {'R': ROUGE, 'W': '#FFC9CF'}
    nx, nz, p, y0, z0 = 11, 8, 0.4, 1.0, 0.75             # le grand tableau, penché comme sur un chevalet : un cœur en mosaïque
    l, h = nx * p, nz * p
    t = Forme()
    t.boite(BOIS_F, 0, 0.12, -0.16, l + 0.34, 0.3, h + 0.32)
    t.boite('#FFF9EC', 0, 0, 0, l, 0.16, h)
    for j, ligne in enumerate(dessin):
        i = 0
        while i < nx:                                     # les carreaux voisins de même couleur ne font qu'une boîte
            k = i
            while k < nx and ligne[k] == ligne[i]:
                k += 1
            if ligne[i] != '.':
                t.boite(teintes[ligne[i]], (i + k - nx) * p / 2, -0.06, (nz - 1 - j) * p, (k - i) * p, 0.12, p)
            i = k
    for i in range(1, nx):                                # les joints
        t.boite('#D8CFBC', (i - nx / 2) * p, -0.1, 0, 0.03, 0.1, h)
    for j in range(1, nz):
        t.boite('#D8CFBC', 0, -0.1, j * p, l, 0.1, 0.03)
    t.boite(NOIR, 0, -0.35, h + 0.2, 0.1, 0.7, 0.08)      # une lampe éclaire le tableau
    t.cyl(NOIR, 0, -0.7, h + 0.02, 0.26, 0.22, n=6, r2=0.12)
    t.sphere('#FFE9A8', 0, -0.7, h, 0.16, sub=0, vitre=True)
    f.fusionne(t, Matrix.Translation((0, y0, z0)) @ Matrix.Rotation(-0.3, 4, 'X'))
    for x in (-1.8, 1.8):                                 # ses pieds
        f.boite(BOIS_F, x, y0 + 0.1, 0, 0.2, 0.2, z0 + 0.1)
        f.tube(BOIS_F, (x, y0 + 2.0, 0), (x, y0 + 0.95, z0 + 2.6), 0.09, n=4)
    ex, ey = 3.0, 0.7                                     # l'échelle du mosaïste, et son seau de carreaux
    for dx in (-0.3, 0.3):
        f.tube(BOIS, (ex + dx, ey - 0.7, 0), (ex + dx, ey + 0.9, 3.9), 0.06, n=4)
    for k in range(6):
        t = 0.12 + k * 0.15
        f.boite(BOIS, ex, ey - 0.7 + 1.6 * t, 3.9 * t, 0.6, 0.08, 0.07)
    f.cyl(GRIS, ex + 0.1, ey - 1.5, 0, 0.3, 0.5, n=8, r2=0.36)
    f.boite(ROUGE, ex + 0.05, ey - 1.5, 0.46, 0.3, 0.3, 0.14, rz=0.5)
    f.boite(JAUNE, ex + 0.2, ey - 1.42, 0.5, 0.24, 0.24, 0.14, rz=-0.3)
    tx, ty = -0.9, -1.9                                   # un tapis de carreaux commencé sur le sol
    tapis = ('RJR.', 'JBJR', 'RJ..')
    for j, ligne in enumerate(tapis):
        for i, c in enumerate(ligne):
            if c != '.':
                f.boite({'R': ROUGE, 'J': JAUNE, 'B': BLEU}[c], tx + i * 0.56, ty - j * 0.56, 0, 0.5, 0.5, 0.12)
    for x, y, z, s, c, rz in ((1.45, -1.5, 0, 0.62, VERT, 0.3), (2.15, -2.1, 0, 0.56, VIOLET, -0.2), (1.6, -1.7, 0.62, 0.5, ROSE, 0.9),
                              (0.9, -2.5, 0, 0.5, TURQUOISE, 0.6), (-2.6, -1.3, 0, 0.56, ORANGE, 0.2)):   # de gros carreaux à poser
        f.boite(c, x, y, z, s, s, s, rz=rz)
    return []


def monnaie(f):
    rose, fonce = '#F4A6BE', '#E07A9C'
    px, py, pz = -1.75, 0.3, 1.72                         # la tirelire : un gros cochon rose, une pièce dans la fente
    f.sphere(rose, px, py, pz, 1.4, sub=2, ex=1.28, ez=0.95)
    for dx in (-0.95, 0.85):
        for dy in (-0.6, 0.6):
            f.cyl(fonce, px + dx, py + dy, 0, 0.3, 0.8, n=6, r2=0.36)
    f.cyl(fonce, px + 1.72, py, pz - 0.3, 0.5, 0.5, n=8, ry=pi / 2)       # le groin
    for s in (-1, 1):
        f.sphere(NOIR, px + 2.0, py + s * 0.18, pz - 0.02, 0.08, sub=0)
        f.sphere(NOIR, px + 1.35, py + s * 0.72, pz + 0.5, 0.11, sub=0)
        f.cyl(fonce, px + 0.95, py + s * 0.72, pz + 0.92, 0.34, 0.62, n=4, r2=0.0, rx=-s * 0.5, ry=0.3)
    queue = [(px - 1.72, py, pz + 0.3), (px - 2.05, py + 0.1, pz + 0.55), (px - 1.95, py - 0.1, pz + 0.85), (px - 2.25, py, pz + 1.0)]
    for i in range(3):
        f.tube(fonce, queue[i], queue[i + 1], 0.08, n=4)
    f.boite(NOIR, px - 0.1, py, pz + 1.3, 1.0, 0.2, 0.06)
    disque(f, OR, px - 0.1, py, pz + 1.72, 0.56, 0.12, n=12)
    disque(f, JAUNE, px - 0.1, py, pz + 1.72, 0.4, 0.16, n=12)
    ex, ey, vert = 2.0, 1.3, '#3E9A6B'                    # la petite épicerie : un comptoir, des rayons, un store rayé
    f.boite(BOIS, ex, ey - 0.75, 0, 2.9, 0.9, 1.0)
    f.boite(vert, ex, ey - 1.22, 0.1, 2.9, 0.06, 0.8)
    f.boite(CREME, ex, ey + 0.35, 0, 3.1, 0.4, 3.0)
    for z in (1.5, 2.15):
        f.boite(BOIS_F, ex, ey + 0.02, z, 2.8, 0.4, 0.08)
    for k, c in enumerate((ROUGE, JAUNE, BLEU, ORANGE, VIOLET)):   # des bocaux et des boîtes sur les rayons
        f.cyl(c, ex - 1.1 + k * 0.55, ey, 1.58, 0.17, 0.36, n=6)
        f.boite((VERT, ROSE, TURQUOISE, ROUGE, JAUNE)[k], ex - 1.1 + k * 0.55, ey, 2.23, 0.34, 0.26, 0.3 + 0.08 * (k % 2))
    for x in (-1.42, 1.42):
        f.boite(BLANC, ex + x, ey - 1.15, 0, 0.1, 0.1, 2.75)
    for k in range(7):
        f.boite(vert if k % 2 == 0 else BLANC, ex + (k - 3) * 0.44, ey - 0.6, 2.82, 0.44, 1.5, 0.1, rx=-0.24)
    f.boite(ROUGE, ex - 0.9, ey - 0.8, 1.0, 0.66, 0.5, 0.3)             # la caisse, du pain, des pommes
    f.boite(ROUGE, ex - 0.9, ey - 0.66, 1.3, 0.66, 0.22, 0.26)
    f.boite(NOIR, ex - 0.9, ey - 0.79, 1.36, 0.46, 0.05, 0.14)
    f.boite(JAUNE, ex - 0.9, ey - 1.12, 1.02, 0.56, 0.2, 0.1)
    f.tube('#E0A860', (ex + 0.1, ey - 0.95, 1.09), (ex + 0.85, ey - 0.6, 1.09), 0.1, n=5)
    for k, c in enumerate((ROUGE, VERT, ROUGE)):
        f.sphere(c, ex + 0.95 + (k % 2) * 0.22, ey - 1.0 + k * 0.17, 1.13, 0.14, sub=0)
    disque(f, OR, ex, ey + 0.1, 3.62, 0.62, 0.14, n=12)                  # l'enseigne : une grosse pièce en euro
    f.texte(BOIS_F, '€', ex - 0.03, ey + 0.0, 3.3, 0.9, ep=0.08, gras=0.02)
    f.boite(CREME, ex, ey + 0.3, 3.0, 0.3, 0.2, 0.3)
    for x, y, n in ((0.35, -2.0, 4), (1.05, -2.45, 2), (-0.3, -2.5, 1)):      # des piles de pièces, deux billets
        for k in range(n):
            f.cyl(OR if k % 2 == 0 else JAUNE, x, y, k * 0.2, 0.42, 0.2, n=10)
    disque(f, '#C9CEDA', 1.75, -2.05, 0.45, 0.45, 0.1, n=10)
    f.boite('#8CC9A0', 2.75, -2.1, 0, 1.3, 0.7, 0.07, rz=0.25)
    f.boite('#F09AA0', 2.6, -1.75, 0.07, 1.3, 0.7, 0.07, rz=-0.15)
    f.boite(BLANC, 2.6, -1.75, 0.14, 0.5, 0.36, 0.02, rz=-0.15)
    return []


CLE_DE_SOL = [(-0.2, -0.56), (-0.06, -0.72), (0.12, -0.62), (0.13, -0.4), (0.08, 0.0), (0.02, 0.5), (0.0, 0.86), (0.07, 1.08), (0.2, 1.1),
              (0.25, 0.92), (0.17, 0.68), (-0.08, 0.42), (-0.3, 0.16), (-0.36, -0.08), (-0.26, -0.3), (-0.02, -0.4), (0.2, -0.3),
              (0.27, -0.1), (0.17, 0.07), (0.0, 0.1), (-0.11, 0.0), (-0.09, -0.12)]


def oiseau(f, c, x, y, z, s=1.0):
    """Un oiseau rond, de profil, le bec vers +x, les pattes en z."""
    f.sphere(c, x, y, z + 0.3 * s, 0.34 * s, sub=1, ex=1.15, ez=0.92)
    f.sphere(c, x + 0.26 * s, y, z + 0.66 * s, 0.22 * s, sub=1)
    f.cyl(ORANGE, x + 0.52 * s, y, z + 0.66 * s - 0.11 * s, 0.09 * s, 0.22 * s, n=4, r2=0.0, ry=pi / 2)
    f.sphere(NOIR, x + 0.36 * s, y - 0.17 * s, z + 0.72 * s, 0.05 * s, sub=0)
    f.prisme(c, [(0, -0.07 * s), (-0.46 * s, 0.1 * s), (-0.4 * s, 0.26 * s), (0, 0.1 * s)], 0.12 * s, x - 0.3 * s, y, z + 0.28 * s)
    f.sphere(BLANC, x + 0.1 * s, y - 0.2 * s, z + 0.2 * s, 0.2 * s, sub=0, ey=0.6)


def solfege(f):
    y0, bas, pas = 0.7, 2.25, 0.44                        # une portée entre deux poteaux : cinq fils
    for x in (-3.0, 3.0):
        f.cyl(BOIS_F, x, y0, 0, 0.16, 4.9, n=6, r2=0.12)
        f.cyl(BOIS_F, x, y0, 0, 0.3, 0.3, n=6)
    for k in range(5):
        f.boite(NOIR, 0, y0, bas + k * pas, 6.0, 0.05, 0.05)
    f.boite(NOIR, 2.5, y0, bas, 0.06, 0.06, 4 * pas)
    f.boite(NOIR, 2.62, y0, bas, 0.12, 0.06, 4 * pas)
    s, cx = 1.5, -2.1                                     # la clé de sol, accrochée sur le fil du sol
    cz = bas + pas + 0.1 * s
    pts = [(cx + px * s, y0 - 0.12, cz + pz * s) for px, pz in CLE_DE_SOL]
    for a, b in zip(pts, pts[1:]):
        f.tube(OR, a, b, 0.075, n=4)
    f.sphere(OR, *pts[0], 0.15, sub=0)
    for k, c in enumerate((ROUGE, ORANGE, JAUNE, VERT, BLEU)):            # cinq oiseaux : chacun sur son fil, comme des notes qui montent
        oiseau(f, c, -0.95 + k * 0.72, y0, bas + k * pas + 0.02)
    f.boite(ROUGE, 3.0, y0, 4.9, 0.7, 0.7, 0.62)          # un nichoir en haut d'un poteau, une lanterne sur l'autre
    f.toit(T_BRUN, 3.0, y0, 5.52, 0.9, 1.0, 0.42, rz=pi / 2)
    disque(f, NOIR, 3.0, y0 - 0.36, 5.24, 0.15, 0.04, n=6)
    f.boite(BOIS_F, 3.0, y0 - 0.5, 5.0, 0.07, 0.3, 0.05)
    f.boite(NOIR, -3.0, y0 - 0.3, 4.6, 0.06, 0.6, 0.06)
    f.sphere('#FFE9A8', -3.0, y0 - 0.56, 4.34, 0.2, sub=0, vitre=True)
    f.cyl(NOIR, -3.0, y0 - 0.56, 4.5, 0.24, 0.12, n=6, r2=0.06)
    nx, ny = -1.9, -1.9                                   # deux croches liées, grandes comme un enfant
    for dx in (0.0, 1.05):
        f.sphere(NOIR, nx + dx, ny, 0.34, 0.42, sub=1, ex=1.2, ez=0.78)
        f.boite(NOIR, nx + dx + 0.4, ny, 0.34, 0.1, 0.1, 1.95 + dx * 0.24)
    f.boite(NOIR, nx + 0.93, ny, 2.2, 1.18, 0.12, 0.28, ry=-0.235)
    ux, uy = 1.9, -1.9                                    # le pupitre et sa partition
    for a in (0.5, 2.6, 4.7):
        f.tube(NOIR, (ux, uy, 0.7), (ux + 0.55 * cos(a), uy + 0.55 * sin(a), 0), 0.04, n=4)
    f.cyl(NOIR, ux, uy, 0.6, 0.05, 1.3, n=5)
    f.boite(NOIR, ux, uy - 0.02, 1.8, 1.4, 0.07, 1.0, rx=-0.32)
    f.boite(BLANC, ux, uy - 0.07, 1.87, 1.2, 0.05, 0.84, rx=-0.32)
    for k in range(4):
        f.boite(NOIR, ux, uy - 0.2 + k * 0.07, 2.0 + k * 0.2, 1.0, 0.03, 0.03)
    for dx, dz in ((-0.3, 2.1), (0.0, 2.3), (0.3, 2.5)):
        f.sphere(VIOLET, ux + dx, uy - 0.2 + (dz - 2.0) * 0.35, dz, 0.07, sub=0)
    return []


def globe(f):
    f.cyl(BOIS_F, 0, 0, 0, 2.0, 0.3, n=12)                # le socle : deux marches de bois, une rose des vents en laiton
    f.cyl(BOIS, 0, 0, 0.3, 1.55, 0.25, n=12)
    for k in range(4):
        a = k * pi / 2
        f.prisme(OR, [(-0.16, 0), (0.16, 0), (0, 0.5)], 0.04, 1.78 * sin(a), -1.78 * cos(a), 0.32, rx=-pi / 2, rz=a + pi)
    f.cyl(OR, 0, 0, 0.55, 0.28, 0.5, n=8, r2=0.2)
    f.cyl(OR, 0, 0, 1.05, 0.4, 0.14, n=8)
    r, cz, t = 2.25, 3.62, 0.4                            # le grand globe penche sur son axe, tenu par un demi-cercle de laiton
    cintre(f, OR, 0, 0, cz, r + 0.32, -pi / 2 - t - 0.1, pi / 2 - t + 0.1, 12, 0.14, 0.28)
    for s in (-1, 1):
        f.tube(OR, (s * (r + 0.02) * sin(t), 0, cz + s * (r + 0.02) * cos(t)), (s * (r + 0.42) * sin(t), 0, cz + s * (r + 0.42) * cos(t)), 0.1, n=6)
    f.sphere(OR, (r + 0.5) * sin(t), 0, cz + (r + 0.5) * cos(t), 0.16, sub=0)
    px, py = -2.75, -1.7                                  # la boussole de l'explorateur
    f.cyl(OR, px, py, 0, 0.78, 0.2, n=12)
    f.cyl(BLANC, px, py, 0.2, 0.66, 0.05, n=12)
    f.prisme(ROUGE, [(-0.13, 0), (0.13, 0), (0, 0.56)], 0.05, px, py, 0.27, rx=-pi / 2, rz=0.5)
    f.prisme(NOIR, [(-0.13, 0), (0.13, 0), (0, 0.56)], 0.05, px, py, 0.27, rx=-pi / 2, rz=0.5 + pi)
    vx, vy = 2.7, -1.5                                    # sa malle, sa longue-vue, son chapeau
    f.boite('#9C6B4A', vx, vy, 0, 1.5, 1.0, 0.8, rz=-0.25)
    f.boite(BOIS_F, vx, vy, 0.8, 1.56, 1.06, 0.14, rz=-0.25)
    for dx in (-0.45, 0.45):
        f.boite(OR, vx + dx * cos(-0.25), vy + dx * sin(-0.25), 0, 0.12, 1.1, 0.96, rz=-0.25)
    f.tube(OR, (vx - 0.55, vy - 0.1, 1.06), (vx + 0.15, vy + 0.1, 1.06), 0.11, 0.14, n=6)
    f.tube(NOIR, (vx + 0.15, vy + 0.1, 1.06), (vx + 0.65, vy + 0.24, 1.06), 0.15, 0.18, n=6)
    f.cyl(SABLE_C, 1.55, -2.5, 0, 0.62, 0.07, n=10)
    f.cyl(SABLE_C, 1.55, -2.5, 0.07, 0.36, 0.3, n=8, r2=0.3)
    f.cyl(ROUGE, 1.55, -2.5, 0.07, 0.38, 0.1, n=8)
    fx, fy = -2.5, 1.5                                    # le poteau des destinations
    f.cyl(BOIS_F, fx, fy, 0, 0.1, 3.0, n=5)
    for k, (c, sens) in enumerate(((ROUGE, 1), (JAUNE, -1), (TURQUOISE, 1))):
        f.prisme(c, [(0, 0), (0.9, 0), (1.15, 0.19), (0.9, 0.38), (0, 0.38)], 0.07, fx, fy - 0.1, 2.5 - k * 0.5, rz=0 if sens > 0 else pi)
    g = Forme()                                           # le globe tourne sur son axe : océans, continents, glaces des pôles
    g.sphere('#3E8FD9', 0, 0, 0, r, sub=2)
    terres = ((4, 20, 0.95, 1.0, 1.25, VERT), (27, 8, 0.8, 1.3, 0.6, SABLE_C), (50, 14, 0.62, 1.2, 0.8, VERT),      # Afrique, Sahara, Europe
              (52, 85, 1.15, 1.5, 0.75, VERT), (24, 100, 0.8, 1.1, 0.9, '#6CBF5A'), (-25, 134, 0.6, 1.25, 0.9, SABLE_C),   # Asie, Australie
              (50, -102, 1.0, 1.2, 0.9, VERT), (20, -98, 0.5, 0.8, 1.2, '#6CBF5A'), (-14, -60, 0.8, 0.85, 1.4, '#6CBF5A'),   # Amériques
              (74, -42, 0.5, 1.0, 1.0, BLANC), (90, 0, 0.8, 1.0, 1.0, BLANC), (-90, 0, 1.1, 1.0, 1.0, BLANC))               # les glaces
    for lat, lon, rho, ex, ey, c in terres:               # chaque terre : une lentille posée à plat sur la sphère
        la, lo = radians(lat), radians(lon) - pi / 2
        dehors = Vector((cos(la) * cos(lo), cos(la) * sin(lo), sin(la)))
        est = Vector((-sin(lo), cos(lo), 0))
        m = Matrix((est, dehors.cross(est), dehors)).transposed().to_4x4()
        zc = math.sqrt(r * r - rho * rho) - 0.06
        b = Forme()
        b.sphere(c, 0, 0, zc, rho, sub=1, ex=ex, ey=ey, ez=(r + 0.13 - zc) / rho)
        g.fusionne(b, m)
    return [('tourne_globe', g, (0, 0, cz), {'axe': 'y', 'vitesse': 0.35, 'penche': (0, t, 0)})]


def cube_lettre(f, c, s, x, y, z, l=0.86, encre=NOIR):
    """Un cube (ou un bloc plus large) qui porte une lettre ou une syllabe sur sa face avant."""
    f.boite(c, x, y, z, l, 0.86, 0.86)
    f.texte(encre, s, x, y - 0.45, z + 0.2, 0.74, ep=0.06, gras=0.02)


def lecture(f):
    mur, by, bz = '#F2DFB8', -1.35, 0.78
    f.boite(mur, 0.3, 1.5, 0, 5.6, 2.0, 2.5)              # la fabrique : un atelier clair, son toit plat, sa cheminée rayée
    f.boite(T_BLEU, 0.3, 1.5, 2.5, 5.9, 2.3, 0.3)
    for x in (-1.9, -0.9, 1.5, 2.5):
        f.vitre(x, 0.47, 1.25, 0.62, 0.8)
    for k in range(5):
        f.cyl(ROUGE if k % 2 == 0 else BLANC, -1.9, 1.7, 2.8 + k * 0.62, 0.42 - k * 0.025, 0.62, n=8)
    f.cyl(NOIR, -1.9, 1.7, 5.9, 0.4, 0.12, n=8)
    f.boite(NOIR, 0, by, bz - 0.16, 6.6, 0.95, 0.16)      # le tapis roulant et ses rouleaux
    f.boite(JAUNE, 0, by - 0.49, bz - 0.14, 6.6, 0.04, 0.12)
    for x in (-3.3, 3.3):
        f.cyl(GRIS, x, by, bz - 0.56, 0.2, 0.95, n=8, rx=pi / 2)
    for x in (-2.6, -1.3, 1.3, 2.6):
        f.boite(GRIS, x, by, 0, 0.14, 0.8, bz - 0.16)
    mx = 0.25                                             # la soudeuse : deux lettres entrent, une syllabe sort
    f.boite(ROUGE, mx, by + 0.1, 0, 2.1, 1.7, 2.6)
    f.cyl(ROUGE, mx, by + 0.1, 1.75, 1.05, 1.7, n=12, rx=pi / 2)
    for s in (-1, 1):
        f.boite(NOIR, mx + s * 1.06, by, bz, 0.06, 0.9, 0.95)
    f.boite(JAUNE, mx, by - 0.78, 0.2, 1.7, 0.08, 0.3)
    for k in range(4):
        f.boite(NOIR, mx - 0.6 + k * 0.4, by - 0.8, 0.2, 0.16, 0.06, 0.3, ry=0.5)
    disque(f, BLANC, mx - 0.45, by - 0.78, 2.3, 0.4, 0.08, n=10)
    f.boite(NOIR, mx - 0.45, by - 0.84, 2.3, 0.06, 0.04, 0.32, ry=0.7)
    for k, c in enumerate((VERT, JAUNE, ROUGE_VIF)):
        f.sphere(c, mx + 0.3 + k * 0.28, by - 0.78, 2.3, 0.11, sub=0, vitre=(k == 0))
    f.cyl(JAUNE, mx, by + 0.1, 3.45, 0.3, 0.7, n=8, r2=0.75)             # l'entonnoir où tombent les lettres
    f.cyl(GRIS, mx, by + 0.1, 3.2, 0.3, 0.3, n=8)
    cube_lettre(f, JAUNE, 'm', -2.75, by, bz)
    cube_lettre(f, '#8ED1F0', 'a', -1.6, by, bz)
    cube_lettre(f, '#A6E08C', 'ma', 2.3, by, bz, l=1.7)
    f.boite(BOIS, 3.0, 0.2, 0, 1.2, 0.9, 0.16)            # une palette de cubes qui attendent
    for x, z, c in ((2.72, 0.16, ROSE), (3.3, 0.16, ORANGE), (3.0, 0.72, VIOLET)):
        f.boite(c, x, 0.2, z, 0.56, 0.56, 0.56, rz=0.1 * (z > 0.5))
    return [('fumee_lecture', None, (-1.9, 1.7, 6.2), {'taille': 0.4})]


def tables(f):
    pierre, pierre2, chapeau, bord = '#8D93B5', '#7B81A6', '#6B4BB0', '#4E3690'
    tx, ty = -1.35, 1.3                                   # la tour biscornue des petits sorciers, coiffée d'un chapeau pointu
    f.cyl(pierre, tx, ty, 0, 1.55, 2.3, n=8, r2=1.35)
    f.cyl(pierre2, tx + 0.12, ty, 2.3, 1.4, 1.9, n=8, r2=1.25, rz=0.3)
    f.cyl(bord, tx + 0.15, ty, 4.2, 2.15, 0.16, n=10)
    f.cyl(OR, tx + 0.15, ty, 4.36, 1.36, 0.3, n=8)
    f.cyl(chapeau, tx + 0.15, ty, 4.36, 1.3, 1.6, n=8, r2=0.62)
    f.tube(chapeau, (tx + 0.15, ty, 5.9), (tx + 0.75, ty - 0.1, 6.85), 0.63, 0.3, n=8)
    f.tube(chapeau, (tx + 0.72, ty - 0.1, 6.8), (tx + 1.35, ty - 0.2, 7.0), 0.3, 0.05, n=6)
    for a, z, r in ((-1.2, 4.9, 1.2), (-2.2, 5.5, 0.92), (-0.7, 5.75, 0.82), (-1.5, 6.5, 0.5)):      # des étoiles sur le chapeau
        f.sphere(JAUNE, tx + 0.15 + (z - 4.9) * 0.4 + r * cos(a), ty + r * sin(a), z, 0.14, sub=0, vitre=True)
    f.boite(BOIS_F, tx, ty - 1.5, 0, 0.9, 0.14, 1.5)
    disque(f, BOIS_F, tx, ty - 1.47, 1.5, 0.45, 0.14, n=8)
    disque(f, BLANC, tx + 0.15, ty - 1.34, 3.3, 0.5, 0.1, n=8)
    disque(f, '#33466F', tx + 0.15, ty - 1.38, 3.3, 0.38, 0.1, n=8, vitre=True)
    cx, cy = 1.15, -0.9                                   # le grand chaudron sur son feu : la potion bout
    for a in (0.4, 2.0):
        f.tube(BOIS_F, (cx - 1.3 * cos(a), cy - 1.3 * sin(a), 0.14), (cx + 1.3 * cos(a), cy + 1.3 * sin(a), 0.14), 0.15, n=5)
    for k in range(6):
        a = k * pi / 3 + 0.3
        f.cyl(ORANGE if k % 2 else JAUNE, cx + 1.05 * cos(a), cy + 1.05 * sin(a), 0.1, 0.24, 0.75 + 0.2 * (k % 3), n=4, r2=0.0, vitre=True)
    f.sphere(NOIR, cx, cy, 1.3, 1.3, sub=1, ez=0.82)
    f.cyl(NOIR, cx, cy, 1.9, 1.12, 0.22, n=10, r2=1.25)
    f.cyl('#7BE06A', cx, cy, 2.06, 1.1, 0.08, n=10, vitre=True)
    for dx, dy, z, r in ((-0.4, 0.2, 2.2, 0.26), (0.35, -0.3, 2.14, 0.2), (0.1, 0.4, 2.75, 0.17), (-0.2, -0.1, 3.2, 0.12)):
        f.sphere('#B6F28E', cx + dx, cy + dy, z, r, sub=0, vitre=True)
    f.tube(BOIS, (cx + 0.5, cy + 0.2, 1.9), (cx + 1.5, cy + 0.5, 3.3), 0.07, n=5)
    px, py = -1.7, -2.3                                   # la table du jour, écrite à la craie
    for dx in (-0.8, 0.8):
        f.boite(BOIS_F, px + dx, py + 0.12, 0, 0.12, 0.12, 1.5, rx=0.12)
    f.boite(NOIR, px, py, 0.5, 2.2, 0.12, 1.1, rx=0.12)
    f.texte(JAUNE, '3 × 4', px, py - 0.14, 0.72, 0.72, ep=0.06, gras=0.02)
    ex, ey = 2.75, 1.5                                    # l'étagère aux fioles
    for x in (-0.62, 0.62):
        f.boite(BOIS_F, ex + x, ey, 0, 0.12, 0.5, 2.3)
    for z in (0.75, 1.65):
        f.boite(BOIS, ex, ey, z, 1.4, 0.56, 0.1)
    for x, z, c in ((-0.32, 0.85, '#5BD6C0'), (0.3, 0.85, ROSE), (0.0, 1.75, '#5AA9F0')):
        f.sphere(c, ex + x, ey, z + 0.26, 0.27, sub=1, vitre=True)
        f.cyl(VERRE, ex + x, ey, z + 0.46, 0.09, 0.3, n=6)
        f.cyl(BOIS, ex + x, ey, z + 0.76, 0.1, 0.1, n=5)
    f.tube(BOIS, (-3.0, 0.1, 0.5), (-2.75, 0.75, 2.9), 0.06, n=5)                    # un balai contre le mur
    f.tube(SABLE_C, (-3.02, 0.05, 0.3), (-3.1, -0.15, -0.35 + 0.4), 0.14, 0.32, n=6)
    f.boite(ROUGE, -3.01, 0.07, 0.32, 0.2, 0.2, 0.1)
    return [('fumee_tables', None, (cx, cy, 3.3), {'taille': 0.25})]


def matiere(f):
    f.boite(BLANC, 0, 1.6, 0, 6.0, 1.3, 1.0)              # la paillasse du labo, ses grandes fioles
    f.boite('#5E6472', 0, 1.6, 1.0, 6.2, 1.5, 0.12)
    for x in (-2.0, 0, 2.0):
        f.boite('#C9CEDA', x, 0.93, 0.25, 1.5, 0.05, 0.55)
        f.boite(GRIS, x, 0.9, 0.62, 0.4, 0.05, 0.06)
    x, y, z = -2.05, 1.6, 1.12                            # l'erlenmeyer vert
    f.cyl('#6FD08C', x, y, z, 0.85, 0.7, n=10, r2=0.55, vitre=True)
    f.cyl(VERRE, x, y, z + 0.7, 0.55, 0.65, n=10, r2=0.22)
    f.cyl(VERRE, x, y, z + 1.35, 0.22, 0.55, n=8)
    f.cyl(VERRE, x, y, z + 1.9, 0.3, 0.08, n=8)
    for dx, dz, r in ((0.1, 2.25, 0.13), (-0.12, 2.6, 0.1)):
        f.sphere('#B6F28E', x + dx, y, z + dz, r, sub=0, vitre=True)
    x = -0.55                                             # le ballon bleu
    f.sphere('#5AA9F0', x, y, z + 0.62, 0.64, sub=1, vitre=True)
    f.cyl(VERRE, x, y, z + 1.15, 0.17, 0.7, n=8)
    f.cyl(VERRE, x, y, z + 1.85, 0.24, 0.07, n=8)
    x = 0.85                                              # trois tubes à essai sur leur support
    f.boite(BOIS, x, y, z, 1.25, 0.5, 0.14)
    f.boite(BOIS, x, y, z + 0.6, 1.25, 0.5, 0.08)
    for k, c in enumerate((ROSE, JAUNE, VIOLET)):
        f.cyl(c, x - 0.4 + k * 0.4, y, z + 0.14, 0.13, 0.5 + 0.12 * k, n=6, vitre=True)
        f.cyl(VERRE, x - 0.4 + k * 0.4, y, z + 0.64 + 0.12 * k, 0.13, 0.62 - 0.12 * k, n=6)
    x = 2.3                                               # l'eau qui bout sur le petit réchaud
    f.cyl(GRIS, x, y, z, 0.3, 0.2, n=8)
    f.cyl(BLEU, x, y, z + 0.2, 0.16, 0.3, n=4, r2=0.0, vitre=True)
    for a in (0.5, 2.6, 4.7):
        f.boite(NOIR, x + 0.5 * cos(a), y + 0.5 * sin(a), z, 0.06, 0.06, 0.55)
    f.cyl('#6EC6E8', x, y, z + 0.55, 0.52, 0.42, n=10)
    f.cyl(VERRE, x, y, z + 0.97, 0.52, 0.4, n=10)
    mx, my, mz = -2.3, -1.25, 1.2                         # le gros aimant en fer à cheval attire billes et clous
    cintre(f, ROUGE_VIF, mx, my, mz, 0.9, pi / 2, 3 * pi / 2, 6, 0.56, 0.56)
    for s in (-1, 1):
        f.boite(ROUGE_VIF, mx + 0.45, my, mz + s * 0.9 - 0.28, 0.95, 0.56, 0.56)
        f.boite('#C9CEDA', mx + 1.2, my, mz + s * 0.9 - 0.28, 0.56, 0.56, 0.56)
        f.sphere(GRIS, mx + 1.66, my + s * 0.1, mz + s * 0.86, 0.17, sub=0)
    f.sphere(GRIS, mx + 1.95, my, mz + 0.62, 0.15, sub=0)
    f.tube(GRIS, (mx + 2.1, my, mz - 0.5), (mx + 2.7, my + 0.1, mz - 0.1), 0.05, 0.02, n=4)
    f.tube(GRIS, (mx + 2.3, my - 0.1, mz + 0.2), (mx + 2.9, my, mz + 0.05), 0.05, 0.02, n=4)
    gx, gy = 2.3, -1.6                                    # le glaçon qui fond dans sa flaque
    f.cyl('#8FD3F0', gx + 0.15, gy - 0.1, 0, 1.4, 0.05, n=9, ex=1.1, ey=0.8)
    f.boite('#CDEBF7', gx, gy, 0.04, 1.3, 1.3, 1.2, rz=0.35, ry=0.06)
    f.boite(BLANC, gx - 0.04, gy, 1.2, 1.0, 1.0, 0.1, rz=0.35, ry=0.06)
    f.boite('#CDEBF7', gx - 1.15, gy - 0.5, 0.04, 0.55, 0.55, 0.5, rz=-0.3)
    f.sphere('#8FD3F0', gx + 0.95, gy - 0.75, 0.12, 0.2, sub=0, ez=0.6)
    bx, by = 0.2, -1.0                                    # le bac : le canard flotte, le caillou coule
    f.boite(BOIS, bx, by, 0, 1.9, 1.2, 0.3)
    f.boite('#6EC6E8', bx, by, 0.3, 1.7, 1.0, 0.75)
    f.boite(VERRE, bx, by, 1.05, 1.7, 1.0, 0.2)
    for sx in (-0.86, 0.86):
        for sy in (-0.51, 0.51):
            f.boite(GRIS, bx + sx, by + sy, 0.3, 0.06, 0.06, 1.0)
    f.sphere(JAUNE, bx - 0.35, by, 1.3, 0.22, sub=1, ex=1.25, ez=0.8)
    f.sphere(JAUNE, bx - 0.15, by, 1.55, 0.14, sub=0)
    f.boite(ORANGE, bx + 0.02, by, 1.5, 0.14, 0.1, 0.05)
    f.sphere(GRIS, bx + 0.45, by - 0.5, 0.5, 0.2, sub=0, ey=0.4)
    return [('fumee_matiere', None, (2.3, 1.6, 2.6), {'taille': 0.22})]


def secteur(f, c, r1, r2, a0, a1, z, ep, n=5):
    """Une part d'anneau posée à plat, entre les rayons r1 et r2 et les angles a0 et a1."""
    for k in range(n):
        b0, b1 = a0 + (a1 - a0) * k / n, a0 + (a1 - a0) * (k + 1) / n
        f.prisme(c, [(r1 * cos(b0), r1 * sin(b0)), (r2 * cos(b0), r2 * sin(b0)), (r2 * cos(b1), r2 * sin(b1)), (r1 * cos(b1), r1 * sin(b1))],
                 ep, 0, 0, z + ep / 2, rx=-pi / 2)


def calendrier(f):
    saisons = ('#A9DB85', '#F6D55C', '#EFA05A', '#CFE7F5')   # printemps, été, automne, hiver
    for k, c in enumerate(saisons):                       # la ronde : quatre saisons, douze mois
        a0 = pi + k * pi / 2
        secteur(f, c, 1.3, 3.2, a0, a0 + pi / 2, 0, 0.14)
        secteur(f, BLANC if k % 2 else '#F7F3E8', 3.2, 3.85, a0, a0 + pi / 2, 0, 0.2, n=3)
    for k in range(12):
        a = k * pi / 6
        f.boite(GRIS, 3.52 * cos(a), 3.52 * sin(a), 0.2, 0.66, 0.07, 0.03, rz=a)
    f.cyl(PIERRE, 0, 0, 0, 1.3, 0.4, n=12)
    f.cyl('#B5ADA0', 0, 0, 0.4, 0.95, 0.5, n=10)
    f.boite(BLANC, 0, 0.1, 0.9, 1.7, 0.5, 1.9)            # au milieu, le calendrier : on arrache une page chaque jour
    f.boite(ROUGE, 0, 0.08, 2.4, 1.76, 0.56, 0.5)
    for x in (-0.45, 0.45):
        f.arc(GRIS, x, 0.1, 2.84, 0.14, 0, pi, 4, 0.05, 0.08, plan='yz')
    f.texte(NOIR, '1', 0, -0.17, 1.16, 1.35, ep=0.05, gras=0.03)
    f.boite('#F0EDE4', 0.1, -0.19, 0.92, 1.6, 0.05, 0.26, ry=0.06)
    r = 2.6
    x, y = r * cos(pi * 1.14), r * sin(pi * 1.14)         # le printemps : un arbre en fleurs
    f.cyl(BOIS_F, x, y, 0.1, 0.18, 1.3, n=5, r2=0.13)
    f.sphere('#F7B7CF', x, y, 2.0, 0.95, sub=1)
    f.sphere('#FFD9E6', x + 0.4, y - 0.3, 2.6, 0.55, sub=0)
    for dx, dy in ((0.9, -0.5), (-0.6, -0.9), (0.3, -1.1)):
        f.cyl(ROSE, x + dx, y + dy, 0.14, 0.14, 0.14, n=5, r2=0.04)
    x, y = r * cos(pi * 1.86), r * sin(pi * 1.86)         # l'été : un pommier bien vert, un grand soleil
    f.cyl(BOIS_F, x, y, 0.1, 0.2, 1.3, n=5, r2=0.14)
    f.sphere('#4FAE4E', x, y, 2.1, 1.05, sub=1)
    f.sphere('#6CC25A', x - 0.4, y + 0.2, 2.75, 0.6, sub=0)
    for dx, dz in ((-0.5, 1.9), (0.3, 2.4), (0.6, 1.75)):
        f.sphere(ROUGE, x + dx, y - 0.85, dz, 0.15, sub=0)
    f.cyl(BOIS_F, x + 1.0, y - 0.5, 0.1, 0.06, 3.3, n=4)
    disque(f, JAUNE, x + 1.0, y - 0.5, 3.75, 0.46, 0.14, n=10, vitre=True)
    for k in range(8):
        a = k * pi / 4
        f.boite(JAUNE, x + 1.0 + 0.68 * sin(a), y - 0.5, 3.75 + 0.68 * cos(a) - 0.11, 0.1, 0.1, 0.22, ry=a)
    x, y = r * cos(pi * 0.22), r * sin(pi * 0.22)         # l'automne : un arbre roux, ses feuilles tombées
    f.cyl(BOIS_F, x, y, 0.1, 0.2, 1.4, n=5, r2=0.14)
    f.sphere(ORANGE, x, y, 2.15, 1.0, sub=1)
    f.sphere('#D9542B', x + 0.45, y + 0.1, 2.7, 0.6, sub=0)
    f.sphere(JAUNE, x - 0.55, y - 0.3, 2.55, 0.45, sub=0)
    for dx, dy, c in ((0.9, -0.7, ORANGE), (-0.9, -0.5, '#D9542B'), (0.2, -1.2, JAUNE), (-0.4, -1.3, ORANGE)):
        f.boite(c, x + dx, y + dy, 0.14, 0.26, 0.18, 0.03, rz=dx * 3)
    x, y = r * cos(pi * 0.78), r * sin(pi * 0.78)         # l'hiver : un arbre nu sous la neige, un bonhomme de neige
    f.cyl(BOIS_F, x, y, 0.1, 0.18, 1.5, n=5, r2=0.12)
    for dx, dz, in ((-0.7, 2.5), (0.6, 2.7), (0.05, 3.1)):
        f.tube(BOIS_F, (x, y, 1.5), (x + dx, y, dz), 0.09, 0.05, n=4)
        f.sphere(BLANC, x + dx, y, dz + 0.08, 0.28, sub=0, ez=0.5)
    f.sphere(BLANC, x + 1.15, y - 0.55, 0.55, 0.5, sub=1)
    f.sphere(BLANC, x + 1.15, y - 0.55, 1.25, 0.34, sub=1)
    f.cyl(ORANGE, x + 1.15, y - 0.98, 1.25 - 0.14, 0.07, 0.28, n=4, r2=0.0, rx=pi / 2)
    f.cyl(NOIR, x + 1.15, y - 0.55, 1.52, 0.26, 0.3, n=6)
    f.boite(ROUGE, x + 1.15, y - 0.57, 0.9, 0.56, 0.5, 0.1)
    p = Forme()                                           # l'aiguille fait le tour de l'année
    p.boite(OR, 0.8, 0, 0, 1.6, 0.16, 0.08)
    p.prisme(ROUGE_VIF, [(-0.3, 0), (0.3, 0), (0, 0.6)], 0.1, 1.55, 0, 0.04, rx=-pi / 2, rz=-pi / 2)
    p.cyl(OR, 0, 0, -0.05, 1.42, 0.07, n=12)
    return [('tourne_ronde', p, (0, 0, 0.5), {'axe': 'y', 'vitesse': -0.3})]


def logique(f):
    haie, haie2, terre = '#3E9A4E', '#4FAE5A', '#8A5A3A'
    d = 2.75                                              # un jardin clos de haies, une entrée sous l'arche à énigme
    f.boite(haie, 0, d, 0, 2 * d + 0.5, 0.5, 0.8)
    for s in (-1, 1):
        f.boite(haie, s * d, 0, 0, 0.5, 2 * d, 0.8)
        f.boite(haie, s * 1.85, -d, 0, 1.8 + 0.5, 0.5, 0.8)
        for y in (-d, d):
            f.sphere(haie2, s * d, y, 1.05, 0.5, sub=1)
        f.boite(BLANC, s * 0.82, -d, 0, 0.2, 0.2, 2.3)
    cintre(f, BLANC, 0, -d, 2.3, 0.82, 0, pi, 6, 0.2, 0.2)
    disque(f, VIOLET, 0, -d - 0.14, 3.45, 0.62, 0.12, n=10)
    f.texte(JAUNE, '?', 0, -d - 0.24, 3.07, 1.0, ep=0.07, gras=0.03)
    pas, y0 = 1.05, 0.35                                  # seize parterres : chaque fleur une seule fois par ligne et par colonne
    grille = ('RJB.', 'BVRJ', 'J.VB', 'VB.R')
    for j, ligne in enumerate(grille):
        for i, c in enumerate(ligne):
            x, y = (i - 1.5) * pas, y0 + (1.5 - j) * pas
            f.boite(BOIS, x, y, 0, 0.98, 0.98, 0.2)
            f.boite(terre, x, y, 0.2, 0.84, 0.84, 0.06)
            if c == 'R':                                  # une tulipe rouge
                f.cyl(VERT, x, y, 0.26, 0.05, 0.5, n=4)
                f.cyl(ROUGE, x, y, 0.72, 0.14, 0.4, n=5, r2=0.24)
            elif c == 'J':                                # un soleil jaune
                f.cyl(VERT, x, y, 0.26, 0.05, 0.6, n=4)
                f.cyl(JAUNE, x, y, 0.82, 0.3, 0.1, n=6)
                f.sphere(BOIS_F, x, y, 0.9, 0.13, sub=0)
            elif c == 'B':                                # une boule de bleuets
                f.sphere(BLEU, x, y, 0.56, 0.34, sub=0)
            elif c == 'V':                                # un cône de lavande
                f.cyl(VIOLET, x, y, 0.26, 0.3, 0.8, n=5, r2=0.0)
            else:                                         # une case vide : à toi de trouver
                f.boite(BLANC, x, y, 0.26, 0.08, 0.08, 0.5)
                f.boite(BLANC, x, y - 0.02, 0.66, 0.42, 0.06, 0.34)
    bx, by = -2.45, -3.5                                  # la balance des pesées
    f.cyl(OR, bx, by, 0, 0.45, 0.14, n=8)
    f.cyl(OR, bx, by, 0.14, 0.07, 1.6, n=5)
    f.boite(OR, bx, by, 1.7, 2.0, 0.1, 0.1, ry=0.2)
    for s, c in ((-1, ROUGE), (1, BLEU)):
        zx = 1.75 + s * 0.2
        f.tube(NOIR, (bx + s * 0.96, by, zx), (bx + s * 0.96, by, zx - 0.6), 0.025, n=3)
        f.cyl(OR, bx + s * 0.96, by, zx - 0.7, 0.5, 0.1, n=8, r2=0.4)
        if s < 0:
            f.sphere(c, bx + s * 0.96, by, zx - 0.36, 0.26, sub=1)
        else:
            f.boite(c, bx + s * 0.96 - 0.15, by, zx - 0.6, 0.26, 0.26, 0.26)
            f.boite(c, bx + s * 0.96 + 0.17, by, zx - 0.6, 0.22, 0.22, 0.22, rz=0.4)
    kx, ky = 2.45, -3.45                                  # la clé du labyrinthe
    f.boite(PIERRE, kx, ky, 0, 1.5, 0.7, 0.3)
    cintre(f, OR, kx - 0.45, ky, 1.1, 0.34, 0, 2 * pi, 8, 0.16, 0.16)
    f.boite(OR, kx + 0.35, ky, 1.03, 1.0, 0.14, 0.14)
    for dx in (0.55, 0.8):
        f.boite(OR, kx + dx, ky, 0.74, 0.12, 0.14, 0.3)
    f.boite(OR, kx - 0.45, ky, 0.3, 0.1, 0.1, 0.5)
    f.sphere('#FFE9A8', 0, -d - 0.02, 2.75, 0.18, sub=0, vitre=True)     # une lanterne sous l'arche
    return []


def fusee(f):
    beton, x, y = '#A7ADB8', 0.5, 0.0
    f.cyl(beton, 0, 0, 0, 3.5, 0.3, n=8, rz=pi / 8)       # le pas de tir
    f.cyl('#5E6472', x, y, 0.3, 1.5, 0.25, n=8, rz=pi / 8)
    for k in range(8):
        a = k * pi / 4
        f.boite(JAUNE if k % 2 else NOIR, 3.26 * cos(a), 3.26 * sin(a), 0.3, 0.3, 1.0, 0.04, rz=a)
    f.cyl('#5E6472', x, y, 0.55, 0.4, 0.55, n=8, r2=0.62)                # la fusée : tuyère, corps blanc, coiffe rouge
    f.cyl(BLANC, x, y, 1.1, 0.9, 3.5, n=10)
    f.cyl(ROUGE_VIF, x, y, 1.1, 0.92, 0.5, n=10)
    f.cyl(NOIR, x, y, 3.7, 0.92, 0.18, n=10)
    f.cyl(BLANC, x, y, 4.6, 0.9, 0.6, n=10, r2=0.66)
    f.cyl(BLANC, x, y, 5.2, 0.66, 1.1, n=10)
    f.cyl(ROUGE_VIF, x, y, 6.3, 0.66, 1.5, n=10, r2=0.0)
    for k in range(4):
        a = k * pi / 2 + pi / 4
        f.prisme(ROUGE_VIF, [(0.85, 0), (1.8, -0.5), (1.8, 0.25), (0.85, 1.6)], 0.14, x, y, 1.1, rz=a)
    disque(f, GRIS, x, y - 0.88, 2.9, 0.4, 0.1, n=10)
    disque(f, '#6EC6E8', x, y - 0.93, 2.9, 0.29, 0.1, n=10, vitre=True)
    f.boite(ROUGE_VIF, x, y - 0.66, 5.3, 0.36, 0.08, 0.7)
    tx, ty, c = -1.9, 1.0, ROUGE                          # la tour de lancement et sa passerelle
    for sx in (-0.55, 0.55):
        for sy in (-0.55, 0.55):
            f.boite(c, tx + sx, ty + sy, 0.3, 0.13, 0.13, 6.2)
    for k in range(5):
        z = 1.4 + k * 1.2
        for s in (-1, 1):
            f.boite(c, tx, ty + s * 0.55, z, 1.2, 0.1, 0.1)
            f.boite(c, tx + s * 0.55, ty, z, 0.1, 1.2, 0.1)
        f.tube(c, (tx - 0.55, ty - 0.55, z - 1.1), (tx + 0.55, ty - 0.55, z), 0.045, n=4)
    f.boite(GRIS, tx, ty, 6.5, 1.5, 1.5, 0.12)
    f.boite(GRIS, tx + 1.1, ty - 0.5, 5.0, 1.5, 0.4, 0.1, rz=-0.38)
    f.boite(GRIS, tx, ty, 6.62, 0.07, 0.07, 1.3)
    f.sphere(ROUGE_VIF, tx, ty, 8.0, 0.16, sub=0, vitre=True)
    rx_, ry_ = 2.6, 1.5                                   # le réservoir de carburant sur ses pattes
    for a in (0.5, 2.6, 4.7):
        f.tube(GRIS, (rx_ + 0.75 * cos(a), ry_ + 0.75 * sin(a), 0.3), (rx_ + 0.5 * cos(a), ry_ + 0.5 * sin(a), 1.5), 0.07, n=4)
    f.sphere(BLANC, rx_, ry_, 2.0, 0.95, sub=1)
    f.cyl(ROUGE_VIF, rx_, ry_, 1.86, 0.97, 0.28, n=10)
    f.tube(GRIS, (rx_ - 0.8, ry_ - 0.4, 1.7), (x + 0.8, y + 0.4, 1.5), 0.07, n=4)
    for px, py in ((-2.2, -1.9), (2.6, -1.6)):            # deux projecteurs braqués sur la fusée
        f.boite(NOIR, px, py, 0.3, 0.3, 0.3, 0.36)
        f.sphere('#FFE9A8', px + (x - px) * 0.08, py + (y - py) * 0.08, 0.78, 0.2, sub=0, vitre=True)
    return [('fumee_fusee', None, (x + 0.2, y - 0.9, 0.5), {'taille': 0.36})]


def chateau(f):
    mur, tour, sombre, d = '#B9B4AA', '#A9A49B', '#8E8980', 2.15
    f.cyl('#5DB7E8', 0, 0, 0.0, 4.6, 0.07, n=16)          # les douves, la butte, la cour
    f.cyl('#7CC46A', 0, 0, 0.0, 3.55, 0.26, n=12)
    for s in (-1, 1):                                     # quatre murs crénelés
        f.boite(mur, s * d, 0, 0.2, 0.5, 2 * d, 2.0)
        f.boite(mur, 0, s * d, 0.2, 2 * d, 0.5, 2.0)
        for k in range(4):
            u = (k - 1.5) * 0.74
            f.boite(mur, s * d, u, 2.2, 0.5, 0.4, 0.34)
            f.boite(mur, u, s * d, 2.2, 0.4, 0.5, 0.34)
    for sx in (-1, 1):                                    # quatre tours rondes
        for sy in (-1, 1):
            x, y = sx * d, sy * d
            f.cyl(tour, x, y, 0.15, 0.85, 3.0, n=8)
            f.cyl(tour, x, y, 3.15, 1.0, 0.3, n=8)
            for k in range(4):
                a = k * pi / 2 + pi / 4
                f.boite(tour, x + 0.78 * cos(a), y + 0.78 * sin(a), 3.45, 0.44, 0.4, 0.34, rz=a + pi / 2)
            if sy < 0:
                f.boite(NOIR, x, y - 0.84, 1.9, 0.13, 0.08, 0.6)
                f.boite(BOIS_F, x, y, 3.45, 0.07, 0.07, 1.5)
                f.prisme(ROUGE_VIF, [(0, 0), (0.75, 0.2), (0, 0.4)], 0.05, x + 0.03, y, 4.5)
    kx, ky = 0, 0.55                                      # le donjon et son toit d'ardoise
    f.boite(mur, kx, ky, 0.2, 1.9, 1.9, 3.7)
    f.boite(sombre, kx, ky, 3.9, 2.2, 2.2, 0.26)
    for k in range(8):
        a = k * pi / 4
        f.boite(sombre, kx + 0.92 * (cos(a) > 0.3) - 0.92 * (cos(a) < -0.3), ky + 0.92 * (sin(a) > 0.3) - 0.92 * (sin(a) < -0.3), 4.16, 0.36, 0.36, 0.3)
    f.pyramide(T_BLEU, kx, ky, 4.16, 1.5, 1.5, 1.7)
    f.boite(BOIS_F, kx, ky, 5.8, 0.07, 0.07, 1.3)
    f.prisme(ROUGE_VIF, [(0, 0), (0.95, 0.25), (0, 0.5)], 0.05, kx + 0.03, ky, 6.55)
    f.vitre(kx, ky - 0.96, 2.6, 0.45, 0.7)
    f.vitre(kx + 0.96, ky, 2.6, 0.45, 0.7, rz=pi / 2)
    f.boite(mur, 0, -d - 0.1, 0.2, 1.7, 0.8, 2.75)        # le châtelet d'entrée, sa herse, son pont-levis baissé
    for x in (-0.62, 0.0, 0.62):
        f.boite(mur, x, -d - 0.1, 2.95, 0.4, 0.8, 0.34)
    f.boite(NOIR, 0, -d - 0.47, 0.25, 0.95, 0.1, 1.25)
    disque(f, NOIR, 0, -d - 0.47, 1.5, 0.475, 0.1, n=10)
    for x in (-0.3, 0.0, 0.3):
        f.boite(GRIS, x, -d - 0.5, 1.05, 0.06, 0.06, 0.85)
    f.boite(GRIS, 0, -d - 0.5, 1.2, 0.9, 0.06, 0.06)
    f.boite(BOIS, 0, -3.55, 0.2, 1.15, 2.1, 0.12)
    for s in (-1, 1):
        f.tube(NOIR, (s * 0.52, -d - 0.5, 2.2), (s * 0.52, -4.5, 0.36), 0.03, n=3)
        f.sphere('#FFB347', s * 0.75, -d - 0.56, 1.7, 0.13, sub=0, vitre=True)
    return []


def sante(f):
    brun, clair, menthe = '#B9814E', '#EBCFA4', '#59C3A2'
    mx, my = -1.5, 1.4                                    # le cabinet, et sa croix verte qui brille la nuit
    f.maison('#FFF4D6', menthe, 3.2, 2.5, 2.2, 1.2, x=mx, y=my, porte=menthe)
    px, py = 2.35, 1.6
    f.cyl(GRIS, px, py, 0, 0.1, 3.3, n=6)
    for l, h in ((1.7, 0.56), (0.56, 1.7)):
        f.boite(BLANC, px, py, 4.05 - h / 2 - 0.08, l + 0.16, 0.16, h + 0.16)
        f.boite('#3DBE5B', px, py - 0.04, 4.05 - h / 2, l, 0.2, h, vitre=True)
    ox, oy = 0.85, -0.9                                   # l'ourson docteur : blouse blanche, stéthoscope, miroir sur le front
    f.cyl(BLANC, ox, oy, 0.25, 1.12, 1.75, n=8, r2=0.72)
    f.sphere(brun, ox, oy, 2.72, 0.85, sub=1, ez=0.92)
    f.sphere(clair, ox, oy - 0.68, 2.56, 0.4, sub=1, ey=0.7)
    f.sphere(NOIR, ox, oy - 0.98, 2.68, 0.13, sub=0)
    for s in (-1, 1):
        f.sphere(brun, ox + s * 0.66, oy + 0.05, 3.42, 0.3, sub=0)
        f.sphere(clair, ox + s * 0.66, oy - 0.1, 3.42, 0.17, sub=0)
        f.sphere(NOIR, ox + s * 0.32, oy - 0.76, 2.92, 0.08, sub=0)
        f.cyl(brun, ox + s * 0.55, oy - 0.95, 0.38 - 0.5, 0.38, 1.0, n=6, rx=pi / 2)             # les pattes, tendues devant
        disque(f, clair, ox + s * 0.55, oy - 1.47, 0.38, 0.24, 0.06, n=6)
        f.tube(BLANC, (ox + s * 0.8, oy - 0.1, 1.85), (ox + s * 1.28, oy - 0.5, 1.2), 0.27, 0.24, n=6)   # les bras
        f.sphere(brun, ox + s * 1.33, oy - 0.56, 1.1, 0.28, sub=0)
        f.tube(NOIR, (ox + s * 0.36, oy - 0.62, 2.02), (ox + s * 0.14, oy - 0.94, 1.42), 0.04, n=4)   # le stéthoscope
    disque(f, '#C9CEDA', ox, oy - 1.0, 1.36, 0.17, 0.08, n=8)
    f.cyl(GRIS, ox, oy, 3.08, 0.84, 0.14, n=8)
    disque(f, '#DCEBF5', ox + 0.25, oy - 0.8, 3.22, 0.22, 0.08, n=8, vitre=True)
    f.sphere(ROUGE, ox - 0.42, oy - 0.9, 1.45, 0.12, sub=0)
    dx, dy = -2.0, -1.7                                   # une dent bien propre, sa brosse et le savon
    f.cyl(BLANC, dx, dy, 0.95, 0.5, 0.85, n=8, r2=0.66)
    f.cyl(BLANC, dx, dy, 1.8, 0.66, 0.2, n=8, r2=0.52)
    for s in (-1, 1):
        f.cyl(BLANC, dx + s * 0.27, dy, 0, 0.06, 1.0, n=5, r2=0.26)
        f.sphere(BLANC, dx + s * 0.3, dy, 1.98, 0.24, sub=1, ez=0.7)
    for a in (0, pi / 2):                                 # elle brille
        f.prisme(JAUNE, [(-0.3, 0), (0, -0.08), (0.3, 0), (0, 0.08)], 0.06, dx - 0.75, dy - 0.3, 2.25, ry=a)
    f.tube(BLEU, (dx + 0.85, dy + 0.5, 0.0), (dx + 1.1, dy + 0.3, 2.0), 0.09, n=5)
    f.boite(BLEU, dx + 1.13, dy + 0.27, 2.0, 0.2, 0.16, 0.6, ry=0.12)
    f.boite(BLANC, dx + 1.05, dy + 0.17, 2.05, 0.18, 0.2, 0.5, ry=0.12)
    kx, ky = 2.7, -1.5                                    # la trousse de secours
    f.boite(BLANC, kx, ky, 0, 1.2, 0.7, 0.85)
    f.boite(ROUGE_VIF, kx, ky - 0.36, 0.3, 0.56, 0.05, 0.2)
    f.boite(ROUGE_VIF, kx, ky - 0.36, 0.12, 0.2, 0.05, 0.56)
    cintre(f, GRIS, kx, ky, 0.85, 0.22, 0, pi, 4, 0.07, 0.1)
    for x, y, z, r in ((2.0, -2.5, 0.3, 0.3), (2.5, -2.75, 0.2, 0.2), (2.2, -2.45, 0.75, 0.16)):       # des bulles de savon
        f.sphere(VERRE, x, y, z, r, sub=1 if r > 0.25 else 0, vitre=True)
    f.boite(ROSE, 1.4, -2.7, 0, 0.6, 0.4, 0.22, rz=0.3)
    return []


def ferme(f):
    rouge, toit_c, foin, tracteur = '#C8402F', '#5E4B43', '#E9C45A', '#3E9A4E'
    gx, gy, l, p = -1.5, 1.6, 3.4, 2.8                    # la grange rouge : son toit à quatre pans, sa grande porte croisée
    f.boite(rouge, gx, gy, 0, l, p, 2.1)
    f.prisme(toit_c, [(-1.95, 0), (1.95, 0), (1.3, 1.0), (-1.3, 1.0)], p + 0.5, gx, gy, 2.1)
    f.toit(toit_c, gx, gy, 3.1, p + 0.5, 2.6, 0.75, rz=pi / 2)
    f.prisme(rouge, [(-1.68, 0), (1.68, 0), (1.14, 0.86), (-1.14, 0.86)], 0.1, gx, gy - p / 2 - 0.22, 2.1)
    f.prisme(rouge, [(-1.1, 0.86), (1.1, 0.86), (0, 1.5)], 0.1, gx, gy - p / 2 - 0.22, 2.1)
    av = gy - p / 2
    f.boite(BLANC, gx, av - 0.03, 0, 1.7, 0.1, 1.7)
    f.boite(rouge, gx, av - 0.06, 0.1, 1.46, 0.1, 1.5)
    for s in (-1, 1):
        f.boite(BLANC, gx, av - 0.1, 0.78, 2.0, 0.06, 0.12, ry=s * 0.8)
    f.boite(BLANC, gx, av - 0.3, 2.5, 0.8, 0.08, 0.7)
    f.boite(NOIR, gx, av - 0.33, 2.56, 0.6, 0.08, 0.58, vitre=True)
    sx, sy = 1.35, 2.1                                    # le silo
    f.cyl('#C9CEDA', sx, sy, 0, 0.85, 3.7, n=10)
    f.sphere(GRIS, sx, sy, 3.7, 0.87, sub=1, ez=0.6)
    for z in (1.2, 2.5):
        f.cyl(GRIS, sx, sy, z, 0.88, 0.1, n=10)
    vx, vy = 2.2, -0.55                                   # la vache, de profil
    f.sphere(BLANC, vx, vy, 1.3, 0.72, sub=1, ex=1.5, ez=0.95)
    for dx in (-0.7, 0.65):
        for dy in (-0.32, 0.32):
            f.cyl(BLANC, vx + dx, vy + dy, 0.14, 0.14, 0.85, n=5)
            f.cyl(NOIR, vx + dx, vy + dy, 0, 0.16, 0.16, n=5)
    f.sphere(BLANC, vx - 1.2, vy, 1.75, 0.42, sub=1, ex=1.2)
    f.sphere(ROSE, vx - 1.62, vy, 1.62, 0.26, sub=0, ex=1.0)
    f.sphere(ROSE, vx + 0.3, vy, 0.72, 0.28, sub=0)
    for s in (-1, 1):
        f.sphere(NOIR, vx - 1.38, vy + s * 0.34, 1.86, 0.06, sub=0)
        f.cyl(CREME, vx - 1.05, vy + s * 0.26, 2.1, 0.07, 0.3, n=4, r2=0.0, rx=-s * 0.5)
        f.sphere(NOIR, vx - 0.9, vy + s * 0.42, 1.92, 0.15, sub=0, ex=0.5, ey=1.5)
        for x, z, r in ((0.35, 1.55, 0.34), (-0.4, 1.2, 0.3), (0.85, 1.15, 0.22)):
            f.sphere(NOIR, vx + x, vy + s * 0.5, z, r, sub=0, ey=0.5)
    f.tube(BLANC, (vx + 1.05, vy, 1.6), (vx + 1.3, vy, 0.8), 0.05, n=4)
    f.sphere(NOIR, vx + 1.3, vy, 0.72, 0.1, sub=0)
    f.boite(OR, vx - 1.25, vy - 0.02, 1.2, 0.2, 0.22, 0.24)
    tx, ty = -1.7, -1.75                                  # le tracteur vert, ses grandes roues
    f.boite(tracteur, tx + 0.65, ty, 0.6, 1.5, 0.8, 0.62)
    f.boite(tracteur, tx - 0.45, ty, 0.6, 1.0, 1.0, 0.5)
    f.boite(NOIR, tx + 1.42, ty, 0.72, 0.08, 0.6, 0.4)
    for sx_ in (-0.9, 0.0):
        for s in (-1, 1):
            f.boite(NOIR, tx + sx_, ty + s * 0.46, 1.1, 0.07, 0.07, 1.0)
    f.boite(JAUNE, tx - 0.45, ty, 2.1, 1.2, 1.15, 0.1)
    f.vitre(tx + 0.02, ty, 1.35, 0.8, 0.6, rz=pi / 2)
    f.cyl(NOIR, tx + 1.0, ty + 0.2, 1.22, 0.06, 0.7, n=5)
    f.boite(NOIR, tx - 0.5, ty, 1.1, 0.4, 0.5, 0.3)
    for s in (-1, 1):
        f.cyl(NOIR, tx - 0.5, ty + s * 0.66 - 0.0, 0.8 - 0.15, 0.8, 0.3, n=12, rx=pi / 2)
        f.cyl(JAUNE, tx - 0.5, ty + s * 0.7, 0.8 - 0.17, 0.36, 0.34, n=6, rx=pi / 2)
        f.cyl(NOIR, tx + 1.05, ty + s * 0.52, 0.44 - 0.11, 0.44, 0.22, n=10, rx=pi / 2)
        f.cyl(JAUNE, tx + 1.05, ty + s * 0.55, 0.44 - 0.12, 0.2, 0.24, n=6, rx=pi / 2)
        f.sphere('#FFE9A8', tx + 1.42, ty + s * 0.26, 1.2, 0.1, sub=0, vitre=True)
    for x, y, z in ((3.1, 1.2, 0.5), (3.3, 0.35, 0.5), (3.2, 0.8, 1.36)):      # des bottes de foin
        f.cyl(foin, x, y, z - 0.3, 0.5, 0.6, n=8, ry=pi / 2)
        f.cyl('#D9B048', x, y, z - 0.31, 0.2, 0.62, n=6, ry=pi / 2)
    for k in range(4):                                    # la barrière blanche
        f.boite(BLANC, 0.6 + k * 1.0, -2.6, 0, 0.12, 0.12, 0.8)
    for z in (0.3, 0.62):
        f.boite(BLANC, 2.1, -2.6, z, 3.2, 0.07, 0.1)
    return []


def grammaire(f):
    f.boite(PIERRE, 0, 0.5, 0, 6.6, 1.1, 0.45)            # une phrase en trois mots-wagons, attachés l'un à l'autre, et son point
    mots = (('Le', BLEU, -2.35, 1.45), ('chat', ROUGE, -0.6, 1.95), ('dort', VERT, 1.5, 1.95))
    for s, c, x, l in mots:
        f.boite(c, x, 0.5, 0.45, l, 0.5, 1.5)
        f.boite(BLANC, x, 0.22, 0.6, l - 0.24, 0.06, 1.2)
        f.texte(c, s, x, 0.17, 0.92, 0.82, ep=0.06, gras=0.025)
    for x in (-1.6, 0.42):
        f.cyl(OR, x - 0.1, 0.5, 1.2 - 0.12, 0.16, 0.44, n=6, ry=pi / 2)
    f.sphere(NOIR, 2.85, 0.4, 0.75, 0.27, sub=1)
    f.boite(OR, -2.86, 0.22, 1.72, 0.3, 0.08, 0.14)       # la majuscule porte une couronne
    for k in range(3):
        f.cyl(OR, -2.96 + k * 0.1, 0.22, 1.86, 0.06, 0.14, n=4, r2=0.0)
    qx, qy = -2.0, 2.3                                    # derrière, deux grands signes : qui pose une question, qui s'exclame
    f.boite(PIERRE, qx, qy, 0, 1.5, 0.9, 0.3)
    cintre(f, VIOLET, qx, qy, 3.55, 0.72, -pi / 2, pi * 0.95, 7, 0.5, 0.5)
    f.boite(VIOLET, qx, qy, 1.5, 0.5, 0.5, 1.0)
    f.sphere(VIOLET, qx, qy, 0.82, 0.36, sub=1)
    ex, ey = 2.3, 2.3
    f.boite(PIERRE, ex, ey, 0, 1.2, 0.9, 0.3)
    f.prisme(ORANGE, [(-0.24, 0), (0.24, 0), (0.48, 2.9), (-0.48, 2.9)], 0.5, ex, ey, 1.45)
    f.sphere(ORANGE, ex, ey, 0.82, 0.38, sub=1)
    bx, by = -3.0, -2.2                                   # une bulle : la phrase se dit
    f.cyl(GRIS, bx - 0.5, by + 0.1, 0, 0.06, 1.3, n=5)
    f.boite(BLANC, bx, by, 1.5, 2.0, 0.24, 1.2)
    f.boite(BLANC, bx, by, 1.38, 1.76, 0.24, 1.44)
    f.prisme(BLANC, [(0.1, 0.1), (-0.5, 0.1), (0.35, -0.5)], 0.24, bx + 0.35, by, 1.36)
    for k in range(3):
        f.sphere([BLEU, ROUGE, VERT][k], bx - 0.5 + k * 0.5, by - 0.14, 2.1, 0.15, sub=0)
    lx, ly = 1.7, -2.0                                    # le grand dictionnaire, ouvert sur son pupitre
    f.boite(BOIS_F, lx, ly + 0.1, 0, 0.5, 0.5, 0.9)
    f.boite(BOIS, lx, ly, 0.9, 2.1, 1.2, 0.12, rx=-0.3)
    for s in (-1, 1):
        f.boite(BLANC, lx + s * 0.48, ly - 0.03, 1.02, 0.92, 1.0, 0.12, rx=-0.3, ry=s * 0.1)
        for k in range(3):
            f.boite([BLEU, ROUGE, VERT][k], lx + s * 0.48, ly - 0.36 + k * 0.28, 0.98 + k * 0.09 + 0.14, 0.6, 0.06, 0.03, rx=-0.3)
    return []


FRANCE = [(0.25, 2.6), (1.0, 2.25), (2.1, 1.6), (1.95, 0.75), (1.5, 0.2), (1.95, -0.5), (2.0, -1.5), (1.1, -1.75), (0.6, -1.7),
          (0.35, -2.3), (-0.6, -2.15), (-1.55, -1.85), (-1.5, -0.7), (-1.3, 0.1), (-1.9, 0.6), (-3.0, 1.15), (-2.9, 1.5),
          (-2.0, 1.75), (-1.55, 1.6), (-1.5, 2.2), (-1.1, 1.75), (-0.55, 1.9), (-0.1, 2.55)]


def france(f):
    mer, terre, roche, fer, zt = '#4FA3D9', '#8FD07A', '#9A9088', '#8C6A4A', 0.66
    f.boite(BOIS_F, 0, 0, 0, 7.0, 6.4, 0.26)              # une grande carte en relief dans son cadre : la mer, la terre
    f.boite(mer, 0, 0, 0.26, 6.6, 6.0, 0.12)
    ox, oy = 0.45, -0.15
    f.prisme(terre, [(x + ox, y + oy) for x, y in FRANCE], 0.3, 0, 0, zt - 0.15, rx=-pi / 2)
    f.sphere(terre, ox + 2.45, oy - 2.3, zt - 0.2, 0.3, sub=0, ey=1.5, ez=0.5)          # la Corse
    monts = ((1.7, -0.35, 0.5, 1.15, 1), (1.55, -0.95, 0.46, 0.95, 1), (1.3, 0.05, 0.36, 0.7, 1), (-1.0, -1.85, 0.36, 0.7, 1),    # Alpes, Pyrénées
             (-0.4, -1.98, 0.4, 0.85, 1), (0.1, -2.05, 0.32, 0.6, 1), (0.4, -0.6, 0.5, 0.5, 0), (0.7, -1.0, 0.4, 0.42, 0), (1.7, 1.0, 0.36, 0.4, 0))
    for x, y, r, h, neige in monts:                       # les montagnes, la neige sur les plus hautes
        f.cyl(roche if neige else '#6FB45E', x + ox, y + oy, zt, r, h, n=5, r2=0.0, rz=x * 2)
        if neige:
            f.cyl(BLANC, x + ox, y + oy, zt + h * 0.62, r * 0.4, h * 0.4, n=5, r2=0.0, rz=x * 2)
    fleuves = (((0.75, -0.7), (0.35, 0.25), (-0.5, 0.45), (-1.75, 0.6)), ((1.0, 0.85), (0.2, 1.4), (-0.5, 1.82)),
               ((1.25, 0.1), (1.0, -0.8), (1.1, -1.7)), ((-0.3, -1.75), (-0.9, -1.0), (-1.45, -0.6)))
    for pts in fleuves:                                   # la Loire, la Seine, le Rhône, la Garonne
        f.ruban(mer, [(x + ox, y + oy, zt + 0.01) for x, y in pts], [0.14] * len(pts), ep=0.05)
    px, py = 0.15 + ox, 1.42 + oy                         # à Paris, la tour Eiffel
    for sx in (-1, 1):
        for sy in (-1, 1):
            f.tube(fer, (px + sx * 0.6, py + sy * 0.6, zt), (px + sx * 0.27, py + sy * 0.27, zt + 1.05), 0.1, 0.08, n=4)
            f.tube(fer, (px + sx * 0.27, py + sy * 0.27, zt + 1.05), (px + sx * 0.13, py + sy * 0.13, zt + 1.95), 0.07, 0.06, n=4)
    f.boite(fer, px, py, zt + 0.42, 0.95, 0.95, 0.07)
    f.boite(fer, px, py, zt + 1.0, 0.8, 0.8, 0.12)
    f.boite(fer, px, py, zt + 1.9, 0.42, 0.42, 0.1)
    f.pyramide(fer, px, py, zt + 2.0, 0.34, 0.34, 1.5, r2=0.06)
    f.boite(fer, px, py, zt + 3.4, 0.2, 0.2, 0.1)
    f.boite(fer, px, py, zt + 3.5, 0.05, 0.05, 0.4)
    f.sphere('#FFE9A8', px, py, zt + 3.56, 0.1, sub=0, vitre=True)
    for x, y in ((1.2, -1.6), (1.15, -0.3), (-1.2, -0.6), (-1.6, 0.6), (1.85, 1.45), (0.2, 2.2)):   # six villes, une épingle chacune
        f.cyl(GRIS, x + ox, y + oy, zt, 0.025, 0.36, n=3)
        f.sphere(ROUGE_VIF, x + ox, y + oy, zt + 0.42, 0.11, sub=0)
    bx, by = -2.3, -1.2                                   # un voilier sur l'océan
    f.boite(BLANC, bx, by, 0.38, 0.6, 0.26, 0.14, rz=0.4)
    f.prisme(ROUGE, [(0, 0), (0.42, 0), (0, 0.6)], 0.04, bx, by, 0.54, rz=0.4)
    mx, my = -3.0, 2.6                                    # le drapeau bleu, blanc, rouge
    f.cyl(GRIS, mx, my, 0.26, 0.07, 3.6, n=5)
    for k, c in enumerate(('#2B4C9B', BLANC, ROUGE_VIF)):
        f.boite(c, mx + 0.3 + k * 0.46, my, 3.0, 0.46, 0.06, 0.86)
    return []


def abeille(f, x, y, z, cap=0.0, s=1.0):
    """Une abeille géante, la tête vers l'angle `cap`."""
    ca, sa = cos(cap), sin(cap)
    f.sphere(JAUNE, x, y, z, 0.36 * s, sub=1, ex=1.35, rz=cap)
    for d in (-0.14, 0.16):
        f.cyl(NOIR, x + d * s * ca, y + d * s * sa, z - 0.05 * s, 0.37 * s * (1 - abs(d) * 0.55), 0.1 * s, n=8, ry=pi / 2, rz=cap)
    f.sphere(NOIR, x + 0.5 * s * ca, y + 0.5 * s * sa, z + 0.04 * s, 0.24 * s, sub=1)
    f.cyl(NOIR, x - 0.56 * s * ca, y - 0.56 * s * sa, z - 0.09 * s, 0.1 * s, 0.18 * s, n=4, r2=0.0, ry=-pi / 2, rz=cap)
    for c in (-1, 1):
        f.sphere(BLANC, x + (0.6 * ca - c * 0.14 * sa) * s, y + (0.6 * sa + c * 0.14 * ca) * s, z + 0.12 * s, 0.07 * s, sub=0)
        f.sphere(VERRE, x - (0.05 * ca + c * 0.3 * sa) * s, y - (0.05 * sa - c * 0.3 * ca) * s, z + 0.42 * s, 0.3 * s, sub=0, ex=0.7, ey=1.25, ez=0.25, rz=cap + c * 0.5)


def abeilles(f):
    p1, p2, miel = '#E9B93A', '#D6A02C', '#F2A62B'
    hx, hy = -0.9, 0.9                                    # la ruche de paille tressée, sur sa table
    f.boite(BOIS, hx, hy, 0.5, 3.4, 2.8, 0.14)
    for sx in (-1.4, 1.4):
        for sy in (-1.1, 1.1):
            f.boite(BOIS_F, hx + sx, hy + sy, 0, 0.16, 0.16, 0.5)
    rayons = (1.5, 1.58, 1.5, 1.3, 1.0, 0.6, 0.2)
    for k in range(6):
        f.cyl(p1 if k % 2 == 0 else p2, hx, hy, 0.64 + k * 0.52, rayons[k], 0.54, n=10, r2=rayons[k + 1], rz=k * 0.3)
    f.sphere(p2, hx, hy, 3.8, 0.24, sub=0)
    disque(f, '#3A2A1E', hx, hy - 1.5, 1.1, 0.36, 0.2, n=8)
    f.boite(BOIS, hx, hy - 1.7, 0.66, 0.9, 0.5, 0.06)
    gx, gy = 2.3, 1.5                                     # un cadre de cire : des alvéoles, certaines pleines de miel
    f.boite(BOIS, gx, gy, 0, 2.3, 0.3, 0.2)
    for s in (-1, 1):
        f.boite(BOIS, gx + s * 1.05, gy, 0.2, 0.2, 0.3, 2.5)
    f.boite(BOIS, gx, gy, 2.7, 2.3, 0.3, 0.18)
    f.boite('#F6D98A', gx, gy + 0.02, 0.2, 1.9, 0.12, 2.5)
    for j in range(4):
        for i in range(3 if j % 2 == 0 else 2):
            x = gx + (i - (1.0 if j % 2 == 0 else 0.5)) * 0.62
            plein = (i + j) % 3 == 0
            f.cyl(miel if plein else p2, x, gy - 0.1, 0.62 + j * 0.54 - 0.05, 0.33, 0.1, n=6, rx=pi / 2, vitre=plein)
    for x, y, h, c in ((2.3, -1.7, 1.5, ROSE), (-2.7, -1.6, 1.1, VIOLET), (3.1, -0.6, 0.8, BLANC)):   # de grandes fleurs à butiner
        f.tube(VERT, (x, y, 0), (x + 0.1, y, h), 0.07, n=4)
        f.cyl(c, x + 0.1, y, h, 0.25, 0.2, n=6, r2=0.62)
        f.sphere(JAUNE, x + 0.1, y, h + 0.22, 0.26, sub=0, ez=0.7)
        f.sphere(VERT, x + 0.35, y, h * 0.4, 0.2, sub=0, ex=1.6, ez=0.3)
    abeille(f, 2.42, -1.72, 2.12, cap=2.6, s=1.0)         # une butineuse posée sur la fleur
    px, py = 0.3, -2.1                                    # le pot de miel et sa cuillère
    f.cyl(miel, px, py, 0, 0.5, 0.75, n=8, r2=0.58, vitre=True)
    f.cyl(BLANC, px, py, 0.75, 0.62, 0.12, n=8)
    f.boite(BLANC, px, py - 0.52, 0.22, 0.5, 0.05, 0.3)
    f.tube(BOIS, (px + 0.1, py, 0.85), (px + 0.5, py - 0.2, 1.6), 0.04, n=4)
    f.sphere(BOIS, px + 0.52, py - 0.21, 1.66, 0.13, sub=0, ez=1.3)
    v = Forme()                                           # trois abeilles tournent autour de la ruche
    for k, (r, z) in enumerate(((2.3, 0.2), (2.55, 1.2), (1.9, 2.1))):
        a = k * 2 * pi / 3 + 0.4
        abeille(v, r * cos(a), r * sin(a), z, cap=a + pi / 2, s=1.0)
    return [('tourne_abeilles', v, (hx, hy, 1.9), {'axe': 'y', 'vitesse': 0.9})]


def metiers(f):
    """La rue des métiers : la caserne, la boulangerie et le cabinet du docteur, côte à côte."""
    f.maison(ROUGE, GRIS, 2.3, 2.4, 2.5, 0.9, x=-2.45, y=0.9, porte=None, fen=0)       # la caserne des pompiers
    f.boite(BLANC, -2.45, -0.33, 0, 1.7, 0.1, 1.7)
    for k in range(4):
        f.boite(GRIS, -2.45, -0.4, 0.3 + k * 0.4, 1.7, 0.04, 0.05)
    f.cyl(JAUNE, -2.45, -0.36, 2.0, 0.28, 0.1, n=8, rx=pi / 2)
    f.maison(CREME, T_BRUN, 2.1, 2.4, 2.0, 1.0, x=-0.2, y=0.9, fen=1)                 # la boulangerie
    for k in range(5):
        f.boite(ROUGE if k % 2 == 0 else BLANC, -1.04 + k * 0.42, -0.6, 1.55, 0.42, 0.7, 0.08, rx=0.35)
    f.tube('#E0A85A', (-0.8, -0.42, 2.25), (0.4, -0.42, 2.6), 0.14, n=6)
    f.maison(BLANC, T_BLEU, 2.3, 2.4, 2.7, 0.8, x=2.1, y=0.9, fen=2)                  # le cabinet du docteur
    f.boite(ROUGE, 2.1, -0.36, 2.0, 0.7, 0.08, 0.22)
    f.boite(ROUGE, 2.1, -0.36, 1.76, 0.22, 0.08, 0.7)
    f.cyl(BOIS_F, -3.6, -1.7, 0, 0.07, 1.0, n=5)          # la boîte aux lettres de la factrice
    f.boite(JAUNE, -3.6, -1.7, 1.0, 0.5, 0.4, 0.55)
    f.boite(NOIR, -3.6, -1.91, 1.35, 0.34, 0.03, 0.06)
    for s in (-0.22, 0.22):                               # l'échelle du peintre et son pot
        f.tube(BOIS, (3.3 + s, -1.2, 0), (3.3 + s, -0.4, 2.3), 0.05, n=4)
    for k in range(5):
        f.boite(BOIS, 3.3, -1.1 + k * 0.16, 0.35 + k * 0.42, 0.5, 0.06, 0.06)
    f.cyl(BLEU, 2.5, -1.9, 0, 0.28, 0.4, n=8)
    f.cyl(ORANGE, 0.9, -2.2, 0, 0.3, 0.75, n=8, r2=0.05)  # le cône du chantier, la brouette de la jardinière
    f.boite(VERT, -1.2, -2.2, 0.35, 1.0, 0.6, 0.35)
    f.cyl(NOIR, -1.8, -2.2, 0.0, 0.22, 0.14, n=8, rx=pi / 2)
    f.sphere('#8FCB6B', -1.2, -2.2, 0.8, 0.32, sub=0, ez=0.7)
    return [('fumee_metiers', None, (0.35, 1.3, 3.3))]


def orthographe(f):
    """Le chêne de Pépin l'écureuil : des glands, et des cubes de lettres au pied de l'arbre."""
    f.cyl(BOIS_F, 0.2, 1.0, 0, 1.15, 3.4, n=9, r2=0.8)
    for x, y, z, r in ((0.2, 1.0, 4.6, 2.2), (-1.4, 1.2, 3.9, 1.5), (1.8, 1.1, 4.0, 1.6), (0.3, 0.2, 5.6, 1.4)):
        f.sphere(VERT if r > 1.5 else '#6FBF5F', x, y, z, r, sub=1, ez=0.85)
    f.sphere(NOIR, 0.2, -0.05, 1.5, 0.5, sub=1, ey=0.3)   # le trou de l'écureuil
    ex, ey = -1.6, -1.2                                   # Pépin, sa queue en panache et son gland
    f.sphere(ORANGE, ex, ey, 0.6, 0.5, sub=1, ez=1.25)
    f.sphere('#F7E8C9', ex, ey - 0.3, 0.55, 0.3, sub=0, ez=1.3)
    f.sphere(ORANGE, ex, ey - 0.05, 1.4, 0.38, sub=1)
    for s in (-0.2, 0.2):
        f.cyl(ORANGE, ex + s, ey, 1.65, 0.12, 0.3, n=4, r2=0.0)
        f.sphere(NOIR, ex + s * 0.8, ey - 0.33, 1.47, 0.06, sub=0)
    f.sphere('#C9632B', ex, ey + 0.6, 1.2, 0.45, sub=1, ez=2.0, ey=0.8)
    f.sphere(BOIS, ex, ey - 0.5, 0.75, 0.2, sub=0, ez=1.2)
    f.cyl(BOIS_F, ex, ey - 0.5, 0.88, 0.22, 0.12, n=6)
    cubes = (('a', ROUGE, 0.9, -1.7, 0.0, 0.2), ('à', BLEU, 2.0, -1.5, 0.0, -0.15), ('et', JAUNE, 1.45, -1.6, 0.95, 0.05),
             ('eau', VIOLET, 3.1, -0.9, 0.0, -0.4))
    for t, c, x, y, z, rz in cubes:                       # les cubes de lettres
        l = 0.95 if len(t) < 3 else 1.3
        f.boite(c, x, y, z, l, 0.95, 0.95, rz=rz)
        f.texte(BLANC, t, x + 0.5 * sin(rz), y - 0.5 * cos(rz), z + 0.25, 0.6, ep=0.08, rz=rz)
    for x, y in ((-2.9, -0.2), (-0.4, -2.3), (3.0, 0.9)):  # des glands tombés
        f.sphere(BOIS, x, y, 0.2, 0.2, sub=0, ez=1.2)
        f.cyl(BOIS_F, x, y, 0.32, 0.22, 0.12, n=6)
    return []


def corps3d(f):
    """Le petit sous-marin du voyage dans le corps, sur son berceau, devant un grand cœur."""
    hx, hy = -1.3, 1.5                                    # le grand cœur et ses deux tuyaux, rouge et bleu
    for s in (-1, 1):
        f.sphere(ROUGE, hx + s * 0.75, hy, 3.3, 1.05, sub=1)
    f.cyl(ROUGE, hx, hy, 0.9, 0.0, 2.6, n=10, r2=1.72, ey=0.62)
    f.cyl(PIERRE, hx, hy, 0, 1.1, 0.9, n=10, r2=0.5)
    f.tube(ROUGE, (hx + 0.5, hy, 4.1), (hx + 1.3, hy, 5.0), 0.26, n=6)
    f.tube(BLEU, (hx - 0.5, hy, 4.1), (hx - 1.3, hy, 5.0), 0.26, n=6)
    sx, sy, sz = 1.2, -0.7, 1.5                           # le sous-marin en forme de gélule
    f.sphere(BLANC, sx, sy, sz, 0.95, sub=2, ex=2.1)
    f.sphere(ROUGE, sx - 0.75, sy, sz, 0.97, sub=2, ex=1.3)
    f.sphere('#BFE3F5', sx + 1.15, sy, sz + 0.1, 0.72, sub=1, vitre=True)
    for dx in (-0.2, 0.55):
        f.cyl(JAUNE, sx + dx, sy - 0.9, sz - 0.28, 0.28, 0.14, n=8, rx=pi / 2)
        f.cyl('#BFE3F5', sx + dx, sy - 0.96, sz - 0.2, 0.2, 0.1, n=8, rx=pi / 2, vitre=True)
    f.boite(ROUGE, sx - 0.2, sy, sz + 0.9, 0.7, 0.4, 0.5)
    f.cyl(GRIS, sx - 0.2, sy, sz + 1.4, 0.06, 0.6, n=5)
    f.boite(GRIS, sx - 0.05, sy, sz + 1.9, 0.36, 0.1, 0.1)
    for s in (-1, 1):
        f.boite(JAUNE, sx - 2.0, sy, sz - 0.07, 0.14, 0.9, 0.14, rx=s * 0.8)
    for dx in (-0.9, 0.9):                                # le berceau
        f.boite(BOIS_F, sx + dx, sy, 0, 0.3, 1.9, 0.2)
        for s in (-0.7, 0.7):
            f.boite(BOIS, sx + dx, sy + s, 0.2, 0.22, 0.22, 0.6)
    for x, y, c in ((3.2, 1.6, ROUGE), (2.6, 2.3, ROUGE), (-3.3, -1.4, BLANC)):   # globules rouges, globule blanc
        f.cyl(c, x, y, 0.5, 0.5, 0.26, n=10, rx=pi / 2 - 0.4)
    return []


def cuisine(f):
    """Le restaurant des petits chefs : une grande toque sur le toit, la marmite qui fume, la table du monde."""
    f.maison(CREME, T_ROUGE, 4.4, 2.8, 2.4, 1.1, x=0, y=1.2, fen=2)
    for k in range(9):                                    # le store rayé
        f.boite(ROUGE if k % 2 == 0 else BLANC, -1.96 + k * 0.49, -0.6, 1.9, 0.49, 0.9, 0.08, rx=0.3)
    tx, ty, tz = 0.0, 1.2, 3.3                            # la toque géante
    f.cyl(BLANC, tx, ty, tz, 0.75, 0.9, n=12)
    for k in range(5):
        a = k * 2 * pi / 5
        f.sphere(BLANC, tx + 0.5 * cos(a), ty + 0.5 * sin(a), tz + 1.1, 0.55, sub=1)
    f.sphere(BLANC, tx, ty, tz + 1.35, 0.6, sub=1)
    mx, my = -2.3, -1.6                                   # la marmite sur son feu
    for k in range(3):
        a = k * 2 * pi / 3
        f.tube(BOIS_F, (mx + 0.7 * cos(a), my + 0.7 * sin(a), 0), (mx - 0.5 * cos(a), my - 0.5 * sin(a), 0.25), 0.09, n=4)
    f.sphere(ORANGE, mx, my, 0.3, 0.3, sub=0, ez=1.3, vitre=True)
    f.cyl('#5B6577', mx, my, 0.45, 0.8, 0.85, n=10, r2=0.9)
    f.cyl('#E8B25A', mx, my, 1.26, 0.8, 0.06, n=10)
    for s in (-1, 1):
        f.boite('#5B6577', mx + s * 0.98, my, 1.0, 0.3, 0.14, 0.1)
    f.cyl(BLANC, 1.6, -1.9, 0.0, 0.14, 0.9, n=6)          # la table ronde et ses assiettes de toutes les couleurs
    f.cyl(BLANC, 1.6, -1.9, 0.9, 1.3, 0.1, n=12)
    for k, c in enumerate((ROUGE, VERT, JAUNE, ORANGE, VIOLET)):
        a = k * 2 * pi / 5 + 0.3
        x, y = 1.6 + 0.8 * cos(a), -1.9 + 0.8 * sin(a)
        f.cyl('#DCE6F2', x, y, 1.0, 0.3, 0.04, n=8)
        f.sphere(c, x, y, 1.1, 0.17, sub=0, ez=0.7)
    for k in range(7):                                    # une guirlande de fanions
        x = -2.4 + k * 0.8
        f.cyl((ROUGE, JAUNE, BLEU, VERT, ORANGE, VIOLET, ROSE)[k], x, -1.05, 2.75 - 0.25 * sin(k * pi / 6), 0.2, 0.36, n=3, r2=0.0, rx=pi, rz=pi / 6)
    return [('fumee_cuisine', None, (mx, my, 1.5))]


def histoires(f):
    """La fabrique d'histoires : un grand livre ouvert, une pile de livres, le fauteuil et sa lampe."""
    f.boite(BOIS_F, 0, 0.9, 0, 2.6, 0.9, 0.9)             # le pupitre
    for s in (-1, 1):                                     # le grand livre ouvert, debout
        f.boite(ROUGE, s * 1.02, 0.86, 0.9, 2.1, 0.12, 2.7, rz=-s * 0.3)
        f.boite(BLANC, s * 0.98, 0.76, 1.0, 1.9, 0.1, 2.5, rz=-s * 0.3)
        for k in range(5):
            l = 1.3 if k % 2 == 0 else 1.0
            f.boite('#8C92A0', s * 0.98, 0.69, 3.05 - k * 0.36, l, 0.04, 0.09, rz=-s * 0.3)
    f.sphere(JAUNE, -0.95, 0.62, 1.55, 0.36, sub=0, vitre=True)              # une image dans le livre : un soleil
    f.cyl(VERT, 1.0, 0.6, 1.15, 0.4, 0.7, n=4, r2=0.0)                       # et un sapin
    for k, (c, rz) in enumerate(((BLEU, 0.2), (JAUNE, -0.15), (VIOLET, 0.35), (VERT, 0.0))):   # la pile de livres
        f.boite(c, -2.6, -1.0, k * 0.34, 1.3, 0.95, 0.3, rz=rz)
        f.boite(BLANC, -2.6 + 0.04, -1.0 - 0.03, k * 0.34 + 0.05, 1.22, 0.95, 0.2, rz=rz)
    ax, ay = 2.4, -1.1                                    # le fauteuil du conteur
    f.boite(ORANGE, ax, ay, 0.25, 1.4, 1.2, 0.5)
    f.boite(ORANGE, ax, ay + 0.55, 0.25, 1.4, 0.3, 1.7)
    for s in (-1, 1):
        f.boite('#D9772B', ax + s * 0.72, ay, 0.25, 0.26, 1.2, 0.9)
    for sx in (-0.55, 0.55):
        for sy in (-0.45, 0.45):
            f.boite(BOIS_F, ax + sx, ay + sy, 0, 0.14, 0.14, 0.25)
    f.cyl(NOIR, ax + 1.3, ay + 0.6, 0, 0.3, 0.1, n=8)     # la lampe
    f.cyl(NOIR, ax + 1.3, ay + 0.6, 0, 0.05, 2.3, n=5)
    f.cyl('#FFE9A8', ax + 1.3, ay + 0.6, 2.2, 0.5, 0.6, n=8, r2=0.25, vitre=True)
    f.tube(JAUNE, (0.3, -2.0, 0.12), (1.4, -2.4, 0.12), 0.11, n=6)           # le crayon
    f.tube(BOIS, (1.4, -2.4, 0.12), (1.7, -2.51, 0.12), 0.11, r2=0.0, n=6)
    return []


def artistes(f):
    """L'atelier des artistes : le chevalet et sa toile, la palette géante, les pots et les pinceaux."""
    for s in (-1, 1):                                     # le chevalet
        f.tube(BOIS, (s * 1.3, 0.5, 0), (s * 0.35, 0.9, 4.3), 0.09, n=5)
    f.tube(BOIS, (0, 2.3, 0), (0, 0.95, 4.2), 0.09, n=5)
    f.boite(BOIS, 0, 0.42, 1.1, 3.0, 0.3, 0.14)
    f.boite(BLANC, 0, 0.5, 1.24, 2.7, 0.12, 2.3, rx=-0.09)                   # la toile : un paysage en aplats
    f.boite('#8FD0F2', 0, 0.42, 2.3, 2.5, 0.06, 1.15, rx=-0.09)
    f.boite('#7CC46A', 0, 0.36, 1.32, 2.5, 0.06, 1.0, rx=-0.09)
    f.cyl(JAUNE, 0.75, 0.33, 2.75, 0.3, 0.08, n=10, rx=pi / 2)
    f.cyl(ROUGE, -0.6, 0.29, 1.75, 0.34, 0.08, n=3, rx=pi / 2, rz=pi)
    f.boite(CREME, -0.6, 0.3, 1.36, 0.5, 0.06, 0.45)
    px, py = -2.6, -1.3                                   # la palette et ses noix de peinture
    f.cyl(BOIS, px, py, 0.5, 1.25, 0.12, n=12, rx=0.5, ex=1.25)
    for k, c in enumerate((ROUGE, ORANGE, JAUNE, VERT, BLEU, VIOLET)):
        a = 0.3 + k * 0.5
        f.sphere(c, px + 1.05 * cos(a), py + 0.75 * sin(a) * cos(0.5), 0.72 + 0.75 * sin(a) * sin(0.5), 0.22, sub=0, ez=0.6)
    for k, c in enumerate((ROUGE, JAUNE, BLEU)):          # trois pots, un pinceau dans chacun
        x = 1.9 + k * 0.85
        f.cyl(GRIS, x, -1.6, 0, 0.34, 0.7, n=8)
        f.cyl(c, x, -1.6, 0.7, 0.3, 0.05, n=8)
        f.tube(BOIS, (x, -1.6, 0.6), (x + 0.2, -1.5, 1.7), 0.05, n=4)
        f.sphere(c, x + 0.22, -1.49, 1.8, 0.14, sub=0, ez=1.6)
    for x, y, c, r in ((-0.6, -2.3, ROSE, 0.5), (0.5, -2.6, BLEU, 0.36), (1.1, -2.2, JAUNE, 0.28)):   # des taches par terre
        f.cyl(c, x, y, 0.02, r, 0.04, n=9, ex=1.3)
    f.boite(BOIS_F, 2.9, 1.4, 0, 0.9, 0.9, 0.9)           # le tabouret et le bonhomme de terre
    f.sphere('#C98B5E', 2.9, 1.4, 1.25, 0.38, sub=1, ez=1.2)
    f.sphere('#C98B5E', 2.9, 1.4, 1.95, 0.28, sub=1)
    return []


def ludotheque(f):
    """La ludothèque : un damier, un dé géant, des pions et des dominos."""
    for i in range(6):                                    # le damier
        for j in range(6):
            f.boite('#3A2A1E' if (i + j) % 2 else CREME, -1.25 + i * 0.9, -1.85 + j * 0.9, 0, 0.9, 0.9, 0.12)
    f.boite(BOIS_F, 1.0, 0.4, -0.02, 5.9, 5.9, 0.1)
    dx, dy, dz, d = 2.0, 1.6, 0.12, 1.7                   # le dé : six dessus, trois devant, deux sur le côté
    f.boite(BLANC, dx, dy, dz, d, d, d, rz=0.35)
    def point(u, v, face):
        c, s = cos(0.35), sin(0.35)
        if face == 'haut':
            x, y, z = dx + u * c - v * s, dy + u * s + v * c, dz + d + 0.01
            f.cyl(NOIR, x, y, z, 0.15, 0.04, n=8)
        elif face == 'avant':
            x, y, z = dx + u * c + (d / 2 + 0.01) * s, dy + u * s - (d / 2 + 0.01) * c, dz + d / 2 + v
            f.cyl(ROUGE, x, y, z - 0.02, 0.15, 0.04, n=8, rx=pi / 2, rz=0.35)
        else:
            x, y, z = dx - (d / 2 + 0.01) * c - u * s, dy - (d / 2 + 0.01) * s + u * c, dz + d / 2 + v
            f.cyl(NOIR, x, y, z - 0.02, 0.15, 0.04, n=8, rx=pi / 2, rz=0.35 + pi / 2)
    for u in (-0.45, 0.45):
        for v in (-0.5, 0.0, 0.5):
            point(u, v, 'haut')
    for u, v in ((-0.5, 0.5), (0.0, 0.0), (0.5, -0.5)):
        point(u, v, 'avant')
    for u, v in ((-0.4, 0.4), (0.4, -0.4)):
        point(u, v, 'cote')
    for x, y, c in ((-0.8, -1.4, ROUGE), (0.1, -0.5, BLEU), (-0.8, 0.4, JAUNE), (1.0, -1.4, VERT)):   # les pions
        f.cyl(c, x, y, 0.12, 0.34, 0.14, n=10)
        f.cyl(c, x, y, 0.26, 0.26, 0.8, n=10, r2=0.1)
        f.sphere(c, x, y, 1.22, 0.24, sub=1)
    for k, (a, b) in enumerate(((3, 5), (5, 2), (2, 6))):   # trois dominos debout, prêts à tomber
        x, y, rz = -2.5 + k * 0.25, 1.6 + k * 0.75, 0.25 + k * 0.1
        f.boite('#2A2D3A', x, y, 0, 0.9, 0.22, 1.8, rz=rz)
        f.boite(BLANC, x + 0.12 * sin(rz), y - 0.12 * cos(rz), 0.88, 0.7, 0.03, 0.05, rz=rz)
        for n, z0 in ((a, 1.35), (b, 0.45)):
            for q in range(min(n, 3)):
                f.sphere(BLANC, x + 0.13 * sin(rz) + (q - 1) * 0.22 * cos(rz), y - 0.13 * cos(rz) + (q - 1) * 0.22 * sin(rz), z0, 0.07, sub=0)
    return []


def mesures(f):
    """L'atelier des mesures : la grande règle, la balance à plateaux, le pot gradué et le mètre ruban."""
    f.boite(JAUNE, 0.3, 1.9, 0, 6.0, 0.16, 1.1)           # la règle graduée, debout au fond
    for k in range(21):
        h = 0.5 if k % 5 == 0 else 0.26
        f.boite(NOIR, -2.5 + k * 0.28, 1.8, 1.1 - h, 0.05, 0.03, h)
    bx, by = -0.9, -0.2                                   # la balance : socle, colonne, fléau penché, deux plateaux
    f.cyl(BOIS_F, bx, by, 0, 1.0, 0.2, n=10)
    f.cyl(GRIS, bx, by, 0.2, 0.12, 2.6, n=6)
    f.sphere(JAUNE, bx, by, 2.9, 0.2, sub=1)
    pente = 0.16
    f.boite(GRIS, bx, by, 2.68, 3.6, 0.14, 0.12, ry=pente)
    for s in (-1, 1):
        ex_, ez_ = bx + s * 1.75, 2.74 - s * 1.75 * sin(pente)
        for d in (-0.5, 0.5):
            f.tube(GRIS, (ex_, by, ez_), (ex_ + d, by, ez_ - 1.3), 0.025, n=3)
        f.cyl(JAUNE, ex_, by, ez_ - 1.42, 0.75, 0.12, n=10, r2=0.6)
        if s > 0:                                         # le plateau lourd : une citrouille
            f.sphere(ORANGE, ex_, by, ez_ - 0.95, 0.42, sub=1, ez=0.8)
            f.cyl(VERT, ex_, by, ez_ - 0.66, 0.05, 0.16, n=4)
        else:                                             # le plateau léger : deux masses marquées
            f.cyl('#B88A3A', ex_ - 0.2, by, ez_ - 1.3, 0.2, 0.36, n=8)
            f.cyl('#B88A3A', ex_ + 0.25, by, ez_ - 1.3, 0.14, 0.26, n=8)
    px, py = 2.3, -1.4                                    # le pot gradué, à moitié plein
    f.cyl('#6EC6E8', px, py, 0, 0.62, 0.8, n=10)
    f.cyl('#DCEFF8', px, py, 0.8, 0.64, 0.9, n=10, vitre=True)
    for k in range(4):
        f.boite(ROUGE, px - 0.2, py - 0.63, 0.35 + k * 0.38, 0.3 if k % 2 else 0.46, 0.03, 0.05)
    f.boite('#DCEFF8', px + 0.82, py, 0.7, 0.14, 0.14, 0.9, vitre=True)
    f.cyl(ROUGE, -2.6, -2.0, 0.5, 0.5, 0.36, n=12, rx=pi / 2)                # le mètre ruban, déroulé sur le sol
    f.boite(JAUNE, -1.2, -2.0, 0.02, 2.4, 0.3, 0.04)
    for k in range(8):
        f.boite(NOIR, -2.2 + k * 0.3, -2.1, 0.06, 0.04, 0.14, 0.01)
    f.cyl(BOIS, 2.9, 0.7, 0, 0.06, 1.9, n=5)              # la toise et son bonhomme
    f.boite(BOIS, 2.9, 0.7, 1.5, 0.9, 0.1, 0.1)
    f.sphere(BLEU, 3.25, 0.5, 0.55, 0.3, sub=1, ez=1.6)
    f.sphere('#F1DFAE', 3.25, 0.5, 1.25, 0.24, sub=1)
    return []


def fractions(f):
    """La pizzeria des fractions : la pizza géante dont une part s'écarte, le four, la pelle et le gâteau coupé."""
    f.cyl(BOIS, 0, -0.4, 0, 2.5, 0.18, n=16)              # la planche ronde
    n = 8
    for k in range(n):                                    # huit parts ; l'une est tirée à l'écart
        a = (k + 0.5) * 2 * pi / n
        d = 0.9 if k == 0 else 0.0
        cx, cy = d * cos(a), -0.4 + d * sin(a)
        for q in range(1, 5):                             # la part : des rangs de croûte, du centre vers le bord
            r = q * 0.52
            l = 2 * r * sin(pi / n) * 0.92
            f.boite('#F2C45A' if q < 4 else '#C98B3E', cx + (r - 0.26) * cos(a), cy + (r - 0.26) * sin(a), 0.18, 0.5, l, 0.16 if q < 4 else 0.26, rz=a)
        f.cyl(ROUGE, cx + 1.25 * cos(a), cy + 1.25 * sin(a), 0.34, 0.17, 0.05, n=8)
        f.cyl(ROUGE, cx + 0.7 * cos(a - 0.12), cy + 0.7 * sin(a - 0.12), 0.34, 0.13, 0.05, n=8)
        f.sphere(NOIR if k % 2 else VERT, cx + 1.6 * cos(a + 0.12), cy + 1.6 * sin(a + 0.12), 0.38, 0.09, sub=0)
    fx, fy = 0.6, 2.6                                     # le four à bois
    f.boite('#B5583A', fx, fy, 0, 2.6, 1.8, 0.9)
    f.sphere('#C96A48', fx, fy, 0.9, 1.3, sub=1, ey=0.7, ez=0.85)
    f.cyl('#2A2D3A', fx, fy - 0.85, 0.95, 0.62, 0.2, n=10, rx=pi / 2, ey=0.8)
    f.sphere(ORANGE, fx, fy - 0.8, 1.2, 0.3, sub=0, vitre=True)
    f.cyl('#8C5A44', fx + 0.6, fy + 0.3, 1.6, 0.22, 1.3, n=6)
    f.tube(BOIS, (-3.0, -2.2, 0.1), (-1.4, -2.9, 0.1), 0.07, n=5)            # la pelle
    f.cyl(BOIS, -3.4, -2.02, 0.05, 0.6, 0.08, n=10)
    gx, gy = 2.9, -1.9                                    # le gâteau : un quart s'en va
    f.cyl(BLANC, gx, gy, 0, 0.95, 0.08, n=12)
    for k in range(4):
        a = (k + 0.5) * pi / 2
        d = 0.45 if k == 3 else 0.0
        f.boite(ROSE, gx + d * cos(a) + 0.33 * cos(a), gy + d * sin(a) + 0.33 * sin(a), 0.08, 0.6, 0.6, 0.55, rz=a + pi / 4)
        f.sphere(ROUGE, gx + (d + 0.38) * cos(a), gy + (d + 0.38) * sin(a), 0.74, 0.12, sub=0)
    return []


def rythmes(f):
    """Le carnaval des rythmes : le gros tambour, les congas, les maracas, le xylophone et les fanions."""
    f.cyl(ROUGE, 0, 0.6, 0.5, 1.5, 1.2, n=14, rx=pi / 2)                    # la grosse caisse, debout
    f.cyl(CREME, 0, -0.03, 0.5, 1.38, 0.06, n=14, rx=pi / 2)
    f.cyl(JAUNE, 0, -0.08, 1.45, 0.5, 0.05, n=5, rx=pi / 2)
    for s in (-1, 1):
        f.boite(BOIS_F, s * 0.9, 0.6, 0, 0.2, 1.3, 0.5)
    for x, y, h, c in ((-2.5, -0.6, 1.9, ORANGE), (-1.7, -1.3, 1.6, JAUNE)):  # deux congas
        f.cyl(c, x, y, 0, 0.42, h * 0.5, n=10, r2=0.58)
        f.cyl(c, x, y, h * 0.5, 0.58, h * 0.5, n=10, r2=0.5)
        f.cyl(CREME, x, y, h, 0.52, 0.07, n=10)
        f.cyl(NOIR, x, y, h * 0.5 - 0.04, 0.6, 0.08, n=10)
    for k, c in enumerate((ROUGE, ORANGE, JAUNE, VERT, BLEU, VIOLET)):       # le xylophone
        l = 1.5 - k * 0.14
        f.boite(c, 1.5 + k * 0.36, -1.7, 0.42, 0.3, l, 0.1)
    f.boite(BOIS_F, 2.4, -1.25, 0, 2.4, 0.14, 0.42)
    f.boite(BOIS_F, 2.4, -2.15, 0, 2.4, 0.14, 0.42)
    for s, c in ((0, VERT), (1, ROSE)):                   # les maracas
        x = -0.5 + s * 0.8
        f.tube(BOIS, (x, -2.4, 0.1), (x + 0.3, -2.4, 0.95), 0.07, n=5)
        f.sphere(c, x + 0.4, -2.4, 1.25, 0.34, sub=1, ez=1.2)
    f.cyl(NOIR, 2.9, 1.2, 0, 0.3, 0.08, n=8)              # la cymbale sur son pied
    f.cyl(GRIS, 2.9, 1.2, 0, 0.04, 2.3, n=5)
    f.cyl(JAUNE, 2.9, 1.2, 2.3, 0.85, 0.12, n=14, r2=0.1)
    for s in (-1, 1):                                     # les mâts et la guirlande de fanions
        f.cyl(BOIS, s * 3.3, 2.3, 0, 0.07, 3.4, n=5)
    for k, c in enumerate((ROUGE, JAUNE, BLEU, VERT, ORANGE, VIOLET, ROSE)):
        x = -2.85 + k * 0.95
        z = 3.3 - 0.5 * (1 - ((k - 3) / 3.0) ** 2)
        f.cyl(c, x, 2.3, z - 0.5, 0.3, 0.5, n=3, r2=0.0, rx=pi, ey=0.2)
    f.tube(NOIR, (-3.3, 2.3, 3.4), (0, 2.3, 2.85), 0.025, n=3)
    f.tube(NOIR, (0, 2.3, 2.85), (3.3, 2.3, 3.4), 0.025, n=3)
    return []


def aeroport(f):
    """L'aéroport des petits pilotes : la piste, le petit avion, la tour de contrôle et la manche à air."""
    f.boite('#4A4F5C', 0, -1.4, 0, 6.6, 1.5, 0.08)        # la piste et ses bandes
    for k in range(5):
        f.boite(BLANC, -2.4 + k * 1.2, -1.4, 0.08, 0.6, 0.14, 0.02)
    ax, ay, az = -0.6, -1.4, 0.55                         # l'avion
    f.tube(BLANC, (ax - 1.5, ay, az + 0.15), (ax + 1.2, ay, az), 0.36, r2=0.3, n=8)
    f.sphere(BLANC, ax + 1.2, ay, az, 0.3, sub=1, ex=1.6)
    f.sphere('#8FD0F2', ax + 0.75, ay, az + 0.22, 0.24, sub=1, ex=1.5, vitre=True)
    f.boite(ROUGE, ax - 0.1, ay, az - 0.05, 0.75, 3.6, 0.1)
    f.boite(ROUGE, ax - 1.5, ay, az + 0.2, 0.45, 1.4, 0.08)
    f.boite(ROUGE, ax - 1.55, ay, az + 0.3, 0.5, 0.08, 0.7)
    for s in (-1, 1):
        f.cyl(NOIR, ax + 0.2, ay + s * 0.5, 0.2, 0.18, 0.12, n=8, rx=pi / 2)
        f.tube(GRIS, (ax + 0.2, ay + s * 0.5, 0.2), (ax + 0.2, ay + s * 0.3, az - 0.1), 0.04, n=4)
    f.boite(NOIR, ax + 1.68, ay, az - 0.55, 0.06, 0.14, 1.1, rx=0.5)       # l'hélice
    f.sphere(JAUNE, ax + 1.72, ay, az, 0.1, sub=0)
    tx, ty = 2.3, 1.6                                     # la tour de contrôle
    f.cyl(CREME, tx, ty, 0, 0.6, 2.6, n=8, r2=0.48)
    f.cyl('#8FD0F2', tx, ty, 2.6, 0.95, 0.7, n=8, r2=1.05, vitre=True)
    f.cyl(ROUGE, tx, ty, 3.3, 1.12, 0.16, n=8)
    f.cyl(GRIS, tx, ty, 3.46, 0.04, 0.8, n=4)
    f.sphere(ROUGE, tx, ty, 4.3, 0.1, sub=0, vitre=True)
    mx, my = -2.7, 1.5                                    # la manche à air
    f.cyl(GRIS, mx, my, 0, 0.06, 2.4, n=5)
    for k, c in enumerate((ROUGE, BLANC, ROUGE, BLANC)):
        f.cyl(c, mx + 0.2 + k * 0.36, my, 2.25 - k * 0.05, 0.26 - k * 0.04, 0.36, n=8, r2=0.22 - k * 0.04, ry=pi / 2)
    for k, c in enumerate((BLEU, ORANGE, VERT)):          # les valises
        f.boite(c, -0.4 + k * 0.75, 1.5, 0, 0.6, 0.35, 0.5 + 0.12 * k)
        f.boite(NOIR, -0.4 + k * 0.75, 1.5, 0.5 + 0.12 * k, 0.24, 0.08, 0.1)
    return []


def pompiers(f):
    """La caserne des pompiers : la caserne et sa grande porte, le camion rouge, la grande échelle, la borne."""
    f.boite(ROUGE, -1.2, 1.3, 0, 3.6, 2.4, 2.4)           # la caserne
    f.boite(CREME, -1.2, 1.3, 2.4, 3.9, 2.7, 0.25)
    f.boite('#3A3F4C', -1.2, 0.08, 0, 2.4, 0.1, 1.9)      # la grande porte
    for k in range(4):
        f.boite(GRIS, -1.2, 0.02, 0.2 + k * 0.45, 2.3, 0.04, 0.06)
    f.cyl(GRIS, 0.9, 1.9, 2.65, 0.07, 1.6, n=5)           # le mât et la sirène
    f.sphere(BLEU, 0.9, 1.9, 4.3, 0.2, sub=0, vitre=True)
    cx, cy = 1.6, -1.5                                    # le camion
    f.boite(ROUGE, cx, cy, 0.35, 3.2, 1.3, 1.0)
    f.boite(ROUGE, cx + 1.15, cy, 1.35, 0.9, 1.3, 0.6)
    f.boite('#8FD0F2', cx + 1.62, cy, 1.4, 0.04, 1.1, 0.42, vitre=True)
    f.boite(BLANC, cx, cy - 0.66, 0.75, 3.2, 0.03, 0.16)
    f.sphere(BLEU, cx + 1.15, cy, 2.02, 0.16, sub=0, vitre=True)
    for sx in (-1.0, 1.05):
        for sy in (-0.66, 0.66):
            f.cyl(NOIR, cx + sx, cy + sy, 0.35, 0.35, 0.2, n=10, rx=pi / 2)
    for sy in (-0.28, 0.28):                              # la grande échelle, dressée vers l'arrière
        f.tube(GRIS, (cx + 0.6, cy + sy, 1.4), (cx - 2.2, cy + sy, 3.6), 0.05, n=4)
    for k in range(7):
        t = k / 6.0
        f.tube(GRIS, (cx + 0.6 - 2.8 * t, cy - 0.28, 1.4 + 2.2 * t), (cx + 0.6 - 2.8 * t, cy + 0.28, 1.4 + 2.2 * t), 0.035, n=3)
    f.tube(JAUNE, (-2.9, -1.6, 0.12), (-0.6, -2.5, 0.12), 0.09, n=5)         # le tuyau et la borne
    f.cyl(ROUGE, -3.0, -1.5, 0, 0.22, 0.8, n=8)
    f.sphere(ROUGE, -3.0, -1.5, 0.82, 0.22, sub=0)
    f.cyl(JAUNE, -2.3, -0.5, 0.5, 0.34, 0.3, n=10, r2=0.4)                   # le casque sur son plot
    f.sphere(JAUNE, -2.3, -0.5, 0.82, 0.32, sub=1)
    f.cyl(BOIS, -2.3, -0.5, 0, 0.2, 0.5, n=6)
    return []


def hasard(f):
    """La fête foraine du hasard : la roue de la chance, le stand de pêche aux canards, les dés."""
    for s in (-1, 1):                                     # les montants de la roue
        f.tube(BOIS_F, (s * 1.1, 1.5, 0), (0, 1.5, 2.4), 0.1, n=5)
    f.cyl(BLANC, 0, 1.5, 2.4, 1.8, 0.16, n=16, rx=pi / 2)                   # la roue : huit pastilles de couleur
    f.cyl(ROUGE, 0, 1.56, 2.4, 1.92, 0.08, n=16, rx=pi / 2)
    for k, c in enumerate((ROUGE, JAUNE, BLEU, VERT, ROUGE, ORANGE, ROUGE, VIOLET)):
        a = (k + 0.5) * 2 * pi / 8
        f.cyl(c, 1.15 * cos(a), 1.42, 2.4 + 1.15 * sin(a), 0.42, 0.06, n=10, rx=pi / 2)
    f.cyl(JAUNE, 0, 1.4, 2.4, 0.24, 0.1, n=8, rx=pi / 2)
    f.cyl(ROUGE, 0, 1.36, 4.2, 0.16, 0.4, n=3, r2=0.0, rx=pi)                # la flèche
    sx, sy = -2.4, -1.2                                   # le stand de pêche aux canards
    f.boite(BLEU, sx, sy, 0, 2.0, 1.4, 0.6)
    f.boite('#6EC6E8', sx, sy, 0.6, 1.8, 1.2, 0.05, vitre=True)
    for k, (dx, dy) in enumerate(((-0.5, 0.2), (0.3, -0.25), (0.5, 0.3))):
        f.sphere(JAUNE, sx + dx, sy + dy, 0.75, 0.18, sub=0, ex=1.3)
        f.sphere(JAUNE, sx + dx + 0.14, sy + dy, 0.95, 0.11, sub=0)
        f.cyl(ORANGE, sx + dx + 0.26, sy + dy, 0.92, 0.05, 0.1, n=4, ry=pi / 2)
    for ex_ in (-0.95, 0.95):
        f.cyl(BLANC, sx + ex_, sy + 0.65, 0, 0.06, 2.3, n=5)
    for k in range(5):                                    # l'auvent rayé
        f.boite(ROUGE if k % 2 == 0 else BLANC, sx - 0.8 + k * 0.4, sy + 0.3, 2.2, 0.4, 1.5, 0.1, rx=-0.25)
    for (dx, dy, c, rz) in ((2.2, -1.6, BLANC, 0.3), (3.0, -0.8, ROUGE, -0.4)):   # deux gros dés
        f.boite(c, dx, dy, 0, 0.9, 0.9, 0.9, rz=rz)
        pc = NOIR if c == BLANC else BLANC
        for (u, v) in ((-0.22, -0.22), (0, 0), (0.22, 0.22)):
            f.cyl(pc, dx + u * cos(rz) - v * sin(rz), dy + u * sin(rz) + v * cos(rz), 0.9, 0.09, 0.03, n=6)
    for k, c in enumerate((ROUGE, BLEU, JAUNE, VERT)):    # le bocal de boules
        f.sphere(c, 0.6 + (k % 2) * 0.3, -2.3 + (k // 2) * 0.28, 0.2 + (k // 2) * 0.22, 0.17, sub=0)
    f.cyl('#DCEFF8', 0.75, -2.15, 0, 0.5, 0.75, n=10, vitre=True)
    return []


def olympiades(f):
    """Les olympiades des animaux : le podium, la piste, les haies, la flamme et la cible."""
    for k, (x, h, c) in enumerate(((0, 1.3, JAUNE), (-1.3, 0.9, GRIS), (1.3, 0.6, '#C98B5E'))):   # le podium
        f.boite(BLANC, x, 1.4, 0, 1.3, 1.2, h)
        f.boite(c, x, 0.78, h - 0.45, 0.6, 0.04, 0.3)
        f.sphere(c, x, 1.4, h + 0.42, 0.3, sub=1, ez=1.3)                    # un champion sur chaque marche
        f.sphere(CREME, x, 1.4, h + 1.0, 0.22, sub=1)
    for k in range(3):                                    # trois couloirs de piste
        f.boite('#D9643A', 0, -1.3 - k * 0.62, 0, 6.4, 0.56, 0.06)
        f.boite(BLANC, 0, -1.0 - k * 0.62, 0.05, 6.4, 0.05, 0.03)
    for k in range(3):                                    # les haies
        x = -1.9 + k * 1.9
        for sy in (-1.55, -1.05):
            f.cyl(BLANC, x, sy, 0, 0.05, 0.8, n=4)
        f.boite(BLEU, x, -1.3, 0.72, 0.08, 0.62, 0.16)
    f.cyl(GRIS, -2.9, 1.6, 0, 0.14, 2.4, n=6)             # la vasque et sa flamme
    f.cyl(GRIS, -2.9, 1.6, 2.4, 0.3, 0.5, n=8, r2=0.6)
    f.sphere(ORANGE, -2.9, 1.6, 3.2, 0.42, sub=0, ez=1.5, vitre=True)
    f.sphere(JAUNE, -2.9, 1.6, 3.1, 0.24, sub=0, ez=1.4, vitre=True)
    tx, ty = 3.0, 1.3                                     # la cible de tir à l'arc
    for s in (-1, 1):
        f.tube(BOIS, (tx + s * 0.5, ty + 0.4, 0), (tx, ty, 1.6), 0.06, n=4)
    for k, c in enumerate((BLANC, BLEU, ROUGE, JAUNE)):
        f.cyl(c, tx, ty - 0.06 - k * 0.03, 1.3, 0.8 - k * 0.2, 0.06, n=12, rx=pi / 2)
    f.sphere(ORANGE, 2.6, -0.3, 0.3, 0.3, sub=1)          # le ballon
    return []


def maison(f):
    """La maison des grands : la petite maison, le fil à linge, la table mise et le panier."""
    f.boite(CREME, -1.3, 1.5, 0, 3.0, 2.2, 1.9)           # la maison
    f.toit(ROUGE, -1.3, 1.5, 1.9, 3.4, 2.6, 1.2)
    f.boite(BLEU, -1.9, 0.38, 0, 0.7, 0.08, 1.25)
    f.sphere(JAUNE, -1.68, 0.32, 0.62, 0.06, sub=0)
    f.boite('#8FD0F2', -0.6, 0.38, 0.8, 0.8, 0.06, 0.7, vitre=True)
    f.boite(BOIS, -0.6, 0.34, 0.72, 0.95, 0.1, 0.1)
    f.cyl('#B5583A', -0.5, 2.0, 2.3, 0.22, 1.0, n=6)
    for x in (1.0, 3.3):                                  # le fil à linge
        f.cyl(BOIS, x, 1.6, 0, 0.07, 2.2, n=5)
    f.tube(NOIR, (1.0, 1.6, 2.1), (3.3, 1.6, 2.1), 0.02, n=3)
    for k, (c, l, h) in enumerate(((ROUGE, 0.5, 0.6), (JAUNE, 0.24, 0.5), (BLEU, 0.55, 0.7), (VERT, 0.24, 0.5))):
        f.boite(c, 1.35 + k * 0.52, 1.6, 2.1 - h, l, 0.05, h)
    tx, ty = 1.6, -1.4                                    # la table mise
    f.cyl(BOIS, tx, ty, 0.75, 1.15, 0.1, n=12)
    f.cyl(BOIS_F, tx, ty, 0, 0.16, 0.75, n=6)
    for k in range(4):
        a = k * pi / 2 + 0.4
        f.cyl(BLANC, tx + 0.72 * cos(a), ty + 0.72 * sin(a), 0.85, 0.28, 0.04, n=10)
        f.cyl((ROUGE, BLEU, VERT, JAUNE)[k], tx + 0.36 * cos(a + 0.5), ty + 0.36 * sin(a + 0.5), 0.85, 0.09, 0.2, n=6)
        f.boite((ROUGE, BLEU, VERT, JAUNE)[k], tx + 1.6 * cos(a), ty + 1.6 * sin(a), 0, 0.5, 0.5, 0.48, rz=a)
    px, py = -2.4, -1.6                                   # le panier à linge et les chaussures
    f.cyl('#C9A26A', px, py, 0, 0.5, 0.7, n=10, r2=0.62)
    f.sphere(ROSE, px - 0.1, py, 0.75, 0.3, sub=0)
    f.sphere(BLANC, px + 0.2, py + 0.1, 0.8, 0.24, sub=0)
    for s in (0, 1):
        f.boite(ROUGE, -1.0 + s * 0.42, -0.6, 0, 0.3, 0.6, 0.22)
        f.boite(BLANC, -1.0 + s * 0.42, -0.82, 0.22, 0.3, 0.16, 0.05)
    return []


def studio(f):
    """Le studio de dessin animé : le grand écran, la pellicule, la caméra, le clap et le zootrope."""
    for s in (-1, 1):                                     # l'écran et son image
        f.cyl(NOIR, s * 2.0, 1.9, 0, 0.08, 3.4, n=5)
    f.boite(BLANC, 0, 1.9, 1.2, 3.9, 0.1, 2.2)
    f.boite('#8FD0F2', 0, 1.84, 1.3, 3.7, 0.04, 2.0)
    f.boite('#7CC46A', 0, 1.8, 1.3, 3.7, 0.04, 0.5)
    f.cyl(JAUNE, 1.2, 1.78, 2.8, 0.3, 0.05, n=10, rx=pi / 2)
    for k in range(3):                                    # la balle qui rebondit : trois poses
        f.sphere(ROUGE, -1.3 + k * 0.8, 1.74, (2.1, 2.75, 2.2)[k], 0.2, sub=0, ey=0.3)
    for k in range(7):                                    # la pellicule déroulée au sol
        x = -2.7 + k * 0.62
        f.boite('#2A2D3A', x, -2.3, 0.02, 0.62, 0.8, 0.05)
        f.boite((JAUNE, ORANGE, ROSE, VIOLET, BLEU, VERT, JAUNE)[k], x, -2.3, 0.07, 0.46, 0.5, 0.02)
    cx, cy = -2.3, -0.3                                   # la caméra sur son trépied
    for a in (0.5, 2.6, 4.7):
        f.tube(GRIS, (cx + 0.6 * cos(a), cy + 0.6 * sin(a), 0), (cx, cy, 1.5), 0.05, n=4)
    f.boite('#2A2D3A', cx, cy, 1.5, 0.6, 1.0, 0.6)
    f.cyl(GRIS, cx, cy + 0.5, 1.8, 0.2, 0.4, n=8, rx=-pi / 2)
    for dy in (-0.25, 0.25):
        f.cyl('#2A2D3A', cx, cy + dy, 2.45, 0.34, 0.14, n=10, ry=pi / 2)
    zx, zy = 2.4, -0.4                                    # le zootrope
    f.cyl(BOIS_F, zx, zy, 0, 0.5, 0.12, n=8)
    f.cyl(BOIS, zx, zy, 0.12, 0.08, 0.9, n=5)
    zoo = Forme()
    zoo.cyl(VIOLET, 0, 0, 0, 0.9, 0.1, n=14)
    for k in range(10):
        a = k * 2 * pi / 10
        zoo.boite(VIOLET if k % 2 else JAUNE, 0.86 * cos(a), 0.86 * sin(a), 0.1, 0.1, 0.4, 0.7, rz=a)
    f.boite('#2A2D3A', 0.4, -0.9, 0, 0.9, 0.12, 0.6, rz=0.3)                # le clap
    f.boite(BLANC, 0.4, -0.9, 0.6, 0.9, 0.12, 0.14, rz=0.3, ry=-0.3)
    return [('tourne_studio', zoo, (zx, zy, 1.0), {'axe': 'y', 'vitesse': 1.2})]


def calcul(f):
    """La course des dragons : le petit dragon, son nid d'œufs, le boulier de perles et l'arche d'arrivée."""
    f.sphere(VERT, 0, 0.6, 0.75, 0.85, sub=1, ex=1.3, ez=0.9)                # le dragon
    f.sphere(VERT, 1.15, 0.6, 1.55, 0.52, sub=1)
    f.sphere('#B8E08A', 0.1, 0.5, 0.55, 0.6, sub=1, ex=1.2, ez=0.8)
    f.tube(VERT, (-1.0, 0.6, 0.6), (-2.2, 0.9, 0.2), 0.3, r2=0.05, n=6)
    for s in (-1, 1):
        f.sphere(BLANC, 1.45, 0.6 + s * 0.22, 1.72, 0.12, sub=0)
        f.sphere(NOIR, 1.53, 0.6 + s * 0.22, 1.73, 0.06, sub=0)
        f.cyl(JAUNE, 1.05, 0.6 + s * 0.25, 1.95, 0.09, 0.32, n=4, r2=0.0)
        f.boite(ORANGE, -0.1, 0.6 + s * 0.95, 1.2, 0.9, 0.08, 0.8, rx=s * 0.6)
        f.cyl(VERT, 0.5, 0.6 + s * 0.5, 0, 0.2, 0.4, n=6)
    for k in range(4):
        f.cyl(ORANGE, -0.6 + k * 0.4, 0.6, 1.4 - abs(k - 1.5) * 0.12, 0.12, 0.26, n=4, r2=0.0)
    nx, ny = -2.2, -1.5                                   # le nid et ses œufs
    f.cyl(BOIS, nx, ny, 0, 0.9, 0.3, n=10, r2=1.0)
    for k, c in enumerate((BLEU, ROSE, JAUNE)):
        f.sphere(c, nx - 0.35 + k * 0.35, ny + (k % 2) * 0.2, 0.5, 0.26, sub=1, ez=1.35)
    bx, by = 2.2, -1.6                                    # le boulier
    for s in (-1, 1):
        f.boite(BOIS_F, bx + s * 1.0, by, 0, 0.14, 0.3, 1.9)
    for r in range(3):
        z = 0.5 + r * 0.55
        f.tube(GRIS, (bx - 1.0, by, z), (bx + 1.0, by, z), 0.03, n=3)
        for k in range(4):
            f.sphere((ROUGE, JAUNE, BLEU)[r], bx - 0.75 + k * 0.3 + (0.5 if k > 1 + r % 2 else 0), by, z, 0.14, sub=0)
    for s in (-1, 1):                                     # l'arche d'arrivée
        f.cyl(ROUGE, s * 1.7, 2.6, 0, 0.1, 2.6, n=5)
    for k in range(6):
        f.boite(NOIR if k % 2 else BLANC, -1.42 + k * 0.57, 2.6, 2.2, 0.57, 0.08, 0.4)
    return []


def dessin(f):
    """J'apprends à dessiner : le grand carnet sur son chevalet, le crayon géant, la gomme et les feutres."""
    f.boite(BOIS, 0, 1.2, 0, 3.4, 0.3, 0.3)
    f.boite(BLANC, 0, 1.3, 0.3, 3.2, 0.14, 2.6, rx=-0.12)                   # la feuille et le chat dessiné
    f.cyl(NOIR, -0.3, 1.02, 1.45, 0.62, 0.05, n=14, rx=pi / 2)
    f.cyl(BLANC, -0.3, 0.99, 1.45, 0.54, 0.05, n=14, rx=pi / 2)
    for s in (-1, 1):
        f.cyl(NOIR, -0.3 + s * 0.4, 0.95, 1.95, 0.2, 0.05, n=3, rx=pi / 2, rz=pi)
        f.sphere(NOIR, -0.3 + s * 0.2, 0.93, 1.55, 0.07, sub=0)
    f.boite(NOIR, -0.3, 0.93, 1.25, 0.3, 0.04, 0.05)
    for k in range(6):                                    # la spirale du carnet
        f.cyl(GRIS, -1.4 + k * 0.56, 0.95, 2.86, 0.1, 0.06, n=6, rx=pi / 2)
    f.tube(JAUNE, (1.2, -0.6, 0.5), (2.6, 0.5, 3.0), 0.26, n=6)             # le crayon géant
    f.tube('#F1DFAE', (1.2, -0.6, 0.5), (0.98, -0.77, 0.1), 0.26, r2=0.08, n=6)
    f.tube(NOIR, (0.98, -0.77, 0.1), (0.93, -0.81, 0.0), 0.08, r2=0.0, n=6)
    f.tube(ROSE, (2.6, 0.5, 3.0), (2.75, 0.62, 3.27), 0.26, n=6)
    f.boite(ROSE, -2.4, -1.5, 0, 1.0, 0.6, 0.4, rz=0.4)                     # la gomme
    f.boite(BLEU, -2.52, -1.55, 0, 0.5, 0.62, 0.42, rz=0.4)
    for k, c in enumerate((ROUGE, ORANGE, VERT, BLEU, VIOLET)):              # les feutres dans leur pot
        f.tube(c, (-0.2 + k * 0.12, -2.2, 0.5), (-0.5 + k * 0.27, -2.2 + (k % 2) * 0.15, 1.5), 0.07, n=5)
    f.cyl(GRIS, 0.05, -2.2, 0, 0.42, 0.75, n=10)
    return []


def internet(f):
    """L'internet malin : la grande antenne, l'écran, la boîte aux messages et les câbles qui relient tout."""
    for k in range(3):                                    # le pylône
        f.tube(GRIS, (-1.6 + (0.5 if k == 0 else -0.5 if k == 1 else 0), 1.6 + (0.4 if k == 2 else -0.3), 0), (-1.6, 1.6, 3.6), 0.05, n=4)
    f.cyl(GRIS, -1.6, 1.6, 3.6, 0.04, 0.8, n=4)
    f.sphere(ROUGE, -1.6, 1.6, 4.45, 0.12, sub=0, vitre=True)
    for k in range(3):                                    # les ondes
        f.cyl('#8FD0F2', -1.6, 1.6, 3.5 + k * 0.3, 0.5 + k * 0.35, 0.04, n=12, vitre=True)
    ex_, ey_ = 1.4, 1.3                                   # le grand écran
    f.boite('#2A2D3A', ex_, ey_, 0.6, 2.6, 0.2, 1.8)
    f.boite('#8FD0F2', ex_, ey_ - 0.11, 0.72, 2.3, 0.04, 1.55, vitre=True)
    f.boite(BLANC, ex_ - 0.4, ey_ - 0.14, 1.2, 0.9, 0.03, 0.6)             # une enveloppe à l'écran
    f.cyl(ROUGE, ex_ + 0.6, ey_ - 0.14, 1.5, 0.22, 0.04, n=10, rx=pi / 2)
    f.boite('#2A2D3A', ex_, ey_, 0, 0.3, 0.3, 0.6)
    f.boite('#2A2D3A', ex_, ey_, 0, 1.2, 0.6, 0.1)
    bx, by = -2.4, -1.4                                   # la boîte aux messages et la chouette facteur
    f.cyl(BOIS, bx, by, 0, 0.1, 1.2, n=5)
    f.boite(JAUNE, bx, by, 1.2, 1.0, 0.6, 0.6)
    f.boite(NOIR, bx, by - 0.31, 1.55, 0.6, 0.03, 0.08)
    f.sphere('#B88A5A', bx, by, 2.1, 0.34, sub=1, ez=1.2)
    for s in (-1, 1):
        f.sphere(BLANC, bx + s * 0.14, by - 0.28, 2.25, 0.12, sub=0)
        f.sphere(NOIR, bx + s * 0.14, by - 0.37, 2.25, 0.05, sub=0)
    f.cyl(ORANGE, bx, by - 0.34, 2.1, 0.06, 0.12, n=4, r2=0.0, rx=pi / 2)
    pts = [(-1.6, 1.4, 0.1), (-0.4, 0.2, 0.1), (0.9, -1.0, 0.1), (2.6, -1.6, 0.1), (1.4, 1.0, 0.1), (-2.4, -1.2, 0.1)]
    for (a, b, c) in ((0, 1, BLEU), (1, 2, BLEU), (2, 3, BLEU), (1, 4, VERT), (1, 5, ORANGE)):   # les câbles
        f.tube(c, pts[a], pts[b], 0.07, n=5)
    for k in (1, 2, 3):
        f.sphere(JAUNE, pts[k][0], pts[k][1], 0.2, 0.2, sub=0, vitre=True)
    f.boite(CREME, 2.6, -1.6, 0, 0.9, 0.9, 0.8)           # une petite maison au bout du câble
    f.toit(ROUGE, 2.6, -1.6, 0.8, 1.1, 1.1, 0.5)
    return []


def microscope(f):
    """Le microscope magique : le grand microscope, la loupe, la feuille et la goutte d'eau grossies."""
    f.boite('#2A2D3A', 0, 0.9, 0, 2.2, 1.6, 0.25)         # le socle
    f.tube('#2A2D3A', (0, 1.5, 0.25), (0, 1.3, 3.0), 0.2, n=6)              # la potence
    f.boite(GRIS, 0, 0.7, 1.1, 1.5, 1.2, 0.1)             # la platine
    f.boite('#DCEFF8', 0, 0.6, 1.2, 0.9, 0.4, 0.04, vitre=True)
    f.cyl(VERT, 0, 0.6, 1.24, 0.14, 0.03, n=8)
    f.tube(BLANC, (0, 0.6, 1.5), (0, 0.9, 3.4), 0.26, n=8)                  # le tube optique
    f.tube(GRIS, (0, 0.6, 1.5), (0, 0.55, 1.32), 0.14, n=6)
    f.tube('#2A2D3A', (0, 0.9, 3.4), (0, 0.98, 3.8), 0.2, n=8)
    for s in (-1, 1):
        f.cyl(JAUNE, s * 0.32, 1.35, 1.9, 0.22, 0.14, n=8, ry=pi / 2)
    f.sphere(JAUNE, 0, 0.6, 0.45, 0.18, sub=0, vitre=True)
    lx, ly = -2.5, -1.2                                   # la loupe
    f.cyl('#DCEFF8', lx, ly, 1.6, 0.75, 0.06, n=14, rx=pi / 2, vitre=True)
    f.cyl(ROUGE, lx, ly + 0.04, 1.6, 0.85, 0.08, n=14, rx=pi / 2)
    f.cyl('#DCEFF8', lx, ly - 0.02, 1.6, 0.72, 0.1, n=14, rx=pi / 2, vitre=True)
    f.tube(BOIS, (lx + 0.5, ly, 0.95), (lx + 1.0, ly, 0.2), 0.1, n=5)
    f.sphere(VERT, lx - 0.05, ly + 0.5, 1.5, 0.4, sub=0, ez=1.5, ey=0.2)    # la feuille vue en grand
    gx, gy = 2.4, -1.4                                    # la goutte de mare et ses habitants
    f.sphere('#8FD0F2', gx, gy, 0.75, 0.75, sub=1, ez=1.15, vitre=True)
    f.cyl('#8FD0F2', gx, gy, 1.3, 0.4, 0.6, n=8, r2=0.0, vitre=True)
    f.sphere(VERT, gx - 0.2, gy - 0.5, 0.7, 0.16, sub=0, ex=1.8)
    f.sphere(ROSE, gx + 0.25, gy - 0.5, 0.95, 0.13, sub=0)
    f.sphere(JAUNE, gx + 0.1, gy - 0.55, 0.45, 0.1, sub=0, ex=1.6)
    return []


def metro(f):
    """Le métro des explorateurs : la bouche de métro, la rame sur son viaduc et le plan des lignes."""
    for s in (-1, 1):                                     # le viaduc
        f.boite(GRIS, s * 2.0, 1.6, 0, 0.5, 0.9, 1.3)
    f.boite(GRIS, 0, 1.6, 1.3, 6.4, 1.2, 0.2)
    for k in range(2):                                    # la rame : deux voitures
        x = -1.45 + k * 2.9
        f.boite(BLEU, x, 1.6, 1.6, 2.7, 0.95, 1.0)
        f.boite(BLANC, x, 1.6, 2.6, 2.7, 0.95, 0.12)
        f.boite(JAUNE, x, 1.11, 1.75, 2.7, 0.03, 0.14)
        for q in range(3):
            f.boite('#DCEFF8', x - 0.85 + q * 0.85, 1.11, 2.05, 0.55, 0.04, 0.4, vitre=True)
        for q in (-0.8, 0.8):
            f.cyl(NOIR, x + q, 1.15, 1.6, 0.16, 0.1, n=8, rx=pi / 2)
    f.sphere(JAUNE, 2.85, 1.3, 1.9, 0.1, sub=0, vitre=True)
    mx, my = -1.8, -1.4                                   # la bouche de métro et son escalier
    for k in range(4):
        f.boite(GRIS, mx, my + 0.6 - k * 0.3, -0.05 - k * 0.0, 1.3, 0.3, 0.12 + (3 - k) * 0.1)
    for s in (-1, 1):
        f.boite(VERT, mx + s * 0.75, my, 0, 0.1, 1.5, 0.7)
        f.cyl(VERT, mx + s * 0.75, my - 0.7, 0, 0.07, 2.3, n=5)
    f.boite(VERT, mx, my - 0.7, 2.0, 1.7, 0.1, 0.45)
    f.boite(JAUNE, mx, my - 0.76, 2.1, 1.1, 0.03, 0.22)
    px, py = 1.9, -1.5                                    # le plan des lignes
    for s in (-1, 1):
        f.cyl(GRIS, px + s * 0.9, py, 0, 0.06, 2.0, n=5)
    f.boite(BLANC, px, py, 0.7, 2.0, 0.1, 1.4)
    for (a, b, c) in (((-0.8, 1.0), (0.8, 1.8), ROUGE), ((-0.8, 1.8), (0.8, 1.0), BLEU), ((-0.8, 1.4), (0.8, 1.4), VERT)):
        f.tube(c, (px + a[0], py - 0.07, a[1]), (px + b[0], py - 0.07, b[1]), 0.045, n=4)
    for (u, v) in ((0, 1.4), (-0.8, 1.0), (0.8, 1.8), (-0.8, 1.8), (0.8, 1.0), (-0.8, 1.4), (0.8, 1.4)):
        f.sphere(BLANC if (u, v) != (0, 1.4) else JAUNE, px + u, py - 0.09, v, 0.09, sub=0)
    return []


def facteurs(f):
    """La poste des petits facteurs : la boîte aux lettres géante, le vélo du facteur, les colis et l'enveloppe."""
    f.boite(JAUNE, 0, 1.4, 0.9, 1.7, 1.2, 1.8)            # la boîte aux lettres
    f.cyl(JAUNE, 0, 1.4, 2.7, 0.85, 1.2, n=10, rx=pi / 2, ey=0.5)
    f.boite(NOIR, 0, 0.78, 2.2, 1.1, 0.04, 0.14)
    f.boite(BLEU, 0, 0.78, 1.5, 0.9, 0.04, 0.5)
    f.boite('#2A2D3A', 0, 1.4, 0, 0.4, 0.4, 0.9)
    ex_, ey_ = -2.3, 0.2                                  # l'enveloppe géante, debout
    f.boite(BLANC, ex_, ey_, 0.2, 2.0, 0.12, 1.3, rz=0.5)
    f.cyl(ROUGE, ex_ - 0.05, ey_ - 0.1, 0.85, 0.22, 0.06, n=10, rx=pi / 2, rz=0.5)
    f.boite(ROUGE, ex_ + 0.6, ey_ + 0.26, 1.15, 0.3, 0.05, 0.3, rz=0.5)
    vx, vy = 1.9, -1.5                                    # le vélo et sa sacoche
    for dx in (-0.8, 0.8):
        f.cyl(NOIR, vx + dx, vy, 0.5, 0.5, 0.08, n=14, rx=pi / 2)
        f.cyl(GRIS, vx + dx, vy, 0.5, 0.38, 0.1, n=14, rx=pi / 2)
    f.tube(JAUNE, (vx - 0.8, vy, 0.5), (vx - 0.1, vy, 1.05), 0.05, n=4)
    f.tube(JAUNE, (vx - 0.1, vy, 1.05), (vx + 0.6, vy, 1.2), 0.05, n=4)
    f.tube(JAUNE, (vx + 0.8, vy, 0.5), (vx + 0.6, vy, 1.4), 0.05, n=4)
    f.tube(JAUNE, (vx - 0.1, vy, 1.05), (vx + 0.1, vy, 0.5), 0.05, n=4)
    f.boite(NOIR, vx - 0.15, vy, 1.1, 0.4, 0.2, 0.08)
    f.tube(NOIR, (vx + 0.6, vy - 0.3, 1.42), (vx + 0.6, vy + 0.3, 1.42), 0.04, n=4)
    f.boite('#B88A3A', vx - 0.75, vy - 0.32, 0.6, 0.6, 0.25, 0.5)
    for k, (c, t) in enumerate((('#C9A26A', 0.9), ('#B88A5A', 0.7), ('#C9A26A', 0.5))):   # la pile de colis
        f.boite(c, -0.9 + k * 0.1, -2.0, sum((0.9, 0.7, 0.5)[:k]), t + 0.2, t, t, rz=k * 0.25)
        f.boite(ROUGE, -0.9 + k * 0.1, -2.0, sum((0.9, 0.7, 0.5)[:k]) + t, 0.12, t, 0.02, rz=k * 0.25)
    return []


def espagnol(f):
    """¡Hola! La fiesta des mots : la piñata, la guitare, les fanions et le stand de fruits."""
    for s in (-1, 1):                                     # les mâts, la corde et les fanions
        f.cyl(BOIS, s * 2.8, 1.2, 0, 0.08, 3.8, n=5)
    f.tube(NOIR, (-2.8, 1.2, 3.7), (0, 1.2, 3.3), 0.025, n=3)
    f.tube(NOIR, (0, 1.2, 3.3), (2.8, 1.2, 3.7), 0.025, n=3)
    for k, c in enumerate((ROUGE, JAUNE, VERT, ROSE, BLEU, ORANGE)):
        x = -2.35 + k * 0.94
        f.boite(c, x, 1.2, 3.05 + abs(k - 2.5) * 0.14, 0.5, 0.04, 0.4)
    f.tube(NOIR, (0, 1.2, 3.3), (0, 1.2, 2.6), 0.02, n=3)                   # la piñata : une étoile à sept branches
    f.sphere(ROSE, 0, 1.2, 2.1, 0.5, sub=1)
    for k in range(7):
        a = k * 2 * pi / 7
        c = (JAUNE, VERT, BLEU, ORANGE, VIOLET, ROUGE, JAUNE)[k]
        f.tube(c, (0.4 * cos(a), 1.2, 2.1 + 0.4 * sin(a)), (1.1 * cos(a), 1.2, 2.1 + 1.1 * sin(a)), 0.28, r2=0.0, n=6)
    gx, gy = -2.1, -1.3                                   # la guitare
    f.cyl('#C98B3E', gx, gy, 0.55, 0.55, 0.22, n=12, rx=pi / 2)
    f.cyl('#C98B3E', gx, gy, 1.15, 0.42, 0.22, n=12, rx=pi / 2)
    f.cyl(NOIR, gx, gy - 0.12, 0.95, 0.16, 0.04, n=8, rx=pi / 2)
    f.boite(BOIS_F, gx, gy, 1.5, 0.16, 0.12, 1.3)
    f.boite(BOIS_F, gx, gy, 2.8, 0.26, 0.14, 0.34)
    sx, sy = 2.0, -1.4                                    # le stand de fruits
    f.boite(BOIS, sx, sy, 0, 2.0, 1.1, 0.8)
    for k, c in enumerate((ROUGE, ORANGE, JAUNE, VERT, VIOLET, ORANGE)):
        f.sphere(c, sx - 0.7 + (k % 3) * 0.7, sy - 0.2 + (k // 3) * 0.45, 0.98, 0.2, sub=0)
    for ex_ in (-0.95, 0.95):
        f.cyl(BLANC, sx + ex_, sy + 0.5, 0, 0.05, 2.0, n=4)
    for k in range(5):
        f.boite(VERT if k % 2 == 0 else BLANC, sx - 0.8 + k * 0.4, sy + 0.2, 1.95, 0.4, 1.3, 0.08, rx=-0.25)
    for k, c in enumerate((ROUGE, JAUNE)):                # les maracas
        f.tube(BOIS, (-0.3 + k * 0.6, -2.3, 0.1), (-0.15 + k * 0.6, -2.3, 0.8), 0.06, n=4)
        f.sphere(c, -0.12 + k * 0.6, -2.3, 1.05, 0.28, sub=1, ez=1.2)
    return []


def chantier(f):
    """Le grand chantier : la grue, la pelleteuse, le tas de sable et le mur qui monte."""
    gx, gy = -1.6, 1.4                                    # la grue
    f.boite(GRIS, gx, gy, 0, 1.2, 1.2, 0.3)
    f.boite(JAUNE, gx, gy, 0.3, 0.4, 0.4, 4.6)
    f.boite(JAUNE, gx + 1.3, gy, 4.7, 4.6, 0.3, 0.3)
    f.boite(GRIS, gx - 1.2, gy, 4.3, 0.7, 0.6, 0.6)
    f.tube(NOIR, (gx + 3.0, gy, 4.7), (gx + 3.0, gy, 2.4), 0.03, n=3)
    f.boite('#B5583A', gx + 3.0, gy, 1.9, 0.9, 0.5, 0.5)
    f.tube(GRIS, (gx, gy, 4.9), (gx + 3.5, gy, 4.85), 0.03, n=3)
    px, py = 1.9, -1.5                                    # la pelleteuse
    f.boite(NOIR, px, py, 0, 1.7, 1.2, 0.4)
    f.boite(JAUNE, px - 0.1, py, 0.4, 1.3, 1.0, 0.8)
    f.boite('#8FD0F2', px + 0.25, py - 0.2, 0.8, 0.6, 0.6, 0.6, vitre=True)
    f.tube(JAUNE, (px + 0.5, py + 0.3, 1.1), (px + 1.6, py + 0.3, 2.1), 0.12, n=5)
    f.tube(JAUNE, (px + 1.6, py + 0.3, 2.1), (px + 2.2, py + 0.3, 0.9), 0.1, n=5)
    f.boite(GRIS, px + 2.2, py + 0.3, 0.5, 0.5, 0.5, 0.4, ry=0.5)
    f.cyl('#E2C078', -2.2, -1.6, 0, 1.0, 0.9, n=9, r2=0.1)                  # le tas de sable et la pelle
    f.tube(BOIS, (-1.6, -1.9, 0.2), (-1.2, -2.2, 1.2), 0.05, n=4)
    for r in range(3):                                    # le mur de briques
        for k in range(4 - r):
            f.boite('#C96A48' if (k + r) % 2 else '#B5583A', 0.2 + k * 0.62 + r * 0.31, 0.1, r * 0.32, 0.58, 0.3, 0.3)
    for k in range(3):                                    # les cônes
        f.cyl(ORANGE, -0.6 + k * 0.5, -2.4, 0, 0.16, 0.5, n=6, r2=0.03)
    return []


def egypte(f):
    """Les secrets de la pyramide : la grande pyramide, le sphinx, l'obélisque, les palmiers du Nil."""
    f.pyramide('#E8C877', -0.6, 1.0, 0, 4.4, 4.4, 3.2)
    f.pyramide(JAUNE, -0.6, 1.0, 2.75, 0.62, 0.62, 0.45)
    f.boite('#3A2A1E', -0.6, -1.18, 0, 0.5, 0.1, 0.8)     # l'entrée
    sx, sy = 2.2, -1.5                                    # le sphinx
    f.boite('#D9B45A', sx, sy, 0, 1.0, 2.2, 0.6)
    f.boite('#D9B45A', sx, sy - 0.9, 0.6, 0.7, 0.6, 0.7)
    f.boite(BLEU, sx, sy - 0.95, 1.05, 0.9, 0.5, 0.3)
    f.boite(JAUNE, sx, sy - 1.0, 1.35, 0.7, 0.4, 0.1)
    for s in (-1, 1):
        f.boite('#D9B45A', sx + s * 0.35, sy - 1.4, 0, 0.26, 0.9, 0.3)
    f.boite('#C9A26A', -2.6, -1.4, 0, 0.6, 0.6, 0.3)      # l'obélisque
    f.cyl('#E8C877', -2.6, -1.4, 0.3, 0.26, 2.6, n=4, r2=0.16, rz=pi / 4)
    f.cyl(JAUNE, -2.6, -1.4, 2.9, 0.16, 0.3, n=4, r2=0.0, rz=pi / 4)
    f.boite('#6EC6E8', 0.3, -2.5, 0.02, 3.4, 0.6, 0.04, vitre=True)        # le Nil et sa barque
    f.boite(BOIS, 0.6, -2.5, 0.06, 1.1, 0.34, 0.16)
    f.cyl(BOIS, 0.6, -2.5, 0.2, 0.03, 1.0, n=4)
    f.boite(BLANC, 0.75, -2.5, 0.5, 0.5, 0.03, 0.6)
    return []


def allemand(f):
    """Guten Tag ! Le petit train de la forêt : la locomotive, ses wagons chargés et les sapins."""
    f.boite(BOIS_F, 0, -0.4, 0, 6.4, 0.9, 0.08)           # la voie
    for s in (-0.3, 0.3):
        f.boite(GRIS, 0, -0.4 + s, 0.08, 6.4, 0.07, 0.07)
    lx = 1.9                                              # la locomotive
    f.boite(ROUGE, lx, -0.4, 0.4, 1.7, 0.9, 0.4)
    f.cyl(NOIR, lx + 0.3, -0.4, 0.8, 0.42, 1.1, n=10, ry=pi / 2)
    f.boite(ROUGE, lx - 0.55, -0.4, 0.8, 0.7, 0.9, 1.0)
    f.boite(JAUNE, lx - 0.55, -0.4, 1.8, 0.9, 1.0, 0.12)
    f.cyl(NOIR, lx + 0.7, -0.4, 1.2, 0.14, 0.6, n=6, r2=0.2)
    f.sphere(BLANC, lx + 0.7, -0.4, 2.2, 0.3, sub=0)
    f.sphere(BLANC, lx + 0.45, -0.4, 2.7, 0.22, sub=0)
    for k, c in enumerate((BLEU, VERT, JAUNE)):           # trois wagons : der, die, das
        x = 0.1 - k * 1.3
        f.boite(c, x, -0.4, 0.4, 1.1, 0.85, 0.5)
        if k == 0:
            for q in range(3):
                f.cyl(BOIS, x - 0.3 + q * 0.3, -0.4, 0.9, 0.14, 0.8, n=6, rx=pi / 2)
        elif k == 1:
            for q in range(3):
                f.sphere((ROUGE, ORANGE, ROUGE)[q], x - 0.3 + q * 0.3, -0.4, 1.05, 0.18, sub=0)
        else:
            f.boite(CREME, x, -0.4, 0.9, 0.6, 0.5, 0.5)
    for x in (lx - 0.5, lx + 0.5, 0.4, -0.2, -0.9, -1.5, -2.2, -2.8):
        for s in (-0.46, 0.46):
            f.cyl(NOIR, x, -0.4 + s, 0.24, 0.2, 0.08, n=8, rx=pi / 2)
    for (x, y, h) in ((-2.4, 1.6, 2.6), (-0.9, 2.2, 3.2), (0.8, 1.7, 2.4), (2.5, 2.0, 2.9)):   # les sapins
        f.cyl(BOIS_F, x, y, 0, 0.14, 0.5, n=5)
        for q in range(3):
            f.cyl('#2F7D4F', x, y, 0.4 + q * h * 0.26, 0.9 - q * 0.22, h * 0.36, n=7, r2=0.05)
    f.cyl(BOIS, -1.9, -2.2, 0, 0.07, 1.6, n=5)            # le panneau de bienvenue et le bretzel
    f.boite(JAUNE, -1.9, -2.2, 1.3, 1.6, 0.1, 0.6)
    f.cyl('#B8763A', 1.2, -2.2, 0.5, 0.42, 0.12, n=10, rx=pi / 2)
    f.cyl('#F6E4A6', 1.2, -2.25, 0.5, 0.26, 0.14, n=10, rx=pi / 2)
    return []


def melodies(f):
    """La boîte à mélodies : la boîte à musique ouverte, son cylindre à picots, la manivelle et l'oiseau qui tourne."""
    bx, by = 0.0, 0.5
    f.boite(BOIS_F, bx, by, 0, 4.4, 3.0, 0.25)            # la boîte
    f.boite(ROUGE, bx, by - 1.35, 0.25, 4.2, 0.2, 1.4)
    f.boite(ROUGE, bx, by + 1.35, 0.25, 4.2, 0.2, 1.4)
    for s in (-1, 1):
        f.boite(ROUGE, bx + s * 2.0, by, 0.25, 0.2, 2.8, 1.4)
        f.boite(JAUNE, bx + s * 1.95, by - 1.48, 0.2, 0.34, 0.1, 1.5)      # les coins dorés
    f.boite(JAUNE, bx, by - 1.48, 0.8, 0.6, 0.1, 0.5)     # la serrure
    f.boite(ROUGE, bx, by + 1.75, 1.6, 4.4, 0.2, 2.6, rx=-0.25)            # le couvercle levé
    f.boite(CREME, bx, by + 1.6, 1.8, 3.8, 0.1, 2.1, rx=-0.25)
    f.cyl(JAUNE, bx - 0.9, by, 1.25, 0.5, 2.0, n=12, ry=pi / 2)            # le cylindre et ses picots
    for q in range(7):
        f.sphere(NOIR, bx - 1.75 + q * 0.28, by - 0.3 + 0.3 * (q % 3), 1.72, 0.09, sub=0)
    f.tube(GRIS, (bx + 2.0, by, 1.0), (bx + 2.9, by, 1.0), 0.09, n=5)      # la manivelle
    f.tube(GRIS, (bx + 2.9, by, 1.0), (bx + 2.9, by, 1.9), 0.09, n=5)
    f.sphere(BLEU, bx + 2.9, by, 2.0, 0.22, sub=1)
    couleurs = (ROUGE, ORANGE, JAUNE, VERT, BLEU)         # un petit carillon devant
    for q, c in enumerate(couleurs):
        f.boite(c, -1.7 + q * 0.6, -2.1, 0.14, 0.46, 1.5 - q * 0.2, 0.12)
    f.boite(BOIS, -0.5, -1.8, 0, 3.2, 0.16, 0.14)
    f.boite(BOIS, -0.5, -2.4, 0, 3.0, 0.16, 0.14)
    for (x, y, z) in ((-2.7, -0.9, 1.6), (2.4, -1.9, 1.2)):                # deux notes de musique
        f.sphere(NOIR, x, y, z, 0.28, sub=1, ez=0.75)
        f.tube(NOIR, (x + 0.24, y, z), (x + 0.24, y, z + 1.2), 0.05, n=4)
        f.boite(NOIR, x + 0.42, y, z + 1.0, 0.4, 0.06, 0.2, ry=0.4)
        f.tube(BOIS, (x, y, 0), (x, y, z - 0.15), 0.04, n=4)
    o = Forme()                                           # l'oiseau sur son plateau tournant
    o.cyl(JAUNE, 0, 0, 0, 0.7, 0.12, n=12)
    o.cyl(GRIS, 0, 0, 0.12, 0.05, 0.5, n=5)
    o.sphere(BLEU, 0, 0, 0.95, 0.42, sub=1, ex=1.2)
    o.sphere(BLEU, 0.42, 0, 1.4, 0.28, sub=1)
    o.cyl(ORANGE, 0.66, 0, 1.4, 0.09, 0.26, n=5, r2=0.01, ry=pi / 2)
    o.boite(BLEU, -0.62, 0, 1.0, 0.5, 0.22, 0.08, ry=0.4)
    return [('tourne_melodies', o, (bx + 1.1, by, 1.3), {'axe': 'y', 'vitesse': 0.8})]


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


def personne(f, x, y, z, corps, jambes, cheveux, peau='#F2C29B', bras=(), pieds=NOIR, jambe=None, s=1.0):
    """Une petite personne debout, face à -y. `bras` : les deux mains (dx, dy, dz depuis l'épaule) ; `jambe` : le pied levé, s'il y en a un."""
    P = lambda dx, dy, dz: (x + dx * s, y + dy * s, z + dz * s)
    appuis = ((-0.13, 0, 0.1), (0.13, 0, 0.1)) if jambe is None else ((-0.06, 0, 0.1), jambe)
    for k, (dx, dy, dz) in enumerate(appuis):
        h = (-0.1, 0.1)[k]
        f.tube(jambes, P(dx, dy, dz), P(h, 0, 0.72), 0.1 * s, 0.13 * s, n=7)
        f.sphere(pieds, *P(dx, dy - 0.05, dz - 0.02), 0.12 * s, sub=1, ey=1.4, ez=0.7)
    f.tube(corps, P(0, 0, 0.62), P(0, 0, 1.22), 0.24 * s, 0.2 * s, n=8)
    for k, (dx, dy, dz) in enumerate(bras):
        e = (-0.2, 0.2)[k]
        f.tube(corps, P(e, 0, 1.14), P(e + dx * 0.85, dy * 0.85, 1.14 + dz * 0.85), 0.1 * s, 0.075 * s, n=6)
        f.sphere(peau, *P(e + dx, dy, 1.14 + dz), 0.1 * s, sub=1)
    f.sphere(peau, *P(0, 0, 1.52), 0.3 * s, sub=2)
    f.sphere(cheveux, *P(0, 0.07, 1.62), 0.31 * s, sub=2, ez=0.9)
    for c in (-1, 1):
        f.sphere(NOIR, *P(c * 0.11, -0.27, 1.52), 0.035 * s, sub=0)


def karate(f):
    """Le dojo : bois, papier et grand toit ; devant, le tatami et deux karatékas ; sur le côté, les ceintures dans l'ordre."""
    bois, tuile, papier, py = '#7B4B2E', '#34507A', '#FBF3DF', 1.35
    f.boite(PIERRE, 0, py, 0, 6.0, 3.5, 0.25)
    f.boite(BOIS, 0, py, 0.25, 5.7, 3.2, 0.2)             # le plancher, qui dépasse : on y laisse ses chaussures
    f.boite(papier, 0, py + 0.2, 0.45, 4.9, 2.4, 1.75)
    av = py + 0.2 - 1.2
    for x in (-2.45, -1.25, 1.25, 2.45):                  # la charpente
        f.boite(bois, x, av - 0.04, 0.45, 0.16, 0.16, 1.75)
    f.boite(bois, 0, av - 0.04, 2.05, 5.1, 0.18, 0.16)
    for s in (-1, 1):                                     # les cloisons de papier, éclairées la nuit
        f.boite('#F6D58A', s * 1.85, av - 0.02, 0.62, 1.0, 0.08, 1.3, vitre=True)
        for k in (-1, 0, 1):
            f.boite(bois, s * 1.85 + k * 0.33, av - 0.07, 0.62, 0.05, 0.05, 1.3)
        for k in range(3):
            f.boite(bois, s * 1.85, av - 0.07, 0.62 + k * 0.62, 1.0, 0.05, 0.05)
    f.boite('#3A2A22', 0, av - 0.02, 0.45, 2.3, 0.06, 1.55)
    for s in (-1, 1):                                     # le rideau de l'entrée, fendu
        f.boite(T_BLEU, s * 0.56, av - 0.1, 1.42, 1.06, 0.05, 0.6)
        disque(f, BLANC, s * 0.56, av - 0.14, 1.72, 0.18, 0.04, n=12)
    f.pyramide(tuile, 0, py, 2.2, 7.0, 4.5, 0.95, r2=0.36)     # deux toits l'un sur l'autre
    f.boite(papier, 0, py + 0.1, 3.0, 3.0, 1.5, 0.5)
    f.toit(tuile, 0, py + 0.1, 3.5, 4.1, 2.6, 1.0)
    f.boite('#22365A', 0, py + 0.1, 4.42, 4.3, 0.24, 0.2)
    for s in (-1, 1):
        f.cyl(OR, s * 2.15, py + 0.1, 4.5, 0.14, 0.42, n=5, r2=0.03)
        for t in (-1, 1):
            f.cyl('#22365A', s * 3.4, py + t * 2.15, 2.16, 0.16, 0.42, n=4, r2=0.0)
        f.boite(NOIR, s * 2.95, av - 0.75, 1.75, 0.03, 0.03, 0.45)      # les lanternes
        f.sphere(ROUGE, s * 2.95, av - 0.75, 1.5, 0.27, sub=1, ez=1.25, vitre=True)
        f.cyl(NOIR, s * 2.95, av - 0.75, 1.13, 0.12, 0.08, n=6)
    for i in range(3):                                    # le tatami bleu, son carré rouge
        for j in range(2):
            bord = i != 1
            f.boite('#3E7CC4' if bord else '#D9483E', -1.25 + i * 1.25, -2.7 + j * 1.25, 0, 1.2, 1.2, 0.14)
    gi, blond, brun = '#FFFFFF', '#5B3A24', '#23202A'
    personne(f, -0.95, -2.0, 0.14, gi, gi, brun, bras=((0.62, -0.12, -0.04), (0.02, -0.26, -0.24)), pieds='#F2C29B', s=0.98)       # coup de poing
    f.cyl('#2A2D3A', -0.95, -2.0, 0.72, 0.265, 0.12, n=8)
    f.boite('#2A2D3A', -0.87, -2.26, 0.5, 0.07, 0.05, 0.26)
    personne(f, 0.95, -2.0, 0.14, gi, gi, blond, peau='#A56A43', bras=((-0.1, -0.3, 0.02), (0.3, -0.08, -0.22)), pieds='#A56A43', jambe=(-0.85, -0.1, 1.0), s=0.98)      # coup de pied
    f.cyl('#5DAA5A', 0.95, -2.0, 0.72, 0.265, 0.12, n=8)
    f.boite('#5DAA5A', 1.03, -2.26, 0.5, 0.07, 0.05, 0.26)
    for s in (-1, 1):                                     # les ceintures, de la blanche à la noire
        f.boite(bois, 2.95 + s * 0.98, -1.5, 0, 0.12, 0.12, 1.75)
        f.boite(bois, 2.95 + s * 0.98, -1.5, 0, 0.14, 0.7, 0.1)
    f.boite(bois, 2.95, -1.5, 1.65, 2.25, 0.14, 0.12)
    for k, c in enumerate(('#FFFFFF', '#F6C85F', '#F28C38', '#5DAA5A', '#4A90D9', '#7A4A2B', '#2A2D3A')):
        for t in (-1, 1):
            f.boite(c, 2.2 + k * 0.25, -1.5 + t * 0.09, 0.55 + 0.12 * (t > 0), 0.17, 0.04, 1.13)
        f.boite(c, 2.2 + k * 0.25, -1.5, 1.76, 0.17, 0.2, 0.04)
    return []


def danse(f):
    """Le studio de danse : la façade vitrée, le miroir et la barre, et un parquet rond où l'on tourne."""
    rose, prune, py = '#F4B8CC', '#8C4A8E', 1.45
    f.boite(PIERRE, 0, py, 0, 6.0, 3.1, 0.25)
    f.boite(rose, 0, py, 0.25, 5.6, 2.7, 2.9)
    av = py - 1.35
    f.boite(BLANC, 0, py, 3.1, 5.9, 3.0, 0.2)
    f.boite(prune, 0, py, 3.3, 5.6, 2.7, 0.25)
    for x in (-1.85, 0, 1.85):                            # trois hautes baies en arc
        f.boite(BLANC, x, av - 0.02, 0.4, 1.36, 0.1, 1.55)
        disque(f, BLANC, x, av - 0.02, 1.95, 0.68, 0.1, n=16)
        f.boite('#BFE3F2', x, av - 0.06, 0.5, 1.12, 0.1, 1.45, vitre=True)
        disque(f, '#BFE3F2', x, av - 0.06, 1.95, 0.56, 0.1, n=16, vitre=True)
        f.boite(BLANC, x, av - 0.12, 0.5, 0.06, 0.05, 1.95)
        f.boite(BLANC, x, av - 0.12, 1.9, 1.12, 0.05, 0.06)
    f.boite(prune, 0, av - 0.05, 2.68, 5.6, 0.1, 0.12)
    n = Forme()                                           # sur le toit, une note qui tourne
    for x in (-0.42, 0.42):
        n.sphere(prune, x, 0, 0.2, 0.3, sub=1, ex=1.25, ey=0.6)
        n.boite(prune, x + 0.28, 0, 0.2, 0.12, 0.14, 1.45)
    n.boite(prune, 0.28, 0, 1.5, 0.96, 0.16, 0.28)
    f.cyl(OR, 0, py, 3.55, 0.07, 1.85, n=8)
    f.cyl('#D9A066', 0, -1.55, 0, 2.05, 0.2, n=24)        # le parquet
    f.cyl('#F0C48A', 0, -1.55, 0.2, 1.88, 0.05, n=24)
    mx, my, ma = -2.75, -0.95, radians(40)                # le miroir et la barre, tournés vers le parquet
    f.boite(OR, mx, my, 0.05, 1.9, 0.1, 1.95, rz=ma)
    f.boite('#D3EEF9', mx + 0.05 * sin(ma), my - 0.05 * cos(ma), 0.17, 1.7, 0.1, 1.7, rz=ma)
    bx, by = mx + 0.4 * sin(ma), my - 0.4 * cos(ma)
    for s in (-1, 1):
        f.cyl(BOIS_F, bx + s * 0.8 * cos(ma), by + s * 0.8 * sin(ma), 0, 0.05, 0.95, n=6)
    f.tube(BOIS, (bx - cos(ma), by - sin(ma), 0.95), (bx + cos(ma), by + sin(ma), 0.95), 0.06, n=6)
    f.boite(NOIR, 2.7, -1.5, 0, 0.7, 0.85, 1.0)           # l'enceinte
    for z, r in ((0.35, 0.26), (0.76, 0.15)):
        disque(f, '#8C92A0', 2.7, -1.94, z, r, 0.06, n=12)
    personne(f, 1.0, -1.5, 0.25, '#4A90D9', NOIR, '#23202A', peau='#8A5636', bras=((-0.42, -0.1, 0.5), (0.52, -0.1, 0.36)), pieds=BLANC, jambe=(0.62, -0.05, 0.42), s=0.95)      # il danse le hip-hop
    d = Forme()                                           # elle tourne, un pied au genou, les bras en couronne
    peau = '#F2C29B'
    d.tube(peau, (0, 0, 0.12), (0, 0, 0.85), 0.07, 0.11, n=7)
    d.cyl('#F06C9B', 0, 0, 0, 0.05, 0.2, n=6, r2=0.09)
    d.tube(peau, (0.05, 0, 0.82), (0.46, -0.08, 0.62), 0.1, 0.07, n=6)
    d.tube(peau, (0.46, -0.08, 0.62), (0.08, -0.05, 0.42), 0.07, 0.05, n=6)
    d.cyl('#FFD9E6', 0, 0, 0.86, 0.74, 0.07, n=18, r2=0.5)
    d.cyl('#F06C9B', 0, 0, 0.92, 0.5, 0.1, n=18, r2=0.2)
    d.tube('#F06C9B', (0, 0, 0.95), (0, 0, 1.36), 0.18, 0.17, n=8)
    for s in (-1, 1):
        d.tube(peau, (s * 0.16, 0, 1.32), (s * 0.48, -0.05, 1.72), 0.06, n=6)
        d.tube(peau, (s * 0.48, -0.05, 1.72), (s * 0.12, -0.08, 2.14), 0.055, 0.045, n=6)
        d.sphere(NOIR, s * 0.09, -0.23, 1.64, 0.032, sub=0)
    d.sphere(peau, 0, 0, 1.64, 0.26, sub=2)
    d.sphere('#5B3A24', 0, 0.05, 1.71, 0.27, sub=2, ez=0.9)
    d.sphere('#5B3A24', 0, 0.08, 2.0, 0.13, sub=1)
    return [('tourne_danse', d, (-0.75, -1.75, 0.25), {'axe': 'y', 'vitesse': 1.3}), ('tourne_danse_note', n, (0, py, 3.9), {'axe': 'y', 'vitesse': 0.4})]


def spectacle(f):
    """Le théâtre, rideau ouvert sur Casse-Noisette : le sapin, le soldat de bois et la neige."""
    mur, rouge, py = '#F3E3C3', '#B8283A', 1.1
    f.boite(PIERRE, 0, py, 0, 6.4, 3.9, 0.3)
    f.boite(mur, 0, py + 1.55, 0.3, 5.8, 0.4, 3.5)        # la boîte de scène : fond, côtés, dessus
    for s in (-1, 1):
        f.boite(mur, s * 2.65, py, 0.3, 0.6, 3.3, 3.5)
    f.boite(mur, 0, py, 3.2, 5.9, 3.3, 0.7)
    f.boite('#C98B52', 0, py - 0.1, 0.3, 4.8, 3.3, 0.35)  # le plateau
    f.boite('#22305E', 0, py + 1.3, 0.65, 4.8, 0.12, 2.6) # la nuit au fond, ses étoiles, sa lune
    disque(f, '#FFF2C4', 1.45, py + 1.2, 2.6, 0.32, 0.06, n=14)
    for x, z in ((-1.7, 2.75), (-1.0, 2.35), (-0.3, 2.85), (0.4, 2.45), (0.9, 2.9), (2.0, 2.05), (-2.0, 1.9)):
        disque(f, BLANC, x, py + 1.2, z, 0.06, 0.05, n=5)
    av = py - 1.65
    for s in (-1, 1):                                     # le rideau rouge, ses plis, son embrasse dorée
        for k in range(4):
            x = s * (2.22 - k * 0.24)
            f.cyl(rouge if k % 2 else '#D23B4D', x, av + 0.25, 0.65, 0.16, 2.6 - k * 0.02, n=8, r2=0.13)
        f.tube(OR, (s * 2.36, av + 0.05, 1.45), (s * 1.4, av + 0.05, 1.6), 0.06, n=6)
    for k in range(7):                                    # le lambrequin
        disque(f, rouge if k % 2 else '#D23B4D', -2.04 + k * 0.68, av + 0.05, 3.15, 0.38, 0.12, n=12)
        f.sphere(OR, -2.04 + k * 0.68, av - 0.02, 2.76, 0.07, sub=0)
    f.boite(mur, 0, av - 0.05, 3.12, 5.9, 0.3, 0.78)
    for s in (-1, 1):                                     # les colonnes
        for x in (2.95, 2.5):
            f.cyl(BLANC, s * x, av - 0.2, 0.3, 0.17, 2.85, n=10)
            f.boite(OR, s * x, av - 0.2, 3.02, 0.44, 0.44, 0.12)
            f.boite(PIERRE, s * x, av - 0.2, 0.3, 0.44, 0.44, 0.14)
    f.boite(OR, 0, py, 3.9, 6.3, 3.8, 0.12)
    f.prisme(mur, [(-3.1, 0), (3.1, 0), (0, 1.35)], 0.5, 0, av + 0.05, 4.02)      # le fronton et ses deux masques
    f.toit('#7A3345', 0, py + 0.35, 4.0, 3.0, 6.3, 1.4, rz=pi / 2)
    for s, c in ((-1, OR), (1, '#E8EDF5')):
        x, y, z = s * 0.52, av - 0.26, 4.55
        f.sphere(c, x, y, z, 0.42, sub=2, ey=0.35, ez=1.12)
        for t in (-1, 1):
            disque(f, NOIR, x + t * 0.15, y - 0.13, z + 0.1, 0.07, 0.08, n=8)
        for k in range(5):                                # l'un rit, l'autre pleure
            a = (k - 2) / 2
            f.boite(NOIR, x + a * 0.2, y - 0.14, z - 0.2 + s * -0.1 * a * a + (0.06 if s > 0 else -0.03), 0.11, 0.08, 0.07)
    for k in range(9):                                    # la rampe : des lampes qui s'allument la nuit
        f.sphere('#FFE08A', -2.0 + k * 0.5, av - 0.05, 0.72, 0.09, sub=1, vitre=True)
    for k in range(3):                                    # l'escalier
        f.boite('#B5ADA0', 0, av - 0.45 - k * 0.32, 0, 2.6 + k * 0.4, 0.34, 0.33 - k * 0.1)
    z0, sy = 0.65, py - 0.45                              # le sapin de Casse-Noisette
    f.cyl(BOIS_F, 0.95, sy, z0, 0.12, 0.3, n=6)
    for r, z, h in ((0.7, 0.22, 0.7), (0.54, 0.6, 0.62), (0.36, 0.98, 0.5)):
        f.cyl('#2F8F5B', 0.95, sy, z0 + z, r, h, n=9, r2=0.05)
    for k in range(11):
        a, h = k * 2.4, 0.28 + k * 0.1
        r = 0.7 - k * 0.055
        f.sphere((ROUGE, OR, BLEU)[k % 3], 0.95 + r * cos(a), sy + r * sin(a), z0 + h, 0.075, sub=1)
    f.sphere(OR, 0.95, sy, z0 + 1.54, 0.13, sub=0)
    nx, ny = -0.75, py - 0.75                             # le casse-noisette, au garde-à-vous
    for s in (-1, 1):
        f.boite(BLANC, nx + s * 0.13, ny, z0 + 0.1, 0.2, 0.22, 0.5)
        f.boite(NOIR, nx + s * 0.13, ny - 0.04, z0, 0.22, 0.32, 0.22)
        f.boite(ROUGE, nx + s * 0.37, ny, z0 + 0.6, 0.16, 0.2, 0.58)
        f.sphere(OR, nx + s * 0.35, ny, z0 + 1.18, 0.14, sub=1, ez=0.6)
        f.sphere('#F2C29B', nx + s * 0.37, ny, z0 + 0.56, 0.09, sub=0)
        f.sphere(NOIR, nx + s * 0.1, ny - 0.22, z0 + 1.5, 0.045, sub=0)
        f.boite(BLANC, nx + s * 0.16, ny - 0.02, z0 + 1.28, 0.12, 0.36, 0.42)
    f.boite(ROUGE, nx, ny, z0 + 0.58, 0.54, 0.34, 0.62)
    f.boite(BLANC, nx, ny - 0.18, z0 + 0.74, 0.12, 0.03, 0.42)
    f.boite(OR, nx, ny, z0 + 0.62, 0.57, 0.37, 0.09)
    f.boite('#F2C29B', nx, ny, z0 + 1.22, 0.38, 0.36, 0.42)
    f.boite(BLANC, nx, ny - 0.19, z0 + 1.27, 0.24, 0.05, 0.12)
    f.boite(NOIR, nx, ny - 0.19, z0 + 1.4, 0.3, 0.05, 0.05)
    f.cyl(NOIR, nx, ny, z0 + 1.63, 0.23, 0.42, n=10)
    f.cyl(OR, nx, ny, z0 + 1.63, 0.25, 0.08, n=10)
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
# Les quartiers se suivent autour de l'île : nombres de 220° à 350°, sciences de 350° à 85°, lettres de 85° à 140°,
# puis musique et monde se partagent le secteur de 140° à 220° : la musique à l'intérieur, de 140° à 170°
# (kiosque, piano, portée), le monde au bord de mer (du globe, 151°, au restaurant, 230°) et de 170° à 215°.
LIEUX = [
    ('horloge', 270, 25, 3.6, horloge), ('marche', 250, 31, 4.8, marche), ('patisserie', 290, 31, 4.0, patisserie),
    ('gare', 235, 21.2, 4.6, gare), ('traineau', 339.5, 35.5, 4.2, traineau), ('flocons', 232, 33, 4.2, flocons),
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
    ('echecs', 322, cote(322), 4.6, echecs), ('robot', 257, cote(257), 4.4, robot),
    ('engrenages', 270, cote(270), 4.2, engrenages), ('formes', 297, cote(297), 4.4, formes),
    # les dix-sept lieux suivants (ferme, grammaire, france et abeilles attendent encore leur jeu)
    ('route', 167.5, 33.5, 4.4, route), ('globe', 151.5, cote(151.5), 4.2, globe), ('france', 164, cote(164), 4.3, france),
    ('calendrier', 200.5, 35, 4.4, calendrier), ('chateau', 217.5, cote(217.5), 4.8, chateau), ('solfege', 146.5, 38.5, 4.0, solfege),
    ('lecture', 134, 33.5, 4.3, lecture), ('grammaire', 139, cote(139), 4.2, grammaire),
    ('ferme', 47, 35.5, 4.3, ferme), ('abeilles', 82.5, 32, 4.2, abeilles), ('fusee', 77, cote(77), 4.3, fusee),
    ('sante', 11.5, 37, 4.2, sante), ('matiere', 358, 40.5, 4.2, matiere),
    ('tables', 244, cote(244), 4.2, tables), ('logique', 283, cote(283), 4.4, logique), ('monnaie', 308, 35.5, 4.4, monnaie),
    ('pixel', 335, cote(335), 4.0, pixel),
    ('corps3d', 353.5, 31.5, 4.0, corps3d), ('orthographe', 116.5, 36.5, 4.0, orthographe),
    # la rue des métiers et le restaurant sont du monde : ils ont pris la place du chalet du traîneau et de l'échiquier
    # (nombres), partis sur les deux derniers emplacements libres des nombres, à 339,5° et 322°
    ('cuisine', 230.5, cote(230.5), 4.2, cuisine), ('metiers', 215, 30, 4.2, metiers),
    # sur des îlots, au large de leur quartier (l'île elle-même est pleine)
    ('histoires', 100, round(rivage(radians(100)) + 13.5, 1), 3.6, histoires), ('artistes', 158, round(rivage(radians(158)) + 13.5, 1), 3.6, artistes),
    ('ludotheque', 246, round(rivage(radians(246)) + 13.5, 1), 3.6, ludotheque), ('mesures', 300, round(rivage(radians(300)) + 13.5, 1), 3.6, mesures),
    ('fractions', 273, round(rivage(radians(273)) + 13.5, 1), 3.6, fractions), ('rythmes', 119, round(rivage(radians(119)) + 13.5, 1), 3.6, rythmes),
    ('aeroport', 40, round(rivage(radians(40)) + 13.5, 1), 3.6, aeroport), ('pompiers', 214, round(rivage(radians(214)) + 13.5, 1), 3.6, pompiers),
    ('hasard', 323, round(rivage(radians(323)) + 13.5, 1), 3.6, hasard),
    ('olympiades', 15, round(rivage(radians(15)) + 13.5, 1), 3.6, olympiades), ('maison', 62, round(rivage(radians(62)) + 13.5, 1), 3.6, maison),
    ('studio', 81, round(rivage(radians(81)) + 13.5, 1), 3.6, studio),
    # seconde couronne d'îlots, plus au large
    ('calcul', 287, round(rivage(radians(287)) + 27.0, 1), 3.6, calcul), ('dessin', 199, round(rivage(radians(199)) + 27.0, 1), 3.6, dessin), ('internet', 28, round(rivage(radians(28)) + 27.0, 1), 3.6, internet), ('microscope', 51, round(rivage(radians(51)) + 27.0, 1), 3.6, microscope),
    ('metro', 230, round(rivage(radians(230)) + 27.0, 1), 3.6, metro), ('facteurs', 139, round(rivage(radians(139)) + 27.0, 1), 3.6, facteurs), ('espagnol', 260, round(rivage(radians(260)) + 27.0, 1), 3.6, espagnol),
    ('chantier', 310, round(rivage(radians(310)) + 27.0, 1), 3.6, chantier), ('egypte', 170, round(rivage(radians(170)) + 27.0, 1), 3.6, egypte), ('allemand', 110, round(rivage(radians(110)) + 27.0, 1), 3.6, allemand),
    ('langues', 124.5, round(rivage(radians(124.5)) + 27.0, 1), 3.8, langues),
    ('melodies', 154, round(rivage(radians(154)) + 27.0, 1), 3.6, melodies),
    ('sentier', 336, round(rivage(radians(336)) + 20.0, 1), 3.8, sentier),
    ('karate', 245, round(rivage(radians(245)) + 27.0, 1), 3.8, karate), ('danse', 214.5, round(rivage(radians(214.5)) + 27.0, 1), 3.8, danse), ('spectacle', 184.5, round(rivage(radians(184.5)) + 27.0, 1), 3.8, spectacle),
    ('tresor', 183, round(rivage(radians(183)) + 13.5, 1), 3.2, tresor),      # sur son îlot, au large du quartier du monde
]

# Les emplacements libres : un terre-plein pavé, un panneau à la couleur du quartier, et rien d'autre.
# Pour y installer un jeu : écrire le modèle du lieu ci-dessus, déplacer la ligne dans LIEUX (nom, angle, distance,
# rayon, modèle), ajouter le lieu dans jeux.js (« lieux » et le jeu), puis relancer modeliser_ile.py.
# angle, distance au centre, rayon du terre-plein, quartier
LIBRES = []
QUARTIERS = {'nombres': '#F28C38', 'sciences': '#3FA66B', 'lettres': '#4A90D9', 'musique': '#C65FB0', 'monde': '#E2574C'}

# Le sol d'un terre-plein : pavé clair par défaut ; ici, les lieux qui en veulent un autre (None : l'herbe reste).
SOLS = {'observatoire': None, 'foret': None, 'potager': None, 'dinos': '#F6E4A6', 'safari': '#E8CF86', 'volcan': '#6E5F5A',
        'echecs': '#D9E6C3', 'chateau': None, 'logique': '#E9DFC2', 'ferme': '#E3D29B', 'abeilles': None, 'tresor': '#F6E4A6', 'histoires': '#F6E4A6',
        'artistes': '#F6E4A6', 'ludotheque': '#F6E4A6', 'mesures': '#F6E4A6', 'fractions': '#F6E4A6', 'rythmes': '#F6E4A6',
        'aeroport': '#F6E4A6', 'pompiers': '#F6E4A6', 'hasard': '#F6E4A6',
        'olympiades': '#F6E4A6', 'maison': '#F6E4A6', 'studio': '#F6E4A6',
        'calcul': '#F6E4A6', 'dessin': '#F6E4A6', 'internet': '#F6E4A6', 'microscope': '#F6E4A6', 'metro': '#F6E4A6', 'facteurs': '#F6E4A6', 'espagnol': '#F6E4A6',
        'chantier': '#F6E4A6', 'egypte': '#F6E4A6', 'allemand': '#F6E4A6', 'melodies': '#F6E4A6', 'langues': '#F6E4A6', 'karate': '#F6E4A6', 'danse': '#F6E4A6', 'spectacle': '#F6E4A6', 'sentier': '#F6E4A6'}

# Les lieux bâtis sur un îlot : (nom, rayon de l'îlot).
ILOTS_LIEUX = [('phare', 6.5), ('sentier', 6.6), ('tresor', 6.2), ('histoires', 6.6), ('artistes', 6.6), ('ludotheque', 6.6), ('mesures', 6.6), ('fractions', 6.6), ('rythmes', 6.6), ('aeroport', 6.6), ('pompiers', 6.6), ('hasard', 6.6), ('olympiades', 6.6), ('maison', 6.6), ('studio', 6.6),
               ('calcul', 6.6), ('dessin', 6.6), ('internet', 6.6), ('microscope', 6.6), ('metro', 6.6), ('facteurs', 6.6), ('espagnol', 6.6), ('chantier', 6.6), ('egypte', 6.6), ('allemand', 6.6), ('melodies', 6.6), ('langues', 6.6), ('karate', 6.6), ('danse', 6.6), ('spectacle', 6.6)]
