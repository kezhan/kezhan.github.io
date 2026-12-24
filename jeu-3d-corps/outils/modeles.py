# Le voyage dans le corps — les modèles.  python3 outils/modeles.py [corps|bras|objets]
# Écrit modeles/corps.glb (la peau, les organes, le squelette, les vaisseaux), modeles/bras.glb (le bras et ses deux
# muscles), modeles/objets.glb (le sous-marin, les cellules, la pomme) et modeles/reperes.js (où sont les choses).
# 1 unité = 1 mètre ; l'enfant mesure 1,24 m. Blender : z en haut, il regarde vers -y, sa gauche est en +x.
import os, sys, json, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from corpslib import *

ICI = os.path.dirname(os.path.abspath(__file__))
SORTIE = os.path.join(ICI, '..', 'modeles')
A = np.array
REPERES = {}


def repere(nom, p):
    REPERES[nom] = y3(p)


def chemin(nom, pts, dens=4):
    P, _ = catmull(pts, dens)
    REPERES[nom] = [y3(p) for p in P]


# ----------------------------------------------------------------------------------------------- le corps
EPAULE, COUDE, POIGNET = A([.150, 0, .935]), A([.27, .004, .805]), A([.378, -.012, .685])
U = (POIGNET - COUDE) / np.linalg.norm(POIGNET - COUDE)      # le sens de l'avant-bras
NP = A([-U[2], 0, U[0]])                                     # en travers de la main
MAIN = POIGNET + U * .058
HANCHE, GENOU, CHEVILLE = A([.075, 0, .565]), A([.105, -.004, .315]), A([.13, .008, .06])
SX = A([-1, 1, 1])     # le côté droit : x -> -x


def peau():
    m = Maille()
    m.ajoute(*ellipsoide((0, 0, 1.115), (.108, .113, .118), 3))                 # tête
    m.ajoute(*ellipsoide((0, -.01, 1.07), (.092, .098, .075), 3))               # joues, menton
    for s in (-1, 1):
        m.ajoute(*ellipsoide((s * .108, .012, 1.105), (.017, .023, .034), 2))     # oreilles
    m.ajoute(*ellipsoide((0, -.112, 1.078), (.014, .014, .013), 2))             # nez
    m.ajoute(*capsule((0, .005, .95), (0, .005, 1.03), .043))                   # cou
    # le torse, d'un seul volume : hanches, taille, poitrine (un solide de révolution aplati)
    prof, _ = catmull([(.012, 0, .53), (.098, 0, .545), (.133, 0, .6), (.128, 0, .68), (.127, 0, .76), (.139, 0, .855), (.127, 0, .925), (.08, 0, .968), (.012, 0, .98)], 5)
    V, F = tour([(q[0], q[2]) for q in prof], 40)
    m.ajoute(np.asarray(V) * A([1, .67, 1]) + A([0, -.003, 0]), F)
    for s in (A([1, 1, 1]), SX):
        m.ajoute(*ellipsoide(EPAULE * s, (.048, .046, .046), 2))
        m.ajoute(*capsule(EPAULE * s, COUDE * s, .042, .036))
        m.ajoute(*capsule(COUDE * s, POIGNET * s, .037, .03))
        m.ajoute(*ellipsoide((POIGNET + U * .046) * s, (.036, .021, .044), 3, rot=(0, math.atan2(U[0], U[2]) * s[0], 0)))   # la paume
        for j in range(4):                                                                        # quatre doigts
            e, bout = (j - 1.5) * .0185, .124 - .007 * abs(j - 1.4)
            m.ajoute(*capsule((POIGNET + U * .062 + NP * e * .85) * s, (POIGNET + U * bout + NP * e * 1.25 + A([0, -.006, 0])) * s, .0092, .0078))
        m.ajoute(*capsule((MAIN - U * .014 + A([0, -.014, 0]) + NP * -.02) * s, (MAIN + U * .016 + A([0, -.03, 0]) + NP * -.046) * s, .0115, .0092))   # pouce
        m.ajoute(*capsule(HANCHE * s, GENOU * s, .068, .052))
        m.ajoute(*capsule(GENOU * s, CHEVILLE * s, .052, .04))
        m.ajoute(*ellipsoide(CHEVILLE * s + A([0, -.045, -.03]), (.047, .09, .034), 2))
    return soude(m, .005, lisse=9, tris=12000, couleur=lambda P, N: np.tile(hexa('#ffd9c4'), (len(P), 1)))


def cheveux():
    m = Maille()
    touffes = [(0, .0, 1.215, .075), (.055, -.02, 1.2, .055), (-.055, -.02, 1.2, .055), (.085, .03, 1.165, .05), (-.085, .03, 1.165, .05),
               (0, .07, 1.17, .07), (.05, .085, 1.12, .05), (-.05, .085, 1.12, .05), (0, .1, 1.09, .045),
               (.03, -.075, 1.215, .04), (-.02, -.085, 1.21, .042), (-.06, -.07, 1.2, .034), (.07, -.06, 1.195, .034), (0, -.02, 1.25, .035)]
    for x, y, z, r in touffes:
        m.ajoute(*ellipsoide((x, y, z), (r, r, r * .8), 2))
    brun, clair = A(hexa('#7a4a2b')), A(hexa('#b97a45'))
    return soude(m, .008, lisse=4, tris=1800, couleur=lambda P, N: melange(brun, clair, (N[:, 2] * .5 + .5) ** 2))


def visage(objs):
    blanc, noir, iris = hexa('#ffffff'), hexa('#2a2233'), hexa('#5b3a24')
    for s, nom in ((1, 'oeil_g'), (-1, 'oeil_d')):
        m = Maille()
        c = A([s * .041, -.103, 1.098])
        m.ajoute(*ellipsoide(c, (.017, .011, .019), 3), blanc)
        m.ajoute(*ellipsoide(c + A([-s * .002, -.0075, -.002]), (.0105, .006, .0115), 2), iris)
        m.ajoute(*ellipsoide(c + A([-s * .002, -.0115, -.002]), (.0058, .003, .0064), 2), noir)
        m.ajoute(*ellipsoide(c + A([s * .003, -.0135, .004]), (.0026, .0016, .0026), 1), blanc)
        objs.append(m.objet(nom, origine=c))
        repere(nom, c)
    m = Maille()
    rose = hexa('#d4566a')
    pts = [(-.034, -.1, 1.058), (-.018, -.108, 1.047), (0, -.111, 1.043), (.018, -.108, 1.047), (.034, -.1, 1.058)]
    m.ajoute(*tube(pts, [.003, .0045, .005, .0045, .003], seg=8), rose)
    for s in (-1, 1):      # les sourcils
        m.ajoute(*tube([(s * .025, -.108, 1.139), (s * .042, -.105, 1.142), (s * .06, -.095, 1.132)], [.002, .0038, .002], seg=8), hexa('#7a4a2b'))
    objs.append(m.objet('bouche'))
    repere('bouche', (0, -.112, 1.047))
    repere('nez', (0, -.126, 1.078))
    repere('oreille_g', (.122, .012, 1.105)); repere('oreille_d', (-.122, .012, 1.105))
    repere('main_g', MAIN + A([0, -.02, 0])); repere('main_d', MAIN * SX + A([0, -.02, 0]))
    # la langue : visible seulement dans la mission des sens
    m = Maille()
    V, F = ellipsoide((0, -.112, 1.036), (.014, .012, .013), 3)
    m.ajoute(V, F, melange(A(hexa('#ff8fa0')), A(hexa('#f0607a')), (1.045 - V[:, 2]) / .02))
    objs.append(m.objet('langue', origine=(0, -.112, 1.045)))
    repere('langue', (0, -.118, 1.036))


def cerveau():
    V, F = ico(6)
    P = V * A([.08, .09, .056])
    # deux hémisphères : un sillon au milieu, sur le dessus
    # de longs plis qui serpentent, les mêmes des deux côtés
    X, Y, Z = np.abs(P[:, 0]), P[:, 1], P[:, 2]
    phi = 190 * Y + 120 * Z + 2.3 * np.sin(75 * X + 60 * Z + .7) + 1.7 * np.sin(95 * Z - 55 * Y + 1.9) + .5 * np.sin(120 * X - 90 * Y)
    g = np.abs(np.sin(phi))
    creux = 1 - lissage(g / .5)
    milieu = np.exp(-(P[:, 0] / .0075) ** 2) * np.clip(V[:, 2] * 1.4 + .75, 0, 1)
    dessous = lissage((-V[:, 2] - .45) / .3)                      # le dessous est lisse et un peu aplati
    d = .0062 * creux * (1 - dessous) + .012 * milieu
    P = P * (1 - d[:, None] / .08)
    P[:, 2] = np.where(P[:, 2] < -.022, -.022 + (P[:, 2] + .022) * .5, P[:, 2])
    rose, fonce = A(hexa('#f7a8b8')), A(hexa('#c96d86'))
    C = melange(rose, fonce, np.clip(creux * .8 * (1 - dessous) + milieu, 0, 1))
    m = Maille(); m.ajoute(P + A([0, .006, 1.172]), F, C)
    # le cervelet et le tronc
    V2, F2 = ico(3)
    P2 = V2 * A([.046, .034, .028])
    st = .5 + .5 * np.sin(P2[:, 2] * 520)
    m.ajoute(P2 + A([0, .058, 1.122]), F2, melange(A(hexa('#e98da2')), A(hexa('#b9607a')), st * .7))
    m.ajoute(*tube([(0, .034, 1.135), (0, .04, 1.1), (0, .044, 1.07)], [.014, .011, .008], seg=10), hexa('#e9a0aa'))
    repere('cerveau', (0, .006, 1.165))
    return m.objet('cerveau', origine=(0, .006, 1.16))


def poumon(s):
    """s = +1 : le poumon gauche (un peu plus petit, il laisse de la place au cœur)."""
    V, F = ico(4)
    P = V.copy()
    h = (P[:, 2] + 1) / 2
    larg = .5 + .5 * np.sin(np.clip(h, 0, 1) ** .8 * math.pi * .62 + .25)     # pointu en haut, large en bas
    P[:, 0] *= larg; P[:, 1] *= larg
    dedans = -s * P[:, 0]                                                    # vers le milieu du corps
    P[:, 0] = np.where(dedans > 0, P[:, 0] * .5, P[:, 0])                    # la face du milieu est plate
    P[:, 2] = np.where(P[:, 2] < -.55, -.55 + (P[:, 2] + .55) * .25 + .1 * (1 - (P[:, 0] ** 2 + P[:, 1] ** 2)) * 0, P[:, 2])
    R = A([.07, .06, .104]) if s < 0 else A([.066, .06, .1])
    P = P * R
    if s > 0:                                                                # l'encoche du cœur
        d = np.linalg.norm((P - A([-.03, -.04, -.045])) / A([.05, .06, .05]), axis=1)
        P[:, 0] += .018 * np.clip(1 - d, 0, 1)
    c = A([s * .07, .006, .866])
    # les scissures : deux à droite, une à gauche
    plans = [(.35, .55)] if s > 0 else [(.35, .5), (-.05, -.15)]
    sill = np.zeros(len(P))
    for z0, pente in plans:
        sill = np.maximum(sill, np.exp(-(((P[:, 2] / .09) - z0 - pente * (P[:, 1] / .05)) / .045) ** 2))
    P = P * (1 - .05 * sill[:, None])
    rose, clair, fonce = A(hexa('#f0829c')), A(hexa('#ffb0c0')), A(hexa('#c95f7e'))
    C = melange(melange(rose, clair, lissage((P[:, 2] / .09 + .2))), fonce, sill * .7)
    m = Maille(); m.ajoute(P + c, F, C)
    nom = 'poumon_g' if s > 0 else 'poumon_d'
    hile = c + A([-s * .03, 0, .02])
    repere(nom, c)
    return m.objet(nom, origine=hile)


def trachee():
    m = Maille()
    bleu, anneau = A(hexa('#a9d8f0')), A(hexa('#e8f6ff'))
    pts = [(0, -.035, 1.03), (0, -.022, .99), (0, -.012, .95), (0, -.006, .915)]
    V, F = tube(pts, .0105, seg=12, dens=10, bosses=lambda u: 1 + .1 * math.sin(u * 60))
    n = len(V) - 2
    u = np.arange(n) // 12 / (n / 12)
    C = np.vstack([melange(bleu, anneau, .5 + .5 * np.sin(u * 60)), [bleu, bleu]])
    m.ajoute(V, F, C)
    for s in (-1, 1):
        m.ajoute(*tube([(0, -.006, .918), (s * .02, -.002, .895), (s * .042, .002, .876)], [.009, .008, .006], seg=10), bleu)
    chemin('air', [(0, -.22, 1.07), (0, -.128, 1.078), (0, -.08, 1.07), (0, -.045, 1.045)] + pts + [(.03, 0, .885), (.068, .004, .858)])
    repere('trachee', (0, -.018, .975))
    return m.objet('trachee')


def coeur():
    m = Maille()
    c = A([.014, -.034, .842])
    rouge, clair, fonce = A(hexa('#e8475f')), A(hexa('#ff7f8c')), A(hexa('#b9304d'))
    rot = (0.0, .55, 0.0)
    R = rotation(*rot)
    formes = [((.004, 0, -.008), (.03, .028, .04)), ((-.012, -.006, -.002), (.026, .024, .034)),      # ventricules
              ((.016, .004, .026), (.019, .018, .016)), ((-.02, .002, .024), (.019, .018, .016))]     # oreillettes
    for o, r in formes:
        V, F = ellipsoide((0, 0, 0), r, 3)
        m.ajoute((V + A(o)) @ R.T + c, F)

    def col(P, N):
        h = ((P - c) @ R)[:, 2]
        k = melange(fonce, rouge, lissage((h + .045) / .05))
        k = melange(k, clair, np.clip(-N[:, 1], 0, 1) ** 2 * .35)
        return k
    out = soude(m, .0035, lisse=4, tris=2600, couleur=col)
    # les gros vaisseaux : l'aorte (rouge) fait une crosse, l'artère pulmonaire et les veines caves (dessinées en bleu)
    art, vei = hexa('#e8475f'), hexa('#5f8fe0')
    out.ajoute(*tube([c + A([.004, .0, .028]), c + A([.0, .004, .058]), c + A([.012, .018, .078]), c + A([.022, .034, .066]), c + A([.02, .04, .03])],
                     [.0105, .01, .0095, .009, .0085], seg=10), art)
    out.ajoute(*tube([c + A([-.004, -.012, .026]), c + A([.004, -.012, .05]), c + A([.022, .0, .056])], [.0095, .009, .007], seg=10), vei)
    out.ajoute(*tube([c + A([-.024, .006, .03]), c + A([-.026, .008, .07])], [.009, .008], seg=10), vei)
    out.ajoute(*tube([c + A([-.022, .008, -.0]), c + A([-.024, .012, -.04])], [.009, .008], seg=10), vei)
    repere('coeur', c)
    return out.objet('coeur', origine=c)


def foie():
    m = Maille()
    m.ajoute(*ellipsoide((-.05, -.012, .752), (.07, .052, .04), 3, rot=(0, -.2, 0)))
    m.ajoute(*ellipsoide((.012, -.02, .762), (.05, .04, .026), 3, rot=(0, -.25, 0)))
    brun, clair = A(hexa('#b0584a')), A(hexa('#d98a6c'))
    out = soude(m, .005, lisse=5, tris=1400, couleur=lambda P, N: melange(brun, clair, (N[:, 2] * .5 + .5) ** 1.5 * .8))
    repere('foie', (-.04, -.02, .752))
    return out.objet('foie')


OESO = [(0, -.07, 1.045), (0, -.02, 1.03), (0, .012, .99), (0, .02, .93), (.002, .022, .86), (.012, .012, .805), (.024, 0, .782)]
ESTO = [(.024, 0, .782), (.05, -.004, .768), (.07, -.01, .738), (.064, -.016, .705), (.036, -.02, .69), (.012, -.02, .697), (-.004, -.02, .708)]


def tube_digestif(objs):
    rose = A(hexa('#f4a38c'))
    m = Maille(); m.ajoute(*tube(OESO[1:], .0075, seg=10, dens=4), rose)
    objs.append(m.objet('oesophage')); repere('oesophage', (0, .018, .93))
    # l'estomac : une poche en J
    V, F = tube(ESTO, [.012, .03, .04, .037, .026, .016, .011], seg=16, dens=6)
    orange, clair = A(hexa('#ff9f43')), A(hexa('#ffd08a'))
    C = melange(orange, clair, lissage((V[:, 2] - .69) / .09) * .6 + .25 * (.5 + .5 * np.sin(V[:, 2] * 420 + V[:, 0] * 200)))
    m = Maille(); m.ajoute(V, F, C)
    objs.append(m.objet('estomac')); repere('estomac', (.058, -.012, .73))
    # l'intestin grêle : un long tuyau replié
    pts = [ESTO[-1], (-.03, -.03, .69)]
    n = 60
    for i in range(n + 1):
        t = i / n
        pts.append((.058 * math.sin(math.pi * 8 * t + .4) * (1 - .25 * abs(2 * t - 1)), -.036 + .012 * math.cos(math.pi * 16 * t),
                    .672 - .078 * t + .0075 * math.sin(math.pi * 16 * t + 1.2)))
    pts += [(-.052, -.03, .586), (-.074, -.024, .59)]
    V, F = tube(pts, .0115, seg=9, dens=3)
    u = np.arange(len(V)) / len(V)
    C = melange(A(hexa('#ffa98f')), A(hexa('#ffd2bd')), .5 + .5 * np.sin(u * 900))
    m = Maille(); m.ajoute(V, F, C)
    objs.append(m.objet('grele')); repere('grele', (0, -.04, .633))
    grele_pts = pts
    # le gros intestin : il encadre le grêle
    gros = [(-.076, -.024, .578), (-.084, -.022, .62), (-.086, -.02, .668), (-.074, -.022, .7), (-.03, -.03, .704), (.03, -.03, .704),
            (.076, -.022, .7), (.088, -.02, .664), (.086, -.02, .612), (.064, -.012, .578), (.024, .004, .562), (0, .012, .538)]
    V, F = tube(gros, [.019, .02, .02, .019, .018, .018, .019, .019, .018, .016, .013, .01], seg=12, dens=6,
                bosses=lambda u: 1 + .13 * math.sin(u * 95))
    u = np.arange(len(V)) // 12 / (len(V) / 12)
    C = melange(A(hexa('#c9668a')), A(hexa('#e592ae')), .5 + .5 * np.sin(u * 95))
    m = Maille(); m.ajoute(V, F, C)
    objs.append(m.objet('gros')); repere('gros', (.086, -.02, .65))
    repere('gros_fin', (0, .012, .538))
    chemin('digestion', [(0, -.2, 1.047), (0, -.112, 1.047)] + OESO + ESTO[1:] + grele_pts[1::4] + gros, dens=3)
    # où s'arrête chaque organe le long du chemin (pour poser la bouchée) : on cherche le point le plus proche
    P = np.array(REPERES['digestion'])
    for nom, p in (('bouche', (0, -.112, 1.047)), ('oesophage', OESO[4]), ('estomac', ESTO[3]), ('grele', grele_pts[32]), ('gros', gros[7]), ('gros_fin', gros[-1])):
        REPERES.setdefault('digestion_arrets', {})[nom] = int(np.argmin(np.linalg.norm(P - A(y3(p)), axis=1)))


def os_long(a, b, r, tete=1.75, seg=10):
    a = A(a, float); b = A(b, float)
    pts = [a + (b - a) * t for t in (0, .06, .16, .5, .84, .94, 1)]
    return tube(pts, [r * tete * .8, r * tete, r * 1.1, r, r * 1.1, r * tete, r * tete * .8], seg=seg, dens=2)


IVOIRE = A(hexa('#fff4dc'))
OMBRE = A(hexa('#d9c3a0'))


def teinte_os(V, c=None):
    """Ivoire, un peu plus sombre dessous et derrière."""
    k = np.clip((V[:, 1] * 3.5 + .3) * .5 + .15 * np.sin(V[:, 2] * 90), 0, 1)
    return melange(IVOIRE, OMBRE, k * .55)


def squelette(objs):
    def pose(nom, m, rep=None):
        m2 = Maille(); m2.ajoute(A(m.v), m.f, teinte_os(A(m.v)))
        objs.append(m2.objet(nom))
        if rep is not None:
            repere(nom, rep)

    # le crâne : une boîte ronde, une mâchoire, deux orbites
    m = Maille()
    m.ajoute(*ellipsoide((0, .006, 1.142), (.097, .104, .088), 3))
    m.ajoute(*ellipsoide((0, -.03, 1.075), (.07, .068, .05), 3))
    m.ajoute(*ellipsoide((0, -.04, 1.04), (.052, .05, .026), 3))

    def col_crane(P, N):
        C = teinte_os(P)
        noir = A(hexa('#5a4a52'))
        for s in (-1, 1):
            d = np.linalg.norm((P - A([s * .041, -.09, 1.098])) / A([.03, .04, .03]), axis=1)
            C = melange(C, noir, lissage((1 - d) * 3))[:, :] if True else C
        d = np.linalg.norm((P - A([0, -.1, 1.062])) / A([.013, .03, .017]), axis=1)
        C = melange(C, noir, lissage((1 - d) * 3))
        dents = np.exp(-((P[:, 2] - 1.042) / .004) ** 2) * (P[:, 1] < -.05) * (np.abs(P[:, 0]) < .04)
        return melange(C, noir, dents * .6)
    cr = soude(m, .006, lisse=4, tris=3000, couleur=col_crane)
    objs.append(cr.objet('os_crane')); repere('os_crane', (0, 0, 1.15))

    # la colonne : une pile de vertèbres qui dessine un S léger
    m = Maille()
    colonne = []
    for i in range(22):
        t = i / 21
        z = .585 + t * .44
        y = .052 + .014 * math.sin(t * math.pi * 2 + .6) - .02 * t
        colonne.append((0, y, z))
        r = .0145 - .004 * t
        m.ajoute(*ellipsoide((0, y, z), (r, r, .0085), 2))
        m.ajoute(*ellipsoide((0, y + r * 1.25, z), (r * .42, r * .9, .005), 1))
    m.ajoute(*tube(colonne, .006, seg=6, dens=1))
    pose('os_colonne', m, (0, .05, .70))

    # les côtes : dix paires et le sternum
    m = Maille()
    for i in range(10):
        t = i / 9
        z = .935 - t * .145
        w = .072 + .05 * math.sin(min(1, t * 1.25) * math.pi * .56)
        yc = colonne[int(round((z - .585) / .44 * 21))][1]
        av = -.068 - .012 * math.sin(t * math.pi * .7)
        chute = .018 + .03 * t
        if i < 7:
            pts = [(.008, yc, z), (w * .62, yc + .012, z - chute * .15), (w, .01, z - chute * .55), (w * .78, av * .72, z - chute * .95), (.014, av, z - chute * .8)]
        else:      # les côtes du bas ne rejoignent pas directement le sternum
            pts = [(.008, yc, z), (w * .62, yc + .012, z - chute * .15), (w, .01, z - chute * .55), (w * .8, av * .7, z - chute * 1.0), (w * (.52 - .12 * (i - 7)), av * .92, z - chute * (.8 - .1 * (i - 7)))]
        for s in (1, -1):
            V, F = tube([(p[0] * s, p[1], p[2]) for p in pts], [.0052, .0056, .0056, .005, .0042], seg=7, dens=5, aplat=.62)
            m.ajoute(V, F)
    m.ajoute(*tube([(0, -.07, .945), (0, -.08, .88), (0, -.078, .812)], [.012, .011, .007], seg=8, aplat=.45))
    for s in (1, -1):      # les clavicules
        m.ajoute(*tube([(s * .012, -.066, .95), (s * .07, -.05, .962), (s * .135, -.005, .955)], [.0065, .0055, .0065], seg=7))
    pose('os_cotes', m, (.095, -.02, .86))

    # le bassin : la crête de chaque aile, l'anneau du bas, le sacrum
    m = Maille()
    for s in (1, -1):
        m.ajoute(*tube([(s * .012, .048, .64), (s * .05, .04, .668), (s * .092, .012, .664), (s * .108, -.014, .632), (s * .09, -.02, .596), (s * .078, -.008, .578)],
                       [.008, .0085, .009, .009, .0095, .011], seg=8, dens=5))
        V, F = ellipsoide((s * .064, .014, .628), (.04, .008, .034), 3, rot=(.2, 0, -s * .45))
        m.ajoute(V, F)
        m.ajoute(*tube([(s * .078, -.008, .578), (s * .056, -.034, .558), (s * .024, -.044, .548), (0, -.046, .548)], [.011, .0085, .008, .0085], seg=8, dens=4))
        m.ajoute(*tube([(s * .078, -.006, .574), (s * .062, .012, .548), (s * .036, .004, .53), (s * .012, -.03, .536), (0, -.044, .546)], [.0095, .0085, .008, .0075, .008], seg=8, dens=4))
    m.ajoute(*ellipsoide((0, .05, .612), (.03, .014, .04), 3))
    m.ajoute(*ellipsoide((0, .05, .566), (.014, .01, .018), 2))
    pose('os_bassin', m, (0, 0, .6))

    # bras et jambes
    for s, c in ((1, 'g'), (-1, 'd')):
        k = A([s, 1, 1])
        m = Maille()
        m.ajoute(*os_long(EPAULE * k + A([-.006 * s, 0, -.012]), COUDE * k, .0095))
        ra, ul = COUDE * k + A([.008 * s, -.006, -.006]), COUDE * k + A([-.008 * s, .006, .004])
        m.ajoute(*os_long(ra, POIGNET * k + A([.008 * s, -.004, 0]), .0062, 1.5, 8))
        m.ajoute(*os_long(ul, POIGNET * k + A([-.007 * s, .005, 0]), .0056, 1.5, 8))
        m.ajoute(*ellipsoide((POIGNET + U * .016) * k, (.015, .009, .013), 2))
        for j in range(4):       # les doigts
            e = (j - 1.5) * .0085
            d0, d1 = (POIGNET + U * .03 + NP * e) * k, (POIGNET + U * (.098 - .008 * abs(j - 1.2)) + NP * e * 1.5) * k
            m.ajoute(*tube([d0, (d0 + d1) / 2, d1], [.0038, .0032, .003], seg=6, dens=2))
        m.ajoute(*tube([(POIGNET + U * .014 + A([0, -.012, 0])) * k, (POIGNET + U * .05 + A([0, -.034, 0])) * k], [.0038, .003], seg=6, dens=2))
        pose('os_bras_' + c, m, (EPAULE * k + COUDE * k) / 2)
        m = Maille()
        m.ajoute(*os_long(HANCHE * k + A([-.004 * s, 0, .012]), GENOU * k + A([0, 0, .01]), .0125, 1.7))
        m.ajoute(*ellipsoide(HANCHE * k + A([-.022 * s, 0, .022]), (.018, .018, .018), 2))
        pose('os_femur_' + c, m, (HANCHE * k + GENOU * k) / 2)
        m = Maille()
        m.ajoute(*os_long(GENOU * k + A([-.004 * s, 0, -.012]), CHEVILLE * k + A([-.004 * s, 0, 0]), .0105, 1.6))
        m.ajoute(*os_long(GENOU * k + A([.02 * s, .006, -.022]), CHEVILLE * k + A([.016 * s, .004, .004]), .0048, 1.5, 7))
        m.ajoute(*ellipsoide(GENOU * k + A([0, -.03, .002]), (.016, .009, .017), 2))                # la rotule
        m.ajoute(*ellipsoide(CHEVILLE * k + A([0, .004, -.03]), (.02, .03, .016), 2))               # le talon
        for j in range(5):
            o0 = CHEVILLE * k + A([(.016 - j * .008) * s, -.02, -.034])
            o1 = CHEVILLE * k + A([(.026 - j * .012) * s, -.105 + .006 * j, -.046])
            m.ajoute(*tube([o0, (o0 + o1) / 2 + A([0, 0, .004]), o1], [.0048, .004, .0036], seg=6, dens=2))
        pose('os_jambe_' + c, m, (GENOU * k + CHEVILLE * k) / 2)


def vaisseaux(objs):
    art, vei = A(hexa('#ef5468')), A(hexa('#5b8fe6'))
    c = A(REPERES['coeur'])
    c = A([c[0], -c[2], c[1]])
    for nom, coul, dx, dy in (('arteres', art, .0, 0.0), ('veines', vei, -.021, .0)):
        m = Maille()
        o = A([dx, dy, 0])
        bas = [c + A([.02, .04, .03]), (.012, .034, .78), (.008, .034, .7), (.004, .03, .625)] if nom == 'arteres' else [c + A([-.024, .012, -.04]), (-.014, .034, .72), (-.008, .03, .625)]
        m.ajoute(*tube([A(p) + (o if i else 0) for i, p in enumerate(bas)], .008, seg=8), coul)
        for s in (1, -1):
            k = A([s, 1, 1])
            ob = A([-.0155 if nom == 'veines' else 0, dy, 0])
            # vers la jambe
            m.ajoute(*tube([A([.004 * s, .03, .625]) + o, HANCHE * k + A([-.012 * s, .012, .0]) + ob, GENOU * k + A([-.014 * s, .018, 0]) + ob,
                            CHEVILLE * k + A([-.012 * s, .014, .03]) + ob, CHEVILLE * k + A([-.006 * s, -.03, -.01]) + ob],
                           [.0072, .0068, .006, .005, .0038], seg=8), coul)
            # vers le bras
            dep = c + A([.012, .018, .078]) if nom == 'arteres' else c + A([-.026, .008, .07])
            m.ajoute(*tube([dep, A([.06 * s, .01, .945]) + ob * .5, EPAULE * k + A([-.012 * s, .012, -.01]) + ob * 1.1, COUDE * k + A([-.012 * s, -.012, 0]) + ob * 1.1,
                            POIGNET * k + A([-.004 * s, -.012, 0]) + ob * .5, MAIN * k + A([0, -.012, -.01])],
                           [.0068, .0064, .006, .0053, .0044, .0034], seg=8), coul)
            # vers la tête
            m.ajoute(*tube([dep, A([.024 * s, .0, .97]) + ob * .4, A([.034 * s, -.012, 1.03]) + ob * .7, A([.052 * s, -.03, 1.075]) + ob * .3, A([.062 * s, -.028, 1.13])],
                           [.0055, .005, .0045, .0036, .0026], seg=7), coul)
        objs.append(m.objet(nom))
    repere('arteres', (.012, .0, .70)); repere('veines', (-.03, 0, .70))
    # la grande boucle du sang, pour le sous-marin : cœur -> poumons -> cœur -> corps -> cœur
    chemin('sang_poumons', [c, c + A([.004, -.02, .05]), (.07, -.03, .87), (.085, -.045, .84), (.05, -.05, .82), c + A([.01, -.03, 0])])
    chemin('sang_corps', [c + A([.01, -.03, 0]), c + A([.0, -.02, .058]), c + A([.022, .01, .07]), (.012, -.02, .76), (.03, -.07, .66),
                          HANCHE + A([0, -.07, 0]), GENOU + A([0, -.06, .03])])
    chemin('sang_retour', [GENOU + A([0, -.06, .03]), GENOU * SX + A([.03, -.06, .05]), HANCHE * SX + A([0, -.07, 0]), (-.04, -.07, .68), (-.03, -.05, .78), c + A([-.02, -.03, .0])])


def corps():
    vide_scene()
    objs = []
    p = peau(); objs.append(p.objet('peau'))
    objs.append(cheveux().objet('cheveux'))
    visage(objs)
    objs.append(cerveau())
    objs.append(coeur())
    objs.append(poumon(1)); objs.append(poumon(-1))
    objs.append(trachee())
    objs.append(foie())
    tube_digestif(objs)
    squelette(objs)
    vaisseaux(objs)
    repere('poumons', (0, 0, .858))
    return exporte(os.path.join(SORTIE, 'corps.glb'))


# ----------------------------------------------------------------------------------------------- le bras
def bras():
    """Le bras vu de côté : coude à l'origine, épaule en haut (+z), l'avant-bras pend vers -z, le devant est en -y."""
    vide_scene()
    L1, L2 = .30, .25
    m = Maille()                                                   # l'humérus et le coin d'épaule
    m.ajoute(*os_long((0, 0, L1), (0, 0, 0), .014, 1.7, 12))
    m.ajoute(*ellipsoide((0, .012, L1 + .012), (.05, .04, .022), 2))
    m2 = Maille(); m2.ajoute(A(m.v), m.f, teinte_os(A(m.v))); m2.objet('humerus')
    m = Maille()                                                   # l'avant-bras : deux os, la pointe du coude, la main
    m.ajoute(*os_long((.012, -.006, -.012), (.014, -.004, -L2), .0095, 1.5, 10))
    m.ajoute(*os_long((-.012, .006, .0), (-.012, .004, -L2), .0085, 1.5, 10))
    m.ajoute(*ellipsoide((-.012, .02, .012), (.012, .014, .018), 2))
    m.ajoute(*ellipsoide((0, -.002, -L2 - .022), (.026, .012, .016), 2))
    for j in range(4):
        x = .021 - j * .014
        m.ajoute(*tube([(x, -.002, -L2 - .034), (x * 1.1, -.006, -L2 - .07), (x * 1.15, -.016, -L2 - .098 + .008 * abs(j - 1.3))], [.0065, .0055, .005], seg=7))
    m.ajoute(*tube([(.024, -.008, -L2 - .024), (.04, -.022, -L2 - .05), (.042, -.032, -L2 - .072)], [.0065, .0058, .005], seg=7))
    m2 = Maille(); m2.ajoute(A(m.v), m.f, teinte_os(A(m.v))); m2.objet('avantbras')
    # les deux muscles : un fuseau de longueur 1 le long de -y (three.js : +z), que le jeu étire entre ses deux attaches
    for nom, c1, c2, gros in (('biceps', '#f0566d', '#ff9aa5', .15), ('triceps', '#e0506e', '#ff93a8', .135)):
        prof = [(t, .011 + (gros - .011) * lissage(math.sin(math.pi * min(1, max(0, (t - .12) / .72))) ** 1.2)) for t in [i / 20 for i in range(21)]]
        pts = [(0, -t, 0) for t, r in prof]
        V, F = tube(pts, [r for t, r in prof], seg=16, dens=2)
        t = -V[:, 1]
        ang = np.arctan2(V[:, 2], V[:, 0])
        fibres = .5 + .5 * np.sin(ang * 9)
        chair = melange(A(hexa(c1)), A(hexa(c2)), fibres * .55)
        tendon = A(hexa('#fff0dc'))
        bout = np.clip(np.maximum(lissage((.2 - t) / .1), lissage((t - .76) / .08)), 0, 1)
        mm = Maille(); mm.ajoute(V, F, melange(chair, tendon, bout) if False else chair * (1 - bout[:, None]) + tendon[None, :] * bout[:, None])
        mm.objet(nom)
    # la peau, en deux manchons
    m = Maille()
    m.ajoute(*capsule((0, .004, L1 - .01), (0, 0, .0), .062, .05))
    m.ajoute(*ellipsoide((0, .01, L1 + .0), (.075, .068, .06), 3))
    soude(m, .008, lisse=5, tris=1600).objet('peau_haut')
    m = Maille()
    m.ajoute(*capsule((0, 0, 0), (0, 0, -L2), .05, .034))
    m.ajoute(*ellipsoide((.002, -.004, -L2 - .05), (.04, .022, .06), 3))
    m.ajoute(*capsule((.03, -.01, -L2 - .02), (.046, -.03, -L2 - .075), .013, .011))
    soude(m, .008, lisse=5, tris=1800).objet('peau_bas')
    REPERES['bras'] = {
        'biceps': [y3((0, -.03, L1 - .015)), y3((.012, -.014, -.05))],       # attache sur l'épaule ; attache sur l'avant-bras (repère de l'avant-bras)
        'triceps': [y3((0, .036, L1 - .02)), y3((-.012, .034, .022))],
        'epaule': y3((0, 0, L1)), 'main': y3((0, 0, -L2 - .06))}
    return exporte(os.path.join(SORTIE, 'bras.glb'))


# ----------------------------------------------------------------------------------------------- les objets
def objets():
    vide_scene()
    # ---- le sous-marin : longueur 1, le nez vers -y (three.js : +z)
    jaune, soleil, corail, corail2, blanc, nuit = A(hexa('#ffc93c')), A(hexa('#ffe27a')), A(hexa('#ff6f61')), A(hexa('#ff9a8a')), A(hexa('#fffaf0')), A(hexa('#2f4a7a'))
    coque = Maille()

    def forme(V, F, bas, haut):
        Nz = V[:, 2] - V[:, 2].mean(); Nz = Nz / (np.abs(Nz).max() + 1e-9)
        coque.ajoute(V, F, melange(bas, haut, lissage(Nz * .7 + .5)))
    V, F = ellipsoide((0, 0, 0), (.3, .5, .3), 4)
    ventre = lissage((-V[:, 2] - .1) / .12)
    coque.ajoute(V, F, melange(melange(jaune, soleil, lissage(V[:, 2] / .3 * .6 + .4)), blanc, ventre))
    forme(*ellipsoide((0, .34, 0), (.17, .26, .17), 3), jaune, soleil)
    V, F = tour([(.0, -.03), (.298, -.03), (.31, -.015), (.31, .015), (.298, .03), (.0, .03)], 40)       # la ceinture corail
    V = V @ rotation(math.pi / 2, 0, 0).T
    V[:, 0] *= .985; V[:, 2] *= .985
    coque.ajoute(V + A([0, .12, 0]), F, corail)
    for s in (-1, 1):
        forme(*ellipsoide((s * .3, .05, -.1), (.085, .24, .085), 3), corail, corail2)                   # les flotteurs
        forme(*capsule((s * .2, .02, -.06), (s * .3, .05, -.1), .035), corail, corail2)
        forme(*ellipsoide((s * .13, .48, 0), (.15, .1, .022), 3), corail, corail2)                      # les ailerons
    forme(*ellipsoide((0, .47, .13), (.024, .12, .16), 3), corail, corail2)                             # la dérive
    forme(*tube([(0, -.02, .25), (0, -.02, .38), (0, -.035, .415), (0, -.09, .42)], [.034, .034, .036, .04], seg=12), corail, corail2)   # le périscope
    coque.ajoute(*ellipsoide((0, -.118, .42), (.03, .012, .03), 2), nuit)
    coque.objet('sm_coque')
    m = Maille(); m.ajoute(*ellipsoide((0, -.5, -.1), (.06, .02, .06), 3), hexa('#fff6b0')); m.objet('sm_phare')
    # la bulle de verre et le capitaine
    m = Maille(); m.ajoute(*ellipsoide((0, -.2, .17), (.215, .25, .215), 4), hexa('#bfeaff')); m.objet('sm_verre')
    m = Maille()
    m.ajoute(*ellipsoide((0, -.2, .2), (.105, .105, .11), 3), hexa('#8fd6c2'))
    for s in (-1, 1):
        m.ajoute(*ellipsoide((s * .04, -.292, .225), (.026, .014, .03), 2), hexa('#ffffff'))
        m.ajoute(*ellipsoide((s * .04, -.303, .225), (.012, .007, .015), 2), hexa('#2a2233'))
        m.ajoute(*ellipsoide((s * .1, -.2, .26), (.03, .03, .03), 2), hexa('#6fc4ad'))
    m.ajoute(*tube([(-.035, -.296, .17), (0, -.305, .158), (.035, -.296, .17)], [.005, .007, .005], seg=6), hexa('#2a2233'))
    m.objet('sm_pilote')
    # l'hélice : son axe est à l'origine de l'objet
    m = Maille()
    m.ajoute(*ellipsoide((0, .03, 0), (.045, .06, .045), 2), hexa('#ff6f61'))
    for k in range(3):
        a = k * 2 * math.pi / 3
        V, F = ellipsoide((0, 0, 0), (.05, .012, .13), 3)
        V = (V @ rotation(0, .5, 0).T + A([0, .02, .13])) @ rotation(0, a, 0).T
        m.ajoute(V, F, hexa('#fffaf0'))
    m.objet('sm_helice', origine=(0, .6, 0))
    for o in bpy.data.objects:
        if o.name == 'sm_helice':
            pass

    # ---- le globule rouge : un disque creusé des deux côtés (diamètre 1)
    n = 14
    prof = []
    for i in range(n + 1):
        a = -math.pi / 2 + math.pi * i / n
        r = .5 * math.cos(a) if abs(a) > 1.0 else None
    V, F = ico(3)
    rr = np.hypot(V[:, 0], V[:, 1])
    ep = .1 + .1 * lissage(rr / .8) + .02 * np.sin(rr * 3)
    P = np.column_stack([V[:, 0] * .5, V[:, 1] * .5, V[:, 2] * ep * (1.0 + 0 * rr)])
    P[:, 2] *= (.45 + .55 * lissage(rr / .75))
    C = melange(A(hexa('#c8324e')), A(hexa('#ff6b7d')), lissage(rr / .9))
    m = Maille(); m.ajoute(P, F, C); m.objet('globule_rouge')

    # ---- le globule blanc : une boule douce, bosselée, avec deux yeux gentils (diamètre 1)
    V, F = ico(4)
    b = bruit(V, 3.2, 1.0)
    P = V * (.46 + .045 * b[:, None])
    C = melange(A(hexa('#f1ecff')), A(hexa('#c9bdf2')), np.clip(.5 - b * .9, 0, 1))
    m = Maille(); m.ajoute(P, F, C)
    for s in (-1, 1):
        m.ajoute(*ellipsoide((s * .16, -.4, .1), (.085, .05, .1), 3), hexa('#ffffff'))
        m.ajoute(*ellipsoide((s * .16, -.44, .1), (.042, .022, .052), 2), hexa('#2a2233'))
        m.ajoute(*ellipsoide((s * .145, -.46, .125), (.014, .008, .016), 1), hexa('#ffffff'))
        m.ajoute(*ellipsoide((s * .3, -.33, -.06), (.06, .03, .04), 2), hexa('#f5a8c8'))
    m.ajoute(*tube([(-.09, -.45, -.07), (0, -.47, -.12), (.09, -.45, -.07)], [.012, .018, .012], seg=7), hexa('#5a4a7a'))
    m.objet('globule_blanc')

    # ---- deux microbes : un rond à piquants mous, un bâtonnet à cils
    V, F = ico(4)
    D = np.array([[1, 0, 0], [-1, 0, 0], [0, 1, 0], [0, -.5, -.86], [0, -.5, .86], [0, 0, 1], [0, 0, -1], [.58, .58, .58], [-.58, .58, .58], [.58, -.58, .58], [.58, .58, -.58],
                  [-.58, -.58, .58], [-.58, .58, -.58], [.58, -.58, -.58], [-.58, -.58, -.58]])
    pic = np.max(np.clip((V @ D.T - .82) / .18, 0, 1) ** 1.5, axis=1)
    P = V * (.33 + .17 * pic[:, None])
    C = melange(A(hexa('#7fcf5a')), A(hexa('#d9f27a')), pic)
    m = Maille(); m.ajoute(P, F, C)
    for s in (-1, 1):
        m.ajoute(*ellipsoide((s * .12, -.3, .08), (.07, .04, .075), 3), hexa('#ffffff'))
        m.ajoute(*ellipsoide((s * .115, -.335, .07), (.03, .016, .034), 2), hexa('#2a2233'))
        m.ajoute(*tube([(s * .04, -.33, .17), (s * .19, -.31, .205)], [.014, .012], seg=6, dens=2), hexa('#3f7a2e'))     # sourcils froncés
    m.ajoute(*tube([(-.08, -.34, -.1), (0, -.355, -.075), (.08, -.34, -.1)], [.011, .013, .011], seg=6), hexa('#3f7a2e'))
    m.objet('microbe_rond')
    m = Maille()
    prof = [(-.48, .03), (-.46, .1), (-.4, .17), (-.3, .2), (0, .2), (.3, .2), (.4, .17), (.46, .1), (.48, .03)]
    V, F = tube([(x, 0, 0) for x, r in prof], [r for x, r in prof], seg=18, dens=4)
    m.ajoute(V, F, melange(A(hexa('#a57be8')), A(hexa('#d7b8ff')), np.clip(V[:, 2] * 2.5 + .5, 0, 1)))
    for i in range(7):
        x = -.36 + i * .12
        for s in (-1, 1):
            m.ajoute(*tube([(x, 0, s * .17), (x + .02, 0, s * .27), (x - .02, .02, s * .35)], [.022, .016, .01], seg=6, dens=3), hexa('#8a5fd0'))
    for s in (-1, 1):
        m.ajoute(*ellipsoide((s * .11, -.18, .04), (.062, .035, .068), 3), hexa('#ffffff'))
        m.ajoute(*ellipsoide((s * .105, -.21, .03), (.028, .015, .032), 2), hexa('#2a2233'))
        m.ajoute(*tube([(s * .03, -.2, .125), (s * .17, -.185, .16)], [.013, .011], seg=6, dens=2), hexa('#5a3a9a'))
    m.ajoute(*tube([(-.07, -.2, -.08), (0, -.21, -.06), (.07, -.2, -.08)], [.01, .012, .01], seg=6), hexa('#5a3a9a'))
    m.objet('microbe_baton')

    # ---- la bouchée de pomme (diamètre 1 à peu près)
    m = Maille()
    m.ajoute(*ellipsoide((0, 0, 0), (.42, .4, .38), 3))
    m.ajoute(*ellipsoide((.2, .1, .12), (.3, .3, .28), 3))
    m.ajoute(*ellipsoide((-.18, -.05, -.1), (.3, .32, .3), 3))
    rouge, chair = A(hexa('#e8423f')), A(hexa('#fff3c4'))
    b = soude(m, .035, lisse=3, tris=900, couleur=lambda P, N: melange(chair, rouge, lissage((N[:, 2] - .15) / .3)))
    b.objet('bouchee')
    # ---- la pomme entière, pour l'image de départ
    V, F = ico(4)
    P = V * A([.5, .5, .46])
    haut = np.exp(-(np.hypot(V[:, 0], V[:, 1]) / .35) ** 2)
    P[:, 2] -= .12 * haut * np.sign(V[:, 2]) * np.where(V[:, 2] > 0, 1, .5)
    C = melange(A(hexa('#e8423f')), A(hexa('#ffb13c')), np.clip(.5 + .8 * bruit(V, 2.2, 3.0) - V[:, 2] * .3, 0, 1) * .6)
    m = Maille(); m.ajoute(P, F, C)
    m.ajoute(*tube([(0, 0, .36), (.02, 0, .5), (.06, 0, .58)], [.022, .018, .016], seg=6), hexa('#6b4a2b'))
    V, F = ellipsoide((.18, 0, .56), (.14, .06, .02), 2, rot=(0, -.4, 0))
    m.ajoute(V, F, hexa('#6fbf4a'))
    m.objet('pomme')
    return exporte(os.path.join(SORTIE, 'objets.glb'))


if __name__ == '__main__':
    quoi = sys.argv[1:] or ['corps', 'bras', 'objets']
    os.makedirs(SORTIE, exist_ok=True)
    fait = {'corps': corps, 'bras': bras, 'objets': objets}
    jr = os.path.join(SORTIE, 'reperes.js')
    ancien = {}
    if os.path.exists(jr):
        ancien = json.loads(open(jr).read().split('=', 1)[1].rstrip().rstrip(';'))
    for q in quoi:
        st = fait[q]()
        print(q, 'sommets', sum(v for v, t in st.values()), 'triangles', sum(t for v, t in st.values()))
        for n, (v, t) in sorted(st.items()):
            print('   %-16s %6d %6d' % (n, v, t))
    ancien.update(REPERES)
    with open(jr, 'w') as f:
        f.write('// Écrit par outils/modeles.py : où sont les choses dans le corps (repère three.js, en mètres).\nexport const REPERES = ' + json.dumps(ancien, separators=(',', ':')) + ';\n')
    for n in ('corps', 'bras', 'objets'):
        p = os.path.join(SORTIE, n + '.glb')
        if os.path.exists(p):
            print(n + '.glb', os.path.getsize(p) // 1024, 'Ko')
