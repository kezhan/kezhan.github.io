# Les animaux du grand safari, décrits par leurs mesures (en mètres, tailles vraies) puis fabriqués par fonte.py et safarilib.py.
#   python3 outils/animaux.py            -> ../modeles/*.glb
#   python3 outils/animaux.py lion zebre -> seulement ceux-là
# Station du corps : (x, z, demi-largeur, demi-hauteur vers le haut, vers le bas[, carrure]) de la pointe de la queue au museau.
# Patte : sept points, d'après l'anatomie. Derrière : hanche, cuisse, GENOU (vers l'avant), jambe, JARRET (vers l'arrière : c'est la cheville), pied, bout. Devant : épaule, bras, COUDE (vers l'arrière), avant-bras, POIGNET, pied, bout.
# Les rayures, les taches et les anneaux nets sont peints par le jeu (betes.js) : ici, seulement où et de quelle taille (`phase`).
import sys, os, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from safarilib import *
from fonte import *

ICI = os.path.dirname(os.path.abspath(__file__))
SORTIE = os.path.join(ICI, '..', 'modeles')
NOIR = lin('#1b1614'); BLANC = lin('#f6f2ea'); TETE = {'tete': 1.0}
nu = lambda c: tuple(c[:3]) + (0.0,)               # une matière lisse et brillante : truffe, ongle, sabot, corne


def paire(F, fait, renomme=False):
    """Une pièce et sa jumelle de l'autre côté. `renomme` : ses os ont un côté (.G devient .D)."""
    d0 = len(F.v); fait(); F.miroir(d0, (lambda n: n.replace('.G', '.D')) if renomme else None)


# Les profils de pattes, pour une hauteur de 1 à la hanche ou à l'épaule : décalage vers l'avant, hauteur, demi-épaisseur, demi-largeur.
PROFILS = {
    'felin_ar': ([0, .10, .17, .03, -.14, -.12, -.07], [1, .80, .60, .43, .27, .15, .06], [.25, .22, .14, .085, .058, .052, .055], [.13, .13, .10, .07, .05, .05, .055]),
    'felin_av': ([0, -.03, -.08, -.05, -.02, 0, .03], [1, .78, .56, .38, .2, .12, .06], [.19, .165, .12, .088, .07, .062, .062], [.12, .11, .09, .078, .065, .062, .062]),
    'canide_ar': ([0, .08, .15, .0, -.15, -.12, -.08], [1, .82, .62, .45, .30, .15, .06], [.23, .19, .11, .06, .042, .038, .042], [.13, .12, .08, .05, .038, .038, .042]),
    'canide_av': ([0, -.03, -.07, -.04, -.01, .0, .02], [1, .8, .58, .4, .22, .12, .06], [.17, .14, .085, .058, .048, .043, .045], [.11, .10, .07, .052, .045, .043, .045]),
    'cheval_ar': ([0, .08, .13, .01, -.13, -.11, -.08], [1, .83, .66, .53, .41, .22, .085], [.24, .21, .13, .078, .052, .030, .036], [.15, .14, .10, .064, .042, .029, .034]),
    'cheval_av': ([0, -.03, -.07, -.03, .0, .0, .02], [1, .84, .67, .52, .37, .2, .085], [.18, .15, .10, .066, .05, .030, .036], [.13, .12, .085, .06, .046, .029, .034]),
    'ours_ar': ([0, .10, .17, .04, -.09, -.05, .02], [1, .78, .55, .37, .19, .12, .08], [.33, .30, .22, .165, .135, .13, .12], [.20, .20, .17, .14, .12, .12, .11]),
    'ours_av': ([0, -.03, -.08, -.05, -.02, .02, .06], [1, .77, .53, .36, .19, .12, .08], [.29, .26, .20, .165, .145, .135, .12], [.19, .18, .16, .14, .13, .12, .11]),
}
def membre_de(profil, nom, parent, x, y, H, gros=1.0, serre=0.0, **k):
    dx, z, e, l = PROFILS[profil]
    return membre(nom, parent, [(x + dx[i] * H, y - serre * (1 - z[i]), z[i] * H, e[i] * H * gros, l[i] * H * gros) for i in range(7)], **k)


# ================================================================== LA SAVANE D'AFRIQUE

# ------------------------------------------------------------------ lion : 1,1 m au garrot, une crinière
def lion_peau(c, u, cy, p):
    if u < 0.9: return mel(lin('#3a2414'), c, doux((u - 0.5) / 0.4))        # le pinceau de la queue
    if p[0] > 1.86 and p[2] < 1.235: return mel(c, BLANC, .8 * doux((p[0] - 1.86) / .05))             # les babines et le menton clairs
    return c

def lion_volumes(P, C):
    pal = P.spec['coul']; f, cl = pal['flanc'], lin('#f3e6cc'); cr, cr2 = lin('#8a4f1c'), lin('#4a2810')
    P.deux(lambda F: boule_f(F, (1.965, .036, 1.185), (.075, .05, .046), cl, TETE)); boule_f(P.fondre(), (1.93, 0, 1.13), (.07, .055, .04), cl, TETE)
    P.deux(lambda F: boule_f(F, (1.80, .085, 1.24), (.09, .06, .09), f, TETE)); P.deux(lambda F: boule_f(F, (1.845, .06, 1.385), (.045, .038, .026), pal['dos'], TETE))
    F = P.fondre(); L = [(.92, .92, .2, .30), (1.08, 1.02, .30, .40), (1.26, 1.10, .345, .43), (1.44, 1.17, .335, .40), (1.58, 1.255, .285, .32), (1.70, 1.30, .215, .235)]      # la crinière : elle descend sur la poitrine et encadre la face
    us = np.linspace(0, 5, 26); L = np.array(L); V = np.array([spline(L, u) for u in us])
    tube(F, [(v[0], 0, v[1]) for v in V], V[:, 2], V[:, 3], n=30, coul=lambda i, cy, p: mel(mel(cr2, cr, .55 + .45 * cy), lin('#b87a34'), .7 * doux((p[0] - 1.6) / .1)), poids=lambda i, p: {'poitrine': 1 - doux((p[0] - 1.0) / .3), 'cou1': doux((p[0] - 1.0) / .3) * (1 - doux((p[0] - 1.45) / .2)), 'tete': doux((p[0] - 1.45) / .2)})

def lion_extras(F, C, fine):
    pal = LION['coul']
    paire(F, lambda: pavillon(F, (1.66, .115, 1.40), (-.05, .55, .8), (1, .35, .1), .13, .062, lambda s: math.sin(math.pi * (.3 + .62 * s)) ** .6, .03, pal['dos'], lin('#5a4030'), TETE, bord=pal['flanc']))
    truffe(F, fine, 1.236, (.022, .042, .026), nu(lin('#5a3430')), 10, 6)
    paire(F, lambda: bouche(F, fine, [(2.035, 1.185), (1.985, 1.165), (1.92, 1.165), (1.86, 1.185)], .007, nu(lin('#2a1814'))))

COUSSIN = lambda L, l, h, c=None, dg=4, av=.0: patte_large(L, l, h, dg, av, c)
LION = dict(
    nom='lion', cible=1735, rayon=.045,
    corps=[(-1.28, .42, .05, .05, .05), (-1.18, .4, .055, .06, .06), (-1.0, .42, .024, .024, .024), (-.72, .58, .026, .026, .026), (-.45, .86, .034, .034, .034),
           (-.3, 1.0, .13, .1, .16), (0, 1.02, .2, .17, .25), (.5, 1.0, .21, .16, .26), (.95, 1.02, .23, .19, .34), (1.22, 1.08, .2, .19, .28),
           (1.45, 1.22, .15, .16, .18), (1.66, 1.32, .15, .145, .16, 2.2), (1.8, 1.31, .125, .115, .15, 2.3), (1.9, 1.255, .08, .075, .115, 2.4), (1.98, 1.235, .066, .05, .09, 2.4), (2.04, 1.222, .045, .03, .06)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 11, 15], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [5, 4, 3, 2, 0], 'bassin'),
    yeux=[(1.875, 1.325, .023, .5, .5)],
    coul=dict(dos=lin('#c08c3c'), flanc=lin('#d6a552'), ventre=lin('#f0dcae'), patte_sombre=0), peau=lion_peau, volumes=lion_volumes, extras=lion_extras,
    pattes=[
        membre_de('felin_ar', 'ar', 'bassin', -.08, .15, .98, serre=.03, bout=COUSSIN(.17, .13, .075, av=.02), dessus=None),
        membre_de('felin_av', 'av', 'poitrine', 1.1, .16, .98, serre=.03, bout=COUSSIN(.19, .15, .08, av=.02), dessus=None),
    ])


# ------------------------------------------------------------------ zèbre : 1,35 m au garrot, un seul sabot par patte
def zebre_peau(c, u, cy, p):
    if u < 1.0: return NOIR                                    # le pinceau de la queue
    return mel(c, lin('#241c1a'), doux((p[0] - 2.14) / .08) if p[2] < 1.75 else 0)          # le museau sombre

def zebre_phase(v):
    """Où en est la rayure : en travers du tronc et du cou, couchée sur la croupe, en anneaux sur les pattes. Et de combien elle est peinte."""
    x, y, z = v; tronc = min(x, 1.0) * 32 + max(0, min(x, 1.76) - 1.0) * 22 + max(0, x - 1.76) * 26 + doux((x - .7) / .6) * (z - 1.2) * 33                  # le cou monte : les rayures suivent
    r = doux((.42 - x) / .55); croupe = z * 34 + x * 14 - 39.8      # les deux tracés se valent au milieu du passage : aucune rayure ne se casse
    ph = mel1(tronc, croupe, r); bas = z * 58 - (62.6 if x < .5 else 17.6); k = doux((1.0 - z) / .2)
    ph = mel1(ph, bas, k); m = 1 - doux((x - 2.1) / .08)
    if .25 < x < .95 and z < 1.0: m *= doux((z - .9) / .1)                     # le ventre reste blanc
    return (ph, m * doux(z / .12) * (0 if x < -.72 and z < .75 else 1))
mel1 = lambda a, b, t: a + (b - a) * t

def zebre_volumes(P, C):
    b = BLANC; P.deux(lambda F: boule_f(F, (1.82, .06, 1.75), (.11, .045, .10), b, TETE)); P.deux(lambda F: boule_f(F, (2.22, .038, 1.56), (.055, .035, .05), lin('#241c1a'), TETE)); boule_f(P.fondre(), (2.2, 0, 1.47), (.05, .05, .035), lin('#241c1a'), TETE)
    P.deux(lambda F: boule_f(F, (-.12, .14, 1.16), (.27, .12, .26), b, {'bassin': 1.0}))

def zebre_extras(F, C, fine):
    n = 26; d0 = len(F.v)
    crete(F, C, 8.7, 11.75, n, .12, .026, lambda t, cy: (NOIR if math.sin(t * 34) > -.1 else BLANC) if cy < .6 else NOIR, h0=.98, dents=.12)      # la crinière dressée, courte comme une brosse
    paire(F, lambda: pavillon(F, (1.70, .055, 1.955), (-.18, .32, 1), (1, .5, .2), .17, .045, lambda s: math.sin(math.pi * (.24 + .72 * s)) ** .75, .03, BLANC, lin('#3a2c28'), TETE, bord=NOIR))
    paire(F, lambda: boule(F, sur_peau(fine, 2.27, 1.575)[0] + (.004, -.004, 0), (.016, .008, .012), nu(lin('#0c0808')), TETE, n=8, m=5))
    paire(F, lambda: bouche(F, fine, [(2.275, 1.51), (2.22, 1.495), (2.15, 1.51)], .005, nu(lin('#0c0808'))))

ZEBRE = dict(
    nom='zebre', cible=2150, rayon=.04,
    corps=[(-.95, .55, .045, .05, .05), (-.82, .62, .04, .045, .045), (-.62, .9, .022, .022, .022), (-.5, 1.16, .028, .028, .028),
           (-.42, 1.26, .12, .08, .14), (-.2, 1.3, .24, .15, .26), (.1, 1.28, .27, .165, .3), (.6, 1.22, .29, .155, .33), (1.0, 1.24, .25, .175, .34),
           (1.3, 1.36, .16, .2, .25), (1.52, 1.6, .105, .15, .17), (1.72, 1.84, .1, .11, .13, 2.2), (1.9, 1.8, .085, .095, .115, 2.3),
           (2.08, 1.68, .066, .068, .082, 2.4), (2.22, 1.56, .058, .052, .064, 2.3), (2.285, 1.51, .04, .035, .045)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'tete'], [5, 7, 8, 9, 10, 11, 15], None) + chaine(['queue1', 'queue2', 'queue3'], [4, 3, 2, 0], 'bassin'),
    yeux=[(1.885, 1.83, .027, .5)], phase=zebre_phase,
    coul=dict(dos=BLANC, flanc=BLANC, ventre=BLANC, patte_sombre=0), peau=zebre_peau, volumes=zebre_volumes, extras=zebre_extras,
    pattes=[
        membre_de('cheval_ar', 'ar', 'bassin', -.18, .17, 1.22, serre=.03, dessus=sabot(.05, .085, nu(lin('#2a2422')))),
        membre_de('cheval_av', 'av', 'poitrine', 1.08, .15, 1.2, serre=.02, dessus=sabot(.05, .085, nu(lin('#2a2422')))),
    ])


# ------------------------------------------------------------------ girafe : 5 m de haut, un très long cou
def girafe_peau(c, u, cy, p):
    creme = lin('#f0dcae')
    if u < 0.9: return NOIR
    return mel(creme, lin('#8a6a54'), .75 * doux((p[0] - 2.16) / .1)) if p[2] > 4.6 else creme

def girafe_phase(v):
    x, y, z = v; m = doux((z - .95) / .25) * (1 - doux((x - 1.98) / .14) * (z > 4.5)) * (0 if x < -1.1 else 1)
    if -.55 < x < .5 and z < 2.72 and abs(y) < .2: m *= doux((z - 2.45) / .2)
    return (1.0, m)

def girafe_volumes(P, C):
    c = lin('#f0dcae'); m = lin('#9a7a62'); P.deux(lambda F: boule_f(F, (1.84, .055, 5.30), (.1, .04, .085), c, TETE)); P.deux(lambda F: boule_f(F, (2.22, .03, 5.115), (.055, .032, .04), m, TETE)); boule_f(P.fondre(), (2.2, 0, 5.045), (.06, .04, .028), m, TETE)
    P.deux(lambda F: boule_f(F, (-.68, .17, 2.4), (.36, .16, .42), c, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.52, .17, 2.75), (.26, .13, .42), c, {'poitrine': 1.0}))
    P.deux(lambda F: tube(F, [(1.70, .055, 5.36), (1.665, .062, 5.5), (1.655, .064, 5.565)], [.03, .021, .024], n=16, coul=lambda i, cy, p: mel(c, NOIR, i / 2), poids=lambda i, p: TETE))        # deux cornes couvertes de peau : les ossicônes

def girafe_extras(F, C, fine):
    crete(F, C, 9.2, 14.6, 30, .085, .024, lin('#8a4f22'), h0=.98, dents=.12)
    paire(F, lambda: pavillon(F, (1.70, .085, 5.33), (-.35, 1, .22), (1, .3, .1), .2, .05, lambda s: math.sin(math.pi * (.2 + .76 * s)) ** .8, .03, lin('#e6cf9c'), lin('#7a5c4c'), TETE))
    paire(F, lambda: boule(F, (1.655, .064, 5.575), (.028, .028, .02), NOIR, TETE, n=8, m=5))
    paire(F, lambda: boule(F, sur_peau(fine, 2.265, 5.13)[0], (.018, .006, .008), nu(lin('#2a1a16')), TETE, n=7, m=4)); paire(F, lambda: bouche(F, fine, [(2.28, 5.075), (2.22, 5.065), (2.12, 5.085)], .006, nu(lin('#3a2420'))))

GIRAFE = dict(
    nom='girafe', cible=2900, finesse=260, rayon=.022,
    corps=[(-1.42, 1.5, .04, .06, .06), (-1.36, 1.72, .035, .05, .05), (-1.25, 2.1, .022, .022, .022), (-1.12, 2.45, .032, .032, .032),
           (-1.02, 2.56, .14, .1, .16), (-.75, 2.68, .28, .2, .34), (-.3, 2.84, .34, .24, .44), (.2, 3.02, .35, .26, .54), (.55, 3.2, .29, .3, .58),
           (.8, 3.5, .2, .26, .44), (1.02, 3.92, .15, .2, .26), (1.22, 4.34, .125, .16, .2), (1.4, 4.74, .11, .135, .155), (1.56, 5.08, .098, .115, .125),
           (1.7, 5.29, .092, .1, .11, 2.1), (1.86, 5.31, .08, .085, .1, 2.2), (2.06, 5.2, .056, .056, .075, 2.3), (2.22, 5.1, .046, .04, .052, 2.3), (2.285, 5.07, .032, .026, .036)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'cou3', 'cou4', 'tete'], [5, 7, 8, 9, 10, 12, 13, 14, 18], None)
       + chaine(['queue1', 'queue2', 'queue3'], [4, 3, 2, 0], 'bassin'),
    yeux=[(1.85, 5.335, .033, .5)], phase=girafe_phase,
    coul=dict(dos=lin('#f0dcae'), flanc=lin('#f0dcae'), ventre=lin('#f3e4c0'), patte_sombre=0), peau=girafe_peau, volumes=girafe_volumes, extras=girafe_extras,
    pattes=[
        membre('ar', 'bassin', [(-.68, .2, 2.5, .36, .2), (-.52, .2, 2.12, .30, .19), (-.40, .2, 1.68, .19, .14), (-.60, .19, 1.38, .115, .09), (-.82, .18, 1.08, .085, .07), (-.76, .17, .55, .052, .05), (-.70, .17, .16, .058, .055)], dessus=sabot(.075, .13, nu(lin('#3a2e28')), 1.25, True)),
        membre('av', 'poitrine', [(.52, .2, 2.75, .28, .17), (.46, .2, 2.3, .20, .15), (.40, .19, 1.86, .135, .11), (.46, .18, 1.5, .095, .082), (.5, .17, 1.12, .085, .075), (.51, .17, .55, .052, .05), (.54, .17, .16, .058, .055)], dessus=sabot(.075, .13, nu(lin('#3a2e28')), 1.25, True)),
    ])


# ------------------------------------------------------------------ éléphant d'Afrique : 3,2 m au garrot, trompe, défenses, grandes oreilles, deux « doigts » au bout de la trompe
# Ses pattes sont des colonnes : le genou est bas et plie vers l'avant, comme le nôtre ; pas de jarret haut. Il marche sur la pointe des doigts, posés sur un coussin.
def elephant(bebe=False):
    gris, gris2, clair, rose = lin('#a09890'), lin('#8a827b'), lin('#b6ada4'), lin('#b89a8e')
    k = .34 if bebe else 1.0; S = dict(nom='elephanteau' if bebe else 'elephant', cible=1620 if bebe else 1500, rayon=.05, finesse=190, serre=.75)
    S['corps'] = [(-2.5, 1.0, .06, .06, .06), (-2.49, 1.4, .032, .032, .032), (-2.44, 2.1, .05, .05, .05), (-2.32, 2.6, .34, .22, .4),
                  (-1.9, 2.74, .74, .5, .86), (-1.2, 2.72, .92, .5, 1.06), (-.3, 2.68, .96, .5, 1.12), (.45, 2.74, .84, .54, 1.04), (1.0, 2.9, .6, .56, .8),
                  (1.42, 3.06, .5, .56, .66, 2.2), (1.82, 3.0, .46, .5, .62, 2.3), (2.14, 2.66, .3, .28, .36), (2.34, 2.16, .2, .18, .2), (2.43, 1.55, .155, .14, .16),
                  (2.48, 1.0, .125, .115, .13), (2.55, .56, .1, .095, .105), (2.7, .3, .082, .075, .085), (2.88, .27, .07, .06, .07)]
    X = lambda x, y, z: np.array([x * k, y * k, z * k])
    if bebe:      # 1 m au garrot : la tête plus ronde, la trompe et les pattes plus courtes, pas encore de défenses visibles
        def rap(x, z): return ((x - 1.4) * .82 + 1.4 if x > 1.4 else x), (z + .1 if x > 1.2 and z > 2.5 else z if z > 2.5 else 2.5 - (2.5 - z) * .86)
        S['corps'] = [(rap(x, z)[0], rap(x, z)[1], w * (1.12 if 8 < i < 12 else 1.02), h * (1.1 if 8 < i < 12 else 1), b * (1.08 if 8 < i < 12 else 1)) + tuple(e) for i, (x, z, w, h, b, *e) in enumerate(S['corps'])]
        S['corps'] = [(x * k, z * k, w * k, h * k, b * k) + tuple(e) for x, z, w, h, b, *e in S['corps']]
    S['os'] = chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete', 'trompe1', 'trompe2', 'trompe3', 'trompe4'], [4, 6, 7, 8, 9, 11, 13, 14, 15, 17], None) + chaine(['queue1', 'queue2'], [3, 2, 0], 'bassin')
    S['yeux'] = [((1.98 if not bebe else 1.86) * k, (2.93 if not bebe else 3.02) * k, .058 * k * (1.45 if bebe else 1), .45, .35)]
    S['peau'] = lambda c, u, cy, p: NOIR if u < .55 else mel(c, rose, .22 * doux((u - 12) / 4))        # la trompe tire un peu sur le rose
    S['coul'] = dict(dos=gris2, flanc=gris, ventre=clair, patte_sombre=.15)
    dz = .1 if bebe else 0; dx = -.09 if bebe else 0
    def volumes(P, C):
        P.deux(lambda F: boule_f(F, X(1.62 + dx, .2, 3.36 + dz), X(.34, .24, .3), gris, TETE))                              # les deux bosses du front
        P.deux(lambda F: boule_f(F, X(1.72 + dx, .3, 2.72 + dz), X(.36, .2, .34), gris, TETE)); boule_f(P.fondre(), X(1.82 + dx, 0, 2.28 + dz), X(.3, .14, .16), clair, TETE)      # les joues, la lèvre du bas
        if not bebe: P.deux(lambda F: tube(F, [X(1.9, .24, 2.62), X(2.12, .27, 2.42), X(2.26, .285, 2.32)], [.16, .125, .095], n=20, coul=lambda i, cy, p: gris, poids=lambda i, p: TETE))      # le fourreau des défenses
        P.deux(lambda F: boule_f(F, X(-1.55, .5, 2.2), X(.62, .32, .7), gris, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, X(.72, .48, 2.3), X(.42, .28, .66), gris, {'poitrine': 1.0}))
        t = np.array(S['corps'][-1][:2]); d = {'trompe4': 1.0}      # les deux « doigts » du bout de la trompe
        boule_f(P.fondre(), (t[0] + .05 * k, 0, t[1] + .055 * k), X(.07, .035, .028), rose, d); boule_f(P.fondre(), (t[0] + .035 * k, 0, t[1] - .055 * k), X(.06, .035, .028), rose, d)
    S['volumes'] = volumes
    ob = X(1.34 + dx, .47, 3.12 + dz)      # l'attache de l'oreille
    def extras(F, C, fine):
        def oreille_g():      # la grande oreille d'Afrique : large en haut, en pointe vers le bas, le bord roulé et ondulé. Une feuille à deux faces.
            nx, ny = 8, 7; w = {'oreille.G': 1.0}; q = .9 if bebe else 1; G = []
            for face in (1, -1):
                g = []
                for i in range(nx + 1):
                    s = i / nx; haut = .52 * math.sin(math.pi * (.18 + .66 * s)) ** .7 * (1 - .35 * s ** 3); bas = -.62 - .66 * math.sin(math.pi * min(1, .1 + s * .95)) ** 1.1 + .78 * s ** 3; L = []
                    for j in range(ny + 1):
                        t = j / ny; h = bas + (haut - bas) * t; bord = max(0, s - .75) * 4; ond = .035 * math.sin(t * 13) * s
                        c = mel(mel(gris, rose, .3) if face > 0 else gris, gris2, .55 * (1 - bord) if face > 0 else .3)
                        p = ob + q * X(-1.18 * s + .12 * (1 - t) * s, (.8 if bebe else 1.12) * math.sin(s * 1.75) ** (1 if bebe else .8) + ond + .10 * doux((t - .82) / .18) * s - (0 if face > 0 else .035 * math.sin(math.pi * min(1, .08 + t * .9)) * (1 - s ** 5)), h)
                        L.append(F.som(p, c, w if s > .12 else {'oreille.G': .5, 'tete': .5}))
                    g.append(L)
                G.append(g)
                for i in range(nx):
                    for j in range(ny): F.face([g[i][j], g[i][j + 1], g[i + 1][j + 1], g[i + 1][j]][::(1 if face > 0 else -1)], True, True)
        paire(F, oreille_g, True)
        if not bebe:
            def defense():
                a = X(2.2, .275, 2.36); iv = [lin('#d8c49c'), lin('#f4ead0'), lin('#fff9ec')]; L = np.array([a, a + X(.24, .03, -.24), a + X(.52, .04, -.40), a + X(.82, .02, -.42), a + X(1.06, -.03, -.32)]); us = np.linspace(0, 4, 9); V = [spline(L, u) for u in us]
                tube(F, V, [.074 * (1 - (i / 8) ** 2.2) + .004 for i in range(9)], n=9, coul=lambda i, cy, p: nu(mel(iv[0], iv[2], i / 5)), poids=lambda i, p: TETE)
            paire(F, defense)
        else: paire(F, lambda: None)
        paire(F, lambda: bouche(F, fine, [X(2.06 + dx * 2, 0, 2.28 + dz)[[0, 2]], X(1.9 + dx, 0, 2.36 + dz)[[0, 2]], X(1.7 + dx, 0, 2.5 + dz)[[0, 2]]], .018 * k, lin('#4a403c')))
    S['extras'] = extras
    S['os_plus'] = [(f'oreille.{s}', ob * (1, sy, 1), (ob + X(-.8, .4, -.1)) * (1, sy, 1), 'tete') for s, sy in (('G', 1), ('D', -1))]
    def pied(r, devant):
        def f(F, b, c, w): tube(F, [(b[0], b[1], r * .75), (b[0] + r * .06, b[1], r * .4), (b[0] + r * .08, b[1], r * .12), (b[0] + r * .08, b[1], .01 * k)], [r * .98, r * 1.1, r * 1.16, r * 1.02], n=26, coul=lambda i, cy, p: c, poids=lambda i, p: w)
        return f
    def ongles(r, n):
        def f(F, b, w):
            for i in range(n): a = (i / (n - 1) - .5) * 2.3; boule(F, (b[0] + r * .08 + math.cos(a) * r * 1.1, b[1] + math.sin(a) * r * 1.1, r * .24), (r * .11, r * .24, r * .24), nu(lin('#cfc2a8')), w, n=7, m=4, rot=[[math.cos(a), -math.sin(a), 0], [math.sin(a), math.cos(a), 0], [0, 0, 1]])
        return f
    r1, r2 = .245 * k, .27 * k; pt = lambda L: [tuple(v * k for v in q) for q in L]
    S['pattes'] = [
        membre('ar', 'bassin', pt([(-1.62, .46, 2.3, .52, .34), (-1.5, .48, 1.78, .42, .33), (-1.38, .48, 1.2, .29, .26), (-1.45, .47, .82, .235, .225), (-1.58, .46, .44, .235, .225), (-1.56, .46, .3, .245, .235), (-1.55, .46, .2, .245, .24)]), bout=pied(r1, 0), dessus=ongles(r1, 4)),
        membre('av', 'poitrine', pt([(.78, .46, 2.35, .44, .32), (.72, .48, 1.85, .37, .32), (.62, .48, 1.36, .30, .28), (.66, .47, .95, .255, .25), (.72, .46, .52, .25, .24), (.74, .46, .32, .255, .25), (.76, .46, .2, .262, .26)]), bout=pied(r2, 1), dessus=ongles(r2, 5)),
    ]
    return S


# ================================================================== LA FORÊT D'AMAZONIE (Amérique du Sud)

# ------------------------------------------------------------------ jaguar : 75 cm au garrot, trapu, une grosse tête, des taches en rosettes (peintes par le jeu)
def jaguar_peau(c, u, cy, p):
    if u < 0.6: return NOIR
    if u < 4.6: return mel(c, NOIR, doux(math.sin(u * 8.5 + .6) * 2.2 - .4))     # la queue : des anneaux, le bout noir
    if p[0] > 1.32 and p[2] < .885: return mel(c, lin('#fbf4e2'), .85 * doux((p[0] - 1.32) / .05))      # les babines claires
    return c

def jaguar_phase(v):
    x, y, z = v; t = max(doux((x - .92) / .2), doux((.5 - z) / .15))
    return (1 - t, (0 if x < -.27 else 1) * (1 - doux((x - 1.37) / .05)) * doux((z - .05) / .05))          # des rosettes sur le tronc (1), des points pleins sur la tête et les pattes (0)

def jaguar_volumes(P, C):
    f, cl = JAGUAR['coul']['flanc'], lin('#fbf4e2')
    P.deux(lambda F: boule_f(F, (1.432, .032, .842), (.056, .042, .036), cl, TETE)); boule_f(P.fondre(), (1.40, 0, .795), (.058, .048, .032), cl, TETE)
    P.deux(lambda F: boule_f(F, (1.24, .085, .875), (.085, .062, .085), f, TETE)); P.deux(lambda F: boule_f(F, (1.315, .05, .982), (.036, .032, .02), f, TETE))
    P.deux(lambda F: boule_f(F, (-.02, .11, .68), (.21, .1, .2), f, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.8, .12, .66), (.17, .09, .22), f, {'poitrine': 1.0}))

def jaguar_extras(F, C, fine):
    paire(F, lambda: pavillon(F, (1.17, .092, 1.015), (-.12, .5, .85), (1, .4, .1), .085, .046, lambda s: math.sin(math.pi * (.3 + .62 * s)) ** .6, .02, NOIR, lin('#e2c49a'), TETE, bord=lin('#e8b048')))
    truffe(F, fine, .876, (.017, .032, .020), nu(lin('#a05650')), 10, 6)
    paire(F, lambda: bouche(F, fine, [(1.485, .84), (1.45, .822), (1.40, .82), (1.35, .835)], .0055, nu(lin('#2a1814'))))
    def joue():
        for dx, dz in ((-.012, .012), (.012, .008), (-.004, -.006), (-.03, .002)): p, n = sur_peau(fine, 1.44 + dx, .85 + dz); boule(F, p, (.0042, .003, .0042), NOIR, TETE, n=5, m=3)
    paire(F, joue)

JAGUAR = dict(
    nom='jaguar', cible=2250, rayon=.045,
    corps=[(-.86, .34, .026, .026, .026), (-.78, .3, .032, .032, .032), (-.6, .3, .034, .034, .034), (-.42, .44, .038, .038, .038), (-.31, .6, .048, .046, .048),
           (-.23, .7, .12, .09, .13), (0, .74, .195, .14, .23), (.36, .715, .215, .14, .26), (.7, .73, .22, .165, .29), (.89, .78, .18, .16, .23),
           (1.03, .86, .145, .145, .16), (1.17, .92, .14, .125, .14, 2.2), (1.29, .915, .122, .1, .13, 2.3), (1.375, .875, .08, .062, .1, 2.4), (1.445, .862, .058, .036, .068, 2.4), (1.485, .855, .036, .024, .046)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 11, 15], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [5, 4, 3, 2, 0], 'bassin'),
    yeux=[(1.352, .935, .0215, .5, .5)], phase=jaguar_phase,
    coul=dict(dos=lin('#d2902c'), flanc=lin('#e4a842'), ventre=lin('#f8eed6'), patte_sombre=.05), peau=jaguar_peau,
    peau_patte=lambda c, t, p, pat: mel(c, lin('#f8eed6'), .35 * (p[1] < pat['pts'][0][1] - .03)), volumes=jaguar_volumes, extras=jaguar_extras,
    pattes=[
        membre_de('felin_ar', 'ar', 'bassin', -.04, .13, .72, 1.12, serre=.02, bout=COUSSIN(.15, .125, .068, av=.02)),
        membre_de('felin_av', 'av', 'poitrine', .8, .135, .72, 1.18, serre=.02, bout=COUSSIN(.165, .14, .072, av=.02)),
    ])


# ------------------------------------------------------------------ singe capucin : 45 cm, une longue queue qui s'enroule, des mains et des pieds qui attrapent, posés à plat
def capucin_peau(c, u, cy, p):
    brun, sombre, creme = lin('#7a5230'), lin('#2e2018'), lin('#ead6ae')
    if u < 6: return mel(sombre, brun, doux((u - 2) / 4))
    p = (p[0] + .05, p[1], p[2] + .038) if p[0] > .31 else p
    if p[0] > .36 and p[2] > .36: return mel(creme, sombre, doux((p[2] - .525 + (p[0] - .42) * .35) / .012))      # le visage clair, la calotte sombre
    if p[0] > .27: return mel(brun, creme, .9 * doux((p[0] - .27) / .06) * (1 if cy < .5 else .35))
    return brun

CX = lambda x, y, z: (x - .05, y, z - .038)      # la tête, rentrée dans les épaules
def capucin_volumes(P, C):
    creme, peau = lin('#ead6ae'), lin('#cfa07e'); sombre = lin('#2e2018')
    boule_f(P.fondre(), CX(.425, 0, .487), (.088, .078, .078), creme, TETE); boule_f(P.fondre(), CX(.415, 0, .512), (.085, .076, .066), sombre, TETE)
    boule_f(P.fondre(), CX(.497, 0, .447), (.03, .034, .027), peau, TETE); P.deux(lambda F: boule_f(F, CX(.478, .034, .463), (.022, .02, .018), creme, TETE)); boule_f(P.fondre(), CX(.499, 0, .497), (.016, .042, .012), creme, TETE)      # le museau court, les joues, l'arcade
    P.deux(lambda F: boule_f(F, (-.09, .036, .30), (.062, .04, .06), lin('#7a5230'), {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.25, .04, .33), (.05, .035, .055), lin('#7a5230'), {'poitrine': 1.0}))

def capucin_extras(F, C, fine):
    paire(F, lambda: pavillon(F, CX(.408, .072, .478), (-.35, .6, .45), (.7, .8, 0), .036, .021, lambda s: math.sin(math.pi * (.28 + .64 * s)) ** .6, .008, lin('#c99a78'), lin('#a06a52'), TETE, n=5, m=4))
    paire(F, lambda: boule(F, sur_peau(fine, .4715, .419)[0] * (1, 0, 1) + (.0015, .007, .001), (.003, .0035, .0025), lin('#3a2018'), TETE, n=6, m=4)); paire(F, lambda: bouche(F, fine, [(.473, .398), (.464, .396), (.447, .400)], .0022, lin('#4a2a20')))

def main_(L, l, h, coul):
    def f(F, b, c, w):
        boule_f(F, (b[0], b[1], h * .55), (L * .34, l * .42, h * .5), coul, w)
        for i in range(4): t = (i / 3 - .5) * 2; tube(F, [(b[0] + L * .15, b[1] + t * l * .28, h * .5), (b[0] + L * .45, b[1] + t * l * .42, h * .5), (b[0] + L * (.72 - .08 * abs(t)), b[1] + t * l * .5, h * .28)], [l * .13, l * .12, l * .085], n=10, coul=lambda i, cy, p: coul, poids=lambda i, p: w)
        tube(F, [(b[0], b[1] - l * .2, h * .5), (b[0] + L * .16, b[1] - l * .58, h * .4), (b[0] + L * .32, b[1] - l * .72, h * .28)], [l * .15, l * .12, l * .09], n=10, coul=lambda i, cy, p: coul, poids=lambda i, p: w)      # le pouce, de côté
    return f

s_ = lin('#2e2018')
CAPUCIN = dict(
    nom='capucin', cible=1570, rayon=.035, finesse=230, serre=.8,
    corps=[(-.3, .62, .012, .012, .012), (-.38, .56, .014, .014, .014), (-.44, .47, .015, .015, .015), (-.4, .37, .016, .016, .016), (-.3, .31, .018, .018, .018),
           (-.2, .3, .03, .03, .035), (-.1, .31, .064, .055, .07), (.06, .315, .07, .055, .078), (.2, .32, .074, .058, .085), (.28, .355, .058, .055, .064),
           (.315, .398, .056, .056, .055), (.35, .437, .06, .06, .06), (.40, .437, .05, .05, .05)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 10, 12], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5'], [5, 4, 3, 2, 1, 0], 'bassin'),
    yeux=[(.449, .438, .0135, .5, .9)],
    coul=dict(dos=lin('#6e482a'), flanc=lin('#7a5230'), ventre=lin('#a88458'), patte_sombre=0), peau=capucin_peau, peau_patte=lambda c, t, p, pat: mel(c, s_, doux((t - .3) / .5)),
    volumes=capucin_volumes, extras=capucin_extras,
    pattes=[
        membre('ar', 'bassin', [(-.09, .048, .30, .058, .042), (-.055, .058, .245, .047, .038), (-.02, .064, .185, .034, .03), (-.045, .062, .125, .026, .024), (-.09, .058, .055, .019, .019), (-.075, .058, .03, .019, .02), (-.055, .058, .02, .018, .022)], bout=main_(.105, .05, .026, s_)),
        membre('av', 'poitrine', [(.235, .05, .31, .048, .036), (.215, .058, .25, .038, .033), (.19, .062, .19, .029, .027), (.205, .06, .12, .024, .023), (.225, .056, .05, .018, .019), (.235, .056, .03, .018, .021), (.245, .056, .02, .017, .022)], bout=main_(.085, .046, .026, s_)),
    ])


# ------------------------------------------------------------------ caïman : 2,5 m, bas sur pattes, un museau large et arrondi, une longue queue plate
def caiman_peau(c, u, cy, p):
    if u < 5.5 and cy > -0.2: c = mel(c, lin('#1e2818'), .7 * doux(math.sin(u * 7.5) * 2))
    return c

def caiman_volumes(P, C):
    d, f = CAIMAN['coul']['dos'], CAIMAN['coul']['flanc']
    P.deux(lambda F: boule_f(F, (.955, .062, .272), (.062, .036, .036), d, TETE)); boule_f(P.fondre(), (1.02, 0, .265), (.02, .05, .012), d, TETE)       # les yeux haut perchés, l'arête entre les deux (« à lunettes »)
    P.deux(lambda F: boule_f(F, (1.405, .02, .218), (.028, .018, .014), d, TETE)); P.deux(lambda F: boule_f(F, (.88, .11, .18), (.11, .05, .06), f, TETE))      # les narines, la mâchoire

def caiman_extras(F, C, fine):
    d = lin('#2c3a22')
    for u0, u1, n, h, cote in ((.5, 5.6, 26, .062, 0), (5.6, 8.0, 14, .02, 0)): crete(F, C, u0, u1, n, h, .012, d, dents=.62, h0=.92)
    def rang():
        for off in (.045, .10):                                     # les rangées d'écailles osseuses du dos
            L = []
            for i in range(16):
                x = -.28 + i * .074; p, n = sur_dos(fine, x, off * (1 if x < .75 else .8)); L.append((p, n, i % 2))
            for p, n, q in L[::1]: boule(F, p, (.022, .011, .010), d, C.poids(max(4, min(8.4, float(np.interp(p[0], [-.3, -.05, .25, .55, .78], [4, 5, 6, 7, 8]))))), n=5, m=3)
    paire(F, rang)
    def dents():
        for i in range(8):
            x = 1.08 + i * .05; p, n = sur_peau(fine, x, .178); pointe(F, p + (0, -.004, .004), p + (0, .003, -.024 - .008 * (i % 3 == 1)), .0065, nu(BLANC), TETE, n=4)
    paire(F, dents); paire(F, lambda: bouche(F, fine, [(1.45, .182), (1.3, .178), (1.1, .178), (.94, .168)], .006, lin('#23240f')))

def sur_dos(fine, x, y): return touche(fine, (x, y, 9), (0, 0, -1))

def patte_ecartee(L, l, h, coul, r):
    def f(F, b, c, w):
        boule_f(F, (b[0], b[1], h * .55), (L * .3, l * .4, h * .55), c, w)
        for i in range(4): a = (i - 1.2) * .42; tube(F, [(b[0], b[1], h * .55), (b[0] + math.cos(a) * L * .5, b[1] + math.sin(a) * L * .5, h * .5), (b[0] + math.cos(a) * L, b[1] + math.sin(a) * L, h * .16)], [r, r * .75, r * .4], n=9, coul=lambda i, cy, p: mel(c, coul, i / 2), poids=lambda i, p: w)
    return f

CAIMAN = dict(
    nom='caiman', cible=1640, rayon=.02, finesse=300, serre=.7,
    corps=[(-1.5, .13, .008, .02, .015), (-1.2, .14, .02, .06, .05), (-.9, .155, .042, .085, .08), (-.6, .17, .075, .1, .1), (-.3, .18, .12, .1, .12),
           (-.05, .19, .165, .1, .14, 2.3), (.25, .2, .205, .105, .155, 2.5), (.55, .2, .195, .1, .155, 2.5), (.78, .2, .14, .085, .125, 2.3),
           (.9, .205, .13, .07, .095, 2.4), (1.02, .2, .118, .055, .072, 2.6), (1.2, .188, .095, .036, .052, 2.8), (1.36, .184, .086, .028, .044, 2.8), (1.455, .182, .055, .022, .034, 2.4)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [5, 6, 7, 8, 9, 13], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5'], [5, 4, 3, 2, 1, 0], 'bassin'),
    yeux=[(.965, .278, .021, .55, .3)],
    coul=dict(dos=lin('#3a4a2a'), flanc=lin('#56683a'), ventre=lin('#d6d2a0'), patte_sombre=.3), peau=caiman_peau, volumes=caiman_volumes, extras=caiman_extras,
    pattes=[
        membre('ar', 'bassin', [(-.03, .11, .2, .085, .06), (-.03, .18, .2, .07, .055), (-.05, .245, .185, .052, .045), (-.09, .265, .125, .04, .036), (-.12, .265, .06, .03, .03), (-.09, .27, .035, .028, .03), (-.06, .275, .025, .025, .03)], bout=patte_ecartee(.12, .07, .03, lin('#22281a'), .017)),
        membre('av', 'poitrine', [(.62, .1, .195, .065, .05), (.62, .16, .19, .055, .045), (.60, .215, .17, .042, .038), (.61, .235, .115, .032, .03), (.63, .235, .055, .026, .026), (.65, .24, .035, .024, .026), (.665, .245, .025, .022, .026)], bout=patte_ecartee(.095, .06, .028, lin('#22281a'), .014)),
    ])


# ------------------------------------------------------------------ toucan toco : 55 cm, un bec énorme mais léger, la peau orange autour de l'œil bleu
def toucan_peau(c, u, cy, p):
    noir, blanc, orange, jaune = lin('#17161a'), lin('#fbf6e6'), lin('#f08a1a'), lin('#ffb62e')
    if u > 8.0:                                      # le bec : orange, jaune dessus, une tache noire au bout, un trait noir à la base
        c = mel(orange, jaune, doux(cy * 0.8 + 0.3))
        if u > 10.2: c = mel(c, noir, doux((u - 10.25) / 0.16) * doux((cy + 1.2) / .5))
        return nu(noir if u < 8.17 else c)
    if 5.2 < u <= 8.0 and cy < 0.25: return blanc     # la gorge blanche
    if u < 2.6 and cy < -0.3 and u > 1.4: return lin('#d83a2a')   # le dessous de la queue, rouge
    if 2.2 < u < 3.0 and cy > 0.5: return blanc      # le croupion blanc
    return noir

def toucan_extras(F, C, fine):
    noir = lin('#17161a')
    def aile():                                      # l'aile pliée : trois rangs de plumes qui se couvrent, les longues dessous
        for r, (n, L, l, z) in enumerate([(5, .15, .026, -.03), (5, .115, .026, -.005), (4, .08, .028, .022)]):
            for i in range(n):
                t = i / (n - 1); a = np.array([.075 - r * .004, .062 - abs(t - .4) * .012 + r * .004, .235 + z - t * .075 + r * .012]); d = unit((-1, -.16, -.72 - .22 * (1 - t))); p, L_ = a, L * (1 - .25 * t)
                co = mel(noir, lin('#34343e'), .25 + .5 * (i % 2)); nr = unit((.12, 1, .08)); s_ = np.cross(d, nr); A = [F.som(p + d * L_ * u + s_ * l * w + nr * (.006 * math.sin(u * 3)), co, {'aile.G': 1.0}) for u, w in ((0, -.5), (0, .5), (.55, -.85), (.55, .85), (.9, -.5), (.9, .5), (1, 0))]
                for q in ((0, 1, 2), (1, 3, 2), (2, 3, 4), (3, 5, 4), (4, 5, 6)): m = [A[k] for k in q]; a_, b_, c_ = (np.array(F.v[k]) for k in m); F.face(m if np.dot(np.cross(b_ - a_, c_ - a_), nr) > 0 else m[::-1], True, True)
    paire(F, aile, True)
    def rond(): p, n = sur_peau(fine, .163, .398); boule(F, p - n * .007, (.021, .021, .0095), nu(lin('#f08a1a')), TETE, n=14, m=6, rot=rot_vers(n))
    paire(F, rond); paire(F, lambda: bouche(F, fine, [(.368, .322), (.33, .345), (.26, .368), (.2, .376)], .0022, nu(lin('#8a4a10'))))

def serres(F, b, c, w):
    for a in (.35, -.35): tube(F, [(b[0], b[1], .01), (b[0] + .02, b[1] + a * .02, .011), (b[0] + .042, b[1] + a * .045, .004)], [.0062, .006, .0035], n=9, coul=lambda i, cy, p: c, poids=lambda i, p: w); tube(F, [(b[0], b[1], .01), (b[0] - .018, b[1] + a * .03, .010), (b[0] - .036, b[1] + a * .05, .003)], [.0062, .006, .0035], n=9, coul=lambda i, cy, p: c, poids=lambda i, p: w)

TOUCAN = dict(
    nom='toucan', cible=990, rayon=.025, finesse=250,
    corps=[(x, z - .11, w, h, b) + tuple(e) for x, z, w, h, b, *e in
           [(-.28, .1, .03, .006, .006), (-.2, .14, .04, .012, .012), (-.12, .19, .045, .03, .03), (-.03, .25, .065, .06, .065), (.03, .31, .075, .07, .08),
            (.08, .38, .068, .065, .075), (.115, .44, .05, .05, .055), (.145, .49, .046, .046, .048), (.19, .5, .034, .042, .038, 2.2),
            (.26, .49, .028, .04, .035), (.33, .465, .023, .032, .027), (.38, .425, .01, .014, .012)]],
    os=chaine(['bassin', 'dos', 'cou1', 'tete'], [3, 4, 5, 7, 11], None) + chaine(['queue1'], [3, 0], 'bassin'),
    yeux=[(.163, .398, .0115, .1)],
    coul=dict(dos=lin('#17161a'), flanc=lin('#17161a'), ventre=lin('#17161a'), patte_sombre=0), peau=toucan_peau,
    peau_patte=lambda c, t, p, pat: lin('#17161a') if t < .3 else nu(lin('#5a7a9a')), extras=toucan_extras,
    os_plus=[('aile.G', (.07, .06, .25), (-.08, .08, .11), 'dos'), ('aile.D', (.07, -.06, .25), (-.08, -.08, .11), 'dos')],
    pattes=[membre('ar', 'bassin', [(.0, .036, .13, .034, .026), (.012, .038, .105, .026, .02), (.02, .04, .08, .015, .013), (.01, .04, .062, .0085, .0085), (.0, .04, .045, .0072, .0072), (.008, .04, .027, .0066, .0066), (.014, .04, .012, .007, .007)], bout=serres)])


# ================================================================== LA BANQUISE DE L'ARCTIQUE (pôle Nord)

# ------------------------------------------------------------------ ours polaire : 1,4 m au garrot, long cou, petite tête, petites oreilles ; il marche sur toute la plante du pied
def ours(bebe=False):
    blanc, creme, ombre = lin('#fbf8ee'), lin('#f1e8d0'), lin('#dccfae'); k = .4 if bebe else 1.0
    S = dict(nom='ourson' if bebe else 'ours', cible=1190, rayon=.06, serre=.75)
    S['corps'] = [(-.96, 1.04, .04, .04, .04), (-.9, 1.1, .12, .11, .12), (-.76, 1.18, .34, .25, .36), (-.4, 1.24, .45, .31, .5), (.15, 1.18, .47, .29, .5),
                  (.66, 1.18, .44, .36, .48), (1.05, 1.2, .36, .3, .4), (1.4, 1.27, .27, .24, .29), (1.68, 1.33, .215, .2, .205, 2.1),
                  (1.86, 1.325, .185, .155, .175, 2.2), (2.02, 1.27, .115, .09, .125, 2.3), (2.18, 1.235, .088, .062, .092, 2.3), (2.26, 1.22, .055, .042, .062)]
    g = 1.3 if bebe else 1
    T = lambda x, z: ((x if x < 1.68 else 1.68 + (x - 1.68) * (.84 if bebe else 1)), 1.33 + (z - 1.33) * g + (.09 if bebe else 0))      # la tête, plus grosse et plus ronde chez le petit, le museau plus court
    if bebe: S['corps'] = [((T(x, z)[0] if i > 7 else x) * .86, T(x, z)[1] if i > 7 else z + (.05 if i == 7 else 0), w * (g if i > 7 else 1.1), h * (g if i > 7 else 1.06), b * (g if i > 7 else 1.06)) + tuple(e) for i, (x, z, w, h, b, *e) in enumerate(S['corps'])]
    S['corps'] = [(x * k, z * k, w * k, h * k, b * k) + tuple(e) for x, z, w, h, b, *e in S['corps']]
    X = lambda x, y, z: np.array([T(x, z)[0] * (.86 if bebe else 1) * k, y * g * k, T(x, z)[1] * k]); R = lambda a, b, c: np.array([a, b, c]) * g * k
    S['os'] = chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [3, 4, 5, 6, 8, 12], None) + chaine(['queue1'], [2, 0], 'bassin')
    q = X(1.925, 0, 1.385); S['yeux'] = [(q[0], q[2], .0245 * k * (1.5 if bebe else 1), .42, .55)]
    S['coul'] = dict(dos=blanc, flanc=blanc, ventre=creme, patte_sombre=0)
    S['peau'] = lambda c, u, cy, p: mel(c, ombre, .3 * doux((u - 9.6) / 1.2)) if u > 9.6 else c
    def volumes(P, C):
        P.deux(lambda F: boule_f(F, X(1.72, .125, 1.27), R(.14, .085, .125), blanc, TETE)); P.deux(lambda F: boule_f(F, X(2.16, .036, 1.20), R(.085, .05, .05), blanc, TETE)); boule_f(P.fondre(), X(2.1, 0, 1.145), R(.1, .06, .035), creme, TETE)
        P.deux(lambda F: boule_f(F, X(1.885, .075, 1.435), R(.05, .045, .026), blanc, TETE))
        e = .86 if bebe else 1; P.deux(lambda F: boule_f(F, (-.42 * k * e, .24 * k, 1.05 * k), (.38 * k, .2 * k, .4 * k), blanc, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.84 * k * e, .24 * k, 1.06 * k), (.3 * k, .18 * k, .38 * k), blanc, {'poitrine': 1.0}))
        P.deux(lambda F: boule_f(F, X(1.625, .15, 1.50), R(.034, .056, .068), blanc, TETE, rot=[[1, 0, 0], [0, .94, -.34], [0, .34, .94]]))      # de petites oreilles rondes, dans la fourrure
    S['volumes'] = volumes
    def extras(F, C, fine):
        paire(F, lambda: boule(F, X(1.654, .152, 1.503), R(.012, .034, .045), lin('#8a7a6c'), TETE, n=9, m=5, rot=[[1, 0, 0], [0, .94, -.34], [0, .34, .94]]))
        truffe(F, fine, X(0, 0, 1.246)[2], R(.030, .046, .034), nu(NOIR)); a = lambda x, z: X(x, 0, z)[[0, 2]]
        paire(F, lambda: bouche(F, fine, [a(2.262, 1.187), a(2.2, 1.165), a(2.1, 1.165), a(2.0, 1.185)], .0075 * k * g, nu(lin('#2a2220'))))
    S['extras'] = extras; xs = .86 if bebe else 1; gr = nu(lin('#2a2624')); e = 1.12 if bebe else 1
    S['pattes'] = [
        membre_de('ours_ar', 'ar', 'bassin', -.46 * k * xs, .26 * k, 1.1 * k, .94 * e, bout=COUSSIN(.40 * k, .27 * k, .13 * k, blanc, 5, .06 * k), dessus=griffes(.40 * k, .27 * k, .13 * k, .032 * k, .011 * k, gr, 5, .06 * k)),
        membre_de('ours_av', 'av', 'poitrine', .84 * k * xs, .27 * k, 1.1 * k, .94 * e, bout=COUSSIN(.38 * k, .31 * k, .13 * k, blanc, 5, .06 * k), dessus=griffes(.38 * k, .31 * k, .13 * k, .036 * k, .012 * k, gr, 5, .06 * k)),
    ]
    return S


# ------------------------------------------------------------------ phoque annelé : 1,3 m, un corps en fuseau, une tête de chat, des nageoires ; les anneaux sont peints par le jeu
def phoque_volumes(P, C):
    f, cl = lin('#8a9196'), lin('#c2c8c8')
    boule_f(P.fondre(), (.705, 0, .425), (.105, .098, .092), lin('#6a727a'), TETE); P.deux(lambda F: boule_f(F, (.795, .024, .398), (.034, .028, .026), cl, TETE)); boule_f(P.fondre(), (.78, 0, .372), (.034, .032, .018), cl, TETE)
    def nageoire(F):                                 # la nageoire de devant : courte, cinq doigts soudés, des griffes pour s'accrocher à la glace
        w = {'nageoire.G': 1.0}; tube(F, [(.42, .135, .13), (.43, .20, .085), (.445, .265, .042), (.46, .325, .018)], [.034, .06, .062, .036], [.03, .017, .012, .007], cote=(1, -.35, 0), n=20, coul=lambda i, cy, p: lin('#565e66'), poids=lambda i, p: {'poitrine': 1.0} if i == 0 else w)
    P.deux(nageoire)
    def arriere(F): w = {'queue1': 1.0}; tube(F, [(-.5, .035, .11), (-.6, .055, .10), (-.70, .085, .085), (-.78, .115, .075)], [.03, .035, .052, .03], [.022, .015, .010, .006], cote=(.25, .45, 1), n=18, coul=lambda i, cy, p: lin('#565e66'), poids=lambda i, p: w)
    P.deux(arriere)

def phoque_extras(F, C, fine):
    truffe(F, fine, .413, (.0095, .017, .0105), nu(lin('#1c1816')), 9, 6)
    def m():
        for i, (dz, a, L) in enumerate([(.012, .05, .085), (.004, -.05, .1), (-.004, -.16, .105), (-.011, -.3, .09)]):
            p, n = sur_peau(fine, .802 - .004 * i, .4 + dz); pointe(F, p, p + unit((.12, 1, a)) * L, .0013, nu(lin('#e8e4d8')), TETE, n=3, courbe=(0, 0, .012))
    paire(F, m); paire(F, lambda: bouche(F, fine, [(.823, .386), (.805, .379), (.775, .379), (.752, .387)], .0026, nu(lin('#23201f'))))
    def gr():
        for i in range(5): t = (i - 2) / 2; a = np.array([.462 + t * .036, .322 - t * .012, .017]); pointe(F, a, a + (.004, .02, -.012), .0035, nu(lin('#1c1816')), {'nageoire.G': 1.0}, n=4)
    paire(F, gr, True)

PHOQUE = dict(
    nom='phoque', cible=815, rayon=.05, finesse=210, serre=.7,
    corps=[(-.6, .105, .05, .03, .035), (-.5, .115, .075, .055, .065), (-.3, .165, .155, .12, .15), (-.05, .205, .215, .165, .195), (.2, .215, .22, .175, .205),
           (.42, .225, .19, .155, .2), (.56, .285, .135, .115, .15), (.64, .36, .105, .09, .11), (.71, .418, .09, .08, .085, 2.1), (.78, .405, .06, .045, .055, 2.2), (.815, .4, .035, .028, .034)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [3, 4, 5, 6, 7, 10], None) + chaine(['queue1'], [3, 0], 'bassin'),
    yeux=[(.765, .448, .0205, .5, .9)], phase=lambda v: (1.0, doux((v[2] - .13) / .1) * doux((v[0] + .52) / .1) * (1 - doux((v[0] - .55) / .1)) * (0 if abs(v[1]) > .24 else 1)),
    coul=dict(dos=lin('#545c64'), flanc=lin('#7e868c'), ventre=lin('#cdd2d0')), volumes=phoque_volumes, extras=phoque_extras,
    os_plus=[('nageoire.G', (.42, .15, .12), (.46, .32, .02), 'poitrine'), ('nageoire.D', (.42, -.15, .12), (.46, -.32, .02), 'poitrine')],
    pattes=[])


# ------------------------------------------------------------------ renards : le renard polaire (28 cm au garrot, tout rond de fourrure) et le fennec (20 cm, d'immenses oreilles)
def renard(nom, k, pal, oreil, queue, corps=1.0, museau=1.0, joue=1.0, peau=None, cible=1365, profil=None, patte=1.0):
    """k : l'échelle ; oreil : (longueur, demi-largeur) ; queue : épaisseur de la queue touffue ; corps : rondeur ; joue : la fourrure des joues."""
    S = dict(nom=nom, cible=cible, rayon=.035, finesse=220, serre=.7); q, m = queue, corps
    base = [(-.60, .17, .014, .014, .014), (-.55, .175, .046 * q, .046 * q, .046 * q), (-.44, .195, .068 * q, .068 * q, .068 * q), (-.32, .24, .056 * q, .056 * q, .056 * q), (-.22, .285, .036, .036, .036),
            (-.14, .3, .066 * m, .055 * m, .07 * m), (0, .31, .08 * m, .062 * m, .085 * m), (.16, .305, .078 * m, .06 * m, .082 * m), (.3, .31, .08 * m, .068 * m, .095 * m), (.38, .345, .06 * m, .06 * m, .068 * m),
            (.435, .39, .05 * m, .052 * m, .05 * m), (.49, .42, .056, .05, .048, 2.1), (.54, .415, .046, .036, .043, 2.2), (.54 + .045 * museau, .395, .026, .02, .03, 2.2),
            (.54 + .09 * museau, .385, .018, .014, .021), (.54 + .118 * museau, .381, .010, .008, .012)]
    S['corps'] = [(x * k, z * k, w * k, h * k, b * k) + tuple(e) for x, z, w, h, b, *e in base]
    S['os'] = chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 11, 15], None) + chaine(['queue1', 'queue2', 'queue3'], [5, 3, 2, 0], 'bassin')
    S['yeux'] = [(.553 * k, .431 * k, .0125 * k * (1.12 if nom == 'fennec' else 1), .45, .8)]; S['coul'] = pal
    if peau: S['peau'] = peau
    X = lambda x, y, z: np.array([x, y, z]) * k
    def volumes(P, C):
        cl = pal['ventre']; P.deux(lambda F: boule_f(F, X(.482, .031 * joue, .398), X(.05, .028, .040) * joue, mel(pal['flanc'], cl, .6), TETE)); P.deux(lambda F: boule_f(F, X(.54 + .085 * museau, .009, .376), X(.024, .0125, .0125), cl, TETE)); boule_f(P.fondre(), X(.54 + .06 * museau, 0, .363), X(.035, .013, .009), cl, TETE)
        boule_f(P.fondre(), X(.3, 0, .27), X(.07, .06, .07) * m, cl, {'poitrine': 1.0})
    S['volumes'] = volumes; ho = .458
    def extras(F, C, fine):
        paire(F, lambda: pavillon(F, X(.482, .034, ho), (-.12, .42, 1), (1, .45, .1), oreil[0] * k, oreil[1] * k, profil, oreil[1] * .55 * k, pal['dos'], pal.get('oreille', lin('#f2ddc6')), {'oreille.G': 1.0}, bord=pal.get('bord', pal['ventre']), n=8, m=8), True)
        truffe(F, fine, .3850 * k, X(.0085, .0105, .0085), nu(NOIR), 9, 6)
        paire(F, lambda: bouche(F, fine, [X(.54 + .115 * museau, 0, .371)[[0, 2]], X(.54 + .085 * museau, 0, .3655)[[0, 2]], X(.565, 0, .368)[[0, 2]], X(.54, 0, .376)[[0, 2]]], .0024 * k, nu(lin('#2a201c'))))
    S['extras'] = extras
    S['os_plus'] = [(f'oreille.{s}', X(.482, sy * .034, ho - .008), X(.475, sy * .06, ho + oreil[0]), 'tete') for s, sy in (('G', 1), ('D', -1))]
    H = .3 * k; b = dict(bout=COUSSIN(.052 * k * patte, .04 * k * patte, .024 * k, None, 4, .006 * k))
    S['pattes'] = [membre_de('canide_ar', 'ar', 'bassin', -.05 * k, .05 * k, H, 1.05 * patte, **b), membre_de('canide_av', 'av', 'poitrine', .31 * k, .05 * k, H, 1.05 * patte, **b)]
    return S

RENARD = renard('renard', .95, dict(dos=lin('#fbf9f2'), flanc=lin('#fdfbf4'), ventre=lin('#fdfbf4'), patte_sombre=0, oreille=lin('#cfc2b4'), bord=lin('#fdfbf4')),
                (.055, .032), 1.45, corps=1.22, museau=.72, joue=1.3, profil=lambda s: (1 - s ** 2.6) ** .6, patte=1.25)

# ================================================================== LE DÉSERT DU SAHARA (Afrique)
def fennec_peau(c, u, cy, p):
    if u < 1.3: return mel(lin('#2e2018'), c, doux((u - .7) / .6))      # le bout de la queue, sombre
    if u > 11.6: k = .68; return mel(c, lin('#a8764c'), .75 * doux((p[0] / k - .555) / .03) * doux((cy - .05) / .3) * (1 - doux((p[0] / k - .62) / .03)))      # le trait roux de l'œil au museau
    return c

FENNEC = renard('fennec', .68, dict(dos=lin('#dcb478'), flanc=lin('#ecd0a0'), ventre=lin('#fdf6e6'), patte_sombre=0, oreille=lin('#f0d0b8'), bord=lin('#fbf2de')),
                (.165, .052), 1.05, corps=1.02, museau=.74, joue=1.1, peau=fennec_peau, profil=lambda s: (.62 + .55 * math.sin(math.pi * min(1, s * 1.05)) - .12 * s) * (1 - s ** 4) ** .7, patte=1.05)


# ------------------------------------------------------------------ dromadaire : 1,9 m au garrot, une seule bosse (une réserve de graisse), deux larges doigts sur un coussin
def dromadaire_peau(c, u, cy, p):
    if u < 0.8: return lin('#5a3c22')
    return mel(c, lin('#a8845c'), .5 * doux((p[0] - 2.24) / .1)) if p[2] > 2 else c

def dromadaire_volumes(P, C):
    f = DROMADAIRE['coul']['flanc']; cl = lin('#d8b888')
    P.deux(lambda F: boule_f(F, (2.345, .036, 2.185), (.065, .04, .055), cl, TETE)); boule_f(P.fondre(), (2.33, 0, 2.105), (.07, .05, .034), cl, TETE); P.deux(lambda F: boule_f(F, (1.95, .06, 2.29), (.1, .05, .085), f, TETE)); P.deux(lambda F: boule_f(F, (2.03, .07, 2.415), (.06, .03, .025), f, TETE))
    P.deux(lambda F: boule_f(F, (-.62, .15, 1.62), (.27, .13, .32), f, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.92, .15, 1.58), (.23, .12, .32), f, {'poitrine': 1.0})); boule_f(P.fondre(), (.84, 0, 1.24), (.12, .1, .08), lin('#a88a5c'), {'poitrine': 1.0})      # le coussin de la poitrine, sur lequel il se couche

def dromadaire_extras(F, C, fine):
    paire(F, lambda: pavillon(F, (1.83, .085, 2.425), (-.35, .5, .8), (1, .5, .1), .1, .034, lambda s: math.sin(math.pi * (.26 + .68 * s)) ** .7, .022, DROMADAIRE['coul']['dos'], lin('#8a6a4a'), TETE))
    paire(F, lambda: boule(F, sur_peau(fine, 2.375, 2.215)[0], (.024, .005, .007), nu(lin('#2a1a12')), TETE, n=8, m=4, rot=[[.86, 0, .5], [0, 1, 0], [-.5, 0, .86]])); paire(F, lambda: bouche(F, fine, [(2.405, 2.145), (2.34, 2.13), (2.24, 2.145), (2.16, 2.175)], .0065, nu(lin('#3a2418'))))

def pied_large(L, l, h, coul):
    def f(F, b, c, w):
        for s in (-1, 1): boule_f(F, (b[0] + L * .12, b[1] + s * l * .24, h * .5), (L * .5, l * .3, h * .52), c, w)
        boule_f(F, (b[0] - L * .12, b[1], h * .5), (L * .36, l * .42, h * .5), c, w)
    return f

DROMADAIRE = dict(
    nom='dromadaire', cible=1880, rayon=.035, finesse=210, serre=.7,
    corps=[(-1.2, 1.1, .035, .04, .04), (-1.14, 1.35, .022, .022, .022), (-1.08, 1.62, .032, .032, .032), (-1.0, 1.72, .12, .1, .14), (-.8, 1.78, .24, .17, .28),
           (-.4, 1.8, .32, .24, .38), (-.05, 1.84, .35, .4, .44), (.3, 1.86, .35, .58, .5), (.62, 1.82, .33, .29, .52), (.95, 1.72, .26, .2, .42),
           (1.2, 1.6, .17, .16, .26), (1.42, 1.62, .125, .125, .165), (1.6, 1.86, .108, .11, .135), (1.7, 2.12, .098, .1, .115), (1.82, 2.335, .105, .105, .105, 2.1),
           (1.99, 2.355, .1, .085, .105, 2.2), (2.18, 2.27, .07, .055, .09, 2.3), (2.33, 2.19, .062, .046, .072, 2.3), (2.4, 2.16, .038, .03, .044)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'cou3', 'tete'], [4, 6, 8, 10, 11, 12, 14, 18], None) + chaine(['queue1', 'queue2'], [3, 2, 0], 'bassin'),
    yeux=[(2.045, 2.375, .034, .5)],
    coul=dict(dos=lin('#b08248'), flanc=lin('#c99c5e'), ventre=lin('#dfc090'), patte_sombre=.1), peau=dromadaire_peau, volumes=dromadaire_volumes, extras=dromadaire_extras,
    pattes=[
        membre('ar', 'bassin', [(-.66, .17, 1.72, .27, .15), (-.54, .18, 1.46, .22, .15), (-.44, .18, 1.16, .15, .12), (-.58, .18, .94, .095, .085), (-.76, .17, .72, .08, .07), (-.70, .17, .36, .048, .046), (-.64, .17, .1, .06, .06)], bout=pied_large(.21, .17, .085, None)),
        membre('av', 'poitrine', [(.92, .17, 1.66, .22, .14), (.88, .18, 1.42, .17, .13), (.83, .18, 1.14, .12, .1), (.87, .17, .9, .082, .078), (.91, .17, .68, .078, .072), (.92, .17, .36, .048, .046), (.95, .17, .1, .062, .062)], bout=pied_large(.23, .19, .09, None)),
    ])


# ------------------------------------------------------------------ vipère à cornes : 60 cm, la tête en triangle, deux petites cornes au-dessus des yeux
def vipere_peau(c, u, cy, p):
    if cy > -0.1: c = mel(c, lin('#8a6238'), .8 * doux(math.sin(u * 7.2) * 2.4 - .5) * doux((cy + .1) / .5))   # des taches brunes en travers du dos
    if u > 11 and abs(p[2] - .0195) < .0035 and u > 11.9: c = mel(c, lin('#7a5632'), .7)         # le trait qui part de l'œil
    return c

def vipere_volumes(P, C):
    c = VIPERE['coul']['flanc']; P.deux(lambda F: boule_f(F, (.243, .0125, .0165), (.017, .0115, .0085), c, TETE)); P.deux(lambda F: boule_f(F, (.268, .0112, .0255), (.0095, .0052, .0042), c, TETE))        # les glandes à venin, l'arcade

def vipere_extras(F, C, fine):
    paire(F, lambda: pointe(F, (.267, .0108, .027), (.262, .0135, .043), .0028, lin('#c9a060'), TETE, n=6, coul2=lin('#7a5632'), courbe=(-.002, 0, 0)))
    paire(F, lambda: bouche(F, fine, [(.292, .0148), (.275, .0135), (.255, .013)], .0008, lin('#6a4a2a')))

VIPERE = dict(
    nom='vipere', cible=820, rayon=.02, finesse=330, serre=.6,
    corps=[(-.3, .006, .003, .003, .003)] + [(-.3 + .05 * i, .019 if 2 < i < 11 else .014, w, w * .82, w * .9, 2.3) for i, w in
            ((1, .009), (2, .014), (3, .018), (4, .021), (5, .023), (6, .024), (7, .024), (8, .022), (9, .019), (10, .013))] +
          [(.225, .018, .0125, .009, .011, 2.4), (.25, .0195, .019, .0105, .011, 2.4), (.275, .0185, .0155, .009, .0095, 2.4), (.294, .0165, .0085, .0055, .0065)],
    os=chaine(['bassin', 'c1', 'c2', 'c3', 'c4', 'c5', 'c6', 'c7', 'c8', 'c9', 'cou1', 'tete'], [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 14], None),
    yeux=[(.2755, .0222, .0036, .5, .4)],
    coul=dict(dos=lin('#d9b47a'), flanc=lin('#e6c690'), ventre=lin('#f6e8c8')), peau=vipere_peau, volumes=vipere_volumes, extras=vipere_extras, pattes=[])


TOUS = [LION, ZEBRE, GIRAFE, elephant(), elephant(True), JAGUAR, CAPUCIN, CAIMAN, TOUCAN, ours(), ours(True), PHOQUE, RENARD, DROMADAIRE, FENNEC, VIPERE]

if __name__ == '__main__':
    choix = sys.argv[1:]
    for S in TOUS:
        if choix and S['nom'] not in choix: continue
        f = os.path.join(SORTIE, S['nom'] + '.glb'); tris, som = fabrique_fondu(S, f)
        print(f"{S['nom']:12s} {tris:6d} triangles {som:6d} sommets {os.path.getsize(f) // 1024:5d} Ko")
