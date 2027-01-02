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
    return c

def ML(x): return x if x < 1.93 else 1.93 + (x - 1.93) * .74      # le museau du lion : court et carré ; tout ce qui est devant l'œil recule d'un quart
def lion_volumes(P, C):
    pal = P.spec['coul']; f, cl = pal['flanc'], lin('#f3e6cc'); cr, cr2 = lin('#8a4f1c'), lin('#4a2810')
    P.deux(lambda F: boule_f(F, (ML(2.075), .048, 1.195), (.074, .062, .060), cl, TETE)); boule_f(P.fondre(), (ML(2.085), 0, 1.112), (.066, .064, .050), cl, TETE)      # les grosses babines, le menton
    P.deux(lambda F: boule_f(F, (1.85, .105, 1.255), (.10, .068, .10), f, TETE)); P.deux(lambda F: boule_f(F, (1.885, .072, 1.422), (.055, .042, .026), pal['dos'], TETE)); boule_f(P.fondre(), (ML(2.02), 0, 1.318), (.10, .052, .032), f, TETE)      # les pommettes, l'arcade, le nez long et large
    F = P.fondre(); L = [(.92, .92, .2, .30), (1.08, 1.02, .30, .40), (1.26, 1.10, .345, .43), (1.44, 1.17, .345, .41), (1.58, 1.255, .305, .335), (1.71, 1.31, .235, .25)]      # la crinière : elle descend sur la poitrine et encadre la face
    us = np.linspace(0, 5, 26); L = np.array(L); V = np.array([spline(L, u) for u in us])
    tube(F, [(v[0], 0, v[1]) for v in V], V[:, 2], V[:, 3], n=30, coul=lambda i, cy, p: mel(mel(cr2, cr, .55 + .45 * cy), lin('#b87a34'), .7 * doux((p[0] - 1.6) / .1)), poids=lambda i, p: {'poitrine': 1 - doux((p[0] - 1.0) / .3), 'cou1': doux((p[0] - 1.0) / .3) * (1 - doux((p[0] - 1.45) / .2)), 'tete': doux((p[0] - 1.45) / .2)})

def lion_teinte(c, p):
    x, y, z = p; y = abs(y)
    if x < 1.8: return c
    b = doux((x - 1.92) / .05) * doux((1.262 - z - .3 * max(0, y - .05)) / .035); c = np.append(mel(c, BLANC, .85 * b), c[3])                       # les babines et le menton clairs
    o = math.exp(-((y - .072) ** 2 + (z - 1.345) ** 2 * 2) / .0009); return np.append(mel(c, BLANC, .55 * o), c[3])      # un croissant clair sous l'œil

def lion_extras(F, C, fine):
    pal = LION['coul']; tr = nu(lin('#2a1814'))
    paire(F, lambda: pavillon(F, (1.655, .125, 1.435), (-.05, .55, .8), (1, .35, .1), .125, .064, lambda s: math.sin(math.pi * (.3 + .62 * s)) ** .6, .03, pal['dos'], lin('#5a4030'), TETE, bord=pal['flanc']))
    nez_felin(F, fine, 1.262, .050, .040, nu(lin('#7a4a42')), nu(lin('#1c100e')), .011)
    trait(F, fine, [(ML(2.17), 0, 1.225), (ML(2.17), 0, 1.195), (ML(2.16), 0, 1.172)], .0055, tr, n=4)
    paire(F, lambda: trait(F, fine, [(ML(2.16), .002, 1.172), (ML(2.14), .045, 1.152), (ML(2.05), .085, 1.150), (1.94, .095, 1.172)], .0065, tr, n=9))
    paire(F, lambda: moustaches(F, fine, ML(2.085), 1.225, .20, .0022, nu(lin('#fbf6ea')), 4))

COUSSIN = lambda L, l, h, c=None, dg=4, av=.0: patte_large(L, l, h, dg, av, c)
LION = dict(
    nom='lion', cible=1560, rayon=.045,
    corps=[(-1.28, .42, .05, .05, .05), (-1.18, .4, .055, .06, .06), (-1.0, .42, .024, .024, .024), (-.72, .58, .026, .026, .026), (-.45, .86, .034, .034, .034),
           (-.3, 1.0, .13, .1, .16), (0, 1.02, .2, .17, .25), (.5, 1.0, .21, .16, .26), (.95, 1.02, .23, .19, .34), (1.22, 1.08, .2, .19, .28),
           (1.45, 1.22, .16, .165, .18), (1.66, 1.33, .165, .15, .17, 2.2), (1.81, 1.33, .15, .122, .165, 2.3), (1.95, 1.282, .100, .088, .14, 2.5), (ML(2.06), 1.262, .088, .064, .128, 2.6), (ML(2.13), 1.254, .080, .052, .114, 2.6), (ML(2.165), 1.247, .058, .038, .084, 2.4)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 11, 16], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [5, 4, 3, 2, 0], 'bassin'),
    yeux=[(1.9, 1.366, .034, .404, .7, .078)],
    coul=dict(dos=lin('#c08c3c'), flanc=lin('#d6a552'), ventre=lin('#f0dcae'), patte_sombre=0), peau=lion_peau, teinte=lion_teinte, volumes=lion_volumes, extras=lion_extras,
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
    x, y, z = v; tronc = min(x, 1.0) * 32 + max(0, min(x, 1.76) - 1.0) * 22 + max(0, x - 1.76) * 40 + doux((x - 1.70) / .14) * (abs(y) - .06) * 170 + doux((x - .7) / .6) * (z - 1.2) * 33                  # le cou monte : les rayures suivent ; sur le front, fines et en long, elles se rejoignent vers le nez
    r = doux((.42 - x) / .55); croupe = z * 34 + x * 14 - 39.8      # les deux tracés se valent au milieu du passage : aucune rayure ne se casse
    ph = mel1(tronc, croupe, r); bas = z * 58 - (62.6 if x < .5 else 17.6); k = doux((1.0 - z) / .2)
    ph = mel1(ph, bas, k); m = 1 - doux((x - 2.1) / .08)
    if .25 < x < .95 and z < 1.0: m *= doux((z - .9) / .1)                     # le ventre reste blanc
    m *= 1 - math.exp(-(((x - 1.885) / .046) ** 2 + ((z - 1.826) / .028) ** 2) ** 2) * (abs(y) > .03)      # pas de rayure sur l'œil : la peau y est grise, et l'œil sombre se voit
    return (ph, m * doux(z / .12) * (0 if x < -.72 and z < .75 else 1))
mel1 = lambda a, b, t: a + (b - a) * t

def zebre_teinte(c, p):
    x, y, z = p; o = math.exp(-(((x - 1.885) / .038) ** 2 + ((z - 1.826) / .023) ** 2) ** 2) * (abs(y) > .03); return np.append(mel(tuple(c[:3]), lin('#3a2e29'), .85 * o), c[3])      # la peau sombre autour de l'œil

def zebre_volumes(P, C):
    b, m = BLANC, lin('#241c1a'); P.deux(lambda F: boule_f(F, (1.80, .062, 1.735), (.125, .046, .125), b, TETE)); P.deux(lambda F: boule_f(F, (2.255, .040, 1.555), (.046, .032, .044), m, TETE)); boule_f(P.fondre(), (2.20, 0, 1.488), (.056, .048, .036), m, TETE)      # la ganache, profonde et ronde ; les naseaux, larges ; la lèvre du bas
    P.deux(lambda F: boule_f(F, (1.865, .070, 1.868), (.050, .026, .022), b, TETE))      # l'arcade de l'œil
    P.deux(lambda F: boule_f(F, (-.12, .14, 1.16), (.27, .12, .26), b, {'bassin': 1.0}))

def zebre_extras(F, C, fine):
    n = 26; d0 = len(F.v)
    crete(F, C, 8.7, 11.05, n, lambda t: .12 * (1 - .75 * doux((t - .86) / .14)), .026, lambda t, cy: BLANC if cy < .8 else NOIR, h0=.98, dents=.06); F.raye = range(d0, len(F.v))      # la crinière dressée, courte comme une brosse : les rayures du cou y montent
    paire(F, lambda: pavillon(F, (1.70, .055, 1.955), (-.18, .32, 1), (1, .5, .2), .17, .045, lambda s: math.sin(math.pi * (.24 + .72 * s)) ** .75, .03, BLANC, lin('#a8968a'), TETE, bord=lin('#3a2e2a'), pointe_=(NOIR, .62)))
    paire(F, lambda: naseau(F, fine, 2.268, 1.560, .021, .012, 48, nu(lin('#050303')), lin('#3a302d')))
    paire(F, lambda: bouche(F, fine, [(2.30, 1.490), (2.25, 1.496), (2.19, 1.522), (2.13, 1.560)], .0045, nu(lin('#080505')), n=13))

ZEBRE = dict(
    nom='zebre', cible=2150, rayon=.04,
    corps=[(-.95, .55, .045, .05, .05), (-.82, .62, .04, .045, .045), (-.62, .9, .022, .022, .022), (-.5, 1.16, .028, .028, .028),
           (-.42, 1.26, .12, .08, .14), (-.2, 1.3, .24, .15, .26), (.1, 1.28, .27, .165, .3), (.6, 1.22, .29, .155, .33), (1.0, 1.24, .25, .175, .34),
           (1.3, 1.36, .16, .2, .25), (1.52, 1.6, .105, .15, .17), (1.72, 1.84, .1, .11, .13, 2.2), (1.9, 1.795, .088, .097, .126, 2.3),
           (2.08, 1.675, .070, .074, .092, 2.4), (2.21, 1.572, .062, .062, .074, 2.5), (2.285, 1.518, .050, .048, .054, 2.4)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'tete'], [5, 7, 8, 9, 10, 11, 15], None) + chaine(['queue1', 'queue2', 'queue3'], [4, 3, 2, 0], 'bassin'),
    yeux=[(1.885, 1.828, .031, .62, .3)], phase=zebre_phase, teinte=zebre_teinte,
    coul=dict(dos=BLANC, flanc=BLANC, ventre=BLANC, patte_sombre=0), peau=zebre_peau, volumes=zebre_volumes, extras=zebre_extras,
    pattes=[
        membre_de('cheval_ar', 'ar', 'bassin', -.18, .17, 1.22, serre=.03, dessus=sabot(.05, .085, nu(lin('#2a2422')))),
        membre_de('cheval_av', 'av', 'poitrine', 1.08, .15, 1.2, serre=.02, dessus=sabot(.05, .085, nu(lin('#2a2422')))),
    ])


# ------------------------------------------------------------------ girafe : 5 m de haut, un très long cou
def girafe_peau(c, u, cy, p):
    creme = lin('#f0dcae')
    if u < 0.9: return NOIR
    return mel(creme, lin('#8a6a54'), .75 * doux((p[0] - 2.12) / .09)) if p[2] > 4.6 else creme

def girafe_phase(v):
    x, y, z = v; m = doux((z - .95) / .25) * (1 - doux((x - 1.86) / .13) * (z > 4.5)) * (1 - doux((z - 5.375) / .02)) * (0 if x < -1.1 else 1)
    if -.55 < x < .5 and z < 2.72 and abs(y) < .2: m *= doux((z - 2.45) / .2)
    return (1.0, m)

def girafe_teinte(c, p):
    x, y, z = p; y = abs(y)
    if z < 5.0 or x < 1.72: return c
    h = 5.31 - (x - 1.86) * .43 if x > 1.86 else 5.31; f = doux((z - h - .015) / .05) * (1 - doux((x - 2.12) / .09)) * (1 - doux((z - 5.44) / .05)); r = mel(tuple(c[:3]), lin('#b5804a'), .7 * f)      # le front et le dessus du nez, fauves
    o = math.exp(-(((x - 1.862) / .055) ** 2 + ((z - 5.330) / .036) ** 2) ** 2) * (y > .03); return np.append(mel(r, lin('#5a3a26'), .8 * o), c[3])

def girafe_volumes(P, C):
    c = lin('#f0dcae'); m = lin('#9a7a62'); P.deux(lambda F: boule_f(F, (1.83, .056, 5.275), (.115, .042, .10), c, TETE)); P.deux(lambda F: boule_f(F, (2.210, .034, 5.171), (.050, .030, .040), m, TETE)); boule_f(P.fondre(), (2.247, 0, 5.132), (.040, .047, .036), m, TETE); boule_f(P.fondre(), (2.172, 0, 5.084), (.070, .047, .036), m, TETE)      # la ganache, les naseaux, la lèvre du haut, longue et souple, celle du bas
    P.deux(lambda F: boule_f(F, (1.835, .066, 5.378), (.060, .028, .022), c, TETE)); boule_f(P.fondre(), (1.86, 0, 5.385), (.085, .040, .034), c, TETE)      # l'arcade, la bosse du front
    P.deux(lambda F: boule_f(F, (-.68, .17, 2.4), (.36, .16, .42), c, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.52, .17, 2.75), (.26, .13, .42), c, {'poitrine': 1.0}))
    P.deux(lambda F: tube(F, [(1.71, .050, 5.35), (1.672, .058, 5.45), (1.640, .063, 5.530)], [.042, .031, .029], n=16, coul=lambda i, cy, p: mel(c, lin('#7a5230'), .5 * i), poids=lambda i, p: TETE))        # deux cornes couvertes de peau : les ossicônes

def girafe_extras(F, C, fine):
    crete(F, C, 9.2, 13.75, 30, lambda t: .085 * (1 - .7 * doux((t - .88) / .12)), .024, lin('#8a4f22'), h0=.98, dents=.12)
    paire(F, lambda: pavillon(F, (1.70, .085, 5.33), (-.35, 1, .22), (1, .3, .1), .2, .05, lambda s: math.sin(math.pi * (.2 + .76 * s)) ** .8, .03, lin('#e6cf9c'), lin('#7a5c4c'), TETE))
    def touffe():      # au bout de la corne, un pinceau de poils noirs
        a = np.array((1.640, .063, 5.525)); n_ = lin('#2a1c14'); boule(F, a + (-.002, 0, .010), (.032, .031, .030), n_, TETE, n=10, m=6)
        for i in range(9): t = i * 2.4; r = .027 * math.sqrt((i + .5) / 9); b = a + (math.cos(t) * r, math.sin(t) * r, .018 - r * .3); pointe(F, b, b + (math.cos(t) * r * .35 - .010, math.sin(t) * r * .35, .034 - r * .5), .0135, n_, TETE, n=3)
    paire(F, touffe)
    paire(F, lambda: naseau(F, fine, 2.215, 5.186, .023, .0075, -30, nu(lin('#1c100e')), lin('#8a6a54'), (.35, 1, .30))); paire(F, lambda: bouche(F, fine, [(2.278, 5.115), (2.225, 5.102), (2.156, 5.111), (2.078, 5.143)], .0045, nu(lin('#3a2420')), n=14))
    lg = nu(lin('#33283c')); tube(F, [(2.215, 0, 5.104), (2.266, .008, 5.094), (2.290, .022, 5.072), (2.288, .034, 5.050)], [.016, .016, .013, .007], n=8, coul=lambda i, cy, p: lg, poids=lambda i, p: TETE)      # la langue, sombre (presque noire au bout) : elle sort, elle attrape les feuilles

GIRAFE = dict(
    nom='girafe', cible=2700, finesse=260, rayon=.022,
    corps=[(-1.42, 1.5, .04, .06, .06), (-1.36, 1.72, .035, .05, .05), (-1.25, 2.1, .022, .022, .022), (-1.12, 2.45, .032, .032, .032),
           (-1.02, 2.56, .14, .1, .16), (-.75, 2.68, .28, .2, .34), (-.3, 2.84, .34, .24, .44), (.2, 3.02, .35, .26, .54), (.55, 3.2, .29, .3, .58),
           (.8, 3.5, .2, .26, .44), (1.02, 3.92, .15, .2, .26), (1.22, 4.34, .125, .16, .2), (1.4, 4.74, .11, .135, .155), (1.56, 5.08, .098, .115, .125),
           (1.7, 5.29, .092, .1, .11, 2.1), (1.86, 5.31, .083, .088, .108, 2.2), (2.034, 5.236, .067, .066, .090, 2.3), (2.173, 5.175, .066, .058, .082, 2.5), (2.247, 5.150, .060, .050, .066, 2.4)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'cou3', 'cou4', 'tete'], [5, 7, 8, 9, 10, 12, 13, 14, 18], None)
       + chaine(['queue1', 'queue2', 'queue3'], [4, 3, 2, 0], 'bassin'),
    yeux=[(1.862, 5.332, .036, .60, .3)], phase=girafe_phase, teinte=girafe_teinte,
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
    S['yeux'] = [((1.98 if not bebe else 1.86) * k, (2.93 if not bebe else 3.02) * k, .066 * k * (.96 if bebe else 1), .56 if bebe else .45, .35)]
    S['peau'] = lambda c, u, cy, p: NOIR if u < .55 else mel(c, rose, .22 * doux((u - 12) / 4))        # la trompe tire un peu sur le rose
    S['coul'] = dict(dos=gris2, flanc=gris, ventre=clair, patte_sombre=.15)
    dz = .1 if bebe else 0; dx = -.09 if bebe else 0
    def volumes(P, C):
        P.deux(lambda F: boule_f(F, X(1.62 + dx, .2, 3.36 + dz), X(.34, .24, .3), gris, TETE))                              # les deux bosses du front
        P.deux(lambda F: boule_f(F, X(1.72 + dx, .3, 2.72 + dz), X(.36, .2, .34), gris, TETE)); boule_f(P.fondre(), X(1.82 + dx, 0, 2.28 + dz), X(.3, .14, .16), clair, TETE)      # les joues, la lèvre du bas
        if bebe: boule_f(P.fondre(), X(1.99 + dx, 0, 2.275 + dz), X(.15, .085, .075), mel(clair, rose, .5), TETE)      # chez le petit, la lèvre du bas en pointe, sous la trompe : la bouche est là
        if not bebe: P.deux(lambda F: tube(F, [X(1.9, .24, 2.62), X(2.12, .27, 2.42), X(2.26, .285, 2.32)], [.16, .125, .095], n=20, coul=lambda i, cy, p: gris, poids=lambda i, p: TETE))      # le fourreau des défenses
        P.deux(lambda F: boule_f(F, X(-1.55, .5, 2.2), X(.62, .32, .7), gris, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, X(.72, .48, 2.3), X(.42, .28, .66), gris, {'poitrine': 1.0}))
        t = np.array(S['corps'][-1][:2]); d = {'trompe4': 1.0}      # les deux « doigts » du bout de la trompe
        boule_f(P.fondre(), (t[0] + .05 * k, 0, t[1] + .055 * k), X(.07, .035, .028), rose, d); boule_f(P.fondre(), (t[0] + .035 * k, 0, t[1] - .055 * k), X(.06, .035, .028), rose, d)
    S['volumes'] = volumes
    ob = X(1.34 + dx, .47, 3.12 + dz)      # l'attache de l'oreille
    def extras(F, C, fine):
        def oreille_g():      # la grande oreille d'Afrique : un éventail qui part de l'attache, arrondi derrière, un lobe en pointe douce vers le bas, le haut roulé vers le corps. Une feuille à deux faces.
            nx, ny = 6, 15; w = {'oreille.G': 1.0}; q = .9 if bebe else 1; G = []
            tour = np.array([(.03, -.70), (.13, -.98), (.33, -1.16), (.55, -1.08), (.78, -.78), (1.00, -.40), (1.13, .02), (1.06, .38), (.80, .58), (.44, .60), (.16, .50), (.02, .34)])      # vers l'arrière, vers le haut
            for face in (1, -1):
                g = []
                for i in range(nx + 1):
                    s = 1 - (1 - i / nx) ** 1.35; L = []      # plus serré vers le bord, qui se courbe
                    for j in range(ny + 1):
                        t = j / ny; e = spline(tour, t * (len(tour) - 1)); a = np.array((0, -.66 + .96 * t)); u, h = a + (e - a) * s; k_ = u / 1.13; hb = doux((t - .52) / .22) * (1 - .6 * doux((t - .93) / .07)); roule = doux((s - .74) / .26) * hb
                        y = (1.02 if bebe else 1.12) * math.sin(k_ * 1.62) ** .82 + .030 * math.sin(h * 7.5 + 1) * k_ * k_ + .022 * math.sin(k_ * 11) * k_ * doux(-h) - .17 * roule * roule; h -= .06 * roule
                        y -= 0 if face > 0 else .04 * (1 - s ** 4) * doux(s * 5)
                        c = mel(mel(gris, rose, .3), gris2, .45 * (1 - doux((s - .7) / .3))) if face > 0 else mel(gris, gris2, .3)
                        L.append(F.som(ob + q * X(-1.12 * k_, y, h), c, w if s > .12 else {'oreille.G': .5, 'tete': .5}))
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
        paire(F, lambda: trait(F, fine, [sur_peau(fine, (x + dx) * k, (z + dz) * k)[0] for x, z in (((1.99, 2.345), (1.91, 2.365), (1.83, 2.395), (1.76, 2.435)) if bebe else ((1.98, 2.36), (1.86, 2.39), (1.74, 2.43), (1.62, 2.52)))], (.008 if bebe else .013) * k, lin('#5e534d' if bebe else '#4a403c'), enfonce=.3))      # la commissure, entre la joue et la lèvre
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
    return c

def jaguar_phase(v):
    x, y, z = v; t = max(doux((x - .80) / .14), doux((.54 - z) / .13), doux((-.24 - x) / .06))      # la queue porte aussi des points pleins
    return (1 - t, (1 - doux((x - 1.419) / .05) * doux((.90 - z) / .03)) * (1 - doux((x - 1.469) / .03)) * doux((z - .05) / .05))          # des rosettes sur le tronc (1), des points pleins sur la tête et les pattes (0)

def jaguar_volumes(P, C):
    f, cl = JAGUAR['coul']['flanc'], lin('#fbf4e2')
    P.deux(lambda F: boule_f(F, (1.468, .040, .828), (.064, .050, .042), cl, TETE)); boule_f(P.fondre(), (1.457, 0, .782), (.060, .054, .032), cl, TETE)
    P.deux(lambda F: boule_f(F, (1.27, .098, .868), (.09, .062, .09), f, TETE)); P.deux(lambda F: boule_f(F, (1.335, .062, 1.000), (.044, .036, .020), f, TETE)); boule_f(P.fondre(), (1.419, 0, .920), (.10, .042, .024), f, TETE)
    P.deux(lambda F: boule_f(F, (-.02, .11, .68), (.21, .1, .2), f, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.8, .12, .66), (.17, .09, .22), f, {'poitrine': 1.0}))

def jaguar_teinte(c, p):
    x, y, z = p; y = abs(y); cl = lin('#fbf4e2')
    if x < 1.2: return c if x > -.72 else np.append(mel(tuple(c[:3]), NOIR, doux((-.72 - x) / .05)), c[3])      # le bout de la queue, noir
    b = doux((x - 1.368) / .05) * doux((.880 - z - .3 * max(0, y - .04)) / .03); o = math.exp(-((y - .062) ** 2 + (z - .928) ** 2 * 2) / .0006) + .8 * math.exp(-((y - .058) ** 2 + (z - .998) ** 2 * 3) / .0005); r = mel(tuple(c[:3]), cl, min(1, max(.9 * b, .75 * o)))
    d = math.hypot((y - .066) / .030, (z - .960 - (y - .066) * .35) / .019); k = (1 - doux((d - .8) / .5)) * (x > 1.30); l = math.exp(-((y - .045 + (.95 - z) * .25) / .0065) ** 2) * doux((.955 - z) / .015) * doux((z - .905) / .02) * (x > 1.33); return np.append(mel(r, lin('#1a100c'), .95 * max(k, .7 * l)), c[3])      # les babines claires, un croissant sous l'œil et un autre au-dessus ; le bord noir de l'œil, qui file vers le nez

def jaguar_extras(F, C, fine):
    tr = nu(lin('#2a1814'))
    paire(F, lambda: pavillon(F, (1.175, .100, 1.018), (-.12, .6, .75), (1, .4, .1), .072, .046, lambda s: math.sin(math.pi * (.3 + .62 * s)) ** .5, .02, NOIR, lin('#e2c49a'), TETE, bord=lin('#e8b048')))
    nez_felin(F, fine, .876, .038, .030, nu(lin('#a8625a')), nu(lin('#1c100e')), .009)
    trait(F, fine, [(1.520, 0, .848), (1.520, 0, .828), (1.511, 0, .812)], .0045, tr, n=4)
    paire(F, lambda: trait(F, fine, [(1.511, .002, .812), (1.499, .035, .800), (1.436, .076, .798), (1.368, .085, .816)], .0042, tr, n=15))
    def joue():
        for dx, dz in ((-.002, .012), (.022, .006), (-.018, -.004), (.008, -.010)): p, n = sur_peau(fine, 1.465 + dx, .838 + dz); boule(F, p, (.0042, .003, .0042), NOIR, TETE, n=5, m=3)
    paire(F, joue); paire(F, lambda: moustaches(F, fine, 1.478, .848, .16, .0018, nu(lin('#fbf6ea')), 4))

JAGUAR = dict(
    nom='jaguar', cible=2250, rayon=.045,
    corps=[(-.86, .34, .026, .026, .026), (-.78, .3, .032, .032, .032), (-.6, .3, .034, .034, .034), (-.42, .44, .038, .038, .038), (-.31, .6, .048, .046, .048),
           (-.23, .7, .12, .09, .13), (0, .74, .195, .14, .23), (.36, .715, .215, .14, .26), (.7, .73, .22, .165, .29), (.89, .78, .18, .16, .23),
           (1.03, .86, .152, .15, .165), (1.17, .925, .155, .13, .15, 2.2), (1.285, .922, .142, .102, .145, 2.3), (1.381, .885, .096, .068, .122, 2.5), (1.452, .868, .078, .048, .102, 2.6), (1.499, .860, .068, .036, .086, 2.6), (1.521, .855, .046, .026, .06, 2.4)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 11, 16], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [5, 4, 3, 2, 0], 'bassin'),
    yeux=[(1.352, .960, .0275, .56, .8, .066)], phase=jaguar_phase,
    coul=dict(dos=lin('#d2902c'), flanc=lin('#e4a842'), ventre=lin('#f8eed6'), patte_sombre=.05), peau=jaguar_peau, teinte=jaguar_teinte,
    peau_patte=lambda c, t, p, pat: mel(c, lin('#f8eed6'), .35 * (p[1] < pat['pts'][0][1] - .03)), volumes=jaguar_volumes, extras=jaguar_extras,
    pattes=[
        membre_de('felin_ar', 'ar', 'bassin', -.04, .13, .72, 1.12, serre=.02, bout=COUSSIN(.15, .125, .068, av=.02)),
        membre_de('felin_av', 'av', 'poitrine', .8, .135, .72, 1.18, serre=.02, bout=COUSSIN(.165, .14, .072, av=.02)),
    ])


# ------------------------------------------------------------------ singe capucin : 45 cm, une longue queue qui s'enroule, des mains et des pieds qui attrapent, posés à plat
def capucin_peau(c, u, cy, p): return mel(lin('#2e2018'), lin('#7a5230'), doux((u - 7) / 5)) if u < 13 else lin('#7a5230')

def capucin_teinte(c, p):
    """La face nue et claire, un tour de poils crème, la calotte sombre qui descend en pointe sur le front ; les épaules et la gorge crème."""
    x, y, z = p; y = abs(y); brun, sombre, creme, peau = lin('#7a5230'), lin('#2a1c14'), lin('#efdfba'), lin('#dfb094'); a = c[3]
    if x < .16 or z < .17: return c
    t = doux((x - .275) / .05) * doux((z - .33) / .05); k = doux((x - .19) / .07) * (.85 if z < .36 else .7) * doux((z - .2) / .06); r = mel(tuple(c[:3]), creme, max(t, k))
    zc = .478 + min(y, .04) * .42 - max(0, .41 - x) * .55; r = mel(r, sombre, doux((x - .262) / .03) * doux((z - .40) / .02) * doux((z - zc) / .010 + .5))      # la calotte
    if x > .40: d = math.hypot(y / .043, (z - .436) / (.040 if z > .436 else .050)); f = 1 - doux((d - .92) / .16); f *= 1 - doux((z - zc) / .010 + .5); r = mel(r, peau, .9 * f); a = 1 - .6 * f
    return np.array(tuple(r) + (a,))

def capucin_volumes(P, C):
    creme, peau, sombre, brun = lin('#efdfba'), lin('#dfb094'), lin('#2e2018'), lin('#7a5230')
    boule_f(P.fondre(), (.368, 0, .462), (.074, .066, .064), sombre, TETE); boule_f(P.fondre(), (.405, 0, .440), (.040, .052, .050), peau, TETE); P.deux(lambda F: boule_f(F, (.388, .040, .424), (.036, .024, .040), creme, TETE))      # le crâne rond, la face plate, les joues poilues
    P.deux(lambda F: boule_f(F, (.425, .021, .4670), (.015, .023, .012), peau, TETE)); boule_f(P.fondre(), (.446, 0, .416), (.030, .0285, .022), peau, TETE); boule_f(P.fondre(), (.440, 0, .397), (.024, .022, .014), peau, TETE)      # l'arcade, le museau court, le menton
    boule_f(P.fondre(), (.452, 0, .444), (.014, .0075, .022), peau, TETE); boule_f(P.fondre(), (.470, 0, .4315), (.009, .0145, .0075), peau, TETE)      # l'arête du nez, le nez large et plat
    P.deux(lambda F: boule_f(F, (-.09, .036, .30), (.062, .04, .06), brun, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.25, .04, .33), (.05, .035, .055), brun, {'poitrine': 1.0}))

def capucin_extras(F, C, fine):
    s2 = lin('#4a2a20')
    paire(F, lambda: pavillon(F, (.372, .060, .448), (-.45, .55, .35), (.75, .75, 0), .030, .019, lambda s: math.sin(math.pi * (.28 + .64 * s)) ** .5, .007, lin('#d3a488'), lin('#b07a60'), TETE, n=7, m=6, mat=.45))
    def narine(): p, n = touche(fine, (9, .0098, .4285), (-1, 0, 0)); colle(F, fine, p, (1, .55, -.25), lambda a: (math.cos(a) * .0036, math.sin(a) * .0021 * (1 - .3 * math.cos(a))), .0003, lin('#3a2018') + (.6,), n=9, m=2, bord=.0003)      # les narines des singes d'Amérique, écartées, ouvertes sur le côté
    paire(F, narine); paire(F, lambda: trait(F, fine, [(.476, 0, .4045), (.470, .012, .4035), (.455, .024, .4055), (.440, .031, .411)], .0011, s2, n=15))

def main_(L, l, h, coul):
    def f(F, b, c, w):
        boule_f(F, (b[0], b[1], h * .55), (L * .34, l * .42, h * .5), coul, w)
        for i in range(4): t = (i / 3 - .5) * 2; tube(F, [(b[0] + L * .15, b[1] + t * l * .28, h * .5), (b[0] + L * .45, b[1] + t * l * .42, h * .5), (b[0] + L * (.72 - .08 * abs(t)), b[1] + t * l * .5, h * .28)], [l * .13, l * .12, l * .085], n=10, coul=lambda i, cy, p: coul, poids=lambda i, p: w)
        tube(F, [(b[0], b[1] - l * .2, h * .5), (b[0] + L * .16, b[1] - l * .58, h * .4), (b[0] + L * .32, b[1] - l * .72, h * .28)], [l * .15, l * .12, l * .09], n=10, coul=lambda i, cy, p: coul, poids=lambda i, p: w)      # le pouce, de côté
    return f

s_ = lin('#2e2018')
CAPUCIN = dict(
    nom='capucin', cible=1560, rayon=.03, finesse=290, serre=.8,
    corps=[(-.335, .492, .009, .009, .009), (-.352, .470, .0105, .0105, .0105), (-.335, .447, .0115, .0115, .0115), (-.298, .455, .012, .012, .012), (-.282, .498, .0125, .0125, .0125), (-.304, .545, .013, .013, .013),
           (-.358, .568, .0135, .0135, .0135), (-.42, .548, .014, .014, .014), (-.456, .485, .0145, .0145, .0145), (-.445, .405, .015, .015, .015), (-.385, .338, .0165, .0165, .0165), (-.3, .305, .019, .019, .019),
           (-.2, .3, .03, .03, .035), (-.1, .31, .064, .055, .07), (.06, .315, .07, .055, .078), (.2, .32, .074, .058, .085), (.28, .355, .058, .055, .064),
           (.315, .398, .054, .054, .054), (.35, .430, .055, .055, .055), (.39, .435, .044, .044, .044)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [13, 14, 15, 16, 17, 19], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5'], [12, 9.6, 7.4, 5, 2.6, 0], 'bassin'),
    yeux=[(.449, .452, .0118, .60, 1.4, .0212)],
    coul=dict(dos=lin('#6e482a'), flanc=lin('#7a5230'), ventre=lin('#a88458'), patte_sombre=0), peau=capucin_peau, teinte=capucin_teinte, peau_patte=lambda c, t, p, pat: mel(c, s_, doux((t - .3) / .5)),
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
    P.deux(lambda F: boule_f(F, (.975, .072, .274), (.060, .036, .034), d, TETE)); boule_f(P.fondre(), (1.045, 0, .258), (.018, .062, .012), d, TETE)       # les yeux haut perchés, l'arête entre les deux (« à lunettes »)
    P.deux(lambda F: boule_f(F, (1.362, .024, .216), (.030, .020, .014), d, TETE)); P.deux(lambda F: boule_f(F, (.88, .118, .175), (.12, .052, .062), f, TETE))      # les narines, la mâchoire large
    P.deux(lambda F: boule_f(F, (1.275, .082, .192), (.05, .034, .026), d, TETE)); P.deux(lambda F: boule_f(F, (1.10, .098, .19), (.06, .030, .028), d, TETE))       # le bord du museau ondule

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
            x = (1.385, 1.36, 1.325, 1.29, 1.255, 1.20, 1.15, 1.10)[i]; p, n = sur_peau(fine, x, .180); pointe(F, p - n * .004 + (0, 0, .004), p + n * .003 + (0, 0, -(.017, .019, .024, .031, .021, .019, .023, .017)[i]), .0072, nu(BLANC), TETE, n=4)
    def narine(): p, n = sur_dos(fine, 1.368, .022); colle(F, fine, p, unit(n + np.array((.5, .4, 0))), lambda a: (math.cos(a) * .010, math.sin(a) * .0055 * (1 + .4 * math.cos(a))), .0006, nu(lin('#0e120a')), n=10, m=2, bord=.0006)      # deux croissants, tout en haut du museau
    paire(F, narine); paire(F, dents); paire(F, lambda: bouche(F, fine, [(1.41, .180), (1.385, .180), (1.33, .176), (1.27, .172), (1.19, .181), (1.10, .174), (1.0, .176), (.90, .160)], .0040, n=21, coul=lin('#23240f')))

def sur_dos(fine, x, y): return touche(fine, (x, y, 9), (0, 0, -1))

def patte_ecartee(L, l, h, coul, r):
    def f(F, b, c, w):
        boule_f(F, (b[0], b[1], h * .55), (L * .3, l * .4, h * .55), c, w)
        for i in range(4): a = (i - 1.2) * .42; tube(F, [(b[0], b[1], h * .55), (b[0] + math.cos(a) * L * .5, b[1] + math.sin(a) * L * .5, h * .5), (b[0] + math.cos(a) * L, b[1] + math.sin(a) * L, h * .16)], [r, r * .75, r * .4], n=9, coul=lambda i, cy, p: mel(c, coul, i / 2), poids=lambda i, p: w)
    return f

CAIMAN = dict(
    nom='caiman', cible=1590, rayon=.02, finesse=300, serre=.7,
    corps=[(-1.5, .13, .008, .02, .015), (-1.2, .14, .02, .06, .05), (-.9, .155, .042, .085, .08), (-.6, .17, .075, .1, .1), (-.3, .18, .12, .1, .12),
           (-.05, .19, .165, .1, .14, 2.3), (.25, .2, .205, .105, .155, 2.5), (.55, .2, .195, .1, .155, 2.5), (.78, .2, .145, .09, .125, 2.3),
           (.9, .207, .142, .076, .10, 2.4), (1.0, .204, .136, .060, .080, 2.6), (1.12, .195, .120, .050, .068, 2.8), (1.24, .190, .110, .040, .061, 2.9), (1.33, .187, .100, .036, .055, 2.8), (1.385, .185, .074, .031, .043, 2.5), (1.412, .183, .036, .016, .02)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [5, 6, 7, 8, 9, 16], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5'], [5, 4, 3, 2, 1, 0], 'bassin'),
    yeux=[(.985, .281, .0265, .56, .3)],
    coul=dict(dos=lin('#3a4a2a'), flanc=lin('#56683a'), ventre=lin('#d6d2a0'), patte_sombre=.3), peau=caiman_peau, volumes=caiman_volumes, extras=caiman_extras,
    pattes=[
        membre('ar', 'bassin', [(-.03, .11, .2, .085, .06), (-.03, .18, .2, .07, .055), (-.05, .245, .185, .052, .045), (-.09, .265, .125, .04, .036), (-.12, .265, .06, .03, .03), (-.09, .27, .035, .028, .03), (-.06, .275, .025, .025, .03)], bout=patte_ecartee(.12, .07, .03, lin('#22281a'), .017)),
        membre('av', 'poitrine', [(.62, .1, .195, .065, .05), (.62, .16, .19, .055, .045), (.60, .215, .17, .042, .038), (.61, .235, .115, .032, .03), (.63, .235, .055, .026, .026), (.65, .24, .035, .024, .026), (.665, .245, .025, .022, .026)], bout=patte_ecartee(.095, .06, .028, lin('#22281a'), .014)),
    ])


# ------------------------------------------------------------------ toucan toco : 55 cm, un bec énorme mais léger, la peau orange autour de l'œil cerclé de bleu
def toucan_peau(c, u, cy, p): return lin('#17161a')

def toucan_teinte(c, p):
    """Noir ; la gorge et la poitrine blanches, ourlées de rouge ; le croupion blanc ; le dessous de la queue rouge."""
    x, y, z = p; noir, blanc, rouge = lin('#17161a'), lin('#fbf6e6'), lin('#d83a2a')
    if c[3] < .5 or z < .06 and x > -.05 and abs(y) > .02: return c
    s = (x - .03) * .75 + (z - .20) * .66; t = (x - .03) * .66 - (z - .20) * .75; ax = float(np.interp(z, [.14, .20, .27, .33, .38], [-.03, .03, .08, .115, .150]))      # s : le long du corps, vers la tête ; t : vers le ventre
    dev = doux((x - ax - .002) / .008) * (1 - doux((z - .374) / .006)); w = dev * doux((s - .064) / .007); o = dev * doux((s - .052) / .005) * (1 - w) * (1 - doux((abs(y) - .030) / .02))
    r = mel(mel(noir, rouge, o * .85), blanc, w)
    r = mel(r, blanc, doux((-t - .028) / .010) * doux((s + .175) / .012) * (1 - doux((s + .085) / .012)))      # le croupion
    r = mel(r, rouge, doux((t - .010) / .010) * doux((s + .20) / .015) * (1 - doux((s + .105) / .015))); return np.array(r + (1.0,))

def toucan_extras(F, C, fine):
    noir, orange, jaune, feu = lin('#141318'), lin('#f58f16'), lin('#ffb52a'), lin('#e2560e'); W = {'aile.G': 1.0}
    # le bec : deux moitiés, chacune un cornet ; celle du haut, plus haute, se courbe et finit en crochet sous une tache noire
    us = [0, .065, .066, .16, .26, .36, .46, .55, .64, .72, .731, .80, .87, .93, .98, 1]
    hautL = np.array([(.176, .423), (.215, .4335), (.262, .4335), (.305, .422), (.342, .398), (.368, .362), (.381, .322)]); milL = np.array([(.176, .371), (.215, .376), (.262, .3755), (.305, .3645), (.342, .345), (.365, .328), (.379, .317)]); basL = np.array([(.176, .339), (.215, .3425), (.262, .3445), (.305, .339), (.342, .3275), (.362, .319), (.371, .3165)]); LG = [.0275, .0275, .0255, .0225, .018, .011, .002]
    def moitie(A, B, k, e, teinte):
        P_ = [(spline(A, u * 6), spline(B, u * 6), float(np.interp(u * 6, range(7), LG))) for u in us]
        tube(F, [((a[0] + b[0]) / 2, 0, (a[1] + b[1]) / 2) for a, b, w in P_], [max(.0012, w * k) for a, b, w in P_], [max(.0012, np.hypot(*(a - b)) / 2) for a, b, w in P_], n=12, e=e, coul=lambda i, cy, p: nu(teinte(us[i], cy)), poids=lambda i, p: TETE)
    moitie(hautL, milL, 1, 2.9, lambda u, cy: noir if u <= .065 or u >= .731 and (cy > -.75 or u > .95) else lin('#7a2c08') if cy < -.9 else mel(mel(orange, feu, doux((-cy - .1) / .8) * .75), jaune, doux((cy - .35) / .5)))
    moitie(milL + (0, .0012), basL, .92, 2.9, lambda u, cy: noir if u <= .065 else lin('#7a2c08') if cy > .9 else mel(orange, feu, .35 + .4 * u))
    def aile():      # l'aile pliée : une coque posée sur le flanc, puis quatre rangs de plumes qui se couvrent comme des tuiles
        def pose(s, t, e):      # s : le long de l'aile, de l'épaule (0) au bout (1) ; t : en travers, du bord du bas (-1) au dos (1)
            x, z = .088 - .215 * s, .262 - .178 * s; l = .044 * math.sin(math.pi * min(1, .16 + s * .72)) ** .6; x, z = x - .64 * l * t, z + .77 * l * t; p, n = sur_peau(fine, x, z); n = unit((n[0] * .3, max(n[1], .5), n[2] * .3)); return np.array((x, max(p[1], .016), z)) + n * e
        nx, ny = 7, 5; G = [[F.som(pose(i / nx * .72, j / ny * 2 - 1, .0015 + .0085 * (1 - (j / ny * 2 - 1) ** 4) * math.sin(math.pi * min(1, .12 + i / nx * .8)) ** .5), mel(noir, lin('#2c2a33'), .6) + (.8,), W) for j in range(ny + 1)] for i in range(nx + 1)]
        def tourne(q): A = [np.array(F.v[k]) for k in q[:3]]; F.face(q if np.dot(np.cross(A[1] - A[0], A[2] - A[0]), (.1, 1, .1)) > 0 else q[::-1], True, True)
        for i in range(nx):
            for j in range(ny): tourne([G[i][j], G[i + 1][j], G[i + 1][j + 1], G[i][j + 1]])
        for r, (n, s0, L, l, e) in enumerate([(5, .56, .48, .21, .0055), (5, .40, .34, .22, .0085), (5, .24, .25, .22, .0110), (4, .10, .22, .26, .0125)]):
            for i in range(n):
                t = -.82 + 1.62 * i / (n - 1); a = s0 + .06 * (1 - t * t); L_ = L * (1 + (.18 * -t if r == 0 else 0)); b0, b1 = mel(noir, lin('#26252e'), .6), lin('#5e5d70'); T_ = t * (.8 if r == 0 else 1); A = []
                for u, w, k in ((0, -.8, 0), (0, .8, 0), (.6, -1, .35), (.6, 0, .1), (.6, 1, .35), (.88, -.72, .9), (.9, 0, .35), (.88, .72, .9), (1, 0, 1)): A.append(F.som(pose(a + L_ * u, max(-1.15, min(1.05, T_ * (1 - .25 * u * (r == 0)) + l * w)), e + .0022 * (u - .5) + .0014 * (1 - abs(w)) + .0006 * (i % 2)), mel(b0, b1, k) + (.8,), W))
                for q in ((0, 2, 3), (0, 3, 1), (1, 3, 4), (2, 5, 6), (2, 6, 3), (3, 6, 7), (3, 7, 4), (5, 8, 6), (6, 8, 7)): tourne([A[k] for k in q])
    paire(F, aile, True)
    paire(F, lambda: colle(F, fine, (.158, .04, .392), (.12, 1, .10), lambda a: (math.cos(a) * (.0215 + .004 * (math.cos(a) < 0)), math.sin(a) * .0195), .0016, lambda k, a: nu(lin('#f7941c') if k > .62 else lin('#3a6ed0')), n=16, m=[.3, .56, .66, 1], bosse=6, bord=.0006))      # la peau nue : orange, avec un anneau bleu au ras de l'œil

def serres(F, b, c, w):
    for a in (.35, -.35): tube(F, [(b[0], b[1], .01), (b[0] + .02, b[1] + a * .02, .011), (b[0] + .042, b[1] + a * .045, .004)], [.0062, .006, .0035], n=9, coul=lambda i, cy, p: c, poids=lambda i, p: w); tube(F, [(b[0], b[1], .01), (b[0] - .018, b[1] + a * .03, .010), (b[0] - .036, b[1] + a * .05, .003)], [.0062, .006, .0035], n=9, coul=lambda i, cy, p: c, poids=lambda i, p: w)

TOUCAN = dict(
    nom='toucan', cible=560, rayon=.025, finesse=250, serre=.35,
    corps=[(x, z - .11, w, h, b) + tuple(e) for x, z, w, h, b, *e in
           [(-.285, .098, .034, .005, .005), (-.2, .14, .036, .011, .012), (-.12, .19, .042, .028, .03), (-.03, .25, .065, .06, .065), (.03, .31, .075, .07, .08),
            (.08, .38, .068, .063, .075), (.115, .44, .052, .05, .055), (.145, .488, .046, .046, .046), (.172, .492, .036, .042, .042), (.186, .492, .022, .028, .028)]],
    os=chaine(['bassin', 'dos', 'cou1', 'tete'], [3, 4, 5, 7, 9], None) + chaine(['queue1'], [3, 0], 'bassin'),
    yeux=[(.158, .392, .0095, .35)],
    coul=dict(dos=lin('#17161a'), flanc=lin('#17161a'), ventre=lin('#17161a'), patte_sombre=0), peau=toucan_peau, teinte=toucan_teinte,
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
                  (1.86, 1.325, .185, .155, .175, 2.2), (2.02, 1.27, .115, .09, .125, 2.3), (2.18, 1.235, .094, .064, .098, 2.4), (2.27, 1.222, .070, .046, .076, 2.4)]
    g = 1.3 if bebe else 1
    T = lambda x, z: ((x if x < 1.68 else 1.68 + (x - 1.68) * (.84 if bebe else 1)), 1.33 + (z - 1.33) * g + (.09 if bebe else 0))      # la tête, plus grosse et plus ronde chez le petit, le museau plus court
    if bebe: S['corps'] = [((T(x, z)[0] if i > 7 else x) * .86, T(x, z)[1] if i > 7 else z + (.05 if i == 7 else 0), w * (g if i > 7 else 1.1), h * (g if i > 7 else 1.06), b * (g if i > 7 else 1.06)) + tuple(e) for i, (x, z, w, h, b, *e) in enumerate(S['corps'])]
    S['corps'] = [(x * k, z * k, w * k, h * k, b * k) + tuple(e) for x, z, w, h, b, *e in S['corps']]
    X = lambda x, y, z: np.array([T(x, z)[0] * (.86 if bebe else 1) * k, y * g * k, T(x, z)[1] * k]); R = lambda a, b, c: np.array([a, b, c]) * g * k
    S['os'] = chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [3, 4, 5, 6, 8, 12], None) + chaine(['queue1'], [2, 0], 'bassin')
    q = X(1.925, 0, 1.385); S['yeux'] = [(q[0], q[2], .0275 * k * (1.45 if bebe else 1), .60, .75)]
    S['coul'] = dict(dos=blanc, flanc=blanc, ventre=creme, patte_sombre=0)
    S['peau'] = lambda c, u, cy, p: mel(c, ombre, .3 * doux((u - 9.6) / 1.2)) if u > 9.6 else c
    def volumes(P, C):
        P.deux(lambda F: boule_f(F, X(1.72, .125, 1.27), R(.14, .085, .125), blanc, TETE)); P.deux(lambda F: boule_f(F, X(2.16, .036, 1.20), R(.085, .05, .05), blanc, TETE)); boule_f(P.fondre(), X(2.1, 0, 1.145), R(.1, .06, .035), creme, TETE)
        P.deux(lambda F: boule_f(F, X(1.885, .075, 1.435), R(.05, .045, .026), blanc, TETE))
        e = .86 if bebe else 1; P.deux(lambda F: boule_f(F, (-.42 * k * e, .24 * k, 1.05 * k), (.38 * k, .2 * k, .4 * k), blanc, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.84 * k * e, .24 * k, 1.06 * k), (.3 * k, .18 * k, .38 * k), blanc, {'poitrine': 1.0}))
        P.deux(lambda F: boule_f(F, X(1.625, .15, 1.50), R(.034, .056, .068), blanc, TETE, rot=[[1, 0, 0], [0, .94, -.34], [0, .34, .94]]))      # de petites oreilles rondes, dans la fourrure
    S['volumes'] = volumes
    def extras(F, C, fine):
        paire(F, lambda: boule(F, X(1.650, .152, 1.500), R(.012, .030, .040), tuple(lin('#b8a999'))[:3] + (.45,), TETE, n=12, m=6, rot=[[1, 0, 0], [0, .94, -.34], [0, .34, .94]]))      # le creux de l'oreille, à peine plus sombre
        truffe(F, fine, X(0, 0, 1.246)[2], R(.030, .047, .033), nu(lin('#2b2523')), 14, 8, narines=nu(lin('#040303'))); a = lambda x, z: X(x, 0, z)[[0, 2]]
        paire(F, lambda: bouche(F, fine, [a(2.27, 1.178), a(2.235, 1.166), a(2.15, 1.162), a(2.06, 1.168)], .0050 * k * g, nu(lin('#2a2220')), n=15)); trait(F, fine, [X(2.29, 0, 1.232), X(2.29, 0, 1.205), X(2.28, 0, 1.178)], .0042 * k * g, nu(lin('#2a2220')), n=6)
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
    def m():      # sept poils par joue, en deux rangs, qui partent de côté et retombent
        c = nu(lin('#efeadf')); vibrisses(F, fine, [(.806, .4095, (.20, 1, .16), .074, .30), (.800, .4045, (.10, 1, .04), .088, .34), (.803, .3990, (.16, 1, -.08), .086, .36), (.796, .3945, (.02, 1, -.20), .076, .36),
                                                    (.792, .4085, (-.06, 1, .12), .078, .34), (.788, .4020, (-.12, 1, -.04), .084, .36), (.785, .3960, (-.16, 1, -.24), .066, .36)], .00062, c)
    paire(F, m); paire(F, lambda: bouche(F, fine, [(.823, .386), (.805, .379), (.775, .379), (.752, .387)], .0019, nu(lin('#23201f'))))
    def gr():
        for i in range(5): t = (i - 2) / 2; a = np.array([.462 + t * .036, .322 - t * .012, .017]); pointe(F, a, a + (.004, .02, -.012), .0035, nu(lin('#1c1816')), {'nageoire.G': 1.0}, n=4)
    paire(F, gr, True)

PHOQUE = dict(
    nom='phoque', cible=815, rayon=.05, finesse=210, serre=.7,
    corps=[(-.6, .105, .05, .03, .035), (-.5, .115, .075, .055, .065), (-.3, .165, .155, .12, .15), (-.05, .205, .215, .165, .195), (.2, .215, .22, .175, .205),
           (.42, .225, .19, .155, .2), (.56, .285, .135, .115, .15), (.64, .36, .105, .09, .11), (.71, .418, .09, .08, .085, 2.1), (.78, .405, .06, .045, .055, 2.2), (.815, .4, .035, .028, .034)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [3, 4, 5, 6, 7, 10], None) + chaine(['queue1'], [3, 0], 'bassin'),
    yeux=[(.765, .448, .0165, .62, .9)], phase=lambda v: (1.0, doux((v[2] - .13) / .1) * doux((v[0] + .52) / .1) * (1 - doux((v[0] - .55) / .1)) * (0 if abs(v[1]) > .24 else 1)),
    coul=dict(dos=lin('#545c64'), flanc=lin('#7e868c'), ventre=lin('#cdd2d0')), volumes=phoque_volumes, extras=phoque_extras,
    os_plus=[('nageoire.G', (.42, .15, .12), (.46, .32, .02), 'poitrine'), ('nageoire.D', (.42, -.15, .12), (.46, -.32, .02), 'poitrine')],
    pattes=[])


# ------------------------------------------------------------------ renards : le renard polaire (28 cm au garrot, tout rond de fourrure) et le fennec (20 cm, d'immenses oreilles)
def renard(nom, k, pal, oreil, queue, corps=1.0, museau=1.0, joue=1.0, peau=None, cible=1365, profil=None, patte=1.0, oeil=None):
    """k : l'échelle ; oreil : (longueur, demi-largeur) ; queue : épaisseur de la queue touffue ; corps : rondeur ; joue : la fourrure des joues."""
    S = dict(nom=nom, cible=cible, rayon=.035, finesse=220, serre=.7); q, m = queue, corps
    base = [(-.60, .17, .014, .014, .014), (-.55, .175, .046 * q, .046 * q, .046 * q), (-.44, .195, .068 * q, .068 * q, .068 * q), (-.32, .24, .056 * q, .056 * q, .056 * q), (-.22, .285, .036, .036, .036),
            (-.14, .3, .066 * m, .055 * m, .07 * m), (0, .31, .08 * m, .062 * m, .085 * m), (.16, .305, .078 * m, .06 * m, .082 * m), (.3, .31, .08 * m, .068 * m, .095 * m), (.38, .345, .06 * m, .06 * m, .068 * m),
            (.435, .39, .05 * m, .052 * m, .05 * m), (.49, .42, .056, .05, .048, 2.1), (.54, .415, .046, .036, .043, 2.2), (.54 + .045 * museau, .395, .026, .02, .03, 2.2),
            (.54 + .09 * museau, .385, .018, .014, .021), (.54 + .118 * museau, .381, .010, .008, .012)]
    S['corps'] = [(x * k, z * k, w * k, h * k, b * k) + tuple(e) for x, z, w, h, b, *e in base]
    S['os'] = chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 11, 15], None) + chaine(['queue1', 'queue2', 'queue3'], [5, 3, 2, 0], 'bassin')
    S['yeux'] = [(.553 * k, .431 * k) + oeil(k)]; S['coul'] = pal
    if peau: S['peau'] = peau
    X = lambda x, y, z: np.array([x, y, z]) * k
    def volumes(P, C):
        cl = pal['ventre']; P.deux(lambda F: boule_f(F, X(.482, .031 * joue, .398), X(.05, .028, .040) * joue, mel(pal['flanc'], cl, .6), TETE)); P.deux(lambda F: boule_f(F, X(.54 + .085 * museau, .009, .376), X(.024, .0125, .0125), cl, TETE)); boule_f(P.fondre(), X(.54 + .052 * museau, 0, .3605), X(.033, .0115, .0085), cl, TETE)      # la mâchoire du bas, un peu en retrait sous la lèvre du haut
        boule_f(P.fondre(), X(.3, 0, .27), X(.07, .06, .07) * m, cl, {'poitrine': 1.0})
    S['volumes'] = volumes; ho = .458
    def extras(F, C, fine):
        paire(F, lambda: pavillon(F, X(.482, .034, ho), (-.12, .42, 1), (1, .45, .1), oreil[0] * k, oreil[1] * k, profil, oreil[1] * .55 * k, pal['dos'], pal.get('oreille', lin('#f2ddc6')), {'oreille.G': 1.0}, bord=pal.get('bord', pal['ventre']), n=8, m=10, rond=1.6), True)
        truffe(F, fine, .3850 * k, X(.0085, .0105, .0085), nu(lin('#2b2523')), 11, 7, narines=nu(lin('#040303')))
        paire(F, lambda: bouche(F, fine, [X(.54 + .113 * museau, 0, .3715)[[0, 2]], X(.54 + .085 * museau, 0, .3665)[[0, 2]], X(.54 + .05 * museau, 0, .3665)[[0, 2]], X(.54 + .018 * museau, 0, .3705)[[0, 2]]], .0007 * k, nu(lin('#3a2c26')), enfonce=.15, n=13))      # la lèvre : un trait fin, qui s'arrête avant la fourrure des joues
    S['extras'] = extras
    S['os_plus'] = [(f'oreille.{s}', X(.482, sy * .034, ho - .008), X(.475, sy * .06, ho + oreil[0]), 'tete') for s, sy in (('G', 1), ('D', -1))]
    H = .3 * k; b = dict(bout=COUSSIN(.052 * k * patte, .04 * k * patte, .024 * k, None, 4, .006 * k))
    S['pattes'] = [membre_de('canide_ar', 'ar', 'bassin', -.05 * k, .05 * k, H, 1.05 * patte, **b), membre_de('canide_av', 'av', 'poitrine', .31 * k, .05 * k, H, 1.05 * patte, **b)]
    return S

RENARD = renard('renard', .95, dict(dos=lin('#fbf9f2'), flanc=lin('#fdfbf4'), ventre=lin('#fdfbf4'), patte_sombre=0, oreille=lin('#ece0d4'), bord=lin('#fdfbf4')),
                (.048, .030), 1.45, corps=1.22, museau=.60, joue=1.3, profil=lambda s: (1 - s ** 2.6) ** .6, patte=1.25, oeil=lambda k: (.0132 * k, .80, .55, .0315 * k))

# ================================================================== LE DÉSERT DU SAHARA (Afrique)
def fennec_peau(c, u, cy, p):
    if u < 1.3: return mel(lin('#2e2018'), c, doux((u - .7) / .6))      # le bout de la queue, sombre
    if u > 11.6: k = .68; return mel(c, lin('#a8764c'), .75 * doux((p[0] / k - .555) / .03) * doux((cy - .05) / .3) * (1 - doux((p[0] / k - .62) / .03)))      # le trait roux de l'œil au museau
    return c

FENNEC = renard('fennec', .68, dict(dos=lin('#dcb478'), flanc=lin('#ecd0a0'), ventre=lin('#fdf6e6'), patte_sombre=0, oreille=lin('#f0d0b8'), bord=lin('#fbf2de')),
                (.165, .052), 1.05, corps=1.02, museau=.74, joue=1.1, peau=fennec_peau, profil=lambda s: (.62 + .55 * math.sin(math.pi * min(1, s * 1.05)) - .12 * s) * (1 - s ** 4) ** .7 * (1 - .42 * (1 - min(1, s / .16)) ** 2), patte=1.05, oeil=lambda k: (.0138 * k, .82, .5, .0315 * k))


# ------------------------------------------------------------------ dromadaire : 1,9 m au garrot, une seule bosse (une réserve de graisse), deux larges doigts sur un coussin
def dromadaire_peau(c, u, cy, p):
    if u < 0.8: return lin('#5a3c22')
    return mel(c, lin('#a8845c'), .5 * doux((p[0] - 2.24) / .1)) if p[2] > 2 else c

def dromadaire_teinte(c, p):
    x, y, z = p; o = math.exp(-(((x - 2.045) / .055) ** 2 + ((z - 2.372) / .034) ** 2) ** 2) * (abs(y) > .03); return np.append(mel(tuple(c[:3]), lin('#6a4426'), .7 * o), c[3])      # le tour de l'œil, sombre

def dromadaire_volumes(P, C):
    f = DROMADAIRE['coul']['flanc']; cl = lin('#d8b888')
    P.deux(lambda F: boule_f(F, (2.345, .038, 2.178), (.070, .043, .058), cl, TETE)); boule_f(P.fondre(), (2.345, 0, 2.098), (.068, .052, .036), cl, TETE); P.deux(lambda F: boule_f(F, (1.95, .06, 2.29), (.1, .05, .085), f, TETE)); P.deux(lambda F: boule_f(F, (2.035, .072, 2.418), (.062, .030, .024), f, TETE)); boule_f(P.fondre(), (2.355, 0, 2.086), (.050, .044, .034), cl, TETE)      # l'arcade ; la lèvre du bas, qui pend
    P.deux(lambda F: boule_f(F, (-.62, .15, 1.62), (.27, .13, .32), f, {'bassin': 1.0})); P.deux(lambda F: boule_f(F, (.92, .15, 1.58), (.23, .12, .32), f, {'poitrine': 1.0})); boule_f(P.fondre(), (.84, 0, 1.24), (.12, .1, .08), lin('#a88a5c'), {'poitrine': 1.0})      # le coussin de la poitrine, sur lequel il se couche

def dromadaire_extras(F, C, fine):
    paire(F, lambda: pavillon(F, (1.83, .085, 2.425), (-.35, .5, .8), (1, .5, .1), .1, .034, lambda s: math.sin(math.pi * (.26 + .68 * s)) ** .7, .022, DROMADAIRE['coul']['dos'], lin('#8a6a4a'), TETE))
    paire(F, lambda: naseau(F, fine, 2.366, 2.212, .027, .0078, -48, nu(lin('#2a1a12')), lin('#c9a573'), (.55, 1, .30))); paire(F, lambda: bouche(F, fine, [(2.42, 2.136), (2.37, 2.124), (2.27, 2.130), (2.16, 2.176)], .0046, nu(lin('#3a2418')), n=16)); trait(F, fine, [(2.44, 0, 2.190), (2.44, 0, 2.165), (2.43, 0, 2.140)], .0034, nu(lin('#4a2e1c')), n=6)      # la lèvre du haut est fendue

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
    yeux=[(2.045, 2.375, .037, .60, .3)], teinte=dromadaire_teinte,
    coul=dict(dos=lin('#b08248'), flanc=lin('#c99c5e'), ventre=lin('#dfc090'), patte_sombre=.1), peau=dromadaire_peau, volumes=dromadaire_volumes, extras=dromadaire_extras,
    pattes=[
        membre('ar', 'bassin', [(-.66, .17, 1.72, .27, .15), (-.54, .18, 1.46, .22, .15), (-.44, .18, 1.16, .15, .12), (-.58, .18, .94, .095, .085), (-.76, .17, .72, .08, .07), (-.70, .17, .36, .048, .046), (-.64, .17, .1, .06, .06)], bout=pied_large(.21, .17, .085, None)),
        membre('av', 'poitrine', [(.92, .17, 1.66, .22, .14), (.88, .18, 1.42, .17, .13), (.83, .18, 1.14, .12, .1), (.87, .17, .9, .082, .078), (.91, .17, .68, .078, .072), (.92, .17, .36, .048, .046), (.95, .17, .1, .062, .062)], bout=pied_large(.23, .19, .09, None)),
    ])


# ------------------------------------------------------------------ vipère à cornes : 60 cm, la tête en triangle, deux petites cornes au-dessus des yeux
NB_ECAILLES = 32      # le tour du corps, en demi-écailles : le même nombre partout, elles rétrécissent donc avec la queue
def vipere_tisse(S, C):
    """La peau du serpent n'est pas fondue mais tissée : des anneaux réguliers, un quadrillage qui suit le corps (uv) où le jeu peint des écailles égales. Rend ce que rend fond()."""
    n = 16; K = C.K; us = np.r_[np.linspace(0, 1, 5)[:-1], np.linspace(1, 9, 31)[:-1], np.linspace(9, K - 1, 19)]; V, N, col, W, UV, A = [], [], [], [], [], []; noms = [o[0] for o in S['os']]; v_ = 0; avant = None
    def pt(u, a): p = C.surface(u, a); return p + vipere_relief(p, u, a)
    for i, u in enumerate(us):
        c = C.centre(u); w = C.val(u)[2]
        if avant is not None: v_ += np.linalg.norm(c - avant) / (max(w, .006) * TAU / NB_ECAILLES * 1.25)
        avant = c; po = C.poids(u); po = {k: x for k, x in po.items()}; L = []
        for k in range(n + 1):      # la couture est sous le ventre
            a = -90 + 360 * k / n; p = pt(u, a); d = .01; e1 = pt(min(u + d, K - 1), a) - pt(max(u - d, 0), a); e2 = pt(u, a + 3) - pt(u, a - 3); m = np.cross(e2, e1); m = -m if np.dot(m, p - c) < 0 else m
            L.append(len(V)); V.append(p); N.append(unit(m) if np.linalg.norm(m) > 1e-12 else unit(p - c)); col.append(vipere_couleur(p, u, math.sin(math.radians(a)))); W.append([po.get(q, 0) for q in noms]); UV.append((NB_ECAILLES * k / n, v_))
        A.append(L)
    T = []
    for i in range(len(A) - 1):
        for k in range(n): a, b, c, d = A[i][k], A[i][k + 1], A[i + 1][k + 1], A[i + 1][k]; T += [(a, b, c), (a, c, d)] if k < n // 2 else [(a, b, d), (b, c, d)]
    for L, s in ((A[0], -1), (A[-1], 1)):      # les deux bouts, fermés
        m = len(V); V.append(np.mean([V[k] for k in L[:-1]], 0)); N.append(np.array((float(s), 0, 0))); col.append(col[L[0]]); W.append(W[L[0]]); UV.append((NB_ECAILLES / 2, UV[L[0]][1])); T += [(L[k], L[k + 1], m) for k in range(n)]
    V, T, N = np.array(V), np.array(T), np.array(N); q = np.cross(V[T[:, 1]] - V[T[:, 0]], V[T[:, 2]] - V[T[:, 0]]); r = (q * N[T].mean(1)).sum(1) < 0; T[r] = T[r][:, ::-1]
    return dict(V=V, T=T, N=N, C=np.array(col), W=np.array(W, float), noms=noms, uv=np.array(UV)), (V, N, BVHTree.FromPolygons(V.tolist(), T.tolist()))

def vipere_relief(p, u, a):
    """L'arcade au-dessus de l'œil, les joues gonflées par les glandes à venin, le bout du museau relevé."""
    if u < 10.5: return np.zeros(3)
    x, y, z = p; s = 1 if y >= 0 else -1; g = lambda x0, y0, z0, r: math.exp(-((x - x0) ** 2 * .6 + (abs(y) - y0) ** 2 + (z - z0) ** 2) / r ** 2)
    return np.array((0, s * .0022 * g(.244, .021, .012, .010), 0)) + np.array((0, s * .0012, .0024)) * g(.268, .012, .0215, .0065) - np.array((0, s * .0010, 0)) * g(.268, .017, .0165, .005)

def vipere_couleur(p, u, cy):
    dos, flanc, ventre = lin('#d6ae74'), lin('#e6c690'), lin('#f6ead0'); t = (cy + 1) / 2; c = mel(ventre, flanc, doux(t / .4)) if t < .4 else mel(flanc, dos, doux((t - .4) / .4))
    if u > 10.6 and p[0] < .268: c = mel(c, lin('#8a6238'), .75 * math.exp(-((p[2] - .0165 + (.268 - p[0]) * .25) / .0022) ** 2))      # le trait sombre qui part de l'œil
    if p[0] > .287: c = mel(c, flanc, doux((p[0] - .287) / .006))
    return tuple(c) + (1.0,)

def vipere_extras(F, C, fine):
    def corne(): p, n = touche(fine, (.2675, .0118, 9), (0, 0, -1)); a = p - (0, 0, .0012); ts = [0, .2, .42, .64, .84, 1]; c1, c2 = lin('#dcb880'), lin('#b48a54'); tube(F, [a + np.array((-.0038 * t * t, .0026 * t, .0124 * t)) for t in ts], [.0021 * (1 - t) ** .75 + .00004 for t in ts], n=7, coul=lambda i, cy, p: nu(mel(c1, c2, ts[i])), poids=lambda i, p: TETE)      # une seule écaille dressée au-dessus de chaque œil
    paire(F, corne); paire(F, lambda: trait(F, fine, [(.2968, 0, .0062), (.291, .0075, .0060), (.276, .0145, .0068), (.258, .0195, .0058), (.250, .0205, .0052)], .0006, lin('#6a4a2a'), n=10))
    def narine(): p, n = sur_peau(fine, .2915, .0095); boule(F, p, (.0008, .0006, .0007), nu(lin('#3a2616')), TETE, n=5, m=3)
    paire(F, narine)

_V = [(-.3, .0022, .0022, .0022), (-.262, .0062, .0056, .0056), (-.215, .0108, .0098, .0094), (-.165, .0158, .0142, .0135), (-.105, .0205, .0180, .0170), (-.04, .0232, .0202, .0190), (.03, .0236, .0205, .0192), (.095, .0218, .0190, .0178), (.150, .0178, .0156, .0148), (.190, .0132, .0118, .0112),
      (.214, .0118, .0104, .0098), (.231, .0170, .0114, .0098), (.246, .0222, .0126, .0098), (.260, .0208, .0126, .0094), (.274, .0166, .0112, .0086), (.286, .0120, .0088, .0072), (.294, .0084, .0058, .0056), (.2975, .0048, .0032, .0036)]
_O = [round(x, 2) for x in np.linspace(0, 9.6, 19)]      # beaucoup d'os courts : le corps plie en rond, sans angle
VIPERE = dict(
    nom='vipere', cible=0,
    corps=[(x, max(b, .0068) if x > .28 else b, w, h, b, 2.15) for x, w, h, b in _V],
    os=chaine(['bassin'] + [f'c{i:02d}' for i in range(1, 18)] + ['cou1', 'tete'], _O + [10.6, 17], None),
    yeux=[(.2705, .0150, .0031, .62, .40)], phase=lambda v: (0, 0), tisse=vipere_tisse,
    coul=dict(dos=lin('#d9b47a'), flanc=lin('#e6c690'), ventre=lin('#f6e8c8')), extras=vipere_extras, pattes=[])


TOUS = [LION, ZEBRE, GIRAFE, elephant(), elephant(True), JAGUAR, CAPUCIN, CAIMAN, TOUCAN, ours(), ours(True), PHOQUE, RENARD, DROMADAIRE, FENNEC, VIPERE]

if __name__ == '__main__':
    choix = sys.argv[1:]
    for S in TOUS:
        if choix and S['nom'] not in choix: continue
        f = os.path.join(SORTIE, S['nom'] + '.glb'); tris, som = fabrique_fondu(S, f)
        print(f"{S['nom']:12s} {tris:6d} triangles {som:6d} sommets {os.path.getsize(f) // 1024:5d} Ko")
