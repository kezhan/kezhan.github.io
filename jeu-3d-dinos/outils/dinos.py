# Les six animaux du musée, décrits par leurs mesures (en mètres) puis fabriqués par dinolib.
#   python3 outils/dinos.py            -> ../modeles/*.glb
#   python3 outils/dinos.py trex       -> un seul
# Station du corps : (x, z, demi-largeur, demi-hauteur vers le haut, vers le bas[, carrure]) de la queue au museau.
# Les proportions suivent les squelettes montés ; les couleurs, elles, sont imaginées (personne ne les connaît).
import sys, os, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from dinolib import *

ICI = os.path.dirname(os.path.abspath(__file__))
SORTIE = os.path.join(ICI, '..', 'modeles')


def chaine(noms, idx, parent):
    L = []
    for n, (a, b) in zip(noms, zip(idx, idx[1:])):
        L.append((n, a, b, parent)); parent = n
    return L


# ------------------------------------------------------------------ tyrannosaure : 12 m, bipède, grosse tête, petits bras
TREX = dict(
    nom='trex', allure='bipede', pas=0.42, rebond=0.06, queue_bal=0.06,
    corps=[(-6.7, 3.0, .03, .03, .03), (-5.4, 3.05, .14, .15, .14), (-4.0, 3.15, .29, .32, .3), (-2.6, 3.25, .48, .5, .52),
           (-1.2, 3.35, .7, .66, .82), (0, 3.4, .88, .72, 1.12), (1.2, 3.45, .96, .7, 1.26), (2.3, 3.62, .84, .64, 1.1),
           (3.05, 3.98, .58, .54, .74), (3.6, 4.3, .5, .48, .6), (4.05, 4.5, .56, .5, .66, 2.6), (4.55, 4.5, .58, .47, .72, 3),
           (5.1, 4.42, .47, .37, .66, 3), (5.52, 4.36, .38, .29, .56, 3), (5.75, 4.3, .22, .16, .38, 2.5)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'tete'], [5, 6, 7, 8, 9, 10, 14], None)
       + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5'], [5, 4, 3, 2, 1, 0], 'bassin'),
    souffle=(5.4, 8.0, 'dos'), hanche=5,
    regions=dict(queue=(0.15, 4.55), bassin=(4.55, 5.5), dos=(5.5, 7.9), cou=(7.9, 9.9)),
    vertebres=dict(queue=17, bassin=3, dos=8, cou=6),
    colonne=[(0, 0), (3, .2), (5, .5), (7, .55), (8, .4), (10, .2)],
    omoplate=(1.0, .1),
    oeil=(10.75, 50, .085), narine=(13.5, 55, .05), bouche=(10.9, 13.9, -42, -8, .035),
    coul=dict(dos=lin('#55733a'), flanc=lin('#8c9c48'), ventre=lin('#ecdcaa'), raies=lin('#34482a'), raies_f=1.5, raies_u=(0.5, 9.5)),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='griffes', doigt=.85,
             pts=[(0.0, .56, 3.45, .9, .42), (.5, .72, 2.6, .68, .4), (.95, .76, 1.9, .46, .32), (.5, .74, 1.4, .32, .25),
                  (.1, .72, .95, .21, .19), (.3, .72, .5, .18, .18), (.45, .72, .22, .21, .21)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 6)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='main', doigt=.2, cotes=6,
             pts=[(2.55, .6, 2.9, .16, .14), (2.62, .72, 2.52, .11, .1), (2.82, .74, 2.26, .075, .075), (3.1, .74, 2.2, .065, .065)],
             os=[('haut', 0, 2), ('bas', 2, 3)]),
    ],
    crane=dict(u=(10, 14), trous=[(10.85, 50, (.13, .16)), (10.3, 36, (.14, .16)), (11.9, 36, (.2, .13)), (13.3, 52, (.09, .06))],
               dents=dict(u=(11.3, 13.85), n=9, long=.22, r=.05)),
)


# ------------------------------------------------------------------ tricératops : 8,5 m, trois cornes, une collerette
def tri_tete(F, C, vivant):
    pal = TRI['coul']
    w = C.poids(8.6) if vivant else None
    corne = lin('#f1e8d0') if vivant else OS
    base_c = mel(pal['dos'], corne, .4) if vivant else OS2
    # la collerette : un bouclier courbe derrière le crâne
    c0 = C.centre(8.25); t, up = C.repere(8.25)
    def pt(th, s, ep):
        r = 0.42 + s * (0.98 - 0.12 * abs(math.sin(th)) ** 2)
        q = c0 + (Y * math.sin(th) + up * math.cos(th)) * r - t * (0.15 + 0.62 * s ** 1.4) - t * ep
        return q + up * 0.12
    nt, ns = 13, 4
    g = {}
    for e in (0, 1):
        for i in range(nt):
            th = math.radians(-118 + 236 * i / (nt - 1))
            for j in range(ns):
                s = j / (ns - 1)
                if vivant:
                    c = mel(pal['flanc'], pal['dos'], .3 + .7 * s)
                    if j == 2 and i % 2 == 1: c = mel(c, pal['tache'], .8)
                    if e: c = mel(pal['flanc'], pal['ventre'], .3)
                else: c = mel(OS, OS2, .2 + .5 * e)
                g[e, i, j] = F.som(pt(th, s, 0.07 * e * (1 - 0.5 * s)), c, w)
    for i in range(nt - 1):
        for j in range(ns - 1):
            F.face([g[0, i, j], g[0, i + 1, j], g[0, i + 1, j + 1], g[0, i, j + 1]])
            F.face([g[1, i, j + 1], g[1, i + 1, j + 1], g[1, i + 1, j], g[1, i, j]])
        F.face([g[0, i, ns - 1], g[0, i + 1, ns - 1], g[1, i + 1, ns - 1], g[1, i, ns - 1]])
    for i in (0, nt - 1):
        for j in range(ns - 1):
            F.face([g[0, i, j], g[0, i, j + 1], g[1, i, j + 1], g[1, i, j]])
    for i in range(0, nt, 2):       # les petits os du bord
        th = math.radians(-118 + 236 * i / (nt - 1))
        boule(F, pt(th, 1.02, 0.03), .075, corne if vivant else OS, w, n=5, m=3)
    # deux longues cornes au-dessus des yeux, une petite sur le nez
    for sy in (1, -1):
        a = C.surface(9.15, 62 if sy > 0 else 118, .9)
        pointe(F, a, a + np.array([.95, sy * .18, .8]), .13, base_c, w, n=7, coul2=corne, courbe=(-.12, 0, .1))
    a = C.surface(10.55, 90, .85)
    pointe(F, a, a + np.array([.12, 0, .36]), .11, base_c, w, n=6, coul2=corne)
    if vivant:
        for sy in (1, -1):      # la pointe de la joue
            a = C.surface(8.9, -30 if sy > 0 else 210, .95)
            pointe(F, a, a + np.array([-.05, sy * .16, -.1]), .08, pal['flanc'], w, n=5, coul2=corne)

TRI = dict(
    nom='triceratops', allure='quadrupede', pas=0.3, rebond=0.03, queue_bal=0.05,
    corps=[(-3.4, 1.35, .03, .03, .03), (-2.6, 1.62, .14, .14, .13), (-1.6, 1.95, .33, .33, .31), (-.7, 2.15, .6, .55, .62),
           (0, 2.2, .86, .7, .96), (1.0, 2.15, 1.0, .72, 1.1), (2.0, 2.05, .95, .68, 1.04), (2.8, 1.98, .68, .55, .74),
           (3.3, 1.92, .55, .5, .56, 2.4), (3.8, 1.82, .5, .45, .5, 2.4), (4.4, 1.62, .36, .32, .4, 2.3), (4.85, 1.45, .2, .2, .3),
           (5.1, 1.26, .05, .07, .1)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [4, 5, 6, 7, 8, 12], None)
       + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [4, 3, 2, 1, 0], 'bassin'),
    souffle=(4.3, 7.0, 'dos'), hanche=4,
    regions=dict(queue=(0.15, 3.55), bassin=(3.55, 4.5), dos=(4.5, 6.6), cou=(6.6, 7.9)),
    vertebres=dict(queue=13, bassin=3, dos=8, cou=4),
    colonne=[(0, 0), (2, .25), (4, .55), (6, .55), (7, .4), (8, .2)],
    omoplate=(1.0, .1),
    oeil=(8.75, 38, .07), narine=(10.7, 40, .05), bouche=(9.1, 11.6, -55, -30, .03),
    coul=dict(dos=lin('#a85c36'), flanc=lin('#d6975a'), ventre=lin('#f3dfb4'), tache=lin('#f2c94c'), bec=lin('#5a4a3c'), bec_u=10.9),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='rond',
             pts=[(0, .55, 2.1, .62, .36), (.25, .72, 1.5, .5, .36), (.4, .8, 1.05, .36, .31), (.22, .8, .65, .29, .27),
                  (.05, .8, .32, .26, .26), (.08, .8, .16, .29, .29)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='rond',
             pts=[(2.25, .62, 1.75, .5, .32), (2.15, .8, 1.3, .38, .3), (2.08, .88, .95, .3, .28), (2.16, .88, .6, .26, .25),
                  (2.25, .88, .3, .24, .24), (2.27, .88, .15, .27, .27)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
    ],
    extras=tri_tete,
    crane=dict(u=(8, 12), trous=[(8.95, 40, .12), (10.75, 38, (.16, .11))], haut_machoire=.25,
               dents=dict(u=(8.9, 10.1), n=8, long=.06, r=.035, lisse=False), plus=lambda F, C: tri_tete(F, C, False)),
)


# ------------------------------------------------------------------ diplodocus : 26 m, long cou, queue en fouet
DIPLO = dict(
    nom='diplodocus', allure='quadrupede', pas=0.26, rebond=0.04, queue_bal=0.05, anneaux=56,
    corps=[(-14, 2.3, .02, .02, .02), (-11, 2.65, .06, .06, .06), (-8, 3.0, .14, .15, .14), (-5.5, 3.3, .28, .3, .28),
           (-3.2, 3.55, .5, .5, .5), (-1.4, 3.7, .8, .7, .85), (0, 3.7, 1.05, .8, 1.25), (1.6, 3.55, 1.15, .8, 1.4),
           (3.2, 3.35, 1.05, .7, 1.25), (4.3, 3.5, .6, .5, .6), (6.0, 3.9, .36, .36, .36), (8.0, 4.4, .28, .28, .27),
           (10.0, 4.8, .22, .22, .22), (10.9, 4.92, .2, .2, .2), (11.4, 4.88, .23, .2, .2, 2.4), (11.85, 4.78, .2, .12, .15, 2.6),
           (12.0, 4.74, .1, .06, .08)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'cou3', 'cou4', 'tete'], [6, 7, 8, 9, 10, 11, 12, 13, 16], None)
       + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5', 'queue6'], [6, 5, 4, 3, 2, 1, 0], 'bassin'),
    souffle=(6.3, 9.0, 'dos'), hanche=6,
    regions=dict(queue=(0.1, 5.5), bassin=(5.5, 6.5), dos=(6.5, 8.6), cou=(8.6, 12.9)),
    vertebres=dict(queue=26, bassin=3, dos=9, cou=13),
    colonne=[(0, 0), (4, .2), (6, .5), (8, .5), (9, .25), (13, .1)],
    epine_cou=0.9, omoplate=(1.5, .16),
    oeil=(14.0, 42, .05), narine=(13.9, 82, .03), bouche=(14.2, 15.9, -40, -20, .018),
    coul=dict(dos=lin('#527fa3'), flanc=lin('#84a9c1'), ventre=lin('#ebe6cc'), raies=lin('#3b5f80'), raies_f=1.0, raies_u=(0.5, 12.5)),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='rond',
             pts=[(0, .7, 3.3, .95, .5), (.2, .9, 2.4, .72, .52), (.3, .98, 1.8, .55, .47), (.15, .98, 1.1, .45, .42),
                  (0, .98, .45, .4, .4), (.02, .98, .22, .44, .44)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='rond',
             pts=[(3.25, .7, 2.9, .7, .46), (3.2, .86, 2.1, .52, .43), (3.12, .92, 1.55, .43, .4), (3.18, .92, .95, .38, .37),
                  (3.24, .92, .42, .35, .35), (3.26, .92, .22, .39, .39)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
    ],
    crane=dict(u=(13, 16), trous=[(14.0, 42, .075), (13.85, 80, (.07, .05)), (13.4, 30, (.05, .07))], machoire=(13.3, 15.85),
               dents=dict(u=(15.25, 15.95), n=6, long=.085, r=.014, avance=.6)),
)


# ------------------------------------------------------------------ stégosaure : 7 m, dix-sept plaques, quatre piques
def plaque(F, C, u, sy, b, h, vivant, w):
    pal = STEGO['coul']
    base = C.surface(u, 90 - sy * 14, .97); t, up = C.repere(u)
    n = unit(Y * math.cos(math.radians(14)) * 1.0 + up * 0)      # la plaque est debout, à peine penchée dehors
    hd = unit(up + Y * sy * .16)
    ep = b * .14
    forme = [(-.42, 0), (-.95, .4), (-.58, .8), (0, 1.1), (.58, .8), (.95, .4), (.42, 0)]      # en losange pointu, comme les vraies plaques
    idx = []
    for e in (-1, 1):
        r = []
        for k, (a, z) in enumerate(forme):
            mince = 1 if z < .2 else (.35 if z < .9 else .12)
            c = mel(pal['flanc'], pal['plaque'], doux(z * 1.6)) if vivant else mel(OS2, OS, z)
            if vivant and z > .9: c = mel(pal['plaque'], pal['plaque2'], .7)
            r.append(F.som(base - up * b * .12 + t * a * b + hd * z * h + n * e * ep * mince, c, w))
        idx.append(r)
    F.face(idx[0], False); F.face(list(reversed(idx[1])), False)
    for k in range(len(forme)):
        k2 = (k + 1) % len(forme)
        F.face([idx[0][k2], idx[0][k], idx[1][k], idx[1][k2]], False)

def stego_plaques(F, C, vivant=False):
    for i in range(17):
        f = i / 16
        u = 8.85 - 7.5 * f
        g = math.exp(-((u - 3.7) / 2.3) ** 2)
        h = .2 + .62 * g; b = .13 + .27 * g
        plaque(F, C, u, 1 if i % 2 else -1, b, h, vivant, C.poids(u) if vivant else None)

def stego_piques(F, C, vivant=False):
    pal = STEGO['coul']
    for u in (.95, .5):
        for sy in (1, -1):
            a = C.surface(u, 35 if sy > 0 else 145, .8)
            pointe(F, a, a + np.array([-.38, sy * .62, .34]), .06, mel(pal['flanc'], OS, .5) if vivant else OS2, C.poids(u) if vivant else None,
                   n=6, coul2=lin('#f3ead2') if vivant else OS)

STEGO = dict(
    nom='stegosaure', allure='quadrupede', pas=0.28, rebond=0.03, queue_bal=0.09,
    corps=[(-3.8, 1.62, .03, .03, .03), (-3.0, 1.72, .1, .1, .1), (-2.0, 1.86, .22, .24, .22), (-1.0, 2.0, .42, .42, .45),
           (0, 2.0, .7, .6, .85), (.8, 1.85, .8, .6, .95), (1.6, 1.55, .7, .5, .8), (2.2, 1.25, .42, .35, .42),
           (2.7, 1.05, .22, .2, .2), (2.95, 1.0, .17, .15, .14), (3.15, .96, .12, .1, .1), (3.26, .93, .05, .04, .05)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'tete'], [4, 5, 6, 7, 8, 9, 11], None)
       + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [4, 3, 2, 1, 0], 'bassin'),
    souffle=(4.3, 6.6, 'dos'), hanche=4,
    regions=dict(queue=(0.15, 3.55), bassin=(3.55, 4.5), dos=(4.5, 6.5), cou=(6.5, 8.9)),
    vertebres=dict(queue=14, bassin=3, dos=8, cou=6),
    colonne=[(0, 0), (2, .25), (4, .5), (6, .5), (7, .3), (9, .15)],
    omoplate=(.75, .075), epine_dos=0.7,
    oeil=(9.55, 40, .028), narine=(10.5, 55, .014), bouche=(9.6, 10.9, -40, -20, .01),
    coul=dict(dos=lin('#5f8a4c'), flanc=lin('#a2b765'), ventre=lin('#f0e4b2'), plaque=lin('#e2703a'), plaque2=lin('#f2c94c'),
              raies=lin('#3f6a3c'), raies_f=1.2, raies_u=(0.5, 8.5)),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='rond',
             pts=[(0, .45, 1.9, .55, .3), (.15, .62, 1.35, .42, .3), (.25, .7, .95, .3, .26), (.12, .7, .6, .24, .22),
                  (0, .7, .27, .21, .21), (.02, .7, .13, .24, .24)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='rond',
             pts=[(1.72, .45, 1.25, .36, .24), (1.66, .62, .9, .28, .22), (1.6, .7, .66, .22, .2), (1.66, .7, .42, .19, .18),
                  (1.72, .7, .22, .18, .18), (1.74, .7, .11, .2, .2)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
    ],
    extras=lambda F, C, v: (stego_plaques(F, C, True), stego_piques(F, C, True)),
    pieces_plus=dict(plaques=stego_plaques, queue=stego_piques),
    crane=dict(u=(9, 11), trous=[(9.6, 40, .034), (10.45, 55, .02)], dents=dict(u=(9.55, 10.35), n=7, long=.022, r=.009, lisse=False)),
)


# ------------------------------------------------------------------ platéosaure : 7 m, un dinosaure du Trias (sans squelette monté)
PLATEO = dict(
    nom='plateosaure', allure='bipede', pas=0.36, rebond=0.04, queue_bal=0.07,
    corps=[(-3.6, 1.5, .02, .02, .02), (-2.6, 1.6, .1, .11, .1), (-1.5, 1.72, .22, .25, .24), (-.6, 1.82, .36, .38, .42),
           (0, 1.85, .45, .42, .6), (.7, 1.95, .5, .42, .65), (1.4, 2.15, .42, .36, .5), (1.9, 2.45, .24, .22, .26),
           (2.4, 2.85, .15, .15, .15), (2.8, 3.15, .12, .12, .12), (3.0, 3.26, .125, .12, .11), (3.22, 3.24, .11, .09, .1, 2.4),
           (3.44, 3.19, .05, .04, .06)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'cou3', 'tete'], [4, 5, 6, 7, 8, 9, 10, 12], None)
       + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [4, 3, 2, 1, 0], 'bassin'),
    souffle=(4.3, 6.6, 'dos'), hanche=4,
    oeil=(10.5, 42, .026), narine=(11.6, 50, .012), bouche=(10.6, 11.9, -40, -15, .009),
    coul=dict(dos=lin('#a8823a'), flanc=lin('#d2b162'), ventre=lin('#f3e8c4'), raies=lin('#76562a'), raies_f=1.6, raies_u=(0.5, 9.5)),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='griffes', doigt=.36,
             pts=[(0, .3, 1.8, .46, .22), (.3, .4, 1.35, .34, .2), (.5, .42, 1.0, .22, .17), (.3, .42, .75, .16, .14),
                  (.1, .42, .5, .11, .1), (.2, .42, .28, .09, .09), (.28, .42, .12, .1, .1)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 6)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='main', doigt=.16, doigts=(-1, 0, 1), cotes=6,
             pts=[(1.4, .32, 1.9, .16, .12), (1.48, .42, 1.6, .1, .09), (1.55, .44, 1.4, .075, .07), (1.85, .44, 1.26, .06, .06)],
             os=[('haut', 0, 2), ('bas', 2, 3)]),
    ],
)


# ------------------------------------------------------------------ ptéranodon : 6 m d'envergure, un reptile volant (pas un dinosaure)
AILE = [(.2, .14, .06), (.02, .58, .1), (.36, 1.15, .13), (-.12, 3.0, .06)]      # épaule, coude, poignet, bout du grand doigt

def aile_ligne(s):
    """Le bord avant de l'aile, s de 0 (épaule) à 1 (bout du doigt), et le paramètre d'os correspondant."""
    A = np.array(AILE)
    L = [0] + list(np.cumsum([np.linalg.norm(A[i + 1] - A[i]) for i in range(3)]))
    d = s * L[-1]
    for i in range(3):
        if d <= L[i + 1] + 1e-9:
            f = (d - L[i]) / (L[i + 1] - L[i])
            return A[i] + (A[i + 1] - A[i]) * f, i + f
    return A[3], 3.0

def aile_chair(F, C, pat):
    pal = PTERO['coul']
    os = [('haut_av.G', 0, 1), ('bas_av.G', 1, 2), ('pied_av.G', 2, 3)]
    n = 13
    S = [i / (n - 1) for i in range(n)]
    pts = [aile_ligne(s) for s in S]
    tube(F, [p for p, u in pts], [.05 * (1 - .8 * s) + .006 for s in S], cote=(1, 0, 0), n=6,
         coul=lambda i, cy, p: mel(pal['dos'], pal['flanc'], .3), poids=lambda i, p: poids_chaine(os, pts[i][1]))
    cheville = np.array([-.92, .2, -.02])
    rangs = []
    for i, s in enumerate(S):
        p, u = pts[i]
        corde = 1.12 * (1 - s) ** 1.05 * (1 - .28 * math.sin(math.pi * s)) + .02
        fin = p + np.array([-corde, 0, -.03])
        if s < .2: fin = fin + (cheville - fin) * (1 - s / .2) ** 1.5
        w = poids_chaine(os, u)
        w2 = {k: v * .8 for k, v in w.items()}; w2['bassin'] = .2
        r = []
        for j in range(3):
            q = p + (fin - p) * (j / 2) + np.array([0, 0, -.015 if j == 0 else 0])
            c = mel(pal['aile'], pal['aile2'], j / 2)
            r.append(F.som(q, c, w if j == 0 else w2))
        rangs.append(r)
    for i in range(n - 1):
        for j in range(2):
            F.face([rangs[i][j], rangs[i + 1][j], rangs[i + 1][j + 1], rangs[i][j + 1]])
    for k in (-1, 0, 1):        # trois petits doigts à griffes, au poignet
        a = np.array(AILE[2])
        pointe(F, a, a + np.array([.14, k * .05, -.03]), .018, pal['dos'], {'bas_av.G': 1.0}, n=4, coul2=lin('#3a3230'))

def aile_os(F, C, pat):
    A = np.array(AILE)
    X = (1, 0, 0)
    os_long(F, A[0], A[1], .035, cote=X)
    os_long(F, A[1] + np.array([.02, 0, 0]), A[2] + np.array([.02, 0, 0]), .024, cote=X)
    os_long(F, A[1] - np.array([.03, 0, 0]), A[2] - np.array([.03, 0, 0]), .016, cote=X)
    for i in range(4):
        a = A[2] + (A[3] - A[2]) * (i / 4 + .012); b = A[2] + (A[3] - A[2]) * ((i + 1) / 4 - .012)
        os_long(F, a, b, .022 * (1 - .18 * i), cote=X, tetes=(1.3, 1.3), n=5)
    for k in (-1, 0, 1):
        pointe(F, A[2], A[2] + np.array([.15, k * .05, -.03]), .014, OS, n=4, coul2=OS2)
    b = A[0] + np.array([-.3, -.06, .05])
    tube(F, [A[0], b], [.02, .015], [.05, .04], n=5, coul=lambda i, cy, p: OS2)

def crete(F, C, vivant):
    pal = PTERO['coul']
    w = C.poids(6.5) if vivant else None
    a = C.surface(6.5, 90, .7); t, up = C.repere(6.5)
    pts = [a + t * .1, a - t * .1 + up * .1, a - t * .38 + up * .24, a - t * .7 + up * .36, a - t * .92 + up * .42]
    c1 = pal['crete'] if vivant else OS
    tube(F, pts, [.022, .02, .016, .012, .004], [.12, .11, .085, .05, .01], cote=Y, n=6,
         coul=lambda i, cy, p: mel(pal['dos'] if vivant else OS2, c1, min(1, i / 1.5)), poids=(lambda i, p: w) if vivant else None)

def pose_vol(spec, A=0.4, k2=.6, k3=.55, corps=.1):
    def pose(ph):
        P = {}
        for c, sg in (('G', 1), ('D', -1)):
            P[f'haut_av.{c}'] = dict(r=(sg * (A * math.sin(ph) + A * .15), 0, 0))
            P[f'bas_av.{c}'] = dict(r=(sg * A * k2 * math.sin(ph - .8), 0, 0))
            P[f'pied_av.{c}'] = dict(r=(sg * A * k3 * math.sin(ph - 1.5), 0, 0))
            P[f'haut_ar.{c}'] = dict(r=(0, .08 * math.sin(ph + 1), 0))
        P['bassin'] = dict(d=(0, 0, -corps * math.sin(ph)), r=(0, .04 * math.cos(ph), 0))
        P['cou1'] = dict(r=(0, -.04 * math.cos(ph), 0))
        P['tete'] = dict(r=(0, .04 * math.cos(ph - .5), 0))
        return P
    return pose

PTERO = dict(
    nom='pteranodon', allure='vol', cotes=12, anneaux=34, duree=24,
    corps=[(-.72, 0, .008, .008, .008), (-.55, 0, .05, .05, .05), (-.3, 0, .13, .12, .13), (.05, .02, .17, .15, .18),
           (.3, .06, .13, .12, .13), (.55, .17, .07, .07, .07), (.76, .25, .08, .09, .08), (.92, .25, .085, .09, .08),
           (1.22, .21, .05, .05, .05), (1.6, .15, .026, .026, .022), (1.92, .1, .005, .005, .005)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [2, 3, 4, 5, 6, 10], None) + chaine(['queue1'], [2, 0], 'bassin'),
    hanche=2,
    regions=dict(queue=(0.1, 1.6), bassin=(1.6, 2.5), dos=(2.5, 4.2), cou=(4.2, 5.9)),
    vertebres=dict(queue=5, bassin=2, dos=6, cou=6),
    colonne=[(0, 0), (2, .35), (4, .35), (5, .1), (6, 0)],
    cotes_os=dict(a_fin=(-70, -40)), chevron=0,
    oeil=(6.75, 35, .022), bouche=(7.0, 9.8, -35, -5, .006),
    coul=dict(dos=lin('#6d5388'), flanc=lin('#a48ab0'), ventre=lin('#f2e6da'), bec=lin('#f0bd4f'), bec_u=7.2,
              crete=lin('#e4483a'), aile=lin('#b79cc0'), aile2=lin('#e6c9a8')),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='main', doigt=.12, doigts=(-1, 0, 1), cotes=6, r_os=.014,
             pts=[(-.3, .09, -.04, .07, .06), (-.55, .18, -.07, .04, .04), (-.92, .2, -.03, .025, .025), (-.98, .2, -.03, .02, .02)],
             os=[('haut', 0, 1), ('bas', 1, 2)]),
        dict(nom='av', parent='poitrine', pied='aile', chair_fait=aile_chair, os_fait=aile_os,
             pts=[a + (.03, .03) for a in AILE], os=[('haut', 0, 1), ('bas', 1, 2), ('pied', 2, 3)]),
    ],
    extras=lambda F, C, v: crete(F, C, True),
    pose_marche=lambda spec: pose_vol(spec), pose_repos=lambda spec: pose_vol(spec, A=.09, corps=.03),
    crane=dict(u=(6, 10), trous=[(6.7, 38, .034), (7.4, 38, (.08, .035))], machoire=(6.4, 9.6), ouvert=.05,
               plus=lambda F, C: crete(F, C, False)),
)

TOUS = dict(trex=TREX, triceratops=TRI, diplodocus=DIPLO, stegosaure=STEGO, pteranodon=PTERO, plateosaure=PLATEO)

if __name__ == '__main__':
    os.makedirs(SORTIE, exist_ok=True)
    for nom in (sys.argv[1:] or TOUS):
        spec = TOUS[nom]
        f = os.path.join(SORTIE, nom + '.glb')
        st = fabrique(spec, f, avec_squelette='crane' in spec)
        x = [s[0] for s in spec['corps']]
        print(f"{nom}: {os.path.getsize(f) // 1024} Ko, longueur {max(x) - min(x):.1f} m, triangles {st}")
