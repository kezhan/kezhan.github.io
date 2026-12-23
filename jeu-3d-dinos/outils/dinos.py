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
def motif_trex(T):
    T.raies(.82, (.36, .5, .38), u=(.6, 10.4), bas=-.25, long=.9, large=.5)
    T.bande_dos((.62, .74, .6), .2)
    T.anneaux_pattes((.5, .62, .46), n=3.2)
    T.ecailles(6); T.ecailles(6, zone='patte'); T.grain()

TREX = dict(
    nom='trex', allure='bipede', pas=0.42, rebond=0.06, queue_bal=0.06, anneaux=50, motif=motif_trex,
    corps=[(-6.7, 3.0, .03, .03, .03), (-5.4, 3.05, .14, .15, .14), (-4.0, 3.15, .29, .32, .3), (-2.6, 3.25, .48, .5, .52),
           (-1.2, 3.35, .7, .66, .82), (0, 3.4, .88, .72, 1.12), (1.2, 3.45, .96, .7, 1.26), (2.3, 3.62, .84, .64, 1.1),
           (3.05, 3.98, .62, .57, .8), (3.6, 4.3, .55, .5, .66), (4.05, 4.5, .6, .5, .68, 2.6), (4.55, 4.5, .6, .46, .74, 3),
           (5.1, 4.42, .48, .36, .67, 3), (5.52, 4.36, .4, .29, .57, 3), (5.75, 4.3, .24, .17, .4, 2.5)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'tete'], [5, 6, 7, 8, 9, 10, 14], None)
       + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5'], [5, 4, 3, 2, 1, 0], 'bassin'),
    souffle=(5.4, 8.0, 'dos'), hanche=5,
    regions=dict(queue=(0.15, 4.55), bassin=(4.55, 5.5), dos=(5.5, 7.9), cou=(7.9, 9.9)),
    vertebres=dict(queue=17, bassin=3, dos=8, cou=6),
    colonne=[(0, 0), (3, .2), (5, .5), (7, .55), (8, .4), (10, .2)],
    omoplate=(1.0, .1),
    # la cuisse et l'épaule gonflent le flanc, les arcades et les muscles de la mâchoire sculptent la tête
    bosses=[(5.05, 2, .7, 48, .17), (7.05, -22, .45, 30, .07), (10.85, 66, .3, 15, .085), (10.35, -8, .45, 34, .06), (12.6, 90, 1.0, 24, .03),
            (13.6, 30, .5, 30, .03)],
    oeil=(10.8, 43, .08), narine=(13.75, 50, .042), bouche=(10.75, 14.0, -40, -10, .03), sourire=7, arcade=0,
    dents_chair=dict(u=(11.5, 13.85), n=10, long=.17, r=.04),
    coul=dict(dos=lin('#4c7a35'), flanc=lin('#8db049'), ventre=lin('#f3e5b4'), raies=lin('#2b4a25'), raies_f=.82, raies_u=(0.6, 10.3),
              echine=lin('#3c6630'), patte=lin('#5d7a36'), iris=lin('#f5b21f'), raies_force=.85),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='griffes', doigt=1.0,
             pts=[(0.0, .52, 3.4, .92, .44), (.5, .7, 2.6, .7, .42), (.95, .76, 1.9, .47, .33), (.5, .74, 1.4, .33, .26),
                  (.1, .72, .95, .24, .21), (.3, .72, .5, .21, .2), (.45, .72, .28, .25, .25)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 6)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='main', doigt=.2, cotes=8,
             pts=[(2.55, .6, 2.9, .17, .15), (2.62, .72, 2.52, .12, .11), (2.82, .74, 2.26, .08, .08), (3.1, .74, 2.2, .065, .065)],
             os=[('haut', 0, 2), ('bas', 2, 3)]),
    ],
    crane=dict(u=(10, 14), trous=[(10.85, 50, (.13, .16)), (10.3, 36, (.14, .16)), (11.9, 36, (.2, .13)), (13.3, 52, (.09, .06))],
               dents=dict(u=(11.3, 13.85), n=9, long=.22, r=.05)),
)


# ------------------------------------------------------------------ tricératops : 8,5 m, trois cornes, une collerette
def tri_tete(F, C, vivant):
    pal = TRI['coul']
    w = C.poids(8.6) if vivant else None
    corne = lin('#f4ecd6') if vivant else OS
    base_c = mel(pal['dos'], corne, .35) if vivant else OS2
    # la collerette : un bouclier courbe derrière le crâne, bordé de petits os
    c0 = C.centre(8.25); t, up = C.repere(8.25)
    def pt(th, s, ep):
        r = 0.42 + s * (0.98 - 0.12 * abs(math.sin(th)) ** 2)
        q = c0 + (Y * math.sin(th) + up * math.cos(th)) * r - t * (0.15 + 0.62 * s ** 1.4) - t * ep
        return q + up * 0.12
    nt, ns = (21, 6) if vivant else (13, 4)
    A0 = 118
    g = {}
    for e in (0, 1):
        for i in range(nt):
            th = math.radians(-A0 + 2 * A0 * i / (nt - 1))
            for j in range(ns):
                s = j / (ns - 1)
                if vivant:
                    c = mel(pal['flanc'], pal['dos'], .2 + .8 * doux(s * 1.3))
                    lobe = .5 + .5 * math.cos(abs(math.sin(th)) * 7.2)                 # deux grandes taches en forme d'œil, de chaque côté
                    oeil = math.exp(-((abs(math.degrees(th)) - 48) / 24) ** 2 - ((s - .52) / .26) ** 2)
                    c = mel(c, pal['tache'], doux(oeil * 1.5) * .95)
                    c = mel(c, pal['tache2'], doux((oeil - .72) * 5) * .9)
                    c = mel(c, pal['dos'], .35 * doux((s - .86) / .14))
                    if e: c = mel(pal['flanc'], pal['ventre'], .25)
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
    for i in range(13):       # les petits os du bord
        th = math.radians(-A0 + 2 * A0 * i / 12)
        boule(F, pt(th, 1.02, 0.03), (.085, .085, .1), corne if vivant else OS, w, n=6, m=4)
    # deux longues cornes au-dessus des yeux, une petite sur le nez
    for sy in (1, -1):
        a = C.surface(9.15, 62 if sy > 0 else 118, .88)
        pointe(F, a, a + np.array([1.0, sy * .2, .82]), .15, base_c, w, n=8, coul2=corne, courbe=(-.14, 0, .1), ts=(0, .2, .45, .75, 1.0))
    a = C.surface(10.55, 90, .85)
    pointe(F, a, a + np.array([.14, 0, .4]), .13, base_c, w, n=7, coul2=corne)
    if vivant:
        for sy in (1, -1):      # la pointe de la joue
            a = C.surface(8.9, -30 if sy > 0 else 210, .95)
            pointe(F, a, a + np.array([-.05, sy * .18, -.12]), .09, pal['flanc'], w, n=6, coul2=corne)

def motif_tri(T):
    T.taches((.62, .5, .46), grain=(26, 10), seuil=.5, bord=.1, bas=-.3, u=(.3, 8.2), force=.9)
    T.bande_dos((.7, .6, .55), .3)
    T.anneaux_pattes((.66, .55, .5), n=2.6, de=.3, force=.6)
    peau_fine(T, 8, .2)

TRI = dict(
    nom='triceratops', allure='quadrupede', pas=0.3, rebond=0.03, queue_bal=0.05, motif=motif_tri,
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
    bosses=[(4.05, -8, .6, 44, .12), (6.25, -18, .5, 40, .1), (8.9, 55, .3, 16, .05), (9.3, -5, .45, 30, .05)],
    oeil=(8.82, 36, .07), narine=(10.85, 38, .04), bouche=(9.1, 11.7, -55, -32, .024), sourire=9, arcade=0,
    coul=dict(dos=lin('#a4532f'), flanc=lin('#dd9a58'), ventre=lin('#f6e3b8'), tache=lin('#f4c541'), tache2=lin('#7a3324'),
              bec=lin('#6b5a48'), bec_u=11.0, bec_l=.45, echine=lin('#8a4428'), patte=lin('#a86a45'), iris=lin('#f2a81d')),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='rond', ongles=3,
             pts=[(0, .55, 2.1, .64, .38), (.25, .72, 1.5, .52, .37), (.4, .8, 1.05, .37, .32), (.22, .8, .65, .29, .27),
                  (.05, .8, .32, .26, .26), (.08, .8, .16, .29, .29)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='rond', ongles=3,
             pts=[(2.25, .62, 1.75, .5, .34), (2.15, .8, 1.3, .39, .31), (2.08, .88, .95, .3, .28), (2.16, .88, .6, .26, .25),
                  (2.25, .88, .3, .24, .24), (2.27, .88, .15, .27, .27)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
    ],
    extras=tri_tete,
    crane=dict(u=(8, 12), trous=[(8.95, 40, .12), (10.75, 38, (.16, .11))], haut_machoire=.25,
               dents=dict(u=(8.9, 10.1), n=8, long=.06, r=.035, lisse=False), plus=lambda F, C: tri_tete(F, C, False)),
)


# ------------------------------------------------------------------ diplodocus : 26 m, long cou, queue en fouet
def diplo_epines(F, C, vivant=True):
    """Une rangée de petites épines de corne le long du dos, comme sur les empreintes de peau retrouvées."""
    pal = DIPLO['coul']
    for i in range(34):
        u = 1.6 + (12.6 - 1.6) * i / 33
        v = C.val(u); t, up = C.repere(u)
        h = .1 + .2 * math.exp(-((u - 6.5) / 3.2) ** 2)
        a = C.surface(u, 90, .96)
        pointe(F, a - t * h * .5, a + up * h - t * h * .9, h * .42, pal['dos'], C.poids(u), n=4, coul2=pal['epine'], cote=Y, aplat=.4, ts=(0, .5, 1.0), bouts=(False, True))

def motif_diplo(T):
    T.taches((.6, .68, .76), grain=(30, 8), seuil=.5, bord=.1, bas=-.15, u=(1.5, 13), force=.85)
    T.raies(1.1, (.55, .64, .74), u=(.2, 4.6), bas=-.6, long=.6, large=.55, penche=0, ondule=.1)
    T.bande_dos((.72, .78, .84), .3)
    T.anneaux_pattes((.7, .76, .82), n=2.4, de=.35, force=.5)
    peau_fine(T, 6, .17)

DIPLO = dict(
    nom='diplodocus', allure='quadrupede', pas=0.26, rebond=0.04, queue_bal=0.05, anneaux=62, motif=motif_diplo, taille_motif=1.6,
    corps=[(-14, 2.3, .02, .02, .02), (-11, 2.65, .06, .06, .06), (-8, 3.0, .14, .15, .14), (-5.5, 3.3, .28, .3, .28),
           (-3.2, 3.55, .5, .5, .5), (-1.4, 3.7, .8, .7, .85), (0, 3.7, 1.05, .8, 1.25), (1.6, 3.55, 1.15, .8, 1.4),
           (3.2, 3.35, 1.05, .7, 1.25), (4.3, 3.5, .62, .52, .64), (6.0, 3.9, .38, .37, .4), (8.0, 4.4, .29, .29, .3),
           (10.0, 4.8, .23, .23, .24), (10.9, 4.92, .21, .2, .21), (11.4, 4.88, .24, .21, .2, 2.4), (11.85, 4.78, .21, .13, .15, 2.6),
           (12.0, 4.74, .11, .07, .08)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'cou3', 'cou4', 'tete'], [6, 7, 8, 9, 10, 11, 12, 13, 16], None)
       + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5', 'queue6'], [6, 5, 4, 3, 2, 1, 0], 'bassin'),
    souffle=(6.3, 9.0, 'dos'), hanche=6,
    regions=dict(queue=(0.1, 5.5), bassin=(5.5, 6.5), dos=(6.5, 8.6), cou=(8.6, 12.9)),
    vertebres=dict(queue=26, bassin=3, dos=9, cou=13),
    colonne=[(0, 0), (4, .2), (6, .5), (8, .5), (9, .25), (13, .1)],
    epine_cou=0.9, omoplate=(1.5, .16),
    bosses=[(6.0, -12, .5, 40, .17), (8.05, -22, .42, 36, .13), (14.0, 60, .35, 18, .02)],
    oeil=(14.05, 40, .05), narine=(15.0, 62, .026), bouche=(14.2, 15.95, -42, -22, .016), sourire=9, arcade=0, oeil_k=1.6,
    coul=dict(dos=lin('#4d7da6'), flanc=lin('#86afc8'), ventre=lin('#f0ead0'), echine=lin('#3f6990'), patte=lin('#5f88a8'),
              epine=lin('#2f5578'), iris=lin('#f2a81d'), bout=lin('#3f6990'), bout_u=2.2, bout_l=2.0, bout_force=.5),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='rond', ongles=3,
             pts=[(0, .7, 3.3, .97, .52), (.2, .9, 2.4, .74, .53), (.3, .98, 1.8, .56, .48), (.15, .98, 1.1, .45, .42),
                  (0, .98, .45, .4, .4), (.02, .98, .22, .44, .44)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='rond', ongles=1,
             pts=[(3.25, .7, 2.9, .72, .48), (3.2, .86, 2.1, .53, .44), (3.12, .92, 1.55, .43, .4), (3.18, .92, .95, .38, .37),
                  (3.24, .92, .42, .35, .35), (3.26, .92, .22, .39, .39)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
    ],
    extras=lambda F, C, v: diplo_epines(F, C),
    crane=dict(u=(13, 16), trous=[(14.0, 42, .075), (13.85, 80, (.07, .05)), (13.4, 30, (.05, .07))], machoire=(13.3, 15.85),
               dents=dict(u=(15.25, 15.95), n=6, long=.085, r=.014, avance=.6)),
)


# ------------------------------------------------------------------ stégosaure : 7 m, dix-sept plaques, quatre piques
PLAQUE = [(-.4, 0), (-.78, .22), (-.92, .52), (-.6, .84), (0, 1.1), (.6, .84), (.92, .52), (.78, .22), (.4, 0)]      # en losange pointu, comme les vraies plaques

def plaque(F, C, u, sy, b, h, vivant, w):
    pal = STEGO['coul']
    base = C.surface(u, 90 - sy * 14, .97); t, up = C.repere(u)
    n = unit(Y * math.cos(math.radians(14)) * 1.0 + up * 0)      # la plaque est debout, à peine penchée dehors
    hd = unit(up + Y * sy * .16)
    ep = b * .15
    def pt(a, z, e, k): return base - up * b * .12 + t * a * b * k + hd * (.5 + (z - .5) * k) * h + n * e * ep
    def coul(z, k):
        if not vivant: return mel(OS2, OS, z)
        c = mel(pal['plaque0'], pal['plaque'], doux(z * 2.2))
        c = mel(c, pal['plaque2'], doux((1 - k) * 1.6) * .75 * doux(z * 3))          # le cœur de la plaque est plus clair
        return mel(c, pal['plaque3'], .5 * doux((z - .8) / .3) * (k > .9))
    for e in (-1, 1):
        cen = F.som(pt(0, .5, e * .9, 0), coul(.5, 0), w)
        dedans = [F.som(pt(a, z, e * .8, .55), coul(.5 + (z - .5) * .55, .55), w) for a, z in PLAQUE]
        bord = [F.som(pt(a, z, e * (.3 if z > .15 else .9), 1), coul(z, 1), w) for a, z in PLAQUE]
        m = len(PLAQUE)
        for k in range(m - 1):
            f1 = [cen, dedans[k], dedans[k + 1]]; f2 = [dedans[k], bord[k], bord[k + 1], dedans[k + 1]]
            if e > 0: f1.reverse(); f2.reverse()
            F.face(f1); F.face(f2)
        if e < 0: bord0 = bord
        else:
            for k in range(m - 1):
                F.face([bord0[k + 1], bord0[k], bord[k], bord[k + 1]])

def stego_plaques(F, C, vivant=False):
    for i in range(17):
        f = i / 16
        u = 8.85 - 7.5 * f
        g = math.exp(-((u - 3.7) / 2.3) ** 2)
        h = .2 + .66 * g; b = .13 + .27 * g
        plaque(F, C, u, 1 if i % 2 else -1, b, h, vivant, C.poids(u) if vivant else None)

def stego_piques(F, C, vivant=False):
    pal = STEGO['coul']
    for u in (.95, .5):
        for sy in (1, -1):
            a = C.surface(u, 35 if sy > 0 else 145, .8)
            pointe(F, a, a + np.array([-.4, sy * .68, .32]), .065, mel(pal['flanc'], OS, .5) if vivant else OS2, C.poids(u) if vivant else None,
                   n=7, coul2=lin('#f5edd6') if vivant else OS)

def motif_stego(T):
    T.taches((.5, .64, .48), grain=(34, 14), seuil=.54, bord=.07, bas=-.25, u=(.4, 9), force=.9)
    T.raies(1.3, (.52, .64, .5), u=(.2, 3.6), bas=-.5, long=.6, large=.5, penche=0, ondule=.1)
    T.bande_dos((.66, .76, .62), .25)
    T.anneaux_pattes((.6, .72, .55), n=2.6, de=.3, force=.6)
    peau_fine(T, 7, .19)

STEGO = dict(
    nom='stegosaure', allure='quadrupede', pas=0.28, rebond=0.03, queue_bal=0.09, motif=motif_stego,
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
    bosses=[(4.0, -10, .55, 44, .1), (6.05, -25, .4, 36, .07)],
    oeil=(9.55, 40, .028), narine=(10.5, 55, .012), bouche=(9.6, 10.9, -40, -22, .008), sourire=9, arcade=0, oeil_k=1.7,
    coul=dict(dos=lin('#5b8c48'), flanc=lin('#a5bf62'), ventre=lin('#f3e8b6'), plaque0=lin('#8c8a45'), plaque=lin('#e8632d'), plaque2=lin('#f7c443'),
              plaque3=lin('#b23a22'), echine=lin('#4a7840'), patte=lin('#6f9450'), iris=lin('#f2a81d'), bec=lin('#6a6a4a'), bec_u=10.3, bec_l=.6, bec_force=.8),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='rond',
             pts=[(0, .45, 1.9, .57, .32), (.15, .62, 1.35, .43, .31), (.25, .7, .95, .3, .26), (.12, .7, .6, .24, .22),
                  (0, .7, .27, .21, .21), (.02, .7, .13, .24, .24)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='rond',
             pts=[(1.72, .45, 1.25, .36, .25), (1.66, .62, .9, .28, .23), (1.6, .7, .66, .22, .2), (1.66, .7, .42, .19, .18),
                  (1.72, .7, .22, .18, .18), (1.74, .7, .11, .2, .2)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 5)]),
    ],
    extras=lambda F, C, v: (stego_plaques(F, C, True), stego_piques(F, C, True)),
    pieces_plus=dict(plaques=stego_plaques, queue=stego_piques),
    crane=dict(u=(9, 11), trous=[(9.6, 40, .034), (10.45, 55, .02)], dents=dict(u=(9.55, 10.35), n=7, long=.022, r=.009, lisse=False)),
)


# ------------------------------------------------------------------ platéosaure : 7 m, un dinosaure du Trias (sans squelette monté)
def motif_plateo(T):
    T.raies(1.25, (.6, .46, .32), u=(.4, 9.6), bas=-.3, long=.9, large=.46, ondule=.3)
    T.taches((.74, .62, .46), grain=(40, 14), seuil=.6, bord=.06, bas=-.4, force=.7)
    T.bande_dos((.7, .58, .44), .22)
    T.anneaux_pattes((.62, .5, .36), n=3.4, de=.2, force=.7)
    peau_fine(T, 6, .17)

PLATEO = dict(
    nom='plateosaure', allure='bipede', pas=0.36, rebond=0.04, queue_bal=0.07, motif=motif_plateo,
    corps=[(-3.6, 1.5, .02, .02, .02), (-2.6, 1.6, .1, .11, .1), (-1.5, 1.72, .22, .25, .24), (-.6, 1.82, .36, .38, .42),
           (0, 1.85, .45, .42, .6), (.7, 1.95, .5, .42, .65), (1.4, 2.15, .42, .36, .5), (1.9, 2.45, .25, .23, .28),
           (2.4, 2.85, .16, .16, .16), (2.8, 3.15, .125, .125, .125), (3.0, 3.26, .13, .12, .11), (3.22, 3.24, .115, .09, .1, 2.4),
           (3.44, 3.19, .055, .045, .06)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'cou3', 'tete'], [4, 5, 6, 7, 8, 9, 10, 12], None)
       + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [4, 3, 2, 1, 0], 'bassin'),
    souffle=(4.3, 6.6, 'dos'), hanche=4,
    bosses=[(4.05, 0, .6, 46, .08), (6.0, -20, .4, 34, .04)],
    oeil=(10.5, 42, .026), narine=(11.6, 50, .011), bouche=(10.6, 11.9, -40, -16, .007), sourire=9, arcade=0, oeil_k=1.6,
    coul=dict(dos=lin('#a87a34'), flanc=lin('#d9b663'), ventre=lin('#f6ebc8'), echine=lin('#8a6229'), patte=lin('#a8803e'), iris=lin('#e9a21c')),
    pattes=[
        dict(nom='ar', parent='bassin', racine='bassin', pied='griffes', doigt=.42,
             pts=[(0, .28, 1.8, .47, .23), (.3, .4, 1.35, .35, .21), (.5, .42, 1.0, .23, .175), (.3, .42, .75, .165, .145),
                  (.1, .42, .5, .12, .11), (.2, .42, .28, .1, .1), (.28, .42, .13, .115, .115)],
             os=[('haut', 0, 2), ('bas', 2, 4), ('pied', 4, 6)]),
        dict(nom='av', parent='poitrine', racine='poitrine', pied='main', doigt=.16, doigts=(-1, 0, 1), cotes=8,
             pts=[(1.4, .32, 1.9, .17, .13), (1.48, .42, 1.6, .105, .095), (1.55, .44, 1.4, .08, .075), (1.85, .44, 1.26, .062, .062)],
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
    n = 17
    S = [i / (n - 1) for i in range(n)]
    pts = [aile_ligne(s) for s in S]
    tube(F, [p for p, u in pts], [.055 * (1 - .8 * s) + .007 for s in S], cote=(1, 0, 0), n=7,
         coul=lambda i, cy, p: mel(pal['dos'], pal['flanc'], .25 + .3 * S[i]), poids=lambda i, p: poids_chaine(os, pts[i][1]))
    cheville = np.array([-.92, .2, -.02])
    rangs = []; nj = 6
    for i, s in enumerate(S):
        p, u = pts[i]
        corde = 1.12 * (1 - s) ** 1.05 * (1 - .28 * math.sin(math.pi * s)) + .02
        fin = p + np.array([-corde, 0, -.03])
        if s < .2: fin = fin + (cheville - fin) * (1 - s / .2) ** 1.5
        w = poids_chaine(os, u)
        w2 = {k: v * .8 for k, v in w.items()}; w2['bassin'] = .2
        r = []
        for j in range(nj):
            f = j / (nj - 1)
            q = p + (fin - p) * f + np.array([0, 0, -.015 if j == 0 else .035 * math.sin(math.pi * f)])     # la peau de l'aile est un peu bombée
            r.append(F.som(q, mel(mel(pal['aile'], pal['aile2'], doux(f * 1.2)), pal['dos'], .3 * s * s), w if j == 0 else w2, uv_plus(s, .04 + .92 * f)))
        rangs.append(r)
    for i in range(n - 1):
        for j in range(nj - 1):
            F.face([rangs[i][j], rangs[i + 1][j], rangs[i + 1][j + 1], rangs[i][j + 1]])
    for k in (-1, 0, 1):        # trois petits doigts à griffes, au poignet
        a = np.array(AILE[2])
        pointe(F, a, a + np.array([.15, k * .055, -.03]), .02, pal['dos'], {'bas_av.G': 1.0}, n=5, coul2=lin('#3a3230'))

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
    if not vivant:
        pts = [a + t * .1, a - t * .1 + up * .1, a - t * .38 + up * .24, a - t * .7 + up * .36, a - t * .92 + up * .42]
        tube(F, pts, [.022, .02, .016, .012, .004], [.12, .11, .085, .05, .01], cote=Y, n=6, coul=lambda i, cy, p: mel(OS2, OS, min(1, i / 1.5)))
        return
    ts = [0, .12, .3, .5, .7, .88, 1.0]
    pts = [a + t * (.12 - 1.06 * f) + up * (.46 * f ** .8) for f in ts]
    tube(F, pts, [.024, .024, .02, .016, .013, .009, .003], [.1, .125, .115, .095, .07, .04, .008], cote=Y, n=8,
         coul=lambda i, cy, p: mel(mel(pal['dos'], pal['crete'], min(1, i / 1.2)), pal['crete2'], doux((ts[i] - .45) / .55) * .8 * (.4 + .6 * (cy > 0))),
         poids=lambda i, p: w)

def motif_ptero(T):
    # l'aile : claire près du corps, plus sombre au bout et au bord arrière, avec les plis de la peau tendue
    X, Yp = T.PX, T.PY
    T.teinte(T.doux((Yp - .75) / .25) * .35, (.75, .62, .66), 'plus')
    plis = .5 + .5 * np.sin((X * 9 + Yp * 2.2 * (1 - X)) * TAU)
    T.teinte(T.doux((plis - .8) / .2) * .4 * T.doux(Yp * 4), (.62, .52, .62), 'plus')
    T.grain(.04, 'plus')
    T.bande_dos((.7, .62, .76), .5, u=(1, 6))
    T.grain(.07); T.grain(.05, 'patte')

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
    nom='pteranodon', allure='vol', cotes=11, anneaux=34, duree=24, motif=motif_ptero, taille_motif=.25, ao_force=.35,
    corps=[(-.72, 0, .008, .008, .008), (-.55, 0, .05, .05, .05), (-.3, 0, .13, .12, .13), (.05, .02, .17, .15, .18),
           (.3, .06, .13, .12, .13), (.55, .17, .07, .07, .07), (.76, .25, .08, .09, .08), (.92, .25, .085, .09, .08),
           (1.22, .21, .05, .05, .05), (1.6, .15, .026, .026, .022), (1.92, .1, .005, .005, .005)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [2, 3, 4, 5, 6, 10], None) + chaine(['queue1'], [2, 0], 'bassin'),
    hanche=2,
    regions=dict(queue=(0.1, 1.6), bassin=(1.6, 2.5), dos=(2.5, 4.2), cou=(4.2, 5.9)),
    vertebres=dict(queue=5, bassin=2, dos=6, cou=6),
    colonne=[(0, 0), (2, .35), (4, .35), (5, .1), (6, 0)],
    cotes_os=dict(a_fin=(-70, -40)), chevron=0,
    oeil=(6.75, 32, .022), bouche=(7.0, 9.8, -35, -5, .005), sourire=6, arcade=0, oeil_k=1.5,
    coul=dict(dos=lin('#69508a'), flanc=lin('#a88cb6'), ventre=lin('#f6ecdf'), bec=lin('#f3b93f'), bec_u=7.15, bec_l=.4,
              crete=lin('#e8492f'), crete2=lin('#f6b23c'), aile=lin('#b79cc0'), aile2=lin('#e6c9a8'), iris=lin('#fbe25a'), grain=.03),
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
