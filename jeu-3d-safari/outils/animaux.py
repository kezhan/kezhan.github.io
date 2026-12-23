# Les animaux du grand safari, décrits par leurs mesures (en mètres, tailles vraies) puis fabriqués par safarilib.
#   python3 outils/animaux.py            -> ../modeles/*.glb
#   python3 outils/animaux.py lion zebre -> seulement ceux-là
# Station du corps : (x, z, demi-largeur, demi-hauteur vers le haut, vers le bas[, carrure]) de la pointe de la queue au museau.
# Patte : des articulations (x, y, z, demi-épaisseur d'avant en arrière, demi-largeur), du haut vers le pied.
import sys, os, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from safarilib import *

ICI = os.path.dirname(os.path.abspath(__file__))
SORTIE = os.path.join(ICI, '..', 'modeles')
NOIR = lin('#1b1614'); BLANC = lin('#f6f2ea')


def patte(nom, parent, pied, x, y, zs, dx, rs, lat=0.85, dy=None, **k):
    """Une patte à cinq articulations : zs les hauteurs, dx les décalages vers l'avant, rs les épaisseurs."""
    dy = dy or [0] * len(zs)
    pts = [(x + dx[i], y + dy[i], zs[i], rs[i], rs[i] * (lat if i else lat * 0.8)) for i in range(len(zs))]
    return dict(nom=nom, parent=parent, racine=parent, pied=pied, pts=pts, os=[('haut', 0, 2), ('bas', 2, len(zs) - 1)], **k)


def hache(i, j, k, g=0):
    i, j, k = int(i), int(j), int(k)
    n = (i * 73856093) ^ (j * 19349663) ^ (k * 83492791) ^ (g * 2654435761)
    n = (n ^ (n >> 13)) * 1274126177 & 0xffffffff
    return ((n ^ (n >> 16)) & 0xffff) / 65535.0


def cellules(p, t, g=0):
    """Distances aux deux germes les plus proches d'un pavage irrégulier de pas t (taches de girafe, de jaguar…)."""
    q = np.array(p, float) / t
    b = np.floor(q).astype(int)
    ds = []
    for i in (-1, 0, 1):
        for j in (-1, 0, 1):
            for k in (-1, 0, 1):
                c = b + (i, j, k)
                s = c + np.array([hache(*c, g), hache(*c, g + 1), hache(*c, g + 2)]) * 0.8 + 0.1
                ds.append(np.linalg.norm(q - s))
    ds.sort()
    return ds[0], ds[1]


def paire(F, fait, renomme=False):
    """Fabrique un détail du côté gauche et le recopie à droite."""
    d0 = len(F.v); fait()
    F.miroir(d0, (lambda n: n.replace('.G', '.D')) if renomme else None)


# ================================================================== LA SAVANE (Afrique)

# ------------------------------------------------------------------ lion : 1,2 m au garrot, une crinière (le mâle)
def lion_extras(F, C, v):
    pal = LION['coul']; w = {'tete': 1.0}
    cr, cr2 = lin('#8a5a26'), lin('#5c3a1a')
    # la crinière : une épaisse collerette autour du cou et derrière la tête
    us = np.linspace(8.3, 11.25, 9)
    pts = [C.centre(u) + np.array([0, 0, -0.05]) for u in us]
    W = [0.2, 0.31, 0.37, 0.4, 0.41, 0.4, 0.37, 0.31, 0.2]
    tube(F, pts, W, [w_ * 1.12 for w_ in W], n=12, coul=lambda i, cy, p: mel(cr2, cr, 0.5 + 0.5 * cy + 0.1 * math.sin(i * 2.1)),
         poids=lambda i, p: C.poids(us[i]))
    for k, (u, a, r) in enumerate([(10.9, 100, .13), (10.9, 55, .12), (10.9, 10, .12), (10.9, -40, .13), (10.3, 120, .12), (10.2, -65, .13), (9.4, 100, .11)]):
        paire(F, lambda: boule(F, C.surface(u, a, 1.55), (r, r, r * 1.2), mel(cr, cr2, (k % 3) / 3), C.poids(u), n=6, m=4))
    boule(F, C.surface(10.8, 90, 1.5), (.14, .2, .12), cr, w, n=8, m=4)
    # les oreilles rondes, le nez
    paire(F, lambda: oreille(F, C.surface(11.55, 52, .9), (0.0, .5, 1), .075, .07, .03, pal['flanc'], lin('#3a2a20'), w))
    boule(F, C.centre(13.93) + np.array([0, 0, .03]), (.03, .05, .035), lin('#3a2422'), w, n=6, m=4)

def lion_peau(c, u, cy, p):
    if u < 0.9: return mel(lin('#4a3018'), c, doux((u - 0.3) / 0.6))        # le pinceau de la queue
    if u > 12.6 and cy < 0.2: return mel(c, BLANC, 0.55)                      # le menton clair
    return c

LION = dict(
    nom='lion', anneaux=46, cotes=12,
    corps=[(-1.28, .42, .05, .05, .05), (-1.18, .4, .055, .06, .06), (-1.0, .42, .022, .022, .022), (-.72, .58, .024, .024, .024), (-.45, .86, .03, .03, .03),
           (-.3, 1.0, .12, .1, .16), (0, 1.02, .22, .17, .27), (.5, 1.0, .23, .16, .27), (.95, 1.0, .25, .19, .36), (1.22, 1.08, .2, .19, .28),
           (1.45, 1.22, .15, .16, .18), (1.64, 1.33, .16, .16, .16, 2.3), (1.8, 1.31, .15, .13, .15, 2.5), (1.95, 1.25, .105, .08, .12, 2.6), (2.04, 1.22, .06, .045, .08)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 11, 14], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [5, 4, 3, 2, 0], 'bassin'),
    oeil=(12.0, 44, .026), bouche=(12.3, 13.9, -30, -55, .014),
    coul=dict(dos=lin('#c6923f'), flanc=lin('#d9a955'), ventre=lin('#f0d9a4'), ongle=lin('#3a2a20')), peau=lion_peau, extras=lion_extras,
    pattes=[
        patte('ar', 'bassin', 'coussin', -.05, .17, [.95, .62, .34, .12, .075], [0, .12, -.14, -.04, 0], [.2, .15, .075, .06, .07]),
        patte('av', 'poitrine', 'coussin', 1.1, .17, [.95, .62, .34, .12, .08], [0, -.06, .02, .0, .02], [.16, .11, .075, .065, .075]),
    ])


# ------------------------------------------------------------------ zèbre : 1,35 m au garrot, des rayures, un seul sabot par patte
def zebre_raie(k):
    return doux((math.sin(k) + 0.25) / 0.5)

def zebre_peau(c, u, cy, p):
    if u < 1.0: return NOIR                                    # le pinceau de la queue
    if u > 13.2: return mel(lin('#2a2220'), NOIR, .5)          # le museau sombre
    n = BLANC if cy > -0.75 else mel(BLANC, lin('#e8e2d6'), 1)
    if cy < -0.8 and 5 < u < 9: return n                       # le ventre blanc
    return mel(n, NOIR, zebre_raie(u * 7.2 + 0.6 * cy))

def zebre_patte(c, t, p, pat):
    if t > 0.97: return NOIR
    return mel(BLANC, NOIR, zebre_raie(p[2] * 42 + p[0] * 8))

def zebre_extras(F, C, v):
    w = {'tete': 1.0}
    crete(F, C, 8.9, 11.6, 14, .11, .03, lambda t, cy: mel(BLANC, NOIR, zebre_raie(t * 20)), h0=1.0)
    paire(F, lambda: oreille(F, C.surface(11.45, 62, .9), (-.15, .35, 1), .09, .05, .025, BLANC, lin('#3a2a26'), w))

ZEBRE = dict(
    nom='zebre', anneaux=96, cotes=14,
    corps=[(-.95, .55, .045, .05, .05), (-.82, .62, .04, .045, .045), (-.62, .9, .022, .022, .022), (-.5, 1.16, .028, .028, .028),
           (-.42, 1.26, .12, .08, .14), (-.2, 1.3, .25, .15, .27), (.1, 1.28, .29, .17, .32), (.6, 1.22, .3, .16, .34), (1.0, 1.24, .27, .18, .36),
           (1.3, 1.36, .17, .2, .26), (1.52, 1.62, .11, .15, .17), (1.72, 1.86, .11, .12, .13, 2.3), (1.9, 1.82, .105, .11, .12, 2.4),
           (2.12, 1.66, .085, .085, .095, 2.5), (2.26, 1.55, .07, .06, .075, 2.4), (2.31, 1.5, .045, .04, .05)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'tete'], [5, 7, 8, 9, 10, 11, 15], None) + chaine(['queue1', 'queue2', 'queue3'], [4, 3, 2, 0], 'bassin'),
    oeil=(12.1, 40, .027), narine=(14.6, 35, .014), bouche=(13.9, 14.9, -30, -60, .008),
    coul=dict(dos=BLANC, flanc=BLANC, ventre=BLANC, ongle=lin('#2a2422'), patte_sombre=0), peau=zebre_peau, peau_patte=zebre_patte, extras=zebre_extras,
    pattes=[
        patte('ar', 'bassin', 'sabot', -.12, .2, [1.2, .82, .5, .14, .07], [0, .09, -.1, -.05, -.04], [.21, .13, .06, .042, .05], anneaux=30),
        patte('av', 'poitrine', 'sabot', 1.08, .19, [1.15, .82, .5, .14, .07], [0, -.03, .02, 0, 0], [.15, .1, .058, .04, .05], anneaux=30),
    ])


# ------------------------------------------------------------------ girafe : 5 m de haut, un très long cou
def girafe_tache(p, c, fond, t=0.42):
    d1, d2 = cellules(p, t, 7)
    return mel(fond, c, doux((d2 - d1 - 0.1) / 0.1))

def girafe_peau(c, u, cy, p):
    creme, brun = lin('#f0dcae'), lin('#9c5a24')
    if u < 0.9: return NOIR
    if u > 16.3: return mel(creme, lin('#6a4a3a'), doux((u - 16.3) / 0.6))
    if cy < -0.85 and 4 < u < 9: return creme
    return girafe_tache(p, mel(brun, lin('#7a421a'), 0.3 * hache(int(p[0] * 9), int(p[2] * 9), 1)), creme)

def girafe_patte(c, t, p, pat):
    creme, brun = lin('#f0dcae'), lin('#9c5a24')
    if t > 0.62: return mel(creme, lin('#e6cf9c'), 1)
    return girafe_tache(p, brun, creme, 0.3)

def girafe_extras(F, C, v):
    w = {'tete': 1.0}
    crete(F, C, 9.2, 14.7, 22, .09, .028, lin('#8a4f22'), h0=1.0)
    paire(F, lambda: oreille(F, C.surface(15.05, 40, .9), (-.35, 1, .45), .1, .05, .022, lin('#e6cf9c'), lin('#5a4034'), w, face=(1, 0, .3)))
    def corne():
        a = C.surface(15.2, 70, .85); b = a + np.array([-.05, .012, .17])
        tube(F, [a, (a + b) / 2, b], [.026, .022, .022], n=6, coul=lambda i, cy, p: lin('#b98a52'), poids=lambda i, p: w)
        boule(F, b, .033, lin('#3a2a22'), w, n=6, m=4)
    paire(F, corne)

GIRAFE = dict(
    nom='girafe', anneaux=108, cotes=16,
    corps=[(-1.42, 1.5, .04, .06, .06), (-1.36, 1.72, .035, .05, .05), (-1.25, 2.1, .02, .02, .02), (-1.12, 2.45, .028, .028, .028),
           (-1.02, 2.56, .14, .1, .16), (-.75, 2.68, .3, .2, .34), (-.3, 2.84, .36, .24, .46), (.2, 3.02, .36, .26, .56), (.55, 3.2, .3, .3, .6),
           (.8, 3.5, .2, .26, .44), (1.02, 3.92, .15, .2, .26), (1.22, 4.34, .13, .16, .2), (1.4, 4.74, .115, .14, .16), (1.56, 5.08, .105, .12, .13),
           (1.7, 5.3, .1, .11, .11, 2.2), (1.86, 5.34, .095, .1, .11, 2.3), (2.08, 5.22, .07, .065, .085, 2.4), (2.26, 5.1, .058, .05, .065, 2.4), (2.32, 5.05, .04, .03, .045)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'cou3', 'cou4', 'tete'], [5, 7, 8, 9, 10, 12, 13, 14, 18], None)
       + chaine(['queue1', 'queue2', 'queue3'], [4, 3, 2, 0], 'bassin'),
    oeil=(15.2, 36, .03), narine=(17.5, 40, .012), bouche=(16.9, 17.9, -25, -60, .007),
    coul=dict(dos=lin('#f0dcae'), flanc=lin('#f0dcae'), ventre=lin('#f0dcae'), ongle=lin('#3a2e28'), patte_sombre=0), peau=girafe_peau, peau_patte=girafe_patte,
    extras=girafe_extras,
    pattes=[
        patte('ar', 'bassin', 'sabot', -.62, .22, [2.45, 1.72, 1.0, .2, .1], [0, .12, -.1, -.04, -.03], [.3, .17, .075, .05, .065], anneaux=34, cotes=12),
        patte('av', 'poitrine', 'sabot', .5, .2, [2.72, 1.9, 1.1, .2, .1], [0, -.02, .03, 0, 0], [.22, .14, .08, .052, .068], anneaux=36, cotes=12),
    ])


# ------------------------------------------------------------------ éléphant d'Afrique : 3,2 m au garrot, trompe, défenses, grandes oreilles
def elephant(bebe=False):
    gris, gris2, clair = lin('#8e8a86'), lin('#6f6b68'), lin('#aaa39c')
    S = dict(nom='elephanteau' if bebe else 'elephant', anneaux=64, cotes=14)
    # la trompe prolonge la tête : elle descend jusqu'au sol et se recourbe vers l'avant
    S['corps'] = [(-2.55, 1.2, .05, .06, .06), (-2.5, 1.5, .03, .03, .03), (-2.4, 2.2, .04, .04, .04), (-2.3, 2.62, .32, .2, .34),
                  (-1.9, 2.72, .82, .5, .9), (-1.2, 2.66, 1.0, .58, 1.12), (-.3, 2.62, 1.02, .6, 1.14), (.45, 2.7, .9, .62, 1.08), (1.0, 2.86, .68, .6, .88),
                  (1.4, 3.0, .56, .6, .68, 2.2), (1.85, 2.92, .5, .54, .62, 2.3), (2.18, 2.6, .34, .3, .4), (2.36, 2.1, .2, .19, .22), (2.44, 1.5, .16, .15, .17),
                  (2.5, .95, .13, .12, .14), (2.58, .5, .105, .1, .11), (2.74, .26, .085, .08, .09), (2.92, .28, .07, .07, .075)]
    if bebe:      # 1 m au garrot : la tête plus grosse, la trompe et les pattes plus courtes, pas encore de défenses visibles
        k = 0.34
        S['corps'] = [(x * k * (1.0 if i < 9 else 1.06), z * k * (1.0 if i < 9 or i > 11 else 1.04) + (0.03 if 8 < i < 12 else 0), w * k * (1.25 if 8 < i < 11 else 1), h * k * (1.25 if 8 < i < 11 else 1), b * k * (1.2 if 8 < i < 11 else 1)) + tuple(e)
                      for i, (x, z, w, h, b, *e) in enumerate(S['corps'])]
    else: k = 1.0
    S['os'] = chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete', 'trompe1', 'trompe2', 'trompe3', 'trompe4'], [4, 6, 7, 8, 9, 11, 13, 14, 15, 17], None) \
        + chaine(['queue1', 'queue2'], [3, 2, 0], 'bassin')
    S['oeil'] = (9.75, 30, .05 * k * (1.5 if bebe else 1))
    def peau(c, u, cy, p):
        if u < 0.7: return NOIR
        return mel(c, gris2, 0.25 * (0.5 + 0.5 * math.sin(u * 9)) if u > 11 else 0)        # les plis de la trompe
    S['peau'] = peau
    S['coul'] = dict(dos=gris2, flanc=gris, ventre=clair, ongle=lin('#e8dfc8'))
    def extras(F, C, v):
        w = {'tete': 1.0}
        def oreille_g():      # une grande oreille plate, en forme d'éventail
            base = C.surface(9.35, 28, .92)
            d = unit((-.6, .4, -.42)); n = unit((.45, .85, 0.05))
            haut = np.cross(d, n)
            R = np.stack([d, haut, n], axis=1)
            c = base + d * .62 * k + n * .02 * k
            boule(F, c, (.72 * k, .95 * k, .05 * k), gris, {'oreille.G': 1.0}, n=12, m=5, rot=R)
            boule(F, c + n * .032 * k, (.52 * k, .72 * k, .03 * k), mel(gris, gris2, .7), {'oreille.G': 1.0}, n=10, m=4, rot=R)
        paire(F, oreille_g, True)
        if not bebe:
            def defense():
                a = C.surface(11.15, -28, .7); b = a + np.array([1.05, .16, -.55])
                pointe(F, a, b, .085, lin('#f4ecd8'), w, n=7, courbe=(.1, .06, -.28), coul2=lin('#fffaf0'))
            paire(F, defense)
    S['extras'] = extras
    yo = .56 * k
    S['os_plus'] = [('oreille.G', (1.45 * k, yo, 3.0 * k), (1.0 * k, yo + .5 * k, 2.9 * k), 'tete'), ('oreille.D', (1.45 * k, -yo, 3.0 * k), (1.0 * k, -yo - .5 * k, 2.9 * k), 'tete')]
    z = lambda L: [v * k for v in L]
    S['pattes'] = [
        patte('ar', 'bassin', 'rond', -1.55 * k, .58 * k, z([2.3, 1.55, .9, .3, .2]), z([0, .1, -.06, 0, 0]), z([.52, .4, .3, .27, .28]), lat=.9),
        patte('av', 'poitrine', 'rond', .75 * k, .56 * k, z([2.3, 1.55, .9, .3, .2]), z([0, -.03, .02, 0, 0]), z([.46, .36, .29, .27, .28]), lat=.9),
    ]
    return S


# ================================================================== LA FORÊT D'AMAZONIE (Amérique du Sud)

# ------------------------------------------------------------------ jaguar : 75 cm au garrot, trapu, une grosse tête, des taches en rosettes
def pastille(F, C, u, ang, long, larg, coul, tourne=0.0, ep=0.004, n=6):
    """Une tache posée sur la peau, au point (u, ang) du corps : un petit éventail de triangles qui épouse la surface,
    net quel que soit le maillage dessous. `tourne` (radians) oriente son grand axe : 0 = le long du corps."""
    P = C.surface(u, ang, 1.0)
    mu = float(np.linalg.norm(C.centre(u + .05) - C.centre(u - .05))) / .1          # mètres par unité de u
    ray = max(float(np.linalg.norm(P - C.centre(u))), .02)
    nrm = unit(P - C.centre(u)); ct, st = math.cos(tourne), math.sin(tourne)
    c = F.som(P + nrm * ep, coul, C.poids(u)); bord = []
    for k in range(n):
        ph = TAU * k / n; x, y = long * math.cos(ph), larg * math.sin(ph)
        uu, aa = u + (x * ct - y * st) / mu, ang + math.degrees((x * st + y * ct) / ray)
        Q = C.surface(uu, aa, 1.0)
        bord.append(F.som(Q + unit(Q - C.centre(uu)) * ep * .45, coul, C.poids(uu)))
    a, b_ = np.array(F.v[bord[0]]) - np.array(F.v[c]), np.array(F.v[bord[1]]) - np.array(F.v[c])
    sens = np.dot(np.cross(a, b_), nrm) > 0
    for k in range(n):
        i, j = bord[k], bord[(k + 1) % n]
        F.face([c, i, j] if sens else [c, j, i], True, fixe=True)

def rosette(F, C, u, ang, r, h, noir, coeur):
    """Un anneau noir en trois ou quatre morceaux autour d'un cœur plus roux : la tache du jaguar (le léopard n'a pas le point au milieu)."""
    P = C.surface(u, ang, 1.0)
    mu = float(np.linalg.norm(C.centre(u + .05) - C.centre(u - .05))) / .1          # mètres par unité de u
    ray = float(np.linalg.norm(P - C.centre(u)))
    pastille(F, C, u, ang, r * .8, r * .8, coeur, ep=.002, n=7)
    k = 4 if h > .4 else 3
    for i in range(k):
        th = TAU * (i + h) / k + h * 3
        du, da = r * math.cos(th) / mu, math.degrees(r * math.sin(th) / ray)
        pastille(F, C, u + du, ang + da, r * (.62 if k == 4 else .78), r * .34, noir, tourne=th + math.pi / 2, n=6)
    if h > .3: pastille(F, C, u, ang, r * .2, r * .2, noir, n=5)

def jaguar_peau(c, u, cy, p):
    if u < 0.6: return NOIR
    if u < 5: return mel(c, NOIR, doux(math.sin(u * 8.5 + .6) * 2.2 - .2))     # la queue : des anneaux, le bout noir
    if u > 13.05: return mel(mel(c, BLANC, 0.75 if cy < 0.35 else 0.3), lin('#f6ead0'), .3)      # le museau clair
    return c

def jaguar_extras(F, C, v):
    pal = JAGUAR['coul']; w = {'tete': 1.0}; noir, coeur = lin('#1a1410'), lin('#bf7a1e')
    paire(F, lambda: oreille(F, C.surface(11.45, 56, .92), (-.05, .5, 1), .045, .055, .024, lin('#1e1612'), lin('#e9c9a0'), w))
    boule(F, C.centre(13.93) + np.array([-.004, 0, .03]), (.026, .042, .028), lin('#b8605a'), w, n=6, m=4)      # la truffe rose
    def joue():                                                # les babines blanches, piquetées de noir
        boule(F, C.surface(13.3, -18, .8), (.05, .045, .04), lin('#fbf4e2'), w, n=7, m=4)
        for i, (dx, dz) in enumerate([(.0, .012), (.018, -.004), (-.016, -.006)]):
            boule(F, C.surface(13.3, -18, 1.0) + np.array([dx, .024, dz]), .0065, NOIR, w, n=4, m=3)
    paire(F, joue)
    def robe():
        # les rosettes des flancs et du dos, en quinconce ; elles rapetissent vers le cou et la croupe
        for i, u in enumerate(np.arange(5.55, 10.5, .46)):
            for j, ang in enumerate(range(-38, 80, 26)):
                h = hache(i, j, 7); h2 = hache(i, j, 11)
                uu = u + (.23 if j % 2 else 0) + (h - .5) * .14; aa = ang + (h2 - .5) * 9
                if uu > 10.5: continue
                r = .05 * (1 - .22 * abs(uu - 7.6) / 2.6) * (.85 + .3 * h2) * (.8 if aa < -25 else 1)
                rosette(F, C, uu, aa, r, h, noir, coeur)
        # des points pleins sur le ventre, la tête, le cou et la naissance de la queue
        for i, u in enumerate(np.arange(5.7, 9.6, .5)):
            for ang in (-58, -72):
                h = hache(i, ang, 3); pastille(F, C, u + h * .3, ang + h * 6, .02 + .01 * h, .017, noir, tourne=h * 3)
        for i, u in enumerate(np.arange(10.6, 12.9, .3)):
            for j, ang in enumerate(range(-30, 86, 24)):
                h = hache(i, j, 5); uu = u + (.15 if j % 2 else 0)
                if 11.8 < uu < 12.3 and 25 < ang < 65: continue                       # pas sur l'œil
                pastille(F, C, uu, ang + (h - .5) * 10, .014 + .008 * h, .012, noir, tourne=h * 3, n=5)
        for i, u in enumerate(np.arange(5.05, 5.6, .16)):
            for ang in (-10, 40, 80): pastille(F, C, u, ang + i * 13, .02, .015, noir, n=5)
        # les pattes : des points de plus en plus petits vers le pied
        for pat in JAGUAR['pattes']:
            Pp = np.array([q[:5] for q in pat['pts']], float)
            for i, tt in enumerate(np.linspace(.15, 3.5, 13)):
                q = spline(Pp, tt); os_ = f"{'haut' if tt < 2 else 'bas'}_{pat['nom']}.G"
                for j, phi in enumerate((-100, -40, 20, 80, 140, 200)):
                    h = hache(i, j, 13 + len(pat['nom']))
                    if h < .22: continue
                    ph = math.radians(phi + (40 if i % 2 else 0) + h * 20)
                    if math.sin(ph) < -.55 and tt < 1.2: continue                     # la face interne de la cuisse reste claire
                    nrm = unit((math.cos(ph) / max(q[3], .01), math.sin(ph) / max(q[4], .01), 0))
                    P = np.array([q[0] + math.cos(ph) * q[3], q[1] + math.sin(ph) * q[4], q[2]])
                    rr = (.024 - .0045 * tt) * (.8 + .5 * h)
                    up = np.array([0, 0, 1.0]); a = np.cross(up, nrm)
                    c0 = F.som(P + nrm * .004, noir, {os_: 1.0})
                    bord = [F.som(P + nrm * .0012 + (a * math.cos(TAU * k / 5) + up * 1.15 * math.sin(TAU * k / 5)) * rr - nrm * rr * rr * .5 / max(q[3], .03), noir, {os_: 1.0}) for k in range(5)]
                    for k in range(5): F.face([c0, bord[k], bord[(k + 1) % 5]], True, fixe=True)
    paire(F, robe, True)
    for i, u in enumerate(np.arange(5.6, 12.8, .42)):          # la ligne de taches allongées sur l'échine
        if 11.9 < u < 12.4: continue
        pastille(F, C, u, 90, .05 if u < 10.4 else .022, .016, noir, n=6)

JAGUAR = dict(
    nom='jaguar', anneaux=64, cotes=16,
    corps=[(-.86, .34, .024, .024, .024), (-.78, .3, .03, .03, .03), (-.6, .3, .034, .034, .034), (-.42, .44, .038, .038, .038), (-.31, .6, .048, .046, .048),
           (-.23, .7, .12, .09, .13), (0, .74, .215, .15, .24), (.36, .715, .23, .14, .265), (.7, .73, .235, .165, .3), (.89, .78, .195, .165, .235),
           (1.03, .86, .15, .15, .16), (1.16, .925, .16, .145, .145, 2.3), (1.29, .915, .155, .125, .14, 2.5), (1.4, .87, .11, .08, .105, 2.7), (1.465, .845, .07, .045, .075)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 11, 14], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4'], [5, 4, 3, 2, 0], 'bassin'),
    oeil=(12.05, 46, .024), bouche=(12.4, 13.9, -30, -58, .011),
    coul=dict(dos=lin('#d99a2c'), flanc=lin('#e8b048'), ventre=lin('#f8eed6'), ongle=lin('#3a2a20'), patte_sombre=.05, iris=lin('#c9d04a')), peau=jaguar_peau,
    peau_patte=lambda c, t, p, pat: mel(c, lin('#f8eed6'), .35 * (p[1] < pat['pts'][0][1] - .01)), extras=jaguar_extras,
    pattes=[
        patte('ar', 'bassin', 'coussin', -.03, .155, [.72, .47, .26, .1, .065], [0, .1, -.1, -.03, 0], [.2, .145, .078, .064, .072], anneaux=14, cotes=10, coussin=1.05),
        patte('av', 'poitrine', 'coussin', .8, .155, [.72, .47, .26, .1, .07], [0, -.04, .015, 0, .015], [.16, .115, .082, .07, .08], anneaux=14, cotes=10, coussin=1.1),
    ])


# ------------------------------------------------------------------ singe capucin : 45 cm, une longue queue qui s'enroule
def capucin_peau(c, u, cy, p):
    brun, sombre, face = lin('#7a5230'), lin('#2e2018'), lin('#e2c49a')
    if u < 6: return mel(sombre, brun, doux((u - 2) / 4))
    if u > 10.4:                                     # la tête : une calotte sombre, un visage clair
        if cy > 0.5 and u < 12.5: return sombre
        return mel(face, lin('#c99a78'), doux((u - 12.2) / 0.8))
    if u > 8.7: return mel(brun, lin('#ecd9b4'), .9 * doux((u - 8.7) / .7) * (1 if cy < .55 else doux((u - 9.6) / .5)))     # le cou, les épaules et la poitrine crème
    return brun

def capucin_extras(F, C, v):
    w = {'tete': 1.0}
    paire(F, lambda: oreille(F, C.surface(11.2, 12, .95), (-.2, 1, .25), .032, .032, .013, lin('#c99a78'), lin('#8a5a48'), w, n=6, m=4))
    boule(F, C.centre(12.95) + np.array([0, 0, .012]), (.01, .016, .011), lin('#3a2620'), w, n=5, m=3)

CAPUCIN = dict(
    nom='capucin', anneaux=52, cotes=12,
    corps=[(-.3, .62, .012, .012, .012), (-.38, .56, .014, .014, .014), (-.44, .47, .015, .015, .015), (-.4, .37, .016, .016, .016), (-.3, .31, .018, .018, .018),
           (-.2, .3, .03, .03, .035), (-.1, .31, .07, .055, .075), (.06, .31, .075, .055, .08), (.2, .32, .08, .06, .09), (.28, .35, .06, .055, .065),
           (.33, .4, .058, .062, .058), (.4, .465, .1, .1, .088, 2.1), (.47, .46, .096, .09, .082, 2.1), (.527, .425, .052, .04, .05, 2.3), (.552, .41, .027, .02, .03)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 10, 14], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5'], [5, 4, 3, 2, 1, 0], 'bassin'),
    oeil=(12.3, 30, .0165), bouche=(12.75, 13.9, -30, -60, .005),
    coul=dict(dos=lin('#7a5230'), flanc=lin('#7a5230'), ventre=lin('#b08a5a'), ongle=lin('#2e2018'), patte_sombre=1.0, pied=lin('#2e2018'), iris=lin('#7a4a1c'), paupiere=lin('#d9b98e')),
    peau=capucin_peau, extras=capucin_extras,
    pattes=[
        patte('ar', 'bassin', 'coussin', -.08, .06, [.3, .2, .11, .04, .022], [0, .06, -.04, -.01, 0], [.056, .043, .03, .025, .026], coussin=1.3),
        patte('av', 'poitrine', 'coussin', .24, .06, [.3, .2, .11, .04, .022], [0, -.02, .01, 0, .005], [.046, .037, .028, .024, .026], coussin=1.3),
    ])


# ------------------------------------------------------------------ caïman : 2,5 m, bas sur pattes, une longue queue plate
def caiman_peau(c, u, cy, p):
    if u < 5.5 and cy > -0.2: c = mel(c, lin('#1e2818'), .6 * doux(math.sin(u * 11) * 2))
    if cy > 0.2: c = mel(c, lin('#2c3a22'), .35 * hache(int(p[0] * 30), int(p[1] * 30), 2))
    return c

def caiman_extras(F, C, v):
    pal = CAIMAN['coul']; w = {'tete': 1.0}
    for u0, u1, n, h in ((0.6, 4.6, 16, .09), (5.0, 8.2, 12, .035)):
        crete(F, C, u0, u1, n, h, .03, lin('#34442a'), dents=.6, h0=1.0)
    paire(F, lambda: boule(F, C.surface(9.55, 62, 1.0), (.045, .035, .04), pal['dos'], w, n=6, m=4))        # les yeux, tout en haut
    paire(F, lambda: boule(F, C.surface(12.6, 60, 1.0), .016, pal['dos'], w, n=5, m=3))
    def dents():
        for i in range(7):
            u = 10.3 + i * .36
            p = C.surface(u, -22, 1.0)
            pointe(F, p, p + np.array([0, .004, -.03]), .011, BLANC, C.poids(u), n=4)
    paire(F, dents)

CAIMAN = dict(
    nom='caiman', anneaux=60, cotes=12,
    corps=[(-1.5, .14, .008, .03, .02), (-1.2, .15, .022, .07, .05), (-.9, .16, .045, .09, .08), (-.6, .17, .075, .1, .1), (-.3, .18, .12, .1, .12),
           (-.05, .19, .17, .1, .14, 2.4), (.25, .2, .21, .105, .16, 2.6), (.55, .2, .2, .1, .16, 2.6), (.78, .2, .15, .09, .13, 2.4),
           (.9, .21, .13, .085, .1, 2.6), (1.02, .2, .12, .065, .08, 2.8), (1.2, .185, .085, .045, .06, 3), (1.38, .18, .07, .038, .05, 3), (1.46, .175, .05, .028, .04, 2.6)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [5, 6, 7, 8, 9, 13], None) + chaine(['queue1', 'queue2', 'queue3', 'queue4', 'queue5'], [5, 4, 3, 2, 1, 0], 'bassin'),
    oeil=(9.55, 66, .02), bouche=(9.9, 12.9, -12, -20, .008),
    coul=dict(dos=lin('#3a4a2a'), flanc=lin('#56683a'), ventre=lin('#d6d2a0'), ongle=lin('#22281a')), peau=caiman_peau, extras=caiman_extras,
    pattes=[
        patte('ar', 'bassin', 'griffes', -.02, .14, [.2, .21, .2, .09, .03], [0, -.05, -.1, -.04, .02], [.075, .06, .045, .035, .028], dy=[0, .1, .2, .22, .22], doigt=.11, cotes=8),
        patte('av', 'poitrine', 'griffes', .62, .14, [.2, .2, .18, .08, .03], [0, .0, -.03, .02, .04], [.06, .05, .04, .03, .026], dy=[0, .08, .17, .19, .19], doigt=.09, cotes=8),
    ])


# ------------------------------------------------------------------ toucan : 55 cm, un bec énorme mais léger
def toucan_peau(c, u, cy, p):
    noir, blanc, orange, jaune = lin('#17161a'), lin('#fbf6e6'), lin('#f08a1a'), lin('#ffc62e')
    if u > 8.0:                                      # le bec : orange, jaune dessus, une tache noire au bout
        c = mel(orange, jaune, doux(cy * 0.8 + 0.3))
        if u > 10.35: c = mel(c, noir, doux((u - 10.35) / 0.25))
        if u < 8.25: c = mel(noir, c, doux((u - 8.05) / 0.18))
        return c
    if 5.2 < u <= 8.0 and cy < 0.25: return blanc     # la gorge blanche
    if u < 2.6 and cy < -0.3 and u > 1.4: return lin('#d83a2a')   # le dessous de la queue, rouge
    if 2.2 < u < 3.0 and cy > 0.5: return blanc      # le croupion blanc
    return noir

def toucan_extras(F, C, v):
    noir = lin('#17161a'); w = {'tete': 1.0}
    def aile():
        R = rot_vers((.25, 1, .1))
        boule(F, C.surface(4.3, 20, .92) + np.array([-.02, .008, -.01]), (.13, .07, .016), noir, {'aile.G': 1.0}, n=10, m=4, rot=R @ np.array([[.82, -.57, 0], [.57, .82, 0], [0, 0, 1]]))
    paire(F, aile, True)
    paire(F, lambda: boule(F, C.surface(7.45, 32, .96), (.028, .012, .028), lin('#f08a1a'), w, n=8, m=3))   # le tour de l'œil

TOUCAN = dict(
    nom='toucan', anneaux=50, cotes=12,
    corps=[(x, z - .11, w, h, b) + tuple(e) for x, z, w, h, b, *e in
           [(-.28, .1, .03, .005, .005), (-.2, .14, .04, .012, .012), (-.12, .19, .045, .03, .03), (-.03, .25, .065, .06, .065), (.03, .31, .075, .07, .08),
            (.08, .38, .068, .065, .075), (.115, .44, .05, .05, .055), (.14, .49, .047, .048, .048), (.19, .5, .036, .046, .04, 2.2),
            (.26, .49, .03, .042, .036), (.33, .465, .024, .034, .028), (.375, .43, .012, .016, .014)]],
    os=chaine(['bassin', 'dos', 'cou1', 'tete'], [3, 4, 5, 7, 11], None) + chaine(['queue1'], [3, 0], 'bassin'),
    oeil=(7.45, 34, .012),
    coul=dict(dos=lin('#17161a'), flanc=lin('#17161a'), ventre=lin('#17161a'), ongle=lin('#22222a'), patte_sombre=0), peau=toucan_peau,
    peau_patte=lambda c, t, p, pat: lin('#5a7a9a'), extras=toucan_extras,
    os_plus=[('aile.G', (.07, .06, .25), (-.08, .08, .11), 'dos'), ('aile.D', (.07, -.06, .25), (-.08, -.08, .11), 'dos')],
    pattes=[patte('ar', 'bassin', 'griffes', .02, .04, [.13, .1, .06, .03, .012], [0, .015, -.005, 0, 0], [.03, .018, .009, .008, .008], doigt=.045, cotes=6, arrondi=False)])


# ================================================================== LA BANQUISE DE L'ARCTIQUE (pôle Nord)

# ------------------------------------------------------------------ ours polaire : 1,4 m au garrot, long cou, petite tête, petites oreilles
def ours(bebe=False):
    blanc, creme, ombre = lin('#fbf8ee'), lin('#efe6cc'), lin('#d9ceb0')
    S = dict(nom='ourson' if bebe else 'ours', anneaux=44, cotes=14)
    S['corps'] = [(-.98, 1.0, .03, .03, .03), (-.92, 1.1, .1, .09, .1), (-.78, 1.2, .38, .27, .38), (-.4, 1.26, .5, .34, .52), (.15, 1.2, .5, .32, .52),
                  (.66, 1.18, .48, .41, .5), (1.05, 1.21, .4, .33, .42), (1.4, 1.27, .31, .27, .31), (1.7, 1.32, .26, .235, .225, 2.2),
                  (1.9, 1.3, .235, .19, .195, 2.4), (2.08, 1.23, .15, .12, .14, 2.5), (2.24, 1.19, .105, .075, .1, 2.5), (2.31, 1.17, .06, .05, .07)]
    k = 1.0
    if bebe:      # l'ourson : 50 cm, tout rond, la tête et les oreilles plus grosses, le museau plus court
        k = 0.4
        S['corps'] = [((x if i < 9 else 1.7 + (x - 1.7) * .7) * k * .85, (z + (.05 if i > 6 else 0)) * k, w * k * (1.3 if i > 6 else 1.05), h * k * (1.3 if i > 6 else 1.05), b * k * (1.3 if i > 6 else 1.05)) + tuple(e)
                      for i, (x, z, w, h, b, *e) in enumerate(S['corps'])]
    S['os'] = chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [3, 4, 5, 6, 8, 12], None) + chaine(['queue1'], [2, 0], 'bassin')
    S['oeil'] = (9.3, 42, .027 * k * (1.45 if bebe else 1))
    S['bouche'] = (9.8, 11.9, -30, -55, .01 * k)
    S['coul'] = dict(dos=blanc, flanc=blanc, ventre=creme, ongle=lin('#2a2624'), patte_sombre=.25, pied=creme, paupiere=lin('#e4dcc6'))
    S['peau'] = lambda c, u, cy, p: mel(c, ombre, .3 * doux((u - 10.3) / 1.2)) if u > 10.3 else c
    def extras(F, C, v):
        w = {'tete': 1.0}; e = 1.5 if bebe else 1
        paire(F, lambda: oreille(F, C.surface(8.5, 52, .93), (-.1, .5, 1), .055 * k * e, .055 * k * e, .03 * k, blanc, lin('#4a403a'), w, n=6, m=4))
        boule(F, C.centre(11.95) + np.array([0, 0, .03 * k]), (.04 * k * e, .055 * k * e, .04 * k * e), NOIR, w, n=6, m=4)
    S['extras'] = extras
    z = lambda L: [v * k for v in L]
    xs = .85 if bebe else 1
    S['pattes'] = [
        patte('ar', 'bassin', 'coussin', -.5 * k * xs, .3 * k, z([1.1, .72, .4, .16, .1]), z([0, .1, -.1, -.02, 0]), z([.37, .31, .235, .2, .2]), coussin=1.15),
        patte('av', 'poitrine', 'coussin', .85 * k * xs, .3 * k, z([1.08, .72, .4, .16, .1]), z([0, -.05, .02, 0, .02]), z([.33, .28, .235, .21, .21]), coussin=1.15),
    ]
    return S


# ------------------------------------------------------------------ phoque annelé : 1,3 m, un corps en fuseau, des nageoires
def phoque_peau(c, u, cy, p):
    if cy > -0.2 and 1.5 < u < 8.2:       # des anneaux clairs sur le dos sombre
        d1, d2 = cellules(p, .16, 5)
        c = mel(c, lin('#d8dcd8'), doux((d1 - .2) / .06) * doux((.36 - d1) / .06) * .8)
    return c

def phoque_extras(F, C, v):
    pal = PHOQUE['coul']; w = {'tete': 1.0}
    def nageoire():
        R = rot_vers((.1, .5, -.85))
        boule(F, np.array([.42, .2, .1]), (.09, .035, .17), pal['dos'], {'nageoire.G': 1.0}, n=8, m=4, rot=R)
    paire(F, nageoire, True)
    def arriere():
        R = rot_vers((-1, .32, .05))
        boule(F, np.array([-.62, .07, .09]), (.07, .022, .15), pal['dos'], {'queue1': 1.0}, n=8, m=4, rot=R)
    paire(F, arriere)
    boule(F, C.centre(10.93) + np.array([0, 0, .012]), (.018, .028, .018), NOIR, w, n=6, m=4)
    def moustache():
        for a in (-.25, 0, .25):
            b = C.surface(10.45, -8, 1.0)
            pointe(F, b, b + np.array([.03, .1, -.02 + a * .14]), .004, BLANC, w, n=3)
    paire(F, moustache)

PHOQUE = dict(
    nom='phoque', anneaux=48, cotes=14,
    corps=[(-.6, .1, .05, .03, .04), (-.5, .12, .08, .055, .07), (-.3, .17, .16, .12, .15), (-.05, .21, .22, .17, .2), (.2, .22, .23, .18, .21),
           (.42, .23, .2, .16, .2), (.56, .28, .14, .12, .14), (.64, .35, .11, .1, .1), (.71, .41, .105, .095, .09, 2.2), (.78, .41, .09, .075, .08, 2.3), (.84, .39, .05, .04, .05)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [3, 4, 5, 6, 7, 10], None) + chaine(['queue1'], [3, 0], 'bassin'),
    oeil=(8.35, 36, .021), bouche=(9.2, 9.95, -35, -65, .005),
    coul=dict(dos=lin('#5c646c'), flanc=lin('#868e94'), ventre=lin('#d0d4d2'), ongle=NOIR), peau=phoque_peau, extras=phoque_extras,
    os_plus=[('nageoire.G', (.42, .2, .16), (.44, .28, .02), 'poitrine'), ('nageoire.D', (.42, -.2, .16), (.44, -.28, .02), 'poitrine')],
    pattes=[])


# ------------------------------------------------------------------ renards : le renard polaire (28 cm au garrot) et le fennec (20 cm, d'immenses oreilles)
def renard(nom, k, pal, oreil, queue, museau=1.0, peau=None):
    """k : l'échelle ; oreil : (longueur, largeur) ; queue : épaisseur de la queue touffue."""
    S = dict(nom=nom, anneaux=50, cotes=12)
    q = queue
    base = [(-.62, .16, .02, .02, .02), (-.56, .17, .06 * q, .06 * q, .06 * q), (-.44, .2, .075 * q, .075 * q, .075 * q), (-.32, .25, .06 * q, .06 * q, .06 * q), (-.22, .29, .04, .04, .04),
            (-.14, .3, .07, .055, .075), (0, .31, .085, .065, .09), (.16, .3, .08, .06, .085), (.3, .3, .09, .07, .1), (.38, .33, .065, .065, .07),
            (.44, .38, .05, .055, .05), (.5, .41, .06, .055, .05, 2.2), (.555, .4, .055, .045, .045, 2.4), (.555 + .055 * museau, .385, .03, .024, .03, 2.4),
            (.555 + .11 * museau, .375, .02, .016, .02), (.555 + .135 * museau, .37, .012, .01, .013)]
    S['corps'] = [(x * k, z * k, w * k, h * k, b * k) + tuple(e) for x, z, w, h, b, *e in base]
    S['os'] = chaine(['bassin', 'dos', 'poitrine', 'cou1', 'tete'], [6, 7, 8, 9, 11, 15], None) + chaine(['queue1', 'queue2', 'queue3'], [5, 3, 2, 0], 'bassin')
    S['oeil'] = (11.75, 40, .011 * k)
    S['bouche'] = (12.2, 14.8, -30, -60, .004 * k)
    S['coul'] = pal
    if peau: S['peau'] = peau
    def extras(F, C, v):
        w = {'tete': 1.0}
        def o():
            oreille(F, C.surface(11.3, 50, .9), (-.1, .42, 1), oreil[0] * k, oreil[1] * k, .012 * k, pal['dos'], pal.get('oreille', lin('#f2ddc6')), {'oreille.G': 1.0}, n=8, m=5)
        paire(F, o, True)
        boule(F, C.centre(14.95), (.012 * k, .014 * k, .011 * k), NOIR, w, n=5, m=3)
    S['extras'] = extras
    ho = .47 * k
    S['os_plus'] = [('oreille.G', (.5 * k, .035 * k, ho), (.49 * k, .06 * k, ho + oreil[0] * 1.6 * k), 'tete'), ('oreille.D', (.5 * k, -.035 * k, ho), (.49 * k, -.06 * k, ho + oreil[0] * 1.6 * k), 'tete')]
    z = lambda L: [v * k for v in L]
    S['pattes'] = [
        patte('ar', 'bassin', 'coussin', -.03 * k, .055 * k, z([.3, .2, .11, .04, .022]), z([0, .035, -.035, -.01, 0]), z([.065, .046, .027, .022, .024])),
        patte('av', 'poitrine', 'coussin', .32 * k, .055 * k, z([.3, .2, .11, .04, .022]), z([0, -.015, .008, 0, .006]), z([.05, .036, .026, .022, .024])),
    ]
    return S

RENARD = renard('renard', 0.95, dict(dos=lin('#fdfbf4'), flanc=lin('#fdfbf4'), ventre=lin('#f1ecde'), ongle=lin('#3a3432'), patte_sombre=.1, oreille=lin('#d8cfc2')),
                (.03, .032), 1.05, museau=.8)

# ================================================================== LE DÉSERT DU SAHARA (Afrique)
def fennec_peau(c, u, cy, p):
    return mel(lin('#3a2a1e'), c, doux((u - .3) / .9)) if u < 1.2 else c      # le bout de la queue, sombre

FENNEC = renard('fennec', 0.68, dict(dos=lin('#e8c690'), flanc=lin('#f0d6a8'), ventre=lin('#fbf2dc'), ongle=lin('#4a3a2e'), patte_sombre=.05, oreille=lin('#f6dcc6')),
                (.085, .058), .85, museau=.8, peau=fennec_peau)


# ------------------------------------------------------------------ dromadaire : 1,9 m au garrot, une seule bosse (une réserve de graisse)
def dromadaire_extras(F, C, v):
    pal = DROMADAIRE['coul']; w = {'tete': 1.0}
    paire(F, lambda: oreille(F, C.surface(14.2, 45, .9), (-.5, .7, .6), .05, .035, .018, pal['flanc'], lin('#8a6a4a'), w, n=6, m=4))

def dromadaire_peau(c, u, cy, p):
    if u < 0.8: return lin('#6a4a2a')
    if u > 16.2: return mel(c, lin('#8a6a4a'), doux((u - 16.2) / .7))
    return c

DROMADAIRE = dict(
    nom='dromadaire', anneaux=64, cotes=14,
    corps=[(-1.2, 1.1, .035, .04, .04), (-1.14, 1.35, .02, .02, .02), (-1.08, 1.62, .03, .03, .03), (-1.0, 1.72, .12, .1, .14), (-.8, 1.78, .26, .17, .3),
           (-.4, 1.8, .34, .24, .42), (-.05, 1.84, .36, .4, .48), (.3, 1.86, .36, .58, .52), (.62, 1.82, .34, .29, .52), (.95, 1.72, .28, .2, .44),
           (1.2, 1.6, .18, .16, .27), (1.42, 1.62, .135, .13, .175), (1.6, 1.86, .12, .12, .145), (1.7, 2.14, .11, .11, .12), (1.82, 2.34, .125, .12, .115, 2.2),
           (1.99, 2.36, .12, .105, .11, 2.3), (2.2, 2.28, .095, .072, .1, 2.4), (2.33, 2.21, .082, .056, .09, 2.4), (2.39, 2.18, .052, .04, .058)],
    os=chaine(['bassin', 'dos', 'poitrine', 'cou1', 'cou2', 'cou3', 'tete'], [4, 6, 8, 10, 11, 12, 14, 18], None) + chaine(['queue1', 'queue2'], [3, 2, 0], 'bassin'),
    oeil=(15.2, 38, .036), narine=(17.5, 42, .014), bouche=(16.6, 17.9, -22, -55, .008),
    coul=dict(dos=lin('#b98a4e'), flanc=lin('#cfa262'), ventre=lin('#e2c088'), ongle=lin('#5a4630'), patte_sombre=.15, pied=lin('#b08a58')),
    peau=dromadaire_peau, extras=dromadaire_extras,
    pattes=[
        patte('ar', 'bassin', 'coussin', -.6, .22, [1.7, 1.2, .72, .16, .09], [0, .1, -.1, -.04, -.02], [.27, .17, .092, .076, .095], coussin=1.15, anneaux=16),
        patte('av', 'poitrine', 'coussin', .9, .2, [1.6, 1.18, .72, .16, .09], [0, -.02, .03, 0, 0], [.21, .145, .092, .076, .1], coussin=1.15, anneaux=16),
    ])


# ------------------------------------------------------------------ vipère à cornes : 60 cm, deux petites cornes au-dessus des yeux
def vipere_peau(c, u, cy, p):
    if cy > -0.1: c = mel(c, lin('#8a6238'), .75 * doux(math.sin(u * 5.2) * 2.2 - .5) * doux((cy + .1) / .5))   # des taches brunes en travers du dos
    return c

def vipere_extras(F, C, v):
    w = {'tete': 1.0}
    def corne():
        a = C.surface(11.38, 62, 1.0)
        pointe(F, a, a + np.array([-.004, .004, .022]), .0055, lin('#c9a060'), w, n=5, coul2=lin('#8a6238'))
    paire(F, corne)

VIPERE = dict(
    nom='vipere', anneaux=70, cotes=10,
    corps=[(-.3, .006, .003, .003, .003)] + [(-.3 + .05 * i, .019 if 2 < i < 11 else .014, w, w * .82, w * .9, 2.3) for i, w in
            ((1, .009), (2, .014), (3, .018), (4, .021), (5, .023), (6, .024), (7, .024), (8, .022), (9, .019), (10, .014))] +
          [(.225, .018, .0125, .009, .011, 2.4), (.25, .019, .02, .0115, .012, 2.6), (.275, .018, .017, .01, .011, 2.6), (.292, .017, .009, .006, .008)],
    os=chaine(['bassin', 'c1', 'c2', 'c3', 'c4', 'c5', 'c6', 'c7', 'c8', 'c9', 'cou1', 'tete'], [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 14], None),
    oeil=(12.3, 50, .0034),
    coul=dict(dos=lin('#d9b47a'), flanc=lin('#e6c690'), ventre=lin('#f6e8c8'), ongle=NOIR), peau=vipere_peau, extras=vipere_extras, pattes=[])


TOUS = [LION, ZEBRE, GIRAFE, elephant(), elephant(True), JAGUAR, CAPUCIN, CAIMAN, TOUCAN, ours(), ours(True), PHOQUE, RENARD, DROMADAIRE, FENNEC, VIPERE]

if __name__ == '__main__':
    choix = sys.argv[1:]
    total = 0
    for S in TOUS:
        if choix and S['nom'] not in choix: continue
        f = os.path.join(SORTIE, S['nom'] + '.glb')
        tris, som = fabrique(S, f)
        total += os.path.getsize(f)
        print(f"{S['nom']:12s} {tris:6d} triangles {som:6d} sommets {os.path.getsize(f) // 1024:5d} Ko")
    print(f"total {total // 1024} Ko")
