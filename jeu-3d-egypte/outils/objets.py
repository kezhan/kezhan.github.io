# Le tombeau, les statues des dieux, l'atelier du scribe, les trouvailles :   python3 outils/objets.py  ->  modeles/objets.glb
import os, sys, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from atelier import *
from vivants import jarre, nemes, collier, corps, pagne, visage, DEBOUT, OR, LAPIS, NOIR, CORN, TURQ, LIN, BLANC, R_TETE

ICI = os.path.dirname(os.path.abspath(__file__))
ORB, EBENE, BOIS, FAIENCE = lin('#e0a52c'), lin('#262024'), lin('#a8703c'), lin('#1f9fb0')
VERTP = lin('#4f9a6a')


def socle(P, w=0.5, d=0.5, h=0.16, texte=True):
    P.boite('uni', (-w, -d, 0), (w, d, h), lin('#4a3a34')); P.boite('or', (-w - 0.015, -d - 0.015, h - 0.045), (w + 0.015, d + 0.015, h - 0.015), ORB)
    return h


def horus():
    P = Piece('horus'); h = socle(P, 0.36, 0.5)
    dos, plum = lin('#2c4f93'), lin('#e9d6a4')
    def f(T):
        T.tube('p', [(0, 0.32, 0.36 + h), (0, 0.12, 0.62 + h), (0, -0.06, 1.0 + h), (0, -0.12, 1.3 + h)], [0.1, 0.24, 0.26, 0.16], dos, n=16)
        T.boule('p', (0, -0.16, 1.44 + h), (0.17, 0.19, 0.17), dos)
        T.tube('p', [(0, 0.2, 0.5 + h), (0, 0.42, 0.2 + h), (0, 0.5, 0.03 + h)], [0.16, 0.13, 0.09], dos, n=10, aplat=0.6, cote=X)
        for s in (-1, 1): T.tube('p', [(s * 0.1, -0.02, 0.5 + h), (s * 0.11, -0.06, 0.2 + h), (s * 0.11, -0.08, 0.05 + h)], [0.13, 0.08, 0.06], dos, n=10)
    def c(p):
        z = p[2] - h
        if z > 1.3 and p[1] > -0.2 or p[1] > 0.02: return dos * (0.8 + 0.4 * (int(z * 14) % 2))
        if z < 0.45: return ORB if z < 0.22 else plum
        return plum * (0.82 + 0.25 * (int(z * 22) % 2))
    P.organique('uni', f, c, voxel=0.03, lisse=4, tris=1700)
    for s in (-1, 1):
        P.boule('uni', (s * 0.205, 0.07, 0.84 + h), (0.07, 0.19, 0.42), lambda p: [LAPIS, TURQ, LAPIS, CORN][int((p[2]) * 11) % 4] * 0.95, n=12, m=12)          # l'aile, en bandes de plumes
        P.boule('uni', (s * 0.13, -0.27, 1.48 + h), (0.035, 0.035, 0.035), NOIR, n=10, m=8); P.boule('uni', (s * 0.15, -0.3, 1.49 + h), 0.01, BLANC, n=5, m=4)
        P.tube('uni', [(s * 0.14, -0.25, 1.44 + h), (s * 0.15, -0.23, 1.33 + h)], [0.02, 0.006], NOIR, n=6)
        for d in (-0.05, 0, 0.05): P.tube('or', [(s * 0.11 + d, -0.1, 0.04 + h), (s * 0.11 + d * 1.5, -0.27, 0.02 + h)], [0.03, 0.015], ORB, n=6)
    P.tube('or', [(0, -0.3, 1.45 + h), (0, -0.41, 1.41 + h), (0, -0.42, 1.31 + h)], [0.065, 0.045, 0.006], ORB, n=10)
    # la double couronne : la blanche dans la rouge
    r = lin('#b03024'); z = 1.58 + h
    P.cyl('uni', (0, -0.12), 0.15, 0.185, z - 0.03, z + 0.18, r, n=18, haut=r); P.tube('uni', [(0, 0.04, z + 0.1), (0, 0.07, z + 0.5)], [0.05, 0.035], r, n=8)
    P.tube('uni', [(0, -0.12, z + 0.1), (0, -0.12, z + 0.32), (0, -0.11, z + 0.46), (0, -0.1, z + 0.52)], [0.15, 0.12, 0.055, 0.06], BLANC, n=16)
    return P.ombre(0.5, sol=0)


def bastet():
    P = Piece('bastet'); h = socle(P, 0.36, 0.52); bz = lin('#2f5d58')
    def f(T):
        T.tube('p', [(0, 0.28, 0.2 + h), (0, 0.18, 0.5 + h), (0, -0.04, 0.9 + h), (0, -0.12, 1.14 + h)], [0.26, 0.26, 0.19, 0.12], bz, n=16)
        T.boule('p', (0, -0.17, 1.32 + h), (0.18, 0.18, 0.165), bz); T.boule('p', (0, -0.31, 1.27 + h), (0.09, 0.09, 0.07), bz)
        for s in (-1, 1):
            T.tube('p', [(s * 0.1, -0.1, 0.8 + h), (s * 0.1, -0.22, 0.3 + h), (s * 0.1, -0.24, 0.06 + h), (s * 0.1, -0.34, 0.04 + h)], [0.11, 0.065, 0.055, 0.05], bz, n=10)
            T.boule('p', (s * 0.2, 0.16, 0.2 + h), (0.13, 0.27, 0.22), bz); T.tube('p', [(s * 0.22, 0.1, 0.05 + h), (s * 0.22, -0.2, 0.045 + h)], 0.058, bz, n=8)
            T.tube('p', [(s * 0.11, -0.13, 1.43 + h), (s * 0.145, -0.11, 1.66 + h)], [0.09, 0.012], bz, n=10)
        T.tube('p', [(0.1, 0.48, 0.08 + h), (0.36, 0.3, 0.05 + h), (0.34, -0.1, 0.05 + h), (0.3, -0.34, 0.05 + h)], [0.07, 0.055, 0.05, 0.03], bz, n=8)
    P.organique('statue', f, nuance('#33665f', 0.12, 3), voxel=0.026, lisse=4, tris=1700)
    for s in (-1, 1):
        P.boule('or', (s * 0.082, -0.315, 1.355 + h), (0.038, 0.022, 0.026), ORB, n=10, m=6); P.boule('uni', (s * 0.082, -0.337, 1.355 + h), (0.01, 0.006, 0.024), NOIR, n=6, m=6)
        P.tube('or', [(s * 0.17 + 0.045 * math.cos(a), -0.12, 1.5 + h + 0.045 * math.sin(a)) for a in np.linspace(0, TAU, 9)], 0.011, ORB, n=5)          # la boucle d'oreille
    P.boule('uni', (0, -0.4, 1.285 + h), (0.02, 0.012, 0.014), NOIR, n=6, m=4)
    P.pousse(tr(0, -0.1, 1.09 + h), rx(0.25)); 
    for z, r, c in ((0.05, 0.135, ORB), (0.01, 0.15, LAPIS), (-0.03, 0.166, ORB), (-0.07, 0.178, TURQ)): P.tube('or' if c is ORB else 'uni', [(0, 0, z - 0.02), (0, 0, z + 0.02)], [r + 0.007, r], c, n=20, bouts=(False, False))
    P.tire()
    return P.ombre(0.5, sol=0)


def anubis():
    P = Piece('anubis')
    # le chacal noir couché sur son coffre doré, comme celui des tombeaux
    P.boite('uni', (-0.45, -0.85, 0), (0.45, 0.85, 0.08), EBENE); P.boite('or', (-0.38, -0.78, 0.08), (0.38, 0.78, 0.62), ORB)
    for y in (-0.6, -0.3, 0.0, 0.3, 0.6):
        for s in (-1, 1): P.boite('uni', (s * 0.38, y - 0.06, 0.2), (s * 0.39, y + 0.06, 0.52), LAPIS if int(y * 10) % 2 == 0 else TURQ)
    for x in (-0.2, 0.0, 0.2): P.boite('uni', (x - 0.05, -0.79, 0.2), (x + 0.05, -0.78, 0.52), LAPIS if x else CORN)
    P.boite('or', (-0.45, -0.86, 0.62), (0.45, 0.86, 0.72), ORB); h = 0.72; n = EBENE
    def f(T):
        T.tube('p', [(0, 0.55, 0.17 + h), (0, 0.1, 0.19 + h), (0, -0.3, 0.26 + h), (0, -0.42, 0.45 + h), (0, -0.46, 0.68 + h)], [0.15, 0.13, 0.16, 0.11, 0.085], n, n=14)
        T.boule('p', (0, -0.5, 0.78 + h), (0.105, 0.13, 0.1), n); T.tube('p', [(0, -0.56, 0.77 + h), (0, -0.74, 0.72 + h), (0, -0.88, 0.695 + h)], [0.08, 0.05, 0.034], n, n=10)
        for s in (-1, 1):
            T.tube('p', [(s * 0.12, -0.3, 0.15 + h), (s * 0.13, -0.5, 0.06 + h), (s * 0.12, -0.8, 0.045 + h)], [0.09, 0.055, 0.045], n, n=8)
            T.boule('p', (s * 0.14, 0.5, 0.14 + h), (0.1, 0.2, 0.15), n); T.tube('p', [(s * 0.2, 0.45, 0.05 + h), (s * 0.2, 0.15, 0.045 + h)], 0.05, n, n=8)
            T.tube('p', [(s * 0.055, -0.46, 0.84 + h), (s * 0.075, -0.44, 1.12 + h)], [0.055, 0.01], n, n=8)
        T.tube('p', [(0, 0.66, 0.2 + h), (0, 0.8, 0.05 + h), (0, 0.84, -0.3 + h), (0, 0.84, -0.5 + h)], [0.05, 0.05, 0.06, 0.02], n, n=8)
    P.organique('statue', f, nuance('#2b2529', 0.15, 4), voxel=0.024, lisse=3, tris=1700)
    for s in (-1, 1):
        P.boule('or', (s * 0.075, -0.6, 0.81 + h), (0.016, 0.034, 0.022), ORB, n=8, m=6); P.boule('uni', (s * 0.086, -0.605, 0.81 + h), (0.008, 0.012, 0.015), NOIR, n=6, m=5)
        P.tube('or', [(s * 0.055, -0.482, 0.87 + h), (s * 0.072, -0.465, 1.08 + h)], [0.022, 0.004], ORB, n=6)
    P.pousse(tr(0, -0.445, 0.56 + h), rx(0.18)); P.tube('or', [(0, 0, -0.045), (0, 0, 0.045)], [0.118, 0.106], ORB, n=16, bouts=(False, False)); P.tire()
    return P.ombre(0.5, sol=0)


def dieu_debout(P, peau, h):
    J = {k: tuple(np.array(v, float) + (0, 0, h if len(v) == 3 else 0)) for k, v in dict(DEBOUT, genou_g=(-0.095, -0.12, 0.43), pied_g=(-0.1, -0.16, 0.05)).items()}
    return J


def homme_tete(nom, peau, tete_f, tete_c, c_pagne, tris=2500, coudes=None):
    """Un dieu au corps d'homme et à la tête d'animal, comme sur les murs des tombeaux."""
    P = Piece(nom); h = socle(P, 0.38, 0.42)
    J = dieu_debout(P, peau, h); J.update(coudes or {})
    if coudes: J.update({k: tuple(np.array(v) + (0, 0, h)) for k, v in coudes.items()})
    corps(P, J, peau, tris=1100, tete=False)
    t = np.array(J['tete'])
    P.organique('uni', lambda T: tete_f(T, t), tete_c(t), voxel=0.018, lisse=3, tris=1300)
    pagne(P, (0, 0, 0.8 + h), 0.42 + h, large=0.27, col=c_pagne); P.tube('or', [(0, 0, 0.86 + h), (0, 0, 0.92 + h)], [0.172, 0.166], ORB, n=20, aplat=0.8, cote=X, bouts=(False, False))
    collier(P, (0, -0.01, 1.255 + h), 0.1, 1.05)
    for s in (-1, 1): P.tube('or', [tuple(np.array(J['main_' + 'gd'[s > 0]]) + (0, 0.01, 0.09)), tuple(np.array(J['main_' + 'gd'[s > 0]]) + (0, 0.015, 0.13))], 0.052, ORB, n=10)
    return P, t, h


def perruque(P, t, c1, c2):
    for s in (-1, 1):
        for j in range(10): P.boite('uni', (t[0] + s * 0.125 - 0.045, t[1] - 0.115, t[2] - 0.13 - (j + 1) * 0.034), (t[0] + s * 0.125 + 0.045, t[1] - 0.03, t[2] - 0.13 - j * 0.034), c1 if j % 2 else c2)


def thot():
    noir, blanc = lin('#2b3138'), lin('#efe6d2')
    def f(T, t):
        T.boule('p', t + (0, -0.02, 0.04), (0.14, 0.17, 0.14), noir); T.tube('p', [t + (0, 0.02, -0.02), t + (0, 0.02, -0.2)], [0.13, 0.14], noir, n=12)
        T.boule('p', t + (0, 0.04, -0.06), (0.19, 0.15, 0.2), noir)
    P, t, h = homme_tete('thot', lin('#9c6038'), f, lambda t: (lambda p: noir if p[1] < t[1] - 0.07 else lin('#23407a') * (0.8 + 0.4 * (int(p[2] * 50) % 2))), BLANC * 0.95,
                         coudes=dict(coude_g=(-0.26, -0.08, 1.0), main_g=(-0.13, -0.34, 1.0), coude_d=(0.27, -0.08, 1.0), main_d=(0.13, -0.36, 1.12)))
    perruque(P, t, lin('#23407a'), ORB)
    P.tube('uni', [t + (0, -0.14, 0.05), t + (0, -0.33, 0.04), t + (0, -0.47, -0.05), t + (0, -0.54, -0.19)], [0.062, 0.042, 0.028, 0.008], lin('#3a3a3a'), n=10)
    for s in (-1, 1): P.boule('uni', t + (s * 0.115, -0.115, 0.075), (0.02, 0.03, 0.026), BLANC, n=8, m=6); P.boule('uni', t + (s * 0.129, -0.12, 0.076), (0.01, 0.016, 0.016), NOIR, n=6, m=5)
    # la palette et le calame du scribe
    P.boite('uni', (-0.22, -0.4, 0.99 + h), (-0.05, -0.36, 1.32 + h), lin('#e2c58c'))
    for j in range(5): P.boite('uni', (-0.2, -0.405, 1.27 + h - j * 0.055), (-0.08 - 0.02 * (j % 2), -0.4, 1.285 + h - j * 0.055), NOIR)
    P.tube('uni', [(0.12, -0.37, 1.13 + h), (0.0, -0.44, 1.2 + h)], [0.009, 0.005], lin('#6a4a24'), n=6)
    # le croissant et le disque de la lune
    P.tube('or', [t + (0.17 * math.cos(a), 0, 0.31 + 0.13 * math.sin(a)) for a in np.linspace(math.pi * 1.02, math.pi * 1.98, 11)], [0.006 + 0.026 * math.sin(math.pi * i / 10) for i in range(11)], ORB, n=8)
    P.boule('or', t + (0, 0, 0.35), (0.12, 0.03, 0.12), ORB * 1.05, n=18, m=10)
    return P.ombre(0.4, sol=0)


def sobek():
    v = lin('#4f7a3c')
    def f(T, t):
        T.boule('p', t + (0, 0.0, 0.0), (0.15, 0.17, 0.13), v); T.tube('p', [t + (0, -0.1, -0.01), t + (0, -0.28, -0.04), t + (0, -0.47, -0.055)], [0.12, 0.08, 0.062], v, n=12, aplat=0.62, cote=X)
        T.boule('p', t + (0, 0.05, -0.07), (0.2, 0.15, 0.2), v)
        for s in (-1, 1): T.boule('p', t + (s * 0.075, -0.13, 0.1), (0.045, 0.06, 0.04), v)
    P, t, h = homme_tete('sobek', lin('#5c8f4e'), f, lambda t: (lambda p: v * (0.85 + 0.25 * bruit(p[0] * 40, p[1] * 40, p[2] * 40)) if p[1] < t[1] - 0.05 else lin('#7a2a22') * (0.8 + 0.4 * (int(p[2] * 50) % 2))), BLANC * 0.95)
    perruque(P, t, lin('#8a2f26'), ORB)
    for s in (-1, 1):
        P.boule('uni', t + (s * 0.095, -0.165, 0.115), (0.022, 0.028, 0.024), lin('#f0d040'), n=8, m=6); P.boule('uni', t + (s * 0.112, -0.17, 0.116), (0.007, 0.01, 0.018), NOIR, n=6, m=5)
        for i in range(5): P.cyl('uni', (t[0] + s * (0.083 - 0.006 * i), t[1] - 0.26 - 0.045 * i), 0.01, 0.001, t[2] - 0.055, t[2] - 0.085, BLANC, n=5)
    # le disque du soleil et deux hautes plumes
    P.boule('or', t + (0, 0.02, 0.24), (0.1, 0.03, 0.1), ORB, n=16, m=10)
    for s in (-1, 1): P.boule('uni', t + (s * 0.075, 0.05, 0.38), (0.06, 0.018, 0.24), lambda p: TURQ if int(p[2] * 24) % 2 else LAPIS, n=10, m=12)
    # le sceptre
    m = (0.27, -0.06); P.tube('or', [(0.31, -0.13, h + 0.02), (0.31, -0.13, h + 1.35)], 0.014, ORB, n=6); P.tube('or', [(0.31, -0.08, h + 1.38), (0.31, -0.13, h + 1.37), (0.31, -0.22, h + 1.33)], [0.012, 0.028, 0.012], ORB, n=6)
    return P.ombre(0.4, sol=0)


def osiris():
    P = Piece('osiris'); h = socle(P, 0.36, 0.42); t = np.array([0, -0.03, 1.5 + h])
    def f(T):
        T.tube('p', [(0, -0.02, 0.05 + h), (0, 0, 0.45 + h), (0, 0, 0.8 + h), (0, 0, 1.0 + h), (0, 0, 1.16 + h), (0, 0, 1.27 + h)], [0.15, 0.17, 0.19, 0.18, 0.23, 0.09], BLANC, n=18, aplat=0.76, cote=X)
        T.tube('p', [(0, -0.05, 0.06 + h), (0, -0.2, 0.06 + h)], [0.12, 0.09], BLANC, n=10)
        for s in (-1, 1): T.tube('p', [(s * 0.2, 0, 1.17 + h), (s * 0.23, -0.05, 0.98 + h), (-s * 0.02, -0.18, 1.02 + h)], [0.08, 0.075, 0.055], BLANC, n=10)
    P.organique('uni', f, lambda p: BLANC * (0.9 + 0.1 * (int(p[2] * 26 + p[0] * 6) % 2)), voxel=0.02, lisse=4, tris=1300)
    def g(T):
        T.boule('p', t, (R_TETE * 0.92, R_TETE * 0.92, R_TETE), VERTP, n=18, m=12); T.boule('p', t + (0, -0.06, -0.08), (0.12, 0.12, 0.11), VERTP); T.tube('p', [t + (0, 0, -0.1), t + (0, 0.02, -0.27)], [0.075, 0.08], VERTP, n=10)
        for s in (-1, 1): T.boule('p', (s * 0.05, -0.23, 1.03 + h), (0.05, 0.05, 0.05), VERTP)
    P.organique('uni', g, VERTP, voxel=0.018, lisse=3, tris=900); visage(P, t, VERTP, None)
    collier(P, (0, -0.01, 1.25 + h), 0.1, 1.15)
    P.tube('uni', [t + (0, -0.17, -0.17), t + (0, -0.21, -0.33)], [0.024, 0.034], LAPIS * 0.7, n=8)
    # la couronne atef : une haute coiffe blanche entre deux plumes
    P.tube('uni', [t + (0, 0.02, 0.06), t + (0, 0.03, 0.22), t + (0, 0.03, 0.42), t + (0, 0.03, 0.55), t + (0, 0.03, 0.61)], [0.208, 0.18, 0.12, 0.052, 0.062], BLANC, n=18)
    P.tube('or', [t + (0, 0.02, 0.06), t + (0, 0.02, 0.1)], [0.213, 0.207], ORB, n=18, bouts=(False, False))
    for s in (-1, 1): P.boule('uni', t + (s * 0.185, 0.04, 0.33), (0.055, 0.02, 0.25), lambda p: TURQ if int(p[2] * 26) % 2 else CORN, n=10, m=12)
    P.tube('or', [(0.07, -0.26, 0.86 + h), (-0.05, -0.26, 1.1 + h), (-0.16, -0.25, 1.3 + h), (-0.22, -0.25, 1.33 + h), (-0.25, -0.25, 1.26 + h)], 0.016, ORB, n=8)
    P.tube('uni', [(-0.07, -0.27, 0.86 + h), (0.05, -0.27, 1.1 + h), (0.16, -0.25, 1.3 + h)], 0.015, LAPIS, n=8)
    for d in (-0.03, 0.01, 0.05): P.tube('or', [(0.16, -0.25, 1.3 + h), (0.21 + d, -0.25, 1.24 + h), (0.23 + d, -0.24, 1.07 + h)], [0.008, 0.012, 0.015], ORB, n=6)
    return P.ombre(0.4, sol=0)


# ---------------------------------------------------------------- le tombeau
def sarcophage():
    P = Piece('sarcophage'); g = lin('#c98f78')
    P.boite('granit', (-0.95, -1.95, 0), (0.95, 1.95, 0.12), g * 0.8); P.boite('granit', (-0.82, -1.82, 0.12), (0.82, 1.82, 0.95), g); P.boite('granit', (-0.88, -1.88, 0.95), (0.88, 1.88, 1.03), g * 1.08)
    for s in (-1, 1):
        for i in range(7): P.boite('or', (s * 0.82, -1.55 + i * 0.5, 0.3), (s * 0.835, -1.25 + i * 0.5, 0.8), ORB if i % 2 else lin('#2c5fa8'))
    # le couvercle doré en forme de personne endormie, coiffée du némès
    def f(T):
        T.tube('p', [(0, 1.62, 1.12), (0, 1.1, 1.14), (0, 0.2, 1.16), (0, -0.6, 1.17), (0, -0.95, 1.14)], [0.36, 0.42, 0.5, 0.58, 0.4], ORB, n=20, aplat=0.62, cote=X)
        T.tube('p', [(0, 1.62, 1.15), (0, 1.66, 1.42)], [0.27, 0.2], ORB, n=12, aplat=0.6, cote=X); T.boule('p', (0, -1.25, 1.27), (0.31, 0.33, 0.29), ORB)
    P.organique('or', f, lambda p: (ORB if p[1] < -0.45 or int(p[1] * 9 + 30) % 3 else (LAPIS if int(p[1] * 9 + 30) % 6 else TURQ)) * 1.0, voxel=0.045, lisse=5, tris=1500)
    P.pousse(tr(0, -1.25, 1.27), rz(math.pi), rx(-math.pi / 2), ech(1.5)); nemes(P, (0, 0, 0), 1.0, mat='uni')
    r = R_TETE
    for s in (-1, 1):
        P.boule('uni', (s * 0.075, -r * 0.92, 0.012), (0.042, 0.016, 0.024), NOIR, n=10, m=6); P.boule('uni', (s * 0.074, -r * 0.97, 0.012), (0.03, 0.012, 0.017), BLANC, n=8, m=6); P.boule('uni', (s * 0.074, -r * 1.02, 0.012), (0.014, 0.008, 0.016), NOIR, n=6, m=5)
    P.boule('or', (0, -r * 1.0, -0.026), (0.024, 0.032, 0.03), ORB, n=8, m=6); P.tube('uni', [(-0.05, -r * 0.94, -0.085), (0, -r * 1.02, -0.09), (0.05, -r * 0.94, -0.085)], [0.004, 0.01, 0.004], lin('#8a3a20'), n=6)
    P.tire()
    # les bras croisés, le collier
    for s in (-1, 1): P.tube('or', [(s * 0.52, -0.62, 1.32), (s * 0.4, -0.3, 1.45), (-s * 0.12, -0.42, 1.55)], [0.1, 0.09, 0.075], ORB, n=8)
    return P.ombre(0.8, sol=0)


def coffre():
    P = Piece('coffre')
    P.boite('bois', (-0.5, -0.32, 0.12), (0.5, 0.32, 0.6), lin('#b9793c')); P.boite('or', (-0.53, -0.35, 0.6), (0.53, 0.35, 0.66), ORB); P.tube('bois', [(-0.5, 0, 0.62), (0.5, 0, 0.62)], 0.3, lin('#a3642f'), n=16, aplat=0.55, cote=Y)
    for x in (-0.45, 0.45):
        for y in (-0.27, 0.27): P.boite('or', (x - 0.05, y - 0.05, 0), (x + 0.05, y + 0.05, 0.62), ORB)
    for i in range(5): P.boite('uni', (-0.34 + i * 0.15, -0.335, 0.22), (-0.26 + i * 0.15, -0.325, 0.5), [LAPIS, CORN, TURQ][i % 3])
    P.boule('or', (0, -0.34, 0.63), 0.035, ORB, n=8, m=6)
    return P.ombre(0.4, sol=0)


def lampe():
    P = Piece('lampe')
    P.cyl('uni', (0, 0), 0.2, 0.17, 0, 0.06, lin('#8a5a34'), n=14, haut=lin('#8a5a34')); P.tube('uni', [(0, 0, 0.05), (0, 0, 0.5), (0, 0, 1.12)], [0.05, 0.035, 0.05], lin('#c9a25c'), n=8)
    for i in range(8): P.tube('uni', [(0.03 * math.cos(i * TAU / 8), 0.03 * math.sin(i * TAU / 8), 1.05), (0.14 * math.cos(i * TAU / 8), 0.14 * math.sin(i * TAU / 8), 1.22)], [0.02, 0.03], [TURQ, CORN][i % 2], n=5)
    P.cyl('uni', (0, 0), 0.08, 0.2, 1.18, 1.3, lin('#b5683a'), n=16); P.cyl('uni', (0, 0), 0.19, 0.12, 1.3, 1.25, lin('#6a3a20'), n=16, haut=lin('#3a2010'))
    P.tube('feu', [(0, 0, 1.25), (0, 0, 1.33), (0, 0, 1.4), (0, 0, 1.52)], [0.018, 0.045, 0.036, 0.0], lin('#ffd98a'), n=8)
    return P.ombre(0.3, sol=0)


def vases():
    P = Piece('vases')
    for x, y, r, h, c, b in ((-0.42, 0.0, 0.26, 0.85, '#b5683a', '#2f6aa0'), (0.05, 0.12, 0.2, 0.62, '#efe2c4', '#c2492a'), (0.42, -0.02, 0.23, 0.72, '#1f9fb0', '#14506a'), (0.02, -0.28, 0.14, 0.36, '#a85a30', None)):
        P.pousse(tr(x, y, h / 2)); jarre(P, r, h, c, 'uni', b, n=18); P.tire()
    return P.ombre(0.4, sol=0)



# ---------------------------------------------------------------- l'atelier du scribe
def table():
    P = Piece('table'); b = nuance('#a86f3e', 0.08, 2)
    P.boite('bois', (-1.7, -0.95, 0.52), (1.7, 0.95, 0.62), b)
    for x in (-1.5, 1.5):
        for y in (-0.78, 0.78): P.tube('bois', [(x * 1.02, y * 1.03, 0), (x, y, 0.53)], [0.06, 0.09], lin('#7d4f2a'), n=8)
    for y in (-0.8, 0.8): P.boite('bois', (-1.5, y - 0.04, 0.4), (1.5, y + 0.04, 0.52), lin('#8a5a30'))
    return P.ombre(0.5, sol=0)


def rouleau(P, a, b, r, ton='#e6cf98', lien=True, n=12):
    a, b = np.array(a, float), np.array(b, float); c = nuance(ton, 0.07, 9)
    P.tube('uni', [a, b], r, c, n=n, bouts=(True, True)); d = unit(b - a)
    for q in ((a, b) if lien else (a,)):
        s = -1 if q is a else 1; P.tube('uni', [q + d * s * 0.002, q + d * s * 0.006], [r * 0.62, r * 0.62], lin(ton) * 0.5, n=n - 2); P.tube('uni', [q + d * s * 0.006, q + d * s * 0.01], [r * 0.4, r * 0.4], lin(ton), n=6)
    if lien: m = (a + b) / 2; P.tube('uni', [m - d * 0.02, m + d * 0.02], r * 1.05, CORN, n=12, bouts=(False, False))


def etagere():
    P = Piece('etagere'); b = nuance('#9a6638', 0.08, 2)
    for x in (-1.3, 1.3): P.boite('bois', (x - 0.05, -0.28, 0), (x + 0.05, 0.28, 2.1), b)
    for z in (0.25, 0.9, 1.55, 2.1): P.boite('bois', (-1.3, -0.28, z - 0.05), (1.3, 0.28, z), b)
    k = 0
    for z in (0.25, 0.9):
        for x in np.arange(-1.12, 1.15, 0.19):
            for e in range(2 if (k * 7) % 5 else 1):
                rouleau(P, (x + 0.09 * (e % 2), -0.27 + 0.05 * _hh(k), z + 0.085 + 0.155 * e), (x + 0.09 * (e % 2), 0.22, z + 0.085 + 0.155 * e), 0.083, ['#e6cf98', '#dcc084', '#efdcae'][k % 3], False, 8)
            k += 1
    for x, r, h, c in ((-0.95, 0.17, 0.44, '#b5683a'), (-0.5, 0.13, 0.34, '#1f9fb0'), (0.75, 0.18, 0.46, '#c9824e'), (1.08, 0.11, 0.3, '#efe2c4')):
        P.pousse(tr(x, 0, 1.55 + h / 2)); jarre(P, r, h, c, 'uni', n=14); P.tire()
    P.boite('bois', (-0.2, -0.2, 1.55), (0.4, 0.15, 1.8), lin('#c08a4c')); P.boite('or', (-0.22, -0.22, 1.76), (0.42, 0.17, 1.82), ORB)
    return P.ombre(0.5, 0.65, sol=0)


def _hh(k): return ((k * 7919) % 13) / 13


def papyrus_roule():
    P = Piece('papyrus_roule'); rouleau(P, (-0.32, 0, 0.09), (0.32, 0, 0.09), 0.09); return P.ombre(0.2, sol=0)


def palette():
    P = Piece('palette')                                                  # la palette du scribe : l'encre noire, l'encre rouge, l'étui des calames
    P.boite('bois', (-0.42, -0.11, 0), (0.42, 0.11, 0.045), lin('#b57c42'))
    for x, c in ((-0.32, NOIR), (-0.15, lin('#b8281c'))): P.cyl('uni', (x, 0), 0.066, 0.066, 0.045, 0.052, c, n=16, haut=c); P.anneau('uni', (x, 0), 0.066, 0.078, 0.045, 0.058, lin('#7d5230'), n=16)
    P.boite('sombre', (-0.02, -0.035, 0.046), (0.38, 0.035, 0.047), lin('#3a2414'))
    for y in (-0.018, 0.012): P.tube('uni', [(0.0, y, 0.057), (0.36, y, 0.057)], [0.012, 0.009], lin('#d3b06a'), n=6)
    return P.ombre(0.15, sol=0)


def calame():
    P = Piece('calame'); P.tube('uni', [(-0.34, 0, 0.03), (0.2, 0, 0.03), (0.34, 0, 0.024)], [0.024, 0.024, 0.008], lin('#cfa95c'), n=8); P.tube('uni', [(0.27, 0, 0.027), (0.35, 0, 0.022)], [0.02, 0.009], NOIR, n=8)
    return P


def godet():
    P = Piece('godet'); P.cyl('uni', (0, 0), 0.1, 0.16, 0, 0.17, nuance('#1f9fb0', 0.1, 9), n=18); P.cyl('uni', (0, 0), 0.15, 0.13, 0.17, 0.13, lin('#14506a'), n=18, haut=lin('#7fc4dc')); return P.ombre(0.2, sol=0)


def rosette():
    P = Piece('rosette')                                                  # la pierre : le haut gauche, le coin droit et le bas droit sont cassés
    c = [(-0.56, 0.0), (0.42, 0.0), (0.55, 0.13), (0.57, 0.86), (0.44, 1.12), (0.12, 1.19), (-0.2, 1.04), (-0.55, 0.94)]
    h = nuance('#5a5a62', 0.1, 6); n = len(c); y0, y1 = -0.14, 0.14; b = 0.02
    cen = np.mean(np.array(c), axis=0); d = [tuple(np.array(p) + unit(cen - np.array(p)) * b) for p in c]
    P.poly('granit', [(x, y0, z) for x, z in d], h, -Y); P.poly('granit', [(x, y1, z) for x, z in c], h, Y)
    for i in range(n):
        j = (i + 1) % n; u = (c[j][1] - c[i][1], 0, -(c[j][0] - c[i][0]))
        P.poly('granit', [(c[i][0], y0 + b, c[i][1]), (c[j][0], y0 + b, c[j][1]), (c[j][0], y1, c[j][1]), (c[i][0], y1, c[i][1])], lin('#6a6460'), u)
        P.poly('granit', [(d[i][0], y0, d[i][1]), (d[j][0], y0, d[j][1]), (c[j][0], y0 + b, c[j][1]), (c[i][0], y0 + b, c[i][1])], lin('#6a6460'), (u[0], -1, u[2]))
    P.boite('bois', (-0.75, -0.3, -0.12), (0.75, 0.3, 0.0), lin('#7d5230'))
    return P.ombre(0.4, 0.5)


# ---------------------------------------------------------------- ce que l'on trouve en fouillant (posé à plat, une trentaine de centimètres)
def trouvailles():
    l = []
    P = Piece('t_pot'); P.pousse(tr(0, 0, 0.13), rx(1.25)); jarre(P, 0.15, 0.36, '#b5683a', 'uni', '#2f6aa0', n=16); P.tire(); l.append(P)
    P = Piece('t_scarabee'); c = nuance('#1c8fa6', 0.1, 12)
    P.boule('uni', (0, 0.03, 0.03), (0.15, 0.17, 0.12), c, n=18, m=10, z0=-0.2); P.boule('uni', (0, -0.15, 0.03), (0.12, 0.085, 0.085), lin('#177a90'), n=14, m=8, z0=-0.3); P.boule('uni', (0, -0.235, 0.025), (0.08, 0.055, 0.05), lin('#12657a'), n=12, m=6)
    P.tube('uni', [(0, -0.09, 0.105), (0, 0.05, 0.153), (0, 0.19, 0.075)], 0.007, lin('#0d4a5a'), n=5)
    for s in (-1, 1):
        for y, dy in ((-0.13, -0.12), (0.02, 0.02), (0.13, 0.14)): P.tube('uni', [(s * 0.1, y, 0.03), (s * 0.2, y + dy * 0.4, 0.035), (s * 0.22, y + dy, 0.012)], [0.02, 0.016, 0.01], lin('#12657a'), n=6)
    l.append(P)
    P = Piece('t_collier')
    for r, cc in ((0.13, TURQ), (0.175, CORN), (0.22, LAPIS)):
        n = int(r * 110)
        for i in range(n):
            a = 0.55 + (TAU - 1.1) * i / (n - 1) - math.pi / 2 + math.pi; P.boule('uni', (r * math.cos(a - math.pi / 2 - math.pi / 2), r * math.sin(a - math.pi), 0.022), 0.0235, cc if i % 3 else ORB, n=6, m=4)
    l.append(P)
    P = Piece('t_ankh'); g = ORB
    P.tube('or', [(0.075 * math.cos(a), 0.12 + 0.105 * math.sin(a), 0.03) for a in np.linspace(-math.pi / 2, 1.5 * math.pi, 19)], 0.027, g, n=8, bouts=(False, False)); P.tube('or', [(0, 0.02, 0.03), (0, -0.25, 0.03)], [0.026, 0.036], g, n=8); P.tube('or', [(-0.14, -0.01, 0.03), (0, -0.01, 0.03), (0.14, -0.01, 0.03)], [0.036, 0.024, 0.036], g, n=8); l.append(P)
    P = Piece('t_hippo')                                                  # la petite figurine de faïence bleue, avec ses lotus peints
    def f(T):
        T.boule('p', (0, 0.03, 0.12), (0.09, 0.17, 0.09), FAIENCE); T.boule('p', (0, -0.14, 0.13), (0.07, 0.09, 0.07), FAIENCE); T.boule('p', (0, -0.22, 0.11), (0.066, 0.06, 0.055), FAIENCE)
        for s in (-1, 1):
            T.boule('p', (s * 0.045, -0.12, 0.2), (0.016, 0.016, 0.02), FAIENCE)
            for y in (-0.07, 0.13): T.tube('p', [(s * 0.055, y, 0.1), (s * 0.057, y, 0.012)], [0.036, 0.034], FAIENCE, n=8)
    P.organique('uni', f, nuance('#1f9fc0', 0.1, 12), voxel=0.011, lisse=4, tris=900)
    for s in (-1, 1): P.boule('uni', (s * 0.052, -0.175, 0.165), 0.011, NOIR, n=6, m=5); P.tube('uni', [(s * 0.083, -0.03, 0.09), (s * 0.09, 0.02, 0.15), (s * 0.075, 0.07, 0.18)], 0.004, NOIR, n=4)
    l.append(P)
    P = Piece('t_lampe'); P.boule('uni', (0, 0.02, 0.045), (0.15, 0.17, 0.06), nuance('#b5683a', 0.1, 9), n=16, m=8); P.tube('uni', [(0, -0.12, 0.05), (0, -0.24, 0.06)], [0.05, 0.035], lin('#a85a30'), n=8); P.cyl('uni', (0, 0.02), 0.09, 0.06, 0.1, 0.075, lin('#5a2f18'), n=14, haut=lin('#3a2010')); P.boule('uni', (0, -0.25, 0.06), 0.02, NOIR, n=6, m=5); l.append(P)
    P = Piece('t_sandale')                                                # une sandale de papyrus tressé
    for i in range(12):
        y = -0.24 + i * 0.042; w = 0.07 + 0.03 * math.sin(i / 11 * math.pi) + (0.012 if i < 5 else 0); P.boite('uni', (-w, y, 0.0), (w, y + 0.04, 0.03), lin('#cfae62') * (1 if i % 2 else 0.8))
    P.tube('uni', [(-0.075, 0.03, 0.03), (-0.03, -0.09, 0.09), (0.0, -0.16, 0.035)], 0.011, lin('#8a6a34'), n=6); P.tube('uni', [(0.075, 0.03, 0.03), (0.03, -0.09, 0.09), (0.0, -0.16, 0.035)], 0.011, lin('#8a6a34'), n=6); l.append(P)
    P = Piece('t_jouet')                                                  # un petit cheval de bois sur roulettes
    b = nuance('#a8703c', 0.12, 8)
    P.boite('bois', (-0.06, -0.17, 0.05), (0.06, 0.17, 0.075), lin('#8a5a30'))
    for s in (-1, 1):
        for y in (-0.12, 0.12): P.pousse(tr(s * 0.075, y, 0.045), ry(math.pi / 2)); P.cyl('uni', (0, 0), 0.045, 0.045, -0.015, 0.015, lin('#6a4020'), n=12, haut=lin('#c08a4c'), bas=lin('#c08a4c')); P.tire()
    P.tube('uni', [(0, 0.1, 0.17), (0, -0.07, 0.175)], [0.045, 0.043], b, n=10); P.tube('uni', [(0, -0.06, 0.19), (0, -0.13, 0.28), (0, -0.2, 0.26)], [0.04, 0.033, 0.02], b, n=8)
    for s in (-1, 1):
        for y in (-0.08, 0.09): P.tube('uni', [(s * 0.025, y, 0.16), (s * 0.03, y, 0.07)], 0.015, b, n=6)
    P.tube('uni', [(0, 0.14, 0.18), (0, 0.18, 0.1)], [0.012, 0.018], NOIR, n=6); l.append(P)
    P = Piece('pinceau'); P.tube('bois', [(0, 0.55, 0.0), (0, 0.12, 0.0)], [0.028, 0.034], lin('#b5713a'), n=8); P.tube('uni', [(0, 0.12, 0), (0, 0.04, 0)], [0.06, 0.066], lin('#8a8f96'), n=12, aplat=0.5, cote=X); P.tube('uni', [(0, 0.04, 0), (0, -0.08, 0), (0, -0.16, 0)], [0.066, 0.09, 0.075], lin('#efe0bd'), n=12, aplat=0.5, cote=X); l.append(P)
    for P in l: P.ombre(0.16, 0.55)
    return l


if __name__ == '__main__':
    vide()
    l = [horus(), bastet(), anubis(), thot(), sobek(), osiris(), sarcophage(), coffre(), lampe(), vases(), table(), etagere(), papyrus_roule(), palette(), calame(), godet(), rosette()] + trouvailles()
    exporte(os.path.join(ICI, '..', 'modeles', 'objets.glb'), l)
