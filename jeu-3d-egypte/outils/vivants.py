# Les habitants et les animaux du Nil :   python3 outils/vivants.py  ->  modeles/vivants.glb
import os, sys, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from atelier import *

ICI = os.path.dirname(os.path.abspath(__file__))
P1, P2, P3 = lin('#a8673e'), lin('#8a5030'), lin('#bb7a4c')
LIN, OR, NOIR, BLANC = lin('#f3ead6'), lin('#dba42c'), lin('#1d1717'), lin('#fbf7ee')
LAPIS, TURQ, CORN = lin('#1f4fa8'), lin('#2aa59a'), lin('#c2492a')
R_TETE = 0.205


def corps(P, J, peau, tris=1500, large=1.0, tete=True):
    """Le corps d'une seule peau : J donne le bassin, le cou, la tête, les coudes, mains, genoux et pieds (g = droite de l'image)."""
    J = {k: np.asarray(v, float) for k, v in J.items()}
    def f(T):
        b, c, t = J['bassin'], J['cou'], J['tete']
        m = (b + c) / 2 + np.asarray(J.get('dos', (0, 0, 0)))
        T.tube('p', [b, m, m + (c - m) * 0.62, c], [0.135 * large, 0.128 * large, 0.165 * large, 0.07], P1, n=14, aplat=0.72, cote=X)
        T.boule('p', b, (0.15 * large, 0.115, 0.11), P1, n=14, m=8)
        T.tube('p', [c + (c - m) * -0.1, t if tete else c + (t - c) * 0.6], [0.072, 0.066], P1, n=10)
        if tete: T.boule('p', t, (R_TETE * 0.96, R_TETE * 0.96, R_TETE * 1.06), P1, n=18, m=12)
        if tete: T.boule('p', t + (0, -0.07, -0.085), (0.125, 0.125, 0.115), P1, n=14, m=10)          # la mâchoire
        ax = unit(c - b); ep = c - ax * 0.075
        for s, k in ((-1, 'g'), (1, 'd')):
            e = ep + np.array([s * 0.185 * large, 0, 0])
            T.boule('p', e, 0.072, P1, n=10, m=8)
            T.tube('p', [ep + np.array([s * 0.08, 0, 0.01]), e, J['coude_' + k], J['main_' + k]], [0.07, 0.062, 0.047, 0.036], P1, n=10)
            T.boule('p', J['main_' + k], (0.05, 0.05, 0.055), P1, n=10, m=8)
            h = b + np.array([s * 0.085, 0, -0.03])
            T.tube('p', [h, J['genou_' + k], J['pied_' + k] + np.array([0, 0.03, 0.05])], [0.092, 0.066, 0.046], P1, n=10)
            q = J['pied_' + k]; d = np.asarray(J.get('sens_' + k, (0, -1, 0)), float)
            T.tube('p', [q + np.array([0, 0, 0.015]) - d * 0.04, q + d * 0.07 + np.array([0, 0, 0.005]), q + d * 0.16 + np.array([0, 0, -0.01])], [0.048, 0.046, 0.032], P1, n=8)
    P.organique('perso', f, nuance(peau, 0.05, 6), voxel=0.019, lisse=5, tris=tris)


def visage(P, t, peau, cheveux='court', pitch=0.0, yaw=0.0, sourcils=True, simple=False):
    """Yeux soulignés de khôl, nez, sourire, cheveux ; la tête est centrée en t. simple : pour les foules."""
    if simple:
        vraie = P.boule; P.boule = lambda mat, c, r, col, n=12, m=8, **k: vraie(mat, c, r, col, n=max(5, int(n * 0.6)), m=max(4, int(m * 0.6)), **k)
        visage(P, t, peau, cheveux, pitch, yaw, sourcils); del P.boule; return
    P.pousse(tr(*t), rz(yaw), rx(pitch))
    r = R_TETE
    for s in (-1, 1):
        P.boule('perso', (s * 0.078, -r * 0.875, 0.012), (0.046, 0.018, 0.027), NOIR, n=10, m=6)                 # le khôl
        P.tube('perso', [(s * 0.1, -r * 0.84, 0.012), (s * 0.158, -r * 0.62, 0.02)], [0.012, 0.004], NOIR, n=5)
        P.boule('perso', (s * 0.076, -r * 0.925, 0.012), (0.034, 0.014, 0.021), BLANC, n=10, m=6)
        P.boule('perso', (s * 0.072, -r * 0.97, 0.012), (0.017, 0.01, 0.019), lin('#3a1d10'), n=8, m=6)
        P.boule('perso', (s * 0.066, -r * 1.0, 0.02), 0.0055, BLANC, n=5, m=4)
        if sourcils: P.tube('perso', [(s * 0.035, -r * 0.93, 0.058), (s * 0.085, -r * 0.88, 0.07), (s * 0.13, -r * 0.74, 0.056)], [0.005, 0.009, 0.004], NOIR, n=5)
        P.boule('perso', (s * 0.2, 0.005, -0.01), (0.022, 0.034, 0.045), peau * 0.92, n=8, m=6)
    P.boule('perso', (0, -r * 0.985, -0.026), (0.022, 0.028, 0.024), peau * 0.97, n=8, m=6)
    P.tube('perso', [(-0.052, -r * 0.92, -0.082), (0, -r * 1.0, -0.1), (0.052, -r * 0.92, -0.082)], [0.004, 0.011, 0.004], lin('#6d2a20'), n=6)
    if cheveux == 'court':
        P.boule('perso', (0, 0.018, 0.022), (r * 1.06, r * 1.04, r * 1.13), NOIR, n=18, m=9, z0=0.12)
        P.boule('perso', (0, 0.05, 0.0), (r * 1.05, r * 0.95, r * 1.1), NOIR, n=16, m=8, z0=-0.62, z1=0.5)
    if cheveux == 'long':
        P.boule('perso', (0, 0.018, 0.022), (r * 1.1, r * 1.05, r * 1.15), NOIR, n=18, m=9, z0=0.2)
        P.boule('perso', (0, 0.065, -0.03), (r * 1.12, r * 0.86, r * 1.25), NOIR, n=16, m=9, z0=-0.8, z1=0.6)
        for s in (-1, 1):
            P.tube('perso', [(s * 0.17, -0.03, 0.09), (s * 0.205, -0.05, -0.06), (s * 0.18, -0.08, -0.24)], [0.05, 0.058, 0.04], NOIR, n=8)
    P.tire()


def pagne(P, b, bas, haut=0.12, large=0.27, col=LIN, plis=18, avant=0.0, n=36):
    """Un pagne de lin plissé, de la taille (b) jusqu'au bas (z)."""
    b = np.asarray(b, float)
    def anneau(z, r, dy=0.0, onde=0.0):
        return [(b[0] + r * (1 + onde * math.cos(plis * TAU * i / n)) * math.cos(TAU * i / n), b[1] + dy + r * 0.78 * (1 + onde * math.cos(plis * TAU * i / n)) * math.sin(TAU * i / n), z) for i in range(n)]
    zs = [b[2] + haut, b[2] + haut - 0.03, b[2] - 0.05, (b[2] + bas) / 2, bas]
    A = [anneau(zs[0], 0.15), anneau(zs[1], 0.157), anneau(zs[2], 0.2, avant * 0.3, 0.012), anneau(zs[3], large * 0.92, avant * 0.6, 0.02), anneau(zs[4], large, avant, 0.03)]
    for j in range(4):
        for i in range(n):
            k = (i + 1) % n
            a0, a1 = TAU * i / n, TAU * k / n
            c = col * (1.0 if i % 2 else 0.86) if j else col * 0.97
            P.poly('perso', [A[j + 1][i], A[j + 1][k], A[j][k], A[j][i]], c, lisses=[(math.cos(a), math.sin(a), 0.25) for a in (a0, a1, a1, a0)], n=(math.cos(a0), math.sin(a0), 0.1))
    P.poly('perso', [tuple(np.array(p) + (0, 0, 0.004)) for p in A[4]], col * 0.45, -Z)


def collier(P, c, pitch=0.0, k=1.0):
    """Le large collier de perles des Égyptiens : des rangs de couleurs."""
    P.pousse(tr(*c), rx(pitch))
    rangs = [(0.075, OR), (0.1, LAPIS), (0.125, TURQ), (0.15, CORN), (0.172, OR), (0.19, LAPIS)]
    n = 24
    for j in range(len(rangs) - 1):
        r0, r1 = rangs[j][0] * k, rangs[j + 1][0] * k
        h0, h1 = 0.018 - r0 * 0.55, 0.018 - r1 * 0.62
        for i in range(n):
            a, b = TAU * i / n, TAU * (i + 1) / n
            q = [(r0 * math.cos(a), r0 * math.sin(a) * .85, h0), (r0 * math.cos(b), r0 * math.sin(b) * .85, h0), (r1 * math.cos(b), r1 * math.sin(b) * .85, h1), (r1 * math.cos(a), r1 * math.sin(a) * .85, h1)]
            P.poly('perso', q, rangs[j][1], n=(math.cos(a), math.sin(a), 1.2), lisses=[unit((math.cos(x), math.sin(x), 1.3)) for x in (a, b, b, a)])
    P.tire()


DEBOUT = dict(bassin=(0, 0, 0.8), cou=(0, 0, 1.27), tete=(0, -0.015, 1.5), coude_g=(-0.25, 0.02, 0.98), main_g=(-0.27, -0.06, 0.74), coude_d=(0.25, 0.02, 0.98), main_d=(0.27, -0.06, 0.74),
              genou_g=(-0.095, -0.015, 0.43), pied_g=(-0.1, 0.0, 0.05), genou_d=(0.095, -0.015, 0.43), pied_d=(0.1, 0.0, 0.05))


def tireur():
    P = Piece('tireur')
    J = dict(bassin=(0, 0.1, 0.8), cou=(0, -0.33, 1.13), tete=(0, -0.47, 1.31), dos=(0, -0.03, 0.05), coude_g=(-0.27, -0.28, 0.9), main_g=(-0.07, -0.5, 0.98), coude_d=(0.29, -0.2, 0.86), main_d=(0.08, -0.38, 0.92),
             genou_g=(-0.1, -0.27, 0.52), pied_g=(-0.11, -0.3, 0.05), genou_d=(0.1, 0.36, 0.45), pied_d=(0.11, 0.62, 0.09), sens_d=(0, -0.85, -0.45))
    corps(P, J, P1, tris=800); visage(P, J['tete'], P1, pitch=0.12, simple=True)
    P.pousse(tr(0, 0.1, 0.8), rx(-0.35), tr(0, -0.1, -0.8)); pagne(P, (0, 0.1, 0.8), 0.45, large=0.29, avant=0.02, n=20, plis=10); P.tire()
    P.tube('perso', [(-0.07, -0.56, 0.99), (0.08, -0.36, 0.93), (0.16, 0.1, 0.92), (0.12, 0.62, 0.84)], 0.021, lin('#c4a468'), n=6)      # la corde
    return P.ombre(0.4, sol=0)


def verseur():
    P = Piece('verseur')
    J = dict(DEBOUT, cou=(0, -0.08, 1.25), tete=(0, -0.13, 1.47), coude_g=(-0.29, -0.14, 1.0), main_g=(-0.14, -0.4, 0.97), coude_d=(0.29, -0.14, 1.02), main_d=(0.14, -0.38, 1.06))
    corps(P, J, P2); visage(P, J['tete'], P2, pitch=0.25); pagne(P, (0, 0, 0.8), 0.42)
    P.pousse(tr(0, -0.47, 1.05), rx(1.85))
    jarre(P, 0.17, 0.42, '#b5683a')
    P.tire()
    return P.ombre(0.4, sol=0)


def jarre(P, r, h, col, mat='perso', bande=None, n=16):
    """Une jarre : le profil tourne autour de son axe ; elle part de z = -h/2."""
    prof = [(0.0, 0.0), (0.45, 0.03), (0.82, 0.25), (1.0, 0.5), (0.9, 0.72), (0.52, 0.86), (0.46, 0.93), (0.6, 1.0)]
    c = nuance(col, 0.1, 5)
    for j in range(len(prof) - 1):
        (r0, z0), (r1, z1) = prof[j], prof[j + 1]
        cc = lin(bande) if bande and j == 3 else c
        P.cyl(mat, (0, 0), r * r0, r * r1, h * (z0 - 0.5), h * (z1 - 0.5), cc, n=n)
    P.cyl(mat, (0, 0), r * 0.6, r * 0.3, h * 0.5, h * 0.44, lin('#3a2015'), n=n)


def porteur():
    P = Piece('porteur')
    J = dict(DEBOUT, coude_g=(-0.33, -0.02, 1.3), main_g=(-0.2, -0.05, 1.68), coude_d=(0.33, -0.02, 1.3), main_d=(0.2, -0.05, 1.68),
             genou_g=(-0.1, -0.14, 0.45), pied_g=(-0.1, -0.16, 0.05), genou_d=(0.1, 0.02, 0.43), pied_d=(0.1, 0.16, 0.06))
    corps(P, J, P3, tris=900); visage(P, J['tete'], P3, simple=True); pagne(P, (0, 0, 0.8), 0.42)
    vannerie = lambda p: lin('#c79a55') * (0.8 + 0.4 * ((int(p[2] * 60) + int(math.atan2(p[1], p[0]) * 9)) % 2))
    P.cyl('perso', (0, 0), 0.2, 0.3, 1.72, 1.92, vannerie, n=20, rangs=4, bas=lin('#8a6432'))
    for i in range(9):
        a = i * 2.4; q = 0.05 + 0.02 * i
        P.boule('perso', (q * math.cos(a), q * math.sin(a), 1.93 + 0.05 * (1 - i / 9)), (0.085, 0.085, 0.05), nuance('#c98a3d', 0.15, 9), n=8, m=6)      # des pains
    return P.ombre(0.4, sol=0)


def boulangere():
    P = Piece('boulangere')
    J = dict(DEBOUT, coude_g=(-0.25, -0.1, 0.99), main_g=(-0.19, -0.36, 1.0), coude_d=(0.25, -0.1, 0.99), main_d=(0.19, -0.36, 1.0))
    corps(P, J, P3, large=0.9); visage(P, J['tete'], P3, 'long')
    # la longue robe de lin à bretelles
    P.organique('perso', lambda T: T.tube('p', [(0, 0, 0.12), (0, 0, 0.5), (0, 0, 0.78), (0, 0, 0.95), (0, 0, 1.1)], [0.2, 0.198, 0.2, 0.158, 0.168], LIN, n=20, aplat=0.86, cote=X), lambda p: LIN * (0.95 + 0.05 * math.cos(math.atan2(p[1], p[0]) * 14)), voxel=0.025, lisse=3, tris=420)
    for s in (-1, 1): P.tube('perso', [(s * 0.07, -0.13, 1.08), (s * 0.095, -0.03, 1.235), (s * 0.07, 0.12, 1.08)], 0.026, LIN, n=6)
    collier(P, (0, -0.005, 1.255), 0.08, 0.85)
    P.boite('perso', (-0.27, -0.56, 0.99), (0.27, -0.24, 1.02), lin('#8a6236'))
    for i, (x, y) in enumerate([(-0.15, -0.46), (0.02, -0.47), (0.18, -0.45), (-0.08, -0.33), (0.1, -0.33)]):
        P.boule('perso', (x, y, 1.05), (0.085, 0.07, 0.05), nuance('#cf9145', 0.15, 9), n=10, m=6)
    return P.ombre(0.4, sol=0)


def scribe():
    P = Piece('scribe')
    J = dict(bassin=(0, 0.05, 0.16), cou=(0, -0.05, 0.66), tete=(0, -0.11, 0.88), coude_g=(-0.27, -0.12, 0.4), main_g=(-0.2, -0.36, 0.33), coude_d=(0.28, -0.1, 0.42), main_d=(0.1, -0.4, 0.38),
             genou_g=(-0.43, -0.2, 0.15), pied_g=(0.12, -0.36, 0.06), genou_d=(0.43, -0.2, 0.15), pied_d=(-0.12, -0.3, 0.06), sens_g=(1, 0, 0), sens_d=(-1, 0, 0))
    corps(P, J, P3); visage(P, J['tete'], P3, 'long', pitch=0.22)
    P.organique('perso', lambda T: (T.boule('p', (0, -0.1, 0.14), (0.42, 0.24, 0.12), LIN), T.boule('p', (0, 0.05, 0.2), (0.19, 0.16, 0.12), LIN), T.tube('p', [(-0.1, 0.02, 0.17), (-0.4, -0.18, 0.15)], [0.14, 0.13], LIN), T.tube('p', [(0.1, 0.02, 0.17), (0.4, -0.18, 0.15)], [0.14, 0.13], LIN)), lambda p: LIN * (0.9 + 0.1 * math.cos(p[0] * 90)), voxel=0.022, lisse=5, tris=700)
    # le papyrus sur les genoux : les Égyptiens s'en servaient de table
    pap = nuance('#e6cf98', 0.06, 14); n = 8
    P.pousse(tr(0, -0.3, 0.285), rx(-0.12))
    P.boite('perso', (-0.24, -0.12, 0), (0.2, 0.12, 0.007), pap)
    P.tube('perso', [(-0.25, -0.125, 0.02), (-0.25, 0.125, 0.02)], 0.028, pap, n=10); P.tube('perso', [(0.21, -0.125, 0.015), (0.21, 0.125, 0.015)], 0.02, pap, n=10)
    for j in range(5):
        for i in range(7 - j):
            P.boite('perso', (-0.19 + i * 0.05, 0.08 - j * 0.042, 0.007), (-0.19 + i * 0.05 + 0.018 + 0.014 * ((i * 3 + j) % 3) / 2, 0.095 - j * 0.042, 0.0085), NOIR if i else CORN, sans='z-')
    P.tire()
    P.tube('perso', [(0.09, -0.43, 0.29), (0.13, -0.37, 0.47)], [0.004, 0.009], lin('#7a5a2c'), n=6)                     # le calame
    collier(P, (0, -0.06, 0.645), 0.12, 0.85)
    return P.ombre(0.3, sol=0)


def nemes(P, t, k=1.0, raye=True, mat='perso', c1=None, c2=None, uraeus=True, c0=None):
    """La coiffe rayée des pharaons : la calotte, les deux pans sur la poitrine, la queue dans le dos."""
    c1 = OR if c1 is None else c1; c2 = LAPIS if c2 is None else c2; r = R_TETE
    P.pousse(tr(*t), ech(k))
    raies = (lambda p: c1) if not raye else None
    inv = np.linalg.inv(P.M)
    def loc(p): return (inv @ np.array([p[0], p[1], p[2], 1.0]))[:3]
    def ry_(p):
        q = loc(p); return c2 if raye and math.sin((q[2] * 1.0 + abs(q[1]) * 0.25) * 125) > 0.25 else c1
    # calotte et ailes : un profil qui s'élargit derrière les oreilles
    prof = [(0.262, 0.02, 0.0), (0.262, 0.02, 0.0)]
    n = 26; m = 20
    def pt(i, j):       # j : du haut (0) au bas (m) ; i : tour de l'arrière, d'une joue à l'autre
        v = j / m; a = -0.22 + (math.pi + 0.44) * i / n                     # de la tempe droite à la tempe gauche par l'arrière
        z = 0.235 - 0.44 * v
        dome = math.sqrt(max(0.0, 1 - max(0.0, (z - 0.02) / 0.225) ** 2))
        aile = doux((v - 0.35) / 0.65)
        rx_ = (0.226 + 0.085 * aile) * dome; ry__ = (0.224 + 0.015 * aile) * dome
        return np.array([rx_ * math.cos(a), 0.02 + ry__ * math.sin(a) * (1 if math.sin(a) > 0 else 1.5), z])
    G = [[pt(i, j) for i in range(n + 1)] for j in range(m + 1)]
    for j in range(m):
        for i in range(n):
            q = [G[j + 1][i], G[j + 1][i + 1], G[j][i + 1], G[j][i]]
            if j == 0: q = q[:3]
            c = sum(q) / len(q)
            P.poly(mat, q, c2 if raye and j % 2 else (c1 * 0.86 if j % 2 else c1), n=unit((c[0], c[1], c[2] + 0.02)), lisses=[unit((x[0], x[1] - 0.01, max(0, x[2]) * 0.9 + 0.01)) for x in q])
            P.poly(mat, [x * 0.985 for x in q], c1 * 0.5, n=-unit((c[0], c[1], c[2] + 0.02)))
    # le dessus du front : un bandeau d'or
    front = [(0.07, 0.216), (0.108, 0.217)] + [(0.108 + 0.022 * k, 0.217 * math.sqrt(max(0, 1 - (0.022 * k / 0.133) ** 2))) for k in range(1, 7)] + [(0.243, 0.0)]
    for i in range(14):
        a0, a1 = math.pi - 0.1 + (math.pi + 0.2) * i / 14, math.pi - 0.1 + (math.pi + 0.2) * (i + 1) / 14
        for k in range(len(front) - 1):
            (z0, r0), (z1, r1) = front[k], front[k + 1]
            q = [(r * 1.04 * math.cos(a), 0.02 + r * 1.02 * math.sin(a), z) for a, r, z in ((a0, r0, z0), (a1, r0, z0), (a1, r1, z1), (a0, r1, z1))]
            if r1 == 0: q = q[:3]
            P.poly(mat, q, c1 if k % 2 == 0 else (c2 if raye else c1 * 0.86), lisses=[unit((x[0], x[1] - 0.02, max(0.01, (x[2] - 0.08)) * 1.6)) for x in q], n=unit((math.cos(a0), math.sin(a0), 0.6)))
    # les deux pans, devant les épaules
    for s in (-1, 1):
        for j in range(9):
            z0, z1 = -0.19 - j * 0.032, -0.19 - (j + 1) * 0.032
            y0, y1 = -0.095 - 0.05 * doux(j / 5), -0.095 - 0.05 * doux((j + 1) / 5)
            w = 0.05
            P.boite(mat, (s * 0.135 - w, min(y0, y1) - 0.016, z1), (s * 0.135 + w, max(y0, y1) + 0.03, z0), c1 if j % 2 else (c2 if raye else c1 * 0.88))
    P.tube(mat, [(0, 0.2, -0.17), (0, 0.24, -0.3), (0, 0.2, -0.52)], [0.075, 0.055, 0.032], ry_, n=10)
    if uraeus:
        P.tube(mat, [(0, -0.2, 0.1), (0, -0.235, 0.15), (0, -0.215, 0.2), (0, -0.25, 0.235)], [0.012, 0.024, 0.026, 0.01], OR if raye else c1, n=8)
    P.tire()


def pharaon():
    P = Piece('pharaon')
    J = dict(DEBOUT, coude_g=(-0.27, -0.04, 0.98), main_g=(0.07, -0.2, 1.09), coude_d=(0.27, -0.04, 0.98), main_d=(-0.07, -0.23, 1.06), genou_g=(-0.095, -0.1, 0.43), pied_g=(-0.1, -0.12, 0.05))
    corps(P, J, P1); visage(P, J['tete'], P1, None); nemes(P, J['tete'])
    pagne(P, (0, 0, 0.8), 0.38, large=0.29)
    # la ceinture et son devantier d'or et de lapis
    P.tube('perso', [(0, 0, 0.86), (0, 0, 0.92)], [0.172, 0.166], OR, n=20, aplat=0.8, cote=X, bouts=(False, False))
    for j in range(7):
        z = 0.86 - j * 0.063; w = 0.045 + j * 0.006; y = -0.142 - 0.012 * j
        P.boite('perso', (-w, y - 0.03, z - 0.06), (w, y + 0.03, z), [OR, LAPIS, OR, CORN][j % 4])
    collier(P, (0, -0.01, 1.255), 0.1, 1.05)
    # la fausse barbe, les bracelets
    t = np.array(J['tete']); P.tube('perso', [t + (0, -0.175, -0.17), t + (0, -0.2, -0.31), t + (0, -0.23, -0.35)], [0.026, 0.034, 0.024], LAPIS * 0.7, n=8)
    for s in (-1, 1): P.tube('perso', [(s * 0.235, -0.025, 1.08), (s * 0.248, -0.028, 1.045)], 0.062, OR, n=10)
    # la crosse et le fléau, signes du roi
    P.tube('perso', [(0.09, -0.27, 0.92), (-0.02, -0.27, 1.12), (-0.13, -0.26, 1.33), (-0.19, -0.26, 1.4), (-0.25, -0.26, 1.37), (-0.25, -0.26, 1.31)], 0.017, OR, n=8)
    P.tube('perso', [(-0.09, -0.29, 0.9), (0.02, -0.29, 1.1), (0.15, -0.27, 1.36)], 0.015, LAPIS, n=8)
    for d in (-0.03, 0.01, 0.05): P.tube('perso', [(0.15, -0.27, 1.36), (0.21 + d, -0.27, 1.32), (0.24 + d, -0.25, 1.12)], [0.008, 0.012, 0.016], OR, n=6)
    for k in ('g', 'd'):
        q = np.array(J['pied_' + k]); P.boite('perso', q + (-0.055, -0.19, -0.05), q + (0.055, 0.06, -0.03), OR)
    return P.ombre(0.4, sol=0)


def archeologue():
    P = Piece('archeologue')
    peau, chem, pant = lin('#d9a078'), nuance('#5f8fae', 0.06, 8), nuance('#a98c5e', 0.06, 8)
    J = dict(DEBOUT, coude_g=(-0.27, -0.05, 0.99), main_g=(-0.25, -0.3, 1.02), coude_d=(0.28, 0.0, 0.97), main_d=(0.29, -0.2, 0.83))
    corps(P, J, peau); visage(P, J['tete'], peau, 'long')
    def haut_(T):
        T.tube('p', [(0, 0, 0.74), (0, 0, 0.92), (0, 0, 1.1), (0, 0, 1.2), (0, 0, 1.27)], [0.185, 0.175, 0.2, 0.17, 0.09], chem, n=16, aplat=0.82, cote=X)
        for s in (-1, 1): T.tube('p', [(s * 0.1, 0, 1.2), (s * 0.19, 0, 1.18), (s * 0.255, -0.02, 1.04)], [0.09, 0.098, 0.082], chem, n=12)
    def bas_(T):
        T.boule('p', (0, 0, 0.8), (0.185, 0.145, 0.13), pant)
        for s in (-1, 1): T.tube('p', [(s * 0.085, 0, 0.78), (s * 0.095, -0.015, 0.43), (s * 0.1, 0.03, 0.12)], [0.118, 0.092, 0.085], pant, n=12)
    P.organique('perso', haut_, chem, voxel=0.02, lisse=4, tris=900); P.organique('perso', bas_, pant, voxel=0.02, lisse=4, tris=700)
    for s in (-1, 1):
        P.tube('perso', [(s * 0.1, 0.05, 0.055), (s * 0.1, -0.08, 0.06), (s * 0.1, -0.17, 0.045)], [0.062, 0.062, 0.045], lin('#5a3a24'), n=8)
    P.tube('perso', [(0, 0, 0.83), (0, 0, 0.88)], 0.19, lin('#5a3a24'), n=16, aplat=0.8, cote=X)
    P.tube('perso', [(0, 0, 1.24), (0, -0.01, 1.29)], [0.105, 0.085], CORN, n=12); P.tube('perso', [(0, -0.11, 1.24), (0.01, -0.175, 1.12)], [0.045, 0.012], CORN, n=6)
    t = np.array(J['tete']); beige = nuance('#e2cb97', 0.05, 9)
    P.cyl('perso', (t[0], t[1] + 0.02), 0.37, 0.35, t[2] + 0.1, t[2] + 0.125, beige, n=22, haut=beige, bas=lin('#a58c58'))
    P.cyl('perso', (t[0], t[1] + 0.02), 0.222, 0.19, t[2] + 0.12, t[2] + 0.26, beige, n=22, haut=beige)
    P.cyl('perso', (t[0], t[1] + 0.02), 0.226, 0.219, t[2] + 0.122, t[2] + 0.16, lin('#6b4327'), n=22)
    # la lampe à huile dans une main, le pinceau dans l'autre
    P.pousse(tr(-0.25, -0.36, 1.05)); P.boule('perso', (0, 0, 0.02), (0.085, 0.085, 0.05), lin('#b5683a'), n=12, m=6); P.boule('feu', (0, 0, 0.11), (0.024, 0.024, 0.055), lin('#ffd98a'), n=8, m=6); P.tire()
    P.tube('perso', [(0.29, -0.13, 0.84), (0.29, -0.33, 0.8)], 0.014, lin('#9a6a3a'), n=6); P.tube('perso', [(0.29, -0.33, 0.8), (0.29, -0.43, 0.775)], [0.028, 0.034], lin('#efe2c4'), n=8)
    return P.ombre(0.4, sol=0)


# ---------------------------------------------------------------- les animaux
def crocodile():
    P = Piece('crocodile')
    dos, ventre = lin('#5d6b34'), lin('#c9bd84')
    def f(T):
        T.tube('p', [(0, -1.05, 0.3), (0, -0.5, 0.33), (0, 0.2, 0.34), (0, 0.9, 0.3), (0.1, 1.7, 0.2), (0.32, 2.4, 0.12), (0.62, 2.95, 0.08)], [0.24, 0.34, 0.38, 0.3, 0.18, 0.09, 0.02], dos, n=16, aplat=0.72, cote=X)
        T.tube('p', [(0, -0.95, 0.34), (0, -1.35, 0.35), (0, -1.75, 0.29), (0, -2.2, 0.26), (0, -2.38, 0.27)], [0.25, 0.27, 0.19, 0.15, 0.12], dos, n=14, aplat=0.55, cote=X)
        for s in (-1, 1):
            T.boule('p', (s * 0.13, -1.4, 0.5), (0.085, 0.12, 0.09), dos)
            T.boule('p', (s * 0.05, -2.28, 0.36), (0.045, 0.06, 0.035), dos)
            for y, dy in ((-0.55, -0.12), (0.75, 0.1)):
                T.tube('p', [(s * 0.22, y, 0.3), (s * 0.5, y + dy * 0.4, 0.25), (s * 0.56, y + dy - 0.05, 0.05), (s * 0.62, y + dy - 0.25, 0.035)], [0.13, 0.095, 0.07, 0.045], dos, n=10)
    def c(p):
        k = doux((p[2] - 0.14) / 0.12); q = 0.82 + 0.36 * bruit(p[0] * 9, p[1] * 9, p[2] * 9)
        return (ventre * (1 - k) + dos * k * (1.0 if int(p[1] * 3.2 + 40) % 2 else 0.8)) * q
    P.organique('perso', f, c, voxel=0.04, lisse=5, tris=2600)
    for r, x in enumerate((-0.17, -0.06, 0.06, 0.17)):                                            # les écailles du dos, en rangs
        for i in range(17 if abs(x) < 0.1 else 11):
            y = -0.85 + i * 0.175; larg = 1 - doux((y - 0.7) / 1.6)
            z = 0.53 + 0.055 * (1 - abs(y) * 0.5) - 0.42 * doux((y - 0.2) / 1.7) - abs(x) * 0.22
            dx = 0.1 * doux((y - 0.9) / 0.8)
            if y > 1.95: continue
            P.cyl('perso', (x * (0.35 + 0.65 * larg) + dx, y), 0.055, 0.012, z - 0.03, z + 0.055, dos * 0.62, n=5, haut=dos)
    for s in (-1, 1):
        P.boule('perso', (s * 0.185, -1.45, 0.535), (0.035, 0.06, 0.055), lin('#f2d24a'), n=10, m=8); P.boule('perso', (s * 0.213, -1.46, 0.54), (0.012, 0.018, 0.04), NOIR, n=8, m=6)
        P.boule('perso', (s * 0.05, -2.34, 0.375), (0.018, 0.02, 0.014), NOIR, n=6, m=4)
        P.tube('perso', [(s * 0.215, -1.4, 0.32), (s * 0.18, -1.75, 0.29), (s * 0.145, -2.15, 0.265), (s * 0.08, -2.36, 0.265)], [0.006, 0.013, 0.013, 0.008], lin('#3c4420'), n=5)
        for i in range(7):
            y = -1.62 - i * 0.1; x = 0.193 - 0.0072 * i * 1.0 - 0.003 * i
            P.cyl('perso', (s * (x + 0.002), y), 0.017, 0.002, 0.275 - 0.003 * i, 0.235 - 0.003 * i, BLANC, n=5)
    return P.ombre(0.5, sol=0)


def hippopotame():
    P = Piece('hippopotame')
    gris, rose = lin('#8b7378'), lin('#d89c98')
    def f(T):
        T.boule('p', (0, 0.15, 0.95), (0.72, 1.15, 0.68), gris, n=20, m=14)
        T.boule('p', (0, -0.55, 1.0), (0.62, 0.65, 0.6), gris, n=18, m=12)
        T.tube('p', [(0, -0.85, 1.08), (0, -1.3, 1.2)], [0.52, 0.42], gris, n=16)
        T.boule('p', (0, -1.4, 1.22), (0.4, 0.42, 0.38), gris, n=16, m=12)
        T.boule('p', (0, -1.82, 1.0), (0.45, 0.4, 0.33), gris, n=18, m=12)
        T.boule('p', (0, -1.78, 0.82), (0.36, 0.32, 0.2), gris, n=16, m=10)
        for s in (-1, 1):
            T.boule('p', (s * 0.2, -1.42, 1.55), (0.11, 0.12, 0.1), gris)
            T.boule('p', (s * 0.2, -2.05, 1.24), (0.11, 0.11, 0.08), gris)
            T.tube('p', [(s * 0.28, -1.2, 1.5), (s * 0.35, -1.16, 1.68)], [0.055, 0.075], gris, n=10)
            for y in (-0.65, 0.85):
                T.tube('p', [(s * 0.4, y, 0.7), (s * 0.42, y, 0.3), (s * 0.42, y, 0.08)], [0.27, 0.2, 0.21], gris, n=14)
        T.tube('p', [(0, 1.25, 1.05), (0, 1.36, 0.85), (0, 1.37, 0.7)], [0.07, 0.05, 0.06], gris, n=8)
    def c(p):
        k = max(1 - doux((p[2] - 0.32) / 0.35), 0.85 * doux((-p[1] - 1.72) / 0.4) * (1 - doux((p[2] - 0.9) / 0.4)))
        return (gris * (1 - k * 0.7) + rose * k * 0.7) * (0.9 + 0.2 * bruit(p[0] * 5, p[1] * 5, p[2] * 5))
    P.organique('perso', f, c, voxel=0.055, lisse=8, tris=2800)
    for s in (-1, 1):
        P.boule('perso', (s * 0.225, -1.46, 1.575), (0.05, 0.06, 0.055), BLANC, n=10, m=8); P.boule('perso', (s * 0.25, -1.495, 1.58), (0.032, 0.036, 0.042), NOIR, n=10, m=8); P.boule('perso', (s * 0.265, -1.527, 1.598), 0.011, BLANC, n=5, m=4)
        P.boule('perso', (s * 0.185, -2.09, 1.268), (0.035, 0.03, 0.025), NOIR, n=8, m=6)
        P.boule('perso', (s * 0.35, -1.2, 1.69), (0.035, 0.03, 0.05), rose, n=8, m=6)
        P.tube('perso', [(s * 0.4, -1.68, 0.9), (s * 0.37, -1.92, 0.83), (s * 0.2, -2.1, 0.81), (0, -2.135, 0.81)], [0.008, 0.024, 0.024, 0.024], lin('#5c454a'), n=5)
        for y in (-0.65, 0.85):
            for d in (-0.12, 0, 0.12): P.boule('perso', (s * 0.42 + d, y - 0.155 + abs(d) * 0.45, 0.045), (0.05, 0.045, 0.045), lin('#5c4a4c'), n=8, m=5)
    return P.ombre(0.7, sol=0)


def ibis():
    P = Piece('ibis')
    def f(T):
        T.tube('p', [(0, -0.3, 0.72), (0, -0.1, 0.72), (0, 0.18, 0.68), (0, 0.5, 0.62)], [0.09, 0.19, 0.185, 0.05], BLANC, n=14)
        T.tube('p', [(0, -0.26, 0.76), (0, -0.4, 0.9), (0, -0.37, 1.06), (0, -0.33, 1.18), (0, -0.4, 1.3)], [0.1, 0.055, 0.044, 0.045, 0.05], NOIR, n=10)
        T.boule('p', (0, -0.43, 1.315), (0.062, 0.085, 0.062), NOIR)
    def c(p):
        cou = p[1] < -0.33 and p[2] > 0.82 or p[2] > 0.97
        return lin('#2b2a30') if cou else (lin('#23222c') if p[1] > 0.36 else BLANC * (0.93 + 0.07 * bruit(p[0] * 20, p[1] * 8, p[2] * 20)))
    P.organique('perso', f, c, voxel=0.018, lisse=4, tris=1500)
    for s in (-1, 1):                                                                              # les ailes repliées, les plumes noires au bout
        P.boule('perso', (s * 0.145, 0.1, 0.74), (0.065, 0.33, 0.145), lambda p: BLANC * 0.95 if p[1] < 0.28 else lin('#2b2a35'), n=12, m=8)
        P.boule('perso', (s * 0.053, -0.455, 1.335), (0.014, 0.017, 0.017), BLANC, n=8, m=6); P.boule('perso', (s * 0.062, -0.458, 1.336), 0.0105, NOIR, n=6, m=5)
        P.tube('perso', [(s * 0.075, 0.08, 0.58), (s * 0.08, 0.13, 0.34), (s * 0.08, 0.06, 0.02)], [0.03, 0.017, 0.013], lin('#2c2a2c'), n=6)
        for a in (-0.5, 0, 0.5): P.tube('perso', [(s * 0.08, 0.06, 0.018), (s * 0.08 + math.sin(a) * 0.14, 0.06 - math.cos(a) * 0.15, 0.01)], [0.013, 0.005], lin('#2c2a2c'), n=5)
    P.tube('perso', [(0, 0.3, 0.78), (0, 0.5, 0.72), (0, 0.66, 0.55), (0, 0.7, 0.42)], [0.09, 0.09, 0.06, 0.012], lin('#24232e'), n=10, aplat=0.8, cote=X)
    P.tube('perso', [(0, -0.49, 1.315), (0, -0.66, 1.29), (0, -0.82, 1.17), (0, -0.9, 1.0)], [0.028, 0.023, 0.016, 0.005], lin('#3a3838'), n=8)     # le long bec courbé
    return P.ombre(0.3, sol=0)


def chat():
    P = Piece('chat')
    roux = lin('#c98f4e')
    def f(T):
        T.tube('p', [(0, 0.16, 0.13), (0, 0.08, 0.24), (0, -0.06, 0.4), (0, -0.1, 0.5)], [0.15, 0.14, 0.1, 0.07], roux, n=12)
        T.boule('p', (0, -0.13, 0.58), (0.105, 0.1, 0.09), roux); T.boule('p', (0, -0.21, 0.55), (0.05, 0.05, 0.04), roux)
        for s in (-1, 1):
            T.tube('p', [(s * 0.05, -0.08, 0.34), (s * 0.055, -0.13, 0.03), (s * 0.055, -0.19, 0.022)], [0.055, 0.034, 0.03], roux, n=8)
            T.boule('p', (s * 0.12, 0.1, 0.11), (0.07, 0.14, 0.11), roux); T.tube('p', [(s * 0.13, 0.06, 0.03), (s * 0.13, -0.08, 0.025)], 0.032, roux, n=8)
            T.tube('p', [(s * 0.06, -0.11, 0.63), (s * 0.077, -0.105, 0.735)], [0.045, 0.008], roux, n=8)
        T.tube('p', [(0, 0.28, 0.05), (0.2, 0.26, 0.035), (0.29, 0.08, 0.035), (0.25, -0.08, 0.035)], [0.04, 0.035, 0.032, 0.022], roux, n=8)
    P.organique('perso', f, lambda p: roux * (0.62 if math.sin(p[2] * 60 + p[1] * 30) > 0.55 else 1.0) * (0.95 if p[1] > -0.17 else 1.35), voxel=0.016, lisse=3, tris=1300)
    for s in (-1, 1):
        P.boule('perso', (s * 0.045, -0.212, 0.595), (0.02, 0.014, 0.018), lin('#9ac04a'), n=8, m=6); P.boule('perso', (s * 0.046, -0.224, 0.595), (0.006, 0.006, 0.015), NOIR, n=6, m=5)
    P.boule('perso', (0, -0.26, 0.562), (0.012, 0.01, 0.008), lin('#7a3a34'), n=6, m=4)
    P.tube('perso', [(0, -0.095, 0.475), (0, -0.1, 0.505)], [0.088, 0.082], TURQ, n=12, bouts=(False, False))
    return P.ombre(0.2, sol=0)


def boeuf():
    P = Piece('boeuf')
    def f(T):
        T.boule('p', (0, 0.1, 1.0), (0.36, 0.85, 0.42), P1, n=16, m=12); T.boule('p', (0, -0.5, 1.08), (0.33, 0.38, 0.42), P1); T.boule('p', (0, 0.65, 1.02), (0.34, 0.35, 0.4), P1)
        T.tube('p', [(0, -0.75, 1.15), (0, -1.1, 1.32)], [0.27, 0.19], P1, n=12); T.tube('p', [(0, -1.1, 1.38), (0, -1.35, 1.28), (0, -1.6, 1.1)], [0.17, 0.16, 0.115], P1, n=12)
        for s in (-1, 1):
            T.tube('p', [(s * 0.13, -1.1, 1.42), (s * 0.3, -1.05, 1.38)], [0.05, 0.05], P1, n=8)
            for y in (-0.55, 0.68): T.tube('p', [(s * 0.2, y, 0.9), (s * 0.2, y + 0.03, 0.45), (s * 0.2, y, 0.06)], [0.15, 0.08, 0.07], P1, n=10)
    def c(p):
        t = bruit(p[0] * 2.2 + 5, p[1] * 2.2, p[2] * 2.2)
        return lin('#f0e6d6') if t > 0.55 else lin('#9a5a32') * (0.9 + 0.3 * t)
    P.organique('perso', f, c, voxel=0.05, lisse=5, tris=1700)
    for s in (-1, 1):
        P.tube('perso', [(s * 0.09, -1.12, 1.52), (s * 0.26, -1.12, 1.75), (s * 0.2, -1.2, 2.02)], [0.035, 0.028, 0.005], lin('#d8c9a6'), n=8)
        P.boule('perso', (s * 0.14, -1.3, 1.4), (0.025, 0.035, 0.035), NOIR, n=8, m=6); P.boule('perso', (s * 0.05, -1.7, 1.13), 0.018, NOIR, n=6, m=5)
        for y in (-0.55, 0.68): P.cyl('perso', (s * 0.2, y), 0.085, 0.075, 0, 0.1, lin('#3a2a22'), n=10)
    P.tube('perso', [(0, 0.98, 1.2), (0, 1.1, 0.9), (0, 1.08, 0.5)], [0.035, 0.022, 0.05], lin('#7a4628'), n=8)
    return P.ombre(0.5, sol=0)


if __name__ == '__main__':
    vide()
    exporte(os.path.join(ICI, '..', 'modeles', 'vivants.glb'), [f() for f in (tireur, verseur, porteur, boulangere, scribe, pharaon, archeologue, crocodile, hippopotame, ibis, chat, boeuf)])
