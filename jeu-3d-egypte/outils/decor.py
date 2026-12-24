# Le Nil, le village, le chantier, la pyramide coupée :   python3 outils/decor.py  ->  modeles/decor.glb
import os, sys, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from atelier import *
from atelier import _h, _evalue
from vivants import jarre, nemes, OR, LAPIS, NOIR, CORN, TURQ, LIN, BLANC, R_TETE

ICI = os.path.dirname(os.path.abspath(__file__))
BOIS, BOIS2, CORDE = lin('#b07a45'), lin('#7d5230'), lin('#c9ab6e')
PIERRE, PIERRE2 = lin('#e6c68d'), lin('#d9b272')


def palmier():
    P = Piece('palmier')
    pts = [(0, 0, -0.3), (0.05, 0, 1.2), (0.2, 0.05, 3.0), (0.42, 0.1, 4.8), (0.6, 0.12, 6.3)]
    tronc = lambda p: lin('#8a6a45') * (0.68 + 0.5 * (int(p[2] * 3.4 + 20) % 2) + 0.2 * bruit(p[0] * 5, p[1] * 5, p[2] * 5))
    fins = [np.array(pts[0])]
    for a, b in zip(pts, pts[1:]):
        for k in range(1, 6): fins.append(np.array(a) + (np.array(b) - np.array(a)) * k / 5)
    P.tube('uni', fins, [0.3 - 0.13 * i / 20 + (0.035 if i % 2 else 0) for i in range(21)], tronc, n=9)
    c = np.array(pts[-1])
    for i in range(24):                                                   # les palmes : une nervure et deux rangs de folioles pliées
        couche = i % 3; a = i * 2.39996; mont = [0.95, 0.45, -0.15][couche]; L = [2.5, 3.0, 2.8][couche] * (0.9 + 0.2 * _h(i, 3))
        n = 7; ax = []
        for j in range(n + 1):
            t = j / n; h = mont * t * L * 0.75 - (0.75 + 0.25 * couche) * (t ** 2.2) * L * 0.72; d = L * (t - 0.18 * t ** 3)
            ax.append(c + np.array([math.cos(a) * d, math.sin(a) * d, h]))
        lat = np.array([-math.sin(a), math.cos(a), 0])
        vert = lin(['#6d9a35', '#4f8530', '#3d6f2b'][couche])
        for j in range(n):
            t0, t1 = j / n, (j + 1) / n
            w0, w1 = 0.5 * math.sin(math.pi * min(1, 0.12 + t0 * 0.9)) ** 0.7, 0.5 * math.sin(math.pi * min(1, 0.12 + t1 * 0.88)) ** 0.7
            for s in (-1, 1):
                b0, b1 = ax[j] + lat * s * w0 - Z * w0 * 0.42, ax[j] * 0.35 + ax[j + 1] * 0.65 + lat * s * w1 - Z * w1 * 0.42
                cc = vert * (0.8 + 0.5 * t0) * (1 if s > 0 else 0.88)
                P.poly('feuille', [ax[j], b0, b1, ax[j + 1]], cc, n=lat * s * 0.4 + Z)
    for i in range(6):
        a = i * 1.05; P.boule('uni', c + (0.28 * math.cos(a), 0.28 * math.sin(a), -0.35), (0.13, 0.13, 0.26), lin('#a4551f'), n=7, m=5)       # les dattes
    return P.ombre(1.6, 0.5, rayons=20)


def papyrus():
    P = Piece('papyrus')
    for i in range(13):
        a = i * 2.4; r = 0.07 + 0.16 * math.sqrt(i); h = 1.5 + 0.9 * _h(i, 1); inc = 0.12 + 0.05 * i / 3
        b = np.array([r * math.cos(a), r * math.sin(a), -0.5]); t = b + (math.cos(a) * inc, math.sin(a) * inc, h + 0.5)
        P.tube('uni', [b, (b + t) / 2 + (0, 0, 0.08), t], [0.022, 0.018, 0.012], lin('#5f8f3a') * (0.8 + 0.3 * _h(i, 2)), n=4, bouts=(False, False))
        for k in range(11):
            f = k * TAU / 11 + i; e = 0.32
            u = np.array([math.cos(f), math.sin(f), 0]); v = np.array([-math.sin(f), math.cos(f), 0])
            P.poly('feuille', [t, t + u * e * 0.65 + v * 0.03 + Z * 0.2, t + u * e + Z * (0.1), t + u * e * 0.65 - v * 0.03 + Z * 0.2], lin('#8db84a') * (0.75 + 0.4 * _h(i, k)), n=Z)
    return P


def lotus():
    P = Piece('lotus')
    for i, (x, y, r) in enumerate([(-0.55, 0.1, 0.34), (0.3, 0.42, 0.4), (0.42, -0.4, 0.3)]):
        n = 14; P.poly('feuille', [(x, y, 0.02)] + [(x + r * math.cos(0.35 + 5.6 * k / n), y + r * math.sin(0.35 + 5.6 * k / n), 0.035) for k in range(n + 1)], lin(['#4b8a3f', '#3f7a3a', '#5b9a45'][i]), n=Z)
    for r_, h, n, col in ((0.1, 0.32, 6, '#fff4f7'), (0.2, 0.25, 8, '#f7cfe0'), (0.29, 0.15, 9, '#eda6c4')):
        for k in range(n):
            a = TAU * k / n + r_ * 9; u = np.array([math.cos(a), math.sin(a), 0]); v = np.array([-math.sin(a), math.cos(a), 0])
            P.poly('feuille', [u * 0.02 + Z * 0.05, u * r_ * 0.6 + v * 0.065 + Z * h * 0.6, u * r_ + Z * h, u * r_ * 0.6 - v * 0.065 + Z * h * 0.6], lin(col), n=Z - u * 0.3)
    P.boule('uni', (0, 0, 0.09), (0.06, 0.06, 0.05), lin('#f0bd35'), n=8, m=5)
    return P


def ble():
    P = Piece('ble')
    for i in range(7):
        a = i * 2.4; r = 0.15 * math.sqrt(i); b = np.array([r * math.cos(a), r * math.sin(a), 0]); h = 0.62 + 0.2 * _h(i, 4)
        t = b + (0.06 * math.cos(a), 0.06 * math.sin(a), h); v = np.array([-math.sin(a), math.cos(a), 0]) * 0.022
        P.poly('feuille', [b - v, b + v, t + v * 0.6, t - v * 0.6], np.array([0.62, 0.62, 0.62]), n=(math.cos(a), math.sin(a), 0.8), lisses=[(0, 0, 1)] * 4)
        for u in (v * 1.7, np.array([math.cos(a), math.sin(a), 0]) * 0.037): P.poly('feuille', [t - Z * 0.1, t + u, t + Z * 0.15, t - u], np.array([1.0, 1.0, 1.0]), n=(0.3, -1, 0.4), lisses=[(0, -0.4, 1)] * 4)
    return P


def sphinx():
    P = Piece('sphinx')
    def f(T):
        k = 'p'
        T.tube(k, [(0, 5.2, 2.0), (0, 2, 2.35), (0, -2.0, 2.6), (0, -4.0, 3.1)], [2.0, 1.9, 1.95, 1.85], PIERRE, n=20)
        T.boule(k, (0, 5.2, 2.0), (2.1, 1.9, 2.2), PIERRE, n=18, m=12)
        T.tube(k, [(0, -3.6, 3.0), (0, -3.9, 5.0), (0, -4.0, 5.7)], [1.75, 1.4, 1.1], PIERRE, n=18)
        T.boule(k, (0, -4.15, 6.55), (1.12, 1.15, 1.3), PIERRE, n=20, m=14); T.boule(k, (0, -4.5, 6.0), (0.85, 0.85, 0.85), PIERRE, n=16, m=10)
        for s in (-1, 1):
            T.tube(k, [(s * 1.45, -3.0, 1.0), (s * 1.5, -6.0, 0.72), (s * 1.5, -9.3, 0.65)], [0.95, 0.75, 0.72], PIERRE, n=14); T.boule(k, (s * 1.5, -9.6, 0.62), (0.88, 0.95, 0.68), PIERRE)
            T.boule(k, (s * 1.75, 4.4, 1.7), (1.15, 2.1, 1.75), PIERRE, n=18, m=12)
            T.tube(k, [(s * 2.3, 4.5, 0.55), (s * 2.5, 1.6, 0.5)], [0.6, 0.55], PIERRE, n=12); T.boule(k, (s * 2.5, 1.2, 0.5), (0.65, 0.8, 0.55), PIERRE)
        T.tube(k, [(0.4, 6.9, 1.2), (2.2, 6.9, 0.4), (3.3, 5.4, 0.3), (3.2, 3.6, 0.3)], [0.35, 0.3, 0.28, 0.32], PIERRE, n=10)
    def c(p):
        b = bruit(p[0] * 0.5, p[1] * 0.5, p[2] * 3.2)                    # les couches de la roche, qui se voient sur le corps
        corps_ = p[2] < 5.4
        return PIERRE * ((0.78 + 0.34 * b) if corps_ else 0.98) * (0.96 + 0.08 * bruit(p[0] * 3, p[1] * 3, p[2] * 3))
    P.organique('uni', f, c, voxel=0.17, lisse=5, tris=3600)
    k = 1.17 / R_TETE; t = np.array([0, -4.15, 6.55])
    nemes(P, t, k, mat='uni', c1=PIERRE, c2=lin('#c9a86c'), raye=True, c0=1)
    # le visage, taillé dans la pierre
    P.pousse(tr(*t), ech(k)); r = R_TETE; ps, ps2 = lin('#e0bf88'), lin('#a07d48')
    for s in (-1, 1):
        P.boule('uni', (s * 0.076, -r * 0.93, 0.012), (0.045, 0.016, 0.024), PIERRE * 1.02, n=12, m=8); P.boule('uni', (s * 0.074, -r * 0.985, 0.012), (0.018, 0.009, 0.018), ps2, n=8, m=6)
        P.tube('uni', [(s * 0.03, -r * 0.965, 0.03), (s * 0.078, -r * 0.965, 0.044), (s * 0.13, -r * 0.8, 0.02)], [0.004, 0.007, 0.004], ps2, n=6)
        P.tube('uni', [(s * 0.03, -r * 0.965, 0.062), (s * 0.085, -r * 0.92, 0.078), (s * 0.135, -r * 0.76, 0.056)], [0.006, 0.01, 0.005], ps, n=6)
    P.tube('uni', [(0, -r * 0.94, 0.05), (0, -r * 1.06, -0.015), (0, -r * 1.12, -0.035)], [0.016, 0.022, 0.03], PIERRE, n=10)
    P.tube('uni', [(-0.06, -r * 0.97, -0.088), (0, -r * 1.06, -0.093), (0.06, -r * 0.97, -0.088)], [0.006, 0.014, 0.006], lin('#c79a62'), n=8); P.tube('uni', [(-0.05, -r * 0.97, -0.108), (0, -r * 1.05, -0.115), (0.05, -r * 0.97, -0.108)], [0.004, 0.013, 0.004], lin('#c79a62'), n=8)
    P.tire()
    for s in (-1, 1):                                                       # les doigts des pattes
        for d in (-0.45, 0, 0.45): P.tube('uni', [(s * 1.5 + d, -9.7, 0.9), (s * 1.5 + d * 1.15, -10.55, 0.4)], [0.27, 0.23], PIERRE * 0.95, n=8)
    P.boite('calcaire', (-3.6, -10.9, -0.6), (3.8, 7.6, 0.06), PIERRE2, sans='z-')
    return P.ombre(4.0, 0.6, sol=0.0)


def mur(P, x0, y0, x1, y1, h, col, fruit=0.1, z0=-0.4):
    """Un volume de brique crue aux murs légèrement penchés."""
    f = fruit
    B = [(x0, y0, z0), (x1, y0, z0), (x1, y1, z0), (x0, y1, z0)]; H = [(x0 + f, y0 + f, h), (x1 - f, y0 + f, h), (x1 - f, y1 - f, h), (x0 + f, y1 - f, h)]
    for i in range(4):
        j = (i + 1) % 4; n = np.cross(np.array(B[j]) - B[i], Z)
        m0, m1 = [tuple(np.array(B[k]) * (1 - 0.3) + np.array(H[k]) * 0.3) for k in (i, j)]
        P.poly('brique', [B[i], B[j], m1, m0], col, n); P.poly('brique', [m0, m1, H[j], H[i]], col, n)
    return H


def maison(nom, w, d, h, etage, ton, auvent):
    P = Piece(nom); col = nuance(ton, 0.08, 1.2); bois = lin('#7a5533')
    mur(P, -w / 2, -d / 2, w / 2, d / 2, h, col)
    x0, x1, y0, y1 = -w / 2 + .1, w / 2 - .1, -d / 2 + .1, d / 2 - .1
    P.poly('brique', [(x0, y0, h - 0.35), (x1, y0, h - 0.35), (x1, y1, h - 0.35), (x0, y1, h - 0.35)], lin(ton) * 0.92, Z)
    e = 0.2                                                                   # le parapet de la terrasse
    for a, b in (((x0, y0), (x1, y0 + e)), ((x0, y1 - e), (x1, y1)), ((x0, y0 + e), (x0 + e, y1 - e)), ((x1 - e, y0 + e), (x1, y1 - e))):
        P.boite('brique', (*a, h - 0.36), (*b, h + 0.02), col, sans='z-')
    def porte(cx, yf, z=0, l=0.95, H=1.95):
        P.boite('sombre', (cx - l / 2, yf - 0.02, z), (cx + l / 2, yf + 0.3, z + H), lin('#2a1a10')); P.boite('bois', (cx - l / 2 - 0.12, yf - 0.1, z + H), (cx + l / 2 + 0.12, yf + 0.1, z + H + 0.16), bois)
        for s in (-1, 1): P.boite('brique', (cx + s * (l / 2 + 0.05) - 0.07, yf - 0.06, z), (cx + s * (l / 2 + 0.05) + 0.07, yf + 0.1, z + H), LIN * 0.95)
        P.boite('natte', (cx - l / 2 + 0.03, yf - 0.05, z + H * 0.35), (cx + l / 2 - 0.03, yf - 0.03, z + H), lin('#c8a35e'))
    porte(-w * 0.18, -d / 2 + 0.05)
    for x in (w * 0.18, w * 0.34):
        P.boite('sombre', (x - 0.2, -d / 2 + 0.02, h * 0.62), (x + 0.2, -d / 2 + 0.3, h * 0.62 + 0.42), lin('#2a1a10'))
        for k in (-0.1, 0.0, 0.1): P.boite('bois', (x + k - 0.02, -d / 2 + 0.0, h * 0.62), (x + k + 0.02, -d / 2 + 0.05, h * 0.62 + 0.42), bois)
        P.boite('bois', (x - 0.28, -d / 2 - 0.02, h * 0.62 + 0.42), (x + 0.28, -d / 2 + 0.12, h * 0.62 + 0.5), bois)
    for i in range(int(w / 0.9)): P.tube('bois', [(-w / 2 + 0.6 + i * 0.9, -d / 2 - 0.14, h - 0.5), (-w / 2 + 0.6 + i * 0.9, -d / 2 + 0.3, h - 0.5)], 0.06, bois, n=6)    # les bouts des poutres
    if etage:
        P.pousse(tr(w * 0.2, d * 0.12, h - 0.35)); mur(P, -w * 0.26, -d * 0.3, w * 0.26, d * 0.3, 2.1, col, 0.06, 0)
        P.poly('brique', [(-w * .25, -d * .29, 2.1), (w * .25, -d * .29, 2.1), (w * .25, d * .29, 2.1), (-w * .25, d * .29, 2.1)], lin(ton) * 0.95, Z)
        P.boite('sombre', (-0.35, -d * 0.3 + 0.0, 0.1), (0.35, -d * 0.3 + 0.3, 1.6), lin('#2a1a10')); P.boite('bois', (-0.45, -d * 0.3 - 0.03, 1.6), (0.45, -d * 0.3 + 0.1, 1.72), bois); P.tire()
    for i in range(8):                                                         # l'escalier de la terrasse
        P.boite('brique', (w / 2 - 0.05, d / 2 - 0.3 - i * 0.36 - 0.36, -0.3), (w / 2 + 0.75, d / 2 - 0.3 - i * 0.36, (h - 0.3) * (8 - i) / 8), col, sans='z-')
    if auvent:
        for x in (-w / 2 + 0.3, w / 2 - 0.4): P.tube('bois', [(x, -d / 2 - 1.7, -0.2), (x, -d / 2 - 1.7, 2.2)], 0.07, bois, n=6)
        P.boite('bois', (-w / 2 + 0.1, -d / 2 - 1.8, 2.2), (w / 2 - 0.2, -d / 2 - 1.66, 2.3), bois)
        P.dalle('natte', [(-w / 2, -d / 2 - 2.0, 2.3), (w / 2 - 0.1, -d / 2 - 2.0, 2.3), (w / 2 - 0.1, -d / 2 + 0.1, 2.62), (-w / 2, -d / 2 + 0.1, 2.62)], 0.05, lin('#cfae68'))
    for (x, y, r, H, c) in ((w * 0.02, -d / 2 - 0.35, 0.24, 0.62, '#b5683a'), (w * 0.12, -d / 2 - 0.45, 0.19, 0.5, '#a85a30')):
        P.pousse(tr(x, y, H / 2 - 0.03)); jarre(P, r, H, c, 'uni', n=12); P.tire()
    return P.ombre(1.6, 0.6, sol=0)


def coque(P, L, l, creux, releve, col, col2, n=26, m=9):
    """Une coque en croissant : L longueur, l largeur, releve : hauteur des pointes."""
    def pt(i, j):
        t = -1 + 2 * i / n; a = -math.pi / 2 + math.pi * j / m                # j : d'un bord à l'autre, par la quille
        larg = l / 2 * math.sqrt(max(0.0004, 1 - abs(t) ** 2.4)); haut = releve * abs(t) ** 2.6
        cr = creux * (1 - 0.55 * abs(t) ** 2)
        return np.array([larg * math.sin(a), t * L / 2, haut - cr * math.cos(a) + 0.0])
    for i in range(n):
        for j in range(m):
            q = [pt(i, j), pt(i, j + 1), pt(i + 1, j + 1), pt(i + 1, j)]; c = sum(q) / 4
            cent = np.array([0, c[1], c[2] + 0.6 + 0.4 * abs(c[0])]); u = c - cent
            P.poly('bois', q, col if j not in (0, m - 1) else col2, n=u, lisses=[unit(x - cent) for x in q])
        for j in (0, m):                                                         # le plat-bord
            a, b = pt(i, j), pt(i + 1, j); s = -1 if j == 0 else 1
            P.poly('bois', [a, b, b + (-s * 0.12, 0, 0), a + (-s * 0.12, 0, 0)], col2 * 1.15, Z)
            P.poly('bois', [a + (-s * 0.12, 0, 0), b + (-s * 0.12, 0, 0), b + (-s * 0.14, 0, -0.3), a + (-s * 0.14, 0, -0.3)], col2 * 0.7, (-s, 0, 0))
        a, b, c, d = pt(i, 0), pt(i, m), pt(i + 1, m), pt(i + 1, 0)                # le pont
        dz = np.array([0, 0, -0.22]); P.poly('bois', [a + dz, b + dz, c + dz, d + dz], BOIS * 1.05, Z)
    for s in (-1, 1):                                                            # les pointes relevées, en fleur de papyrus
        e = np.array([0, s * L / 2, releve])
        P.tube('uni', [e + (0, -s * 0.5, -0.32), e + (0, s * 0.02, 0.02), e + (0, s * 0.32, 0.7), e + (0, s * 0.1, 1.25)], [0.14, 0.15, 0.12, 0.13], col2, n=8)
        P.cyl('uni', (0, e[1] + s * 0.06), 0.12, 0.28, e[2] + 1.2, e[2] + 1.55, lin('#3d8f5a'), n=10, haut=lin('#e8c25a'))


def bateau():
    P = Piece('bateau')
    coque(P, 11, 2.9, 1.0, 1.0, nuance('#b98549', 0.08, 1.5), lin('#8a5a30'))
    # la cabine de nattes, le mât
    P.boite('natte', (-0.85, 1.2, -0.25), (0.85, 3.2, 1.25), lin('#d9b872')); P.dalle('natte', [(-1.0, 1.05, 1.28), (1.0, 1.05, 1.28), (1.0, 3.35, 1.28), (-1.0, 3.35, 1.28)], 0.08, lin('#c39a50'))
    P.boite('sombre', (-0.32, 1.17, -0.25), (0.32, 1.22, 0.95), lin('#3a2414'))
    for x in (-0.86, 0.86):
        for y in (1.2, 3.2): P.tube('bois', [(x, y, -0.25), (x, y, 1.3)], 0.05, BOIS2, n=6)
    P.tube('bois', [(0, -0.9, -0.4), (0, -0.9, 6.9)], [0.13, 0.08], BOIS2, n=8)
    P.tube('bois', [(-3.0, -1.05, 6.45), (0, -1.05, 6.6), (3.0, -1.05, 6.45)], [0.05, 0.075, 0.05], BOIS2, n=6); P.tube('bois', [(-2.8, -1.05, 1.5), (0, -1.05, 1.4), (2.8, -1.05, 1.5)], [0.05, 0.07, 0.05], BOIS2, n=6)
    n, m = 12, 8
    def v(i, j):
        u, w = i / n, j / m; x = (-2.85 + 5.7 * u) * (0.97 + 0.03 * w); z = 1.5 + 5.0 * w - 0.08 * math.cos((u - 0.5) * 3)
        return np.array([x, -1.1 - 0.85 * math.sin(math.pi * u) ** 0.8 * math.sin(math.pi * (0.12 + 0.8 * w)), z])
    for i in range(n):
        for j in range(m):
            q = [v(i, j), v(i + 1, j), v(i + 1, j + 1), v(i, j + 1)]
            c = lin('#f3e2bd') if j not in (1, 6) else lin('#c9603a')
            P.poly('toile', q, c, n=(0, -1, 0), lisses=[unit((-(1 - 2 * a / n) * 0.45, -1, 0.1)) for a in (i, i + 1, i + 1, i)])
    for a, b in (((0, -0.9, 6.8), (0, -5.2, 1.0)), ((0, -0.9, 6.8), (0, 5.2, 1.0)), ((0, -0.9, 6.7), (1.3, 0.8, 0.0)), ((0, -0.9, 6.7), (-1.3, 0.8, 0.0))): P.tube('uni', [a, b], 0.022, CORDE, n=4, bouts=(False, False))
    for s in (-1, 1):                                                              # les rames-gouvernails
        P.tube('bois', [(s * 0.75, 4.0, 1.5), (s * 1.0, 5.3, -0.9)], 0.05, BOIS2, n=6); P.boule('bois', (s * 1.04, 5.5, -1.2), (0.05, 0.2, 0.5), BOIS, n=8, m=6)
    return P.ombre(1.3, 0.55)


def barque():
    P = Piece('barque')                                                             # une barque de tiges de papyrus liées
    c = lambda p: lin('#c9b060') * (0.75 + 0.35 * abs(math.sin(p[0] * 16)))
    for k, x in enumerate((-0.42, -0.14, 0.14, 0.42)):
        P.tube('uni', [(x * 0.1, -2.7, 1.05), (x * 0.45, -2.1, 0.42), (x, -1.0, 0.06), (x, 1.0, 0.06), (x * 0.45, 2.1, 0.42), (x * 0.1, 2.6, 0.95)], [0.07, 0.15, 0.2, 0.2, 0.15, 0.07], c, n=8)
    for y in (-1.9, -1.1, -0.3, 0.5, 1.3, 2.0): P.boite('uni', (-0.5 if abs(y) < 1.5 else -0.34, y - 0.04, 0.22 + 0.16 * (abs(y) > 1.5)), (0.5 if abs(y) < 1.5 else 0.34, y + 0.04, 0.28 + 0.16 * (abs(y) > 1.5)), CORDE * 0.7)
    return P.ombre(0.6, 0.5)


def bloc(nom='bloc', a=1.0, h=1.0, b=0.06):
    """Un bloc aux arêtes adoucies (1 x 1 x 1, posé en z = 0)."""
    P = Piece(nom); x = a / 2
    c = lin('#ffffff')
    P.boite('pierre', (-x + b, -x + b, 0), (x - b, x - b, h), c, sans='x+x-y+y-z-')
    for k in range(4):
        P.pousse(rz(k * math.pi / 2))
        P.poly('pierre', [(-x + b, -x, 0), (x - b, -x, 0), (x - b, -x, h - b), (-x + b, -x, h - b)], c, -Y)
        P.poly('pierre', [(-x + b, -x, h - b), (x - b, -x, h - b), (x - b, -x + b, h), (-x + b, -x + b, h)], c, (0, -1, 1), lisses=[(0, -1, 0.35), (0, -1, 0.35), (0, -0.35, 1), (0, -0.35, 1)])
        P.poly('pierre', [(x - b, -x, 0), (x, -x + b, 0), (x, -x + b, h - b), (x - b, -x, h - b)], c, (1, -1, 0), lisses=[(0.35, -1, 0), (1, -0.35, 0), (1, -0.35, 0), (0.35, -1, 0)])
        P.poly('pierre', [(x - b, -x, h - b), (x, -x + b, h - b), (x - b, -x + b, h)], c, (1, -1, 1))
        P.tire()
    return P


def traineau():
    P = Piece('traineau')
    for s in (-1, 1):
        P.tube('bois', [(s * 0.62, 1.7, 0.1), (s * 0.62, -1.3, 0.1), (s * 0.62, -1.75, 0.22), (s * 0.62, -2.05, 0.5)], [0.11, 0.11, 0.105, 0.09], BOIS, n=8)
    for y in (-1.4, -0.5, 0.4, 1.3): P.boite('bois', (-0.8, y - 0.1, 0.18), (0.8, y + 0.1, 0.32), BOIS2)
    P.tube('uni', [(-0.62, -1.8, 0.35), (0, -2.3, 0.55), (0.62, -1.8, 0.35)], 0.04, CORDE, n=6)
    return P.ombre(0.5, 0.5, sol=0)


def four():
    P = Piece('four'); c = nuance('#c08a58', 0.12, 3)
    P.cyl('brique', (0, 0), 0.95, 0.62, 0, 1.25, c, n=18, rangs=3, haut=None)
    P.anneau('brique', (0, 0), 0.42, 0.64, 1.15, 1.3, c, n=18); P.cyl('sombre', (0, 0), 0.43, 0.3, 1.24, 1.1, lin('#3a1a0c'), n=14, haut=lin('#ff7a24'))
    P.boite('sombre', (-0.26, -0.97, 0), (0.26, -0.7, 0.45), lin('#2a120a')); P.boule('feu', (0, -0.9, 0.1), (0.17, 0.09, 0.12), lin('#ff9030'), n=8, m=6)
    P.boite('bois', (1.2, -0.5, 0.55), (2.6, 0.4, 0.62), BOIS)
    for x in (1.3, 2.5):
        for y in (-0.4, 0.3): P.tube('bois', [(x, y, 0), (x, y, 0.55)], 0.05, BOIS2, n=6)
    for i in range(7): P.boule('uni', (1.4 + 0.18 * i, -0.25 + 0.38 * (i % 2), 0.68), (0.13, 0.11, 0.075), nuance('#cf9145', 0.15, 9), n=9, m=6)
    P.pousse(tr(-1.35, 0.1, 0.42)); jarre(P, 0.36, 0.9, '#a85a30', 'uni'); P.tire(); P.pousse(tr(-1.3, -0.7, 0.33)); jarre(P, 0.28, 0.7, '#c27a48', 'uni'); P.tire()
    return P.ombre(0.8, 0.6, sol=0)


def pyramide(nom, a, h):
    P = Piece(nom); n = 14
    c0 = lin('#fcebc6')
    for k in range(4):
        P.pousse(rz(k * math.pi / 2))
        for j in range(n):
            t0, t1 = j / n, (j + 1) / n; w0, w1 = a / 2 * (1 - t0), a / 2 * (1 - t1); m = max(1, (n - j) // 2)
            for i in range(m):
                u0, u1 = i / m * 2 - 1, (i + 1) / m * 2 - 1
                q = [(u0 * w0, -w0, h * t0), (u1 * w0, -w0, h * t0), (u1 * w1, -w1, h * t1), (u0 * w1, -w1, h * t1)]
                if w1 < 1e-6: q = q[:3]
                P.poly('parement', q, lambda p: c0 * (0.92 + 0.1 * bruit(p[0] * 0.13 + k * 9, p[2] * 0.13, 1)), (0, -1, 0.3))
        P.tire()
    return P.ombre(9.0, 0.45, sol=0)


def coupe():
    """La moitié nord-sud de la Grande Pyramide, creusée de ses vrais couloirs (plan de la pyramide de Khéops, à l'échelle ;
    seule l'épaisseur des couloirs et des salles est agrandie pour qu'on les voie). Le nord est à gauche (x négatif)."""
    k = 40 / 230.3; H = 146.6 * k; A = 20.0
    P = Piece('coupe'); jaune, roche = nuance('#e3c88e', 0.12, 0.6), nuance('#c9995c', 0.14, 0.5)
    def solide(pts2, y0, y1, nom):       # un prisme plein : contour (x, z) dans l'ordre, de y0 à y1
        T = Piece(nom); n = len(pts2)
        T.poly('coupe', [(x, y0, z) for x, z in pts2], lin('#ffffff'), -Y); T.poly('coupe', [(x, y1, z) for x, z in pts2], lin('#ffffff'), Y)
        c = np.mean(np.array(pts2), axis=0)
        aire = sum(pts2[i][0] * pts2[(i + 1) % n][1] - pts2[(i + 1) % n][0] * pts2[i][1] for i in range(n)); sg = 1 if aire > 0 else -1
        for i in range(n):
            a, b = pts2[i], pts2[(i + 1) % n]
            T.poly('coupe', [(a[0], y0, a[1]), (b[0], y0, b[1]), (b[0], y1, b[1]), (a[0], y1, a[1])], lin('#ffffff'), ((b[1] - a[1]) * sg, 0, -(b[0] - a[0]) * sg))
        return T.maillage()
    def couloir(a, b, e, p, h=None):        # un couloir de a à b (en mètres vrais), d'épaisseur e
        a, b = np.array(a, float) * k, np.array(b, float) * k; d = unit(b - a); n = np.array([-d[1], d[0]])
        if n[1] < 0: n = -n
        a = a - d * e * 0.25; b = b + d * e * 0.25
        return solide([a, b, b + n * (h or e), a + n * (h or e)], -1, p, 'c')
    trous = [couloir((-103.5, 16), (-7.5, -31), 0.42, 1.0), couloir((-7.5, -31), (3, -31), 0.42, 1.0), couloir((-77, 4.0), (-41.5, 21), 0.42, 1.0), couloir((-41.5, 21), (-4, 21), 0.42, 1.0),
             couloir((-41.5, 21), (0.5, 42), 0.62, 1.4, 1.5), couloir((0.5, 42.6), (9, 42.6), 0.42, 1.0),
             solide([(x * k, z * k) for x, z in ((-6.5, 20.5), (6.5, 20.5), (6.5, 31), (0, 36), (-6.5, 31))], -1, 2.4, 'reine'),
             solide([(x * k, z * k) for x, z in ((6.5, 42), (22, 42), (22, 55), (6.5, 55))], -1, 2.6, 'roi'),
             solide([(x * k, z * k) for x, z in ((1.5, -32), (17, -32), (17, -24), (1.5, -24))], -1, 2.2, 'bas')]
    # la pyramide en gradins de blocs recouverte : ici un seul volume, et le socle de roche
    def taille(ob):
        for t in trous:
            m = ob.modifiers.new('b', 'BOOLEAN'); m.object = t; m.operation = 'DIFFERENCE'; m.solver = 'EXACT'
        return _evalue(ob)
    T = Piece('demi'); w = lin('#ffffff')
    q = {'a': (-A, 0, 0), 'b': (A, 0, 0), 's': (0, 0, H), 'c': (A, A, 0), 'd': (-A, A, 0)}
    T.poly('coupe', [q['a'], q['b'], q['s']], w, -Y); T.poly('coupe', [q['b'], q['c'], q['s']], w, (1, 0, 0.6)); T.poly('coupe', [q['a'], q['d'], q['s']], w, (-1, 0, 0.6)); T.poly('coupe', [q['d'], q['c'], q['s']], w, (0, 1, 0.6)); T.poly('coupe', [q['a'], q['b'], q['c'], q['d']], w, -Z)
    demi = taille(T.maillage()); sol = taille(solide([(-A - 7, -9), (A + 7, -9), (A + 7, 0), (-A - 7, 0)], 0, A + 4, 'sol'))
    def verse(me, col, est_roche):
        me.calc_loop_triangles()
        for t in me.loop_triangles:
            pts = [np.array(me.vertices[i].co) for i in t.vertices]; n = np.array(t.normal); c = sum(pts) / 3
            if np.linalg.norm(np.cross(pts[1] - pts[0], pts[2] - pts[0])) < 1e-8: continue
            dedans = 0.01 < c[1] < 2.7 and abs(c[0]) < A
            face = abs(n[1]) > 0.99 and c[1] < 0.01
            flanc = not est_roche and min(abs(abs(p[0]) + abs(p[2]) * A / H - A) for p in pts) < 0.02 and max(abs(abs(p[0]) + abs(p[2]) * A / H - A) for p in pts) < 0.02
            if face: P.poly('pierre' if est_roche else 'coupe', pts, col, n)
            elif est_roche and (n[2] > 0.9 and c[2] > -0.01): P.poly('uni', pts, lin('#e2bd7c'), n)
            elif flanc or (est_roche and (abs(c[0]) > A + 6 or c[1] > 9)): P.poly('pierre' if est_roche else 'parement', pts, lin('#f6ead0') if not est_roche else col, n)
            elif dedans: P.poly('paroi', pts, lin('#f0b45a'), n)
            elif not est_roche and n[1] > 0.5: P.poly('coupe', pts, col, n)
    verse(demi, jaune, False); verse(sol, roche, True)
    # le sarcophage de pierre, dans la chambre du roi
    P.boite('uni', (17.0 * k, 0.7, 42 * k), (20.6 * k, 1.9, 48 * k), lin('#7a4a3a'))
    return P


if __name__ == '__main__':
    vide()
    l = [palmier(), papyrus(), lotus(), ble(), sphinx(), maison('maison1', 5.2, 4.4, 3.1, False, '#e6c598', True), maison('maison2', 6.4, 5.0, 3.3, True, '#f1e2c6', False), bateau(), barque(), bloc(), traineau(), four(), pyramide('pyramide', 56, 35.7), coupe()]
    exporte(os.path.join(ICI, '..', 'modeles', 'decor.glb'), l)
