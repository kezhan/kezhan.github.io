"""Les modèles de « La ruche en 3D » : abeilles, autres petites bêtes, fleurs, ruche et décor.

    pip install bpy
    python3 outils/modeles.py          # -> modeles/ruche.glb

Tout est dessiné ici, à la main, avec les pièces d'atelier.py. Une unité = à peu près la longueur d'une abeille :
le jeu se joue à hauteur d'abeille, les fleurs sont donc grandes comme des arbres.
"""
import math
import os
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from atelier import *  # noqa: E402,F401

NOIR = hexa('#1a1410')
BRUN = hexa('#3b2616')
MIEL = hexa('#f6a416')
OCRE = hexa('#e3a12c')
OCRE_C = hexa('#f3c552')
BLANC = hexa('#fffdf4')
VERT = hexa('#4c9a2e')
VERT_C = hexa('#86c540')
VERT_F = hexa('#2f7426')


# ---------------------------------------------------------------- les abeilles

def patte(p, racine, genou, pied, r=0.016, couleur=BRUN, bout=None):
    a, b, c = Vector(racine), Vector(genou), Vector(pied)
    p.tube([a, (a + b) / 2, b, (b + c) / 2, c, c + Vector((0.03, 0, -0.005))],
           [r * 1.2, r * 1.1, r, (bout or r) * 1.0, (bout or r) * 0.8, 0], couleur, seg=6)


def abeille(nom, sorte='ouvriere'):
    """sorte : ouvriere, reine (long abdomen, point de peinture), male (faux bourdon : trapu, yeux énormes)."""
    racine = repere(nom)
    p = Piece()
    k = 1.18 if sorte == 'male' else 1.0           # le faux bourdon est plus rond
    # l'abdomen : rayé, un peu tombant
    if sorte == 'reine':
        prof = [(-0.02, 0.12), (-0.14, 0.2), (-0.34, 0.24), (-0.58, 0.235), (-0.8, 0.19), (-0.95, 0.12), (-1.04, 0.05), (-1.08, 0)]
        bandes, clair, sombre = 6, hexa('#f0a63a'), hexa('#6b3a14')
    elif sorte == 'male':
        prof = [(-0.02, 0.13), (-0.12, 0.23), (-0.28, 0.275), (-0.44, 0.27), (-0.58, 0.22), (-0.67, 0.13), (-0.7, 0)]
        bandes, clair, sombre = 4, hexa('#e79a1c'), hexa('#33200f')
    else:
        prof = [(-0.02, 0.12), (-0.12, 0.2), (-0.27, 0.235), (-0.43, 0.215), (-0.56, 0.15), (-0.65, 0.07), (-0.69, 0)]
        bandes, clair, sombre = 4, MIEL, hexa('#33200f')
    fin = prof[-1][0]
    pts, ray = [], []
    n = 22
    for i in range(n + 1):
        x = -0.02 + (fin + 0.02) * (i / n)
        for a, b in zip(prof, prof[1:]):
            if b[0] <= x <= a[0]:
                t = (a[0] - x) / (a[0] - b[0])
                r = a[1] + (b[1] - a[1]) * (t * t * (3 - 2 * t) * 0.6 + t * 0.4)
                break
        if i == n:
            r = 0
        pts.append((x, 0, -0.02 - 0.09 * (x / fin) ** 2))
        ray.append((r, r * 0.93))

    def rayures(t, a, co):
        s = 0.5 + 0.5 * math.sin((t * bandes - 0.12) * TAU)
        c = mel(clair, sombre, lisse(0.42, 0.62, s))
        if t < 0.1:
            c = mel(OCRE, c, t / 0.1)
        return mel(c, mel(c, BLANC, 0.25), lisse(-0.2, -1.0, math.sin(a)))     # le ventre un peu plus clair
    p.tube(pts, ray, rayures, seg=16, base=(Y, Z))
    if sorte != 'male':
        p.tube([(fin + 0.02, 0, -0.105), (fin - 0.07, 0, -0.125)], [0.014, 0], NOIR, seg=5)     # le dard
    # le thorax : une boule de poils dorés
    def poil(nrm):
        return mel(hexa('#b9771b'), OCRE_C, lisse(-0.7, 0.8, nrm.z + 0.25 * bruit(nrm.x * 3, nrm.y * 3, nrm.z * 3)))
    p.boule((0.13, 0, 0.03), (0.21 * k, 0.2 * k, 0.195 * k), poil, sub=3,
            forme=lambda nrm: 1 + 0.035 * bruit(nrm.x * 9, nrm.y * 9, nrm.z * 9))
    if sorte == 'reine':
        p.boule((0.13, 0, 0.215), (0.075, 0.075, 0.028), hexa('#2f7de0'), sub=2, mat='luisant')   # le point de l'apiculteur
    # la tête
    p.boule((0.37 * k, 0, 0.015), (0.15, 0.17, 0.165), lambda nrm: mel(hexa('#c98a22'), OCRE_C, lisse(-0.5, 0.9, nrm.z)), sub=3)
    p.boule((0.5 * k, 0, -0.05), (0.05, 0.075, 0.06), BRUN, sub=2)                                # les mandibules
    # les grands yeux
    for s in (1, -1):
        if sorte == 'male':
            c, r = (0.41 * k, 0.085 * s, 0.07), (0.1, 0.095, 0.14)
        else:
            c, r = (0.42, 0.125 * s, 0.035), (0.075, 0.065, 0.11)
        p.boule(c, r, NOIR, sub=3, mat='luisant')
        p.boule((c[0] + r[0] * 0.72, c[1] + s * r[1] * 0.5, c[2] + r[2] * 0.42), 0.022, BLANC, sub=1, mat='lueur')
        # les antennes, coudées
        a0 = Vector((0.47 * k, 0.055 * s, 0.12))
        p.tube([a0, a0 + Vector((0.07, 0.03 * s, 0.13)), a0 + Vector((0.2, 0.07 * s, 0.14)), a0 + Vector((0.3, 0.1 * s, 0.09))],
               [0.017, 0.015, 0.015, 0.02], NOIR, seg=6)
        # six pattes : trois de chaque côté, celles de derrière plus longues et plus larges
        patte(p, (0.24, 0.1 * s, -0.12), (0.34, 0.24 * s, -0.2), (0.38, 0.22 * s, -0.4))
        patte(p, (0.13, 0.12 * s, -0.14), (0.13, 0.3 * s, -0.2), (0.1, 0.3 * s, -0.42))
        patte(p, (0.02, 0.11 * s, -0.13), (-0.12, 0.27 * s, -0.17), (-0.26, 0.27 * s, -0.42), r=0.02, bout=0.03)
    corps = p.objet('corps', racine)
    tris = p.tris
    # les ailes : deux de chaque côté (une grande, une petite), fines comme du verre
    for s, cote in ((1, 'g'), (-1, 'd')):
        w = Piece('aile')
        kk = 0.82 if sorte == 'reine' else (1.12 if sorte == 'male' else 1.0)

        def aile(L, W, recul, leve):
            def f(u, v):
                sv = 2 * v - 1
                larg = W * math.sin(math.pi * u ** 0.62) ** 0.8
                x = -recul * L * u + sv * larg * 0.5 - 0.06 * u
                y = s * L * u * math.sqrt(max(0.0, 1 - recul * recul))
                return (x, y, leve * u + 0.02 * math.sin(u * 3))
            return f
        teinte = lambda u, v: mel(hexa('#f4fbff'), hexa('#a9d2f2'), abs(2 * v - 1) ** 2 * 0.8 + 0.2 * u)
        w.surface(aile(0.86 * kk, 0.36 * kk, 0.72, 0.12), 8, 4, teinte)
        w.surface(aile(0.56 * kk, 0.27 * kk, 0.9, 0.05), 6, 3, teinte)
        w.objet('aile_' + cote, racine, (0.14, 0.1 * s, 0.19 * k))
        # les pelotes de pollen, sur les pattes arrière (on les montre quand l'abeille a butiné)
        if sorte == 'ouvriere':
            q = Piece()
            q.boule((0, 0, 0), (0.07, 0.05, 0.09), lambda nrm: mel(hexa('#f2a900'), hexa('#ffd84a'), lisse(-1, 1, nrm.z)), sub=2,
                    forme=lambda nrm: 1 + 0.08 * bruit(nrm.x * 7, nrm.y * 7, nrm.z * 7))
            q.objet('pelote_' + cote, racine, (-0.2, 0.3 * s, -0.3))
    if sorte == 'ouvriere':
        lg = Piece()
        lg.tube([(0, 0, 0), (0.02, 0, -0.1), (0.0, 0, -0.22)], [0.02, 0.016, 0.008], hexa('#a2452a'), seg=6)
        lg.objet('langue', racine, (0.5, 0, -0.09))
    return tris


def larve():
    racine = repere('larve')
    p = Piece()
    pts, ray = [], []
    n = 26
    for i in range(n + 1):
        t = i / n
        a = -0.4 + t * 4.6                       # enroulée en C, comme au fond d'une alvéole
        pts.append((0.3 * math.cos(a), 0.3 * math.sin(a), 0.0))
        gros = math.sin(math.pi * t) ** 0.45
        ray.append(0.0 if i in (0, n) else 0.17 * gros * (1 + 0.07 * math.cos(t * 13 * TAU)))
    p.tube(pts, ray, lambda t, a, co: mel(hexa('#f1e7cf'), BLANC, 0.5 + 0.5 * math.cos(t * 13 * TAU)), seg=12)
    p.boule(pts[1], 0.05, hexa('#e7c58e'), sub=2)
    p.objet('corps', racine)


# ---------------------------------------------------------------- les autres petites bêtes

def papillon():
    racine = repere('papillon')
    p = Piece()
    p.tube([(0.32, 0, 0.02), (0.22, 0, 0.03), (0.05, 0, 0.02), (-0.2, 0, 0.0), (-0.42, 0, -0.03)], [0.0, 0.06, 0.07, 0.055, 0.0],
           lambda t, a, co: mel(hexa('#3d2a1c'), hexa('#6b4a2c'), 0.5 + 0.5 * math.sin(t * 40)), seg=8)
    p.boule((0.3, 0, 0.03), 0.075, hexa('#3d2a1c'), sub=2)
    for s in (1, -1):
        p.boule((0.33, 0.055 * s, 0.05), 0.035, NOIR, sub=2, mat='luisant')
        a0 = Vector((0.35, 0.03 * s, 0.08))
        p.tube([a0, a0 + Vector((0.14, 0.05 * s, 0.14)), a0 + Vector((0.24, 0.09 * s, 0.2))], [0.01, 0.009, 0.009], NOIR, seg=5)
        p.boule(a0 + Vector((0.25, 0.09 * s, 0.205)), 0.022, NOIR, sub=1)
        for x in (0.2, 0.1, 0.0):
            patte(p, (x, 0.04 * s, -0.03), (x + 0.03, 0.14 * s, -0.08), (x + 0.02, 0.15 * s, -0.22), r=0.009)
    p.objet('corps', racine)
    for s, cote in ((1, 'g'), (-1, 'd')):
        w = Piece('aileron')

        def lobe(a0, a1, R, forme):
            def f(u, v):
                a = a0 + (a1 - a0) * v
                r = R * u * forme(v)
                return (r * math.cos(a), s * r * math.sin(a), 0.03 * u * math.sin(v * math.pi))
            return f

        def teinte(u, v):
            c = mel(hexa('#ffd23a'), hexa('#ff7a1a'), u * 0.9)
            c = mel(c, hexa('#2a1a12'), lisse(0.8, 0.9, u))                      # le bord sombre
            d = min(math.hypot(u - 0.88, v - 0.3), math.hypot(u - 0.88, v - 0.55), math.hypot(u - 0.88, v - 0.78))
            c = mel(BLANC, c, lisse(0.0, 0.07, d))                               # des points clairs au bord
            return mel(hexa('#8a4a17'), c, lisse(0.0, 0.25, u))
        w.surface(lobe(0.25, 1.75, 0.78, lambda v: 0.72 + 0.28 * math.sin(math.pi * v) ** 0.5), 9, 12, teinte)   # l'aile avant
        w.surface(lobe(1.7, 2.75, 0.58, lambda v: 0.75 + 0.25 * math.sin(math.pi * v) ** 0.5), 8, 10, teinte)    # l'aile arrière
        w.objet('aile_' + cote, racine, (0.02, 0.03 * s, 0.06))


def coccinelle():
    racine = repere('coccinelle')
    p = Piece()
    points = [(0.0, 0.0, 0.16)] + [(x, y * s, r) for s in (1, -1) for x, y, r in ((0.5, 0.42, 0.17), (-0.05, 0.62, 0.19), (-0.55, 0.36, 0.16))]

    def robe(nrm):
        if nrm.z < -0.02:
            return NOIR
        c = mel(hexa('#c8140f'), hexa('#ff3b24'), lisse(0.0, 1.0, nrm.z))
        d = min(math.hypot(nrm.x - q[0], nrm.y - q[1]) - q[2] for q in points)
        c = mel(NOIR, c, lisse(-0.02, 0.04, d))                                  # ses sept points
        return mel(hexa('#7a0d0a'), c, lisse(0.0, 0.035, abs(nrm.y)) if nrm.x < 0.75 else 1)   # la fente entre les deux élytres
    p.boule((0, 0, 0.06), (0.42, 0.36, 0.3), robe, sub=5, mat='luisant')
    p.boule((0, 0, 0.05), (0.38, 0.32, 0.08), NOIR, sub=2)
    # le corselet et la tête, noirs avec deux taches blanches
    p.boule((0.33, 0, 0.1), (0.17, 0.25, 0.17), lambda nrm: mel(NOIR, BLANC, lisse(0.55, 0.7, abs(nrm.y)) * lisse(-0.2, 0.3, nrm.x)), sub=4, mat='luisant')
    p.boule((0.47, 0, 0.07), (0.1, 0.14, 0.1), NOIR, sub=3, mat='luisant')
    for s in (1, -1):
        p.boule((0.53, 0.07 * s, 0.1), 0.035, BLANC, sub=2, mat='lueur')
        p.boule((0.555, 0.075 * s, 0.105), 0.018, NOIR, sub=1, mat='lueur')
        a0 = Vector((0.54, 0.05 * s, 0.14))
        p.tube([a0, a0 + Vector((0.08, 0.05 * s, 0.07)), a0 + Vector((0.13, 0.1 * s, 0.08))], [0.012, 0.011, 0.016], NOIR, seg=5)
        for x in (0.26, 0.02, -0.22):
            patte(p, (x, 0.2 * s, 0.02), (x + 0.03, 0.42 * s, 0.0), (x + 0.02, 0.47 * s, -0.12), r=0.018, couleur=NOIR)
    p.objet('corps', racine)


def libellule():
    racine = repere('libellule')
    p = Piece()
    bleu, turq = hexa('#1576d6'), hexa('#39d0e6')
    p.tube([(0.1, 0, 0.0), (-0.1, 0, 0.0), (-0.5, 0, -0.01), (-0.9, 0, -0.02), (-1.3, 0, -0.03), (-1.42, 0, -0.03)], [0.07, 0.065, 0.045, 0.04, 0.04, 0.0],
           lambda t, a, co: mel(bleu, turq, lisse(0.3, 0.7, 0.5 + 0.5 * math.sin(t * 9 * TAU))), seg=8, mat='luisant')
    p.boule((0.2, 0, 0.03), (0.2, 0.14, 0.15), lambda nrm: mel(hexa('#0f4f9c'), turq, lisse(-0.5, 0.8, nrm.z)), sub=3, mat='luisant')
    p.boule((0.44, 0, 0.03), (0.1, 0.12, 0.1), bleu, sub=2, mat='luisant')
    for s in (1, -1):
        p.boule((0.47, 0.085 * s, 0.07), (0.1, 0.1, 0.11), hexa('#0c6b4f'), sub=3, mat='luisant')
        p.boule((0.54, 0.11 * s, 0.11), 0.02, BLANC, sub=1, mat='lueur')
        for x in (0.33, 0.24, 0.14):
            patte(p, (x, 0.06 * s, -0.08), (x + 0.06, 0.2 * s, -0.14), (x + 0.1, 0.18 * s, -0.3), r=0.011, couleur=NOIR)
    p.objet('corps', racine)
    for s, cote in ((1, 'g'), (-1, 'd')):
        w = Piece('aile')
        for x0, L, penche in ((0.08, 1.15, 0.12), (-0.12, 1.05, -0.14)):
            def f(u, v, x0=x0, L=L, penche=penche):
                larg = 0.2 * math.sin(math.pi * u ** 0.75) ** 0.6
                return (x0 + penche * L * u + (2 * v - 1) * larg * 0.5, s * L * u, 0.03 * u)
            w.surface(f, 9, 3, lambda u, v: mel(hexa('#e6f7ff'), hexa('#8fd0ea'), lisse(0.55, 1.0, u) * 0.8 + 0.2 * abs(2 * v - 1)))
        w.objet('aile_' + cote, racine, (0.2, 0.07 * s, 0.14))


def araignee():
    racine = repere('araignee')
    p = Piece()
    brun, caramel = hexa('#8a5a2b'), hexa('#d9a25a')

    def croix(nrm):                       # la croix claire de l'épeire, sur le dos
        c = mel(hexa('#7a4a22'), caramel, lisse(-0.4, 0.9, nrm.z))
        if nrm.z > 0.2:
            d = min(abs(nrm.y) + max(0, abs(nrm.x) - 0.55) * 3, abs(nrm.x - 0.15) + max(0, abs(nrm.y) - 0.38) * 3)
            c = mel(BLANC, c, lisse(0.05, 0.13, d))
        return c
    p.boule((-0.34, 0, 0.1), (0.36, 0.32, 0.29), croix, sub=4)                   # l'abdomen
    p.boule((0.12, 0, 0.04), (0.22, 0.2, 0.15), lambda nrm: mel(brun, caramel, lisse(-0.3, 1, nrm.z)), sub=3)   # tête et thorax soudés
    for s in (1, -1):
        for x, y, r in ((0.3, 0.05, 0.034), (0.27, 0.12, 0.026)):
            p.boule((x, y * s, 0.1), r, NOIR, sub=2, mat='luisant')
            p.boule((x + r * 0.7, y * s, 0.1 + r * 0.5), r * 0.3, BLANC, sub=1, mat='lueur')
        p.tube([(0.3, 0.05 * s, 0.0), (0.38, 0.06 * s, -0.03), (0.4, 0.05 * s, -0.1)], [0.03, 0.028, 0.01], brun, seg=6)
        # huit pattes : quatre de chaque côté, arquées, rayées
        for i, (ax, portee) in enumerate(((0.9, 0.95), (0.3, 0.85), (-0.35, 0.8), (-0.95, 1.0))):
            d = Vector((math.sin(ax) * 0.9, s * math.cos(ax * 0.8), 0))
            a = Vector((0.16 - 0.07 * i, 0.12 * s, 0.03))
            g = a + d * portee * 0.45 + Vector((0, 0, 0.3))
            pied = a + d * portee + Vector((0, 0, -0.2))
            p.tube([a, (a + g) / 2 + Vector((0, 0, 0.07)), g, (g + pied) / 2 + d * 0.05, pied], [0.035, 0.03, 0.027, 0.022, 0.012],
                   lambda t, an, co: mel(brun, caramel, lisse(0.35, 0.65, 0.5 + 0.5 * math.sin(t * 5 * TAU))), seg=6)
    p.objet('corps', racine)


def escargot():
    racine = repere('escargot')
    p = Piece()
    peau, clair = hexa('#c9a06a'), hexa('#ecd3a6')
    # le pied, qui ondule, et les deux paires de tentacules
    p.tube([(0.75, 0, 0.1), (0.6, 0, 0.11), (0.3, 0, 0.1), (-0.2, 0, 0.09), (-0.6, 0, 0.06), (-0.85, 0, 0.03)],
           [(0.0, 0.0), (0.13, 0.11), (0.17, 0.1), (0.18, 0.09), (0.12, 0.06), (0.0, 0.0)],
           lambda t, a, co: mel(peau, clair, lisse(-0.2, -1, math.sin(a))), seg=10, base=(Y, Z))
    p.tube([(0.5, 0, 0.12), (0.62, 0, 0.3), (0.7, 0, 0.4)], [0.12, 0.11, 0.1], peau, seg=10)
    p.boule((0.7, 0, 0.4), (0.13, 0.12, 0.11), peau, sub=3)
    for s in (1, -1):
        b = Vector((0.72, 0.06 * s, 0.47))
        p.tube([b, b + Vector((0.05, 0.03 * s, 0.14)), b + Vector((0.08, 0.06 * s, 0.26))], [0.025, 0.02, 0.018], peau, seg=6)
        p.boule(b + Vector((0.08, 0.06 * s, 0.28)), 0.04, NOIR, sub=2, mat='luisant')
        c = Vector((0.8, 0.05 * s, 0.38))
        p.tube([c, c + Vector((0.08, 0.02 * s, -0.01))], [0.018, 0.012], peau, seg=5)
    # la coquille : un tube qui s'enroule en spirale
    pts, ray = [], []
    tours, n = 2.6, 70
    for i in range(n + 1):
        t = i / n
        a = t * tours * TAU
        R = 0.03 + 0.4 * t ** 1.15
        pts.append((-0.08 - R * math.cos(a) * 0.98, 0.0 + 0.1 * (1 - t), 0.52 + R * math.sin(a)))
        ray.append(0.0 if i == 0 else 0.05 + 0.22 * t)
    p.tube(pts, ray, lambda t, a, co: mel(hexa('#b4672c'), hexa('#f1c27a'), lisse(0.3, 0.7, 0.5 + 0.5 * math.sin(t * 34))), seg=12, mat='luisant')
    p.objet('corps', racine)


# ---------------------------------------------------------------- les fleurs

def petale(p, ang, L, W, r0, z0, monte, couleur, creux=0.0, nu=7, nv=6, forme=None, mat=None):
    ca, sa = math.cos(ang), math.sin(ang)
    forme = forme or (lambda u: math.sin(math.pi * u ** 0.6) ** 0.7)

    def f(u, v):
        s = 2 * v - 1
        w = W * forme(u)
        r = r0 + L * u
        z = z0 + monte(u) + creux * s * s * w
        return (ca * r - sa * s * w, sa * r + ca * s * w, z)
    p.surface(f, nu, nv, couleur, mat=mat)


def tige(p, h, courbe=0.25, r=0.05, feuilles=2, graine=0):
    """La tige monte en se penchant un peu ; renvoie le sommet et la direction du haut."""
    pts = []
    for i in range(9):
        t = i / 8
        pts.append((courbe * math.sin(t * 1.9 + graine) * t, courbe * 0.6 * math.sin(t * 2.6 + graine * 2) * t, h * t))
    p.tube(pts, [r * (1.25 - 0.4 * i / 8) for i in range(9)], lambda t, a, co: mel(VERT_F, VERT, t), seg=7)
    for k in range(feuilles):
        t = 0.18 + 0.3 * k
        i = int(t * 8)
        base = Vector(pts[i])
        ang = graine * 3 + k * 2.4
        petale(p, ang, 0.55 + 0.1 * k, 0.16, 0.02, base.z,
               lambda u, base=base: 0.42 * math.sin(u * 1.9) - 0.1 * u * u, lambda u, v: mel(VERT_F, VERT_C, u * 0.8 + 0.2 * abs(2 * v - 1)),
               creux=-0.35, nu=6, nv=4, forme=lambda u: math.sin(math.pi * u ** 0.75) ** 0.8)
        # la feuille est dessinée autour de l'axe : on la ramène contre la tige
        for vtx in p.bm.verts[-(7 * 5):]:
            vtx.co.x += base.x; vtx.co.y += base.y
    return Vector(pts[-1])


def fleur(nom, h, dessine, courbe=0.25, feuilles=2, graine=0.0, r_tige=0.05):
    racine = repere(nom)
    t = Piece()
    haut = tige(t, h, courbe, r_tige, feuilles, graine)
    t.objet('tige', racine)
    c = Piece()
    dessine(c)
    c.objet('corolle', racine, haut)
    repere('coeur', racine, haut + Vector((0, 0, 0.12)))


def coquelicot(c):
    rouge, vif = hexa('#d81e12'), hexa('#ff4a2a')
    for k in range(4):
        petale(c, k * TAU / 4 + 0.3 + (0.2 if k % 2 else 0), 0.78, 0.6, 0.02, 0.02 * (k % 2),
               lambda u: 0.34 * math.sin(u * 1.75) + 0.02 * math.sin(u * 20),
               lambda u, v: mel(NOIR, mel(rouge, vif, u), lisse(0.1, 0.3, u)), creux=0.22, nu=8, nv=8,
               forme=lambda u: math.sin(math.pi * u ** 0.5) ** 0.55 * (1 + 0.04 * math.sin(u * 30)))
    c.boule((0, 0, 0.12), (0.12, 0.12, 0.14), lambda nrm: mel(hexa('#5c7a2a'), hexa('#a8c24a'), lisse(-0.5, 1, nrm.z)), sub=2)
    for k in range(14):
        a = k * TAU / 14
        c.tube([(0.1 * math.cos(a), 0.1 * math.sin(a), 0.04), (0.2 * math.cos(a), 0.2 * math.sin(a), 0.17)], [0.012, 0.01], NOIR, seg=4)
        c.boule((0.21 * math.cos(a), 0.21 * math.sin(a), 0.18), 0.03, hexa('#3a3340'), sub=1)


def pissenlit():
    """Le pissenlit : une rosette de feuilles dentées au sol, une tige creuse, un pompon de languettes jaunes."""
    racine = repere('pissenlit')
    t = Piece()
    h = 1.5
    t.tube([(0, 0, 0), (0.05, 0.02, h * 0.5), (0.0, 0.0, h)], [0.055, 0.05, 0.045], lambda tt, a, co: mel(hexa('#7fae4a'), hexa('#b7d67a'), tt), seg=7)
    for k in range(7):
        petale(t, k * TAU / 7 + 0.2, 0.95, 0.2, 0.03, 0.02, lambda u: 0.3 * math.sin(u * 2.2), lambda u, v: mel(VERT_F, VERT, u * 0.7 + 0.3 * abs(2 * v - 1)),
               creux=-0.25, nu=12, nv=4, forme=lambda u: math.sin(math.pi * u ** 0.8) ** 0.6 * (0.62 + 0.38 * abs(math.sin(u * 16))))
    t.objet('tige', racine)
    c = Piece()
    for n, L, z0, leve in ((24, 0.5, 0.0, 0.05), (20, 0.4, 0.04, 0.3), (14, 0.28, 0.07, 0.62), (8, 0.16, 0.09, 1.0)):
        for k in range(n):
            petale(c, k * TAU / n + L * 7, L, 0.055, 0.04, z0, lambda u, leve=leve, L=L: leve * L * u,
                   lambda u, v, leve=leve: mel(hexa('#f7a400'), hexa('#ffe32a'), lisse(0.0, 0.8, u) * (1 - 0.25 * leve)), nu=3, nv=2,
                   forme=lambda u: (0.55 + 0.45 * math.sin(math.pi * u ** 0.8)) * (1.0 if u < 0.99 else 0.6))
    c.boule((0, 0, 0.08), (0.09, 0.09, 0.07), hexa('#f29a00'), sub=2)
    c.boule((0, 0, -0.07), (0.15, 0.15, 0.12), lambda nrm: mel(VERT_F, VERT, lisse(-1, 1, nrm.z)), sub=2)
    c.objet('corolle', racine, (0, 0, h))
    repere('coeur', racine, (0, 0, h + 0.12))


def bleuet(c):
    bleu, ciel = hexa('#2a52e0'), hexa('#5d8dff')
    for k in range(9):                    # la couronne de grandes fleurs en trompette, aux bouts dentelés
        a = k * TAU / 9
        petale(c, a, 0.62, 0.24, 0.08, 0.02, lambda u: 0.26 * math.sin(u * 1.5),
               lambda u, v: mel(hexa('#3b2bb0'), mel(bleu, ciel, u), lisse(0.0, 0.35, u)), creux=0.4, nu=6, nv=6,
               forme=lambda u: (0.25 + 0.75 * u ** 1.3) * (1.0 if u < 0.97 else 0.0) + 0.0)
    for k in range(9):
        a = k * TAU / 9 + TAU / 18
        petale(c, a, 0.36, 0.14, 0.04, 0.1, lambda u: 0.3 * math.sin(u * 1.5),
               lambda u, v: mel(hexa('#5a2bb0'), ciel, u), creux=0.4, nu=5, nv=4, forme=lambda u: (0.3 + 0.7 * u) * (1.0 if u < 0.97 else 0.0))
    c.boule((0, 0, 0.1), (0.13, 0.13, 0.13), lambda nrm: mel(hexa('#3a1c7a'), hexa('#8a4fd0'), lisse(-0.2, 1, nrm.z)), sub=2,
            forme=lambda nrm: 1 + 0.15 * bruit(nrm.x * 8, nrm.y * 8, nrm.z * 8))
    c.boule((0, 0, -0.1), (0.13, 0.13, 0.17), lambda nrm: mel(VERT_F, hexa('#6a7a3a'), 0.5 + 0.5 * math.sin(nrm.z * 14)), sub=2)   # le calice écailleux


def marguerite(c):
    for k in range(17):
        a = k * TAU / 17
        petale(c, a, 0.6, 0.105, 0.12, 0.0 + 0.012 * (k % 2), lambda u: 0.07 * math.sin(u * 2.4) - 0.05 * u * u,
               lambda u, v: mel(hexa('#f1ecd8'), BLANC, lisse(0.0, 0.4, u)), creux=-0.5, nu=6, nv=4,
               forme=lambda u: (0.5 + 0.5 * math.sin(math.pi * u ** 0.8) ** 0.6) * (1.0 if u < 0.985 else 0.35))
    c.boule((0, 0, 0.03), (0.2, 0.2, 0.11), lambda nrm: mel(hexa('#f29a00'), hexa('#ffd21a'), lisse(-0.1, 1, nrm.z)), sub=3,
            forme=lambda nrm: 1 + 0.06 * bruit(nrm.x * 14, nrm.y * 14, nrm.z * 14))
    c.boule((0, 0, -0.04), (0.16, 0.16, 0.08), VERT, sub=2)


def lavande_epi(c, base, h, penche, graine):
    """Un épi de lavande : une tige fine et, en haut, des étages de petites fleurs violettes."""
    pts = [base + Vector((penche[0] * t * t, penche[1] * t * t, h * t)) for t in (0, 0.25, 0.5, 0.75, 1.0)]
    c.tube(pts, [0.03, 0.028, 0.026, 0.024, 0.02], lambda t, a, co: mel(hexa('#5e8a4a'), hexa('#8aa870'), t), seg=6)
    for e in range(8):
        t = 0.52 + 0.06 * e
        centre = base + Vector((penche[0] * t * t, penche[1] * t * t, h * t))
        n = 5 if e < 6 else 3
        for k in range(n):
            a = k * TAU / n + e * 0.7 + graine
            r = 0.085 * (1 - 0.06 * e)
            c.boule(centre + Vector((r * math.cos(a), r * math.sin(a), 0.02 * math.sin(k * 5 + e))), (0.07, 0.07, 0.085),
                    lambda nrm, e=e: mel(hexa('#6a3fc0'), hexa('#b48cf2'), lisse(-0.6, 1, nrm.z) * (0.6 + 0.05 * e)), sub=1)
    return pts[-1]


def lavande():
    racine = repere('lavande')
    t = Piece()
    for k in range(9):                     # une touffe de feuilles grises
        a = k * TAU / 9
        petale(t, a, 0.7, 0.06, 0.03, 0.0, lambda u: 0.75 * math.sin(u * 1.3), lambda u, v: mel(hexa('#5e8a4a'), hexa('#a9c29a'), u),
               creux=-0.5, nu=5, nv=2, forme=lambda u: math.sin(math.pi * u ** 0.7) ** 0.7)
    t.objet('tige', racine)
    c = Piece()
    h = 1.55
    lavande_epi(c, Vector((0, 0, -h)), h, (0.0, 0.0), 0)
    lavande_epi(c, Vector((0.05, 0.03, -h)), h * 0.9, (0.42, 0.1), 1)
    lavande_epi(c, Vector((-0.04, 0.04, -h)), h * 0.86, (-0.36, 0.2), 2)
    lavande_epi(c, Vector((0, -0.05, -h)), h * 0.82, (0.02, -0.4), 3)
    c.objet('corolle', racine, (0, 0, h))
    repere('coeur', racine, (0, 0, h + 0.02))


def pousse():
    """Une jeune pousse : ce qu'on voit juste après avoir semé."""
    racine = repere('pousse')
    p = Piece()
    p.tube([(0, 0, 0), (0.01, 0, 0.18), (0, 0, 0.34)], [0.03, 0.025, 0.02], VERT_C, seg=6)
    for s in (0, math.pi):
        petale(p, s, 0.26, 0.11, 0.0, 0.33, lambda u: 0.12 * math.sin(u * 2), lambda u, v: mel(VERT, VERT_C, u), creux=-0.3, nu=5, nv=4)
    p.objet('tige', racine)


# ---------------------------------------------------------------- la ruche et le décor

def ruche():
    racine = repere('ruche')
    p = Piece('bois')
    bois = hexa('#b98a55')
    # le support
    for x in (-1.25, 1.25):
        for y in (-1.0, 1.0):
            p.boite((x, y, 0.38), (0.22, 0.22, 0.76), mel(bois, BRUN, 0.35))
    p.boite((0, 0, 0.8), (3.1, 2.6, 0.12), mel(bois, BRUN, 0.2))
    # le plancher, qui dépasse devant : la planche d'envol
    p.boite((0, -0.55, 0.93), (3.2, 3.9, 0.14), hexa('#d9b27a'))
    p.boite((0, -2.2, 0.82), (3.2, 0.9, 0.1), hexa('#d9b27a'), rot=rot('X', 0.33))
    # trois caisses de planches peintes : le corps de ruche (où vit la reine) et deux hausses (le grenier à miel)
    z = 1.0
    for haut, teinte in ((1.55, hexa('#f7cf5a')), (1.05, hexa('#7cc4ea')), (1.05, hexa('#f48a6a'))):
        n = round(haut / 0.52)
        e = haut / n
        for i in range(n):
            c = mel(teinte, BLANC if i % 2 else BRUN, 0.07)
            p.boite((0, 0.3, z + e * (i + 0.5)), (3.0 - 0.012 * (i % 2), 2.6 - 0.012 * (i % 2), e - 0.025), c)
        p.boite((0, 0.3, z + haut - 0.012), (2.96, 2.56, 0.03), mel(teinte, BRUN, 0.45))          # l'ombre du joint
        for s in (1, -1):                                                                        # les poignées
            p.boite((1.5 * s, 0.3, z + haut * 0.62), (0.05, 0.8, 0.16), mel(teinte, BRUN, 0.5))
        z += haut
    # l'entrée : une fente sombre, en bas
    p.boite((0, -1.0, 1.13), (1.9, 0.05, 0.2), hexa('#1d130b'))
    p.boite((0, -1.02, 1.27), (2.1, 0.07, 0.07), mel(hexa('#f7cf5a'), BRUN, 0.45))
    # le toit à deux pentes
    toit, toit_f = hexa('#c2543a'), hexa('#8f3a28')
    pente = 0.5
    for s in (1, -1):
        p.boite((0.86 * s, 0.3, z + 0.52), (2.05, 3.2, 0.13), toit, rot=rot('Y', pente * s))
        p.boite((0.86 * s, 0.3, z + 0.6), (2.05, 3.26, 0.03), toit_f, rot=rot('Y', pente * s))
    p.boite((0, 0.3, z + 1.02), (0.3, 3.3, 0.12), toit_f)
    for y in (-1.0, 1.6):                                                                        # les deux pignons
        p.surface(lambda u, v, y=y: ((2 * v - 1) * 1.5 * (1 - u), y, z + u * 0.86), 1, 1, hexa('#f3e3c0'), lisse_=False)
    p.objet('caisse', racine)
    repere('entree', racine, (0, -1.6, 1.12))
    repere('toit', racine, (0, 0.3, z + 1.1))


def arbre():
    """Un pommier : au printemps il est en fleurs, plus tard il porte des pommes (grâce aux abeilles !)."""
    racine = repere('pommier')
    p = Piece('bois')
    ecorce = lambda t, a, co: mel(hexa('#5a3a22'), hexa('#8a6238'), 0.5 + 0.5 * bruit(co.x * 2, co.y * 2, co.z * 3))
    p.tube([(0, 0, 0), (0.1, 0, 1.6), (-0.15, 0.1, 3.4), (0.1, 0, 5.2), (0.2, 0, 6.6)], [0.85, 0.62, 0.52, 0.42, 0.25], ecorce, seg=10)
    for d in ((1.9, 0.6, 2.6), (-2.0, -0.4, 2.4), (0.3, 1.9, 2.8), (-0.3, -1.8, 2.5)):
        p.tube([(0, 0, 3.6), (d[0] * 0.55, d[1] * 0.55, 3.6 + d[2] * 0.45), (d[0], d[1], 3.6 + d[2])], [0.34, 0.26, 0.14], ecorce, seg=7)
    for k in range(7):                       # les racines qui s'accrochent
        a = k * TAU / 7 + 0.3
        p.tube([(0.5 * math.cos(a), 0.5 * math.sin(a), 0.5), (1.0 * math.cos(a), 1.0 * math.sin(a), 0.12), (1.5 * math.cos(a), 1.5 * math.sin(a), -0.1)],
               [0.3, 0.2, 0.05], ecorce, seg=6)
    p.objet('tronc', racine)
    f = Piece()
    boules = [(0, 0, 7.6, 3.0), (2.3, 0.6, 6.7, 2.2), (-2.3, -0.4, 6.6, 2.3), (0.4, 2.2, 6.8, 2.1), (-0.3, -2.2, 6.6, 2.1), (1.4, -1.4, 8.2, 1.9), (-1.5, 1.5, 8.3, 1.9),
              (0.2, 0.2, 9.4, 1.9), (3.3, -0.9, 5.9, 1.4), (-3.4, 0.9, 5.8, 1.4)]
    for i, (x, y, zz, r) in enumerate(boules):
        f.boule((x, y, zz), (r, r, r * 0.86), lambda nrm, i=i: mel(hexa('#2f7a2a'), hexa('#8fd04a'), lisse(-0.8, 0.9, nrm.z + 0.2 * bruit(nrm.x * 4 + i, nrm.y * 4, nrm.z * 4))),
                sub=3, forme=lambda nrm, i=i: 1 + 0.11 * bruit(nrm.x * 5 + i, nrm.y * 5, nrm.z * 5) + 0.05 * bruit(nrm.x * 11, nrm.y * 11 + i, nrm.z * 11))
    f.objet('feuillage', racine)
    # pommes et fleurs : deux pièces à part, le jeu montre l'une ou l'autre
    pm, fl = Piece('luisant'), Piece()
    k = 0
    for i, (x, y, zz, r) in enumerate(boules):
        for j in range(5):
            k += 1
            a = k * 2.399
            b = -0.5 + 0.9 * ((k * 0.618) % 1)
            d = Vector((math.cos(a) * math.cos(b), math.sin(a) * math.cos(b), math.sin(b) * 0.86))
            c = Vector((x, y, zz)) + d * r * 0.98
            if k % 2:
                pm.boule(c + Vector((0, 0, -0.1)), (0.3, 0.3, 0.27), lambda nrm: mel(hexa('#ffcf3a'), hexa('#e0261a'), lisse(-0.9, 0.3, nrm.z + nrm.x * 0.5)), sub=2)
            else:
                for q in range(5):
                    petale(fl, q * TAU / 5 + k, 0.2, 0.13, 0.02, 0.0, lambda u: 0.04 * u, lambda u, v: mel(hexa('#ff9fc0'), BLANC, lisse(0.0, 0.6, u)), nu=3, nv=2)
                # la fleur est dessinée à plat : on la couche sur le feuillage
                m = Matrix.Translation(c) @ d.to_track_quat('Z', 'Y').to_matrix().to_4x4()
                for vtx in fl.bm.verts[-(5 * 12):]:
                    vtx.co = m @ vtx.co
                fl.boule(c + d * 0.03, 0.05, hexa('#ffd21a'), sub=1)
    pm.objet('pommes', racine)
    fl.objet('fleurs', racine)


def decor():
    # un buisson
    racine = repere('buisson')
    p = Piece()
    for i, (x, y, zz, r) in enumerate(((0, 0, 0.9, 1.3), (1.1, 0.2, 0.75, 1.0), (-1.0, -0.2, 0.7, 1.0), (0.2, 0.9, 0.7, 0.9), (0.1, -0.8, 1.1, 0.9))):
        p.boule((x, y, zz), (r, r, r * 0.85), lambda nrm, i=i: mel(hexa('#2a6e2c'), hexa('#74c04a'), lisse(-0.8, 0.9, nrm.z + 0.2 * bruit(nrm.x * 4 + i, nrm.y * 4, nrm.z * 4))),
                sub=3, forme=lambda nrm, i=i: 1 + 0.12 * bruit(nrm.x * 6 + i, nrm.y * 6, nrm.z * 6))
    for k in range(12):
        a, b = k * 2.399, 0.2 + 0.6 * ((k * 0.618) % 1)
        p.boule((1.5 * math.cos(a) * math.cos(b), 1.2 * math.sin(a) * math.cos(b), 0.8 + 1.0 * math.sin(b)), 0.11, hexa('#ff5a8a'), sub=1)
    p.objet('feuilles', racine)
    # un rocher : une grosse pierre arrondie par la pluie, plus claire au-dessus, avec de la mousse dans les creux
    racine = repere('rocher')
    p = Piece()

    def bosses(nrm, g=0.0):          # de grandes bosses douces, jamais de pointes
        x, y, z = nrm.x, nrm.y, nrm.z
        return (1 + 0.11 * math.sin(2.6 * x + 1.7 * y + g) * math.cos(2.1 * z - 1.3 * x + g) + 0.05 * math.sin(4.7 * y - 3.1 * z + 2 * g + 1)
                + 0.03 * math.sin(7.3 * x + 5.1 * z + g) - 0.1 * lisse(0.2, 1.0, -z))

    def tache(nrm, f, g=0.0):
        return math.sin(f * nrm.x + 1.3 * f * nrm.y * 0.7 + g) * math.cos(f * 0.8 * nrm.y - f * 0.6 * nrm.z + 2 * g + 1)

    def pierre(nrm, g=0.0):
        gris = mel(hexa('#5d656e'), hexa('#a9b0b5'), lisse(-0.7, 0.9, nrm.z + 0.25 * tache(nrm, 3.4, g)))
        gris = mel(gris, hexa('#a89f8f'), 0.35 * lisse(-0.2, 0.8, tache(nrm, 7, g)))      # des veines plus chaudes
        mousse = lisse(0.45, 0.8, nrm.z) * lisse(-0.3, 0.4, tache(nrm, 3.1, g + 1))
        return mel(gris, mel(hexa('#4f8f2e'), hexa('#8cc24a'), lisse(0.6, 1.0, nrm.z)), 0.85 * mousse)

    p.boule((0, 0, 0.45), (1.0, 0.8, 0.62), pierre, sub=4, forme=bosses)
    p.boule((0.72, 0.4, 0.2), (0.45, 0.4, 0.3), lambda nrm: pierre(nrm, 3.0), sub=3, forme=lambda nrm: bosses(nrm, 3.0))
    p.boule((-0.6, -0.5, 0.12), (0.26, 0.22, 0.17), lambda nrm: pierre(nrm, 7.0), sub=2, forme=lambda nrm: bosses(nrm, 7.0))
    p.objet('pierre', racine)
    # un bout de barrière
    racine = repere('barriere')
    p = Piece('bois')
    b1, b2 = hexa('#d9b98a'), hexa('#c2a070')
    for x in (-1.5, 1.5):
        p.boite((x, 0, 0.95), (0.26, 0.26, 1.9), b2)
        p.boule((x, 0, 1.92), (0.18, 0.18, 0.12), b1, sub=1, lisse_=False)
    for zz, tors in ((1.45, 0.02), (0.75, -0.025)):
        p.boite((0, 0, zz), (3.3, 0.1, 0.3), b1, rot=rot('Y', tors))
    p.objet('planches', racine)
    # un champignon
    racine = repere('champignon')
    p = Piece()
    p.tube([(0, 0, 0), (0.02, 0, 0.3), (0, 0, 0.6)], [0.15, 0.11, 0.1], hexa('#f4ead6'), seg=8)
    p.boule((0, 0, 0.6), (0.42, 0.42, 0.3), lambda nrm: (hexa('#f4ead6') if nrm.z < -0.15 else
            mel(BLANC, hexa('#e2452a'), lisse(0.05, 0.11, min(math.hypot(nrm.x - a, nrm.y - b) for a, b in ((0, 0), (0.6, 0.2), (-0.5, 0.45), (-0.2, -0.65), (0.5, -0.5), (0.05, 0.75)))))),
            sub=4, mat='luisant', forme=lambda nrm: 1.0 if nrm.z > -0.15 else 0.75)
    p.objet('chapeau', racine)
    # une coupelle d'eau avec des cailloux, pour que les abeilles boivent sans se noyer
    racine = repere('coupelle')
    p = Piece()
    terre = hexa('#c7693c')
    p.tube([(0, 0, 0), (0, 0, 0.05), (0, 0, 0.22), (0, 0, 0.26)], [0.8, 0.95, 1.1, 1.14], terre, seg=20, ferme=(True, False))
    p.tube([(0, 0, 0.26), (0, 0, 0.2)], [1.02, 0.98], mel(terre, BRUN, 0.3), seg=20, ferme=(False, False))
    for k in range(9):
        a, r = k * 2.399, 0.25 + 0.55 * ((k * 0.618) % 1)
        p.boule((r * math.cos(a), r * math.sin(a), 0.2), (0.2, 0.17, 0.1), mel(hexa('#8d949c'), hexa('#d8dce0'), (k * 0.37) % 1), sub=1, lisse_=False)
    p.objet('pot', racine)
    e = Piece('eau')
    e.tube([(0, 0, 0.19), (0, 0, 0.2)], [1.0, 0.0], hexa('#5fc3ee'), seg=20, ferme=(False, False))
    e.objet('eau', racine)


if __name__ == '__main__':
    vide_tout()
    abeille('abeille'); abeille('reine', 'reine'); abeille('faux_bourdon', 'male')
    larve(); papillon(); coccinelle(); libellule(); araignee(); escargot()
    fleur('coquelicot', 2.2, coquelicot, courbe=0.3, graine=0.4, r_tige=0.045)
    fleur('bleuet', 2.0, bleuet, courbe=0.22, graine=2.9, r_tige=0.04)
    fleur('marguerite', 1.85, marguerite, courbe=0.18, graine=4.1, r_tige=0.045)
    lavande(); pissenlit(); pousse(); ruche(); arbre(); decor()
    exporte('ruche')
