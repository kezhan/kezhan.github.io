"""Tous les modèles 3D de « La grande plongée », fabriqués dans Blender puis exportés en GLB.

    pip install bpy                      # (essayé avec Blender 5.3 ; ou : blender --background --python outils/modeles.py)
    python3 outils/modeles.py            # refait tout ../modeles/
    python3 outils/modeles.py requin     # un seul
    PLONGEE_SORTIE=/tmp/essai python3 outils/modeles.py   # écrit ailleurs, pour comparer sans toucher au jeu

Chaque GLB est ensuite allégé par outils/alleger.py (appelé tout seul à l'export).

Chaque animal mesure environ 2 unités de long, nez vers +X ; le jeu choisit sa taille.
"""
import math
import random
import sys

sys.dont_write_bytecode = True   # pas de __pycache__ dans le dépôt
sys.path.insert(0, __import__('os').path.dirname(__import__('os').path.abspath(__file__)))
from atelier import *  # noqa: E402,F401

sin, cos, pi = math.sin, math.cos, math.pi


def onde(t, amp, dephasage=0.0):
    return amp * sin(t * TAU - dephasage)


def nage_poisson(amps=(0.05, 0.14, 0.22, 0.3), axe=Z, noms=('corps', 'q1', 'q2', 'q3')):
    """Une vague qui court de la tête à la queue. axe=Z : la queue bat de côté (poissons) ;
    axe=Y : elle bat de haut en bas (dauphins, baleines)."""
    def anim(t):
        return {n: [(axe, onde(t, a * (-1 if i == 0 else 1), 0.7 * i))] for i, (n, a) in enumerate(zip(noms, amps))}
    return anim


# --------------------------------------------------------------------------- poissons
def requin():
    m = Modele('requin')
    dos, ventre = hexa('#5d7c90'), hexa('#f4f6f4')
    m.chaine('x', ['corps', 'q1', 'q2', 'q3'], [1.0, 0.2, -0.2, -0.55, -1.1], flou=0.12)
    sts = affine([(1.0, 0.0, 0, 0), (0.93, 0.0, 0.06, 0.05), (0.72, 0.01, 0.135, 0.125), (0.42, 0.02, 0.185, 0.2),
                  (0.1, 0.02, 0.19, 0.215), (-0.2, 0.02, 0.15, 0.18), (-0.5, 0.02, 0.085, 0.115),
                  (-0.73, 0.03, 0.035, 0.06), (-0.8, 0.03, 0, 0)], 1)
    m.corps(sts, 12, dos_ventre(dos, ventre, -0.25, 0.3))
    sombre = hexa('#4a6577')
    m.aileron([(0.2, 0.19), (0.02, 0.56), (-0.1, 0.54), (-0.06, 0.4), (-0.1, 0.2)], (0, 0, 0), X, Z, dos, bord=sombre, k=0.8)
    m.aileron([(-0.4, 0.13), (-0.5, 0.25), (-0.56, 0.24), (-0.55, 0.12)], (0, 0, 0), X, Z, dos)
    m.aileron([(-0.7, 0.06), (-0.95, 0.42), (-1.08, 0.56), (-1.02, 0.36), (-0.86, 0.03), (-0.98, -0.2), (-0.9, -0.2),
               (-0.72, -0.02)], (0, 0, 0), X, Z, dos, bord=sombre, k=0.8)
    m.aileron([(-0.42, -0.1), (-0.52, -0.22), (-0.57, -0.2), (-0.54, -0.1)], (0, 0, 0), X, Z, ventre)
    for s in (1, -1):
        m.plaque([(0.42, 0.15 * s, -0.1), (0.3, 0.42 * s, -0.24), (0.08, 0.62 * s, -0.3), (0.12, 0.42 * s, -0.22),
                  (0.2, 0.16 * s, -0.12)], dos, bord=sombre, k=0.8)
        m.plaque([(-0.2, 0.08 * s, -0.15), (-0.32, 0.2 * s, -0.26), (-0.38, 0.17 * s, -0.24), (-0.34, 0.07 * s, -0.15)], dos)
        for k in range(3):   # fentes des branchies
            x = 0.5 - 0.045 * k
            m.plaque([(x, 0.186 * s, 0.07), (x - 0.012, 0.19 * s, 0.0), (x, 0.181 * s, -0.07), (x + 0.008, 0.19 * s, 0.0)], sombre)
    m.yeux((0.78, 0.105, 0.035), 0.03)
    # sourire
    m.plaque([(0.86, 0.07, -0.062), (0.74, 0.115, -0.105), (0.66, 0.0, -0.118), (0.74, -0.115, -0.105), (0.86, -0.07, -0.062),
              (0.72, 0.0, -0.095)], hexa('#7a2e3a'))
    exporte('requin', m.termine(nage_poisson((0.05, 0.12, 0.2, 0.28))))


def clown():
    m = Modele('clown')
    orange, blanc, noir = hexa('#ff6a13'), hexa('#fffdf6'), hexa('#1b1412')
    m.chaine('x', ['corps', 'q1', 'q2', 'q3'], [1.0, 0.25, -0.15, -0.5, -1.05], flou=0.1)
    base = [(1.0, 0, 0.0, 0.0), (0.93, 0, 0.075, 0.12), (0.75, 0, 0.14, 0.25), (0.4, 0, 0.17, 0.33), (0.0, 0, 0.16, 0.32),
            (-0.35, 0, 0.105, 0.22), (-0.6, 0, 0.055, 0.125), (-0.7, 0, 0.0, 0.0)]
    bandes = [(0.7, 0.5), (0.1, -0.1), (-0.48, -0.6)]
    xs = [1.0, 0.94, 0.84, 0.73, 0.7, 0.6, 0.5, 0.47, 0.36, 0.24, 0.13, 0.1, 0.0, -0.1, -0.13, -0.24, -0.36, -0.45,
          -0.48, -0.54, -0.6, -0.63, -0.7]
    sts = profil(base, xs)
    sts[0] = (1.0, 0, 0, 0); sts[-1] = (-0.7, 0, 0, 0)

    def couleur(t, a, co):
        for hi, lo in bandes:
            if lo < co.x < hi:
                return blanc
            if lo - 0.035 < co.x < hi + 0.035:
                return noir
        return orange
    m.corps(sts, 12, couleur, par_face=True)
    m.aileron([(0.5, 0.3), (0.4, 0.47), (0.2, 0.5), (0.06, 0.4), (-0.04, 0.34), (-0.18, 0.44), (-0.38, 0.4), (-0.46, 0.2),
               (0.0, 0.25)], (0, 0, 0), X, Z, orange, bord=noir, k=0.84)
    m.aileron([(-0.6, 0.1), (-0.78, 0.22), (-0.95, 0.16), (-1.02, 0), (-0.95, -0.16), (-0.78, -0.22), (-0.6, -0.1)],
              (0, 0, 0), X, Z, orange, bord=noir, k=0.8)
    m.aileron([(-0.1, -0.28), (-0.2, -0.46), (-0.4, -0.42), (-0.45, -0.2)], (0, 0, 0), X, Z, orange, bord=noir, k=0.78)
    for s in (1, -1):
        m.plaque([(0.36, 0.165 * s, -0.02), (0.26, 0.36 * s, 0.06), (0.14, 0.42 * s, -0.04), (0.14, 0.36 * s, -0.16),
                  (0.26, 0.17 * s, -0.14)], orange, bord=noir, k=0.8)
        m.plaque([(0.3, 0.06 * s, -0.3), (0.2, 0.16 * s, -0.48), (0.08, 0.14 * s, -0.46), (0.12, 0.05 * s, -0.31)], orange,
                 bord=noir, k=0.78)
    m.yeux((0.8, 0.105, 0.07), 0.05)
    m.plaque([(0.985, 0.03, -0.03), (0.93, 0.07, -0.06), (0.9, 0.0, -0.085), (0.93, -0.07, -0.06), (0.985, -0.03, -0.03),
              (0.93, 0, -0.055)], hexa('#8a2a12'))
    exporte('clown', m.termine(nage_poisson((0.07, 0.16, 0.24, 0.34))))


def lanterne():
    m = Modele('lanterne')
    dos, flanc, ventre = hexa('#1f2a44'), hexa('#8fa6bd'), hexa('#3a4863')
    m.chaine('x', ['corps', 'q1', 'q2', 'q3'], [1.0, 0.3, -0.1, -0.45, -1.0], flou=0.1)
    sts = affine([(1.0, -0.02, 0, 0), (0.93, -0.01, 0.07, 0.1), (0.7, 0.0, 0.125, 0.2), (0.4, 0.0, 0.125, 0.205),
                  (0.0, 0.0, 0.095, 0.155), (-0.4, 0.0, 0.05, 0.08), (-0.66, 0.0, 0.025, 0.04), (-0.72, 0, 0, 0)], 1)

    def couleur(t, a, co):
        h = sin(a)
        return mel(mel(ventre, flanc, lisse(-0.9, -0.3, h)), dos, lisse(0.2, 0.8, h))
    m.corps(sts, 10, couleur)
    nag = hexa('#5d7592')
    m.aileron([(0.2, 0.19), (0.1, 0.36), (-0.1, 0.3), (-0.15, 0.14)], (0, 0, 0), X, Z, nag)
    m.aileron([(-0.36, 0.085), (-0.42, 0.14), (-0.48, 0.07)], (0, 0, 0), X, Z, nag)
    m.aileron([(-0.05, -0.15), (-0.15, -0.3), (-0.35, -0.2), (-0.42, -0.07)], (0, 0, 0), X, Z, nag)
    m.aileron([(-0.64, 0.0), (-0.86, 0.2), (-1.0, 0.27), (-0.88, 0.0), (-1.0, -0.27), (-0.86, -0.2)], (0, 0, 0), X, Z, nag)
    for s in (1, -1):
        m.plaque([(0.42, 0.125 * s, -0.06), (0.3, 0.24 * s, -0.14), (0.16, 0.25 * s, -0.2), (0.28, 0.125 * s, -0.12)], nag)
        # les photophores : de petits organes qui fabriquent de la lumière, alignés sous le ventre
        lum = hexa('#8ff4ff')
        for x, z, y in ((0.74, -0.13, 0.09), (0.6, -0.165, 0.085), (0.46, -0.175, 0.085), (0.32, -0.17, 0.08),
                        (0.18, -0.155, 0.075), (0.04, -0.135, 0.068), (-0.1, -0.115, 0.06), (-0.24, -0.095, 0.05),
                        (-0.38, -0.07, 0.04), (0.84, 0.02, 0.105), (-0.56, 0.0, 0.035)):
            m.boule((x, y * s, z), 0.021, lum, sub=1, mat='lueur')
    m.yeux((0.76, 0.1, 0.06), 0.068, pupille=0.72)
    exporte('lanterne', m.termine(nage_poisson((0.06, 0.15, 0.22, 0.3))))


def baudroie():
    m = Modele('baudroie')
    peau, sombre, bouche = hexa('#6b4038'), hexa('#3a2422'), hexa('#1a070b')
    m.chaine('x', ['corps', 'q1', 'q2'], [1.0, -0.05, -0.4, -1.0], flou=0.12)
    m.ajoute_os('canne', (0.5, 0, 0.42), (0.9, 0, 0.82), 'corps')
    m.ajoute_os('leurre', (1.12, 0, 0.6), (1.2, 0, 0.56), 'canne')
    sts = affine([(0.93, -0.03, 0.0, 0.0), (0.9, -0.03, 0.2, 0.22), (0.72, 0.0, 0.33, 0.37), (0.42, 0.03, 0.385, 0.43),
                  (0.1, 0.03, 0.34, 0.37), (-0.22, 0.02, 0.21, 0.23), (-0.52, 0.02, 0.095, 0.11), (-0.68, 0.02, 0, 0)], 1)

    def couleur(t, a, co):
        if co.x > 0.69 and -0.27 < co.z < 0.13 and abs(co.y) < 0.3:
            return bouche
        return mel(sombre, peau, lisse(-0.7, 0.5, sin(a)) * 0.86 + 0.07 * sin(co.x * 23) * sin(co.z * 17))   # une peau à peine marbrée (trop fort, cela faisait un damier)
    m.corps(sts, 12, couleur, par_face=True)
    dent = hexa('#f3efdc')
    for i in range(7):   # de longues dents fines
        y = -0.24 + 0.08 * i
        xf = 0.905 - 0.9 * y * y
        m.plaque([(xf, y - 0.026, 0.13), (xf, y + 0.026, 0.13), (xf + 0.03, y, -0.02 - 0.03 * (i % 2))], dent)
        if i < 6:
            y2 = y + 0.04
            xf2 = 0.92 - 0.9 * y2 * y2
            m.plaque([(xf2, y2 - 0.026, -0.27), (xf2, y2 + 0.026, -0.27), (xf2 + 0.04, y2, -0.1 + 0.03 * (i % 2))], dent)
    m.yeux((0.7, 0.25, 0.27), 0.05, pupille=0.5)
    nag = hexa('#4a2c2a')
    m.aileron([(-0.6, 0.02), (-0.82, 0.24), (-1.0, 0.16), (-0.94, 0.0), (-1.0, -0.14), (-0.82, -0.2)], (0, 0, 0), X, Z, nag)
    m.aileron([(0.0, 0.38), (-0.12, 0.56), (-0.2, 0.42), (-0.3, 0.5), (-0.36, 0.3)], (0, 0, 0), X, Z, nag)
    m.aileron([(-0.2, -0.22), (-0.36, -0.36), (-0.46, -0.14)], (0, 0, 0), X, Z, nag)
    for s in (1, -1):
        m.plaque([(0.1, 0.33 * s, -0.08), (-0.06, 0.52 * s, -0.02), (-0.16, 0.5 * s, -0.16), (-0.02, 0.33 * s, -0.2)], nag)
    # la canne à pêche et son leurre lumineux
    m.tube([(0.5, 0, 0.42), (0.62, 0, 0.66), (0.86, 0, 0.78), (1.04, 0, 0.7), (1.11, 0, 0.62)],
           [0.028, 0.02, 0.016, 0.014, 0.014], 5, sombre,
           os=lambda co: {'canne': lisse(0.45, 0.8, co.x), 'corps': 1 - lisse(0.45, 0.8, co.x)})
    m.boule((1.12, 0, 0.6), 0.062, hexa('#b8fbff'), sub=2, mat='lueur', os='leurre')

    def anim(t):
        p = nage_poisson((0.04, 0.2, 0.3), noms=('corps', 'q1', 'q2'))(t)
        p['canne'] = [(Y, onde(t, 0.12, 1.0)), (X, onde(t, 0.1, 0.2))]
        return p
    exporte('baudroie', m.termine(anim))


def poisson():
    """Le petit poisson des bancs : blanc, le jeu le teinte ; il ondule dans le shader, sans squelette."""
    m = Modele('poisson')
    m.corps([(1.0, 0, 0, 0), (0.7, 0, 0.1, 0.17), (0.2, 0, 0.13, 0.24), (-0.3, 0, 0.07, 0.14), (-0.62, 0, 0.02, 0.05)], 6,
            dos_ventre((0.5, 0.5, 0.5), (1, 1, 1), 0.2, 0.5), ferme=(True, True))
    m.aileron([(-0.58, 0), (-1.0, 0.3), (-0.86, 0), (-1.0, -0.3)], (0, 0, 0), X, Z, (0.7, 0.7, 0.7))
    m.aileron([(0.3, 0.22), (0.0, 0.42), (-0.2, 0.18)], (0, 0, 0), X, Z, (0.7, 0.7, 0.7))
    for s in (1, -1):
        m.boule((0.72, 0.085 * s, 0.05), 0.04, (0.01, 0.01, 0.012), sub=1)
    exporte('poisson', m.termine(), anim=False)


# --------------------------------------------------------------------------- cétacés
def queue_cetace(m, x, z, env, couleur, creux=0.1, bord=None, ep=0.03):
    pts = [(x + 0.1, 0, z), (x - 0.03, env * 0.5, z), (x - 0.16, env, z), (x - 0.22, env * 0.94, z),
           (x - 0.14, env * 0.45, z), (x - 0.06 - creux * 0.4, 0, z),
           (x - 0.14, -env * 0.45, z), (x - 0.22, -env * 0.94, z), (x - 0.16, -env, z), (x - 0.03, -env * 0.5, z)]
    # Une nageoire en lentille, épaisse au milieu et fine au bord. (Une plaque sans épaisseur disparaissait vue de côté,
    # et le jeu regarde justement les animaux de côté : la queue n'était plus qu'un trait.)
    bm = m.bm
    tour = [bm.verts.new(q) for q in pts]
    faces = []
    for sens in (1, -1):
        c = bm.verts.new((x - 0.02, 0, z + sens * ep))
        for i in range(len(tour)):
            a, b = tour[i], tour[(i + 1) % len(tour)]
            faces.append(bm.faces.new((c, a, b) if sens > 0 else (c, b, a)))
    lisere = bord or couleur
    m._peint(faces, lambda f, l: lisere if l.vert in tour else couleur, 'peau', True)


def dauphin():
    m = Modele('dauphin')
    dos, ventre = hexa('#6c8aa6'), hexa('#eef2f4')
    m.chaine('x', ['corps', 'q1', 'q2', 'q3'], [1.0, 0.15, -0.25, -0.55, -1.05], flou=0.12)
    sts = affine([(1.0, -0.03, 0, 0), (0.96, -0.03, 0.03, 0.028), (0.82, -0.02, 0.045, 0.045), (0.74, 0.0, 0.085, 0.09),
                  (0.63, 0.03, 0.135, 0.15), (0.35, 0.03, 0.18, 0.2), (0.05, 0.03, 0.18, 0.2), (-0.25, 0.03, 0.135, 0.155),
                  (-0.52, 0.03, 0.075, 0.095), (-0.76, 0.03, 0.03, 0.04), (-0.84, 0.03, 0, 0)], 1)
    m.corps(sts, 12, dos_ventre(dos, ventre, -0.2, 0.35))
    sombre = hexa('#58748f')
    m.aileron([(0.1, 0.21), (-0.04, 0.42), (-0.16, 0.5), (-0.2, 0.48), (-0.15, 0.36), (-0.17, 0.2)], (0, 0, 0), X, Z, sombre)
    queue_cetace(m, -0.8, 0.03, 0.36, sombre)
    for s in (1, -1):
        m.plaque([(0.42, 0.15 * s, -0.1), (0.3, 0.3 * s, -0.22), (0.14, 0.42 * s, -0.3), (0.12, 0.38 * s, -0.27),
                  (0.24, 0.16 * s, -0.13)], sombre)
    m.yeux((0.66, 0.118, 0.05), 0.03)
    m.plaque([(0.97, 0.022, -0.035), (0.8, 0.05, -0.04), (0.7, 0.1, -0.02), (0.8, 0.05, -0.048)], hexa('#3d5166'))
    m.plaque([(0.97, -0.022, -0.035), (0.8, -0.05, -0.04), (0.7, -0.1, -0.02), (0.8, -0.05, -0.048)], hexa('#3d5166'))
    exporte('dauphin', m.termine(nage_poisson((0.07, 0.13, 0.2, 0.3), axe=Y)))


def baleine():
    m = Modele('baleine')
    dos, ventre, raie = hexa('#2e3f52'), hexa('#e9edf0'), hexa('#aab6c2')
    m.chaine('x', ['corps', 'q1', 'q2', 'q3'], [1.0, 0.1, -0.3, -0.6, -1.1], flou=0.12)
    m.ajoute_os('bras_g', (0.42, 0.2, -0.1), (0.1, 0.8, -0.3), 'corps')
    m.ajoute_os('bras_d', (0.42, -0.2, -0.1), (0.1, -0.8, -0.3), 'corps')
    sts = affine([(1.0, 0.0, 0, 0), (0.95, -0.01, 0.09, 0.06), (0.78, -0.035, 0.18, 0.16), (0.52, -0.045, 0.225, 0.235),
                  (0.22, -0.03, 0.235, 0.25), (-0.1, 0.0, 0.2, 0.215), (-0.4, 0.03, 0.13, 0.145), (-0.65, 0.05, 0.07, 0.08),
                  (-0.82, 0.06, 0.03, 0.04), (-0.9, 0.06, 0, 0)], 1)

    def couleur(t, a, co):
        h = sin(a)
        if co.x > 0.12 and h < -0.25:   # les sillons de la gorge
            return raie if int((a % TAU) / TAU * 16) % 2 else ventre
        return mel(ventre, dos, lisse(-0.45, -0.05, h))
    m.corps(sts, 16, couleur, par_face=True)
    m.aileron([(-0.2, 0.2), (-0.3, 0.29), (-0.4, 0.24), (-0.46, 0.16)], (0, 0, 0), X, Z, dos)
    queue_cetace(m, -0.86, 0.06, 0.5, dos, bord=hexa('#1f2c3b'))
    for s, nom in ((1, 'bras_g'), (-1, 'bras_d')):   # les très longues nageoires de la baleine à bosse
        m.plaque([(0.48, 0.2 * s, -0.1), (0.42, 0.42 * s, -0.19), (0.36, 0.56 * s, -0.24), (0.27, 0.72 * s, -0.29),
                  (0.12, 0.88 * s, -0.33), (0.06, 0.86 * s, -0.33), (0.14, 0.62 * s, -0.27), (0.2, 0.42 * s, -0.2),
                  (0.3, 0.2 * s, -0.13)], ventre, bord=dos, k=0.8,
                 os=lambda co, nom=nom: {nom: lisse(0.18, 0.4, abs(co.y)), 'corps': 1 - lisse(0.18, 0.4, abs(co.y))})
    for k in range(5):   # les petites bosses de la tête
        m.boule((0.9 - 0.07 * k, 0.05 * (1 if k % 2 else -1), 0.075 + 0.028 * k), 0.022, dos, sub=1)
    m.yeux((0.6, 0.212, -0.04), 0.03)
    m.plaque([(0.985, 0.02, -0.012), (0.8, 0.165, -0.06), (0.62, 0.222, -0.11), (0.8, 0.168, -0.075)], hexa('#141c26'))
    m.plaque([(0.985, -0.02, -0.012), (0.8, -0.165, -0.06), (0.62, -0.222, -0.11), (0.8, -0.168, -0.075)], hexa('#141c26'))

    def anim(t):
        p = nage_poisson((0.05, 0.1, 0.16, 0.26), axe=Y)(t)
        p['bras_g'] = [(X, onde(t, 0.22, 0.8))]
        p['bras_d'] = [(X, -onde(t, 0.22, 0.8))]
        return p
    exporte('baleine', m.termine(anim, images=32))


def cachalot():
    m = Modele('cachalot')
    dos, ventre = hexa('#56616d'), hexa('#8d98a3')
    m.chaine('x', ['corps', 'q1', 'q2', 'q3'], [1.0, 0.0, -0.32, -0.6, -1.1], flou=0.12)
    sts = [(1.0, 0.04, 0, 0), (0.995, 0.04, 0.1, 0.13), (0.96, 0.04, 0.155, 0.2), (0.88, 0.035, 0.175, 0.225)]
    sts += affine([(0.6, 0.025, 0.19, 0.235), (0.3, 0.01, 0.2, 0.24), (0.0, 0.0, 0.185, 0.22), (-0.3, 0.02, 0.135, 0.155),
                   (-0.58, 0.04, 0.075, 0.085), (-0.8, 0.05, 0.032, 0.04), (-0.88, 0.05, 0, 0)], 1)
    m.corps(sts, 12, dos_ventre(dos, ventre, -0.5, 0.3))
    # la mâchoire du bas, toute fine sous l'énorme tête
    m.tube([(0.88, 0, -0.2), (0.7, 0, -0.225), (0.5, 0, -0.22), (0.42, 0, -0.19)], [(0.02, 0.012), (0.04, 0.022), (0.06, 0.028), 0.0],
           6, hexa('#d9dee2'), base=(Y, Z))
    for i in range(5):
        for s in (1, -1):
            m.plaque([(0.84 - 0.075 * i, 0.028 * s, -0.2), (0.8 - 0.075 * i, 0.034 * s, -0.2), (0.82 - 0.075 * i, 0.03 * s, -0.165)],
                     hexa('#fffbe8'))
    m.aileron([(-0.22, 0.2), (-0.32, 0.26), (-0.42, 0.21), (-0.5, 0.14)], (0, 0, 0), X, Z, dos)
    for k in range(3):
        m.aileron([(-0.52 - 0.08 * k, 0.11 - 0.02 * k), (-0.56 - 0.08 * k, 0.14 - 0.02 * k), (-0.6 - 0.08 * k, 0.1 - 0.02 * k)],
                  (0, 0, 0), X, Z, dos)
    queue_cetace(m, -0.84, 0.05, 0.4, hexa('#454f5a'), creux=0.14)
    for s in (1, -1):
        m.plaque([(0.3, 0.17 * s, -0.15), (0.24, 0.3 * s, -0.26), (0.14, 0.35 * s, -0.3), (0.08, 0.3 * s, -0.27),
                  (0.14, 0.18 * s, -0.17)], hexa('#454f5a'))
    m.yeux((0.42, 0.193, -0.07), 0.026)
    exporte('cachalot', m.termine(nage_poisson((0.04, 0.09, 0.16, 0.26), axe=Y), images=32))


# --------------------------------------------------------------------------- tortue
def tortue():
    m = Modele('tortue')
    vert, vert2, jaune, peau = hexa('#6f9440'), hexa('#3f6129'), hexa('#eadf9a'), hexa('#9ab765')
    m.ajoute_os('corps', (0, 0, 0), (0.4, 0, 0))
    m.ajoute_os('tete', (0.5, 0, 0.04), (0.9, 0, 0.04), 'corps')
    for s, c in ((1, 'g'), (-1, 'd')):
        m.ajoute_os('avant_' + c, (0.34, 0.3 * s, 0.0), (0.1, 0.95 * s, 0.0), 'corps')
        m.ajoute_os('arriere_' + c, (-0.45, 0.2 * s, 0.0), (-0.75, 0.4 * s, 0.0), 'corps')
    sts = affine([(0.58, 0.04, 0, 0), (0.53, 0.04, 0.17, 0.06), (0.32, 0.06, 0.36, 0.15), (0.0, 0.07, 0.43, 0.185),
                  (-0.3, 0.06, 0.37, 0.15), (-0.54, 0.04, 0.19, 0.07), (-0.63, 0.03, 0, 0)], 1)

    def couleur(t, a, co):
        if sin(a) < -0.02:
            return jaune
        i = int(t * 11.999); k = int((a % TAU) / TAU * 12)
        return vert if (i + k) % 2 else vert2
    m.corps(sts, 12, couleur, par_face=True, os='corps',
            forme=lambda t, a: (1.0, 0.42 if sin(a) < 0 else 1.0))

    def tache(t, a, co):
        return mel(peau, vert2, 0.5 + 0.5 * sin(co.x * 40) * sin(co.y * 37 + co.z * 31))
    m.tube([(0.48, 0, 0.03), (0.6, 0, 0.045), (0.74, 0, 0.05), (0.84, 0, 0.04), (0.89, 0, 0.03)],
           [(0.07, 0.06), (0.085, 0.075), (0.09, 0.08), (0.06, 0.055), 0], 8, tache, base=(Y, Z), os='tete', par_face=True)
    m.yeux((0.77, 0.075, 0.075), 0.03, os='tete')
    for s, c in ((1, 'g'), (-1, 'd')):
        m.plaque([(0.44, 0.28 * s, 0.03), (0.4, 0.55 * s, 0.03), (0.28, 0.82 * s, 0.01), (0.1, 1.0 * s, -0.02),
                  (0.04, 0.95 * s, -0.02), (0.12, 0.68 * s, 0.01), (0.2, 0.3 * s, 0.03)], peau, bord=vert2, k=0.8,
                 os=lambda co, c=c: {'avant_' + c: lisse(0.3, 0.45, abs(co.y)), 'corps': 1 - lisse(0.3, 0.45, abs(co.y))})
        m.plaque([(-0.38, 0.2 * s, 0.02), (-0.52, 0.42 * s, 0.0), (-0.7, 0.46 * s, -0.01), (-0.76, 0.38 * s, -0.01),
                  (-0.56, 0.16 * s, 0.02)], peau, bord=vert2, k=0.8,
                 os=lambda co, c=c: {'arriere_' + c: lisse(0.2, 0.32, abs(co.y)), 'corps': 1 - lisse(0.2, 0.32, abs(co.y))})
    m.plaque([(-0.6, 0.03, 0.02), (-0.74, 0, 0.0), (-0.6, -0.03, 0.02)], peau, os='corps')

    def anim(t):
        b = onde(t, 0.55); v = onde(t, 0.3, 1.2)
        return {'avant_g': [(X, b), (Y, v)], 'avant_d': [(X, -b), (Y, v)],
                'arriere_g': [(X, onde(t, 0.18, 2.0))], 'arriere_d': [(X, -onde(t, 0.18, 2.0))],
                'tete': [(Y, onde(t, 0.06, 0.5))], 'corps': [(Y, onde(t, 0.04, 1.6))]}
    exporte('tortue', m.termine(anim, images=32))


# --------------------------------------------------------------------------- animaux mous
def meduse():
    m = Modele('meduse')
    rose, clair, fonce = hexa('#f2a3dc'), hexa('#fde3f6'), hexa('#c964b4')
    m.ajoute_os('cloche', (0, 0, 0.0), (0, 0, 0.5))
    m.ajoute_os('t1', (0, 0, 0.0), (0, 0, -0.45), 'cloche')
    m.ajoute_os('t2', (0, 0, -0.45), (0, 0, -1.0), 't1')
    m.epine = (2, ['cloche', 't1', 't2'], [1, 0.0, -0.45, -1.2], 0.12)

    def couleur(t, a, co):
        return mel(rose, clair, lisse(0.1, 0.5, co.z))
    m.tube([(0, 0, 0.5), (0, 0, 0.485), (0, 0, 0.42), (0, 0, 0.3), (0, 0, 0.14), (0, 0, 0.0), (0, 0, -0.07), (0, 0, 0.02),
            (0, 0, 0.1)],
           [0, 0.16, 0.31, 0.42, 0.49, 0.5, 0.46, 0.3, 0], 14, couleur, base=(X, Y), os='cloche',
           forme=lambda t, a: ((1 + 0.05 * cos(a * 7),) * 2 if 0.5 < t < 0.8 else (1, 1)))
    for k in range(4):   # les quatre anneaux que l'on voit à travers la cloche
        a = TAU * (k + 0.5) / 4
        m.tube([(0.17 * cos(a), 0.17 * sin(a), 0.33), (0.17 * cos(a), 0.17 * sin(a), 0.36)], [0.085, 0], 8, fonce,
               base=(X, Y), os='cloche')
    for k in range(4):   # les bras de la bouche, froncés
        a = TAU * k / 4
        d = Vector((cos(a), sin(a), 0)); c = Vector((-sin(a), cos(a), 0))
        pts = []
        for i in range(7):
            z = 0.05 - 0.13 * i
            pts.append(d * (0.06 + 0.02 * sin(i * 1.7 + k)) + Vector((0, 0, z)) + c * (0.05 + 0.02 * (i % 2)))
        for i in range(6, -1, -1):
            z = 0.05 - 0.13 * i
            pts.append(d * (0.06 + 0.02 * sin(i * 1.7 + k)) + Vector((0, 0, z)) - c * (0.05 + 0.02 * ((i + 1) % 2)) * (1 - i / 9))
        m.plaque(pts, clair, bord=rose, k=0.7)
    for k in range(12):   # les tentacules fins du bord
        a = TAU * k / 12
        d = Vector((cos(a), sin(a), 0)); c = Vector((-sin(a), cos(a), 0))
        g, dr = [], []
        for i in range(6):
            z = -0.05 - 0.19 * i
            p = d * (0.46 - 0.03 * i + 0.03 * sin(i * 1.3 + k * 2)) + Vector((0, 0, z))
            w = 0.012 * (1 - i / 7)
            g.append(p + c * w); dr.append(p - c * w)
        m.plaque(g + dr[::-1], fonce)

    def anim(t):
        p = 0.5 - 0.5 * cos(t * TAU)        # 0 : ouverte, 1 : refermée
        q = 0.5 - 0.5 * cos(t * TAU - 0.9)
        return {'cloche': {'ech': (1 - 0.16 * p, 1 - 0.16 * p, 1 + 0.12 * p)},
                't1': {'rot': [(X, onde(t, 0.06, 1.0))], 'ech': (1 - 0.12 * q, 1 - 0.12 * q, 1 + 0.05 * q)},
                't2': {'rot': [(X, onde(t, 0.1, 2.0)), (Y, onde(t, 0.08, 0.4))], 'ech': (1 - 0.1 * q, 1 - 0.1 * q, 1)}}
    exporte('meduse', m.termine(anim, images=32))


def bras(m, depart, direction, longueur, r0, n, couleur, os, vague=0.2, phase=0.0, monte=0.25, seg=6, dessous=None):
    """Un bras de pieuvre : un tube qui s'affine, serpente et se recourbe au bout."""
    d = Vector(direction).normalized()
    c = Z.cross(d).normalized() if abs(d.dot(Z)) < 0.95 else X
    pts, ray, ts = [], [], []
    for i in range(n):
        s = i / (n - 1)
        p = Vector(depart) + d * (longueur * s) + c * (vague * longueur * s * sin(s * pi * 1.6 + phase))
        p += Z * (monte * longueur * max(0.0, s - 0.6) ** 2 / 0.16 - 0.1 * longueur * sin(s * pi) * (1 if monte else 0))
        pts.append(p); ray.append(r0 * (1 - s) ** 0.8 + 0.008 if i < n - 1 else 0.0); ts.append(s)
    def coul(t, a, co):
        if dessous is not None and sin(a) < -0.35:
            return dessous
        return couleur
    def poids(co):
        best = min(range(n), key=lambda i: (pts[i] - co).length)
        return os(ts[best])
    m.tube(pts, ray, seg, coul, os=poids)


def pieuvre():
    m = Modele('pieuvre')
    rouge, clair, fonce = hexa('#e45f3a'), hexa('#f9cfae'), hexa('#b23c24')
    m.ajoute_os('corps', (0, 0, 0.1), (0, 0, 0.3))
    m.ajoute_os('manteau', (-0.05, 0, 0.3), (-0.5, 0, 0.7), 'corps')
    def tach(t, a, co):
        return mel(rouge, fonce, 0.5 + 0.5 * sin(co.x * 21) * sin(co.y * 19) * sin(co.z * 23))
    m.tube([(0.14, 0, 0.16), (0.08, 0, 0.26), (-0.05, 0, 0.38), (-0.22, 0, 0.52), (-0.4, 0, 0.64), (-0.52, 0, 0.7), (-0.58, 0, 0.72)],
           [0.14, 0.2, 0.25, 0.3, 0.28, 0.17, 0], 10, tach,
           os=lambda co: {'manteau': lisse(0.25, 0.45, co.z), 'corps': 1 - lisse(0.25, 0.45, co.z)})
    m.boule((0, 0, 0.14), 0.2, rouge, sub=2, echelle=(1.1, 1.1, 0.7), os='corps')
    for s in (1, -1):
        m.boule((0.1, 0.17 * s, 0.33), 0.075, rouge, sub=2, os='corps')
        m.oeil((0.13, 0.2 * s, 0.35), 0.055, vers=(0.6, 0.7 * s, 0.25), os='corps')
    for k in range(8):
        a = TAU * (k + 0.5) / 8
        na, nb = 'b%da' % k, 'b%db' % k
        d = Vector((cos(a), sin(a), 0))
        L = 0.95 + 0.12 * sin(k * 2.3)
        m.ajoute_os(na, d * 0.15 + Z * 0.1, d * (0.15 + L * 0.45) + Z * 0.04, 'corps')
        m.ajoute_os(nb, d * (0.15 + L * 0.45) + Z * 0.04, d * (0.15 + L) + Z * 0.1, na)
        bras(m, d * 0.1 + Z * 0.1, d, L, 0.085, 8, rouge,
             lambda s, na=na, nb=nb: {'corps': 1 - lisse(0.05, 0.3, s), na: lisse(0.05, 0.3, s) * (1 - lisse(0.4, 0.65, s)),
                                      nb: lisse(0.4, 0.65, s)},
             vague=0.22, phase=k * 1.9, monte=0.3, dessous=clair)

    def anim(t):
        p = {'manteau': {'ech': (1 + 0.05 * sin(t * TAU), 1 + 0.05 * sin(t * TAU), 1 + 0.05 * sin(t * TAU)),
                         'rot': [(Y, onde(t, 0.05, 0.5))]}}
        for k in range(8):
            ph = k * 0.8
            p['b%da' % k] = [(Z, onde(t, 0.12, ph)), (Vector((-sin(TAU * (k + 0.5) / 8), cos(TAU * (k + 0.5) / 8), 0)), onde(t, 0.08, ph + 1))]
            p['b%db' % k] = [(Z, onde(t, 0.3, ph + 1.2)), (Vector((-sin(TAU * (k + 0.5) / 8), cos(TAU * (k + 0.5) / 8), 0)), onde(t, 0.2, ph + 2))]
        return p
    exporte('pieuvre', m.termine(anim, images=48))


def calmar():
    m = Modele('calmar')
    rouge, clair, fonce = hexa('#cf4a3f'), hexa('#f0a898'), hexa('#8e2a26')
    m.chaine('x', ['corps', 'b1', 'b2'], [1.0, -0.42, -0.75, -1.5], flou=0.1)
    for s, c in ((1, 'g'), (-1, 'd')):
        m.ajoute_os('aile_' + c, (0.7, 0.05 * s, 0), (0.7, 0.32 * s, 0), 'corps')
    def tach(t, a, co):
        return mel(rouge, fonce, 0.3 + 0.22 * sin(co.x * 25) * sin(a * 5) + 0.3 * lisse(0.1, -0.7, sin(a)))   # marbré léger, dos plus sombre
    m.corps(affine([(1.0, 0, 0, 0), (0.92, 0, 0.045, 0.045), (0.6, 0, 0.105, 0.105), (0.2, 0, 0.135, 0.135), (-0.1, 0, 0.13, 0.13),
                    (-0.2, 0, 0.115, 0.115), (-0.21, 0, 0.07, 0.07)], 1), 10, tach, os='corps')
    m.corps([(-0.16, 0, 0.065, 0.065), (-0.3, 0, 0.095, 0.09), (-0.4, 0, 0.08, 0.075), (-0.47, 0, 0.05, 0.05)], 8, rouge, os='corps')
    for s, c in ((1, 'g'), (-1, 'd')):
        m.plaque([(0.97, 0.02 * s, 0), (0.86, 0.2 * s, 0), (0.7, 0.33 * s, 0), (0.55, 0.26 * s, 0), (0.46, 0.1 * s, 0)], rouge,
                 bord=fonce, k=0.8,
                 os=lambda co, c=c: {'aile_' + c: lisse(0.08, 0.2, abs(co.y)), 'corps': 1 - lisse(0.08, 0.2, abs(co.y))})
    m.yeux((-0.31, 0.085, 0.01), 0.058, pupille=0.7)
    for k in range(8):
        a = TAU * (k + 0.5) / 8
        d = Vector((-1, 0.2 * cos(a), 0.2 * sin(a)))
        bras(m, (-0.45, 0.035 * cos(a), 0.035 * sin(a)), d, 0.5, 0.03, 6, rouge, lambda s: None, vague=0.08, phase=k, monte=0, seg=5)
    for s in (1, -1):   # les deux longs tentacules et leur massue
        pts = [(-0.45, 0.02 * s, -0.01), (-0.75, 0.07 * s, -0.03), (-1.05, 0.1 * s, 0.0), (-1.25, 0.08 * s, 0.03), (-1.4, 0.07 * s, 0.03),
               (-1.5, 0.07 * s, 0.03)]
        m.tube(pts, [0.016, 0.013, 0.012, 0.028, 0.03, 0], 5, clair)
    # les sommets sans os reviennent à l'épine : on les y remet
    for v in list(m.poids):
        if m.poids[v] is None:
            del m.poids[v]

    def anim(t):
        p = 0.5 - 0.5 * cos(t * TAU)
        return {'corps': {'ech': (1 + 0.03 * p, 1 - 0.07 * p, 1 - 0.07 * p)},
                'b1': [(Y, onde(t, 0.05, 0.6)), (Z, onde(t, 0.04, 1.6))], 'b2': [(Y, onde(t, 0.12, 1.4)), (Z, onde(t, 0.08, 2.4))],
                'aile_g': [(X, onde(t * 2, 0.4))], 'aile_d': [(X, -onde(t * 2, 0.4))]}
    exporte('calmar', m.termine(anim, images=32))


def dumbo():
    m = Modele('dumbo')
    rose, clair, fonce = hexa('#f28b6e'), hexa('#ffd6c2'), hexa('#c9583f')
    m.ajoute_os('corps', (0, 0, 0.0), (0, 0, 0.4))
    m.ajoute_os('jupe', (0, 0, 0.0), (0, 0, -0.4), 'corps')
    for s, c in ((1, 'g'), (-1, 'd')):
        m.ajoute_os('oreille_' + c, (0, 0.27 * s, 0.4), (0, 0.6 * s, 0.56), 'corps')

    def couleur(t, a, co):
        if t > 0.86:
            return clair
        return mel(rose, fonce, 0.6 * lisse(0.7, 1.0, abs(cos(a * 4))) * lisse(0.1, -0.2, co.z))
    m.tube([(0, 0, 0.56), (0, 0, 0.54), (0, 0, 0.44), (0, 0, 0.24), (0, 0, 0.02), (0, 0, -0.18), (0, 0, -0.36), (0, 0, -0.24),
            (0, 0, -0.12)],
           [0, 0.17, 0.3, 0.35, 0.37, 0.5, 0.62, 0.34, 0], 16, couleur, base=(X, Y),
           os=lambda co: {'jupe': lisse(0.05, -0.2, co.z), 'corps': 1 - lisse(0.05, -0.2, co.z)},
           forme=lambda t, a: ((1 + 0.16 * lisse(0.45, 0.75, t) * cos(a * 8),) * 2))
    for s, c in ((1, 'g'), (-1, 'd')):   # les « oreilles » sont des nageoires : de vraies palettes charnues, lisibles sous tous les angles
        # (une plaque sans épaisseur, vue par la tranche, ressemblait à une brindille)
        racine = Vector((0, 0.2 * s, 0.4))
        tourne = Matrix.Rotation(0.5 * s, 3, 'X')   # relevées vers le haut, comme des oreilles d'éléphanteau
        def releve(co, racine=racine, tourne=tourne):
            return racine + tourne @ (co - racine)
        m.boule((0.0, 0.47 * s, 0.4), 1.0, lambda co, s=s: mel(rose, fonce, 0.75 * lisse(0.45, 0.72, abs(co.y)) + 0.25 * lisse(0.0, -0.12, co.x)),
                sub=2, echelle=(0.075, 0.27, 0.17), bruit=releve,
                os=lambda co, c=c: {'oreille_' + c: lisse(0.24, 0.4, abs(co.y)), 'corps': 1 - lisse(0.24, 0.4, abs(co.y))})
    m.yeux((0.3, 0.15, 0.2), 0.075, vers=None, pupille=0.68, os='corps')

    def anim(t):
        p = 0.5 - 0.5 * cos(t * TAU - 0.6)
        return {'oreille_g': [(X, onde(t, 0.6))], 'oreille_d': [(X, -onde(t, 0.6))],
                'jupe': {'ech': (1 - 0.14 * p, 1 - 0.14 * p, 1 + 0.1 * p)}}
    exporte('dumbo', m.termine(anim, images=32))


# --------------------------------------------------------------------------- le sous-marin
def sousmarin():
    m = Modele('sousmarin')
    jaune, rouge, gris, blanc, verre = hexa('#ffc21c'), hexa('#e8402f'), hexa('#5d6b78'), hexa('#fff8e6'), hexa('#bfeaff')
    xs = [1.36, 1.33, 1.22, 1.05, 0.86, 0.84, 0.6, 0.3, 0.1, 0.02, -0.2, -0.5, -0.8, -1.05, -1.25, -1.36, -1.4]
    base = [(1.36, 0, 0, 0), (1.33, 0, 0.14, 0.14), (1.22, 0, 0.3, 0.3), (1.05, 0, 0.43, 0.43), (0.85, 0, 0.52, 0.52), (0.5, 0, 0.58, 0.58),
            (0.0, 0, 0.6, 0.6), (-0.5, 0, 0.56, 0.56), (-0.8, 0, 0.46, 0.46), (-1.05, 0, 0.32, 0.32), (-1.25, 0, 0.19, 0.19),
            (-1.36, 0, 0.13, 0.13), (-1.4, 0, 0.0, 0.0)]
    sts = profil(base, xs); sts[0] = (1.36, 0, 0, 0); sts[-1] = (-1.4, 0, 0, 0)
    # la bulle de verre à l'avant est une autre matière : on fait la coque en deux tubes
    m.corps(sts[:5], 14, verre, mat='verre', ferme=(False, False))

    def coque(t, a, co):
        if 0.02 < co.x < 0.1:
            return rouge
        if co.x > 0.84:
            return gris
        return jaune if sin(a) > -0.55 else hexa('#f0a814')
    m.corps([(0.86, 0, 0.535, 0.535)] + sts[5:], 14, coque, par_face=True, ferme=(False, True))
    m.corps([(0.9, 0, 0.5, 0.5), (0.86, 0, 0.545, 0.545), (0.82, 0, 0.55, 0.55)], 14, gris, ferme=(False, False))   # le cercle du hublot
    # le plancher et le pilote dans la bulle
    m.tube([(0.84, 0, -0.2), (1.2, 0, -0.2)], [(0.5, 0.02), (0.3, 0.02)], 8, gris, base=(Y, Z))
    m.boule((0.98, 0, 0.1), 0.16, hexa('#f2c29b'), sub=2)
    m.boule((0.98, 0, 0.19), 0.165, rouge, sub=2, echelle=(1, 1, 0.62))
    m.tube([(0.98, 0, -0.2), (0.98, 0, -0.02)], [0.15, 0.11], 8, hexa('#2f6fd0'), base=(X, Y))
    for s in (1, -1):
        m.boule((1.11, 0.062 * s, 0.11), 0.028, (0.01, 0.01, 0.01), sub=1)
    # le kiosque et le périscope
    m.tube([(-0.05, 0, 0.5), (-0.05, 0, 0.82), (-0.05, 0, 0.9), (-0.05, 0, 0.92)], [(0.34, 0.22), (0.3, 0.19), (0.2, 0.12), 0], 12,
           lambda t, a, co: rouge if co.z > 0.8 else jaune, base=(X, Y), par_face=True)
    m.tube([(-0.12, 0, 0.88), (-0.12, 0, 1.2), (-0.1, 0, 1.27), (0.04, 0, 1.28)], [0.035, 0.035, 0.035, 0.035], 6, gris)
    m.boule((0.05, 0, 1.28), 0.045, verre, sub=1, mat='lueur')
    # hublots ronds sur les côtés
    for s in (1, -1):
        for x in (0.45, -0.45):
            r = 0.585 if x > 0 else 0.565
            m.tube([(x, (r - 0.03) * s, 0.08), (x, (r + 0.035) * s, 0.08), (x, (r + 0.035) * s, 0.08)], [0.19, 0.17, 0], 12,
                   lambda t, a, co: gris if t < 0.6 else hexa('#8fd8ff'), base=(X, Z), par_face=True)
    # gouvernails, patins, phare
    for s in (1, -1):
        m.plaque([(-0.8, 0.4 * s, 0), (-0.95, 0.85 * s, 0), (-1.25, 0.85 * s, 0), (-1.2, 0.2 * s, 0)], rouge)
        m.tube([(0.6, 0.3 * s, -0.68), (0.45, 0.3 * s, -0.74), (-0.5, 0.3 * s, -0.74), (-0.65, 0.3 * s, -0.68)], [0.05] * 4, 6, gris)
        for x in (0.3, -0.35):
            m.tube([(x, 0.3 * s, -0.74), (x, 0.28 * s, -0.5)], [0.035, 0.035], 5, gris)
    m.aileron([(-0.8, 0.44), (-0.98, 0.95), (-1.25, 0.95), (-1.2, 0.2)], (0, 0, 0), X, Z, rouge)
    m.aileron([(-0.8, -0.44), (-0.95, -0.8), (-1.22, -0.8), (-1.2, -0.2)], (0, 0, 0), X, Z, rouge)
    m.tube([(0.7, 0, -0.64), (0.98, 0, -0.64)], [0.1, 0.13], 10, gris, base=(Y, Z))
    m.tube([(0.98, 0, -0.64), (1.0, 0, -0.64)], [0.115, 0], 10, hexa('#fff6c8'), base=(Y, Z), mat='lueur')
    # bande blanche et bras de la pince... restons simples : une bande
    coque_ = m.termine()

    h = Modele('helice')
    h.tube([(0, 0, 0), (-0.16, 0, 0), (-0.22, 0, 0)], [0.1, 0.07, 0], 8, gris, base=(Y, Z))
    for k in range(3):
        a = TAU * k / 3
        u = Vector((0, cos(a), sin(a))); w = Vector((0, -sin(a), cos(a)))
        h.plaque([Vector((-0.05, 0, 0)) + u * 0.05 + w * 0.02 + X * 0.03, Vector((-0.02, 0, 0)) + u * 0.3 + w * 0.13 + X * 0.05,
                  Vector((-0.05, 0, 0)) + u * 0.42 + w * 0.04, Vector((-0.1, 0, 0)) + u * 0.34 - w * 0.1 - X * 0.03,
                  Vector((-0.08, 0, 0)) + u * 0.05 - w * 0.03 - X * 0.02], rouge)
    ho = h.termine()
    ho[0].location = (-1.4, 0, 0)
    ho[0].parent = coque_[0]
    exporte('sousmarin', coque_ + ho, anim=False)


# --------------------------------------------------------------------------- le décor
def decor():
    rnd = random.Random(7)
    objets = []

    def pose(m, nom):
        o = m.termine()
        o[0].name = nom
        objets.extend(o)

    for i in range(3):   # rochers taillés à facettes
        m = Modele('rocher%d' % (i + 1))
        g = [rnd.uniform(-9, 9) for _ in range(6)]
        def bruit(co, g=g):
            d = co.normalized()
            k = 1 + 0.22 * sin(d.x * 3.1 + g[0]) * sin(d.y * 2.7 + g[1]) + 0.16 * sin(d.z * 4.3 + g[2]) * sin(d.x * 5.2 + g[3]) \
                + 0.1 * sin(d.y * 7 + g[4])
            return Vector((co.x * k * 1.25, co.y * k, max(-0.25, co.z * k * 0.75)))
        gris, brun = hexa('#8c8f96'), hexa('#6e675f')
        m.boule((0, 0, 0), 1.0, lambda co: mel(brun, gris, 0.5 + 0.5 * sin(co.x * 5 + co.y * 7 + co.z * 9)), sub=2, lisse_=False, bruit=bruit)
        pose(m, 'rocher%d' % (i + 1))

    # corail branchu
    m = Modele('corail_branche')
    c1, c2 = hexa('#ff6b5e'), hexa('#ffd0b0')
    def branche(p, d, L, r, niv):
        q = p + d * L
        m.tube([p, p + d * L * 0.5 + Vector((rnd.uniform(-.04, .04), rnd.uniform(-.04, .04), 0)), q], [r, r * 0.8, r * 0.62 if niv else 0.0],
               4, lambda t, a, co: mel(c1, c2, lisse(0.4, 1.3, co.z)), ferme=(False, True))
        if niv:
            for k in range(rnd.choice((2, 2, 3))):
                a = rnd.uniform(0, TAU)
                nd = (d + Vector((cos(a), sin(a), 0.25)) * rnd.uniform(0.5, 0.8)).normalized()
                branche(q, nd, L * rnd.uniform(0.6, 0.8), r * 0.62, niv - 1)
    for k in range(3):
        a = TAU * k / 3 + 0.3
        branche(Vector((0, 0, 0)), Vector((cos(a) * 0.35, sin(a) * 0.35, 1)).normalized(), 0.55, 0.09, 2)
    pose(m, 'corail_branche')

    # corail cerveau
    m = Modele('corail_boule')
    v1, v2 = hexa('#c9d84a'), hexa('#7fa02c')
    m.boule((0, 0, 0.3), 0.6, lambda co: v1 if sin(co.x * 9 + sin(co.y * 6) * 2.5) * sin(co.z * 8 + co.y * 4) > 0 else v2, sub=2,
            echelle=(1, 1, 0.75), lisse_=False,
            bruit=lambda co: Vector((co.x, co.y, max(0.0, co.z))) * (1 + 0.04 * sin(co.x * 13) * sin(co.y * 11 + co.z * 9)))
    pose(m, 'corail_boule')

    # gorgone : un éventail plat
    m = Modele('corail_eventail')
    violet, lilas = hexa('#9a4fd0'), hexa('#e2a8f5')
    def rameau(p, ang, L, w, niv):
        d = Vector((sin(ang), 0, cos(ang)))
        n = Vector((cos(ang), 0, -sin(ang)))
        q = p + d * L
        cc = mel(violet, lilas, lisse(0.3, 1.6, q.z))
        m.plaque([p - n * w, p + n * w, q + n * w * 0.6, q - n * w * 0.6], cc)
        if niv:
            for da in (-0.45, 0.05, 0.5) if niv > 1 else (-0.4, 0.4):
                rameau(q, ang + da + rnd.uniform(-0.12, 0.12), L * rnd.uniform(0.62, 0.8), w * 0.62, niv - 1)
    rameau(Vector((0, 0, 0)), 0.0, 0.5, 0.05, 4)
    pose(m, 'corail_eventail')

    # éponges en tubes
    m = Modele('corail_tubes')
    o1, o2, o3 = hexa('#ffb11f'), hexa('#f07818'), hexa('#7a3a10')
    for k in range(5):
        a = TAU * k / 5 + rnd.uniform(-0.3, 0.3)
        rr = 0.0 if k == 0 else rnd.uniform(0.2, 0.34)
        hgt = rnd.uniform(0.5, 1.2); r = rnd.uniform(0.1, 0.16)
        p = Vector((cos(a) * rr, sin(a) * rr, 0)); le = Vector((cos(a) * 0.12 * rr, sin(a) * 0.12 * rr, 0))
        m.tube([p, p + Z * hgt * 0.5 + le, p + Z * hgt + le * 2.5, p + Z * (hgt - 0.03) + le * 2.5, p + Z * hgt * 0.6 + le],
               [r * 0.8, r, r * 1.12, r * 0.85, 0], 6,
               lambda t, a, co: o3 if t > 0.7 else mel(o2, o1, t * 1.6), base=(X, Y), ferme=(True, False), par_face=True)
    pose(m, 'corail_tubes')

    # corail table
    m = Modele('corail_table')
    b1, b2 = hexa('#4fb8c9'), hexa('#c8f2f0')
    m.tube([(0, 0, 0), (0, 0, 0.45), (0, 0, 0.6), (0, 0, 0.68), (0, 0, 0.7), (0, 0, 0.66)], [0.14, 0.1, 0.5, 1.0, 0.95, 0], 12,
           lambda t, a, co: mel(b1, b2, lisse(0.3, 1.0, (co.x ** 2 + co.y ** 2) ** 0.5)), base=(X, Y),
           forme=lambda t, a: ((1 + 0.1 * sin(a * 5) + 0.06 * sin(a * 9 + 1),) * 2 if t > 0.3 else (1, 1)), lisse_=False)
    pose(m, 'corail_table')

    # anémone : la maison du poisson-clown
    m = Modele('anemone')
    pied, t1, t2 = hexa('#b0568c'), hexa('#f29ad0'), hexa('#fff0fa')
    m.tube([(0, 0, 0), (0, 0, 0.22), (0, 0, 0.3), (0, 0, 0.26)], [0.36, 0.4, 0.46, 0], 12, pied, base=(X, Y))
    k = 0
    for ring, nb in ((0.1, 4), (0.25, 7), (0.4, 10)):
        for j in range(nb):
            a = TAU * (j + 0.5 * (k % 2)) / nb + rnd.uniform(-0.1, 0.1)
            d = Vector((cos(a), sin(a), 0))
            L = rnd.uniform(0.42, 0.6)
            ou = ring * 1.5
            pts = [d * ring + Z * 0.27, d * (ring + ou * 0.3) + Z * (0.27 + L * 0.45), d * (ring + ou * 0.75) + Z * (0.27 + L * 0.85),
                   d * (ring + ou) + Z * (0.27 + L)]
            m.tube(pts, [0.06, 0.05, 0.042, 0.0], 4, lambda t, a, co: mel(t1, t2, lisse(0.45, 0.85, co.z)))
        k += 1
    pose(m, 'anemone')

    # algue : de longs rubans (ils ondulent dans le shader du jeu)
    m = Modele('algue')
    a1, a2 = hexa('#2f8f4a'), hexa('#9fd65a')
    for k in range(5):
        a = TAU * k / 5 + rnd.uniform(-0.3, 0.3)
        p0 = Vector((cos(a) * 0.12, sin(a) * 0.12, 0))
        hgt = rnd.uniform(1.8, 3.2); w = rnd.uniform(0.09, 0.14)
        tw = rnd.uniform(0, 3)
        g, dr = [], []
        n = 8
        for i in range(n + 1):
            s = i / n
            c = p0 + Vector((cos(a) * 0.3 * s + 0.12 * sin(s * 5 + tw), sin(a) * 0.3 * s + 0.12 * cos(s * 4 + tw), hgt * s))
            dd = Vector((cos(a + pi / 2 + s * 1.5), sin(a + pi / 2 + s * 1.5), 0)) * w * (1 - s * 0.85) * (0.6 + 0.8 * sin(s * pi) ** 0.5)
            g.append(c + dd); dr.append(c - dd)
        for i in range(n):
            cc = mel(a1, a2, (i + 0.5) / n)
            ff = m.bm.faces.new([m.bm.verts.new(q) for q in (g[i], dr[i], dr[i + 1], g[i + 1])])
            m._peint([ff], cc, 'peau', False)
    pose(m, 'algue')

    # herbe marine
    m = Modele('herbe')
    for k in range(9):
        a = rnd.uniform(0, TAU); rr = rnd.uniform(0, 0.3)
        p0 = Vector((cos(a) * rr, sin(a) * rr, 0)); hgt = rnd.uniform(0.5, 1.0)
        le = Vector((cos(a), sin(a), 0)) * 0.25; dd = Vector((-sin(a), cos(a), 0)) * 0.035
        m.plaque([p0 - dd, p0 + dd, p0 + le * 0.4 + Z * hgt * 0.6 + dd * 0.7, p0 + le + Z * hgt, p0 + le * 0.4 + Z * hgt * 0.6 - dd * 0.7],
                 mel(hexa('#3f9d58'), hexa('#b5e06a'), rnd.random()))
    pose(m, 'herbe')

    # étoile de mer
    m = Modele('etoile')
    e1, e2 = hexa('#ff8a2a'), hexa('#ffd27a')
    centre = m.bm.verts.new((0, 0, 0.12))
    tour = []
    for k in range(10):
        a = TAU * k / 10
        r = 0.5 if k % 2 == 0 else 0.19
        tour.append(m.bm.verts.new((cos(a) * r, sin(a) * r, 0.0 if k % 2 == 0 else 0.03)))
    fs = [m.bm.faces.new((centre, tour[k], tour[(k + 1) % 10])) for k in range(10)]
    m._peint(fs, lambda f, l: e2 if l.vert is centre else e1, 'peau', False)
    pose(m, 'etoile')

    # éponge des abysses (plume de mer) : une tige et des barbes
    m = Modele('plume')
    p1, p2 = hexa('#f3e3c8'), hexa('#f7b08a')
    m.tube([(0, 0, 0), (0.03, 0, 0.7), (0.0, 0, 1.5)], [0.035, 0.03, 0.0], 5, p1)
    for i in range(7):
        z = 0.5 + i * 0.14
        for s in (1, -1):
            L = 0.34 * (1 - i / 9)
            m.plaque([(0, 0, z), (0, s * L, z + 0.14), (0, s * L * 0.9, z + 0.24), (0, 0, z + 0.1)], mel(p2, p1, i / 7))
    pose(m, 'plume')

    exporte('decor', objets, anim=False)


TOUS = dict(requin=requin, clown=clown, lanterne=lanterne, baudroie=baudroie, poisson=poisson, dauphin=dauphin, baleine=baleine,
            cachalot=cachalot, tortue=tortue, meduse=meduse, pieuvre=pieuvre, calmar=calmar, dumbo=dumbo, sousmarin=sousmarin,
            decor=decor)

if __name__ == '__main__':
    noms = [a for a in sys.argv[1:] if a in TOUS] or list(TOUS)
    for n in noms:
        vide()
        TOUS[n]()
