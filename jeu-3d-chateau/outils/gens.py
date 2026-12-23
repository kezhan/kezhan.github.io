# Les habitants du château, leur cheval, les objets à ranger, et les deux « ancêtres » du château fort :
#   python3 outils/gens.py  ->  modeles/gens.glb et modeles/histoire.glb
# Les personnages regardent le sud (-y), comme la porte du château. Ils mesurent 1,80 m ; le jeu les grossit.
import os, sys, math
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from atelier import *
from atelier import _h
import chateau as CH
from chateau import poutre, fente, baie, pieces, piece, tonneau, FER, SOMBRE, C_BOIS, C_BOIS2, C_CHAUME, C_PIERRE, C_PIERRE2, C_DALLE, C_TUILE

ICI = os.path.dirname(os.path.abspath(__file__))
PEAU, PEAU2 = lin('#f0c8a0'), lin('#d9a87c')
OR = lin('#d9a930')
OEIL = lin('#2a2230')


def jambes(P, col, chaussure='#5a4028', ecart=0.11):
    for sx in (-1, 1):
        P.tube('tissu', [(sx * ecart, 0, 0.8), (sx * (ecart + 0.01), 0.0, 0.42), (sx * (ecart + 0.01), 0.01, 0.09)], [0.1, 0.085, 0.07], col, n=8)
        P.boule('tissu', (sx * (ecart + 0.01), -0.05, 0.07), (0.09, 0.16, 0.075), lin(chaussure), n=8, m=5)


def tunique(P, col, bas=0.5, large=0.27, mat='tissu', ceinture=None, epaules=0.215):
    P.tube(mat, [(0, 0, bas), (0, 0, 0.84), (0, 0, 1.08), (0, 0, 1.25), (0, 0, 1.33)], [large, 0.2, epaules, 0.17, 0.09], col, n=14, aplat=0.78, cote=X, bouts=(True, False))
    if ceinture is not None:
        P.tube(mat, [(0, 0, 0.84), (0, 0, 0.9)], [0.208, 0.211], ceinture, n=14, aplat=0.8, cote=X, bouts=(False, False))


def bras(P, cote, main, col, r=0.07, mat='tissu', peau=PEAU, coude=None):
    ep = np.array([cote * 0.2, 0.0, 1.21]); main = np.asarray(main, float)
    if coude is None:
        coude = (ep + main) / 2 + np.array([cote * 0.07, 0.05, -0.04])
    P.tube(mat, [ep, coude, main], [r + 0.012, r, r - 0.008], col, n=8)
    P.boule('peau', main, 0.072, peau, n=8, m=6)


def tete(P, peau=PEAU, cheveux=None, barbe=None, z=1.55, sourire=True):
    P.tube('peau', [(0, 0, 1.3), (0, 0, 1.4)], 0.075, peau * 0.92, n=8, bouts=(False, False))
    P.boule('peau', (0, 0, z), (0.255, 0.245, 0.25), peau, n=16, m=12)
    for sx in (-1, 1):
        P.boule('uni', (sx * 0.095, -0.222, z + 0.025), (0.034, 0.02, 0.042), OEIL, n=8, m=6)
        P.boule('uni', (sx * 0.083, -0.239, z + 0.04), 0.011, lin('#ffffff'), n=5, m=4)
        P.boule('peau', (sx * 0.155, -0.185, z - 0.055), (0.05, 0.03, 0.035), lin('#eda58c'), n=6, m=4)      # les joues
        P.boule('peau', (sx * 0.25, 0.0, z), (0.035, 0.05, 0.06), peau * 0.95, n=6, m=5)                      # les oreilles
    P.boule('peau', (0, -0.25, z - 0.02), (0.032, 0.03, 0.03), peau * 0.93, n=6, m=5)
    if sourire and barbe is None:
        P.tube('uni', [(-0.055, -0.232, z - 0.085), (0, -0.243, z - 0.105), (0.055, -0.232, z - 0.085)], [0.004, 0.012, 0.004], lin('#8a3a34'), n=5)
    if cheveux is not None:
        P.boule('uni', (0, 0.03, z + 0.03), (0.272, 0.265, 0.255), cheveux, n=14, m=8, z0=-0.1)
        P.boule('uni', (0, 0.07, z - 0.02), (0.268, 0.24, 0.27), cheveux, n=14, m=8, z0=-0.75, z1=0.3)
    if barbe is not None:
        P.boule('uni', (0, -0.105, z - 0.1), (0.2, 0.17, 0.2), barbe, n=12, m=8, z1=0.15)
        P.boule('uni', (0, -0.215, z - 0.05), (0.09, 0.05, 0.03), barbe, n=8, m=4)


def seigneur():
    P = piece('seigneur')
    rouge, bleu = nuance('#a32d2d', 0.06, 3), nuance('#2c4c8c', 0.06, 3)
    jambes(P, lin('#3a3a52'), '#4a2f22')
    tunique(P, rouge, bas=0.14, large=0.31, ceinture=OR)
    P.tube('tissu', [(0, 0, 0.14), (0, 0, 0.22)], [0.312, 0.3], OR, n=14, aplat=0.79, cote=X, bouts=(False, False))
    # le manteau, doublé de fourrure
    P.cyl('tissu', (0, 0.02), 0.4, 0.25, 0.2, 1.28, bleu, n=10, a0=-0.25, a1=math.pi + 0.25, rangs=2)
    P.tube('tissu', [(0, 0.0, 1.24), (0, 0.0, 1.33)], [0.26, 0.2], lin('#f2ecdf'), n=14, aplat=0.85, cote=X)
    for i in range(7):
        a = TAU * i / 7
        P.boule('uni', (0.23 * math.cos(a), 0.2 * math.sin(a), 1.3), 0.022, lin('#2a2230'), n=4, m=3)
    bras(P, -1, (-0.3, -0.16, 0.92), rouge)
    bras(P, 1, (0.26, -0.22, 1.02), rouge)
    P.tube('fer', [(0.26, -0.24, 0.6), (0.26, -0.24, 1.25)], 0.022, OR, n=6)            # un bâton de commandement
    P.boule('fer', (0.26, -0.24, 1.28), 0.05, OR, n=8, m=6)
    tete(P, cheveux=lin('#7a6a5a'), barbe=lin('#8a7a68'))
    # un chapeau de velours, pas de couronne : la couronne, c'est pour le roi
    P.boule('tissu', (0, 0.01, 1.79), (0.3, 0.3, 0.11), rouge, n=14, m=7)
    P.tube('tissu', [(0, 0.01, 1.72), (0, 0.01, 1.77)], [0.262, 0.275], lin('#7a1f24'), n=14, bouts=(False, False))
    P.tube('uni', [(0.2, 0.05, 1.82), (0.3, 0.12, 2.0), (0.26, 0.2, 2.12)], [0.012, 0.04, 0.004], lin('#f2ecdf'), n=5, aplat=0.3)


def dame():
    P = piece('dame')
    vert = nuance('#2f7d62', 0.06, 3)
    P.boule('tissu', (-0.1, -0.08, 0.05), (0.08, 0.13, 0.06), lin('#4a2f22'), n=8, m=4); P.boule('tissu', (0.1, -0.08, 0.05), (0.08, 0.13, 0.06), lin('#4a2f22'), n=8, m=4)
    P.tube('tissu', [(0, 0, 0.04), (0, 0, 0.5), (0, 0, 0.86), (0, 0, 1.08), (0, 0, 1.25), (0, 0, 1.33)], [0.38, 0.3, 0.185, 0.205, 0.165, 0.09], vert, n=14, aplat=0.8, cote=X, bouts=(True, False))
    P.tube('tissu', [(0, 0, 0.84), (0, 0, 0.89)], [0.193, 0.196], OR, n=14, aplat=0.8, cote=X, bouts=(False, False))
    P.tube('tissu', [(0.02, -0.16, 0.86), (0.03, -0.25, 0.5)], [0.02, 0.014], OR, n=5)
    P.tube('tissu', [(0, 0, 0.04), (0, 0, 0.11)], [0.382, 0.37], lin('#e9d9a8'), n=14, aplat=0.8, cote=X, bouts=(False, False))
    bras(P, -1, (-0.14, -0.2, 0.98), vert, r=0.065); bras(P, 1, (0.14, -0.2, 0.98), vert, r=0.065)
    P.boule('uni', (0, -0.24, 1.0), (0.1, 0.06, 0.07), lin('#c9482f'), n=8, m=5)          # des fleurs dans les mains
    P.boule('feuillage', (0, -0.22, 0.93), (0.09, 0.05, 0.06), lin('#5f9a3f'), n=6, m=4)
    tete(P, cheveux=lin('#b0763a'))
    # un voile et un cercle doré
    blanc = lin('#f4efe4')
    P.boule('tissu', (0, 0.045, 1.58), (0.29, 0.285, 0.275), blanc, n=14, m=8, z0=-0.05)
    P.tube('tissu', [(0, 0.2, 1.6), (0, 0.27, 1.3), (0, 0.24, 1.0)], [0.2, 0.24, 0.2], blanc, n=10, aplat=0.35, cote=X)
    P.tube('fer', [(0, 0.03, 1.72), (0, 0.03, 1.755)], [0.262, 0.257], OR, n=14, bouts=(False, False))


def chevalier():
    P = piece('chevalier')
    maille, acier = nuance('#9aa0aa', 0.05, 12), lin('#c2c7d0')
    rouge = nuance('#b3262b', 0.05, 3)
    for sx in (-1, 1):
        P.tube('fer', [(sx * 0.11, 0, 0.8), (sx * 0.12, 0.0, 0.42), (sx * 0.12, 0.01, 0.09)], [0.1, 0.088, 0.075], maille, n=8)
        P.boule('fer', (sx * 0.12, -0.05, 0.07), (0.09, 0.16, 0.075), lin('#9aa0aa') * 0.8, n=8, m=5)
        P.boule('fer', (sx * 0.12, -0.07, 0.46), (0.08, 0.06, 0.08), acier, n=8, m=5)        # les genouillères
    # le surcot aux couleurs du seigneur, par-dessus la cotte de mailles
    tunique(P, rouge, bas=0.42, large=0.29, ceinture=lin('#4a3424'))
    P.poly('tissu', [(-0.13, -0.181, 1.1), (0, -0.185, 1.2), (0.13, -0.181, 1.1), (0.13, -0.178, 1.02), (0, -0.182, 1.12), (-0.13, -0.178, 1.02)], OR, -Y)
    bras(P, 1, (0.33, -0.16, 0.95), maille, mat='fer', peau=lin('#6a5a48'))
    bras(P, -1, (-0.3, -0.2, 1.0), maille, mat='fer', peau=lin('#6a5a48'))
    # l'épée, pointe en bas, et l'écu
    P.pousse(tr(0.33, -0.19, 0))
    P.boite('fer', (-0.03, -0.008, 0.12), (0.03, 0.008, 0.9), acier); P.poly('fer', [(-0.03, 0, 0.12), (0.03, 0, 0.12), (0, 0, 0.03)], acier, -Y); P.poly('fer', [(-0.03, 0, 0.12), (0.03, 0, 0.12), (0, 0, 0.03)], acier, Y)
    P.boite('fer', (-0.13, -0.02, 0.9), (0.13, 0.02, 0.94), OR); P.tube('uni', [(0, 0, 0.94), (0, 0, 1.08)], 0.02, lin('#4a3424'), n=6); P.boule('fer', (0, 0, 1.1), 0.035, OR, n=6, m=5)
    P.tire()
    P.pousse(tr(-0.36, -0.24, 0.98), rz(-0.35))
    ecu = [(-0.21, 0.3), (0.21, 0.3), (0.21, 0.02), (0, -0.3), (-0.21, 0.02)]
    P.poly('uni', [(x, 0, z) for x, z in ecu], rouge, -Y); P.poly('uni', [(x, 0.03, z) for x, z in ecu], lin(C_BOIS2), Y)
    for i in range(5):
        a, b = ecu[i], ecu[(i + 1) % 5]
        P.poly('fer', [(a[0], 0, a[1]), (b[0], 0, b[1]), (b[0], 0.03, b[1]), (a[0], 0.03, a[1])], acier, (b[1] - a[1], 0, -(b[0] - a[0])))
    P.poly('uni', [(-0.21, -0.004, 0.02), (0, -0.004, 0.2), (0.21, -0.004, 0.02), (0.21, -0.004, -0.08 + 0.02), (0, -0.004, 0.1), (-0.21, -0.004, -0.06)], OR, -Y)
    P.tire()
    tete(P)
    # le casque à nasal et le camail de mailles
    P.boule('fer', (0, 0.03, 1.55), (0.285, 0.28, 0.3), maille, n=14, m=8, z0=-0.85, z1=0.2)
    P.boule('fer', (0, 0.0, 1.6), (0.275, 0.272, 0.33), acier, n=14, m=8, z0=0.08)
    P.tube('fer', [(0, 0, 1.62), (0, 0, 1.655)], [0.279, 0.277], acier * 0.75, n=14, bouts=(False, False))
    P.boite('fer', (-0.025, -0.285, 1.47), (0.025, -0.255, 1.66), acier * 0.9)


def forgeron():
    P = piece('forgeron')
    lin_, cuir = nuance('#d8ccae', 0.05, 3), nuance('#7c5232', 0.08, 4)
    jambes(P, lin('#6a5a44'), '#3a2a20')
    tunique(P, lin_, bas=0.56, large=0.25, epaules=0.24)
    # le grand tablier de cuir, qui protège des étincelles
    P.poly('tissu', [(-0.17, -0.2, 1.16), (0.17, -0.2, 1.16), (0.24, -0.235, 0.84), (0.25, -0.24, 0.4), (-0.25, -0.24, 0.4), (-0.24, -0.235, 0.84)], cuir, -Y)
    P.tube('tissu', [(-0.15, -0.19, 1.16), (-0.1, 0.0, 1.31), (0.1, 0.0, 1.31), (0.15, -0.19, 1.16)], 0.018, cuir, n=5)
    P.tube('tissu', [(0, 0, 0.85), (0, 0, 0.9)], [0.213, 0.215], lin('#7c5232') * 0.7, n=14, aplat=0.8, cote=X, bouts=(False, False))
    bras(P, -1, (-0.3, -0.14, 0.86), PEAU2, r=0.085, mat='peau', peau=PEAU2)
    bras(P, 1, (0.36, -0.2, 1.3), PEAU2, r=0.085, mat='peau', peau=PEAU2, coude=(0.36, 0.0, 1.05))
    for sx in (-1, 1):
        P.tube('tissu', [(sx * 0.2, 0, 1.22), (sx * 0.25, 0.01, 1.1)], [0.105, 0.1], lin_, n=8)
    # le marteau, et une pince
    P.tube('bois', [(0.36, -0.2, 1.2), (0.36, -0.24, 1.62)], 0.022, lin('#9a7448'), n=6)
    P.pousse(tr(0.36, -0.245, 1.66)); P.boite('fer', (-0.12, -0.05, -0.055), (0.12, 0.05, 0.055), FER * 1.15); P.tire()
    P.tube('fer', [(-0.3, -0.16, 0.9), (-0.3, -0.32, 0.6)], 0.012, FER, n=5); P.tube('fer', [(-0.3, -0.12, 0.9), (-0.3, -0.36, 0.62)], 0.012, FER, n=5)
    tete(P, peau=PEAU2, barbe=lin('#5a4030'))
    P.boule('uni', (0, 0.04, 1.6), (0.262, 0.256, 0.225), lin('#5a4030'), n=14, m=6, z0=0.25)
    P.tube('tissu', [(0, 0.005, 1.66), (0, 0.005, 1.72)], [0.262, 0.25], lin('#b3262b'), n=14, bouts=(False, False))


def paysan():
    P = piece('paysan')
    vert = nuance('#7b8c4c', 0.06, 3)
    jambes(P, lin('#8a6f4c'), '#5a4028')
    tunique(P, vert, bas=0.52, large=0.27, ceinture=lin('#5a4028'))
    # le capuchon sur les épaules
    P.tube('tissu', [(0, 0, 1.12), (0, 0, 1.26), (0, 0, 1.34)], [0.285, 0.23, 0.13], nuance('#9a6a3c', 0.06, 3), n=14, aplat=0.82, cote=X, bouts=(True, False))
    bras(P, -1, (-0.28, -0.2, 0.95), vert); bras(P, 1, (0.3, -0.2, 1.08), vert)
    # la fourche en bois
    P.tube('bois', [(0.3, -0.22, 0.02), (0.3, -0.22, 1.7)], 0.02, lin('#b08a5a'), n=6)
    for d in (-0.09, 0, 0.09):
        P.tube('bois', [(0.3, -0.22, 1.66), (0.3 + d, -0.22, 1.78), (0.3 + d * 1.1, -0.22, 2.08)], [0.016, 0.014, 0.005], lin('#b08a5a'), n=5)
    # une gerbe de blé sous le bras
    P.pousse(tr(-0.3, -0.26, 0.98), ry(0.5))
    P.tube('chaume', [(0, 0, -0.3), (0, 0, 0.0), (0, 0, 0.34)], [0.1, 0.055, 0.13], nuance('#dcbf5e', 0.1, 9), n=8)
    P.tube('tissu', [(0, 0, -0.02), (0, 0, 0.03)], 0.062, lin('#8a5a3a'), n=8, bouts=(False, False))
    P.tire()
    tete(P, cheveux=lin('#6a4a2c'))
    paille = nuance('#e0c46e', 0.08, 9)
    P.cyl('chaume', (0, 0.01), 0.45, 0.24, 1.74, 1.8, paille, n=16, bas=lin('#e0c46e') * 0.8)
    P.boule('chaume', (0, 0.01, 1.79), (0.24, 0.24, 0.15), paille, n=14, m=6, z0=0)
    P.tube('tissu', [(0, 0.01, 1.8), (0, 0.01, 1.835)], [0.238, 0.232], lin('#8a5a3a'), n=14, bouts=(False, False))


def paysanne():
    P = piece('paysanne')
    bleu = nuance('#5f7fa0', 0.06, 3)
    P.boule('tissu', (-0.1, -0.08, 0.05), (0.08, 0.13, 0.06), lin('#5a4028'), n=8, m=4); P.boule('tissu', (0.1, -0.08, 0.05), (0.08, 0.13, 0.06), lin('#5a4028'), n=8, m=4)
    P.tube('tissu', [(0, 0, 0.1), (0, 0, 0.5), (0, 0, 0.86), (0, 0, 1.08), (0, 0, 1.25), (0, 0, 1.33)], [0.33, 0.28, 0.2, 0.21, 0.165, 0.09], bleu, n=14, aplat=0.8, cote=X, bouts=(True, False))
    P.poly('tissu', [(-0.15, -0.165, 0.88), (0.15, -0.165, 0.88), (0.2, -0.235, 0.5), (0.2, -0.27, 0.2), (-0.2, -0.27, 0.2), (-0.2, -0.235, 0.5)], lin('#efe8d6'), -Y)
    P.tube('tissu', [(0, 0, 0.85), (0, 0, 0.9)], [0.204, 0.206], lin('#efe8d6'), n=14, aplat=0.8, cote=X, bouts=(False, False))
    bras(P, -1, (-0.28, -0.14, 0.9), bleu, r=0.065); bras(P, 1, (0.24, -0.24, 0.98), bleu, r=0.065)
    # un panier de pommes
    P.cyl('chaume', (0.24, -0.34), 0.13, 0.17, 0.72, 0.9, nuance('#b98a4c', 0.12, 14), n=10, bas=lin('#8a6238'))
    P.tube('chaume', [(0.08, -0.34, 0.9), (0.24, -0.34, 1.05), (0.4, -0.34, 0.9)], 0.014, lin('#8a6238'), n=5)
    for i in range(5):
        a = TAU * i / 5
        P.boule('uni', (0.24 + 0.08 * math.cos(a), -0.34 + 0.08 * math.sin(a), 0.9), 0.055, lin('#c9382f' if i % 2 else '#8fb23a'), n=6, m=5)
    tete(P, cheveux=lin('#4a3424'))
    blanc = lin('#f1ebdc')
    P.boule('tissu', (0, 0.04, 1.58), (0.285, 0.28, 0.265), blanc, n=14, m=8, z0=0.0)
    P.boule('tissu', (0, 0.1, 1.5), (0.26, 0.22, 0.26), blanc, n=12, m=6, z0=-0.8, z1=0.3)


def cheval():
    P = piece('cheval')
    robe = nuance('#8c5a34', 0.05, 2)
    noir = lin('#2c221c')
    P.boule('peau', (0, 0.05, 1.2), (0.36, 0.86, 0.42), robe, n=14, m=10)
    P.boule('peau', (0, -0.55, 1.26), (0.33, 0.4, 0.42), robe, n=12, m=8)
    P.boule('peau', (0, 0.62, 1.24), (0.35, 0.4, 0.42), robe, n=12, m=8)
    P.tube('peau', [(0, -0.72, 1.28), (0, -0.98, 1.66), (0, -1.12, 1.98)], [0.3, 0.22, 0.16], robe, n=10, aplat=0.72, cote=X, bouts=(False, False))
    P.tube('peau', [(0, -1.05, 2.02), (0, -1.3, 1.9), (0, -1.56, 1.7)], [0.165, 0.15, 0.1], robe, n=10, aplat=0.8, cote=X)
    P.boule('peau', (0, -1.56, 1.69), (0.1, 0.1, 0.09), lin('#8c5a34') * 0.6, n=8, m=6)                # le museau
    for sx in (-1, 1):
        P.boule('uni', (sx * 0.125, -1.2, 1.98), (0.02, 0.035, 0.035), OEIL, n=6, m=5)
        P.tube('peau', [(sx * 0.09, -1.02, 2.12), (sx * 0.11, -1.0, 2.32)], [0.05, 0.003], robe, n=6, aplat=0.5, cote=Y)
        P.boule('uni', (sx * 0.05, -1.63, 1.68), 0.014, noir, n=4, m=3)
        for y, zh in ((-0.6, 0.0), (0.68, 0.02)):
            P.tube('peau', [(sx * 0.2, y, 1.05), (sx * 0.2, y + (0.04 if y > 0 else 0), 0.58), (sx * 0.2, y, 0.14)], [0.14, 0.075, 0.062], robe, n=8)
            P.cyl('uni', (sx * 0.2, y - 0.01), 0.085, 0.07, 0.0, 0.15, noir, n=8, haut=noir)
    # la crinière et la queue
    P.tube('uni', [(0, -1.0, 2.2), (0, -0.92, 1.9), (0, -0.72, 1.58), (0, -0.52, 1.56)], [0.03, 0.07, 0.07, 0.03], noir, n=6, aplat=2.2, cote=X)
    P.tube('uni', [(0, -1.12, 2.16), (0, -1.24, 2.1)], [0.05, 0.02], noir, n=6)
    P.tube('uni', [(0, 0.95, 1.4), (0, 1.15, 1.2), (0, 1.2, 0.7), (0, 1.14, 0.4)], [0.06, 0.1, 0.09, 0.02], noir, n=7)
    # la selle et son tapis
    P.boule('tissu', (0, 0.02, 1.52), (0.37, 0.5, 0.14), nuance('#b3262b', 0.05, 3), n=12, m=5, z0=-0.1)
    P.boule('tissu', (0, 0.0, 1.64), (0.22, 0.3, 0.09), lin('#5a3a24'), n=10, m=5)
    P.boule('tissu', (0, 0.26, 1.7), (0.2, 0.07, 0.1), lin('#5a3a24'), n=8, m=5); P.boule('tissu', (0, -0.27, 1.69), (0.14, 0.06, 0.09), lin('#5a3a24'), n=8, m=5)


def objets():
    b2 = lin(C_BOIS2)
    P = piece('marteau')
    P.tube('bois', [(0, 0, 0), (0, 0, 0.72)], 0.035, lin('#a27a4a'), n=8)
    P.boite('fer', (-0.22, -0.09, 0.66), (0.22, 0.09, 0.86), FER * 1.25)
    P.boite('fer', (-0.24, -0.1, 0.68), (-0.2, 0.1, 0.84), FER * 1.6); P.boite('fer', (0.2, -0.1, 0.68), (0.24, 0.1, 0.84), FER * 1.6)

    P = piece('foin')
    paille = nuance('#dcc06a', 0.14, 4)
    P.boite('chaume', (-0.5, -0.32, 0), (0.5, 0.32, 0.5), paille)
    for x in (-0.22, 0.22):
        P.boite('tissu', (x - 0.02, -0.33, -0.01), (x + 0.02, 0.33, 0.51), lin('#8a5a3a'))
    for i in range(9):
        a = TAU * _h(i, 3)
        P.tube('chaume', [(0.4 * math.cos(a), 0.25 * math.sin(a), 0.48), (0.5 * math.cos(a), 0.3 * math.sin(a), 0.62 + 0.1 * _h(i, 5))], [0.015, 0.004], paille, n=4)

    P = piece('seau')
    bois = nuance('#a67c4c', 0.1, 10)
    P.cyl('bois', (0, 0), 0.24, 0.3, 0, 0.5, bois, n=14, bas=b2)
    P.anneau('bois', (0, 0), 0.26, 0.3, 0.46, 0.5, bois, n=14)
    P.poly('eau_calme', [(0.265 * math.cos(TAU * i / 14), 0.265 * math.sin(TAU * i / 14), 0.42) for i in range(14)], lin('#4f8fb0'), Z)
    for z in (0.1, 0.38):
        r = 0.24 + 0.06 * z / 0.5 + 0.008
        P.cyl('fer', (0, 0), r, r + 0.007, z - 0.025, z + 0.025, FER, n=14)
    P.tube('fer', [(-0.3, 0, 0.46), (-0.22, 0, 0.72), (0, 0, 0.82), (0.22, 0, 0.72), (0.3, 0, 0.46)], 0.016, FER, n=5)

    P = piece('fanion')
    P.tube('bois', [(0, 0, 0), (0, 0, 1.3)], 0.025, lin('#a27a4a'), n=6)
    P.boule('fer', (0, 0, 1.32), 0.045, OR, n=6, m=5)
    for n_, e in ((-Y, -0.004), (Y, 0.004)):
        P.poly('tissu', [(0.02, 0, 1.25), (0.8, 0, 1.25), (0.8, 0, 0.72), (0.02, 0, 0.72)], lin('#b3262b'), n_)
        for (xa, xb) in ((0.1, 0.41), (0.72, 0.41)):
            P.poly('tissu', [(xa, e, 0.8), (xb, e, 1.1), (xb, e, 1.22), (xa, e, 0.92)], OR, n_)

    P = piece('pain')
    P.boule('uni', (0, 0, 0.14), (0.3, 0.3, 0.17), nuance('#c98a45', 0.1, 12), n=12, m=7)
    for a in (-0.5, 0, 0.5):
        P.pousse(rz(a)); P.boule('uni', (0, 0, 0.27), (0.2, 0.02, 0.035), lin('#ecd3a0'), n=6, m=3); P.tire()


# ------------------------------------------------------------------ l'histoire : de la motte au donjon de pierre
def socle(P, r=23):
    herbe = nuance('#86ad52', 0.1, 0.12)
    P.cyl('herbe', (0, 0), r, r, -1.2, 0, lin('#6a5a44'), n=40, haut=herbe)


def hutte(P, x, y, ang, w=4.2, d=3.2, h=1.9):
    P.pousse(tr(x, y, 0), rz(ang))
    mur = pierre('#d9c9a4', pied=0, haut=2, mousse=False, grain=0.06)
    P.boite('crepi', (-w / 2, -d / 2, 0), (w / 2, d / 2, h), mur, sans='z-z+')
    P.toit2('chaume', -w / 2, w / 2, -d / 2, d / 2, h, d * 0.62, nuance(C_CHAUME, 0.14, 0.7), axe='x', debord=0.5, ep=0.28, pmat='crepi', pcol=mur, dcol=lin('#8a7340'))
    P.boite('bois', (-0.4, -d / 2 - 0.04, 0), (0.4, -d / 2 + 0.1, 1.6), nuance('#6b4a30', 0.1, 3), sans='y+')
    P.tire()


def palissade(P, c, r, h, a0=0.0, a1=TAU, z=0.0, pas=0.42):
    """Des pieux serrés, taillés en pointe."""
    n = max(3, int(r * (a1 - a0) / pas))
    for i in range(n):
        a = a0 + (a1 - a0) * (i + 0.5) / n
        x, y = c[0] + r * math.cos(a), c[1] + r * math.sin(a)
        hh = h * (0.93 + 0.14 * _h(i, int(r * 10)))
        col = lin('#8a6644') * (0.82 + 0.36 * _h(i, 7))
        P.cyl('bois_uni', (x, y), 0.21, 0.19, z, z + hh, col, n=5)
        P.cyl('bois_uni', (x, y), 0.19, 0.0, z + hh, z + hh + 0.38, col * 1.1, n=5)


def motte():
    """Vers l'an 1000 : une butte de terre, une tour et une palissade de bois."""
    P = piece('motte'); socle(P)
    herbe = lambda p: lin('#7fa64e') * (0.8 + 0.3 * doux(p[2] / 6)) * (0.92 + 0.16 * bruit(p[0] * 0.3, p[1] * 0.3))
    c = (6.0, 5.0)
    P.anneau('uni', c, 0.1, 12.6, 0.0, 0.05, lin('#5c4f38'), n=32, dedans=False)        # le fossé creusé autour
    P.cyl('herbe', c, 10.6, 5.6, 0.03, 6.6, herbe, n=32, rangs=4, haut=lin('#9a8a62'))
    palissade(P, c, 5.2, 2.1, z=6.6, a0=-2.2 + 0.32, a1=-2.2 - 0.32 + TAU)
    # la tour de bois, à l'étage en surplomb
    b = nuance(C_BOIS, 0.12, 1.2); b2 = lin(C_BOIS2)
    P.boite('bois', (c[0] - 1.9, c[1] - 1.9, 6.6), (c[0] + 1.9, c[1] + 1.9, 12.4), b, sans='z-')
    for sx in (-1, 1):
        for sy in (-1, 1):
            P.boite('bois', (c[0] + sx * 1.9 - 0.16, c[1] + sy * 1.9 - 0.16, 6.6), (c[0] + sx * 1.9 + 0.16, c[1] + sy * 1.9 + 0.16, 12.4), b2)
    P.boite('bois', (c[0] - 2.5, c[1] - 2.5, 12.4), (c[0] + 2.5, c[1] + 2.5, 14.5), b)
    for q in range(4):
        P.pousse(tr(c[0], c[1], 0), rz(q * math.pi / 2))
        for x in (-1.3, 0, 1.3): P.boite('sombre', (x - 0.3, -2.52, 13.3), (x + 0.3, -2.4, 13.75), SOMBRE, sans='y+')
        P.tire()
    P.cyl('chaume', c, 4.1, 0.0, 14.5, 17.6, nuance(C_CHAUME, 0.12, 0.6), n=4, a0=math.pi / 4, a1=TAU + math.pi / 4)
    P.boite('sombre', (c[0] - 0.45, c[1] - 1.93, 6.7), (c[0] + 0.45, c[1] - 1.8, 8.4), SOMBRE, sans='y+')
    # la basse-cour : une palissade, des huttes, des bêtes ; un pont de bois monte à la motte
    cb = (-7.5, -6.5)
    palissade(P, cb, 10.5, 2.3, a0=0.95, a1=TAU - 0.15 + 0.0)
    hutte(P, -11.5, -4.5, 0.6); hutte(P, -5.5, -12.0, -0.3, w=4.8); hutte(P, -12.5, -11.5, 1.2, w=3.6, d=3.0)
    a = np.array([-1.2, -1.2, 0.2]); d_ = np.array([c[0] - 4.2, c[1] - 4.4, 6.65])
    poutre(P, 'bois', a, d_, 1.5, b, 0.14)
    for t in (0.25, 0.55, 0.8):
        p = a + (d_ - a) * t
        for s in (-0.7, 0.7):
            P.boite('bois', (p[0] + s * 0.72 - 0.1, p[1] - s * 0.72 - 0.1, 0), (p[0] + s * 0.72 + 0.1, p[1] - s * 0.72 + 0.1, p[2]), b2)
    for i, (x, y) in enumerate(((-8.5, -8.0), (-9.6, -7.2), (-3.5, -7.5))):      # des moutons
        P.boule('uni', (x, y, 0.55), (0.55, 0.38, 0.36), lin('#efe9dc'), n=8, m=5)
        P.boule('uni', (x + 0.55, y, 0.7), (0.2, 0.16, 0.18), lin('#3a3028'), n=6, m=5)
        for dx in (-0.3, 0.3):
            P.cyl('uni', (x + dx, y), 0.06, 0.05, 0, 0.3, lin('#3a3028'), n=5)
    for i in range(3): tonneau(P, -14.0 + i * 0.9, -7.6 - i * 0.2)


def donjon_pierre():
    """Vers 1100 : un gros donjon carré en pierre, entouré d'un mur."""
    P = piece('vieux_donjon'); socle(P)
    herbe = lambda p: lin('#7fa64e') * (0.85 + 0.25 * doux(p[2] / 3)) * (0.92 + 0.16 * bruit(p[0] * 0.3, p[1] * 0.3))
    P.cyl('herbe', (0, 0), 17.5, 13.5, 0.03, 2.4, herbe, n=32, rangs=2, haut=lin('#a89872'))
    col = pierre(C_PIERRE2, pied=2.4, haut=7, mousse=False)
    haut = pierre(C_PIERRE2, pied=16, haut=5, mousse=False)
    cx, cy, d, zt = 1.5, 2.0, 4.6, 21.0
    P.pousse(tr(cx, cy, 0))
    for q in range(4):
        P.pousse(rz(q * math.pi / 2))
        P.poly('pierre', [(-d - 0.9, -d - 0.9, 2.3), (d + 0.9, -d - 0.9, 2.3), (d, -d, 5.0), (-d, -d, 5.0)], col, -Y)
        P.poly('pierre', [(-d, -d, 5.0), (d, -d, 5.0), (d, -d, zt), (-d, -d, zt)], col, -Y)
        for x in (-d + 0.8, 0.0, d - 0.8):
            P.boite('pierre', (x - 0.8, -d - 0.32, 4.8), (x + 0.8, -d, zt - 2.0), col, sans='y+')
        P.boite('pierre', (-d - 0.28, -d - 0.28, zt - 1.2), (d + 0.28, -d + 0.25, zt + 0.95), haut, sans='z-')
        P.merlons_droits('pierre', (-d - 0.28, -d - 0.28), (d + 0.28, -d - 0.28), zt + 0.95, zt + 1.95, 0.55, haut, pas=1.85, plein=0.58)
        P.pousse(tr(0, -d, 0))
        for x in (-2.3, 2.3): fente(P, x, 8.0, h=1.3)
        baie(P, -2.3, 13.6, 1.4, 1.9, double=True); baie(P, 2.3, 13.6, 1.4, 1.9, double=True)
        P.tire(); P.tire()
    P.poly('pierre', [(-d, -d, zt), (d, -d, zt), (d, d, zt), (-d, d, zt)], lin(C_DALLE) * 0.8, Z)
    P.pousse(tr(0, -d, 0)); baie(P, 0, 8.4, 1.4, 2.4, mat='bois', col=nuance(C_BOIS2, 0.1, 2)); P.tire()
    P.tire()
    b, b2 = nuance(C_BOIS, 0.12, 1.4), lin(C_BOIS2)
    yb = cy - d - 0.34
    P.boite('bois', (cx - 1.3, yb - 1.6, 8.2), (cx + 1.3, yb, 8.36), b)
    for x in (cx - 1.2, cx + 1.2): P.boite('bois', (x - 0.1, yb - 1.55, 2.3), (x + 0.1, yb - 1.35, 8.2), b2)
    for y in (yb - 1.5, yb - 0.5):
        poutre(P, 'bois', (cx + 1.3, y, 8.2), (cx + 8.6, y, 2.5), 0.12, b2, 0.3)
    for i in range(11):
        x = cx + 1.3 + i * 0.64; z = 8.2 - (i + 1) * 0.5
        P.boite('bois', (x, yb - 1.6, z + 0.25), (x + 0.66, yb - 0.4, z + 0.36), b)
    # le mur d'enceinte (la « chemise »), sa porte, des appentis de bois
    R = 12.6
    P.anneau('pierre', (0, 0), R - 0.9, R, 1.6, 6.2, pierre(C_PIERRE2, pied=1.6, haut=4, mousse=False), n=40, a0=-math.pi / 2 + 0.17, a1=-math.pi / 2 - 0.17 + TAU)
    P.merlons_ronds('pierre', (0, 0), R - 0.45, R, 6.2, 7.2, pierre(C_PIERRE2, pied=4, haut=3, mousse=False), nb=30, plein=0.5, n=2, phase=0.1)
    P.boite('pierre', (-2.1, -R - 0.2, 1.6), (-1.5, -R + 1.2, 7.4), col); P.boite('pierre', (1.5, -R - 0.2, 1.6), (2.1, -R + 1.2, 7.4), col)
    P.boite('pierre', (-2.1, -R - 0.2, 5.2), (2.1, -R + 1.2, 7.4), col)
    P.boite('bois', (-1.5, -R + 0.3, 2.3), (1.5, -R + 0.45, 5.2), nuance(C_BOIS2, 0.1, 2))
    P.dalle('terre', [(-1.6, -22.5, 0.06), (1.6, -22.5, 0.06), (1.5, -R + 0.2, 2.42), (-1.5, -R + 0.2, 2.42)], 0.1, lin('#c9b78e'))
    for (x, y, a) in ((-7.5, 4.5, 1.2), (6.5, -6.5, -0.6)):
        hutte(P, x, y, a, w=4.4, d=3.0, h=1.7)
        P.M = np.eye(4)
    P.pousse(tr(0, 0, 2.4)); P.tire()
    for i in range(3): tonneau(P, 7.5 + i * 0.9, 5.5 + 0.3 * i, z=2.4)


def sortie(nom, noms):
    import bpy
    vide()
    for P in pieces:
        if P.nom in noms and P.f:
            P.objet(); print('%-14s %6d triangles' % (P.nom, P.tris()))
    f = os.path.join(ICI, '..', 'modeles', nom)
    exporte(f); allege(f)
    print(f, os.path.getsize(f) // 1024, 'Ko')


if __name__ == '__main__':
    pieces.clear()
    seigneur(); dame(); chevalier(); forgeron(); paysan(); paysanne(); cheval(); objets()
    motte(); donjon_pierre()
    sortie('gens.glb', ['seigneur', 'dame', 'chevalier', 'forgeron', 'paysan', 'paysanne', 'cheval', 'marteau', 'foin', 'seau', 'fanion', 'pain'])
    sortie('histoire.glb', ['motte', 'vieux_donjon'])
