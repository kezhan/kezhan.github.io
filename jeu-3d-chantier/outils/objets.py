"""Personnages, matériel, machines simples et décor -> modeles/objets.glb   (python3 outils/objets.py)"""
from atelier import *

NOIR, FONCE, GRIS, CLAIR, BLANC = hexa('#24272c'), hexa('#3a4048'), hexa('#8b939b'), hexa('#c4cad0'), hexa('#f7f3e8')
JAUNE, ORANGE, ROUGE, BLEU, VERT = hexa('#f8b013'), hexa('#f26a1f'), hexa('#dd3b30'), hexa('#2f7fcf'), hexa('#3d9e52')
BOISC, BOISF, BR = hexa('#d3a062'), hexa('#8a5a30'), hexa('#c4552f')
T = Matrix.Translation


# ------------------------------------------------------------------ les personnages (1,75 m ; ils regardent vers +X)
def bonhomme(nom, peau, cheveux, haut, bas, casque=None, gilet=None, chignon=False, k=1.0, cartable=None, jupe=None):
    """Pièces : corps (avec la tête), bras_g, bras_d (axe à l'épaule), jambe_g, jambe_d (axe à la hanche). Les mains pendent."""
    m = Modele(nom, ao=.5, force=.5, sale=.25 if casque else 0); pe, ch, ha, ba = hexa(peau), hexa(cheveux), hexa(haut), hexa(bas)
    c = m.piece('corps', pos=(0, 0, .72 * k)); c.repere = Matrix.Scale(k, 4)
    c.boule((0, 0, .28), (.2, .25, .36), ha, MAT, sub=2 if gilet else 3, forme=lambda n: 1 + .08 * (1 - abs(n.z)))
    c.boule((0, 0, .02), (.19, .23, .16), jupe and hexa(jupe) or ba, MAT, sub=2)
    if jupe: c.revol([(.0, .2), (.2, .18), (.33, -.16), (.3, -.17), (.0, -.05)], hexa(jupe), MAT, 18)
    if gilet:
        g = hexa(gilet)
        c.boule((0, 0, .29), (.215, .268, .345), g, MAT, sub=3, forme=lambda n: 1 + .08 * (1 - abs(n.z)))
        for z in (.14, .34): c.revol([(.0, z - .035), (.238, z - .035), (.242, z), (.238, z + .035), (.0, z + .035)], hexa('#eef3d8'), mat(.4), 24, Matrix.Diagonal((.97, 1.19, 1, 1)))
    c.cyl((0, 0, .58), (0, 0, .72), .085, pe, MAT, seg=12, b=0)
    # la tête, un peu grande, comme une figurine
    c.boule((0, 0, .9), (.225, .22, .235), pe, mat(.65), sub=3)
    c.boule((.215, 0, .87), (.04, .038, .035), mel(pe, hexa('#d9604a'), .22), mat(.65), sub=2)
    for s in (-1, 1):
        c.boule((.193, s * .083, .935), (.024, .027, .037), NOIR, mat(.15), sub=2); c.boule((.214, s * .083 + .008, .95), .009, (1, 1, 1), mat(.2), sub=1)
        c.boule((.162, s * .125, .85), (.035, .035, .026), mel(pe, hexa('#ef6a5a'), .4), mat(.7), sub=2); c.boule((0, s * .218, .9), (.04, .025, .05), pe, mat(.65), sub=2)
        c.tube([(.205, s * .055, .995), (.2, s * .085, 1.008), (.185, s * .118, .998)], .009, ch, MAT, seg=5)
    c.tube([(.196 + .012 * math.cos(a), .075 * math.sin(a), .82 - .03 * math.cos(a)) for a in [math.radians(d) for d in range(-75, 76, 25)]], .0095, hexa('#a03c34'), MAT, seg=5)
    c.boule((-.035, 0, .95), (.232, .238, .225), ch, MAT, sub=3, forme=lambda n: 1 if n.x < .2 or n.z > .55 else .86)
    if chignon: c.boule((-.23, 0, 1.0), .1, ch, MAT, sub=2)
    if chignon == 'couettes':
        for s in (-1, 1): c.boule((-.05, s * .27, .92), (.07, .07, .11), ch, MAT, sub=2)
    if casque:
        q = hexa(casque)
        c.revol([(.0, .245), (.07, .243), (.16, .2), (.225, .11), (.25, .0), (.262, -.015), (.24, -.02), (.0, -.0)], q, PLASTIQUE, 24, T(Vector((-.01, 0, 1.0))) @ Matrix.Diagonal((1.05, 1, 1, 1)))
        c.profil(coins_ronds([(.12, -.19), (.37, -.13), (.37, .13), (.12, .19)], [.02, .12, .12, .02], 5), .975, 1.0, q, PLASTIQUE, b=.008, seg=1, plan='XY')
        for y in (-.07, 0, .07): c.tube([(.18, y, 1.13), (.07, y, 1.225), (-.08, y, 1.245), (-.2, y, 1.15)], .018, q, PLASTIQUE, seg=6)
    if cartable: c.boite((-.27, 0, .32), (.14, .34, .38), hexa(cartable), PLASTIQUE, b=.05); c.boite((-.35, 0, .27), (.03, .26, .16), mel(hexa(cartable), (1, 1, 1), .25), PLASTIQUE, b=.015)
    for s, n in ((1, 'g'), (-1, 'd')):
        b = m.piece('bras_' + n, c, (0, s * .27 * k, .5 * k)); b.repere = Matrix.Scale(k, 4)
        b.boule((0, 0, 0), .083, ha, MAT, sub=2); b.tube([(0, 0, 0), (0, s * .03, -.2), (.0, s * .035, -.26)], [.078, .066, .064], ha, MAT, seg=10)
        b.tube([(0, s * .033, -.24), (.01, s * .035, -.44)], [.05, .043], pe, mat(.65), seg=9); b.boule((.012, s * .035, -.5), (.062, .05, .07), (hexa('#f2c14a') if casque else pe), MAT, sub=2)
        j = m.piece('jambe_' + n, pos=(0, s * .115 * k, .72 * k)); j.repere = Matrix.Scale(k, 4)
        j.tube([(0, 0, .02), (0, 0, -.35), (0, 0, -.62)], [.105, .09, .085], pe if jupe else ba, MAT, seg=11)
        j.boule((.045, 0, -.655), (.15, .088, .085), NOIR if casque else hexa(cartable or '#dd3b30'), PLASTIQUE, sub=2, forme=lambda n: 1 if n.z > -.7 else .95)
    return m


# ------------------------------------------------------------------ le matériel
def petit(nom, **o): m = Modele(nom, ao=o.pop('ao', .5), force=.5, **o); return m, m.racine


def materiel():
    out = []
    m, p = petit('cone'); out.append(m)
    p.boite((0, 0, .03), (.46, .46, .06), FONCE, CAOUTCHOUC, b=.02, seg=1)
    for r0, r1, z0, z1, c in ((.17, .135, .06, .24, ORANGE), (.135, .105, .24, .4, BLANC), (.105, .072, .4, .56, ORANGE), (.072, .035, .56, .72, BLANC)): p.revol([(r0, z0), (r1, z1)] + ([(0, z1)] if z1 > .7 else []), c, PLASTIQUE, 16)
    m, p = petit('barriere'); out.append(m)
    for z in (.45, .85):
        for k in range(6): p.boite((0, -1 + (k + .5) / 3, z), (.06, 1 / 3, .22), BLANC if k % 2 else ROUGE, PLASTIQUE, b=0)
    for s in (-1, 1): p.boite((0, s * .85, .5), (.08, .08, 1.0), CLAIR, ACIER, b=.015); p.boite((0, s * .85, .03), (.6, .1, .06), FONCE, PLASTIQUE, b=.02)
    m, p = petit('cloture'); out.append(m)              # un panneau de palissade, long de 3 m selon X
    for k in range(8): p.boite((-1.5 + .1875 + k * .375, 0, .75), (.36, .05, 1.4), mel(hexa('#f0ead8'), hexa('#d8cba8'), (k * 5 % 8) / 8) if k % 4 else BLEU, BOIS, b=.012)
    for z in (.35, 1.15): p.boite((0, .05, z), (3.0, .07, .12), BOISF, BOIS, b=.01)
    p.boite((-1.5, .06, .8), (.12, .12, 1.6), BOISF, BOIS, b=.02)
    m, p = petit('piquet'); out.append(m)
    p.cyl((0, 0, .02), (0, 0, 1.25), .05, BOISC, BOIS, seg=10, b=.015); p.cyl((0, 0, 1.0), (0, 0, 1.2), .056, ROUGE, PLASTIQUE, seg=10, b=0)
    m, p = petit('palette'); out.append(m)              # une palette de briques
    for y in (-.5, 0, .5): p.boite((0, y, .07), (1.3, .12, .14), BOISF, BOIS, b=.01)
    for k in range(5): p.boite((-.54 + k * .27, 0, .17), (.18, 1.2, .05), BOISC, BOIS, b=.01)
    for z in range(4):
        for i in range(4):
            for j in range(3): p.boite((-.45 + i * .3 + (.015 if z % 2 else 0), -.36 + j * .36, .28 + z * .175), (.285, .34, .165), mel(BR, hexa('#e08a55'), ((i * 3 + j * 5 + z * 7) % 6) / 7), mat(.9), b=0)
    m, p = petit('briques'); out.append(m)              # un petit chargement pour la brouette
    for z in range(2):
        for i in range(3):
            for j in range(2): p.boite((-.16 + i * .16, -.13 + j * .26, .06 + z * .125), (.15, .245, .115), mel(BR, hexa('#e08a55'), ((i * 3 + j * 5 + z * 7) % 6) / 7), mat(.9), b=.012, seg=1)
    m, p = petit('sacs'); out.append(m)
    for i, (x, y, z, a) in enumerate(((-.42, 0, .13, 4), (.42, .02, .13, -3), (0, .0, .37, 88), (0, .0, .6, 5))): p.boule((x if z < .3 else 0, y, z), (.42, .29, .14), mel(hexa('#d9cdb4'), hexa('#b9ab8d'), i / 4), MAT, sub=3, m=rot('Z', a), forme=lambda n: 1 + .12 * (abs(n.x) ** 4 + abs(n.y) ** 4)); p.boite((0 if z > .3 else x, y, z + .135), (.3, .3, .015), BLEU, MAT, b=0, r=rot('Z', a))
    m, p = petit('tonneau', sol=False); out.append(m)              # couché, axe selon Y ; origine au centre, rayon .45
    p.revol([(0, -.55), (.36, -.55), (.4, -.52), (.4, -.5), (.42, -.3), (.45, -.28), (.45, -.22), (.43, -.2), (.43, .2), (.45, .22), (.45, .28), (.42, .3), (.4, .5), (.4, .52), (.36, .55), (0, .55)], BLEU, PEINTURE, 32, rot('X', 90))
    for s in (-1, 1):
        for k in range(4): a = TAU * k / 4; p.boite((.24 * math.cos(a), s * .555, .24 * math.sin(a)), (.09, .02, .3), BLANC, PEINTURE, b=0, r=rot('Y', -k * 90 + 90))
    # ---- les machines simples
    m, p = petit('rocher'); out.append(m)
    rnd = random.Random(4); bos = [(Vector((rnd.gauss(0, 1), rnd.gauss(0, 1), rnd.gauss(0, 1))).normalized(), rnd.uniform(.72, .95)) for _ in range(26)]
    def caillou(n): return min(1.12, min([d / max(.05, n.dot(v)) for v, d in bos if n.dot(v) > .05] + [1.12]))
    p.boule((0, 0, .62), (.95, .8, .72), lambda c, n: mel(hexa('#9a938a'), hexa('#c9c0b0'), .5 + .5 * math.sin(c.x * 3 + c.z * 4) * .6 + .2 * n.z), BETON, sub=3, forme=caillou)
    m, p = petit('poutre', sol=False); out.append(m)              # le grand levier : 4 m, origine au milieu
    p.boite((0, 0, 0), (4.0, .26, .14), BOISC, BOIS, b=.03)
    for k in range(9): p.boite((-2 + k * .5, -.133, 0), (.03 if k % 2 else .045, .01, .14 if k % 2 == 0 else .07), ROUGE, MAT, b=0)
    for s in (-1, 1): p.boite((s * 1.93, 0, 0), (.1, .28, .16), FONCE, ACIER, b=.02)
    m, p = petit('cale'); out.append(m); p.profil([(-.42, 0), (.42, 0), (.07, .55), (-.07, .55)], -.4, .4, hexa('#a7713c'), BOIS, rond=[.03, .03, .06, .06], b=.03); p.boite((0, -.41, .2), (.4, .015, .1), ORANGE, PEINTURE, b=0)
    m, p = petit('planche', sol=False); out.append(m)             # la rampe : longue de 1 m selon X, le jeu l'étire
    for k in range(4): p.boite((0, -.54 + k * .36, -.04), (1.0, .35, .08), mel(BOISC, BOISF, (k * 3 % 4) / 9), BOIS, b=0)
    m, p = petit('brouette', ao=.4); out.append(m)                    # la roue est à l'avant (+X), l'axe à l'origine ; elle pivote autour
    c = m.piece('bac', pos=(0, 0, .22))
    bac = [(-.95, .32), (-.8, .12), (-.2, .1), (.22, .5), (.17, .52), (-.23, .17), (-.77, .19), (-.9, .36)]
    c.profil([(-1.0, .5), (-.82, .12), (-.22, .1), (.25, .5), (.2, .5), (-.24, .15), (-.79, .17), (-.95, .5)], -.36, .36, VERT, PEINTURE, b=.01, seg=1)
    for s in (-1, 1):
        c.profil([(-1.0, .5), (-.82, .12), (-.22, .1), (.25, .5)], s * .37 - .02, s * .37 + .02, VERT, PEINTURE, b=.012, seg=1)
        c.tube([(0, s * .1, 0), (-.25, s * .24, .06), (-.95, s * .3, .13), (-1.65, s * .3, .34)], .028, FONCE, ACIER, seg=8); c.tube([(-1.45, s * .3, .28), (-1.7, s * .3, .355)], .042, ORANGE, CAOUTCHOUC, seg=9)
        c.tube([(-.72, s * .28, .1), (-.86, s * .28, -.21), (-.7, s * .28, -.21)], .024, FONCE, ACIER, seg=7)
    r = m.piece('roue_b', pos=(0, 0, .22)); r.roue((0, 0, 0), .22, .11, ext=1, jante='#f8b013', seg=20); r.cyl((0, -.12, 0), (0, .12, 0), .03, FONCE, ACIER, seg=8)
    m, p = petit('traineau', ao=.4); out.append(m)                    # une palette nue qui frotte par terre ; 'roulettes' se glissent dessous
    for y in (-.5, 0, .5): p.boite((0, y, .08), (1.7, .14, .16), BOISF, BOIS, b=.02)
    for k in range(6): p.boite((-.7 + k * .28, 0, .2), (.24, 1.25, .07), BOISC, BOIS, b=.015)
    m, p = petit('roulettes', ao=.3); out.append(m)
    p = m.piece('train1', pos=(.6, 0, .2)); m.piece('train2', pos=(-.6, 0, .2)).comme = p
    p.cyl((0, -.55, 0), (0, .55, 0), .035, FONCE, ACIER, seg=8, b=0)
    for s in (-1, 1): p.roue((0, s * .62, 0), .2, .12, ext=s, seg=16, jante='#f8b013')
    m, p = petit('portique'); out.append(m)              # le cadre de bois qui porte la poulie : 5,2 m de haut
    for sx in (-1, 1):
        for sy in (-1, 1): p.barre((sx * 1.35, sy * 1.05, 0), (sx * 1.1, 0, 5.1), .17, BOISC, BOIS, b=.02)
        p.barre((sx * 1.27, -.72, 1.6), (sx * 1.27, .72, 1.6), .13, BOISF, BOIS, b=.01); p.barre((sx * 1.19, -.36, 3.4), (sx * 1.19, .36, 3.4), .12, BOISF, BOIS, b=.01)
    p.barre((-1.6, 0, 5.15), (1.6, 0, 5.15), .24, BOISC, BOIS, b=.03)
    m, p = petit('poulie', sol=False, ao=.3); out.append(m)       # une roue à gorge d'axe Y, rayon .24
    p.revol([(0, -.05), (.05, -.06), (.09, -.045), (.2, -.04), (.255, -.05), (.265, -.035), (.215, 0), (.265, .035), (.255, .05), (.2, .04), (.09, .045), (.05, .06), (0, .05)], JAUNE, PEINTURE, 30, rot('X', 90))
    for k in range(5): a = TAU * k / 5; p.cyl((.145 * math.cos(a), -.046, .145 * math.sin(a)), (.145 * math.cos(a), .046, .145 * math.sin(a)), .033, FONCE, PLASTIQUE, seg=8, b=0)
    m, p = petit('chape', sol=False, ao=.3); out.append(m)        # les joues qui tiennent une poulie, crochet en haut
    for s in (-1, 1): p.boite((0, s * .085, .12), (.12, .025, .5), FONCE, ACIER, b=.01)
    p.boite((0, 0, .37), (.14, .2, .06), FONCE, ACIER, b=.015); p.cyl((0, -.11, 0), (0, .11, 0), .04, GRIS, ACIER, seg=10); p.tube([(.09 * math.sin(a), 0, .47 - .09 * math.cos(a)) for a in [math.radians(d) for d in range(0, 361, 45)]], .02, FONCE, ACIER, seg=6)
    m, p = petit('tuiles', ao=.4); out.append(m)                      # un plateau de tuiles prêt à monter ; l'anneau est à 1,15 m
    p.boite((0, 0, .06), (1.15, .85, .1), BOISF, BOIS, b=.02)
    for i in range(6):
        for s in (-1, 1): p.boite((-.42 + i * .168, s * .2, .32), (.05, .36, .4), mel(hexa('#c9502c'), hexa('#e8854f'), ((i * 3 + s) % 5) / 5), mat(.6), b=0, r=rot('Y', 12))
    for sx in (-1, 1):
        for sy in (-1, 1): p.tube([(sx * .55, sy * .4, .1), (0, 0, 1.12)], .014, hexa('#e8d9b0'), MAT, seg=5)
    p.tube([(.06 * math.sin(a), 0, 1.16 - .06 * math.cos(a)) for a in [math.radians(d) for d in range(0, 361, 45)]], .017, FONCE, ACIER, seg=6)
    # ---- le fil à plomb et le niveau
    m, p = petit('plomb', sol=False, ao=.2); out.append(m)
    p.revol([(0, -.34), (.02, -.3), (.075, -.14), (.085, -.05), (.07, 0), (.03, .02), (.022, .06), (0, .06)], hexa('#d9a02c'), metal(.22), 20)
    m, p = petit('niveau', sol=False, ao=.2); out.append(m)       # 1,2 m ; la fiole est au milieu, la bulle est dessinée par le jeu
    p.boite((0, 0, 0), (1.2, .12, .2), JAUNE, PEINTURE, b=.025); p.boite((0, 0, .0), (.4, .135, .15), FONCE, PLASTIQUE, b=.02)
    for s in (-1, 1): p.boite((s * .44, 0, 0), (.16, .135, .09), FONCE, PLASTIQUE, b=.02); p.boite((s * .595, 0, 0), (.03, .13, .21), ROUGE, PLASTIQUE, b=.01)
    p.cyl((-.16, 0, .045), (.16, 0, .045), .062, hexa('#c6f04a'), LUEUR, seg=16, b=.03)
    m, p = petit('vis'); out.append(m)              # un petit vérin à vis qu'on monte et qu'on descend
    p.boite((0, 0, .04), (.4, .4, .08), FONCE, ACIER, b=.02); p.cyl((0, 0, .06), (0, 0, .34), .1, ORANGE, PEINTURE, seg=16); p.cyl((0, 0, .3), (0, 0, .6), .05, CLAIR, CHROME, seg=12)
    # ---- le coffrage (4 ans, le béton) : un cadre de planches à trois cases, posé au sol, haut de .55
    m, p = petit('coffrage'); out.append(m); L2, P2 = 6.35, 3.85
    for s in (-1, 1): p.boite((0, s * P2, .28), (2 * L2 + .12, .1, .62), BOISC, BOIS, b=.0); p.boite((s * L2, 0, .28), (.1, 2 * P2, .62), BOISC, BOIS, b=.015); p.boite((s * L2 / 3, 0, .24), (.1, 2 * P2, .54), BOISC, BOIS, b=.015)
    for k in range(9):
        for s in (-1, 1): p.boite((-L2 + .3 + k * (2 * L2 - .6) / 8, s * (P2 + .1), .3), (.1, .12, .8), BOISF, BOIS, b=0)
    return out


# ------------------------------------------------------------------ le décor et la cour
def decor():
    out = []
    m, p = petit('baraque', ao=1.0); out.append(m)              # le bureau de chantier, vert ; porte vers +X
    p.boite((0, 0, 1.45), (2.6, 5.4, 2.6), hexa('#3f9d8f'), PEINTURE, b=.07); p.boite((0, 0, 2.82), (2.75, 5.55, .16), BLANC, PEINTURE, b=.05)
    for s in (-1, 1): p.boite((0, s * 1.9, .08), (2.2, .4, .16), BOISF, BOIS, b=.02)
    for k in range(13): p.boite((1.305, -2.5 + k * .417, 1.45), (.03, .07, 2.4), hexa('#348a7d'), PEINTURE, b=0)
    p.boite((1.32, 1.5, 1.25), (.08, .95, 2.05), BLANC, PEINTURE, b=.02); p.boite((1.36, 1.5, 1.65), (.03, .6, .7), hexa('#1d4560'), VERRE, b=0); p.boite((1.42, 1.18, 1.15), (.08, .05, .14), FONCE, ACIER, b=.01)
    p.boite((1.32, -.9, 1.7), (.08, 2.0, 1.0), BLANC, PEINTURE, b=.02); p.boite((1.36, -.9, 1.7), (.03, 1.8, .82), hexa('#1d4560'), VERRE, b=0)
    p.boite((1.75, 1.5, .1), (.8, 1.1, .16), BOISC, BOIS, b=.02)
    def arbre(nom, touffes, tronc, tons, h):
        m, p = petit(nom, ao=1.6); a, b = map(hexa, tons)
        p.tube([(0, 0, -.1), (.03, .02, h * .5), (-.05, .04, h), (0, 0, h * 1.5)], [tronc * 1.35, tronc * .9, tronc * .75, tronc * .3], hexa('#7a5232'), MAT, seg=9)
        p.tube([(0, 0, h * .8), (.5, .2, h * 1.35)], [tronc * .5, tronc * .2], hexa('#7a5232'), MAT, seg=7); p.tube([(0, 0, h * .7), (-.5, -.25, h * 1.25)], [tronc * .5, tronc * .2], hexa('#7a5232'), MAT, seg=7)
        for i, (x, y, z, r) in enumerate(touffes):
            f = lambda n, i=i: 1 + .07 * math.sin(n.x * 7 + i) * math.sin(n.y * 6 + i * 2) + .06 * math.sin(n.z * 9 + n.x * 5)
            p.boule((x, y, z), (r, r, r * .86), lambda c, n, r=r: mel(b, a, .5 + .5 * c.z / r + .12 * math.sin(c.x * 9 + c.y * 7)), MAT, sub=3 if r > 1.2 else 2, forme=f)
        return m
    out.append(arbre('arbre', [(0, 0, 3.5, 1.35), (.95, .3, 2.95, .95), (-.9, -.25, 3.0, 1.0), (.15, -.95, 2.85, .9), (-.1, .95, 2.95, .9)], .2, ('#8fcf4d', '#3f8a35'), 1.9))
    out.append(arbre('arbre2', [(0, 0, 2.5, .95), (.05, 0, 3.5, .85), (0, .05, 4.4, .6)], .15, ('#5fb255', '#2b7040'), 1.6))
    m, p = petit('buisson', ao=.8); out.append(m)
    for i, (x, y, r) in enumerate(((0, 0, .62), (.55, .15, .45), (-.5, -.1, .5))): p.boule((x, y, r * .62), (r, r, r * .85), lambda c, n, r=r: mel(hexa('#33793a'), hexa('#86c64a'), .5 + .5 * c.z / r), MAT, sub=2, forme=lambda n, i=i: 1 + .09 * math.sin(n.x * 8 + i) * math.sin(n.y * 7 + n.z * 5))
    for i, (mu, to, h) in enumerate((('#f6d9b0', '#b5533a', 3.2), ('#dfe9ee', '#4d6f8f', 4.6))):
        m, p = petit('maison%d' % (i + 1), ao=1.5); out.append(m); c = hexa(mu); l, pr = 5.5, 5.0
        p.boite((0, 0, h / 2), (l, pr, h), c, MAT, b=.03, seg=1); p.boite((0, 0, .2), (l + .12, pr + .12, .4), hexa('#b9ab95'), MAT, b=.02, seg=1)
        for s in (-1, 1): p.profil([(-pr / 2, h), (pr / 2, h), (0, h + 2)], s * l / 2 - .1, s * l / 2 + .1, c, MAT, b=0, r=rot('Z', 90))
        for s in (-1, 1): q = math.degrees(math.atan2(2, pr / 2)); p.boite((0, s * (pr / 4 + .12), h + .95), (l + .7, 3.65, .18), hexa(to), mat(.7), b=.05, seg=1, r=rot('X', -s * q))
        p.boite((1.4, .9, h + 2.0), (.6, .6, 1.3), hexa('#a85a40'), MAT, b=.04, seg=1); p.boite((1.4, .9, h + 2.7), (.75, .75, .12), hexa('#d8cdb8'), MAT, b=.03, seg=1)
        for et in range(2 if h > 4 else 1):
            for x in (-1.7, 1.7) + ((0,) if et else ()):
                z = 1.65 + et * 2.0; p.boite((x, -pr / 2 - .02, z), (1.05, .1, 1.15), BLANC, PLASTIQUE, b=.02); p.boite((x, -pr / 2 - .06, z), (.85, .06, .95), hexa('#35617c'), VERRE, b=0); p.boite((x, -pr / 2 - .1, z), (.05, .04, .95), BLANC, PLASTIQUE, b=0)
        p.boite((0, -pr / 2 - .02, 1.05), (.95, .1, 2.1), hexa(to), PEINTURE, b=.03)
    # la cour de récréation
    m, p = petit('toboggan', ao=.7); out.append(m)           # l'échelle à gauche (-X), la glissière vers +X ; l'anneau de levage au-dessus
    p.boite((-.9, 0, 1.6), (.95, .9, .1), JAUNE, PEINTURE, b=.03)
    for sx in (-1.32, -.48):
        for sy in (-.42, .42): p.cyl((sx, sy, 0), (sx, sy, 2.55 if sx < -1 or True else 2), .055, BLEU, PEINTURE, seg=12)
    p.revol([(1.0, 0), (.0, .75)], ROUGE, PEINTURE, 4, T(Vector((-.9, 0, 2.5))) @ rot('Z', 45)); p.revol([(.0, .0), (1.0, 0)], ROUGE, PEINTURE, 4, T(Vector((-.9, 0, 2.5))) @ rot('Z', 45))
    for k in range(6): p.cyl((-1.4 - .09 * (5 - k), -.3, .25 + k * .26), (-1.4 - .09 * (5 - k), .3, .25 + k * .26), .032, JAUNE, PEINTURE, seg=8, b=0)
    for s in (-1, 1): p.tube([(-1.95, s * .32, 0), (-1.38, s * .32, 1.62)], .04, BLEU, PEINTURE, seg=8)
    g = [(-.45, 1.64), (-.15, 1.55), (.9, .72), (1.75, .24), (2.3, .18)]
    p.profil(g + [(x, z - .07) for x, z in g[::-1]], -.36, .36, ORANGE, PEINTURE, b=.015, seg=1)
    for s in (-1, 1): p.profil([(x, z + .2) for x, z in g] + [(x, z - .09) for x, z in g[::-1]], s * .38 - .04, s * .38 + .04, ORANGE, PEINTURE, b=.03, seg=1)
    p.cyl((1.85, -.3, 0), (1.85, -.3, .22), .05, BLEU, PEINTURE, seg=8); p.cyl((1.85, .3, 0), (1.85, .3, .22), .05, BLEU, PEINTURE, seg=8)
    m, p = petit('banc'); out.append(m)
    for k in range(3): p.boite((-.16 + k * .17, 0, .45), (.14, 1.7, .06), BOISC, BOIS, b=.015)
    for k in range(2): p.boite((-.3 - k * .03, 0, .66 + k * .17), (.05, 1.7, .13), BOISC, BOIS, b=.015, r=rot('Y', -10))
    for s in (-1, 1): p.tube([(.14, s * .65, 0), (.12, s * .65, .4), (-.2, s * .65, .4), (-.34, s * .65, .92)], .03, FONCE, ACIER, seg=7); p.tube([(-.2, s * .65, .4), (-.28, s * .65, 0)], .03, FONCE, ACIER, seg=7)
    m, p = petit('drapeau', ao=.4); out.append(m)            # mât de 5 m et drapeau tricolore qui ondule
    p.cyl((0, 0, 0), (0, 0, 5), .045, BLANC, PEINTURE, seg=10); p.boule((0, 0, 5.05), .09, hexa('#f2b52c'), metal(.25), sub=2)
    for i, c in enumerate(('#2450a4', '#f7f5ee', '#e03a3c')):
        for f in (0, 1):
            bm = bmesh.new(); gr = [[bm.verts.new((.05 + (i + k / 4) * .5, .1 * math.sin((i + k / 4) * 2.4) + (.012 if f else 0), 4.85 - z * 1.0 - .05 * (i + k / 4))) for z in (0, 1)] for k in range(5)]
            for a, b in zip(gr, gr[1:]): bm.faces.new((a[0], a[1], b[1], b[0]) if not f else (a[0], b[0], b[1], a[1]))
            bm.normal_update(); p.ajoute(bm, hexa(c), MAT)
    m, p = petit('panneau', ao=.4); out.append(m)            # le panneau du chantier, vu depuis -Y
    for s in (-1, 1): p.boite((s * 1.0, .05, .95), (.1, .1, 1.9), BOISF, BOIS, b=.02)
    p.boite((0, 0, 1.45), (2.5, .08, 1.15), JAUNE, PEINTURE, b=.03); p.boite((0, -.03, 1.45), (2.34, .06, 1.0), BLANC, PEINTURE, b=.02)
    p.texte('CHANTIER', (0, -.07, 1.6), .38, .01, hexa('#dd3b30')); p.texte('DE L’ÉCOLE', (0, -.07, 1.15), .3, .01, FONCE)
    m, p = petit('arche', ao=.4); out.append(m)              # une porte gonflable à franchir en camion, large de 5 m (selon Y) ; couleur mise par le jeu
    a = [(0, 2.6 * math.cos(math.pi * k / 16), 3.9 * math.sin(math.pi * k / 16) ** .7) for k in range(17)]
    p.tube(a, .3, (1, 1, 1), PLASTIQUE, seg=12)
    for k in (3, 5, 7, 9, 11, 13): u, v = Vector(a[k]), Vector(a[k + 1]); p.tube([u, v], .31, (.35, .35, .35), PLASTIQUE, seg=12)
    # une roche dure, un os et un coquillage à trouver dans la tranchée ? non : juste des cailloux
    m, p = petit('caillou', ao=.2); out.append(m); p.boule((0, 0, .1), (.2, .16, .13), hexa('#a39a8c'), BETON, sub=2, forme=lambda n: 1 + .15 * math.sin(n.x * 5 + 1) * math.sin(n.y * 4))
    return out


if __name__ == '__main__':
    gens = [bonhomme('ouvrier', '#f0b58d', '#6b3f22', '#2f6fb3', '#34466b', '#f8b013', '#ff7a1a'),
            bonhomme('ouvriere', '#8a5634', '#1f1512', '#3b8f6b', '#4a4038', '#f7f3e8', '#f4e02a', chignon=True),
            bonhomme('enfant1', '#f4c29c', '#c8752e', '#dd3b30', '#2f6fb3', k=.68, cartable='#2f9e8f'),
            bonhomme('enfant2', '#9c6440', '#20140f', '#f8b013', '#7a4aa0', k=.66, cartable='#dd3b30', jupe='#7a4aa0', chignon='couettes')]
    exporte('objets', gens + materiel() + decor())
