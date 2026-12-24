"""Les cinq engins du chantier -> modeles/engins.glb   (python3 outils/engins.py)
Aucune marque : formes et couleurs inventées. Chaque pièce qui bouge est posée sur son axe ; le jeu la fait tourner."""
from atelier import *

JAUNE, ORANGE, ROUGE, BLEU, VERT = hexa('#f8b013'), hexa('#f2762a'), hexa('#dd3b30'), hexa('#2673c9'), hexa('#3d9e52')
NOIR, FONCE, GRIS, CLAIR, BLANC = hexa('#24272c'), hexa('#3a4048'), hexa('#8b939b'), hexa('#c4cad0'), hexa('#f5f1e6')
VITRE, ACIERC, USE = hexa('#1d4560'), hexa('#b9c0c6'), hexa('#8d8478')
PHARE, FEU, GYRO = hexa('#fff3c2'), hexa('#ff3b22'), hexa('#ff9a1a')


def phare(p, c, r=.13, sens=1, coul=PHARE):
    p.cyl(c, (c[0] + .09 * sens, c[1], c[2]), r * 1.25, FONCE, PLASTIQUE, seg=14, b=.02)
    p.cyl((c[0] + .06 * sens, c[1], c[2]), (c[0] + .11 * sens, c[1], c[2]), r, coul, LUEUR, seg=14, b=.02)


def gyro(p, c):
    p.cyl(c, (c[0], c[1], c[2] + .06), .13, FONCE, PLASTIQUE, seg=14)
    p.revol([(.1, 0), (.1, .12), (.07, .18), (0, .2)], GYRO, LUEUR, 14, Matrix.Translation(Vector((c[0], c[1], c[2] + .05))))


VERINS = []


def verin(_, nom, L, r=.09):
    """Un vérin en deux pièces : le corps, et la tige d'acier qui coulisse dedans (vers +X)."""
    m = Modele(nom, ao=.3, sol=False); VERINS.append(m)
    c = m.piece(nom + '_corps'); c.cyl((0, 0, 0), (L, 0, 0), r, FONCE, PLASTIQUE, seg=14); c.cyl((L - .1, 0, 0), (L + .02, 0, 0), r * 1.18, GRIS, ACIER, seg=14)
    c.cyl((0, -r * 1.3, 0), (0, r * 1.3, 0), r * 1.2, FONCE, PLASTIQUE, seg=12)
    t = m.piece(nom + '_tige'); t.cyl((-L, 0, 0), (0, 0, 0), r * .55, CLAIR, CHROME, seg=12); t.cyl((0, -r * 1.2, 0), (0, r * 1.2, 0), r * 1.1, FONCE, PLASTIQUE, seg=12)


# ------------------------------------------------------------------ la pelleteuse
def pelleteuse():
    m = Modele('pelleteuse', sale=1.0)
    ch = m.piece('chassis')
    R, A = .47, 1.42
    corps, ch = ch, m.piece('chenille_g', pos=(0, 1.2, 0)); m.piece('chenille_d', pos=(0, -1.2, 0)).comme = ch
    for y in (0,):
        tour = []
        for k in range(13): a = -math.pi / 2 + math.pi * k / 12; tour.append((A + R * math.cos(a), R + R * math.sin(a)))
        for k in range(13): a = math.pi / 2 + math.pi * k / 12; tour.append((-A + R * math.cos(a), R + R * math.sin(a)))
        ch.profil(tour, y - .3, y + .3, NOIR, CAOUTCHOUC, b=.05, seg=2)
        per = 4 * A + TAU * R; n = 34
        for k in range(n):                               # les patins de la chenille
            d = per * k / n
            if d < 2 * A: x, z, an = -A + d, 0, 0
            elif d < 2 * A + math.pi * R: a = (d - 2 * A) / R; x, z, an = A + R * math.sin(a), R - R * math.cos(a), a
            elif d < 4 * A + math.pi * R: x, z, an = A - (d - 2 * A - math.pi * R), 2 * R, math.pi
            else: a = (d - 4 * A - math.pi * R) / R; x, z, an = -A - R * math.sin(a), R + R * math.cos(a), math.pi + a
            ch.boite((x, y, z), (.15, .68, .09), hexa('#31353b'), CAOUTCHOUC, b=0, r=rot('Y', -math.degrees(an)))
        ch.profil([(-A, .16), (A, .16), (A, .72), (-A, .72)], y - .33, y + .33, FONCE, PLASTIQUE, rond=.12, b=.03)
        for k in range(5):
            x = -A + 2 * A * k / 4; r = .33 if k in (0, 4) else .2; z = R if k in (0, 4) else .3
            ch.cyl((x, y - .36 , z), (x, y + .36, z), r, GRIS if k in (0, 4) else hexa('#6c747c'), ACIER, seg=18, b=.04)
            ch.cyl((x, y - .39, z), (x, y + .39, z), r * .38, JAUNE, PEINTURE, seg=12, b=.02)
    ch = corps
    ch.boite((0, 0, .55), (1.9, 1.9, .42), FONCE, PLASTIQUE, b=.08)
    ch.cyl((0, 0, .7), (0, 0, .98), .78, GRIS, ACIER, seg=28)

    t = m.piece('tourelle', pos=(0, 0, .98))
    t.profil([(-1.75, .0), (1.25, .0), (1.35, .12), (1.35, .26), (-1.75, .26)], -1.22, 1.22, FONCE, PLASTIQUE, rond=.05, b=.05)
    # le contrepoids, tout rond, à l'arrière
    dos = coins_ronds([(-2.15, -1.2), (-1.15, -1.3), (-1.15, 1.3), (-2.15, 1.2)], [.75, .03, .03, .75], 7)
    t.profil(dos, .08, 1.12, JAUNE, PEINTURE, b=.1, seg=3, plan='XY')
    t.profil(coins_ronds([(-2.17, -1.21), (-1.3, -1.3), (-1.3, 1.3), (-2.17, 1.21)], [.75, .03, .03, .75], 7), .5, .62, NOIR, PLASTIQUE, b=.02, seg=1, plan='XY')
    # le capot du moteur et ses grilles
    t.boite((-.55, -.35, .72), (1.35, 1.75, .95), JAUNE, b=.12, seg=3)
    for k in range(5): t.boite((-.55 + (k - 2) * .2, -1.235, .75), (.09, .04, .55), NOIR, MAT, b=.015, seg=1)
    t.boite((-.55, -.4, 1.21), (.8, 1.1, .06), FONCE, PLASTIQUE, b=.03)
    t.tube([(-.9, -.75, 1.15), (-.9, -.75, 1.62), (-.95, -.75, 1.74), (-1.08, -.75, 1.8)], .075, GRIS, ACIER, seg=10)
    # la cabine, à gauche : armature, vitres, toit
    cab = [(-.62, .26), (.98, .26), (1.12, .75), (.8, 2.02), (-.55, 2.02), (-.66, 1.3)]
    t.profil(cab, .26, 1.16, JAUNE, PEINTURE, rond=[.05, .12, .12, .2, .18, .05], b=.07, seg=3)
    for s, y in ((-1, .245), (1, 1.175)):
        t.profil([(-.42, .98), (.99, .98), (.74, 1.84), (-.42, 1.84)], y - .02, y + .02, VITRE, VERRE, rond=.1, b=.015, seg=1)
        t.boite((.2, y, 1.4), (.05, .05, .95), JAUNE, b=.01, seg=1)
    pb = math.degrees(math.atan2(.32, 1.27))
    t.boite((.975, .71, 1.4), (.05, .74, .95), VITRE, VERRE, b=.02, r=rot('Y', -pb))
    t.boite((1.075, .71, .62), (.05, .6, .3), VITRE, VERRE, b=.02, r=rot('Y', 16))
    t.boite((.15, .71, 2.06), (1.45, .98, .1), BLANC, PEINTURE, b=.05, seg=3)
    gyro(t, (-.3, .71, 2.1))
    phare(t, (.82, .45, 1.98), .08); phare(t, (.82, .97, 1.98), .08)
    t.boite((.1, 1.2, .82), (.3, .04, .05), NOIR, PLASTIQUE, b=.02)
    # la rambarde et le marchepied
    t.tube([(-1.1, -1.15, 1.18), (-1.1, -1.15, 1.45), (0, -1.15, 1.45), (.05, -1.15, 1.18)], .028, hexa('#e9ecee'), PEINTURE, seg=7)
    t.boite((.55, -.78, .5), (.85, .75, .5), JAUNE, b=.09, seg=3)
    phare(t, (.95, -.8, .5), .1)
    for y in (-.36, .06): t.profil([(.55, .2), (1.32, .2), (1.32, .5), (1.12, .78), (.92, .78)], y - .05, y + .05, FONCE, PLASTIQUE, rond=.07, b=.02)

    # la flèche (axe en 1.1, .5), longue de 3.5 et un peu coudée
    f = m.piece('fleche', t, (1.1, -.15, .55))
    dessus = [(0, .2), (.9, .55), (1.75, .66), (2.6, .5), (3.52, .16)]
    dessous = [(3.52, -.15), (2.5, .1), (1.7, .16), (.9, .02), (0, -.2)]
    f.profil(dessus + dessous, -.2, .2, JAUNE, PEINTURE, rond=.12, b=.05, seg=2)
    f.cyl((0, -.27, 0), (0, .27, 0), .2, FONCE, PLASTIQUE, seg=16); f.cyl((3.5, -.29, 0), (3.5, .29, 0), .16, FONCE, PLASTIQUE, seg=16)
    f.boite((1.75, 0, .76), (.3, .16, .2), FONCE, PLASTIQUE, b=.04); f.boite((1.5, 0, .02), (.26, .5, .2), FONCE, PLASTIQUE, b=.05)
    for y in (-.1, .1): f.tube([(.3, y, .34), (.9, y, .6), (1.75, y, .71), (2.5, y, .57), (3.2, y, .33)], .03, NOIR, CAOUTCHOUC, seg=6)
    for s in (-1, 1): f.boite((1.2, s * .205, .32), (.62, .02, .17), NOIR, PLASTIQUE, b=.0, r=rot('Y', -9))
    # le balancier (axe au bout de la flèche), long de 2.1, dessiné vers +X
    b = m.piece('balancier', f, (3.5, 0, 0))
    b.profil([(-.55, .12), (-.5, .32), (-.1, .36), (.5, .26), (2.12, .13), (2.18, 0), (2.12, -.12), (.3, -.2), (0, -.17), (-.3, .0)], -.16, .16, JAUNE, PEINTURE, rond=.07, b=.045, seg=2)
    b.cyl((2.1, -.24, 0), (2.1, .24, 0), .12, FONCE, PLASTIQUE, seg=14); b.boite((.35, 0, .33), (.24, .16, .16), FONCE, PLASTIQUE, b=.03)
    b.cyl((-.42, -.2, .2), (-.42, .2, .2), .09, FONCE, PLASTIQUE, seg=12); b.cyl((1.72, -.21, .06), (1.72, .21, .06), .08, FONCE, PLASTIQUE, seg=12)
    # le godet : axe en haut, ouverture tournée vers le conducteur (-X) quand il pend
    g = m.piece('godet', b, (2.1, 0, 0))
    ext = [(.13, .08), (.42, -.18), (.52, -.55), (.4, -.9), (.05, -1.1), (-.42, -1.06), (-.44, -1.0), (.02, -1.02), (.32, -.84), (.43, -.55), (.35, -.24), (.05, -.02)]
    g.profil(ext, -.55, .55, FONCE, ACIER, b=.02, seg=1)
    flanc = coins_ronds([(.1, .04), (.42, -.18), (.52, -.55), (.4, -.9), (.05, -1.1), (-.42, -1.06), (-.2, -.35)], .04)
    for s in (-1, 1): g.profil(flanc, s * .55 - .03, s * .55 + .03, JAUNE, PEINTURE, b=.018, seg=1)
    for k in range(5): g.profil([(-.36, -1.12), (-.68, -1.09), (-.7, -1.06), (-.36, -.99)], (k - 2) * .24 - .055, (k - 2) * .24 + .055, CLAIR, ACIER, b=.015, seg=1)
    for y in (-.2, .2): g.profil([(-.12, -.1), (.0, .14), (.16, .14), (.34, -.1)], y - .035, y + .035, FONCE, PLASTIQUE, rond=.04, b=.015)
    verin(m, 'verin1', 1.35, .11); verin(m, 'verin2', 1.25, .1); verin(m, 'verin3', .95, .085)
    return m


MODELES_ROUES = {}          # les roues du premier camion servent aussi au second


# ------------------------------------------------------------------ le bas commun aux deux camions
def bas_camion(m, coul, xr):
    c = m.piece('caisse')
    for s in (-1, 1): c.profil([(-3.3, .78), (3.2, .78), (3.2, 1.0), (-3.3, 1.0)], s * .5 - .1, s * .5 + .1, FONCE, PLASTIQUE, b=.02, seg=1)
    for x in xr: c.cyl((x, -.95, .56), (x, .95, .56), .12, FONCE, PLASTIQUE, seg=10); c.boite((x, 0, .6), (.4, .45, .4), FONCE, PLASTIQUE, b=.1)
    c.boite((.55, .95, .72), (1.0, .45, .5), CLAIR, ACIER, b=.12, seg=3); c.boite((.55, -.95, .72), (.9, .4, .5), FONCE, PLASTIQUE, b=.08)
    c.boite((-3.32, 0, .75), (.12, 2.2, .22), FONCE, PLASTIQUE, b=.04)
    for s in (-1, 1):
        c.boite((-3.38, s * .85, .77), (.05, .3, .13), FEU, LUEUR, b=.02)
        c.boite((-3.37, s * .4, .77), (.03, .5, .16), BLANC, PEINTURE, b=.0)
    for i, x in enumerate(xr):
        r = m.piece('essieu%d' % i, pos=(x, 0, .56))
        if MODELES_ROUES: r.comme = MODELES_ROUES[0]; continue
        MODELES_ROUES[0] = r
        for s in (-1, 1):
            r.roue((0, s * 1.0, 0), .56, .46, ext=s, gorge=.05, jante='#f1eee6')
    return c


def cabine(c, coul, x0, x1, h=2.75):
    """Une cabine avancée, bien ronde : pare-brise penché, calandre, phares, rétroviseurs."""
    L = x1 - x0
    xr = 2.45; arc = [(xr + .72 * math.cos(math.pi * k / 10), .56 + .72 * math.sin(math.pi * k / 10)) for k in range(9, 0, -1)]
    haut = coins_ronds([(x0, .72), (x1, .72), (x1 + .04, 1.45), (x1 - .22, h), (x0, h)], [.05, .1, .08, .3, .16])
    c.profil(haut[:5] + arc + haut[5:], -1.16, 1.16, coul, PEINTURE, b=.1, seg=2)
    pen = math.degrees(math.atan2(.26, h - 1.45))
    c.boite((x1 - .055, 0, 1.98), (.06, 1.98, .92), VITRE, VERRE, b=.028, r=rot('Y', -pen))
    for s in (-1, 1):
        c.profil([(x0 + .28, 1.5), (x1 - .16, 1.5), (x1 - .36, 2.4), (x0 + .28, 2.4)], s * 1.155 - .02, s * 1.155 + .02, VITRE, VERRE, rond=.12, b=.015, seg=1)
        c.boite((x0 + .5, s * 1.17, 1.3), (.24, .05, .06), NOIR, PLASTIQUE, b=.02)
        c.tube([(x1 - .12, s * 1.1, 2.3), (x1 + .16, s * 1.36, 2.32), (x1 + .16, s * 1.36, 1.75)], .025, NOIR, PLASTIQUE, seg=6)
        c.boite((x1 + .15, s * 1.37, 1.98), (.1, .24, .46), NOIR, PLASTIQUE, b=.04)
        phare(c, (x1 - .03, s * .8, 1.02), .14)
        # le garde-boue autour de la roue avant
        a = [(.76 * math.cos(math.pi * k / 10), .76 * math.sin(math.pi * k / 10)) for k in range(11)]; q = [(p[0] * .84, p[1] * .84) for p in a[::-1]]
        c.profil([(x + x0 + L * .5, z + .56) for x, z in a + q], s * 1.0 - .24, s * 1.0 + .24, FONCE, PLASTIQUE, b=.03, seg=1)
    c.boite((x1 + .03, 0, 1.02), (.06, 1.1, .34), NOIR, PLASTIQUE, b=.025)
    for k in range(3): c.boite((x1 + .065, 0, .92 + k * .1), (.03, 1.0, .035), CLAIR, CHROME, b=.01, seg=1)
    c.boite((x1 + .05, 0, .66), (.24, 2.3, .26), FONCE, PLASTIQUE, b=.08, seg=3)
    for y in (-.6, 0, .6): c.boite((x1 - .2, y, h + .01), (.12, .22, .07), GYRO, LUEUR, b=.03)
    for s in (-1, 1): c.tube([(x1 + .0, s * .1, 1.6), (x1 - .02, s * .62, 1.66)], .014, NOIR, MAT, seg=5)


def camion():
    m = Modele('camion', sale=1.1)
    c = bas_camion(m, BLEU, (2.45, -1.15, -2.45)); cabine(c, BLEU, 1.75, 3.25)
    c.tube([(1.55, -.95, .9), (1.55, -.95, 2.7), (1.5, -.95, 2.95), (1.36, -.95, 3.05)], .08, CLAIR, CHROME, seg=10)
    # la benne : axe tout à l'arrière. Vue de côté puis étirée ; les ridelles ont des nervures
    b = m.piece('benne', pos=(-3.0, 0, 1.08))
    b.profil([(-.2, .0), (4.35, .0), (4.45, .16), (-.2, .16)], -1.12, 1.12, ORANGE, PEINTURE, b=.03)
    for s in (-1, 1):
        b.profil([(-.15, .1), (4.4, .1), (4.5, 1.3), (-.15, 1.18)], s * 1.12 - .06, s * 1.12 + .06, ORANGE, PEINTURE, rond=.05, b=.04)
        for k in range(6): b.boite((.25 + k * .78, s * 1.21, .62), (.13, .1, 1.0), ORANGE, PEINTURE, b=.035)
        b.boite((2.1, s * 1.2, 1.24), (4.6, .16, .13), ORANGE, PEINTURE, b=.045, r=rot('Y', -1.5))
    b.boite((4.42, 0, .75), (.14, 2.3, 1.25), ORANGE, PEINTURE, b=.05)
    b.profil([(4.35, 1.25), (5.75, 1.62), (5.75, 1.73), (4.35, 1.4)], -1.18, 1.18, ORANGE, PEINTURE, b=.04)      # la casquette au-dessus de la cabine
    for s in (-1, 1): b.boite((1.9, s * .5, -.07), (4.0, .16, .14), FONCE, PLASTIQUE, b=.03)
    h = m.piece('hayon', b, (-.2, 0, 1.18))
    h.boite((-.05, 0, -.55), (.12, 2.26, 1.12), ORANGE, PEINTURE, b=.045)
    for y in (-.8, 0, .8): h.boite((-.13, y, -.55), (.08, .14, .95), ORANGE, PEINTURE, b=.03)
    h.boite((-.14, 0, -.98), (.05, 2.0, .16), BLANC, PEINTURE, b=.02)
    for k in range(5): h.boite((-.17, -.8 + k * .4, -.98), (.02, .2, .16), FEU, PEINTURE, b=.0)
    h.cyl((0, -1.2, 0), (0, 1.2, 0), .07, FONCE, PLASTIQUE, seg=10)
    verin(m, 'verin4', 1.3, .12)
    return m


def betonniere():
    m = Modele('betonniere', sale=1.1)
    c = bas_camion(m, VERT, (2.45, -1.15, -2.45)); cabine(c, VERT, 1.75, 3.25)
    # les deux supports de la toupie
    c.profil([(1.05, .95), (1.55, .95), (1.45, 1.85), (1.15, 1.85)], -.8, .8, FONCE, PLASTIQUE, b=.05)
    c.profil([(-3.0, .95), (-2.2, .95), (-2.45, 2.0), (-2.75, 2.0)], -.85, .85, FONCE, PLASTIQUE, b=.05)
    for s in (-1, 1): c.cyl((-2.3, s * .52, 2.0), (-2.72, s * .52, 2.12), .16, GRIS, ACIER, seg=14)
    # l'entonnoir et l'échelle
    c.revol([(.3, 0), (.62, .55), (.66, .55), (.36, -.05)], VERT, PEINTURE, 18, Matrix.Translation(Vector((-3.05, 0, 2.62))))
    for s in (-1, 1): c.tube([(-3.05, s * .5, 2.95), (-2.75, s * .72, 1.9)], .04, FONCE, PLASTIQUE, seg=6)
    for s in (-.2, .2): c.tube([(-3.38, .85 + s, .95), (-3.38, .85 + s, 2.9)], .025, BLANC, PEINTURE, seg=6)
    for k in range(6): c.tube([(-3.38, .65, 1.1 + k * .32), (-3.38, 1.05, 1.1 + k * .32)], .02, BLANC, PEINTURE, seg=6)
    # la toupie : un gros œuf penché, avec des bandes en spirale pour voir qu'elle tourne. Son axe local est +X, vers l'arrière-haut
    t = m.piece('toupie', pos=(1.2, 0, 1.62))
    prof = [(0, 0), (.45, .0), (.78, .08), (1.12, .62), (1.24, 1.1), (1.25, 1.75), (1.12, 2.35), (.85, 3.05), (.58, 3.65), (.5, 3.75), (.5, 4.05), (.42, 4.05), (.4, 3.7), (0, 3.6)]
    fin = []
    for a, d in zip(prof, prof[1:]):
        n = max(1, int(math.dist(a, d) / .2))
        for k in range(n): fin.append((a[0] + (d[0] - a[0]) * k / n, a[1] + (d[1] - a[1]) * k / n))
    fin.append(prof[-1])
    raye = lambda k, z: GRIS if z > 3.66 else ORANGE if k % 20 < 7 else BLANC
    t.revol(fin, None, PEINTURE, 40, rot('Y', -90), vrille=.2, secteur=raye)
    t.cyl((-4.02, 0, 0), (-4.07, 0, 0), .4, NOIR, MAT, seg=20, b=0)
    # la goulotte : axe sous l'entonnoir, un toboggan en U qui descend vers l'arrière
    g = m.piece('goulotte', pos=(-3.1, 0, 2.3))
    for k, (x0, x1, r) in enumerate(((0, 1.25, .33), (1.15, 2.3, .28))):
        bm = bmesh.new(); an = []
        for x in (x0, x1):
            e, i = [], []
            for q in range(9):
                a = math.pi + math.pi * q / 8
                e.append(bm.verts.new((-x, r * math.cos(a), r * math.sin(a) - x * .55))); i.append(bm.verts.new((-x, (r - .045) * math.cos(a), (r - .045) * math.sin(a) - x * .55)))
            an.append(e + i[::-1])
        n = len(an[0])
        for q in range(n): bm.faces.new((an[0][q], an[0][(q + 1) % n], an[1][(q + 1) % n], an[1][q]))
        for q in range(8):
            bm.faces.new((an[0][q], an[0][n - 1 - q], an[0][n - 2 - q], an[0][q + 1])); bm.faces.new((an[1][q], an[1][q + 1], an[1][n - 2 - q], an[1][n - 1 - q]))
        bmesh.ops.recalc_face_normals(bm, faces=bm.faces); bm.normal_update()
        g.ajoute(bm, CLAIR if k else VERT, ACIER if k else PEINTURE)
    g.cyl((0, 0, -.45), (0, 0, -.2), .16, FONCE, PLASTIQUE, seg=12)
    return m


def rouleau():
    m = Modele('rouleau', sale=.9)
    a = m.piece('arriere')
    a.profil([(-1.95, .62), (.2, .62), (.2, 1.0), (-.35, 1.2), (-.6, 1.62), (-1.75, 1.62), (-1.98, 1.4)], -.78, .78, ORANGE, PEINTURE, rond=[.12, .05, .08, .1, .15, .25, .15], b=.1, seg=3)
    for k in range(5): a.boite((-1.2, (k - 2) * .24, 1.635), (.8, .1, .03), NOIR, MAT, b=.01, seg=1)
    for s in (-1, 1):
        for k in range(4): a.boite((-1.6 + k * .2, s * .79, 1.2), (.09, .03, .4), NOIR, MAT, b=.01, seg=1)
        phare(a, (-1.95, s * .5, 1.12), .09, -1, FEU)
        # l'arceau qui porte le toit
        a.tube([(-.35, s * .72, .95), (-.35, s * .72, 2.55), (-.28, s * .72, 2.66)], .05, FONCE, PLASTIQUE, seg=8)
        a.tube([(-1.35, s * .66, 1.55), (-1.35, s * .72, 2.6)], .05, FONCE, PLASTIQUE, seg=8)
    a.boite((-.8, 0, 2.7), (1.75, 1.8, .13), ORANGE, PEINTURE, b=.06, seg=3); gyro(a, (-1.2, 0, 2.74))
    a.boite((-.95, 0, 1.75), (.55, .6, .18), NOIR, MAT, b=.07, seg=3); a.boite((-1.2, 0, 2.05), (.14, .56, .55), NOIR, MAT, b=.06, seg=3)     # le siège
    a.boite((-.2, 0, 1.22), (.3, .5, .5), FONCE, PLASTIQUE, b=.07)
    a.tube([(-.25, 0, 1.4), (-.42, 0, 1.72)], .035, NOIR, PLASTIQUE, seg=8)
    a.revol([(.19 + .03 * math.cos(TAU * k / 8), .03 * math.sin(TAU * k / 8)) for k in range(9)], NOIR, PLASTIQUE, 18, Matrix.Translation(Vector((-.43, 0, 1.74))) @ rot('Y', -28))
    a.boite((.28, 0, .78), (.4, .4, .3), FONCE, PLASTIQUE, b=.06)
    r = m.piece('roues', pos=(-1.2, 0, .68))
    r.comme, r.echelle = MODELES_ROUES[0], .68 / .56
    f = m.piece('avant', pos=(.35, 0, .78))
    f.boite((.18, 0, 0), (.3, .6, .4), FONCE, PLASTIQUE, b=.08)
    cadre = [(.28, -1.2), (2.28, -1.2), (2.28, 1.2), (.28, 1.2)]
    f.boite((.32, 0, .04), (.22, 2.36, .34), ORANGE, PEINTURE, b=.07); f.boite((2.28, 0, .04), (.2, 2.36, .3), ORANGE, PEINTURE, b=.07)
    for s in (-1, 1):
        f.boite((1.3, s * 1.14, .04), (2.1, .14, .3), ORANGE, PEINTURE, b=.05); f.cyl((1.3, s * 1.2, -.02), (1.3, s * 1.25, -.02), .19, FONCE, PLASTIQUE, seg=14); phare(f, (2.36, s * .85, .05), .09)
    f.boite((2.39, 0, .05), (.02, .9, .16), NOIR, PLASTIQUE, b=0)
    b = m.piece('bille', f, (1.3, 0, 0))
    b.revol([(0, -1.02), (.5, -1.02), (.52, -.94), (.7, -.94), (.72, -1.04), (.76, -1.04), (.78, -1.0), (.78, 1.0), (.76, 1.04), (.72, 1.04), (.7, .94), (.52, .94), (.5, 1.02), (0, 1.02)], lambda c, n: CLAIR if abs(c.z) > .97 or math.hypot(c.x, c.y) > .7 else FONCE, ACIER, 44, rot('X', 90))
    for s in (-1, 1):
        for k in range(5):
            q = TAU * k / 5
            b.boite((.6 * math.cos(q), s * .95, .6 * math.sin(q)), (.12, .06, .12), ORANGE, PEINTURE, b=.03, r=rot('Y', -math.degrees(q)))
    return m


# ------------------------------------------------------------------ la grue à tour
def grue():
    """Hauteur sous flèche : 12,6 m. La flèche va vers +X (24 m), la contre-flèche vers -X (8 m)."""
    m = Modele('grue', ao=.9, force=.45)
    b = m.piece('pied'); H, e, E = 12.0, .62, .13
    b.boite((0, 0, .22), (4.2, 4.2, .44), hexa('#c9c5bb'), BETON, b=.06)
    for sx in (-1, 1):
        for sy in (-1, 1):
            b.boite((sx * 1.35, sy * 1.35, .72), (1.05, 1.05, .6), hexa('#b8b3a8'), BETON, b=.07); b.barre((sx * 1.6, sy * 1.6, .55), (sx * e, sy * e, 2.6), .11, ROUGE)
            b.barre((sx * e, sy * e, .4), (sx * e, sy * e, H), E, ROUGE, b=.02)
    n = 9; h = (H - .5) / n
    for k in range(n + 1):
        z = .5 + k * h
        for s in (-1, 1): b.barre((-e, s * e, z), (e, s * e, z), .07, ROUGE); b.barre((s * e, -e, z), (s * e, e, z), .07, ROUGE)
        if k < n:
            q = 1 if k % 2 else -1
            for s in (-1, 1): b.barre((-e * q, s * e, z), (e * q, s * e, z + h), .06, ROUGE); b.barre((s * e, -e * q, z), (s * e, e * q, z + h), .06, ROUGE)
    for s in (-.14, .14): b.barre((-.35, s, .5), (-.35, s, H), .035, CLAIR)
    for k in range(38): b.barre((-.35, -.14, .7 + k * .3), (-.35, .14, .7 + k * .3), .028, CLAIR)
    b.cyl((0, 0, H), (0, 0, H + .35), .85, FONCE, PLASTIQUE, seg=24)

    f = m.piece('fleche', pos=(0, 0, H + .35)); R = ROUGE
    f.boite((0, 0, .25), (1.7, 1.7, .5), R, PEINTURE, b=.07)
    # la cabine du grutier, vitrée, suspendue du côté de la flèche
    f.profil([(.55, -1.1), (1.75, -1.1), (2.0, -.5), (1.9, .5), (.55, .5)], -1.75, -.75, BLANC, PEINTURE, rond=[.05, .15, .1, .15, .05], b=.07, seg=3)
    f.boite((1.98, -1.25, .0), (.05, .8, .8), VITRE, VERRE, b=.02, r=rot('Y', 5)); f.boite((1.9, -1.25, -.78), (.05, .75, .45), VITRE, VERRE, b=.02, r=rot('Y', 22))
    for y in (-1.76, -.74): f.boite((1.2, y, -.1), (1.0, .04, .8), VITRE, VERRE, b=.02)
    # le treillis triangulaire de la flèche
    L, zb, zh, w = 24.0, .15, 1.25, .5; nb = 16; pas = (L - .9) / nb
    for s in (-1, 1): f.barre((.8, s * w, zb), (L, s * w, zb), .11, R, b=.02)
    f.barre((.0, 0, zh), (L - .6, 0, zh), .12, R, b=.02)
    for k in range(nb):
        x = .9 + k * pas
        f.barre((x, -w, zb), (x, w, zb), .06, R)
        for s in (-1, 1): f.barre((x, s * w, zb), (x + pas / 2, 0, zh), .06, R); f.barre((x + pas / 2, 0, zh), (x + pas, s * w, zb), .06, R)
    f.boite((L, 0, zb + .1), (.16, 1.2, .3), hexa('#f5f1e6'), PEINTURE, b=.03)
    # la contre-flèche, son plancher et sa rambarde
    for s in (-1, 1):
        f.barre((-.8, s * w, zb), (-8, s * w, zb), .13, R, b=.02); f.barre((-.9, s * w, zb + .95), (-6, s * w, zb + .95), .04, BLANC)
        for k in range(6): f.barre((-1 - k, s * w, zb), (-1 - k, s * w, zb + .95), .04, BLANC)
    f.boite((-3.4, 0, zb), (5.2, .9, .05), GRIS, ACIER, b=0)
    f.boite((-4.4, 0, .62), (1.5, .8, .8), FONCE, PLASTIQUE, b=.1); f.cyl((-3.2, -.36, .6), (-3.2, .36, .6), .3, GRIS, ACIER, seg=18)
    # la tête et ses haubans
    for s in (-1, 1): f.barre((-.55, s * .5, .4), (0, 0, 3.6), .11, R); f.barre((.55, s * .5, .4), (0, 0, 3.6), .11, R)
    f.barre((-.33, 0, 1.6), (.33, 0, 1.6), .06, R); f.boite((0, 0, 3.65), (.3, .3, .25), FONCE, PLASTIQUE, b=.05)
    for s in (-.05, .05): f.barre((0, s, 3.65), (15.5, s, zh), .035, CLAIR, ACIER); f.barre((0, s, 3.65), (7.5, s, zh), .035, CLAIR, ACIER); f.barre((0, s, 3.65), (-7.4, s * 8, zb + .1), .04, CLAIR, ACIER)
    f.boite((0, 0, 3.85), (.12, .12, .16), FEU, LUEUR, b=.03)
    c = m.piece('chariot', f, (10, 0, .0))
    c.boite((0, 0, 0), (1.1, 1.25, .12), hexa('#f8b013'), PEINTURE, b=.04); c.boite((0, 0, -.16), (.5, .5, .24), FONCE, PLASTIQUE, b=.05)
    for sx in (-.4, .4):
        for sy in (-1, 1): c.cyl((sx, sy * .5, .12), (sx, sy * .66, .12), .13, FONCE, PLASTIQUE, seg=12)
    k = (mk := Modele('crochet', ao=.4, sol=False)).racine          # le moufle et son crochet ; l'origine est le point où l'on accroche
    for s in (-1, 1): k.profil([(-.26, .55), (.26, .55), (.32, 1.0), (.2, 1.25), (-.2, 1.25), (-.32, 1.0)], s * .2 - .035, s * .2 + .035, JAUNE, PEINTURE, rond=.06, b=.02)
    k.cyl((0, -.16, .95), (0, .16, .95), .24, FONCE, PLASTIQUE, seg=18); k.cyl((0, 0, .3), (0, 0, .6), .1, FONCE, PLASTIQUE, seg=12)
    k.tube([(0, 0, .35)] + [(.2 * math.sin(a) - .0, 0, .05 - .2 * math.cos(a) * -1) for a in [math.radians(d) for d in range(0, 251, 25)]], [.075] * 8 + [.07, .06, .05, .03], FONCE, ACIER, seg=9)
    # un lest de contrepoids : un gros bloc de béton de 1 tonne
    q = Modele('lest', ao=.6, sol=False)
    q.racine.boite((0, 0, 0), (.62, 1.5, 1.35), hexa('#cfcabe'), BETON, b=.07, seg=3)
    for s in (-1, 1): q.racine.tube([(-.12, s * .4, .64), (-.12, s * .4, .8), (.12, s * .4, .8), (.12, s * .4, .64)], .03, FONCE, ACIER, seg=6)
    q.racine.texte('1 t', (0, -.76, -.2), .55, .015, hexa('#d8362f'))
    return [m, mk, q]


if __name__ == '__main__':
    L = [pelleteuse(), camion(), betonniere(), rouleau()] + grue(); exporte('engins', L + VERINS)
