"""Les adversaires : cinq Ombres (des émotions tristes ou grognonnes) et six chefs, un personnage par lieu.
Rien d'effrayant : ils boudent, reniflent, ronchonnent, et on a envie de les consoler. Au repos la bouche tombe ; de joie, elle s'ouvre en sourire."""
from creatures import *

# ---------- les outils propres aux Ombres ----------
def suivre(pts, noms, fin=1.):                 # les poids le long d'une volute : chaque os prend sa part de la courbe
    P = np.array(pts, float); T = np.linspace(0, len(P) - 1, 40); C = np.stack([np.interp(T, np.arange(len(P)), P[:, i]) for i in range(3)], 1); T = T / T[-1] * (len(noms) - 1) * fin
    def f(p):
        t = np.concatenate([T[np.argmin(((q[:, None] - C[None]) ** 2).sum(-1), 1)] for q in np.array_split(p, max(1, len(p) // 20000))]); return [(n, np.clip(1 - np.abs(t - i), 0, 1)) for i, n in enumerate(noms)]
    return f
def spire(o, R, tours, u, v, d0=0., r1=.18, n=9, w=None, av=0.):        # une spirale qui se referme, dans le plan (u, v)
    o, u, v = V(*o), U_(u), U_(v); w = np.cross(u, v); return [o + (u * np.cos(a) + v * np.sin(a)) * R * (1 - (1 - r1) * i / (n - 1)) + w * av * i / (n - 1) for i, a in enumerate(d0 + np.linspace(0, tours * 2 * np.pi, n))]
def robe(ys, rs, plis=0, amp=.0, z=.85, bas=.0, feston=0., tour=0., c=(0, 0), pente=.75):
    """un drapé qui tombe : rayons rs aux hauteurs ys (croissantes) ; plis : leur nombre, creusés vers le bas ; feston : le bord bas ondule"""
    ys, rs = np.array(ys, float), np.array(rs, float); Y = np.linspace(ys[0], ys[-1], 60); q = np.interp(Y, ys, rs); g = np.ones(9) / 9; q = np.convolve(np.pad(q, 4, 'edge'), g, 'valid')
    def f(p):
        x, y, w = p[..., 0] - c[0], p[..., 1], (p[..., 2] - c[1]) / z; a = np.arctan2(x, w) + tour; h = np.clip((y - ys[0]) / (ys[-1] - ys[0]), 0, 1); r = np.interp(y, Y, q) * (1 + amp * np.cos(a * plis) * (1 - h) ** 1.3)
        d = (np.hypot(x, w) - r) * pente; b = ys[0] + feston * (1 + np.cos(a * plis)) * .5; e = np.maximum(b - y, y - ys[-1]); return -smin(-d, -e, .035)
    return f
def coque(f, e, ep): return lambda p: np.abs(f(p) - e) - ep         # une étoffe posée à la distance e du champ f
def tenir(f, *g, k=.012):                      # f limité par d'autres champs
    def h(p):
        d = f(p)
        for x in g: d = -smin(-d, -x(p), k)
        return d
    return h
def plan(o, n): o, n = V(*o), U_(n); return lambda p: (p - o) @ n        # négatif derrière le plan
def fondre(fs, k):
    def f(p):
        d = fs[0](p)
        for g in fs[1:]: d = smin(d, g(p), k)
        return d
    return f
def extrude(f2, o, n, haut, ep, r=.004):       # un tracé plat devenu objet
    o, n = V(*o), U_(n); h = V(*haut); h = U_(h - (h @ n) * n); w = np.cross(h, n)
    def f(p): q = p - o; return -smin(-f2(q @ w, q @ h), -(np.abs(q @ n) - ep), r * 2)
    return f
def etoile2(R, n=5, creux=.5, r=.0, tour=0.):
    a = np.pi / 2 + tour + np.arange(2 * n) * np.pi / n; q = R * np.where(np.arange(2 * n) % 2, creux, 1); P = np.stack([q * np.cos(a), q * np.sin(a)], 1)
    def f(x, y):
        d = np.min([seg2(P[i], P[(i + 1) % len(P)], 0)(x, y) for i in range(len(P))], 0); s = np.zeros(np.shape(x), bool)
        for i in range(len(P)):
            (x0, y0), (x1, y1) = P[i], P[(i + 1) % len(P)]; m = (y0 > y) != (y1 > y); s ^= m & (x < (x1 - x0) * (y - y0) / (y1 - y0 if y1 != y0 else 1e-9) + x0)
        return np.where(s, -d, d) - r
    return f
def tache(o, r, fl=.5): o = V(*o); r = V(*np.broadcast_to(r, 3)); return lambda p, n: np.clip((1 - L((p - o) / r)) / fl, 0, 1)      # une couleur soufflée sur la chair
def goutte(o, r, l, dirn=(0, 1, 0)): o = V(*o); return fondre([boule(o, r), cone(o + U_(dirn) * r * .3, o + U_(dirn) * l, r * .8, r * .06)], r * .4)
def detendre(C, n, s, q, parent, pente=-7., haut=.014, sort=.006, ecart=0.):      # l'os d'un sourcil, et où il va quand la créature est consolée
    q = np.array(q, float); o = q.mean(0); C.os('sourcil' + n, o, parent); d = q[-1] - q[0]; r = s * np.radians(pente - np.degrees(np.arctan2(d[1], d[0] * s))); a, b = np.cos(r), np.sin(r); v = q - o
    w = np.stack([a * v[:, 0] - b * v[:, 1], b * v[:, 0] + a * v[:, 1], v[:, 2]], 1) + o + V(0, haut, 0); z = np.array([surface(C.f, (*u[:2], 1.3), (0, 0, -1))[0][2] for u in w]); C.infos.setdefault('sourcils', {})['sourcil' + n] = {'d': [s * ecart, haut, round(float(np.clip((z + sort - w[:, 2]).max(), -.03, .012)), 4)], 'r': round(float(r), 4)}
def sourcils(C, pts, rs, c, os='tete', sort=.006, **k):       # pts : (x, y) du coin intérieur au coin extérieur
    for s, n in S2:
        q = [surface(C.f, (s * x, y, 1.3), (0, 0, -1))[0] + V(0, 0, sort) for x, y in pts]; detendre(C, n, s, q, os, sort=sort, **k); C.facettes.append((tube(q, rs, 9), c, 'sourcil' + n, .006))
def tourner(C, os, de, vers):                  # consolée, l'os tourne de la direction de à la direction vers
    a, b = U_(de), U_(vers); q = np.append(np.cross(a, b), 1 + a @ b); C.infos.setdefault('bras', {})[os] = [round(float(x), 5) for x in q / np.sqrt(q @ q)]
def larme(C, i, o, parent='tete', reste=None):
    C.os(f'larme{i}', o, parent)
    if reste: C.infos.setdefault('larmes', {})[f'larme{i}'] = list(reste)
    return f'larme{i}'
def volute(C, pts, rs, c, os, k=.03, n=16): C.chair.append(F(tube(pts, rs, n), c, os, k))
def joues(C, x, y, r, c='#ff8fc0', z=.2, f=.75):
    for s in (-1, 1): g = tache((s * x, y, z), (r, r * .72, .3), .8); C.peint.append((lambda p, n, g=g: g(p, n) * f, c))
def cernes(C, c, f=.75, k=1.75):               # le halo doux autour des yeux, comme si le regard éclairait la chair
    Y = C._yeux
    for s in (-1, 1): g = tache((s * Y['x'], Y['y'], .3), (Y['rx'] * k, Y['ry'] * k, .5), .55); C.peint.append((lambda p, n, g=g: g(p, n) * f, c))
def leger(f, pas=None):                        # des mailles plus larges pour les accessoires (f fois) ; pas : celle de la peau
    def d(g):
        def h():
            C = g(); C.pas = pas or C.pas
            for l in (C.facettes, C.lueurs): l[:] = [x if isinstance(x, Facettes) else (x.f, x.c, x.os, .0055 * f) if isinstance(x, F) else (*x[:3], (x[3] if len(x) > 3 else .0055) * f) for x in l]
            return C
        h.__name__, h.__doc__ = g.__name__, g.__doc__; return h
    return d
BRAS = {'av': [-.55, -.15], 'ar': [0, 0], 'pied': .6}

# ==================== LES OMBRES ====================
def neantik():
    """Néantik, le petit vide : un drap trop grand, une étoile en creux à la place du ventre, et son étincelle presque éteinte"""
    C = Creature(1.0); C.pas = .0112; NUIT, VIF, PALE, GIVRE = '#4334a8', '#6d58e6', '#a99bff', '#dcd6ff'; C.infos['couchee'] = BRAS
    C.os('torse', (0, .3, 0)); C.os('cou', (0, .5, .02), 'torse'); C.os('tete', (0, .57, .02), 'cou')
    for s, n in S2: C.os('av' + n, (s * .13, .5, .05), 'torse')
    C.os('queue1', (0, .13, -.16), 'torse'); C.os('queue2', (.03, .08, -.34), 'queue1'); C.os('queue3', (.1, .07, -.52), 'queue2'); C.os('meche1', (-.06, .87, .02), 'tete'); C.os('meche2', (.06, .87, .02), 'tete')
    c = C.chair; tissu = degrade(1, .0, .62, GIVRE, PALE, VIF, NUIT)
    corps = robe((.0, .12, .3, .45, .6), (.27, .225, .19, .165, .13), 9, .15, .86, feston=.05); trou = lambda p: extrude(etoile2(.105, 5, .56, .02), (0, .265, 0), (0, 0, 1), (0, 1, 0), 1.)(p)
    c.append(F(moins(corps, trou, .035), tissu, 'torse', .05))
    c.append(F(ell((0, .72, .02), (.215, .2, .19)), degrade(1, .5, .95, VIF, NUIT, '#372a92'), 'tete', .08))
    # la capuche : un bourrelet de drap autour du visage, et les deux coins qui pendent
    c.append(F(tore((0, .72, .125), .172, .034, (('x', 90),), 1.1), degrade(1, .52, .92, PALE, VIF, '#5140bd'), 'tete', .045)); c.append(F(ell((0, .71, .1), (.155, .16, .12)), '#7f6cf0', 'tete', .02))
    for a, l in ((0, .12), (-.09, .1), (.09, .1)): c.append(lame((a, .575, .13), (a * 3, -1, .25), (0, .2, 1), l, .055, .026, -.1, 0, (VIF, PALE), 'cou', .4, k=.03))
    for s, n in S2:
        P = [(s * .06, .87, .02), (s * .1, 1.0, .02), (s * .2, 1.04, .03), (s * .275, .98, .05), (s * .27, .905, .06)]; volute(C, P, (.032, .02, .015, .013, .012), degrade(1, .86, 1.03, NUIT, VIF, PALE), 'meche1' if s < 0 else 'meche2', .04)
        C.lueurs.append((extrude(etoile2(.036, 5, .55, .009), (s * .268, .872, .065), (0, 0, 1), (s * .25, 1, 0), .011), '#cfe6ff', 'meche1' if s < 0 else 'meche2', .006))
        # les manches trop longues, jointes devant, timides
        c.append(F(tube([(s * .125, .5, .04), (s * .215, .425, .08), (s * .165, .45, .19), (s * .06, .515, .245)], (.048, .05, .05, .04), 10), degrade(2, .05, .24, VIF, PALE, GIVRE), 'av' + n, .02)); c.append(F(ell((s * .19, .405, .135), (.045, .05, .06)), PALE, 'av' + n, .04))
    for s, n in S2: tourner(C, 'av' + n, (s * -.065, .015, .205), (s * .5, -.42, .75))
    # la traîne
    P = [(0, .1, -.08), (.0, .085, -.26), (.03, .07, -.4), (.1, .06, -.54), (.2, .075, -.63), (.27, .13, -.6), (.24, .17, -.55)]; volute(C, P, (.085, .08, .066, .05, .036, .026, .014), degrade(2, -.62, -.1, GIVRE, PALE, VIF), suivre(P, ('torse', 'queue1', 'queue2', 'queue3')), .07)
    for x, l, g in ((-.13, .24, -.12), (.15, .26, .12)): c.append(lame((x, .09, -.13), (x * 2.2, -.12, -1), (0, 1, 0), l, .06, .03, .14, g, (VIF, PALE, GIVRE), 'queue1', .4, k=.04))
    C.lueurs.append((extrude(u2(etoile2(.042, 4, .36, .006)), (0, .265, .02), (0, 0, 1), (.15, 1, 0), .012), '#bfe9ff', larme(C, 1, (0, .265, .02), 'torse', (2.3, 2.3, 1.6)), .005))      # consolé, l'étincelle grandit et remplit le creux
    # le bord du creux, éclairé
    C.peint.append((lambda p, n: np.clip(1 - np.abs(etoile2(.105, 5, .56, .02)(p[:, 0], p[:, 1] - .265)) / .022, 0, 1) * .85, '#bfe9ff'))
    C.yeux(.09, .725, .066, .08, ('#3a2bb8', '#7f8cff', '#c8f4ff'), penche=-9, regard=.3, lourd=.1, coin=.05, peau='#5646c4'); cernes(C, '#8a7cf5', .7); joues(C, .145, .635, .055)
    sourcils(C, ((.045, .865), (.085, .85), (.13, .815)), (.008, .012, .006), '#2a1f78')
    C.bouche(.605, .03, -.6, .5)
    return C

@leger(1.25, .0138)
def ombre():
    """Ombre-Chagrin : une flaque de larmes d'où sort une grosse tête de goutte, le menton dans les mains"""
    C = Creature(1.0); C.pas = .0128; HAUT, VIF, BLEU, EAU = '#7b52e8', '#8a6bf5', '#5f8bf7', '#a8dcff'; C.infos['couchee'] = {'av': [-.1, 0], 'ar': [0, 0], 'pied': 0}
    C.os('torse', (0, .06, 0)); C.os('cou', (0, .16, 0), 'torse'); C.os('tete', (0, .24, .02), 'cou')
    C.os('meche1', (.0, .66, -.02), 'tete'); C.os('meche2', (.12, .82, -.03), 'meche1')
    for s, n in S2: C.os('oreille' + n, (s * .2, .5, -.03), 'tete')
    c = C.chair; corps = degrade(1, .02, .5, EAU, BLEU, VIF, HAUT)
    # la flaque et ses éclaboussures
    flaque = larme(C, 1, (0, 0, .02), None, (.74, 1, .74))
    for (x, z, a, b) in ((0, .02, .4, .32), (-.26, .1, .2, .17), (.3, -.03, .2, .18), (.15, .24, .19, .13), (-.12, -.22, .2, .16), (-.2, .27, .1, .08), (.47, .1, .075, .06), (.27, -.24, .1, .075), (-.45, -.06, .085, .07)): c.append(F(sol(ell((x, .0, z), (a, .055, b))), degrade(1, .0, .06, EAU, BLEU), flaque, .07))
    c.append(F(sol(cone((0, .04, 0), (0, .28, .0), .2, .15)), corps, lambda p: (lambda t: [('torse', 1 - t), ('tete', t)])(doux((p[:, 1] - .07) / .16)), .12))
    c.append(F(ell((0, .43, .02), (.27, .235, .225)), corps, 'tete', .08)); c.append(F(ell((0, .345, .05), (.265, .14, .2)), corps, 'tete', .08))
    P = [(0, .55, 0), (.0, .7, -.02), (.05, .82, -.03), (.16, .875, -.03), (.265, .82, -.02), (.29, .72, 0)]; volute(C, P, (.17, .105, .07, .05, .034, .018), degrade(0, 0, .28, HAUT, VIF, EAU), suivre(P, ('tete', 'meche1', 'meche2')), .1)
    C.lueurs.append((goutte((.292, .655, .005), .024, .06), '#9fe4ff', larme(C, 2, (.291, .715, .003), 'meche2'), .005))
    for s, n in S2:      # deux longues oreilles d'eau qui coulent jusqu'à la flaque, puis les bras accoudés
        P = [(s * .19, .53, -.04), (s * .3, .5, -.05), (s * .36, .36, -.05), (s * .37, .23, -.04), (s * .375, .13, -.03)]; volute(C, P, (.07, .066, .056, .045, .022), degrade(1, .12, .5, EAU, BLEU, HAUT), 'oreille' + n, .05)
        C.os('av' + n, (s * .27, .06, .2), 'torse'); c.append(F(tube([(s * .3, .05, .2), (s * .29, .16, .235), (s * .225, .275, .225)], (.05, .042, .05), 8), degrade(1, .03, .28, BLEU, VIF, '#a48bff'), lambda p, n=n: (lambda t: [('torse', 1 - t), ('av' + n, .35 * t), ('tete', .65 * t)])(doux((p[:, 1] - .08) / .12)), .022))
        for i in range(3): c.append(F(cone((s * (.235 + .02 * i), .28, .235 - .012 * i), (s * (.215 + .034 * i), .335, .23 - .025 * i), .021, .017), '#a48bff', 'tete', .012))
        C.lueurs.append((goutte((s * .172, .335, .262), .021, .058, (s * .1, 1, -.12)), '#9fe4ff', larme(C, 3 if s < 0 else 4, (s * .176, .39, .256)), .005))
    base = fondre([x.f for x in c[:9]], .07)
    for r, a0, a1 in ((.31, .55, 1.3), (.26, 1.75, 2.5), (.33, 3.3, 4.1), (.27, 4.45, 5.0), (.35, 5.6, 6.2)): a = np.linspace(a0, a1, 12); C.lueurs.append((pose(base, ligne2(np.stack([r * np.cos(a) * 1.15, r * np.sin(a) * .95], 1), .007 + .005 * np.sin(np.linspace(.2, 2.9, 11))), (0, .05, .03), (0, 1, 0), (0, 0, -1), ep=.005, prof=.09), '#c4eeff', flaque, .0095))
    C.yeux(.108, .435, .07, .08, ('#2b3fc0', '#5b93ff', '#b9f1ff'), penche=-14, regard=.35, lourd=.22, coin=.1, peau='#7d63ee'); cernes(C, '#a08bff', .7); joues(C, .165, .335, .05, z=.24)
    sourcils(C, ((.04, .59), (.09, .57), (.15, .52)), (.008, .013, .006), '#3d2597')
    C.bouche(.305, .036, -.75, .5)
    return C

def grisouille():
    """Grisouille, la bouderie : un chat de fumée assis, une oreille cassée, et une queue en volute plus grosse que lui"""
    C = Creature(1.0); C.pas = .0125; SUIE, GRIS, CLAIR, LAIT = '#4b3f7a', '#8579b8', '#b9ace6', '#efeaff'; C.infos['couchee'] = {'av': [-1.0, -.1], 'ar': [0, 0], 'pied': .8}
    C.os('torse', (0, .26, -.04)); C.os('cou', (0, .42, .04), 'torse'); C.os('tete', (0, .5, .06), 'cou')
    for s, n in S2: C.os('oreille' + n, (s * .13, .74, .04), 'tete'); C.os('av' + n, (s * .085, .3, .08), 'torse'); C.os(f'av{n}2', (s * .085, .17, .1), 'av' + n); C.os(f'av{n}3', (s * .085, .07, .11), f'av{n}2')
    C.os('queue1', (.1, .14, -.24), 'torse'); C.os('queue2', (.3, .28, -.33), 'queue1'); C.os('queue3', (.36, .56, -.3), 'queue2')
    c = C.chair; poil = degrade(1, .06, .5, CLAIR, GRIS, GRIS)
    c += [F(ell((0, .3, .02), (.135, .17, .12)), poil, 'torse'), F(ell((0, .2, -.07), (.19, .17, .17)), poil, 'torse', .08), F(cone((0, .4, .03), (0, .52, .06), .1, .11), GRIS, 'cou', .07)]
    # le bas s'en va en fumée : des bouffées posées en couronne
    for a, r, q in ((100, .2, .085), (140, .23, .1), (180, .24, .105), (222, .22, .095), (262, .19, .08), (160, .33, .06), (238, .3, .055)):
        t = np.radians(a); c.append(F(ell((np.sin(t) * r, q * .72, np.cos(t) * r - .05), (q, q * .82, q)), degrade(1, .0, .17, LAIT, CLAIR, GRIS), 'torse', .035))
    for s, n in S2:
        c += patte(s, 'av' + n, (.085, .31, .06), (.088, .18, .1), (.085, .075, .115), (.086, .038, .14), (.058, .044, .038), degrade(1, .05, .26, LAIT, GRIS), LAIT, (.05, .038, .06), dr=.023)
    # la tête : large, les joues en mèches de fumée qui remontent
    crane = degrade(1, .48, .8, CLAIR, GRIS, '#6f6692')
    c += [F(ell((0, .635, .07), (.225, .165, .165)), crane, 'tete', .05), F(ell((0, .575, .11), (.215, .11, .135)), crane, 'tete', .08), F(ell((0, .55, .215), (.075, .05, .06)), LAIT, 'tete', .045), F(ell((0, .578, .272), (.022, .015, .014)), '#ff9ec4', 'tete', .006)]
    for s, n in S2:
        for y, a, l in ((.63, 14, .17), (.575, -10, .19), (.525, -36, .15)): t = np.radians(a); c.append(lame((s * .155, y, .08), (s * np.cos(t), np.sin(t), -.25), (s * .4, .1, 1), l, .05, .04, .05, s * .22, (GRIS, CLAIR, LAIT), 'tete', .4, k=.025))
    c.append(lame((-.125, .745, .05), (-.42, 1, -.05), (-.3, 0, 1), .27, .085, .024, .05, 0, (GRIS, '#6f6692', SUIE), 'oreilleG', .3, k=.03, creux=.25, dedans='#e9a9cf'))
    c.append(lame((.125, .745, .05), (.5, .95, .0), (.2, 0, 1), .15, .085, .026, 0, 0, (GRIS, '#6f6692'), 'oreilleD', .45, .6, k=.03)); c.append(lame((.2, .86, .055), (.75, -.55, .35), (.2, .5, 1), .14, .062, .022, .1, 0, ('#6f6692', SUIE), 'oreilleD', .3, k=.03))
    c += [lame((x, .775, .12), (x * 7, 1, .1), (0, -.1, 1), l, .036, .028, .3, x * 3, (GRIS, CLAIR, LAIT), 'tete', .42, k=.016) for x, l in ((0, .13), (-.045, .1), (.045, .1))]
    c += [lame((x, .43, .1), (x * 2, -1, .3), (x * 2, .2, 1), l, .055, .035, -.1, 0, (CLAIR, LAIT), 'cou', .42, k=.02) for x, l in ((0, .17), (-.07, .14), (.07, .14))]
    # la queue : une colonne de fumée qui se referme en crosse, festonnée de bouffées
    P = [(.05, .14, -.2), (.19, .12, -.32), (.3, .24, -.37), (.34, .43, -.36), (.33, .62, -.33)] + [tuple(q) for q in spire((.19, .7, -.32), .145, .82, (1, 0, 0), (0, 1, 0), 0, .28, 7)]; S_ = suivre(P, ('torse', 'queue1', 'queue2', 'queue3', 'queue3')); fum = degrade(1, .1, .85, GRIS, SUIE, GRIS, CLAIR)
    volute(C, P, (.06, .08, .095, .1, .095, .088, .08, .07, .06, .05, .042, .036), fum, S_, .05, 22)
    for x, y, z, r in ((.39, .27, -.38, .1), (.43, .42, -.35, .075), (.4, .52, -.39, .1), (.43, .655, -.32, .07), (.37, .75, -.35, .095), (.27, .855, -.31, .07), (.25, .33, -.41, .07), (.2, .12, -.41, .08)): c.append(F(boule((x, y, z), r), degrade(0, .3, .56, GRIS, CLAIR, LAIT), 'queue1' if y < .2 else 'queue2' if y < .45 else 'queue3', .06))
    C.os('meche1', (.36, .9, -.3), 'queue3'); c += [F(boule((.37, .945, -.3), .034), LAIT, 'meche1', .02), F(boule((.325, 1.005, -.3), .022), LAIT, 'meche1', .02)]
    base = C.f
    for s, n in S2: C.lueurs.append((pose(base, spirale2(.042, .0065, 1.5, s), (s * .2, .22, -.06), (s, .15, .15), ep=.004, prof=.12), '#ffe39a', 'torse', .005))
    C.yeux(.1, .63, .066, .066, ('#b8620e', '#ffbe2e', '#fff3a0'), penche=10, regard=.35, lourd=.52, coin=.22, peau='#6f6692'); cernes(C, '#a79dc8', .6); joues(C, .16, .555, .045, z=.2, f=.55)
    sourcils(C, ((.04, .7), (.095, .735), (.155, .75)), (.011, .013, .005), '#352d4f')
    C.bouche(.528, .034, -.5, .5)
    return C

def brumichon():
    """Brumichon, le gros sanglot : un nuage joufflu qui flotte, suivi par son propre petit nuage d'orage"""
    C = Creature(1.0); OMB, LILAS, CLAIR, BLANC = '#8f7fe0', '#b3a5f2', '#d3caff', '#f4f0ff'; C.infos['couchee'] = {'av': [-.3, 0], 'ar': [0, 0], 'pied': 0}
    C.os('torse', (0, .34, 0)); C.os('tete', (0, .36, 0), 'torse'); C.os('larme1', (-.12, .93, .01), 'tete'); C.os('queue1', (-.3, .3, -.12), 'tete'); C.os('queue2', (-.46, .3, -.14), 'queue1')
    c = C.chair; nue = degrade(1, .16, .72, OMB, LILAS, CLAIR, BLANC)
    for x, y, z, r in ((0, .43, .0, .235), (-.2, .4, .0, .165), (.21, .39, -.01, .16), (-.12, .6, -.04, .15), (.11, .585, -.05, .165), (-.31, .32, -.03, .1), (.33, .33, -.03, .115), (0, .3, .03, .17), (-.16, .29, .06, .11), (.15, .29, .06, .11), (0, .46, -.17, .17), (-.17, .36, -.15, .13), (.18, .38, -.14, .13), (.0, .69, -.06, .1)): c.append(F(boule((x, y, z), r), nue, 'tete', .035))
    for s, n in S2: C.os('av' + n, (s * .26, .3, .1), 'tete'); c += [F(ell((s * .235, .285, .165), (.05, .043, .045)), BLANC, 'av' + n, .02), F(ell((s * .195, .3, .195), (.03, .026, .026)), BLANC, 'av' + n, .016)]
    volute(C, P := [(-.26, .28, -.1), (-.37, .24, -.12), (-.46, .28, -.13)] + [tuple(q) for q in spire((-.455, .355, -.13), .078, .8, (0, -1, 0), (-1, 0, 0), 0, .3, 6)], (.08, .058, .046, .04, .036, .03, .026, .022, .016), degrade(0, -.6, -.25, BLANC, CLAIR, LILAS), suivre(P, ('tete', 'queue1', 'queue2', 'queue2')), .05, 18)
    volute(C, spire((.12, .78, .02), .09, .9, (-1, -.2, 0), (0, 1, 0), 0, .25, 8), (.05, .042, .036, .032, .028, .024, .02, .014), BLANC, 'tete', .03, 14)
    # le petit nuage d'orage, têtu, juste au-dessus
    o = V(-.13, .955, .0); orage = degrade(1, .88, 1.04, '#4a3d8c', '#6f5fc0', '#9384de')
    C.facettes.append((fondre([boule(o + V(x, y, z), r) for x, y, z, r in ((0, .015, 0, .07), (-.075, -.01, 0, .05), (.075, -.008, 0, .053), (-.03, .0, .04, .05), (.035, -.005, .035, .05), (.02, .0, -.04, .055))], .03), orage, 'larme1', .0125))
    ecl = u2(ligne2(((.018, .05), (-.02, .0), (.018, .006), (-.012, -.055)), (.012, .009, .008)))
    C.lueurs.append((extrude(ecl, o + V(.015, -.095, .02), (0, 0, 1), (0, 1, 0), .009), '#ffe066', 'larme1', .005))
    for i, (x, y, z, r) in enumerate(((-.17, .13, .06, .028), (.02, .075, .09, .032), (.17, .14, .03, .027), (-.06, .15, -.09, .024), (.1, .06, -.08, .024))): C.lueurs.append((goutte((x, y, z), r, r * 2.7), '#8fdcff', larme(C, i + 2, (x, y + r * 2.4, z), 'torse'), .0055))
    C.lueurs += [(goutte((s * .158, .37, .215), .019, .052, (0, 1, -.1)), '#8fdcff', larme(C, 7 if s < 0 else 8, (s * .158, .415, .21)), .005) for s in (-1, 1)]
    C.yeux(.098, .465, .064, .074, ('#0f7f96', '#35cfd8', '#c9fff2'), penche=-15, regard=.4, lourd=.16, coin=.05, peau='#c3b8f8'); cernes(C, '#efeaff', .5); joues(C, .17, .385, .06, '#ff8fb8', z=.2, f=.9)
    sourcils(C, ((.036, .605), (.08, .59), (.13, .555)), (.008, .013, .006), '#5a4aa8')
    C.bouche(.345, .04, -.6, .5)
    return C

@leger(1.4, .0175)
def ronchonnet():
    """Ronchonnet, la grogne : un hérisson de suie, bras croisés, dont chaque piquant garde une braise au bout"""
    C = Creature(1.0); C.pas = .0128; SUIE, PRUNE, VIOLET, PALE, BRAISE = '#3a2468', '#5c36a6', '#8a5fe0', '#d9c2ff', '#ff8a3d'; C.infos['couchee'] = {'av': [-.25, 0], 'ar': [-.9, .9], 'pied': .3}
    C.os('torse', (0, .32, 0)); C.os('tete', (0, .4, .02), 'torse'); C.os('meche1', (0, .72, .0), 'tete')
    for s, n in S2: C.os('oreille' + n, (s * .19, .68, .06), 'tete'); C.os('av' + n, (s * .23, .33, .06), 'torse'); C.os(f'av{n}2', (s * .25, .25, .15), 'av' + n); tourner(C, f'av{n}2', (s * -.36, .03, .09), (s * .62, .22, .62)); C.infos['retenue'] = .12; C.os('ar' + n, (s * .12, .17, .02), 'torse'); C.os(f'ar{n}2', (s * .125, .12, .02), 'ar' + n); C.os(f'ar{n}3', (s * .125, .07, .02), f'ar{n}2')
    c = C.chair; corps = degrade(1, .1, .7, VIOLET, VIOLET, PRUNE)
    c += [F(ell((0, .31, .0), (.255, .215, .215)), corps, 'torse', .07), F(ell((0, .54, .02), (.24, .2, .2)), corps, 'tete', .1), F(ell((0, .27, .1), (.18, .16, .13)), PALE, 'torse', .03), F(ell((0, .515, .12), (.195, .135, .115)), degrade(1, .4, .66, PALE, '#a987f0'), 'tete', .035)]
    c += [F(cone((0, .485, .2), (0, .495, .295), .062, .032), PALE, 'tete', .04), F(ell((0, .507, .325), (.03, .024, .022)), '#2a1748', 'tete', .006)]
    # les piquants
    o = V(0, .42, -.02); n = 42; i = np.arange(n) + .5; y = 1 - 2 * i / n; a = i * np.pi * (3 - 5 ** .5); D = np.stack([np.cos(a) * np.sqrt(1 - y * y), y, np.sin(a) * np.sqrt(1 - y * y)], 1)
    D = D[(D[:, 2] < .33 + .1 * D[:, 1]) & (D[:, 1] > -.42)]; bas, haut, B = [], [], [];
    for k, d in enumerate(D):
        p, m = surface(fondre([ell((0, .31, 0), (.255, .215, .215)), ell((0, .54, .02), (.24, .2, .2))], .1), o + d * .9, -d); dd = U_(d * .8 + V(0, .28, -.18)); l = .185 + .06 * ((k * 7) % 5) / 4 + .05 * max(d[1], 0); q = (p - d * .02, p + dd * l, .084, .017); (haut if p[1] > .43 else bas).append(q)
        if k % 2: B.append((p + dd * (l + .004), p + dd * (l + .02), 'tete' if p[1] > .43 else 'torse'))
    for l, os_ in ((bas, 'torse'), (haut, 'tete')):
        def champ(p, l=l): return np.min([cone(*q)(p) for q in l], 0)
        c.append(F(champ, lambda p: (lambda t: couleur(degrade(0, 0, 1, SUIE, PRUNE, '#b0449a', BRAISE), np.stack([t] * 3, -1)))(np.clip((np.minimum(ell((0, .31, 0), (.255, .215, .215))(p), ell((0, .54, .02), (.24, .2, .2))(p)) - .01) / .2, 0, 1)), os_, .02))
    for os_ in ('torse', 'tete'): L_ = [cone(a, b, .027, .021) for a, b, q in B if q == os_]; C.lueurs.append((lambda p, L_=L_: np.min([f(p) for f in L_], 0), '#ffb04a', os_, .0125))
    c += [lame((x, .71, .1), (x * 6, 1, .35), (0, -.2, 1), l, .04, .03, .15, 0, (PRUNE, '#b0449a', BRAISE), 'meche1', .4, k=.02) for x, l in ((0, .2), (-.055, .16), (.055, .16))]
    for s, n in S2:
        c.append(lame((s * .17, .66, .08), (s * .9, .6, .1), (s * .1, 0, 1), .11, .055, .022, .05, 0, (PRUNE, VIOLET), 'oreille' + n, .5, .55, k=.02, creux=.25, dedans='#f0a8d8'))
        z = .045 if s > 0 else 0; C.facettes.append((tube([(s * .225, .355, .05), (s * .27, .25, .14), (s * .12, .245 + z * .5, .235 + z), (s * -.07, .265 + z * .8, .235 + z)], (.056, .06, .054, .048), 12), degrade(2, .05, .25, VIOLET, '#9b74ea'), lambda p, n=n, s=s: (lambda t: [('av' + n, 1 - t), (f'av{n}2', t)])(doux((.285 - p[:, 0] * s) / .07) * doux((p[:, 2] - .08) / .06)), .015)); C.facettes.append((ell((s * -.105, .28 + z * .7, .225 + z), (.055, .05, .042)), PALE, lambda p, n=n, s=s: (lambda t: [('av' + n, 1 - t), (f'av{n}2', t)])(doux((.285 - p[:, 0] * s) / .07) * doux((p[:, 2] - .08) / .06)), .015))
        c += patte(s, 'ar' + n, (.12, .17, .02), (.125, .12, .02), (.125, .07, .02), (.13, .04, .07), (.07, .062, .055), VIOLET, PALE, (.07, .04, .09), dr=.028)
    C.yeux(.092, .595, .056, .058, ('#b32a12', '#ff8a2b', '#ffe07a'), penche=13, regard=.35, lourd=.42, coin=.2, peau='#8f68e4'); cernes(C, '#c3a6fb', .6); joues(C, .14, .5, .045, z=.2)
    sourcils(C, ((.028, .648), (.09, .685), (.16, .735)), (.017, .021, .008), '#24123f', sort=.01, haut=.002, ecart=.018)
    C.bouche(.43, .042, -.45, .5)
    return C

# ==================== LES CHEFS ====================
OR, OR2, CREME = '#f2b632', '#ffd97a', '#fff3da'
def bijou(o, r, c): return (boule(o, r), c)
@leger(1.32, .0163)
def vizir():
    """Le Grand Vizir des Nombres (Dojo) : un vieux bouc très digne, turban entre les cornes en spirale, ceinture noire et boulier de lumière"""
    C = Creature(1.35); C.pas = .0135; NUIT, VIF, LILAS, POIL = '#3d2593', '#6a45d8', '#b49bff', '#cfc2f5'; C.infos['couchee'] = {'av': [-.35, -.1], 'ar': [0, 0], 'pied': .8}
    C.os('torse', (0, .4, 0)); C.os('cou', (0, .76, .03), 'torse'); C.os('tete', (0, .82, .05), 'cou')
    c = C.chair; habit = degrade(1, .04, .78, VIF, NUIT, NUIT, VIF); corps = robe((.0, .2, .46, .62, .76), (.34, .275, .205, .215, .12), 11, .09, .82, feston=.03)
    c.append(F(corps, habit, 'torse', .05)); c.append(F(cone((0, .7, .02), (0, .86, .05), .1, .1), POIL, 'cou', .06))
    for s, n in S2: c += [F(ell((s * .09, .035, .27), (.06, .035, .065)), '#2b1a5e', 'torse', .02)]
    # la tête du bouc
    c += [F(ell((0, .97, .06), (.19, .165, .165)), POIL, 'tete', .06), F(ell((0, .885, .13), (.15, .1, .13)), POIL, 'tete', .07), F(ell((0, .865, .235), (.098, .068, .085)), CREME, 'tete', .05), F(ell((0, .9, .312), (.036, .02, .018)), '#5a3a8e', 'tete', .01)]
    for s, n in S2:
        C.os('oreille' + n, (s * .17, .95, .02), 'tete'); c.append(lame((s * .155, .945, .03), (s * 1, -.32, -.05), (0, .25, 1), .24, .062, .022, .05, s * .12, (POIL, LILAS), 'oreille' + n, .45, k=.03, creux=.25, dedans='#f3b0d8'))
        P = spire((s * .29, 1.075, -.03), .135, 1.35, (s * -1, .25, 0), (0, 1, .12), 0, .2, 13, av=s * .11); C.facettes.append((tube(P, (.052, .053, .05, .046, .04, .034, .026, .016), 26), lambda p, o=V(s * .29, 1.075, -.03): couleur(degrade(0, -1, 1, '#c98a2e', '#ffe3a0'), np.stack([np.sin(np.arctan2(p[:, 1] - o[1], p[:, 0] - o[0]) * 13)] * 3, 1)), 'tete', .011))
        # les moustaches en crosse, les sourcils en broussaille
        C.os('meche1' if s < 0 else 'meche2', (s * .06, .865, .27), 'tete'); P = [(s * .025, .868, .305), (s * .1, .85, .3), (s * .19, .82, .27), (s * .255, .845, .24)] + [tuple(q) for q in spire((s * .225, .88, .235), .04, .7, (s * 1, 0, 0), (0, 1, 0), 0, .4, 5)]; C.facettes.append((tube(P, (.026, .034, .024, .016, .013, .011, .009, .008, .007), 20), '#ffffff', 'meche1' if s < 0 else 'meche2', .0085))
        # les manches, larges comme des cloches
        C.os('av' + n, (s * .15, .69, .02), 'torse'); C.os(f'av{n}2', (s * .29, .52, .07), 'av' + n); C.os(f'av{n}3', (s * .3, .5, .22), f'av{n}2')
        c += [F(cone((s * .13, .68, .02), (s * .27, .53, .06), .085, .095), degrade(1, .5, .7, NUIT, VIF), 'av' + n, .05), F(cone((s * .27, .53, .06), (s * .285, .475, .2), .085, .115), NUIT, f'av{n}2', .04)]
        C.facettes.append((tore((s * .287, .47, .262), .082, .02, (('x', 90 - 18),), 1.2), OR2, f'av{n}2', .009)); c.append(F(ell((s * .285, .485, .295), (.05, .048, .055)), POIL, f'av{n}3', .02))
    C.facettes.append(lame((0, .82, .245), (0, -1, .1), (0, .1, 1), .27, .075, .045, .1, 0, ('#ffffff', '#f3ecff', LILAS), 'tete', .32, k=.01)); C.facettes += [lame((s * .05, .83, .23), (s * .4, -1, .1), (0, .1, 1), .16, .045, .035, .1, 0, ('#ffffff', '#f3ecff'), 'tete', .36) for s in (-1, 1)]
    # le turban : des bandes qui se croisent, le joyau, la plume
    T = lambda y, R, r, a, b: (tore((0, y, .03), R, r, (('x', a), ('z', b)), 1.15), lambda p: couleur(degrade(1, 1.05, 1.36, '#ead9b4', CREME, '#ffffff'), p), 'tete', .011)
    C.facettes += [T(1.105, .135, .058, 14, 9), T(1.125, .132, .058, 14, -10), T(1.2, .108, .062, 8, 10), T(1.215, .1, .06, 6, -12), T(1.285, .05, .058, 0, 0)]
    C.lueurs.append((ell((0, 1.155, .212), (.034, .042, .024)), '#ff5fb0', 'tete', .006)); C.facettes.append((tore((0, 1.155, .205), .04, .011, (('x', 90),)), OR, 'tete', .0065))
    C.os('meche3', (0, 1.2, .19), 'tete'); C.facettes.append(lame((0, 1.2, .2), (.12, 1, -.1), (0, 0, 1), .25, .06, .013, -.3, .25, ('#ff5fb0', '#ff8fd0', '#ffe0f2'), 'meche3', .6, .8, nervure='#ffffff'))
    # le plastron croisé et la ceinture noire
    for s in (1, -1): C.facettes.append((tenir(coque(corps, .008 if s > 0 else .004, .01), plan((0, .5, .1), (0, 0, -1)), lambda p, s=s: np.abs((p[:, 0] * s if p.ndim < 3 else p[..., 0] * s) + (p[..., 1] - .5) * -.42) - .026, lambda p: .47 - p[..., 1], lambda p: p[..., 1] - .755), CREME if s > 0 else OR2, 'torse', .008))
    C.facettes.append((tenir(coque(corps, .012, .014), lambda p: np.abs(p[..., 1] - .455) - .034), '#1d1436', 'torse', .009)); C.facettes.append((ell((0, .455, .215), (.045, .036, .026)), '#2a1d4c', 'torse', .007))
    for s in (-1, 1): C.facettes.append((tenir(lame((s * .015, .45, .215), (s * .35, -1, .22), (0, 0, 1), .2, .034, .012, .1, 0, ('#1d1436',), 'torse', .5, .3).f, k=.004), lambda p: np.where((np.abs(p[:, 1:2] - .315) < .011), hexa(OR2), hexa('#1d1436')), 'torse', .0075))
    C.peint.append((lambda p, n: doux((.012 - np.abs(p[:, 1] - .085)) / .01), OR2))
    # le boulier, tenu dans la main droite
    b = V(.33, .55, .36); q = 'avD3'
    for y in (-.095, .095): C.facettes.append((cone(b + V(-.115, y, 0), b + V(.115, y, 0), .015, .015), '#a5602c', q, .008))
    for x in (-.115, .115): C.facettes.append((cone(b + V(x, -.105, 0), b + V(x, .105, 0), .017, .017), '#8a4a20', q, .008))
    for i, (y, l) in enumerate(((.045, (-.08, -.04, .03, .07)), (0, (-.08, .0, .04, .08)), (-.045, (-.07, -.03, .01, .08)))):
        C.facettes.append((cone(b + V(-.11, y, 0), b + V(.11, y, 0), .005, .005), OR2, q, .006)); C.lueurs.append((lambda p, y=y, l=l: np.min([ell(b + V(x, y, 0), (.0165, .022, .022))(p) for x in l], 0), ('#ffd34d', '#ff7ac0', '#6fe0ff')[i], q, .0075))
    # les nombres en orbite
    sept = ligne2(((-.045, .06), (.045, .06), (-.01, -.065)), .013); plus = u2(seg2((-.045, 0), (.045, 0), .014), seg2((0, -.045), (0, .045), .014)); fois = dep2(plus, 0, 0, 45); trois = ligne2(((-.036, .058), (.036, .058), (.0, .012), (.032, -.015), (.026, -.052), (-.012, -.064), (-.04, -.048)), .012)
    C.infos['orbite'], C.infos['faces'] = [0, .3, -.05], ['orbite1', 'orbite2', 'orbite3', 'orbite4']
    for i, (g, k, y) in enumerate(((sept, '#ffd34d', .4), (plus, '#ff9ed4', .24), (trois, '#8fe6ff', .36), (fois, '#ffd34d', .2))): a = i * np.pi / 2 + .75; o = (np.sin(a) * .53, y, np.cos(a) * .53 - .05); C.os(f'orbite{i + 1}', o); C.lueurs.append((extrude(g, o, (0, 0, 1), (0, 1, 0), .013), k, f'orbite{i + 1}', .0075))
    C.yeux(.088, .985, .05, .056, ('#7a3410', '#e08a2a', '#ffe08a'), penche=-8, regard=.45, lourd=.34, coin=.1, peau='#b9a8ea'); joues(C, .135, .9, .045, z=.2)
    sourcils(C, ((.04, 1.05), (.09, 1.068), (.15, 1.035)), (.014, .022, .008), '#ffffff', sort=.012, haut=-.008)
    C.bouche(.838, .036, -.5, .5, base=C.f)
    return C

@leger(1.35, .0165)
def roi():
    """Le Roi du Quotidien (Port d'Albion) : un gros morse couronné, cape d'hermine, tasse de thé et petite cuillère en guise de sceptre"""
    C = Creature(1.35); C.pas = .0145; NUIT, VIF, LILAS, PALE = '#3d3aae', '#6c6df0', '#a3aefb', '#e4e8ff'; C.infos['couchee'] = {'av': [-.2, -.1], 'ar': [-.1, .1], 'pied': .2}
    C.os('torse', (0, .4, 0)); C.os('cou', (0, .7, .04), 'torse'); C.os('tete', (0, .78, .05), 'cou'); C.os('queue1', (0, .1, -.32), 'torse'); C.os('queue2', (0, .09, -.48), 'queue1')
    c = C.chair; cuir = degrade(1, .05, .95, NUIT, VIF, VIF, '#7d74f2'); tronc = fondre([ell((0, .35, -.02), (.37, .335, .33)), ell((0, .62, .01), (.27, .24, .235))], .16)
    c += [F(sol(tronc), cuir, 'torse', .1), F(ell((0, .37, .085), (.3, .3, .265)), degrade(1, .05, .5, LILAS, PALE), 'torse', .03), F(ell((0, .945, .06), (.225, .2, .2)), cuir, 'tete', .11)]
    P = [(0, .14, -.24), (0, .1, -.38), (0, .09, -.5)]; volute(C, P, (.15, .1, .055), NUIT, suivre(P, ('torse', 'queue1', 'queue2')), .09)
    for s, n in S2:
        c += [F(ell((s * .083, .875, .215), (.098, .075, .08)), PALE, 'tete', .025), lame((s * .02, .09, -.48), (s * .9, .12, -.75), (0, 1, 0), .26, .075, .022, .15, s * -.1, (NUIT, VIF, LILAS), 'queue2', .55, .6, k=.04)]
        C.facettes.append((tube([(s * .088, .83, .24), (s * .094, .785, .262), (s * .09, .745, .262)], (.026, .024, .013), 7), CREME, 'tete', .008))
        for x, y in ((.05, .9), (.1, .9), (.075, .87), (.125, .872), (.1, .842)): o = surface(C.f, (s * x, y, 1), (0, 0, -1))[0]; C.facettes.append((boule(o, .0065), NUIT, 'tete', .005))
        # la moustache : de longs poils qui frisent
        C.os('meche1' if s < 0 else 'meche2', (s * .12, .87, .25), 'tete')
        for y, l, t in ((.888, .15, .1), (.866, .17, -.25), (.846, .13, -.6)): C.facettes.append((tube([(s * .14, y, .262), (s * (.14 + l * .55), y + t * l * .55 + .01, .25), (s * (.14 + l), y + t * l + .035, .21)], (.0095, .0085, .005), 7), CREME, 'meche1' if s < 0 else 'meche2', .0065))
        C.os('ar' + n, (s * .18, .1, .16), 'torse'); C.os(f'ar{n}2', (s * .2, .08, .2), 'ar' + n); C.os(f'ar{n}3', (s * .22, .06, .24), f'ar{n}2'); c += [F(sol(ell((s * .19, .07, .17), (.13, .1, .16))), NUIT, 'ar' + n, .09), F(sol(ell((s * .225, .035, .3), (.115, .045, .14), (('y', s * -28),))), degrade(2, .2, .42, NUIT, VIF, LILAS), f'ar{n}3', .06)]
        c += [F(cone((s * (.225 + .055 * i), .035, .38 - .02 * i * i), (s * (.24 + .085 * i), .03, .43 - .035 * abs(i)), .036, .026), LILAS, f'ar{n}3', .02) for i in (-1, 0, 1)]
        C.os('av' + n, (s * .24, .62, .06), 'torse'); C.os(f'av{n}2', (s * .37, .47, .14), 'av' + n); C.os(f'av{n}3', (s * .36, .47, .29), f'av{n}2')
        c += [F(cone((s * .22, .62, .05), (s * .365, .48, .14), .085, .072), VIF, 'av' + n, .05), F(cone((s * .365, .48, .14), (s * .355, .485, .27), .07, .058), degrade(2, .1, .3, VIF, LILAS), f'av{n}2', .04), F(ell((s * .35, .5, .315), (.062, .075, .045)), LILAS, f'av{n}3', .03)]
    c.append(F(ell((0, .928, .285), (.042, .027, .022)), '#2c1a5c', 'tete', .01))
    # la cape rouge et son col d'hermine
    ouvert = lambda p: p[..., 2] - .04 - .2 * np.clip(.62 - p[..., 1], 0, 1) + .55 * np.maximum(0, .16 - np.abs(p[..., 0])) ; ample = robe((-.12, .2, .45, .8), (.54, .455, .37, .2), 10, .05, .92, c=(0, -.03)); bord = lambda p: .022 + .014 * np.cos(np.arctan2(p[..., 0], p[..., 2]) * 10) - p[..., 1]
    dedans = lambda p: p[..., 2] - .02 - .1 * np.clip(.7 - p[..., 1], 0, 1); os_c = 'torse'
    C.facettes.append((tenir(coque(ample, 0, .014), dedans, bord, lambda p: p[..., 1] - .735), degrade(1, .0, .74, '#a3122f', '#d8213f', '#ef3d55'), os_c, .015)); C.facettes.append((tenir(coque(ample, .004, .026), dedans, bord, lambda p: p[..., 1] - .1), lambda p: np.where((np.sin(np.arctan2(p[:, 0], p[:, 2]) * 24)[:, None] > .72) & (np.abs(p[:, 1:2] - .066) < .02), hexa('#2a1c4a'), hexa('#ffffff')), os_c, .011))
    o = [(np.sin(a) * .235, .73 - .05 * np.cos(a), np.cos(a) * .215 + .01) for a in np.arange(15) * 2 * np.pi / 15]; C.facettes.append((fondre([ell(q, (.062, .05, .062)) for q in o], .03), lambda p: np.where((np.sin(np.arctan2(p[:, 0], p[:, 2]) * 11)[:, None] > .8) & (np.abs(p[:, 1:2] - .73 + .05 * np.cos(np.arctan2(p[:, 0:1], p[:, 2:3]))) < .025), hexa('#2a1c4a'), hexa('#fffaf2')), 'torse', .011))
    C.facettes.append((ell((0, .665, .29), (.036, .036, .02)), OR, 'torse', .007)); C.lueurs.append((ell((0, .665, .305), (.022, .022, .014)), '#6fe8ff', 'torse', .006))
    # la couronne, un peu de travers
    def pencher(f, o=V(.03, 1.12, .03)): return lambda p: f(tourne(tourne(p - o, 'z', 9), 'x', 8))
    C.facettes.append((pencher(lambda p: np.maximum(np.abs(np.hypot(p[..., 0], p[..., 2]) - .125 - .12 * p[..., 1]) - .012, np.maximum(-.01 - p[..., 1], p[..., 1] - .055 - .075 * np.abs(np.cos(np.arctan2(p[..., 0], p[..., 2]) * 3)) ** 1.6)) * .8), degrade(1, 1.08, 1.27, '#e09a1e', OR, OR2), 'tete', .0062)); C.facettes.append((pencher(tore((0, .0, 0), .127, .018)), '#e09a1e', 'tete', .0085)); C.facettes.append((pencher(ell((0, .04, 0), (.115, .06, .115))), '#c21f45', 'tete', .012))
    inv = lambda q: tourne(tourne(V(*q)[None], 'x', -8), 'z', -9)[0] + V(.03, 1.12, .03)
    for i in range(6): a = i * np.pi / 3; C.lueurs.append((boule(inv((np.sin(a) * .142, .143, np.cos(a) * .142)), .02), ('#fff0a8', '#ff8fd0', '#8fe6ff')[i % 3], 'tete', .007)); C.lueurs.append((ell(inv((np.sin(a + .52) * .138, .022, np.cos(a + .52) * .138)), (.014,) * 3), '#8fe6ff', 'tete', .007))
    # la tasse et sa vapeur de lumière ; la cuillère d'or
    b = V(.35, .6, .36); q = 'avD3'; tasse = lambda p: (np.hypot(p[..., 0] - b[0], p[..., 2] - b[2]), p[..., 1] - b[1])
    def bol(p): r, y = tasse(p); return np.maximum(np.maximum(np.abs(r - .055 - .03 * np.sqrt(np.clip((y + .05) / .1, 0, 1))) - .008, np.maximum(-.055 - y, y - .055)), -1.) * .85
    motif = lambda p: np.where((np.abs(p[:, 1:2] - b[1] - .012) < .012) , hexa('#e03a55'), np.where(np.abs(p[:, 1:2] - b[1] + .02) < .008, hexa('#3b62d8'), hexa('#ffffff')))
    C.facettes += [(bol, motif, q, .0075), (ell(b + V(0, -.058, 0), (.06, .012, .06)), '#ffffff', q, .008), (ell(b + V(0, -.078, 0), (.115, .014, .115)), lambda p: np.where(np.hypot(p[:, 0:1] - b[0], p[:, 2:3] - b[2]) > .098, hexa(OR2), hexa('#ffffff')), q, .009), (tore(b + V(.092, .0, 0), .03, .009, (('x', 90),)), '#ffffff', q, .007)]
    C.lueurs.append((ell(b + V(0, .035, 0), (.072, .008, .072)), '#ffb04a', q, .009))
    for i, (x, h) in enumerate(((-.025, .2), (.028, .15))): C.os(f'meche{i + 3}', b + V(x, .06, 0), q); t = np.linspace(0, 1, 7); C.lueurs.append((tube([b + V(x + np.sin(u * 7 + i * 2) * .024 * (.5 + u), .07 + h * u, 0) for u in t], (.006, .013, .014, .011, .004), 14), '#ffe9c9', f'meche{i + 3}', .0075))
    k = V(-.36, .52, .36); q = 'avG3'; C.facettes += [(cone(k + V(.02, -.22, .02), k + V(-.03, .27, -.01), .013, .015), OR, q, .0085), (moins(ell(k + V(-.04, .36, -.012), (.062, .092, .03)), ell(k + V(-.04, .365, .022), (.05, .076, .03)), .008), degrade(1, .78, .98, OR, OR2), q, .009), (boule(k + V(.02, -.225, .02), .026), OR2, q, .009)]
    C.yeux(.1, .985, .05, .057, ('#2b2f9e', '#4f86ff', '#c4f0ff'), penche=-10, regard=.35, lourd=.3, coin=.1, peau='#7a72f0'); cernes(C, LILAS, .5); joues(C, .165, .915, .042, z=.2)
    sourcils(C, ((.04, 1.06), (.095, 1.066), (.15, 1.035)), (.011, .017, .007), '#2c1a5c')
    C.bouche(.792, .036, -.6, .5)
    return C

def fleur(C, o, n, r, cs, os, coeur='#ffd34d'):
    u, w, d = repere(n); o = V(*o)
    for a in np.arange(5) * 2 * np.pi / 5: C.facettes.append((lame(o, (u * np.cos(a) + w * np.sin(a)) + d * .35, d, r, r * .42, .008, .2, 0, cs, os, .62, .6).f, lambda p, o=o, r=r: couleur(degrade(0, 0, r, *cs), np.stack([L(p - o)] * 3, 1)), os, .008))
    C.lueurs.append((boule(o + d * r * .2, r * .28), coeur, os, .007))

@leger(1.0, .0132)
def dragon():
    """Le Dragon du Temps (Montagne de Germania) : assis, tout ensommeillé, un cadran sur le ventre, des sommets enneigés sur le dos, un sablier au bout de la queue"""
    C = Creature(1.35); NUIT, VIF, LILAS, PALE, ROSE = '#4a2ba0', '#8254e2', '#b193fa', '#f1e6ff', '#ff9ad6'; C.infos['couchee'] = {'av': [-.35, -.2], 'ar': [-.1, .1], 'pied': .3}
    C.os('torse', (0, .38, -.03)); C.os('cou', (0, .7, .0), 'torse'); C.os('tete', (0, .88, .07), 'cou')
    P = [(0, .19, -.2), (.16, .11, -.38), (.37, .085, -.42), (.52, .1, -.3), (.575, .19, -.17), (.565, .29, -.13)]
    for i, (q, a) in enumerate(((P[0], 'torse'), (P[2], 'queue1'), (P[3], 'queue2'), (P[4], 'queue3'))): C.os(f'queue{i + 1}', q, a)
    c = C.chair; peau_ = degrade(1, .05, 1.1, NUIT, VIF, VIF, '#8f63ea')
    c += [F(ell((0, .3, -.04), (.27, .275, .25)), peau_, 'torse', .1), F(ell((0, .53, -.02), (.2, .23, .175)), peau_, 'torse', .12), F(cone((0, .66, -.01), (0, .92, .06), .125, .105), VIF, 'cou', .09), F(ell((0, .37, .075), (.215, .31, .185)), lambda p: couleur(degrade(1, .1, .6, LILAS, PALE), p) * (1 - .13 * doux(np.sin(p[:, 1:2] * 95) * 2 - 1)), 'torse', .025)]
    # la tête : large museau, naseaux ronds, deux cornes en arc
    c += [F(ell((0, 1.0, .08), (.205, .165, .17)), peau_, 'tete', .06), F(ell((0, .935, .2), (.155, .085, .13)), degrade(1, .87, 1.0, PALE, LILAS, VIF), 'tete', .06), F(ell((0, .9, .2), (.13, .055, .11)), PALE, 'tete', .04)]
    for s, n in S2:
        c.append(F(ell((s * .062, .982, .305), (.034, .028, .028)), VIF, 'tete', .02)); C.facettes.append((ell((s * .066, .99, .329), (.011, .009, .007)), '#2f1868', 'tete', .005))
        C.facettes.append((tube([(s * .1, 1.13, .03), (s * .15, 1.25, -.02), (s * .23, 1.33, -.05), (s * .3, 1.42, -.03)], (.042, .036, .026, .009), 14), degrade(1, 1.12, 1.42, '#d9962f', '#ffe3a0', '#fffaf0'), 'tete', .009))
        C.os('oreille' + n, (s * .18, 1.04, .02), 'tete')
        for a, l in ((38, .24), (10, .25), (-16, .19)): t = np.radians(a); c.append(lame((s * .165, 1.025, .02), (s * np.cos(t), np.sin(t), -.35), (s * .3, 0, 1), l, .055, .016, .06, 0, (VIF, LILAS, ROSE), 'oreille' + n, .5, .8, k=.022))
        # les bras tiennent le cadran, les pieds pointent devant
        C.os('av' + n, (s * .17, .6, .03), 'torse'); C.os(f'av{n}2', (s * .26, .49, .1), 'av' + n); C.os(f'av{n}3', (s * .2, .44, .22), f'av{n}2')
        c += [F(cone((s * .16, .6, .03), (s * .265, .49, .1), .068, .055), VIF, 'av' + n, .04), F(cone((s * .265, .49, .1), (s * .2, .435, .215), .052, .045), VIF, f'av{n}2', .03)]
        for j in (-1, 0, 1): c.append(F(cone((s * .19, .435 + .032 * j, .235), (s * .15, .43 + .04 * j, .285), .025, .02), LILAS, f'av{n}3', .012))
        C.os('ar' + n, (s * .18, .2, .0), 'torse'); C.os(f'ar{n}2', (s * .23, .17, .14), 'ar' + n); C.os(f'ar{n}3', (s * .22, .08, .22), f'ar{n}2')
        c += [F(ell((s * .215, .19, .02), (.125, .165, .17)), peau_, 'ar' + n, .05), F(sol(ell((s * .235, .06, .24), (.085, .062, .13), (('y', s * -14),))), degrade(2, .1, .34, VIF, LILAS), f'ar{n}3', .04)]
        for j in (-1, 0, 1): c.append(F(sol(ell((s * (.25 + .052 * j), .036, .35 - .012 * abs(j)), (.031, .034, .042))), LILAS, f'ar{n}3', .012)); C.facettes.append((cone((s * (.253 + .054 * j), .03, .38), (s * (.257 + .057 * j), .018, .413), .015, .006), '#fff3da', f'ar{n}3', .006))
        # les ailes : quatre doigts et leur voile
        C.os('aile' + n, (s * .1, .68, -.13), 'torse')
        for a, l, w in ((74, .5, .085), (46, .56, .12), (18, .5, .12), (-10, .38, .1)): t = np.radians(a); d = (s * np.cos(t), np.sin(t), -.42); c.append(lame((s * .1, .67, -.13), d, (0, 0, 1), l, w, .014, .1, 0, (NUIT, VIF, ROSE, '#ffd2a0'), 'aile' + n, .6, .7, k=.02, nervure='#3b2088'))
        base = C.f
    volute(C, P, (.15, .115, .085, .066, .05, .034), degrade(0, 0, .62, NUIT, VIF, LILAS), suivre(P, ('torse', 'queue1', 'queue2', 'queue3', 'queue4')), .08, 20)
    # la crête : des sommets bleutés, la neige en haut
    for o, d, l, q, os_ in (((0, 1.12, .0), (0, 1, -.5), .15, .055, 'tete'), ((0, 1.03, -.09), (0, .7, -1), .17, .065, 'tete'), ((0, .87, -.07), (0, .5, -1), .16, .062, 'cou'), ((0, .72, -.11), (0, .5, -1), .2, .078, 'torse'), ((0, .54, -.18), (0, .45, -1), .23, .092, 'torse'), ((0, .35, -.26), (0, .5, -1), .2, .084, 'torse'), ((.13, .2, -.36), (.0, 1, -.6), .15, .06, 'queue1'), ((.31, .15, -.42), (.1, 1, -.5), .13, .052, 'queue1'), ((.47, .14, -.36), (.3, 1, -.2), .11, .044, 'queue2')):
        X = cristal(o, d, l, q, ('#6a5fd0', '#ffffff'), os_, 6, .8, None, .3); oo, dd = V(*o), U_(d); X.c = lambda p, oo=oo, dd=dd, l=l: (lambda t: hexa('#6a5ae0') * (1 - t) + hexa('#ffffff') * t)(np.clip((((p - oo) @ dd) / l - .3) * 9, 0, 1)[..., None]); X.bord = X.c; C.facettes.append(X)
    # le cadran
    o, n = V(0, .43, .275), U_((0, .06, 1)); C.facettes += [(extrude(oval2(0, 0, .135, .135), o, n, (0, 1, 0), .022), '#fff8ea', 'torse', .012), (tore(o + n * .012, .137, .02, (('x', 90 - 3.4),)), OR, 'torse', .009)]
    k = o + n * .024; C.lueurs.append((extrude(u2(*[seg2((np.sin(a) * .108, np.cos(a) * .108), (np.sin(a) * (.092 if i % 3 else .082), np.cos(a) * (.092 if i % 3 else .082)), .0045 if i % 3 else .0075) for i, a in enumerate(np.arange(12) * np.pi / 6)]), k, n, (0, 1, 0), .005), '#8a5cff', 'torse', .0055)); C.lueurs.append((extrude(u2(seg2((0, 0), (.04, .034), .0095), seg2((0, 0), (-.034, .072), .007), oval2(0, 0, .014, .014)), k, n, (0, 1, 0), .008), '#ff5fb0', 'torse', .0055))
    # le sablier : la lumière coule d'une ampoule à l'autre
    b, q = V(.565, .42, -.13), 'queue4'; C.lueurs.append((fondre([cone(b + V(0, .068, 0), b, .058, .008), cone(b - V(0, .068, 0), b, .058, .008)], .012), degrade(1, .3, .54, '#ffb52e', '#ffcf5e', '#fff4cf', '#cdefff'), q, .008))
    for y in (-.125, .125): C.facettes.append((extrude(oval2(0, 0, .083, .083), b + V(0, y, 0), (0, 1, 0), (0, 0, 1), .013, .008), OR, q, .01))
    for a in (0, 2.1, 4.2): x = V(np.sin(a) * .07, 0, np.cos(a) * .07); C.facettes.append((cone(b + x - V(0, .12, 0), b + x + V(0, .12, 0), .009, .009), '#d98f1f', q, .0075))
    # deux runes de lumière sur les flancs
    for s, n in S2: C.lueurs.append((pose(base, u2(seg2((0, -.045), (0, .045), .0065), seg2((0, .045), (.03, .015), .0065), seg2((0, .015), (.03, -.015), .0065)), (s * .33, .25, .02), (s, .1, .15), ep=.004, prof=.12), OR2, 'ar' + n, .006))
    C.yeux(.105, 1.03, .056, .062, ('#7a1f6a', '#ff6fb5', '#ffe0a8'), penche=-6, regard=.35, lourd=.46, coin=.12, peau='#9c74f0'); cernes(C, LILAS, .5); joues(C, .165, .945, .042, z=.2)
    sourcils(C, ((.045, 1.125), (.1, 1.125), (.155, 1.09)), (.01, .016, .007), '#34197c')
    C.bouche(.898, .05, -.42, .4)
    return C

@leger(.95, .013)
def esprit():
    """L'Esprit des Traditions (Vallée du Grand-Duché) : une flamme en robe de fête, écharpe aux couleurs du pays, qui veille sur la dernière lueur dans une lanterne en forme de tour"""
    C = Creature(1.35); NUIT, VIF, LILAS, ROSE, PALE = '#6a3fd0', '#9268f2', '#c3a2ff', '#ffc4e6', '#fff1dc'; RB = ('#ef3340', '#ffffff', '#19a5e6'); C.infos['couchee'] = {'av': [-.3, -.1], 'ar': [0, 0], 'pied': .8}
    C.os('torse', (0, .42, 0)); C.os('cou', (0, .68, .02), 'torse'); C.os('tete', (0, .73, .03), 'cou')
    Q = [(0, .4, 0), (0, .24, -.03), (.03, .12, -.12), (.15, .07, -.24), (.3, .1, -.27), (.35, .19, -.22), (.29, .25, -.17)]; C.os('queue1', Q[1], 'torse'); C.os('queue2', Q[3], 'queue1'); C.os('queue3', Q[4], 'queue2')
    c = C.chair; volute(C, Q, (.15, .12, .1, .068, .05, .034, .014), degrade(1, .05, .36, PALE, ROSE, LILAS, VIF), suivre(Q, ('torse', 'queue1', 'queue2', 'queue3')), .07, 18)
    buste = fondre([ell((0, .5, 0), (.165, .19, .14)), ell((0, .62, .01), (.145, .1, .12))], .08); c += [F(buste, VIF, 'torse', .06), F(cone((0, .64, .01), (0, .76, .03), .08, .09), LILAS, 'cou', .06)]
    # la jupe : deux rangs de langues de feu
    for j, (m, y, l, w, e) in enumerate(((10, .42, .34, .1, .62), (9, .44, .24, .085, .8))):
        for i in range(m): a = i * 2 * np.pi / m + j * .35; d = V(np.sin(a), 0, np.cos(a)); c.append(lame(d * V(.1, 0, .085) + V(0, y, 0), d * e + V(0, -1, 0), d, l, w, .024, .2 + .06 * j, .12, (VIF, LILAS, ROSE, PALE) if j == 0 else (NUIT, VIF, LILAS, ROSE), 'torse', .5, .75, k=.02))
    # la tête et sa chevelure de flammes
    c += [F(ell((0, .885, .03), (.215, .19, .185)), degrade(1, .72, 1.05, LILAS, VIF, NUIT), 'tete', .06), F(ell((0, .825, .07), (.19, .11, .145)), LILAS, 'tete', .07)]
    feu = (NUIT, VIF, LILAS, ROSE, PALE)
    for i, (x, z, H) in enumerate(((0, .0, ((.0, .16), (-.07, .3), (.03, .39), (.0, .47))), (-.1, .0, ((-.06, .13), (-.15, .21), (-.12, .33), (-.19, .41))), (.1, .0, ((.07, .15), (.17, .24), (.14, .37), (.22, .47))), (-.05, -.11, ((-.05, .12), (.0, .24), (-.08, .36), (-.05, .42))), (.07, -.11, ((.04, .12), (.12, .2), (.1, .32), (.15, .37))), (-.165, -.02, ((-.08, -.03), (-.14, -.01), (-.17, .05), (-.23, .07))), (.165, -.02, ((.08, -.02), (.15, .0), (.18, .07), (.25, .1))))):
        o = V(x, .99 - .75 * abs(x), z); C.os(f'meche{i + 1}', o, 'tete'); g = -.3 if i in (3, 4) else -.12; P = [o] + [V(x + a, o[1] + b, z + b * g) for a, b in H]; l = H[-1][1]; c.append(F(tube(P, (.115, .095, .066, .036, .008) if i < 5 else (.08, .068, .05, .028, .008), 16), degrade(1, o[1] + .04, o[1] + l, *feu), f'meche{i + 1}', .045))
    for x, l, t, k_ in ((-.07, .17, -.25, 2), (.0, .25, .12, 1), (.075, .2, .28, 3)): C.lueurs.append((lame((x, 1.03, .135), (x * 5, 1, .22), (0, -.2, 1), l, .044, .026, -.3, t, ('#ffffff',), None, .36, 1.2).f, degrade(1, 1.03, 1.25, '#ff8f6a', '#ffc65a', '#fff3b8'), f'meche{k_}', .008))
    for s, n in S2:
        for y, a, l in ((.84, -12, .13), (.79, -42, .12)): t = np.radians(a); c.append(lame((s * .16, y, .05), (s * np.cos(t), np.sin(t), -.2), (s * .4, .1, 1), l, .045, .034, .05, s * .3, (VIF, LILAS, ROSE), 'tete', .4, k=.025))
        H = [(s * .13, .62, .02), (s * .27, .53, .07), (s * .3, .55, .2)] if s > 0 else [(s * .13, .62, .02), (s * .245, .5, .08), (s * .1, .53, .185)]
        for k_, q, a in zip(('', '2', '3'), H, ('torse', 'av' + n, f'av{n}2')): C.os('av' + n + k_, q, a)
        c += [F(cone(H[0], H[1], .058, .05), degrade(0, -.25, .25, LILAS, VIF, LILAS), 'av' + n, .035), F(cone(H[1], H[2], .062, .04), LILAS, f'av{n}2', .022), F(ell(V(*H[2]) + V(0, .0, .015), (.045, .04, .042)), PALE, f'av{n}3', .02)]
    # l'écharpe : rouge, blanc, bleu clair, et sa cocarde
    n = U_((.62, 1, 0)); g = lambda p: p @ n - V(0, .55, 0) @ n; C.facettes.append((tenir(coque(buste, .012, .012), lambda p: np.abs(g(p)) - .057), lambda p: (lambda t: hexa(RB[1]) + (hexa(RB[0]) - hexa(RB[1])) * np.clip((t - .019) / .004 + .5, 0, 1) + (hexa(RB[2]) - hexa(RB[1])) * np.clip((-t - .019) / .004 + .5, 0, 1))(g(p)[:, None]), 'torse', .0065))
    r = V(.128, .455, .125); C.os('meche8', r, 'torse')
    for x, l in ((-.02, .25), (.035, .22)): d = U_((x * 6 + .15, -1, .42)); C.facettes.append((lame(r, d, (0, 0, 1), l, .036, .01, -.15, 0, ('#ffffff',), 'meche8', .6, .25).f, lambda p, d=d, r=r: (lambda t: np.where(t > .011, hexa(RB[2]), np.where(t > -.011, hexa(RB[1]), hexa(RB[0]))))((p - r) @ U_(np.cross((0, 0, 1), d))[:, None]), 'meche8', .0075))
    for q, z in ((.056, 0), (.037, .012), (.018, .022)): C.facettes.append((ell(r + V(.012, 0, .02 + z), (q, q, .012)), RB[{.056: 0, .037: 1, .018: 2}[q]], 'torse', .0075))
    # la lanterne : une petite tour de la vallée, avec la dernière lueur dedans
    b, q = V(.315, .34, .24), 'avD3'; C.facettes += [(lambda p: tore(b + V(0, .175, 0), .032, .008, (('x', 90),))(p), OR, q, .007), (cone(b + V(0, .075, 0), b + V(0, .15, 0), .095, .008), degrade(1, .39, .5, '#3a4a86', '#6f86cf'), q, .01), (extrude(oval2(0, 0, .092, .092), b + V(0, .065, 0), (0, 1, 0), (0, 0, 1), .011), '#efe2c8', q, .0095), (extrude(oval2(0, 0, .09, .09), b + V(0, -.095, 0), (0, 1, 0), (0, 0, 1), .017), '#d9c39a', q, .0095)]
    for i in range(6): a = i * np.pi / 3 + .52; x = V(np.sin(a) * .074, 0, np.cos(a) * .074); C.facettes.append((cone(b + x - V(0, .085, 0), b + x + V(0, .06, 0), .0105, .0105), '#efe2c8', q, .0085))
    C.lueurs.append((fondre([ell(b + V(0, -.03, 0), (.046, .044, .046)), cone(b + V(0, -.02, 0), b + V(.008, .048, 0), .034, .004)], .02), degrade(1, .26, .4, '#ff8a2b', '#ffd34d', '#fff8d8'), q, .008))
    C.yeux(.095, .885, .06, .072, ('#a03a10', '#ff9a3c', '#fff0a0'), penche=-12, regard=.35, lourd=.22, coin=.1, peau='#a681f6'); cernes(C, ROSE, .45); joues(C, .15, .8, .05, '#ff7fb0', z=.2)
    sourcils(C, ((.04, 1.0), (.09, .992), (.145, .95)), (.009, .014, .006), '#4a2399')
    C.bouche(.772, .036, -.6, .5)
    return C

def piece2(a, r=.006):                         # une pièce de puzzle de demi-côté a : deux tenons, deux creux
    t = .36 * a; e = a + t * .55
    def f(x, y): d = np.maximum(np.abs(x), np.abs(y)) - a; d = np.minimum(d, np.minimum(np.hypot(x, y - e) - t, np.hypot(x - e, y) - t)); return np.maximum(d, -np.minimum(np.hypot(x, y + a - t * .55) - t, np.hypot(x + a - t * .55, y) - t)) - r
    return f
def roche(f, c, r, graine=1, n=16, a=.7):      # le champ f taillé à grands éclats, comme un bloc de pierre
    R = np.random.default_rng(graine); D = []
    while len(D) < n:
        d = U_(R.normal(size=3))
        if np.sort(np.abs(d))[1] > .34: D.append((d, (a + .16 * R.random()) * (np.abs(d) @ V(*r))))
    c = V(*c)
    def g(p):
        q = f(p)
        for d, h in D: q = -smin(-q, -((p - c) @ d - h), .008)
        return q + .0035 * np.sin(p[..., 0] * 31 + 1) * np.sin(p[..., 1] * 27) * np.sin(p[..., 2] * 29 + 2)
    return g
def bloc(c, r, a, rot=(), g=1, t=.72): return roche(boite(c, r, a, rot), c, r, g, a=t)
@leger(1.25, .0146)
def gardien():
    """Le Gardien des Énigmes (Jardin des Éclats) : un colosse de pierre fleuri, une crosse de fougère en point d'interrogation, et la pièce qui manque à son cœur au creux de la main"""
    C = Creature(1.35); OMB, PIERRE, CLAIR = '#3b3a9c', '#5f62d6', '#969cf6'; MOU, MOU2, FEU = '#3f9f4d', '#7bd36a', '#b9f08a'; C.infos['couchee'] = {'av': [-1.2, -.1], 'ar': [-1.35, .2], 'pied': .2}
    C.os('torse', (0, .46, 0)); C.os('cou', (0, .8, .04), 'torse'); C.os('tete', (0, .84, .06), 'cou')
    c = C.chair; st = lambda a, b: degrade(1, a, b, OMB, PIERRE, CLAIR); A = .078; trou = extrude(piece2(A, .008), (-.0, .53, .3), (0, 0, 1), (0, 1, 0), .13)
    c += [F(moins(fondre([bloc((0, .62, .0), (.33, .2, .215), .05, (), 3), bloc((0, .4, .0), (.24, .14, .19), .05, (), 5)], .03), trou, .012), st(.28, .8), 'torse', .012), F(bloc((0, .97, .06), (.25, .165, .2), .07, (), 11, .76), st(.8, 1.12), 'tete', .012), F(boite((0, .865, .1), (.19, .055, .17), .05), CLAIR, 'tete', .02)]
    c.append(F(boite((0, .955, .275), (.035, .035, .03), .022), CLAIR, 'tete', .02))
    for s, n in S2:
        for k_, q, a in zip(('', '2', '3'), ((s * .34, .74, 0), (s * .45, .52, .02), (s * .45, .28, .08)), ('torse', 'av' + n, f'av{n}2')): C.os('av' + n + k_, q, a)
        c += [F(bloc((s * .4, .745, 0), (.15, .13, .15), .05, (('z', s * -12),), 21 + s, .66), st(.62, .86), 'av' + n, .012), F(cone((s * .43, .66, .01), (s * .45, .52, .02), .07, .07), OMB, 'av' + n, .02), F(bloc((s * .46, .385, .055), (.125, .16, .135), .05, (('z', s * 4), ('x', 8)), 31 + s, .7), st(.2, .54), f'av{n}2', .014)]
        c.append(F(boite((s * .45, .195, .12), (.085, .06, .08), .045), CLAIR, f'av{n}3', .02)); c += [F(cone((s * (.395 + .055 * i), .19, .19), (s * (.4 + .052 * i), .135, .215), .031, .029), CLAIR, f'av{n}3', .008) for i in range(3)]; c.append(F(cone((s * .36, .22, .13), (s * .34, .17, .18), .032, .028), CLAIR, f'av{n}3', .01))
        for k_, q, a in zip(('', '2', '3'), ((s * .14, .3, 0), (s * .15, .18, .02), (s * .15, .08, .02)), ('torse', 'ar' + n, f'ar{n}2')): C.os('ar' + n + k_, q, a)
        c += [F(bloc((s * .145, .2, .01), (.095, .1, .105), .04, (), 41 + s), st(.05, .32), 'ar' + n, .014), F(sol(boite((s * .155, .055, .055), (.11, .062, .145), .05)), st(-.05, .14), f'ar{n}3', .014)]
        # la mousse des épaules, qui retombe
        for x, y, z, q in ((.39, .855, .0, .085), (.33, .845, .06, .06), (.45, .835, -.05, .065), (.47, .81, .05, .058), (.36, .84, -.08, .06), (.4, .79, .115, .042), (.5, .755, .0, .04)): c.append(F(ell((s * x, y, z), (q, q * .55, q)), degrade(1, .74, .9, MOU, MOU2, FEU), 'av' + n, .025))
        c += [F(ell((s * .15, .115, .17), (.05, .022, .04)), MOU2, f'ar{n}3', .02), F(ell((s * .5, .5, .1), (.045, .03, .05)), MOU2, f'av{n}2', .02)]
    for x, y, z, q in ((0, 1.13, .04, .11), (-.12, 1.115, .06, .085), (.13, 1.11, .03, .09), (.02, 1.115, .15, .08), (-.05, 1.1, -.08, .09), (.2, 1.06, .08, .05), (-.2, 1.05, .02, .055), (-.09, 1.085, .19, .05)): c.append(F(ell((x, y, z), (q, q * .5, q)), degrade(1, 1.02, 1.18, MOU, MOU2, FEU), 'tete', .03))
    # le lierre : une écharpe de feuilles en travers du torse et des guirlandes aux bras, une barbe de mousse
    for x in (-.15, -.1, -.05, 0, .05, .1, .15): c.append(F(ell((x, .84 - .035 * np.cos(x * 9), .235 - x * x), (.04, .055, .032)), degrade(1, .77, .88, MOU, MOU2), 'tete', .02))
    corps = lambda p: np.min([f_.f(p) for f_ in c if f_.os == 'torse'], 0)
    def feuille(o, d, l, os_, f_=corps, k_=0): q, m = surface(f_, o, d); t = np.sin(k_ * 2.4) * .8; C.facettes.append(lame(q + m * .004, V(t, -1, 0) - m * (V(t, -1, 0) @ m) + m * .3, m, l, l * .36, .007, -.12, 0, (MOU, MOU2, FEU) if k_ % 2 else ('#2f8a45', '#5fbf5c', MOU2), os_, .4, .8, nervure='#d6f7b0'))
    for i, a in enumerate(np.linspace(0, 2 * np.pi, 22)[:-1]): feuille((np.sin(a) * .9, .385 + .022 * np.sin(a * 3), np.cos(a) * .9), (-np.sin(a), 0, -np.cos(a)), .11 + .02 * (i % 3), 'torse', k_=i)
    for s, n in S2:
        for i in range(6): a = i * 1.05; feuille((s * .455 + np.sin(a) * .5, .485 - i * .013, .05 + np.cos(a) * .5), (-np.sin(a), 0, -np.cos(a)), .085, f'av{n}2', c[[k for k, f_ in enumerate(c) if f_.os == f'av{n}2'][0]].f, i)
    # la fougère : une crosse, donc un point d'interrogation ; dessous, le bourgeon qui luit fait le point
    C.os('meche1', (0, 1.16, .03), 'tete'); C.os('meche2', (.05, 1.28, .03), 'meche1'); P = [(x * .9, 1.215 + (y - 1.23) * .82, .04) for x, y in ((0, 1.23), (.005, 1.27), (.05, 1.315), (.09, 1.36), (.09, 1.42), (.04, 1.465), (-.03, 1.455), (-.06, 1.4), (-.03, 1.365))]; C.facettes.append((tube(P, (.02, .024, .026, .026, .024, .022, .02, .018, .021), 26), degrade(1, 1.21, 1.41, MOU, MOU2, FEU), 'meche2', .009))
    for i in (1, 2, 3, 4, 5, 6): d = U_(V(*P[i]) - V(.018, 1.355, .04)); C.facettes.append(lame(P[i], d + V(.1, .1, .1), (0, 0, 1), .06, .02, .008, 0, 0, (MOU2, FEU), 'meche2', .5))
    C.lueurs.append((boule((.0, 1.185, .06), .026), '#fff0a0', 'meche1', .007))
    fleur(C, (-.17, 1.125, .15), (-.4, .8, .7), .065, ('#ff5fae', '#ff9ed0', '#ffe3f2'), 'tete'); fleur(C, (.415, .87, .085), (.3, .8, .7), .07, ('#ff5fae', '#ff9ed0', '#ffe3f2'), 'avD'); fleur(C, (.33, .895, .02), (.0, 1, .5), .045, ('#ffffff', '#ffe9f6'), 'avD'); fleur(C, (-.43, .865, .06), (-.4, .8, .6), .055, ('#ffffff', '#ffe9f6'), 'avG')
    # le creux du cœur, où veille une lumière ; la pièce verte dans la main
    C.lueurs.append((extrude(piece2(A - .006, .006), (0, .53, .175), (0, 0, 1), (0, 1, 0), .006), degrade(1, .44, .66, '#5fd8ff', '#c9fff0'), 'torse', .0095))
    k = V(-.4, .19, .275); C.facettes.append((extrude(piece2(.062, .006), k, (-.25, .25, 1), (.25, 1, 0), .02, .008), degrade(1, .1, .28, '#2fae5a', '#7ee07f'), 'avG3', .009))
    # les joints de puzzle qui luisent dans la pierre
    base = C.f; J = lambda l: u2(ligne2([(-l, 0), (-.03, 0)] + [(np.sin(a) * .024, .03 - np.cos(a) * .024) for a in np.linspace(-.7, -5.6, 9)][::1] + [(.03, 0), (l, 0)], .0055))
    for s, n in S2: C.lueurs.append((pose(base, J(.07), (s * .5, .315, .08), (s * .5, 0, 1), ep=.003, prof=.16), '#8fe6ff', f'av{n}2', .0065))
    C.lueurs.append((pose(base, J(.17), (0, .93, -.12), (0, 0, -1), ep=.003, prof=.16), '#8fe6ff', 'tete', .0065)); C.lueurs.append((pose(base, J(.24), (0, .56, -.2), (0, 0, -1), ep=.003, prof=.16), '#8fe6ff', 'torse', .0065))
    C.yeux(.105, .985, .056, .064, ('#0f7a5a', '#3fdc9a', '#f0ffb0'), penche=-9, regard=.6, lourd=.26, coin=.08, peau='#7f85ea'); cernes(C, '#b4b9ff', .5); joues(C, .165, .91, .045, z=.26)
    sourcils(C, ((.04, 1.068), (.1, 1.072), (.16, 1.04)), (.012, .018, .009), MOU, sort=.01)
    C.bouche(.888, .042, -.5, .5)
    return C

@leger(1.26, .0155)
def maitre():
    """Le Maître des Astres (Observatoire) : un vieux hibou au plumage de nuit, monocle d'or, ceinture d'anneaux, des constellations dans les ailes"""
    C = Creature(1.35); NUIT, BLEU, VIF, LILAS, PALE = '#221f6b', '#3d36b4', '#6a5cea', '#b3a8ff', '#efeaff'; C.infos['couchee'] = {'ar': [-.2, .2], 'pied': .5}
    C.os('torse', (0, .44, 0)); C.os('cou', (0, .76, .02), 'torse'); C.os('tete', (0, .8, .04), 'cou'); C.os('queue1', (0, .24, -.22), 'torse')
    c = C.chair; plum = degrade(1, .1, 1.1, VIF, BLEU, BLEU, NUIT); c += [F(ell((0, .43, -.01), (.3, .33, .255)), plum, 'torse', .1), F(ell((0, .62, .0), (.245, .22, .2)), plum, 'torse', .1), F(ell((0, .95, .04), (.285, .225, .22)), degrade(1, .75, 1.15, VIF, BLEU, NUIT), 'tete', .08)]
    # le poitrail en écailles de plumes
    for j, (y, m, z) in enumerate(((.7, 3, 0), (.62, 4, 0), (.53, 5, 0), (.44, 6, 0), (.35, 5, 0))):
        for i in range(m): x = (i - (m - 1) / 2) * .082; q = surface(fondre([ell((0, .43, -.01), (.3, .33, .255)), ell((0, .62, .0), (.245, .22, .2))], .1), (x, y, 1), (0, 0, -1))[0]; c.append(lame(q - V(0, 0, .008), (x * .9, -1, .3 - .75 * (.66 - y)), (x * 3, .15, 1), .15, .053, .02, -.05, 0, (VIF, LILAS, PALE) if j % 2 else (LILAS, PALE, '#ffffff'), 'torse', .62, .5, k=.01))
    # le visage : deux disques de plumes, le bec, les aigrettes et leurs étoiles
    for s, n in S2:
        c.append(F(ell((s * .118, .955, .17), (.135, .14, .085)), lambda p, s=s: couleur(degrade(0, .05, .14, '#8d80f4', LILAS, PALE), np.stack([np.hypot(p[:, 0] - s * .118, p[:, 1] - .955)] * 3, 1)), 'tete', .016))
        C.os('oreille' + n, (s * .17, 1.1, .02), 'tete'); d = U_((s * .75, 1, -.05)); c += [lame((s * .15, 1.08, .03), d, (0, 0, 1), .31, .075, .03, 0, 0, (NUIT, BLEU, VIF), 'oreille' + n, .32, k=.04), lame((s * .12, 1.09, .05), d + V(s * -.22, 0, 0), (0, 0, 1), .2, .05, .026, 0, 0, (BLEU, VIF), 'oreille' + n, .35, k=.03)]
        C.lueurs.append((extrude(etoile2(.05, 5, .5, .008), V(s * .15, 1.08, .03) + d * .325, (0, 0, 1), (s * .2, 1, 0), .013), '#ffe27a', 'oreille' + n, .0075))
        for y, a, l in ((.86, -18, .13), (.81, -42, .12)): t = np.radians(a); c.append(lame((s * .215, y, .08), (s * np.cos(t), np.sin(t), -.2), (s * .5, .1, 1), l, .05, .034, .05, s * .15, (VIF, LILAS), 'tete', .4, k=.025))
        # les sourcils du vieux maître : de longues plumes blanches
        Q = [(s * .035, 1.06, .262), (s * .11, 1.115, .25), (s * .21, 1.105, .205), (s * .3, 1.035, .14), (s * .345, .95, .1)]; detendre(C, n, s, Q[:3], 'tete', 14., .02, .012); C.facettes.append((tube(Q, (.016, .026, .025, .018, .006), 14), degrade(1, .95, 1.1, LILAS, '#ffffff'), 'sourcil' + n, .009))
        # les ailes, posées comme une cape
        C.os('aile' + n, (s * .24, .7, -.02), 'torse'); c.append(F(ell((s * .27, .64, -.01), (.085, .13, .13)), NUIT, 'aile' + n, .05))
        for i, (z, a, l) in enumerate(((.13, .3, .4), (.06, .42, .47), (-.02, .48, .52), (-.1, .42, .54), (-.18, .28, .53))): c.append(lame((s * .275, .7, z * .8), (s * a, -1, z * 1.1), (s, .3, z * 2), l, .1, .02, -.14, 0, (NUIT, BLEU, VIF, LILAS), 'aile' + n, .66, .5, k=.012))
        for k_, q, a in zip(('', '2', '3'), ((s * .12, .2, .03), (s * .125, .12, .05), (s * .125, .06, .06)), ('torse', 'ar' + n, f'ar{n}2')): C.os('ar' + n + k_, q, a)
        c.append(F(cone((s * .12, .2, .03), (s * .125, .085, .05), .085, .055), degrade(1, .06, .2, LILAS, VIF), 'ar' + n, .04))
        for j in (-1, 0, 1): c.append(F(sol(tube([(s * .125, .06, .06), (s * (.125 + .05 * j), .055, .14), (s * (.125 + .075 * j), .02, .2 - .015 * abs(j))], (.034, .03, .02), 6)), degrade(2, .06, .2, OR, OR2), f'ar{n}3', .01))
    for i, x in enumerate((-.12, -.06, 0, .06, .12)): c.append(lame((x * .6, .26, -.2), (x * 2.4, -.5, -1), (0, 1, -.3), .3 - abs(x) * .5, .055, .02, .1, 0, (NUIT, BLEU, VIF, LILAS), 'queue1', .65, .5, k=.012))
    C.facettes.append((fondre([cone((0, .945, .25), (0, .9, .315), .036, .026), cone((0, .9, .315), (0, .858, .305), .026, .009)], .02), degrade(1, .85, .97, OR2, OR, '#e09a1e'), 'tete', .009))
    # le monocle et sa chaînette ; l'anneau
    o, n = surface(C.f, (.118, .955, 1), (0, 0, -1)); C.facettes += [(tore(o + V(0, 0, .02), .098, .0125, (('x', 90),)), OR, 'tete', .0085)] + [(boule(q, .0085), OR2, 'tete', .008) for q in [surface(C.f, (.118 + .098 * np.cos(.5) + .035 * t - .0 * t, .955 - .055 - .15 * t + .06 * t * t, 1), (0, 0, -1))[0] + V(0, 0, .008) for t in np.linspace(0, 1, 8)]]
    def anneau(a, b, ep): 
        def f(p): q = tourne(tourne(p - V(0, .4, 0), 'z', 11), 'x', 15); r = np.hypot(q[..., 0], q[..., 2]); return -smin(-(np.abs(r - (a + b) / 2) - (b - a) / 2), -(np.abs(q[..., 1]) - ep), .012)
        return f
    C.facettes.append((anneau(.565, .655, .012), lambda p: couleur(degrade(0, .565, .655, '#e8a93a', OR2, '#ffc9a0'), np.stack([np.hypot(p[:, 0], p[:, 2])] * 3, 1)), 'torse', .0125)); C.lueurs.append((anneau(.672, .69, .009), '#a9e6ff', 'torse', .0095)); C.lueurs.append((anneau(.603, .612, .0155), '#fff6d0', 'torse', .0105))
    # les constellations : sur les ailes et la nuque
    base = C.f
    def ciel(pts, o, n, q): f = u2(*[dep2(etoile2(r, 4, .42, .002), x, y) for x, y, r in pts], *[seg2(pts[i][:2], pts[i + 1][:2], .0022) for i in range(len(pts) - 1)]); C.lueurs.append((pose(base, f, o, n, ep=.004, prof=.2), '#fff2b8', q, .0065))
    for s, n in S2: ciel([(-.07, .1, .022), (-.02, .04, .016), (.045, .055, .02), (.06, -.03, .015), (.01, -.09, .021)], (s * .42, .5, -.02), (s, .15, 0), 'aile' + n)
    ciel([(-.12, .04, .022), (-.06, -.02, .016), (.0, .02, .024), (.07, -.01, .016), (.12, .06, .021)], (0, 1.0, -.2), (0, .1, -1), 'tete'); ciel([(-.06, .13, .02), (.02, .08, .024), (-.03, .0, .017), (.05, -.07, .021)], (0, .6, -.24), (0, .1, -1), 'torse')
    # trois petits astres en promenade
    C.infos['orbite'], C.infos['faces'] = [0, .66, 0], ['orbite3']
    for i, (y, r) in enumerate(((.66, .052), (.6, .036), (.7, .042))):
        a = i * 2 * np.pi / 3 + .9; o = V(np.sin(a) * .62, y, np.cos(a) * .62); q = f'orbite{i + 1}'; C.os(q, o)
        if i == 0: C.facettes += [(boule(o, r), lambda p, o=o: np.where(np.sin((p[:, 1:2] - o[1]) * 130) > .2, hexa('#ff9ed4'), hexa('#ff6fae')), q, .009)]
        elif i == 1: C.lueurs.append((boule(o, r), '#8fe6ff', q, .009))
        else: C.lueurs.append((extrude(etoile2(r * 1.25, 5, .52, .008), o, (0, 0, 1), (0, 1, 0), .014), '#ffe27a', q, .008))
    C.yeux(.118, .955, .078, .084, ('#8a4a08', '#ffb52e', '#fff3a8'), penche=-6, regard=.55, lourd=.3, coin=.04, peau='#8d80f4'); joues(C, .2, .85, .04, z=.2)
    C.bouche(.818, .034, -.5, .5)
    return C
