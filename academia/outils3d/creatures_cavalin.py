"""Cavalin (la stratégie, ivoire, nuit et or) : un poulain aux longues pattes, la crinière taillée en marches, un damier discret sur la croupe."""
from creatures import *
IVOIRE, OMBRE, NUIT, NUIT2, OR, OR2 = '#f8efdc', '#dcc7a2', '#2b2d4a', '#4a5290', '#d9a930', '#ffe89a'
def cavalin1():
    C = Creature(1.12); C.pas = .0108
    C.os('torse', (0, .5, -.02)); C.os('cou', (0, .56, .13), 'torse'); C.os('tete', (0, .74, .2), 'cou')
    for s, n in S2:
        C.os('oreille' + n, (s * .085, .97, .15), 'tete')
        C.os('av' + n, (s * .085, .48, .13), 'torse'); C.os(f'av{n}2', (s * .09, .29, .125), 'av' + n); C.os(f'av{n}3', (s * .092, .11, .125), f'av{n}2')
        C.os('ar' + n, (s * .085, .48, -.17), 'torse'); C.os(f'ar{n}2', (s * .105, .31, -.13), 'ar' + n); C.os(f'ar{n}3', (s * .1, .15, -.22), f'ar{n}2')
    C.os('queue1', (0, .57, -.26), 'torse'); C.os('queue2', (0, .5, -.4), 'queue1'); C.os('meche1', (0, .9, .1), 'tete')
    robe = degrade(1, .36, .62, '#ecdcbd', IVOIRE, '#fffaf0'); c = C.chair
    c += [F(ell((0, .505, .1), (.108, .118, .12)), robe, 'torse'), F(ell((0, .505, -.04), (.1, .1, .16)), robe, 'torse', .09), F(ell((0, .515, -.16), (.112, .115, .115)), robe, 'torse', .08), F(cone((0, .55, .12), (0, .74, .185), .088, .08), IVOIRE, 'cou', .08)]
    crane = degrade(1, .66, .98, '#f3e4c8', IVOIRE, '#fffaf0')
    c += [F(ell((0, .845, .19), (.158, .15, .155)), crane, 'tete', .06), F(ell((0, .785, .225), (.142, .1, .13)), crane, 'tete', .07), F(cone((0, .78, .27), (0, .728, .385), .092, .07), crane, 'tete', .06), F(ell((0, .72, .405), (.076, .058, .056)), '#e8cfae', 'tete', .04)]
    c.append(F(miroir(ell((.03, .738, .455), (.0105, .008, .006))), '#8a6a55', 'tete', .004))
    for s, n in S2:
        c += [lame((s * .085, .955, .15), (s * .42, 1, -.12), (s * .35, 0, 1), .2, .054, .024, .1, 0, (IVOIRE, IVOIRE, OMBRE), 'oreille' + n, .42, .8, k=.02, creux=.12, dedans='#f2b8a0')]
        jb = degrade(1, .1, .42, '#fffaf0', IVOIRE)
        for nom, P, r in (('av' + n, ((.08, .49, .12), (.088, .29, .12), (.09, .115, .125), (.092, .03, .14)), (.07, .038, .03)), ('ar' + n, ((.08, .49, -.15), (.103, .32, -.12), (.098, .155, -.215), (.1, .03, -.185)), (.092, .05, .029))):
            a, b, d, e = [V(s * q[0], q[1], q[2]) for q in P]; c += [F(cone(a, b, r[0], r[1]), jb, nom, .05), F(boule(b, r[1] * 1.06), jb, nom + '2', .03), F(cone(b, d, r[1], r[2]), jb, nom + '2', .03), F(cone(d, (e[0], .07, e[2] - .005), r[2], .034), jb, nom + '3', .03)]
            sab = et(cone((e[0], .085, e[2] - .012), (e[0], .0, e[2] + .006), .036, .056), lambda p: -p[..., 1], .01); c.append(F(lambda p, sab=sab: np.maximum(sab(p), p[..., 1] - .066), degrade(1, .0, .066, NUIT, NUIT, NUIT2), nom + '3', .004))
            for t in (-.9, 0, .9): c.append(lame((e[0] + np.sin(t) * .024, .115, e[2] - .012 + np.cos(t) * -.02), (np.sin(t) * .5, -1, -np.cos(t) * .45), (np.sin(t), .2, -np.cos(t)), .075, .021, .016, .15, 0, (IVOIRE, '#fffaf0'), nom + '3', k=.012))      # les fanons
    # la crinière en marches : de larges mèches plates qui se couvrent comme des tuiles, chacune au bout d'or
    A = [((0, .985, .16), (0, .28, -1), (0, 1, .1), .2, 'tete'), ((0, .975, .08), (0, -.3, -1), (0, 1, -.35), .22, 'tete'), ((0, .9, .03), (0, -.8, -.75), (0, .5, -1), .23, 'tete'), ((0, .81, .035), (0, -1, -.45), (0, .3, -1), .22, 'cou'), ((0, .72, .035), (0, -1, -.55), (0, .3, -1), .21, 'cou'), ((0, .65, .02), (0, -1, -.95), (0, .4, -1), .18, 'cou')]
    for o, d, h, l, j in A:
        for x in (-1, 1, 0): c.append(lame((x * .035, o[1] + .02 - (.014 if x else 0), o[2] + .045), (x * .5, d[1], d[2] - .12), (x * .7, h[1], h[2]), (l + .04) * (1 if x else 1.08), .078, .042, .2, 0, (NUIT, NUIT, NUIT2, NUIT2, '#6472bd', OR), j, .42, 1.0, k=.016))
    for x, l, dx in ((-.03, .19, -.2), (.034, .17, .28), (0, .15, 0)): c.append(lame((x, 1.0, .2), (dx, -.1, 1), (0, 1, .2), l, .044, .026, -.42, 0, (NUIT2, NUIT), 'meche1', .4, k=.012))
    qf = lambda p: (lambda t: [('queue1', 1 - t), ('queue2', t)])(doux((-.32 - p[:, 2]) / .12)); c.append(F(tube([(0, .575, -.25), (0, .6, -.34), (0, .53, -.42)], [.034, .044, .05]), NUIT, qf, .02))
    c += [lame((x, .565 - .02 * i, -.4), (x * 3.4, -1, -.55 + .25 * i), (x, .3, -1), l, .052, .036, .22, 0, (NUIT, NUIT2, NUIT2, OR), 'queue2', .5, .8, k=.012) for i, (x, l) in enumerate(((0, .33), (-.034, .28), (.034, .28)))]
    # le damier, peint sur la croupe et fondu vers le flanc
    def damier(p, n): u, v = p[:, 2] / .042 + 50, p[:, 1] / .042 + 50.35; e = np.minimum(np.minimum(u % 1, 1 - u % 1), np.minimum(v % 1, 1 - v % 1)); return .62 * ((np.floor(u) + np.floor(v)) % 2 > .5) * doux(e * 9) * doux((-.1 - p[:, 2]) / .1) * doux((p[:, 1] - .43) / .06) * (p[:, 1] < .64) * doux((p[:, 2] + .275) / .02) * doux((np.abs(p[:, 0]) - .02) / .03)
    C.peint.append((damier, '#c79a45'))
    base = C.f; los = lambda x, y: (np.abs(x) / .02 + np.abs(y) / .034 - 1) * .017; C.lueurs.append((pose(base, los, (0, .895, .35), (0, .25, 1), ep=.005, prof=.12), '#ffc53d', 'tete', .0045))
    # un anneau d'or au-dessus de chaque sabot
    for s, n in S2: C.lueurs += [(tore((s * .092, .07, .129), .038, .0085, (('x', 10),)), '#ffc53d', f'av{n}3', .006), (tore((s * .1, .07, -.196), .038, .0085, (('x', 10),)), '#ffc53d', f'ar{n}3', .006)]
    C.infos['couchee'] = {'av': [-1.6, 3.04], 'ar': [-1.14, 2.48], 'pied': 0}      # un cheval replie ses pattes sous lui
    C.yeux(.092, .835, .054, .07, ('#2b3a8c', '#4f7be0', '#a8e0ff'), penche=5, regard=.35, peau='#efe0c4')
    C.bouche(.692, .036, .4, .5, base=lambda p: np.where(p[..., 2] < .39, 1., base(p)))      # sans quoi elle s'imprime aussi sur l'encolure
    return C

# ---------- les grands ----------
from creatures_leiwchen import Cordon, Petale, devant, poser
BLANC, SABLE = '#fffdf6', '#efdfc2'
def champ(l):                                  # le champ d'une partie de la chair, pour y poser une pièce sans payer tout le reste
    def f(p):
        d = l[0].f(p)
        for x in l[1:]: d = smin(d, x.f(p), x.k)
        return d
    return f
def jambe(s, n, nom, P, r, jb, corne, k=.05):
    """une jambe de cheval : cuisse, canon, paturon et sabot. P : hanche, genou, boulet, sabot ; r : grosseurs aux trois premiers"""
    a, b, d, e = [V(s * q[0], q[1], q[2]) for q in P]; h = e[1] * 2; sab = et(cone((e[0], h + .03, e[2] - .014), (e[0], 0, e[2] + .008), r[2] + .004, r[2] + .029), lambda p: -p[..., 1], .01)
    return [F(cone(a, b, r[0], r[1]), jb, nom + n, k), F(boule(b, r[1] * 1.07), jb, nom + n + '2', .03), F(cone(b, d, r[1], r[2]), jb, nom + n + '2', .03), F(boule(d, r[2] * 1.14), jb, nom + n + '2', .02), F(cone(d, (e[0], h, e[2] - .006), r[2], r[2] + .004), jb, nom + n + '3', .03), F(lambda p: np.maximum(sab(p), p[..., 1] - h), corne, nom + n + '3', .004)]
def fanons(s, n, nom, P, l, cs, N=5):          # les longs poils au-dessus du sabot
    d, e = [V(s * q[0], q[1], q[2]) for q in P[2:]]; return [Petale((e[0] + np.sin(t) * .02, d[1] - .012, d[2] - np.cos(t) * .018), (np.sin(t) * .55, -1, -np.cos(t) * .6), (np.sin(t), .3, -np.cos(t)), l * (1 - .2 * abs(t)), .024, .012, .12, 0, cs, nom + n + '3', nt=6, nu=6) for t in np.linspace(-1.7, 1.7, N)]
def contour(f2, n=44):                         # le bord du tracé f2, suivi tout autour de son milieu
    a = np.arange(n) * 2 * np.pi / n; u, v = np.cos(a), np.sin(a); lo, hi = np.zeros(n), np.full(n, .3)
    for _ in range(26): m = (lo + hi) / 2; d = f2(u * m, v * m) < 0; lo, hi = np.where(d, m, lo), np.where(d, hi, m)
    return u * lo, v * lo
def plaque(C, base, f2, o, n, os, c=BLANC, ep=.013, bord=.0085, pas=.013, n_=44, prof=.1):
    """une pièce d'armure : le tracé f2 bombé sur la chair, et son liseré d'or"""
    C.facettes.append((pose(base, f2, o, n, ep=ep, prof=prof), c, os, pas)); n = U_(n); h = V(0, 1, 0); h = U_(h - (h @ n) * n); w = np.cross(h, n); x, y = contour(f2, n_); P = V(*o) + n * .09 + x[:, None] * w + y[:, None] * h; P, N = poser(lambda p: base(p) - ep * .8, P, -n); C.facettes.append(Cordon(P, bord, OR, os, N, True))
def etoile(p, n, r, os, c='#ffe89a', deg=0.):  # une petite étoile à quatre branches, posée sur une mèche
    u, w, n = repere(n); p = V(*p) + n * .004; a = np.arange(8) * np.pi / 4 + np.radians(deg); return Facettes([[p + (u * np.cos(x) + w * np.sin(x)) * r * (1 if i % 2 == 0 else .36) for i, x in enumerate(a)]], c, os, p - n, None, .5, .002)
def tour2(x, y):                               # la tour des échecs
    r = lambda a, b, h, k: np.maximum(np.abs(x - a) - h, np.abs(y - b) - k); return np.min([r(0, -.034, .028, .007), np.maximum(np.abs(x) - .015 - .15 * np.clip(-y - .005, 0, 1), np.abs(y + .004) - .026), r(0, .021, .027, .007), r(-.0215, .034, .0055, .009), r(0, .034, .0055, .009), r(.0215, .034, .0055, .009)], 0)

def cavalin2():
    """le destrier : encolure arquée, crinière dressée en cimier, armure d'ivoire et d'or, housse de nuit en damier"""
    C = Creature(1.2); C.pas = .0122
    C.os('torse', (0, .62, -.02)); C.os('cou', (0, .7, .19), 'torse'); C.os('tete', (0, .9, .31), 'cou')
    AV = ((.082, .6, .16), (.088, .37, .16), (.09, .13, .165), (.092, .034, .185)); AR = ((.085, .61, -.21), (.108, .4, -.15), (.104, .185, -.275), (.106, .034, -.235))
    for s, n in S2:
        C.os('oreille' + n, (s * .06, 1.05, .28), 'tete')
        for nom, P in (('av', AV), ('ar', AR)): C.os(nom + n, V(s, 1, 1) * P[0], 'torse'); C.os(f'{nom}{n}2', V(s, 1, 1) * P[1], nom + n); C.os(f'{nom}{n}3', V(s, 1, 1) * P[2] - V(0, .015, 0), f'{nom}{n}2')
    C.os('queue1', (0, .72, -.33), 'torse'); C.os('queue2', (0, .74, -.46), 'queue1'); C.os('meche1', (0, 1.03, .28), 'tete')
    c, fa = C.chair, C.facettes; robe = degrade(1, .45, .78, '#ead8b6', IVOIRE, '#fffaf0')
    c += [F(ell((0, .635, .14), (.115, .145, .15)), robe, 'torse'), F(ell((0, .645, -.04), (.102, .11, .2)), robe, 'torse', .1), F(ell((0, .655, -.21), (.115, .13, .135)), robe, 'torse', .08), F(tube([(0, .68, .17), (0, .82, .25), (0, .94, .29)], [.108, .09, .076], 6), IVOIRE, 'cou', .08)]
    corps = champ(c[:4]); crane = degrade(1, .82, 1.08, '#f3e4c8', IVOIRE, '#fffaf0'); i0 = len(c)
    c += [F(ell((0, .975, .31), (.112, .11, .118)), crane, 'tete', .05), F(ell((0, .93, .335), (.102, .08, .11)), crane, 'tete', .06), F(cone((0, .925, .39), (0, .855, .52), .072, .054), crane, 'tete', .06), F(ell((0, .845, .537), (.06, .048, .048)), '#e8cfae', 'tete', .04)]
    tete = champ(c[i0:]); c.append(F(miroir(ell((.025, .86, .578), (.009, .0075, .006))), '#8a6a55', 'tete', .004))
    jb = degrade(1, .12, .5, '#fffaf0', IVOIRE); membres = []
    for s, n in S2:
        c.append(lame((s * .062, 1.04, .28), (s * .34, 1, -.1), (s * .35, 0, 1), .17, .042, .022, .1, 0, (IVOIRE, IVOIRE, OMBRE), 'oreille' + n, .42, .8, k=.02, creux=.12, dedans='#f2b8a0'))
        for nom, P, r in (('av', AV, (.074, .04, .03)), ('ar', AR, (.1, .05, .03))):
            j = jambe(s, n, nom, P, r, jb, degrade(1, 0, .066, NUIT, NUIT, NUIT2)); c += j; membres.append(j[0]); fa += fanons(s, n, nom, P, .075, (IVOIRE, '#fffaf0'))
            C.lueurs.append((tore((s * P[3][0], .073, P[3][2] - .01), r[2] + .009, .0085, (('x', 8),)), '#ffc53d', nom + n + '3', .008))
        # la jambière, sur le canon avant
        a, b = V(s, 1, 1) * AV[1], V(s, 1, 1) * AV[2]; g = cone(a, b, .0475, .0385); fa.append((et(g, lambda p: np.abs(p[..., 1] - .255) - .07, .008), BLANC, f'av{n}2', .0135)); q = np.arange(14) * np.pi / 7
        for y in (.187, .323): m = a + (b - a) * (y - a[1]) / (b[1] - a[1]); d = np.stack([np.cos(q), 0 * q, np.sin(q)], 1); fa.append(Cordon(m + d * (.0475 - .009 * (a[1] - y) / (a[1] - b[1])), .0085, OR, f'av{n}2', d, True))
        # l'épaulière et son clou d'or
        plaque(C, champ(c[:4] + membres[-2:-1]), oval2(0, 0, .08, .078), (s * .12, .66, .155), (s, .12, .15), 'av' + n, ep=.015); o = poser(champ(c[:4] + membres[-2:-1]), [(s * .3, .66, .155)], (-s, 0, 0))[0][0]; C.lueurs.append((ell(o + V(s * .016, 0, 0), (.009, .018, .018)), '#ffc53d', 'av' + n, .009))
    # le chanfrein, le poitrail et sa tour
    chanfrein = lambda x, y: np.maximum(np.hypot(x / (.043 + .24 * np.clip(y, -.1, .05)), np.maximum(np.abs(y + .012) - .07, 0) / .035) - 1, -1) * .035
    plaque(C, tete, chanfrein, (0, .985, .44), (0, .62, 1), 'tete', ep=.009, bord=.006, pas=.011, prof=.09)
    ecu = lambda x, y: np.maximum(np.abs(x) - .086 * np.sqrt(np.clip((y + .125) / .13, .0, 1)), y - .085 - .1 * np.abs(x)); plaque(C, corps, ecu, (0, .66, .29), (0, .1, 1), 'torse', ep=.012, prof=.13)
    C.lueurs.append((pose(corps, tour2, (0, .665, .29), (0, .1, 1), ep=.018, prof=.13), '#ffc53d', 'torse', .0062))
    # la housse de nuit : un damier ton sur ton, le bord festonné d'or
    corps = champ(c[:4] + membres[1::2]); bas = lambda z: .585 + .12 * doux((-.05 - z) / .1) + .016 * np.abs(np.sin((z + .29) * np.pi / .0785)); Z0, Z1 = -.29, .0246; drap = lambda p: np.maximum(np.maximum(Z0 - p[..., 2], p[..., 2] - Z1), (bas(p[..., 2]) - p[..., 1]) * .8)
    def damier(p): u, v = p[:, 2] / .052 + 50.2, (p[:, 1] + .35 * np.abs(p[:, 0])) / .052 + 50; k = (np.floor(u) + np.floor(v)) % 2 > .5; return np.where(k[:, None], hexa('#5a63a8'), hexa(NUIT))
    fa.append((lambda p: np.maximum(np.maximum(corps(p) - .012, -corps(p) - .012), drap(p)), damier, 'torse', .0112)); ourlet = []
    for s in (1, -1): z = np.linspace(Z1, Z0, 41); ourlet.append(poser(lambda p: corps(p) - .012, np.stack([0 * z + s * .25, bas(z), z], 1)[::s], (-s, 0, 0)))
    for z, i, j in ((Z0, 0, 1), (Z1, 1, 0)): y = bas(z); P0, P1 = ourlet[i][0][-1], ourlet[j][0][0]; m = V(0, .62, z); a0, a1 = [np.arctan2(q[0], q[1] - m[1]) for q in (P0, P1)]; t = np.linspace(a0, a1, 18)[1:-1]; d = np.stack([np.sin(t), np.cos(t), 0 * t], 1); ourlet.insert(1 if i == 0 else 3, poser(lambda p: corps(p) - .012, m + d * .3, -d))
    fa.append(Cordon(np.concatenate([q[0] for q in ourlet]), .008, OR, 'torse', np.concatenate([q[1] for q in ourlet]), True))
    # la crinière en cimier : des mèches dressées tout le long de l'encolure, qui retombent au bout
    K = np.array([(1.075, .3), (1.055, .23), (1.0, .195), (.93, .17), (.86, .145), (.79, .11), (.745, .06)])
    for i in range(10):
        t = i * .6; j = min(int(t), 5); o = V(0, *(K[j] * (1 - t + j) + K[j + 1] * (t - j))); a = np.radians(74 - 11 * i); d = V(0, np.sin(a), -np.cos(a)); h = V(0, np.cos(a), np.sin(a)); l = .15 + .1 * np.sin(np.pi * (i + 1.5) / 13)
        for x in (-1, 1, 0): fa.append(Petale(o + V(x * .02, -.03, .012) - d * .025, d + V(x * .24, 0, 0), h * .5 + V(x, 0, 0) if x else -h, l * (1.06 if x == 0 else .92), .058, .026, .2 if x else .3, 0, (NUIT, NUIT2, '#5f6bbb', OR), 'tete' if i < 3 else 'cou', .5, .8))
    fa += [Petale((x, 1.075, .315), (dx, .12, 1), (0, 1, .2), l, .036, .02, -.5, 0, (NUIT2, NUIT, NUIT2), 'meche1', .4) for x, l, dx in ((-.028, .125, -.7), (.028, .125, .7), (0, .1, 0))]
    c.append(F(tube([(0, .7, -.31), (0, .755, -.39), (0, .74, -.47)], [.034, .04, .042], 6), NUIT, lambda p: (lambda t: [('queue1', 1 - t), ('queue2', t)])(doux((-.36 - p[:, 2]) / .1)), .02))
    fa += [Petale((x * .02, .755 - .012 * abs(x), -.44), (x * .22, .1 - .12 * abs(x), -1), (x * .3, 1, .3), l, .055, .03, -.62, 0, (NUIT, NUIT2, '#5f6bbb', OR), 'queue2', .5, .8, nt=11, vague=.04 * x) for x, l in ((0, .46), (-1, .42), (1, .42), (-2, .34), (2, .34))]
    los = lambda x, y: (np.abs(x) / .017 + np.abs(y) / .03 - 1) * .015; C.lueurs.append((pose(tete, los, (0, 1.02, .41), (0, .62, 1), ep=.017, prof=.12), '#ffc53d', 'tete', .005))
    C.infos['couchee'] = {'av': [-1.3, 2.98], 'ar': [-1.26, 2.48], 'pied': 0}
    C.yeux(.082, .962, .04, .05, ('#2b3a8c', '#4f7be0', '#a8e0ff'), penche=8, regard=.3, peau='#efe0c4')
    C.bouche(.822, .032, .4, .5, base=devant(tete, .5))
    return C

def cavalin3():
    """la licorne royale : une couronne de bois dorés autour de la corne, et une crinière de nuit étoilée qui tombe en cape"""
    C = Creature(1.35); C.pas = .0132
    C.os('torse', (0, .7, -.02)); C.os('cou', (0, .79, .22), 'torse'); C.os('tete', (0, 1.0, .37), 'cou')
    AV = ((.095, .68, .18), (.102, .43, .18), (.104, .15, .185), (.106, .036, .208)); AR = ((.098, .69, -.25), (.126, .46, -.18), (.12, .215, -.325), (.122, .036, -.28))
    for s, n in S2:
        C.os('oreille' + n, (s * .056, 1.12, .35), 'tete')
        for nom, P in (('av', AV), ('ar', AR)): C.os(nom + n, V(s, 1, 1) * P[0], 'torse'); C.os(f'{nom}{n}2', V(s, 1, 1) * P[1], nom + n); C.os(f'{nom}{n}3', V(s, 1, 1) * P[2] - V(0, .015, 0), f'{nom}{n}2')
    C.os('queue1', (0, .8, -.38), 'torse'); C.os('queue2', (0, .79, -.52), 'queue1'); C.os('queue3', (0, .55, -.66), 'queue2')
    for i in range(3): C.os(f'meche{i + 1}', (0, 1.1, .33), 'tete')
    c, fa, lu = C.chair, C.facettes, C.lueurs; robe = degrade(1, .5, .88, '#e9dcc6', '#fbf5e8', '#fffdf8')
    c += [F(ell((0, .72, .16), (.132, .165, .165)), robe, 'torse'), F(ell((0, .725, -.05), (.116, .124, .22)), robe, 'torse', .1), F(ell((0, .735, -.25), (.13, .145, .15)), robe, 'torse', .08), F(tube([(0, .77, .2), (0, .92, .3), (0, 1.04, .345)], [.12, .092, .072], 6), '#fbf5e8', 'cou', .08)]
    corps = champ(c[:4]); crane = degrade(1, .9, 1.14, '#f0e2ca', '#fbf5e8', '#fffdf8'); i0 = len(c)
    c += [F(ell((0, 1.062, .375), (.096, .094, .105)), crane, 'tete', .05), F(ell((0, 1.02, .4), (.088, .07, .1)), crane, 'tete', .06), F(cone((0, 1.015, .45), (0, .945, .588), .062, .046), crane, 'tete', .06), F(ell((0, .936, .602), (.051, .041, .042)), '#ecd6ba', 'tete', .04)]
    tete = champ(c[i0:]); c.append(F(miroir(ell((.022, .95, .637), (.008, .0065, .005))), '#8a6a55', 'tete', .004)); jb = degrade(1, .14, .56, '#fffdf8', '#fbf5e8')
    for s, n in S2:
        c.append(lame((s * .058, 1.115, .345), (s * .5, 1, -.2), (s * .35, 0, 1), .15, .036, .02, .1, 0, ('#fbf5e8', '#fbf5e8', OMBRE), 'oreille' + n, .42, .8, k=.02, creux=.12, dedans='#f2b8a0'))
        for nom, P, r in (('av', AV, (.086, .044, .032)), ('ar', AR, (.115, .056, .033))):
            c += jambe(s, n, nom, P, r, jb, degrade(1, 0, .075, '#b9811c', OR, OR2)); fa += fanons(s, n, nom, P, .125, ('#fbf5e8', '#fffdf8', '#e8e0f4'), 7)
        # les bois : une grande branche qui monte en lyre, trois andouillers, un bourgeon de lumière à chaque pointe
        B = [(.034, 1.13, .4), (.085, 1.2, .37), (.155, 1.27, .33), (.17, 1.39, .3)]; g = [tube([(s * x, y, z) for x, y, z in B], [.0175, .0155, .0125, .007], 9)]; bouts = [B[-1]]
        for a, b, d in (((.075, 1.19, .375), (.075, 1.25, .4), (.09, 1.31, .41)), ((.13, 1.245, .345), (.19, 1.255, .345), (.24, 1.31, .33)), ((.16, 1.3, .325), (.12, 1.34, .32), (.11, 1.385, .325))): g.append(tube([(s * q[0], q[1], q[2]) for q in (a, b, d)], [.0125, .0105, .006], 5)); bouts.append(d)
        fa.append((lambda p, g=g: (lambda d: smin(smin(smin(d[0], d[1], .012), d[2], .012), d[3], .012))([h(p) for h in g]), degrade(1, 1.12, 1.38, '#b9811c', OR, '#ffd766'), 'tete', .0096))
        for b in bouts: lu.append(Petale(V(s * b[0], b[1] - .012, b[2]), (s * .1, 1, 0), (0, 0, 1), .042, .014, .013, 0, 0, ('#ffd24a', '#fff3b8'), 'tete', .4, nt=6, nu=6))
        fa.append(Petale((s * .13, 1.25, .345), (s * .9, .1, .5), (0, 1, .3), .06, .018, .006, 0, 0, (OR, OR2), 'tete', nt=6, nu=6)); fa.append(Petale((s * .165, 1.33, .315), (s * .8, .5, -.2), (0, .3, 1), .055, .017, .006, 0, 0, (OR, OR2), 'tete', nt=6, nu=6))
    # la corne torsadée et le bandeau de la couronne
    o, d = V(0, 1.115, .445), U_((0, .74, .67)); u, w, d = repere(d); t = np.linspace(.02, .97, 46); a = t * 26; k = (.0245 * (1 - t) + .003)[:, None]; e = np.cos(a)[:, None] * u + np.sin(a)[:, None] * w
    lu += [(cone(o, o + d * .25, .024, .0035), degrade(1, 1.12, 1.3, '#ffe9b0', '#fffbe8'), 'tete', .01), Cordon(o + d * (t * .25)[:, None] + e * k, .0075 * (1.1 - .8 * t), ('#ff9f1c', '#ffc53d'), 'tete', e)]
    q = np.arange(30) * 2 * np.pi / 30; e1, e2 = V(1, 0, 0), U_((0, .22, 1)); d = np.cos(q)[:, None] * e1 + np.sin(q)[:, None] * e2; P, N = poser(tete, V(0, 1.105, .375) + d * .2, -d)
    for k in (-.006, .006): fa.append(Cordon(P + V(0, k, 0), .0085, (OR, OR2, OR), 'tete', N, True))
    # le gorgerin : deux torsades, une rangée de pointes et un croissant de lune
    cou = champ(c[:4]); e2 = U_((0, -.62, 1)); d = np.cos(q)[:, None] * e1 + np.sin(q)[:, None] * e2; P, N = poser(cou, V(0, .9, .285) + d * .22, -d); W = U_((0, 1, .62))
    for k, z in ((-.014, .0095), (.014, .0095)): fa.append(Cordon(P + N * .004 + W * k, z, (OR, OR2, OR), 'cou', N, True))
    for i in range(1, 15): t = np.sin(q[i]); fa.append(Petale(P[i] - W * .012, -W + N[i] * .15, N[i], .045 + .035 * t ** 6, .02, .008, 0, 0, (OR, OR2), 'cou', .35, nt=6, nu=6))
    o = P[np.argmax(P[:, 2])]; lune = lambda x, y: np.maximum(np.hypot(x, y) - .036, .03 - np.hypot(x, y - .018)); lu.append((pose(cou, lune, o - W * .13, (0, .1, 1), ep=.016, prof=.13), '#fff0b0', 'cou', .0072))
    # la cape de nuit : d'abord les mèches longues du dos, puis celles qui tombent de l'encolure ; des étoiles y sont semées
    ciel = ('#1b1d42', '#272a66', '#3b4098', '#6b64c6', '#b5a8ec'); G = np.random.default_rng(7); capes = []
    capes += [Petale((x * .04, .935 - .014 * abs(x), .13), (x * .2, .0 - .05 * abs(x), -1), (x * .28, 1, .1), l, .092, .024, -.21 - .035 * abs(x), .02 * x, ciel, ('cou', 'torse'), .55, .7, nt=13, vague=.03 * (x or 1)) for x, l in ((-3, .56), (3, .56), (-2, .66), (2, .66), (-1, .74), (1, .74), (0, .8))]
    for i, (y, z, l) in enumerate(((.86, .2, .46), (.91, .225, .54), (.965, .245, .54), (1.02, .265, .5), (1.075, .285, .42))):
        for s in (-1, 1): capes.append(Petale((s * .045, y, z), (s * (.48 - .02 * i), -.5 + .11 * i, -.8), (s, .55, .1), l, .078, .026, -.27 - .035 * i, 0, ciel, ('cou', 'torse') if i < 3 else 'cou', .5, .75, nt=12, vague=.06 * s))
    capes += [Petale((0, y, z), (.12 * (-1) ** i, .25 - .22 * i, -1), (0, 1, .2), l, .085, .028, -.42, 0, ciel, 'cou' if i else 'meche1', .5, .75, nt=12, vague=.05 * (-1) ** i) for i, (y, z, l) in enumerate(((1.12, .32, .36), (1.09, .28, .46), (1.02, .25, .54)))]
    c.append(F(tube([(0, .78, -.36), (0, .83, -.45), (0, .8, -.53)], [.036, .042, .042], 6), ciel[0], lambda p: (lambda t: [('queue1', 1 - t), ('queue2', t)])(doux((-.42 - p[:, 2]) / .1)), .02))
    capes += [Petale((x * .016, .815 - .012 * abs(x), -.5), (x * .17, .0 - .1 * abs(x), -1), (x * .3, 1, .2), l, .068, .03, -.78, 0, ciel, ('queue2', 'queue3'), .55, .75, nt=13, vague=.05 * (x or 1)) for x, l in ((0, .62), (-1, .58), (1, .58), (-2, .47), (2, .47))]
    fa += capes
    for i, m in enumerate(capes[:17] + capes[-5:]):
        for t in np.linspace(.3, .86, 3) + G.uniform(-.06, .06, 3): y = G.uniform(-.028, .028); p = m.sur(t, y); lu.append(etoile(p, m.n, G.choice([.0095, .013, .019], p=[.45, .35, .2]), m.os if callable(m.os) else m.os, G.choice(['#ffe89a', '#ffffff', '#ffd24a']), G.uniform(0, 45)))
    # une petite constellation sur chaque hanche, en saut de cavalier
    for s, n in S2: P, N = poser(champ(c[:4] + [x for x in c if x.os == 'ar' + n]), [(s * .35, y, z) for y, z in ((.7, -.33), (.66, -.25), (.69, -.17), (.61, -.16), (.55, -.21))], (-s, 0, 0)); lu += [etoile(P[i], N[i], r, 'ar' + n, '#ffc53d') for i, r in enumerate((.013, .017, .013, .021, .013))]; lu.append(Cordon(P + N * .001, .0024, '#ffd98a', 'ar' + n, N, nu=4))
    C.infos['couchee'] = {'av': [-1.42, 2.98], 'ar': [-.84, 2.24], 'pied': 0}
    C.yeux(.069, 1.048, .037, .045, ('#2b2f86', '#5f7be8', '#c5d8ff'), penche=11, regard=.28, peau='#efe4d0')
    C.bouche(.914, .028, .4, .5, base=devant(tete, .57))
    return C
from creatures_leiwchen import couronne
def cavalin4():
    """Pégastral, le cheval ailé des étoiles : la partie s'inverse, la robe prend la nuit et la crinière l'ivoire ; quatre ailes en damier et les pièces des échecs qui tournent"""
    C = cavalin3(); C.taille = 1.35; C.garde = .22; C.erreur = .0015; N0, N1, N2 = hexa('#171a40'), hexa('#2f3580'), hexa('#5a63c8'); I0, I1, I2 = hexa('#ffc96a'), hexa('#fff0cf'), hexa('#ffffff')
    lum = lambda x: (x @ np.array([.3, .59, .11]))[..., None]
    def nuit(c):                                # l'ivoire devient nuit, un reflet bleu là où la lumière tombe ; l'or reste
        def f(p): x = couleur(c, p); t = np.clip((lum(x) - .5) / .5, 0, 1); or_ = np.clip(((x[..., 0] - x[..., 2]) - .28) * 5, 0, 1)[..., None]; y = np.where(t < .7, N0 * (1 - t / .7) + N1 * t / .7, N1 * (1 - (t - .7) / .3) + N2 * (t - .7) / .3); bas = np.clip((.62 - p[..., 1]) / .45, 0, .8)[..., None]; y = y * (1 - bas) + hexa('#10122e') * bas; nez = np.clip((p[..., 2] - .5) / .1, 0, .75)[..., None]; y = y * (1 - nez) + hexa('#b9c2f7') * nez; return y * (1 - or_) + x * or_
        return f
    for z in C.chair: z.c = nuit(z.c)
    # une pluie d'étoiles sur l'encolure, l'épaule et la croupe
    G = np.random.default_rng(12); Q = [(y, z) for y, z in zip(G.uniform(.52, .86, 60), G.uniform(-.38, .3, 60))]; Q = [q for i, q in enumerate(Q) if all(np.hypot(q[0] - w[0], q[1] - w[1]) > .1 for w in Q[:i])][:12]
    for s, n in S2:
        P, N = poser(C.f, [V(s * .35, y, z) for y, z in Q], (-s, 0, 0))
        for i in range(len(P)): C.lueurs.append(etoile(P[i] + N[i] * .036, N[i], (.018, .025, .032)[i % 3], 'av' + n if P[i][2] > .1 and P[i][1] < .72 else 'ar' + n if P[i][2] < -.2 and P[i][1] < .74 else 'torse', '#ffe89a' if i % 2 else '#ffffff'))
    for x in C.facettes:                        # les mèches de nuit deviennent d'ivoire et d'or
        if isinstance(x, Petale):
            c = x.M[2]; b = np.clip((c[:, 2] - c[:, 0]) * 6, 0, 1)[:, None]; t = np.clip(lum(c) * 1.7, 0, 1); y = np.where(t < .5, I2 * (1 - 2 * t) + I1 * 2 * t, I1 * (2 - 2 * t) + I0 * (2 * t - 1)); x.M[2] = c * (1 - b) + y * b
    fa, lu = C.facettes, C.lueurs
    # les ailes : une paire dressée, une paire basse ; les plumes alternent, claire, sombre, comme les cases
    CLAIRE, SOMBRE = ('#fff7e4', '#ffffff', '#fff0cf', '#ffd27a'), ('#23275e', '#3a4199', '#6470d8', '#ffd27a')
    for s, n in S2:
        A = 'aile' + n; C.os(A, (s * .1, .84, .04), 'torse')
        B = [V(s * .08, .82, .06), V(s * .24, 1.02, -.02), V(s * .4, 1.24, -.08), V(s * .5, 1.36, -.17)]; fa.append(Cordon([B[0] * (1 - q) ** 3 + B[1] * 3 * q * (1 - q) ** 2 + B[2] * 3 * q * q * (1 - q) + B[3] * q ** 3 for q in np.linspace(0, 1, 10)], np.linspace(.03, .012, 10), ('#23275e', '#5a63c8', OR2), A, nu=8))
        def bras(q): return B[0] * (1 - q) ** 3 + B[1] * 3 * q * (1 - q) ** 2 + B[2] * 3 * q * q * (1 - q) + B[3] * q ** 3
        for N, l0, w, ep, cs in ((9, .6, .068, .014, (CLAIRE, SOMBRE)), (6, .32, .058, .02, (SOMBRE, CLAIRE))):
            for i in range(N):
                q = i / (N - 1); t = np.radians(-30 + 98 * q); fa.append(Petale(bras(.12 + .86 * q) + V(s * .01, 0, .016 if N == 6 else -.01), (s * (.34 + .26 * q), np.sin(t), -np.cos(t) * 1.05), (s * .55, -.1, 1), l0 * (.68 + .4 * np.sin(np.pi * (q * .75 + .12))), w, ep, -.1, s * -.08, cs[i % 2], A, .6, .8, nt=8, nu=7))
        for i in range(6):
            q = i / 5; a = np.radians(4 - 76 * (1 - q)); fa.append(Petale(V(s * (.09 + .1 * q), .78 + .04 * q, -.04 - .1 * q), V(s * .8, np.sin(a), -np.cos(a) * .85), V(s * .7, .1, .6), .26 + .16 * np.sin(np.pi * (.2 + .5 * q)), .054, .016, .12, .08 * s, (SOMBRE, CLAIRE)[i % 2], A, .6, .75, nt=8, nu=7))
    # autour de lui, quatre pièces : le roi, la tour, le fou et le pion
    C.infos['orbite'] = [0, .74, 0]; C.infos['droites'] = 1
    def piece(genre, c, bord):                  # une pièce tournée : son profil (hauteur, rayon) et sa tête
        P = {'pion': [(0, .034), (.012, .034), (.02, .022), (.05, .013), (.06, .02)], 'tour': [(0, .038), (.014, .038), (.022, .026), (.07, .02), (.078, .031), (.1, .031)], 'fou': [(0, .037), (.014, .037), (.022, .024), (.07, .013), (.078, .022)], 'roi': [(0, .042), (.016, .042), (.026, .028), (.09, .016), (.1, .03), (.122, .034)]}[genre]
        return P
    for i, (g, cl) in enumerate((('roi', 1), ('tour', 0), ('fou', 1), ('pion', 0))):
        a = i * np.pi / 2 + .5; o = V(np.sin(a) * .66, .66 + .1 * (i % 3), np.cos(a) * .66); m = f'orbite{i + 1}'; C.os(m, tuple(o), 'torse'); cc = ('#fff7e4', '#ffe9b8') if cl else ('#3a4199', '#23275e'); P = piece(g, 0, 0); H = 1.35; an = np.arange(8) * np.pi / 4; tour = lambda y, r: [o + V(np.cos(x) * r, y, np.sin(x) * r) * H for x in an]
        for (y0, r0), (y1, r1) in zip(P, P[1:]): b0, b1 = tour(y0, r0), tour(y1 + 1e-4, r1); fa.append(Facettes([[b0[j], b0[(j + 1) % 8], b1[(j + 1) % 8], b1[j]] for j in range(8)], cc[0], m, o + V(0, (y0 + y1) / 2 * H - (.05 if abs(r1 - r0) > (y1 - y0) else 0) * (1 if r1 < r0 else -1), 0)))
        fa.append(Facettes([tour(P[-1][0], P[-1][1])], cc[0], m, o)); top = o + V(0, P[-1][0] * H, 0)
        if g == 'pion': fa.append(solide('icosaedre', tuple(top + V(0, .022, 0)), .034, (cc[0], cc[0]), m, OR2))
        elif g == 'fou': fa.append(cristal(top - V(0, .004, 0), (0, 1, 0), .075, .026, (cc[0], OR2), m, 8, .7, OR2))
        elif g == 'tour': fa += [solide('cube', tuple(top + V(np.cos(x) * .032, .008, np.sin(x) * .032)), .017, (cc[0], cc[0]), m, OR2, (0, 0, 0)) for x in np.arange(4) * np.pi / 2]
        else: lu += [Cordon([top, top + V(0, .07, 0)], .0085, (OR, OR2), m), Cordon([top + V(-.025, .045, 0), top + V(.025, .045, 0)], .0085, (OR, OR2), m)]
    C.yeux(.069, 1.048, .037, .045, ('#a8701a', '#ffc53d', '#fff6c8'), penche=11, regard=.28, peau='#2f3580')
    return C
