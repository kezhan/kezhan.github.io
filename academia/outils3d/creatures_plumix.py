"""Plumix (le vent, violet et or) : un louveteau dont les oreilles sont des ailes de plumes et la queue un panache."""
from creatures import *
VIF, FONCE, CLAIR, LILAS, OR, OR2 = '#8f5cf0', '#5f35bd', '#b896ff', '#efe4ff', '#ffc53d', '#fff0a8'
def plumix1():
    C = Creature(1.0); C.pas = .0102
    C.os('torse', (0, .33, -.02)); C.os('cou', (0, .42, .12), 'torse'); C.os('tete', (0, .52, .16), 'cou')
    for s, n in S2:
        C.os('oreille' + n, (s * .125, .77, .12), 'tete')
        C.os('av' + n, (s * .1, .33, .13), 'torse'); C.os(f'av{n}2', (s * .115, .2, .1), 'av' + n); C.os(f'av{n}3', (s * .118, .085, .12), f'av{n}2')
        C.os('ar' + n, (s * .1, .32, -.17), 'torse'); C.os(f'ar{n}2', (s * .135, .2, -.11), 'ar' + n); C.os(f'ar{n}3', (s * .125, .1, -.2), f'ar{n}2')
    C.os('queue1', (0, .4, -.25), 'torse'); C.os('queue2', (0, .5, -.38), 'queue1'); C.os('queue3', (0, .68, -.46), 'queue2')
    dos = degrade(1, .2, .46, '#d9c6ff', VIF, '#7a47dc')
    c = C.chair
    c += [F(ell((0, .345, .08), (.135, .14, .14)), dos, 'torse'), F(ell((0, .345, -.05), (.12, .115, .17)), dos, 'torse', .09), F(ell((0, .335, -.17), (.13, .13, .12)), dos, 'torse', .08), F(cone((0, .42, .12), (0, .55, .16), .1, .11), VIF, 'cou', .08)]
    # la tête : front bombé, joues, petit museau pointu
    crane = degrade(1, .5, .84, CLAIR, VIF, '#7a47dc')
    c += [F(ell((0, .665, .16), (.205, .175, .175)), crane, 'tete', .05), F(ell((0, .605, .2), (.2, .12, .14)), crane, 'tete', .08), F(ell((0, .575, .32), (.082, .06, .095)), LILAS, 'tete', .05), F(ell((0, .545, .3), (.06, .045, .07)), LILAS, 'tete', .04), F(ell((0, .608, .408), (.026, .019, .018)), '#3b2163', 'tete', .006)]
    for s, n in S2:
        for i, (a, l) in enumerate(((-12, .2), (-38, .2), (-64, .17))):        # les joues en mèches
            t = np.radians(a); c.append(lame((s * (.115 - .02 * i), .62 - .035 * i, .175), (s * np.cos(t), np.sin(t), -.3), (s * .5, .1, 1), l, .062, .045, .1, s * -.12, (VIF, CLAIR, LILAS), 'tete', .42, k=.022))
        for i, (a, l, w) in enumerate(((68, .31, .07), (47, .35, .076), (25, .3, .07), (2, .22, .058))):     # l'oreille-aile : quatre plumes en éventail
            t = np.radians(a); c.append(lame((s * (.115 + .012 * i), .775 - .028 * i, .115 - .006 * i), (s * np.cos(t), np.sin(t), -.34 - .05 * i), (s * -.15, .1, 1), l, w, .017, -.12, s * .1, (FONCE, VIF, '#a978ff', OR), 'oreille' + n, .58, .75, k=.02))
        c.append(F(ell((s * .125, .775, .125), (.05, .05, .04)), VIF, 'oreille' + n, .04))
        c += patte(s, 'av' + n, (.1, .33, .12), (.115, .2, .09), (.118, .085, .115), (.12, .04, .145), (.066, .044, .036), degrade(1, .06, .28, LILAS, VIF), LILAS, (.052, .04, .064), dr=.023)
        c += patte(s, 'ar' + n, (.095, .32, -.16), (.13, .205, -.1), (.122, .1, -.205), (.125, .04, -.165), (.098, .058, .034), degrade(1, .06, .28, LILAS, VIF), LILAS, (.05, .038, .062), dr=.022)
    # houppe du front, plastron, panache
    c += [lame((x, .795, .2), (x * 9, 1, .12), (0, -.1, 1), l, .044, .032, .3, 0, (VIF, CLAIR, LILAS), 'tete', .42, k=.016) for x, l in ((0, .19), (-.045, .15), (.045, .15))]
    c += [lame((x, y, .19 - abs(x) * .4), (x * 1.6, -1, .32), (x * 2, .25, 1), l, .06, .042, -.14, 0, (CLAIR, LILAS, '#ffffff'), 'cou', .42, k=.02) for x, y, l in ((0, .5, .24), (-.07, .51, .2), (.07, .51, .2), (-.115, .52, .15), (.115, .52, .15))]
    q = tube([(0, .39, -.24), (0, .45, -.36), (0, .58, -.44), (0, .72, -.46)], [.05, .062, .06, .03]); c.append(F(q, FONCE, lambda p: (lambda t, u: [('queue1', (1 - t)), ('queue2', t * (1 - u)), ('queue3', t * u)])(doux((p[:, 1] - .42) / .1), doux((p[:, 1] - .6) / .1)), .05))
    for y, z, a, l, w, e in ((.42, -.35, -22, .2, .075, 0), (.49, -.4, 4, .26, .086, 0), (.57, -.43, 28, .3, .09, 0), (.64, -.45, 52, .32, .09, 0), (.69, -.45, 76, .33, .088, 0)):
        t = np.radians(a); j = 'queue2' if y < .56 else 'queue3'
        c += [lame((s * .012, y, z), (s * .3, np.sin(t), -np.cos(t)), (s, .1, .25), l, w, .024, -.12, 0, (FONCE, VIF, '#a978ff', OR), j, .55, .8, k=.018) for s in (-1, 1)]
    c.append(lame((0, .7, -.45), (0, 1, .12), (1, 0, 0), .36, .085, .026, 0, .1, (FONCE, VIF, '#a978ff', OR), 'queue3', .5, .8, k=.01))
    base = C.f
    # la lumière : un souffle de vent en spirale sur la hanche, une goutte d'or au front
    for s, n in S2: C.lueurs.append((pose(base, spirale2(.05, .0085, 1.5, -s), (s * .2, .31, -.15), (s, .1, -.1), ep=.004, prof=.14), OR2, 'ar' + n, .005))
    C.lueurs.append((pose(base, u2(oval2(0, 0, .013, .024), oval2(-.032, .012, .007, .012), oval2(.032, .012, .007, .012)), (0, .765, .33), (0, .3, 1), ep=.004, prof=.14), OR2, 'tete', .0045))
    C.yeux(.1, .645, .061, .074, ('#5a2fd0', '#a86bff', '#ffd98a'), penche=7, regard=.35, peau='#8a58ea')
    C.bouche(.556, .034, .5, .55, forme='museau')
    return C


# ---------- ce que partagent les stades 2 et 3 ----------
PLUME = (FONCE, VIF, '#a978ff', OR)
def tete_plumix(C, o, e, m=.0, oreille=((58, .5, .085), (38, .56, .09), (18, .46, .082), (-4, .32, .066)), arriere=-1.0, large=.62):
    """la tête de loup, en o, à l'échelle e ; m : ce que le museau a grandi ; oreille : ses plumes (angle, longueur, demi-largeur), couchées vers l'arrière"""
    P = lambda x, y, z: (o[0] + e * x, o[1] + e * y, o[2] + e * z); r = lambda *a: tuple(e * x for x in a); c = C.chair; crane = degrade(1, o[1] - .16 * e, o[1] + .16 * e, CLAIR, VIF, '#7a47dc')
    c += [F(ell(P(0, .01, 0), r(.165, .145, .165)), crane, 'tete', .05 * e), F(ell(P(0, -.05, .04), r(.155, .095, .125)), crane, 'tete', .07 * e), F(cone(P(0, -.055, .11), P(0, -.082, .23 + m), .076 * e, .045 * e), LILAS, 'tete', .045 * e), F(ell(P(0, -.056, .27 + m), r(.028, .021, .018)), '#3b2163', 'tete', .007)]
    for s, n in S2:
        C.os('oreille' + n, P(s * .1, .09, -.03), 'tete'); c.append(F(ell(P(s * .1, .085, -.03), r(.05, .05, .045)), VIF, 'oreille' + n, .04 * e))
        for i, (a, l, w) in enumerate(oreille): t = np.radians(a); c.append(lame(P(s * (.095 + .012 * i), .09 - .028 * i, -.03 - .008 * i), (s * np.cos(t) * large, np.sin(t), arriere - .08 * i), (s * .5, .35, .6), l * e, w * e, .017, -.1, s * .06, PLUME, 'oreille' + n, .56, .8, k=.018))
        for i, (a, l) in enumerate(((-14, .2), (-42, .19))): t = np.radians(a); c.append(lame(P(s * (.1 - .015 * i), -.035 - .035 * i, .02), (s * np.cos(t), np.sin(t), -.75), (s * .6, .1, 1), l * e, .056 * e, .034 * e, .1, s * -.1, (VIF, CLAIR, LILAS), 'tete', .42, k=.02))
    c += [lame(P(x, .12, .04), (x * 5, 1, -.75), (0, .6, 1), l * e, .04 * e, .028 * e, .2, 0, (VIF, CLAIR, LILAS), 'tete', .42, k=.016) for x, l in ((0, .2), (-.045, .15), (.045, .15))]
    return P
def constellation(pts, traits, r=.0032, etoile=.011):      # des étoiles reliées par un fil
    return u2(*[seg2(pts[a], pts[b], r) for a, b in traits], *[f for x, y in pts for f in (oval2(x, y, etoile, etoile * .42), oval2(x, y, etoile * .42, etoile))])

def plumix2():
    """Plumator : un lévrier du vent, la taille creusée, des ailerons de plumes aux talons, la queue fourchue comme celle d'une hirondelle"""
    C = Creature(1.2); C.pas = .0106; C.erreur = .0024
    C.os('torse', (0, .6, -.04)); C.os('cou', (0, .7, .17), 'torse'); C.os('tete', (0, .92, .3), 'cou'); c = C.chair; dos = degrade(1, .46, .74, '#d9c6ff', VIF, '#7a47dc')
    c += [F(ell((0, .61, .11), (.115, .16, .15)), dos, 'torse'), F(ell((0, .645, -.08), (.09, .092, .2)), dos, 'torse', .09), F(ell((0, .63, -.25), (.108, .118, .12)), dos, 'torse', .08), F(tube([(0, .67, .14), (0, .8, .235), (0, .93, .28)], [.1, .076, .078]), degrade(1, .66, .95, VIF, '#7a47dc'), lambda p: (lambda t: [('torse', 1 - t), ('cou', t)])(doux((p[:, 1] - .64) / .12)), .07)]
    tete_plumix(C, (0, .99, .31), .82, .03)
    for s, n in S2:
        C.os('av' + n, (s * .085, .6, .14), 'torse'); C.os(f'av{n}2', (s * .1, .36, .11), 'av' + n); C.os(f'av{n}3', (s * .1, .12, .135), f'av{n}2')
        C.os('ar' + n, (s * .09, .61, -.25), 'torse'); C.os(f'ar{n}2', (s * .12, .4, -.17), 'ar' + n); C.os(f'ar{n}3', (s * .112, .18, -.34), f'ar{n}2'); q = degrade(1, .08, .42, LILAS, CLAIR, VIF)
        c += patte(s, 'av' + n, (.08, .6, .13), (.1, .36, .1), (.1, .12, .13), (.102, .034, .16), (.07, .042, .03), q, LILAS, (.042, .034, .06), dr=.02)
        c += patte(s, 'ar' + n, (.082, .61, -.24), (.118, .41, -.155), (.11, .18, -.345), (.112, .034, -.285), (.1, .06, .031), q, LILAS, (.042, .034, .06), dr=.02)
        # les ailerons des talons
        for i, (a, l) in enumerate(((62, .2), (30, .22), (0, .16))):
            t = np.radians(a); c += [lame((s * .118, .2 - .02 * i, -.35), (s * .4, np.sin(t), -np.cos(t)), (s, .1, .3), l, .042, .014, -.1, 0, PLUME, f'ar{n}2', .55, .8, k=.012), lame((s * .108, .185 - .018 * i, .11), (s * .4, np.sin(t), -np.cos(t)), (s, .1, .3), l * .72, .036, .014, -.1, 0, PLUME, f'av{n}2', .55, .8, k=.012)]
    # la crinière le long de la nuque, le plastron
    for i, (y, z, l) in enumerate(((1.04, .2, .2), (.95, .185, .23), (.86, .17, .24), (.77, .11, .23), (.72, .02, .19))): c += [lame((x, y, z), (x * 11, -.5 if i < 3 else -.12, -1 if i > 2 else -.6), (0, .7, -.7) if i < 3 else (0, 1, .1), l * (1 if x else 1.12), .06, .034, .12, 0, (VIF, '#a978ff', CLAIR), 'cou' if y > .8 else 'torse', .45, k=.016) for x in ((-.035, .035, 0) if i % 2 else (0,))]
    c += [lame((x, y, z), (x * 2, -1, .28), (x * 2, .25, 1), l, .058, .038, -.12, 0, (CLAIR, LILAS, '#ffffff'), 'cou', .42, k=.018) for x, y, z, l in ((0, .84, .3, .22), (-.05, .8, .27, .2), (.05, .8, .27, .2))] + [lame((x, .73, .235 - abs(x) * .3), (x * 1.6, -1, .22), (x * 2, .2, 1), l, .06, .038, -.1, 0, (CLAIR, LILAS, '#ffffff'), 'torse', .42, k=.018) for x, l in ((0, .24), (-.065, .2), (.065, .2))]
    # la queue d'hirondelle
    K = [(0, .66, -.33), (0, .7, -.48), (0, .76, -.62)]; [C.os(f'queue{i + 1}', K[i], f'queue{i}' if i else 'torse') for i in range(3)]
    c.append(F(tube([(0, .65, -.3), (0, .69, -.46), (0, .765, -.64)], [.05, .044, .036]), FONCE, lambda p: (lambda t, u: [('queue1', 1 - t), ('queue2', t * (1 - u)), ('queue3', t * u)])(doux((-p[:, 2] - .42) / .12), doux((-p[:, 2] - .56) / .1)), .05))
    for s in (-1, 1):
        for i, (a, l, w, dx) in enumerate(((58, .56, .062, .22), (42, .46, .064, .3), (24, .36, .06, .34), (4, .31, .056, .38), (-20, .29, .052, .4))):
            t = np.radians(a); c.append(lame((s * .014, .75 - .016 * i, -.6 + .028 * i), (s * dx * 1.05, np.sin(t), -np.cos(t)), (s, .3, .3), l, w * 1.25, .017, -.14, 0, PLUME, 'queue3' if i < 3 else 'queue2', .55, .85, k=.016))
    base = C.f
    for s, n in S2: C.lueurs += [(pose(base, spirale2(.052, .0085, 1.6, -s), (s * .2, .585, -.235), (s, .1, -.1), ep=.004, prof=.14), OR2, 'ar' + n, .005), (pose(base, u2(*[dep2(ligne2([(-.05, 0), (-.01, .014), (.03, .004), (.055, .018)], .006), .01 * i, -.034 * i) for i in range(3)]), (s * .2, .66, .1), (s, .1, 0), ep=.004, prof=.15), OR2, 'torse', .005)]
    C.lueurs.append((pose(base, u2(oval2(0, 0, .010, .024), oval2(-.026, .010, .006, .014), oval2(.026, .010, .006, .014)), (0, 1.065, .45), (0, .35, 1), ep=.004, prof=.1), OR2, 'tete', .0045))
    C.yeux(.077, .99, .044, .053, ('#5a2fd0', '#a86bff', '#ffd98a'), penche=12, coin=.28, regard=.35, lourd=.4, peau='#8a58ea')
    C.bouche(.911, .024, .5, .5, forme='museau', trait=.0036, z=.57, prof=.05)
    return C

def plumix3():
    """Plumo-Céleste : un grand loup ailé ; deux ailes dressées, une crinière de plumes, une traîne, et des étoiles reliées sur les flancs"""
    C = Creature(1.42); C.pas = .013; C.erreur = .009; C.garde = .14
    C.os('torse', (0, .68, -.06)); C.os('cou', (0, .8, .18), 'torse'); C.os('tete', (0, 1.08, .36), 'cou'); c = C.chair; dos = degrade(1, .48, .86, '#d9c6ff', VIF, '#6a3bcb')
    c += [F(ell((0, .7, .12), (.155, .2, .18)), dos, 'torse'), F(ell((0, .71, -.1), (.125, .13, .22)), dos, 'torse', .09), F(ell((0, .69, -.3), (.14, .15, .145)), dos, 'torse', .09), F(tube([(0, .78, .15), (0, .95, .28), (0, 1.1, .34)], [.145, .108, .095]), degrade(1, .74, 1.12, VIF, '#6a3bcb'), lambda p: (lambda t: [('torse', 1 - t), ('cou', t)])(doux((p[:, 1] - .74) / .14)), .08)]
    tete_plumix(C, (0, 1.17, .38), .9, .055, ((56, .5, .074), (40, .54, .08), (24, .44, .074), (6, .32, .062)), -1.2, .3)
    for s, n in S2:
        C.os('av' + n, (s * .115, .66, .15), 'torse'); C.os(f'av{n}2', (s * .135, .4, .12), 'av' + n); C.os(f'av{n}3', (s * .135, .14, .15), f'av{n}2')
        C.os('ar' + n, (s * .115, .67, -.3), 'torse'); C.os(f'ar{n}2', (s * .155, .45, -.21), 'ar' + n); C.os(f'ar{n}3', (s * .145, .2, -.4), f'ar{n}2'); q = degrade(1, .08, .46, LILAS, CLAIR, VIF)
        c += patte(s, 'av' + n, (.105, .67, .14), (.135, .4, .11), (.135, .14, .145), (.138, .045, .18), (.098, .06, .044), q, LILAS, (.06, .046, .08), dr=.028)
        c += patte(s, 'ar' + n, (.105, .67, -.29), (.153, .46, -.19), (.143, .2, -.405), (.145, .045, -.335), (.135, .08, .045), q, LILAS, (.06, .046, .08), dr=.028)
        c += [lame((s * .15, .2 - .02 * i, -.41), (s * .35, np.sin(t), -np.cos(t)), (s, .1, .3), l, .048, .016, -.1, 0, PLUME, f'ar{n}2', .55, .8, k=.014) for i, (t, l) in enumerate(((1.1, .24), (.6, .26), (.05, .19)))]
        # l'aile dressée : un bras, neuf grandes plumes, deux rangs de couvertures
        A = 'aile' + n; C.os(A, (s * .11, .82, .02), 'torse'); B = [V(s * .09, .8, .02), V(s * .27, 1.0, -.08), V(s * .43, 1.25, -.08), V(s * .54, 1.33, -.17)]; c.append(F(tube(B, [.062, .05, .036, .024]), '#6a3bcb', A, .04)); face = (s * .55, -.1, 1)
        def bras(u): i = min(int(u * 3), 2); v = u * 3 - i; return B[i] * (1 - v) + B[i + 1] * v
        for i in range(9): u = i / 8; t = np.radians(-28 + 98 * u ** 1.1); c.append(lame(bras(.16 + .84 * u) + V(0, 0, -.02), (s * (.34 + .26 * u), np.sin(t), -np.cos(t) * 1.05), face, .4 + .24 * np.sin(np.pi * (u * .75 + .15)), .076, .017, -.1, s * -.08, (FONCE, VIF, VIF, '#a978ff', OR), A, .6, .85, k=.014))
        for i in range(6): u = i / 5; t = np.radians(-22 + 88 * u); c.append(lame(bras(.14 + .82 * u) + V(s * .012, 0, .02), (s * (.36 + .24 * u), np.sin(t), -np.cos(t)), face, .25 + .06 * np.sin(np.pi * u), .07, .02, -.06, 0, ('#8f5cf0', '#b896ff', LILAS), A, .58, .9, k=.014))
    # la crinière : des rangs de plumes de la nuque au poitrail
    for i, (y, z, l) in enumerate(((1.24, .27, .25), (1.13, .24, .29), (1.02, .2, .31), (.91, .12, .3))): c += [lame((x, y - abs(x) * .4, z), (x * 8, -.55 if i < 3 else -.15, -.65 if i < 3 else -1), (x * 5, .7, -.7) if i < 3 else (x * 4, 1, .1), l * (1 if x else 1.1), .076, .038, .12, 0, (VIF, '#a978ff', CLAIR), 'cou' if y > .95 else 'torse', .45, k=.018) for x in ((-.045, .045) if i % 2 else (-.075, .075, 0))]
    for y, z, l, xs in ((1.03, .4, .22, (-.05, .05)), (.95, .36, .27, (-.1, .1, 0)), (.85, .31, .3, (-.06, .06)), (.8, .28, .25, (-.12, .12))): c += [lame((x, y, z - abs(x) * .6), (x * 2.2, -1, .2), (x * 3, .2, 1), l, .068, .04, -.12, 0, (CLAIR, LILAS, '#ffffff'), 'cou' if y > .9 else 'torse', .42, k=.02) for x in xs]
    # la traîne
    K = [(0, .75, -.4), (0, .8, -.56), (0, .82, -.72)]; [C.os(f'queue{i + 1}', K[i], f'queue{i}' if i else 'torse') for i in range(3)]
    c.append(F(tube([(0, .73, -.38), (0, .79, -.55), (0, .82, -.73)], [.066, .058, .04]), FONCE, lambda p: (lambda t, u: [('queue1', 1 - t), ('queue2', t * (1 - u)), ('queue3', t * u)])(doux((-p[:, 2] - .48) / .14), doux((-p[:, 2] - .64) / .12)), .06))
    for x, a, l, w, cb in ((0, 22, .86, .085, .42), (-.05, 14, .78, .08, .4), (.05, 14, .78, .08, .4), (-.1, 2, .62, .074, .34), (.1, 2, .62, .074, .34), (-.05, -14, .46, .066, .25), (.05, -14, .46, .066, .25)):
        t = np.radians(a); c.append(lame((x * .3, .81 + a * .0008, -.68), (x * 5, np.sin(t), -np.cos(t)), (np.sign(x) * 1.1, -1, -.2), l, w, .02, cb, 0, (FONCE, VIF, '#a978ff', '#c9a6ff', OR), 'queue3', .62, .9, k=.018))
    base = C.f; louve = constellation([(-.075, -.05), (-.045, .01), (.0, .03), (.045, .02), (.075, .055), (.06, -.03), (.01, -.045)], [(0, 1), (1, 2), (2, 3), (3, 4), (3, 5), (5, 6)], .0042, .015)
    for s, n in S2: C.lueurs += [(pose(base, louve, (s * .27, .585, -.275), (s, .1, -.05), ep=.0045, prof=.17), OR2, 'ar' + n, .0055), (pose(base, constellation([(-.03, .05), (.02, .0), (-.02, -.05), (.03, -.09)], [(0, 1), (1, 2), (2, 3)], .0042, .013), (s * .25, .6, .14), (s, .1, 0), ep=.0045, prof=.17), OR2, 'av' + n, .0055)]
    C.lueurs.append((pose(base, u2(oval2(0, .006, .011, .032), oval2(-.03, .012, .007, .02), oval2(.03, .012, .007, .02), oval2(-.055, .024, .0055, .013), oval2(.055, .024, .0055, .013)), (0, 1.255, .53), (0, .35, 1), ep=.0045, prof=.12), OR2, 'tete', .005))
    C.yeux(.084, 1.168, .043, .05, ('#5a2fd0', '#a86bff', '#ffd98a'), penche=14, coin=.32, regard=.35, lourd=.48, peau='#8a58ea')
    C.bouche(1.083, .028, .5, .5, forme='museau', trait=.004, z=.70, prof=.06)
    return C
from creatures_leiwchen import Cordon, Petale
def plumix4():
    """Plumoon, le loup de la lune : la robe couleur de nuit, un croissant d'argent derrière la tête, des ailes d'aurore boréale et des étoiles qui tournent"""
    C = plumix3(); C.taille = 1.42; C.garde = .15; fa = C.facettes; nuit, nuit2, argent = hexa('#1c2766'), hexa('#3b57b8'), hexa('#f4f8ff')
    def melange(t, l): r = l[0][1] + 0 * t; return sum((np.clip((t - a) / (b - a), 0, 1) * (y - x) for (a, x), (b, y) in zip(l, l[1:])), r)
    def lune(c):                                # le violet descend dans la nuit, le lilas devient argent, l'or reste
        def f(p):
            x = couleur(c, p); y = x @ np.array([.3, .59, .11]); or_ = np.clip((x[..., 0] - x[..., 2]) * 6, 0, 1)[..., None]; t = np.clip((y - .16) / .5, 0, 1)[..., None]
            n = melange(t, ((0, nuit), (.4, nuit2), (.72, hexa('#7fb2ff')), (1, argent))); return n * (1 - or_) + x * or_
        return f
    for z in C.chair: z.c = lune(z.c)
    AURORE = ('#24367f', '#2f8fc4', '#46e0c0', '#a8ffd9', '#ffe9ff')
    for s, n in S2:                             # la seconde paire d'ailes : plus basse, aux couleurs de l'aurore boréale
        for N, l0, l1, w, h, cs in ((7, .56, .3, .068, -.02, AURORE), (5, .3, .2, .056, .012, ('#3b57b8', '#6fc8e8', '#d6fff2'))):
            for i in range(N):
                t = i / (N - 1); a = np.radians(12 - 84 * (1 - t)); o = V(s * (.1 + .13 * t), .74 + .05 * t, -.08 - .1 * t); d = V(s * (.85 - .2 * (1 - t)), np.sin(a), -np.cos(a) * .8)
                fa.append(Petale(o, d, V(s * .7, .1, .6), l1 + (l0 - l1) * np.sin(np.pi * (.2 + .5 * t)), w, .019, .12, .08 * s, cs, 'aile' + n, .6, .7, attache=.5 if h < 0 else .2, nt=8, nu=7))
    # le croissant de lune, debout derrière la tête, et ses étoiles
    q = np.linspace(-1, 1, 41); a = np.radians(200 + 128 * q); e = U_((0, 1, -.12)); P = V(0, 1.24, .02) + .37 * (np.cos(a)[:, None] * V(1, 0, 0) + np.sin(a)[:, None] * e); D = P - V(0, 1.24, .02); D /= np.linalg.norm(D, axis=1)[:, None]
    C.lueurs.append(Cordon(P, .004 + .046 * (1 - q ** 2) ** .8, ('#ffe9a0', '#fffdf0'), 'cou', D))
    # la pierre de lune au front, dans son collier de plumes d'argent
    for x, l in ((0, .15), (-.035, .11), (.035, .11)): C.lueurs.append(Petale((x, 1.3 - abs(x) * .5, .45), (x * 7, 1, .1), (0, .1, 1), l, .026, .013, 0, 0, ('#7fe8ff', '#d8fbff', '#ffffff'), 'tete', .4, .8))
    # quatre étoiles tournent autour de lui
    C.infos['orbite'] = [0, .8, 0]
    for i, c in enumerate(('#fff3b0', '#a8ffe4', '#ffd0f4', '#ffffff')):
        a = i * np.pi / 2 + .5; o = V(np.sin(a) * .66, .72 + .12 * (i % 3), np.cos(a) * .66); C.os(f'orbite{i + 1}', o, 'torse')
        for k in range(5): b = k * 2 * np.pi / 5; C.lueurs.append(Petale(o, (np.sin(b), np.cos(b), 0), (0, 0, 1), .06, .021, .016, 0, 0, (c, '#ffffff', c), f'orbite{i + 1}', .3, .6, nt=5, nu=6))
    C.yeux(.084, 1.168, .043, .05, ('#1f7fc4', '#5fe6ff', '#f2ffd8'), penche=14, coin=.32, regard=.35, lourd=.48, peau='#33479e')
    return C
