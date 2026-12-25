"""Bärli (la pierre, brun et vert des runes) : un ourson tout rond, des dalles moussues sur les épaules, des runes qui veillent."""
from creatures import *
import modeles as M
BRUN, FONCE, CREME, ROC, ROC2, MOUSSE, RUNE = '#b2743f', '#7a4825', '#f3d6a6', '#8f9aa6', '#5f6b78', '#6fb84f', '#9dffc4'
def rocher(o, r, os, graine, aplat=.6, n=(0, 1, 0), c=(ROC, '#7d8995', '#a3adb6', '#6f7b87')):   # un bloc taillé, à arêtes claires
    g = np.random.default_rng(graine); P = g.normal(size=(10, 3)); P = P / L(P)[:, None] * (.88 + .12 * g.random((10, 1))) * r; u, w, d = repere(n); return Facettes(enveloppe(V(*o) + P[:, :1] * u + P[:, 1:2] * w + P[:, 2:] * d * aplat), list(c), os, o, '#b4bec6', .1)
def barli1():
    C = Creature(.95); C.pas = .0108
    C.os('torse', (0, .32, -.04)); C.os('cou', (0, .42, .12), 'torse'); C.os('tete', (0, .48, .16), 'cou')
    for s, n in S2:
        C.os('oreille' + n, (s * .16, .73, .13), 'tete')
        C.os('av' + n, (s * .14, .3, .12), 'torse'); C.os(f'av{n}2', (s * .155, .18, .115), 'av' + n); C.os(f'av{n}3', (s * .155, .08, .13), f'av{n}2')
        C.os('ar' + n, (s * .13, .29, -.2), 'torse'); C.os(f'ar{n}2', (s * .165, .18, -.17), 'ar' + n); C.os(f'ar{n}3', (s * .16, .08, -.21), f'ar{n}2')
    C.os('queue1', (0, .36, -.32), 'torse')
    pelage = degrade(1, .16, .5, CREME, '#c98d55', BRUN, '#93592e'); c = C.chair
    c += [F(ell((0, .335, .06), (.19, .18, .17)), pelage, 'torse'), F(ell((0, .32, -.15), (.205, .195, .19)), pelage, 'torse', .1), F(ell((0, .45, .04), (.13, .08, .13)), BRUN, 'torse', .08), F(cone((0, .42, .1), (0, .53, .15), .14, .14), BRUN, 'cou', .08)]
    crane = degrade(1, .44, .78, '#d39a63', BRUN, '#93592e')
    c += [F(ell((0, .62, .17), (.215, .18, .18)), crane, 'tete', .05), F(ell((0, .55, .2), (.225, .125, .15)), crane, 'tete', .08), F(ell((0, .53, .335), (.098, .075, .09)), CREME, 'tete', .045), F(ell((0, .5, .32), (.07, .05, .07)), CREME, 'tete', .04), F(ell((0, .578, .412), (.036, .025, .02)), '#3a2016', 'tete', .008)]
    for s, n in S2:
        o = (s * .165, .765, .12); c += [F(ell(o, (.075, .078, .046)), BRUN, 'oreille' + n, .03), F(ell((o[0] + s * .002, o[1] - .003, o[2] + .034), (.045, .047, .02)), CREME, 'oreille' + n, .008)]
        for i, (a, l) in enumerate(((-8, .19), (-34, .19), (-60, .16))): t = np.radians(a); c.append(lame((s * (.14 - .02 * i), .575 - .035 * i, .18), (s * np.cos(t), np.sin(t), -.28), (s * .5, .1, 1), l, .066, .048, .08, s * -.12, (BRUN, '#c98d55', CREME), 'tete', .42, k=.026))
        q = degrade(1, .05, .24, FONCE, '#93592e', BRUN); c += patte(s, 'av' + n, (.135, .31, .11), (.155, .18, .1), (.155, .085, .12), (.158, .046, .15), (.1, .076, .066), q, FONCE, (.074, .048, .08), 3, griffe='#d9dfe3', dr=.029, k=.06)
        c += patte(s, 'ar' + n, (.125, .3, -.19), (.165, .19, -.155), (.16, .09, -.205), (.165, .046, -.175), (.12, .086, .066), q, FONCE, (.074, .048, .078), 3, griffe='#d9dfe3', dr=.029, k=.06)
    c += [lame((x, .76, .18), (x * 8, 1, .1), (0, 0, 1), l, .044, .036, .2, 0, ('#93592e', BRUN, '#c98d55'), 'tete', .4, k=.02) for x, l in ((0, .14), (-.045, .11), (.045, .11))]
    c += [lame((x, .44, .2 - abs(x) * .3), (x * 2, -1, .3), (x * 2, .2, 1), l, .07, .045, -.12, 0, (BRUN, '#dfae74', CREME), 'cou', .42, k=.026) for x, l in ((0, .22), (-.08, .19), (.08, .19))]
    c += [F(ell((0, .38, -.335), (.06, .06, .05)), '#93592e', 'queue1', .03)] + [lame((x, .4, -.35), (x * 8, .5, -1), (0, 1, .3), .08, .03, .025, 0, 0, (BRUN, CREME), 'queue1', k=.015) for x in (-.03, 0, .03)]
    # les dalles de pierre sur l'échine et les épaules, leur mousse et leurs runes
    C.facettes += [rocher((0, .555, -.0), .175, 'torse', 3, .6, (0, 1, -.1)), rocher((0, .535, -.185), .155, 'torse', 8, .62, (0, 1, -.3)), rocher((0, .455, -.31), .105, 'torse', 5, .6, (0, .7, -.8))]
    for s, n in S2: C.facettes.append(rocher((s * .195, .455, .04), .15, 'av' + n, 11 if s > 0 else 4, .55, (s * .8, .65, .05)))
    m = lambda o, r: F(M_mousse(o, r), degrade(1, o[1] - r * .4, o[1] + r * .5, '#3f8a3a', MOUSSE, '#a5dd6a'), 'torse')
    for x in [m((.005, .655, .0), .09), m((0, .618, -.2), .07)]: C.facettes.append((x.f, x.c, 'torse', .0075))
    for s, n in S2: C.facettes.append((M_mousse((s * .2, .53, .035), .062), degrade(1, .5, .57, '#3f8a3a', MOUSSE, '#a5dd6a'), 'av' + n, .0075))
    C.facettes += [(lame((x, .69, .0), (dx, 1, .1), (dx * .4, .1, 1), .12, .036, .009, .1, 0, ('#4c9a3c', '#8bd45e'), 'torse', .5).f, degrade(1, .69, .8, '#4c9a3c', '#a5dd6a'), 'torse', .0055) for x, dx in ((-.004, -.75), (.008, .75))]
    # runes d'invention : un sapin, une montagne, une source
    e = .0075; sapin = u2(seg2((0, -.045), (0, .045), e), ligne2([(-.028, -.002), (0, .026), (.028, -.002)], e), ligne2([(-.028, -.028), (0, 0), (.028, -.028)], e)); mont = u2(ligne2([(-.045, -.025), (-.012, .03), (.01, -.002), (.024, .016), (.045, -.025)], e))
    base = C.f
    for s, n in S2: C.lueurs += [(pose(base, sapin, (s * .24, .25, -.17), (s, .25, -.05), ep=.0045, prof=.16), RUNE, 'ar' + n, .005)]
    C.lueurs.append((pose(base, mont, (0, .735, .33), (0, .45, 1), ep=.0045, prof=.14), RUNE, 'tete', .005))
    C.yeux(.108, .618, .062, .073, ('#1f6b45', '#3fc07c', '#c8ffb0'), penche=2, regard=.35, peau='#a96c38')
    C.bouche(.512, .038, .45, .55, forme='museau')
    return C
def M_mousse(o, r): g = [boule((o[0] + r * .62 * np.cos(a) * q, o[1] + h * r, o[2] + r * .75 * np.sin(a) * q), r * z) for a, q, h, z in ((0, 0, -.1, .55), (.3, 1, -.3, .42), (1.4, 1.05, -.28, .46), (2.6, 1, -.34, .4), (3.7, 1.1, -.28, .43), (5., 1, -.3, .46))]; return M.union(g, r * .5)


# ---------- ce que partagent les stades 2 et 3 ----------
def tete_barli(C, o, e, m=.0, barbe=0.):
    """la tête d'ours, en o, à l'échelle e ; m : ce que le museau a grandi ; barbe : longueur des mèches du menton"""
    P = lambda x, y, z: (o[0] + e * x, o[1] + e * y, o[2] + e * z); r = lambda *a: tuple(e * x for x in a); c = C.chair; crane = degrade(1, o[1] - .15 * e, o[1] + .15 * e, '#d39a63', BRUN, '#93592e')
    c += [F(ell(P(0, .01, 0), r(.175, .145, .165)), crane, 'tete', .05 * e), F(ell(P(0, -.05, .03), r(.175, .105, .135)), crane, 'tete', .07 * e), F(cone(P(0, -.06, .12), P(0, -.082, .22 + m), .088 * e, .06 * e), CREME, 'tete', .045 * e), F(ell(P(0, -.042, .272 + m), r(.038, .027, .02)), '#3a2016', 'tete', .008)]
    for s, n in S2:
        C.os('oreille' + n, P(s * .125, .1, -.03), 'tete'); c += [F(ell(P(s * .13, .13, -.035), r(.056, .06, .034)), BRUN, 'oreille' + n, .03 * e), F(ell(P(s * .132, .127, -.01), r(.033, .036, .016)), CREME, 'oreille' + n, .008)]
        for i, (a, l) in enumerate(((-12, .17), (-38, .19), (-64, .19 + barbe * .5))): t = np.radians(a); c.append(lame(P(s * (.12 - .02 * i), -.03 - .035 * i, .0), (s * np.cos(t), np.sin(t), -.5), (s * .5, .1, 1), l * e, .064 * e, .042 * e, .08, s * -.12, (BRUN, '#c98d55', CREME), 'tete', .42, k=.022))
    if barbe: c += [lame(P(x, -.1, .1 - abs(x) * .5), (x * 3, -1, .05), (x * 2, .1, 1), barbe * e * (1 - abs(x) * 3), .056 * e, .045 * e, -.1, 0, ('#c98d55', CREME, '#fff0d0'), 'tete', .42, k=.02) for x in (0, -.055, .055)]
    return P
def sapin3(o, h, os, dirn=(0, 1, 0), vert=('#2f7a3c', '#3f9448', '#276a35'), etages=3, tour=0.):      # un petit sapin taillé à facettes
    u, w, d = repere(dirn); o = V(*o); l = [cristal(o - d * h * .1, d, h * .35, h * .05, ('#6b4226', '#8a5a34'), os, 5, .1, bord=None)]
    for i in range(etages):
        b = h * (.16 + .25 * i); r = h * (.27 - .062 * i); a = np.arange(7) * 2 * np.pi / 7 + tour + i * .4; P = [o + d * b + (u * np.cos(x) + w * np.sin(x)) * r for x in a]; top = o + d * min(h, b + h * .42)
        l.append(Facettes([[P[j], P[(j + 1) % 7], top] for j in range(7)] + [P], list(vert), os, o + d * (b + h * .1), '#7cc866', .1))
    return l
def pic(o, d, h, r, os, graine, neige=.42, n=7):      # un sommet : ses pans de roche, son bonnet de neige
    g = np.random.default_rng(graine); u, w, d = repere(d); o = V(*o); a = np.arange(n) * 2 * np.pi / n + g.random() * 2; som = o + d * h
    bas = [o + (u * np.cos(x) + w * np.sin(x)) * r * (.85 + .3 * g.random()) - d * h * .1 for x in a]; mi = [o + d * h * (.36 + .16 * g.random()) + (u * np.cos(x + .25) + w * np.sin(x + .25)) * r * (.52 + .2 * g.random()) for x in a]
    l = [Facettes([[bas[i], bas[(i + 1) % n], mi[i]] for i in range(n)] + [[mi[i], bas[(i + 1) % n], mi[(i + 1) % n]] for i in range(n)] + [[mi[i], mi[(i + 1) % n], som] for i in range(n)], ['#8f9aa6', '#7d8995', '#a3adb6', '#6f7b87', '#97a2ad'], os, o + d * h * .3, '#b4bec6', .06)]
    if neige:
        k = [m + (som - m) * (1 - neige / .6 * (.75 + .5 * g.random())) for m in mi]; ext = [q + (q - (o + d * ((q - o) @ d))) * .16 + d * h * .01 for q in k]; dents = [(ext[i] + ext[(i + 1) % n]) / 2 - (som - mi[i]) * (.16 if i % 2 else .02) for i in range(n)]; s2 = som + d * h * .035
        l.append(Facettes([[ext[i], dents[i], s2] for i in range(n)] + [[dents[i], ext[(i + 1) % n], s2] for i in range(n)], ['#ffffff', '#eef6fb', '#dfeaf3'], os, o + d * h * .6, '#ffffff', .08))
    return l
def menhir(o, d, h, r, os, graine, cs=('#7d8995', '#b9c3cb')):      # une pierre levée, un peu de travers
    g = np.random.default_rng(graine); u, w, d = repere(d); o = V(*o); P = [o + d * h * t + (u * np.cos(x) * 1. + w * np.sin(x) * .62) * r * q * (.88 + .24 * g.random()) for t, q in ((-.12, 1.), (.5, .95), (.86, .66)) for x in np.arange(6) * np.pi / 3 + .3] + [o + d * h + u * r * .15]
    return Facettes(enveloppe(P), degrade(1, o[1], o[1] + h, *cs), os, o + d * h * .4, '#cdd6dc', .1)
TOUFFE = lambda o, r: (M_mousse(o, r), degrade(1, o[1] - r * .4, o[1] + r * .5, '#3f8a3a', MOUSSE, '#a5dd6a'))
def runes(): e = .0085; return u2(seg2((0, -.05), (0, .05), e), ligne2([(-.032, -.002), (0, .03), (.032, -.002)], e), ligne2([(-.032, -.032), (0, 0), (.032, -.032)], e)), ligne2([(0, .05), (.028, .02), (-.02, -.01), (.018, -.045)], e), u2(ligne2([(-.05, -.028), (-.014, .034), (.011, -.002), (.027, .018), (.05, -.028)], e))

def barli2():
    """Bärfurst : un jeune ours haut sur pattes, une bosse au garrot, une rangée de pierres levées de la nuque à la croupe, les premiers sapins aux épaules"""
    C = Creature(1.2); C.pas = .0108; C.erreur = .0024
    C.os('torse', (0, .56, -.06)); C.os('cou', (0, .68, .2), 'torse'); C.os('tete', (0, .82, .34), 'cou'); c = C.chair; pelage = degrade(1, .36, .7, CREME, '#c98d55', BRUN, '#93592e')
    c += [F(ell((0, .6, .1), (.165, .2, .17)), pelage, 'torse'), F(ell((0, .7, .02), (.13, .13, .16)), '#93592e', 'torse', .08), F(ell((0, .57, -.1), (.14, .15, .2)), pelage, 'torse', .1), F(ell((0, .56, -.27), (.155, .165, .15)), pelage, 'torse', .09), F(tube([(0, .68, .14), (0, .77, .26), (0, .84, .34)], [.14, .115, .105]), BRUN, lambda p: (lambda t: [('torse', 1 - t), ('cou', t)])(doux((p[:, 1] - .64) / .12)), .08)]
    tete_barli(C, (0, .9, .38), .9, .0, .0)
    for s, n in S2:
        C.os('av' + n, (s * .13, .56, .12), 'torse'); C.os(f'av{n}2', (s * .15, .32, .09), 'av' + n); C.os(f'av{n}3', (s * .15, .11, .12), f'av{n}2')
        C.os('ar' + n, (s * .125, .54, -.27), 'torse'); C.os(f'ar{n}2', (s * .165, .34, -.2), 'ar' + n); C.os(f'ar{n}3', (s * .155, .13, -.3), f'ar{n}2'); q = degrade(1, .06, .42, FONCE, '#93592e', BRUN)
        c += patte(s, 'av' + n, (.12, .58, .11), (.15, .32, .08), (.15, .11, .115), (.153, .046, .15), (.105, .07, .056), q, FONCE, (.068, .046, .082), griffe='#d9dfe3', dr=.027, k=.06)
        c += patte(s, 'ar' + n, (.115, .54, -.26), (.163, .35, -.185), (.153, .13, -.305), (.157, .046, -.255), (.135, .085, .056), q, FONCE, (.066, .046, .08), griffe='#d9dfe3', dr=.027, k=.06)
        c += [lame((s * (.17 - .02 * i), .36 - .045 * i, .06), (s * .5, -.75, -.8), (s, .2, -.2), .13, .04, .03, .05, 0, ('#93592e', BRUN, '#c98d55'), f'av{n}2', .42, k=.02) for i in range(2)]
        # l'épaule de pierre, sa mousse et son sapin
        A = 'av' + n; C.facettes += [rocher((s * .185, .66, .1), .145, 'torse', 11 if s > 0 else 4, .62, (s * .85, .6, .1)), rocher((s * .205, .545, .125), .09, A, 21 if s > 0 else 9, .55, (s, .15, .2)), (*TOUFFE((s * .195, .745, .09), .075), 'torse', .0085)] + sapin3((s * .2, .765, .085), .26 if s > 0 else .22, 'torse', (s * .22, 1, -.08), tour=s)
    c += [lame((x, .72, .3 - abs(x) * .7), (x * 2, -1, .18), (x * 2, .2, 1), l, .07, .045, -.1, 0, (BRUN, '#dfae74', CREME), 'cou', .42, k=.026) for x, l in ((0, .27), (-.08, .23), (.08, .23))]
    c += [lame((x, 1.0, .36), (x * 7, 1, -.35), (0, .3, 1), l, .036, .03, .16, 0, ('#93592e', BRUN, '#c98d55'), 'tete', .42, k=.02) for x, l in ((0, .1), (-.04, .08), (.04, .08))]
    C.os('queue1', (0, .6, -.4), 'torse'); c += [F(ell((0, .6, -.405), (.055, .055, .05)), '#93592e', 'queue1', .03)] + [lame((x, .61, -.42), (x * 7, -.1, -1), (0, 1, .1), .11, .034, .028, -.1, 0, (BRUN, CREME), 'queue1', k=.018) for x in (-.03, 0, .03)]
    # les pierres levées, du garrot à la croupe
    for i, (y, z, h, r, dz) in enumerate(((.79, .075, .27, .098, .02), (.78, -.085, .36, .118, -.2), (.69, -.24, .26, .1, -.42), (.65, -.365, .16, .072, -.8))): C.facettes.append(menhir((0, y, z), (0, 1, dz), h, r, 'torse', 30 + i))
    for o, r in (((.05, .8, .02), .06), ((-.055, .74, -.1), .066), ((.05, .71, -.225), .055)): C.facettes.append((*TOUFFE(o, r), 'torse', .0085))
    base = C.f; sap, vague, mont = runes()
    for s, n in S2: C.lueurs += [(pose(base, sap, (s * .24, .5, -.25), (s, .15, -.05), ep=.005, prof=.16), RUNE, 'ar' + n, .0055), (pose(base, vague, (s * .2, .26, .13), (s * .75, 0, .7), ep=.005, prof=.09), RUNE, f'av{n}2', .0055)]
    C.lueurs.append((pose(base, dep2(lambda x, y: mont(x * 1.25, y * 1.25) / 1.25, 0, 0), (0, .985, .52), (0, .45, 1), ep=.0045, prof=.1), RUNE, 'tete', .005))
    C.yeux(.083, .905, .044, .052, ('#1f6b45', '#3fc07c', '#c8ffb0'), penche=7, coin=.24, regard=.35, lourd=.38, peau='#a96c38')
    C.bouche(.803, .03, .45, .5, forme='museau', trait=.0042, z=.635, prof=.055)
    return C

def barli3():
    """Kaiserbär : l'ours-montagne ; une chaîne de sommets enneigés sur le dos, une forêt sur les épaules, et deux torrents de lumière qui descendent des neiges"""
    C = Creature(1.42); C.pas = .0132; C.erreur = .006; C.garde = .13
    C.os('torse', (0, .58, -.1)); C.os('cou', (0, .74, .26), 'torse'); C.os('tete', (0, .88, .44), 'cou'); c = C.chair; pelage = degrade(1, .3, .82, CREME, '#c98d55', BRUN, '#8a5229')
    c += [F(ell((0, .62, .12), (.25, .26, .23)), pelage, 'torse'), F(ell((0, .76, -.0), (.21, .17, .23)), '#8a5229', 'torse', .1), F(ell((0, .57, -.17), (.235, .22, .27)), pelage, 'torse', .11), F(ell((0, .55, -.38), (.225, .215, .19)), pelage, 'torse', .1), F(tube([(0, .74, .18), (0, .85, .34), (0, .92, .44)], [.2, .16, .13]), BRUN, lambda p: (lambda t: [('torse', 1 - t), ('cou', t)])(doux((p[:, 1] - .7) / .14)), .1)]
    tete_barli(C, (0, .98, .5), 1., .015, .2)
    for s, n in S2:
        C.os('av' + n, (s * .2, .52, .15), 'torse'); C.os(f'av{n}2', (s * .23, .31, .13), 'av' + n); C.os(f'av{n}3', (s * .23, .12, .16), f'av{n}2')
        C.os('ar' + n, (s * .19, .5, -.38), 'torse'); C.os(f'ar{n}2', (s * .24, .31, -.32), 'ar' + n); C.os(f'ar{n}3', (s * .235, .12, -.39), f'ar{n}2'); q = degrade(1, .06, .44, FONCE, '#8a5229', BRUN)
        c += patte(s, 'av' + n, (.18, .56, .14), (.23, .31, .12), (.23, .12, .155), (.233, .058, .195), (.16, .115, .096), q, FONCE, (.108, .06, .112), 4, griffe='#d9dfe3', dr=.034, k=.07)
        c += patte(s, 'ar' + n, (.17, .5, -.37), (.24, .32, -.3), (.235, .12, -.39), (.238, .058, -.34), (.18, .125, .096), q, FONCE, (.106, .06, .108), 4, griffe='#d9dfe3', dr=.034, k=.07)
        c += [lame((s * (.29 - .03 * i), .37 - .05 * i, .1 - .02 * i), (s * .4, -.85, -.55), (s, .2, -.1), .17, .056, .04, .05, 0, ('#8a5229', BRUN, '#c98d55'), f'av{n}2', .42, k=.026) for i in range(3)]
        # les contreforts des épaules et leur forêt
        A = 'av' + n; C.facettes += [rocher((s * .27, .7, .13), .2, 'torse', 11 if s > 0 else 4, .62, (s * .85, .6, .1)), rocher((s * .315, .53, .15), .125, A, 21 if s > 0 else 9, .5, (s, .1, .2)), (*TOUFFE((s * .27, .815, .12), .115), 'torse', .0105), (*TOUFFE((s * .345, .625, .15), .06), A, .0105)]
        for x, y, z, h in ((.25, .84, .13, .3), (.325, .8, .07, .23), (.3, .8, .2, .21), (.2, .84, .22, .18)): C.facettes += sapin3((s * x, y, z), h, 'torse', (s * .16, 1, 0), tour=x * 9)
        for x, y, z, h in ((.2, .72, -.4, .2), (.245, .67, -.31, .16)): C.facettes += sapin3((s * x, y, z), h, 'torse', (s * .3, 1, -.2), tour=x * 9)
        C.facettes.append((*TOUFFE((s * .21, .7, -.37), .09), 'torse', .0105))
        # un bracelet de pierres
        for i in range(5): a = np.radians(-75 + 37 * i); C.facettes.append(rocher((s * .23 + np.sin(a) * .115, .205 + .01 * (i % 2), .145 + np.cos(a) * .115), .06, f'av{n}2', 40 + i, .7, (np.sin(a), .1, np.cos(a))))
    c += [lame((x, .8, .38 - abs(x) * .75), (x * 1.6, -1, .16), (x * 2, .2, 1), l, .095, .06, -.1, 0, (BRUN, '#dfae74', CREME), 'cou', .42, k=.034) for x, l in ((0, .36), (-.11, .33), (.11, .33))]
    C.os('queue1', (0, .58, -.55), 'torse'); c += [F(ell((0, .58, -.555), (.075, .075, .065)), '#8a5229', 'queue1', .04)] + [lame((x, .6, -.57), (x * 6, -.15, -1), (0, 1, .1), .14, .046, .036, -.1, 0, (BRUN, CREME), 'queue1', k=.022) for x in (-.04, 0, .04)]
    # la chaîne de montagnes
    for i, (x, y, z, dx, dz, h, r, n_) in enumerate(((0, .8, -.12, 0, -.06, .72, .25, .44), (-.13, .8, .04, -.16, .06, .46, .17, .4), (.14, .78, -.02, .2, .04, .4, .16, .38), (.1, .74, -.3, .16, -.2, .5, .19, .4), (-.12, .74, -.27, -.18, -.16, .4, .17, .36), (0, .68, -.46, 0, -.42, .3, .15, .3))): C.facettes += pic((x, y, z), (dx, 1, dz), h, r, 'torse', 50 + i, n_)
    # trois pierres au front, comme une couronne venue toute seule
    f, n0 = surface(C.f, (0, 1.4, .5), (0, -1, 0)); C.facettes += [menhir((x, f[1] - .012 - abs(x) * .25, .5 - abs(x) * .3), (x * 4, 1, -.12), h, r, 'tete', 60 + int(x * 100)) for x, h, r in ((0, .14, .036), (-.06, .1, .03), (.06, .1, .03))]
    # les torrents : ils descendent des neiges sur les flancs et finissent en remous
    base = C.f; sap, vague, mont = runes(); eau = u2(ligne2([(.02 * np.sin(q * 19), q) for q in np.linspace(.26, -.075, 22)], np.linspace(.022, .013, 21)), dep2(spirale2(.05, .013, 1.4), .0, -.11), ligne2([(.056 + .015 * np.sin(q * 19), q) for q in np.linspace(.2, .03, 12)], .0065), ligne2([(-.05 + .015 * np.sin(q * 19), q) for q in np.linspace(.16, .0, 12)], .0065))
    for s, n in S2: C.lueurs += [(pose(base, eau, (s * .32, .56, -.13), (s, .22, 0), ep=.007, prof=.2), degrade(1, .4, .85, RUNE, '#d6fff0'), 'torse', .0065), (pose(base, sap, (s * .36, .42, -.36), (s, .1, -.05), ep=.006, prof=.18), RUNE, 'ar' + n, .0065)]
    C.lueurs.append((pose(base, mont, (0, 1.075, .66), (0, .45, 1), ep=.005, prof=.12), RUNE, 'tete', .0055))
    C.yeux(.092, .985, .044, .05, ('#1f6b45', '#3fc07c', '#c8ffb0'), penche=8, coin=.28, regard=.35, lourd=.46, peau='#a96c38')
    C.bouche(.87, .034, .4, .5, forme='museau', trait=.0048, z=.795, prof=.06)
    return C
from creatures_leiwchen import Cordon, Petale
from creatures_cavalin import champ, etoile, poser
def barli4():
    """Sternbär, l'ours des étoiles : la robe d'une forêt la nuit, des sommets d'améthyste et d'or, une aurore boréale entre les cimes, la Grande Ourse sur les flancs et trois îles qui volent"""
    C = barli3(); C.taille = 1.42; C.garde = .15; G = [hexa(c) for c in ('#0f3238', '#1c5a5c', '#3f9384', '#ffe2ae', '#fff6dd')]
    def nuit(c):                                # le brun devient sapin de nuit, la crème reste chaude
        def f(p): x = couleur(c, p); t = np.clip((x @ np.array([.3, .59, .11]) - .26) / .6, 0, .9999) * 4; i = t.astype(int); k = (t - i)[..., None]; g = np.stack(G); return g[i] * (1 - k) + g[i + 1] * k
        return f
    def roche(c):                               # la pierre grise devient améthyste, la neige rosit ; les sapins restent verts
        def f(p):
            x = couleur(c, p); y = (x @ np.array([.3, .59, .11]))[..., None]; gris = np.clip(1 - (x.max(-1) - x.min(-1)) * 5, 0, 1)[..., None]; t = np.clip((y - .35) / .55, 0, 1)
            a = np.where(t < .6, hexa('#4a3a9c') * (1 - t / .6) + hexa('#a58cff') * t / .6, hexa('#a58cff') * (1 - (t - .6) / .4) + hexa('#fff3fb') * (t - .6) / .4); return x * (1 - gris) + a * gris
        return f
    for z in C.chair: z.c = nuit(z.c)
    for x in C.facettes:
        if type(x) is Facettes: x.c = [roche(c) for c in x.c] if isinstance(x.c, (list, tuple)) else roche(x.c); x.bord = '#ffe08a' if x.bord and x.os == 'torse' else x.bord
    # l'aurore : un rideau de lumière qui serpente au-dessus du dos
    u = np.linspace(-1, 1, 25)
    for i, t in enumerate(u):
        a = t * 1.25; o = V(np.sin(a) * .52, 1.08 + .1 * np.cos(a * 2.6), -.2 - .3 * np.cos(a) + .05 * np.sin(t * 9)); l = .34 + .1 * np.sin(t * 7 + 1)
        C.lueurs.append(Petale(o, (np.sin(a) * .25, 1, -.12), (np.sin(a), .1, -np.cos(a)), l * (1 - .45 * abs(t) ** 3), .034, .008, .06, .05 * np.sin(t * 9), ('#2fe0a0', '#4ff0d0', '#7fc8ff', '#c79aff', '#ffb3ec'), 'torse', .35, .7, nt=7, nu=6))
    # l'étoile du sommet
    for k in range(4): b = k * np.pi / 2; C.lueurs.append(Petale((0, 1.6, -.16), (np.sin(b), np.cos(b), 0), (0, 0, 1), .13 if k % 2 == 0 else .085, .024, .02, 0, 0, ('#fff6c8', '#ffe27a'), 'torse', .2, .6, nt=6, nu=6))
    # la Grande Ourse, sept étoiles d'or reliées, sur chaque flanc : la casserole
    C.lueurs = [x for x in C.lueurs if not (isinstance(x, tuple) and str(x[2]).startswith('ar'))]; ourse = [(-.15, .15), (-.09, .155), (-.035, .125), (.015, .085), (.015, .015), (.1, -.005), (.12, .07)]
    for s, n in S2:
        d = U_((-s, -.12, 0)); O_ = lambda x, y: V(s * .7, .5 + y, -.36 + x)
        P, N = poser(C.f, [O_(*q) for q in ourse], d)
        for i, j in ((0, 1), (1, 2), (2, 3), (3, 4), (4, 5), (5, 6), (6, 3)):
            M_, W = poser(C.f, [O_(*(np.array(ourse[i]) * (1 - q) + np.array(ourse[j]) * q)) for q in np.linspace(0, 1, 5)], d); C.lueurs.append(Cordon(M_ + W * .05, .006, ('#ffe27a', '#fff6c8'), 'ar' + n, W))
        for i in range(7): C.lueurs.append(etoile(P[i] + N[i] * .052, N[i], .04, 'ar' + n, '#fff3b0'))
    # trois îles volantes tournent autour de lui, chacune avec son sapin
    C.infos['orbite'] = [0, .8, 0]; C.infos['droites'] = 1      # des îles restent à l'endroit
    for i in range(3):
        a = i * 2 * np.pi / 3 + .5; o = V(np.sin(a) * .74, .78 + .13 * i, np.cos(a) * .74); m = f'orbite{i + 1}'; C.os(m, tuple(o), 'torse')
        r = menhir(tuple(o + V(0, .02, 0)), (0, -1, 0), .12, .06, m, 70 + i, ('#7a62d8', '#cbb8ff')); C.facettes += [r, (*TOUFFE(tuple(o + V(0, .022, 0)), .062), m, .0105)] + sapin3(tuple(o + V(0, .03, 0)), .13, m)
    C.yeux(.092, .985, .044, .05, ('#a86a10', '#ffc53d', '#fff3b0'), penche=8, coin=.28, regard=.35, lourd=.46, peau='#1c5a5c')
    return C
