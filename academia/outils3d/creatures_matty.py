"""Matty (la géométrie, bleu) : un bébé tatou à la carapace de cristal, dont les solides préférés tournent autour de lui."""
from creatures import *
BLEU, FONCE, CIEL, GLACE, NACRE, LUM = '#3f97f5', '#1f58b8', '#8ecbff', '#d6f0ff', '#f2fbff', '#a6f4ff'
def matty1():
    C = Creature(.98); C.pas = .0104
    C.os('torse', (0, .3, -.06)); C.os('cou', (0, .34, .14), 'torse'); C.os('tete', (0, .4, .2), 'cou')
    for s, n in S2:
        C.os('oreille' + n, (s * .09, .62, .2), 'tete')
        C.os('av' + n, (s * .13, .24, .1), 'torse'); C.os(f'av{n}2', (s * .145, .15, .09), 'av' + n); C.os(f'av{n}3', (s * .145, .07, .11), f'av{n}2')
        C.os('ar' + n, (s * .13, .24, -.2), 'torse'); C.os(f'ar{n}2', (s * .15, .15, -.18), 'ar' + n); C.os(f'ar{n}3', (s * .15, .07, -.2), f'ar{n}2')
    C.os('queue1', (0, .24, -.34), 'torse'); C.os('queue2', (0, .17, -.48), 'queue1'); C.os('queue3', (0, .17, -.62), 'queue2')
    c = C.chair; corps = degrade(1, .12, .34, NACRE, GLACE, CIEL)
    c += [F(ell((0, .27, -.07), (.185, .15, .26)), corps, 'torse'), F(cone((0, .32, .1), (0, .44, .19), .11, .115), CIEL, 'cou', .08)]
    crane = degrade(1, .36, .66, NACRE, GLACE, CIEL, '#5fb0fb')
    c += [F(ell((0, .515, .23), (.175, .148, .155)), crane, 'tete', .05), F(ell((0, .46, .265), (.16, .1, .125)), crane, 'tete', .07), F(cone((0, .445, .33), (0, .44, .44), .072, .05), degrade(2, .33, .46, GLACE, NACRE), 'tete', .05), F(ell((0, .467, .482), (.026, .019, .017)), '#24407f', 'tete', .008)]
    for s, n in S2:
        c += [lame((s * .09, .6, .2), (s * .62, 1, -.25), (s * .35, 0, 1), .265, .07, .02, -.12, 0, (CIEL, BLEU, FONCE), 'oreille' + n, .45, .8, k=.02, creux=.14, dedans='#f3c6ee')]
        q = degrade(1, .04, .2, BLEU, CIEL); c += patte(s, 'av' + n, (.125, .25, .1), (.145, .155, .085), (.145, .075, .1), (.148, .038, .125), (.074, .056, .05), q, BLEU, (.058, .04, .064), griffe=NACRE, dr=.025)
        c += patte(s, 'ar' + n, (.125, .25, -.2), (.15, .155, -.17), (.15, .075, -.195), (.153, .038, -.17), (.085, .062, .05), q, BLEU, (.058, .04, .064), griffe=NACRE, dr=.025)
        c.append(lame((s * .15, .47, .23), (s, -.25, -.45), (s * .3, .2, 1), .085, .036, .028, .1, 0, (GLACE, NACRE), 'tete', .4, k=.025))
    # la queue, en anneaux qui rapetissent
    A = [((0, .245, -.33), .07, 'queue1'), ((0, .215, -.395), .062, 'queue1'), ((0, .19, -.455), .054, 'queue2'), ((0, .175, -.51), .046, 'queue2'), ((0, .172, -.56), .039, 'queue3'), ((0, .18, -.605), .032, 'queue3')]
    c += [F(ell(o, (r, r, r * .62)), degrade(1, o[1] - r, o[1] + r, GLACE, CIEL, BLEU), j, .012) for o, r, j in A]; C.facettes.append(cristal((0, .185, -.62), (0, .55, -1), .15, .036, (BLEU, LUM), 'queue3', 6, .55))
    # la carapace : des dalles de cristal posées sur un dôme de lumière
    R = V(.232, .215, .3); O = V(0, .285, -.095); bas = -.1
    dome = lambda p: np.maximum(ell(tuple(O), tuple(R * .985))(p), O[1] - .022 - p[..., 1]); C.lueurs.append((dome, degrade(1, .2, .5, '#4fd4f5', LUM), 'torse', .013))
    teinte = lambda k: degrade(1, .2, .56, ('#1d4fae', '#2560c4', '#1a479c')[k % 3], ('#3f97f5', '#3388ea', '#57a9fa')[k % 3], ('#8ed0ff', '#74c0ff', '#a9dcff')[k % 3])
    for k, P in enumerate(alveoles(40, 1.1)):
        m = P.mean(0)
        if P[:, 1].max() < bas + .1 or (m[2] > .62 and m[1] < .45): continue
        P[:, 1] = np.maximum(P[:, 1], bas); m = P.mean(0); a = O + (m + (P - m) * .9) * R; b = O + (m + (P - m) * .84) * R * 1.055; d = O + (m + (P - m) * .52) * R * 1.105; N_ = len(P)
        C.facettes.append(Facettes([[a[i], a[(i + 1) % N_], b[(i + 1) % N_], b[i]] for i in range(N_)] + [[b[i], b[(i + 1) % N_], d[(i + 1) % N_], d[i]] for i in range(N_)] + [d], teinte(k), 'torse', O, '#d8f3ff', .07))
    # le bord de la carapace, une collerette de cristal
    C.facettes += [cristal((x, .5 - abs(x) * .55, -.02 - z), (x * 1.3, 1, -.5), l, r, (BLEU, '#e6fbff'), 'torse', 6, .5, tour=.3) for x, z, l, r in ((0, .1, .15, .034), (-.055, .02, .1, .025), (.06, .15, .105, .026))]
    # un petit losange de cristal au front
    f, n = surface(C.f, (0, .605, .8), (0, 0, -1)); C.facettes.append(Facettes(enveloppe([f + n * .016, f + V(0, .042, 0) - n * .004, f - V(0, .036, 0) + n * .002, f + V(.026, 0, -.002), f - V(.026, 0, .002)] ), (LUM, '#7fd6ff', '#e8fcff', '#5cc0ff'), 'tete', f - n * .03, '#ffffff', .1))
    for i, (g, r, cs) in enumerate((('cube', .052, (BLEU, '#6fb8ff', '#2b74d8')), ('octaedre', .056, ('#8be9ff', LUM, '#5fd0f5')), ('tetraedre', .058, ('#a99bff', '#c7bcff', '#8c7bf0')))):
        a = i * 2 * np.pi / 3 + .5; o = (np.sin(a) * .33, .67 + .05 * (i - 1), np.cos(a) * .33 - .28); C.os(f'orbite{i + 1}', o); C.facettes.append(solide(g, o, r, cs, f'orbite{i + 1}'))
    C.infos['orbite'] = [0, .67, -.28]
    C.yeux(.093, .522, .059, .071, ('#1d3f9e', '#2f9bf0', '#a8fff0'), penche=3, regard=.35, peau='#8ccaff')
    C.bouche(.432, .024, .5, .6, forme='museau', trait=.0036)
    return C


# ---------- ce que partagent les stades 2 et 3 ----------
def tete_matty(C, o, e, museau=.0, oreille=.34, couche=-.8, noir='#24407f'):
    """la tête, posée en o (entre les deux yeux, au milieu du crâne), à l'échelle e ; museau : ce qu'il a grandi ; les oreilles, longues, couchées vers l'arrière"""
    P = lambda x, y, z: (o[0] + e * x, o[1] + e * y, o[2] + e * z); r = lambda *a: tuple(e * x for x in a); m = museau
    crane = degrade(1, o[1] - .15 * e, o[1] + .15 * e, NACRE, GLACE, CIEL, '#5fb0fb'); c = C.chair
    c += [F(ell(P(0, .005, 0), r(.158, .138, .165)), crane, 'tete', .05 * e), F(ell(P(0, -.05, .045), r(.135, .09, .13)), crane, 'tete', .07 * e),
          F(cone(P(0, -.055, .1), P(0, -.075, .235 + m), .074 * e, .043 * e), degrade(2, o[2] + .1 * e, o[2] + .24 * e, GLACE, NACRE), 'tete', .05 * e), F(ell(P(0, -.052, .272 + m), r(.026, .02, .018)), noir, 'tete', .008)]
    for s, n in S2:
        C.os('oreille' + n, P(s * .085, .1, -.03), 'tete')
        c.append(lame(P(s * .085, .085, -.03), (s * .55, 1, couche), (s * .6, .1, 1), oreille * e, .066 * e, .02, .14, s * .04, (CIEL, BLEU, FONCE, FONCE), 'oreille' + n, .4, .9, k=.02, creux=.14, dedans='#f3c6ee'))
        c += [lame(P(s * .125, -.045 - .035 * i, -.005), (s, -.15 - .5 * i, -.75), (s * .4, .2, 1), (.13 - .025 * i) * e, .036 * e, .026 * e, .1, 0, (GLACE, NACRE), 'tete', .4, k=.02) for i in range(2)]
    return P
def ecaille(C, os, o, n, haut, w, h, ep, cs=(BLEU, '#2f7fe0', '#5aaafb', '#2567c9'), pointe=.5):      # une écaille de cristal, en fer de lance, posée sur la chair (à appeler quand elle est complète)
    n = U_(n); o, m = surface(C.f, V(*o) + n * .12, -n); n = U_(n + m); o = o + n * ep * .35; h_ = V(*haut); h_ = U_(h_ - (h_ @ n) * n); u = np.cross(h_, n); q = [o - h_ * h * .5 - n * ep, o - h_ * h * .2 + u * w - n * ep, o + h_ * h * .15 + u * w * .92 - n * ep, o + h_ * h * (.15 + pointe) , o + h_ * h * .15 - u * w * .92 - n * ep, o - h_ * h * .2 - u * w - n * ep]
    C.facettes.append(Facettes(enveloppe(q + [o + n * ep + h_ * h * .12, o + n * ep * .8 - h_ * h * .2]), list(cs), os, o - n * ep, '#a8dbff', .06))
def solides(C, centre, r, l):                  # les solides qui tournent autour : (genre, taille, couleurs, hauteur)
    for i, (g, t, cs, dy) in enumerate(l):
        a = i * 2 * np.pi / len(l) + .5; o = (np.sin(a) * r + centre[0], centre[1] + dy, np.cos(a) * r + centre[2]); C.os(f'orbite{i + 1}', o); C.facettes.append(solide(g, o, t, cs, f'orbite{i + 1}'))
    C.infos['orbite'] = list(centre)
CUBE, OCTA, TETRA, ICOSA = (BLEU, '#6fb8ff', '#2b74d8'), ('#8be9ff', LUM, '#5fd0f5'), ('#a99bff', '#c7bcff', '#8c7bf0'), ('#c9f6ff', '#8be9ff', '#f2fbff', '#b9ecff')
def losange(C, P, d, w):                       # le losange du front
    f, n = surface(C.f, P, d); C.facettes.append(Facettes(enveloppe([f + n * w * .6, f + V(0, w * 1.7, 0) - n * w * .3, f - V(0, w * 1.4, 0), f + V(w, 0, 0) - n * w * .2, f - V(w, 0, 0) - n * w * .2]), (LUM, '#7fd6ff', '#e8fcff', '#5cc0ff'), 'tete', f - n * w, '#ffffff', .1))

def matty2():
    """Calculor : un coureur fin, la carapace ouverte en bandes d'écailles qui se chevauchent, une lame de cristal par bande, une longue queue annelée"""
    C = Creature(1.2); C.pas = .0108; E_ = []
    C.os('torse', (0, .56, -.06)); C.os('cou', (0, .66, .17), 'torse'); C.os('tete', (0, .86, .29), 'cou')
    c = C.chair; corps = degrade(1, .42, .64, NACRE, GLACE, CIEL)
    c += [F(ell((0, .575, .1), (.125, .15, .15)), corps, 'torse'), F(ell((0, .59, -.08), (.112, .115, .2)), corps, 'torse', .08), F(ell((0, .58, -.25), (.125, .13, .125)), corps, 'torse', .08),
          F(tube([(0, .62, .13), (0, .74, .22), (0, .86, .27)], [.105, .076, .075]), degrade(2, .12, .3, CIEL, '#a9d8ff', GLACE), lambda p: (lambda t: [('torse', 1 - t), ('cou', t)])(doux((p[:, 1] - .6) / .1)), .06)]
    T_ = Creature(1); T_.chair = c[:3]; tronc = T_.f
    tete_matty(C, (0, .93, .3), .82, .035, .42, -1.)
    for s, n in S2:
        C.os('av' + n, (s * .095, .56, .13), 'torse'); C.os(f'av{n}2', (s * .108, .33, .1), 'av' + n); C.os(f'av{n}3', (s * .108, .11, .125), f'av{n}2')
        C.os('ar' + n, (s * .1, .56, -.25), 'torse'); C.os(f'ar{n}2', (s * .13, .36, -.19), 'ar' + n); C.os(f'ar{n}3', (s * .122, .15, -.32), f'ar{n}2')
        q = degrade(1, .05, .42, FONCE, BLEU, CIEL)
        c += patte(s, 'av' + n, (.09, .56, .12), (.108, .33, .09), (.108, .11, .12), (.11, .036, .15), (.078, .045, .034), q, FONCE, (.046, .036, .062), griffe=NACRE, dr=.021)
        c += patte(s, 'ar' + n, (.09, .56, -.24), (.128, .37, -.175), (.12, .15, -.325), (.122, .036, -.275), (.108, .062, .034), q, FONCE, (.046, .036, .062), griffe=NACRE, dr=.021)
        E_ += [('av' + n, (s * .165, .535, .125), (s, .25, .15), (0, -1, -.25), .062, .15, .02), (f'av{n}2', (s * .125, .255, .137), (s * .5, 0, 1), (0, -1, .1), .034, .13, .014)]
        E_.append(('ar' + n, (s * .185, .47, -.215), (s, .1, .1), (0, -1, .25), .056, .17, .018)); E_.append((f'ar{n}2', (s * .135, .235, -.225), (s * .5, 0, 1), (0, -1, -.6), .03, .12, .014))
    # la carapace : sept bandes de cinq écailles, chacune couvrant le pied de la suivante
    Z = np.linspace(.155, -.40, 8); ray = lambda z: (.142 + .02 * np.cos((z + .1) * 7), .152 + .022 * np.cos((z + .1) * 6)); O = lambda z: V(0, .585 + .0 * z, z)
    dome = lambda p: np.maximum(np.maximum(tronc(p) - .01, .575 - p[..., 1] + .35 * np.abs(p[..., 0])), np.abs(p[..., 2] + .09) - .21); C.lueurs.append((dome, degrade(1, .5, .72, '#4fd4f5', LUM), 'torse', .012))
    def pt(z, a, h): rx, ry = ray(z); return O(z) + V(np.sin(a) * (rx + h), np.cos(a) * (ry + h), 0)
    B = np.radians(np.linspace(-104, 104, 6))
    for i in range(7):
        z0, z1 = Z[i], Z[i + 1] - .02
        for j in range(5):
            a0, a1 = B[j] + .035, B[j + 1] - .035; am = (a0 + a1) / 2; dz = (z1 - z0); bas = [pt(z0, a0, .0), pt(z0, a1, .0), pt(z0 + dz * .72, a1, .012), pt(z1 - .018, am, .018), pt(z0 + dz * .72, a0, .012)]
            haut = [pt(z0 - .004, a0 + .05, .02), pt(z0 - .004, a1 - .05, .02), pt(z0 + dz * .70, a1 - .06, .036), pt(z1 - .01, am, .044), pt(z0 + dz * .70, a0 + .06, .036)]
            k = (i + j) % 3; t = degrade(1, .46, .78, ('#1d4fae', '#2560c4', '#1a479c')[k], ('#3f97f5', '#3388ea', '#57a9fa')[k], ('#8ed0ff', '#74c0ff', '#a9dcff')[k])
            C.facettes.append(Facettes([[bas[q], bas[(q + 1) % 5], haut[(q + 1) % 5], haut[q]] for q in range(5)] + [haut], t, 'torse', O((z0 + z1) / 2), '#d8f3ff', .08))
        l = (.13, .19, .23, .21, .17, .13, .09)[i]; C.facettes.append(cristal(pt((z0 + z1) / 2, 0, .015), (0, 1, -.95), l, .03 + l * .05, (BLEU, '#e6fbff'), 'torse', 6, .62, tour=.5, plat=1.5))
    # la queue : des anneaux qui filent, une pointe taillée
    q = tube([(0, .6, -.36), (0, .53, -.54), (0, .47, -.74), (0, .52, -.94), (0, .64, -1.06)], [1, 1], 15); T = np.linspace(0, 1, 14); K = [V(0, .6, -.36), V(0, .53, -.54), V(0, .47, -.74), V(0, .52, -.94), V(0, .64, -1.06)]
    for i in range(4): C.os(f'queue{i + 1}', K[i], f'queue{i}' if i else 'torse')
    for t in T:
        u = t * 4; i = min(int(u), 3); u -= i; a, b = K[i], K[i + 1]; pr, su = K[max(i - 1, 0)], K[min(i + 2, 4)]; o = .5 * (2 * a + (b - pr) * u + (2 * pr - 5 * a + 4 * b - su) * u * u + (3 * a - pr - 3 * b + su) * u ** 3); r = .068 - .042 * t
        c.append(F(ell(tuple(o), (r, r, max(r * .8, .032))), degrade(1, o[1] - r, o[1] + r, GLACE, CIEL, BLEU), f'queue{i + 1}', .013))
        if 0 < t < .95 and int(t * 13 + .5) % 2 == 0: C.facettes.append(cristal(o + V(0, r * .7, 0), (0, 1, -.9), .05 + r * .7, r * .32, (BLEU, '#c9f3ff'), f'queue{i + 1}', 5, .6))
    C.facettes.append(cristal((0, .625, -1.04), (0, .85, -.6), .25, .05, (BLEU, LUM), 'queue4', 6, .6)); C.facettes += [cristal((s * .012, .635, -1.05), (s * .75, .6, -.5), .14, .03, (BLEU, LUM), 'queue4', 6, .6) for s in (-1, 1)]
    for e in E_: ecaille(C, *e)
    losange(C, (0, 1.0, .9), (0, 0, -1), .021)
    solides(C, (0, 1.0, -.25), .36, (('cube', .05, CUBE, 0), ('octaedre', .056, OCTA, .06), ('tetraedre', .058, TETRA, -.04), ('icosaedre', .05, ICOSA, .1)))
    C.yeux(.074, .932, .043, .054, ('#1d3f9e', '#2f9bf0', '#a8fff0'), penche=9, coin=.26, regard=.35, lourd=.4, peau='#8ccaff')
    C.bouche(.857, .021, .5, .6, forme='museau', trait=.0034, z=.57, prof=.045)
    return C

def matty3():
    """Titan-Maths : une cathédrale de cristal en marche ; un dôme géodésique d'où jaillit une gerbe de flèches, un long cou, une queue terminée par un grand solide"""
    C = Creature(1.42); C.pas = .0128; C.erreur = .005; C.garde = .18; E_ = []
    C.os('torse', (0, .58, -.12)); C.os('cou', (0, .72, .2), 'torse'); C.os('tete', (0, 1.1, .42), 'cou')
    c = C.chair; corps = degrade(1, .34, .66, NACRE, GLACE, CIEL)
    c += [F(ell((0, .58, .1), (.215, .22, .2)), corps, 'torse'), F(ell((0, .57, -.18), (.25, .2, .32)), corps, 'torse', .09),
          F(tube([(0, .66, .16), (0, .84, .32), (0, 1.02, .38), (0, 1.12, .41)], [.17, .115, .092, .09]), degrade(1, .66, 1.1, CIEL, '#a9d8ff', GLACE), lambda p: (lambda t: [('torse', 1 - t), ('cou', t)])(doux((p[:, 1] - .66) / .16)), .08)]
    tete_matty(C, (0, 1.19, .44), .93, .06, .52, -1.15)
    for s, n in S2:
        C.os('av' + n, (s * .19, .5, .16), 'torse'); C.os(f'av{n}2', (s * .215, .3, .14), 'av' + n); C.os(f'av{n}3', (s * .215, .12, .16), f'av{n}2')
        C.os('ar' + n, (s * .19, .5, -.36), 'torse'); C.os(f'ar{n}2', (s * .23, .3, -.31), 'ar' + n); C.os(f'ar{n}3', (s * .225, .12, -.36), f'ar{n}2')
        q = degrade(1, .05, .4, FONCE, BLEU, CIEL)
        c += patte(s, 'av' + n, (.17, .52, .15), (.215, .3, .13), (.215, .12, .16), (.218, .055, .19), (.125, .09, .082), q, FONCE, (.094, .058, .098), griffe=NACRE, dr=.038, k=.06)
        c += patte(s, 'ar' + n, (.17, .52, -.35), (.23, .31, -.29), (.225, .12, -.36), (.228, .055, -.325), (.14, .1, .082), q, FONCE, (.094, .058, .098), griffe=NACRE, dr=.038, k=.06)
        for j, (y, z, w, h) in enumerate(((.47, .19, .085, .2), (.33, .195, .066, .16))): E_.append(('av' + n if j == 0 else f'av{n}2', (s * (.285 if j == 0 else .27), y, z), (s, .2, .5), (0, -1, 0), w, h, .026))
        E_.append((f'av{n}3', (s * .235, .15, .245), (s * .3, .2, 1), (0, 1, 0), .056, .12, .02)); E_.append((f'ar{n}2', (s * .315, .3, -.27), (s, .1, .3), (0, -1, 0), .07, .18, .024))
    # le dôme géodésique
    R = V(.335, .32, .43); O = V(0, .6, -.17); bas = -.12
    dome = lambda p: np.maximum(ell(tuple(O), tuple(R * .985))(p), O[1] - .036 - p[..., 1]); C.lueurs.append((dome, degrade(1, .5, .9, '#4fd4f5', LUM), 'torse', .02))
    teinte = lambda k: degrade(1, .5, .98, ('#173f92', '#1d50ad', '#143a86')[k % 3], ('#3f97f5', '#3388ea', '#57a9fa')[k % 3], ('#a6dcff', '#8ccfff', '#c4eaff')[k % 3])
    for k, P in enumerate(alveoles(52, 1.1)):
        m = P.mean(0)
        if P[:, 1].max() < bas + .1 or (m[2] > .7 and m[1] < .4): continue
        P[:, 1] = np.maximum(P[:, 1], bas); m = P.mean(0); a = O + (m + (P - m) * .91) * R; b = O + (m + (P - m) * .85) * R * 1.05; pic = O + m * R * (1.13 if m[1] < .75 else 1.09); N_ = len(P)
        C.facettes.append(Facettes([[a[i], a[(i + 1) % N_], b[(i + 1) % N_], b[i]] for i in range(N_)], teinte(k), 'torse', O)); C.facettes.append(Facettes([[b[i], b[(i + 1) % N_], pic] for i in range(N_)], teinte(k), 'torse', O, '#d8f3ff', .07))      # chaque dalle est une petite pyramide
    # la gerbe de flèches, comme un orgue de cristal
    for x, z, dx, dz, l, r in ((0, -.16, 0, -.34, .62, .066), (-.1, -.13, -.3, -.28, .47, .054), (.1, -.13, .3, -.28, .47, .054), (0, -.02, 0, .0, .4, .05), (0, -.3, 0, -.75, .47, .056), (-.19, -.18, -.68, -.36, .33, .044), (.19, -.18, .68, -.36, .33, .044), (-.1, -.28, -.42, -.8, .34, .042), (.1, -.28, .42, -.8, .34, .042), (-.09, -.0, -.32, .1, .25, .036), (.09, -.0, .32, .1, .25, .036), (0, -.44, 0, -1.2, .28, .042)):
        y = O[1] + R[1] * np.sqrt(max(0, 1 - (x / R[0]) ** 2 - ((z - O[2]) / R[2]) ** 2)); C.facettes.append(cristal((x, y - .02, z), (dx, 1, dz), l, r, ('#2f86e8', '#8fd4ff', '#f4fdff') if x else ('#2a6fd6', '#eafcff'), 'torse', 6, .42, tour=.3 + x * 3))
    # un plastron d'écailles, de la gorge au poitrail
    for y, n_, w, h in ((.97, 2, .06, .19), (.86, 3, .078, .24), (.73, 4, .09, .27)):
        for i in range(n_): u = (i - (n_ - 1) / 2) / 2; E_.append(('cou', (u * .16, y + abs(u) * .05, .42 - abs(u) * .06), (u * 1.5, .1, 1), (u * -.3, -1, .1), w, h, .03, ((BLEU, '#2f7fe0', '#5aaafb'), ('#5fb0fb', '#3f97f5', '#8ecbff'), ('#8ecbff', '#5fb0fb', '#c4eaff'))[(y > .8) + (y > .9)]))
    for e in E_: ecaille(C, *e)
    # la queue et son grand solide
    K = [V(0, .58, -.54), V(0, .46, -.7), V(0, .4, -.88), V(0, .46, -1.05)]
    for i in range(3): C.os(f'queue{i + 1}', K[i], f'queue{i}' if i else 'torse')
    for t in np.linspace(0, 1, 9):
        u = t * 3; i = min(int(u), 2); u -= i; a, b = K[i], K[i + 1]; pr, su = K[max(i - 1, 0)], K[min(i + 2, 3)]; o = .5 * (2 * a + (b - pr) * u + (2 * pr - 5 * a + 4 * b - su) * u * u + (3 * a - pr - 3 * b + su) * u ** 3); r = .115 - .06 * t
        c.append(F(ell(tuple(o), (r, r, max(r * .62, .045))), degrade(1, o[1] - r, o[1] + r, GLACE, CIEL, BLEU), f'queue{i + 1}', .015))
        if t < .9: C.facettes.append(cristal(o + V(0, r * .7, 0), (0, 1, -.8), .06 + r * .7, r * .3, (BLEU, '#c9f3ff'), f'queue{i + 1}', 5, .6))
    C.facettes.append(solide('icosaedre', (0, .52, -1.16), .125, ('#3f97f5', '#6fb8ff', '#2b74d8', '#8ed0ff', LUM), 'queue3', deg=(10, 20, 0)))
    losange(C, (0, 1.275, 1.), (0, 0, -1), .03)
    solides(C, (0, 1.24, -.28), .56, (('cube', .066, CUBE, 0), ('octaedre', .076, OCTA, .1), ('tetraedre', .078, TETRA, -.05), ('icosaedre', .07, ICOSA, .14), ('cube', .045, ICOSA, -.1)))
    C.yeux(.085, 1.19, .043, .052, ('#1d3f9e', '#2f9bf0', '#a8fff0'), penche=11, coin=.3, regard=.35, lourd=.48, peau='#8ccaff')
    C.bouche(1.107, .026, .5, .5, forme='museau', trait=.0038, z=.765, prof=.05)
    return C
from creatures_leiwchen import Cordon
def matty4():
    """Dodécamat, le gardien des formes : le poil de neige, des cristaux du violet au blanc cerclés d'or, deux ailes de cristal, et les cinq solides réguliers ; le dodécaèdre d'or flotte sur sa tête"""
    C = matty3(); C.taille = 1.42; C.garde = .19; neige = hexa('#fdfcff')
    def poil(c):                                # le bleu clair devient neige, le bleu profond devient violet
        def f(p): x = couleur(c, p); y = np.clip((x @ np.array([.3, .59, .11]) - .34) / .3, 0, 1)[..., None]; return hexa('#5a48c8') * (1 - y) * .6 + x * (1 - y) * .4 + (neige * .82 + x * .18) * y
        return f
    for z in C.chair: z.c = poil(z.c)
    G = [hexa(c) for c in ('#3b1f9e', '#5b4fe0', '#5aa8ff', '#a8f4ff', '#ffffff')]
    def prisme(c):
        def f(p): x = couleur(c, p); t = np.clip((x @ np.array([.3, .59, .11]) - .12) / .8, 0, .9999) * 4; i = t.astype(int); k = (t - i)[..., None]; g = np.stack(G); return g[i] * (1 - k) + g[i + 1] * k
        return f
    C.facettes = [x for x in C.facettes if not str(x.os).startswith('orbite')]
    for x in C.facettes: x.c = [prisme(c) for c in x.c] if isinstance(x.c, (list, tuple)) else prisme(x.c); x.bord = '#ffd97a' if x.os in ('torse', 'cou') else x.bord
    for s, n in S2:                             # les ailes : deux éventails de grands cristaux plats
        A = 'aile' + n; C.os(A, (s * .17, .78, .02), 'torse')
        for i, (a, l, r) in enumerate(((82, .5, .062), (60, .66, .072), (38, .7, .074), (16, .6, .068), (-6, .44, .058))):
            t = np.radians(a); d = U_((s * np.cos(t) * .95, np.sin(t), -.42)); o = V(s * .16, .76, .0) + d * .06 + V(0, 0, -.022 * i)
            x = cristal(o, d, l, r, ('#6a4fe8', '#7fc4ff', '#f6fdff'), A, 6, .45, '#ffffff', .52, .4); x.bord = '#ffd97a'; C.facettes.append(x)
            if i < 4: t = np.radians(a - 11); d = U_((s * np.cos(t) * .95, np.sin(t), -.3)); x = cristal(V(s * .17, .76, .03 - .02 * i), d, l * .52, r * .72, ('#b9a4ff', '#ffd9f4', '#ffffff'), A, 6, .45, '#ffffff', .52, .4); C.facettes.append(x)
    # derrière la tête, un cadre d'or à douze côtés : autant que le dodécaèdre a de faces
    q = np.radians(np.arange(12) * 30 + 15); P = V(0, 1.24, .2) + .3 * (np.cos(q)[:, None] * V(1, 0, 0) + np.sin(q)[:, None] * U_((0, 1, -.15)))
    for k in range(12): C.lueurs.append(Cordon([P[k], P[(k + 1) % 12]], .0115, ('#ffd24a', '#fff0a8'), 'tete')); C.facettes.append(solide('octaedre', tuple(P[k]), .026, ('#ffffff', '#d8fbff', '#ffe9a0'), 'tete', '#ffd97a'))
    # le dodécaèdre d'or, au-dessus du front
    C.facettes.append(solide('dodecaedre', (0, 1.47, .4), .088, ('#ffc53d', '#ffd766', '#ffb32e', '#ffe89a'), 'tete', '#fffbe0', (12, 20, 0)))
    # les cinq solides réguliers font la ronde
    for i, (g, t, cs) in enumerate((('tetraedre', .1, ('#ff7a6b', '#ff9a8c', '#f0584a')), ('cube', .088, ('#57c96b', '#7fe08f', '#3da952')), ('octaedre', .082, ('#a98bff', '#c7b2ff', '#8c66f0')), ('dodecaedre', .09, ('#ffc53d', '#ffe08a', '#ffae1c')), ('icosaedre', .09, ('#3fc0ff', '#8fe0ff', '#1f98e0')))):
        a = i * 2 * np.pi / 5 + .5; o = next(p for m, p, _ in C._os if m == f'orbite{i + 1}'); C.facettes.append(solide(g, tuple(o), t, cs, f'orbite{i + 1}'))
    C.yeux(.085, 1.19, .043, .052, ('#3b1f9e', '#7a5cff', '#ffd97a'), penche=11, coin=.3, regard=.35, lourd=.48, peau='#d9ddff')
    return C
