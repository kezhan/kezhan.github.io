"""Poussik (la nature, vert et rose) : un bébé dragon des bois à la crête de pétales, petits bois bourgeonnants, oreilles et longue queue en feuilles."""
from creatures import *
VERT, FONCE, TENDRE, ROSE, ROSE2, POLLEN = '#55cb68', '#2f9a4b', '#d9f5a8', '#ff86b6', '#d93b85', '#fff2a0'
def poussik1():
    C = Creature(1.0); C.pas = .0102
    C.os('torse', (0, .32, -.04)); C.os('cou', (0, .4, .09), 'torse'); C.os('tete', (0, .53, .14), 'cou')
    for s, n in S2:
        C.os('av' + n, (s * .095, .3, .09), 'torse'); C.os(f'av{n}2', (s * .13, .18, .06), 'av' + n); C.os(f'av{n}3', (s * .13, .075, .1), f'av{n}2')
        C.os('ar' + n, (s * .1, .28, -.17), 'torse'); C.os(f'ar{n}2', (s * .155, .19, -.1), 'ar' + n); C.os(f'ar{n}3', (s * .15, .085, -.18), f'ar{n}2'); C.os('oreille' + n, (s * .13, .71, .11), 'tete'); C.os('aile' + n, (s * .085, .385, -.045), 'torse')
    C.os('queue1', (0, .28, -.27), 'torse'); C.os('queue2', (0, .16, -.46), 'queue1'); C.os('queue3', (0, .17, -.66), 'queue2'); C.os('queue4', (0, .34, -.79), 'queue3')
    peau = degrade(1, .16, .44, '#8be07a', VERT, '#3bb055'); c = C.chair
    c += [F(ell((0, .32, .03), (.125, .135, .13)), peau, 'torse'), F(ell((0, .3, -.12), (.145, .135, .15)), peau, 'torse', .09), F(cone((0, .39, .07), (0, .55, .13), .088, .08), VERT, 'cou', .08)]
    crane = degrade(1, .5, .8, '#7ddb74', VERT, '#3bb055')
    c += [F(ell((0, .665, .16), (.18, .15, .155)), crane, 'tete', .06), F(ell((0, .605, .2), (.17, .095, .13)), crane, 'tete', .07), F(ell((0, .59, .32), (.098, .062, .085)), TENDRE, 'tete', .05), F(ell((0, .565, .3), (.08, .045, .08)), TENDRE, 'tete', .03), F(miroir(ell((.034, .628, .385), (.016, .012, .014))), '#8be07a', 'tete', .02), F(miroir(ell((.036, .628, .401), (.0075, .006, .005))), '#23703a', 'tete', .003)]
    # ventre en écailles tendres
    for i, (y, z, w) in enumerate(((.4, .165, .06), (.335, .165, .078), (.262, .14, .085), (.205, .085, .085))): c.append(F(ell((0, y, z - .03), (w, .05, .055), (('x', 18 - 30 * i),)), degrade(1, .17, .42, '#f3ffd0', TENDRE), 'torse' if i else 'cou', .007))
    # l'échine en fleur : des pétales par paires, de la nuque à la queue, et entre eux des étamines qui brillent
    E_ = [(.765, .06, .19, .068, 'tete'), (.655, .035, .22, .08, 'cou'), (.52, .0, .24, .088, 'cou'), (.435, -.085, .24, .088, 'torse'), (.405, -.185, .21, .078, 'torse'), (.335, -.28, .165, .062, 'torse'), (.25, -.375, .12, .046, 'queue1')]
    for i, (y, z, l, w, j) in enumerate(E_):
        d = V(0, .85, -.75) if i > 2 else V(0, .62 + .1 * i, -.95)
        for s in (-1, 1): r = lame((s * .012, y - .02, z), (s * .52, d[1], d[2]), (s * -.75, .55, .35), l, w, .02, -.2, 0, ('#ec4a92', '#ff74ab', '#ff94be', '#ffc9df'), j, .62, .6); C.lueurs.append((r.f, r.c, r.os, .009))
        if i % 2 == 0:
            for x in (-.03, .03): o = V(0, y, z); p = o + U_((x * 6, d[1] + .12, d[2])) * l * .8; C.lueurs += [(cone(tuple(o), tuple(p), .005, .0045), '#ffd36a', j, .005), (boule(tuple(p), .0135), POLLEN, j, .0055)]
    for s, n in S2:
        # de petits bois, leur feuille et leur bouton
        c += [F(tube([(s * .07, .77, .13), (s * .095, .86, .115), (s * .14, .94, .09)], [.03, .024, .015]), degrade(1, .77, .95, '#8a5a34', '#b98250'), 'tete', .015), F(tube([(s * .092, .845, .118), (s * .06, .9, .125), (s * .055, .935, .13)], [.02, .017, .012], 6), degrade(1, .8, .95, '#8a5a34', '#b98250'), 'tete', .012)]
        c += [lame((s * .14, .93, .092), (s * .8, .9, -.1), (s * -.2, .2, 1), .11, .036, .013, .1, 0, (VERT, '#b5ee74'), 'tete', .45, k=.008), F(ell((s * .054, .952, .132), (.022, .026, .022)), degrade(1, .93, .975, ROSE2, ROSE, '#ffd0e2'), 'tete', .006)]
        # une oreille-feuille, longue et tombante
        c.append(lame((s * .13, .71, .11), (s, .16, -.35), (s * -.1, .35, 1), .28, .075, .018, -.12, s * .16, (VERT, '#5fd070', '#b5ee74'), 'oreille' + n, .5, .8, k=.02, creux=.12, dedans='#c9f58f'))
        c += patte(s, 'av' + n, (.095, .3, .085), (.135, .185, .05), (.132, .08, .095), (.135, .036, .125), (.062, .042, .036), degrade(1, .05, .26, '#a9e86a', VERT), '#a9e86a', (.05, .036, .06), griffe='#fff3d6', dr=.022)
        c += patte(s, 'ar' + n, (.1, .28, -.16), (.158, .19, -.09), (.152, .085, -.175), (.155, .036, -.135), (.092, .062, .038), degrade(1, .05, .26, '#a9e86a', VERT), '#a9e86a', (.052, .036, .064), griffe='#fff3d6', dr=.023)
        for a, l in ((38, .2), (4, .16)): q = np.radians(a); c.append(lame((s * .085, .385, -.045), (s * np.cos(q), np.sin(q), -.75), (s * -.3, .5, 1), l, .055, .015, .1, 0, (FONCE, VERT, '#b5ee74'), 'aile' + n, .5, .8, k=.014))      # des bourgeons d'ailes
    P = [(0, .3, -.24), (0, .21, -.38), (0, .145, -.52), (0, .16, -.68), (0, .3, -.79), (0, .4, -.8)]
    def qf(p): z, y = p[:, 2], p[:, 1]; a, b, d = doux((-.38 - z) / .14), doux((-.58 - z) / .12), doux((y - .22) / .12) * (z < -.65); return [('queue1', 1 - a), ('queue2', a * (1 - b)), ('queue3', a * b * (1 - d)), ('queue4', a * b * d)]
    c.append(F(tube(P, [.085, .062, .046, .036, .028, .02], 18), degrade(1, .1, .3, '#8be07a', VERT), qf, .06))
    c += [lame((0, .37, -.8), (0, 1, -.12), (0, 0, -1), .4, .115, .017, .18, 0, (FONCE, VERT, '#7ddb74', '#c6f26b'), 'queue4', .42, .85, k=.01, nervure='#d6ffa0', creux=.12)] + [lame((0, .35, -.8), (s, .75, -.1), (0, 0, -1), .2, .06, .015, .15, 0, (FONCE, VERT, '#a9e86a'), 'queue4', .45, k=.01, nervure='#d6ffa0') for s in (-1, 1)]
    base = C.f; C.lueurs.append((pose(base, u2(*[oval2(0, 0, .009, .009)] + [oval2(np.sin(a) * .021, np.cos(a) * .021, .0085, .0085) for a in np.arange(5) * 2 * np.pi / 5]), (0, .755, .3), (0, .35, 1), ep=.004, prof=.14), POLLEN, 'tete', .0045))
    C.yeux(.1, .67, .06, .073, ('#b3246e', '#ff6aa8', '#ffd9a0'), penche=5, regard=.3, peau='#49b75d')
    C.bouche(.573, .052, .32, .42)
    return C

# ---------- les grands ----------
from creatures_leiwchen import Cordon, Petale, devant, poser
BOIS, BOIS2, CREME, SAPIN = '#7a4e2d', '#b98250', '#fff3d6', '#1f7a44'
FEUILLE = (SAPIN, FONCE, VERT, '#a9e86a'); JEUNE = (FONCE, VERT, '#b5ee74')
def feuille(o, d, face, l, w, os, cs=JEUNE, **k): return Petale(o, d, face, l, w, k.pop('ep', .012), k.pop('courbe', .12), k.pop('cote', 0), cs, os, k.pop('ventre', .42), k.pop('bout', .85), nervure=k.pop('nervure', '#d6ffa0'), creux=k.pop('creux', .14), attache=k.pop('attache', .1), **k)
def fleur(C, o, n, r, os, cs=('#e8408c', '#ff86b6', '#ffd0e2'), N=5, tour=0., coeur=.26):
    """une fleur des bois : des pétales ouverts autour d'un cœur de pollen qui brille"""
    u, w, n = repere(n); o = V(*o)
    for i in range(N): a = 2 * np.pi * i / N + tour; d = u * np.cos(a) + w * np.sin(a); C.facettes.append(Petale(o, d + n * .45, n - d * .3, r, r * .46, r * .1, .2, 0, cs, os, .62, .6, nt=6, nu=6, creux=.12))
    C.lueurs.append(Petale(o - n * r * .02, n, u, r * .42, r * coeur, r * coeur, 0, 0, ('#ffc53d', POLLEN), os, .5, .5, nt=5, nu=6))
def ramure(C, s, troncs, os='tete', c=(BOIS, BOIS2)):   # des bois fins : une suite de branches (points, grosseur au pied)
    for P, r in troncs: P = [(s * x, y, z) for x, y, z in P]; q = courbe3(P, 4 * len(P)); C.facettes.append(Cordon(q, np.linspace(r, r * .42, len(q)), c, os, nu=6))
def courbe3(pts, n):                           # une courbe souple qui passe par les points
    p = np.array(pts, float); q = np.vstack([2 * p[0] - p[1], p, 2 * p[-1] - p[-2]]); c = []
    for t in np.linspace(0, len(p) - 1, n): i = min(int(t), len(p) - 2); t -= i; a, b, d, e = q[i:i + 4]; c.append(.5 * (2 * b + (d - a) * t + (2 * a - 5 * b + 4 * d - e) * t * t + (3 * b - a - 3 * d + e) * t ** 3))
    return np.array(c)
def liane(C, base, centre, dep, tours, haut, os, r=.008, feuilles=9, l=.05, sens=1, graine=1, portee=.3):
    """du lierre enroulé sur la chair : centre, une suite de points au cœur du membre ; dep : l'angle de départ ; haut : l'axe autour duquel il tourne"""
    n = int(16 * tours) + 8; K = courbe3(centre, n); u, w, h = repere(haut); a = dep + sens * np.linspace(0, tours * 2 * np.pi, n); d = np.cos(a)[:, None] * u + np.sin(a)[:, None] * w; P, N = poser(base, K + d * portee, -d); C.facettes.append(Cordon(P + N * r * .5, r, (BOIS2, FONCE), os, N, nu=5)); G = np.random.default_rng(graine); T = np.gradient(P, axis=0)
    for i in np.linspace(1, n - 1, feuilles).astype(int): t = U_(T[i]); b = np.cross(N[i], t) * G.choice([-1, 1]); C.facettes.append(feuille(P[i], b * .8 + t * .5 + N[i] * .35, N[i], l * G.uniform(.85, 1.2), l * .48, os, ventre=.32, nt=6, nu=6, courbe=-.1))
def aile(C, s, n, bras, plumes, os):           # une aile de feuilles : une branche, et de grandes feuilles qui se couvrent
    q = courbe3([(s * x, y, z) for x, y, z in bras], 14); C.facettes.append(Cordon(q, np.linspace(.026, .009, 14), (BOIS, BOIS2), os, nu=6))
    for t, d, l, w in plumes: i = t * 13; j = min(int(i), 12); o = q[j] * (1 - i + j) + q[j + 1] * (i - j); C.facettes.append(feuille(o, (s * d[0], d[1], d[2]), (s * .75, -.15, .6), l, w, os, FEUILLE, nt=13, onde=(5, .13), ep=.014, courbe=.1, cote=-.1 * s, creux=.16))

def poussik2():
    """le dragon des bois : long cou, ailes de feuilles qui se déplient, ramure en fleur et crête de pétales"""
    C = Creature(1.2); C.pas = .0122
    C.os('torse', (0, .5, -.04)); C.os('cou', (0, .57, .13), 'torse'); C.os('tete', (0, .86, .22), 'cou')
    for s, n in S2:
        C.os('av' + n, (s * .09, .48, .12), 'torse'); C.os(f'av{n}2', (s * .115, .29, .085), 'av' + n); C.os(f'av{n}3', (s * .115, .09, .125), f'av{n}2')
        C.os('ar' + n, (s * .095, .47, -.21), 'torse'); C.os(f'ar{n}2', (s * .14, .31, -.13), 'ar' + n); C.os(f'ar{n}3', (s * .13, .13, -.25), f'ar{n}2'); C.os('oreille' + n, (s * .1, .98, .19), 'tete'); C.os('aile' + n, (s * .08, .6, .02), 'torse')
    Q = [(0, .49, -.28), (0, .42, -.5), (.02, .37, -.7), (.07, .42, -.87), (.12, .58, -.96), (.13, .71, -.96)]
    for i in range(4): C.os(f'queue{i + 1}', [(0, .48, -.3), Q[1], Q[2], Q[3]][i], f'queue{i}' if i else 'torse')
    peau = degrade(1, .32, .64, '#8be07a', VERT, '#35a952'); c, fa, lu = C.chair, C.facettes, C.lueurs
    c += [F(ell((0, .5, .1), (.115, .14, .135)), peau, 'torse'), F(ell((0, .485, -.08), (.115, .118, .17)), peau, 'torse', .1), F(ell((0, .475, -.21), (.12, .12, .125)), peau, 'torse', .08), F(tube([(0, .54, .11), (0, .68, .185), (0, .8, .2), (0, .9, .215)], [.1, .078, .066, .066], 8), degrade(1, .6, .9, VERT, '#35a952'), 'cou', .08)]
    corps = champ(c[:4]); i0 = len(c); crane = degrade(1, .86, 1.06, '#7ddb74', VERT, '#35a952')
    c += [F(ell((0, .955, .225), (.128, .108, .118)), crane, 'tete', .06), F(ell((0, .912, .26), (.118, .072, .11)), crane, 'tete', .06), F(ell((0, .892, .375), (.07, .046, .092), (('x', 6),)), TENDRE, 'tete', .055), F(ell((0, .868, .35), (.058, .034, .085)), TENDRE, 'tete', .03), F(miroir(ell((.027, .92, .45), (.014, .0105, .013))), '#8be07a', 'tete', .018), F(miroir(ell((.03, .921, .462), (.0065, .005, .0045))), '#23703a', 'tete', .003)]
    tete = champ(c[i0:])
    for i, (y, z, w) in enumerate(((.77, .262, .038), (.705, .262, .045), (.635, .262, .056), (.56, .25, .068), (.485, .228, .076), (.415, .175, .078))): c.append(F(ell((0, y, z - .032), (w, .043, .046), (('x', 14 - 20 * max(i - 2, 0)),)), degrade(1, .38, .75, '#f3ffd0', TENDRE), 'torse' if i > 2 else 'cou', .007))
    for s, n in S2:
        # la ramure, ses boutons et ses feuilles
        ramure(C, s, [([(.05, 1.035, .2), (.08, 1.098, .17), (.15, 1.142, .13), (.17, 1.209, .1)], .02), ([(.082, 1.098, .17), (.06, 1.142, .19), (.065, 1.179, .2)], .012), ([(.13, 1.131, .145), (.19, 1.139, .14), (.23, 1.172, .13)], .012)])
        fa += [feuille((s * .17, 1.198, .102), (s * .5, 1, -.2), (s * -.3, .2, 1), .1, .034, 'tete'), feuille((s * .225, 1.164, .132), (s * 1, .5, .1), (0, .3, 1), .08, .028, 'tete'), feuille((s * .115, 1.120, .15), (s * -.2, 1, -.5), (0, .3, 1), .075, .026, 'tete')]
        fleur(C, (s * .064, 1.183, .203), (s * -.1, .7, .7), .036, 'tete'); fleur(C, (s * .105, 1.045, .235), (s * .8, .6, .6), .04, 'tete', tour=.5)
        fa.append(feuille((s * .1, .975, .185), (s, .1, -.45), (s * -.1, .45, 1), .25, .066, 'oreille' + n, (VERT, '#5fd070', '#b5ee74'), nt=11, courbe=-.14, cote=.12 * s, creux=.2, dedans='#c9f58f'))
        q = degrade(1, .08, .4, '#a9e86a', VERT); c += patte(s, 'av' + n, (.09, .48, .11), (.118, .295, .075), (.116, .1, .12), (.119, .038, .15), (.07, .045, .035), q, '#a9e86a', (.05, .037, .062), griffe=CREME, dr=.0225)
        c += patte(s, 'ar' + n, (.09, .47, -.2), (.14, .315, -.12), (.132, .135, -.245), (.135, .038, -.205), (.1, .06, .036), q, '#a9e86a', (.052, .037, .066), griffe=CREME, dr=.0235)
        for (x, y, z), j, l in (((.15, .36, -.17), 'ar', .13), ((.12, .28, .04), 'av', .11), ((.135, .16, -.252), f'ar', .1)): fa.append(feuille((s * x, y, z), (s * .5, .45, -1), (s, .3, .3), l, .036, j + n + '2', nt=7, nu=6))
        aile(C, s, n, [(.03, .54, .05), (.17, .74, -.03), (.29, .84, -.13)], [(.35, (.35, -.3, -1), .3, .07), (.55, (.45, .05, -1), .37, .085), (.78, (.5, .42, -.9), .42, .095), (.96, (.5, .85, -.62), .42, .09)], 'aile' + n)
    # la crête : des pétales de lumière par paires, de la nuque à la queue
    for i in range(10):
        t = i / 9; y, z = np.interp(t, [0, .2, .42, .6, .8, 1], [1.02, .88, .69, .635, .62, .55]), np.interp(t, [0, .2, .42, .6, .8, 1], [.13, .13, .1, .02, -.14, -.31]); l = .1 + .085 * np.sin(np.pi * (t * .8 + .2)); d = V(0, .55 + .4 * t, -1); j = 'tete' if i < 1 else 'cou' if i < 5 else 'torse' if i < 9 else 'queue1'
        for s in (-1, 1): lu.append(Petale((s * .008, y - .025, z + .01), (s * .42, d[1], d[2]), (s * -.75, .55, .35), l, .044, .014, -.22, 0, ('#ec4a92', '#ff74ab', '#ff94be', '#ffd6e6'), j, .62, .6))
        if i % 3 == 1: p = V(0, y, z) + U_((0, d[1] + .25, d[2])) * l * .85; lu += [Cordon([V(0, y - .02, z), (V(0, y, z) + p) / 2 + V(0, .008, 0), p], .0045, '#ffd36a', j, nu=4), (boule(tuple(p), .012), POLLEN, j, .0085)]
    q = queue(Q); c.append(F(tube(Q, [.088, .066, .05, .038, .028, .02], 18), degrade(1, .3, .55, '#8be07a', VERT), q, .06)); B = V(*Q[-1]); f = (.55, .1, -1)
    fa += [feuille(B - V(0, .03, 0), (.05, 1, -.1), f, .4, .1, 'queue4', FEUILLE, nt=12, onde=(5, .14), ep=.015)] + [feuille(B - V(0, .06, 0), (s * .8, .62, s * .4), f, .23, .062, 'queue4', FEUILLE, nt=9, onde=(4, .12)) for s in (-1, 1)]
    for t, s in ((.38, 1), (.52, -1), (.66, 1)): k = courbe3(Q, 60)[int(t * 59)]; fa.append(feuille(k + V(s * .02, .02, 0), (s * .8, .7, -.7), (0, 1, .4), .12, .038, f'queue{min(int(t * 5), 4)}', nt=7, nu=6))
    lu.append((pose(tete, u2(*[oval2(0, 0, .008, .008)] + [oval2(np.sin(a) * .019, np.cos(a) * .019, .0078, .0078) for a in np.arange(5) * 2 * np.pi / 5]), (0, 1.022, .32), (0, .5, 1), ep=.004, prof=.1), POLLEN, 'tete', .0045))
    C.infos['couchee'] = {'av': [-1.7, .5], 'ar': [-.84, 2.06], 'pied': 1}
    C.yeux(.076, .956, .044, .054, ('#b3246e', '#ff6aa8', '#ffd9a0'), penche=9, regard=.3, peau='#49b75d')
    C.bouche(.872, .045, .3, .42, base=devant(tete, .33))
    return C
def champ(l):
    def f(p):
        d = l[0].f(p)
        for x in l[1:]: d = smin(d, x.f(p), x.k)
        return d
    return f
def queue(Q, n=4):                             # les poids d'une longue queue sur ses n os, d'après le point le plus proche de sa courbe
    K = courbe3(Q, 60)
    def f(p): t = ((p[:, None] - K[None]) ** 2).sum(-1).argmin(1) / 59; x = np.clip(t * (n + .8) - .5, 0, n - 1); return [(f'queue{i + 1}', np.clip(1 - np.abs(x - i), 0, 1)) for i in range(n)]
    return f

def poussik3():
    """le dragon-forêt : une forêt qui marche. Ramure fleurie, collier de feuillage, lierre, grandes ailes de feuilles, très longue queue-feuille"""
    C = Creature(1.35); C.pas = .0146
    C.os('torse', (0, .6, -.04)); C.os('cou', (0, .7, .18), 'torse'); C.os('tete', (0, .98, .34), 'cou')
    for s, n in S2:
        C.os('av' + n, (s * .115, .58, .15), 'torse'); C.os(f'av{n}2', (s * .14, .36, .105), 'av' + n); C.os(f'av{n}3', (s * .138, .115, .15), f'av{n}2')
        C.os('ar' + n, (s * .115, .57, -.27), 'torse'); C.os(f'ar{n}2', (s * .168, .38, -.17), 'ar' + n); C.os(f'ar{n}3', (s * .155, .16, -.32), f'ar{n}2'); C.os('oreille' + n, (s * .085, 1.07, .31), 'tete'); C.os('aile' + n, (s * .1, .74, .04), 'torse')
    Q = [(0, .58, -.36), (.0, .49, -.6), (.04, .4, -.84), (.13, .37, -1.05), (.26, .45, -1.21), (.35, .64, -1.27), (.37, .8, -1.24)]
    for i in range(5): C.os(f'queue{i + 1}', [(0, .57, -.38), Q[1], Q[2], Q[3], Q[4]][i], f'queue{i}' if i else 'torse')
    peau = degrade(1, .38, .8, '#7fd673', '#46bb5c', '#2f9a4b'); c, fa, lu = C.chair, C.facettes, C.lueurs
    c += [F(ell((0, .61, .13), (.15, .18, .165)), peau, 'torse'), F(ell((0, .59, -.09), (.148, .15, .22)), peau, 'torse', .1), F(ell((0, .575, -.27), (.148, .145, .15)), peau, 'torse', .08), F(tube([(0, .66, .15), (0, .8, .26), (0, .93, .3), (0, 1.03, .335)], [.135, .1, .08, .074], 8), degrade(1, .7, 1.05, '#46bb5c', '#2f9a4b'), 'cou', .08)]
    corps = champ(c[:4]); i0 = len(c); crane = degrade(1, .97, 1.17, '#6fd06c', '#46bb5c', '#2f9a4b')
    c += [F(ell((0, 1.065, .345), (.114, .097, .106)), crane, 'tete', .06), F(ell((0, 1.025, .38), (.105, .064, .1)), crane, 'tete', .06), F(ell((0, 1.005, .495), (.064, .042, .094), (('x', 8),)), TENDRE, 'tete', .055), F(ell((0, .982, .47), (.054, .032, .086)), TENDRE, 'tete', .03), F(miroir(ell((.025, 1.028, .572), (.0135, .01, .0125))), '#8be07a', 'tete', .018), F(miroir(ell((.028, 1.029, .5845), (.0062, .0048, .0045))), '#23703a', 'tete', .003)]
    tete = champ(c[i0:])
    for i, (y, z, w) in enumerate(((.9, .372, .044), (.83, .352, .053), (.755, .326, .066), (.67, .312, .08), (.58, .29, .09), (.495, .23, .094))): c.append(F(ell((0, y, z - .02), (w, .05, .05), (('x', 24 - 22 * max(i - 2, 0)),)), degrade(1, .44, .9, '#f3ffd0', TENDRE), 'torse' if i > 2 else 'cou', .008))
    ROSES = (('#e8408c', '#ff86b6', '#ffd0e2'), ('#ff9ac2', '#ffd6e6', '#fff4f8'), ('#d93b85', '#ff6aa8', '#ffb3d1'))
    for s, n in S2:
        # la grande ramure : un arbre en fleur de chaque côté
        ramure(C, s, [([(.045, 1.135, .315), (.085, 1.215, .27), (.17, 1.265, .22), (.27, 1.3, .19), (.33, 1.385, .17)], .026), ([(.075, 1.2, .28), (.055, 1.275, .29), (.075, 1.345, .3)], .015), ([(.15, 1.255, .23), (.15, 1.33, .2), (.175, 1.4, .185)], .016), ([(.25, 1.29, .195), (.33, 1.285, .2), (.385, 1.32, .205)], .014), ([(.11, 1.235, .25), (.13, 1.24, .32), (.17, 1.275, .36)], .012)])
        for i, ((x, y, z), r_) in enumerate((((.077, 1.35, .302), .046), ((.177, 1.405, .186), .052), ((.333, 1.39, .17), .05), ((.388, 1.325, .206), .042), ((.173, 1.28, .364), .04), ((.215, 1.29, .225), .042), ((.095, 1.225, .3), .034))): fleur(C, (s * x, y, z), (s * (x - .15) * 2, 1, .75), r_, 'tete', ROSES[i % 3], tour=i)
        for (x, y, z), d in (((.075, 1.33, .3), (.9, .3, .1)), ((.16, 1.36, .19), (-.9, .5, .3)), ((.18, 1.385, .185), (.9, .3, .1)), ((.32, 1.36, .175), (-.6, .8, -.3)), ((.31, 1.33, .18), (.9, .2, -.5)), ((.36, 1.3, .2), (.5, -.8, .2)), ((.24, 1.285, .2), (.1, -1, .2)), ((.12, 1.24, .245), (-.2, .9, -.6))): fa.append(feuille((s * x, y, z), (s * d[0], d[1], d[2]), (0, .4, 1), .085, .03, 'tete', nt=6, nu=6))
        fa.append(feuille((s * .085, 1.065, .305), (s, .02, -.5), (s * -.1, .45, 1), .25, .06, 'oreille' + n, ('#46bb5c', '#5fd070', '#b5ee74'), nt=11, courbe=-.16, cote=.16 * s, creux=.2, dedans='#c9f58f'))
        q = degrade(1, .1, .5, '#a9e86a', '#46bb5c'); c += patte(s, 'av' + n, (.115, .585, .14), (.142, .365, .095), (.14, .125, .145), (.143, .046, .182), (.098, .062, .048), q, '#a9e86a', (.066, .045, .08), griffe=CREME, dr=.0285)
        c += patte(s, 'ar' + n, (.11, .57, -.26), (.168, .385, -.16), (.157, .165, -.315), (.16, .046, -.265), (.135, .078, .048), q, '#a9e86a', (.068, .045, .084), griffe=CREME, dr=.0295)
        aile(C, s, n, [(.05, .68, .07), (.2, .93, .0), (.36, 1.06, -.14)], [(.25, (.32, -.5, -1), .36, .085), (.45, (.4, -.2, -1), .46, .1), (.63, (.45, .1, -1), .53, .11), (.8, (.48, .38, -.92), .55, .11), (.97, (.5, .68, -.7), .5, .1)], 'aile' + n)
        fleur(C, (s * .235, .965, -.02), (s * .7, .6, .5), .05, 'aile' + n, ROSES[0]); fleur(C, (s * .115, .775, .13), (s * .8, .7, .4), .055, 'torse', ROSES[1], tour=.4); fleur(C, (s * .155, .69, .19), (s * 1, .3, .6), .042, 'torse', ROSES[2])
        for (x, y, z), j, l in (((.185, .43, -.22), 'ar', .17), ((.18, .34, -.225), 'ar', .13), ((.16, .2, -.33), 'ar', .12)): fa.append(feuille((s * x, y, z), (s * .45, .45, -1), (s, .3, .3), l, .046, j + n + '2', nt=7, nu=6))
        liane(C, cone(V(s * .142, .365, .095), V(s * .14, .125, .145), .064, .05), [(s * .142, .34, .1), (s * .14, .15, .14)], 1. if s > 0 else 2., 1.4, (0, 1, 0), f'av{n}2', .0075, 5, .05, s, 3 + s)
    # le collier de feuillage : trois rangs qui coulent de la nuque aux épaules, la pointe rosie
    RANG = (('#1f7a44', '#2f9a4b', '#7ddb74', '#ffb3d1'), ('#1f7a44', '#2f9a4b', '#8fe07a'), ('#17633a', '#2a8d4a', '#6fd06c'))
    for k, (y, z, rx, ry, l, N) in enumerate(((.985, .285, .072, .06, .17, 9), (.89, .25, .085, .07, .21, 9), (.79, .19, .11, .085, .24, 9))):
        for i in range(N): a = np.radians(-128 + 256 * i / (N - 1)); x, h = np.sin(a), np.cos(a); fa.append(feuille((x * rx, y + h * ry * .55, z - h * ry * .5), (x * .9, h * .42 - .3, -.85), (x * .7, .75 * max(h, 0) + .3, .4), l, .052, 'cou' if k < 2 else ('cou', 'torse'), RANG[k], nt=7, courbe=-.12, bout=.8))
    liane(C, corps, [(0, .78, .23), (0, .97, .315)], .4, 1.3, (0, .9, .35), 'cou', .009, 7, .055, 1, 5)
    # l'échine : des pétales de lumière jusqu'à la queue
    for i in range(7):
        t = i / 6; y, z = np.interp(t, [0, .3, .65, 1], [.765, .74, .72, .6]), np.interp(t, [0, .3, .65, 1], [.06, -.06, -.22, -.43]); l = .2 - .07 * t
        for s in (-1, 1): lu.append(Petale((s * .01, y - .03, z), (s * .42, .9, -.9), (s * -.75, .55, .35), l, .056, .016, -.22, 0, ('#ec4a92', '#ff74ab', '#ff94be', '#ffd6e6'), 'torse' if i < 6 else 'queue1', .62, .6))
    # la longue queue et sa grande feuille
    c.append(F(tube(Q, [.115, .09, .068, .052, .04, .03, .022], 22), degrade(1, .3, .6, '#8be07a', '#46bb5c'), queue(Q, 5), .06)); K = courbe3(Q, 60); B = V(*Q[-1]); f = (.6, .15, -.8)
    fa.append(feuille(B - V(0, .05, 0), (.12, 1, .12), f, .58, .135, 'queue5', FEUILLE, nt=14, onde=(6, .15), ep=.018, courbe=.16))
    for s, h, l in ((-1, .06, .32), (1, .06, .32), (-1, .14, .22), (1, .14, .22)): fa.append(feuille(B - V(0, h, 0), (s * .75 + .1, .7, s * .5), f, l, l * .26, 'queue5', FEUILLE, nt=10, onde=(4, .13)))
    for i, t in enumerate(np.linspace(.2, .74, 5)): s = 1 if i % 2 else -1; k = int(t * 59); fa.append(feuille(K[k] + V(s * .03, .03 * (1 - t), 0), (s * .8, .6, -.7), (0, 1, .4), .17 - .07 * t, .05 - .018 * t, f'queue{min(int(t * 5.8 - .5) + 1, 5)}', nt=8, nu=6, courbe=-.1))
    fleur(C, B - V(-.02, .05, .02), (.5, .3, -.9), .06, 'queue5', ROSES[0]); fleur(C, B - V(.02, .05, -.03), (-.6, .3, .8), .05, 'queue5', ROSES[1])
    lu.append((pose(tete, u2(*[oval2(0, 0, .0085, .0085)] + [oval2(np.sin(a) * .02, np.cos(a) * .02, .0082, .0082) for a in np.arange(6) * np.pi / 3]), (0, 1.125, .43), (0, .5, 1), ep=.004, prof=.1), POLLEN, 'tete', .0048))
    C.infos['couchee'] = {'av': [-1.68, .4], 'ar': [-.84, 2.06], 'pied': 1}
    C.yeux(.068, 1.066, .037, .045, ('#b3246e', '#ff6aa8', '#ffd9a0'), penche=12, regard=.3, peau='#3aa553')
    C.bouche(.988, .042, .3, .42, base=devant(tete, .45))
    return C
def poussik4():
    """Saisonor, le dragon des quatre saisons : la robe passe du printemps (la tête) à l'hiver (la queue), des ailes d'été, des ailes d'automne, et une roue de douze feuilles, une par mois"""
    C = poussik3(); C.taille = 1.35; C.garde = .16; fa, lu = C.facettes, C.lueurs
    PRINT, ETE, AUT, HIV = ('#ff86b6', '#ffb3d1', '#ffe9f3'), ('#2f9a4b', '#5fd070', '#c9f58f'), ('#b8321f', '#f0762a', '#ffd257'), ('#4fa8e8', '#b9e6ff', '#ffffff')
    # du devant vers l'arrière : le vert tendre, le vert profond, le roux, puis la neige
    Z = [-.95, -.62, -.42, -.24, -.02, .3]; T1 = [hexa(c) for c in ('#eef9ff', '#a9dcff', '#ff9a3c', '#e2602a', '#3fb457', '#7fdc7a')]
    lum = lambda x: (x @ np.array([.3, .59, .11]))[..., None]
    def saison(x, p):
        z = p[..., 2]; r = np.stack([np.interp(z, Z, [t[k] for t in T1]) for k in range(3)], -1); k = np.clip((.02 - z) / .16, 0, 1)[..., None]
        k = k * np.clip((p[..., 1:2] - .0) / .12, .25, 1); y = np.clip(r * (.42 + .95 * lum(x)), 0, 1); return x * (1 - k) + y * k
    def robe(c): return lambda p: saison(couleur(c, p), p)
    for z in C.chair: z.c = robe(z.c)
    for x in fa + lu:                           # les feuilles et le lierre suivent la saison de l'endroit où ils poussent ; les ailes restent d'été
        if isinstance(x, (Petale, Cordon)) and not str(x.os).startswith(('aile', 'tete', 'oreille', 'cou')): x.M[2] = np.clip(saison(x.M[2], x.M[0]), 0, 1)
    # les ailes d'automne, sous les ailes d'été : des feuilles rousses qui s'ouvrent en éventail
    for s, n in S2:
        for N, l0, l1, w, ep, cs in ((7, .5, .28, .075, .014, ('#8e2416', '#d9482a', '#ff9a3c', '#ffd257')), (5, .27, .19, .06, .018, ('#d9482a', '#ffb347', '#fff0a8'))):
            for i in range(N):
                t = i / (N - 1); a = np.radians(6 - 82 * (1 - t)); o = V(s * (.1 + .12 * t), .7 + .05 * t, -.08 - .09 * t); d = V(s * (.82 - .2 * (1 - t)), np.sin(a), -np.cos(a) * .85)
                fa.append(feuille(o, d, V(s * .7, .1, .6), l1 + (l0 - l1) * np.sin(np.pi * (.2 + .5 * t)), w, 'aile' + n, cs, ep=ep, courbe=.1, cote=.08 * s, nervure='#ffe89a', onde=(4, .12) if N == 7 else None, nt=9, nu=6))
    # la roue de l'année : douze feuilles derrière la tête, trois par saison
    c0, h = V(0, 1.12, .06), U_((0, 1, -.15)); R = .3
    for i in range(12):
        a = np.radians(15 + 30 * i); d = np.sin(a) * V(1, 0, 0) + np.cos(a) * h; cs = (PRINT, ETE, AUT, HIV)[i // 3]; fa.append(feuille(c0 + d * R, d, (0, .15, 1), .2, .055, 'cou', cs, nervure='#fffbe0', courbe=.05, creux=.12, nt=8, nu=6))
        lu.append((boule(c0 + d * (R - .012), .015), '#fff2a0', 'cou', .006))
    q = np.radians(np.arange(36) * 10); lu.append(Cordon(c0 + R * (np.sin(q)[:, None] * V(1, 0, 0) + np.cos(q)[:, None] * h), .009, ('#ffd24a', '#fff0a8', '#ffd24a'), 'cou', None, True))
    # les quatre saisons font la ronde : la fleur, le soleil, la feuille d'érable, le flocon
    C.infos['orbite'] = [0, .72, 0]; C.infos['droites'] = 1; O = []
    for i in range(4): a = i * np.pi / 2 + .5; O.append(V(np.sin(a) * .7, .68 + .1 * (i % 3), np.cos(a) * .7)); C.os(f'orbite{i + 1}', tuple(O[-1]), 'torse')
    fleur(C, O[0], (0, 0, 1), .085, 'orbite1', ROSES3)
    lu.append((boule(O[1], .042), '#ffd24a', 'orbite2', .007)); lu += [Petale(O[1] + .04 * V(np.sin(b), np.cos(b), 0), (np.sin(b), np.cos(b), 0), (0, 0, 1), .05, .015, .012, 0, 0, ('#ffb52e', '#fff0a8'), 'orbite2', .3, .7, nt=5, nu=6) for b in np.arange(8) * np.pi / 4]
    fa += [feuille(O[2] - V(0, .02, 0), (np.sin(b), np.cos(b), 0), (0, 0, 1), l, .032, 'orbite3', ('#c23a1e', '#ff8a2f', '#ffd257'), nervure='#ffe89a', nt=7, nu=6) for b, l in ((0, .11), (.95, .095), (-.95, .095), (1.9, .065), (-1.9, .065))] + [Cordon([O[2] - V(0, .02, 0), O[2] - V(0, .09, 0)], .006, (BOIS, BOIS2), 'orbite3')]
    for b in np.arange(6) * np.pi / 3:
        d = V(np.sin(b), np.cos(b), 0); w = V(d[1], -d[0], 0); lu.append(Cordon([O[3], O[3] + d * .085], .0075, ('#ffffff', '#bfeaff'), 'orbite4'))
        lu += [Cordon([O[3] + d * .05, O[3] + d * .072 + w * .024 * k], .006, ('#ffffff', '#bfeaff'), 'orbite4') for k in (-1, 1)]
    C.yeux(.068, 1.066, .037, .045, ('#b3246e', '#ff8a5c', '#ffe27a'), penche=12, regard=.3, peau='#3aa553')
    return C
ROSES3 = ('#e8408c', '#ff86b6', '#ffd0e2')
