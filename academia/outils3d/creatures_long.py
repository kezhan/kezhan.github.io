"""Xiaolong (le chinois, jade et or) : un petit dragon de rivière qui devient un grand dragon céleste. Quatre formes ; pas d'ailes : un dragon chinois vole sans."""
from creatures import *
JADE, FONCE, CLAIR, OR, ROUGE, CORAIL, CREME = '#23b58e', '#0d7f70', '#6fe0b4', '#ffc53d', '#e0342f', '#ff7a4a', '#fff0c2'

def long_(n):
    # n : la forme, 1 à 4. Le corps est un ruban : bout de la queue, boucle au sol, poitrail, cou, tête.
    C = Creature(1.0); C.pas = (.0104, .0104, .0108, .0112)[n - 1]; c = C.chair
    HY, HZ, T = ((.62, .15, 1.), (.72, .17, .9), (.9, .23, .96), (1.1, .27, 1.04))[n - 1]      # la tête : hauteur, avancée, taille
    corps = {1: ([(.0, .33, .06), (0, .31, -.1), (0, .27, -.24)], [.135, .145, .11]),
             2: ([(0, .52, .1), (0, .4, .08), (0, .33, -.06), (0, .31, -.24)], [.1, .13, .145, .12]),
             3: ([(0, .69, .14), (-.05, .56, .07), (-.03, .43, .06), (0, .35, -.1), (.02, .33, -.28)], [.12, .135, .155, .155, .13]),
             4: ([(0, .87, .17), (-.1, .74, .06), (-.09, .59, .03), (0, .46, .05), (.03, .38, -.16), (.06, .35, -.36)], [.13, .145, .155, .175, .165, .14])}[n]
    queue = {1: [(0, .27, -.24), (0, .2, -.38), (.03, .24, -.52), (.06, .36, -.58)],
             2: [(0, .31, -.24), (.04, .22, -.42), (.16, .18, -.55), (.27, .28, -.6), (.3, .42, -.56)],
             3: [(.02, .33, -.28), (.1, .22, -.46), (.28, .17, -.52), (.44, .22, -.42), (.5, .38, -.34), (.46, .54, -.34)],
             4: [(.06, .35, -.36), (.16, .22, -.54), (.38, .16, -.56), (.56, .2, -.42), (.64, .38, -.34), (.55, .55, -.32), (.6, .74, -.34)]}[n]
    ep = {1: [.11, .075, .05, .03], 2: [.12, .1, .075, .052, .03], 3: [.13, .115, .095, .075, .052, .03], 4: [.13, .125, .11, .09, .07, .05, .028]}[n]
    C.os('torse', corps[0][len(corps[0]) // 2]); C.os('cou', corps[0][0], 'torse'); C.os('tete', (0, HY - .13 * T, HZ), 'cou')
    peau = degrade(1, .1, HY + .1, FONCE, JADE, '#35c79b', CLAIR)
    y0, y1 = corps[0][len(corps[0]) // 2][1], HY - .1
    monte = lambda p: (lambda t: [('torse', 1 - t), ('cou', t)])(doux((p[:, 1] - y0) / max(y1 - y0, .05)) * (p[:, 2] > -.05))
    c.append(F(tube(corps[0], corps[1], 16), peau, monte, .06))
    c.append(F(cone(corps[0][0], (0, HY - .06, HZ - .02), corps[1][0] * .95, .1 * T), peau, 'cou', .07))
    m = len(queue) - 1
    for i in range(1, m): C.os(f'queue{i}', queue[i], f'queue{i - 1}' if i > 1 else 'torse')
    Q = np.array(queue)
    def qos(p):
        d = np.stack([L(p - Q[i]) for i in range(m)], -1); w = np.exp(-(d - d.min(-1, keepdims=True)) / .05); w /= w.sum(-1, keepdims=True); return [('torse' if i == 0 else f'queue{i}', w[:, i]) for i in range(m)]
    c.append(F(tube(queue, ep, 18), peau, qos, .06)); bout = f'queue{m - 1}'
    # ---- la tête : crâne rond, museau large, naseaux, joues
    h = lambda x, y, z: (x * T, HY + (y - .62) * T, HZ + (z - .15) * T)
    e = lambda o, r, rot=(): ell(h(*o), tuple(k * T for k in r), rot) if rot else ell(h(*o), tuple(k * T for k in r))
    crane = degrade(1, HY - .16 * T, HY + .16 * T, CLAIR, JADE, '#1fa988'); long_museau = (.0, .035, .08, .11)[n - 1]
    c += [F(e((0, .645, .15), (.185, .155, .16)), crane, 'tete', .05), F(e((0, .575, .19), (.185, .105, .13)), crane, 'tete', .07)]
    c += [F(e((0, .562, .3 + long_museau * .5), (.105, .062, .085 + long_museau * .6)), CLAIR, 'tete', .04), F(e((0, .518, .27 + long_museau * .4), (.09, .036, .08 + long_museau * .5)), CREME, 'tete', .03)]
    for s, g in S2:
        c.append(F(e((s * .042, .583, .375 + long_museau), (.027, .021, .022)), JADE, 'tete', .02)); C.peint.append((lambda p, q, o=V(*h(s * .046, .586, .398 + long_museau)): (1 - L(p - o) / (.011 * T)) * 4, '#0b5a50'))
        # les cornes : bourgeons, puis bois de cerf
        C.os('oreille' + g, h(s * .17, .68, .1), 'tete'); c.append(lame(h(s * .15, .665, .1), (s * 1, .1 + .1 * n, -.35), (s * .2, .1, 1), (.13 + .025 * n) * T, .05 * T, .018, -.1, 0, (JADE, CLAIR, OR), 'oreille' + g, .45, dedans='#ffb38a'))
        cornes = {1: [([(.075, .765, .1), (.095, .83, .08)], .026)], 2: [([(.075, .77, .09), (.105, .87, .05), (.1, .95, .0)], .024), ([(.1, .86, .05), (.155, .9, .06)], .017)],
                  3: [([(.075, .77, .08), (.12, .89, .02), (.11, 1.03, -.05)], .026), ([(.112, .88, .03), (.18, .94, .05)], .019), ([(.115, .96, -.02), (.18, 1.03, -.03)], .015)],
                  4: [([(.075, .77, .08), (.13, .9, .0), (.15, 1.03, -.06), (.11, 1.15, -.1)], .028), ([(.122, .88, .02), (.2, .94, .06), (.215, 1.0, .06)], .02), ([(.148, 1.0, -.05), (.23, 1.06, -.05)], .017), ([(.145, 1.05, -.07), (.08, 1.1, -.03)], .013)]}[n]
        for P, r in cornes: c.append(F(tube([h(s * x, y, z) for x, y, z in P], [r * T * 1.1, r * T * .55], 8), degrade(1, HY + .13 * T, HY + .45 * T, '#e8931f', OR, '#fff0a8'), 'tete', .012))
        # les moustaches, et la barbe des grands
        if n > 1:
            w = (.0, .16, .24, .34)[n - 1]; P = [h(s * .075, .572, .37 + long_museau), h(s * (.075 + w * .5), .56, .42 + long_museau), h(s * (.09 + w), .56 + w * .35, .36), h(s * (.1 + w * 1.25), .56 + w * .1, .3)]
            C.os('mecheM' + g, P[0], 'tete'); c.append(F(tube(P, [.016 * T, .013 * T, .0105, .009], 14), degrade(0, *sorted((P[0][0], P[-1][0])), *((OR, '#fff2b8') if s > 0 else ('#fff2b8', OR))), 'mecheM' + g, .008))
        for k in range((0, 1, 2, 3)[n - 1]): c.append(lame(h(s * (.13 - .02 * k), .55 - .03 * k, .17 + .03 * k), (s * (1 - .25 * k), -.55 - .3 * k, -.3), (s, .3, 1), (.15 + .02 * n - .02 * k) * T, .045 * T, .018, -.12, 0, (CORAIL, ROUGE), 'tete', .4))
        # les pattes : quatre, à griffes d'or
        yp = {1: .3, 2: .33, 3: .4, 4: .46}[n]; zp = {1: .08, 2: .1, 3: .12, 4: .13}[n]; g1 = 'av' + g; X = {1: .1, 2: .11, 3: .125, 4: .14}[n]
        leve = n == 4 and s > 0
        if leve: A = ((X, .56, .14), (.25, .5, .22), (.3, .6, .3), (.31, .66, .34))
        else: A = ((X, yp, zp), (X + .035, yp * .6, zp - .01), (X + .03, .085, zp + .03), (X + .034, .04, zp + .055))
        C.os(g1, (s * A[0][0], *A[0][1:]), 'torse'); C.os(g1 + '2', (s * A[1][0], *A[1][1:]), g1); C.os(g1 + '3', (s * A[2][0], *A[2][1:]), g1 + '2'); q = degrade(1, .05, .3, FONCE, JADE)
        if leve:
            c += [F(cone(A[0], A[1], .07, .05), JADE, g1, .05), F(cone(A[1], A[2], .05, .04), JADE, g1 + '2', .04), F(ell(A[3], (.05, .035, .045)), JADE, g1 + '3', .03)]
            for a in (-.9, 0, .9): c.append(F(cone((A[3][0] + np.sin(a) * .035, A[3][1] + .012, A[3][2] + np.cos(a) * .03), (A[3][0] + np.sin(a) * .075, A[3][1] + .06, A[3][2] + np.cos(a) * .06), .02, .009), OR, g1 + '3', .01))
        else: c += patte(s, g1, *A, (.07, .05, .042), q, None, (.056, .042, .068), dr=.0245, griffe=OR)
        zr = {1: -.2, 2: -.24, 3: -.26, 4: -.3}[n]; dx = {1: 0, 2: 0, 3: .02, 4: .05}[n]; g2 = 'ar' + g; B = ((.1 + s * dx, .28, zr), (.145 + s * dx, .18, zr + .05), (.135 + s * dx, .09, zr - .03), (.14 + s * dx, .042, zr + .005))
        C.os(g2, (s * B[0][0], *B[0][1:]), 'torse'); C.os(g2 + '2', (s * B[1][0], *B[1][1:]), g2); C.os(g2 + '3', (s * B[2][0], *B[2][1:]), g2 + '2'); c += patte(s, g2, *B, (.095, .058, .042), q, None, (.055, .042, .066), dr=.0245, griffe=OR)
    # ---- la crinière de feu : une houppe, puis tout le dos jusqu'à la queue
    for i, (x, l) in enumerate(((0, .2), (-.06, .16), (.06, .16)) if n == 1 else ((0, .24), (-.07, .2), (.07, .2), (-.12, .2), (.12, .2))):
        C.os(f'meche{i + 1}', h(x, .77, .08), 'tete'); c.append(lame(h(x, .765, .1), (x * 5, 1, -.75 if n > 1 else -.35), (0, .3, 1), l * T * (1 + .12 * n), .055 * T, .024, -.12 if n > 1 else .1, 0, (CORAIL, ROUGE, '#b81f2c'), f'meche{i + 1}', .42))
    dos = [np.array(p, float) for p in corps[0]]; k_ = (3, 5, 8, 11)[n - 1]
    pts = dos + [np.array(p, float) for p in queue[1:]]; r_ = list(corps[1]) + ep[1:]; pas = np.linspace(.15, len(pts) - 1.5, k_)
    for t in pas:
        i = int(t); u = t - i; p = pts[i] * (1 - u) + pts[i + 1] * u; d = U_(pts[i + 1] - pts[i]); hh = V(0, 1, -.35) if abs(d[1]) < .75 else V(0, .25, -1); hh = U_(hh - (hh @ d) * d); r = r_[i] * (1 - u) + r_[i + 1] * u
        os_ = 'cou' if t < 1 else 'torse' if i < len(dos) - 1 else f'queue{min(max(i - len(dos) + 2, 1), m - 1)}'
        c.append(lame(p + hh * r * .7, hh + d * .7, V(1, 0, 0), r * .5 + .075 + .012 * n, .05 + .004 * n, .02, 0, 0, (CORAIL, ROUGE), os_, .35))
    if n > 2:      # la crinière descend de chaque côté du cou, en mèches qui flottent
        for k in range((0, 0, 0, 4, 6)[n]):
            u = (k + .5) / (0, 0, 0, 4, 6)[n] * 1.9; i = int(u); w = u - i; p = dos[i] * (1 - w) + dos[i + 1] * w; r = corps[1][i] * (1 - w) + corps[1][i + 1] * w
            for s in (-1, 1): c.append(lame(p + V(s * r * .72, 0, -r * .45), (s * 1, -.35 + .5 * (k % 2), -.5), (0, .2, 1), .2 + .02 * n - .015 * k, .055, .02, .1, .1 * s, (CORAIL, ROUGE, '#b81f2c'), 'cou' if p[1] > .6 else 'torse', .4))
    if n == 4:      # les flammes d'or des épaules et des cuisses, signe des dragons du ciel
        for s, g in S2:
            for a, l in ((.9, .2), (.35, .17), (-.2, .13)): c.append(lame((s * .15, .5, -.02), (s * np.cos(a) * .8, np.sin(a), -.75), (s, .2, .6), l, .036, .018, .12, 0, (OR, '#ffe9a0'), 'torse', .4))
            for a, l in ((.9, .15), (.3, .13)): c.append(lame((s * .16 + .05, .3, -.36), (s * np.cos(a) * .7, np.sin(a), -.8), (s, .2, .5), l, .03, .016, .1, 0, (OR, '#ffe9a0'), 'ar' + g, .4))
    fin, dq = V(*queue[-1]), U_(V(*queue[-1]) - V(*queue[-2]))
    for a, l in ((0, .2), (-.6, .15), (.6, .15), (-1.1, .1), (1.1, .1))[:3 if n < 3 else 5]: c.append(lame(fin - dq * .02, dq * np.cos(a) + V(np.sin(a), 0, 0), V(0, .2, 1), l * (.8 + .16 * n), .045 + .006 * n, .022, .05, 0, (CORAIL, ROUGE, '#ffb02e'), bout, .4))
    # ---- le ventre clair à bandes, et les écailles du dos
    ys = np.array([p[1] for p in corps[0]][::-1]); xs = np.array([p[0] for p in corps[0]][::-1]); axe = lambda y: np.interp(y, ys, xs)
    def ventre(p, q): a = np.clip((q[:, 2] * .9 - q[:, 1] * .55 - .38) * 5, 0, 1); return a * np.clip((.1 - np.abs(p[:, 0] - axe(p[:, 1])) - .12 * np.clip(.42 - p[:, 1], 0, .3)) * 40, 0, 1) * (p[:, 1] < HY - .15 * T) * (p[:, 1] > .14) * (p[:, 2] > -.3) * (1 - .0 * p[:, 0])
    C.peint.append((ventre, lambda p: hexa(CREME) * (1 - (b := doux(np.sin(p[..., 1] * 2 * np.pi / .062) * 3 - 1.4)[..., None])) + hexa('#f2bd4b') * b))
    def ecaille(p, q): return .5 * np.clip((np.sin(p[:, 2] * 75 + p[:, 1] * 40) * np.sin(p[:, 0] * 60 + p[:, 1] * 60) - .25) * 4, 0, 1) * np.clip(q[:, 1] * 2 + .4 + (np.abs(q[:, 0]) > .5), 0, 1) * (p[:, 1] < HY - .17 * T) * (p[:, 1] > .12) * (q[:, 2] < .4)
    C.peint.append((ecaille, '#8ff0c6'))
    # ---- la perle : au front des petits, dans la main du grand
    base = C.f; C.lueurs.append((pose(base, oval2(0, 0, (.02 + .003 * n) * T, (.027 + .004 * n) * T), h(0, .738, .32), (0, .35, 1), ep=.006, prof=.14), '#ffe27a', 'tete', .0045))
    if n == 3: C.lueurs.append((boule((queue[-1][0] - .02, queue[-1][1] + .34, queue[-1][2]), .05), degrade(1, .8, .95, '#ffd257', '#fffbe0'), bout, .008))
    if n == 4: C.lueurs.append((boule((.315, .765, .37), .085), degrade(1, .69, .85, '#ffc53d', '#fffbe0'), 'avD3', .008))
    C.yeux(.094 * T, HY + .012 * T, .06 * T, (.073, .07, .064, .062)[n - 1] * T, ('#7a1f12', '#e2641c', '#ffd75e'), penche=(4, 8, 13, 15)[n - 1], regard=.4, peau='#1fa988')
    C.bouche(h(0, .535, 0)[1], .045 * T, .5, .55, z=h(0, 0, .3 + long_museau)[2], prof=.16)
    return C
def long1(): return long_(1)
def long2(): return long_(2)
def long3(): return long_(3)
def long4(): return long_(4)
