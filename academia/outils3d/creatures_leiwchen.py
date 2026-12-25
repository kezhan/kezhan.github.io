"""Léiwchen (la lumière, or et rouge) : un lionceau dont la crinière est un petit soleil levant."""
from creatures import *
OR, AMBRE, CREME, ROUGE, FEU = '#f7b733', '#d98a1f', '#ffeec4', '#e2342f', '#ff7a2a'
def leiwchen1():
    C = Creature(1.0); C.pas = .0104
    C.os('torse', (0, .32, -.02)); C.os('cou', (0, .42, .12), 'torse'); C.os('tete', (0, .5, .15), 'cou')
    for s, n in S2:
        C.os('oreille' + n, (s * .13, .74, .13), 'tete')
        C.os('av' + n, (s * .1, .32, .12), 'torse'); C.os(f'av{n}2', (s * .115, .2, .1), 'av' + n); C.os(f'av{n}3', (s * .118, .085, .12), f'av{n}2')
        C.os('ar' + n, (s * .1, .31, -.18), 'torse'); C.os(f'ar{n}2', (s * .135, .2, -.13), 'ar' + n); C.os(f'ar{n}3', (s * .125, .095, -.21), f'ar{n}2')
    C.os('queue1', (0, .38, -.27), 'torse'); C.os('queue2', (0, .36, -.42), 'queue1'); C.os('queue3', (0, .5, -.53), 'queue2')
    for i in range(3): C.os(f'meche{i + 1}', (0, .6, .1), 'tete')
    poil = degrade(1, .18, .46, CREME, '#ffd06a', OR, '#eda327'); c = C.chair
    c += [F(ell((0, .34, .07), (.135, .14, .14)), poil, 'torse'), F(ell((0, .335, -.06), (.122, .118, .17)), poil, 'torse', .09), F(ell((0, .325, -.18), (.135, .132, .12)), poil, 'torse', .08), F(cone((0, .42, .1), (0, .53, .14), .1, .11), OR, 'cou', .08)]
    crane = degrade(1, .46, .8, '#ffdc8a', OR, '#eda327')
    c += [F(ell((0, .64, .16), (.19, .165, .165)), crane, 'tete', .05), F(ell((0, .575, .19), (.195, .115, .135)), crane, 'tete', .08), F(ell((0, .585, .3), (.052, .06, .07)), '#ffd98a', 'tete', .05)]
    c += [F(miroir(ell((.036, .54, .315), (.05, .043, .055))), CREME, 'tete', .02), F(ell((0, .505, .3), (.045, .035, .05)), CREME, 'tete', .03), F(ell((0, .577, .372), (.034, .02, .017)), '#9c3a22', 'tete', .008)]
    for s, n in S2:
        o = (s * .145, .775, .125); c += [F(ell(o, (.062, .064, .036), (('z', s * 20),)), OR, 'oreille' + n, .025), F(ell((o[0], o[1] - .002, o[2] + .028), (.036, .038, .016)), '#ff9a55', 'oreille' + n, .008)]
        q = degrade(1, .07, .24, ROUGE, FEU, OR); c += patte(s, 'av' + n, (.1, .32, .11), (.115, .2, .09), (.118, .085, .115), (.122, .042, .145), (.07, .049, .042), q, ROUGE, (.056, .042, .068), dr=.0245)
        c += patte(s, 'ar' + n, (.095, .31, -.17), (.132, .2, -.12), (.124, .095, -.21), (.128, .042, -.175), (.1, .06, .04), q, ROUGE, (.055, .042, .066), dr=.0245)
    # la crinière : deux rangs de rayons pointus ; celui de devant est fait de lumière, celui de derrière de braise
    N = 13
    for i in range(N):
        a = 2 * np.pi * i / N; x, y = np.sin(a), np.cos(a); bas = np.clip(-y, 0, 1); r = lame((x * .12, .6 + y * .11, .1), (x, y * .95 + .05, -.38), (x * .5, y * .5, 1), (.3 if i % 2 == 0 else .235) * (1 - .3 * bas), .07, .036, .12, .07 * np.sign(x) * (1 if y > -.2 else -1) if abs(x) > .01 else 0, ('#ffe38a', '#ffb22e', '#ff7a1f', '#f0402a'), f'meche{i % 3 + 1}', .38, .85); C.lueurs.append((r.f, r.c, r.os, .0092))
    for i in range(N): a = 2 * np.pi * (i + .5) / N; x, y = np.sin(a), np.cos(a); c.append(lame((x * .12, .6 + y * .11, .03), (x, y * .95 + .05, -.75), (x * .5, y * .5, 1), .285 * (1 - .25 * np.clip(-y, 0, 1)), .075, .04, .1, 0, (FEU, ROUGE, '#b81f2c'), 'tete', .38, .85, k=.012))
    c.append(F(ell((0, .61, .04), (.16, .15, .12)), FEU, 'tete', .03))
    c += [lame((x, y, .19 - abs(x) * .4), (x * 1.6, -1, .25), (x * 2, .2, 1), l, .062, .042, -.13, 0, (OR, '#ffdc8a', CREME), 'cou', .42, k=.02) for x, y, l in ((0, .49, .23), (-.07, .5, .2), (.07, .5, .2))]
    qf = lambda p: (lambda t, u: [('queue1', 1 - t), ('queue2', t * (1 - u)), ('queue3', t * u)])(doux((-.34 - p[:, 2]) / .1), doux((p[:, 1] - .4) / .1) * (p[:, 2] < -.42)); c.append(F(tube([(0, .375, -.26), (0, .345, -.4), (0, .43, -.515), (0, .555, -.54)], [.04, .032, .03, .028]), OR, qf, .04))
    # au bout de la queue, un anneau de soleil
    B = (0, .625, -.545); C.lueurs.append((tore(B, .062, .021, (('z', 90),)), degrade(1, .54, .71, '#ff8a24', '#ffe07a'), 'queue3', .0065))
    for a in np.arange(9) * 2 * np.pi / 9: d = V(0, np.cos(a), np.sin(a)); r = lame(V(*B) + d * .068, d, (1, 0, 0), .095, .03, .02, 0, 0, ('#ffcf55', '#ff8a24', '#f0402a'), 'queue3', .35, .85); C.lueurs.append((r.f, r.c, r.os, .0075))
    base = C.f; soleil = u2(oval2(0, 0, .014, .014), *[seg2((np.sin(a) * .025, np.cos(a) * .025), (np.sin(a) * .036, np.cos(a) * .036), .005) for a in np.arange(8) * np.pi / 4]); C.lueurs.append((pose(base, soleil, (0, .738, .32), (0, .35, 1), ep=.004, prof=.14), '#ffd24a', 'tete', .0045))
    C.yeux(.096, .632, .062, .075, ('#a33a12', '#f08a1c', '#ffe27a'), penche=6, regard=.4, peau='#efaa2e')
    C.bouche(.522, .036, .5, .55, forme='museau')
    return C

# ---------- les grands : ce qui leur est commun ----------
class Petale(Facettes):
    """la même pièce que lame (mêmes réglages), mais tissée directement en une centaine de triangles : bord net, poids plume. À ranger dans facettes ou dans lueurs.
    nt : anneaux de l'attache à la pointe ; nu : points d'un anneau ; onde : festonne le bord (nombre de dents, profondeur) ; attache : largeur à la base ; vague : ondule de côté ; ombre : assombrit l'attache"""
    def __init__(s, o, dirn, face, l, w, ep=.018, courbe=0., cote=0., cs=('#ffffff',), os=None, ventre=.45, bout=1., k=0, nervure=None, creux=0., dedans=None, nt=9, nu=8, onde=None, ombre=.12, attache=.5, vague=0.):
        a = U_(dirn); n = V(*face); n = U_(n - (n @ a) * a); b = np.cross(n, a); q = np.log(.5) / np.log(ventre); o = V(*o); ks = np.stack([hexa(c) for c in cs]); t = 1 - (1 - np.linspace(0, 1, nt)) ** 1.35
        m = np.sin(np.pi * t ** q); h = w * np.where(t ** q > .5, .06 + .94 * np.maximum(m, 0) ** bout, .1 + .9 * np.maximum(m, attache * (1 - t))) * np.sqrt(np.clip((1 - t) * 9, 0, 1)); h[-1] = 0; e = np.minimum(ep * (.55 + .45 * h / w), h * .9)
        if onde: h = h * (1 - onde[1] * np.abs(np.sin(np.pi * onde[0] * t)) ** 3)
        f = np.arange(nu) * 2 * np.pi / nu; y = h[:, None] * np.sign(np.cos(f)) * np.abs(np.cos(f)) ** .8; z = e[:, None] * np.sin(f) + creux * (y / w) ** 2 * w
        v = o + a * (l * t)[:, None, None] + b * (cote * l * t * t + vague * l * t * np.sin(5.5 * t))[:, None, None] + n * (courbe * l * t * t)[:, None, None] + y[..., None] * b + z[..., None] * n; v = np.concatenate([v.reshape(-1, 3), [v[0].mean(0)]])
        g = np.array([(i * nu + j, i * nu + (j + 1) % nu, (i + 1) * nu + (j + 1) % nu) for i in range(nt - 1) for j in range(nu)] + [(i * nu + j, (i + 1) * nu + (j + 1) % nu, (i + 1) * nu + j) for i in range(nt - 1) for j in range(nu)] + [((j + 1) % nu, j, nt * nu) for j in range(nu)])
        x = np.cross(v[g[:, 1]] - v[g[:, 0]], v[g[:, 2]] - v[g[:, 0]]); g = g[L(x) > 1e-12]; x = x[L(x) > 1e-12]; N = np.zeros(v.shape)
        for i in range(3): np.add.at(N, g[:, i], x)
        N[(nt - 1) * nu:nt * nu] = N[(nt - 1) * nu:nt * nu].sum(0) + a * 1e-6; N /= np.maximum(L(N), 1e-12)[:, None]
        if (x * N[g[:, 0]]).sum(-1).mean() < 0 or ((v[g].mean(1) - v[:nt * nu].reshape(nt, nu, 3)[np.minimum(g[:, 0] // nu, nt - 1)].mean(1)) * x).sum() < 0: g = g[:, ::-1]; N = -N
        T = np.r_[np.repeat(t, nu), 0]; u = np.clip(T, 0, .9999) * (len(ks) - 1); i = u.astype(int); u = doux(u - i)[:, None]; c = ks[i] * (1 - u) + ks[np.minimum(i + 1, len(ks) - 1)] * u; milieu = np.r_[np.tile(np.abs(np.sin(f)) ** 6, nt), 0][:, None]
        if nervure: x = milieu * doux((.95 - T) * 6)[:, None] * .85; c = c * (1 - x) + hexa(nervure) * x
        if dedans: x = np.r_[np.tile(np.sin(f) > .5, nt), 0][:, None] * doux(1.3 - 1.3 * T)[:, None]; c = c * (1 - x) + hexa(dedans) * x
        c = c * (1 - ombre * (1 - doux(T * 2.5))[:, None]); s.M = [v, N, np.clip(c, 0, 1), g]; s.o, s.a, s.b, s.n, s.l, s.e, s.cc, s.ck, s.vg = o, a, b, n, l, ep, cote, courbe, vague
        s.os = (lambda p: (lambda k: [(os[0], 1 - k), (os[1], k)])(doux((p - o) @ a / l * 1.2 - .1))) if isinstance(os, tuple) else os
    def mailler(s): return s.M
    def sur(s, t, dy=0.): return s.o + s.a * s.l * t + s.b * (s.cc * s.l * t * t + s.vg * s.l * t * np.sin(5.5 * t) + dy) + s.n * (s.ck * s.l * t * t + s.e)      # un point posé sur sa face
class Cordon(Facettes):
    """un cordon le long des points P, posé selon les normales N (ou libre) : liseré, liane, branche fine. r : sa grosseur, ou une par point ; cs : le dégradé"""
    def __init__(s, P, r, cs, os, N=None, ferme=False, nu=5, ombre=0.):
        P = np.array(P, float); m = len(P); r = np.broadcast_to(np.asarray(r, float), m)[:, None]; T = np.roll(P, -1, 0) - np.roll(P, 1, 0) if ferme else np.gradient(P, axis=0); T /= L(T)[:, None]
        N = np.broadcast_to(V(.31, .87, .38), P.shape) if N is None else N; N = N - (N * T).sum(-1)[:, None] * T; N = N / L(N)[:, None]; B = np.cross(T, N); f = np.arange(nu) * 2 * np.pi / nu + np.pi / 2; d = np.cos(f)[None, :, None] * B[:, None] + np.sin(f)[None, :, None] * N[:, None]; v = (P[:, None] + d * r[:, None]).reshape(-1, 3); g = []
        for i in range(m if ferme else m - 1): k = (i + 1) % m; g += [x for j in range(nu) for x in ((i * nu + j, k * nu + (j + 1) % nu, i * nu + (j + 1) % nu), (i * nu + j, k * nu + j, k * nu + (j + 1) % nu))]
        if not ferme: g += [(0, j, j + 1) for j in range(1, nu - 1)] + [((m - 1) * nu, (m - 1) * nu + j + 1, (m - 1) * nu + j) for j in range(1, nu - 1)]
        g = np.array(g); x = np.cross(v[g[:, 1]] - v[g[:, 0]], v[g[:, 2]] - v[g[:, 0]]); g = g[:, ::-1] if (x * d.reshape(-1, 3)[g[:, 0]]).sum() < 0 else g
        ks = np.stack([hexa(c) for c in ((cs, cs) if isinstance(cs, str) else cs)]); t = np.linspace(0, .9999, m) * (len(ks) - 1); i = t.astype(int); c = ks[i] * (1 - (t - i))[:, None] + ks[i + 1] * (t - i)[:, None]; s.M = [v, d.reshape(-1, 3), np.repeat(c, nu, 0), g]; s.os = os
    def mailler(s): return s.M
def poser(f, P, d, n=70):                      # des points P amenés sur la chair f dans la direction d, et les normales
    P = np.array(P, float); d = np.broadcast_to(np.asarray(d, float), P.shape); d = d / L(d)[:, None]
    for _ in range(n): P = P + d * np.clip(f(P), -.05, .05)[:, None] * .8
    return P, normales(f, P)
def devant(f, z): return lambda p: np.where(p[..., 2] < z, 1., f(p))      # la face avant d'un champ : une bouche ne s'imprime pas aussi sur la nuque
def anneau(c, n, R, r):                        # un cercle épais autour de c, de face quand on regarde le long de n
    c, n = V(*c), U_(n)
    def f(p): q = p - c; h = q @ n; return np.hypot(L(q - h[..., None] * n) - R, h) - r
    return f
def soleil3(C, c, n, R, r, rayons, l, w, os, pas, alterne=1., arc=None):
    """un soleil de lumière : l'anneau et ses rayons, un long puis un court (alterne : la part du court) ; arc : ne garde que le haut, rayons compris dans cet angle, le plus grand au zénith"""
    c = V(*c); n = U_(n); v = U_(V(0, 1, 0) - n[1] * n); u = np.cross(v, n); f = anneau(c, n, R, r); C.lueurs.append((et(f, lambda p: (np.cos(arc) * R - (p - c) @ v), .01) if arc else f, lambda p: degrade(1, c[1] - R, c[1] + R, '#ff8a24', '#ffe07a')(p), os, pas))
    for i in range(rayons): a = arc * (2 * i / (rayons - 1) - 1) * .92 if arc else 2 * np.pi * i / rayons; d = v * np.cos(a) + u * np.sin(a); q = Petale(c + d * R, d, n, l * (1 if i % 2 == 0 else alterne) * (.55 + .45 * np.cos(a) if arc else 1), w, r * .8, 0, 0, ('#ffe07a', '#ffb02e', '#f0402a'), os, .24, .85, nt=7, nu=6); C.lueurs.append(q)
def couronne(o, rx, ry, N, tour, dirn, l, w, ep, cs, os, courbe=.1, cote=.0, face=(.5, .5, 1), bas=.3, k=.012):
    """un rang de crinière autour du visage : N mèches, dirn(x, y) leur direction"""
    r = []
    for i in range(N): a = 2 * np.pi * (i + tour) / N; x, y = np.sin(a), np.cos(a); r.append(Petale((o[0] + x * rx, o[1] + y * ry, o[2]), dirn(x, y), (x * face[0], y * face[1], face[2]), l * (1 - bas * np.clip(-y, 0, 1)), w, ep, courbe, cote * np.sign(x) * (1 if y > -.2 else -1) if abs(x) > .01 else 0, cs, os(i) if callable(os) else os, .38, .85, k=k))
    return r
def leiwchen2():
    """l'adolescent : haut sur pattes, la crinière couchée par un vent de soleil, une longue queue qui porte son astre"""
    C = Creature(1.2); C.pas = .0118; C.infos['couchee'] = {'av': [-1.6, .1], 'ar': [-.96, 2.18], 'pied': 1}
    C.os('torse', (0, .56, -.02)); C.os('cou', (0, .68, .18), 'torse'); C.os('tete', (0, .82, .25), 'cou')
    for s, n in S2:
        C.os('oreille' + n, (s * .105, 1.0, .24), 'tete')
        C.os('av' + n, (s * .09, .55, .14), 'torse'); C.os(f'av{n}2', (s * .102, .36, .1), 'av' + n); C.os(f'av{n}3', (s * .104, .11, .135), f'av{n}2')
        C.os('ar' + n, (s * .09, .55, -.23), 'torse'); C.os(f'ar{n}2', (s * .122, .37, -.15), 'ar' + n); C.os(f'ar{n}3', (s * .112, .16, -.3), f'ar{n}2')
    C.os('queue1', (0, .62, -.34), 'torse'); C.os('queue2', (0, .54, -.52), 'queue1'); C.os('queue3', (0, .62, -.69), 'queue2'); C.os('queue4', (0, .8, -.74), 'queue3')
    for i in range(3): C.os(f'meche{i + 1}', (0, .88, .18), 'tete')
    c, fa = C.chair, C.facettes; poil = degrade(1, .42, .7, '#ffe3a0', '#ffc94f', OR, '#eda327')
    c += [F(ell((0, .575, .13), (.122, .155, .145)), poil, 'torse'), F(ell((0, .585, -.05), (.1, .105, .2)), poil, 'torse', .1), F(ell((0, .575, -.22), (.115, .125, .13)), poil, 'torse', .08), F(cone((0, .65, .16), (0, .83, .25), .105, .092), OR, 'cou', .08)]
    crane = degrade(1, .78, 1.04, '#ffdc8a', OR, '#eda327')
    c += [F(ell((0, .92, .27), (.15, .128, .138)), crane, 'tete', .05), F(ell((0, .868, .295), (.148, .085, .112)), crane, 'tete', .07), F(ell((0, .872, .395), (.044, .048, .075), (('x', 14),)), '#ffd98a', 'tete', .045)]
    c += [F(miroir(ell((.03, .832, .425), (.042, .035, .05))), CREME, 'tete', .02), F(ell((0, .803, .405), (.04, .03, .045)), CREME, 'tete', .03), F(ell((0, .862, .476), (.03, .018, .016)), '#9c3a22', 'tete', .008)]
    for s, n in S2:
        o = (s * .115, 1.03, .24); c += [F(ell(o, (.05, .06, .03), (('z', s * 24),)), OR, 'oreille' + n, .025), F(ell((o[0], o[1] - .002, o[2] + .024), (.028, .036, .014)), '#ff9a55', 'oreille' + n, .008)]
        c.append(lame((s * .115, .845, .3), (s, -.42, -.35), (s * .4, 0, 1), .13, .045, .026, 0, .1 * s, ('#ffdc8a', CREME), 'tete', .4, k=.02))      # les favoris
        q = degrade(1, .1, .42, ROUGE, FEU, '#ffb22e', OR)
        c += patte(s, 'av' + n, (.09, .55, .13), (.102, .36, .09), (.104, .11, .13), (.107, .042, .16), (.078, .046, .038), q, ROUGE, (.052, .041, .068), dr=.0235)
        c += patte(s, 'ar' + n, (.085, .56, -.22), (.12, .37, -.14), (.112, .165, -.3), (.116, .042, -.26), (.105, .056, .034), q, ROUGE, (.052, .041, .068), dr=.0235)
        for (x, y, z), j, l in (((.113, .2, -.292), 'ar', .13),): c.append(lame((s * x, y, z), (s * .25, .75, -1), (s, .1, .2), l, .038, .018, .1, 0, (FEU, ROUGE, '#c92033'), f'{j}{n}2', .3, k=.02))      # une flammèche au jarret
    # la crinière : un rang de lumière contre le visage, deux rangs de feu couchés vers l'arrière, puis l'encolure
    for r in couronne((0, .9, .205), .118, .1, 13, 0, lambda x, y: (x, y * .95 + .12, -.62), .23, .06, .03, ('#ffe99a', '#ffc23a', '#ff8a24', '#f0502a'), lambda i: f'meche{i % 3 + 1}', .1, .1, bas=.25): C.lueurs.append(r)
    fa += couronne((0, .9, .15), .115, .1, 13, .5, lambda x, y: (x * .85, y * .85 + .22, -1), .31, .072, .034, (FEU, '#f2502a', ROUGE, '#c4202f'), lambda i: f'meche{i % 3 + 1}', .14, .1, bas=.2)
    fa += couronne((0, .87, .11), .1, .09, 9, 0, lambda x, y: (x * .75, y * .6 + .05, -1.25), .37, .078, .036, ('#e2342f', '#c4202f', '#a3172b'), 'cou', .12, .06, bas=.1)
    c.append(F(ell((0, .88, .15), (.13, .13, .1)), FEU, 'tete', .03))
    fa += [Petale((x, y, z), (x * .8, -.6, -1), (x * 2.4, 1, -.3), l, .07, .034, -.1, 0, (ROUGE, '#c4202f', '#a3172b'), 'cou', .4, k=.02) for x, y, z, l in ((0, .8, .1, .32), (-.06, .74, .13, .27), (.06, .74, .13, .27))]
    c += [lame((x, y, .27 - abs(x) * .6), (x * 1.5, -1, .1), (x * 2.4, .2, 1), l, .055, .036, -.1, 0, (OR, '#ffdc8a', CREME), 'cou', .42, k=.02) for x, y, l in ((0, .76, .27), (-.066, .77, .22), (.066, .77, .22))]
    P = [(0, .625, -.32), (0, .555, -.46), (0, .53, -.6), (0, .64, -.73), (0, .82, -.75), (0, .93, -.69)]
    def qf(p): a, b, d = doux((-.44 - p[:, 2]) / .14), doux((-.6 - p[:, 2]) / .12), doux((p[:, 1] - .68) / .14) * (p[:, 2] < -.55); return [('queue1', 1 - a), ('queue2', a * (1 - b)), ('queue3', a * b * (1 - d)), ('queue4', a * b * d)]
    c.append(F(tube(P, [.042, .032, .027, .025, .024, .022], 26), degrade(1, .6, .9, OR, OR, FEU), qf, .05))
    soleil3(C, (0, 1.03, -.665), (1, 0, .55), .078, .022, 12, .115, .032, 'queue4', .0092, .66)
    base = C.f; soleil = u2(oval2(0, 0, .013, .013), *[seg2((np.sin(a) * .023, np.cos(a) * .023), (np.sin(a) * .036, np.cos(a) * .036), .0046) for a in np.arange(8) * np.pi / 4]); C.lueurs.append((pose(base, soleil, (0, 1.0, .38), (0, .45, 1), ep=.004, prof=.12), '#ffe27a', 'tete', .0045))
    C.yeux(.078, .91, .046, .054, ('#a33a12', '#f08a1c', '#ffe27a'), penche=9, regard=.4, peau='#efaa2e')
    C.bouche(.818, .034, .5, .55, forme='museau', base=devant(C.f, .36))
    return C

def ecailles(pts, rs, n=9, long=.62, relief=.007, cs=('#c9283a', '#ff8a3c', '#ffd978'), bord='#8e1430'):
    """une queue de sirène : un tube couvert d'écailles rondes qui se recouvrent, plus petites vers le bout. Rend le champ, la couleur et la position le long du tube (0 à 1)"""
    m = 72; p = np.array(pts, float); q = np.vstack([2 * p[0] - p[1], p, 2 * p[-1] - p[-2]]); T = np.linspace(0, len(p) - 1, m); c = []
    for t in T: i = min(int(t), len(p) - 2); t -= i; a, b, d, e = q[i:i + 4]; c.append(.5 * (2 * b + (d - a) * t + (2 * a - 5 * b + 4 * d - e) * t * t + (3 * b - a - 3 * d + e) * t ** 3))
    c = np.array(c); r = np.interp(T, np.linspace(0, len(p) - 1, len(rs)), rs); d = np.gradient(c, axis=0); d /= L(d)[:, None]; e1 = [V(1, 0, 0)]
    for i in range(m): x = e1[-1] - (e1[-1] @ d[i]) * d[i]; e1.append(U_(x))
    e1 = np.array(e1[1:]); e2 = np.cross(d, e1); pas = np.r_[0, L(np.diff(c, axis=0))]; s = np.cumsum(pas); u_ = np.cumsum(pas / (r * long)); K = np.stack([hexa(x) for x in cs])
    def loc(P):
        P = P.reshape(-1, 3); i = np.concatenate([((x[:, None] - c[None]) ** 2).sum(-1).argmin(1) for x in np.array_split(P, max(1, len(P) // 40000))]); w = P - c[i]; h = (w * d[i]).sum(-1); h = np.where((i > 0) & (i < m - 1), np.clip(h, -.02, .02), np.clip(h, -.001, .001)); w = w - h[:, None] * d[i]
        return i, h, L(w), np.arctan2((w * e2[i]).sum(-1), (w * e1[i]).sum(-1)), u_[i] + h / (r[i] * long)
    def motif(u, a):                           # la première écaille qui couvre le point, en partant du corps : 0 en son milieu, 1 au bord
        v = a * n / (2 * np.pi); q_ = np.full(u.shape, 1.); k0 = np.floor(u); g = np.zeros(u.shape)
        for k in (k0 - 1, k0): b = v + .5 * (k % 2); y = b - np.round(b); z = np.hypot((u - k) / 1.62, y / .62); ici = (z < 1) & (q_ >= 1); q_ = np.where(ici, z, q_); g = np.where(ici, (u - k) / 1.62, g)
        return np.clip(q_, 0, 1), g
    def f(P): i, h, R, a, u = loc(P); rr = np.interp(s[i] + h, s, r); q_, g = motif(u, a); return (R - rr - relief * np.clip(rr / .08, .3, 1) * (g * 1.1 - .5 - .9 * doux((q_ - .8) / .2))).reshape(P.shape[:-1]) * .8
    def couleur_(P):
        i, h, R, a, u = loc(P); q_, g = motif(u, a); t = np.clip(g * .75 + .3 + .12 * np.cos(a - np.pi / 2), 0, .999) * (len(K) - 1); j = t.astype(int); w = (t - j)[:, None]; x = K[j] * (1 - w) + K[np.minimum(j + 1, len(K) - 1)] * w; e = (doux((q_ - .82) / .16) * .75)[:, None]; return x * (1 - e) + hexa(bord) * e
    return f, couleur_, lambda P: s[loc(P)[0]] / s[-1]

def leiwchen3():
    """Melusino : le lion ailé à queue de sirène, d'après Mélusine, la fée de l'Alzette ; un soleil se lève derrière sa tête"""
    C = Creature(1.35); C.pas = .0142; C.infos['couchee'] = {'av': [-1.66, .16], 'ar': [-1.02, 2.24], 'pied': 1}      # le sphinx : pattes allongées, hanches repliées
    C.os('torse', (0, .65, -.02)); C.os('cou', (0, .78, .23), 'torse'); C.os('tete', (0, .92, .32), 'cou')
    for s, n in S2:
        C.os('oreille' + n, (s * .095, 1.07, .33), 'tete'); C.os('aile' + n, (s * .1, .82, .04), 'torse')
        C.os('av' + n, (s * .11, .64, .18), 'torse'); C.os(f'av{n}2', (s * .12, .42, .13), 'av' + n); C.os(f'av{n}3', (s * .12, .13, .17), f'av{n}2')
        C.os('ar' + n, (s * .11, .64, -.28), 'torse'); C.os(f'ar{n}2', (s * .145, .42, -.19), 'ar' + n); C.os(f'ar{n}3', (s * .132, .18, -.36), f'ar{n}2')
    Q = [(0, .69, -.3), (.0, .62, -.5), (.02, .5, -.7), (.08, .47, -.88), (.17, .6, -1.02), (.22, .8, -1.03)]
    for i in range(4): C.os(f'queue{i + 1}', Q[i + 1] if i else (0, .66, -.4), f'queue{i}' if i else 'torse')
    for i in range(3): C.os(f'meche{i + 1}', (0, .96, .26), 'tete')
    c, fa = C.chair, C.facettes; poil = degrade(1, .46, .84, '#ffe3a0', '#ffc94f', OR, '#eda327')
    c += [F(ell((0, .665, .16), (.15, .185, .165)), poil, 'torse'), F(ell((0, .67, -.06), (.124, .128, .24)), poil, 'torse', .1), F(ell((0, .66, -.27), (.135, .145, .145)), poil, 'torse', .08), F(cone((0, .76, .2), (0, .93, .32), .13, .105), OR, 'cou', .08)]
    crane = degrade(1, .86, 1.1, '#ffdc8a', OR, '#eda327')
    c += [F(ell((0, .99, .355), (.132, .112, .125)), crane, 'tete', .05), F(ell((0, .945, .375), (.13, .078, .104)), crane, 'tete', .06), F(ell((0, .95, .475), (.043, .044, .08), (('x', 14),)), '#ffd98a', 'tete', .045)]
    c += [F(miroir(ell((.03, .908, .508), (.042, .034, .05))), CREME, 'tete', .02), F(ell((0, .878, .487), (.04, .032, .045)), CREME, 'tete', .03), F(ell((0, .938, .56), (.031, .018, .016)), '#9c3a22', 'tete', .008)]
    for s, n in S2:
        o = (s * .104, 1.092, .33); c += [F(ell(o, (.044, .052, .027), (('z', s * 26),)), OR, 'oreille' + n, .025), F(ell((o[0], o[1] - .002, o[2] + .022), (.025, .031, .012)), '#ff9a55', 'oreille' + n, .008)]
        c.append(lame((s * .1, .925, .375), (s, -.5, -.3), (s * .4, 0, 1), .13, .045, .026, 0, .1 * s, ('#ffdc8a', CREME), 'tete', .4, k=.02))
        q = degrade(1, .12, .5, ROUGE, FEU, '#ffb22e', OR)
        c += patte(s, 'av' + n, (.105, .64, .17), (.12, .42, .12), (.12, .135, .165), (.124, .048, .2), (.1, .06, .05), q, ROUGE, (.066, .047, .082), dr=.029)
        c += patte(s, 'ar' + n, (.1, .65, -.27), (.142, .42, -.19), (.132, .19, -.36), (.136, .048, -.31), (.128, .068, .044), q, ROUGE, (.066, .047, .082), dr=.029)
        for (x, y, z), j, l in (((.133, .22, -.345), 'ar', .18),): fa.append(Petale((s * x, y, z), (s * .25, .6, -1), (s, .1, .2), l, .042, .018, .1, 0, ('#ff9a3c', '#ffd978', '#fff1cf'), f'{j}{n}2', .3))      # de petites nageoires aux pattes
        # l'aile : un bras, un rang de grandes rémiges d'aurore, deux rangs de couvertures
        bras = [V(s * .09, .8, .04), V(s * .2, .98, .0), V(s * .33, 1.06, -.1), V(s * .43, 1.08, -.21)]; c.append(F(tube(bras, [.056, .046, .036, .026], 8), degrade(1, .8, 1.05, OR, '#ffe3a0'), 'aile' + n, .04))
        sur = lambda t: (lambda i, u: bras[i] * (1 - u) + bras[i + 1] * u)(min(int(t * 3), 2), t * 3 - min(int(t * 3), 2)); face = V(s * .8, -.27, .5)
        for N, l0, l1, w, h, cs in ((7, .5, .3, .07, -.006, ('#fff1cf', '#ffd978', '#ffa63c', '#f0502a', ROUGE)), (6, .32, .22, .068, .026, ('#ffd978', CREME, '#ffe3a0', '#ffb02e')), (5, .2, .15, .058, .044, ('#ffd978', '#ffe9b8', CREME))):
            for i in range(N):
                t = i / (N - 1); a = np.radians(47 - 85 * (1 - t) ** .85); d = V(s * (.5 - .12 * (1 - t)), np.sin(a), -np.cos(a)); fa.append(Petale(sur(.12 + .88 * t) + U_(face) * h, d, face, l1 + (l0 - l1) * np.sin(np.pi * (.18 + .5 * t)), w, .021, .1, .09 * s, cs, 'aile' + n, .6, .7, attache=.5 if h < 0 else .2, nt=9 if h < 0 else 7, nu=8 if h < 0 else 6))
    # la crinière : un collier de lumière, puis de longues mèches qui coulent sur les épaules et le poitrail
    for r in couronne((0, .97, .3), .105, .09, 13, 0, lambda x, y: (x, y * .95 + .1, -.6), .17, .05, .028, ('#ffe99a', '#ffc23a', '#ff8a24'), lambda i: f'meche{i % 3 + 1}', .1, .1, bas=.1): C.lueurs.append(r)
    fa += couronne((0, .97, .25), .11, .1, 13, .5, lambda x, y: (x * .75, y * .8 + .1, -1), .27, .072, .034, (FEU, '#f2502a', ROUGE), lambda i: f'meche{i % 3 + 1}', .16, .14, bas=0)
    fa += couronne((0, .92, .2), .12, .1, 8, 0, lambda x, y: (x * .62, y * .5 - .5, -.95), .34, .1, .04, (ROUGE, '#c4202f', '#a3172b'), 'cou', .16, .12, bas=0)
    c.append(F(ell((0, .95, .24), (.125, .125, .09)), FEU, 'tete', .03))
    c += [lame((x, y, .36 - abs(x) * .75), (x * 1.3, -1, .16), (x * 2.4, .2, 1), l, .068, .044, -.16, 0, cs, 'cou', .42, k=.018) for x, y, l, cs in ((0, .82, .34, ('#ffb22e', '#ffdc8a', CREME)), (-.075, .84, .3, ('#ffb22e', '#ffdc8a', CREME)), (.075, .84, .3, ('#ffb22e', '#ffdc8a', CREME)))]
    # la queue de sirène, ses nageoires, et la grande caudale
    f, co, ou = ecailles(Q, [.128, .115, .092, .07, .054, .04], 8, .8, .008); poids = lambda p: (lambda x: [(f'queue{i + 1}', np.clip(1 - np.abs(x - i), 0, 1)) for i in range(4)])(np.clip(ou(p) * 4.6 - .5, 0, 3)); fa.append((f, co, poids, .0142))
    nage = ('#ffd978', '#ff9a3c', '#f0502a', '#d42a45'); B = V(*Q[-1])
    for s in (-1, 1):
        a = U_((1, 0, .75)) * s
        for h, l, w, ct in ((.5, .4, .115, .34), (-.12, .27, .08, .3)): r = Petale(B - V(0, .02, 0), a * 1 + V(0, h * 1.25, -.1), (.75, .1, -1), l, w, .017, .12, ct * (1 if s < 0 else -1), nage, 'queue4', .56, .8, creux=.1); C.lueurs.append(r)
    for (x, y, z), d, l, j in (((0, .79, -.42), (0, .7, -1), .17, 'queue1'), ((0, .71, -.55), (0, .75, -1), .19, 'queue1'), ((.02, .6, -.68), (0, .8, -1), .16, 'queue2')): r = Petale((x, y - .03, z), d, (1, 0, 0), l, .05, .015, 0, -.12, nage, j, .5, .8); C.lueurs.append(r)
    for s in (-1, 1): r = Petale((s * .085, .58, -.56), (s, -.25, -.9), (s * -.2, 1, 0), .21, .062, .015, .15, 0, nage, 'queue1', .55, .8); C.lueurs.append(r)
    # le halo : un soleil qui se lève derrière la tête
    soleil3(C, (0, 1.02, .15), (0, .22, 1), .285, .016, 11, .13, .036, 'cou', .0105, .6, arc=1.5)
    base = C.f; soleil = u2(oval2(0, 0, .013, .013), *[seg2((np.sin(a) * .023, np.cos(a) * .023), (np.sin(a) * r, np.cos(a) * r), .0044) for a, r in zip(np.arange(8) * np.pi / 4, (.044, .031) * 4)]); C.lueurs.append((pose(base, soleil, (0, 1.055, .46), (0, .5, 1), ep=.004, prof=.12), '#ffe27a', 'tete', .0045))
    C.yeux(.068, .982, .037, .042, ('#a33a12', '#f08a1c', '#ffe27a'), penche=12, regard=.4, peau='#efaa2e')
    C.bouche(.894, .034, .45, .55, forme='museau', base=devant(C.f, .43))
    return C

def leiwchen4():
    """Sonneléiw, le lion-soleil : la robe d'ivoire, un soleil entier derrière la tête, une couronne de rayons, et deux ailes d'eau de l'Alzette sous les ailes d'aurore"""
    C = leiwchen3(); C.taille = 1.42; C.garde = .16; fa = C.facettes; ivoire = hexa('#fffefa')
    def clair(c, k):                            # l'or pâlit jusqu'à l'ivoire ; le rouge et le brun restent
        def f(p): x = couleur(c, p); j = (np.clip((x[..., 1] - .3) / .3, 0, 1) * k)[..., None]; return x * (1 - j) + ivoire * j
        return f
    for z in C.chair: z.c = clair(z.c, .86)
    EAU = ('#ffffff', '#dff6ff', '#8fdcff', '#3fb4ee', '#1b86cf')
    for s, n in S2:                             # les ailes d'eau : plus basses, plus en arrière, chaque plume finit en goutte bleue
        for N, l0, l1, w, h, cs in ((6, .44, .27, .064, -.02, EAU), (4, .25, .17, .054, .012, ('#ffffff', '#eafaff', '#aee6ff'))):
            for i in range(N):
                t = i / (N - 1); a = np.radians(8 - 78 * (1 - t)); o = V(s * (.1 + .12 * t), .7 + .05 * t, -.06 - .1 * t); d = V(s * (.75 - .2 * (1 - t)), np.sin(a), -np.cos(a) * .85)
                fa.append(Petale(o, d, V(s * .7, .1, .6), l1 + (l0 - l1) * np.sin(np.pi * (.2 + .5 * t)), w, .019, .12, .08 * s, cs, 'aile' + n, .6, .7, attache=.5 if h < 0 else .2, nt=8, nu=7))
    # la crinière s'allonge : un manteau de flammes sur le dos et les épaules, liseré d'or
    fa += couronne((0, .95, .2), .135, .12, 11, .5, lambda x, y: (x * .8, y * .55 - .3, -1), .4, .085, .034, ('#ffcf52', '#ff7a2a', '#e2342f', '#8e1430'), lambda i: f'meche{i % 3 + 1}', .2, .16, bas=.1)
    # le soleil entier, et un second cercle plus fin
    soleil3(C, (0, 1.02, .1), (0, .2, 1), .37, .013, 24, .13, .034, 'cou', .0105, .55)
    # la couronne : cinq rayons et leurs perles
    for i, a in enumerate(np.radians([-64, -32, 0, 32, 64])):
        d = V(np.sin(a) * .55, 1, -.12 + .1 * np.cos(a)); o = V(np.sin(a) * .098, 1.075 + .012 * np.cos(a), .335 + np.cos(a) * .06); l = .15 if i == 2 else .115 if i % 2 else .09
        C.lueurs.append(Petale(o, d, (np.sin(a), .1, np.cos(a)), l, .03, .014, 0, 0, ('#ffb52e', '#ffe27a', '#fff8d8'), 'tete', .4, .8))
        C.lueurs.append((boule(o + U_(d) * (l + .012), .0135), '#8fe6ff' if i % 2 else '#ffffff', 'tete', .005))
    # trois perles de la Source Dorée tournent autour de lui
    C.infos['orbite'] = [0, .72, 0]
    for i, c in enumerate(('#ffffff', '#ffc2dc', '#ffe27a')):
        a = i * 2 * np.pi / 3 + .5; o = (np.sin(a) * .62, .62 + .1 * i, np.cos(a) * .62); C.os(f'orbite{i + 1}', o, 'torse'); C.lueurs.append((boule(V(*o), .034), c, f'orbite{i + 1}', .008))
    return C
