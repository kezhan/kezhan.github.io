# Bibliothèque de modélisation pour « Le musée des dinosaures ».
# Tourne avec Blender en Python (pip install bpy). Tout est fabriqué par le code :
#   - l'animal vivant : un corps « lofté » le long de la colonne (anneaux elliptiques), des pattes, une
#     armature, des poids de peau, deux animations (marche, repos) ;
#   - son squelette : des pièces séparées (crâne, cou, dos, bassin, queue, pattes…), calculées à partir
#     du même corps, donc le squelette tient exactement dans l'animal.
# Repère Blender : x vers l'avant (le museau), y vers la gauche, z vers le haut, en mètres.
import bpy, bmesh, math
import numpy as np
from mathutils import Matrix, Vector

Y = np.array([0.0, 1.0, 0.0])
TAU = math.pi * 2


def lin(h):
    """'#rrggbb' (sRGB) -> triplet linéaire, comme l'attend glTF."""
    h = h.lstrip('#')
    def f(c):
        c = int(c, 16) / 255
        return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4
    return (f(h[0:2]), f(h[2:4]), f(h[4:6]))


def mel(a, b, t):
    t = max(0.0, min(1.0, t))
    return tuple(a[i] + (b[i] - a[i]) * t for i in range(3))


def doux(t):
    t = max(0.0, min(1.0, t))
    return t * t * (3 - 2 * t)


def unit(v):
    v = np.array(v, float)
    n = np.linalg.norm(v)
    return v / n if n > 1e-9 else v


def spline(P, u):
    """Catmull-Rom sur les points de contrôle P, u en unités d'indice de contrôle."""
    k = len(P)
    u = max(0.0, min(k - 1.0, u))
    j = min(int(u), k - 2)
    t = u - j
    p0, p1, p2, p3 = P[max(j - 1, 0)], P[j], P[j + 1], P[min(j + 2, k - 1)]
    return 0.5 * (2 * p1 + (-p0 + p2) * t + (2 * p0 - 5 * p1 + 4 * p2 - p3) * t * t + (-p0 + 3 * p1 - 3 * p2 + p3) * t ** 3)


def poids_chaine(os, u):
    """os : [(nom, a, b)] en unités de contrôle. Mélange doux entre os voisins le long de la chaîne."""
    iv = sorted([(min(a, b), max(a, b), n) for n, a, b in os])
    k = 0
    for i, (lo, hi, n) in enumerate(iv):
        if u >= lo: k = i
    lo, hi, n = iv[k]
    s = max(0.0, min(1.0, (u - lo) / (hi - lo)))
    if s < 0.5 and k > 0: return {n: 0.5 + s, iv[k - 1][2]: 0.5 - s}
    if s >= 0.5 and k < len(iv) - 1: return {n: 1.5 - s, iv[k + 1][2]: s - 0.5}
    return {n: 1.0}


class Forme:
    """Un maillage en construction : sommets, couleur et poids par sommet, faces (lisses ou à facettes)."""
    def __init__(s):
        s.v, s.c, s.p, s.f, s.l = [], [], [], [], []

    def som(s, p, c, poids=None):
        s.v.append((float(p[0]), float(p[1]), float(p[2]))); s.c.append(c); s.p.append(poids or {})
        return len(s.v) - 1

    def face(s, idx, lisse=True):
        s.f.append(tuple(idx)); s.l.append(lisse)

    def miroir(s, depuis, renomme=None):
        """Recopie en miroir (y -> -y) tout ce qui a été ajouté depuis l'indice de sommet `depuis`."""
        nv, nf = len(s.v), len(s.f)
        f0 = next((i for i, f in enumerate(s.f) if min(f) >= depuis), nf)
        for i in range(depuis, nv):
            x, y, z = s.v[i]
            p = s.p[i]
            if renomme: p = {renomme(k): w for k, w in p.items()}
            s.som((x, -y, z), s.c[i], p)
        for i in range(f0, nf):
            s.face([j - depuis + nv for j in reversed(s.f[i])], s.l[i])

    def objet(s, nom, mat, centre=False):
        me = bpy.data.meshes.new(nom)
        v = np.array(s.v, float)
        o = np.zeros(3)
        if centre and len(v):
            o = (v.min(0) + v.max(0)) / 2
            v = v - o
        me.from_pydata([tuple(p) for p in v], [], s.f)
        bm = bmesh.new(); bm.from_mesh(me)
        bmesh.ops.recalc_face_normals(bm, faces=bm.faces)
        bm.to_mesh(me); bm.free()
        me.polygons.foreach_set('use_smooth', s.l)
        col = me.color_attributes.new('Col', 'FLOAT_COLOR', 'POINT')
        for i, c in enumerate(s.c): col.data[i].color = (c[0], c[1], c[2], 1.0)
        me.color_attributes.active_color = col
        me.materials.append(mat)
        ob = bpy.data.objects.new(nom, me)
        ob.location = tuple(o)
        bpy.context.scene.collection.objects.link(ob)
        noms = sorted({k for p in s.p for k in p})
        for n in noms:
            g = ob.vertex_groups.new(name=n)
            for i, p in enumerate(s.p):
                if n in p: g.add([i], p[n], 'REPLACE')
        return ob

    def tris(s):
        return sum(len(f) - 2 for f in s.f)


def tube(F, C, W, H=None, cote=Y, n=8, e=2.0, coul=None, poids=None, bouts=(True, True), lisse=True, H2=None):
    """Loft le long des centres C : anneaux de demi-largeur W (selon `cote`) et demi-hauteur H (H2 vers le bas)."""
    C = np.array(C, float); N = len(C)
    W = np.broadcast_to(np.array(W, float), (N,))
    H = W if H is None else np.broadcast_to(np.array(H, float), (N,))
    H2 = H if H2 is None else np.broadcast_to(np.array(H2, float), (N,))
    cote = np.array(cote, float)
    an = []
    for i in range(N):
        t = unit(C[min(i + 1, N - 1)] - C[max(i - 1, 0)])
        sd = unit(cote - t * np.dot(cote, t))
        up = np.cross(t, sd)
        r = []
        for k in range(n):
            a = TAU * k / n
            ca, sa = math.cos(a), math.sin(a)
            cx = math.copysign(abs(ca) ** (2 / e), ca); cy = math.copysign(abs(sa) ** (2 / e), sa)
            p = C[i] + sd * W[i] * cx + up * (H[i] if cy >= 0 else H2[i]) * cy
            r.append(F.som(p, coul(i, cy, p) if coul else (1, 1, 1), poids(i, p) if poids else None))
        an.append(r)
    for i in range(N - 1):
        for k in range(n):
            F.face([an[i][k], an[i][(k + 1) % n], an[i + 1][(k + 1) % n], an[i + 1][k]], lisse)
    for bout, i in ((bouts[0], 0), (bouts[1], N - 1)):
        if bout:
            F.face(an[i] if i else list(reversed(an[i])), lisse and n > 6)
    return an


def boule(F, c, r, coul, poids=None, n=8, m=5, rot=None, lisse=True):
    """Ellipsoïde de centre c et de rayons r (3), éventuellement tourné par la matrice 3x3 `rot`."""
    c = np.array(c, float); r = np.broadcast_to(np.array(r, float), (3,))
    R = np.eye(3) if rot is None else np.array(rot, float)
    def pt(v): return c + R @ (np.array(v) * r)
    haut = F.som(pt((0, 0, 1)), coul, poids); bas = F.som(pt((0, 0, -1)), coul, poids)
    an = []
    for j in range(1, m):
        ph = math.pi * j / m
        an.append([F.som(pt((math.sin(ph) * math.cos(TAU * k / n), math.sin(ph) * math.sin(TAU * k / n), math.cos(ph))), coul, poids) for k in range(n)])
    for k in range(n):
        F.face([haut, an[0][k], an[0][(k + 1) % n]], lisse)
        F.face([bas, an[-1][(k + 1) % n], an[-1][k]], lisse)
        for j in range(len(an) - 1):
            F.face([an[j][k], an[j + 1][k], an[j + 1][(k + 1) % n], an[j][(k + 1) % n]], lisse)


def pointe(F, a, b, r, coul, poids=None, n=6, courbe=None, coul2=None, lisse=True, cote=Y, aplat=1.0, ts=(0, 0.35, 0.7, 1.0), bouts=(True, True)):
    """Corne, dent, griffe : de la base a à la pointe b, rayon r à la base. `courbe` décale le milieu."""
    a = np.array(a, float); b = np.array(b, float)
    cb = np.zeros(3) if courbe is None else np.array(courbe, float)
    C = [a + (b - a) * t + cb * math.sin(math.pi * t) for t in ts]
    W = [r * (1 - t) ** 0.8 + 0.001 for t in ts]
    c2 = coul2 or coul
    tube(F, C, W, [w * aplat for w in W], cote=cote, n=n, coul=lambda i, cy, p: mel(coul, c2, ts[i]), poids=(lambda i, p: poids) if poids else None, lisse=lisse, bouts=bouts)


class Corps:
    """La ligne du corps, de la pointe de la queue au bout du museau, et tout ce qui se mesure dessus."""
    def __init__(s, spec):
        s.spec = spec
        st = spec['corps']
        s.K = len(st)
        s.P = np.array([a[:5] for a in st], float)
        s.E = np.array([a[5] if len(a) > 5 else 2.0 for a in st], float)
        s.os = [(n, a, b) for n, a, b, _ in spec['os']]

    def val(s, u):
        v = spline(s.P, u)
        v[2:] = np.maximum(v[2:], 0.004)
        return v

    def centre(s, u):
        v = s.val(u)
        return np.array([v[0], 0.0, v[1]])

    def repere(s, u):
        t = unit(s.centre(min(u + 0.03, s.K - 1)) - s.centre(max(u - 0.03, 0)))
        return t, np.cross(t, Y)

    def point(s, u, lat, haut):
        """Point dans l'anneau u : lat et haut entre -1 et 1 (fractions de la demi-largeur, de la demi-hauteur)."""
        v = s.val(u); t, up = s.repere(u)
        return s.centre(u) + Y * v[2] * lat + up * (v[3] if haut >= 0 else v[4]) * haut

    def surface(s, u, ang, k=1.0):
        """Point de la peau à l'angle ang (degrés : 0 = flanc gauche, 90 = dos, -90 = ventre)."""
        a = math.radians(ang); e = float(np.interp(u, range(s.K), s.E))
        ca, sa = math.cos(a), math.sin(a)
        return s.point(u, k * math.copysign(abs(ca) ** (2 / e), ca), k * math.copysign(abs(sa) ** (2 / e), sa))

    def poids(s, u):
        return poids_chaine(s.os, u)

    def haut_colonne(s, u):
        cc = s.spec['colonne']
        return float(np.interp(u, [c[0] for c in cc], [c[1] for c in cc]))

    def vertebre(s, u):
        return s.point(u, 0, s.haut_colonne(u))


# ------------------------------------------------------------------ l'animal vivant

def couleur_peau(spec, u, cy):
    pal = spec['coul']
    t = (cy + 1) / 2
    c = mel(pal['ventre'], pal['flanc'], doux(t / 0.42)) if t < 0.42 else mel(pal['flanc'], pal['dos'], doux((t - 0.42) / 0.4))
    if 'raies' in pal and cy > -0.1:
        f, u0, u1 = pal.get('raies_f', 1.4), pal.get('raies_u', (0, 99))[0], pal.get('raies_u', (0, 99))[1]
        if u0 <= u <= u1:
            k = 0.5 + 0.5 * math.sin(u * f * TAU)
            c = mel(c, pal['raies'], doux((k - 0.45) / 0.25) * doux((cy + 0.1) / 0.5) * 0.75)
    if 'bec' in pal and u > pal['bec_u']:
        c = mel(c, pal['bec'], doux((u - pal['bec_u']) / 0.5))
    return c


def patte_chair(F, spec, pat, cote):
    """Une patte du côté gauche (y > 0) ; l'appelant la recopie en miroir."""
    pal = spec['coul']
    P = np.array([p[:5] for p in pat['pts']], float)
    K = len(P)
    N = pat.get('anneaux', 3 * (K - 1) + 1)
    us = np.linspace(0, K - 1, N)
    V = np.array([spline(P, u) for u in us])
    V[:, 3:] = np.maximum(V[:, 3:], 0.01)
    if pat.get('arrondi', True):      # le haut de la cuisse s'arrondit et rentre dans le corps
        d = V[0].copy(); d[2] += d[3] * 0.3; d[1] -= d[4] * 0.3; d[3:] *= 0.55
        V = np.vstack([d, V]); us = np.concatenate([[0.0], us]); N += 1
    os = [(f"{b}_{pat['nom']}.G", a, c) for b, a, c in pat['os']]
    racine = pat.get('racine')
    def poids(i, p):
        w = poids_chaine(os, us[i])
        if racine and us[i] < 0.5:   # le haut de la patte reste accroché au corps
            k = 1 - us[i] / 0.5
            w = {n: x * (1 - 0.6 * k) for n, x in w.items()}; w[racine] = 0.6 * k
        return w
    sombre = mel(pal['flanc'], pal['dos'], 0.6)
    def coul(i, cy, p):
        return mel(mel(pal['flanc'], pal['ventre'], 0.3 * (p[1] < P[0][1])), sombre, doux(us[i] / (K - 1)) * 0.5)
    tube(F, V[:, :3], V[:, 4], V[:, 3], cote=Y, n=pat.get('cotes', 12), coul=coul, poids=poids)     # 12 côtés : une cuisse ronde, sans arêtes
    fin = V[-1]; w_pied = {os[-1][0]: 1.0}
    c_pied = coul(N - 1, 0, fin)
    ongle = pal.get('ongle', lin('#3a3230'))
    r = fin[3]
    if pat['pied'] == 'rond':
        boule(F, (fin[0] + r * 0.25, fin[1], r * 0.55), (r * 1.45, r * 1.25, r * 0.6), c_pied, w_pied, n=8, m=4)
        for k in (-1, 0, 1):
            boule(F, (fin[0] + r * 1.45 - abs(k) * r * 0.3, fin[1] + k * r * 0.75, r * 0.3), (r * 0.36, r * 0.36, r * 0.32), ongle, w_pied, n=6, m=3)
    elif pat['pied'] == 'griffes':
        L = pat.get('doigt', r * 4)
        for k in (-1, 0, 1):
            a = np.array([fin[0], fin[1], max(fin[2], r * 0.7)])
            b = a + np.array([L * (1 - 0.18 * abs(k)) * math.cos(k * 0.45), L * math.sin(k * 0.45), 0]); b[2] = r * 0.3
            pointe(F, a, b, r * 0.8, c_pied, w_pied, n=6, coul2=ongle, courbe=(0, 0, r * 0.5))
        a = np.array([fin[0], fin[1], max(fin[2], r)])
        pointe(F, a, a + np.array([-L * 0.4, -r, 0.0]), r * 0.5, c_pied, w_pied, n=5, coul2=ongle)
    elif pat['pied'] == 'main':
        L = pat.get('doigt', r * 2.5)
        d = unit(V[-1][:3] - V[-2][:3])
        for k in pat.get('doigts', (-1, 1)):
            a = fin[:3]
            pointe(F, a, a + d * L + Y * k * L * 0.35, r * 0.7, c_pied, w_pied, n=5, coul2=ongle, courbe=(0, 0, -L * 0.25))


def chair(spec):
    C = Corps(spec); F = Forme()
    pal = spec['coul']
    N, n = spec.get('anneaux', 42), spec.get('cotes', 16)       # assez d'anneaux et de côtés pour un dos et un ventre bien ronds
    us = np.linspace(0, C.K - 1, N)
    an = []
    ssouf = spec.get('souffle')
    for u in us:
        w = C.poids(u)
        if ssouf and ssouf[0] < u < ssouf[1]:
            k = 0.5 * math.sin(math.pi * (u - ssouf[0]) / (ssouf[1] - ssouf[0])) ** 2
            w = {a: b * (1 - k) for a, b in w.items()}; w['souffle'] = k
        r = []
        for k in range(n):
            ang = 360 * k / n
            cy = math.sin(math.radians(ang))
            r.append(F.som(C.surface(u, ang), couleur_peau(spec, u, cy), w))
        an.append(r)
    for i in range(N - 1):
        for k in range(n):
            F.face([an[i][k], an[i][(k + 1) % n], an[i + 1][(k + 1) % n], an[i + 1][k]])
    F.face(list(reversed(an[0]))); F.face(an[-1])
    # les yeux, les narines, la bouche
    noir, blanc = lin('#16110f'), lin('#ffffff')
    uo, ao, ro = spec['oeil']
    wt = C.poids(uo)
    d0 = len(F.v)
    p = C.surface(uo, ao, 0.97)
    boule(F, p, ro * 1.25, mel(pal['dos'], noir, 0.35), wt, n=8, m=4)
    boule(F, p + Y * ro * 0.45, ro, noir, wt, n=8, m=5)
    boule(F, p + np.array([ro * 0.35, ro * 1.1, ro * 0.4]), ro * 0.3, blanc, wt, n=5, m=3)
    if 'narine' in spec:
        un, a_n, rn = spec['narine']
        boule(F, C.surface(un, a_n, 0.98), rn, mel(pal['dos'], noir, 0.7), C.poids(un), n=5, m=3)
    if 'bouche' in spec:
        u0, u1, a0, a1, rb = spec['bouche']
        pts = [C.surface(u0 + (u1 - u0) * i / 7, a0 + (a1 - a0) * (i / 7) ** 1.6, 1.0) for i in range(8)]
        tube(F, pts, [rb * (0.5 + 0.5 * math.sin(math.pi * (0.15 + 0.85 * i / 7))) for i in range(8)], n=4,
             coul=lambda i, cy, p: mel(pal['ventre'], noir, 0.72), poids=lambda i, p: C.poids(u0 + (u1 - u0) * i / 7))
    F.miroir(d0)
    for pat in spec['pattes']:
        d0 = len(F.v)
        (pat.get('chair_fait') or (lambda F, C, pat: patte_chair(F, spec, pat, 1)))(F, C, pat)
        F.miroir(d0, lambda nom: nom.replace('.G', '.D'))
    if 'extras' in spec: spec['extras'](F, C, True)
    return F, C


def os_armature(spec, C):
    """[(nom, tête, queue, parent)] : la colonne, les pattes des deux côtés, le souffle, les os en plus."""
    L = []
    for n, a, b, par in spec['os']:
        L.append((n, C.centre(a), C.centre(b), par))
    if spec.get('souffle'):
        m = C.centre((spec['souffle'][0] + spec['souffle'][1]) / 2)
        L.append(('souffle', m, m + np.array([0.3, 0, 0]), spec['souffle'][2]))
    for pat in spec['pattes']:
        P = np.array([p[:3] for p in pat['pts']], float)
        for cote, sy in (('G', 1), ('D', -1)):
            par = pat['parent']
            for b, a, c in pat['os']:
                nom = f"{b}_{pat['nom']}.{cote}"
                L.append((nom, P[a] * (1, sy, 1), P[c] * (1, sy, 1), par)); par = nom
    for n, a, b, par in spec.get('os_plus', []):
        L.append((n, np.array(a, float), np.array(b, float), par))
    return L


def armature(nom, os):
    arm = bpy.data.armatures.new(nom)
    ob = bpy.data.objects.new(nom, arm)
    bpy.context.scene.collection.objects.link(ob)
    bpy.context.view_layer.objects.active = ob
    bpy.ops.object.mode_set(mode='EDIT')
    for n, a, b, par in os:
        eb = arm.edit_bones.new(n)
        eb.head = tuple(a); eb.tail = tuple(b)
        if par: eb.parent = arm.edit_bones[par]
        eb.use_connect = False
    bpy.ops.object.mode_set(mode='OBJECT')
    return ob


def rot_monde(rx=0.0, ry=0.0, rz=0.0):
    return Matrix.Rotation(rz, 3, 'Z') @ Matrix.Rotation(ry, 3, 'Y') @ Matrix.Rotation(rx, 3, 'X')


def animer(arm, nom, T, pose):
    """pose(phase) -> {os: dict(r=(rx, ry, rz) en repère monde, d=(dx, dy, dz), e=échelle)} ; une image par pas."""
    bpy.context.view_layer.objects.active = arm
    bpy.ops.object.mode_set(mode='POSE')
    for pb in arm.pose.bones:
        pb.rotation_mode = 'QUATERNION'
    touches = set()
    for f in range(T + 1):
        P = pose(TAU * f / T)
        touches |= set(P)
    for f in range(T + 1):
        P = pose(TAU * (f % T) / T)
        for n in touches:
            pb = arm.pose.bones[n]; d = P.get(n, {})
            B = pb.bone.matrix_local.to_3x3()
            R = rot_monde(*d.get('r', (0, 0, 0)))
            pb.rotation_quaternion = (B.inverted() @ R @ B).to_quaternion()
            pb.keyframe_insert('rotation_quaternion', frame=f)
            if any('d' in pose(TAU * g / T).get(n, {}) for g in (0, 1)):
                pb.location = B.inverted() @ Vector(d.get('d', (0, 0, 0)))
                pb.keyframe_insert('location', frame=f)
            if any('e' in pose(TAU * g / T).get(n, {}) for g in (0, 1)):
                e = d.get('e', 1.0); pb.scale = (e, e, e)
                pb.keyframe_insert('scale', frame=f)
    bpy.ops.object.mode_set(mode='OBJECT')
    ad = arm.animation_data
    act = ad.action; act.name = nom
    tr = ad.nla_tracks.new(); tr.name = nom
    tr.strips.new(nom, 0, act)
    ad.action = None
    for pb in arm.pose.bones:
        pb.rotation_quaternion = (1, 0, 0, 0); pb.location = (0, 0, 0); pb.scale = (1, 1, 1)


def pose_marche(spec):
    """Une marche en boucle. Quadrupède : les quatre pattes se suivent ; bipède : une patte puis l'autre."""
    quad = spec['allure'] == 'quadrupede'
    A = spec.get('pas', 0.34)
    queue = [n for n, a, b, p in spec['os'] if n.startswith('queue')]
    cou = [n for n, a, b, p in spec['os'] if n.startswith('cou')]
    def pose(ph):
        P = {}
        for pat in spec['pattes']:
            av = pat['nom'] == 'av'
            if av and not quad:
                for c, sg in (('G', 1), ('D', -1)):
                    P[f"haut_av.{c}"] = dict(r=(0, 0.08 * math.sin(ph * 2 + sg), 0))
                continue
            for c, dec in (('G', 0.0), ('D', math.pi)):
                p = ph + dec + (math.pi / 2 if av else 0)
                s, co = math.sin(p), math.cos(p)
                lever = max(0.0, co) ** 1.5
                h = -A * s
                b = (-1 if av else 1) * (0.75 if quad else 0.95) * A * 2 * lever
                P[f"haut_{pat['nom']}.{c}"] = dict(r=(0, h - (0.25 * b if not av else 0.3 * b), 0))
                P[f"bas_{pat['nom']}.{c}"] = dict(r=(0, b, 0))
                if any(o[0] == 'pied' for o in pat['os']):
                    P[f"pied_{pat['nom']}.{c}"] = dict(r=(0, -(h + 0.6 * b) * 0.7 - (0.5 * lever if not quad else 0), 0))
        k = spec.get('rebond', 0.02)
        P['bassin'] = dict(d=(0, 0, -k * math.cos(2 * ph) * (1 if not quad else 0.6)), r=(0.02 * math.sin(ph), 0, 0.02 * math.sin(ph)))
        for i, n in enumerate(queue):
            P[n] = dict(r=(0, 0.02 * math.sin(2 * ph - i * 0.7), spec.get('queue_bal', 0.07) * math.sin(ph - 0.6 - i * 0.6)))
        for i, n in enumerate(cou):
            P[n] = dict(r=(0, 0.025 * math.sin(2 * ph - i * 0.5), -0.03 * math.sin(ph - i * 0.4)))
        P['tete'] = dict(r=(0, 0.04 * math.sin(2 * ph - 1.2), -0.03 * math.sin(ph - 1.0)))
        return P
    return pose


def pose_repos(spec):
    """Respirer, regarder autour de soi, balancer doucement la queue."""
    queue = [n for n, a, b, p in spec['os'] if n.startswith('queue')]
    cou = [n for n, a, b, p in spec['os'] if n.startswith('cou')]
    def pose(ph):
        P = {}
        if spec.get('souffle'): P['souffle'] = dict(e=1 + 0.07 * (0.5 - 0.5 * math.cos(2 * ph)))
        for i, n in enumerate(queue):
            P[n] = dict(r=(0, 0, 0.06 * math.sin(ph - i * 0.7)))
        for i, n in enumerate(cou):
            P[n] = dict(r=(0, -0.02 * math.sin(2 * ph), 0.05 * math.sin(ph + 0.4) / max(1, len(cou) / 2)))
        P['tete'] = dict(r=(0.03 * math.sin(ph), 0.03 * math.sin(2 * ph - 0.5), 0.1 * math.sin(ph + 0.9)))
        return P
    return pose


# ------------------------------------------------------------------ le squelette

OS = lin('#efe4c8'); OS2 = lin('#cdbd97'); CREUX = lin('#3b2f26')


def os_long(F, a, b, r, n=6, tetes=(1.5, 1.5), cote=Y):
    a = np.array(a, float); b = np.array(b, float)
    ts = [0, 0.1, 0.28, 0.72, 0.9, 1.0]
    ks = [tetes[0] * 0.9, tetes[0], 0.8, 0.8, tetes[1], tetes[1] * 0.9]
    tube(F, [a + (b - a) * t for t in ts], [r * k for k in ks], n=n, cote=cote, coul=lambda i, cy, p: mel(OS, OS2, 0.5 - 0.5 * cy))


def colonne_os(F, C, u0, u1, nv, epine=1.0, chevron=0.0, ech=1.0):
    """nv vertèbres entre u0 et u1 : un corps de vertèbre, une épine vers le haut, parfois un chevron vers le bas."""
    for k in range(nv):
        u = u0 + (k + 0.5) / nv * (u1 - u0)
        du = 0.36 / nv * (u1 - u0)
        a, b, c = C.vertebre(u - du), C.vertebre(u + du), C.vertebre(u)
        v = C.val(u); t, up = C.repere(u)
        rc = max(0.012, ech * 0.16 * min(v[2], (v[3] + v[4]) / 2))
        tube(F, [a, a + (b - a) * 0.2, b - (b - a) * 0.2, b], [rc, rc * 0.8, rc * 0.8, rc], n=6, coul=lambda i, cy, p: mel(OS, OS2, 0.5 - 0.5 * cy))
        long = np.linalg.norm(b - a)
        if epine > 0:
            he = max(rc * 1.2, (v[3] * (1 - C.haut_colonne(u)) - rc) * 0.9 * epine)
            s0 = c + up * rc * 0.7; s1 = c + up * (rc * 0.7 + he) - t * long * 0.25
            tube(F, [s0, s1], [rc * 0.28, rc * 0.2], [long * 0.42, long * 0.3], cote=Y, n=4, coul=lambda i, cy, p: OS if i else OS2, lisse=False)
        if chevron > 0:
            hc = max(rc, (v[4] * 0.6) * chevron)
            s0 = c - up * rc * 0.7; s1 = c - up * (rc * 0.7 + hc) - t * long * 0.5
            tube(F, [s0, s1], [rc * 0.22, rc * 0.1], [long * 0.25, long * 0.12], cote=Y, n=4, coul=lambda i, cy, p: OS2, lisse=False)


def cotes_os(F, C, u0, u1, nv, a_fin=(-72, -25), k=0.86, recul=0.25):
    """Une paire de côtes par vertèbre du dos : elles suivent la peau, un peu en dedans."""
    for j in range(nv):
        u = u0 + (j + 0.5) / nv * (u1 - u0)
        fin = a_fin[0] + (a_fin[1] - a_fin[0]) * (1 - j / max(1, nv - 1)) ** 1.5
        v = C.val(u)
        r = max(0.012, 0.03 * (v[3] + v[4]))
        pts = [C.vertebre(u)]
        deb = math.degrees(math.asin(min(0.95, C.haut_colonne(u) + 0.15)))
        for i in range(1, 7):
            ang = deb + 12 + (fin - deb - 12) * (i / 6)
            pts.append(C.surface(u - recul * (i / 6) * (u1 - u0) / nv, ang, k))
        d0 = len(F.v)
        tube(F, pts, [r * (1 - 0.5 * i / 6) for i in range(7)], [r * 0.6 * (1 - 0.5 * i / 6) for i in range(7)], cote=(1, 0, 0), n=4,
             coul=lambda i, cy, p: mel(OS, OS2, i / 8))
        F.miroir(d0)


def patte_os(F, spec, pat):
    """Les os d'une patte gauche, d'après les articulations de l'armature."""
    P = np.array([p[:5] for p in pat['pts']], float)
    arts = [pat['os'][0][1]] + [o[2] for o in pat['os']]
    J = [P[i][:3].copy() for i in arts]
    r = pat.get('r_os', min(P[arts[1]][3], P[arts[1]][4]) * 0.33)
    os_long(F, J[0], J[1], r, tetes=(1.7, 1.5))
    d = unit(J[2] - J[1]); av = unit(np.cross(Y, d))
    os_long(F, J[1] + av * r * 0.45, J[2] + av * r * 0.3, r * 0.72)
    os_long(F, J[1] - av * r * 0.75, J[2] - av * r * 0.6, r * 0.42)
    fin = J[-1]
    if pat['pied'] == 'griffes':
        os_long(F, J[2], J[3], r * 0.75, tetes=(1.2, 1.5))
        L = pat.get('doigt', P[-1][3] * 4)
        for k in (-1, 0, 1):
            a = np.array([fin[0], fin[1], max(fin[2], r * 0.6)])
            b = a + np.array([L * (1 - 0.18 * abs(k)) * math.cos(k * 0.45), L * math.sin(k * 0.45), 0]); b[2] = r * 0.4
            m = a + (b - a) * 0.6; m[2] = r * 0.5
            os_long(F, a, m, r * 0.35, n=5)
            pointe(F, m, b, r * 0.4, OS, n=5, coul2=OS2, courbe=(0, 0, r * 0.3))
    elif pat['pied'] == 'rond':
        if len(J) > 3: os_long(F, J[2], J[3], r * 0.7, tetes=(1.2, 1.3))
        a = np.array([fin[0], fin[1], max(fin[2], r * 0.9)])
        for k in (-1.5, -0.5, 0.5, 1.5):
            m = a + np.array([r * 1.4, k * r * 0.75, 0]); m[2] = r * 0.7
            b = m + np.array([r * 1.5, k * r * 0.3, 0]); b[2] = r * 0.35
            os_long(F, a + np.array([0, k * r * 0.4, 0]), m, r * 0.33, n=5)
            pointe(F, m, b, r * 0.4, OS, n=5, coul2=OS2)
    elif pat['pied'] == 'main':
        L = pat.get('doigt', P[-1][3] * 2.5)
        d = unit(P[-1][:3] - P[-2][:3])
        for k in pat.get('doigts', (-1, 1)):
            pointe(F, fin, fin + d * L + Y * k * L * 0.35, r * 0.5, OS, n=5, coul2=OS2, courbe=(0, 0, -L * 0.25))
    return J


def bassin_os(F, C, spec):
    u = spec['hanche']; v = C.val(u)
    Hh = v[3] + v[4]; t, up = C.repere(u)
    ar = next(p for p in spec['pattes'] if p['nom'] == 'ar')
    art = np.array(ar['pts'][0][:3], float)
    d0 = len(F.v)
    c = C.vertebre(u) + Y * v[2] * 0.42 - up * Hh * 0.06
    boule(F, c, (Hh * 0.42, v[2] * 0.1, Hh * 0.16), mel(OS, OS2, 0.3), n=8, m=4)
    j = np.array([art[0], v[2] * 0.6, c[2] - Hh * 0.12])
    os_long(F, j, j + np.array([Hh * 0.26, -v[2] * 0.25, -Hh * 0.42]), Hh * 0.035, tetes=(1.3, 1.8))
    os_long(F, j, j + np.array([-Hh * 0.34, -v[2] * 0.25, -Hh * 0.3]), Hh * 0.03, tetes=(1.3, 1.4))
    F.miroir(d0)


def omoplate_os(F, C, pat, long, r):
    a = np.array(pat['pts'][0][:3], float)
    b = a + np.array([-long * 0.75, -a[1] * 0.25, long * 0.66])
    tube(F, [a, a + (b - a) * 0.3, a + (b - a) * 0.7, b], [r * 0.5, r * 0.45, r * 0.4, r * 0.3], [r * 1.5, r * 1.2, r * 1.7, r * 1.5], cote=Y, n=6,
         coul=lambda i, cy, p: mel(OS, OS2, 0.4))


def crane_os(F, C, spec):
    """Le crâne : une boîte crânienne, une mâchoire, des orbites sombres, et les dents qui disent le régime."""
    cr = spec['crane']
    u0, u1 = cr['u']
    N = cr.get('anneaux', 9); n = 10
    us = np.linspace(u0, u1, N)
    kb = cr.get('haut_machoire', 0.3)     # où passe la limite entre les deux mâchoires (fraction du bas)
    # la boîte du haut : du dessus du crâne jusqu'à la rangée de dents
    an = []
    for u in us:
        r = []
        for k in range(n):
            ang = -8 + 196 * k / (n - 1)      # du flanc gauche, par-dessus, au flanc droit
            p = C.surface(u, ang, 0.9)
            r.append(F.som(p, mel(OS, OS2, 0.25 + 0.3 * (k in (0, n - 1))), None))
        an.append(r)
    for i in range(N - 1):
        for k in range(n - 1):
            F.face([an[i][k], an[i][k + 1], an[i + 1][k + 1], an[i + 1][k]])
        F.face([an[i][n - 1], an[i][0], an[i + 1][0], an[i + 1][n - 1]])   # le palais
    F.face(list(reversed(an[0]))); F.face(an[-1])
    # la mâchoire du bas
    um0, um1 = cr.get('machoire', (u0 + 0.1, u1 - 0.12))
    pts, W, H = [], [], []
    for i in range(7):
        u = um0 + (um1 - um0) * i / 6
        v = C.val(u)
        pts.append(C.point(u, 0, -(kb + (1 - kb) * 0.5) - cr.get('ouvert', 0.12) * (i / 6)))
        W.append(v[2] * 0.82 * (1 - 0.25 * (i / 6) ** 2)); H.append(v[4] * (1 - kb) * 0.4 * (1 - 0.35 * i / 6))
    tube(F, pts, W, H, n=8, coul=lambda i, cy, p: mel(OS, OS2, 0.35 - 0.2 * cy))
    d0 = len(F.v)
    for u, ang, r in cr.get('trous', []):
        p = C.surface(u, ang, 0.9)
        rr = np.broadcast_to(np.array(r, float), (2,)) if not np.isscalar(r) else (r, r)
        t, _ = C.repere(u); nrm = p - C.centre(u); nrm = unit(nrm - t * np.dot(nrm, t))
        # un disque sombre couché sur l'os, presque à fleur : une orbite, pas une verrue
        boule(F, p, (rr[0], min(rr) * 0.16, rr[1]), CREUX, n=8, m=3, rot=np.column_stack([t, nrm, np.cross(t, nrm)]))
    d = cr.get('dents')
    if d:
        ud0, ud1 = d['u']
        for i in range(d['n']):
            f = (i + 0.5) / d['n']; u = ud0 + (ud1 - ud0) * f
            L = d['long'] * (0.65 + 0.35 * math.sin(math.pi * (0.1 + 0.8 * f)))
            a = C.surface(u, -6, 0.86)
            av = np.array([d.get('avance', 0.0) * L, 0, 0])
            pointe(F, a, a + np.array([0, 0, -L]) + av, d['r'], OS, n=5, coul2=lin('#fff8e6'), lisse=d.get('lisse', True))
            if d.get('bas', True) and i % 2 == 0:
                b = C.point(u, 0.72, -(kb + 0.1))
                pointe(F, b, b + np.array([0, 0, L * 0.6]) + av * 0.6, d['r'] * 0.8, OS, n=5, coul2=lin('#fff8e6'), lisse=d.get('lisse', True))
    F.miroir(d0)
    if 'plus' in cr: cr['plus'](F, C)


def squelette(spec, C, mat):
    """Renvoie les objets Blender des pièces : os_crane, os_cou, os_dos, os_bassin, os_queue, os_av_G…"""
    R = spec['regions']; nv = spec['vertebres']
    pieces = {}
    F = Forme(); crane_os(F, C, spec); pieces['crane'] = F
    F = Forme(); colonne_os(F, C, *R['cou'], nv['cou'], epine=spec.get('epine_cou', 0.5)); pieces['cou'] = F
    F = Forme(); colonne_os(F, C, *R['dos'], nv['dos'], epine=spec.get('epine_dos', 1.0))
    cotes_os(F, C, *R['dos'], nv['dos'], **spec.get('cotes_os', {})); pieces['dos'] = F
    F = Forme(); colonne_os(F, C, *R['bassin'], nv['bassin'], epine=spec.get('epine_dos', 1.0)); bassin_os(F, C, spec); pieces['bassin'] = F
    F = Forme(); colonne_os(F, C, *R['queue'], nv['queue'], epine=spec.get('epine_queue', 0.8), chevron=spec.get('chevron', 0.8)); pieces['queue'] = F
    for pat in spec['pattes']:
        F = Forme()
        if pat.get('os_fait'): pat['os_fait'](F, C, pat)
        else:
            patte_os(F, spec, pat)
            if pat['nom'] == 'av' and spec.get('omoplate'): omoplate_os(F, C, pat, *spec['omoplate'])
        n0, f0 = len(F.v), len(F.f)
        M = Forme(); M.v, M.c, M.p, M.f, M.l = list(F.v), list(F.c), list(F.p), list(F.f), list(F.l)
        M.miroir(0)
        D = Forme(); D.v, D.c, D.p = M.v[n0:], M.c[n0:], M.p[n0:]
        D.f = [tuple(i - n0 for i in f) for f in M.f[f0:]]; D.l = M.l[f0:]
        pieces[pat['nom'] + '_G'] = F; pieces[pat['nom'] + '_D'] = D
    if 'pieces_plus' in spec:
        for nom, fait in spec['pieces_plus'].items():
            F = pieces.get(nom) or Forme(); fait(F, C); pieces[nom] = F
    obs = []
    for nom, F in pieces.items():
        if len(F.v): obs.append(F.objet('os_' + nom, mat, centre=True))
    return obs, {k: f.tris() for k, f in pieces.items()}


# ------------------------------------------------------------------ assemblage et export

def materiau(nom, rug=0.8):
    m = bpy.data.materials.new(nom)
    m.use_nodes = True
    b = m.node_tree.nodes.get('Principled BSDF')
    b.inputs['Roughness'].default_value = rug
    return m


def fabrique(spec, sortie, avec_squelette=True):
    bpy.ops.wm.read_factory_settings(use_empty=True)
    F, C = chair(spec)
    peau = materiau('peau'); osm = materiau('os', 0.6)
    ob = F.objet('chair', peau)
    arm = armature('animal', os_armature(spec, C))
    ob.parent = arm
    mod = ob.modifiers.new('Armature', 'ARMATURE'); mod.object = arm
    T = spec.get('duree', 32)
    animer(arm, 'marche', T, spec.get('pose_marche', pose_marche)(spec))
    animer(arm, 'repos', spec.get('duree_repos', 96), spec.get('pose_repos', pose_repos)(spec))
    stats = {'chair': F.tris()}
    if avec_squelette:
        obs, st = squelette(spec, C, osm); stats.update(st)
    bpy.ops.export_scene.gltf(filepath=sortie, export_format='GLB', export_animation_mode='NLA_TRACKS', export_yup=True,
                              export_apply=False, export_vertex_color='ACTIVE', export_all_vertex_colors=False,
                              export_skins=True, export_force_sampling=True, export_optimize_animation_size=True,
                              export_optimize_animation_keep_anim_armature=False, export_cameras=False, export_lights=False,
                              export_texcoords=False)
    return stats
