# Le voyage dans le corps — bibliothèque de modelage (Blender en Python, sans interface).
# Les formes sont calculées avec numpy (tubes le long d'une courbe, ellipsoïdes déformés), puis Blender les soude
# (remaillage en voxels), les lisse, les allège, calcule les normales et écrit le GLB. Pas de texture : tout est en
# couleurs par sommet. Repère Blender : z vers le haut, le personnage regarde vers -y, sa gauche est en +x.
import math
import numpy as np
import bpy
import bmesh


def hexa(h):
    """'#rrggbb' (sRGB) -> triplet linéaire (ce qu'attend glTF)."""
    h = h.lstrip('#')
    return tuple(((int(h[i:i + 2], 16) / 255.0) ** 2.2) for i in (0, 2, 4))


def melange(a, b, t):
    t = np.clip(t, 0, 1)
    a = np.asarray(a, float); b = np.asarray(b, float)
    if np.ndim(t):
        a = a if a.ndim == 2 else a[None, :]
        b = b if b.ndim == 2 else b[None, :]
        return a * (1 - t[:, None]) + b * t[:, None]
    return a * (1 - t) + b * t


def lissage(t):
    t = np.clip(t, 0, 1)
    return t * t * (3 - 2 * t)


def catmull(pts, dens):
    """Courbe de Catmull-Rom passant par pts ; dens points par tronçon. Renvoie (points, paramètre 0..n-1)."""
    P = np.asarray(pts, float)
    n = len(P)
    Q = np.vstack([2 * P[0] - P[1], P, 2 * P[-1] - P[-2]])
    out, par = [], []
    for i in range(n - 1):
        p0, p1, p2, p3 = Q[i], Q[i + 1], Q[i + 2], Q[i + 3]
        for j in range(dens):
            t = j / dens
            out.append(.5 * ((2 * p1) + (-p0 + p2) * t + (2 * p0 - 5 * p1 + 4 * p2 - p3) * t * t + (-p0 + 3 * p1 - 3 * p2 + p3) * t ** 3))
            par.append(i + t)
    out.append(P[-1]); par.append(n - 1.0)
    return np.array(out), np.array(par)


def tube(pts, rayons, seg=10, dens=5, aplat=1.0, bosses=None):
    """Tube le long de pts. rayons : un nombre ou un par point. aplat : écrase la section. bosses(u)->facteur."""
    P, par = catmull(pts, dens)
    n = len(P)
    if np.ndim(rayons) == 0:
        R = np.full(n, float(rayons))
    else:
        R = np.interp(par, np.arange(len(rayons)), np.asarray(rayons, float))
    if bosses is not None:
        R = R * np.array([bosses(u) for u in par / par[-1]])
    T = np.gradient(P, axis=0)
    T /= np.linalg.norm(T, axis=1)[:, None] + 1e-12
    ref = np.array([0, 0, 1.0]) if abs(T[0][2]) < .9 else np.array([1.0, 0, 0])
    N = np.cross(T[0], ref); N /= np.linalg.norm(N)
    V, F = [], []
    for i in range(n):
        if i:
            N = N - T[i] * np.dot(N, T[i]); N /= np.linalg.norm(N) + 1e-12
        B = np.cross(T[i], N)
        for k in range(seg):
            a = 2 * math.pi * k / seg
            V.append(P[i] + R[i] * (math.cos(a) * N + aplat * math.sin(a) * B))
    for i in range(n - 1):
        for k in range(seg):
            a, b = i * seg + k, i * seg + (k + 1) % seg
            F.append((a, b, b + seg, a + seg))
    c0, c1 = len(V), len(V) + 1
    V.append(P[0] - T[0] * R[0] * .6); V.append(P[-1] + T[-1] * R[-1] * .6)
    for k in range(seg):
        F.append((c0, (k + 1) % seg, k))
        F.append((c1, (n - 1) * seg + k, (n - 1) * seg + (k + 1) % seg))
    return np.array(V), F


_ICO = {}


def ico(sub):
    """Icosphère unité (sommets, faces)."""
    if sub not in _ICO:
        bm = bmesh.new()
        bmesh.ops.create_icosphere(bm, subdivisions=sub, radius=1.0)
        bm.verts.ensure_lookup_table()
        V = np.array([v.co[:] for v in bm.verts])
        F = [tuple(v.index for v in f.verts) for f in bm.faces]
        bm.free()
        _ICO[sub] = (V, F)
    V, F = _ICO[sub]
    return V.copy(), list(F)


def ellipsoide(c, r, sub=3, rot=None):
    V, F = ico(sub)
    V = V * np.asarray(r, float)
    if rot is not None:
        V = V @ rotation(*rot).T
    return V + np.asarray(c, float), F


def rotation(rx=0, ry=0, rz=0):
    cx, sx, cy, sy, cz, sz = math.cos(rx), math.sin(rx), math.cos(ry), math.sin(ry), math.cos(rz), math.sin(rz)
    X = np.array([[1, 0, 0], [0, cx, -sx], [0, sx, cx]])
    Y = np.array([[cy, 0, sy], [0, 1, 0], [-sy, 0, cy]])
    Z = np.array([[cz, -sz, 0], [sz, cz, 0], [0, 0, 1]])
    return Z @ Y @ X


def capsule(a, b, ra, rb=None, seg=12):
    rb = ra if rb is None else rb
    a = np.asarray(a, float); b = np.asarray(b, float)
    V1, F1 = tube([a, (a + b) / 2, b], [ra, (ra + rb) / 2, rb], seg=seg, dens=2)
    m = Maille(); m.ajoute(V1, F1)
    m.ajoute(*ellipsoide(a, (ra,) * 3, 2)); m.ajoute(*ellipsoide(b, (rb,) * 3, 2))
    return np.array(m.v), m.f


def tour(profil, seg=24):
    """Solide de révolution autour de z : profil = [(rayon, z), ...] de bas en haut."""
    V, F = [], []
    n = len(profil)
    for (r, z) in profil:
        for k in range(seg):
            a = 2 * math.pi * k / seg
            V.append((r * math.cos(a), r * math.sin(a), z))
    for i in range(n - 1):
        for k in range(seg):
            a, b = i * seg + k, i * seg + (k + 1) % seg
            F.append((a, b, b + seg, a + seg))
    V.append((0, 0, profil[0][1])); V.append((0, 0, profil[-1][1]))
    c0, c1 = len(V) - 2, len(V) - 1
    for k in range(seg):
        F.append((c0, (k + 1) % seg, k)); F.append((c1, (n - 1) * seg + k, (n - 1) * seg + (k + 1) % seg))
    return np.array(V, float), F


class Maille:
    def __init__(s):
        s.v, s.f, s.c = [], [], []

    def ajoute(s, V, F, couleur=(1, 1, 1)):
        d = len(s.v)
        V = np.asarray(V, float)
        s.v.extend(V.tolist())
        s.f.extend([tuple(i + d for i in f) for f in F])
        C = np.asarray(couleur, float)
        if C.ndim == 1:
            C = np.tile(C, (len(V), 1))
        s.c.extend(C.tolist())
        return s

    def miroir(s):
        """Ajoute le symétrique (x -> -x)."""
        V = np.array(s.v); V[:, 0] *= -1
        s.ajoute(V, [tuple(reversed(f)) for f in s.f[:]], np.array(s.c))
        return s

    def objet(s, nom, origine=(0, 0, 0), lisse=True):
        me = bpy.data.meshes.new(nom)
        V = np.array(s.v) - np.asarray(origine, float)
        me.from_pydata(V.tolist(), [], s.f)
        me.update()
        col = me.color_attributes.new('Col', 'FLOAT_COLOR', 'POINT')
        for i, c in enumerate(s.c):
            col.data[i].color = (c[0], c[1], c[2], 1.0)
        me.color_attributes.active_color = col
        if lisse:
            me.polygons.foreach_set('use_smooth', [True] * len(me.polygons))
        bm = bmesh.new(); bm.from_mesh(me)
        bmesh.ops.recalc_face_normals(bm, faces=bm.faces)
        bm.to_mesh(me); bm.free()
        me.materials.append(matiere())
        ob = bpy.data.objects.new(nom, me)
        ob.location = tuple(origine)
        bpy.context.scene.collection.objects.link(ob)
        return ob


def matiere():
    m = bpy.data.materials.get('couleurs')
    if not m:
        m = bpy.data.materials.new('couleurs')
    return m


def soude(m, voxel, lisse=3, tris=None, couleur=None, force=.5):
    """Soude les formes de m en une seule peau (voxels), lisse, allège. couleur(P, N) -> couleurs par sommet."""
    ob = m.objet('_tmp')
    r = ob.modifiers.new('r', 'REMESH'); r.mode = 'VOXEL'; r.voxel_size = voxel; r.adaptivity = 0
    if lisse:
        l = ob.modifiers.new('l', 'SMOOTH'); l.factor = force; l.iterations = lisse
    dg = bpy.context.evaluated_depsgraph_get()
    me = bpy.data.meshes.new_from_object(ob.evaluated_get(dg))
    bpy.data.objects.remove(ob)
    if tris:
        me.calc_loop_triangles()
        n = len(me.loop_triangles)
        if n > tris:
            ob = bpy.data.objects.new('_tmp2', me); bpy.context.scene.collection.objects.link(ob)
            d = ob.modifiers.new('d', 'DECIMATE'); d.ratio = tris / n
            dg = bpy.context.evaluated_depsgraph_get()
            me2 = bpy.data.meshes.new_from_object(ob.evaluated_get(dg))
            bpy.data.objects.remove(ob); me = me2
    me.polygons.foreach_set('use_smooth', [True] * len(me.polygons))
    me.update()
    V = np.array([v.co[:] for v in me.vertices]); N = np.array([v.normal[:] for v in me.vertices])
    F = [tuple(p.vertices) for p in me.polygons]
    out = Maille()
    out.ajoute(V, F, couleur(V, N) if couleur else (1, 1, 1))
    return out


def bruit(P, f, graine=0.0):
    """Petit bruit lisse fait de sinus décalés, entre -1 et 1."""
    x, y, z = P[:, 0] * f + graine, P[:, 1] * f + graine * 1.7, P[:, 2] * f - graine * .6
    return (np.sin(x * 1.0 + 1.3 * np.sin(y * 1.7 + z)) + np.sin(y * 1.3 + 1.1 * np.sin(z * 1.9 + x)) + np.sin(z * 1.1 + 1.2 * np.sin(x * 1.5 + y))) / 3


def vide_scene():
    bpy.ops.wm.read_factory_settings(use_empty=True)


def allege(chemin):
    """Réécrit le .glb en plus léger, sans rien changer à ce qu'on voit : les couleurs des sommets sur 4 octets au lieu
    de 12, les normales sur 4 au lieu de 12 (extension KHR_mesh_quantization, que three.js sait lire)."""
    import json
    import struct
    import numpy as np
    brut = open(chemin, 'rb').read()
    lj = struct.unpack_from('<I', brut, 12)[0]
    j = json.loads(brut[20:20 + lj])
    bin_ = brut[20 + lj + 8:]
    acc, vues = j['accessors'], j['bufferViews']
    NB = {'SCALAR': 1, 'VEC2': 2, 'VEC3': 3, 'VEC4': 4}
    TYPES = {5126: np.float32, 5123: np.uint16, 5125: np.uint32, 5121: np.uint8}

    def lire(i):
        a = acc[i]
        v = vues[a['bufferView']]
        d = v.get('byteOffset', 0) + a.get('byteOffset', 0)
        n = NB[a['type']]
        return np.frombuffer(bin_, dtype=TYPES[a['componentType']], count=a['count'] * n, offset=d).reshape(a['count'], n)

    morceaux, nvues, fait = [], [], {}
    taille = 0

    def ecrire(data, cible=None, pas=None):
        nonlocal taille
        while taille % 4:
            morceaux.append(b'\0')
            taille += 1
        v = {'buffer': 0, 'byteOffset': taille, 'byteLength': len(data)}
        if cible:
            v['target'] = cible
        if pas:
            v['byteStride'] = pas
        morceaux.append(data)
        taille += len(data)
        nvues.append(v)
        return len(nvues) - 1

    roles = {}
    for m in j['meshes']:
        for pr in m['primitives']:
            for nom, i in pr['attributes'].items():
                roles[i] = nom
            roles[pr['indices']] = 'INDICES'
    for i, a in enumerate(acc):
        r, d = roles.get(i), lire(i)
        if r == 'COLOR_0':
            if a['componentType'] != 5126:                 # déjà en entiers normalisés : on revient entre 0 et 1
                d = d / np.iinfo(TYPES[a['componentType']]).max
            q = np.ones((a['count'], 4), np.uint8) * 255
            q[:, :d.shape[1]] = np.clip(np.round(d * 255), 0, 255).astype(np.uint8)
            a.update(bufferView=ecrire(q.tobytes(), 34962), componentType=5121, type='VEC4', normalized=True)
        elif r == 'NORMAL':
            q = np.zeros((a['count'], 4), np.int8)
            q[:, :3] = np.clip(np.round(d * 127), -127, 127).astype(np.int8)
            a.update(bufferView=ecrire(q.tobytes(), 34962, 4), componentType=5120, normalized=True)
        elif r == 'INDICES':
            if a['componentType'] == 5125 and d.max() < 65535:
                d = d.astype(np.uint16)
                a['componentType'] = 5123
            a['bufferView'] = ecrire(np.ascontiguousarray(d).tobytes(), 34963)
        else:
            a['bufferView'] = ecrire(np.ascontiguousarray(d).tobytes(), 34962)
        a.pop('byteOffset', None)
    j['bufferViews'] = nvues
    j['buffers'] = [{'byteLength': taille}]
    j['extensionsUsed'] = sorted(set(j.get('extensionsUsed', []) + ['KHR_mesh_quantization']))
    j['extensionsRequired'] = sorted(set(j.get('extensionsRequired', []) + ['KHR_mesh_quantization']))
    tj = json.dumps(j, separators=(',', ':')).encode()
    tj += b' ' * (-len(tj) % 4)
    tb = b''.join(morceaux)
    tb += b'\0' * (-len(tb) % 4)
    with open(chemin, 'wb') as f:
        f.write(struct.pack('<4sII', b'glTF', 2, 12 + 8 + len(tj) + 8 + len(tb)))
        f.write(struct.pack('<I4s', len(tj), b'JSON') + tj)
        f.write(struct.pack('<I4s', len(tb), b'BIN\0') + tb)


def exporte(chemin):
    bpy.ops.object.select_all(action='DESELECT')
    bpy.ops.export_scene.gltf(filepath=chemin, export_format='GLB', export_yup=True, export_apply=True,
                              export_vertex_color='ACTIVE', export_all_vertex_colors=False, export_animations=False,
                              export_cameras=False, export_lights=False, export_texcoords=False)
    allege(chemin)
    st = {}
    for o in bpy.data.objects:
        if o.type == 'MESH':
            o.data.calc_loop_triangles(); st[o.name] = (len(o.data.vertices), len(o.data.loop_triangles))
    return st


def y3(p):
    """Point Blender -> point three.js (y vers le haut)."""
    return [round(float(p[0]), 4), round(float(p[2]), 4), round(float(-p[1]), 4)]
