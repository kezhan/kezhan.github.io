"""Petit atelier de modélisation pour « La ruche en 3D » (Blender en Python : pip install bpy).

Un modèle = un objet vide qui porte son nom, et dessous quelques pièces rigides (corps, ailes, corolle…)
coloriées sommet par sommet, sans texture ni squelette : le jeu les anime lui-même (ailes qui battent,
corolles qui dansent). Tout part dans un seul fichier modeles/ruche.glb.
Repère Blender : l'avant vers +X, le haut vers +Z. (glTF tourne le tout : haut = +Y dans three.js.)
"""
import math
import os

import bpy
import bmesh
from mathutils import Matrix, Vector

SORTIE = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'modeles'))
X, Y, Z = Vector((1, 0, 0)), Vector((0, 1, 0)), Vector((0, 0, 1))
TAU = math.tau


def hexa(h):
    """'#rrggbb' (sRGB) -> couleur linéaire, comme l'attend glTF."""
    h = h.lstrip('#')
    def lin(c):
        c = c / 255.0
        return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4
    return tuple(lin(int(h[i:i + 2], 16)) for i in (0, 2, 4))


def mel(a, b, t):
    t = max(0.0, min(1.0, t))
    return tuple(a[i] + (b[i] - a[i]) * t for i in range(3))


def lisse(a, b, x):
    t = max(0.0, min(1.0, (x - a) / (b - a)))
    return t * t * (3 - 2 * t)


def bruit(x, y=0.0, z=0.0):
    """Un petit bruit doux et toujours le même, entre -1 et 1."""
    return (math.sin(x * 12.9898 + y * 78.233 + z * 37.719) * 0.5 + math.sin(x * 4.1 - y * 6.3 + z * 9.7) * 0.5)


_mats = {}


def matiere(nom):
    if nom in _mats:
        return _mats[nom]
    m = bpy.data.materials.new(nom)
    m.use_nodes = True
    nt = m.node_tree
    bsdf = next(n for n in nt.nodes if n.type == 'BSDF_PRINCIPLED')
    ca = nt.nodes.new('ShaderNodeVertexColor')
    ca.layer_name = 'Col'
    nt.links.new(ca.outputs['Color'], bsdf.inputs['Base Color'])
    bsdf.inputs['Roughness'].default_value = 0.8
    bsdf.inputs['Metallic'].default_value = 0.0
    _mats[nom] = m
    return m


def vide_tout():
    bpy.ops.wm.read_factory_settings(use_empty=True)
    _mats.clear()


def repere(nom, parent=None, pos=(0, 0, 0)):
    """Un objet vide : la racine d'un modèle, ou un point utile (le cœur d'une fleur, l'entrée de la ruche)."""
    o = bpy.data.objects.new(nom, None)
    bpy.context.scene.collection.objects.link(o)
    o.location = pos
    if parent:
        o.parent = parent
    return o


class Piece:
    """Une pièce rigide : on y ajoute des boules, des tubes et des surfaces, puis on en fait un objet."""

    def __init__(self, mat='peau'):
        self.bm = bmesh.new()
        self.col = self.bm.loops.layers.float_color.new('Col')
        self.mats = []
        self.mat = mat

    def _mat(self, nom):
        nom = nom or self.mat
        if nom not in self.mats:
            self.mats.append(nom)
        return self.mats.index(nom)

    def _peint(self, faces, couleur, mat, lisse_=True):
        mi = self._mat(mat)
        for f in faces:
            f.smooth = lisse_
            f.material_index = mi
            for l in f.loops:
                c = couleur(f, l) if callable(couleur) else couleur
                l[self.col] = (c[0], c[1], c[2], 1.0)

    def boule(self, centre, r, couleur, sub=3, rot=None, mat=None, lisse_=True, forme=None):
        """Boule ou œuf. r : rayon ou (rx, ry, rz). couleur : rvb ou f(n) avec n la direction sur la boule
        (avant qu'on l'étire et la tourne). forme(n) -> facteur de rayon, pour cabosser."""
        r = (r, r, r) if not isinstance(r, (tuple, list)) else r
        res = bmesh.ops.create_icosphere(self.bm, subdivisions=sub, radius=1.0)
        sommets = res['verts']
        m = Matrix.Translation(Vector(centre)) @ (rot or Matrix.Identity(4)) @ Matrix.Diagonal((r[0], r[1], r[2], 1))
        dirs = {}
        for v in sommets:
            n = v.co.normalized()
            dirs[v] = n
            k = forme(n) if forme else 1.0
            v.co = m @ (n * k)
        faces = set()
        for v in sommets:
            faces.update(v.link_faces)
        if callable(couleur):
            fn = couleur
            if lisse_:
                couleur = lambda f, l: fn(dirs[l.vert])
            else:
                couleur = lambda f, l: fn(sum((dirs[w] for w in f.verts), Vector()).normalized())
        self._peint(faces, couleur, mat, lisse_)
        return sommets

    def tube(self, pts, rayons, couleur, seg=10, mat=None, base=None, lisse_=True, ferme=(True, True)):
        """Peau tendue sur des anneaux. pts : centres ; rayons : r ou (ru, rv) ; un rayon nul fait une pointe.
        couleur : rvb ou f(t, angle, co)."""
        pts = [Vector(p) for p in pts]
        n = len(pts)
        ray = [(r, r) if not isinstance(r, (tuple, list)) else tuple(r) for r in rayons]
        anneaux, infos = [], {}
        u0 = None
        for i, p in enumerate(pts):
            if base:
                u, v = base
            else:
                tan = (pts[min(i + 1, n - 1)] - pts[max(i - 1, 0)]).normalized()
                if u0 is None:
                    ref = Z if abs(tan.dot(Z)) < 0.9 else X
                    u0 = tan.cross(ref).normalized()
                u = (u0 - tan * u0.dot(tan)).normalized(); u0 = u
                v = tan.cross(u).normalized()
            t = i / (n - 1)
            if ray[i][0] <= 1e-6 and ray[i][1] <= 1e-6:
                s = self.bm.verts.new(p); infos[s] = (t, math.pi / 2)
                anneaux.append([s])
            else:
                an = []
                for k in range(seg):
                    a = TAU * k / seg
                    s = self.bm.verts.new(p + u * (math.cos(a) * ray[i][0]) + v * (math.sin(a) * ray[i][1]))
                    infos[s] = (t, a); an.append(s)
                anneaux.append(an)
        faces = []
        for a, b in zip(anneaux, anneaux[1:]):
            if len(a) == 1 and len(b) == 1:
                continue
            for k in range(seg):
                k2 = (k + 1) % seg
                if len(a) == 1:
                    faces.append(self.bm.faces.new((a[0], b[k2], b[k])))
                elif len(b) == 1:
                    faces.append(self.bm.faces.new((a[k], a[k2], b[0])))
                else:
                    faces.append(self.bm.faces.new((a[k], a[k2], b[k2], b[k])))
        for bout, an in ((0, anneaux[0]), (1, anneaux[-1])):
            if ferme[bout] and len(an) > 1:
                faces.append(self.bm.faces.new(an if bout else list(reversed(an))))
        if callable(couleur):
            fn = couleur
            couleur = lambda f, l: fn(infos[l.vert][0], infos[l.vert][1], l.vert.co)
        self._peint(faces, couleur, mat, lisse_)

    def surface(self, f, nu, nv, couleur, mat=None, lisse_=True):
        """Une nappe : f(u, v) -> point, u et v de 0 à 1. couleur : rvb ou g(u, v)."""
        grille, infos = [], {}
        for i in range(nu + 1):
            ligne = []
            for j in range(nv + 1):
                u, v = i / nu, j / nv
                s = self.bm.verts.new(Vector(f(u, v)))
                infos[s] = (u, v); ligne.append(s)
            grille.append(ligne)
        faces = []
        for i in range(nu):
            for j in range(nv):
                a, b, c, d = grille[i][j], grille[i + 1][j], grille[i + 1][j + 1], grille[i][j + 1]
                if (a.co - b.co).length < 1e-7:
                    faces.append(self.bm.faces.new((a, c, d)))
                elif (c.co - d.co).length < 1e-7:
                    faces.append(self.bm.faces.new((a, b, c)))
                else:
                    faces.append(self.bm.faces.new((a, b, c, d)))
        if callable(couleur):
            fn = couleur
            couleur = lambda f_, l: fn(*infos[l.vert])
        self._peint(faces, couleur, mat, lisse_)

    def boite(self, centre, taille, couleur, mat=None, rot=None):
        """Un pavé à arêtes vives. couleur : rvb ou f(co)."""
        res = bmesh.ops.create_cube(self.bm, size=1.0)
        m = Matrix.Translation(Vector(centre)) @ (rot or Matrix.Identity(4)) @ Matrix.Diagonal((taille[0], taille[1], taille[2], 1))
        faces = set()
        for v in res['verts']:
            v.co = m @ v.co
            faces.update(v.link_faces)
        if callable(couleur):
            fn = couleur
            couleur = lambda f, l: fn(l.vert.co)
        self._peint(faces, couleur, mat, lisse_=False)

    def objet(self, nom, parent=None, pos=(0, 0, 0)):
        self.bm.normal_update()
        me = bpy.data.meshes.new(nom)
        ob = bpy.data.objects.new(nom, me)
        bpy.context.scene.collection.objects.link(ob)
        self.bm.to_mesh(me)
        for nm in self.mats:
            me.materials.append(matiere(nm))
        ob.location = pos
        if parent:
            ob.parent = parent
        self.tris = sum(len(p.vertices) - 2 for p in me.polygons)
        return ob


def rot(axe, angle):
    return Matrix.Rotation(angle, 4, axe)


def exporte(nom):
    os.makedirs(SORTIE, exist_ok=True)
    chemin = os.path.join(SORTIE, nom + '.glb')
    bpy.ops.export_scene.gltf(filepath=chemin, export_format='GLB', use_selection=False, export_yup=True,
                              export_texcoords=False, export_normals=True, export_animations=False,
                              export_skins=False, export_cameras=False, export_lights=False)
    allege(chemin)
    tris = sum(len(p.vertices) - 2 for o in bpy.context.scene.objects if o.type == 'MESH' for p in o.data.polygons)
    print('%-10s %6.1f ko  %6d triangles' % (nom, os.path.getsize(chemin) / 1024, tris))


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
