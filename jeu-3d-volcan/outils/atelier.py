"""Petit atelier de modélisation pour « Le volcan et le cœur de la Terre » (Blender en Python : pip install bpy).

Les maillages sont calculés avec numpy puis donnés à Blender, coloriés sommet par sommet (ou avec une image
peinte ici même, pour la coupe du volcan et la carte de la Terre), et exportés en GLB.
Repère Blender : z vers le haut. glTF tourne le tout : (x, y, z) Blender devient (x, z, -y) dans three.js.
"""
import math
import os

import numpy as np
import bpy

ICI = os.path.dirname(os.path.abspath(__file__))
SORTIE = os.environ.get('SORTIE') or os.path.normpath(os.path.join(ICI, '..', 'modeles'))
TMP = os.environ.get('TMPDIR', '/tmp')
_matieres = {}


def rvb(h):
    """'#rrggbb' -> (r, v, b) sRGB entre 0 et 1."""
    h = h.lstrip('#')
    return tuple(int(h[i:i + 2], 16) / 255.0 for i in (0, 2, 4))


def lin(c):
    """sRGB -> linéaire (les couleurs par sommet de glTF sont linéaires)."""
    c = np.asarray(c, float)
    return np.where(c <= 0.04045, c / 12.92, ((c + 0.055) / 1.055) ** 2.4)


def lisse(a, b, x):
    t = np.clip((np.asarray(x, float) - a) / (b - a), 0.0, 1.0)
    return t * t * (3 - 2 * t)


def mel(a, b, t):
    """Mélange deux couleurs (tableaux ... x 3) selon t (tableau ...)."""
    a = np.asarray(a, float); b = np.asarray(b, float); t = np.asarray(t, float)[..., None]
    return a + (b - a) * t


def _hasard(ix, iy, graine):
    n = (ix * 374761393 + iy * 668265263 + graine * 1442695041) & 0xFFFFFFFF
    n = ((n ^ (n >> 13)) * 1274126177) & 0xFFFFFFFF
    return ((n ^ (n >> 16)) & 0xFFFF) / 65535.0


def bruit(x, y, graine=0):
    """Bruit de valeur lisse entre -1 et 1 (marche sur des nombres comme sur des tableaux)."""
    x = np.asarray(x, float); y = np.asarray(y, float)
    ix = np.floor(x).astype(np.int64); iy = np.floor(y).astype(np.int64)
    fx = x - ix; fy = y - iy
    u = fx * fx * (3 - 2 * fx); v = fy * fy * (3 - 2 * fy)
    a = _hasard(ix, iy, graine); b = _hasard(ix + 1, iy, graine)
    c = _hasard(ix, iy + 1, graine); d = _hasard(ix + 1, iy + 1, graine)
    return ((a + (b - a) * u) * (1 - v) + (c + (d - c) * u) * v) * 2 - 1


def fbm(x, y, octaves=4, graine=0):
    s = 0.0; amp = 0.5; f = 1.0
    for o in range(octaves):
        s = s + amp * bruit(np.asarray(x) * f, np.asarray(y) * f, graine + o * 7)
        amp *= 0.5; f *= 2.0
    return s


# ------------------------------------------------------------------ Blender
def vide():
    bpy.ops.wm.read_factory_settings(use_empty=True)
    _matieres.clear()


_matieres = {}


def matiere(nom, image=None):
    """Une matière par nom ; avec une image (chemin), elle porte la texture de couleur."""
    if nom in _matieres:
        return _matieres[nom]
    m = bpy.data.materials.new(nom)
    m.use_nodes = True
    if image:
        nt = m.node_tree
        bsdf = next(n for n in nt.nodes if n.type == 'BSDF_PRINCIPLED')
        tex = nt.nodes.new('ShaderNodeTexImage')
        tex.image = bpy.data.images.load(image)
        nt.links.new(tex.outputs['Color'], bsdf.inputs['Base Color'])
    _matieres[nom] = m
    return m


def objet(nom, sommets, faces, couleurs=None, uv=None, doux=True, mat='craie', image=None):
    """Crée un objet. couleurs : (n, 3) sRGB par sommet ; uv : (n, 2) par sommet."""
    me = bpy.data.meshes.new(nom)
    me.from_pydata([tuple(map(float, s)) for s in sommets], [], [tuple(map(int, f)) for f in faces])
    me.update()
    me.polygons.foreach_set('use_smooth', [doux] * len(me.polygons))
    if couleurs is not None:
        couleurs = np.asarray(couleurs, float)
        c = np.ones((len(sommets), 4), np.float32)
        c[:, :3] = lin(couleurs[:, :3])
        if couleurs.shape[1] == 4:                      # une 4e valeur : gardée telle quelle (la profondeur de l'eau, par exemple)
            c[:, 3] = couleurs[:, 3]
        col = me.color_attributes.new('Col', 'FLOAT_COLOR', 'POINT')
        col.data.foreach_set('color', c.ravel())
        me.color_attributes.active_color = col
    if uv is not None:
        couche = me.uv_layers.new(name='UVMap')
        uv = np.asarray(uv, np.float32)
        idx = np.zeros(len(me.loops), np.int32)
        me.loops.foreach_get('vertex_index', idx)
        couche.data.foreach_set('uv', uv[idx].ravel())
    me.materials.append(matiere(mat, image))
    ob = bpy.data.objects.new(nom, me)
    bpy.context.scene.collection.objects.link(ob)
    return ob


def repere(nom, pos, angle=0.0):
    """Un point nommé (sans maillage) : le jeu y pose un animal, le bateau…"""
    ob = bpy.data.objects.new(nom, None)
    ob.location = tuple(map(float, pos))
    ob.rotation_euler = (0, 0, float(angle))
    bpy.context.scene.collection.objects.link(ob)
    return ob


def exporte(nom, uv=False):
    chemin = os.path.join(SORTIE, nom + '.glb')
    bpy.ops.export_scene.gltf(filepath=chemin, export_format='GLB', export_yup=True, export_apply=False,
                              export_vertex_color='ACTIVE', export_all_vertex_colors=False, export_animations=False,
                              export_cameras=False, export_lights=False, export_texcoords=uv,
                              export_image_format='JPEG', export_jpeg_quality=86)
    print('%-12s %7.0f ko' % (nom + '.glb', os.path.getsize(chemin) / 1024))


# ------------------------------------------------------------------ formes simples à assembler
class Formes:
    """Accumule des boules, des tubes et des plaques dans un seul maillage colorié."""

    def __init__(self):
        self.s = []; self.f = []; self.c = []

    def _ajoute(self, sommets, faces, couleurs):
        n = len(self.s)
        self.s.extend(sommets); self.c.extend(couleurs)
        self.f.extend([tuple(i + n for i in f) for f in faces])

    def boule(self, centre, rayons, couleur, seg=12, ann=7, dessous=None, rot=None):
        """Ellipsoïde. dessous : couleur du ventre (fondu) ; rot : matrice 3x3."""
        if isinstance(rayons, (int, float)):
            rayons = (rayons,) * 3
        cx, cy, cz = centre; col = np.array(rvb(couleur)); col2 = np.array(rvb(dessous)) if dessous else col
        S = []; C = []; F = []
        for i in range(ann + 1):
            ph = math.pi * i / ann
            for j in range(seg):
                th = math.tau * j / seg
                p = np.array([math.sin(ph) * math.cos(th) * rayons[0], math.sin(ph) * math.sin(th) * rayons[1], math.cos(ph) * rayons[2]])
                t = float(lisse(-0.1, -0.6, math.cos(ph)))
                if rot is not None:
                    p = rot @ p
                S.append((p[0] + cx, p[1] + cy, p[2] + cz)); C.append(tuple(col + (col2 - col) * t))
        for i in range(ann):
            for j in range(seg):
                a = i * seg + j; b = i * seg + (j + 1) % seg; c = a + seg; d = b + seg
                if i == 0: F.append((a, c, d))
                elif i == ann - 1: F.append((a, c, b))
                else: F.append((a, c, d, b))
        self._ajoute(S, F, C)

    def tube(self, points, rayons, couleur, seg=7, bout=True):
        """Tube le long d'une suite de points, rayon donné à chaque point."""
        col = rvb(couleur) if isinstance(couleur, str) else None
        pts = [np.array(p, float) for p in points]
        S = []; C = []; F = []
        for i, p in enumerate(pts):
            d = pts[min(i + 1, len(pts) - 1)] - pts[max(i - 1, 0)]
            d = d / (np.linalg.norm(d) + 1e-9)
            a = np.cross(d, [0, 0, 1.0])
            if np.linalg.norm(a) < 1e-3: a = np.cross(d, [1.0, 0, 0])
            a = a / np.linalg.norm(a); b = np.cross(d, a)
            for j in range(seg):
                th = math.tau * j / seg
                q = p + (a * math.cos(th) + b * math.sin(th)) * rayons[i]
                S.append(tuple(q)); C.append(col if col else rvb(couleur[i]))
        for i in range(len(pts) - 1):
            for j in range(seg):
                a = i * seg + j; b = i * seg + (j + 1) % seg
                F.append((a, b, b + seg, a + seg))
        if bout:
            F.append(tuple(range(seg - 1, -1, -1))); n = (len(pts) - 1) * seg; F.append(tuple(range(n, n + seg)))
        self._ajoute(S, F, C)

    def plaque(self, points, couleur):
        """Un polygone plat (vu des deux côtés par le jeu)."""
        col = rvb(couleur)
        self._ajoute([tuple(p) for p in points], [tuple(range(len(points)))], [col] * len(points))

    def objet(self, nom, doux=True, mat='craie'):
        return objet(nom, self.s, self.f, np.array(self.c), doux=doux, mat=mat)


class Pate:
    """De la pâte à modeler : des boules (métaballes de Blender) qui se fondent en un seul volume lisse.
    Chaque boule a sa couleur ; la peau prend la couleur de la boule la plus proche, en fondu.
    On peut y piquer des pièces dures (yeux, cornes, bec…) faites avec Formes : pate.dur."""

    def __init__(self, finesse=0.035, seuil=0.6):
        self.b = []; self.dur = Formes(); self.finesse = finesse; self.seuil = seuil

    def boule(self, centre, rayons, couleur, rot=None, poids=1.0):
        if isinstance(rayons, (int, float)):
            rayons = (rayons,) * 3
        self.b.append((np.array(centre, float), np.array(rayons, float), np.array(rvb(couleur)), rot, poids))

    def boudin(self, points, rayons, couleur, n=3):
        """Une suite de boules le long d'une ligne brisée (pattes, queue, cou)."""
        pts = [np.array(p, float) for p in points]
        cols = couleur if isinstance(couleur, (list, tuple)) else [couleur] * len(pts)
        for i in range(len(pts) - 1):
            for k in range(n + (1 if i == len(pts) - 2 else 0)):
                t = k / n
                r = rayons[i] + (rayons[i + 1] - rayons[i]) * t
                self.boule(pts[i] + (pts[i + 1] - pts[i]) * t, r, cols[i] if t < 0.5 else cols[i + 1])

    def maillage(self, peint=None, ventre=None, lisse_n=2, garde=0.42):
        """Rend (sommets, faces, couleurs). peint(p, c) : retouche la couleur selon la position (motifs) ;
        ventre : couleur du dessous, en fondu."""
        mb = bpy.data.metaballs.new('pate'); mb.resolution = self.finesse; mb.threshold = self.seuil
        ob = bpy.data.objects.new('pate', mb); bpy.context.scene.collection.objects.link(ob)
        for c, r, col, rot, poids in self.b:
            e = mb.elements.new(type='ELLIPSOID'); e.co = tuple(c); e.radius = 1.0
            e.size_x, e.size_y, e.size_z = (float(x) * 1.72 for x in r); e.stiffness = 2.0 * poids   # 1,72 : la peau passe au rayon demandé
            if rot is not None:
                import mathutils
                e.rotation = mathutils.Matrix(rot.tolist()).to_quaternion()
        bpy.context.view_layer.update()
        me = bpy.data.meshes.new_from_object(ob.evaluated_get(bpy.context.evaluated_depsgraph_get()))
        bpy.data.objects.remove(ob); bpy.data.metaballs.remove(mb)
        # lisser un peu (les métaballes laissent des marches), puis relire
        tmp = bpy.data.objects.new('tmp', me); bpy.context.scene.collection.objects.link(tmp)
        import bmesh
        bm = bmesh.new(); bm.from_mesh(me)
        bmesh.ops.remove_doubles(bm, verts=bm.verts, dist=self.finesse * 0.2)
        for _ in range(lisse_n):
            bmesh.ops.smooth_vert(bm, verts=bm.verts, factor=0.5, use_axis_x=True, use_axis_y=True, use_axis_z=True)
        bm.to_mesh(me); bm.free()
        if garde < 1:                                   # moins de triangles, là où la peau est presque plate
            mod = tmp.modifiers.new('moins', 'DECIMATE'); mod.ratio = garde
            me2 = bpy.data.meshes.new_from_object(tmp.evaluated_get(bpy.context.evaluated_depsgraph_get()))
        else:
            me2 = me
        bm = bmesh.new(); bm.from_mesh(me2); bm.normal_update()
        S = np.array([v.co[:] for v in bm.verts]); N = np.array([v.normal[:] for v in bm.verts])
        F = [[v.index for v in f.verts] for f in bm.faces]
        bm.free(); bpy.data.objects.remove(tmp); bpy.data.meshes.remove(me)
        if me2 is not me: bpy.data.meshes.remove(me2)
        # la couleur : fondu entre les boules les plus proches
        poids = np.zeros((len(S), len(self.b)))
        for k, (c, r, col, rot, _) in enumerate(self.b):
            d = S - c
            if rot is not None:
                d = d @ rot          # coordonnées locales de la boule
            poids[:, k] = np.exp(-6.0 * np.maximum(np.linalg.norm(d / r, axis=1) - 1.0, -0.5) ** 1 * 2.2)
        poids = poids ** 3; poids /= poids.sum(1, keepdims=True)
        C = poids @ np.array([b[2] for b in self.b])
        if ventre is not None:
            C = mel(C, np.array(rvb(ventre)), lisse(-0.25, -0.8, N[:, 2]))
        if peint is not None:
            C = np.array([peint(p, c, n) for p, c, n in zip(S, C, N)])
        # un peu d'ombre dans les creux et sous le ventre : le volume se lit mieux
        C = C * (0.86 + 0.14 * lisse(-1.0, 0.3, N[:, 2]))[:, None]
        n0 = len(S)
        S = [tuple(p) for p in S] + list(self.dur.s)
        F = F + [tuple(i + n0 for i in f) for f in self.dur.f]
        C = [tuple(c) for c in np.clip(C, 0, 1)] + list(self.dur.c)
        return S, F, np.array(C)

    def objet(self, nom, **k):
        S, F, C = self.maillage(**k)
        return objet(nom, S, F, C)


def rot_z(a):
    c, s = math.cos(a), math.sin(a)
    return np.array([[c, -s, 0], [s, c, 0], [0, 0, 1.0]])


def rot_y(a):
    c, s = math.cos(a), math.sin(a)
    return np.array([[c, 0, s], [0, 1.0, 0], [-s, 0, c]])


def rot_x(a):
    c, s = math.cos(a), math.sin(a)
    return np.array([[1.0, 0, 0], [0, c, -s], [0, s, c]])
