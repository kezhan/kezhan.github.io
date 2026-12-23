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
SORTIE = os.path.normpath(os.path.join(ICI, '..', 'modeles'))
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
        c = np.ones((len(sommets), 4), np.float32)
        c[:, :3] = lin(np.asarray(couleurs, float))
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


def rot_z(a):
    c, s = math.cos(a), math.sin(a)
    return np.array([[c, -s, 0], [s, c, 0], [0, 0, 1.0]])


def rot_y(a):
    c, s = math.cos(a), math.sin(a)
    return np.array([[c, 0, s], [0, 1.0, 0], [-s, 0, c]])


def rot_x(a):
    c, s = math.cos(a), math.sin(a)
    return np.array([[1.0, 0, 0], [0, c, -s], [0, s, c]])
