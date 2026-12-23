"""Petit atelier de modélisation pour « La grande plongée » (Blender en Python : pip install bpy).

Un modèle = des pièces (tubes, plaques, boules) coloriées sommet par sommet, sans texture,
un squelette de quelques os et une animation en boucle « nage ». Tout part en GLB.
Repère Blender : le nez vers +X, le haut vers +Z. (glTF tourne le tout : haut = +Y dans three.js.)
"""
import math
import os
import sys

import bpy
import bmesh
from mathutils import Matrix, Quaternion, Vector

# où écrire les GLB : ../modeles, ou le dossier donné par PLONGEE_SORTIE (pour essayer sans toucher au jeu)
SORTIE = os.environ.get('PLONGEE_SORTIE') or os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'modeles'))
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


def dos_ventre(dos, ventre, seuil=-0.15, flou=0.35):
    """Couleur de dessus et de dessous : beaucoup d'animaux marins sont sombres dessus, clairs dessous."""
    def f(t, ang, co):
        return mel(ventre, dos, lisse(seuil - flou, seuil + flou, math.sin(ang)))
    return f


def profil(base, xs):
    """Lit un profil [(x, zc, demi-largeur, demi-hauteur)] aux abscisses xs (interpolation douce)."""
    base = sorted(base, key=lambda s: -s[0])
    res = []
    for x in xs:
        if x >= base[0][0]:
            res.append((x,) + tuple(base[0][1:])); continue
        if x <= base[-1][0]:
            res.append((x,) + tuple(base[-1][1:])); continue
        for a, b in zip(base, base[1:]):
            if b[0] <= x <= a[0]:
                t = (a[0] - x) / (a[0] - b[0])
                t = t * t * (3 - 2 * t) * 0.5 + t * 0.5
                res.append((x,) + tuple(a[i] + (b[i] - a[i]) * t for i in (1, 2, 3)))
                break
    return res


def affine(sts, n=1):
    """Ajoute n stations entre chaque paire (Catmull-Rom) pour arrondir un profil."""
    if n < 1:
        return sts
    P = [sts[0]] + list(sts) + [sts[-1]]
    res = []
    for i in range(1, len(P) - 2):
        p0, p1, p2, p3 = P[i - 1], P[i], P[i + 1], P[i + 2]
        res.append(p1)
        for k in range(1, n + 1):
            t = k / (n + 1)
            pt = []
            for c in range(len(p1)):
                v = 0.5 * ((2 * p1[c]) + (-p0[c] + p2[c]) * t + (2 * p0[c] - 5 * p1[c] + 4 * p2[c] - p3[c]) * t * t
                           + (-p0[c] + 3 * p1[c] - 3 * p2[c] + p3[c]) * t ** 3)
                lo, hi = min(p1[c], p2[c]), max(p1[c], p2[c])
                pt.append(max(lo, min(hi, v)) if c else v)
            res.append(tuple(pt))
    res.append(sts[-1])
    return res


class Modele:
    def __init__(self, nom):
        self.nom = nom
        self.bm = bmesh.new()
        self.col = self.bm.loops.layers.float_color.new('Col')
        self.poids = {}            # sommet -> {os: poids}
        self.os = []               # (nom, tête, queue, parent)
        self.mats = ['peau']
        self.epine = None          # (axe, [(os, début, fin)], flou)
        self.extra = []            # autres objets (hélice...)

    # ---- squelette -------------------------------------------------------
    def ajoute_os(self, nom, tete, queue, parent=None):
        self.os.append((nom, Vector(tete), Vector(queue), parent))

    def chaine(self, axe, noms, joints, flou=0.1, parent=None, pre=()):
        """Une épine : os à la file le long d'un axe ('x' ou 'z'), joints décroissants.
        Les sommets sans os attitré sont partagés entre ces os selon leur place."""
        i = 'xyz'.index(axe)
        for k, nom in enumerate(noms):
            a = Vector((0, 0, 0)); b = Vector((0, 0, 0))
            a[i] = joints[k]; b[i] = joints[k + 1]
            if k == 0:   # l'os racine pointe vers l'avant, il pivote à sa jonction avec le suivant
                a[i] = joints[1]; b[i] = joints[0]
            self.ajoute_os(nom, a, b, parent if k == 0 else noms[k - 1])
        self.epine = (i, noms, joints, flou)

    def _auto(self, co):
        i, noms, joints, flou = self.epine
        x = co[i]
        F = [1.0] + [lisse(j + flou, j - flou, x) for j in joints[1:-1]] + [0.0]
        return {noms[k]: F[k] - F[k + 1] for k in range(len(noms)) if F[k] - F[k + 1] > 1e-4}

    def _mat(self, nom):
        if nom not in self.mats:
            self.mats.append(nom)
        return self.mats.index(nom)

    def _pose(self, sommets, os):
        for v in sommets:
            if os is None:
                continue
            self.poids[v] = os(v.co) if callable(os) else ({os: 1.0} if isinstance(os, str) else dict(os))

    def _peint(self, faces, couleur, mat, lisse_=True):
        mi = self._mat(mat)
        for f in faces:
            f.smooth = lisse_
            f.material_index = mi
            for l in f.loops:
                c = couleur(f, l) if callable(couleur) else couleur
                l[self.col] = (c[0], c[1], c[2], 1.0)

    # ---- pièces ----------------------------------------------------------
    def tube(self, pts, rayons, seg=10, couleur=None, base=None, os=None, mat='peau', par_face=False,
             forme=None, lisse_=True, ferme=(True, True)):
        """Peau tendue sur des anneaux. pts : centres ; rayons : (ru, rv) ou r ; un rayon nul fait une pointe.
        base=(u, v) fixe le plan des anneaux, sinon il suit le chemin. couleur(t, angle, co) -> rvb."""
        pts = [Vector(p) for p in pts]
        n = len(pts)
        ray = [(r, r) if not isinstance(r, (tuple, list)) else tuple(r) for r in rayons]
        anneaux, sommets, infos = [], [], {}
        u0 = None
        for i, p in enumerate(pts):
            if base:
                u, v = base
            else:
                tan = (pts[min(i + 1, n - 1)] - pts[max(i - 1, 0)]).normalized()
                ref = Z if abs(tan.dot(Z)) < 0.9 else X
                if u0 is None:
                    u0 = tan.cross(ref).normalized()
                u = (u0 - tan * u0.dot(tan)).normalized(); u0 = u
                v = tan.cross(u).normalized()
            t = i / (n - 1)
            if ray[i][0] <= 1e-6 and ray[i][1] <= 1e-6:
                s = self.bm.verts.new(p); infos[s] = (t, math.pi / 2)
                anneaux.append([s]); sommets.append(s)
            else:
                an = []
                for k in range(seg):
                    a = TAU * k / seg
                    ku, kv = forme(t, a) if forme else (1.0, 1.0)
                    s = self.bm.verts.new(p + u * (math.cos(a) * ray[i][0] * ku) + v * (math.sin(a) * ray[i][1] * kv))
                    infos[s] = (t, a); an.append(s); sommets.append(s)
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
        coul = couleur or (lambda t, a, co: (1, 1, 1))
        if not callable(coul):
            fixe = coul
            coul = lambda t, a, co: fixe
        if par_face:
            cache = {}
            def c(f, l):
                if f not in cache:
                    ts = [infos[w] for w in f.verts]
                    tm = sum(q[0] for q in ts) / len(ts)
                    ax = sum(math.cos(q[1]) for q in ts); ay = sum(math.sin(q[1]) for q in ts)
                    cache[f] = coul(tm, math.atan2(ay, ax), f.calc_center_median())
                return cache[f]
        else:
            def c(f, l):
                q = infos[l.vert]
                return coul(q[0], q[1], l.vert.co)
        self._peint(faces, c, mat, lisse_)
        self._pose(sommets, os)
        return sommets

    def corps(self, sts, seg=12, couleur=None, **kw):
        """Corps d'animal le long de X : stations (x, zc, demi-largeur, demi-hauteur)."""
        return self.tube([(s[0], 0, s[1]) for s in sts], [(s[2], s[3]) for s in sts], seg, couleur,
                         base=(Y, Z), **kw)

    def plaque(self, pts, couleur, os=None, mat='peau', bord=None, k=0.75, lisse_=False):
        """Nageoire plate : un contour en 3D. bord : couleur d'un liseré."""
        pts = [Vector(p) for p in pts]
        ext = [self.bm.verts.new(p) for p in pts]
        sommets = list(ext)
        if bord:
            c = sum(pts, Vector()) / len(pts)
            inte = [self.bm.verts.new(c + (p - c) * k) for p in pts]
            sommets += inte
            fb = []
            for i in range(len(pts)):
                j = (i + 1) % len(pts)
                fb.append(self.bm.faces.new((ext[i], ext[j], inte[j], inte[i])))
            self._peint(fb, bord, mat, lisse_)
            ext = inte
        f = self.bm.faces.new(ext)
        res = bmesh.ops.triangulate(self.bm, faces=[f])
        self._peint(res['faces'], couleur, mat, lisse_)
        self._pose(sommets, os)
        return sommets

    def aileron(self, contour, origine, a, b, couleur, **kw):
        """Nageoire dessinée en 2D dans le plan (a, b) posé à l'origine."""
        o = Vector(origine)
        return self.plaque([o + Vector(a) * p[0] + Vector(b) * p[1] for p in contour], couleur, **kw)

    def boule(self, centre, r, couleur, sub=2, echelle=(1, 1, 1), os=None, mat='peau', lisse_=True, bruit=None):
        m = Matrix.Translation(Vector(centre)) @ Matrix.Diagonal((echelle[0], echelle[1], echelle[2], 1))
        res = bmesh.ops.create_icosphere(self.bm, subdivisions=sub, radius=r, matrix=m)
        sommets = res['verts']
        if bruit:
            for v in sommets:
                v.co = bruit(v.co)
        faces = set()
        for v in sommets:
            faces.update(v.link_faces)
        if callable(couleur):
            fn = couleur
            couleur = lambda f, l: fn(l.vert.co if lisse_ else f.calc_center_median())
        self._peint(faces, couleur, mat, lisse_)
        self._pose(sommets, os)
        return sommets

    def oeil(self, pos, r, vers=None, os=None, blanc=(0.9, 0.9, 0.9), pupille=0.6):
        """Un œil rond de dessin animé : blanc, pupille noire tournée vers `vers`."""
        pos = Vector(pos)
        d = Vector(vers).normalized() if vers else Vector((0.3, 1 if pos.y > 0 else -1, 0.1)).normalized()
        self.boule(pos, r, blanc, sub=2, os=os)
        self.boule(pos + d * r * 0.62, r * pupille, (0.004, 0.004, 0.006), sub=2, os=os)
        self.boule(pos + d * r * 1.05 + Vector((0.3, 0, 0.5)).normalized() * r * 0.33, r * 0.16, (1, 1, 1), sub=1, os=os, mat='lueur')

    def yeux(self, pos, r, **kw):
        for s in (1, -1):
            self.oeil((pos[0], pos[1] * s, pos[2]), r, **kw)

    # ---- sortie ----------------------------------------------------------
    def _objet(self, nom=None, bm=None):
        bm = bm or self.bm
        bm.normal_update()
        me = bpy.data.meshes.new(nom or self.nom)
        ob = bpy.data.objects.new(nom or self.nom, me)
        bpy.context.scene.collection.objects.link(ob)
        return ob, me

    def termine(self, anim=None, images=24, soude=0.0005):
        """Fabrique l'objet, son squelette, et l'animation « nage » : anim(t) -> {os: [(axe, angle)] ou dict}."""
        bm = self.bm
        dv = bm.verts.layers.deform.verify()
        noms = [o[0] for o in self.os]
        for v in bm.verts:
            w = self.poids.get(v)
            if w is None and self.epine:
                w = self._auto(v.co)
            if w is None and noms:
                w = {noms[0]: 1.0}
            if w:
                tot = sum(w.values()) or 1.0
                for n, p in w.items():
                    v[dv][noms.index(n)] = p / tot
        ob, me = self._objet()
        for n in noms:
            ob.vertex_groups.new(name=n)
        bm.to_mesh(me)
        for nm in self.mats:
            me.materials.append(matiere(nm))
        objets = [ob] + self.extra
        if self.os:
            arm = bpy.data.armatures.new(self.nom + '_os')
            ao = bpy.data.objects.new(self.nom + '_squelette', arm)
            bpy.context.scene.collection.objects.link(ao)
            bpy.context.view_layer.objects.active = ao
            bpy.ops.object.mode_set(mode='EDIT')
            eb = {}
            for n, a, b, parent in self.os:
                e = arm.edit_bones.new(n)
                e.head, e.tail = a, b
                if parent:
                    e.parent = eb[parent]
                eb[n] = e
            bpy.ops.object.mode_set(mode='OBJECT')
            ob.parent = ao
            mod = ob.modifiers.new('Armature', 'ARMATURE')
            mod.object = ao
            objets.append(ao)
            if anim:
                repos = {b.name: b.matrix_local.to_3x3().inverted() for b in arm.bones}
                for pb in ao.pose.bones:
                    pb.rotation_mode = 'QUATERNION'
                for f in range(images + 1):
                    pose = anim(f / images)
                    for pb in ao.pose.bones:
                        q = Quaternion()
                        ech = Vector((1, 1, 1))
                        d = pose.get(pb.name)
                        if d:
                            rots = d if isinstance(d, list) else d.get('rot', [])
                            for axe, ang in rots:
                                q = Quaternion(repos[pb.name] @ Vector(axe), ang) @ q
                            if isinstance(d, dict) and 'ech' in d:
                                # l'échelle est donnée dans le repère du monde ; l'os a Y le long de lui-même
                                e = repos[pb.name] @ Vector(d['ech'])
                                ech = Vector((abs(e.x), abs(e.y), abs(e.z)))
                                m = repos[pb.name]
                                ex = Vector(d['ech'])
                                ech = Vector([sum(abs(m[r][c]) * ex[c] for c in range(3)) /
                                              max(1e-6, sum(abs(m[r][c]) for c in range(3))) for r in range(3)])
                        pb.rotation_quaternion = q
                        pb.scale = ech
                        pb.keyframe_insert('rotation_quaternion', frame=f)
                        pb.keyframe_insert('scale', frame=f)
                ao.animation_data.action.name = 'nage'
                bpy.context.scene.frame_start = 0
                bpy.context.scene.frame_end = images
        return objets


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


def vide():
    bpy.ops.wm.read_factory_settings(use_empty=True)
    _mats.clear()


def exporte(nom, objets, anim=True):
    os.makedirs(SORTIE, exist_ok=True)
    for o in bpy.context.scene.objects:
        o.select_set(o in objets)
    chemin = os.path.join(SORTIE, nom + '.glb')
    bpy.ops.export_scene.gltf(filepath=chemin, export_format='GLB', use_selection=True, export_yup=True,
                              export_texcoords=False, export_normals=True, export_animations=anim,
                              export_skins=True, export_cameras=False, export_lights=False,
                              export_force_sampling=True, export_optimize_animation_size=True)
    tris = sum(len(p.vertices) - 2 for o in objets if o.type == 'MESH' for p in o.data.polygons)
    brut = os.path.getsize(chemin)
    try:   # puis on allège le fichier (normales, couleurs et poids sur moins d'octets : même image, 30 % de moins à télécharger)
        sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
        sys.dont_write_bytecode = True   # pas de __pycache__ dans le dépôt
        import alleger
        alleger.alleger(chemin)
    except Exception as e:
        print('  (pas allégé : %s)' % e)
    print('%-14s %6.1f ko -> %6.1f ko  %5d triangles' % (nom, brut / 1024, os.path.getsize(chemin) / 1024, tris))
