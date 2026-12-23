"""Petite boîte à outils de modélisation pour Blender (bpy).

Une `Forme` empile des volumes simples (boîtes, cylindres, sphères, toits,
tubes, lettres) dans un seul maillage, chacun peint d'une couleur à plat.
Les couleurs vont dans un attribut de couleur par sommet (« Col ») : un seul
matériau pour toute l'île, donc très peu d'appels de dessin dans le navigateur.

Convention : l'alpha de la couleur vaut 1 partout, sauf sur les vitres et les
lampes (alpha 0), que la page allume quand la nuit tombe.
"""
import math

import bpy  # avant bmesh : c'est bpy qui l'apporte
import bmesh
from mathutils import Euler, Matrix, Vector

_MAT = None


def lin(c):
    """Couleur « #rrggbb » (sRGB) vers un quadruplet linéaire."""
    c = c.lstrip('#')
    f = lambda u: u / 12.92 if u <= 0.04045 else ((u + 0.055) / 1.055) ** 2.4
    return [f(int(c[i:i + 2], 16) / 255) for i in (0, 2, 4)] + [1.0]


def materiau():
    """Le matériau unique : sa couleur de base lit l'attribut « Col »."""
    global _MAT
    if _MAT is None:
        _MAT = bpy.data.materials.new('peint')
        _MAT.use_nodes = True
        nt = _MAT.node_tree
        bsdf = next(n for n in nt.nodes if n.type == 'BSDF_PRINCIPLED')
        attr = nt.nodes.new('ShaderNodeVertexColor')
        attr.layer_name = 'Col'
        nt.links.new(attr.outputs['Color'], bsdf.inputs['Base Color'])
        bsdf.inputs['Roughness'].default_value = 1.0
    return _MAT


def rot(rx=0.0, ry=0.0, rz=0.0):
    return Euler((rx, ry, rz)).to_matrix().to_4x4()


class Forme:
    def __init__(self):
        self.bm = bmesh.new()
        self.col = self.bm.loops.layers.float_color.new('Col')

    # -- peinture ---------------------------------------------------------
    def _peint(self, sommets, c, vitre=False):
        rgba = lin(c)
        if vitre:
            rgba[3] = 0.0
        for f in {f for v in sommets for f in v.link_faces}:
            for l in f.loops:
                l[self.col] = rgba

    # -- volumes ----------------------------------------------------------
    def boite(self, c, x, y, z, lx, ly, lz, rz=0.0, rx=0.0, ry=0.0, vitre=False):
        """Boîte posée sur z (son dessous), centrée en x, y."""
        m = Matrix.Translation((x, y, z + lz / 2)) @ rot(rx, ry, rz) @ Matrix.Diagonal((lx, ly, lz, 1))
        r = bmesh.ops.create_cube(self.bm, size=1, matrix=m)
        self._peint(r['verts'], c, vitre)

    def cyl(self, c, x, y, z, r, h, n=10, r2=None, rz=0.0, rx=0.0, ry=0.0, vitre=False, ex=1.0, ey=1.0):
        """Cylindre (ou cône si r2 = 0) posé sur z."""
        m = Matrix.Translation((x, y, z + h / 2)) @ rot(rx, ry, rz) @ Matrix.Diagonal((ex, ey, 1, 1))
        res = bmesh.ops.create_cone(self.bm, cap_ends=True, cap_tris=False, segments=n,
                                    radius1=r, radius2=r if r2 is None else r2, depth=h, matrix=m)
        self._peint(res['verts'], c, vitre)

    def tube(self, c, p1, p2, r, r2=None, n=6, vitre=False):
        """Cylindre tendu entre deux points."""
        p1, p2 = Vector(p1), Vector(p2)
        d = p2 - p1
        q = Vector((0, 0, 1)).rotation_difference(d.normalized())
        m = Matrix.Translation((p1 + p2) / 2) @ q.to_matrix().to_4x4()
        res = bmesh.ops.create_cone(self.bm, cap_ends=True, cap_tris=False, segments=n,
                                    radius1=r, radius2=r if r2 is None else r2, depth=d.length, matrix=m)
        self._peint(res['verts'], c, vitre)

    def sphere(self, c, x, y, z, r, sub=1, ex=1.0, ey=1.0, ez=1.0, rz=0.0, vitre=False):
        """Icosphère centrée en x, y, z, étirable."""
        m = Matrix.Translation((x, y, z)) @ rot(0, 0, rz) @ Matrix.Diagonal((ex, ey, ez, 1))
        res = bmesh.ops.create_icosphere(self.bm, subdivisions=sub, radius=r, matrix=m)
        self._peint(res['verts'], c, vitre)

    def ruban(self, c, pts, largeurs, ep=0.06, vitre=False):
        """Lame souple (palme, feuille) : elle suit les points `pts`, large de `largeurs[i]` à chacun."""
        pts = [Vector(p) for p in pts]
        coupes = []
        for i, p in enumerate(pts):
            t = (pts[min(i + 1, len(pts) - 1)] - pts[max(i - 1, 0)]).normalized()
            cote = t.cross(Vector((0, 0, 1)))
            cote = cote.normalized() if cote.length > 1e-6 else Vector((1, 0, 0))
            haut = cote.cross(t).normalized()
            l = largeurs[i] / 2
            coupes.append([self.bm.verts.new(p + cote * sx * l + haut * sz * ep / 2)
                           for sx, sz in ((-1, -1), (1, -1), (1, 1), (-1, 1))])
        for a, b in zip(coupes, coupes[1:]):
            for k in range(4):
                self.bm.faces.new((a[k], a[(k + 1) % 4], b[(k + 1) % 4], b[k]))
        self.bm.faces.new(coupes[0][::-1])
        self.bm.faces.new(coupes[-1])
        self._peint([v for q in coupes for v in q], c, vitre)

    def prisme(self, c, pts, ep, x=0.0, y=0.0, z=0.0, rx=0.0, ry=0.0, rz=0.0, vitre=False):
        """Polygone convexe debout (points x, z, face à -y), épais de `ep` le long de y, puis tourné et posé en x, y, z.
        Pour les triangles, flèches, pièces de tangram."""
        m = Matrix.Translation((x, y, z)) @ rot(rx, ry, rz)
        av = [self.bm.verts.new(m @ Vector((px, -ep / 2, pz))) for px, pz in pts]
        ar = [self.bm.verts.new(m @ Vector((px, ep / 2, pz))) for px, pz in pts]
        n = len(pts)
        self.bm.faces.new(av)
        self.bm.faces.new(ar[::-1])
        for k in range(n):
            self.bm.faces.new((av[(k + 1) % n], av[k], ar[k], ar[(k + 1) % n]))
        self._peint(av + ar, c, vitre)

    def toit(self, c, x, y, z, lx, ly, h, rz=0.0, vitre=False):
        """Toit à deux pans, faîtage le long de x."""
        m = Matrix.Translation((x, y, z)) @ rot(0, 0, rz)
        pts = [(-lx / 2, -ly / 2, 0), (lx / 2, -ly / 2, 0), (lx / 2, ly / 2, 0), (-lx / 2, ly / 2, 0),
               (-lx / 2, 0, h), (lx / 2, 0, h)]
        v = [self.bm.verts.new(m @ Vector(p)) for p in pts]
        for idx in ((0, 1, 5, 4), (2, 3, 4, 5), (1, 2, 5), (3, 0, 4), (3, 2, 1, 0)):
            self.bm.faces.new([v[i] for i in idx])
        self._peint(v, c, vitre)

    def pyramide(self, c, x, y, z, lx, ly, h, r2=0.0, rz=0.0):
        """Toit à quatre pans (r2 > 0 : sommet tronqué)."""
        m = Matrix.Translation((x, y, z + h / 2)) @ rot(0, 0, rz) @ Matrix.Diagonal((lx, ly, 1, 1)) @ rot(0, 0, math.pi / 4)
        res = bmesh.ops.create_cone(self.bm, cap_ends=True, cap_tris=False, segments=4,
                                    radius1=math.sqrt(0.5), radius2=r2, depth=h, matrix=m)
        self._peint(res['verts'], c)

    def texte(self, c, s, x, y, z, taille, ep=0.3, rz=0.0, debout=True, gras=0.0):
        """Lettres en relief, centrées, debout face à -y (ou à plat). `gras` épaissit le trait."""
        cu = bpy.data.curves.new('texte', 'FONT')
        cu.body, cu.size, cu.extrude, cu.align_x, cu.resolution_u = s, taille, ep / 2, 'CENTER', 2
        cu.offset = gras
        ob = bpy.data.objects.new('texte', cu)
        bpy.context.scene.collection.objects.link(ob)
        dg = bpy.context.evaluated_depsgraph_get()
        me = bpy.data.meshes.new_from_object(ob.evaluated_get(dg))
        me.transform(Matrix.Translation((x, y, z)) @ rot(0, 0, rz) @ rot(math.pi / 2 if debout else 0, 0, 0))
        avant = set(self.bm.verts)                        # (l'ordre des sommets ne dit pas lesquels sont nouveaux : on les compare)
        self.bm.from_mesh(me)
        lettres = [v for v in self.bm.verts if v not in avant]
        # faces et tranches soudées : chaque lettre devient un volume fermé, dont les faces se tournent bien vers l'extérieur
        bmesh.ops.remove_doubles(self.bm, verts=lettres, dist=1e-4)
        self._peint([v for v in self.bm.verts if v not in avant], c)
        bpy.data.objects.remove(ob)
        bpy.data.meshes.remove(me)

    def fusionne(self, autre, m):
        """Verse une autre Forme dans celle-ci, placée par la matrice m (l'autre est vidée)."""
        autre.bm.transform(m)
        me = bpy.data.meshes.new('tmp')
        autre.bm.to_mesh(me)
        autre.bm.free()
        self.bm.from_mesh(me)
        bpy.data.meshes.remove(me)

    # -- raccourcis -------------------------------------------------------
    def vitre(self, x, y, z, l, h, rz=0.0, c='#33466F'):
        """Une fenêtre : s'allume la nuit."""
        self.boite('#FFFFFF', x, y, z - 0.07, l + 0.16, 0.1, h + 0.14, rz=rz)
        dx, dy = 0.04 * math.sin(rz), -0.04 * math.cos(rz)
        self.boite(c, x + dx, y + dy, z, l, 0.1, h, rz=rz, vitre=True)

    def maison(self, mur, toit, lx, ly, h, ht, x=0.0, y=0.0, z=0.0, porte='#7A4A2B', fen=2):
        """Maison simple : murs, toit à deux pans, porte, fenêtres devant et sur les côtés."""
        self.boite(mur, x, y, z, lx, ly, h)
        self.toit(toit, x, y, z + h, lx + 0.6, ly + 0.6, ht)
        av = y - ly / 2 - 0.03
        if porte:
            self.boite(porte, x, av, z, 0.85, 0.12, 1.35)
        for i in range(fen):
            fx = x + (lx / 2 - 0.75) * (1 if i % 2 else -1) * (1 if i < 2 else 0.0)
            self.vitre(fx, av, z + (0.75 if i < 2 else h + 0.1), 0.7, 0.75)
        for cote in (-1, 1):
            self.vitre(x + cote * (lx / 2 + 0.03), y, z + 0.75, 0.7, 0.75, rz=cote * math.pi / 2)

    def arc(self, c, cx, cy, cz, rayon, a0, a1, n, ep, larg, plan='xz'):
        """Arc de boîtes (arc-en-ciel, arches) dans le plan xz ou yz."""
        for i in range(n):
            a = a0 + (a1 - a0) * (i + 0.5) / n
            pas = abs(a1 - a0) / n * rayon * 1.08
            u, w = rayon * math.cos(a), rayon * math.sin(a)
            if plan == 'xz':
                self.boite(c, cx + u, cy, cz + w - ep / 2, pas, larg, ep, ry=a - math.pi / 2)
            else:
                self.boite(c, cx, cy + u, cz + w - ep / 2, larg, pas, ep, rx=(a - math.pi / 2))

    # -- sortie -----------------------------------------------------------
    def objet(self, nom, pos=(0, 0, 0), rz=0.0, parent=None, ferme=True, props=None):
        if ferme:                                         # volumes fermés : faces tournées vers l'extérieur
            bmesh.ops.recalc_face_normals(self.bm, faces=self.bm.faces[:])
        me = bpy.data.meshes.new(nom)
        self.bm.to_mesh(me)
        self.bm.free()
        for p in me.polygons:
            p.use_smooth = True
        me.color_attributes.active_color = me.color_attributes['Col']
        me.color_attributes.render_color_index = me.color_attributes.active_color_index
        me.materials.append(materiau())
        ob = bpy.data.objects.new(nom, me)
        bpy.context.scene.collection.objects.link(ob)
        ob.location, ob.rotation_euler = pos, (0, 0, rz)
        if parent is not None:
            ob.parent = parent
        for k, v in (props or {}).items():                # propriétés lues par la page (userData)
            ob[k] = v
        return ob


def repere(nom, pos, parent=None, props=None):
    """Un point nommé sans maillage (cheminée qui fume, lampe du phare…)."""
    ob = bpy.data.objects.new(nom, None)
    bpy.context.scene.collection.objects.link(ob)
    ob.location = pos
    if parent is not None:
        ob.parent = parent
    for k, v in (props or {}).items():
        ob[k] = v
    return ob
