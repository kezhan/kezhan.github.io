"""Petit atelier de modélisation pour « Le grand chantier » (Blender en Python : pip install bpy).

Un modèle est un arbre de pièces rigides (châssis, flèche, godet…) que le jeu articule lui-même. Pas de texture :
chaque sommet porte une couleur (rvb) et, dans le canal alpha, un code de matière que lit le shader du jeu
(moteur/ + matieres.js) : une pièce entière se dessine donc en un seul appel, même si elle mêle peinture, acier et pneu.

Blender sert à fabriquer les formes (arêtes biseautées, boules, textes) et à lancer les rayons de l'ombre de contact,
cuite dans la couleur. Les normales sont pondérées par la surface des faces : les biseaux accrochent la lumière.

Repère : l'avant vers +X, la gauche vers +Y, le haut vers +Z. L'export tourne le tout (haut = +Y dans three.js).
"""
import json
import math
import os
import random
import struct

import bpy
import bmesh
import numpy as np
from mathutils import Matrix, Vector
from mathutils.bvhtree import BVHTree

SORTIE = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'modeles'))
TAU = math.tau

# codes de matière (0 à 255) : moins de 125, matière mate ou brillante ; de 128 à 253, métal ; 255, lumière
def mat(rugosite): return int(round(rugosite * 119))
def metal(rugosite): return 128 + int(round(rugosite * 124))
PEINTURE, PLASTIQUE, MAT, CAOUTCHOUC, VERRE = mat(0.34), mat(0.5), mat(0.85), mat(0.95), mat(0.05)
ACIER, CHROME, LUEUR = metal(0.42), metal(0.15), 255
BRIQUE, BETON, BOIS = 124, 122, 120


def hexa(h):
    h = h.lstrip('#')
    def lin(c):
        c /= 255.0
        return c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4
    return tuple(lin(int(h[i:i + 2], 16)) for i in (0, 2, 4))


def mel(a, b, t):
    t = max(0.0, min(1.0, t))
    return tuple(a[i] + (b[i] - a[i]) * t for i in range(3))


def rot(axe, deg):
    return Matrix.Rotation(math.radians(deg), 4, axe)


def coins_ronds(pts, r, n=4):
    """Arrondit les coins d'un polygone 2D ; r : un rayon, ou un rayon par coin."""
    out, k = [], len(pts)
    for i, p in enumerate(pts):
        ri = r[i] if isinstance(r, (list, tuple)) else r
        a, b, c = Vector(pts[i - 1]), Vector(p), Vector(pts[(i + 1) % k])
        u, v = (a - b), (c - b)
        if ri <= 0:
            out.append(tuple(b)); continue
        ang = u.angle(v)
        d = min(ri / math.tan(ang / 2), u.length * 0.49, v.length * 0.49)
        p0, p1 = b + u.normalized() * d, b + v.normalized() * d
        for j in range(n + 1):
            t = j / n
            out.append(tuple(p0 * (1 - t) ** 2 + b * 2 * t * (1 - t) + p1 * t * t))
    return out


class Modele:
    """Un modèle : une racine et des pièces. sale : hauteur (m) sous laquelle la poussière de terre remonte."""
    tous = []

    def __init__(self, nom, sale=0.0, ao=1.2, sol=True, force=0.62):
        self.nom, self.sale, self.ao, self.sol, self.force = nom, sale, ao, sol, force
        self.pieces = []
        self.racine = Piece(self, nom, None, (0, 0, 0))
        Modele.tous.append(self)

    def piece(self, nom, parent=None, pos=(0, 0, 0)):
        return Piece(self, nom, parent or self.racine, pos)


class Piece:
    def __init__(self, modele, nom, parent, pos):
        self.m, self.nom, self.parent, self.pos = modele, nom, parent, Vector(pos)
        self.comme, self.echelle = None, 1.0                                    # une autre pièce dont on reprend la forme (roues…)
        self.v, self.f, self.c, self.a = [], [], [], []      # sommets, faces, couleur par coin, matière par face
        self.repere = Matrix.Identity(4)                     # repère courant : p.repere = Matrix.Translation(...)
        modele.pieces.append(self)

    def monde(self):
        return self.pos + (self.parent.monde() if self.parent else Vector())

    # ---- ajouter un bmesh ----
    def ajoute(self, bm, couleur, matiere, m=None):
        m = self.repere @ (m or Matrix.Identity(4))
        base = len(self.v)
        bm.verts.index_update()
        loc = [v.co.copy() for v in bm.verts]
        self.v += [m @ c for c in loc]
        inv = m.to_3x3().determinant() < 0
        for f in bm.faces:
            idx = [v.index for v in f.verts]
            cs = [couleur(loc[i], f.normal) if callable(couleur) else couleur for i in idx]
            if inv:
                idx.reverse(); cs.reverse()
            self.f.append([base + i for i in idx]); self.c.append(cs); self.a.append(matiere(f) if callable(matiere) else matiere)
        bm.free()
        return self

    @staticmethod
    def _biseau(bm, b, seg, angle=30):
        if b <= 0:
            return
        bm.normal_update()
        ar = [e for e in bm.edges if len(e.link_faces) == 2 and e.calc_face_angle(0) > math.radians(angle)]
        bmesh.ops.bevel(bm, geom=ar, offset=b, segments=seg, profile=0.5, affect='EDGES', clamp_overlap=True)

    # ---- les formes ----
    def boite(self, c, t, couleur, matiere=PEINTURE, b=0.05, seg=2, r=None, effile=None):
        """Pavé aux arêtes biseautées. effile=(kx, ky) : rétrécit le dessus."""
        if min(t) < .3 and seg == 2: seg = 1
        bm = bmesh.new(); bmesh.ops.create_cube(bm, size=1.0)
        for v in bm.verts:
            k = effile if effile and v.co.z > 0 else (1, 1)
            v.co = Vector((v.co.x * t[0] * k[0], v.co.y * t[1] * k[1], v.co.z * t[2]))
        self._biseau(bm, min(b, min(t) * 0.45), seg); bm.normal_update()
        return self.ajoute(bm, couleur, matiere, Matrix.Translation(Vector(c)) @ (r or Matrix.Identity(4)))

    def profil(self, pts, y0, y1, couleur, matiere=PEINTURE, b=0.04, seg=2, r=None, rond=0, plan='XZ', c=(0, 0, 0), bouts=True):
        """Silhouette dessinée de côté (x, z), étirée de y0 à y1, arêtes biseautées. plan='XY' : dessinée à plat, étirée en z."""
        if rond:
            pts = coins_ronds(pts, rond)
        s = sum(pts[i - 1][0] * p[1] - p[0] * pts[i - 1][1] for i, p in enumerate(pts))
        if s < 0:
            pts = pts[::-1]
        bm = bmesh.new()
        P = (lambda x, z, y: (x, y, z)) if plan == 'XZ' else (lambda x, z, y: (x, z, y))
        a = [bm.verts.new(P(p[0], p[1], y0)) for p in pts]
        d = [bm.verts.new(P(p[0], p[1], y1)) for p in pts]
        bm.faces.new(a); bm.faces.new(d[::-1])
        n = len(pts)
        for i in range(n):
            bm.faces.new((a[i], d[i], d[(i + 1) % n], a[(i + 1) % n]))
        bmesh.ops.recalc_face_normals(bm, faces=bm.faces)
        if b > 0:                                       # on ne biseaute que le tour des deux flancs
            bm.normal_update()
            tour = [e for e in bm.edges if (e.verts[0] in a and e.verts[1] in a) or (e.verts[0] in d and e.verts[1] in d)]
            bmesh.ops.bevel(bm, geom=tour, offset=b, segments=seg, profile=0.5, affect='EDGES', clamp_overlap=True)
        big = [f for f in bm.faces if len(f.verts) > 4]
        bmesh.ops.triangulate(bm, faces=big); bm.normal_update()
        return self.ajoute(bm, couleur, matiere, Matrix.Translation(Vector(c)) @ (r or Matrix.Identity(4)))

    def cyl(self, p0, p1, r0, couleur, matiere=PEINTURE, r1=None, seg=20, b=0.03, bs=2):
        """Cylindre (ou cône) entre deux points, bords adoucis."""
        p0, p1 = Vector(p0), Vector(p1)
        L = (p1 - p0).length; r1 = r0 if r1 is None else r1
        prof = []
        bb = min(b, L * 0.4, max(r0, r1) * 0.6)
        def coin(r, z, sens):
            if bb <= 0 or r <= bb:
                return [(r, z)]
            o = [(r - bb + bb * math.sin(t * math.pi / 2 / bs), z + sens * (bb - bb * math.cos(t * math.pi / 2 / bs))) for t in range(bs + 1)]
            return o if sens > 0 else o[::-1]
        prof = [(0, 0)] + coin(r0, 0, 1) + coin(r1, L, -1) + [(0, L)]
        q = Vector((0, 0, 1)).rotation_difference((p1 - p0).normalized()).to_matrix().to_4x4()
        return self.revol(prof, couleur, matiere, seg, Matrix.Translation(p0) @ q)

    def revol(self, prof, couleur, matiere=PEINTURE, seg=24, m=None, arc=1.0, vrille=0.0, secteur=None, tel=False):
        """Fait tourner un profil (rayon, hauteur) autour de Z. vrille : tours par mètre de hauteur (rayures en spirale) ;
        secteur(k, z) : couleur par quartier."""
        if not tel and sum((b[1] - a[1]) * (a[0] + b[0]) for a, b in zip(prof, prof[1:])) < 0: prof = prof[::-1]      # l'extérieur reste dehors
        bm = bmesh.new(); an = []
        plein = arc >= 1
        n = seg if plein else seg + 1
        for r, z in prof:
            if r < 1e-6:
                an.append([bm.verts.new((0, 0, z))])
            else:
                an.append([bm.verts.new((r * math.cos(TAU * (arc * k / seg + vrille * z)), r * math.sin(TAU * (arc * k / seg + vrille * z)), z)) for k in range(n)])
        for a, d in zip(an, an[1:]):
            if len(a) == 1 and len(d) == 1:
                continue
            for k in range(seg):
                k2 = (k + 1) % n
                if len(a) == 1: q = (a[0], d[k2], d[k])
                elif len(d) == 1: q = (a[k], a[k2], d[0])
                else: q = (a[k], a[k2], d[k2], d[k])
                bm.faces.new(q)
        bm.normal_update()
        if secteur:
            q = []
            for a, d in zip(an, an[1:]):
                for k in range(seg): q.append(secteur(k, (a[0].co.z + d[0].co.z) / 2))
            n0 = len(self.f); self.ajoute(bm, (0, 0, 0), matiere, m)
            for i in range(n0, len(self.f)): self.c[i] = [q[i - n0]] * len(self.f[i])
            return self
        return self.ajoute(bm, couleur, matiere, m)

    def roue(self, c, r, l, pneu='#23262b', jante='#d9dde0', gorge=0.0, seg=26, ext=1):
        """Une roue d'axe Y. ext : côté visible de la jante (+1 ou -1)."""
        P, J = hexa(pneu), hexa(jante)
        rj = r * 0.58
        m = Matrix.Translation(Vector(c)) @ (rot('X', -90) if ext > 0 else rot('X', 90))
        h = l / 2; b = r * 0.13
        self.revol([(rj, -h), (r - b, -h), (r - b * .3, -h + b * .35), (r, -h + b), (r, h - b), (r - b * .3, h - b * .35), (r - b, h), (rj + r * .05, h), (rj, h - r * .05)], P, CAOUTCHOUC, seg, m)
        self.revol([(rj, h - r * .05), (rj * .93, h - r * .07), (rj * .82, h - r * .26), (rj * .42, h - r * .24), (rj * .38, h - r * .04), (rj * .3, h - r * .0), (0, h)], J, PEINTURE, seg, m, tel=True)
        for k in range(6):                              # les écrous
            a = TAU * k / 6
            self.cyl(m @ Vector((rj * .62 * math.cos(a), rj * .62 * math.sin(a), h - r * .27)), m @ Vector((rj * .62 * math.cos(a), rj * .62 * math.sin(a), h - r * .18)), r * .055, hexa('#7d858c'), ACIER, seg=6, b=0)
        if gorge:                                       # les crampons
            nb = 14
            for k in range(nb):
                for s in (-1, 1):
                    a = TAU * (k + (0.25 if s > 0 else -.25)) / nb
                    self.boite(m @ Vector((r * math.cos(a), r * math.sin(a), s * h * .45)), (gorge * 1.6, h * .75, r * .16), P, CAOUTCHOUC, b=0.0, r=(m.to_3x3().to_4x4() @ rot('Z', math.degrees(a)) @ rot('X', 90)))
        return self

    def boule(self, c, r, couleur, matiere=MAT, sub=3, m=None, forme=None):
        r = (r, r, r) if not isinstance(r, (tuple, list)) else r
        bm = bmesh.new(); bmesh.ops.create_icosphere(bm, subdivisions=sub, radius=1.0)
        for v in bm.verts:
            k = forme(v.co) if forme else 1.0
            v.co = Vector((v.co.x * r[0] * k, v.co.y * r[1] * k, v.co.z * r[2] * k))
        bm.normal_update()
        return self.ajoute(bm, couleur, matiere, Matrix.Translation(Vector(c)) @ (m or Matrix.Identity(4)))

    def tube(self, pts, r, couleur, matiere=PEINTURE, seg=8, ferme=True):
        """Un tuyau qui suit des points ; r : rayon, ou un rayon par point."""
        pts = [Vector(p) for p in pts]; n = len(pts); bm = bmesh.new(); an = []; u0 = None
        for i, p in enumerate(pts):
            t = (pts[min(i + 1, n - 1)] - pts[max(i - 1, 0)]).normalized()
            if u0 is None:
                u0 = t.cross(Vector((0, 0, 1)) if abs(t.z) < 0.9 else Vector((1, 0, 0))).normalized()
            u = (u0 - t * u0.dot(t)).normalized(); u0 = u; w = t.cross(u)
            ri = r[i] if isinstance(r, (list, tuple)) else r
            an.append([bm.verts.new(p + (u * math.cos(TAU * k / seg) + w * math.sin(TAU * k / seg)) * ri) for k in range(seg)])
        for a, d in zip(an, an[1:]):
            for k in range(seg):
                bm.faces.new((a[k], a[(k + 1) % seg], d[(k + 1) % seg], d[k]))
        if ferme:
            bm.faces.new(an[0][::-1]); bm.faces.new(an[-1])
        bm.normal_update()
        return self.ajoute(bm, couleur, matiere)

    def barre(self, p0, p1, e, couleur, matiere=PEINTURE, b=0.0):
        """Une poutrelle carrée d'un point à un autre (treillis de la grue)."""
        p0, p1 = Vector(p0), Vector(p1); d = p1 - p0
        q = Vector((1, 0, 0)).rotation_difference(d.normalized()).to_matrix().to_4x4()
        if b: return self.boite((p0 + p1) / 2, (d.length, e, e), couleur, matiere, b=b, seg=1, r=q)
        bm = bmesh.new(); h = e / 2; L = d.length / 2           # quatre longues faces : les bouts sont noyés dans les nœuds
        a, z = ([bm.verts.new((x, y, w)) for y, w in ((-h, -h), (h, -h), (h, h), (-h, h))] for x in (-L, L))
        for k in range(4): bm.faces.new((a[k], z[k], z[(k + 1) % 4], a[(k + 1) % 4]))
        bmesh.ops.recalc_face_normals(bm, faces=bm.faces); bm.normal_update()
        if bm.faces[0].normal.z > 0: bmesh.ops.reverse_faces(bm, faces=bm.faces); bm.normal_update()
        return self.ajoute(bm, couleur, matiere, Matrix.Translation((p0 + p1) / 2) @ q)

    def texte(self, t, c, h, ep, couleur, matiere=PEINTURE, r=None):
        """Un mot en relief, debout, lu depuis -Y (la façade)."""
        cu = bpy.data.curves.new('t', 'FONT'); cu.body = t; cu.size = h; cu.extrude = ep; cu.align_x = 'CENTER'; cu.resolution_u = 3; cu.offset = h * 0.012
        ob = bpy.data.objects.new('t', cu); bpy.context.scene.collection.objects.link(ob)
        me = bpy.data.meshes.new_from_object(ob.evaluated_get(bpy.context.evaluated_depsgraph_get()))
        bm = bmesh.new(); bm.from_mesh(me); bm.normal_update()
        return self.ajoute(bm, couleur, matiere, Matrix.Translation(Vector(c)) @ (r or Matrix.Identity(4)) @ rot('X', 90))


# ---- l'export ---------------------------------------------------------------------------------------------------
def _hemisphere(n, k=36):
    rnd = random.Random(7); out = []
    for i in range(k):
        u, a = (i + .5) / k, TAU * i * 0.61803398875
        r = math.sqrt(u); out.append(Vector((r * math.cos(a), r * math.sin(a), math.sqrt(1 - u))))
    return out


DIRS = _hemisphere(0)


def _maillage(p, bvh, o, angle=50):
    """Sommets uniques, normales pondérées par la surface, ombre de contact, poussière."""
    V, seuil = p.v, math.cos(math.radians(angle))
    # soude les sommets confondus d'une même forme pour lisser les raccords
    N, A, autour = [], [], {}
    for i, f in enumerate(p.f):
        n = Vector()
        for j in range(1, len(f) - 1):
            n += (V[f[j]] - V[f[0]]).cross(V[f[j + 1]] - V[f[0]])
        A.append(n.length); N.append(n.normalized() if n.length > 1e-12 else Vector((0, 0, 1)))
        for v in f:
            autour.setdefault(v, []).append(i)
    uniq, pos, nor, col, idx, ao = {}, [], [], [], [], {}
    clair = {}                                           # lumière reçue par chaque sommet : un sommet que rien n'éclaire est enfoui
    zsol, jete = 0.0, 0
    for i, f in enumerate(p.f):
        if A[i] < 1e-10:
            continue
        ks, cs = [], []
        for j, v in enumerate(f):
            n = Vector()
            for g in autour[v]:
                if N[g].dot(N[i]) > seuil:
                    n += N[g] * A[g]
            n = n.normalized() if n.length > 1e-12 else N[i]
            c = p.c[i][j]
            k = (v, round(n.x, 2), round(n.y, 2), round(n.z, 2), round(c[0], 3), round(c[1], 3), round(c[2], 3), p.a[i])
            if k not in uniq:
                uniq[k] = len(pos)
                w = V[v] + o
                ka = (v, k[1], k[2], k[3])
                if ka not in ao:
                    q = Vector((0, 0, 1)).rotation_difference(n); t = 0.0; pris = 0
                    dep = w + n * 0.012
                    for d in DIRS:
                        e = q @ d
                        h = bvh.ray_cast(dep, e, p.m.ao)
                        if h[0] is not None:
                            t += 1 - h[3] / p.m.ao * .7; pris += h[3] < min(.35, p.m.ao * .2)
                        elif p.m.sol and e.z < 0 and dep.z > zsol and (dep.z - zsol) / -e.z < p.m.ao:
                            t += (1 - (dep.z - zsol) / -e.z / p.m.ao) * .8; pris += (dep.z - zsol) / -e.z < .1
                    ao[ka] = 1 - t / len(DIRS); clair[ka] = 1 - pris / len(DIRS)
                s = 1 - p.m.force * (1 - ao[ka]) if p.a[i] != LUEUR else 1.0
                c = [x * s for x in c]
                if p.m.sale and p.a[i] != LUEUR:       # la terre du chantier remonte sur le bas des engins
                    b = .5 + .5 * math.sin(w.x * 5.1 + math.sin(w.y * 7) * 2) * math.sin(w.z * 9 + w.y * 4)
                    k2 = max(0, 1 - w.z / p.m.sale) ** 1.4 * (.35 + .35 * b)
                    c = mel(c, hexa('#a57f52'), k2)
                pos.append(V[v]); nor.append(n); col.append((c[0], c[1], c[2], p.a[i] / 255))
            ks.append(uniq[k]); cs.append(clair[(v, k[1], k[2], k[3])])
        if max(cs) < .03: jete += 1; continue
        for j in range(1, len(ks) - 1):
            idx += [ks[0], ks[j], ks[j + 1]]
    garde = sorted(set(idx)); neuf = {a: b for b, a in enumerate(garde)}
    return [pos[i] for i in garde], [nor[i] for i in garde], [col[i] for i in garde], [neuf[i] for i in idx]


def exporte(nom, modeles):
    _noeuds = {}
    j = {'asset': {'version': '2.0', 'generator': 'atelier du grand chantier (Blender en Python)'}, 'scene': 0, 'scenes': [{'nodes': []}],
         'nodes': [], 'meshes': [], 'accessors': [], 'bufferViews': [], 'buffers': [],
         'materials': [{'name': 'tout', 'pbrMetallicRoughness': {'metallicFactor': 0, 'roughnessFactor': 0.8}}],
         'extensionsUsed': ['KHR_mesh_quantization'], 'extensionsRequired': ['KHR_mesh_quantization']}
    blob = bytearray(); total = 0

    def vue(data, cible, pas=None):
        while len(blob) % 4: blob.append(0)
        v = {'buffer': 0, 'byteOffset': len(blob), 'byteLength': len(data), 'target': cible}
        if pas: v['byteStride'] = pas
        blob.extend(data); j['bufferViews'].append(v); return len(j['bufferViews']) - 1

    for m in modeles:
        tris, vs = [], []
        for p in m.pieces:
            o, b = p.monde(), len(vs)
            vs += [v + o for v in p.v]; tris += [[b + i for i in f] for f in p.f]
        bvh = BVHTree.FromPolygons(vs, tris)
        rang, nt = {}, 0
        for p in m.pieces:
            no = {'name': p.nom}; rang[p] = len(j['nodes']); j['nodes'].append(no)
            if p.pos.length > 0: no['translation'] = [round(p.pos.x, 4), round(p.pos.z, 4), round(-p.pos.y, 4)]
            if p.parent: j['nodes'][rang[p.parent]].setdefault('children', []).append(rang[p])
            else: j['scenes'][0]['nodes'].append(rang[p])
            if p.comme: no.setdefault('children', []).append(len(j['nodes'])); j['nodes'].append(dict(_noeuds[p.comme], translation=[round(x * p.echelle, 5) for x in _noeuds[p.comme]['translation']], scale=[round(x * p.echelle, 6) for x in _noeuds[p.comme]['scale']])); continue
            if not p.f: continue
            pos, nor, col, idx = _maillage(p, bvh, p.monde())
            F = np.array([(v.x, v.z, -v.y) for v in pos], np.float64)      # positions sur 16 bits : le nœud « ~ » porte l'échelle
            ctr = (F.max(0) + F.min(0)) / 2; ech = round(float(np.abs(F - ctr).max()) + 1e-6, 6)
            P = np.zeros((len(F), 4), np.int16); P[:, :3] = np.round((F - ctr) / ech * 32767)
            Q = np.zeros((len(nor), 4), np.int8); Q[:, :3] = np.clip(np.round(np.array([(n.x, n.z, -n.y) for n in nor]) * 127), -127, 127)
            C = np.clip(np.round(np.array(col) * 255), 0, 255).astype(np.uint8)
            I = np.array(idx, np.uint16 if len(pos) < 65535 else np.uint32)
            k = len(j['accessors']); nt += len(I) // 3
            j['accessors'] += [
                {'bufferView': vue(P.tobytes(), 34962, 8), 'componentType': 5122, 'normalized': True, 'count': len(P), 'type': 'VEC3', 'min': P[:, :3].min(0).tolist(), 'max': P[:, :3].max(0).tolist()},
                {'bufferView': vue(Q.tobytes(), 34962, 4), 'componentType': 5120, 'normalized': True, 'count': len(P), 'type': 'VEC3'},
                {'bufferView': vue(C.tobytes(), 34962), 'componentType': 5121, 'normalized': True, 'count': len(P), 'type': 'VEC4'},
                {'bufferView': vue(I.tobytes(), 34963), 'componentType': 5123 if I.dtype == np.uint16 else 5125, 'count': len(I), 'type': 'SCALAR'}]
            _noeuds[p] = {'name': p.nom + '~', 'mesh': len(j['meshes']), 'translation': [round(float(x), 5) for x in ctr], 'scale': [ech] * 3}
            no.setdefault('children', []).append(len(j['nodes'])); j['nodes'].append(dict(_noeuds[p]))
            j['meshes'].append({'name': p.nom, 'primitives': [{'attributes': {'POSITION': k, 'NORMAL': k + 1, 'COLOR_0': k + 2}, 'indices': k + 3, 'material': 0}]})
        total += nt
        print('  %-14s %6d triangles, %d pièces' % (m.nom, nt, len(m.pieces)), flush=True)
    while len(blob) % 4: blob.append(0)
    j['buffers'] = [{'byteLength': len(blob)}]
    t = json.dumps(j, separators=(',', ':')).encode(); t += b' ' * (-len(t) % 4)
    os.makedirs(SORTIE, exist_ok=True); ch = os.path.join(SORTIE, nom + '.glb')
    with open(ch, 'wb') as f:
        f.write(struct.pack('<4sII', b'glTF', 2, 28 + len(t) + len(blob)) + struct.pack('<I4s', len(t), b'JSON') + t + struct.pack('<I4s', len(blob), b'BIN\0') + bytes(blob))
    print('%s.glb : %.0f ko, %d triangles' % (nom, os.path.getsize(ch) / 1024, total))
