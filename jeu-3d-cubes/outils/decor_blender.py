# Le décor des « Cubes de l'architecte », modélisé dans Blender puis exporté en un seul GLB léger.
#
#   pip install bpy            (Blender en module Python ; essayé avec bpy 5.3)
#   python3 outils/decor_blender.py        (depuis jeu-3d-cubes/)  ->  modeles/decor.glb
#   ou bien : blender --background --python outils/decor_blender.py
# Budget à tenir (affiché à la fin) : pas plus de 21 520 triangles ni de 513 ko, les chiffres de la première version.
#
# Chaque objet de premier niveau porte un nom que monde.js retrouve (grue_mat, arbre_rond, obj_ballon...).
# Tout est posé au sol (z = 0 dans Blender, y = 0 dans three.js), centré sur l'origine, en mètres « cubes » :
# un cube du jeu mesure 1. Les couleurs sont des matières unies (pas de texture), les arêtes sont biseautées.
import bpy, bmesh, math, os
from math import radians as rad

bpy.ops.wm.read_factory_settings(use_empty=True)

MATS = {}
def mat(nom, rgb, rugosite=0.55, metal=0.0, emission=0.0):
    if nom in MATS: return MATS[nom]
    m = bpy.data.materials.new(nom); m.use_nodes = True
    b = m.node_tree.nodes['Principled BSDF']
    c = [((v / 255.0) ** 2.2) for v in rgb] + [1.0]          # couleurs données en sRGB
    b.inputs['Base Color'].default_value = c
    b.inputs['Roughness'].default_value = rugosite
    b.inputs['Metallic'].default_value = metal
    if emission:
        b.inputs['Emission Color'].default_value = c
        b.inputs['Emission Strength'].default_value = emission
    MATS[nom] = m; return m

JAUNE = mat('jaune', (247, 190, 40), .45); JAUNE_F = mat('jaune_fonce', (214, 150, 20), .5)
ROUGE = mat('rouge', (226, 72, 60), .45); BLEU = mat('bleu', (58, 134, 232), .45); VERT = mat('vert', (60, 176, 110), .5)
BLANC = mat('blanc', (250, 248, 240), .5); NOIR = mat('noir', (40, 44, 60), .5); GRIS = mat('gris', (150, 158, 172), .6)
ACIER = mat('acier', (200, 206, 216), .28, .9); OR = mat('or', (240, 196, 80), .3, .8)
BOIS = mat('bois', (150, 100, 62), .7); BOIS_C = mat('bois_clair', (222, 178, 120), .65)
FEUILLE = mat('feuille', (86, 180, 96), .8); FEUILLE_F = mat('feuille_fonce', (48, 140, 96), .8); SAPIN = mat('sapin', (36, 128, 100), .8)
PEAU = mat('peau', (244, 200, 160), .6); PEAU_B = mat('peau_brune', (170, 112, 78), .6)
ORANGE = mat('orange', (250, 140, 40), .5); ROSE = mat('rose', (244, 120, 160), .5); VIOLET = mat('violet', (140, 100, 220), .5)
SABLE = mat('sable', (232, 196, 128), .8); TOILE = mat('toile', (240, 110, 70), .7); VITRE = mat('vitre', (150, 214, 240), .15, .2)
LUMIERE = mat('lumiere', (255, 236, 170), .4, 0, 2.5); BETON = mat('beton', (206, 204, 198), .85)

def finir(o, m, biseau=0.0, lisse=True, angle=40):
    o.data.materials.append(m)
    bpy.context.view_layer.objects.active = o
    bpy.ops.object.transform_apply(location=False, rotation=True, scale=True)
    if biseau:
        mod = o.modifiers.new('biseau', 'BEVEL'); mod.width = biseau; mod.segments = 2; mod.limit_method = 'ANGLE'; mod.angle_limit = rad(35)
        bpy.ops.object.modifier_apply(modifier=mod.name)
    if lisse:
        o.data.shade_smooth()
        try: o.data.set_sharp_from_angle(angle=rad(angle))
        except Exception:                                   # anciennes versions de Blender
            try: o.data.use_auto_smooth = True; o.data.auto_smooth_angle = rad(angle)
            except Exception: pass
    if biseau and lisse:
        # normales pondérées par la surface : les grandes faces restent bien plates, seul le biseau s'arrondit
        # (sans cela, le lissage « gonfle » les faces des boîtes et on voit des dégradés sales)
        try:
            mod = o.modifiers.new('normales', 'WEIGHTED_NORMAL'); mod.keep_sharp = True; mod.weight = 100
            bpy.ops.object.modifier_apply(modifier=mod.name)
        except Exception: pass
    return o

def couper(o, garde):
    """Ne garde que les sommets pour lesquels garde(x, y, z) est vrai (coordonnées de l'objet, origine comprise)."""
    bm = bmesh.new(); bm.from_mesh(o.data); org = o.location
    bmesh.ops.delete(bm, geom=[v for v in bm.verts if not garde(v.co.x + org.x, v.co.y + org.y, v.co.z + org.z)], context='VERTS')
    bm.to_mesh(o.data); bm.free(); return o

def boite(m, pos, taille, rot=(0, 0, 0), biseau=0.04):
    bpy.ops.mesh.primitive_cube_add(size=1, location=pos, rotation=rot); o = bpy.context.object
    o.scale = taille; return finir(o, m, biseau)

def boule(m, pos, r, ech=(1, 1, 1), seg=20, ann=12):
    bpy.ops.mesh.primitive_uv_sphere_add(radius=r, location=pos, segments=seg, ring_count=ann); o = bpy.context.object
    o.scale = ech; return finir(o, m, angle=80)

def cyl(m, pos, r, h, rot=(0, 0, 0), seg=24, biseau=0.0, r2=None):
    if r2 is None: bpy.ops.mesh.primitive_cylinder_add(radius=r, depth=h, location=pos, rotation=rot, vertices=seg)
    else: bpy.ops.mesh.primitive_cone_add(radius1=r, radius2=r2, depth=h, location=pos, rotation=rot, vertices=seg)
    return finir(bpy.context.object, m, biseau, angle=50)

def cone(m, pos, r, h, seg=28, rot=(0, 0, 0)):
    bpy.ops.mesh.primitive_cone_add(radius1=r, radius2=0, depth=h, location=pos, rotation=rot, vertices=seg)
    return finir(bpy.context.object, m, angle=50)

def tore(m, pos, R, r, rot=(0, 0, 0), seg=24, petit=6):
    bpy.ops.mesh.primitive_torus_add(major_radius=R, minor_radius=r, location=pos, rotation=rot, major_segments=seg, minor_segments=petit)
    return finir(bpy.context.object, m, angle=80)

def objet(nom, pieces):
    """Réunit les pièces en un seul objet nommé, origine au centre du monde."""
    bpy.ops.object.select_all(action='DESELECT')
    for p in pieces: p.select_set(True)
    bpy.context.view_layer.objects.active = pieces[0]
    if len(pieces) > 1: bpy.ops.object.join()
    o = bpy.context.object; o.name = nom; o.data.name = nom
    bpy.context.scene.cursor.location = (0, 0, 0); bpy.ops.object.origin_set(type='ORIGIN_CURSOR')
    return o

# ───────────── la grue : un mât fixe, une flèche qui tourne autour de son origine ─────────────
H = 7.2
p = [boite(BETON, (0, 0, .2), (1.7, 1.7, .4), biseau=.06), boite(JAUNE_F, (0, 0, .55), (1.0, 1.0, .3))]
for sx in (-.3, .3):
    for sy in (-.3, .3): p.append(boite(JAUNE, (sx, sy, H / 2 + .3), (.11, .11, H - .6), biseau=0))
n = 9
for i in range(n):                       # le treillis : des barres en zigzag sur les quatre faces
    z = .9 + i * (H - 1.4) / n; s = 1 if i % 2 == 0 else -1; a = math.atan2((H - 1.4) / n, .6)
    p.append(boite(JAUNE, (0, -.3, z + .33), (.69, .06, .06), rot=(0, -s * a, 0), biseau=0))
    p.append(boite(JAUNE, (0, .3, z + .33), (.69, .06, .06), rot=(0, s * a, 0), biseau=0))
    p.append(boite(JAUNE, (-.3, 0, z + .33), (.06, .69, .06), rot=(s * a, 0, 0), biseau=0))
    p.append(boite(JAUNE, (.3, 0, z + .33), (.06, .69, .06), rot=(-s * a, 0, 0), biseau=0))
    p.append(boite(JAUNE_F, (0, 0, z), (.7, .7, .05), biseau=0))
p.append(cyl(GRIS, (0, 0, H + .05), .5, .22))
objet('grue_mat', p)

L = 6.2
p = [boite(JAUNE, (L / 2 - .9, 0, .55), (L + 1.8, .16, .14), biseau=0),          # la flèche (deux membrures)
     boite(JAUNE, (L / 2 - .2, 0, 1.0), (L + .4, .12, .1), biseau=0),
     boite(GRIS, (-2.2, 0, .3), (1.1, .8, .7), biseau=.08),                        # le contrepoids
     boite(JAUNE_F, (0, 0, .3), (.9, .9, .5), biseau=.05),
     boite(BLANC, (.55, -.62, .15), (.8, .6, .8), biseau=.1),                      # la cabine
     boite(VITRE, (.75, -.64, .25), (.5, .64, .42), biseau=.05),
     boite(JAUNE, (0, 0, 1.55), (.14, .14, 1.9), biseau=0),
     boite(NOIR, (-1.0, 0, 1.6), (2.2, .04, .04), rot=(0, rad(-33), 0), biseau=0),  # les haubans
     boite(NOIR, (2.2, 0, 1.75), (4.6, .04, .04), rot=(0, rad(18), 0), biseau=0)]
for i in range(11):
    x = .5 + i * (L - .6) / 10; s = 1 if i % 2 == 0 else -1
    p.append(boite(JAUNE, (x, 0, .78), (.6, .07, .06), rot=(0, s * rad(48), 0), biseau=0))
objet('grue_fleche', p)
# le chariot, son câble et son crochet : monde.js les fait glisser le long de la flèche
p = [boite(NOIR, (0, 0, .38), (.5, .3, .16), biseau=.03), cyl(NOIR, (0, 0, -1.0), .025, 2.6, seg=6),
     boite(ROUGE, (0, 0, -2.4), (.3, .22, .3), biseau=.05), tore(ACIER, (0, 0, -2.72), .16, .05, rot=(rad(90), 0, 0))]
objet('grue_crochet', p)

# ───────────── arbres, buisson, nuage ─────────────
objet('arbre_rond', [cyl(BOIS, (0, 0, .6), .2, 1.2, seg=10, r2=.1),                                                          # un tronc évasé
                     boule(FEUILLE, (0, 0, 1.8), .8, (1, 1, .92), 12, 8), boule(FEUILLE_F, (.52, .2, 1.38), .5, seg=10, ann=6),
                     boule(FEUILLE, (-.48, -.25, 1.45), .55, seg=10, ann=6), boule(FEUILLE_F, (-.1, .5, 1.5), .46, seg=10, ann=6),
                     boule(FEUILLE, (.2, -.48, 1.62), .44, seg=10, ann=6)])
objet('arbre_sapin', [cyl(BOIS, (0, 0, .35), .15, .7, seg=10), cone(SAPIN, (0, 0, 1.15), .95, 1.2, seg=12),
                      cone(SAPIN, (0, 0, 1.85), .72, 1.05, seg=12), cone(FEUILLE_F, (0, 0, 2.5), .48, .9, seg=12)])
objet('buisson', [boule(FEUILLE_F, (0, 0, .3), .42, (1, 1, .8), 12, 8), boule(FEUILLE, (.35, .1, .25), .3, seg=10, ann=7), boule(FEUILLE, (-.3, -.12, .22), .28, seg=10, ann=7)])
objet('nuage', [boule(BLANC, (0, 0, 0), 1.0, (1.3, 1, .7), 14, 9), boule(BLANC, (1.1, .1, -.1), .7, (1.2, 1, .75), 12, 8),
                boule(BLANC, (-1.1, -.1, -.15), .65, (1.2, 1, .75), 12, 8), boule(BLANC, (.3, 0, .45), .6, seg=12, ann=8)])

# ───────────── personnages : l'architecte et ses deux aides ─────────────
def perso(nom, habit, peau, casque, extra=None):
    p = [cyl(habit, (0, 0, .52), .27, .62, seg=16, biseau=.08, r2=.2), boule(peau, (0, 0, 1.08), .27, seg=18, ann=12),
         boule(casque, (0, 0, 1.19), .3, (1, 1, .72), 18, 10), cyl(casque, (0, -.08, 1.14), .36, .04, seg=18),
         boule(NOIR, (-.1, -.245, 1.1), .037, seg=8, ann=5), boule(NOIR, (.1, -.245, 1.1), .037, seg=8, ann=5),
         cyl(NOIR, (-.11, 0, .15), .085, .2, seg=10), cyl(NOIR, (.11, 0, .15), .085, .2, seg=10),
         boule(NOIR, (-.11, -.05, .06), .1, (1, 1.5, .6), 10, 6), boule(NOIR, (.11, -.05, .06), .1, (1, 1.5, .6), 10, 6),          # des chaussures
         couper(tore(NOIR, (0, -.243, 1.02), .075, .016, rot=(rad(90), 0, 0), seg=14, petit=5), lambda x, y, z: z < 1.012),   # un sourire
         boule(ROSE, (-.165, -.2, 1.0), .045, (1, .45, .8), 8, 5), boule(ROSE, (.165, -.2, 1.0), .045, (1, .45, .8), 8, 5),         # les joues
         cyl(BLANC, (0, -.005, .52), .245, .1, seg=16, r2=.235),                                                                      # une ceinture claire
         cyl(habit, (-.31, 0, .56), .07, .42, seg=8, rot=(0, rad(-18), 0)), cyl(habit, (.31, -.06, .64), .07, .42, seg=8, rot=(rad(50), rad(18), 0)),
         boule(peau, (-.38, 0, .36), .08, seg=8, ann=6), boule(peau, (.4, -.22, .78), .08, seg=8, ann=6)]
    if extra: p += extra()
    objet(nom, p)
perso('perso_architecte', BLEU, PEAU, JAUNE, lambda: [cyl(BLANC, (.4, -.3, .82), .06, .5, seg=10, rot=(0, rad(70), 0))])   # un plan roulé
perso('perso_aide_a', ORANGE, PEAU_B, BLANC, lambda: [boite(ROUGE, (.42, -.3, .84), (.24, .24, .24), biseau=.03)])           # un cube
perso('perso_aide_b', VERT, PEAU, ORANGE)

# ───────────── les objets du quotidien, deux par solide (hauteur voisine de 1,3) ─────────────
# boule
objet('obj_ballon', [boule(ROUGE, (0, 0, .62), .62, seg=28, ann=14), tore(BLANC, (0, 0, .62), .615, .035), tore(BLANC, (0, 0, .62), .615, .035, rot=(rad(90), 0, 0))])
objet('obj_orange', [boule(ORANGE, (0, 0, .58), .58, seg=28, ann=16), cyl(BOIS, (0, 0, 1.17), .035, .08, seg=8),
                     boule(FEUILLE, (.14, 0, 1.17), .14, (1, .5, .2), 10, 6)])
# cylindre
objet('obj_conserve', [cyl(ACIER, (0, 0, .6), .46, 1.2, seg=28, biseau=.02), cyl(ROUGE, (0, 0, .6), .472, .8, seg=28),
                       cyl(BLANC, (0, 0, .6), .478, .3, seg=28), tore(ACIER, (0, 0, 1.19), .455, .02), tore(ACIER, (0, 0, .02), .455, .02)])
objet('obj_tambour', [cyl(BLEU, (0, 0, .5), .6, .9, seg=28), cyl(BLANC, (0, 0, .96), .58, .04, seg=28),
                      tore(OR, (0, 0, .95), .6, .05), tore(OR, (0, 0, .06), .6, .05)]
      + [boite(BLANC, (.607 * math.cos(a), .607 * math.sin(a), .5), (.03, .05, .9), rot=(0, 0, a), biseau=0) for a in [i * math.tau / 8 for i in range(8)]])
# cône
objet('obj_chapeau', [cone(VIOLET, (0, 0, .7), .5, 1.4, seg=28), tore(JAUNE, (0, 0, .03), .5, .04),
                      cyl(JAUNE, (0, 0, .42), .385, .1, seg=28, r2=.35), cyl(ROSE, (0, 0, .78), .255, .1, seg=28, r2=.22)])
objet('obj_plot', [cone(ORANGE, (0, 0, .78), .42, 1.4, seg=28), cyl(BLANC, (0, 0, .62), .315, .22, seg=28, r2=.25),
                   cyl(ORANGE, (0, 0, .04), .56, .08, seg=28)])
# cube
def cadeau():
    p = [boite(ROUGE, (0, 0, .55), (1.1, 1.1, 1.1), biseau=.05), boite(JAUNE, (0, 0, .55), (1.12, .2, 1.12), biseau=0),
         boite(JAUNE, (0, 0, .55), (.2, 1.12, 1.12), biseau=0)]
    return p
objet('obj_cadeau', cadeau())
def de():
    p = [boite(BLANC, (0, 0, .55), (1.1, 1.1, 1.1), biseau=.1)]
    pts = {1: [(0, 0)], 2: [(-.27, -.27), (.27, .27)], 3: [(-.27, -.27), (0, 0), (.27, .27)], 4: [(-.27, -.27), (.27, .27), (-.27, .27), (.27, -.27)],
           5: [(-.27, -.27), (.27, .27), (-.27, .27), (.27, -.27), (0, 0)], 6: [(-.27, -.27), (.27, .27), (-.27, .27), (.27, -.27), (-.27, 0), (.27, 0)]}
    faces = [(1, lambda u, v: (u, v, 1.1), (1, 1, .25)), (6, lambda u, v: (u, v, 0), (1, 1, .25)), (2, lambda u, v: (u, -.55, .55 + v), (1, .25, 1)),
             (5, lambda u, v: (u, .55, .55 + v), (1, .25, 1)), (3, lambda u, v: (.55, u, .55 + v), (.25, 1, 1)), (4, lambda u, v: (-.55, u, .55 + v), (.25, 1, 1))]
    for nb, f, e in faces:
        for (u, v) in pts[nb]: p.append(boule(NOIR, f(u, v), .095, e, 8, 4))
    return p
objet('obj_de', de())
# pyramide
def pyramide(m, pos, c, h):
    bpy.ops.mesh.primitive_cone_add(radius1=c / math.sqrt(2), radius2=0, depth=h, location=pos, rotation=(0, 0, rad(45)), vertices=4)
    o = finir(bpy.context.object, m, lisse=False); return o
objet('obj_tente', [pyramide(TOILE, (0, 0, .65), 1.3, 1.3), boite(NOIR, (0, -.36, .3), (.34, .04, .64), rot=(rad(-27), 0, 0), biseau=0),
                    cyl(BOIS, (0, 0, 1.32), .03, .2, seg=6), boule(JAUNE, (0, 0, 1.44), .06, seg=8, ann=6)])
objet('obj_pyramide', [pyramide(SABLE, (0, 0, .6), 1.4, 1.2), boite(BOIS, (0, -.52, .14), (.22, .04, .3), rot=(rad(-30), 0, 0), biseau=0),
                       boite(SABLE, (0, 0, .02), (1.6, 1.6, .04), biseau=0)])

# ───────────── le mobilier de la ville ─────────────
objet('lampadaire', [cyl(NOIR, (0, 0, .09), .17, .18, seg=10, r2=.08), cyl(NOIR, (0, 0, 1.1), .04, 2.1, seg=8), cyl(NOIR, (0, 0, 2.1), .09, .06, seg=8, r2=.05),
                     boule(LUMIERE, (0, 0, 2.3), .2, seg=12, ann=8),
                     cyl(NOIR, (0, 0, 2.5), .22, .06, seg=10, r2=.05)])
objet('banc', [boite(BOIS_C, (0, 0, .32), (1.2, .4, .07), biseau=0), boite(BOIS_C, (0, .19, .58), (1.2, .06, .3), biseau=0),
               boite(NOIR, (-.48, 0, .15), (.07, .36, .3), biseau=0), boite(NOIR, (.48, 0, .15), (.07, .36, .3), biseau=0)])
def voiture(nom, m):
    p = [boite(m, (0, 0, .36), (1.7, .86, .4), biseau=.1), boite(m, (-.08, 0, .7), (.95, .78, .38), biseau=.12),
         boite(VITRE, (-.08, 0, .72), (.8, .8, .26), biseau=.04), boite(VITRE, (-.08, 0, .72), (.97, .6, .26), biseau=.04),
         boule(LUMIERE, (.85, -.25, .4), .07, seg=8, ann=6), boule(LUMIERE, (.85, .25, .4), .07, seg=8, ann=6)]
    p += [boite(GRIS, (.86, 0, .24), (.1, .84, .1), biseau=.03), boite(GRIS, (-.86, 0, .24), (.1, .84, .1), biseau=.03),           # les pare-chocs
          boite(ROUGE if m is not ROUGE else ORANGE, (-.855, -.3, .42), (.03, .16, .08), biseau=0), boite(ROUGE if m is not ROUGE else ORANGE, (-.855, .3, .42), (.03, .16, .08), biseau=0)]
    for x in (-.52, .52):
        for y in (-.42, .42):
            p.append(cyl(NOIR, (x, y, .2), .2, .14, rot=(rad(90), 0, 0), seg=14, biseau=.03))
            p.append(cyl(BLANC, (x, y * 1.02, .2), .1, .15, rot=(rad(90), 0, 0), seg=8))                                          # les enjoliveurs
    objet(nom, p)
voiture('voiture_a', ROUGE); voiture('voiture_b', JAUNE)
# le projecteur du défi des ombres : il éclaire vers +y (Blender), donc vers -z dans three.js
objet('projecteur', [cyl(NOIR, (0, 0, .7), .04, 1.4, seg=8), boite(NOIR, (0, 0, .04), (.7, .7, .08), biseau=.02),
                     cyl(JAUNE, (0, 0, 1.55), .3, .5, rot=(rad(-90), 0, 0), seg=18, r2=.2), cyl(LUMIERE, (0, .26, 1.55), .27, .03, rot=(rad(-90), 0, 0), seg=18)])
# toits et portes des bâtiments de la ville (une unité = un cube de bâtiment)
objet('toit', [pyramide(ROUGE, (0, 0, .3), 1.12, .6), boite(BLANC, (.25, .2, .42), (.16, .16, .4), biseau=.02)])
objet('porte', [boite(BOIS, (0, 0, .3), (.34, .06, .6), biseau=.02), boule(OR, (.1, -.04, .3), .035, seg=8, ann=6)])
objet('drapeau', [cyl(BLANC, (0, 0, .6), .03, 1.2, seg=6), boite(JAUNE, (.27, 0, 1.0), (.5, .03, .32), biseau=0), boule(OR, (0, 0, 1.22), .06, seg=8, ann=6)])

ici = os.path.dirname(os.path.abspath(__file__))
sortie = os.path.join(ici, '..', 'modeles', 'decor.glb')
bpy.ops.object.select_all(action='SELECT')
bpy.ops.export_scene.gltf(filepath=sortie, export_format='GLB', export_apply=True, export_yup=True, export_texcoords=False,
                          export_normals=True, export_materials='EXPORT', export_cameras=False, export_lights=False, export_animations=False)
tri = sum(len(o.data.loop_triangles) or (o.data.calc_loop_triangles() or len(o.data.loop_triangles)) for o in bpy.data.objects if o.type == 'MESH')
print('objets :', len(bpy.data.objects), '— triangles :', tri, '— poids :', os.path.getsize(sortie) // 1024, 'ko')
