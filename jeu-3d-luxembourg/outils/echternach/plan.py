"""The ground of Echternach seen from above, in flat colours, and where one may walk. x = east, z = south, metres.
    python3 plan.py out.png
The lines come from the map (donnees/echternach.json), the colours from the State's photo of 2025 (sol-vu.png, made by releve.py). The page adds the grain of stone, sand and grass."""
import json, math, os, sys
import numpy as np
from PIL import Image, ImageDraw, ImageFilter
from shapely.geometry import LineString, MultiLineString, Polygon, Point, box
from shapely.ops import unary_union
ICI = os.path.dirname(os.path.abspath(__file__)); LIEU = json.load(open(os.path.join(ICI, '../../donnees/echternach.json'), encoding='utf8'))
CADRE = (-235, -335, 250, 150); PPM = 7
C = dict(herbe='#8fb35f', champ='#b0bd70', dalle='#d9d0bf', cour='#cdc6b9', pave='#c3bcb1', route='#85878f', bord='#d6d2c8', sable='#e6cfa0', terre='#efe4c6', lit='#7f8f74', court='#cf6b4d', dur='#7fa394')
T_ = LIEU['terrains']; poly = lambda i: Polygon(T_[i]['p'], T_[i].get('trous') or []).buffer(0)
rue = lambda *c: [LineString(s['p']) for s in LIEU['chemins'] if s.get('c') in c and len(s['p']) > 1]
JARDIN = poly(56); PARC = poly(29); EAU = unary_union([Polygon(e['p']).buffer(0) for e in LIEU['eau']])
PLACE = unary_union([poly(12), poly(14), poly(15)]); COUR = Polygon([(-68, -67), (-62, -73), (-50, -78), (-37, -79), (3, -63), (-30, -10), (-52, -8), (-66, -22), (-68, -35), (-70, -52)])
ALLEES = unary_union([l.intersection(PARC.buffer(6)) for l in rue('footway', 'path', 'track', 'pedestrian', 'cycleway')]).buffer(1.5)
SABLE = unary_union([l.intersection(JARDIN) for l in rue('footway', 'path', 'pedestrian')]).buffer(1.35)
PELOUSES = [g for g in getattr(JARDIN.buffer(-2.2).difference(SABLE), 'geoms', []) if g.area > 60]
JEUX = poly(26)
# the part of the town that one walks through; no yard of the school, no garden of a house
VILLE = Polygon([(-212, 25), (-205, 112), (-130, 130), (-75, 122), (-5, 100), (40, 74), (100, 44), (125, 20), (205, -34), (232, -44), (249, -110), (249, -300), (-150, -272), (-150, -200), (-142, -140), (-122, -66), (-118, -40), (-105, 0), (-110, 22), (-150, 30)])
TOUR = MultiLineString([[(-118, -50), (-116, -57), (-92, -70), (-69.5, -85.6), (-35, -98), (-4, -144), (10, -172), (5, -190), (20, -195), (27, -196), (45, -205), (67, -214)], [(-101, 14), (-104, 2), (-114, -16), (-117, -34), (-118, -52)], [(-106, -82), (-103, -66)], [(-41, -104), (-36, -97)], [(-75, -14), (-60, -20)]])      # from the town to the abbey, and around it to the gardens and the park
MARCHE = unary_union([unary_union(rue('pedestrian', 'living_street', 'residential', 'secondary', 'primary', 'steps', 'footway', 'path', 'cycleway')).intersection(VILLE).buffer(2.6), PARC.difference(unary_union([poly(i) for i in (27, 28, 30, 31, 32, 34, 35, 36, 38)]).buffer(1)), poly(37).buffer(2)]).intersection(VILLE).difference(poly(24)).union(unary_union([PLACE, COUR, JARDIN, JEUX, TOUR.buffer(2.4)])).difference(EAU.buffer(1.2)).difference(poly(17))      # the school keeps its yards and its fields


def peindre(k=1.0):
    x0, z0, x1, z1 = CADRE; s = PPM * k; W, H = round((x1 - x0) * s), round((z1 - z0) * s)
    vu = Image.open(ICI + '/sol-vu.png').convert('P'); n = np.asarray(vu); px0, pz0 = x0 + 250, z0 + 300      # one dot a metre from (-250, -300)
    pad = np.zeros((z1 - z0, x1 - x0), np.uint8); a = n[max(0, pz0):490 - 0, px0:px0 + (x1 - x0)]; a = a[:(z1 - z0) - max(0, -pz0)]; pad[max(0, -pz0):max(0, -pz0) + len(a), :a.shape[1]] = a
    im = Image.new('RGB', (W, H), C['herbe']); gris = Image.fromarray(((pad == 2) | (pad == 3)).astype(np.uint8) * 255).resize((W, H), Image.BICUBIC).filter(ImageFilter.GaussianBlur(1.1 * s)).point(lambda v: 255 if v > 128 else 0); sab = Image.fromarray((pad == 1).astype(np.uint8) * 255).resize((W, H), Image.BICUBIC).filter(ImageFilter.GaussianBlur(1.1 * s)).point(lambda v: 255 if v > 128 else 0)
    im.paste(C['cour'], mask=gris); im.paste(C['cour'], mask=sab); D = ImageDraw.Draw(im); q = lambda l: [((x - x0) * s, (z - z0) * s) for x, z in l]
    def aplat(c, g):
        for p in getattr(g, 'geoms', [g]):
            if p.geom_type != 'Polygon' or p.is_empty: continue
            if p.interiors:
                m = Image.new('L', im.size, 0); d = ImageDraw.Draw(m); d.polygon(q(p.exterior.coords), fill=255); [d.polygon(q(h.coords), fill=0) for h in p.interiors]; im.paste(C.get(c, c), mask=m)
            else: D.polygon(q(p.exterior.coords), fill=C.get(c, c))
    bande = lambda l, w: unary_union(l).buffer(w / 2) if l else Polygon()
    for g in (PARC, poly(37), poly(67), poly(87)): aplat('herbe', g)
    route = bande(rue('secondary', 'primary'), 6.6).union(bande(rue('residential'), 4.6)).union(bande(rue('service'), 3.4)); aplat('bord', bande(rue('secondary', 'primary'), 10).union(bande(rue('residential'), 7.4)).difference(PARC.buffer(-3))); aplat('route', route)
    aplat('pave', bande(rue('living_street', 'pedestrian'), 6)); aplat('dalle', PLACE.buffer(1.5)); aplat('pave', COUR.buffer(1.5)); aplat('dalle', COUR.difference(COUR.buffer(-2.2)))
    aplat('dalle', bande([l for l in rue('footway', 'steps', 'path') if not PARC.buffer(4).intersects(l) and not JARDIN.intersects(l)], 2.2)); aplat('terre', ALLEES)
    aplat('sable', JARDIN.buffer(-.5)); [aplat('#86b354', g) for g in PELOUSES]; aplat('sable', JEUX)
    for i in (34, 35, 36, 38): aplat('court', poly(i))
    for i in (27, 28, 31): aplat('dur', poly(i))
    for i in (27, 28, 34, 36, 38): g = poly(i).buffer(-1.4); aplat('#f4efe4', g.boundary.buffer(.09))
    aplat('#7fa94f', poly(30)); aplat('lit', EAU.buffer(1.5)); return im, D, q


if __name__ == '__main__': peindre(.4)[0].save(sys.argv[1])
