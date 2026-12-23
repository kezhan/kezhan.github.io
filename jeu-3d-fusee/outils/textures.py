"""Les textures de la Terre, de ses nuages et de la Lune : python3 outils/textures.py   (pip install numpy pillow)
Les continents sont tracés à la main (longitude, latitude), assez juste pour reconnaître la Terre vue de l'espace.
Les mers de la Lune sont posées à leur vraie place sur la face visible ; les petits cratères sont tirés au hasard."""
import math
import os

import numpy as np
from PIL import Image, ImageDraw, ImageFilter

SORTIE = os.path.normpath(os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', 'textures'))
W, H = 2048, 1024

TERRES = [
    [(-168,66),(-162,70),(-150,71),(-135,69),(-125,70),(-110,68),(-95,69),(-88,68),(-82,70),(-78,73),(-72,70),(-65,66),(-62,60),(-65,58),(-60,55),(-56,52),(-60,47),(-66,44),(-70,42),(-74,40),(-76,35),(-81,31),(-80,26),(-82,25),(-83,29),(-88,30),(-94,29),(-97,27),(-97,22),(-94,18),(-90,19),(-87,21),(-87,16),(-83,15),(-83,10),(-79,9),(-78,7),(-81,7),(-85,10),(-88,13),(-94,16),(-100,17),(-105,20),(-106,23),(-110,24),(-113,30),(-110,23),(-113,27),(-117,33),(-121,35),(-124,40),(-124,47),(-128,51),(-134,57),(-140,60),(-148,60),(-153,58),(-160,55),(-164,55),(-158,59),(-165,61),(-166,65)],
    [(-120,72),(-110,75),(-95,80),(-75,83),(-62,82),(-70,76),(-80,73),(-90,72),(-105,71)],
    [(-80,73),(-68,70),(-62,66),(-68,62),(-78,65),(-85,70)],
    [(-45,60),(-42,62),(-35,66),(-22,70),(-20,76),(-18,80),(-30,83),(-45,83),(-60,82),(-68,79),(-58,75),(-54,70),(-52,65),(-49,61)],
    [(-78,7),(-72,12),(-62,10),(-52,5),(-50,0),(-44,-2),(-37,-5),(-35,-8),(-39,-15),(-41,-22),(-48,-26),(-53,-33),(-58,-38),(-62,-40),(-65,-45),(-68,-50),(-68,-54),(-72,-53),(-75,-48),(-73,-40),(-71,-30),(-70,-18),(-76,-14),(-81,-6),(-80,0),(-78,2)],
    [(-17,15),(-17,21),(-13,27),(-9,32),(-5,35.5),(3,37),(10,37),(11,33),(20,32),(25,32),(32,31),(34,27),(37,21),(39,15),(43,11),(51,12),(48,5),(42,-2),(39,-7),(40,-15),(35,-21),(35,-25),(32,-29),(26,-34),(19,-34),(17,-29),(12,-18),(13,-10),(9,-1),(9,4),(4,6),(-4,5),(-8,4),(-13,8),(-17,12)],
    [(44,-25),(47,-25),(50,-16),(49,-12),(46,-16),(43,-20)],
    [(-9,37),(-9,43),(-1,43.5),(-1,46),(-4.5,48),(1,50),(4,52),(8,54),(8,57),(10,57.5),(10.5,55),(13,54.3),(21,55),(21,57),(24,59.5),(30,60),(24,60.5),(21,61),(24,65),(22,65.5),(17,61),(18,59),(16,56.5),(13,55.5),(11,58.5),(6,58),(5,62),(12,66),(16,69),(25,71),(31,70),(41,67),(44,66),(40,65),(35,64),(38,64),(44,68),(54,68),(60,69),(68,69),(72,73),(80,73),(88,75),(100,77),(110,74),(125,73),(140,73),(150,71),(160,70),(170,69),(180,68),(180,65),(178,62),(170,60),(163,57),(162,54),(157,51),(156,57),(150,59),(142,59),(137,54),(140,49),(135,44),(130,42),(128,38),(126,35),(124,39),(121,39),(118,38),(122,37),(120,32),(122,29),(118,24),(112,22),(108,21),(106,19),(109,13),(105,9),(102,12),(100,8),(103,2),(101,3),(98,8),(98,16),(94,17),(91,22),(87,21),(80,15),(80,10),(77,8),(73,16),(72,21),(67,24),(62,25),(57,26),(56.5,27),(51,28),(48,30),(50,26.5),(51,24.5),(54,24.5),(56,26),(59,22),(55,17),(52,16),(45,13),(43,13),(39,20),(35,28),(34,31),(35,33),(36,36),(30,36),(27,37),(26,40),(29,41),(32,42),(36,41.5),(41,42),(37,45.5),(33,46),(29,45),(28,41.5),(23,40),(24,38),(22,36.5),(20,40),(19,42),(14,45),(12,44),(18,40),(16,38),(15.5,40),(12,42),(9,44),(6,43),(3,43),(3,41.5),(0,40),(-0.5,38),(-2,36.7),(-5,36)],
    [(-180,68),(-170,66),(-172,64),(-180,65)],
    [(-5,50),(1,51),(1.5,53),(-1,55),(-2,58),(-5,58.5),(-6,56),(-3,54),(-5,52)], [(-10,52),(-6,52),(-6,55),(-8,55.3),(-10,54)],
    [(-24,65.5),(-22,63.5),(-15,64),(-14,66),(-18,66.5),(-22,66.3)],
    [(130,31),(132,34),(136,34.5),(140,35.5),(141.5,39),(141.5,41.5),(145,43.5),(142,45.5),(140,42),(139.5,38.5),(136,36.5),(132,35),(130,33.5)],
    [(95,5.5),(98,4),(104,-2),(106,-6),(102,-5),(98,0)], [(105,-6.5),(110,-6.5),(114,-7.5),(114,-8.5),(108,-8),(105,-7)],
    [(109,1),(113,4),(117,7),(119,5),(118,1),(116,-4),(111,-3),(109,-1)], [(119,-5),(120,0),(124,1),(121,-1),(123,-4),(121,-5)],
    [(131,-1),(135,-3),(141,-2.5),(146,-5.5),(150,-10),(145,-8),(141,-9),(138,-8),(135,-4),(132,-3)],
    [(120,18),(122,18),(122,14),(126,9),(126,6),(122,7),(121,12),(120,14)], [(80,9.5),(82,7),(80.5,6),(79.8,8)], [(120.2,23),(121.5,25),(121.8,24),(120.8,22)],
    [(114,-22),(114,-26),(115,-34),(118,-35),(124,-33),(129,-31.5),(134,-32.5),(138,-35),(140,-38),(146,-39),(150,-37),(153,-31),(153,-25),(149,-21),(146,-19),(145,-15),(142.5,-11),(141,-16),(139,-17.5),(136,-15),(136,-12),(131,-12),(129,-15),(125,-14),(122,-17),(119,-20)],
    [(145,-41),(148,-41),(148,-43),(146,-43.5)], [(173,-35),(176,-37.5),(178,-38),(177,-39.5),(175.5,-41.5),(174,-39)], [(172.5,-40.7),(174,-41.8),(171,-44.5),(170,-46.3),(166.5,-46),(168,-44)],
    [(-85,22),(-80,23),(-75,20.5),(-77,20),(-82,22)], [(-74,19.8),(-69,19.6),(-68.5,18.3),(-74,18.2)],
    [(12,78),(20,80),(26,79),(18,77)], [(52,71),(57,74),(66,77),(60,75),(56,71)], [(142,46),(143,50),(143,54),(142,52)],
]
MERS = [  # creusées dans les terres
    [(-94,60),(-92,64),(-85,65),(-78,62),(-77,56),(-80,52),(-83,55),(-90,57)],
    [(47,45.5),(52,46.5),(54,41),(54,37),(50,37),(49,41)],
]
DESERTS = [(10,23,30,8.5,1), (47,23,10,8,1), (62,42,15,6,.8), (100,42,14,5,.8), (88,33,11,4,.6), (133,-25,14,8,.9), (20,-24,7,6,.7), (-110,31,8,7,.7), (-69,-23,3,10,.7), (-68,-44,4,8,.5), (55,31,8,5,.7)]
FORETS = [(-62,-5,14,9), (22,0,10,6), (110,0,16,8), (-90,16,6,4), (100,18,8,7)]


def bruit3(x, y, z, graine=0):
    xi, yi, zi = np.floor(x).astype(np.int64), np.floor(y).astype(np.int64), np.floor(z).astype(np.int64)
    u, v, w = x - xi, y - yi, z - zi
    u, v, w = u * u * (3 - 2 * u), v * v * (3 - 2 * v), w * w * (3 - 2 * w)
    def h(i, j, k):
        n = (i * 374761393 + j * 668265263 + k * 1274126177 + graine * 974711) & 0xffffffff
        n = ((n ^ (n >> 13)) * 1103515245) & 0xffffffff
        return ((n ^ (n >> 16)) & 0xffff) / 65535.0
    c = lambda a, b, t: a + (b - a) * t
    return c(c(c(h(xi, yi, zi), h(xi + 1, yi, zi), u), c(h(xi, yi + 1, zi), h(xi + 1, yi + 1, zi), u), v),
             c(c(h(xi, yi, zi + 1), h(xi + 1, yi, zi + 1), u), c(h(xi, yi + 1, zi + 1), h(xi + 1, yi + 1, zi + 1), u), v), w)


def fbm(P, f, octaves=5, graine=0):
    s, a, t = 0, 1, 0
    for o in range(octaves):
        s = s + a * bruit3(P[0] * f + 31.7, P[1] * f + 17.3, P[2] * f + 5.1, graine + o); t += a; a *= .5; f *= 2
    return s / t


def grille(w, h):
    lon = (np.arange(w) + .5) / w * 360 - 180
    lat = 90 - (np.arange(h) + .5) / h * 180
    LON, LAT = np.meshgrid(lon, lat)
    a, b = np.radians(LON), np.radians(LAT)
    return LON, LAT, (np.cos(b) * np.cos(a), np.cos(b) * np.sin(a), np.sin(b))


def px(lon, lat, w=W, h=H): return ((lon + 180) / 360 * w, (90 - lat) / 180 * h)
def C(h): return np.array([int(h[i:i + 2], 16) for i in (1, 3, 5)], float)
def mix(a, b, t): return a + (b - a) * t[..., None]
def ellipse(LON, LAT, e): return np.clip(1 - (((LON - e[0]) / e[2]) ** 2 + ((LAT - e[1]) / e[3]) ** 2), 0, 1)


def terre():
    im = Image.new('L', (W, H), 0); d = ImageDraw.Draw(im)
    for p in TERRES: d.polygon([px(*q) for q in p], fill=255)
    for p in MERS: d.polygon([px(*q) for q in p], fill=0)
    LON, LAT, P = grille(W, H)
    # un bord de côte moins raide : on déforme le masque avec du bruit
    flou = np.asarray(im.filter(ImageFilter.GaussianBlur(5)), float) / 255
    terre_ = (flou + (fbm(P, 22, 4, 3) - .5) * .5) > .5
    ant = LAT < (-71 + 4 * np.sin(np.radians(LON * 3)) + 3 * np.sin(np.radians(LON * 7 + 40)) + 9 * np.exp(-((LON + 62) / 7) ** 2) + (fbm(P, 12, 3, 9) - .5) * 6)
    terre_ |= ant
    n1, n2 = fbm(P, 6, 5, 1), fbm(P, 30, 4, 2)
    al = np.abs(LAT)
    vert = mix(np.broadcast_to(C('#4f8a3c'), (H, W, 3)), np.broadcast_to(C('#2f6f33'), (H, W, 3)), np.clip((n1 - .35) * 2.2, 0, 1))
    vert = mix(vert, np.broadcast_to(C('#8a9a52'), (H, W, 3)), np.clip((np.abs(al - 24) < 12) * (1 - np.abs(al - 24) / 12) * .7 * (n2 * .8 + .4), 0, 1))    # savanes, steppes
    foret = sum(ellipse(LON, LAT, (e[0], e[1], e[2], e[3])) for e in FORETS)
    vert = mix(vert, np.broadcast_to(C('#1f5f2c'), (H, W, 3)), np.clip(foret * 1.6, 0, 1) * .85)
    des = np.clip(sum(ellipse(LON, LAT, e) * e[4] for e in DESERTS) * 1.9 + (n2 - .5) * .35, 0, 1)
    sol = mix(vert, mix(np.broadcast_to(C('#d9b878'), (H, W, 3)), np.broadcast_to(C('#c89a5e'), (H, W, 3)), n1), des)
    taiga = np.clip((al - 50) / 10, 0, 1)
    sol = mix(sol, np.broadcast_to(C('#3e6a45'), (H, W, 3)), taiga * .8)
    toundra = np.clip((al - 62 + (n1 - .5) * 10) / 8, 0, 1) * (LAT > 0)
    sol = mix(sol, np.broadcast_to(C('#a9ab98'), (H, W, 3)), toundra * .8)
    neige = np.clip((al - 71 + (n2 - .5) * 8) / 5, 0, 1)
    groen = ellipse(LON, LAT, (-41, 73, 17, 12)) > .08
    neige = np.maximum(neige, groen * 1.0)
    neige = np.maximum(neige, ant * 1.0)
    sol = mix(sol, np.broadcast_to(C('#f4f7fa'), (H, W, 3)), neige)
    sol = sol * (.86 + .28 * n2)[..., None]                                             # un peu de relief
    cote = np.asarray(Image.fromarray((terre_ * 255).astype(np.uint8)).filter(ImageFilter.GaussianBlur(9)), float) / 255
    mer = mix(np.broadcast_to(C('#0a2a66'), (H, W, 3)), np.broadcast_to(C('#1c66b0'), (H, W, 3)), np.clip(cote * 2.2 + (n1 - .5) * .25, 0, 1))
    mer = mix(mer, np.broadcast_to(C('#1a4f96'), (H, W, 3)), np.clip(1 - al / 30, 0, 1) * .35)
    banquise = np.clip((LAT - 79 + (n2 - .5) * 10) / 4, 0, 1)
    mer = mix(mer, np.broadcast_to(C('#e8f0f6'), (H, W, 3)), banquise)
    img = np.where(terre_[..., None], sol, mer)
    out = Image.fromarray(np.clip(img, 0, 255).astype(np.uint8)).filter(ImageFilter.GaussianBlur(1.1)).resize((1536, 768), Image.LANCZOS)
    out.save(os.path.join(SORTIE, 'terre.jpg'), quality=86)
    # la brillance de la mer (la terre est mate)
    r = Image.fromarray(np.where(terre_, 235, 95).astype(np.uint8)).filter(ImageFilter.GaussianBlur(2)).resize((512, 256))
    r.save(os.path.join(SORTIE, 'terre-mat.jpg'), quality=80)


def nuages():
    w, h = 1024, 512
    LON, LAT, P = grille(w, h)
    Q = [P[i] + (fbm(P, 2.2, 3, 40 + i) - .5) * .55 for i in range(3)]                  # on tord l'espace : des volutes
    n = fbm(Q, 4.2, 6, 20)
    al = np.abs(LAT)
    bandes = .06 * np.exp(-((al - 6) / 7) ** 2) + .09 * np.exp(-((al - 52) / 13) ** 2) - .07 * np.exp(-((al - 25) / 9) ** 2)
    c = np.clip((n + bandes - .56) * 4.6, 0, 1) ** 1.2
    Image.fromarray((c * 255).astype(np.uint8)).save(os.path.join(SORTIE, 'nuages.jpg'), quality=82)


MERS_LUNE = [(-16, 33, 17, 13), (17, 28, 10, 9), (31, 9, 12, 9), (59, 17, 7, 6), (51, -8, 8, 9), (35, -15, 5, 5), (-17, -21, 10, 8), (-39, -24, 6, 6), (-57, 18, 16, 24), (1, 56, 26, 4), (-38, 2, 12, 9), (5, 12, 7, 5)]

def lune():
    w, h = 1024, 512
    LON, LAT, P = grille(w, h)
    n1, n2 = fbm(P, 5, 5, 60), fbm(P, 40, 4, 61)
    g = 168 + (n1 - .5) * 44 + (n2 - .5) * 26
    mers = np.clip(sum(ellipse(LON, LAT, e) for e in MERS_LUNE) * 2.4 + (fbm(P, 9, 4, 62) - .5) * 1.1, 0, 1)
    g = g - mers * (62 + (n2 - .5) * 16)
    rng = np.random.default_rng(7)
    x, y, z = P
    def cratere(lon, lat, r, clair=0.0):
        nonlocal g
        a, b = math.radians(lon), math.radians(lat)
        c = np.clip(math.cos(b) * math.cos(a) * x + math.cos(b) * math.sin(a) * y + math.sin(b) * z, -1, 1)
        d = np.degrees(np.arccos(c)) / r
        g = g + np.where(d < 1.25, np.where(d < .8, -11 * (1 - d * d * .9), 15 * np.exp(-((d - 1) / .16) ** 2)), 0)
        if clair:
            ang = np.arctan2(LAT - lat, (LON - lon) * math.cos(b))
            rayons = (np.sin(ang * 9 + 1) * .5 + .5) ** 3 * np.exp(-d / (9 * clair)) * (d > 1.1)
            g = g + rayons * 38 + np.exp(-d * d / 6) * 18
    for i in range(800):
        lat = math.degrees(math.asin(rng.uniform(-1, 1)))
        cratere(rng.uniform(-180, 180), lat, rng.uniform(.35, 1.12) ** 4 * 2.4 + .3)
    for lon, lat, r, cl in ((-11, -43, 2.6, 2.2), (-20, 10, 2.8, 1.2), (-38, 8, 1.4, .8), (-47, 24, 1.3, .7), (-9, -8, 4, 0), (-14, -58, 6, 0), (-1.8, -10, 3, 0)):
        cratere(lon, lat, r, cl)
    Image.fromarray(np.clip(g, 0, 255).astype(np.uint8)).filter(ImageFilter.GaussianBlur(.6)).save(os.path.join(SORTIE, 'lune.jpg'), quality=84)


if __name__ == '__main__':
    os.makedirs(SORTIE, exist_ok=True)
    terre(); nuages(); lune()
    for n in sorted(os.listdir(SORTIE)): print(n, os.path.getsize(os.path.join(SORTIE, n)) // 1024, 'ko')
