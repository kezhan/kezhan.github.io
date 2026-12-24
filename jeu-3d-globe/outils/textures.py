#!/usr/bin/env python3
"""Le globe des explorateurs : fabrique les textures de la Terre et les contours des pays.

    python3 outils/textures.py <dossier avec terres.json et pays.json> [dossier du jeu]

Les côtes et les frontières viennent de Natural Earth (domaine public), sorties par extraire.js.
Tout le reste est dessiné ici : le relief (chaînes de montagnes tracées à la main), les couleurs
des milieux (déserts, forêts, glaces), les nuages, les lumières des villes et la carte « qui est où »
(continents et océans) que le jeu lit pour savoir ce que l'enfant a touché.
"""
import json, math, os, sys
import numpy as np
from PIL import Image, ImageDraw
from scipy import ndimage as ndi

SRC = sys.argv[1]
JEU = sys.argv[2] if len(sys.argv) > 2 else os.path.join(os.path.dirname(os.path.abspath(__file__)), '..')
TEX = os.path.join(JEU, 'textures')
os.makedirs(TEX, exist_ok=True)
W, H = 2048, 1024
rng = np.random.default_rng(7)

# ---------------------------------------------------------------- outils
def grille(w, h):
    lon = (np.arange(w) + 0.5) / w * 360 - 180
    lat = 90 - (np.arange(h) + 0.5) / h * 180
    return np.meshgrid(lon, lat)

def flou(a, s):
    """Flou gaussien qui se referme en longitude (la carte est un cylindre)."""
    return ndi.gaussian_filter(a, sigma=s, mode=('nearest', 'wrap'))

def lisse(a, b, x):
    t = np.clip((x - a) / (b - a), 0, 1)
    return t * t * (3 - 2 * t)

def _hasard(xi, yi, zi, graine):
    h = (xi.astype(np.uint64) * np.uint64(374761393) + yi.astype(np.uint64) * np.uint64(668265263)
         + zi.astype(np.uint64) * np.uint64(2246822519) + np.uint64(graine * 3266489917 % (1 << 32))) & np.uint64(0xffffffff)
    h = ((h ^ (h >> np.uint64(13))) * np.uint64(1274126177)) & np.uint64(0xffffffff)
    h = h ^ (h >> np.uint64(16))
    return (h & np.uint64(0xffff)).astype(np.float32) / 65535.0

def bruit3(x, y, z, graine):
    x = x + 1000.0; y = y + 1000.0; z = z + 1000.0
    xi, yi, zi = np.floor(x).astype(np.int64), np.floor(y).astype(np.int64), np.floor(z).astype(np.int64)
    fx, fy, fz = x - xi, y - yi, z - zi
    fx, fy, fz = fx * fx * (3 - 2 * fx), fy * fy * (3 - 2 * fy), fz * fz * (3 - 2 * fz)
    r = 0
    for dx in (0, 1):
        for dy in (0, 1):
            for dz in (0, 1):
                p = (fx if dx else 1 - fx) * (fy if dy else 1 - fy) * (fz if dz else 1 - fz)
                r = r + p * _hasard(xi + dx, yi + dy, zi + dz, graine)
    return r

def fbm(P, freq, octaves, graine, gain=0.5):
    """Bruit en nuage sur la sphère : pas de couture, pas de pincement aux pôles."""
    x, y, z = P
    s, amp, tot = 0, 1.0, 0
    for o in range(octaves):
        s = s + amp * bruit3(x * freq, y * freq, z * freq, graine + o * 17)
        tot += amp; amp *= gain; freq *= 2.03
    return s / tot

def sphere(w, h):
    lon, lat = grille(w, h)
    la, lo = np.radians(lat), np.radians(lon)
    return (np.cos(la) * np.cos(lo)).astype(np.float32), np.sin(la).astype(np.float32), (np.cos(la) * np.sin(lo)).astype(np.float32)

def taches(lat, lon, liste):
    """Somme de taches douces (lat, lon, demi-hauteur, demi-largeur, force)."""
    r = np.zeros(lat.shape, np.float32)
    for la, lo, rla, rlo, f in liste:
        d = ((lat - la) / rla) ** 2 + ((((lon - lo) + 180) % 360 - 180) / rlo) ** 2
        r = np.maximum(r, f * np.exp(-d * 1.1))
    return r

# ---------------------------------------------------------------- les terres (Natural Earth)
def masque_terres(w, h):
    polys = json.load(open(os.path.join(SRC, 'terres.json')))
    im = Image.new('L', (w, h), 0); d = ImageDraw.Draw(im)
    def deroule(a):
        """Un anneau qui passe la ligne de changement de date saute de -180 à 180 : on le remet d'un seul tenant."""
        r, dec = [list(a[0])], 0
        for i in range(1, len(a)):
            saut = a[i][0] - a[i - 1][0]
            if saut > 180: dec -= 360
            elif saut < -180: dec += 360
            r.append([a[i][0] + dec, a[i][1]])
        return r
    def trace(a, ton):
        a = deroule(a)
        # la côte de l'Antarctique fait le tour du monde : on la referme par le pôle Sud, qui est sur la terre ferme
        if min(q[1] for q in a) < -80 and abs(a[-1][0] - a[0][0]) > 359: a += [[a[-1][0], -90], [a[0][0], -90]]
        xs = [q[0] for q in a]
        for dec in ((0,) if min(xs) >= -180 and max(xs) <= 180 else (-360, 0, 360)):
            d.polygon([((q[0] + dec + 180) / 360 * w, (90 - q[1]) / 180 * h) for q in a], fill=ton)
    polys.sort(key=lambda p: -len(p[0]))
    for p in polys:
        trace(p[0], 255)
        for trou in p[1:]:
            if len(trou) > 2: trace(trou, 0)
    return im

print('terres…')
grand = masque_terres(W * 4, H * 4)
terre = np.asarray(grand.resize((W, H), Image.BOX), np.float32) / 255.0
LON, LAT = grille(W, H)
ALAT = np.abs(LAT)
P = sphere(W, H)

# ---------------------------------------------------------------- les fleuves (tracés à la main, à grands traits)
FLEUVES = {
    'nil': [(0.4, 33.2), (1.5, 32.9), (2.3, 31.4), (4.85, 31.6), (7.5, 30.5), (9.5, 31.65), (15.6, 32.5), (17.7, 34.0), (19.5, 33.3),
            (18.5, 31.8), (19.2, 30.5), (21.8, 31.3), (24.1, 32.9), (25.7, 32.6), (26.15, 32.7), (27.2, 31.2), (30.05, 31.25), (31.4, 31.0)],
    'amazone': [(-15.5, -71.7), (-10.7, -73.7), (-8.4, -74.5), (-4.5, -73.5), (-3.75, -73.25), (-4.2, -69.9), (-3.35, -64.7), (-3.1, -60.0),
                (-2.45, -54.7), (-1.5, -52.5), (-0.2, -50.4)],
    'mississippi': [(47.2, -95.2), (44.98, -93.27), (41.5, -90.6), (38.63, -90.2), (35.15, -90.05), (32.35, -90.9), (30.45, -91.2),
                    (29.95, -90.07), (29.15, -89.25)],
    'yangzi': [(33.5, 91.2), (31.6, 97.2), (26.9, 100.0), (26.6, 101.8), (28.75, 104.6), (29.56, 106.55), (30.7, 111.3), (30.6, 114.3),
               (32.05, 118.8), (31.4, 121.8)],
}

# ---------------------------------------------------------------- le relief
# (hauteur 0..1, largeur en degrés, points lat/lon)
CHAINES = [
    (1.00, 3.2, [(35.5, 74), (32.5, 77.5), (30.5, 80), (28.6, 84), (27.9, 87), (27.8, 90), (28.3, 93), (29.3, 95.5)]),          # Himalaya
    (0.80, 2.2, [(36.2, 72), (36, 76), (35.5, 79)]),                                                                             # Karakoram
    (0.70, 2.0, [(35.2, 69), (36.8, 71.5), (38.5, 73.5)]),                                                                       # Hindou Kouch, Pamir
    (0.62, 2.2, [(41.5, 71), (42, 78), (42.6, 82), (43.2, 87), (43, 93)]),                                                       # Tian Shan
    (0.60, 1.8, [(36.5, 78), (36, 84), (36, 90), (35.3, 96), (34.5, 100)]),                                                      # Kunlun
    (0.50, 2.0, [(50, 86), (48.5, 89), (47, 92), (45.3, 97)]),                                                                   # Altaï
    (0.42, 2.0, [(52, 96), (51.5, 100), (53.5, 108), (56, 112)]),                                                                # Saïan, Baïkal
    (0.40, 2.4, [(64, 129), (67, 129), (68, 134), (65, 141), (63, 147), (61.5, 152)]),                                           # Sibérie orientale
    (0.42, 1.4, [(52, 157.5), (55, 159.3), (57.5, 160.7)]),                                                                      # Kamtchatka
    (0.40, 1.2, [(35.3, 137.5), (36.6, 137.8), (38.5, 140)]),                                                                    # Alpes japonaises
    (0.50, 2.0, [(37.5, 44.5), (35, 46.5), (33, 48.5), (30.5, 51.5), (28.5, 55)]),                                               # Zagros
    (0.45, 1.5, [(36.5, 50), (36, 53), (36.8, 56.5)]),                                                                           # Elbourz
    (0.62, 1.4, [(43.6, 40.2), (43, 43), (42.4, 45.5), (41.3, 47.8)]),                                                           # Caucase
    (0.40, 2.6, [(39.5, 29), (39, 34), (39.3, 39), (39, 43)]),                                                                   # Anatolie
    (0.26, 1.5, [(51.5, 58), (55, 59.3), (60, 59.3), (64.5, 60), (67.5, 65)]),                                                   # Oural
    (0.62, 1.7, [(44.1, 7.1), (45.2, 6.6), (46, 7.6), (46.6, 10), (47.1, 12.5), (47.3, 14.5)]),                                  # Alpes
    (0.42, 1.0, [(42.9, -1.2), (42.6, 0.7), (42.4, 2.3)]),                                                                       # Pyrénées
    (0.34, 1.3, [(49.3, 19.5), (48.6, 23.5), (47, 25.3), (45.6, 25.3), (45.3, 23)]),                                             # Carpates
    (0.30, 1.0, [(44.5, 9), (43, 12.3), (41.8, 14), (40, 16)]),                                                                  # Apennins
    (0.30, 1.2, [(44, 17), (42.5, 19.7), (40.5, 21), (38.5, 22)]),                                                               # Balkans
    (0.36, 1.6, [(59.3, 7), (61.5, 8.5), (63.5, 11.5), (66, 14.7), (68.3, 18.3)]),                                               # Scandinavie
    (0.50, 1.6, [(30.5, -9), (31.5, -6.5), (33, -4), (34.5, -1), (35.6, 4), (36, 8.5)]),                                         # Atlas
    (0.52, 3.0, [(13.5, 38.5), (11, 38.8), (8.5, 38.8), (6.5, 38)]),                                                             # hauts plateaux d'Éthiopie
    (0.60, 0.9, [(-3.07, 37.35), (-3.0, 37.4)]),                                                                                 # Kilimandjaro
    (0.50, 0.8, [(-0.15, 37.3), (-0.1, 37.35)]),                                                                                 # mont Kenya
    (0.36, 1.6, [(1, 30), (-2.5, 29.3), (-6, 29.7), (-10, 34)]),                                                                 # Rift
    (0.40, 1.6, [(-25, 30.6), (-28, 29.6), (-30, 28.8), (-31.5, 27.2), (-32.5, 24.5)]),                                          # Drakensberg
    (0.30, 1.5, [(23.3, 5.6), (23.8, 6.2)]),                                                                                     # Hoggar
    (0.30, 1.5, [(20.8, 17.8), (21.2, 18.4)]),                                                                                   # Tibesti
    (0.30, 1.2, [(-17, 47), (-20, 47), (-23, 46.7)]),                                                                            # Madagascar
    (0.42, 1.5, [(27, 35.5), (21, 40.5), (17, 43.3), (14.5, 44.2)]),                                                             # Hedjaz, Yémen
    (0.30, 1.0, [(19.5, 73.6), (15, 74.5), (11, 76.7), (9, 77.2)]),                                                              # Ghâts occidentaux
    (0.38, 1.6, [(26, 98.5), (22, 100.5), (18, 99)]),                                                                            # Indochine
    (0.52, 1.6, [(-4, 137), (-4.6, 140), (-5.6, 143.5), (-7, 146.5)]),                                                           # Nouvelle-Guinée
    (0.32, 1.0, [(4.5, 96.5), (0.5, 100), (-3, 102.2), (-5, 104.3)]),                                                            # Sumatra
    (0.30, 1.3, [(-17, 145.4), (-22, 148), (-27, 151.5), (-31, 151.7), (-34.5, 150), (-36.6, 148.3)]),                           # cordillère australienne
    (0.52, 1.0, [(-45.5, 167.8), (-43.6, 170.3), (-42, 172.5)]),                                                                 # Alpes néo-zélandaises
    (0.85, 2.1, [(10.5, -73), (7, -73.3), (4.5, -74.5), (1, -77.5), (-2, -78.6), (-6, -78.7), (-9.5, -77.3), (-13, -74.5),      # Andes
                 (-15.5, -71.5), (-17.5, -68.8), (-20.5, -68), (-24, -67.7), (-28, -68.7), (-32.6, -70), (-36, -70.5),
                 (-40, -71.5), (-44, -72), (-48, -73.3), (-51.5, -73.2)]),
    (0.60, 3.0, [(-16, -68.5), (-19, -67.3), (-22, -66.8)]),                                                                     # Altiplano
    (0.36, 1.3, [(18.5, -98.5), (19.2, -97)]),                                                                                   # volcans du Mexique
    (0.42, 1.5, [(30.5, -108), (27, -107), (23.5, -105), (20.5, -103.3)]),                                                       # Sierra Madre occidentale
    (0.36, 1.3, [(27, -101), (23.5, -99.7), (20, -98)]),                                                                         # Sierra Madre orientale
    (0.30, 1.0, [(17, -96.5), (15.5, -92), (14.5, -90), (13.5, -86.5), (10, -84)]),                                              # Amérique centrale
    (0.62, 2.6, [(60, -128), (56, -124), (53, -119), (50.5, -116.3), (47.5, -114), (44.5, -110.7), (41, -107.2), (39, -106.2),  # Rocheuses
                 (36.5, -105.6)]),
    (0.55, 2.0, [(63.2, -151), (62.5, -146), (61, -141.5), (59.5, -137.5), (57.5, -132)]),                                       # Alaska, Saint-Élie
    (0.34, 1.5, [(68.2, -160), (68.3, -152), (68.6, -145), (68, -139)]),                                                         # chaîne de Brooks
    (0.48, 1.2, [(49, -121.3), (46.5, -121.7), (44, -121.8), (41.2, -122.2), (39, -120.3), (36.6, -118.4)]),                     # Cascades, Sierra Nevada
    (0.24, 1.3, [(34.5, -84.3), (36.5, -82), (38.5, -79.8), (41, -77), (43.5, -73), (45, -70.8)]),                               # Appalaches
    (0.22, 2.4, [(-14, -42), (-18.5, -43.7), (-22.3, -44.7), (-26, -49.8)]),                                                     # plateau du Brésil
    (0.22, 2.0, [(5.5, -61.5), (4.5, -64), (3.5, -65.5)]),                                                                       # plateau des Guyanes
    (0.50, 2.4, [(-71.5, 163), (-76, 160), (-80.5, 158), (-84, 172), (-84.6, 180)]),                                             # monts Transantarctiques,
    (0.50, 2.4, [(-84.6, -180), (-85.5, -160), (-85, -130)]),                                                                    # coupés à la ligne de changement de date
    (0.50, 1.6, [(-64.5, -60.5), (-68, -65.5), (-71.5, -64.5), (-75, -64), (-78.5, -85.5)]),                                     # péninsule Antarctique, Ellsworth
    (0.32, 1.2, [(64.2, -19), (64.7, -17)]),                                                                                     # Islande
    (0.30, 1.1, [(56.8, -5), (57.2, -4)]),                                                                                       # Écosse
]
PLATEAUX = [(33, 88, 3.6, 11, 0.62), (47, 100, 3, 8, 0.2), (33, 60, 4, 7, 0.2), (-80, 60, 9, 70, 0.42), (-80, -110, 6, 35, 0.3),
            (-10, 28, 12, 8, 0.12), (38, -111, 4, 5, 0.26), (20.5, -100.5, 2.5, 4, 0.26)]

print('relief…')
ppd = W / 360.0
couches = np.zeros((H, W), np.float32)
for haut, large, pts in CHAINES:
    im = Image.new('L', (W, H), 0); d = ImageDraw.Draw(im)
    xy = [((lo + 180) * ppd, (90 - la) * ppd) for la, lo in pts]
    latm = sum(p[0] for p in pts) / len(pts)
    ep = max(2, int(round(large * ppd * 0.8)))
    d.line(xy, fill=255, width=ep, joint='curve')
    for x, y in xy: d.ellipse((x - ep / 2, y - ep / 2, x + ep / 2, y + ep / 2), fill=255)
    a = np.asarray(im, np.float32) / 255.0
    # vers les pôles la carte s'étire en longitude : le flou aussi
    a = ndi.gaussian_filter(a, sigma=(large * ppd * 0.42, large * ppd * 0.42 / max(0.25, math.cos(math.radians(latm)))), mode=('nearest', 'wrap'))
    a = a / max(a.max(), 1e-6)
    couches = np.maximum(couches, a * haut)
cretes = (1 - np.abs(2 * fbm(P, 30, 5, 3) - 1)) ** 1.5                         # des arêtes plutôt que des bosses
detail = fbm(P, 9, 5, 11)
montagne = couches * (0.45 + 0.85 * cretes)
plateau = taches(LAT, LON, PLATEAUX)
terre_douce = np.clip(flou(terre, 1.3), 0, 1)
bord = np.clip(flou(terre, 5.0), 0, 1)                                # 0 en mer, 1 loin dans les terres
groenland = ((LAT > 59) & (LON > -74) & (LON < -11) & ~((LAT < 67.5) & (LON > -26)) & ~((LON < -60) & (LAT < 75.5))).astype(np.float32)
calotte = flou(groenland * lisse(0.72, 0.97, bord), 3.0)              # la glace couvre l'intérieur, pas les côtes
plateau = plateau + 0.5 * flou(groenland * lisse(0.6, 1.0, flou(terre, 12.0)), 6.0)
plaine = 0.16 + 0.10 * detail + 0.10 * lisse(0.6, 1.0, bord)
relief = (plaine + montagne + plateau * (0.85 + 0.3 * detail)) * lisse(0.05, 0.75, terre_douce)
relief = np.clip(relief, 0, 1)
relief[terre_douce < 0.05] = 0
Image.fromarray((relief * 255).astype(np.uint8)).resize((1024, 512), Image.LANCZOS).save(os.path.join(TEX, 'relief.png'), optimize=True)

# ---------------------------------------------------------------- les couleurs
print('couleurs…')
def c(r, g, b): return np.array([r, g, b], np.float32) / 255.0
def mel(a, b, t): return a + (b - a) * t[..., None]

DESERTS = [(23, 12, 7, 26, 1), (22, -6, 6.5, 10, 1), (24.5, 28, 6.5, 7, 1), (19, 30, 4, 5, .9), (23, 46, 8, 8, 1), (30, 40, 4, 5, .8), (31, 57, 5, 7, .85),
           (27, 70.5, 3, 3, .8), (41, 61, 4, 8, .85), (39, 83, 3, 7, 1), (42.5, 104, 3.5, 10, .95), (-24, 19.5, 6, 5.5, .85), (-22, 14.5, 7, 1.6, 1),
           (8, 47, 5, 4, .6), (-25, 130, 6.5, 13, 1), (-27, 121, 5, 6, .8), (-22, -69.3, 7, 1.5, 1), (-12, -77.3, 5, 1.0, .7), (-44, -68.5, 6, 2.5, .6),
           (31.5, -111, 4.5, 5.5, .9), (39.5, -116, 3, 3.5, .6), (27, -103, 3.5, 3, .6), (15.5, 2, 2, 22, .45), (44.5, 63, 3, 12, .5)]
FORETS = [(-4, -63, 8, 12, 1), (-2, -53, 5, 5, .8), (4, -57, 3, 5, .8), (0, 21, 5.5, 9, 1), (6, -6, 2, 6, .7), (5, 9.5, 2.5, 3, .7), (0, 113, 4.5, 6, 1),
           (0.5, 101.5, 4.5, 3.5, .9), (-5, 141, 3.5, 7, 1), (12, 123, 6, 3, .7), (15, 104, 6, 4.5, .55), (21, 97, 5, 3, .6), (13, -86, 4.5, 5, .7),
           (-18, 48.8, 6, 1.3, .7), (10, 77, 3, 1.5, .5), (24, 91, 2.5, 3, .6), (-22, -46.5, 4, 3, .4), (6, -74, 5, 3.5, .7), (-41, -73, 5, 1.2, .5)]

vert = c(98, 156, 70); vert2 = c(124, 170, 78); savane = c(176, 172, 86); jungle = c(34, 112, 56); sable = c(232, 200, 128); ocre = c(214, 160, 100)
taiga = c(52, 104, 72); toundra = c(152, 156, 120); roche = c(150, 128, 104); neige = c(246, 250, 255)
b1 = fbm(P, 5, 5, 21); b2 = fbm(P, 40, 4, 33)
col = mel(vert, vert2, lisse(0.35, 0.65, b1))
col = mel(col, savane, lisse(30, 12, ALAT) * (0.55 + 0.5 * b1) * 0.9)
foret = np.clip(taches(LAT, LON, FORETS) * (0.75 + 0.6 * b1), 0, 1)
col = mel(col, jungle, lisse(0.25, 0.7, foret))
nord = LAT > 0
t_taiga = lisse(46, 55, LAT + 6 * (b1 - 0.5)) * (1 - lisse(63, 69, LAT + 5 * (b1 - 0.5)))
col = mel(col, taiga, t_taiga * 0.9)
t_toundra = lisse(62, 69, LAT + 5 * (b1 - 0.5))
col = mel(col, toundra, t_toundra)
desert = np.clip(taches(LAT, LON, DESERTS) * (0.8 + 0.5 * b1), 0, 1)
t_des = lisse(0.28, 0.62, desert)
col = mel(col, mel(sable, ocre, lisse(0.4, 0.7, fbm(P, 12, 4, 44))), t_des)
alt = montagne + plateau * 0.8
col = mel(col, roche, lisse(0.22, 0.5, alt) * 0.8)
ligne_neige = 0.92 - 0.5 * lisse(20, 68, ALAT)
col = mel(col, neige, lisse(ligne_neige, ligne_neige + 0.16, alt + 0.12 * (b2 - 0.5)))
# les calottes : l'Antarctique, le Groenland, les îles du grand Nord
glace_terre = np.maximum(lisse(-60, -62, LAT).astype(np.float32),
                         np.maximum(lisse(0.25, 0.6, calotte),
                                    lisse(74.5, 78, LAT + 4 * (b1 - 0.5))))
col = mel(col, neige * (0.93 + 0.07 * b2[..., None]), glace_terre)
col = col * (0.9 + 0.2 * b2[..., None])

# la mer : claire près des côtes et sous les tropiques, profonde au large
large_ = flou(terre, 9.0)
profond = c(14, 58, 132); moyen = c(24, 92, 168); cote = c(70, 176, 206); froid = c(30, 70, 120)
m1 = fbm(P, 4, 4, 55)
mer = mel(profond, moyen, lisse(0.3, 0.7, m1) * 0.6 + 0.25 * lisse(40, 0, ALAT))
mer = mel(mer, froid, lisse(50, 75, ALAT) * 0.7)
mer = mel(mer, cote, lisse(0.03, 0.45, large_) * (0.55 + 0.45 * lisse(45, 10, ALAT)))
plaques = 0.72 + 0.28 * lisse(0.42, 0.5, fbm(P, 60, 3, 91))               # la banquise est faite de plaques
banquise = np.maximum(lisse(74, 80, LAT + 10 * (b1 - 0.5) + 3 * (b2 - 0.5)), 0.85 * lisse(-64.5, -68, LAT + 7 * (b1 - 0.5))) * plaques
mer = mel(mer, c(214, 234, 248), banquise)

# les quatre grands fleuves, en trait fin
imf = Image.new('L', (W * 2, H * 2), 0); df = ImageDraw.Draw(imf)
for pts in FLEUVES.values():
    df.line([((lo + 180) * ppd * 2, (90 - la) * ppd * 2) for la, lo in pts], fill=255, width=4, joint='curve')
fleuve = np.asarray(imf.resize((W, H), Image.LANCZOS), np.float32) / 255.0
col = mel(col, c(64, 150, 214), np.clip(fleuve * 1.3, 0, 1) * (1 - glace_terre))

t = lisse(0.35, 0.65, terre_douce)
image = mel(mer, col, t)
# un liseré de plage, et l'ombre du relief comme sur une carte en relief
image = mel(image, c(240, 226, 170), lisse(0.3, 0.5, terre_douce) * (1 - lisse(0.5, 0.72, terre_douce)) * 0.55 * (1 - np.maximum(glace_terre, banquise)))
gy, gx = np.gradient(flou(relief, 1.0))
ombre = np.clip(1 + (gx * np.cos(np.radians(LAT)) * -1 + gy * -1) * 9.0, 0.62, 1.3)
image = image * (1 + (ombre - 1)[..., None] * t[..., None])
image = np.clip(image, 0, 1) ** (1 / 1.0)
Image.fromarray((image * 255).astype(np.uint8)).save(os.path.join(TEX, 'terre.jpg'), quality=88, optimize=True, progressive=True)

# ---------------------------------------------------------------- les nuages
print('nuages…')
w2, h2 = 1024, 512
P2 = sphere(w2, h2)
lon2, lat2 = grille(w2, h2)
dx = fbm(P2, 1.6, 4, 71) - 0.5; dy = fbm(P2, 1.6, 4, 75) - 0.5; dz = fbm(P2, 1.6, 4, 72) - 0.5
Pd = (P2[0] + 0.9 * dx, P2[1] * 1.7 + 0.5 * dy, P2[2] + 0.9 * dz)             # tordus par le vent, étirés d'ouest en est
ex = fbm(Pd, 5, 3, 76) - 0.5
Pd = (Pd[0] + 0.25 * ex, Pd[1], Pd[2] - 0.25 * ex)
n = 0.65 * fbm(Pd, 3.6, 6, 73, 0.56) + 0.35 * (1 - np.abs(2 * fbm(Pd, 7, 5, 77, 0.55) - 1))
n = (n - n.min()) / (n.max() - n.min())
al = np.abs(lat2)
couv = 0.30 + 0.10 * np.exp(-(lat2 / 8.0) ** 2) + 0.12 * np.exp(-((al - 52) / 12.0) ** 2) - 0.10 * np.exp(-((al - 24) / 9.0) ** 2) - 0.12 * lisse(68, 85, al)
seuil = np.quantile(n, 0.56) + (0.5 - couv) * 0.5
nuage = lisse(seuil, seuil + 0.2, n) ** 0.8 * (0.7 + 0.3 * fbm(P2, 30, 3, 74)) * (1 - 0.6 * lisse(78, 88, al))
Image.fromarray((np.clip(nuage, 0, 1) * 255).astype(np.uint8)).save(os.path.join(TEX, 'nuages.jpg'), quality=82, optimize=True)

# ---------------------------------------------------------------- les lumières des villes
print('lumières…')
VILLES = [(48.86, 2.35, 3), (51.5, -0.12, 3), (40.42, -3.7, 2), (41.9, 12.5, 2), (52.52, 13.4, 2), (55.75, 37.62, 3), (59.93, 30.3, 2), (41.0, 28.97, 3),
          (50.45, 30.5, 2), (52.2, 21, 1.5), (59.3, 18.1, 1.5), (45.46, 9.19, 2), (50.85, 4.35, 2), (52.37, 4.9, 2), (38.72, -9.14, 1.5), (37.98, 23.73, 1.5),
          (48.2, 16.37, 1.5), (30.05, 31.25, 3), (31.2, 29.9, 1.5), (6.5, 3.4, 2.5), (-26.2, 28.05, 2.5), (-33.9, 18.4, 1.5), (-1.3, 36.8, 1.5), (9.0, 38.75, 1.5),
          (33.6, -7.6, 1.5), (36.75, 3.05, 1.5), (14.7, -17.45, 1.2), (5.35, -4.0, 1.5), (-4.3, 15.3, 1.5), (15.6, 32.5, 1.2), (-6.8, 39.3, 1.2), (24.7, 46.7, 2),
          (25.2, 55.3, 2), (35.7, 51.4, 2.5), (33.3, 44.4, 2), (32.08, 34.78, 1.5), (28.6, 77.2, 3), (19.08, 72.88, 3), (22.57, 88.36, 2.5), (13.08, 80.27, 2),
          (12.97, 77.6, 2), (24.86, 67.0, 2.5), (31.55, 74.34, 2), (23.8, 90.4, 2.5), (39.9, 116.4, 3), (31.23, 121.47, 3), (23.13, 113.26, 3), (30.6, 114.3, 2),
          (29.56, 106.55, 2), (30.67, 104.07, 2), (34.3, 108.9, 1.5), (45.75, 126.6, 1.5), (22.3, 114.2, 2), (25.03, 121.56, 2), (35.68, 139.76, 3.5),
          (34.7, 135.5, 2.5), (35.18, 136.9, 2), (43.06, 141.35, 1.2), (37.57, 126.98, 3), (35.1, 129.0, 1.5), (13.75, 100.5, 2.5), (10.8, 106.7, 2), (21.03, 105.85, 2),
          (3.14, 101.69, 2), (1.35, 103.82, 2), (-6.2, 106.85, 3), (-7.25, 112.75, 1.5), (14.6, 121.0, 2.5), (-33.87, 151.2, 2.5), (-37.8, 144.96, 2.5),
          (-27.47, 153.03, 1.5), (-31.95, 115.86, 1.5), (-34.93, 138.6, 1.2), (-36.85, 174.76, 1.2), (40.7, -74.0, 3.5), (42.36, -71.06, 2), (38.9, -77.04, 2.5),
          (39.95, -75.17, 2), (41.88, -87.63, 3), (42.33, -83.05, 2), (33.75, -84.39, 2), (25.76, -80.19, 2), (29.76, -95.37, 2.5), (32.78, -96.8, 2.5),
          (39.74, -104.99, 1.5), (33.45, -112.07, 1.5), (34.05, -118.24, 3), (37.77, -122.42, 2.5), (47.6, -122.33, 2), (49.28, -123.12, 1.5), (43.65, -79.38, 2.5),
          (45.5, -73.57, 2), (19.43, -99.13, 3), (20.67, -103.35, 1.5), (25.67, -100.3, 1.5), (23.13, -82.38, 1.2), (4.71, -74.07, 2), (10.48, -66.9, 1.5),
          (-12.05, -77.04, 2), (-0.2, -78.5, 1.2), (-23.55, -46.63, 3.5), (-22.9, -43.2, 3), (-15.8, -47.9, 1.5), (-19.9, -43.95, 1.5), (-12.97, -38.5, 1.5),
          (-8.05, -34.9, 1.5), (-3.1, -60.0, 1), (-30.03, -51.2, 1.5), (-34.6, -58.4, 3), (-33.45, -70.67, 2), (-34.9, -56.2, 1.2), (61.2, -149.9, .8),
          (64.15, -21.9, .8), (55.0, 82.9, 1.5), (56.84, 60.6, 1.5), (43.1, 131.9, 1), (41.3, 69.25, 1.5), (43.25, 76.9, 1.2), (21.3, -157.85, 1)]
REGIONS = [(50, 10, 6, 14, 900), (45, 25, 5, 10, 250), (53, -2, 3, 3, 150), (40, -4, 3, 4, 120), (42, 13, 4, 3, 150), (55, 40, 5, 12, 250), (24, 79, 8, 8, 900),
           (33, 114, 8, 7, 900), (36, 137, 3, 4, 250), (36.5, 127.5, 2, 1.5, 120), (39, -82, 7, 11, 800), (35, -119, 4, 2.5, 150), (30, -96, 4, 5, 200),
           (20, -100, 3, 5, 200), (-22, -46, 5, 5, 300), (-33, -60, 4, 5, 120), (8, 6, 4, 6, 250), (28.5, 31, 3.5, .7, 220), (-28, 28, 4, 4, 120),
           (-7, 110, 1.3, 5, 220), (14, 103, 6, 6, 200), (35, 45, 5, 10, 200), (-35, 147, 3, 5, 70), (5, -74, 5, 3, 100), (33, 73, 4, 3, 200), (0, 34, 4, 4, 100)]
terre2 = np.asarray(grand.resize((w2, h2), Image.BOX), np.float32) / 255.0
lum = np.zeros((h2, w2), np.float32)
def point(la, lo, f):
    x = int((lo + 180) / 360 * w2) % w2; y = min(h2 - 1, max(0, int((90 - la) / 180 * h2)))
    if terre2[y, x] > 0.4: lum[y, x] += f
for la, lo, f in VILLES:
    point(la, lo, f * 3.0)
    for _ in range(int(f * 14)): point(la + rng.normal(0, 0.45), lo + rng.normal(0, 0.6), 0.5)
for la, lo, rla, rlo, nb in REGIONS:
    for _ in range(nb): point(la + rng.normal(0, rla * 0.6), lo + rng.normal(0, rlo * 0.6), rng.uniform(0.25, 0.9))
lum = flou(lum, 0.6) * 1.5 + flou(lum, 2.0) * 0.7
Image.fromarray((np.clip(lum, 0, 1) ** 0.9 * 255).astype(np.uint8)).save(os.path.join(TEX, 'lumieres.jpg'), quality=85, optimize=True)

# ---------------------------------------------------------------- qui est où : continents et océans
print('carte des lieux…')
wi, hi = 1024, 512
lonI, latI = grille(wi, hi)
terreI = np.asarray(grand.resize((wi, hi), Image.BOX), np.float32) / 255.0 > 0.5
EUROPE, ASIE, AFRIQUE, AMNORD, AMSUD, OCEANIE, ANTARCTIQUE = 1, 2, 3, 4, 5, 6, 7
ATLANTIQUE, PACIFIQUE, INDIEN, ARCTIQUE, AUSTRAL, MEDITERRANEE, NOIRE, ROUGE, CASPIENNE, LAC = 10, 11, 12, 13, 14, 15, 16, 17, 18, 19

def interp(x, pts):
    xs = [p[0] for p in pts]; ys = [p[1] for p in pts]
    return np.interp(x, xs, ys)

def continent(lat, lon):
    r = np.full(lat.shape, ASIE, np.uint8)
    # l'Afrique : sous la Méditerranée, à l'ouest de la mer Rouge
    med = np.where(lon < -5.9, 35.95, np.where(lon < -1, 36.0, np.where(lon < 11.5, 37.6, 34.0)))
    rouge = interp(lat, [(12.6, 43.4), (20, 38.5), (27, 34.6), (29.9, 32.6), (31.6, 32.4)])
    afrique = (lon > -26) & (lon < 60) & (lat < med) & (lat > -40) & np.where(lat < 12.6, lon < 52.5, lon < rouge)
    afrique |= (lon > 42) & (lon < 60) & (lat < -10) & (lat > -30)              # Madagascar, les Mascareignes
    # l'Europe : jusqu'à l'Oural, au Caucase et au Bosphore
    oural = np.where(lat > 73.5, 70.0, np.where(lat > 68, 66.5, np.where(lat > 51, 60.0, np.where(lat > 47, 52 + (lat - 47) * 2, 50.5))))
    caucase = interp(lon, [(26.5, 40.0), (27.5, 40.5), (29, 41.1), (29.3, 42.3), (36, 45.0), (37.3, 44.9), (39.7, 43.6), (44, 42.6), (48.6, 41.3), (50.5, 40.4)])
    europe = (lon > -26) & (lon < oural) & (lat > 34.5) & ~afrique & ~((lon > 26.5) & (lat < caucase))
    # l'Océanie : l'Australie, la Nouvelle-Guinée, la Nouvelle-Zélande et les îles du Pacifique
    oceanie = ((lon > 110) & (lat < -10.8)) | ((lon > 131.5) & (lat < 1)) | ((lon > 131.5) & (lat < 22) & (lat > 1) & (lon > 133)) | ((lon < -125) & (lat < 30) & (lat > -55))
    # les Amériques, avec le Groenland au nord ; la limite passe entre le Panama et la Colombie
    groenland = (lat > 58) & (lon > -75) & (lon < -10) & ~((lat > 63) & (lat < 67.2) & (lon > -25.5) & (lon < -13))
    amerique = ((lon < -26) | groenland) & ~((lon < -168.5) & (lat > 60)) & ~oceanie
    sud = amerique & (lat < 13) & ((lon > -77.4) | (lat < 7.0))
    r[europe] = EUROPE; r[afrique] = AFRIQUE; r[oceanie] = OCEANIE
    r[amerique] = AMNORD; r[sud] = AMSUD
    r[lat < -60] = ANTARCTIQUE
    return r

ids = np.zeros((hi, wi), np.uint8)
murs = Image.new('L', (wi, hi), 0); dm = ImageDraw.Draw(murs)
def mur(*pts): dm.line([((lo + 180) / 360 * wi, (90 - la) / 180 * hi) for la, lo in pts], fill=255, width=2)
mur((-54.6, -67.5), (-60.5, -67.5))                                     # passage de Drake (cap Horn)
mur((-34.3, 20), (-60.5, 20))                                           # cap des Aiguilles
mur((-38.5, 146.2), (-41.2, 147.5)); mur((-43.2, 146.8), (-60.5, 146.8))  # détroit de Bass, sud de la Tasmanie
mur((2.5, 103.8), (-3, 104.8)); mur((-5.2, 105.2), (-6.6, 106.3))       # détroits de Malacca et de la Sonde
mur((-8.2, 114.2), (-8.7, 116.3), (-8.6, 118), (-8.6, 121), (-8.4, 123.5), (-9.3, 124.5))
mur((-8.6, 126.8), (-8.0, 129.5), (-7.8, 131.3), (-12.6, 131.0))        # de Timor à l'Australie
mur((36.6, -5.6), (35.3, -5.5))                                         # Gibraltar
mur((41.6, 29.0), (40.7, 29.2))                                         # Bosphore
mur((12.3, 42.9), (13.0, 43.7))                                         # Bab-el-Mandeb
mur((59.6, -64.9), (63.2, -66.2))                                       # entrée du détroit d'Hudson
mer_libre = ~terreI & (np.asarray(murs) == 0) & (latI < 66.5) & (latI > -60)
etiq, _ = ndi.label(mer_libre)
def graine(code, *pts):
    for la, lo in pts:
        x = int((lo + 180) / 360 * wi); y = int((90 - la) / 180 * hi)
        e = etiq[y, x]
        if e: ids[etiq == e] = code
        else: print('  graine sur la terre ?', code, la, lo)
graine(ATLANTIQUE, (30, -40), (-20, -20), (15, -75), (25, -90), (57, 3), (58, 20), (30, -179.9 + 140))
graine(PACIFIQUE, (0, -150), (0, 170), (15, 115), (-5, 112), (40, 135), (-9, 135), (55, 150), (58, -176), (58, 176))
graine(INDIEN, (-20, 80), (15, 65), (12, 88), (26.5, 52))
graine(MEDITERRANEE, (35, 18), (43, 5), (38.5, 25), (43, 15), (40.7, 28))
graine(NOIRE, (43, 34)); graine(ROUGE, (20, 38.5)); graine(CASPIENNE, (42, 51))
mer = ~terreI
ids[mer & (ids == 0) & (latI >= 66.5)] = ARCTIQUE
ids[mer & (latI <= -60)] = AUSTRAL
graine_hudson = etiq[int((90 - 60) / 180 * hi), int((-85 + 180) / 360 * wi)]
if graine_hudson: ids[etiq == graine_hudson] = ARCTIQUE                  # la baie d'Hudson est rattachée à l'océan Arctique
# ce qui reste : les murs prennent l'océan voisin, les petites eaux fermées sont des lacs
reste = mer & (ids == 0)
e2, nb = ndi.label(reste)
tailles = ndi.sum(reste, e2, range(1, nb + 1))
for i, tl in enumerate(tailles, 1):
    zone = e2 == i
    voisin = ndi.binary_dilation(zone, iterations=2) & mer & (ids > 0) & ~zone
    if voisin.any():
        vals, comptes = np.unique(ids[voisin], return_counts=True); ids[zone] = vals[np.argmax(comptes)]
    else: ids[zone] = LAC
ids[terreI] = continent(latI, lonI)[terreI]
Image.fromarray(ids * 10).save(os.path.join(TEX, 'lieux.png'), optimize=True)
# une version en couleurs pour vérifier à l'œil (elle n'est pas gardée dans le jeu)
pal = np.zeros((256, 3), np.uint8)
for k, v in {1: (230, 90, 90), 2: (240, 200, 60), 3: (90, 190, 90), 4: (200, 120, 220), 5: (120, 220, 200), 6: (250, 140, 40), 7: (240, 240, 240),
             10: (40, 80, 200), 11: (20, 40, 120), 12: (60, 160, 220), 13: (180, 220, 255), 14: (120, 120, 160), 15: (255, 0, 255), 16: (0, 0, 0),
             17: (255, 0, 0), 18: (0, 255, 0), 19: (0, 255, 255)}.items(): pal[k] = v
Image.fromarray(pal[ids]).save(os.path.join(SRC, 'lieux-couleurs.png'))

# ---------------------------------------------------------------- les pays et les fleuves, pour le jeu
print('pays…')
def simplifier(pts, tol):
    """Douglas-Peucker ; l'anneau est fermé, on le coupe d'abord en deux au point le plus loin du premier."""
    if len(pts) < 5: return pts
    garde = [False] * len(pts); garde[0] = garde[-1] = True
    loin = max(range(len(pts)), key=lambda i: (pts[i][0] - pts[0][0]) ** 2 + (pts[i][1] - pts[0][1]) ** 2)
    garde[loin] = True
    pile = [(0, loin), (loin, len(pts) - 1)]
    while pile:
        a, b = pile.pop()
        ax, ay = pts[a]; bx, by = pts[b]; dx, dy = bx - ax, by - ay; L = math.hypot(dx, dy) or 1e-9
        dmax, im_ = 0, -1
        for i in range(a + 1, b):
            d = abs((pts[i][0] - ax) * dy - (pts[i][1] - ay) * dx) / L
            if d > dmax: dmax, im_ = d, i
        if dmax > tol: garde[im_] = True; pile += [(a, im_), (im_, b)]
    return [p for p, g in zip(pts, garde) if g]
def aire(a): return abs(sum(a[i][0] * a[i + 1][1] - a[i + 1][0] * a[i][1] for i in range(len(a) - 1))) / 2
pays = json.load(open(os.path.join(SRC, 'pays.json')))
sortie = {}
for nom, anneaux in pays.items():
    anneaux.sort(key=aire, reverse=True)
    gros = aire(anneaux[0])
    tol = 0.05 if gros < 150 else 0.12
    garde_ = [a for i, a in enumerate(anneaux) if i == 0 or aire(a) > max(0.25, gros * 0.004)][:14]
    sortie[nom] = [[round(v, 2) for p in simplifier(a, tol) for v in p] for a in garde_]
with open(os.path.join(JEU, 'terre.js'), 'w') as f:
    f.write('/* Fabriqué par outils/textures.py : ne pas modifier à la main.\n'
            ' * PAYS : contours simplifiés (lon, lat, lon, lat…) tirés de Natural Earth, domaine public (naturalearthdata.com).\n'
            ' * FLEUVES : tracés à grands traits (lat, lon), écrits à la main. */\n')
    f.write('export const PAYS = ' + json.dumps(sortie, separators=(',', ':')) + ';\n')
    f.write('export const FLEUVES = ' + json.dumps({k: [[a, b] for a, b in v] for k, v in FLEUVES.items()}, separators=(',', ':')) + ';\n')
for n in os.listdir(TEX): print(' ', n, os.path.getsize(os.path.join(TEX, n)) // 1024, 'ko')
print('  terre.js', os.path.getsize(os.path.join(JEU, 'terre.js')) // 1024, 'ko')
