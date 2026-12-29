"""The Kinneksbond campus on the ground, drawn by hand from the State's aerial photos of 2025 (outils-jeux/lieux/ciel.py). x = east, z = south, metres.
    python3 plan.py out.png [photo.png]      draws it, or lays it over the photo to compare
Every form here was seen on the photos. What a play structure is exactly (its height, its colour) is our reading of a picture taken from a plane."""
import json, math, os, sys
from PIL import Image, ImageDraw
from shapely.geometry import LineString, Polygon
ICI = os.path.dirname(os.path.abspath(__file__)); LIEU = json.load(open(os.path.join(ICI, '../../donnees/kinneksbond.json'), encoding='utf8'))
CADRE = (-250, -112, 120, 328); PPM = 9.3      # the ground picture: x0, z0, x1, z1 ; dots a metre
C = dict(herbe='#8fb35f', champ='#b0bd70', dalle='#dcd5c6', cour='#c4bfb4', cour2='#a09d96', bitume='#8d8f97', route='#7f828b', copeaux='#e2c795', sable='#efe4c6', terrain='#cf6b4d', ligne='#f6efe2', paillis='#a97f5e', jaune='#dda648', toit='#9a8f70', toit2='#a5775f', bord='#c9c8c3', panneau='#31415f', trait='#5d7093', gravier='#cbbf a8'.replace(' ', ''), blanc='#f4f3ee', verre='#7fa3b5', gris='#9b9a98', haie='#6d9a45')


def courbe(p, pas=.7, ferme=False):
    o = []; n = len(p); g = (lambda i: p[i % n]) if ferme else (lambda i: p[max(0, min(n - 1, i))])
    for i in range(n if ferme else n - 1):
        a, b, c, d = g(i - 1), g(i), g(i + 1), g(i + 2); k = max(2, round(math.dist(b, c) / pas))
        for j in range(k): t = j / k; o.append(tuple(.5 * (2 * b[u] + (c[u] - a[u]) * t + (2 * a[u] - 5 * b[u] + 4 * c[u] - d[u]) * t * t + (3 * b[u] - a[u] - 3 * c[u] + d[u]) * t ** 3) for u in (0, 1)))
    return o if ferme else o + [tuple(p[-1])]


def cote(l, d):
    """The line l, moved d metres to its left (to the north-east for a line going down the page)."""
    r = []
    for i, p in enumerate(l): a, b = l[max(0, i - 1)], l[min(len(l) - 1, i + 1)]; n = math.dist(a, b) or 1; r.append((p[0] + (b[1] - a[1]) / n * d, p[1] - (b[0] - a[0]) / n * d))
    return r


# ---------- the lines ----------
PROMENADE = courbe([(-224, 34), (-205, 35.5), (-190, 40), (-175, 47), (-160, 55.5), (-148, 65), (-135, 77), (-121, 92.5), (-109, 107), (-100, 119), (-92, 131), (-84.5, 145), (-78, 161), (-73, 180), (-70.5, 199), (-70, 216)])
AVENUE = courbe([(-262, 60), (-248, 51), (-236, 47.4), (-222, 47.6), (-195, 52.6), (-164, 71.5), (-143, 88.6), (-125, 108.5), (-112, 125.5), (-103.4, 140), (-96.8, 155), (-91, 176), (-88, 200), (-87, 238), (-91, 268), (-98, 292)])
SERPENT = courbe([(-10.5, 115.5), (-6, 111), (-1, 108.7), (4, 111), (8, 115), (11, 116), (15, 113), (19, 111.6), (23, 114), (25.2, 120), (25.4, 127), (24.8, 134), (21, 139.4), (16, 140), (11, 138), (6, 139), (1.5, 143.5)])
VALLON = courbe([(-62, 27), (-54, 23.6), (-47, 21.8), (-38, 26), (-28, 30.5), (-22, 37.5), (-19, 48), (-14.5, 57), (-7, 67), (-1, 76), (3, 85), (5, 92)])
LONG = courbe([(-30, -22), (-23, -5), (-18, 8), (-8, 34), (1.5, 55), (12, 80), (17, 91)])      # the long path behind the wooded playground
SERVICE = courbe([(-42, -112), (-41, -92), (-39, -84), (-29, -67), (-18.5, -48), (-18, -36), (-29, -23.5), (-45, -7), (-60, 9), (-74, 23.5), (-92, 42), (-111, 62), (-122, 75)])
TRAVERSE = courbe([(-86, 137.5), (-75, 134.5), (-62, 131), (-45, 121.5), (-25, 110), (-6, 102.5), (8, 96.5), (18, 92)])
OUEST1 = courbe([(17, 91), (26, 95), (32, 105), (36.6, 118), (40.5, 130), (41, 137)]); PENTE = courbe([(26, 129.5), (32, 133), (34.6, 141), (33.6, 151), (38, 155.6), (50, 156), (62, 152), (96, 141.5)]); BAS = [(-66, 170), (-30, 165), (0, 160), (30, 157.4), (62, 156), (98, 146)]
QUATRE = lambda x, z, a, l, p: [(x + u * l / 2 * math.cos(a) - v * p / 2 * math.sin(a), z + u * l / 2 * math.sin(a) + v * p / 2 * math.cos(a)) for u, v in ((-1, -1), (1, -1), (1, 1), (-1, 1))]
rond = lambda x, z, r, rz=None, a=0, n=40: [(x + r * math.cos(t) * math.cos(a) - (rz or r) * math.sin(t) * math.sin(a), z + r * math.cos(t) * math.sin(a) + (rz or r) * math.sin(t) * math.cos(a)) for t in (2 * math.pi * i / n for i in range(n))]

TERRAIN_S = [(-106, 8.3), (-86.6, 22), (-118, 63.3), (-136.6, 46)]; TERRAIN_N = [(-91, -86), (-63, -97), (-55.6, -79.8), (-84, -69)]
COPEAUX_O = courbe([(-3, 114), (0, 112.4), (4.6, 113.6), (6.4, 120), (8, 129), (9.6, 135), (6, 138.4), (0, 140.5), (-1, 133), (-3.6, 124)], ferme=True); COPEAUX_E = courbe([(14.6, 119.4), (18, 117.8), (22, 120), (23, 126), (22, 131.4), (19.4, 136), (15, 136), (13, 130), (13, 124)], ferme=True)
ECHIQUIER = (-141.2, -47.2, .38); NOMBRES = (-126.2, -41, .38); ROUE = (-110.8, -34.7, 2.7); MOULIN = (-142.2, -5.6, .36); NUAGE = (-125.4, -11.2, 2.1)
VALLON_N = courbe([(-46, 17), (-38, 10), (-31.5, 7), (-26.4, 13), (-25, 21), (-18, 28), (-13.6, 37), (-8, 48), (-4.6, 58), (-6.6, 65), (-13, 57), (-18.4, 47), (-22, 37), (-29, 30), (-38, 24.6)], ferme=True); VALLON_S = courbe([(-6.4, 68), (-1, 77), (-.6, 86), (-4, 93), (-10, 90), (-13, 85), (-18, 84), (-19.6, 80), (-14, 78.4), (-9, 78)], ferme=True)
BASSIN = [(-83.4, -38.5), (-57.6, -75), (-20.8, -47.6), (-48.6, -11.6)]      # the new school pool
HAIES = [([(-32.5, 7.5), (-26.5, 15), (-25.6, 22.6)], 1.3), ([(-40, 16), (-33, 8.6)], 1.2), ([(-9, 104.6), (6, 101)], 1.2), ([(35.6, 152.5), (34.6, 143), (37.5, 139.6), (43.5, 139.8), (50, 149)], 1.1), ([(-65, 206), (-55, 210.6), (-46, 210), (-38, 205.5)], 1.4), ([(3.4, 74), (9.6, 75), (9.4, 81.6)], 1.1), ([(-145, -39.4), (-131, -34.6), (-121, -30.4)], 1.0), ([(-209, 40.4), (-207.4, 45.6)], .8)]
HAIES += [([(q['l'][0][0], q['l'][0][1])] + [(a, b) for a, b in q['l'][1:]], 1.0) for q in LIEU['points'] if q['c'] == 'hedge' and q['l'][0][1] > 40]
# where one may walk: the campus, never the roads
LIMITES = [(-229, 27), (-225, 37)] + cote(PROMENADE, -5.6)[4:-3] + [(-77, 212), (-86, 214), (-83.4, 240), (-83.6, 262), (-93, 293), (-78, 301), (-64, 314), (-54, 309), (-40, 283), (-28, 266), (-8, 261), (5, 254), (3.6, 242), (-1, 233), (11.6, 214), (5, 206), (4, 197), (4, 183), (1, 172), (4, 160), (34, 157), (61, 154), (64, 150), (54, 130), (46, 104), (50, 95), (30, 90.6), (22, 86), (14, 73), (3, 50), (-6, 32), (-16, 8), (-21, -6), (-20, -20), (-13.6, -34), (-14, -47), (-25, -67), (-34, -82), (-46, -80), (-56, -76), (-60, -96), (-64, -99.6), (-94, -87), (-99, -91), (-134, -79), (-152, -66), (-182, -62), (-211, -53), (-199, -34), (-183, -12), (-179, -2), (-196, 8), (-214, 21)]
# the solar panels, roof by roof (corners), then the roofs of another colour
PV = [[(-124, -71), (-90, -57.5), (-94.5, -47), (-126.5, -64.5)], [(-139.5, -66), (-100, -49), (-102.5, -41), (-143, -56)], [(-185, -52), (-159, -42), (-165.5, -27), (-191, -36.5)], [(-153, -37), (-123, -28.5), (-128.5, -13), (-151, -23)], [(-156, -1), (-137, 6.5), (-143, 21.5), (-162, 13)], [(-191, 16), (-171, 20), (-176, 34), (-195, 26)],
      [(-90, 76), (-84, 85), (-100, 97), (-106, 88)], [(-79, 92), (-61, 113), (-75, 123), (-89, 101)], [(-43, 68), (-28, 87), (-44, 98), (-55, 77)], [(-57, 43), (-48, 56), (-56, 62), (-66, 48)], [(-35, 131), (-29, 130), (-20, 152), (-27, 156)], [(-16, 124), (-7, 149), (-14, 151), (-24, 134)], [(-47, 154), (-40, 152), (-37, 162), (-44, 164)], [(-60, 182), (-50, 181), (-49.6, 197), (-59, 198)], [(-27, 185), (-20, 185), (-20, 192), (-28, 193)],
      [(57, 94), (73, 91), (76, 100), (62, 101)], [(54, 110), (62, 107), (66, 116), (57, 118)], [(77, 106), (84, 104), (91, 135), (78, 141), (71, 130), (82, 124)], [(-75.6, 274), (-72, 275), (-79, 292.6), (-82, 291)], [(-78, 293), (-67, 302), (-65, 299.6), (-76, 290.6)], [(-65, 299), (-52, 286), (-54.4, 283.6), (-68, 296)], [(-73, 270), (-61, 276), (-63, 281), (-72, 275)], [(-55, -70), (-26, -47.6), (-35.6, -35), (-65.4, -56.4)]] + [[(-84.6 + 7.6 * i + a * -3.6, -32 + 5.5 * i + a * 4.8), (-79.6 + 7.6 * i + a * -3.6, -28.4 + 5.5 * i + a * 4.8), (-82.6 + 7.6 * i + a * -3.6, -24.4 + 5.5 * i + a * 4.8), (-87.6 + 7.6 * i + a * -3.6, -28 + 5.5 * i + a * 4.8)] for i in range(4) for a in range(3)]
BLANC_HALL = [(-86.7, -38.4), (-49.8, -11), (-64.2, 9.4), (-101.4, -17.8)]


def peindre(k=1.0, toits=()):
    """The ground and the roofs, seen from above, in flat colours."""
    x0, z0, x1, z1 = CADRE; S = PPM * k; W, H = round((x1 - x0) * S), round((z1 - z0) * S); im = Image.new('RGB', (W * 2, H * 2), C['herbe']); D = ImageDraw.Draw(im); s = S * 2; q = lambda l: [((x - x0) * s, (z - z0) * s) for x, z in l]
    def aplat(c, l): D.polygon(q(l), fill=C.get(c, c))
    def ruban(c, l, w): D.polygon(q(LineString(l).buffer(w / 2, cap_style=1 if w > .6 else 2).exterior.coords), fill=C.get(c, c)) if l[0] != l[-1] else [D.line(q(l), fill=C.get(c, c), width=max(1, round(w * s)))]
    def lisse(c, l): aplat(c, courbe(l, ferme=True))
    # fields, then the streets of the map
    aplat('champ', [(-260, 60), (-226, 28), (-214, 22), (-196, 9), (-180, -4), (-184, -12), (-200, -34), (-213, -54), (-182, -64), (-152, -69), (-135, -81), (-96, -95), (-62, -104), (-44, -120), (-270, -120)])
    for t in LIEU['chemins']:
        w = dict(primary=12, secondary=9, residential=6.5, service=4, unknown=4).get(t.get('c'), 0)
        l = t.get('p') or t.get('l')
        if w: ruban('dalle', l, w + 3.4) if w > 6 else None; ruban('route', l, w)
    # avenue: stops and pavements, trees, promenade
    ruban('dalle', cote(AVENUE, 6), 5.6); ruban('dalle', cote(AVENUE, -5), 3); ruban('dalle', PROMENADE, 7); ruban('herbe', cote(PROMENADE, -4.9)[14:-14], 2.4); ruban('route', AVENUE, 7.4)
    # car park beyond the avenue: bays, lanes, rows of trees
    P = [(-249, 65), (-238, 55), (-222, 54), (-199, 59), (-172, 77), (-150, 96), (-130, 118), (-117, 136), (-113, 145), (-134, 141), (-172, 131), (-212, 111), (-236, 98), (-252, 88)]; aplat('cour', P); ruban('route', [(-262, 90), (-236, 102), (-200, 122), (-170, 135), (-132, 146), (-108, 155), (-97, 164)], 7)
    for a, b in (((-236, 59), (-247, 82)), ((-207, 60), (-228, 100)), ((-179, 73), (-203, 118)), ((-155, 93), (-177, 131)), ((-132, 118), (-146, 140))): ruban('bitume', [a, b], 7)
    for a, b in (((-219, 59), (-237, 93)), ((-192, 66), (-215, 109)), ((-167, 82), (-189, 123)), ((-143, 105), (-161, 137)), ((-124, 128), (-130, 141))): ruban('herbe', [a, b], 6); ruban('dalle', [a, b], 1.3)
    aplat('gravier', [(-116, 158), (-101, 164), (-97, 180), (-97, 204), (-112, 210), (-119, 200)])
    # the yards of the primary school
    aplat('cour', [(-152, -58), (-138, -80), (-96, -93), (-88, -71), (-62, -99), (-47, -84), (-44, -76), (-60, -60), (-84, -30), (-70, 22), (-78, 30), (-114, 68), (-122, 72), (-140, 54), (-150, 46), (-166, 40), (-174, 38), (-160, 10)]); lisse('gravier', [(-137, -79), (-118, -80), (-97, -92), (-89, -72), (-101, -66), (-128, -76)]); aplat('dalle', [(-86, -57), (-58, -75), (-47, -84), (-44, -78), (-57, -72), (-82, -36), (-97, -26), (-92, -38)])
    for x, z, a, n, c in ((-142.2, -5.6, .36, 4, 5), (-124.4, 2, .36, 3, 5.4), (-157, 34, -.62, 4, 6.4)):      # squares inside squares, laid in darker stone
        for i in range(n): aplat('cour2' if i % 2 == 0 else 'cour', QUATRE(x, z, a, 2 * (c * 1.25 - i * 1.7), 2 * (c - i * 1.5)))
    for d in (0, 5.2): ruban('dalle', [(-107 - d, 2.5), (-146 - d * .6, 49 - d)], 2.2)
    aplat('terrain', TERRAIN_S); aplat('terrain', TERRAIN_N)
    for T in (TERRAIN_S, TERRAIN_N):
        a, b, c, d = T; m = lambda u, v: tuple((a[i] * (1 - u) + b[i] * u) * (1 - v) + (d[i] * (1 - u) + c[i] * u) * v for i in (0, 1)); g = lambda l: ruban('ligne', [m(*p) for p in l], .14); g([(.05, .04), (.95, .04), (.95, .96), (.05, .96), (.05, .04)])
        g([(.05, .5), (.95, .5)] if T is TERRAIN_S else [(.5, .04), (.5, .96)]); X, Z = m(.5, .5); ruban('ligne', rond(X, Z, 2.6) + [rond(X, Z, 2.6)[0]], .14)
    lisse('copeaux', [(-112.4, -24.6), (-103.4, -18.4), (-110.6, -8.8), (-117.4, -11.6)]); aplat('herbe', [(-117.6, -11), (-110, -8), (-103.6, -3), (-108, 0), (-119.4, -5)]); lisse('copeaux', [(-180, -57.4), (-168, -61.4), (-156, -56), (-156.6, -45), (-165, -48)]); ruban('herbe', [(-180, -53), (-160, -45)], 2.6); aplat('gravier', [(-133.6, 6), (-129.6, 7.6), (-133.4, 15), (-136.6, 13.4)])
    aplat('herbe', [(-191, -28), (-164, -21), (-178, 7), (-196, 7), (-180, -5), (-186, -18)]); lisse('herbe', [(-139, 53), (-130, 53), (-118, 64.6), (-124, 72), (-131, 73), (-143, 61)]); ruban('ligne', [(-137.4, 56), (-139.4, 58.4), (-138.4, 62)], .6); ruban('ligne', [(-134, 62), (-131, 60.6), (-128.6, 62), (-128.4, 65)], .6)
    # paintings on the ground, all of them seen from the plane
    x, z, a = ECHIQUIER; ca, sa = math.cos(a), math.sin(a)
    for i in range(8):
        for j in range(8): u, v = (i - 3.5) * .5, (j - 3.5) * .5; aplat('blanc' if (i + j) % 2 == 0 else 'gris', QUATRE(x + u * ca - v * sa, z + u * sa + v * ca, a, .5, .5))
    x, z, a = NOMBRES; ca, sa = math.cos(a), math.sin(a)
    for i in range(7):
        for j in range(7): u, v = (i - 3) * .66, (j - 3) * .66; aplat(('#e9d98c', '#bfe0b4', '#f1efe6')[(i * 2 + j) % 3], QUATRE(x + u * ca - v * sa, z + u * sa + v * ca, a, .54, .54))
    def tarte(x, z, r, cs):
        for i, c in enumerate(cs): t = 2 * math.pi / len(cs); aplat(c, [(x, z)] + [(x + r * math.cos(t * (i + k / 8)), z + r * math.sin(t * (i + k / 8))) for k in range(9)])
    tarte(*ROUE, ['#f0c98a', '#f2e39b', '#c5dfa0', '#a4d6b8', '#9fd3dd', '#a8bfe4', '#cdb3dd', '#eeb1b4']); aplat('cour', rond(ROUE[0], ROUE[1], 1.0)); tarte(ROUE[0], ROUE[1], .8, ['#9fd3dd', '#f0c98a', '#eeb1b4', '#c5dfa0'])
    tarte(*NUAGE, ['#a8d9dc', '#f1d98f', '#efb9a0', '#bfdcaa', '#d2bfe0']); [aplat('blanc', rond(NUAGE[0] + 1 + u, NUAGE[1] - .4 + v, r)) for u, v, r in ((0, -1.4, .7), (.4, -.5, .8), (.2, .6, .7), (-.1, 1.4, .5))]
    x, z, a = MOULIN; ca, sa = math.cos(a), math.sin(a); f = lambda u, v: (x + u * ca - v * sa, z + u * sa + v * ca)
    for r in (2.35, 1.6, .85): ruban('blanc', [f(-r, -r), f(r, -r), f(r, r), f(-r, r), f(-r, -r)], .13)
    for u, v in ((0, 1), (0, -1), (1, 0), (-1, 0)): ruban('blanc', [f(u * .85, v * .85), f(u * 2.35, v * 2.35)], .13)
    # paths of the park
    ruban('bitume', SERVICE, 4.8); ruban('dalle', LONG, 3); ruban('gravier', TRAVERSE, 4.2); ruban('gravier', BAS, 5); lisse('dalle', [(12, 88), (24, 84), (32, 92), (46, 90), (40, 96), (28, 99), (16, 95)]); ruban('dalle', [(-122, 75), (-119, 78), (-106, 70), (-95, 62)], 2)
    lisse('copeaux', [(-46.6, 17), (-38, 9.4), (-31.5, 6.4), (-25.8, 13), (-24.6, 21), (-17, 28), (-13, 37), (-7.4, 48), (-4, 58), (-6, 65.6), (-13, 57), (-19, 47), (-23, 38), (-30, 31), (-38.6, 25.4)]); lisse('sable', [(-19, 40), (-14, 40), (-8, 49), (-5, 58), (-7, 64), (-13.4, 56), (-18, 47)]); aplat('copeaux', VALLON_S); lisse('copeaux', [(-38, 48), (-35, 44), (-29.6, 43), (-28.6, 53), (-34, 56)]); aplat('copeaux', [(-27.6, 58.4), (-23.6, 54.4), (-20, 59), (-24, 63.2)]); aplat('dalle', [(-35, 55), (-29, 52.6), (-27.4, 56), (-32, 58.6), (-37, 60), (-38.6, 56)]); aplat('dalle', [(5, 77), (9, 74.6), (11, 79), (7.4, 81)]); ruban('dalle', VALLON, 2.2)
    lisse('paillis', [(-17, 24), (-12, 26), (3, 60), (8, 72), (2, 73), (-4, 60), (-6, 48), (-12, 36)])
    # the winding playground
    aplat('copeaux', COPEAUX_O); aplat('copeaux', COPEAUX_E); aplat('sable', rond(12.4, 102.5, 6.0)); ruban('dalle', SERPENT, 2.1); aplat('sable', rond(6.6, 147, 6)); lisse('copeaux', [(22, 135), (28, 134), (30.6, 145), (28, 154), (18, 155.6), (8, 157), (12.6, 150), (18, 144)]); ruban('dalle', PENTE, 2.3)
    aplat('copeaux', [(26.6, 117), (29.8, 116), (34, 129.6), (29.6, 131)]); lisse('paillis', [(32, 118), (37, 126), (39.6, 132), (35, 133), (31.6, 121)]); ruban('gravier', OUEST1, 3.4); aplat('dalle', [(37, 100), (48, 97), (50, 122), (56, 130), (62, 150), (55, 152), (47.6, 140), (43, 126)]); aplat('herbe', rond(46.4, 131, 3.8, 9, -.28)); aplat('herbe', [(36, 141), (43, 140.6), (51, 151), (48, 154), (36, 153)])
    # pre-school: its inner yard, its gardens on the promenade
    aplat('dalle', [(-77, 89), (-59, 77.6), (-44, 100), (-50, 113.6), (-58, 116)]); ruban('dalle', [(-99, 106), (-93, 112)], 6); ruban('dalle', [(-72, 156), (-56, 151)], 3.4); aplat('dalle', [(-59, 151), (-52, 150), (-49.6, 161), (-56, 163)]); aplat('copeaux', [(-30, 91), (-22, 90), (-20, 97), (-27, 100)])
    aplat('jaune', [(-8.6, 184), (-1, 180), (3.4, 190), (1, 198), (-9, 206), (-18.6, 206.6), (-19.4, 199), (-9.6, 197)]); aplat('dalle', [(-14, 170), (-1, 167), (0, 180), (-8, 182)])
    # around the cultural centre
    aplat('dalle', [(-88, 212), (-69, 214), (-38, 205), (-19.4, 206), (-16, 215), (-50, 219), (-78, 256), (-84, 262), (-95, 294), (-62, 314), (-52, 320), (-42, 322), (-38, 300), (-22, 276), (-26, 270), (-8, 261), (6, 255), (4, 242), (0, 233), (13, 213), (8, 206), (3, 207), (-6, 222), (-16, 240), (-40, 270), (-60, 262)]); aplat('gravier', [(-78, 219), (-56, 219), (-50, 224), (-74, 253), (-79, 240)]); aplat('paillis', [(-64, 306), (-59, 303.6), (-58.6, 311)])
    for x, z, a, w in ((-220.6, 47.7, 1.5, 7), (-163.6, 72.4, .95, 7), (-142.3, 88.7, .95, 7), (-103.1, 140.3, .5, 7), (-90.7, 175.9, .1, 7), (-86, 241.9, 0, 7), (-95.3, 286.5, -.2, 8)):
        n = AVENUE[min(range(len(AVENUE)), key=lambda i: math.dist(AVENUE[i], (x, z)))]; i = AVENUE.index(n); b, c = AVENUE[max(0, i - 2)], AVENUE[min(len(AVENUE) - 1, i + 2)]; t = math.atan2(c[1] - b[1], c[0] - b[0])
        for j in range(6): u = (j - 2.5) * 1.15; aplat('ligne', QUATRE(n[0] - u * math.sin(t), n[1] + u * math.cos(t), t, 4, .55))
    # roofs, on top of all: moss, light edge, solar panels in rows with a gap to walk between
    for c, p in toits:
        aplat('bord', p.exterior.coords); g = p.buffer(-.45); [aplat(c, k.exterior.coords) for k in getattr(g, 'geoms', [g]) if not k.is_empty]
    if toits:
        aplat('blanc', BLANC_HALL)
        for P in PV:
            aplat('panneau', P); a, b = P[0], P[1]; L = math.dist(a, b); u = ((b[0] - a[0]) / L, (b[1] - a[1]) / L); v = (-u[1], u[0]); poly = Polygon(P)
            for sens, pas, w in ((0, 1.7, .16), (1, 1.05, .07)):
                e, f = (u, v) if sens == 0 else (v, u)
                for i in range(-60, 60):
                    l = LineString([(a[0] + f[0] * i * pas - e[0] * 60, a[1] + f[1] * i * pas - e[1] * 60), (a[0] + f[0] * i * pas + e[0] * 60, a[1] + f[1] * i * pas + e[1] * 60)]).intersection(poly)
                    if not l.is_empty and l.length > .4: ruban('trait', list(l.coords), w)
        for x, z in ((-46, 236), (-43, 239.6), (-47.6, 239.4), (-44, 242.6), (-32, 219), (-29.4, 227), (-24, 231)): aplat('blanc', QUATRE(x, z, .6, 2.6, 1.6)); aplat('verre', QUATRE(x, z, .6, 2, 1))
        for x, z, l in ((-122, -60, 7), (-108, -54, 12), (73, 117, 11), (66, 118, 3), (-24, 133, 4), (-22, 141, 4)): aplat('verre', QUATRE(x, z, .38 if z < 0 else 1.3 if l > 10 else -.2, l, 2.4))
    return im.resize((W, H), Image.LANCZOS), im, q


if __name__ == '__main__':
    im, _, _ = peindre(.5)
    if len(sys.argv) > 2:
        p = Image.open(sys.argv[2]).convert('RGB'); x0, z0, x1, z1 = CADRE; p = p.crop([int((x0 + 260) * 10), int((z0 + 160) * 10), int((x1 + 260) * 10), int((z1 + 160) * 10)]).resize(im.size); W = Image.new('RGB', (im.width * 2, im.height)); W.paste(im); W.paste(Image.blend(p, im, .35), (im.width, 0)); im = W
    im.save(sys.argv[1])
