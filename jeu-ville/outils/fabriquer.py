#!/usr/bin/env python3
"""Turns the real data of a city into the two files the page reads: villes/ID.bin.gz (buildings, ground heights, where one can walk, streets, trees, doors) and villes/ID-sol.webp (the ground seen from above).

  pip install --target /tmp/py shapely pyarrow numpy pillow mapbox_earcut scipy rasterio pyproj lxml ; export PYTHONPATH=/tmp/py ; cd FOLDER
  python3 …/outils-jeux/lieux/extraire.py 6.1215,49.6065,6.1390,49.6148 lux.json          the map (Overture / OpenStreetMap, ODbL)
  python3 …/jeu-ville/outils/batiments-lux.py ; python3 …/jeu-ville/outils/sol-lux.py             Luxembourg: true buildings (State, CC0) and ground by laser
  python3 …/outils-jeux/lieux/extraire.py 2.3300,48.8515,2.3540,48.8630 paris.json ; python3 …/jeu-ville/outils/sol-paris.py
  python3 …/jeu-ville/outils/fabriquer.py luxembourg paris ; python3 …/jeu-ville/outils/poser.py luxembourg paris      (always: sets the walls on the ground)

Metres, x = east, z = south, y = up. A building of Paris whose height nobody wrote gets one by its number of floors, or a common one: never tell it as a fact. villes.json holds the places that open onto games."""
import sys, os, json, math, gzip, random, struct
import numpy as np, mapbox_earcut as ec
from PIL import Image, ImageDraw, ImageFilter
from shapely.geometry import Polygon, LineString, Point, box
from shapely.strtree import STRtree
from scipy import ndimage as nd

ICI = os.path.dirname(os.path.abspath(__file__)); VILLES = json.load(open(ICI + '/villes.json', encoding='utf8'))
VIEUX, HAUSS, VERRE, PIERRE, ARDOISE, ZINC, PLAT, TUBES, CRISTAL, COMBLE, PONT = range(11)
LARGE = dict(trunk=15, primary=11, secondary=10, tertiary=8, residential=6.5, unclassified=6.5, living_street=6, service=4, motorway=9, cycleway=2.2, footway=2.6, path=2, steps=3, pedestrian=6, track=2.5, unknown=3)
VOITURES = {'trunk', 'primary', 'secondary', 'tertiary', 'residential', 'unclassified', 'living_street'}
PASTEL = [(236, 222, 196), (242, 232, 214), (229, 205, 170), (240, 214, 186), (222, 214, 200), (236, 226, 186), (216, 204, 190), (240, 224, 206), (206, 190, 168), (232, 200, 176)]
CREME = [(234, 222, 198), (226, 214, 190), (240, 230, 208), (222, 208, 182), (230, 220, 202)]
VERRES = [(176, 204, 224), (150, 186, 214), (196, 214, 222), (134, 170, 200), (206, 220, 214), (168, 196, 206), (120, 150, 176), (214, 222, 228)]      # the towers of a business district: glass, from pale to deep blue


def fabriquer(ident):
    V = VILLES[ident]; f = V['fichier']; FLEUVE = V.get('fleuve', ['river']); plus = {}; D = json.load(open(f + '.json', encoding='utf8')); W, H = V['demi']; pas = V['pas']; hasard = random.Random(5); lux = ident == 'luxembourg'
    # ---------- the ground
    mnt = np.load(f + '-mnt.npy').astype(float); mw, mh = mnt.shape[1], mnt.shape[0]; MW, MH = V.get('mnt') or ((700, 520) if lux else (mw * 2, mh * 2)); px = 2 * MW / mw
    def alt(x, z):
        c = (np.asarray(x) + MW) / px - .5; l = (np.asarray(z) + MH) / px - .5; return nd.map_coordinates(mnt, [np.atleast_1d(l), np.atleast_1d(c)], order=1, mode='nearest')
    nx, nz = 2 * W // pas + 1, 2 * H // pas + 1; gx, gz = np.meshgrid(-W + np.arange(nx) * pas, -H + np.arange(nz) * pas); ht = alt(gx.ravel(), gz.ravel()).reshape(nz, nx); base = float(ht.min())
    collines = []      # « collines »: a building whose roof one walks on (the Oslo opera) becomes a white hill of the ground, rising from its edge ([height, metres to reach it, how far its hall stands back]) ; the building itself shrinks to the hall on top
    if V.get('sous_terre'): D['batiments'] = [b_ for b_ in D['batiments'] if not b_.get('sous')]      # « sous_terre »: what is under the ground (a station) is not a house in the middle of the street
    for b_ in D['batiments']:
        if b_.get('n') in V.get('collines', {}) and len(b_['p']) > 3:
            h_, d_, r_ = V['collines'][b_['n']]; P_ = Polygon(b_['p']).buffer(0)
            if P_.area < 2000: continue
            collines.append(P_)
            for l_ in range(mh):
                for c_ in range(mw):
                    q_ = Point((c_ + .5) * px - MW, (l_ + .5) * px - MH)
                    if P_.contains(q_): t_ = min(1, P_.exterior.distance(q_) / d_); mnt[l_, c_] += h_ * t_ * t_ * (3 - 2 * t_)
            g_ = P_.buffer(-r_)
            if not g_.is_empty: b_['p'] = [list(q) for q in max(getattr(g_, 'geoms', [g_]), key=lambda q: q.area).exterior.coords]; b_.pop('trous', None)
    def sol(x, z):      # the same triangles as the page
        a, b = (x + W) / pas, (z + H) / pas; i, j = min(max(int(a), 0), nx - 2), min(max(int(b), 0), nz - 2); u, v = a - i, b - j; A, B, C, E = ht[j, i], ht[j, i + 1], ht[j + 1, i], ht[j + 1, i + 1]
        return A + (B - A) * u + (C - A) * v if u + v <= 1 else E + (C - E) * (1 - u) + (B - E) * (1 - v)
    cadre = box(-W, -H, W, H); dans = lambda p: abs(p[0]) < W - 3 and abs(p[1]) < H - 3

    fleuve = [Polygon(e['p'], e.get('trous')).buffer(0) for e in D['eau'] if e.get('c') in FLEUVE and not lux]
    enclos = next((Polygon(t['p']).buffer(0) for t in D['terrains'] if V.get('enclos') and t.get('n') == V['enclos'] and t.get('c') != 'fence' and len(t['p']) > 2), None)      # a fenced garden (the Jardin d'Acclimatation): one walks inside only, and no car runs anywhere on the map
    # ---------- the buildings: vertices are (x, y, z, u in bays, v in metres above the foot, style, tint)
    tuiles = {}; empreintes = []; noms = {}; marches = []
    def tuile(x, z): return tuiles.setdefault((int((x + W) // 160), int((z + H) // 160)), dict(v={}, i=[]))
    def face(T, P, style, teinte):      # P: rows x y z u v
        ids = []
        for p in P:
            k = (round(p[0] * 20), round((p[1] - base) * 20), round(p[2] * 20), round(p[3] * 100), round(p[4] * 50), style, *teinte); ids.append(T['v'].setdefault(k, len(T['v'])))
        return ids
    def tri(P2, trous=()):
        V2 = np.array(P2 + [q for t in trous for q in t], dtype=np.float64); fins = np.cumsum([len(P2)] + [len(t) for t in trous]).astype(np.uint32); return ec.triangulate_float64(V2, fins).reshape(-1, 3)
    def teinte_de(pal): c = hasard.choice(pal); k = hasard.uniform(.94, 1.04); return tuple(min(255, int(x * k)) for x in c)
    eglise = lambda n, c: bool((n and any(m in n for m in ('Église', 'Cathédrale', 'Notre-Dame', 'Saint-Michel', 'Sainte-Chapelle', 'Trinité', 'Saint-Alphonse', 'Saint-Jean-Baptiste', 'Temple', 'Kapell', 'Synagogue'))) and 'Hôtel' not in n or c in ('church', 'cathedral', 'chapel', 'synagogue'))
    over = [(Polygon(b['p'], b.get('trous')).buffer(0), b) for b in D['batiments'] if len(b['p']) > 2]
    for x_, z_, n_ in V.get('noms_ici', ()):      # a name given by us to a building that the map leaves without one (the two pagodas of Wenzhou): the one that holds this point, or the nearest
        min(over, key=lambda o: o[0].distance(Point(x_, z_)))[1]['n'] = n_
    if lux:
        arbre = STRtree([p for p, _ in over])
        for F in json.load(open('lux3d.json')):
            G = [Polygon([(p[0], p[2]) for p in q]).buffer(0) for k, q, _ in F if k == 'G' and len(q) > 2]; E = max(G, key=lambda g: g.area, default=None)
            if E is None or E.area < 6 or not dans(E.centroid.coords[0]): continue
            if E.geom_type != 'Polygon': E = max(E.geoms, key=lambda g: g.area)
            c = E.representative_point(); info = max(((over[i][0].intersection(E).area, over[i][1]) for i in arbre.query(E)), key=lambda x: x[0], default=(0, {})); info = info[1] if info[0] > .3 * E.area else {}
            pied = min(p[1] for k, q, _ in F for p in q); haut = max(p[1] for k, q, _ in F for p in q) - pied; T = tuile(c.x, c.y); saint = eglise(info.get('n'), info.get('c')); plats = sum(1 for k, q, _ in F if k == 'R' and max(p[1] for p in q) - min(p[1] for p in q) < .15); toits = sum(1 for s in F if s[0] == 'R')
            mur = PIERRE if saint else VERRE if haut > 13 and plats > .6 * toits else VIEUX; t = teinte_de([(214, 200, 176)] if saint else [(206, 214, 220), (190, 200, 208), (222, 220, 214)] if mur == VERRE else PASTEL); tt = teinte_de([(92, 96, 108), (104, 104, 112), (84, 88, 100), (120, 92, 80)])
            groupes = {}
            for k, q, trous in F:
                if k != 'W' or len(q) < 3: continue
                n = np.zeros(3)
                for a, b in zip(q, q[1:] + q[:1]): n += np.cross(a, b)
                l = math.hypot(n[0], n[2])
                if l < 1e-3: continue
                n = (n[0] / l, n[2] / l); a = round(math.degrees(math.atan2(n[1], n[0])) / 4); o = round((q[0][0] * n[0] + q[0][2] * n[1]) / .7); groupes.setdefault((a, o), []).append((q, trous, n))
            for l in groupes.values():
                n = l[0][2]; d = (-n[1], n[0]); s = [p[0] * d[0] + p[2] * d[1] for q, _, _ in l for p in q]; s0, L = min(s), max(s) - min(s); b = max(1, round(L / 2.8)); m = b / L if L > 1.7 else 0
                for q, trous, _ in l:
                    A = [(p[0], p[1], p[2], (p[0] * d[0] + p[2] * d[1] - s0) * m, p[1] - pied) for r in [q] + trous for p in r]; ids = face(T, A, mur, t)
                    T['i'] += [ids[i] for i in (tri([(p[0] * d[0] + p[2] * d[1], p[1]) for p in q], [[(p[0] * d[0] + p[2] * d[1], p[1]) for p in r] for r in trous]).ravel())]
            for k, q, trous in F:
                if k != 'R' or len(q) < 3: continue
                plat = max(p[1] for p in q) - min(p[1] for p in q) < .15; ids = face(T, [(p[0], p[1], p[2], 0, 0) for r in [q] + trous for p in r], PLAT if plat else ARDOISE, (176, 172, 166) if plat else tt); T['i'] += [ids[i] for i in tri([(p[0], p[2]) for p in q], [[(p[0], p[2]) for p in r] for r in trous]).ravel()]
            empreintes.append(E)
            if info.get('n'): noms.setdefault(info['n'], []).append((E, pied, haut))
    elif V.get('batir'):      # a city whose buildings are made elsewhere, from what the mappers wrote about each roof (outils/orient.py)
        plus = __import__(V['batir']).batir(dict(V=V, D=D, W=W, H=H, base=base, sol=sol, dans=dans, hasard=hasard, over=over, tuile=tuile, face=face, tri=tri, empreintes=empreintes, noms=noms))
    else:
        entiers = [(p, b) for p, b in over if not b.get('part')]; morceaux = [(p, b) for p, b in over if b.get('part')]; dedans = STRtree([p for p, _ in morceaux])
        fin = [0]
        def bloc(P, b, bas, haut, mur, toit, t, tt, pied, retrait, monte):
            if P.geom_type != 'Polygon': P = max(P.geoms, key=lambda g: g.area)
            P = P if fin[0] else P.simplify(.35)      # fin: a column, a statue, drawn as it is given
            if P.is_empty or P.geom_type != 'Polygon' or P.area < (.03 if fin[0] == 2 else .3 if fin[0] else 6): return
            T = tuile(P.centroid.x, P.centroid.y); rings = [list(P.exterior.coords)[:-1]] + [list(r.coords)[:-1] for r in P.interiors if Polygon(r).area > 9]
            aire = lambda r: sum(a[0] * b[1] - b[0] * a[1] for a, b in zip(r, r[1:] + r[:1])); rings = [r if (aire(r) > 0) == (i == 0) else r[::-1] for i, r in enumerate(rings)]
            def rentrer(r, d):
                R = []
                for i, p in enumerate(r):
                    a, c = r[i - 1], r[(i + 1) % len(r)]; u = (p[0] - a[0], p[1] - a[1]); v = (c[0] - p[0], c[1] - p[1]); lu, lv = math.hypot(*u) or 1, math.hypot(*v) or 1; n1, n2 = (-u[1] / lu, u[0] / lu), (-v[1] / lv, v[0] / lv); k = 1 + n1[0] * n2[0] + n1[1] * n2[1]; k = min(1 / k if k > .05 else 3, 2.2); R.append((p[0] + (n1[0] + n2[0]) * d * k, p[1] + (n1[1] + n2[1]) * d * k))
                return R
            hauts, dd = rings, 0
            for d in ([retrait, retrait * .6, retrait * .3] if retrait else []):
                h2 = [rentrer(r, d) for r in rings]; Q = Polygon(h2[0], h2[1:])
                if Q.is_valid and .02 * P.area < Q.area < P.area: hauts, dd = h2, d; break
            y0, y1 = pied + bas, pied + haut; y2 = y1 + (monte * dd / retrait if dd else 0)
            for r, h2 in zip(rings, hauts):
                tour = sum(math.hypot(q[0] - p[0], q[1] - p[1]) for p, q in zip(r, r[1:] + r[:1])); suite = moderne and mur == VERRE and max(1, round(tour / 2.7)) / tour; u0 = 0      # a round tower is made of short walls: its windows follow one another all the way round
                for i, p in enumerate(r):
                    q, a, c = r[(i + 1) % len(r)], h2[i], h2[(i + 1) % len(r)]; L = math.hypot(q[0] - p[0], q[1] - p[1])
                    if L < .05: continue
                    m = max(1, round(L / 2.7)) if L > 1.7 else 0
                    if suite: m = L * suite
                    ids = face(T, [(p[0], y0, p[1], u0, bas), (q[0], y0, q[1], u0 + m, bas), (q[0], y1, q[1], u0 + m, haut), (p[0], y1, p[1], u0, haut)], mur, t)
                    if suite: u0 = (u0 + m) % 100
                    T['i'] += [ids[0], ids[2], ids[1], ids[0], ids[3], ids[2]]
                    if dd: ids = face(T, [(p[0], y1, p[1], 0, 0), (q[0], y1, q[1], m, 0), (c[0], y2, c[1], m, y2 - y1), (a[0], y2, a[1], 0, y2 - y1)], toit, tt); T['i'] += [ids[0], ids[2], ids[1], ids[0], ids[3], ids[2]]
            ids = face(T, [(p[0], y2, p[1], 0, 0) for r in hauts for p in r], CRISTAL if mur == CRISTAL else PLAT, tt if toit != PLAT else (188, 184, 176)); T['i'] += [ids[i] for i in tri(hauts[0], hauts[1:]).ravel()]
        moderne = V.get('moderne'); creux, voutes, sans = (set(V.get(k, ())) for k in ('creux', 'voutes', 'sans')); cx = lambda a, b: a[0] * b[1] - a[1] * b[0]; signe = np.sign(cx(*(lambda q: (q[1] - q[0], q[2] - q[0]))(np.array([(0, 0), (4, 0), (4, 4), (0, 4)], float)[tri([(0, 0), (4, 0), (4, 4), (0, 4)])[0]])))      # the way earcut turns a roof
        def creuser(E, b, parts, n):      # a building that one walks through (the Grande Arche): its steps become the ground, its legs are the walls, its roof hangs above the void
            ref = float(np.median([sol(*p) for p in E.exterior.coords])); T = tuile(E.centroid.x, E.centroid.y); blanc = (238, 236, 230)
            for p, q in sorted(parts, key=lambda x: x[1].get('h') or 0):
                h, bas = q.get('h') or 0, q.get('min') or 0
                if not bas and 0 < h < 12:      # a step: the net of the ground goes up
                    x0, z0, x1, z1 = p.bounds
                    for j in range(max(0, int((z0 + H) / pas)), min(nz, int((z1 + H) / pas) + 2)):
                        for i in range(max(0, int((x0 + W) / pas)), min(nx, int((x1 + W) / pas) + 2)):
                            if p.contains(Point(-W + i * pas, -H + j * pas)): ht[j, i] = max(ht[j, i], ref + h)
                    marches.append(p)
                elif h >= 12:
                    g = p if p.geom_type == 'Polygon' else max(p.geoms, key=lambda g: g.area); bloc(g, q, bas, h, PLAT, PLAT, blanc, blanc, ref, 0, 0)      # smooth and white: PIERRE would draw the windows of a church
                    if bas:      # seen from below
                        R = list(g.simplify(.35).exterior.coords)[:-1]; ids = face(T, [(x, ref + bas, z, 0, 0) for x, z in R], PLAT, (214, 212, 206)); T['i'] += [ids[i] for i in tri(R)[:, ::-1].ravel()]
                    else: empreintes.append(g); noms.setdefault(n, []).append((g, ref, h))
        def vouter(E, b, n, pied, haut):      # a shell on three feet (the CNIT): the roof comes down to the ground at the three corners, each side is an arch of glass
            from scipy.spatial import Delaunay
            import itertools
            C = list(E.convex_hull.simplify(2).exterior.coords)[:-1]; A3 = max(itertools.combinations(C, 3), key=lambda t: abs(cx(np.subtract(t[1], t[0]), np.subtract(t[2], t[0])))); M = np.linalg.inv(np.array([[A3[0][0], A3[1][0], A3[2][0]], [A3[0][1], A3[1][1], A3[2][1]], [1, 1, 1]], float))
            def h(p): u, v, w = np.clip(M @ np.array([p[0], p[1], 1.]), 0, 1); return haut * math.sqrt(min(1, 3 * (u * v + v * w + w * u)))
            bord = [E.exterior.interpolate(d).coords[0] for d in np.arange(0, E.exterior.length, 5)]; x0, z0, x1, z1 = E.bounds; dedans_ = [(x, z) for x in np.arange(x0, x1, 9) for z in np.arange(z0, z1, 9) if E.buffer(-3).contains(Point(x, z))]; R = bord + dedans_; T = tuile(E.centroid.x, E.centroid.y); beton = (236, 234, 228)
            tris = [t for t in Delaunay(np.array(R)).simplices if E.buffer(.5).contains(Point(np.mean([R[i] for i in t], axis=0)))]; ids = face(T, [(p[0], pied + h(p) + .3, p[1], 0, 0) for p in R], PLAT, beton)
            for t in tris:
                a, b2, c2 = (np.array(R[i]) for i in t); t = t if np.sign(cx(b2 - a, c2 - a)) == signe else t[::-1]; T['i'] += [ids[i] for i in t]
            u0 = 0
            for p, q in zip(bord, bord[1:] + bord[:1]):      # the glass under the arch
                L = math.dist(p, q); hp, hq = h(p), h(q); u0, u1 = u0 + L / 2.5, u0
                if max(hp, hq) < .5: continue
                ids = face(T, [(p[0], pied, p[1], u1, 0), (q[0], pied, q[1], u0, 0), (q[0], pied + hq + .3, q[1], u0, hq), (p[0], pied + hp + .3, p[1], u1, hp)], VERRE, (206, 220, 228)); o = (aire_(list(E.exterior.coords)[:-1]) > 0); T['i'] += [ids[i] for i in ((0, 2, 1, 0, 3, 2) if o else (0, 1, 2, 0, 2, 3))]
        # ---------- old stones in their true shape (Rome): an amphitheatre, triumphal arches, a column
        def devant(T, ids, P3, I, dehors):      # triangles turned so that their face looks the way of « dehors » (x, y, z)
            for a3, b3, c3 in I:
                nrm = np.cross(np.subtract(P3[b3], P3[a3]), np.subtract(P3[c3], P3[a3])); T['i'] += [ids[a3], ids[b3], ids[c3]] if nrm @ np.array(dehors, float) > 0 else [ids[a3], ids[c3], ids[b3]]
        def panneau(T, A, B, y0, y1, trous, t, dehors, mur=PLAT):      # a wall from A to B, between two heights, with arched openings [(centre along the wall, width, height, sill)] ; a sill of 0 is a door down to the ground
            L = math.dist(A, B); ux, uz = (B[0] - A[0]) / L, (B[1] - A[1]) / L; bord = [(0, 0)]; dedans_ = []
            for c, w, h, appui in sorted(trous):
                r = w / 2; hs = max(appui + .1, appui + h - r); voute = [(c - r * math.cos(k * math.pi / 6), hs + r * math.sin(k * math.pi / 6)) for k in range(7)]
                if appui <= 0: bord += [(c - r, 0)] + voute + [(c + r, 0)]
                else: dedans_.append([(c - r, appui)] + voute + [(c + r, appui)])
            bord += [(L, 0), (L, y1 - y0), (0, y1 - y0)]; P2 = bord + [p for r in dedans_ for p in r]; P3 = [(A[0] + ux * q[0], y0 + q[1], A[1] + uz * q[0]) for q in P2]
            devant(T, face(T, [(x, y, z, q[0] / 2.7, q[1]) for (x, y, z), q in zip(P3, P2)], mur, t), P3, tri(bord, dedans_), dehors)
        def quad(T, P3, t, dehors, mur=PLAT): devant(T, face(T, [(x, y, z, 0, 0) for x, y, z in P3], mur, t), P3, [(0, 1, 2), (0, 2, 3)], dehors)
        def arene(E, b, n):      # the Colosseum: an oval ring of arcades, three storeys and an attic where the outer wall still stands, lower where only the inner ring is left ; the seats slope down to the arena
            c = np.array(E.centroid.coords[0]); R4 = np.array(E.minimum_rotated_rectangle.exterior.coords[:4]); e1, e2 = R4[1] - R4[0], R4[2] - R4[1]; ua = e1 if np.linalg.norm(e1) > np.linalg.norm(e2) else e2; ua = ua / np.linalg.norm(ua); ub = np.array([-ua[1], ua[0]])
            A_, B_, etages, attique = V.get('arene_axes', [94.5, 78, 43, 27])[:2], V.get('arene_axes', [94.5, 78, 43, 27])[2:], [10.5, 11.8, 11.7], 14; N = max(24, round(E.exterior.length / 6.8)); pts = [np.array(E.exterior.interpolate(i / N, normalized=True).coords[0]) for i in range(N)]
            seuil = sorted(p[1] for p in pts)[int(N * 31 / 80)]; grand = [p[1] < seuil for p in pts];      # the outer wall still stands on the north side: 31 arches out of 80
            ref = float(np.median([sol(*p) for p in pts])); T = tuile(*c)
            trav, sombre, brique, sable = (226, 210, 182), (84, 70, 60), (190, 160, 132), (214, 190, 140); rentre = [p + (c - p) / np.linalg.norm(c - p) * 3.2 for p in pts]; th = [math.atan2((p - c) @ ub / A_[1], (p - c) @ ua / A_[0]) for p in pts]; piste = [c + ua * B_[0] * math.cos(a) + ub * B_[1] * math.sin(a) for a in th]
            sommet = lambda i: sum(etages) + (attique if grand[i] else 0)
            for i in range(N):
                j = (i + 1) % N; p, q = pts[i], pts[j]; L = math.dist(p, q); m = (p + q) / 2; d = m - c; d = d / np.linalg.norm(d); out = (d[0], 0, d[1]); dans = (-d[0], 0, -d[1]); y = ref; h = min(sommet(i), sommet(j)) if grand[i] != grand[j] else sommet(i); haute = grand[i] and grand[j]
                for k, e in enumerate(etages):
                    panneau(T, p, q, y, y + e, [(L / 2, min(4.2, L - 1.6), 7.05 if k == 0 else 6.45, .02 if k == 0 else 1.2)], tuple(int(v * (1 - .03 * k)) for v in trav), out); y += e
                if haute: panneau(T, p, q, y, y + attique, [(L / 2, 1.3, 2.2, 6.5)] if i % 2 else [], (232, 216, 190), out)
                a2, b2 = rentre[i], rentre[j]; quad(T, [(a2[0], ref, a2[1]), (b2[0], ref, b2[1]), (b2[0], ref + h, b2[1]), (a2[0], ref + h, a2[1])], sombre, out)      # the shadow behind the arches
                quad(T, [(p[0], ref + h, p[1]), (q[0], ref + h, q[1]), (b2[0], ref + h, b2[1]), (a2[0], ref + h, a2[1])], trav, (0, 1, 0))
                hg = ref + h - 7; quad(T, [(a2[0], hg, a2[1]), (b2[0], hg, b2[1]), (b2[0], ref + h, b2[1]), (a2[0], ref + h, a2[1])], trav, dans)
                a3, b3 = piste[i], piste[j]; quad(T, [(a2[0], hg, a2[1]), (b2[0], hg, b2[1]), (b3[0], ref + 4.5, b3[1]), (a3[0], ref + 4.5, a3[1])], brique if i % 2 else (198, 170, 142), (0, 1, 0))      # the seats
                quad(T, [(a3[0], ref + .15, a3[1]), (b3[0], ref + .15, b3[1]), (b3[0], ref + 4.5, b3[1]), (a3[0], ref + 4.5, a3[1])], trav, dans)
                if grand[i] != grand[j]:      # where the tall wall stops: its cut end, both ways
                    g_, r_ = (q, b2) if grand[j] else (p, a2); bout = [(g_[0], ref + sum(etages), g_[1]), (r_[0], ref + sum(etages), r_[1]), (r_[0], ref + sum(etages) + attique, r_[1]), (g_[0], ref + sum(etages) + attique, g_[1])]; t2 = q - p; t2 = t2 / np.linalg.norm(t2); quad(T, bout, (206, 150, 110), (t2[0], 0, t2[1])); quad(T, bout, (206, 150, 110), (-t2[0], 0, -t2[1]))
            R = [(float(p[0]), float(p[1])) for p in piste]; ids = face(T, [(x, ref + .15, z, 0, 0) for x, z in R], PLAT, sable); devant(T, ids, [(x, 0, z) for x, z in R], tri(R), (0, 1, 0))
            empreintes.append(E); noms.setdefault(n, []).append((E, ref, sum(etages)))
        def arc(E, b, n, haut, baies):      # a triumphal arch: one passes under it
            R4 = np.array(E.minimum_rotated_rectangle.exterior.coords[:4]); R4 = R4 if np.linalg.norm(R4[1] - R4[0]) > np.linalg.norm(R4[2] - R4[1]) else np.roll(R4, -1, axis=0); A0, B0, B1, A1 = R4; Lg = np.linalg.norm(B0 - A0); u = (B0 - A0) / Lg; w_ = A1 - A0; prof = np.linalg.norm(w_); w_ = w_ / prof; c = R4.mean(0)
            ref = float(min(sol(*p) for p in R4)) - .2; T = tuile(*c); marbre = (236, 228, 212); ombre = (150, 138, 122); jeu_ = (Lg - sum(x[0] for x in baies)) / (len(baies) + 1); trous = []; s = 0
            for lw, lh in baies: s += jeu_; trous.append((s + lw / 2, lw, lh, 0)); s += lw
            for P0, P1, sens in ((A0, B0, -w_), (A1, B1, w_)): panneau(T, P0, P1, ref, ref + haut, trous, marbre, (sens[0], 0, sens[1]))
            for P0, P1, sens in ((A0, A1, -u), (B0, B1, u)): quad(T, [(P0[0], ref, P0[1]), (P1[0], ref, P1[1]), (P1[0], ref + haut, P1[1]), (P0[0], ref + haut, P0[1])], marbre, (sens[0], 0, sens[1]))
            quad(T, [(A0[0], ref + haut, A0[1]), (B0[0], ref + haut, B0[1]), (B1[0], ref + haut, B1[1]), (A1[0], ref + haut, A1[1])], marbre, (0, 1, 0))
            for cc, lw, lh, _ in trous:      # under each opening: two sides and the vault
                r = lw / 2; hs = lh - r; prof_ = [(cc - r, 0)] + [(cc - r * math.cos(k * math.pi / 6), hs + r * math.sin(k * math.pi / 6)) for k in range(7)] + [(cc + r, 0)]
                for (s0, y0), (s1, y1) in zip(prof_, prof_[1:]):
                    p0, p1 = A0 + u * s0, A0 + u * s1; mil = ((s0 + s1) / 2 - cc, (y0 + y1) / 2 - hs); vers = (-mil[0] * u[0], -max(mil[1], 0) - .01, -mil[0] * u[1]); quad(T, [(p0[0], ref + y0, p0[1]), (p1[0], ref + y1, p1[1]), (p1[0] + w_[0] * prof, ref + y1, p1[1] + w_[1] * prof), (p0[0] + w_[0] * prof, ref + y0, p0[1] + w_[1] * prof)], ombre, vers)
            s = 0
            for k in range(len(baies) + 1):      # the piers: the only walls
                a = s; s += jeu_; e = s; s += baies[k][0] if k < len(baies) else 0; pile = Polygon([A0 + u * a, A0 + u * e, A0 + u * e + w_ * prof, A0 + u * a + w_ * prof]); empreintes.append(pile)
            noms.setdefault(n, []).append((E, ref, haut))
        def fut(E, b, n, haut, diam, large, socle):      # a column alone on its base, a statue at the top
            c = E.centroid; ref = sol(c.x, c.y) - .2; marbre = (238, 232, 220); carre = Polygon([(c.x - large / 2, c.y - large / 2), (c.x + large / 2, c.y - large / 2), (c.x + large / 2, c.y + large / 2), (c.x - large / 2, c.y + large / 2)]); rond = lambda r, k=14: Polygon([(c.x + r * math.cos(i * 2 * math.pi / k), c.y + r * math.sin(i * 2 * math.pi / k)) for i in range(k)])
            bloc(carre, b, 0, socle, PLAT, PLAT, marbre, marbre, ref, 0, 0); bloc(rond(diam / 2), b, socle, haut - 4.4, PLAT, PLAT, marbre, marbre, ref, 0, 0); bloc(rond(diam / 2 + .7, 8), b, haut - 5.4, haut - 4.4, PLAT, PLAT, marbre, marbre, ref, 0, 0); fin[0] = 1; bloc(rond(.75, 8), b, haut - 4.4, haut, PLAT, PLAT, (92, 110, 96), (92, 110, 96), ref, 0, 0); fin[0] = 0
            empreintes.append(carre); noms.setdefault(n, []).append((carre, ref, haut))
        def roue(E, b, n, haut, diam):      # a great observation wheel (the London Eye): a thin rim standing in the plane of its long outline, spokes, one cabin per segment, two legs on one side ; one walks under it
            c = np.array(E.centroid.coords[0]); R4 = np.array(E.minimum_rotated_rectangle.exterior.coords[:4]); e1, e2 = R4[1] - R4[0], R4[2] - R4[1]; ua = e1 if np.linalg.norm(e1) > np.linalg.norm(e2) else e2; ua = ua / np.linalg.norm(ua); ub = np.array([-ua[1], ua[0]])
            if sol(*(c - ub * 34)) > sol(*(c + ub * 34)): ub = -ub      # the legs stand on the bank, the wheel hangs over the water
            ref = sol(*(c + ub * 34)) - .2; R = diam / 2; hy = ref + haut - R; T = tuile(*c); blanc, verre, N = (236, 238, 240), (150, 190, 214), V.get('roue_cabines', 32)
            pt = lambda r, a_, w=0: (c[0] + ua[0] * r * math.cos(a_) + ub[0] * w, hy + r * math.sin(a_), c[1] + ua[1] * r * math.cos(a_) + ub[1] * w); d3 = lambda v, y=0: (v[0], y, v[1])
            def barre(p, q, e, t):      # a beam of square section between two points
                p, q = np.array(p, float), np.array(q, float); u = (q - p) / np.linalg.norm(q - p); k = np.cross(u, (0, 1, 0)); k = k / np.linalg.norm(k) if np.linalg.norm(k) > .01 else np.array((1., 0, 0)); m = np.cross(u, k)
                for x_, y_ in ((k, m), (m, -k), (-k, -m), (-m, k)): quad(T, [tuple(p + (x_ + y_) * e / 2), tuple(q + (x_ + y_) * e / 2), tuple(q + (x_ - y_) * e / 2), tuple(p + (x_ - y_) * e / 2)], t, tuple(x_))
            for i in range(N):
                a0, a1 = i * 2 * math.pi / N, (i + 1) * 2 * math.pi / N; barre(pt(R, a0, -1.1), pt(R, a1, -1.1), .8, blanc); barre(pt(R, a0, 1.1), pt(R, a1, 1.1), .8, blanc); barre(pt(R, a0, -1.1), pt(R, a0, 1.1), .5, blanc)
                if i % 2 == 0: barre(pt(2, a0), pt(R, a0), .3, blanc)
                o = np.array(pt(R + 3.2, a0)); [quad(T, [tuple(o + g * 2 * np.array(q_)) for q_ in Q], verre, tuple(g * np.array(D_))) for D_, Q in (((0, 1, 0), [(-1, 1, -1), (1, 1, -1), (1, 1, 1), (-1, 1, 1)]), ((1, 0, 0), [(1, -1, -1), (1, 1, -1), (1, 1, 1), (1, -1, 1)]), ((0, 0, 1), [(-1, -1, 1), (1, -1, 1), (1, 1, 1), (-1, 1, 1)])) for g in (1, -1)]
            barre(pt(0, 0, -4), pt(0, 0, 14), 2.4, blanc)
            for s_ in (-1, 1):
                pied = c + ub * 34 + ua * s_ * 16; barre((c[0] + ub[0] * 13, hy, c[1] + ub[1] * 13), (pied[0], sol(*pied) - .2, pied[1]), 2.2, blanc); P_ = Point(*pied).buffer(2.2, 2); empreintes.append(P_); noms.setdefault(n, []).append((P_, ref, haut))
        def horloge(E, b, n, haut):      # a clock tower (the Elizabeth Tower): a plain stone shaft, a wider stage with one dial on each of its four faces, a pointed roof
            c = np.array(E.centroid.coords[0]); R4 = np.array(E.minimum_rotated_rectangle.exterior.coords[:4]); ua = (R4[1] - R4[0]) / np.linalg.norm(R4[1] - R4[0]); ub = np.array([-ua[1], ua[0]]); r = (np.linalg.norm(R4[1] - R4[0]) + np.linalg.norm(R4[2] - R4[1])) / 4
            ref = min(sol(*p) for p in E.exterior.coords) - .2; T = tuile(*c); pierre_, toit_, cadran, or_, noir = (208, 188, 142), (86, 92, 102), (246, 243, 232), (198, 162, 72), (40, 42, 52); carre = lambda k: Polygon([tuple(c + ua * k * i + ub * k * j) for i, j in ((-1, -1), (1, -1), (1, 1), (-1, 1))])
            y1, y2, y3 = haut * .57, haut * .72, haut * .79; bloc(carre(r), b, 0, y1, PLAT, PLAT, pierre_, pierre_, ref, 0, 0); bloc(carre(r + .9), b, y1, y2, PLAT, PLAT, pierre_, pierre_, ref, 0, 0); bloc(carre(r * .8), b, y2, y3, PLAT, PLAT, toit_, toit_, ref, 0, 0)
            som = (c[0], ref + haut, c[1]); coin = [tuple(c + ua * r * i + ub * r * j) for i, j in ((-1, -1), (1, -1), (1, 1), (-1, 1))]
            for i in range(4):
                p, q = coin[i], coin[(i + 1) % 4]; P3 = [(p[0], ref + y3, p[1]), (q[0], ref + y3, q[1]), som]; m = ((p[0] + q[0]) / 2 - c[0], 0, (p[1] + q[1]) / 2 - c[1]); devant(T, face(T, [(x, y, z, 0, 0) for x, y, z in P3], PLAT, toit_), P3, [(0, 1, 2)], (m[0], r, m[2]))
            for u, w in ((ua, ub), (ub, -ua), (-ua, -ub), (-ub, ua)):      # u: the way the dial looks, w: along the wall
                o = np.array((c[0] + u[0] * (r + .9), ref + (y1 + y2) / 2, c[1] + u[1] * (r + .9))); U, W_ = np.array((u[0], 0, u[1])), np.array((w[0], 0, w[1])); Y = np.array((0, 1., 0)); rd = min(r * .82, (y2 - y1) * .42)
                for k, (ray, t) in enumerate(((rd, or_), (rd * .88, cadran))):
                    P3 = [tuple(o + U * (.08 + .08 * k) + (W_ * math.cos(a_ * math.pi / 8) + Y * math.sin(a_ * math.pi / 8)) * ray) for a_ in range(16)]; devant(T, face(T, [(x, y, z, 0, 0) for x, y, z in P3], PLAT, t), P3, [(0, j, j + 1) for j in range(1, 15)], tuple(U))
                for ang, lon_, ep in ((math.pi / 2 - .5, rd * .78, .22), (math.pi / 2 + 2.2, rd * .5, .3)):      # the two hands: a little after ten to one, a time chosen by us
                    d_ = W_ * math.cos(ang) + Y * math.sin(ang); e_ = W_ * -math.sin(ang) + Y * math.cos(ang); quad(T, [tuple(o + U * .24 + e_ * ep), tuple(o + U * .24 + d_ * lon_ + e_ * ep * .5), tuple(o + U * .24 + d_ * lon_ - e_ * ep * .5), tuple(o + U * .24 - e_ * ep)], noir, tuple(U))
            empreintes.append(carre(r)); noms.setdefault(n, []).append((carre(r), ref, haut))
        def temple(E, b, n, haut):      # an ancient temple: a base, a room of plain stone, columns all around (as many as the outline allows, one every 3 m or so), a beam and a low roof
            c = E.centroid; ref = min(sol(*p) for p in list(E.exterior.coords)[::2]) - .2; pierre_ = (226, 214, 190); ombre_ = (186, 170, 142); haut = haut or b.get('h') or 14; y0, y1 = 1.5, haut - 1.6
            bloc(E, b, 0, y0, PLAT, PLAT, ombre_, ombre_, ref, 0, 0); piece = E.buffer(-2.4, join_style=2); piece = piece if piece.geom_type == 'Polygon' and piece.area > 12 else E.buffer(-1.2, join_style=2)
            if piece.geom_type == 'Polygon' and not piece.is_empty: bloc(piece, b, y0, y1, PLAT, PLAT, ombre_, ombre_, ref, 0, 0)
            tour = E.buffer(-.75, join_style=2).exterior if E.buffer(-.75).geom_type == 'Polygon' else E.exterior; k = max(6, round(tour.length / 3.1))
            for i in range(k):
                q = tour.interpolate(i * tour.length / k); fin[0] = 1; bloc(Polygon([(q.x + .55 * math.cos(j * math.pi / 4), q.y + .55 * math.sin(j * math.pi / 4)) for j in range(8)]), b, y0, y1, PLAT, PLAT, pierre_, pierre_, ref, 0, 0); fin[0] = 0
            bloc(E, b, y1, haut, PLAT, PLAT, pierre_, pierre_, ref, 0, 0); toit_ = E.buffer(-1.4, join_style=2)
            if toit_.geom_type == 'Polygon' and not toit_.is_empty: bloc(toit_, b, haut, haut + .9, PLAT, PLAT, (196, 112, 76), (196, 112, 76), ref, 0, 0)
            empreintes.append(E); noms.setdefault(n, []).append((E, ref, haut))
        voies = []      # the little train: its track is drawn on the ground (ballast, sleepers, two rails), and kept in the heading for the train that runs on it
        for r in D.get('rails', []):
            if V.get('train') and r.get('n') == V['train'] and not r.get('t'):
                for q in getattr(LineString(r['p']).intersection(cadre.buffer(-4)), 'geoms', [LineString(r['p']).intersection(cadre.buffer(-4))]):
                    if q.geom_type == 'LineString' and q.length > 3: voies.append(q)
        couloir = __import__("shapely.ops").ops.unary_union([q.buffer(2.3, cap_style=2) for q in voies]) if voies else None      # a building the track runs through (the station hall) is left open along the track: a roof only
        def portique(E, b, n, haut, nb, hcol, hatt):      # a gate of columns with a flat top (the Brandenburg Gate): nb passages between piers, a beam, an attic, and on it a chariot with four horses ; haut counts the chariot
            R4 = np.array(E.minimum_rotated_rectangle.exterior.coords[:4]); R4 = R4 if np.linalg.norm(R4[1] - R4[0]) > np.linalg.norm(R4[2] - R4[1]) else np.roll(R4, -1, axis=0); A0, B0, B1, A1 = R4; Lg = np.linalg.norm(B0 - A0); u = (B0 - A0) / Lg; w_ = A1 - A0; prof = np.linalg.norm(w_); w_ = w_ / prof; c = R4.mean(0)
            ref = float(min(sol(*q) for q in R4)) - .2; pierre = (230, 218, 192); clair = (238, 228, 206); bronze = (104, 150, 132); pw = Lg * .07; pas_ = (Lg - (nb + 1) * pw) / (nb + .35); s = 0
            rect = lambda s0, s1, d0=0., d1=1.: Polygon([A0 + u * s0 + w_ * prof * d0, A0 + u * s1 + w_ * prof * d0, A0 + u * s1 + w_ * prof * d1, A0 + u * s0 + w_ * prof * d1])
            fin[0] = 1
            for k in range(nb + 1):      # the piers: the only walls, a column at each end
                pile = rect(s, s + pw, .12, .88); bloc(pile, b, 0, hcol, PLAT, PLAT, pierre, pierre, ref, 0, 0); empreintes.append(pile)
                for d in (.06, .94): q = A0 + u * (s + pw / 2) + w_ * prof * d; bloc(Point(q).buffer(pw * .42, 3), b, 0, hcol, PLAT, PLAT, clair, clair, ref, 0, 0)
                s += pw + (pas_ * 1.35 if k == nb // 2 else pas_)
            bloc(rect(0, Lg), b, hcol, hatt - (hatt - hcol) * .4, PLAT, PLAT, clair, clair, ref, 0, 0); bloc(rect(Lg * .04, Lg * .96, .06, .94), b, hatt - (hatt - hcol) * .4, hatt, PLAT, PLAT, pierre, pierre, ref, 0, 0); bloc(rect(Lg * .36, Lg * .64, .1, .9), b, hatt, hatt + .9, PLAT, PLAT, clair, clair, ref, 0, 0)
            est = w_ if w_[0] > 0 else -w_; m = c; y = hatt + .9; k_ = (haut - y) / 5.2; fin[0] = 2; u = u * 1.5; est = est * 1.5      # the chariot looks east, down the avenue
            carre = lambda q, du, de, lu, le: Polygon([q + u * (du - lu / 2) + est * (de - le / 2), q + u * (du + lu / 2) + est * (de - le / 2), q + u * (du + lu / 2) + est * (de + le / 2), q + u * (du - lu / 2) + est * (de + le / 2)])
            bloc(carre(m, 0, -1.6 * k_, 2.2 * k_, 1.6 * k_), b, y + .5 * k_, y + 1.7 * k_, PLAT, PLAT, bronze, bronze, ref, 0, 0); bloc(carre(m, 0, -1.6 * k_, .8 * k_, .7 * k_), b, y + 1.7 * k_, y + 4.2 * k_, PLAT, PLAT, bronze, bronze, ref, 0, 0); bloc(carre(m, 0, -1.6 * k_, .5 * k_, .5 * k_), b, y + 4.2 * k_, y + 4.9 * k_, PLAT, PLAT, bronze, bronze, ref, 0, 0); bloc(carre(m, .7 * k_, -1.3 * k_, .16 * k_, .16 * k_), b, y + 3 * k_, y + 5.2 * k_, PLAT, PLAT, bronze, bronze, ref, 0, 0)
            for du in (-2.4, -.8, .8, 2.4):      # four horses side by side: legs, body, neck and head
                for de in (.3, 1.9): bloc(carre(m, du * k_, de * k_, .5 * k_, .4 * k_), b, y, y + 1.5 * k_, PLAT, PLAT, bronze, bronze, ref, 0, 0)
                bloc(carre(m, du * k_, 1.1 * k_, .8 * k_, 2.4 * k_), b, y + 1.4 * k_, y + 2.5 * k_, PLAT, PLAT, bronze, bronze, ref, 0, 0); bloc(carre(m, du * k_, 2.3 * k_, .5 * k_, .7 * k_), b, y + 2.4 * k_, y + 3.5 * k_, PLAT, PLAT, bronze, bronze, ref, 0, 0); bloc(carre(m, du * k_, 2.8 * k_, .4 * k_, .9 * k_), b, y + 3.1 * k_, y + 3.7 * k_, PLAT, PLAT, bronze, bronze, ref, 0, 0)
            fin[0] = 0; noms.setdefault(n, []).append((E, ref, haut))
        def coupole(c, y0, r, h):      # a dome of glass on a roof (the Reichstag)
            T = tuile(c.x, c.y); k = 18; verre_ = (196, 226, 238)
            for j in range(6):
                a0, a1 = j * math.pi / 12, (j + 1) * math.pi / 12; r0, r1 = r * math.cos(a0), r * math.cos(a1); h0, h1 = y0 + h * math.sin(a0), y0 + h * math.sin(a1)
                for i in range(k):
                    t0, t1 = i * 2 * math.pi / k, (i + 1) * 2 * math.pi / k
                    ids = face(T, [(c.x + r0 * math.cos(t0), h0, c.y + r0 * math.sin(t0), t0 * r, h0 - y0), (c.x + r0 * math.cos(t1), h0, c.y + r0 * math.sin(t1), t1 * r, h0 - y0), (c.x + r1 * math.cos(t1), h1, c.y + r1 * math.sin(t1), t1 * r, h1 - y0), (c.x + r1 * math.cos(t0), h1, c.y + r1 * math.sin(t0), t0 * r, h1 - y0)], CRISTAL, verre_); T['i'] += [ids[0], ids[1], ids[2], ids[0], ids[2], ids[3]]
        ronds = plus.setdefault('ronds', [])
        def tente(E, b, n, haut, raye):      # a merry-go-round or a bandstand: a round floor, thin posts, a pointed roof (striped for a ride), a mast in the middle
            c = E.centroid; r = max(2.5, math.sqrt(E.area / math.pi)); ref = sol(c.x, c.y) - .1; k = max(8, min(16, round(r * 1.6) * 2)); T = tuile(c.x, c.y); rond = lambda rr, kk=k, d=0: [(c.x + rr * math.cos((i + d) * 2 * math.pi / kk), c.y + rr * math.sin((i + d) * 2 * math.pi / kk)) for i in range(kk)]
            clair, vif = ((250, 244, 228), hasard.choice([(206, 64, 56), (52, 120, 178), (226, 158, 40), (62, 150, 110)])) if raye else ((150, 156, 150), (132, 140, 136)); bois_ = (238, 226, 196) if raye else (92, 110, 96)
            bloc(Polygon(rond(r)), b, 0, .35, PLAT, PLAT, (206, 192, 168), (206, 192, 168), ref, 0, 0); fin[0] = 1
            fin[0] = 2
            for q in rond(r * .9)[::2]: bloc(Polygon([(q[0] + .13 * math.cos(j * math.pi / 3), q[1] + .13 * math.sin(j * math.pi / 3)) for j in range(6)]), b, .35, haut * .58, PLAT, PLAT, bois_, bois_, ref, 0, 0)
            fin[0] = 1; bloc(Polygon(rond(.45, 8)), b, .35, haut + .6, PLAT, PLAT, (226, 186, 70) if raye else bois_, (226, 186, 70), ref, 0, 0); fin[0] = 0
            y0, y1 = ref + haut * .58, ref + haut; B = rond(r * 1.06)
            for i in range(k):
                p, q = B[i], B[(i + 1) % k]; ids = face(T, [(p[0], y0, p[1], 0, 0), (q[0], y0, q[1], 0, 0), (c.x, y1, c.y, 0, 0)], PLAT, clair if i % 2 else vif); T['i'] += ids
                ids = face(T, [(p[0], y0, p[1], 0, 0), (q[0], y0, q[1], 0, 0), (q[0], y0 - .5, q[1], 0, 0), (p[0], y0 - .5, p[1], 0, 0)], PLAT, vif if i % 2 else clair); T['i'] += [ids[0], ids[1], ids[2], ids[0], ids[2], ids[3]]      # the frill under the roof
            empreintes.append(Polygon(rond(r))); noms.setdefault(n, []).append((Polygon(rond(r)), ref, haut)); ronds.append([round(c.x, 1), round(c.y, 1), round(r, 1), round(haut * .58, 1), round(ref + .35 - base, 2), int(raye) + (n in V.get('chaises', ()))])
        aire_ = lambda r: sum(a[0] * b[1] - b[0] * a[1] for a, b in zip(r, r[1:] + r[:1]))
        formes = __import__(V['formes']).formes(dict(V=V, base=base, sol=sol, tuile=tuile, face=face, tri=tri, bloc=bloc, empreintes=empreintes, noms=noms, hasard=hasard)) if V.get('formes') else {}      # famous buildings drawn one by one, in a module of their city (outils/tours.py for Shanghai)
        gazons = [Polygon(t_['p']).buffer(6) for t_ in D['terrains'] if t_.get('n') in V.get('gazons', ()) and len(t_['p']) > 2]
        seuls = set(creux) | set(V.get('teintes', {})); vides = [P.buffer(1) for P, b in entiers if b.get('n') in seuls]
        for P, b in entiers:
            if P.is_empty or P.area < 8 or not dans(P.centroid.coords[0]) or any(e.contains(P.centroid) for e in fleuve) and b.get('n') not in V.get('roues', {}): continue      # the boats (a wheel hangs over the river: it stays)
            n = b.get('n'); c = b.get('c'); E = P if P.geom_type == 'Polygon' else max(P.geoms, key=lambda g: g.area); pied = min(sol(*p) for p in list(E.exterior.coords)[::3]) - .3; saint = eglise(n, c); haut = b.get('h') or (b['e'] * 3.2 + 1.2 if b.get('e') else 0)
            if n in sans: continue
            if n not in seuls and any(E.intersection(q).area > .5 * E.area for q in vides): continue      # the map draws the same arch two or three times, once with no name
            if moderne and b.get('e') and haut < b['e'] * 2.6: haut = b['e'] * (3.9 if b['e'] > 20 else 3.1)      # a height that contradicts the floors: the floors win (a floor of a tower is about 3.9 m here, sources.md)
            if n in creux: creuser(E, b, [morceaux[i] for i in dedans.query(E) if morceaux[i][0].intersection(E).area > .6 * morceaux[i][0].area], n); continue
            if n in voutes: vouter(E, b, n, pied, haut); empreintes.append(E); noms.setdefault(n, []).append((E, pied, haut)); continue
            if n in formes: formes[n](E, b, n, pied, [morceaux[i] for i in dedans.query(E) if morceaux[i][0].intersection(E).area > .6 * morceaux[i][0].area]); continue
            if n in V.get('arenes', ()): arene(E, b, n); continue
            if n in V.get('arcs', {}): arc(E, b, n, *V['arcs'][n]); continue
            if n in V.get('futs', {}): fut(E, b, n, *V['futs'][n]); continue
            if n in V.get('roues', {}): roue(E, b, n, *V['roues'][n]); continue
            if n in V.get('horloges', {}): horloge(E, b, n, V['horloges'][n]); continue
            if n in V.get('temples', {}): temple(E, b, n, V['temples'][n]); continue
            if n in V.get('portiques', {}): portique(E, b, n, *V['portiques'][n]); continue
            auparc = bool(V.get('parc') and enclos is not None and enclos.contains(E.centroid))
            if n in V.get('maneges', {}): tente(E, b, n, V['maneges'][n], True); continue
            if n in V.get('kiosques', {}): tente(E, b, n, V['kiosques'][n], False); continue
            if n in V.get('serres', {}):      # a house of glass and iron: an aviary, a greenhouse
                h_ = V['serres'][n]; verre_ = (206, 230, 222); bloc(E, b, 0, h_ - 2.2, CRISTAL, CRISTAL, verre_, verre_, pied, 2.4, 2.2); empreintes.append(E); noms.setdefault(n, []).append((E, pied, h_)); continue
            if n in V.get('tours', {}):      # a thin tower with a pointed roof: a dovecote, a clock tower
                h_ = V['tours'][n]; t_, c_ = [tuple(x) for x in V.get('teintes', {}).get(n, [(236, 224, 200), (112, 124, 136)])]; g_ = E.convex_hull.simplify(1.3) if E.area > 14 else Point(E.centroid).buffer(2.4, 2); empreintes.append(g_); noms.setdefault(n, []).append((g_, pied, h_))
                if h_ > 30:      # a tall tower in three stages: the shaft, a narrower belfry, a lantern and its cap (the Giralda, the Torre del Oro)
                    k1, k2 = (.7, .9) if h_ > 50 else (.56, .8); r_ = math.sqrt(g_.area) / 2; fin[0] = 1; bloc(g_, b, 0, h_ * k1, PLAT, PLAT, t_, t_, pied, 0, 0); bloc(g_.buffer(-r_ * .22, join_style=2), b, h_ * k1, h_ * k2, PLAT, PLAT, c_, c_, pied, 0, 0); bloc(g_.buffer(-r_ * .5, join_style=2), b, h_ * k2, h_ - 2.5, PLAT, ARDOISE, c_, t_, pied, r_ * .3, 2.5); fin[0] = 0
                else: bloc(g_, b, 0, h_ - 3, PLAT, ARDOISE, t_, c_, pied, 1.4, 3)
                continue
            if n in V.get('verres', {}): bloc(E, b, 0, V['verres'][n] - 8, CRISTAL, CRISTAL, (214, 226, 232), (214, 226, 232), pied, 9, 8); empreintes.append(E); noms.setdefault(n, []).append((E, pied, V['verres'][n])); continue      # a landmark of glass next door, its height chosen by us
            if auparc and not haut: haut = hasard.uniform(3.2, 4.4) if P.area < 90 else hasard.uniform(5, 6.5) if P.area < 600 else 8      # pavilions and stables of a garden: low, a height chosen by us
            if n in V.get('hauts', {}): haut = V['hauts'][n]      # a height chosen by us, when the map gives none or counts a dome in it
            if n == 'Palais du Louvre': haut = 19
            if n == 'Tour Saint-Jacques': haut = 52
            if saint and haut < 14: haut = 20
            brique = any(r_[0] <= E.centroid.x <= r_[2] and r_[1] <= E.centroid.y <= r_[3] for r_ in V.get('briques', ()))      # a quarter of low houses of grey brick (the temple island of Wenzhou): the wall drawn for the lanes of Beijing
            ancien = any(r_[0] <= E.centroid.x <= r_[2] and r_[1] <= E.centroid.y <= r_[3] for r_ in V.get('anciens', ()))      # an old quarter inside a modern city (the Bund of Shanghai): stone, not glass
            if not haut and not ancien and V.get('tours_sans') and P.area > 700 and (c in ('commercial', 'office') or n and any(m_ in n for m_ in V['tours_sans'][2:])): haut = hasard.uniform(*V['tours_sans'][:2])      # a tower whose height nobody wrote: a common one, a landscape and never a fact
            if not haut and any(g_.contains(E.centroid) for g_ in gazons): haut = hasard.uniform(3, 4) if P.area < 900 else 6      # « gazons »: in these parks, a building whose height nobody wrote is a kiosk or a shelter, not a house of six floors
            if not haut and not b.get('e'): haut = next((hasard.uniform(r_[4], r_[5]) for r_ in V.get('bas', ()) if r_[0] <= E.centroid.x <= r_[2] and r_[1] <= E.centroid.y <= r_[3]), 0)      # a quarter of low houses (the temple of Asakusa and its street of shops): a height chosen by us, between two bounds
            if not haut: haut = hasard.uniform(13, 19) if P.area > 90 else hasard.uniform(4, 9)
            parts = [morceaux[i] for i in dedans.query(E) if morceaux[i][0].intersection(E).area > .6 * morceaux[i][0].area]; total = sum(p.area for p, _ in parts)
            if n == 'Pyramide du Louvre':
                r = list(E.minimum_rotated_rectangle.exterior.coords)[:4]; m = E.centroid; T = tuile(m.x, m.y); y0 = sol(m.x, m.y)
                for a, q in zip(r, r[1:] + r[:1]): ids = face(T, [(a[0], y0, a[1], 0, 0), (q[0], y0, q[1], 12, 0), (m.x, y0 + 21.6, m.y, 6, 21)], CRISTAL, (190, 220, 232)); T['i'] += [ids[0], ids[2], ids[1]]
            elif n == 'Centre Georges Pompidou': bloc(E, b, 0, 42, TUBES, PLAT, (232, 236, 240), (200, 204, 208), pied, 0, 0)
            else:
                mur = VIEUX if auparc else PIERRE if saint or n == 'Tour Saint-Jacques' else 15 if brique and haut < 20 else HAUSS if ancien and haut < 60 else VERRE if (b.get('e') or 0) > 9 or moderne and (haut > 26 or c in ('office', 'commercial', 'retail', 'hotel', 'university', 'college')) else HAUSS; t = teinte_de([(222, 210, 186)] if saint else VERRES if moderne and mur == VERRE else [tuple(x) for x in V['murs']] if V.get('murs') and (auparc or not V.get('parc')) else CREME); tt = teinte_de([tuple(x) for x in V['toits']] if V.get('toits') and (auparc or not V.get('parc')) else [(126, 138, 150), (116, 128, 142), (138, 146, 154)]); petit = P.area < 60
                r, m = (1.6, 1.3) if auparc and P.area >= 14 else (7, 8) if saint else (0, 0) if petit or mur == VERRE or moderne and (P.area > 500 or haut > 19) else (2.6, 1.5) if V.get('toits') and not V.get('parc') else (2.2, 4.4); corps = haut - (m if haut - m > 6 else 0)
                if auparc and couloir is not None and couloir.intersects(E):
                    reste = [g for g in getattr(E.difference(couloir), 'geoms', [E.difference(couloir)]) if g.geom_type == 'Polygon' and g.area > 12]; dessous = E.intersection(couloir.buffer(.4))
                    for g in reste: bloc(g, b, 0, corps, mur, COMBLE, t, tt, pied, 0, 0)
                    for g in getattr(dessous, 'geoms', [dessous]):
                        if g.geom_type == 'Polygon' and g.area > 6: bloc(g, b, corps - .45, corps, PLAT, PLAT, tt, tt, pied, 0, 0)
                    empreintes.extend(reste)
                    if n and reste: noms.setdefault(n, []).append((max(reste, key=lambda g: g.area), pied, haut))
                    continue
                if n in V.get('teintes', {}): t, tt = tuple(V['teintes'][n][0]), tuple(V['teintes'][n][1]); mur = PLAT      # a monument of stone keeps its own colours: [walls, roof] ; smooth walls, because the game repaints the walls with windows in party colours
                bloc(E, b, 0, corps, mur, ARDOISE if saint else COMBLE, t, tt, pied, r, m)
                if n in V.get('domes', {}): coupole(E.centroid, pied + corps + m * .5, *V['domes'][n])
                if n in V.get('domes', {}): parts = [x for x in parts if x[0].centroid.distance(E.centroid) > V['domes'][n][0] * 1.2]      # the map gives the dome as a plain drum: ours takes its place
                for p, q in parts:
                    h = q.get('h') or (q['e'] * 3.2 + 1.2 if q.get('e') else 0)
                    if h > corps + 1 and p.area > 6: bloc(p.buffer(-.06), q, q.get('min') or 0, h, mur, ZINC, t, tt, pied, 1.2 if p.area > 60 else 0, 1.6)
            empreintes.append(E)
            if n: noms.setdefault(n, []).append((E, pied, haut))

    # ---------- bridges: a deck between two banks, and arches underneath
    ponts = []; eau = [Polygon(e['p'], e.get('trous')).buffer(0) for e in D['eau'] if len(e['p']) > 2]; riviere = [Polygon(e['p'], e.get('trous')).buffer(0) for e in D['eau'] if e.get('c') in FLEUVE] if not lux else []; niveau = V.get('niveau', 26.6)
    for t in D['terrains']:
        if t.get('c') != 'bridge': continue
        P = Polygon(t['p']).buffer(0)
        if P.geom_type != 'Polygon' or P.area < 60 or not cadre.contains(P.centroid): continue
        r = list(P.minimum_rotated_rectangle.exterior.coords); a, b, c = r[0], r[1], r[2]
        if math.dist(a, b) < math.dist(b, c): a, b, c = b, c, r[3]
        L, l = math.dist(a, b), math.dist(b, c); u = ((b[0] - a[0]) / L, (b[1] - a[1]) / L); m0 = ((a[0] + r[3][0]) / 2, (a[1] + r[3][1]) / 2) if a == r[0] else ((a[0] + r[0][0]) / 2, (a[1] + r[0][1]) / 2); s = lambda x, z: (x - a[0]) * u[0] + (z - a[1]) * u[1]
        if L < 14: continue
        bord = list(P.exterior.coords); pres = lambda q: [p for p in bord if (s(*p) < 5 if q == 0 else s(*p) > L - 5)] or [bord[0]]
        e0, e1 = [np.mean([p for p in pres(k)], axis=0) for k in (0, 1)]; y0 = max(sol(max(-W, min(W, e0[0] - u[0] * k)), max(-H, min(H, e0[1] - u[1] * k))) for k in (1, 4, 8)); y1 = max(sol(max(-W, min(W, e1[0] + u[0] * k)), max(-H, min(H, e1[1] + u[1] * k))) for k in (1, 4, 8))
        fond = min(sol(max(-W, min(W, e0[0] + (e1[0] - e0[0]) * k / 20)), max(-H, min(H, e0[1] + (e1[1] - e0[1]) * k / 20))) for k in range(21)); sur = any(P.intersects(e) for e in riviere)
        if sur: fond = niveau - 1
        if min(y0, y1) - fond < 2.5: continue
        tablier = lambda q: y0 + (y1 - y0) * min(1, max(0, q / L)) + (.9 * math.sin(math.pi * min(1, max(0, q / L))) if sur else 0); n = 1 if 'Adolphe' in (t.get('n') or '') else max(1, round(L / (26 if sur else 15)))
        ponts.append(dict(p=[[round(x, 1), round(z, 1)] for x, z in bord[:-1]], a=[round(a[0], 1), round(a[1], 1)], u=[round(u[0], 4), round(u[1], 4)], l=round(L, 1), y=[round(y0 - base, 2), round(y1 - base, 2)], c=.9 if sur else 0, n=t.get('n'), P=P)); T = tuile(P.centroid.x, P.centroid.y); gris = (212, 200, 178)
        arcs = []
        if 'Adolphe' in (t.get('n') or ''):
            for x0, x1, ho in ((L * .235, L * .765, 1), (L * .05, L * .19, .5), (L * .81, L * .95, .5)): arcs.append(Polygon([(x0 + (x1 - x0) * k / 24, tablier(x0) - 4 - (1 - ho) * 3 - (tablier(x0) - 4 - fond + 1) * (1 - (1 - abs(k / 12 - 1) ** 2.2) ** .6) if 0 < k < 24 else fond - 6) for k in range(25)]))
        else:
            for k in range(n): x0, x1 = L * k / n + 1.2, L * (k + 1) / n - 1.2; top = tablier((x0 + x1) / 2) - 1.5; ha = min((x1 - x0) / 2, (top - fond) * .8); arcs.append(Polygon([(x0, fond - 6)] + [(x0 + (x1 - x0) * i / 14, top - ha + ha * math.sin(math.pi * i / 14) ** .7) for i in range(15)] + [(x1, fond - 6)]))
        vide = arcs[0].buffer(0)
        for q in arcs[1:]: vide = vide.union(q.buffer(0))
        for p, q in zip(bord, bord[1:]):
            sp, sq = s(*p), s(*q); d = math.dist(p, q)
            if d < .1: continue
            quoi = lambda k: (p[0] + (q[0] - p[0]) * k, p[1] + (q[1] - p[1]) * k)
            def mur(poly):
                for g in getattr(poly, 'geoms', [poly]):
                    if g.geom_type != 'Polygon' or g.area < .02: continue
                    R = [list(g.exterior.coords)[:-1]] + [list(i.coords)[:-1] for i in g.interiors]; ids = face(T, [(*[c for c in (quoi((x - sp) / (sq - sp))[0], y, quoi((x - sp) / (sq - sp))[1])], 0, 1) for r in R for x, y in r], PONT, gris); T['i'] += [ids[i] for i in tri(R[0], R[1:]).ravel()]
            if abs(sq - sp) > .5 * d:
                n2 = max(1, int(d / 8)); S = [min(sp, sq) + abs(sq - sp) * i / n2 for i in range(n2 + 1)]; mur(Polygon([(x, tablier(x) + 1) for x in S] + [(S[-1], fond - 2), (S[0], fond - 2)]).difference(vide))
        R = list(P.segmentize(9).exterior.coords)[:-1]
        for dy, st in ((.04, PLAT), (-1.2, PONT)): ids = face(T, [(x, tablier(s(x, z)) + dy, z, 0, 1) for x, z in R], st, (176, 174, 170) if dy > 0 else (120, 112, 100)); T['i'] += [ids[i] for i in tri(R).ravel()]

    ponts += plus.get('ponts', [])
    if enclos is not None:      # the hedge of the garden, all around
        B = list(enclos.simplify(1.2).exterior.coords); vert = (74, 132, 66); clair_ = (98, 158, 80)
        for p, q in zip(B, B[1:]):
            L = math.dist(p, q); n_ = max(1, round(L / 24))
            for i in range(n_):
                a = (p[0] + (q[0] - p[0]) * i / n_, p[1] + (q[1] - p[1]) * i / n_); b = (p[0] + (q[0] - p[0]) * (i + 1) / n_, p[1] + (q[1] - p[1]) * (i + 1) / n_)
                if not (dans(a) and dans(b)): continue
                ya, yb = sol(*a), sol(*b); T = tuile((a[0] + b[0]) / 2, (a[1] + b[1]) / 2); ux, uz = (b[1] - a[1]) / (L / n_) * .35, -(b[0] - a[0]) / (L / n_) * .35
                for k_, (s_, c_) in enumerate(((1, vert), (-1, vert), (0, clair_))):      # a hedge: two sides and the top
                    Q = [(a[0] + ux * s_, ya - .2, a[1] + uz * s_, 0, 0), (b[0] + ux * s_, yb - .2, b[1] + uz * s_, 0, 0), (b[0] + ux * s_, yb + 1.2, b[1] + uz * s_, 0, 0), (a[0] + ux * s_, ya + 1.2, a[1] + uz * s_, 0, 0)] if s_ else [(a[0] - ux, ya + 1.2, a[1] - uz, 0, 0), (b[0] - ux, yb + 1.2, b[1] - uz, 0, 0), (b[0] + ux, yb + 1.2, b[1] + uz, 0, 0), (a[0] + ux, ya + 1.2, a[1] + uz, 0, 0)]
                    if k_ == 1: Q = Q[::-1]
                    ids = face(T, Q, PLAT, c_); T['i'] += [ids[0], ids[1], ids[2], ids[0], ids[2], ids[3]]
    for x0, z0, x1, z1, l_ in V.get('bacs', []):      # a ferry: a deck from quay to quay, drawn by no wall here: the page puts a boat under the feet (bac.js). Both banks stay one city: the ways, the robots and the people need no other rule
        L_ = math.dist((x0, z0), (x1, z1)); u_ = ((x1 - x0) / L_, (z1 - z0) / L_); w_ = (-u_[1] * l_ / 2, u_[0] * l_ / 2); P_ = Polygon([(x0 + w_[0], z0 + w_[1]), (x1 + w_[0], z1 + w_[1]), (x1 - w_[0], z1 - w_[1]), (x0 - w_[0], z0 - w_[1])])
        ponts.append(dict(p=[[round(x, 1), round(z, 1)] for x, z in list(P_.exterior.coords)[:-1]], a=[x0, z0], u=[round(u_[0], 4), round(u_[1], 4)], l=round(L_, 1), y=[round(sol(x0, z0) - base, 2), round(sol(x1, z1) - base, 2)], c=0, n='bac', P=P_))
    # ---------- where one can walk (1 m): 0 nothing, 1 on foot, 2 a street for cars, 3 grass
    gw, gh = 2 * W, 2 * H; gr = Image.new('L', (gw, gh), 1); g = ImageDraw.Draw(gr); pt = lambda p, k=1: ((p[0] + W) * k, (p[1] + H) * k)
    def poly(dr, P, c, k=1, trou=None):
        for q in getattr(P, 'geoms', [P]):
            if q.geom_type == 'Polygon' and q.area > .5: dr.polygon([pt(p, k) for p in q.exterior.coords], fill=c); [dr.polygon([pt(p, k) for p in r.coords], fill=trou) for r in q.interiors if trou is not None]
    def trait(dr, l, c, larg, k=1):
        dr.line([pt(p, k) for p in l], fill=c, width=max(1, round(larg * k)), joint='curve'); r = larg * k / 2
        for p in (l[0], l[-1]) if larg * k > 3 else (): x, y = pt(p, k); dr.ellipse([x - r, y - r, x + r, y + r], fill=c)
    HERBE = {'grass', 'wood', 'scrub', 'park', 'village_green', 'garden', 'forest', 'flowerbed', 'meadow'}
    for t in D['terrains']:
        if t.get('c') in HERBE and len(t['p']) > 2: poly(g, Polygon(t['p'], t.get('trous')).buffer(0), 3, trou=1)
    bati = STRtree(empreintes); tous = [(c['c'], c['p'], c.get('n')) for c in D['chemins'] if c.get('c') and not c.get('t')]; rues = []; peintes = []; allee = 2 if enclos is not None else 0      # the alleys of a garden are wider than a pavement: room for a panel, for people, for a pram
    for c, l, n in tous:
        if c in VOITURES:
            S = LineString(l); dessous = sum(S.intersection(empreintes[i]).length for i in bati.query(S))
            if dessous > .12 * S.length + 2: continue
            surleau = sum(S.intersection(e).length for e in riviere); surpont = sum(S.intersection(p['P'].buffer(2)).length for p in ponts)
            if surleau > surpont + 3: continue
            if enclos is not None: peintes.append((c, l, n)); continue      # the streets around a fenced garden are drawn, nobody drives there
            rues.append((c, l, n)); trait(g, l, 2, LARGE[c])
    for c, l, n in tous:
        if c not in VOITURES: trait(g, l, 1, max(2, LARGE.get(c, 2.5) - .5) + allee)
    if enclos is not None:
        dehors_ = Image.new('L', (gw, gh), 0); poly(ImageDraw.Draw(dehors_), cadre.difference(enclos.buffer(-1.5)), 1, trou=0); g.bitmap((0, 0), dehors_.point(lambda v: 255 * v).convert('1'), fill=0)
    for e in eau: poly(g, e, 0, trou=1)
    if lux:
        for c, l, n in tous: trait(g, [p for p in l], 1 if c not in VOITURES else 2, max(3, LARGE.get(c, 2.5))) if any(LineString(l).intersects(e) for e in eau) else None
    for p in ponts:
        poly(g, p['P'].buffer(-1.5 if p['n'] == 'bac' else .5), 1)      # the ferry lane is open a little narrower than its deck: no open cell may hang over the river bed
        for c, l, n in rues:
            q = LineString(l).intersection(p['P'].buffer(1))
            for k in getattr(q, 'geoms', [q]):
                if k.geom_type == 'LineString' and k.length > 2: trait(g, list(k.coords), 2, LARGE[c])
    for E in empreintes: poly(g, E.buffer(.35), 0, trou=1)
    for P, c in plus.get('cases', []): poly(g, P, c)
    G = np.array(gr); G[:3] = G[-3:] = 0; G[:, :3] = G[:, -3:] = 0
    if riviere:      # nobody may walk or drive under the water (seen in Beijing: a causeway over the moat that the map gives as plain ground, and a level set above the banks). Said loudly here, so that no city is sent like this: lower `niveau` in villes.json, or give the crossing a deck
        zs_, xs_ = np.nonzero(G[::2, ::2] > 0); noyes_ = [(int(x) * 2 - W, int(z) * 2 - H) for x, z in zip(xs_, zs_) if sol(int(x) * 2 - W, int(z) * 2 - H) < niveau - .5]; noyes_ = [p for p in noyes_ if not any(q['P'].buffer(1.5).contains(Point(p)) for q in ponts)]
        if noyes_: print('!!', ident, ': about', len(noyes_) * 4, 'square metres where one walks are UNDER THE WATER (level', round(niveau - base, 1), ') ; for instance', noyes_[::max(1, len(noyes_) // 6)][:6])
    if plus.get('hauts'):      # a raised terrace is entered by its stairs only: the ground that touches it from the side is shut (nobody walks in under it). Measured at the very point the page asks about, with the outlines as the file holds them
        import shapely; decks_ = shapely.ops.unary_union([Polygon(q['p']).buffer(0) for q in plus['ponts']]); shapely.prepare(decks_)
        for h_ in plus['hauts']:
            b_ = h_.buffer(1.5); x0, z0, x1, z1 = (int(math.floor(v)) for v in b_.bounds); X_, Z_ = np.meshgrid(np.arange(max(x0, -W), min(x1 + 2, W)), np.arange(max(z0, -H), min(z1 + 2, H)))
            sol_ = shapely.contains_xy(b_, X_, Z_) & ~shapely.contains_xy(decks_, X_, Z_); G[Z_[sol_] + H, X_[sol_] + W] = 0
    # only what can be reached from the start is open
    if os.environ.get('GRILLE'): Image.fromarray((G * 60).astype('uint8')).save(os.environ['GRILLE'])      # to look at what shuts a court: the squares before that choice
    pieces, _ = nd.label(G > 0); l0 = np.bincount(pieces[pieces > 0]).argmax(); ouvert = pieces == l0; print(ident, 'open', round(ouvert.mean(), 2), 'closed courts', round(((G > 0) & ~ouvert).mean(), 3)); G[~ouvert] = 0; onde = Image.new('L', (gw, gh), 0); do = ImageDraw.Draw(onde); [poly(do, e, 1, trou=0) for e in eau]; G[(np.array(onde) > 0) & (G == 0)] = 4      # water: closed to feet, open to the eye
    dist = nd.distance_transform_edt((G > 0) & (G < 4))
    def recaler(p): r, c = np.nonzero(dist > 4); i = np.argmin((c - p[0] - W) ** 2 + (r - p[1] - H) ** 2); return [int(c[i] - W), int(r[i] - H)]
    V['depart'], V['portail'] = recaler(V['depart']), recaler(V['portail']); print('   start', V['depart'], 'portal', V['portail'])

    # ---------- the doors
    lieux = []
    for ident2, nom, ici in V['lieux']:
        if nom not in noms: print('  !! no building', nom); continue
        E, pied, haut = max(noms[nom], key=lambda x: -math.dist(x[0].centroid.coords[0], ici) if ici else x[0].area); o = list(E.exterior.coords); mieux = None; centre = E.centroid
        for a, b in zip(o, o[1:]):
            L = math.dist(a, b)
            if L < 3.4 and nom != 'Tour Saint-Jacques' and not any(nom in V.get(k_, ()) for k_ in ('maneges', 'kiosques', 'tours')) or L < 1.5: continue      # a round ride, a thin tower: short walls all around
            for k in ([.5] if L < 9 else [.25, .5, .75]):
                m = (a[0] + (b[0] - a[0]) * k, a[1] + (b[1] - a[1]) * k); n = ((b[1] - a[1]) / L, -(b[0] - a[0]) / L)
                if E.contains(Point(m[0] + n[0] * .5, m[1] + n[1] * .5)): n = (-n[0], -n[1])
                d = [m[0] + n[0] * 3, m[1] + n[1] * 3]; c, r = int(d[0] + W), int(d[1] + H)
                if not (0 <= c < gw and 0 <= r < gh) or dist[r, c] < 1.8: continue
                loin = [m[0] + n[0] * 9, m[1] + n[1] * 9]; c2, r2 = int(max(0, min(gw - 1, loin[0] + W))), int(max(0, min(gh - 1, loin[1] + H))); pente = abs(sol(*m) - sol(*loin)); rue = min((LineString(l).distance(Point(m)) for c3, l, _ in rues), default=99); place = (0 if G[r2, c2] in (1, 2, 3) else 14)
                note = min(L, 14) * .8 - min(rue, 45) * .5 - pente * 3 - place - math.dist(m, V['depart']) * .02 - max(0, sol(*m) - pied - 5)
                if mieux is None or note > mieux[0]: mieux = (note, m, n, L)
        if not mieux: print('  !! no door', nom); continue
        _, m, n, L = mieux; y = max(sol(*m), sol(m[0] + n[0] * 2, m[1] + n[1] * 2)); lieux.append(dict(id=ident2, x=round(m[0], 1), z=round(m[1], 1), nx=round(n[0], 3), nz=round(n[1], 3), y=round(y - base, 2), h=round(haut, 1))); print('  ', ident2, nom, [round(c) for c in m], 'height', round(haut, 1))

    # ---------- the ground seen from above
    k = 2; img = Image.new('RGB', (gw * k, gh * k), (204, 196, 180)); d = ImageDraw.Draw(img); C = dict(grass=(126, 164, 88), wood=(98, 136, 74), forest=(98, 136, 74), scrub=(120, 148, 86), park=(136, 172, 96), village_green=(136, 172, 96), garden=(130, 168, 92), flowerbed=(176, 140, 104), meadow=(140, 172, 98), pedestrian=(220, 210, 190), plaza=(222, 212, 192), parking=(150, 150, 150), bare_rock=(176, 164, 144), pitch=(120, 160, 92), playground=(214, 190, 150))
    for t in sorted(D['terrains'], key=lambda t: -Polygon(t['p']).area if len(t['p']) > 2 else 0):
        if t.get('c') in C and len(t['p']) > 2: poly(d, Polygon(t['p'], t.get('trous')).buffer(0), C[t['c']], k)
    for c, l, n in tous:
        if c not in VOITURES: trait(d, l, (216, 204, 180) if c in ('path', 'track') else (222, 213, 195) if c != 'cycleway' else (190, 140, 120), LARGE.get(c, 2.5) + allee, k)
    for c, l, n in rues + peintes: trait(d, l, (232, 226, 214), LARGE[c] + 3.4, k)
    for c, l, n in rues + peintes: trait(d, l, (118, 120, 126) if c != 'living_street' else (150, 146, 142), LARGE[c], k)
    for e in eau: poly(d, e, (92, 140, 158), k, trou=(204, 196, 180))
    for P, c in plus.get('peindre', []): poly(d, P, c, k)
    for P_ in collines: poly(d, P_, (244, 244, 240), k)      # the white marble of the roof one walks on
    for l in V.get('marques', []):      # a line kept on the ground where something stood (the Berlin Wall): two rows of cobbles, a pale joint between them
        trait(d, l, (136, 78, 62), 2.6, k); trait(d, l, (222, 210, 190), .7, k)
    for q in voies:
        l = list(q.coords); trait(d, l, (176, 160, 136), 1.9, k)
        for m in np.arange(.4, q.length, .8): a, b = q.interpolate(m - .2), q.interpolate(m + .2); u = (-(b.y - a.y) / .4 * .62, (b.x - a.x) / .4 * .62); c0 = q.interpolate(m); d.line([pt((c0.x - u[0], c0.y - u[1]), k), pt((c0.x + u[0], c0.y + u[1]), k)], fill=(104, 82, 62), width=1)
        for o in (-.36, .36): d.line([pt(p, k) for p in q.offset_curve(o).coords], fill=(70, 72, 78), width=1)
    for p in marches: poly(d, p, (236, 234, 228), k); [d.line([pt(q, k) for q in g.exterior.coords], fill=(186, 184, 178), width=1) for g in getattr(p, 'geoms', [p]) if g.geom_type == 'Polygon']      # white steps, one line per step
    if lux:
        for c, l, n in tous:
            if any(LineString(l).intersects(e) for e in eau): trait(d, l, (190, 178, 158), max(3, LARGE.get(c, 2.5)), k)
    A = np.asarray(img).astype(float); M = Image.new('L', img.size, 0); dm = ImageDraw.Draw(M); [poly(dm, E, 255, k, trou=0) for E in empreintes]; O = np.asarray(M.filter(ImageFilter.GaussianBlur(5))).astype(float) / 255; bruit = nd.gaussian_filter(np.random.default_rng(3).normal(size=O.shape), 6); bruit /= np.abs(bruit).max(); A *= (1 - .42 * np.clip(O * 1.5, 0, 1) + .05 * bruit)[..., None]
    alpha = Image.new('L', img.size, 255); da = ImageDraw.Draw(alpha); [poly(da, e, 0, k, trou=255) for e in riviere]; sortie = Image.fromarray(np.dstack([np.clip(A, 0, 255).astype('uint8'), np.asarray(alpha)]) if riviere else np.clip(A, 0, 255).astype('uint8')); dossier = ICI + '/../villes/'; sortie.save(dossier + ident + '-sol.webp', quality=74, method=6, exact=True)

    # ---------- trees, lamps, crossings, streets
    arbres = [p['p'] for p in D['points'] if p['c'] == 'tree' and dans(p['p'])]
    for p in D['points']:
        if p['c'] == 'tree_row':
            S = LineString(p['l']); arbres += [list(S.interpolate(q).coords[0]) for q in np.arange(0, S.length, 7)]
    for t in D['terrains']:
        if t.get('c') in ('wood', 'forest', 'scrub') and len(t['p']) > 2:
            P = Polygon(t['p']).buffer(-1.5); x0, y0, x1, y1 = P.bounds if not P.is_empty else (0, 0, 0, 0)
            for _ in range(int(P.area / 70)):
                q = (hasard.uniform(x0, x1), hasard.uniform(y0, y1))
                if P.contains(Point(q)) and dans(q): arbres.append(list(q))
    if V.get('parc') and enclos is not None:      # a garden is full of trees that the map does not count one by one: some on its lawns, never on a path (their places are ours)
        x0, y0, x1, y1 = enclos.bounds; dedans_ = enclos.buffer(-4)
        for _ in range(int(enclos.area / 110)):
            q = (hasard.uniform(x0, x1), hasard.uniform(y0, y1)); c, r = int(q[0] + W), int(q[1] + H)
            if dedans_.contains(Point(q)) and G[r, c] == 3 and dist[r, c] > 2.2 and (G[max(0, r - 3):r + 4, max(0, c - 3):c + 4] == 3).all(): arbres.append(list(q))
    def libre(p): c, r = int(p[0] + W), int(p[1] + H); return dans(p) and dist[r, c] > .9 and G[r, c] != 2 or dans(p) and G[r, c] in (0,) and not any(empreintes[i].buffer(1).contains(Point(p)) for i in bati.query(Point(p).buffer(1))) and not any(e.contains(Point(p)) for e in riviere)
    pris = set(); A2 = []
    for p in arbres:
        c = (int(p[0] // 3), int(p[1] // 3))
        if c in pris or not libre(p) or any(math.dist(p, (l['x'] + l['nx'] * 3, l['z'] + l['nz'] * 3)) < 5 for l in lieux) or any(q['P'].contains(Point(p)) for q in ponts): continue
        pris.add(c); A2.append((p[0], p[1], sol(*p) - base, hasard.uniform(7.5, 13)))
    lampes = [(p['p'][0], p['p'][1], sol(*p['p']) - base) for p in D['points'] if p['c'] == 'street_lamp' and dans(p['p']) and libre(p['p'])]
    if len(lampes) < 300:      # few lamps are on the map: some along the streets
        for c, l, n in rues:
            S = LineString(l)
            for q in np.arange(12, S.length, 28):
                a, b = S.interpolate(q - .5), S.interpolate(q + .5); o = LARGE[c] / 2 + 1; p = (a.x - (b.y - a.y) * o, a.y + (b.x - a.x) * o)
                if libre(p): lampes.append((*p, sol(*p) - base))
    zebres = []; Srues = [(LineString(l), c) for c, l, n in rues]; Tr = STRtree([s for s, _ in Srues])
    for p in D['points']:
        if p['c'] != 'crossing' or not dans(p['p']) or not Srues: continue
        i = Tr.nearest(Point(p['p'])); S, c = Srues[i]
        if S.distance(Point(p['p'])) > 1.5 or c == 'living_street': continue
        q = S.project(Point(p['p'])); a, b = S.interpolate(max(0, q - 1)), S.interpolate(min(S.length, q + 1)); zebres.append((*p['p'], math.atan2(b.y - a.y, b.x - a.x), LARGE[c] / 10, sol(*p['p']) - base))
    rues2 = [dict(n=n, l=LARGE[c], p=[[round(x, 1), round(z, 1)] for x, z in l]) for c, l, n in rues if LineString(l).length > 3]
    if ident not in ('paris', 'luxembourg'):      # a bit of street joined to nothing (under 150 m in all): no car can come to it or leave it, a hire station put there would be a trap
        cle_ = lambda p: (round(p[0]), round(p[1])); N_ = {}; [N_.setdefault(cle_(r['p'][k]), []).append(i) for i, r in enumerate(rues2) for k in (0, -1)]; vu_ = {}; garde_ = set()
        for i in range(len(rues2)):
            if i in vu_: continue
            f_ = [i]; vu_[i] = 1; k_ = [i]
            while f_:
                j = f_.pop()
                for m in N_[cle_(rues2[j]['p'][0])] + N_[cle_(rues2[j]['p'][-1])]:
                    if m not in vu_: vu_[m] = 1; f_.append(m); k_.append(m)
            if sum(LineString(rues2[j]['p']).length for j in k_) >= 150: garde_.update(k_)
        rues2 = [r for i, r in enumerate(rues2) if i in garde_]

    # ---------- one file: a heading in JSON, then numbers
    blocs, tete = [], dict(nom=V['nom'], W=W, H=H, base=round(base, 1), pas=pas, nx=nx, nz=nz, depart=V['depart'], portail=V['portail'], ponts=[{k: v for k, v in p.items() if k != 'P'} for p in ponts], lieux=lieux, rues=rues2, niveau=round(niveau - base, 1) if riviere else None, source=D['source'], tuiles=[]); o = 0
    if voies: tete['voies'] = [[[round(x, 1), round(z, 1)] for x, z in q.simplify(.3).coords] for q in voies]
    if plus.get('ronds'): tete['ronds'] = plus['ronds']      # the rides: x, z, radius, height under the roof, floor, 1 for a ride with horses, 2 for flying chairs (« chaises » in villes.json), 0 for a bandstand
    if enclos is not None: tete['enclos'] = [[round(x, 1), round(z, 1)] for x, z in enclos.simplify(.5).exterior.coords]
    def mets(a):
        nonlocal o; b = a.tobytes(); b += b'\0' * (-len(b) % 4); blocs.append(b); r = o; o += len(b); return r
    for (i, j), T in sorted(tuiles.items()):
        if not T['v']: continue      # a square where nothing was built after all
        K = np.array(list(T['v']), dtype=np.int32); tete['tuiles'].append(dict(n=len(K), i=len(T['i']), p=mets(K[:, :3].astype('<i2')), u=mets(K[:, 3:5].astype('<i2')), s=mets(K[:, 5:9].astype('u1')), x=mets(np.array(T['i'], dtype='<u4' if len(K) > 65535 else '<u2')), g=int(len(K) > 65535)))
    tete['sol'] = mets(np.round((ht - base) * 50).astype('<u2')); tete['grille'] = mets(G.astype('u1')); f1 = lambda L, n: mets(np.round(np.array(L or [[0] * n]).reshape(-1, n) * 20).astype('<i2'))
    tete['arbres'] = [len(A2), f1(A2, 4)]; tete['lampes'] = [len(lampes), f1(lampes, 3)]; tete['zebres'] = [len(zebres), mets(np.array(zebres or [[0] * 5], dtype='<f4'))]
    R = []
    for e in riviere:
        for g2 in getattr(e, 'geoms', [e]):
            for r in [g2.exterior] + list(g2.interiors): R.append([[round(x, 1), round(z, 1)] for x, z in r.simplify(.5).coords])
    tete['berges'] = R; j = json.dumps(tete, ensure_ascii=False, separators=(',', ':')).encode(); j += b' ' * (-len(j) % 4); brut = struct.pack('<I', len(j)) + j + b''.join(blocs); gz = gzip.compress(brut, 9); open(dossier + ident + '.bin.gz', 'wb').write(gz)
    print('  ', len(empreintes), 'buildings', sum(t['n'] for t in tete['tuiles']), 'vertices', sum(t['i'] for t in tete['tuiles']) // 3, 'triangles', len(A2), 'trees', len(lampes), 'lamps', len(ponts), 'bridges', [p['n'] for p in ponts], round(len(gz) / 1e6, 2), 'MB', round(os.path.getsize(dossier + ident + '-sol.webp') / 1e6, 2), 'MB ground')


for v in sys.argv[1:] or VILLES: fabriquer(v)
