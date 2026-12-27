# python3 jeu-3d-dinos/outils/fossiles.py : sculpte par le calcul (relief, puis lumière) les fossiles qui n'ont pas de modèle 3D : images/*.webp
import numpy as np, os
from PIL import Image, ImageDraw, ImageFilter
N = 960; D = os.path.join(os.path.dirname(__file__), '..', 'images'); y, x = np.mgrid[0:N, 0:N]; x = (x - N / 2) / (N / 2); y = (y - N / 2) / (N / 2); rng = np.random.default_rng(3)
def bruit(o=5, p=.5, b=4):
    s = np.zeros((N, N)); a = 1
    for i in range(o):
        g = Image.fromarray(rng.random((b * 2 ** i + 1,) * 2).astype('f4')); s += a * (np.asarray(g.resize((N, N), Image.BICUBIC)) - .5); a *= p
    return s
lisse = lambda v, a, b: (lambda t: t * t * (3 - 2 * t))(np.clip((v - a) / (b - a), 0, 1))
def rendu(nom, h, m, clair, sombre, creux=None, brille=.25):
    gy, gx = np.gradient(h * N / 2); n = np.stack([-gx, -gy, np.ones_like(h)], -1); n /= np.linalg.norm(n, axis=-1, keepdims=True); L = np.array([-.5, -.62, .72]); L /= np.linalg.norm(L); d = np.clip(n @ L, 0, 1); s = np.clip(n @ ((L + [0, 0, 1]) / np.linalg.norm(L + [0, 0, 1])), 0, 1) ** 26
    f = lisse(h - np.asarray(Image.fromarray(h.astype('f4')).resize((60, 60), Image.BOX).resize((N, N), Image.BICUBIC)), -.05, .04); t = np.clip(.55 * f + .45 + bruit(6, .7, 8) * .22, 0, 1)
    if creux is not None: t = t * (1 - creux)
    c = np.array(sombre)[None, None] * (1 - t[..., None]) + np.array(clair)[None, None] * t[..., None]; c = c * (.34 + .92 * d[..., None]) + brille * 255 * s[..., None] * .5
    a = lisse(m, 0, .012); im = Image.fromarray(np.dstack([np.clip(c, 0, 255), a * 255]).astype('u1'), 'RGBA').resize((480, 480), Image.LANCZOS); im = im.crop(im.getbbox()); im.save(os.path.join(D, nom + '.webp'), quality=88, method=6); print(nom, im.size)
# l'ammonite : une spirale dont chaque tour grandit, avec des côtes
r = np.hypot(x + .06, y - .03) + 1e-6; a = np.arctan2(y - .03, x + .06); w = np.log(2.15) / (2 * np.pi); R0 = .93; u = (np.log(r / R0) / w - a + np.pi) / (2 * np.pi); k = np.ceil(u); ext = R0 * np.exp(w * (a - np.pi + 2 * np.pi * k)); inn = ext / 2.15; v = (r - inn) / (ext - inn); tt = a + 2 * np.pi * k
dehors = k > 0; v = np.where(dehors, 0, v); prof = np.sqrt(np.clip(1 - (2 * v - 1) ** 2, 0, 1)); cot = .5 + .5 * np.cos(tt * 17 + (v - .5) ** 2 * 5 + v * 1.2); h = ext * prof * .42 + ext * .07 * cot * prof ** .5 * lisse(v, .05, .4); h = np.where(dehors, 0, h); m = np.where(dehors, -1, np.minimum(R0 * np.exp(w * (a - np.pi)) - r, 1)); m = np.where(k < 0, .1, m)
rendu('ammonite', h + bruit() * .008, m, [214, 168, 98], [92, 58, 34], brille=.5)
# le trilobite : la tête et ses deux yeux, le thorax en anneaux, la queue, trois lobes
yy = y * 1.05; larg = np.where(yy < -.3, .66 * np.sqrt(np.clip(1 - ((yy + .3) / .62) ** 2, 0, 1)), .66 * np.sqrt(np.clip(1 - ((yy + .3) / 1.22) ** 2, 0, 1))); m = larg - np.abs(x); q = np.clip(np.abs(x) / (larg + 1e-6), 0, 1); lobe = .30; ax = np.sqrt(np.clip(1 - (q / lobe) ** 2, 0, 1)); pl = np.sqrt(np.clip(1 - ((q - lobe) / (1 - lobe)) ** 2, 0, 1)) * (q > lobe)
h = np.where(q < lobe, .07 + .15 * ax, .13 * pl) * lisse(larg, 0, .3); seg = (yy + .3) + .16 * np.where(q > lobe, np.clip(q - lobe, 0, 1) ** 1.5, 0); th = lisse(seg, 0, .02) * (1 - lisse(seg, .92, .96)); ond = np.abs(np.sin(seg * np.pi / .082)) ** .45; h = h + .034 * th * ond * lisse(m, 0, .1) - .035 * th
h = np.where((yy < -.3) & (q < .5), np.maximum(h, .25 * np.sqrt(np.clip(1 - (x / .27) ** 2 - ((yy + .52) / .3) ** 2, 0, 1))), h)
for s in (-1, 1): h = np.maximum(h, .27 * np.sqrt(np.clip(1 - ((x - s * .36) / .085) ** 2 - ((yy + .5) / .12) ** 2, 0, 1)))
rendu('trilobite', h + bruit() * .01, m, [150, 142, 132], [52, 46, 46], brille=.5)
# la molaire du mammouth : un bloc ovale et ses crêtes d'émail serrées
q = 1 - (np.abs(x / .95) ** 2.6 + np.abs((y - .06 * x * x) / .42) ** 2.4); m = q * .3; vx = x + .05 * np.sin(y * 9) + .1 * y; cr = np.abs(((vx * 9.5) % 1) - .5) * 2; em = lisse(cr, .5, .72) * (1 - lisse(cr, .82, .98)); bord = lisse(q, .06, .2); h = .2 * np.clip(q, 0, 1) ** .45 + .05 * em * bord; rendu('mammouth', h + bruit() * .01, m, [238, 220, 184], [120, 84, 52], creux=(1 - em) * .45 * bord)
# la crotte : une masse allongée, bosselée, avec des éclats d'os clairs
b = bruit(5, .55, 3); q = 1 - ((x / .93) ** 2 + ((y + .1 * np.sin(x * 4)) / (.40 + .06 * np.cos(x * 7))) ** 2) + b * .35; h = .3 * np.sqrt(np.clip(q, 0, 1)) + b * .06 - .03 * np.exp(-((x - .3 + y * .2) / .02) ** 2) - .03 * np.exp(-((x + .32 - y * .3) / .02) ** 2); e = np.zeros((N, N))
for _ in range(46):
    cx, cy, an, l = rng.uniform(-.8, .8), rng.uniform(-.32, .32), rng.uniform(0, 3.1), rng.uniform(.02, .065); X = (x - cx) * np.cos(an) + (y - cy) * np.sin(an); Y = -(x - cx) * np.sin(an) + (y - cy) * np.cos(an); e = np.maximum(e, lisse(1 - np.maximum(np.abs(X) / l, np.abs(Y) / (l * .38)), 0, .3))
rendu('crotte', h + e * .014, q * .3, [176, 138, 98], [84, 60, 44], creux=-e * .9, brille=.1)
# le nid : une cuvette de terre et ses œufs posés en rond
h = .10 * np.exp(-((np.hypot(x, y) - .82) / .1) ** 2) + bruit(5, .6, 6) * .05; oe = np.zeros((N, N)); m = .95 + bruit(4, .5, 5) * .06 - np.hypot(x, y)
for i in range(11):
    R, an = (.53, i / 8 * 2 * np.pi) if i < 8 else (.17, (i - 8) / 3 * 2 * np.pi + .4); cx, cy = R * np.cos(an), R * np.sin(an); X = (x - cx) * np.cos(an) + (y - cy) * np.sin(an); Y = -(x - cx) * np.sin(an) + (y - cy) * np.cos(an); z = np.sqrt(np.clip(1 - (X / .2) ** 2 - (Y / .155) ** 2, 0, 1)); h = np.maximum(h, np.where(z > 0, .02 + z * .2, -1)); oe = np.maximum(oe, lisse(z, 0, .2))
rendu('oeufs', h, m, [238, 218, 182], [116, 78, 50], creux=(1 - oe) * .72, brille=.2)
# la dent du tyrannosaure : une banane, la couronne brillante et crénelée d'un côté, la longue racine mate de l'autre
s = np.clip((x + .95) / 1.9, 0, 1); ax = .30 - .62 * (s - .42) ** 2 * 1.9 + .0; e = .235 * np.where(s < .55, .72 + .28 * lisse(s, 0, .4), np.sqrt(np.clip(1 - ((s - .55) / .45) ** 1.7, 0, 1))); q = np.abs(y + ax - .12) / (e + 1e-6); m = np.where((x > -.95) & (x < .95), (1 - q) * e, -1); m = np.minimum(m, (x + .95) + .02 * np.sin(y * 40)); cour = lisse(s + bruit(4, .5, 6) * .03, .47, .50); h = .27 * e / .235 * np.sqrt(np.clip(1 - q ** 2, 0, 1)); bas = (y + ax - .12) / (e + 1e-6); den = .012 * np.abs(np.sin(x * 95)) * lisse(bas, .82, .94) * cour; h = h - den - .02 * (1 - cour) + bruit(6, .7, 5) * .022 * (1 - cour) + bruit(4, .5, 3) * .006; str_ = np.abs(np.sin((y + ax) * 60 + bruit(3) * 6)) * .16 * cour
rendu('trex', h, m, [226, 196, 146], [104, 66, 38], creux=np.clip((1 - cour) * .3 + str_ * .7, 0, 1), brille=.45)
# une plaque de stégosaure : une grande feuille d'os, avec les sillons des vaisseaux
yy = (y + .95) / 1.9; larg = .78 * np.where(yy < .62, np.clip(yy / .62, 0, 1) ** .72, np.sqrt(np.clip(1 - ((yy - .62) / .42) ** 2 * .82, 0, 1))) * (1 + bruit(5, .55, 5) * .06); m = np.minimum(larg - np.abs(x - .05 * np.sin(yy * 4)), .94 - y); h = .16 * lisse(m, 0, .34) ** .6 + .09 * np.exp(-(x / .2) ** 2) * lisse(yy, .5, 1); sil = np.zeros((N, N))
for i in range(-6, 7):
    c = i * .115 * (1.35 - yy) * 1.15 + .03 * np.sin(yy * 9 + i * 2); sil = np.maximum(sil, np.exp(-((x - c) / .011) ** 2) * lisse(m, .03, .12) * lisse(.93 - yy, 0, .2))
rendu('plaque', h - .016 * sil + bruit(6, .65, 6) * .02, m, [222, 194, 150], [110, 74, 48], creux=sil * .5, brille=.15)
# le crâne du ptéranodon : une crête, un œil, deux longs becs sans dents
P = lambda pts, f: np.asarray((lambda im: (ImageDraw.Draw(im).polygon([((a + 1) * N / 2, (b + 1) * N / 2) for a, b in pts], fill=255), im.filter(ImageFilter.GaussianBlur(f)))[1])(Image.new('L', (N, N)))).astype('f4') / 255
haut = [(-.96, -.42), (-.62, -.36), (-.3, -.2), (-.08, -.06), (.2, .02), (.95, .13), (.2, .115), (-.1, .13), (-.3, .13), (-.38, .02), (-.6, -.18)]; bas = [(-.36, .2), (-.1, .185), (.3, .165), (.86, .16), (.3, .215), (-.1, .27), (-.33, .28)]
f = np.maximum(P(haut, 3), P(bas, 3)); h = .12 * np.sqrt(np.clip(2 * np.maximum(P(haut, 26), P(bas, 20)) - .25, 0, 2)) * f + bruit(6, .65, 6) * .012; trou = np.maximum(lisse(1 - np.hypot((x + .24) / .062, (y + .02) / .068), 0, .3), lisse(1 - np.hypot((x + .06) / .13, (y - .045 - .1 * (x + .06)) / .03), 0, .4)); h -= .09 * trou
rendu('pteranodon', h, (f - .5) * .1, [226, 202, 160], [104, 74, 50], creux=trou * .8, brille=.2)
