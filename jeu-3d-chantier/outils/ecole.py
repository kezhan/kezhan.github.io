"""L'école, morceau par morceau, comme la grue la pose -> modeles/ecole.glb   (python3 outils/ecole.py)
Emprise 12 m x 7 m, la façade regarde vers -Y (vers l'enfant dans le jeu). Murs de 3,2 m, faîtage à 5,6 m."""
from atelier import *

CREPI, BR, PIERRE, BET = hexa('#fbe9c6'), hexa('#c4552f'), hexa('#e8dcc4'), hexa('#bcb6aa')
BLANC, BLEU, VITRE, TUILE, BOISC = hexa('#fbf8ef'), hexa('#2f86c9'), hexa('#2b5f7d'), hexa('#c9502c'), hexa('#c98f4e')
FONCE, OR, ROUGE = hexa('#33383f'), hexa('#f2b52c'), hexa('#dd3b30')
L, P, H, EP, HB = 12.0, 7.0, 3.2, .3, .95      # longueur, profondeur, hauteur, épaisseur, haut du soubassement en brique
RISE, DEB = 2.35, .5                            # montée du toit, débord


def mur(nom, lg, trous=(), pignon=False, haut=H):
    """Un mur debout sur son bas, de x=-lg/2 à lg/2, l'extérieur vers -Y. trous : (x0, x1, z0, z1)."""
    m = Modele(nom, ao=1.0, force=.5); p = m.racine
    xs = sorted({-lg / 2, lg / 2, *[t[0] for t in trous], *[t[1] for t in trous]})
    for x0, x1 in zip(xs, xs[1:]):
        libre = [(0, haut)]
        for t in trous:
            if t[0] <= x0 and t[1] >= x1:
                libre = [q for a, b in libre for q in ((a, min(b, t[2])), (max(a, t[3]), b)) if q[1] - q[0] > .001]
        for a, b in libre:
            for u, v, c, mt, e in ((a, min(b, HB), BR, BRIQUE, EP + .06), (max(a, HB), b, CREPI, mat(.9), EP)):
                if v - u > .001: p.boite(((x0 + x1) / 2, 0, (u + v) / 2), (x1 - x0, e, v - u), c, mt, b=0)
    if haut >= H:
        # le bandeau de pierre au-dessus des briques, interrompu par la porte, et le chaînage du haut
        for x0, x1 in zip(xs, xs[1:]):
            if not any(t[0] <= x0 and t[1] >= x1 and t[2] < HB < t[3] for t in trous): p.boite(((x0 + x1) / 2, -.0, HB + .03), (x1 - x0, EP + .14, .1), PIERRE, mat(.8), b=.0)
        p.boite((0, 0, haut - .09), (lg, EP + .1, .18), PIERRE, mat(.8), b=.03)
        for t in trous:                                  # linteaux de pierre
            p.boite(((t[0] + t[1]) / 2, -.02, t[3] + .1), (t[1] - t[0] + .36, EP + .08, .2), PIERRE, mat(.8), b=.03)
    if pignon:
        r = RISE * (lg / 2) / (P / 2)
        p.profil([(-lg / 2, haut), (lg / 2, haut), (0, haut + r)], -EP / 2, EP / 2, CREPI, mat(.9), b=0)
        q = [(.42 * math.cos(TAU * k / 24), haut + .75 + .42 * math.sin(TAU * k / 24)) for k in range(24)]
        p.profil(q, -EP / 2 - .06, -EP / 2 + .02, PIERRE, mat(.8), b=.02, seg=1); p.profil([(x * .74, haut + .75 + (z - haut - .75) * .74) for x, z in q], -EP / 2 - .075, -EP / 2, VITRE, VERRE, b=0)
    # les crochets de levage : c'est par là que la grue attrape le mur
    if haut >= H:
        for s in (-1, 1): p.tube([(s * lg * .28 - .1, 0, haut - .02), (s * lg * .28 - .1, 0, haut + .14), (s * lg * .28 + .1, 0, haut + .14), (s * lg * .28 + .1, 0, haut - .02)], .03, FONCE, ACIER, seg=6)
    return m


FEN = [(-5.0, -3.5), (-2.95, -1.45), (1.45, 2.95), (3.5, 5.0)]
T_AV = [(a, b, 1.05, 2.5) for a, b in FEN] + [(-.85, .85, 0, 2.45)]
T_AR = [(-4.6, -3.1, 1.05, 2.5), (-.75, .75, 1.05, 2.5), (3.1, 4.6, 1.05, 2.5)]
T_CO = [(-.75, .75, 1.05, 2.5)]


def fenetre(p, r, x0, x1, z0, z1, volets=True):
    """Encadrement blanc, croisillons, vitre, appui de pierre, volets bleus. r : le repère du mur."""
    p.repere = r; x, w, z, h = (x0 + x1) / 2, x1 - x0, (z0 + z1) / 2, z1 - z0
    p.boite((x, .02, z), (w, .04, h), VITRE, VERRE, b=0)
    for s in (-1, 1):
        p.boite((x + s * (w / 2 - .05), -.04, z), (.1, .14, h), BLANC, PLASTIQUE, b=.02); p.boite((x, -.04, z + s * (h / 2 - .05)), (w, .14, .1), BLANC, PLASTIQUE, b=.02)
        if volets:
            c = x + s * (w / 2 + .24)
            p.boite((c, -.21, z), (.44, .07, h + .06), BLEU, PEINTURE, b=.02)
            for k in range(6): p.boite((c, -.25, z - h / 2 + .2 + k * (h - .4) / 5), (.32, .04, .1), mel(BLEU, (1, 1, 1), .12), PEINTURE, b=.0)
    p.boite((x, -.03, z), (.07, .1, h - .1), BLANC, PLASTIQUE, b=.015); p.boite((x, -.03, z + .12), (w - .1, .08, .06), BLANC, PLASTIQUE, b=.0)
    p.boite((x, -.22, z0 - .05), (w + .24, .28, .1), PIERRE, mat(.8), b=.03)
    p.repere = Matrix.Identity(4)


def fenetre_seule(nom, volets):
    """Une fenêtre, centrée sur x = 0, à poser dans un trou de 1,5 m x 1,45 m ; le jeu la recopie neuf fois."""
    m = Modele(nom, ao=.6, force=.5); fenetre(m.racine, Matrix.Identity(4), -.75, .75, 1.05, 2.5, volets); return m


def porte():
    """La grande porte rouge à deux battants. Origine : en bas, au milieu du mur."""
    m = Modele('porte', ao=.6, force=.5); p = m.racine
    for s in (-1, 1):
        p.boite((s * .4, .0, 1.12), (.78, .09, 2.24), ROUGE, PEINTURE, b=.025)
        p.boite((s * .4, -.05, 1.62), (.5, .04, .82), VITRE, VERRE, b=.02); p.boite((s * .4, -.05, .55), (.5, .05, .6), mel(ROUGE, (1, 1, 1), .1), PEINTURE, b=.03)
        p.boite((s * .84, -.05, 1.2), (.12, .2, 2.44), BLANC, PLASTIQUE, b=.02); p.tube([(s * .09, -.06, 1.0), (s * .09, -.14, 1.03), (s * .09, -.14, 1.27), (s * .09, -.06, 1.3)], .022, OR, metal(.25), seg=6)
    p.boite((0, -.05, 2.35), (1.8, .2, .2), BLANC, PLASTIQUE, b=.03)
    return m


def dalle():
    m = Modele('dalle', sol=False, ao=.8); m.racine.boite((0, 0, -.35), (L + .5, P + .5, .7), BET, BETON, b=.05); return m


def perron():
    m = Modele('perron', ao=.6); p = m.racine
    for k in range(3): p.boite((0, -.2 - .3 * k + .0, (.3 - k * .1) / 2), (2.7 + k * .3, .5 + .0, .3 - k * .1), PIERRE, BETON, b=.03)
    for s in (-1, 1):
        p.tube([(s * 1.28, 0, .28), (s * 1.28, 0, 1.1), (s * 1.38, -.75, .85), (s * 1.38, -.75, .08)], .035, BLEU, PEINTURE, seg=8)
    return m


def murs_bas():
    """Le premier mètre de murs, tout en brique : ce que les brouettes de l'enfant ont permis de monter."""
    m = Modele('murs_bas', ao=.7, force=.5); p = m.racine; h = .95; e = .3
    def pan(cx, cy, lg, long_x, porte=False):
        for a, b in (((-lg / 2, -.85), (.85, lg / 2)) if porte else ((-lg / 2, lg / 2),)):
            t = (b - a, e, h) if long_x else (e, b - a, h)
            c = ((a + b) / 2 + cx, cy, h / 2) if long_x else (cx, (a + b) / 2 + cy, h / 2)
            p.boite(c, t, BR, BRIQUE, b=0)
            # quelques briques d'attente sur le dessus
            n = int((b - a) / .46)
            for k in range(n):
                if (k * 7 + int(cx * 3 + cy * 5)) % 3 == 0:
                    q = a + .23 + k * .46; p.boite(((q + cx), cy, h + .09) if long_x else (cx, q + cy, h + .09), (.42, .24, .17) if long_x else (.24, .42, .17), mel(BR, (0, 0, 0), .1 * (k % 3)), mat(.9), b=0)
    pan(0, -P / 2 + e / 2, L, True, True); pan(0, P / 2 - e / 2, L, True); pan(-L / 2 + e / 2, 0, P - 2 * e, False); pan(L / 2 - e / 2, 0, P - 2 * e, False)
    return m


def charpente():
    """Origine : le haut des murs, au milieu."""
    m = Modele('charpente', ao=.8, sol=False, force=.5); p = m.racine; d = P / 2; r = RISE
    for k in range(5):
        x = -L / 2 + .55 + k * (L - 1.1) / 4
        p.barre((x, -d, .08), (x, d, .08), .16, BOISC, BOIS, b=.015); p.barre((x, 0, .1), (x, 0, r), .15, BOISC, BOIS, b=.015)
        for s in (-1, 1):
            p.barre((x, s * (d + .35), -.12), (x, 0, r + .06), .17, BOISC, BOIS, b=.015); p.barre((x, 0, .25), (x, s * d * .5, r * .5), .12, BOISC, BOIS)
    for y, z in ((0, r + .12), (-d * .5, r * .5 + .18), (d * .5, r * .5 + .18), (-d, .2), (d, .2)): p.barre((-L / 2 - .3, y, z), (L / 2 + .3, y, z), .15, hexa('#d9a363'), BOIS, b=.015)
    return m


def toit():
    """Un seul pan, celui de la façade ; le jeu le retourne pour faire l'autre. Origine : le haut des murs, au milieu."""
    m = Modele('toit', ao=.7, sol=False, force=.55); p = m.racine; d, r = P / 2, RISE; lx = L / 2 + DEB
    pente = math.atan2(r, d); lg = math.hypot(d, r) + .62
    for s in (-1,):
        q = Matrix.Translation(Vector((0, 0, r + .27))) @ (rot('X', math.degrees(pente)) if s < 0 else rot('Z', 180) @ rot('X', math.degrees(pente)))
        p.repere = q                                     # x le long du faîte, -y vers la gouttière
        p.boite((0, -lg / 2, -.05), (2 * lx, lg, .12), hexa('#8f3a22'), mat(.9), b=.02)
        nr, nc = 9, 25
        for i in range(nr):
            for k in range(nc):
                x = -lx + (k + .5) * 2 * lx / nc; y = -(i + .62) * lg / nr; w = lx / nc
                t = ((i * 37 + k * 91) % 17) / 17; c = mel(mel(TUILE, hexa('#e07a45'), t * .55), hexa('#a53d25'), ((i * 13 + k * 29) % 7) / 7 * .35)
                bm = bmesh.new(); an = []
                for v, yy, zz in ((0, lg / nr * .62, .0), (1, -lg / nr * .5, .055)):
                    an.append([bm.verts.new((w * math.cos(a) * .99, yy, max(0, math.sin(a)) * .1 + zz)) for a in [math.pi * j / 4 for j in range(5)]])
                for j in range(4): bm.faces.new((an[0][j], an[0][j + 1], an[1][j + 1], an[1][j]))
                bmesh.ops.recalc_face_normals(bm, faces=bm.faces)
                if bm.faces[0].normal.z < 0: bmesh.ops.reverse_faces(bm, faces=bm.faces)
                bm.normal_update(); p.ajoute(bm, c, mat(.62), Matrix.Translation(Vector((x, y, .005))))
        for e in (-1, 1): p.boite((e * (lx + .03), -lg / 2, .0), (.09, lg + .04, .24), BLANC, PLASTIQUE, b=.02)
        p.repere = Matrix.Identity(4)
        yb = s * (d + .62 * math.cos(pente)); zb = r + .2 - lg * math.sin(pente)
        p.tube([(-lx - .05, yb, zb), (lx + .05, yb, zb)], .085, BLANC, PLASTIQUE, seg=8)
        p.tube([(lx - .25, yb, zb), (lx - .4, s * (d + .05), zb - .35), (lx - .4, s * (d + .08), -H + .05)], .055, BLANC, PLASTIQUE, seg=8) if s < 0 else None
    for k in range(20): p.cyl((-lx + k * 2 * lx / 20, 0, r + .29), (-lx + (k + 1.08) * 2 * lx / 20, 0, r + .31), .15, TUILE, mat(.62), seg=10, b=0, r1=.135)
    return m


def clocher():
    """Le petit clocheton : horloge, cloche, toit pointu et girouette. Origine sur le faîte."""
    m = Modele('clocher', ao=.7, sol=False, force=.5); p = m.racine
    p.boite((0, 0, .05), (1.5, 1.5, 1.1), CREPI, mat(.9), b=.04); p.boite((0, 0, .62), (1.7, 1.7, .12), PIERRE, mat(.8), b=.04)
    for s in (-1, 1):
        q = Matrix.Identity(4) if s < 0 else rot('Z', 180)
        p.repere = q
        p.cyl((0, -.74, .12), (0, -.82, .12), .44, FONCE, PLASTIQUE, seg=28, b=.02); p.cyl((0, -.8, .12), (0, -.84, .12), .38, BLANC, PLASTIQUE, seg=28, b=.01)
        for k in range(12):
            a = TAU * k / 12; p.boite((.31 * math.sin(a), -.845, .12 + .31 * math.cos(a)), (.03, .015, .08 if k % 3 == 0 else .04), FONCE, MAT, b=0, r=rot('Y', math.degrees(a)))
        p.boite((-.075, -.85, .16), (.045, .02, .2), FONCE, MAT, b=0, r=rot('Y', -60)); p.boite((0, -.855, .24), (.03, .02, .27), FONCE, MAT, b=0)      # il est 10 heures (vu de face)
        p.repere = Matrix.Identity(4)
    for sx in (-1, 1):
        for sy in (-1, 1): p.boite((sx * .6, sy * .6, 1.18), (.16, .16, 1.05), BLANC, PLASTIQUE, b=.03)
    p.revol([(.0, .62), (.1, .6), (.16, .5), (.2, .25), (.3, .08), (.33, .0), (.28, .0), (.0, .3)], OR, metal(.22), 24, Matrix.Translation(Vector((0, 0, .92)))); p.boule((0, 0, .93), .07, FONCE, ACIER, sub=2); p.barre((-.6, 0, 1.58), (.6, 0, 1.58), .09, BOISC, BOIS)
    p.boite((0, 0, 1.75), (1.6, 1.6, .12), PIERRE, mat(.8), b=.04)
    p.revol([(1.22, 1.8), (.75, 2.25), (.32, 2.95), (.0, 3.75)], BLEU, mat(.45), 4, rot('Z', 45))
    p.cyl((0, 0, 3.6), (0, 0, 4.25), .025, FONCE, ACIER, seg=6, b=0); p.boule((0, 0, 3.8), .09, OR, metal(.25), sub=2)
    p.profil([(-.42, 4.1), (-.15, 4.16), (.2, 4.16), (.2, 4.28), (.48, 4.12), (.2, 3.96), (.2, 4.08), (-.15, 4.08), (-.42, 4.02)], -.015, .015, OR, metal(.3), b=0)
    return m


def enseigne():
    """Le panneau posé au bord du toit, au-dessus de la porte. Origine : au sol, au milieu de l'école."""
    m = Modele('enseigne', ao=.5, sol=False, force=.4); p = m.racine; y, z = -4.28, 3.98
    p.profil([(-1.75, z - .36), (1.75, z - .36), (1.75, z + .3), (.9, z + .42), (0, z + .62), (-.9, z + .42), (-1.75, z + .3)], y - .06, y + .06, BLANC, PEINTURE, rond=.08, b=.03)
    p.profil([(-1.63, z - .26), (1.63, z - .26), (1.63, z + .22), (.88, z + .33), (0, z + .51), (-.88, z + .33), (-1.63, z + .22)], y - .09, y, BLEU, PEINTURE, rond=.06, b=.02)
    p.texte('ÉCOLE', (0, y - .1, z - .18), .56, .025, BLANC)
    for s in (-1, 1): p.barre((s * 1.2, y + .05, z - .3), (s * 1.2, y + .9, z + .15), .06, FONCE, ACIER)
    return m


if __name__ == '__main__':
    exporte('ecole', [dalle(), perron(), murs_bas(), mur('mur_avant', L, T_AV), mur('mur_arriere', L, T_AR), mur('mur_cote', P - 2 * EP, T_CO, True), fenetre_seule('fenetre', True), fenetre_seule('fenetre_ar', False), porte(), charpente(), toit(), clocher(), enseigne()])
