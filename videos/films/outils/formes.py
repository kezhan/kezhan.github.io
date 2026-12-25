from commun import *
class Triangle180(Film):
    """Les trois angles d'un triangle font un demi-tour."""
    def construct(self):
        self.titre("Les trois coins du triangle"); A, B, C = np.array([-3, -1.5, 0]), np.array([2.6, -1.5, 0]), np.array([-1.2, 1.7, 0]); co = [CORAIL, OR, BLEU]
        t = Polygon(A, B, C, color=ENCRE, stroke_width=6, fill_color=CREME, fill_opacity=1); P = [A, B, C]; coins = VGroup()
        for i in range(3):
            p, u, v = P[i], P[(i + 1) % 3] - P[i], P[(i + 2) % 3] - P[i]; a, b = np.arctan2(u[1], u[0]), np.arctan2(v[1], v[0]); w = (b - a) % TAU
            if w > PI: a, w = b, TAU - w
            s = Sector(radius=.95, angle=w, start_angle=a, fill_color=co[i], fill_opacity=1, stroke_color=ENCRE, stroke_width=4).shift(p); s.w, s.a, s.p = w, a, p; coins.add(s)
        self.play(Create(t)); self.dire("Un triangle, n'importe lequel."); self.play(*[FadeIn(x, scale=.3) for x in coins]); self.dire("Coupons ses trois coins, et rangeons-les côte à côte.", 1.4)
        o = np.array([3.9, .4, 0]); self.play(t.animate.set_opacity(.35).shift(LEFT * 2.2), coins.animate.shift(LEFT * 2.2)); d = 0
        for i in (0, 2, 1):
            s = coins[i]; pivot = s.p + LEFT * 2.2; self.play(Rotate(s, ((d - s.a + PI) % TAU) - PI, about_point=pivot), run_time=.8); self.play(s.animate.shift(o - pivot), run_time=.8); d += s.w
        self.dire("Que remarques-tu ?", 2.4); l = Line(o + LEFT * 1.7, o + RIGHT * 1.7, color=VERT, stroke_width=10); self.play(Create(l)); self.dire("Une ligne toute droite : un demi-tour, 180 degrés !", 2)
        n = Polygon([-6.3, -1.3, 0], [-.7, -1.9, 0], [-2, 1.2, 0], color=ENCRE, stroke_width=6, fill_color=CREME, fill_opacity=1); self.play(Transform(t, n.set_opacity(1).set_fill(CREME))); self.dire("Et c'est vrai pour tous les triangles du monde.", 2.4); self.fin()
class Pi(Film):
    """Le tour d'un cercle : un peu plus de trois diamètres."""
    def construct(self):
        self.titre("Le nombre caché dans tous les ronds"); r = .72; x0 = -5.4; y = -1.35; sol = Line([-6.6, y, 0], [6.6, y, 0], color=ENCRE, stroke_width=5)
        c = Circle(r, color=ENCRE, stroke_width=6, fill_color=OR, fill_opacity=1).move_to([x0, y + r, 0]); ray = Line(c.get_center(), c.get_bottom(), color=CORAIL, stroke_width=7); roue = VGroup(c, ray)
        self.play(Create(sol), GrowFromCenter(roue)); self.dire("Une roue, avec un trait rouge."); k = ValueTracker(0); base = roue.copy()
        roue.add_updater(lambda m: m.become(base.copy().rotate(-k.get_value(), about_point=base[0].get_center()).shift(RIGHT * r * k.get_value())))
        tr = always_redraw(lambda: Line([x0, y, 0], [x0 + r * k.get_value() + .001, y, 0], color=CORAIL, stroke_width=12)); self.add(tr); self.dire("Elle fait un tour complet. Quelle longueur a-t-elle roulé ?", .3); self.play(k.animate.set_value(TAU), run_time=3.5, rate_func=smooth); roue.clear_updaters(); self.wait(.8)
        d = VGroup(*[Line([x0 + i * 2 * r, y + .0, 0], [x0 + (i + 1) * 2 * r, y, 0], color=[BLEU, VERT, VIOLET][i], stroke_width=16).shift(DOWN * .38) for i in range(3)]); self.play(FadeOut(roue), run_time=.4); w = Circle(r, color=ENCRE, stroke_width=6, fill_color=OR, fill_opacity=1).move_to([0, 1, 0]); lw = Line(w.get_left(), w.get_right(), color=BLEU, stroke_width=14); self.play(FadeIn(w), Create(lw)); self.dire("Mesurons avec la largeur de la roue.", 1)
        for i in range(3): self.play(TransformFromCopy(lw, d[i]), run_time=.8); self.play(FadeIn(Text(str(i + 1), font_size=36).next_to(d[i], UP, buff=.55)), run_time=.25)
        reste = Line([x0 + 6 * r, y, 0], [x0 + TAU * r, y, 0], color=ENCRE, stroke_width=16).shift(DOWN * .38); self.play(Create(reste)); self.dire("Trois largeurs, et encore un petit bout !", 1.8)
        e = Text("π = 3,14159…", font_size=60).move_to([3.7, 1, 0]); self.play(Write(e)); self.dire("Petite roue ou grande roue, c'est toujours pareil. Ce nombre s'appelle pi.", 2.4); self.fin()
class Aires(Film):
    """L'aire d'un triangle : la moitié d'un rectangle."""
    def construct(self):
        self.titre("Un triangle dans un rectangle"); w, h, x = 5, 2.8, 1.7; o = np.array([-w / 2, -1.35, 0]); K = [o, o + RIGHT * w, o + RIGHT * w + UP * h, o + UP * h]; S = o + RIGHT * x + UP * h; f = o + RIGHT * x
        R_ = Polygon(*K, color=ENCRE, stroke_width=6, fill_color=CREME, fill_opacity=1); self.play(Create(R_)); T = Polygon(K[0], K[1], S, color=ENCRE, stroke_width=6, fill_color=CORAIL, fill_opacity=1); self.play(FadeIn(T)); self.dire("Quelle place prend le triangle rouge ?", 2.4)
        self.play(Create(DashedLine(S, f, color=ENCRE, stroke_width=5))); self.dire("Coupons le rectangle en deux.", 1)
        a, b = Polygon(K[0], S, K[3], color=ENCRE, stroke_width=5, fill_color=BLEU, fill_opacity=1), Polygon(K[1], K[2], S, color=ENCRE, stroke_width=5, fill_color=VERT, fill_opacity=1); self.play(FadeIn(a), FadeIn(b)); self.dire("Le bleu recouvre exactement le morceau rouge à côté de lui…", 1)
        a2 = a.copy(); self.play(Rotate(a, PI, about_point=(K[0] + S) / 2), run_time=1.4); self.dire("… et le vert aussi !", .6); self.play(Rotate(b, PI, about_point=(K[1] + S) / 2), run_time=1.4)
        self.dire("Le triangle, c'est la moitié du rectangle.", 1.6); g = VGroup(*[m for m in self.mobjects if isinstance(m, VMobject) and m.get_center()[1] < 2 and m is not self.phrase]); self.play(g.animate.scale(.7).shift(UP * .65)); e = Text("aire = base × hauteur ÷ 2", font_size=52).move_to(DOWN * 1.9); self.play(Write(e)); self.wait(2.4); self.fin()
