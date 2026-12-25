from commun import *
class Partage(Film):
    """Une moitié, un quart : partager, c'est faire des parts égales ; plus on coupe, plus la part est petite."""
    def part(self, r, a, n, couleur=OR): return Sector(radius=r, angle=TAU / n, start_angle=a, fill_color=couleur, fill_opacity=1, stroke_color=ENCRE, stroke_width=6)
    def pizza(self, n, r=1.9, c=ORIGIN):
        g = VGroup(Circle(r, color=ENCRE, stroke_width=6, fill_color=OR, fill_opacity=1)) if n == 1 else VGroup(*[self.part(r, PI / 2 + i * TAU / n, n) for i in range(n)])
        for i in range(8):
            a = PI / 8 + i * TAU / 8; g[int(((a - PI / 2) % TAU) / (TAU / n))].add(Dot(r * .74 * np.array([np.cos(a), np.sin(a), 0]), radius=.15, color=CORAIL))
        return g.shift(c)
    def construct(self):
        t = self.titre("Partager en parts égales")
        p = self.pizza(1); self.play(GrowFromCenter(p)); self.dire("Une pizza entière.")
        a, b = self.visage(LEFT * 5), self.visage(RIGHT * 5, couleur=BLEU); self.play(FadeIn(a, shift=RIGHT), FadeIn(b, shift=LEFT)); self.dire("Deux amis veulent la même part. Où couper ?", 2.6)
        d = self.pizza(2); l = Line(UP * 2.3, DOWN * 2.3, color=CORAIL, stroke_width=9); self.play(Create(l), run_time=.9); self.remove(p); self.add(d, l); self.play(FadeOut(l), run_time=.3)
        self.play(d[0].animate.shift(LEFT * 1.1), d[1].animate.shift(RIGHT * 1.1)); u = VGroup(*[self.moitie(x) for x in (LEFT * 1.75, RIGHT * 1.75)])
        self.dire("Deux parts égales : chacun a une moitié.", 1.2); self.play(FadeIn(u)); self.wait(1.6)
        self.play(FadeOut(u), d[0].animate.shift(RIGHT * 1.1), d[1].animate.shift(LEFT * 1.1))
        c, e = self.visage(LEFT * 5 + DOWN * 1.6, couleur=VERT), self.visage(RIGHT * 5 + DOWN * 1.6, couleur=VIOLET)
        self.play(a.animate.shift(UP * 1), b.animate.shift(UP * 1), FadeIn(c), FadeIn(e)); self.dire("Et si on est quatre ?", 2.4)
        q = self.pizza(4); l = Line(LEFT * 2.3, RIGHT * 2.3, color=CORAIL, stroke_width=9); self.play(Create(l), run_time=.9); self.remove(d); self.add(q, l); self.play(FadeOut(l), run_time=.3)
        self.play(*[q[i].animate.shift(.55 * np.array([np.cos(PI * .75 + i * PI / 2), np.sin(PI * .75 + i * PI / 2), 0])) for i in range(4)]); self.dire("Quatre parts égales : chacun a un quart.", 2)
        self.play(FadeOut(a, b, c, e), q.animate.scale(.001).set_opacity(0), run_time=.7); self.remove(q)
        m = self.part(1.9, PI / 2, 2); k = self.part(1.9, PI / 2, 4); m.move_to(LEFT * 3); k.move_to(RIGHT * 3); f = [self.fraction(1, n).next_to(x, RIGHT, buff=.5) for n, x in ((2, m), (4, k))]
        self.play(FadeIn(m), FadeIn(k), FadeIn(f[0]), FadeIn(f[1])); self.dire("Quelle part est la plus grande ?", 2.8)
        self.play(k.animate.set_fill(CORAIL).align_to(m, UR), FadeOut(f[1])); self.dire("La moitié ! Plus on partage, plus la part est petite.", 2.6)
        z = self.part(1.9, PI, 4, BLEU); z.align_to(m, DR); self.play(GrowFromPoint(z, m.get_right())); self.dire("Deux quarts font une moitié.", 2.6)
        self.fin()
    def moitie(self, c): return self.fraction(1, 2).move_to(c)
    def fraction(self, a, b): return VGroup(Text(str(a), font_size=54), Line(LEFT * .32, RIGHT * .32, color=ENCRE, stroke_width=7), Text(str(b), font_size=54)).arrange(DOWN, buff=.12)
