from commun import *
def pts(l, c, coul, pas=.62, r=.22): return VGroup(*[VGroup(*[Dot([j * pas, -i * pas, 0], radius=r, color=coul) for j in range(c)]) for i in range(l)]).move_to(ORIGIN)
class Dix(Film):
    """8 + 5 : on complète dix."""
    def construct(self):
        self.titre("Compter plus vite avec dix")
        cadre = VGroup(*[Square(.95, color=ENCRE, stroke_width=4).move_to([(j - 2) * .95, (.5 - i) * .95, 0]) for i in range(2) for j in range(5)]).shift(LEFT * 3)
        a = VGroup(*[Circle(.34, color=ENCRE, stroke_width=3, fill_color=CORAIL, fill_opacity=1).move_to(cadre[i]) for i in range(8)])
        b = VGroup(*[Circle(.34, color=ENCRE, stroke_width=3, fill_color=BLEU, fill_opacity=1).move_to([2.2 + (i % 3) * .9, .45 - (i // 3) * .9, 0]) for i in range(5)])
        self.play(Create(cadre), run_time=1); self.play(LaggedStart(*[GrowFromCenter(x) for x in a], lag_ratio=.12)); self.dire("Huit pommes rouges dans la boîte.")
        self.play(LaggedStart(*[GrowFromCenter(x) for x in b], lag_ratio=.12)); self.dire("Et cinq pommes bleues à côté. Combien en tout ?", 2.6)
        self.dire("Il reste deux places dans la boîte.", 1); self.play(Indicate(cadre[8], color=CORAIL), Indicate(cadre[9], color=CORAIL))
        self.play(b[0].animate.move_to(cadre[8]), b[1].animate.move_to(cadre[9]), run_time=1.3); self.dire("La boîte est pleine : ça fait dix !", 1.6)
        self.play(b[2:].animate.arrange(RIGHT, buff=.22).move_to([3.1, 0, 0])); self.dire("Dix, et encore trois : treize !", 2)
        e = Text("8 + 5 = 10 + 3 = 13", font_size=60).move_to(DOWN * 1.9); self.play(Write(e)); self.wait(2); self.fin()
class Tables(Film):
    """3 × 5 = 5 × 3 : le même rectangle."""
    def construct(self):
        self.titre("Trois fois cinq, ou cinq fois trois ?")
        g = pts(3, 5, CORAIL); [self.play(FadeIn(l, shift=RIGHT * .4), run_time=.5) for l in g]; self.dire("Trois rangées de cinq points.", 1.2)
        n = Text("3 × 5", font_size=60).next_to(g, RIGHT, buff=1); self.play(FadeIn(n)); self.dire("Et si on fait tourner le rectangle ?", 1.8)
        self.play(FadeOut(n), Rotate(g, PI / 2), run_time=1.8); m = Text("5 × 3", font_size=60).next_to(g, RIGHT, buff=1); self.play(FadeIn(m)); self.dire("Maintenant : cinq rangées de trois.", 1.6)
        self.dire("A-t-on ajouté ou enlevé un point ?", 2.6); self.dire("Non ! C'est toujours quinze.", 1.4)
        self.play(FadeOut(m), g.animate.scale(.75).move_to(UP * .9)); e = Text("3 × 5 = 5 × 3 = 15", font_size=64).move_to(DOWN * 1.5); self.play(Write(e)); self.dire("Une table apprise, et tu en connais deux !", 2.2); self.fin()
class Pairs(Film):
    """Pair et impair : se mettre par deux."""
    def construct(self):
        self.titre("Pair ou impair ?"); c = [OR, CORAIL, BLEU, VERT, VIOLET]
        a = VGroup(*[self.visage([(i - 2.5) * 1.35, 0, 0], .5, c[i % 5]) for i in range(6)]); self.play(LaggedStart(*[FadeIn(x, shift=UP * .4) for x in a], lag_ratio=.12)); self.dire("Six enfants. Chacun trouve-t-il un copain ?", 2.4)
        self.play(*[a[i].animate.move_to([(i // 2 - 1) * 3 + (-.55 if i % 2 == 0 else .55), .3, 0]) for i in range(6)], run_time=1.4); self.dire("Oui, tout le monde ! Six est un nombre pair.", 1.8)
        x = self.visage([5.6, .3, 0], .5, VIOLET, False); self.play(FadeIn(x, shift=LEFT)); self.dire("Un septième enfant arrive : il est tout seul.", 1.6); self.dire("Sept est un nombre impair.", 1.6)
        y = self.visage([6.0, .3, 0], .5, VERT); xc = self.visage([4.9, .3, 0], .5, VIOLET); self.play(FadeIn(y, shift=LEFT), Transform(x, xc), VGroup(a).animate.shift(LEFT * .4)); self.dire("Et avec huit ? Plus personne n'est seul !", 2)
        self.play(*[FadeOut(z) for z in [a, x, y]]); l = VGroup(*[Text(str(i), font_size=58, color=VERT if i % 2 == 0 else CORAIL) for i in range(1, 11)]).arrange(RIGHT, buff=.62); self.play(LaggedStart(*[FadeIn(t, shift=UP * .3) for t in l], lag_ratio=.15)); self.dire("Pair, impair, pair, impair : ils se suivent toujours.", 2.2); self.fin()
class Carres(Film):
    """1 + 3 + 5 + 7 = 4 × 4."""
    def construct(self):
        self.titre("Le secret des nombres impairs"); c = [CORAIL, OR, VERT, BLEU, VIOLET]; s = .78; o = np.array([-4.6, -1.65, 0]); tout = VGroup(); somme = None; q = [1, 4, 9, 16, 25]; mots = ["Un carré.", "J'ajoute trois : un carré de deux sur deux !", "J'ajoute cinq : trois sur trois !", "J'ajoute sept. Que va-t-il se passer ?", "Et neuf ! Toujours un carré."]
        for n in range(5):
            l = VGroup(*[Square(s, color=ENCRE, stroke_width=4, fill_color=c[n], fill_opacity=1).move_to(o + np.array([x * s, y * s, 0])) for x, y in [(i, n) for i in range(n)] + [(n, n)] + [(n, j) for j in reversed(range(n))]])
            e = VGroup(Text(" + ".join(str(2 * i + 1) for i in range(n + 1)), font_size=52), Text(f"= {n + 1} × {n + 1} = {q[n]}", font_size=52)).arrange(DOWN, buff=.3).move_to(RIGHT * 3)
            self.play(LaggedStart(*[FadeIn(x, shift=(DOWN + LEFT) * .3) for x in l], lag_ratio=.08), run_time=1.1); tout.add(l)
            self.dire(mots[n], 2.2 if n == 3 else .8); self.play(FadeIn(e) if somme is None else ReplacementTransform(somme, e), run_time=.7); somme = e; self.wait(.6)
        self.dire("Les nombres impairs à la suite fabriquent des carrés.", 2.6); self.fin()
