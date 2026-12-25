"""Les petits films du site, faits avec Manim (la bibliothèque libre née de la chaîne 3Blue1Brown, licence MIT).
   manim -qm --format mp4 fractions.py Partage     puis outils/faire.sh pour l'encodage
Règles pour les enfants : une seule idée par film, une minute au plus, des objets avant les chiffres, une pause après chaque question,
peu de mots, gros, et rien qui clignote. Les couleurs sont celles du site ; aucun texte n'utilise LaTeX."""
from manim import *
import json, pathlib
FOND, ENCRE, OR, CORAIL, VERT, BLEU, CREME, VIOLET = "#FFF8EC", "#1D2340", "#F6C85F", "#E2543B", "#3FA66B", "#4A90D9", "#FFFFFF", "#9B6BF2"
config.background_color = FOND
Text.set_default(color=ENCRE, font="Baloo 2", weight=BOLD)
class Film(Scene):
    # what is said, and when: ../<film>.json, read aloud by the site's voice (videos/lecteur.js); each pause leaves time to hear the sentence
    def setup(self): self.paroles = []
    def tear_down(self):
        d = pathlib.Path(__file__).resolve().parent.parent / (type(self).__name__.lower() + ".json")
        d.write_text(json.dumps({"duree": round(self.time, 1), "paroles": self.paroles}, ensure_ascii=False), "utf-8")
    def fin(self): self.play(*[FadeOut(x) for x in self.mobjects]); self.wait(.2)
    def titre(self, t):
        x = Text(t, font_size=52).to_edge(UP, buff=.45); self.play(Write(x), run_time=1.2); return x
    def dire(self, t, attente=1.4, couleur=ENCRE):      # one sentence at the bottom, replaced by the next one
        n = Text(t, font_size=40, color=couleur).to_edge(DOWN, buff=.55)
        if n.width > 13: n.scale_to_fit_width(13)
        vieux = getattr(self, "phrase", None)
        self.paroles.append([round(self.time, 2), t]); attente = max(attente, len(t) * .068 - .1)
        self.play(*( [FadeOut(vieux, shift=UP * .2)] if vieux else [] ), FadeIn(n, shift=UP * .2), run_time=.6); self.phrase = n; self.wait(attente)
    def visage(self, centre, r=.5, couleur=OR, content=True):
        c = Circle(r, color=ENCRE, stroke_width=5, fill_color=couleur, fill_opacity=1)
        yeux = VGroup(*[Dot(radius=r * .11, color=ENCRE).shift(RIGHT * s * r * .35 + UP * r * .15) for s in (-1, 1)])
        b = Arc(r * .42, PI * 1.2, PI * .6, color=ENCRE, stroke_width=5) if content else Arc(r * .35, PI * .25, PI * .5, color=ENCRE, stroke_width=5).shift(DOWN * r * .55)
        return VGroup(c, yeux, b).move_to(centre)
