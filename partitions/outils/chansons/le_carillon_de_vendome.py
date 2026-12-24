# Le carillon de Vendôme
# Chanson du XVe siècle sur les dernières villes du dauphin Charles (le futur Charles VII) ; elle se chante aussi en canon.
# Un seul couplet : la chanson n'en a pas d'autre. Les noms des villes restent en français dans toutes les langues.

# les trois sortes de mesures de la main gauche au niveau 10 : « ré mi » (sol puis do), « do », et les cloches de la fin
D = "g,16 d g b g,16 e g c' |"
C = "c,16 g, c e g e c g, |"
RE_MI = "d'''8 b'' e''' c''' |"
DO = "e'''8 c''' g'' c''' |"

CHANSON = dict(
  titre='Le carillon de Vendôme',
  dessin='⛪',
  origine='fr',
  mesure='2/4',
  tempo=100,  # noires par minute
  debut=14,  # niveau 1 : « Mes amis, que reste-t-il à ce Dauphin si gentil ? »
  melodie="""
    d'4 e'4 | c'4. c'8 | d'4 e'4 | c'2 |
    d'4 e'4 | f'4 e'4 | d'4 e'4 | c'2 |
    d'4 e'4 | c'2 | d'4 e'4 | c'2 |
    d'4 e'4 | f'4 e'4 | d'4 e'4 | c'4 e'4 |
    d'2 | c'4 e'4 | d'2 | c'4 r4""",
  doigts="2 3 1 1 2 3 1 2 3 4 3 2 3 1 2 3 1 2 3 1 2 3 4 3 2 3 1 3 2 1 3 2 1",
  cinq_doigts="""
    d'4 e'4 | c'4. c'8 | d'4 e'4 | c'2 |
    d'4 e'4 | f'4 e'4 | d'4 e'4 | c'2 |
    d'4 e'4 | c'2 | d'4 e'4 | c'2 |
    d'4 e'4 | f'4 e'4 | d'4 e'4 | c'4 e'4 |
    d'2 | c'4 e'4 | d'2 | c'4 r4""",
  doigts_cinq="2 3 1 1 2 3 1 2 3 4 3 2 3 1 2 3 1 2 3 1 2 3 4 3 2 3 1 3 2 1 3 2 1",
  accords="""
    G*2 | C*2 | G*2 | C*2 | G*2 | G7*1 C*1 | G*2 | C*2 |
    G*2 | C*2 | G*2 | C*2 | G*2 | G7*1 C*1 | G*2 | C*2 |
    G7*2 | C*2 | G7*2 | C*2""",
  paroles=dict(
    fr="""
        Mes a- mis, que | res- te- t-il | à ce Dau- phin | si gen- til~? |
        Or- lé- ans, | Beau- gen- cy, | No- tre- Da- me | de Clé- ry, | Ven- dô- me, | Ven- dô- me~!""",
    en="""
        My good friends, what | still re- mains | to our Dau- phin, | prince so kind? |
        Or- lé- ans, | Beau- gen- cy, | No- tre- Da- me | de Clé- ry, | Ven- dô- me, | Ven- dô- me!""",
    it="""
        Ca- ri~a- mi- ci, | che ri- man | al Del- fi- no | sì gen- til~? |
        Or- lé- ans, | Beau- gen- cy, | No- tre- Da- me | de Clé- ry, | Ven- dô- me, | Ven- dô- me!""",
    lb="""
        Dir léif Frënn, wat | bleift dann nach | ei- sem Dau- phin, | brav a gutt~? |
        Or- lé- ans, | Beau- gen- cy, | No- tre- Da- me | de Clé- ry, | Ven- dô- me, | Ven- dô- me!""",
    de="""
        Lie- be Freun- de, | was bleibt noch | un- serm Dau- phin, | der so gut? |
        Or- lé- ans, | Beau- gen- cy, | No- tre- Da- me | de Clé- ry, | Ven- dô- me, | Ven- dô- me!""",
    zh="""
        朋 友 们 啊， | 还 剩 啥 | 留 给 太 子， | 好 殿 下？ |
        奥 尔 良， | 博 让 西， | 克 莱 里 的 | 圣 母 堂， | 旺 多 姆， | 旺 多 姆！""",
  ),
  niveaux={
    # le chant une octave plus haut, la main gauche roule : sol puis do sous « ré mi »
    8: dict(pedale=True,
      md=r"""
        d''4\mf e'' | c''4. c''8 | d''4 e'' | c''2 |
        d''4 e'' | f''4 e'' | d''4 e'' | c''2 |
        d''4\p e'' | c''2 | d''4 e'' | c''2 |
        d''4\mf e'' | f''4 e'' | d''4 e'' | c''4 e''\f |
        d''2 | c''4 e'' | d''2 | c''4 r4""",
      mg=r"""
        b,8 g c g | c8 g e g | b,8 g c g | c8 g e g |
        b,8 g c g | b,8 f c g | b,8 g c g | c8 g e g |
        b,8 g c g | c8 g e g | b,8 g c g | c8 g e g |
        b,8 g c g | b,8 f c g | b,8 g c g | c8 g e g |
        b,8 g f g | c8 g e g | <b, f g>2 | <c e g>4 r4"""),
    # tierces à droite, grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        <b' d''>4\mf <c'' e''> | <e' c''>4. <e' c''>8 | <b' d''>4 <c'' e''> | <e' g' c''>2 |
        <b' d''>4 <c'' e''> | <d'' f''>4 <c'' e''> | <b' d''>4 <c'' e''> | <e' g' c''>2 |
        <b' d''>4\p <c'' e''> | <e' g' c''>2 | <b' d''>4 <c'' e''> | <e' g' c''>2 |
        <b' d''>4\mf <c'' e''> | <d'' f''>4 <c'' e''> | <b' d''>4 <c'' e''> | <e' c''>4 <c'' e''>\f |
        <g' b' d''>2 | <e' c''>4 <c'' e''> | <g' b' d''>2 | <e' g' c''>4 r4""",
      mg=r"""
        g,8 d c g | c,8 g, e g | g,8 d c g | c,8 g, e g |
        g,8 d c g | g,8 f c g | g,8 d c g | c,8 g, e g |
        g,8 d c g | c,8 g, e g | g,8 d c g | c,8 g, e g |
        g,8 d c g | g,8 f c g | g,8 d c g | c,8 g, e g |
        g,8 d g b | c,8 g, c e | g,8 d g b | <c, g, c>4 r4"""),
    # Concert : les cloches sonnent tout en haut, le chant à pleins accords sur des arpèges, un écho lointain,
    # puis le carillon : le chant passe à la main gauche, en octaves, sous les cloches de la main droite, qui s'éteignent
    10: dict(intro=8, pedale=True,
      md=r"""
        e'''8\mf d''' c'''4 | e'''8 d''' c'''4 | g''8\> e'' d'' c'' | <e' g' c''>2\! |
        <g' b' d''>4\f <g' c'' e''> | <e' g' c''>4. <e' g' c''>8 | <g' b' d''>4 <g' c'' e''> | <e' g' c''>2 |
        <g' b' d''>4 <g' c'' e''> | <a' c'' f''>4 <g' c'' e''> | <g' b' d''>4 <g' c'' e''> | <e' g' c''>2 |
        <d'' d'''>4\p <e'' e'''> | <c'' c'''>2 | <d'' d'''>4 <e'' e'''> | <c'' c'''>2 |
        <d'' d'''>4\mf\< <e'' e'''> | <f'' f'''>4 <e'' e'''> | <d'' d'''>4 <e'' e'''> | <c'' c'''>4 <e'' g'' c''' e'''>\ff |
        <d'' g'' b'' d'''>2 | <c'' e'' g'' c'''>4 <e'' g'' c''' e'''> | <d'' g'' b'' d'''>2 | <c'' e'' g'' c'''>4 r4 |
        """ + RE_MI.replace("d'''8", "d'''8\\p") + DO + RE_MI + DO + RE_MI + r""" d'''8 b'' c''' g'' | """ + RE_MI + DO + r"""
        """ + RE_MI + DO + RE_MI + DO + RE_MI + r""" d'''8 b'' c''' g'' | """ + RE_MI + DO + r"""
        d'''8 b'' g'' b'' | """ + DO + r""" d'''8\> b'' g'' b'' | <e'' g'' c'''>4\! r4 |
        g''8\p e'' d'' c'' | g'8\pp e' d' c' | <e' g' c''>2\fermata""",
      mg=r"""
        <c g>2 | <c g>2 | <c g>2 | <c, c>2 |
        """ + D + C + D + C + r"""
        """ + D + r""" f,16 c f a c16 g c' e' | """ + D + C + r"""
        g16 b d' b g c' e' c' | e16 g c' g e g c' g | g16 b d' b g c' e' c' | e16 g c' g e g c' g |
        <g,, g,>8 <d g b> <g,, g,> <e g c'> | <f,, f,>8 <f a c'> <c, c> <e g c'> | <g,, g,>8 <d g b> <g,, g,> <e g c'> | <c, c>8 <e g c'> <c, c>4 |
        g,,16 g, d g b g d g, | """ + C + r""" g,,16 g, d g b g d g, | <c, g, c>4 r4 |
        <d d'>4\mf <e e'> | <c c'>4. <c c'>8 | <d d'>4 <e e'> | <c c'>2 |
        <d d'>4 <e e'> | <f f'>4 <e e'> | <d d'>4 <e e'> | <c c'>2 |
        <d d'>4 <e e'> | <c c'>2 | <d d'>4 <e e'> | <c c'>2 |
        <d d'>4 <e e'> | <f f'>4 <e e'> | <d d'>4 <e e'> | <c c'>4 <e e'> |
        <d d'>2 | <c c'>4 <e e'> | <d d'>2 | <c c'>4 r4 |
        <c g>2 | <c, g,>2 | <c,, c,>2\fermata"""),
  },
)
