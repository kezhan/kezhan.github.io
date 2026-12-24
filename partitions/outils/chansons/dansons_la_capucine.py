# Dansons la capucine
CHANSON = dict(
  titre='Dansons la capucine',
  dessin='💃',
  origine='fr',
  mesure='2/4',
  tempo=80,  # noires par minute
  debut=13,  # niveau 1 : les deux premiers vers
  melodie="""
    c'4 d'8 d'8 | g'8 g'8 e'8 e'8 | c'4 d'8 d'8 | g'8 g'8 e'4 |
    c'4 d'8 d'8 | g'8 g'8 e'8 e'8 | c'4 d'8 d'8 | g'8 g'8 c'4""",
  doigts="1 2 . 5 . 3 . 1 2 . 5 . 3 1 2 . 5 . 3 . 1 2 . 5 . 1",
  cinq_doigts="""
    c'4 d'8 d'8 | g'8 g'8 e'8 e'8 | c'4 d'8 d'8 | g'8 g'8 e'4 |
    c'4 d'8 d'8 | g'8 g'8 e'8 e'8 | c'4 d'8 d'8 | g'8 g'8 c'4""",
  accords="""
    C*1 G7*1 | C*2 | C*1 G7*1 | C*2 | C*1 G7*1 | C*2 | F*1 G7*1 | G7*1 C*1""",
  paroles=dict(
    fr="""
        Dan- sons la ca- pu- ci- ne, | y'a pas de pain chez nous~!
        Y'en a chez la voi- si- ne, | mais ce n'est pas pour nous.""",
    en="""
        Let's dance the ca- pu- cine round, | we have no bread at home!
        The neigh- bour has got plen- ty, | but none of it for us.""",
    it="""
        Bal- liam la cap- puc- ci- na, | a ca- sa pan non c'è~!
        Ce n'è dal- la vi- ci- na, | pe- rò per noi non c'è.""",
    lb="""
        Mir dan- zen d'Ca- pu- ci- ne, | do- heem ass guer kee Brout~!
        D'No- pe- rin huet ge- nuch do, | mä dat ass net fir eis.""",
    de="""
        Wir tan- zen Ca- pu- ci- ne, | es gibt kein Brot im Haus~!
        Die Nach- ba- rin hat wel- ches, | doch nicht für un- ser Haus.""",
    zh="""
        我 们 来 跳 圆 圈 舞， | 家 里 没 有 面 包！
        邻 居 家 里 有 很 多， | 可 是 不 给 我 们。""",
  ),
  # les autres couplets de la ronde : le vin, le feu, puis le plaisir
  couplets=[
    dict(
      fr="""
        Dan- sons la ca- pu- ci- ne, | y'a pas de vin chez nous~!
        Y'en a chez la voi- si- ne, | mais ce n'est pas pour nous.""",
      en="""
        Let's dance the ca- pu- cine round, | we have no wine at home!
        The neigh- bour has got plen- ty, | but none of it for us.""",
      it="""
        Bal- liam la cap- puc- ci- na, | a ca- sa vin non c'è~!
        Ce n'è dal- la vi- ci- na, | pe- rò per noi non c'è.""",
      lb="""
        Mir dan- zen d'Ca- pu- ci- ne, | do- heem ass guer kee Wäin~!
        D'No- pe- rin huet ge- nuch do, | mä dat ass net fir eis.""",
      de="""
        Wir tan- zen Ca- pu- ci- ne, | kein Wein ist hier im Haus~!
        Die Nach- ba- rin hat wel- chen, | doch nicht für un- ser Haus.""",
      zh="""
        我 们 来 跳 圆 圈 舞， | 家 里 没 有 美 酒！
        邻 居 家 里 有 很 多， | 可 是 不 给 我 们。"""),
    dict(
      fr="""
        Dan- sons la ca- pu- ci- ne, | y'a pas de feu chez nous~!
        Y'en a chez la voi- si- ne, | mais ce n'est pas pour nous.""",
      en="""
        Let's dance the ca- pu- cine round, | we have no fire at home!
        The neigh- bour has got plen- ty, | but none of it for us.""",
      it="""
        Bal- liam la cap- puc- ci- na, | il fuo- co qui non c'è~!
        Ce n'è dal- la vi- ci- na, | pe- rò per noi non c'è.""",
      lb="""
        Mir dan- zen d'Ca- pu- ci- ne, | do- heem ass kee Fei- er~!
        D'No- pe- rin huet ge- nuch do, | mä dat ass net fir eis.""",
      de="""
        Wir tan- zen Ca- pu- ci- ne, | es gibt kein Feu- er hier~!
        Die Nach- ba- rin hat wel- ches, | doch nicht für un- ser Haus.""",
      zh="""
        我 们 来 跳 圆 圈 舞， | 家 里 没 有 炉 火！
        邻 居 家 里 有 很 多， | 可 是 不 给 我 们。"""),
    dict(
      fr="""
        Dan- sons la ca- pu- ci- ne, | y'a du plai- sir chez nous~!
        On pleur' chez la voi- si- ne, | on rit tou- jours chez nous.""",
      en="""
        Let's dance the ca- pu- cine round, | there's lots of fun at home!
        They're cry- ing at the neigh- bour's, | we al- ways laugh at home.""",
      it="""
        Bal- liam la cap- puc- ci- na, | c'è~al- le- gri- a da noi~!
        Pian- ge la mia vi- ci- na, | da noi si ri- de~o- gnor.""",
      lb="""
        Mir dan- zen d'Ca- pu- ci- ne, | do- heem ass et sou schéin~!
        D'No- pe- rin, déi muss kräi- schen, | mir laa- chen ëm- mer- zou.""",
      de="""
        Wir tan- zen Ca- pu- ci- ne, | bei uns ist Freu- de da~!
        Die Nach- ba- rin muss wei- nen, | wir la- chen im- mer- dar.""",
      zh="""
        我 们 来 跳 圆 圈 舞， | 家 里 充 满 欢 笑！
        邻 居 家 里 在 哭 泣， | 我 们 总 是 在 笑。"""),
  ],
  niveaux={
    5: dict(mg="<c g>4 <g, d>4 | <c g>2 | <c g>4 <g, d>4 | <c g>2 | <c g>4 <g, d>4 | <c g>2 | <f, c>4 <g, d>4 | <g, d>4 <c g>4"),
    # boum-tchac : la basse, puis l'accord
    7: dict(mg="c4 <b, f g>4 | c4 <e g>4 | c4 <b, f g>4 | c4 <e g>4 | c4 <b, f g>4 | c4 <e g>4 | f,4 <b, f g>4 | g,4 <c e g>4"),
    # la main gauche roule en doubles croches
    8: dict(tempo=76, pedale=True,
      md=r"""
        c'4\mf d'8 d'8 | g'8 g'8 e'8 e'8 | c'4 d'8 d'8 | g'8 g'8 e'4 |
        c'4 d'8 d'8 | g'8 g'8 e'8 e'8 | c'4 d'8 d'8 | g'8 g'8 c'4""",
      mg=r"""
        c16 g e g b, g f g | c16 g e g c g e g | c16 g e g b, g f g | c16 g e g c g e g |
        c16 g e g b, g f g | c16 g e g c g e g | c16 a f a b, g f g | b,16 g f g <c e g>4"""),
    # la mélodie doublée à droite, de grands sauts à gauche
    9: dict(tempo=80, pedale=True,
      md=r"""
        <g' c''>4\mf <b' d''>8 <b' d''> | <e'' g''>8 <e'' g''> <c'' e''> <c'' e''> | <g' c''>4 <b' d''>8 <b' d''> | <e'' g''>8 <e'' g''> <c'' e''>4 |
        <e' c''>4 <f' d''>8 <f' d''> | <e'' g''>8 <e'' g''> <c'' e''> <c'' e''> | <a' c''>4\< <b' d''>8 <b' d''> | <b' g''>8 <b' g''>\! <e' g' c''>4\f""",
      mg=r"""
        c8 e' b, d' | c8 g e' g | c8 e' b, d' | c8 g e' c' |
        a,8 c' b, d' | c8 g e' g | f,8 a g, f | g,8 d <c, c>4"""),
    # Concert : une ritournelle, la ronde en accords puis en octaves, une variation en doubles croches et une vraie fin
    10: dict(tempo=88, intro=8, pedale=True,
      md=r"""
        <e'' g''>8-.\mf <e'' g''>-. <d'' f''>-. <d'' f''>-. | <c'' e''>8-. <c'' e''>-. <b' d''>4 | g'16\< a' b' c'' d'' e'' f'' g'' | <b' d'' g''>4->\! r4 |
        <e' g' c''>4\f <f' b' d''>8-. <f' b' d''>-. | <c'' e'' g''>8-. <c'' e'' g''>-. <g' c'' e''>-. <g' c'' e''>-. | <e' g' c''>4 <f' b' d''>8-. <f' b' d''>-. | <c'' e'' g''>8-. <c'' e'' g''>-. <g' c'' e''>4 |
        <c'' c'''>4 <d'' d'''>8-. <d'' d'''>-. | <g'' g'''>8-. <g'' g'''>-. <e'' e'''>-. <e'' e'''>-. | <c'' e'' c'''>4 <d'' f'' d'''>8-. <d'' f'' d'''>-. | <g'' b'' g'''>8-. <g'' b'' g'''>-. <c'' e'' g'' c'''>4 |
        c''16\p b' c'' e'' d'' c'' d'' f'' | g''16 a'' g'' f'' e'' f'' e'' d'' | c''16 b' c'' e'' d'' c'' d'' f'' | g''16 a'' g'' f'' e''8-. c'''-. |
        c'''16\< b'' c''' e''' d''' c''' d''' f''' | g'''16 a''' g''' f''' e''' f''' e''' d'''\! | c'''16\f g'' e'' c'' d''' b'' g'' f'' | <b' d'' g''>8-. <b' f'' g''>-. <c'' e'' c'''>4 |
        e''16\ff g'' c''' g'' f'' a'' c''' a'' | e''16 g'' c''' e''' d''' b'' g'' f'' | e''16 c'' g' e' c' e' g' c'' | <b' d'' f'' g''>4-> <b d' f' g'>4-> | <c'' e'' g'' c'''>2->""",
      mg=r"""
        c8-. <e g>-. b,-. <f g>-. | a,8-. <e g>-. g,4 | <g, d g>2 | <g,, g,>4 r4 |
        c8 <e g> g, <d f g> | c8 <e g> g, <e g> | c8 <e g> b, <f g> | c8 <e g> g16 f e d |
        c16 g c' e' b, g d' g | c16 g c' e' c' g e g | a,16 e a c' b, g d' g | g,16 d g b <c, g, c>4 |
        \clef treble c'8-. <e' g'>-. b-. <f' g'>-. | c'8-. <e' g'>-. c'-. <e' g'>-. | c'8-. <e' g'>-. b-. <f' g'>-. | c'8-. <e' g'>-. <c' e' g'>4 |
        \clef bass c8 <g c' e'> b, <g d' f'> | c8 <g c' e'> e <g c' e'> | <e, e>4 <g,, g,>4 | g,8-. <d f g>-. <c, c>4 |
        <c, c>8 <g c' e'> <f,, f,> <a c' f'> | <g,, g,>8 <g c' e'> <g,, g,> <g b d'> | <c, c>2 | <g,, g,>4-> <g, d f>4-> | <c,, c,>2->"""),
  },
)
