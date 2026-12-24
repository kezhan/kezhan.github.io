# Pop! Goes the weasel
CHANSON = dict(
  titre='Pop! Goes the weasel',
  dessin='🎈',
  origine='en',
  mesure='6/8',
  tempo=110,  # noires par minute
  debut=14,  # niveau 1 : les deux premières phrases
  melodie="""
    c'4 c'8 d'4 d'8 | e'8 g'8 e'8 c'4. | c'4 c'8 d'4 d'8 | e'4. c'4 r8 |
    c'4 c'8 d'4 d'8 | e'8 g'8 e'8 c'4. | a'4. d'4 f'8 | e'4. c'4.""",
  doigts="1 1 2 2 3 5 3 1 1 1 2 2 3 1 1 1 2 2 3 5 3 1 5 2 4 3 1",
  cinq_doigts="""
    c'4 c'8 d'4 d'8 | e'8 g'8 e'8 c'4. | c'4 c'8 d'4 d'8 | e'4. c'4 r8 |
    c'4 c'8 d'4 d'8 | e'8 g'8 e'8 c'4. | g'4. d'4 f'8 | e'4. c'4.""",
  accords="""
    C*1.5 G7*1.5 | C*3 | C*1.5 G7*1.5 | C*3 | C*1.5 G7*1.5 | C*3 | F*1.5 G7*1.5 | C*3""",
  paroles=dict(
    fr="""
        Deux sous de riz pour le dî- ner, | un peu de mé- las- se~:
        c'est ain- si que l'ar- gent s'en va, | Pop~! fait la be- lette.""",
    en="""
        Half a pound of tup- pen- ny rice, | half a pound of trea- cle.
        That's the way the mo- ney _ goes, | Pop! goes the wea- sel.""",
    it="""
        Mez- za lib- bra di ri- so~in più, | mez- za di me- las- sa.
        E co- sì il de- na- ro va, | Pop! Don- no- la, via!""",
    lb="""
        Hal- left Pond vum bël- le- ge Räis, | hal- left Pond vum Si- rop.
        Jo, sou geet eist Geld ëm- mer fort, | Pop! mécht dat Wi- sel.""",
    de="""
        Hal- bes Pfund vom Zwei- pfen- nig- reis, | hal- bes Pfund vom Si- rup.
        Ja, so geht das Geld im- mer fort, | Pop! macht das Wie- sel.""",
    zh="""
        半 磅 便 宜 的 大 米 饭， | 半 磅 甜 甜 糖 浆。
        钱 就 这 样 花 得 光 光， | 砰！ 黄 鼠 狼 跑。""",
  ),
  niveaux={
    # Deux mains : une seule note par mesure, sauf pour le « pop »
    4: dict(mg="c2. | c2. | c2. | c2. | c2. | c2. | f4. g4. | c2."),
    # Deux notes à gauche : la quinte do-sol ne bouge presque pas
    5: dict(mg="<c g>2. | <c g>2. | <c g>2. | <c g>2. | <c g>2. | <c g>2. | <f c'>4. <g b>4. | <c g>2."),
    # La main gauche roule, la main ne bouge presque pas
    8: dict(pedale=True,
      md=r"""
        c'4\mf( c'8 d'4 d'8 | e'8 g'8 e'8 c'4.) | c'4( c'8 d'4 d'8 | e'4. c'4) r8 |
        c'4\<( c'8 d'4 d'8 | e'8 g'8 e'8 c'4.)\! | a'4.->\f d'4( f'8 | e'4. c'4.)""",
      mg=r"""
        c8 e g b,8 f g | c8 e g c e g | c8 e g b,8 f g | c8 e g c e g |
        c8 e g b,8 f g | c8 e g c e g | c8 f a b,8 f g | c8 e g c4."""),
    # Grands arpèges : le chant une octave plus haut, en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        <e' c''>4\mf <e' c''>8 <f' d''>4 <f' d''>8 | <c'' e''>8 <e'' g''> <c'' e''> <e' g' c''>4. |
        <e' c''>4 <e' c''>8 <f' d''>4 <f' d''>8 | <g' c'' e''>4. <e' g' c''>4 r8 |
        <e' c''>4\< <e' c''>8 <f' d''>4 <f' d''>8 | <c'' e''>8 <e'' g''> <c'' e''> <e' g' c''>4.\! |
        <c'' f'' a''>4.->\f <f' b' d''>4 <b' d'' f''>8 | <g' c'' e''>4. <e' g' c''>4.""",
      mg=r"""
        c,8 g, e g,8 f b | c,8 g, e g e g, | c,8 g, e g,8 f b | c,8 g, e g e g, |
        c,8 g, e g,8 f b | c,8 g, e g e c | f,8 c a g,8 f b | c,8 g, e c'4."""),
    # Concert : une gigue. Deux mesures pour remonter le ressort, le thème en accords sur une basse qui saute,
    # puis le thème passe à la main gauche en octaves sous des doubles croches, revient tout en haut,
    # et la boîte à surprise s'ouvre une dernière fois
    10: dict(tempo=116, intro=6, pedale=True,
      md=r"""
        e''8-.\mf g''-. e''-. c''4-. r8 | a''4.-> g''8\> f'' d''\! |
        <e' c''>4\mf <e' c''>8 <f' d''>4 <f' d''>8 | <c'' e''>8 <e'' g''> <c'' e''> <e' g' c''>4. |
        <e' c''>4 <e' c''>8 <f' d''>4 <f' d''>8 | <g' c'' e''>4. <e' g' c''>4 r8 |
        <e' c''>4\< <e' c''>8 <f' d''>4 <f' d''>8 | <c'' e''>8 <e'' g''> <c'' e''> <e' g' c''>4.\! |
        <a' c'' f'' a''>4.->\f <f' b' d''>4 <b' d'' f''>8 | <g' c'' e''>4. <e' g' c''>4 r8 |
        e''16\p g'' c''' g'' e'' g'' f'' g'' b'' g'' f'' g'' | e''16 g'' c''' g'' e'' g'' e'' g'' c''' g'' e'' c'' |
        e''16 g'' c''' g'' e'' g'' f'' g'' b'' g'' f'' g'' | e''16 g'' c''' g'' e'' g'' c''8-. g''16\< a'' b'' d''' |
        \ottava #1 <c'' c'''>4\f <c'' c'''>8 <d'' d'''>4 <d'' d'''>8 | <e'' e'''>8 <g'' g'''> <e'' e'''> <c'' e'' g'' c'''>4. |
        <a'' c''' f''' a'''>4.->\ff <d'' f'' d'''>4 <f'' b'' f'''>8 | <e'' g'' c''' e'''>4. <c'' e'' g'' c'''>4 r8 \ottava #0 |
        c'''8-.\p g''-. e''-. c''-. g'-. e'-. | c'8-. r r r4. |
        <a' c'' f'' a''>4.->\f <f' b' d''>4 <b' d'' f''>8 | <c'' e'' g'' c'''>4.-> <e' g' c''>4.""",
      mg=r"""
        <c g>4 r8 <e g>4 r8 | <f a c'>4. <g, d f>4. |
        c,4 <e g c'>8 g,4 <f g b>8 | c,4 <e g c'>8 g,4 <e g c'>8 | c,4 <e g c'>8 g,4 <f g b>8 | c,4 <e g c'>8 c8 g, e, |
        c,4 <e g c'>8 g,4 <f g b>8 | c,4 <e g c'>8 e,4 <e g c'>8 | f,4 <f a c'>8 g,4 <f g b>8 | c,8 g, c e4 r8 |
        <c c'>4->\mf <c c'>8 <d d'>4 <d d'>8 | <e e'>8 <g g'> <e e'> <c c'>4. | <c c'>4 <c c'>8 <d d'>4 <d d'>8 | <e e'>4. <c c'>4 r8 |
        c16 g c' e' c' g g,16 f b d' b f | c16 g c' e' c' g c g c' e' c' g | <f,, f,>4. <g,, g,>4. | c,16 g, c e g c' <c, g, c>4 r8 |
        <c g>4. r4. | r4. g,,8-. r r | <f, c f>4. <g, d g>4. | <c, c>4. <c,, c,>4."""),
  },
)
