# Aux marches du palais
CHANSON = dict(
  titre='Aux marches du palais',
  dessin='🏛️',
  origine='fr',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=96,  # noires par minute
  debut=12,  # niveau 1 : les deux premières phrases
  melodie="""
    e'8 | e'4 e'8 f'4 e'8 | e'4. r4 d'8 | d'4 d'8 e'4 d'8 |
    d'4. r4 g8 | c'4 c'8 c'4 d'8 | c'8 b8 a8 b4 g8 | d'4 d'8 d'4 e'8 |
    d'4. c'4 r8""",
  doigts="3 3 3 4 3 3 2 2 2 3 2 2 1 4 4 4 5 4 3 2 3 1 2 2 2 3 2 1",
  # sous cinq doigts (do-sol) : le sol grave monte d'une octave, « do si la si » devient « mi ré do ré », à la tierce
  cinq_doigts="""
    e'8 | e'4 e'8 f'4 e'8 | e'4. r4 d'8 | d'4 d'8 e'4 d'8 |
    d'4. r4 g'8 | c'4 c'8 c'4 d'8 | e'8 d'8 c'8 d'4 g'8 | d'4 d'8 d'4 e'8 |
    d'4. c'4 r8""",
  accords="""
    N*0.5 | C*3 | C*3 | G7*3 | G7*3 | C*3 | Am*1.5 G*1.5 | G7*3 |
    G7*1.5 C*1.5""",
  paroles=dict(
    fr="""
        Aux mar- ches du pa- lais, | aux mar- ches du pa- lais,
        y'a une tant bel- le fil- le, | lon la, | y'a une tant bel- le fil- le.""",
    en="""
        Be- side the pal- ace stairs, | be- side the pal- ace stairs,
        there sits a love- ly maid- en, | lon la, | there sits a love- ly maid- en.""",
    it="""
        Ai piè del gran sca- lon, | ai piè del gran sca- lon,
        c'è u- na bel- la fi- glia, | lon la, | c'è u- na bel- la fi- glia.""",
    lb="""
        Op Tra- pe vi- rum Schlass, | op Tra- pe vi- rum Schlass,
        do sëtzt e bild- schéint Meed- chen, | lon la, | do sëtzt e bild- schéint Meed- chen.""",
    de="""
        Auf Stu- fen vor dem Schloss, | auf Stu- fen vor dem Schloss,
        da sitzt ein schö- nes Mäd- chen, | lon la, | da sitzt ein schö- nes Mäd- chen.""",
    zh="""
        在 那 王 宫 台 阶， | 在 那 王 宫 台 阶，
        有 位 美 丽 的 姑 娘， | 啦 啦， | 有 位 美 丽 的 姑 娘。""",
  ),
  niveaux={
    # la main gauche roule, toujours sous le chant
    8: dict(pedale=True,
      md=r"""
        e'8\mp | e'4 e'8 f'4 e'8 | e'4. r4 d'8 | d'4 d'8 e'4 d'8 |
        d'4. r4 g8 | c'4\mf c'8 c'4 d'8 | c'8 b8 a8 b4 g8 | d'4 d'8 d'4 e'8 |
        d'4.\> c'4\! r8""",
      mg=r"""
        r8 | c8 e g c e g | c8 e g c e g | b,8 d g b, d g |
        g,8 b, d f4. | c8 e g c e g | a,8 c e g, b, d | g,8 d f b, d f |
        g,8 d f <c g>4."""),
    # grands arpèges, le chant une octave plus haut, doublé à la sixte
    9: dict(pedale=True,
      md=r"""
        e''8\mp | <g' e''>4 e''8 <a' f''>4 e''8 | <g' e''>4. r4 d''8 | <f' d''>4 d''8 <g' e''>4 d''8 |
        <f' d''>4. r4 g'8 | <e' c''>4\mf c''8 <e' c''>4 d''8 | <e' c''>8 b'8 a'8 <d' b'>4 g'8 | <f' d''>4 d''8 <f' d''>4 <g' e''>8 |
        <f' b' d''>4.\> <e' g' c''>4\! r8""",
      mg=r"""
        r8 | c8 g c' e' c' g | c8 g c' e' c' g | g,8 f b d' b f |
        g,8 f b d' b g | c,8 g, e c' e g, | a,8 e c' g, d b | g,8 f b d' b f |
        g,8 d f <c g c'>4."""),
    # Concert : une introduction en tierces qui descend, le chant sur une main gauche qui ruisselle,
    # puis une variation : le chant au ténor sous une boîte à musique, et la fin en grandes octaves
    10: dict(intro=12, pedale=True,
      md=r"""
        r8 |
        <e'' g''>4\p( <e'' g''>8 <f'' a''>4 <e'' g''>8) | <d'' f''>4( <d'' f''>8 <e'' g''>4 <d'' f''>8) |
        <c'' e''>4( <c'' e''>8 <d'' f''>4 <c'' e''>8) | <b' d''>4.~\> <b' d''>4\! e''8\mp |
        <g' e''>4 e''8 <a' f''>4 e''8 | <g' c'' e''>4. g''16( e'' c'' g') d''8 |
        <f' d''>4 d''8 <g' e''>4 d''8 | <f' b' d''>4. r4 g'8 |
        <e' c''>4\mf c''8 <e' c''>4 <f' d''>8 | <e' c''>8 b'8 a'8 <d' b'>4 g'8 |
        <f' d''>4 d''8 <f' d''>4 <g' e''>8 | <f' b' d''>4.\> <e' g' c''>4\! r8 |
        \ottava #1 g''16\pp c''' e''' c''' g'' c''' a'' c''' f''' c''' g'' c''' |
        g''16 c''' e''' g''' e''' c''' g'' e'' c'' e'' g'' c''' |
        f''16 b'' d''' b'' f'' b'' g'' c''' e''' c''' f'' b'' |
        f''16 b'' d''' b'' f'' d'' \ottava #0 b'\< d'' f'' a'' <g' g''>8\! |
        <c'' e'' g'' c'''>4\f <c'' c'''>8 <c'' e'' g'' c'''>4 <d'' d'''>8 |
        <c'' e'' c'''>8 <b' b''> <a' a''> <b' d'' g'' b''>4 <g' g''>8 |
        <d'' f'' b'' d'''>4 <d'' d'''>8 <d'' f'' b'' d'''>4 <e'' e'''>8 |
        <d'' f'' b'' d'''>4.\> <c'' e'' g'' c'''>4\! r8 |
        <e'' g''>4\p( <e'' g''>8 <f'' a''>4 <e'' g''>8) | <e' g'>4\pp( <e' g'>8 <f' a'>4 <e' g'>8) |
        c''16( e'' g'' c''' e''' g''') \ottava #1 <c''' e''' g''' c''''>4.\fermata""",
      mg=r"""
        r8 |
        c8( g c' e' c' g) | b,8( g d' f' d' g) | a,8( e c' e' c' e) | g,8( d f b4.) |
        c16 g e' g c' g c g e' g c' g | c16 g e' g c' g c g e' g c' g |
        g,16 d f b f d g, d f b f d | g,16 d f b f d b,16 d f g b8 |
        c16 g c' g e g c g c' g e g | a,16 e a c' a e g, d g b g d |
        g,16 d f b f d g, d f b f d | g,16 d f b f d c16 g c' g e'8\mf |
        <g c' e'>4 e'8 <a c' f'>4 e'8 | <g c' e'>4. r4 d'8 |
        <g b d'>4 d'8 <g c' e'>4 d'8 | <g b d'>4. r4 <g, g>8 |
        <c, c>8 g16 c' e' c' <c, c>8 g16 c' e' c' | <a,, a,>8 e16 a c' a <g,, g,>8 d16 g b g |
        <g,, g,>8 f16 b d' b <g,, g,>8 f16 b d' b | <g,, g,>8 f16 b d' b <c, c>8 g16 c' e' c' |
        c8( g c' e' c' g) | c,8( g, e g e g,) |
        <c, g, c>2.\fermata"""),
  },
)
