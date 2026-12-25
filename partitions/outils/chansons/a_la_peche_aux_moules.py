# À la pêche aux moules
CHANSON = dict(
  titre='À la pêche aux moules',
  dessin='🐚',
  origine='fr',
  mesure='2/4',
  tempo=84,  # noires par minute
  debut=10,  # niveau 1 : « À la pêche aux moules, moules, moules »
  melodie="""
    c'8 e'8 c'8 e'8 | g'16 g'16 g'16 g'16 g'8 g'8 | a'8 a'8 a'8 c''8 | g'8 g'8 g'4 |
    f'8 f'8 f'8 g'8 | e'16 e'16 e'16 e'16 e'8 e'8 | d'8 d'8 d'8 e'8 | c'8 e'8 g'4 |
    f'8 f'8 f'8 g'8 | e'16 e'16 e'16 e'16 e'8 e'8 | d'8 d'8 d'8 e'8 | c'8 c'8 c'4""",
  # la main monte d'une note pour « je n'veux plus y aller » (la avec le 3), puis revient
  doigts="1 3 1 3 5 . . . . . 3 . . 5 2 . . 4 . . 5 3 . . . . . 2 . . 3 1 3 5 4 . . 5 3 . . . . . 2 . . 3 1 . .",
  # sous cinq doigts : le la et le do aigu sont repliés sur fa et sol
  cinq_doigts="""
    c'8 e'8 c'8 e'8 | g'16 g'16 g'16 g'16 g'8 g'8 | f'8 f'8 f'8 g'8 | g'8 g'8 g'4 |
    f'8 f'8 f'8 g'8 | e'16 e'16 e'16 e'16 e'8 e'8 | d'8 d'8 d'8 e'8 | c'8 e'8 g'4 |
    f'8 f'8 f'8 g'8 | e'16 e'16 e'16 e'16 e'8 e'8 | d'8 d'8 d'8 e'8 | c'8 c'8 c'4""",
  accords="""
    C*2 | C*2 | F*2 | C*2 | G7*2 | C*2 | G7*2 | C*2 |
    G7*2 | C*2 | G7*2 | C*2""",
  paroles=dict(
    fr="""
        À la pê- che~aux | mou- les, mou- les, mou- les, | je~n'veux plus y al- | ler, ma- man~!
        Les gens de la | vil- le, vil- le, vil- le | m'ont pris mon pa- | nier, ma- man~!
        Les gens de la | vil- le, vil- le, vil- le | m'ont pris mon pa- | nier, ma- man~!""",
    en="""
        Out to fish for | mus- sels, mus- sels, mus- sels, | I won't go a- | gain, Ma- ma!
        Peo- ple from the | cit- y, cit- y, cit- y | took my bas- ket | there, Ma- ma!
        Peo- ple from the | cit- y, cit- y, cit- y | took my bas- ket | there, Ma- ma!""",
    it="""
        A pe- scar le | coz- ze, coz- ze, coz- ze | non ci vo- glio~an- | dar, mam- mà!
        La gen- te del | bor- go, bor- go, bor- go | m'ha pre- so~il pa- | nier, mam- mà!
        La gen- te del | bor- go, bor- go, bor- go | m'ha pre- so~il pa- | nier, mam- mà!""",
    lb="""
        Mul- le fë- schen, | Mul- len, Mul- len, Mul- len, | wëll ech ni méi | goen, Ma- ma!
        Well déi Stad- leit, | Stad- leit, Stad- leit, Stad- leit | hu mäi Kuerf ge- | holl, Ma- ma!
        Well déi Stad- leit, | Stad- leit, Stad- leit, Stad- leit | hu mäi Kuerf ge- | holl, Ma- ma!""",
    de="""
        Mu- scheln fi- schen, | Mu- scheln, Mu- scheln, Mu- scheln, | will ich nim- mer- | mehr, Ma- ma!
        Denn die Städ- ter, | Städ- ter, Städ- ter, Städ- ter | nah- men mir den | Korb, Ma- ma!
        Denn die Städ- ter, | Städ- ter, Städ- ter, Städ- ter | nah- men mir den | Korb, Ma- ma!""",
    zh="""
        去 捞 贻 贝， | 贻 贝， 贻 贝， 贻 贝， | 我 不 再 去 | 了， 妈 妈！
        城 里 来 的 | 人 们， 人 们， 人 们， | 抢 我 的 篮 | 子， 妈 妈！
        城 里 来 的 | 人 们， 人 们， 人 们， | 抢 我 的 篮 | 子， 妈 妈！""",
  ),
  niveaux={
    # Quintes : toujours les mêmes trois positions, sans saut d'octave
    5: dict(mg=r"""
        <c g>2 | <c g>2 | <f, c>2 | <c g>2 | <g, d>2 | <c g>2 | <g, d>2 | <c g>2 |
        <g, d>2 | <c g>2 | <g, d>2 | <c g>2"""),
    # La main gauche roule : basse d'Alberti en croches
    8: dict(pedale=False,
      md=r"""
        c'8\mf e' c' e' | g'16 g' g' g' g'8 g' | a'8 a' a' c'' | g'8 g' g'4 |
        f'8 f' f' g' | e'16 e' e' e' e'8 e' | d'8 d' d' e' | c'8 e' g'4 |
        f'8 f' f' g' | e'16 e' e' e' e'8 e' | d'8 d' d' e' | c'8 c' c'4""",
      mg=r"""
        c8 g e g | c8 g e g | c8 a f a | c8 g e g |
        b,8 g f g | c8 g e g | b,8 g f g | c8 g e g |
        b,8 g f g | c8 g e g | b,8 g f g | c8 g <c e g>4"""),
    # Grands arpèges en doubles croches ; la mélodie une octave plus haut, en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        <e' c''>8\mf <g' e''> <e' c''> <g' e''> | <e'' g''>16 g'' g'' g'' <e'' g''>8 <e'' g''> | <f'' a''>8 <f'' a''> <f'' a''> <a'' c'''> | <e'' g''>8 <e'' g''> <c'' e'' g''>4 |
        <d'' f''>8 <d'' f''> <d'' f''> <b' g''> | <c'' e''>16 e'' e'' e'' <c'' e''>8 <c'' e''> | <b' d''>8 <b' d''> <b' d''> <c'' e''> | <e' c''>8 <g' e''> <c'' e'' g''>4 |
        <d'' f''>8 <d'' f''> <d'' f''> <b' g''> | <c'' e''>16 e'' e'' e'' <c'' e''>8 <c'' e''> | <b' d''>8 <b' d''> <b' d''> <c'' e''> | <e' c''>8 <e' c''> <e' g' c''>4""",
      mg=r"""
        c,16 g, e g c' g e g, | c,16 g, e g c' g e g, | f,,16 c, a, c f c a, c, | c,16 g, e g c' g e g, |
        g,,16 d, b, d f d b, d, | c,16 g, e g c' g e g, | g,,16 d, b, d f d b, d, | c,16 g, e g c' g e g, |
        g,,16 d, b, d f d b, d, | c,16 g, e g c' g e g, | g,,16 d, b, d f d b, d, | c,16 g, c e <c g>4"""),
    # Concert : une petite fanfare, le thème en tierces sur une « pompe » de la main gauche,
    # puis une variation (le chant passe à gauche, puis revient en octaves) et une fin qui claque
    10: dict(tempo=92, intro=8, pedale=False,
      md=r"""
        g''16\f g'' g'' g'' g''8-. g''-. | e''16 e'' e'' e'' e''8-. e''-. | b'16\< c'' d'' e'' f'' g'' a'' b''\! | <d'' f'' g''>8-> r8 r4 |
        <e' c''>8\mf <g' e''> <e' c''> <g' e''> | g''16 g'' g'' g'' <e'' g''>8-. <e'' g''>-. | <f'' a''>8 <f'' a''> <f'' a''> <a'' c'''> | <e'' g''>8 <e'' g''> <c'' e'' g''>4 |
        <d'' f''>8 <d'' f''> <d'' f''> <b' g''> | <c'' e''>16 e'' e'' e'' <c'' e''>8-. <c'' e''>-. | <b' d''>8 <b' d''> <b' d''> e'' | <e' c''>8 <g' e''> <c'' e'' g''>4 |
        <d'' f''>8 <d'' f''> <d'' f''> <b' g''> | <c'' e''>16 e'' e'' e'' <c'' e''>8-. <c'' e''>-. | <b' d''>8 <b' d''> <b' d''> e'' | <e' c''>8 <e' c''> <e' g' c''>4 |
        r8\p <e'' g'' c'''>-. r8 <e'' g'' c'''>-. | r8 <e'' g'' c'''>-. r8 <e'' g'' c'''>-. | r8 <f'' a'' c'''>-. r8 <f'' a'' c'''>-. | r8 <e'' g'' c'''>-. c'''16\< b'' a'' g''\! |
        <f' f''>8\f <f' f''> <f' f''> <g' g''> | <e' e''>16 <e' e''> <e' e''> <e' e''> <e' g' c'' e''>8 <e' g' c'' e''> | <d' d''>8 <d' d''> <d' d''> <e' e''> | <c' c''>8 <e' e''> <g' c'' e'' g''>4 |
        <f' f''>8 <f' f''> <f' f''> <g' g''> | <e' e''>16 <e' e''> <e' e''> <e' e''> <e' g' c'' e''>8 <e' g' c'' e''> | <d' d''>8 <d' d''> <d' d''> <e' e''> | <c' c''>8 <c' c''> <c' e' g' c''>4 |
        g''16\p g'' g'' g'' g''8-. g''-. | e''16\pp e'' e'' e'' e''8-. e''-. | c''16\< d'' e'' f'' g'' a'' b'' c'''\! | <e'' g'' c'''>8->\ff r8 <c' e' g' c''>4->""",
      mg=r"""
        c8 <e g> g, <e g> | c8 <e g> g, <e g> | g,8 <d f g> g, <d f g> | <g,, g,>8 r8 r4 |
        c8 <e g> g, <e g> | c8 <e g> g, <e g> | f,8 <f a> c <f a> | c8 <e g> e, fis, |
        g,8 <f g b> d <f g b> | c8 <e g> g, <e g> | g,8 <f g b> d <f g> | c8 <e g> e16 d c a, |
        g,8 <f g b> d <f g b> | c8 <e g> g, <e g> | g,8 <f g b> g,, <f g> | c8 g, c,4 |
        c8 e c e | g16 g g g g8 g | a8 a a c' | g8 g g4 |
        g,,8 <f g b> d, <f g b> | c,8 <e g c'> g, <e g c'> | g,,8 <f g b> d, <f g b> | c,8 <e g c'> e16 d c a, |
        g,8 <f g b> d <f g b> | c8 <e g c'> g, <e g c'> | g,8 <f g b> g,, <f g b> | c,8 <e g> <c, c>4 |
        c8 <e g> g, <e g> | c8 <e g> g, <e g> | g,4 <g, f> | <c g>8 r8 <c,, c,>4"""),
  },
)
