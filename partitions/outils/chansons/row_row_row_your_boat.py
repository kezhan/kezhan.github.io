# Row, row, row your boat
# Canon américain (paroles 1852, air d'Eliphalet Oram Lyte, 1881). La chanson n'a qu'un couplet : les autres que l'on entend
# aujourd'hui sont des ajouts récents. Le niveau 10 la rejoue en canon, comme on la chante à plusieurs.
CHANSON = dict(
  titre='Row, row, row your boat',
  dessin='🚣',
  origine='en',
  mesure='6/8',
  tempo=110,  # noires par minute
  debut=10,  # niveau 1 : « Row, row, row your boat, gently down the stream »
  melodie="""
    c'4. c'4. | c'4 d'8 e'4. | e'4 d'8 e'4 f'8 | g'2. |
    c''8 c''8 c''8 g'8 g'8 g'8 | e'8 e'8 e'8 c'8 c'8 c'8 | g'4 f'8 e'4 d'8 | c'2.""",
  doigts="1 1 1 2 3 3 2 3 4 5 5 5 5 3 3 3 2 2 2 1 1 1 5 4 3 2 1",
  cinq_doigts="""
    c'4. c'4. | c'4 d'8 e'4. | e'4 d'8 e'4 f'8 | g'2. |
    g'8 g'8 g'8 g'8 g'8 g'8 | e'8 e'8 e'8 c'8 c'8 c'8 | g'4 f'8 e'4 d'8 | c'2.""",
  accords="""
    C*3 | C*3 | C*3 | C*3 | C*3 | Am*1.5 F*1.5 | C*1.5 G7*1.5 | C*3""",
  paroles=dict(
    fr="""
        Ra- me, mon ba- teau, | dou- ce- ment sur l'eau~;
        gai- e- ment, gai- e- ment, gai- e- ment, gai- e- ment, | la vie est un rêve~!""",
    en="""
        Row, row, row your boat, | gent- ly down the stream;
        mer- ri- ly, mer- ri- ly, mer- ri- ly, mer- ri- ly, | life is but a dream.""",
    it="""
        Vo- ga, bar- ca mia, | giù per il ru- scel~;
        lie- ta la vi- ta va, lie- ta la vi- ta va, | è un so- gno d'or.""",
    lb="""
        Fuer, fuer, fuer däi Boot | rou- eg d'Baach e- rof~;
        lësch- teg a mon- ter a lësch- teg a mon- ter, jo, | d'Lie- wen ass en Dram.""",
    de="""
        Fahr, fahr, fahr dein Boot | sanft den Strom hi- nab~;
        hei- ter und mun- ter und hei- ter und mun- ter, das | Le- ben ist ein Traum.""",
    zh="""
        划， 划， 划 小 船， | 顺 水 轻 轻 漂；
        快 乐 地， 快 乐 地， 快 乐 地， 快 乐 地， | 人 生 像 场 梦。""",
  ),
  niveaux={
    # La main gauche roule comme l'eau ; un dernier « life is but a dream » tout doux
    8: dict(intro=3, pedale=True,
      md=r"""
        e'4.\p g'4. |
        c'4.\mf c'4. | c'4 d'8 e'4. | e'4 d'8 e'4 f'8 | g'2. |
        c''8\f c'' c'' g' g' g' | e'8 e' e' c' c' c' | g'4\mf f'8 e'4 d'8 | c'2. |
        g'4\p f'8 e'4 d'8 | <c' e'>2.""",
      mg=r"""
        c8 e g c e g |
        c8 e g c e g | c8 e g c e g | c8 e g c e g | c8 e g c' g e |
        c8 e g c e g | a,8 c e a, c f | g,8 c e g, b, f | c8 e g c' g e |
        g,8 c e g, b, f | <c g>2."""),
    # Grands arpèges : le chant une octave plus haut, doublé en tierces et en sixtes
    9: dict(intro=3, pedale=True,
      md=r"""
        g''8\p e'' c'' g'' e'' c'' |
        <e' c''>4.\mf <e' c''>4. | <e' c''>4 d''8 <g' e''>4. | <g' e''>4 d''8 <g' e''>4 f''8 | <c'' e'' g''>2. |
        <e'' c'''>8\f c''' c''' <c'' g''> g'' g'' | <c'' e''>8 e'' e'' <a' c''> c'' c'' | <c'' g''>4\mf f''8 <g' e''>4 d''8 | <e' g' c''>2. |
        <c'' g''>4\p f''8 <g' e''>4 d''8 | <e' g' c''>2.""",
      mg=r"""
        c,8 g, c e c g, |
        c,8 g, c e c g, | c,8 g, c e c g, | c,8 g, c e c g, | c,8 g, c e g c' |
        c,8 g, c e c g, | a,,8 e, c f,, c, a, | g,,8 e, c g,, d, b, | c,8 g, c e c g, |
        g,,8 e, c g,, d, b, | <c, g, c>2."""),
    # Concert : des vagues en introduction, le chant en accords sur des arpèges qui coulent,
    # puis la chanson en canon, une main après l'autre, comme on la chante à plusieurs, et une vraie fin
    10: dict(tempo=116, intro=6, pedale=True,
      md=r"""
        g'16\p c'' e'' g'' e'' c'' g'16 c'' e'' g'' e'' c'' | g'16\< b' d'' f'' d'' b' g'16 b' d'' g'' f'' d''\! |
        <e' g' c''>4.\f <e' g' c''>4. | <e' g' c''>4 <f' d''>8 <g' c'' e''>4. | <g' c'' e''>4 <f' d''>8 <g' c'' e''>4 <a' f''>8 | <c'' e'' g''>4. c''16\< e'' g'' c''' g'' e''\! |
        <e'' g'' c'''>8\ff c''' c''' <c'' e'' g''>8 g'' g'' | <a' c'' e''>8 e'' e'' <f' a' c''>8 c'' c'' | <g' c'' g''>4\f f''8 <g' b' e''>4 d''8 | <e' g' c''>2. |
        c''4.\p c''4. | c''4 d''8 e''4. | e''4 d''8 e''4 f''8 | g''2. |
        c'''8\mf\< c''' c''' g'' g'' g'' | e''8 e'' e'' c'' c'' c'' | g''4 f''8 e''4 d''8\! | c''2.\f |
        e''16 g'' c''' g'' e'' c'' d''16 f'' b'' f'' d'' b' | c''16\< e'' g'' c''' g'' e'' c''16 e'' g'' c''' e''' g'''\! | <e'' g'' c'''>4.\ff-> <c' e' g' c''>4.->""",
      mg=r"""
        <c g>2. | <g, f>2. |
        c,16 g, c e g e c,16 g, c e g e | e,16 c e g c' g e,16 c e g c' g | g,16 c e g c' g g,16 c e g c' g | c,16 g, c e g c' e' c' g e c g, |
        <c, c>8 <g c' e'> <g c' e'> <e, e>8 <g c' e'> <g c' e'> | <a,, a,>8 <e a c'> <e a c'> <f,, f,>8 <f a c'> <f a c'> | g,,16 g, c e g e g,,16 g, b, d f d | c,16 g, c e g e c8 g, c, |
        <c g>2. | <c g>2. | \clef treble c'4.\p c'4. | c'4 d'8 e'4. |
        e'4 d'8 e'4 f'8 | g'2. | c''8\mf c'' c'' g' g' g' | e'8 e' e' c' c' c' |
        g'4\f f'8 e'4 d'8 | c'2. | \clef bass <c, c>4.-> <c, g, c>4.->"""),
  },
)
