# Itsy Bitsy Spider
MELODIE = """
    g8 | c'4 c'8 c'4 d'8 | e'4. e'4 e'8 | d'4 c'8 d'4 e'8 | c'2. |
    e'4. e'4 f'8 | g'4. g'4. | f'4 e'8 f'4 g'8 | e'2. |
    c'4. c'4 d'8 | e'4. e'4. | d'4 c'8 d'4 e'8 | c'4. g4 g8 |
    c'4 c'8 c'4 d'8 | e'4. e'4 e'8 | d'4 c'8 d'4 e'8 | c'4. r4."""
DOIGTS = """1 1 1 1 2 3 3 3 2 1 2 3 1
    3 3 4 5 5 4 3 4 5 3
    1 1 2 3 3 2 1 2 3 1 1 1
    1 1 1 2 3 3 3 2 1 2 3 1"""

CHANSON = dict(
  titre='Itsy Bitsy Spider',
  dessin='🕷️',
  origine='en',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=110,  # noires par minute
  debut=13,  # niveau 1 : « The itsy bitsy spider climbed up the water spout »
  melodie=MELODIE,
  doigts=DOIGTS,
  cinq_doigts="""
    g'8 | c'4 c'8 c'4 d'8 | e'4. e'4 e'8 | d'4 c'8 d'4 e'8 | c'2. |
    e'4. e'4 f'8 | g'4. g'4. | f'4 e'8 f'4 g'8 | e'2. |
    c'4. c'4 d'8 | e'4. e'4. | d'4 c'8 d'4 e'8 | c'4. g'4 g'8 |
    c'4 c'8 c'4 d'8 | e'4. e'4 e'8 | d'4 c'8 d'4 e'8 | c'4. r4.""",
  accords="""
    N*0.5 | C*3 | C*3 | G7*3 | C*3 | C*3 | C*3 | G7*3 | C*3 |
    C*3 | C*3 | G7*3 | C*3 | C*3 | C*3 | G7*3 | C*3""",
  paroles=dict(
    en="""
        The | it- sy bit- sy | spi- der climbed | up the wa- ter | spout.
        Down came the | rain and | washed the spi- der | out.
        Out came the | sun and | dried up all the | rain, and the |
        it- sy bit- sy | spi- der climbed | up the spout a- | gain.""",
    fr="""
        La | pe- tite a- rai- | gnée grim- pait | dans le grand tuy- | au.
        Puis la pluie | tom- ba, | l'a- rai- gnée glis- | sa.
        Le so- leil | re- vint, | la pluie s'en al- | la, et la |
        pe- tite a- rai- | gnée re- prit | le che- min d'en | haut.""",
    it="""
        Il | ra- gno pic- co- | li- no sa- | li- va~il tu- bo~in | su.
        Scen- de la | piog- gia | e lo por- ta | giù.
        Poi vie- ne~il | so- le, | piog- gia non c'è | più, e il |
        ra- gno pic- co- | li- no ri- | sa- le~an- co- ra | su.""",
    lb="""
        Eng | klit- ze- klit- ze- | kleng Spann klëmmt | d'Rou- er héich e- | rop.
        Da kënnt de | Reen a | schwemmt se mat e- | rof.
        Da kënnt d'Sonn | e- raus, | dréch- ent all de | Reen, an déi |
        klit- ze- klit- ze- | kleng Spann klëmmt | d'Rou- er nees e- | rop.""",
    de="""
        Die | klit- ze- klei- ne | Spin- ne kroch | hoch am Re- gen- | rohr.
        Dann kam der | Re- gen, | spül- te sie hin- | ab.
        Dann kam die | Son- ne, | trock- net al- les | ab, und die |
        klit- ze- klei- ne | Spin- ne kroch | wie- der hoch am | Rohr.""",
    zh="""
        一 | 只 小 小 蜘 | 蛛， 爬 上 | 长 长 的 水 | 管。
        大 雨 哗 | 啦 啦， | 把 蜘 蛛 冲 | 走。
        太 阳 出 | 来 了， | 把 雨 水 晒 | 干， 那 只 |
        小 小 的 蜘 | 蛛， 它 又 | 爬 上 了 水 | 管。""",
  ),
  niveaux={
    # la main gauche roule en croches, sans jamais croiser le chant
    8: dict(pedale=True, doigts=DOIGTS, md=MELODIE,
      mg=r"""
        r8 | c8 e g c e g | c8 e g c e g | b,8 d g b, f g | c8 e g e4. |
        c8 e g c e g | e8 g c' e g c' | d8 g b d f b | c8 e g c4. |
        c8 e g c e g | c8 e g c e g | b,8 d g b, f g | c8 e g b,4. |
        c8 e g c e g | c8 e g c e g | b,8 d g b, f g | <c e g>4. r4."""),
    # le chant une octave plus haut, doublé à la tierce ou à la sixte ; de grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        g'8\mf | <e' c''>4 c''8 <e' c''>4 d''8 | <g' e''>4. <g' e''>4 e''8 | <f' d''>4 c''8 <f' d''>4 e''8 | <e' c''>2. |
        <g' e''>4.\f <g' e''>4 f''8 | <e'' g''>4. <e'' g''>4. | <d'' f''>4 e''8 <d'' f''>4 g''8 | <c'' e''>2. |
        <e' c''>4.\mp <e' c''>4 d''8 | <g' e''>4. <g' e''>4. | <f' d''>4 c''8 <f' d''>4 e''8 | <e' c''>4. g'4\< g'8 |
        <e' c''>4\f c''8 <e' c''>4 d''8 | <g' e''>4. <g' e''>4 e''8 | <f' d''>4 c''8 <f' d''>4 e''8 | <e' g' c''>2.""",
      mg=r"""
        r8 | c,8 g, c e c g, | c,8 g, c e c g, | g,8 d g b g d | c,8 g, c e c g, |
        c,8 g, c e c g, | e,8 g, c e c g, | g,8 d g b g d | c,8 g, c e c g, |
        c,8 g, c e c g, | e,8 g, c e c g, | g,8 d g b g d | c,8 g, c g,4. |
        c,8 g, c e c g, | e,8 g, c e c g, | g,8 d g b g d | c,8 g, c e g c'"""),
    # Concert : l'araignée trottine (piqué), la pluie tombe (arpèges qui descendent, chant à l'octave aiguë),
    # le soleil revient (grands accords chauds), et elle regrimpe tout en haut du clavier
    10: dict(tempo=110, intro=6, pedale=True,
      md=r"""
        r8 | e''8-.\mp g''-. e''-. d''-. f''-. d''-. | c''8-. e''-. c''-. b'4-> g'8 |
        <e' c''>4-. c''8 <e' c''>4-. d''8 | <g' e''>4. <g' e''>4 e''8 | <f' d''>4-. c''8 <f' d''>4-. e''8 | <e' c''>4. g'16\< c'' e'' g'' c''' d'''\! |
        \ottava #1 <e'' e'''>4.\f <e'' e'''>4 <f'' f'''>8 | <g'' g'''>4. <g'' g'''>4. | <f'' f'''>4 <e'' e'''>8 <f'' f'''>4 <g'' g'''>8 | <e'' e'''>2.\> \ottava #0 |
        <f' a' c''>4.\mp <f' a' c''>4 <f' a' d''>8 | <g' c'' e''>4. <g' c'' e''>4. | <f' a' d''>4 c''8 <f' b' d''>4 e''8 | <e' g' c''>4. <b d' f' g'>4\< g'8 |
        <c'' e'' c'''>4\f <c'' c'''>8 <c'' e'' c'''>4 <d'' d'''>8 | <e'' g'' e'''>4. <e'' g'' e'''>4 <e'' e'''>8 | <d'' f'' d'''>4 <c'' c'''>8 <d'' f'' d'''>4 <e'' e'''>8 | <c'' e'' g'' c'''>4. r4. |
        c''16\p\< e'' g'' c''' e''' g''' \ottava #1 c''''4.\f \ottava #0 | r8 <e' g' c''>8-.\p r <c'' e'' g'' c'''>4.->\f""",
      mg=r"""
        r8 | c4 r8 g,4 r8 | c4 r8 <g, f>4 r8 |
        c8-. e-. g-. c-. e-. g-. | c8-. e-. g-. c'-. g-. e-. | b,8-. d-. g-. b,-. f-. g-. | c8-. e-. g-. c4. |
        e'8-. c'-. g-. e-. c-. g,-. | e'8-. c'-. g-. e-. c-. g,-. | d'8-. b-. g-. f-. d-. b,-. | e'16 c' g e c g, e, c, g,, e,, c,,8 |
        f,8 c f a f c | e,8 c e g e c | d,8 a, f g,8 d f | c,8 g, e <g,, g,>4. |
        c,4 <e g c'>8 g,,4 <e g c'>8 | c,4 <e g c'>8 e,4 <g c' e'>8 | g,,4 <f g b>8 d,4 <f g b>8 | <c, g, c>4. c16\p e g c' e' g' |
        r4. <c' e' g'>4. | r8 <c g>8-. r <c,, c,>4."""),
  },
)
