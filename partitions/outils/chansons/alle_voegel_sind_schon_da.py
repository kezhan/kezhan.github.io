# Alle Vögel sind schon da
DOIGTS = "1 2 3 5 3 5 3 2 4 5 3 1 2 1 5 5 4 4 3 5 3 2 5 5 4 4 3 5 3 2 1 2 3 5 3 5 3 2 4 5 3 1 2 1"
CHANSON = dict(
  titre='Alle Vögel sind schon da',
  dessin='🐤',
  origine='de',
  mesure='4/4',
  tempo=115,  # noires par minute
  debut=14,  # niveau 1 : la première phrase entière, qui finit sur le do
  melodie="""
    c'4. e'8 g'4 c''4 | a'4 c''8 a'8 g'2 | f'4. g'8 e'4 c'4 | d'2 c'4 r4 |
    g'4 g'4 f'4 f'4 | e'4 g'8 e'8 d'2 | g'4 g'4 f'4 f'4 | e'4 g'8 e'8 d'2 |
    c'4. e'8 g'4 c''4 | a'4 c''8 a'8 g'2 | f'4. g'8 e'4 c'4 | d'2 c'4 r4""",
  doigts=DOIGTS,
  # sous cinq doigts : le do aigu et le la sont repliés
  cinq_doigts="""
    c'4. e'8 g'4 g'4 | f'4 g'8 f'8 e'2 | f'4. g'8 e'4 c'4 | d'2 c'4 r4 |
    g'4 g'4 f'4 f'4 | e'4 g'8 e'8 d'2 | g'4 g'4 f'4 f'4 | e'4 g'8 e'8 d'2 |
    c'4. e'8 g'4 g'4 | f'4 g'8 f'8 e'2 | f'4. g'8 e'4 c'4 | d'2 c'4 r4""",
  accords="""
    C*4 | F*2 C*2 | G7*2 C*2 | G7*2 C*2 | C*2 G7*2 | C*2 G7*2 | C*2 G7*2 | C*2 G7*2 |
    C*4 | F*2 C*2 | G7*2 C*2 | G7*2 C*2""",
  paroles=dict(
    fr="""
        Tous les oi- seaux | sont re- ve- nus, | ils sont tous là, | en- semble~!
        Quel con- cert et | quel- le _ joie~: | chants, sif- flets et | mil- le _ voix~!
        Le prin- temps re- | vient, tu _ vois, | le chan- tent tous | en- semble.""",
    en="""
        All the birds are | back a- _ gain, | all the birds to- | ge- ther!
        What a sing- ing | all a- _ round, | pip- ing, chirp- ing, | mer- ry _ sound!
        Spring comes march- ing | o'er the _ ground, | songs and sun- ny | wea- ther.""",
    it="""
        Tut- ti~gli~uc- cel- li | son già _ qua, | tut- ti, tut- ti | quan- ti~!
        Che con- cer- to | qui si _ fa~: | fi- schi, tril- li | qua e _ là~!
        Pri- ma- ve- ra | tor- na _ già | con fe- sto- si | can- ti.""",
    lb="""
        All déi Vul- le | sinn e- rëm do, | all déi Vul- le | sinn do~!
        Wéi dat päift a | wéi dat _ séngt, | wéi dat zwit- schert, | wéi dat _ kléngt~!
        D'Fréi- joer kënnt, a | mat sech _ bréngt | et vill lësch- teg | Lid- der.""",
    de="""
        Al- le Vö- gel | sind schon _ da, | al- le Vö- gel, | al- le~!
        Welch ein Sin- gen, | Mu- si- _ ziern, | Pfei- fen, Zwit- schern, | Ti- ri- _ liern~!
        Früh- ling will nun | ein- mar- _ schiern, | kommt mit Sang und | Schal- le.""",
    zh="""
        鸟 儿 全 都 | 飞 回 _ 来， | 所 有 鸟 儿 | 都 在！
        唱 歌 奏 乐 | 多 欢 _ 快， | 叽 叽 喳 喳 | 真 可 _ 爱！
        春 天 就 要 | 走 进 _ 来， | 歌 声 阵 阵 | 传 来。""",
  ),
  niveaux={
    # la basse d'Alberti, avec des renversements qui s'enchaînent sans sauter
    8: dict(pedale=True, doigts=DOIGTS,
      md=r"""
        c'4.\mf( e'8 g'4 c''4 | a'4 c''8 a'8 g'2) | f'4.( g'8 e'4 c'4 | d'2 c'4) r4 |
        g'4\p g'4 f'4 f'4 | e'4( g'8 e'8 d'2) | g'4\< g'4 f'4 f'4 | e'4( g'8 e'8 d'2)\! |
        c'4.\f( e'8 g'4 c''4 | a'4 c''8 a'8 g'2) | f'4.( g'8 e'4 c'4 | d'2 c'4) r4""",
      mg=r"""
        c8 g e g c g e g | c8 a f a c g e g | b,8 g f g c g e g | b,8 g f g c g e4 |
        c8 g e g b, g f g | c8 g e g b, g d g | e8 c' g c' d b g b | c8 g e g g, d b, d |
        c8 g e g c g e g | c8 a f a c g e g | b,8 g f g c g e g | b,8 g f g c g, c,4"""),
    # grands arpèges à gauche, le chant une octave plus haut avec ses tierces et ses sixtes
    9: dict(pedale=True,
      md=r"""
        <e' c''>4.\mf e''8 <c'' g''>4 <e'' c'''>4 | <c'' a''>4 c'''8 a''8 <e'' g''>2 | <b' f''>4. g''8 <c'' e''>4 <e' c''>4 | <f' d''>2 <e' c''>4 r4 |
        <e'' g''>4\p <e'' g''>4 <d'' f''>4 <d'' f''>4 | <c'' e''>4 g''8 e''8 <b' d''>2 | <e'' g''>4\< <e'' g''>4 <d'' f''>4 <d'' f''>4 | <c'' e''>4 g''8 e''8 <g' b' d''>2\! |
        <e' c''>4.\f e''8 <c'' g''>4 <e'' c'''>4 | <c'' a''>4 c'''8 a''8 <e'' g''>2 | <b' f''>4. g''8 <c'' e''>4 <e' c''>4 | <f' b' d''>2 <e' g' c''>4 r4""",
      mg=r"""
        c,8 g, c e g e c g, | f,8 c f a c, g, e g | g,8 d f b c, g, e g | g,8 d f b c,8 g, c4 |
        c,8 g, e g b,,8 g, d f | c,8 g, e g g,,8 d, g, b, | e,8 c g c' d,8 b, f g | c,8 g, e g g,,8 d, g, b, |
        c,8 g, c e g e c g, | f,8 c f a c, g, e g | g,8 d f b c, g, e g | g,8 d f b c,8 g, <c e g>4"""),
    # Concert : des appels d'oiseaux, le thème en accords, un milieu léger où les oiseaux gazouillent
    # (puis le chant passe à la main gauche), la reprise à pleines mains et une fin qui s'envole
    10: dict(tempo=108, intro=8, pedale=True,
      md=r"""
        r8 e'''16\p g''' e'''8-. r8 r8 c'''16 e''' c'''8-. r8 | g'''16\< f''' d''' b'' g'' f'' d'' b' g'4\! r4 |
        <e' g' c''>4.\mf e''8 <c'' e'' g''>4 <e'' g'' c'''>4 | <c'' f'' a''>4 c'''8 a''8 <c'' e'' g''>2 |
        <g' b' f''>4. g''8 <g' c'' e''>4 <e' g' c''>4 | <f' b' d''>2 <e' g' c''>4 g'16\p c'' e'' g'' |
        g''16 c''' e''' c''' g''16 c''' e''' c''' f''16 b'' d''' b'' f''16 b'' d''' b'' | e''16 g'' c''' g'' g''8 e''8 d''16 g'' b'' d''' g'''4-. |
        r8 g''16 c''' e'''8-. r8 r8 g''16 b'' d'''8-. r8 | r8 g''16 c''' e'''8-. r8 d'16 g' b' d'' g'' b'' d''' g''' |
        <c' e' g' c''>4.\ff <e' e''>8 <g' c'' e'' g''>4 <c'' e'' g'' c'''>4 | <a' c'' f'' a''>4 <c'' c'''>8 <a' a''>8 <g' c'' e'' g''>2 |
        <f' b' d'' f''>4. <g' g''>8 <e' g' c'' e''>4 <c' e' g' c''>4 | <d' f' b' d''>2 <c' e' g' c''>4 r4 |
        c''4.\p e''8 g''4 c'''4 | r8 d'''16 g''' d'''8-. r8 r8 b''16 d''' b''8-. r8 |
        c'16\f\< e' g' c'' e'' g'' c''' e'''\! <c'' e'' g'' c'''>4-> r4""",
      mg=r"""
        <c g>1 | <g, d f>2 <g,, g,>2 |
        c,8 g, e g c' g e g, | f,8 c a c' c,8 g, e g |
        g,,8 g, d f c,8 g, e g | g,,8 g, d f <c, c>4 r4 |
        c4-. <e g>4-. b,4-. <f g>4-. | c4-. <e g>4-. g,4-. <b, d g>4-. |
        <e g>4\mf <e g>4 <d f>4 <d f>4 | <c e>4 g8 e8 <b, d>2 |
        c,16 g, c e g e c g, c,16 g, c e g e c g, | f,16 c f a c' a f c c,16 g, c e g e c g, |
        g,,16 d, g, b, d b, g, d, c,16 g, c e g e c g, | g,,16 d, g, b, d f g b c,16 g, c e g c' e' g' |
        c8 g e' g c8 g e' g | <g, d f>1 |
        <c, c>4 r4 <c,, c,>4 r4"""),
  },
)
