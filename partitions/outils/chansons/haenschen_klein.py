# Hänschen klein
CHANSON = dict(
  titre='Hänschen klein',
  dessin='👦',
  origine='de',
  mesure='2/4',
  tempo=80,  # noires par minute
  debut=13,  # niveau 1 : « Hänschen klein ging allein in die weite Welt hinein »
  melodie="""
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 d'8 e'8 f'8 | g'8 g'8 g'4 |
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 e'8 g'8 g'8 | c'4 r4 |
    d'8 d'8 d'8 d'8 | d'8 e'8 f'4 | e'8 e'8 e'8 e'8 | e'8 f'8 g'4 |
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 e'8 g'8 g'8 | c'2""",
  doigts="5 3 3 4 2 2 1 2 3 4 5 5 5 5 3 3 4 2 2 1 3 5 5 1 2 2 2 2 2 3 4 3 3 3 3 3 4 5 5 3 3 4 2 2 1 3 5 5 1",
  cinq_doigts="""
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 d'8 e'8 f'8 | g'8 g'8 g'4 |
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 e'8 g'8 g'8 | c'4 r4 |
    d'8 d'8 d'8 d'8 | d'8 e'8 f'4 | e'8 e'8 e'8 e'8 | e'8 f'8 g'4 |
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 e'8 g'8 g'8 | c'2""",
  accords="""
    C*2 | G7*2 | C*2 | C*2 | C*2 | G7*2 | C*1 G7*1 | C*2 |
    G7*2 | G7*2 | C*2 | C*2 | C*2 | G7*2 | C*1 G7*1 | C*2""",
  paroles=dict(
    fr="""
        Pe- tit Jean | s'en va seul | dans le mon- de, | loin d'i- ci.
        Son cha- peau, | son bâ- ton, | il est tout con- | tent.
        Mais sa mè- re | pleu- re tant~: | el- le n'a plus | son en- fant~!
        Il y pense, | il com- prend, | re- vient en cou- | rant.""",
    en="""
        Light- ly row, | light- ly row, | o'er the glass- y | waves we go~;
        smooth- ly glide, | smooth- ly glide, | on the si- lent | tide.
        Let the winds and | wa- ters be | min- gled with our | mel- o- dy~;
        sing and float, | sing and float, | in our lit- tle | boat.""",
    it="""
        Gio- van- nin, | pic- co- lin, | nel gran mon- do | vuo- le~an- dar.
        Col cap- pel, | col ba- ston, | lie- to se ne | va.
        Ma la mam- ma | pian- ge già~: | «Gio- van- ni- no | non è qua~!»
        Pen- sa~un po' | il bam- bin, | tor- na~a ca- sa~al- | fin.""",
    lb="""
        Klen- ge Jang | geet e- leng | an déi grouss wäit | Welt e- ran.
        Ben- gel, Hutt | stinn him gutt, | hien ass frou- ge- | mutt.
        A- wer d'Mamm kräischt | vill do- heem~: | hi- re Jang kënnt | net méi heem~!
        Do be- sënnt | sech dat Kand, | leeft ganz séi- er | heem.""",
    de="""
        Häns- chen klein | ging al- lein | in die wei- te | Welt hi- nein.
        Stock und Hut | steht ihm gut, | ist gar wohl- ge- | mut.
        A- ber Mut- ter | wei- net sehr, | hat ja nun kein | Häns- chen mehr~!
        Da be- sinnt | sich das Kind, | läuft nach Haus ge- | schwind.""",
    zh="""
        小 汉 斯， | 一 个 人， | 走 向 远 方 | 去 旅 行。
        戴 着 帽， | 拄 着 杖， | 心 里 喜 洋 | 洋。
        可 是 妈 妈 | 泪 汪 汪， | 小 汉 斯 啊 | 在 何 方？
        他 想 想， | 回 头 望， | 赶 快 回 家 | 乡。""",
  ),
  niveaux={
    # la main gauche roule : basse d'Alberti en croches
    8: dict(pedale=True,
      md=r"""
        g'8\mf e' e'4 | f'8 d' d'4 | c'8\< d' e' f' | g'8 g' g'4\! |
        g'8\p e' e'4 | f'8 d' d'4 | c'8\< e' g' g' | c'4\! r4 |
        d'8\mp d' d' d' | d'8 e' f'4 | e'8\< e' e' e' | e'8 f' g'4\! |
        g'8\f e' e'4 | f'8 d' d'4 | c'8 e' g' g' | c'2""",
      mg=r"""
        c8 g e g | b,8 g f g | c8 g e g | c8 g e g |
        c8 g e g | b,8 g f g | c8 g b, g | c8 g <c e>4 |
        b,8 g f g | b,8 g f g | c8 g e g | c8 g e g |
        c8 g e g | b,8 g f g | c8 g b, g | <c e g>2"""),
    # grands arpèges en doubles croches à gauche, le chant doublé en tierces
    9: dict(pedale=True,
      md=r"""
        <e' g'>8\mf <c' e'> <c' e'>4 | <d' f'>8 <b d'> <b d'>4 | c'8\< d' <c' e'> f' | <e' g'>8 <e' g'> <e' g'>4\! |
        <e' g'>8\p <c' e'> <c' e'>4 | <d' f'>8 <b d'> <b d'>4 | c'8\< e' <d' g'> <d' g'> | <g c'>4\! r4 |
        <b d'>8\mp <b d'> <b d'> <b d'> | <b d'>8 e' <d' f'>4 | <c' e'>8\< <c' e'> <c' e'> <c' e'> | <c' e'>8 f' <e' g'>4\! |
        <e' g'>8\f <c' e'> <c' e'>4 | <d' f'>8 <b d'> <b d'>4 | c'8 e' <d' g'> <d' g'> | <g c'>2""",
      mg=r"""
        c,16 g, c e g e c g, | g,16 d f g f d b, d | c,16 g, c e g e c g, | c,16 g, c e g e c g, |
        c,16 g, c e g e c g, | g,16 d f g f d b, d | c,16 g, c e g, d f g | c,16 g, c e g e c8 |
        g,16 d f g f d b, d | g,16 d f g f d b, d | c,16 g, c e g e c g, | c,16 g, c e g e c g, |
        c,16 g, c e g e c g, | g,16 d f g f d b, d | c,16 g, c e g, d f g | c,16 g, c e <c, c>4"""),
    # Concert : Hänschen part en fanfare, le thème en octaves puis en écho léger, la mère pleure en mineur, et le retour à toute allure
    10: dict(tempo=84, intro=8, pedale=True,
      md=r"""
        c''16\mf e'' g'' e'' c''8-. g'-. | b'16 d'' f'' d'' b'8-. g'-. | c''16\< e'' g'' c''' a'' f'' c'' a' | <b d' f' g'>4->\! r4 |
        <g' g''>8\f <e' e''> <e' g' c'' e''>4 | <f' f''>8 <d' d''> <d' f' b' d''>4 | <c' c''>8 <d' d''> <e' e''> <f' f''> | <g' c'' e'' g''>8 <g' c'' e'' g''> <g' c'' e'' g''>4 |
        g''8\p( e'') e''4 | f''8( d'') d''4 | c''8\< e'' g'' g'' | <e' g' c''>4\! r4 |
        <f' d''>8\mp( d'' <f' d''> d'') | <f' d''>8( e'' <g' b' f''>4) | <c'' e''>8( e'' <c'' e''> e'') | <c'' e''>8(\< f'' <b' d'' g''>4)\! |
        <g' c'' e'' g''>8\f <e' g' c'' e''> <e' g' c'' e''>4 | <f' b' d'' f''>8 <d' f' b' d''> <d' f' b' d''>4 | <e' g' c''>8 <g' c'' e''> <b' d'' g''> <b' f'' g''> | <e' g' c''>4-> r4 |
        g''8-.\p e''-. e''4 | f''8-.\pp d''-. d''4 | c'16\< e' g' c'' e'' g'' c''' e'''\! | <b' d'' g''>8->\ff r8 <c'' e'' g'' c'''>4->""",
      mg=r"""
        c8 <e g> c <e g> | g,8 <d f> g, <d f> | c8 <e g> f, <c f> | <g, d g>4-> r4 |
        c8 <e g c'> g, <e g c'> | g,8 <f g b> d, <f g b> | <c, c>8 <b,, b,> <a,, a,> <g,, g,> | <c, c>8 <g c' e'> <g c' e'>4 |
        e16 c' g c' e c' g c' | f16 d' b d' f d' b d' | e16 c' g c' f b g b | c,8 g, c4 |
        d,16 a, d f a f d a, | g,16 d f b d' b f d | a,,16 e, a, c e c a, e, | g,16 e g c' g, d f b |
        c,16 g, c e g e c g, | g,16 d f g b g f d | c,16 g, c e g,, d, g, b, | <c, c>4-> r4 |
        <c g>2 | <g, f>2 | <c, g, c>2 | <g,, g,>8-> r8 <c,, c,>4->"""),
  },
)
