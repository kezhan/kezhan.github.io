# Kuckuck, ruft's aus dem Wald
CHANSON = dict(
  titre="Kuckuck, ruft's aus dem Wald",
  dessin='🌲',
  origine='de',
  mesure='3/4',
  tempo=130,  # noires par minute
  debut=8,  # niveau 1 : la première phrase (« Kuckuck, Kuckuck, ruft's aus dem Wald »)
  melodie="""
    g'4 e'4 r4 | g'4 e'4 r4 | d'4 c'4 d'4 | c'2. |
    d'4 d'4 e'4 | f'2 d'4 | e'4 e'4 f'4 | g'2 e'4 |
    g'2 e'4 | g'2 e'4 | f'4 e'4 d'4 | c'2.""",
  doigts="5 3 5 3 2 1 2 1 2 2 3 4 2 3 3 4 5 3 5 3 5 3 4 3 2 1",
  cinq_doigts="""
    g'4 e'4 r4 | g'4 e'4 r4 | d'4 c'4 d'4 | c'2. |
    d'4 d'4 e'4 | f'2 d'4 | e'4 e'4 f'4 | g'2 e'4 |
    g'2 e'4 | g'2 e'4 | f'4 e'4 d'4 | c'2.""",
  accords="""
    C*3 | C*3 | G7*3 | C*3 | G7*3 | G7*3 | C*3 | C*3 |
    C*3 | C*3 | G7*3 | C*3""",
  paroles=dict(
    fr="""
        Cou- cou, | cou- cou, | chan- te l'oi- | seau.
        Ve- nez, on | chan- te, | on saute, on | dan- se~!
        Prin- temps, | prin- temps | vien- dra bien- | tôt.""",
    en="""
        Cuck- oo, | cuck- oo, | calls from the | wood.
        Let us be | sing- ing, | danc- ing and | spring- ing!
        Spring- time, | spring- time | soon will be | here.""",
    it="""
        Cu- cù, | cu- cù, | can- ta lag- | giù.
        Tut- ti can- | tia- mo, | lie- ti bal- | lia- mo!
        Pri- ma- | ve- ra | pre- sto ver- | rà.""",
    lb="""
        Ku- ckuck, | Ku- ckuck, | rifft et am | Bësch.
        Loosst eis all | san- gen, | dan- zen a | spran- gen!
        Fréi- joer, | Fréi- joer | kënnt e- lo | bal.""",
    de="""
        Ku- ckuck, | Ku- ckuck, | ruft's aus dem | Wald.
        Las- set uns | sin- gen, | tan- zen und | sprin- gen!
        Früh- ling, | Früh- ling | wird es nun | bald.""",
    zh="""
        布 谷， | 布 谷， | 林 中 歌 | 唱。
        大 家 来 | 唱 歌， | 大 家 来 | 跳 舞，
        春 天， | 春 天 | 就 要 来 | 到。""",
  ),
  # les couplets 2 et 3 de Hoffmann von Fallersleben (1835) ; les autres langues les traduisent
  couplets=[
    dict(
      fr="""
        Cou- cou, | cou- cou, | crie- t-il sans | fin~:
        Viens dans la | plai- ne, | prés et grands | chê- nes~!
        Prin- temps, | prin- temps, | viens donc en- | fin~!""",
      en="""
        Cuck- oo, | cuck- oo | calls with- out | end:
        Come to the | mead- ows, | fields and the | wood- lands!
        Spring- time, | spring- time, | come back a- | gain!""",
      it="""
        Cu- cù, | cu- cù, | can- ta di | più:
        Vie- ni nei | cam- pi, | bo- schi~e nei | pra- ti!
        Pri- ma- | ve- ra, | vie- ni quag- | giù!""",
      lb="""
        Ku- ckuck, | Ku- ckuck | rifft ou- ni | Enn:
        Kommt an déi | Fel- der, | Wi- sen a | Bë- scher!
        Fréi- joer, | Fréi- joer, | komm dach ge- | schwënn!""",
      de="""
        Ku- ckuck, | Ku- ckuck | lässt nicht sein | Schrei'n:
        Komm in die | Fel- der, | Wie- sen und | Wäl- der!
        Früh- ling, | Früh- ling, | stel- le dich | ein!""",
      zh="""
        布 谷， | 布 谷， | 叫 个 不 | 停：
        快 到 田 | 野 里， | 草 地 和 | 树 林！
        春 天， | 春 天， | 快 快 来 | 临！"""),
    dict(
      fr="""
        Cou- cou, | cou- cou, | vail- lant hé- | ros~!
        Ta chan- son | ga- gne | dans la cam- | pa- gne~:
        l'hi- ver, | l'hi- ver | fuit au ga- | lop.""",
      en="""
        Cuck- oo, | cuck- oo, | he- ro so | bold!
        What you were | sing- ing | now is be- | gin- ning:
        win- ter, | win- ter | leaves with the | cold.""",
      it="""
        Cu- cù, | cu- cù, | bra- vo sei | tu!
        Quel che can- | ta- vi | og- gi~è~av- ve- | ra- to:
        ge- lo, | ge- lo | non tor- na | più.""",
      lb="""
        Ku- ckuck, | Ku- ckuck, | du bass en | Held!
        Wat~s du ge- | son- gen, | ass dir ge- | lon- gen:
        Wan- ter, | Wan- ter | raumt e- lo | d'Feld.""",
      de="""
        Ku- ckuck, | Ku- ckuck, | treff- li- cher | Held!
        Was du ge- | sun- gen, | ist dir ge- | lun- gen:
        Win- ter, | Win- ter | räu- met das | Feld.""",
      zh="""
        布 谷， | 布 谷， | 了 不 起 | 啊！
        你 唱 过 | 的 歌， | 都 已 成 | 真 了：
        冬 天， | 冬 天， | 就 要 走 | 啦。"""),
  ],
  niveaux={
    # La main gauche roule : le coucou piqué, la suite liée
    8: dict(pedale=True,
      md=r"""
        g'4-.\mf e'4-. r4 | g'4-. e'4-. r4 | d'4\p( c'4 d'4 | c'2.) |
        d'4\mf d'4 e'4 | f'2 d'4 | e'4 e'4 f'4 | g'2 e'4 |
        g'2\f e'4 | g'2 e'4 | f'4\> e'4 d'4 | c'2.\!""",
      mg=r"""
        c8 g e g e g | c8 g e g e g | b,8 g f g f g | c8 g e g e g |
        b,8 g d g f g | b,8 g f g d g | c8 g e g e g | c8 g e g e g |
        c8 g e g e g | c8 g e g e g | b,8 g f g f g | c8 g e g c4"""),
    # Grands arpèges : le chant une octave plus haut, doublé à la tierce ou à la sixte
    9: dict(pedale=True,
      md=r"""
        <e'' g''>4-.\mf <c'' e''>4-. r4 | <e'' g''>4-. <c'' e''>4-. r4 | <f' d''>4\p <e' c''>4 <f' d''>4 | <e' c''>2. |
        <b' d''>4\mf <b' d''>4 <c'' e''>4 | <d'' f''>2 <b' d''>4 | <c'' e''>4 <c'' e''>4 <d'' f''>4 | <e'' g''>2 <c'' e''>4 |
        <e'' g''>2\f <c'' e''>4 | <e'' g''>2 <c'' e''>4 | <d'' f''>4 <c'' e''>4 <b' d''>4 | <e' g' c''>2.""",
      mg=r"""
        c,8 g, c e g e | c,8 g, c e g e | g,,8 d, g, b, f b, | c,8 g, c e g e |
        g,,8 d, g, b, d b, | g,,8 d, g, b, f b, | c,8 g, c e g e | c,8 g, e g c' g |
        c,8 g, c e g e | c,8 g, e g c' g | g,,8 d, g, b, f b, | c,8 g, c e g4"""),
    # Concert : le coucou appelle de loin, le thème en octaves, puis il passe à la main gauche sous un carillon, et le coucou s'éloigne
    10: dict(tempo=126, intro=12, pedale=True,
      md=r"""
        g''4-.\p e''4-. r4 | \ottava #1 g'''4-.\pp e'''4-. r4 \ottava #0 | a''8\mp\< f'' d'' a' f' d' | b8 d' f' g' b' d''\! |
        <g' g''>4-.\f <e' e''>4-. g''8-. e''-. | <g' g''>4-. <e' e''>4-. g''8-. e''-. | <d' f' d''>4 <c' e' c''>4 <d' f' d''>4 | <c' e' g' c''>2. |
        <d' b' d''>4\mf <d' b' d''>4 <e' c'' e''>4 | <f' b' f''>2 <d' b' d''>4 | <e' c'' e''>4\< <e' c'' e''>4 <f' d'' f''>4 | <g' c'' e'' g''>2 <e' c'' e''>4\! |
        <g' c'' e'' g''>2\ff <e' g' c'' e''>4 | <g' c'' e'' g''>2 <e' g' c'' e''>4 | <f' b' d'' f''>4 <e' c'' e''>4 <d' f' b' d''>4 | <c' e' g' c''>2. |
        r8\p g'' c''' g'' e'' g'' | r8 g'' c''' g'' e'' g'' | r8 f'' b'' f'' d'' f'' | r8 e'' c''' g'' e'' c'' |
        r8 g'' b'' g'' d'' g'' | r8 f'' b'' f'' d'' b' | r8 g'' c''' g'' e'' g'' | r8 e'' c''' g'' e'' c'' |
        \ottava #1 r8\< g'' e''' c''' g'' e'' | r8 c''' g''' e''' c''' g''\! | d'''8\f b'' g'' f'' d'' b' \ottava #0 | <e' g' c''>2. |
        g''4-.\p e''4-. r4 | \ottava #1 g'''4-.\pp e'''4-. r4 \ottava #0 | c'8\< e' g' c'' e'' g''\! | <e'' g'' c''' e'''>2.\ff""",
      mg=r"""
        c,8 g, e g c'4 | a,,8 e, c e a4 | <d, a,>2. | <g,, g,>2. |
        c,8 g, e g e g, | c,8 g, c e g e | g,,8 d, g, b, f b, | c,8 g, e g c' e' |
        g,,8 d, g, b, d f | g,,8 d, g, b, f b, | c,8 g, c e g e | c,8 g, e g c' g |
        c,4 <g, c e>4 <g, c e>4 | e,4 <g, c e>4 <g, c e>4 | g,,4 <g, b, f>4 <g, b, f>4 | c,8 g, c e g c' |
        g4-.\mf e4-. r4 | g4-. e4-. r4 | d4( c4 d4 | <c, c>2.) |
        d4 d4 e4 | f2 d4 | e4 e4 f4 | g2 e4 |
        g2 e4 | g2 e4 | f4 e4 d4 | <c, g, c>2. |
        <c g>2. | <c, g,>2. | c,8 g, c e g c' | <c,, g,, c,>2."""),
  },
)
