# En passant par la Lorraine
CHANSON = dict(
  titre='En passant par la Lorraine',
  dessin='👞',
  origine='fr',
  mesure='6/8',
  levee=1.5,  # en noires
  tempo=120,  # noires par minute
  debut=13,  # niveau 1 : « En passant par la Lorraine, avec mes sabots »
  melodie="""
    c'4 c'8 | g'4 g'8 g'4 g'8 | a'4 f'8 g'4 g'8 | a'4 a'8 g'4. |
    r4. c'4 c'8 | g'4 g'8 g'4 g'8 | a'4 f'8 g'4 g'8 | a'4 a'8 g'4. |
    r4. g'4 g'8 | c''4 g'8 g'4 f'8 | e'4 d'8 e'4 e'8 | e'4 g'8 g'4 f'8 |
    e'4 d'8 c'4 e'8 | g'4. r4. | a'4 f'8 d'4 b8 | c'2.""",
  doigts="""1 1 4 4 4 4 5 3 4 4 5 5 4
            1 1 4 4 4 4 5 3 4 4 5 5 4
            2 2 5 2 5 4 3 2 3 3 3 5 5 4 3 2 1 3 5
            5 3 2 1 2""",
  cinq_doigts="""
    c'4 c'8 | g'4 g'8 g'4 g'8 | g'4 f'8 g'4 g'8 | f'4 f'8 g'4. |
    r4. c'4 c'8 | g'4 g'8 g'4 g'8 | g'4 f'8 g'4 g'8 | f'4 f'8 g'4. |
    r4. g'4 g'8 | g'4 g'8 g'4 f'8 | e'4 d'8 e'4 e'8 | e'4 g'8 g'4 f'8 |
    e'4 d'8 c'4 e'8 | g'4. r4. | g'4 f'8 d'4 d'8 | c'2.""",
  accords="""
    N*1.5 | C*3 | F*1.5 C*1.5 | F*1.5 C*1.5 | C*3 | C*3 | F*1.5 C*1.5 | F*1.5 C*1.5 |
    C*3 | C*1.5 G7*1.5 | C*3 | C*1.5 G7*1.5 | C*3 | C*3 | F*1.5 G7*1.5 | C*3""",
  paroles=dict(
    fr="""
        En pas- | sant par la Lor- | rai- ne, a- vec | mes sa- bots,
        en pas- | sant par la Lor- | rai- ne, a- vec | mes sa- bots,
        ren- con- | trai trois ca- pi- | tai- nes, a- vec | mes sa- bots, don- | dai- ne,
        oh~! oh~! | oh~! | a- vec mes sa- | bots.""",
    en="""
        Pass- ing | through Lor- raine one | morn- ing, in my | wood- en shoes,
        pass- ing | through Lor- raine one | morn- ing, in my | wood- en shoes,
        there I | met three gal- lant | cap- tains, in my | wood- en shoes, don- | dai- ne,
        oh! oh! | oh! | in my wood- en | shoes.""",
    it="""
        Tra- ver- | san- do la Lo- | re- na, con gli | zoc- co- li,
        tra- ver- | san- do la Lo- | re- na, con gli | zoc- co- li,
        in- con- | trai tre ca- pi- | ta- ni, con gli | zoc- co- li, don- | dai- na,
        oh! oh! | oh! | con gli zoc- co- | li.""",
    lb="""
        Koum duerch | Lou- tren- gen de | Mue- ren, mat den | Holz- schong un,
        koum duerch | Lou- tren- gen de | Mue- ren, mat den | Holz- schong un,
        stoun- gen | do dräi Ka- pi- | tä- nen, mat den | Holz- schong un, don- | dai- ne,
        oh! oh! | oh! | mat den Holz- schong | un.""",
    de="""
        Kam durch | Loth- rin- gen ge- | zo- gen, mit den | Holz- schuhn an,
        kam durch | Loth- rin- gen ge- | zo- gen, mit den | Holz- schuhn an,
        traf drei | Haupt- leut auf dem | We- ge, mit den | Holz- schuhn an, don- | dai- ne,
        oh! oh! | oh! | mit den Holz- schuhn | an.""",
    zh="""
        当 我 | 走 过 洛 林 | 地 方， 脚 穿 | 小 木 鞋，
        当 我 | 走 过 洛 林 | 地 方， 脚 穿 | 小 木 鞋，
        遇 见 | 三 位 上 尉 | 先 生， 脚 穿 | 小 木 鞋， 咚 | 咚 呐，
        噢！ 噢！ | 噢！ | 脚 穿 小 木 | 鞋。""",
  ),
  niveaux={
    # La main gauche roule en croches, trois par trois
    8: dict(pedale=True,
      md=r"""
        c'4\mf c'8 | g'4 g'8 g'4 g'8 | a'4 f'8 g'4 g'8 | a'4 a'8 g'4. |
        r4. c'4\p c'8 | g'4 g'8 g'4 g'8 | a'4 f'8 g'4 g'8 | a'4 a'8 g'4. |
        r4. g'4\f g'8 | c''4 g'8 g'4 f'8 | e'4 d'8 e'4 e'8 | e'4 g'8 g'4 f'8 |
        e'4 d'8 c'4 e'8 | g'4. r4. | a'4 f'8 d'4 b8 | c'2.""",
      mg=r"""
        r4. | c8 e g c e g | c8 f a c e g | c8 f a c e g |
        c8 e g c4. | c8 e g c e g | c8 f a c e g | c8 f a c e g |
        c8 e g e4. | c8 e g b, d g | c8 e g c e g | c8 e g b, f g |
        c8 e g c e g | c8 e g c' g e | c8 f a b, d g | c8 e g c4."""),
    # Grands arpèges à gauche, le chant une octave plus haut, en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        c''4\mf c''8 | <e'' g''>4 g''8 <e'' g''>4 g''8 | <f'' a''>4 f''8 <e'' g''>4 g''8 | <f'' a''>4 a''8 <e'' g''>4. |
        r4. <e' c''>4\p c''8 | <e'' g''>4 g''8 <e'' g''>4 g''8 | <f'' a''>4 f''8 <e'' g''>4 g''8 | <f'' a''>4 a''8 <e'' g''>4. |
        r4. <b' g''>4\f g''8 | <e'' g'' c'''>4 g''8 <b' g''>4 f''8 | <c'' e''>4 d''8 <c'' e''>4 e''8 | <c'' e''>4 g''8 <b' g''>4 f''8 |
        <c'' e''>4 d''8 <e' c''>4 e''8 | <e'' g''>4. r4. | <f'' a''>4 f''8 <f' d''>4 b'8 | <e' g' c''>2.""",
      mg=r"""
        r4. | c,8 g, e g e g, | f,8 c a c,8 g, e | f,8 c a c,8 g, e |
        c,8 g, e g4. | c,8 g, e g e g, | f,8 c a c,8 g, e | f,8 c a c,8 g, e |
        c,8 g, e g,8 d b | c,8 g, e g,8 d f | c,8 g, e g e g, | c,8 g, e g,8 d f |
        c,8 g, e g e g, | c,8 g, e g c' e' | f,8 c a g,,8 d, b, | c,8 g, e c'4."""),
    # Concert : les sabots qui approchent, le chant en accords sur une basse qui saute, un écho tout doux,
    # puis la fin du couplet reprise en doubles croches et une dernière pirouette
    10: dict(tempo=112, intro=12, pedale=True,
      md=r"""
        r4. | a''4\mp-. f''8-. d''4-. b'8-. | c''4 e''8 g''4. | <a' a''>4\mf <f' f''>8 <d' d''>4 <b b'>8 |
        <c' e' g' c''>4. <c' c''>4\f <c' c''>8 |
        <g' c'' e'' g''>4 <g' g''>8 <g' e'' g''>4 <g' g''>8 | <a' c'' f'' a''>4 <f' f''>8 <g' c'' e'' g''>4 <g' g''>8 |
        <a' c'' f'' a''>4 <a' a''>8 <g' c'' e'' g''>4. |
        g''16 e'' c'' g' e' c' c'4\p c'8 |
        <e' g'>4 g'8-. <e' g'>4 g'8-. | <f' a'>4 f'8 <e' g'>4 g'8 | <f' a'>4 a'8 <e' g'>4. |
        r4. <g' b' d'' g''>4\f <g' g''>8 |
        <c'' e'' g'' c'''>4 <g' g''>8 <g' b' d'' g''>4 <f' f''>8 | <e' g' c'' e''>4 <d' d''>8 <e' g' c'' e''>4 <e' e''>8 |
        <e' g' c'' e''>4 <g' g''>8 <g' b' d'' g''>4 <f' f''>8 | <e' g' c'' e''>4 <d' d''>8 <c' e' g' c''>4 <e' e''>8 |
        <g' c'' e'' g''>4. r4. | <a' c'' f'' a''>4\ff <f' f''>8 <d' f' g' d''>4 <b b'>8 |
        <c' e' g' c''>4. g''16\mf d'' b' g'' g'' d'' |
        c'''16 g'' e'' c''' g'' e'' g'' d'' b' g'' f'' d'' | e''16 c'' g' e'' d'' g' e'' c'' g' e'' e'' c'' |
        e''16 c'' g' e'' g'' e'' g'' d'' b' g'' f'' d'' | e''16 c'' g' e'' d'' g' c'' g' e' c'' e'' c'' |
        g''16\< c''' e''' g''' e''' c''' g''\> e'' c'' g' e' c'\! | <a' c'' f'' a''>4\ff <f' f''>8 <d' f' g' d''>4 <b b'>8 |
        <c' e' g' c''>4. r4. |
        a''4\p-. f''8-. d''4-. b'8-. | c''8\< e'' g'' c''' e''' g'''\! | <c''' e''' g''' c''''>4\ff r8 <c' e' g' c''>4.""",
      mg=r"""
        r4. | <f a c'>4. <f g b>4. | <e g c'>4. <e g c'>4 r8 | <f, c f>4. <g,, d, g,>4. |
        <c, g, c>4. r4. |
        c,4 <e g c'>8 g,4 <e g c'>8 | f,4 <f a c'>8 c,4 <e g c'>8 |
        f,4 <f a c'>8 c,4 <e g c'>8 |
        <c, g, c>4. r4. |
        c8 g c' c g c' | f,8 c a c g c' | f,8 c a c g c' |
        c8 g c' <g,, g,>4. |
        c,4 <g c' e'>8 g,,4 <g b d'>8 | c,4 <e g c'>8 g,4 <e g c'>8 |
        c,4 <e g c'>8 g,,4 <f g b>8 | c,4 <e g c'>8 <c, c>4 r8 |
        c,8\< g, c e g c'\! | f,4 <f a c'>8 g,,4 <d f g>8 |
        <c, c>4. <g,, g,>4. |
        c,4 <e g c'>8 g,,4 <f g b>8 | c,4 <e g c'>8 g,4 <e g c'>8 |
        c,4 <e g c'>8 g,,4 <f g b>8 | c,4 <e g c'>8 g,4 <e g c'>8 |
        <c, g, c>4. r4. | f,4 <f a c'>8 g,,4 <d f g>8 |
        <c, g, c>4. r4. |
        <f a c'>4. <f g b>4. | <e g c'>4. r4. | <c, g, c>4 r8 <c,, c,>4."""),
  },
)
