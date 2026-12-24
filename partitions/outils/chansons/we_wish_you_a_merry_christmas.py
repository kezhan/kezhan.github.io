# We wish you a merry Christmas
CHANSON = dict(
  titre='We wish you a merry Christmas',
  dessin='🎁',
  origine='en',
  mesure='3/4',
  levee=1,  # en noires
  tempo=120,  # noires par minute
  debut=8,  # niveau 1 : « We wish you a merry Christmas », la première phrase
  melodie="""
    g4 | c'4 c'8 d'8 c'8 b8 | a4 a4 a4 | d'4 d'8 e'8 d'8 c'8 |
    b4 g4 g4 | e'4 e'8 f'8 e'8 d'8 | c'4 a4 g8 g8 | a4 d'4 b4 |
    c'2.""",
  doigts="1 4 4 5 4 3 2 2 2 4 4 5 4 3 2 1 1 4 4 5 4 3 4 2 1 1 2 5 3 4",
  # la main posée sur sol-la-si-do-ré, à la vraie hauteur : seuls les mi et fa du haut sont repliés sur le ré
  cinq_doigts="""
    g4 | c'4 c'8 d'8 c'8 b8 | a4 a4 a4 | d'4 d'8 d'8 d'8 c'8 |
    b4 g4 g4 | d'4 d'8 d'8 d'8 d'8 | c'4 a4 g8 g8 | a4 d'4 b4 |
    c'2.""",
  accords="""
    N*1 | C*3 | F*3 | D7*3 | G*3 | E7*3 | Am*3 | F*1 G7*2 |
    C*3""",
  paroles=dict(
    fr="""
        On | vous sou- haite~un joy- eux | No- ël, on | vous sou- haite~un joy- eux |
        No- ël, on | vous sou- haite~un joy- eux | No- ël et u- | ne bonne an- |
        née~!""",
    en="""
        We | wish you a mer- ry | Christ- mas, we | wish you a mer- ry |
        Christ- mas, we | wish you a mer- ry | Christ- mas and a | hap- py New |
        Year!""",
    it="""
        Au- | gu- ri di buon Na- | ta- le, au- | gu- ri di buon Na- |
        ta- le, au- | gu- ri di buon Na- | ta- le~e fe- li- | ce~an- no nuo- |
        vo!""",
    lb="""
        Mir | wën- schen Iech all schéi | Chrëscht- deeg, mir | wën- schen Iech all schéi |
        Chrëscht- deeg, mir | wën- schen Iech all schéi | Chrëscht- deeg an e | gléck- lecht neit |
        Joer!""",
    de="""
        Wir | wün- schen euch fro- he | Weih- nacht, wir | wün- schen euch fro- he |
        Weih- nacht, wir | wün- schen euch fro- he | Weih- nacht und ein | glück- li- ches |
        Jahr!""",
    zh="""
        我 | 们 祝 你 圣 诞 | 快 乐， 我 | 们 祝 你 圣 诞 |
        快 乐， 我 | 们 祝 你 圣 诞 | 快 乐， 祝 你 | 新 年 快 |
        乐！""",
  ),
  niveaux={
    # La main gauche roule : le chant monte d'une octave pour lui laisser la place
    8: dict(pedale=True,
      md=r"""
        g'4\mf | c''4 c''8 d''8 c''8 b'8 | a'4 a'4 a'4 | d''4 d''8 e''8 d''8 c''8 |
        b'4 g'4 g'4\< | e''4\f e''8 f''8 e''8 d''8 | c''4 a'4 g'8 g'8 | a'4\> d''4 b'4 |
        c''2.\!""",
      mg=r"""
        r4 | c8 g e g e g | c8 a f a f a | d8 a fis a fis a |
        b,8 g d g d g | e8 b gis b gis b | a,8 e c e g, e | f8 c' a c' g, f |
        c8 g e g c4"""),
    # Grands arpèges : le chant doublé à la sixte et en accords
    9: dict(pedale=True,
      md=r"""
        g'4\mf | <e' c''>4 <e' c''>8 <f' d''>8 <e' c''>8 <d' b'>8 | <c' a'>4 <c' a'>4 <c' f' a'>4 | <fis' d''>4 <fis' d''>8 e''8 d''8 c''8 |
        <d' b'>4 <b g'>4 <b g'>4\< | <gis' e''>4\f <gis' e''>8 f''8 e''8 d''8 | <e' c''>4 <c' a'>4 <e' g'>8 <e' g'>8 | <c' f' a'>4 <f' b' d''>4 <f' g' b'>4 |
        <e' g' c''>2.""",
      mg=r"""
        r4 | c,8 g, c e g e | f,8 c f a f c | d,8 a, d fis a fis |
        g,,8 d, g, b, d b, | e,8 b, e gis b gis | a,8 e a c' <g, g>4 | f,8 c f4 <g, d f>4 |
        c,8 g, c e g4"""),
    # Concert : des cloches en introduction, le chant en grands accords sur une valse, le refrain « Good tidings we bring »
    # en boîte à musique, puis le chant repris à pleines mains et une fin qui monte
    10: dict(tempo=112, intro=12, pedale=True,
      md=r"""
        r4 | r8 g'8\mp c''8 e''8 g''8 c'''8 | r8 a'8 c''8 f''8 a''8 c'''8 | d'''8\< b''8 g''8 f''8 d''8 b'8 |
        <f' g' b' d''>2\! <g' g''>4\f |
        <c'' e'' g'' c'''>4 <c'' c'''>8 <d'' d'''>8 <c'' c'''>8 <b' b''>8 | <a' c'' f'' a''>4 <a' c'' a''>4 <a' c'' a''>4 |
        \ottava #1 <d'' fis'' a'' d'''>4 <d'' d'''>8 <e'' e'''>8 <d'' d'''>8 <c'' c'''>8 | <b' d'' g'' b''>4 <g' b' d'' g''>4 <g' g''>4 |
        <e'' gis'' b'' e'''>4 <e'' e'''>8 <f'' f'''>8 <e'' e'''>8 <d'' d'''>8 | \ottava #0 <c'' e'' a'' c'''>4 <a' c'' e'' a''>4 <g' g''>8 <g' g''>8 |
        <a' c'' f'' a''>4 <d'' f'' b'' d'''>4 <b' d'' f'' b''>4 | <c'' e'' g'' c'''>2 g''4\p |
        \ottava #1 <e'' c'''>4 <e'' c'''>4 <e'' c'''>4 | <d'' b''>2 <d'' b''>4 | <e'' c'''>4 <d'' b''>4 <c'' a''>4 | <b' g''>2 d'''4 |
        <g'' e'''>4 <g'' d'''>4 <e'' c'''>4 | g'''4 <e'' g''>4 <e'' g''>8 <e'' g''>8 | <f'' a''>4\< <f'' d'''>4 <f'' b''>4 | <e'' g'' c'''>2\! \ottava #0 <g g'>4\ff |
        <c' e' g' c''>4 <c' c''>8 <d' d''>8 <c' c''>8 <b b'>8 | <a c' f' a'>4 <a c' f' a'>4 <a c' f' a'>4 |
        <d' fis' a' d''>4 <d' d''>8 <e' e''>8 <d' d''>8 <c' c''>8 | <b d' g' b'>4 <g b d' g'>4 <g b d' g'>4 |
        <e' gis' b' e''>4 <e' e''>8 <f' f''>8 <e' e''>8 <d' d''>8 | <c' e' a' c''>4 <a c' e' a'>4 <g c' e' g'>8 <g c' e' g'>8 |
        <a c' f' a'>4-> <d' f' b' d''>4-> <b d' f' b'>4-> | <e' g' c''>8 g'8 c''8 e''8 g''8 c'''8 |
        <c'' e'' g'' c'''>4-> r4 <c' e' g' c''>4->""",
      mg=r"""
        r4 | <c, c>2. | <c, c>2. | <g,, g,>2. |
        <g,, g,>2 r4 |
        <c, c>4 <g c' e'>4 <g c' e'>4 | <f,, f,>4 <f a c'>4 <f a c'>4 |
        <d, d>4 <fis a c'>4 <fis a c'>4 | <g,, g,>4 <g b d'>4 <g b d'>4 |
        <e, e>4 <gis b d'>4 <gis b d'>4 | <a,, a,>4 <a c' e'>4 <g, g>4 |
        <f, f>4 <g, g>4 <g,, g,>4 | c,8 g,8 c8 e8 g4 |
        \clef treble c'8 g'8 e'8 g'8 e'8 g'8 | b8 g'8 d'8 g'8 d'8 g'8 | a8 e'8 c'8 e'8 d'8 fis'8 | g8 d'8 b8 d'8 b8 d'8 |
        c'8 g'8 b8 g'8 a8 e'8 | g8 e'8 c'8 e'8 c'8 e'8 | f8 c'8 g8 f'8 b8 f'8 | c'8 g'8 e'8 g'8 \clef bass <g,, g,>4 |
        c,8 g,8 c8 e8 g8 e8 | f,,8 c,8 f,8 a,8 c8 f8 |
        d,8 a,8 d8 fis8 a8 fis8 | g,,8 d,8 g,8 b,8 d8 b,8 |
        e,8 b,8 e8 gis8 b8 gis8 | a,,8 e,8 a,8 e8 <g,, g,>4 |
        <f,, f,>4-> <g,, g,>4-> <g, d f>4-> | <c, g, c>2. |
        <c, g, c>4-> r4 <c,, c,>4->"""),
  },
)
