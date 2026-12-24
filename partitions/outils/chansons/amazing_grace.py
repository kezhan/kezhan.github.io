# Amazing grace
CHANSON = dict(
  titre='Amazing grace',
  dessin='🕊️',
  origine='en',
  mesure='3/4',
  levee=1,  # en noires
  tempo=80,  # noires par minute
  debut=9,  # niveau 1 : « Amazing grace! how sweet the sound »
  melodie="""
    g4 | c'2 e'8( c'8) | e'2 d'4 | c'2 a4 | g2 g4 |
    c'2 e'8( c'8) | e'2 d'4 | g'2.~ | g'2 e'4 |
    g'4.( e'8) g'8( e'8) | c'2 g4 | a4.( c'8) c'8( a8) | g2 g4 |
    c'2 e'8( c'8) | e'2 d'4 | c'2.~ | c'2 r4""",
  doigts="1 3 5 3 5 4 3 2 1 1 1 3 1 3 2 5 3 5 3 5 3 1 1 2 4 4 2 1 1 3 5 3 5 4 3",
  # sous cinq doigts (do à sol) : le sol grave devient le sol d'en haut, le la devient fa
  cinq_doigts="""
    g'4 | c'2 e'8( c'8) | e'2 d'4 | c'2 f'4 | g'2 g'4 |
    c'2 e'8( c'8) | e'2 d'4 | g'2.~ | g'2 e'4 |
    g'4.( e'8) g'8( e'8) | c'2 g'4 | f'4.( c'8) c'8( f'8) | g'2 g'4 |
    c'2 e'8( c'8) | e'2 d'4 | c'2.~ | c'2 r4""",
  accords="""
    N*1 | C*3 | C*2 C7*1 | F*3 | C*3 | C*3 | Am*2 D7*1 | G*3 | G*3 |
    C*3 | C*2 C7*1 | F*3 | C*3 | C*3 | C*2 G7*1 | F/C*3 | C*3""",
  paroles=dict(
    fr="""
        Ô grâ- ce~in- fi- nie, quel chant si doux,
        qui m'a sau- vé, pau- vre moi~!
        J'é- tais _ per- _ du, je suis re- trou- _ vé,
        mes yeux fer- més voient le jour.""",
    en="""
        A- ma- zing _ grace! how sweet the sound,
        that saved a _ wretch like me!
        I once _ was _ lost, but now _ am _ found,
        was blind, but _ now I see.""",
    it="""
        Mi- ra- bil _ gra- zia, dol- ce suon,
        sal- vò me, _ pec- ca- tor!
        Per- du- _ to _ fui, ma Dio _ mi tro- vò,
        fui cie- co,~e _ ve- do~or- mai.""",
    lb="""
        Er- staun- lech _ Gnod, wéi séiss de Klang,
        si mécht mech _ Aar- me fräi!
        Ech war _ ver- _ luer, e- lo sinn ech do- heem,
        war blann, an _ ech ge- sinn.""",
    de="""
        Er- staun- li- che Gnad, wie süß der Klang,
        sie macht mich _ Ar- men frei!
        Ich war _ ver- _ lor'n, nun bin _ ich da- heim,
        war blind, und _ se- he nun.""",
    zh="""
        奇 异 恩 _ 典， 何 等 甘 甜，
        我 罪 已 _ 得 赦 免；
        前 我 _ 失 _ 丧， 今 被 _ 寻 _ 回，
        瞎 眼 今 _ 得 看 见。""",
  ),
  niveaux={
    # la main gauche roule ; le chant monte d'une octave pour lui laisser la place
    8: dict(pedale=True,
      md=r"""
        g'4\mf | c''2 e''8( c'') | e''2 d''4 | c''2 a'4 | g'2 g'4 |
        c''2 e''8( c'') | e''2 d''4 | g''2.~ | g''2 e''4 |
        g''4.\f( e''8) g''8( e'') | c''2 g'4 | a'4.( c''8) c''8( a') | g'2 g'4 |
        c''2\mf e''8( c'') | e''2 d''4 | c''2.~ | c''2 r4""",
      mg=r"""
        r4 | c8 g e g e g | c8 g e g bes g | c8 a f a f a | c8 g e g e g |
        c8 g e g e g | c8 a e a d fis | b,8 g d g d g | b,8 g d g d g |
        c8 g e g e g | c8 g e g bes g | c8 a f a f a | c8 g e g e g |
        c8 g e g e g | c8 g e g b, f | c8 a f a f a | <c e g>2 r4"""),
    # grands arpèges, le chant doublé à la tierce ou à la sixte
    9: dict(pedale=True,
      md=r"""
        g'4\mf | <e' c''>2 e''8( c'') | <g' e''>2 d''4 | <a' c''>2 <f' a'>4 | <e' g'>2 g'4 |
        <e' c''>2 e''8( c'') | <c'' e''>2 <fis' d''>4 | <b' d'' g''>2.~ | <b' d'' g''>2 e''4 |
        <c'' g''>4.\f( e''8) g''8( e'') | <e' c''>2 g'4 | <f' a'>4.( c''8) c''8( a') | <e' g'>2 g'4 |
        <e' c''>2\mf e''8( c'') | <g' e''>2 <f' d''>4 | <f' a' c''>2.~ | <e' g' c''>2 r4""",
      mg=r"""
        r4 | c,8 g, e g c' g | c,8 g, e g bes g | f,8 c a c' a c | c,8 g, e g c' g |
        c,8 g, e g c' g | a,8 e a c' d c' | g,8 d b d' b d | g,8 d f b d' b |
        c8 g c' e' c' g | c,8 g, e g bes g | f,8 c a c' a c | c,8 g, e g e g, |
        a,8 e a c' a e | g,8 e c' e g, f | c,8 c f a c' a | <c, g, c>2 r4"""),
    # Concert : la dernière phrase en prélude, le cantique en accords sur de grands arpèges,
    # la reprise en octaves, puis un « amen » (fa, fa mineur, do) qui monte s'éteindre tout en haut
    10: dict(tempo=76, intro=9, pedale=True,
      md=r"""
        g'4\p | c''2 e''8( c'') | <g' e''>2 <f' d''>4 | <e' c''>2 g'4\mf |
        <e' g' c''>2 e''8( c'') | <g' c'' e''>2 <e' bes' d''>4 | <f' a' c''>2 <f' a'>4 | <e' g'>2 g'8 a' |
        <e' g' c''>2 e''8( c'') | <c'' e''>2 <fis' c'' d''>4 | <b' d'' g''>2.~\< | <b' d'' g''>2 e''8\! f'' |
        <g' c'' e'' g''>4.\f <e' e''>8 <g' g''> <e' e''> | <e' g' c''>2 <bes e' g'>4 | <c' f' a'>4. c''8 <f' a' c''> a' | <c' e' g'>2 <b d' g'>4 |
        <c' e' a' c''>2\mp e''8( c'') | <g' c'' e''>2 <f' b' d''>4 | <f' a' c''>2.~ | <e' g' c''>2 g'8\p c'' |
        <a' c'' f''>2. | <aes' c'' f''>2. | <g' c'' e''>2. | <e'' g'' c'''>2.\pp""",
      mg=r"""
        r4 | <e g>2. | <g, e>2 <g, f>4 | c,8 g, c e r4 |
        c,8 g, e g c' g | c,8 g, e g bes4 | f,8 c a c' a c | c,8 g, c e g e |
        c,8 g, e g c' g | a,8 e a c' d a | g,,8 d, g, b, d g | g,8 d f b d'4 |
        c,8 g, c e g c' | c,8 g, e g e,4 | f,,8 c, f, a, c f | c,8 g, c e <g,, g,>4 |
        a,,8 e, a, c e c | g,,8 g, c e g, f | c,8 c f a c' a | c,8 g, c e g4 |
        <f,, f,>2. | <f,, f,>2. | c,8 g, c e g c' | <c, g, c>2."""),
  },
)
