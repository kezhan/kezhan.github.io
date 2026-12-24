# Ainsi font, font, font
CHANSON = dict(
  titre='Ainsi font, font, font',
  dessin='👐',
  origine='fr',
  mesure='2/4',
  levee=1,  # en noires
  tempo=100,  # noires par minute
  debut=13,  # niveau 1 : jusqu'à « marionnettes »
  melodie="""
    e'8 e'8 | c'4 e'4 | g'4 f'8 e'8 | f'8 d'8 c'8 b8 |
    c'8 g8 e'8 e'8 | c'4 e'4 | g'4 f'8 e'8 | f'8 d'8 c'8 b8 |
    c'4 r4""",
  doigts="3 3 1 3 5 4 3 4 3 2 1 2 1 3 3 1 3 5 4 3 4 3 2 1 2",
  cinq_doigts="""
    e'8 e'8 | c'4 e'4 | g'4 f'8 e'8 | f'8 d'8 c'8 d'8 |
    c'8 g'8 e'8 e'8 | c'4 e'4 | g'4 f'8 e'8 | f'8 d'8 c'8 d'8 |
    c'4 r4""",
  accords="""
    N*1 | C*2 | C*2 | G7*2 | C*2 | C*2 | C*2 | G7*2 |
    C*2""",
  paroles=dict(
    fr="""
        Ain- si | font, font, | font les pe- | ti- tes ma- rion- | net- tes, ain- si |
        font, font, | font trois p'tits | tours et puis s'en | vont.""",
    en="""
        This is | how they | play, all the | lit- tle pup- pets | danc- ing, this is |
        how they | play: three turns | round, then go a- | way.""",
    it="""
        Co- sì | fan, fan, | fan le mie | bel- le ma- rio- | net- te, co- sì |
        fan, fan, | fan: tre gi- | ret- ti~e van- no | via.""",
    lb="""
        Sou, sou | dan- zen | si, all déi | léif kleng Ma- rio- | net- ten, sou, sou |
        dan- zen | si, dräi- mol | ronn, da si se | fort.""",
    de="""
        So, so | tan- zen | sie, al- le | klei- nen Ma- rio- | net- ten, so, so |
        tan- zen | sie, drei- mal | rund, dann gehn sie | fort.""",
    zh="""
        这 样 | 转 呀 | 转， 小 小 | 的 木 偶 在 | 跳 舞， 这 样 |
        转 呀 | 转， 转 上 | 三 圈 就 走 | 了。""",
  ),
  niveaux={
    # la main gauche roule ; le chant monte d'une octave pour lui laisser la place
    8: dict(pedale=True,
      md=r"""
        e''8\mf e'' | c''4 e'' | g''4 f''8 e'' | f''8 d'' c'' b' |
        c''8 g' e'' e'' | c''4 e'' | g''4 f''8 e'' | f''8 d'' c'' b' |
        c''4 r4""",
      mg=r"""
        r4 | c8 g e g | c8 g e g | b,8 g f g |
        c8 g e g | c8 g e g | c8 g e g | b,8 g f g |
        <c e g>4 r4"""),
    # grands arpèges ; le chant doublé à la tierce ou à la sixte
    9: dict(pedale=True,
      md=r"""
        <c'' e''>8\mf <c'' e''> | <e' c''>4 <c'' e''> | <e'' g''>4 <d'' f''>8 <c'' e''> | <d'' f''>8 <b' d''> <a' c''> <g' b'> |
        <e' c''>8 <e' g'> <c'' e''> <c'' e''> | <e' c''>4 <c'' e''> | <e'' g''>4 <d'' f''>8 <c'' e''> | <d'' f''>8 <b' d''> <a' c''> <g' b'> |
        <e' g' c''>4 r4""",
      mg=r"""
        r4 | c,8 g, e c' | e,8 c g c' | g,8 f b d' |
        c,8 g, e c' | c,8 g, e c' | e,8 c g c' | g,8 f b d' |
        <c, g, c>4 r4"""),
    # Concert : une petite ouverture, la chanson en accords piqués sur une basse qui sautille,
    # puis une variation en doubles croches, et pour finir « trois p'tits tours et puis s'en vont »
    10: dict(tempo=100, intro=8,
      md=r"""
        g'8-.\mf g'-. | c''16 e'' g'' e'' c''' g'' e'' g'' | b'16 d'' g'' d'' b'' g'' d'' g'' | c''16\< e'' g'' c''' e'''8-. r8\! |
        <f' g' b'>4-> <c'' e''>8-.\mf <c'' e''>-. |
        <e' g' c''>4 <g' c'' e''> | <c'' e'' g''>4 <d'' f''>8 <c'' e''> | <b' d'' f''>8-. <g' b' d''>-. <a' c''>-. <g' b'>-. | <e' g' c''>8 g' <c'' e''>-. <c'' e''>-. |
        <e' g' c''>4 <g' c'' e''> | <c'' e'' g''>4 <d'' f''>8 <c'' e''> | <b' d'' f''>8-. <g' b' d''>-. <a' c''>-. <g' b'>-. | <e' g' c''>4 e''16\f g'' e'' g'' |
        c''16 e'' g'' e'' e'' g'' c''' g'' | g''16 c''' e''' c''' f'' a'' e'' g'' | f''16 g'' d'' f'' c'' d'' b' d'' | c''16 e'' g' c'' e'' g'' e'' g'' |
        c''16 e'' g'' e'' e'' g'' c''' g'' | g''16 c''' e''' c''' f'' a'' e'' g'' | f''16 g'' d'' f'' c'' d'' b' d'' | <e' g' c''>8-. r8 r4 |
        g''16\p c''' e''' c''' g''8-. r8 | g'16 c'' e'' c'' g'8-. r8 | g16 c' e' c' g8-. r8 | r8 <e'' g'' c'''>8-.\pp r4""",
      mg=r"""
        r4 | <c g>4 <e g c'> | <g, g>4 <d g b> | <c g>4 <c e g>8-. r8 |
        <g,, g,>4-> r4 |
        c8-. <e g>-. g,-. <e g>-. | c8-. <e g>-. g,-. <e g>-. | b,8-. <f g>-. g,-. <f g>-. | c8-. <e g>-. c4 |
        c8-. <e g>-. e-. <g c'>-. | e8-. <g c'>-. f-. <a c'>-. | g8-. <d' f'>-. g,-. <f g>-. | c8-. g,-. c,4 |
        c,8-. <g c' e'>-. g,-. <g c' e'>-. | e,8-. <g c' e'>-. f,-. <a c' f'>-. | g,8-. <g b f'>-. g,,-. <g b f'>-. | c,8-. <g c' e'>-. g,-. <g c' e'>-. |
        c,8-. <g c' e'>-. e,-. <g c' e'>-. | e,8-. <g c' e'>-. f,-. <a c' f'>-. | g,8-. <g b f'>-. g,,-. <g b f'>-. | <c, c>8-. r8 r4 |
        <e g c'>4 r4 | <c e g>4 r4 | <c, c>4 r4 | c,8-. r8 r4"""),
  },
)
