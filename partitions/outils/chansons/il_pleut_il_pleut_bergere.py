# Il pleut, il pleut, bergère
CHANSON = dict(
  titre='Il pleut, il pleut, bergère',
  dessin='🐑',
  origine='fr',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=90,  # noires par minute
  debut=13,  # niveau 1 : jusqu'à « presse tes blancs moutons »
  melodie="""
    e'8 | g'4 e'8 g'4 e'8 | c'4. g4 r8 | c'8 b8 c'8 d'4 d'8 |
    e'2. | e'8 d'8 e'8 f'4 f'8 | g'4. e'4 r8 | g'8 a'8 g'8 f'4 e'8 |
    e'4. d'4 r8 | d'8 e'8 d'8 f'4 f'8 | e'4. g'4 r8 | f'8 e'8 d'8 e'4 c'8 |
    e'4. d'4 e'8 | g'4 e'8 g'4 e'8 | f'4. a'4. | g'8 a'8 g'8 d'4 e'8 |
    c'4. r4.""",
  doigts="3 5 3 5 3 1 1 2 1 2 3 3 4 3 2 3 4 4 5 3 4 5 4 3 2 2 1 1 2 1 3 3 2 4 4 3 2 3 1 3 2 2 4 2 4 2 3 5 4 5 4 2 3 1",
  # tout sous cinq doigts, do-sol : le sol et le si graves deviennent do, le la aigu devient sol
  cinq_doigts="""
    e'8 | g'4 e'8 g'4 e'8 | c'4. c'4 r8 | c'8 c'8 c'8 d'4 d'8 |
    e'2. | e'8 d'8 e'8 f'4 f'8 | g'4. e'4 r8 | g'8 g'8 g'8 f'4 e'8 |
    e'4. d'4 r8 | d'8 e'8 d'8 f'4 f'8 | e'4. g'4 r8 | f'8 e'8 d'8 e'4 c'8 |
    e'4. d'4 e'8 | g'4 e'8 g'4 e'8 | f'4. g'4. | g'8 g'8 g'8 d'4 e'8 |
    c'4. r4.""",
  accords="""
    N*0.5 | C*3 | C*3 | C*1.5 G7*1.5 | C*3 | C*1.5 G7*1.5 | C*3 | C*1.5 F*1.5 |
    G*3 | G7*3 | C*3 | G7*1.5 C*1.5 | G*3 | C*3 | F*3 | C/G*1.5 G7*1.5 |
    C*3""",
  paroles=dict(
    fr="""
        Il pleut, il pleut, ber- gè- re, | pres- se tes blancs mou- tons~;
        al- lons sous ma chau- miè- re, | ber- gè- re, vite, al- lons~: _
        j'en- tends sur le feuil- la- ge | l'eau qui tombe à grand bruit~; _
        voi- ci, voi- ci l'o- ra- ge, | voi- là l'é- clair qui luit.""",
    en="""
        The rain, the rain is fall- ing, | hur- ry your white sheep home;
        come to my lit- tle cot- tage, | shep- herd- ess, quick- ly come! _
        Hark, on the leaves a- bove us | loud- ly the rain- drops crash; _
        the storm, the storm is com- ing, | see how the light- nings flash!""",
    it="""
        Già pio- ve, pa- sto- rel- la, | chia- ma~il tuo greg- ge, su~!
        Vie- ni~al- la mia ca- pan- na, | sen- za tar- da- re più~! _
        Sen- to già sul- le fo- glie | l'ac- qua che scro- scia giù~; _
        il tuo- no,~il tuo- no rom- ba, | guar- da~il ba- len las- sù~!""",
    lb="""
        Et reent, et reent, léif Hier- tin, | dreif deng wäiss Schof e- ran~;
        séi- er bei mech an d'Hütt- chen, | Hier- tin, komm, maach vi- run~! _
        Lau- schter, wéi op de Blie- der | d'Waas- ser sou haart do fält~; _
        do kënnt, do kënnt d'Ge- wit- ter, | Blëtz iw- wer Bësch a Feld~!""",
    de="""
        Es reg- net, lie- be Hir- tin, | treib dei- ne Scha- fe heim~;
        komm nur in mei- ne Hüt- te, | Hir- tin, komm schnell he- rein~! _
        Hörst du, wie auf die Blät- ter | laut nun der Re- gen fällt~? _
        Es naht, es naht Ge- wit- ter, | Blitz zuckt hell ü- bers Feld~!""",
    zh="""
        下 雨 了， 牧 羊 姑 娘， | 快 赶 白 羊 回 家；
        快 到 我 的 小 屋 来， | 姑 娘 快 快 进 来。 _
        听 那 树 叶 沙 沙 响， | 大 雨 哗 哗 落 下； _
        暴 风 雨 就 要 来 到， | 看 那 闪 电 发 光。""",
  ),
  niveaux={
    # La main gauche roule, sans bouger la main
    8: dict(pedale=True,
      md=r"""
        e'8\mp | g'4 e'8 g'4 e'8 | c'4. g4 r8 | c'8 b8 c'8 d'4 d'8 |
        e'2. | e'8 d'8 e'8 f'4 f'8 | g'4. e'4 r8 | g'8 a'8 g'8 f'4 e'8 |
        e'4. d'4 r8 | d'8 e'8 d'8 f'4 f'8 | e'4. g'4 r8 | f'8 e'8 d'8 e'4 c'8 |
        e'4. d'4 e'8 | g'4 e'8 g'4 e'8 | f'4. a'4. | g'8 a'8 g'8 d'4 e'8 |
        c'4. r4.""",
      mg=r"""
        r8 | c8 e g c e g | c8 e g c e c | c8 e g b,8 d g |
        c8 e g c e g | c8 e g b,8 d g | c8 e g c e g | c8 e g c8 f a |
        b,8 d g b, d g | b,8 f g b, f g | c8 e g c e g | b,8 f g c8 e g |
        b,8 d g b, d g | c8 e g c e g | c8 f a c f a | c8 e g b,8 f g |
        c8 e g c4."""),
    # Grands arpèges : le chant une octave plus haut, en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        e''8\mp | <e'' g''>4 <c'' e''>8 <e'' g''>4 <c'' e''>8 | <e' g' c''>4. <e' g'>4 r8 | <e' c''>8 <d' b'> <e' c''> <f' d''>4 <f' d''>8 |
        <g' c'' e''>2. | <c'' e''>8 <b' d''> <c'' e''> <d'' f''>4 <d'' f''>8 | <e'' g''>4. <c'' e''>4 r8 | <e'' g''>8 <f'' a''> <e'' g''> <a' c'' f''>4 <c'' e''>8 |
        <c'' e''>4. <b' d''>4 r8 | <b' d''>8 <c'' e''> <b' d''> <d'' f''>4 <d'' f''>8 | <c'' e''>4. <e'' g''>4 r8 | <d'' f''>8 <c'' e''> <b' d''> <g' e''>4 c''8 |
        <c'' e''>4. <b' d''>4 e''8 | <e'' g''>4 <c'' e''>8 <e'' g''>4 <c'' e''>8 | <a' c'' f''>4. <c'' f'' a''>4. | <e'' g''>8 <f'' a''> <e'' g''> <b' d''>4 e''8 |
        <e' g' c''>2.""",
      mg=r"""
        r8 | c,8 g, e g e g, | c,8 g, e g e g, | c,8 g, e g,8 d b |
        c,8 g, e g c' g | c,8 g, e g,8 f b | c,8 g, e g e g, | c,8 g, e f,8 c a |
        g,8 d b d' b d | g,8 f b d' b f | c,8 g, e g e g, | g,8 f b c,8 g, e |
        g,8 d b d' b d | c,8 g, e g e g, | f,8 c a c' a c | g,8 e c' g,8 f b |
        c,8 g, e g c'4"""),
    # Concert : des gouttes pour commencer, le chant qui chante sur de grands arpèges, le feuillage qui bruisse
    # en doubles croches, l'orage en octaves sur un grondement de basses, puis la pluie qui s'éloigne
    10: dict(intro=6, pedale=True,
      md=r"""
        r8 | g'''8-.\p e'''-. c'''-. g''-. e''-. c''-. | b''8-. g''-. f''-. d''-. b'-. e''\mp |
        g''4( e''8 g''4 e''8) | c''4.( g'4) r8 | c''8( b' c'' d''4 d''8) |
        e''2. | <c'' e''>8( <b' d''> <c'' e''> <d'' f''>4 <d'' f''>8) | <e'' g''>4.( <c'' e''>4) r8 | <e'' g''>8( <f'' a''> <e'' g''> <a' c'' f''>4 <c'' e''>8) |
        <c'' e''>4.( <b' d''>4) r8 | <b' d''>8\mf <c'' e''> <b' d''> <d'' f''>4 <d'' f''>8 | <c'' e''>4. <e'' g''>4 r8 | <d'' f''>8 <c'' e''> <b' d''> <g' e''>4 c''8 |
        <c'' e''>4.\< <b' d''>4 <e' e''>8\f | <g' c'' g''>4 <e' e''>8 <g' c'' g''>4 <e' e''>8 | <f' a' f''>4. <a' c'' a''>4. | <g' g''>8 <a' a''> <g' g''> <d' f' d''>4 <e' e''>8 |
        <c' e' g' c''>4.\> r4 e'''8-.\p | g'''8-. r e'''-. g'''-. r e'''-. | c'''8-. r r g''8-. r r | e''8-. r c''-. g'-. r r | <e' g' c''>2.\pp""",
      mg=r"""
        r8 | <c g>2. | <g, f>2. |
        c8 g e' c' e' g | c8 g e' c' g e | c8 g e' g,8 f b |
        c8 g e' g' e' c' | c8 g e' g,8 f b | c8 g e' c' g e | c8 g e' f,8 c a |
        g,8 d b d' b g | g,16 f b d' b f g, f b d' b f | c16 g c' e' c' g c g c' e' c' g | g,16 f b d' b f c g c' e' c' g |
        g,16 d g b g d g, d g b g d | c,16 g, c e c g, c, g, c e c g, | f,,16 c, f, a, f, c, f,, c, f, a, f, c, | g,,16 g, c e c g, g,,16 g, b, f b, g, |
        c,8 g, e c'4 r8 | <e g c'>2. | <f a c'>4. <e g c'>4. | <c g>2. | <c, c>2."""),
  },
)
