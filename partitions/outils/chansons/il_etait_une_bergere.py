# Il était une bergère
CHANSON = dict(
  titre='Il était une bergère',
  dessin='👩\u200d🌾',
  origine='fr',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=100,  # noires par minute
  debut=16,  # niveau 1 : jusqu'à « petit patapon »
  melodie="""
    g8 | c'4 d'8 e'4 d'8 | c'4. g4 g8 | a4 a8 g8 g8 g8 |
    a4 a8 g4 g8 | c'4 d'8 e'4 d'8 | c'4. g4 g'8 | e'4 c'8 d'4 b8 |
    c'4 c'8 c'4 g'8 | e'4 c'8 d'4 b8 | c'4. r4.""",
  doigts="1 2 3 4 3 2 1 1 2 2 1 1 1 2 2 1 1 2 3 4 3 2 1 5 4 2 3 1 2 2 2 5 4 2 3 1 2",
  # tout sous cinq doigts, do-sol : les sol, la et si graves sont repliés sur do et ré
  cinq_doigts="""
    c'8 | c'4 d'8 e'4 d'8 | c'4. c'4 c'8 | d'4 d'8 c'8 c'8 c'8 |
    d'4 d'8 c'4 c'8 | c'4 d'8 e'4 d'8 | c'4. c'4 g'8 | e'4 c'8 d'4 d'8 |
    c'4 c'8 c'4 g'8 | e'4 c'8 d'4 d'8 | c'4. r4.""",
  accords="""
    N*0.5 | C*3 | C*3 | F*1.5 C*1.5 | F*1.5 C*1.5 | C*3 | C*3 | C*1.5 G7*1.5 |
    C*3 | C*1.5 G7*1.5 | C*3""",
  paroles=dict(
    fr="""
        Il é- tait un' ber- gè- re, | et ron, ron, ron, pe- tit pa- ta- pon,
        il é- tait un' ber- gè- re, | qui gar- dait ses mou- tons, | ron, ron,
        qui gar- dait ses mou- tons.""",
    en="""
        A lit- tle shep- herd mai- den, | and ron, ron, ron, pe- tit pa- ta- pon,
        a lit- tle shep- herd mai- den | was watch- ing o'er her sheep, | ron, ron,
        was watch- ing o'er her sheep.""",
    it="""
        La bel- la pa- sto- rel- la, | e ron, ron, ron, pe- tit pa- ta- pon,
        la bel- la pa- sto- rel- la | ba- da- va~al greg- ge suo, | ron, ron,
        ba- da- va~al greg- ge suo.""",
    lb="""
        E léift klengt Schéi- fer- meed- chen, | a ron, ron, ron, pe- tit pa- ta- pon,
        e léift klengt Schéi- fer- meed- chen, | dat hitt seng Schof um Feld, | ron, ron,
        dat hitt seng Schof um Feld.""",
    de="""
        Ein jun- ges Schä- fer- mäd- chen, | und ron, ron, ron, pe- tit pa- ta- pon,
        ein jun- ges Schä- fer- mäd- chen, | das hü- tet' ih- re Schaf', | ron, ron,
        das hü- tet' ih- re Schaf'.""",
    zh="""
        从 前 有 个 牧 羊 女， | 咕 噜 噜 噜， 啪 嗒 啪 嗒 砰，
        从 前 有 个 牧 羊 女， | 放 着 她 的 小 羊， | 噜， 噜，
        放 着 她 的 小 羊。""",
  ),
  niveaux={
    # La main gauche roule, en restant sous le chant quand il descend
    8: dict(pedale=True,
      md=r"""
        g8\mf | c'4 d'8 e'4 d'8 | c'4. g4 g8 | a4 a8 g8 g8 g8 |
        a4 a8 g4 g8 | c'4 d'8 e'4 d'8 | c'4. g4 g'8 | e'4 c'8 d'4 b8 |
        c'4 c'8 c'4 g'8 | e'4 c'8 d'4 b8 | c'4. r4.""",
      mg=r"""
        r8 | c8 e g c e g | c8 e g e, g, c | f,8 a, c e, g, c |
        f,8 a, c e, g, c | c8 e g c e g | c8 e g e, g, c | c8 e g g, d f |
        c8 e g c e g | c8 e g g, d f | c8 g, e, c,4."""),
    # Grands arpèges : le chant monte d'une octave, doublé de tierces et de sixtes
    9: dict(pedale=True,
      md=r"""
        g'8\mf | <e' c''>4 d''8 <g' e''>4 d''8 | <e' g' c''>4. <c' e' g'>4 g'8 | <f' a'>4 <f' a'>8 <e' g'>8 <e' g'> <e' g'> |
        <f' a'>4 <f' a'>8 <e' g'>4 g'8 | <e' c''>4 d''8 <g' e''>4 d''8 | <e' g' c''>4. <c' e' g'>4 g''8 | <g' e''>4 c''8 <f' d''>4 b'8 |
        <e' c''>4 c''8 <e' c''>4 g''8 | <g' e''>4 c''8 <f' d''>4 b'8 | <e' g' c''>2.""",
      mg=r"""
        r8 | c,8 g, e g e g, | c,8 g, e g e g, | f,8 c a c,8 g, e |
        f,8 c a c,8 g, e | c,8 g, e g e g, | c,8 g, e g e g, | c,8 g, e g,8 d f |
        c,8 g, e g e g, | c,8 g, e g,8 d f | c,8 g, e c'4."""),
    # Concert : une musette pour commencer, le chant en octaves, puis une variation en boîte à musique
    # (le chant à la main gauche sous des doubles croches), le retour en octaves et un écho pour finir
    10: dict(intro=6, pedale=True,
      md=r"""
        g''8\p | e''4( c''8 d''4 b'8) | c''8( g' e' c'4) <g' g''>8\f |
        <c'' e'' c'''>4 <d'' d'''>8 <e'' g'' e'''>4 <d'' d'''>8 | <c'' e'' c'''>4. <g' c'' g''>4 <g' g''>8 |
        <a' c'' a''>4 <a' a''>8 <g' c'' g''>8 <g' g''> <g' g''> | <a' c'' a''>4 <a' a''>8 <g' c'' g''>4 <g' g''>8 |
        <c'' e'' c'''>4 <d'' d'''>8 <e'' g'' e'''>4 <d'' d'''>8 | <c'' e'' c'''>4. <g' c'' g''>4 <g'' g'''>8 |
        <e'' g'' e'''>4 <c'' c'''>8 <d'' f'' d'''>4 <b' b''>8 | <c'' e'' c'''>4 <c'' c'''>8 <c'' e'' c'''>4 <g'' g'''>8 |
        <e'' a'' e'''>4 <c'' c'''>8 <d'' f'' d'''>4 <b' b''>8 | <c'' e'' g'' c'''>4. r4. |
        e''16\p g'' c''' g'' e'' g'' e'' g'' c''' g'' e'' g'' | e''16 g'' c''' g'' e'' g'' e'' g'' c''' g'' e'' g'' |
        f''16 a'' c''' a'' f'' a'' e'' g'' c''' g'' e'' g'' | f''16 a'' c''' a'' f'' a'' e'' g'' c''' g'' e'' g'' |
        e''16 g'' c''' g'' e'' g'' e'' g'' c''' g'' e'' g'' | e''16 g'' c''' g'' e'' g'' e'' g'' c''' g'' e'' g'' |
        e''16 g'' c''' g'' e'' g'' d'' g'' b'' g'' d'' g'' | e''16\< g'' c''' g'' e'' g'' e'' g'' c''' g'' <g'' g'''>8\f |
        <e'' g'' e'''>4 <c'' c'''>8 <d'' f'' d'''>4 <b' b''>8 | <c'' e'' g'' c'''>4. r4 g''8\p |
        e''4( c''8 d''4 b'8) | c''16\< e'' g'' c''' e''' g''' c''''4.\! | <e' g' c''>2.\f""",
      mg=r"""
        r8 | <c g>2. | <c g>2. |
        c,8 g, e g c' g | c,8 g, e g e c |
        f,8 c a e,8 c g | f,8 c a e,8 c g |
        c,8 g, e g c' g | c,8 g, e g e c |
        c,8 g, e g,,8 g, f | c,8 g, e g c' g |
        a,8 e c' g,8 d f | c,8 g, e c'4 g8\mf |
        c'4 d'8 e'4 d'8 | c'4. g4 g8 |
        a4 a8 g8 g g | a4 a8 g4 g8 |
        c'4 d'8 e'4 d'8 | c'4. g4 g'8 |
        e'4 c'8 d'4 b8 | c'4 c'8 c'4 r8 |
        c,8 g, e g,,8 g, f | <c, c>4. r4. |
        <c g>4. <g, f>4. | <c, c>4. r4. | <c,, c,>2."""),
  },
)
