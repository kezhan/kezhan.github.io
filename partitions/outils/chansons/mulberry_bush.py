# Here we go round the mulberry bush
CHANSON = dict(
  titre='Here we go round the mulberry bush',
  dessin='🌿',
  origine='en',
  mesure='6/8',
  tempo=110,  # noires par minute
  debut=8,  # niveau 1 : « Here we go round the mulberry bush »
  melodie="""
    c'8 c'8 c'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'4 d'8 d'4 c'8 | b4 a8 g4. |
    c'8 c'8 c'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'4 d'8 g4 g8 | c'4. c'4.""",
  doigts="1 1 1 1 3 5 3 1 1 2 2 2 1 3 2 1 1 1 1 1 3 5 3 1 1 2 2 1 1 4 4",
  cinq_doigts="""
    c'8 c'8 c'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'4 d'8 d'4 c'8 | d'4 c'8 d'4. |
    c'8 c'8 c'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'4 d'8 d'4 d'8 | c'4. c'4.""",
  accords="""
    C*3 | C*3 | G7*3 | G7*3 | C*3 | C*3 | G7*3 | C*3""",
  paroles=dict(
    en="""
        Here we go round the | mul- b'ry bush, the | mul- b'ry bush, the | mul- b'ry bush.
        Here we go round the | mul- b'ry bush, so | ear- ly in the | mor- ning.""",
    fr="""
        Tour- nons au- tour du | grand mû- rier, du | grand mû- rier, du | grand mû- rier.
        Tour- nons au- tour du | grand mû- rier, de | bon ma- tin, dès | l'au- be.""",
    it="""
        Tut- ti in gi- ro~al | gel- so~an- diam, al | gel- so~an- diam, al | gel- so~an- diam.
        Tut- ti in gi- ro~al | gel- so~an- diam, di | buon mat- ti- no, | pre- sto.""",
    lb="""
        Dan- ze mer ëm de | Maul- bier- bam, de | Maul- bier- bam, de | Maul- bier- bam.
        Dan- ze mer ëm de | Maul- bier- bam, sou | fréi, sou fréi de | Moi- en.""",
    de="""
        Tan- zen wir um den | Maul- beer- baum, den | Maul- beer- baum, den | Maul- beer- baum.
        Tan- zen wir um den | Maul- beer- baum, schon | früh am hel- len | Mor- gen.""",
    zh="""
        我 们 绕 着 桑 | 树 转 圈， 绕 | 着 桑 树， 绕 | 着 桑 树。
        我 们 绕 着 桑 | 树 转 圈， 在 | 这 清 新 的 | 早 晨。""",
  ),
  niveaux={
    # La main gauche roule : trois croches par temps, un peu d'harmonie en plus (la mineur, ré mineur)
    8: dict(pedale=True,
      md=r"""
        c'8\mf c' c' c'4 e'8 | g'4 e'8 c'4 c'8 | d'4 d'8 d'4 c'8 | b4 a8 g4. |
        c'8 c' c' c'4 e'8 | g'4 e'8 c'4 c'8 | d'4 d'8 g4 g8 | c'4. c'4.""",
      mg=r"""
        c8 e g c e g | c8 e g a, e g | d8 f a d f a | g,8 b, d g, b, d |
        c8 e g c e g | c8 e g a, e g | f,8 a, d g, b, d | c8 e g <c g>4."""),
    # Grands arpèges : le chant une octave plus haut, doublé à la tierce ou à la sixte
    9: dict(pedale=True,
      md=r"""
        <e' c''>8\mf c'' c'' <e' c''>4 e''8 | <e'' g''>4 e''8 <e' c''>4 c''8 | <f' d''>4 d''8 <f' d''>4 c''8 | <d' b'>4 a'8 <b g'>4. |
        <e' c''>8 c'' c'' <e' c''>4 e''8 | <e'' g''>4 e''8 <e' c''>4 c''8 | <f' d''>4 d''8 <b f' g'>4 g'8 | <e' g' c''>4. <e' g' c''>4.""",
      mg=r"""
        c,8 g, e g e g, | e,8 c g c' g c | d,8 a, f a f a, | g,,8 d, b, g b, d, |
        c,8 g, e g e g, | a,,8 e, c e c e, | f,8 a, d g,,8 d, b, | c,8 g, e <c g>4."""),
    # Concert : un appel de cor, la ronde en accords sur une basse qui danse, puis le chant passe à la main gauche
    # sous une boîte à musique, et tout finit en fanfare
    10: dict(tempo=110, intro=6, pedale=True,
      md=r"""
        g'8\p c'' e'' g''4 e''8 | f''8 d'' b' g'4. |
        <e' c''>8\f c'' c'' <e' g' c''>4 e''8 | <g' c'' g''>4 <e' e''>8 <e' g' c''>4 c''8 | <f' a' d''>4 d''8 <f' a' d''>4 c''8 | <d' g' b'>4 a'8 <b d' g'>4. |
        <e' c''>8 c'' c'' <e' g' c''>4 e''8 | <g' c'' g''>4 <e' e''>8 <f' a' c''>4 c''8 | <f' a' d''>4 d''8 <b f' g'>4 g'8 | <e' g' c''>4. <c'' e'' g'' c'''>4. |
        g'16\p c'' e'' c'' g' c'' g' c'' e'' c'' g' c'' | g'16 c'' e'' c'' g' c'' a' c'' e'' c'' a' c'' |
        f'16 a' d'' a' f' a' f' a' c'' a' f' a' | g'16 b' d'' b' g' b' f' b' d'' b' f' b' |
        g''16\< c''' e''' c''' g'' c''' g'' c''' e''' c''' g'' c''' | g''16 c''' e''' c''' g'' c''' a'' c''' f''' c''' a'' c''' |
        a''16 d''' f''' d''' a'' d''' g'' b'' d''' b'' f'' b''\! | <e'' g'' c'''>4.\f g'16 c'' e'' g'' c''' e''' |
        <c'' e'' g'' c'''>4 r8 <b' d'' f'' g''>4 r8 | <c'' e'' g'' c'''>2.""",
      mg=r"""
        <c g>4. <c g>4. | <g, f>4. <g, d>4 r8 |
        c,4 <e g c'>8 g,4 <e g c'>8 | e,4 <e g c'>8 a,4 <e a c'>8 | d,4 <f a c'>8 a,4 <f a c'>8 | g,4 <d g>8 g,,8 d, g, |
        c,4 <e g c'>8 g,4 <e g c'>8 | e,4 <e g c'>8 f,4 <f a c'>8 | f,4 <f a d'>8 g,4 <f g b>8 | c,8 g, c e g c' |
        c8 c c c4 e8 | g4 e8 c4 c8 | d4 d8 d4 c8 | b,4 a,8 g,4. |
        <c, c>8 <c, c> <c, c> <c, c>4 <e, e>8 | <g, g>4 <e, e>8 <c, c>4 <c, c>8 |
        <d, d>4 <d, d>8 <g,, g,>4 <g,, g,>8 | <c, c>4. c8 g, c, |
        <c, c>4 r8 <g,, g,>4 r8 | <c,, c,>2."""),
  },
)
