# Hot Cross Buns
CHANSON = dict(
  titre='Hot Cross Buns',
  dessin='🥐',
  origine='en',
  mesure='4/4',
  tempo=95,  # noires par minute
  debut=6,  # niveau 1 : les deux premiers « Hot cross buns! »
  melodie="""
    c'4 g4 c'2 | c'4 g4 c'2 | g'8 f'8 e'8 d'8 c'8 d'8 e'8 f'8 | g'4 g4 c'2 |
    e'8 e'8 e'8 e'8 e'4 d'4 | c'8 d'8 e'8 f'8 d'2 | g'8 f'8 e'8 d'8 c'8 d'8 e'8 f'8 | g'4 g4 c'2""",
  doigts="4 1 4 4 1 4 5 4 3 2 1 2 3 4 5 1 4 3 3 3 3 3 2 1 2 3 4 2 5 4 3 2 1 2 3 4 5 1 4",
  cinq_doigts="""
    c'4 g'4 c'2 | c'4 g'4 c'2 | g'8 f'8 e'8 d'8 c'8 d'8 e'8 f'8 | g'4 g'4 c'2 |
    e'8 e'8 e'8 e'8 e'4 d'4 | c'8 d'8 e'8 f'8 d'2 | g'8 f'8 e'8 d'8 c'8 d'8 e'8 f'8 | g'4 g'4 c'2""",
  accords="""
    C*4 | C*4 | C*2 C*2 | G*2 C*2 | C*3 G*1 | C*2 G7*2 | C*2 C*2 | G7*2 C*2""",
  paroles=dict(
    fr="""
        Pe- tits pains~! | Pe- tits pains~! | Un pour un sou, deux pour un sou, | pe- tits pains~!
        Pas de fil- le chez toi~? | Don- ne~à tes gar- çons~! | Un pour un sou, deux pour un sou, | pe- tits pains~!""",
    en="""
        Hot cross buns! | Hot cross buns! | One a pen- ny, two a pen- ny, | hot cross buns!
        If you have no daugh- ters, | give them to your sons. | One a pen- ny, two a pen- ny, | hot cross buns!""",
    it="""
        Cal- do pan~! | Cal- do pan~! | U- no~un sol- do, du- e~un sol- do, | cal- do pan~!
        Se non hai fi- glio- le, | dal- lo~ai fi- gli tuoi. | U- no~un sol- do, du- e~un sol- do, | cal- do pan~!""",
    lb="""
        Waar- me Weck~! | Waar- me Weck~! | Ee fir ee Su, zwee fir ee Su, | waar- me Weck~!
        Hues du keng Duech- te- ren, | gëff se den- gem Jong. | Ee fir ee Su, zwee fir ee Su, | waar- me Weck~!""",
    de="""
        Hei- ßes Brot~! | Hei- ßes Brot~! | Eins ein Pfen- nig, zwei ein Pfen- nig, | hei- ßes Brot~!
        Hast du kei- ne Töch- ter, | gib's den Söh- nen dann~! | Eins ein Pfen- nig, zwei ein Pfen- nig, | hei- ßes Brot~!""",
    zh="""
        热 面 包！ | 热 面 包！ | 一 个 一 分， 两 个 一 分， | 热 面 包！
        要 是 没 有 女 儿， | 就 给 儿 子 吃。 | 一 个 一 分， 两 个 一 分， | 热 面 包！""",
  ),
  niveaux={
    # La main gauche roule : le chant monte d'une octave pour laisser la place à la basse d'Alberti
    8: dict(pedale=True,
      md=r"""
        c''4\mf g'4 c''2 | c''4 g'4 c''2 | g''8\< f'' e'' d'' c'' d'' e'' f''\! | g''4\f g'4 c''2 |
        e''8\p e'' e'' e'' e''4 d''4 | c''8\< d'' e'' f'' d''2\! | g''8\f f'' e'' d'' c'' d'' e'' f'' | g''4 g'4 c''2""",
      mg=r"""
        c8 g e g c g e g | a,8 e c e a, e c e | c8 g e g c g e g | b,8 g d g c g e g |
        c8 g e g c g b, g | c8 g e g b, g f g | c8 g e g c g e g | b,8 g f g c g <c e g>4"""),
    # Grands arpèges : le chant doublé en tierces et en accords
    9: dict(pedale=True,
      md=r"""
        <e' c''>4\mf <e' g'>4 <e' g' c''>2 | <e' c''>4 <e' g'>4 <a' c''>2 | g''8\< f'' e'' d'' c'' d'' e'' f''\! | <b' d'' g''>4\f <d' f' g'>4 <e' g' c''>2 |
        <c'' e''>8\p <c'' e''> <c'' e''> <c'' e''> <c'' e''>4 <b' d''>4 | c''8\< d'' e'' f'' <f' b' d''>2\! | g''8\f f'' e'' d'' c'' d'' e'' f'' | <b' d'' g''>4 <d' f' g'>4 <e' g' c''>2""",
      mg=r"""
        c,8 g, e g c' g e g, | a,,8 e, c e a e c e, | c,8 g, e g c' g e c | g,,8 d, b, d c,8 g, e g |
        c,8 g, e g c' g g, d | c,8 g, e g g,,8 d, b, f | c,8 g, e g c' g e g, | g,,8 d, b, d <c, g, c>2"""),
    # Concert : le cri du marchand en introduction, le thème en accords, gammes en octaves et en mouvement contraire, vraie fin
    10: dict(tempo=100, intro=8, pedale=True,
      md=r"""
        <c'' e'' g'' c'''>4\f-> <g' b' d'' g''>4-> <c'' e'' g'' c'''>2-> | c'''8\mf g''16 e'' c''8 g'16 e' <d' f' g' b'>2\> |
        <c' e' g' c''>4\f\! <b d' g'>4 <c' e' g' c''>4 g'16\< c'' e'' g''\! | <e'' g'' c'''>4 <b' d'' g''>4 <f'' a'' c'''>2 |
        <g' g''>8 <f' f''> <e' e''> <d' d''> <c' c''> <d' d''> <e' e''> <f' f''> | <g' b' d'' g''>4-> <b d' g'>4 <c' e' g' c''>2 |
        <g' c'' e''>8-.\p <g' c'' e''>-. <g' c'' e''>-. <g' c'' e''>-. <g' c'' e''>4 <g' b' d''>4 | <e' c''>8\< <f' d''> <g' e''> <a' f''> <f' b' d''>4 g'16 b' d'' f''\! |
        g'16\ff g'' f' f'' e' e'' d' d'' c' c'' d' d'' e' e'' f' f'' | <g' b' d'' g''>4-> <b d' f' g'>4-> <c' e' g' c''>2-> |
        <e'' c'''>4\p <d'' g''>4 <e'' c'''>2 | g16\< b d' f' g' b' d'' f'' <b' d'' f'' g''>2\f\! | <c'' e'' g'' c'''>4-> <g' b' d'' g''>4-> <c' e' g' c''>2->""",
      mg=r"""
        <c, c>4-> <g,, g,>4-> <c, c>2-> | <c g>2 <g,, g,>2 |
        <c, c>4 <g,, g,>4 c,16 g, c e g e c g, | <a,, a,>4 <e, e>4 f,16 c f a c' a f c |
        c8 d e f g f e d | <g,, g,>4 <d, g, b,>4 c,16 g, c e g e c g, |
        c8 <e g> g, <e g> c8 <e g> g,8 <d f> | c8 <e g> e8 <g c'> <g,, g,>4 g,16 b, d f |
        <c, c>4 <e, e>4 <f, f>4 <d, d>4 | <g,, g,>4-> <g,, g,>4-> <c, c>2-> |
        c8 g e' g c8 g e' g | <g,, g,>1 | <c, c>4-> <g,, g,>4-> <c,, c,>2->"""),
  },
)
