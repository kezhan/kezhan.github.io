# Dodo, l'enfant do
CHANSON = dict(
  titre="Dodo, l'enfant do",
  dessin='😴',
  origine='fr',
  mesure='4/4',
  tempo=80,  # noires par minute
  debut=13,  # niveau 1 : la première phrase, jusqu'à « bien vite »
  melodie="""
    e'4 c'4 e'8 e'8 c'4 | d'8 e'8 f'8 e'8 d'8 g'8 e'8 c'8 | e'4 c'4 e'8 e'8 c'4 | d'8 e'8 f'8 e'8 d'8 g'8 c'4""",
  doigts="3 1 3 3 1 2 3 4 3 2 5 3 1 3 1 3 3 1 2 3 4 3 2 5 1",
  doigts_cinq="3 1 3 3 1 2 3 4 3 2 5 3 1 3 1 3 3 1 2 3 4 3 2 5 1",
  cinq_doigts="""
    e'4 c'4 e'8 e'8 c'4 | d'8 e'8 f'8 e'8 d'8 g'8 e'8 c'8 | e'4 c'4 e'8 e'8 c'4 | d'8 e'8 f'8 e'8 d'8 g'8 c'4""",
  accords="""
    C*4 | G7*3 C*1 | C*4 | G7*3 C*1""",
  paroles=dict(
    fr="""
        Do- do, l'en- fant do, | l'en- fant dor- mi- ra bien vi- te,
        do- do, l'en- fant do, | l'en- fant dor- mi- ra bien- tôt.""",
    en="""
        Sleep, sleep, ba- by, sleep, | ba- by soon will be a- sleep- ing,
        sleep, sleep, ba- by, sleep, | ba- by soon will be a- sleep.""",
    it="""
        Nan- na, bim- bo mio, | il bam- bi- no dor- me pre- sto,
        nan- na, bim- bo mio, | il bam- bi- no dor- mi- rà.""",
    lb="""
        Schlof, schlof, Kënn- chen, schlof, | d'Kënn- chen schléift e- lo ganz séi- er,
        schlof, schlof, Kënn- chen, schlof, | d'Kënn- chen schléift e- lo ge- schwënn.""",
    de="""
        Schlaf, schlaf, Kind- lein, schlaf, | Kind- lein schläft nun ganz ge- schwin- de,
        schlaf, schlaf, Kind- lein, schlaf, | Kind- lein schläft nun bald schon ein.""",
    zh="""
        睡 吧， 小 宝 宝， | 宝 宝 很 快 就 会 睡 着，
        睡 吧， 小 宝 宝， | 宝 宝 马 上 就 睡 着。""",
  ),
  niveaux={
    # La main gauche berce en croches, et une mesure de plus pour s'endormir
    8: dict(pedale=True,
      md=r"""
        e'4\p c'4 e'8 e'8 c'4 | d'8 e'8 f'8 e'8 d'8 g'8 e'8 c'8 | e'4 c'4 e'8 e'8 c'4 | d'8 e'8 f'8 e'8 d'8 g'8 c'4~ | c'1""",
      mg=r"""
        c8 g e g c g e g | b,8 g f g b, g c e | c8 g e g c g e g | b,8 g f g b, g c g | e8 g e g <c g>2"""),
    # Le chant une octave plus haut, en sixtes ; grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        <g' e''>4\p <e' c''>4 <g' e''>8 <g' e''>8 <e' c''>4 | <f' d''>8\< <g' e''> <a' f''> <g' e''>\! <f' d''>\> <b' g''> <g' e''> <e' c''>\! |
        <g' e''>4 <e' c''>4 <g' e''>8 <g' e''>8 <e' c''>4 | <f' d''>8 <g' e''> <a' f''> <g' e''> <f' d''> <b' g''> <e' g' c''>4~ | <e' g' c''>1""",
      mg=r"""
        c,8 g, c e g e c g, | g,,8 g, d f b f c g, |
        c,8 g, e g c' g e g, | g,,8 g, d f b f c,4 | g,8 c e g c'2"""),
    # Concert : une boîte à musique. Introduction, le thème en accords, une variation dans l'aigu, et l'enfant s'endort
    10: dict(tempo=72, intro=8, pedale=True,
      md=r"""
        r2 e'''4\p( c''') | e'''4( c''') <f' b' d''>2 |
        <e' g' e''>4\mp <e' c''>4 <g' c'' e''>8 <g' c'' e''>8 <e' g' c''>4 | <f' d''>8\< <g' e''> <a' f''> <g' e''>\! <f' b' d''>\> <b' d'' g''> <g' c'' e''> <e' g' c''>\! |
        <c'' e''>4 <a' c''>4 <c'' e''>8 <c'' e''>8 <a' c''>4 | <f' d''>8 <g' e''> <a' f''> <g' e''> <f' b' d''> <b' d'' g''> <e' g' c''>4 |
        \ottava #1 e'''16\p g'' c''' g'' c'''16 e'' g'' e'' e'''16 g'' e''' g'' c'''16 g'' e'' g'' | d'''16 b'' e''' b'' f''' b'' e''' b'' d'''16 b'' g''' b'' e'''16 g'' c''' g'' |
        e'''16 a'' c''' a'' c'''16 e'' a'' e'' e'''16 a'' e''' a'' c'''16 a'' e'' a'' | d'''16 a'' e''' a'' f''' a'' e''' a'' d'''16 b'' g''' b'' c'''4 |
        \ottava #0 <e'' g''>4\p( <c'' e''>4) <e' g'>4( <c' e'>4) | c'8\pp e' g' c'' e'' g'' c''' e''' | <e'' g'' c'''>1""",
      mg=r"""
        c8 g e' g c g e' g | c8 g e' g <g, f>2 |
        c,8 g, e g c' g e g, | g,,8 d, g, b, f d c g, |
        a,,8 e, a, c e c a, e, | d,8 a, d f g, d c,4 |
        c8 g e'4 c8 g e'4 | b,8 g f4 b,8 g c e |
        a,8 e c'4 a,8 e c'4 | d8 a f'4 g,8 f <c g>4 |
        c,8 g, e g c, g, e g | <c, g, c>1 | <c,, c,>1"""),
  },
)
