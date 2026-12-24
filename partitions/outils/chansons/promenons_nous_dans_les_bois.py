# Promenons-nous dans les bois
CHANSON = dict(
  titre='Promenons-nous dans les bois',
  dessin='🐺',
  origine='fr',
  mesure='2/4',
  levee=1,  # en noires
  tempo=90,  # noires par minute
  tonalite='f \\major',
  debut=13,  # niveau 1 : la première phrase, jusqu'à « n'y est pas »
  melodie="""
    a'8 a'8 | f'4 a'8 a'8 | f'4 a'8 a'8 | f'8 c'8 a'8 a'8 |
    f'4 f'8 f'8 | f'4 f'4 | g'4 f'8 f'8 | g'4 c''4 |
    f'4 f'8 f'8 | f'4 f'4 | g'4 f'8 f'8 | g'4 c''4 |
    f'4 c''8 c''8 | c''4 c''8 c''8 | c''4 c''8 c''8 | c''4 r4""",
  doigts="4 4 2 4 4 2 4 4 2 1 4 4 2 1 1 1 1 2 1 1 2 5 1 1 1 1 1 2 1 1 2 5 1 5 5 5 5 5 5 5 5 5",
  cinq_doigts="""
    a'8 a'8 | f'4 a'8 a'8 | f'4 a'8 a'8 | f'8 f'8 a'8 a'8 |
    f'4 f'8 f'8 | f'4 f'4 | g'4 f'8 f'8 | g'4 c''4 |
    f'4 f'8 f'8 | f'4 f'4 | g'4 f'8 f'8 | g'4 c''4 |
    f'4 c''8 c''8 | c''4 c''8 c''8 | c''4 c''8 c''8 | c''4 r4""",
  accords="""
    N*1 | F*2 | F*2 | F*2 | F*2 | F*2 | C7*2 | C7*2 |
    F*2 | F*2 | C7*2 | C7*2 | F*2 | F*2 | F*2 | F*2""",
  paroles=dict(
    fr="""
        Prom'- nons- nous dans les bois, | pen- dant que le loup n'y~est pas.
        Si le loup y~é- tait, | il nous man- ge- rait, | mais comme il n'y~est pas, | il nous man- g'ra pas.
        Loup, y~es- tu~? | En- tends- tu~? | Que fais- tu~?""",
    en="""
        Let us walk in the woods, | while the wolf is not a- round.
        If the wolf were near, | he'd eat us, I fear, | but since he's not near, | he won't eat us here.
        Wolf, you there? | Can you hear? | Do- ing what?""",
    it="""
        Nel bel bo- sco si va, | fin- ché~il lu- po qui non c'è.
        Se il lu- po c'è, | lui ci man- ge- rà, | ma se qui non c'è, | non ci man- ge- rà.
        Ci sei tu? | Sen- ti tu? | Che fai tu?""",
    lb="""
        Komm, mir ginn an de Bësch, | well de Wol- lef net do ass.
        Wier de Wol- lef do, | fries- se géif en eis, | mee en ass net do, | an e frësst eis net.
        Bass du do? | Héi- ers du? | Wat méchs du?""",
    de="""
        Kommt, wir geh'n in den Wald, | denn der Wolf ist ja nicht da.
        Wär der Wolf im Wald, | ja, er fräß uns bald, | doch er ist nicht da, | frisst uns nicht, hur- ra!
        Wolf, hal- lo! | Hörst du mich? | Was machst du?""",
    zh="""
        森 林 里 来 散 步， | 趁 着 大 灰 狼 不 在。
        如 果 狼 在 这， | 它 会 吃 我 们， | 可 是 它 不 在， | 吃 不 到 我 们。
        狼 在 吗？ | 听 见 吗？ | 干 什 么？""",
  ),
  niveaux={
    # Deux notes à gauche : la quinte reste en place (une seule note quand la main droite descend au do)
    5: dict(mg="r4 | <f c'>2 | <f c'>2 | f2 | <f c'>2 | <f c'>2 | <c g>2 | <c g>2 | <f c'>2 | <f c'>2 | <c g>2 | <c g>2 | <f c'>2 | <f c'>2 | <f c'>2 | <f c'>2"),
    # La main gauche roule sur place : fa-do-la-do, puis mi-do-si♭-do
    8: dict(pedale=True,
      md=r"""
        a'8\mf( a'8 | f'4) a'8( a'8 | f'4) a'8( a'8 | f'8 c'8 a'8 a'8 |
        f'4) f'8\p-. f'8-. | f'4-. f'4-. | g'4 f'8-. f'8-. | g'4( c''4 |
        f'4) f'8\mf-. f'8-. | f'4-. f'4-. | g'4 f'8-. f'8-. | g'4( c''4 |
        f'4) c''8\f c''8 | c''4 c''8\p c''8 | c''4 c''8\f c''8 | c''4 r4""",
      mg=r"""
        r4 | f8 c' a c' | f8 c' a c' | f8 a c' a |
        f8 c' a c' | f8 c' a c' | e8 c' bes c' | e8 c' bes c' |
        f8 c' a c' | f8 c' a c' | e8 c' bes c' | e8 c' bes c' |
        f8 c' a c' | f8 c' a c' | f8 c' a c' | <f a c'>4 r4"""),
    # Grands arpèges : le chant une octave plus haut, en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        <f'' a''>8\mf <f'' a''> | <a' c'' f''>4 <f'' a''>8 <f'' a''> | <a' c'' f''>4 <f'' a''>8 <f'' a''> | <a' f''>8 <a' c''> <f'' a''> <f'' a''> |
        <a' c'' f''>4 <a' f''>8\p <a' f''> | <a' f''>4 <a' f''> | <e'' g''>4 <d'' f''>8 <d'' f''> | <e'' g''>4 <e'' g'' c'''> |
        <a' c'' f''>4 <a' f''>8\mf <a' f''> | <a' f''>4 <a' f''> | <e'' g''>4 <d'' f''>8 <d'' f''> | <e'' g''>4 <e'' g'' c'''> |
        <a' c'' f''>4 <a'' c'''>8\f <a'' c'''> | <a'' c'''>4 <a' c''>8\p <a' c''> | <a' c''>4 <a'' c'''>8\f <a'' c'''> | <c'' f'' a'' c'''>4 r4""",
      mg=r"""
        r4 | f,8 c f a | f,8 c a c' | f,8 c f a |
        f,8 c a c' | f,8 c f a | c,8 g, e bes | c,8 g, e bes |
        f,8 c a c' | f,8 c f a | c,8 g, e bes | c,8 g, e bes |
        f,8 c a c' | f,8 c f a | f,8 c a c' | f,8 c <f a>4"""),
    # Concert : on appelle le loup de loin, la ronde part en octaves sur une basse qui saute, on marche sur la pointe
    # des pieds (« si le loup y était »), le loup grogne tout en bas à chaque appel ; la ronde revient sur un torrent
    # de doubles croches, un dernier appel chuchoté, et le loup bondit
    10: dict(intro=8, pedale=True,
      md=r"""
        r4 | c''8-.\p c''-. a'4-- | c''8-. c''-. a'4-- | bes'16\< a' g' a' bes' c'' d'' e''\! | <a' c'' f''>4\f <a' a''>8 <a' a''> |
        <f' a' f''>4 <a' a''>8 <a' a''> | <f' a' f''>4 <a' a''>8 <a' a''> | <f' f''>8 <c' c''> <a' a''> <a' a''> |
        <f' a' c'' f''>4 f'8-.\p f'-. | <a f'>4-. <a f'>-. | <bes e' g'>4 f'8-. f'-. | <bes e' g'>4 <e' g' c''> |
        <a c' f'>4 <f' f''>8\mf <f' f''> | <a' c'' f''>4 <a' c'' f''> | <bes' e'' g''>4 <f' f''>8 <f' f''> | <bes' e'' g''>4 <e'' g'' c'''> |
        <a' c'' f''>4 c'''8->\f c''' | c'''4 c''8\p c'' | c''4 c'''8\f c''' | c'''4 <a' a''>8\ff <a' a''> |
        <f' a' f''>4 <a' a''>8 <a' a''> | <f' a' f''>4 <a' a''>8 <a' a''> | <f' f''>8 <c' c''> <a' a''> <a' a''> | <f' a' c'' f''>4 r4 |
        c''8-.\pp c''-. a'4-- | r2 | f'16\< g' a' bes' c'' d'' e'' f''\! | <f'' a'' c''' f'''>4->\ff r4 | <f' a' c'' f''>2""",
      mg=r"""
        r4 | r4 <f, c>4 | r4 <d, a,>4 | <c, g,>4 <c, bes,>4 | <f, c f>4 r4 |
        f,8 <a c'> c <a c'> | f,8 <a c'> c <a c'> | f,8 <f a> c <f a> |
        <f, c f>4 r4 | f,8-. r c-. r | e,8-. r c-. r | c,8-. r c-. bes,-. |
        f,8 c <f a>4 | f,8 <a c'> c <a c'> | c,8 <g bes e'> g, <g bes e'> | c,8 <g bes e'> c <g bes> |
        f,8 c <f a c'>4 | r8 des,16->( c,) r4 | r8 des,16->( c,) r4 | r8 <des,, des,>16->( <c,, c,>) r4 |
        f,16 c f a c' a f c | f,16 c f a c' a f c | f,16 c f a c' a f c | <f, c f>4 r4 |
        r2 | r8 des,16( c,) des,16( c,) r8 | <c,, c,>2 | <f,, f,>4-> r4 | <f, c f>2"""),
  },
)
