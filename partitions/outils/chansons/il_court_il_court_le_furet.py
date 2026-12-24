# Il court, il court, le furet
CHANSON = dict(
  titre='Il court, il court, le furet',
  dessin='🦦',
  origine='fr',
  mesure='2/4',
  tonalite='f \\major',
  levee=1.5,  # en noires
  tempo=100,  # noires par minute
  debut=14,  # niveau 1 : « … du bois, mesdam's »
  melodie="""
    c'8 f' g' | a'4 g'8 g' | d'4 f'8 e' | d'8 c' d' e' | f'8 c'8 f' g' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 c' d' e' | f'8 a'8 a' a' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 c' d' e' | f'8 a'8 a' a' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 c' d' e' | f'8 c'8 f' g' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 c' d' e' | f'8 c'8 f' g' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 c' d' e' | f'4 r4""",
  doigts="1 3 4 5 4 4 2 4 3 2 1 2 3 4 1 3 4 5 4 4 2 4 3 2 1 2 3 4 5 5 5 5 4 4 2 4 3 2 1 2 3 4 5 5 5 5 4 4 2 4 3 2 1 2 3 4 1 3 4 5 4 4 2 4 3 2 1 2 3 4 1 3 4 5 4 4 2 4 3 2 1 2 3 4",
  # cinq doigts posés de ré à la : le do grave est replié sur le ré
  cinq_doigts="""
    d'8 f' g' | a'4 g'8 g' | d'4 f'8 e' | d'8 d' d' e' | f'8 d'8 f' g' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 d' d' e' | f'8 a'8 a' a' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 d' d' e' | f'8 a'8 a' a' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 d' d' e' | f'8 d'8 f' g' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 d' d' e' | f'8 d'8 f' g' |
    a'4 g'8 g' | d'4 f'8 e' | d'8 d' d' e' | f'4 r4""",
  accords="""
    N*1.5 | F*2 | C7*2 | C7*2 | F*2 |
    F*2 | C7*2 | C7*2 | F*2 |
    F*2 | C7*2 | C7*2 | F*2 |
    F*2 | C7*2 | C7*2 | F*2 |
    F*2 | C7*2 | C7*2 | F*2 |
    F*2 | C7*2 | C7*2 | F*2""",
  paroles=dict(
    fr="""
        Il court, il | court, le fu- | ret, le fu- | ret du bois, mes- | dam's,
        il court, il | court, le fu- | ret, le fu- | ret du bois jo- | li.
        Il a pas- | sé par i- | ci, le fu- | ret du bois, mes- | dam's,
        il a pas- | sé par i- | ci, le fu- | ret du bois jo- | li.
        Il court, il | court, le fu- | ret, le fu- | ret du bois, mes- | dam's,
        il court, il | court, le fu- | ret, le fu- | ret du bois jo- | li.""",
    en="""
        He runs, he | runs, there he | goes, fer- ret | from the woods, my | dears,
        he runs, he | runs, there he | goes, fer- ret | from the pret- ty | wood.
        He passed by | here, on his | way, fer- ret | from the woods, my | dears,
        he passed by | here, on his | way, fer- ret | from the pret- ty | wood.
        He runs, he | runs, there he | goes, fer- ret | from the woods, my | dears,
        he runs, he | runs, there he | goes, fer- ret | from the pret- ty | wood.""",
    it="""
        E cor- re, | cor- re di | qua il fu- | ret- to, guar- da~un | po',
        e cor- re, | cor- re di | là, che nel | bo- sco se ne | va.
        Di qui pas- | sò po- co | fa il fu- | ret- to, guar- da~un | po',
        di qui pas- | sò po- co | fa, che nel | bo- sco se ne | va.
        E cor- re, | cor- re di | qua il fu- | ret- to, guar- da~un | po',
        e cor- re, | cor- re di | là, che nel | bo- sco se ne | va.""",
    lb="""
        Et leeft, et | leeft, kuckt mol | do, d'Frett- chen | aus dem Bësch, Dir | Leit,
        et leeft, et | leeft, kuckt mol | do, d'Frett- chen | aus dem schéi- ne | Bësch.
        Et ass grad | hei laanscht- ge- | laf, d'Frett- chen | aus dem Bësch, Dir | Leit,
        et ass grad | hei laanscht- ge- | laf, d'Frett- chen | aus dem schéi- ne | Bësch.
        Et leeft, et | leeft, kuckt mol | do, d'Frett- chen | aus dem Bësch, Dir | Leit,
        et leeft, et | leeft, kuckt mol | do, d'Frett- chen | aus dem schéi- ne | Bësch.""",
    de="""
        Es läuft, es | läuft, schaut nur | hin, Frett- chen | aus dem Wald, ihr | Frau'n,
        es läuft, es | läuft, schaut nur | hin, Frett- chen | aus dem schö- nen | Wald.
        Es lief hier | e- ben vor- | bei, Frett- chen | aus dem Wald, ihr | Frau'n,
        es lief hier | e- ben vor- | bei, Frett- chen | aus dem schö- nen | Wald.
        Es läuft, es | läuft, schaut nur | hin, Frett- chen | aus dem Wald, ihr | Frau'n,
        es läuft, es | läuft, schaut nur | hin, Frett- chen | aus dem schö- nen | Wald.""",
    zh="""
        跑 呀 跑 | 呀 小 雪 | 貂， 林 中 | 雪 貂 真 灵 | 巧，
        跑 呀 跑 | 呀 小 雪 | 貂， 美 丽 | 森 林 里 的 | 貂。
        它 刚 从 | 这 儿 跑 | 过， 林 中 | 雪 貂 真 灵 | 巧，
        它 刚 从 | 这 儿 跑 | 过， 美 丽 | 森 林 里 的 | 貂。
        跑 呀 跑 | 呀 小 雪 | 貂， 林 中 | 雪 貂 真 灵 | 巧，
        跑 呀 跑 | 呀 小 雪 | 貂， 美 丽 | 森 林 里 的 | 貂。""",
  ),
  niveaux={
    # Deux notes à gauche : toujours les deux mêmes quintes
    5: dict(mg=r"""
        r4 r8 | <f, c>2 | <c g>2 | <c g>2 | <f, c>2 |
        <f, c>2 | <c g>2 | <c g>2 | <f, c>2 |
        <f, c>2 | <c g>2 | <c g>2 | <f, c>2 |
        <f, c>2 | <c g>2 | <c g>2 | <f, c>2 |
        <f, c>2 | <c g>2 | <c g>2 | <f, c>2 |
        <f, c>2 | <c g>2 | <c g>2 | <f, c>2"""),
    # La main gauche roule : le chant une octave plus haut, basse d'Alberti
    8: dict(pedale=True,
      md=r"""
        c''8\mf f'' g'' | a''4 g''8 g'' | d''4 f''8 e'' | d''8 c'' d'' e'' | f''8 c''8 f'' g'' |
    a''4 g''8 g'' | d''4 f''8 e'' | d''8 c'' d'' e'' | f''8 a''8 a'' a'' |
    a''4 g''8 g'' | d''4 f''8 e'' | d''8 c'' d'' e'' | f''8 a''8 a'' a'' |
    a''4 g''8 g'' | d''4 f''8 e'' | d''8 c'' d'' e'' | f''8 c''8 f'' g'' |
    a''4 g''8 g'' | d''4 f''8 e'' | d''8 c'' d'' e'' | f''8 c''8 f'' g'' |
    a''4 g''8 g'' | d''4 f''8 e'' | d''8 c'' d'' e'' | f''4 r4""",
      mg=r"""
        r4 r8 | f8 c' a c' | g d' e c' | e c' bes c' | f c' a c' |
        f8 c' a c' | g d' e c' | e c' bes c' | f c' a c' |
        f8 c' a c' | g d' e c' | e c' bes c' | f c' a c' |
        f8 c' a c' | g d' e c' | e c' bes c' | f c' a c' |
        f8 c' a c' | g d' e c' | e c' bes c' | f c' a c' |
        f8 c' a c' | g d' e c' | e c' bes c' | f8 c f,4"""),
    # Grands arpèges : chant en haut, doublé sur les temps forts
    9: dict(pedale=True,
      md=r"""
        c''8\mf f'' g'' | <c'' a''>4 g''8 g'' | <bes' d''>4 f''8 e'' | d''8 c'' d'' e'' | <a' f''>8 c''8 f'' g'' |
        <c'' a''>4 g''8 g'' | <bes' d''>4 f''8 e'' | d''8 c'' d'' e'' | <a' f''>8 a''8 a'' a'' |
        <c'' a''>4 g''8 g'' | <bes' d''>4 f''8 e'' | d''8 c'' d'' e'' | <a' f''>8 a''8 a'' a'' |
        <c'' a''>4 g''8 g'' | <bes' d''>4 f''8 e'' | d''8 c'' d'' e'' | <a' f''>8 c''8 f'' g'' |
        <c'' a''>4 g''8 g'' | <bes' d''>4 f''8 e'' | d''8 c'' d'' e'' | <a' f''>8 c''8 f'' g'' |
        <c'' a''>4 g''8 g'' | <bes' d''>4 f''8 e'' | d''8 c'' d'' e'' | <a' c'' f''>4 r4""",
      mg=r"""
        r4 r8 | f,8 c f a | g, d c bes | c, g, e bes | f, c a c' |
        f,8 c f a | g, d c bes | c, g, e bes | f, c a c' |
        f,8 c f a | g, d c bes | c, g, e bes | f, c a c' |
        f,8 c f a | g, d c bes | c, g, e bes | f, c a c' |
        f,8 c f a | g, d c bes | c, g, e bes | f, c a c' |
        f,8 c f a | g, d c bes | c, g, e bes | f,8 c <f a>4"""),
    # Concert : le furet détale en doubles croches, pompe à gauche, couplet léger puis chant au ténor
    # sous une dentelle, reprise en octaves et accords, et il file dans la coda
    10: dict(tempo=100, intro=8, pedale=False,
      md=r"""
        r4 c''16\mf e'' |
        f''16 e'' f'' g'' a'' g'' f'' e'' | d''16 c'' d'' e'' f'' e'' d'' c'' | bes'16 a' bes' c'' d'' c'' bes' g' | <e' g' c''>8 c'8-. f'-. g'-. |
        <c' f' a'>4 g'8-. g'-. | d'4 f'8 e' | d'8-. c'-. d'-. e'-. | f'8 c''-. f''-. g''-. |
        <c'' f'' a''>4 g''8-. g''-. | <f' bes' d''>4 f''8 e'' | d''16 bes' c'' bes' d'' c'' e'' c'' | f''8 a''-.\p a''-. a''-. |
        a''4 g''8-. g''-. | d''4 f''8 e'' | d''8-. c''-. d''-. e''-. | f''8 r r4 |
        c'''16\p a'' f'' a'' c''' g'' e'' g'' | bes''16 g'' d'' g'' bes'' g'' e'' g'' | bes''16\< g'' e'' g'' bes'' g'' e'' c'' | r8\! <c' c''>8\f <f' f''> <g' g''> |
        <a' c'' f'' a''>4 <g' g''>8 <g' g''> | <d' g' bes' d''>4 <f' f''>8 <e' e''> | <d' d''>8 <c' c''> <d' d''> <e' e''> | <f' a' c'' f''>8 <c' c''> <f' f''> <g' g''> |
        <a' c'' f'' a''>4 <g' g''>8 <g' g''> | <d' g' bes' d''>4 <f' f''>8 <e' e''> | <d' d''>8 <c' c''> <d' d''> <e' e''> | <f' a' c'' f''>4 r8 c''16\p e'' |
        f''16 e'' f'' g'' a'' g'' f'' e'' | d''16 c'' d'' e'' f'' e'' d'' c'' | a'16\< c'' f'' a'' c'''8-. r8 | <e' bes' c''>8->\f r8 <f' a' c'' f''>4""",
      mg=r"""
        r4 r8 |
        f8-. <a c'>-. f-. <a c'>-. | d8-. <f a>-. d-. <f a>-. | c8-. <g bes>-. c-. <g bes>-. | <c, c>8 r r4 |
        f,8 <c f a> c <c f a> | g,8 <d g bes> c <e g bes> | c8 <e g bes> c, <e g bes> | f,8 <c f a> a, c |
        f,8 <c f a> c <c f a> | g,8 <d g bes> c <e g bes> | c8 <e g bes> c, <e g bes> | f,8 <c f a> c r |
        f8-. <a c'>-. c-. <a c'>-. | g8-. <bes d'>-. c-. <bes e'>-. | c8-. <g bes>-. e-. <g bes>-. | f8 a\mf a a |
        a4 g8 g | d4 f8 e | d8 c d e | f8 c f,4 |
        <f,, f,>8 <c f a> <c, c> <c f a> | <g,, g,>8 <d g bes> <c, c> <e g bes> | <c, c>8 <e g bes> <e, e> <g bes c'> | <f,, f,>8 <c f a> <a,, a,> <c, c> |
        <f,, f,>8 <c f a> <c, c> <c f a> | <g,, g,>8 <d g bes> <c, c> <e g bes> | <c, c>8 <e g bes> <e, e> <g bes c'> | <f,, f,>4 r4 |
        f8-. <a c'>-. f-. <a c'>-. | d8-. <f a>-. c-. <e bes>-. | f,16 c f a c'8-. r8 | <c, c>8-> r8 <f,, f,>4"""),
  },
)
