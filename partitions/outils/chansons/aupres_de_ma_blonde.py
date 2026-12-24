# Auprès de ma blonde
CHANSON = dict(
  titre='Auprès de ma blonde',
  dessin='🌷',
  origine='fr',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=132,  # noires par minute
  debut=13,  # niveau 1 : la première phrase, jusqu'à « fleuris »
  melodie="""
    e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 a'4 a'8 |
    g'4. r4 e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 a'4 a'8 |
    g'4. r4 g'8 | a'4 a'8 a'4 e'8 | f'4. f'4 f'8 | g'4 g'8 g'4 d'8 |
    e'4. r4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
    c'4 a8 g4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
    c'4. r4.""",
  doigts="3 3 4 3 2 1 1 1 4 4 5 5 4 3 3 4 3 2 1 1 1 4 4 5 5 4 4 5 5 5 2 3 3 3 4 4 4 1 2 1 2 3 4 3 5 2 4 3 2 4 2 1 1 2 3 4 3 5 2 4 3 2 1",
  cinq_doigts="""
    e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 f'4 f'8 |
    g'4. r4 e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 f'4 f'8 |
    g'4. r4 g'8 | g'4 g'8 g'4 e'8 | f'4. f'4 f'8 | g'4 g'8 g'4 d'8 |
    e'4. r4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
    c'4 e'8 d'4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
    c'4. r4.""",
  accords="""
    N*0.5 | C*3 | C*3 | C*1.5 F*1.5 | C*3 | C*3 | C*3 | C*1.5 F*1.5 |
    C*3 | Am*3 | F*3 | G*3 | C*1.5 G7*1.5 | C*3 | C*3 | G7*3 |
    C*1.5 G7*1.5 | C*3 | C*3 | G7*3 | C*3""",
  paroles=dict(
    fr="""
        Dans les jar- dins d'mon pè- re, les li- las sont fleu- ris.
        Dans les jar- dins d'mon pè- re, les li- las sont fleu- ris.
        Tous les oi- seaux du mon- de vien- nent y fair' leurs nids.
        Au- près de ma blon- de, qu'il fait bon, fait bon, fait bon.
        Au- près de ma blon- de, qu'il fait bon dor- mir~!""",
    en="""
        With- in my fa- ther's gar- den the li- lacs are in bloom.
        With- in my fa- ther's gar- den the li- lacs are in bloom.
        The birds from all the wide world come there to build their nests.
        Here be- side my fair one, oh, how good, how good, how good.
        Here be- side my fair one, oh, how good to sleep!""",
    it="""
        Nel bel giar- din del pa- dre fio- ri- sco- no~i lil- là.
        Nel bel giar- din del pa- dre fio- ri- sco- no~i lil- là.
        Gli~uc- cel- li d'o- gni ter- ra là fan- no~il ni- do lor.
        Pres- so la mia bion- da, co- m'è bel- lo, bel- lo star.
        Pres- so la mia bion- da, co- m'è bel dor- mir!""",
    lb="""
        Am Gaart vu men- gem Pap- pa, do bléit de Flid- der schonn.
        Am Gaart vu men- gem Pap- pa, do bléit de Flid- der schonn.
        Vun iw- wer- all all d'Vul- len, déi bau- en do hiert Nascht.
        No bei men- ger Blon- der ass et schéin, sou schéin, sou schéin.
        No bei men- ger Blon- der schléift et sech sou gutt!""",
    de="""
        In mei- nes Va- ters Gar- ten, da blüht der Flie- der schon.
        In mei- nes Va- ters Gar- ten, da blüht der Flie- der schon.
        Die Vö- gel al- ler Län- der, sie bau- en dort ihr Nest.
        Nah bei mei- ner Blon- den ist es schön, so schön, so schön.
        Nah bei mei- ner Blon- den schläft es sich so gut!""",
    zh="""
        在 我 爸 爸 的 花 园， 丁 香 花 儿 开 了。
        在 我 爸 爸 的 花 园， 丁 香 花 儿 开 了。
        世 界 上 所 有 小 鸟， 都 来 这 里 做 窝。
        在 心 上 人 身 旁， 多 么 好 呀 多 么 好。
        在 心 上 人 身 旁， 睡 得 多 么 香！""",
  ),
  niveaux={
    # Boum-tchac : celui que fabrique le graveur, avec une vraie fin
    7: dict(
      mg=r"""
        r8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 f,4 <c f a>8 |
        c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 f,4 <c f a>8 |
        c,4 <c e g>8 g,4 <c e g>8 | a,4 <c e a>8 e,4 <c e a>8 | f,4 <c f a>8 c,4 <c f a>8 | g,4 <b, d g>8 d,4 <b, d g>8 |
        c,4 <c e g>8 g,4 <b, f g>8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 g,4 <c e g>8 | g,4 <b, f g>8 d,4 <b, f g>8 |
        c,4 <c e g>8 g,4 <g, b, f>8 | c,4 <g, c e>8 g,4 <g, c e>8 | c,4 <g, c e>8 g,4 <g, c e>8 | g,4 <g, b, f>8 d,4 <g, b, f>8 |
        c,4 <g, c e>8 <c, g, c>4."""),
    # La main gauche roule : trois croches par temps
    8: dict(pedale=True,
      doigts="3 3 4 3 2 1 1 1 4 4 5 5 4 3 3 4 3 2 1 1 1 4 4 5 5 4 4 5 5 5 2 3 3 3 4 4 4 1 2 1 2 3 4 3 5 2 4 3 2 4 2 1 1 2 3 4 3 5 2 4 3 2 1",
      md=r"""
        e'8\mf | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 a'4 a'8 |
        g'4. r4 e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 a'4 a'8 |
        g'4. r4 g'8\p | a'4 a'8 a'4 e'8 | f'4. f'4 f'8 | g'4\< g'8 g'4 d'8 |
        e'4. r4.\! | c'4.\f d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
        c'4 a8 g4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
        c'4. r4.""",
      mg=r"""
        r8 | c8 e g c e g | c8 e g c e g | c8 e g c f a |
        c8 e g c e g | c8 e g c e g | c8 e g c e g | c8 e g c f a |
        c8 e g c e g | a,8 c e a, c e | a,8 c f a, c f | b,8 d g b, d g |
        c8 e g b, d g | c8 e g c e g | e8 g c' e g c' | d8 f b d f b |
        c8 e g b, d f | c8 e g c e g | e8 g c' e g c' | d8 f b d f b |
        c8 e g <c g>4."""),
    # Grands arpèges : le chant une octave plus haut, doublé en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        e''8\mf | <c'' e''>4 f''8 <c'' e''>4 d''8 | <e' c''>4. <e' c''>4 c''8 | <e'' g''>4 g''8 <f'' a''>4 a''8 |
        <e'' g''>4. r4 e''8 | <c'' e''>4 f''8 <c'' e''>4 d''8 | <e' c''>4. <e' c''>4 c''8 | <e'' g''>4 g''8 <f'' a''>4 a''8 |
        <e'' g''>4. r4 g''8\p | <c'' a''>4 a''8 <c'' a''>4 e''8 | <a' f''>4. <a' f''>4 f''8 | <b' g''>4\< g''8 <b' g''>4 d''8 |
        <g' c'' e''>4. r4.\! | <e' c''>4.\f d''8 e''8 f''8 | <c'' e''>4. <e'' g''>4. | <f' b' d''>4 f''8 e''4 d''8 |
        <e' c''>4 a'8 <b g'>4. | <e' c''>4. d''8 e''8 f''8 | <c'' e''>4. <e'' g''>4. | <f' b' d''>4 f''8 e''4 d''8 |
        <e' g' c''>4. r4.""",
      mg=r"""
        r8 | c,8 g, e g e g, | c,8 g, e g e g, | c,8 g, e f, c a |
        c,8 g, e g c' g | c,8 g, e g e g, | c,8 g, e g e g, | c,8 g, e f, c a |
        c,8 g, e g c' g | a,,8 e, c e c e, | f,8 c a c' a c | g,8 d b d' b d |
        c,8 g, e g,,8 d, b, | c,8 g, e g e g, | c,8 g, e g c' g | g,,8 d, b, f b, d, |
        c,8 g, e g,,8 d, b, | c,8 g, e g e g, | c,8 g, e g c' g | g,,8 d, b, f b, d, |
        c,8 g, e <c g c'>4."""),
    # Concert : un appel de tambour, le couplet en marche puis en octaves, les oiseaux tout doux,
    # le refrain en accords puis une octave plus haut sur des doubles croches, et une vraie fin
    10: dict(intro=6, pedale=True,
      md=r"""
        r8 | <e' c''>4.\f <f' d''>8 <g' e''>8 <a' f''>8 | <b' d'' g''>4. r4 e''8\mf |
        <c'' e''>4 f''8 <c'' e''>4 d''8 | <e' g' c''>4. <e' g' c''>4 c''8 | <e'' g''>4 g''8 <f'' a''>4 a''8 | <e'' g''>4. r4 e''8\f |
        <e' g' c'' e''>4 <f' f''>8 <e' g' c'' e''>4 <d' d''>8 | <c' e' g' c''>4. <c' e' g' c''>4 <c' c''>8 | <g' c'' e'' g''>4 <g' g''>8 <a' c'' f'' a''>4 <a' a''>8 | <g' c'' e'' g''>4. r4 g''8\p |
        <c'' a''>4 a''8 <c'' a''>4 e''8 | <a' f''>4. <a' f''>4 f''8 | <b' g''>4\< g''8 <b' g''>4 d''8 | <g' c'' e''>4. g''16 f'' e'' d'' c'' b'\! |
        <e' g' c''>4.\f <f' d''>8 <g' e''>8 <a' f''>8 | <g' c'' e''>4. <c'' e'' g''>4. | <f' b' d''>4 f''8 <g' b' e''>4 d''8 | <e' g' c''>4 a'8 <b d' g'>4.\break |
        \ottava #1 <c'' e'' g'' c'''>4.\ff <d'' d'''>8 <e'' e'''>8 <f'' f'''>8 | <e'' g'' c''' e'''>4. <g'' c''' e''' g'''>4. | <d'' f'' b'' d'''>4 <f'' f'''>8 <e'' g'' e'''>4 <d'' d'''>8 | <c'' e'' g'' c'''>4. \ottava #0 g'16 a' b' c'' d'' e'' |
        <f' b' d'' f''>4 f''8 <g' b' e''>4 <f' b' d''>8 | <e' g' c''>4. <g' c'' e'' g''>4. | <c'' e'' g'' c'''>2.""",
      mg=r"""
        g,8 | c4 g,8 c4 g,8 | <g, d g>4. r4 r8 |
        c4 <e g>8-. g,4 <e g>8-. | c4 <e g>8-. g,4 <e g>8-. | c4 <e g>8-. f,4 <f a c'>8-. | c4 <e g>8-. g,8 a, b, |
        c,8 g, c e c g, | e,8 g, c e c g, | c,8 g, e f,8 c a | c,8 g, e g e c |
        a,,8 e, a, c e a | f,,8 c, f, a, c f | g,,8 d, g, b, d g | c,8 g, e <g,, g,>4. |
        <c, c>4 <e g c'>8 <g,, g,>4 <e g c'>8 | <c, c>4 <e g c'>8 <e, e>4 <g c' e'>8 | <g,, g,>4 <f g b>8 <g,, g,>4 <f g b>8 | <c, c>4 <e g c'>8 <g,, g,>4. |
        c,16 g, c e g c' g e c g, e, g, | c,16 g, c e g c' e,16 g, c e g c' | g,,16 d, g, b, d f g,,16 d, g, b, d f | c,16 g, c e g c' <g,, g,>4. |
        <g,, g,>4 <f g b>8 <g,, g,>4 <f g b>8 | <c, c>4 <e g c'>8 <g,, g,>4. | <c,, c,>2."""),
  },
)
