# Nous n'irons plus au bois
CHANSON = dict(
  titre="Nous n'irons plus au bois",
  dessin='🌳',
  origine='fr',
  mesure='2/4',
  tempo=95,  # noires par minute
  debut=12,  # niveau 1 : « Nous n'irons plus au bois, les lauriers sont coupés »
  melodie="""
    c'8 c'8 e'8 f'8 | g'4 c''4 | g'8. a'16 g'8 f'8 | e'4 d'4 |
    c'8 c'8 e'8 f'8 | g'4 c''4 | g'8. a'16 g'8 f'8 | e'4 d'4 |
    c'4 r4 | c'8. c'16 c'8 d'8 | c'4 g4 | c'8. c'16 c'8 d'8 |
    c'4 g4 | g'4 e'4 | g'4 e'4 | d'8. e'16 f'8 e'8 |
    d'8 g'8 c'4""",
  doigts="1 1 3 1 2 5 2 3 2 1 3 2 1 1 3 1 2 5 2 3 2 1 3 2 1 2 2 2 3 2 1 2 2 2 3 2 1 5 3 5 3 2 3 4 3 2 5 1",
  cinq_doigts="""
    c'8 c'8 e'8 f'8 | g'4 g'4 | g'8. g'16 g'8 f'8 | e'4 d'4 |
    c'8 c'8 e'8 f'8 | g'4 g'4 | g'8. g'16 g'8 f'8 | e'4 d'4 |
    c'4 r4 | c'8. c'16 c'8 d'8 | c'4 g'4 | c'8. c'16 c'8 d'8 |
    c'4 g'4 | g'4 e'4 | g'4 e'4 | d'8. e'16 f'8 e'8 |
    d'8 g'8 c'4""",
  accords="""
    C*2 | C*2 | G7*2 | C*1 G*1 | C*2 | C*2 | G7*2 | C*1 G7*1 |
    C*2 | C*2 | C*1 G*1 | C*2 | C*1 G*1 | C*2 | C*2 | G7*2 |
    G7*1 C*1""",
  paroles=dict(
    fr="""
        Nous n'i- rons plus | au bois, | les lau- riers sont | cou- pés,
        la bel- le que | voi- là | i- ra les ra- | mas- _ | ser.
        En- trez dans la | dan- se, | voy- ez com- me~on | dan- se.
        Sau- tez, | dan- sez, | em- bras- sez qui | vous vou- drez.""",
    en="""
        We'll to the woods | no more, | the lau- rels all | are cut,
        the pret- ty maid- | en here | will go and ga- | ther them | all.
        Come and join the | dan- cing, | see how we are | dan- cing.
        Jump up, | dance round, | kiss who- ev- er | you like best.""",
    it="""
        Nel bo- sco non | an- diam, | ta- glia- to~è già | l'al- lor,
        la bel- la che | sta qua | an- drà~a rac- co- | glier- lo | lei.
        En- tra nel- la | dan- za, | guar- da qui che | dan- za.
        Sal- ta, | dan- za, | e ba- cia chi | tu vor- rai.""",
    lb="""
        Zum Bësch gi mer | net méi, | de Lor- ber ass | scho fort,
        an dat schéint Meed- | chen hei | geet en e- lo | sam- me- | len.
        Kommt all mat eis | dan- zen, | kuckt wéi mir hei | dan- zen.
        Sprangt hei, | danzt hei, | an dréckt, wien dir | dré- cke wëllt.""",
    de="""
        Wir gehn nicht mehr | zum Wald, | der Lor- beer ist | ge- fällt,
        das schö- ne Mäd- | chen hier | geht hin und sam- | melt ihn | ein.
        Kommt he- rein zum | Tan- ze, | seht nur, wie wir | tan- zen.
        Springt nur, | tanzt nur, | und küsst, wen ihr | küs- sen wollt.""",
    zh="""
        不 再 去 那 | 树 林， | 月 桂 都 已 | 砍 尽。
        这 位 美 丽 | 姑 娘， | 她 会 去 把 | 它 拾 | 起。
        快 来 一 起 | 跳 舞， | 看 我 们 在 | 跳 舞。
        跳 吧， | 舞 吧， | 亲 亲 你 喜 | 欢 的 人。""",
  ),
  niveaux={
    # La main gauche roule en croches
    8: dict(pedale=True,
      md=r"""
        c'8\mf c' e' f' | g'4 c'' | g'8. a'16 g'8 f' | e'4 d' |
        c'8 c' e' f' | g'4 c'' | g'8. a'16 g'8 f' | e'4 d' |
        c'4 r | c'8.\f c'16 c'8 d' | c'4 g | c'8.\p c'16 c'8 d' |
        c'4 g | g'4\mf e' | g'4 e' | d'8. e'16 f'8 e' |
        d'8 g' c'4""",
      mg=r"""
        c8 g e g | c8 g e g | b,8 g f g | c8 g b, g |
        c8 g e g | e8 g f a | d8 g f g | c8 g b, g |
        c8 e g c | c8 g e g | c8 e g, d | c8 g e g |
        c8 e g, d | c8 g e g | a,8 e c e | d8 a g, f |
        g,8 f <c e g>4"""),
    # Grands arpèges : le chant une octave plus haut, en tierces, sixtes et accords
    9: dict(pedale=True,
      md=r"""
        <e' c''>8\mf c'' <c'' e''> <d'' f''> | <e'' g''>4 <e'' g'' c'''> | <b' g''>8. a''16 <b' g''>8 <b' f''> | <g' c'' e''>4 <g' b' d''> |
        <e' c''>8 c'' <c'' e''> <d'' f''> | <e'' g''>4 <e'' g'' c'''> | <b' g''>8. a''16 <b' g''>8 <b' f''> | <g' c'' e''>4 <f' b' d''> |
        <e' g' c''>4 r | <e' c''>8.\f c''16 <e' c''>8 <f' d''> | <e' g' c''>4 <b d' g'> | <e' c''>8.\p c''16 <e' c''>8 <f' d''> |
        <f' a' c''>4 <b d' g'> | <c'' e'' g''>4\mf <g' c'' e''> | <c'' e'' g''>4 <a' c'' e''> | <f' d''>8. e''16 <b' f''>8 e'' |
        <f' b' d''>8 <b' g''> <e' g' c''>4""",
      mg=r"""
        c,8 g, e g | c,8 g, e c' | g,,8 d, b, f | c,8 g, g,, d, |
        c,8 g, e g | a,,8 e, c e | g,,8 d, b, f | c,8 g, g,, f, |
        c,8 g, c4 | c,8 g, e g | c,8 g, g,, d, | a,,8 e, c e |
        f,,8 c, g,, d, | c,8 g, e g | a,,8 e, c e | d,8 a, g,, d, |
        g,,8 d, <c, g, c>4"""),
    # Concert : une petite ouverture, le couplet en accords puis orné sur une main gauche qui court,
    # le refrain en écho fort puis doux, et après la fin le chant revient à la basse avant la fanfare
    10: dict(tempo=95, intro=8, pedale=True,
      md=r"""
        <e'' g''>4\mf <c'' e''> | <e'' g''>4 <c'' e''> | d''8. e''16 f''8 e'' | d''8 b' g'4 |
        c''8\f c'' <c'' e''> <d'' f''> | <c'' e'' g''>4 <e'' g'' c'''> | <b' d'' g''>8. a''16 <b' g''>8 <b' f''> | <g' c'' e''>4 <g' b' d''> |
        c''16\p b' c'' d'' e''8 f'' | g''8 e''16 g'' c'''4 | g''8.( a''16 g''8 f'') | e''8 c''16 e'' d''8 b'16 g' |
        <e' g' c''>4 r | <e' g' c''>8.\f <e' g' c''>16 <e' g' c''>8 <f' b' d''> | <e' g' c''>4 <b d' g'> | <e'' g'' c'''>8.\p <e'' g'' c'''>16 <e'' g'' c'''>8 <f'' b'' d'''> |
        <e'' g'' c'''>4 <b' d'' g''> | <g' c'' g''>4\f-> <e' g' e''>-> | <g' c'' g''>4-> <e' a' c'' e''>-> | <f' d''>8. e''16 <b' f''>8 e'' |
        <f' b' d''>8 <b' d'' g''> <e' g' c''>4 |
        r8\p <e' g' c''> r <e' g' c''> | r8 <e' g' c''> r <e' g' c''> | r8 <d' f' b'> r <d' f' b'> | r8 <c' e' g'> r <b d' g'> |
        c''16\< d'' e'' f'' g'' a'' b'' c'''\! | <e'' g'' c'''>4\f <d'' f'' b''> | <e'' g'' c'''>8 g''16 e'' c''8 g'16 e' | <c' e' g' c''>2""",
      mg=r"""
        c8 g e g | c8 g e g | f,8 d g, f | g,8 b, d g |
        c8 <g c' e'> g, <g c' e'> | c8 <g c' e'> e <g c' e'> | d8 <g b f'> g, <g b f'> | c8 <g c' e'> g, <g b d'> |
        c16 g e g c g e g | e16 c' g c' f c' a c' | d16 b g b d b f b | c16 g e g g, f d f |
        c8 g, c,4 | <c, c>4 <e, e>8 <g, g> | <c, c>4 <g,, g,> | c8 g e g |
        c8 g g, g | <c, c>8 <e g c'> <c, c> <e g c'> | <e, e>8 <g c'> <a,, a,> <e a c'> | <f, f>4 <g, g> |
        <g,, g,>4 <c, c> |
        c8 c e f | g4 c' | g8. a16 g8 f | e4 d |
        c,8 g, e g | <g, g>4 <g,, g,> | <c, c>4 r | <c,, c,>2"""),
  },
)
