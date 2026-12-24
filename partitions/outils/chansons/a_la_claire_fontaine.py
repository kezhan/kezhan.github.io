# À la claire fontaine
CHANSON = dict(
  titre='À la claire fontaine',
  dessin='⛲',
  origine='fr',
  mesure='4/4',
  tempo=104,  # noires par minute
  debut=13,  # niveau 1 : « À la claire fontaine, m'en allant promener »
  melodie="""
    c'2 c'4 e'4 | e'4 d'4 e'4 d'4 | c'2 c'4 e'4 | e'4 d'4 e'2 |
    e'2 e'4 d'4 | c'4 e'4 g'4 e'4 | g'2 g'4 e'4 | c'4 e'4 d'2 |
    c'2 c'4 e'4 | e'4 d'8 c'8 e'4 c'4 | e'2 e'4 d'8 c'8 | e'4 d'4 c'2""",
  doigts="1 1 3 3 2 3 2 1 1 3 3 2 3 3 3 2 1 3 5 3 5 5 3 1 3 2 1 1 3 3 2 1 3 1 3 3 2 1 3 2 1",
  # toute la chanson tient déjà sous cinq doigts (do à sol)
  cinq_doigts="""
    c'2 c'4 e'4 | e'4 d'4 e'4 d'4 | c'2 c'4 e'4 | e'4 d'4 e'2 |
    e'2 e'4 d'4 | c'4 e'4 g'4 e'4 | g'2 g'4 e'4 | c'4 e'4 d'2 |
    c'2 c'4 e'4 | e'4 d'8 c'8 e'4 c'4 | e'2 e'4 d'8 c'8 | e'4 d'4 c'2""",
  accords="""
    C*4 | C*2 G*2 | Am*4 | Em*4 | C*4 | C*4 | Em*4 | Am*2 G*2 |
    C*4 | Am*4 | C*2 F*2 | C*1 G7*1 C*2""",
  paroles=dict(
    fr="""
        À la clai- | re fon- tai- ne, | m'en al- lant | pro- me- ner,
        j'ai trou- vé | l'eau si bel- le | que je m'y | suis bai- gné.
        Il y~a long- | temps que je t'ai- me, | ja- mais je ne | t'ou- blie- rai.""",
    en="""
        By the clear | flow- ing foun- tain, | as I walked | out one day,
        there I found | love- ly wa- ter, | and I bathed | on my way.
        So long, so | long have I loved you, | nev- er will I | for- get you.""",
    it="""
        Al- la chia- | ra fon- ta- na, | an- dan- do~a | pas- seg- giar,
        tro- vai l'ac- | qua sì bel- la | che mi vol- | li ba- gnar.
        Da tan- to | tem- po io t'a- mo, | no, mai non ti | scor- de- rò.""",
    lb="""
        Ech si bei | d'Quell spad- séi- ert, | e schéi- ne | Sum- mer- dag,
        d'Waas- ser war | sou schéin, sou kloer, | dunn hunn ech | mech ge- buet.
        Scho laang, sou | laang hunn ech dech gär, | ni ver- gies- sen | ech dech méi.""",
    de="""
        Zur kla- ren | Was- ser- quel- le | ging ich einst | ganz al- lein,
        ich fand so | schön das Was- ser, | da stieg ich | froh hin- ein.
        Lan- ge schon | lieb ich dich in- nig, | nie, nie- mals ver- | gess ich dich.""",
    zh="""
        在 那 清 | 清 泉 水 边， | 我 曾 独 | 自 漫 步，
        泉 水 那 | 样 清 又 美， | 我 就 下 | 水 沐 浴。
        爱 你 已 | 经 很 久 很 久， | 永 远 不 会 | 忘 记 你。""",
  ),
  niveaux={
    # La main gauche roule : basse d'Alberti toute simple, sous la mélodie telle quelle
    8: dict(pedale=True,
      md=r"""
        c'2\mp c'4 e' | e'4 d' e' d' | c'2 c'4 e' | e'4 d' e'2 |
        e'2\mf e'4 d' | c'4 e' g' e' | g'2 g'4 e' | c'4 e' d'2 |
        c'2\mp c'4 e' | e'4 d'8 c' e'4 c' | e'2 e'4 d'8 c' | e'4 d' c'2""",
      mg=r"""
        c8 g e g c g e g | c8 g e g b, g d g | a,8 e c e a, e c e | b,8 g e g b, g e g |
        c8 g e g c g e g | c8 g e g c g e g | b,8 g e g b, g e g | a,8 e c e b, g d g |
        c8 g e g c g e g | a,8 e c e a, e c e | c8 g e g c a f a | c8 g b, g <c e g>2"""),
    # Grands arpèges : la mélodie une octave plus haut, doublée à la tierce ou à la sixte
    9: dict(pedale=True,
      md=r"""
        <e' c''>2\mp <e' c''>4 <g' e''> | <g' e''>4 <f' d''> <g' e''> <b' d''> | <e' c''>2 <e' c''>4 <c'' e''> | <b' e''>4 <b' d''> <g' b' e''>2 |
        <g' e''>2\mf <g' e''>4 <f' d''> | <e' c''>4 <g' e''> <e'' g''> <c'' e''> | <b' e'' g''>2 <e'' g''>4 <b' e''> | <e' c''>4 <c'' e''> <g' b' d''>2 |
        <e' c''>2\mp <e' c''>4 <g' e''> | <c'' e''>4 d''8 c'' <a' e''>4 <e' c''> | <g' c'' e''>2 <a' e''>4 d''8 c'' | <g' e''>4 <f' d''> <e' g' c''>2""",
      mg=r"""
        c,8 g, e g c' g e g, | c,8 g, e g g,, d, b, d | a,,8 e, c e a e c e, | e,8 b, e g b g e b, |
        c,8 g, e g c' g e g, | c,8 g, e g c' g e c | e,8 b, e g b g e b, | a,,8 e, a, c g,, d, g, b, |
        c,8 g, e g c' g e g, | a,,8 e, c e a e c e, | c,8 g, e g f,, c, a, c | c,8 g, g,, f, c, g, <c e>4"""),
    # Concert : l'eau de la fontaine coule en introduction, le chant s'élargit jusqu'au refrain en octaves,
    # puis le refrain revient tout en haut, comme une boîte à musique, et s'éteint
    10: dict(tempo=96, intro=16, pedale=True,
      md=r"""
        r8\p e'' g'' c''' g'' e'' g'' e'' | r8 e'' a'' c''' a'' e'' a'' e'' | r8 c'' f'' a'' f'' c'' f'' c'' | r8\> b' d'' f'' <b' d'' g''>2\! |
        <e' c''>2\mp c''4 e'' | <g' e''>4 d'' <g' e''> <g' b' d''> | <e' c''>2 c''4 e'' | <g' e''>4 <g' d''> <g' b' e''>2 |
        <a' c'' e''>2\mf <a' e''>4 <a' d''> | <e' c''>4 <g' e''> <c'' e'' g''> <g' e''> | <b' e'' g''>2\< <b' g''>4 <g' e''> | <e' c''>4 <a' c'' e''> <f' a' d''>2\! |
        <c'' e'' c'''>2\f <c'' c'''>4 <e'' g'' e'''> | <e'' e'''>4 <d'' d'''>8 <c'' c'''> <e'' a'' c''' e'''>4 <c'' e'' a'' c'''> | <e'' g'' c''' e'''>2 <e'' a'' e'''>4 <d'' d'''>8 <c'' c'''> | <e'' g'' e'''>4\> <d'' f'' b'' d'''> <c'' e'' g'' c'''>2\! |
        c'''2\pp c'''4 e''' | e'''4 d'''8 c''' e'''4 c''' | e'''2 e'''4 d'''8 c''' | e'''4 d''' c'''2 |
        r8 c'' f'' aes'' c'''2 | r8\pp g' c'' e'' <e'' g'' c'''>2""",
      mg=r"""
        <c g>1 | <a, e>1 | <f, c>1 | g,2 g,,2 |
        c,8 g, e g c' g e g | c,8 g, e g b,, g, d g | a,,8 e, c e a e c e, | e,8 b, e g b g e b, |
        f,,8 c, a, c f c a, c, | e,8 c g c' e' c' g c | e,8 b, e g b g e b, | a,,8 e, a, c d, a, g,,4 |
        c,,8 c, g, c e g c' g | a,,8 e, a, c e a e c | e,8 c g c' f,, c, a, c | g,,8 g, g,, f, c, g, e g |
        \clef treble c'8 g' e' g' c' g' e' g' | c'8 a' e' a' c' a' e' a' | c'8 g' e' g' c' a' f' a' | <e' g'>4 <d' f'> <c' e'>2 |
        \clef bass <c, c>1 | <c,, c,>1"""),
  },
)
