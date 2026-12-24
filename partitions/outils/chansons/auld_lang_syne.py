# Auld lang syne
CHANSON = dict(
  titre='Auld lang syne',
  dessin='🤝',
  origine='en',
  mesure='4/4',
  levee=1,  # en noires
  tempo=100,  # noires par minute
  debut=14,  # niveau 1 : la première phrase, jusqu'à « mind »
  melodie="""
    g4 | c'4. c'8 c'4 e'4 | d'4. c'8 d'4 e'4 | c'4. c'8 e'4 g'4 |
    a'2. a'4 | g'4. e'8 e'4 c'4 | d'4. c'8 d'4 e'4 | c'4. a8 a4 g4 |
    c'2. a'4 | g'4. e'8 e'4 c'4 | d'4. c'8 d'4 a'4 | g'4. e'8 e'4 g'4 |
    a'2. a'4 | g'4. e'8 e'4 c'4 | d'4. c'8 d'4 e'4 | c'4. a8 a4 g4 |
    c'2. r4""",
  doigts="1 2 2 2 4 3 2 3 4 1 1 2 4 5 5 4 2 2 1 2 1 2 3 4 2 2 1 4 5 4 2 2 1 2 1 2 5 4 2 2 4 5 5 4 2 2 1 2 1 2 3 4 2 2 1 4",
  cinq_doigts="""
    g'4 | c'4. c'8 c'4 e'4 | d'4. c'8 d'4 e'4 | c'4. c'8 e'4 g'4 |
    g'2. g'4 | g'4. e'8 e'4 c'4 | d'4. c'8 d'4 e'4 | c'4. e'8 e'4 d'4 |
    c'2. g'4 | g'4. e'8 e'4 c'4 | d'4. c'8 d'4 g'4 | g'4. e'8 e'4 g'4 |
    g'2. g'4 | g'4. e'8 e'4 c'4 | d'4. c'8 d'4 e'4 | c'4. e'8 e'4 d'4 |
    c'2. r4""",
  accords="""
    N*1 | C*4 | G7*4 | C*2 C7*2 | F*4 | C*4 | G7*4 | F*3 G7*1 |
    C*4 | C*4 | G7*4 | C*2 C7*2 | F*4 | C*4 | G7*4 | F*3 G7*1 |
    C*4""",
  paroles=dict(
    # « Ce n'est qu'un au revoir », Jacques Sevin (1920)
    fr="""
        Faut- il nous quit- ter sans es- poir, sans es- poir de re- tour~?
        Faut- il nous quit- ter sans es- poir de nous re- voir un jour~?
        Ce n'est qu'un au re- voir, mes frères, ce n'est qu'un au re- voir.
        Oui, nous nous re- ver- rons, mes frères, ce n'est qu'un au re- voir.""",
    # Robert Burns (1788)
    en="""
        Should auld ac- quain- tance be for- got, and nev- er brought to mind?
        Should auld ac- quain- tance be for- got, and auld _ lang _ syne?
        For auld _ lang _ syne, my dear, for auld _ lang _ syne,
        we'll take a cup o' kind- ness yet, for auld _ lang _ syne.""",
    it="""
        Si può scor- dar chi~a- mi- co fu e non pen- sar- ci più?
        Si può scor- dar chi~a- mi- co fu e~il tem- po che pas- sò?
        Al tem- po~an- da- to,~a- mi- co mio, al tem- po che pas- sò!
        Be- via- mo~an- co- ra~un sor- so~in- siem al tem- po che pas- sò!""",
    lb="""
        Soll eis al Frënd- schaft ganz ver- goen, a kee méi denkt do- run?
        Soll eis al Frënd- schaft ganz ver- goen, an d'Zäit vu laang, laang hier?
        Op d'gutt al Zäit, mäi léi- we Frënd, op d'Zäit vu laang, laang hier!
        Mir drén- ken nach e Glies- chen drop: op d'Zäit vu laang, laang hier!""",
    de="""
        Soll al- te Freund- schaft je ver- gehn, ver- ges- sen ganz und gar?
        Soll al- te Freund- schaft je ver- gehn und was vor Zei- ten war?
        Auf al- te, lie- be Zeit, mein Freund, auf lie- be, al- te Zeit!
        Wir trin- ken noch ein Glas da- rauf: auf lie- be, al- te Zeit!""",
    zh="""
        老 朋 友 啊 怎 能 相 忘， 从 此 不 再 思 量？
        老 朋 友 啊 怎 能 相 忘， 还 有 往 日 时 光？
        为 了 往 日 时 光， 朋 友， 为 了 往 日 时 光！
        让 我 们 再 干 这 一 杯： 为 了 往 日 时 光！""",
  ),
  niveaux={
    # Boum-tchac : celui que fabrique le graveur, avec une vraie fin
    7: dict(
      mg=r"""
        r4 | c,4 <c e g>4 g,4 <c e g>4 | g,4 <b, f g>4 d,4 <b, f g>4 | c,4 <c e g>4 c,4 <c e bes>4 | f,4 <c f a>4 c,4 <c f a>4 |
        c,4 <c e g>4 g,4 <c e g>4 | g,4 <b, f g>4 d,4 <b, f g>4 | f,4 <a, c f>4 c,4 g,4 | c,4 <g, c e>4 g,4 <g, c e>4 |
        c,4 <g, c e>4 g,4 <g, c e>4 | g,4 <g, b, f>4 d,4 <g, b, f>4 | c,4 <g, c e>4 c,4 <bes, c e>4 | f,4 <a, c f>4 c,4 <a, c f>4 |
        c,4 <g, c e>4 g,4 <g, c e>4 | g,4 <g, b, f>4 d,4 <g, b, f>4 | f,4 <a, c f>4 c,4 g,4 | c,4 <g, c e>4 <c, g, c>2"""),
    # La main gauche roule : une basse d'Alberti qui suit une harmonie un peu plus riche
    8: dict(pedale=True,
      doigts="1 2 2 2 4 3 2 3 4 1 1 2 4 5 5 4 2 2 1 2 1 2 3 4 2 2 1 4 5 4 2 2 1 2 1 2 5 4 2 2 4 5 5 4 2 2 1 2 1 2 3 4 2 2 1 4",
      md=r"""
        g4\mp | c'4. c'8 c'4 e'4 | d'4. c'8 d'4 e'4 | c'4.\< c'8 e'4 g'4 |
        a'2.\mf a'4 | g'4. e'8 e'4 c'4 | d'4. c'8 d'4 e'4 | c'4.\> a8 a4 g4 |
        c'2.\! a'4\f | g'4. e'8 e'4 c'4 | d'4. c'8 d'4 a'4 | g'4. e'8 e'4 g'4 |
        a'2. a'4 | g'4.\mf e'8 e'4 c'4 | d'4. c'8 d'4 e'4 | c'4.\> a8 a4 g4 |
        c'2.\p r4""",
      mg=r"""
        r4 | c8 g e g c g e g | b,8 g f g b, g f g | c8 g e g c bes e bes |
        c8 a f a c a f a | c8 g e g a, e c e | d8 a f a b, g d g | f,8 c a, c f, c g, b, |
        c8 g e g c g e g | c8 g e g c g e g | b,8 g f g b, g f g | c8 g e g c bes e bes |
        c8 a f a c a f a | c8 g e g a, e c e | d8 a f a b, g d g | f,8 c a, c f, c g, b, |
        c8 g e g <c g>2"""),
    # Grands arpèges : le chant une octave plus haut, doublé en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        g'4\mp | <e' c''>4. c''8 <e' c''>4 <g' e''>4 | <f' d''>4. c''8 <f' d''>4 <g' e''>4 | <e' c''>4.\< c''8 <g' e''>4 <bes' g''>4 |
        <c'' f'' a''>2.\mf <c'' a''>4 | <e'' g''>4. e''8 <c'' e''>4 <e' c''>4 | <f' d''>4. c''8 <f' d''>4 <g' e''>4 | <a' c''>4. a'8 <f' a'>4 <b g'>4 |
        <e' g' c''>2. <c'' a''>4\f | <e'' g''>4. e''8 <c'' e''>4 <e' c''>4 | <f' d''>4. c''8 <f' d''>4 <f'' a''>4 | <e'' g''>4. e''8 <c'' e''>4 <bes' g''>4 |
        <c'' f'' a''>2. <c'' a''>4 | <e'' g''>4.\mf e''8 <c'' e''>4 <e' c''>4 | <f' d''>4. c''8 <f' d''>4 <g' e''>4 | <a' c''>4.\> a'8 <f' a'>4 <b g'>4 |
        <e' g' c''>2.\p r4""",
      mg=r"""
        r4 | c,8 g, e g c' g e g, | g,8 d f g b g f d | c,8 g, e g c, bes, e g |
        f,8 c f a c' a f c | c,8 g, e g a,, e, c e | d,8 a, f a g,, d, b, f | f,,8 c, a, c f c g,, g, |
        c,8 g, e g c' g e g, | c,8 g, e g c' g e g, | g,8 d f g b g f d | c,8 g, e g c, bes, e g |
        f,8 c f a c' a f c | c,8 g, e g a,, e, c e | d,8 a, f a g,, d, b, f | f,,8 c, a, c f c g,, g, |
        c,8 g, e g <c g c'>2"""),
    # Concert : une introduction venue du refrain, le couplet en accords, le refrain en octaves
    # sur une main gauche en doubles croches, puis l'écho de la dernière phrase tout en haut
    10: dict(tempo=96, intro=8, pedale=True,
      md=r"""
        a''4\mp | <e'' g''>4. e''8 <c'' e''>4 <a' c''>4 | <f' b' d''>2. g'4\mf |
        <e' g' c''>4. c''8 <e' g' c''>4 <g' c'' e''>4 | <f' b' d''>4. c''8 <f' b' d''>4 <g' b' e''>4 | <e' g' c''>4.\< c''8 <g' c'' e''>4 <bes' e'' g''>4 |
        <c'' f'' a''>2.\! <c'' f'' a''>4 | <e'' g''>4. <c'' e''>8 <c'' e''>4 <e' a' c''>4 | <f' a' d''>4. c''8 <f' b' d''>4 <g' b' e''>4 | <f' a' c''>4. a'8 <c' f' a'>4 <b d' f' g'>4 |
        <c' e' g' c''>2. <a' a''>4\f | <g' c'' e'' g''>4. <e' e''>8 <e' g' c'' e''>4 <c' e' a' c''>4 | <d' f' a' d''>4. <c' c''>8 <d' f' b' d''>4 <a' d'' f'' a''>4 | <g' c'' e'' g''>4. <e' e''>8 <e' g' c'' e''>4 <g' bes' e'' g''>4 |
        <a' c'' f'' a''>2 c'''16 a'' fis'' ees'' <c'' ees'' fis'' a''>4 | <g' c'' e'' g''>4. <e' e''>8 <e' g' c'' e''>4 <c' e' a' c''>4 | <d' f' a' d''>4. <c' c''>8 <d' f' b' d''>4 <e' g' b' e''>4 | <c' f' a' c''>4.\> <a a'>8 <a c' f' a'>4 <g b d' f' g'>4\break |
        <c' e' g' c''>2\! r4 e'''4\p | c'''4. a''8 a''4 g''4 | <e'' g'' c'''>1 | <e' g' c''>1\fermata""",
      mg=r"""
        r4 | c8 g e' g a, e c' e | g,8 d g b d'4 r4 |
        c,8 g, c e g e c g, | b,,8 g, d f g f d g, | c,8 g, c e bes,, g, c e |
        a,,8 f, c f a f c f, | g,,8 g, c e a,, e, a, c | d,8 a, c f g,, d, f, b, | f,,8 c, f, a, c a, g,, g, |
        c,8 g, c e g4 <g,, g,>4 | c,16 g, c e g e c g, a,,16 e, a, c e c a, e, | d,16 a, d f a f d a, g,,16 d, f, b, d b, f, d, | e,16 g, c e g e c g, c,16 g, bes, e g e bes, g, |
        f,,16 c, f, a, c a, f, c, fis,,16 c, ees, a, c a, ees, c, | g,,16 e, g, c e c g, e, a,,16 e, a, c e c a, e, | d,16 a, c f a f c a, g,,16 d, f, b, d b, f, d, | f,,16 c, f, a, c a, f, c, f,,16 c, f, a, <g,, g,>4 |
        c,16 g, c e g e c g, c,4 r4 | <f a c'>2 <f g b>2 | c,8 g, c e g c' e' g' | <c,, c,>1\fermata"""),
  },
)
