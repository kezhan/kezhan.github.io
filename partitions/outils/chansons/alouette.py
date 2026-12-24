# Alouette
DOIGTS = ("1 2 3 3 2 1 2 3 1 1 1 2 3 3 2 1 2 3 1 "
          "1 1 1 1 1 3 5 3 4 3 2 1 2 1 5 5 5 5 5 5 5 5 5 5 5 5 5 4 3 2 "
          "1 2 3 3 2 1 2 3 1 1 1 2 3 3 2 1 2 3 1")
PAROLES = dict(
    fr="""
        A- lou- et- te, | gen- tille a- lou- et- te, | a- lou- et- te, | je te plu- me- rai.
        Je te plu- me- rai la tête, | je te plu- me- rai la tête, | et la tête, | et la tête~! | A- lou- ette, | a- lou- ette~!
        Ah~! _ _ _ | A- lou- et- te, | gen- tille a- lou- et- te, | a- lou- et- te, | je te plu- me- rai.""",
    en="""
        Lit- tle sky- lark, | love- ly lit- tle sky- lark, | lit- tle sky- lark, | I will pluck you now.
        I will pluck your lit- tle head, | I will pluck your lit- tle head, | and your head, | and your head! | Lit- tle lark, | lit- tle lark!
        Oh! _ _ _ | Lit- tle sky- lark, | love- ly lit- tle sky- lark, | lit- tle sky- lark, | I will pluck you now.""",
    it="""
        Lo- do- let- ta, | ca- ra lo- do- let- ta, | lo- do- let- ta, | io ti spen- ne- rò.
        Ti spen- ne- rò la te- sta, | ti spen- ne- rò la te- sta, | la te- sta, | la te- sta~! | Uc- cel- lin, | uc- cel- lin~!
        Ah~! _ _ _ | Lo- do- let- ta, | ca- ra lo- do- let- ta, | lo- do- let- ta, | io ti spen- ne- rò.""",
    lb="""
        Léi- we- ckel- chen, | léift klengt Léi- we- ckel- chen, | Léi- we- ckel- chen, | ech plé- cken dech lo.
        Ech plé- cken dir däi Käpp- chen, | ech plé- cken dir däi Käpp- chen, | an de Kapp, | an de Kapp~! | Klen- ge Vull, | klen- ge Vull~!
        Oh~! _ _ _ | Léi- we- ckel- chen, | léift klengt Léi- we- ckel- chen, | Léi- we- ckel- chen, | ech plé- cken dech lo.""",
    de="""
        Klei- ne Ler- che, | lie- be klei- ne Ler- che, | klei- ne Ler- che, | ich rup- fe dich jetzt.
        Ich rupf dir den Kopf ganz kahl, | ich rupf dir den Kopf ganz kahl, | und den Kopf, | und den Kopf~! | Ler- che- lein, | Ler- che- lein~!
        Oh~! _ _ _ | Klei- ne Ler- che, | lie- be klei- ne Ler- che, | klei- ne Ler- che, | ich rup- fe dich jetzt.""",
    zh="""
        云 雀 云 雀， | 可 爱 的 小 云 雀， | 云 雀 云 雀， | 我 来 拔 你 毛。
        我 要 拔 你 头 上 毛， | 我 要 拔 你 头 上 毛， | 拔 头 毛， | 拔 头 毛！ | 小 云 雀， | 小 云 雀！
        啊！ _ _ _ | 云 雀 云 雀， | 可 爱 的 小 云 雀， | 云 雀 云 雀， | 我 来 拔 你 毛。""",
  )


def couplet(fr, en, it, lb, de, zh):
    """un couplet : seul le nom de ce que l'on plume change ; chaque langue donne (les 7 syllabes du vers, les 3 de l'écho)"""
    r = dict(PAROLES)
    for l, (vers, echo) in dict(fr=fr, en=en, it=it, lb=lb, de=de, zh=zh).items():
        a, b, c = [x.strip() for x in PAROLES[l].strip().split('\n')]
        refrain, appel, ah = a, ' | '.join(b.split('|')[4:]), c
        v, x = ('，', '！') if l == 'zh' else (',', '!') if l == 'en' else (',', '~!')
        suite = vers if l == 'en' else vers[0].lower() + vers[1:]
        r[l] = '%s\n%s%s | %s%s | %s%s | %s%s | %s\n%s' % (refrain, vers, v, suite, v, echo, v, echo, x, appel, ah)
    return r


CHANSON = dict(
  titre='Alouette',
  dessin='🐦',
  origine='fr',
  mesure='4/4',
  tempo=104,  # noires par minute
  debut=10,  # niveau 1 : « Alouette, gentille alouette »
  melodie="""
    c'4. d'8 e'4 e'4 | d'8 c'8 d'8 e'8 c'4 g4 | c'4. d'8 e'4 e'4 | d'8 c'8 d'8 e'8 c'2 |
    c'8 c'8 c'8 c'8 c'8 e'8 g'4 | g'8 a'8 g'8 f'8 e'8 d'8 c'4 | g'8 g'8 g'4 g'8 g'8 g'4 | g'8 g'8 g'4 g'8 g'8 g'4 |
    g'4 f'4 e'4 d'4 | c'4. d'8 e'4 e'4 | d'8 c'8 d'8 e'8 c'4 g4 | c'4. d'8 e'4 e'4 |
    d'8 c'8 d'8 e'8 c'2""",
  doigts=DOIGTS,
  # sous cinq doigts : le sol grave monte d'une octave, le la devient sol
  cinq_doigts="""
    c'4. d'8 e'4 e'4 | d'8 c'8 d'8 e'8 c'4 g'4 | c'4. d'8 e'4 e'4 | d'8 c'8 d'8 e'8 c'2 |
    c'8 c'8 c'8 c'8 c'8 e'8 g'4 | g'8 g'8 g'8 f'8 e'8 d'8 c'4 | g'8 g'8 g'4 g'8 g'8 g'4 | g'8 g'8 g'4 g'8 g'8 g'4 |
    g'4 f'4 e'4 d'4 | c'4. d'8 e'4 e'4 | d'8 c'8 d'8 e'8 c'4 g'4 | c'4. d'8 e'4 e'4 |
    d'8 c'8 d'8 e'8 c'2""",
  accords="""
    C*4 | G7*2 C*2 | C*4 | G7*2 C*2 | C*4 | G7*2 C*2 | G*4 | G*4 |
    G7*4 | C*4 | G7*2 C*2 | C*4 | G7*2 C*2""",
  paroles=PAROLES,
  # les couplets : la tête, puis le bec, les yeux, le cou, les ailes, les pattes (la chanson en a d'autres : la queue, le dos)
  couplets=[
    couplet(fr=("Je te plu- me- rai le bec", "et le bec"), en=("I will pluck your lit- tle beak", "and your beak"),
            it=("Io ti spen- ne- rò~il bec- co", "il bec- co"), lb=("Ech plé- cken dir de Schnie- wel", "de Schnie- wel"),
            de=("Ich rupf dir den Schna- bel kahl", "den Schna- bel"), zh=("我 要 拔 你 嘴 上 毛", "拔 嘴 毛")),
    couplet(fr=("Je te plu- me- rai les yeux", "et les yeux"), en=("I will pluck your lit- tle eyes", "and your eyes"),
            it=("Io ti spen- ne- rò gli~oc- chi", "e gli~oc- chi"), lb=("Ech plé- cken dir deng A- en", "deng A- en"),
            de=("Ich rupf dir die Au- gen kahl", "die Au- gen"), zh=("我 要 拔 你 眼 边 毛", "拔 眼 毛")),
    couplet(fr=("Je te plu- me- rai le cou", "et le cou"), en=("I will pluck your lit- tle neck", "and your neck"),
            it=("Io ti spen- ne- rò~il col- lo", "il col- lo"), lb=("Ech plé- cken dir däin Häls- chen", "an den Hals"),
            de=("Ich rupf dir den Hals ganz kahl", "und den Hals"), zh=("我 要 拔 你 脖 子 毛", "拔 脖 毛")),
    couplet(fr=("Je te plu- me- rai les ailes", "et les ailes"), en=("I will pluck your lit- tle wings", "and your wings"),
            it=("Ti spen- ne- rò le a- li", "le a- li"), lb=("Ech plé- cken dir d'Fli- lle- ken", "d'Fli- lle- ken"),
            de=("Ich rupf dir die Flü- gel kahl", "die Flü- gel"), zh=("我 要 拔 你 翅 膀 毛", "拔 翅 毛")),
    couplet(fr=("Je te plu- me- rai les pattes", "et les pattes"), en=("I will pluck your lit- tle feet", "and your feet"),
            it=("Ti spen- ne- rò le zam- pe", "le zam- pe"), lb=("Ech plé- cken dir deng Féiss- cher", "an deng Féiss"),
            de=("Ich rupf dir die Fü- ße kahl", "die Fü- ße"), zh=("我 要 拔 你 脚 上 毛", "拔 脚 毛")),
  ],
  niveaux={
    # la basse d'Alberti ; l'appel fort, la réponse douce
    8: dict(pedale=True, doigts=DOIGTS,
      md=r"""
        c'4.\mf d'8 e'4 e'4 | d'8( c'8 d'8 e'8) c'4 g4 | c'4. d'8 e'4 e'4 | d'8( c'8 d'8 e'8) c'2 |
        c'8\p c'8 c'8 c'8 c'8\< e'8 g'4\! | g'8\mf( a'8 g'8 f'8 e'8 d'8 c'4) | g'8\f g'8 g'4 g'8\p g'8 g'4 | g'8\f g'8 g'4 g'8\p g'8 g'4 |
        g'4\f-> f'4-> e'4-> d'4-> | c'4.\mf d'8 e'4 e'4 | d'8( c'8 d'8 e'8) c'4 g4 | c'4.\f d'8 e'4 e'4 |
        d'8( c'8 d'8 e'8) c'2""",
      mg=r"""
        c8 g e g c g e g | b,8 g f g c g e c | c8 g e g c g e g | b,8 g f g c g e4 |
        c8 g e g c g e g | b,8 g f g c g e g | b,8 g d g b, g d g | g,8 d b, d g, d b, d |
        b,8 g f g b, g f g | c8 g e g c g e g | b,8 g f g c g e c | c8 g e g c g e g |
        b,8 g f g c g, c,4"""),
    # grands arpèges à gauche, le chant une octave plus haut avec ses tierces et ses sixtes, l'écho à l'octave en dessous
    9: dict(pedale=True,
      md=r"""
        <e' c''>4.\mf d''8 <c'' e''>4 <c'' e''>4 | <b' d''>8 c''8 <b' d''>8 e''8 <e' c''>4 <e' g'>4 | <e' c''>4. d''8 <c'' e''>4 <c'' e''>4 | <b' d''>8 c''8 <b' d''>8 e''8 <e' g' c''>2 |
        <e' c''>8\p c''8 c''8 c''8 <e' c''>8\< e''8 <c'' e'' g''>4\! | <b' g''>8\mf a''8 g''8 f''8 <c'' e''>8 d''8 <e' c''>4 | <b' d'' g''>8\f <b' d'' g''>8 <b' d'' g''>4 <b d' g'>8\p <b d' g'>8 <b d' g'>4 | <b' d'' g''>8\f <b' d'' g''>8 <b' d'' g''>4 <b d' g'>8\p <b d' g'>8 <b d' g'>4 |
        <b' g''>4\f-> <b' f''>4-> <g' e''>4-> <f' d''>4-> | <e' c''>4.\mf d''8 <c'' e''>4 <c'' e''>4 | <b' d''>8 c''8 <b' d''>8 e''8 <e' c''>4 <e' g'>4 | <e' c''>4.\f d''8 <c'' e''>4 <c'' e''>4 |
        <b' d''>8 c''8 <b' d''>8 e''8 <e' g' c''>2""",
      mg=r"""
        c,8 g, e g c' g e g, | g,8 d f b c,8 g, e g | c,8 g, e g c' g e g, | g,8 d f b c,8 g, e4 |
        c,8 g, e g c' g e g, | g,8 d f b c,8 g, e g | g,,8 d, g, b, d b, g, d, | g,,8 d, g, b, d b, g, d, |
        g,,8 d, g, b, d f g b | c,8 g, e g c' g e g, | g,8 d f b c,8 g, e g | c,8 g, e g c' g e g, |
        g,8 d f b c,8 g, <c e g>4"""),
    # Concert : une fanfare sur « et la tête » et la descente du « Ah ! », le refrain sur une basse qui saute,
    # le couplet piqué, l'appel aigu et la réponse grave d'une main à l'autre, le « Ah ! » à pleins accords,
    # le dernier refrain en octaves, et l'alouette qui s'envole pour finir
    10: dict(tempo=108, intro=8,
      md=r"""
        <b' d'' g''>8\f <b' d'' g''>8 <b' d'' g''>4 <b d' g'>8\p <b d' g'>8 <b d' g'>4 | <b' g''>4\< <b' f''>4 <g' e''>4 <f' d''>4\! |
        <e' c''>4.\mf d''8 <g' c'' e''>4 <g' c'' e''>4 | <f' b' d''>8 c''8 <f' d''>8 e''8 <e' g' c''>4 <c' e' g'>4 |
        <e' c''>4. d''8 <g' c'' e''>4 <g' c'' e''>4 | <f' b' d''>8 c''8 <f' d''>8 e''8 <e' g' c''>2 |
        c''8-.\p c''8-. c''8-. c''8-. c''8-. e''8-. <e'' g''>4 | g''8\<( a''8 g''8 f''8 e''8 d''8) <e' g' c''>4\! |
        <b' d'' g''>8\f <b' d'' g''>8 <b' d'' g''>4 r2 | <g'' b'' d''' g'''>8 <g'' b'' d''' g'''>8 <g'' b'' d''' g'''>4 r2 |
        <g' b' d'' g''>4\ff-> <f' b' d'' f''>4-> <e' g' c'' e''>4-> <d' f' b' d''>4-> |
        <c'' e'' c'''>4. <d'' d'''>8 <e'' g'' c''' e'''>4 <e'' g'' c''' e'''>4 | <d'' d'''>8 <c'' c'''>8 <d'' d'''>8 <e'' e'''>8 <c'' e'' g'' c'''>4 <g' c'' e'' g''>4 |
        <c'' e'' c'''>4. <d'' d'''>8 <e'' g'' c''' e'''>4 <e'' g'' c''' e'''>4 | <d'' d'''>8 <c'' c'''>8 <d'' d'''>8 <e'' e'''>8 <c'' e'' g'' c'''>4 r4 |
        <d'' f'' d'''>4-> <c'' c'''>4-> <d'' f'' d'''>4-> <e'' e'''>4-> | <c'' e'' g'' c'''>4-> r4 e'''16\p g''' e''' g''' e''' g''' e''' g''' |
        c'''8-. r8 r4 <e' g' c''>4\f-> r4""",
      mg=r"""
        <g, d g>4 r4 <g,, g,>4 r4 | g,4 b,4 d4 f4 |
        <c, c>4 <e g c'>4 <g,, g,>4 <e g c'>4 | <g,, g,>4 <f g b>4 <c, c>4 <e g>4 |
        <c, c>4 <e g c'>4 <e, e>4 <e g c'>4 | <g,, g,>4 <f g b>4 c,8 g, e g |
        c8-. <e g>8-. g,8-. <e g>8-. c8-. <e g>8-. <c e g>4 | b8( c'8 b8 a8 g8 f8) e4 |
        <g,, g,>4 r4 <g, d g>8\p <g, d g>8 <g, d g>4 | <g, g>4 r4 <g b d'>8\p <g b d'>8 <g b d'>4 |
        <g,, g,>2-> g16 f e d c b, a, g, |
        c,8 <e g c'>8 g,,8 <e g c'>8 c,8 <e g c'>8 g,,8 <e g c'>8 | g,,8 <f g b>8 d,8 <f g b>8 c,8 <e g c'>8 e,8 <e g c'>8 |
        c,8 <e g c'>8 g,,8 <e g c'>8 c,8 <e g c'>8 g,,8 <e g c'>8 | g,,8 <f g b>8 d,8 <f g b>8 <c, c>4 r4 |
        <g,, g,>4 <f g b>4 <g,, g,>4 <f g b>4 | <c, c>4-> r4 r2 |
        r2 <c,, c,>4-> r4"""),
  },
)
