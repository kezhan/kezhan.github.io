# Malbrough s'en va-t-en guerre
# Corrigé : la deuxième phrase (« guerre, ne sait quand reviendra » : fa la la | sol mi fa ré | do), les accords (fa à « guerre »),
# une syllabe par note. Les couplets : chaque vers est chanté comme le premier (vers, refrain, vers, puis la chute trois fois).
# La chanson en a une vingtaine ; ces six-là racontent l'histoire jusqu'au bout.
REFRAIN = dict(
  fr="mi- ron- ton, mi- ron- ton, mi- ron- tai- ne,", en="mi- ron- ton, mi- ron- ton, mi- ron- tai- ne,",
  it="mi- ron- ton, mi- ron- ton, mi- ron- tai- ne,", lb="mi- ron- ton, mi- ron- ton, mi- ron- tai- ne,",
  de="mi- ron- ton, mi- ron- ton, mi- ron- tai- ne,", zh="咪 隆 咚， 咪 隆 咚， 咪 隆 呔 呐，")
VERS = [   # (le vers de sept syllabes, la chute de six syllabes)
  dict(
    fr=("Mal- brough s'en va- t-en guer- re,", "ne sait quand re- vien- dra."),
    en=("Oh, Mal- brough's off to bat- tle,", "who knows when he'll come home?"),
    it=("Mal- brough se ne va~in guer- ra,", "chi sa se tor- ne- rà."),
    lb=("De Mal- brough zitt an d'Schluech- ten,", "kee weess, op hien nach kënnt."),
    de=("Der Mal- brough zieht zum Krie- ge,", "wer weiß, wann er kehrt heim?"),
    zh=("马 尔 布 鲁 去 打 仗，", "不 知 何 时 回 来。")),
  dict(
    fr=("Il re- vien- dra z-à Pâ- ques,", "ou à la Tri- ni- té."),
    en=("He'll come a- gain at Eas- ter,", "or else at Tri- ni- ty."),
    it=("Ri- tor- ne- rà per Pa- squa,", "o per la Tri- ni- tà."),
    lb=("Hie kënnt op Ous- chter- sonn- deg,", "soss op Dräi- fal- teg- keet."),
    de=("Er kommt zu- rück zu Os- tern,", "sonst zu Drei- fal- tig- keit."),
    zh=("复 活 节 他 就 回 来，", "要 不 就 圣 三 节。")),
  dict(
    fr=("La Tri- ni- té se pas- se,", "Mal- brough ne re- vient pas."),
    en=("But Tri- ni- ty is o- ver,", "and still he's not come back."),
    it=("La Tri- ni- tà~è pas- sa- ta,", "Mal- brough non tor- na più."),
    lb=("Dat Fest ass laang e- riw- wer,", "de Mal- brough kënnt net heem."),
    de=("Das Fest ist längst vo- rü- ber,", "und Mal- brough kommt nicht heim."),
    zh=("圣 三 节 已 经 过 去，", "他 还 是 没 回 来。")),
  dict(
    fr=("Ma- da- me~à sa tour mon- te,", "si haut qu'ell' peut mon- ter."),
    en=("My la- dy climbs her tow- er,", "as high as she can climb."),
    it=("Ma- da- ma sa- le~in tor- re,", "più~in al- to che si può."),
    lb=("D'Ma- damm klëmmt op den Tuerm rop,", "sou héich si klam- me kann."),
    de=("Ma- dame steigt auf zum Tur- me,", "so hoch sie stei- gen kann."),
    zh=("夫 人 登 上 高 塔 顶，", "爬 到 最 高 地 方。")),
  dict(
    fr=("Ell' voit ve- nir son pa- ge,", "tout de noir ha- bil- lé."),
    en=("She sees her page a- com- ing,", "all dressed in mourn- ing black."),
    it=("E ve- de~il suo bel pag- gio,", "ve- sti- to tut- to~in ner."),
    lb=("Do kënnt de Page ge- rid- den,", "ganz schwaarz ass hie ge- kleet."),
    de=("Da sieht sie ih- ren Pa- gen,", "ganz schwarz ist sein Ge- wand."),
    zh=("她 看 见 侍 从 走 来，", "穿 着 一 身 黑 衣。")),
  dict(
    fr=("Mon- sieur Mal- brough est mort, _", "est mort et en- ter- ré."),
    en=("Lord Mal- brough, he has fal- len,", "is dead and laid to rest."),
    it=("Mal- brough, si- gno- ra,~è mor- to,", "e sot- to ter- ra sta."),
    lb=("De Mal- brough ass ge- stuer- wen,", "ass dout a läit am Graf."),
    de=("Herr Mal- brough ist ge- stor- ben,", "ist tot und liegt im Grab."),
    zh=("马 尔 布 鲁 已 死 去，", "已 经 埋 进 坟 墓。")),
]
COUPLETS = [{l: ' | '.join([a, REFRAIN[l], a, b, b, b]) for l, (a, b) in x.items()} for x in VERS]

CHANSON = dict(
  titre="Malbrough s'en va-t-en guerre",
  dessin='🐴',
  origine='fr',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=120,  # noires par minute
  debut=17,  # niveau 1 : « Malbrough s'en va-t-en guerre, mironton, mironton, mirontaine »
  melodie="""
    g8 | e'4 e'8 e'4 d'8 | f'4. e'8 f'8 e'8 | d'8 d'8 d'8 d'8 c'8 d'8 |
    e'4. c'4 g8 | e'4 e'8 e'4 d'8 | f'4. a'4 a'8 | g'4 e'8 f'4 d'8 |
    c'4. r4 g'8 | g'4 e'8 a'4 a'8 | g'4. r4 g'8 | g'4 e'8 a'4 a'8 |
    g'4. r4 r8""",
  doigts="1 3 3 3 2 4 3 4 3 2 2 2 2 1 2 3 2 1  3 3 3 2 3 5 5 4 2 3 2 1  4 4 2 5 5 4 4 4 2 5 5 4",
  cinq_doigts="""
    g'8 | e'4 e'8 e'4 d'8 | f'4. e'8 f'8 e'8 | d'8 d'8 d'8 d'8 c'8 d'8 |
    e'4. c'4 g'8 | e'4 e'8 e'4 d'8 | f'4. g'4 g'8 | g'4 e'8 f'4 d'8 |
    c'4. r4 g'8 | g'4 e'8 f'4 f'8 | g'4. r4 g'8 | g'4 e'8 f'4 f'8 |
    g'4. r4 r8""",
  accords="""
    N*0.5 | C*3 | F*1.5 C*1.5 | G7*3 | C*3 | C*3 | F*3 | C*1.5 G7*1.5 |
    C*3 | C*1.5 F*1.5 | C*3 | C*1.5 F*1.5 | C*3""",
  paroles=COUPLETS[0],
  couplets=COUPLETS[1:],
  niveaux={
    # La main gauche roule : un appel de trompette, puis des accords égrenés ; chaque couplet s'arrête sur sol, la fin ramène à do
    8: dict(intro=6, pedale=True,
      md=r"""
        r8 | g'4\mf e'8 a'4 a'8 | g'4. r4
        g8 | e'4 e'8 e'4 d'8 | f'4. e'8 f'8 e'8 | d'8 d'8 d'8 d'8 c'8 d'8 |
        e'4. c'4 g8 | e'4 e'8 e'4 d'8 | f'4. a'4 a'8 | g'4 e'8 f'4 d'8 |
        c'4. r4 g'8 | g'4 e'8 a'4 a'8 | g'4. r4 g'8 | g'4 e'8 a'4 a'8 |
        g'4. r4 g'8\break | g'4 e'8 f'4 d'8 | c'4.~ c'4 r8""",
      mg=r"""
        r8 | c8 e g c f a | b,8 d g g,4
        r8 | c8 e g c e g | c8 f a c e g | b,8 f g b, f g |
        c8 e g c4 r8 | c8 e g c e g | c8 f a c f a | c8 e g b, f g |
        c8 e g c4 r8 | c8 e g c f a | c8 e g c' g e | c8 e g c f a |
        b,8 d g g,4 r8 | c8 e g b, f g | <c g>4.~ <c g>4 r8"""),
    # Grands arpèges : le chant une octave plus haut, en tierces et en sixtes
    9: dict(intro=6, pedale=True,
      md=r"""
        r8 | <e'' g''>4\mf e''8 <c'' f'' a''>4 a''8 | <b' d'' g''>4. r4
        g'8 | <c'' e''>4 e''8 <c'' e''>4 d''8 | <a' c'' f''>4. e''8 f''8 e''8 | <b' d''>8 d''8 d''8 <b' d''>8 c''8 d''8 |
        <g' c'' e''>4. <e' c''>4 g'8 | <c'' e''>4 e''8 <c'' e''>4 d''8 | <a' c'' f''>4. <c'' f'' a''>4 a''8 | <e'' g''>4 e''8 <b' f''>4 d''8 |
        <e' g' c''>4. r4 g''8 | <e'' g''>4 e''8 <c'' f'' a''>4 a''8 | <c'' e'' g''>4. r4 g''8 | <e'' g''>4 e''8 <c'' f'' a''>4 a''8 |
        <b' d'' g''>4. r4 g''8\break | <e'' g''>4 e''8 <b' f''>4 d''8 | <e' g' c''>4.~ <e' g' c''>4 r8""",
      mg=r"""
        r8 | c,8 g, e f, c a | g,8 d g b4
        r8 | c,8 g, e g e g, | f,8 c a e, c g | g,8 d f b f d |
        c,8 g, e c' g e | c,8 g, e g e g, | f,8 c a c' a c | c,8 g, e g, d f |
        c,8 g, e g e c | c,8 g, e f, c a | c,8 g, e g c' e' | c,8 g, e f, c a |
        g,8 d g b d' r8 | c,8 g, e g, d f | c,8 g, e g c'4"""),
    # Concert : une fanfare, puis la marche, le chant en octaves et en accords, la basse qui saute, des traits dans les silences
    10: dict(intro=12, pedale=True,
      md=r"""
        g'8\f | c''4 g'8 c''4 e''8 | g''4. e''8 c''8 e''8 | <b' d'' g''>4 <b' d'' g''>8 <b' d'' g''>4 <b' d'' g''>8 | <b' d'' g''>4. r4
        <g g'>8 | <e' g' c'' e''>4 <e' e''>8 <e' g' c'' e''>4 <d' d''>8 | <f' a' c'' f''>4. <e' e''>8 <f' f''>8 <e' e''>8 |
        <d' f' b' d''>8 <d' d''>8 <d' d''>8 <d' f' b' d''>8 <c' c''>8 <d' d''>8 | <e' g' c'' e''>4. <c' e' g' c''>4 <g g'>8 |
        <e' g' c'' e''>4 <e' e''>8 <e' g' c'' e''>4 <d' d''>8 | <f' a' c'' f''>4. <a' c'' f'' a''>4 <a' a''>8 |
        <g' c'' e'' g''>4 <e' e''>8 <f' b' d'' f''>4 <d' d''>8 | <c' e' g' c''>4. c''16 d'' e'' f'' <g' g''>8 |
        <g' c'' e'' g''>4 <e' e''>8 <a' c'' f'' a''>4 <a' a''>8 | <g' c'' e'' g''>4. e''16 c'' g' e' <g' g''>8 |
        <g' c'' e'' g''>4 <e' e''>8 <a' c'' f'' a''>4 <a' a''>8 | <g' b' d'' g''>4. d''16 b' g' d' <g' g''>8\break |
        <g' c'' e'' g''>4\ff <e' e''>8 <f' b' d'' f''>4 <d' d''>8 |
        <c' e' g' c''>8 e'16 g' c'' e'' \ottava #1 g'' c''' e''' g''' c''''8 \ottava #0 | <e' g' c'' e''>4.-> <c' e' g' c''>4.->""",
      mg=r"""
        r8 | <c g c'>4. <c g c'>4. | <c e g>4. <c e g>4. | <g, d g>4 <g, d g>8 <g, d g>4 <g, d g>8 | <g,, g,>4. r4
        r8 | <c, c>4 <e g c'>8 <g,, g,>4 <e g c'>8 | <f,, f,>4 <f a c'>8 <c, c>4 <e g c'>8 |
        <g,, g,>4 <f g b>8 <d, d>4 <f g b>8 | <c, c>4 <e g c'>8 <g,, g,>4 r8 |
        <c, c>4 <e g c'>8 <g,, g,>4 <e g c'>8 | <f,, f,>4 <f a c'>8 <c, c>4 <f a c'>8 |
        <g,, g,>4 <e g c'>8 <g,, g,>4 <f g b>8 | <c, c>4 <e g>8 <c, g,>4 r8 |
        <c, c>4 <e g c'>8 <f,, f,>4 <f a c'>8 | <c, c>4 <e g c'>8 <g,, g,>4 r8 |
        <e,, e,>4 <e g c'>8 <f,, f,>4 <f a c'>8 | <g,, g,>4 <d g b>8 <g,, g,>4 r8 |
        <g,, g,>4 <e g c'>8 <g,, g,>4 <f g b>8 |
        <c, c>4 <e g c'>8 <c e g c'>4. | <c, g, c>4.-> <c,, c,>4.->"""),
  },
)
