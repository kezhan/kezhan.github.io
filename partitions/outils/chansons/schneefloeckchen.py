# Schneeflöckchen, Weißröckchen (mélodie populaire allemande ; paroles d'après Hedwig Haberkern, 1869)
CHANSON = dict(
  titre='Schneeflöckchen, Weißröckchen',
  dessin='❄️',
  origine='de',
  mesure='3/4',
  levee=1,  # en noires
  tempo=100,  # noires par minute
  debut=13,  # niveau 1 : « Schneeflöckchen, Weißröckchen, wann kommst du geschneit? »
  melodie="""
    e'8 f'8 | g'4 g'4 a'4 | d'4 d'4 d'8 e'8 | f'4 f'4 g'4 |
    e'2 e'8 f'8 | g'4 g'4 c''4 | b'4 a'4 g'8 f'8 | e'4 f'4 d'4 |
    c'2 r4""",
  doigts="2 3 4 4 5 1 1 1 2 3 3 4 2 1 2 3 3 5 4 3 2 1 3 4 2 1",
  # la main reste posée sur ré-la ; elle ne descend d'une touche que pour les quatre dernières notes
  cinq_doigts="""
    e'8 f'8 | g'4 g'4 a'4 | d'4 d'4 d'8 e'8 | f'4 f'4 g'4 |
    e'2 e'8 f'8 | g'4 g'4 a'4 | a'4 a'4 g'8 f'8 | e'4 f'4 d'4 |
    c'2 r4""",
  doigts_cinq="2 3 4 4 5 1 1 1 2 3 3 4 2 2 3 4 4 5 5 5 4 3 3 4 2 1",
  accords="""
    N*1 | C*3 | G7*3 | G7*3 | C*3 | C*3 | G7*3 | C*1 G7*2 |
    C*3""",
  paroles=dict(
    fr="""
        Flo- _ con, ro- be blan- che, quand _ tom- bes- tu donc~? |
        Tu _ vis dans les nua- ges, tu _ viens de si loin.""",
    en="""
        Oh _ snow- flake, white snow- flake, how _ soon will you fall? |
        You _ live in the cloud- land, so _ far from us all.""",
    it="""
        Fioc- _ chet- to bian- chet- to, tu _ quan- do ver- rai? |
        Tu _ stai fra le nu- bi, lon- _ ta- no las- sù.""",
    lb="""
        Kleng _ Schnéi- flack, wäiss Schnéi- flack, wéi- ni kënns de ge- schneit? |
        An _ Wol- le- ke wunns de, däi _ Wee ass sou wäit.""",
    de="""
        Schnee- _ flöck- chen, Weiß- röck- chen, wann _ kommst du ge- schneit? |
        Du _ wohnst in den Wol- ken, dein _ Weg ist so weit.""",
    zh="""
        小 小 雪 花 白 裙 子， 什 么 时 候 飘 来？ |
        你 的 家 在 云 朵 里， 路 途 多 么 遥 远。""",
  ),
  couplets=[
    dict(
      fr="""
        Viens _ près de la vi- tre, é- _ toi- le jo- lie, |
        tu _ peins fleurs et feuil- les, on _ t'ai- me si fort.""",
      en="""
        Come _ sit at my win- dow, you _ love- li- est star, |
        paint _ flow- ers and leaves here, how _ wel- come you are.""",
      it="""
        Vien, _ po- sa- ti~al ve- tro, stel- _ li- na gen- til, |
        fai _ fo- glie~e fio- ret- ti, sei _ ca- ra~al mio cuor.""",
      lb="""
        Komm, _ sëtz dech un d'Fëns- ter, du _ glën- ne- ge Stär, |
        mools _ Blum- men a Blie- der, mir _ hunn dech sou gär.""",
      de="""
        Komm, _ setz dich ans Fens- ter, du _ lieb- li- cher Stern, |
        malst _ Blu- men und Blät- ter, wir _ ha- ben dich gern.""",
      zh="""
        请 你 坐 到 窗 台 上， 可 爱 的 小 星 星， |
        画 出 花 朵 和 叶 子， 我 们 多 喜 欢 你。"""),
    dict(
      fr="""
        Flo- _ con, tu re- cou- vres les _ fleurs du jar- din, |
        et _ tou- tes s'en- dor- ment en _ paix sous le ciel.""",
      en="""
        Oh _ snow- flake, you co- ver the _ flow- ers be- low, |
        and _ safe- ly they slum- ber in _ peace 'neath the snow.""",
      it="""
        Fioc- _ chet- to, tu co- pri i _ fio- ri quag- giù, |
        e _ dor- mon si- cu- ri nel- la pa- ce del ciel.""",
      lb="""
        Kleng _ Schnéi- flack, du decks eis all _ Blim- mer- cher zou, |
        da _ schlo- fe se sé- cher an _ himm- le- scher Rou.""",
      de="""
        Schnee- _ flöck- chen, du deckst uns die _ Blü- me- lein zu, |
        dann _ schla- fen sie si- cher in _ himm- li- scher Ruh.""",
      zh="""
        小 小 雪 花 你 盖 住 地 上 朵 朵 小 花， |
        它 们 睡 得 真 安 稳， 像 在 天 堂 一 样。"""),
    dict(
      fr="""
        Flo- _ con, ro- be blan- che, des- _ cends au val- lon~: |
        on _ fait un bon- hom- me, des _ bou- les de neige.""",
      en="""
        Oh _ snow- flake, white snow- flake, come _ down to our dell, |
        we'll _ build us a snow- man and _ snow- balls as well.""",
      it="""
        Fioc- _ chet- to bian- chet- to, scen- di~a val- le da noi: |
        fac- _ cia- mo~un pu- paz- zo, poi _ pal- le ti- riam.""",
      lb="""
        Kleng _ Schnéi- flack, wäiss Schnéi- flack, komm bei eis an den Dall, |
        mir _ bau- en de Schnéi- mann a _ wer- fen de Ball.""",
      de="""
        Schnee- _ flöck- chen, Weiß- röck- chen, komm _ zu uns ins Tal, |
        dann _ bau'n wir den Schnee- mann und _ wer- fen den Ball.""",
      zh="""
        小 小 雪 花 白 裙 子， 飘 到 山 谷 里 来， |
        我 们 一 起 堆 雪 人， 还 要 打 打 雪 仗。"""),
  ],
  niveaux={
    # la main gauche roule en croches, toujours sous le chant
    8: dict(pedale=True, doigts="2 3 4 4 5 1 1 1 2 3 3 4 2 1 2 3 3 5 4 3 2 1 3 4 2 1",
      md=r"""
        e'8\mp f'8 | g'4 g'4 a'4 | d'4 d'4 d'8 e'8 | f'4 f'4 g'4 |
        e'2 e'8\mf f'8 | g'4 g'4 c''4 | b'4 a'4 g'8 f'8 | e'4\> f'4 d'4 |
        c'2\p r4""",
      mg=r"""
        r4 | c8 g e g e g | b,8 g d g d g | b,8 g f g f g |
        c8 g e g e g | c8 g e g e g | b,8 g f g d g | c8 g b, g g, f |
        c8 g e g c4"""),
    # le chant une octave plus haut, doublé à la tierce ou à la sixte, sur de grands arpèges
    9: dict(pedale=True,
      md=r"""
        e''8\mp f''8 | <e'' g''>4 <e'' g''>4 <c'' a''>4 | <b' d''>4 <b' d''>4 d''8 e''8 | <d'' f''>4 <d'' f''>4 <b' g''>4 |
        <c'' e''>2 e''8\mf f''8 | <e'' g''>4 <e'' g''>4 <e'' c'''>4 | <d'' b''>4 <c'' a''>4 g''8 f''8 | <c'' e''>4\> <d'' f''>4 <b' d''>4 |
        <e' g' c''>2\p r4""",
      mg=r"""
        r4 | c,8 g, e g c' g | g,8 d f b f d | g,8 d f b d' b |
        c,8 g, e g c' g | e,8 c g c' g c | g,8 d f b f d | c,8 c g, d f b |
        c,8 g, e g c'4"""),
    # Concert : les flocons tombent de très haut, le chant d'abord tendre puis en grands accords, et la neige retombe pour finir
    10: dict(tempo=96, intro=12, pedale=True,
      md=r"""
        r4 |
        \ottava #1 e'''8\p( c''' g'' e''' c''' g'') | d'''8( b'' g'' f''' d''' b'') | f'''8( d''' b'' g'' f'' d'') |
        \ottava #0 <e'' c'''>2 e'8\mp f'8 |
        <c' e' g'>4 <e' g'>4 <c' f' a'>4 | <a d'>4 <a d'>4 d'8 e'8 | <b d' f'>4 <d' f'>4 <b f' g'>4 |
        <c' e'>2 e''8\mf f''8 | <g' c'' e'' g''>4 <c'' e'' g''>4 <e'' g'' c'''>4 | <d'' g'' b''>4 <d'' f'' a''>4 g''8 f''8 |
        <g' c'' e''>4\> <a' d'' f''>4 <f' b' d''>4 | <e' g' c''>2\mp r4 |
        r2 g''8\p( f'') | \ottava #1 <c''' e'''>4 <d''' f'''>4 <b'' d'''>4 | <e''' g''' c''''>2. |
        g'''8\pp( e''' c''' g'' e'' c'') \ottava #0 | <e' g' c''>2.\fermata""",
      mg=r"""
        \clef treble r4 |
        <c' g'>2. | <b g'>2. | <g f'>2. |
        \clef bass <c g c'>2 r4 |
        c,8 g, e g e g, | d,8 a, d f d a, | g,,8 g, d f d g, |
        c,8 g, e g e c | c,8 g, e g c' e' | g,,8 d, b, f b d' |
        e,8 c f, d g, f | c,8 g, e g c'4 |
        <c g>2. | <e c'>4 <f d'>4 <g f'>4 | c8 g c' e' g' e' |
        <c g c'>2. | <c, c>2.\fermata"""),
  },
)
