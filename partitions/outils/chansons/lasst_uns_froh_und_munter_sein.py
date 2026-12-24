# Lasst uns froh und munter sein
CHANSON = dict(
  titre='Lasst uns froh und munter sein',
  dessin='🎅',
  origine='de',
  mesure='4/4',
  tempo=115,  # noires par minute
  debut=9,  # niveau 1 : la première phrase (« Lasst uns froh und munter sein »)
  melodie="""
    g'4 g'4 g'8 a'8 g'8 f'8 | e'4 e'4 e'4 r4 | f'4 f'4 f'8 g'8 f'8 e'8 | d'4 d'4 d'4 r4 |
    c'4 d'4 e'4 f'4 | g'8 a'8 g'8 a'8 g'4 r4 | c''4 g'4 g'8 a'8 g'8 f'8 | e'4 d'4 g'4 r4 |
    c''4 g'4 g'8 a'8 g'8 f'8 | e'4 d'4 c'4 r4""",
  # la main posée de ré à la (pouce sur ré) ; le pouce passe sous la main pour monter au la, le 3 passe par-dessus pour finir
  doigts="4 4 4 5 4 3 2 2 2 3 3 3 4 3 2 1 1 1 1 2 3 1 2 3 2 3 2 5 2 2 3 2 1 3 2 5 5 2 2 3 2 1 3 2 1",
  # cinq doigts posés de do à sol, la main ne bouge pas : les la sont repliés sur le sol, le do aigu aussi
  cinq_doigts="""
    g'4 g'4 g'8 g'8 g'8 f'8 | e'4 e'4 e'4 r4 | f'4 f'4 f'8 g'8 f'8 e'8 | d'4 d'4 d'4 r4 |
    c'4 d'4 e'4 f'4 | g'8 g'8 g'8 g'8 g'4 r4 | g'4 g'4 g'8 g'8 g'8 f'8 | e'4 d'4 g'4 r4 |
    g'4 g'4 g'8 g'8 g'8 f'8 | e'4 d'4 c'4 r4""",
  doigts_cinq="5 5 5 5 5 4 3 3 3 4 4 4 5 4 3 2 2 2 1 2 3 4 5 5 5 5 5 5 5 5 5 5 4 3 2 5 5 5 5 5 5 4 3 2 1",
  accords="""
    C*2 G7*2 | C*4 | G7*4 | G7*4 | C*4 | C*4 | C*2 G7*2 | C*1 G7*1 C*2 |
    C*2 G7*2 | C*1 G7*1 C*2""",
  paroles=dict(
    fr="""
      Chan- tons tous, _ le _ cœur con- tent, |
      ré- jou- is- _ sons- _ nous gaie- ment~! |
      Chan- tons, chan- tons, tra- la- la- la- la~! |
      Bien- tôt, Ni- co- las _ se- ra là~! |
      Bien- tôt, Ni- co- las _ se- ra là~!""",
    en="""
      Let us all _ be _ full of cheer, |
      glad at heart, _ for _ joy is near~! |
      Mer- ry, mer- ry, tra- la- la- la- la~! |
      Soon Saint Ni- cho- las _ will be here~! |
      Soon Saint Ni- cho- las _ will be here~!""",
    it="""
      Su, can- tia- _ mo~in _ al- le- gria, |
      tut- ti~in- sie- _ me~in _ com- pa- gnia~! |
      Lie- ti, lie- ti, tra- la- la- la- la~! |
      Pre- sto San Ni- co- _ la ver- rà~! |
      Pre- sto San Ni- co- _ la ver- rà~!""",
    lb="""
      Loosst eis frou _ a _ mon- ter sinn, |
      well mir all _ sou _ gléck- lech sinn~! |
      Lësch- teg, lësch- teg, tra- le- ra- le- ra~! |
      Bal ass de Klee- schens- _ o- wend do~! |
      Bal ass de Klee- schens- _ o- wend do~!""",
    de="""
      Lasst uns froh _ und _ mun- ter sein |
      und uns recht _ von _ Her- zen freun~! |
      Lus- tig, lus- tig, tra- le- ra- le- ra~! |
      Bald ist Ni- ko- laus- _ a- bend da~! |
      Bald ist Ni- ko- laus- _ a- bend da~!""",
    zh="""
      让 我 们 大 家 快 乐 欢 喜， |
      一 起 来 尽 情 欢 笑 歌 唱！ |
      高 高 兴 兴， 啦 啦 啦 啦 啦！ |
      圣 尼 古 拉 之 夜 就 要 到！ |
      圣 尼 古 拉 之 夜 就 要 到！""",
  ),
  couplets=[
    dict(
      fr="""
        Je mets mon _ as- _ siet- te là, |
        Ni- co- las _ la _ rem- pli- ra. |
        Chan- tons, chan- tons, tra- la- la- la- la~! |
        Bien- tôt, Ni- co- las _ se- ra là~! |
        Bien- tôt, Ni- co- las _ se- ra là~!""",
      en="""
        Then I'll put _ my _ plate out there, |
        Ni- cho- las _ will _ leave his share. |
        Mer- ry, mer- ry, tra- la- la- la- la~! |
        Soon Saint Ni- cho- las _ will be here~! |
        Soon Saint Ni- cho- las _ will be here~!""",
      it="""
        Met- to~il piat- _ to _ pro- prio qua, |
        Ni- co- la _ lo _ riem- pi- rà. |
        Lie- ti, lie- ti, tra- la- la- la- la~! |
        Pre- sto San Ni- co- _ la ver- rà~! |
        Pre- sto San Ni- co- _ la ver- rà~!""",
      lb="""
        Mäin Tel- ler _ stel- _ len ech op, |
        Klee- sche leet _ mer _ ep- pes drop. |
        Lësch- teg, lësch- teg, tra- le- ra- le- ra~! |
        Bal ass de Klee- schens- _ o- wend do~! |
        Bal ass de Klee- schens- _ o- wend do~!""",
      de="""
        Dann stell ich _ den _ Tel- ler auf, |
        Nik- laus legt _ ge- _ wiss was drauf. |
        Lus- tig, lus- tig, tra- le- ra- le- ra~! |
        Bald ist Ni- ko- laus- _ a- bend da~! |
        Bald ist Ni- ko- laus- _ a- bend da~!""",
      zh="""
        我 把 我 的 小 盘 子 摆 好， |
        尼 古 拉 一 定 会 放 礼 物。 |
        高 高 兴 兴， 啦 啦 啦 啦 啦！ |
        圣 尼 古 拉 之 夜 就 要 到！ |
        圣 尼 古 拉 之 夜 就 要 到！""",
    ),
    dict(
      fr="""
        Quand je dors, _ je _ rê- ve~à lui~: |
        Ni- co- las _ vient _ dans la nuit. |
        Chan- tons, chan- tons, tra- la- la- la- la~! |
        Bien- tôt, Ni- co- las _ se- ra là~! |
        Bien- tôt, Ni- co- las _ se- ra là~!""",
      en="""
        When I sleep, _ I _ dream at night~: |
        Ni- cho- las _ brings _ me de- light. |
        Mer- ry, mer- ry, tra- la- la- la- la~! |
        Soon Saint Ni- cho- las _ will be here~! |
        Soon Saint Ni- cho- las _ will be here~!""",
      it="""
        Quan- do dor- _ mo, _ so- gno che |
        Ni- co- la _ vie- _ ne da me. |
        Lie- ti, lie- ti, tra- la- la- la- la~! |
        Pre- sto San Ni- co- _ la ver- rà~! |
        Pre- sto San Ni- co- _ la ver- rà~!""",
      lb="""
        Wann ech schlo- _ fen, _ dree- men ech~: |
        Klee- schen huet _ eng _ Saach fir mech. |
        Lësch- teg, lësch- teg, tra- le- ra- le- ra~! |
        Bal ass de Klee- schens- _ o- wend do~! |
        Bal ass de Klee- schens- _ o- wend do~!""",
      de="""
        Wenn ich schlaf, _ dann _ träu- me ich~: |
        Jetzt bringt Nik- _ laus _ was für mich. |
        Lus- tig, lus- tig, tra- le- ra- le- ra~! |
        Bald ist Ni- ko- laus- _ a- bend da~! |
        Bald ist Ni- ko- laus- _ a- bend da~!""",
      zh="""
        我 睡 着 以 后 做 个 好 梦， |
        梦 见 尼 古 拉 送 来 礼 物。 |
        高 高 兴 兴， 啦 啦 啦 啦 啦！ |
        圣 尼 古 拉 之 夜 就 要 到！ |
        圣 尼 古 拉 之 夜 就 要 到！""",
    ),
    dict(
      fr="""
        Le ma- tin, _ à _ mon ré- veil, |
        je cours voir _ quel- _ le mer- veille~! |
        Chan- tons, chan- tons, tra- la- la- la- la~! |
        Hier, Saint Ni- co- las _ é- tait là~! |
        Hier, Saint Ni- co- las _ é- tait là~!""",
      en="""
        When I wake _ at _ break of day, |
        to my plate _ I _ run straight- way. |
        Mer- ry, mer- ry, tra- la- la- la- la~! |
        Now Saint Ni- cho- las _ has been here~! |
        Now Saint Ni- cho- las _ has been here~!""",
      it="""
        Quan- do poi _ mi _ sve- glie- rò, |
        al mio piat- _ to _ cor- re- rò. |
        Lie- ti, lie- ti, tra- la- la- la- la~! |
        Ie- ri San Ni- co- _ la fu qua~! |
        Ie- ri San Ni- co- _ la fu qua~!""",
      lb="""
        Wann ech mue- _ res _ waak- reg ginn, |
        wëll ech gläich _ beim _ Tel- ler sinn. |
        Lësch- teg, lësch- teg, tra- le- ra- le- ra~! |
        Lo war de Klee- schens- _ o- wend do~! |
        Lo war de Klee- schens- _ o- wend do~!""",
      de="""
        Wenn ich auf- _ ge- _ stan- den bin, |
        lauf ich schnell _ zum _ Tel- ler hin. |
        Lus- tig, lus- tig, tra- le- ra- le- ra~! |
        Nun war Ni- ko- laus- _ a- bend da~! |
        Nun war Ni- ko- laus- _ a- bend da~!""",
      zh="""
        等 到 早 晨 我 一 起 了 床， |
        就 赶 快 跑 去 看 小 盘 子。 |
        高 高 兴 兴， 啦 啦 啦 啦 啦！ |
        圣 尼 古 拉 之 夜 已 来 到！ |
        圣 尼 古 拉 之 夜 已 来 到！""",
    ),
    dict(
      fr="""
        Ni- co- las _ est _ no- tre~a- mi, |
        on lui dit _ cent _ fois mer- ci. |
        Chan- tons, chan- tons, tra- la- la- la- la~! |
        Hier, Saint Ni- co- las _ é- tait là~! |
        Hier, Saint Ni- co- las _ é- tait là~!""",
      en="""
        Ni- cho- las, _ so _ good and kind, |
        thanks e- nough _ we _ ne- ver find. |
        Mer- ry, mer- ry, tra- la- la- la- la~! |
        Now Saint Ni- cho- las _ has been here~! |
        Now Saint Ni- cho- las _ has been here~!""",
      it="""
        Ni- co- la _ è _ buo- no, sì, |
        gra- zie mil- _ le _ o- gni dì~! |
        Lie- ti, lie- ti, tra- la- la- la- la~! |
        Ie- ri San Ni- co- _ la fu qua~! |
        Ie- ri San Ni- co- _ la fu qua~!""",
      lb="""
        Klee- schen ass _ e _ gud- de Mann, |
        deem een ëm- _ mer _ dan- ke kann. |
        Lësch- teg, lësch- teg, tra- le- ra- le- ra~! |
        Lo war de Klee- schens- _ o- wend do~! |
        Lo war de Klee- schens- _ o- wend do~!""",
      de="""
        Nik- laus ist _ ein _ gu- ter Mann, |
        dem man nicht _ g'nug _ dan- ken kann. |
        Lus- tig, lus- tig, tra- le- ra- le- ra~! |
        Nun war Ni- ko- laus- _ a- bend da~! |
        Nun war Ni- ko- laus- _ a- bend da~!""",
      zh="""
        尼 古 拉 是 个 大 好 人 啊， |
        怎 么 感 谢 他 都 不 够 多。 |
        高 高 兴 兴， 啦 啦 啦 啦 啦！ |
        圣 尼 古 拉 之 夜 已 来 到！ |
        圣 尼 古 拉 之 夜 已 来 到！""",
    ),
  ],
  niveaux={
    # La main gauche roule : basse d'Alberti
    8: dict(pedale=True,
      md=r"""
        g'4\mf g' g'8 a' g' f' | e'4 e' e' r | f'4 f' f'8 g' f' e' | d'4 d' d' r |
        c'4\p d' e' f' | g'8\< a' g' a' g'4\! r | c''4\f g' g'8 a' g' f' | e'4 d' g' r |
        c''4\mf g' g'8 a' g' f' | e'4 d' c' r""",
      mg=r"""
        c8 g e g b, g f g | c8 g e g c g e g | b,8 g f g b, g f g | b,8 g d g b, g f g |
        c8 g e g c g e g | c8 g e g c g e g | c8 g e g b, g f g | c8 g b, g c g e g |
        c8 g e g b, g f g | c8 g b, g <c e g>4 r"""),
    # Grands arpèges : le chant en tierces, deux mesures d'introduction et de fin
    9: dict(pedale=True, intro=8,
      md=r"""
        c''4\mf g' g'8 a' g' f' | e'4 d' <b d' g'>2 |
        <e' g'>4\mf <e' g'> <e' g'>8 <f' a'> <e' g'> <d' f'> | <c' e'>4 <c' e'> <c' e'> r |
        <d' f'>4 <d' f'> <d' f'>8 <e' g'> <d' f'> <c' e'> | <b d'>4 <b d'> <b d'> r |
        c'4\p d' <c' e'> <d' f'> | <e' g'>8\< <f' a'> <e' g'> <f' a'> <e' g'>4\! r |
        <e' g' c''>4\f <e' g'> <e' g'>8 <f' a'> <e' g'> <d' f'> | <c' e'>4 <b d'> <e' g'> r |
        <e' g' c''>4 <e' g'> <e' g'>8 <f' a'> <e' g'> <d' f'> | <c' e'>4 <b d'> <e g c'> r |
        g'8\mf a' g' a' g'4 <e'' g'' c'''>-. | <e' g' c''>1""",
      mg=r"""
        c,8 g, e g g,, d, b, d | c,8 g, g,, d, g,2 |
        c,8 g, e g g,, d, b, d | c,8 g, c e g e c g, |
        g,,8 d, g, b, d f d b, | g,,8 d, g, b, d b, g, d, |
        c,8 g, c e g e c g, | c,8 g, e g e g, c, g, |
        c,8 g, e g g,, d, b, d | c,8 g, g,, f, c, g, e4 |
        c,8 g, e g g,, d, b, d | c,8 g, g,, f, <c, g, c>4 r |
        c,8 g, c e g4 <c g>-. | <c, c>1"""),
    # Concert : des grelots de traîneau en introduction, le chant en grands accords et en octaves sur une basse qui saute,
    # le refrain piqué puis éclatant, et une fin qui grimpe tout en haut du clavier
    10: dict(tempo=120, pedale=True, intro=16,
      md=r"""
        g''8\mf e'' g'' e'' g''16 a'' g'' f'' e''8 c'' | f''8 d'' f'' d'' f''16 g'' f'' e'' d''8 b' |
        c''16\< d'' e'' f'' g'' a'' b'' c''' d'''8 c''' b'' a'' | g''4 <b' d'' g''> <b' d'' f'' g''>2\! |
        <g' c'' e'' g''>4\f <g' c'' e'' g''> <g' g''>8 <a' a''> <g' g''> <f' f''> | <e' g' c'' e''>4 <e' g' c'' e''> <e' g' c'' e''>8 g''16 e'' c''8 g' |
        <f' b' d'' f''>4 <f' b' d'' f''> <f' f''>8 <g' g''> <f' f''> <e' e''> | <d' f' b' d''>4 <d' f' b' d''> <d' f' b' d''>8 g''16 f'' d''8 b' |
        c''8\mp-. e''-. d''-. f''-. e''-. g''-. f''-. a''-. | <e'' g''>8\< <f'' a''> <e'' g''> <f'' a''> <e'' g''>4 g''16 a'' b'' c'''\! |
        <c'' e'' g'' c'''>4\f <g' c'' e'' g''> <g' g''>8 <a' a''> <g' g''> <f' f''> | <e' g' c'' e''>4 <d' f' b' d''> <g' c'' e'' g''> <g'' c''' e''' g'''>-. |
        <c'' e'' g'' c'''>4 <g' c'' e'' g''> <g' g''>8 <a' a''> <g' g''> <f' f''> | <e' g' c'' e''>4 <d' f' b' d''> <c' e' g' c''> r |
        <e'' g''>8\mf <f'' a''> <e'' g''> <f'' a''> <e'' g''>4 <e''' g'''>-. | <c'' c'''>4\f <g' g''> <g' g''>8 <a' a''> <g' g''> <f' f''> |
        <e' g' c'' e''>4\< <d' f' b' d''> c''16 e'' g'' c''' e''' g''' c''''8\! | <c'' e'' g'' c'''>4\ff r <c' e' g' c''>2->""",
      mg=r"""
        c8 <e g> g, <e g> c <e g> g, <e g> | d8 <f g> g, <f g> b, <f g> g, <f g> |
        c8 <e g> e <g c'> f <a c'> fis <a c'> | g4 g, <g,, g,>2 |
        <c, c>4 <e g c'> <g,, g,> <f g b> | <c, c>4 <e g c'> <g,, g,> <e g c'> |
        <g,, g,>4 <f g b> <d, d> <f g b> | <g,, g,>4 <f g b> <g,, g,>8 <g, g> <a,, a,> <b,, b,> |
        <c e g>4-. <b, d g>-. <c e g>-. <a, c f>-. | g,4 <e g c'> g, <f g b> |
        <c, c>4 <e g c'> <g,, g,> <f g b> | <c, c>4 <g,, g,> <c, c>8 g, c e |
        <a,, a,>4 <e a c'> <g,, g,> <f g b> | <c, c>4 <g,, g,> <c, g, c> r |
        <c, c>2 <c g>4 <c' e'>-. | <a,, a,>4 <e a c'> <g,, g,> <f g b> |
        <c, c>4 <g,, g,> <c, c>2 | <c g c'>4 r <c,, c,>2"""),
  },
)
