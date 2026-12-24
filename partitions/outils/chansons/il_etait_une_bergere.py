# Il était une bergère
CHANSON = dict(
  titre='Il était une bergère',
  dessin='👩\u200d🌾',
  origine='fr',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=100,  # noires par minute
  debut=16,  # niveau 1 : jusqu'à « petit patapon »
  melodie="""
    g8 | c'4 d'8 e'4 d'8 | c'4. g4 g8 | a4 a8 g8 g8 g8 |
    a4 a8 g4 g8 | c'4 d'8 e'4 d'8 | c'4. g4 g'8 | e'4 c'8 d'4 b8 |
    c'4 c'8 c'4 g'8 | e'4 c'8 d'4 b8 | c'4. r4.""",
  doigts="1 2 3 4 3 2 1 1 2 2 1 1 1 2 2 1 1 2 3 4 3 2 1 5 4 2 3 1 2 2 2 5 4 2 3 1 2",
  # tout sous cinq doigts, do-sol : les sol, la et si graves sont repliés sur do et ré
  cinq_doigts="""
    c'8 | c'4 d'8 e'4 d'8 | c'4. c'4 c'8 | d'4 d'8 c'8 c'8 c'8 |
    d'4 d'8 c'4 c'8 | c'4 d'8 e'4 d'8 | c'4. c'4 g'8 | e'4 c'8 d'4 d'8 |
    c'4 c'8 c'4 g'8 | e'4 c'8 d'4 d'8 | c'4. r4.""",
  accords="""
    N*0.5 | C*3 | C*3 | F*1.5 C*1.5 | F*1.5 C*1.5 | C*3 | C*3 | C*1.5 G7*1.5 |
    C*3 | C*1.5 G7*1.5 | C*3""",
  paroles=dict(
    fr="""
        Il é- tait un' ber- gè- re, | et ron, ron, ron, pe- tit pa- ta- pon,
        il é- tait un' ber- gè- re, | qui gar- dait ses mou- tons, | ron, ron,
        qui gar- dait ses mou- tons.""",
    en="""
        A lit- tle shep- herd mai- den, | and ron, ron, ron, pe- tit pa- ta- pon,
        a lit- tle shep- herd mai- den | was watch- ing o'er her sheep, | ron, ron,
        was watch- ing o'er her sheep.""",
    it="""
        La bel- la pa- sto- rel- la, | e ron, ron, ron, pe- tit pa- ta- pon,
        la bel- la pa- sto- rel- la | ba- da- va~al greg- ge suo, | ron, ron,
        ba- da- va~al greg- ge suo.""",
    lb="""
        E léift klengt Schéi- fer- meed- chen, | a ron, ron, ron, pe- tit pa- ta- pon,
        e léift klengt Schéi- fer- meed- chen, | dat hitt seng Schof um Feld, | ron, ron,
        dat hitt seng Schof um Feld.""",
    de="""
        Ein jun- ges Schä- fer- mäd- chen, | und ron, ron, ron, pe- tit pa- ta- pon,
        ein jun- ges Schä- fer- mäd- chen, | das hü- tet' ih- re Schaf', | ron, ron,
        das hü- tet' ih- re Schaf'.""",
    zh="""
        从 前 有 个 牧 羊 女， | 咕 噜 噜 噜， 啪 嗒 啪 嗒 砰，
        从 前 有 个 牧 羊 女， | 放 着 她 的 小 羊， | 噜， 噜，
        放 着 她 的 小 羊。""",
  ),
  # les couplets 2 à 6 : l'histoire jusqu'au chaton (la chanson en a d'autres, la confession, que l'on ne chante guère aux enfants)
  # au dernier couplet, la bergère « tua » son chaton : ici elle le gronde, et au quatrième « tu auras du bâton » devient « je te dirai non, non » (Kezhan, 24/12/2026 : adoucir pour les enfants)
  couplets=[
    dict(
      fr="""
        El- le fit un fro- ma- ge, | et ron, ron, ron, pe- tit pa- ta- pon,
        el- le fit un fro- ma- ge, | du lait de ses mou- tons, | ron, ron,
        du lait de ses mou- tons.""",
      en="""
        She made a cheese for sup- per, | and ron, ron, ron, pe- tit pa- ta- pon,
        she made a cheese for sup- per, | with milk from all her sheep, | ron, ron,
        with milk from all her sheep.""",
      it="""
        Fa- ce- va~un bel for- mag- gio, | e ron, ron, ron, pe- tit pa- ta- pon,
        fa- ce- va~un bel for- mag- gio, | col lat- te dei mon- ton, | ron, ron,
        col lat- te dei mon- ton.""",
      lb="""
        Et mécht e Kéis fir z'ies- sen, | a ron, ron, ron, pe- tit pa- ta- pon,
        et mécht e Kéis fir z'ies- sen, | aus Mël- lech vun de Schof, | ron, ron,
        aus Mël- lech vun de Schof.""",
      de="""
        Sie mach- te ei- nen Kä- se, | und ron, ron, ron, pe- tit pa- ta- pon,
        sie mach- te ei- nen Kä- se, | aus ih- rer Scha- fe Milch, | ron, ron,
        aus ih- rer Scha- fe Milch.""",
      zh="""
        她 做 了 一 块 奶 酪， | 咕 噜 噜 噜， 啪 嗒 啪 嗒 砰，
        她 做 了 一 块 奶 酪， | 用 的 是 绵 羊 奶， | 噜， 噜，
        用 的 是 绵 羊 奶。""",
    ),
    dict(
      fr="""
        Le chat qui la re- gar- de, | et ron, ron, ron, pe- tit pa- ta- pon,
        le chat qui la re- gar- de, | d'un pe- tit air fri- pon, | ron, ron,
        d'un pe- tit air fri- pon.""",
      en="""
        The cat sat by and watched her, | and ron, ron, ron, pe- tit pa- ta- pon,
        the cat sat by and watched her, | with such a rogu- ish look, | ron, ron,
        with such a rogu- ish look.""",
      it="""
        Il gat- to la guar- da- va, | e ron, ron, ron, pe- tit pa- ta- pon,
        il gat- to la guar- da- va, | con a- ria da bric- con, | ron, ron,
        con a- ria da bric- con.""",
      lb="""
        Seng Kaz, déi kuckt em no do, | a ron, ron, ron, pe- tit pa- ta- pon,
        seng Kaz, déi kuckt em no do, | mat en- gem fre- che Bléck, | ron, ron,
        mat en- gem fre- che Bléck.""",
      de="""
        Das Kätz- chen saß und schau- te, | und ron, ron, ron, pe- tit pa- ta- pon,
        das Kätz- chen saß und schau- te, | mit schel- mi- schem Ge- sicht, | ron, ron,
        mit schel- mi- schem Ge- sicht.""",
      zh="""
        小 猫 在 旁 边 看 着， | 咕 噜 噜 噜， 啪 嗒 啪 嗒 砰，
        小 猫 在 旁 边 看 着， | 一 副 调 皮 模 样， | 噜， 噜，
        一 副 调 皮 模 样。""",
    ),
    dict(
      fr="""
        Si tu y mets la pat- te, | et ron, ron, ron, pe- tit pa- ta- pon,
        si tu y mets la pat- te, | je te di- rai non, non, | ron, ron,
        je te di- rai non, non.""",
      en="""
        If e'er you put your paw in, | and ron, ron, ron, pe- tit pa- ta- pon,
        if e'er you put your paw in, | I'll have to tell you no, | ron, ron,
        I'll have to tell you no.""",
      it="""
        Se met- ti qui la zam- pa, | e ron, ron, ron, pe- tit pa- ta- pon,
        se met- ti qui la zam- pa, | io ti di- rò di no, | ron, ron,
        io ti di- rò di no.""",
      lb="""
        A kënns du mat der Patt drun, | a ron, ron, ron, pe- tit pa- ta- pon,
        a kënns du mat der Patt drun, | da so- en ech dir nee, | ron, ron,
        da so- en ech dir nee.""",
      de="""
        Und rührst du mit der Pfo- te, | und ron, ron, ron, pe- tit pa- ta- pon,
        und rührst du mit der Pfo- te, | dann sag' ich dir nein, nein, | ron, ron,
        dann sag' ich dir nein, nein.""",
      zh="""
        你 要 敢 伸 出 爪 子， | 咕 噜 噜 噜， 啪 嗒 啪 嗒 砰，
        你 要 敢 伸 出 爪 子， | 我 就 要 说 不 行， | 噜， 噜，
        我 就 要 说 不 行。""",
    ),
    dict(
      fr="""
        Il n'y mit pas la pat- te, | et ron, ron, ron, pe- tit pa- ta- pon,
        il n'y mit pas la pat- te, | il y mit le men- ton, | ron, ron,
        il y mit le men- ton.""",
      en="""
        He did not put his paw in, | and ron, ron, ron, pe- tit pa- ta- pon,
        he did not put his paw in, | he put in just his chin, | ron, ron,
        he put in just his chin.""",
      it="""
        La zam- pa non ci mi- se, | e ron, ron, ron, pe- tit pa- ta- pon,
        la zam- pa non ci mi- se, | ma~il men- to ci tuf- fò, | ron, ron,
        ma~il men- to ci tuf- fò.""",
      lb="""
        Si koum net mat der Patt drun, | a ron, ron, ron, pe- tit pa- ta- pon,
        si koum net mat der Patt drun, | si koum mam Kënn do- drun, | ron, ron,
        si koum mam Kënn do- drun.""",
      de="""
        Es rühr- te nicht die Pfo- te, | und ron, ron, ron, pe- tit pa- ta- pon,
        es rühr- te nicht die Pfo- te, | es tauch- te ein das Kinn, | ron, ron,
        es tauch- te ein das Kinn.""",
      zh="""
        小 猫 没 有 伸 爪 子， | 咕 噜 噜 噜， 啪 嗒 啪 嗒 砰，
        小 猫 没 有 伸 爪 子， | 却 把 下 巴 伸 上， | 噜， 噜，
        却 把 下 巴 伸 上。""",
    ),
    dict(
      fr="""
        La ber- gère en co- lè- re, | et ron, ron, ron, pe- tit pa- ta- pon,
        la ber- gère en co- lè- re, | gron- da son p'tit cha- ton, | ron, ron,
        gron- da son p'tit cha- ton.""",
      en="""
        The shep- herd- ess was an- gry, | and ron, ron, ron, pe- tit pa- ta- pon,
        the shep- herd- ess was an- gry, | and scold- ed her small cat, | ron, ron,
        and scold- ed her small cat.""",
      it="""
        La pa- sto- rel- la~i- ra- ta, | e ron, ron, ron, pe- tit pa- ta- pon,
        la pa- sto- rel- la~i- ra- ta, | sgri- dò~il suo bel mi- cin, | ron, ron,
        sgri- dò~il suo bel mi- cin.""",
      lb="""
        Dunn gouf dat Meed- chen ro- sen, | a ron, ron, ron, pe- tit pa- ta- pon,
        dunn gouf dat Meed- chen ro- sen, | a schennt mat hi- rer Kaz, | ron, ron,
        a schennt mat hi- rer Kaz.""",
      de="""
        Da wur- de sie so zor- nig, | und ron, ron, ron, pe- tit pa- ta- pon,
        da wur- de sie so zor- nig, | und schimpf- te mit der Katz', | ron, ron,
        und schimpf- te mit der Katz'.""",
      zh="""
        牧 羊 女 她 生 了 气， | 咕 噜 噜 噜， 啪 嗒 啪 嗒 砰，
        牧 羊 女 她 生 了 气， | 数 落 了 小 猫 咪， | 噜， 噜，
        数 落 了 小 猫 咪。""",
    ),
  ],
  niveaux={
    # La main gauche roule, en restant sous le chant quand il descend
    8: dict(pedale=True,
      md=r"""
        g8\mf | c'4 d'8 e'4 d'8 | c'4. g4 g8 | a4 a8 g8 g8 g8 |
        a4 a8 g4 g8 | c'4 d'8 e'4 d'8 | c'4. g4 g'8 | e'4 c'8 d'4 b8 |
        c'4 c'8 c'4 g'8 | e'4 c'8 d'4 b8 | c'4. r4 r8""",
      mg=r"""
        r8 | c8 e g c e g | c8 e g e, g, c | f,8 a, c e, g, c |
        f,8 a, c e, g, c | c8 e g c e g | c8 e g e, g, c | c8 e g g, d f |
        c8 e g c e g | c8 e g g, d f | c8 g, e, c,4 r8"""),
    # Grands arpèges : le chant monte d'une octave, doublé de tierces et de sixtes
    9: dict(pedale=True,
      md=r"""
        g'8\mf | <e' c''>4 d''8 <g' e''>4 d''8 | <e' g' c''>4. <c' e' g'>4 g'8 | <f' a'>4 <f' a'>8 <e' g'>8 <e' g'> <e' g'> |
        <f' a'>4 <f' a'>8 <e' g'>4 g'8 | <e' c''>4 d''8 <g' e''>4 d''8 | <e' g' c''>4. <c' e' g'>4 g''8 | <g' e''>4 c''8 <f' d''>4 b'8 |
        <e' c''>4 c''8 <e' c''>4 g''8 | <g' e''>4 c''8 <f' d''>4 b'8 | <e' g' c''>4.~ <e' g' c''>4 r8""",
      mg=r"""
        r8 | c,8 g, e g e g, | c,8 g, e g e g, | f,8 c a c,8 g, e |
        f,8 c a c,8 g, e | c,8 g, e g e g, | c,8 g, e g e g, | c,8 g, e g,8 d f |
        c,8 g, e g e g, | c,8 g, e g,8 d f | c,8 g, e c'4 r8"""),
    # Concert : une musette pour commencer, le chant en octaves, puis une variation en boîte à musique
    # (le chant à la main gauche sous des doubles croches), le retour en octaves et un écho pour finir
    10: dict(intro=6, pedale=True,
      md=r"""
        g''8\p | e''4( c''8 d''4 b'8) | c''8( g' e' c'4) <g' g''>8\f |
        <c'' e'' c'''>4 <d'' d'''>8 <e'' g'' e'''>4 <d'' d'''>8 | <c'' e'' c'''>4. <g' c'' g''>4 <g' g''>8 |
        <a' c'' a''>4 <a' a''>8 <g' c'' g''>8 <g' g''> <g' g''> | <a' c'' a''>4 <a' a''>8 <g' c'' g''>4 <g' g''>8 |
        <c'' e'' c'''>4 <d'' d'''>8 <e'' g'' e'''>4 <d'' d'''>8 | <c'' e'' c'''>4. <g' c'' g''>4 <g'' g'''>8 |
        <e'' g'' e'''>4 <c'' c'''>8 <d'' f'' d'''>4 <b' b''>8 | <c'' e'' c'''>4 <c'' c'''>8 <c'' e'' c'''>4 <g'' g'''>8 |
        <e'' a'' e'''>4 <c'' c'''>8 <d'' f'' d'''>4 <b' b''>8 | <c'' e'' g'' c'''>4. r4 r8 |
        e''16\p g'' c''' g'' e'' g'' e'' g'' c''' g'' e'' g'' | e''16 g'' c''' g'' e'' g'' e'' g'' c''' g'' e'' g'' |
        f''16 a'' c''' a'' f'' a'' e'' g'' c''' g'' e'' g'' | f''16 a'' c''' a'' f'' a'' e'' g'' c''' g'' e'' g'' |
        e''16 g'' c''' g'' e'' g'' e'' g'' c''' g'' e'' g'' | e''16 g'' c''' g'' e'' g'' e'' g'' c''' g'' e'' g'' |
        e''16 g'' c''' g'' e'' g'' d'' g'' b'' g'' d'' g'' | e''16\< g'' c''' g'' e'' g'' e'' g'' c''' g'' <g'' g'''>8\f |
        <e'' g'' e'''>4 <c'' c'''>8 <d'' f'' d'''>4 <b' b''>8 | <c'' e'' g'' c'''>4. r4 g''8\p |
        e''4( c''8 d''4 b'8) | c''16\< e'' g'' c''' e''' g''' c''''4.\! | <e' g' c''>2.\f""",
      mg=r"""
        r8 | <c g>2. | <c g>4.~ <c g>4 r8 |
        c,8 g, e g c' g | c,8 g, e g e c |
        f,8 c a e,8 c g | f,8 c a e,8 c g |
        c,8 g, e g c' g | c,8 g, e g e c |
        c,8 g, e g,,8 g, f | c,8 g, e g c' g |
        a,8 e c' g,8 d f | c,8 g, e c'4 g8\mf |
        c'4 d'8 e'4 d'8 | c'4. g4 g8 |
        a4 a8 g8 g g | a4 a8 g4 g8 |
        c'4 d'8 e'4 d'8 | c'4. g4 g'8 |
        e'4 c'8 d'4 b8 | c'4 c'8 c'4 r8 |
        c,8 g, e g,,8 g, f | <c, c>4. r4. |
        <c g>4. <g, f>4. | <c, c>4. r4. | <c,, c,>2."""),
  },
)
