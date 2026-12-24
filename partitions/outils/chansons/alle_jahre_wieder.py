# Alle Jahre wieder (Friedrich Silcher, 1842 ; paroles de Wilhelm Hey, 1837)
CHANSON = dict(
  titre='Alle Jahre wieder',
  dessin='🕯️',
  origine='de',
  mesure='4/4',
  tempo=92,  # noires par minute
  debut=12,  # niveau 1 : « Alle Jahre wieder kommt das Christuskind »
  melodie="""
    g'4. a'8 g'4 f'4 | e'2 d'2 | c'4 d'8 e'8 f'4 e'4 | d'2. r4 |
    e'4 g'4 a'4 g'4 | c''2 b'4 a'4 | g'4 f'8 e'8 f'4 g'4 | e'2. r4""",
  doigts="4 5 4 3 2 1 1 2 3 4 3 2 1 2 3 2 5 4 3 4 3 2 3 4 2",
  cinq_doigts="""
    g'4. g'8 g'4 f'4 | e'2 d'2 | c'4 d'8 e'8 f'4 e'4 | d'2. r4 |
    e'4 f'4 g'4 f'4 | g'2 f'4 e'4 | g'4 f'8 e'8 f'4 g'4 | e'2. r4""",
  accords="""
    C*3 G7*1 | C*2 G*2 | Am*2 F*1 C/G*1 | G*4 | C*2 F*1 C/E*1 | Am*2 G*1 F*1 | C/G*2 G7*2 | C*4""",
  paroles=dict(
    fr="""
        Cha- que~an- née en- co- re | re- vient l'En- fant di- vin |
        jus- que sur la ter- re, _ | au- près _ des hu- mains.""",
    en="""
        As each hap- py Christ- mas | dawns on _ earth a- gain, |
        comes the ho- ly Christ Child _ | to the _ hearts of men.""",
    it="""
        O- gni~an- no ri- tor- na | il Bam- _ bin Ge- sù, |
        scen- de sul- la ter- ra, _ | qui tra _ noi quag- giù.""",
    lb="""
        All Joer nees, wéi ëm- mer, | kënnt dat _ Chrëscht- kënd- chen |
        op eis Äerd, hei ën- nen, _ | wou mir _ Mën- sche sinn.""",
    de="""
        Al- le Jah- re wie- der | kommt das _ Chris- tus- kind |
        auf die Er- de nie- der, _ | wo wir _ Men- schen sind.""",
    zh="""
        每 年 这 个 时 候， | 圣 婴 再 次 降 临， |
        来 到 这 片 大 地 上， | 和 我 们 在 一 起。""",
  ),
  couplets=[
    dict(
      fr="""
        Il bé- nit et en- tre | dans tou- tes les mai- sons, |
        nous suit sur les rou- tes, _ | par- tout où nous al- lons.""",
      en="""
        En- ters with His bless- ing | in- to _ ev- ery home, |
        guides and guards our foot- steps _ | as we _ go and come.""",
      it="""
        Be- ne- di- ce~ed en- tra | in o- gni fo- co- lar, |
        per le no- stre stra- de _ | cam- mi- na~in- sie- me~a noi.""",
      lb="""
        Kënnt mat sen- gem See- gen | an all _ Haus e- ran, |
        geet op all de Wee- ër _ | mat eis _ aus an an.""",
      de="""
        Kehrt mit sei- nem Se- gen | ein in _ je- des Haus, |
        geht auf al- len We- gen _ | mit uns _ ein und aus.""",
      zh="""
        带 着 祝 福 走 进 | 家 家 户 户 门 里， |
        陪 我 们 走 每 条 路， | 进 进 出 出 相 随。"""),
    dict(
      fr="""
        Près de moi, fi- dè- le, | dis- cret _ et se- rein, |
        il me prend, me gui- de _ | de sa _ dou- ce main.""",
      en="""
        All un- known, be- side me | He will _ ev- er stand, |
        and will safe- ly lead me _ | with His _ own right hand.""",
      it="""
        Re- sta~an- che~al mio fian- co | e nes- su- no lo sa, |
        mi con- du- ce fi- do, _ | la sua _ man mi dà.""",
      lb="""
        Bleift och bei mir ëm- mer, | stëll an _ on- er- kannt, |
        fir mech trei ze lee- den _ | un der _ léi- wer Hand.""",
      de="""
        Ist auch mir zur Sei- te | still und _ un- er- kannt, |
        dass es treu mich lei- te _ | an der _ lie- ben Hand.""",
      zh="""
        也 在 我 的 身 旁， | 静 静 无 人 知 晓， |
        牵 着 我 的 手 向 前， | 忠 实 把 我 引 导。"""),
  ],
  niveaux={
    # la basse d'Alberti, doucement, avec une petite retenue (do-si) avant la reprise
    8: dict(pedale=True, doigts="4 5 4 3 2 1 1 2 3 4 3 2 1 2 3 2 5 4 3 4 3 2 3 4 2",
      md=r"""
        g'4.\p a'8 g'4 f'4 | e'2 d'2 | c'4 d'8 e'8 f'4 e'4 | d'2. r4 |
        e'4\mf g'4 a'4 g'4 | c''2 b'4 a'4 | g'4\> f'8 e'8 f'4 g'4 | e'2.\! r4""",
      mg=r"""
        c8 g e g c g b, g | c8 g e g b, g d g | a,8 e c e f, c g, e | g,8 d c d g, d b, d |
        c8 g e g f c' e g | a,8 e c e g, d f, c | g,8 e c e g, f b, f | c8 g e g <c e g>2"""),
    # la mélodie doublée en tierces et en sixtes, de grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        <e' g'>4.\mp a'8 <e' g'>4 <d' f'>4 | <c' e'>2 <b d'>2 | c'4 d'8 e'8 <a f'>4 <g e'>4 | <b d'>2. r4 |
        <c' e'>4\mf <e' g'>4 <f' a'>4 <e' g'>4 | <e' c''>2 <e' b'>4 <c' a'>4 | <e' g'>4\> f'8 e'8 <d' f'>4 <b g'>4 | <c' e'>2.\p r4""",
      mg=r"""
        c,8 g, c e c g, b,, g, | c,8 g, c e g,, d, g, b, | a,,8 e, a, c f, c g, e | g,,8 d, g, b, d b, g, d, |
        c,8 g, c e f, c e, c | a,,8 e, a, c g,, e, f,, c, | g,,8 e, g, c g,, d, f, b, | c,8 g, c e g e c,4"""),
    # Concert : des cloches en introduction, le chant en accords et en octaves, une variation en doubles croches, une fin de cloches
    10: dict(tempo=84, intro=8, pedale=True,
      md=r"""
        <e'' c'''>4\p <d'' b''> <c'' a''> <b' g''> | <a' f''>4 <g' e''> <f' d''>2 |
        <g' e'' g''>4.\mf a''8 <g' e'' g''>4 <f' b' f''>4 | <e' c'' e''>2 <d' b' d''>2 |
        <c' e' c''>4 d''8 e'' <f' a' f''>4 <e' g' e''>4 | <d' g' b' d''>2. r4 |
        <e' c'' e''>4\< <g' c'' g''>4 <a' f'' a''>4 <g' e'' g''>4 | <c'' e'' a'' c'''>2\f <b' e'' g'' b''>4 <a' c'' f'' a''>4 |
        <g' c'' e'' g''>4\> f''8 e'' <f' b' d'' f''>4 <g' b' d'' g''>4 | <e' g' c'' e''>2.\! r4 |
        g''16\f e'' c'' e'' g'' e'' a'' e'' g'' e'' c'' e'' f'' d'' b' d'' | e''16 c'' g' c'' e'' c'' g' c'' d'' b' g' b' d'' b' g' b' |
        c''16 a' e' a' d'' a' e'' a' f'' c'' a' c'' e'' c'' g' c'' | d''16 b' g' b' d'' g'' b'' g'' d'''4 g''16 f'' e'' d'' |
        e''16 c'' g' c'' g'' e'' c'' e'' a'' f'' c'' f'' g'' e'' c'' e'' | c'''16 a'' e'' a'' c''' a'' e'' a'' b'' g'' e'' g'' a'' f'' c'' f'' |
        g''16\> e'' c'' e'' f'' c'' e'' c'' f'' d'' b' d'' g'' d'' b' d'' | e''16 c'' g' c'' e'' c'' g' c'' e''4\! r4 |
        <e'' g''>4\p <d'' f''>8 <c'' e''> <d'' f''>4 <b' g''>4 | <g' c'' e''>2\pp <c'' e'' g''>4 <e'' g'' c'''>4 | <c'' e'' g'' c'''>1""",
      mg=r"""
        c8 g e' g f, c g, d | f,8 c g, e g,,8 d, g,4 |
        c,8 g, e g c' g <d, d>4 | c,8 g, e g g,,8 d, b, d |
        a,,8 e, c e <f,, f,>4 <g,, g,>4 | g,,8 d, g, b, d g f d |
        c,8 g, e g f, c e, c | <a,, a,>4 e8 c' <g,, g,>4 <f,, f,>4 |
        <g,, g,>4 e8 c' g,,8 d, f, b, | c,8 g, c e g e c g, |
        <c, c>4 <g c' e'> <e, e> <g b f'> | <c, c>4 <g c' e'> <g,, g,> <g b d'> |
        <a,, a,>4 <e a c'> <f,, f,> <g c' e'> | <g,, g,>4 <g b d'> <b d' f'> <g,, g,> |
        <c, c>4 <g c' e'> <f,, f,> <g c' e'> | <a,, a,>4 <e a c'> <g,, g,> <f,, f,> |
        <g,, g,>4 <g c' e'> <g,, g,> <g b f'> | <c, c>4 <g c' e'> <c, g, c>2 |
        <e g c'>2 <g, d f>2 | c,8 g, e g c'2 | <c, g, c>1"""),
  },
)
