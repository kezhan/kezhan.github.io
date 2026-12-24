# Rain, rain, go away
# Comptine anglaise attestée dès le XVIIe siècle (« Raine, raine, goe away, come againe a Saterday », « Raine, raine, goe to Spain »).
# Les trois couplets rassemblent les variantes traditionnelles ; la dernière ligne (sept notes) reprend « come again… » plutôt que
# « Rain, rain, go away » étiré sur deux notes par syllabe : une syllabe par note.
CHANSON = dict(
  titre='Rain, rain, go away',
  dessin='🌧️',
  origine='en',
  mesure='4/4',
  tempo=80,  # noires par minute
  debut=12,  # niveau 1 : « Rain, rain, go away, come again another day »
  melodie="""
    g'4 e'4 g'8 g'8 e'4 | g'8 g'8 e'8 a'8 g'8 g'8 e'4 | f'8 f'8 d'8 d'8 f'8 f'8 d'4 | g'8 f'8 e'8 d'8 e'8 c'8 c'4""",
  doigts="4 2 4 4 2 4 4 2 5 4 4 2 3 3 1 1 3 3 1 4 3 2 1 2 1 1",
  cinq_doigts="""
    g'4 e'4 g'8 g'8 e'4 | g'8 g'8 e'8 g'8 g'8 g'8 e'4 | f'8 f'8 d'8 d'8 f'8 f'8 d'4 | g'8 f'8 e'8 d'8 e'8 c'8 c'4""",
  accords="""
    C*4 | C*4 | G7*4 | G7*2 C*2""",
  paroles=dict(
    fr="""
        Pluie, pluie, va- t'en loin, | re- viens donc un au- tre jour.
        Pe- tit Ar- thur veut jou- er~; | re- viens donc un au- tre jour~!""",
    en="""
        Rain, rain, go a- way, | come a- gain a- no- ther day.
        Lit- tle Ar- thur wants to play; | come a- gain some o- ther day.""",
    it="""
        Piog- gia, piog- gia, via~! | Tor- na~in- ve- ce~un al- tro dì.
        Ar- tu- ri- no vuol gio- car~; | tor- na, tor- na~un al- tro dì.""",
    lb="""
        Reen, Reen, géi e- wech, | komm eng an- er Kéi- er zréck.
        Ar- thur wëll dach spil- le goen~; | komm eng an- er Kéi- er zréck~!""",
    de="""
        Re- gen, geh doch fort, | komm an ei- nem an- dern Tag.
        Klei- ner Ar- thur spie- len mag, | komm an ei- nem an- dern Tag~!""",
    zh="""
        雨 啊 快 走 开， | 请 你 改 天 再 回 来。
        小 小 亚 瑟 要 去 玩， | 请 你 改 天 再 回 来。""",
  ),
  couplets=[
    dict(
      fr="""
        Pluie, pluie, en Es- pagne~! | Ne re- viens plus par i- ci.
        Pe- tit Jean vou- drait jou- er~; | que re- vien- ne le beau temps~!""",
      en="""
        Rain, rain, go to Spain, | ne- ver show your face a- gain.
        Lit- tle John- ny wants to play; | let fair wea- ther come a- gain.""",
      it="""
        Piog- gia, va'~in Spa- gna~! | Non mo- strar- ti qui mai più.
        Gio- van- ni- no vuol gio- car~; | tor- ni pre- sto~il bel se- ren.""",
      lb="""
        Reen, géi a Spue- nien~! | Looss dech hei ni méi ge- sinn.
        Eis- e Jang wëll spil- le goen~; | léif Sonn, komm e- rëm e- raus~!""",
      de="""
        Fort nach Spa- nien, fort~! | Re- gen, bleib für im- mer dort.
        Häns- chen möch- te spie- len gehn~; | Son- ne, lass dich wie- der sehn~!""",
      zh="""
        雨 去 西 班 牙， | 永 远 不 要 再 回 来。
        小 小 约 翰 要 去 玩， | 好 天 气 呀 快 回 来。""",
    ),
    dict(
      fr="""
        Pluie, pluie, va- t'en loin, | re- viens plu- tôt sa- me- di.
        Su- zon vou- drait bien jou- er~; | re- viens le jour de les- sive~!""",
      en="""
        Rain, rain, go a- way, | come a- gain on Sa- tur- day.
        Lit- tle Su- sie wants to play; | come a- gain on wash- ing day.""",
      it="""
        Piog- gia, piog- gia, via~! | Tor- na sa- ba- to, se vuoi.
        Su- san- ni- na vuol gio- car~; | tor- na quan- do la- ve- rò.""",
      lb="""
        Reen, Reen, géi e- wech, | komm e- réischt e Sams- chdeg zréck.
        D'Su- si wëll och spil- le goen~; | komm e- réischt um Wäsch- dag zréck~!""",
      de="""
        Re- gen, geh doch fort, | komm erst Sams- tag wie- der her.
        Su- si möch- te spie- len gehn~; | komm am Wasch- tag, das wär schön~!""",
      zh="""
        雨 啊 快 走 开， | 等 到 周 六 再 回 来。
        小 小 苏 茜 要 去 玩， | 洗 衣 那 天 你 再 来。""",
    ),
  ],
  niveaux={
    # La main gauche roule : quelques gouttes en introduction, le chant une octave plus haut, un dernier écho tout doux
    8: dict(intro=4, pedale=True,
      md=r"""
        g''8-.\p e''-. g''-. e''-. a''-. g''-. e''4 |
        g''4\mf e''4 g''8 g''8 e''4 | g''8 g'' e'' a'' g'' g'' e''4 | f''8 f'' d'' d'' f'' f'' d''4 | g''8 f'' e'' d'' e'' c'' c''4 |
        g''4\p e''4 g''8 g'' e''4 | <e' g' c''>1""",
      mg=r"""
        c8 g e g c g e g |
        c8 g e g c g e g | c8 g e g c g e g | b,8 g d g b, g f g | b,8 g f g c g e g |
        c8 g e g c g e g | <c g>1"""),
    # Grands arpèges : le chant en tierces
    9: dict(intro=4, pedale=True,
      md=r"""
        r4 <e'' g''>4-.\p r4 <c'' e''>4-. |
        <e'' g''>4\mf <c'' e''>4 <e'' g''>8 <e'' g''> <c'' e''>4 | <e'' g''>8 <e'' g''> <c'' e''> <f'' a''> <e'' g''> <e'' g''> <c'' e''>4 |
        <d'' f''>8 <d'' f''> <b' d''> <b' d''> <d'' f''> <d'' f''> <b' d''>4 | <b' g''>8 f'' e'' d'' <g' e''>8 c'' <e' g' c''>4 |
        <e'' g''>4\p <c'' e''>4 <e'' g''>8 <e'' g''> <c'' e''>4 | <e'' g'' c'''>1""",
      mg=r"""
        c,8 g, e g c' g e g, |
        c,8 g, e g c' g e g, | c,8 g, c e g e c g, |
        g,,8 d, b, d f d b, d, | g,,8 d, b, f c,8 g, e g |
        c,8 g, e g c' g e g, | <c, g, c>1"""),
    # Concert : la pluie qui crépite, le chant en octaves et en accords sur un torrent d'arpèges,
    # puis les dernières gouttes s'égouttent et le soleil revient
    10: dict(tempo=84, intro=8, pedale=True,
      md=r"""
        e''16\p g'' e'' g'' e'' g'' e'' g'' f'' a'' f'' a'' f'' a'' f'' a'' | e''16\< g'' e'' g'' e'' g'' e'' g'' d'' g'' d'' g'' b' g' f' d'\! |
        <g' c'' e'' g''>4\f <e' g' c'' e''>4 <g' g''>8 <g' g''> <e' g' c'' e''>4 | <g' g''>8 <g' g''> <e' e''> <a' a''> <g' g''> <g' g''> <e' g' c'' e''>4 |
        <f' f''>8 <f' f''> <d' d''> <d' d''> <f' f''> <f' f''> <d' f' b' d''>4 | <g' g''>8 <f' f''> <e' e''> <d' d''> <e' e''> <c' c''> <c' e' g' c''>4 |
        <e'' g''>8\p <e'' g''> <c'' e''> <f'' a''> <e'' g''> <e'' g''> <c'' e''>4 | a''16\> f'' c'' a' f'' c'' a' f' d'' b' g' f' b' g' f' d'\! |
        c'16\< e' g' c'' e' g' c'' e'' g' c'' e'' g'' c'' e'' g'' c'''\! | <e'' g'' c'''>4\f-> r4 <e' g' c''>2->""",
      mg=r"""
        <c g>2 <c a>2 | <c g>2 <g, f>2 |
        c,16 g, c e g e c g, c,16 g, c e g e c g, | c,16 g, c e g e c g, e,16 c e g c' g e c |
        g,,16 d, g, b, d b, g, d, g,,16 d, g, b, f b, g, d, | g,,16 d, g, b, f b, g, d, c,16 g, c e g e c g, |
        c16 g e g c g e g c g e g c g e g | <f, c f>2 <g, d f>2 |
        <c, c>2 <e, e>4 <g, g>4 | <c g c'>4-> r4 <c, c>2->"""),
  },
)
