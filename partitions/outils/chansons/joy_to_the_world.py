# Joy to the world (air « Antioch », Lowell Mason, 1839 ; paroles d'Isaac Watts, 1719)
MELODIE = """
    c''4 b'8. a'16 | g'4. f'8 | e'4 d'4 | c'4. g'8 |
    a'4. a'8 | b'4. b'8 | c''4. c''8 |
    c''8 b'8 a'8 g'8 | g'8. f'16 e'8 c''8 | c''8 b'8 a'8 g'8 | g'8. f'16 e'8 e'8 |
    e'8 e'8 e'8 e'16 f'16 | g'4. f'16 e'16 | d'8 d'8 d'8 d'16 e'16 | f'4. e'16 d'16 |
    c'8 c''4 a'8 | g'8. f'16 e'8 f'8 | e'4 d'4 | c'2"""
DOIGTS = """5 4 3 2 1 3 2 1 2 3 3 4 4 5 5
    5 4 3 2 3 2 1 5 5 4 3 2 3 2 1 2
    2 2 2 2 3 4 3 2 2 2 2 2 3 4 3 2
    1 5 3 2 1 3 4 3 2 1"""

CHANSON = dict(
  titre='Joy to the world',
  dessin='🎉',
  origine='en',
  mesure='2/4',
  tempo=80,  # noires par minute
  debut=8,  # niveau 1 : « Joy to the world, the Lord is come »
  melodie=MELODIE,
  doigts=DOIGTS,
  # sous cinq doigts (do-sol) : le do aigu et le si deviennent sol (do grave pour « King »), le la devient fa ou sol
  cinq_doigts="""
    g'4 g'8. g'16 | g'4. f'8 | e'4 d'4 | c'4. g'8 |
    f'4. f'8 | g'4. g'8 | c'4. g'8 |
    g'8 g'8 g'8 g'8 | g'8. f'16 e'8 g'8 | g'8 g'8 g'8 g'8 | g'8. f'16 e'8 e'8 |
    e'8 e'8 e'8 e'16 f'16 | g'4. f'16 e'16 | d'8 d'8 d'8 d'16 e'16 | f'4. e'16 d'16 |
    c'8 g'4 f'8 | g'8. f'16 e'8 f'8 | e'4 d'4 | c'2""",
  accords="""
    C*2 | C*2 | C*1 G7*1 | C*2 | F*2 | G*2 | C*2 |
    C*2 | C*2 | C*2 | C*2 | C*2 | C*2 | G7*2 | G7*2 |
    C*1 F*1 | C*2 | C*1 G7*1 | C*2""",
  paroles=dict(
    en="""
        Joy to the | world, the | Lord is | come! Let | earth re- | ceive her | King; let |
        ev- _ 'ry _ | heart _ _ pre- | pare _ him _ | room, _ _ and |
        heav'n and na- ture _ | sing, and _ | heav'n and na- ture _ | sing, and _ |
        hea- ven, and | hea- ven, and _ | na- ture | sing.""",
    fr="""
        Joie sur la | terre~! Le | Sei- gneur | vient~! Ac- | cueil- lons | no- tre | Roi~! Que |
        cha- _ que _ | cœur _ _ lui | fas- _ se _ | place, _ _ que |
        chan- tent ciel et _ | terre, que _ | chan- tent ciel et _ | terre, que _ |
        chan- tent, que | chan- tent le _ | ciel, la | terre~!""",
    it="""
        Gio- ia nel | mon- do, | vie- ne~il | Re~! Ac- | co- gli~il | tuo Si- | gnor~! O- |
        gni _ cuo- _ | re _ _ gli | fac- _ cia _ | po- _ sto, e~il |
        cie- lo can- te- _ | rà, la _ | ter- ra can- te- _ | rà, e _ |
        cie- lo~e ter- | ra can- te- _ | ran- no~in | cor.""",
    lb="""
        Freed fir d'ganz | Welt, den | Här ass | do~! Welt, | huel däi | Kin- nek | un~! Maacht |
        all _ är _ | Häer- _ _ zer | fir _ hien _ | op, _ _ an |
        Äerd an Him- mel _ | séngt, an _ | Äerd an Him- mel _ | séngt, an _ |
        d'Äerd an den | Him- mel an _ | al- les | séngt.""",
    de="""
        Freu- e dich, | Welt, der | Herr ist | da! Nimm | dei- nen | Kö- nig | an! In |
        je- _ dem _ | Her- _ _ zen | sei _ ihm _ | Raum, _ _ und |
        Erd und Him- mel _ | singt, und _ | Erd und Him- mel _ | singt, und _ |
        Er- de und | Him- mel und _ | al- les | singt.""",
    zh="""
        普 世 欢 | 腾， 救 | 主 下 | 降， 大 | 地 接 | 她 君 | 王； 惟 |
        愿 _ 众 _ | 心 _ _ 预 | 备 _ 地 _ | 方， _ _ 诸 |
        天 万 物 歌 _ | 唱， 诸 _ | 天 万 物 歌 _ | 唱， 诸 _ |
        天， 诸 _ | 天， _ 万 _ | 物 歌 | 唱。""",
  ),
  # les couplets 2 à 4 d'Isaac Watts ; en chinois le cantique traditionnel, ailleurs des traductions chantables
  couplets=[
    dict(
      en="""
        Joy to the | earth, the | Sa- vior | reigns! Let | men their | songs em- | ploy; while |
        fields _ and _ | floods, _ _ rocks, | hills _ and _ | plains _ _ re- |
        peat the sound- ing _ | joy, re- _ | peat the sound- ing _ | joy, re- _ |
        peat, re- _ | peat _ the _ | sound- ing | joy.""",
      fr="""
        Joie sur la | terre~! Le | Sau- veur | règne~! Que | tous les | hom- mes | chantent~; que |
        champs, _ que _ | flots, _ _ ro- | chers, _ col- _ | lines _ _ re- |
        di- sent ce beau _ | chant, re- _ | di- sent ce beau _ | chant, re- _ |
        di- sent, re- | di- sent ce _ | si beau | chant.""",
      it="""
        Gio- ia nel | mon- do, | re- gna~il | Re~! Can- | ta- te | tut- ti~in | cor~; e |
        cam- _ pi~e _ | mar, _ _ e | mon- _ ti~e _ | pian _ _ ri- |
        pe- ton la can- _ | zon, ri- _ | pe- ton la can- _ | zon, ri- _ |
        pe- ton, ri- | pe- _ ton la | can- _ | zon.""",
      lb="""
        Freed fir d'ganz | Äerd, den | Här re- | géiert~! Sangt | all är | Lid- der | frou~; a |
        Feld, _ a _ | Floss, _ _ a | Bierg _ an _ | Dall, _ _ si |
        san- gen all nach _ | mat, si _ | san- gen all nach _ | mat, si _ |
        san- gen, _ | san- _ gen _ | all nach | mat.""",
      de="""
        Freu- e dich, | Erd, der | Hei- land | herrscht! Nun | sin- get | froh im | Chor; und |
        Feld _ und _ | Flut, _ _ und | Berg _ und _ | Tal, _ _ sie |
        sin- gen fröh- lich _ | mit, sie _ | sin- gen fröh- lich _ | mit, sie _ |
        sin- gen, _ | sin- _ gen _ | fröh- lich | mit.""",
      zh="""
        普 世 欢 | 腾， 主 | 治 万 | 方， 民 | 众 首 | 当 歌 | 唱； 沃 |
        野 _ 洪 _ | 涛， _ _ 山 | 石 _ 平 _ | 原， _ _ 响 |
        应 歌 声 嘹 _ | 亮， 响 _ | 应 歌 声 嘹 _ | 亮， 响 _ |
        应， 响 _ | 应 _ 歌 _ | 声 嘹 | 亮。"""),
    dict(
      en="""
        No more let | sins and | sor- rows | grow, nor | thorns in- | fest the | ground; he |
        comes _ to _ | make _ _ his | bless- _ ings _ | flow _ _ far |
        as the curse is _ | found, far _ | as the curse is _ | found, far _ |
        as, far _ | as _ the _ | curse is | found.""",
      fr="""
        Fi- nis pé- | ché, cha- | grin et | pleurs, ni | ron- ces | sur le | sol~; il |
        vient, _ il _ | ré- _ _ pand | ses _ bien- _ | faits _ _ par- |
        tout où fut le _ | mal, par- _ | tout où fut le _ | mal, par- _ |
        tout, par- _ | tout _ où _ | fut le | mal.""",
      it="""
        Non più pec- | ca- ti | né do- | lor, né | spi- ne | sul ter- | ren~; ei |
        vie- _ ne~e _ | spar- _ _ ge~i | do- _ ni _ | suoi _ _ o- |
        vun- que~il mal re- _ | gnò, o- _ | vun- que~il mal re- _ | gnò, o- _ |
        vun- que, o- | vun- que~il mal _ | re- _ | gnò.""",
      lb="""
        Keng Sënn, keng | Suerg, kee | Leed méi | hei, keng | Där um | Bue- dem | méi~; hie |
        kënnt, _ säi _ | See- _ _ ge | fléisst _ sou _ | wäit, _ _ sou |
        wäit de Fluch och _ | reecht, sou _ | wäit de Fluch och _ | reecht, sou _ |
        wäit, sou _ | wäit _ de _ | Fluch och | reecht.""",
      de="""
        Nicht län- ger | herr- sche | Sünd und | Leid, kein | Dorn mehr | auf dem | Feld; er |
        kommt, _ sein _ | Se- _ _ gen | fließt _ so _ | weit, _ _ so |
        weit der Fluch nur _ | reicht, so _ | weit der Fluch nur _ | reicht, so _ |
        weit, so _ | weit _ der _ | Fluch nur | reicht.""",
      zh="""
        罪 恶 忧 | 愁， 不 | 容 再 | 长， 世 | 途 荆 | 棘 消 | 亡； 化 |
        诅 _ 为 _ | 恩， _ _ 无 | 远 _ 弗 _ | 届， _ _ 到 |
        处 主 泽 流 _ | 长， 到 _ | 处 主 泽 流 _ | 长， 到 _ |
        处， 到 _ | 处 _ 主 _ | 泽 流 | 长。"""),
    dict(
      en="""
        He rules the | world with | truth and | grace, and | makes the | na- tions | prove the |
        glo- _ ries _ | of _ _ his | right- _ eous- _ | ness, _ _ and |
        won- ders of his _ | love, and _ | won- ders of his _ | love, and _ |
        won- ders, _ | won- _ ders _ | of his | love.""",
      fr="""
        Son rè- gne~est | grâ- ce~et | vé- ri- | té, et | tous les | peu- ples | voient la |
        gloi- _ re _ | de _ _ sa | jus- _ ti- _ | ce _ _ et |
        son a- mour si _ | grand, et _ | son a- mour si _ | grand, et _ |
        son a- mour, | son a- mour si | grand, si | grand.""",
      it="""
        Go- ver- na~il | mon- do | con bon- | tà, le | gen- ti | sco- pri- | ran la |
        glo- _ ria _ | del- _ _ la | sua _ giu- _ | sti- _ zia, l'a- |
        mo- re suo sì _ | gran, l'a- _ | mo- re suo sì _ | gran, l'a- _ |
        mo- re, l'a- | mo- re suo _ | co- sì | gran.""",
      lb="""
        Hien herrscht mat | Wou- recht | a mat | Gnod, an | d'Vël- ker | all ge- | sinn, wéi |
        grouss _ a _ | wéi _ _ ge- | recht _ hien _ | ass, _ _ wéi |
        wonn- er- bar seng _ | Léift, wéi _ | wonn- er- bar seng _ | Léift, wéi _ |
        wonn- er- bar, | wonn- er- bar _ | ass seng | Léift.""",
      de="""
        Er herrscht mit | Wahr- heit | und mit | Gnad, und | je- des | Volk er- | fährt, wie |
        herr- _ lich _ | und _ _ ge- | recht _ er _ | ist, _ _ die |
        Wun- der sei- ner _ | Lieb, die _ | Wun- der sei- ner _ | Lieb, die _ |
        Wun- der, _ | Wun- _ der _ | sei- ner | Lieb.""",
      zh="""
        主 藉 真 | 理， 恩 | 治 万 | 方， 要 | 在 万 | 国 民 | 中， 显 |
        出 _ 上 _ | 主 _ _ 公 | 义 _ 荣 _ | 光， _ _ 主 |
        爱 奇 妙 丰 _ | 隆， 主 _ | 爱 奇 妙 丰 _ | 隆， 主 _ |
        爱， 主 _ | 爱 _ 奇 _ | 妙 丰 | 隆。"""),
  ],
  niveaux={
    # basse d'Alberti en croches, avec des renversements pour que la main bouge peu
    8: dict(pedale=True, doigts=DOIGTS, md=MELODIE,
      mg=r"""
        c8 g e g | c8 g e g | c8 g b, g | c8 g e g |
        c8 a f a | b,8 g d g | c8 g e g |
        c8 g e g | e8 g c g | c8 g e g | e8 g c g |
        c8 g e g | e8 g c g | b,8 g f g | b,8 g d g |
        c8 g c a | c8 g e g | c8 g b, g | <c e g>2"""),
    # le chant une octave plus haut, doublé à la tierce et à la sixte ; de grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        <e'' c'''>4\f b''8. a''16 | <e'' g''>4. f''8 | <c'' e''>4 <b' d''>4 | <e' g' c''>4. g''8 |
        <c'' a''>4. a''8 | <d'' b''>4. b''8 | <e'' g'' c'''>4. c'''8 |
        <e'' c'''>8\mf <d'' b''> <c'' a''> <b' g''> | <c'' g''>8. <a' f''>16 <g' e''>8 c'''8 | <e'' c'''>8 <d'' b''> <c'' a''> <b' g''> | <c'' g''>8. <a' f''>16 <g' e''>8 e''8 |
        <c'' e''>8 <c'' e''> <c'' e''> e''16 f'' | <e'' g''>4. f''16 e'' | <b' d''>8 <b' d''> <b' d''> d''16 e'' | <d'' f''>4. e''16\< d'' |
        <e' c''>8\f <e'' c'''>4 <c'' a''>8 | <e'' g''>8. f''16 <c'' e''>8 f''8 | <c'' e''>4 <b' d''>4 | <e' g' c''>2""",
      mg=r"""
        c,8 g, c e | c,8 g, c e | c,8 g, g,, f, | c,8 g, c e |
        f,8 c f a | g,8 d g b | c,8 g, c e |
        c,8 g, c e | e,8 g, c g, | a,,8 e, a, c | g,,8 g, c e |
        c,8 g, c e | c,8 g, e c | g,,8 d, f, b, | g,,8 f, b, d |
        c,8 g, c f, | g,,8 g, c e | g,8 e g, f | c,8 g, c4"""),
    # Concert : fanfare d'introduction, thème en grands accords sur des basses en octaves, « Let every heart » en sixtes
    # avec son écho à l'aigu, « heaven and nature sing » qui se répond du grave à l'aigu, et une coda qui reprend la gamme du début
    10: dict(tempo=84, intro=8, pedale=True,
      md=r"""
        <e' g' c''>8.\f <e' g' c''>16 <e' g' c''>4 | c''16 b' a' g' f' e' d' c' | <f' a' c''>8. <f' a' c''>16 <f' a' d''>4 | <d' g' b'>4 <d' f' g' b'>4-> |
        <e' g' c''>4\f <d' g' b'>8. a'16 | <c' e' g'>4. f'8 | <g c' e'>4 <g b d'>4 | <e g c'>4. g'8 |
        <c' f' a'>4. <c' f' a'>8 | <d' g' b'>4. <d' g' b'>8 | <e' g' c''>4. c''8\p |
        <e' c''>8 <d' b'> <c' a'> <b g'> | <c' g'>8. <a f'>16 <g e'>8 c'''8 | <e'' c'''>8\pp <d'' b''> <c'' a''> <b' g''> | <c'' g''>8. <a' f''>16 <g' e''>8 e'8\mf |
        <g c' e'>8 <g c' e'> <g c' e'> e'16 f' | <c' e' g'>4. f''16 e'' | <f' b' d''>8 <f' b' d''> <f' b' d''> d''16 e'' | <g' b' d'' f''>4. e''16\< d'' |
        c''8\f <c'' e'' g'' c'''>4 <c'' f'' a''>8 | <c'' e'' g''>8. f''16 <g' c'' e''>8 <a' c'' f''>8 | <g' c'' e''>4 <f' g' b' d''>4 | <e' g' c''>4 c''16\< e'' g'' c''' |
        <e'' g'' c'''>4->\ff <d'' g'' b''>8. <c'' a''>16 | <c'' e'' g''>4. <a' c'' f''>8 | <g' c'' e''>4 <f' g' b' d''>4 | <e' g' c''>4 <e'' g'' c'''>4 | <c'' e'' g'' c'''>2\fermata""",
      mg=r"""
        <c, c>4 <c g>4 | <c, g,>2 | <f,, f,>4 <f, c>4 | <g,, g,>2 |
        <c, c>4 <g,, g,>4 | <e, e>4. <d, d>8 | <c, c>4 <g,, g,>4 | <c, g, c>4. r8 |
        f,16 c f a f a f c | g,16 d g b g b g d | c16 e g c' g e c g, |
        c8 g e g | c8 e g,4 | \clef treble c'8 g' e' g' | c'8 e' g4 \clef bass |
        <c, c>4 <c, c>4 | c,16 g, c e g e c g, | <g,, g,>4 <g,, g,>4 | g,,16 d, g, b, d b, g, d, |
        <c, c>4. <f,, f,>8 | <g,, g,>4 <a,, a,>8 <f,, f,>8 | <g,, g,>4 <g,, g,>4 | <c, c>4 <c g>4 |
        <c, c>4 <g,, g,>4 | <e, e>4. <f, f>8 | <g, g>4 <g,, g,>4 | <c, g, c>4 <c g c'>4 | <c,, c,>2\fermata"""),
  },
)
