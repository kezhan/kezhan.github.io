# Ihr Kinderlein, kommet (mélodie de J. A. P. Schulz, 1794 ; paroles de Christoph von Schmid)
CHANSON = dict(
  titre='Ihr Kinderlein, kommet',
  dessin='🧒',
  origine='de',
  mesure='2/4',
  levee=0.5,  # en noires
  tempo=80,  # noires par minute
  debut=11,  # niveau 1 : le premier vers
  melodie="""
    g'8 | g'4 e'8 g'8 | g'4 e'8 g'8 | f'4 d'8 f'8 |
    e'4 r8 g'8 | g'4 e'8 g'8 | g'4 e'8 g'8 | f'4 d'8 f'8 |
    e'4 r8 e'8 | d'4 d'8 d'8 | f'4 f'8 f'8 | e'4 e'8 e'8 |
    a'4 r8 a'8 | g'4 g'8 g'8 | c''4 g'8 e'8 | g'4 f'8 d'8 |
    c'4. r8""",
  doigts="5 5 3 5 5 3 5 4 2 4 3 5 5 3 5 5 3 5 4 2 4 3 3 2 2 2 4 4 4 3 3 3 4 4 3 3 3 5 3 1 5 4 2 1",
  cinq_doigts="""
    g'8 | g'4 e'8 g'8 | g'4 e'8 g'8 | f'4 d'8 f'8 |
    e'4 r8 g'8 | g'4 e'8 g'8 | g'4 e'8 g'8 | f'4 d'8 f'8 |
    e'4 r8 e'8 | d'4 d'8 d'8 | f'4 f'8 f'8 | e'4 e'8 e'8 |
    g'4 r8 g'8 | g'4 g'8 g'8 | g'4 g'8 e'8 | g'4 f'8 d'8 |
    c'4. r8""",
  accords="""
    N*0.5 | C*2 | C*2 | G7*2 | C*2 | C*2 | C*2 | G7*2 |
    C*2 | G*2 | G7*2 | C*2 | F*2 | C*2 | C*2 | G7*2 |
    C*2""",
  paroles=dict(
    fr="""
        Ve- | nez, mes en- | fants, ac- cou- | rez, ve- nez | tous,
        Mer- | veil- les di- | vi- nes se | pas- sent chez | nous.
        Voy- | ez dans la | crè- che l'En- | fant nou- veau- | né
        Que | dans la nuit | fraî- che Dieu | nous a don- | né.""",
    en="""
        O | come, lit- tle | chil- dren, O | come, one and | all,
        To | Beth- le- hem's | sta- ble, in | Beth- le- hem's | stall,
        And | see with re- | joi- cing this | glo- ri- ous | sight,
        Our | Fa- ther in | hea- ven has | sent us this | night.""",
    it="""
        Ve- | ni- te, bam- | bi- ni, ve- | ni- te, su, | su~!
        Cor- | re- te~al- la | stal- la do- | v'è~il buon Ge- | sù.
        Guar- | da- te, sta- | not- te, che | gio- ia, che~a- | mor
        ci | do- na dal | cie- lo Dio | Pa- dre,~il Si- | gnor.""",
    lb="""
        Dir | Kën- ner- cher, | kommt dach, o | kommt dach, kommt | all~!
        Bei | d'Krëpp- chen zu | Beth- le- hem | kommt an de | Stall
        a | kuckt, wat an | dë- ser héich- | hel- le- ger | Nuecht
        de | Papp aus dem | Him- mel fir | Freed eis huet | bruecht~!""",
    de="""
        Ihr | Kin- der- lein, | kom- met, o | kom- met doch | all~!
        Zur | Krip- pe her | kom- met in | Beth- le- hems | Stall
        und | seht, was in | die- ser hoch- | hei- li- gen | Nacht
        der | Va- ter im | Him- mel für | Freu- de uns | macht~!""",
    zh="""
        小 | 朋 友 们 | 来 吧， 大 | 家 都 来 | 吧！
        来 | 到 伯 利 | 恒 的 小 | 小 马 槽 | 旁，
        看 | 看 在 这 | 神 圣 美 | 好 的 夜 | 晚，
        天 | 父 赐 给 | 我 们 多 | 大 的 欢 | 喜！""",
  ),
  # couplets 2, 3, 4 et 6 de Christoph von Schmid (1811), les plus chantés
  couplets=[
    dict(
      fr="""
        Voy- ez dans l'é- ta- ble au cœur de la nuit,
        sous l'hum- ble lu- miè- re d'un ray- on qui luit,
        dans ses blan- ches lan- ges, l'En- fant du Bon Dieu,
        plus beau que les an- ges qui chan- tent aux cieux~!""",
      en="""
        He's born in a sta- ble for you and for me,
        Draw near by the bright gleam- ing star- light to see,
        In swad- dling clothes ly- ing so meek and so mild,
        And pu- rer than an- gels the hea- ven- ly Child.""",
      it="""
        Guar- da- te la stal- la nel bu- io lag- giù,
        al lu- me che bril- la ve- de- te Ge- sù~:
        tra can- di- de fa- sce c'è~il bim- bo del ciel,
        più bel- lo de- gli~an- ge- li, dol- ce, fe- del.""",
      lb="""
        O kuckt an der Krëpp- chen, am däisch- te- re Stall,
        kuckt hei, wéi e Liicht- chen hell schéngt iw- wer- all~:
        a Wën- de- le läit do dat hel- legt klengt Kand,
        méi schéin a méi léif nach, wéi d'En- ge- le sinn~!""",
      de="""
        O seht in der Krip- pe im nächt- li- chen Stall,
        seht hier bei des Licht- leins hell- glän- zen- dem Strahl
        in rein- li- chen Win- deln das himm- li- sche Kind,
        viel schö- ner und hol- der, als En- gel es sind~!""",
      zh="""
        看 那 马 槽 就 在 黑 夜 的 棚 里，
        借 着 小 小 灯 光 明 亮 的 光 辉，
        洁 白 的 襁 褓 里 天 上 的 圣 婴，
        比 所 有 的 天 使 更 美 更 可 亲！""",
    ),
    dict(
      fr="""
        Il dort, le pe- tit, sur la paille et le foin,
        Ma- rie et Jo- seph, tout heu- reux, en ont soin.
        Les pâ- tres fi- dè- les le pri- ent tout bas,
        les an- ges en chœur chan- tent Al- lé- lu- ia.""",
      en="""
        See Ma- ry and Jo- seph, with love- beam- ing eyes,
        Are ga- zing up- on the rude bed where He lies,
        The shep- herds are kneel- ing, with hearts full of love,
        While an- gels sing loud hal- le- lu- jahs a- bove.""",
      it="""
        Ri- po- sa~il bam- bi- no sul fie- no co- sì,
        Ma- ri- a~e Giu- sep- pe lo guar- da- no lì.
        I buo- ni pa- sto- ri lo pre- ga- no~in cor,
        e gli~an- ge- li can- ta- no~in co- ro d'a- mor.""",
      lb="""
        Do läit et, dat Kënn- chen, op Hee an op Stréi,
        Ma- ri- a a Jo- sef si gléck- lech der- bäi.
        Déi gutt Hier- de knéi- en a bie- den der- vir,
        héich uew- en, do ju- be- len d'En- gel- cher frou.""",
      de="""
        Da liegt es, das Kind- lein, auf Heu und auf Stroh,
        Ma- ri- a und Jo- sef be- trach- ten es froh.
        Die red- li- chen Hir- ten knien be- tend da- vor,
        hoch o- ben schwebt ju- belnd der En- ge- lein Chor.""",
      zh="""
        小 小 圣 婴 躺 在 干 草 麦 秆 上，
        马 利 亚 和 约 瑟 欢 喜 地 看 望，
        善 良 的 牧 羊 人 跪 下 来 祈 祷，
        高 高 的 天 空 中 天 使 在 欢 唱。""",
    ),
    dict(
      fr="""
        Pli- ons les ge- noux com- me eux de- vant lui,
        le- vons nos deux mains pour lui di- re mer- ci~!
        Chan- tez, les en- fants, qui ne se- rait joy- eux~?
        Chan- tez, plein de joie, a- vec l'an- ge des cieux~!""",
      en="""
        Kneel down and a- dore Him with shep- herds to- day,
        Lift up lit- tle hands now and praise Him as they~;
        Re- joice that a Sa- viour from sin you can boast,
        And join in the song of the hea- ven- ly host.""",
      it="""
        Pie- ghia- mo~i gi- noc- chi coi buo- ni pa- stor,
        le ma- ni le- via- mo, lo- dia- mo~il Si- gnor~!
        Can- ta- te, bam- bi- ni, chi non go- de- rà~?
        Can- ta- te con gli~an- ge- li~: gio- ia sa- rà~!""",
      lb="""
        Kommt, knéit wéi déi Hier- den a biet et och un,
        hieft d'Hänn- er- cher héich a sot Mer- ci wéi si~!
        Sangt frou, all dir Kan- ner, wie freet sech da net~?
        Sangt frou mat den En- ge- len d'Ju- bel- lidd mat~!""",
      de="""
        O beugt wie die Hir- ten an- be- tend die Knie,
        er- he- bet die Hän- de und dan- ket wie sie~!
        Stimmt freu- dig, ihr Kin- der, wer wollt sich nicht freun~?
        Stimmt freu- dig zum Ju- bel der En- gel mit ein~!""",
      zh="""
        像 牧 羊 人 一 样 跪 下 来 敬 拜，
        举 起 我 们 小 手 一 同 来 感 谢！
        孩 子 们 欢 唱 吧， 谁 能 不 欢 喜？
        快 和 天 使 一 同 高 声 来 欢 呼！""",
    ),
    dict(
      fr="""
        Voi- ci donc nos cœurs, nous te les ap- por- tons,
        joy- eux, de bon gré, tous nous te les don- nons.
        Ô rends- les bien purs et heu- reux comme le tien,
        et fais qu'à ja- mais ils ne fas- sent plus qu'un.""",
      en="""
        Our hearts, dear- est Je- sus, we of- fer to Thee,
        We give them with glad- ness, with joy full and free~;
        O make them as ho- ly and blest as Thine own,
        And bind them for ev- er to Thy heart a- lone.""",
      it="""
        I cuo- ri, Bam- bi- no, ti dia- mo quag- giù,
        con gio- ia~e le- ti- zia li dia- mo~a Ge- sù~;
        tu ren- di- li san- ti, be- a- ti con te,
        per sem- pre le- ga- ti, u- ni- ti con te.""",
      lb="""
        Sou huel dann eis Häer- zer, mir schen- ken s'der gär,
        mir gi se mat Freed a mat gléck- lech- em Sënn.
        Maach du se sou hel- leg a gléck- lech wéi däint,
        a maach se fir ëm- mer mat den- gem just eent.""",
      de="""
        So nimm uns- re Her- zen zum Op- fer denn hin~;
        wir ge- ben sie ger- ne mit fröh- li- chem Sinn.
        Ach ma- che sie hei- lig und se- lig wie deins
        und mach sie auf e- wig mit dei- nem nur eins.""",
      zh="""
        请 收 下 我 们 献 给 你 的 心 灵，
        我 们 欢 欢 喜 喜 甘 愿 献 给 你；
        求 你 使 它 圣 洁 有 福 像 你 心，
        永 永 远 远 和 你 的 心 合 为 一。""",
    ),
  ],
  niveaux={
    # La main gauche roule : basse d'Alberti en croches, petite fin
    8: dict(pedale=True,
      md=r"""
        g'8\mp | g'4 e'8 g' | g'4 e'8 g' | f'4 d'8 f' |
        e'4 r8 g' | g'4 e'8 g' | g'4 e'8 g' | f'4 d'8 f' |
        e'4 r8 e'\p | d'4 d'8 d' | f'4\< f'8 f' | e'4 e'8 e' |
        a'4\mf r8 a' | g'4 g'8 g' | c''4 g'8 e' | g'4\> f'8 d' |
        c'4.\! r8""",
      mg=r"""
        r8 | c8 g e g | c g e g | b, g f g |
        c g e g | c g e g | c g e g | b, g d g |
        c g e g | b, g d g | b, g f g | c g e g |
        c a f a | c g e g | e g c g | g, g b, f |
        c8 g, c,8 r"""),
    # Grands arpèges : le chant une octave plus haut, doublé à la tierce sur les temps
    9: dict(pedale=True,
      md=r"""
        g''8\mf | <e'' g''>4 e''8 g'' | <e'' g''>4 e''8 g'' | <d'' f''>4 d''8 f'' |
        <c'' e''>4 r8 g'' | <e'' g''>4 e''8 g'' | <e'' g''>4 e''8 g'' | <d'' f''>4 d''8 f'' |
        <c'' e''>4 r8 e''\p | <b' d''>4 d''8 d'' | <d'' f''>4\< f''8 f'' | <c'' e''>4 e''8 e'' |
        <f'' a''>4\f r8 a'' | <e'' g''>4 g''8 g'' | <e'' c'''>4 g''8 e'' | <b' g''>4\> f''8 d'' |
        <e' g' c''>4.\! r8""",
      mg=r"""
        r8 | c,8 g, e g | c, g, e g | g,, f, b, d |
        c, g, e g | c, g, e g | e, g, c e | g,, f, b, d |
        c, g, c e | g,, d, g, b, | g,, f, b, d | c, g, e g |
        f,, c, a, c | c, g, e g | e, c e g | g,, g, f, b, |
        c,8 g, <c e>8 r"""),
    # Concert : une boîte à musique en introduction, le chant qui s'étoffe vers après vers, une fin qui s'éloigne
    10: dict(tempo=80, intro=8, pedale=True,
      md=r"""
        g''8\p |
        <e'' g''>4 <e'' g''>8 <e'' g''> | <e'' c'''>4 g''8 e'' | <b' g''>4 f''8 d'' | <e' g' c''>4 r8 g'8\mf |
        <e' g'>4 e'8 g' | <e' g'>4 e'8 g' | <d' f'>4 d'8 f' | <c' e'>4 r8 g'8\< |
        <g' e'' g''>4\f <e' e''>8 <g' g''> | <g' e'' g''>4 <e' e''>8 <g' g''> | <f' b' f''>4 <d' d''>8 <f' f''> | <e' g' c'' e''>4 r8 e''8\p |
        <b' d''>4 <b' d''>8 <b' d''> | <d'' f''>4\< <d'' f''>8 <d'' f''> | <c'' e''>4 <c'' e''>8 <c'' e''> | <c'' f'' a''>4\! r8 <a' a''>8\f |
        <g' c'' e'' g''>4 <g' g''>8 <g' g''> | <c'' e'' g'' c'''>4 <g' g''>8 <e' e''> | <g' b' d'' g''>4 <f' b' f''>8 <d' f' d''> | <e' g' c''>4 r8 a''8\p |
        <e'' g''>4 <e'' g''>8 <e'' g''> | <e'' c'''>4 g''8 e'' | <b' g''>4\> f''8 d'' | <e' c''>8 g'16 c'' e'' g'' e'' g'' | <e'' g'' c'''>2\pp""",
      mg=r"""
        r8 |
        \clef treble c'8 g' e' g' | c' g' e' g' | b g' f' g' | \clef bass c8 g c,8~ c,8 |
        c,16 g, c e g e c g, | c, g, c e g e c g, | g,, d, g, b, f b, g, d, | c, g, c e g e c g, |
        c,16 g, e g c' g e g, | c, g, e g c' g e g, | g,, d, g, b, f b, g, d, | c, g, c e g8 r |
        g,16 d g b d' b g d | g, d f b d' b f d | c g c' e' c' g e g | f,, c, f, a, c f a c' |
        <c, c>8 <e g c'> <g,, g,> <e g c'> | <e, e>8 <g c' e'> <c, c> <e g c'> | <g,, g,>8 <d g b> <g,, g,> <f g b> | c,16 g, c e g e c g, |
        \clef treble c'8 g' e' g' | c' g' e' g' | b g' f' g' | \clef bass c8 g, e, c, | <c,, c,>2"""),
  },
)
