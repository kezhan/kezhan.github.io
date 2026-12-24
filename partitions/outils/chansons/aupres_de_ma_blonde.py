# Auprès de ma blonde
CHANSON = dict(
  titre='Auprès de ma blonde',
  dessin='🌷',
  origine='fr',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=132,  # noires par minute
  debut=13,  # niveau 1 : la première phrase, jusqu'à « fleuris »
  melodie="""
    e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 a'4 a'8 |
    g'4. r4 e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 a'4 a'8 |
    g'4. r4 g'8 | a'4 a'8 a'4 e'8 | f'4. f'4 f'8 | g'4 g'8 g'4 d'8 |
    e'4. r4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
    c'4 a8 g4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
    c'4. r4.""",
  doigts="3 3 4 3 2 1 1 1 4 4 5 5 4 3 3 4 3 2 1 1 1 4 4 5 5 4 4 5 5 5 2 3 3 3 4 4 4 1 2 1 2 3 4 3 5 2 4 3 2 4 2 1 1 2 3 4 3 5 2 4 3 2 1",
  cinq_doigts="""
    e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 f'4 f'8 |
    g'4. r4 e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 f'4 f'8 |
    g'4. r4 g'8 | g'4 g'8 g'4 e'8 | f'4. f'4 f'8 | g'4 g'8 g'4 d'8 |
    e'4. r4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
    c'4 e'8 d'4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
    c'4. r4.""",
  accords="""
    N*0.5 | C*3 | C*3 | C*1.5 F*1.5 | C*3 | C*3 | C*3 | C*1.5 F*1.5 |
    C*3 | Am*3 | F*3 | G*3 | C*1.5 G7*1.5 | C*3 | C*3 | G7*3 |
    C*1.5 G7*1.5 | C*3 | C*3 | G7*3 | C*3""",
  paroles=dict(
    fr="""
        Dans les jar- dins d'mon pè- re, les li- las sont fleu- ris.
        Dans les jar- dins d'mon pè- re, les li- las sont fleu- ris.
        Tous les oi- seaux du mon- de vien- nent y fair' leurs nids.
        Au- près de ma blon- de, qu'il fait bon, fait bon, fait bon.
        Au- près de ma blon- de, qu'il fait bon dor- mir~!""",
    en="""
        With- in my fa- ther's gar- den the li- lacs are in bloom.
        With- in my fa- ther's gar- den the li- lacs are in bloom.
        The birds from all the wide world come there to build their nests.
        Here be- side my fair one, oh, how good, how good, how good.
        Here be- side my fair one, oh, how good to sleep!""",
    it="""
        Nel bel giar- din del pa- dre fio- ri- sco- no~i lil- là.
        Nel bel giar- din del pa- dre fio- ri- sco- no~i lil- là.
        Gli~uc- cel- li d'o- gni ter- ra là fan- no~il ni- do lor.
        Pres- so la mia bion- da, co- m'è bel- lo, bel- lo star.
        Pres- so la mia bion- da, co- m'è bel dor- mir!""",
    lb="""
        Am Gaart vu men- gem Pap- pa, do bléit de Flid- der schonn.
        Am Gaart vu men- gem Pap- pa, do bléit de Flid- der schonn.
        Vun iw- wer- all all d'Vul- len, déi bau- en do hiert Nascht.
        No bei men- ger Blon- der ass et schéin, sou schéin, sou schéin.
        No bei men- ger Blon- der schléift et sech sou gutt!""",
    de="""
        In mei- nes Va- ters Gar- ten, da blüht der Flie- der schon.
        In mei- nes Va- ters Gar- ten, da blüht der Flie- der schon.
        Die Vö- gel al- ler Län- der, sie bau- en dort ihr Nest.
        Nah bei mei- ner Blon- den ist es schön, so schön, so schön.
        Nah bei mei- ner Blon- den schläft es sich so gut!""",
    zh="""
        在 我 爸 爸 的 花 园， 丁 香 花 儿 开 了。
        在 我 爸 爸 的 花 园， 丁 香 花 儿 开 了。
        世 界 上 所 有 小 鸟， 都 来 这 里 做 窝。
        在 心 上 人 身 旁， 多 么 好 呀 多 么 好。
        在 心 上 人 身 旁， 睡 得 多 么 香！""",
  ),
  # Les onze autres vers de la chanson, deux par couplet : le premier se chante deux fois, puis le suivant, puis le refrain.
  # (La chanson d'origine reprend à chaque couplet le dernier vers du précédent : on les enchaîne ici pour aller jusqu'au bout de l'histoire.)
  couplets=[
    dict(
      fr="""
        La cail- le, la tour- te- relle et la jo- lie per- drix,
        La cail- le, la tour- te- relle et la jo- lie per- drix,
        et ma jo- lie co- lom- be qui chan- te jour et nuit.
        Au- près de ma blon- de, qu'il fait bon, fait bon, fait bon.
        Au- près de ma blon- de, qu'il fait bon dor- mir~!""",
      en="""
        The quail, the dove so gen- tle, the par- tridge fair to see,
        The quail, the dove so gen- tle, the par- tridge fair to see,
        and my own lit- tle white dove that sings both night and day.
        Here be- side my fair one, oh, how good, how good, how good.
        Here be- side my fair one, oh, how good to sleep!""",
      it="""
        La tor- to- ra, la qua- glia e la per- ni- ce~an- cor,
        La tor- to- ra, la qua- glia e la per- ni- ce~an- cor,
        e la co- lom- ba mi- a che can- ta not- te~e dì.
        Pres- so la mia bion- da, co- m'è bel- lo, bel- lo star.
        Pres- so la mia bion- da, co- m'è bel dor- mir!""",
      lb="""
        Do sinn och Dauf a Wuech- tel an d'Feld- hong, dat sou schéin,
        Do sinn och Dauf a Wuech- tel an d'Feld- hong, dat sou schéin,
        an och meng Dauf, meng léif- ste, déi séngt bei Dag an Nuecht.
        No bei men- ger Blon- der ass et schéin, sou schéin, sou schéin.
        No bei men- ger Blon- der schléift et sech sou gutt!""",
      de="""
        Die Wach- tel, Tur- tel- tau- be, das Reb- huhn hübsch und fein,
        Die Wach- tel, Tur- tel- tau- be, das Reb- huhn hübsch und fein,
        und mei- ne lie- be Tau- be, die singt bei Tag und Nacht.
        Nah bei mei- ner Blon- den ist es schön, so schön, so schön.
        Nah bei mei- ner Blon- den schläft es sich so gut!""",
      zh="""
        鹌 鹑 斑 鸠 都 飞 来， 还 有 美 丽 山 鹑，
        鹌 鹑 斑 鸠 都 飞 来， 还 有 美 丽 山 鹑，
        还 有 我 的 小 白 鸽， 日 夜 不 停 歌 唱。
        在 心 上 人 身 旁， 多 么 好 呀 多 么 好。
        在 心 上 人 身 旁， 睡 得 多 么 香！""",
    ),
    dict(
      fr="""
        Qui chan- te pour les fil- les qui n'ont pas de ma- ri.
        Qui chan- te pour les fil- les qui n'ont pas de ma- ri.
        Pour moi ne chan- te guè- re car j'en ai un jo- li.
        Au- près de ma blon- de, qu'il fait bon, fait bon, fait bon.
        Au- près de ma blon- de, qu'il fait bon dor- mir~!""",
      en="""
        She sings for all the maid- ens who have no hus- band yet.
        She sings for all the maid- ens who have no hus- band yet.
        For me she need not sing so: I have a hand- some one.
        Here be- side my fair one, oh, how good, how good, how good.
        Here be- side my fair one, oh, how good to sleep!""",
      it="""
        Lei can- ta per le fi- glie che spo- so~an- cor non han.
        Lei can- ta per le fi- glie che spo- so~an- cor non han.
        Per me non can- ta mi- ca: io ce l'ho bel- lo già.
        Pres- so la mia bion- da, co- m'è bel- lo, bel- lo star.
        Pres- so la mia bion- da, co- m'è bel dor- mir!""",
      lb="""
        Si séngt fir all déi Meed- cher, déi nach kee Männ- chen hunn.
        Si séngt fir all déi Meed- cher, déi nach kee Männ- chen hunn.
        Fir mech brauch si net sén- gen, well ech hunn dach mäi Mann.
        No bei men- ger Blon- der ass et schéin, sou schéin, sou schéin.
        No bei men- ger Blon- der schléift et sech sou gutt!""",
      de="""
        Sie singt für al- le Mäd- chen, die oh- ne Mann noch sind.
        Sie singt für al- le Mäd- chen, die oh- ne Mann noch sind.
        Für mich braucht sie nicht sin- gen, denn ich hab ei- nen schon.
        Nah bei mei- ner Blon- den ist es schön, so schön, so schön.
        Nah bei mei- ner Blon- den schläft es sich so gut!""",
      zh="""
        它 为 姑 娘 们 歌 唱， 她 们 还 没 丈 夫。
        它 为 姑 娘 们 歌 唱， 她 们 还 没 丈 夫。
        它 可 不 用 为 我 唱， 我 有 英 俊 丈 夫。
        在 心 上 人 身 旁， 多 么 好 呀 多 么 好。
        在 心 上 人 身 旁， 睡 得 多 么 香！""",
    ),
    dict(
      fr="""
        Di- tes- nous donc, la bel- le, où donc est vot' ma- ri~?
        Di- tes- nous donc, la bel- le, où donc est vot' ma- ri~?
        Il est dans la Hol- lan- de, les Hol- lan- dais l'ont pris.
        Au- près de ma blon- de, qu'il fait bon, fait bon, fait bon.
        Au- près de ma blon- de, qu'il fait bon dor- mir~!""",
      en="""
        Then tell us, pret- ty la- dy, where can your hus- band be?
        Then tell us, pret- ty la- dy, where can your hus- band be?
        He is a- way in Hol- land, the Dutch have ta- ken him.
        Here be- side my fair one, oh, how good, how good, how good.
        Here be- side my fair one, oh, how good to sleep!""",
      it="""
        Di- te- ci dun- que, bel- la, lo spo- so vo- stro~o- v'è?
        Di- te- ci dun- que, bel- la, lo spo- so vo- stro~o- v'è?
        Si tro- va giù~in O- lan- da, l'han pre- so pri- gio- nier.
        Pres- so la mia bion- da, co- m'è bel- lo, bel- lo star.
        Pres- so la mia bion- da, co- m'è bel dor- mir!""",
      lb="""
        Da sot eis dach, léift Meed- chen, wou ass dann Ä- re Mann?
        Da sot eis dach, léift Meed- chen, wou ass dann Ä- re Mann?
        Hien ass am wäi- ten Hol- land, si hunn e mat- ge- holl.
        No bei men- ger Blon- der ass et schéin, sou schéin, sou schéin.
        No bei men- ger Blon- der schléift et sech sou gutt!""",
      de="""
        So sagt uns doch, Ihr Schö- ne, wo ist denn Eu- er Mann?
        So sagt uns doch, Ihr Schö- ne, wo ist denn Eu- er Mann?
        Er ist im fer- nen Hol- land, ge- fan- gen hält man ihn.
        Nah bei mei- ner Blon- den ist es schön, so schön, so schön.
        Nah bei mei- ner Blon- den schläft es sich so gut!""",
      zh="""
        美 丽 姑 娘 告 诉 我， 你 的 丈 夫 在 哪？
        美 丽 姑 娘 告 诉 我， 你 的 丈 夫 在 哪？
        他 在 遥 远 的 荷 兰， 被 荷 兰 人 抓 走。
        在 心 上 人 身 旁， 多 么 好 呀 多 么 好。
        在 心 上 人 身 旁， 睡 得 多 么 香！""",
    ),
    dict(
      fr="""
        Que don- ne- riez- vous, bel- le, pour a- voir vo- tre~a- mi~?
        Que don- ne- riez- vous, bel- le, pour a- voir vo- tre~a- mi~?
        Je don- ne- rais Ver- sail- les, Pa- ris et Saint- De- nis,
        Au- près de ma blon- de, qu'il fait bon, fait bon, fait bon.
        Au- près de ma blon- de, qu'il fait bon dor- mir~!""",
      en="""
        What would you give, fair la- dy, to have your love a- gain?
        What would you give, fair la- dy, to have your love a- gain?
        I'd give the whole of Pa- ris, Ver- sailles and Saint- De- nis,
        Here be- side my fair one, oh, how good, how good, how good.
        Here be- side my fair one, oh, how good to sleep!""",
      it="""
        Che da- re- ste voi, bel- la, per ri- a- ver- lo qui?
        Che da- re- ste voi, bel- la, per ri- a- ver- lo qui?
        Da- rei Pa- ri- gi~in- te- ra, Ver- sailles e Saint- De- nis,
        Pres- so la mia bion- da, co- m'è bel- lo, bel- lo star.
        Pres- so la mia bion- da, co- m'è bel dor- mir!""",
      lb="""
        Wat géift Dir ginn, léift Meed- chen, datt hie rëm bei Iech wier?
        Wat géift Dir ginn, léift Meed- chen, datt hie rëm bei Iech wier?
        Ech géif Pa- räis ganz hier- ginn, Ver- sailles a Saint- De- nis,
        No bei men- ger Blon- der ass et schéin, sou schéin, sou schéin.
        No bei men- ger Blon- der schléift et sech sou gutt!""",
      de="""
        Was gäbt Ihr denn, Ihr Schö- ne, be- kämt Ihr ihn zu- rück?
        Was gäbt Ihr denn, Ihr Schö- ne, be- kämt Ihr ihn zu- rück?
        Pa- ris, das gäb ich ger- ne, Ver- sailles und Saint- De- nis,
        Nah bei mei- ner Blon- den ist es schön, so schön, so schön.
        Nah bei mei- ner Blon- den schläft es sich so gut!""",
      zh="""
        姑 娘 你 愿 给 什 么， 换 回 你 的 爱 人？
        姑 娘 你 愿 给 什 么， 换 回 你 的 爱 人？
        我 愿 送 出 凡 尔 赛， 巴 黎 和 圣 德 尼，
        在 心 上 人 身 旁， 多 么 好 呀 多 么 好。
        在 心 上 人 身 旁， 睡 得 多 么 香！""",
    ),
    dict(
      fr="""
        les tours de No- tre- Da- me et l'clo- cher d'mon pa- ys,
        les tours de No- tre- Da- me et l'clo- cher d'mon pa- ys,
        et ma jo- lie co- lom- be pour a- voir mon ma- ri.
        Au- près de ma blon- de, qu'il fait bon, fait bon, fait bon.
        Au- près de ma blon- de, qu'il fait bon dor- mir~!""",
      en="""
        the tow'rs of No- tre- Da- me, the stee- ple of my town,
        the tow'rs of No- tre- Da- me, the stee- ple of my town,
        and my own lit- tle white dove to have my hus- band back.
        Here be- side my fair one, oh, how good, how good, how good.
        Here be- side my fair one, oh, how good to sleep!""",
      it="""
        le tor- ri di No- tre- Dame e~il mio bel cam- pa- nil,
        le tor- ri di No- tre- Dame e~il mio bel cam- pa- nil,
        e la co- lom- ba mi- a per ri- a- ver l'a- mor.
        Pres- so la mia bion- da, co- m'è bel- lo, bel- lo star.
        Pres- so la mia bion- da, co- m'è bel dor- mir!""",
      lb="""
        vun No- tre- Dame déi Tierm all, mäi Kierch- tuerm vun do- heem,
        vun No- tre- Dame déi Tierm all, mäi Kierch- tuerm vun do- heem,
        an och meng Dauf, meng léif- ste, fir mäi Mann rëm ze hunn.
        No bei men- ger Blon- der ass et schéin, sou schéin, sou schéin.
        No bei men- ger Blon- der schléift et sech sou gutt!""",
      de="""
        von No- tre- Dame die Tür- me, den Kirch- turm mei- ner Stadt,
        von No- tre- Dame die Tür- me, den Kirch- turm mei- ner Stadt,
        und mei- ne lie- be Tau- be, be- käm ich mei- nen Mann.
        Nah bei mei- ner Blon- den ist es schön, so schön, so schön.
        Nah bei mei- ner Blon- den schläft es sich so gut!""",
      zh="""
        圣 母 院 的 两 座 塔， 家 乡 教 堂 钟 楼，
        圣 母 院 的 两 座 塔， 家 乡 教 堂 钟 楼，
        还 有 我 的 小 白 鸽， 换 我 丈 夫 回 来。
        在 心 上 人 身 旁， 多 么 好 呀 多 么 好。
        在 心 上 人 身 旁， 睡 得 多 么 香！""",
    ),
  ],
  niveaux={
    # Boum-tchac : celui que fabrique le graveur, avec une vraie fin
    7: dict(
      mg=r"""
        r8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 f,4 <c f a>8 |
        c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 f,4 <c f a>8 |
        c,4 <c e g>8 g,4 <c e g>8 | a,4 <c e a>8 e,4 <c e a>8 | f,4 <c f a>8 c,4 <c f a>8 | g,4 <b, d g>8 d,4 <b, d g>8 |
        c,4 <c e g>8 g,4 <b, f g>8 | c,4 <c e g>8 g,4 <c e g>8 | c,4 <c e g>8 g,4 <c e g>8 | g,4 <b, f g>8 d,4 <b, f g>8 |
        c,4 <c e g>8 g,4 <g, b, f>8 | c,4 <g, c e>8 g,4 <g, c e>8 | c,4 <g, c e>8 g,4 <g, c e>8 | g,4 <g, b, f>8 d,4 <g, b, f>8 |
        c,4 <g, c e>8 <c, g, c>4."""),
    # La main gauche roule : trois croches par temps
    8: dict(pedale=True,
      doigts="3 3 4 3 2 1 1 1 4 4 5 5 4 3 3 4 3 2 1 1 1 4 4 5 5 4 4 5 5 5 2 3 3 3 4 4 4 1 2 1 2 3 4 3 5 2 4 3 2 4 2 1 1 2 3 4 3 5 2 4 3 2 1",
      md=r"""
        e'8\mf | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 a'4 a'8 |
        g'4. r4 e'8 | e'4 f'8 e'4 d'8 | c'4. c'4 c'8 | g'4 g'8 a'4 a'8 |
        g'4. r4 g'8\p | a'4 a'8 a'4 e'8 | f'4. f'4 f'8 | g'4\< g'8 g'4 d'8 |
        e'4. r4.\! | c'4.\f d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
        c'4 a8 g4. | c'4. d'8 e'8 f'8 | e'4. g'4. | d'4 f'8 e'4 d'8 |
        c'4. r4 r8""",
      mg=r"""
        r8 | c8 e g c e g | c8 e g c e g | c8 e g c f a |
        c8 e g c e g | c8 e g c e g | c8 e g c e g | c8 e g c f a |
        c8 e g c e g | a,8 c e a, c e | a,8 c f a, c f | b,8 d g b, d g |
        c8 e g b, d g | c8 e g c e g | e8 g c' e g c' | d8 f b d f b |
        c8 e g b, d f | c8 e g c e g | e8 g c' e g c' | d8 f b d f b |
        c8 e g <c g>4~ <c g>8"""),
    # Grands arpèges : le chant une octave plus haut, doublé en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        e''8\mf | <c'' e''>4 f''8 <c'' e''>4 d''8 | <e' c''>4. <e' c''>4 c''8 | <e'' g''>4 g''8 <f'' a''>4 a''8 |
        <e'' g''>4. r4 e''8 | <c'' e''>4 f''8 <c'' e''>4 d''8 | <e' c''>4. <e' c''>4 c''8 | <e'' g''>4 g''8 <f'' a''>4 a''8 |
        <e'' g''>4. r4 g''8\p | <c'' a''>4 a''8 <c'' a''>4 e''8 | <a' f''>4. <a' f''>4 f''8 | <b' g''>4\< g''8 <b' g''>4 d''8 |
        <g' c'' e''>4. r4.\! | <e' c''>4.\f d''8 e''8 f''8 | <c'' e''>4. <e'' g''>4. | <f' b' d''>4 f''8 e''4 d''8 |
        <e' c''>4 a'8 <b g'>4. | <e' c''>4. d''8 e''8 f''8 | <c'' e''>4. <e'' g''>4. | <f' b' d''>4 f''8 e''4 d''8 |
        <e' g' c''>4. r4 r8""",
      mg=r"""
        r8 | c,8 g, e g e g, | c,8 g, e g e g, | c,8 g, e f, c a |
        c,8 g, e g c' g | c,8 g, e g e g, | c,8 g, e g e g, | c,8 g, e f, c a |
        c,8 g, e g c' g | a,,8 e, c e c e, | f,8 c a c' a c | g,8 d b d' b d |
        c,8 g, e g,,8 d, b, | c,8 g, e g e g, | c,8 g, e g c' g | g,,8 d, b, f b, d, |
        c,8 g, e g,,8 d, b, | c,8 g, e g e g, | c,8 g, e g c' g | g,,8 d, b, f b, d, |
        c,8 g, e <c g c'>4~ <c g c'>8"""),
    # Concert : un appel de tambour, le couplet en marche puis en octaves, les oiseaux tout doux,
    # le refrain en accords puis une octave plus haut sur des doubles croches, et une vraie fin
    10: dict(intro=6, pedale=True,
      md=r"""
        r8 | <e' c''>4.\f <f' d''>8 <g' e''>8 <a' f''>8 | <b' d'' g''>4. r4 e''8\mf |
        <c'' e''>4 f''8 <c'' e''>4 d''8 | <e' g' c''>4. <e' g' c''>4 c''8 | <e'' g''>4 g''8 <f'' a''>4 a''8 | <e'' g''>4. r4 e''8\f |
        <e' g' c'' e''>4 <f' f''>8 <e' g' c'' e''>4 <d' d''>8 | <c' e' g' c''>4. <c' e' g' c''>4 <c' c''>8 | <g' c'' e'' g''>4 <g' g''>8 <a' c'' f'' a''>4 <a' a''>8 | <g' c'' e'' g''>4. r4 g''8\p |
        <c'' a''>4 a''8 <c'' a''>4 e''8 | <a' f''>4. <a' f''>4 f''8 | <b' g''>4\< g''8 <b' g''>4 d''8 | <g' c'' e''>4. g''16 f'' e'' d'' c'' b'\! |
        <e' g' c''>4.\f <f' d''>8 <g' e''>8 <a' f''>8 | <g' c'' e''>4. <c'' e'' g''>4. | <f' b' d''>4 f''8 <g' b' e''>4 d''8 | <e' g' c''>4 a'8 <b d' g'>4.\break |
        \ottava #1 <c'' e'' g'' c'''>4.\ff <d'' d'''>8 <e'' e'''>8 <f'' f'''>8 | <e'' g'' c''' e'''>4. <g'' c''' e''' g'''>4. | <d'' f'' b'' d'''>4 <f'' f'''>8 <e'' g'' e'''>4 <d'' d'''>8 | <c'' e'' g'' c'''>4. \ottava #0 g'16 a' b' c'' d'' e'' |
        <f' b' d'' f''>4 f''8 <g' b' e''>4 <f' b' d''>8 | <e' g' c''>4. <g' c'' e'' g''>4. | <c'' e'' g'' c'''>2.""",
      mg=r"""
        g,8 | c4 g,8 c4 g,8 | <g, d g>4. r4 r8 |
        c4 <e g>8-. g,4 <e g>8-. | c4 <e g>8-. g,4 <e g>8-. | c4 <e g>8-. f,4 <f a c'>8-. | c4 <e g>8-. g,8 a, b, |
        c,8 g, c e c g, | e,8 g, c e c g, | c,8 g, e f,8 c a | c,8 g, e g e c |
        a,,8 e, a, c e a | f,,8 c, f, a, c f | g,,8 d, g, b, d g | c,8 g, e <g,, g,>4. |
        <c, c>4 <e g c'>8 <g,, g,>4 <e g c'>8 | <c, c>4 <e g c'>8 <e, e>4 <g c' e'>8 | <g,, g,>4 <f g b>8 <g,, g,>4 <f g b>8 | <c, c>4 <e g c'>8 <g,, g,>4. |
        c,16 g, c e g c' g e c g, e, g, | c,16 g, c e g c' e,16 g, c e g c' | g,,16 d, g, b, d f g,,16 d, g, b, d f | c,16 g, c e g c' <g,, g,>4~ <g,, g,>8 |
        <g,, g,>4 <f g b>8 <g,, g,>4 <f g b>8 | <c, c>4 <e g c'>8 <g,, g,>4. | <c,, c,>2."""),
  },
)
