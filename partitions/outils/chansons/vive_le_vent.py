# Vive le vent (Jingle Bells, James Pierpont, 1857)
# L'ancienne page n'avait que le refrain (et une noire de trop à « Oh what fun it is », la 2e fois). Ici la chanson entière,
# à la française : le refrain d'abord, puis le couplet. Les paroles françaises connues (Francis Blanche, 1948) sont sous droits :
# le français, comme l'italien, le luxembourgeois, l'allemand et le chinois, est une traduction chantable de l'anglais d'origine.
# Couplets anglais 1, 2 et 4 (ceux que l'on chante) ; les 2 et 4 sont à peine retouchés pour tomber sur les notes du premier.

REFRAIN = dict(
  fr="""Gais gre- lots, gais gre- lots, tin- tez dans le vent~! | Oh~! quel bon- heur d'al- ler en traî- neau sur le che- min blanc, hé~! |
        Gais gre- lots, gais gre- lots, tin- tez dans le vent~! | Oh~! quel bon- heur d'al- ler en traî- neau sur le che- min blanc~!""",
  en="""Jin- gle bells, jin- gle bells, jin- gle all the way! | Oh, what fun it is to ride in a one- horse o- pen sleigh, hey! |
        Jin- gle bells, jin- gle bells, jin- gle all the way! | Oh, what fun it is to ride in a one- horse o- pen sleigh!""",
  it="""Din don dan, din don dan, tut- to tin- tin- nar! | Che bel- lez- za cor- re- re sul- la slit- ta col ca- val, ehi! |
        Din don dan, din don dan, tut- to tin- tin- nar! | Che bel- lez- za cor- re- re sul- la slit- ta col ca- val!""",
  lb="""Schel- le- klang, Schel- le- klang, klen- gelt wäit a breet! | O wéi flott ass sou eng Faart am Schlitt, wann e Päerd en zitt, hei! |
        Schel- le- klang, Schel- le- klang, klen- gelt wäit a breet! | O wéi flott ass sou eng Faart am Schlitt, wann e Päerd en zitt!""",
  de="""Schel- len- klang, Schel- len- klang, klin- gelt weit und breit! | O wie schön ist so ei- ne Fahrt im Pfer- de- schlit- ten heut, hei! |
        Schel- len- klang, Schel- len- klang, klin- gelt weit und breit! | O wie schön ist so ei- ne Fahrt im Pfer- de- schlit- ten heut!""",
  zh="""铃 儿 响， 铃 儿 响， 一 路 响 叮 当！ | 乘 着 马 儿 拉 的 小 雪 橇， 多 么 开 心 啊， 嘿！ |
        铃 儿 响， 铃 儿 响， 一 路 响 叮 当！ | 乘 着 马 儿 拉 的 小 雪 橇， 多 么 开 心 啊！""",
)
VERS = [
  dict(
    fr="""Fi- lant sur la neige, dans un traî- neau à che- val, | Par les champs tout blancs, nous ri- ons gaie- ment. |
          Les gre- lots qui tintent nous ren- dent jo- yeux, Quel | bon- heur de chan- ter en glis- sant tous en chœur ce soir~!""",
    en="""Dash- ing through the snow, in a one- horse o- pen sleigh, | O'er the fields we go, laugh- ing all the way. |
          Bells on bob- tail ring, mak- ing spi- rits bright, What | fun it is to ride and sing a sleigh- ing song to- night!""",
    it="""Sul- la ne- ve~an- diam, con la slit- ta~ed il ca- val, | Per i cam- pi~in vol, ri- de~o- gnun di cuor. |
          I so- na- gli d'or al- le- gri ci fan, Che | gio- ia can- ta- re~in- sie- me que- sta can- zon d'in- ver!""",
    lb="""Duerch de Schnéi ge- schwënn, geet et mat dem Schlitt e- raus, | Iw- wer Feld a Bësch, a mir laa- chen haart. |
          D'Schel- le klén- ge kloer, maa- chen all Mënsch frou, Wéi | flott ass et, ze fue- ren an ze san- ge bis an d'Nuecht!""",
    de="""Durch den Schnee ge- schwind, geht es mit dem Schlit- ten fort, | Ü- ber Feld und Flur, la- chend im- mer- zu. |
          Schel- len klin- gen hell, ma- chen al- le froh, Welch | Spaß ist es, zu fah- ren und zu sin- gen heu- te Nacht!""",
    zh="""飞 驰 过 雪 地， 坐 着 马 拉 的 雪 橇， | 穿 过 那 田 野， 一 路 笑 声 高。 |
          马 铃 叮 当 响， 人 人 心 欢 畅， 今 | 夜 乘 着 雪 橇 唱 支 歌， 多 么 的 快 乐！"""),
  dict(
    fr="""L'au- tre jour, gaie- ment, je suis par- ti en traî- neau, | La jo- lie Fan- ny é- tait près de moi. |
          Le che- val tout maigre n'a- vait pas de chance, Il | fon- ce dans un gros tas de neige, nous voi- là par terre~!""",
    en="""Just the oth- er day I went out to take a ride, | Soon Miss Fan- ny Bright sat there by my side. |
          Horse was lean and lank, sad and slow his lot, He | ran in- to a drift- ed bank and there we got up- sot!""",
    it="""L'al- tro gior- no, sì, io son an- da- to~in slit- ta, | La bel- la Fan- ny se- de- va con me. |
          Ma- gro~e- ra~il ca- val, po- ve- ro ron- zin, Nel | muc- chio di ne- ve lui fi- nì e ca- dem- mo giù!""",
    lb="""Vi- ru kuer- zem, jo, do sinn ech mam Schlitt e- raus, | D'Jof- fer Fan- ny Bright souz ganz no bei mir. |
          Dënn war eist aarmt Päerd, hat och guer kee Gléck, Et | louf an e Koup Schnéi e- ran, a mir sinn ëm- ge- fall!""",
    de="""Neu- lich dach- te ich, ich fahr mit dem Schlit- ten aus, | Fräu- lein Fan- ny Bright saß ganz nah bei mir. |
          Ma- ger war das Pferd, hat- te gar kein Glück, Es | lief in ei- nen Hau- fen Schnee hin- ein, wir kipp- ten um!""",
    zh="""就 在 前 几 天， 我 想 坐 雪 橇 出 门， | 芬 妮 小 姑 娘 坐 在 我 身 旁。 |
          那 匹 马 真 瘦， 运 气 也 不 好， 它 | 冲 进 了 雪 堆 里 面， 我 们 一 起 翻 倒！"""),
  dict(
    fr="""Tout est blanc de neige, al- lez, pro- fi- tez, jeu- nesse~! | Em- me- nez les filles, chan- tez ce re- frain~! |
          Pre- nez un che- val qui ga- lo- pe bien, Puis | at- te- lez- le au traî- neau, et hop~! pas- sez de- vant~!""",
    en="""Now the ground is white, oh, come, go it while you're young, | Take the girls to- night, sing this sleigh- ing song. |
          Get a bob- tailed bay, two- for- ty his speed, Then | hitch him to an o- pen sleigh and crack! you'll take the lead!""",
    it="""Bian- co~è tut- to già, su, su, go- di gio- ven- tù! | Con le~a- mi- che tue can- ta la can- zon! |
          Sce- gli~un buon ca- val che ve- lo- ce va, Poi | at- tac- ca- lo al- la slit- ta~e via! Tu vin- ce- rai!""",
    lb="""D'Land ass e- lo wäiss, ma- jo, lass, dir sidd nach jonk! | Huelt d'Mee- der- cher mat, sangt dat Schlit- te- lidd! |
          Sicht e flénkt brongt Päerd, dat gutt la- fe kann, Spaant | et vi- run de Schlitt, an da sidd dir ganz wäit vir- op!""",
    de="""Weiß ist nun das Land, drum auf, nutzt die Ju- gend- zeit! | Nehmt die Mäd- chen mit, singt das Schlit- ten- lied! |
          Holt ein brau- nes Pferd, das gar schnel- le läuft, Spannt | es vor ei- nen Schlit- ten, und dann, hui! seid ihr vor- an!""",
    zh="""大 地 白 茫 茫， 快 来， 趁 着 还 年 轻， | 带 上 姑 娘 们， 唱 起 雪 橇 歌。 |
          找 匹 枣 红 马， 跑 得 快 如 风， 把 | 它 套 上 雪 橇， 驾！ 一 声 你 就 跑 最 前！"""),
]
STROPHES = [{l: REFRAIN[l] + ' | ' + v[l] for l in REFRAIN} for v in VERS]

CHANSON = dict(
  titre='Vive le vent',
  dessin='🛷',
  origine='en',
  mesure='4/4',
  tempo=132,  # noires par minute
  debut=11,  # niveau 1 : la première phrase du refrain
  melodie="""
    e'4 e'4 e'2 | e'4 e'4 e'2 | e'4 g'4 c'4. d'8 | e'1 |
    f'4 f'4 f'4. f'8 | f'4 e'4 e'4 e'8 e'8 | e'4 d'4 d'4 e'4 | d'2 g'2 |
    e'4 e'4 e'2 | e'4 e'4 e'2 | e'4 g'4 c'4. d'8 | e'1 |
    f'4 f'4 f'4. f'8 | f'4 e'4 e'4 e'8 e'8 | g'4 g'4 f'4 d'4 | c'1 |
    g4 e'4 d'4 c'4 | g2. g8 g8 | g4 e'4 d'4 c'4 | a1 |
    a4 f'4 e'4 d'4 | b1 | g'4 g'4 f'4 d'4 | e'1 |
    g4 e'4 d'4 c'4 | g1 | g4 e'4 d'4 c'4 | a2. a4 |
    a4 f'4 e'4 d'4 | g'4 g'4 g'4 g'4 | a'4 g'4 f'4 d'4 | c'1""",
  doigts="""3 3 3 3 3 3 3 5 1 2 3  4 4 4 4 4 3 3 3 3 3 2 2 3 2 5
            3 3 3 3 3 3 3 5 1 2 3  4 4 4 4 4 3 3 3 3 5 5 4 2 1
            1 5 4 3 1 1 1  1 5 4 3 2  1 5 4 3 2  5 5 4 2 3
            1 5 4 3 1  1 5 4 3 2 1  1 5 4 3  4 4 4 4  5 4 3 2 1""",
  # le couplet replié sous les cinq doigts : le sol grave monte d'une octave, les la et le si prennent une note voisine de l'accord
  cinq_doigts="""
    e'4 e'4 e'2 | e'4 e'4 e'2 | e'4 g'4 c'4. d'8 | e'1 |
    f'4 f'4 f'4. f'8 | f'4 e'4 e'4 e'8 e'8 | e'4 d'4 d'4 e'4 | d'2 g'2 |
    e'4 e'4 e'2 | e'4 e'4 e'2 | e'4 g'4 c'4. d'8 | e'1 |
    f'4 f'4 f'4. f'8 | f'4 e'4 e'4 e'8 e'8 | g'4 g'4 f'4 d'4 | c'1 |
    g'4 e'4 d'4 c'4 | g'2. g'8 g'8 | g'4 e'4 d'4 c'4 | f'1 |
    f'4 f'4 e'4 d'4 | d'1 | g'4 g'4 f'4 d'4 | e'1 |
    g'4 e'4 d'4 c'4 | g'1 | g'4 e'4 d'4 c'4 | f'2. f'4 |
    f'4 f'4 e'4 d'4 | g'4 g'4 g'4 g'4 | g'4 g'4 f'4 d'4 | c'1""",
  accords="""
    C*4 | C*4 | C*4 | C*4 | F*4 | C*4 | D7*4 | G7*4 |
    C*4 | C*4 | C*4 | C*4 | F*4 | C*4 | G7*4 | C*4 |
    C*4 | C*4 | C*4 | F*4 | Dm*4 | G7*4 | G7*4 | C*4 |
    C*4 | C*4 | C*4 | F*4 | Dm*4 | C/G*4 | G7*4 | C*4""",
  paroles=STROPHES[0],
  couplets=STROPHES[1:],
  niveaux={
    # le chant une octave plus haut, basse d'Alberti
    8: dict(tempo=144, pedale=True,
      md=r"""
        e''4\mf e'' e''2 | e''4 e'' e''2 | e''4 g'' c''4. d''8 | e''1 |
        f''4 f'' f''4. f''8 | f''4 e'' e'' e''8 e'' | e''4 d'' d'' e'' | d''2 g''2 |
        e''4 e'' e''2 | e''4 e'' e''2 | e''4 g'' c''4. d''8 | e''1 |
        f''4 f'' f''4. f''8 | f''4 e'' e'' e''8 e'' | g''4 g'' f'' d'' | c''1 |
        g'4\mp e'' d'' c'' | g'2. g'8 g' | g'4 e'' d'' c'' | a'1 |
        a'4 f'' e'' d'' | b'1 | g''4 g'' f'' d'' | e''1 |
        g'4 e'' d'' c'' | g'1 | g'4 e'' d'' c'' | a'2. a'4 |
        a'4\< f'' e'' d'' | g''4 g'' g'' g''\! | a''4\f g'' f'' d'' | c''1""",
      mg=r"""
        c8 g e g c g e g | c8 g e g c g e g | c8 g e g c g e g | c8 g e g c g e g |
        c8 a f a c a f a | c8 g e g c g e g | d8 a fis a d a fis a | b,8 g d g b, g f g |
        c8 g e g c g e g | c8 g e g c g e g | c8 g e g c g e g | c8 g e g c g e g |
        c8 a f a c a f a | c8 g e g c g e g | b,8 g f g b, g f g | c8 g e g c g e g |
        c8 g e g c g e g | c8 g e g c g e g | c8 g e g c g e g | c8 a f a c a f a |
        d8 a f a d a f a | b,8 g f g b, g f g | b,8 g f g b, g f g | c8 g e g c g e g |
        c8 g e g c g e g | c8 g e g c g e g | c8 g e g c g e g | c8 a f a c a f a |
        d8 a f a d a f a | c8 g e g c g e g | b,8 g f g b, g f g | c8 g e g <c e g>2"""),
    # le chant en tierces et en sixtes, grands arpèges à gauche
    9: dict(tempo=152, pedale=True,
      md=r"""
        <c'' e''>4\mf <c'' e''> <c'' e''>2 | <c'' e''>4 <c'' e''> <c'' e''>2 | <c'' e''>4 <e'' g''> <e' c''>4. d''8 | <g' c'' e''>1 |
        <a' f''>4 <a' f''> <a' f''>4. <a' f''>8 | <a' f''>4 <g' e''> <g' e''> <g' e''>8 <g' e''> | <fis' e''>4 <fis' d''> <fis' d''> <fis' e''> | <b' d''>2 <b' d'' g''>2 |
        <c'' e''>4 <c'' e''> <c'' e''>2 | <c'' e''>4 <c'' e''> <c'' e''>2 | <c'' e''>4 <e'' g''> <e' c''>4. d''8 | <g' c'' e''>1 |
        <a' f''>4 <a' f''> <a' f''>4. <a' f''>8 | <a' f''>4 <g' e''> <g' e''> <g' e''>8 <g' e''> | <b' g''>4 <b' g''> <b' f''> <f' d''> | <e' g' c''>1 |
        <e' g'>4\mp <c'' e''> <b' d''> <e' c''> | <e' g'>2. g'8 g' | <e' g'>4 <c'' e''> <b' d''> <e' c''> | <f' a'>1 |
        <f' a'>4 <a' f''> <g' e''> <f' d''> | <g' b'>1 | <b' g''>4 <b' g''> <b' f''> <f' d''> | <g' c'' e''>1 |
        <e' g'>4 <c'' e''> <b' d''> <e' c''> | <e' g'>1 | <e' g'>4 <c'' e''> <b' d''> <e' c''> | <f' a'>2. a'4 |
        <f' a'>4\< <a' f''> <g' e''> <f' d''> | <e'' g''>4 <e'' g''> <e'' g''> <e'' g''>\! | <f'' a''>4\f <b' g''> <b' f''> <f' d''> | <e' g' c''>1""",
      mg=r"""
        c,8 g, c e g e c g, | c,8 g, c e g e c g, | c,8 g, c e g e c g, | c,8 g, c e g e c g, |
        f,8 c f a c' a f c | c,8 g, c e g e c g, | d,8 a, d fis c' fis d a, | g,8 d f b d' b g d |
        c,8 g, c e g e c g, | c,8 g, c e g e c g, | c,8 g, c e g e c g, | c,8 g, c e g e c g, |
        f,8 c f a c' a f c | c,8 g, c e g e c g, | g,8 d f b d' b f d | c,8 g, c e g e c g, |
        c,8 g, c e g e c g, | c,8 g, c e g e c g, | c,8 g, c e g e c g, | f,8 c f a c' a f c |
        d,8 a, d f a f d a, | g,8 d f b d' b f d | g,8 d f b d' b f d | c,8 g, c e g e c g, |
        c,8 g, c e g e c g, | c,8 g, c e g e c g, | c,8 g, c e g e c g, | f,8 c f a c' a f c |
        d,8 a, d f a f d a, | g,8 c e g c' g e c | g,8 d f b d' b f d | c,8 g, c e <e g c'>2"""),
    # Concert : les grelots dans l'aigu, le refrain en accords sur une main gauche qui saute (basse, accord), les grelots qui répondent,
    # le couplet d'abord léger et piqué puis de plus en plus large, et une coda qui reprend le refrain jusqu'en haut du clavier
    10: dict(tempo=168, intro=16, pedale=True,
      md=r"""
        <g'' e'''>8\p-. <g'' e'''>-. <g'' e'''>4-. <g'' e'''>8-. <g'' e'''>-. <g'' e'''>4-. | e'''8\< g''' c''' d''' e'''4 r4\! |
        <a'' f'''>8\mf <a'' f'''> <g'' e'''> <g'' e'''> <f'' d'''> <f'' d'''> <d'' b''> <d'' b''> | <b' d'' g''>2\f d'16\< e' f' g' a' b' c'' d''\! |
        <e' g' e''>4\f <e' g' e''> <e' g' c'' e''>2 | <e' g' e''>4 <e' g' e''> <e' g' c'' e''>2 | <e' g' e''>4 <g' c'' g''> <e' c''>4. <d' d''>8 | <e' g' c'' e''>2 <g'' e'''>8-. <g'' e'''>-. <g'' e'''>4-. |
        <f' a' f''>4 <f' a' f''> <f' a' c'' f''>4. <f' f''>8 | <f' a' f''>4 <e' g' e''> <e' g' c'' e''> <e' e''>8 <e' e''> | <fis' c'' e''>4 <fis' c'' d''> <fis' c'' d''> <fis' c'' e''> | <f' b' d''>2 <g' b' d'' g''>2 |
        <e' g' e''>4 <e' g' e''> <e' g' c'' e''>2 | <e' g' e''>4 <e' g' e''> <e' g' c'' e''>2 | <e' g' e''>4 <g' c'' g''> <e' c''>4. <d' d''>8 | <e' g' c'' e''>2 g''8 c''' e''' g''' |
        <f' a' f''>4 <f' a' f''> <f' a' c'' f''>4. <f' f''>8 | <f' a' f''>4 <e' g' e''> <e' g' c'' e''> <e' e''>8 <e' e''> | <g' b' g''>4 <g' b' g''> <f' b' f''> <d' f' d''> | <c' e' g' c''>2 r2 |
        g'4\p-. e''-. d''-. c''-. | g'2. g'8 g' | g'4-. e''-. d''-. c''-. | a'2 <a'' c'''>8-. <a'' c'''>-. <a'' c'''>4-. |
        a'4 f'' e'' d'' | b'2 <g'' b''>8-. <g'' b''>-. <g'' b''>4-. | g''4 g'' f'' d'' | e''2 r2 |
        <e' g'>4\mf <c'' e''> <b' d''> <e' c''> | <e' g'>2 r2 | <e' g'>4 <c'' e''> <b' d''> <e' c''> | <f' a'>2. a'4 |
        <a a'>4\< <f' f''> <e' e''> <d' d''> | <g' c'' e'' g''>4 <g' c'' e'' g''> <g' c'' e'' g''> <g' c'' e'' g''>\! | <a' d'' f'' a''>4\f <g' b' f'' g''> <f' b' d'' f''> <d' f' b' d''> | <c' e' g' c''>2 g'8\< a' b' d''\! |
        <e' g' c'' e''>4\ff <e' g' c'' e''> <e' g' c'' e''>2 | <e'' g'' c''' e'''>4 <e'' g'' c''' e'''> <e'' g'' c''' e'''>2 | <e' g' e''>4 <g' c'' g''> <e' c''>4. <d' d''>8 | <e' g' c'' e''>2 <g'' e'''>8-. <g'' e'''>-. <g'' e'''>4-. |
        \ottava #1 c''''8 g''' e''' c''' \ottava #0 g'' e'' c'' g' | <g' b' d'' f'' g''>4-> r4 <c'' e'' g'' c'''>2\fermata""",
      mg=r"""
        <c g c'>1 | <c g c'>1 | f4 e d g, | <g, d g>2 <g,, g,>2 |
        <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> <e, e> <g c' e'> |
        <f,, f,>4 <f a c'> <c, c> <f a c'> | <c, c>4 <e g c'> <g,, g,> <e g c'> | <d, d>4 <fis a c'> <a,, a,> <fis a c'> | <g,, g,>4 <f g b> <g,, g,> <b,, b,> |
        <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> <e, e> <g c' e'> |
        <f,, f,>4 <f a c'> <c, c> <f a c'> | <c, c>4 <e g c'> <g,, g,> <e g c'> | <g,, g,>4 <f g b> <d, d> <f g b> | <c, c>4 <g,, g,> <c, c>2 |
        c4-. <e g>-. g,-. <e g>-. | c4-. <e g>-. g,-. <e g>-. | c4-. <e g>-. g,-. <e g>-. | f,4-. <f a c'>-. c-. <f a c'>-. |
        d4-. <f a>-. a,-. <f a>-. | g,4-. <f g b>-. d-. <f g b>-. | g,4-. <f b>-. d-. <f b>-. | c4-. <e g c'>-. g,8 a, b, g, |
        <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> g,8 a, b, g, | <c, c>4 <e g c'> <g,, g,> <e g c'> | <f,, f,>4 <f a c'> <c, c> <f a c'> |
        <d, d>4 <f a> <a,, a,> <f a> | <g,, g,>4 <e g c'> <g,, g,> <e g c'> | <f,, f,>4 <g,, g,> <f g b> <g,, g,> | <c, c>4 <g,, g,> <c, c> <g,, g,> |
        <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> <g,, g,> <e g c'> | <c, c>4 <e g c'> <c, c>2 |
        <c, g, c>1 | <g,, g,>4-> r4 <c,, c,>2\fermata"""),
  },
)
