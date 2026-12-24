# Alle Vögel sind schon da
DOIGTS = "1 2 3 5 3 5 3 2 4 5 3 1 2 1 5 5 4 4 3 5 3 2 5 5 4 4 3 5 3 2 1 2 3 5 3 5 3 2 4 5 3 1 2 1"
CHANSON = dict(
  titre='Alle Vögel sind schon da',
  dessin='🐤',
  origine='de',
  mesure='4/4',
  tempo=115,  # noires par minute
  debut=14,  # niveau 1 : la première phrase entière, qui finit sur le do
  melodie="""
    c'4. e'8 g'4 c''4 | a'4 c''8 a'8 g'2 | f'4. g'8 e'4 c'4 | d'2 c'4 r4 |
    g'4 g'4 f'4 f'4 | e'4 g'8 e'8 d'2 | g'4 g'4 f'4 f'4 | e'4 g'8 e'8 d'2 |
    c'4. e'8 g'4 c''4 | a'4 c''8 a'8 g'2 | f'4. g'8 e'4 c'4 | d'2 c'4 r4""",
  doigts=DOIGTS,
  # sous cinq doigts : le do aigu et le la sont repliés
  cinq_doigts="""
    c'4. e'8 g'4 g'4 | f'4 g'8 f'8 e'2 | f'4. g'8 e'4 c'4 | d'2 c'4 r4 |
    g'4 g'4 f'4 f'4 | e'4 g'8 e'8 d'2 | g'4 g'4 f'4 f'4 | e'4 g'8 e'8 d'2 |
    c'4. e'8 g'4 g'4 | f'4 g'8 f'8 e'2 | f'4. g'8 e'4 c'4 | d'2 c'4 r4""",
  accords="""
    C*4 | F*2 C*2 | G7*2 C*2 | G7*2 C*2 | C*2 G7*2 | C*2 G7*2 | C*2 G7*2 | C*2 G7*2 |
    C*4 | F*2 C*2 | G7*2 C*2 | G7*2 C*2""",
  paroles=dict(
    fr="""
        Tous les oi- seaux | sont re- ve- nus, | ils sont tous là, | en- semble~!
        Quel con- cert et | quel- le _ joie~: | chants, sif- flets et | mil- le _ voix~!
        Le prin- temps re- | vient, tu _ vois, | le chan- tent tous | en- semble.""",
    en="""
        All the birds are | back a- _ gain, | all the birds to- | ge- ther!
        What a sing- ing | all a- _ round, | pip- ing, chirp- ing, | mer- ry _ sound!
        Spring comes march- ing | o'er the _ ground, | songs and sun- ny | wea- ther.""",
    it="""
        Tut- ti~gli~uc- cel- li | son già _ qua, | tut- ti, tut- ti | quan- ti~!
        Che con- cer- to | qui si _ fa~: | fi- schi, tril- li | qua e _ là~!
        Pri- ma- ve- ra | tor- na _ già | con fe- sto- si | can- ti.""",
    lb="""
        All déi Vul- le | sinn e- rëm do, | all déi Vul- le | sinn do~!
        Wéi dat päift a | wéi dat _ séngt, | wéi dat zwit- schert, | wéi dat _ kléngt~!
        D'Fréi- joer kënnt, a | mat sech _ bréngt | et vill lësch- teg | Lid- der.""",
    de="""
        Al- le Vö- gel | sind schon _ da, | al- le Vö- gel, | al- le~!
        Welch ein Sin- gen, | Mu- si- _ ziern, | Pfei- fen, Zwit- schern, | Ti- ri- _ liern~!
        Früh- ling will nun | ein- mar- _ schiern, | kommt mit Sang und | Schal- le.""",
    zh="""
        鸟 儿 全 都 | 飞 回 _ 来， | 所 有 鸟 儿 | 都 在！
        唱 歌 奏 乐 | 多 欢 _ 快， | 叽 叽 喳 喳 | 真 可 _ 爱！
        春 天 就 要 | 走 进 _ 来， | 歌 声 阵 阵 | 传 来。""",
  ),
  # les couplets 2 et 3 de Hoffmann von Fallersleben (1835)
  couplets=[
    dict(
      fr="""
        Comme ils sont tous | gais et joy- eux, | vifs, pleins d'al- lé- | gres- se~!
        Mer- le, gri- ve | et pin- _ son, | tous les oi- seaux | à l'u- nis- son
        te sou- hai- tent | bon- ne sai- son, | bon- heur et ten- | dres- se.""",
      en="""
        See how mer- ry | they all _ are, | quick and glad, un- | rest- ing!
        Black- bird, star- ling, | thrush are _ here, | all the birds from | far and _ near
        wish you all a | hap- py _ year, | health and ev- ery | bless- ing.""",
      it="""
        Guar- da co- me | lie- ti _ son, | vi- spi e con- | ten- ti~!
        Mer- lo, tor- do, | stor- no~e frin- guel, | tut- to~il co- ro | d'o- gni~au- _ gel
        t'au- gu- ra- no | un an- no bel, | gio- ia~e buo- ni~e- | ven- ti.""",
      lb="""
        Wéi si all sou | lësch- teg _ sinn, | flénk a frou si | sprang- en~!
        Mä- rel, Dros- sel, | Fank a _ Spréif | an déi an- er | Vul- len _ all
        wën- schen dir e | glé- cklecht _ Joer, | nëm- me Gléck a | Se- gen.""",
      de="""
        Wie sie al- le | lus- tig _ sind, | flink und froh sich | re- gen~!
        Am- sel, Dros- sel, | Fink und _ Star | und die gan- ze | Vo- gel- _ schar
        wün- schen dir ein | fro- hes _ Jahr, | lau- ter Heil und | Se- gen.""",
      zh="""
        它 们 多 么 | 快 乐 _ 啊， | 活 泼 欢 喜 | 跳 跃！
        乌 鸫 画 眉 | 和 椋 _ 鸟， | 所 有 鸟 儿 | 齐 来 _ 到，
        祝 你 一 年 | 样 样 _ 好， | 平 安 又 有 | 福 气。"""),
    dict(
      fr="""
        Ce qu'ils an- non- | cent au- jour- d'hui, | il faut nous le | di- re~:
        Nous aus- si, so- | yons joy- _ eux, | gais com- me les | oi- seaux des cieux,
        par les champs et | en tous _ lieux, | chan- ter, sau- ter | et rire.""",
      en="""
        What they tell us | with their _ song | we will tru- ly | trea- sure:
        We will al- so | mer- ry _ be, | mer- ry as the | birds, and _ free,
        here and there, by | field and _ tree, | sing and dance for | plea- sure.""",
      it="""
        Ciò che~an- nun- cia- | no per _ noi | lo te- nia- mo~in | cuo- re~:
        An- che noi sa- | rem co- _ sì, | lie- ti co- me | lo- ro _ qui,
        per i cam- pi | tut- to~il _ dì, | can- ti~e buo- nu- | mo- re.""",
      lb="""
        Wat si eis ze | so- en _ hunn, | hue- le mir zu | Häer- zen~:
        Mir och wël- le | lësch- teg _ sinn, | lësch- teg wéi déi | Vul- len _ all,
        hei an do, duerch | Feld a _ Bësch, | san- gen, spran- gen, | laa- chen.""",
      de="""
        Was sie uns ver- | kün- den _ nun, | neh- men wir zu | Her- zen~:
        Wir auch wol- len | lus- tig _ sein, | lus- tig wie die | Vö- ge- _ lein,
        hier und dort, feld- | aus, feld- _ ein, | sin- gen, sprin- gen, | scher- zen.""",
      zh="""
        它 们 带 来 | 的 消 _ 息， | 我 们 记 在 | 心 里：
        我 们 也 要 | 多 欢 _ 喜， | 像 那 鸟 儿 | 多 神 _ 气，
        田 野 内 外 | 到 处 _ 去， | 唱 歌 跳 舞 | 游 戏。"""),
  ],
  niveaux={
    # la basse d'Alberti, avec des renversements qui s'enchaînent sans sauter
    8: dict(pedale=True, doigts=DOIGTS,
      md=r"""
        c'4.\mf( e'8 g'4 c''4 | a'4 c''8 a'8 g'2) | f'4.( g'8 e'4 c'4 | d'2 c'4) r4 |
        g'4\p g'4 f'4 f'4 | e'4( g'8 e'8 d'2) | g'4\< g'4 f'4 f'4 | e'4( g'8 e'8 d'2)\! |
        c'4.\f( e'8 g'4 c''4 | a'4 c''8 a'8 g'2) | f'4.( g'8 e'4 c'4 | d'2 c'4) r4""",
      mg=r"""
        c8 g e g c g e g | c8 a f a c g e g | b,8 g f g c g e g | b,8 g f g c g e4 |
        c8 g e g b, g f g | c8 g e g b, g d g | e8 c' g c' d b g b | c8 g e g g, d b, d |
        c8 g e g c g e g | c8 a f a c g e g | b,8 g f g c g e g | b,8 g f g c g, c,4"""),
    # grands arpèges à gauche, le chant une octave plus haut avec ses tierces et ses sixtes
    9: dict(pedale=True,
      md=r"""
        <e' c''>4.\mf e''8 <c'' g''>4 <e'' c'''>4 | <c'' a''>4 c'''8 a''8 <e'' g''>2 | <b' f''>4. g''8 <c'' e''>4 <e' c''>4 | <f' d''>2 <e' c''>4 r4 |
        <e'' g''>4\p <e'' g''>4 <d'' f''>4 <d'' f''>4 | <c'' e''>4 g''8 e''8 <b' d''>2 | <e'' g''>4\< <e'' g''>4 <d'' f''>4 <d'' f''>4 | <c'' e''>4 g''8 e''8 <g' b' d''>2\! |
        <e' c''>4.\f e''8 <c'' g''>4 <e'' c'''>4 | <c'' a''>4 c'''8 a''8 <e'' g''>2 | <b' f''>4. g''8 <c'' e''>4 <e' c''>4 | <f' b' d''>2 <e' g' c''>4 r4""",
      mg=r"""
        c,8 g, c e g e c g, | f,8 c f a c, g, e g | g,8 d f b c, g, e g | g,8 d f b c,8 g, c4 |
        c,8 g, e g b,,8 g, d f | c,8 g, e g g,,8 d, g, b, | e,8 c g c' d,8 b, f g | c,8 g, e g g,,8 d, g, b, |
        c,8 g, c e g e c g, | f,8 c f a c, g, e g | g,8 d f b c, g, e g | g,8 d f b c,8 g, <c e g>4"""),
    # Concert : des appels d'oiseaux, le thème en accords, un milieu léger où les oiseaux gazouillent
    # (puis le chant passe à la main gauche), la reprise à pleines mains et une fin qui s'envole
    10: dict(tempo=108, intro=8, pedale=True,
      md=r"""
        r8 e'''16\p g''' e'''8-. r8 r8 c'''16 e''' c'''8-. r8 | g'''16\< f''' d''' b'' g'' f'' d'' b' g'4\! r4 |
        <e' g' c''>4.\mf e''8 <c'' e'' g''>4 <e'' g'' c'''>4 | <c'' f'' a''>4 c'''8 a''8 <c'' e'' g''>2 |
        <g' b' f''>4. g''8 <g' c'' e''>4 <e' g' c''>4 | <f' b' d''>2 <e' g' c''>4 g'16\p c'' e'' g'' |
        g''16 c''' e''' c''' g''16 c''' e''' c''' f''16 b'' d''' b'' f''16 b'' d''' b'' | e''16 g'' c''' g'' g''8 e''8 d''16 g'' b'' d''' g'''4-. |
        r8 g''16 c''' e'''8-. r8 r8 g''16 b'' d'''8-. r8 | r8 g''16 c''' e'''8-. r8 d'16 g' b' d'' g'' b'' d''' g''' |
        <c' e' g' c''>4.\ff <e' e''>8 <g' c'' e'' g''>4 <c'' e'' g'' c'''>4 | <a' c'' f'' a''>4 <c'' c'''>8 <a' a''>8 <g' c'' e'' g''>2 |
        <f' b' d'' f''>4. <g' g''>8 <e' g' c'' e''>4 <c' e' g' c''>4 | <d' f' b' d''>2 <c' e' g' c''>4 r4 |
        c''4.\p e''8 g''4 c'''4 | r8 d'''16 g''' d'''8-. r8 r8 b''16 d''' b''8-. r8 |
        c'16\f\< e' g' c'' e'' g'' c''' e'''\! <c'' e'' g'' c'''>4-> r4""",
      mg=r"""
        <c g>1 | <g, d f>2 <g,, g,>2 |
        c,8 g, e g c' g e g, | f,8 c a c' c,8 g, e g |
        g,,8 g, d f c,8 g, e g | g,,8 g, d f <c, c>4 r4 |
        c4-. <e g>4-. b,4-. <f g>4-. | c4-. <e g>4-. g,4-. <b, d g>4-. |
        <e g>4\mf <e g>4 <d f>4 <d f>4 | <c e>4 g8 e8 <b, d>2 |
        c,16 g, c e g e c g, c,16 g, c e g e c g, | f,16 c f a c' a f c c,16 g, c e g e c g, |
        g,,16 d, g, b, d b, g, d, c,16 g, c e g e c g, | g,,16 d, g, b, d f g b c,16 g, c e g c' e' g' |
        c8 g e' g c8 g e' g | <g, d f>1 |
        <c, c>4 r4 <c,, c,>4 r4"""),
  },
)
