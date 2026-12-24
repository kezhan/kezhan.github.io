# Le bon roi Dagobert
# L'air est une fanfare de chasse (« La fanfare du cerf »), en 6/8, avec une levée d'une croche.

# Chaque couplet : « Le bon roi Dagobert » + B, « Le grand saint Éloi lui dit : Ô mon roi ! » + D + E, « C'est vrai, lui dit le roi, » + G.
# La chanson a plus de vingt couplets ; voici les six que l'on chante le plus aux enfants.
A = dict(
  fr="Le bon roi Da- go- bert", en="Good old King Da- go- bert", it="Re Da- go- ber- to~un dì",
  lb="De Kin- nek Da- go- bert", de="Der Kö- nig Da- go- bert", zh="达 戈 贝 尔 国 王")
C = dict(
  fr="le grand saint É- loi lui dit~: Ô mon roi~!", en="Then great Saint É- loi cried out: O my king!",
  it="Sant' E- li- gio~al- lor dis- se: Mio si- gnor,", lb="Sankt E- li- gi- us sot: O Kin- nek mäin!",
  de="Sankt E- li- gi- us sprach: O Kö- nig mein!", zh="圣 人 埃 卢 瓦 说： 我 的 国 王！")
D = dict(
  fr="vo- tre Ma- jes- té", en="Look, Your Maj- es- ty,", it="Vo- stra Ma- e- stà",
  lb="Ei- er Ma- jes- téit", de="Eu- re Ma- jes- tät", zh="尊 贵 的 陛 下，")
F = dict(
  fr="C'est vrai, lui dit le roi,", en="Quite right, the king re- plied,", it="È ver, ri- spo- se~il re,",
  lb="Jo jo, de Kin- nek sot,", de="Ganz recht, der Kö- nig sprach,", zh="国 王 说： 没 有 错，")
# (B, D ou None, E, F ou None, G)
VERS = [
  dict(  # 1. la culotte à l'envers
    fr=("a mis sa cu- lotte à l'en- vers~;", None, "est mal cu- lot- tée.", None, "je vais la re- mettre à l'en- droit."),
    en=("wore trou- sers the wrong way a- bout.", None, "they are back to front!", None, "I'll turn them the right way a- round."),
    it=("le bra- che~a ro- ve- scio~in- fi- lò.", None, "mal ve- sti- ta sta.", None, "or to- sto le ri- gi- re- rò."),
    lb=("huet d'Bo- xen ver- kéi- ert haut un.", None, "huet se falsch- rëm un.", None, "ech dréi- ne se rich- teg e- rëm."),
    de=("zog falsch- rum die Ho- se sich an.", None, "trägt die Hos ver- kehrt.", None, "ich dreh sie gleich rich- tig her- um."),
    zh=("把 裤 子 前 后 穿 反 了，", None, "裤 子 穿 反 啦！", None, "我 这 就 把 它 穿 回 来。")),
  dict(  # 2. les vers de travers
    fr=("fai- sait des vers tout de tra- vers~;", "Lais- sez aux oi- sons", "fai- re des chan- sons.", "Eh bien, lui dit le roi,", "c'est toi qui les fe- ras pour moi."),
    en=("wrote vers- es all crook- ed and lame.", "Let the gos- lings sing,", "leave the rhymes to them!", "Well then, the king re- plied,", "you'll write all my vers- es for me."),
    it=("scri- ve- va dei ver- si, ma mal.", "Far can- zo- ni,~o re,", "è da pa- pe- rin.", "Eb- ben, ri- spo- se~il re,", "tu fal- le da og- gi per me."),
    lb=("schreift Ver- sen, déi kromm sinn a schif.", "Loosst de Gän- sen dat,", "Lid- der maa- chen, Här!", "Ma gutt, de Kin- nek sot,", "da schreifs du meng Ver- se fir mech."),
    de=("schrieb Ver- se ganz krumm und ganz schief.", "Lasst die Gän- se nur", "Lie- der dich- ten, Herr!", "Nun gut, der Kö- nig sprach,", "dann schreibst du die Ver- se für mich."),
    zh=("写 的 诗 句 歪 歪 扭 扭，", "作 诗 这 种 事，", "留 给 小 鹅 吧！", "国 王 说： 那 好 吧，", "以 后 你 来 替 我 写 诗。")),
  dict(  # 3. la chasse
    fr=("chas- sait dans la plai- ne d'An- vers~;", None, "est bien es- souf- flée.", None, "un la- pin cou- rait a- près moi."),
    en=("went hunt- ing all day on the plain.", None, "you are out of breath!", None, "a rab- bit was right af- ter me!"),
    it=("cac- cia- va nel pia- no lag- giù.", None, "non ha fia- to più.", None, "la le- pre cor- rea die- tro~a me."),
    lb=("geet jo- en am Feld an am Bësch.", None, "huet keen O- tem méi.", None, "en Hues ass mer no- ge- laf, jo!"),
    de=("ging ja- gen im Feld und im Wald.", None, "schnauft und keucht so sehr.", None, "ein Ha- se lief hin- ter mir her."),
    zh=("在 原 野 上 奔 跑 打 猎，", None, "您 喘 不 过 气！", None, "有 只 兔 子 在 追 我 呢。")),
  dict(  # 4. le sabre
    fr=("a- vait un grand sa- bre de fer~;", None, "pour- rait se bles- ser.", None, "qu'on me donne un sa- bre de bois."),
    en=("had got him a great i- ron sword.", None, "you might hurt your- self!", None, "then bring me a sword made of wood."),
    it=("a- ve- va~u- na spa- da d'ac- ciar.", None, "si fa- rà del mal.", None, "di le- gno la spa- da vor- rò."),
    lb=("huet ëm- mer e Sä- bel aus Stol.", None, "deet sech da- mat wéi.", None, "da gitt mer e Sä- bel aus Holz."),
    de=("trug im- mer ein ei- ser- nes Schwert.", None, "tut sich da- mit weh.", None, "so gebt mir ein Schwert nur aus Holz."),
    zh=("有 一 把 大 大 的 铁 剑，", None, "小 心 伤 自 己！", None, "那 就 给 我 一 把 木 剑。")),
  dict(  # 5. la mer
    fr=("vou- lait s'em- bar- quer sur la mer~;", None, "se fe- ra no- yer.", None, "on pour- ra cri- er~: Le roi boit~!"),
    en=("would sail far a- way on the sea.", None, "you will sure- ly drown!", None, "they'll cry: See the king have a drink!"),
    it=("vo- le- va par- ti- re per mar.", None, "cer- to~an- ne- ghe- rà.", None, "si gri- de- rà~al- lor: Be- ve~il re!"),
    lb=("wëll fue- re wäit iw- wer dat Mier.", None, "wäert er- drén- ken do.", None, "da rifft een: De Kin- nek, deen drénkt!"),
    de=("wollt fah- ren weit ü- ber das Meer.", None, "wird er- trin- ken dort.", None, "dann ruft man: Der Kö- nig, er trinkt!"),
    zh=("想 要 坐 船 出 海 远 航，", None, "您 会 淹 死 的！", None, "人 们 会 喊： 国 王 喝 水！")),
  dict(  # 6. le dessert
    fr=("man- geait en glou- ton du des- sert~;", "Vous ê- tes gour- mand,", "ne man- gez pas tant.", "Bah, bah, lui dit le roi,", "je ne le suis pas tant que toi."),
    en=("ate pud- ding as fast as he could.", "You're a greed- y king,", "do not eat so much!", "Bah, bah, the king re- plied,", "I'm not half so greed- y as you."),
    it=("man- gia- va da ghiot- to~il des- sert.", "Trop- po ghiot- to sei,", "non man- giar co- sì!", "Bah, bah, ri- spo- se~il re,", "lo so- no~as- sai me- no di te."),
    lb=("ësst gi- reg den Des- sert e- leng.", "Här, Dir iesst ze vill,", "halt e bës- sen op!", "Bä, bä, de Kin- nek sot,", "ech sinn et vill man- ner wéi du."),
    de=("aß gie- rig den Nach- tisch al- lein.", "Herr, Ihr esst zu viel,", "seid ein Nim- mer- satt!", "Bah, bah, der Kö- nig sprach,", "ich bin's lang nicht so sehr wie du."),
    zh=("吃 甜 点 时 狼 吞 虎 咽，", "您 可 真 贪 吃，", "别 吃 那 么 多！", "国 王 说： 哼， 才 不，", "我 可 没 有 你 那 么 馋。")),
]
STROPHES = [{l: ' | '.join([A[l], b, C[l], d or D[l], e, f or F[l], g]) for l, (b, d, e, f, g) in x.items()} for x in VERS]

# le chant : mi mi ré ré do | do, ré | mi fa mi ré do ré | do
THEME = "e''4 d''8 d''4 c''8 | c''4. d''4. | e''8 f'' e'' d'' c'' d'' |"

CHANSON = dict(
  titre='Le bon roi Dagobert',
  dessin='👑',
  origine='fr',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=90,  # noires par minute
  debut=14,  # niveau 1 : « Le bon roi Dagobert a mis sa culotte à l'envers »
  melodie="""
    e'8 | e'4 d'8 d'4 c'8 | c'4. d'4. | e'8 f'8 e'8 d'8 c'8 d'8 |
    c'4. r8 c'8 d'8 | e'4 e'8 e'8 f'8 g'8 | d'4 d'8 d'8 c'8 d'8 | e'4 e'8 e'8 f'8 g'8 |
    d'4 d'8 d'4 e'8 | e'4 d'8 d'4 c'8 | c'4. d'4. | e'8 f'8 e'8 d'8 c'8 d'8 |
    c'4. r4.""",
  doigts="3 3 2 2 1 1 2 3 4 3 2 1 2 1 1 2 3 3 3 4 5 2 2 2 1 2 3 3 3 4 5 2 2 2 3 3 2 2 1 1 2 3 4 3 2 1 2 1",
  cinq_doigts="""
    e'8 | e'4 d'8 d'4 c'8 | c'4. d'4. | e'8 f'8 e'8 d'8 c'8 d'8 |
    c'4. r8 c'8 d'8 | e'4 e'8 e'8 f'8 g'8 | d'4 d'8 d'8 c'8 d'8 | e'4 e'8 e'8 f'8 g'8 |
    d'4 d'8 d'4 e'8 | e'4 d'8 d'4 c'8 | c'4. d'4. | e'8 f'8 e'8 d'8 c'8 d'8 |
    c'4. r4.""",
  doigts_cinq="3 3 2 2 1 1 2 3 4 3 2 1 2 1 1 2 3 3 3 4 5 2 2 2 1 2 3 3 3 4 5 2 2 2 3 3 2 2 1 1 2 3 4 3 2 1 2 1",
  accords="""
    N*0.5 | C*1.5 G7*1.5 | C*1.5 G7*1.5 | C*1.5 G7*1.5 | C*3 | C*3 | G7*3 | C*3 |
    G7*3 | C*1.5 G7*1.5 | C*1.5 G7*1.5 | C*1.5 G7*1.5 | C*3""",
  paroles=STROPHES[0],
  couplets=STROPHES[1:],
  niveaux={
    # le chant une octave plus haut, la main gauche roule
    8: dict(pedale=True,
      md=r"""
        e''8\mf | """ + THEME + r"""
        c''4. r8 c''8 d'' | e''4\p e''8 e'' f'' g'' | d''4 d''8 d'' c'' d'' | e''4 e''8 e'' f'' g'' |
        d''4 d''8 d''4 e''8\mf | """ + THEME + r"""
        c''4. r4 r8""",
      mg=r"""
        r8 | c8 e g b, f g | c8 e g b, f g | c8 e g b, f g |
        c8 e g c e g | c8 e g c e g | b,8 f g b, f g | c8 e g c e g |
        b,8 f g b, f g | c8 e g b, f g | c8 e g b, f g | c8 e g b, f g |
        c8 e g <c e g>4 r8"""),
    # tierces à droite, grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        <c'' e''>8\mf | <c'' e''>4 <b' d''>8 <b' d''>4 c''8 | <e' g' c''>4. <f' b' d''>4. | <c'' e''>8 <d'' f''> <c'' e''> <b' d''> c'' <b' d''> |
        <e' g' c''>4. r8 c''8 d'' | <c'' e''>4 <c'' e''>8 <c'' e''> <d'' f''> <e'' g''> | <b' d''>4 <b' d''>8 <b' d''> c'' <b' d''> | <c'' e''>4 <c'' e''>8 <c'' e''> <d'' f''> <e'' g''> |
        <b' d''>4 <b' d''>8 <f' b' d''>4 <c'' e''>8\f | <c'' e''>4 <b' d''>8 <b' d''>4 c''8 | <e' g' c''>4. <f' b' d''>4. | <c'' e''>8 <d'' f''> <c'' e''> <b' d''> c'' <b' d''> |
        <e' g' c''>4. r4 r8""",
      mg=r"""
        r8 | c,8 g, e g,8 d f | c,8 g, e g,8 d f | c,8 g, e g,8 d f |
        c,8 g, e g e g, | c,8 g, e g e g, | g,8 d f b f d | c,8 g, e g e g, |
        g,8 d f b f d | c,8 g, e g,8 d f | c,8 g, e g,8 d f | c,8 g, e g,8 d f |
        c,8 g, e <c e g>4 r8"""),
    # Concert : une sonnerie de cors de chasse, le chant en octaves sur une basse qui saute,
    # saint Éloi tout doux et tout en haut sur des arpèges, la réponse du roi à pleins accords, puis les cors s'éloignent
    10: dict(intro=12, pedale=True,
      md=r"""
        g'8\f | <e' c''>4 <e' c''>8 <g' d''>4 <g' d''>8 | <c'' e''>4. <g' d''>4 <e' c''>8 | <c'' e''>8 <d'' f''> <c'' e''> <g' d''> <e' c''> <g' d''> |
        <e' c''>4. r4 <e' e''>8\mf | <e' g' e''>4 <d' d''>8 <d' f' d''>4 <c' c''>8 | <c' e' c''>4. <d' f' b' d''>4. | <e' e''>8 <f' f''> <e' e''> <d' d''> <c' c''> <d' d''> |
        <c' e' g' c''>4. r8 <c' c''>8 <d' d''> | <c'' e''>4\p <c'' e''>8-. <c'' e''>-. <d'' f''>-. <e'' g''>-. | <b' d''>4 <b' d''>8-. <b' d''>-. <a' c''>-. <b' d''>-. |
        <c''' e'''>4 <c''' e'''>8-. <c''' e'''>-. <d''' f'''>-. <e''' g'''>-. | <b'' d'''>4 <b'' d'''>8 <b'' d'''>4\< <e' e''>8\f |
        <e' g' c'' e''>4 <d' d''>8 <d' g' b' d''>4 <c' c''>8 | <c' e' g' c''>4. <d' f' b' d''>4. | <e' e''>8 <f' f''> <e' e''> <d' d''> <c' c''> <d' d''> |
        <c' e' g' c''>4. r4 r8 |
        <c'' e''>4.\p <g' d''>4 <e' c''>8 | c'16\< e' g' c'' e'' g'' c'''8\! r4 | <c'' e'' g'' c'''>4\ff r8 <b' d'' f'' g''>4 r8 | <c'' e'' g'' c'''>2.\fermata""",
      mg=r"""
        r8 | <c, c>4. <g,, g,>4. | <c, c>4. <g,, g,>4. | <c, c>4. <g,, g,>4. |
        <c, g, c>4. r4 r8 | <c, c>8 <e g c'> <e g c'> <g,, g,> <f g b> <f g b> | <c, c>8 <e g c'> <e g c'> <g,, g,> <d f b> <d f b> | <c, c>8 <e g c'> <e g c'> <g,, g,> <f g b> <f g b> |
        c,8 g, c e g e | c16 e g c' g e c e g c' g e | b,16 d g b g d b, d f b f d |
        c16 g c' e' c' g c g c' e' c' g | b,16 d g b g d <g,, g,>8 <a,, a,> <b,, b,> |
        <c, c>8 <e g c'> <e g c'> <g,, g,> <f g b> <f g b> | <c, c>8 <e g c'> <e g c'> <g,, g,> <d f b> <d f b> | <c, c>8 <e g c'> <e g c'> <g,, g,> <f g b> <f g b> |
        <c, c>8 g, c e g r8 |
        <c g>2. | <c, g,>4. r4. | <c, c>4 r8 <g,, g,>4 r8 | <c,, c,>2.\fermata"""),
  },
)
