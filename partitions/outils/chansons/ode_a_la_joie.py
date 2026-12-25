# Ode à la joie
CHANSON = dict(
  titre='Ode à la joie',
  dessin='😊',
  origine='de',
  mesure='4/4',
  tempo=100,  # noires par minute
  debut=15,  # niveau 1 : la première phrase (quatre mesures)
  melodie="""
    e'4 e'4 f'4 g'4 | g'4 f'4 e'4 d'4 | c'4 c'4 d'4 e'4 | e'4. d'8 d'2 |
    e'4 e'4 f'4 g'4 | g'4 f'4 e'4 d'4 | c'4 c'4 d'4 e'4 | d'4. c'8 c'2 |
    d'4 d'4 e'4 c'4 | d'4 e'8 f'8 e'4 c'4 | d'4 e'8 f'8 e'4 d'4 | c'4 d'4 g2 |
    e'4 e'4 f'4 g'4 | g'4 f'4 e'4 d'4 | c'4 c'4 d'4 e'4 | d'4. c'8 c'2""",
  doigts="3 3 4 5 5 4 3 2 1 1 2 3 3 2 2 3 3 4 5 5 4 3 2 1 1 2 3 2 1 1 2 2 3 1 2 3 4 3 1 2 3 4 3 2 1 2 1 3 3 4 5 5 4 3 2 1 1 2 3 2 1 1",
  cinq_doigts="""
    e'4 e'4 f'4 g'4 | g'4 f'4 e'4 d'4 | c'4 c'4 d'4 e'4 | e'4. d'8 d'2 |
    e'4 e'4 f'4 g'4 | g'4 f'4 e'4 d'4 | c'4 c'4 d'4 e'4 | d'4. c'8 c'2 |
    d'4 d'4 e'4 c'4 | d'4 e'8 f'8 e'4 c'4 | d'4 e'8 f'8 e'4 d'4 | c'4 d'4 g'2 |
    e'4 e'4 f'4 g'4 | g'4 f'4 e'4 d'4 | c'4 c'4 d'4 e'4 | d'4. c'8 c'2""",
  accords="""
    C*4 | G7*4 | C*4 | C*2 G*2 | C*4 | G7*4 | C*4 | G7*2 C*2 |
    G*2 C*2 | G7*2 C*2 | G*2 E7*2 | Am*1 D7*1 G*2 | C*4 | G7*4 | C*4 | G7*2 C*2""",
  paroles=dict(
    # traduction chantable du poème de Schiller
    fr="""
        Joie, é- tin- cel- le di- vi- ne, | fil- le de l'É- ly- si- um,
        nous en- trons, l'â- me ra- vi- e, | au cé- les- te sanc- tu- aire.
        Tes doux char- mes nous ras- _ sem- blent | quand le _ mon- de nous sé- pare~;
        tous les hom- mes se- ront frè- res | sous ton ai- le, dou- ce- ment.""",
    en="""
        Joy, bright spark of heav- en's glo- ry, | daugh- ter of E- ly- si- um,
        hearts a- flame, we come re- joic- ing | to your bright and ho- ly home.
        Your sweet ma- gic binds to- _ geth- er | what the _ world has torn a- part;
        all the peo- ple shall be broth- ers | where your gen- tle wings are spread.""",
    it="""
        Gio- ia, fiam- ma de- gli dè- i, | dal- l'E- li- sio vie- ni~a noi;
        con il cuo- re tut- to~in fiam- me | noi en- tria- mo nel tuo ciel.
        Il tuo~in- can- to ri- con- _ giun- ge | ciò che~il _ mon- do se- pa- rò;
        tut- ti gli~uo- mi- ni fra- tel- li | do- ve l'a- la tua po- sò.""",
    lb="""
        Freed, du schéi- ne Gët- ter- fon- ken, | Duech- ter aus E- ly- si- um,
        mir be- trie- de vol- ler Fei- er, | himm- lesch Freed, däin Hel- leg- tum.
        Du ver- bënns mat däi- nem _ Zau- ber, | wat de _ Brauch sou streng ge- deelt;
        al- le- guer- te gi mir Bridd- er, | wou däi mël- le Flil- lek rout.""",
    de="""
        Freu- de, schö- ner Göt- ter- fun- ken, | Toch- ter aus E- ly- si- um,
        wir be- tre- ten feu- er- trun- ken, | Himm- li- sche, dein Hei- lig- tum!
        Dei- ne Zau- ber bin- den _ wie- der, | was die _ Mo- de streng ge- teilt;
        al- le Men- schen wer- den Brü- der, | wo dein sanf- ter Flü- gel weilt.""",
    zh="""
        欢 乐 啊， 美 丽 的 火 花， | 来 自 天 上 的 乐 园。
        我 们 心 中 燃 着 火 焰， | 走 进 你 的 圣 殿 来。
        你 的 魔 力 让 分 开 的 人， | 又 重 新 走 到 一 起 来。
        所 有 人 们 成 为 兄 弟， | 在 你 温 柔 翅 膀 下。""",
  ),
  # les deux autres strophes que Beethoven met en musique ; de = Schiller, les autres langues = traductions chantables
  couplets=[
    dict(
      fr="""
        Qui re- çut la gran- de chan- ce | d'ê- tre l'a- mi d'un a- mi,
        qui trou- va dou- ce com- pa- gne, | mê- le sa joie à nos cris~!
        Oui, qui n'a sur cet- te _ ter- re | qu'un seul _ cœur qui soit le sien~!
        Qui n'a ja- mais su, qu'il par- te | en pleu- rant, loin de nos liens.""",
      en="""
        He whose luck has been so gold- en, | friend to have and friend to be,
        he who won a lov- ing part- ner, | let him join our ju- bi- lee!
        Yes, if e- ven one soul _ loves him | an- y- _ where on earth's wide round!
        But who nev- er could, in weep- ing | let him steal from this glad ground.""",
      it="""
        Chi~ha a- vu- to la for- tu- na | d'a- ver un a- mi- co ver,
        chi~u- na dol- ce spo- sa tro- va, | can- ti con noi di pia- cer!
        An- che chi~ha un cuo- re _ so- lo | che gli _ sia fe- del quag- giù!
        Chi non può, pian- gen- do la- sci | que- sto cer- chio~e non stia più.""",
      lb="""
        Wien e Frënd fir d'Lie- we fonnt huet, | wien och sel- wer ee Frënd ass,
        wien eng léif Fra huet ge- won- nen, | sang a ju- bel mat eis mat!
        Jo, wien nëm- men eng eenz- _ eg Séil | op der _ Welt säin ee- gen nennt!
        Wien dat ni konnt, soll sech schlei- chen | kräi- schend aus dem Krees e- raus.""",
      de="""
        Wem der gro- ße Wurf ge- lun- gen, | ei- nes Freun- des Freund zu sein,
        wer ein hol- des Weib er- run- gen, | mi- sche sei- nen Ju- bel ein!
        Ja, wer auch nur ei- ne _ See- le | sein nennt _ auf dem Er- den- rund!
        Und wer's nie ge- konnt, der steh- le | wei- nend sich aus die- sem Bund.""",
      zh="""
        谁 有 一 位 真 心 朋 友， | 自 己 也 是 好 朋 友，
        谁 有 一 位 温 柔 伴 侣， | 快 来 一 同 欢 呼 吧！
        是 的， 只 要 世 上 有 一 颗 | 心 和 他 相 亲， 也 请 来！
        谁 若 从 来 没 有 做 到， | 只 好 流 泪 离 开 去。""",
    ),
    dict(
      fr="""
        Tous les ê- tres boi- vent la joie | au doux sein de la na- ture~;
        les gen- tils com- me les mé- chants | sui- vent ses ro- ses en fleur.
        El- le nous don- ne des _ bai- sers, | du rai- _ sin, l'a- mi fi- dèle~;
        le ver mê- me re- çoit la joie, | le ché- ru- bin voit son Dieu.""",
      en="""
        Joy is drunk by ev- ery crea- ture | at kind Na- ture's lov- ing breast;
        all the good and all the wick- ed | fol- low where her ros- es rest.
        Kiss- es gave she, vines for _ glad- ness, | one true _ friend till death is nigh;
        e- ven worms were giv- en plea- sure, | and the an- gel stands on high.""",
      it="""
        Gio- ia be- ve~o- gni crea- tu- ra | dal- la ter- ra, con a- mor;
        tut- ti~i buo- ni, tut- ti~i tri- sti | se- guon le sue ro- se~in fior.
        Ba- ci~e vi- ti ci~ha do- _ na- to, | un a- _ mi- co fi- do~o- gnor;
        an- che~il ver- me~ha la sua gio- ia, | e~il che- ru- bi- no~è con Dio.""",
      lb="""
        Al- les, wat lieft, drénkt vun der Freed | un der Broscht vun der Na- tur;
        Gutt a Béis, si al- le- guer- te | fol- gen hi- rer Rou- se- spuer.
        Si gëtt eis de Kuss an _ d'Rie- wen | an e _ Frënd bis an den Doud;
        och de Wuerm krut Freed um Lie- wen, | an den En- gel steet bei Gott.""",
      de="""
        Freu- de trin- ken al- le We- sen | an den Brüs- ten der Na- tur;
        al- le Gu- ten, al- le Bö- sen | fol- gen ih- rer Ro- sen- spur.
        Küs- se gab sie uns und _ Re- ben, | ei- nen _ Freund, ge- prüft im Tod;
        Wol- lust ward dem Wurm ge- ge- ben, | und der Che- rub steht vor Gott.""",
      zh="""
        万 物 都 在 畅 饮 欢 乐， | 在 大 自 然 的 怀 中；
        所 有 好 人 所 有 坏 人， | 都 走 她 的 玫 瑰 路。
        她 给 我 们 亲 吻 和 葡 萄， | 还 有 一 位 生 死 之 交；
        小 虫 也 能 得 到 快 乐， | 天 使 站 在 上 帝 前。""",
    ),
  ],
  niveaux={
    # la main gauche roule sous le chant, avec les couleurs de Beethoven (mi majeur, ré majeur) à la troisième phrase
    8: dict(pedale=True,
      md=r"""
        e'4\mf e' f' g' | g'4 f' e' d' | c'4 c' d' e' | e'4. d'8 d'2 |
        e'4 e' f' g' | g'4 f' e' d' | c'4 c' d' e' | d'4. c'8 c'2 |
        d'4\p d' e' c' | d'4 e'8( f') e'4 c' | d'4\< e'8( f') e'4 d' | c'4 d' g2\! |
        e'4\f e' f' g' | g'4 f' e' d' | c'4 c' d' e' | d'4. c'8 c'2""",
      mg=r"""
        c8 g e g c g e g | b,8 g d g b, g f g | c8 g e g c g e g | c8 g e g b, g d g |
        c8 g e g c g e g | b,8 g d g b, g f g | c8 g e g c g e g | b,8 g f g c g e g |
        b,8 g d g c g e g | b,8 g f g c g e g | b,8 g d g b, e gis e | a,8 e fis, d g, d b, d |
        c8 g e g c g e g | b,8 g d g b, g f g | c8 g e g c g e g | b,8 g f g <c e g>2"""),
    # le chant une octave plus haut, doublé à la tierce ou à la sixte, sur de grands arpèges
    9: dict(pedale=True,
      md=r"""
        <c'' e''>4\mf <c'' e''> <d'' f''> <e'' g''> | <b' g''>4 <d'' f''> <c'' e''> <b' d''> | <e' c''>4 <e' c''> <f' d''> <g' e''> | <g' e''>4. d''8 <b' d''>2 |
        <c'' e''>4 <c'' e''> <d'' f''> <e'' g''> | <b' g''>4 <d'' f''> <c'' e''> <b' d''> | <e' c''>4 <e' c''> <f' d''> <g' e''> | <f' d''>4. c''8 <e' c''>2 |
        <b' d''>4\p <b' d''> <c'' e''> <g' c''> | <b' d''>4 e''8( f'') <c'' e''>4 <g' c''> | <b' d''>4\< e''8( f'') <gis' e''>4 <gis' d''> | <a' c''>4 <fis' d''> <d' g'>2\! |
        <c'' e''>4\f <c'' e''> <d'' f''> <e'' g''> | <b' g''>4 <d'' f''> <c'' e''> <b' d''> | <e' c''>4 <e' c''> <f' d''> <g' e''> | <f' d''>4. c''8 <e' g' c''>2""",
      mg=r"""
        c,8 g, c e g e c g, | g,,8 d, g, b, f b, g, d, | c,8 g, c e g e c g, | c,8 g, c e g,,8 d, g, b, |
        c,8 g, c e g e c g, | g,,8 d, g, b, f b, g, d, | c,8 g, c e g e c g, | g,,8 d, g, f c,8 g, c e |
        g,,8 d, g, b, c,8 g, c e | g,,8 d, g, f c,8 g, c e | g,,8 d, g, b, e,8 b, e gis | a,,8 e, d, a, g,,8 d, g,4 |
        c,8 g, c e g e c g, | g,,8 d, g, b, f b, g, d, | c,8 g, c e g e c g, | g,,8 d, g, f <c, g, c>2"""),
    # Concert : les basses murmurent le thème, puis un choral doux, le chant qui monte, un jeu léger, le grand tutti et la course finale
    10: dict(tempo=100, intro=16, pedale=True,
      md=r"""
        r1 | r1 | r4 <b d' g'>4\mf\< <d' g' b'>4 <g' b' d''>4 | <b' d'' g''>2\f g''8\> f'' d'' b'\! |
        <g c' e'>4\p <g c' e'> <a c' f'> <c' e' g'> | <b d' g'>4 <b d' f'> <g c' e'> <g b d'> | <e a c'>4 <e g c'> <f a d'> <g c' e'> | <g c' e'>4. <f b d'>8 <f b d'>2 |
        <c'' e''>4\mf <c'' e''> <d'' f''> <e'' g''> | <b' d'' g''>4 <b' d'' f''> <g' c'' e''> <g' b' d''> | <e' a' c''>4 <e' g' c''> <f' a' d''> <g' c'' e''> | <f' b' d''>4. c''8 <e' g' c''>2 |
        <b' d''>4-.\p <b' d''>-. <c'' e''>-. <g' c''>-. | <b' d''>4 e''8( f'') <c'' e''>4 <g' c''> | <b' d''>4\< e''8( f'') <gis' b' e''>4 <gis' b' d''> | <a' c''>4 <fis' a' d''> <b d' g'>2\! |
        <e' g' c'' e''>4\ff <e' g' c'' e''> <f' a' c'' f''> <g' c'' e'' g''> | <g' b' d'' g''>4 <f' b' d'' f''> <e' g' c'' e''> <d' g' b' d''> | <c' e' a' c''>4 <c' e' g' c''> <d' f' a' d''> <e' g' c'' e''> | <d' f' b' d''>4. <c' e' g' c''>8 <c' e' g' c''>2 |
        <e' e''>8 <e' e''> <f' f''> <g' g''> <g' g''> <f' f''> <e' e''> <d' d''> | <c' c''>8 <c' c''> <d' d''> <e' e''> <d' d''>8. <c' c''>16 <c' c''>4 |
        c'16\< e' g' c'' e'' g'' c''' e''' <c'' e'' g'' c'''>4\! <b' d'' f'' g''>4 | <c'' e'' g'' c'''>4 r4 <c' e' g' c''>2""",
      mg=r"""
        <e, e>4\p <e, e> <f, f> <g, g> | <g, g>4 <f, f> <e, e> <d, d> | <g,, g,>1~ | <g,, g,>2 <g, f>2 |
        c2 f4 e | d4 d c b, | a,4 g, f, g, | g,2 g,,2 |
        c,8 g, e g c' g e g, | g,,8 d, b, d g d b, g, | a,,8 a, g,, g, f,, f, g,, g, | g,,8 d, g, b, c,8 g, c e |
        g,4-. <d g b>-. c-. <e g c'>-. | g,4-. <d g b>-. c-. <e g c'>-. | g,4-. <d g b>-. e,-. <e gis d'>-. | a,4 d g,,16 a,, b,, c, d, e, f, g, |
        <c, c>8 <e g c'> <g,, g,> <e g c'> <f,, f,> <f a c'> <e,, e,> <e g c'> | <d, d>8 <g b d'> <d, d> <f g b> <c, c> <e g c'> <b,, b,> <d g b> | <a,, a,>8 <c e a> <g,, g,> <c e g> <f,, f,> <d f a> <g,, g,> <c e g> | <g,, g,>8 <d f b> <g,, g,> <d f b> <c, c>8 g, c g, |
        <c, c>8 <e g c'> <e g c'> <e g c'> <g,, g,>8 <f g b> <f g b> <f g b> | <c, c>8 <e g> <f,, f,> <e g> <g,, g,>4 <c, c>4 |
        <c, g, c>2 <c, g, c>4 <g,, g,>4 | <c, g, c>4 r4 <c,, c,>2"""),
  },
)
