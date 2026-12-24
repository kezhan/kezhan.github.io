# Au clair de la lune
CHANSON = dict(
  titre='Au clair de la lune',
  dessin='🌙',
  origine='fr',
  mesure='4/4',
  tempo=100,  # noires par minute
  debut=11,  # niveau 1 : « Au clair de la lune, mon ami Pierrot »
  melodie="""
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1 |
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1 |
    d'4 d'4 d'4 d'4 | a2 a2 | d'4 c'4 b4 a4 | g1 |
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1""",
  doigts="1 1 1 2 3 2 1 3 2 2 1 1 1 1 2 3 2 1 3 2 2 1 5 5 5 5 2 2 5 4 3 2 1 1 1 1 2 3 2 1 3 2 2 1",
  # sous cinq doigts (do à sol) : le milieu, qui descend sous le do, est replié vers le haut
  cinq_doigts="""
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1 |
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1 |
    d'4 d'4 d'4 d'4 | g'2 g'2 | d'4 c'4 d'4 e'4 | d'1 |
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1""",
  accords="""
    C*4 | C*2 G*2 | C*2 G7*2 | C*4 | C*4 | C*2 G*2 | C*2 G7*2 | C*4 |
    G*4 | D7*4 | G*2 D7*2 | G*4 | C*4 | C*2 G*2 | C*2 G7*2 | C*4""",
  paroles=dict(
    fr="""
        Au clair de la lu- ne, | mon a- mi Pier- rot,
        prê- te- moi ta plu- me | pour é- cri- re~un mot.
        Ma chan- del- le~est mor- te, | je n'ai plus de feu.
        Ou- vre- moi ta por- te | pour l'a- mour de Dieu.""",
    en="""
        In the sil- ver moon- light, | Pier- rot, my good friend,
        lend your pen, I pray you, | for a word to send.
        Now my can- dle's gone out, | and my fire is cold;
        o- pen up your door, please, | for the love of God.""",
    it="""
        Al chia- ro di lu- na, | a- mi- co Pier- rot,
        pre- sta- mi la pen- na | per scri- ve- re~un po'.
        La can- de- la~è spen- ta, | fuo- co più non ho.
        A- pri- mi la por- ta | per a- mor del ciel.""",
    lb="""
        Hei am klo- re Mound- schäin, | léi- we Frënd Pier- rot,
        léin mer dach deng Fie- der | fir e klengt Wuert bloss.
        Meng Käerz, déi ass aus- gaang, | Fei- er hunn ech keent.
        Maach mer op deng Dier dach, | fir d'Léift vum Här- gott.""",
    de="""
        In dem hel- len Mond- schein, | lie- ber Freund Pier- rot,
        leih mir dei- ne Fe- der, | schrei- ben möcht ich so.
        Aus ist mei- ne Ker- ze, | Feu- er hab ich keins.
        Lass mich ein, ich bit- te, | Gott zu- lieb, mach auf!""",
    zh="""
        月 光 多 么 明 亮， | 好 友 皮 埃 罗，
        请 你 借 我 支 笔， | 让 我 写 句 话。
        我 的 蜡 烛 灭 了， | 家 里 没 有 火。
        请 你 把 门 打 开， | 求 你 行 行 好。""",
  ),
  couplets=[
    dict(
      fr="""
        Au clair de la lu- ne, | Pier- rot ré- pon- dit~:
        «~Je n'ai pas de plu- me, | je suis dans mon lit.
        Va chez la voi- si- ne, | je crois qu'el- le~y est,
        car dans sa cui- si- ne | on bat le bri- quet.~»""",
      en="""
        In the sil- ver moon- light, | Pier- rot said: «~Not I!
        I have no pen with me, | in my bed I lie.
        Go and ask the neigh- bour, | she's at home, I think;
        for with- in her kit- chen | some- one strikes a light.~»""",
      it="""
        Al chia- ro di lu- na | ri- spo- se Pier- rot:
        «~Io non ho la pen- na, | a let- to sto già.
        Va' dal- la vi- ci- na, | for- se lei ce l'ha,
        ché nel- la cu- ci- na | bat- te l'ac- cia- rin.~»""",
      lb="""
        Hei am klo- re Mound- schäin | sot de Pier- rot dunn:
        «~Ech hu jo keng Fie- der, | ech lei- en am Bett.
        Géi dach bei meng No- pesch, | déi ass wuel do- heem,
        well an hi- rer Ki- chen | gëtt Fei- er ge- maach.~»""",
      de="""
        In dem hel- len Mond- schein | sagt Pier- rot ge- schwind:
        «~Ich hab kei- ne Fe- der, | lieg im Bett, mein Kind.
        Geh zur Nach- ba- rin doch, | die ist wohl zu Haus,
        denn in ih- rer Kü- che | schlägt man Feu- er an.~»""",
      zh="""
        月 光 多 么 明 亮， | 皮 埃 罗 回 答：
        我 可 没 有 支 笔， | 已 经 上 了 床。
        你 去 问 问 邻 居， | 她 大 概 在 家，
        因 为 她 的 厨 房， | 有 人 在 打 火。"""),
    dict(
      fr="""
        Au clair de la lu- ne, | l'ai- ma- ble Lu- bin
        frap- pe chez la bru- ne, | elle ré- pond sou- dain~:
        «~Qui frappe de la sor- te~?~» | Il dit à son tour~:
        «~Ou- vrez vo- tre por- te | pour le Dieu d'A- mour~!~»""",
      en="""
        In the sil- ver moon- light, | gen- tle Lu- bin came,
        knock- ing at the brown maid's; | quick- ly asked the dame:
        «~Who is knock- ing that way?~» | He said in re- turn:
        «~O- pen up your door now | for the God of Love!~»""",
      it="""
        Al chia- ro di lu- na | l'a- ma- bil Lu- bin
        bus- sa dal- la bru- na, | lei ri- spon- de~al- lor:
        «~Chi~è che bus- sa~a- des- so?~» | E lui di- ce~a lei:
        «~A- pri- te la por- ta | in no- me d'A- mor!~»""",
      lb="""
        Hei am klo- re Mound- schäin | klappt Lu- bin ganz lues
        bei dem schéi- ne Meed- chen, | an et freet gläich drop:
        «~Wie klappt do sou haart dann?~» | An hien änt- wert du:
        «~Maacht mer op är Dier dach | am Numm vun der Léift!~»""",
      de="""
        In dem hel- len Mond- schein | klopft Lu- bin gar fein
        bei der schö- nen Brau- nen, | und sie ruft so- gleich:
        «~Wer klopft an die Tü- re?~» | Und er sagt da- rauf:
        «~Öff- net eu- re Tü- re | für den Lie- bes- gott!~»""",
      zh="""
        月 光 多 么 明 亮， | 可 爱 的 吕 班
        敲 响 姑 娘 的 门， | 她 连 忙 问 道：
        是 谁 这 样 敲 门？ | 他 这 样 回 答：
        请 你 把 门 打 开， | 为 了 爱 之 神！"""),
    dict(
      fr="""
        Au clair de la lu- ne, | on n'y voit qu'un peu.
        On cher- cha la plu- me, | on cher- cha du feu.
        En cher- chant d'la sor- te, | je n'sais c'qu'on trou- va~;
        mais je sais qu'la por- te | sur eux se fer- ma.""",
      en="""
        In the sil- ver moon- light | lit- tle can one see.
        So they sought the pen there, | and they sought the fire.
        Seek- ing thus to- ge- ther, | what they found, who knows?
        But I know the door then | did be- hind them close.""",
      it="""
        Al chia- ro di lu- na | po- co si ve- drà.
        Cer- ca- ron la pen- na | e del fuo- co~an- cor.
        Co- sì ri- cer- can- do | che tro- va- ron mai?
        So sol che la por- ta | die- tro si ser- rò.""",
      lb="""
        Hei am klo- re Mound- schäin | ge- säit een net vill.
        Si hunn d'Fie- der ge- sicht | an d'Fei- er der- zou.
        Wat si do- bäi fonnt hunn, | dat weess ech net méi;
        mee ech weess, hir Dier ass | hann- ert hin- nen zou.""",
      de="""
        In dem hel- len Mond- schein | sieht man nicht sehr weit.
        Man such- te die Fe- der, | such- te Feu- er auch.
        Was sie da- bei fan- den, | weiß ich lei- der nicht;
        doch ich weiß, die Tü- re | fiel hin- ter sie zu.""",
      zh="""
        月 光 多 么 明 亮， | 其 实 看 不 清。
        他 们 找 了 支 笔， | 又 去 找 火 种。
        这 样 找 来 找 去， | 找 到 了 什 么？
        我 只 知 道 那 门， | 悄 悄 关 上 了。"""),
  ],
  niveaux={
    # la main gauche roule ; le chant monte d'une octave pour lui laisser la place
    8: dict(pedale=True,
      md=r"""
        c''4\mf c'' c'' d'' | e''2 d'' | c''4 e'' d'' d'' | c''1 |
        c''4 c'' c'' d'' | e''2 d'' | c''4 e'' d'' d'' | c''1 |
        d''4\p d'' d'' d'' | a'2 a' | d''4 c'' b' a' | g'1 |
        c''4\mf c'' c'' d'' | e''2 d'' | c''4 e'' d'' d'' | c''1""",
      mg=r"""
        c8 g e g c g e g | c8 g e g b, g d g | c8 g e g b, g f g | c8 g e g c2 |
        c8 g e g c g e g | c8 g e g b, g d g | c8 g e g b, g f g | c8 g e g c2 |
        b,8 g d g b, g d g | c8 a fis a c a fis a | b,8 g d g c a fis a | b,8 g d g <b, f g>2 |
        c8 g e g c g e g | c8 g e g b, g d g | c8 g e g b, g f g | c8 g e g <c e g>2"""),
    # grands arpèges, le chant doublé à la tierce ou à la sixte
    9: dict(pedale=True,
      md=r"""
        <e' c''>4\mf <e' c''> <e' c''> <f' d''> | <g' e''>2 <g' b' d''> | <e' c''>4 <g' e''> <f' d''> <f' d''> | <e' g' c''>1 |
        <e' c''>4 <e' c''> <e' c''> <f' d''> | <g' e''>2 <g' b' d''> | <e' c''>4 <g' e''> <f' d''> <f' d''> | <e' g' c''>1 |
        <b' d''>4\p <b' d''> <b' d''> <b' d''> | <fis' a'>2 <fis' a'> | <b' d''>4 <a' c''> <fis' b'> <fis' a'> | <b d' g'>1 |
        <e' c''>4\f <e' c''> <e' c''> <f' d''> | <g' e''>2 <g' b' d''> | <e' c''>4 <g' e''> <f' d''> <f' d''> | <e' g' c''>1""",
      mg=r"""
        c,8 g, c e g e c g, | c,8 g, c e g,, d, g, b, | c,8 g, c e g,, d, f, b, | c,8 g, c e g e c4 |
        c,8 g, c e g e c g, | c,8 g, c e g,, d, g, b, | c,8 g, c e g,, d, f, b, | c,8 g, c e g e c4 |
        g,,8 d, g, b, d b, g, d, | d,8 a, c fis a fis c a, | g,,8 d, g, b, d, a, c fis | g,,8 d, g, b, d b, g, f, |
        c,8 g, c e g e c g, | c,8 g, c e g,, d, g, b, | c,8 g, c e g,, d, f, b, | c,8 g, c e <c, g, c>2"""),
    # Concert : un prélude de clair de lune, le thème en sixtes, puis en octaves ; le milieu chanté par la main gauche
    # sous une boîte à musique ; le retour à pleines mains et un écho très haut pour finir
    10: dict(tempo=96, intro=8, pedale=True,
      md=r"""
        g''8\p e'' c'' g' e' g' c'' e'' | d''8 b' g' f' <b d' g'>2 |
        <e' c''>4\mf <e' c''> <e' c''> <f' d''> | <g' c'' e''>2 <g' b' d''> | <e' c''>4 <g' e''> <f' d''> <f' d''> | <e' g' c''>2 g''16\< e'' c'' g' e' c' d' b\! |
        <c' e' c''>4\f <c' e' c''> <c' e' c''> <d' f' d''> | <e' g' c'' e''>2 <d' g' b' d''> | <c' e' c''>4 <e' g' e''> <d' f' d''> <d' f' b' d''> | <c' e' g' c''>2 g'8\> c''16 e'' g'' c''' e''' g'''\! |
        g''16\p b'' d''' b'' g'' b'' d''' b'' g'' b'' d''' b'' g'' b'' d''' b'' | fis''16 a'' d''' a'' fis'' a'' d''' a'' fis'' a'' c''' a'' fis'' a'' c''' a'' |
        g''16 b'' d''' b'' g'' b'' d''' b'' fis'' a'' c''' a'' fis'' a'' c''' a'' | g''16 b'' d''' b'' g'' b'' d''' g''' g'''16\< f''' d''' b'' g'' f'' d'' b'\! |
        <c'' e'' g'' c'''>4\ff <c'' e'' c'''> <c'' e'' c'''> <d'' f'' d'''> | <e'' g'' c''' e'''>2 <d'' g'' b'' d'''> | <c'' f'' a'' c'''>4 <e'' g'' c''' e'''> <d'' f'' b'' d'''> <d'' f'' b'' d'''> | <c'' e'' g'' c'''>1 |
        <e'' c'''>4\p <g'' e'''> <f'' d'''> <f'' d'''> | <e'' c'''>2 g''8 c''' e''' g''' | <c''' e''' g''' c''''>1\pp""",
      mg=r"""
        <c g>1 | <g, d f>1 |
        c8 g c' g c g c' g | c8 g c' g b, g d' g | a,8 e c' e g, f b f | c8 g c' g c2 |
        c,16 g, c e g e c g, c,16 g, c e g e c g, | c,16 g, c e g e c g, g,,16 d, g, b, d b, g, d, | a,,16 e, a, c e c a, e, g,,16 d, g, b, f b, g, d, | c,16 g, c e g e c g, <c, g, c>2 |
        <g d'>4 d' d' d' | <d fis a>2 <c fis a> | <g d'>4 c' <d fis b> a | <g, d g>2 <g,, g,>2 |
        c,16 g, c e g c' e' c' a,,16 e, a, c e a c' a | c,16 g, c e g c' e' c' g,,16 d, g, b, d g b g | f,,8 <f, c f> g,,8 <g, c e> g,,8 <g, b, f> g,,8 <g, b, f> | c,16 g, c e g c' e' c' <c, g, c>2 |
        <c g>2 <g, f>2 | c,8 g, c e g2 | <c,, c,>1"""),
  },
)
