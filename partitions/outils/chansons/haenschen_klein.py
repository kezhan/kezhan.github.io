# Hänschen klein
CHANSON = dict(
  titre='Hänschen klein',
  dessin='👦',
  origine='de',
  mesure='2/4',
  tempo=80,  # noires par minute
  debut=13,  # niveau 1 : « Hänschen klein ging allein in die weite Welt hinein »
  melodie="""
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 d'8 e'8 f'8 | g'8 g'8 g'4 |
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 e'8 g'8 g'8 | c'4 r4 |
    d'8 d'8 d'8 d'8 | d'8 e'8 f'4 | e'8 e'8 e'8 e'8 | e'8 f'8 g'4 |
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 e'8 g'8 g'8 | c'2""",
  doigts="5 3 3 4 2 2 1 2 3 4 5 5 5 5 3 3 4 2 2 1 3 5 5 1 2 2 2 2 2 3 4 3 3 3 3 3 4 5 5 3 3 4 2 2 1 3 5 5 1",
  cinq_doigts="""
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 d'8 e'8 f'8 | g'8 g'8 g'4 |
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 e'8 g'8 g'8 | c'4 r4 |
    d'8 d'8 d'8 d'8 | d'8 e'8 f'4 | e'8 e'8 e'8 e'8 | e'8 f'8 g'4 |
    g'8 e'8 e'4 | f'8 d'8 d'4 | c'8 e'8 g'8 g'8 | c'2""",
  accords="""
    C*2 | G7*2 | C*2 | C*2 | C*2 | G7*2 | C*1 G7*1 | C*2 |
    G7*2 | G7*2 | C*2 | C*2 | C*2 | G7*2 | C*1 G7*1 | C*2""",
  # le texte d'origine de Franz Wiedemann (1860), en trois couplets
  paroles=dict(
    fr="""
        Pe- tit Jean | s'en va seul | dans le mon- de, | loin d'i- ci.
        Son cha- peau, | son bâ- ton, | il est tout con- | tent.
        Mais sa mè- re | pleu- re tant~: | el- le n'a plus | son en- fant~!
        «~Bon- ne chance~!~» | dit son cœur, | «~re- viens vi- te~i- | ci~!~»""",
    en="""
        Lit- tle Hans | went a- lone | out in- to the | world to roam.
        Stick and hat, | just like that, | what a cheer- ful | lad~!
        But his mo- ther | cries all day, | now her Hans has | gone a- way.
        “Fare you well,” | her eyes tell, | “come back safe and | well~!”""",
    it="""
        Gio- van- nin, | pic- co- lin, | nel gran mon- do | vuo- le~an- dar.
        Col cap- pel, | col ba- ston, | lie- to se ne | va.
        Ma la mam- ma | pian- ge già~: | «Gio- van- ni- no | non è qua~!»
        «Buon cam- min~!» | di- ce lei, | «tor- na pre- sto~a | me~!»""",
    lb="""
        Klen- ge Jang | geet e- leng | an déi grouss wäit | Welt e- ran.
        Ben- gel, Hutt | stinn him gutt, | hien ass frou- ge- | mutt.
        A- wer d'Mamm kräischt | vill do- heem~: | hi- re Jang kënnt | net méi heem~!
        «Gléck- lech Rees~!» | seet hiert Häerz, | «komm ge- schwënn e- | rëm~!»""",
    de="""
        Häns- chen klein | ging al- lein | in die wei- te | Welt hi- nein.
        Stock und Hut | steht ihm gut, | ist gar wohl- ge- | mut.
        A- ber Mut- ter | wei- net sehr, | hat ja nun kein | Häns- chen mehr.
        „Wünsch dir Glück“, | sagt ihr Blick, | „kehr nur bald zu- | rück~!“""",
    zh="""
        小 汉 斯， | 一 个 人， | 走 向 远 方 | 去 旅 行。
        戴 着 帽， | 拄 着 杖， | 心 里 喜 洋 | 洋。
        可 是 妈 妈 | 泪 汪 汪， | 小 汉 斯 啊 | 在 何 方？
        祝 福 你， | 眼 中 望， | 早 日 回 家 | 乡！""",
  ),
  couplets=[
    dict(
      fr="""
        Sept an- nées, | sept é- tés, | Jean au loin est | de- meu- ré.
        Puis l'en- fant | ré- flé- chit | et re- vient chez | lui.
        Mais ce n'est plus | Pe- tit Jean, | c'est un Jean de- | ve- nu grand.
        Front bron- zé, | mains bron- zées~: | qui le re- con- | naît~?""",
      en="""
        Sev- en years, | joys and tears, | Hans was far a- | way from here.
        Then one day, | on his way, | home he runs to | stay.
        But no lit- tle | Hans is he, | he's a big man | now, you see.
        Brow and hand | brown and tanned~: | will they know this | man~?""",
      it="""
        Set- te~an- ni | pas- san già, | lui lon- ta- no | se ne sta.
        Pen- sa~un dì~: | «Tor- ne- rò», | pre- sto~a ca- sa | va.
        Ma non è più | Gio- van- nin, | è Gio- van- ni, | gran- de~or- mai.
        Bru- no~è già | dal gran sol~: | lo co- no- sce- | ran~?""",
      lb="""
        Si- we Joer, | gutt a schlecht, | war de Jang an | der Friem fort.
        Do be- sënnt | sech dat Kand, | leeft ganz séi- er | heem.
        Mee kee klen- ge | Jang ass hien, | hien ass grouss, e | Mann e- lo.
        Brong ver- brannt | Stir an Hand~: | gëtt hien nach er- | kannt~?""",
      de="""
        Sie- ben Jahr, | trüb und klar, | Häns- chen in der | Frem- de war.
        Da be- sinnt | sich das Kind, | ei- let heim ge- | schwind.
        Doch nun ist's kein | Häns- chen mehr, | nein, ein gro- ßer | Hans ist er.
        Braun ge- brannt | Stirn und Hand. | Wird er wohl er- | kannt~?""",
      zh="""
        七 年 整， | 雨 和 晴， | 汉 斯 漂 泊 | 在 远 方。
        他 想 想， | 回 头 望， | 赶 快 回 家 | 乡。
        如 今 不 是 | 小 汉 斯， | 已 经 长 成 | 大 汉 斯。
        额 头 黑， | 手 也 黑， | 还 能 认 出 | 谁？"""),
    dict(
      fr="""
        Un, deux, trois | pas- sent là, | nul ne sait qui | est ce gars.
        Sa sœur dit~: | «~Qui c'est, lui~?~» | Ne le con- naît | pas.
        Mais voi- ci sa | mè- re, là, | un re- gard, et | la voi- là
        qui s'é- crie~: | «~Jean, mon fils~! | Bon- jour, mon gar- | çon~!~»""",
      en="""
        One, two, three | pass and see, | no one knows who | he may be.
        Sis- ter cries~: | “What strange eyes~!” | She can't re- cog- | nize.
        Then his mo- ther | comes that way, | hard- ly looks be- | fore she'll say,
        calls with joy~: | “Hans, my boy~! | Wel- come home, my | boy~!”""",
      it="""
        Un, due, tre | pas- san là, | chi sia mai nes- | su- no sa.
        «Chi sa- rà~?» | chie- de già | la so- rel- la | sua.
        Ma la mam- ma | vie- ne qua, | guar- da~ap- pe- na | gli~oc- chi~e fa~:
        «Fi- glio mio~! | Gio- van- nin~! | Ben tor- na- to~a | me~!»""",
      lb="""
        Eent, zwee, dräi | ginn do- laanscht, | wës- sen net, wien | dat do ass.
        D'Schwës- ter seet~: | «Wien ass dat~?» | Kennt de Brud- der | net.
        Do kënnt och seng | Mamm e- run, | kuckt him knapps an | d'A- en dran,
        rifft se schonn~: | «Jang, mäi Jong~! | Bass du do, mäi | Jong~!»""",
      de="""
        Eins, zwei, drei | gehn vor- bei, | wis- sen nicht, wer | das wohl sei.
        Schwes- ter spricht~: | „Welch Ge- sicht~?“ | Kennt den Bru- der | nicht.
        Kommt da- her die | Mut- ter sein, | schaut ihm kaum ins | Aug hi- nein,
        ruft sie schon~: | „Hans, mein Sohn~! | Grüß dich Gott, mein | Sohn~!“""",
      zh="""
        一 二 三， | 人 走 过， | 没 人 知 道 | 他 是 谁。
        妹 妹 说： | 这 是 谁？ | 认 不 出 哥 | 哥。
        这 时 妈 妈 | 走 过 来， | 只 看 一 眼 | 就 明 白，
        大 声 喊： | 好 孩 子！ | 欢 迎 你 回 | 来！"""),
  ],
  niveaux={
    # la main gauche roule : basse d'Alberti en croches
    8: dict(pedale=True,
      md=r"""
        g'8\mf e' e'4 | f'8 d' d'4 | c'8\< d' e' f' | g'8 g' g'4\! |
        g'8\p e' e'4 | f'8 d' d'4 | c'8\< e' g' g' | c'4\! r4 |
        d'8\mp d' d' d' | d'8 e' f'4 | e'8\< e' e' e' | e'8 f' g'4\! |
        g'8\f e' e'4 | f'8 d' d'4 | c'8 e' g' g' | c'2""",
      mg=r"""
        c8 g e g | b,8 g f g | c8 g e g | c8 g e g |
        c8 g e g | b,8 g f g | c8 g b, g | c8 g <c e>4 |
        b,8 g f g | b,8 g f g | c8 g e g | c8 g e g |
        c8 g e g | b,8 g f g | c8 g b, g | <c e g>2"""),
    # grands arpèges en doubles croches à gauche, le chant doublé en tierces
    9: dict(pedale=True,
      md=r"""
        <e' g'>8\mf <c' e'> <c' e'>4 | <d' f'>8 <b d'> <b d'>4 | c'8\< d' <c' e'> f' | <e' g'>8 <e' g'> <e' g'>4\! |
        <e' g'>8\p <c' e'> <c' e'>4 | <d' f'>8 <b d'> <b d'>4 | c'8\< e' <d' g'> <d' g'> | <g c'>4\! r4 |
        <b d'>8\mp <b d'> <b d'> <b d'> | <b d'>8 e' <d' f'>4 | <c' e'>8\< <c' e'> <c' e'> <c' e'> | <c' e'>8 f' <e' g'>4\! |
        <e' g'>8\f <c' e'> <c' e'>4 | <d' f'>8 <b d'> <b d'>4 | c'8 e' <d' g'> <d' g'> | <g c'>2""",
      mg=r"""
        c,16 g, c e g e c g, | g,16 d f g f d b, d | c,16 g, c e g e c g, | c,16 g, c e g e c g, |
        c,16 g, c e g e c g, | g,16 d f g f d b, d | c,16 g, c e g, d f g | c,16 g, c e g e c8 |
        g,16 d f g f d b, d | g,16 d f g f d b, d | c,16 g, c e g e c g, | c,16 g, c e g e c g, |
        c,16 g, c e g e c g, | g,16 d f g f d b, d | c,16 g, c e g, d f g | c,16 g, c e <c, c>4"""),
    # Concert : Hänschen part en fanfare, le thème en octaves puis en écho léger, la mère pleure en mineur, et le retour à toute allure
    10: dict(tempo=84, intro=8, pedale=True,
      md=r"""
        c''16\mf e'' g'' e'' c''8-. g'-. | b'16 d'' f'' d'' b'8-. g'-. | c''16\< e'' g'' c''' a'' f'' c'' a' | <b d' f' g'>4->\! r4 |
        <g' g''>8\f <e' e''> <e' g' c'' e''>4 | <f' f''>8 <d' d''> <d' f' b' d''>4 | <c' c''>8 <d' d''> <e' e''> <f' f''> | <g' c'' e'' g''>8 <g' c'' e'' g''> <g' c'' e'' g''>4 |
        g''8\p( e'') e''4 | f''8( d'') d''4 | c''8\< e'' g'' g'' | <e' g' c''>4\! r4 |
        <f' d''>8\mp( d'' <f' d''> d'') | <f' d''>8( e'' <g' b' f''>4) | <c'' e''>8( e'' <c'' e''> e'') | <c'' e''>8(\< f'' <b' d'' g''>4)\! |
        <g' c'' e'' g''>8\f <e' g' c'' e''> <e' g' c'' e''>4 | <f' b' d'' f''>8 <d' f' b' d''> <d' f' b' d''>4 | <e' g' c''>8 <g' c'' e''> <b' d'' g''> <b' f'' g''> | <e' g' c''>4-> r4 |
        g''8-.\p e''-. e''4 | f''8-.\pp d''-. d''4 | c'16\< e' g' c'' e'' g'' c''' e'''\! | <b' d'' g''>8->\ff r8 <c'' e'' g'' c'''>4->""",
      mg=r"""
        c8 <e g> c <e g> | g,8 <d f> g, <d f> | c8 <e g> f, <c f> | <g, d g>4-> r4 |
        c8 <e g c'> g, <e g c'> | g,8 <f g b> d, <f g b> | <c, c>8 <b,, b,> <a,, a,> <g,, g,> | <c, c>8 <g c' e'> <g c' e'>4 |
        e16 c' g c' e c' g c' | f16 d' b d' f d' b d' | e16 c' g c' f b g b | c,8 g, c4 |
        d,16 a, d f a f d a, | g,16 d f b d' b f d | a,,16 e, a, c e c a, e, | g,16 e g c' g, d f b |
        c,16 g, c e g e c g, | g,16 d f g b g f d | c,16 g, c e g,, d, g, b, | <c, c>4-> r4 |
        <c g>2 | <g, f>2 | <c, g, c>2 | <g,, g,>8-> r8 <c,, c,>4->"""),
  },
)
