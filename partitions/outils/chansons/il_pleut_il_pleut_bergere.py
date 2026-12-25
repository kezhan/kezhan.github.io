# Il pleut, il pleut, bergère
CHANSON = dict(
  titre='Il pleut, il pleut, bergère',
  dessin='🐑',
  origine='fr',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=90,  # noires par minute
  debut=13,  # niveau 1 : jusqu'à « presse tes blancs moutons »
  melodie="""
    e'8 | g'4 e'8 g'4 e'8 | c'4. g4 r8 | c'8 b8 c'8 d'4 d'8 |
    e'2. | e'8 d'8 e'8 f'4 f'8 | g'4. e'4 r8 | g'8 a'8 g'8 f'4 e'8 |
    e'4. d'4 r8 | d'8 e'8 d'8 f'4 f'8 | e'4. g'4 r8 | f'8 e'8 d'8 e'4 c'8 |
    e'4. d'4 e'8 | g'4 e'8 g'4 e'8 | f'4. a'4. | g'8 a'8 g'8 d'4 e'8 |
    c'4. r4.""",
  doigts="3 5 3 5 3 1 1 2 1 2 3 3 4 3 2 3 4 4 5 3 4 5 4 3 2 2 1 1 2 1 3 3 2 4 4 3 2 3 1 3 2 2 4 2 4 2 3 5 4 5 4 2 3 1",
  # tout sous cinq doigts, do-sol : le sol et le si graves deviennent do, le la aigu devient sol
  cinq_doigts="""
    e'8 | g'4 e'8 g'4 e'8 | c'4. c'4 r8 | c'8 c'8 c'8 d'4 d'8 |
    e'2. | e'8 d'8 e'8 f'4 f'8 | g'4. e'4 r8 | g'8 g'8 g'8 f'4 e'8 |
    e'4. d'4 r8 | d'8 e'8 d'8 f'4 f'8 | e'4. g'4 r8 | f'8 e'8 d'8 e'4 c'8 |
    e'4. d'4 e'8 | g'4 e'8 g'4 e'8 | f'4. g'4. | g'8 g'8 g'8 d'4 e'8 |
    c'4. r4.""",
  accords="""
    N*0.5 | C*3 | C*3 | C*1.5 G7*1.5 | C*3 | C*1.5 G7*1.5 | C*3 | C*1.5 F*1.5 |
    G*3 | G7*3 | C*3 | G7*1.5 C*1.5 | G*3 | C*3 | F*3 | C/G*1.5 G7*1.5 |
    C*3""",
  paroles=dict(
    fr="""
        Il pleut, il pleut, ber- gè- re, | pres- se tes blancs mou- tons~;
        al- lons sous ma chau- miè- re, | ber- gè- re, vite, al- lons~: _
        j'en- tends sur le feuil- la- ge | l'eau qui tombe à grand bruit~; _
        voi- ci, voi- ci l'o- ra- ge, | voi- là l'é- clair qui luit.""",
    en="""
        The rain, the rain is fall- ing, | hur- ry your white sheep home;
        come to my lit- tle cot- tage, | shep- herd- ess, quick- ly come! _
        Hark, on the leaves a- bove us | loud- ly the rain- drops crash; _
        the storm, the storm is com- ing, | see how the light- nings flash!""",
    it="""
        Già pio- ve, pa- sto- rel- la, | chia- ma~il tuo greg- ge, su~!
        Vie- ni~al- la mia ca- pan- na, | sen- za tar- da- re più~! _
        Sen- to già sul- le fo- glie | l'ac- qua che scro- scia giù~; _
        il tuo- no,~il tuo- no rom- ba, | guar- da~il ba- len las- sù~!""",
    lb="""
        Et reent, et reent, léif Hier- tin, | dreif deng wäiss Schof e- ran~;
        séi- er bei mech an d'Hütt- chen, | Hier- tin, komm, maach vi- run~! _
        Lau- schter, wéi op de Blie- der | d'Waas- ser sou haart do fält~; _
        do kënnt, do kënnt d'Ge- wit- ter, | Blëtz iw- wer Bësch a Feld~!""",
    de="""
        Es reg- net, lie- be Hir- tin, | treib dei- ne Scha- fe heim~;
        komm nur in mei- ne Hüt- te, | Hir- tin, komm schnell he- rein~! _
        Hörst du, wie auf die Blät- ter | laut nun der Re- gen fällt~? _
        Es naht, es naht Ge- wit- ter, | Blitz zuckt hell ü- bers Feld~!""",
    zh="""
        下 雨 了， 牧 羊 姑 娘， | 快 赶 白 羊 回 家；
        快 到 我 的 小 屋 来， | 姑 娘 快 快 进 来。 _
        听 那 树 叶 沙 沙 响， | 大 雨 哗 哗 落 下； _
        暴 风 雨 就 要 来 到， | 看 那 闪 电 发 光。""",
  ),
  # les couplets 2 à 6 de Fabre d'Églantine (1780)
  couplets=[
    dict(
      fr="""
        En- tends- tu le ton- ner- re~? | Il roule en ap- pro- chant~;
        prends un a- bri, ber- gè- re, | à ma droite en mar- chant. _
        Je vois no- tre ca- ba- ne, | et tiens, voi- ci ve- nir _
        ma mère et ma sœur An- ne | qui vont l'é- table ou- vrir.""",
      en="""
        And do you hear the thun- der? | Near- er it rolls and loud;
        walk on my right for shel- ter, | safe from the storm- y cloud. _
        There is our lit- tle cot- tage, | look who is com- ing o'er: _
        my mo- ther and my sis- ter, | they o- pen wide the door.""",
      it="""
        E sen- ti~il tuo- no, sen- ti~? | Ro- to- la qui vi- cin~;
        ri- pa- ra- ti, pa- sto- ra, | al- la mia de- stra vien. _
        Ve- do la mia ca- pan- na, | ec- co, già ven- gon qua _
        mia ma- dre con so- rel- la | la stal- la~a spa- lan- car.""",
      lb="""
        Héi- ers du och den Don- ner~? | E rullt, e kënnt méi no~;
        komm ën- nert Daach, léif Hier- tin, | riets nie- went mir, komm no. _
        Ech ge- sinn eis kleng Hütt schonn, | a kuck, do kom- me si~: _
        meng Mamm a meng léif Schwës- ter, | déi maa- chen de Stall op.""",
      de="""
        Hörst du den Don- ner rol- len~? | Nä- her kommt er he- ran~;
        such dir ein Ob- dach, Hir- tin, | rechts ne- ben mir vo- ran. _
        Dort seh ich uns- re Hüt- te, | und sieh, da kom- men schon _
        die Mut- ter und die Schwes- ter | und öff- nen uns den Stall.""",
      zh="""
        你 可 听 见 那 雷 声？ | 轰 隆 越 来 越 近；
        快 找 地 方 躲 一 躲， | 走 在 我 的 右 边。 _
        我 看 见 我 们 小 屋， | 你 瞧， 她 们 来 了： _
        我 的 妈 妈 和 妹 妹， | 来 把 羊 圈 打 开。""",
    ),
    dict(
      fr="""
        Bon- soir, bon- soir, ma mè- re~; | ma sœur An- ne, bon- soir~!
        J'a- mè- ne ma ber- gè- re | près de nous pour ce soir. _
        Va te sé- cher, ma mi- e, | au- près de nos ti- sons~; _
        sœur, fais- lui com- pa- gni- e~; | en- trez, pe- tits mou- tons.""",
      en="""
        Good eve- ning, dear- est mo- ther; | sis- ter, good night to you!
        Here is my shep- herd mai- den, | stay- ing this eve- ning too. _
        Go, dry your- self, my dar- ling, | close by the fire- side warm; _
        and sis- ter, sit be- side her; | come in, sheep, from the storm.""",
      it="""
        Buo- na se- ra, mia ma- dre~; | so- rel- la mia, sei qui~!
        Por- to la pa- sto- rel- la | sta- se- ra qui con noi. _
        Va', a- sciu- ga- ti, ca- ra, | vi- ci- no~al fo- co- lar~; _
        so- rel- la, sta- le~ac- can- to~; | en- tra- te,~a- gnel- li miei.""",
      lb="""
        Bon- soir, bon- soir, léif Mam- ma~; | léif Schwës- ter, och bon- soir~!
        Ech brén- gen eis meng Hier- tin | fir haut den O- wend mat. _
        Géi, dré- chen dech, mäi Léif- chen, | beim Fei- er an der Stuff~; _
        du, Schwës- ter, bleif beim Meed- chen~; | kommt, Schéif- er- cher, e- ran.""",
      de="""
        Gut'n A- bend, lie- be Mut- ter~; | Schwes- ter, gut'n A- bend auch~!
        Ich brin- ge mei- ne Hir- tin | heut A- bend in das Haus. _
        Geh, trock- ne dich, mein Lieb- chen, | dort an der Feu- er- glut~; _
        du, Schwes- ter, bleib ihr na- he~; | ihr Schäf- chen, kommt he- rein.""",
      zh="""
        晚 上 好， 我 的 妈 妈； | 妹 妹， 晚 上 好 啊！
        我 带 来 了 牧 羊 女， | 今 晚 住 在 我 家。 _
        快 去 烤 干 你 衣 裳， | 坐 在 炉 火 旁 边； _
        妹 妹 你 来 陪 着 她； | 小 羊 们， 快 进 来。""",
    ),
    dict(
      fr="""
        Soi- gnons bien, ô ma mè- re, | son tant jo- li trou- peau~;
        don- nez plus de li- tiè- re | à son pe- tit a- gneau. _
        C'est fait. Al- lons près d'el- le. | Eh bien~! donc, te voi- là~! _
        En cor- set qu'elle est bel- le~! | Ma mè- re, voy- ez- la.""",
      en="""
        Let's tend, O dear- est mo- ther, | all of her pret- ty flock;
        give some more straw for bed- ding | to her dear lit- tle lamb. _
        'Tis done. Now let us join her. | Well then, so there you are! _
        How fair she is, how love- ly! | Mo- ther, just look at her.""",
      it="""
        Cu- ria- mo be- ne,~o ma- dre, | il greg- ge suo gen- til~;
        da- te più pa- glia~an- co- ra | al pic- co- lo~a- gnel- lin. _
        È fat- to.~An- dia- mo da lei. | Eb- be- ne,~ec- co- ti qua~! _
        Guar- da- te quan- to~è bel- la~! | Ma- dre, guar- da- te- la.""",
      lb="""
        Mir suer- ge gutt, léif Mam- ma, | fir säi sou schéi- nen Trapp~;
        gitt nach méi Stréi als Bett- chen | dem Lämm- chen, dat sou kleng. _
        Et ass ge- maach. Bei d'Meed- chen~! | Ma kuck, do bass de jo~! _
        Wéi schéin ass et, wéi léif- lech~! | Mam- ma, kuckt et iech un.""",
      de="""
        Wir pfle- gen gut, o Mut- ter, | ih- re so hüb- sche Schar~;
        gebt noch mehr Stroh zum Lie- gen | dem klei- nen Lämm- chen dar. _
        Ge- tan. Nun gehn wir zu ihr. | Ei sieh, da bist du ja~! _
        Wie schön ist sie im Mie- der~! | Mut- ter, seht sie nur an.""",
      zh="""
        妈 妈， 我 们 好 好 养 | 她 那 可 爱 羊 群；
        再 多 铺 上 些 干 草， | 给 她 那 只 小 羊。 _
        好 了， 我 们 去 看 她。 | 哎 呀， 你 在 这 里！ _
        她 穿 着 衣 裙 真 美！ | 妈 妈， 您 看 看 她。""",
    ),
    dict(
      fr="""
        Sou- pons~: prends cet- te chai- se, | tu se- ras près de moi~;
        ce flam- beau de mé- lè- ze | brû- le- ra de- vant toi. _
        Goû- te de ce lai- ta- ge~; | mais tu ne man- ges pas~? _
        Tu te sens de l'o- ra- ge~; | il a las- sé tes pas.""",
      en="""
        Let's sup: sit here be- side me, | take this chair next to mine;
        here is a torch of larch- wood | burn- ing for you to shine. _
        Taste of this milk and cream now; | but why do you not eat? _
        The storm has made you wea- ry, | tir- ing your lit- tle feet.""",
      it="""
        Si ce- na~: sie- di~ac- can- to, | vi- ci- na sta- rai~a me~;
        que- sta fiac- co- la~ac- ce- sa | da- van- ti~a te~ar- de- rà. _
        As- sag- gia que- sto lat- te~; | ma tu non man- gi, no~? _
        Ti pe- sa~il tem- po- ra- le~; | stan- chi~i tuoi pas- si son.""",
      lb="""
        Mir ies- sen~: huel dee Stull do, | du sëtz hei nie- went mir~;
        dës Käerz, déi wäert hei bren- nen | hell a schéi warm fir dech. _
        Schmaach e- mol vun der Mël- lech~; | ma wéi, du ëss jo net~? _
        Du bass midd vum Ge- wit- ter~; | deng Féiss si midd vum Wee.""",
      de="""
        Zu Tisch~: nimm die- sen Ses- sel, | du sitzt hier ne- ben mir~;
        die Fa- ckel hier aus Lär- che | brennt hell und warm vor dir. _
        Kost' doch von un- srer Sah- ne~; | was, a- ber du isst nicht~? _
        Dich hat der Sturm er- mü- det, | dein Fuß ist müd und schwer.""",
      zh="""
        吃 饭 吧， 坐 这 椅 子， | 你 就 坐 我 身 旁；
        这 支 松 木 的 火 把 | 在 你 面 前 点 亮。 _
        尝 尝 这 新 鲜 牛 奶； | 怎 么 你 不 吃 呀？ _
        暴 风 雨 让 你 累 了， | 走 得 脚 步 沉 沉。""",
    ),
    dict(
      fr="""
        Eh bien~! voi- là ta cou- che~; | dors- y jus- ques au jour~;
        lais- se- moi sur ta bou- che | prendre un bai- ser d'a- mour. _
        Ne rou- gis pas, ber- gè- re~: | ma mère et moi, de- main, _
        nous i- rons chez ton pè- re | lui de- man- der ta main.""",
      en="""
        Well then, here is your bed now; | sleep till the break of day;
        let me, up- on your lips, dear, | steal one sweet kiss a- way. _
        Blush not, my shep- herd mai- den: | mo- ther and I shall stand _
        to- mor- row with your fa- ther | and ask him for your hand.""",
      it="""
        Eb- be- ne,~ec- co~il tuo let- to~; | dor- mi fi- no~al mat- tin~;
        la- scia che sul- la boc- ca | ti dia~un ba- cio d'a- mor. _
        Non ar- ros- sir, pa- sto- ra~: | mia ma- dre~ed io, do- man, _
        an- dre- mo da tuo pa- dre | a chie- de- re la man.""",
      lb="""
        E- lo, hei ass däi Bett- chen~; | schlof bis de Moi- e kënnt~;
        looss mech op däi léift Mënd- chen | eng Bees mat Léift dir ginn. _
        Gëff net rout, mäi léift Meed- chen~: | meng Mamm an ech, mir ginn _
        an da mar bei däi Pap- pa | a fro- en ëm deng Hand.""",
      de="""
        Nun gut, hier ist dein La- ger~; | schlaf, bis der Mor- gen graut~;
        lass mich von dei- nem Mun- de | neh- men den Lie- bes- kuss. _
        Er- rö- te nicht, o Hir- tin~: | Mut- ter und ich, wir gehn _
        schon mor- gen zu dem Va- ter | und bit- ten um dein' Hand.""",
      zh="""
        好 了， 这 是 你 的 床； | 一 觉 睡 到 天 亮；
        让 我 在 你 的 嘴 上 | 轻 轻 吻 上 一 下。 _
        别 脸 红， 牧 羊 姑 娘： | 明 天 妈 妈 和 我， _
        一 起 去 见 你 爸 爸， | 请 他 把 你 嫁 我。""",
    ),
  ],
  niveaux={
    # La main gauche roule, sans bouger la main
    8: dict(pedale=True,
      md=r"""
        e'8\mp | g'4 e'8 g'4 e'8 | c'4. g4 r8 | c'8 b8 c'8 d'4 d'8 |
        e'2. | e'8 d'8 e'8 f'4 f'8 | g'4. e'4 r8 | g'8 a'8 g'8 f'4 e'8 |
        e'4. d'4 r8 | d'8 e'8 d'8 f'4 f'8 | e'4. g'4 r8 | f'8 e'8 d'8 e'4 c'8 |
        e'4. d'4 e'8 | g'4 e'8 g'4 e'8 | f'4. a'4. | g'8 a'8 g'8 d'4 e'8 |
        c'4. r4 r8""",
      mg=r"""
        r8 | c8 e g c e g | c8 e g c e c | c8 e g b,8 d g |
        c8 e g c e g | c8 e g b,8 d g | c8 e g c e g | c8 e g c8 f a |
        b,8 d g b, d g | b,8 f g b, f g | c8 e g c e g | b,8 f g c8 e g |
        b,8 d g b, d g | c8 e g c e g | c8 f a c f a | c8 e g b,8 f g |
        c8 e g c4 r8"""),
    # Grands arpèges : le chant une octave plus haut, en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        e''8\mp | <e'' g''>4 <c'' e''>8 <e'' g''>4 <c'' e''>8 | <e' g' c''>4. <e' g'>4 r8 | <e' c''>8 <d' b'> <e' c''> <f' d''>4 <f' d''>8 |
        <g' c'' e''>2. | <c'' e''>8 <b' d''> <c'' e''> <d'' f''>4 <d'' f''>8 | <e'' g''>4. <c'' e''>4 r8 | <e'' g''>8 <f'' a''> <e'' g''> <a' c'' f''>4 <c'' e''>8 |
        <c'' e''>4. <b' d''>4 r8 | <b' d''>8 <c'' e''> <b' d''> <d'' f''>4 <d'' f''>8 | <c'' e''>4. <e'' g''>4 r8 | <d'' f''>8 <c'' e''> <b' d''> <g' e''>4 c''8 |
        <c'' e''>4. <b' d''>4 e''8 | <e'' g''>4 <c'' e''>8 <e'' g''>4 <c'' e''>8 | <a' c'' f''>4. <c'' f'' a''>4. | <e'' g''>8 <f'' a''> <e'' g''> <b' d''>4 e''8 |
        <e' g' c''>4.~ <e' g' c''>4 r8""",
      mg=r"""
        r8 | c,8 g, e g e g, | c,8 g, e g e g, | c,8 g, e g,8 d b |
        c,8 g, e g c' g | c,8 g, e g,8 f b | c,8 g, e g e g, | c,8 g, e f,8 c a |
        g,8 d b d' b d | g,8 f b d' b f | c,8 g, e g e g, | g,8 f b c,8 g, e |
        g,8 d b d' b d | c,8 g, e g e g, | f,8 c a c' a c | g,8 e c' g,8 f b |
        c,8 g, e c'4 r8"""),
    # Concert : des gouttes pour commencer, le chant qui chante sur de grands arpèges, le feuillage qui bruisse
    # en doubles croches, l'orage en octaves sur un grondement de basses, puis la pluie qui s'éloigne
    10: dict(intro=6, pedale=True,
      md=r"""
        r8 | g'''8-.\p e'''-. c'''-. g''-. e''-. c''-. | b''8-. g''-. f''-. d''-. b'-. e''\mp |
        g''4( e''8 g''4 e''8) | c''4.( g'4) r8 | c''8( b' c'' d''4 d''8) |
        e''2. | <c'' e''>8( <b' d''> <c'' e''> <d'' f''>4 <d'' f''>8) | <e'' g''>4.( <c'' e''>4) r8 | <e'' g''>8( <f'' a''> <e'' g''> <a' c'' f''>4 <c'' e''>8) |
        <c'' e''>4.( <b' d''>4) r8 | <b' d''>8\mf <c'' e''> <b' d''> <d'' f''>4 <d'' f''>8 | <c'' e''>4. <e'' g''>4 r8 | <d'' f''>8 <c'' e''> <b' d''> <g' e''>4 c''8 |
        <c'' e''>4.\< <b' d''>4 <e' e''>8\f | <g' c'' g''>4 <e' e''>8 <g' c'' g''>4 <e' e''>8 | <f' a' f''>4. <a' c'' a''>4. | <g' g''>8 <a' a''> <g' g''> <d' f' d''>4 <e' e''>8 |
        <c' e' g' c''>4.\> r4 e'''8-.\p | g'''8-. r e'''-. g'''-. r e'''-. | c'''8-. r r g''8-. r r | e''8-. r c''-. g'-. r r | <e' g' c''>2.\pp""",
      mg=r"""
        r8 | <c g>2. | <g, f>4.~ <g, f>4 r8 |
        c8 g e' c' e' g | c8 g e' c' g e | c8 g e' g,8 f b |
        c8 g e' g' e' c' | c8 g e' g,8 f b | c8 g e' c' g e | c8 g e' f,8 c a |
        g,8 d b d' b g | g,16 f b d' b f g, f b d' b f | c16 g c' e' c' g c g c' e' c' g | g,16 f b d' b f c g c' e' c' g |
        g,16 d g b g d g, d g b g d | c,16 g, c e c g, c, g, c e c g, | f,,16 c, f, a, f, c, f,, c, f, a, f, c, | g,,16 g, c e c g, g,,16 g, b, f b, g, |
        c,8 g, e c'4 r8 | <e g c'>2. | <f a c'>4. <e g c'>4. | <c g>2. | <c, c>2."""),
  },
)
