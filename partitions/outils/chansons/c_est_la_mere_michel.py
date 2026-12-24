# C'est la mère Michel
DOIGTS = "2 2 2 2 2 1 2 3 4 3 2 3 2 1 2 3 4 5 4 3 2 1 2 2 2 2 2 3 4 4 3 1 5 3 2 2 4 4 4 4 3 5 3 1 2 5 4 4 4 3 2 2 2 2 3 4 5 1 1 1 1 1 2 3 5 4 3 2 1 5 5 5 1"
CHANSON = dict(
  titre="C'est la mère Michel",
  dessin='🐈',
  origine='fr',
  mesure='2/4',
  tempo=88,  # noires par minute
  debut=11,  # niveau 1 : « C'est la mèr' Michel qui a perdu son chat »
  melodie="""
    c'8. c'16 c'8 c'8 | c'8 g8 c'8 d'8 | e'4 d'4 | c'4. c'8 |
    b8. a16 b8 c'8 | d'8 e'8 d'8 c'8 | b4 a4 | g4. g8 |
    d'8 d'8 d'8 e'8 | f'4. f'8 | e'8 c'8 g'8 e'8 | d'4. d'8 |
    f'8 f'8 f'8 f'8 | e'8 g'8 e'8 c'8 | d'4 g'4 | c'8 c'8 c'8 b8 |
    a4 a8. a16 | a8 b8 c'8 d'8 | g4 g8. g16 | g4. g8 |
    c'4 e'4 | g'8 f'8 e'8 d'8 | c'8 g'8 g'8 g'8 | c'2""",
  doigts=DOIGTS,
  cinq_doigts="""
    c'8. c'16 c'8 c'8 | c'8 c'8 c'8 d'8 | e'4 d'4 | c'4. c'8 |
    d'8. c'16 d'8 c'8 | d'8 e'8 d'8 c'8 | d'4 c'4 | c'4. c'8 |
    d'8 d'8 d'8 e'8 | f'4. f'8 | e'8 c'8 g'8 e'8 | d'4. d'8 |
    f'8 f'8 f'8 f'8 | e'8 g'8 e'8 c'8 | d'4 g'4 | c'8 c'8 c'8 d'8 |
    c'4 c'8. c'16 | c'8 d'8 c'8 d'8 | c'4 c'8. c'16 | c'4. c'8 |
    c'4 e'4 | g'8 f'8 e'8 d'8 | c'8 g'8 g'8 g'8 | c'2""",
  accords="""
    C*2 | C*2 | C*1 G7*1 | C*2 | G*2 | G*2 | G*1 D7*1 | G*2 |
    G7*2 | G7*2 | C*2 | G*2 | G7*2 | C*2 | G7*2 | C*2 |
    F*2 | F*2 | C*2 | G7*2 | C*2 | G7*2 | C*1 G7*1 | C*2""",
  paroles=dict(
    fr="""
        C'est la mèr' Mi- | chel qui a per- | du son | chat, qui |
        crie par la fe- | nêtr' à qui le | lui ren- | dra. C'est |
        le pèr' Lus- tu- | cru qui | lui a ré- pon- | du~: «~Al- |
        lez, la mèr' Mi- | chel, vot' chat n'est | pas per- | du~!~» Sur l'air du |
        tra la la | la, sur l'air du | tra la la | la, sur |
        l'air du | tra- dé- ri- dé- | ra et tra la | la~!""",
    en="""
        Dear old Dame Mi- | chel has lost her | lit- tle | cat, she |
        cries out from her | win- dow: “Who will | bring him | back?” Old |
        Fa- ther Lus- tu- | cru then | an- swered her and | said: “Come |
        now, old Dame Mi- | chel, your cat's not | lost at | all!” Sing it to |
        tra la la | la, sing it to | tra la la | la, come, |
        sing it | tra- de- ri- de- | ra and tra la | la!""",
    it="""
        Po- ve- ra Mi- | chel, ha per- so~il | suo gat- | tin, e |
        gri- da dal bal- | con: «Chi me lo | ri- da- | rà?» Com- |
        pa- re Lus- tu- | cru ri- | spon- de~al- lor co- | sì: «Ma |
        no, ma no, Mi- | chel, il gat- to | tuo è | qui!» Sul- l'a- ria |
        tra la la | la, sul- l'a- ria | tra la la | la, sul- |
        l'a- ria | tra- de- ri- de- | ra e tra la | la!""",
    lb="""
        Ach, d'Ma- damm Mi- | chel huet hir léif | Kaz ver- | luer, si |
        rifft zur Fëns- ter | raus: „Wie bréngt se | mir ze- | réck?“ Den |
        No- per Lus- tu- | cru, dee | seet hir gläich Be- | scheed: „Kuckt |
        hei, Ma- damm Mi- | chel, Är Kaz ass | guer net | fort!“ Sangt et op |
        tra la la | la, sangt et op | tra la la | la, jo, |
        sangt et | tra- de- ri- de- | ra an tra la | la!""",
    de="""
        Ach, Ma- dame Mi- | chel hat ih- re | Katz' ver- | lor'n, sie |
        ruft zum Fens- ter | raus: „Wer bringt sie | mir zu- | rück?“ Der |
        Nach- bar Lus- tu- | cru, der | gibt ihr gleich Be- | scheid: „Hört |
        zu, Ma- dame Mi- | chel, die Katz' ist | gar nicht | fort!“ Nach dem Lied |
        tra la la | la, nach dem Lied | tra la la | la, ja, |
        nach dem | tra- de- ri- de- | ra und tra la | la!""",
    zh="""
        米 歇 尔 大 | 妈 丢 了 她 | 的 小 | 猫， 趴 |
        在 窗 口 大 | 声 喊： 谁 能 | 帮 我 | 找？ 邻 |
        居 吕 斯 蒂 | 克 吕 | 开 口 回 答 | 道： 大 |
        妈 大 妈 别 | 着 急， 猫 儿 | 没 丢 | 掉！ 唱 起 来 |
        嗒 啦 啦 | 啦， 唱 起 来 | 嗒 啦 啦 | 啦， 唱 |
        起 来 | 嗒 嘚 哩 嘚 | 啦， 嗒 啦 啦 | 啦！""",
  ),
  # couplets 2 et 3 : la suite de l'histoire (le refrain revient à chaque fois)
  couplets=[
    dict(
      fr="""
        C'est la mèr' Mi- | chel qui lui a | de- man- | dé~: «~Mon |
        chat n'est pas per- | du, vous l'a- vez | donc trou- | vé~?~» Et |
        le pèr' Lus- tu- | cru qui | lui a ré- pon- | du~: «~Don- |
        nez un' ré- com- | pens', il vous se- | ra ren- | du.~» Sur l'air du |
        tra la la | la, sur l'air du | tra la la | la, sur |
        l'air du | tra- dé- ri- dé- | ra et tra la | la~!""",
      en="""
        Then old Dame Mi- | chel said: “Have you | found my | cat? My |
        cat's not lost, you | say? Then tell me | where he's | at!” Old |
        Fa- ther Lus- tu- | cru then | an- swered with a | grin: “First |
        pay a fair re- | ward, I'll bring your | pus- sy | in!” Sing it to |
        tra la la | la, sing it to | tra la la | la, come, |
        sing it | tra- de- ri- de- | ra and tra la | la!""",
      it="""
        Chie- de poi Mi- | chel: «Il gat- to | do- ve | sta? Non |
        l'ho per- du- to | più? Tro- va- to~al- | lor sa- | rà!» Com- |
        pa- re Lus- tu- | cru ri- | spon- de~an- cor co- | sì: «Con |
        u- na ri- com- | pen- sa ve lo | ren- de- | rò!» Sul- l'a- ria |
        tra la la | la, sul- l'a- ria | tra la la | la, sul- |
        l'a- ria | tra- de- ri- de- | ra e tra la | la!""",
      lb="""
        An d'Ma- damm Mi- | chel, déi freet en | dunn di- | rekt: „Ass |
        si dann net ver- | luer, hutt Dir se | dann ent- | deckt?“ Den |
        No- per Lus- tu- | cru, dee | seet hir an d'Ge- | siicht: „Fir |
        d'éischt wëll ech e | Loun, soss kritt Dir | se nach | net!“ Sangt et op |
        tra la la | la, sangt et op | tra la la | la, jo, |
        sangt et | tra- de- ri- de- | ra an tra la | la!""",
      de="""
        Und Ma- dame Mi- | chel, die fragt ihn | dann so- | gleich: „Ist |
        sie denn nicht ver- | lor'n, dann habt Ihr | sie bei | Euch?“ Der |
        Nach- bar Lus- tu- | cru, der | sagt ihr ins Ge- | sicht: „Erst |
        zahlt mir ei- nen | Lohn, sonst kriegt Ihr | sie noch | nicht!“ Nach dem Lied |
        tra la la | la, nach dem Lied | tra la la | la, ja, |
        nach dem | tra- de- ri- de- | ra und tra la | la!""",
      zh="""
        米 歇 尔 大 | 妈 连 忙 开 | 口 问 | 道： 我 |
        的 猫 儿 没 | 丢， 是 你 把 | 它 找 | 到？ 邻 |
        居 吕 斯 蒂 | 克 吕 | 开 口 回 答 | 道： 先 |
        给 我 一 份 | 酬 劳， 再 把 | 猫 送 | 到！ 唱 起 来 |
        嗒 啦 啦 | 啦， 唱 起 来 | 嗒 啦 啦 | 啦， 唱 |
        起 来 | 嗒 嘚 哩 嘚 | 啦， 嗒 啦 啦 | 啦！""",
    ),
    dict(
      fr="""
        Et la mèr' Mi- | chel lui dit~: «~C'est | dé- ci- | dé, si |
        vous ren- dez mon | chat, vous au- rez | un bai- | ser.~» Mais |
        le pèr' Lus- tu- | cru, qui | n'en a pas vou- | lu, lui |
        dit~: «~Pour un la- | pin vo- tre chat | est ven- | du.~» Sur l'air du |
        tra la la | la, sur l'air du | tra la la | la, sur |
        l'air du | tra- dé- ri- dé- | ra et tra la | la~!""",
      en="""
        Then old Dame Mi- | chel said: “This is | what I'll | do: if |
        you give back my | cat, I'll give a | kiss to | you!” But |
        Fa- ther Lus- tu- | cru, who | did not want her | kiss, “Too |
        late! I sold your | cat as rab- bit, | dear- est | Miss!” Sing it to |
        tra la la | la, sing it to | tra la la | la, come, |
        sing it | tra- de- ri- de- | ra and tra la | la!""",
      it="""
        Di- ce~al- lor Mi- | chel: «Va be- ne, | si fa- | rà: se |
        tor- na qui~il gat- | tin, un ba- cio | vi da- | rò!» Com- |
        pa- re Lus- tu- | cru, che | ba- ci non ne | vuol, le |
        di- ce:~«Il gat- to,~ahi- | mè, per le- pre | lo ven- | dei!» Sul- l'a- ria |
        tra la la | la, sul- l'a- ria | tra la la | la, sul- |
        l'a- ria | tra- de- ri- de- | ra e tra la | la!""",
      lb="""
        An d'Ma- damm Mi- | chel seet: „Gutt, ech | so- en | Iech: Bréngt |
        Dir meng Kaz ze- | réck, da kritt Dir | gläich eng | Bees!“ Mee |
        No- per Lus- tu- | cru, dee | wëll déi Bees guer | net, hie |
        seet: „Är Kaz ass | fort, als Hues ass | si ver- | kaaft!“ Sangt et op |
        tra la la | la, sangt et op | tra la la | la, jo, |
        sangt et | tra- de- ri- de- | ra an tra la | la!""",
      de="""
        Und Ma- dame Mi- | chel sagt: „Gut, ich | sag' es | Euch: Bringt |
        Ihr die Katz' zu- | rück, gibt's ei- nen | Kuss so- | gleich.“ Doch |
        Nach- bar Lus- tu- | cru, der | will den Kuss gar | nicht, er |
        sagt: „Die Katz' ist | fort, als Ha- se | längst ver- | kauft!“ Nach dem Lied |
        tra la la | la, nach dem Lied | tra la la | la, ja, |
        nach dem | tra- de- ri- de- | ra und tra la | la!""",
      zh="""
        米 歇 尔 大 | 妈 说： 那 就 | 这 样 | 好， 只 |
        要 你 还 我 | 猫， 亲 你 一 | 下 可 | 好？ 邻 |
        居 吕 斯 蒂 | 克 吕 | 一 点 也 不 | 要， 他 |
        说： 你 的 猫 | 当 作 兔 子 | 卖 掉 | 了！ 唱 起 来 |
        嗒 啦 啦 | 啦， 唱 起 来 | 嗒 啦 啦 | 啦， 唱 |
        起 来 | 嗒 嘚 哩 嘚 | 啦， 嗒 啦 啦 | 啦！""",
    ),
  ],
  niveaux={
    # La main gauche roule, toujours sous le chant
    8: dict(doigts=DOIGTS,
      md=r"""
        c'8.\mf c'16 c'8 c' | c'8 g c' d' | e'4 d' | c'4. c'8 |
        b8. a16 b8 c' | d'8 e' d' c' | b4 a | g4. g8\p |
        d'8-. d'-. d'-. e'-. | f'4. f'8 | e'8 c' g' e' | d'4. d'8 |
        f'8-. f'-. f'-. f'-. | e'8 g' e' c' | d'4 g' | c'8 c'\f c' b |
        a4 a8. a16 | a8 b c' d' | g4 g8. g16 | g4. g8 |
        c'4 e' | g'8 f' e' d' | c'8 g'-. g'-. g'-. | c'2""",
      mg=r"""
        c8 g e g | c8 e c e | c8 g b, g | c8 g e g |
        g,8 d b, d | g,8 d b, d | g,8 d fis, d | g,8 d b, d |
        b,8 g f g | b,8 g f g | c8 g e g | b,8 g d g |
        b,8 g f g | c8 g e g | b,8 g f g | c8 g e g |
        f,8 c a, c | f,8 c a, c | c8 e g, e | g,8 d f d |
        c8 g e g | b,8 g f g | c8 g b, g | c8 g <c e g>4"""),
    # Le chant une octave plus haut, doublé en tierces et en sixtes, sur de grands arpèges
    9: dict(pedale=True,
      md=r"""
        <e' c''>8.\mf c''16 <e' c''>8 c'' | <e' c''>8 g' <e' c''> d'' | <g' e''>4 <f' d''> | <e' c''>4. c''8 |
        <d' b'>8. a'16 <d' b'>8 c'' | <b' d''>8 e'' <b' d''> c'' | <d' g' b'>4 <c' fis' a'> | <b d' g'>4. g'8\p |
        <b' d''>8 d'' <b' d''> e'' | <b' d'' f''>4. f''8 | <c'' e''>8 c'' <e'' g''> e'' | <b' d''>4. d''8 |
        <d'' f''>8 f'' <d'' f''> f'' | <c'' e''>8 g'' <c'' e''> c'' | <f' d''>4 <b' g''> | <e' c''>8 c''\f <e' c''> b' |
        <c' f' a'>4 <f' a'>8. a'16 | <f' a'>8 b' <a' c''> d'' | <c' e' g'>4 <e' g'>8. g'16 | <b f' g'>4. g'8 |
        <e' g' c''>4 <g' c'' e''> | <b' g''>8 f'' <g' e''> d'' | <e' c''>8 g'' <b' g''> g'' | <e' g' c''>2""",
      mg=r"""
        c,8 g, e g | c,8 g, e g | c,8 g, g,, d | c,8 g, e g |
        g,,8 d, b, d | g,,8 d, b, d | g,,8 d d, c | g,,8 d, b, d |
        g,,8 d, b, f | g,8 d f b | c,8 g, e g | g,,8 d, b, d |
        g,,8 d, b, f | c,8 g, e g | g,,8 d, b, f | c,8 g, e g |
        f,,8 c, a, f | f,,8 c, a, f | c,8 g, e g | g,,8 d, b, f |
        c,8 g, e g | g,,8 d, b, f | c,8 g, g,, g, | c,8 g, c,4"""),
    # Concert : une fanfare, la mère Michel en accords sur une main gauche qui saute, le père Lustucru qui répond
    # à la basse, le refrain en octaves, et deux gammes qui dégringolent avant le dernier « tra la la »
    10: dict(tempo=92, intro=8, pedale=False,
      md=r"""
        <e' g' c''>4->\f <g' c'' e''>-> | g''16 a'' g'' f'' e'' f'' e'' d'' | <e' c''>8 <b' d'' g''>-. <b' d'' g''>-. <b' d'' g''>-. | <e' g' c''>4 r |
        <e' g' c''>8.\mf c''16 <e' g' c''>8 c'' | <e' c''>8 g' <e' c''> d'' | <g' c'' e''>4 <f' b' d''> | <e' g' c''>4. c''8 |
        <d' g' b'>8. a'16 <d' g' b'>8 c'' | <g' b' d''>8 e'' <g' b' d''> c'' | <d' g' b'>4 <d' fis' a'> | <b d' g'>4. g'8 |
        r8\p <b d' f'>-. r <b d' f'>-. | r8 <b d' f'>-. r <b d' f'>-. | r8 <c' e' g'>-. r <c' e' g'>-. | r8 <b d' g'>-. r <b d' g'>-. |
        r8 <b d' f'>-. r <b d' f'>-. | r8 <c' e' g'>-. r <c' e' g'>-. | r8 <b d' f'>-. r <b f' g'>-. | <e' g' c''>8 c''\f c'' b' |
        <a' c'' f'' a''>4 <a' a''>8. <a' a''>16 | <a' a''>8 <b' b''> <c'' c'''> <d'' d'''> | <g' c'' e'' g''>4 <g' g''>8. <g' g''>16 | <g' b' f'' g''>4. g'8 |
        <c' e' g' c''>4\ff <e' g' c'' e''> | <g' b' d'' g''>8 <f' f''> <e' e''> <d' d''> | <c' e' c''>8 <g' b' f'' g''>-. <g' b' f'' g''>-. <g' b' f'' g''>-. | <e' g' c''>4 c''16 e'' g'' c''' |
        e'''16 d''' c''' b'' a'' g'' f'' e'' | d''16 c'' b' a' g' f' e' d' | <e' c''>8 <b' d'' g''>-. <b' d'' g''>-. <b' d'' g''>-. | <c'' e'' g'' c'''>4-> r""",
      mg=r"""
        <c, c>4 <e, e> | <g,, g,>4 <g, d f> | <c g>8 <g,, g,>-. <g,, g,>-. <g,, g,>-. | <c, c>4 r |
        c,8 <e g c'> g,, <e g c'> | c,8 <e g c'> g,, <e g c'> | c,8 <e g c'> g,, <f g b> | c,8 <e g c'> g,, <e g c'> |
        g,,8 <d g b> d, <d g b> | g,,8 <d g b> d, <d g b> | g,,8 <d g b> d, <fis a c'> | g,16 a, b, c d e fis g |
        d8-. d-. d-. e-. | f4. f8 | e8 c g e | d4. d8 |
        f8-. f-. f-. f-. | e8 g e c | d4 g | c8 r r4 |
        f,,8 <f a c'> c, <f a c'> | f,,8 <f a c'> c, <f a c'> | c,8 <e g c'> g,, <e g c'> | g,,8 <f g b> d, <f g b> |
        <c, c>4 <e, e> | g,,8 <f g b> g, <f g b> | <c, c>8 <g,, g,>-. <g,, g,>-. <g,, g,>-. | <c, g, c>4 r |
        <c g c'>4 <f, f> | <g, d f>4 <g,, g,> | <c, c>8 <g,, g,>-. <g,, g,>-. <g,, g,>-. | <c, c>4-> r"""),
  },
)
