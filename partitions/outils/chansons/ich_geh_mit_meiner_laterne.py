# Ich geh' mit meiner Laterne
# Chaque couplet reprend les deux mêmes premiers vers ; seul le vers d'avant « rabimmel » change (il est chanté deux fois).
_DEBUT = dict(
  fr="""Je | vais a- vec ma lan- | ter- ne, et | ma lan- ter- ne~est a- vec | moi.
        Là- | haut bril- lent les é- | toi- les, et | nous bril- lons i- ci- | bas.""",
  en="""I | walk with my lit- tle | lan- tern, my | lan- tern goes walk- ing with | me.
        The | stars shine bright up a- | bove us, and | we shine down here be- | low.""",
  it="""Io | va- do con la lan- | ter- na, la | mia lan- ter- na vien con | me.
        Las- | sù ri- splen- don le | stel- le, quag- | giù ri- splen- dia- mo | noi.""",
  lb="""Ech | gi mat men- ger Lan- | tär, a meng | klen- zeg Lan- tär geet mat | mir.
        Do | uew- e liich- ten all | Stä- ren, an | ën- nen do liich- te | mir.""",
  de="""Ich | geh mit mei- ner La- | ter- ne und | mei- ne La- ter- ne mit | mir.
        Dort | o- ben leuch- ten die | Ster- ne und | un- ten, da leuch- ten | wir.""",
  zh="""我 | 提 着 小 小 的 | 灯 笼， 我 | 的 灯 笼 也 陪 着 | 我。
        天 | 上 星 星 亮 晶 | 晶 啊， 地 | 上 我 们 也 发 | 光。""",
)
_FIN = dict(fr="bim- mel, ra- bam- mel, ra- | boum.", en="bim- mel, ra- bam- mel, ra- | boom.", it="bim- mel, ra- bam- mel, ra- | bum.",
            lb="bim- mel, ra- bam- mel, ra- | bum.", de="bim- mel, ra- bam- mel, ra- | bum.", zh="叮 铃， 啦 当 啷， 啦 | 咚！")
# le vers qui change, couplet par couplet : une levée, quatre syllabes, trois syllabes, puis « ra- »
_VERS = [
  dict(fr="Lan- | ter- ne, luis, ne | t'é- teins pas, ra- |", en="My | lan- tern light, don't | you go out, ra- |", it="Lan- | ter- na mia, non | ti spe- gner, ra- |",
       lb="Lan- | tä- re- liicht, gank | mir net aus, ra- |", de="La- | ter- nen- licht, ver- | lösch mir nicht, ra- |", zh="灯 | 笼 的 光， 别 | 熄 灭 呀， 啦 |"),
  dict(fr="Que | c'est jo- li quand | cha- cun chante, ra- |", en="How | sweet it rings when | we all sing, ra- |", it="Che | bel can- tar, se | can- ta~o- gnun, ra- |",
       lb="Wéi | schéin dat kléngt, wann | al- les séngt, ra- |", de="Wie | schön das klingt, wenn | je- der singt, ra- |", zh="多 | 么 好 听， 大 | 家 歌 唱， 啦 |"),
  dict(fr="Mil- | le lu- mières pour | saint Mar- tin, ra- |", en="A | sea of light for | Mar- tin's night, ra- |", it="Un | mar di lu- ci | per Mar- tin, ra- |",
       lb="E | Liich- ter- mier fir | Sankt Mar- tin, ra- |", de="Ein | Lich- ter- meer zu | Mar- tins Ehr, ra- |", zh="一 | 片 灯 海， 敬 | 圣 马 丁， 啦 |"),
  dict(fr="Saint | Mar- tin est là, | tout de- vant, ra- |", en="The | Mar- tin man, he | leads the way, ra- |", it="San | Mar- tin va, ci | gui- da lui, ra- |",
       lb="De | Mar- tins- mann, dee | geet vi- run, ra- |", de="Der | Mar- tins- mann, der | zieht vor- an, ra- |", zh="马 | 丁 爷 爷， 走 | 在 前 面， 啦 |"),
  dict(fr="Un | bon gâ- teau sent | bon dans l'air, ra- |", en="The | smell of cake is | in the air, ra- |", it="Pro- | fu- mo c'è di | tor- ta qui, ra- |",
       lb="E | Kuch- en- doft läit | an der Loft, ra- |", de="Ein | Ku- chen- duft liegt | in der Luft, ra- |", zh="蛋 | 糕 香 味， 飘 | 在 空 中， 啦 |"),
  dict(fr="Mon | feu s'é- teint, je | ren- tre~en- fin, ra- |", en="My | light is out, I'm | go- ing home, ra- |", it="La | lu- ce~è spen- ta, | va- do via, ra- |",
       lb="Mäi | Liicht ass aus, ech | ginn nees heem, ra- |", de="Mein | Licht ist aus, ich | geh nach Haus, ra- |", zh="灯 | 儿 灭 了， 我 | 要 回 家， 啦 |"),
]


def _couplet(i):
    return {l: '%s\n%s %s\n%s %s' % (_DEBUT[l], _VERS[i][l], _FIN[l], _VERS[i][l], _FIN[l]) for l in _DEBUT}


CHANSON = dict(
  titre="Ich geh' mit meiner Laterne",
  dessin='🏮',
  origine='de',
  mesure='6/8',
  levee=0.5,  # en noires
  tempo=110,  # noires par minute
  debut=16,  # niveau 1 : la première phrase, jusqu'à « mit mir »
  melodie="""
    g8 | c'4 c'8 e'8 c'8 e'8 | g'4. e'4 c'8 | d'8 d'8 d'8 d'8 e'8 d'8 |
    c'4. r4 g8 | c'4 c'8 e'8 c'8 e'8 | g'4. e'4 c'8 | d'4 d'8 d'8 e'8 d'8 |
    c'4. r4 e'8 | g'4 e'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'8 d'8 d'8 d'8 e'8 d'8 |
    c'4. r4 e'8 | g'4 e'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'8 d'8 d'8 d'8 e'8 d'8 |
    c'4. r4.""",
  doigts="""1 1 1 3 1 3 5 3 1 2 2 2 2 3 2 1  1 1 1 3 1 3 5 3 1 2 2 2 3 2 1
    3 5 3 1 3 5 3 1 1 2 2 2 2 3 2 1  3 5 3 1 3 5 3 1 1 2 2 2 2 3 2 1""",
  cinq_doigts="""
    c'8 | c'4 c'8 e'8 c'8 e'8 | g'4. e'4 c'8 | d'8 d'8 d'8 d'8 e'8 d'8 |
    c'4. r4 c'8 | c'4 c'8 e'8 c'8 e'8 | g'4. e'4 c'8 | d'4 d'8 d'8 e'8 d'8 |
    c'4. r4 e'8 | g'4 e'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'8 d'8 d'8 d'8 e'8 d'8 |
    c'4. r4 e'8 | g'4 e'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'8 d'8 d'8 d'8 e'8 d'8 |
    c'4. r4.""",
  accords="""
    N*0.5 | C*3 | C*3 | G7*3 | C*1.5 N*1.5 | C*3 | C*3 | G7*3 |
    C*3 | C*3 | C*1.5 F*1.5 | G7*3 | C*3 | C*3 | C*1.5 F*1.5 | G7*3 |
    C*3""",
  paroles=_couplet(0),
  couplets=[_couplet(i) for i in range(1, 6)],
  niveaux={
    # La main gauche roule : accords brisés, un par temps
    8: dict(pedale=True,
      md=r"""
        g8\mf | c'4 c'8 e'8 c'8 e'8 | g'4. e'4 c'8 | d'8 d'8 d'8 d'8 e'8 d'8 |
        c'4. r4 g8 | c'4 c'8 e'8 c'8 e'8 | g'4. e'4 c'8 | d'4 d'8 d'8 e'8 d'8 |
        c'4. r4 e'8\f | g'4 e'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'8 d'8 d'8 d'8 e'8 d'8 |
        c'4. r4 e'8\p | g'4 e'8 c'4 e'8 | g'4 e'8 c'4 c'8 | d'8 d'8 d'8 d'8 e'8 d'8 |
        c'4. r4 r8""",
      mg=r"""
        r8 | c8 e g c e g | c8 e g c e g | b,8 f g b, f g |
        c8 e g c4 r8 | c8 e g c e g | c8 e g c e g | b,8 f g b, f g |
        c8 e g c4 r8 | c8 e g c e g | c8 e g c f a | b,8 f g b, f g |
        c8 e g c4 r8 | c8 e g c e g | c8 e g c f a | b,8 f g b, f g |
        c8 e g <c e g>4 r8"""),
    # Grands arpèges : le chant une octave plus haut, doublé en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        g'8\mf | <e' c''>4 c''8 <g' e''>8 c''8 <g' e''>8 | <c'' e'' g''>4. <c'' e''>4 c''8 | <f' d''>8 <f' d''> <f' d''> <f' d''> <g' e''> <f' d''> |
        <e' c''>4. r4 g'8 | <e' c''>4 c''8 <g' e''>8 c''8 <g' e''>8 | <c'' e'' g''>4. <c'' e''>4 c''8 | <f' d''>4 <f' d''>8 <f' d''> <g' e''> <f' d''> |
        <e' c''>4. r4 e''8\f | <c'' e'' g''>4 e''8 <g' c''>4 e''8 | <c'' e'' g''>4 e''8 <a' c''>4 c''8 | <f' d''>8 <f' d''> <f' d''> <f' d''> <g' e''> <f' d''> |
        <e' c''>4. r4 e''8\p | <c'' e'' g''>4 e''8 <g' c''>4 e''8 | <c'' e'' g''>4 e''8 <a' c''>4 c''8 | <f' d''>8 <f' d''> <f' d''> <f' d''> <g' e''> <f' d''> |
        <e' g' c''>4. r4 r8""",
      mg=r"""
        r8 | c,8 g, e g e g, | c,8 g, e g e g, | g,,8 d, b, f b, d, |
        c,8 g, e g4. | c,8 g, e g e g, | c,8 g, e g e g, | g,,8 d, b, f b, d, |
        c,8 g, e g4. | c,8 g, e g e g, | c,8 g, e f,8 c a | g,,8 d, b, f b, d, |
        c,8 g, e g4. | c,8 g, e g e g, | c,8 g, e f,8 c a | g,,8 d, b, f b, d, |
        c,8 g, c <e g c'>4 r8"""),
    # Concert : cloches du soir, le thème en accords, les étoiles tout en haut comme une boîte à musique,
    # le refrain à pleines mains puis en dentelle, et la lumière qui s'éteint
    10: dict(tempo=110, intro=6, pedale=True,
      md=r"""
        r8 | g''4\p e''8 c''4 e''8 | g''4 d''8 b'4 g'8\mf |
        <e' g' c''>4 c''8 <g' c'' e''>8 c''8 e''8 | <c'' e'' g''>4. <g' c'' e''>4 c''8 | <f' b' d''>8 d'' d'' <f' b' d''>8 e'' d'' |
        <e' g' c''>4. r4 g''8\p | \ottava #1 c'''4 c'''8 e'''8 c'''8 e'''8 | g'''4. e'''4 c'''8 | d'''4 d'''8 d'''8 e'''8 d'''8 |
        c'''4. \ottava #0 r4 e''8\f | <g' c'' e'' g''>4 <e' e''>8 <e' g' c''>4 <e' e''>8 | <g' c'' e'' g''>4 <e' e''>8 <f' a' c''>4 <c' c''>8 | <d' f' b' d''>8 <d' d''> <d' d''> <d' f' b' d''>8 <e' e''> <d' d''> |
        <e' g' c''>4. r4 e''8\mp | g''16 c'' e'' g'' e''8 c''16 e'' g' c'' e''8 | g''16 c'' e'' g'' e''8 c''16 a' f' a' c''8 | <b' d''>8-.\< <b' d''>-. <b' d''>-. <b' d''>-. <c'' e''>-. <b' d''>-.\! |
        <e' g' c''>4.\mf r4 r8 | <f' d''>8\p <f' d''> <f' d''> <f' d''> <g' e''> <f' d''> | <e' g' c''>4. g''4\pp e''8 | <e'' g'' c'''>2.""",
      mg=r"""
        r8 | <c g>2. | <g, f>2~ <g, f>8 r8 |
        c,16 g, c e g e c,16 g, c e g e | c,16 g, c e g e c,16 g, c e g e | g,,16 d, g, b, f b, g,,16 d, g, b, f b, |
        c,16 g, c e g e c4 r8 | \clef treble c'8 <e' g'> <e' g'> c'8 <e' g'> <e' g'> | c'8 <e' g'> <e' g'> c'8 <e' g'> <e' g'> | b8 <f' g'> <f' g'> b8 <f' g'> <f' g'> |
        c'8 <e' g'> <e' g'> <c' e' g'>4 \clef bass r8 | <c, c>4 <e g c'>8 <g,, g,>4 <e g c'>8 | <c, c>4 <e g c'>8 <f,, f,>4 <f a>8 | <g,, g,>4 <f g b>8 <g,, g,>4 <f g b>8 |
        <c, c>4. <g,, g,>4. | c8 g e' c8 g e' | c8 g e' f,8 c a | g,8 d f g,8 d f |
        c,8 g, e c'4 r8 | <g,, g,>2. | <c, c>2. | <c,, c,>2."""),
  },
)
