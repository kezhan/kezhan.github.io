# Nous n'irons plus au bois
# le refrain, le même après chaque couplet
_R = dict(
    fr="""En- trez dans la | dan- se, | voy- ez com- me~on | dan- se.
        Sau- tez, | dan- sez, | em- bras- sez qui | vous vou- drez.""",
    en="""Come and join the | dan- cing, | see how we are | dan- cing.
        Jump up, | dance round, | kiss who- ev- er | you like best.""",
    it="""En- tra nel- la | dan- za, | guar- da qui che | dan- za.
        Sal- ta, | dan- za, | e ba- cia chi | tu vor- rai.""",
    lb="""Kommt all mat eis | dan- zen, | kuckt wéi mir hei | dan- zen.
        Sprangt hei, | danzt hei, | an dréckt, wien dir | dré- cke wëllt.""",
    de="""Kommt he- rein zum | Tan- ze, | seht nur, wie wir | tan- zen.
        Springt nur, | tanzt nur, | und küsst, wen ihr | küs- sen wollt.""",
    zh="""快 来 一 起 | 跳 舞， | 看 我 们 在 | 跳 舞。
        跳 吧， | 舞 吧， | 亲 亲 你 喜 | 欢 的 人。""",
)


def _c(**k):
    return {l: t + '\n        ' + _R[l] for l, t in k.items()}


CHANSON = dict(
  titre="Nous n'irons plus au bois",
  dessin='🌳',
  origine='fr',
  mesure='2/4',
  tempo=95,  # noires par minute
  debut=12,  # niveau 1 : « Nous n'irons plus au bois, les lauriers sont coupés »
  melodie="""
    c'8 c'8 e'8 f'8 | g'4 c''4 | g'8. a'16 g'8 f'8 | e'4 d'4 |
    c'8 c'8 e'8 f'8 | g'4 c''4 | g'8. a'16 g'8 f'8 | e'4 d'4 |
    c'4 r4 | c'8. c'16 c'8 d'8 | c'4 g4 | c'8. c'16 c'8 d'8 |
    c'4 g4 | g'4 e'4 | g'4 e'4 | d'8. e'16 f'8 e'8 |
    d'8 g'8 c'4""",
  doigts="1 1 3 1 2 5 2 3 2 1 3 2 1 1 3 1 2 5 2 3 2 1 3 2 1 2 2 2 3 2 1 2 2 2 3 2 1 5 3 5 3 2 3 4 3 2 5 1",
  cinq_doigts="""
    c'8 c'8 e'8 f'8 | g'4 g'4 | g'8. g'16 g'8 f'8 | e'4 d'4 |
    c'8 c'8 e'8 f'8 | g'4 g'4 | g'8. g'16 g'8 f'8 | e'4 d'4 |
    c'4 r4 | c'8. c'16 c'8 d'8 | c'4 g'4 | c'8. c'16 c'8 d'8 |
    c'4 g'4 | g'4 e'4 | g'4 e'4 | d'8. e'16 f'8 e'8 |
    d'8 g'8 c'4""",
  accords="""
    C*2 | C*2 | G7*2 | C*1 G*1 | C*2 | C*2 | G7*2 | C*1 G7*1 |
    C*2 | C*2 | C*1 G*1 | C*2 | C*1 G*1 | C*2 | C*2 | G7*2 |
    G7*1 C*1""",
  paroles=dict(
    fr="""
        Nous n'i- rons plus | au bois, | les lau- riers sont | cou- pés,
        la bel- le que | voi- là | i- ra les ra- | mas- _ | ser.
        En- trez dans la | dan- se, | voy- ez com- me~on | dan- se.
        Sau- tez, | dan- sez, | em- bras- sez qui | vous vou- drez.""",
    en="""
        We'll to the woods | no more, | the lau- rels all | are cut,
        the pret- ty maid- | en here | will go and ga- | ther them | all.
        Come and join the | dan- cing, | see how we are | dan- cing.
        Jump up, | dance round, | kiss who- ev- er | you like best.""",
    it="""
        Nel bo- sco non | an- diam, | ta- glia- to~è già | l'al- lor,
        la bel- la che | sta qua | an- drà~a rac- co- | glier- lo | lei.
        En- tra nel- la | dan- za, | guar- da qui che | dan- za.
        Sal- ta, | dan- za, | e ba- cia chi | tu vor- rai.""",
    lb="""
        Zum Bësch gi mer | net méi, | de Lor- ber ass | scho fort,
        an dat schéint Meed- | chen hei | geet en e- lo | sam- me- | len.
        Kommt all mat eis | dan- zen, | kuckt wéi mir hei | dan- zen.
        Sprangt hei, | danzt hei, | an dréckt, wien dir | dré- cke wëllt.""",
    de="""
        Wir gehn nicht mehr | zum Wald, | der Lor- beer ist | ge- fällt,
        das schö- ne Mäd- | chen hier | geht hin und sam- | melt ihn | ein.
        Kommt he- rein zum | Tan- ze, | seht nur, wie wir | tan- zen.
        Springt nur, | tanzt nur, | und küsst, wen ihr | küs- sen wollt.""",
    zh="""
        不 再 去 那 | 树 林， | 月 桂 都 已 | 砍 尽。
        这 位 美 丽 | 姑 娘， | 她 会 去 把 | 它 拾 | 起。
        快 来 一 起 | 跳 舞， | 看 我 们 在 | 跳 舞。
        跳 吧， | 舞 吧， | 亲 亲 你 喜 | 欢 的 人。""",
  ),
  couplets=[
    _c(fr="""La bel- le que | voi- là, | la lais- s'rons- nous | dan- ser~?
        Mais les lau- riers | du bois, | les lais- s'rons- nous | fa- _ | ner~?""",
       en="""The pret- ty maid- | en here, | shall we let her | dance on?
        And lau- rels in | the wood, | shall we let them | all _ | fade?""",
       it="""La bel- la che | sta qua, | la la- sce- rem | dan- zar?
        E l'al- lo- ro | lag- giù, | lo la- sce- rem | sfio- _ | rir?""",
       lb="""Dat schéint Meed- chen, | dat hei, | loos- se mer et | dan- zen?
        An de Lor- ber | am Bësch, | soll deen e- lo | dré- che | ginn?""",
       de="""Das schö- ne Mäd- | chen hier, | soll es denn tan- | zen gehn?
        Der Lor- beer dort | im Wald, | soll er denn welk | und dürr | sein?""",
       zh="""这 位 美 丽 | 姑 娘， | 让 她 来 跳 | 舞 吗？
        林 中 那 些 | 月 桂， | 难 道 让 它 | 都 枯 | 萎？"""),
    _c(fr="""Non, cha- cu- ne~à | son tour | i- ra les ra- | mas- ser.
        Si la ci- ga- | le~y dort, | ne faut pas la | bles- _ | ser.""",
       en="""No, each one in | her turn | will ga- ther them | a- gain.
        If the ci- ca- | da sleeps, | we must do her | no _ | harm.""",
       it="""No, o- gnu- na | ver- rà | a co- glier- lo | per sé.
        Se la ci- ca- | la~è lì | che dor- me: non | far- le | mal.""",
       lb="""Nee, jidd- er- een | kënnt drun | a geet e sam- | me- len.
        Wann d'Zi- kad do | nach schléift, | dann dot hir jo | net _ | wéi.""",
       de="""Nein, je- de kommt | mal dran | und sam- melt ihn | dann ein.
        Schläft die Zi- ka- | de dort, | tut ihr bit- te | ja nicht | weh.""",
       zh="""不， 人 人 轮 | 流 去， | 把 月 桂 拾 | 起 来。
        如 果 蝉 在 | 睡 觉， | 千 万 不 要 | 伤 害 | 它。"""),
    _c(fr="""Le chant du ros- | si- gnol | la vien- dra ré- | veil- ler,
        et aus- si la | fau- vette | a- vec son doux | go- _ | sier.""",
       en="""The night- in- gale | will sing | and wake her with | his song,
        the war- bler too | will come, | sing- ing with her | gen- tle | voice.""",
       it="""L'u- si- gno- lo | can- tor | la sve- glie- rà | co- sì,
        poi la ca- pi- | ne- ra | con la vo- ce | tut- ta | d'or.""",
       lb="""D'Nuech- te- gall séngt | hiert Lidd | a mécht se nees | waak- reg,
        an och de klen- | ge Vull | mat der léi- wer | schéi- ner | Stëmm.""",
       de="""Der Sang der Nach- | ti- gall | weckt sie dann wie- | der auf,
        die Gras- mü- cke | da- zu | mit der zar- ten | Stim- me | auch.""",
       zh="""夜 莺 唱 起 | 歌 来， | 会 把 它 来 | 唤 醒，
        还 有 那 只 | 小 莺， | 歌 喉 甜 美 | 又 动 | 听。"""),
    _c(fr="""Et Jean- ne la | ber- gère | a- vec son blanc | pa- nier,
        al- lant cueil- lir | la fraise | et la fleur d'é- | glan- _ | tier.""",
       en="""And Joan the shep- | herd- ess | with bas- ket white | and neat
        goes pick- ing straw- | ber- ries | and wild ro- ses | from the | briar.""",
       it="""E Gian- na pa- | sto- ra | col bian- co suo | pa- nier
        le fra- go- le~a | cer- car | e del- le ro- | se~il bel | fior.""",
       lb="""D'Schéi- fe- rin Jeanne | kënnt och | mat hi- rem wäi- | sse Kuerf
        a pléckt Äerd- bier | fir eis, | Rou- se vun der | wël- ler | Heck.""",
       de="""Jo- han- na, Schä- | fe- rin, | mit ih- rem wei- | ßen Korb,
        sie pflückt die Erd- | beern ab, | Blü- ten auch vom | Ro- sen- | strauch.""",
       zh="""牧 羊 姑 娘 | 让 娜， | 提 着 白 色 | 篮 子，
        去 采 红 红 | 草 莓， | 还 有 野 蔷 | 薇 的 | 花。"""),
    _c(fr="""Ci- ga- le, ma | ci- gale, | al- lons, il faut | chan- ter,
        car les lau- riers | du bois | sont dé- jà re- | pous- _ | sés.""",
       en="""Ci- ca- da, sing | for me, | come on, now you | must sing,
        be- cause the lau- | rel trees | have al- rea- dy | grown a- | gain.""",
       it="""Ci- ca- la,~o ci- | ca- la, | an- dia- mo, su, | can- tiam,
        per- ché nel bo- | sco, sai, | già l'al- lo- ro | ri- spun- | tò.""",
       lb="""Zi- kad, o léif | Zi- kad, | komm, sang, e- lo | ass Zäit,
        well de Lor- ber | am Bësch | wiisst e- lo nees | frësch a | gréng.""",
       de="""Zi- ka- de, komm | he- raus, | nun sing, es ist | so weit,
        denn dort im Wald, | da wächst | Lor- beer wie- der | frisch und | grün.""",
       zh="""蝉 儿， 我 的 | 蝉 儿， | 来 吧， 该 歌 | 唱 了，
        因 为 林 中 | 月 桂， | 已 经 重 新 | 长 出 | 来。"""),
  ],
  niveaux={
    # La main gauche roule en croches
    8: dict(pedale=True,
      md=r"""
        c'8\mf c' e' f' | g'4 c'' | g'8. a'16 g'8 f' | e'4 d' |
        c'8 c' e' f' | g'4 c'' | g'8. a'16 g'8 f' | e'4 d' |
        c'4 r | c'8.\f c'16 c'8 d' | c'4 g | c'8.\p c'16 c'8 d' |
        c'4 g | g'4\mf e' | g'4 e' | d'8. e'16 f'8 e' |
        d'8 g' c'4""",
      mg=r"""
        c8 g e g | c8 g e g | b,8 g f g | c8 g b, g |
        c8 g e g | e8 g f a | d8 g f g | c8 g b, g |
        c8 e g c | c8 g e g | c8 e g, d | c8 g e g |
        c8 e g, d | c8 g e g | a,8 e c e | d8 a g, f |
        g,8 f <c e g>4"""),
    # Grands arpèges : le chant une octave plus haut, en tierces, sixtes et accords
    9: dict(pedale=True,
      md=r"""
        <e' c''>8\mf c'' <c'' e''> <d'' f''> | <e'' g''>4 <e'' g'' c'''> | <b' g''>8. a''16 <b' g''>8 <b' f''> | <g' c'' e''>4 <g' b' d''> |
        <e' c''>8 c'' <c'' e''> <d'' f''> | <e'' g''>4 <e'' g'' c'''> | <b' g''>8. a''16 <b' g''>8 <b' f''> | <g' c'' e''>4 <f' b' d''> |
        <e' g' c''>4 r | <e' c''>8.\f c''16 <e' c''>8 <f' d''> | <e' g' c''>4 <b d' g'> | <e' c''>8.\p c''16 <e' c''>8 <f' d''> |
        <f' a' c''>4 <b d' g'> | <c'' e'' g''>4\mf <g' c'' e''> | <c'' e'' g''>4 <a' c'' e''> | <f' d''>8. e''16 <b' f''>8 e'' |
        <f' b' d''>8 <b' g''> <e' g' c''>4""",
      mg=r"""
        c,8 g, e g | c,8 g, e c' | g,,8 d, b, f | c,8 g, g,, d, |
        c,8 g, e g | a,,8 e, c e | g,,8 d, b, f | c,8 g, g,, f, |
        c,8 g, c4 | c,8 g, e g | c,8 g, g,, d, | a,,8 e, c e |
        f,,8 c, g,, d, | c,8 g, e g | a,,8 e, c e | d,8 a, g,, d, |
        g,,8 d, <c, g, c>4"""),
    # Concert : une petite ouverture, le couplet en accords puis orné sur une main gauche qui court,
    # le refrain en écho fort puis doux, et après la fin le chant revient à la basse avant la fanfare
    10: dict(tempo=95, intro=8, pedale=True,
      md=r"""
        <e'' g''>4\mf <c'' e''> | <e'' g''>4 <c'' e''> | d''8. e''16 f''8 e'' | d''8 b' g'4 |
        c''8\f c'' <c'' e''> <d'' f''> | <c'' e'' g''>4 <e'' g'' c'''> | <b' d'' g''>8. a''16 <b' g''>8 <b' f''> | <g' c'' e''>4 <g' b' d''> |
        c''16\p b' c'' d'' e''8 f'' | g''8 e''16 g'' c'''4 | g''8.( a''16 g''8 f'') | e''8 c''16 e'' d''8 b'16 g' |
        <e' g' c''>4 r | <e' g' c''>8.\f <e' g' c''>16 <e' g' c''>8 <f' b' d''> | <e' g' c''>4 <b d' g'> | <e'' g'' c'''>8.\p <e'' g'' c'''>16 <e'' g'' c'''>8 <f'' b'' d'''> |
        <e'' g'' c'''>4 <b' d'' g''> | <g' c'' g''>4\f-> <e' g' e''>-> | <g' c'' g''>4-> <e' a' c'' e''>-> | <f' d''>8. e''16 <b' f''>8 e'' |
        <f' b' d''>8 <b' d'' g''> <e' g' c''>4 |
        r8\p <e' g' c''> r <e' g' c''> | r8 <e' g' c''> r <e' g' c''> | r8 <d' f' b'> r <d' f' b'> | r8 <c' e' g'> r <b d' g'> |
        c''16\< d'' e'' f'' g'' a'' b'' c'''\! | <e'' g'' c'''>4\f <d'' f'' b''> | <e'' g'' c'''>8 g''16 e'' c''8 g'16 e' | <c' e' g' c''>2""",
      mg=r"""
        c8 g e g | c8 g e g | f,8 d g, f | g,8 b, d g |
        c8 <g c' e'> g, <g c' e'> | c8 <g c' e'> e <g c' e'> | d8 <g b f'> g, <g b f'> | c8 <g c' e'> g, <g b d'> |
        c16 g e g c g e g | e16 c' g c' f c' a c' | d16 b g b d b f b | c16 g e g g, f d f |
        c8 g, c,4 | <c, c>4 <e, e>8 <g, g> | <c, c>4 <g,, g,> | c8 g e g |
        c8 g g, g | <c, c>8 <e g c'> <c, c> <e g c'> | <e, e>8 <g c'> <a,, a,> <e a c'> | <f, f>4 <g, g> |
        <g,, g,>4 <c, c> |
        c8 c e f | g4 c' | g8. a16 g8 f | e4 d |
        c,8 g, e g | <g, g>4 <g,, g,> | <c, c>4 r | <c,, c,>2"""),
  },
)
