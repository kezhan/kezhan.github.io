# Compère Guilleri
# le refrain est le même à chaque couplet : R[langue] se colle après les deux vers
R = dict(
  fr="Ca- ra- bi, | Ti- ti, | Ca- ra- bi, | To- to, | Ca- ra- bo, | Com- pè- re Guil- le- ri. | Te lai- ras- tu, | te lai- ras- tu, | te lai- ras- tu mou- _ rir~?",
  en="Ca- ra- bi, | Ti- ti, | Ca- ra- bi, | To- to, | Ca- ra- bo, | old com- rade Guil- le- ri. | Oh will you let, | oh will you let, | oh will you let your- self die?",
  it="Ca- ra- bì, | Ti- ti, | Ca- ra- bì, | To- to, | Ca- ra- bò, | com- pa- re Guil- le- ri. | Ti la- sce- rai, | ti la- sce- rai, | ti la- sce- rai mo- _ rir~?",
  lb="Ca- ra- bi, | Ti- ti, | Ca- ra- bi, | To- to, | Ca- ra- bo, | mäi léi- we Guil- le- ri. | Gëss du dech op, | gëss du dech op, | gëss du dech op a _ stierfs~?",
  de="Ca- ra- bi, | Ti- ti, | Ca- ra- bi, | To- to, | Ca- ra- bo, | Ge- vat- ter Guil- le- ri. | Gibst du dich auf, | gibst du dich auf, | gibst du dich auf und _ stirbst~?",
  zh="卡 拉 比， | 滴 滴， | 卡 拉 比， | 嘟 嘟， | 卡 拉 波， | 老 伙 计 吉 耶 里。 | 你 就 这 样， | 你 就 这 样， | 你 就 这 样 等 死 吗？",
)
C = dict(fr="Ca- ra- bi~;", en="Ca- ra- bi;", it="Ca- ra- bì;", lb="Ca- ra- bi;", de="Ca- ra- bi;", zh="卡 拉 比。")


def couplet(**vers):
    """deux vers par langue, séparés par « / » : le refrain s'ajoute tout seul"""
    out = {}
    for l, t in vers.items():
        a, b = t.split('/')
        out[l] = a + ' | ' + C[l] + ' | ' + b + ' | ' + R[l]
    return out


CHANSON = dict(
  titre='Compère Guilleri',
  dessin='🏹',
  origine='fr',
  mesure='2/4',
  levee=0.5,  # en noires
  tempo=72,  # noires par minute
  debut=16,  # niveau 1 : jusqu'au premier « Carabi »
  melodie="""
    g8 | c'8 c'8 c'8 e'8 | c'4 c'8 g8 | c'8 c'8 c'8 e'8 |
    c'8 c'16 c'16 c'8 c'8 | g'8 g'8 g'8 g'8 | a'4 f'8 f'8 | f'8 f'8 f'8 a'8 |
    a'8 g'16 f'16 e'8 g'8 | g'8 f'16 e'16 d'8 f'8 | f'8 e'16 d'16 c'8 e'8 | d'16 c'16 b16 a16 g4 |
    r8. c'16 c'8 c'8 | d'8. d'16 d'8 d'8 | e'8. c'16 e'8 g'8 | f'4 e'8 d'8 |
    c'4. r8""",
  doigts="1 3 . . 5 3 . 1 3 . . 5 3 . . . 1 4 . . . 5 3 . . . . 5 5 4 3 2 4 5 4 3 2 4 5 4 3 2 4 5 4 3 2 1 1 . . 2 . . . 3 1 3 5 4 3 2 1",
  cinq_doigts="""
    c'8 | c'8 c'8 c'8 e'8 | c'4 c'8 c'8 | c'8 c'8 c'8 e'8 |
    c'8 c'16 c'16 c'8 c'8 | g'8 g'8 g'8 g'8 | g'4 f'8 f'8 | f'8 f'8 f'8 g'8 |
    g'8 g'16 f'16 e'8 g'8 | g'8 f'16 e'16 d'8 f'8 | f'8 e'16 d'16 c'8 e'8 | d'16 c'16 d'16 c'16 c'4 |
    r8. c'16 c'8 c'8 | d'8. d'16 d'8 d'8 | e'8. c'16 e'8 g'8 | f'4 e'8 d'8 |
    c'4. r8""",
  accords="""
    N*0.5 | C*2 | C*2 | C*2 | C*2 | C*2 | F*2 | F*2 |
    F*1 C*1 | C*1 G7*1 | G7*1 C*1 | G7*2 | C*2 | G7*2 | C*2 | F*1 G7*1 |
    C*2""",
  paroles=couplet(
    fr="Il é- tait un p'tit hom- me | qui s'ap- p'lait Guil- le- ri, / Il s'en fut à la chas- se, | à la chasse aux per- drix,",
    en="There was a lit- tle fel- low | whose name was Guil- le- ri, / He went one day a- hun- ting, | a- hun- ting par- tridge, he,",
    it="Vi- ve- va un o- mi- no | chia- ma- to Guil- le- ri, / An- dò~a cac- ciar per- ni- ci, | a cac- cia tut- to~il dì,",
    lb="Et war e- mol e Männ- chen, | säin Numm war Guil- le- ri, / Et goung e- raus ze jo- en | no Feld- hén- ger am Gras,",
    de="Es war ein klei- nes Männ- chen, | das hieß Herr Guil- le- ri, / es ging hin- aus zum Ja- gen, | zur Reb- huhn- jagd im Feld,",
    zh="从 前 有 个 小 个 子， | 名 字 叫 吉 耶 里， / 有 一 天 他 去 打 猎， | 要 去 打 小 山 鹑，",
  ),
  # la suite de l'histoire, deux vers par couplet (la chanson d'origine reprend chaque fois le vers d'avant)
  couplets=[
    couplet(
      fr="Il mon- ta sur un ar- bre | pour voir ses chiens cou- ri, / La bran- che vint à rom- pre, | et Guil- le- ri tom- bit,",
      en="He climbed in- to a tree- top | to watch his hounds run by, / the branch be- gan to crack- le, | and down fell Guil- le- ri,",
      it="Sa- lì so- pra~u- na pian- ta | per ve- de- re~i suoi can, / il ra- mo~al- lor si rup- pe | e Guil- le- ri ca- scò,",
      lb="Et klëmmt do op e Beem- chen | a kuckt den Hënn do no, / op ee- mol brécht den Aascht do | a Guil- le- ri fält rof,",
      de="Es klet- tert' auf ein Bäum- chen, | die Hun- de lau- fen sehn, / der Ast, der brach in Stü- cke, | und Guil- le- ri fiel hin,",
      zh="他 爬 到 一 棵 树 上， | 看 猎 狗 往 哪 跑， / 忽 然 树 枝 断 掉 了， | 吉 耶 里 摔 下 来，"),
    couplet(
      fr="Il se cas- sa la jam- be, | et le bras se dé- mit, / Les da- mes de l'hô- pi- tal | sont ar- ri- vées au bruit,",
      en="He broke his leg in fal- ling, | his arm came out of joint, / the hos- pi- tal's good la- dies | came run- ning at the noise,",
      it="Si rup- pe u- na gam- ba | e~un brac- cio si slo- gò, / le da- me del- l'o- spi- zio | ac- cor- se- ro~al fra- gor,",
      lb="Et brécht sech do e Been- chen, | den Aarm ass och ver- renkt, / Aus dem Spi- dol déi Dam- men | déi la- fe séi- er bäi,",
      de="Es brach sich da ein Bein- chen, | den Arm ver- renkt' es sich, / die Da- men aus dem Spi- tal, | die ka- men bei dem Lärm,",
      zh="他 摔 断 了 一 条 腿， | 胳 膊 也 脱 了 臼， / 医 院 里 的 太 太 们 | 听 见 响 声 赶 来，"),
    couplet(
      fr="L'une ap- por- te~un em- plâ- tre, | l'au- tre de la char- pie, / On lui ban- da la jam- be, | et le bras lui re- mit,",
      en="One brought a- long a plas- ter, | one brought some lint to bind, / they ban- daged up his leg then, | and set his arm a- right,",
      it="Chi por- ta un ce- rot- to, | chi ben- de por- ta lì, / gli fa- scia- ron la gam- ba | e~a po- sto~il brac- cio fu,",
      lb="Déi eng, déi bréngt eng Ploosch- ter, | déi an- er bréngt Ver- band, / si maa- chen him säi Been fest, | den Aarm gëtt och ge- riicht,",
      de="Die ei- ne brach- te Pflas- ter, | die and- re Lein- wand her, / man hat das Bein ver- bun- den, | den Arm auch ein- ge- renkt,",
      zh="一 位 拿 来 了 膏 药， | 一 位 拿 来 纱 布， / 大 家 给 他 包 好 腿， | 把 胳 膊 也 接 好，"),
    couplet(
      fr="Pour re- mer- cier ces da- mes, | Guil- l'ri les em- bras- sit, / Ça prouv' que par les fem- mes | l'hom- me~est tou- jours gué- ri,",
      en="To thank those kind- ly la- dies, | he kissed them one by one, / which proves that by the wo- men | a man is al- ways cured,",
      it="Per rin- gra- ziar le da- me | a tut- te~un ba- cio diè, / co- sì si sa: le don- ne | l'uom san- no ri- sa- nar,",
      lb="Als Mer- ci fir déi Dam- men | kritt jid- der- eng eng Bees, / Dat weist: et sinn déi Fra- en, | déi maa- chen d'Män- ner heel,",
      de="Zum Dank hat es die Da- men | ge- küsst der Rei- he nach, / das zeigt: es wird durch Frau- en | der Mann stets wie- der heil,",
      zh="为 了 感 谢 太 太 们， | 他 一 个 个 亲 吻， / 这 就 说 明 有 女 人， | 男 人 病 总 能 好，"),
  ],
  niveaux={
    5: dict(mg="r8 | <c g>2 | <c g>4. r8 | <c g>2 | <c g>2 | <c g>2 | <f c'>2 | <f c'>2 | <f c'>4 <c g>4 | <c g>4 <g, d>4 | <g, d>4 <c g>4 | <g, d>2 | <c g>2 | <g, d>2 | <c g>2 | <f, c>4 <g, d>4 | <c g>2"),
    6: dict(mg="r8 | <c e g>2 | <c e g>4. r8 | <c e g>2 | <c e g>2 | <c e g>2 | <c f a>2 | <c f a>2 | <c f a>4 <c e g>4 | <c e g>4 <b, f g>4 | <b, f g>4 <c e g>4 | <b, d f>2 | <c e g>2 | <b, f g>2 | <c e g>2 | <c f a>4 <b, f g>4 | <c e g>2"),
    # boum-tchac : la basse, puis l'accord
    7: dict(mg="r8 | c4 <e g>4 | c4 <e g>8 r8 | c4 <e g>4 | c4 <e g>4 | c4 <e g>4 | f,4 <c f a>4 | f,4 <c f a>4 | f,4 <c e g>4 | c4 <b, f g>4 | g,4 <c e g>4 | g,4 <b, d f>4 | c4 <e g>4 | g,4 <b, f g>4 | c4 <e g>4 | f,4 <b, f g>4 | c4 <e g>4"),
    # la main gauche roule, le chant monte d'une octave
    8: dict(tempo=72, pedale=True,
      md=r"""
        g'8\mf | c''8 c'' c'' e'' | c''4 c''8 g' | c''8 c'' c'' e'' |
        c''8 c''16 c'' c''8 c'' | g''8 g'' g'' g'' | a''4 f''8 f'' | f''8 f'' f'' a'' |
        a''8 g''16 f'' e''8 g'' | g''8 f''16 e'' d''8 f'' | f''8 e''16 d'' c''8 e'' | d''16 c'' b' a' g'4 |
        r8. c''16\p c''8 c'' | d''8.\< d''16 d''8 d'' | e''8. c''16 e''8 g''\! | f''4\f e''8 d'' |
        c''4. r8""",
      mg=r"""
        r8 | c8 g e g | c8 g e g | c8 g e g |
        c8 g e g | c8 g e g | c8 a f a | c8 a f a |
        c8 a c g | c8 g b, g | b,8 g c g | b,8 g d g |
        c8 g e g | b,8 g f g | c8 g e g | c8 a b, g |
        <c e g>4. r8"""),
    # le chant doublé à droite, de grands arpèges à gauche
    9: dict(tempo=72, pedale=True,
      md=r"""
        g'8\mf | <e' c''>8 <e' c''> <e' c''> <g' e''> | <e' c''>4 <e' c''>8 g' | <e' c''>8 <e' c''> <e' c''> <g' e''> |
        <e' c''>8 c''16 c'' <e' c''>8 <e' c''> | <e'' g''>8\f <e'' g''> <e'' g''> <e'' g''> | <f'' a''>4 <a' f''>8 <a' f''> | <a' f''>8 <a' f''> <a' f''> <f'' a''> |
        <f'' a''>8 g''16 f'' <c'' e''>8 <e'' g''> | <e'' g''>8 f''16 e'' <b' d''>8 <d'' f''> | <d'' f''>8 e''16 d'' <e' c''>8 <c'' e''> | d''16 c'' b' a' <b d' g'>4 |
        r8. c''16\p <e' c''>8 <e' c''> | <f' d''>8.\< d''16 <f' d''>8 <f' d''> | <g' e''>8. c''16 <g' e''>8 <e'' g''>\! | <a' f''>4\f <g' e''>8 <f' d''> |
        <e' g' c''>4. r8""",
      mg=r"""
        r8 | c,8 g, e g, | c,8 g, e c | c,8 g, e g, |
        c,8 g, e c | c,8 g, e g | f,8 c a c | f,8 c a c |
        f,8 c e, c | e,8 c d, b, | d,8 b, c, g, | g,,8 d, b, g, |
        c,8 g, e g, | g,,8 f, b, d | c,8 g, e c | f,8 c g, f |
        <c, g, c>4. r8"""),
    # Concert : un appel de cor de chasse, le thème en accords sur une basse qui saute, la question tout doucement,
    # puis une reprise en octaves et une vraie fin
    10: dict(tempo=80, intro=8, pedale=True,
      md=r"""
        r8 | <e' c''>8-.\mf <g' d''>-. <c'' e''>4 | <c'' e''>8-. <g' d''>-. <e' c''>4 | <e'' c'''>8-.\p <g'' d'''>-. <c''' e'''>4 | <f' b' d''>4. g'8\f |
        <e' c''>8 c'' <e' c''> <g' e''> | <e' g' c''>4 c''8 g' | <e' c''>8 c'' <e' c''> <g' e''> |
        <e' g' c''>8 c''16 c'' <e' g' c''>8 c'' | <e'' g''>8-. <e'' g''>-. <e'' g''>-. <e'' g''>-. | <c'' f'' a''>4 <a' f''>8 <a' f''> | <a' f''>8 <a' f''> <a' f''> <c'' a''> |
        a''8 g''16 f'' e''8 g'' | g''8 f''16 e'' d''8 f'' | f''8 e''16 d'' c''8 e'' | d''16 c'' b' a' g'4 |
        r8. c''16\p c''8 c'' | <f' d''>8.\< d''16 <f' d''>8 <f' d''> | <g' e''>8. c''16 <g' e''>8 <c'' g''>\! | <a' c'' f''>4\f <g' e''>8 <f' d''> |
        <e' g' c''>4. g''8\ff |
        <c'' c'''>8-. <c'' c'''>-. <c'' c'''>-. <e'' e'''>-. | <c'' c'''>4 <c'' c'''>8 <g' g''> | <c'' c'''>8-. <c'' c'''>-. <c'' c'''>-. <e'' e'''>-. | <c'' c'''>8 <c'' c'''>16 <c'' c'''> <b' d'' g''>4-> |
        c'''16 g'' e'' c'' g'' e'' c'' g' | a''16 f'' c'' a' f'' c'' a' f' | <g' c'' e''>8-. <g' c'' e''>-. <f' b' d''>4 | <c'' e'' g'' c'''>4-> <e' g' c''>4->""",
      mg=r"""
        r8 | <c g>2 | <c g>2 | <c g>2 | <g, d g>4. r8 |
        c8 <e g> g, <e g> | c8 <e g> g, <e g> | a,8 <e a> e, <e a> |
        c8 <e g> g, <e g> | e8 <g c'> c <g c'> | f,8 <a c' f'> c <a c' f'> | f,8 <a c' f'> c <a c' f'> |
        f8 <a c'> e <g c'> | e8 <g c'> d <g b> | d8 <g b> c <g c'> | <g, d g>4 <g,, g,>4 |
        <c, c>4 <e g c'>4 | <g, g>4 <d f b>4 | <c, c>4 <e g c'>4 | <f, f>4 <g, g>4 |
        <c, c>4. r8 |
        c16 g e' g c g e' g | c16 g e' g c g e' g | a,16 e c' e a, e c' e | f,16 c a c <g, d g>4 |
        <c, c>4 <e, e>4 | <f, f>4 <d, d>4 | <g,, g,>4 <g,, g,>4 | <c, c>4-> <c,, c,>4->"""),
  },
)
