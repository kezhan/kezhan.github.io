# Amazing grace


def strophe(a, b, c, d):
    """un couplet en mètre commun (8, 6, 8, 6 syllabes) : les mélismes (notes sans syllabe) se placent tout seuls"""
    a, b, c, d = a.split(), b.split(), c.split(), d.split()
    assert (len(a), len(b), len(c), len(d)) == (8, 6, 8, 6), (a, b, c, d)
    a.insert(3, '_'); b.insert(3, '_'); d.insert(3, '_')
    for i in (7, 6, 3, 2):
        c.insert(i, '_')
    return ' '.join(a + b + c + d)


CHANSON = dict(
  titre='Amazing grace',
  dessin='🕊️',
  origine='en',
  mesure='3/4',
  levee=1,  # en noires
  tempo=80,  # noires par minute
  debut=9,  # niveau 1 : « Amazing grace! how sweet the sound »
  melodie="""
    g4 | c'2 e'8( c'8) | e'2 d'4 | c'2 a4 | g2 g4 |
    c'2 e'8( c'8) | e'2 d'4 | g'2.~ | g'2 e'4 |
    g'4.( e'8) g'8( e'8) | c'2 g4 | a4.( c'8) c'8( a8) | g2 g4 |
    c'2 e'8( c'8) | e'2 d'4 | c'2.~ | c'2 r4""",
  doigts="1 3 5 3 5 4 3 2 1 1 1 3 1 3 2 5 3 5 3 5 3 1 1 2 4 4 2 1 1 3 5 3 5 4 3",
  # sous cinq doigts (do à sol) : le sol grave devient le sol d'en haut, le la devient fa
  cinq_doigts="""
    g'4 | c'2 e'8( c'8) | e'2 d'4 | c'2 f'4 | g'2 g'4 |
    c'2 e'8( c'8) | e'2 d'4 | g'2.~ | g'2 e'4 |
    g'4.( e'8) g'8( e'8) | c'2 g'4 | f'4.( c'8) c'8( f'8) | g'2 g'4 |
    c'2 e'8( c'8) | e'2 d'4 | c'2.~ | c'2 r4""",
  accords="""
    N*1 | C*3 | C*2 C7*1 | F*3 | C*3 | C*3 | Am*2 D7*1 | G*3 | G*3 |
    C*3 | C*2 C7*1 | F*3 | C*3 | C*3 | C*2 G7*1 | F/C*3 | C*3""",
  paroles=dict(
    fr="""
        Ô grâ- ce~in- fi- nie, quel chant si doux,
        qui m'a sau- vé, pau- vre moi~!
        J'é- tais _ per- _ du, je suis re- trou- _ vé,
        mes yeux fer- més voient le jour.""",
    en="""
        A- ma- zing _ grace! how sweet the sound,
        that saved a _ wretch like me!
        I once _ was _ lost, but now _ am _ found,
        was blind, but _ now I see.""",
    it="""
        Mi- ra- bil _ gra- zia, dol- ce suon,
        sal- vò me, _ pec- ca- tor!
        Per- du- _ to _ fui, ma Dio _ mi tro- vò,
        fui cie- co,~e _ ve- do~or- mai.""",
    lb="""
        Er- staun- lech _ Gnod, wéi séiss de Klang,
        si mécht mech _ Aar- me fräi!
        Ech war _ ver- _ luer, e- lo sinn ech do- heem,
        war blann, an _ ech ge- sinn.""",
    de="""
        Er- staun- li- che Gnad, wie süß der Klang,
        sie macht mich _ Ar- men frei!
        Ich war _ ver- _ lor'n, nun bin _ ich da- heim,
        war blind, und _ se- he nun.""",
    zh="""
        奇 异 恩 _ 典， 何 等 甘 甜，
        我 罪 已 _ 得 赦 免；
        前 我 _ 失 _ 丧， 今 被 _ 寻 _ 回，
        瞎 眼 今 _ 得 看 见。""",
  ),
  # John Newton, 1779 (couplets 1 à 4) ; le cinquième, anonyme, se chante en dernier depuis le XIXe siècle
  couplets=[
    dict(
      fr=strophe("La grâ- ce m'ap- prit à trem- bler,", "puis cal- ma mon ef- froi~;",
                 "qu'el- le pa- rut chè- re~à mon cœur", "à l'heu- re de ma foi~!"),
      en=strophe("'Twas grace that taught my heart to fear,", "and grace my fears re- lieved;",
                 "how pre- cious did that grace ap- pear", "the hour I first be- lieved!"),
      it=strophe("La gra- zia m'in- se- gnò~il ti- mor,", "e poi mi con- so- lò;",
                 "quan- to pre- zio- sa mi~ap- pa- rì", "quan- do cre- det- ti~in lei!"),
      lb=strophe("Déi Gnod huet mir mäin Häerz er- schreckt", "an dunn meng Angscht ge- holl;",
                 "wéi wäert- voll koum déi Gnod mer vir,", "wéi ech fir d'éischt ge- gleeft!"),
      de=strophe("Die Gna- de lehr- te mich die Furcht", "und nahm die Angst von mir;",
                 "wie kost- bar schien die Gna- de mir,", "da ich zu- erst ge- glaubt!"),
      zh=strophe("如 此 恩 典， 使 我 敬 畏，", "使 我 心 得 安 慰；", "初 信 之 时， 即 蒙 恩 惠，", "真 是 何 等 宝 贵！")),
    dict(
      fr=strophe("Par- mi dan- gers, pei- nes, fi- lets,", "j'ai dé- jà che- mi- né~;",
                 "la grâ- ce m'a gar- dé tou- jours,", "au port me con- dui- ra."),
      en=strophe("Through ma- ny dan- gers, toils and snares", "I have al- rea- dy come;",
                 "'tis grace hath brought me safe thus far,", "and grace will lead me home."),
      it=strophe("Fra tan- ti ri- schi~e tan- ti guai", "io già pas- sa- to son;",
                 "la gra- zia fin qui mi sal- vò,", "a ca- sa mi trar- rà."),
      lb=strophe("Duerch vill Ge- fo- ren, Méi an Nout", "sinn ech bis hei- hi komm;",
                 "déi Gnod huet mech bis haut be- schützt", "a féi- ert mech do- heem."),
      de=strophe("Durch Müh und Not und viel Ge- fahr", "kam ich schon bis hier- her;",
                 "die Gna- de hat mich treu be- wahrt", "und führt mich einst nach Haus."),
      zh=strophe("许 多 危 险， 试 炼 网 罗，", "我 已 安 然 经 过；", "靠 主 恩 典， 安 全 不 怕，", "更 引 导 我 归 家。")),
    dict(
      fr=strophe("Le Sei- gneur m'a pro- mis le bien,", "sa voix fait mon es- poir~;",
                 "il se- ra mon bou- clier, ma part,", "tout au long de mes jours."),
      en=strophe("The Lord has pro- mised good to me,", "his word my hope se- cures;",
                 "he will my shield and por- tion be", "as long as life en- dures."),
      it=strophe("Il ben pro- mi- se~a me~il Si- gnor,", "spe- ran- za~è~il suo par- lar;",
                 "mio scu- do~e mio te- sor sa- rà", "fin- ché la vi- ta~a- vrò."),
      lb=strophe("Den Här huet mir vill Gutt ver- sprach,", "säi Wuert mécht Hoff- nung fest;",
                 "hie wäert mäi Schëld, mäin Deel och sinn,", "sou laang mäi Lie- we geet."),
      de=strophe("Der Herr ver- sprach mir Gu- tes zu,", "sein Wort macht Hoff- nung fest;",
                 "er wird mein Schild, mein Erb- teil sein,", "so- lang mein Le- ben währt."),
      zh=strophe("主 曾 应 许， 赐 福 给 我，", "他 话 使 我 盼 望；", "他 是 盾 牌， 是 我 产 业，", "一 生 一 世 久 长。")),
    dict(
      fr=strophe("Et quand dix mille ans pas- se- ront,", "é- cla- tants de so- leil,",
                 "il res- te- ra pour lou- er Dieu", "au- tant qu'au pre- mier jour."),
      en=strophe("When we've been there ten thou- sand years,", "bright shi- ning as the sun,",
                 "we've no less days to sing God's praise", "than when we first be- gun."),
      it=strophe("Tra die- ci- mi- la an- ni~an- cor,", "splen- den- ti co- me~il sol,",
                 "lo- dar Id- dio po- tre- mo noi", "co- me nel pri- mo dì."),
      lb=strophe("A si mir do zéng- dau- send Joer,", "sou hell wéi d'Sonn um Dag,",
                 "bleift eis fir Gott ze lue- wen Zäit", "wéi ganz am U- fank nach."),
      de=strophe("Und sind wir dort zehn- tau- send Jahr,", "hell strah- lend wie die Sonn,",
                 "bleibt uns zum Lob so viel an Zeit", "wie an dem ers- ten Tag."),
      zh=strophe("将 来 禧 年， 圣 徒 欢 聚，", "恩 光 爱 谊 千 年；", "喜 乐 颂 赞， 在 父 座 前，", "深 望 那 日 快 现。")),
  ],
  niveaux={
    # la main gauche roule ; le chant monte d'une octave pour lui laisser la place
    8: dict(pedale=True,
      md=r"""
        g'4\mf | c''2 e''8( c'') | e''2 d''4 | c''2 a'4 | g'2 g'4 |
        c''2 e''8( c'') | e''2 d''4 | g''2.~ | g''2 e''4 |
        g''4.\f( e''8) g''8( e'') | c''2 g'4 | a'4.( c''8) c''8( a') | g'2 g'4 |
        c''2\mf e''8( c'') | e''2 d''4 | c''2.~ | c''2 r4""",
      mg=r"""
        r4 | c8 g e g e g | c8 g e g bes g | c8 a f a f a | c8 g e g e g |
        c8 g e g e g | c8 a e a d fis | b,8 g d g d g | b,8 g d g d g |
        c8 g e g e g | c8 g e g bes g | c8 a f a f a | c8 g e g e g |
        c8 g e g e g | c8 g e g b, f | c8 a f a f a | <c e g>2 r4"""),
    # grands arpèges, le chant doublé à la tierce ou à la sixte
    9: dict(pedale=True,
      md=r"""
        g'4\mf | <e' c''>2 e''8( c'') | <g' e''>2 d''4 | <a' c''>2 <f' a'>4 | <e' g'>2 g'4 |
        <e' c''>2 e''8( c'') | <c'' e''>2 <fis' d''>4 | <b' d'' g''>2.~ | <b' d'' g''>2 e''4 |
        <c'' g''>4.\f( e''8) g''8( e'') | <e' c''>2 g'4 | <f' a'>4.( c''8) c''8( a') | <e' g'>2 g'4 |
        <e' c''>2\mf e''8( c'') | <g' e''>2 <f' d''>4 | <f' a' c''>2.~ | <e' g' c''>2 r4""",
      mg=r"""
        r4 | c,8 g, e g c' g | c,8 g, e g bes g | f,8 c a c' a c | c,8 g, e g c' g |
        c,8 g, e g c' g | a,8 e a c' d c' | g,8 d b d' b d | g,8 d f b d' b |
        c8 g c' e' c' g | c,8 g, e g bes g | f,8 c a c' a c | c,8 g, e g e g, |
        a,8 e a c' a e | g,8 e c' e g, f | c,8 c f a c' a | <c, g, c>2 r4"""),
    # Concert : la dernière phrase en prélude, le cantique en accords sur de grands arpèges,
    # la reprise en octaves, puis un « amen » (fa, fa mineur, do) qui monte s'éteindre tout en haut
    10: dict(tempo=76, intro=9, pedale=True,
      md=r"""
        g'4\p | c''2 e''8( c'') | <g' e''>2 <f' d''>4 | <e' c''>2 g'4\mf |
        <e' g' c''>2 e''8( c'') | <g' c'' e''>2 <e' bes' d''>4 | <f' a' c''>2 <f' a'>4 | <e' g'>2 g'8 a' |
        <e' g' c''>2 e''8( c'') | <c'' e''>2 <fis' c'' d''>4 | <b' d'' g''>2.~\< | <b' d'' g''>2 e''8\! f'' |
        <g' c'' e'' g''>4.\f <e' e''>8 <g' g''> <e' e''> | <e' g' c''>2 <bes e' g'>4 | <c' f' a'>4. c''8 <f' a' c''> a' | <c' e' g'>2 <b d' g'>4 |
        <c' e' a' c''>2\mp e''8( c'') | <g' c'' e''>2 <f' b' d''>4 | <f' a' c''>2.~ | <e' g' c''>2 g'8\p c'' |
        <a' c'' f''>2. | <aes' c'' f''>2. | <g' c'' e''>2. | <e'' g'' c'''>2.\pp""",
      mg=r"""
        r4 | <e g>2. | <g, e>2 <g, f>4 | c,8 g, c e r4 |
        c,8 g, e g c' g | c,8 g, e g bes4 | f,8 c a c' a c | c,8 g, c e g e |
        c,8 g, e g c' g | a,8 e a c' d a | g,,8 d, g, b, d g | g,8 d f b d'4 |
        c,8 g, c e g c' | c,8 g, e g e,4 | f,,8 c, f, a, c f | c,8 g, c e <g,, g,>4 |
        a,,8 e, a, c e c | g,,8 g, c e g, f | c,8 c f a c' a | c,8 g, c e g4 |
        <f,, f,>2. | <f,, f,>2. | c,8 g, c e g c' | <c, g, c>2."""),
  },
)
