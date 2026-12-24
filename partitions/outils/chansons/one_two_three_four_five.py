# One, two, three, four, five
CHANSON = dict(
  titre='One, two, three, four, five',
  dessin='🐟',
  origine='en',
  mesure='4/4',
  tempo=80,  # noires par minute
  debut=12,  # niveau 1 : la première phrase (deux mesures)
  melodie="""
    e'4 e'4 d'8 c'8 c'4 | g8 c'8 e'8 g'8 g'8 f'8 f'4 | f'4 f'8. f'16 e'8 d'8 d'4 | c'8 b8 a8 b8 d'8 c'8 c'4 |
    e'4 e'8. e'16 d'8 c'8 c'8. c'16 | g8 c'8 e'8 g'8 g'8 f'8 f'4 | f'4 f'8. f'16 e'8 d'8 d'4 | c'8 b16 b16 a8 b8 d'8 c'8 c'4""",
  doigts="3 3 2 1 1 1 2 3 5 5 4 4 4 4 4 3 2 2 3 2 1 2 4 3 3 3 3 3 2 1 1 1 1 2 3 5 5 4 4 4 4 4 3 2 2 3 2 2 1 2 4 3 3",
  cinq_doigts="""
    e'4 e'4 d'8 c'8 c'4 | c'8 c'8 e'8 g'8 g'8 f'8 f'4 | f'4 f'8. f'16 e'8 d'8 d'4 | e'8 d'8 c'8 d'8 d'8 c'8 c'4 |
    e'4 e'8. e'16 d'8 c'8 c'8. c'16 | c'8 c'8 e'8 g'8 g'8 f'8 f'4 | f'4 f'8. f'16 e'8 d'8 d'4 | e'8 d'16 d'16 c'8 d'8 d'8 c'8 c'4""",
  accords="""
    C*4 | C*2 G7*2 | G7*4 | G7*2 C*2 | C*4 | C*2 G7*2 | G7*4 | G7*2 C*2""",
  paroles=dict(
    # fr, it, lb : on ne compte pas jusqu'à dix, les nombres ont trop de syllabes pour les notes
    fr="""
        Un, deux, trois, quatre, cinq, | j'ai pris un pois- son vi- vant.
        Six, sept, et huit, neuf, dix, | je l'ai re- je- té, tant pis~!
        Pour- quoi le lais- ser là~? Il | m'a mor- du le pe- tit doigt.
        Quel doigt a- t-il cro- qué~? | Ce pe- tit doigt du droit cô- té.""",
    en="""
        One, two, three, four, five, | once I caught a fish a- live.
        Six, se- ven, eight, nine, ten, | then I let it go a- gain.
        Why did you let it go? Be- | cause he bit my fin- ger so.
        Which fin- ger did it bite? | This lit- tle fin- ger on my right.""",
    it="""
        U- no, du- e, tre, | pre- si~un pe- sce vi- vo, eh!
        E quat- tro, cin- que, sei, | l'ho la- scia- to~an- da- re, sai.
        Per- ché l'hai fat- to, di'? Mi | mor- se~un di- to, pro- prio qui.
        Qual di- to mor- se~a te? | Que- sto mi- gno- lo~a de- stra, ve'!""",
    lb="""
        Eent, zwee, dräi, véi- er, | hunn ech mir e Fësch ge- faang.
        Fën- nef, sechs, si- wen, aacht, | hunn ech hien nees fräi ge- maacht.
        Fir- wat louss du e lass? Hie | bäisst mech an de Fan- ger, wat!
        A wéi ee Fan- ger dann? | De klen- ge Fan- ger, kuck, hei riets!""",
    de="""
        Eins, zwei, drei, vier, fünf, | le- bend fing ich ei- nen Fisch.
        Sechs, sie- ben, acht, neun, zehn, | ließ ihn wie- der schwim- men gehn.
        Wa- rum ließt du ihn fort? Er | biss mich in den Fin- ger dort.
        In wel- chen Fin- ger denn? | Den klei- nen Fin- ger rechts, den hier!""",
    zh="""
        一 二 三 四 五， | 抓 到 一 条 小 活 鱼。
        数 六 七 八 九 十， | 又 把 小 鱼 放 回 池。
        为 什 么 放 它 走？ 它 | 咬 了 我 的 手 指 头。
        咬 了 哪 个 指 头？ | 就 是 右 手 的 小 指 头。""",
  ),
  niveaux={
    # le chant une octave plus haut, la main gauche roule dessous
    8: dict(pedale=True,
      md=r"""
        e''4\mf e'' d''8 c'' c''4 | g'8 c'' e'' g'' g'' f'' f''4 | f''4 f''8. f''16 e''8 d'' d''4 | c''8 b' a' b' d'' c'' c''4 |
        e''4 e''8. e''16 d''8 c'' c''8. c''16 | g'8\< c'' e'' g''\! g'' f'' f''4 | f''4 f''8. f''16 e''8 d'' d''4 | c''8\> b'16 b' a'8 b' d'' c'' c''4\!""",
      mg=r"""
        c8 g e g c g e g | c8 g e g b, g f g | b,8 g f g b, g f g | b,8 g f g c g e g |
        c8 g e g c g e g | c8 g e g b, g f g | b,8 g f g b, g f g | b,8 g f g <c e g>2"""),
    # de grands arpèges, le chant doublé à la tierce ou à la sixte sur les notes longues
    9: dict(pedale=True,
      md=r"""
        <c'' e''>4\mf <c'' e''> d''8 c'' <e' c''>4 | g'8 c'' e'' g'' g'' f'' <b' f''>4 | <b' f''>4 f''8. f''16 e''8 d'' <b' d''>4 | c''8 b' a' b' d'' c'' <e' c''>4 |
        <c'' e''>4 <c'' e''>8. e''16 d''8 c'' c''8. c''16 | g'8\< c'' e'' g''\! g'' f'' <b' f''>4 | <b' f''>4 f''8. f''16 e''8 d'' <b' d''>4 | c''8 b'16 b' a'8 b' d'' c'' <e' g' c''>4""",
      mg=r"""
        c,8 g, c e g e c g, | c,8 g, c e g,,8 d, f, b, | g,,8 d, f, b, d b, f, d, | g,,8 d, f, b, c,8 g, c e |
        c,8 g, c e g e c g, | c,8 g, c e g,,8 d, f, b, | g,,8 d, f, b, d b, f, d, | g,,8 d, f, b, <c, g, c>2"""),
    # Concert : l'eau qui ondule, le chant qui sautille sur une main gauche bondissante, puis la question à la main gauche
    # et la réponse à la main droite, et le poisson qui replonge
    10: dict(tempo=80, intro=8, pedale=True,
      md=r"""
        c''16\p e'' g'' e'' c'' e'' g'' e'' b' d'' g'' d'' b' d'' g'' d'' | c''16\< e'' g'' c''' e''' c''' g'' e'' <b' d'' f'' g''>4->\! r4 |
        <g' c'' e''>4-.\mf <g' c'' e''>-. d''8 c'' <e' g' c''>4 | g'8 c'' e'' g'' <b' g''>8 f'' <b' d'' f''>4 | <b' d'' f''>4 f''8. f''16 e''8 d'' <g' b' d''>4 | c''8 b' a' b' d'' c'' <e' g' c''>4 |
        r8\p <g' c'' e''>-. r <g' c'' e''>-. r <g' c'' e''>-. r4 | g'8\f c'' e'' g'' <b' g''>8 f'' <b' d'' f''>4 | r8\p <b' d'' f''>-. r <b' d'' f''>-. r <b' d'' f''>-. r4 | <e' c''>8\f b'16 b' a'8 b' <f' d''>8 <e' c''> <e' g' c''>4 |
        c'''16\> g'' e'' c'' g'' e'' c'' g' e'' c'' g' e' c'' g' e' c'\! | <e' g' c''>4-.\p r4 <c'' e'' g'' c'''>2""",
      mg=r"""
        <c g>2 <g, f> | <c g>2 <g,, g,>4 r4 |
        c8-. <e g c'>-. g,-. <e g c'>-. c-. <e g c'>-. g,-. <e g c'>-. | c8-. <e g c'>-. g,-. <e g c'>-. g,-. <f g b>-. d-. <f g b>-. | g,8-. <f g b>-. d-. <f g b>-. g,-. <f g b>-. d-. <f g b>-. | g,8 a, b, g, c <e g c'> c,4 |
        e4\mf e8. e16 d8 c c8. c16 | c8-. <e g c'>-. g,-. <e g c'>-. g,-. <f g b>-. d-. <f g b>-. | f4\mf f8. f16 e8 d d4 | f,8 g, a, b, g,8 g,, <c, c>4 |
        <c g>1 | <c, c>4-. r4 <c,, c,>2"""),
  },
)
