# Compère Guilleri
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
  paroles=dict(
    fr="""
        Il é- tait un p'tit hom- me | qui s'ap- p'lait Guil- le- ri, | Ca- ra- bi~;
        Il s'en fut à la chas- se, | à la chasse aux per- drix, | Ca- ra- bi,
        Ti- ti, | Ca- ra- bi, | To- to, | Ca- ra- bo, | Com- pè- re Guil- le- ri.
        Te lai- ras- tu, | te lai- ras- tu, | te lai- ras- tu mou- _ rir~?""",
    en="""
        There was a lit- tle fel- low | whose name was Guil- le- ri, | Ca- ra- bi;
        He went one day a- hun- ting, | a- hun- ting par- tridge, he, | Ca- ra- bi,
        Ti- ti, | Ca- ra- bi, | To- to, | Ca- ra- bo, | old com- rade Guil- le- ri.
        Oh will you let, | oh will you let, | oh will you let your- self die?""",
    it="""
        Vi- ve- va un o- mi- no | chia- ma- to Guil- le- ri, | Ca- ra- bì;
        An- dò~a cac- ciar per- ni- ci, | a cac- cia tut- to~il dì, | Ca- ra- bì,
        Ti- ti, | Ca- ra- bì, | To- to, | Ca- ra- bò, | com- pa- re Guil- le- ri.
        Ti la- sce- rai, | ti la- sce- rai, | ti la- sce- rai mo- _ rir~?""",
    lb="""
        Et war e- mol e Männ- chen, | säin Numm war Guil- le- ri, | Ca- ra- bi;
        Et goung e- raus ze jo- en | no Feld- hén- ger am Gras, | Ca- ra- bi,
        Ti- ti, | Ca- ra- bi, | To- to, | Ca- ra- bo, | mäi léi- we Guil- le- ri.
        Gëss du dech op, | gëss du dech op, | gëss du dech op a _ stierfs~?""",
    de="""
        Es war ein klei- nes Männ- chen, | das hieß Herr Guil- le- ri, | Ca- ra- bi;
        es ging hin- aus zum Ja- gen, | zur Reb- huhn- jagd im Feld, | Ca- ra- bi,
        Ti- ti, | Ca- ra- bi, | To- to, | Ca- ra- bo, | Ge- vat- ter Guil- le- ri.
        Gibst du dich auf, | gibst du dich auf, | gibst du dich auf und _ stirbst~?""",
    zh="""
        从 前 有 个 小 个 子， | 名 字 叫 吉 耶 里， | 卡 拉 比。
        有 一 天 他 去 打 猎， | 要 去 打 小 山 鹑， | 卡 拉 比，
        滴 滴， | 卡 拉 比， | 嘟 嘟， | 卡 拉 波， | 老 伙 计 吉 耶 里。
        你 就 这 样， | 你 就 这 样， | 你 就 这 样 等 死 吗？""",
  ),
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
        r8 | <e' c''>8-.\mf <g' d''>-. <c'' e''>4 | <c'' e''>8-. <g' d''>-. <e' c''>4 | <e'' c'''>8-.\p <g'' d'''>-. <c''' e'''>4 | <f' b' d''>4.\< g'8\!\f |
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
