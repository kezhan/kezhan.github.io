# Michael, row the boat ashore
# Spiritual des îles de Géorgie, noté en 1867 dans « Slave Songs of the United States » (domaine public).
# Les couplets viennent de ce recueil (« Sister, help for trim dat boat », « Jordan stream is wide and deep »,
# « Jesus stand on t'oder side », « Michael boat a music boat », « Gabriel blow de trumpet horn »,
# « Brudder, lend a helpin' hand »), en anglais d'aujourd'hui ; les cinq autres langues sont des traductions chantables.
# Les couplets ajoutés au XXe siècle (« chilly and cold », « milk and honey »…) ne sont pas repris.

def vers(a, b, alleluia, point='!'):
    """un couplet : vers a, alléluia, vers b, alléluia (avec le mélisme de la fin)"""
    h = alleluia.split()
    return '%s | %s%s | %s | %s _ %s%s' % (a, ' '.join(h), point, b, ' '.join(h[:3]), h[3], point)

FR, EN, IT, LB, DE = 'al- lé- lu- ia', 'hal- le- lu- jah', 'al- le- lu- ia', 'hal- le- lu- ja', 'hal- le- lu- ja'
ZH = '哈 利 路 亚'

CHANSON = dict(
  titre='Michael, row the boat ashore',
  dessin='🛶',
  origine='en',
  mesure='4/4',
  levee=2,  # en noires
  tempo=100,  # noires par minute
  debut=11,  # niveau 1 : « Michael, row the boat ashore, hallelujah! »
  melodie="""
    c'4 e'4 | g'4. e'8 g'4 a'4 | g'2 e'4 g'4 | a'1 |
    g'2 e'4 g'4 | g'4. e'8 f'4 e'4 | d'2 c'4 d'4 | e'2 d'2 |
    c'2 r2""",
  doigts="1 2 4 2 4 5 4 2 4 5 4 2 4 5 3 4 3 2 1 2 3 2 1",
  # le la sort des cinq doigts : il devient un fa, la note voisine de l'autre côté du sol
  cinq_doigts="""
    c'4 e'4 | g'4. e'8 g'4 f'4 | g'2 e'4 g'4 | f'1 |
    g'2 e'4 g'4 | g'4. e'8 f'4 e'4 | d'2 c'4 d'4 | e'2 d'2 |
    c'2 r2""",
  doigts_cinq="1 3 5 3 5 4 5 3 5 4 5 3 5 5 3 4 3 2 1 2 3 2 1",
  accords="""
    N*2 | C*4 | C*4 | F*4 | C*4 | C*2 G7*2 | G7*2 C*2 | C*2 G7*2 |
    C*4""",
  paroles=dict(
    fr=vers("Mi- chel, ra- me jus- qu'au bord,", "Mi- chel, ra- me jus- qu'au bord,", FR, '~!'),
    en=vers("Mi- chael, row the boat a- shore,", "Mi- chael, row the boat a- shore,", EN),
    it=vers("Mi- chael, re- ma~a ri- va, dai,", "Mi- chael, re- ma~a ri- va, dai,", IT),
    lb=vers("Mi- chel, rud- der d'Boot u Land,", "Mi- chel, rud- der d'Boot u Land,", LB),
    de=vers("Mi- chel, ru- der hin ans Land,", "Mi- chel, ru- der hin ans Land,", DE),
    zh=vers("迈 克 尔 划 船 靠 岸，", "迈 克 尔 划 船 靠 岸，", ZH, '！'),
  ),
  couplets=[
    dict(
      fr=vers("Ma sœur, viens ré- gler la voile,", "Frè- re, viens don- ner la main,", FR, '~!'),
      en=vers("Sis- ter, help to trim the sail,", "Bro- ther, lend a help- ing hand,", EN),
      it=vers("Tu, so- rel- la, ve- le su,", "Tu, fra- tel- lo, qua la man,", IT),
      lb=vers("Schwës- ter, pak beim Se- gel un,", "Brud- der, reech mer dach deng Hand,", LB),
      de=vers("Schwes- ter, hilf beim Se- gel mit,", "Bru- der, reich mir dei- ne Hand,", DE),
      zh=vers("姐 妹 快 来 把 帆 扬，", "兄 弟 伸 手 来 帮 忙，", ZH, '！')),
    dict(
      fr=vers("Le Jour- dain est grand, pro- fond,", "Jé- sus est sur l'au- tre bord,", FR, '~!'),
      en=vers("Jor- dan stream is wide and deep,", "Je- sus stands on th'o- ther side,", EN),
      it=vers("Lar- go~e fon- do sta~il Gior- dan,", "Là Ge- sù di fron- te sta,", IT),
      lb=vers("Déif a breet de Jor- dan leeft,", "Je- sus steet do vis- à- vis,", LB),
      de=vers("Tief und breit der Jor- dan fließt,", "Je- sus steht am an- dern Strand,", DE),
      zh=vers("约 旦 河 水 深 又 宽，", "耶 稣 站 在 河 对 岸，", ZH, '！')),
    dict(
      fr=vers("Son ba- teau est plein de chants,", "Ga- briel, son- ne la trom- pette,", FR, '~!'),
      en=vers("Mi- chael's boat, a mu- sic boat,", "Ga- briel, blow the trum- pet horn,", EN),
      it=vers("Bar- ca pie- na di can- zon,", "Squil- la, trom- ba di Ga- briel,", IT),
      lb=vers("D'Boot vum Mi- chel séngt a kléngt,", "Blos d'Trom- pett, du Ga- bri- el,", LB),
      de=vers("Mi- chels Boot ist voll Mu- sik,", "Ga- bri- el, blas laut dein Horn,", DE),
      zh=vers("船 上 歌 声 多 嘹 亮，", "加 百 列 吹 响 号 角，", ZH, '！')),
  ],
  niveaux={
    # le boum-tchac fabriqué, mais la dernière mesure se pose sur un do grave au lieu de finir en l'air
    7: dict(
      md=r"""
        c'4 e'4 | g'4. e'8 g'4 a'4 | g'2 e'4 g'4 | a'1 |
        g'2 e'4 g'4 | g'4. e'8 f'4 e'4 | d'2 c'4 d'4 | e'2 d'2 |
        c'2 r2""",
      mg=r"""
        r2 | c,4 <c e g>4 g,4 <c e g>4 | c,4 <c e g>4 g,4 <c e g>4 | f,4 <c f a>4 c,4 <c f a>4 |
        c,4 <c e g>4 g,4 <c e g>4 | c,4 <c e g>4 g,4 <b, f g>4 | g,4 <b, f g>4 c,4 <c e g>4 | c,4 <c e g>4 g,4 <b, f g>4 |
        c,4 <c e g>4 <c, c>2"""),
    # le chant une octave plus haut, basse d'Alberti ; la deuxième phrase passe par mi mineur, ré mineur et la mineur
    8: dict(pedale=True,
      md=r"""
        c''4\mf e''4 | g''4. e''8 g''4 a''4 | g''2 e''4 g''4 | a''1 |
        g''2 e''4 g''4 | g''4. e''8 f''4 e''4 | d''2 c''4 d''4 | e''2 d''2 |
        c''2 <e' g' c''>2""",
      mg=r"""
        r2 | c8 g e g c g e g | c8 g e g c g e g | c8 a f a c a f a |
        c8 g e g c g e g | b,8 g e g d a f a | b,8 g f g a, e c e | g,8 e c e g,8 f d f |
        c8 g e g <c, c>2"""),
    # le chant en tierces et en sixtes, grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        <e' c''>4\mf <g' e''>4 | <e'' g''>4. e''8 <e'' g''>4 <c'' a''>4 | <e'' g''>2 <c'' e''>4 <e'' g''>4 | <c'' f'' a''>1 |
        <e'' g''>2 <c'' e''>4 <e'' g''>4 | <b' g''>4. e''8 <a' f''>4 <a' e''>4 | <f' b' d''>2 <e' c''>4 <f' d''>4 | <g' c'' e''>2 <f' b' d''>2 |
        <e' g' c''>2 <e'' g'' c'''>2""",
      mg=r"""
        r2 | c,8 g, e g c' g e g, | c,8 g, e g c' g e g, | f,8 c f a c' a f c |
        c,8 g, e g c' g e g, | e,8 b, g b, d,8 a, f a, | g,8 d g b a,8 e a c' | g,8 e g c' g,8 d f b |
        c,8 g, e g <c, g, c>2"""),
    # Concert : un « alléluia » de cloches sur l'eau qui clapote, le chant en octaves et en accords porté par les vagues
    # de la main gauche, une gerbe d'écume sur la longue note, puis l'alléluia qui s'éloigne et un dernier arpège
    10: dict(tempo=96, intro=8, pedale=True,
      md=r"""
        c''8\p( e'' g'' c''' | <c'' f'' a''>2) <c'' e'' g''>2 | <a' c'' f''>2\< <c' c''>4\mf <e' e''>4 |
        <g' c'' e'' g''>4. <e' e''>8 <g' c'' g''>4 <a' c'' e'' a''>4 | <g' c'' e'' g''>2 <e' bes' e''>4 <g' bes' g''>4 |
        <a' c'' f'' a''>2 c''16( f'' a'' c''' f''' c''' a'' f'') |
        <g' c'' e'' g''>2 <e' g' c'' e''>4 <g' c'' e'' g''>4 | <g' b' e'' g''>4. <e' e''>8 <f' a' c'' f''>4 <e' a' c'' e''>4 |
        <d' f' b' d''>2 <c' e' a' c''>4 <d' d''>4 | <e' g' c'' e''>2 <d' f' b' d''>2 |
        <c' e' g' c''>2 e''4\p( g''4 | <c'' f'' a''>1) | <c'' e'' g''>2( <g' e''>4\> <f' d''>4) |
        <e' g' c''>2\pp g'16( c'' e'' g'' c''' e''' g''' e''' | <e'' g'' c'''>1)\fermata""",
      mg=r"""
        <c, g,>2 | f,16 c f a c' a f c c,16 g, c e g e c g, | g,,16 d, g, c f c g, d, <g,, g,>2 |
        c,16 g, c e g e c g, e,16 c e g a,,16 e, a, c | g,,16 g, c e g e c g, c,16 g, bes, e g e bes, g, |
        f,16 c f a c' a f c a,,16 f, c f a f c f, |
        c,16 g, c e g e c g, e,16 c e g c' g e c | e,16 b, e g b g e b, d,16 a, d f a f d a, |
        g,,16 d, g, b, d f d b, a,,16 e, a, c e c a, e, | g,,16 g, c e g e c g, g,,16 g, b, d f d b, g, |
        c,16 g, c e g e c g, c,8 g, c e | f,16 c f a c' a f c f,16 c f a c' a f c | c,16 g, c e g e c g, <g,, g,>2 |
        c,16 g, c e g e c g, <c, g, c>2 | <c,, c,>1\fermata"""),
  },
)
