# Frère Jacques
CHANSON = dict(
  titre='Frère Jacques',
  dessin='🔔',
  origine='fr',
  mesure='4/4',
  tempo=100,  # noires par minute
  debut=12,  # niveau 1 : le nombre de notes de la première phrase
  melodie="""
    c'4 d'4 e'4 c'4 | c'4 d'4 e'4 c'4 | e'4 f'4 g'2 | e'4 f'4 g'2 |
    g'8 a'8 g'8 f'8 e'4 c'4 | g'8 a'8 g'8 f'8 e'4 c'4 | c'4 g4 c'2 | c'4 g4 c'2""",
  doigts="1 2 3 1 1 2 3 1 3 4 5 3 4 5 4 5 4 3 2 1 4 5 4 3 2 1 4 1 4 4 1 4",
  cinq_doigts="""
    c'4 d'4 e'4 c'4 | c'4 d'4 e'4 c'4 | e'4 f'4 g'2 | e'4 f'4 g'2 |
    g'8 a'8 g'8 f'8 e'4 c'4 | g'8 a'8 g'8 f'8 e'4 c'4 | c'4 g'4 c'2 | c'4 g'4 c'2""",
  accords="""
    C*4 | C*4 | C*4 | C*4 | C*4 | C*4 | C*4 | C*4""",
  paroles=dict(
    fr="""
        Frè- re Jac- ques, | Frè- re Jac- ques, | Dor- mez- vous~? | Dor- mez- vous~?
        Son- nez les ma- ti- nes~! | Son- nez les ma- ti- nes~! | Ding, daing, dong~! | Ding, daing, dong~!""",
    en="""
        Are you sleep- ing, | are you sleep- ing, | Bro- ther John? | Bro- ther John?
        Mor- ning bells are ring- ing! | Mor- ning bells are ring- ing! | Ding, dang, dong! | Ding, dang, dong!""",
    it="""
        Fra Mar- ti- no, | cam- pa- na- ro, | dor- mi tu? | Dor- mi tu?
        Suo- na le cam- pa- ne! | Suo- na le cam- pa- ne! | Din, don, dan! | Din, don, dan!""",
    lb="""
        Brud- der Ja- kob, | Brud- der Ja- kob, | schléifs du nach? | Schléifs du nach?
        Lau- schter all de Klac- ken! | Lau- schter all de Klac- ken! | Ding, dang, dong! | Ding, dang, dong!""",
    de="""
        Bru- der Ja- kob, | Bru- der Ja- kob, | schläfst du noch? | Schläfst du noch?
        Hörst du nicht die Glo- cken? | Hörst du nicht die Glo- cken? | Ding, dang, dong! | Ding, dang, dong!""",
    zh="""
        两 只 老 虎， | 两 只 老 虎， | 跑 得 快， | 跑 得 快，
        一 只 没 有 眼 睛， | 一 只 没 有 尾 巴， | 真 奇 怪！ | 真 奇 怪！""",
  ),
  niveaux={
    # Concert : une introduction de cloches, le thème en octaves, puis le canon à deux voix, une main après l'autre
    10: dict(tempo=100, intro=8, pedale=True,
      md=r"""
        r8\mp g''16 e'' c''8 g' r8 g''16 e'' c''8 g' | c'''16\< b'' a'' g'' f'' e'' d'' c'' b' a' g' f' e' d' c' b\! |
        <c' e' c''>4\f <d' f' d''> <e' g' e''> <c' e' c''> | c'16 e' c'' b' d' f' d'' c'' e' g' e'' d'' <c' e' c''>4 |
        <e' g' e''>4 <f' a' f''> <g' b' e'' g''>2 | e'16 g' e'' d'' f' a' f'' e'' <g' c'' e'' g''>4 g''16 f'' e'' d'' |
        g''16 b'' a'' c''' g'' b'' f'' a'' <e' g' e''>4 <c' e' c''> | g''16 e'' a'' f'' g'' e'' f'' d'' <e' g' e''>4 <c' e' c''> |
        <c' e' c''>4 <g b d' g'> <c' e' c''>8 g''16 e'' c'' g' e' c' | <c' e' c''>4 <g b d' g'> <c' e' g' c''>2 |
        c''4\p d'' e'' c'' | c''4 d'' e'' c'' | e''4\mf f'' g''2 | e''4 f'' g''2 |
        g''8\< a'' g'' f'' e''4 c'' | g''8 a'' g'' f'' e''4 c''\! | <c'' g'' c'''>4\f <b' d'' g'' b''> <c'' e'' g'' c'''>2 | <c'' e'' g'' c'''>1""",
      mg=r"""
        <c g>2 <c g> | <g, d g>1 |
        c,16 g, c e g e c g, c, g, c e g e c g, | c,16 g, c e g e c g, c, g, c e g e c g, |
        c,16 g, c e d, a, d f c, g, c e g e c g, | a,,16 e, a, c d, a, d f g,, d, g, b, d b, g, d, |
        c,16 g, c e g e c g, a,, e, a, c e c a, e, | d,16 a, d f g,, d, g, b, c, g, c e g e c g, |
        c,8 c g,, g, c,16 g, c e g8 c | c,8 c g,, g, <c, g, c>2 |
        <c, g,>1 | <c, g,>1 | c4 d e c | c4 d e c |
        e4 f g2 | e4 f g2 | <c, c>4 <g,, g,> <c, c>2 | <c, g, c>1"""),
  },
)
