# Au clair de la lune
CHANSON = dict(
  titre='Au clair de la lune',
  dessin='🌙',
  origine='fr',
  mesure='4/4',
  tempo=100,  # noires par minute
  debut=11,  # niveau 1 : « Au clair de la lune, mon ami Pierrot »
  melodie="""
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1 |
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1 |
    d'4 d'4 d'4 d'4 | a2 a2 | d'4 c'4 b4 a4 | g1 |
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1""",
  doigts="1 1 1 2 3 2 1 3 2 2 1 1 1 1 2 3 2 1 3 2 2 1 5 5 5 5 2 2 5 4 3 2 1 1 1 1 2 3 2 1 3 2 2 1",
  # sous cinq doigts (do à sol) : le milieu, qui descend sous le do, est replié vers le haut
  cinq_doigts="""
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1 |
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1 |
    d'4 d'4 d'4 d'4 | g'2 g'2 | d'4 c'4 d'4 e'4 | d'1 |
    c'4 c'4 c'4 d'4 | e'2 d'2 | c'4 e'4 d'4 d'4 | c'1""",
  accords="""
    C*4 | C*2 G*2 | C*2 G7*2 | C*4 | C*4 | C*2 G*2 | C*2 G7*2 | C*4 |
    G*4 | D7*4 | G*2 D7*2 | G*4 | C*4 | C*2 G*2 | C*2 G7*2 | C*4""",
  paroles=dict(
    fr="""
        Au clair de la lu- ne, | mon a- mi Pier- rot,
        prê- te- moi ta plu- me | pour é- cri- re~un mot.
        Ma chan- del- le~est mor- te, | je n'ai plus de feu.
        Ou- vre- moi ta por- te | pour l'a- mour de Dieu.""",
    en="""
        In the sil- ver moon- light, | Pier- rot, my good friend,
        lend your pen, I pray you, | for a word to send.
        Now my can- dle's gone out, | and my fire is cold;
        o- pen up your door, please, | for the love of God.""",
    it="""
        Al chia- ro di lu- na, | a- mi- co Pier- rot,
        pre- sta- mi la pen- na | per scri- ve- re~un po'.
        La can- de- la~è spen- ta, | fuo- co più non ho.
        A- pri- mi la por- ta | per a- mor del ciel.""",
    lb="""
        Hei am klo- re Mound- schäin, | léi- we Frënd Pier- rot,
        léin mer dach deng Fie- der | fir e klengt Wuert bloss.
        Meng Käerz, déi ass aus- gaang, | Fei- er hunn ech keent.
        Maach mer op deng Dier dach, | fir d'Léift vum Här- gott.""",
    de="""
        In dem hel- len Mond- schein, | lie- ber Freund Pier- rot,
        leih mir dei- ne Fe- der, | schrei- ben möcht ich so.
        Aus ist mei- ne Ker- ze, | Feu- er hab ich keins.
        Lass mich ein, ich bit- te, | Gott zu- lieb, mach auf!""",
    zh="""
        月 光 多 么 明 亮， | 好 友 皮 埃 罗，
        请 你 借 我 支 笔， | 让 我 写 句 话。
        我 的 蜡 烛 灭 了， | 家 里 没 有 火。
        请 你 把 门 打 开， | 求 你 行 行 好。""",
  ),
  niveaux={
    # la main gauche roule ; le chant monte d'une octave pour lui laisser la place
    8: dict(pedale=True,
      md=r"""
        c''4\mf c'' c'' d'' | e''2 d'' | c''4 e'' d'' d'' | c''1 |
        c''4 c'' c'' d'' | e''2 d'' | c''4 e'' d'' d'' | c''1 |
        d''4\p d'' d'' d'' | a'2 a' | d''4 c'' b' a' | g'1 |
        c''4\mf c'' c'' d'' | e''2 d'' | c''4 e'' d'' d'' | c''1""",
      mg=r"""
        c8 g e g c g e g | c8 g e g b, g d g | c8 g e g b, g f g | c8 g e g c2 |
        c8 g e g c g e g | c8 g e g b, g d g | c8 g e g b, g f g | c8 g e g c2 |
        b,8 g d g b, g d g | c8 a fis a c a fis a | b,8 g d g c a fis a | b,8 g d g <b, f g>2 |
        c8 g e g c g e g | c8 g e g b, g d g | c8 g e g b, g f g | c8 g e g <c e g>2"""),
    # grands arpèges, le chant doublé à la tierce ou à la sixte
    9: dict(pedale=True,
      md=r"""
        <e' c''>4\mf <e' c''> <e' c''> <f' d''> | <g' e''>2 <g' b' d''> | <e' c''>4 <g' e''> <f' d''> <f' d''> | <e' g' c''>1 |
        <e' c''>4 <e' c''> <e' c''> <f' d''> | <g' e''>2 <g' b' d''> | <e' c''>4 <g' e''> <f' d''> <f' d''> | <e' g' c''>1 |
        <b' d''>4\p <b' d''> <b' d''> <b' d''> | <fis' a'>2 <fis' a'> | <b' d''>4 <a' c''> <fis' b'> <fis' a'> | <b d' g'>1 |
        <e' c''>4\f <e' c''> <e' c''> <f' d''> | <g' e''>2 <g' b' d''> | <e' c''>4 <g' e''> <f' d''> <f' d''> | <e' g' c''>1""",
      mg=r"""
        c,8 g, c e g e c g, | c,8 g, c e g,, d, g, b, | c,8 g, c e g,, d, f, b, | c,8 g, c e g e c4 |
        c,8 g, c e g e c g, | c,8 g, c e g,, d, g, b, | c,8 g, c e g,, d, f, b, | c,8 g, c e g e c4 |
        g,,8 d, g, b, d b, g, d, | d,8 a, c fis a fis c a, | g,,8 d, g, b, d, a, c fis | g,,8 d, g, b, d b, g, f, |
        c,8 g, c e g e c g, | c,8 g, c e g,, d, g, b, | c,8 g, c e g,, d, f, b, | c,8 g, c e <c, g, c>2"""),
    # Concert : un prélude de clair de lune, le thème en sixtes, puis en octaves ; le milieu chanté par la main gauche
    # sous une boîte à musique ; le retour à pleines mains et un écho très haut pour finir
    10: dict(tempo=96, intro=8, pedale=True,
      md=r"""
        g''8\p e'' c'' g' e' g' c'' e'' | d''8 b' g' f' <b d' g'>2 |
        <e' c''>4\mf <e' c''> <e' c''> <f' d''> | <g' c'' e''>2 <g' b' d''> | <e' c''>4 <g' e''> <f' d''> <f' d''> | <e' g' c''>2 g''16\< e'' c'' g' e' c' d' b\! |
        <c' e' c''>4\f <c' e' c''> <c' e' c''> <d' f' d''> | <e' g' c'' e''>2 <d' g' b' d''> | <c' e' c''>4 <e' g' e''> <d' f' d''> <d' f' b' d''> | <c' e' g' c''>2 g'8\> c''16 e'' g'' c''' e''' g'''\! |
        g''16\p b'' d''' b'' g'' b'' d''' b'' g'' b'' d''' b'' g'' b'' d''' b'' | fis''16 a'' d''' a'' fis'' a'' d''' a'' fis'' a'' c''' a'' fis'' a'' c''' a'' |
        g''16 b'' d''' b'' g'' b'' d''' b'' fis'' a'' c''' a'' fis'' a'' c''' a'' | g''16 b'' d''' b'' g'' b'' d''' g''' g'''16\< f''' d''' b'' g'' f'' d'' b'\! |
        <c'' e'' g'' c'''>4\ff <c'' e'' c'''> <c'' e'' c'''> <d'' f'' d'''> | <e'' g'' c''' e'''>2 <d'' g'' b'' d'''> | <c'' f'' a'' c'''>4 <e'' g'' c''' e'''> <d'' f'' b'' d'''> <d'' f'' b'' d'''> | <c'' e'' g'' c'''>1 |
        <e'' c'''>4\p <g'' e'''> <f'' d'''> <f'' d'''> | <e'' c'''>2 g''8 c''' e''' g''' | <c''' e''' g''' c''''>1\pp""",
      mg=r"""
        <c g>1 | <g, d f>1 |
        c8 g c' g c g c' g | c8 g c' g b, g d' g | a,8 e c' e g, f b f | c8 g c' g c2 |
        c,16 g, c e g e c g, c,16 g, c e g e c g, | c,16 g, c e g e c g, g,,16 d, g, b, d b, g, d, | a,,16 e, a, c e c a, e, g,,16 d, g, b, f b, g, d, | c,16 g, c e g e c g, <c, g, c>2 |
        <g d'>4 d' d' d' | <d fis a>2 <c fis a> | <g d'>4 c' <d fis b> a | <g, d g>2 <g,, g,>2 |
        c,16 g, c e g c' e' c' a,,16 e, a, c e a c' a | c,16 g, c e g c' e' c' g,,16 d, g, b, d g b g | f,,8 <f, c f> g,,8 <g, c e> g,,8 <g, b, f> g,,8 <g, b, f> | c,16 g, c e g c' e' c' <c, g, c>2 |
        <c g>2 <g, f>2 | c,8 g, c e g2 | <c,, c,>1"""),
  },
)
