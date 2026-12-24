# Douce nuit (Stille Nacht, Franz Xaver Gruber, 1818 ; paroles de Joseph Mohr)
CHANSON = dict(
  titre='Douce nuit',
  dessin='🌟',
  origine='fr',
  mesure='3/4',
  tempo=88,  # noires par minute
  debut=14,  # niveau 1 : les quatre premiers vers
  melodie="""
    g'4. a'8 g'4 | e'2. | g'4. a'8 g'4 | e'2. |
    d''2 d''4 | b'2. | c''2 c''4 | g'2. |
    a'2 a'4 | c''4. b'8 a'4 | g'4. a'8 g'4 | e'2. |
    a'2 a'4 | c''4. b'8 a'4 | g'4. a'8 g'4 | e'2. |
    d''2 d''4 | f''4. d''8 b'4 | c''2. | e''2. |
    c''4 g'4 e'4 | g'4. f'8 d'4 | c'2.~ | c'2.""",
  doigts="3 4 3 1 3 4 3 1 5 5 3 4 4 1 3 3 5 4 3 2 3 2 1 3 3 5 4 3 2 3 2 1 3 3 5 3 1 2 4 5 3 1 5 4 2 1",
  cinq_doigts="""
    g'4. g'8 g'4 | e'2. | g'4. g'8 g'4 | e'2. |
    d'2 d'4 | d'2. | c'2 c'4 | g'2. |
    f'2 f'4 | g'4. g'8 f'4 | g'4. g'8 g'4 | e'2. |
    f'2 f'4 | g'4. g'8 f'4 | g'4. g'8 g'4 | e'2. |
    d'2 d'4 | f'4. d'8 d'4 | c'2. | e'2. |
    g'4 g'4 e'4 | g'4. f'8 d'4 | c'2.~ | c'2.""",
  accords="""
    C*3 | C*3 | C*3 | C*3 | G7*3 | G7*3 | C*3 | C*3 |
    F*3 | F*3 | C*3 | C*3 | F*3 | F*3 | C*3 | C*3 |
    G7*3 | G7*3 | C*3 | C*3 | C*3 | G7*3 | C*3 | C*3""",
  paroles=dict(
    fr="""
        Dou- _ ce nuit, | sain- _ te nuit~! | Tout s'en- dort | sans un bruit.
        Seuls ses deux pa- rents veil- lent sur lui,
        doux en- fant bou- clé, tout en- dor- mi.
        Dors en cé- les- te paix, _ | dors _ en cé- les- te paix~!""",
    en="""
        Si- _ lent night, | ho- _ ly night~! | All is calm, | all is bright
        round yon Vir- _ gin Mo- ther and Child.
        Ho- ly In- fant so ten- der and mild,
        sleep in hea- ven- ly peace, _ | sleep _ in hea- ven- ly peace~!""",
    it="""
        Dol- ce not- te, | san- ta not- te~! | Dor- me già | o- gni cuor.
        San- ti spo- si lo ve- glia- no~an- cor,
        bel bam- bi- no dai ric- cio- li d'or.
        Dor- mi~in pa- ce, Ge- sù, _ | dor- _ mi~in pa- ce, Ge- sù~!""",
    lb="""
        Rou- _ eg Nuecht, | hel- _ leg Nuecht~! | Al- les schléift, | een- sam waacht
        just déi zwee, d'hel- legt El- te- re- puer.
        Léi- we Bouf mat ge- krau- sel- ten Hoer,
        schlof an himm- le- scher Rou, _ | schlof _ an himm- le- scher Rou~!""",
    de="""
        Stil- _ le Nacht, | hei- li- ge Nacht~! | Al- les schläft, | ein- sam wacht
        nur das trau- te, hoch- hei- li- ge Paar.
        Hol- der Kna- be im lo- cki- gen Haar,
        schlaf in himm- li- scher Ruh, _ | schlaf _ in himm- li- scher Ruh~!""",
    zh="""
        平 _ 安 夜， | 圣 _ 善 夜！ | 万 暗 中， | 光 华 射，
        照 着 圣 母 也 照 着 圣 婴，
        多 少 慈 祥 也 多 少 天 真，
        静 享 天 赐 安 眠， _ | 静 _ 享 天 赐 安 眠。""",
  ),
  niveaux={
    # La main gauche égrène l'accord comme une guitare (la première « Stille Nacht » fut accompagnée à la guitare)
    8: dict(pedale=True,
      md=r"""
        g'4.\p a'8 g'4 | e'2. | g'4. a'8 g'4 | e'2. |
        d''2\mf d''4 | b'2. | c''2 c''4 | g'2. |
        a'2\p a'4 | c''4. b'8 a'4 | g'4. a'8 g'4 | e'2. |
        a'2 a'4 | c''4. b'8 a'4 | g'4. a'8 g'4 | e'2. |
        d''2\mf d''4 | f''4. d''8 b'4 | c''2. | e''2. |
        c''4\p g'4 e'4 | g'4. f'8 d'4 | c'2.~ | c'2.""",
      mg=r"""
        c8 g c' e' c' g | c8 g c' g e g | c8 g c' e' c' g | c8 g c' g e g |
        g,8 d g b g d | g,8 f g b g f | c8 g c' e' c' g | c8 g c' e' c' g |
        f,8 c f a f c | f,8 c f a f c | c8 g c' e' c' g | c8 g c' g e g |
        f,8 c f a f c | f,8 c f a f c | c8 g c' e' c' g | c8 g c' g e g |
        g,8 d g b g d | g,8 f g b g f | c8 g c' e' c' g | c8 g c' e' c' g |
        c8 g c' g c' g | g,8 d f b f d | c8 g e g e g | <c, c>2."""),
    # Le chant en tierces et en sixtes, grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        <e' g'>4.\p <f' a'>8 <e' g'>4 | <c' e'>2. | <e' g'>4. <f' a'>8 <e' g'>4 | <c' e'>2. |
        <f' d''>2\mf <f' d''>4 | <d' b'>2. | <e' c''>2 <e' c''>4 | <e' g'>2. |
        <f' a'>2\p <f' a'>4 | <a' c''>4. <g' b'>8 <f' a'>4 | <e' g'>4. <f' a'>8 <e' g'>4 | <c' e'>2. |
        <f' a'>2 <f' a'>4 | <a' c''>4. <g' b'>8 <f' a'>4 | <e' g'>4. <f' a'>8 <e' g'>4 | <c' e'>2. |
        <f' d''>2\mf <f' d''>4 | <b' f''>4. <f' d''>8 <d' b'>4 | <e' g' c''>2. | <g' c'' e''>2. |
        <e' c''>4\p <e' g'>4 <c' e'>4 | <d' g'>4. <d' f'>8 <b d'>4 | c'2.~ | c'2.""",
      mg=r"""
        c,8 g, e g e g, | c,8 g, c e g e | c,8 g, e g e g, | c,8 g, c e g e |
        g,,8 d, b, f b, d, | g,,8 d, g, b, d f | c,8 g, e g e g, | c,8 g, c e g e |
        f,,8 c, a, c a, c, | f,,8 c, f, a, c a, | c,8 g, e g e g, | c,8 g, c e g e |
        f,,8 c, a, c a, c, | f,,8 c, f, a, c a, | c,8 g, e g e g, | c,8 g, c e g e |
        g,,8 d, b, f b, d, | g,,8 d, g, b, d f | c,8 g, e g c' g | c,8 g, e g c' g |
        c,8 g, e g e g, | g,,8 d, g, b, g, d, | c,8 g, c e g e | <c, c>2."""),
    # Concert : une introduction venue de la fin du chant, le thème en tierces avec des échos de cloches,
    # puis en octaves, un sommet en grands accords, et une fin qui s'éteint dans l'aigu
    10: dict(tempo=84, intro=12, pedale=True,
      md=r"""
        <e'' c'''>4\p( <c'' g''>4 <g' e''>4 | <b' g''>4. <a' f''>8 <f' d''>4 | <e' c''>2.) | r2. |
        <e' g'>4.\mp( <f' a'>8 <e' g'>4 | <c' e'>4) e''8\pp( g'' e''4) | <e' g'>4.\mp( <f' a'>8 <e' g'>4 | <c' e'>4) c''8\pp( e'' c''4) |
        <f' b' d''>2\mf( <f' b' d''>4 | <d' g' b'>2.) | <e' g' c''>2( <e' g' c''>4 | <bes e' g'>2.) |
        <a' c'' f'' a''>2\mf( <a' c'' f'' a''>4 | <c'' f'' c'''>4. <b' b''>8 <a' c'' a''>4) | <g' c'' e'' g''>4.( <a' a''>8 <g' c'' g''>4 | <e' g' c'' e''>2.) |
        <a' c'' f'' a''>2( <a' c'' f'' a''>4 | <c'' f'' c'''>4. <b' b''>8 <a' c'' a''>4) | <g' c'' e'' g''>4.\<( <a' a''>8 <g' c'' g''>4 | <e' g' c'' e''>2.)\! |
        <d'' f'' b'' d'''>2\f( <d'' f'' b'' d'''>4 | <f'' b'' d''' f'''>4. <d'' d'''>8 <b' d'' f'' b''>4) | <e'' g'' c'''>2. | <e'' a'' c''' e'''>2.\> |
        <e'' c'''>4\mp( <c'' g''>4 <g' e''>4 | <b' g''>4. <a' f''>8 <f' d''>4 | <e' g' c''>2.~\p | <e' g' c''>2.) |
        \ottava #1 g'''4.\pp( a'''8 g'''4 | e'''2.) | \ottava #0 r8 c'8( e' g' c'' e'' | <e'' g'' c'''>2.)\fermata""",
      mg=r"""
        c8 g e' g e' g | g,8 f b f b f | c8 g c' g e g | c,8 g, e g c'4 |
        c,8 g, e g c' g | c,8 g, e g e g, | e,8 c g c' g c | a,,8 e, c e c e, |
        g,,8 d, b, f b, d, | g,,8 d, g, b, d f | c,8 g, e g c' g | c,8 g, c e g e |
        f,,8 c, a, c f c | f,,8 c, a, c f a | c,8 g, e g c' g | c,8 g, e g c' g |
        d,8 a, f a c' a | f,,8 c, a, c f a | c,8 g, e g c' g | c,8 g, e g e c |
        g,,8 d, b, f b d' | g,,8 d, b, f b f | c,8 g, e g c' e' | a,,8 e, c e a c' |
        g,8 e g c' g e | g,,8 d, b, f b, d, | c,8 g, e g c' g | c,8 g, e g c'4 |
        <c g c'>2. | <c f a>2. | <c, g, c>2. | <c,, c,>2."""),
  },
)
