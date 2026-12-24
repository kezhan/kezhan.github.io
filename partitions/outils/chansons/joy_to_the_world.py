# Joy to the world (air « Antioch », Lowell Mason, 1839 ; paroles d'Isaac Watts, 1719)
MELODIE = """
    c''4 b'8. a'16 | g'4. f'8 | e'4 d'4 | c'4. g'8 |
    a'4. a'8 | b'4. b'8 | c''4. c''8 |
    c''8 b'8 a'8 g'8 | g'8. f'16 e'8 c''8 | c''8 b'8 a'8 g'8 | g'8. f'16 e'8 e'8 |
    e'8 e'8 e'8 e'16 f'16 | g'4. f'16 e'16 | d'8 d'8 d'8 d'16 e'16 | f'4. e'16 d'16 |
    c'8 c''4 a'8 | g'8. f'16 e'8 f'8 | e'4 d'4 | c'2"""
DOIGTS = """5 4 3 2 1 3 2 1 2 3 3 4 4 5 5
    5 4 3 2 3 2 1 5 5 4 3 2 3 2 1 2
    2 2 2 2 3 4 3 2 2 2 2 2 3 4 3 2
    1 5 3 2 1 3 4 3 2 1"""

CHANSON = dict(
  titre='Joy to the world',
  dessin='🎉',
  origine='en',
  mesure='2/4',
  tempo=80,  # noires par minute
  debut=8,  # niveau 1 : « Joy to the world, the Lord is come »
  melodie=MELODIE,
  doigts=DOIGTS,
  # sous cinq doigts (do-sol) : le do aigu et le si deviennent sol (do grave pour « King »), le la devient fa ou sol
  cinq_doigts="""
    g'4 g'8. g'16 | g'4. f'8 | e'4 d'4 | c'4. g'8 |
    f'4. f'8 | g'4. g'8 | c'4. g'8 |
    g'8 g'8 g'8 g'8 | g'8. f'16 e'8 g'8 | g'8 g'8 g'8 g'8 | g'8. f'16 e'8 e'8 |
    e'8 e'8 e'8 e'16 f'16 | g'4. f'16 e'16 | d'8 d'8 d'8 d'16 e'16 | f'4. e'16 d'16 |
    c'8 g'4 f'8 | g'8. f'16 e'8 f'8 | e'4 d'4 | c'2""",
  accords="""
    C*2 | C*2 | C*1 G7*1 | C*2 | F*2 | G*2 | C*2 |
    C*2 | C*2 | C*2 | C*2 | C*2 | C*2 | G7*2 | G7*2 |
    C*1 F*1 | C*2 | C*1 G7*1 | C*2""",
  paroles=dict(
    en="""
        Joy to the | world, the | Lord is | come! Let | earth re- | ceive her | King; let |
        ev- _ 'ry _ | heart _ _ pre- | pare _ him _ | room, _ _ and |
        heav'n and na- ture _ | sing, and _ | heav'n and na- ture _ | sing, and _ |
        hea- ven, and | hea- ven, and _ | na- ture | sing.""",
    fr="""
        Joie sur la | terre~! Le | Sei- gneur | vient~! Ac- | cueil- lons | no- tre | Roi~! Que |
        cha- _ que _ | cœur _ _ lui | fas- _ se _ | place, _ _ que |
        chan- tent ciel et _ | terre, que _ | chan- tent ciel et _ | terre, que _ |
        chan- tent, que | chan- tent le _ | ciel, la | terre~!""",
    it="""
        Gio- ia nel | mon- do, | vie- ne~il | Re~! Ac- | co- gli~il | tuo Si- | gnor~! O- |
        gni _ cuo- _ | re _ _ gli | fac- _ cia _ | po- _ sto, e~il |
        cie- lo can- te- _ | rà, la _ | ter- ra can- te- _ | rà, e _ |
        cie- lo~e ter- | ra can- te- _ | ran- no~in | cor.""",
    lb="""
        Freed fir d'ganz | Welt, den | Här ass | do~! Welt, | huel däi | Kin- nek | un~! Maacht |
        all _ är _ | Häer- _ _ zer | fir _ hien _ | op, _ _ an |
        Äerd an Him- mel _ | séngt, an _ | Äerd an Him- mel _ | séngt, an _ |
        d'Äerd an den | Him- mel an _ | al- les | séngt.""",
    de="""
        Freu- e dich, | Welt, der | Herr ist | da! Nimm | dei- nen | Kö- nig | an! In |
        je- _ dem _ | Her- _ _ zen | sei _ ihm _ | Raum, _ _ und |
        Erd und Him- mel _ | singt, und _ | Erd und Him- mel _ | singt, und _ |
        Er- de und | Him- mel und _ | al- les | singt.""",
    zh="""
        普 世 欢 | 腾， 救 | 主 下 | 降， 大 | 地 接 | 她 君 | 王； 惟 |
        愿 _ 众 _ | 心 _ _ 预 | 备 _ 地 _ | 方， _ _ 诸 |
        天 万 物 歌 _ | 唱， 诸 _ | 天 万 物 歌 _ | 唱， 诸 _ |
        天， 诸 _ | 天， _ 万 _ | 物 歌 | 唱。""",
  ),
  niveaux={
    # basse d'Alberti en croches, avec des renversements pour que la main bouge peu
    8: dict(pedale=True, doigts=DOIGTS, md=MELODIE,
      mg=r"""
        c8 g e g | c8 g e g | c8 g b, g | c8 g e g |
        c8 a f a | b,8 g d g | c8 g e g |
        c8 g e g | e8 g c g | c8 g e g | e8 g c g |
        c8 g e g | e8 g c g | b,8 g f g | b,8 g d g |
        c8 g c a | c8 g e g | c8 g b, g | <c e g>2"""),
    # le chant une octave plus haut, doublé à la tierce et à la sixte ; de grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        <e'' c'''>4\f b''8. a''16 | <e'' g''>4. f''8 | <c'' e''>4 <b' d''>4 | <e' g' c''>4. g''8 |
        <c'' a''>4. a''8 | <d'' b''>4. b''8 | <e'' g'' c'''>4. c'''8 |
        <e'' c'''>8\mf <d'' b''> <c'' a''> <b' g''> | <c'' g''>8. <a' f''>16 <g' e''>8 c'''8 | <e'' c'''>8 <d'' b''> <c'' a''> <b' g''> | <c'' g''>8. <a' f''>16 <g' e''>8 e''8 |
        <c'' e''>8 <c'' e''> <c'' e''> e''16 f'' | <e'' g''>4. f''16 e'' | <b' d''>8 <b' d''> <b' d''> d''16 e'' | <d'' f''>4. e''16\< d'' |
        <e' c''>8\f <e'' c'''>4 <c'' a''>8 | <e'' g''>8. f''16 <c'' e''>8 f''8 | <c'' e''>4 <b' d''>4 | <e' g' c''>2""",
      mg=r"""
        c,8 g, c e | c,8 g, c e | c,8 g, g,, f, | c,8 g, c e |
        f,8 c f a | g,8 d g b | c,8 g, c e |
        c,8 g, c e | e,8 g, c g, | a,,8 e, a, c | g,,8 g, c e |
        c,8 g, c e | c,8 g, e c | g,,8 d, f, b, | g,,8 f, b, d |
        c,8 g, c f, | g,,8 g, c e | g,8 e g, f | c,8 g, c4"""),
    # Concert : fanfare d'introduction, thème en grands accords sur des basses en octaves, « Let every heart » en sixtes
    # avec son écho à l'aigu, « heaven and nature sing » qui se répond du grave à l'aigu, et une coda qui reprend la gamme du début
    10: dict(tempo=84, intro=8, pedale=True,
      md=r"""
        <e' g' c''>8.\f <e' g' c''>16 <e' g' c''>4 | c''16 b' a' g' f' e' d' c' | <f' a' c''>8. <f' a' c''>16 <f' a' d''>4 | <d' g' b'>4 <d' f' g' b'>4-> |
        <e' g' c''>4\f <d' g' b'>8. a'16 | <c' e' g'>4. f'8 | <g c' e'>4 <g b d'>4 | <e g c'>4. g'8 |
        <c' f' a'>4. <c' f' a'>8 | <d' g' b'>4. <d' g' b'>8 | <e' g' c''>4. c''8\p |
        <e' c''>8 <d' b'> <c' a'> <b g'> | <c' g'>8. <a f'>16 <g e'>8 c'''8 | <e'' c'''>8\pp <d'' b''> <c'' a''> <b' g''> | <c'' g''>8. <a' f''>16 <g' e''>8 e'8\mf |
        <g c' e'>8 <g c' e'> <g c' e'> e'16 f' | <c' e' g'>4. f''16 e'' | <f' b' d''>8 <f' b' d''> <f' b' d''> d''16 e'' | <g' b' d'' f''>4. e''16\< d'' |
        c''8\f <c'' e'' g'' c'''>4 <c'' f'' a''>8 | <c'' e'' g''>8. f''16 <g' c'' e''>8 <a' c'' f''>8 | <g' c'' e''>4 <f' g' b' d''>4 | <e' g' c''>4 c''16\< e'' g'' c''' |
        <e'' g'' c'''>4->\ff <d'' g'' b''>8. <c'' a''>16 | <c'' e'' g''>4. <a' c'' f''>8 | <g' c'' e''>4 <f' g' b' d''>4 | <e' g' c''>4 <e'' g'' c'''>4 | <c'' e'' g'' c'''>2\fermata""",
      mg=r"""
        <c, c>4 <c g>4 | <c, g,>2 | <f,, f,>4 <f, c>4 | <g,, g,>2 |
        <c, c>4 <g,, g,>4 | <e, e>4. <d, d>8 | <c, c>4 <g,, g,>4 | <c, g, c>4. r8 |
        f,16 c f a f a f c | g,16 d g b g b g d | c16 e g c' g e c g, |
        c8 g e g | c8 e g,4 | \clef treble c'8 g' e' g' | c'8 e' g4 \clef bass |
        <c, c>4 <c, c>4 | c,16 g, c e g e c g, | <g,, g,>4 <g,, g,>4 | g,,16 d, g, b, d b, g, d, |
        <c, c>4. <f,, f,>8 | <g,, g,>4 <a,, a,>8 <f,, f,>8 | <g,, g,>4 <g,, g,>4 | <c, c>4 <c g>4 |
        <c, c>4 <g,, g,>4 | <e, e>4. <f, f>8 | <g, g>4 <g,, g,>4 | <c, g, c>4 <c g c'>4 | <c,, c,>2\fermata"""),
  },
)
