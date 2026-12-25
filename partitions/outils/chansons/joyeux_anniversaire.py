# Joyeux anniversaire
CHANSON = dict(
  titre='Joyeux anniversaire',
  dessin='🎂',
  origine='fr',
  mesure='3/4',
  levee=1,  # en noires
  tempo=90,  # noires par minute
  debut=12,  # niveau 1 : les deux premières phrases
  melodie="""
    g8. g16 | a4 g4 c'4 | b2 g8. g16 | a4 g4 d'4 |
    c'2 g8. g16 | g'4 e'4 c'4 | b4 a4 f'8. f'16 | e'4 c'4 d'4 |
    c'2 r4""",
  doigts="1 1 2 1 4 3 1 1 2 1 5 4 1 1 5 3 1 3 2 4 4 3 1 2 1",
  # la main posée sur sol-la-si-do-ré : les deux premières phrases y tiennent telles quelles, la fin est repliée
  cinq_doigts="""
    g8. g16 | a4 g4 c'4 | b2 g8. g16 | a4 g4 d'4 |
    c'2 g8. g16 | d'4 d'4 c'4 | b4 a4 d'8. d'16 | c'4 c'4 d'4 |
    c'2 r4""",
  accords="""
    N*1 | C*3 | G*3 | G7*3 | C*3 | C*3 | G*1 F*2 | C*2 G7*1 |
    C*3""",
  paroles=dict(
    fr="""
        Joy- eux | an- ni- ver- | saire, joy- eux | an- ni- ver- | saire,
        joy- eux | an- ni- ver- | sai- re, joy- eux | an- ni- ver- | saire~!""",
    en="""
        Hap- py | birth- day to | you, hap- py | birth- day to | you,
        hap- py | birth- day, dear | friend, _ hap- py | birth- day to | you!""",
    it="""
        Tan- ti~au- | gu- ri a | te, tan- ti~au- | gu- ri a | te,
        tan- ti~au- | gu- ri fe- | li- ci, tan- ti~au- | gu- ri a | te!""",
    lb="""
        Zum Ge- | buerts- dag vill | Gléck, zum Ge- | buerts- dag vill | Gléck,
        zum Ge- | buerts- dag, mäi | léift Kand, zum Ge- | buerts- dag vill | Gléck!""",
    de="""
        Zum Ge- | burts- tag viel | Glück, zum Ge- | burts- tag viel | Glück,
        zum Ge- | burts- tag, lie- | bes Kind, zum Ge- | burts- tag viel | Glück!""",
    zh="""
        祝 你 | 生 日 快 | 乐， 祝 你 | 生 日 快 | 乐，
        祝 你 | 生 日 快 | 乐， _ 祝 你 | 生 日 快 | 乐！""",
  ),
  niveaux={
    # La main gauche roule : le chant monte d'une octave pour lui laisser la place
    8: dict(pedale=True,
      md=r"""
        g'8.\mf g'16 | a'4 g'4 c''4 | b'2 g'8. g'16 | a'4 g'4 d''4 |
        c''2 g'8.\< g'16 | g''4\f e''4 c''4 | b'4 a'4 f''8. f''16 | e''4\> c''4 d''4 |
        c''2\! r4""",
      mg=r"""
        r4 | c8 g e g e g | b,8 g d g d g | b,8 g f g f g |
        c8 g e g e g | c8 g e g e g | b,8 g c a f a | c8 g e g b, f |
        c8 g e g c4"""),
    # Grands arpèges : le chant doublé à la sixte, à la tierce, puis en octaves
    9: dict(pedale=True,
      md=r"""
        g'8.\mf g'16 | <e' a'>4 <e' g'>4 <e' g' c''>4 | <d' g' b'>2 g'8. g'16 | <f' a'>4 <f' g'>4 <f' b' d''>4 |
        <e' g' c''>2 g'8.\< g'16 | <g' c'' g''>4\f <e' g' e''>4 <c' e' c''>4 | <d' g' b'>4 <c' f' a'>4 <a' c'' f''>8. <a' c'' f''>16 | <g' c'' e''>4 <e' g' c''>4 <f' b' d''>4 |
        <e' g' c''>2 r4""",
      mg=r"""
        r4 | c,8 g, c e g e | g,,8 d, g, b, d b, | g,,8 d, g, b, f b, |
        c,8 g, c e g e | c,8 g, e g e g, | g,8 d f, c f a | g,,8 g, e g <g,, d, g,>4 |
        c,8 g, e g c'4"""),
    # Concert : une ouverture en arpèges, le thème en grands accords, une reprise en boîte à musique qui s'enfle, et la cascade finale
    10: dict(tempo=84, intro=12, pedale=True,
      md=r"""
        r4 | c'16\mp e' g' c'' e'' g'' c''' g'' e'' c'' g' e' | c'16 f' a' c'' f'' a'' c''' a'' f'' c'' a' f' |
        d'16\< f' a' d'' f'' a'' d''' a'' f'' d'' a' f'\! | <f' g' b' d''>2\fermata <g' g''>8.\f <g' g''>16 |
        <a' e'' a''>4 <g' e'' g''>4 <c'' e'' g'' c'''>4 | <b' d'' g'' b''>2 <g' g''>8. <g' g''>16 | <a' d'' f'' a''>4 <g' b' f'' g''>4 <d'' f'' b'' d'''>4 |
        <c'' e'' g'' c'''>2 <g' g''>8.\< <g' g''>16 | \ottava #1 <g'' c''' e''' g'''>4\ff <e'' g'' c''' e'''>4 \ottava #0 <c'' e'' bes'' c'''>4 |
        <b' d'' g'' b''>4 <a' c'' f'' a''>4 <f'' a'' d''' f'''>8. <f'' a'' d''' f'''>16 | <e'' g'' c''' e'''>4 <c'' e'' g'' c'''>4 <d'' f'' b'' d'''>4 |
        <c'' e'' g'' c'''>2 g''8.\p g''16 |
        a''8 c'' g'' c'' c''' e'' | b''8 g'' d'' g'' g''8. g''16 | a''8 d'' g'' d'' d''' f'' | c'''8 g'' e'' g'' <g' g''>8.\< <g' g''>16 |
        \ottava #1 <g'' c''' e''' g'''>4\ff <e'' g'' c''' e'''>4 \ottava #0 <c'' e'' g'' c'''>4 |
        <b' d'' g'' b''>4 <a' c'' f'' a''>4 <f'' a'' c''' f'''>8. <f'' a'' c''' f'''>16 | <e'' g'' c''' e'''>4 <c'' e'' g'' c'''>4 <d'' f'' b'' d'''>4\fermata |
        <c'' e'' g'' c'''>2. |
        \ottava #1 e'''16 c''' g'' e'' c''' g'' e'' c'' \ottava #0 g''16 e'' c'' g' | e''16 c'' g' e' c'' g' e' c' <b d' f' g'>4 |
        <c' e' g' c''>4-> r4 \ottava #1 <c''' e''' g''' c''''>4-> \ottava #0""",
      mg=r"""
        r4 | <c, c>2. | <c, c>2. |
        <d, d>2. | <g,, g,>2. |
        c,8 g, e g c' g | g,,8 d, g, b, d g | g,,8 d, g, b, f b, |
        c,8 g, c e g c' | <c, c>8 g e' g <e, bes, e>4 |
        g,8 d f, c f a | <g,, g,>4 <g c' e'>4 <g b f'>4 |
        c,8 g, c e g4 |
        \clef treble c'8 g' e' g' e' g' | b8 g' d' g' d' g' | b8 g' f' g' f' g' | c'8 g' e' g' \clef bass <g,, g,>4 |
        <c, c>4 <e, e>4 <g, g>4 |
        <g,, g,>4 <a,, a,>4 <f,, f,>4 | <g,, g,>4 <g c' e'>4 <g b f'>4 |
        c,8 g, c e g c' |
        <c, g, c>2. | <c, c>2 <g,, g,>4 |
        <c,, c,>4-> r4 <c, g, c>4->"""),
  },
)
