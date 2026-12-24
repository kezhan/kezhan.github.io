# Away in a manger (l'air de William J. Kirkpatrick, « Cradle Song », 1895)
CHANSON = dict(
  titre='Away in a manger',
  dessin='🌾',
  origine='en',
  mesure='3/4',
  levee=1,  # en noires
  tempo=96,  # noires par minute
  debut=13,  # niveau 1 : la première phrase
  melodie="""
    g4 | c'4 c'4 d'8( e'8) | c'4 c'4 e'8( f'8) | g'4 g'4 a'4 |
    f'2 d'8( e'8) | f'4 f'4 g'4 | e'4 e'4 c'8( e'8) | d'4 a4 c'4 |
    b2 g4 | c'4 c'4 d'8( e'8) | c'4 c'4 e'8( f'8) | g'4 g'4 a'4 |
    f'2 d'8( e'8) | f'4 f'4 g'4 | e'4 e'4 c'8( e'8) | d'4 a4 b4 |
    c'2 r4""",
  doigts="1 1 1 2 3 1 1 2 3 4 4 5 3 1 2 3 3 4 3 3 1 3 5 2 4 3 1 1 1 2 3 1 1 2 3 4 4 5 3 1 2 3 3 4 3 3 1 3 5 2 3 4",
  # sous cinq doigts (do-sol) : le sol grave monte d'une octave, le la devient sol, les fins de phrase restent autour de ré
  cinq_doigts="""
    g'4 | c'4 c'4 d'8( e'8) | c'4 c'4 e'8( f'8) | g'4 g'4 g'4 |
    f'2 d'8( e'8) | f'4 f'4 g'4 | e'4 e'4 c'8( e'8) | d'4 d'4 c'4 |
    d'2 g'4 | c'4 c'4 d'8( e'8) | c'4 c'4 e'8( f'8) | g'4 g'4 g'4 |
    f'2 d'8( e'8) | f'4 f'4 g'4 | e'4 e'4 c'8( e'8) | d'4 e'4 d'4 |
    c'2 r4""",
  accords="""
    N*1 | C*3 | C*3 | C*3 | F*3 | G7*3 | C*3 | Dm*3 |
    G*3 | C*3 | C*3 | C*3 | F*3 | G7*3 | C*3 | Dm*2 G7*1 |
    C*3""",
  paroles=dict(
    fr="""
        Cou- | ché dans la _ | crè- che, sans _ | lit ni ber- | ceau,
        le _ | doux en- fant | Jé- sus s'en- _ | dort, bien au | chaud.
        Là- | haut les é- _ | toi- les re- _ | gar- dent sans | bruit
        Jé- _ | sus en- dor- | mi sur la _ | pail- le, la | nuit.""",
    en="""
        A- | way in a _ | man- ger, no _ | crib for a | bed,
        the _ | lit- tle Lord | Je- sus laid _ | down his sweet | head.
        The | stars in the _ | bright sky looked _ | down where he | lay,
        the _ | lit- tle Lord | Je- sus a- _ | sleep on the | hay.""",
    it="""
        Lag- | giù nel- la _ | stal- la, sul _ | fie- no~il Si- | gnor,
        ri- _ | po- sa tran- | quil- lo Ge- _ | sù Re- den- | tor.
        Le | stel- le dal _ | cie- lo lo _ | stan- no~a guar- | dar,
        Ge- _ | sù Bam- bi- | nel- lo con- _ | ti- nua~a so- | gnar.""",
    lb="""
        Am | Stall, do am _ | Krëpp- chen, op _ | Hee an op | Stréi,
        schléift _ | Je- sus, dat | Kënd- chen, ganz _ | ou- ni Ge- | schréi.
        All | Stä- ren um _ | Him- mel, déi _ | kuc- ken him | no,
        dem _ | Kënd- chen am | Krëpp- chen, dat _ | schléift rou- eg | do.""",
    de="""
        Im | Stall in der _ | Krip- pe, auf _ | Heu und auf | Stroh,
        schläft _ | Je- sus, der | Hei- land, so _ | fried- lich und | froh.
        Die | Ster- ne am _ | Him- mel, sie _ | schau- en ihm | zu,
        dem _ | Kind in der | Krip- pe, in _ | se- li- ger | Ruh.""",
    zh="""
        在 | 小 小 马 _ | 槽 里， 没 _ | 有 床 和 | 被，
        小 _ | 小 的 主 | 耶 稣， 低 _ | 头 甜 甜 | 睡。
        天 | 上 明 亮 _ | 星 星， 静 _ | 静 地 守 | 望，
        小 _ | 小 的 主 | 耶 稣， 睡 _ | 在 干 草 | 上。""",
  ),
  niveaux={
    # la main gauche berce en croches, toujours sous le chant
    8: dict(pedale=True,
      md=r"""
        g4\mp | c'4 c'4 d'8( e'8) | c'4 c'4 e'8( f'8) | g'4 g'4 a'4 |
        f'2 d'8( e'8) | f'4 f'4 g'4 | e'4 e'4 c'8( e'8) | d'4 a4 c'4 |
        b2 g4 | c'4\mf c'4 d'8( e'8) | c'4 c'4 e'8( f'8) | g'4 g'4 a'4 |
        f'2 d'8( e'8) | f'4 f'4 g'4 | e'4\> e'4 c'8( e'8) | d'4 a4 b4 |
        c'2\p r4""",
      mg=r"""
        r4 | c8 g e g e g | c8 g e g e g | c8 g e g f a |
        f8 c' a c' a c' | g8 d' b d' b d' | c8 g e g e g | a,8 d f d f d |
        g,8 d b, d b, d | c8 g e g e g | c8 g e g e g | c8 g e g f a |
        f8 c' a c' a c' | g8 d' b d' b d' | c8 g e g e g | a,8 d f d g, f |
        c8 g e g c4"""),
    # grands arpèges, le chant une octave plus haut, doublé à la sixte ou à la tierce
    9: dict(pedale=True,
      md=r"""
        g'4\mp | <e' c''>4 c''4 d''8( e''8) | <e' c''>4 c''4 e''8( f''8) | <e'' g''>4 <e'' g''>4 <f'' a''>4 |
        <a' f''>2 d''8( e''8) | <b' f''>4 f''4 <b' g''>4 | <c'' e''>4 e''4 c''8( e''8) | <f' d''>4 a'4 c''4 |
        <d' b'>2 g'4 | <e' c''>4\mf c''4 d''8( e''8) | <e' c''>4 c''4 e''8( f''8) | <e'' g''>4 <e'' g''>4 <f'' a''>4 |
        <a' f''>2 d''8( e''8) | <b' f''>4 f''4 <b' g''>4 | <c'' e''>4\> e''4 c''8( e''8) | <f' d''>4 a'4 <f' b'>4 |
        <e' g' c''>2\p r4""",
      mg=r"""
        r4 | c,8 g, e g c' g | c,8 g, e g c' g | c,8 g, e g c' g |
        f,8 c a c' a c | g,8 d f b f d | c,8 g, e g c' g | d,8 a, f a f a, |
        g,8 d g b g d | c,8 g, e g c' g | a,,8 e, c e a e | c,8 g, e g c' g |
        f,8 c a c' a c | g,8 d f b f d | c,8 g, e g c' g | d,8 a, f a g, f |
        c,8 g, e g c'4"""),
    # Concert : la dernière phrase en boîte à musique pour commencer, le chant tendre puis en octaves
    # sur des triolets, et la dernière phrase qui revient de très haut pour finir
    10: dict(intro=12, pedale=True,
      md=r"""
        r4 |
        \ottava #1 <d''' f'''>4\p( <d''' f'''> <b'' g'''>) | <c''' e'''>4( <c''' e'''> c'''8 e''') |
        <f'' d'''>4( a'' <f'' b''>) | <e'' c'''>2 \ottava #0 g'4\mp |
        <e' c''>4 c'' d''8( e'') | <e' c''>4 c'' e''8( f'') | <c'' e'' g''>4 <c'' g''> <c'' f'' a''> |
        <a' c'' f''>2 d''8( e'') | <b' d'' f''>4 f'' <b' d'' g''> | <g' c'' e''>4 e'' c''8( e'') |
        <f' a' d''>4 a' <fis' c''> | <d' g' b'>2 g'4 |
        \ottava #1 <c'' e'' c'''>4\mf <c'' c'''> <d'' d'''>8( <e'' e'''>) | <c'' e'' c'''>4 <c'' c'''> <e'' e'''>8( <f'' f'''>) |
        <g'' c''' e''' g'''>4\< <g'' g'''> <a'' c''' f''' a'''>\! | <f'' a'' c''' f'''>2\f <d'' d'''>8( <e'' e'''>) |
        <f'' b'' d''' f'''>4 <f'' f'''> <g'' b'' d''' g'''> | <e'' g'' c''' e'''>4\> <e'' e'''> <c'' c'''>8( <e'' e'''>) |
        <d'' f'' a'' d'''>4 <a' a''> <b' d'' f'' b''>\! | <c'' e'' g'' c'''>2\mp d'''8\pp( e''') |
        <b'' f'''>4 f''' <b'' g'''> | <c''' e'''>4 e''' c'''8( e''') |
        <f'' d'''>4 a'' <f'' b''> | <e'' g'' c'''>2. |
        c'''8\pp( e''' g''') c''''4.\fermata""",
      mg=r"""
        r4 |
        g8( d' f' d' f' d') | c8( g e' g e' g) | f8( a d' a) g( f') | c8( g c' e') g,4 |
        c8 g c' e' c' g | a,8 e c' e c' e | e8 c' g c' f c' |
        f,8 c f a c' a | g,8 d f b d' b | c8 g c' e' a, e |
        d8 a d' a d c' | g,8 d g b d' f' |
        \tuplet 3/2 { c,8 g, e } \tuplet 3/2 { g c' e' } \tuplet 3/2 { c' g e } |
        \tuplet 3/2 { a,,8 e, c } \tuplet 3/2 { e a c' } \tuplet 3/2 { a e c } |
        \tuplet 3/2 { e,8 c g } \tuplet 3/2 { c' e' g' } \tuplet 3/2 { f, c a } |
        \tuplet 3/2 { f,8 c a } \tuplet 3/2 { c' f' a' } \tuplet 3/2 { f' c' a } |
        \tuplet 3/2 { g,8 d b } \tuplet 3/2 { d' f' b' } \tuplet 3/2 { f' d' b } |
        \tuplet 3/2 { c8 g e' } \tuplet 3/2 { g' e' c' } \tuplet 3/2 { a, e c' } |
        \tuplet 3/2 { d8 a f' } \tuplet 3/2 { a f d } \tuplet 3/2 { g, d f } |
        \tuplet 3/2 { c,8 g, e } \tuplet 3/2 { g c' e' } g'4 |
        g8( d' f' d' f' d') | c8( g e' g e' g) | f8( a d' a) <g, f>4 | c,8( g, e g c' e') |
        <c g c'>2.\arpeggio\fermata"""),
  },
)
