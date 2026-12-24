# Berceuse de Brahms (Wiegenlied, opus 49 n° 4 ; paroles du « Knaben Wunderhorn »)
DOIGTS = "1 1 3 1 1 3 1 2 5 4 3 3 2 1 2 3 1 1 2 3 1 2 4 3 2 4 5 1 1 5 3 1 5 3 1 2 3 4 3 1 1 5 3 1 5 3 1 4 3 2 1"
CHANSON = dict(
  titre='Berceuse de Brahms',
  dessin='🛌',
  origine='de',
  mesure='3/4',
  levee=1,  # en noires
  tempo=80,  # noires par minute
  debut=13,  # niveau 1 : « Guten Abend, gut' Nacht, mit Rosen bedacht »
  melodie="""
    e'8 e'8 | g'4. e'8 e'4 | g'4 r4 e'8 g'8 | c''4 b'4. a'8 |
    a'4 g'4 d'8 e'8 | f'4 d'4 d'8 e'8 | f'4 r4 d'8 f'8 | b'8 a'8 g'4 b'4 |
    c''4 r4 c'8 c'8 | c''2 a'8 f'8 | g'2 e'8 c'8 | f'4 g'4 a'4 |
    g'2 c'8 c'8 | c''2 a'8 f'8 | g'2 e'8 c'8 | f'4 e'4 d'4 |
    c'2 r4""",
  doigts=DOIGTS,
  cinq_doigts="""
    e'8 e'8 | g'4. e'8 e'4 | g'4 r4 e'8 g'8 | g'4 g'4. f'8 |
    f'4 e'4 d'8 e'8 | f'4 d'4 d'8 e'8 | f'4 r4 d'8 f'8 | g'8 f'8 e'4 d'4 |
    c'4 r4 c'8 c'8 | g'2 g'8 f'8 | g'2 e'8 c'8 | f'4 e'4 f'4 |
    g'2 c'8 c'8 | g'2 g'8 f'8 | g'2 e'8 c'8 | f'4 e'4 d'4 |
    c'2 r4""",
  accords="""
    N*1 | C*3 | C*3 | Dm*1 G7*2 | G7*3 | Dm*3 | G7*3 | G7*3 |
    C*3 | F*3 | C*3 | F*3 | C*3 | F*3 | C*3 | G7*3 |
    C*3""",
  paroles=dict(
    de="""
        Gu- ten | A- bend, gut' | Nacht, mit _ | Ro- sen be- | dacht, _
        mit _ | Näg- lein be- _ | steckt, schlupf _ | un- _ ter die | Deck':
        Mor- gen | früh, wenn Gott | will, wirst du | wie- der ge- | weckt,
        mor- gen | früh, wenn Gott | will, wirst du | wie- der ge- | weckt.""",
    fr="""
        Bon- ne | nuit, bon- ne | nuit, sous les | ro- ses blot- | ti, _
        pa- ré | d'œil- lets par- fu- | més, glis- se- | toi sous le du- | vet.
        Au ma- | tin, si Dieu | veut, tu te | ré- veil- le- | ras,
        au ma- | tin, si Dieu | veut, tu te | ré- veil- le- | ras.""",
    en="""
        Lul- la- | by and good | night, with _ | ro- ses be- | dight, _
        with _ | li- lies o'er- _ | spread is _ | ba- _ by's wee | bed.
        Lay thee | down now and | rest, may thy | slum- ber be | blessed,
        lay thee | down now and | rest, may thy | slum- ber be | blessed.""",
    it="""
        Buo- na | not- te, mio | ben, di _ | ro- se co- | per- to,
        di ga- | ro- fa- ni~in _ | fior, va' _ | sot- to~il tuo piu- | min.
        Al mat- | tin, se Dio | vuol, tu ti | ri- sve- glie- | rai,
        al mat- | tin, se Dio | vuol, tu ti | ri- sve- glie- | rai.""",
    lb="""
        Gud- den | O- wend, gutt | Nuecht, mat _ | Rou- se ge- | zéiert, _
        mat _ | Neel- cher ge- _ | spéckt, schlupp _ | séi- er an däi | Bett.
        A muer | fréi, wa Gott | wëll, da gëss | du nees er- | wächt,
        a muer | fréi, wa Gott | wëll, da gëss | du nees er- | wächt.""",
    zh="""
        晚 安， | 我 的 宝 | 贝， 玫 瑰 | 花 儿 陪 | 你 睡，
        丁 香 | 朵 朵 吐 芳 | 菲， 钻 进 | 暖 暖 小 棉 | 被。
        若 是 | 上 天 愿 | 意， 明 早 | 唤 你 醒 | 来，
        若 是 | 上 天 愿 | 意， 明 早 | 唤 你 醒 | 来。""",
  ),
  # 2e couplet : Georg Scherer (1849) ; en anglais la version traditionnelle
  couplets=[dict(
    de="""
        Gu- ten | A- bend, gut' | Nacht, von _ | Eng- lein be- | wacht, _
        die _ | zei- gen im _ | Traum dir _ | Christ- _ kind- leins | Baum.
        Schlaf nun | se- lig und | süß, schau im | Traum 's~Pa- ra- | dies,
        schlaf nun | se- lig und | süß, schau im | Traum 's~Pa- ra- | dies.""",
    fr="""
        Bon- ne | nuit, bon- ne | nuit, que les | an- ges, sans | bruit, _
        vien- nent | mon- trer dans ton | rêve le beau | sa- pin de No- | ël.
        Dors en | paix, dors heu- | reux, vois en | rê- ve les | cieux,
        dors en | paix, dors heu- | reux, vois en | rê- ve les | cieux.""",
    en="""
        Lul- la- | by and good | night, thy _ | mo- ther's de- | light, _
        bright _ | an- gels be- _ | side my _ | dar- _ ling a- | bide.
        They will | guard thee at | rest, thou shalt | wake on my | breast,
        they will | guard thee at | rest, thou shalt | wake on my | breast.""",
    it="""
        Buo- na | not- te, mio | ben, un _ | an- ge- lo | ve- glia,
        nel _ | so- gno ve- _ | drai l'a- _ | be- te di Ge- | sù.
        Dor- mi | ben, mio te- | sor, so- gna | lie- to il | ciel,
        dor- mi | ben, mio te- | sor, so- gna | lie- to il | ciel.""",
    lb="""
        Gud- den | O- wend, gutt | Nuecht, vum _ | En- gel be- | waacht, _
        dee _ | weist dir am _ | Dram dem _ | Chrëscht- _ kand säi | Bam.
        Schlof lo | gutt a schlof | séiss, kuck am | Dram d'Pa- ra- | dis,
        schlof lo | gutt a schlof | séiss, kuck am | Dram d'Pa- ra- | dis.""",
    zh="""
        晚 安， | 我 的 宝 | 贝， 天 使 | 轻 轻 把 | 你 陪，
        梦 中 | 为 你 来 指 | 点， 圣 诞 | 树 儿 多 么 | 美。
        睡 吧 | 睡 得 香 | 甜， 梦 里 | 看 见 天 | 堂，
        睡 吧 | 睡 得 香 | 甜， 梦 里 | 看 见 天 | 堂。""",
  )],
  niveaux={
    # La main gauche roule doucement, sans jamais quitter sa place
    8: dict(pedale=True, doigts=DOIGTS,
      md=r"""
        e'8\p( e' | g'4. e'8 e'4 | g'4) r e'8( g' | c''4 b'4. a'8 |
        a'4 g') d'8( e' | f'4 d' d'8 e' | f'4) r d'8\<( f' | b'8 a' g'4 b' |
        c''4)\! r c'8\mp( c' | c''2 a'8 f' | g'2) e'8( c' | f'4 g' a' |
        g'2) c'8\p( c' | c''2 a'8 f' | g'2) e'8\>( c' | f'4 e' d' |
        c'2)\! r4""",
      mg=r"""
        r4 | c8 g e g e g | c8 g e g e g | d8 a b, g f g |
        b,8 g f g f g | d8 a f a f a | b,8 g f g f g | g,8 g d g f g |
        c8 g e g e g | c8 a f a f a | c8 g e g e g | c8 a f a f a |
        c8 g e g e g | c8 a f a f a | c8 g e g e g | b,8 g f g f g |
        c8 e g e c4"""),
    # Grands arpèges à gauche, le chant doublé en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        e'8\p( e' | <e' g'>4. <c' e'>8 <c' e'>4 | <e' g'>4) r e'8( g' | <a' c''>4 <g' b'>4. <f' a'>8 |
        <f' a'>4 <d' g'>) d'8( e' | <d' f'>4 d' d'8 e' | <d' f'>4) r d'8\<( f' | <d' b'>8 a' <d' g'>4 <f' b'> |
        <e' c''>4)\! r c'8\mf( c' | <f' a' c''>2 a'8 f' | <c' e' g'>2) e'8( c' | <c' f'>4 <e' g'> <f' a'> |
        <e' g'>2) c'8\p( c' | <f' a' c''>2 a'8 f' | <c' e' g'>2) e'8\>( c' | <d' f'>4 <c' e'> <b d'> |
        <e g c'>2)\! r4""",
      mg=r"""
        r4 | c,8 g, c e g e | c,8 g, c e g e | d,8 a, g, d f b |
        g,8 d f b f d | d,8 a, d f a f | g,8 d f b f d | g,,8 g, d f g b |
        c,8 g, c e g e | f,8 c f a c' a | c,8 g, c e g e | f,8 c f a c' a |
        c,8 g, c e g e | f,8 c f a c' a | c,8 g, c e g e | g,8 d f g f d |
        c,8 g, c g, c,4"""),
    # Concert : une boîte à musique en introduction, le chant bercé par de grands arpèges,
    # « Morgen früh » en octaves sur un flot de doubles croches, la reprise tout en haut, et la boîte à musique qui s'éteint
    10: dict(tempo=76, intro=12, pedale=True,
      md=r"""
        e''8\pp( e'' | g''4. e''8 e''4 | g''2) e''8( g'' | c'''4 b''4. a''8 |
        a''4 g'') e'8\p( e' |
        <e' g'>4. e'8 e'4 | <e' g'>2) e'8( g' | <f' a' c''>4 <d' f' b'>4. a'8 |
        <d' f' a'>4 <b d' g'>) d'8( e' | <a d' f'>4 <a d'> d'8 e' | <b d' f'>2) d'8\<( f' | <d' f' b'>8 a' <d' g'>4 <f' g' b'> |
        <e' g' c''>2)\! <c' c''>8\mf <c' c''> | <c'' f'' a'' c'''>2 <a' a''>8 <f' f''> | <g' c'' e'' g''>2 <e' e''>8 <c' c''> | <f' a' c'' f''>4 <g' c'' g''> <a' c'' f'' a''> |
        <g' c'' e'' g''>2\> c''8\pp( c'' | <a'' c'''>2 a''8 f'' | <e'' g''>2) e''8( c'' | <a' d'' f''>4 <c'' e''> <f' b' d''> |
        <e' g' c''>2) e''8\pp( e'' | g''4. e''8 e''4 | g''2) e''8( g'' | c'''4\> g''8 e'' c'' g' |
        <e' g' c''>2.)\!""",
      mg=r"""
        r4 | c8 g e' g e' g | c8 g e' g e' g | f8 a g d' f' d' |
        g,8 d g b r4 |
        c,8 g, e g c' g | c,8 g, e g c' g | d,8 a, g, d f b |
        g,8 d f g f d | d,8 a, d f d a, | g,8 d f g f d | g,,8 g, d f g b |
        c,8 g, c e g e | f,,16 c, f, a, c f a c' a f c a, | c,16 g, c e g c' e' c' g e c g, | f,,16 c, f, a, c f a f c a, f, c, |
        c,16 g, c e g c' g e c4 | f,8 c f a c' a | e,8 c g c' g c | d,8 a, g,, g, d f |
        c,8 g, c e g c' | c8 g e' g e' g | c8 g e' g e' g | c,8 g, e g c' e' |
        <c, g, c>2."""),
  },
)
