# Il était un petit navire
# En 2/4, avec une levée de trois croches (l'ancienne page l'avait en 3/4, avec des valeurs pointées, illisible).

# Les couplets 2 à 6 : (premier vers, chanté deux fois ; deuxième vers, chanté deux fois), puis le refrain « Ohé, ohé »,
# le même à chaque couplet. La chanson en a d'autres ; ceux-ci racontent l'histoire jusqu'aux petits poissons qui sauvent le mousse.
REFRAINS = dict(
  fr="O- hé~! O- hé~! O- hé~! O- hé~! Ma- te- lot, Ma- te- lot na- vi- gue sur les flots.",
  en="A- hoy! A- hoy! A- hoy! A- hoy! Sai- lor boy, Sai- lor boy, go sail- ing on the waves.",
  it="O- hé~! O- hé~! O- hé~! O- hé~! Ma- ri- nar, Ma- ri- nar, va' sul- le~on- de del mar.",
  lb="A- hoi~! A- hoi~! A- hoi~! A- hoi~! Mäi Ma- trous, Mäi Ma- trous, fuer wäit e- wech op d'Mier.",
  de="A- hoi! A- hoi! A- hoi! A- hoi! See- manns- jung, See- manns- jung, nun fahr hin- aus aufs Meer.",
  zh="哎 嗨！ 哎 嗨！ 哎 嗨！ 哎 嗨！ 小 水 手， 小 水 手 乘 风 破 浪 航 行。",
)
VERS = [
  dict(
    fr=("Il par- tit pour un long vo- ya- _ ge,", "Sur la mer Mé- Mé- Mé- di- ter- ra- née,"),
    en=("On a long, long, long jour- ney it set sail,", "On the sea, Med-, Med-, Med- i- ter- ra- nean,"),
    it=("E poi par- tì per lun- go viag- _ gio,", "Sul Me- di- ter-, ter-, ter- ra- ne- o mar,"),
    lb=("Du fuer et fort op eng laang, laang, laang Rees,", "Iw- wer d'Mier, Mëtt-, Mëtt-, Mëtt- el- mier, wäit fort,"),
    de=("Es fuhr hin- aus auf wei- te Rei- _ se,", "Auf das Meer, Mit-, Mit-, Mit- tel- meer hin- aus,"),
    zh=("它 出 发 去 很 远 的 旅 _ 行，", "航 行 在 地， 地， 地 中 海 之 上，")),
  dict(
    fr=("Au bout de cinq à six se- mai- _ nes,", "Les vi- vres vin- vin- vin- rent à man- quer,"),
    en=("When five weeks, six weeks on the sea had passed,", "All the food ran, ran, ran out on the ship,"),
    it=("Do- po cin- que~o sei set- ti- ma- _ ne,", "Non ci fu più, più, più nul- la~a man- giar,"),
    lb=("No fënn- ef, sechs Wo- chen um Waas- _ ser,", "Du war kee Brout, Brout, Brout méi op dem Schëff,"),
    de=("Nach fünf, sechs Wo- chen auf dem Mee- _ re,", "Gab es bald nichts, nichts, nichts zu es- sen mehr,"),
    zh=("过 了 五 六 个 星 期 以 _ 后，", "船 上 的 粮， 粮， 粮 食 都 吃 光，")),
  dict(
    fr=("On ti- ra à la cour- te pail- _ le,", "Pour sa- voir qui- qui- qui se- rait man- gé,"),
    en=("Then the men all drew straws, the short- est straw,", "To de- cide who, who, who would be the meal,"),
    it=("Si tras- se la pa- glia più cor- _ ta,", "Per sa- per chi, chi, chi si man- ge- rà,"),
    lb=("Du hu si Stréi- häl- lem ge- zunn, kuerz, laang,", "Dat seet eis wien, wien, wien da giess soll ginn,"),
    de=("Da zog man Hal- me, kurz und lan- _ ge,", "Sagt uns an, wer, wer, wer ge- ges- sen wird,"),
    zh=("大 家 就 来 抽 那 短 稻 _ 草，", "看 一 看 谁， 谁， 谁 要 被 吃 掉，")),
  dict(
    fr=("Le sort tom- ba sur le plus jeu- _ ne,", "C'est donc lui qui- qui- qui fut dé- si- gné,"),
    en=("And the short straw fell to the young- est boy,", "It was he who, who, who was cho- sen then,"),
    it=("La sor- te toc- cò~al più pic- ci- _ no,", "E co- sì lui, lui, lui pre- scel- to fu,"),
    lb=("An d'Lous ass op dee Jéngs- te ge- _ fall,", "Al- so war hien, hien, hien do- fir be- stëmmt,"),
    de=("Das Los, es fiel grad auf den Jüng- _ sten,", "Al- so war er, er, er da- zu be- stimmt,"),
    zh=("结 果 抽 中 最 小 的 少 _ 年，", "就 是 他 被， 被， 被 大 家 选 上，")),
  dict(
    fr=("Des p'tits pois- sons dans le na- vi- _ re,", "Sau- tè- rent par- par- par et par mil- liers,"),
    en=("Lit- tle fish came, came leap- ing on the ship,", "They jumped in by, by, by the thou- sands, look!"),
    it=("Ma tan- ti pe- sci nel na- vi- _ glio,", "Sal- ta- ron mil-, mil-, mil- le pe- sci~e più,"),
    lb=("Du spron- ge kleng Fësch an d'Schëff e- _ ran,", "Et wa- ren dau-, dau-, dau- send an nach méi,"),
    de=("Da spran- gen Fi- sche in das Schiff- _ chen,", "Tau- send und tau-, tau-, tau- send an der Zahl,"),
    zh=("忽 然 间 小 鱼 跳 进 船 _ 里，", "一 条 条 成， 成， 成 千 又 上 万，")),
]
COUPLETS = [{l: ' | '.join([a, a, b, b, REFRAINS[l]]) for l, (a, b) in x.items()} for x in VERS]

CHANSON = dict(
  titre='Il était un petit navire',
  dessin='⛵',
  origine='fr',
  mesure='2/4',
  levee=1.5,  # en noires
  tempo=104,  # noires par minute
  debut=10,  # niveau 1 : « Il était un petit navire »
  melodie="""
    e'8 e'8 e'8 | g4 e'4 | f'8 e'8 e'8 d'8 | d'8 d'8 d'8 d'8 | g4 d'4 | e'8 d'8 d'8 c'8 |
    c'8 e'8 e'8 e'8 | e'8 r8 e'8 r8 | e'8 g'8 f'8 e'8 | d'8 d'8 d'8 d'8 | d'8 r8 d'8 r8 | d'8 f'8 e'8 d'8 |
    c'8 g8 c'8 e'8 | g'2 | r4 e'4 | g'4 e'4 | g'4 f'8. e'16 | d'2 |
    d'8 e'8 f'8 g'8 | a'4 g'4 | a'4 g'4 | c'2""",
  doigts="3 3 3 1 3 4 3 3 2 2  2 2 2 1 2 3 2 2 1 1  3 3 3 3 3 3 5 4 3 2  2 2 2 2 2 2 4 3 2 1  1 2 3 5  3 5 3 5 4 3 2  1 2 3 4 5 4 5 4 1",
  cinq_doigts="""
    e'8 e'8 e'8 | g'4 e'4 | f'8 e'8 e'8 d'8 | d'8 d'8 d'8 d'8 | g'4 d'4 | e'8 d'8 d'8 c'8 |
    c'8 e'8 e'8 e'8 | e'8 r8 e'8 r8 | e'8 g'8 f'8 e'8 | d'8 d'8 d'8 d'8 | d'8 r8 d'8 r8 | d'8 f'8 e'8 d'8 |
    c'8 g'8 c'8 e'8 | g'2 | r4 e'4 | g'4 e'4 | g'4 f'8. e'16 | d'2 |
    d'8 e'8 f'8 g'8 | f'4 g'4 | f'4 g'4 | c'2""",
  accords="""
    N*1.5 | C*2 | Dm*1 G7*1 | G7*2 | G7*2 | C/G*1 G7*1 |
    C*2 | C*2 | C*2 | G7*2 | G7*2 | G7*2 |
    C*2 | C*2 | C*2 | C*2 | C*1 G7*1 | G7*2 |
    G7*2 | F*1 C*1 | F*1 G7*1 | C*2""",
  paroles=dict(
    fr="""
        Il é- tait | un pe- | tit na- vi- _ | re, Il é- tait | un pe- | tit na- vi- _ |
        re, Qui n'a- vait | ja- ja- | ja- mais na- vi- | gué, Qui n'a- vait | ja- ja- | ja- mais na- vi- |
        gué, O- hé~! O- | hé~! | O- | hé~! O- | hé~! Ma- te- | lot, |
        Ma- te- lot na- | vi- gue | sur les | flots.""",
    en="""
        There once was | one small | lit- tle sail- ing | ship, There once was | one small | lit- tle sail- ing |
        ship, And it had | nev- nev- | nev- er been to | sea, And it had | nev- nev- | nev- er been to |
        sea. A- hoy! A- | hoy! | A- | hoy! A- | hoy! Sai- lor | boy, |
        Sai- lor boy, go | sail- ing | on the | waves.""",
    it="""
        C'e- ra~un na- | vi- glio | pic- cio- let- _ | to, C'e- ra~un na- | vi- glio | pic- cio- let- _ |
        to, Che non sa- | pe- pe- | pe- va na- vi- | gar, Che non sa- | pe- pe- | pe- va na- vi- |
        gar. O- hé~! O- | hé~! | O- | hé~! O- | hé~! Ma- ri- | nar, |
        Ma- ri- nar, va' | sul- le~on- | de del | mar.""",
    lb="""
        Et war e- | mol e | klengt, klengt Schëff- _ | chen, Et war e- | mol e | klengt, klengt Schëff- _ |
        chen, Dat war nach | ni, ni, | ni op d'Mier ge- | fuer, Dat war nach | ni, ni, | ni op d'Mier ge- |
        fuer. A- hoi~! A- | hoi~! | A- | hoi~! A- | hoi~! Mäi Ma- | trous, |
        Mäi Ma- trous, fuer | wäit e- | wech op | d'Mier.""",
    de="""
        Es war ein- | mal ein | klei- nes Schiff- _ | chen, Es war ein- | mal ein | klei- nes Schiff- _ |
        chen, Das war noch | nie, nie, | nie auf gro- ßer | Fahrt, Das war noch | nie, nie, | nie auf gro- ßer |
        Fahrt. A- hoi! A- | hoi! | A- | hoi! A- | hoi! See- manns- | jung, |
        See- manns- jung, nun | fahr hin- | aus aufs | Meer.""",
    zh="""
        从 前 有 | 一 艘 | 小 小 帆 _ | 船， 从 前 有 | 一 艘 | 小 小 帆 _ |
        船， 它 从 来 | 没， 没， | 没 有 出 过 | 海， 它 从 来 | 没， 没， | 没 有 出 过 |
        海。 哎 嗨！ 哎 | 嗨！ | 哎 | 嗨！ 哎 | 嗨！ 小 水 | 手， |
        小 水 手 乘 | 风 破 | 浪 航 | 行。""",
  ),
  couplets=COUPLETS,
  niveaux={
    # la mélodie une octave plus haut, basse d'Alberti
    8: dict(pedale=True,
      md=r"""
        e''8\mf e'' e'' | g'4 e''4 | f''8 e'' e'' d'' | d''8 d'' d'' d'' | g'4 d''4 | e''8 d'' d'' c'' |
        c''8 e'' e'' e'' | e''8-. r e''-. r | e''8 g'' f'' e'' | d''8 d'' d'' d'' | d''8-. r d''-. r | d''8 f'' e'' d'' |
        c''8 g' c'' e'' | g''2 | r4 e''4\f | g''4 e''4 | g''4 f''8. e''16 | d''2 |
        d''8 e'' f'' g'' | a''4 g''4 | a''4 g''4 | c''2""",
      mg=r"""
        r4. | c8 g e g | d8 a b, g | b,8 g f g | b,8 g f g | g,8 e g, d |
        c8 g e g | c8 g e g | c8 g e g | b,8 g f g | b,8 g f g | b,8 g f g |
        c8 g e g | c8 g e g | c8 g e g | c8 g e g | c8 g b, g | b,8 g f g |
        b,8 g d g | c8 a c g | c8 a b, g | <c e g>2"""),
    # tierces et sixtes à droite, grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        <c'' e''>8\mf <c'' e''> <c'' e''> | <e' g'>4 <c'' e''>4 | <d'' f''>8 <c'' e''> <c'' e''> <b' d''> | <b' d''>8 <b' d''> <b' d''> <b' d''> | <d' g'>4 <b' d''>4 | <g' e''>8 <f' d''> <f' d''> c'' |
        <e' c''>8 <c'' e''> <c'' e''> <c'' e''> | <c'' e''>8-. r <c'' e''>-. r | <c'' e''>8 <e'' g''> <d'' f''> <c'' e''> | <b' d''>8 <b' d''> <b' d''> <b' d''> | <b' d''>8-. r <b' d''>-. r | <b' d''>8 <d'' f''> <c'' e''> <b' d''> |
        <e' c''>8 g' c'' e'' | <c'' e'' g''>2 | r4 <c'' e''>4\f | <e'' g''>4 <c'' e''>4 | <e'' g''>4 <d'' f''>8. <c'' e''>16 | <b' d''>2 |
        <b' d''>8 <c'' e''> <d'' f''> <e'' g''> | <f'' a''>4 <e'' g''>4 | <f'' a''>4 <b' g''>4 | <e' g' c''>2""",
      mg=r"""
        r4. | c,8 g, e g, | d,8 a, g, f | g,8 d f d | g,8 d b d | g,8 e g, f |
        c,8 g, e g | c,8 g, e g | c,8 g, e c' | g,8 d f d | g,8 d b d | g,8 d f b |
        c,8 g, c e | c,8 g, e c' | c,8 g, e g | c,8 g, e c' | c,8 e g, f | g,8 d f b |
        g,8 d f d | f,8 c c, g, | f,8 c g, f | c,8 g, <c e g>4"""),
    # Concert : deux appels « ohé » sur la houle, le chant léger porté par les vagues de la main gauche,
    # « ja, ja, jamais » en tierces piquées, le refrain en grands accords, puis l'appel qui s'éloigne
    10: dict(intro=8, pedale=True,
      md=r"""
        g'8\mf c'' e'' | g''2 | r8 g8\p c' e' | g'2 | r8 e''8\p-. e''-. e''-. |
        g'4 e''4 | f''8 e'' e'' d'' | d''8 d''-. d''-. d''-. | g'4 d''4 | e''8 d'' d'' c'' |
        c''8 <c'' e''>-.\mf <c'' e''>-. <c'' e''>-. | <c'' e''>8-. r <c'' e''>-. r | <c'' e''>8 <e'' g''> <d'' f''> <c'' e''> |
        <b' d''>8 <b' d''>-. <b' d''>-. <b' d''>-. | <b' d''>8-. r <b' d''>-. r | <b' d''>8 <d'' f''> <c'' e''> <b' d''> |
        <e' c''>8 <g g'>8\< <c' c''> <e' e''> | <g' c'' e'' g''>2\f | r4 <e' g' c'' e''>4 | <g' c'' e'' g''>4 <e' g' c'' e''>4 |
        <g' c'' e'' g''>4 <f' b' f''>8. <e' e''>16 | <d' f' b' d''>2 | <d' d''>8 <e' e''> <f' f''> <g' g''> |
        <a' c'' f'' a''>4 <g' c'' e'' g''>4 | <a' c'' f'' a''>4 <g' b' f'' g''>4 | <c' e' g' c''>2 |
        r8 g'8\p c'' e'' | g''2 | r8 g8\pp c' e' | g'2 |
        c'16\< e' g' c'' e'' g'' c''' e'''\! | <c'' e'' g'' c'''>4\ff <b' d'' f'' g''>4 | <c'' e'' g'' c'''>2\fermata""",
      mg=r"""
        r4. | c,16 g, c e g e c g, | <c, g,>2 | c,16 g, c e g e c g, | c,8 r r4 |
        c,16 g, c e g e c g, | d,16 a, d f g, d f b | g,16 d f b d' b f d | g,16 d f b d' b f d | g,16 e g c' g, d f b |
        c,8 <e g c'> g, <e g c'> | c,8 <e g c'> g, <e g c'> | c,8 <e g c'> g, <e g c'> |
        g,8 <f g b> d <f g b> | g,8 <f g b> d <f g b> | g,8 <f g b> d <f g b> |
        <c, c>4 r4 | c,16 g, c e g c' e' c' | <c, c>8 <e g c'> g, <e g c'> | <c, c>8 <e g c'> g, <e g c'> |
        <c, c>8 <e g c'> <g,, g,> <d f b> | <g,, g,>8 <d f b> d, <d f b> | <g,, g,>8 <a,, a,> <b,, b,> <c, c> |
        <f,, f,>8 <f a c'> <c, c> <e g c'> | <f,, f,>8 <f a c'> <g,, g,> <f g b> | c,16 g, c e g e c g, |
        c,16 g, c e g e c g, | c,16 g, c e g e c g, | <c, g,>2~ | <c, g,>2 |
        <c, g, c>2 | <c, c>4 <g,, g,>4 | <c,, c,>2\fermata"""),
  },
)
