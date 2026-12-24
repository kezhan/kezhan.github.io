# Adeste fideles
# Le refrain, puis les trois couplets de chaque langue (36 syllabes, le refrain en a 26).
# fr : « Ô peuple fidèle », cantique traditionnel, pour le premier couplet ; les deux suivants sont traduits du latin.
# en : Frederick Oakeley, 1841. de : Friedrich Heinrich Ranke, 1823. it : « Venite, fedeli », version traditionnelle.
# lb et zh : traductions chantables.
R = dict(
  fr="Que vo- tre~a- mour l'im- plo- re, que vo- tre foi l'a- do- re, et qu'el- le chan- te~en- co- re ce don pré- ci- eux~!",
  en="O come, let us a- dore Him, O come, let us a- dore Him, O come, let us a- dore Him, Christ _ the _ Lord!",
  it="Ve- ni- te, a- do- ria- mo, ve- ni- te, a- do- ria- mo, ve- ni- te, a- do- ria- mo il Si- gnor Ge- sù.",
  lb="Kommt, loosst eis hien u- bie- den, kommt, loosst eis hien u- bie- den, kommt, loosst eis hien u- bie- den, Chris- tus, den _ Här!",
  de="O las- set uns an- be- ten, o las- set uns an- be- ten, o las- set uns an- be- ten den Kö- _ _ nig!",
  zh="来 啊， 一 同 敬 拜 他， 来 啊， 一 同 敬 拜 他， 来 啊， 一 同 敬 拜 他， 主 耶 稣 基 督！",
)
V = dict(
  fr=["""Ô peu- ple fi- dè- le, Jé- sus vous ap- pel- le, ve- nez, tri- om- phants, joy- eux, ve- nez en ces lieux~!
         Peu- ple fi- dè- le, ve- nez voir le roi des cieux~! """,
      """Chan- tez, chœurs des an- ges, chan- tez ses lou- an- ges, chan- tez, ha- bi- tants du ciel, à plei- ne _ voix~!
         Gloi- re à Dieu, _ gloi- re~au plus haut des _ cieux~! """,
      """Ô toi qui viens naî- tre en cet- te nuit sain- te, Jé- sus, à toi soit la gloi- re à ja- _ mais~!
         Ver- be du Pè- re, ve- nu dans no- tre _ chair~! """],
  en=["""O come, all ye faith- ful, joy- ful and tri- um- phant, O come ye, O come ye to Beth- _ le- _ hem!
         Come and be- hold Him, born the King of an- _ gels! """,
      """Sing, _ choirs of an- gels, sing in ex- ul- ta- tion, sing, all ye cit- i- zens of heav'n _ a- _ bove!
         Glo- ry to God, _ glo- ry in the high- _ est! """,
      """Yea, _ Lord, we greet Thee, born this hap- py morn- ing, Je- sus, to Thee be _ all glo- _ ry _ giv'n!
         Word of the Fa- ther, now in flesh ap- pear- _ ing! """],
  it=["""Ve- ni- te, fe- de- li, l'an- ge- lo ci~in- vi- ta, ve- ni- te, ve- ni- te a Be- _ tlem- _ me.
         Na- sce per no- i Cri- sto Sal- va- to- _ re. """,
      """La lu- ce del mon- do bril- la~in u- na grot- ta: la fe- de ci gui- da a Be- _ tlem- _ me.
         Na- sce per no- i Cri- sto Sal- va- to- _ re. """,
      """La not- te ri- splen- de, tut- to~il mon- do~at- ten- de: se- guia- mo~i pa- sto- ri a Be- _ tlem- _ me.
         Na- sce per no- i Cri- sto Sal- va- to- _ re. """],
  lb=["""O kommt, all dir Chrësch- ten, mat Freed a mat Ju- bel, o kommt dach, o kommt dach op Beth- _ le- _ hem!
         Kommt a kuckt d'Kënd- chen, Kin- nek vun den En- ge- len! """,
      """Sangt, En- ge- len, sangt haart, sangt a ju- bi- léi- ert, sangt, all dir Bier- ger vum héi- jen Him- mel- _ räich!
         Éi- er sief Gott, _ Éi- er héich am Him- _ mel! """,
      """Mir gréis- sen dech, o Här, haut fir eis op d'Welt komm, o Je- sus, dir sief Éi- er, Luef _ a _ Präis!
         Du bass d'Wuert vum Papp, bei eis Mënsch ginn op der Welt! """],
  de=["""Her- bei, o ihr Gläub'- gen, fröh- lich tri- um- phie- rend, o kom- met, o kom- met nach Beth- _ le- _ hem!
         Se- het das Kind- lein, uns zum Heil ge- bo- _ ren! """,
      """Kommt, sin- get dem Her- ren, singt, ihr En- gel- chö- re! Froh- lo- cket, froh- lo- cket, ihr Se- _ li- _ gen!
         Eh- re sei Gott im Him- mel und auf Er- _ den! """,
      """Ja, dir, der du heu- te Mensch für uns ge- bo- ren, Herr Je- su, sei Eh- re und Preis _ und _ Ruhm,
         dir, fleisch- ge- word- nes Wort des ew'- gen Va- _ ters! """],
  zh=["""齐 来， 忠 信 圣 徒， 欢 喜 快 乐 得 胜， 快 来 吧， 快 来 吧， 同 往 伯 利 恒 城！
         来 看 这 圣 婴， 天 使 之 王 已 降 生！ """,
      """天 使 齐 声 歌 唱， 欢 欣 高 声 赞 美， 天 上 的 众 子 民， 一 同 欢 呼 颂 扬！
         荣 耀 归 真 神， 荣 耀 归 于 至 高 处！ """,
      """主 啊， 我 们 迎 你， 今 晨 为 我 降 生， 主 耶 稣， 愿 荣 耀， 全 都 归 于 你 名！
         天 父 的 圣 道， 如 今 成 为 血 肉 身！ """],
)
CHANSON = dict(
  titre='Adeste fideles',
  dessin='🌠',
  origine='la',
  mesure='4/4',
  levee=1,  # en noires
  tempo=104,  # noires par minute
  debut=12,  # niveau 1 : « Adeste fideles, laeti triumphantes »
  melodie="""
    c'4 | c'2 g4 c'4 | d'2 g2 | e'4 d'4 e'4 f'4 |
    e'2 d'4 c'4 | c'2 b4 a4 | b4 c'4 d'4 e'4 | b2 a4. g8 |
    g1 | g'2 f'4 e'4 | f'2 e'2 | d'4 e'4 c'4 d'4 |
    b4. a8 g4 c'4 | c'4 b4 c'4 d'4 | c'2 g4 e'4 | e'4 d'4 e'4 f'4 |
    e'2 d'4 e'4 | f'4 e'4 d'4 c'4 | b2 c'4 f'4 | e'2 d'4. c'8 |
    c'2. r4""",
  doigts="4 4 1 4 5 1 3 2 3 4 3 2 1 3 2 1 2 3 4 5 3 2 1 1 5 4 3 4 3 4 5 3 4 3 2 1 4 4 3 4 5 4 1 4 4 3 4 5 4 3 4 5 4 3 2 1 2 5 4 3 2 2",
  cinq_doigts="""
    c'4 | c'2 g'4 c'4 | d'2 g'2 | e'4 d'4 e'4 f'4 |
    e'2 d'4 c'4 | c'2 d'4 c'4 | d'4 c'4 d'4 e'4 | d'2 c'4. g'8 |
    g'1 | g'2 f'4 e'4 | f'2 e'2 | d'4 e'4 c'4 d'4 |
    d'4. c'8 g'4 c'4 | c'4 d'4 c'4 d'4 | c'2 g'4 e'4 | e'4 d'4 e'4 f'4 |
    e'2 d'4 e'4 | f'4 e'4 d'4 c'4 | d'2 c'4 f'4 | e'2 d'4. c'8 |
    c'2. r4""",
  accords="""
    N*1 | C*4 | G*4 | C*3 F*1 | C*2 G*1 C*1 | C*2 D7*2 | G*4 | G*2 D7*2 |
    G*4 | C*2 G7*1 C*1 | F*2 C*2 | G*2 D7*2 | G*3 N*1 | C*4 | C*4 | C*3 F*1 |
    C*2 G*1 C*1 | F*2 G*1 C*1 | G*2 C*1 F*1 | C*2 G7*2 | C*4""",
  paroles={l: V[l][0] + R[l] for l in R},
  # couplets : « Cantet nunc io » et « Ergo qui natus » (le 2e couplet latin, « Deum de Deo », n'est pas repris)
  couplets=[{l: V[l][k] + R[l] for l in R} for k in (1, 2)],
  niveaux={
    # La main gauche roule : le chant une octave plus haut, pour laisser la place à la basse d'Alberti
    8: dict(tempo=100, pedale=True,
      md=r"""
        c''4\mf | c''2 g'4 c''4 | d''2 g'2 | e''4 d'' e'' f'' |
        e''2 d''4 c'' | c''2 b'4 a' | b'4 c'' d'' e'' | b'2 a'4. g'8 |
        g'1 | g''2\p f''4 e'' | f''2 e''2 | d''4 e'' c'' d'' |
        b'4. a'8 g'4 c''4\mf | c''4 b' c'' d'' | c''2 g'4 e''4 | e''4 d'' e'' f'' |
        e''2 d''4 e''4\f | f''4 e'' d'' c'' | b'2 c''4 f'' | e''2 d''4. c''8 |
        c''2. r4""",
      mg=r"""
        r4 | c8 g e g c g e g | b,8 g d g b, g d g | c8 g e g c a f a |
        c8 g e g b, g c e | c8 a f a d a fis a | b,8 g d g b, g c g | d8 b g b d a fis a |
        g,8 d b, d g, d b, d | c8 g e g d g e g | c8 a f a c g e g | b,8 g d g c a fis a |
        b,8 g d g g,4 r4 | c8 g e g c g b, g | c8 g e g c g e g | c8 g e g c a f a |
        c8 g e g b, g e g | c8 a f a b, g c a | b,8 g d g c g c a | g,8 e c e g, f b, f |
        c8 g e g <c e g>4 r4"""),
    # Grands arpèges : le chant en tierces et en accords, la basse marche sous de larges arpèges
    9: dict(tempo=104, pedale=True,
      md=r"""
        <e' c''>4\mf | <e' c''>2 <e' g'>4 <e' c''>4 | <g' b' d''>2 <b d' g'>2 | <c'' e''>4 <b' d''> <c'' e''> <a' c'' f''> |
        <g' c'' e''>2 <b' d''>4 <e' a' c''>4 | <a' c''>2 <g' b'>4 <fis' a'>4 | <g' b'>4 <a' c''> <b' d''> <c'' e''> | <d' g' b'>2 <fis' a'>4. g'8 |
        <b d' g'>1 | <c'' e'' g''>2\p <b' d'' f''>4 <g' c'' e''>4 | <a' c'' f''>2 <g' c'' e''>2 | <b' d''>4 <c'' e''> <a' c''> <fis' a' d''> |
        <d' g' b'>4. a'8 <b d' g'>4 c''4\mf | <e' g' c''>4 <d' g' b'> <e' g' c''> <g' b' d''> | <e' g' c''>2 <c' e' g'>4 <g' c'' e''>4 | <g' c'' e''>4 <g' b' d''> <g' c'' e''> <a' c'' f''> |
        <g' c'' e''>2 <g' b' d''>4 <g' c'' e''>4\f | <a' c'' f''>4 <g' c'' e''> <g' b' d''> <e' a' c''> | <d' g' b'>2 <e' g' c''>4 <a' c'' f''>4 | <g' c'' e''>2 <f' b' d''>4. c''8 |
        <e' g' c''>2. r4""",
      mg=r"""
        r4 | c,8 g, e g c' g e g, | g,,8 d, b, d g d b, d, | c,8 g, e g e, c f, c |
        c,8 g, e g g, d a, e | f,8 c a c' g, d d, a, | g,8 d a, e b, g c g | d,8 b, g b, d, a, fis c' |
        g,,8 d, b, d g d b, d, | c,8 g, e g d, b, e, c | f,8 c a c c, g, e g | b,,8 g, c, g, a,, e, d, a, |
        g,,8 d, b, d g,4 r4 | c,8 g, b,, g, c, g, g,, d, | c,8 g, e g c g e g | c,8 g, b,, g, c, g, f, c |
        c,8 g, e g g, d e, c | f,8 c c, g, g, d a, e | g,,8 d, b, d e, c f, c | g,,8 g, c e g,, d, b, f |
        c,8 g, e g <c, c>4 r4"""),
    # Concert : une introduction sur la fin du cantique, le choral en grands accords sur une basse en octaves,
    # « Natum videte » plus haut et plus doux, les trois « Venite adoremus » de plus en plus forts, puis un Amen et des cloches
    10: dict(tempo=104, intro=8, pedale=True,
      md=r"""
        <a' c'' f''>4\mf | <g' c'' e''>2 <f' b' d''>4. c''8 | <e' g' c''>2 r4 <e' g' c''>4\f |
        <e' g' c''>2 <c' e' g'>4 <e' g' c''>4 | <g' b' d''>2 <b d' g'>2 | <g' c'' e''>4 <g' b' d''> <g' c'' e''> <a' c'' f''> |
        <g' c'' e''>2 <g' b' d''>4 <e' a' c''>4 | <f' a' c''>2 <d' g' b'>4 <c' d' a'>4 | <d' g' b'>4 <e' a' c''> <g' b' d''> <g' c'' e''> | <d' g' b'>2 <c' fis' a'>4. g'8 |
        <b d' g'>2 r8 d''\p g'' b'' | <e'' g''>2 <d'' f''>4 <c'' e''>4 | <a' c'' f''>2 <g' c'' e''>2 | <b' d''>4 <c'' e''> <a' c''> <fis' c'' d''> |
        <d' g' b'>4. a'8 <b d' g'>4 c''4\p | <e' c''>4 <d' b'> <e' c''> <f' d''> | <e' c''>2 <c' e' g'>4 <g' c'' e''>4\mf | <g' c'' e''>4 <g' b' d''> <g' c'' e''> <a' c'' f''> |
        <g' c'' e''>2 <g' b' d''>4 <e' g' bes' e''>4\f | <f' a' c'' f''>4 <e' g' c'' e''> <d' g' b' d''> <c' e' a' c''> | <d' g' b'>2 <e' g' c''>4 <f' a' c'' f''>4 | <e' g' c'' e''>2\ff <d' f' b' d''>4. c''8 |
        <e' g' c''>2.~ <e' g' c''>4 | <f' a' c'' f''>2\mf <f' aes' c'' f''>2 | <g' c'' e''>2\p g''8 c''' e''' g''' | <c''' e''' g''' c''''>1\fermata""",
      mg=r"""
        <f, c f>4 | <g,, g,>8 e g c' <g,, g,>8 d f b | c,8 g, c e g4 r4 |
        <c, c>4 <g, c e> <e, e> <c, c> | <b,, b,>4 <g, b, d> <g,, g,> <g, b, d> | <c, c>4 <b,, b,> <c, c> <a,, a,> |
        <g,, g,>4 <g, c e> <g,, g,> <a,, a,> | <f,, f,>4 <a, c f> <g,, g,> <fis,, fis,> | <g,, g,>4 <a,, a,> <b,, b,> <c, c> | <d, d>4 <g, b, d> <d,, d,> <fis, c d> |
        <g,, g,>4 d,8 g, b, d g4 | c8 g c' e' d b e c' | f,8 c a c' e, c g c' | b,8 g c g a, e d, a, |
        g,,8 d, g, b, <g, d>4 r4 | c8 g b, g c g b, g | c8 g e g c4 r4 | \tuplet 3/2 { c,8 g, e } \tuplet 3/2 { b,,8 g, d } \tuplet 3/2 { c,8 g, e } \tuplet 3/2 { f,,8 c, a, } |
        \tuplet 3/2 { c,8 g, e } \tuplet 3/2 { g8 e g, } \tuplet 3/2 { g,,8 d, b, } <c, c>4 | <f,, f,>4 <c, c> <g,, g,> <a,, a,> | <g,, g,>4 <f,, f,> <e,, e,> <f,, f,> | <g,, g,>4 <g, c e> <g,, g,> <g, b, f> |
        <c, c>8 g, c e g e c g, | <c, c>8 a, c f <c, c>8 aes, c f | c,8 g, c e g c' e'4 | <c,, c,>1\fermata"""),
  },
)
