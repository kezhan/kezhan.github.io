# Mon beau sapin (O Tannenbaum : mélodie populaire allemande du XVIe siècle)
# de : Ernst Anschütz, 1824 (les trois couplets). fr : Laurent Delcasso, 1856 (les trois couplets ; le premier vers est repris
# pour la deuxième phrase de musique, comme en allemand). en : version traditionnelle du XIXe siècle pour les couplets 1 et 2,
# traduction fidèle pour le 3. it, lb, zh : traductions chantables de l'allemand.

def strophe(tete, a, milieu, b=None):
    """la forme A A B A : tete + a | tete + a | milieu | tete + (b ou a)"""
    return '%s %s | %s %s | %s | %s %s' % (tete, a, tete, a, milieu, tete, b or a)

DE, EN = "O Tan- nen- baum, o Tan- nen- baum,", "O Christ- mas tree, O Christ- mas tree,"
IT, LB, ZH = "A- be- te mio, a- be- te mio,", "O Dän- ne- bam, o Dän- ne- bam,", "圣 诞 树 啊， 圣 诞 树 啊，"

A = "c'8. c'16 c'4 d'4 | e'8. e'16 e'4. e'8 | d'8 e'8 f'4 b4 | d'4 c'4"
A5 = "c'8. c'16 c'4 d'4 | e'8. e'16 e'4. e'8 | d'8 e'8 f'4 d'4 | d'4 c'4"
DA = "2 2 2 3 4 4 4 4 3 4 5 1 3 2"

CHANSON = dict(
  titre='Mon beau sapin',
  dessin='🎄',
  origine='fr',
  mesure='3/4',
  levee=0.5,  # en noires
  tempo=88,  # noires par minute
  debut=15,  # niveau 1 : « Mon beau sapin, roi des forêts, que j'aime ta verdure »
  melodie="g8 | " + A + " r8 g8 | " + A + """ r8 g'8 |
    g'8 e'8 a'4. g'8 | g'8 f'8 f'4. f'8 | f'8 d'8 g'4. f'8 | f'8 e'8 e'4 r8 g8 | """ + A + " r4",
  doigts="1 " + DA + " 1 " + DA + " 4 4 2 5 4 4 3 3 3 3 1 4 3 3 2 2 1 " + DA,
  # sous cinq doigts : le sol et le si graves deviennent do et ré, le la aigu devient sol
  cinq_doigts="c'8 | " + A5 + " r8 c'8 | " + A5 + """ r8 g'8 |
    g'8 e'8 g'4. g'8 | g'8 f'8 f'4. f'8 | f'8 d'8 g'4. f'8 | f'8 e'8 e'4 r8 c'8 | """ + A5 + " r4",
  accords="""
    N*0.5 | C*3 | C*3 | Dm*2 G7*1 | G7*1 C*2 | C*3 | C*3 | Dm*2 G7*1 |
    G7*1 C*2 | C*1 Dm*2 | G7*3 | G7*3 | C*3 | C*3 | C*3 | Dm*2 G7*1 |
    G7*1 C*2""",
  paroles=dict(
    fr=strophe("Mon beau sa- pin, roi des fo- rêts,", "que j'ai- me ta ver- du- re~!",
               "Quand par l'hi- ver, bois et gué- rets sont dé- pouil- lés de leurs at- traits,", "tu gar- des ta pa- ru- re."),
    en=strophe(EN, "how love- ly are thy branch- es!",
               "Not on- ly green when sum- mer's here, but al- so when 'tis cold and drear."),
    it=strophe(IT, "son sem- pre ver- di~i ra- mi!",
               "Non sol d'e- sta- te ver- de sei, ma pur d'in- ver- no~in mez- zo~al gel."),
    lb=strophe(LB, "wéi trei sinn all deng Blie- der!",
               "Du gréngs net nëm- men an der Zäit vum Sum- mer, nee, och wann et schneit."),
    de=strophe(DE, "wie treu sind dei- ne Blät- ter!",
               "Du grünst nicht nur zur Som- mer- zeit, nein, auch im Win- ter, wenn es schneit."),
    zh=strophe(ZH, "你 的 枝 叶 多 青 翠！",
               "不 但 夏 天 绿 意 正 浓， 冬 天 下 雪 依 然 青 葱。"),
  ),
  couplets=[
    dict(
      fr=strophe("Toi que No- ël plan- ta chez nous", "au saint an- ni- ver- sai- re,",
                 "Jo- li sa- pin, comme ils sont doux, et tes bon- bons et tes jou- joux~!", "par les mains de ma mè- re."),
      en=strophe(EN, "much plea- sure thou canst give me!",
                 "How of- ten has the Christ- mas tree af- ford- ed me the great- est glee!"),
      it=strophe(IT, "mi pia- ci tan- to, tan- to!",
                 "Ad o- gni fe- sta di Na- tal un ra- mo tuo mi ral- le- grò."),
      lb=strophe(LB, "du kanns mer gutt ge- fa- len!",
                 "Wéi dacks huet net zur Chrëscht- dags- zäit e Bam vun dir mech héich er- freet!"),
      de=strophe(DE, "du kannst mir sehr ge- fal- len!",
                 "Wie oft hat nicht zur Weih- nachts- zeit ein Baum von dir mich hoch er- freut!"),
      zh=strophe(ZH, "你 真 让 我 好 喜 欢！",
                 "每 到 圣 诞 佳 节 来 临， 你 总 给 我 带 来 欢 欣。")),
    dict(
      fr=strophe("Mon beau sa- pin, tes verts som- mets", "et leur fi- dè- le~om- bra- ge,",
                 "de la foi qui ne ment ja- mais, de la cons- tan- ce~et de la paix,", "m'of- frent la dou- ce~i- ma- ge."),
      en=strophe(EN, "thy leaves have this to teach me:",
                 "that hope and con- stan- cy and cheer give strength and com- fort all the year.", "thy leaves have this to teach me."),
      it=strophe(IT, "la ve- ste tua m'in- se- gna:",
                 "co- stan- za~e spe- me dan- no~o- gnor con- for- to~e for- za den- tro~al cuor.", "la ve- ste tua m'in- se- gna."),
      lb=strophe(LB, "däi Kleed, dat seet mir ep- pes:",
                 "Jo, Hoff- nung a Be- stän- neg- keet ginn Trouscht a Kraaft zu al- ler Zäit.", "däi Kleed, dat seet mir ep- pes."),
      de=strophe(DE, "dein Kleid will mich was leh- ren:",
                 "Die Hoff- nung und Be- stän- dig- keit gibt Trost und Kraft zu je- der Zeit.", "das soll dein Kleid mich leh- ren."),
      zh=strophe(ZH, "你 的 绿 衣 教 导 我：",
                 "怀 着 希 望 坚 定 不 移， 时 时 给 人 力 量 勇 气。", "你 的 绿 衣 教 导 我。")),
  ],
  niveaux={
    # le chant une octave plus haut ; la main gauche roule en croches
    8: dict(pedale=True,
      md=r"""
        g'8\mf | c''8. c''16 c''4 d''4 | e''8. e''16 e''4. e''8 | d''8 e''8 f''4 b'4 | d''4 c''4 r8 g'8 |
        c''8. c''16 c''4 d''4 | e''8. e''16 e''4. e''8 | d''8 e''8 f''4 b'4 | d''4 c''4 r8 g''8\p |
        g''8 e''8 a''4. g''8 | g''8 f''8 f''4. f''8 | f''8 d''8 g''4. f''8 | f''8 e''8 e''4 r8 g'8\mf |
        c''8. c''16 c''4 d''4 | e''8. e''16 e''4. e''8 | d''8 e''8 f''4 b'4 | d''4 c''4 r8 r8 | <e' g' c''>2.""",
      mg=r"""
        r8 | c8 g e g e g | c8 g e g e g | d8 a f a g,8 g | g,8 f c g e g |
        c8 g e g e g | c8 g e g e g | d8 a f a g,8 g | g,8 f c g e g |
        c8 g d a f a | b,8 g f g d g | g,8 g b, g f g | c8 g e g e g |
        c8 g e g e g | c8 g e g e g | d8 a f a g,8 g | g,8 f c e g c' | <c, g, c>2."""),
    # le chant en sixtes et en tierces, grands arpèges à gauche
    9: dict(pedale=True,
      md=r"""
        g'8\mf | <e' c''>8. <e' c''>16 <e' c''>4 <f' d''>4 | <g' e''>8. <g' e''>16 <g' e''>4. <g' e''>8 | <f' d''>8 <g' e''>8 <a' f''>4 <f' b'>4 | <f' d''>4 <e' c''>4 r8 g'8 |
        <e' c''>8. <e' c''>16 <e' c''>4 <f' d''>4 | <g' e''>8. <g' e''>16 <g' e''>4. <g' e''>8 | <f' d''>8 <g' e''>8 <a' f''>4 <f' b'>4 | <f' d''>4 <e' c''>4 r8 g''8\p |
        <e'' g''>8 <c'' e''>8 <f'' a''>4. <e'' g''>8 | <d'' g''>8 <d'' f''>8 <b' f''>4. <b' f''>8 | <b' f''>8 <b' d''>8 <d'' g''>4. <d'' f''>8 | <c'' f''>8 <c'' e''>8 <g' c'' e''>4 r8 g'8\mf |
        <e' c''>8. <e' c''>16 <e' c''>4 <f' d''>4 | <g' e''>8. <g' e''>16 <g' e''>4. <g' e''>8 | <f' d''>8 <g' e''>8 <a' f''>4 <f' b'>4 | <f' d''>4 <e' c''>4 r8 r8 | <e' g' c''>2.""",
      mg=r"""
        r8 | c,8 g, e g e g, | c,8 g, c e g e | d,8 a, f a g,8 d | g,8 f c,8 g, e g |
        c,8 g, e g e g, | c,8 g, c e g e | d,8 a, f a g,8 d | g,8 f c,8 g, e g |
        c,8 g, d,8 a, f a | g,,8 d, g, b, d f | b,,8 g, d f d g, | c,8 g, e g c' g |
        c,8 g, e g e g, | c,8 g, c e g e | d,8 a, f a g,8 d | g,8 f c,8 g, e g | <c, g, c>2."""),
    # Concert : le milieu de la chanson en boîte à musique tout en haut du clavier, le thème en accords, puis en octaves
    # sur des vagues de doubles croches, le milieu tout doux en tierces sur une harpe, le retour en grands accords,
    # et la boîte à musique qui s'éteint
    10: dict(tempo=84, intro=12, pedale=True,
      md=r"""
        \ottava #1 g'''8\p( | <e''' g'''>8 <c''' e'''>8 <f''' a'''>4. <e''' g'''>8 | <d''' g'''>8 <d''' f'''>8 <b'' f'''>4. <b'' f'''>8) |
        <b'' f'''>8( <b'' d'''>8 <d''' g'''>4. <d''' f'''>8 | <c''' f'''>8 <c''' e'''>8 <g'' c''' e'''>4) r8 \ottava #0 g'8\mf |
        <e' g' c''>8. c''16 <e' g' c''>4 <f' g' d''>4 | <g' c'' e''>8. e''16 <g' c'' e''>4. e''8 | <f' a' d''>8 e''8 <a' d'' f''>4 <d' f' b'>4 | <f' b' d''>4 <e' g' c''>4 r8 <g' g''>8\f |
        <c'' e'' c'''>8. <c'' c'''>16 <c'' e'' c'''>4 <d'' g'' d'''>4 | <e'' g'' e'''>8. <e'' e'''>16 <e'' g'' e'''>4. <e'' e'''>8 | <d'' d'''>8 <e'' e'''>8 <f'' a'' f'''>4 <b' d'' b''>4 | <d'' f'' d'''>4 <c'' e'' c'''>4 r8 g''8\p( |
        <e'' g''>8 <c'' e''>8 <f'' a''>4. <e'' g''>8) | <d'' g''>8( <d'' f''>8 <b' f''>4. <b' f''>8) | <b' f''>8(\< <b' d''>8 <d'' g''>4. <d'' f''>8 | <c'' f''>8 <c'' e''>8 <g' c'' e''>4) r8 <g' g''>8\ff |
        <e'' g'' c'''>8. <c'' c'''>16 <e'' g'' c'''>4 <f'' g'' d'''>4 | <g'' c''' e'''>8. <e'' e'''>16 <g'' c''' e'''>4. <e'' e'''>8 | <d'' d'''>8 <e'' e'''>8 <a'' d''' f'''>4 <d'' f'' b''>4 | <f'' b'' d'''>4 <e'' g'' c'''>4 r8 \ottava #1 e'''8\p( |
        d'''8 e'''8 f'''4 <f'' b''>4 | <f'' d'''>4 <e'' c'''>2) | \ottava #0 r8 g'8\pp( c''8 e''8 g''8 c'''8 | <e'' g'' c'''>2.)\fermata""",
      mg=r"""
        \clef treble r8 | <c'' e''>4 <a' d''>2 | <g' b'>2. |
        <f' b'>2. | <e' c''>2 r8 \clef bass g,8 |
        c,8 g, e g b,,8 g, | c,8 g, e g a,,8 e, | d,8 a, f a g,,8 d, | g,,8 f, c,8 g, e g |
        c,16 g, c e g e c g, b,,16 g, d g | c,16 g, c e g e c g, a,,16 e, a, c | d,16 a, d f a f d a, g,,16 d, g, b, | g,,16 d, f, b, c,16 g, c e g e c8 |
        c8 g d a f' a | g,8 d b d' b d | b,8 g d' f' d' g | c8 g e' g c8 <g,, g,>8 |
        <c, c>4 <g c' e'>4 <b,, b,>4 | <c, c>4 <g c' e'>4 <a,, a,>4 | <d, d>4 <a d' f'>4 <g,, g,>4 | <g,, g,>4 <c, c>4 <e g c'>8 \clef treble r8 |
        <a' d''>2 <g' d''>4 | <g' b'>4 <g' c''>2 | \clef bass <c, g, c>2. | <c,, c,>2.\fermata"""),
  },
)
