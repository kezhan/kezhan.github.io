# Ah ! vous dirai-je, maman
CHANSON = dict(
  titre='Ah ! vous dirai-je, maman',
  dessin='⭐',
  origine='fr',
  mesure='4/4',
  tempo=100,  # noires par minute
  debut=14,  # niveau 1 : les deux premiers vers
  melodie="""
    c'4 c'4 g'4 g'4 | a'4 a'4 g'2 | f'4 f'4 e'4 e'4 | d'4 d'4 c'2 |
    g'4 g'4 f'4 f'4 | e'4 e'4 d'2 | g'4 g'4 f'4 f'4 | e'4 e'4 d'2 |
    c'4 c'4 g'4 g'4 | a'4 a'4 g'2 | f'4 f'4 e'4 e'4 | d'4 d'4 c'2""",
  doigts="1 1 4 4 5 5 4 4 4 3 3 2 2 1 5 5 4 4 3 3 2 5 5 4 4 3 3 2 1 1 4 4 5 5 4 4 4 3 3 2 2 1",
  doigts_cinq="1 1 4 4 5 5 4 4 4 3 3 2 2 1 5 5 4 4 3 3 2 5 5 4 4 3 3 2 1 1 4 4 5 5 4 4 4 3 3 2 2 1",
  # la chanson tient sous la main posée sur do : seul le la demande d'écarter un peu le petit doigt
  cinq_doigts="""
    c'4 c'4 g'4 g'4 | a'4 a'4 g'2 | f'4 f'4 e'4 e'4 | d'4 d'4 c'2 |
    g'4 g'4 f'4 f'4 | e'4 e'4 d'2 | g'4 g'4 f'4 f'4 | e'4 e'4 d'2 |
    c'4 c'4 g'4 g'4 | a'4 a'4 g'2 | f'4 f'4 e'4 e'4 | d'4 d'4 c'2""",
  accords="""
    C*4 | F*2 C*2 | F*2 C*2 | G7*2 C*2 |
    C*2 F*2 | C*2 G*2 | C*2 F*2 | C*2 G*2 |
    C*4 | F*2 C*2 | F*2 C*2 | G7*2 C*2""",
  paroles=dict(
    fr="""
        Ah~! vous di- rai- je, ma- man, | ce qui cau- se mon tour- ment~?
        Pa- pa veut que je rai- sonne | com- me~u- ne gran- de per- sonne~;
        moi, je dis que les bon- bons | va- lent mieux que la rai- son.""",
    en="""
        Twin- kle, twin- kle, lit- tle star, | how I won- der what you are!
        Up a- bove the world so high, | like a dia- mond in the sky.
        Twin- kle, twin- kle, lit- tle star, | how I won- der what you are!""",
    it="""
        Bril- la, bril- la, stel- la d'or, | chi tu sei non lo so~an- cor.
        Su nel cie- lo, co- sì~in su, | un dia- man- te sem- bri tu.
        Bril- la, bril- la, stel- la d'or, | chi tu sei non lo so~an- cor.""",
    lb="""
        Mam- ma, ech ver- zie- len dir, | wat mech ploot, dat gleef du mir.
        Pa- pa wëll, ech soll ge- scheit | si ge- nee wéi déi grouss Leit~;
        mee ech fan- nen, e Bon- bon | ass vill bes- ser wéi Rai- soun.""",
    de="""
        Fun- kel, fun- kel, klei- ner Stern, | was du bist, das wüsst ich gern.
        Hoch dort o- ben in der Nacht, | wie ein Di- a- mant voll Pracht.
        Fun- kel, fun- kel, klei- ner Stern, | was du bist, das wüsst ich gern.""",
    zh="""
        一 闪 一 闪 亮 晶 晶， | 满 天 都 是 小 星 星。
        挂 在 天 上 放 光 明， | 好 像 许 多 小 眼 睛。
        一 闪 一 闪 亮 晶 晶， | 满 天 都 是 小 星 星。""",
  ),
  # les couplets 2 et 3 de la version enfantine ; en : Jane Taylor (1806), strophes 2 et 3 ; zh : le 2e couplet connu de 小星星
  couplets=[
    dict(
      fr="""
        Ah~! vous di- rai- je, ma- man, | ce qui cau- se mon tour- ment~?
        Pa- pa veut que je de- mande | de la sou- pe~et de la viande~;
        moi, je dis que les bon- bons | va- lent mieux que les mi- gnons.""",
      en="""
        When the bla- zing sun is gone, | when he no- thing shines up- on,
        then you show your lit- tle light, | twin- kle, twin- kle, all the night.
        Twin- kle, twin- kle, lit- tle star, | how I won- der what you are!""",
      it="""
        Quan- do~il so- le se ne va | e la lu- ce più non dà,
        tu ci mo- stri~il tuo chia- ror, | bril- li tut- ta not- te~an- cor.
        Bril- la, bril- la, stel- la d'or, | chi tu sei non lo so~an- cor.""",
      lb="""
        Mam- ma, ech ver- zie- len dir, | wat mech ploot, dat gleef du mir.
        Pa- pa wëll, ech soll beim Dësch | Zopp ies- sen a Fleesch a Fësch~;
        mee ech fan- nen, e Bon- bon | ass vill bes- ser wéi Bouil- lon.""",
      de="""
        Wenn die Son- ne schla- fen geht | und kein Licht am Him- mel steht,
        zeigst du dei- nen klei- nen Schein, | fun- kelst in die Nacht hi- nein.
        Fun- kel, fun- kel, klei- ner Stern, | was du bist, das wüsst ich gern.""",
      zh="""
        太 阳 慢 慢 向 西 沉， | 乌 鸦 回 家 一 群 群。
        星 星 张 着 小 眼 睛， | 闪 闪 烁 烁 到 天 明。
        一 闪 一 闪 亮 晶 晶， | 满 天 都 是 小 星 星。"""),
    dict(
      fr="""
        Ah~! vous di- rai- je, ma- man, | ce qui cau- se mon tour- ment~?
        Pa- pa veut que je re- tienne | des ver- bes la lon- gue~an- tienne~;
        moi, je dis que les bon- bons | va- lent mieux que les le- çons.""",
      en="""
        Then the trav'- ller in the dark | thanks you for your ti- ny spark;
        could not see which way to go, | if you did not twin- kle so.
        Twin- kle, twin- kle, lit- tle star, | how I won- der what you are!""",
      it="""
        Chi cam- mi- na nel- l'o- scur | ti rin- gra- zia, lu- me pur~;
        non sa- preb- be do- ve~an- dar, | se non fos- si lì~a bril- lar.
        Bril- la, bril- la, stel- la d'or, | chi tu sei non lo so~an- cor.""",
      lb="""
        Mam- ma, ech ver- zie- len dir, | wat mech ploot, dat gleef du mir.
        Pa- pa wëll, datt ech all Dag | Ver- be léie- ren, déi~ech net mag~;
        mee ech fan- nen, e Bon- bon | ass vill bes- ser wéi d'Lek- tioun.""",
      de="""
        Wer im Dun- keln wan- dern geht, | dankt dir, dass dein Licht dort steht;
        denn er fän- de nicht nach Haus, | ging dein klei- nes Fun- keln aus.
        Fun- kel, fun- kel, klei- ner Stern, | was du bist, das wüsst ich gern.""",
      zh="""
        夜 里 行 人 赶 路 忙， | 谢 谢 你 的 小 亮 光。
        要 是 没 有 你 照 亮， | 哪 能 看 清 路 方 向。
        一 闪 一 闪 亮 晶 晶， | 满 天 都 是 小 星 星。"""),
  ],
  niveaux={
    # la main gauche roule (basse d'Alberti), toujours près du do
    8: dict(pedale=True,
      mg=r"""
        c8 g e g c g e g | c8 a f a c g e g | c8 a f a c g e g | b,8 g f g c g e g |
        c8 g e g c a f a | c8 g e g b, g d g | c8 g e g c a f a | c8 g e g b, g d g |
        c8 g e g c g e g | c8 a f a c g e g | c8 a f a c g e g | b,8 g f g <c e g>2"""),
    # grands arpèges à gauche ; le chant une octave plus haut, doublé à la tierce ou à la sixte
    9: dict(pedale=True,
      md=r"""
        <e' c''>4\mf <e' c''> <e'' g''> <e'' g''> | <f'' a''>4 <f'' a''> <e'' g''>2 | <d'' f''>4 <d'' f''> <c'' e''> <c'' e''> | <b' d''>4 <b' d''> <e' c''>2 |
        <e'' g''>4\p <e'' g''> <a' f''> <a' f''> | <g' e''>4 <g' e''> <g' b' d''>2 | <e'' g''>4\< <e'' g''> <d'' f''> <d'' f''> | <c'' e''>4 <c'' e''> <b' d''>2\! |
        <e' c''>4\f <e' c''> <e'' g''> <e'' g''> | <f'' a''>4 <f'' a''> <e'' g''>2 | <d'' f''>4 <d'' f''> <c'' e''> <c'' e''> | <b' d''>4 <b' d''> <e' g' c''>2""",
      mg=r"""
        c,8 g, e g c' g e g, | f,8 c a c' c,8 g, e g | f,8 c a c' e,8 c g c' | g,8 d f b c,8 g, e g |
        c,8 g, e g f,8 c a c' | c,8 g, e g g,8 d g b | e,8 c g c' d,8 a, f a | g,8 e c' e g,,8 d, g, b, |
        c,8 g, e g c' g e g, | f,8 c a c' c,8 g, e g | f,8 c a c' e,8 c g c' | g,8 d f b <c, g, c>2"""),
    # Concert : une introduction qui scintille, le thème en octaves, le milieu en octaves brisées puis en doubles croches
    # (à la manière des variations de Mozart), le retour en grands accords et une coda qui s'éteint dans l'aigu
    10: dict(tempo=100, intro=16, pedale=True,
      md=r"""
        \ottava #1 c'''8\p g'' e''' g'' c''' g'' e''' g'' | c'''8 a'' f''' a'' c''' g'' e''' g'' | b''8\< g'' d''' g'' f''' g'' d''' g'' |
        \ottava #0 g''16 f'' e'' d'' c'' b' a' g' f' e' d' e' f' g' a' b'\! |
        <c' e' c''>4\mf <c' c''> <g' c'' g''> <g' g''> | <a' c'' a''>4 <a' a''> <g' c'' g''>2 | <f' a' f''>4 <f' f''> <e' g' e''> <e' e''> | <d' f' d''>4 <d' d''> <c' e' c''>2 |
        g'8\p g'' g' g'' f' f'' f' f'' | e'8 e'' e' e'' d' d'' b' g' |
        g''16\mf a'' g'' fis'' g'' c''' b'' g'' f'' g'' f'' e'' f'' a'' g'' f'' | e''16\< f'' e'' dis'' e'' g'' f'' e'' d'' e'' d'' cis'' d'' g' a' b'\! |
        <c' e' g' c''>4\ff <c' e' g' c''> <g' c'' e'' g''> <g' c'' e'' g''> | <a' c'' f'' a''>4 <a' c'' f'' a''> <g' c'' e'' g''>8 c''16 e'' g'' c''' e''' c''' |
        <f' a' d'' f''>4 <f' a' d'' f''> <e' g' c'' e''> <e' g' c'' e''> | <d' f' b' d''>4 <d' g' b' d''> <c' e' g' c''>2 |
        \ottava #1 c'''8\p g'' e''' g'' c''' a'' f''' a'' | c'''8 aes'' f''' aes'' c''' g'' e''' g'' |
        c''16\pp\< e'' g'' c''' e''' g''' c'''' g'''\! e'''\> c''' \ottava #0 g'' e'' c'' g' e' c'\! | <g' c'' e'' g''>4\f r <c' e' g' c''>2""",
      mg=r"""
        \clef treble <c' e' g'>1 | <c' f' a'>2 <c' e' g'> | <d' f' g'>1 | \clef bass <g, g>1 |
        c,16 g, c e g e c g, c, g, c e g e c g, | f,16 c f a c' a f c c, g, c e g e c g, | f,16 c f a d' a f c e, c e g c' g e c | g,,16 g, d f b f d g, c,8 g, <c e g>4 |
        <e g>4( <c e> <f a> <d f>) | <e g>4( <c e> <g, d g>2) |
        c8 <g c' e'> e <g c' e'> f <a c' f'> d <a c' f'> | g8 <c' e' g'> g <c' e' g'> g, <f g b d'> <g,, g,>4 |
        <c,, c,>8 g,16 c e g e c <c,, c,>8 g,16 c e g e c | <f,, f,>8 c16 f a c' a f <c,, c,>8 g,16 c e g e c |
        <f,, f,>8 d16 f a d' a f <e,, e,>8 c16 e g c' g e | <g,, g,>8 d16 g b d' b g <c,, c,>8 g,16 c e g e c |
        \clef treble <c' e' g'>2 <c' f' a'> | <c' f' aes'>2 <c' e' g'> |
        \clef bass <c, g, c>1 | <g, c e g>4 r <c,, c,>2"""),
  },
)
