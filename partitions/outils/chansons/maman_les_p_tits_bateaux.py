# Maman, les p'tits bateaux
# Corrigé : « ils ne march'raient pas » (deux doubles croches, comme « s'ils n'en avaient pas »), une syllabe par note, les accords
# (la première mesure est sur sol7). Le second couplet reprend la question et finit par « Va, quand tu seras grand ».
# Aux niveaux 8 à 10 le chant est une octave plus haut, pour laisser la place à la main gauche.
DEBUT = dict(
  fr="""Ma- | man, les p'tits ba- | teaux qui vont sur | l'eau ont- ils des | jam- bes~? Mais |
        oui, mon gros bê- | ta, s'ils n'en a- vaient | pas, ils ne mar- ch'raient | pas~!""",
  en="""Mam- | ma, the lit- tle | boats that sail the | sea, have they got | legs, then? Why, |
        yes, you sil- ly | goose, if they had no | legs, then they could not | walk!""",
  it="""Di', | mam- ma, le bar- | chet- te van sul | mar, ma han- no | gam- be? Ma |
        sì, scioc- chi- no | mio, sen- za gam- be, | no, non po- treb- ber~an- | dar!""",
  lb="""Ma- | ma, déi Schëf- fer | kleng, déi schwam- men | do, hunn déi och | Been, so? Ma |
        jo, mäin dom- me | Jong, hät- te si keng | Been, géi- fe si net | goen!""",
  de="""Ma- | ma, die Schiff- lein | klein dort auf dem | See, die ha- ben | Bei- ne? Na |
        klar, mein klei- ner | Tropf, oh- ne Bei- ne, | schau, kä- men sie nicht | weit!""",
  zh="""妈 | 妈， 那 些 小 | 船 漂 在 水 | 上， 它 们 有 | 腿 吗？ 当 |
        然， 我 的 傻 | 瓜， 如 果 没 有 | 腿， 它 们 走 不 | 了！""",
)
SUITES = [
  dict(
    fr="Al- | lant droit de- vant | eux, ils | font le tour du | mon- de, mais | comm' la terre est | ron- de, ils | re- vien- nent chez | eux.",
    en="They | sail straight on a- | head, all | round the world they | wan- der, but | since the earth is | round, dear, they | come back home a- | gain.",
    it="Van | sem- pre drit- ti~in | là, fan | tut- to~il gi- ro~al | mon- do, ma | ton- da è la | ter- ra, e~a | ca- sa tor- ne- | ran.",
    lb="Si | fue- re riicht vi- | run, bis | si ëm d'Welt ge- | fuer sinn, a | well eis Äerd jo | ronn ass, da | kom- me si nees | heem.",
    de="Sie | fah- ren gra- de- | aus, ganz | um die wei- te | Er- de, doch | weil die Er- de | rund ist, so | kom- men sie nach | Haus.",
    zh="它 | 们 一 直 向 | 前， 绕 | 着 世 界 转 | 一 圈， 因 | 为 地 球 是 | 圆 的， 最 | 后 又 回 到 | 家。"),
  dict(
    fr="Va, | quand tu se- ras | grand, tu | sau- ras com- ment | fai- re, pour | lut- ter vail- lam- | ment con- tre | la mer et le | vent.",
    en="Go, | when you're big and | strong, you'll | know just how to | do it, to | bat- tle brave and | true with the | o- cean and the | wind.",
    it="Va, | quan- do cre- sce- | rai, sa- | prai ben co- me | fa- re, lot- | tan- do con va- | lor con- tro~il | ven- to e~il gran | mar.",
    lb="Géi, | bass de ee- mol | grouss, da | weess de, wat ze | maa- chen, a | kämpfs mat vol- lem | Mutt géint de | Wand an och géint | d'Mier.",
    de="Geh, | wenn du groß einst | bist, dann | weißt du, wie man's | an- stellt, und | kämpfst mit tap- frem | Mut ge- gen | Wind und wil- des | Meer.",
    zh="去 | 吧， 等 你 长 | 大， 你 | 就 知 道 怎 | 么 做， 勇 | 敢 地 去 战 | 斗， 迎 着 | 大 海 和 狂 | 风。"),
]
STROPHES = [{l: DEBUT[l] + ' ' + s[l] for l in DEBUT} for s in SUITES]

# les vagues de la main gauche du concert, par accord
VAGUE = dict(C="c,16 g, c e g e c g,", G="g,,16 d, g, b, f b, g, d,", B="b,,16 g, d f g f d g,", A="a,,16 e, a, c e c a, e,")
ROULE = dict(C="c8 g e g", G="b,8 g f g", D="d8 g f g", A="a,8 e c e")
ARPEGE = dict(C="c,8 g, e g", G="g,8 d f b", A="a,,8 e, c e", H="c,8 g, e c'")
suite = lambda motifs, lettres: ' | '.join(motifs[x] for x in lettres)

CHANSON = dict(
  titre="Maman, les p'tits bateaux",
  dessin='🚢',
  origine='fr',
  mesure='2/4',
  levee=0.5,  # en noires
  tempo=80,  # noires par minute
  debut=15,  # niveau 1 : « Maman, les p'tits bateaux qui vont sur l'eau ont-ils des jambes ? »
  melodie="""
    g8 | g8 f'8 e'8 d'8 | c'8 g8 a8 c'8 | b8 g8 a8 b8 |
    c'4 c'8 g8 | g8 f'8 e'8 d'8 | c'8 g16 g16 a8 c'8 | b8 g16 g16 a8 b8 |
    c'4 r8 g'8 | g'8 e'8 e'8 c'8 | c'4. e'8 | g'8 g'8 g'8 g'8 |
    e'4 c'8 g'8 | g'8 e'8 e'8 c'8 | c'4 c'8 e'8 | g'8 g'8 g'8 g'8 |
    c'4. r8""",
  doigts="1 1 5 4 3 2 1 2 4 3 1 2 3 4 4 1  1 5 4 3 2 1 1 2 4 3 1 1 2 3 4 5  5 3 3 1 1 3 5 5 5 5 3 1 5  5 3 3 1 1 1 3 5 5 5 5 1",
  cinq_doigts="""
    g'8 | g'8 f'8 e'8 d'8 | c'8 d'8 e'8 c'8 | d'8 d'8 e'8 d'8 |
    c'4 c'8 g'8 | g'8 f'8 e'8 d'8 | c'8 d'16 d'16 e'8 c'8 | d'8 d'16 d'16 e'8 d'8 |
    c'4 r8 g'8 | g'8 e'8 e'8 c'8 | c'4. e'8 | g'8 g'8 g'8 g'8 |
    e'4 c'8 g'8 | g'8 e'8 e'8 c'8 | c'4 c'8 e'8 | g'8 g'8 g'8 g'8 |
    c'4. r8""",
  accords="""
    N*0.5 | G7*2 | C*2 | G7*2 | C*2 | G7*2 | C*2 | G7*2 |
    C*2 | C*2 | C*2 | G7*2 | C*2 | C*2 | Am*2 | G7*2 |
    C*2""",
  paroles=STROPHES[0],
  couplets=STROPHES[1:],
  niveaux={
    # La main gauche roule, le chant une octave plus haut
    8: dict(intro=4, pedale=True,
      md=r"""
        r8 | g''8\mf g''8 g''8 g''8 | c''4 r8
        g'8 | g'8 f''8 e''8 d''8 | c''8 g'8 a'8 c''8 | b'8 g'8 a'8 b'8 |
        c''4 c''8 g'8 | g'8 f''8 e''8 d''8 | c''8 g'16 g'16 a'8 c''8 | b'8 g'16 g'16 a'8 b'8 |
        c''4 r8 g''8 | g''8 e''8 e''8 c''8 | c''4. e''8 | g''8 g''8 g''8 g''8 |
        e''4 c''8 g''8 | g''8 e''8 e''8 c''8 | c''4 c''8 e''8 | g''8 g''8 g''8 g''8 |
        c''4. e''8\break | g''8 g''8 g''8 g''8 | c'''4 r4""",
      mg="r8 | b,8 g f g | c8 g e r8 | " + suite(ROULE, 'GCDCGCDCCCGCCAG') + " | c8 g e r8 | b,8 g f g | <c e g>4 r4"),
    # Grands arpèges : le chant en tierces et en sixtes
    9: dict(intro=4, pedale=True,
      md=r"""
        r8 | <b' g''>8\mf <d'' g''>8 <f'' g''>8 <d'' g''>8 | <e' g' c''>4 r8
        g'8 | g'8 <d'' f''>8 <c'' e''>8 <b' d''>8 | <e' c''>8 g'8 a'8 <e' c''>8 | <d' b'>8 g'8 a'8 <f' b'>8 |
        <e' c''>4 <e' c''>8 g'8 | g'8 <d'' f''>8 <c'' e''>8 <b' d''>8 | <e' c''>8 g'16 g'16 a'8 <e' c''>8 | <d' b'>8 g'16 g'16 a'8 <f' b'>8 |
        <e' c''>4 r8 g''8 | <e'' g''>8 <c'' e''>8 <c'' e''>8 <e' c''>8 | <e' g' c''>4. <c'' e''>8 | <b' g''>8 <d'' g''>8 <f'' g''>8 <d'' g''>8 |
        <c'' e''>4 <e' c''>8 g''8 | <e'' g''>8 <c'' e''>8 <c'' e''>8 <e' c''>8 | <e' a' c''>4 <a' c''>8 <c'' e''>8 | <b' g''>8 <d'' g''>8 <f'' g''>8 <d'' g''>8 |
        <e' g' c''>4. <c'' e''>8\break | <b' g''>8 <d'' g''>8 <f'' g''>8 <d'' g''>8 | <e'' g'' c'''>4 r4""",
      mg="r8 | g,8 d f b | c,8 g, e r8 | " + suite(ARPEGE, 'GCGCGCGCCHGCCAG') + " | c,8 g, e r8 | g,8 d f b | <c, g, c>4 r4"),
    # Concert : la mer en introduction, des vagues à la main gauche, le chant en tierces puis en octaves et en accords, une vraie fin
    10: dict(intro=8, pedale=True,
      md=r"""
        r8 | g''16\mp e'' c'' e'' g'' e'' c'' e'' | a''16 f'' c'' f'' a'' f'' c'' f'' | g''16\< d'' b' d'' g'' f'' d'' b'\! | <e' g' c''>4 r8
        g'8\mf | <d' g'>8 <d'' f''>8 <c'' e''>8 <b' d''>8 | <e' g' c''>8 g'8 <f' a'>8 <e' g' c''>8 | <d' f' b'>8 g'8 <f' a'>8 <f' g' b'>8 |
        <e' g' c''>4 <e' g' c''>8 g'8 | <d' g'>8 <d'' f''>8 <c'' e''>8 <b' d''>8 | <e' g' c''>8 g'16 g'16 <f' a'>8 <e' g' c''>8 | <d' f' b'>8 g'16 g'16 <f' a'>8 <f' g' b'>8 |
        <e' g' c''>4 c''16 e''16 <g' g''>8\f | <g' c'' e'' g''>8 <e' e''>8 <e' e''>8 <c' c''>8 | <c' e' g' c''>4. <e' e''>8 | <g' b' d'' g''>8 <g' g''>8 <g' d'' f'' g''>8 <g' g''>8 |
        <e' g' c'' e''>4 <c' c''>8 <g' g''>8 | <g' c'' e'' g''>8 <e' e''>8 <e' e''>8 <c' c''>8 | <c' e' a' c''>4 <c' c''>8 <e' e''>8 | <g' b' d'' g''>8\< <g' g''>8 <g' d'' f'' g''>8 <g' g''>8\! |
        <c' e' g' c''>4. <e' e''>8\break | <g' b' d'' g''>8\ff <g' g''>8 <g' d'' f'' g''>8 <g' g''>8 | <c'' e'' g'' c'''>8 g''16 e'' c'' g' e' c' | <f' g' b'>8-> r8 <e' g' c''>4->""",
      mg="r8 | <c g>2 | <c f a>2 | <g, f>2 | <c, c>4 r8 r8 | " + suite(VAGUE, 'GCBCGCBCCCGCCAG')
         + " | c,16 g, c e g8 r8 | " + VAGUE['G'] + " | <c, c>4 r4 | <g,, g,>8-> r8 <c, c>4->"),
  },
)
