# En passant par la Lorraine
# Chaque couplet : une ligne chantée deux fois, puis la suivante, toujours « avec mes sabots ».
# La chanson d'origine enchaîne (la troisième ligne d'un couplet ouvre le suivant, dix lignes donc neuf couplets) ;
# ici chaque couplet prend deux lignes nouvelles, pour raconter toute l'histoire en cinq couplets.
def _couplet(a, b, sabots, dondaine, oh):
    s = ' ' + sabots + ' '
    return a + s + a + s + b + s + dondaine + ' ' + ' '.join([oh] * 3) + ' ' + sabots.rstrip(',') + '.'

_REFRAIN = dict(
    fr=('a- vec mes sa- bots,', 'don- dai- ne,', 'oh~!'),
    en=('in my wood- en shoes,', 'don- dai- ne,', 'oh!'),
    it=('con gli zoc- co- li,', 'don- dai- na,', 'oh!'),
    lb=('mat den Holz- schong un,', 'don- dai- ne,', 'oh!'),
    de=('mit den Holz- schuhn an,', 'don- dai- ne,', 'oh!'),
    zh=('脚 穿 小 木 鞋，', '咚 咚 呐，', '噢！'),
)
_LIGNES = dict(   # dix lignes de huit syllabes
    fr=["En pas- sant par la Lor- rai- ne,", "ren- con- trai trois ca- pi- tai- nes,",
        "Ils m'ont ap- pe- lée vi- lai- ne,", "je ne suis pas si vi- lai- ne,",
        "Puis- que le fils du roi m'ai- me,", "il m'a don- né pour é- tren- ne,",
        "Un bou- quet de mar- jo- lai- ne,", "je l'ai plan- té dans la plai- ne,",
        "S'il fleu- rit, je se- rai rei- ne,", "s'il y meurt, je perds ma pei- ne,"],
    en=["Pass- ing through Lor- raine one morn- ing,", "there I met three gal- lant cap- tains,",
        "And they called me plain and home- ly,", "I am not so plain and home- ly,",
        "For the king's own son does love me,", "and he gave me for a pres- ent,",
        "Sprigs of mar- jo- ram, a po- sy,", "in the o- pen field I set it,",
        "If it blooms, a queen they'll crown me,", "if it dies, my pains are wast- ed,"],
    it=["Tra- ver- san- do la Lo- re- na,", "in- con- trai tre ca- pi- ta- ni,",
        "M'han- no det- to che son brut- ta,", "io non so- no poi sì brut- ta,",
        "Ché~il fi- gliuol del re mi a- ma,", "e m'ha da- to per re- ga- lo,",
        "Un maz- zet di mag- gio- ra- na,", "l'ho pian- ta- to nel- la pia- na,",
        "Se fio- ri- sce, son re- gi- na,", "se poi muo- re, va- na pe- na,"],
    lb=["Koum duerch Lou- tren- gen de Mue- ren,", "stoun- gen do dräi Ka- pi- tä- nen,",
        "An si so- ten, ech wier el- len,", "nee, sou el- le sinn ech guer net,",
        "Kin- neks- jong huet mech jo gä- ren,", "an hie gouf mer fir e Ca- deau,",
        "Ma- jo- ran, e gan- ze Bou- quet,", "goung en dunn an d'Feld do plan- zen,",
        "Bléit en, sinn ech Kin- ni- gin dann,", "stierft en, ass meng Méi ver- lu- er,"],
    de=["Kam durch Loth- rin- gen ge- zo- gen,", "traf drei Haupt- leut auf dem We- ge,",
        "Und sie nann- ten mich so häss- lich,", "bin doch gar nicht all- zu häss- lich,",
        "Denn der Kö- nigs- sohn, der liebt mich,", "und er gab mir zum Ge- schen- ke,",
        "Ei- nen klei- nen Ma- jo- ran- strauß,", "pflanzt ihn drau- ßen auf dem Fel- de,",
        "Blüht er, werd ich Kö- ni- gin sein,", "stirbt er, war die Müh ver- ge- bens,"],
    zh=["当 我 走 过 洛 林 地 方，", "遇 见 三 位 上 尉 先 生，",
        "他 们 说 我 长 得 难 看，", "其 实 我 并 不 算 难 看，",
        "因 为 王 子 他 喜 欢 我，", "他 曾 送 我 一 份 礼 物，",
        "一 束 芬 芳 的 马 郁 兰，", "我 把 它 种 在 田 野 上，",
        "如 果 开 花 我 当 王 后，", "如 果 枯 萎 白 费 辛 苦，"],
)
_COUPLETS = [{l: _couplet(v[2 * i], v[2 * i + 1], *_REFRAIN[l]) for l, v in _LIGNES.items()} for i in range(5)]

CHANSON = dict(
  titre='En passant par la Lorraine',
  dessin='👞',
  origine='fr',
  mesure='6/8',
  levee=1.5,  # en noires
  tempo=120,  # noires par minute
  debut=13,  # niveau 1 : « En passant par la Lorraine, avec mes sabots »
  melodie="""
    c'4 c'8 | g'4 g'8 g'4 g'8 | a'4 f'8 g'4 g'8 | a'4 a'8 g'4. |
    r4. c'4 c'8 | g'4 g'8 g'4 g'8 | a'4 f'8 g'4 g'8 | a'4 a'8 g'4. |
    r4. g'4 g'8 | c''4 g'8 g'4 f'8 | e'4 d'8 e'4 e'8 | e'4 g'8 g'4 f'8 |
    e'4 d'8 c'4 e'8 | g'4. r4. | a'4 f'8 d'4 b8 | c'4. r4.""",
  doigts="""1 1 4 4 4 4 5 3 4 4 5 5 4
            1 1 4 4 4 4 5 3 4 4 5 5 4
            2 2 5 2 5 4 3 2 3 3 3 5 5 4 3 2 1 3 5
            5 3 2 1 2""",
  cinq_doigts="""
    c'4 c'8 | g'4 g'8 g'4 g'8 | g'4 f'8 g'4 g'8 | f'4 f'8 g'4. |
    r4. c'4 c'8 | g'4 g'8 g'4 g'8 | g'4 f'8 g'4 g'8 | f'4 f'8 g'4. |
    r4. g'4 g'8 | g'4 g'8 g'4 f'8 | e'4 d'8 e'4 e'8 | e'4 g'8 g'4 f'8 |
    e'4 d'8 c'4 e'8 | g'4. r4. | g'4 f'8 d'4 d'8 | c'4. r4.""",
  accords="""
    N*1.5 | C*3 | F*1.5 C*1.5 | F*1.5 C*1.5 | C*3 | C*3 | F*1.5 C*1.5 | F*1.5 C*1.5 |
    C*3 | C*1.5 G7*1.5 | C*3 | C*1.5 G7*1.5 | C*3 | C*3 | F*1.5 G7*1.5 | C*3""",
  paroles=_COUPLETS[0],
  couplets=_COUPLETS[1:],
  niveaux={
    # La main gauche roule en croches, trois par trois
    8: dict(pedale=True,
      md=r"""
        c'4\mf c'8 | g'4 g'8 g'4 g'8 | a'4 f'8 g'4 g'8 | a'4 a'8 g'4. |
        r4. c'4\p c'8 | g'4 g'8 g'4 g'8 | a'4 f'8 g'4 g'8 | a'4 a'8 g'4. |
        r4. g'4\f g'8 | c''4 g'8 g'4 f'8 | e'4 d'8 e'4 e'8 | e'4 g'8 g'4 f'8 |
        e'4 d'8 c'4 e'8 | g'4. r4. | a'4 f'8 d'4 b8 | c'4. r4.""",
      mg=r"""
        r4. | c8 e g c e g | c8 f a c e g | c8 f a c e g |
        c8 e g c4. | c8 e g c e g | c8 f a c e g | c8 f a c e g |
        c8 e g e4. | c8 e g b, d g | c8 e g c e g | c8 e g b, f g |
        c8 e g c e g | c8 e g c' g e | c8 f a b, d g | c8 e g c4."""),
    # Grands arpèges à gauche, le chant une octave plus haut, en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        c''4\mf c''8 | <e'' g''>4 g''8 <e'' g''>4 g''8 | <f'' a''>4 f''8 <e'' g''>4 g''8 | <f'' a''>4 a''8 <e'' g''>4. |
        r4. <e' c''>4\p c''8 | <e'' g''>4 g''8 <e'' g''>4 g''8 | <f'' a''>4 f''8 <e'' g''>4 g''8 | <f'' a''>4 a''8 <e'' g''>4. |
        r4. <b' g''>4\f g''8 | <e'' g'' c'''>4 g''8 <b' g''>4 f''8 | <c'' e''>4 d''8 <c'' e''>4 e''8 | <c'' e''>4 g''8 <b' g''>4 f''8 |
        <c'' e''>4 d''8 <e' c''>4 e''8 | <e'' g''>4. r4. | <f'' a''>4 f''8 <f' d''>4 b'8 | <e' g' c''>4. r4.""",
      mg=r"""
        r4. | c,8 g, e g e g, | f,8 c a c,8 g, e | f,8 c a c,8 g, e |
        c,8 g, e g4. | c,8 g, e g e g, | f,8 c a c,8 g, e | f,8 c a c,8 g, e |
        c,8 g, e g,8 d b | c,8 g, e g,8 d f | c,8 g, e g e g, | c,8 g, e g,8 d f |
        c,8 g, e g e g, | c,8 g, e g c' e' | f,8 c a g,,8 d, b, | c,8 g, e c'4."""),
    # Concert : les sabots qui approchent, le chant en accords sur une basse qui saute, un écho tout doux,
    # puis la fin du couplet reprise en doubles croches et une dernière pirouette
    10: dict(tempo=112, intro=12, pedale=True,
      md=r"""
        r4. | a''4\mp-. f''8-. d''4-. b'8-. | c''4 e''8 g''4. | <a' a''>4\mf <f' f''>8 <d' d''>4 <b b'>8 |
        <c' e' g' c''>4. <c' c''>4\f <c' c''>8 |
        <g' c'' e'' g''>4 <g' g''>8 <g' e'' g''>4 <g' g''>8 | <a' c'' f'' a''>4 <f' f''>8 <g' c'' e'' g''>4 <g' g''>8 |
        <a' c'' f'' a''>4 <a' a''>8 <g' c'' e'' g''>4. |
        g''16 e'' c'' g' e' c' c'4\p c'8 |
        <e' g'>4 g'8-. <e' g'>4 g'8-. | <f' a'>4 f'8 <e' g'>4 g'8 | <f' a'>4 a'8 <e' g'>4. |
        r4. <g' b' d'' g''>4\f <g' g''>8 |
        <c'' e'' g'' c'''>4 <g' g''>8 <g' b' d'' g''>4 <f' f''>8 | <e' g' c'' e''>4 <d' d''>8 <e' g' c'' e''>4 <e' e''>8 |
        <e' g' c'' e''>4 <g' g''>8 <g' b' d'' g''>4 <f' f''>8 | <e' g' c'' e''>4 <d' d''>8 <c' e' g' c''>4 <e' e''>8 |
        <g' c'' e'' g''>4. r4. | <a' c'' f'' a''>4\ff <f' f''>8 <d' f' g' d''>4 <b b'>8 |
        <c' e' g' c''>4. g''16\mf d'' b' g'' g'' d'' |
        c'''16 g'' e'' c''' g'' e'' g'' d'' b' g'' f'' d'' | e''16 c'' g' e'' d'' g' e'' c'' g' e'' e'' c'' |
        e''16 c'' g' e'' g'' e'' g'' d'' b' g'' f'' d'' | e''16 c'' g' e'' d'' g' c'' g' e' c'' e'' c'' |
        g''16\< c''' e''' g''' e''' c''' g''\> e'' c'' g' e' c'\! | <a' c'' f'' a''>4\ff <f' f''>8 <d' f' g' d''>4 <b b'>8 |
        <c' e' g' c''>4. r4. |
        a''4\p-. f''8-. d''4-. b'8-. | c''8\< e'' g'' c''' e''' g'''\! | <c''' e''' g''' c''''>4\ff r8 <c' e' g' c''>4.""",
      mg=r"""
        r4. | <f a c'>4. <f g b>4. | <e g c'>4. <e g c'>4 r8 | <f, c f>4. <g,, d, g,>4. |
        <c, g, c>4. r4. |
        c,4 <e g c'>8 g,4 <e g c'>8 | f,4 <f a c'>8 c,4 <e g c'>8 |
        f,4 <f a c'>8 c,4 <e g c'>8 |
        <c, g, c>4. r4. |
        c8 g c' c g c' | f,8 c a c g c' | f,8 c a c g c' |
        c8 g c' <g,, g,>4. |
        c,4 <g c' e'>8 g,,4 <g b d'>8 | c,4 <e g c'>8 g,4 <e g c'>8 |
        c,4 <e g c'>8 g,,4 <f g b>8 | c,4 <e g c'>8 <c, c>4 r8 |
        c,8\< g, c e g c'\! | f,4 <f a c'>8 g,,4 <d f g>8 |
        <c, c>4. <g,, g,>4. |
        c,4 <e g c'>8 g,,4 <f g b>8 | c,4 <e g c'>8 g,4 <e g c'>8 |
        c,4 <e g c'>8 g,,4 <f g b>8 | c,4 <e g c'>8 g,4 <e g c'>8 |
        <c, g, c>4. r4. | f,4 <f a c'>8 g,,4 <d f g>8 |
        <c, g, c>4. r4. |
        <f a c'>4. <f g b>4. | <e g c'>4. r4. | <c, g, c>4 r8 <c,, c,>4."""),
  },
)
