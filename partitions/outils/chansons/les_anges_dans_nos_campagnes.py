# Les anges dans nos campagnes
# Chaque strophe : un couplet (quatre vers) puis le refrain « Gloria in excelsis Deo », deux fois.

# --- la mélodie
VERS = "e'4 e' e' g' | g'4. f'8 e'2 | e'4 d' e' g' | e'4. d'8 c'2"          # deux vers ; le couplet = deux fois
GLORIA = "g'2 a'8 g' f' e' | f'2 g'8 f' e' d' | e'2 f'8 e' d' c' | d'4. g8 g2 | c'4 d' e' f' | e'2 d'2"
GLORIA_5 = "g'2 g'8 g' f' e' | f'2 g'8 f' e' d' | e'2 f'8 e' d' c' | d'4. g'8 g'2 | c'4 d' e' f' | e'2 d'2"
ACC_V = "C*4 | G7*2 C*2 | C*4 | C*1 G7*1 C*2"
ACC_G = "C*2 Am*2 | Dm*2 G7*2 | C*2 F*2 | G*4 | C*3 F*1 | C*2 G7*2"
DOIGTS_V = "3 3 3 5 5 4 3 3 2 3 5 3 2 1"
DOIGTS_G = "4 5 4 3 2 3 4 3 2 1 3 4 3 2 1 2 1 1 2 3 4 5 4 3"


def tout(v, g, fin):
    return ' | '.join([v, v, g, g, fin])


# --- les paroles : quatre vers par couplet, puis le refrain en latin (en chinois : « gloire au vrai Dieu »)
def refrain(glo, ri, a, deo, deo_fin):
    melisme = ' '.join([glo] + ['_'] * 15 + [ri, a])
    return ' | '.join([melisme, deo, melisme, deo_fin])


LATIN = refrain('Glo-', 'ri-', 'a', 'in ex- cel- sis De- o!', 'in ex- cel- sis De- _ o!')
REFRAINS = dict(fr=LATIN.replace('o!', 'o~!'), en=LATIN, it=LATIN, lb=LATIN, de=LATIN,
                zh=refrain('荣', '耀', '_', '荣 耀 归 于 真 神，', '荣 耀 归 于 真 _ 神！'))
COUPLETS = [
  dict(
    fr=("Les an- ges dans nos cam- pagnes", "ont en- ton- né l'hymn' des cieux,", "et l'é- cho de nos mon- tagnes", "re- dit ce chant mé- lo- dieux~:"),
    en=("An- gels we have heard on high", "sweet- ly sing- ing o'er the plains,", "and the moun- tains in re- ply", "e- cho- ing their joy- ous strains:"),
    it=("Can- tan gli~an- ge- li las- sù", "l'in- no dol- ce del Si- gnor,", "e dai mon- ti vie- ne giù", "l'e- co di quel can- to~an- cor:"),
    lb=("D'En- ge- le san- gen um Feld", "Him- mels- lid- der fir d'ganz Welt,", "an de Bier- ger kléngt et no,", "wid- der- hëlt dat Lidd e- sou:"),
    de=("En- gel sin- gen durch die Nacht", "Him- mels- lie- der auf dem Feld,", "und das E- cho ist er- wacht,", "trägt den Ju- bel in die Welt:"),
    zh=("天 使 来 到 田 野 间，", "高 唱 天 上 的 颂 赞，", "群 山 响 起 了 回 声，", "把 这 歌 儿 传 四 方：")),
  dict(
    fr=("Ber- gers, pour qui cet- te fête~?", "Quel est l'ob- jet de ces chants~?", "Quel vain- queur, quel- le con- quête", "mé- ri- te ces cris triom- phants~?"),
    en=("Shep- herds, why this ju- bi- lee?", "Why your joy- ous strains pro- long?", "What the glad- some tid- ings be", "which in- spire your heav'n- ly song?"),
    it=("Pa- sto- ri, per- ché can- tar?", "Chi vo- le- te fe- steg- giar?", "Qual vit- to- ria, qua- le re", "tan- ti can- ti vuol per sé?"),
    lb=("Hier- den, sot, wat fei- ert dir?", "Fir wie sinn déi Lid- der hei?", "Wéi e Kin- nek kënnt bei eis,", "datt dir sangt mat sou vill Freed?"),
    de=("Hir- ten, sagt, was fei- ert ihr?", "Wem er- klingt der fro- he Sang?", "Wel- cher Sie- ger kommt denn hier,", "dem ge- bührt so hel- ler Klang?"),
    zh=("牧 人 啊， 为 谁 欢 庆？", "歌 声 为 何 响 不 停？", "是 哪 一 位 得 胜 者，", "值 得 人 们 这 样 唱？")),
  dict(
    fr=("Ils an- non- cent la nais- sance", "du li- bé- ra- teur d'Is- raël,", "et, pleins de re- con- nais- sance,", "chan- tent ce jour so- len- nel~:"),
    en=("Come to Beth- le- hem and see", "Him whose birth the an- gels sing;", "come, a- dore on bend- ed knee", "Christ the Lord, the new- born King:"),
    it=("Di- con che~è na- to Ge- sù,", "d'I- sra- e- le~il Sal- va- tor,", "e rin- gra- zia- no las- sù", "can- tan- do con tut- to~il cuor:"),
    lb=("Si ver- kën- ne- gen eis haut:", "De Ret- ter vun Is- ra- el~!", "Vol- ler Dank, sou san- ge si", "op dë- sem hel- le- gen Dag:"),
    de=("Sie ver- kün- den uns ge- schwind:", "Is- ra- els Er- lö- ser kam!", "Dank- bar sin- gen sie dem Kind", "an dem Tag so wun- der- sam:"),
    zh=("他 们 报 告 好 消 息：", "以 色 列 救 主 降 生，", "满 心 感 恩 齐 歌 唱，", "庆 祝 这 神 圣 一 天：")),
  dict(
    fr=("Cher- chons tous l'heu- reux vil- lage", "qui l'a vu naî- tre~en ses toits~;", "of- frons- lui le ten- dre~hom- mage", "de nos cœurs et de nos voix~!"),
    en=("See Him in a man- ger laid,", "whom the choirs of an- gels praise;", "Ma- ry, Jo- seph, lend your aid,", "while our hearts in love we raise:"),
    it=("Su, cer- chia- mo la cit- tà", "do- ve~è na- to~il Re- den- tor;", "of- fria- mo con u- mil- tà", "vo- ce, can- to~e tut- to~il cuor!"),
    lb=("Kommt, mir si- chen dat klengt Duerf,", "wou dat Kand ge- buer ginn ass;", "brén- ge mir him Häerz a Stëmm,", "a mir san- ge frou fir hien!"),
    de=("Sucht mit uns den klei- nen Ort,", "wo das Kind ge- bo- ren ist!", "Bringt ihm Herz und Lie- der dort,", "grüßt den Hei- land Je- sus Christ!"),
    zh=("快 去 寻 找 那 小 村，", "圣 婴 就 在 那 里 生；", "献 上 我 们 的 心 意，", "用 心 用 歌 来 敬 拜！")),
]
STROPHES = [{l: ' | '.join(v) + ' | ' + REFRAINS[l] for l, v in c.items()} for c in COUPLETS]

# --- niveau 8 : la mélodie une octave plus haut, basse d'Alberti ; l'introduction annonce « in excelsis Deo »
V8_D = "e''4 e'' e'' g'' | g''4. f''8 e''2 | e''4 d'' e'' g'' | e''4. d''8 c''2"
G8_D = "g''2 a''8 g'' f'' e'' | f''2 g''8 f'' e'' d'' | e''2 f''8 e'' d'' c'' | d''4. g'8 g'2 | c''4 d'' e'' f'' | e''2 d''2"
V8_G = "c8 g e g c g e g | b,8 g f g c g e g | c8 g e g c g e g | c8 g b, g c g e g"
G8_G = "c8 g e g a, e c e | d8 a f a b, g f g | c8 g e g c a f a | b,8 g d g b, g d g | c8 g e g e g f a | g,8 e c e g, f b, f"

# --- niveau 9 : tierces et sixtes à droite, grands arpèges à gauche
V9_D = """<c'' e''>4 <c'' e''> <c'' e''> <e'' g''> | <b' d'' g''>4. f''8 <g' c'' e''>2 |
    <c'' e''>4 <b' d''> <c'' e''> <e'' g''> | <g' e''>4. <f' d''>8 <e' g' c''>2"""
G9_D = """<e'' g''>2 <f'' a''>8 <e'' g''> <d'' f''> <c'' e''> | <d'' f''>2 <e'' g''>8 <d'' f''> <c'' e''> <b' d''> |
    <c'' e''>2 <d'' f''>8 <c'' e''> <b' d''> <a' c''> | <g' b' d''>4. g'8 <b d' g'>2 |
    <e' c''>4 <f' d''> <g' e''> <a' f''> | <g' c'' e''>2 <f' b' d''>2"""
V9_G = "c,8 g, c e g e c g, | g,,8 d, b, f c, g, e g | c,8 g, c e g e c g, | g,8 e g,, f, c, g, e c"
G9_G = """c,8 g, e g a,, e, c e | d,8 a, f a g,,8 d, b, f | c,8 g, e g f,8 c a c' | g,,8 d, g, b, d b, g, d, |
    c,8 g, c e g e f, c | g,,8 g, c e g,, d, b, f"""

# --- niveau 10, « Concert » : le Gloria annoncé tout doucement, le couplet en grands accords puis en boîte à musique
#     (le chant à la main gauche sous un carillon de doubles croches), le premier Gloria en octaves sur un torrent d'arpèges,
#     le second en guirlandes ; à la fin, un écho lointain, l'« amen » et l'accord final
INTRO_D = """<e'' g''>2\\p <f'' a''>8 <e'' g''> <d'' f''> <c'' e''> | <d'' f''>2 <e'' g''>8 <d'' f''> <c'' e''> <b' d''> |
    <e' c''>4\\< <f' d''> <g' e''> <a' f''>\\! | <g' c'' e''>2\\mf <f' b' d''>2\\break"""
INTRO_G = "<c g>2 <a, e>2 | <d a>2 <g, f>2 | <c g>2. <a, f>4 | <g, e>2 <g, f>2"
V10_D = """<e' g' c'' e''>4\\mf <e' g' e''> <e' g' e''> <g' c'' e'' g''> | <g' b' d'' g''>4. <f' f''>8 <e' g' c'' e''>2 |
    <e' g' c'' e''>4 <d' g' d''> <e' g' c'' e''> <g' c'' e'' g''> | <e' g' c'' e''>4. <d' f' b' d''>8 <c' e' g' c''>2 |
    \\ottava #1 c'''16\\p g'' e''' g'' c''' g'' e''' g'' c''' g'' e''' g'' c''' g'' e''' g'' | d'''16 g'' f''' g'' d''' g'' f''' g'' c''' g'' e''' g'' c''' g'' e''' g'' |
    c'''16 g'' e''' g'' c''' g'' e''' g'' c''' g'' e''' g'' c''' g'' e''' g'' | c'''16 g'' e''' g'' b'' g'' f''' g'' c''' g'' e''' g'' c'''4 \\ottava #0"""
V10_G = """c,8 g, e g c' g e g, | g,,8 d, b, f c, g, e g | c,8 g, e g c' g e g, | g,8 e g,, f, c, g, e c |
    \\clef treble <c' e'>4 <c' e'> <c' e'> <e' g'> | <b g'>4. <b f'>8 <c' e'>2 | <c' e'>4 <b d'> <c' e'> <e' g'> | <g e'>4. <f d'>8 <e c'>2 \\clef bass"""
G10_D = """<g' c'' e'' g''>2\\f <a' a''>8 <g' g''> <f' f''> <e' e''> | <f' a' d'' f''>2 <g' g''>8 <f' f''> <e' e''> <d' d''> |
    <e' g' c'' e''>2 <f' f''>8 <e' e''> <d' d''> <c' c''> | <d' g' b' d''>4. <g g'>8 <g b d' g'>2 |
    <c' e' c''>4 <d' f' d''> <e' g' e''> <f' a' f''> | <e' g' c'' e''>2 <d' f' b' d''>2 |
    g''16 e'' c'' e'' g'' e'' c'' e'' <a' a''>8 <g' g''> <f' f''> <e' e''> | f''16 d'' a' d'' f'' d'' a' d'' <g' g''>8 <f' f''> <e' e''> <d' d''> |
    e''16 c'' g' c'' e'' c'' g' c'' <f' f''>8 <e' e''> <d' d''> <c' c''> | <d' g' b' d''>4. <g g'>8 <g b d' g'>2 |
    <c' e' c''>4\\< <d' f' d''> <e' g' e''> <f' a' f''>\\! | <e' g' c'' e''>2\\ff <d' f' b' d''>2 | <c' e' g' c''>1\\break"""
G10_G = """c,16 g, c e g e c g, a,,16 e, a, c e c a, e, | d,16 a, d f a f d a, g,,16 d, g, b, f b, g, d, |
    c,16 g, c e g e c g, f,,16 c, f, a, c a, f, c, | g,,16 d, g, b, d b, g, d, g,,16 d, g, b, d b, g, d, |
    c,16 g, c e g e c g, c,16 g, c e f,,16 c, f, a, | g,,16 g, c e g e c g, g,,16 g, b, d f d b, g, |
    c,8 g, e g a,, e, c e | d,8 a, f a g,, d, b, f | c,8 g, e g f,, c, a, c | g,,8 d, g, b, d b, g, d, |
    <c, c>2 <e, e>4 <f, f>4 | <g,, g,>2 <g,, g,>2 | c,8 g, c e g e c g,"""
FIN_D = """\\ottava #1 c'''4\\p d''' e''' f''' | e'''2 d'''2 \\ottava #0 | <a' c'' f''>1\\mf | <g' c'' e''>2\\< <c'' e'' g''>2\\! | <e'' g'' c''' e'''>1\\f\\fermata"""
FIN_G = "<e g c'>1 | <g c' e'>2 <g b f'>2 | f,,8 c, f, a, c f a c' | c,8 g, c e g e c g, | <c,, c,>1\\fermata"

CHANSON = dict(
  titre='Les anges dans nos campagnes',
  dessin='👼',
  origine='fr',
  mesure='4/4',
  tempo=108,  # noires par minute
  debut=14,  # niveau 1 : « Les anges dans nos campagnes ont entonné l'hymne des cieux »
  melodie=tout(VERS, GLORIA, "c'1"),
  doigts=' '.join([DOIGTS_V, DOIGTS_V, DOIGTS_G, DOIGTS_G, '2']),
  cinq_doigts=tout(VERS, GLORIA_5, "c'1"),
  accords=tout(ACC_V, ACC_G, 'C*4'),
  paroles=STROPHES[0],
  couplets=STROPHES[1:],
  niveaux={
    8: dict(intro=8, pedale=True,
      md="c''4\\mf d'' e'' f'' | e''2 d''2 | " + tout(V8_D, G8_D, "c''1") + " | <a' c'' f''>2 <a' c'' f''>2 | <g' c'' e''>1",
      mg='c8 g e g e g f a | g,8 e c e g, f b, f | ' + tout(V8_G, G8_G, 'c8 g e g c g e g') + ' | f,8 c a, c f, c a, c | <c, g, c>1'),
    9: dict(intro=8, pedale=True,
      md="<e' c''>4\\mf <f' d''> <g' e''> <a' f''> | <g' c'' e''>2 <f' b' d''>2 | " + tout(V9_D, G9_D, "<e' g' c''>1")
         + " | <a' c'' f''>2 <a' c'' f''>2 | <g' c'' e''>1",
      mg='c,8 g, c e g e f, c | g,,8 g, c e g,, d, b, f | ' + tout(V9_G, G9_G, 'c,8 g, c e g e c g,')
         + " | f,,8 c, a, c f a c' a | <c, g, c>1"),
    10: dict(intro=16, pedale=True, tempo=104,
      md=INTRO_D + ' | ' + V10_D + ' | ' + G10_D + ' | ' + FIN_D,
      mg=INTRO_G + ' | ' + V10_G + ' | ' + G10_G + ' | ' + FIN_G),
  },
)
