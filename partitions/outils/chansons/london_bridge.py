# London Bridge
# L'air ne dure que huit mesures : une strophe de la page = deux couplets à la suite (l'air joué deux fois).
# Six couplets en tout, donc trois strophes aux niveaux 8, 9 et 10.

# --- la mélodie (un couplet)
AIR = """
    g'8. a'16 g'8 f'8 | e'8 f'8 g'4 | d'8 e'8 f'4 | e'8 f'8 g'4 |
    g'8. a'16 g'8 f'8 | e'8 f'8 g'4 | d'4 g'4 | e'4 c'4"""
AIR_5 = AIR.replace("a'16", "g'16")   # le la replié sur le sol : la main reste posée de do à sol
ACC = "C*2 | C*2 | G7*2 | C*2 | C*2 | C*2 | G7*2 | C*2"
DOIGTS = "4 5 4 3 2 3 4 1 2 3 2 3 4 4 5 4 3 2 3 4 1 4 2 1"
DOIGTS_5 = "5 5 5 4 3 4 5 2 3 4 3 4 5 5 5 5 4 3 4 5 2 5 3 1"


# --- les paroles : chaque couplet = (vers, sa fin répétée deux fois, dernier vers)
def couplet(vers, echo, dame, v=',', p='.'):
    return ' | '.join([vers + v, echo + v, echo + v, vers + v, dame + p])


def six(dame, *vers, v=',', p='.'):
    return [couplet(a, b, dame, v, p) for a, b in vers]


COUPLETS = dict(
  fr=six("bel- le da- me",
    ("Pont de Lon- dres va tom- ber", "va tom- ber"),
    ("Re- fai- sons- le tout en bois", "tout en bois"),
    ("L'eau em- por- te- ra le bois", "tout le bois"),
    ("Re- fai- sons- le tout en fer", "tout en fer"),
    ("Mais le fer va se pli- er", "se pli- er"),
    ("Re- fai- sons- le tout en pierre", "tout en pierre")),
  en=six("my fair la- dy",
    ("Lon- don Bridge is fall- ing down", "fall- ing down"),
    ("Build it up with wood and clay", "wood and clay"),
    ("Wood and clay will wash a- way", "wash a- way"),
    ("Build it up with iron and steel", "iron and steel"),
    ("Iron and steel will bend and bow", "bend and bow"),
    ("Build it up with stone so strong", "stone so strong")),
  it=six("bel- la da- ma",
    ("Lon- dra,~il pon- te ca- de giù", "ca- de giù"),
    ("Con il le- gno si fa- rà", "si fa- rà"),
    ("Ma con l'ac- qua se ne va", "se ne va"),
    ("Con il fer- ro si fa- rà", "si fa- rà"),
    ("Ma~il fer- ro si pie- ghe- rà", "pie- ghe- rà"),
    ("Con la pie- tra si fa- rà", "si fa- rà")),
  lb=six("meng schéi Joff- er",
    ("D'Bréck vu Lon- don fält e- lo", "fält e- lo"),
    ("Baut se op aus Holz a Leem", "Holz a Leem"),
    ("Holz a Leem gi fort- ge- spullt", "fort- ge- spullt"),
    ("Baut se op aus haar- dem Stol", "haar- dem Stol"),
    ("Och de Stol, dee béit sech kromm", "béit sech kromm"),
    ("Baut se op aus fes- tem Steen", "fes- tem Steen")),
  de=six("schö- ne Da- me",
    ("Lon- dons Brü- cke bricht ent- zwei", "bricht ent- zwei"),
    ("Baut sie auf aus Holz und Lehm", "Holz und Lehm"),
    ("Holz und Lehm, die schwim- men fort", "schwim- men fort"),
    ("Baut sie auf aus har- tem Stahl", "har- tem Stahl"),
    ("Auch der Stahl, der biegt sich krumm", "biegt sich krumm"),
    ("Baut sie auf aus fes- tem Stein", "fes- tem Stein")),
  zh=six("美 丽 淑 女",
    ("伦 敦 桥 要 倒 下 来", "倒 下 来"),
    ("木 头 泥 土 建 起 来", "建 起 来"),
    ("木 头 泥 土 会 冲 走", "会 冲 走"),
    ("再 用 钢 铁 建 起 来", "建 起 来"),
    ("钢 铁 也 会 弯 下 来", "弯 下 来"),
    ("坚 固 石 头 建 起 来", "建 起 来"), v='，', p='。'),
)
STROPHES = [{l: c[2 * i] + ' | ' + c[2 * i + 1] for l, c in COUPLETS.items()} for i in range(3)]

# --- niveau 8 : basse d'Alberti ; le deuxième couplet monte d'une octave
A8_D = AIR.replace("g'8.", "g'8.\\mf", 1)
B8_D = AIR.replace("'", "''").replace("g''8.", "g''8.\\p", 1)
A8_G = """
    c8 g e g | c8 g e g | b,8 g f g | c8 g e g |
    c8 g e g | c8 g e g | b,8 g f g | c8 g e g"""
B8_G = """
    c8 g e g | c8 g e g | b,8 g f g | c8 g e g |
    c8 g e g | a,8 e c e | d8 a g, f | c8 g e g"""

# --- niveau 9 : la mélodie en tierces, au milieu du clavier puis une octave plus haut ; grands arpèges à gauche
A9_D = """
    <e' g'>8.\\mf <f' a'>16 <e' g'>8 <d' f'>8 | <c' e'>8 <d' f'>8 <e' g'>4 | <b d'>8 <c' e'>8 <d' f'>4 | <c' e'>8 <d' f'>8 <e' g'>4 |
    <e' g'>8. <f' a'>16 <e' g'>8 <d' f'>8 | <c' e'>8 <d' f'>8 <e' g'>4 | <b d'>4 <b f' g'>4 | <g c' e'>4 <e c'>4"""
B9_D = """
    <e'' g''>8.\\f <f'' a''>16 <e'' g''>8 <d'' f''>8 | <c'' e''>8 <d'' f''>8 <e'' g''>4 | <b' d''>8 <c'' e''>8 <d'' f''>4 | <c'' e''>8 <d'' f''>8 <e'' g''>4 |
    <e'' g''>8. <f'' a''>16 <e'' g''>8 <d'' f''>8 | <c'' e''>8 <d'' f''>8 <e'' g''>4 | <f' a' d''>4 <b' f'' g''>4 | <g' c'' e''>4 <e' g' c''>4"""
A9_G = """
    c,8 g, e g | c,8 g, e g | g,,8 g, d f | c,8 g, e g |
    c,8 g, e g | a,,8 e, c e | g,,8 d, g, f | c,8 g, c g,"""
B9_G = """
    c,8 g, e g | c,8 g, e g | g,,8 g, d f | c,8 g, e g |
    c,8 g, e g | a,,8 e, c e | d,8 a, g,, f, | c,8 g, e g"""

# --- niveau 10, « Concert » : les cloches de Westminster sonnent sur Londres, puis le premier couplet en dentelle
#     de doubles croches dans l'aigu, le deuxième en grands accords sur une basse qui saute ; à la fin, « my fair lady »
#     élargi, un dernier écho des cloches et l'accord final
CLOCHES_D = """
    <e' e''>4\\p <c' c''>4 | <d' d''>4 <g g'>4~ | <g g'>2 | <g g'>4 <d' d''>4 | <e' e''>4 <c' c''>4~ | <c' c''>2 |
    r8 g'16\\< b' d'' f'' g'' b'' | d'''8\\! b''16\\> g'' f''8 d''8\\!\\break"""
CLOCHES_G = """
    <c, g, c>2~ | <c, g, c>2~ | <c, g, c>2 | <c, g, c>2~ | <c, g, c>2~ | <c, g, c>2 |
    <g,, g,>2~ | <g,, g,>4 <g, d f>4"""
DENTELLE_D = """
    g''16\\p e'' c'' a'' g'' e'' f'' d'' | e''16 c'' f'' d'' g'' e'' c''' g'' | d''16 b' e'' b' f'' d'' g'' f'' | e''16 c'' f'' d'' g'' c''' e''' c''' |
    g''16 e'' c'' a'' g'' e'' f'' d'' | e''16 c'' f'' c'' g'' e'' a'' e'' | d''16\\< f'' a'' d''' g'' b'' d''' f'''\\! | <e'' g'' c''' e'''>4 <c'' e'' g'' c'''>4"""
DENTELLE_G = """
    c8 <g c' e'> g, <g c' e'> | c8 <g c' e'> g, <g c' e'> | g,8 <g b f'> d <g b f'> | c8 <g c' e'> g, <g c' e'> |
    c8 <g c' e'> g, <g c' e'> | a,8 <e a c'> e, <e a c'> | d8 <f a d'> g, <f g b> | c8 <g c' e'> <c, c>4"""
ACCORDS_D = """
    <g' c'' e'' g''>8.\\f <a' a''>16 <g' g''>8 <f' f''>8 | <e' e''>8 <f' f''>8 <g' c'' e'' g''>4 | <d' d''>8 <e' e''>8 <f' b' d'' f''>4 | <e' e''>8 <f' f''>8 <g' c'' e'' g''>4 |
    <g' c'' e'' g''>8. <a' a''>16 <g' g''>8 <f' f''>8 | <e' a' c'' e''>8 <f' f''>8 <g' c'' e'' g''>4 | <d' f' a' d''>4 <g' b' f'' g''>4 | <e' g' c'' e''>4 <e' g' c''>4\\break"""
ACCORDS_G = """
    <c, c>8 <e g c'> <g,, g,> <e g c'> | <c, c>8 <e g c'> <g,, g,> <e g c'> | <g,, g,>8 <f g b> <d, d> <f g b> | <c, c>8 <e g c'> <g,, g,> <e g c'> |
    <c, c>8 <e g c'> <g,, g,> <e g c'> | <a,, a,>8 <e a c'> <g,, g,> <e g c'> | <d, d>8 <f a> <g,, g,> <f g b> | <c, c>8 <e g c'> <c,, c,>4"""
FIN_D = """
    <d' f' a' d''>4\\ff <g' b' f'' g''>4 | <e' g' c'' e''>4 <c' e' g' c''>4 |
    \\ottava #1 e'''4\\p c'''4 | d'''4 g''4~ | g''2 | \\ottava #0 c'16\\< e' g' c'' e'' g'' c''' e'''\\! | <e'' g'' c''' e'''>2\\ff\\fermata"""
FIN_G = """
    <d, d>4 <g,, g,>4 | <c, c>4 <c,, c,>4 |
    <c g>2~ | <c g>2~ | <c g>2 | <c, g, c>2 | <c,, c,>2\\fermata"""

CHANSON = dict(
  titre='London Bridge',
  dessin='🏰',
  origine='en',
  mesure='2/4',
  tempo=92,  # noires par minute
  debut=13,  # niveau 1 : « London Bridge is falling down, falling down, falling down »
  melodie=AIR + ' | ' + AIR,
  doigts=DOIGTS + ' ' + DOIGTS,
  cinq_doigts=AIR_5 + ' | ' + AIR_5,
  doigts_cinq=DOIGTS_5 + ' ' + DOIGTS_5,
  accords=ACC + ' | ' + ACC,
  paroles=STROPHES[0],
  couplets=STROPHES[1:],
  niveaux={
    # l'introduction annonce « my fair lady »
    8: dict(intro=4, pedale=True,
      md="d''4\\mf g''4 | e''4 c''4 | " + A8_D + ' | ' + B8_D + " | r8 g'8\\mf c'' e'' | <e'' g'' c'''>2",
      mg='b,8 g f g | c8 g e g | ' + A8_G + ' | ' + B8_G + ' | c8 g e g | <c, c>2'),
    9: dict(intro=4, pedale=True,
      md="<f a d'>4\\mf <b f' g'>4 | <g c' e'>4 <e c'>4 | " + A9_D + ' | ' + B9_D + " | r8 <e' g'>8 <g' c''> <c'' e''> | <e'' g'' c'''>2",
      mg='d,8 a, g,, f, | c,8 g, c g, | ' + A9_G + ' | ' + B9_G + ' | c,8 g, e g | <c, g, c>2'),
    10: dict(intro=16, pedale=True, tempo=88,
      md=CLOCHES_D + ' | ' + DENTELLE_D + ' | ' + ACCORDS_D + ' | ' + FIN_D,
      mg=CLOCHES_G + ' | ' + DENTELLE_G + ' | ' + ACCORDS_G + ' | ' + FIN_G),
  },
)
