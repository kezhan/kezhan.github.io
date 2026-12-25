# Il est né, le divin enfant
# Chaque strophe : le refrain puis un couplet. Le refrain revient une dernière fois, sans paroles, à la fin de chaque niveau.

# --- la mélodie
REFRAIN = """
    g4 c'4 | c'4 e'8 c'8 | g4 c'4 | c'2 |
    c'4 c'8 d'8 | e'4 f'8 e'8 | d'4 c'4 | d'8 b8 g4 |
    g4 c'4 | c'4 e'8 c'8 | g4 c'4 | c'2 |
    c'4 d'4 | e'4 f'8 e'8 | d'4 g4 | c'2"""
COUPLET = """
    e'4 f'4 | g'4 f'8 e'8 | f'4 a'4 | g'2 |
    e'4 f'4 | g'4 a'8 g'8 | f'4 e'4 | e'4 d'4 |
    e'4 f'4 | g'4 f'8 e'8 | f'4 a'4 | g'2 |
    e'4 f'4 | g'4 a'8 g'8 | f'4 e'4 | d'2"""
REFRAIN_5 = """
    g'4 c'4 | c'4 e'8 c'8 | g'4 c'4 | c'2 |
    c'4 c'8 d'8 | e'4 f'8 e'8 | d'4 c'4 | d'8 d'8 g'4 |
    g'4 c'4 | c'4 e'8 c'8 | g'4 c'4 | c'2 |
    c'4 d'4 | e'4 f'8 e'8 | d'4 g'4 | c'2"""
COUPLET_5 = """
    e'4 f'4 | g'4 f'8 e'8 | f'4 g'4 | g'2 |
    e'4 f'4 | g'4 g'8 g'8 | f'4 e'4 | e'4 d'4 |
    e'4 f'4 | g'4 f'8 e'8 | f'4 g'4 | g'2 |
    e'4 f'4 | g'4 g'8 g'8 | f'4 e'4 | d'2"""
ACC_R = """
    C*2 | C*2 | C*2 | C*2 | C*2 | C*2 | Dm7*2 | G*2 |
    C*2 | C*2 | C*2 | C*2 | C*2 | C*2 | G7*2 | C*2"""
ACC_C = """
    C*2 | C*2 | F*2 | C*2 | C*2 | C*2 | F*1 C/E*1 | C/G*1 G*1 |
    C*2 | C*2 | F*2 | C*2 | C*2 | C*2 | F*1 C/E*1 | G7*2"""
DOIGTS_R = "1 2 2 4 2 1 2 2  1 1 2 3 4 3 2 1 4 2 1  1 2 2 4 2 1 2 2  2 3 4 5 4 3 1 2"
DOIGTS_C = "2 3 4 3 2 3 5 4  2 3 4 5 4 3 2 2 1  2 3 4 3 2 3 5 4  2 3 4 5 4 3 2 1"

# --- les paroles : le refrain, puis les quatre couplets (un par strophe)
REFRAINS = dict(
  fr="""Il est né, le di- vin en- fant, | Jou- ez, haut- bois, ré- son- nez, mu- set- _ tes~!
        Il est né, le di- vin en- fant, | Chan- tons tous son a- vè- ne- ment~!""",
  en="""He is born, the di- vine Christ Child, | Play, o- boes, play, with the bag- pipes, mer- ri- ly!
        He is born, the di- vine Christ Child, | Come and sing of his ho- ly birth!""",
  it="""Og- gi~è na- to~il Bam- bin Ge- sù, | Suo- ni- no gli~o- boi e cor- na- mu- _ se~!
        Og- gi~è na- to~il Bam- bin Ge- sù, | Tut- ti~in co- ro can- tia- mo~a Lui~!""",
  lb="""D'Chrëscht- kand ass haut fir eis ge- buer, | Spillt op der Flütt, an d'Schal- mei- e klén- _ gen~!
        D'Chrëscht- kand ass haut fir eis ge- buer, | Sangt a freet iech, hie koum op d'Welt~!""",
  de="""Seht, ge- bo- ren ist Got- tes Kind, | Spielt, ihr Schal- mei'n, mit den Du- del- sä- _ cken~!
        Seht, ge- bo- ren ist Got- tes Kind, | Lasst uns sin- gen: Der Hei- land kam~!""",
  zh="""圣 婴 今 日 降 生 人 间， | 双 簧 管 响， 风 笛 一 起 歌 _ 唱！
        圣 婴 今 日 降 生 人 间， | 大 家 歌 唱 他 的 来 临！""",
)
# chaque couplet : (premier vers, chanté deux fois ; deuxième vers ; dernier vers)
COUPLETS = [
  dict(
    fr=("De- puis plus de qua- tre mille ans,", "Nous le pro- met- taient les pro- phè- tes~;", "Nous at- ten- dions cet heu- reux temps."),
    en=("More than four thou- sand years have passed", "Since the pro- phets fore- told his com- ing;", "As we longed for this hap- py time."),
    it=("Quat- tro- mi- la~e più an- ni~or- mai", "Lo pro- met- te- va- no~i pro- fe- ti~;", "S'at- ten- de- va quel lie- to dì."),
    lb=("Scho méi wéi véi- er- dau- send Joer", "Hunn d'Pro- phéi- te vun him ge- prie- degt~;", "Hu mir op dës schéin Zäit ge- waart."),
    de=("Mehr als vier- tau- send Jah- re lang", "Ha- ben Pro- phe- ten ihn ver- kün- det~;", "Hoff- ten wir auf die fro- he Zeit."),
    zh=("四 千 多 年 漫 长 岁 月，", "先 知 早 已 向 我 们 应 许；", "我 们 盼 望 幸 福 时 光。")),
  dict(
    fr=("Ah~! qu'il est beau, qu'il est char- mant~!", "Ah~! que ses grâ- ces sont par- fai- tes~!", "Qu'il est doux, ce di- vin en- fant~!"),
    en=("Oh, how love- ly, how sweet is he,", "Oh, how per- fect are all his gra- ces!", "Oh, how gen- tle, this ho- ly child!"),
    it=("Co- m'è bel- lo, co- m'è gen- til~!", "Son per- fet- te le su- e gra- zie~!", "Quan- to~è dol- ce~il Bam- bin Ge- sù~!"),
    lb=("O wéi schéin a wéi léif ass hien,", "O wéi wonn- er- bar ass säi Laa- chen~!", "O wéi mëll ass dat hel- legt Kand~!"),
    de=("Ach, wie lieb- lich und schön es ist,", "Ach, wie voll- kom- men sei- ne Gna- de~!", "O wie sanft ist das Got- tes- kind~!"),
    zh=("啊， 他 多 美， 多 么 可 爱，", "啊， 他 的 恩 典 多 么 完 美！", "多 么 温 柔， 神 圣 婴 孩！")),
  dict(
    fr=("U- ne~é- ta- ble~est son lo- ge- ment,", "Un peu de paille est sa cou- chet- te~;", "Pour un Dieu quel a- bais- se- ment~!"),
    en=("In a sta- ble he makes his home,", "And a lit- tle straw is his cra- dle;", "For a God, what a hum- ble place!"),
    it=("U- na stal- la~è la ca- sa sua,", "Po- ca pa- glia~è la sua cul- let- ta~;", "Per un Di- o, qua- le~u- mil- tà~!"),
    lb=("Nëm- men e Stall ass säin Do- heem,", "An e bës- se Stréi ass säi Bett- chen~;", "Fir e Gott, wéi kleng mécht hie sech~!"),
    de=("In dem Stall ist er nun zu Haus,", "Und ein we- nig Stroh ist sein Bett- chen~;", "Wie so klein macht sich un- ser Gott~!"),
    zh=("马 棚 就 是 他 的 住 处，", "一 点 稻 草 是 他 的 小 床；", "尊 贵 的 神 如 此 谦 卑！")),
  dict(
    fr=("Ô Jé- sus, ô roi tout- puis- sant,", "Tout pe- tit en- fant que vous ê- tes,", "Ré- gnez sur nous en- tiè- re- ment~!"),
    en=("Je- sus, Lord and al- migh- ty King,", "Though you are but a ti- ny ba- by,", "Come and reign o- ver all our hearts!"),
    it=("O Ge- sù, o po- ten- te Re,", "Pur se sei un pic- co- lo bim- bo,", "Re- gna tu so- pra tut- ti noi~!"),
    lb=("Je- sus, Kin- nek, staark a voll Muecht,", "Och wann~s de haut nach e klengt Kand bass,", "Re- géi- er ganz iw- wer eis Häerz~!"),
    de=("Je- sus, Kö- nig, du star- ker Herr,", "Bist du auch noch ein klei- nes Kind- lein,", "Herr- sche ganz ü- ber un- ser Herz~!"),
    zh=("耶 稣 啊， 全 能 的 君 王，", "虽 然 你 还 是 个 小 婴 孩，", "愿 你 完 全 掌 管 我 们！")),
]
STROPHES = [{l: ' | '.join([REFRAINS[l], a, b, a, c]) for l, (a, b, c) in x.items()} for x in COUPLETS]

# --- niveaux 2 à 7 : la strophe, puis le refrain une dernière fois (sans paroles), pour finir sur le do
DOIGTS_5 = ' '.join(str('cdefg'.index(h) + 1) for h in __import__('re').findall(r"([a-g])'", REFRAIN_5 + COUPLET_5 + REFRAIN_5))
MESURES_R = ['C'] * 6 + ['Dm7', 'G'] + ['C'] * 6 + ['G7', 'C']
MESURES_C = ['C', 'C', 'F', 'C', 'C', 'C', 'F+C/E', 'C/G+G', 'C', 'C', 'F', 'C', 'C', 'C', 'F+C/E', 'G7']
GAUCHES = {
  4: {'C': 'c2', 'F': 'f2', 'Dm7': 'd2', 'G': 'g,2', 'G7': 'g,2', 'F+C/E': 'f4 e4', 'C/G+G': 'g,2'},
  5: {'C': '<c, g,>2', 'F': '<f, c>2', 'Dm7': '<d, a,>2', 'G': '<g, d>2', 'G7': '<g, d>2', 'F+C/E': '<f, c>4 <e, c>4', 'C/G+G': '<g, e>4 <g, d>4'},
  6: {'C': '<g, c e>2', 'F': '<a, c f>2', 'Dm7': '<a, d f>2', 'G': '<g, b, d>2', 'G7': '<g, b, f>2', 'F+C/E': '<a, c f>4 <g, c e>4', 'C/G+G': '<g, c e>4 <g, b, d>4'},
  7: {'C': 'c,4 <g, c e>4', 'F': 'f,4 <a, c f>4', 'Dm7': 'd,4 <a, d f>4', 'G': 'g,,4 <g, b, d>4', 'G7': 'g,,4 <g, b, f>4', 'F+C/E': 'f,4 e,4', 'C/G+G': 'g,4 g,,4'},
}
TOUT = REFRAIN + ' | ' + COUPLET + ' | ' + REFRAIN
DOIGTS_TOUT = ' '.join([DOIGTS_R, DOIGTS_C, DOIGTS_R])
def gauche(k):
    return ' | '.join(GAUCHES[k][x] for x in MESURES_R + MESURES_C + MESURES_R)

# --- niveau 8 : la mélodie une octave plus haut, basse d'Alberti
R8_D = """
    g'4 c''4 | c''4 e''8 c''8 | g'4 c''4 | c''2 |
    c''4 c''8 d''8 | e''4 f''8 e''8 | d''4 c''4 | d''8 b'8 g'4 |
    g'4 c''4 | c''4 e''8 c''8 | g'4 c''4 | c''2 |
    c''4 d''4 | e''4 f''8 e''8 | d''4 g'4 | c''2"""
C8_D = """
    e''4\\p f''4 | g''4 f''8 e''8 | f''4 a''4 | g''2 |
    e''4 f''4 | g''4 a''8 g''8 | f''4 e''4 | e''4 d''4 |
    e''4\\mf f''4 | g''4 f''8 e''8 | f''4 a''4 | g''2 |
    e''4 f''4 | g''4 a''8 g''8 | f''4 e''4 | d''2"""
R8_G = """
    c8 g e g | c8 g e g | c8 g e g | c8 g e g |
    c8 g e g | c8 g e g | d8 a f a | b,8 g d g |
    c8 g e g | c8 g e g | c8 g e g | c8 g e g |
    c8 g e g | c8 g e g | b,8 g f g | """
C8_G = """
    c8 g e g | c8 g e g | c8 a f a | c8 g e g |
    c8 g e g | c8 g e g | f8 a e g | g,8 e g, d |
    c8 g e g | c8 g e g | c8 a f a | c8 g e g |
    c8 g e g | c8 g e g | f8 a e g | g,8 b, d f"""

# --- niveau 9 : tierces et sixtes à droite, grands arpèges à gauche
R9_D = """
    g'4 <e' c''>4 | <e' c''>4 <g' e''>8 <e' c''>8 | g'4 <e' c''>4 | <e' g' c''>2 |
    <e' c''>4 c''8 d''8 | <g' e''>4 f''8 e''8 | <f' d''>4 <a' c''>4 | <g' d''>8 b'8 <d' g'>4 |
    g'4 <e' c''>4 | <e' c''>4 <g' e''>8 <e' c''>8 | g'4 <e' c''>4 | <e' g' c''>2 |
    <e' c''>4 <f' d''>4 | <g' e''>4 f''8 e''8 | <f' d''>4 <d' g'>4 | <e' g' c''>2"""
C9_D = """
    <c'' e''>4\\p <d'' f''>4 | <e'' g''>4 <d'' f''>8 <c'' e''>8 | <c'' f''>4 <f'' a''>4 | <e'' g''>2 |
    <c'' e''>4 <d'' f''>4 | <e'' g''>4 <f'' a''>8 <e'' g''>8 | <c'' f''>4 <c'' e''>4 | <c'' e''>4 <b' d''>4 |
    <c'' e''>4\\mf <d'' f''>4 | <e'' g''>4 <d'' f''>8 <c'' e''>8 | <c'' f''>4 <f'' a''>4 | <e'' g''>2 |
    <c'' e''>4 <d'' f''>4 | <e'' g''>4 <f'' a''>8 <e'' g''>8 | <c'' f''>4 <c'' e''>4 | <f' b' d''>2"""
R9_G = """
    c,8 g, e g, | c,8 g, e c' | c,8 g, e g, | c,8 g, e g |
    c,8 g, e g, | c,8 g, e c' | d,8 a, f a, | g,8 d b d |
    c,8 g, e g, | c,8 g, e c' | c,8 g, e g, | c,8 g, e g |
    c,8 g, e g, | c,8 g, e c' | g,8 d f d | """
C9_G = """
    c8 g e' g | c8 g e' g | f,8 c a c | c8 g e' g |
    c8 g e' g | c8 g e' g | f,8 c e, c | g,8 e g, d |
    c8 g e' g | c8 g e' g | f,8 c a c | c8 g e' g |
    c8 g e' g | c8 g e' g | f,8 c e, c | g,8 d f b"""

# --- niveau 10, « Concert » : une musette en introduction (bourdon et chalumeau), le refrain en grands accords
#     sur une basse de marche, le couplet chanté dans l'aigu puis en tierces à la main gauche sous une dentelle
#     de doubles croches, le refrain une octave plus haut, et la musette qui s'éloigne avant l'accord final
D10 = """
    r8 g''16\\p a'' g''8 e'' | c''8 e''16 f'' g''4 | r8 g''16 a'' g''8 e'' | f''8 e''16 d'' c''4 |
    e''16 f'' g'' a'' g''8 c''' | b''16 a'' g'' f'' e''8 d'' | c''16\\< d'' e'' f'' g'' a'' b'' c''' | d'''16 b'' g'' f'' d'' b' g' f'\\! |

    <g c' e' g'>4\\f <c' e' g' c''>4 | <c' e' g' c''>4 <e' g' e''>8 <c' e' c''>8 | <g c' e' g'>4 <c' e' g' c''>4 | <c' e' g' c''>4 r16 g' a' b' |
    <c' e' c''>4 <c' e' c''>8 <d' f' d''>8 | <e' g' e''>4 <f' a' f''>8 <e' g' e''>8 | <d' f' a' d''>4 <c' f' a' c''>4 | <d' g' b' d''>8 <b d' g' b'>8 <g b d' g'>4 |
    <g c' e' g'>4 <c' e' g' c''>4 | <c' e' g' c''>4 <e' g' e''>8 <c' e' c''>8 | <g c' e' g'>4 <c' e' g' c''>4 | <c' e' g' c''>4 r16 g' f' d' |
    <c' e' c''>4 <d' f' d''>4 | <e' g' e''>4 <f' a' f''>8 <e' g' e''>8 | <d' f' b' d''>4 <g b f' g'>4 | <c' e' g' c''>2 |

    e''4\\p( f''4 | g''4 f''8 e''8 | f''4 a''4 | g''2) |
    e''4( f''4 | g''4 a''8 g''8 | f''4 e''4 | e''4 d''4) |
    e''16\\mf g'' c''' g'' e'' g'' c''' g'' | e''16 g'' c''' g'' e'' g'' c''' g'' | f''16 a'' c''' a'' f'' a'' c''' a'' | e''16 g'' c''' g'' e'' g'' c''' g'' |
    e''16 g'' c''' g'' e'' g'' c''' g'' | e''16 g'' c''' g'' e'' g'' c''' g'' | f''16 a'' c''' a'' e'' g'' c''' g'' | d''16\\< g'' b'' g'' d'' f'' b'' d'''\\! |

    \\ottava #1 <g' c'' e'' g''>4\\ff <c'' e'' g'' c'''>4 | <c'' e'' g'' c'''>4 <e'' g'' e'''>8 <c'' e'' c'''>8 | <g' c'' e'' g''>4 <c'' e'' g'' c'''>4 | <c'' e'' g'' c'''>4 r16 g'' a'' b'' |
    <c'' e'' c'''>4 <c'' e'' c'''>8 <d'' f'' d'''>8 | <e'' g'' e'''>4 <f'' a'' f'''>8 <e'' g'' e'''>8 | <d'' f'' a'' d'''>4 <c'' f'' a'' c'''>4 | <d'' g'' b'' d'''>8 <b' d'' g'' b''>8 <g' b' d'' g''>4 |
    <g' c'' e'' g''>4 <c'' e'' g'' c'''>4 | <c'' e'' g'' c'''>4 <e'' g'' e'''>8 <c'' e'' c'''>8 | <g' c'' e'' g''>4 <c'' e'' g'' c'''>4 | <c'' e'' g'' c'''>4 r16 g'' f'' d'' |
    <c'' e'' c'''>4 <d'' f'' d'''>4 | <e'' g'' e'''>4 <f'' a'' f'''>8 <e'' g'' e'''>8 | <d'' f'' b'' d'''>4 <g' b' f'' g''>4 | <c'' e'' g'' c'''>2 |

    \\ottava #0 r8 g''16\\p a'' g''8 e'' | c''8 e''16 f'' g''4 | r8 g'16\\pp a' g'8 e' | c'8 e'16 f' g'4 |
    c'16\\< e' g' c'' e'' g'' c''' e'''\\! | <e'' g'' c''' e'''>4\\ff <g' b' f'' g''>4 | <c'' e'' g'' c'''>2\\fermata"""
G10 = """
    <c g>2~ | <c g>2 | <c g>2~ | <c g>2 | <c g>2~ | <c g>2 | <g, d g>2 | <g, d f>2 |

    c,8 <g, c e> g,, <g, c e> | c,8 <g, c e> g,, <g, c e> | c,8 <g, c e> g,, <g, c e> | c,8 <g, c e> g,, <g, c e> |
    c,8 <g, c e> g,, <g, c e> | c,8 <g, c e> g,, <g, c e> | d,8 <a, c f> a,, <a, c f> | g,,8 <g, b, d> d, <g, b, d> |
    c,8 <g, c e> g,, <g, c e> | c,8 <g, c e> g,, <g, c e> | c,8 <g, c e> g,, <g, c e> | c,8 <g, c e> g,, <g, c e> |
    c,8 <g, c e> g,, <g, c e> | c,8 <g, c e> g,, <g, c e> | g,,8 <g, b, f> d, <g, b, f> | c,8 g, c e |

    c16 g e' g c' g e' g | c16 g e' g c' g e' g | f,16 c a c f c a c | c16 g e' g c' g e' g |
    c16 g e' g c' g e' g | c16 g e' g c' g e' g | f,16 c a c e, c g c | g,16 e c' e g, d b d |
    \\clef treble <c' e'>4 <d' f'>4 | <e' g'>4 <d' f'>8 <c' e'>8 | <c' f'>4 <f' a'>4 | <e' g'>2 |
    <c' e'>4 <d' f'>4 | <e' g'>4 <f' a'>8 <e' g'>8 | <c' f'>4 <c' e'>4 | \\clef bass <g b d'>2 |

    <c, c>8 <g c' e'> g, <g c' e'> | <c, c>8 <g c' e'> g, <g c' e'> | <c, c>8 <g c' e'> g, <g c' e'> | <c, c>8 <g c' e'> g, <g c' e'> |
    <c, c>8 <g c' e'> g, <g c' e'> | <c, c>8 <g c' e'> g, <g c' e'> | <d, d>8 <a c' f'> a, <a c' f'> | <g,, g,>8 <g b d'> d <g b d'> |
    <c, c>8 <g c' e'> g, <g c' e'> | <c, c>8 <g c' e'> g, <g c' e'> | <c, c>8 <g c' e'> g, <g c' e'> | <c, c>8 <g c' e'> g, <g c' e'> |
    <c, c>8 <g c' e'> g, <g c' e'> | <c, c>8 <g c' e'> g, <g c' e'> | <g,, g,>8 <g b f'> d <g b f'> | <c, c>2 |

    <c g>2~ | <c g>2 | <c, g,>2~ | <c, g,>2 |
    <c, g, c>2 | <c, c>4 <g,, g,>4 | <c,, c,>2\\fermata"""

CHANSON = dict(
  titre='Il est né, le divin enfant',
  dessin='👶',
  origine='fr',
  mesure='2/4',
  tempo=112,  # noires par minute
  debut=8,  # niveau 1 : « Il est né, le divin enfant »
  # une strophe = le refrain puis un couplet ; le refrain revient une dernière fois dans la fin de chaque niveau
  melodie=REFRAIN + ' | ' + COUPLET,
  doigts=DOIGTS_R + ' ' + DOIGTS_C,
  cinq_doigts=REFRAIN_5 + ' | ' + COUPLET_5,
  accords=ACC_R + ' | ' + ACC_C,
  paroles=STROPHES[0],
  couplets=STROPHES[1:],
  niveaux={
    2: dict(md=REFRAIN_5 + ' | ' + COUPLET_5 + ' | ' + REFRAIN_5, doigts=DOIGTS_5),
    3: dict(md=TOUT, doigts=DOIGTS_TOUT),
    4: dict(md=TOUT, doigts=DOIGTS_TOUT, mg=gauche(4)),
    5: dict(md=TOUT, doigts=DOIGTS_TOUT, mg=gauche(5)),
    6: dict(md=TOUT, doigts=DOIGTS_TOUT, mg=gauche(6)),
    7: dict(md=TOUT, mg=gauche(7)),
    8: dict(pedale=True,
      md=R8_D.replace("g'4 c''4", "g'4\\mf c''4", 1) + ' | ' + C8_D + ' | ' + R8_D.replace("g'4 c''4", "g'4\\f c''4", 1),
      mg=R8_G + 'c8 g e g | ' + C8_G + ' | ' + R8_G + 'c8 g <c e g>4'),
    9: dict(pedale=True,
      md=R9_D.replace("g'4", "g'4\\f", 1) + ' | ' + C9_D + ' | ' + R9_D.replace("g'4", "g'4\\f", 1),
      mg=R9_G + 'c,8 g, e g | ' + C9_G + ' | ' + R9_G + 'c,8 g, <c e g>4'),
    10: dict(intro=16, pedale=True, md=D10, mg=G10),
  },
)
