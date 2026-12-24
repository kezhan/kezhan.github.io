# Sur le pont d'Avignon
# Chaque strophe : le refrain (8 mesures) puis un couplet (4 mesures, où l'on mime). Le refrain revient une dernière fois,
# sans paroles, à la fin de chaque niveau, pour finir comme la chanson. La chanson commence sur le temps (pas de levée).

# --- la mélodie
REFRAIN = """
    c'8 c'8 c'4 | d'8 d'8 d'4 | e'8 f'8 g'8 c'8 | b8 c'8 d'8 g8 |
    c'8 c'8 c'4 | d'8 d'8 d'4 | e'8 f'8 g'8 c'8 | d'8 b8 c'4"""
COUPLET = """
    c'8 c'8 c'8 c'8 | d'8 d'8 d'4 | c'8 c'8 c'8 c'8 | d'8 b8 c'4"""
REFRAIN_5 = """
    c'8 c'8 c'4 | d'8 d'8 d'4 | e'8 f'8 g'8 c'8 | d'8 c'8 d'8 g'8 |
    c'8 c'8 c'4 | d'8 d'8 d'4 | e'8 f'8 g'8 c'8 | d'8 d'8 c'4"""
COUPLET_5 = """
    c'8 c'8 c'8 c'8 | d'8 d'8 d'4 | c'8 c'8 c'8 c'8 | d'8 d'8 c'4"""
ACC_R = "C*2 | G7*2 | C*2 | G*2 | C*2 | G7*2 | C*2 | G7*1 C*1"
ACC_C = "C*2 | G7*2 | C*2 | G7*1 C*1"
DOIGTS_R = "1 1 1  2 2 2  3 4 5 2  1 2 3 1  1 1 1  2 2 2  3 4 5 1  2 1 2"
DOIGTS_C = "1 1 1 1  2 2 2  1 1 1 1  2 1 2"

# --- les paroles : le refrain, puis les six couplets (un par strophe)
REFRAINS = dict(
  fr="Sur le pont d'A- vi- gnon, | on y dan- se, on y dan- se, | sur le pont d'A- vi- gnon, | on y dan- se tous en rond.",
  en="On the bridge, A- vi- gnon, | they are danc- ing, they are danc- ing, | on the bridge, A- vi- gnon, | they are danc- ing round and round.",
  it="Sul pon- te d'A- vi- gnon, | là si bal- la, là si bal- la, | sul pon- te d'A- vi- gnon, | là si bal- la tut- ti~in- siem.",
  lb="Op der Bréck, A- vi- gnon, | gëtt ge- danzt do, gëtt ge- danzt do, | op der Bréck, A- vi- gnon, | dan- zen al- le- guer am Krees.",
  de="Auf der Brück', A- vi- gnon, | tan- zen al- le, tan- zen al- le, | auf der Brück', A- vi- gnon, | tan- zen al- le rings- he- rum.",
  zh="阿 维 尼 翁 桥 上， | 大 家 跳 舞， 大 家 跳 舞， | 阿 维 尼 翁 桥 上， | 围 成 圆 圈 来 跳 舞。",
)
# les beaux messieurs, les belles dames, les jardiniers, les couturiers, les officiers, les musiciens
QUI = dict(
  fr=["Les beaux mes- sieurs", "Les bel- les dam's", "Les jar- di- niers", "Les cou- tu- riers", "Les of- fi- ciers", "Les mu- si- ciens"],
  en=["The gen- tle- men", "The la- dies all", "The gar- den- ers", "The tai- lors all", "The of- fi- cers", "Mu- si- cians all"],
  it=["I si- gno- ri", "Le si- gno- re", "Giar- di- nie- ri", "Tut- ti~i sar- ti", "Gli~uf- fi- cia- li", "Suo- na- to- ri"],
  lb=["Déi schéin Hä- re", "Déi schéin Dam- me", "D'Gäert- ner all, déi", "D'Schnei- der all, déi", "D'Of- fi- zéi- er", "D'Mu- se- kan- te"],
  de=["Die Her- ren, die", "Die Da- men, die", "Die Gärt- ner, die", "Die Schnei- der, die", "Of- fi- zie- re", "Mu- si- ker, die"],
  zh=["先 生 们 都", "女 士 们 都", "园 丁 们 都", "裁 缝 们 都", "军 官 们 都", "乐 师 们 都"],
)
GESTE = dict(
  fr="font comm' ça, | et puis en- co- re comm' ça.",
  en="go like this, | and then a- gain go like this.",
  it="fan co- sì, | e poi an- cor fan co- sì.",
  lb="maa- che sou, | an dann nach eng Kéi- er sou.",
  de="ma- chen's so, | und dann noch mal e- ben- so.",
  zh="这 样 做， | 然 后 再 来 这 样 做。",
)
STROPHES = [{l: ' | '.join([REFRAINS[l], QUI[l][k] + ' ' + GESTE[l]]) for l in REFRAINS} for k in range(6)]

# --- niveaux 2 à 7 : la strophe, puis le refrain une dernière fois (sans paroles)
DOIGTS_5 = ' '.join(str('cdefg'.index(h) + 1) for h in __import__('re').findall(r"([a-g])'", REFRAIN_5 + COUPLET_5 + REFRAIN_5))
MESURES_R = ['C', 'G7', 'C', 'G', 'C', 'G7', 'C', 'G7+C']
MESURES_C = ['C', 'G7', 'C', 'G7+C']
GAUCHES = {
  4: {'C': 'c2', 'G7': 'g,2', 'G': 'g,2', 'G7+C': 'g,4 c4'},
  5: {'C': '<c g>2', 'G7': '<g, d>2', 'G': '<g, d>2', 'G7+C': '<g, d>4 <c g>4'},
  6: {'C': '<c e g>2', 'G7': '<b, f g>2', 'G': '<g, b, d>2', 'G7+C': '<b, f g>4 <c e g>4'},
  7: {'C': 'c4 <e g>4', 'G7': 'g,4 <d f>4', 'G': 'g,4 <b, d>4', 'G7+C': 'g,4 <c e>4'},
}
TOUT = REFRAIN + ' | ' + COUPLET + ' | ' + REFRAIN
DOIGTS_TOUT = ' '.join([DOIGTS_R, DOIGTS_C, DOIGTS_R])
def gauche(k):
    return ' | '.join(GAUCHES[k][x] for x in MESURES_R + MESURES_C + MESURES_R)

# --- niveau 8 : la mélodie une octave plus haut, basse d'Alberti ; le couplet tout doux, puis plus fort
R8_D = """
    c''8 c'' c''4 | d''8 d'' d''4 | e''8 f'' g'' c'' | b'8 c'' d'' g' |
    c''8 c'' c''4 | d''8 d'' d''4 | e''8 f'' g'' c'' | d''8 b' c''4"""
C8_D = """
    c''8-.\\p c''-. c''-. c''-. | d''8-. d''-. d''4 | c''8-.\\mf c''-. c''-. c''-. | d''8 b' c''4"""
R8_G = """
    c8 g e g | b,8 g f g | c8 g e g | b,8 g d g |
    c8 g e g | b,8 g f g | c8 g e g | """
C8_G = """
    c8 g e g | b,8 g f g | c8 g e g | b,8 g c g"""

# --- niveau 9 : tierces et sixtes à droite, grands arpèges à gauche
R9_D = """
    <e' c''>8 <e' c''> <e' c''>4 | <f' d''>8 <f' d''> <f' d''>4 | <c'' e''>8 <d'' f''> <e'' g''> <e' c''> | <g' b'>8 c'' <b' d''> g' |
    <e' c''>8 <e' c''> <e' c''>4 | <f' d''>8 <f' d''> <f' d''>4 | <c'' e''>8 <d'' f''> <e'' g''> <e' c''> | <f' d''>8 <d' b'> <e' c''>4"""
C9_D = """
    <e' c''>8-.\\p <e' c''>-. <e' c''>-. <e' c''>-. | <f' d''>8-. <f' d''>-. <f' d''>4 | <e' c''>8-.\\mf <e' c''>-. <e' c''>-. <e' c''>-. | <f' d''>8 <d' b'> <e' c''>4"""
R9_G = """
    c,8 g, e g, | g,,8 d, b, f | c,8 g, e g, | g,,8 d, b, d |
    c,8 g, e g, | g,,8 d, b, f | c,8 g, e g, | """
C9_G = """
    c,8 g, e g, | g,,8 d, b, f | c,8 g, e g, | g,,8 f, c, g,"""

# --- niveau 10, Concert : un appel de danse ; le refrain en accords et en octaves sur une basse qui saute ;
# le couplet tout en haut, léger comme une révérence, puis sa réponse au milieu du clavier ;
# pour finir, le refrain une octave plus haut, fortissimo, un arpège qui dégringole et un autre qui remonte
D10 = r"""
    g''16\mf f'' e'' d'' c''8-. g'-. | g''16 f'' e'' d'' c''8-. g'-. | <f' b' d''>8-.\< <f' b' d''>-. <g' b' f''>-. <g' b' f''>-. | <g' b' d'' g''>4->\f\! r4 |
    <c' e' c''>8\f <c' e' c''> <c' e' c''>4 | <d' f' d''>8 <d' f' d''> <d' f' d''>4 | <e' e''>8 <f' f''> <g' g''> <c' c''> | <b b'>8 <c' c''> <d' d''> <g g'> |
    <c' e' c''>8 <c' e' c''> <c' e' c''>4 | <d' f' d''>8 <d' f' d''> <d' f' d''>4 | <e' e''>8 <f' f''> <g' g''> <c' c''> | <d' f' d''>8 <b d' b'> <c' e' c''>4 |
    c'''8-.\p c'''-. c'''-. c'''-. | d'''8-. d'''-. d'''4 | c''8-.\mf c''-. c''-. c''-. | <f' d''>8 <d' b'> <e' c''>4 |
    <c'' e'' c'''>8\ff <c'' e'' c'''> <c'' e'' c'''>4 | <d'' f'' d'''>8 <d'' f'' d'''> <d'' f'' d'''>4 | <e'' e'''>8 <f'' f'''> <g'' g'''> <c'' c'''> | <b' b''>8 <c'' c'''> <d'' d'''> <g' g''> |
    <c'' e'' c'''>8 <c'' e'' c'''> <c'' e'' c'''>4 | <d'' f'' d'''>8 <d'' f'' d'''> <d'' f'' d'''>4 | <e'' e'''>8 <f'' f'''> <g'' g'''> <c'' c'''> | <d'' f'' d'''>8 <b' d'' b''> <c'' e'' c'''>4 |
    c'''16\f g'' e'' c'' g' e' c' g | r8 <f' b' d''>-.\p r8 <f' b' d''>-. | c'16\< e' g' c'' e'' g'' c''' e'''\! | <c''' e''' g''' c''''>4->\ff <c' e' g' c''>4->"""
G10_R = """
    c,8 <g, c e> g,,8 <g, c e> | g,,8 <g, b, f> d,8 <g, b, f> | c,8 <g, c e> g,,8 <g, c e> | g,,8 <g, b, d> d,8 <g, b, d> |
    c,8 <g, c e> g,,8 <g, c e> | g,,8 <g, b, f> d,8 <g, b, f> | c,8 <g, c e> g,,8 <g, c e> | g,,8 <g, b, f> <c, c>4"""
G10 = r"""
    <c g>4 <e g>4 | <c g>4 <e g>4 | <g, d>8-. <g, d>-. <g, f>-. <g, f>-. | <g,, g,>4-> r4 | """ + G10_R + r""" |
    \clef treble <e' g'>8-. r8 <e' g'>8-. r8 | <f' g'>8-. r8 <f' g'>4 | \clef bass <c e g>8-. r8 <c e g>8-. r8 | <g, f>8 <g, f> <c g>4 | """ + G10_R + r""" |
    <c, c>2 | g,,8-. r8 g,,8-. r8 | c,16 e, g, c e g c' e' | <c, g, c>4-> <c,, c,>4->"""

CHANSON = dict(
  titre="Sur le pont d'Avignon",
  dessin='🌉',
  origine='fr',
  mesure='2/4',
  tempo=100,  # noires par minute
  debut=14,  # niveau 1 : « Sur le pont d'Avignon, on y danse, on y danse »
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
      md=R8_D.replace("c''8", "c''8\\mf", 1) + ' | ' + C8_D + ' | ' + R8_D.replace("c''8", "c''8\\f", 1),
      mg=R8_G + 'b,8 g c g | ' + C8_G + ' | ' + R8_G + 'b,8 g <c e g>4'),
    9: dict(pedale=True,
      md=R9_D.replace("<e' c''>8", "<e' c''>8\\f", 1) + ' | ' + C9_D + ' | ' + R9_D.replace("<e' c''>8", "<e' c''>8\\f", 1),
      mg=R9_G + 'g,,8 f, c, g, | ' + C9_G + ' | ' + R9_G + 'g,,8 f, <c, g, c>4'),
    10: dict(tempo=108, intro=8, md=D10, mg=G10),
  },
)
