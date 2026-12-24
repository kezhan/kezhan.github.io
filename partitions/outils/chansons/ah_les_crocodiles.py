# Ah ! Les crocodiles
# Le refrain (27 syllabes), puis les cinq couplets de chaque langue (21 syllabes). Le français est la chanson traditionnelle
# (demi-strophes 1a, 1b, 4a, 4b, 5a) ; les autres langues sont des traductions chantables.
R = dict(
  fr="Ah~! Les cro, cro, cro, les cro, cro, cro, les cro- co- di- les, sur les bords du Nil, ils sont par- tis, n'en par- lons plus~!",
  en="Oh! The croc, croc, croc, the croc, croc, croc, the croc- o- diles, _ by the riv- er Nile they've gone a- way, let's say no more!",
  it="Ah! I coc, coc, coc, i coc, coc, coc, i coc- co- dril- li, lun- go~il fiu- me Nil se ne van via, ba- sta co- sì!",
  lb="Ah! Déi Kro, Kro, Kro, déi Kro, Kro, Kro, déi Kro- ko- dil- ler, do vum grous- sen Nil si se all fort, e- lo ass Schluss!",
  de="Ach! Die Kro, Kro, Kro, die Kro, Kro, Kro, die Kro- ko- di- le, fort vom gro- ßen Nil sind sie mar- schiert, kein Wort mehr drum!",
  zh="啊！ 那 鳄 鳄 鳄， 那 鳄 鳄 鳄， 那 些 鳄 鱼 们， 尼 罗 河 岸 边， 它 们 走 远， 不 必 再 提！",
)
V = dict(
  fr=["Un cro- co- dile, s'en al- lant à la guer- re, di- sait au r'voir à ses pe- tits en- fants. ",
      "Traî- nant ses pieds, ses pieds dans la pous- siè- re, il s'en al- lait com- battr' les é- lé- phants. ",
      "Un é- lé- phant pa- rut~: et sur la ter- re se pré- pa- ra ce com- bat de gé- ants. ",
      "Mais près de là cou- rait u- ne ri- viè- re~: le cro- co- dile s'y j'ta su- bi- te- ment. ",
      "Et tout rem- pli d'un' crain- te sa- lu- tai- re, s'en re- tour- na vers ses pe- tits en- fants. "],
  en=["A croc- o- dile was march- ing off to bat- tle, he waved good- bye to all his lit- tle ones. ",
      "He dragged his feet, his feet through dust and grav- el, to fight the el- e- phants, off he would go. ",
      "An el- e- phant ap- peared, and there be- fore him a gi- ant bat- tle was a- bout to start. ",
      "But flow- ing near- by there was a wide riv- er: the croc- o- dile jumped in all at once, splash! ",
      "And filled with fear, a wise and health- y ter- ror, he hur- ried home to all his lit- tle ones. "],
  it=["Un coc- co- dril- lo, an- dan- do~al- la guer- ra, e dis- se~ad- dio ai fi- gli pic- co- lin. ",
      "Stri- scia- va~i pie- di,~i pie- di nel- la sab- bia, con- tro gli e- le- fan- ti~an- da- va là. ",
      "Un e- le- fan- te~ap- par- ve,~e sul- la ter- ra si pre- pa- rò la lot- ta dei ti- tan. ",
      "Ma lì vi- ci- no c'e- ra~un gran- de fiu- me: il coc- co- dril- lo den- tro si tuf- fò. ",
      "E tut- to pie- no d'u- na gran pa- u- ra tor- nò di cor- sa dai suoi pic- co- lin. "],
  lb=["E Kro- ko- dil ass an de Krich fort- gaang- en, hie sot nach Äd- di sen- ge Kan- ner schéin. ",
      "Hie schleeft seng Féiss, seng Féiss duerch Stëbs a Bul- li, hie wollt géint d'E- le- fan- ten an de Kampf. ",
      "En E- le- fant ass komm, an hei op Äer- den do gouf e Ri- se- kampf lo vir- be- reet. ",
      "Mee ganz no bäi, do war e Floss mat Waas- ser: de Kro- ko- dil spréngt op ee Coup e- ran. ",
      "Voll vun der Angscht, déi him gutt ge- do- en huet, goung hien e- rëm bei all seng Kan- ner heem. "],
  de=["Ein Kro- ko- dil zog fort, um Krieg zu füh- ren, sagt' Le- be- wohl zu sei- nen Kin- der- lein. ",
      "Er zog die Fü- ße, Fü- ße durch die Er- de, zum Kampf mit E- le- fan- ten zog er hin. ",
      "Ein E- le- fant er- schien, und auf der Er- de be- gann nun bald der Rie- sen gro- ßer Kampf. ",
      "Doch na- he- bei, da floss ein brei- tes Was- ser: das Kro- ko- dil sprang plötz- lich schnell hi- nein. ",
      "Und ganz er- füllt von heil- sam gro- ßem Schre- cken lief es zu- rück zu sei- nen Kin- der- lein. "],
  zh=["有 条 鳄 鱼， 它 要 出 门 去 打 仗， 告 别 家 中 可 爱 的 小 宝 宝。 ",
      "拖 着 双 脚， 双 脚 走 在 尘 土 里， 它 要 前 去 和 大 象 打 一 仗。 ",
      "一 头 大 象 出 现 在 这 土 地 上， 巨 人 之 间 的 大 战 要 开 场。 ",
      "可 是 近 旁 有 条 河 水 在 流 淌， 鳄 鱼 突 然 一 下 跳 进 河 里。 ",
      "心 里 充 满 让 它 清 醒 的 害 怕， 它 又 回 到 可 爱 的 宝 宝 旁。 "],
)
CHANSON = dict(
  titre='Ah ! Les crocodiles',
  dessin='🐊',
  origine='fr',
  mesure='2/4',
  tempo=90,  # noires par minute
  debut=11,  # niveau 1 : « Un crocodile, s'en allant à la guerre »
  melodie="""
    c'4 c'8. e'16 | g'4. f'8 | e'8. d'16 e'8. f'16 | e'4 d'4 |
    d'4 d'8. e'16 | d'4. d'8 | e'8. d'16 e'8. f'16 | g'2 |
    c'8 e'8 e'8 e'8 | c'8 e'8 e'8 e'8 | c'8 e'8 e'8 e'8 | f'4 d'4 |
    b8 d'8 d'8 d'8 | b8 d'8 d'8 d'8 | g'8 f'8 e'8 d'8 | c'2""",
  doigts="1 1 3 5 4 3 2 3 4 3 2 2 2 3 2 2 3 2 3 4 5 1 3 3 3 1 3 3 3 1 3 3 3 4 2 1 2 2 2 1 2 2 2 5 4 3 2 1",
  cinq_doigts="""
    c'4 c'8. e'16 | g'4. f'8 | e'8. d'16 e'8. f'16 | e'4 d'4 |
    d'4 d'8. e'16 | d'4. d'8 | e'8. d'16 e'8. f'16 | g'2 |
    c'8 e'8 e'8 e'8 | c'8 e'8 e'8 e'8 | c'8 e'8 e'8 e'8 | f'4 d'4 |
    d'8 d'8 d'8 d'8 | d'8 d'8 d'8 d'8 | g'8 f'8 e'8 d'8 | c'2""",
  accords="""
    C*2 | C*2 | C*2 | C*1 G*1 | G7*2 | G7*2 | C*2 | G*2 |
    C*2 | C*2 | C*2 | G7*2 | G7*2 | G7*2 | G7*2 | C*2""",
  paroles={l: V[l][0] + R[l] for l in R},
  # les couplets racontent l'histoire jusqu'au bout : chaque demi-strophe de la chanson, suivie du refrain
  couplets=[{l: V[l][k] + R[l] for l in R} for k in (1, 2, 3, 4)],
  niveaux={
    # La main gauche roule
    8: dict(tempo=88, pedale=True,
      md=r"""
        c'4\mf c'8. e'16 | g'4. f'8 | e'8. d'16 e'8. f'16 | e'4 d'4 |
        d'4 d'8. e'16 | d'4. d'8 | e'8.\< d'16 e'8. f'16 | g'2\! |
        c'8-.\p e'-. e'-. e'-. | c'8-. e'-. e'-. e'-. | c'8-.\< e'-. e'-. e'-. | f'4\f d'4 |
        b8-.\p d'-. d'-. d'-. | b8-. d'-. d'-. d'-. | g'8\f f' e' d' | c'2""",
      mg=r"""
        c8 g e g | c8 g e g | c8 g e g | c8 g b, g |
        b,8 g f g | b,8 g f g | c8 g e g | b,8 g d g |
        c8 g e g | c8 g e g | c8 g e g | b,8 g f g |
        b,8 g f g | b,8 g f g | b,8 g f g | c8 g <c e g>4"""),
    # Grands arpèges : le chant une octave plus haut, en tierces et en sixtes
    9: dict(tempo=90, pedale=True,
      md=r"""
        <e' c''>4\mf <e' c''>8. <g' e''>16 | <c'' e'' g''>4. <d'' f''>8 | <c'' e''>8. <b' d''>16 <c'' e''>8. <d'' f''>16 | <g' c'' e''>4 <g' b' d''>4 |
        <b' d''>4 <b' d''>8. <c'' e''>16 | <f' b' d''>4. <b' d''>8 | <c'' e''>8. <b' d''>16 <c'' e''>8. <d'' f''>16 | <b' d'' g''>2 |
        <e' c''>8\p <g' e''> <g' e''> <g' e''> | <e' c''>8 <g' e''> <g' e''> <g' e''> | <e' c''>8\< <g' e''> <g' e''> <g' e''> | <b' d'' f''>4\f <f' b' d''>4 |
        <g' b'>8\p <b' d''> <b' d''> <b' d''> | <g' b'>8 <b' d''> <b' d''> <b' d''> | <b' g''>8\f <d'' f''> <c'' e''> <b' d''> | <e' g' c''>2""",
      mg=r"""
        c,8 g, e g | c,8 g, e g | c,8 g, e g | c,8 g, g,, d, |
        g,,8 d, b, f | g,,8 d, b, f | c,8 g, e g | g,,8 d, b, d |
        c,8 g, e g | c,8 g, e g | c,8 g, e g | g,,8 d, b, f |
        g,,8 d, b, f | g,,8 d, b, f | g,,8 d, b, f | c,8 g, c4"""),
    # Concert : une fanfare, la marche en accords sur une basse qui saute, le refrain en écho d'une octave à l'autre,
    # la descente en octaves, puis un écho tout en haut et une gamme à deux mains pour finir
    10: dict(tempo=96, intro=8,
      md=r"""
        g'8-.\f g'16 g' g'8-. g'-. | <e' g' c''>8-. <e' g' c''>16 <e' g' c''> <e' g' c''>8-. <g' c'' e''>-. | <c'' e'' g''>4-> <b' d'' g''>4-> | g''16 f'' e'' d'' c'' b' a' b' |
        <e' g' c''>4\mf <e' g' c''>8. <g' c'' e''>16 | <c'' e'' g''>4. f''8 | <c'' e''>8. <b' d''>16 <c'' e''>8. <d'' f''>16 | <g' c'' e''>4 <g' b' d''>4 |
        <f' b' d''>4 <f' b' d''>8. e''16 | <f' b' d''>4. <f' b' d''>8 | <c'' e''>8.\< <b' d''>16 <c'' e''>8. <d'' f''>16 | <b' d'' g''>4\f g'16 a' b' d'' |
        <e' c''>8->\p <g' c'' e''>-. <g' c'' e''>-. <g' c'' e''>-. | <e'' c'''>8-> <g'' c''' e'''>-. <g'' c''' e'''>-. <g'' c''' e'''>-. | <e' c''>8->\< <g' c'' e''>-. <g' c'' e''>-. <g' c'' e''>-. | <b' d'' f''>4->\f <f' b' d''>4-> |
        <d' f' b'>8->\p <f' b' d''>-. <f' b' d''>-. <f' b' d''>-. | <d'' f'' b''>8-> <f'' b'' d'''>-. <f'' b'' d'''>-. <f'' b'' d'''>-. | <g' g''>8->\ff <f' f''>-> <e' e''>-> <d' d''>-> | <e' g' c''>4-> r4 |
        g'''8-.\p f'''-. e'''-. d'''-. | c'''4-. r4 | c''16\ff d'' e'' f'' g'' a'' b'' c''' | <c''' e''' g''' c''''>8-> r8 <c' e' g' c''>4->""",
      mg=r"""
        <g,, g,>4 <g,, g,>4 | <c, c>8-. <g, c e>-. <g,, g,>-. <g, c e>-. | <g,, g,>8-. <g, c e>-. <g,, g,>-. <g, b, d>-. | <g,, g,>4 <g, b, f>4 |
        <c, c>8-. <g, c e>-. <g,, g,>-. <g, c e>-. | <c, c>8-. <g, c e>-. <e, e>-. <g, c e>-. | <c, c>8-. <g, c e>-. <g,, g,>-. <g, c e>-. | <c, c>8-. <g, c e>-. <g,, g,>-. <g, b, d>-. |
        <g,, g,>8-. <g, b, f>-. <d, d>-. <g, b, f>-. | <g,, g,>8-. <g, b, f>-. <b,, b,>-. <g, b, f>-. | <c, c>8-. <g, c e>-. <e, e>-. <g, c e>-. | <g,, g,>8-. <g, b, d>-. <g,, g,>4 |
        c16 g e g c g e g | c16 g e g c g e g | c16 g e g c g e g | <g,, g,>8-. <g, b, f>-. <g,, g,>-. <g, b, f>-. |
        b,16 g f g b, g f g | b,16 g f g b, g f g | <g,, g,>8-> <a,, a,>-> <b,, b,>-> <g,, g,>-> | <c, c>4-> r4 |
        <g b f'>4-. r4 | <c' e' g'>4-. r4 | c16 d e f g a b c' | <c e g c'>8-> r8 <c,, c,>4->"""),
  },
)
