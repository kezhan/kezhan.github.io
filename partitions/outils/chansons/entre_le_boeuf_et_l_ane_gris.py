# Entre le bœuf et l'âne gris
# En ré mineur : le chant tient entre ré et la (cinq doigts), sauf le ré aigu de « dort ».
# Quatre couplets ; seuls les deux premiers vers changent, le refrain « Mille anges divins » revient.
_REFRAIN = dict(
    fr="Mille an- ges di- | vins, | mil- le sé- ra- | phins vo- lent à l'en- | tour de ce grand | Dieu d'a- | mour.",
    en="Thou- sand an- gels | fly, | ser- a- phim on | high hov- er all a- | round our might- y | God of | love.",
    it="Mil- le~an- giol di- | vin, | mil- le se- ra- | fin vo- la- no d'in- | tor- no al gran | Dio d'a- | mor.",
    lb="Dau- send En- gel- | cher, | dau- send Se- ra- | phim flé- ie ron- de- | rëm ëm ei- se | Gott vu | Léift.",
    de="Tau- send En- ge- | lein, | tau- send Se- ra- | phim schwe- ben rings um- | her um un- sern | Gott der | Lieb'.",
    zh="千 万 小 天 | 使， | 千 万 炽 天 | 使， 轻 轻 飞 舞 | 在 仁 爱 的 | 天 主 | 旁。",
)
_VERS = [
    dict(fr="En- tre le | bœuf et | l'â- ne | gris, dort, | dort, | dort le pe- tit | fils.",
         en="Here by the | ox and | don- key | grey, sleeps, | sleeps, | sleeps the ti- ny | Child.",
         it="Tra~il bue e~il | gri- gio | a- si- | nel, dor- | me, | dor- me~il Bam- bi- | nel.",
         lb="Të- schent dem | Ochs an | Ie- sel | gro, schléift, | schléift, | schléift de klen- ge | Jong.",
         de="Zwi- schen dem | Ochs und | E- sel | grau, schläft, | schläft, | schläft der klei- ne | Sohn.",
         zh="牛 儿 灰 | 驴 站 | 在 两 | 旁， 睡， | 睡， | 睡 吧 小 圣 | 婴。"),
    dict(fr="En- tre les | deux bras | de Ma- | rie, dort, | dort, | dort le fruit de | vie.",
         en="Safe in the | arms of | Ma- ry | mild, sleeps, | sleeps, | sleeps the ho- ly | Child.",
         it="Tra le due | brac- cia | di Ma- | ria, dor- | me, | dor- me~il Sal- va- | tor.",
         lb="Do am Ma- | ri- a | sen- gem | Aarm, schléift, | schléift, | schléift de klen- ge | Jong.",
         de="Sanft in Ma- | ri- as | Ar- men | warm, schläft, | schläft, | schläft der klei- ne | Sohn.",
         zh="圣 母 玛 | 利 亚 | 怀 抱 | 中， 睡， | 睡， | 睡 吧 小 圣 | 婴。"),
    dict(fr="En- tre les | ro- ses | et les | lys, dort, | dort, | dort le pe- tit | fils.",
         en="Here 'mid the | ro- ses, | li- lies | white, sleeps, | sleeps, | sleeps the ti- ny | Child.",
         it="Qui tra le | ro- se~e~i | gi- gli~in | fior, dor- | me, | dor- me~il Bam- bi- | nel.",
         lb="Të- schent de | Rou- sen, | Li- li- | en, schléift, | schléift, | schléift de klen- ge | Jong.",
         de="Zwi- schen den | Ro- sen, | Li- li- | en, schläft, | schläft, | schläft der klei- ne | Sohn.",
         zh="玫 瑰 百 | 合 花 | 丛 中 | 间， 睡， | 睡， | 睡 吧 小 圣 | 婴。"),
    dict(fr="En- tre les | pas- tou- | reaux jo- | lis, dort, | dort, | dort le pe- tit | fils.",
         en="Here with the | shep- herds, | glad and | gay, sleeps, | sleeps, | sleeps the ti- ny | Child.",
         it="Tra~i pa- sto- | rel- li | sì gen- | til, dor- | me, | dor- me~il Bam- bi- | nel.",
         lb="Të- schent den | Hier- ten, | léif a | gutt, schléift, | schléift, | schléift de klen- ge | Jong.",
         de="Zwi- schen den | Hir- ten, | lieb und | gut, schläft, | schläft, | schläft der klei- ne | Sohn.",
         zh="可 爱 牧 | 童 围 | 在 身 | 旁， 睡， | 睡， | 睡 吧 小 圣 | 婴。"),
]
_COUPLETS = [{l: v[l] + ' ' + _REFRAIN[l] for l in v} for v in _VERS]

CHANSON = dict(
  titre="Entre le bœuf et l'âne gris",
  dessin='🐮',
  origine='fr',
  mesure='2/2',
  tonalite='d \\minor',
  tempo=130,  # noires par minute
  debut=8,  # niveau 1 : « Entre le bœuf et l'âne gris »
  melodie="""
    d'2 d'4 e'4 | f'2 d'2 | a'2 a'2 | a'1 |
    d''1 | a'1 | a'4 g'4 f'4 g'4 | a'1 |
    d'4 e'4 f'4 g'4 | g'1 | a'4 g'4 f'4 e'4 | d'1 |
    d'4 e'4 f'4 g'4 | a'4. f'8 g'4 a'4 | f'2 e'2 | d'1""",
  doigts="""1 1 2 3 1 5 5 5
            5 5 5 4 3 4 5
            1 2 3 4 4 5 4 3 2 1
            1 2 3 4 5 3 4 5 3 2 1""",
  cinq_doigts="""
    d'2 d'4 e'4 | f'2 d'2 | a'2 a'2 | a'1 |
    d'1 | a'1 | a'4 g'4 f'4 g'4 | a'1 |
    d'4 e'4 f'4 g'4 | g'1 | a'4 g'4 f'4 e'4 | d'1 |
    d'4 e'4 f'4 g'4 | a'4. f'8 g'4 a'4 | f'2 e'2 | d'1""",
  accords="""
    Dm*4 | Dm*4 | Dm*4 | A*4 | Dm*4 | F*4 | Dm*4 | A*4 |
    Dm*4 | Gm*4 | Dm*4 | Dm*4 | Dm*4 | Dm*4 | Dm*2 A*2 | Dm*4""",
  paroles=_COUPLETS[0],
  couplets=_COUPLETS[1:],
  niveaux={
    # La main gauche berce en croches
    8: dict(pedale=True,
      md=r"""
        d'2\p d'4 e'4 | f'2 d'2 | a'2 a'2 | a'1 |
        d''1\mf | a'1 | a'4 g'4 f'4 g'4 | a'1 |
        d'4\p e'4 f'4 g'4 | g'1 | a'4 g'4 f'4 e'4 | d'1 |
        d'4\mf e'4 f'4 g'4 | a'4. f'8 g'4 a'4 | f'2\> e'2 | d'1\p""",
      mg=r"""
        d8 a f a d a f a | d8 a f a d a f a | d8 a f a d a f a | cis8 a e a cis a e a |
        d8 a f a d a f a | c8 a f a c a f a | d8 a f a d a f a | a,8 e cis e a, e cis e |
        d8 a f a d a f a | bes,8 g d g bes, g d g | a,8 f d f a, f cis e | d8 a f a d a f a |
        d8 a f a d a f a | d8 a f a d a f a | d8 a f a a, e cis e | d8 a f a d2"""),
    # Grands arpèges à gauche, le chant une octave plus haut, en tierces et en sixtes
    9: dict(pedale=True,
      md=r"""
        <f' d''>2\p d''4 e''4 | <a' f''>2 <f' d''>2 | <f'' a''>2 <f'' a''>2 | <cis'' e'' a''>1 |
        <f'' a'' d'''>1\mf | <c'' f'' a''>1 | <f'' a''>4 <e'' g''>4 <d'' f''>4 <e'' g''>4 | <cis'' e'' a''>1 |
        <f' d''>4\p e''4 <d'' f''>4 g''4 | <bes' d'' g''>1 | <f'' a''>4 <e'' g''>4 <d'' f''>4 <cis'' e''>4 | <f' a' d''>1 |
        <f' d''>4\mf e''4 <d'' f''>4 g''4 | <f'' a''>4. f''8 g''4 <f'' a''>4 | <a' d'' f''>2\> <a' cis'' e''>2 | <f' a' d''>1\p""",
      mg=r"""
        d,8 a, d f a f d a, | d,8 a, d f a f d a, | d,8 a, d f a f d a, | a,,8 e, a, cis e cis a, e, |
        d,8 a, d f a f d a, | f,8 c f a c' a f c | d,8 a, d f a f d a, | a,,8 e, a, cis e cis a, e, |
        d,8 a, d f a f d a, | g,8 d g bes d' bes g d | d,8 a, d f a,,8 a, cis e | d,8 a, d f a f d a, |
        d,8 a, d f a f d a, | d,8 a, d f a f d a, | d,8 a, d f a,,8 e, a, cis | d,8 a, d f a2"""),
    # Concert : deux mesures pour entrer dans la crèche, le chant bercé et de plus en plus habillé,
    # puis « mille anges » repris tout en haut en triolets, et une fin qui s'éclaire en ré majeur
    10: dict(intro=8, pedale=True,
      md=r"""
        <a' d''>2\p( <a' e''>4 <a' f''>4 | <g' bes' e''>2 <e' a' cis''>2) |
        d'2\p d'4 e'4 | <a f'>2 <a d'>2 | <d' f' a'>2 <d' f' a'>2 | <cis' e' a'>1 |
        <f' a' d''>1\mf | <c' f' a'>1 | <f' a'>4 <e' g'>4 <d' f'>4 <e' g'>4 | <cis' e' a'>1 |
        <a d'>4\p e'4 <d' f'>4 <e' g'>4 | <bes d' g'>1 | <f' a'>4 <e' g'>4 <d' f'>4 <cis' e'>4 | <a d'>1 |
        <a d'>4\< <a e'>4 <d' f'>4 <d' g'>4 | <d' f' a'>4.\mf f'8 <bes d' g'>4 <d' f' a'>4 | <a d' f'>2\> <g a cis' e'>2 | <a d'>1\p |
        \tuplet 3/2 { d''8\p a' f' } \tuplet 3/2 { e''8 a' f' } \tuplet 3/2 { f''8 d'' a' } \tuplet 3/2 { g''8 d'' bes' } |
        \tuplet 3/2 { g''8 d'' bes' } \tuplet 3/2 { d''8 bes' g' } \tuplet 3/2 { bes'8 d'' g'' } \tuplet 3/2 { bes''8 g'' d'' } |
        \tuplet 3/2 { a''8 f'' d'' } \tuplet 3/2 { g''8 d'' bes' } \tuplet 3/2 { f''8 d'' a' } \tuplet 3/2 { e''8 cis'' a' } |
        \tuplet 3/2 { d''8 a' f' } \tuplet 3/2 { a'8 f' d' } \tuplet 3/2 { f'8 a' d'' } \tuplet 3/2 { f''8 d'' a' } |
        \ottava #1 \tuplet 3/2 { d'''8\< a'' f'' } \tuplet 3/2 { e'''8 a'' f'' } \tuplet 3/2 { f'''8 d''' a'' } \tuplet 3/2 { g'''8 d''' bes'' } |
        <a'' d''' f''' a'''>4.\f <f'' f'''>8 <g'' bes'' d''' g'''>4 <a'' d''' f''' a'''>4 \ottava #0 |
        <f' a' d'' f''>2\> <g' a' cis'' e''>2 | <d' f' a' d''>1\p |
        d'''1\pp | a''1 | <fis' a' d''>1\fermata""",
      mg=r"""
        d,8( a, d f a2) | g,8( d g bes a,8 e a4) |
        d,8 a, f a, d a, f a, | d,8 a, f a, d a, f a, | d,8 a, f a, d a, f a, | a,,8 e, cis e, a, e, cis e, |
        d,8 a, f a, d a, f a, | f,8 c a c f c a c | d,8 a, f a, d a, f a, | a,,8 e, a, cis e cis a, e, |
        d,8 a, f a, d a, f a, | g,8 d g d bes, d g d | d,8 a, f a, a,,8 a, e, a, | d,8 a, f a, d a, f a, |
        d,8 a, f a, d a, f a, | d,8 a, f a, g, d a, f | a,,8 a, f a, a,,8 e, a, e, | d,8 a, d a, f2 |
        <d a>2 <d a>4 <d bes>4 | <g, d g>1 | <d a>4 <bes, g>4 <a, f>4 <a, e>4 | <d, a, d>1 |
        <d, a, d>2 <f a d'>4 <g bes d'>4 | d,8 a, d f <g, d g>4 <a, f a>4 |
        <a,, a,>2 <a,, e, a,>2 | d,8 a, d f a f d a, |
        g,8 d g bes d'2 | d,8 a, d fis a2 | <d,, d,>1\fermata"""),
  },
)
