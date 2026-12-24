# Ihr Kinderlein, kommet (mélodie de J. A. P. Schulz, 1794 ; paroles de Christoph von Schmid)
CHANSON = dict(
  titre='Ihr Kinderlein, kommet',
  dessin='🧒',
  origine='de',
  mesure='2/4',
  levee=0.5,  # en noires
  tempo=80,  # noires par minute
  debut=11,  # niveau 1 : le premier vers
  melodie="""
    g'8 | g'4 e'8 g'8 | g'4 e'8 g'8 | f'4 d'8 f'8 |
    e'4 r8 g'8 | g'4 e'8 g'8 | g'4 e'8 g'8 | f'4 d'8 f'8 |
    e'4 r8 e'8 | d'4 d'8 d'8 | f'4 f'8 f'8 | e'4 e'8 e'8 |
    a'4 r8 a'8 | g'4 g'8 g'8 | c''4 g'8 e'8 | g'4 f'8 d'8 |
    c'4. r8""",
  doigts="5 5 3 5 5 3 5 4 2 4 3 5 5 3 5 5 3 5 4 2 4 3 3 2 2 2 4 4 4 3 3 3 4 4 3 3 3 5 3 1 5 4 2 1",
  cinq_doigts="""
    g'8 | g'4 e'8 g'8 | g'4 e'8 g'8 | f'4 d'8 f'8 |
    e'4 r8 g'8 | g'4 e'8 g'8 | g'4 e'8 g'8 | f'4 d'8 f'8 |
    e'4 r8 e'8 | d'4 d'8 d'8 | f'4 f'8 f'8 | e'4 e'8 e'8 |
    g'4 r8 g'8 | g'4 g'8 g'8 | g'4 g'8 e'8 | g'4 f'8 d'8 |
    c'4. r8""",
  accords="""
    N*0.5 | C*2 | C*2 | G7*2 | C*2 | C*2 | C*2 | G7*2 |
    C*2 | G*2 | G7*2 | C*2 | F*2 | C*2 | C*2 | G7*2 |
    C*2""",
  paroles=dict(
    fr="""
        Ve- | nez, mes en- | fants, ac- cou- | rez, ve- nez | tous,
        Mer- | veil- les di- | vi- nes se | pas- sent chez | nous.
        Voy- | ez dans la | crè- che l'En- | fant nou- veau- | né
        Que | dans la nuit | fraî- che Dieu | nous a don- | né.""",
    en="""
        O | come, lit- tle | chil- dren, O | come, one and | all,
        To | Beth- le- hem's | sta- ble, in | Beth- le- hem's | stall,
        And | see with re- | joi- cing this | glo- ri- ous | sight,
        Our | Fa- ther in | hea- ven has | sent us this | night.""",
    it="""
        Ve- | ni- te, bam- | bi- ni, ve- | ni- te, su, | su~!
        Cor- | re- te~al- la | stal- la do- | v'è~il buon Ge- | sù.
        Guar- | da- te, sta- | not- te, che | gio- ia, che~a- | mor
        ci | do- na dal | cie- lo Dio | Pa- dre,~il Si- | gnor.""",
    lb="""
        Dir | Kën- ner- cher, | kommt dach, o | kommt dach, kommt | all~!
        Bei | d'Krëpp- chen zu | Beth- le- hem | kommt an de | Stall
        a | kuckt, wat an | dë- ser héich- | hel- le- ger | Nuecht
        de | Papp aus dem | Him- mel fir | Freed eis huet | bruecht~!""",
    de="""
        Ihr | Kin- der- lein, | kom- met, o | kom- met doch | all~!
        Zur | Krip- pe her | kom- met in | Beth- le- hems | Stall
        und | seht, was in | die- ser hoch- | hei- li- gen | Nacht
        der | Va- ter im | Him- mel für | Freu- de uns | macht~!""",
    zh="""
        小 | 朋 友 们 | 来 吧， 大 | 家 都 来 | 吧！
        来 | 到 伯 利 | 恒 的 小 | 小 马 槽 | 旁，
        看 | 看 在 这 | 神 圣 美 | 好 的 夜 | 晚，
        天 | 父 赐 给 | 我 们 多 | 大 的 欢 | 喜！""",
  ),
  niveaux={
    # La main gauche roule : basse d'Alberti en croches, petite fin
    8: dict(pedale=True,
      md=r"""
        g'8\mp | g'4 e'8 g' | g'4 e'8 g' | f'4 d'8 f' |
        e'4 r8 g' | g'4 e'8 g' | g'4 e'8 g' | f'4 d'8 f' |
        e'4 r8 e'\p | d'4 d'8 d' | f'4\< f'8 f' | e'4 e'8 e' |
        a'4\mf r8 a' | g'4 g'8 g' | c''4 g'8 e' | g'4\> f'8 d' |
        c'4.\! r8""",
      mg=r"""
        r8 | c8 g e g | c g e g | b, g f g |
        c g e g | c g e g | c g e g | b, g d g |
        c g e g | b, g d g | b, g f g | c g e g |
        c a f a | c g e g | e g c g | g, g b, f |
        c8 g, c,4"""),
    # Grands arpèges : le chant une octave plus haut, doublé à la tierce sur les temps
    9: dict(pedale=True,
      md=r"""
        g''8\mf | <e'' g''>4 e''8 g'' | <e'' g''>4 e''8 g'' | <d'' f''>4 d''8 f'' |
        <c'' e''>4 r8 g'' | <e'' g''>4 e''8 g'' | <e'' g''>4 e''8 g'' | <d'' f''>4 d''8 f'' |
        <c'' e''>4 r8 e''\p | <b' d''>4 d''8 d'' | <d'' f''>4\< f''8 f'' | <c'' e''>4 e''8 e'' |
        <f'' a''>4\f r8 a'' | <e'' g''>4 g''8 g'' | <e'' c'''>4 g''8 e'' | <b' g''>4\> f''8 d'' |
        <e' g' c''>4.\! r8""",
      mg=r"""
        r8 | c,8 g, e g | c, g, e g | g,, f, b, d |
        c, g, e g | c, g, e g | e, g, c e | g,, f, b, d |
        c, g, c e | g,, d, g, b, | g,, f, b, d | c, g, e g |
        f,, c, a, c | c, g, e g | e, c e g | g,, g, f, b, |
        c,8 g, <c e>4"""),
    # Concert : une boîte à musique en introduction, le chant qui s'étoffe vers après vers, une fin qui s'éloigne
    10: dict(tempo=80, intro=8, pedale=True,
      md=r"""
        g''8\p |
        <e'' g''>4 <e'' g''>8 <e'' g''> | <e'' c'''>4 g''8 e'' | <b' g''>4 f''8 d'' | <e' g' c''>4 r8 g'8\mf |
        <e' g'>4 e'8 g' | <e' g'>4 e'8 g' | <d' f'>4 d'8 f' | <c' e'>4 r8 g'8\< |
        <g' e'' g''>4\f <e' e''>8 <g' g''> | <g' e'' g''>4 <e' e''>8 <g' g''> | <f' b' f''>4 <d' d''>8 <f' f''> | <e' g' c'' e''>4 r8 e''8\p |
        <b' d''>4 <b' d''>8 <b' d''> | <d'' f''>4\< <d'' f''>8 <d'' f''> | <c'' e''>4 <c'' e''>8 <c'' e''> | <c'' f'' a''>4\! r8 <a' a''>8\f |
        <g' c'' e'' g''>4 <g' g''>8 <g' g''> | <c'' e'' g'' c'''>4 <g' g''>8 <e' e''> | <g' b' d'' g''>4 <f' b' f''>8 <d' f' d''> | <e' g' c''>4 r8 a''8\p |
        <e'' g''>4 <e'' g''>8 <e'' g''> | <e'' c'''>4 g''8 e'' | <b' g''>4\> f''8 d'' | <e' c''>8 g'16 c'' e'' g'' e'' g'' | <e'' g'' c'''>2\pp""",
      mg=r"""
        r8 |
        \clef treble c'8 g' e' g' | c' g' e' g' | b g' f' g' | \clef bass c8 g c,4 |
        c,16 g, c e g e c g, | c, g, c e g e c g, | g,, d, g, b, f b, g, d, | c, g, c e g e c g, |
        c,16 g, e g c' g e g, | c, g, e g c' g e g, | g,, d, g, b, f b, g, d, | c, g, c e g8 r |
        g,16 d g b d' b g d | g, d f b d' b f d | c g c' e' c' g e g | f,, c, f, a, c f a c' |
        <c, c>8 <e g c'> <g,, g,> <e g c'> | <e, e>8 <g c' e'> <c, c> <e g c'> | <g,, g,>8 <d g b> <g,, g,> <f g b> | c,16 g, c e g e c g, |
        \clef treble c'8 g' e' g' | c' g' e' g' | b g' f' g' | \clef bass c8 g, e, c, | <c,, c,>2"""),
  },
)
