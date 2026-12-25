# Une souris verte
# En sol majeur (l'ancienne page l'écrivait sans armure, avec des accords de do) : sol pour « une souris verte »,
# ré7 pour « je l'attrape par la queue ». La comptine n'a qu'un couplet.
CHANSON = dict(
  titre='Une souris verte',
  dessin='🐭',
  origine='fr',
  mesure='2/4',
  tonalite='g \\major',
  tempo=92,  # noires par minute
  debut=12,  # niveau 1 : « Une souris verte qui courait dans l'herbe »
  melodie="""
    g'8 g'8 g'8 a'8 | g'4 d'4 | g'8 g'8 g'8 a'8 | g'4 d'4 |
    c''8 b'8 a'8 b'8 | c''8 b'8 a'4 | c''8 b'8 a'8 b'8 | c''8 b'8 a'4 |
    g'8 g'8 g'8 a'8 | g'4 d'4 | g'8 g'8 g'8 a'8 | g'4 d'4 |
    g'8 g'8 g'8 g'8 | a'4 g'8 g'8 | a'8 g'8 a'8 d''8 | g'4 d''4 |
    g'4 g'8 g'8 | g'8 g'8 g'8 g'8 | a'4 g'8 g'8 | g'8 g'8 g'8 g'8 |
    a'4 g'8 g'8 | g'8 g'8 g'8 g'8 | a'4 g'8 g'8 | g'8 g'8 a'8 d''8 |
    g'4 r4""",
  doigts="""4 4 4 5 4 1  4 4 4 5 4 1  4 3 2 3 4 3 2  4 3 2 3 4 3 2
            4 4 4 5 4 1  4 4 4 5 4 1  1 1 1 1 2 1 1 2 1 2 5 1 5 1
            1 1 1 1 1 1 2 1 1 1 1 1 1 2 1 1 1 1 1 1 2 1 1 1 1 2 5 1""",
  # la main posée sur sol-ré : le ré grave de « ver-te » monte au ré du petit doigt
  cinq_doigts="""
    g'8 g'8 g'8 a'8 | g'4 d''4 | g'8 g'8 g'8 a'8 | g'4 d''4 |
    c''8 b'8 a'8 b'8 | c''8 b'8 a'4 | c''8 b'8 a'8 b'8 | c''8 b'8 a'4 |
    g'8 g'8 g'8 a'8 | g'4 d''4 | g'8 g'8 g'8 a'8 | g'4 d''4 |
    g'8 g'8 g'8 g'8 | a'4 g'8 g'8 | a'8 g'8 a'8 d''8 | g'4 d''4 |
    g'4 g'8 g'8 | g'8 g'8 g'8 g'8 | a'4 g'8 g'8 | g'8 g'8 g'8 g'8 |
    a'4 g'8 g'8 | g'8 g'8 g'8 g'8 | a'4 g'8 g'8 | g'8 g'8 a'8 d''8 |
    g'4 r4""",
  accords="""
    G*2 | G*2 | G*2 | G*2 | D7*2 | D7*2 | D7*2 | D7*2 |
    G*2 | G*2 | G*2 | G*2 | G*2 | D7*1 G*1 | D7*2 | G*1 D7*1 |
    G*2 | G*2 | D7*1 G*1 | G*2 | D7*1 G*1 | G*2 | D7*1 G*1 | G*1 D7*1 |
    G*2""",
  paroles=dict(
    fr="""
        U- ne sou- ris ver- te | qui cou- rait dans l'her- be, |
        je l'at- tra- pe par la queue, | je la mon- tre~à ces mes- sieurs. |
        Ces mes- sieurs me di- sent~: | «~Trem- pez- la dans l'hui- le, |
        trem- pez- la dans l'eau, | ça fe- ra un es- car- got tout chaud.~» |
        Je la mets dans un ti- roir, | elle me dit qu'il fait trop noir, |
        je la mets dans mon cha- peau, | elle me dit qu'il fait trop chaud.""",
    en="""
        One green mouse was run- ning, | run- ning through the mea- dow, |
        By the tail I caught her then, | showed her to the gen- tle- men. |
        And the men all told me: | “Dip her in the oil now, |
        wa- ter next, why not? | She will be a lit- tle snail, all hot!” |
        Then I put her in a drawer, | she said: “It's too dark, for sure!” |
        Then I put her in my hat, | she said: “It's too hot in that!”""",
    it="""
        Un to- pi- no ver- de | cor- re- va nel- l'er- ba, |
        per la co- da lo pi- gliai | e~ai si- gno- ri lo mo- strai. |
        I si- gno- ri di- con: | «Met- ti- lo nel- l'o- lio, |
        poi nel- l'ac- qua, là: | cal- da lu- ma- chi- na si fa- rà!» |
        Nel cas- set- to lo po- sai, | dis- se: «Trop- po bu- io, sai!» |
        Nel cap- pel- lo lo po- sai, | dis- se: «Trop- po cal- do, sai!»""",
    lb="""
        Eng gréng Maus, déi leeft do, | leeft do duerch de Wue- sem, |
        beim Schwanz hunn ech se ge- paakt, | an den Hä- ren da ge- bruecht. |
        An déi Hä- re so- en: | „Zopp se an den Ue- leg, |
        an d'Waas- ser do- no, | da gëtt et e waar- me Schleek, jo, jo!“ |
        Ech lee- ë s'an den Ti- rang, | si seet: „Däisch- ter mécht mech bang!“ |
        Da lee- ën ech s'a mäin Hutt, | si seet: „Hei ass d'Hëtzt net gutt!“""",
    de="""
        Grü- nes Mäus- lein rann- te, | rann- te durch die Wie- se, |
        am Schwanz hab ich es ge- packt | und den Her- ren hin- ge- bracht. |
        Und die Her- ren sag- ten: | „Tauch es in das Öl ein, |
        tauch's in Was- ser ein, | ei- ne hei- ße Schne- cke wird es sein!“ |
        In die Schub- la- de hin- ein, | sagt es: „Hier ist's dun- kel, nein!“ |
        Un- ter mei- nen Hut ge- schwind, | sagt es: „Viel zu heiß, mein Kind!“""",
    zh="""
        一 只 绿 老 鼠 呀， | 草 地 上 面 跑 呀， |
        我 抓 住 它 的 尾 巴， | 拿 给 先 生 们 看 吧。 |
        先 生 们 对 我 说： | “把 它 泡 进 油 里， |
        再 泡 进 水 里， | 变 成 一 只 蜗 牛 热 乎 乎！” |
        我 把 它 放 进 抽 屉， | 它 说 里 面 黑 漆 漆； |
        我 把 它 放 进 帽 子， | 它 说 里 面 太 热 了。""",
  ),
  niveaux={
    # le chant une octave plus haut, comme une petite souris, basse d'Alberti
    8: dict(pedale=True,
      md=r"""
        g''8\mf g'' g'' a'' | g''4 d''4 | g''8 g'' g'' a'' | g''4 d''4 |
        c'''8 b'' a'' b'' | c'''8 b'' a''4 | c'''8 b'' a'' b'' | c'''8 b'' a''4 |
        g''8 g'' g'' a'' | g''4 d''4 | g''8 g'' g'' a'' | g''4 d''4 |
        g''8 g'' g'' g'' | a''4 g''8 g'' | a''8 g'' a'' d''' | g''4 d'''4 |
        g''4 g''8\p g'' | g''8 g'' g'' g'' | a''4 g''8 g'' | g''8 g'' g'' g'' |
        a''4 g''8\mf g'' | g''8 g'' g'' g'' | a''4 g''8 g'' | g''8\< g'' a'' d'''\! |
        g''4\f r4""",
      mg=r"""
        g8 d' b d' | g8 d' b d' | g8 d' b d' | g8 d' b d' |
        fis8 d' c' d' | fis8 d' c' d' | fis8 d' c' d' | fis8 d' c' d' |
        g8 d' b d' | g8 d' b d' | g8 d' b d' | g8 d' b d' |
        g8 d' b d' | fis8 d' g d' | fis8 d' c' d' | g8 d' fis d' |
        g8 d' b d' | g8 d' b d' | fis8 d' g d' | g8 d' b d' |
        fis8 d' g d' | g8 d' b d' | fis8 d' g d' | g8 d' fis d' |
        <g b d'>4 r4"""),
    # le chant en tierces, grands arpèges en doubles croches
    9: dict(pedale=True,
      md=r"""
        <b' g''>8\mf <b' g''> <b' g''> <c'' a''> | <b' g''>4 <b' d''>4 | <b' g''>8 <b' g''> <b' g''> <c'' a''> | <b' g''>4 <b' d''>4 |
        <a'' c'''>8 <g'' b''> <fis'' a''> <g'' b''> | <a'' c'''>8 <g'' b''> <fis'' a''>4 | <a'' c'''>8 <g'' b''> <fis'' a''> <g'' b''> | <a'' c'''>8 <g'' b''> <fis'' a''>4 |
        <b' g''>8 <b' g''> <b' g''> <c'' a''> | <b' g''>4 <b' d''>4 | <b' g''>8 <b' g''> <b' g''> <c'' a''> | <b' g''>4 <b' d''>4 |
        <b' g''>8 <b' g''> <b' g''> <b' g''> | <c'' a''>4 <b' g''>8 <b' g''> | <c'' a''>8 <b' g''> <c'' a''> <fis'' d'''> | <b' g''>4 <fis'' d'''>4 |
        <b' g''>4 <b' g''>8\p <b' g''> | <b' g''>8 <b' g''> <b' g''> <b' g''> | <c'' a''>4 <b' g''>8 <b' g''> | <b' g''>8 <b' g''> <b' g''> <b' g''> |
        <c'' a''>4 <b' g''>8\mf <b' g''> | <b' g''>8 <b' g''> <b' g''> <b' g''> | <c'' a''>4 <b' g''>8 <b' g''> | <b' g''>8\< <b' g''> <c'' a''> <fis'' d'''>\! |
        <b' d'' g''>4\f r4""",
      mg=r"""
        g,16 d g b d' b g d | g,16 d g b d' b g d | g,16 d g b d' b g d | g,16 d g b d' b g d |
        d,16 a, fis a c' a fis a, | d,16 a, fis a c' a fis a, | d,16 a, fis a c' a fis a, | d,16 a, fis a c' a fis a, |
        g,16 d g b d' b g d | g,16 d g b d' b g d | g,16 d g b d' b g d | g,16 d g b d' b g d |
        g,16 d g b d' b g d | d,16 a, fis c' g, d g b | d,16 a, fis a c' a fis a, | g,16 d g b d, a, fis c' |
        g,16 d g b d' b g d | g,16 d g b d' b g d | d,16 a, fis c' g, d g b | g,16 d g b d' b g d |
        d,16 a, fis c' g, d g b | g,16 d g b d' b g d | d,16 a, fis c' g, d g b | g,16 d g b d, a, fis c' |
        <g, d g>4 r4"""),
    # Concert : la souris trottine dans l'introduction, le chant piqué puis en octaves, « trop noir » tout bas
    # sur un accord sombre, « trop chaud » éclatant, et la souris se sauve dans la coda
    10: dict(intro=8, pedale=True,
      md=r"""
        g''16\p a'' b'' c''' d'''8-. r8 | d'''16 c''' b'' a'' g''8-. r8 | g'16\< a' b' c'' d'' e'' fis'' g''\! | <d'' fis'' a'' d'''>4\f-> r4 |
        g''8-.\mf g''-. g''-. a''-. | <b' d'' g''>4 <g' b' d''>4 | g''8-. g''-. g''-. a''-. | <b' d'' g''>4 <g' b' d''>4 |
        <a'' c'''>8( <g'' b''> <fis'' a''> <g'' b''>) | <a'' c'''>8( <g'' b''>) <fis'' a''>4 | c'''16 d''' b'' c''' a'' g'' b'' a'' | c'''16 d''' b'' c''' <fis'' a''>4 |
        <g' g''>8\f <g' g''> <g' g''> <a' a''> | <g' b' d'' g''>4 <d' g' b' d''>4 | <g' g''>8 <g' g''> <g' g''> <a' a''> | <g' b' d'' g''>4 <d' g' b' d''>4 |
        <g' g''>8 <g' g''> <g' g''> <g' g''> | <a' c'' fis'' a''>4 <g' g''>8 <g' g''> | <a' a''>8 <g' g''> <a' a''> <d'' d'''> | <g' b' d'' g''>4 <d'' fis'' a'' d'''>4 |
        <g' b' d'' g''>4 g'8-.\p g'-. | g'8-. g'-. g'-. g'-. | <c' fis' a'>4 g'8-. g'-. | g'8-.\> g'-. g'-. g'-.\! |
        <c' ees' a'>4\pp g''8-.\mf g''-. | g''8-. g''-. g''-. g''-. | <c'' fis'' a''>4 g''8-. g''-. | <b' g''>8\< <b' g''> <c'' a''> <fis'' d'''>\! |
        <g'' b'' d''' g'''>4\ff r4 |
        g'''16\p d''' b'' g'' d'' b' g' d' | r4 <c'' d'' fis''>4-. | <b' d'' g''>4-. r4""",
      mg=r"""
        r4 <b d' g'>8-. r8 | r4 <b d' g'>8-. r8 | g,8 b, d g | <d, a, d>4-> r4 |
        g,8-. <b d'>-. d-. <b d'>-. | g,8-. <b d'>-. d-. <b d'>-. | g,8-. <b d'>-. d-. <b d'>-. | g,8-. <b d'>-. d-. <b d'>-. |
        d8 <fis c'> a, <fis c'> | d8 <fis c'> a, <fis c'> | d8 <fis c'> a, <fis c'> | d8 <fis c'> d,4 |
        <g,, g,>8 <d g b> <d, d> <d g b> | <g,, g,>8 <d g b> <d, d> <d g b> | <g,, g,>8 <d g b> <d, d> <d g b> | <g,, g,>8 <d g b> <d, d> <d g b> |
        <g,, g,>8 <d g b> <d, d> <d g b> | <d, d>8 <fis a c'> <g,, g,> <g b d'> | <d, d>8 <fis a c'> <a,, a,> <fis a c'> | <g,, g,>4 <d, d>4 |
        <g,, g,>4 r4 | g8-. r d-. r | <d a>4 g8-. r | g8-. r d-. r |
        <fis, fis>4 <g, g>8-. r | g8-. <b d'>-. d-. <b d'>-. | <d a c'>4 <g b d'>8-. r | <g, g>4 <d, d>4 |
        <g,, g,>4 r4 |
        g,4 r4 | r4 <d, d>4-. | <g,, g,>4-. r4"""),
  },
)
