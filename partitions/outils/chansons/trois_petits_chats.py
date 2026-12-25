# Trois p'tits chats
# Une comptine en chaîne : la dernière syllabe de chaque mot commence le suivant (chats, chapeau d'paille, paillasson, somnambule…).
# Chaque strophe a deux maillons : le premier monte (trois syllabes), le second redescend (quatre syllabes).
# Le jeu de mots ne se traduit pas : les autres langues disent le sens de chaque maillon, sur les mêmes notes.

def A(t, fin=None, nom=False):       # « Trois p'tits chats, trois p'tits chats, trois p'tits chats, chats, chats, » (nom : la majuscule reste)
    u = t if nom else t[0].lower() + t[1:]
    return ', '.join([t, u, u] + [fin or t.split()[-1]] * 2) + ','

STROPHES = [
  dict(
    fr=A("Trois p'tits chats") + " | cha- peau d'pail- le, cha- peau d'pail- le, cha- peau d'paille, paille, paille.",
    en=A("Three small cats") + " | hat made of straw, hat made of straw, hat made of straw, straw.",
    it=A("Tre gat- tin", 'tin') + " | cap- pel- li- no, cap- pel- li- no, cap- pel di pa- glia.",
    lb=A("Ka- zen dräi", nom=True) + " | en Hutt aus Stréi, en Hutt aus Stréi, en Hutt aus Stréi, Stréi.",
    de=A("Kätz- chen drei", nom=True) + " | ein Hut aus Stroh, ein Hut aus Stroh, ein Hut aus Stroh, Stroh.",
    zh="三 只 猫， 三 只 猫， 三 只 猫， 猫， 猫， | 一 顶 草 帽， 一 顶 草 帽， 一 顶 草 帽， 帽。"),
  dict(
    fr=A("Pail- las- son", 'son') + " | som- nam- bu- le, som- nam- bu- le, som- nam- bule, bule, bule.",
    en=A("A door- mat", 'mat') + " | walks in his sleep, walks in his sleep, walks in his sleep, sleep.",
    it=A("Zer- bi- no", 'no') + " | son- nam- bu- lo, son- nam- bu- lo, son- nam- bu- lo, lo.",
    lb=A("Pail- las- son", 'son', nom=True) + " | wan- delt am Schlof, wan- delt am Schlof, wan- delt am Schlof, Schlof.",
    de=A("Fuß- mat- te", 'te', nom=True) + " | wan- delt im Schlaf, wan- delt im Schlaf, wan- delt im Schlaf, Schlaf.",
    zh="擦 鞋 垫， 擦 鞋 垫， 擦 鞋 垫， 垫， 垫， | 梦 游 的 人， 梦 游 的 人， 梦 游 的 人， 人。"),
  dict(
    fr=A("Bul- le- tin", 'tin') + " | tin- ta- ma- rre, tin- ta- ma- rre, tin- ta- marre, marre, marre.",
    en=A("Bul- le- tin", 'tin') + " | such a big noise, such a big noise, such a big noise, noise.",
    it=A("Bol- let- tin", 'tin') + " | che fra- cas- so, che fra- cas- so, che fra- cas- so, so.",
    lb=A("Bul- le- tin", 'tin', nom=True) + " | e Ka- méi- di, e Ka- méi- di, wat e Ka- méi- di~!",
    de=A("Zeug- nis- heft", 'Heft', nom=True) + " | ein gro- ßer Lärm, ein gro- ßer Lärm, ein gro- ßer Lärm, Lärm.",
    zh="成 绩 单， 成 绩 单， 成 绩 单， 单， 单， | 吵 吵 闹 闹， 吵 吵 闹 闹， 吵 吵 闹 闹， 闹。"),
  dict(
    fr=A("Ma- ra- bout", 'bout') + " | bout d'fi- cel- le, bout d'fi- cel- le, bout d'fi- celle, celle, celle.",
    en=A("Ma- ra- bou", 'bou') + " | a piece of string, a piece of string, a piece of string, string.",
    it=A("Ma- ra- bù", 'bù') + " | fil di spa- go, fil di spa- go, fil di spa- go, go.",
    lb=A("Ma- ra- bu", 'bu', nom=True) + " | e Stéck- che Seel, e Stéck- che Seel, e Stéck- che Seel, Seel.",
    de=A("Ma- ra- bu", 'bu', nom=True) + " | ein Stück- chen Schnur, ein Stück- chen Schnur, ein Stück- chen Schnur, Schnur.",
    zh="秃 鹳 鸟， 秃 鹳 鸟， 秃 鹳 鸟， 鸟， 鸟， | 一 小 段 绳， 一 小 段 绳， 一 小 段 绳， 绳。"),
  dict(
    fr=A("Selle de ch'val") + " | ch'val de cour- se, ch'val de cour- se, ch'val de course, course, course.",
    en=A("Sad- dled horse") + " | a fast race- horse, a fast race- horse, a fast race- horse, horse.",
    it=A("La sel- la", 'la') + " | bel ca- val- lo, bel ca- val- lo, ca- val da cor- sa.",
    lb=A("De Sue- del", 'del') + " | d'Renn- päerd, dat leeft, d'Renn- päerd, dat leeft, d'Renn- päerd, dat leeft, leeft.",
    de=A("Sat- tel- zeug", 'Zeug', nom=True) + " | das Renn- pferd läuft, das Renn- pferd läuft, das Renn- pferd läuft, läuft.",
    zh="马 鞍 子， 马 鞍 子， 马 鞍 子， 子， 子， | 赛 跑 的 马， 赛 跑 的 马， 赛 跑 的 马， 马。"),
  dict(
    fr=A("Course à pied") + " | pied à ter- re, pied à ter- re, pied à terre, terre, terre.",
    en=A("Run- ning race") + " | foot on the ground, foot on the ground, foot on the ground, ground.",
    it=A("Cor- sa~a piè") + " | pie- de~a ter- ra, pie- de~a ter- ra, pie- de~a ter- ra, ra.",
    lb=A("Laf zu Fouss", nom=True) + " | Fouss um Bue- dem, Fouss um Bue- dem, de Fouss um Bue- dem.",
    de=A("Dau- er- lauf", 'Lauf', nom=True) + " | Fuß auf der Erd', Fuß auf der Erd', Fuß auf der Erd', Erd'.",
    zh="跑 步 赛， 跑 步 赛， 跑 步 赛， 赛， 赛， | 脚 踏 大 地， 脚 踏 大 地， 脚 踏 大 地， 地。"),
]

CHANSON = dict(
  titre="Trois p'tits chats",
  dessin='🐱',
  origine='fr',
  mesure='2/4',
  levee=1,  # en noires
  tempo=100,  # noires par minute
  tonalite='a \\minor',
  debut=11,  # niveau 1 : « Trois p'tits chats, trois p'tits chats, trois p'tits chats, chats, chats »
  melodie="""
    a8 b8 | c'4 b8 c'8 | a4 c'8 d'8 | e'4 e'4 |
    e'4 e'8 f'8 | e'8 d'8 d'8 e'8 | d'8 c'8 c'8 d'8 | c'4 b4 |
    a4 r4""",
  doigts="1 2 3 2 3 1 3 4 5 5 4 4 5 4 3 3 4 4 3 3 4 3 2 1",
  cinq_doigts="""
    a8 b8 | c'4 b8 c'8 | a4 c'8 d'8 | e'4 e'4 |
    e'4 e'8 e'8 | e'8 d'8 d'8 e'8 | d'8 c'8 c'8 d'8 | c'4 b4 |
    a4 r4""",
  accords="""
    N*1 | Am*2 | Am*2 | Am*1 E*1 | E*2 | E7*2 | Dm*2 | Am*1 E7*1 |
    Am*2""",
  paroles=STROPHES[0],
  couplets=STROPHES[1:],
  niveaux={
    # La main gauche roule : le chant une octave plus haut
    8: dict(pedale=True,
      md=r"""
        a'8\mf b' | c''4 b'8 c'' | a'4 c''8 d'' | e''4 e'' |
        e''4 e''8\f f'' | e''8 d'' d'' e'' | d''8 c'' c'' d'' | c''4\> b'\! |
        a'4\mf r4""",
      mg=r"""
        r4 | a,8 e c e | a,8 e c e | a,8 e gis, e |
        gis,8 e b, e | gis,8 e d e | a,8 f d f | a,8 e gis, e |
        a,8 e <a, c e>4"""),
    # Grands arpèges : le chant en octaves, des accords aux appuis
    9: dict(pedale=True,
      md=r"""
        <a a'>8\mf <b b'> | <c' e' c''>4 <b b'>8 <c' c''> | <a c' a'>4 <c' c''>8 <d' d''> | <e' a' e''>4 <e' gis' e''>4 |
        <e' gis' e''>4 <e' e''>8\f <f' f''> | <e' gis' e''>8 <d' d''> <d' d''> <e' e''> | <d' f' d''>8 <c' c''> <c' c''> <d' d''> | <c' e' c''>4 <b d' b'>4 |
        <a c' a'>4 r4""",
      mg=r"""
        r4 | a,,8 e, a, c | a,,8 e, a, c | a,,8 e, e,8 b, |
        e,,8 b,, e, gis, | e,,8 b,, gis, d | d,8 a, d f | a,,8 e, e,,8 e, |
        a,,8 e, <a,, e, a,>4"""),
    # Concert : les chats arrivent sur la pointe des pattes ; le premier maillon en octaves et en accords sur une basse qui saute,
    # le second tout léger, piqué, qui redescend en se faufilant ; pour finir, un arpège, deux petits pas, une gamme et deux grands accords
    10: dict(tempo=112, intro=8,
      md=r"""
        r4 | e''8-.\p c''-. a'-. e'-. | f''8-. d''-. a'-. f'-. | e''8-. c''-. b'-. gis'-. |
        <e' gis' b' e''>4->\f <a a'>8\mf <b b'> | <c' e' c''>4 <b b'>8 <c' c''> | <a c' a'>4 <c' c''>8 <d' d''> | <e' a' e''>4-> <e' gis' e''>4-> |
        <e' gis' e''>4-> e''8-.\p f''-. | e''8-. d''-. d''-. e''-. | d''8-. c''-. c''-. d''-. | <e' c''>4\< <d' b'>4 |
        <c' a'>4\f\! r4 |
        a'16\mf c'' e'' a'' e'' c'' a' e' | <d' f' a'>8-.\p r8 <d' e' gis'>8-. r8 | a16\< b c' d' e' f' gis' a'\! | <a' c'' e'' a''>4->\ff <a c' e' a'>4->""",
      mg=r"""
        r4 | a,8-. r8 <c e>8-. r8 | d8-. r8 <f a>8-. r8 | e8-. r8 <gis b>8-. r8 |
        <e, e>4-> r4 | a,,8 <a, c e> e,8 <a, c e> | a,,8 <a, c e> e,8 <a, c e> | a,,8 <a, c e> e,,8 <gis, b, e> |
        <e, e>4-> r4 | <gis, d e>8-. r8 <gis, d e>8-. r8 | <a, d f>8-. r8 <a, d f>8-. r8 | <a, c e>4 <e, gis, d>4 |
        <a,, a,>4 r4 |
        <a, e>2 | d,8-. r8 e,8-. r8 | a,,16 b,, c, d, e, f, gis, a, | <a, e a>4-> <a,, e, a,>4->"""),
  },
)
