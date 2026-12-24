// La chasse aux mots : les grandes missions, pour un niveau de 9 à 12 ans (du CM1 à la 6e). Chargé après mots.js ; relu par verifier.js.
//
// Types de questions
//   trous  : une phrase à plusieurs trous, qu'on vérifie d'un coup   { texte, aides: [une par trou] }
//            dans le texte, {bon|faux|faux} : la première écriture est la bonne ; toutes les autres sont fausses dans cette phrase
//   faute  : une seule faute se cache dans la phrase                 { texte, indice, aide }
//            {faute>bon|faux} : le mot mal écrit, sa bonne écriture, puis d'autres mauvaises. Tous les autres mots sont justes.
//   dictee : écrire un mot avec les lettres, d'après sa définition   { ecrit, sens, plus: [lettres en trop], aide }
// `s` (à la mission ou à la question) : le savoir de joueurs/francais.js que la question fait travailler ; sans lui, seul le niveau du jeu suit.
(function (racine) {
  'use strict';
  var Mots = typeof module !== 'undefined' && module.exports ? require('./mots.js') : racine.Mots;

  function T(texte) { return { t: 'trous', texte: texte, aides: [].slice.call(arguments, 1) }; }
  function F(texte, s, indice, aide) { return { t: 'faute', texte: texte, s: s, indice: indice, aide: aide }; }
  function D(ecrit, plus, sens, aide) { return { t: 'dictee', ecrit: ecrit, plus: plus.split(' '), sens: sens, aide: aide }; }

  var SUJET = 'Prends chaque verbe et demande-toi qui fait l’action.', FAMILLE = 'Cherche une lettre muette, et pense à un mot de la même famille.', JUMEAU = 'Cherche un petit mot qui a un jumeau : il se dit pareil, mais s’écrit autrement.';
  var SEPT = ' est l’un des sept noms en -ou qui prennent un x : bijou, caillou, chou, genou, hibou, joujou, pou.';

  Mots.M[9] = [
    { id: 'jumeaux2', titre: 'Les jumeaux malins', icone: 'pigeon', s: 'homo2', consigne: 'Complète la phrase. Remplace dans ta tête : « ou bien », « mes », « avait »…', q: [
      T('Dis-moi {où|ou} tu ranges {mes|mais} gants.', '« où » avec un accent montre un lieu. On ne peut pas dire « ou bien ».', '« mes gants » : on peut dire « tes gants ».'),
      T('{Ce|Se} matin, le chat {se|ce} lave devant la porte.', '« ce matin » : « ce » est devant un nom, il le montre.', '« se lave » : « se » est devant un verbe. On peut dire « je me lave ».'),
      T('La clé ? Papa {l’a|la|là} posée {là|la|l’a}, sur la table.', '« l’a posée » : on peut dire « l’avait posée ».', '« là » avec un accent veut dire « à cet endroit ».'),
      T('Il {peut|peu} venir un {peu|peut} plus tard.', '« il peut » : on peut dire « il pouvait ». C’est le verbe pouvoir.', '« un peu » : c’est une petite quantité.'),
      T('{On|Ont} voit la maison {où|ou} ils {ont|on} grandi.', '« on voit » : on peut dire « il voit ».', '« où » avec un accent : c’est le lieu, la maison.', '« ils ont grandi » : on peut dire « ils avaient grandi ».'),
      T('Les poules {se|ce} cachent, {mais|mes} le renard {est|et} loin.', '« se cachent » : « se » est devant un verbe.', '« mais » : on peut dire « pourtant ».', '« est loin » : on peut dire « était loin ».')
    ], plus: [
      T('Veux-tu {ce|se} livre {ou|où} celui-là ?', '« ce livre » : « ce » est devant un nom, il le montre.', '« ou » sans accent : on peut dire « ou bien celui-là ».'),
      T('Elle {a|à} oublié {son|sont} sac {à|a} l’école.', '« elle a oublié » : on peut dire « elle avait oublié ».', '« son sac » : on peut dire « mon sac ».', '« à l’école » : on ne peut pas dire « avait l’école ». Il faut l’accent.'),
      T('Il voudrait sortir, {mais|mes} il pleut {là|la|l’a} où il habite.', '« mais » : on peut dire « pourtant ».', '« là » avec un accent veut dire « à cet endroit ».')
    ] },

    { id: 'chaine', titre: 'La chaîne des accords', icone: 'cle', s: 'accordsv', consigne: 'Accorde chaque mot. Cherche d’abord avec quel nom il va.', q: [
      T('Le chien des voisins {aboie|aboient} quand il {entend|entendent} les facteurs.', 'Qui aboie ? Le chien, un seul. « des voisins » dit seulement à qui il est.', 'Qui entend ? « il », le chien : c’est un singulier.'),
      T('Au fond du jardin {poussent|pousse} des roses {blanches|blanche|blancs}.', 'Le sujet est après le verbe. Qu’est-ce qui pousse ? Des roses : pluriel.', '« blanches » va avec « roses » : féminin pluriel.'),
      T('La boîte de chocolats {est|sont} {vide|vides}.', 'Qu’est-ce qui est vide ? La boîte, une seule. « de chocolats » dit quelle boîte.', '« vide » va avec « la boîte » : singulier.'),
      T('Ces vieilles maisons {paraissent|paraît} {abandonnées|abandonnée|abandonnés}.', 'Qu’est-ce qui paraît ? « Ces vieilles maisons » : pluriel.', '« abandonnées » va avec « maisons » : féminin pluriel.'),
      T('Les enfants que je {garde|gardent} {jouent|joue} dehors.', 'Qui garde ? « je », pas « les enfants ».', 'Qui joue ? Les enfants : pluriel.'),
      T('Je les {vois|voient} passer tous les {matins|matin}.', 'Qui voit ? « je ». Le petit mot « les » n’est pas le sujet.', '« tous les » annonce un pluriel : les matins.')
    ], plus: [
      T('Tout le monde {attend|attendent} les grandes {vacances|vacance}.', '« Tout le monde », c’est beaucoup de gens, mais le verbe reste au singulier.', '« les grandes » annonce un pluriel : vacances.'),
      T('Où {dorment|dort} les petits {hérissons|hérisson} en hiver ?', 'Le sujet est après le verbe. Qui dort ? Les petits hérissons : pluriel.', '« les petits » annonce un pluriel : hérissons.'),
      T('Mes sœurs et mon frère {sont|est} très {fatigués|fatiguées|fatigué}.', 'Plusieurs personnes ensemble : le verbe est au pluriel.', 'Des filles et un garçon ensemble : on accorde au masculin pluriel.')
    ] },

    { id: 'doubles', titre: 'Une ou deux lettres ?', icone: 'tasse', consigne: 'Écris le mot avec les lettres. Attention, il y en a en trop : quelle lettre est double ?', q: [
      D('carotte', 'r o', 'Un long légume orange, que le lapin adore.', 'Un seul r, mais deux t : carotte.'),
      D('adresse', 'd é', 'Le numéro, la rue et la ville où tu habites.', 'Un seul d, mais deux s : adresse. C’est en anglais qu’il y a deux d !'),
      D('colline', 'n o', 'Une petite montagne toute ronde.', 'Deux l, mais un seul n : colline.'),
      D('courrier', 'l é', 'Les lettres que le facteur apporte.', 'Deux r au milieu : courrier. Et pourtant, courir n’en a qu’un !'),
      D('assiette', 'c é', 'On mange dedans, elle est toute plate ou bien creuse.', 'Deux s pour ne pas entendre « z », et deux t : assiette.'),
      D('appeler', 'l é', 'Téléphoner à quelqu’un, ou crier son nom pour qu’il vienne.', 'Deux p, mais un seul l : appeler. Le l se double quand on entend « è » : j’appelle.')
    ], plus: [
      D('personne', 's a', 'Un homme, une femme ou un enfant : c’est une…', 'Un seul s, mais deux n : personne.'),
      D('raquette', 'c k', 'On s’en sert pour renvoyer la balle au tennis.', 'qu au milieu, puis deux t : raquette.'),
      D('mammouth', 't a', 'Un cousin de l’éléphant, tout poilu, disparu depuis longtemps.', 'Deux m au milieu, et th à la fin : mammouth.')
    ] },

    { id: 'pluriels', titre: 'Les pluriels rebelles', icone: 'escargot', consigne: 'Choisis les bons pluriels. Attention aux exceptions !', q: [
      T('Les {chevaux|chevals|chevaus} tirent les {traîneaux|traîneaus|traînaux}.', '« cheval » finit par -al : au pluriel, -aux.', '« traîneau » finit par -eau : on ajoute un x.'),
      T('On a vu deux {carnavals|carnavaux} et des {feux|feus} d’artifice.', '« carnaval » est une exception, comme bal et festival : on ajoute un s.', '« feu » finit par -eu : on ajoute un x.'),
      T('Dans le garage, il y a des {pneus|pneux} et des {clous|cloux}.', '« pneu » est une exception, comme bleu : il prend un s.', '« clou » suit la règle des noms en -ou : on ajoute un s.'),
      T('Elle s’est fait mal aux {genoux|genous} sur des {cailloux|caillous}.', '« genou »' + SEPT, '« caillou »' + SEPT),
      T('Les {travaux|travails} durent, avec mille {détails|détaux} à régler.', '« travail » est une exception, comme vitrail et corail : -aux au pluriel.', '« détail » suit la règle des noms en -ail : on ajoute un s.'),
      T('Il ouvre les {yeux|œils} et voit deux {hiboux|hibous}.', '« œil » change complètement : un œil, des yeux.', '« hibou »' + SEPT)
    ], plus: [
      T('Les {animaux|animals} de la ferme ont peur des {bals|baux} du village.', '« animal » finit par -al : au pluriel, -aux.', '« bal » est une exception, comme carnaval et festival : on ajoute un s.'),
      T('Elle a les yeux {bleus|bleux} et les {cheveux|cheveus} noirs.', '« bleu » est une exception, comme pneu : il prend un s.', '« cheveu » finit par -eu : on ajoute un x.'),
      T('Les {souris|souriss} ont rongé tous les {noyaux|noyaus}.', 'Un nom qui finit déjà par s ne change pas au pluriel.', '« noyau » finit par -au : on ajoute un x.')
    ] },

    { id: 'finales', titre: 'Le son « é » en fin de verbe', icone: 'nez', s: 'erinf', consigne: 'Complète la phrase. Le truc : remplace par vendre, vendu, vendez ou vendait.', q: [
      T('Je vais {préparer|préparé|préparez} le gâteau que tu m’as {demandé|demander|demandez}.', '« Je vais vendre » : c’est l’infinitif, -er.', '« tu m’as vendu » : c’est le participe passé, -é.'),
      T('Vous {rangez|ranger|rangé} vos affaires avant de {jouer|joué|jouez}.', '« Vous vendez » : avec vous, -ez.', '« avant de vendre » : c’est l’infinitif, -er.'),
      T('Autrefois, on {allumait|allumer|allumé} des bougies pour {éclairer|éclairé|éclairait} la maison.', '« on vendait » : c’est l’imparfait, -ait.', '« pour vendre » : c’est l’infinitif, -er.'),
      T('Les invités sont {arrivés|arrivaient|arriver} pendant que maman {cuisinait|cuisiner|cuisiné}.', '« sont vendus » : c’est le participe passé, au pluriel comme « les invités ».', '« maman vendait » : c’est l’imparfait, -ait.'),
      T('Tu peux {emporter|emporté|emportez} le livre {posé|poser|posez} sur la table.', '« Tu peux vendre » : c’est l’infinitif, -er.', '« le livre vendu » : c’est le participe passé, -é.'),
      T('Si vous {cherchez|chercher|cherché} bien, vous allez {trouver|trouvé|trouvez}.', '« vous vendez » : avec vous, -ez.', '« vous allez vendre » : c’est l’infinitif, -er.')
    ], plus: [
      T('Sans {regarder|regardé|regardait}, il a {traversé|traverser|traversait} la rue.', '« sans vendre » : c’est l’infinitif, -er.', '« il a vendu » : c’est le participe passé, -é.'),
      T('Elle {dessinait|dessiner|dessiné} des fleurs, puis elle les {découpait|découper|découpé}.', '« elle vendait » : c’est l’imparfait, -ait.', '« elle les vendait » : c’est l’imparfait, -ait.'),
      T('Il est interdit de {marcher|marché|marchez} sur la pelouse {mouillée|mouiller|mouillé}.', '« interdit de vendre » : c’est l’infinitif, -er.', '« la pelouse vendue » : c’est le participe passé, au féminin.')
    ] },

    { id: 'fautes', titre: 'La chasse aux fautes', icone: 'renard', consigne: 'Une seule faute se cache dans cette phrase. Touche le mot mal écrit.', q: [
      F('Les petits chats {dort>dorment|dormes|dors} dans le panier.', 'accordsv', SUJET, 'Qui dort ? Les petits chats : pluriel, donc -ent.'),
      F('Hier, nous avons {manger>mangé|mangés|mangeait} chez ma tante.', 'erinf', 'Cherche un verbe qui finit par le son « é », et remplace-le par vendre ou vendu.', '« Nous avons vendu » : c’est le participe passé, -é. Avec avoir, il ne s’accorde pas avec « nous ».'),
      F('Elle a mis {sont>son|sons} manteau et ses gants.', 'homo1', JUMEAU, 'On peut dire « mon manteau » : on écrit son.'),
      F('Il fait trop {froit>froid|froi|froie} pour sortir sans bonnet.', 'muettes', FAMILLE, 'Dans froide, on entend le d : froid.'),
      F('Demain, tu {viendra>viendras|viendrat|viendrats} avec tes patins.', 'futur', SUJET, 'Le sujet est « tu » : au futur, le verbe finit par -as.'),
      F('Les feuilles {mort>mortes|morts|morte} tombent des arbres.', 'accord', 'Cherche les adjectifs. Avec quel nom vont-ils ?', '« mortes » va avec « feuilles » : féminin pluriel.')
    ], plus: [
      F('Je ne sais pas {ou>où|houx} sont mes lunettes.', 'homo2', JUMEAU, 'On parle d’un lieu, et on ne peut pas dire « ou bien » : où, avec un accent. Le houx, c’est un arbuste qui pique.'),
      F('Le vent {soufle>souffle|souffles} sur les toits du village.', '', 'Cherche un mot où il manque une lettre.', 'souffle prend deux f, comme souffler et essouffler. Et le sujet est « le vent » : pas de s.'),
      F('Nous {mangons>mangeons|mangeont} des pommes au goûter.', 'present', 'Lis chaque mot à voix haute, comme il est écrit.', 'Devant o, il faut ge pour entendre « j » : nous mangeons.'),
      F('Ma cousine est {parti>partie|partis} en vacances à la mer.', 'ppetre', 'Cherche le verbe. Il est au passé composé : avec être ou avoir ?', 'Avec être, on accorde avec le sujet : « ma cousine », féminin singulier.')
    ] },

    { id: 'avecetre', titre: 'Avec être, on accorde', icone: 'escalier', s: 'ppetre', consigne: 'Avec être, le participe s’accorde avec le sujet. Trouve chaque sujet.', q: [
      T('Ma mère est {partie|parti|parties} tôt et mes frères sont {restés|resté|restées}.', 'Le sujet est « ma mère » : féminin singulier.', 'Le sujet est « mes frères » : masculin pluriel.'),
      T('Les filles sont {montées|montés|montée} dans l’arbre et Tom est {tombé|tombée|tombés}.', 'Le sujet est « les filles » : féminin pluriel.', 'Le sujet est « Tom » : masculin singulier.'),
      T('Les clés ont été {perdues|perdus|perdu}, puis {retrouvées|retrouvés|retrouvé}.', '« ont été », c’est encore le verbe être. Sujet « les clés » : féminin pluriel.', 'C’est toujours « les clés » : féminin pluriel.'),
      T('Lina et sa sœur sont {venues|venus|venue} avec leur cousin, qui est {resté|restés|restée}.', 'Qui est venu ? Lina et sa sœur : féminin pluriel. Le cousin n’est pas dans le sujet.', '« qui », c’est le cousin : masculin singulier.'),
      T('La porte est {ouverte|ouvert|ouvertes} et les volets sont {fermés|fermé|fermées}.', 'Le sujet est « la porte » : féminin singulier.', 'Le sujet est « les volets » : masculin pluriel.'),
      T('Zoé dit : « Je suis {née|né|nés} en mai, et mes deux frères sont {nés|né|nées} en juin. »', '« Je », ici, c’est Zoé, une fille : féminin singulier.', 'Le sujet est « mes deux frères » : masculin pluriel.')
    ], plus: [
      T('Les lettres sont {arrivées|arrivés|arrivée}, mais le colis est {perdu|perdue|perdus}.', 'Le sujet est « les lettres » : féminin pluriel.', 'Le sujet est « le colis » : masculin singulier.'),
      T('Toutes les fenêtres sont {restées|restés|restée} {ouvertes|ouverts|ouverte}.', 'Le sujet est « toutes les fenêtres » : féminin pluriel.', '« ouvertes » va aussi avec « fenêtres » : féminin pluriel.'),
      T('Mes tantes et mon oncle sont {repartis|reparties|reparti} et la maison est {fermée|fermé|fermées}.', 'Des femmes et un homme ensemble : masculin pluriel.', 'Le sujet est « la maison » : féminin singulier.')
    ] },

    { id: 'jumeaux3', titre: 'Les jumeaux diaboliques', icone: 'serpent', s: 'homo3', consigne: 'Complète la phrase. Change la personne dans ta tête : je me, mes, je m’en…', q: [
      T('{C’est|S’est|Ces} mon frère : il {s’est|c’est|ces} blessé au genou.', '« C’est mon frère » : on peut dire « cela est mon frère ».', '« il s’est blessé » : on peut dire « je me suis blessé ».'),
      T('{Ces|Ses|C’est} nuages-là {sont|son} bien noirs.', '« ces nuages-là » : on les montre du doigt.', '« sont » : on peut dire « étaient ».'),
      T('Les voisins ont vendu {leur|leurs} maison et je {leur|leurs} ai dit au revoir.', '« leur maison » : une seule maison, pas de s.', 'Devant un verbe, « leur » veut dire « à eux » : jamais de s.'),
      T('Ils rangent {leurs|leur} jouets {sans|s’en|sent} bruit.', '« leurs jouets » : il y a plusieurs jouets, donc un s.', '« sans » : c’est le contraire de « avec ».'),
      T('{Quand|Quant|Qu’en} il pleut, elle {s’en|sans|sent} va.', '« quand » : on peut dire « lorsque ».', '« elle s’en va » : on peut dire « je m’en vais ».'),
      T('Léa n’a pas reconnu {ses|ces|c’est} propres chaussures : {c’est|s’est|ses} drôle !', '« ses propres chaussures », ce sont les siennes. On peut dire « mes propres chaussures ».', '« c’est drôle » : on peut dire « cela est drôle ».')
    ], plus: [
      T('Il {sent|sans|s’en} le bon gâteau, mais il {s’en|sent|sans} prive.', '« il sent » : on peut dire « il sentait ». C’est le verbe sentir.', '« il s’en prive » : on peut dire « je m’en prive ».'),
      T('{Quant|Quand|Qu’en} à moi, je {sais|c’est|ses} déjà nager.', '« quant à moi » : on peut dire « pour ma part ». Avec un t, toujours suivi de « à ».', '« je sais » : on peut dire « je savais ». C’est le verbe savoir.'),
      T('{C’est|S’est|Ces} ici que le lion {s’est|c’est|ces} endormi.', '« C’est ici » : on peut dire « cela est ici ».', '« il s’est endormi » : on peut dire « je me suis endormi ».')
    ] },

    { id: 'cachees', titre: 'Les lettres cachées', icone: 'champignon', consigne: 'Écris le mot avec les lettres. Certaines lettres ne s’entendent pas !', q: [
      D('temps', 'a n', 'Il passe, seconde après seconde, et l’horloge le compte.', 'temps cache un p et un s. On entend le p dans temporel, de la même famille.'),
      D('doigt', 's e', 'Tu en as cinq à chaque main.', 'doigt cache un g et un t. On retrouve le g dans digital, comme une empreinte digitale.'),
      D('automne', 'n o', 'La saison où les feuilles tombent.', 'automne : m puis n à la fin. Le m ne s’entend pas.'),
      D('compter', 'n é', 'Dire les nombres dans l’ordre : un, deux, trois…', 'compter cache un p, comme compte et comptable. Sans p, conter veut dire raconter.'),
      D('corps', 't e', 'La tête, le ventre, les bras, les jambes : tout ça ensemble.', 'corps cache un p et un s. On entend le p dans corporel. Et le s reste, même au singulier.'),
      D('rythme', 'i e', 'Il fait taper du pied quand on écoute de la musique.', 'rythme : un y, puis th. Il n’y a qu’un seul h, après le t.')
    ], plus: [
      D('sept', 'a e', 'Le nombre de jours d’une semaine.', 'sept cache un p. On l’entend dans septembre, le septième mois des premiers Romains.'),
      D('hiver', 'y e', 'La saison la plus froide.', 'hiver commence par un h muet, comme hiberner, de la même famille.'),
      D('poids', 't e', 'On le mesure avec une balance.', 'poids finit par ds. Le petit pois du jardin, lui, n’a pas de d.'),
      D('longtemps', 'a n', 'Pendant de longues heures, ou de longues années.', 'longtemps, c’est long et temps accrochés : on garde le g, le p et le s.')
    ] },

    { id: 'adverbes', titre: 'Les mots en -ment', icone: 'girafe', s: 'adverbes', consigne: 'Retrouve d’abord l’adjectif : finit-il par -ant, par -ent, ou autrement ?', q: [
      T('Elle parle anglais {couramment|courament|couremment}, mais {lentement|lentemment|lantement}.', '« courant » finit par -ant : -amment, avec deux m.', '« lent » est une exception : on part du féminin, lente, et on ajoute -ment.'),
      T('Il attend {patiemment|patiamment|patiement} et répond {poliment|poliement|polimment}.', '« patient » finit par -ent : -emment, même si on entend « a ».', '« poli » finit par une voyelle : poli et -ment, sans e entre les deux.'),
      T('Il pleut {abondamment|abondemment|abondament} et le vent souffle {violemment|violamment|violament}.', '« abondant » finit par -ant : -amment.', '« violent » finit par -ent : -emment, même si on entend « a ».'),
      T('Elle ferme {doucement|doucemment|doussement} la porte et sort {vivement|vivemment|vifment}.', 'On part du féminin, douce, et on ajoute -ment. Un seul m.', 'On part du féminin, vive, et on ajoute -ment. Un seul m.'),
      T('Il a {récemment|récamment|récement} appris à nager {rapidement|rapidemment|rapidment}.', '« récent » finit par -ent : -emment, avec deux m.', 'On part du féminin, rapide, et on ajoute -ment. Un seul m.'),
      T('{Évidemment|Évidamment|Évidament}, il a {vraiment|vraiement|vraimment} froid.', '« évident » finit par -ent : -emment, même si on entend « a ».', '« vrai » finit par une voyelle : vrai et -ment, sans e entre les deux.')
    ], plus: [
      T('Ils marchent {prudemment|prudamment|prudament} dans la nuit {complètement|complètemment|complétment} noire.', '« prudent » finit par -ent : -emment, même si on entend « a ».', 'On part du féminin, complète, et on ajoute -ment. Un seul m.'),
      T('Les enfants jouent {bruyamment|bruyemment|bruyament}, mais {gentiment|gentilment|gentillement}.', '« bruyant » finit par -ant : -amment, avec deux m.', '« gentil » est une exception : gentiment, sans l.')
    ] },

    { id: 'avecavoir', titre: 'Avec avoir, cherche avant', icone: 'panier', s: 'ppavoir', consigne: 'Avec avoir : pose la question « quoi ? ». Si la réponse est avant le verbe, on accorde avec elle.', q: [
      T('J’ai {cueilli|cueillies|cueillis} des pommes et je les ai {mangées|mangé|mangés}.', 'J’ai cueilli quoi ? Des pommes : c’est après le verbe, donc pas d’accord.', 'J’ai mangé quoi ? « les », les pommes : c’est avant, on accorde au féminin pluriel.'),
      T('Les pommes que j’ai {cueillies|cueilli|cueillis} étaient {mûres|mûrs|mûre}.', 'J’ai cueilli quoi ? « que », les pommes : c’est avant, on accorde au féminin pluriel.', '« mûres » va avec « les pommes » : féminin pluriel.'),
      T('Elles ont {chanté|chantées|chantés}, puis elles sont {rentrées|rentré|rentrés}.', 'Avec avoir, on n’accorde jamais avec le sujet : chanté.', 'Avec être, on accorde avec le sujet « elles » : féminin pluriel.'),
      T('La lettre ? Je l’ai {écrite|écrit|écrites} hier et je l’ai {postée|posté|postés}.', 'J’ai écrit quoi ? « l’ », la lettre : c’est avant, on accorde au féminin singulier.', 'J’ai posté quoi ? « l’ », la lettre, encore avant : féminin singulier.'),
      T('Quels livres as-tu {lus|lu|lues}, et quelle histoire as-tu {préférée|préféré|préférés} ?', 'Tu as lu quoi ? « Quels livres » : c’est avant, masculin pluriel.', 'Tu as préféré quoi ? « quelle histoire » : c’est avant, féminin singulier.'),
      T('Nous avons {vu|vus|vues} les oiseaux que le chat a {réveillés|réveillé|réveillées}.', 'Nous avons vu quoi ? Les oiseaux : c’est après, donc pas d’accord.', 'Le chat a réveillé quoi ? « que », les oiseaux : c’est avant, masculin pluriel.')
    ], plus: [
      T('Mes sœurs ont {reçu|reçues|reçus} des cartes et les ont {gardées|gardé|gardés}.', 'Elles ont reçu quoi ? Des cartes : c’est après, donc pas d’accord.', 'Elles ont gardé quoi ? « les », les cartes : c’est avant, féminin pluriel.'),
      T('La chanson que tu as {apprise|appris|apprises} est très {belle|beau|belles}.', 'Tu as appris quoi ? « que », la chanson : c’est avant, féminin singulier.', '« belle » va avec « la chanson » : féminin singulier.'),
      T('Ces photos, nous les avons {prises|pris|prise} quand nous avons {visité|visités|visitées} Lyon.', 'Nous avons pris quoi ? « les », les photos : c’est avant, féminin pluriel.', 'Nous avons visité quoi ? Lyon : c’est après, donc pas d’accord.')
    ] },

    { id: 'grandedictee', titre: 'La dictée de Pépin', icone: 'sapin', consigne: 'La dictée de Pépin ! Tous les pièges sont mélangés : relis tout avant de vérifier.', q: [
      T('Ce matin, les écureuils {ont|on} {ramassé|ramasser|ramassés} des noisettes et les ont {cachées|caché|cachés}.', '« ils ont ramassé » : on peut dire « avaient ».', 'Ils ont ramassé quoi ? Des noisettes : c’est après, donc -é tout simple.', 'Ils ont caché quoi ? « les », les noisettes : c’est avant, féminin pluriel.'),
      T('Le vent {soufflait|soufflé|souffler} si fort que les branches {pliaient|pliait} {sans|s’en|sent} casser.', '« le vent vendait » : c’est l’imparfait, -ait.', 'Qu’est-ce qui pliait ? Les branches : pluriel, -aient.', '« sans » : c’est le contraire de « avec ».'),
      T('Pépin {s’est|c’est|ces} {glissé|glisser|glissée} sous les feuilles {mortes|morte|morts}.', '« il s’est glissé » : on peut dire « je me suis glissé ».', '« il s’est rendu » : c’est le participe passé, au masculin singulier comme Pépin.', '« mortes » va avec « les feuilles » : féminin pluriel.'),
      T('Il {a|à} {neigé|neiger|neigés} toute la nuit, et les traces que Pépin a {laissées|laissé|laissés} {ont|on} disparu.', '« Il a neigé » : on peut dire « avait ».', '« Il a vendu » : c’est le participe passé, -é.', 'Pépin a laissé quoi ? « que », les traces : c’est avant, féminin pluriel.', '« les traces ont disparu » : on peut dire « avaient ».'),
      T('Ces noisettes, {où|ou} les a-t-il {rangées|rangé|ranger} ? Il {cherche|cherches|cherchent} {patiemment|patiamment|patiement}.', '« où » avec un accent : on cherche un lieu.', 'Il a rangé quoi ? « les », les noisettes : c’est avant, féminin pluriel.', 'Qui cherche ? « il » : -e.', '« patient » finit par -ent : -emment.'),
      T('La plus grosse noisette est {retrouvée|retrouvé|retrouver} : elle {était|étaient|été} {là|la|l’a}, {sous|sou|sout} son nez !', 'Avec être, on accorde avec « noisette » : féminin singulier.', '« elle » est un singulier, et c’est l’imparfait : -ait.', '« là » avec un accent veut dire « à cet endroit ».', '« sous » finit par un s muet, comme dans dessous.')
    ], plus: [
      T('Les provisions {sont|son} {rentrées|rentrés|rentrer} : les écureuils {peuvent|peut|peux} {se|ce} reposer.', '« sont » : on peut dire « étaient ».', 'Avec être, on accorde avec « les provisions » : féminin pluriel.', 'Qui peut ? Les écureuils : pluriel.', '« se reposer » : « se » est devant un verbe.'),
      T('La chouette que Pépin a {entendue|entendu|entendus} {chassait|chasser|chassaient} {tout|tous} près du chêne.', 'Pépin a entendu quoi ? « que », la chouette : c’est avant, féminin singulier.', 'Qui chassait ? La chouette, une seule : -ait.', '« tout près » : on peut dire « très près ». Ce « tout »-là ne change pas.')
    ] }
  ];

  // le niveau où chaque mission s'aborde d'habitude (choisi par nous, d'après les âges de joueurs/francais.js)
  var AGES = { jumeaux2: 9, chaine: 9.2, doubles: 9.4, pluriels: 9.6, finales: 9.8, fautes: 10.1, avecetre: 10.4, jumeaux3: 10.7, cachees: 11, adverbes: 11.4, avecavoir: 11.8, grandedictee: 12.2 };
  Mots.AGES[9] = Mots.M[9].map(function (m) { return AGES[m.id]; });

  // {bon|faux} devient { bon, choix } ; le reste est du texte
  Mots.morceaux = function (q) {
    return q.texte.split(/(\{[^}]*\})/).filter(Boolean).map(function (x) {
      if (x.charAt(0) !== '{') return x; var y = x.slice(1, -1).split('>'), l = y.pop().split('|'); return { faute: y[0] || '', bon: l[0], choix: l };
    });
  };
  Mots.pleine = function (q) { return Mots.morceaux(q).map(function (x) { return x.bon || x; }).join(''); };
  if (typeof module !== 'undefined' && module.exports) module.exports = Mots;
})(typeof window !== 'undefined' ? window : this);
