// Le moulin à mots, de 9 à 12 ans : neuf grands sacs, ce qu'on apprend sur les mots au CM1, au CM2 et en 6e.
// Chaque question porte sa règle (dite quand on a trouvé) et, pour chaque mauvaise réponse, une explication (pq).
// Lu par le jeu (jeu.js) et par le script de contrôle (node verifier.js), qui refait chaque réponse.
(function (racine) {
  'use strict';
  var N = 6;   // questions par série
  function g(s) { return '« ' + s + ' »'; }
  function de(s) { return (/^[aeiouyéèêâîôh]/i.test(s) ? 'd’' : 'de ') + g(s); }
  function maj(s) { return s.charAt(0).toLocaleUpperCase('fr-FR') + s.slice(1); }
  function melanger(t, alea) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(alea() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function brouiller(t, alea) { var m = melanger(t, alea), n = 0; while (m.join('|') === t.join('|') && n++ < 30) m = melanger(t, alea); return m; }

  var SACS = [
    { id: 'dico', titre: 'L’ordre du dictionnaire', quoi: 'Quel mot vient avant l’autre ?', pain: 'baguette' },
    { id: 'morceaux', titre: 'Mots en morceaux', quoi: 'Préfixe, radical et suffixe', pain: 'brioche' },
    { id: 'homo', titre: 'Pareils à l’oreille', quoi: 'ses ou ces ? où ou ou ?', pain: 'tartelette' },
    { id: 'contraire', titre: 'Pareil ou contraire', quoi: 'Contraires, synonymes et sens', pain: 'cookie' },
    { id: 'nuance', titre: 'Du moins au plus', quoi: 'Les nuances des mots', pain: 'bretzel' },
    { id: 'figure', titre: 'Les images des mots', quoi: 'Sens propre et sens figuré', pain: 'croissant' },
    { id: 'racine', titre: 'Les racines des mots', quoi: 'Des mots venus du grec et du latin', pain: 'eclair' },
    { id: 'voyage', titre: 'Les mots voyageurs', quoi: 'D’où viennent nos mots ?', pain: 'galette' },
    { id: 'presque', titre: 'Presque jumeaux', quoi: 'Deux mots qu’on confond', pain: 'gaufre' }
  ];
  // L'âge où chaque sac convient (pour Joueurs.avance).
  var AGES = [9, 9, 9.5, 9.5, 10, 10.5, 11, 11.4, 11.8];

  /* ---------- 1. L'ordre du dictionnaire ---------- */
  // Niveau 1 : la même première lettre ; niveau 2 : les deux mêmes ; niveau 3 : trois lettres et plus, et des mots courts cachés dans de plus longs.
  var DICO = {
    1: [['balai', 'berceau', 'bijou', 'bonbon', 'brioche', 'bulle'], ['cadeau', 'cerise', 'chapeau', 'citron', 'cochon', 'crocodile', 'cuisine', 'cygne'],
      ['farine', 'fenêtre', 'fille', 'flocon', 'forêt', 'fromage', 'fusée'], ['maison', 'merle', 'miel', 'moulin', 'musée'],
      ['panier', 'pelle', 'phare', 'pigeon', 'plume', 'poire', 'prune'], ['sable', 'semaine', 'singe', 'soleil', 'spectacle', 'stylo', 'sucre'],
      ['table', 'tempête', 'tigre', 'tomate', 'train', 'tulipe'], ['gare', 'genou', 'girafe', 'glace', 'gomme', 'grenier', 'guitare'],
      ['laine', 'lettre', 'livre', 'loupe', 'lune'], ['vache', 'velours', 'violon', 'voile']],
    2: [['bague', 'balai', 'banane', 'barque', 'bassine', 'bateau', 'bavard'], ['cabane', 'cadeau', 'cage', 'calme', 'camion', 'canard', 'capitaine', 'carotte', 'casque', 'cave'],
      ['madame', 'magie', 'maison', 'malin', 'manteau', 'marteau', 'masque', 'matin'], ['poche', 'poire', 'police', 'pomme', 'pont', 'porte', 'poste', 'potage', 'poule'],
      ['train', 'trésor', 'tribu', 'trottoir', 'truite'], ['fraise', 'frein', 'frite', 'fromage', 'fruit'], ['sable', 'salade', 'samedi', 'sandale', 'sapin', 'sardine', 'saumon', 'savon'],
      ['chaise', 'cheval', 'chien', 'chocolat', 'chute'], ['grain', 'grenouille', 'grille', 'grotte', 'grue'], ['page', 'palais', 'panier', 'papier', 'parc', 'patin', 'pavé']],
    3: [['four', 'fourche', 'fourmi', 'fourneau', 'fournil', 'fourrure'], ['port', 'portail', 'porte', 'porteur', 'portion', 'portrait'], ['chat', 'château', 'chaton', 'chatouille'],
      ['mont', 'montagne', 'monter', 'montre', 'monture'], ['car', 'carafe', 'carnet', 'carotte', 'cartable', 'carte', 'carton'], ['plan', 'planche', 'planeur', 'plante', 'plantation'],
      ['grand', 'grandeur', 'grandiose', 'grandir'], ['pois', 'poison', 'poisson', 'poissonnier'], ['fleur', 'fleurette', 'fleurir', 'fleuriste'], ['dent', 'dentelle', 'dentier', 'dentiste']]
  };
  function nu(mot) { return mot.normalize('NFD').replace(/[\u0300-\u036f]/g, '').toLowerCase().replace(/œ/g, 'oe'); }
  function avant(a, b) { a = nu(a); b = nu(b); return a < b ? -1 : a > b ? 1 : 0; }
  var RANGS = ['première', 'deuxième', 'troisième', 'quatrième', 'cinquième', 'sixième', 'septième', 'huitième', 'neuvième', 'dixième'];
  // Pourquoi a vient avant b : la première lettre qui change, ou le mot court qui passe devant.
  function pourquoi(a, b) {
    var x = nu(a), y = nu(b), i = 0; while (i < x.length && x.charAt(i) === y.charAt(i)) i++;
    if (i === x.length) return g(maj(a)) + ' vient avant ' + g(b) + ' : quand un mot est le début de l’autre, le plus court passe devant.';
    return g(maj(a)) + ' vient avant ' + g(b) + ' : on regarde la ' + RANGS[i] + ' lettre, et ' + x.charAt(i).toUpperCase() + ' vient avant ' + y.charAt(i).toUpperCase() + ' dans l’alphabet.';
  }

  /* ---------- 2. Mots en morceaux ---------- [les morceaux, la définition, les morceaux en trop] */
  var MORCEAUX = {
    1: [[['re', 'lire'], 'Lire une nouvelle fois.', ['pré', 'sous']], [['dé', 'faire'], 'Faire le contraire de ce qu’on avait fait.', ['re', 'in']],
      [['im', 'possible'], 'Qui n’est pas possible.', ['in', 're']], [['in', 'visible'], 'Qu’on ne voit pas.', ['im', 'pré']],
      [['ir', 'régulier'], 'Qui n’est pas régulier.', ['in', 'im']], [['il', 'lisible'], 'Qu’on n’arrive pas à lire.', ['in', 'ir']],
      [['sur', 'voler'], 'Voler au-dessus de quelque chose.', ['sous', 'dé']], [['mal', 'heureux'], 'Qui n’est pas heureux.', ['in', 'dé']],
      [['para', 'pluie'], 'Il nous protège de la pluie.', ['sous', 'dé']], [['pré', 'histoire'], 'Le temps d’avant l’invention de l’écriture.', ['re', 'sur']],
      [['anti', 'vol'], 'Il protège un vélo contre les voleurs.', ['sur', 're']], [['mi', 'nuit'], 'Le milieu de la nuit.', ['sous', 're']]],
    2: [[['fill', 'ette'], 'Une petite fille.', ['age', 'eur']], [['jardin', 'ier'], 'Son métier est de cultiver un jardin.', ['age', 'ette']],
      [['chant', 'eur'], 'Il chante : c’est son métier.', ['ette', 'able']], [['lente', 'ment'], 'D’une manière lente.', ['eur', 'able']],
      [['lav', 'able'], 'Qu’on peut laver.', ['age', 'eur']], [['lav', 'age'], 'L’action de laver.', ['able', 'eur']],
      [['dent', 'iste'], 'Elle soigne les dents.', ['age', 'ette']], [['montagn', 'ard'], 'Il habite à la montagne.', ['ette', 'eur']],
      [['oliv', 'ier'], 'L’arbre qui donne les olives.', ['ette', 'age']], [['mange', 'able'], 'Qu’on peut manger.', ['oire', 'ment']],
      [['arros', 'oir'], 'Un outil pour arroser.', ['age', 'able']], [['peur', 'eux'], 'Qui a souvent peur.', ['able', 'ette']]],
    3: [[['in', 'cass', 'able'], 'Qu’on ne peut pas casser.', ['re', 'eur']], [['in', 'us', 'able'], 'Qui dure toujours : on ne peut pas l’user.', ['im', 'age']],
      [['im', 'mange', 'able'], 'Trop mauvais pour être mangé.', ['in', 'oire']], [['im', 'batt', 'able'], 'Que personne ne peut battre.', ['in', 'eur']],
      [['im', 'prévis', 'ible'], 'Qu’on ne pouvait pas prévoir.', ['in', 'able']], [['re', 'commence', 'ment'], 'Le fait de commencer une nouvelle fois.', ['dé', 'able']],
      [['dé', 'coll', 'age'], 'Le moment où l’avion quitte le sol.', ['re', 'eur']], [['trans', 'port', 'eur'], 'Il emmène des marchandises d’un lieu à un autre.', ['sur', 'able']],
      [['para', 'chut', 'iste'], 'Il saute d’un avion, sous une grande voile.', ['sur', 'eur']], [['in', 'croy', 'able'], 'Qu’on a du mal à croire.', ['im', 'ance']],
      [['em', 'barque', 'ment'], 'Le moment où l’on monte à bord.', ['dé', 'able']], [['dé', 'barque', 'ment'], 'Le moment où l’on descend du bateau.', ['em', 'able']]]
  };
  // Ce que disent les petits morceaux, devant et derrière.
  var DEVANT = { re: 'une nouvelle fois', 'pré': 'avant', sous: 'au-dessous', sur: 'au-dessus', 'dé': 'le contraire', 'in': 'pas', im: 'pas', il: 'pas', ir: 'pas', mal: 'pas', para: 'qui protège de', anti: 'contre', mi: 'au milieu', trans: 'd’un lieu à l’autre', em: 'dans' };
  var DERRIERE = { ette: 'plus petit', age: 'l’action', eur: 'celui qui fait', ier: 'un métier ou un arbre', able: 'qu’on peut', ible: 'qu’on peut', ment: 'la manière ou l’action', iste: 'un métier ou une activité', ard: 'un habitant', oire: 'un objet qui sert à quelque chose',
    oir: 'un objet qui sert à quelque chose', eux: 'plein de', ance: 'l’action ou son résultat' };
  var R_IN = ' On écrit « im- » devant m, b et p, « il- » devant l, « ir- » devant r.';
  function sens(m) { return DEVANT[m] ? g(m + '-') + ' veut dire ' + g(DEVANT[m]) : DERRIERE[m] ? g('-' + m) + ' veut dire ' + g(DERRIERE[m]) : ''; }

  /* ---------- 3. Pareils à l'oreille ---------- [phrase, la bonne réponse, les autres] */
  var HOMO = {
    1: [['Le chat lave ___ propres oreilles.', 'ses', ['ces']], ['Ces bottes sont à Emma : ce sont ___ bottes.', 'ses', ['ces']], ['Regarde ___ nuages, là-haut !', 'ces', ['ses']],
      ['___ jours-ci, il fait très froid.', 'Ces', ['Ses']], ['Veux-tu du lait ___ du jus ?', 'ou', ['où']], ['La ville ___ habite mon oncle est au bord de la mer.', 'où', ['ou']],
      ['___ as-tu rangé mon livre ?', 'Où', ['Ou']], ['On ira à pied ___ à vélo.', 'ou', ['où']], ['Reste ___, je reviens tout de suite.', 'là', ['la', 'l’a']],
      ['Ce livre, Nina ___ lu deux fois.', 'l’a', ['la', 'là']], ['Le boulanger ouvre ___ porte du magasin.', 'la', ['là', 'l’a']], ['Mon vélo ? Papa ___ réparé hier.', 'l’a', ['là', 'la']],
      ['___ lune éclaire le moulin.', 'La', ['Là', 'L’a']], ['Ne pose pas ce sac ici, pose-le ___-bas.', 'là', ['la', 'l’a']]],
    2: [['Attention, ___ chaud !', 'c’est', ['s’est', 'ces']], ['Le chat ___ endormi sur le sac.', 's’est', ['c’est', 'ses']], ['___ moi qui ai cuit le pain.', 'C’est', ['S’est', 'Ces']],
      ['Elle ___ levée très tôt.', 's’est', ['c’est', 'ses']], ['Regarde ___ deux étoiles, là-haut !', 'ces', ['c’est', 's’est']], ['Il reste très ___ de farine.', 'peu', ['peut', 'peux']],
      ['Elle ___ porter ce sac toute seule.', 'peut', ['peu', 'peux']], ['Tu ___ venir avec moi.', 'peux', ['peut', 'peu']], ['Je ___ t’aider, si tu veux.', 'peux', ['peut', 'peu']],
      ['Parle un ___ plus fort.', 'peu', ['peut', 'peux']], ['Les enfants rangent ___ vélos.', 'leurs', ['leur', 'l’heure']], ['Le maître ___ explique la règle.', 'leur', ['leurs', 'l’heure']],
      ['Mes voisins promènent ___ chien.', 'leur', ['leurs', 'l’heure']], ['C’est ___ de la récréation.', 'l’heure', ['leur', 'leurs']]],
    3: [['___ heure est-il ?', 'Quelle', ['Quel', 'Qu’elle']], ['Je crois ___ a gagné.', 'qu’elle', ['quelle', 'quel']], ['___ beau moulin !', 'Quel', ['Quelle', 'Qu’elle']],
      ['Emma est fatiguée : il faut ___ se repose.', 'qu’elle', ['quelle', 'quel']], ['Il est parti ___ son manteau.', 'sans', ['s’en', 'sang']], ['Le voleur ___ va en courant.', 's’en', ['sans', 'sang']],
      ['Son genou est écorché : un peu de ___ coule.', 'sang', ['sans', 's’en']], ['Il faut ___ la farine.', 'peser', ['pesé', 'pesez']], ['Le boulanger a ___ la farine.', 'pesé', ['peser', 'pesez']],
      ['Vous ___ la farine avant l’eau.', 'pesez', ['pesé', 'peser']], ['J’ai ___ dans la mer.', 'nagé', ['nager', 'nagez']], ['Nous allons ___ jusqu’au bateau.', 'nager', ['nagé', 'nagez']],
      ['___ il pleut, le chat reste dedans.', 'Quand', ['Quant', 'Qu’en']], ['___ à moi, je préfère la tarte.', 'Quant', ['Quand', 'Qu’en']], ['Cet oiseau ne vient ici ___ hiver.', 'qu’en', ['quand', 'quant']]]
  };
  var REGLES = {
    ses: '« ses » : les siens. On peut dire « mes » à la place.', ces: '« ces » sert à montrer : ces choses-là.', ou: '« ou » donne un choix : on peut dire « ou bien ».', 'où': '« où », avec un accent, parle d’un lieu.',
    la: '« la », sans accent, va devant un nom : on peut dire « une ».', 'là': '« là », avec un accent, montre un endroit : on peut dire « ici ».', 'l’a': '« l’a » cache le verbe avoir : on peut dire « l’avait ».',
    'c’est': '« c’est » : on peut dire « cela est ».', 's’est': '« s’est » va avec un verbe : avec « je », on dirait « je me suis ».', peu: '« peu » veut dire « pas beaucoup ».',
    peut: '« peut » : le verbe pouvoir avec il ou elle. On peut dire « pouvait ».', peux: '« peux » : le verbe pouvoir avec je ou tu. On peut dire « pouvais ».',
    leur: '« leur », sans s, va devant un verbe, ou devant un seul objet.', leurs: '« leurs », avec un s, va devant un nom au pluriel.', 'l’heure': '« l’heure » se lit sur une montre.',
    quel: '« quel » va avec un nom masculin.', quelle: '« quelle » va avec un nom féminin.', 'qu’elle': '« qu’elle » : on peut dire « qu’il » à la place.',
    sans: '« sans » est le contraire de « avec ».', 's’en': '« s’en » va avec un verbe : avec « je », on dirait « je m’en ».', sang: '« sang » : le liquide rouge qui coule dans le corps.',
    er: '« -er » : on peut dire « vendre » à la place.', 'é': '« -é » : on peut dire « vendu » à la place.', ez: '« -ez » : c’est la fin du verbe avec « vous ».',
    quand: '« quand » parle du moment : on peut dire « lorsque ».', quant: '« quant à » veut dire « pour ce qui est de ».', 'qu’en': '« qu’en », c’est « que » suivi de « en ».'
  };
  function regle(mot) { var m = mot.toLocaleLowerCase('fr-FR'), f = /^(?:pes|nag)(er|é|ez)$/.exec(m); return REGLES[f ? f[1] : m]; }

  /* ---------- 4. Contraires, synonymes, sens dans la phrase ---------- [mot, bonne réponse, les autres] */
  var CONTRAIRES = [['généreux', 'avare', ['aimable', 'riche']], ['ancien', 'récent', ['vieux', 'usé']], ['courageux', 'peureux', ['hardi', 'fort']], ['agrandir', 'rétrécir', ['allonger', 'grossir']],
    ['accepter', 'refuser', ['recevoir', 'demander']], ['permettre', 'interdire', ['autoriser', 'aider']], ['rapide', 'lent', ['vif', 'léger']], ['souvent', 'rarement', ['toujours', 'bientôt']],
    ['calme', 'agité', ['tranquille', 'muet']], ['humide', 'sec', ['mouillé', 'froid']], ['gagner', 'perdre', ['réussir', 'jouer']], ['prudent', 'imprudent', ['sage', 'attentif']]];
  var SYNONYMES = [['content', 'joyeux', ['triste', 'fier']], ['la peur', 'la crainte', ['la colère', 'le courage']], ['casser', 'briser', ['réparer', 'couper']], ['bavarder', 'discuter', ['se taire', 'écouter']],
    ['étrange', 'bizarre', ['normal', 'étranger']], ['terminer', 'finir', ['commencer', 'continuer']], ['gentil', 'aimable', ['méchant', 'timide']], ['cacher', 'dissimuler', ['montrer', 'ranger']],
    ['le vainqueur', 'le gagnant', ['le perdant', 'le joueur']], ['interdire', 'défendre', ['permettre', 'ordonner']], ['une erreur', 'une faute', ['une réponse', 'une question']], ['se dépêcher', 'se hâter', ['flâner', 'se reposer']]];
  // Le même mot, trois sens : [phrase, mot de la phrase, bon synonyme, autres].
  var SENS = [['Papa fait un gâteau.', 'fait', 'prépare', ['mesure', 'joue']], ['Cette tour fait trente mètres.', 'fait', 'mesure', ['prépare', 'joue']], ['Zoé fait du violon.', 'fait', 'joue', ['prépare', 'mesure']],
    ['Zoé prend la balle au vol.', 'prend', 'attrape', ['boit', 'tourne']], ['Papa prend un café bien chaud.', 'prend', 'boit', ['attrape', 'tourne']], ['Après le pont, le car prend à gauche.', 'prend', 'tourne', ['attrape', 'boit']],
    ['Cet exercice est dur.', 'dur', 'difficile', ['sévère', 'résistant']], ['Ce roi est dur avec son peuple.', 'dur', 'sévère', ['difficile', 'résistant']], ['Le bois du chêne est dur.', 'dur', 'résistant', ['difficile', 'sévère']],
    ['L’eau du lac est claire.', 'claire', 'limpide', ['compréhensible', 'lumineuse']], ['Grâce au schéma, l’explication est claire.', 'claire', 'compréhensible', ['limpide', 'lumineuse']], ['Avec trois fenêtres, la chambre est claire.', 'claire', 'lumineuse', ['limpide', 'compréhensible']]];
  // Ce que veut dire chaque réponse, pour expliquer une erreur.
  var DEF = {
    aimable: 'gentil, agréable', riche: 'qui a beaucoup d’argent', vieux: 'il veut dire presque la même chose que « ancien »', 'usé': 'abîmé à force de servir', hardi: 'il veut dire presque la même chose que « courageux »', fort: 'qui a de la force',
    allonger: 'rendre plus long', grossir: 'devenir plus gros', recevoir: 'avoir ce qu’on nous donne', demander: 'dire ce qu’on voudrait', autoriser: 'il veut dire presque la même chose que « permettre »', aider: 'donner un coup de main',
    vif: 'il veut dire presque la même chose que « rapide »', 'léger': 'qui ne pèse pas lourd', toujours: 'tout le temps', 'bientôt': 'dans peu de temps', tranquille: 'il veut dire presque la même chose que « calme »', muet: 'qui ne parle pas',
    'mouillé': 'couvert d’eau', froid: 'à basse température', 'réussir': 'arriver à ce qu’on voulait', jouer: 'participer au jeu, sans dire qui gagne', sage: 'raisonnable', attentif: 'qui fait bien attention',
    triste: 'le contraire de « content »', fier: 'content de ce qu’on a réussi', 'la colère': 'ce qu’on ressent quand on est fâché', 'le courage': 'ce qui aide à vaincre la peur', 'réparer': 'le contraire de « casser »', couper: 'partager avec une lame',
    'se taire': 'le contraire de « bavarder »', 'écouter': 'faire attention à ce qu’on entend', normal: 'le contraire d’« étrange »', 'étranger': 'qui vient d’un autre pays', commencer: 'le contraire de « terminer »', continuer: 'ne pas s’arrêter',
    'méchant': 'le contraire de « gentil »', timide: 'qui n’ose pas parler aux autres', montrer: 'le contraire de « cacher »', ranger: 'mettre à sa place', 'le perdant': 'le contraire du vainqueur', 'le joueur': 'celui qui joue, qu’il gagne ou qu’il perde',
    permettre: 'le contraire d’« interdire »', ordonner: 'dire de faire', 'une réponse': 'ce qu’on dit après une question', 'une question': 'ce qu’on demande', 'flâner': 'le contraire de « se dépêcher »', 'se reposer': 'arrêter de se fatiguer',
    'prépare': 'faire à manger', mesure: 'avoir une certaine taille', joue: 'faire de la musique', attrape: 'saisir avec la main', boit: 'avaler un liquide', tourne: 'changer de direction',
    difficile: 'qui demande un effort pour y arriver', 'sévère': 'qui ne laisse rien passer', 'résistant': 'qui ne casse pas facilement', limpide: 'transparente comme de l’eau pure', 'compréhensible': 'facile à comprendre', lumineuse: 'pleine de lumière'
  };

  /* ---------- 5. Du moins au plus ---------- [les mots dans l'ordre, dans quel sens, ce qu'on retient] */
  var NUANCES = {
    1: [[['tiède', 'chaud', 'brûlant'], 'du moins chaud au plus chaud', 'Ce qui est brûlant est si chaud qu’on ne peut pas le toucher.'], [['frais', 'froid', 'glacial'], 'du moins froid au plus froid', 'Un vent glacial est froid comme la glace.'],
      [['murmurer', 'parler', 'crier'], 'du moins fort au plus fort', 'Murmurer, c’est parler tout bas.'], [['brise', 'vent', 'tempête'], 'du plus faible au plus fort', 'Une brise est un petit vent léger.'],
      [['hameau', 'village', 'ville'], 'du plus petit au plus grand', 'Un hameau, ce sont quelques maisons, loin du village.'], [['marcher', 'trotter', 'galoper'], 'du plus lent au plus rapide', 'Le galop est l’allure la plus rapide du cheval.'],
      [['grignoter', 'manger', 'dévorer'], 'de celui qui mange le moins à celui qui mange le plus', 'Grignoter, c’est manger par toutes petites bouchées.'], [['goutte', 'flaque', 'lac'], 'du moins d’eau au plus d’eau', 'Une flaque sèche en un jour, un lac dure des siècles.']],
    2: [[['jamais', 'parfois', 'souvent', 'toujours'], 'du moins souvent au plus souvent', '« Parfois » : de temps en temps.'], [['glacé', 'frais', 'tiède', 'brûlant'], 'du plus froid au plus chaud', 'Ce qui est tiède n’est ni froid ni chaud.'],
      [['chuchoter', 'parler', 'crier', 'hurler'], 'du moins fort au plus fort', 'Hurler, c’est crier de toutes ses forces.'], [['hameau', 'village', 'ville', 'métropole'], 'du plus petit au plus grand', 'Une métropole est une très grande ville.'],
      [['brise', 'vent', 'tempête', 'ouragan'], 'du plus faible au plus fort', 'Un ouragan souffle encore plus fort qu’une tempête.'], [['flaque', 'mare', 'étang', 'lac'], 'du moins d’eau au plus d’eau', 'Un étang est plus grand qu’une mare et plus petit qu’un lac.'],
      [['sentier', 'chemin', 'route', 'autoroute'], 'du plus étroit au plus large', 'Un sentier est si étroit qu’on y marche l’un derrière l’autre.'], [['rien', 'peu', 'beaucoup', 'tout'], 'du moins au plus', '« Peu » veut dire « pas beaucoup ».']],
    3: [[['inquiet', 'effrayé', 'terrifié'], 'de la plus petite peur à la plus grande', 'Quand on est terrifié, on tremble de peur.'], [['agacé', 'fâché', 'furieux'], 'de la plus petite colère à la plus grande', 'Être agacé, c’est être un tout petit peu énervé.'],
      [['content', 'ravi', 'euphorique'], 'de la plus petite joie à la plus grande', 'Quelqu’un d’euphorique déborde de joie.'], [['apprécier', 'aimer', 'adorer'], 'de celui qui aime le moins à celui qui aime le plus', 'Apprécier, c’est trouver que c’est plutôt bien.'],
      [['passable', 'bon', 'excellent'], 'du moins bon au meilleur', '« Passable » : tout juste assez bien.'], [['reposé', 'fatigué', 'épuisé'], 'du moins fatigué au plus fatigué', 'Quand on est épuisé, on n’a plus de force du tout.'],
      [['année', 'décennie', 'siècle', 'millénaire'], 'du plus court au plus long', 'Une décennie dure dix ans, un siècle cent ans, un millénaire mille ans.'], [['impossible', 'douteux', 'probable', 'certain'], 'du moins sûr au plus sûr', 'Ce qui est probable arrivera sans doute, mais ce n’est pas certain.'],
      [['minuscule', 'petit', 'grand', 'immense'], 'du plus petit au plus grand', '« Minuscule » : très, très petit. « Immense » : très, très grand.']]
  };

  /* ---------- 6. Le sens figuré ---------- [phrase, expression, ce qu'elle veut dire, le sens propre] */
  var FIGURES = {
    1: [['Ce matin, Léo a un chat dans la gorge.', 'avoir un chat dans la gorge', 'avoir la voix enrouée', 'avoir avalé un animal'], ['Je donne ma langue au chat.', 'donner sa langue au chat', 'demander la réponse', 'tirer la langue à un chat'],
      ['Nina a posé un lapin à son cousin.', 'poser un lapin', 'ne pas venir au rendez-vous', 'déposer un petit animal'], ['En rentrant, Tom a une faim de loup.', 'avoir une faim de loup', 'avoir très faim', 'vouloir manger un loup'],
      ['« Tu es une poule mouillée ! »', 'être une poule mouillée', 'manquer de courage', 'être sous la pluie'], ['Il verse des larmes de crocodile.', 'verser des larmes de crocodile', 'faire semblant de pleurer', 'pleurer près d’un crocodile'],
      ['Dans la grotte, j’ai la chair de poule.', 'avoir la chair de poule', 'frissonner de froid ou de peur', 'avoir du poulet à manger'], ['Mamie saute toujours du coq à l’âne.', 'sauter du coq à l’âne', 'changer de sujet sans prévenir', 'bondir par-dessus deux animaux'],
      ['Mon frère a une mémoire d’éléphant.', 'avoir une mémoire d’éléphant', 'ne rien oublier', 'se souvenir d’un éléphant']],
    2: [['Ma tante a le cœur sur la main.', 'avoir le cœur sur la main', 'être très généreux', 'tenir son cœur entre ses doigts'], ['Peux-tu me donner un coup de main ?', 'donner un coup de main', 'aider', 'taper quelqu’un'],
      ['Au goûter, Léo a eu les yeux plus gros que le ventre.', 'avoir les yeux plus gros que le ventre', 'se servir plus qu’on ne peut manger', 'avoir des yeux énormes'], ['Arrête de me casser les pieds !', 'casser les pieds', 'ennuyer quelqu’un', 'blesser quelqu’un aux pieds'],
      ['Emma a la tête dans les nuages.', 'avoir la tête dans les nuages', 'être distrait, rêver', 'être monté très haut'], ['Pour la fête, tout le monde met la main à la pâte.', 'mettre la main à la pâte', 'participer au travail', 'pétrir du pain'],
      ['En voyant l’araignée, il est tombé dans les pommes.', 'tomber dans les pommes', 's’évanouir', 'glisser sur des fruits'], ['Ne l’écoute pas : il raconte des salades.', 'raconter des salades', 'dire des mensonges', 'parler de légumes'],
      ['J’ai perdu mes clés : je suis dans le pétrin !', 'être dans le pétrin', 'être dans une situation difficile', 'être assis dans la pâte à pain']],
    3: [['Tu mets la charrue avant les bœufs !', 'mettre la charrue avant les bœufs', 'faire les choses dans le mauvais ordre', 'mal atteler des animaux'], ['Ne vends pas la peau de l’ours avant de l’avoir tué.', 'vendre la peau de l’ours', 'se réjouir trop tôt', 'faire du commerce de fourrure'],
      ['Autant chercher une aiguille dans une botte de foin.', 'chercher une aiguille dans une botte de foin', 'chercher une chose presque introuvable', 'faire de la couture à la ferme'], ['Ta remarque a jeté de l’huile sur le feu.', 'jeter de l’huile sur le feu', 'aggraver une dispute', 'faire flamber de l’huile'],
      ['Arrête de tourner autour du pot.', 'tourner autour du pot', 'ne pas oser dire ce qu’on veut', 'marcher en rond autour d’un vase'], ['Cette semaine, j’ai du pain sur la planche.', 'avoir du pain sur la planche', 'avoir beaucoup de travail', 'avoir du pain à couper'],
      ['Mon exemple apporte de l’eau à ton moulin.', 'apporter de l’eau à son moulin', 'donner un argument de plus', 'verser un seau dans la rivière'], ['Le capitaine a mis les points sur les i.', 'mettre les points sur les i', 's’expliquer très clairement', 'corriger son écriture'],
      ['C’est oublié, je passe l’éponge.', 'passer l’éponge', 'pardonner', 'nettoyer la table'], ['Fatigué, le boxeur a jeté l’éponge.', 'jeter l’éponge', 'abandonner', 'mettre une éponge à la poubelle']]
  };

  // Des expressions trop voisines pour servir de piège l'une à l'autre.
  var PROCHES = [['donner un coup de main', 'mettre la main à la pâte', 'avoir le cœur sur la main'], ['être une poule mouillée', 'avoir la chair de poule'], ['chercher une aiguille dans une botte de foin', 'avoir du pain sur la planche']];

  /* ---------- 7. Les racines ---------- */
  var RACINES = {   // racine : [ce qu'elle veut dire, des mots où on la retrouve]
    hydr: ['l’eau', ['hydravion', 'déshydraté']], 'aéro': ['l’air', ['aéroport', 'aérodrome']], pyro: ['le feu', ['pyromane', 'pyrotechnie']], 'géo': ['la Terre', ['géographie', 'géologie']], bio: ['la vie', ['biologie', 'biographie']],
    'télé': ['loin', ['télescope', 'télécommande']], graph: ['écrire', ['orthographe', 'autographe']], phon: ['le son', ['téléphone', 'phonétique']], photo: ['la lumière', ['photographie', 'photophore']], chrono: ['le temps', ['chronomètre', 'chronologie']],
    thermo: ['la chaleur', ['thermomètre', 'thermostat']], micro: ['petit', ['microscope', 'microbe']], scop: ['regarder', ['microscope', 'périscope']], poly: ['plusieurs', ['polygone', 'polyglotte']],
    vore: ['manger', ['carnivore', 'herbivore']], hipp: ['le cheval', ['hippodrome', 'hippique']], phob: ['la peur', ['claustrophobe', 'arachnophobe']], cide: ['tuer', ['insecticide', 'herbicide']], ped: ['le pied', ['pédale', 'bipède']]
  };
  var SAVANTS = {   // mot : [définition, ses morceaux et leur sens]
    'thermomètre': ['L’appareil qui mesure la chaleur.', '« thermo », la chaleur, et « mètre », mesurer'], 'chronomètre': ['L’appareil qui mesure le temps d’une course.', '« chrono », le temps, et « mètre », mesurer'],
    microscope: ['L’appareil qui montre ce qui est trop petit pour nos yeux.', '« micro », petit, et « scope », regarder'], 'télescope': ['L’appareil qui montre les étoiles lointaines.', '« télé », loin, et « scope », regarder'],
    'téléphone': ['L’appareil qui transporte la voix au loin.', '« télé », loin, et « phone », le son'], 'géologie': ['L’étude des roches et du sol de la Terre.', '« géo », la Terre, et « logie », l’étude'],
    zoologie: ['L’étude des animaux.', '« zoo », l’animal, et « logie », l’étude'], biographie: ['Le livre qui raconte la vie de quelqu’un.', '« bio », la vie, et « graphie », écrire'],
    carnivore: ['Un animal qui mange de la viande.', '« carni », la viande, et « vore », manger'], herbivore: ['Un animal qui mange des plantes.', '« herbi », l’herbe, et « vore », manger'],
    omnivore: ['Un animal qui mange de tout.', '« omni », tout, et « vore », manger'], insecticide: ['Un produit qui tue les insectes.', '« insecti », l’insecte, et « cide », tuer'],
    polyglotte: ['Quelqu’un qui parle plusieurs langues.', '« poly », plusieurs, et « glotte », la langue'], hippodrome: ['L’endroit où les chevaux font la course.', '« hippo », le cheval, et « drome », la course']
  };
  var ADJECTIFS = {   // adjectif : [le nom avec « de », l'exemple]
    oculaire: ['l’œil', 'Un examen de l’œil'], nocturne: ['la nuit', 'Un oiseau de la nuit'], urbain: ['la ville', 'Un paysage de la ville'], rural: ['la campagne', 'Un paysage de la campagne'], estival: ['l’été', 'Un festival de l’été'], hivernal: ['l’hiver', 'Un froid d’hiver'],
    insulaire: ['l’île', 'Le peuple d’une île'], cardiaque: ['le cœur', 'Un battement du cœur'], buccal: ['la bouche', 'Un soin de la bouche'], canin: ['le chien', 'Un concours de chiens'], stellaire: ['l’étoile', 'Un amas d’étoiles'], nasal: ['le nez', 'Un os du nez'],
    fraternel: ['le frère', 'Un amour de frère'], maternel: ['la mère', 'Un amour de mère'], diurne: ['le jour', 'Un papillon du jour'], manuel: ['la main', 'Un travail fait à la main'], aquatique: ['l’eau', 'Un insecte qui vit dans l’eau'], 'équestre': ['le cheval', 'Un spectacle à cheval']
  };

  /* ---------- 8. Les mots voyageurs ---------- */
  var LANGUES = {   // [d'où, de…, des mots reçus de cette langue]
    italien: ['de l’italien', ['pizza', 'spaghetti', 'piano', 'confetti', 'opéra', 'balcon']], japonais: ['du japonais', ['judo', 'kimono', 'sushi', 'origami', 'tsunami', 'karaoké']], arabe: ['de l’arabe', ['algèbre', 'zéro', 'coton', 'sirop', 'magasin', 'chiffre']],
    anglais: ['de l’anglais', ['football', 'week-end', 'sandwich', 'rugby', 'skateboard']], espagnol: ['de l’espagnol', ['guitare', 'moustique', 'corrida', 'flamenco', 'tornade']], inuit: ['de l’inuit', ['kayak', 'igloo', 'anorak']],
    'aztèque': ['de la langue des Aztèques', ['chocolat', 'tomate', 'cacao', 'cacahuète']], russe: ['du russe', ['toundra', 'steppe', 'mammouth']], allemand: ['de l’allemand', ['valse', 'accordéon', 'trinquer']], 'néerlandais': ['du néerlandais', ['matelot', 'bâbord', 'mannequin']]
  };
  // Niveau 1 : la phrase donne un indice. [mot, langue, indice, autres langues]
  var VOYAGES = [['judo', 'japonais', 'Ce sport est né au Japon.', ['italien', 'russe']], ['pizza', 'italien', 'Elle est née à Naples.', ['espagnol', 'arabe']], ['kayak', 'inuit', 'Les chasseurs de l’Arctique l’ont inventé pour glisser entre les glaces.', ['italien', 'arabe']],
    ['chocolat', 'aztèque', 'Avant l’arrivée des Espagnols, on en buvait au Mexique.', ['anglais', 'russe']], ['algèbre', 'arabe', 'Un savant de Bagdad en a écrit un célèbre livre.', ['inuit', 'anglais']], ['corrida', 'espagnol', 'On la voit dans les arènes de Séville.', ['japonais', 'allemand']],
    ['toundra', 'russe', 'C’est la plaine gelée du nord de la Sibérie.', ['espagnol', 'arabe']], ['rugby', 'anglais', 'C’est le nom d’une école, en Angleterre.', ['japonais', 'italien']], ['valse', 'allemand', 'On la danse à Vienne, en Autriche.', ['inuit', 'arabe']],
    ['confetti', 'italien', 'On les lançait au carnaval de Rome.', ['allemand', 'japonais']], ['origami', 'japonais', 'C’est l’art de plier le papier, à Tokyo.', ['anglais', 'espagnol']]];
  // Niveau 3 : un vieux mot français parti en Angleterre, et revenu changé. [mot, vieux mot, son histoire]
  var RETOURS = [['tennis', 'tenez', 'Au jeu de paume, on criait « Tenez ! » en lançant la balle.'], ['budget', 'bougette', 'La bougette était une petite bourse où l’on gardait ses pièces.'], ['tunnel', 'tonnelle', 'Une tonnelle est une longue voûte de feuillage.'],
    ['ticket', 'étiquette', 'L’étiquette était un petit billet attaché à un objet.'], ['interview', 'entrevue', 'Pour une interview, deux personnes se rencontrent : c’est une entrevue.'], ['toast', 'toster', 'En vieux français, « toster » voulait dire « griller ».'],
    ['mail', 'malle', 'Une malle servait à transporter les lettres.'], ['sport', 'desport', 'En vieux français, le « desport » était un amusement.']];

  /* ---------- 9. Presque jumeaux ---------- [mot, ce qu'il veut dire, phrase à trou], par deux */
  var JUMEAUX = {
    1: [[['désert', 'un lieu sec où presque rien ne pousse', 'Le chameau traverse le ___.'], ['dessert', 'le plat sucré de la fin du repas', 'Au ___, il y a de la tarte.']], [['tache', 'une marque de saleté', 'Il y a une ___ d’encre sur ma chemise.'], ['tâche', 'un travail à faire', 'Mettre la table, c’est ma ___ du soir.']],
      [['apporter', 'venir avec quelque chose', 'Peux-tu m’___ un verre d’eau ici ?'], ['emporter', 'partir avec quelque chose', 'N’oublie pas d’___ ton sac en partant.']], [['attention', 'le soin de celui qui regarde ou écoute bien', 'Écoute avec ___ !'], ['intention', 'ce qu’on a prévu de faire', 'J’ai l’___ de partir demain.']],
      [['empreinte', 'la trace laissée par un pied ou un doigt', 'Le renard a laissé son ___ dans la neige.'], ['emprunt', 'ce qu’on prend et qu’on doit rendre', 'Je rends mon ___ à la bibliothèque.']], [['poison', 'un produit dangereux qui rend malade', 'La sorcière verse du ___ dans la pomme.'], ['poisson', 'un animal qui vit dans l’eau', 'Le pêcheur attrape un ___.']],
      [['accident', 'un événement grave, qui fait des dégâts', 'Deux voitures se sont heurtées : quel ___ !'], ['incident', 'un petit ennui sans gravité', 'Un petit ___ sans gravité a retardé le train.']]],
    2: [[['éruption', 'le moment où un volcan crache de la lave', 'Le volcan est entré en ___.'], ['irruption', 'une entrée soudaine', 'Le chien a fait ___ dans la classe.']], [['allusion', 'une chose qu’on laisse deviner', 'Il parle de cadeau : c’est une ___ à mon anniversaire.'], ['illusion', 'une image qui trompe nos yeux', 'La baguette semble cassée dans l’eau, mais c’est une ___.']],
      [['affluence', 'l’arrivée de beaucoup de monde', 'Le samedi, il y a ___ au marché.'], ['influence', 'le pouvoir de faire changer', 'La Lune a une ___ sur les marées.']], [['effraction', 'le fait de casser une porte pour entrer', 'Le voleur a forcé la porte : il est entré par ___.'], ['infraction', 'une règle qu’on ne respecte pas', 'Rouler trop vite est une ___ au Code de la route.']],
      [['venimeux', 'se dit d’un animal qui a du venin', 'Ce serpent est ___.'], ['vénéneux', 'se dit d’une plante ou d’un champignon qui empoisonne', 'Ne cueille pas ce champignon ___.']], [['justesse', 'la qualité de ce qui est exact', 'Elle chante avec ___, sans une fausse note.'], ['justice', 'ce qui est juste pour tous', 'Le tribunal rend la ___.']],
      [['infecté', 'attaqué par des microbes', 'Son doigt sale s’est ___ : il est rouge et gonflé.'], ['infesté', 'envahi par des animaux nuisibles', 'Le grenier est ___ de souris.']]],
    3: [[['éminent', 'très savant, très respecté', 'C’est un ___ savant, connu dans le monde entier.'], ['imminent', 'qui va arriver d’un moment à l’autre', 'Les nuages sont noirs : l’orage est ___.']], [['conjecture', 'une supposition qu’on n’a pas prouvée', 'En mathématiques, une ___ reste à prouver.'], ['conjoncture', 'la situation du moment', 'Quand les ventes baissent partout, la ___ est mauvaise.']],
      [['percepteur', 'celui qui recevait l’argent des impôts', 'On payait ses impôts au ___.'], ['précepteur', 'le maître qui faisait la classe à un seul enfant', 'Le jeune prince apprenait à lire avec son ___.']], [['prodige', 'une personne au talent extraordinaire', 'À six ans, Mozart était un ___ de la musique.'], ['prodigue', 'qui dépense trop', 'Il a dépensé tout son argent en un jour : il est ___.']],
      [['évoquer', 'faire penser à quelque chose, en parler', 'Mamie aime ___ ses souvenirs d’enfance.'], ['invoquer', 'appeler à l’aide un dieu ou un esprit', 'Avant la bataille, les Grecs allaient ___ les dieux.']], [['original', 'qui ne ressemble à rien d’autre', 'Un chapeau en forme de tarte, c’est ___ !'], ['originel', 'qui date du tout début', 'On a gratté la peinture pour retrouver le bois ___, celui du premier jour.']],
      [['collision', 'un choc entre deux choses', 'La ___ des deux bateaux a fait un grand bruit.'], ['collusion', 'un accord secret pour tromper quelqu’un', 'Deux marchands s’entendent en secret pour tricher : c’est une ___.']]]
  };

  /* ---------- La fabrique ---------- */
  function qcm(o, alea) { o.t = 'qcm'; o.forme = 'grand'; o.choix = melanger([o.bon].concat(o.autres), alea); delete o.autres; return o; }
  function tirer(t, n, alea) { return melanger(t, alea).slice(0, n); }
  function ordre(o, alea) { o.t = 'ordre'; o.mot = null; o.pieces = brouiller(o.solution.concat(o.enTrop || []), alea); return o; }

  var FABRIQUES = {
    dico: function (niv, alea) {
      return tirer(DICO[niv], N, alea).map(function (groupe) {
        var k = niv === 1 ? 3 : 4, mots = niv === 3 ? [groupe[0]].concat(tirer(groupe.slice(1), k - 1, alea)) : tirer(groupe, k, alea); mots.sort(avant);
        var i = Math.floor(alea() * (k - 1)); if (niv === 3) i = 0;
        return ordre({ forme: 'mots', cle: mots.join(), solution: mots, texte: mots.join(', '), indice: 'Range ces mots comme dans le dictionnaire.',
          regle: pourquoi(mots[i], mots[i + 1]), conseil: pourquoi }, alea);
      });
    },
    morceaux: function (niv, alea) {
      return tirer(MORCEAUX[niv], N, alea).map(function (m) {
        var mot = m[0].join(''), s = m[0].map(sens).filter(Boolean);
        return ordre({ forme: 'morceaux', cle: mot, texte: mot, indice: m[1], solution: m[0].slice(), enTrop: m[2].slice(), regle: 'C’est ' + g(mot) + ' : ' + s.join(', ') + '.' + (/^i[mlr]$/.test(m[0][0]) ? R_IN : ''), sens: sens }, alea);
      });
    },
    homo: function (niv, alea) {
      return tirer(HOMO[niv], N, alea).map(function (h) {
        var pq = {}; h[2].forEach(function (x) { pq[x] = 'Pas ici. ' + regle(x); });
        return qcm({ cle: h[0], phrase: h[0], consigne: 'Quel mot manque ?', bon: h[1], autres: h[2], regle: regle(h[1]), pq: pq }, alea);
      });
    },
    contraire: function (niv, alea) {
      var source = niv === 1 ? CONTRAIRES : niv === 2 ? SYNONYMES : SENS;
      return tirer(source, N, alea).map(function (c) {
        var pq = {}, autres = niv === 3 ? c[3] : c[2], bon = niv === 3 ? c[2] : c[1], mot = niv === 3 ? c[1] : c[0];
        autres.forEach(function (x) { pq[x] = g(maj(x)) + ' : ' + DEF[x] + '. ' + (niv === 1 ? 'On cherche le contraire ' + de(mot) + '.' : niv === 2 ? 'On cherche un mot qui veut dire presque la même chose que ' + g(mot) + '.' : 'Relis la phrase avec ce mot : ça ne va pas.'); });
        return qcm({ cle: niv === 3 ? c[0] : mot, phrase: niv === 3 ? c[0].replace(mot, '« ' + mot + ' »') : g(mot), consigne: niv === 1 ? 'Trouve le contraire.' : niv === 2 ? 'Trouve le synonyme : un mot qui veut dire presque la même chose.' : 'Dans cette phrase, que veut dire ' + g(mot) + ' ?',
          bon: bon, autres: autres, pq: pq, regle: niv === 1 ? g(maj(bon)) + ' est le contraire ' + de(mot) + '.' : niv === 2 ? g(maj(bon)) + ' et ' + g(mot) + ' sont synonymes.' : 'Ici, ' + g(mot) + ' veut dire ' + g(bon) + '. Un même mot peut avoir plusieurs sens : c’est la phrase qui décide.' }, alea);
      });
    },
    nuance: function (niv, alea) {
      return tirer(NUANCES[niv], N, alea).map(function (n) {
        return ordre({ forme: 'mots', cle: n[0].join(), solution: n[0].slice(), texte: n[0].join(', '), indice: 'Range ces mots ' + n[1] + '.', regle: n[2], conseil: function (a, b) { return 'On va ' + n[1] + ' : ' + g(a) + ' vient avant ' + g(b) + '.'; } }, alea);
      });
    },
    figure: function (niv, alea) {
      var tous = FIGURES[niv];
      return tirer(tous, N, alea).map(function (f) {
        var autre = tirer(tous.filter(function (x) { return x !== f && !PROCHES.some(function (p) { return p.indexOf(x[1]) >= 0 && p.indexOf(f[1]) >= 0; }); }), 1, alea)[0], pq = {};
        pq[f[3]] = 'Ça, c’est le sens propre. Mais ici, les mots font une image : cherche le sens figuré.'; pq[autre[2]] = maj(autre[2]) + ', c’est ' + g(autre[1]) + '.';
        return qcm({ cle: f[1], phrase: f[0], consigne: 'Que veut dire ' + g(f[1]) + ' ?', bon: f[2], autres: [f[3], autre[2]], longs: true, pq: pq, regle: 'Au sens figuré, ' + g(f[1]) + ', c’est ' + f[2] + '.' }, alea);
      });
    },
    racine: function (niv, alea) {
      if (niv === 1) return tirer(Object.keys(RACINES), N, alea).map(function (r) {
        var d = RACINES[r], pq = {}, autres = tirer(Object.keys(RACINES).filter(function (x) { return x !== r && !RACINES[x][1].some(function (m) { return d[1].indexOf(m) >= 0; }); }), 2, alea).map(function (x) { pq[RACINES[x][0]] = 'Non : ' + g(RACINES[x][0]) + ' se dit ' + g(x) + ', comme dans ' + g(RACINES[x][1][0]) + '.'; return RACINES[x][0]; });
        return qcm({ cle: r, phrase: d[1].join(', '), racine: r, consigne: 'Que veut dire ' + g(r === 'ped' ? 'péd' : r) + ' dans ces deux mots ?', bon: d[0], autres: autres, pq: pq, regle: g(maj(r === 'ped' ? 'péd' : r)) + ' veut dire ' + g(d[0]) + '. On le retrouve dans ' + g(d[1][0]) + ' et ' + g(d[1][1]) + '.' }, alea);
      });
      if (niv === 2) return tirer(Object.keys(SAVANTS), N, alea).map(function (m) {
        var pq = {}, autres = tirer(Object.keys(SAVANTS).filter(function (x) { return x !== m; }), 2, alea); autres.forEach(function (x) { pq[x] = g(maj(x)) + ' : ' + SAVANTS[x][1] + '. Ce n’est pas ça.'; });
        return qcm({ cle: m, phrase: SAVANTS[m][0], consigne: 'Quel est ce mot savant ?', bon: m, autres: autres, pq: pq, regle: g(maj(m)) + ' : ' + SAVANTS[m][1] + '.' }, alea);
      });
      return tirer(Object.keys(ADJECTIFS), N, alea).map(function (m) {
        var d = ADJECTIFS[m], pq = {}, autres = tirer(Object.keys(ADJECTIFS).filter(function (x) { return x !== m; }), 2, alea); autres.forEach(function (x) { pq[x] = g(maj(x)) + ' va avec ' + g(ADJECTIFS[x][0]) + '. Cherche encore !'; });
        return qcm({ cle: m, phrase: d[1] + ' : ' + d[1].split(' ').slice(0, 2).join(' ').toLowerCase() + ' ___.', consigne: 'Quel adjectif va avec ' + g(d[0]) + ' ?', bon: m, autres: autres, pq: pq, regle: g(maj(m)) + ' veut dire « qui concerne ' + d[0] + ' ». L’adjectif vient tout droit du latin ou du grec : voilà pourquoi il ressemble peu au nom.' }, alea);
      });
    },
    voyage: function (niv, alea) {
      if (niv === 1) return tirer(VOYAGES, N, alea).map(function (v) {
        var pq = {}; v[3].forEach(function (l) { pq[l] = maj(LANGUES[l][0]) + ', nous avons reçu ' + LANGUES[l][1].slice(0, 2).map(g).join(' et ') + '. Relis l’indice.'; });
        return qcm({ cle: v[0], phrase: g(maj(v[0])) + ' : ' + v[2].charAt(0).toLocaleLowerCase('fr-FR') + v[2].slice(1), consigne: 'De quelle langue vient le mot ' + g(v[0]) + ' ?', bon: v[1], autres: v[3], pq: pq, regle: g(maj(v[0])) + ' vient ' + LANGUES[v[1]][0] + ', comme ' + LANGUES[v[1]][1].filter(function (x) { return x !== v[0]; }).slice(0, 2).map(g).join(' et ') + '.' }, alea);
      });
      if (niv === 2) return tirer(Object.keys(LANGUES), N, alea).map(function (l) {
        var mots = tirer(LANGUES[l][1], 2, alea), pq = {}, autres = tirer(Object.keys(LANGUES).filter(function (x) { return x !== l; }), 2, alea).map(function (x) { var m = tirer(LANGUES[x][1], 1, alea)[0]; pq[m] = g(maj(m)) + ' vient ' + LANGUES[x][0] + '.'; return m; });
        return qcm({ cle: l, langue: l, phrase: 'Un mot venu ' + LANGUES[l][0], consigne: 'Lequel de ces mots nous vient ' + LANGUES[l][0] + ' ?', bon: mots[0], autres: autres, pq: pq, regle: g(maj(mots[0])) + ' vient ' + LANGUES[l][0] + ', comme ' + g(mots[1]) + '.' }, alea);
      });
      return tirer(RETOURS, N, alea).map(function (r) {
        var pq = {}, autres = tirer(RETOURS.filter(function (x) { return x !== r; }), 2, alea).map(function (x) { pq[x[1]] = g(maj(x[1])) + ' a donné ' + g(x[0]) + '. Écoute bien le mot ' + g(r[0]) + '.'; return x[1]; });
        return qcm({ cle: r[0], phrase: g(maj(r[0])), consigne: 'Ce mot nous vient de l’anglais, mais un vieux mot français se cache derrière. Lequel ?', bon: r[1], autres: autres, pq: pq, regle: g(maj(r[0])) + ' vient ' + de(r[1]) + '. ' + r[2] }, alea);
      });
    },
    presque: function (niv, alea) {
      return tirer(JUMEAUX[niv], N, alea).map(function (duo) {
        var i = alea() < .5 ? 0 : 1, m = duo[i], a = duo[1 - i], pq = {}; pq[a[0]] = g(maj(a[0])) + ' : ' + a[1] + '. Ce n’est pas ce que dit la phrase.';
        return qcm({ cle: m[0], phrase: m[2], consigne: 'Lequel des deux mots manque ?', bon: m[0], autres: [a[0]], pq: pq, regle: g(maj(m[0])) + ' : ' + m[1] + '. ' + g(maj(a[0])) + ' : ' + a[1] + '.' }, alea);
      });
    }
  };

  var GRANDS = { sacs: SACS, ages: AGES, longueur: N, fabriques: FABRIQUES, nu: nu, avant: avant, regle: regle,
    brut: { DICO: DICO, MORCEAUX: MORCEAUX, DEVANT: DEVANT, DERRIERE: DERRIERE, HOMO: HOMO, REGLES: REGLES, CONTRAIRES: CONTRAIRES, SYNONYMES: SYNONYMES, SENS: SENS, DEF: DEF, NUANCES: NUANCES, FIGURES: FIGURES, PROCHES: PROCHES, RACINES: RACINES, SAVANTS: SAVANTS, ADJECTIFS: ADJECTIFS,
      LANGUES: LANGUES, VOYAGES: VOYAGES, RETOURS: RETOURS, JUMEAUX: JUMEAUX } };
  if (typeof module !== 'undefined' && module.exports) module.exports = GRANDS; else racine.MOULIN_GRANDS = GRANDS;
})(typeof window !== 'undefined' ? window : this);
