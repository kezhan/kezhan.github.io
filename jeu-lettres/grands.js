// L'école des lettres : les grandes pages (CM1, CM2, sixième). Une énigme sur les lettres d'un mot ; quand on a trouvé, on écrit le mot en attaché, d'un seul fil.
// q : texte (affiché), dit (lu par la voix), choix, bon, oui (la règle), non (pour chaque mauvaise réponse, pourquoi). Tout est recalculé par verifier.js.
(function () {
  'use strict';
  var L = window.Lettres, T = '…';
  function g(s) { return '« ' + s + ' »'; }
  function fiche(mot, q) { var f = L.fiche('cur', mot), n = {}; f.q = q; if (typeof q.non === 'string') { q.choix.forEach(function (c) { if (c !== q.bon) n[c] = q.non; }); q.non = n; } return f; }

  // l'ordre de l'alphabet, sans le réciter depuis le début
  var ABC = 'abcdefghijklmnopqrstuvwxyz';
  function voisine(sens, l, autres) {
    var i = ABC.indexOf(l), bon = ABC[i + sens], bout = ABC.slice(Math.max(0, i - 2), i + 3).split('').join(', '), mot = sens > 0 ? 'après' : 'avant';
    return fiche(bon, { texte: 'Quelle lettre vient juste ' + mot + ' ' + g(l) + ' ?', dit: 'Quelle lettre vient juste ' + mot + ' la lettre ' + l + ' ?', choix: autres.concat(bon), bon: bon, oui: 'Oui : ' + bout + '.', non: 'Récite ce petit bout : ' + ABC.slice(Math.max(0, i - 3), i + (sens > 0 ? 1 : 0)).split('').join(', ') + T });
  }
  // la lettre qu'on n'entend pas : un mot de la même famille la fait entendre
  function muette(mot, famille, autres) {
    var bon = mot.slice(-1), n = 'On n’entend rien, mais pense à ' + g(famille) + '.';
    return fiche(mot, { texte: 'Quelle lettre muette finit ' + g(mot.slice(0, -1) + T) + ' ?', dit: 'Quelle lettre muette finit le mot : ' + mot + ' ?', choix: autres.concat(bon), bon: bon, oui: g(mot) + ', comme dans ' + g(famille) + ' : on entend le ' + bon + '.', non: n });
  }
  // un trou dans un mot : quelles lettres écrivent ce son ?
  function trou(mot, avant, bon, autres, oui, non, indice) {
    var apres = mot.slice(avant.length + bon.length);
    return fiche(mot, { texte: (indice ? indice + ' ' : '') + g(avant + T + apres) + ' : que faut-il écrire ?', dit: (indice ? indice + ' ' : '') + 'Le mot est : ' + mot + '. Que faut-il écrire dans le trou ?', choix: autres.concat(bon), bon: bon, oui: oui, non: non });
  }
  function mn(mot, avant, oui, non) { var b = mot[avant.length]; return trou(mot, avant, b, [b === 'm' ? 'n' : 'm'], oui, non); }
  var MBP = 'Devant m, b et p, on écrit m.', PASMBP = 'Regarde la lettre d’après : est-ce un m, un b ou un p ?';
  function change(mot, depart, indice, autres) { return fiche(mot, { texte: 'Change une lettre de ' + g(depart) + '. ' + indice, dit: 'Change une seule lettre du mot ' + depart + '. ' + indice, choix: autres.concat(mot), bon: mot, oui: 'Oui : ' + depart + ', ' + mot + '. Une seule lettre change tout !', non: 'Ce mot existe, mais relis l’indice : ' + indice }); }
  function anagramme(mot, depart, autres) { return fiche(mot, { texte: 'Quel mot s’écrit avec exactement les lettres de ' + g(depart) + ' ?', dit: 'Quel mot s’écrit avec exactement les mêmes lettres que : ' + depart + ' ?', choix: autres.concat(mot), bon: mot, oui: 'Oui : ' + depart + ' et ' + mot + ' sont des anagrammes, les mêmes lettres mélangées.', non: 'Barre les lettres de ' + g(depart) + ' une par une : il en manque ou il en reste.' }); }
  function miroir(mot, autres) { return fiche(mot, { texte: 'Quel mot se lit pareil dans les deux sens ?', dit: 'Quel mot se lit pareil dans les deux sens ?', choix: autres.concat(mot), bon: mot, oui: 'Oui : ' + mot + ' se lit aussi à l’envers. C’est un palindrome.', non: 'Lis-le en partant de la dernière lettre : ce n’est pas le même mot.' }); }
  function envers(mot, depart, autres) { return fiche(mot, { texte: 'Lis ' + g(depart) + ' à l’envers. Quel mot trouves-tu ?', dit: 'Lis le mot ' + depart + ' à l’envers. Quel mot trouves-tu ?', choix: autres.concat(mot), bon: mot, oui: 'Oui : ' + depart + ' à l’envers, c’est ' + mot + '.', non: 'Pars de la dernière lettre de ' + g(depart) + ' et remonte.' }); }
  function dico(liste, dernier) {
    var t = liste.slice().sort(function (a, b) { return a.localeCompare(b, 'fr'); }), bon = dernier ? t[2] : t[0], i = 0; while (t[0][i] === t[1][i] && t[1][i] === t[2][i]) i++;
    var r = ['première', 'deuxième', 'troisième', 'quatrième', 'cinquième'][i];
    return fiche(bon, { texte: 'Dans le dictionnaire, quel mot vient en ' + (dernier ? 'dernier' : 'premier') + ' ?', dit: 'Dans le dictionnaire, quel mot vient en ' + (dernier ? 'dernier' : 'premier') + ' : ' + liste.join(', ') + ' ?', choix: liste, bon: bon, oui: 'Dans l’ordre : ' + t.join(', ') + '.', non: 'Le début est pareil : compare à partir de la ' + r + ' lettre.' });
  }
  function nombres(mot, autres) { var n = mot.split('').map(function (c) { return ABC.indexOf(c) + 1; }); return fiche(mot, { texte: 'a = 1, b = 2, c = 3' + T + ' Quel mot cache ' + n.join(' - ') + ' ?', dit: 'Si a vaut 1, b vaut 2, c vaut 3, quel mot se cache derrière : ' + n.join(', ') + ' ?', choix: autres.concat(mot), bon: mot, oui: 'Bravo, tu as cassé le code : ' + n.join(' - ') + ', c’est ' + mot + '.', non: 'Compte sur l’alphabet, lettre par lettre : a, 1 ; b, 2 ; c, 3' + T }); }
  function decale(mot, autres) { var c = mot.split('').map(function (x) { return ABC[(ABC.indexOf(x) + 1) % 26]; }).join(''); return fiche(mot, { texte: 'Chaque lettre a avancé d’une place dans l’alphabet. Que cache ' + g(c) + ' ?', dit: 'Chaque lettre a avancé d’une place dans l’alphabet. Quel mot se cache derrière : ' + c.split('').join(', ') + ' ?', choix: autres.concat(mot), bon: mot, oui: 'Bravo, tu as cassé le code : chaque lettre recule d’une place, et c’est ' + mot + '.', non: 'Recule d’une place : derrière ' + g(c[0]) + ', il y a ' + g(mot[0]) + '. Continue avec les autres.' }); }
  // chaque indice donne une lettre : elle est dans le premier mot, pas dans le second
  function enigme(mot, indices, autres) {
    var n = ['1re', '2e', '3e', '4e', '5e'], d = ['Ma première lettre', 'Ma deuxième', 'Ma troisième', 'Ma quatrième', 'Ma cinquième'];
    return fiche(mot, { indices: indices, texte: 'Qui suis-je ? Chaque lettre est dans le premier mot, pas dans le second.\n' + indices.map(function (x, i) { return n[i] + ' : ' + g(x[0]) + ', pas ' + g(x[1]); }).join('\n'), dit: 'Qui suis-je ? ' + indices.map(function (x, i) { return d[i] + ' est dans ' + x[0] + ', mais pas dans ' + x[1] + '.'; }).join(' '),
      choix: autres.concat(mot), bon: mot, oui: 'Oui : ' + mot.split('').join(', ') + '. C’est le mot ' + mot + ' !', non: 'Vérifie chaque lettre de ce mot avec son indice.' });
  }

  var CINQ = 5;      // énigmes par page : d'abord celles qu'on n'a pas encore écrites
  L.PAGES['9'] = [
    { id: 'alphabet', titre: 'Avant ou après ?', sous: 'L’ordre de l’alphabet', vue: 'abc', tirage: CINQ, fiches: [voisine(1, 'm', ['l', 'o']), voisine(-1, 'r', ['p', 's']), voisine(1, 'u', ['t', 'w']), voisine(-1, 'h', ['i', 'f']), voisine(1, 'j', ['i', 'l']), voisine(-1, 'f', ['g', 'd']), voisine(1, 'x', ['w', 'z'])] },
    { id: 'muettes', titre: 'La lettre muette', sous: 'Celle qu’on n’entend pas', vue: 'chut', tirage: CINQ, fiches: [muette('grand', 'grande', ['t', 's']), muette('petit', 'petite', ['d', 's']), muette('long', 'longue', ['t', 'd']), muette('dent', 'dentiste', ['d', 's']), muette('gros', 'grosse', ['t', 'p']), muette('drap', 'draperie', ['t', 's']), muette('champ', 'champêtre', ['t', 'd'])] },
    { id: 'mbp', titre: 'm ou n ?', sous: 'La règle et son exception', vue: 'mn', tirage: CINQ, fiches: [mn('jambe', 'ja', 'Jambe : ' + MBP.toLowerCase(), MBP), mn('danse', 'da', 'Danse : devant un s, on garde le n.', PASMBP), mn('tempête', 'te', 'Tempête : ' + MBP.toLowerCase(), MBP), mn('bonbon', 'bo', 'Bonbon est une exception : on répète deux fois « bon ».', 'La règle dirait m, mais ce mot est une exception : bon et bon.'), mn('timbre', 'ti', 'Timbre : ' + MBP.toLowerCase(), MBP), mn('montagne', 'mo', 'Montagne : devant un t, on garde le n.', PASMBP), mn('emporter', 'e', 'Emporter : ' + MBP.toLowerCase(), MBP)] },
    { id: 'change', titre: 'Une lettre change tout', sous: 'mouche, bouche, louche…', vue: 'ou', tirage: CINQ, fiches: [change('bouche', 'mouche', 'Elle sert à parler.', ['louche', 'touche']), change('foule', 'poule', 'C’est beaucoup de gens ensemble.', ['boule', 'moule']), change('cent', 'vent', 'C’est dix fois dix.', ['dent', 'lent']), change('four', 'tour', 'On y cuit le pain.', ['jour', 'cour']), change('bille', 'ville', 'C’est une petite boule de verre.', ['fille', 'villa']), change('givre', 'livre', 'Il blanchit les branches en hiver.', ['libre', 'litre'])] },
    { id: 'sons', titre: 'Le son « s »', sous: 's, ss, c ou ç ?', vue: 'ss', tirage: CINQ, fiches: [
      trou('garçon', 'gar', 'ç', ['c', 'g'], 'Garçon : devant o, le c prend une cédille.', { c: 'Devant o, un c sans cédille se lit « k ».', g: 'On lirait « gargon ».' }),
      trou('tasse', 'ta', 'ss', ['s', 'ç'], 'Tasse : entre deux voyelles, il faut deux s.', { s: 'Entre deux voyelles, un seul s se lit « z ».', 'ç': 'La cédille ne sert que devant a, o et u.' }),
      trou('pinceau', 'pin', 'c', ['ç', 'ss'], 'Pinceau : devant e, le c se lit « s » tout seul.', { 'ç': 'Devant e, le c se lit déjà « s » : pas de cédille.', ss: 'Les deux s ne vont qu’entre deux voyelles.' }),
      trou('coussin', 'cou', 'ss', ['s', 'ç'], 'Coussin prend deux s. Avec un seul, ce serait un cousin !', { s: 'Avec un seul s, c’est ton cousin !', 'ç': 'Devant i, pas de cédille.' }, 'On y pose la tête.'),
      trou('leçon', 'le', 'ç', ['c', 's'], 'Leçon : devant o, le c prend une cédille.', { c: 'Devant o, un c sans cédille se lit « k ».', s: 'Entre deux voyelles, un seul s se lit « z ».' }),
      trou('citron', '', 'c', ['ç', 'ss'], 'Citron : devant i, le c se lit « s » tout seul.', { 'ç': 'Devant i, le c se lit déjà « s » : pas de cédille.', ss: 'Un mot ne commence jamais par deux s.' })] },
    { id: 'sonsg', titre: 'g, gu ou ge ?', sous: 'guitare, pigeon, girafe', vue: 'gu', tirage: CINQ, fiches: [
      trou('guitare', '', 'gu', ['g', 'ge'], 'Guitare : devant i, le u garde le g dur.', { g: 'Devant i, un g tout seul se lit « j ».', ge: 'Avec ge, on lit « j ».' }),
      trou('pigeon', 'pi', 'ge', ['g', 'gu'], 'Pigeon : devant o, le e fait dire « j » au g.', { g: 'Devant o, un g tout seul se lit dur, comme dans « gomme ».', gu: 'Avec gu, le g est dur, comme dans « guitare ».' }),
      trou('bague', 'ba', 'gu', ['g', 'ge'], 'Bague : devant e, le u garde le g dur.', { g: 'Devant e, un g tout seul se lit « j ».', ge: 'Avec ge, on lit « j ».' }),
      trou('girafe', '', 'g', ['gu', 'ge'], 'Girafe : devant i, le g se lit « j » tout seul.', { gu: 'Avec gu, le g est dur, comme dans « guitare ».', ge: 'Devant i, le g se lit déjà « j » : pas besoin de e.' }),
      trou('nageoire', 'na', 'ge', ['g', 'gu'], 'Nageoire : devant o, le e fait dire « j » au g.', { g: 'Devant o, un g tout seul se lit dur, comme dans « gomme ».', gu: 'Avec gu, le g est dur, comme dans « guitare ».' }),
      trou('gomme', '', 'g', ['gu', 'ge'], 'Gomme : devant o, le g est dur tout seul.', { gu: 'Devant o, le g est déjà dur : pas besoin de u.', ge: 'Avec ge, on lit « j ».' })] },
    { id: 'miroir', titre: 'Les mots miroirs', sous: 'À l’endroit, à l’envers', vue: 'non', tirage: CINQ, fiches: [miroir('radar', ['radis', 'rater']), envers('trop', 'port', ['porte', 'trot']), miroir('kayak', ['kiwi', 'canoë']), envers('zen', 'nez', ['zoo', 'une']), miroir('rotor', ['robot', 'retour']), envers('cas', 'sac', ['cap', 'cage'])] },
    { id: 'anagrammes', titre: 'Les lettres mélangées', sous: 'Les anagrammes', vue: 'mot', tirage: CINQ, fiches: [anagramme('niche', 'chien', ['riche', 'chance']), anagramme('loin', 'lion', ['long', 'lune']), anagramme('signe', 'singe', ['ligne', 'songe']), anagramme('trace', 'carte', ['craie', 'tarte']), anagramme('magie', 'image', ['mage', 'page']), anagramme('barre', 'arbre', ['barbe', 'rare']), anagramme('charme', 'marche', ['manche', 'chambre'])] },
    { id: 'dico', titre: 'Le premier du dictionnaire', sous: 'Des mots presque pareils', vue: 'az', tirage: CINQ, fiches: [dico(['plante', 'plage', 'planche']), dico(['course', 'coup', 'couleur'], true), dico(['sirop', 'singe', 'sirène']), dico(['tristesse', 'tricot', 'triangle']), dico(['mouton', 'mousse', 'moulin'], true), dico(['chanson', 'chaton', 'chameau'])] },
    { id: 'code', titre: 'Le code secret', sous: 'Des nombres et des lettres', vue: 'clef', tirage: CINQ, fiches: [nombres('chat', ['char', 'chou']), decale('lune', ['dune', 'luge']), nombres('pont', ['port', 'vent']), decale('tigre', ['titre', 'tiare']), nombres('jeudi', ['jeune', 'lundi']), decale('robe', ['rose', 'rude'])] },
    { id: 'enigmes', titre: 'Qui suis-je ?', sous: 'Une lettre par indice', vue: 'qui', tirage: 4, fiches: [
      enigme('loup', [['lame', 'dame'], ['roue', 'rue'], ['mur', 'mer'], ['pont', 'tonne']], ['coup', 'long']), enigme('nuit', [['nid', 'dix'], ['mur', 'mer'], ['lit', 'lot'], ['tard', 'dard']], ['huit', 'noir']),
      enigme('rose', [['rat', 'tas'], ['roue', 'rue'], ['sac', 'lac'], ['peur', 'pour']], ['robe', 'pose']), enigme('banc', [['bol', 'loup'], ['mal', 'mil'], ['non', 'sol'], ['cri', 'ris']], ['bond', 'dans']),
      enigme('jupe', [['jeu', 'feu'], ['mur', 'mer'], ['pain', 'main'], ['peur', 'pour']], ['juge', 'dupe'])] }
  ];
  // pour annees.js et english.js
  function glisse(m, n) { return m.split('').map(function (x) { return ABC[(ABC.indexOf(x) + n) % 26]; }).join(''); }
  function miroirABC(m) { return m.split('').map(function (x) { return ABC[25 - ABC.indexOf(x)]; }).join(''); }
  L.POSER = { g: g, fiche: fiche, trou: trou, dico: dico, anagramme: anagramme, enigme: enigme, glisse: glisse, miroirABC: miroirABC, ABC: ABC };
})();
