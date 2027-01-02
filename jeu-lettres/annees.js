// L'école des lettres, une étape par année d'école : ce que le CP, le CE1, le CE2, le CM1 et le CM2 ajoutent, puis le rangement de toutes les pages en six
// étapes (L.MARCHES). Une page vit dans une série (p.s), la case où son travail est gardé : '3' et '4' la maternelle, '7' le CP, '9' les énigmes ; on ajoute à la fin, on ne renomme rien.
// Les réponses sont recalculées par verifier.js.
(function () {
  'use strict';
  var L = window.Lettres, P = L.POSER, T = '…', g = P.g, fiche = P.fiche, trou = P.trou, ABC = P.ABC, CINQ = 5;
  function cap(m) { return m[0].toUpperCase() + m.slice(1); }
  function lirait(avant, c, apres) { return 'On lirait ' + g(avant + c + apres) + '. Écoute encore le mot.'; }

  // ---------- CP ----------
  function son(mot, avant, bon, autres) { var n = {}, apres = mot.slice(avant.length + bon.length); autres.forEach(function (c) { n[c] = lirait(avant, c, apres); }); return trou(mot, avant, bon, autres, cap(mot) + ' : on entend ' + g(bon) + '.', n); }
  var FORME = { b: 'un b, la barre d’abord, puis le ventre.', d: 'un d, le ventre d’abord, puis la barre.', p: 'un p, sa barre descend sous la ligne.' };
  function jumelle(mot, avant) { var bon = mot[avant.length], n = {}, autres = 'bdp'.replace(bon, '').split(''); autres.forEach(function (c) { n[c] = lirait(avant, c, mot.slice(avant.length + 1)); }); return trou(mot, avant, bon, autres, cap(mot) + ' : ' + FORME[bon], n); }
  L.PAGES['7'] = L.PAGES['7'].concat([
    { id: 'sons1', titre: 'Deux lettres, un son', sous: 'ou on oi an in ch', vue: 'ou', tirage: CINQ, fiches: [son('mouton', 'm', 'ou', ['on', 'oi']), son('savon', 'sav', 'on', ['ou', 'an']), son('poire', 'p', 'oi', ['ou', 'a']), son('ruban', 'rub', 'an', ['on', 'in']), son('lapin', 'lap', 'in', ['an', 'ou']), son('cheval', '', 'ch', ['j', 's'])] },
    { id: 'jumelles', titre: 'b, d ou p ?', sous: 'Elles se ressemblent', vue: 'bd', tirage: CINQ, fiches: [jumelle('robot', 'ro'), jumelle('malade', 'mala'), jumelle('jupe', 'ju'), jumelle('banane', ''), jumelle('tapis', 'ta'), jumelle('domino', '')] }
  ]);

  // ---------- CE1 ----------
  function dico1(liste, dernier) {
    var t = liste.slice().sort(), bon = dernier ? t[2] : t[0], x = P.dico(liste, dernier).q;
    return fiche(bon, { texte: x.texte, dit: x.dit, choix: liste, bon: bon, oui: x.oui, non: 'Regarde la première lettre de chaque mot, puis récite l’alphabet.' });
  }
  var ACC = { 'é': 'Avec é, on entend la fin de « café ».', 'è': 'Avec è, on entend le début de « elle ».', e: 'Sans accent, on entend le « e » de « petit ».' };
  function accent(mot, avant) { var bon = mot[avant.length], a = bon === 'é' ? ['è', 'e'] : ['é', 'e'], n = {}; a.forEach(function (c) { n[c] = ACC[c]; }); return trou(mot, avant, bon, a, cap(mot) + ' : ' + { 'é': 'é, accent aigu.', 'è': 'è, accent grave.', 'ê': 'ê, accent circonflexe.' }[bon], n); }
  function fin(mot, avant, autreSon) {
    var bon = mot.slice(avant.length), fem = /le$/.test(bon), jumeau = fem ? bon.slice(0, -2) : bon + 'le', art = fem ? 'une' : 'un', n = {};
    n[jumeau] = 'Regarde le petit mot devant : « un » ou « une » ?'; n[autreSon] = lirait(avant, autreSon, '');
    return fiche(mot, { texte: g(art + ' ' + avant + T) + ' : que faut-il écrire ?', dit: cap(art) + ' ' + mot + '. Que faut-il écrire à la fin du mot ?', choix: [jumeau, autreSon, bon], bon: bon, oui: cap(art) + ' ' + mot + ' : après ' + g(art) + ', on écrit -' + bon + '.', non: n });
  }

  // ---------- CE2 ----------
  function famille(mot, base, oui, autres) { return fiche(mot, { texte: 'Quel mot est de la famille de ' + g(base) + ' ?', dit: 'Quel mot est de la famille de ' + base + ' ?', choix: autres.concat(mot), bon: mot, oui: oui, non: 'Il commence presque pareil, mais il ne parle pas de ' + g(base) + '.' }); }
  var IM = 'Devant m, b et p, on écrit im-.', IN = 'im- ne vient que devant m, b ou p.', RIEN = 'Ce mot-là n’existe pas.', ENCORE = 'Re-, ici, veut dire « encore ».';
  function contraire(mot, base, non) { return fiche(mot, { texte: 'Quel est le contraire de ' + g(base) + ' ?', dit: 'Quel est le contraire de ' + base + ' ?', choix: Object.keys(non).concat(mot), bon: mot, oui: cap(mot) + ', c’est le contraire de ' + base + '.', non: non }); }
  function ajoute(mot, base, indice, autres) { return fiche(mot, { texte: 'Ajoute une lettre à ' + g(base) + '. ' + indice, dit: 'Ajoute une seule lettre au mot ' + base + '. ' + indice, choix: autres.concat(mot), bon: mot, oui: 'Oui : ' + base + ', ' + mot + '. Une lettre de plus, et tout change !', non: 'Il y a bien une lettre de plus, mais relis l’indice : ' + indice }); }
  function initiales(mot, liste, autres) { return fiche(mot, { liste: liste, texte: 'Prends la première lettre de chaque mot : ' + liste.join(', ') + '. Quel mot lis-tu ?', dit: 'Prends la première lettre de chaque mot : ' + liste.join(', ') + '. Quel mot lis-tu ?', choix: autres.concat(mot), bon: mot, oui: 'Oui : ' + mot.split('').join(', ') + '. C’est le mot ' + mot + ' !', non: 'Prends juste la première lettre de chaque mot, dans l’ordre.' }); }

  // ---------- CM1 ----------
  var DEUX = 'Après un a au début, la lettre est souvent double : apprendre, arrêter, attendre.';
  function double(mot, lettre, oui) { return trou(mot, 'a', lettre + lettre, [lettre], oui, DEUX); }
  function simple(mot, lettre, dedans) { return trou(mot, 'a', lettre, [lettre + lettre], cap(mot) + ' : un a, puis ' + g(dedans) + '.', 'Cherche le mot caché dedans : ' + g(dedans) + '. On ajoute juste un a devant.'); }
  function sens(mot, dire, oui, autres) { return fiche(mot, { texte: 'Quel mot veut dire ' + g(dire) + ' ?', dit: 'Quel mot veut dire : ' + dire + ' ?', choix: autres.concat(mot), bon: mot, oui: oui, non: 'Il est de la même famille, mais il veut dire autre chose.' }); }

  // ---------- CM2 ----------
  function racines(mot, langue, a, b, oui, non) { return fiche(mot, { texte: 'Quel mot est fait de deux mots ' + langue + ' : ' + g(a) + ' et ' + g(b) + ' ?', dit: 'Quel mot est fait de deux mots ' + langue + ' : ' + a + ', et ' + b + ' ?', choix: Object.keys(non).concat(mot), bon: mot, oui: oui, non: non }); }
  function veut(d, s) { return cap(d) + ' veut dire ' + g(s) + '.'; }
  function savant(mot, nom, oui, autres) { var n = {}; Object.keys(autres).forEach(function (k) { n[k] = 'Celui-là va avec ' + g(autres[k]) + '.'; }); return fiche(mot, { texte: 'Quel adjectif savant va avec ' + g(nom) + ' ?', dit: 'Quel adjectif savant va avec : ' + nom + ' ?', choix: Object.keys(autres).concat(mot), bon: mot, oui: oui, non: n }); }
  function trois(mot, autres) { var c = P.glisse(mot, 3); return fiche(mot, { texte: 'Chaque lettre a avancé de trois places dans l’alphabet. Que cache ' + g(c) + ' ?', dit: 'Chaque lettre a avancé de trois places dans l’alphabet. Quel mot se cache derrière : ' + c.split('').join(', ') + ' ?', choix: autres.concat(mot), bon: mot, oui: 'Bravo, tu as cassé le code : chaque lettre recule de trois places, et c’est ' + mot + '.', non: 'Recule de trois places : d cache a, e cache b, f cache c…' }); }
  function retourne(mot, autres) { var c = P.miroirABC(mot); return fiche(mot, { texte: 'L’alphabet est retourné : a devient z, b devient y, c devient x… Que cache ' + g(c) + ' ?', dit: 'L’alphabet est retourné : a devient z, b devient y, c devient x. Quel mot se cache derrière : ' + c.split('').join(', ') + ' ?', choix: autres.concat(mot), bon: mot, oui: 'Bravo, tu as cassé le code : l’alphabet à l’envers cachait ' + mot + '.', non: 'Compte depuis l’autre bout de l’alphabet : z cache a, y cache b, x cache c…' }); }

  L.PAGES['9'] = L.PAGES['9'].concat([
    { id: 'dico1', titre: 'L’alphabet pour ranger', sous: 'La première lettre suffit', vue: 'abc', tirage: CINQ, fiches: [dico1(['canard', 'arbre', 'ballon']), dico1(['poule', 'renard', 'mouton'], true), dico1(['girafe', 'hibou', 'fleur']), dico1(['tomate', 'valise', 'salade'], true), dico1(['jardin', 'nuage', 'herbe']), dico1(['lapin', 'koala', 'miel'])] },
    { id: 'accents', titre: 'é, è, ê ou e ?', sous: 'Le bon accent', vue: 'é', tirage: CINQ, fiches: [accent('mère', 'm'), accent('fée', 'f'), accent('tête', 't'), accent('cinéma', 'cin'), accent('fenêtre', 'fen'), accent('lièvre', 'li')] },
    { id: 'eil', titre: 'Un soleil, une abeille', sous: '-eil ou -eille ?', vue: 'il', tirage: CINQ, fiches: [fin('soleil', 'sol', 'ail'), fin('abeille', 'ab', 'aille'), fin('travail', 'trav', 'eil'), fin('bataille', 'bat', 'eille'), fin('réveil', 'rév', 'ail'), fin('médaille', 'méd', 'eille')] },
    { id: 'familles', titre: 'La famille du mot', sous: 'fleur, fleuriste…', vue: 'mots', tirage: CINQ, fiches: [famille('fleuriste', 'fleur', 'Un fleuriste vend des fleurs.', ['fleuve', 'flûte']), famille('laitier', 'lait', 'Un laitier vend du lait.', ['lainage', 'laideur']), famille('terrien', 'terre', 'Un terrien habite la Terre.', ['terrible', 'terminus']), famille('marin', 'mer', 'Un marin voyage sur la mer.', ['marron', 'marché']), famille('refroidir', 'froid', 'Refroidir, c’est devenir plus froid.', ['réfléchir', 'refermer']), famille('chauffer', 'chaud', 'Chauffer, c’est rendre plus chaud.', ['chausser', 'chauve'])] },
    { id: 'contraires', titre: 'Les débuts qui disent non', sous: 'in-, im-, dé-, mal-', vue: 'in', tirage: CINQ, fiches: [contraire('injuste', 'juste', { imjuste: IN, 'déjuste': RIEN }), contraire('défaire', 'faire', { infaire: RIEN, refaire: ENCORE }), contraire('imprudent', 'prudent', { inprudent: IM, 'déprudent': RIEN }), contraire('invisible', 'visible', { imvisible: IN, 'dévisible': RIEN }), contraire('déplier', 'plier', { implier: RIEN, replier: ENCORE }), contraire('malchance', 'chance', { inchance: RIEN, imchance: RIEN }), contraire('impatient', 'patient', { inpatient: IM, 'dépatient': RIEN })] },
    { id: 'ajoute', titre: 'Une lettre de plus', sous: 'cou, clou, cour…', vue: 'ou', tirage: CINQ, fiches: [ajoute('route', 'roue', 'Les voitures y roulent.', ['rouge', 'troue']), ajoute('clou', 'cou', 'On le plante avec un marteau.', ['coup', 'cour']), ajoute('moto', 'mot', 'Elle a deux roues et un moteur.', ['mont', 'mots']), ajoute('jours', 'ours', 'Une semaine en a sept.', ['cours', 'fours']), ajoute('nuage', 'nage', 'Il donne la pluie.', ['nager', 'nagez']), ajoute('film', 'fil', 'On le regarde au cinéma.', ['file', 'fils'])] },
    { id: 'initiales', titre: 'Le mot caché', sous: 'La première lettre de chaque mot', vue: 'qui', tirage: CINQ, fiches: [initiales('panda', ['pomme', 'arbre', 'nuage', 'dent', 'ami'], ['panne', 'pente']), initiales('hibou', ['herbe', 'image', 'ballon', 'orange', 'usine'], ['bijou', 'hiver']), initiales('avion', ['arbre', 'vent', 'image', 'ours', 'nid'], ['avril', 'camion']), initiales('cactus', ['cave', 'ami', 'canard', 'table', 'une', 'sac'], ['castor', 'cartes']), initiales('radis', ['roue', 'ami', 'dent', 'image', 'sable'], ['radio', 'rames']), initiales('tortue', ['table', 'ours', 'rose', 'tigre', 'une', 'escargot'], ['torche', 'sortie'])] },
    { id: 'doubles', titre: 'Une lettre ou deux ?', sous: 'agrandir, arriver', vue: 'rr', tirage: CINQ, fiches: [double('arriver', 'r', 'Arriver : deux r.'), simple('agrandir', 'g', 'grand'), double('attraper', 't', 'Attraper : deux t, mais un seul p.'), simple('alourdir', 'l', 'lourd'), double('appeler', 'p', 'Appeler : deux p, mais un seul l.'), simple('aplatir', 'p', 'plat')] },
    { id: 'fins', titre: 'Les fins qui parlent', sous: '-able, -eur, -ette', vue: 'eur', tirage: CINQ, fiches: [sens('lavable', 'qu’on peut laver', 'Lavable : la fin -able veut dire « qu’on peut ».', ['lavage', 'laveur']), sens('danseur', 'celui qui danse', 'Danseur : la fin -eur dit qui fait l’action.', ['danse', 'dansant']), sens('fillette', 'petite fille', 'Fillette : la fin -ette veut dire « petite ».', ['filleul', 'fils']), sens('ourson', 'petit de l’ours', 'Ourson : la fin -on veut dire ici « petit ».', ['ourse', 'oursin']), sens('blancheur', 'couleur blanche', 'Blancheur : la fin -eur change l’adjectif en nom.', ['blanchir', 'blanche']), sens('rosier', 'plante qui donne des roses', 'Rosier : la fin -ier nomme ici la plante.', ['rose', 'rosette']), sens('rougir', 'devenir rouge', 'Rougir : la fin -ir veut dire ici « devenir ».', ['rougeur', 'rougeole'])] },
    { id: 'racines', titre: 'Les briques des mots', sous: 'Du grec et du latin', vue: 'logie', tirage: CINQ, fiches: [
      racines('téléphone', 'grecs', 'loin', 'voix', 'Téléphone : télé, loin, et phone, la voix.', { 'mégaphone': veut('méga', 'grand'), microphone: veut('micro', 'petit') }),
      racines('géologie', 'grecs', 'terre', 'étude', 'Géologie : géo, la terre, et logie, l’étude.', { zoologie: veut('zoo', 'animal'), 'écologie': veut('éco', 'maison') }),
      racines('biologie', 'grecs', 'vie', 'étude', 'Biologie : bio, la vie, et logie, l’étude.', { 'géologie': veut('géo', 'terre'), 'écologie': veut('éco', 'maison') }),
      racines('télescope', 'grecs', 'loin', 'regarder', 'Télescope : télé, loin, et scope, regarder.', { microscope: veut('micro', 'petit'), 'périscope': veut('péri', 'autour') }),
      racines('hexagone', 'grecs', 'six', 'angle', 'Hexagone : hexa, six, et gone, l’angle.', { pentagone: veut('penta', 'cinq'), polygone: veut('poly', 'plusieurs') }),
      racines('polygone', 'grecs', 'plusieurs', 'angle', 'Polygone : poly, plusieurs, et gone, l’angle.', { hexagone: veut('hexa', 'six'), pentagone: veut('penta', 'cinq') }),
      racines('carnivore', 'latins', 'viande', 'dévorer', 'Carnivore : carni, la viande, et vore, dévorer.', { herbivore: veut('herbi', 'herbe'), omnivore: veut('omni', 'tout') })] },
    { id: 'savants', titre: 'Les adjectifs savants', sous: 'la nuit, nocturne', vue: 'nuit', tirage: CINQ, fiches: [
      savant('nocturne', 'la nuit', 'Nocturne : un hibou est un oiseau nocturne.', { nuageux: 'le nuage', matinal: 'le matin' }), savant('aquatique', 'l’eau', 'Aquatique : le nénuphar est une plante aquatique.', { terrestre: 'la terre', 'aérien': 'l’air' }),
      savant('paternel', 'le père', 'Paternel : le grand-père paternel est le père du père.', { maternel: 'la mère', fraternel: 'le frère' }), savant('urbain', 'la ville', 'Urbain : un bus urbain roule en ville.', { rural: 'la campagne', marin: 'la mer' }),
      savant('équestre', 'le cheval', 'Équestre : une statue équestre montre quelqu’un à cheval.', { canin: 'le chien', 'félin': 'le chat' }), savant('oculaire', 'l’œil', 'Oculaire : un témoin oculaire a vu de ses yeux.', { dentaire: 'la dent', nasal: 'le nez' }),
      savant('lunaire', 'la lune', 'Lunaire : le sol lunaire est gris.', { solaire: 'le soleil', stellaire: 'l’étoile' })] },
    { id: 'anagrammes2', titre: 'Les longues anagrammes', sous: 'Toutes les lettres, un autre mot', vue: 'mot', tirage: CINQ, fiches: [P.anagramme('parisien', 'aspirine', ['parasite', 'patineur']), P.anagramme('rivage', 'virage', ['visage', 'rivale']), P.anagramme('source', 'course', ['sourde', 'courte']), P.anagramme('troupe', 'poutre', ['trompe', 'poudre']), P.anagramme('malice', 'limace', ['milice', 'calme']), P.anagramme('patrie', 'pirate', ['partir', 'tapis'])] },
    { id: 'code2', titre: 'Les codes des espions', sous: 'Trois places, ou à l’envers', vue: 'clef', tirage: CINQ, fiches: [trois('jardin', ['gratin', 'jasmin']), retourne('hiver', ['livre', 'rives']), trois('orage', ['otage', 'usage']), retourne('cabane', ['banane', 'cadran']), trois('voyage', ['virage', 'visage']), retourne('castor', ['carton', 'cactus'])] },
    { id: 'enigmes2', titre: 'Qui suis-je, en cinq lettres ?', sous: 'Cinq indices', vue: 'qui', tirage: 4, fiches: [
      P.enigme('ruche', [['roue', 'joue'], ['mur', 'mer'], ['cou', 'fou'], ['chat', 'rat'], ['mer', 'mur']], ['riche', 'rugby']), P.enigme('sable', [['sac', 'lac'], ['mal', 'mil'], ['bol', 'sol'], ['lit', 'nid'], ['mer', 'mur']], ['sabre', 'fable']),
      P.enigme('ombre', [['loup', 'lune'], ['mur', 'dur'], ['bal', 'mal'], ['rue', 'lue'], ['feu', 'fou']], ['ongle', 'ambre']), P.enigme('piano', [['pont', 'tonne'], ['lit', 'lot'], ['mal', 'mil'], ['nez', 'fez'], ['bol', 'bal']], ['piste', 'pieds']),
      P.enigme('jouet', [['jeu', 'feu'], ['roi', 'rire'], ['mur', 'mer'], ['mer', 'mur'], ['toi', 'moi']], ['jouer', 'fouet'])] }
  ]);

  // ---------- les six étapes ----------
  Object.keys(L.PAGES).forEach(function (s) { L.PAGES[s].forEach(function (p) { p.s = s; }); });
  function page(x) { var k = x.split(':'), p = L.PAGES[k[0]].filter(function (y) { return y.id === k[1]; })[0]; if (!p) throw new Error('page inconnue : ' + x); return p; }
  L.page = page; L.etape = function (s, ids) { return ids.split(' ').map(function (i) { return page(s + ':' + i); }); };
  L.NOMS = ['Je trace, je reconnais', 'Mes lettres attachées', 'L’alphabet et les sons', 'Les familles de lettres', 'Les lettres en jeu', 'Les secrets des mots'];
  L.MARCHES = [
    L.PAGES['3'].concat(L.PAGES['4']),
    L.etape('7', 'pointes boucles ronds ponts malices liaisons1 liaisons2 mots1 sons1 jumelles mots2'),
    L.etape('9', 'alphabet dico1 mbp change sons sonsg accents eil'),
    L.etape('9', 'muettes familles contraires miroir ajoute initiales dico'),
    L.etape('9', 'doubles fins anagrammes code enigmes'),
    L.etape('9', 'racines savants anagrammes2 code2 enigmes2')
  ];
  // le niveau où chaque page des deux premières étapes devient facile (pour Joueurs.avance) ; plus haut, on commence par la première page
  L.DES = [L.NIVEAUX['3'].concat(L.NIVEAUX['4']), [6, 6, 6.2, 6.3, 6.4, 6.5, 6.6, 6.7, 6.8, 6.9, 7]];
  // le cours anglais, avec ses lettres, ses sons et ses mots à lui, seulement quand la page est en anglais
  if (typeof document !== 'undefined' && window.Joueurs && Joueurs.langue && Joueurs.langue() === 'en') document.write('<script src="english.js"><\/script>');
})();
