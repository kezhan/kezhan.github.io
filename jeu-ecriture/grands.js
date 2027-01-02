// Mon cahier d'écriture : les grandes pages. Leur année d'école est dite dans annees.js.
// Il faut d'abord trouver quoi écrire (le bon accent, le bon pluriel, le bon mot…), le retenir, ou l'entendre ; puis l'écrire en attaché, sans modèle.
// q : texte (sur l'étiquette), dit (ce que dit la voix, sinon le texte), aide (après une erreur), oui (la règle, quand c'est écrit),
//     pieges : les mauvaises réponses que le jeu reconnaît quand on les écrit, avec leur explication. Contrôlé par verifier.js.
(function () {
  'use strict';
  var M = window.Modeles, ICI = '……';
  function q(txt, texte, aide, oui, pieges, dit) { return M.fiche('cur', txt, '', '', { q: { texte: texte, dit: dit || texte.replace('« ', '').replace(' »', ''), aide: aide, oui: oui, pieges: pieges || {} } }); }
  // une phrase à trou : la voix lit la phrase entière (à l'oreille, tous les pièges sont pareils)
  function trou(txt, phrase, aide, oui, pieges) { return q(txt, phrase, aide, oui, pieges, 'Écris le mot : ' + txt + '. ' + phrase.replace(ICI, txt)); }
  // un verbe ou un adjectif à accorder : la voix marque le trou sans donner la réponse
  function accorde(txt, base, phrase, aide, oui, pieges) { return q(txt, base + ' → ' + phrase, aide, oui, pieges, base + '. ' + phrase.replace(ICI, '…, à toi') + '.'); }
  function propre(txt, phrase, oui, pieges) { return q(txt, '« ' + phrase + ' » Quel mot a perdu sa majuscule ?', 'Cherche le nom d’une personne, d’une ville, d’un pays ou d’un fleuve.', oui, pieges); }
  function accent(txt, nu, phrase, aide) { return q(txt, '« ' + phrase + ' » Écris « ' + nu + ' » avec son accent.', aide, 'Oui : ' + txt + '. ' + aide, {}, phrase.replace(nu, txt) + ' Écris le mot ' + txt + ', avec son accent.'); }
  function savant(txt, def, aide, pieges) { return q(txt, def, aide, 'Oui : ' + txt + '. ' + aide, pieges, 'Écris le mot : ' + txt + '. ' + def); }

  var SEUL = ['cote', 'memoire'], REFLECHIR = ['question'], DICTEE = ['dictee'];
  M.ETAPES['9'] = [
    { id: 'maj3', titre: 'Les majuscules (3)', sous: 'D F G H K O', vue: 'G', phases: SEUL, fiches: M.serie('cur', ['O', 'D', 'F', 'H', 'K', 'G']) },
    { id: 'maj4', titre: 'Les majuscules rares', sous: 'Q T U V W X Y Z', vue: 'Z', phases: SEUL, fiches: M.serie('cur', ['T', 'V', 'U', 'Q', 'X', 'Z', 'Y', 'W']) },
    { id: 'propres', titre: 'La majuscule perdue', sous: 'Les noms propres', vue: 'Aa', phases: REFLECHIR, fiches: [
      propre('Lyon', 'Mon cousin habite à lyon.', 'Lyon est le nom d’une ville : majuscule.', { lyon: 'C’est bien ce mot : donne-lui sa majuscule.', Cousin: 'Un cousin, c’est un nom commun. Cherche la ville.' }),
      propre('Italie', 'Cet été, nous partons en italie.', 'L’Italie est un pays : majuscule.', { italie: 'C’est bien ce mot : donne-lui sa majuscule.', 'Été': 'Les saisons n’ont pas de majuscule. Cherche le pays.' }),
      propre('Léa', 'Chaque samedi, léa nage à la piscine.', 'Léa est un prénom : majuscule.', { 'léa': 'C’est bien ce mot : donne-lui sa majuscule.', Samedi: 'Les jours n’ont pas de majuscule. Cherche une personne.' }),
      propre('Rhône', 'En juillet, le rhône coule moins vite.', 'Le Rhône est un fleuve : majuscule. Les mois n’en ont pas.', { 'rhône': 'C’est bien ce mot : donne-lui sa majuscule.', Juillet: 'Les mois n’ont pas de majuscule. Cherche le fleuve.' }),
      propre('Espagnol', 'Un espagnol m’apprend à parler italien.', 'Un Espagnol est une personne : majuscule. L’italien est une langue : pas de majuscule.', { espagnol: 'C’est bien ce mot : donne-lui sa majuscule.', Italien: 'Ici, l’italien est une langue : pas de majuscule. Cherche une personne.' })] },
    { id: 'accents9', titre: 'Le bon accent', sous: 'Aigu, grave ou circonflexe ?', vue: 'é è ê', phases: REFLECHIR, fiches: [
      accent('blé', 'ble', 'Le ble pousse dans le champ.', 'On entend « é », comme dans « été » : c’est un accent aigu.'),
      accent('zèbre', 'zebre', 'Le zebre a des rayures.', 'Devant une syllabe qui finit par un e muet, c’est un accent grave.'),
      accent('forêt', 'foret', 'Les arbres de la foret sont hauts.', 'Pense à « forestier » : le s disparu est devenu un accent circonflexe.'),
      accent('rivière', 'riviere', 'La riviere coule vers la mer.', 'Devant une syllabe qui finit par un e muet, c’est un accent grave.'),
      accent('hôpital', 'hopital', 'Le malade va à l’hopital.', 'Pense à « hospitalier » : le s disparu est devenu un accent circonflexe.'),
      accent('fenêtre', 'fenetre', 'Ouvre la fenetre, il fait chaud.', 'Pense à « défenestrer » : le s disparu est devenu un accent circonflexe.')] },
    { id: 'copie', titre: 'Je lis, je cache, j’écris', sous: 'De l’imprimé à l’attaché', vue: 'abc', phases: ['copie'], fiches: M.serie('cur', ['Il pleut ici.', 'Zoé a froid.', 'L’ours dort.', 'Quelle joie !', 'Où es-tu ?', 'Hugo a ri, lui.']) },
    { id: 'pluriels', titre: 'Un, des…', sous: 'Les pluriels qui étonnent', vue: 'des', phases: REFLECHIR, fiches: [
      q('gâteaux', 'Un gâteau, des ' + ICI, 'Les noms en -eau prennent un x au pluriel.', 'Un gâteau, des gâteaux : les noms en -eau prennent un x.', { 'gâteaus': 'Pas de s ici : les noms en -eau prennent un x.', 'gâteau': 'Il y en a plusieurs : il manque la lettre du pluriel.' }, 'Un gâteau, des… Écris la suite.'),
      q('clous', 'Un clou, des ' + ICI, 'Les noms en -ou prennent un s, sauf sept.', 'Un clou, des clous : presque tous les noms en -ou prennent un s.', { cloux: 'Clou n’est pas dans les sept exceptions : il prend un s.', clou: 'Il y en a plusieurs : il manque la lettre du pluriel.' }, 'Un clou, des… Écris la suite.'),
      q('bijoux', 'Un bijou, des ' + ICI, 'Bijou est une des sept exceptions en -ou, comme caillou, chou et genou.', 'Un bijou, des bijoux : comme caillou, chou, genou, hibou, joujou et pou.', { bijous: 'Bijou est une exception, comme caillou et chou : un x.', bijou: 'Il y en a plusieurs : il manque la lettre du pluriel.' }, 'Un bijou, des… Écris la suite.'),
      q('chevaux', 'Un cheval, des ' + ICI, 'Beaucoup de noms en -al font leur pluriel en -aux.', 'Un cheval, des chevaux : -al devient -aux.', { chevals: 'On ne dit pas « des chevals » : -al devient -aux.', cheveaux: 'Pas de e devant -aux : cheval, chevaux.' }, 'Un cheval, des… Écris la suite.'),
      q('nez', 'Un nez, des ' + ICI, 'Un nom qui finit déjà par s, x ou z ne change pas au pluriel.', 'Un nez, des nez : un nom en -s, -x ou -z ne change pas.', { nezs: 'Un nom en -z ne change pas au pluriel.', nezes: 'Un nom en -z ne change pas au pluriel.' }, 'Un nez, des… Écris la suite.'),
      q('carnavals', 'Un carnaval, des ' + ICI, 'Bal, carnaval, chacal, festival et régal prennent simplement un s.', 'Un carnaval, des carnavals : comme bal, chacal, festival et régal.', { carnavaux: 'Carnaval est une exception, comme bal et festival : un s.', carnaval: 'Il y en a plusieurs : il manque la lettre du pluriel.' }, 'Un carnaval, des… Écris la suite.')] },
    { id: 'homophones', titre: 'Pareils à l’oreille', sous: 'mer, mère ou maire ?', vue: 'ou', phases: REFLECHIR, fiches: [
      trou('sont', 'Mes amis ' + ICI + ' partis.', 'Essaie de dire « étaient » à la place.', 'Mes amis étaient partis : c’est le verbe être, sont.', { son: '« Son », c’est le sien. Ici, on peut dire « étaient » : c’est le verbe être.' }),
      trou('verre', 'Je bois un ' + ICI + ' d’eau.', 'C’est l’objet dans lequel on boit.', 'Un verre pour boire : deux r et un e.', { vert: '« Vert », c’est la couleur. Ici, on boit dedans.', ver: '« Ver », c’est le ver de terre. Ici, on boit dedans.', vers: '« Vers », c’est une direction. Ici, on boit dedans.' }),
      trou('maire', 'Le ' + ICI + ' travaille à la mairie.', 'Regarde bien : le mot est caché dans « mairie ».', 'Le maire travaille à la mairie : même famille.', { mer: 'La mer, c’est l’eau salée. Ici, pense à la mairie.', 'mère': 'La mère, c’est la maman. Ici, pense à la mairie.' }),
      trou('peau', 'Le serpent change de ' + ICI + '.', 'C’est ce qui recouvre son corps.', 'La peau recouvre le corps : p, e, a, u.', { pot: 'Un pot, c’est un récipient. Ici, cela recouvre le corps.' }),
      trou('temps', 'Je n’ai pas le ' + ICI + ' de jouer.', 'Pense à « temporaire » : il y a un p qu’on n’entend pas.', 'Le temps, comme temporaire : t, e, m, p, s.', { tant: '« Tant » veut dire tellement. Ici, c’est une durée.', tend: '« Tend », c’est le verbe tendre. Ici, c’est une durée.' }),
      trou('voix', 'Elle chante d’une belle ' + ICI + '.', 'Pense à « vocal » : c’est le son que fait la gorge.', 'La voix pour chanter prend un x, même au singulier.', { voie: 'Une voie, c’est un chemin. Ici, on chante.', vois: '« Vois », c’est le verbe voir. Ici, on chante.' })] },
    { id: 'dictee9', titre: 'La dictée des petits mots', sous: 'Ils s’écrivent toujours pareil', vue: 'dis', phases: DICTEE, fiches: M.serie('cur', ['jamais', 'toujours', 'beaucoup', 'longtemps', 'maintenant', 'quelquefois']) },
    { id: 'verbes', titre: 'Le verbe à sa place', sous: 'Présent, futur, imparfait', vue: 'je', phases: REFLECHIR, fiches: [
      accorde('finiras', 'finir, au futur', 'demain, tu ' + ICI, 'Avec « tu », le verbe finit presque toujours par un s.', 'Tu finiras : avec tu, un s à la fin.', { finira: 'Avec « tu », il faut un s à la fin.', finieras: 'Finir n’a pas de e : garde « finir » et ajoute -as.' }),
      accorde('mangeons', 'manger, au présent', 'nous ' + ICI, 'Il faut garder le son « j » devant le o.', 'Nous mangeons : le e garde le son « j » devant le o.', { mangons: 'On lirait « man-gon » : il faut un e après le g.' }),
      accorde('lançons', 'lancer, au présent', 'nous ' + ICI, 'Il faut garder le son « s » devant le o.', 'Nous lançons : la cédille garde le son « s » devant le o.', { lanceons: 'Le e, c’est pour le g. Le c, lui, prend une cédille.', lansons: 'Garde le c de « lancer », avec sa cédille.' }),
      accorde('jouaient', 'jouer, à l’imparfait', 'autrefois, ils ' + ICI, 'Avec « ils », l’imparfait finit par -aient.', 'Ils jouaient : -aient, même si on entend seulement « è ».', { jouait: 'Ça, c’est avec « il ». Ici, ils sont plusieurs : -aient.', jouais: 'Ça, c’est avec « je » ou « tu ». Ici : -aient.' }),
      accorde('faites', 'faire, au présent', 'vous ' + ICI, 'C’est une exception, comme « vous dites » et « vous êtes ».', 'Vous faites, vous dites, vous êtes : trois exceptions.', { faisez: 'On ne dit pas « vous faisez » : c’est comme « vous dites ».', faite: 'Avec « vous », il manque un s à la fin.' }),
      accorde('verrai', 'voir, au futur', 'demain, je ' + ICI, 'Au futur, le verbe voir prend deux r, et « je » finit par -ai.', 'Je verrai : deux r, et -ai au futur.', { verrais: 'Avec un s, c’est le conditionnel. Au futur : -ai.', voirai: 'Au futur, voir change : je ver…', verai: 'Il manque un r : le futur de voir en a deux.' })] },
    { id: 'accords', titre: 'Les accords', sous: 'Masculin, féminin, pluriel', vue: 'une', phases: REFLECHIR, fiches: [
      accorde('blanches', 'blanc', 'des robes ' + ICI, 'Des robes : féminin et pluriel. Une robe blanche…', 'Blanc, blanche, blanches : féminin et pluriel.', { blancs: 'Une robe : c’est féminin. Une robe blanche…', blanche: 'Il y a plusieurs robes : il manque le s.' }),
      accorde('gentille', 'gentil', 'une voisine ' + ICI, 'Au féminin, la dernière consonne de « gentil » est doublée.', 'Gentil, gentille : le l est doublé.', { gentile: 'Il manque une lettre : le l est doublé.', gentil: 'Une voisine : c’est féminin.' }),
      accorde('épaisse', 'épais', 'une soupe ' + ICI, 'Il faut deux s pour garder le son « s » entre deux voyelles.', 'Épais, épaisse : deux s entre deux voyelles.', { 'épaise': 'Avec un seul s, on lirait « z » : il en faut deux.', 'épais': 'Une soupe : c’est féminin.' }),
      accorde('parties', 'partir, au passé composé', 'elles sont ' + ICI, 'Avec « être », le participe s’accorde avec le sujet : elles.', 'Elles sont parties : féminin et pluriel.', { parti: 'Avec « être », on accorde avec « elles ».', partis: 'Ça, c’est pour « ils ». Pour « elles », il manque un e.', partie: 'Elles sont plusieurs : il manque le s.' }),
      accorde('nouvelles', 'nouveau', 'des idées ' + ICI, 'Une idée nouvelle, des idées…', 'Nouveau, nouvelle, nouvelles : féminin et pluriel.', { nouveaux: 'Une idée : c’est féminin. Une idée nouvelle…', nouvelle: 'Il y a plusieurs idées : il manque le s.' }),
      accorde('marron', 'marron', 'des chaussures ' + ICI, 'Cette couleur vient du nom d’un fruit : elle ne s’accorde pas.', 'Des chaussures marron : couleur du marron, ce mot ne change jamais.', { marrons: 'Cette couleur vient d’un fruit : elle ne prend pas de s.', marronnes: 'Cette couleur vient d’un fruit : elle ne change jamais.' })] },
    { id: 'savants', titre: 'Les mots savants', sous: 'Venus du grec', vue: 'th', phases: DICTEE, fiches: [
      savant('rhume', 'Quand on éternue et qu’on se mouche.', 'Un h se cache après le r.', { rume: 'Un h se cache après le r.' }),
      savant('théâtre', 'On y regarde des acteurs jouer.', 'Un h après le t, et deux accents : aigu, puis circonflexe.', { 'téâtre': 'Un h se cache après le premier t.' }),
      savant('pyramide', 'Le tombeau d’un pharaon.', 'Le premier son « i » s’écrit y, le second i.', { piramide: 'Le premier son « i » s’écrit avec un y.' }),
      savant('orchestre', 'Des musiciens qui jouent ensemble.', 'Le son « k » s’écrit ch, comme dans « chorale ».', { orquestre: 'Ici, le son « k » s’écrit ch, comme dans « chorale ».' }),
      savant('labyrinthe', 'Des chemins où l’on se perd.', 'Un y, puis un i, et un h après le t.', { labirinthe: 'Le premier son « i » s’écrit avec un y.', labyrinte: 'Un h se cache après le t.' }),
      savant('photographe', 'Son métier : prendre des photos.', 'Le son « f » s’écrit ph, deux fois.', { fotographe: 'Le premier son « f » s’écrit ph.', photografe: 'Le second son « f » s’écrit aussi ph.' })] },
    { id: 'dictee10', titre: 'La dictée de phrases', sous: 'Avec toute la ponctuation', vue: '?!', phases: DICTEE, fiches: M.serie('cur', ['L’eau a gelé.', 'J’ai réussi !', 'Où vas-tu ?', 'Viens, Luc !', 'Qui a gagné ?', 'Ça m’amuse !']) }
  ];
  M.POSER = { q: q, trou: trou, accorde: accorde, savant: savant, ICI: ICI };      // pour annees.js
})();
