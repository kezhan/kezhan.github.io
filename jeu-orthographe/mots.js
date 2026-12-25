// La chasse aux mots : tous les mots, toutes les questions et toutes les explications du jeu.
// Chargé par index.html (window.Mots) et par verifier.js (module.exports) : node verifier.js relit tout.
//
// Types de questions
//   lettre   : la première lettre d'un mot écrit (4 ans)            { mot, choix: [lettres] }
//   debut    : l'image qui commence par le même son (4 ans)          { mot, choix: [mots] }
//   pareil   : retrouver le même mot que le modèle (4 ans)           { mot, choix: [écritures] }
//   ou       : retrouver un mot sans modèle (4 ans)                  { mot, choix: [écritures] }
//   syllabes : taper les syllabes sur le tambour (4 ans)             { mot }
//   ecrire   : lettres mobiles, avec ou sans modèle                  { mot, modele, plus: [lettres en trop], aide }
//   trou     : un mot à compléter                                    { mot, avant, bon, apres, choix, aide, non, famille, contexte }
//   phrase   : une phrase à compléter                                { img, avant, bon, apres, choix, aide, non, consigne }
// Chaque mission a ses questions (`q`) et une réserve (`plus`) : tirage() en choisit, pour qu'une mission rejouée ne soit pas la même.
(function (racine) {
  'use strict';

  // Le lexique des images : écriture (minuscules), premier son (pour « le même début ») et syllabes orales.
  // Aucun mot à syllabes comptées ne finit par un e muet : on ne se dispute pas sur « lu-ne ».
  var LEX = {
    moto: { mot: 'moto', son: 'm', syll: ['mo', 'to'] },
    velo: { mot: 'vélo', son: 'v', syll: ['vé', 'lo'] },
    lune: { mot: 'lune', son: 'l' },
    soleil: { mot: 'soleil', son: 's', syll: ['so', 'leil'] },
    ballon: { mot: 'ballon', son: 'b', syll: ['ba', 'llon'] },
    robot: { mot: 'robot', son: 'r', syll: ['ro', 'bot'] },
    main: { mot: 'main', son: 'm', syll: ['main'] },
    lapin: { mot: 'lapin', son: 'l', syll: ['la', 'pin'] },
    bateau: { mot: 'bateau', son: 'b', syll: ['ba', 'teau'] },
    sapin: { mot: 'sapin', son: 's', syll: ['sa', 'pin'] },
    poisson: { mot: 'poisson', son: 'p', syll: ['poi', 'sson'] },
    papillon: { mot: 'papillon', son: 'p', syll: ['pa', 'pi', 'llon'] },
    chat: { mot: 'chat', son: 'ch', syll: ['chat'] },
    chapeau: { mot: 'chapeau', son: 'ch', syll: ['cha', 'peau'] },
    gateau: { mot: 'gâteau', son: 'g', syll: ['gâ', 'teau'] },
    lit: { mot: 'lit', son: 'l', syll: ['lit'] },
    elephant: { mot: 'éléphant', son: 'é', syll: ['é', 'lé', 'phant'] },
    pain: { mot: 'pain', son: 'p', syll: ['pain'] },
    sac: { mot: 'sac', son: 's', syll: ['sac'] },
    bol: { mot: 'bol', son: 'b', syll: ['bol'] },
    bus: { mot: 'bus', son: 'b', syll: ['bus'] },
    cle: { mot: 'clé', son: 'k', syll: ['clé'] },
    banane: { mot: 'banane' }, domino: { mot: 'domino' }, chaussure: { mot: 'chaussure' }, fauteuil: { mot: 'fauteuil' },
    dent: { mot: 'dent' }, pantalon: { mot: 'pantalon' }, de: { mot: 'dé' }, panier: { mot: 'panier' }, nez: { mot: 'nez' },
    escalier: { mot: 'escalier' }, girafe: { mot: 'girafe' }, phare: { mot: 'phare' }, dauphin: { mot: 'dauphin' }, fleur: { mot: 'fleur' },
    citron: { mot: 'citron' }, glacon: { mot: 'glaçon' }, tasse: { mot: 'tasse' }, escargot: { mot: 'escargot' }, guitare: { mot: 'guitare' },
    pigeon: { mot: 'pigeon' }, bague: { mot: 'bague' }, champignon: { mot: 'champignon' }, tambour: { mot: 'tambour' }, lampe: { mot: 'lampe' },
    bonbon: { mot: 'bonbon' }, renard: { mot: 'renard' }, tapis: { mot: 'tapis' }, tente: { mot: 'tente' }, serpent: { mot: 'serpent' }, chant: { mot: 'chant' }
  };

  // Ce que la voix doit dire quand les syllabes écrites, lues une par une, se prononceraient mal (« bot », « llon », « sson »).
  var ORAL = { 'ro, bot': 'ro, beau', 'pa, pi, llon': 'pa, pi, yon', 'ba, llon': 'ba, lon', 'poi, sson': 'poi, son', 'so, leil': 'so, leille', 'ta, pis': 'ta, pi', 'é, lé, phant': 'é, lé, fan' };

  // De vrais mots qu'un mauvais choix pourrait former : chacun doit avoir son explication (« non ») dans la question.
  var VRAIS = ['poison', 'pin', 'né', 'tante', 'dont', 'chas', 'lis', 'tapit', 'lange', 'drageon', 'chaud', 'rat', 'ras', 'piano', 'lapine'];

  var EAU = 'À la fin d’un mot, le son « o » s’écrit souvent eau : bateau, gâteau, chapeau, cadeau.';
  var O = ' se termine par un simple o, comme moto, piano et ';
  var ER = 'Beaucoup de noms finissent par er : panier, escalier, cahier, boulanger.';
  var MBP = 'Devant m, b et p, on écrit m à la place de n : champignon, lampe, tambour.';
  var SS = 'Entre deux voyelles, un seul s se prononce « z ». Ici, pour entendre « s », il faut deux s : tasse, poisson, chaussure.';

  var M = { 4: [], 7: [] };

  /* ─────────────────────────────── 4 ans ─────────────────────────────── */
  M[4] = [
    { id: 'lettre', titre: 'La première lettre', icone: 'moto', q: [
      { t: 'lettre', mot: 'moto', choix: ['M', 'N', 'W'] },
      { t: 'lettre', mot: 'lune', choix: ['L', 'I', 'T'] },
      { t: 'lettre', mot: 'soleil', choix: ['S', 'Z', 'C'] },
      { t: 'lettre', mot: 'ballon', choix: ['B', 'D', 'P'] },
      { t: 'lettre', mot: 'robot', choix: ['R', 'B', 'P'] }
    ], plus: [
      { t: 'lettre', mot: 'poisson', choix: ['P', 'B', 'R'] },
      { t: 'lettre', mot: 'velo', choix: ['V', 'N', 'A'] },
      { t: 'lettre', mot: 'gateau', choix: ['G', 'C', 'O'] },
      { t: 'lettre', mot: 'chat', choix: ['C', 'O', 'G'] }
    ] },
    { id: 'debut', titre: 'Le même début', icone: 'chat', q: [
      { t: 'debut', mot: 'moto', choix: ['main', 'lapin', 'bateau'] },
      { t: 'debut', mot: 'lune', choix: ['lapin', 'chat', 'robot'] },
      { t: 'debut', mot: 'soleil', choix: ['sapin', 'main', 'robot'] },
      { t: 'debut', mot: 'poisson', choix: ['papillon', 'gateau', 'lit'] },
      { t: 'debut', mot: 'chat', choix: ['chapeau', 'moto', 'ballon'] }
    ], plus: [
      { t: 'debut', mot: 'lapin', choix: ['lit', 'bus', 'moto'] },
      { t: 'debut', mot: 'ballon', choix: ['bateau', 'pain', 'lune'] },
      { t: 'debut', mot: 'sac', choix: ['soleil', 'velo', 'chat'] },
      { t: 'debut', mot: 'pain', choix: ['poisson', 'sac', 'bol'] }
    ] },
    { id: 'pareil', titre: 'Le même mot', icone: 'lune', q: [
      { t: 'pareil', mot: 'lune', choix: ['LUNE', 'LAME', 'DUNE'] },
      { t: 'pareil', mot: 'moto', choix: ['MOTO', 'MOTS', 'LOTO'] },
      { t: 'pareil', mot: 'chat', choix: ['CHAT', 'CHAR', 'CHOU'] },
      { t: 'pareil', mot: 'lapin', choix: ['LAPIN', 'SAPIN', 'LUTIN'] },
      { t: 'pareil', mot: 'bateau', choix: ['BATEAU', 'GÂTEAU', 'RADEAU'] }
    ], plus: [
      { t: 'pareil', mot: 'robot', choix: ['ROBOT', 'RABOT', 'ROBE'] },
      { t: 'pareil', mot: 'sapin', choix: ['SAPIN', 'LAPIN', 'SATIN'] },
      { t: 'pareil', mot: 'bol', choix: ['BOL', 'BAL', 'SOL'] }
    ] },
    { id: 'syllabes', titre: 'Le tambour des syllabes', icone: 'tambour', q: [
      { t: 'syllabes', mot: 'moto' },
      { t: 'syllabes', mot: 'chat', garde: true },
      { t: 'syllabes', mot: 'papillon', garde: true },
      { t: 'syllabes', mot: 'robot' },
      { t: 'syllabes', mot: 'elephant' }
    ], plus: [
      { t: 'syllabes', mot: 'velo' },
      { t: 'syllabes', mot: 'bateau' },
      { t: 'syllabes', mot: 'soleil' },
      { t: 'syllabes', mot: 'lit' }
    ] },
    { id: 'ou', titre: 'Où est le mot ?', icone: 'soleil', q: [
      { t: 'ou', mot: 'soleil', choix: ['SOLEIL', 'BALLON', 'MOTO'] },
      { t: 'ou', mot: 'lapin', choix: ['LAPIN', 'ROBOT', 'CHAT'] },
      { t: 'ou', mot: 'velo', choix: ['VÉLO', 'MAIN', 'BUS'] },
      { t: 'ou', mot: 'gateau', choix: ['GÂTEAU', 'POISSON', 'LUNE'] },
      { t: 'ou', mot: 'pain', choix: ['PAIN', 'PAPILLON', 'LIT'] }
    ], plus: [
      { t: 'ou', mot: 'robot', choix: ['ROBOT', 'SOLEIL', 'LIT'] },
      { t: 'ou', mot: 'moto', choix: ['MOTO', 'LAPIN', 'CHAPEAU'] },
      { t: 'ou', mot: 'chat', choix: ['CHAT', 'BUS', 'PAPILLON'] },
      { t: 'ou', mot: 'ballon', choix: ['BALLON', 'SAC', 'VÉLO'] }
    ] },
    { id: 'trois', titre: 'Les petits mots', icone: 'lit', q: [
      { t: 'ecrire', mot: 'lit', modele: true },
      { t: 'ecrire', mot: 'sac', modele: true },
      { t: 'ecrire', mot: 'bol', modele: true },
      { t: 'ecrire', mot: 'bus', modele: true },
      { t: 'ecrire', mot: 'cle', modele: true }
    ], plus: [
      { t: 'ecrire', mot: 'nez', modele: true }
    ] },
    { id: 'quatre', titre: 'Les mots de 4 lettres', icone: 'velo', q: [
      { t: 'ecrire', mot: 'chat', modele: true, plus: ['O'] },
      { t: 'ecrire', mot: 'lune', modele: true, plus: ['A'] },
      { t: 'ecrire', mot: 'moto', modele: true, plus: ['N'] },
      { t: 'ecrire', mot: 'pain', modele: true, plus: ['R'] },
      { t: 'ecrire', mot: 'velo', modele: true, plus: ['A'] }
    ], plus: [
      { t: 'ecrire', mot: 'main', modele: true, plus: ['O'] },
      { t: 'ecrire', mot: 'dent', modele: true, plus: ['A'] }
    ] },
    { id: 'chasse', titre: 'La grande chasse', icone: 'papillon', q: [
      { t: 'lettre', mot: 'papillon', choix: ['P', 'B', 'R'] },
      { t: 'debut', mot: 'lit', choix: ['lapin', 'bus', 'main'] },
      { t: 'ou', mot: 'bateau', choix: ['BATEAU', 'CHAPEAU', 'ROBOT'] },
      { t: 'syllabes', mot: 'lapin' },
      { t: 'ecrire', mot: 'main', modele: true, plus: ['O', 'T'] },
      { t: 'ecrire', mot: 'ballon', modele: true, plus: ['M', 'I'], fin: true }
    ] }
  ];

  /* ─────────────────────────────── 7 ans ─────────────────────────────── */
  var T_A = 'a ou à ? Le truc : essaie de dire « avait ».';
  var T_ET = 'et ou est ? Le truc : essaie de dire « était ».';
  var T_ON = 'on ou ont ? Le truc : essaie de dire « il » ou « avaient ».';
  var T_SON = 'son ou sont ? Le truc : essaie de dire « mon » ou « étaient ».';
  var INV = 'Quel mot est bien écrit ? Un mot invariable s’écrit toujours pareil.';

  M[7] = [
    { id: 'ecrire', titre: 'J’écris le mot', icone: 'banane', q: [
      { t: 'ecrire', mot: 'lune', plus: ['o', 'm'], aide: 'On entend l, u, n. Et à la fin, il y a un e muet : lune.' },
      { t: 'ecrire', mot: 'moto', plus: ['a', 'n'], aide: 'Dis le mot lentement : mo, to. Deux fois la lettre o.' },
      { t: 'ecrire', mot: 'velo', plus: ['e', 'a'], aide: 'Dis le mot lentement : vé, lo. Le é porte un accent aigu.' },
      { t: 'ecrire', mot: 'banane', plus: ['o', 'm'], aide: 'Dis le mot lentement : ba, na, ne. Il finit par un e muet.' },
      { t: 'ecrire', mot: 'domino', plus: ['a', 't'], aide: 'Dis le mot lentement : do, mi, no.' }
    ], plus: [
      { t: 'ecrire', mot: 'robot', plus: ['a', 'u'], aide: 'Dis le mot lentement : ro, bot. Il finit par un t muet, qu’on entend dans robotique.' },
      { t: 'ecrire', mot: 'sapin', plus: ['e', 'm'], aide: 'Dis le mot lentement : sa, pin. Ici, le son « in » s’écrit i, n.' },
      { t: 'ecrire', mot: 'tapis', plus: ['e', 'o'], aide: 'Dis le mot lentement : ta, pis. Il finit par un s muet, qu’on entend dans tapisser.' }
    ] },
    { id: 'o', titre: 'o, au ou eau ?', icone: 'bateau', q: [
      { t: 'trou', mot: 'bateau', avant: 'bat', bon: 'eau', apres: '', choix: ['o', 'au', 'eau'], aide: EAU },
      { t: 'trou', mot: 'velo', avant: 'vél', bon: 'o', apres: '', choix: ['o', 'au', 'eau'], aide: 'vélo' + O + 'domino.' },
      { t: 'trou', mot: 'chaussure', avant: 'ch', bon: 'au', apres: 'ssure', choix: ['o', 'au', 'eau'], aide: 'chaussure s’écrit avec au, comme jaune et sauter. eau se trouve surtout à la fin des mots.' },
      { t: 'trou', mot: 'gateau', avant: 'gât', bon: 'eau', apres: '', choix: ['o', 'au', 'eau'], aide: EAU },
      { t: 'trou', mot: 'fauteuil', avant: 'f', bon: 'au', apres: 'teuil', choix: ['o', 'au', 'eau'], aide: 'fauteuil s’écrit avec au, comme jaune, sauter et pauvre. Il faut retenir le mot.' },
      { t: 'trou', mot: 'domino', avant: 'domin', bon: 'o', apres: '', choix: ['o', 'au', 'eau'], aide: 'domino' + O + 'vélo.' }
    ], plus: [
      { t: 'trou', mot: 'chapeau', avant: 'chap', bon: 'eau', apres: '', choix: ['o', 'au', 'eau'], aide: EAU },
      { t: 'trou', mot: 'moto', avant: 'mot', bon: 'o', apres: '', choix: ['o', 'au', 'eau'], aide: 'moto se termine par un simple o, comme vélo, piano et domino.' }
    ] },
    { id: 'an', titre: 'an, en, in, ain', icone: 'lapin', q: [
      { t: 'trou', mot: 'elephant', avant: 'éléph', bon: 'an', apres: 't', choix: ['an', 'en'], aide: 'éléphant s’écrit avec an, comme son petit, l’éléphanteau. Il n’y a pas de règle : on retient le mot.' },
      { t: 'trou', mot: 'dent', avant: 'd', bon: 'en', apres: 't', choix: ['an', 'en'], aide: 'dent s’écrit avec en, comme dentiste et dentifrice : les mots d’une même famille s’écrivent pareil.' },
      { t: 'trou', mot: 'pantalon', avant: 'p', bon: 'an', apres: 'talon', choix: ['an', 'en'], aide: 'pantalon s’écrit avec an, comme maman et orange. Il faut retenir le mot.' },
      { t: 'trou', mot: 'lapin', avant: 'lap', bon: 'in', apres: '', choix: ['in', 'ain', 'ein'], aide: 'lapin s’écrit in. Le truc : au féminin on entend « ine », la lapine. Comme voisin et voisine.' },
      { t: 'trou', mot: 'main', avant: 'm', bon: 'ain', apres: '', choix: ['in', 'ain', 'ein'], aide: 'main s’écrit ain. Le truc : dans sa famille on entend « a », comme dans manette et manuel.' },
      { t: 'trou', mot: 'sapin', avant: 'sap', bon: 'in', apres: '', choix: ['in', 'ain', 'ein'], aide: 'sapin s’écrit in, comme lapin, matin et jardin.' },
      { t: 'trou', mot: 'pain', avant: 'p', bon: 'ain', apres: '', choix: ['in', 'ain', 'ein'], aide: 'Le pain qu’on mange s’écrit ain, comme main et bain.',
        non: { 'in': 'Un pin, c’est un arbre ! Le pain qu’on mange s’écrit ain, comme main et bain.' } }
    ], plus: [
      { t: 'trou', mot: 'serpent', avant: 'serp', bon: 'en', apres: 't', choix: ['an', 'en'], aide: 'serpent s’écrit avec en, comme vent et dent. Il faut retenir le mot.' },
      { t: 'trou', mot: 'tente', avant: 't', bon: 'en', apres: 'te', choix: ['an', 'en'], aide: 'La tente où l’on dort s’écrit avec en.',
        non: { 'an': 'Une tante, avec an, c’est la sœur de papa ou de maman ! La tente où l’on dort s’écrit avec en.' } },
      { t: 'trou', mot: 'chant', avant: 'ch', bon: 'an', apres: 't', choix: ['an', 'en'], aide: 'chant s’écrit avec an, comme chanter et chanson : les mots d’une même famille s’écrivent pareil.' }
    ] },
    { id: 'e', titre: 'é, er ou ez ?', icone: 'cle', q: [
      { t: 'trou', mot: 'de', avant: 'd', bon: 'é', apres: '', choix: ['é', 'er', 'ez'], aide: 'dé s’écrit avec é, comme clé, bébé et café.' },
      { t: 'trou', mot: 'panier', avant: 'pani', bon: 'er', apres: '', choix: ['é', 'er', 'ez'], aide: 'panier finit par er. ' + ER },
      { t: 'trou', mot: 'nez', avant: 'n', bon: 'ez', apres: '', choix: ['é', 'er', 'ez'], aide: 'nez s’écrit ez, comme chez et assez.',
        non: { 'é': '« né » avec é veut dire « venu au monde ». Le nez du visage s’écrit ez, comme chez et assez.' } },
      { t: 'trou', mot: 'cle', avant: 'cl', bon: 'é', apres: '', choix: ['é', 'er', 'ez'], aide: 'clé s’écrit avec é, comme dé, bébé et café.' },
      { t: 'trou', mot: 'escalier', avant: 'escali', bon: 'er', apres: '', choix: ['é', 'er', 'ez'], aide: 'escalier finit par er. ' + ER },
      { t: 'phrase', img: 'chant', avant: 'Vous chant', bon: 'ez', apres: ' très bien.', choix: ['é', 'er', 'ez'], colle: true,
        aide: 'Avec vous, le verbe finit presque toujours par ez : vous chantez, vous jouez, vous lisez.' }
    ], plus: [
      { t: 'phrase', img: 'ballon', avant: 'Vous jou', bon: 'ez', apres: ' au ballon.', choix: ['é', 'er', 'ez'], colle: true,
        aide: 'Avec vous, le verbe finit presque toujours par ez : vous jouez, vous chantez, vous lisez.' }
    ] },
    { id: 'f', titre: 'f ou ph ?', icone: 'phare', q: [
      { t: 'trou', mot: 'elephant', avant: 'élé', bon: 'ph', apres: 'ant', choix: ['f', 'ph', 'ff'], aide: 'éléphant s’écrit avec ph, comme photo, pharmacie et téléphone. Il faut retenir ces mots.' },
      { t: 'trou', mot: 'girafe', avant: 'gira', bon: 'f', apres: 'e', choix: ['f', 'ph', 'ff'], aide: 'girafe s’écrit avec un seul f. Le plus souvent, le son « f » s’écrit simplement f.' },
      { t: 'trou', mot: 'phare', avant: '', bon: 'ph', apres: 'are', choix: ['f', 'ph', 'ff'], aide: 'Le phare qui éclaire la mer s’écrit avec ph, comme photo. Et ff ne commence jamais un mot.' },
      { t: 'trou', mot: 'fleur', avant: '', bon: 'f', apres: 'leur', choix: ['f', 'ph', 'ff'], aide: 'fleur commence par f, la façon la plus courante d’écrire ce son. Et ff ne commence jamais un mot.' },
      { t: 'trou', mot: 'dauphin', avant: 'dau', bon: 'ph', apres: 'in', choix: ['f', 'ph', 'ff'], aide: 'dauphin s’écrit avec ph, comme éléphant et alphabet.' }
    ], plus: [
      { t: 'trou', mot: 'fauteuil', avant: '', bon: 'f', apres: 'auteuil', choix: ['f', 'ph', 'ff'], aide: 'fauteuil commence par f, la façon la plus courante d’écrire ce son. Et ff ne commence jamais un mot.' }
    ] },
    { id: 's', titre: 's, ss, c ou ç ?', icone: 'poisson', q: [
      { t: 'trou', mot: 'soleil', avant: '', bon: 's', apres: 'oleil', choix: ['s', 'ss', 'c', 'ç'], aide: 'Au début d’un mot, le son « s » s’écrit souvent s : soleil, sac, sapin.',
        non: { 'c': 'Devant o, la lettre c se prononce « k » : on lirait « koleil ». Au début, on écrit s : soleil.' } },
      { t: 'trou', mot: 'poisson', avant: 'poi', bon: 'ss', apres: 'on', choix: ['s', 'ss', 'c', 'ç'], aide: SS,
        non: { 's': 'Attention : avec un seul s entre deux voyelles, on entend « z ». Ça donne poison ! Pour le poisson, il faut deux s.' } },
      { t: 'trou', mot: 'citron', avant: '', bon: 'c', apres: 'itron', choix: ['s', 'ss', 'c', 'ç'], aide: 'citron commence par c. Devant e, i et y, la lettre c se prononce « s » : citron, cerise, cygne.' },
      { t: 'trou', mot: 'glacon', avant: 'gla', bon: 'ç', apres: 'on', choix: ['s', 'ss', 'c', 'ç'], aide: 'Devant a, o et u, la lettre c a besoin d’une cédille pour faire « s » : glaçon, garçon, reçu.',
        non: { 'c': 'Sans cédille, c devant o se prononce « k » : on lirait « glakon ». Il faut ç : glaçon, garçon, reçu.' } },
      { t: 'trou', mot: 'tasse', avant: 'ta', bon: 'ss', apres: 'e', choix: ['s', 'ss', 'c', 'ç'], aide: SS },
      { t: 'trou', mot: 'chaussure', avant: 'chau', bon: 'ss', apres: 'ure', choix: ['s', 'ss', 'c', 'ç'], aide: SS }
    ], plus: [
      { t: 'trou', mot: 'serpent', avant: '', bon: 's', apres: 'erpent', choix: ['s', 'ss', 'c', 'ç'], aide: 'serpent commence par s : une lettre qui a justement la forme d’un serpent !' },
      { t: 'trou', mot: 'sapin', avant: '', bon: 's', apres: 'apin', choix: ['s', 'ss', 'c', 'ç'], aide: 'Au début d’un mot, le son « s » s’écrit souvent s : sapin, sac, soleil.',
        non: { 'c': 'Devant a, la lettre c se prononce « k » : on lirait « kapin ». Au début, on écrit s : sapin.' } }
    ] },
    { id: 'g', titre: 'g, gu ou ge ?', icone: 'guitare', q: [
      { t: 'trou', mot: 'escargot', avant: 'escar', bon: 'g', apres: 'ot', choix: ['g', 'gu', 'ge'], aide: 'Devant a, o et u, la lettre g fait « g » toute seule : escargot, gâteau, légume.' },
      { t: 'trou', mot: 'guitare', avant: '', bon: 'gu', apres: 'itare', choix: ['g', 'gu', 'ge'], aide: 'Devant e et i, il faut gu pour entendre « g » : guitare, bague, guêpe.',
        non: { 'g': 'Devant i, la lettre g se prononce « j » : on lirait « jitare ». Il faut gu : guitare.' } },
      { t: 'trou', mot: 'girafe', avant: '', bon: 'g', apres: 'irafe', choix: ['g', 'gu', 'ge'], aide: 'Devant e et i, la lettre g se prononce « j » : girafe, genou, rouge.' },
      { t: 'trou', mot: 'pigeon', avant: 'pi', bon: 'ge', apres: 'on', choix: ['g', 'gu', 'ge'], aide: 'Devant a et o, la lettre g a besoin d’un e pour faire « j » : pigeon, nageoire, orangeade.',
        non: { 'g': 'Devant o, la lettre g fait « g » : on lirait « pigon ». Pour entendre « j », il faut ge : pigeon.' } },
      { t: 'trou', mot: 'bague', avant: 'ba', bon: 'gu', apres: 'e', choix: ['g', 'gu', 'ge'], aide: 'Devant e et i, il faut gu pour entendre « g » : bague, guitare, guêpe.',
        non: { 'g': 'Devant e, la lettre g se prononce « j » : on lirait « baje ». Il faut gu : bague.' } },
      { t: 'phrase', img: 'gateau', avant: 'Nous man', bon: 'ge', apres: 'ons du gâteau.', choix: ['g', 'gu', 'ge'], colle: true,
        aide: 'nous mangeons : on garde le e après le g pour entendre « j » devant o.' }
    ], plus: [
      { t: 'trou', mot: 'gateau', avant: '', bon: 'g', apres: 'âteau', choix: ['g', 'gu', 'ge'], aide: 'Devant a, o et u, la lettre g fait « g » toute seule : gâteau, escargot, légume.' },
      { t: 'phrase', img: 'dauphin', avant: 'Les dauphins na', bon: 'g', apres: 'ent vite.', choix: ['g', 'gu', 'ge'], colle: true,
        aide: 'Devant e et i, la lettre g se prononce « j » toute seule : ils nagent, girafe, rouge.' }
    ] },
    { id: 'm', titre: 'm devant m, b, p', icone: 'champignon', q: [
      { t: 'trou', mot: 'champignon', avant: 'cha', bon: 'm', apres: 'pignon', choix: ['m', 'n'], aide: MBP },
      { t: 'trou', mot: 'pantalon', avant: 'pa', bon: 'n', apres: 'talon', choix: ['m', 'n'], aide: 'Devant t, on garde n : pantalon. C’est devant m, b et p qu’on met un m.' },
      { t: 'trou', garde: true, mot: 'tambour', avant: 'ta', bon: 'm', apres: 'bour', choix: ['m', 'n'], aide: MBP },
      { t: 'trou', mot: 'lampe', avant: 'la', bon: 'm', apres: 'pe', choix: ['m', 'n'], aide: MBP },
      { t: 'trou', mot: 'dent', avant: 'de', bon: 'n', apres: 't', choix: ['m', 'n'], aide: 'Devant t, on garde n : dent. C’est devant m, b et p qu’on met un m.' },
      { t: 'trou', mot: 'bonbon', avant: 'bo', bon: 'n', apres: 'bon', choix: ['m', 'n'], aide: 'Attention, exception ! bonbon garde son n devant b, parce que c’est le mot « bon » répété deux fois.', fin: true }
    ], plus: [
      { t: 'trou', mot: 'serpent', avant: 'serpe', bon: 'n', apres: 't', choix: ['m', 'n'], aide: 'Devant t, on garde n : serpent. C’est devant m, b et p qu’on met un m.' },
      { t: 'trou', mot: 'tente', avant: 'te', bon: 'n', apres: 'te', choix: ['m', 'n'], aide: 'Devant t, on garde n : tente. C’est devant m, b et p qu’on met un m.' }
    ] },
    { id: 'muettes', titre: 'Les lettres muettes', icone: 'renard', q: [
      { t: 'trou', mot: 'chat', avant: 'cha', bon: 't', apres: '', choix: ['t', 'd', 'p'], famille: 'chaton', aide: 'Dans chaton, on entend le t. Alors chat se termine par un t muet.' },
      { t: 'trou', mot: 'renard', avant: 'renar', bon: 'd', apres: '', choix: ['d', 's', 'p'], famille: 'renarde', aide: 'Dans renarde, on entend le d. Alors renard se termine par un d muet.' },
      { t: 'trou', mot: 'tapis', avant: 'tapi', bon: 's', apres: '', choix: ['s', 'd', 'p'], famille: 'tapisser', aide: 'Dans tapisser, on entend le s. Alors tapis se termine par un s muet.' },
      { t: 'trou', img: 'tente', mot: 'camp', avant: 'cam', bon: 'p', apres: '', choix: ['p', 't', 'd'], famille: 'camper', contexte: 'On dort sous la tente, au…', aide: 'Dans camper, on entend le p. Alors camp se termine par un p muet.' },
      { t: 'trou', img: 'serpent', mot: 'long', avant: 'lon', bon: 'g', apres: '', choix: ['g', 't', 'd'], famille: 'longue', contexte: 'Le serpent est…', aide: 'Dans longue, on entend le g. Alors long se termine par un g muet.' },
      { t: 'trou', mot: 'elephant', avant: 'éléphan', bon: 't', apres: '', choix: ['t', 'd', 's'], famille: 'éléphanteau', aide: 'Dans éléphanteau, on entend le t. Alors éléphant se termine par un t muet.' }
    ], plus: [
      { t: 'trou', mot: 'dent', avant: 'den', bon: 't', apres: '', choix: ['t', 'd', 's'], famille: 'dentiste', aide: 'Dans dentiste, on entend le t. Alors dent se termine par un t muet.' },
      { t: 'trou', mot: 'chant', avant: 'chan', bon: 't', apres: '', choix: ['t', 'd', 's'], famille: 'chanter', aide: 'Dans chanter, on entend le t. Alors chant se termine par un t muet.' }
    ] },
    { id: 'jumeaux', titre: 'Défi : les mots jumeaux', icone: 'chapeau', q: [
      { t: 'phrase', img: 'chat', avant: 'Léa ', bon: 'a', apres: ' un chat.', choix: ['a', 'à'], consigne: T_A, aide: '« Léa avait un chat » : ça marche ! Donc on écrit a, sans accent.' },
      { t: 'phrase', img: 'bus', garde: true, avant: 'Le bus va ', bon: 'à', apres: ' Paris.', choix: ['a', 'à'], consigne: T_A, aide: '« Le bus va avait Paris » : ça ne veut rien dire. Donc on écrit à, avec un accent.' },
      { t: 'phrase', img: 'gateau', avant: 'Le gâteau ', bon: 'est', apres: ' bon.', choix: ['et', 'est'], consigne: T_ET, aide: '« Le gâteau était bon » : ça marche ! Donc on écrit est.' },
      { t: 'phrase', img: 'lapin', avant: 'J’ai un lapin ', bon: 'et', apres: ' un chat.', choix: ['et', 'est'], consigne: T_ET, aide: '« J’ai un lapin était un chat » : ça ne veut rien dire. Donc on écrit et.' },
      { t: 'phrase', img: 'pain', garde: true, avant: '', bon: 'On', apres: ' mange du pain.', choix: ['On', 'Ont'], consigne: T_ON, aide: '« Il mange du pain » : ça marche ! Donc on écrit on.' },
      { t: 'phrase', img: 'velo', avant: 'Les enfants ', bon: 'ont', apres: ' un vélo.', choix: ['on', 'ont'], consigne: T_ON, aide: '« Les enfants avaient un vélo » : ça marche ! Donc on écrit ont.' },
      { t: 'phrase', img: 'chapeau', garde: true, avant: 'Papa met ', bon: 'son', apres: ' chapeau.', choix: ['son', 'sont'], consigne: T_SON, aide: '« Papa met mon chapeau » : ça marche ! Donc on écrit son.' },
      { t: 'phrase', img: 'fleur', garde: true, avant: 'Les fleurs ', bon: 'sont', apres: ' jolies.', choix: ['son', 'sont'], consigne: T_SON, aide: '« Les fleurs étaient jolies » : ça marche ! Donc on écrit sont.' }
    ], plus: [
      { t: 'phrase', img: 'pigeon', avant: 'Le pigeon ', bon: 'a', apres: ' faim.', choix: ['a', 'à'], consigne: T_A, aide: '« Le pigeon avait faim » : ça marche ! Donc on écrit a, sans accent.' },
      { t: 'phrase', img: 'renard', avant: 'Le renard mange ', bon: 'et', apres: ' dort.', choix: ['et', 'est'], consigne: T_ET, aide: '« Le renard mange était dort » : ça ne veut rien dire. Donc on écrit et.' },
      { t: 'phrase', img: 'lapin', avant: 'Le lapin ', bon: 'est', apres: ' gourmand.', choix: ['et', 'est'], consigne: T_ET, aide: '« Le lapin était gourmand » : ça marche ! Donc on écrit est.' },
      { t: 'phrase', img: 'ballon', avant: 'Max et Léa ', bon: 'ont', apres: ' un ballon.', choix: ['on', 'ont'], consigne: T_ON, aide: '« Max et Léa avaient un ballon » : ça marche ! Donc on écrit ont.' }
    ] },
    { id: 'invariables', titre: 'Les mots invariables', icone: 'robot', q: [
      { t: 'phrase', img: 'ballon', avant: 'Je joue ', bon: 'toujours', apres: ' au ballon.', choix: ['toujours', 'toujour', 'toujoure'], consigne: INV, aide: 'toujours prend toujours un s !' },
      { t: 'phrase', img: 'gateau', avant: 'J’aime ', bon: 'beaucoup', apres: ' le gâteau.', choix: ['beaucoup', 'bocou', 'beaucou'], consigne: INV, aide: 'beaucoup, c’est beau + coup, avec un p muet à la fin.' },
      { t: 'phrase', img: 'chat', avant: 'Je joue ', bon: 'avec', apres: ' mon chat.', choix: ['avec', 'avèc', 'aveque'], consigne: INV, aide: 'avec : a, v, e, c. Pas d’accent, et pas de e à la fin.' },
      { t: 'phrase', img: 'lune', avant: 'Il ne pleut ', bon: 'jamais', apres: ' sur la Lune.', choix: ['jamais', 'jamé', 'jamai'], consigne: INV, aide: 'jamais se termine par ais, comme le mot mais.' },
      { t: 'phrase', img: 'velo', avant: 'Je fais ', bon: 'souvent', apres: ' du vélo.', choix: ['souvent', 'souvant', 'souven'], consigne: INV, aide: 'souvent, c’est sou + vent, comme le vent qui souffle.' },
      { t: 'phrase', img: 'bus', avant: '', bon: 'Maintenant', apres: ', le bus arrive.', choix: ['Maintenant', 'Mintenant', 'Maintenan'], consigne: INV, aide: 'maintenant, c’est main + tenant.' },
      { t: 'phrase', img: 'robot', avant: 'Moi ', bon: 'aussi', apres: ', j’ai un robot.', choix: ['aussi', 'ausi', 'ossi'], consigne: INV, aide: 'aussi : au, puis deux s, puis i.' }
    ], plus: [
      { t: 'phrase', img: 'bus', avant: 'Le bus part ', bon: 'demain', apres: '.', choix: ['demain', 'demin', 'deumain'], consigne: INV, aide: 'demain, c’est de + main, comme la main.' },
      { t: 'phrase', img: 'chat', avant: 'Le chat rentre ', bon: 'chez', apres: ' nous.', choix: ['chez', 'ché', 'chéz'], consigne: INV, aide: 'chez finit par ez, comme nez et assez. Et pas d’accent !' },
      { t: 'phrase', img: 'lit', avant: 'Le chat dort ', bon: 'sous', apres: ' le lit.', choix: ['sous', 'sou', 'sout'], consigne: INV, aide: 'sous finit par un s muet, comme dans dessous.',
        non: { 'sou': 'Un sou, sans s, c’est une petite pièce de monnaie ! Le contraire de « sur » s’écrit sous.' } }
    ] },
    { id: 'tresor', titre: 'Le trésor des mots', icone: 'cle', q: [
      { t: 'ecrire', mot: 'bateau', plus: ['o', 's'], aide: 'Dis le mot lentement : ba, teau. À la fin, le son « o » s’écrit eau.' },
      { t: 'ecrire', mot: 'lapin', plus: ['e', 'r'], aide: 'Dis le mot lentement : la, pin. Le son « in » s’écrit i, n : on retrouve ces deux lettres dans lapine.' },
      { t: 'ecrire', mot: 'citron', plus: ['s', 'a'], aide: 'Dis le mot lentement : ci, tron. Devant i, c’est la lettre c qui fait « s ».' },
      { t: 'ecrire', mot: 'guitare', plus: ['h', 'o'], aide: 'Dis le mot lentement : gui, ta, re. Il faut gu devant i, et un e muet à la fin.' },
      { t: 'ecrire', mot: 'poisson', plus: ['c', 'a'], aide: 'Dis le mot lentement : poi, sson. Deux s entre deux voyelles.' },
      { t: 'ecrire', mot: 'pantalon', plus: ['e', 'm'], aide: 'Dis le mot lentement : pan, ta, lon. D’abord an, puis on.' }
    ], plus: [
      { t: 'ecrire', mot: 'gateau', plus: ['o', 's'], aide: 'Dis le mot lentement : gâ, teau. Il y a un chapeau sur le â, et le son « o » s’écrit eau à la fin.' },
      { t: 'ecrire', mot: 'tambour', plus: ['n', 'e'], aide: 'Dis le mot lentement : tam, bour. Devant b, on écrit m.' }
    ] }
  ];

  // L'ordre des missions, du plus simple au plus difficile. La progression est gardée par identifiant : changer cet ordre ne perd rien.
  // 4 ans : d'abord les lettres et les mots qu'on voit, puis les syllabes ; le premier son d'un mot vient vers la fin (grande section).
  // 7 ans : d'abord les règles sûres du CE1 (m devant m, b, p ; an ; s, g), puis les mots à retenir ; les homophones sont un défi, tout à la fin.
  var ORDRE = {
    4: ['lettre', 'pareil', 'syllabes', 'trois', 'quatre', 'ou', 'debut', 'chasse'],
    7: ['ecrire', 'm', 'o', 'an', 's', 'g', 'e', 'f', 'muettes', 'invariables', 'tresor', 'jumeaux']
  };
  [4, 7].forEach(function (a) { M[a].sort(function (x, y) { return ORDRE[a].indexOf(x.id) - ORDRE[a].indexOf(y.id); }); });

  // le niveau où chaque mission s'aborde d'habitude, dans cet ordre (choisi par nous, d'après les âges de joueurs/francais.js) : Joueurs.avance en tire la mission proposée.
  // petits.js et grands.js ajoutent M[3], M[9] et leurs âges : ces deux séries ne se voient qu'avec un joueur.
  var AGES = { 4: [3.4, 3.7, 3.9, 4.2, 4.4, 4.6, 4.8, 5.2], 7: [6.2, 6.8, 7, 7.1, 7.2, 7.3, 7.4, 7.5, 7.6, 7.7, 7.8, 8] };

  // l'écriture attendue d'une question (minuscules pour les 7 ans ; le jeu met des capitales pour les 4 ans)
  function ecriture(q) { return q.avant !== undefined ? q.avant + q.bon + q.apres : LEX[q.mot].mot; }

  // les questions d'une partie : autant que dans la liste `q`, tirées dans `q` et `plus`, dans un ordre qui change.
  // `garde` : toujours tirée ; `fin` : toujours tirée, et posée en dernier (une exception vient après sa règle).
  function melange(t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function tirage(m) {
    var tout = m.q.concat(m.plus || []), fin = tout.filter(function (q) { return q.fin; }), garde = tout.filter(function (q) { return q.garde; });
    var reste = melange(tout.filter(function (q) { return !q.fin && !q.garde; })).slice(0, m.q.length - fin.length - garde.length);
    return melange(garde.concat(reste)).concat(fin);
  }

  var api = { AGES: AGES, ORDRE: ORDRE, tirage: tirage, LEX: LEX, ORAL: ORAL, M: M, VRAIS: VRAIS, ecriture: ecriture };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Mots = api;
})(typeof window !== 'undefined' ? window : this);
