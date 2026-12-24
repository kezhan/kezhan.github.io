// La carte au trésor : les mots, les noms et les missions. Lu par le jeu (jeu.js) et par le script de contrôle
// (node verifier.js). Les cartes elles-mêmes sont tirées au sort par cartes.js, à partir de ce qui est décrit ici.
(function (racine) {
  'use strict';

  // ---------- 4 ans : les mots pour dire où sont les choses ----------
  var LIEUX = {
    table: { le: 'la table', de: 'de la table', les: 'les deux tables' },
    tonneau: { le: 'le tonneau', de: 'du tonneau', les: 'les deux tonneaux' }
  };
  var MOTS = { sur: 'sur {le}', sous: 'sous {le}', devant: 'devant {le}', derriere: 'derrière {le}', acote: 'à côté {de}', entre: 'entre {les}', gauche: 'à gauche {de}', droite: 'à droite {de}' };
  // ce que chaque lieu permet de montrer sans ambiguïté (on ne se glisse pas sous un tonneau)
  var PERMIS = { table: ['sur', 'sous', 'acote', 'gauche', 'droite'], tonneau: ['sur', 'devant', 'derriere', 'acote', 'entre', 'gauche', 'droite'] };
  var ANIMAUX = { crabe: { le: 'le crabe', Le: 'Le crabe' }, tortue: { le: 'la tortue', Le: 'La tortue' } };
  var RANGE = { sur: 'sur la table', sous: 'sous la table', gauche: 'à gauche de la table', entre: 'entre la table et le palmier', droite: 'à droite du palmier' };
  var OBJETS = {
    tente: { le: 'la tente', f: 1 }, palmier: { le: 'le palmier' }, tonneau: { le: 'le tonneau' }, barque: { le: 'la barque', f: 1 }, feu: { le: 'le feu de camp' },
    rocher: { le: 'le rocher' }, coffre: { le: 'le coffre' }, table: { le: 'la table', f: 1 }, puits: { le: 'le puits' }
  };
  var TEMP = ['Froid ! Le trésor est loin.', 'Tiède… Tu peux te rapprocher.', 'Chaud ! Le trésor n’est pas loin.', 'Tu brûles ! Le trésor est juste à côté.'];

  // ---------- 7 ans : la légende et les points cardinaux ----------
  var SYMBOLES = {
    phare: { nom: 'phare', le: 'le phare', du: 'du phare', pl: 'phares' },
    pont: { nom: 'pont', le: 'le pont', du: 'du pont', pl: 'ponts' },
    source: { nom: 'source', le: 'la source', du: 'de la source', pl: 'sources' },
    grotte: { nom: 'grotte', le: 'la grotte', du: 'de la grotte', pl: 'grottes' },
    foret: { nom: 'forêt', le: 'la forêt', du: 'de la forêt', pl: 'forêts' },
    cabane: { nom: 'cabane', le: 'la cabane', du: 'de la cabane', pl: 'cabanes' },
    port: { nom: 'port', le: 'le port', du: 'du port', pl: 'ports' },
    volcan: { nom: 'volcan', le: 'le volcan', du: 'du volcan', pl: 'volcans' },
    ruines: { nom: 'ruines', le: 'les ruines', du: 'des ruines', pl: 'ruines' },
    epave: { nom: 'épave', le: 'l’épave', du: 'de l’épave', pl: 'épaves' }
  };
  var CARDINAUX = { N: { nom: 'nord', le: 'le nord' }, E: { nom: 'est', le: 'l’est' }, S: { nom: 'sud', le: 'le sud' }, O: { nom: 'ouest', le: 'l’ouest' } };

  // ---------- les trésors de la collection (un par mission) ----------
  var TRESORS = {
    piece: 'une pièce d’or', coquillage: 'un coquillage rose', perle: 'une perle', boussole: 'une boussole dorée', longuevue: 'une longue-vue',
    cle: 'une clé d’or', bague: 'une bague au rubis', couronne: 'une couronne', diamant: 'un diamant', coffre: 'le grand coffre'
  };

  // =====================================================================================
  //  3 ans : six petites îles, deux réponses à chaque fois. Tout est dit à voix haute.
  // =====================================================================================
  var TROIS = [
    { titre: 'La plage du crabe', tresor: 'coquillage', chute: 'Un joli coquillage rose !', etapes: [
      { type: 'ou', animal: 'crabe', objet: 'table', mot: 'sur', autres: ['sous'] },
      { type: 'ou', animal: 'crabe', objet: 'table', mot: 'sous', autres: ['sur'] }
    ] },
    { titre: 'Suis la flèche', tresor: 'piece', chute: 'Une pièce d’or !', etapes: [
      { type: 'fleches', milieu: true, w: 3, h: 1, n: 1 },
      { type: 'fleches', milieu: true, w: 1, h: 3, n: 1 },
      { type: 'fleches', milieu: true, w: 3, h: 1, n: 1 }
    ] },
    { titre: 'Près ou loin ?', tresor: 'perle', chute: 'Une perle toute ronde !', etapes: [
      { type: 'pres', mot: 'pres', w: 4, h: 2 },
      { type: 'pres', mot: 'loin', w: 4, h: 2 }
    ] },
    { titre: 'Le tonneau', tresor: 'longuevue', chute: 'Une longue-vue !', etapes: [
      { type: 'ou', objet: 'tonneau', mot: 'devant', autres: ['derriere'] },
      { type: 'ou', objet: 'tonneau', mot: 'derriere', autres: ['devant'] }
    ] },
    { titre: 'Vu d’en haut', tresor: 'cle', chute: 'Une clé d’or !', etapes: [
      { type: 'plan', n: 2, distinct: true },
      { type: 'plan', n: 2, distinct: true },
      { type: 'plan', n: 2, distinct: true }
    ] },
    { titre: 'Le mini-labyrinthe', tresor: 'coffre', chute: 'Le grand coffre est à toi !', etapes: [
      { type: 'laby', w: 2, h: 2 },
      { type: 'laby', w: 3, h: 2 }
    ] }
  ];

  // =====================================================================================
  //  4 ans : dix îles. On montre, on écoute, on touche : rien à lire.
  // =====================================================================================
  var QUATRE = [
    { titre: 'La plage des crabes', tresor: 'coquillage', chute: 'Sur la plage, un joli coquillage rose !', etapes: [
      { type: 'ou', objet: 'table', mot: 'sur', autres: ['sous'] },
      { type: 'ou', objet: 'table', mot: 'sous', autres: ['sur'] },
      { type: 'ou', objet: 'table', mot: 'acote', autres: ['sur', 'sous'] },
      { type: 'range', mot: 'sur' }
    ] },
    { titre: 'Le sentier des flèches', tresor: 'piece', chute: 'Au bout du sentier, une pièce d’or !', etapes: [
      { type: 'fleches', w: 3, h: 3, n: 2 },
      { type: 'fleches', w: 4, h: 3, n: 3 },
      { type: 'fleches', w: 4, h: 3, n: 4 }
    ] },
    { titre: 'Le sable chaud', tresor: 'perle', chute: 'Sous le sable brûlant, une perle toute ronde !', etapes: [
      { type: 'chaud', w: 3, h: 3 },
      { type: 'chaud', w: 4, h: 3 },
      { type: 'chaud', w: 5, h: 3 }
    ] },
    { titre: 'Le camp vu d’en haut', tresor: 'cle', chute: 'Dans le camp, une clé d’or. Que peut-elle bien ouvrir ?', etapes: [
      { type: 'plan', n: 3 },
      { type: 'plan', n: 4 },
      { type: 'plan', n: 4 },
      { type: 'plan', n: 5 }
    ] },
    { titre: 'Le petit labyrinthe', tresor: 'bague', chute: 'Au cœur du labyrinthe, une bague qui brille !', etapes: [
      { type: 'laby', w: 3, h: 3 },
      { type: 'laby', w: 4, h: 3 },
      { type: 'laby', w: 4, h: 4 }
    ] },
    { titre: 'Cache-cache au tonneau', tresor: 'longuevue', chute: 'Derrière le tonneau, une longue-vue pour voir très loin !', etapes: [
      { type: 'ou', objet: 'tonneau', mot: 'devant', autres: ['derriere'] },
      { type: 'ou', objet: 'tonneau', mot: 'derriere', autres: ['devant', 'sur'] },
      { type: 'ou', objet: 'tonneau', mot: 'entre', autres: ['acote', 'sur'] },
      { type: 'range', mot: 'sous' }
    ] },
    { titre: 'La crique aux détours', tresor: 'boussole', chute: 'Après tous ces virages, une boussole dorée !', etapes: [
      { type: 'fleches', w: 4, h: 4, n: 4 },
      { type: 'fleches', w: 5, h: 4, n: 5 },
      { type: 'fleches', w: 5, h: 4, n: 6 }
    ] },
    { titre: 'Défi : gauche ou droite ?', tresor: 'couronne', chute: 'Ni à gauche ni à droite : la couronne était au milieu !', etapes: [
      { type: 'ou', objet: 'tonneau', mot: 'gauche', autres: ['droite'] },
      { type: 'ou', objet: 'table', mot: 'droite', autres: ['gauche', 'sur'] },
      { type: 'range', mot: 'gauche' },
      { type: 'range', mot: 'droite' },
      { type: 'range', mot: 'entre' }
    ] },
    { titre: 'L’île aux surprises', tresor: 'diamant', chute: 'Quelle surprise : un diamant bleu comme la mer !', etapes: [
      { type: 'plan', n: 5 },
      { type: 'laby', w: 5, h: 4 },
      { type: 'chaud', w: 5, h: 4 },
      { type: 'plan', n: 5, proches: true }
    ] },
    { titre: 'Le grand trésor', tresor: 'coffre', chute: 'Le grand coffre est à toi, plein de pièces d’or !', etapes: [
      { type: 'fleches', w: 5, h: 4, n: 6 },
      { type: 'plan', n: 5, proches: true },
      { type: 'laby', w: 6, h: 4 },
      { type: 'chaud', w: 6, h: 4 }
    ] }
  ];

  // =====================================================================================
  //  7 ans : dix îles, du quadrillage à la grande chasse au trésor.
  // =====================================================================================
  var SEPT = [
    { titre: 'Le quadrillage du capitaine', tresor: 'piece', chute: 'Une lettre, un nombre : la pièce d’or était bien là !', etapes: [
      { type: 'cases', mode: 'va', w: 5, h: 4, ns: 4 },
      { type: 'cases', mode: 'va', w: 6, h: 5, ns: 5 },
      { type: 'cases', mode: 'lis', w: 6, h: 5, ns: 5 },
      { type: 'cases', mode: 'lis', w: 6, h: 5, ns: 6 }
    ] },
    { titre: 'La rose des vents', tresor: 'boussole', chute: 'Nord, est, sud, ouest : cette boussole dorée ne te quittera plus.', etapes: [
      { type: 'boussole', w: 6, h: 5, jambes: 1, max: 3 },
      { type: 'boussole', w: 6, h: 5, jambes: 2, max: 3 },
      { type: 'boussole', w: 6, h: 5, jambes: 2, max: 4 },
      { type: 'boussole', w: 7, h: 5, jambes: 3, max: 3 }
    ] },
    { titre: 'La légende de la carte', tresor: 'coquillage', chute: 'Qui sait lire la légende sait lire toute la carte !', etapes: [
      { type: 'legende', mode: 'trouve', w: 6, h: 5 },
      { type: 'legende', mode: 'quoi', w: 6, h: 5 },
      { type: 'legende', mode: 'combien', w: 6, h: 5 },
      { type: 'legende', mode: 'trouve', w: 6, h: 5 }
    ] },
    { titre: 'Défi : le rendez-vous', tresor: 'perle', chute: 'D’abord vers la droite, ensuite vers le haut : rendez-vous réussi !', etapes: [
      { type: 'noeuds', mode: 'plante', w: 5, h: 4 },
      { type: 'noeuds', mode: 'plante', w: 6, h: 5 },
      { type: 'noeuds', mode: 'lis', w: 6, h: 5 },
      { type: 'noeuds', mode: 'lis', w: 6, h: 5 }
    ] },
    { titre: 'Le message du guetteur', tresor: 'longuevue', chute: 'Message reçu ! Avec cette longue-vue, tu verras les signaux de loin.', etapes: [
      { type: 'coder', w: 6, h: 5, jambes: 2, max: 3 },
      { type: 'coder', w: 7, h: 5, jambes: 3, max: 3 },
      { type: 'decoder', w: 7, h: 5, jambes: 2, max: 2 },
      { type: 'decoder', w: 7, h: 5, jambes: 3, max: 2 }
    ] },
    { titre: 'Combien de pas ?', tresor: 'cle', chute: 'Sur une carte, tout est plus petit : l’échelle dit de combien.', etapes: [
      { type: 'echelle', forme: 'droit', unite: 10, w: 6, h: 5 },
      { type: 'echelle', forme: 'coude', unite: 10, w: 6, h: 5 },
      { type: 'echelle', forme: 'coude', unite: 5, w: 6, h: 5 },
      { type: 'echelle', forme: 'coude', unite: 20, w: 7, h: 5 }
    ] },
    { titre: 'Le raccourci', tresor: 'bague', chute: 'Pas un pas de trop : tu as trouvé le plus court chemin.', etapes: [
      { type: 'court', w: 5, h: 4, obst: 4, min: 4 },
      { type: 'court', w: 6, h: 5, obst: 8, min: 6, detour: true },
      { type: 'court', w: 7, h: 5, obst: 11, min: 8, detour: true }
    ] },
    { titre: 'La carte qui tourne', tresor: 'couronne', chute: 'La carte peut tourner dans tous les sens, tu gardes le nord !', etapes: [
      { type: 'boussole', w: 6, h: 5, jambes: 2, max: 3, nord: 1 },
      { type: 'pivot', n: 4, tours: 1, ns: 4 },
      { type: 'pivot', n: 4, tours: 2, ns: 4 },
      { type: 'boussole', w: 6, h: 5, jambes: 2, max: 3, nord: 2 },
      { type: 'pivot', n: 5, tours: 3, ns: 5 }
    ] },
    { titre: 'L’île Mystère', tresor: 'diamant', chute: 'Cases, légende, échelle, raccourci : l’île n’a plus de mystère.', etapes: [
      { type: 'cases', mode: 'lis', w: 7, h: 5, ns: 7 },
      { type: 'legende', mode: 'quoi', w: 7, h: 5 },
      { type: 'echelle', forme: 'coude', unite: 10, w: 7, h: 5 },
      { type: 'coder', w: 7, h: 5, jambes: 3, max: 3 },
      { type: 'court', w: 7, h: 5, obst: 10, min: 7, detour: true }
    ] },
    { titre: 'La grande chasse au trésor', tresor: 'coffre', chute: 'Tous les indices étaient justes : le grand coffre est à toi !', etapes: [
      { type: 'chasse', w: 6, h: 5, indices: ['lieu', 'pas', 'pas'] },
      { type: 'chasse', w: 7, h: 5, indices: ['case', 'pas', 'echelle', 'pas'] },
      { type: 'chasse', w: 7, h: 5, indices: ['lieu', 'echelle', 'pas', 'echelle'], nord: 1 }
    ] }
  ];

  // L'ordre du jeu, du plus simple au plus difficile. « memo » garde la place d'origine : la sauvegarde s'en sert, une réussite déjà notée reste donc la bonne.
  // 4 ans : gauche et droite (plutôt grande section) juste avant le grand trésor.
  // 7 ans : la légende avant la rose des vents ; l'échelle, puis les nombres sur les lignes (plutôt cours moyen) après le reste.
  var ORDRE = { 4: [0, 1, 2, 3, 4, 5, 6, 8, 7, 9], 7: [0, 2, 1, 4, 6, 7, 5, 3, 8, 9] };
  TROIS.forEach(function (q, i) { q.memo = i; }); QUATRE.forEach(function (q, i) { q.memo = i; }); SEPT.forEach(function (q, i) { q.memo = i; });
  QUATRE = ORDRE[4].map(function (i) { return QUATRE[i]; }); SEPT = ORDRE[7].map(function (i) { return SEPT[i]; });

  var DONNEES = { lieux: LIEUX, mots: MOTS, permis: PERMIS, animaux: ANIMAUX, range: RANGE, objets: OBJETS, temp: TEMP, symboles: SYMBOLES, cardinaux: CARDINAUX, tresors: TRESORS,
    missions: { '3': TROIS, '4': QUATRE, '7': SEPT },   // et '9' : les grandes îles, dans grands.js
    // l'âge où chaque île s'apprend d'habitude, dans l'ordre du jeu : elle sert quand un joueur est choisi (joueurs/joueurs.js)
    ages: { '4': [4, 4, 4, 4.3, 4.6, 4.6, 5, 5, 5.3, 5.6], '7': [6.5, 7, 7, 7, 7.5, 7.5, 8, 8.5, 8.5, 9] } };
  if (typeof module !== 'undefined' && module.exports) module.exports = DONNEES;
  else racine.TRESOR_DONNEES = DONNEES;
})(typeof window !== 'undefined' ? window : this);
