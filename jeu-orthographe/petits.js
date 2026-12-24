// La chasse aux mots : les premières missions, pour un niveau de 3 ans. Rien à lire : trois questions, deux réponses, tout est dit à voix haute.
// Chargé après mots.js ; relu par verifier.js.
//   montre  : deux images, une seule répond                { mot, autre, dit: la question, oui, non }     « chat*3 » : trois chats
//   jumelle : deux lettres, une seule est comme le modèle  { lettre, autre }
(function (racine) {
  'use strict';
  var Mots = typeof module !== 'undefined' && module.exports ? require('./mots.js') : racine.Mots;
  var NOMS = { chat: 'le chat', velo: 'le vélo', lune: 'la lune', banane: 'la banane', ballon: 'le ballon', lapin: 'le lapin', poisson: 'le poisson', fleur: 'la fleur', chapeau: 'le chapeau', chaussure: 'la chaussure', lit: 'le lit', escargot: 'l’escargot',
    bus: 'le bus', gateau: 'le gâteau', moto: 'la moto', tasse: 'la tasse', guitare: 'la guitare', pantalon: 'le pantalon', citron: 'le citron', lampe: 'la lampe', soleil: 'le soleil', elephant: 'l’éléphant', robot: 'le robot', tambour: 'le tambour', pain: 'le pain' };
  // comment on reconnaît une lettre : ce qu'on dit après une erreur
  var FORMES = { O: 'elle est toute ronde', S: 'elle se tortille comme un serpent', T: 'elle a un chapeau tout plat', X: 'deux bâtons se croisent', I: 'c’est un seul bâton, tout droit', M: 'elle a deux pointes en haut' };
  function maj(t) { return t.charAt(0).toUpperCase() + t.slice(1); }
  function V(mot, autre, dit, oui, s) { return { t: 'montre', mot: mot, autre: autre, dit: dit, oui: oui, non: 'Ça, c’est ' + NOMS[autre] + '. Touche ' + NOMS[mot] + ' !', s: s }; }
  function ou(mot, autre) { return V(mot, autre, 'Où est ' + NOMS[mot] + ' ?', 'Oui ! C’est ' + NOMS[mot] + ' !', 'mots'); }
  function N(k, un, des, plusieurs) {      // un seul, ou trois : ce qu'on entend change
    return { t: 'montre', mot: plusieurs ? k + '*3' : k, autre: plusieurs ? k : k + '*3', dit: 'Où y a-t-il ' + (plusieurs ? des : un) + ' ?', oui: plusieurs ? 'Oui ! Un, deux, trois : ' + des + ' !' : 'Oui ! Il y a ' + un + ' !', non: plusieurs ? 'Là, il y a ' + un + '. Cherche-en trois !' : 'Là, il y a ' + des + '. Touche l’autre image !', s: 'nombre' };
  }
  function L(l, autre) { return { t: 'jumelle', lettre: l, autre: autre, dit: 'Voici la lettre ' + l + '. Touche la même !', oui: 'Oui ! C’est la lettre ' + l + ' !', non: 'Ça, c’est la lettre ' + autre + '. Cherche la lettre ' + l + ' : ' + FORMES[l] + '.' }; }

  Mots.M[3] = [
    { id: 'montre', titre: 'Où est… ?', icone: 'chat', q: [ou('chat', 'velo'), ou('lune', 'banane'), ou('ballon', 'poisson')], plus: [ou('fleur', 'bus'), ou('lapin', 'chapeau'), ou('gateau', 'moto')] },
    { id: 'devine', titre: 'Devine !', icone: 'lit', q: [
      V('chat', 'ballon', 'Qui fait miaou ?', 'Oui ! Le chat fait miaou !', 'mots'),
      V('chapeau', 'chaussure', 'Qu’est-ce qu’on met sur la tête ?', 'Oui ! Le chapeau, c’est pour la tête !', 'mots'),
      V('lit', 'bus', 'Où est-ce qu’on dort, la nuit ?', 'Oui ! La nuit, on dort dans son lit !', 'mots')
    ], plus: [
      V('poisson', 'lapin', 'Qui vit dans l’eau ?', 'Oui ! Le poisson nage dans l’eau !', 'mots'),
      V('chaussure', 'chapeau', 'Qu’est-ce qu’on met au pied ?', 'Oui ! La chaussure, c’est pour le pied !', 'mots'),
      V('escargot', 'velo', 'Qui porte sa maison sur son dos ?', 'Oui ! L’escargot porte sa coquille !', 'mots')
    ] },
    { id: 'jumelles', titre: 'La même lettre', icone: 'domino', q: [L('O', 'T'), L('S', 'I'), L('X', 'O')], plus: [L('M', 'O'), L('T', 'S'), L('I', 'X')] },
    { id: 'ranger', titre: 'Les familles', icone: 'lapin', q: [
      V('lapin', 'tasse', 'Où est l’animal ?', 'Oui ! Le lapin est un animal !', 'familles'),
      V('banane', 'moto', 'Qu’est-ce qui se mange ?', 'Oui ! La banane, ça se mange !', 'familles'),
      V('pantalon', 'guitare', 'Qu’est-ce qu’on met pour s’habiller ?', 'Oui ! Le pantalon, c’est pour s’habiller !', 'familles')
    ], plus: [
      V('bus', 'fleur', 'Qu’est-ce qui roule sur la route ?', 'Oui ! Le bus roule sur la route !', 'familles'),
      V('elephant', 'lampe', 'Où est l’animal ?', 'Oui ! L’éléphant est un animal !', 'familles'),
      V('tambour', 'pain', 'Qu’est-ce qui fait de la musique ?', 'Oui ! Le tambour fait de la musique !', 'familles')
    ] },
    { id: 'combien', titre: 'Un seul ou trois ?', icone: 'fleur', q: [N('chat', 'un seul chat', 'trois chats', false), N('fleur', 'une seule fleur', 'trois fleurs', true), N('ballon', 'un seul ballon', 'trois ballons', false)],
      plus: [N('lapin', 'un seul lapin', 'trois lapins', true), N('banane', 'une seule banane', 'trois bananes', true), N('poisson', 'un seul poisson', 'trois poissons', false)] },
    { id: 'petitechasse', titre: 'La petite chasse', icone: 'papillon', q: [
      V('soleil', 'citron', 'Qu’est-ce qui brille dans le ciel ?', 'Oui ! Le soleil brille dans le ciel !', 'mots'), L('S', 'O'), N('gateau', 'un seul gâteau', 'trois gâteaux', true)
    ], plus: [V('citron', 'robot', 'Qu’est-ce qui se mange ?', 'Oui ! Le citron, ça se mange ! Et ça pique !', 'familles'), L('M', 'I'), N('escargot', 'un seul escargot', 'trois escargots', false)] }
  ];
  Mots.AGES[3] = [3, 3.1, 3.3, 3.5, 3.7, 3.9]; Mots.NOMS = NOMS;
  if (typeof module !== 'undefined' && module.exports) module.exports = Mots;
})(typeof window !== 'undefined' ? window : this);
