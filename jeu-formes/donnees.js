// L'atelier des formes : tous les défis. Ce fichier sert au jeu et au contrôle (node verifier.js).
// Aucune réponse n'est écrite ici quand elle peut se calculer : le jeu et le contrôle la déduisent de la figure.
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique(); else racine.FORMES_DONNEES = fabrique();
})(this, function () {
  'use strict';

  var couleurs = { rouge: '#e8553d', bleu: '#2f8fd6', jaune: '#f6c02c', vert: '#3fb37f', violet: '#9b5fd0', orange: '#f08a3c', rose: '#e2639b', brun: '#a0673c',
    blanc: '#fdf7ea', gris: '#9aa7b3', ciel: '#6cc6ea', nuit: '#3d4a6b', turquoise: '#22a9a0' };

  // les quatre formes des petits : comment on les nomme
  var formes = {
    rond: { un: 'un rond', les: 'les ronds', tout: 'tout ce qui est rond' },
    carre: { un: 'un carré', les: 'les carrés', tout: 'tout ce qui est carré' },
    triangle: { un: 'un triangle', les: 'les triangles', tout: 'tout ce qui a la forme d’un triangle' },
    rectangle: { un: 'un rectangle', les: 'les rectangles', tout: 'tout ce qui a la forme d’un rectangle' }
  };
  // les objets de la chasse aux formes (dessinés dans dessin.js)
  var objets = {
    horloge: { f: 'rond', nom: 'l’horloge' }, ballon: { f: 'rond', nom: 'le ballon' }, pizza: { f: 'rond', nom: 'la pizza' }, roue: { f: 'rond', nom: 'la roue' },
    bouton: { f: 'rond', nom: 'le bouton' }, cookie: { f: 'rond', nom: 'le biscuit' },
    fenetre: { f: 'carre', nom: 'la fenêtre' }, cadeau: { f: 'carre', nom: 'le cadeau' }, de: { f: 'carre', nom: 'le dé' }, tableau: { f: 'carre', nom: 'le tableau' }, gaufre: { f: 'carre', nom: 'la gaufre' },
    part: { f: 'triangle', nom: 'la part de pizza' }, chapeau: { f: 'triangle', nom: 'le chapeau pointu' }, tente: { f: 'triangle', nom: 'la tente' }, panneau: { f: 'triangle', nom: 'le panneau' }, fanion: { f: 'triangle', nom: 'le fanion' },
    porte: { f: 'rectangle', nom: 'la porte' }, livre: { f: 'rectangle', nom: 'le livre' }, telephone: { f: 'rectangle', nom: 'le téléphone' }, chocolat: { f: 'rectangle', nom: 'la tablette de chocolat' }, enveloppe: { f: 'rectangle', nom: 'l’enveloppe' }
  };

  // ---------- 4 ans ----------
  // Une case : f forme, x y centre, puis ses mesures (d diamètre, c côté, w h largeur et hauteur), r angle, k couleur,
  // t : de combien de degrés la pièce est tournée au départ (il faut alors la toucher pour la remettre droite).
  var trous = [
    { zone: [11, 5], cases: [{ f: 'rond', x: 2, y: 2.5, d: 3, k: 'rouge' }, { f: 'carre', x: 5.5, y: 2.5, c: 2.8, k: 'bleu' }, { f: 'tri', x: 9, y: 2.5, w: 3.2, h: 2.8, k: 'jaune' }] },
    { zone: [10, 7], cases: [{ f: 'rond', x: 2.2, y: 1.9, d: 2.8, k: 'vert' }, { f: 'rect', x: 7, y: 1.9, w: 4.2, h: 2, k: 'orange' }, { f: 'carre', x: 2.4, y: 5.1, c: 2.6, k: 'violet' }, { f: 'tri', x: 7.1, y: 5.1, w: 3.2, h: 2.6, k: 'rouge' }] },
    { zone: [11, 6.8], cases: [{ f: 'rond', x: 2.1, y: 2.1, d: 3.4, k: 'bleu' }, { f: 'carre', x: 6, y: 2, c: 3, k: 'jaune' }, { f: 'rond', x: 9.4, y: 1.6, d: 1.8, k: 'bleu' },
      { f: 'carre', x: 1.6, y: 5.4, c: 1.6, k: 'jaune' }, { f: 'tri', x: 5, y: 5.2, w: 3.4, h: 2.6, k: 'rose' }, { f: 'tri', x: 8.8, y: 5.4, w: 1.9, h: 1.5, k: 'rose' }] },
    { zone: [11, 7], aide: 'tourne', cases: [{ f: 'rect', x: 1.6, y: 3.5, w: 4.4, h: 1.9, r: 90, t: 90, k: 'vert' }, { f: 'tri', x: 5, y: 1.9, w: 3.2, h: 2.6, r: 180, t: 180, k: 'orange' }, { f: 'carre', x: 5, y: 5.2, c: 2.4, k: 'rouge' },
      { f: 'demi', x: 8.7, y: 2, d: 3.4, t: 90, k: 'violet' }, { f: 'rond', x: 8.7, y: 5.2, d: 2.2, k: 'jaune' }] },
    { zone: [11, 7], cases: [{ f: 'equerre', x: 1.8, y: 1.9, w: 2.6, h: 2.6, t: 90, k: 'turquoise' }, { f: 'equerre', x: 5, y: 1.9, w: 2.6, h: 2.6, r: 180, t: 270, k: 'turquoise' }, { f: 'ovale', x: 8.6, y: 1.8, w: 3.8, h: 2.2, t: 90, k: 'rose' },
      { f: 'tri', x: 1.9, y: 5.1, w: 2.6, h: 3, r: 90, t: 180, k: 'jaune' }, { f: 'rect', x: 5.6, y: 5.3, w: 3.4, h: 1.5, t: 90, k: 'bleu' }, { f: 'demi', x: 9.1, y: 5.2, d: 2.8, r: 180, t: 180, k: 'rouge' }] },
    { zone: [11.4, 7.4], cases: [{ f: 'rect', x: 3.4, y: 1.2, w: 5.2, h: 1.5, t: 90, k: 'orange' }, { f: 'rect', x: 1.2, y: 4.8, w: 1.5, h: 4.2, t: 90, k: 'vert' }, { f: 'rond', x: 4, y: 4.6, d: 2.8, k: 'rouge' },
      { f: 'tri', x: 7.1, y: 4.6, w: 2.8, h: 2.4, r: 270, t: 90, k: 'violet' }, { f: 'demi', x: 8.9, y: 1.5, d: 3.2, t: 180, k: 'bleu' }, { f: 'carre', x: 9.9, y: 6, c: 1.9, k: 'jaune' }, { f: 'equerre', x: 9.9, y: 3.7, w: 2, h: 2, r: 90, t: 180, k: 'rose' }] }
  ];
  var dessins = [
    { nom: 'une maison', dessin: 'maison', zone: [10, 8], cases: [{ f: 'carre', x: 5, y: 5.6, c: 4, k: 'jaune' }, { f: 'tri', x: 5, y: 2.4, w: 5.2, h: 2.4, k: 'rouge' },
      { f: 'rect', x: 4.1, y: 6.5, w: 1.3, h: 2.2, k: 'brun' }, { f: 'carre', x: 6.1, y: 5.1, c: 1.3, k: 'ciel' }, { f: 'rond', x: 8.6, y: 1.4, d: 1.8, k: 'orange' }] },
    { nom: 'un bateau', dessin: 'bateau', zone: [10, 8], cases: [{ f: 'demi', x: 5, y: 6.3, d: 6.4, r: 180, k: 'rouge' }, { f: 'rect', x: 5, y: 2.7, w: 0.7, h: 4, k: 'brun' },
      { f: 'equerre', x: 6.8, y: 2.9, w: 2.6, h: 3.2, k: 'blanc' }, { f: 'equerre', x: 3.6, y: 3.4, w: 2.2, h: 1.9, r: 270, t: 90, k: 'blanc' }, { f: 'rond', x: 1.5, y: 1.4, d: 1.8, k: 'jaune' }] },
    { nom: 'une fusée', dessin: 'fusee', zone: [10, 9], cases: [{ f: 'rect', x: 5, y: 4.6, w: 2.8, h: 4.4, k: 'blanc' }, { f: 'tri', x: 5, y: 1.4, w: 2.8, h: 2, k: 'rouge' },
      { f: 'equerre', x: 7.3, y: 5.7, w: 1.8, h: 2.2, k: 'rouge' }, { f: 'equerre', x: 2.7, y: 5.7, w: 2.2, h: 1.8, r: 270, t: 90, k: 'rouge' },
      { f: 'rond', x: 5, y: 3.9, d: 1.5, k: 'ciel' }, { f: 'tri', x: 5, y: 7.7, w: 1.8, h: 1.8, r: 180, t: 180, k: 'orange' }] },
    { nom: 'un chat', dessin: 'chat', zone: [10, 8], cases: [{ f: 'rond', x: 6.2, y: 5.5, d: 4, k: 'orange' }, { f: 'rond', x: 3.5, y: 3.3, d: 3, k: 'orange' },
      { f: 'tri', x: 2.6, y: 1.5, w: 1.4, h: 1.4, k: 'orange' }, { f: 'tri', x: 4.4, y: 1.5, w: 1.4, h: 1.4, k: 'orange' },
      { f: 'rect', x: 8.6, y: 3.9, w: 0.8, h: 2.8, t: 90, k: 'brun' }, { f: 'demi', x: 5.2, y: 7.3, d: 1.5, k: 'blanc' }, { f: 'demi', x: 7.2, y: 7.3, d: 1.5, k: 'blanc' }] },
    { nom: 'un poisson', dessin: 'poisson', zone: [10.4, 7], cases: [{ f: 'ovale', x: 4.4, y: 3.6, w: 5.2, h: 3.4, k: 'bleu' }, { f: 'tri', x: 8.1, y: 3.6, w: 2.8, h: 2.3, r: 270, t: 90, k: 'jaune' },
      { f: 'tri', x: 4.4, y: 1.3, w: 1.9, h: 1.2, k: 'jaune' }, { f: 'tri', x: 4.4, y: 5.9, w: 1.9, h: 1.2, r: 180, t: 180, k: 'jaune' }, { f: 'rond', x: 1.2, y: 1.2, d: 1.2, k: 'ciel' }] },
    { nom: 'un train', dessin: 'train', zone: [11.4, 7], cases: [{ f: 'rect', x: 3.2, y: 4.3, w: 4, h: 1.8, k: 'rouge' }, { f: 'carre', x: 2.3, y: 2.3, c: 2.2, k: 'bleu' }, { f: 'rect', x: 4.5, y: 2.7, w: 0.9, h: 1.4, k: 'nuit' },
      { f: 'rect', x: 8.4, y: 4, w: 4, h: 2.4, t: 90, k: 'vert' }, { f: 'rond', x: 2.2, y: 5.8, d: 1.5, k: 'nuit' }, { f: 'rond', x: 4.3, y: 5.8, d: 1.5, k: 'nuit' }, { f: 'rond', x: 7.3, y: 5.8, d: 1.5, k: 'nuit' }, { f: 'rond', x: 9.5, y: 5.8, d: 1.5, k: 'nuit' }] },
    { nom: 'un sapin', dessin: 'sapin', zone: [10, 9.2], cases: [{ f: 'tri', x: 5, y: 6.1, w: 6, h: 2.8, k: 'vert' }, { f: 'tri', x: 5, y: 3.9, w: 4.6, h: 2.6, k: 'vert' }, { f: 'tri', x: 5, y: 1.8, w: 3.2, h: 2.4, k: 'vert' },
      { f: 'rect', x: 5, y: 8.2, w: 1.3, h: 1.4, k: 'brun' }, { f: 'carre', x: 8.2, y: 8.1, c: 1.6, k: 'rouge' }, { f: 'rect', x: 1.8, y: 8.3, w: 2.2, h: 1.2, t: 90, k: 'violet' }] },
    { nom: 'un robot', dessin: 'robot', zone: [10, 9.2], cases: [{ f: 'rect', x: 5, y: 4.9, w: 3.4, h: 3, k: 'gris' }, { f: 'carre', x: 5, y: 2.1, c: 2.4, k: 'turquoise' }, { f: 'rect', x: 2.7, y: 4.8, w: 0.9, h: 2.6, t: 90, k: 'turquoise' }, { f: 'rect', x: 7.3, y: 4.8, w: 0.9, h: 2.6, t: 90, k: 'turquoise' },
      { f: 'rect', x: 4.1, y: 7.5, w: 1.1, h: 2, k: 'nuit' }, { f: 'rect', x: 5.9, y: 7.5, w: 1.1, h: 2, k: 'nuit' }, { f: 'tri', x: 5, y: 0.5, w: 1, h: 0.8, k: 'rouge' }, { f: 'rond', x: 5, y: 4.9, d: 1.6, k: 'jaune' }] }
  ];
  function poser(style) { return function (d) { var o = { t: 'poser', style: style }; Object.keys(d).forEach(function (k) { o[k] = d[k]; }); return o; }; }

  // une perle de collier : 'forme couleur' ou 'forme couleur p' (petite)
  var suites = [
    { ligne: ['rond rouge', 'carre bleu', 'rond rouge', 'carre bleu', 'rond rouge', null], choix: ['carre bleu', 'rond rouge', 'tri jaune'] },
    { ligne: ['tri jaune', 'rond vert', 'tri jaune', 'rond vert', 'tri jaune', 'rond vert', null], choix: ['rond vert', 'carre jaune', 'tri jaune'] },
    { ligne: ['rond rouge', 'rond jaune', 'rond bleu', 'rond rouge', 'rond jaune', null], choix: ['rond rouge', 'rond bleu', 'carre bleu'] },
    { ligne: ['rond rouge', 'carre bleu', 'tri jaune', 'rond rouge', 'carre bleu', 'tri jaune', 'rond rouge', null], choix: ['tri jaune', 'rond rouge', 'carre bleu'] },
    { ligne: ['rond vert', 'rond vert', 'carre rose', 'rond vert', 'rond vert', 'carre rose', 'rond vert', null], choix: ['carre rose', 'rond vert', 'tri vert'] },
    { ligne: ['rond violet', 'rond violet p', 'rond violet', 'rond violet p', 'rond violet', null], choix: ['rond violet', 'carre violet p', 'rond violet p'] },
    { ligne: ['tri orange', 'rect bleu', 'rect bleu', 'tri orange', 'rect bleu', 'rect bleu', 'tri orange', null], choix: ['rect bleu', 'tri orange', 'rond bleu'] },
    { ligne: ['carre rouge', 'rond jaune', 'tri vert', 'carre rouge', null, 'tri vert', 'carre rouge', 'rond jaune'], choix: ['tri vert', 'rond jaune', 'carre rouge'] },
    { ligne: ['carre bleu', 'carre bleu', 'tri rose', 'tri rose', 'carre bleu', 'carre bleu', 'tri rose', null], choix: ['carre bleu', 'tri rose', 'rond rose'] }
  ].map(function (s) { s.t = 'suite'; return s; });

  var mesures = [
    { t: 'comparer', quoi: 'grand', objet: 'ballon', tailles: [0.55, 1, 0.75] },
    { t: 'comparer', quoi: 'petit', objet: 'cadeau', tailles: [1, 0.5, 0.75] },
    { t: 'comparer', quoi: 'long', objet: 'crayon', tailles: [0.5, 1, 0.72] },
    { t: 'comparer', quoi: 'court', objet: 'chenille', tailles: [0.8, 0.4, 1] },
    { t: 'comparer', quoi: 'grand', objet: 'sapin', tailles: [0.62, 0.8, 0.46, 1] },
    { t: 'ranger', objet: 'ballon', tailles: [0.75, 0.45, 1] },
    { t: 'comparer', quoi: 'long', objet: 'chenille', tailles: [0.6, 0.8, 1, 0.4] },
    { t: 'comparer', quoi: 'petit', objet: 'sapin', tailles: [0.8, 1, 0.62, 0.46] },
    { t: 'ranger', objet: 'crayon', tailles: [1, 0.4, 0.8, 0.6] }
  ];

  // ---------- 7 ans ----------
  // Tangram : la silhouette est une réunion de polygones. « c » : repère classique (le carré du tangram est un carreau) ;
  // « r » : repère tourné de 45° (le grand triangle a son grand côté le long du quadrillage).
  var T = ['G', 'G', 'M', 'P', 'P', 'C', 'L'];
  function tangram(nom, repere, polys, plus) {
    var o = { t: 'couvrir', jeu: 'tangram', nom: nom, pieces: T, pas: 45 }; o[repere] = polys;
    if (plus) Object.keys(plus).forEach(function (k) { o[k] = plus[k]; });
    return o;
  }
  var tangram1 = [
    tangram('le carré', 'r', [[[0, 0], [4, 0], [4, 4], [0, 4]]], { aide: true, range: true, dire: 'Voici les 7 pièces du tangram. Glisse-les sur le carré en suivant les traits : elles sont déjà bien tournées.' }),
    tangram('le grand triangle', 'r', [[[0, 4], [4, 0], [8, 4]]], { aide: true, dire: 'Recouvre le grand triangle. Touche une pièce pour la tourner : les traits te guident.' }),
    tangram('la maison', 'c', [[[0, 2], [2, 0], [4, 2]], [[0, 2], [4, 2], [4, 3], [0, 3]]], { range: true, dire: 'Recouvre la maison. Les pièces sont déjà bien tournées, mais il n’y a plus de traits !' }),
    tangram('le rectangle', 'c', [[[0, 0], [4, 0], [4, 2], [0, 2]]], { dire: 'Recouvre le rectangle avec les 7 pièces. Touche une pièce pour la tourner ; le bouton Retourner la met sur son autre face.' }),
    tangram('l’arbre', 'c', [[[0, 2], [2, 0], [4, 2]], [[1, 2], [3, 2], [3, 4], [1, 4]]]),
    tangram('le voilier', 'c', [[[0, 3], [5, 3], [4, 4], [1, 4]], [[2, 1], [2, 3], [0, 3]], [[2, 1], [4, 3], [2, 3]]])
  ];
  var tangram2 = [
    tangram('la fusée', 'c', [[[1, 0], [2, 1], [0, 1]], [[0, 1], [2, 1], [2, 4], [0, 4]], [[0, 3], [0, 4], [-1, 4]], [[2, 3], [3, 4], [2, 4]]]),
    tangram('le poisson', 'c', [[[0, 1], [1, 0], [3, 0], [4, 1], [3, 2], [1, 2]], [[4, 1], [5, 0], [5, 2]], [[1, 0], [2, -1], [3, 0]]]),
    tangram('le chat', 'r', [[[1, 0], [1, 2], [2, 1]], [[3, 0], [3, 2], [2, 1]], [[2, 1], [3, 2], [2, 3], [1, 2]], [[2, 3], [4, 5], [2, 7], [0, 5]], [[2, 7], [4, 7], [4, 5]], [[4, 7], [6, 7], [7, 6], [5, 6]]]),
    tangram('le pont', 'c', [[[0, 0], [5, 0], [5, 2], [4, 2], [3, 1], [2, 1], [1, 2], [0, 2]]]),
    tangram('le château', 'c', [[[0, 0], [1, 0], [1, 1], [2, 1], [2, 0], [3, 0], [3, 3], [0, 3]]]),
    tangram('le chapeau', 'c', [[[1, 0], [3, 0], [3, 2], [4, 2], [4, 3], [0, 3], [0, 2], [1, 2]]])
  ];
  var tangram3 = [
    tangram('le trapèze', 'c', [[[2, 0], [4, 0], [6, 2], [0, 2]]]),
    tangram('le parallélogramme', 'c', [[[2, 0], [6, 0], [4, 2], [0, 2]]]),
    tangram('la botte', 'c', [[[0, 0], [2, 0], [2, 2], [4, 2], [4, 3], [0, 3]]]),
    tangram('l’hexagone', 'c', [[[1, 0], [4, 0], [5, 1], [4, 2], [1, 2], [0, 1]]]),
    tangram('le masque du renard', 'c', [[[0, 0], [2, 2], [4, 0], [4, 3], [0, 3]]]),
    tangram('le nœud papillon', 'c', [[[0, 0], [2, 2], [0, 4]], [[4, 0], [4, 4], [2, 2]]]),
    tangram('la flèche', 'c', [[[0, 0], [2, 0], [4, 2], [2, 4], [0, 4], [2, 2]]])
  ];

  // Polygones, sur un quadrillage de 6 carreaux de côté
  var P = {
    tri: [[1, 5], [5, 5], [3, 1]], triR: [[1, 1], [1, 5], [5, 5]], triPointe: [[0, 5], [6, 5], [3, 2]], triLong: [[0, 4], [6, 5], [2, 1]],
    carre: [[1, 1], [5, 1], [5, 5], [1, 5]], rect: [[0, 2], [6, 2], [6, 5], [0, 5]], losange: [[3, 0], [5, 3], [3, 6], [1, 3]], paral: [[1, 1], [6, 1], [5, 5], [0, 5]],
    trapR: [[1, 1], [4, 1], [6, 5], [1, 5]], trap: [[2, 1], [4, 1], [6, 5], [0, 5]], cerf: [[3, 0], [5, 2], [3, 6], [1, 2]],
    penta: [[3, 0], [6, 2], [5, 6], [1, 6], [0, 2]], maison: [[3, 0], [6, 3], [6, 6], [0, 6], [0, 3]],
    hexa: [[2, 0], [4, 0], [6, 3], [4, 6], [2, 6], [0, 3]], coude: [[0, 0], [3, 0], [3, 3], [6, 3], [6, 6], [0, 6]], fleche: [[0, 2], [3, 2], [3, 0], [6, 3], [3, 6], [3, 4], [0, 4]]
  };
  var polygones = [
    { t: 'pointer', quoi: 'sommets', poly: 'tri', dire: 'Un sommet, c’est un coin de la figure. Touche tous les sommets, puis vérifie.', chute: '3 sommets et 3 côtés : c’est un triangle.' },
    { t: 'compter', quoi: 'cotes', poly: 'penta', choix: [4, 5, 6, 3], dire: 'Combien de côtés a cette figure ?', chute: '5 côtés : c’est un pentagone.' },
    { t: 'pointer', quoi: 'sommets', poly: 'hexa', dire: 'Touche tous les sommets de la figure, puis vérifie.', chute: '6 sommets et 6 côtés : c’est un hexagone.' },
    { t: 'trouver', regle: { cotes: 3 }, polys: ['tri', 'carre', 'triR', 'penta', 'triLong', 'losange'], dire: 'Touche tous les triangles.', chute: 'Un triangle a toujours 3 côtés, quelle que soit sa forme.' },
    { t: 'trouver', regle: { cotes: 4 }, polys: ['rect', 'tri', 'losange', 'hexa', 'trap', 'penta', 'cerf', 'maison'], dire: 'Un quadrilatère a 4 côtés. Touche tous les quadrilatères.', chute: 'Rectangle, losange, trapèze, cerf-volant : tous ont 4 côtés.' },
    { t: 'pointer', quoi: 'droits', poly: 'carre', dire: 'Un angle droit, c’est un coin bien carré, comme le coin d’une feuille. Touche tous les angles droits.', chute: 'Le carré a 4 angles droits.' },
    { t: 'pointer', quoi: 'droits', poly: 'triR', dire: 'Touche l’angle droit de ce triangle, puis vérifie.', chute: 'Un triangle qui a un angle droit s’appelle un triangle rectangle.' },
    { t: 'pointer', quoi: 'droits', poly: 'trapR', dire: 'Touche tous les angles droits de cette figure.', chute: '2 angles droits seulement : les deux autres coins sont penchés.' },
    { t: 'compter', quoi: 'droits', poly: 'maison', choix: [2, 3, 4, 5], dire: 'Combien d’angles droits a cette maison ? Attention au toit !', chute: '3 angles droits : deux en bas, et un tout en haut du toit.' },
    { t: 'pointer', quoi: 'droits', poly: 'triPointe', dire: 'Ce triangle cache un angle droit. Trouve-le !', chute: 'L’angle droit est en haut : il est juste tourné.' },
    { t: 'trouver', regle: { cotes: 5 }, polys: ['hexa', 'losange', 'penta', 'coude'], dire: 'Touche le pentagone : la figure qui a 5 côtés.', chute: 'Penta veut dire cinq.' },
    { t: 'compter', quoi: 'cotes', poly: 'fleche', choix: [5, 6, 7, 8], dire: 'Combien de côtés a cette flèche ?', chute: '7 côtés, et donc 7 sommets.' },
    { t: 'trouver', regle: { droits: 4 }, polys: ['carre', 'losange', 'paral', 'rect', 'trapR', 'cerf'], dire: 'Touche les figures qui ont 4 angles droits.', chute: 'Seuls le carré et le rectangle ont 4 angles droits.' }
  ];

  // Aire et périmètre : la figure est écrite en carreaux (X)
  var aires = [
    { t: 'mesurer', quoi: 'aire', fig: ['XXX', 'XXX'], dire: 'L’aire, c’est le nombre de carreaux de la figure. Touche les carreaux pour les compter.', chute: '2 rangées de 3 carreaux : l’aire est de 6 carreaux.' },
    { t: 'mesurer', quoi: 'aire', fig: ['X..', 'X..', 'XXX'], dire: 'Quelle est l’aire de cette figure, en carreaux ?', chute: 'L’aire est de 5 carreaux.' },
    { t: 'mesurer', quoi: 'aire', fig: ['..XX', '.XXX', 'XXXX', '.X..'], dire: 'Quelle est l’aire de cette figure, en carreaux ?', chute: 'L’aire est de 10 carreaux.' },
    { t: 'mesurer', quoi: 'perimetre', fig: ['XX', 'XX'], dire: 'Le périmètre, c’est la longueur du tour de la figure. Touche chaque côté de carreau sur le bord pour les compter.', chute: '4 fois 2 : le périmètre est de 8 côtés de carreau.' },
    { t: 'mesurer', quoi: 'perimetre', fig: ['XXXX'], dire: 'Quel est le périmètre de ce rectangle ? Compte les côtés de carreau tout autour.', chute: '4 + 1 + 4 + 1 : le périmètre est de 10.' },
    { t: 'mesurer', quoi: 'perimetre', fig: ['X..', 'X..', 'XXX'], dire: 'Quel est le périmètre de cette figure ?', chute: 'Le périmètre est de 12 côtés de carreau.' },
    { t: 'colorier', grille: [5, 4], regle: { aire: 5 }, dire: 'Colorie une figure d’un seul morceau dont l’aire est de 5 carreaux.', chute: 'Il existe 12 figures différentes de 5 carreaux !' },
    { t: 'colorier', grille: [6, 4], regle: { rectangle: true, aire: 8 }, dire: 'Colorie un rectangle dont l’aire est de 8 carreaux.', chute: '2 rangées de 4 carreaux, ou 4 rangées de 2 : cela fait bien 8.' },
    { t: 'colorier', grille: [6, 4], regle: { rectangle: true, perimetre: 10 }, dire: 'Colorie un rectangle dont le périmètre est de 10.', chute: 'Deux rectangles conviennent : 1 sur 4 et 2 sur 3.' },
    { t: 'colorier', grille: [5, 4], regle: { aire: 4, perimetre: 10 }, dire: 'Colorie une figure d’aire 4 et de périmètre 10.', chute: 'Même aire que le carré de 4 carreaux, mais un tour plus long !' },
    { t: 'colorier', grille: [5, 5], regle: { carre: true, perimetre: 12 }, dire: 'Colorie un carré dont le périmètre est de 12.', chute: '4 côtés de 3 : le périmètre est de 12, et l’aire de 9.' },
    { t: 'colorier', grille: [6, 5], regle: { aire: 6, perimetre: 14 }, dire: 'Dernier défi : une figure d’aire 6 et de périmètre 14.', chute: 'Plus la figure est allongée ou biscornue, plus son tour est long.' }
  ];

  // Géoplan de 5 clous sur 5 ; « exemple » est une réponse possible, montrée par l'indice
  var geoplan = [
    { regle: { cotes: 3 }, dire: 'Tends l’élastique de clou en clou pour faire un triangle. Reviens au premier clou pour fermer.', exemple: [[0, 4], [4, 4], [2, 0]] },
    { regle: { carre: true }, dire: 'Fais un carré.', exemple: [[1, 1], [3, 1], [3, 3], [1, 3]] },
    { regle: { rectangle: true }, dire: 'Fais un rectangle qui n’est pas un carré.', exemple: [[0, 1], [4, 1], [4, 3], [0, 3]] },
    { regle: { cotes: 3, droits: 1 }, dire: 'Fais un triangle qui a un angle droit.', exemple: [[0, 0], [0, 3], [4, 3]] },
    { regle: { cotes: 5 }, dire: 'Fais un pentagone : une figure à 5 côtés.', exemple: [[2, 0], [4, 2], [3, 4], [1, 4], [0, 2]] },
    { regle: { cotes: 4, droits: 0 }, dire: 'Fais un quadrilatère qui n’a aucun angle droit.', exemple: [[1, 0], [4, 0], [3, 3], [0, 3]] },
    { regle: { carre: true, aire: 4 }, dire: 'Fais un carré dont l’aire est de 4 carreaux.', exemple: [[0, 0], [2, 0], [2, 2], [0, 2]] },
    { regle: { rectangle: true, aire: 6 }, dire: 'Fais un rectangle dont l’aire est de 6 carreaux.', exemple: [[0, 0], [3, 0], [3, 2], [0, 2]] },
    { regle: { cotes: 6 }, dire: 'Fais un hexagone : une figure à 6 côtés.', exemple: [[1, 0], [3, 0], [4, 2], [3, 4], [1, 4], [0, 2]] },
    { regle: { cotes: 4, droits: 2 }, dire: 'Fais un quadrilatère qui a exactement 2 angles droits.', exemple: [[0, 0], [2, 0], [4, 4], [0, 4]] },
    { regle: { cotes: 3, droits: 1, aire: 2 }, dire: 'Fais un triangle rectangle dont l’aire est de 2 carreaux.', exemple: [[0, 0], [2, 0], [0, 2]] },
    { regle: { carre: true, penche: true }, dire: 'Le défi du chef : un carré penché, sans aucun côté horizontal.', exemple: [[2, 0], [4, 2], [2, 4], [0, 2]] }
  ].map(function (g) { g.t = 'geoplan'; g.n = 5; return g; });

  // Reproduire : des chemins de nœud en nœud sur un quadrillage [largeur, hauteur]
  var traces = [
    { nom: 'le carré', grille: [4, 4], chemins: [[[1, 1], [3, 1], [3, 3], [1, 3], [1, 1]]] },
    { nom: 'la maison', grille: [4, 4], chemins: [[[0, 4], [0, 2], [2, 0], [4, 2], [4, 4], [0, 4]], [[0, 2], [4, 2]]] },
    { nom: 'la flèche', grille: [6, 4], chemins: [[[0, 1], [3, 1], [3, 0], [6, 2], [3, 4], [3, 3], [0, 3], [0, 1]]] },
    { nom: 'le bateau', grille: [6, 4], chemins: [[[0, 3], [6, 3], [5, 4], [1, 4], [0, 3]], [[3, 3], [3, 0], [5, 2], [3, 2]]] },
    { nom: 'le diamant', grille: [4, 4], chemins: [[[2, 0], [4, 2], [2, 4], [0, 2], [2, 0]], [[2, 0], [2, 4]], [[0, 2], [4, 2]]] },
    { nom: 'le poisson', grille: [6, 4], chemins: [[[0, 2], [2, 0], [4, 2], [2, 4], [0, 2]], [[4, 2], [6, 0], [6, 4], [4, 2]]] },
    { nom: 'le cœur', miroir: true, grille: [6, 5], chemins: [[[3, 1], [2, 0], [1, 0], [0, 1], [0, 2], [3, 5]]] },
    { nom: 'le sapin', miroir: true, grille: [6, 5], chemins: [[[3, 0], [1, 2], [2, 2], [0, 4], [2, 4], [2, 5], [3, 5]]] },
    { nom: 'le papillon', miroir: true, grille: [8, 5], chemins: [[[4, 1], [1, 0], [0, 2], [2, 3], [1, 5], [4, 4]], [[4, 1], [3, 0]], [[4, 1], [4, 4]]] }
  ].map(function (g) { g.t = 'tracer'; return g; });

  // Pavages : une zone en carreaux (X) et les pièces à y ranger sans trou ni chevauchement
  function fois(t, n) { var a = []; while (n--) a.push(t); return a; }
  var pavages = [
    { zone: ['XX', 'XX', 'XX'], pieces: fois('I2', 3), dire: 'Paver, c’est recouvrir sans trou et sans que les pièces se chevauchent. Range les 3 barres.' },
    { zone: ['XXX', 'XXX', 'XXX'], pieces: ['I3', 'L3', 'L3'], dire: 'Recouvre le carré. Touche une pièce pour la tourner.' },
    { zone: ['XXXX', 'XXXX', 'XXXX'], pieces: fois('L3', 4), dire: 'Pave le rectangle avec 4 coudes.' },
    { zone: ['.XX.', 'XXXX', 'XXXX', '.XX.'], pieces: fois('L3', 4), dire: 'Pave la croix avec 4 coudes.' },
    { zone: ['XXXX', 'XXXX', 'XXXX', 'XXXX'], pieces: fois('L4', 4), dire: 'Pave le carré avec 4 pièces en L. Tu peux aussi les retourner.' },
    { zone: ['XXXX', 'XXXX', 'XXXX', 'XXXX'], pieces: fois('T4', 4), dire: 'Pave le carré avec 4 pièces en T. Elles tournent comme un moulin !' },
    { zone: ['XXXX', 'XXXX', 'XXXX', 'XXXX'], pieces: ['G', 'G', 'M', 'M', 'O4'], dire: 'Des triangles et un carré : pave le grand carré.' },
    { zone: ['XXXX', 'XXXX', 'XXXX', 'XXXX'], pieces: ['S4', 'S4', 'L4', 'L4'], dire: 'Pave le carré avec 2 pièces en S et 2 pièces en L.' },
    { zone: ['XXXXX', 'XXXXX', 'XXXXX', 'XXXXX'], pieces: ['L4', 'L4', 'T4', 'T4', 'O4'], dire: 'Pave le rectangle avec ces 5 pièces.' },
    { zone: ['XXXXXX', 'XXXXXX', 'XXXXXX', 'XXXXXX'], pieces: ['I4', 'O4', 'T4', 'T4', 'L4', 'S4'], dire: 'Le grand pavage : 6 pièces différentes à ranger.' }
  ].map(function (p) { p.t = 'couvrir'; p.jeu = 'pavage'; p.pas = 90; return p; });

  var ateliers = {
    '4': [
      { id: 'chasse', titre: 'La chasse aux formes', fin: 'Tu reconnais les formes partout !', defis: [
        { t: 'trouver', forme: 'rond', objets: ['horloge', 'livre', 'ballon', 'tente'] },
        { t: 'trouver', forme: 'carre', objets: ['cadeau', 'roue', 'fenetre', 'part'] },
        { t: 'trouver', forme: 'triangle', objets: ['tente', 'bouton', 'chocolat', 'chapeau', 'tableau', 'part'] },
        { t: 'trouver', forme: 'rectangle', objets: ['porte', 'cookie', 'livre', 'ballon', 'panneau', 'enveloppe'] },
        { t: 'trouver', forme: 'rond', objets: ['pizza', 'gaufre', 'roue', 'telephone', 'fanion', 'cookie', 'bouton', 'cadeau'] },
        { t: 'trouver', forme: 'carre', objets: ['fenetre', 'porte', 'de', 'livre', 'tableau', 'chocolat', 'gaufre', 'horloge'] },
        { t: 'trouver', forme: 'triangle', objets: ['fanion', 'de', 'panneau', 'pizza', 'part', 'enveloppe', 'chapeau', 'telephone'] }
      ] },
      { id: 'trous', titre: 'Les formes à trous', fin: 'Chaque forme a trouvé sa place !', defis: trous.map(poser('trous')) },
      { id: 'dessins', titre: 'Les dessins en formes', fin: 'Avec des formes, on peut tout dessiner !', defis: dessins.map(poser('dessin')) },
      { id: 'mesures', titre: 'Grand ou petit ?', fin: 'Grand, petit, long, court : tu sais comparer !', defis: mesures },
      { id: 'colliers', titre: 'Les colliers', fin: 'Tes colliers sont magnifiques !', defis: suites }
    ],
    '7': [
      { id: 'tangram1', titre: 'Tangram : premiers pas', fin: 'Tu connais les 7 pièces du tangram !', defis: tangram1 },
      { id: 'polygones', titre: 'Côtés, sommets, angles droits', fin: 'Les polygones n’ont plus de secret pour toi.', defis: polygones },
      { id: 'tangram2', titre: 'Tangram : les figures', fin: 'Sept pièces, et tant de figures !', defis: tangram2 },
      { id: 'aires', titre: 'Aire et périmètre', fin: 'Tu sais mesurer une figure : son aire et son tour.', defis: aires },
      { id: 'geoplan', titre: 'Le géoplan', fin: 'Bravo, as de l’élastique !', defis: geoplan },
      { id: 'traces', titre: 'Reproduire et miroir', fin: 'Quel coup de crayon précis !', defis: traces },
      { id: 'pavages', titre: 'Les pavages', fin: 'Pas un trou, pas un chevauchement : du travail de carreleur !', defis: pavages },
      { id: 'tangram3', titre: 'Tangram : les grands défis', fin: 'Tu es un maître du tangram !', defis: tangram3 }
    ]
  };

  return { couleurs: couleurs, formes: formes, objets: objets, polys: P, ateliers: ateliers, tangram: T };
});
