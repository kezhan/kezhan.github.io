// Le labo des couleurs : la série difficile (9). Les codes des écrans (rouge, vert, bleu, de 0 à 255), les complémentaires en lumière et en
// peinture, les contrastes. Chargé après defis.js, par le jeu et par verifier.js, qui recalcule chaque réponse.
// Les molettes avancent de 51 en 51 : 0, 51, 102, 153, 204, 255, soit 00, 33, 66, 99, CC, FF. Les moitiés, les négatifs et les codes de page web
// tombent donc toujours juste.
// genre : 'suivre' (le code est écrit), 'deviner' (la couleur est montrée), 'moitie', 'blanc' (deux projecteurs), 'negatif', 'hexa' (#FF9933) : trois
// molettes ; 'choix' (quatre codes), 'cercle' (le cercle des peintres), 'fonds' (des gris sur des fonds), 'panneaux' (du plus lisible au moins lisible).
(function (racine) {
  'use strict';
  var D = typeof module !== 'undefined' && module.exports ? require('./defis.js') : racine.Defis;
  var PAS = 51;
  // le cercle des peintres : les primaires (0, 4, 8), les secondaires au milieu, puis les mélanges voisins
  var ROUE = [['jaune', [255, 230, 0]], ['jaune orangé', [255, 188, 0]], ['orangé', [255, 138, 0]], ['rouge orangé', [240, 80, 20]], ['rouge', [220, 20, 30]], ['rouge violacé', [165, 20, 95]],
    ['violet', [112, 40, 150]], ['bleu violacé', [68, 48, 170]], ['bleu', [20, 80, 205]], ['bleu-vert', [0, 128, 148]], ['vert', [20, 148, 60]], ['vert-jaune', [150, 200, 30]]];
  var AH = 'A = 10, B = 11, C = 12, D = 13, E = 14, F = 15.';

  D[9] = [
    { genre: 'suivre', cible: [255, 153, 0], dit: 'Un écran fait chaque couleur avec trois nombres, de 0, éteint, à 255, à fond. Règle les molettes sur le code 255, 153, 0.',
      su: 'Beaucoup de rouge, un peu moins de vert, pas de bleu : de l’orange. Chaque point de l’écran a son code.',
      variantes: [
        { cible: [153, 51, 204], dit: 'Rouge, vert, bleu : règle les trois molettes sur le code 153, 51, 204.', su: 'Du rouge, encore plus de bleu, presque pas de vert : du violet.' },
        { cible: [0, 204, 153], dit: 'Rouge, vert, bleu : règle les trois molettes sur le code 0, 204, 153.', su: 'Pas de rouge, beaucoup de vert, un peu moins de bleu : c’est la couleur de certaines mers.' }] },
    { genre: 'choix', quoi: 'gris', bon: [102, 102, 102], autres: [[102, 0, 102], [204, 102, 102], [0, 102, 204]], dit: 'Un seul de ces codes donne un gris. Lequel ?',
      aide: 'Pour un gris, aucune des trois lumières ne doit dominer.', su: 'Trois nombres égaux : aucune couleur ne gagne, c’est un gris. Plus ils sont grands, plus il est clair.',
      variantes: [
        { quoi: 'jaune', bon: [255, 255, 51], autres: [[255, 51, 255], [51, 255, 255], [255, 51, 51]], dit: 'Un seul de ces codes donne un jaune. Lequel ?', aide: 'En lumière, le jaune se fait avec du rouge et du vert.', su: 'Rouge et vert à fond, presque pas de bleu : du jaune.' },
        { quoi: 'rose clair', bon: [255, 204, 204], autres: [[204, 0, 0], [51, 0, 0], [204, 204, 255]], dit: 'Un seul de ces codes donne un rose clair. Lequel ?', aide: 'Un rose clair est presque blanc, avec un peu plus de rouge.', su: 'Les trois nombres sont grands, donc c’est clair. Le rouge dépasse un peu, donc c’est rose.' }] },
    { genre: 'deviner', cible: [255, 102, 153], teinte: 'framboise', sait: 0, dit: 'Fabrique la couleur framboise du modèle. Je te donne un seul nombre : le rouge est à 255.',
      su: 'Voilà le code de la framboise : 255, 102, 153. Un rouge à fond, éclairci par le vert et le bleu.',
      variantes: [
        { cible: [153, 102, 255], teinte: 'lavande', sait: 2, dit: 'Fabrique la couleur lavande du modèle. Je te donne un seul nombre : le bleu est à 255.', su: 'Voilà le code de la lavande : 153, 102, 255.' },
        { cible: [255, 204, 153], teinte: 'abricot', sait: 0, dit: 'Fabrique la couleur abricot du modèle. Je te donne un seul nombre : le rouge est à 255.', su: 'Voilà le code de l’abricot : 255, 204, 153. Les nombres descendent marche par marche.' }] },
    { genre: 'moitie', base: [204, 102, 0], cible: [102, 51, 0], dit: 'Le code 204, 102, 0 donne un orange. Fais-le plus sombre : divise chaque nombre par deux.',
      su: 'Un orange très sombre, c’est du marron ! Pour foncer, on baisse les trois nombres ensemble.',
      variantes: [
        { base: [102, 204, 0], cible: [51, 102, 0], dit: 'Le code 102, 204, 0 donne un vert clair. Fais-le plus sombre : divise chaque nombre par deux.', su: 'Chaque nombre a été divisé par deux : c’est le même vert, à l’ombre.' },
        { base: [204, 0, 102], cible: [102, 0, 51], dit: 'Le code 204, 0, 102 donne un rose vif. Fais-le plus sombre : divise chaque nombre par deux.', su: 'Chaque nombre a été divisé par deux : le rose vif devient un rouge très sombre.' }] },
    { genre: 'blanc', base: [255, 255, 0], cible: [0, 0, 255], dit: 'Un projecteur jaune, 255, 255, 0, éclaire la scène. Règle le deuxième pour faire du blanc au milieu, sans rien de trop.',
      su: 'Le bleu manquait au jaune. Deux lumières qui font du blanc ensemble sont complémentaires.',
      variantes: [
        { base: [0, 255, 255], cible: [255, 0, 0], dit: 'Un projecteur cyan, 0, 255, 255, éclaire la scène. Règle le deuxième pour faire du blanc au milieu, sans rien de trop.', su: 'Le rouge manquait au cyan. Ces deux lumières sont complémentaires.' },
        { base: [255, 0, 255], cible: [0, 255, 0], dit: 'Un projecteur magenta, 255, 0, 255, éclaire la scène. Règle le deuxième pour faire du blanc au milieu, sans rien de trop.', su: 'Le vert manquait au magenta. Ces deux lumières sont complémentaires.' }] },
    { genre: 'negatif', base: [255, 102, 0], cible: [0, 153, 255], dit: 'Dans le négatif d’une image, chaque nombre devient ce qui lui manque pour faire 255. Quel est le négatif de 255, 102, 0 ?',
      su: 'L’orange devient bleu. Le négatif d’une couleur donne sa complémentaire.',
      variantes: [
        { base: [204, 0, 153], cible: [51, 255, 102], dit: 'Dans le négatif d’une image, chaque nombre devient ce qui lui manque pour faire 255. Quel est le négatif de 204, 0, 153 ?', su: 'Le rose vif devient vert. Le négatif d’une couleur donne sa complémentaire.' },
        { base: [51, 204, 0], cible: [204, 51, 255], dit: 'Dans le négatif d’une image, chaque nombre devient ce qui lui manque pour faire 255. Quel est le négatif de 51, 204, 0 ?', su: 'Le vert devient violet. Le négatif d’une couleur donne sa complémentaire.' }] },
    { genre: 'cercle', de: 0, dit: 'Voici le cercle des peintres. La complémentaire du jaune se fait avec les deux autres primaires. Touche sa place !',
      su: 'Rouge et bleu font le violet, juste en face du jaune. Côte à côte, ces deux couleurs ont l’air plus vives.',
      variantes: [
        { de: 4, dit: 'Voici le cercle des peintres. La complémentaire du rouge se fait avec les deux autres primaires. Touche sa place !', su: 'Jaune et bleu font le vert, juste en face du rouge. Côte à côte, ces deux couleurs ont l’air plus vives.' },
        { de: 8, dit: 'Voici le cercle des peintres. La complémentaire du bleu se fait avec les deux autres primaires. Touche sa place !', su: 'Jaune et rouge font l’orangé, juste en face du bleu. Côte à côte, ces deux couleurs ont l’air plus vives.' }] },
    { genre: 'fonds', gris: [128, 128, 158], fonds: [235, 20, 235], bon: [0, 1], dit: 'Deux de ces petits carrés ont exactement le même gris. Lesquels ? Méfie-toi des fonds !',
      su: 'Un gris a l’air plus foncé sur un fond clair, et plus clair sur un fond foncé. L’œil compare toujours avec ce qu’il y a autour.',
      variantes: [{ gris: [158, 128, 128], fonds: [235, 235, 20], bon: [1, 2] }, { gris: [120, 92, 120], fonds: [20, 20, 235], bon: [0, 2] }] },
    { genre: 'panneaux', liste: [['noir', 'jaune', [0, 0, 0], [255, 230, 0]], ['blanc', 'bleu', [255, 255, 255], [40, 70, 220]], ['blanc', 'orange', [255, 255, 255], [240, 120, 20]], ['jaune', 'blanc', [255, 230, 0], [255, 255, 255]]],
      dit: 'Touche les panneaux dans l’ordre, du plus facile à lire au plus difficile.', su: 'Pour bien lire, il faut un grand écart entre le clair et le foncé. Changer seulement de couleur ne suffit pas.',
      variantes: [
        { liste: [['blanc', 'noir', [255, 255, 255], [0, 0, 0]], ['jaune', 'violet', [255, 230, 0], [110, 40, 150]], ['bleu', 'orange', [30, 60, 200], [240, 130, 30]], ['rouge', 'vert', [200, 30, 40], [30, 120, 60]]] },
        { liste: [['noir', 'blanc', [0, 0, 0], [255, 255, 255]], ['blanc', 'violet', [255, 255, 255], [120, 50, 160]], ['bleu', 'turquoise', [20, 50, 190], [70, 180, 190]], ['cyan', 'blanc', [120, 230, 240], [255, 255, 255]]] }] },
    { genre: 'hexa', cible: [255, 153, 51], memo: AH + ' Exemple : 66, c’est 6 × 16 + 6 = 102.', dit: 'Dans une page web, le code s’écrit #FF9933 : deux signes par lumière, comptés par paquets de seize. Règle les molettes !',
      su: 'FF, c’est 15 × 16 + 15 = 255. 99, c’est 9 × 16 + 9 = 153. 33, c’est 3 × 16 + 3 = 51.',
      variantes: [
        { cible: [204, 0, 102], memo: AH + ' Exemple : 33, c’est 3 × 16 + 3 = 51.', dit: 'Dans une page web, le code s’écrit #CC0066 : deux signes par lumière, comptés par paquets de seize. Règle les molettes !', su: 'CC, c’est 12 × 16 + 12 = 204. 00, c’est 0. 66, c’est 6 × 16 + 6 = 102.' },
        { cible: [51, 204, 255], memo: AH + ' Exemple : 99, c’est 9 × 16 + 9 = 153.', dit: 'Dans une page web, le code s’écrit #33CCFF : deux signes par lumière, comptés par paquets de seize. Règle les molettes !', su: '33, c’est 3 × 16 + 3 = 51. CC, c’est 12 × 16 + 12 = 204. FF, c’est 15 × 16 + 15 = 255.' }] }
  ];
  D.PALIERS[9] = [1, 1, 1, 1, 1, 1, 1, 1, 1, 1];     // chaque défi garde sa place ; ce sont les couleurs qui changent d'une série à l'autre

  function lin(v) { v /= 255; return v <= 0.04045 ? v / 12.92 : Math.pow((v + 0.055) / 1.055, 2.4); }
  function lum(c) { return 0.2126 * lin(c[0]) + 0.7152 * lin(c[1]) + 0.0722 * lin(c[2]); }
  function contraste(a, b) { var x = lum(a), y = lum(b); return (Math.max(x, y) + 0.05) / (Math.min(x, y) + 0.05); }      // de 1 (illisible) à 21 (noir sur blanc)
  function hexa(c) { return '#' + c.map(function (v) { return (v < 16 ? '0' : '') + v.toString(16).toUpperCase(); }).join(''); }
  function code(c) { return c.join(', '); }
  function face(i) { return (i + 6) % 12; }
  function molettes(d) { return !!d.cible && !!d.genre; }
  // la couleur du défi : sa goutte dans la barre, son éclaboussure à la fin
  function couleur(d) { return d.genre === 'choix' ? d.bon : d.genre === 'cercle' ? ROUE[face(d.de)][1] : d.genre === 'fonds' ? [d.gris[d.bon[0]], d.gris[d.bon[0]], d.gris[d.bon[0]]] : d.genre === 'panneaux' ? d.liste[0][3] : d.cible; }
  // ce qui est écrit sous l'image du modèle
  function modele(d) {
    return d.genre === 'suivre' ? code(d.cible) : d.genre === 'hexa' ? hexa(d.cible) : d.genre === 'deviner' ? d.teinte : d.genre === 'blanc' ? 'blanc' : d.genre === 'choix' ? d.quoi :
      d.genre === 'cercle' ? ROUE[d.de][0] : d.genre === 'fonds' ? 'deux pareils' : d.genre === 'panneaux' ? 'le plus lisible' : code(d.base);
  }
  D.G = { PAS: PAS, ROUE: ROUE, contraste: contraste, hexa: hexa, code: code, face: face, molettes: molettes, couleur: couleur, modele: modele };
  if (typeof module !== 'undefined' && module.exports) module.exports = D;
})(typeof self !== 'undefined' ? self : this);
