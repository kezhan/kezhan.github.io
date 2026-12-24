// Les toutes premières étapes : courtes (trois questions), deux réponses à chaque fois, et tout est dit à voix haute.
// Chaque question : [le bon dessin, l'autre dessin]. Lu par jeu.js et par verifier.js.
(function (racine) {
  'use strict';
  var M = typeof module !== 'undefined' && module.exports ? require('./missions.js') : racine.MISSIONS, N = 3;
  var NOM = { bateau: 'le bateau', poisson: 'le poisson', dauphin: 'le dauphin', vache: 'la vache', maison: 'la maison', arbre: 'l’arbre', tracteur: 'le tracteur', marmotte: 'la marmotte', bouquetin: 'le bouquetin', poule: 'la poule', ballon: 'le ballon',
    eiffel: 'la tour Eiffel', blanc: 'le mont Blanc', camembert: 'le camembert', bretzel: 'le bretzel', chambord: 'le château', 'p-mer': 'la mer', 'p-montagne': 'la montagne', 'p-campagne': 'la campagne', 'p-ville': 'la ville' };
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function im(k) { return { id: k, dessin: k, mot: NOM[k] }; }
  function deux(id, t, bon, autre, pourquoi, plus) {
    var q = { id: id, lot: 'q', t: t, dit: t, choix: [im(bon), im(autre)], bon: bon, aide: pourquoi, bravo: 'Oui ! ' + pourquoi };
    Object.keys(plus || {}).forEach(function (k) { q[k] = plus[k]; }); return q;
  }
  function ouEst(bon, autre) { return deux(bon + '-' + autre, 'Où est ' + NOM[bon] + ' ?', bon, autre, 'C’est ' + NOM[bon] + '.'); }
  function carte(id, t, dit, bon, aide) { return { id: id, lot: 'q', t: t, dit: dit, montre: id, cibles: ['zone:mer', 'zone:terre'], bon: bon, aide: aide, bravo: 'Oui ! ' + aide }; }
  var MER = 'zone:mer', TERRE = 'zone:terre';
  var m3 = [
    { id: 'p1', titre: 'Où est-ce ?', icone: 'bateau', sansCarte: 1, melange: 1, tire: { q: N }, intro: 'Regarde bien les deux images.', retiens: 'Tu connais déjà le bateau, la vache et la maison !',
      questions: [ouEst('bateau', 'vache'), ouEst('maison', 'poisson'), ouEst('arbre', 'ballon'), ouEst('tracteur', 'dauphin'), ouEst('poule', 'bateau'), ouEst('ballon', 'maison')] },
    { id: 'p2', titre: 'Mer ou montagne ?', icone: 'p-mer', sansCarte: 1, melange: 1, tire: { q: N }, intro: 'La mer, c’est de l’eau. La montagne, c’est très haut.', retiens: 'La mer, c’est de l’eau. La montagne, c’est très haut.',
      questions: [ouEst('p-mer', 'p-montagne'), ouEst('p-montagne', 'p-mer'), deux('nage', 'Où est-ce qu’on nage ?', 'p-mer', 'p-montagne', 'On nage dans la mer.'), deux('neige', 'Où est la neige ?', 'p-montagne', 'p-mer', 'La neige est en haut de la montagne.'), deux('sable', 'Où est le sable ?', 'p-mer', 'p-montagne', 'Le sable est au bord de la mer.')] },
    { id: 'p3', titre: 'Qui vit dans l’eau ?', icone: 'poisson', sansCarte: 1, melange: 1, tire: { q: N }, intro: 'Il y a des animaux dans l’eau, et des animaux sur la terre.', retiens: 'Le poisson et le dauphin vivent dans l’eau. La vache et la poule vivent sur la terre.',
      questions: [deux('eau1', 'Qui vit dans l’eau ?', 'poisson', 'vache', 'Le poisson vit dans l’eau.'), deux('eau2', 'Qui nage dans la mer ?', 'dauphin', 'poule', 'Le dauphin nage dans la mer.'), deux('terre1', 'Qui mange de l’herbe ?', 'vache', 'poisson', 'La vache mange de l’herbe.'), deux('terre2', 'Qui a des plumes ?', 'poule', 'dauphin', 'La poule a des plumes.'), deux('haut', 'Qui vit dans la montagne ?', 'marmotte', 'poisson', 'La marmotte vit dans la montagne.')] },
    { id: 'p4', titre: 'La ville et les champs', icone: 'p-ville', sansCarte: 1, melange: 1, tire: { q: N }, intro: 'En ville, il y a beaucoup de maisons. À la campagne, il y a des champs.', retiens: 'En ville, il y a beaucoup de maisons. À la campagne, il y a des champs.',
      questions: [ouEst('p-ville', 'p-campagne'), ouEst('p-campagne', 'p-ville'), deux('ferme', 'Où est la ferme ?', 'p-campagne', 'p-ville', 'La ferme est à la campagne.'), deux('rue', 'Où y a-t-il beaucoup de maisons ?', 'p-ville', 'p-campagne', 'Il y a beaucoup de maisons en ville.')] },
    { id: 'p5', titre: 'Le bleu, c’est la mer', icone: 'dauphin', calques: { decor: 1 }, tire: { q: N }, intro: 'Voici la carte de la France. Le bleu, c’est la mer !', retiens: 'Sur la carte, le bleu, c’est la mer.',
      questions: [carte('bateau', 'Touche la mer !', 'Le bateau va sur la mer. Touche le bleu !', MER, 'Le bleu, c’est la mer.'), carte('poisson', 'Touche la mer !', 'Le poisson nage dans la mer. Touche le bleu !', MER, 'Le bleu, c’est la mer.'), carte('vache', 'Touche la terre !', 'La vache marche sur la terre. Touche la terre !', TERRE, 'La terre, c’est tout ce qui n’est pas bleu.'), carte('maison', 'Touche la terre !', 'La maison est sur la terre. Touche la terre !', TERRE, 'La terre, c’est tout ce qui n’est pas bleu.')] },
    { id: 'p6', titre: 'La tour Eiffel', icone: 'eiffel', sansCarte: 1, melange: 1, tire: { q: N }, intro: 'La tour Eiffel est très haute. Elle est à Paris, en France !', retiens: 'La tour Eiffel est à Paris, en France.',
      questions: [ouEst('eiffel', 'maison'), ouEst('eiffel', 'arbre'), ouEst('chambord', 'eiffel'), ouEst('camembert', 'eiffel'), deux('haute', 'Qu’est-ce qui est très, très haut ?', 'eiffel', 'poule', 'La tour Eiffel est très haute.')] }
  ];
  M.soigner(m3); M[3] = m3;
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})(this);
