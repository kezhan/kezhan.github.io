/* La toile des grandes musiques : ce que le réseau (univers/) a besoin de savoir, sans charger les partitions.
 * L : id, nom, niveau. RESUME : [court, long]. LIENS : [une musique, une autre musique ou une étoile du réseau, pourquoi]. */
(function (R) {
  'use strict';
  var L = [{ id: 'jasmin', nom: 'La fleur de jasmin', niv: 3 }, { id: 'cafard', nom: 'La cucaracha', niv: 3 }, { id: 'etoiles', nom: 'La sonate facile', niv: 4 }, { id: 'agbadza', nom: 'L’Agbadza', niv: 4 }, { id: 'geetham', nom: 'Le premier chant', niv: 4 }, { id: 'larmes', nom: 'Laisse-moi pleurer', niv: 5 }, { id: 'prelude', nom: 'Le prélude en do', niv: 5 }, { id: 'aloha', nom: 'Aloha ʻOe', niv: 5 }, { id: 'lamma', nom: 'Quand elle parut', niv: 6 }, { id: 'feuille', nom: 'La feuille d’érable', niv: 7 }];
  var RESUME = {
    jasmin: ['Un air de Chine sur cinq notes, qui ne frottent jamais.', 'Un voyageur anglais l’a rapporté dans un livre en 1804 ; Puccini l’a entendu dans une boîte à musique et l’a mis dans un opéra. Cinq notes seulement, et aucune ne frotte sa voisine.'],
    cafard: ['Un petit cafard qui ne peut plus marcher, et tout le Mexique qui chante.', 'Pendant la Révolution mexicaine, chaque camp inventait des couplets pour se moquer de l’autre. L’air est plus vieux encore : un livre en parle déjà en 1819.'],
    etoiles: ['Mozart l’a écrite pour les débutants : une chanson, puis des gammes qui filent.', 'Le 26 juin 1788, Mozart note dans son carnet « une petite sonate pour débutants ». La main gauche balance, la main droite court dans les gammes. Elle ne sera imprimée qu’en 1805.'],
    agbadza: ['Une cloche, un hochet, un tambour, des mains : douze petits temps qui font danser.', 'Au Ghana, au Togo et au Bénin, la cloche des Éwés guide toute la danse. Douze petits temps, que l’on peut partager en deux, en trois ou en quatre : chacun y trouve son pas.'],
    geetham: ['En Inde du Sud, on commence souvent par ce chant, sur un son qui ne s’arrête jamais.', 'Purandara Dasa a rangé les leçons de musique de la plus facile à la plus difficile, il y a presque cinq cents ans. On les suit encore, une note par temps, au-dessus d’un bourdon.'],
    larmes: ['Haendel a pris une danse lente, et elle est devenue un chant de larmes.', 'Une prisonnière demande qu’on la laisse pleurer. L’air est en majeur, et pourtant il serre le cœur : c’est la lenteur, et les silences. Haendel l’avait d’abord écrit pour danser.'],
    prelude: ['Bach prend un accord et l’égrène comme des perles. Rien d’autre, et c’est magnifique.', 'En 1722, Bach l’écrit pour ceux qui apprennent. Un accord déplié, toujours le même dessin, et la lumière qui change quand une seule note bouge. Gounod y posera plus tard un « Ave Maria ».'],
    aloha: ['Une princesse de Hawaï a composé cet adieu. Elle deviendra la dernière reine des îles.', 'Liliʻuokalani l’écrit vers 1878. Au refrain, quatre voix chantent ensemble, et l’adieu s’élargit comme une vague. On dit parfois qu’elle l’a écrit en prison : c’est une légende.'],
    lamma: ['Un chant très ancien, sur dix temps qui se balancent comme une branche.', 'Quelqu’un passe en se balançant, et le rythme fait de même : trois, deux, deux, trois. Cette façon de chanter des poèmes est née dans l’Espagne où l’on parlait arabe.'],
    feuille: ['La main gauche marche, la main droite danse à côté : le ragtime de Scott Joplin.', 'En 1899, Scott Joplin fait tomber les notes juste à côté du pas. L’oreille est surprise, et le corps bouge tout seul. Le jazz grandira avec ces rythmes-là.']
  };
  var LIENS = [];
  var O = { L: L, RESUME: RESUME, LIENS: LIENS, un: function (i) { return L.filter(function (m) { return m.id === i; })[0] || null; }, voisins: function (i) { return LIENS.filter(function (k) { return k[0] === i || k[1] === i; }).map(function (k) { return [k[0] === i ? k[1] : k[0], k[2]]; }); } };
  R.GrandesMusiques = O; if (typeof module === 'object' && module.exports) module.exports = O;
})(typeof window !== 'undefined' ? window : this);
