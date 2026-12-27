/* Les vraies images : le titre, l'auteur et la licence s'affichent sous chacune. Les fichiers sont dans images/, les pages d'origine dans images/CREDITS.md. */
(function () {
  'use strict';
  var I = {
    mains: { titre: 'La grotte des Mains, Argentine', credit: 'Mariano, domaine public', alt: 'Des dizaines de mains claires, entourées de rouge et de noir, sur un rocher', l: 900, h: 675 },
    lampe: { titre: 'Une lampe à graisse de Lascaux', credit: 'Sémhur, CC BY-SA 4.0', alt: 'Une lampe de pierre creuse, en forme de cuillère, avec un manche', l: 900, h: 653 },
    teosinte: { titre: 'La téosinte, son enfant croisé et le maïs', credit: 'John Doebley, CC BY 3.0', alt: 'Trois épis : un tout petit, un moyen et un gros épi de maïs', l: 900, h: 558 },
    tablette: { titre: 'Une tablette de comptes, Mésopotamie', credit: 'BabelStone, CC BY-SA 3.0', alt: 'Une tablette d’argile couverte de dessins, de ronds et d’encoches', l: 900, h: 690 },
    traite: { titre: 'Le traité de paix, musée d’Istanbul', credit: 'Iocanus, CC BY 3.0', alt: 'Des morceaux d’une tablette d’argile couverte d’une écriture très fine', l: 536, h: 900 },
    ostrakon: { titre: 'Un morceau de pot au nom de Cimon', credit: 'Marsyas, CC BY-SA 2.5', alt: 'Un morceau de pot noir avec des lettres grecques gravées', l: 800, h: 506 },
    soutra: { titre: 'Le Soutra du Diamant, 868', credit: 'graveur inconnu, domaine public', alt: 'Un rouleau imprimé : le Bouddha entouré de personnages, et des colonnes d’écriture', l: 700, h: 489 },
    tupaia: { titre: 'La carte de Tupaia, vers 1769', credit: 'd’après Tupaia, domaine public', alt: 'Une vieille carte avec des dizaines de petites îles dans l’océan', l: 900, h: 605 },
    atlas: { titre: 'L’Atlas catalan, 1375', credit: 'attribué à Abraham Cresques, domaine public', alt: 'Un roi couronné assis, un objet rond et doré dans la main', l: 900, h: 642 },
    jikji: { titre: 'Le Jikji, Corée, 1377', credit: 'Zythème, CC0', alt: 'Un livre ancien ouvert, couvert de colonnes d’écriture', l: 900, h: 649 },
    gutenberg: { titre: 'Une Bible de Gutenberg, à New York', credit: 'NYC Wanderer (Kevin Eng), CC BY-SA 2.0', alt: 'Un très gros livre ouvert, imprimé sur deux colonnes', l: 900, h: 563 },
    america: { titre: 'Un morceau de la carte de 1507', credit: 'Martin Waldseemüller, domaine public', alt: 'Une terre longue et étroite sur une carte ancienne, avec un mot écrit dessus', l: 638, h: 700 },
    droits1789: { titre: 'La Déclaration, peinte en 1789', credit: 'Jean-Jacques-François Le Barbier, domaine public', alt: 'Un tableau : deux tables de texte, comme des tables de loi, avec deux personnages au-dessus', l: 510, h: 700 },
    equiano: { titre: 'Olaudah Equiano, 1789', credit: 'Daniel Orme, domaine public', alt: 'Le portrait gravé d’un homme noir en veste, un livre ouvert à la main', l: 459, h: 584 },
    rocket: { titre: 'La Fusée de Stephenson', credit: 'William M. Connolley, CC BY-SA 3.0', alt: 'Une vieille locomotive noire avec une haute cheminée, dans un musée', l: 800, h: 600 },
    treve: { titre: 'Noël 1914, en Belgique', credit: 'Harold Burge Robson, domaine public', alt: 'Des soldats de deux armées, debout ensemble dans un champ', l: 900, h: 563 },
    sel: { titre: 'La marche du sel, 1930', credit: 'photographe inconnu, domaine public', alt: 'Gandhi et ses compagnons marchent, des bâtons à la main', l: 900, h: 605 },
    declaration: { titre: 'Eleanor Roosevelt et la Déclaration', credit: 'FDR Presidential Library & Museum, CC BY 2.0', alt: 'Une femme tient une très grande feuille imprimée', l: 900, h: 706 }
  };
  if (typeof module !== 'undefined') module.exports = I; else window.Images = I;
})();
