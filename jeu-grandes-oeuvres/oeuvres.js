/* Les grandes œuvres : ce que l'on montre et où cela se trouve sur l'image. Les phrases sont dans textes.js.
 * Partout, l'unité est le millième de la largeur de l'image : [500, 0] est en haut, au milieu. H : la hauteur dans cette unité.
 * details : ce que l'on cherche à la loupe, [x, y, rayon]. lignes : les traits que le doigt suit ; cadre : la partie de l'image à montrer pendant ce temps.
 * agir : la façon d'entrer propre à cette œuvre (miroir, mesure, cadre, lumiere, couleur, tour, rythme, batir). refaire : l'atelier.
 * Les images de jeu-films et de jeu-musee sont lues là-bas, jamais copiées. */
(function (R) {
  'use strict';
  var F = '../jeu-films/vraies/', M = '../jeu-musee/vraies/', V = 'vraies/', AIC = 'https://www.artic.edu/artworks/', CLE = 'https://www.clevelandart.org/art/', C = 'https://commons.wikimedia.org/wiki/File:';
  function rond(cx, cy, rx, ry, a, b, n) { var l = []; for (var i = 0; i <= n; i++) { var t = (a + (b - a) * i / n) * Math.PI / 180; l.push([Math.round(cx + Math.cos(t) * rx), Math.round(cy + Math.sin(t) * ry)]); } return l; }
  var L = [
    { id: 'vague', nom: 'La grande vague', qui: 'Hokusai', ou: 'Japon', quand: 'vers 1831', quoi: 'une estampe de 25 cm sur 38', niv: 3, ton: '#2c5d8a', img: F + 'vague.webp', L: 1280, H: 672, mur: [0, 0, 1000, 672],
      credit: { par: 'Katsushika Hokusai', lic: 'domaine public', page: C + 'Tsunami_by_hokusai_19th_century.jpg' },
      details: [[636, 462, 62], [560, 235, 85], [830, 460, 95], [70, 120, 85]],
      lignes: [{ p: [[84, 234], [150, 165], [240, 100], [330, 66], [400, 62], [455, 90], [500, 135], [540, 180], [585, 215]] }, { p: [[400, 235], [402, 320], [425, 400], [470, 455], [530, 492], [610, 518], [700, 526], [800, 490], [900, 390], [1000, 266]] }, { p: [[560, 492], [600, 462], [628, 434], [645, 434], [675, 465], [710, 490]], cadre: [380, 240, 900, 620] }, { p: [[240, 470], [285, 435], [322, 385], [342, 373], [382, 393], [440, 440], [492, 490]], cadre: [100, 260, 760, 640] }],
      agir: { sorte: 'miroir' }, comparer: { avec: 'nuit' }, refaire: { encres: ['#1f3f6e', '#5d93b8', '#cfe3e6', '#e6cfa3', '#c9805e', '#3a3a3a'] } },
    { id: 'rue', nom: 'Rue de Paris, temps de pluie', court: 'Rue de Paris', qui: 'Gustave Caillebotte', ou: 'France', quand: '1877', quoi: 'une peinture à l’huile de 2 m 12 sur 2 m 76', niv: 5, ton: '#5f6f7c', img: V + 'rue.webp', L: 1600, H: 776, mur: [0, 60, 1000, 730],
      credit: { par: 'Gustave Caillebotte, Art Institute of Chicago', lic: 'domaine public (CC0)', page: AIC + '20684/paris-street-rainy-day' },
      details: [[770, 366, 42], [135, 396, 62], [345, 345, 50], [535, 352, 48]],
      lignes: [{ p: [[340, 125], [382, 177], [425, 230], [467, 282], [512, 338]] }, { p: [[340, 257], [383, 277], [426, 298], [470, 318], [512, 338]] }, { p: [[0, 342], [250, 342], [500, 342], [750, 342], [1000, 342]] }, { p: [[490, 0], [489, 190], [488, 380], [486, 575]] }],
      agir: { sorte: 'mesure', etalon: [505, 329, 558, 386], sur: [390, 333, 561], fois: 4 }, comparer: { avec: 'fete' }, refaire: { encres: ['#3b4652', '#8f9fb0', '#d9d2c0', '#8a3b34', '#2d6a55', '#c9a35c'] } },
    { id: 'bain', nom: 'Le bain de l’enfant', qui: 'Mary Cassatt', ou: 'France', quand: '1893', quoi: 'une peinture à l’huile de 1 m sur 67 cm', niv: 4, ton: '#7b8f77', img: V + 'bain.webp', L: 1150, H: 1517, mur: [40, 60, 960, 1320],
      credit: { par: 'Mary Cassatt, Art Institute of Chicago', lic: 'domaine public (CC0)', page: AIC + '111442/the-child-s-bath' },
      details: [[270, 1150, 85], [650, 690, 100], [780, 1430, 110], [210, 1465, 95]],
      lignes: [{ p: [[430, 355], [400, 560], [365, 780], [325, 970], [285, 1140]] }, { p: [[575, 375], [555, 570], [530, 790], [505, 1010], [490, 1200]] }, { p: rond(398, 1165, 250, 145, 180, 540, 24) }, { p: [[160, 440], [135, 620], [145, 800], [190, 960], [235, 1080], [280, 1160]] }],
      agir: { sorte: 'cadre', missions: [{ dans: [[285, 1150], [500, 1230]], dehors: [[330, 380], [575, 390]] }, { dans: [[330, 380], [575, 390]], dehors: [[285, 1150], [500, 1230]] }, { dans: [[800, 1290], [760, 1420]], dehors: [[500, 1230], [330, 380], [630, 700]] }] }, comparer: { avec: 'mere' }, refaire: { encres: ['#5e7a63', '#b79ab8', '#e6e4dd', '#c96f58', '#2f3240', '#d9ab8a'] } },
    { id: 'coq', nom: 'Saint Pierre et le coq', qui: 'Georges de La Tour', ou: 'Lorraine', quand: '1645', quoi: 'une peinture à l’huile de 1 m 14 sur 95 cm', niv: 6, ton: '#9a6a34', img: V + 'coq.webp', L: 1250, H: 1231, mur: [0, 0, 1000, 1231],
      credit: { par: 'Georges de La Tour, Cleveland Museum of Art', lic: 'domaine public (CC0)', page: CLE + '1951.454' },
      details: [[615, 105, 60], [105, 325, 75], [430, 385, 85], [118, 1010, 85]],
      lignes: [{ p: [[110, 325], [235, 270], [360, 215], [480, 160], [590, 112]] }, { p: [[590, 112], [555, 200], [505, 290], [440, 380]] }, { p: [[440, 380], [330, 365], [220, 345], [110, 325]] }, { p: [[120, 985], [160, 985], [200, 975], [240, 960]], cadre: [0, 700, 560, 1231] }],
      agir: { sorte: 'lumiere', lampe: [140, 960, 560] }, comparer: { avec: 'perle' }, refaire: { encres: ['#1c1712', '#6b4a2a', '#c98a4b', '#f2d6a0', '#b1452e', '#39505c'] } },
    { id: 'nuit', nom: 'La nuit étoilée', qui: 'Vincent van Gogh', ou: 'France', quand: '1889', quoi: 'une peinture à l’huile de 74 cm sur 92', niv: 4, ton: '#2f4fa0', img: F + 'nuit.webp', L: 1280, H: 792, mur: [0, 0, 1000, 792],
      credit: { par: 'Vincent van Gogh', lic: 'domaine public', page: C + 'Van_Gogh_-_Starry_Night_-_Google_Art_Project.jpg' },
      details: [[570, 585, 75], [905, 140, 95], [670, 372, 65], [50, 740, 75]],
      lignes: [{ p: [[215, 785], [165, 610], [160, 470], [185, 330], [190, 180], [196, 55]] }, { p: [[566, 690], [568, 630], [567, 570], [565, 505]], cadre: [330, 400, 830, 792] }, { p: [[0, 205], [110, 235], [230, 215], [330, 155], [430, 118], [530, 125], [610, 175], [640, 250], [600, 300], [535, 292], [515, 235]] }, { p: [[400, 575], [470, 545], [540, 560], [640, 505], [700, 495], [760, 525], [840, 495], [900, 445], [980, 405]] }],
      agir: { sorte: 'couleur' }, comparer: { avec: 'proue' }, refaire: { encres: ['#1e2f6e', '#3f6fc0', '#a9cbe0', '#f2d24b', '#e8952e', '#22352a'] } },
    { id: 'danse', nom: 'Shiva, seigneur de la danse', court: 'Le seigneur de la danse', qui: 'Des fondeurs du pays tamoul', ou: 'Inde', quand: 'les années 1000', quoi: 'un bronze de 1 m 13 de haut', niv: 5, ton: '#5d7567', img: V + 'danse.webp', L: 1100, H: 1155, mur: [30, 40, 970, 1140], sacre: true,
      credit: { par: 'Cleveland Museum of Art, fonds J. H. Wade, 1930.331', lic: 'domaine public (CC0)', page: CLE + '1930.331' },
      details: [[238, 365, 55], [826, 400, 62], [400, 975, 72], [325, 745, 90]],
      lignes: [{ p: rond(500, 555, 408, 435, 119, 421, 28) }, { p: [[497, 330], [500, 470], [495, 620], [455, 760], [470, 870], [490, 955]] }, { p: [[620, 590], [500, 590], [410, 655], [340, 735], [290, 760]] }, { p: [[215, 400], [310, 480], [440, 430], [560, 420], [690, 500], [820, 410]] }],
      agir: { sorte: 'tour', vues: [{ img: V + 'danse.webp', L: 1100, H: 1155 }, { img: V + 'danse-2.webp', L: 1000, H: 1096 }, { img: V + 'danse-3.webp', L: 1000, H: 1155 }], touche: { vue: 0, bon: [490, 955, 75], fil: [495, 170, 975] } }, comparer: { avec: 'samothrace' }, refaire: { papier: true, encres: ['#4c6358', '#8fa596', '#d98a3a', '#b8433a', '#e6cf8a', '#2e2a26'] } },
    { id: 'poteau', nom: 'Le poteau du palais', qui: 'Olowe d’Ise', ou: 'Nigeria', quand: 'entre 1910 et 1914', quoi: 'un poteau de bois peint, haut de 1 m 52', niv: 5, ton: '#6f8f92', img: V + 'poteau.webp', L: 842, H: 2283, mur: [240, 20, 860, 880],
      credit: { par: 'Olowe d’Ise, Art Institute of Chicago', lic: 'domaine public (CC0)', page: AIC + '102611/veranda-post-opo-ogoga' },
      details: [[690, 610, 105], [650, 885, 85], [405, 1560, 105], [610, 1755, 85]],
      lignes: [{ p: [[455, 55], [450, 250], [430, 500], [420, 750], [400, 1000], [390, 1300], [400, 1600], [430, 1880]] }, { p: [[690, 640], [685, 800], [690, 960], [670, 1150], [610, 1300], [600, 1500], [605, 1780]], cadre: [200, 480, 950, 1980] }, { p: [[350, 960], [400, 1060], [490, 1045], [580, 1080]], cadre: [230, 780, 800, 1300] }],
      agir: { sorte: 'tour', vues: [{ img: V + 'poteau.webp', L: 842, H: 2283 }, { img: V + 'poteau-2.webp', L: 548, H: 2279 }, { img: V + 'poteau-3.webp', L: 548, H: 2281 }], touche: { vue: 0, bon: [455, 150, 170, 440, 560, 190], fil: [430, 45, 2000] } }, comparer: { avec: 'ife' }, refaire: { papier: true, encres: ['#6f9a9b', '#9a5a44', '#c9a27a', '#33302c', '#d9b34a', '#7a8c5a'] } },
    { id: 'proue', nom: 'La proue de la pirogue', qui: 'Un sculpteur māori', ou: 'Nouvelle-Zélande', quand: 'les années 1800', quoi: 'une sculpture de bois et de nacre, haute de 35 cm', niv: 4, ton: '#4f8f7f', img: V + 'proue.webp', L: 1000, H: 1272, mur: [130, 0, 870, 800],
      credit: { par: 'Cleveland Museum of Art, 1967.231', lic: 'domaine public (CC0)', page: CLE + '1967.231' },
      details: [[590, 325, 75], [268, 418, 55], [467, 700, 85], [450, 535, 80]],
      lignes: [{ p: [[446, 0], [447, 130], [446, 270], [448, 420], [450, 560], [452, 640]] }, { p: [[440, 285], [420, 200], [360, 140], [290, 120], [245, 160]], cadre: [170, 0, 760, 680] }, { p: [[452, 285], [480, 200], [540, 135], [610, 110], [660, 160]], cadre: [170, 0, 760, 680] }, { p: [[385, 330], [325, 420], [315, 510], [360, 590], [450, 625], [540, 590], [585, 510], [570, 420], [520, 340]], cadre: [170, 200, 740, 700] }],
      agir: { sorte: 'tour', vues: [{ img: V + 'proue.webp', L: 1000, H: 1272 }, { img: V + 'proue-2.webp', L: 1000, H: 1319 }, { img: V + 'proue-3.webp', L: 1100, H: 750 }, { img: V + 'proue-4.webp', L: 1100, H: 750 }], touche: { vue: 1, bon: [840, 1115, 95] } }, comparer: { avec: 'tunique' }, refaire: { papier: true, symetrie: true, encres: ['#2e2a26', '#6b4a32', '#3f9a84', '#7cc7c0', '#b8433a', '#c9a35c'] } },
    { id: 'tunique', nom: 'La tunique aux visages', qui: 'Des tisseurs wari', ou: 'Pérou', quand: 'entre 700 et 1100', quoi: 'une tapisserie de laine et de coton, large de 1 m 15', niv: 4, ton: '#9a3140', img: V + 'tunique.webp', L: 1500, H: 950, mur: [70, 25, 940, 915],
      credit: { par: 'Cleveland Museum of Art, don de William R. Carlisle, 1956.84', lic: 'domaine public (CC0)', page: CLE + '1956.84' },
      details: [[238, 65, 42], [155, 310, 60], [440, 82, 62], [510, 480, 75]],
      lignes: [{ p: [[140, 405], [183, 458], [226, 512]], cadre: [60, 230, 420, 690] }, { p: [[358, 628], [400, 687], [440, 745]], cadre: [280, 480, 640, 940] }, { p: [[597, 645], [640, 702], [680, 760]], cadre: [520, 480, 880, 940] }, { p: [[798, 203], [836, 257], [866, 315]], cadre: [640, 40, 1000, 500] }],
      agir: { sorte: 'rythme', trous: [{ c: [183, 568, 270, 680], bon: [314, 690, 398, 798], non: [312, 803, 392, 908] }, { c: [557, 370, 638, 475], bon: [172, 687, 262, 795], non: [92, 686, 172, 788] }, { c: [764, 490, 840, 590], bon: [765, 712, 835, 820], non: [836, 718, 898, 822] }] }, comparer: { avec: 'ndebele' }, refaire: { tissage: true, papier: true, encres: ['#8f1f35', '#b8924e', '#4f7480', '#d98a95', '#3a2020', '#efe2c4'] } },
    { id: 'fete', nom: 'La rivière en fête', qui: 'Zhang Zeduan', ou: 'Chine', quand: 'vers 1100', quoi: 'un rouleau de soie de 25 cm de haut et 5 m de long ; en voici un morceau', niv: 5, ton: '#8a6f42', img: F + 'pont.webp', L: 1280, H: 500, mur: [380, 0, 1000, 500],
      credit: { par: 'Zhang Zeduan', lic: 'domaine public', page: C + 'Along_the_River_During_the_Qingming_Festival_(detail_of_original).jpg' },
      details: [[805, 275, 42], [158, 196, 38], [260, 435, 45], [420, 385, 55]], loupe: 1.5,
      lignes: [{ p: [[508, 262], [530, 215], [560, 175], [600, 130], [650, 98], [700, 82], [740, 82], [785, 100], [815, 120]], cadre: [440, 0, 1000, 330] }, { p: [[690, 205], [760, 218], [850, 195], [910, 160], [950, 125]], cadre: [600, 20, 1000, 300] }, { p: [[715, 212], [765, 180], [830, 140], [890, 105], [940, 90]], cadre: [600, 20, 1000, 300] }],
      agir: { sorte: 'cadre', missions: [{ dans: [[560, 175], [700, 82], [815, 120]], dehors: [[260, 435], [80, 300]] }, { dans: [[805, 275]], dehors: [[720, 190], [560, 175], [420, 385]], petit: 260 }, { dans: [[260, 435], [325, 350]], dehors: [[560, 175], [40, 300]], petit: 330 }] }, comparer: { avec: 'rue' }, refaire: { encres: ['#3a2f22', '#7a6242', '#b8965a', '#a5553a', '#5f7f7a', '#e6d5ae'] } },
    { id: 'gard', nom: 'Le pont du Gard', qui: 'Des bâtisseurs romains', ou: 'France', quand: 'les années 50', quoi: 'un pont de pierre, haut de presque 49 m', niv: 4, ton: '#a9803f', img: M + 'pontdugard.webp', L: 960, H: 386, mur: [230, 20, 810, 366],
      credit: { par: 'photo de Benh Lieu Song', lic: 'CC BY-SA 3.0', page: C + 'Pont_du_Gard_BLS.jpg' },
      details: [[455, 84, 42], [597, 160, 62], [215, 310, 75], [440, 240, 50]], loupe: 1.5,
      lignes: [{ p: [[100, 63], [300, 60], [500, 56], [700, 53], [910, 52]] }, { p: [[555, 180], [556, 150], [570, 126], [597, 114], [625, 124], [642, 148], [645, 185]], cadre: [420, 30, 780, 280] }, { p: [[597, 114], [560, 135], [540, 165], [540, 192]], cadre: [420, 30, 780, 280] }, { p: [[597, 114], [635, 132], [662, 165], [662, 200]], cadre: [420, 30, 780, 280] }],
      agir: { sorte: 'batir' }, comparer: { avec: 'zimbabwe' }, refaire: { encres: ['#a9803f', '#e0c48a', '#6f8fb0', '#4f6b3a', '#5a4632', '#c9704a'] } }
  ];
  // les images que l'on met à côté
  var AUTRES = {
    mere: { nom: 'Une mère et son enfant', qui: 'Kitagawa Utamaro, Japon', img: V + 'mere.webp', L: 620, H: 2600, credit: { par: 'Kitagawa Utamaro, Art Institute of Chicago', lic: 'domaine public (CC0)', page: AIC + '24007/mother-and-child' } },
    perle: { nom: 'La jeune fille à la perle', qui: 'Johannes Vermeer, Pays-Bas', img: F + 'perle.webp', L: 1280, H: 1184, credit: { par: 'Johannes Vermeer', lic: 'domaine public', page: C + '1665_Girl_with_a_Pearl_Earring.jpg' } },
    samothrace: { nom: 'La Victoire de Samothrace', qui: 'Grèce', img: M + 'samothrace.webp', L: 500, H: 1516, credit: { par: 'photo de Marie-Lan Nguyen', lic: 'domaine public', page: C + 'Nike_of_Samothrake_Louvre_Ma2369_n4.jpg' } },
    ife: { nom: 'Une tête d’Ifè', qui: 'Nigeria', img: M + 'ife.webp', L: 500, H: 1360, credit: { par: 'photo de Ji-Elle', lic: 'CC BY-SA 3.0', page: C + 'T%C3%AAte_Ife-Mus%C3%A9e_ethnologique_de_Berlin.jpg' } },
    ndebele: { nom: 'Un mur peint ndébélé', qui: 'Afrique du Sud', img: M + 'ndebele.webp', L: 960, H: 720, credit: { par: 'photo de Humansdorpie', lic: 'CC BY-SA 3.0', page: C + 'Ndebele-women-loopspruit.jpg' } },
    zimbabwe: { nom: 'Le mur du Grand Zimbabwe', qui: 'Zimbabwe', img: M + 'zimbabwe.webp', L: 450, H: 600, credit: { par: 'photo de Samwise Gamgee', lic: 'CC BY-SA 3.0', page: C + 'Great_Zimbabwe_Closeup.jpg' } }
  };
  function un(i) { return L.filter(function (o) { return o.id === i; })[0] || null; }
  var O = { L: L, AUTRES: AUTRES, un: un, autre: function (i) { return un(i) || AUTRES[i] || null; } };
  R.Oeuvres = O; if (typeof module === 'object' && module.exports) module.exports = O;
})(typeof window !== 'undefined' ? window : this);
