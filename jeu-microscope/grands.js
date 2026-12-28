// Le microscope magique : la troisième série, douze missions où l'on mesure, où l'on calcule et où l'on explique.
// Mêmes sortes de manches que missions.js ; verifier.js refait les calculs et relit chaque réponse.
(function (racine) {
  'use strict';
  var M = typeof module !== 'undefined' && module.exports ? require('./missions.js') : racine.Missions;
  function au(l) { return l[Math.floor(Math.random() * l.length)]; }
  function mots(texte, sujet, bon, faux, fait) { return { type: 'choix', texte: texte, sujet: sujet, bon: bon, faux: faux, fait: fait, mots: true, sansNom: true }; }
  function vue(texte, bon, faux, fait) { return { type: 'choix', texte: texte, sujet: null, bon: 'vue:' + bon, faux: faux.map(function (x) { return 'vue:' + x; }), fait: fait, muet: true, n: 4 }; }
  function trie(texte, id, mot, bon, fait) { return { type: 'tri', texte: texte, id: id, mot: mot, bon: bon, fait: fait }; }
  function gen(sorte, f) { return { gen: f, sorte: sorte }; }
  function nb(x) { return (x >= 10000 ? String(x).replace(/(\d{3})$/, '\u202f$1') : String(x)).replace('.', ','); }
  function unite(l, bon, u) { return l.filter(function (x) { return x !== bon; }).filter(function (x, i, t) { return t.indexOf(x) === i; }).slice(0, 3).map(function (x) { return nb(x) + ' ' + u; }); }

  /* 1. mesurer : le diamètre du champ, les photos agrandies, les micromètres */
  function champ() {
    var q = au([[1800, 6, 'vue:oignon'], [450, 9, 'vue:cellules'], [450, 3, 'vue:oignon'], [1800, 9, 'vue:paramecie'], [4500, 3, 'vue:daphnie']]), r = q[0] / q[1];
    return mots('La vue mesure ' + q[0] + ' µm de large. ' + q[1] + ' cellules ou habitants bout à bout la remplissent. Combien mesure chacun ?', q[2], r + ' µm', unite([q[0] * q[1], r * 10, r / 2, r * 2], r, 'µm'), 'On partage la largeur de la vue : ' + q[0] + ' ÷ ' + q[1] + ' = ' + r + ' µm. C’est ainsi que l’on mesure au microscope, sans règle.');
  }
  function photo() {   // une photo agrandie : on divise par le grossissement
    var q = au([[400, 12, 'vue:pollen', 'un grain de pollen'], [1000, 5, 'vue:levure', 'une levure'], [100, 20, 'vue:paramecie', 'une paramécie'], [500, 25, 'vue:cellules', 'une cellule de feuille']]), r = q[1] * 1000 / q[0];
    return mots('Sur une photo grossie ' + q[0] + ' fois, ' + q[3] + ' mesure ' + q[1] + ' mm. Combien mesure-t-' + (q[3].indexOf('une') === 0 ? 'elle' : 'il') + ' en vrai ?', q[2], r + ' µm', unite([r * 10, r / 10, r * 100], r, 'µm'), q[1] + ' mm, c’est ' + nb(q[1] * 1000) + ' µm. On divise par ' + q[0] + ' : ' + r + ' µm.');
  }
  function conversion() {
    var q = au([['0,05', 50], ['0,2', 200], ['0,007', 7], ['1,5', 1500]]);
    return mots('Convertis ' + q[0] + ' mm en micromètres.', 'loupe', q[1] + ' µm', unite([q[1] * 10, q[1] / 10, q[1] * 100], q[1], 'µm'), '1 mm = 1000 µm. Donc ' + q[0] + ' × 1000 = ' + q[1] + ' µm.');
  }

  /* 5. la division */
  function doubles() { var n = au([3, 4, 5, 6]), r = Math.pow(2, n); return mots('Une cellule se divise en deux, puis chaque nouvelle cellule aussi, et ainsi de suite. Combien de cellules après ' + n + ' divisions ?', 'vue:mitose4', String(r), [n * 2, r * 2, r / 2, r - 2].filter(function (x, i, t) { return x !== r && t.indexOf(x) === i; }).slice(0, 3).map(String), 'On double à chaque fois : ' + Array.apply(null, Array(n)).map(function () { return 2; }).join(' × ') + ' = ' + r + '.'); }
  /* 6. les bactéries doublent toutes les 20 minutes */
  function colonie() { var h = au([1, 2]), n = au([1, 10]), r = n * Math.pow(8, h); return mots('Au chaud, des bactéries doublent toutes les 20 minutes. Au départ, il y en a ' + n + '. Combien après ' + h + (h > 1 ? ' heures' : ' heure') + ' ?', 'vue:yaourt', String(r), [n * 2 * h, n * 3 * h, n * 8 * h * 2, n * 20 * h].filter(function (x, i, t) { return x !== r && t.indexOf(x) === i; }).slice(0, 3).map(String), h + (h > 1 ? ' heures' : ' heure') + ', c’est ' + 3 * h + ' fois 20 minutes : on double ' + 3 * h + ' fois. Il y en a ' + r + ' !'); }
  /* 7. l'ADN : A avec T, C avec G */
  var FACE = { A: 'T', T: 'A', C: 'G', G: 'C' };
  function face(s) { return s.split('').map(function (x) { return FACE[x]; }).join(''); }
  function brin() {
    var s = au(['ATCG', 'GATC', 'CCAT', 'TACG', 'GGTA', 'AACT', 'TGCA']), r = face(s), env = r.split('').reverse().join(''), f = [s, env, s.split('').reverse().join(''), r.slice(1) + r[0], r[1] + r[0] + r.slice(2)];
    return mots('Dans l’ADN, A se met en face de T, et C en face de G. Quel morceau va en face de ' + s + ' ?', 'vue:adn', r, f.filter(function (x, i) { return x !== r && f.indexOf(x) === i; }).slice(0, 3), 'Lettre par lettre : ' + s.split('').map(function (x) { return x + ' avec ' + FACE[x]; }).join(', ') + '. On obtient ' + r + '.');
  }

  /* 9. du visible au nanomètre */
  var QUOI = 'Quel instrument faut-il pour voir…', LEG = { 'vue:adn': 'Largeur de l’ADN : 2 nm', 'vue:virus': 'Virus de la grippe : 100 nm', 'vue:bacterie': 'Bactérie : 2 µm', 'vue:sang': 'Globule rouge : 7 µm', 'vue:pollen': 'Grain de pollen : 30 µm', 'vue:paramecie': 'Paramécie : 200 µm', coccinelle: 'Coccinelle : 7 mm' }, RANG = Object.keys(LEG);
  function rang() { var l = M.tire(RANG.slice(2), 2).concat(['vue:virus', au(['vue:adn', 'vue:bacterie'])]).filter(function (x, i, t) { return t.indexOf(x) === i; }).sort(function (a, b) { return RANG.indexOf(a) - RANG.indexOf(b); }), g = {}; l.forEach(function (x) { g[x] = LEG[x]; }); return { type: 'ordre', texte: 'Range du plus petit au plus grand. 1 µm = 1000 nanomètres (nm).', suite: l, legendes: g, fait: 'D’abord les nanomètres (nm), puis les micromètres (µm), puis les millimètres (mm). À chaque unité, c’est 1000 fois plus grand.' }; }

  /* les nombres à virgule : l'échelle jusqu'au millième de millimètre, puis les calculs */
  function place(id, texte, taille, fait) { return { type: 'echelle', texte: texte + ' Entre quelles graduations ?', id: id, taille: taille, fait: fait }; }
  var MESURE = { yaourt: ['bactérie du yaourt', '2 millièmes de mm'], levure: ['levure', '5 millièmes de mm'], cellules: ['cellule de feuille', '0,05 mm'], paramecie: ['paramécie', '0,2 mm'], daphnie: ['daphnie', '2 mm'], coccinelle: ['coccinelle', '7 mm'], pomme: ['pomme', '8 cm'] };
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function carteDe(x) { return x === 'pomme' || x === 'coccinelle' ? x : 'vue:' + x; }
  function rangMm() {
    var l = ['yaourt', 'levure', 'cellules', 'paramecie', 'daphnie', 'coccinelle', 'pomme'], s;
    do { s = M.tire(l, 4).sort(function (a, b) { return M.TAILLES[a] - M.TAILLES[b]; }); } while (s.indexOf('yaourt') < 0 && s.indexOf('levure') < 0 || s.indexOf('daphnie') >= 0 && s.indexOf('coccinelle') >= 0);
    var leg = {}; s.forEach(function (x) { leg[carteDe(x)] = maj(MESURE[x][0]) + ' : ' + MESURE[x][1]; });
    return { type: 'ordre', texte: 'Range du plus petit au plus grand.', suite: s.map(carteDe), legendes: leg, fait: maj(s.map(function (x) { return MESURE[x][0] + ' : ' + MESURE[x][1]; }).join(' ; ')) + '.' };
  }

  function plante(id, mot, fait) { return trie('Quelle sorte de cellule est-ce ?', id, mot, 'plante', fait); }
  function animal(id, mot, fait) { return trie('Quelle sorte de cellule est-ce ?', id, mot, 'animal', fait); }

  M[9] = [
    { id: 'mesurer', titre: 'Mesurer sans règle', icone: 'microscope', but: 5, bilan: '1 mm = 1000 µm. Quand on connaît la largeur de la vue, on peut mesurer tout ce qu’elle montre.',
      manches: function () { return [gen('champ', champ), gen('photo', photo), gen('conversion', conversion), gen('champ', champ), gen('photo', photo),
        mots('À × 4, la vue mesure 4500 µm de large. On passe à × 40. Combien mesure-t-elle alors ?', 'microscope', '450 µm', ['45 000 µm', '4500 µm', '180 µm'], '40, c’est 10 fois 4. On grossit 10 fois plus, donc on voit une zone 10 fois plus petite : 450 µm.'),
        mots('Oculaire × 10 et objectif × 100 : combien de fois l’image est-elle grossie ?', 'microscope', '1000 fois', ['110 fois', '100 fois', '10 000 fois'], '10 × 100 = 1000. Avec la lumière, on ne grossit guère davantage : au-delà, l’image devient floue.')]; } },
    { id: 'echelle', titre: 'L’échelle des tailles', icone: 'ballon', but: 7, bilan: 'Du mètre au millième de millimètre, il y a six marches. À chaque marche, tout est dix fois plus petit.',
      manches: function () { return [
        place('chat', 'Un chat mesure 50 cm.', 5e5, '50 cm, c’est plus que 10 cm et moins que 1 m.'), place('pomme', 'Une pomme mesure 8 cm.', 8e4, '8 cm, c’est plus que 1 cm et moins que 10 cm.'), place('fraise', 'Une fraise mesure 3 cm.', 3e4, '3 cm, c’est plus que 1 cm et moins que 10 cm.'), place('coccinelle', 'Une coccinelle mesure 7 mm.', 7000, '7 mm, c’est plus que 1 mm et moins que 1 cm, car 1 cm = 10 mm.'), place('vue:daphnie', 'Une daphnie mesure 2 mm.', 2000, '2 mm, c’est plus que 1 mm et moins que 1 cm.'),
        place('vue:sel', 'Un grain de sel mesure 0,3 mm.', 300, '0,3 mm, c’est trois dixièmes de millimètre : plus que 0,1 mm et moins que 1 mm.'), place('vue:paramecie', 'Une paramécie mesure 0,2 mm.', 200, '0,2 mm, c’est deux dixièmes de millimètre : plus que 0,1 mm et moins que 1 mm.'), place('vue:cellules', 'Une cellule de feuille mesure 50 millièmes de millimètre.', 50, '50 millièmes de millimètre, c’est 0,05 mm : plus que 0,01 mm et moins que 0,1 mm.'), place('vue:pollen', 'Un grain de pollen mesure 30 millièmes de millimètre.', 30, '30 millièmes de millimètre, c’est 0,03 mm : plus que 0,01 mm et moins que 0,1 mm.'),
        place('vue:levure', 'Une levure mesure 5 millièmes de millimètre.', 5, '5 millièmes de millimètre, c’est 0,005 mm : plus que 0,001 mm et moins que 0,01 mm.'), place('vue:yaourt', 'Une bactérie du yaourt mesure 2 millièmes de millimètre.', 2, '2 millièmes de millimètre, c’est 0,002 mm : plus que 0,001 mm et moins que 0,01 mm.')]; } },
    { id: 'calculs', titre: 'Millièmes de millimètre', icone: 'vue:levure', but: 6, bilan: '1 mètre = 1000 millimètres. 1 millimètre = 1000 micromètres. Le micromètre est la règle du microscope.',
      manches: function () { return [
        mots('Dans 1 mm, combien y a-t-il de millièmes de millimètre ?', 'vue:levure', '1000', ['10', '100', '10 000'], '1 mm = 1000 millièmes de millimètre. Les savants disent : 1000 micromètres.'),
        mots('Dans 1 mètre, combien y a-t-il de millimètres ?', 'chat', '1000', ['10', '100', '10 000'], '1 m = 100 cm, et 1 cm = 10 mm. Donc 1 m = 1000 mm.'),
        mots('10 paramécies de 0,2 mm se suivent à la queue leu leu. Quelle longueur ?', 'vue:paramecie', '2 mm', ['2 cm', '12 mm', '0,02 mm'], '10 fois 2 dixièmes de millimètre, cela fait 20 dixièmes : 2 mm.'),
        mots('20 cellules de 50 millièmes de mm sont côte à côte. Quelle longueur ?', 'vue:cellules', '1 mm', ['1 cm', '10 cm', '0,1 mm'], '20 × 50 = 1000. Et 1000 millièmes de millimètre font 1 mm.'),
        mots('Une bactérie mesure 2 millièmes de mm. Combien en faut-il, bout à bout, pour faire 1 mm ?', 'vue:yaourt', '500', ['50', '200', '2000'], '500 × 2 = 1000 millièmes de millimètre, donc 1 mm.'),
        gen('rangMm', rangMm), gen('rangMm', rangMm), gen('rangMm', rangMm)]; } },
    { id: 'deuxmondes', titre: 'Plante ou animal ?', icone: 'vue:animale', but: 7, bilan: 'Les deux ont une membrane et un noyau. Seules les cellules de plantes ont une paroi et, souvent, des chloroplastes.',
      bacs: [{ id: 'plante', nom: 'Cellules de plante', icone: 'vue:plantecellule' }, { id: 'animal', nom: 'Cellules animales', icone: 'vue:animale' }],
      manches: function () { return [
        plante('vue:oignon', 'Des briques avec une paroi épaisse', 'La paroi rigide entoure les cellules de plantes, même quand elles n’ont pas de chloroplastes.'), plante('vue:elodee', 'Des cellules pleines de grains verts', 'Les chloroplastes ne se trouvent que chez les plantes et les algues.'), plante('vue:cellules', 'Des cellules serrées par leurs parois', 'La paroi donne une forme bien nette aux cellules de plantes.'), plante('vue:stomate', 'Une petite bouche entre deux cellules vertes', 'C’est un stomate : par ces ouvertures, la feuille échange des gaz avec l’air.'),
        animal('vue:joue', 'Des cellules souples, sans paroi', 'Ce sont des cellules de l’intérieur de la joue. Une simple membrane, très fine, les entoure.'), animal('vue:sang', 'Des disques rouges, sans paroi', 'Ce sont des globules rouges. Ils se plient pour passer dans les plus petits vaisseaux.'), animal('vue:neurone', 'Une cellule avec de longs bras', 'C’est un neurone. Sans paroi rigide, une cellule peut prendre toutes sortes de formes.'), animal('vue:muscle', 'De longues fibres rayées', 'Ce sont des fibres de muscle. Elles peuvent se raccourcir : une paroi rigide les en empêcherait.')]; } },
    { id: 'sang', titre: 'Une goutte de sang', icone: 'vue:sang', but: 6, bilan: 'Globules rouges : l’oxygène. Globules blancs : la défense. Plaquettes : les réparations. Et le plasma transporte le tout.',
      manches: function () { return [
        vue('Laquelle de ces vues montre du sang ?', 'sang', ['joue', 'levure', 'muscle'], 'Les disques rouges sont des globules rouges. La grosse cellule pâle est un globule blanc.'),
        mots('Que transportent surtout les globules rouges ?', 'vue:sang', 'L’oxygène', ['Les microbes', 'La lumière', 'Les os'], 'Ils prennent l’oxygène dans les poumons et le portent à toutes les cellules du corps.'),
        mots('Que fait ce globule blanc ?', 'vue:blanc', 'Il avale des bactéries', ['Il fabrique des bulles d’air', 'Il pond des œufs', 'Il se nourrit de globules rouges'], 'Il s’étire autour des bactéries, les avale et les digère. C’est un défenseur du corps.'),
        mots('Tu t’es égratigné le genou. Qui bouche le petit trou ?', 'vue:sang', 'Les plaquettes', ['Les neurones', 'Les globules rouges tout seuls', 'Les chloroplastes'], 'Les plaquettes se collent les unes aux autres. Avec des filaments, elles forment un bouchon, qui sèche et devient une croûte.'),
        mots('Pourquoi le sang est-il rouge ?', 'vue:sang', 'À cause de l’hémoglobine', ['À cause des fruits rouges', 'À cause de la chaleur du corps', 'À cause des plaquettes'], 'L’hémoglobine contient du fer. C’est elle qui accroche l’oxygène dans les globules rouges.'),
        mots('Un globule rouge vit environ 120 jours. Que se passe-t-il ensuite ?', 'vue:sang', 'Le corps le remplace', ['Il devient un globule blanc', 'On a un globule de moins pour toujours', 'Il se change en os'], 'La moelle, à l’intérieur des os, en fabrique environ deux millions chaque seconde !'),
        mots('Le globule rouge mesure 7 µm. Combien en faut-il, côte à côte, pour faire 7 mm ?', 'vue:sang', '1000', ['7', '100', '49'], '7 mm = 7000 µm, et 7000 ÷ 7 = 1000.')]; } },
    { id: 'metiers', titre: 'À chaque cellule son métier', icone: 'vue:neurone', but: 5, bilan: 'La forme d’une cellule est adaptée à son travail : longs bras pour le message, fibres pour la force.',
      manches: function () { return [
        vue('Laquelle de ces cellules transmet des messages dans le corps ?', 'neurone', ['sang', 'muscle', 'stomate'], 'Le neurone a de longs prolongements : les messages électriques y circulent, parfois à plus de 300 km/h.'),
        vue('Lesquelles se raccourcissent pour te faire bouger ?', 'muscle', ['neurone', 'joue', 'sang'], 'Les fibres du muscle se raccourcissent toutes ensemble et tirent sur les os.'),
        vue('Par où une feuille échange-t-elle des gaz avec l’air ?', 'stomate', ['adn', 'muscle', 'oignon'], 'Les stomates sont de petites bouches. La plante les ouvre et les ferme.'),
        mots('Le plus long neurone va du bas du dos jusqu’au pied. Quelle est sa longueur chez un adulte ?', 'vue:neurone', 'Environ 1 mètre', ['Environ 1 millimètre', 'Environ 1 micromètre', 'Environ 10 mètres'], 'Une seule cellule d’un mètre ! Mais elle est si fine qu’il faut un microscope pour la voir.'),
        mots('Comment appelle-t-on des cellules semblables qui travaillent ensemble ?', 'vue:muscle', 'Un tissu', ['Un cristal', 'Un virus', 'Un atome'], 'Des cellules forment un tissu, plusieurs tissus forment un organe, comme le cœur ou la peau.'),
        mots('De quoi est fait un organe, comme le cœur ou l’estomac ?', 'vue:animale', 'De tissus, faits de cellules', ['De cellules, faites d’organes', 'De tissus, faits d’organes', 'D’un seul grand noyau'], 'Du plus petit au plus grand : la cellule, le tissu, l’organe, puis le corps entier.')]; } },
    { id: 'division', titre: 'Une cellule, puis deux', icone: 'vue:mitose3', but: 5, bilan: 'Avant de se partager, la cellule copie ses chromosomes : chacune des deux nouvelles en reçoit un lot complet.',
      manches: function () { return [
        { type: 'ordre', texte: 'Une cellule se divise. Remets les quatre images dans l’ordre.', suite: ['vue:mitose1', 'vue:mitose2', 'vue:mitose3', 'vue:mitose4'], legendes: { 'vue:mitose1': 'Les chromosomes apparaissent', 'vue:mitose2': 'Ils s’alignent au milieu', 'vue:mitose3': 'Ils sont tirés de chaque côté', 'vue:mitose4': 'Il y a deux cellules' }, fait: 'Cette division s’appelle la mitose. Dans ton corps, des millions de cellules se divisent chaque seconde.' },
        gen('doubles', doubles), gen('doubles', doubles),
        mots('Pourquoi la cellule copie-t-elle ses chromosomes avant de se diviser ?', 'vue:mitose2', 'Pour que chaque cellule ait un lot complet', ['Pour devenir plus lourde', 'Pour changer de couleur', 'Pour ne garder que les plus beaux'], 'Les chromosomes portent le plan de l’être vivant. Il en faut un exemplaire entier dans chaque cellule.'),
        mots('Ton corps grandit. Que font surtout tes cellules ?', 'vue:mitose4', 'Elles deviennent plus nombreuses', ['Elles deviennent géantes', 'Elles s’écartent les unes des autres'], 'Les cellules d’un éléphant ont à peu près la même taille que celles d’une souris : il en a seulement beaucoup plus.'),
        mots('Quand tu te coupes le doigt, comment la peau se referme-t-elle ?', 'vue:joue', 'Des cellules se divisent et comblent la coupure', ['La peau s’étire comme un élastique', 'Le pansement devient de la peau'], 'De nouvelles cellules naissent au bord de la coupure, jusqu’à la recouvrir.')]; } },
    { id: 'microbes', titre: 'Bactéries et virus', icone: 'vue:virus', but: 6, bilan: 'La bactérie est une cellule sans noyau. Le virus n’est pas une cellule : il a besoin d’une cellule pour se multiplier.',
      manches: function () { return [
        mots('Que manque-t-il à cette bactérie, par rapport à tes cellules ?', 'vue:bacterie', 'Un noyau', ['Une membrane', 'De l’ADN', 'De l’eau'], 'Son ADN, en violet, flotte librement. Tes cellules, elles, l’enferment dans un noyau.'),
        mots('Un virus peut-il se multiplier tout seul ?', 'vue:virus', 'Non, il lui faut une cellule', ['Oui, dans un verre d’eau', 'Oui, sur une table propre'], 'Le virus entre dans une cellule et l’oblige à fabriquer des copies de lui-même.'),
        mots('Un rhume est causé par un virus. Est-ce qu’un antibiotique le soigne ?', 'vue:virus', 'Non, il n’agit que sur les bactéries', ['Oui, toujours', 'Oui, si on en prend beaucoup'], 'Les antibiotiques visent les bactéries. Pris pour rien, ils aident même certaines bactéries à résister.'),
        gen('colonie', colonie), gen('colonie', colonie),
        mots('À quoi sert un vaccin ?', 'vue:blanc', 'À entraîner les défenses du corps', ['À tuer toutes les bactéries', 'À nettoyer le sang', 'À grandir plus vite'], 'Il montre un microbe sans danger, ou un morceau, aux globules blancs. Ils le reconnaîtront s’il arrive pour de vrai.'),
        mots('Pourquoi se laver les mains avec du savon, et pas seulement à l’eau ?', 'eau', 'Le savon décolle la graisse et les microbes', ['Le savon rend les microbes gentils', 'L’eau seule fait naître des microbes', 'Le savon rend la peau étanche'], 'Le savon détache la graisse où les microbes s’accrochent, et abîme l’enveloppe de nombreux virus. L’eau emporte le tout.')]; } },
    { id: 'adn', titre: 'Le code de la vie', icone: 'vue:adn', but: 5, bilan: 'L’ADN est un long message écrit avec quatre lettres : A, T, C et G. A va avec T, et C avec G.',
      manches: function () { return [gen('brin', brin), gen('brin', brin), gen('brin', brin),
        mots('Où se trouve l’ADN dans une cellule animale ?', 'vue:animale', 'Surtout dans le noyau', ['Seulement autour de la cellule', 'Nulle part', 'Dans une paroi'], 'Presque tout l’ADN est rangé dans le noyau, enroulé en chromosomes.'),
        mots('Déroulé, l’ADN d’une seule de tes cellules mesurerait…', 'vue:adn', 'Environ 2 mètres', ['Environ 2 micromètres', 'Environ 2 millimètres', 'Environ 2 kilomètres'], '2 mètres de fil dans un noyau d’environ 6 µm : il est très, très bien enroulé !'),
        mots('D’où vient l’ADN d’un enfant ?', 'vue:adn', 'Une moitié de chacun de ses deux parents de naissance', ['Du lait qu’il a bu', 'Tout d’un seul parent', 'Des livres qu’il a lus'], 'Le mélange est différent à chaque naissance : c’est pourquoi frères et sœurs se ressemblent sans être pareils.'),
        mots('Dans un morceau d’ADN, on compte 30 % de lettres A. Combien de lettres T ?', 'vue:adn', '30 %', ['70 %', '20 %', '15 %'], 'Chaque A est en face d’un T : il y en a donc autant. Il reste 40 % pour C et G, soit 20 % chacun.')]; } },
    { id: 'feuille', titre: 'L’usine verte', icone: 'vue:stomate', but: 5, bilan: 'Lumière, eau et dioxyde de carbone : avec cela, la plante fabrique son sucre et rejette de l’oxygène.',
      manches: function () { return [
        mots('Avec la lumière, l’eau et le dioxyde de carbone de l’air, que fabrique la feuille ?', 'feuille', 'Du sucre et de l’oxygène', ['Du sel et de l’eau', 'De la terre', 'Du fer et du verre'], 'C’est la photosynthèse. Le sucre nourrit la plante. L’oxygène part dans l’air, et nous le respirons.'),
        mots('Dans quelle partie de la cellule se fait la photosynthèse ?', 'vue:cellules', 'Dans les chloroplastes', ['Dans le noyau', 'Dans la paroi', 'Dans la vacuole'], 'La chlorophylle des chloroplastes capte la lumière. Elle renvoie surtout le vert : voilà pourquoi la feuille est verte.'),
        mots('Il fait très chaud et la terre est sèche. Que fait la plante avec ses stomates ?', 'vue:stomate', 'Elle les ferme pour garder son eau', ['Elle les ouvre en grand', 'Elle les laisse tomber', 'Elle les change en racines'], 'L’eau s’échappe par les stomates. Fermés, ils la retiennent, mais la plante fabrique alors moins de sucre.'),
        mots('Une salade toute molle est plongée dans l’eau froide. Pourquoi redevient-elle croquante ?', 'vue:plantecellule', 'L’eau entre dans les vacuoles et les gonfle', ['Le froid colle les feuilles', 'De nouvelles feuilles poussent', 'L’eau dissout les parois'], 'Les vacuoles pleines appuient sur les parois : les cellules redeviennent fermes, comme des ballons bien gonflés.'),
        mots('Les racines sont sous la terre. Ont-elles besoin de chloroplastes ?', 'graine', 'Non, il n’y a pas de lumière', ['Oui, pour voir clair', 'Oui, pour boire'], 'Sans lumière, un chloroplaste ne sert à rien. Les racines vivent du sucre envoyé par les feuilles.'),
        mots('La nuit, sans lumière, que fait la plante ?', 'feuille', 'Elle respire, comme nous', ['Elle ne vit plus', 'Elle fabrique deux fois plus de sucre'], 'La plante respire jour et nuit. Mais la photosynthèse, elle, s’arrête dans le noir.')]; } },
    { id: 'nano', titre: 'Encore plus petit', icone: 'vue:bacterie', but: 6, bilan: 'Le microscope à lumière s’arrête vers 0,2 µm. Plus petit, il faut un microscope électronique.',
      bacs: [{ id: 'oeil', nom: 'L’œil seul', icone: 'oeil' }, { id: 'optique', nom: 'Le microscope à lumière', icone: 'microscope' }, { id: 'electronique', nom: 'Le microscope électronique', icone: 'vue:virus' }],
      manches: function () { return [
        trie(QUOI, 'coccinelle', 'une coccinelle (7 mm)', 'oeil', '7 mm, c’est bien plus que 0,1 mm : l’œil suffit.'), trie(QUOI, 'vue:daphnie', 'une daphnie (2 mm)', 'oeil', '2 mm : on la voit nager à l’œil nu, comme un point qui saute.'),
        trie(QUOI, 'vue:sang', 'un globule rouge (7 µm)', 'optique', '7 µm, c’est plus que 0,2 µm : la lumière suffit, avec de bonnes lentilles.'), trie(QUOI, 'vue:bacterie', 'une bactérie (2 µm)', 'optique', '2 µm : le microscope à lumière la montre, toute petite.'), trie(QUOI, 'vue:pollen', 'un grain de pollen (30 µm)', 'optique', '30 µm : le microscope à lumière le montre très bien.'),
        trie(QUOI, 'vue:virus', 'un virus de la grippe (0,1 µm)', 'electronique', '0,1 µm, c’est moins que 0,2 µm. Il faut remplacer la lumière par des électrons.'), trie(QUOI, 'vue:adn', 'un fil d’ADN (0,002 µm de large)', 'electronique', 'Le fil d’ADN est 50 fois plus fin qu’un virus de la grippe : il faut des électrons.'), trie(QUOI, 'vue:animale', 'la membrane d’une cellule (0,007 µm d’épaisseur)', 'electronique', 'La cellule se voit à la lumière, mais pas l’épaisseur de sa membrane.'),
        gen('rang', rang), gen('rang', rang)]; } },
    { id: 'enquete', titre: 'Penser comme un savant', icone: 'loupe', but: 5, bilan: 'Une question, une hypothèse, une expérience où l’on ne change qu’une chose, puis une conclusion : voilà la science.',
      manches: function () { return [
        mots('« La levure travaille-t-elle mieux au chaud ? » Tu prépares deux pots de pâte. Que changes-tu entre les deux ?', 'levain', 'Seulement la température', ['La température et la farine', 'Tout ce que je peux', 'Rien du tout'], 'Si l’on change deux choses à la fois, on ne sait pas laquelle a compté.'),
        mots('Un pot de pâte avec levure, un autre sans levure. À quoi sert celui sans levure ?', 'levain', 'À comparer : c’est le témoin', ['À rien, on s’est trompé', 'À faire plus de pain', 'À nourrir l’autre pot'], 'Le témoin montre ce qui se passe sans la levure. Sans lui, on ne peut rien prouver.'),
        mots('Pot tiède : la pâte double. Pot au froid : elle ne bouge presque pas. Que peut-on conclure ?', 'levain', 'La levure travaille mieux au tiède', ['La levure est morte dans les deux pots', 'Le froid fabrique de la levure', 'La farine n’aime pas la levure'], 'On conclut seulement ce que l’expérience montre. Pour être sûr, on la refait plusieurs fois.'),
        mots('Sur la lame, tu vois un rond parfait au bord noir et épais, sans rien dedans. Qu’est-ce que c’est ?', 'lamelle', 'Une bulle d’air', ['Un œuf de paramécie', 'Une cellule géante', 'Un noyau'], 'C’est le piège classique ! Une bulle a un bord noir très net, et rien à l’intérieur.'),
        mots('Pourquoi ajoute-t-on parfois une goutte de colorant sur les cellules ?', 'vue:joue', 'Pour mieux voir le noyau', ['Pour les faire grossir', 'Pour les réchauffer', 'Pour les nourrir'], 'Les cellules sont presque transparentes. Le colorant se fixe surtout sur le noyau, qui devient bien visible.'),
        vue('On a trouvé un échantillon : pas de noyau, de l’ADN qui flotte et des fouets pour nager. Lequel est-ce ?', 'bacterie', ['animale', 'virus', 'cellules'], 'Pas de noyau, mais de l’ADN : c’est une bactérie. Ses fouets s’appellent des flagelles.')]; } }
  ];
  if (typeof module !== 'undefined' && module.exports) module.exports = M;
})(typeof window !== 'undefined' ? window : this);
