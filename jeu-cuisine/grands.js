// Les petits chefs du monde : la troisième série. Tiers, une fois et demie, poids, litres, prix, horaires, chimie, froid.
// « var » : plusieurs versions d'une manche, le jeu en tire une à chaque partie. « calc » : la valeur juste, recalculée par verifier.js.
(function (racine) {
  'use strict';
  var D = typeof module !== 'undefined' && module.exports ? require('./donnees.js') : racine.Donnees;
  function ajoute(vers, quoi) { Object.keys(quoi).forEach(function (k) { vers[k] = quoi[k]; }); }

  // loin : ces pays ne servent qu'aux cartes qui les demandent
  ajoute(D.PAYS, {
    espagne: { nom: 'Espagne', le: 'l’Espagne', loin: true, lon: -4, lat: 40, vers: [-1, -0.6], ou: 'L’Espagne est au sud-ouest de l’Europe, juste en dessous de la France.' },
    grece: { nom: 'Grèce', le: 'la Grèce', loin: true, lon: 22, lat: 39.4, vers: [0.7, -1], ou: 'La Grèce est au sud-est de l’Europe, entourée d’îles, dans la mer Méditerranée.' },
    ethiopie: { nom: 'Éthiopie', le: 'l’Éthiopie', loin: true, lon: 39.5, lat: 8.5, vers: [0.9, 0.7], ou: 'L’Éthiopie est à l’est de l’Afrique, sur de hauts plateaux, un peu au-dessus de l’équateur.' },
    perou: { nom: 'Pérou', le: 'le Pérou', loin: true, lon: -75, lat: -9.5, vers: [-1, 0.4], ou: 'Le Pérou est à l’ouest de l’Amérique du Sud, entre l’océan Pacifique et les Andes.' },
    canada: { nom: 'Canada', le: 'le Canada', loin: true, lon: -105, lat: 57, vers: [-0.5, -0.6], ou: 'Le Canada occupe tout le nord de l’Amérique du Nord.' },
    thailande: { nom: 'Thaïlande', le: 'la Thaïlande', loin: true, lon: 101.5, lat: 15.8, vers: [-0.5, 1], ou: 'La Thaïlande est en Asie du Sud-Est, entre l’Inde et le Vietnam.' }
  });
  ajoute(D.PLATS, {
    paella: { nom: 'La paella', pays: 'espagne', desc: 'Du riz doré au safran, cuit dans une grande poêle plate avec des légumes, de la viande ou des fruits de mer.', fait: 'La paella vient de la région de Valence, où l’on cultive le riz. Son nom est celui de la poêle !' },
    moussaka: { nom: 'La moussaka', pays: 'grece', desc: 'Des couches d’aubergines et de viande hachée, sous une crème dorée au four.', fait: 'En Grèce, la moussaka se prépare en étages, un peu comme des lasagnes sans pâtes.' },
    injera: { nom: 'L’injera', pays: 'ethiopie', desc: 'Une grande crêpe souple, un peu acide, sur laquelle on pose les plats.', fait: 'En Éthiopie, l’injera sert à la fois d’assiette et de cuillère ! Elle est faite avec une petite céréale, le teff.' },
    ceviche: { nom: 'Le ceviche', pays: 'perou', desc: 'Du poisson cru mariné dans du jus de citron vert, avec de l’oignon et du piment.', fait: 'Au Pérou, l’acidité du citron vert change la couleur du poisson, comme s’il était cuit, mais sans feu.' },
    poutine: { nom: 'La poutine', pays: 'canada', desc: 'Des frites recouvertes de fromage en grains et d’une sauce brune bien chaude.', fait: 'La poutine est née au Québec, la grande province du Canada où l’on parle français.' },
    padthai: { nom: 'Le pad thaï', pays: 'thailande', desc: 'Des nouilles de riz sautées avec des crevettes ou du tofu, de l’œuf, des cacahuètes et du citron vert.', fait: 'En Thaïlande, on cuisine souvent le pad thaï dans la rue, en quelques minutes, sur un feu très vif.' }
  });
  ajoute(D.BACS, {
    retour: { nom: 'On peut revenir en arrière', sous: 'changement d’état ou mélange' }, change: { nom: 'C’est transformé pour toujours', sous: 'on ne revient pas en arrière' },
    frigo: { nom: 'Au réfrigérateur', sous: 'environ 4 °C' }, placard: { nom: 'Au placard', sous: 'au sec' }, congel: { nom: 'Au congélateur', sous: '−18 °C' },
    moinsl: { nom: 'Moins d’un litre' }, plusl: { nom: 'Plus d’un litre' }
  });

  function t(txt, img, bac, fait) { return { txt: txt, img: img, bac: bac, fait: fait }; }
  function q(question, choix, bon, aide, bravo, img, calc) { return { type: 'qcm', q: question, choix: choix, bon: bon, aide: aide, bravo: bravo, img: img, calc: calc }; }
  function tirer(l) { return { type: l[0].type, titre: l[0].titre, 'var': l }; }
  function peser(titre, consigne, but, aide, bravo, img) { return { type: 'mesurer', unite: 'g', titre: titre, q: consigne, but: but, aide: aide, bravo: bravo, img: img, pieces: [500, 200, 100, 50] }; }
  function verser(titre, consigne, but, aide, bravo, img) { return { type: 'mesurer', unite: 'cl', titre: titre, q: consigne, but: but, aide: aide, bravo: bravo, img: img, pieces: [50, 20, 10, 5] }; }

  D.MISSIONS[9] = [
    { id: 'tiers', titre: 'Trois fois plus, trois fois moins', icone: 'crepes', savais: 'Multiplier par 3, puis diviser par 3 : on revient au départ. Ces deux opérations se défont l’une l’autre.',
      manches: [
        { type: 'quantites', titre: 'Les crêpes', sous: 'France', plat: 'crepes', de: 2, vers: 6, lignes: [
          { q: 100, ou: [150], u: 'g', nom: 'de farine', pas: 50 }, { q: 20, ou: [30], u: 'cl', nom: 'de lait', pas: 10 }, { q: 1, ou: [2], un: 'œuf', des: 'œufs', pas: 1 }, { q: 10, ou: [20], u: 'g', nom: 'de beurre fondu', pas: 10 }] },
        { type: 'quantites', titre: 'La paella', sous: 'Espagne', plat: 'paella', de: 9, vers: 3, lignes: [
          { q: 900, ou: [600, 750], u: 'g', nom: 'de riz rond', pas: 50 }, { q: 18, ou: [12, 15], un: 'crevette', des: 'crevettes', pas: 1 }, { q: 180, ou: [150, 210], u: 'cl', nom: 'de bouillon', pas: 10 }, { q: 3, ou: [6], un: 'poivron', des: 'poivrons', pas: 1 }] }] },
    { id: 'demie', titre: 'Une fois et demie', icone: 'rizaulait', savais: 'Une fois et demie, c’est le tout plus sa moitié. Les trois quarts, c’est le tout moins son quart.',
      manches: [
        { type: 'quantites', titre: 'Le riz au lait', sous: 'pour 6 au lieu de 4', cache: true, plat: 'rizaulait', de: 4, vers: 6, lignes: [
          { q: 80, ou: [60, 100], u: 'cl', nom: 'de lait', pas: 10 }, { q: 100, ou: [200], u: 'g', nom: 'de riz', pas: 50 }, { q: 40, ou: [60, 80], u: 'g', nom: 'de sucre', pas: 10 }, { q: 2, ou: [4], un: 'cuillère de vanille', des: 'cuillères de vanille', pas: 1 }] },
        { type: 'quantites', titre: 'La soupe de potiron', sous: 'pour 6 au lieu de 8', cache: true, plat: 'bolsoupe', de: 8, vers: 6, lignes: [
          { q: 800, ou: [1200], u: 'g', nom: 'de potiron', pas: 100 }, { q: 4, ou: [8], un: 'pomme de terre', des: 'pommes de terre', pas: 1 }, { q: 40, ou: [20, 80], u: 'cl', nom: 'de lait', pas: 5 }, { q: 12, ou: [16], un: 'châtaigne', des: 'châtaignes', pas: 1 }] }] },
    { id: 'poids', titre: 'La balance à poids', icone: 'poids', savais: '1 kg = 1 000 g. Un quart de kilo pèse 250 g, un demi-kilo 500 g, trois quarts de kilo 750 g.',
      manches: [
        tirer([
          peser('La farine', 'Pose les poids qu’il faut pour peser trois quarts de kilo de farine.', 750, 'Un kilo fait 1 000 g. Partage-le en quatre parts égales, et prends-en trois.', 'Oui ! 1 000 ÷ 4 = 250, et 3 × 250 = 750 g.', 'farine'),
          peser('La farine', 'Pose les poids qu’il faut pour peser un quart de kilo de farine.', 250, 'Un kilo fait 1 000 g. Partage-le en quatre parts égales.', 'Oui ! 1 000 ÷ 4 = 250 g.', 'farine')]),
        tirer([
          peser('Le riz', 'Il y a 900 g de riz. Pèse exactement la moitié.', 450, 'La moitié de 900 : la moitié de 800, plus la moitié de 100.', 'Oui ! 400 + 50 = 450. Et 450 + 450 = 900 g.', 'riz'),
          peser('Le riz', 'Il y a 1 kg et 300 g de riz. Pèse exactement la moitié.', 650, 'La moitié de 1 000, plus la moitié de 300.', 'Oui ! 500 + 150 = 650 g.', 'riz'),
          peser('Le riz', 'Un paquet de 1 kg de riz est ouvert : on en a déjà mangé 350 g. Pèse ce qui reste.', 650, 'Un kilo fait 1 000 g. Enlève 350.', 'Oui ! 1 000 − 350 = 650 g.', 'riz')]),
        tirer([
          peser('Les carottes', 'Une carotte pèse environ 70 g. Pèse le poids de 5 carottes.', 350, 'Cinq fois 70 : pense à 5 × 7, puis ajoute le zéro.', 'Oui ! 5 × 7 = 35, donc 5 × 70 = 350 g.', 'carotte'),
          peser('Les pommes', 'Une pomme pèse environ 150 g. Pèse le poids de 6 pommes.', 900, 'Deux pommes pèsent 300 g. Et trois fois deux pommes ?', 'Oui ! 6 × 150 = 900 g.', 'pomme'),
          peser('Le fromage', 'Il faut 80 g de fromage par personne, et vous êtes 10. Pèse le fromage.', 800, 'Multiplier par 10, c’est décaler tous les chiffres d’un rang.', 'Oui ! 80 × 10 = 800 g.', 'fromage')])] },
    { id: 'litres', titre: 'Le verre doseur', icone: 'verredoseur', savais: '1 L = 10 dl = 100 cl = 1 000 ml. Une cuillère à soupe contient environ 15 ml.',
      manches: [
        tirer([
          verser('Le lait', 'Verse trois quarts de litre de lait.', 75, 'Un litre fait 100 cl. Partage-le en quatre, et prends trois parts.', 'Oui ! 100 ÷ 4 = 25, et 3 × 25 = 75 cl.', 'lait'),
          verser('Le lait', 'Verse 0,4 litre de lait.', 40, '0,4 litre, c’est quatre dixièmes de litre. Un dixième de litre fait 10 cl.', 'Oui ! 4 × 10 = 40 cl.', 'lait'),
          verser('Le lait', 'Verse 650 millilitres de lait.', 65, 'Dix millilitres font un centilitre : divise par 10.', 'Oui ! 650 ÷ 10 = 65 cl.', 'lait')]),
        tirer([
          verser('Le jus d’orange', 'Verse du jus pour 6 verres de 15 cl.', 90, 'Six fois 15 : deux verres font 30 cl. Et trois fois deux verres ?', 'Oui ! 6 × 15 = 90 cl, presque un litre.', 'verrejus'),
          verser('Le jus d’orange', 'Il y a 1 litre de jus. On en sert 3 verres de 15 cl. Verse ce qui reste.', 55, 'Calcule d’abord ce qu’on a servi, puis enlève-le de 100 cl.', 'Oui ! 3 × 15 = 45, et 100 − 45 = 55 cl.', 'verrejus'),
          verser('Le jus d’orange', 'Une orange donne 8 cl de jus. Verse le jus de 10 oranges.', 80, 'Multiplier par 10, c’est décaler les chiffres d’un rang.', 'Oui ! 8 × 10 = 80 cl.', 'verrejus')]),
        { type: 'tri', consigne: 'Plus ou moins d’un litre ? Pour comparer, mets tout dans la même unité.', bacs: ['moinsl', 'plusl'], items: [
          t('75 cl', null, 'moinsl', 'Un litre fait 100 cl : 75 cl, c’est moins.'), t('1 500 ml', null, 'plusl', 'Un litre fait 1 000 ml : 1 500 ml, c’est un litre et demi.'),
          t('5 verres de 25 cl', null, 'plusl', '5 × 25 = 125 cl : c’est plus de 100 cl.'), t('9 dl', null, 'moinsl', 'Un litre fait 10 dl : 9 dl, c’est un peu moins.'),
          t('3 verres de 30 cl', null, 'moinsl', '3 × 30 = 90 cl : c’est moins de 100 cl.'), t('120 cl', null, 'plusl', 'Un litre fait 100 cl : 120 cl, c’est plus.')], plus: [
          t('800 ml', null, 'moinsl', 'Un litre fait 1 000 ml : 800 ml, c’est moins.'), t('4 bols de 30 cl', null, 'plusl', '4 × 30 = 120 cl : c’est plus de 100 cl.'), t('12 dl', null, 'plusl', 'Un litre fait 10 dl : 12 dl, c’est plus.')] }] },
    { id: 'marche', titre: 'Au marché, les prix', icone: 'piece', savais: 'Pour trouver un prix, on cherche souvent le prix d’un seul, puis on multiplie. C’est la proportionnalité.',
      manches: [
        tirer([
          q('6 pommes coûtent 3 €. Combien coûtent 10 pommes ?', ['5 €', '7 €', '6 €'], 0, 'Cherche d’abord le prix d’une seule pomme : 3 € partagés en 6.', 'Oui ! Une pomme coûte 0,50 €, donc 10 pommes coûtent 5 €.', 'pomme', '3/6*10'),
          q('4 citrons coûtent 2 €. Combien coûtent 14 citrons ?', ['12 €', '7 €', '8 €'], 1, 'Cherche d’abord le prix d’un seul citron : 2 € partagés en 4.', 'Oui ! Un citron coûte 0,50 €, donc 14 citrons coûtent 7 €.', 'citron', '2/4*14')]),
        tirer([
          q('250 g de cerises coûtent 2 €. Combien coûte 1 kg ?', ['4 €', '6 €', '8 €'], 2, 'Combien de fois 250 g dans 1 000 g ?', 'Oui ! 4 fois 250 g font 1 kg, et 4 × 2 = 8 €.', 'cerise', '2*1000/250'),
          q('Le raisin coûte 6 € le kilo. Combien coûtent 500 g ?', ['3 €', '2 €', '12 €'], 0, '500 g, c’est quelle part d’un kilo ?', 'Oui ! 500 g, c’est un demi-kilo : la moitié de 6 €, donc 3 €.', 'raisin', '6/2'),
          q('200 g de fromage coûtent 3 €. Combien coûte 1 kg ?', ['12 €', '15 €', '6 €'], 1, 'Combien de fois 200 g dans 1 000 g ?', 'Oui ! 5 fois 200 g font 1 kg, et 5 × 3 = 15 €.', 'fromage', '3*1000/200')]),
        tirer([
          q('Une bouteille de jus remplit 5 verres. Il faut 16 verres. Combien de bouteilles faut-il acheter ?', ['3 bouteilles', '4 bouteilles', '5 bouteilles'], 1, '3 bouteilles remplissent 15 verres. Est-ce assez ?', 'Oui ! 3 bouteilles ne font que 15 verres : il en faut une quatrième, même si on ne la finit pas.', 'bouteille', 'Math.ceil(16/5)'),
          q('Les œufs se vendent par boîtes de 6. La recette en demande 20. Combien de boîtes faut-il ?', ['3 boîtes', '5 boîtes', '4 boîtes'], 2, '3 boîtes font 18 œufs. Est-ce assez ?', 'Oui ! 3 boîtes ne font que 18 œufs : il en faut une quatrième.', 'oeuf', 'Math.ceil(20/6)')]),
        tirer([
          q('Le melon coûte 3 €, ou 2 melons pour 5 €. Tu en prends 4. Combien paies-tu au moins cher ?', ['12 €', '10 €', '9 €'], 1, 'Quatre melons, c’est deux fois l’offre « 2 pour 5 € ».', 'Oui ! 2 × 5 = 10 €. Un par un, tu aurais payé 12 €.', 'piece', '4/2*5'),
          q('Tu achètes du pain à 1,20 € et du lait à 1,30 €. Tu donnes 5 €. Combien te rend-on ?', ['2,50 €', '3,50 €', '2,30 €'], 0, 'Additionne d’abord les deux prix, puis enlève le total de 5 €.', 'Oui ! 1,20 + 1,30 = 2,50, et 5 − 2,50 = 2,50 €.', 'piece', '5-1.2-1.3')]),
        tirer([
          q('Une pizza est coupée en 8 parts. Trois amis en mangent 2 chacun. Quelle fraction reste-t-il ?', ['Un quart', 'La moitié', 'Trois quarts'], 0, 'Compte les parts mangées, puis celles qui restent sur 8.', 'Oui ! Il reste 2 parts sur 8, et 2/8, c’est la même chose que 1/4.', 'pizza'),
          q('Une tarte est coupée en 12 parts. On en a mangé les deux tiers. Combien de parts reste-t-il ?', ['8 parts', '4 parts', '6 parts'], 1, 'Un tiers de 12, c’est 12 ÷ 3. On a mangé deux tiers : combien de tiers reste-t-il ?', 'Oui ! Il reste un tiers : 12 ÷ 3 = 4 parts.', 'gateau', '12/3')])] },
    { id: 'horloge', titre: 'L’horloge du chef', icone: 'horloge', savais: 'Un chef compte souvent à l’envers : il part de l’heure du repas, et il remonte le temps.',
      manches: [
        tirer([
          q('Le gratin cuit 1 h 15. On mange à 12 h 30. À quelle heure faut-il l’enfourner ?', ['11 h 45', '11 h 15', '11 h 30'], 1, 'Enlève d’abord 1 heure à 12 h 30, puis encore 15 minutes.', 'Oui ! 12 h 30 moins 1 h, c’est 11 h 30. Encore 15 minutes : 11 h 15.', 'four', '12*60+30-75'),
          q('Le poulet cuit 1 h 40. On mange à 13 h. À quelle heure faut-il l’enfourner ?', ['11 h 20', '11 h 40', '12 h 20'], 0, 'Enlève d’abord 1 heure, puis encore 40 minutes.', 'Oui ! 13 h moins 1 h, c’est 12 h. Encore 40 minutes : 11 h 20.', 'poulet', '13*60-100')]),
        tirer([
          q('La pâte repose 45 minutes. Il est 10 h 40. À quelle heure sera-t-elle prête ?', ['11 h 15', '10 h 85', '11 h 25'], 2, 'De 10 h 40 à 11 h, il y a 20 minutes. Combien en reste-t-il à compter ?', 'Oui ! 20 minutes jusqu’à 11 h, puis encore 25 : 11 h 25. Une heure n’a que 60 minutes !', 'levure', '10*60+40+45'),
          q('Le gâteau refroidit 35 minutes. Il est 15 h 50. À quelle heure peut-on le couper ?', ['15 h 85', '16 h 25', '16 h 15'], 1, 'De 15 h 50 à 16 h, il y a 10 minutes. Combien en reste-t-il à compter ?', 'Oui ! 10 minutes jusqu’à 16 h, puis encore 25 : 16 h 25.', 'gateau', '15*60+50+35')]),
        tirer([
          q('Un œuf à la coque cuit 3 minutes. Combien de secondes ?', ['180 secondes', '300 secondes', '90 secondes'], 0, 'Dans une minute, il y a 60 secondes.', 'Oui ! 3 × 60 = 180 secondes.', 'oeuf', '3*60'),
          q('Une crêpe cuit 90 secondes. Combien de temps pour 8 crêpes, l’une après l’autre ?', ['8 minutes', '12 minutes', '9 minutes'], 1, '90 secondes, c’est 1 minute et demie. Deux crêpes font 3 minutes.', 'Oui ! Deux crêpes font 3 minutes, donc huit crêpes font 4 × 3 = 12 minutes.', 'crepes', '90*8/60')]),
        { type: 'ordre', titre: 'Tout doit être prêt à midi', plat: 'table', etapes: [
          { txt: 'Le poulet rôti : il cuit 1 h 30.', aide: 'Ce qui prend le plus de temps se lance en premier. Cherche la cuisson la plus longue.' },
          { txt: 'Les pommes de terre au four : 45 minutes.', aide: 'Après le poulet, quelle est la cuisson la plus longue ?' },
          { txt: 'Les carottes à la vapeur : 20 minutes.', aide: 'Il reste des cuissons courtes : prends la plus longue d’entre elles.' },
          { txt: 'Les œufs à la coque : 3 minutes.', aide: 'Il ne reste presque plus de temps avant midi, mais encore une cuisson.' },
          { txt: 'La sauce de la salade : on la verse au moment de servir.', aide: 'La salade se flétrit vite sous la sauce : on attend la dernière minute.' }] }] },
    { id: 'labo', titre: 'La cuisine est un laboratoire', icone: 'labo', savais: 'Fondre, geler, dissoudre : on peut souvent revenir en arrière. Cuire ou brûler crée une matière nouvelle, pour toujours.',
      manches: [
        { type: 'tri', consigne: 'Peut-on revenir en arrière, ou est-ce transformé pour toujours ?', bacs: ['retour', 'change'], items: [
          t('Le glaçon fond', 'verrejus', 'retour', 'L’eau peut geler de nouveau : elle a seulement changé d’état.'), t('L’œuf cuit', 'oeuf', 'change', 'La chaleur transforme le blanc et le jaune : aucun froid ne rend l’œuf cru.'),
          t('Le chocolat fond', 'gateau', 'retour', 'Au frais, le chocolat redevient dur : il a seulement fondu.'), t('Le pain grille', 'pain', 'change', 'Le pain doré a changé de matière et de goût : il ne redevient pas blanc.'),
          t('Le sel se dissout dans l’eau', 'sel', 'retour', 'Si l’eau s’évapore, le sel réapparaît : c’est ainsi que travaillent les marais salants.'), t('Le sucre devient caramel', 'miel', 'change', 'Très chauffé, le sucre se transforme en caramel : il ne redevient pas blanc.')], plus: [
          t('L’eau bout et devient vapeur', 'bouilloire', 'retour', 'Sur un couvercle froid, la vapeur redevient des gouttes d’eau.'), t('Le lait devient yaourt', 'lait', 'change', 'Des bactéries utiles ont transformé le lait : il ne redevient pas liquide.')] },
        q('Pourquoi la pâte à pain gonfle-t-elle ?', ['Elle boit l’air de la cuisine', 'La levure fabrique un gaz', 'La farine grossit en chauffant'], 1, 'Regarde la mie du pain : elle est pleine de petits trous. Qu’y avait-il dedans ?', 'Oui ! La levure est vivante. Elle mange les sucres de la farine et rejette du gaz, qui fait des bulles.', 'levure'),
        q('Au niveau de la mer, à quelle température l’eau bout-elle ?', ['100 °C', '50 °C', '200 °C'], 0, 'C’est un nombre bien rond, choisi pour graduer les thermomètres. L’eau gèle à 0 °C.', 'Oui, à 100 °C ! En haute montagne, elle bout plus tôt : vers 85 °C au sommet du mont Blanc.', 'bouilloire'),
        q('Tu bats des blancs d’œufs, et ils deviennent une mousse. Qu’as-tu ajouté avec le fouet ?', ['De l’eau', 'Du sucre', 'De l’air'], 2, 'Une mousse, ce sont des milliers de bulles. Qu’y a-t-il dans une bulle ?', 'Oui ! Le fouet enferme de l’air dans le blanc, en toutes petites bulles.', 'oeuf'),
        q('On verse de l’huile dans un verre d’eau. Que se passe-t-il ?', ['L’huile flotte au-dessus', 'L’huile coule au fond', 'Elles se mélangent'], 0, 'Pense aux petits ronds dorés sur une soupe ou une vinaigrette.', 'Oui ! L’huile est moins dense que l’eau, et les deux ne se mélangent pas.', 'verredoseur')] },
    { id: 'froid', titre: 'Le gardien du froid', icone: 'frigo', savais: 'Le froid du réfrigérateur ralentit les microbes. Celui du congélateur les arrête, mais il ne les tue pas.',
      manches: [
        { type: 'tri', consigne: 'Tu ranges les courses. Où va chaque aliment ?', bacs: ['frigo', 'placard', 'congel'], items: [
          t('Le poisson frais', 'sardine', 'frigo', 'Le poisson frais s’abîme très vite : au réfrigérateur, tout de suite.'), t('Le reste du poulet', 'poulet', 'frigo', 'Les restes se gardent au réfrigérateur, dans une boîte fermée, 2 ou 3 jours.'),
          t('Le paquet de riz', 'riz', 'placard', 'Le riz est sec : les microbes ne peuvent pas s’y multiplier. Le placard suffit.'), t('Le miel', 'miel', 'placard', 'Le miel contient très peu d’eau : il se garde des années au placard.'),
          t('La glace à la fraise', 'glace', 'congel', 'Au réfrigérateur, la glace fondrait : il lui faut −18 °C.'), t('Les frites surgelées', 'frites', 'congel', 'Un produit surgelé doit rester à −18 °C jusqu’à la cuisson.')], plus: [
          t('La brique de lait ouverte', 'lait', 'frigo', 'Fermé, le lait longue conservation attend au placard. Une fois ouvert : au réfrigérateur !'), t('La farine', 'farine', 'placard', 'La farine se garde au sec, dans une boîte bien fermée.'), t('Les glaçons', 'congel', 'congel', 'L’eau ne reste gelée qu’en dessous de 0 °C.')] },
        q('Tu as coupé du poulet cru avec un adulte. Et la salade, sur quelle planche ?', ['Sur la même, sans la laver', 'Sur une autre, bien propre', 'Sur la même, essuyée'], 1, 'La viande crue laisse des microbes, même invisibles. Et la salade ne sera pas cuite…', 'Oui ! Une planche pour la viande crue, une autre pour ce qui se mange cru.', 'planche'),
        q('Des petits pois surgelés ont complètement dégelé. Peut-on les recongeler ?', ['Oui, cela remet tout à zéro', 'Oui, mais seulement une nuit', 'Non, on les cuit vite'], 2, 'Le froid endort les microbes. Que font-ils quand tout redevient tiède ?', 'Oui ! En dégelant, les microbes se réveillent et se multiplient. On ne recongèle jamais.', 'congel'),
        q('Le plat de viande a passé toute la nuit sur la table. Que fait-on ?', ['On le jette', 'On le réchauffe un peu', 'On le sent pour savoir'], 0, 'À 20 °C, une bactérie peut se diviser toutes les demi-heures. Et une nuit, c’est long…', 'Oui ! Même s’il sent bon, il peut rendre malade. On range les restes dans les 2 heures.', 'poulet'),
        tirer([
          q('Une bactérie se divise en deux toutes les 30 minutes. Combien y en a-t-il après 2 heures ?', ['4 bactéries', '8 bactéries', '16 bactéries'], 2, '2 heures, c’est 4 fois 30 minutes. Double 4 fois en partant de 1.', 'Oui ! 1, 2, 4, 8, 16. Après une nuit de 8 heures, il y en aurait plus de 65 000 !', 'labo', 'Math.pow(2,4)'),
          q('Une bactérie se divise en deux toutes les 20 minutes. Combien y en a-t-il après 1 heure ?', ['3 bactéries', '8 bactéries', '6 bactéries'], 1, '1 heure, c’est 3 fois 20 minutes. Double 3 fois en partant de 1.', 'Oui ! 1, 2, 4, 8. Voilà pourquoi on met vite les restes au froid.', 'labo', 'Math.pow(2,3)')])] },
    { id: 'expedition', titre: 'L’expédition gourmande', icone: 'injera', savais: 'De l’Éthiopie au Pérou, chaque plat raconte ce qui pousse là-bas : teff, riz, pommes de terre ou piment.',
      manches: [{ type: 'carte', etiquettes: false, plats: ['paella', 'moussaka', 'injera', 'ceviche', 'poutine', 'padthai'], pays: ['espagne', 'grece', 'ethiopie', 'perou', 'canada', 'thailande', 'mexique', 'inde', 'japon'] }] },
    { id: 'concours', titre: 'Le concours des grands chefs', icone: 'trophee', savais: 'Proportions, fractions, durées, géographie et hygiène : un grand chef est aussi un peu savant.',
      manches: [
        { type: 'quantites', titre: 'Le pad thaï', sous: 'Thaïlande', cache: true, plat: 'padthai', de: 4, vers: 10, lignes: [
          { q: 400, ou: [200], u: 'g', nom: 'de nouilles de riz', pas: 100 }, { q: 6, ou: [4], un: 'crevette', des: 'crevettes', pas: 1 }, { q: 2, ou: [4], un: 'œuf', des: 'œufs', pas: 1 }, { q: 40, ou: [60, 80], u: 'g', nom: 'de cacahuètes', pas: 10 }] },
        tirer([
          peser('Le teff', 'Pour 4 injeras, il faut 300 g de teff. Pèse ce qu’il faut pour 10 injeras.', 750, 'Pour 2 injeras, il faut la moitié de 300 g. Et 10, c’est cinq fois 2.', 'Oui ! 150 g pour 2, donc 5 × 150 = 750 g pour 10.', 'injera'),
          peser('Le riz', 'Pour 3 personnes, il faut 210 g de riz. Pèse ce qu’il faut pour 5 personnes.', 350, 'Cherche d’abord la part d’une seule personne : 210 ÷ 3.', 'Oui ! 70 g par personne, et 5 × 70 = 350 g.', 'riz')]),
        verser('Le bouillon', 'Le riz boit deux fois et demie son volume. Tu as 30 cl de riz. Verse le bouillon.', 75, 'Deux fois 30, puis encore la moitié de 30.', 'Oui ! 60 + 15 = 75 cl.', 'paella'),
        q('Il est midi à Paris, en hiver. À Tokyo, il y a 8 heures de plus. Quel repas y prépare-t-on ?', ['Le petit-déjeuner', 'Le dîner', 'Le déjeuner'], 1, 'Midi plus 8 heures : quelle heure est-il là-bas ?', 'Oui ! 12 + 8 = 20 h : au Japon, c’est l’heure du dîner.', 'sushi'),
        q('Cent grammes de farine donnent 4 crêpes. Combien de crêpes avec un quart de kilo ?', ['8 crêpes', '16 crêpes', '10 crêpes'], 2, 'Un quart de kilo, c’est 250 g : deux fois et demie 100 g.', 'Oui ! 4 + 4 + 2 = 10 crêpes.', 'crepes', '250/100*4'),
        q('Quel aliment a mis fin à beaucoup de famines en Europe, après son long voyage depuis les Andes ?', ['La banane', 'Le riz', 'La pomme de terre'], 2, 'Au Pérou, on en cultive des milliers de sortes, de toutes les couleurs.', 'Oui ! La pomme de terre vient des Andes. Elle nourrit beaucoup de monde sur un petit champ.', 'patate')] }
  ];
  if (typeof module !== 'undefined' && module.exports) module.exports = D;
})(typeof window !== 'undefined' ? window : this);
