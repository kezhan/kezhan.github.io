/* Berlin: the Brandenburg Gate, the glass dome of the Reichstag, and the line of cobbles where a wall cut the city in two from 1961 to 1989. Everything the game says about this city is here. Facts: outils-jeux/sources.md, « Curiopolis : Berlin ».
   The wall is told soberly, as a separation of friends and families: nothing about those who were hurt at it. The two friends of the mission are imagined, and the text says so. */
export default {
  nom: 'Berlin', pays: 'Allemagne', iso: 'de', langues: ['de'], restes: ['de', 'de', 'en', 'fr'], gauche: false, centre: [52.515, 13.379], regard: [52.51628, 13.37770],
  dit: 'une grande porte et une ville réunie', hop: 'Hop ! Berlin. Un mur a longtemps coupé cette ville en deux. Cherche au sol la ligne de pavés : c’était là.', portail: 'paris', credit: 'Terrain Tiles',
  drapeau: ['0 0 5 3', '<path fill="#FFCE00" d="M0 0h5v3H0z"/><path fill="#DD0000" d="M0 0h5v2H0z"/><path d="M0 0h5v1H0z"/>'],
  // the Brandenburg Gate: six piers, a beam, and the chariot on top
  dessin: '<path d="M6 58V30h52v28h-5V36h-5v22h-5V36h-6v22h-5V36h-6v22h-5V36h-5v22z" fill="#ead9b4" stroke="#1d2340" stroke-width="2.400" stroke-linejoin="round"/><path d="M4 30h56v-7H4z" fill="#f4ead0" stroke="#1d2340" stroke-width="2.400" stroke-linejoin="round"/><path d="M22 23v-5h20v5" fill="#f4ead0" stroke="#1d2340" stroke-width="2" stroke-linejoin="round"/><path d="M26 18v-4h3v-3l2-2 1 2v7M33 18v-5h3l1-3 2 1v7M30 9V5" fill="none" stroke="#3f8a6e" stroke-width="2.200" stroke-linecap="round" stroke-linejoin="round"/><path d="M2 58h60" stroke="#1d2340" stroke-width="2.600" stroke-linecap="round"/>',
  // the large map: [drawing, latitude, longitude, name, year, what to know, the 3D place to visit when there is one]
  monuments: [
    ['arc', 52.51628, 13.3777, 'La porte de Brandebourg', 1791, 'Cinq passages entre de hautes colonnes, et tout en haut un char tiré par quatre chevaux. Avec lui, la porte monte à 26 mètres environ. L’architecte Carl Gotthard Langhans l’a bâtie de 1788 à 1791.', ''],
    ['dome', 52.5186, 13.37611, 'La coupole du Reichstag', 1999, 'Une coupole de verre et d’acier, large de 40 mètres, au-dessus de la salle où se réunit le parlement. On y monte à pied, par deux rampes en spirale.', '']],
  loin: [],
  // the panels in the street: a small true story where it happened. ou: latitude and longitude ; three answers, ok: the right one
  panneaux: {
    'ber-porte': { ou: [52.51637, 13.37834], t: 'Cinq passages', q: 'Combien de passages a la porte de Brandebourg ?', c: ['Cinq', 'Trois', 'Sept'], ok: 0, r: 'Cinq ! Celui du milieu est un peu plus large que les autres. L’architecte Carl Gotthard Langhans a bâti la porte de 1788 à 1791. Il a pris pour modèle l’entrée de l’Acropole d’Athènes, en Grèce.' },
    'ber-char': { ou: [52.51617, 13.37823], t: 'Le char voyageur', q: 'En 1806, qui a emporté à Paris le char de la porte ?', c: ['Napoléon', 'Le roi de Prusse', 'Le tsar de Russie'], ok: 0, r: 'Napoléon, après une guerre gagnée. Le char et ses quatre chevaux, sculptés par Johann Gottfried Schadow, étaient sur la porte depuis 1793. Ils sont revenus à Berlin en 1814.' },
    'ber-tilleuls': { ou: [52.51644, 13.38136], t: 'Sous les tilleuls', q: 'Cette avenue s’appelle Unter den Linden. En allemand, cela veut dire…', c: ['Sous les tilleuls', 'Sous les chênes', 'Sous les lanternes'], ok: 0, r: 'Sous les tilleuls ! La porte de Brandebourg est l’entrée de cette grande avenue plantée de tilleuls.' },
    'ber-coupole': { ou: [52.51858, 13.37513], t: 'Une coupole de verre', q: 'Comment monte-t-on en haut de la coupole du Reichstag ?', c: ['Par deux rampes en spirale', 'Par un escalier droit', 'Par un ascenseur de verre'], ok: 0, r: 'Par deux rampes qui tournent en spirale, l’une pour monter, l’autre pour descendre. La coupole de verre et d’acier mesure 40 mètres de large et 23,5 mètres de haut. Elle pèse 800 tonnes. L’architecte Norman Foster l’a dessinée, et le bâtiment a rouvert en 1999.' },
    'ber-feu': { ou: [52.51644, 13.38074], t: 'Le petit bonhomme du feu', q: 'À Berlin-Est, le bonhomme des feux pour piétons portait…', c: ['Un chapeau', 'Un parapluie', 'Un cartable'], ok: 0, r: 'Un chapeau ! Karl Peglau, un psychologue de la circulation, l’a dessiné en 1961. Son bonhomme vert marche comme une flèche. Quand la ville a été réunie, on a voulu l’enlever. Des habitants de l’Est et de l’Ouest ont protesté, et il est resté.' },
    // Three plates along the line of cobbles (they were the old mission's ; the city's mission is now « faire », below)
    'ber-m1': { ou: [52.51453, 13.37758], t: 'La plaque du mur : 1961', q: 'La plaque dit : le 13 août 1961, on commence à bâtir un mur qui coupe Berlin en deux, l’Est et l’Ouest. On ne passe plus d’un côté à l’autre. Et la porte de Brandebourg ?', c: ['Elle est fermée, derrière le mur', 'Elle reste grande ouverte', 'On la déplace'], ok: 0, r: 'Fermée ! Le mur passait juste devant elle, et plus personne ne la traversait.' },
    'ber-m2': { ou: [52.51635, 13.37711], t: 'La plaque du mur : 1989', q: 'La plaque dit : le 9 novembre 1989, le mur s’ouvre. Les gens passent enfin d’un côté à l’autre. Le mur a coupé la ville pendant…', c: ['Plus de 28 ans', 'Un peu plus de 8 ans', 'Près de 50 ans'], ok: 0, r: 'Plus de 28 ans, de 1961 à 1989. Moins d’un an plus tard, l’Allemagne redevient un seul pays.', petits: { q: 'La plaque dit : un jour de 1989, le mur s’ouvre enfin. Il a coupé la ville très longtemps : plus de 28 ans. Un bébé né quand on l’a bâti est alors…', c: ['Devenu un adulte', 'Encore un bébé', 'Encore à l’école maternelle'], ok: 0, r: 'Un adulte : 28 ans, c’est très long.' } },
    'ber-m3': { ou: [52.51797, 13.37705], t: 'La plaque du mur : les pavés', q: 'La plaque dit : aujourd’hui, le mur a presque disparu. Au sol, deux rangées de pavés montrent où il passait. Pourquoi deux rangées ?', c: ['Presque partout, il y avait deux murs', 'Une rangée pour chaque moitié de la ville', 'Pour que la ligne se voie de loin'], ok: 0, r: 'Presque partout, il y avait deux murs, l’un derrière l’autre.' }, },
  // The mission one does: the wall rises where the cobbles are, stops the feet, and opens in 1989 (faire2.js, « mur »). In front of the gate the line of cobbles runs in the roadway, among the cars: the mission is where the same line crosses ground one walks on, behind the Reichstag.
  // « ligne »: that piece of the line in the city's metres, taken from « marques » in outils/villes.json ; « arc »: the part one walks ; « vers », « chez »: the side of the one who asks
  faire: { sorte: 'mur', qui: 'einstein', nom: 'Einstein', fait: 'berlin-mur', ligne: [[-144, -321], [-143.8, -338], [-143.3, -380], [-142.7, -430]], arc: [1, 2], vers: [-126, -359], chez: [-123, -352],
    textes: {
      demande: 'Imagine deux amis. Anna habite de ce côté, Jonas de l’autre côté de la ligne de pavés. Un jour de 1961, un mur se dresse entre eux, là où sont les pavés. Marche sur la ligne de pavés, d’un bout à l’autre.',
      deja: 'Aujourd’hui, on enjambe les pavés sans y penser. Anna et Jonas se retrouvent quand ils veulent.',
      barre: 'Le mur et les pavés',
      trace0: 'Marche sur la ligne de pavés : le mur se dresse sous tes pas.', trace: 'Marche sur la ligne de pavés, jusqu’au bout : le mur se dresse sous tes pas.',
      debout: 'Le mur est debout, et te voilà de l’autre côté. Essaie de revenir vers moi !', debout2: 'Le mur est debout. Cette fois, tu es de mon côté. Essaie de passer de l’autre côté !',
      bute0: 'On ne passe pas. Attends : les années passent.', bute: 'On ne passe pas. Longe le mur : deux pas, et une année passe.',
      ouvert: 'Le mur s’ouvre ! Passe, et reviens vers moi.', ouvert2: 'Le mur s’ouvre de nouveau ! Passe de l’autre côté.',
      merci1: 'Te revoilà du côté d’Anna ! Et pour elle, était-ce pareil ? Le mur va se redresser : essaie d’aller du côté de Jonas.', oui: 'J’essaie',
      fin0: 'Te revoilà ! Le mur était là où sont les pavés. Aujourd’hui, on les enjambe sans y penser.',
      fin1: 'Des deux côtés, le mur arrêtait les pas, de 1961 à 1989. Aujourd’hui, il reste une ligne de pavés, que l’on enjambe.',
      chezToi: 'Chez toi, demande à une grande personne ce qu’elle faisait en 1989.',
      pari: 'Imagine : Anna a 10 ans quand le mur se dresse, en 1961. Quel âge aura-t-elle quand elle pourra de nouveau passer ? Fais ton pari, puis marche : tu compteras les années.',
      p0: '18 ans', p1: '28 ans', p2: '38 ans',
      compte: 'Années comptées le long du mur :', age: 'Âge d’Anna quand le mur s’ouvre :', pariJuste: 'Ton pari était le bon.', pariFaux: 'Ton pari disait autre chose.',
      fin2: 'Deux amis d’enfance se retrouvent adultes.',
      sens: 'Le mur a coupé la ville de 1961 à 1989. La porte de Brandebourg, derrière lui, est restée fermée tout ce temps. Il en reste une ligne de pavés.' } },
  // where the names of the streets come from: r the names (as in berlin-rues.json), q, c, ok, d what is told, p one step further
  rues: [
    { r: ['Unter den Linden'], q: 'Le mot allemand Linden veut dire…', c: ['Tilleuls', 'Lions', 'Lampes'], ok: 0, d: 'Tilleuls ! Unter den Linden, c’est : sous les tilleuls.', p: 'Cette avenue part de la porte de Brandebourg, vers l’est.' }]
};
