/* The true places behind the games: one shared list, for any game that wants to say « this exists, and it is there » (first reader: jeu-zoom, on the globe).
 * window.LIEUX_VRAIS (or require) → [{ id, jeu: the game's folder, url: what to open from the root of the site, nom, pays, lat, lon: degrees, true,
 *   phrase: one true sentence, short: the same for the youngest, vrai: false when the game shows a place OF THIS KIND and not this very one, source: where the sentence was checked }]
 * A new place: add a line, its English in joueurs/textes/en/lieux-vrais.js, then node jeu-zoom/verifier.js. No place invented here, ever. */
(function (r) {
  'use strict';
  var L = [
    { id: 'paris', jeu: 'jeu-ville', url: 'jeu-ville/?ville=paris', nom: 'Paris', pays: 'France', lat: 48.8573, lon: 2.342, vrai: true,
      court: 'Une vraie ville, à explorer.', phrase: 'Curiopolis suit les vraies rues de Paris. La ville, elle, a plus de deux mille ans.', source: 'https://archeologie.culture.gouv.fr/paris/en/gallic-lutetia' },
    { id: 'luxembourg', jeu: 'jeu-ville', url: 'jeu-ville/?ville=luxembourg', nom: 'Luxembourg', pays: 'Luxembourg', lat: 49.6107, lon: 6.1303, vrai: true,
      court: 'Une vraie ville, sur ses rochers.', phrase: 'Une ville haute et une ville basse, autour d’une ancienne forteresse. Curiopolis suit ses vraies rues.', source: 'https://whc.unesco.org/en/list/699/' },
    { id: 'eiffel', jeu: 'jeu-3d-tour', url: 'jeu-3d-tour/', nom: 'La tour Eiffel', pays: 'France', lat: 48.8583, lon: 2.2945, vrai: true,
      court: 'Une très haute tour en fer.', phrase: 'De 1889 à 1930, aucune construction au monde n’était plus haute.', source: 'https://www.weforum.org/stories/2019/09/tallest-historical-structures/' },
    { id: 'notredame', jeu: 'jeu-3d-notredame', url: 'jeu-3d-notredame/', nom: 'Notre-Dame de Paris', pays: 'France', lat: 48.853, lon: 2.3499, vrai: true,
      court: 'Une grande église, sur une île.', phrase: 'Son chantier a commencé au 12e siècle. Elle a brûlé en 2019, et a rouvert en décembre 2024.', source: 'https://paris-notredame.com/fr/plan-your-visit/history/' },
    { id: 'vianden', jeu: 'jeu-3d-luxembourg', url: 'jeu-3d-luxembourg/?lieu=vianden', nom: 'Le château de Vianden', pays: 'Luxembourg', lat: 49.935, lon: 6.201, vrai: true,
      court: 'Un vrai château, sur sa montagne.', phrase: 'Un vrai château, sur sa montagne, tout près de l’Allemagne.', source: 'https://castle-vianden.lu/gb/geschichte/' },
    { id: 'braille', jeu: 'jeu-braille', url: 'jeu-braille/', nom: 'Coupvray', pays: 'France', lat: 48.893, lon: 2.795, vrai: true,
      court: 'Ici est né Louis Braille.', phrase: 'Louis Braille est né dans ce village en 1809. Sa maison est devenue un musée.', source: 'https://www.visitparisregion.com/fr/maison-natale-de-louis-braille' },
    { id: 'bernissart', jeu: 'jeu-3d-dinos', url: 'jeu-3d-dinos/', nom: 'Bernissart', pays: 'Belgique', lat: 50.475, lon: 3.65, vrai: false,
      court: 'Des mineurs y ont trouvé des dinosaures.', phrase: 'En 1878, des mineurs y ont trouvé une trentaine d’iguanodons, à 322 mètres sous terre.', source: 'https://www.naturalsciences.be/en/discover-join/discover/the-bernissart-iguanodons-at-a-glance' },
    { id: 'parthenon', jeu: 'jeu-3d-parthenon', url: 'jeu-3d-parthenon/', nom: 'Le Parthénon', pays: 'Grèce', lat: 37.9715, lon: 23.7267, vrai: true,
      court: 'Un temple très ancien, en marbre.', phrase: 'Un temple d’Athènes, bâti il y a presque 2 500 ans.', source: 'https://www.worldhistory.org/parthenon/' },
    { id: 'olympie', jeu: 'jeu-olympiades', url: 'jeu-olympiades/', nom: 'Olympie', pays: 'Grèce', lat: 37.638, lon: 21.63, vrai: false,
      court: 'Ici, on courait il y a très longtemps.', phrase: 'Les Jeux y étaient célébrés dès 776 avant notre ère. Ici, dans le jeu, ce sont des animaux qui courent.', source: 'https://whc.unesco.org/fr/list/517/' },
    { id: 'gizeh', jeu: 'jeu-3d-egypte', url: 'jeu-3d-egypte/', nom: 'La grande pyramide', pays: 'Égypte', lat: 29.9792, lon: 31.1342, vrai: true,
      court: 'Une montagne de pierre, faite par des gens.', phrase: 'Pendant environ 3 800 ans, on n’a rien construit de plus haut.', source: 'https://www.weforum.org/stories/2019/09/tallest-historical-structures/' },
    { id: 'serengeti', jeu: 'jeu-3d-safari', url: 'jeu-3d-safari/', nom: 'Le Serengeti', pays: 'Tanzanie', lat: -2.333, lon: 34.833, vrai: false,
      court: 'Des lions, des zèbres, des girafes.', phrase: 'Chaque année, plus d’un million de gnous y font un tour de 1 000 kilomètres. Le jeu montre une savane comme celle-ci.', source: 'https://whc.unesco.org/en/list/156/' },
    { id: 'floride', jeu: 'jeu-3d-fusee', url: 'jeu-3d-fusee/', nom: 'Cap Canaveral', pays: 'États-Unis', lat: 28.6083, lon: -80.6041, vrai: false,
      court: 'De là, des fusées partent.', phrase: 'Le 16 juillet 1969, trois hommes sont partis d’ici vers la Lune.', source: 'https://www.nasa.gov/image-article/apollo-11-lifts-off-2/' },
    { id: 'okinawa', jeu: 'jeu-karate', url: 'jeu-karate/', nom: 'Okinawa', pays: 'Japon', lat: 26.212, lon: 127.68, vrai: false,
      court: 'Le karaté vient de cette île.', phrase: 'Le karaté est né sur cette île. Il a voyagé jusqu’à Tokyo en 1922, puis partout.', source: 'https://en.wikipedia.org/wiki/Karate' },
    { id: 'anyang', jeu: 'jeu-chinois', url: 'jeu-chinois/', nom: 'Anyang', pays: 'Chine', lat: 36.127, lon: 114.314, vrai: false,
      court: 'De très vieux signes, gravés sur des os.', phrase: 'On y a trouvé des os couverts de signes, vieux de plus de 3 000 ans : la plus ancienne écriture chinoise connue.', source: 'https://whc.unesco.org/en/list/1114' },
    { id: 'mariannes', jeu: 'jeu-3d-ocean', url: 'jeu-3d-ocean/', nom: 'La fosse des Mariannes', pays: 'Océan Pacifique', lat: 11.373, lon: 142.592, vrai: false,
      court: 'L’endroit le plus profond de la mer.', phrase: 'L’endroit le plus profond de la mer : presque 11 kilomètres. L’Everest y tiendrait tout entier.', source: 'https://oceanservice.noaa.gov/facts/oceandepth.html' }
  ];
  if (typeof module !== 'undefined' && module.exports) module.exports = L; else r.LIEUX_VRAIS = L;
})(typeof window !== 'undefined' ? window : this);
