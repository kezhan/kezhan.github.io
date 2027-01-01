/* La Défense: the towers, the Grande Arche, the CNIT and the long esplanade, west of Paris. The model of a city file: everything the game says about this city is here. Facts: outils-jeux/sources.md, « Curiopolis : La Défense ». */
export default {
  nom: 'La Défense', pays: 'France', iso: 'fr', langues: ['fr', 'en'], restes: ['en', 'it', 'ja', 'es'], gauche: false, centre: [48.89025, 2.241],
  dit: 'des tours de verre et une arche géante', hop: 'Hop ! La Défense. Lève la tête : ici, les immeubles jouent à qui touchera le ciel.', portail: 'paris',
  drapeau: ['0 0 3 2', '<path fill="#EC1920" d="M0 0h3v2H0z"/><path fill="#fff" d="M0 0h2v2H0z"/><path fill="#051440" d="M0 0h1v2H0z"/>'],
  // the Grande Arche, a hollow cube, and two towers behind
  dessin: '<path d="M4 58V26h8v32zM52 58V18h8v40z" fill="#8fc2e6" stroke="#1d2340" stroke-width="2" stroke-linejoin="round"/><path d="M14 58V10h36v48h-9V19H23v39z" fill="#f4f1ea" stroke="#1d2340" stroke-width="2.600" stroke-linejoin="round"/><path d="M23 19l4 4h10l4-4M27 23v35M37 23v35" fill="none" stroke="#1d2340" stroke-width="1.600" stroke-linejoin="round"/><path d="M2 58h60" stroke="#1d2340" stroke-width="2.600" stroke-linecap="round"/><path d="M6 31h4M6 37h4M6 43h4M6 49h4M54 24h4M54 30h4M54 36h4M54 42h4M54 48h4" stroke="#fff" stroke-width="1.600"/>',
  monuments: [], loin: [], panneaux: {}, rues: []
};
