// node cartes/outils/cartes-des-jeux.js [--controle] : écrit cartes/cartes-des-jeux.js, la petite liste que joueurs.js charge pour dire « Encore 5 points pour la carte… ».
// Même calcul que l'album (univers/reseau.js, cartesDuJeu). À relancer quand une carte, un jeu ou un lien change ; joueurs/verifier.js refuse une liste périmée.
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm'), R = path.join(__dirname, '../..'), F = path.join(R, 'cartes/cartes-des-jeux.js');
function calculer() {
  const w = {}; w.window = w; vm.createContext(w); ['joueurs/liens.js', 'jeu-notions/notions.js', 'jeu-notions/multiplication.js', 'jeu-notions/physique.js', 'jeu-notions/son.js', 'jeu-notions/onde.js', 'jeu-notions/electricite.js', 'jeu-notions/lumiere.js', 'jeu-notions/chaleur.js', 'jeu-notions/energie.js', 'jeu-notions/quanta.js', 'jeu-notions/algebre.js', 'cartes/evolutions.js', 'univers/geants.js', 'univers/reseau.js'].forEach(f => vm.runInContext(fs.readFileSync(path.join(R, f), 'utf8'), w));
  const C = vm.runInContext(fs.readFileSync(path.join(R, 'cartes/cartes.js'), 'utf8') + ';CARTES', w), X = w.reseau(w.LiensJeux, w.Notions, C, w.EVOLUTIONS, w.GEANTS), jeux = {}, noms = {};
  Object.keys(X.etoiles).filter(e => e.startsWith('j:') && e !== 'j:cartes').forEach(e => { jeux[e.slice(2)] = X.cartesDuJeu(e.slice(2)); }); C.forEach(c => { if (!c.gagne) noms[c.id] = c.nom; });
  return { jeux, noms, texte: '// Écrit par cartes/outils/cartes-des-jeux.js : ne pas modifier à la main.\nwindow.CartesDesJeux = ' + JSON.stringify({ jeux, noms }) + ';\n' };
}
module.exports = () => { const c = calculer(); c.ajour = fs.existsSync(F) && fs.readFileSync(F, 'utf8') === c.texte; return c; };
if (require.main === module) { const c = module.exports(); if (process.argv.includes('--controle')) { console.log(c.ajour ? 'à jour' : 'périmée'); process.exit(c.ajour ? 0 : 1); } fs.writeFileSync(F, c.texte); const v = {}; Object.values(c.jeux).forEach(l => l.forEach(x => { v[x] = 1; })); console.log(Object.keys(c.jeux).length + ' jeux ; le moins fourni : ' + Math.min(...Object.values(c.jeux).map(l => l.length)) + ' cartes ; ' + Object.keys(v).length + ' cartes sur ' + Object.keys(c.noms).length + ' se gagnent en jouant ; restent : ' + Object.keys(c.noms).filter(x => !v[x]).join(' ')); }
