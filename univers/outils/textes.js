// node univers/outils/textes.js : refait joueurs/textes/LANGUE/univers-jeux.js, les textes des jeux que l'univers montre (noms, petites phrases), pris dans les fichiers des jeux déjà traduits.
// Sans lui, la page de l'univers chargerait en entier les textes de quinze jeux. Un texte de jeu corrigé, ou une étoile de plus : relancer. Ce qui manque encore est affiché.
'use strict';
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '../..'), T = path.join(R, 'joueurs/textes');
const JEUX = ['histoires-mots', 'jeu-defi', 'jeu-experiences', 'jeu-notes', 'jeu-philo', 'jeu-regards', 'jeu-recits', 'jeu-grandes-musiques', 'jeu-grandes-oeuvres', 'jeu-scene', 'jeu-decouvertes', 'jeu-films', 'cartes-album', 'cartes-textes', 'programme'];
const LEGERS = ['noms-cartes', 'jeux', 'univers-gens', 'objets-liens', 'objets-donnees', 'notions', 'cartes', 'defis', 'univers-fils', 'univers-raisons', 'univers-chemin'];      // ceux-là, la page les charge (avec : … dans univers-chemin.js)
const SOURCES = ['jeu-origines/histoires.js', 'jeu-defi/defis.js', 'jeu-experiences/donnees.js', 'jeu-notes/recettes.js', 'jeu-philo/questions.js', 'jeu-regards/donnees.js', 'jeu-recits/recits.js', 'jeu-grandes-musiques/toile.js', 'jeu-grandes-oeuvres/toile.js', 'jeu-scene/toile.js', 'jeu-decouvertes/toile.js', 'jeu-films/liste.js', 'cartes/cartes.js', 'univers/geants.js', 'joueurs/liens.js', 'univers/fils.js', 'univers/raisons.js', 'cartes/evolutions.js', 'jeu-films/films/boeuf.js'];
// le dictionnaire de joueurs/langues.js, sans la page
function dictionnaire(langue, noms, plus) {
  const src = fs.readFileSync(path.join(R, 'joueurs/langues.js'), 'utf8').split('  /* ---------- la page :')[0], fiche = JSON.parse(fs.readFileSync(path.join(T, langue, 'fiche.json'), 'utf8'));
  const W = { LANGUES: { langues: { [langue]: fiche }, pages: {}, fichiers: {} }, Joueurs: { langue: () => langue, liste: () => [] } }, D = { currentScript: null, createElement: () => ({}), head: { appendChild() {} } };
  new Function('window', 'document', src + '\nW.API = { textes: textes, chercher: chercher };})(window);')(W, D);
  if (plus) W.API.textes(langue, 'plus', plus);
  noms.filter(n => fs.existsSync(path.join(T, langue, n + '.js'))).forEach(n => new Function('Langues', fs.readFileSync(path.join(T, langue, n + '.js'), 'utf8'))({ textes: (l, x, m, p) => W.API.textes(l, x, m, p) })); return W.API.chercher;
}
const propre = t => String(t).replace(/<[^>]+>/g, '').replace(/[\s\u00a0\u202f\u2009]+/g, ' ').replace(/'/g, '’').trim();
function phrases() {
  const { G, H, X } = require('./charger.js')(), l = new Set(), a = t => { if (t) l.add(propre(t)); };
  Object.values(X.etoiles).forEach(e => { [e.nom, e.dit, e.plus, e.quoi, e.quand, e.livre, e.essai, e.question].concat(e.texte || []).forEach(a); }); X.fils.forEach(f => { a(f.dit); a(f.retour); }); H.questions.forEach(q => a(q[0])); G.voyages.forEach(v => a(v[0])); return [...l];
}
module.exports = { dictionnaire, phrases };
if (require.main === module) fs.readdirSync(T).filter(l => fs.existsSync(path.join(T, l, 'univers-chemin.js'))).forEach(langue => {
  const leger = dictionnaire(langue, ['commun', ...LEGERS]), tout = dictionnaire(langue, ['commun', ...LEGERS, ...JEUX]), o = {}, manque = [];
  phrases().forEach(t => { if (leger(t) !== null) return; const r = tout(t); if (r === null) manque.push(t); else o[t] = r; });
  // « X est rangé dans Y » : avec les deux noms, le modèle suffit
  const simples = {}; Object.keys(o).filter(k => k[0] !== '«').forEach(k => { simples[k] = o[k]; }); const modele = dictionnaire(langue, ['commun', ...LEGERS], simples); Object.keys(o).forEach(k => { if (k[0] === '«' && modele(k) !== null) delete o[k]; });
  fs.writeFileSync(path.join(T, langue, 'univers-jeux.js'), "/* Fait par « node univers/outils/textes.js » : les textes des jeux que l'univers montre. Ne pas corriger ici, mais dans le fichier du jeu, puis relancer. */\nLangues.textes('" + langue + "', 'univers-jeux', {\n" + Object.keys(o).map(k => '  ' + JSON.stringify(k) + ': ' + JSON.stringify(o[k])).join(',\n') + "\n}, {\n  pages: [], sansManques: true,\n  sources: [" + SOURCES.map(s => "'" + s + "'").join(', ') + "],\n  composes: ['On peut penser :'],\n  pareil: [" + Object.keys(o).filter(k => /^(La cucaracha$|Plié, jeté, pirouette|En grec, skholê)/.test(k)).map(k => "'" + k + "'").join(', ') + "]\n});\n");
  console.log(langue + ' : ' + Object.keys(o).length + ' textes des jeux, ' + manque.length + ' sans traduction' + (manque.length ? '\n  ' + manque.join('\n  ') : ''));
});
