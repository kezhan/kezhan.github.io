/* node univers/verifier.js : l'univers est entier (chaque jeu a sa place), puis ce qui empêcherait d'en faire une application Android ou Apple.
 * « RATÉ » arrête tout ; « à prévoir » est la liste du travail avant la bascule (univers/APPLICATION.md). */
const fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), U = require('./carte.js'), rate = [], prevoir = {};
global.window = {}; require('../ile-des-jeux/jeux.js'); const ile = window.ILE_DES_JEUX.jeux.map(j => j.dossier).filter(d => d !== 'academia'), places = Object.keys(U.lieux);
ile.filter(d => !U.lieux[d]).forEach(d => rate.push('sans place dans l’univers : ' + d)); places.filter(d => !fs.existsSync(path.join(R, d, 'index.html'))).forEach(d => rate.push('dossier absent : ' + d));
places.forEach(d => { if (!U.regions[U.lieux[d][0]]) rate.push(d + ' : région inconnue'); if (U.lieux[d][1].length > 80) rate.push(d + ' : phrase trop longue'); });
// le Grand-Duché vit dans la maison d'Académia elle-même : pas de jeu à côté
Object.keys(U.regions).forEach(r => { if (r !== 'duche' && !places.some(d => U.lieux[d][0] === r)) rate.push('région vide : ' + r); });
const noter = (k, d) => (prevoir[k] = prevoir[k] || new Set()).add(d); let octets = 0;
(function voir(dir, d) {
  for (const f of fs.readdirSync(dir, { withFileTypes: true })) {
    const p = path.join(dir, f.name); if (/^(node_modules|outils.*|\..*)$/.test(f.name)) continue; if (f.isDirectory()) { voir(p, d || f.name); continue; }
    if (!d) continue; octets += fs.statSync(p).size; if (!/\.(html|js|css)$/.test(f.name) || /\.min\.js$/.test(f.name) || f.name === 'verifier.js') continue; const t = fs.readFileSync(p, 'utf8');
    if (/(src|href)=["']\/[a-z]|fetch\(["']\/[a-z]|url\(["']?\/[a-z]/.test(t)) rate.push('chemin absolu (casse dans une application) : ' + path.relative(R, p));
    if (/fonts\.googleapis\.com/.test(t)) noter('polices prises chez Google : à ranger dans le site pour jouer sans réseau', d);
    if (/speechSynthesis/.test(t)) noter('voix du navigateur : absente dans une application Android, à remplacer par la voix du système', d);
    if (/target=["']_blank|window\.open\(/.test(t)) noter('ouvre une autre page : à protéger par un accord du parent', d);
  }
})(R, '');
// les objets en volume, les gens et l'histoire : aucun bout perdu, et les noms recopiés sont les bons
require('./epoques.js'); require('./geants.js'); require('../cartes/objets/donnees.js'); require('../cartes/objets/liens.js');
{ const { EPOQUES: E, GEANTS: G, OBJETS_LIENS: X } = window, T = window.OBJETS.flatMap(l => l.etapes), nom = v => v.startsWith('g:') ? (G.gens[v.slice(2)] || [])[0] : (E.etapes[v] || [])[3], vus = new Set();
  X.liens.forEach(([o, v, dit]) => { const e = T.find(x => x.id === o); if (!e || X.noms.O[o] !== e.nom) rate.push('objet lié inconnu, ou nom changé : ' + o); if (!nom(v) || X.noms.V[v] !== nom(v)) rate.push('personne ou étape inconnue, ou nom changé : ' + v); if (!dit || dit.length > 90) rate.push('raison absente ou trop longue : ' + o + ' ' + v); if (vus.has(o + v)) rate.push('lien en double : ' + o + ' ' + v); vus.add(o + v); if (!fs.existsSync(path.join(R, 'cartes/images/objet-' + o + '.webp'))) rate.push('image absente : ' + o); });
  T.filter(e => e.plus && !fs.existsSync(path.join(R, 'cartes', e.plus[1].split('#')[0], e.plus[1].split('#')[0].endsWith('/') ? 'index.html' : ''))).forEach(e => rate.push('jeu absent : ' + e.plus[1])); }
// seulement les dossiers de l'univers
Object.keys(prevoir).forEach(k => { const l = [...prevoir[k]].filter(d => U.lieux[d] || ['academia', 'joueurs', 'jeux', 'ile-des-jeux', 'videos'].includes(d)); if (l.length) console.log('à prévoir | ' + k + ' (' + l.length + ' dossiers)'); });
const bons = rate.filter(r => !/^chemin absolu/.test(r) || Object.keys(U.lieux).concat('academia', 'joueurs', 'ile-des-jeux', 'jeux', 'videos').some(d => r.includes(': ' + d + path.sep)));
bons.forEach(r => console.log('RATÉ ' + r)); console.log(places.length + ' jeux dans ' + Object.keys(U.regions).length + ' régions ; ' + (bons.length ? 'à corriger' : 'tout est en place')); process.exit(bons.length ? 1 : 0);
