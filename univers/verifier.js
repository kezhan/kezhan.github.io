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
// seulement les dossiers de l'univers
Object.keys(prevoir).forEach(k => { const l = [...prevoir[k]].filter(d => U.lieux[d] || ['academia', 'joueurs', 'jeux', 'ile-des-jeux', 'videos'].includes(d)); if (l.length) console.log('à prévoir | ' + k + ' (' + l.length + ' dossiers)'); });
const bons = rate.filter(r => !/^chemin absolu/.test(r) || Object.keys(U.lieux).concat('academia', 'joueurs', 'ile-des-jeux', 'jeux', 'videos').some(d => r.includes(': ' + d + path.sep)));
bons.forEach(r => console.log('RATÉ ' + r)); console.log(places.length + ' jeux dans ' + Object.keys(U.regions).length + ' régions ; ' + (bons.length ? 'à corriger' : 'tout est en place')); process.exit(bons.length ? 1 : 0);
