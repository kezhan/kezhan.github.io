// node univers/verifier-reseau.js : le réseau des savoirs est entier. Tout est relié, chaque lien entre deux personnes a sa source, personne n'apprend de quelqu'un né après lui.
'use strict';
const fs = require('fs'), path = require('path'), vm = require('vm'), R = path.join(__dirname, '..'); global.window = global;
require('../joueurs/liens.js'); ['notions', 'multiplication', 'physique', 'son', 'onde', 'electricite', 'lumiere', 'chaleur', 'energie', 'quanta', 'algebre'].forEach(f => require('../jeu-notions/' + f + '.js')); require('../cartes/evolutions.js');
const G = require('./geants.js'), c = {}; vm.runInNewContext(fs.readFileSync(path.join(R, 'cartes/cartes.js'), 'utf8') + ';this.C=CARTES', c); let n = 0, ko = 0; const ok = (v, t) => { n++; if (!v) { ko++; console.log('✗ ' + t); } };
const X = require('./reseau.js')(LiensJeux, Notions, c.C, EVOLUTIONS, G), T = X.etoiles, ids = Object.keys(T);
Object.values(G.gens).forEach(g => ok(g.length === 5 && g[3].length < 120 && g[4].length, g[0] + ' : fiche incomplète')); G.suites.forEach(s => { ok(G.gens[s[0]][1] <= G.gens[s[1]][1], s[0] + ' est né après ' + s[1]); ok(/^https:/.test(s[3]) && s[2].length < 110, s[0] + ' → ' + s[1] + ' : source ou phrase'); });
const vu = new Set(['d:0']), file = ['d:0']; while (file.length) X.voisins[file.pop()].forEach(v => { if (!vu.has(v.vers)) { vu.add(v.vers); file.push(v.vers); } });
ids.filter(i => T[i].sorte !== 'domaine').forEach(i => ok(X.chemin('j:jeu-calcul', i).length, i + ' : on ne peut pas y aller'));
ids.forEach(i => { if (T[i].image) ok(fs.existsSync(path.join(__dirname, T[i].image)), 'image absente : ' + T[i].image); if (/^\.\.\/.*\/$/.test(T[i].lien || '')) ok(fs.existsSync(path.join(__dirname, T[i].lien, 'index.html')), 'jeu absent : ' + T[i].lien); });
G.voyages.forEach(v => { const p = X.chemin(v[1], v[2]); ok(p.length > 3 && p.length < 14, v[0] + ' : ' + p.length + ' étapes'); if (process.argv[2]) console.log(v[0] + ' : ' + p.map(i => T[i].nom).join(' → ')); });
console.log(ids.length + ' étoiles, ' + X.fils.length + ' fils ; ' + n + ' contrôles, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
