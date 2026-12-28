// Les verdicts de pertinence (rôle : tickets/roles/pertinence.md). node outils-jeux/pertinence.js [--lot=1/3]
//   sans rien : contrôle les fiches et dit ce qui reste à regarder ; --lot=k/n : la liste des jeux du lot k, sans ceux qui ont déjà leur fiche.
'use strict';
var fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), D = path.join(__dirname, 'pertinence');
global.window = {}; require('../ile-des-jeux/jeux.js');
var jeux = window.ILE_DES_JEUX.jeux.map(function (j) { return j.dossier; }).filter(function (d, i, l) { return l.indexOf(d) === i && fs.existsSync(path.join(R, d)); });
var fiches = {}, maux = [], VERDICT = ['bien', 'corrige', 'reprendre', 'retirer'], AVEC = ['seul', 'cote', 'ensemble'];
fs.readdirSync(D).filter(function (f) { return /\.json$/.test(f); }).forEach(function (f) {
  var x, d = f.slice(0, -5); function mal(t) { maux.push(f + ' : ' + t); }
  try { x = JSON.parse(fs.readFileSync(path.join(D, f), 'utf8')); } catch (e) { return mal('illisible, ' + e.message); }
  fiches[d] = x; if (x.jeu !== d) mal('le nom du jeu ne va pas'); if (!fs.existsSync(path.join(R, d))) mal('ce dossier n’existe pas');
  if (VERDICT.indexOf(x.verdict) < 0) mal('verdict inconnu'); if (!x.avec || !Object.keys(x.avec).length || Object.keys(x.avec).some(function (a) { return AVEC.indexOf(x.avec[a]) < 0; })) mal('« avec » : seul, cote ou ensemble, pour chaque âge');
  if (!x.pourquoi || x.pourquoi.length > 160) mal('« pourquoi » : une phrase, 160 signes au plus'); if (!Array.isArray(x.defauts)) mal('« defauts » manque (une liste, même vide)');
  if (x.verdict !== 'bien' && Array.isArray(x.defauts) && !x.defauts.length) mal('un verdict « ' + x.verdict + ' » dit quel défaut');
});
var lot = (process.argv[2] || '').match(/^--lot=(\d+)\/(\d+)$/);
if (lot) console.log(jeux.filter(function (j, i) { return i % +lot[2] === +lot[1] - 1 && !fiches[j]; }).join('\n'));
else {
  maux.forEach(function (m) { console.log('✗ ' + m); }); var n = {}; Object.keys(fiches).forEach(function (d) { n[fiches[d].verdict] = (n[fiches[d].verdict] || 0) + 1; });
  console.log(Object.keys(fiches).length + ' fiches sur ' + jeux.length + ' jeux ' + JSON.stringify(n) + (maux.length ? '' : '. Fiches justes.'));
}
process.exit(maux.length ? 1 : 0);
