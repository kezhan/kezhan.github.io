// Les verdicts de pertinence (rôle : tickets/roles/pertinence.md). node outils-jeux/pertinence.js [--ecrire | --lot=1/3 | --tout]
//   sans rien : contrôle les fiches ; ÉCHOUE si un jeu de l'île n'a pas la sienne, ou si les pages des parents ne suivent plus les fiches ;
//   --ecrire : refait joueurs/avec-liste.js et joueurs/avec-textes.js d'après les fiches (seule source : on ne les corrige jamais à la main) ;
//   --lot=k/n : ce qui reste à regarder dans le lot k. Le lot d'un jeu ne dépend que de son nom : un jeu qui arrive ne déplace plus les autres. Avec --tout : aussi ceux qui ont leur fiche.
'use strict';
var fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), D = path.join(__dirname, 'pertinence'), args = process.argv.slice(2);
global.window = {}; require('../ile-des-jeux/jeux.js');
var jeux = window.ILE_DES_JEUX.jeux.map(function (j) { return j.dossier; }).filter(function (d, i, l) { return l.indexOf(d) === i && fs.existsSync(path.join(R, d)); });
var fiches = {}, maux = [], VERDICT = ['bien', 'corrige', 'reprendre', 'retirer'], AVEC = ['seul', 'cote', 'ensemble'], FABRICATION = /ticket|module|écran de|\bniveau \d|série|vue? ici|verdict|bouton « |jeu-|\.js/i;
fs.readdirSync(D).filter(function (f) { return /\.json$/.test(f); }).forEach(function (f) {
  var x, d = f.slice(0, -5); function mal(t) { maux.push(f + ' : ' + t); }
  try { x = JSON.parse(fs.readFileSync(path.join(D, f), 'utf8')); } catch (e) { return mal('illisible, ' + e.message); }
  fiches[d] = x; if (x.jeu !== d) mal('le nom du jeu ne va pas'); if (!fs.existsSync(path.join(R, d))) mal('ce dossier n’existe pas');
  var avec = x.avec || {}, ages = Object.keys(avec);
  if (VERDICT.indexOf(x.verdict) < 0) mal('verdict inconnu'); if (!ages.length || ages.some(function (a) { return AVEC.indexOf(avec[a]) < 0 || !(+a > 0); })) mal('« avec » : seul, cote ou ensemble, pour chaque âge');
  if (!x.pourquoi || x.pourquoi.length > 160) mal('« pourquoi » : une phrase, 160 signes au plus'); if (!Array.isArray(x.defauts)) mal('« defauts » manque (une liste, même vide)');
  if (x.verdict !== 'bien' && Array.isArray(x.defauts) && !x.defauts.length) mal('un verdict « ' + x.verdict + ' » dit quel défaut');
  if (ages.some(function (a) { return avec[a] === 'ensemble'; }) && !x.parent) mal('à faire ensemble : « parent » dit ce que le parent y fait'); if (x.parent && x.parent.length > 130) mal('« parent » : 130 signes au plus');
  [x.pourquoi, x.parent].concat(x.ensemble || []).forEach(function (t) { if (t && FABRICATION.test(t)) mal('un mot de fabrication dans ce que lit le parent : ' + t); });
});
function lotDe(d, n) { var h = 0; for (var i = 0; i < d.length; i++) h = (h * 31 + d.charCodeAt(i)) >>> 0; return h % n + 1; }
// ce que lisent les pages : la liste (petite, pour l'accueil des jeux), et les textes (pour la page des parents)
function pages() {
  var liste = {}, textes = {}, tete = '/* Fait par « node outils-jeux/pertinence.js --ecrire » d’après outils-jeux/pertinence/. Ne pas corriger ici : corriger la fiche du jeu. */\n';
  function lignes(nom, o) { return tete + 'window.' + nom + ' = {\n' + Object.keys(o).map(function (d) { return JSON.stringify(d) + ': ' + JSON.stringify(o[d]); }).join(',\n') + '\n};\n'; }
  jeux.filter(function (d) { return fiches[d]; }).sort().forEach(function (d) { var x = fiches[d]; liste[d] = x.avec; textes[d] = [x.pourquoi, x.parent || '', x.ensemble || [], x.soir === false || x.verdict === 'reprendre' ? 0 : 1]; });
  return { 'avec-liste.js': lignes('AVEC_LISTE', liste), 'avec-textes.js': lignes('AVEC_TEXTES', textes) };
}
var lot = (args.filter(function (a) { return /^--lot=/.test(a); })[0] || '').match(/^--lot=(\d+)\/(\d+)$/);
if (lot) { console.log(jeux.filter(function (j) { return lotDe(j, +lot[2]) === +lot[1] && (!fiches[j] || args.indexOf('--tout') >= 0); }).join('\n')); process.exit(0); }
jeux.forEach(function (d) { if (!fiches[d]) maux.push(d + ' : pas de fiche. Jouer, juger, écrire outils-jeux/pertinence/' + d + '.json (tickets/roles/pertinence.md)'); });
var P = pages(); Object.keys(P).forEach(function (f) {
  var o = path.join(R, 'joueurs', f), a = fs.existsSync(o) ? fs.readFileSync(o, 'utf8') : ''; if (a === P[f]) return;
  if (args.indexOf('--ecrire') >= 0) { fs.writeFileSync(o, P[f]); console.log('écrit : joueurs/' + f); } else maux.push('joueurs/' + f + ' ne suit plus les fiches : node outils-jeux/pertinence.js --ecrire');
});
maux.forEach(function (m) { console.log('✗ ' + m); }); var n = {}; Object.keys(fiches).forEach(function (d) { n[fiches[d].verdict] = (n[fiches[d].verdict] || 0) + 1; });
console.log(Object.keys(fiches).length + ' fiches pour ' + jeux.length + ' jeux ' + JSON.stringify(n) + (maux.length ? '. ' + maux.length + ' à reprendre.' : '. Fiches justes.'));
process.exit(maux.length ? 1 : 0);
