// La carte de tous les jeux : node outils-jeux/carte.js réécrit outils-jeux/CARTE.md ; avec --controle, elle ne touche à rien et échoue s'il y a un oubli ou un mélange.
// Sources : jeux/monde.js (où l'on trouve le jeu), joueurs/liens.js (ce qu'il apprend), ile-aux-mots/js/categories.js (les jeux de l'île). Ici, seulement les décisions.
'use strict';
var fs = require('fs'), path = require('path'), R = path.join(__dirname, '..'), ko = 0, lire = function (f) { return fs.readFileSync(path.join(R, f), 'utf8'); };
var M = require('../jeux/monde.js'), window = {}; new Function('window', 'self', lire('joueurs/liens.js'))(window, window);
new Function('window', lire('ile-des-jeux/jeux.js'))(window); var L = (window.LiensJeux || global.LiensJeux || {}).jeux, D = window.LiensJeux.domaines;
function ok(v, t) { if (!v) { ko++; console.log('✗ ' + t); } }
// Deux jeux proches : qui fait quoi. Un jeu fondu garde son adresse et ses étoiles.
var PROCHES = [
  [['jeu-corps', 'jeu-3d-corps'], 'relier', 'Le voyage en 3D fait voir le dedans du corps, le jeu plat le fait remonter et mesurer : chacun mène à l’autre.'],
  [['jeu-lettres', 'jeu-ecriture'], 'relier', 'D’abord les grands gestes au doigt, puis le cahier, ses lignes et ses phrases : le premier mène au second.'],
  [['jeu-langues', 'jeu-anglais', 'jeu-allemand', 'jeu-espagnol', 'jeu-chinois', 'ile-aux-mots'], 'relier', 'L’école des langues est le cours, suivi dans l’ordre ; l’Île aux Mots, la cour de récréation pour réviser ; les jeux par langue, le voyage. Chacun mène à un autre.'],
  [['jeu-lecture', 'jeu-moulin', 'jeu-orthographe', 'jeu-grammaire'], 'garder', 'Lire les syllabes, entendre les sons, écrire les mots, construire la phrase : quatre étapes qui se suivent.'],
  [['jeu-calcul', 'jeu-3d-sentier', 'jeu-train', 'jeu-tables'], 'garder', 'Astuces de calcul, entraînement au bon niveau, sens de la multiplication, tables par cœur.'],
  [['jeu-solfege', 'jeu-melodies', 'jeu-rythmes', 'jeu-orchestre', 'partitions'], 'relier', 'Lire les notes, entendre les hauteurs, tenir le rythme, diriger, puis jouer au piano : un seul chemin de musique (ticket K17).'],
  [['jeu-3d-globe', 'jeu-tour-du-monde', 'jeu-france'], 'garder', 'La Terre, les pays et leurs fêtes, la France.'],
  [['jeu-calendrier', 'jeu-horloge', 'jeu-meteo'], 'garder', 'Les jours et les saisons, l’heure, le temps qu’il fait.'],
  [['jeu-robot', 'jeu-tournee-traineau', 'jeu-codes'], 'garder', 'Programmer, programmer à Noël, les messages secrets.']
];
// Les jeux anciens à reprendre, du plus faible au plus fort : jugés sur l'image, les gestes et ce qui manque.
var REPRENDRE = [
  ['jeu-dessin', 'On recopie un modèle, rien ne réagit : apprendre à voir les formes, puis dessiner librement et garder ses œuvres.'],
  ['jeu-emotions', 'Trois visages à reconnaître : passer par de petites histoires, et ce qu’on peut faire pour l’autre.'],
  ['jeu-pompiers', 'Joli, peu à apprendre : le feu, la fumée, les bons gestes, appeler le 112.'],
  ['jeu-patisserie', 'Ranger des gâteaux : de vraies recettes, doubler, partager, peser.'],
  ['jeu-olympiades', 'Toucher au bon moment : chronomètre, mesures, records comparés ; les sports et ce qu’ils demandent.'],
  ['jeu-ferme', 'Quatre saisons en images : une ferme qui vit, où l’on revient.'],
  ['jeu-maison', 'Proche des vraies tâches : le relier au carnet des missions.'],
  ['jeu-aeroport', 'Panneaux et questions : voler vraiment, le vent et la portance.'],
  ['jeu-ponts', 'Une bonne idée, une seule vue : voir les forces, casser, recommencer.'],
  ['jeu-3d-dinos', 'De beaux animaux, peu de défis : chantier de fouille, échelle du temps.'],
  ['jeu-3d-safari', 'On cherche et on photographie : chaînes alimentaires, traces, vrais comportements.']
];
var iles = M.ilots.concat([{ nom: 'Noël', jeux: M.noel }]), vus = {}, tout = [];
iles.forEach(function (i) { i.jeux.forEach(function (d) { ok(!vus[d], d + ' est sur deux îlots'); vus[d] = i.nom; tout.push(d); if (d !== 'calendriers-avent') ok(L[d], d + ' : on ne dit pas ce qu’il apprend (joueurs/liens.js)'); }); });
fs.readdirSync(R).filter(function (d) { return /^jeu-/.test(d) && fs.existsSync(path.join(R, d, 'index.html')); }).forEach(function (d) { ok(vus[d], d + ' n’est sur aucun îlot'); });
PROCHES.forEach(function (p) { p[0].forEach(function (d) { ok(vus[d], 'proches : ' + d + ' n’existe plus'); }); });
PROCHES.forEach(function (p) { if (p[1] === 'relier') p[0].forEach(function (d) { ok(p[0].some(function (e) { return (M.suites[d] || []).some(function (s) { return s[0] === e; }) || (M.suites[e] || []).some(function (s) { return s[0] === d; }); }), 'à relier : ' + d + ' n’est lié à aucun jeu de sa famille (jeux/monde.js, suites)'); }); });
REPRENDRE.forEach(function (r) { ok(vus[r[0]] || r[0] === 'academia', 'à reprendre : ' + r[0]); });
// l'Île aux Mots : chaque jeu est un jeu de langue, ou il a déménagé vers un jeu qui existe
var C = lire('ile-aux-mots/js/categories.js'), garde = {}, parti = {}, bloc = function (n) { return new Function('return ' + new RegExp('const ' + n + ' = (\\{[\\s\\S]*?\\});').exec(C)[1])(); }; garde = bloc('CAT_OF'); parti = bloc('AILLEURS');
var ids = []; ['js/donnees.js'].concat(fs.readdirSync(path.join(R, 'ile-aux-mots/js/jeux')).map(function (f) { return 'js/jeux/' + f; })).forEach(function (f) {
  var t = lire('ile-aux-mots/' + f), n = ids.length; (t.match(/\bid:\s*"[a-z0-9]+",\s*(em|multi):|const ID = "[a-z0-9]+"/g) || []).forEach(function (m) { var i = /"([a-z0-9]+)"/.exec(m)[1]; if (ids.indexOf(i) < 0) ids.push(i); });
  if (ids.length === n && /registerGame\(/.test(t)) { var b = path.basename(f, '.js'); if (ids.indexOf(b) < 0) ids.push(b); }
});
Object.keys(garde).concat(Object.keys(parti)).forEach(function (i) { ok(ids.indexOf(i) >= 0, 'Île aux Mots : « ' + i + ' » est rangé mais n’existe pas'); });
ids.forEach(function (i) { ok(!!garde[i] !== !!parti[i], 'Île aux Mots : « ' + i + ' » doit être un jeu de langue ou avoir déménagé'); });
Object.keys(parti).forEach(function (i) { ok(vus[parti[i]], 'Île aux Mots : ' + i + ' renvoie vers ' + parti[i]); });
if (process.argv.indexOf('--controle') < 0) {
  var t = ['# La carte de tous les jeux', '', 'Écrite par `node outils-jeux/carte.js` : ne pas la modifier à la main. ' + tout.length + ' jeux sur ' + iles.length + ' îlots, plus Académia ; ' + Object.keys(garde).length + ' petits jeux dans l’Île aux Mots.', ''];
  iles.forEach(function (i) { t.push('## ' + i.nom, ''); i.jeux.forEach(function (d) { t.push('- `' + d + '` ' + (L[d] ? '(' + D[L[d][0]] + ') ' + L[d][1] : 'Les calendriers de l’Avent.')); }); t.push(''); });
  t.push('## Les jeux qui se ressemblent', ''); PROCHES.forEach(function (p) { t.push('- **' + p[1] + '** ' + p[0].map(function (d) { return '`' + d + '`'; }).join(', ') + ' : ' + p[2]); });
  t.push('', '## L’Île aux Mots', '', 'Elle n’enseigne que des langues. Restent : ' + Object.keys(garde).join(', ') + '.', '', 'Ont déménagé (étoiles gardées) : ' + Object.keys(parti).map(function (i) { return i + ' vers `' + parti[i] + '`'; }).join(', ') + '.');
  t.push('', '## À reprendre, du plus faible au plus fort', ''); REPRENDRE.forEach(function (r, n) { t.push((n + 1) + '. `' + r[0] + '` : ' + r[1]); });
  fs.writeFileSync(path.join(__dirname, 'CARTE.md'), t.join('\n') + '\n');
}
console.log(tout.length + ' jeux, ' + ids.length + ' petits jeux de l’Île aux Mots, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
