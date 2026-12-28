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
  [['jeu-vivant', 'jeu-microscope', 'jeu-3d-dinos'], 'relier', 'Le labo du vivant relie les étages, de la Terre à l’ADN, et fait voir la sélection et les parentés ; le microscope montre les cellules, les dinosaures le passé.'],
  [['jeu-lettres', 'jeu-ecriture'], 'relier', 'D’abord les grands gestes au doigt, puis le cahier, ses lignes et ses phrases : le premier mène au second.'],
  [['jeu-langues', 'jeu-anglais', 'jeu-allemand', 'jeu-espagnol', 'jeu-chinois', 'ile-aux-mots'], 'relier', 'L’école des langues est le cours, suivi dans l’ordre ; l’Île aux Mots, la cour de récréation pour réviser ; les jeux par langue, le voyage. Chacun mène à un autre.'],
  [['jeu-lecture', 'jeu-moulin', 'jeu-orthographe', 'jeu-grammaire'], 'garder', 'Lire les syllabes, entendre les sons, écrire les mots, construire la phrase : quatre étapes qui se suivent.'],
  [['jeu-calcul', 'jeu-3d-sentier', 'jeu-train', 'jeu-tables', 'jeu-algebre'], 'garder', 'Astuces de calcul, entraînement au bon niveau, sens de la multiplication, tables par cœur, et le nombre inconnu sur la balance.'],
  [['jeu-defi', 'jeu-son', 'jeu-matiere', 'jeu-experiences'], 'relier', 'Le défi du jour se fait en vrai, court et de tous les domaines, et change chaque matin ; le labo à la maison garde les grandes expériences, avec leurs recettes. Le défi mène ensuite au jeu qui creuse l’idée. Les missions du jour d’Académia sont des exercices choisis pour l’enfant : rien ne se répète.'],
  [['jeu-raconter', 'jeu-histoires', 'jeu-spectacle', 'jeu-riviere'], 'relier', 'Le petit théâtre fait dire à voix haute, à de vraies personnes : blagues, devinettes, histoires vraies ; les histoires se comprennent et s’inventent, le carnet de spectacles se regarde, la rivière montre les façons d’écrire. Le petit théâtre mène aux jeux qui creusent chaque histoire vraie.'],
  [['jeu-philo', 'jeu-enquetes', 'jeu-emotions', 'jeu-mythes'], 'relier', 'Le carrefour pose des questions sans réponse unique et fait entendre plusieurs penseurs ; le bureau des enquêtes apprend à prouver, les émotions à nommer ce que l’on ressent, les mythes à lire un récit. Le carrefour mène aux trois.'],
  [['jeu-logique', 'jeu-enquetes', 'jeu-codes'], 'relier', 'Le jardin entraîne à déduire sur des grilles, l’agence à coder ; le bureau des enquêtes explique le raisonnement lui-même : et, ou, si… alors, contre-exemple, preuve, mauvais argument. Il mène aux deux autres.'],
  [['jeu-pomme', 'jeu-3d-fusee', 'jeu-planetes', 'jeu-son'], 'relier', 'Le labo de la pomme suit une seule question, d’Aristote à l’atome, et renvoie vers chacun pour aller plus loin : piloter, visiter, écouter.'],
  [['jeu-terre', 'jeu-3d-volcan', 'jeu-3d-globe', 'jeu-meteo', 'jeu-gardiens'], 'relier', 'Le labo de la Terre calcule le temps long, les séismes et le climat ; l’île volcan se visite, le globe se tourne, la météo se lit au thermomètre, les gardiens agissent. Le labo mène aux quatre.'],
  [['jeu-gazette', 'jeu-foire', 'jeu-hasard'], 'relier', 'À la gazette, l’enfant récolte ses propres mesures (réflexe, secondes, visées), démasque des graphiques et sonde un village ; la foire part de données toutes faites et va jusqu’au modèle qui apprend ; Pompon s’adresse aux plus petits. La gazette mène aux stands de la foire.'],
  [['jeu-hasard', 'jeu-foire'], 'relier', 'Pompon fait sentir les chances, stand par stand ; la foire aux mille lancers va de la donnée au modèle, avec de vrais tirages et de vrais calculs. La foire mène à Pompon.'],
  [['jeu-solfege', 'jeu-melodies', 'jeu-rythmes', 'jeu-orchestre', 'partitions', 'jeu-carnet-musique', 'jeu-instruments', 'jeu-son', 'jeu-notes'], 'relier', 'Lire les notes, entendre les hauteurs, tenir le rythme, diriger, jouer au piano, au xylophone, à la batterie, à la flûte, au ukulélé et à la guitare, le carnet pour préparer son cours, le labo pour comprendre le son, et la note en vrai pour la fabriquer à la maison et la faire entendre au micro : un seul chemin de musique (ticket K17).'],
  [['jeu-frise', 'jeu-histoire', 'jeu-musee', 'jeu-mythes'], 'relier', 'La grande frise montre cinq parties du monde qui avancent ensemble, et fait agir sur une cause ; la machine range les objets de six époques, le musée montre les œuvres, le théâtre joue les récits. La frise mène aux trois.'],
  [['jeu-origines', 'jeu-frise', 'jeu-langues'], 'relier', 'La malle part d’un mot ou d’un objet de tous les jours et remonte à sa raison ; la frise montre les époques, l’école des langues apprend à parler. La malle mène aux deux.'],
  [['jeu-recits', 'jeu-mythes', 'jeu-riviere', 'jeu-histoires', 'jeu-raconter', 'jeu-spectacle'], 'relier', 'Entre dans l’histoire fait vivre une scène d’un livre précis, puis lire et dire le vrai passage ; le théâtre des mythes joue les récits des peuples, la rivière change la façon d’écrire, la fabrique invente, le petit théâtre fait raconter à quelqu’un, le spectacle montre la scène. Le jeu mène à tous.'],
  [['jeu-riviere', 'jeu-histoires', 'jeu-musee'], 'relier', 'La rivière garde une seule scène, il pleut sur la ville, et change la façon de l’écrire ; la fabrique lit et invente des histoires, le musée montre les livres eux-mêmes. La rivière mène au musée et à la fabrique.'],
  [['jeu-films', 'jeu-musee', 'jeu-regards', 'jeu-studio'], 'relier', 'Le petit cinéma raconte une seule œuvre par film, avec une voix, et attend l’enfant ; sa seconde salle explique une seule idée de maths ou de sciences par film, puis envoie au jeu qui l’entraîne et à la carte des idées ; le musée en montre soixante, les mille regards font essayer des façons de peindre, le studio fait fabriquer son propre dessin animé. Le moteur de films (jeu-films/moteur.js) sert à tout autre film ; les mots écrits à la main reprennent les modèles du cahier d’écriture.'],
  [['jeu-regards', 'jeu-musee', 'jeu-artistes', 'jeu-riviere', 'jeu-melodies'], 'relier', 'Les mille regards gardent une seule pomme, puis un seul petit air, et changent la façon de les voir et de les entendre ; le musée montre soixante œuvres, l’atelier des artistes fait peindre, la rivière change la façon de raconter, la boîte à mélodies apprend les airs. Les regards réemploient les images du musée et y mènent, comme vers les mélodies.'],
  [['jeu-musee', 'jeu-artistes', 'jeu-histoire', 'jeu-mythes'], 'relier', 'Le musée du monde fait découvrir soixante œuvres par un geste, sur une frise ; l’atelier des artistes fait peindre, la machine raconte les époques, le théâtre joue les récits. Le musée mène aux trois.'],
  [['jeu-histoire', 'jeu-3d-egypte', 'jeu-mythes'], 'relier', 'Le passé des hommes sur la frise, la vie en Égypte, et les récits que chaque peuple racontait : le théâtre des mythes mène aux deux autres.'],
  [['jeu-3d-globe', 'jeu-tour-du-monde', 'jeu-france'], 'garder', 'La Terre, les pays et leurs fêtes, la France.'],
  [['jeu-calendrier', 'jeu-horloge', 'jeu-meteo'], 'garder', 'Les jours et les saisons, l’heure, le temps qu’il fait.'],
  [['jeu-chimie', 'jeu-matiere', 'jeu-cristaux'], 'relier', 'Le labo de la matière descend du verre au noyau, avec les particules et les atomes ; le labo des petits savants fait les expériences de tous les jours, les cristaux un seul rangement.'],
  [['jeu-matiere', 'jeu-cristaux', 'jeu-flocons'], 'relier', 'Fondre, geler et mélanger ; puis voir les particules se ranger en cristal ; et découper un flocon à six branches.'],
  [['jeu-sports', 'jeu-karate', 'jeu-olympiades'], 'relier', 'La physique et l’histoire de huit sports ; les vrais gestes du karaté, pas à pas ; courir, sauter et lancer avec des mesures. Le tour du monde renvoie aux deux autres.'],
  [['jeu-robot', 'jeu-atelier-robot', 'jeu-tournee-traineau', 'jeu-codes'], 'garder', 'Programmer case par case ; monter un robot à deux moteurs, avec de vraies roues, des capteurs et le texte Python ; programmer à Noël ; les messages secrets.']
];
// Les jeux anciens à reprendre, du plus faible au plus fort : jugés sur l'image, les gestes et ce qui manque.
var REPRENDRE = [];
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
  t.push('', '## À reprendre, du plus faible au plus fort', ''); if (!REPRENDRE.length) t.push('Rien pour l’instant : tous ont été repris (décembre 2026). Un jeu qui vieillit s’ajoute dans `REPRENDRE`, dans `outils-jeux/carte.js`.'); REPRENDRE.forEach(function (r, n) { t.push((n + 1) + '. `' + r[0] + '` : ' + r[1]); });
  fs.writeFileSync(path.join(__dirname, 'CARTE.md'), t.join('\n') + '\n');
}
console.log(tout.length + ' jeux, ' + ids.length + ' petits jeux de l’Île aux Mots, ' + ko + ' échec(s).'); process.exit(ko ? 1 : 0);
