// node jeu-cristaux/verifier.js : refait pousser les verres avec plusieurs hasards (rien ne se perd, doucement donne plus gros, chaque mission se gagne et se perd pour la bonne raison),
// refait les comptes des questions sans les croire, relit les recettes (un grand, la brûlure, on ne goûte pas) et tout ce qui se lit. Code 1 si quelque chose cloche.
'use strict';
var fs = require('fs'), path = require('path'), cp = require('child_process'), S = require('./simulation.js'), D = require('./donnees.js'), n = 0, soucis = [];
function ok(v, t) { n++; if (!v && soucis.indexOf(t) < 0) soucis.push(t); }
function lire(f) { return fs.readFileSync(path.join(__dirname, f), 'utf8'); }
function m(id) { return D.MISSIONS.filter(function (x) { return x.id === id; })[0]; }
var GRAINES = [3, 17, 101, 2024, 90210, 777777];
function verre(o, jours) { return GRAINES.map(function (g) { var s = new S.Sim(Object.assign({ graine: g }, o)), avant = s.total(); s.courir(jours); var x = { n: s.compte(), c: s.cote(), perdu: avant - s.total(), trop: s.trop(), s: s }; return x; }); }
function moy(l, k) { return l.reduce(function (a, x) { return a + x[k]; }, 0) / l.length; }
function tous(l, f) { return l.every(f); }

/* la simulation : des lois, pas un tour de magie */
var frais = verre({ germe: 'un', chaleur: 'frais' }, 21), chaud = verre({ germe: 'un', chaleur: 'chaud' }, 21), tiede = verre({ germe: 'un', chaleur: 'tiede' }, 7), tas = verre({ germe: 'poignee', chaleur: 'frais' }, 21), rien = verre({ germe: 'aucun', chaleur: 'frais' }, 2),
  doux = verre({ matiere: 'sucre', germe: 'un', chaleur: 'couverture' }, 21), frigo = verre({ matiere: 'sucre', germe: 'un', chaleur: 'frigo' }, 21);
[frais, chaud, tiede, tas, rien, doux, frigo].forEach(function (l) {
  ok(tous(l, function (x) { return x.perdu === 0; }), 'simulation : une particule s’est perdue');
  ok(tous(l, function (x) { return x.trop > 0.9 && x.trop < 1.35; }), 'simulation : l’eau n’est plus autour de « pleine »');
  l.forEach(function (x) { var s = x.s, vus = []; s.cristaux.forEach(function (c) { var compte = 0; c.cases.forEach(function (q) { compte++; vus.push(q.p); ok(Math.hypot(q.p[0], q.p[2]) <= S.RAYON, 'simulation : une particule sort du verre'); if (s.matiere === 'sel') [[1, 0, 0], [0, 1, 0], [0, 0, 1]].forEach(function (d) { var v = c.cases.get((q.i + d[0] + 40) * 10000 + (q.j + d[1] + 40) * 100 + q.k + d[2] + 40); if (v) ok(v.s !== q.s, 'sel : deux particules pareilles se touchent'); }); }); ok(compte === c.n, 'simulation : compte du cristal'); });
    for (var a = 0; a < vus.length; a += 7) for (var b = 0; b < vus.length; b++) if (a !== b && Math.hypot(vus[a][0] - vus[b][0], vus[a][1] - vus[b][1], vus[a][2] - vus[b][2]) < 0.6) ok(false, 'simulation : deux particules au même endroit'); });
});
ok(tous(frais, function (x) { return x.n === 1 && x.c >= m('defi').but.cote; }), 'doucement, un germe : un seul cristal, énorme'); ok(tous(chaud, function (x) { return x.n >= 4; }) && moy(chaud, 'c') < moy(frais, 'c') - 1, 'vite : beaucoup de petits');
ok(tous(frais, function (x, i) { return x.c > chaud[i].c; }), 'duel : au frais, toujours le plus gros'); ok(tous(tas, function (x) { return x.n > 6 && x.c < 5; }), 'une poignée de germes : ils se partagent'); ok(tous(rien, function (x) { return x.n === 0; }), 'sans germe, deux jours : rien encore');
ok(tous(doux, function (x) { return D.reussi(m('sucre').but, x.n, x.c); }), 'sucre bien couvert : gagné'); ok(tous(frigo, function (x) { return !D.reussi(m('sucre').but, x.n, x.c); }), 'sucre au frigo : perdu');
// le défi et le sucre : une seule façon franche de gagner, et l'explication dit vrai
var gagne = {}; ['frais', 'tiede', 'chaud'].forEach(function (c) { [2, 7, 21].forEach(function (j) { ['aucun', 'un', 'poignee'].forEach(function (g) { var l = verre({ chaleur: c, germe: g }, j).filter(function (x, i) { var t = D.raconte({ matiere: 'sel', chaleur: c, germe: g, jours: j }, x.n, x.c), r = D.reussi(m('defi').but, x.n, x.c); ok(r === /énorme/.test(t), 'défi : le mot de la fin ne va pas avec ' + [c, j, g]); ok(!/poussé|plein de germes/.test(t) || g === 'poignee', 'défi : germe'); return r; }); gagne[[c, j, g]] = l.length; }); }); });
ok(gagne['frais,21,un'] === GRAINES.length, 'défi : doucement, longtemps, un germe gagne toujours'); Object.keys(gagne).forEach(function (k) { if (/^chaud|poignee$|,2,/.test(k)) ok(!gagne[k], 'défi : ' + k + ' ne doit pas gagner'); });
// piloter : toujours frais est trop lent, toujours chaud en fait plein, et changer au bon moment gagne
function pilote(f) { return GRAINES.map(function (g) { var s = new S.Sim({ germe: 'un', graine: g }); for (var i = 0; i < 450; i++) { s.chaleur = f(s); s.avance(0.02); } return D.noterPilote(s.compte(), s.cote()); }); }
ok(pilote(function () { return 'frais'; }).every(function (e) { return e < 3; }), 'pilote : toujours au frais ne suffit pas'); ok(pilote(function () { return 'chaud'; }).every(function (e) { return e === 1; }), 'pilote : toujours au chaud, trop de cristaux'); ok(pilote(function (s) { return s.trop() < 1.07 ? 'tiede' : 'frais'; }).filter(function (e) { return e === 3; }).length >= GRAINES.length - 1, 'pilote : chauffer quand il est grand');
// la solubilité du sucre dans la simulation suit la table : 362 g à 80 °C, 204 g à 20 °C
var u = new S.Sim({ matiere: 'sucre' }), h = u.combien(); u.temp = 0; ok(Math.abs(h / u.combien() - 362 / 203.9) < 0.02, 'sucre : le rapport chaud / froid');
var cube = S.RESEAUX.sel; ok(JSON.stringify(cube) === '[[1,0,0],[0,1,0],[0,0,1]]', 'sel : rangé en cube'); var b = S.RESEAUX.sucre; ok(b[0][0] * b[2][0] + b[0][2] * b[2][2] !== 0 && b[0][1] === 0 && b[1][0] === 0 && b[1][2] === 0, 'sucre : un seul angle penché (monoclinique)');

/* les questions : la bonne réponse est la première, et l'on refait les comptes */
var SEL = 36, c = m('calcul').questions, nb = function (t) { return +(/\d+/.exec(t) || [])[0]; };
ok(nb(c[0].choix[0]) === 2 * SEL, 'calcul 1'); ok(nb(c[1].choix[0]) === 50 - SEL, 'calcul 2'); ok(nb(c[2].choix[0]) === 72 - SEL, 'calcul 3'); ok(nb(c[3].choix[0]) === 360 - 200, 'calcul 4'); ok(nb(c[4].choix[0]) === 38 - SEL, 'calcul 5');
ok(Math.round(35.89) === SEL && Math.round(37.93) === 38 && Math.round(203.9 / 10) * 10 === 200 && Math.round(362 / 10) * 10 === 360, 'calcul : les nombres de la table, arrondis');
c.forEach(function (q, i) { q.barres.forEach(function (x) { ok(x[1] <= x[2] && (x[3] === '?' || nb(x[3]) === x[1]), 'calcul ' + (i + 1) + ' : barre ' + x[0]); }); ok(q.barres[0][2] === q.barres[1][2], 'calcul ' + (i + 1) + ' : les deux barres à la même échelle'); });
m('une').questions.slice(0, 3).forEach(function (q, i) { var bons = q.v.filter(function (v) { var d = Object.keys(q.de).filter(function (k) { return v[k] !== q.de[k]; }); return d.length === 1 && d[0] === q.change; }); ok(bons.length === 1, 'une seule chose ' + (i + 1) + ' : ' + bons.length + ' bonne(s) réponse(s)'); ok(new Set(q.v.map(JSON.stringify)).size === 3, 'une seule chose : deux verres pareils'); });
var p = m('une').questions[3].paire; ok(['chaleur', 'germe', 'matiere'].filter(function (k) { return p[0][k] !== p[1][k]; }).length === 2, 'une seule chose 4 : deux choses changent');
ok(m('flocon').choix[0] === 'Six' && m('duel').bon === 'a' && m('duel').a.chaleur === 'frais', 'flocon, duel'); ok(m('ecran').dessin.length === 5 && m('ecran').dessin.every(function (l) { return /^[01]{5}$/.test(l); }), 'écran : cinq lignes de cinq');
D.MISSIONS.forEach(function (x) { [x].concat(x.questions || []).forEach(function (q) { if (q.choix) { ok(q.choix.length >= 2 && new Set(q.choix).size === q.choix.length, x.id + ' : choix en double'); if (x.id !== 'duel') ok(q.oui && q.non, x.id + ' : sans explication'); } }); });
ok(new Set(D.MISSIONS.map(function (x) { return x.id; })).size === 13 && D.MISSIONS.every(function (x) { return D.CHAPITRES.some(function (k) { return k[0] === x.ch; }); }), 'treize missions, bien rangées'); ok(D.etoiles(0) === 3 && D.etoiles(1) === 2 && D.etoiles(9) === 1, 'étoiles');

/* les recettes : la sécurité d'abord */
Object.keys(D.RECETTES).forEach(function (k) { var R = D.RECETTES[k], t = R.etapes.map(function (e) { return e[1]; }).join(' '); ok(/ne goûte pas/.test(R.etapes[R.etapes.length - 1][1]) && /lave les mains/.test(t), k + ' : ne pas goûter, se laver les mains'); ok(R.etapes[0][0] && /grand/.test(R.etapes[0][1]), k + ' : un grand, dès la première ligne'); ok(!/tu (fais|feras) (chauffer|bouillir)|verse l’eau bouillante/i.test(t), k + ' : l’enfant ne chauffe rien'); });
D.RECETTES.sucre.etapes.forEach(function (e) { if (/chauff|bouill/.test(e[1])) ok(e[0], 'sucre : une étape chaude sans repère'); }); ok(/brûle/.test(D.RECETTES.sucre.etapes[0][1]) && /15 minutes/.test(D.PARENTS) && /secours/.test(D.PARENTS), 'brûlure : prévenir et refroidir');

/* tout ce qui se lit */
var textes = []; (function creuse(o) { if (typeof o === 'string') { if (/ |^[A-ZÀÉÊ]/.test(o)) textes.push(o); } else if (o && typeof o === 'object') Object.keys(o).forEach(function (k) { creuse(o[k]); }); })([D.MISSIONS, D.REGLAGES, D.RECETTES, D.PARENTS, D.CARNET, D.CHAPITRES]);
['frais', 'tiede', 'chaud'].forEach(function (k) { ['aucun', 'un', 'poignee'].forEach(function (g) { [0, 1, 2, 9].forEach(function (x) { [3, 7].forEach(function (t) { textes.push(D.raconte({ matiere: 'sel', chaleur: k, germe: g }, x, t)); }); }); }); });
textes.forEach(function (t) { ok(t === D.PARENTS || t.length <= 190, 'trop long : ' + t); ok(!/\b\d+\s*ans\b|\bans\b|CP|CE1/.test(t), 'un âge : ' + t); ok(t.indexOf("'") < 0 && !/\.\.\.|\u2014|[🀀-🫿]/u.test(t), 'écriture : ' + t); t.split(/[.!?…:]\s/).forEach(function (f) { ok(t === D.PARENTS || f.split(/\s+/).length <= 26, 'phrase trop longue : ' + f); }); });
ok(!/\bans\b/.test(lire('index.html').replace(/<[^>]*>/g, '')), 'accueil : un âge');
['jeu.js', 'vue.js', 'images.js', 'son.js', 'carnet.js', 'simulation.js', 'donnees.js', 'style.css', 'index.html'].forEach(function (f) { var t = lire(f); ok(!/https?:\/\/(?!www\.w3\.org)/.test(t), f + ' : une adresse du dehors'); if (/\.js$/.test(f)) { var r = cp.spawnSync(process.execPath, ['--check', path.join(__dirname, f)]); ok(r.status === 0, f + ' : ne se lit pas'); } });
ok(/pagehide/.test(lire('son.js')) && /visibilitychange/.test(lire('son.js')), 'la voix s’arrête quand on quitte la page'); (lire('index.html').match(/(?:src|href)="([^"#?]+)"/g) || []).forEach(function (x) { var f = x.split('"')[1]; if (!/^data:/.test(f)) ok(fs.existsSync(path.join(__dirname, f)), 'fichier absent : ' + f); });
ok(new RegExp('Le labo des cristaux \\(`jeu-cristaux`\\)').test(fs.readFileSync(path.join(__dirname, '../outils-jeux/sources.md'), 'utf8')), 'sources.md : pas de section');

console.log(soucis.length ? soucis.map(function (x) { return '✗ ' + x; }).join('\n') + '\n' + soucis.length + ' souci(s)' : 'Tout est bon : ' + n + ' contrôles.'); process.exit(soucis.length ? 1 : 0);
