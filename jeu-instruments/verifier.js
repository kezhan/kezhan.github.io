// node jeu-instruments/verifier.js : relit musique.js et chansons.js et refait les comptes sans les croire. Les doigtés de la flûte sont récrits ici d'après le tableau
// (sources.md), les notes tiennent sur l'instrument, les paroles tombent sur les notes, la batterie remplit la mesure, et tout ce qui se lit est propre. Code 1 si quelque chose cloche.
'use strict';
var fs = require('fs'), path = require('path'), cp = require('child_process'), M = require('./musique.js'), C = require('./chansons.js'), n = 0, soucis = [];
function ok(v, t) { n++; if (!v && soucis.indexOf(t) < 0) soucis.push(t); }
function lire(f) { return fs.readFileSync(path.join(__dirname, f), 'utf8'); }

/* la flûte à bec soprano, doigté baroque : trous bouchés, pouce = 0 */
var DOIGTE = { do: '01234567', 'ré': '0123456', mi: '012345', fa: '0123467', sol: '0123', la: '012', si: '01', 'do aigu': '02', 'ré aigu': '2' };
M.NOTES.forEach(function (x) { var t = M.trous(x.m), l = t.split('').map(function (b, i) { return b === '1' ? i : ''; }).join(''); ok(l === DOIGTE[M.dire(x.m)], 'flûte : ' + M.dire(x.m) + ' = ' + l); ok(M.entendre(t) === x.m, 'flûte : ces trous ne rendent pas ' + M.dire(x.m)); });
ok(M.trous(70).split('').map(function (b, i) { return b === '1' ? i : ''; }).join('') === '0134', 'flûte : si bémol'); ok(!M.trous(66), 'flûte : le fa dièse n’est pas vérifié');
ok(M.trous(65, true) === '11111000' && M.entendre('11111000', true) === 65 && !M.entendre('11111000') && !M.entendre(M.trous(65), true), 'flûte allemande : le fa');
ok(M.trous(67, true) === M.trous(67), 'flûte allemande : le sol ne change pas'); ok(new Set(Object.values(M.FLUTE)).size === Object.keys(M.FLUTE).length, 'flûte : deux notes ont les mêmes trous'); ok(!M.entendre('00000000') && !M.entendre('01010101'), 'flûte : des trous au hasard ne font pas une note');
ok(M.DOIGTS.length === 8 && /gauche/.test(M.DOIGTS[3]) && /droit/.test(M.DOIGTS[4]), 'flûte : une main, puis l’autre');

/* les notes et la portée */
ok(M.NOTES.map(function (x) { return x.m; }).join() === '60,62,64,65,67,69,71,72,74', 'la gamme'); ok(M.NOTES.map(function (x) { return M.degre(x.m); }).join() === '0,1,2,3,4,5,6,7,8', 'une note, une place sur la portée');

/* les chansons */
ok(C.length >= 30 && new Set(C.map(function (c) { return c.id; })).size === C.length, 'chansons : nombre ou doublon');
C.forEach(function (c) {
  var t = 0, mes = M.mesure(c), k; ok(fs.existsSync(path.join(__dirname, '../partitions', c.id + '.html')), c.id + ' : pas dans partitions');
  c.notes.forEach(function (x) { ok(x[0] >= t - 0.001 && x[1] > 0, c.id + ' : notes qui se chevauchent à ' + x[0]); t = x[0] + x[1]; ok(M.note(x[2]), c.id + ' : note impossible ' + x[2]); });
  ok(t <= c.duree + 0.001 && c.debut >= 6 && c.debut <= c.notes.length, c.id + ' : durée ou début'); ok(Math.abs((c.duree - c.levee) / mes - Math.round((c.duree - c.levee) / mes)) < 0.01 || c.levee, c.id + ' : mesures incomplètes');
  Object.keys(c.paroles).forEach(function (l) { var s = c.paroles[l].split(' '); ok(s.length === c.notes.length, c.id + ' ' + l + ' : ' + s.length + ' syllabes pour ' + c.notes.length + ' notes'); ok(!/undefined|[<>{}\\]/.test(c.paroles[l]), c.id + ' ' + l + ' : signe étrange'); }); ok(Object.keys(c.paroles).join() === 'fr,en,de,it,lb,zh', c.id + ' : six langues');
  c.accords.forEach(function (a) { ok(a[1] > 0 && a[3].length >= 3 && a[0] < c.duree, c.id + ' : accord'); });
  for (k = 0; k < 4; k++) { var p = M.partie('flute', c, k); ok(p.every(function (x) { return M.trous(x.m); }), c.id + ' : la flûte ne peut pas jouer le niveau ' + (k + 1)); ok(p.every(function (x, i) { return x.m - c.notes[i][2] === p[0].m - c.notes[0][2]; }), c.id + ' : l’air de la flûte est changé'); }
});
/* deux airs connus, récrits ici en écarts : la machine n'a rien décalé */
[['au_clair_de_la_lune', '0 0 0 2 4 2 0 4 2 2 0'], ['frere_jacques', '0 2 4 0 0 2 4 0 4 5 7 4 5 7'], ['ah_vous_dirai_je_maman', '0 0 7 7 9 9 7 5 5 4 4 2 2 0'], ['ode_a_la_joie', '0 0 1 3 3 1 0 -2 -4 -4 -2 0 0 -2 -2']].forEach(function (a) { var c = C.filter(function (x) { return x.id === a[0]; })[0], e = a[1].split(' ').map(Number); ok(c && e.every(function (d, i) { return c.notes[i][2] - c.notes[0][2] === d; }), a[0] + ' : ce n’est pas cet air'); });

/* les niveaux */
ok(M.INSTRUMENTS.length === 3, 'trois instruments');
M.INSTRUMENTS.forEach(function (I) {
  var l = M.chansons(I.id, C); ok(l.length >= 15, I.id + ' : ' + l.length + ' chansons'); ok(l.some(function (c) { return c.id === 'au_clair_de_la_lune'; }), I.id + ' : la première chanson');
  I.niveaux.forEach(function (N, k) {
    ok(/[.!]$/.test(N.dit) && N.dit.length < 110 && !/\d+ ans/.test(N.dit), I.id + ' ' + k + ' : consigne'); ok(N.lumiere || N.lire, I.id + ' ' + k + ' : rien ne dit quoi jouer');
    l.forEach(function (c) {
      var p = M.partie(I.id, c, k), t = -1; ok(p.length >= 6, I.id + ' ' + c.id + ' ' + k + ' : trop court'); p.forEach(function (x) { ok(x.t > t && x.d > 0, I.id + ' ' + c.id + ' ' + k + ' : dans l’ordre'); t = x.t; });
      if (I.id === 'xylo') ok(p.every(function (x, i) { return x.m <= 72 && x.main === (i % 2 ? 'g' : 'd'); }), 'xylophone ' + c.id + ' : une lame manque, ou deux fois la même main');
      if (I.id === 'batterie') { var mes = M.mesure(c), f = p[p.length - 1]; ok(Math.abs((f.t + f.d) / mes % 1) < 0.001, 'batterie ' + c.id + ' : la dernière mesure est coupée'); ok(p.filter(function (x) { return Math.abs(x.t % mes) < 0.001; }).every(function (x) { return /g/.test(x.p); }), 'batterie ' + c.id + ' : la grosse caisse marque le premier temps'); ok(p.every(function (x) { return x.p.split('').every(function (q) { return M.PIECES[q]; }); }), 'batterie : pièce inconnue'); if (N.complet) ok(p.some(function (x) { return /h/.test(x.p); }), 'batterie ' + c.id + ' : le charleston'); }
      if (N.tempo) { var pas = 60 / (c.tempo * N.tempo), e = p.reduce(function (m, x) { return Math.min(m, x.d * pas); }, 9); ok(e >= 0.16, I.id + ' ' + c.id + ' ' + k + ' : trop vite pour un doigt (' + e.toFixed(2) + ' s)'); }
    });
  });
});
var rock = M.rythme('4/4', true); ok(rock.length === 8 && rock.every(function (r) { return /h/.test(r[1]); }) && rock.filter(function (r) { return /g/.test(r[1]); }).map(function (r) { return r[0]; }).join() === '0,2' && rock.filter(function (r) { return /c/.test(r[1]); }).map(function (r) { return r[0]; }).join() === '1,3', 'le rythme de base du rock');
ok(M.etoiles(10, 10) === 3 && M.etoiles(7, 10) === 2 && M.etoiles(0, 10) === 1 && M.etoiles(-4, 10) === 1, 'les étoiles');

/* la page */
var jeu = lire('jeu.js'), page = lire('index.html'), css = lire('style.css'); ok(/fabriqués par l’ordinateur/.test(jeu), 'on dit que le son est de synthèse'); ok(new RegExp(C.length + ' chansons du monde').test(jeu), 'le nombre de chansons écrit à l’accueil n’est plus ' + C.length); ok(!/https?:\/\//.test((jeu + lire('son.js') + css + page)), 'une adresse hors du site'); ok(/Couper le son/.test(page) && /Réécouter/.test(page), 'réécouter et couper le son');
ok(!/\d+ ans\b/.test(jeu + page + lire('musique.js')), 'un âge affiché');
var py = cp.spawnSync('python3', [path.join(__dirname, 'outils/chansons.py'), '--verifier'], { encoding: 'utf8' }); if (py.error) console.log('  (python3 absent : chansons.js n’est pas comparé à partitions/)'); else ok(py.status === 0, (py.stdout || py.stderr).trim());

soucis.forEach(function (s) { console.log('  ✗ ' + s); }); console.log(soucis.length ? soucis.length + ' souci(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + C.length + ' chansons.'); process.exit(soucis.length ? 1 : 0);
