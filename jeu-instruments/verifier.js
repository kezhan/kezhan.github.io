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
ok(M.INSTRUMENTS.length === 8, 'huit instruments');
/* violon, erhu, guzheng : ce que chaque doigt donne, récrit ici en toutes lettres d'après les méthodes lues (sources.md), corde par corde ; la machine doit retomber dessus */
var MAIN = { violon: ['sol la si do ré', 'ré mi fa♯ sol la', 'la si do♯ ré mi', 'mi fa♯ sol♯ la si'], erhu: ['ré mi fa♯ sol la', 'la si do♯ ré mi'] };
Object.keys(MAIN).forEach(function (id) { MAIN[id].forEach(function (l, c) { l.split(' ').forEach(function (x, f) { ok(M.nommer(M.CORDES[id].vide[c] + M.monte(id, c, f)).replace(' dièse', '♯').replace('la bémol', 'sol♯') === x, id + ' : corde de ' + M.CORDES[id].noms[c] + ', doigt ' + f); }); }); ok(M.CORDES[id].vide.every(function (v, c, t) { return !c || v - t[c - 1] === 7; }), id + ' : les cordes vont de quinte en quinte'); });
ok(M.CORDES.violon.vide.join() === '55,62,69,76' && M.CORDES.erhu.vide.join() === '62,69' && M.CORDES.guzheng.vide.join() === '62,64,66,69,71,74,76', 'violon, erhu, guzheng : cordes à vide');
ok(M.nommer(66 + M.monte('guzheng', 2, 1)) === 'sol' && M.nommer(71 + M.monte('guzheng', 4, 1)) === 'do dièse' && M.CORDES.guzheng.vide.every(function (v) { return ['ré', 'mi', 'fa dièse', 'la', 'si'].indexOf(M.nommer(v)) >= 0; }), 'guzheng : cinq notes, et deux en appuyant');
(function () { var P = [62, 66, 65, 69, 73, 72, 72, 70, 71, 71].map(function (m) { return { m: m }; }); ok(M.signes(P).join() === ',♯,♮,,♯,♮,,♭,♮,', 'portée : dièses et bécarres ' + M.signes(P).join()); ok(M.degre(66) === M.degre(65) && M.degre(73) === M.degre(72) && M.degre(76) === 9, 'portée : le fa dièse est sur la ligne du fa'); ['violon', 'erhu', 'guzheng'].forEach(function (id) { var l = M.instrument(id).niveaux; ok(l.length === 5 && l[3].lire === 'portee' && l[4].tempo && !l[2].tempo && l[2].lire === 'nom', id + ' : portée et rythme viennent après les trois premiers niveaux'); }); })();
ok(M.fiche(66).nom === 'fa♯' && M.fiche(73).nom === 'do♯' && M.fiche(76).nom === 'mi' && M.fiche(76).haut && M.dire(66) === 'fa dièse' && M.dire(76) === 'mi aigu' && M.dire(62) === 'ré', 'les noms des notes en ré');
/* les cordes : l'accord de l'instrument, les accords récrits ici d'après LilyPond (le mi mineur du ukulélé et le la 7 de la guitare d'après chords-db ; sources.md), et chaque dessin donne bien les notes de l'accord */
var LILY = { ukulele: 'C o;o;o;3-3 C7 o;o;o;1-1 D 2-1;2-2;2-3;o Dm 2-2;2-3;1-1;o E7 1-1;2-2;o;2-3 Em o;4-3;3-2;2-1 F 2-2;o;1-1;o G o;2-1;3-3;2-2 G7 o;2-2;1-1;2-3 Gm o;2-2;3-3;1-1 A 2-2;1-1;o;o A7 o;1-1;o;o Am 2-2;o;o;o', guitare: 'C x;3-3;2-2;o;1-1;o D x;x;o;2-1;3-3;2-2 D7 x;x;o;2-2;1-1;2-3 Dm x;x;o;2-2;3-3;1-1 E o;2-2;2-3;1-1;o;o E7 o;2-2;o;1-1;o;o Em o;2-2;2-3;o;o;o G 3-2;2-1;o;o;o;3-3 G7 3-3;2-2;o;o;o;1-1 A x;o;2-1;2-2;2-3;o A7 x;o;2-2;o;2-3;o Am x;o;2-2;2-3;1-1;o B7 x;2-2;1-1;2-3;o;2-4' };
ok(M.CORDES.ukulele.vide.join() === '67,60,64,69' && M.CORDES.guitare.vide.join() === '52,57,62,67,71,76', 'cordes à vide');
Object.keys(LILY).forEach(function (id) {
  var I = M.CORDES[id], l = LILY[id].split(' '), i, vus = {}; I.vide.forEach(function (v, c) { ok(M.nommer(v) === I.noms[c], id + ' : nom de la corde ' + (c + 1)); });
  for (i = 0; i < l.length; i += 2) { var x = l[i + 1].split(';').map(function (s) { return s === 'x' ? [-1, 0] : s === 'o' ? [0, 0] : s.split('-').map(Number); }), a = M.accordsDe(id).filter(function (q) { return q.cle === l[i]; })[0]; vus[l[i]] = 1; ok(a && a.cases.join() === x.map(function (y) { return y[0]; }).join() && a.doigts.join() === x.map(function (y) { return y[1]; }).join(), id + ' : le doigté de ' + l[i]); }
  M.accordsDe(id).forEach(function (a) {
    ok(vus[a.cle], id + ' : ' + a.cle + ' n’est pas dans la table lue'); var pc = {}, d = a.doigts.filter(Boolean); a.cases.forEach(function (f, c) { if (f >= 0) pc[(I.vide[c] + f) % 12] = 1; ok(f <= I.cases && (f > 0) === (a.doigts[c] > 0), id + ' ' + a.cle + ' : case ou doigt'); });
    ok(Object.keys(pc).map(Number).sort(function (x, y) { return x - y; }).join() === a.notes.join(), id + ' ' + a.cle + ' : ces cases ne donnent pas ' + a.nom); ok(new Set(d).size === d.length, id + ' ' + a.cle + ' : un doigt à deux endroits');
  });
});
/* la corde pincée est juste : on mesure sa hauteur dans le son calculé, au centième de demi-ton */
[40, 48, 57, 60, 67, 72, 76].forEach(function (m) {
  var e = 44100, h = 440 * Math.pow(2, (m - 69) / 12), s = M.pincer(h, e, 1, 0.4), L = Math.round(e / h), r = [], i, k, b = 0; for (k = -4; k <= 4; k++) { var q = 0; for (i = 8000; i < 20000; i++) q += s[i] * s[i + L + k]; r.push(q); if (q > r[b]) b = k + 4; }
  var y = r[b - 1], z = r[b + 1], T = L + b - 4 + (y - z) / (2 * (y - 2 * r[b] + z)), cents = 1200 * Math.log2(e / T / h); ok(Math.abs(cents) < 3, 'corde pincée ' + m + ' : fausse de ' + cents.toFixed(1) + ' centièmes'); ok(s.every(function (x) { return Math.abs(x) <= 1.0001; }), 'corde pincée ' + m + ' : trop fort');
});
M.INSTRUMENTS.forEach(function (I) {
  var l = M.chansons(I.id, C); ok(l.length >= (M.CORDES[I.id] ? 30 : 15), I.id + ' : ' + l.length + ' chansons'); ok(l.some(function (c) { return c.id === 'au_clair_de_la_lune'; }), I.id + ' : la première chanson');
  I.niveaux.forEach(function (N, k) {
    ok(/[.!]$/.test(N.dit) && N.dit.length < 110 && !/\d+ ans/.test(N.dit), I.id + ' ' + k + ' : consigne'); ok(N.lumiere || N.lire || N.jeu, I.id + ' ' + k + ' : rien ne dit quoi jouer');
    l.forEach(function (c) {
      var p = M.partie(I.id, c, k), t = -1; ok(p.length >= (N.jeu ? 5 : 6), I.id + ' ' + c.id + ' ' + k + ' : trop court'); p.forEach(function (x) { ok(x.t > t && x.d > 0, I.id + ' ' + c.id + ' ' + k + ' : dans l’ordre'); t = x.t; });
      if (I.id === 'xylo') ok(p.every(function (x, i) { return x.m <= 72 && x.main === (i % 2 ? 'g' : 'd'); }), 'xylophone ' + c.id + ' : une lame manque, ou deux fois la même main');
      if (M.CORDES[I.id] && !N.jeu) ok(p.every(function (x) { return M.CORDES[I.id].vide[x.c] + M.monte(I.id, x.c, x.f) === x.m && x.f <= (M.CORDES[I.id].voix ? 4 : 3) && !(I.id === 'ukulele' && x.c === 0); }), I.id + ' ' + c.id + ' : une case ne donne pas la note');
      if (M.CORDES[I.id] && M.CORDES[I.id].voix) { ok(p.every(function (x, i) { return x.m - c.notes[i][2] === p[0].m - c.notes[0][2]; }) && (N.long === 'debut' || I.id === 'guzheng' || p[0].m === c.notes[0][2] + 2), I.id + ' ' + c.id + ' : l’air est changé'); if (c.id === 'au_clair_de_la_lune' && N.long === 'debut') ok(p.every(function (x) { return x.f <= (I.id === 'guzheng' ? 0 : 2); }), I.id + ' : le tout premier air demande trop de doigts'); }
      if (N.jeu) {
        var z = p[p.length - 1], s = M.tonAccords(I.id, c); ok(p.every(function (x, i) { return !i || Math.abs(p[i - 1].t + p[i - 1].d - x.t) < 0.001; }) && (z.t + z.d - c.levee) / M.mesure(c) % 1 < 0.001 || z.t + z.d === c.duree, I.id + ' ' + c.id + ' ' + k + ' : un trou entre deux coups');
        if (N.jeu === 'accords') { c.accords.forEach(function (a) { if (a[0] >= z.t + z.d - 0.01) return; var u = p.filter(function (x) { return x.t <= a[0] + 0.01; }).pop(); ok(u.a.notes.join() === a[3].map(function (n) { return (n + s + 24) % 12; }).sort(function (x, y) { return x - y; }).join(), I.id + ' ' + c.id + ' : l’accord à ' + a[0]); }); ok(p[0].t === 0, I.id + ' ' + c.id + ' : le premier coup');
          var mots = p.map(function (x) { return M.mots(c, 'fr', x); }).join(' ').replace(/\s+/g, ''), tout = c.notes.filter(function (n) { return n[0] < z.t + z.d - 0.01; }).map(function (n, i) { return M.syllabe(c.paroles.fr.split(' ')[i]); }).join('').replace(/\s+/g, ''); ok(mots === tout, I.id + ' ' + c.id + ' : des paroles se perdent'); }
      }
      if (I.id === 'batterie') { var mes = M.mesure(c), f = p[p.length - 1]; ok(Math.abs((f.t + f.d) / mes % 1) < 0.001, 'batterie ' + c.id + ' : la dernière mesure est coupée'); ok(p.filter(function (x) { return Math.abs(x.t % mes) < 0.001; }).every(function (x) { return /g/.test(x.p); }), 'batterie ' + c.id + ' : la grosse caisse marque le premier temps'); ok(p.every(function (x) { return x.p.split('').every(function (q) { return M.PIECES[q]; }); }), 'batterie : pièce inconnue'); if (N.complet) ok(p.some(function (x) { return /h/.test(x.p); }), 'batterie ' + c.id + ' : le charleston'); }
      if (N.tempo) { var pas = 60 / (c.tempo * N.tempo), e = p.reduce(function (m, x) { return Math.min(m, x.d * pas); }, 9); ok(e >= 0.16, I.id + ' ' + c.id + ' ' + k + ' : trop vite pour un doigt (' + e.toFixed(2) + ' s)'); }
    });
  });
});
var rock = M.rythme('4/4', true); ok(rock.length === 8 && rock.every(function (r) { return /h/.test(r[1]); }) && rock.filter(function (r) { return /g/.test(r[1]); }).map(function (r) { return r[0]; }).join() === '0,2' && rock.filter(function (r) { return /c/.test(r[1]); }).map(function (r) { return r[0]; }).join() === '1,3', 'le rythme de base du rock');
ok(M.etoiles(10, 10) === 3 && M.etoiles(7, 10) === 2 && M.etoiles(0, 10) === 1 && M.etoiles(-4, 10) === 1, 'les étoiles');

/* les cordes du monde ont leur propre vérificateur */
var suite = cp.spawnSync('node', [path.join(__dirname, 'outils/verifier-cordes.js')], { encoding: 'utf8' }); ok(suite.status === 0, 'outils/verifier-cordes.js : ' + (suite.stdout || suite.stderr).trim()); ok(/href="cordes\.html"/.test(lire('jeu.js')) && /href="\.\/"/.test(lire('cordes.html')), 'le chemin du kiosque aux cordes, et retour');
/* la page */
var jeu = lire('jeu.js'), page = lire('index.html'), css = lire('style.css'); ok(/fabriqués par l’ordinateur/.test(jeu), 'on dit que le son est de synthèse'); ok(new RegExp(C.length + ' chansons du monde').test(jeu), 'le nombre de chansons écrit à l’accueil n’est plus ' + C.length); ok(!/https?:\/\//.test((jeu + lire('son.js') + css + page)), 'une adresse hors du site'); ok(/Couper le son/.test(page) && /Réécouter/.test(page), 'réécouter et couper le son');
ok(!/\d+ ans\b/.test(jeu + page + lire('musique.js')), 'un âge affiché');
var py = cp.spawnSync('python3', [path.join(__dirname, 'outils/chansons.py'), '--verifier'], { encoding: 'utf8' }); if (py.error) console.log('  (python3 absent : chansons.js n’est pas comparé à partitions/)'); else ok(py.status === 0, (py.stdout || py.stderr).trim());

soucis.forEach(function (s) { console.log('  ✗ ' + s); }); console.log(soucis.length ? soucis.length + ' souci(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles, ' + C.length + ' chansons.'); process.exit(soucis.length ? 1 : 0);
