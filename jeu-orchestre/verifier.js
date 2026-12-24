// node jeu-orchestre/verifier.js : tire des milliers de questions des six jeux de l'orchestre et recompte la réponse. La cloche à trouver
// est sur l'écran, le grave est plus bas que l'aigu, ça monte quand on dit que ça monte, les rythmes se distinguent, les airs connus
// sont justes et les chansons du concert tombent en mesure. Sort avec le code 1 si quelque chose ne passe pas.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var source = fs.readFileSync(path.join(__dirname, 'index.html'), 'utf8').replace(/\r/g, '');
var n = 0, soucis = [];
function verif(ok, t) { n++; if (!ok && soucis.indexOf(t) < 0) soucis.push(t); }
function uniques(t) { return new Set(t).size === t.length; }
function somme(t) { return t.reduce(function (a, b) { return a + b; }, 0); }
function morceau(debut, fin) { var a = source.indexOf(debut), b = source.indexOf(fin, a); if (a < 0 || b < 0) { console.log('  ECHEC index.html a changé : je ne trouve plus « ' + (a < 0 ? debut : fin) + ' »'); process.exit(1); } return source.slice(a, b); }

// On prend dans la page les notes, les niveaux et le tirage des questions ; l'écran est remplacé par une boîte vide.
var graine = 777; function alea() { graine = (graine * 16807) % 2147483647; return graine / 2147483647; }
var Maths = {}; Object.getOwnPropertyNames(Math).forEach(function (k) { Maths[k] = Math[k]; }); Maths.random = alea;
var J = vm.runInNewContext('const $ = () => ({}); let G = null; const ask = () => {}; const ICO = {}; const sapinIco = 0, luneIco = 0;' + morceau('const NOTE =', 'const SHAPES') + morceau('const rnd =', 'function shade') + morceau('const JEUX =', 'const concertOuvert') +
  morceau('const B =', 'function startGame') + morceau('function question()', '// Voit-on la réponse') + morceau('const N = s', 'let player') + morceau('const lutinDe', 'function concert') +
  ';({ NOTE, JEUX, B, AIRS, DEF, CONSIGNE, ENCORE, TOLERANCE, CHANTS, partition, lutinDe, N, tirer: (id, level, round, last) => { G = { id, level, round, last }; question(); return { q: G.q, last: G.last }; } })', { Math: Maths });

/* les huit cloches : la gamme de do, du grave à l'aigu, une couleur chacune */
verif(J.NOTE.map(function (x) { return x.n; }).join(' ') === 'do ré mi fa sol la si do' && J.NOTE.map(function (x) { return x.m; }).join() === '60,62,64,65,67,69,71,72', 'les cloches ne font plus la gamme de do');
verif(uniques(J.NOTE.map(function (x) { return x.c; })), 'deux cloches ont la même couleur');

function phrase(t, ou, point) { verif(typeof t === 'string' && t.trim() === t && t.length > 2 && !/ {2}|\b(?:undefined|null|NaN)\b|�|[<>{}\\]| [!?;:»]|[^\s\u00a0][!?;]/.test(t) && (!point || /[.!?]$/.test(t)), ou + ' : texte vide ou signe étrange, « ' + t + ' »'); }
var GRAVE = 60, REPET = 600;
function suiteSure(e, q, ou) { verif(q.seq.every(function (i) { return e.indexOf(i) >= 0; }), ou + ' : une cloche à refaire n’est pas sur l’écran'); verif(q.seq.length === q.dur.length && q.seq.length >= 2 && q.dur.every(function (d) { return d >= .5 && d <= 4; }), ou + ' : une durée par note'); verif(uniques(q.seq) || new Set(q.seq).size >= 2, ou + ' : toujours la même cloche'); }
[4, 7].forEach(function (age) {
  verif(J.JEUX[age].length === 3 && uniques(J.JEUX[age].map(function (j) { return j[0]; })), age + ' ans : trois jeux différents');
  J.JEUX[age].forEach(function (j) {
    var id = j[0], d = J.DEF[id]; phrase(j[1], id); phrase(J.CONSIGNE[id], 'consigne ' + id, age === 4); if (age === 4) phrase(J.ENCORE[id], 'aide ' + id, true);
    if (!d) { verif(false, id + ' : aucun niveau'); return; } verif(d.rounds >= 3 && (!d.levels || d.levels.length === 3), id + ' : trois niveaux d’au moins trois questions');
    for (var L = 0; L < 3; L++) for (var r = 0; r < d.rounds; r++) {
      var ou = age + ' ans, « ' + j[1].replace('\u00a0', ' ') + ' », niveau ' + (L + 1) + ', question ' + (r + 1), last = null, vues = {}, reponses = {};
      for (var k = 0; k < (id === 'rythme' ? 1 : REPET); k++) {
        var x = J.tirer(id, L, r, last), q = x.q; if (id !== 'melodie') verif(x.last !== last, ou + ' : deux fois la même question de suite'); last = x.last; vues[last] = 1; reponses[q.a] = 1;
        if (id === 'qui') verif(d.levels[L].indexOf(q.a) >= 0 && uniques(d.levels[L]) && d.levels[L].length >= 3, ou + ' : le lutin à trouver n’est pas là');
        else if (id === 'haut') verif(q.a > 0 ? q.m >= GRAVE + 12 : q.m < GRAVE, ou + ' : ce son n’est pas franchement ' + (q.a > 0 ? 'aigu' : 'grave'));
        else if (id === 'suite') { suiteSure(d.levels[L].e, q, ou); verif(q.seq.length === d.levels[L].n[r] && q.seq.length <= 4, ou + ' : longueur'); }
        else if (id === 'melodie') { suiteSure(d.levels[L].e, q, ou); if (!q.nom) verif(q.seq.length === d.levels[L].r[r], ou + ' : longueur'); else phrase(q.nom, ou); }
        else if (id === 'sens') { verif([1, -1, 0].indexOf(q.a) >= 0 && (q.a !== 0 || L === 2), ou + ' : réponse sans bouton'); verif(q.ms.length >= 2 && q.ms.every(function (m, i) { return m >= 60 && m <= 84 && (!i || Math.sign(m - q.ms[i - 1]) === q.a); }), ou + ' : les notes ' + q.ms + ' ne vont pas dans le sens de la réponse'); }
        else if (id === 'rythme') {
          verif(q.on[0] === 0 && q.on.every(function (o, i) { return !i || o - q.on[i - 1] >= .5; }) && q.on.length >= 4, ou + ' : coups mal rangés ou trop serrés');
          verif(q.on.some(function (o, i) { return i > 1 && (o - q.on[i - 1]) !== (q.on[1] - q.on[0]); }) || q.on.length === 4, ou + ' : aucun rythme à reconnaître');
        }
      }
      if (/qui|haut|sens/.test(id)) { var attendues = id === 'qui' ? d.levels[L].length : id === 'haut' ? 2 : L === 2 ? 3 : 2; verif(Object.keys(reponses).length === attendues, ou + ' : une des réponses n’est jamais la bonne'); }
    }
    if (id === 'rythme') d.levels.forEach(function (l, L) { verif(uniques(l.map(String)), 'rythme, niveau ' + (L + 1) + ' : deux rythmes pareils'); verif(J.TOLERANCE[age][L] > .1 && J.TOLERANCE[age][L] <= .5, 'rythme : tolérance'); });
  });
});
Object.keys(J.DEF).forEach(function (id) { verif(J.JEUX[4].concat(J.JEUX[7]).some(function (j) { return j[0] === id; }), id + ' : jeu jamais proposé'); });

/* les airs connus, réécrits ici en notes : les premières de chaque chanson */
var AIR = { 'Frère Jacques': ['do ré mi do', 'sol la sol fa mi do'], 'Douce nuit': ['sol la sol mi'], 'Vive le vent': ['mi sol do ré mi'], 'Au clair de la lune': ['do do do ré mi ré'], 'Ah\u00a0! vous dirai-je, maman': ['do do sol sol la la sol'] };
Object.keys(J.AIRS).forEach(function (k) { var a = J.AIRS[k], s = a[1].map(function (i) { return J.NOTE[i].n; }).join(' '); verif((AIR[a[0]] || []).indexOf(s) >= 0, '« ' + a[0] + ' » : « ' + s + ' » n’est pas cet air'); verif(a[1].length === a[2].length, k + ' : une durée par note'); });

/* le grand concert : chaque mesure est pleine, l'accompagnement dure autant que la mélodie, et l'air commence comme il faut */
var DEBUT = { vent: 'E4 E4 E4 E4 E4 E4 E4 G4 C4 D4 E4', sapin: 'G3 C4 C4 C4 D4 E4 E4 E4', nuit: 'G4 A4 G4 E4 G4 A4 G4 E4 D5 D5 B4 C5 C5 G4' };
Object.keys(J.CHANTS).forEach(function (k) {
  var c = J.CHANTS[k], p = J.partition(c.mel), duree = somme(p.map(function (x) { return x[1]; })), notes = p.filter(function (x) { return x[0] !== null; }).map(function (x) { return x[0]; }); phrase(c.nom, k);
  verif(p.every(function (x) { return (x[0] === null || Number.isFinite(x[0])) && x[1] > 0; }), c.nom + ' : note illisible'); verif(notes.every(function (m) { return m >= 55 && m <= 79 && J.lutinDe(m) >= 0 && J.lutinDe(m) <= 7; }), c.nom + ' : note sans lutin');
  verif(DEBUT[k] && DEBUT[k].split(' ').every(function (s, i) { return J.N(s) === notes[i]; }), c.nom + ' : le début de l’air est faux');
  var t = 0, coupes = {}; p.forEach(function (x) { coupes[t] = 1; t += x[1]; }); for (var m = 0; m < duree; m += c.mes) verif(coupes[m], c.nom + ' : la mesure ' + (m / c.mes + 1) + ' ne tombe pas juste');
  verif(duree % c.mes === 0 && c.acc.split(' ').length === duree / c.mes, c.nom + ' : ' + duree / c.mes + ' mesures de mélodie, ' + c.acc.split(' ').length + ' d’accompagnement'); verif(c.bpm >= 60 && c.bpm <= 160, c.nom + ' : vitesse');
});

soucis.forEach(function (s) { console.log('  ECHEC ' + s); });
console.log(soucis.length ? soucis.length + ' erreur(s) sur ' + n + ' contrôles.' : 'Tout est bon : ' + n + ' contrôles.');
process.exit(soucis.length ? 1 : 0);
