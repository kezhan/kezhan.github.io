// node verifier.js : contrôle les règles des neuf jeux de la ludothèque et les trois adversaires de l'ordinateur.
//   1. des positions connues : chaque règle écrite dans regles.js est vérifiée sur un exemple ;
//   2. des centaines de parties jouées au hasard jusqu'au bout : jamais de coup interdit, la fin est toujours détectée,
//      rien ne se perd (graines, dominos, pions), et deux coups différents ne se jouent jamais par les mêmes touchers ;
//   3. les adversaires : le « réfléchi » bat le « très gentil », le « malin » est entre les deux, et tous répondent vite ;
//   4. les démonstrations des règles (demos.js) ne montrent que des coups permis.
// Sort avec un code d'erreur au moindre écart. Le jeu entier, joué dans un vrai navigateur : node outils/jouer.js
'use strict';
var R = require('./regles.js'), IA = require('./ia.js'), D = require('./demos.js');
var erreurs = 0, total = 0;
function dire(ok, texte) { total++; if (!ok) erreurs++; console.log((ok ? '  ok   ' : '  RATÉ ') + texte); }
function graine(a) { return function () { a |= 0; a = a + 0x6D2B79F5 | 0; var t = Math.imul(a ^ a >>> 15, 1 | a); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }; }
function photo(s) { return JSON.stringify(s, function (k, v) { return k.charAt(0) === '_' ? undefined : v; }); }
function meme(a, b) { return photo(a) === photo(b); }
function somme(t) { return t.reduce(function (a, b) { return a + b; }, 0); }
function suite(id, s, coups) { coups.forEach(function (c) { s = R[id].jouer(s, c); }); return s; }
function a(id, s, c) { return R[id].coups(s).some(function (x) { return meme(x, c); }); }

/* ═════════ 1. des positions connues ═════════ */
console.log('=== morpion ===');
(function () {
  var J = R.morpion, s = J.nouveau({});
  dire(J.coups(s).length === 9 && s.tour === 0, 'grille vide : 9 coups, Soleil commence');
  s = suite('morpion', s, [{ a: 0 }, { a: 3 }, { a: 1 }, { a: 4 }]);
  dire(!J.fin(s) && J.coups(s).length === 5, 'après 4 coups, la partie continue');
  var g = J.jouer(s, { a: 2 });
  dire(J.fin(g).gagnant === 0 && J.fin(g).ligne.join() === '0,1,2' && !J.coups(g).length, 'trois pions alignés : gagné, plus aucun coup');
  var nul = suite('morpion', J.nouveau({}), [0, 1, 2, 4, 3, 5, 7, 6, 8].map(function (i) { return { a: i }; }));
  dire(J.fin(nul).gagnant === -1, 'grille pleine sans alignement : égalité');
  dire(J.nouveau({ premier: 0, avantage: 1 }).tour === 1, 'coup de pouce : le joueur aidé commence');
})();

console.log('=== quatre en ligne ===');
(function () {
  var J = R.quatre, s = J.nouveau({});
  dire(J.coups(s).length === 7, 'grille vide : 7 colonnes');
  var v = suite('quatre', s, [3, 0, 3, 0, 3, 0].map(function (c) { return { c: c }; }));
  dire(!J.fin(v), 'trois pions empilés : pas encore gagné');
  v = J.jouer(v, { c: 3 });
  dire(J.fin(v).gagnant === 0 && J.fin(v).ligne.length === 4, 'quatre pions en colonne : gagné');
  var h = suite('quatre', s, [0, 0, 1, 1, 2, 2, 3].map(function (c) { return { c: c }; }));
  dire(J.fin(h).gagnant === 0, 'quatre pions en rangée : gagné');
  var d = suite('quatre', s, [0, 1, 1, 2, 2, 3, 2, 3, 3, 6, 3].map(function (c) { return { c: c }; }));
  dire(J.fin(d).gagnant === 0, 'quatre pions en diagonale : gagné');
  var p = suite('quatre', s, [0, 6, 0, 6, 0, 6, 1, 0, 1, 0, 1, 0].map(function (c) { return { c: c }; }));
  dire(p.h[0] === 6 && !a('quatre', p, { c: 0 }) && J.coups(p).length === 6, 'colonne pleine : on ne peut plus y jouer');
  dire(p.g[0] === 0 && p.g[7] === 0 && p.g[21] === 1, 'les pions tombent : le premier est tout en bas');
  var t = suite('quatre', J.nouveau({ avantage: 1, premier: 1 }), [0, 6, 1, 6, 2].map(function (c) { return { c: c }; }));
  dire(J.fin(t) && J.fin(t).gagnant === 1, 'coup de pouce : trois pions alignés suffisent au joueur aidé');
  var u = suite('quatre', J.nouveau({ avantage: 1, premier: 0 }), [0, 6, 1, 6, 2].map(function (c) { return { c: c }; }));
  dire(!J.fin(u), '… mais pas à l’autre');
})();

console.log('=== dames ===');
(function () {
  var J = R.dames, s = J.nouveau({});
  dire(s.b.filter(function (x) { return x === 1; }).length === 6 && s.b.filter(function (x) { return x === 3; }).length === 6, '6 pions chacun au départ');
  dire(J.coups(s).length === 5 && J.coups(s).every(function (c) { return c.ch[1] < c.ch[0]; }), 'Soleil a 5 premiers coups, tous vers le haut');
  function pos(o, tour) { var b = []; for (var i = 0; i < 36; i++) b.push(o[i] || 0); return { b: b, tour: tour || 0, n: 0, calme: 0, der: null, f: null }; }
  var p = pos({ 27: 1, 20: 3, 34: 1, 3: 3 });
  dire(J.coups(p).length === 1 && J.coups(p)[0].ch.join() === '27,13' && J.coups(p)[0].pris.join() === '20', 'prise obligatoire : seul le pion qui peut prendre a le droit de jouer');
  var r = pos({ 27: 1, 20: 3, 8: 3, 1: 0, 35: 1 });
  dire(J.coups(r).length === 1 && J.coups(r)[0].ch.join() === '27,13,3' && J.coups(r)[0].pris.join() === '20,8', 'rafle : on continue de prendre tant qu’on peut');
  var apres = J.jouer(r, J.coups(r)[0]);
  dire(apres.b[20] === 0 && apres.b[8] === 0 && apres.b[3] === 2 && apres.der.promu, 'les pions pris sont retirés, et le pion arrivé au fond devient une dame');
  var arr = pos({ 13: 1, 20: 3, 3: 3 });
  dire(J.coups(arr).every(function (c) { return !c.pris.length; }), 'un pion ne prend pas vers l’arrière');
  var dame = pos({ 13: 2, 20: 3, 3: 3 });
  dire(J.coups(dame).length === 1 && J.coups(dame)[0].pris.join() === '20', 'une dame prend aussi vers l’arrière');
  var libre = pos({ 14: 2, 0: 3 });
  dire(J.coups(libre).length === 4, 'une dame avance et recule d’une case : 4 coups au milieu du damier');
  var stop = pos({ 13: 1, 8: 3, 10: 3, 1: 0, 3: 0, 30: 3 });
  var pr = J.coups(stop).filter(function (c) { return c.ch.join() === '13,3'; })[0];
  dire(!!pr && pr.pris.length === 1, 'le pion promu en prenant s’arrête là');
  var b2 = pos({ 30: 1, 25: 3, 20: 3 });
  dire(!J.coups(b2).length && J.fin(b2).gagnant === 1, 'plus aucun coup possible : on a perdu');
  var seul = pos({ 30: 1 }, 1);
  dire(J.fin(seul).gagnant === 0, 'plus aucun pion : on a perdu');
  var c40 = pos({ 14: 2, 34: 4 }); c40.calme = 39; c40 = J.jouer(c40, J.coups(c40)[0]);
  dire(J.fin(c40) && J.fin(c40).gagnant === -1, '40 coups sans prise ni dame : égalité');
  var av = J.nouveau({ avantage: 0 });
  dire(av.b.filter(function (x) { return x === 3; }).length === 4 && av.b.filter(function (x) { return x === 1; }).length === 6, 'coup de pouce : l’autre joueur a deux pions de moins');
})();

console.log('=== Nim ===');
(function () {
  var J = R.nim, s = { n: 5, depart: 5, max: 3, tour: 0, der: 0, coupsJoues: 0 };
  dire(J.coups(s).length === 3, 'on peut prendre 1, 2 ou 3 cailloux');
  dire(J.coups({ n: 2, depart: 5, max: 3, tour: 0 }).length === 2, 'jamais plus qu’il n’en reste');
  var f = J.jouer({ n: 2, depart: 5, max: 3, tour: 1, coupsJoues: 0 }, { k: 2 });
  dire(J.fin(f).gagnant === 1 && !J.coups(f).length, 'qui prend le dernier caillou gagne');
  // la stratégie : laisser un multiple de 4. On le vérifie contre toutes les défenses.
  function gagne(n, tour, moi) {   // moi joue parfaitement, l'autre essaie tout
    if (n === 0) return tour !== moi;
    var ks = [1, 2, 3].filter(function (k) { return k <= n; });
    if (tour === moi) { var k = n % 4 || 1; return gagne(n - k, 1 - tour, moi); }
    return ks.every(function (k) { return gagne(n - k, 1 - tour, moi); });
  }
  var ok = true; for (var n = 1; n <= 20; n++) if (n % 4 && !gagne(n, 0, 0)) ok = false;
  dire(ok, 'laisser un multiple de 4 gagne toujours (tas de 1 à 20)');
  var bon = true; for (n = 5; n <= 20; n++) { if (n % 4 === 0) continue; var c = IA.choisir('nim', { n: n, depart: n, max: 3, tour: 0, der: 0, coupsJoues: 0 }, 3, graine(n)); if ((n - c.k) % 4) bon = false; }
  dire(bon, 'le réfléchi laisse toujours un multiple de 4 quand il le peut');
  var tas = true; for (var g = 0; g < 200; g++) { var x = J.nouveau({ rng: graine(g), avantage: g % 2 }); if (x.n % 4 === 0 || x.tour !== g % 2 || x.n < 12 || x.n > 18) tas = false; }
  dire(tas, 'coup de pouce : le joueur aidé commence sur un tas gagnant');
})();

console.log('=== awalé ===');
(function () {
  var J = R.awale, s = J.nouveau({});
  dire(somme(s.t) === 48 && J.coups(s).length === 6, '48 graines, 6 coups possibles');
  var x = J.jouer(s, { a: 2 });
  dire(x.t.join() === '4,4,0,5,5,5,5,4,4,4,4,4' && x.tour === 1, 'on sème une graine par trou, en tournant');
  function pos(t, tour, gr) { return { t: t, gr: gr || [0, 0], total: somme(t) + somme(gr || [0, 0]), tour: tour || 0, n: 0, der: null, f: null }; }
  var p = J.jouer(pos([0, 0, 0, 0, 0, 2, 1, 2, 5, 5, 5, 5]), { a: 5 });
  dire(p.gr[0] === 5 && p.t[6] === 0 && p.t[7] === 0, 'la dernière graine fait 3, le trou d’avant fait 2 : on récolte les deux (5 graines)');
  var q = J.jouer(pos([0, 0, 0, 0, 0, 2, 1, 3, 5, 5, 5, 5]), { a: 5 });
  dire(q.gr[0] === 0 && q.t[7] === 4, 'un trou qui fait 4 ne se récolte pas');
  var chez = J.jouer(pos([0, 0, 1, 1, 0, 0, 5, 5, 5, 5, 5, 5]), { a: 2 });
  dire(chez.gr[0] === 0 && chez.t[3] === 2, 'on ne récolte jamais dans sa propre rangée');
  var tour = J.jouer(pos([0, 0, 0, 0, 0, 12, 1, 1, 1, 1, 1, 1, ]), { a: 5 });
  dire(tour.t[5] === 0 && tour.t[4] === 1 && tour.gr[0] === 3 && tour.t[6] === 0 && somme(tour.t) + somme(tour.gr) === 18, 'avec 12 graines ou plus, on saute le trou de départ (la 12e graine fait 3 chez l’autre : récoltée)');
  var faim = pos([1, 0, 0, 0, 2, 1, 0, 0, 0, 0, 0, 0], 0, [20, 24]);
  dire(J.coups(faim).map(function (c) { return c.a; }).join() === '4,5', 'l’adversaire n’a plus de graines : on doit le nourrir');
  var tout = J.jouer(pos([0, 0, 0, 0, 0, 2, 1, 2, 0, 0, 0, 0], 0, [20, 20]), { a: 5 });
  dire(tout.gr[0] === 20 && tout.t[6] === 2 && tout.t[7] === 3, 'une récolte qui prendrait tout à l’adversaire ne compte pas');
  var sec = J.jouer(pos([1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1], 1, [22, 24]), { a: 11 });
  dire(sec.f && sec.f.partage && sec.f.greniers.join() === '24,24' && sec.f.gagnant === -1, 'plus personne ne peut jouer : chacun garde les graines de sa rangée');
  var gg = J.jouer(pos([0, 0, 0, 0, 0, 1, 2, 4, 4, 4, 4, 4], 0, [23, 2]), { a: 5 });
  dire(gg.f && gg.f.gagnant === 0 && gg.gr[0] === 26, 'plus de la moitié des graines : gagné');
  dire(J.nouveau({ avantage: 1 }).gr.join() === '0,4' && J.nouveau({ avantage: 1 }).total === 52, 'coup de pouce : 4 graines d’avance dans le grenier');
})();

console.log('=== moulin ===');
(function () {
  var J = R.moulin, s = J.nouveau({}), ok = true, i;
  dire(J.coups(s).length === 24 && J.phase(s, 0) === 'pose', '24 points libres pour poser le premier pion');
  for (i = 0; i < 24; i++) J.VOISINS[i].forEach(function (v) { if (J.VOISINS[v].indexOf(i) < 0) ok = false; });
  dire(ok && somme(J.VOISINS.map(function (v) { return v.length; })) === 64, 'les traits du plateau vont dans les deux sens (32 traits)');
  ok = true; J.MOULINS.forEach(function (m) { if (J.VOISINS[m[0]].indexOf(m[1]) < 0 || J.VOISINS[m[1]].indexOf(m[2]) < 0) ok = false; var x = J.XY[m[0]], y = J.XY[m[2]]; if (x[0] !== y[0] && x[1] !== y[1]) ok = false; });
  dire(ok && J.MOULINS.length === 16, '16 moulins possibles, chacun sur un trait droit');
  var m = suite('moulin', s, [{ de: -1, a: 0, x: -1 }, { de: -1, a: 3, x: -1 }, { de: -1, a: 1, x: -1 }, { de: -1, a: 4, x: -1 }]);
  var c = J.coups(m).filter(function (x) { return x.a === 2; });
  dire(c.length === 2 && c.every(function (x) { return x.x === 3 || x.x === 4; }), 'un moulin : on retire un pion adverse');
  var m2 = suite('moulin', m, [{ de: -1, a: 23, x: -1 }, { de: -1, a: 5, x: -1 }, { de: -1, a: 22, x: -1 }, { de: -1, a: 20, x: -1 }]);
  var c2 = J.coups(m2).filter(function (x) { return x.a === 21; });
  dire(c2.length === 1 && c2[0].x === 20, 'on ne retire pas un pion d’un moulin s’il en reste un ailleurs');
  function pos(o, tour) { var p = [], r = [0, 0]; for (var i = 0; i < 24; i++) { p.push(o[i] === undefined ? -1 : o[i]); if (o[i] !== undefined) r[o[i]]++; } return { p: p, main: [0, 0], reste: r, tour: tour || 0, n: 30, calme: 0, der: null, f: null }; }
  var tousPris = pos({ 0: 0, 1: 0, 9: 0, 3: 1, 4: 1, 5: 1, 23: 0, 14: 0 });
  var c3 = J.coups(tousPris).filter(function (x) { return x.de === 14 && x.a === 2; });
  dire(c3.length === 3, 's’ils sont tous dans un moulin, on peut retirer n’importe lequel');
  var g = pos({ 0: 0, 1: 0, 14: 0, 21: 0, 3: 1, 4: 1, 10: 1, 16: 1 });
  dire(J.phase(g, 0) === 'glisse' && J.coups(g).every(function (x) { return J.VOISINS[x.de].indexOf(x.a) >= 0; }), 'pions posés : on glisse vers un point voisin');
  var v = pos({ 0: 0, 1: 0, 14: 0, 3: 1, 4: 1, 10: 1, 16: 1 });
  dire(J.phase(v, 0) === 'vol' && J.coups(v).filter(function (x) { return x.de === 0; }).length >= 17, 'avec trois pions, on saute où on veut');
  var fin = J.jouer(pos({ 0: 0, 1: 0, 14: 0, 21: 0, 3: 1, 4: 1, 10: 1 }), { de: 14, a: 2, x: 3 });
  dire(fin.f && fin.f.gagnant === 0, 'il ne reste que deux pions à l’adversaire : gagné');
  var bl = pos({ 0: 1, 1: 0, 9: 0, 21: 1, 22: 0, 10: 0, 2: 1, 14: 0, 23: 1, 13: 0 }, 1);
  dire(!J.coups(bl).length && J.fin(bl).gagnant === 0, 'plus aucun pion ne peut bouger : perdu');
  dire(J.nouveau({ avantage: 0 }).main.join() === '9,7', 'coup de pouce : l’autre joueur n’a que 7 pions');
})();

console.log('=== mémoire ===');
(function () {
  var J = R.memoire, s4 = J.nouveau({ age: '4', rng: graine(1) }), s7 = J.nouveau({ age: '7', rng: graine(2) });
  function paires(s) { var n = {}; s.c.forEach(function (m) { n[m] = (n[m] || 0) + 1; }); return Object.keys(n).every(function (k) { return n[k] === 2; }) ? Object.keys(n).length : -1; }
  dire(s4.c.length === 12 && paires(s4) === 6 && s7.c.length === 20 && paires(s7) === 10, '6 paires à 4 ans, 10 paires à 7 ans, chaque image exactement deux fois');
  var s = { c: [0, 1, 0, 1], e: [0, 0, 0, 0], vu: [0, 0, 0, 0], o: -1, rate: null, tour: 0, sc: [0, 0], bonus: [0, 0], n: 0, der: -1 };
  var x = J.jouer(s, { a: 0 });
  dire(x.o === 0 && x.tour === 0 && !a('memoire', x, { a: 0 }) && J.coups(x).length === 3, 'une carte retournée : au même joueur d’en choisir une autre');
  var y = J.jouer(x, { a: 1 });
  dire(y.tour === 1 && y.rate.join() === '0,1' && y.o === -1 && y.sc.join() === '0,0' && J.coups(y).length === 4, 'deux cartes différentes : elles sont reposées, à l’autre de jouer');
  var z = J.jouer(x, { a: 2 });
  dire(z.tour === 0 && z.sc.join() === '1,0' && z.e.join() === '1,0,1,0' && J.coups(z).length === 2, 'deux cartes pareilles : gagnées, et on rejoue');
  var f = suite('memoire', z, [{ a: 1 }, { a: 3 }]);
  dire(J.fin(f).gagnant === 0 && J.fin(f).points.join() === '2,0', 'toutes les paires trouvées : gagne qui en a le plus');
  var b = J.nouveau({ age: '7', avantage: 1, rng: graine(3) });
  dire(b.bonus.join() === '0,2' && J.nouveau({ age: '4', avantage: 0 }).bonus.join() === '1,0', 'coup de pouce : une paire d’avance à 4 ans, deux à 7 ans');
})();

console.log('=== dominos ===');
(function () {
  var J = R.dominos, s7 = J.nouveau({ age: '7', rng: graine(1) }), s4 = J.nouveau({ age: '4', rng: graine(1) });
  dire(s7.mains[0].length === 7 && s7.mains[1].length === 7 && s7.pioche.length === 14, 'double-six : 28 dominos, 7 chacun, 14 à la pioche');
  dire(s4.mains[0].length === 5 && s4.mains[1].length === 5 && s4.pioche.length === 5, 'double-quatre : 15 dominos, 5 chacun, 5 à la pioche');
  dire(J.coups(s7).length === 7, 'le premier joueur pose le domino qu’il veut');
  function pos(m0, m1, ch, pioche, tour) { return { max: 6, mains: [m0, m1], pioche: pioche || [], ch: ch, tour: tour || 0, passes: 0, n: 0, der: null }; }
  var p = pos([[1, 2], [5, 6], [3, 3]], [[0, 0]], [[2, 4], [4, 3]], [[6, 6]]);
  dire(photo(J.coups(p)) === photo([{ d: 0, cote: 'g' }, { d: 2, cote: 'd' }]), 'seuls les dominos qui portent le nombre d’un bout peuvent être posés');
  var g = J.jouer(p, { d: 0, cote: 'g' });
  dire(photo(g.ch) === '[[1,2],[2,4],[4,3]]' && g.mains[0].length === 2, 'le domino se tourne pour que les nombres pareils se touchent');
  var q = pos([[5, 6]], [[0, 0]], [[2, 4], [4, 3]], [[1, 1], [3, 5]]);
  dire(photo(J.coups(q)) === '[{"pioche":true}]', 'rien à poser : on pioche');
  var q2 = J.jouer(q, { pioche: true });
  dire(q2.tour === 0 && q2.mains[0].length === 2 && q2.pioche.length === 1 && photo(J.coups(q2)) === photo([{ d: 1, cote: 'd' }]), 'après la pioche, c’est encore à soi : on pose si on peut');
  var r = pos([[5, 6]], [[0, 0]], [[2, 4], [4, 3]], []);
  dire(photo(J.coups(r)) === '[{"passe":true}]', 'pioche vide : on passe');
  var r2 = suite('dominos', r, [{ passe: true }, { passe: true }]);
  dire(J.fin(r2).gagnant === 1 && J.fin(r2).bloque && J.fin(r2).points.join() === '11,0', 'tout le monde est bloqué : gagne qui garde le moins de points');
  var w = J.jouer(pos([[3, 6]], [[0, 0]], [[2, 4], [4, 3]], []), { d: 0, cote: 'd' });
  dire(J.fin(w).gagnant === 0, 'dernier domino posé : gagné');
  var deux = pos([[2, 3]], [[0, 0], [0, 1]], [[2, 4], [4, 3]], []);
  dire(J.coups(deux).length === 2 && J.touches(deux, J.coups(deux)[0]).length === 2 && J.touches(p, J.coups(p)[0]).length === 1, 'un domino qui va aux deux bouts : il faut choisir le bout');
  var av = J.nouveau({ age: '7', avantage: 0, rng: graine(5) });
  dire(av.mains[0].length === 7 && av.mains[1].length === 9, 'coup de pouce : l’autre joueur a deux dominos de plus');
})();

console.log('=== petits chevaux ===');
(function () {
  var J = R.chevaux, un = function () { return 0; };
  function pos(ch, tour, de, piste) { return { piste: piste || 24, ch: ch, tour: tour || 0, de: de, n: 0, der: null }; }
  dire(J.nouveau({ age: '4' }).piste === 16 && J.nouveau({ age: '7' }).piste === 24, 'piste de 16 cases à 4 ans, de 24 cases à 7 ans');
  var s = pos([[-1, -1], [-1, -1]], 0, 4);
  dire(J.coups(s).length === 1, 'deux chevaux à l’écurie : un seul coup, sortir un cheval');
  var x = J.jouer(s, J.coups(s)[0], un);
  dire(x.ch[0][0] === 3 && x.tour === 1 && x.de === 1, 'avec un 4, le cheval sort et s’arrête sur la 4e case ; à l’autre de jouer');
  var six = J.jouer(pos([[2, -1], [-1, -1]], 0, 6), { c: 0 }, un);
  dire(six.ch[0][0] === 8 && six.tour === 0, 'un 6 : on rejoue');
  var pris = J.jouer(pos([[10, -1], [1, -1]], 0, 3), { c: 0 }, un);
  dire(pris.ch[0][0] === 13 && pris.ch[1][0] === -1 && pris.der.pris === 0, 'tomber sur un cheval adverse le renvoie à l’écurie (case 13 de Soleil = case 1 de Lune)');
  var soi = pos([[2, 5], [-1, -1]], 0, 3);
  dire(photo(J.coups(soi)) === '[{"c":1}]', 'on ne s’arrête pas sur son propre cheval');
  dire(photo(J.coups(pos([[1, 4], [-1, -1]], 0, 3)).concat(J.coups(pos([[4, 24], [-1, -1]], 0, 3)))) === '[{"c":1},{"c":0}]', 'un cheval arrivé ne bouge plus');
  dire(photo(J.coups(pos([[-1, 2], [-1, -1]], 0, 3))) === '[{"c":1}]', 'le cheval qui sort ne peut pas se poser sur son frère');
  var arrive = J.jouer(pos([[22, 24], [3, 4]], 0, 5), { c: 0 }, un);
  dire(arrive.ch[0][0] === 24 && J.fin(arrive).gagnant === 0 && !J.coups(arrive).length, 'les deux chevaux ont fini leur tour de piste : gagné (pas besoin du nombre exact)');
  dire(photo(J.coups({ piste: 24, ch: [[24, 24], [0, 0]], tour: 0, de: 3 })) === '[]', 'partie finie : plus aucun coup');
  dire(photo(J.coups({ piste: 24, ch: [[0, 4], [-1, -1]], tour: 0, de: 4 })) === '[{"c":1}]' && photo(J.coups({ piste: 24, ch: [[-1, 3], [5, 9]], tour: 0, de: 4 })) === '[{"c":1}]', 'si un cheval est bloqué, l’autre joue');
  dire(photo(J.coups({ piste: 24, ch: [[0, 4], [-1, -1]], tour: 0, de: 4 }).concat(J.coups({ piste: 24, ch: [[20, 24], [-1, -1]], tour: 0, de: 4 }))) === '[{"c":1},{"c":0}]' && photo(J.coups({ piste: 24, ch: [[1, 24], [-1, -1]], tour: 0, de: 2 })) === '[{"c":0}]', 'aucun cheval ne peut bouger seulement si la case est prise par son frère');
  dire(photo(J.coups({ piste: 24, ch: [[0, 4], [5, 9]], tour: 0, de: 4 }).filter(function (c) { return c.passe; })) === '[]' && photo(J.coups({ piste: 24, ch: [[-1, 3], [5, 9]], tour: 0, de: 4 })) === '[{"c":1}]', 'on ne passe que si rien ne peut bouger');
  var pp = J.jouer({ piste: 24, ch: [[-1, 3], [-1, -1]], tour: 0, de: 4, n: 0 }, { passe: true }, un);
  dire(pp.tour === 1 && pp.ch[0].join() === '-1,3', 'passer ne change rien sur la piste');
  var av = J.nouveau({ age: '7', avantage: 1 });
  dire(av.ch[1][0] === 8 && av.ch[0][0] === -1, 'coup de pouce : un cheval déjà en route');
})();

/* ═════════ 2. des parties entières au hasard ═════════ */
console.log('=== parties au hasard : jamais de coup interdit, la fin est toujours détectée ===');
var BORNE = { morpion: 9, quatre: 42, dames: 400, nim: 18, awale: 260, moulin: 900, memoire: 600, dominos: 120, chevaux: 900 };
function controle(id, s) {   // ce qui ne doit jamais se perdre
  var i, n;
  if (id === 'awale') return s.f && s.f.partage ? somme(s.f.greniers) === s.total : somme(s.t) + somme(s.gr) === s.total;
  if (id === 'dominos') {
    var vus = {}; n = 0;
    s.mains[0].concat(s.mains[1], s.pioche, s.ch).forEach(function (d) { vus[Math.min(d[0], d[1]) + '-' + Math.max(d[0], d[1])] = 1; n++; });
    for (i = 1; i < s.ch.length; i++) if (s.ch[i - 1][1] !== s.ch[i][0]) return false;
    return n === (s.max + 1) * (s.max + 2) / 2 && Object.keys(vus).length === n;
  }
  if (id === 'moulin') return [0, 1].every(function (j) { return s.p.filter(function (x) { return x === j; }).length === s.reste[j]; });
  if (id === 'quatre') return s.g.every(function (x, k) { return x < 0 || k < 7 || s.g[k - 7] >= 0; }) && somme(s.h) === s.n;
  if (id === 'dames') return s.b.every(function (x, k) { return !x || (Math.floor(k / 6) + k % 6) % 2 === 1; }) && s.b.every(function (x, k) { return !(x === 1 && k < 6) && !(x === 3 && k >= 30); });
  if (id === 'memoire') return s.e.filter(function (x) { return x; }).length === 2 * (s.sc[0] + s.sc[1]);
  if (id === 'chevaux') return s.de >= 1 && s.de <= 6 && [0, 1].every(function (j) { return s.ch[j][0] < 0 || s.ch[j][0] >= s.piste || s.ch[j][0] !== s.ch[j][1]; }) &&
    !s.ch[0].some(function (p) { return p >= 0 && p < s.piste && s.ch[1].some(function (q) { return q >= 0 && q < s.piste && R.chevaux.caseDe(s, 0, p) === R.chevaux.caseDe(s, 1, q); }); });
  return true;
}
R.LISTE.forEach(function (id) {
  var J = R[id], parties = 0, coupsJoues = 0, pb = '', gagne = [0, 0, 0], plusLongue = 0;
  for (var g = 0; g < 300 && !pb; g++) {
    var rng = graine(1000 + g), o = { age: g % 2 ? '4' : '7', premier: (g >> 1) % 2, avantage: (g % 5) - 1 > 1 ? -1 : (g % 5) - 1, rng: rng };
    var s = J.nouveau(o), n = 0;
    while (!pb) {
      var f = J.fin(s), cs = J.coups(s);
      if (!controle(id, s)) { pb = 'quelque chose s’est perdu au coup ' + n; break; }
      if (f) { if (cs.length) pb = 'partie finie mais il reste des coups'; gagne[f.gagnant < 0 ? 2 : f.gagnant]++; break; }
      if (!cs.length) { pb = 'aucun coup et pas de fin (coup ' + n + ')'; break; }
      if (s.tour !== 0 && s.tour !== 1) { pb = 'tour inconnu'; break; }
      // deux coups différents ne doivent jamais demander les mêmes touchers, ni l'un être le début de l'autre
      var cles = cs.map(function (c) { return J.touches(s, c).join(' ') + ' '; });
      for (var i = 0; i < cles.length && !pb; i++) for (var k = 0; k < cles.length; k++) if (i !== k && cles[k].indexOf(cles[i]) === 0) { pb = 'touchers ambigus : « ' + cles[i] + '» et « ' + cles[k] + '»'; break; }
      var avant = photo(s), c = cs[Math.floor(rng() * cs.length)], ns = J.jouer(s, c, rng);
      if (photo(s) !== avant) { pb = 'jouer() a modifié la position'; break; }
      s = ns; n++; coupsJoues++;
      if (n > BORNE[id]) { pb = 'partie sans fin (' + n + ' coups)'; break; }
    }
    parties++; if (n > plusLongue) plusLongue = n;
  }
  dire(!pb, id + ' : ' + parties + ' parties, ' + coupsJoues + ' coups, la plus longue ' + plusLongue + ' ; Soleil ' + gagne[0] + ', Lune ' + gagne[1] + ', égalités ' + gagne[2] + (pb ? ' → ' + pb : ''));
});

/* ═════════ 3. les adversaires ═════════ */
console.log('=== l’ordinateur : le réfléchi bat le très gentil, et répond vite ===');
function match(id, na, nb, parties, ms) {
  var J = R[id], r = { a: 0, b: 0, nul: 0, lent: 0, illegal: 0 };
  for (var g = 0; g < parties; g++) {
    var rng = graine(7000 + g * 13), qui = g % 2, s = J.nouveau({ age: '7', premier: g % 2 ^ ((g >> 1) % 2), rng: rng }), n = 0;   // qui : le joueur tenu par « a »
    while (!J.fin(s) && n++ < 1200) {
      var t = Date.now(), c = IA.choisir(id, s, s.tour === qui ? na : nb, rng, ms), d = Date.now() - t;
      if (d > r.lent) r.lent = d;
      if (!c || !a(id, s, c)) { r.illegal++; break; }
      s = J.jouer(s, c, rng);
    }
    var f = J.fin(s);
    if (!f || f.gagnant < 0) r.nul++; else if (f.gagnant === qui) r.a++; else r.b++;
  }
  return r;
}
//            jeu, parties, part minimale de victoires du réfléchi contre le gentil (les jeux de dés et de pioche ont leur part de chance)
[['morpion', 60, 0.6], ['quatre', 40, 0.9], ['dames', 30, 0.9], ['nim', 60, 0.8], ['awale', 30, 0.9], ['moulin', 16, 0.85],
  ['memoire', 100, 0.9], ['dominos', 400, 0.56], ['chevaux', 400, 0.56]].forEach(function (t) {
  var id = t[0], n = t[1], r = match(id, 3, 1, n, 25), m = match(id, 2, 1, Math.min(n, 100), 25), h = match(id, 3, 2, Math.min(n, 100), 25);
  dire(r.a / n >= t[2] && !r.illegal, id + ' : réfléchi contre très gentil ' + r.a + ' victoires, ' + r.b + ' défaites, ' + r.nul + ' égalités sur ' + n + ' (au moins ' + Math.round(t[2] * 100) + ' %)');
  dire(m.a >= m.b && !m.illegal && h.a >= h.b && !h.illegal, id + ' : malin contre très gentil ' + m.a + '-' + m.b + ', réfléchi contre malin ' + h.a + '-' + h.b);
  dire(r.lent < 300 && m.lent < 300 && h.lent < 300, id + ' : réponse la plus lente ' + Math.max(r.lent, m.lent, h.lent) + ' ms');
});
(function () {
  // au morpion, une partie parfaite finit par une égalité : le réfléchi doit donc se tromper parfois, sinon sa troisième étoile est
  // impossible. Un joueur qui suit le conseil ne perd jamais, et gagne de temps en temps.
  var J = R.morpion, gagnees = 0, perdues = 0;
  for (var p = 0; p < 120; p++) {
    var m = J.nouveau({ premier: p % 2 }), h = graine(300 + p);
    while (!J.fin(m)) m = J.jouer(m, m.tour === 0 ? IA.conseil('morpion', m, 40) : IA.choisir('morpion', m, 3, h, 25));
    if (J.fin(m).gagnant === 0) gagnees++; else if (J.fin(m).gagnant === 1) perdues++;
  }
  dire(perdues === 0 && gagnees >= 10 && gagnees <= 70, 'morpion : qui suit le conseil ne perd jamais contre le réfléchi (' + perdues + ' sur 120) et le bat ' + gagnees + ' fois : la troisième étoile est possible');
  // le très gentil laisse vraiment gagner : un joueur qui prend les gains et pare les menaces (niveau 2) le bat la plupart du temps
  var q = match('quatre', 2, 1, 60, 25);
  dire(q.a >= 45, 'quatre en ligne : un joueur attentif bat le très gentil ' + q.a + ' fois sur 60');
  // le conseil est toujours un coup permis
  var ok = true;
  R.LISTE.forEach(function (id) { for (var g = 0; g < 20; g++) { var s = R[id].nouveau({ age: g % 2 ? '4' : '7', rng: graine(g) }), rng = graine(50 + g), n = 0; while (!R[id].fin(s) && n++ < 30) { var c = IA.conseil(id, s, 30); if (!a(id, s, c)) ok = false; var cs = R[id].coups(s); s = R[id].jouer(s, cs[Math.floor(rng() * cs.length)], rng); } } });
  dire(ok, '« montre-moi un bon coup » propose toujours un coup permis, dans les neuf jeux');
})();

/* ═════════ 3 bis. l'étagère difficile : la championne et les problèmes ═════════ */
console.log('=== l’étagère difficile ===');
[['quatre', 16], ['dames', 14], ['awale', 12], ['moulin', 8], ['nim', 20], ['dominos', 60]].forEach(function (t) {
  var r = match(t[0], 4, 3, t[1], 45);   // ici, tous deux ont le même temps
  dire(!r.illegal && r.a >= r.b - (t[0] === 'dominos' ? 10 : 2), t[0] + ' : championne contre réfléchi ' + r.a + '-' + r.b + ', ' + r.nul + ' égalités, réponse la plus lente ' + r.lent + ' ms');
});
(function () {
  var J = R.nim, bon = true, vus = {};
  for (var g = 0; g < 300; g++) { var s = J.nouveau({ age: '9', premier: g % 2, rng: graine(g) }); vus[s.max] = 1; if ((s.n % (s.max + 1) !== 0) !== (s.tour === 0) || s.n < 12 || s.n > 24) bon = false; }
  dire(bon && Object.keys(vus).join() === '3,4,5', 'Nim difficile : de 3 à 5 cailloux permis, et Soleil peut toujours gagner');
})();
(function () {
  var PB = require('./problemes.js');
  // un calcul indépendant de celui du jeu : on énumère toutes les suites, sans élagage, et on rend le nombre de coups du gain forcé
  function duree(J, s, max) {
    var f = J.fin(s), cs, i, d, m; if (f) return f.gagnant === 0 ? 0 : Infinity; if (max < 0) return Infinity;
    cs = J.coups(s); m = s.tour === 0 ? Infinity : 0;
    if (s.tour === 0 && !max) return Infinity;
    for (i = 0; i < cs.length; i++) { d = duree(J, J.jouer(s, cs[i]), s.tour === 0 ? max - 1 : max); if (s.tour === 0) m = Math.min(m, d + 1); else { m = Math.max(m, d); if (m === Infinity) break; } }
    return m;
  }
  Object.keys(PB.LISTE).forEach(function (id) {
    var J = R[id], pb = '', lent = 0;
    PB.LISTE[id].forEach(function (q, k) {
      var s = PB.etat(id, k), ou = ' problème ' + (k + 1), t, bons, x, n, tours;
      if (id === 'nim') { bons = J.coups(s).filter(function (c) { return (s.n - c.k) % (s.max + 1) === 0; }); if (s.n > 24) pb = ou + ' : trop de cailloux'; }
      else {
        bons = J.coups(s).filter(function (c) { return duree(J, J.jouer(s, c), q.n - 1) <= q.n - 1; });
        if (duree(J, s, q.n) !== q.n) pb = ou + ' : ne se gagne pas exactement en ' + q.n;
        if (id === 'awale' && somme(q.p) !== 48) pb = ou + ' : il manque des graines';
        if (id === 'quatre') for (var c = 0; c < 7; c++) for (var r = 1; r < 6; r++) if (s.g[r * 7 + c] >= 0 && s.g[(r - 1) * 7 + c] < 0) pb = ou + ' : un pion flotte';
      }
      if (bons.length !== 1) pb = ou + ' : ' + bons.length + ' bons premiers coups';
      if (JSON.stringify(PB.bons(id, s, q.n)) !== JSON.stringify(bons)) pb = ou + ' : le jeu ne reconnaît pas le bon coup';
      // Reine répond toujours un coup permis ; après chaque mauvais premier coup, sa réponse empêche vraiment le gain
      J.coups(s).forEach(function (c) { x = J.jouer(s, c); if (J.fin(x)) return; t = Date.now(); var rep = PB.reponse(id, x, q.n - 1); lent = Math.max(lent, Date.now() - t); if (!a(id, x, rep)) pb = ou + ' : réponse interdite'; else if (JSON.stringify(c) !== JSON.stringify(bons[0]) && PB.gagne(id, J.jouer(x, rep), q.n - 1)) pb = ou + ' : la réponse ne montre pas l’erreur'; });
      for (x = s, n = q.n, tours = 0; !J.fin(x) && tours++ < 40;) { if (x.tour === 0) { x = J.jouer(x, PB.bons(id, x, n)[0]); n--; } else x = J.jouer(x, PB.reponse(id, x, n)); }
      if (!J.fin(x) || J.fin(x).gagnant !== 0) pb = ou + ' : la solution ne va pas au bout';
    });
    dire(!pb && PB.LISTE[id].length === 6 && lent < 300, id + ' : 6 problèmes, une seule clé chacun, réponse en ' + lent + ' ms' + (pb ? ' →' + pb : ''));
  });
})();

/* ═════════ 4. les démonstrations ═════════ */
console.log('=== les démonstrations des règles ===');
R.LISTE.forEach(function (id) {
  ['4', '7', '9'].forEach(function (age) {
    if (D.AGES[id].indexOf(age) < 0) return;
    var d = D.demo(id, age), s = d.s, pb = '', n = 0;
    d.pas.forEach(function (p, i) {
      if (pb) return;
      if (!p.t || p.t.length > 150) pb = 'pas ' + (i + 1) + ' : texte absent ou trop long';
      if (p.s) s = p.s;
      if (p.c) { if (!a(id, s, p.c)) pb = 'pas ' + (i + 1) + ' : coup interdit ' + JSON.stringify(p.c); else { s = R[id].jouer(s, p.c, function () { return (p.de || 1) / 6 - 0.01; }); n++; } }
    });
    if (!pb && d.pas.length < 3) pb = 'moins de 3 pas';
    if (!pb && d.fin && !R[id].fin(s)) pb = 'la démonstration annonce une fin de partie qui n’arrive pas';
    dire(!pb, id + ' à ' + age + ' ans : ' + d.pas.length + ' pas, ' + n + ' coups montrés' + (pb ? ' → ' + pb : ''));
  });
});

console.log(erreurs ? '\n' + erreurs + ' contrôle(s) raté(s) sur ' + total : '\nTout est bon : ' + total + ' contrôles.');
process.exit(erreurs ? 1 : 0);
