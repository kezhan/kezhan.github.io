// The puzzle garden, school steps (K52): ★ nursery, then one step per primary year. This file holds the new flower beds, the
// order of the beds of each step, and the makers and solvers of the new kinds of puzzle (annees-jeux.js draws them).
// The old beds keep their place in the saved lists (4: nursery list, 7: older list): new ones are only ever added at the end.
(function (racine) {
  'use strict';
  var node = typeof module !== 'undefined' && module.exports, L = node ? require('./logique.js') : racine.Logique, N = node ? require('./niveaux.js') : racine.Niveaux;
  var ent = L.ent, melange = L.melange;
  function un(rnd, l) { return l[ent(rnd, l.length)]; }

  // ---------- the new beds ----------
  N.plus4 = [                                                                                     // 12 and after, in the list « 4 »
    { type: 'collier', nom: 'La guirlande', motifs: ['01', '01', '011'], long: 9, trous: 3, manches: 2 },
    { type: 'cerceaux', nom: 'Le cerceau', cercles: 1, sortes: ['c', 'f'], pieces: 5, manches: 2 },
    { type: 'file', nom: 'La file', n: 3, types: ['oui', 'gauche', 'avant'], min: 2, max: 2, maxOui: 1, manches: 2 },
    { type: 'collier', nom: 'La perle de trop', mode: 'erreur', motifs: ['01', '011', '001', '012'], long: 10, manches: 2 },
    { type: 'grandit', nom: 'Les tours qui grandissent', manches: 2, reglages: [{ figures: ['tour'] }, { figures: ['escalier', 'tour2'] }] },
    { type: 'cerceaux', nom: 'Dedans ou dehors ?', cercles: 1, sortes: ['f', 't', 'c'], non: 1, pieces: 6, manches: 2 },
    { type: 'pots', nom: 'La pile de pots', manches: 2, reglages: [{ n: 2 }, { n: 3 }] },
    { type: 'collier', nom: 'Le même collier, autrement', mode: 'traduire', motifs: ['011', '001', '0110', '012'], long: 8 }
  ];
  N.plus7 = [                                                                                     // 24 and after, in the list « 7 »
    { type: 'cerceaux', nom: 'Les deux cerceaux', cercles: 2, sortes: ['f', 'c', 't'], pieces: 7, manches: 2 },
    { type: 'file', nom: 'La file des quatre', n: 4, types: ['gauche', 'avant', 'voisin', 'non'], min: 2, max: 4, maxOui: 0, varie: 2, manches: 2 },
    { type: 'pots', nom: 'Les pots mélangés', n: 3, mele: 5, manches: 2 },
    { type: 'grandit', nom: 'Le motif qui grandit', manches: 2, reglages: [{ figures: ['equerre', 'te'] }, { figures: ['croix', 'escalier'] }] },
    { type: 'tous', nom: 'Combien de tenues ?', manches: 2, reglages: [{ sorte: 'tenues', a: 2, b: 3 }, { sorte: 'tenues', a: 4, b: 2 }] },
    { type: 'traversee', nom: 'La traversée', cas: 'trio' },
    { type: 'cerceaux', nom: 'Les étiquettes perdues', cercles: 2, sortes: ['f', 'c', 't'], pieces: 8, devine: true, manches: 2 },
    { type: 'petales', nom: 'La dernière fleur', manches: 3, reglages: [{ n: 5, k: 2 }, { n: 8, k: 2 }, { n: 10, k: 2 }] },
    { type: 'tous', nom: 'Toutes les façons', manches: 2, reglages: [{ sorte: 'nombres', chiffres: 3, places: 2, repete: true }, { sorte: 'nombres', chiffres: 3, places: 3 }] },
    { type: 'grandit', nom: 'La figure numéro 10', rang: 10, manches: 2, reglages: [{ figures: ['equerre', 'te'] }, { figures: ['carre', 'croix', 'rectangle'] }] },
    { type: 'seaux', nom: 'Les deux seaux', manches: 2, reglages: [{ seaux: [5, 3], but: 2 }, { seaux: [5, 3], but: 4 }] },
    { type: 'etiquettes', nom: 'Une seule dit vrai', n: 3, vraies: [1], manches: 2 },
    { type: 'traversee', nom: 'Lapins et renards', cas: 'six' },
    { type: 'seaux', nom: 'Les seaux du jardinier', manches: 2, reglages: [{ seaux: [7, 4], but: 2 }, { seaux: [8, 5], but: 4 }] },
    { type: 'tous', nom: 'Les équipes de deux', manches: 2, reglages: [{ sorte: 'paires', n: 4 }, { sorte: 'paires', n: 5 }] },
    { type: 'etiquettes', nom: 'Vrai ou faux ?', n: 4, vraies: [1, 2, 3], manches: 2 },
    { type: 'petales', nom: 'Qui commence ?', libre: true, manches: 3, reglages: [{ n: 8, k: 3 }, { n: 13, k: 3 }, { n: 15, k: 4 }] },
    { type: 'pots', nom: 'La grande pile', n: 4 },
    { type: 'grandit', nom: 'La figure numéro 20', rang: 20, manches: 2, reglages: [{ figures: ['croix', 'cadre'] }, { figures: ['escalier', 'rectangle', 'carre'] }] }
  ];
  // the lists where the saved numbers point, and the order of each step
  N.tout = { 4: N[4].concat(N.plus4), 7: N[7].concat(N.grands, N.plus7) };
  N.ETAPES = [
    { g: 4, l: [0, 12, 1, 2, 13, 3, 4, 5, 6, 7] },
    { g: 4, l: [14, 15, 8, 16, 17, 9, 18, 10, 19, 11] },
    { g: 7, l: [0, 24, 1, 2, 25, 3, 26, 4, 27] },
    { g: 7, l: [5, 28, 6, 8, 29, 7, 30, 9, 10, 31] },
    { g: 7, l: [14, 32, 11, 12, 33, 15, 34, 16, 35, 13] },
    { g: 7, l: [17, 36, 18, 37, 19, 20, 38, 21, 39, 22, 40, 41, 42, 23] }
  ];
  N.NOMS = ['★ maternelle', 'Étape 1', 'Étape 2', 'Étape 3', 'Étape 4', 'Étape 5'];
  N.etapeDe = function (g, i) { for (var m = 0; m < 6; m++) if (N.ETAPES[m].g === +g && N.ETAPES[m].l.indexOf(i) >= 0) return m; return -1; };
  // where a player starts: by the age, when it is known
  N.depart = function (a) { return a < 6 ? 0 : a < 7 ? 1 : a < 8 ? 2 : a < 9 ? 3 : a < 10 ? 4 : 5; };
  var petit = N.petit;      // three years old: one short round
  N.petit = function (n) {
    if (!/^(collier|cerceaux|file|grandit|pots)$/.test(n.type)) return petit(n);
    var r = {}, k; for (k in n) if (k !== 'manches') r[k] = n[k]; if (r.reglages) r.reglages = [r.reglages[0]];
    if (n.type === 'collier') { r.motifs = ['01']; r.long = 6; r.trous = 2; }
    if (n.type === 'cerceaux') { r.sortes = ['c']; r.pieces = 4; }
    if (n.type === 'file') { r.types = ['oui', 'gauche']; }
    return r;
  };

  // ---------- garlands: a pattern that comes back ----------
  function periodes(s, max) {              // the periods (at most max) under which the known beads agree; s: numbers, -1 = hole
    var r = [], p, i, ok, m; for (p = 1; p <= max; p++) { ok = true; m = []; for (i = 0; i < s.length && ok; i++) if (s[i] >= 0) { if (m[i % p] === undefined) m[i % p] = s[i]; else ok = m[i % p] === s[i]; } if (ok) r.push({ p: p, m: m }); }
    return r;
  }
  function suites(s) { var v = {}; periodes(s, Math.floor((s.length - s.filter(function (x) { return x < 0; }).length) / 2)).forEach(function (q) { v[s.map(function (x, i) { return q.m[i % q.p]; }).join('')] = 1; }); return Object.keys(v); }
  function perles(rnd, nb) {               // beads easy to tell apart: shape and colour both change
    var f = melange([0, 1, 2, 3], rnd), c = melange([0, 1, 2, 3], rnd), r = [], i; for (i = 0; i < nb; i++) r.push({ f: f[i], c: c[i] }); return r;
  }
  function collier(o, rnd) {
    var essai, mode = o.mode || 'suite';
    for (essai = 0; essai < 200; essai++) {
      var m = un(rnd, o.motifs), nb = m.replace(/(.)(?=.*\1)/g, '').length, k = m.length, s = [], i, p = { mode: mode, motif: m.split('').map(Number) };
      for (i = 0; i < o.long; i++) s.push(+m[i % k]);
      p.suite = s; p.perles = perles(rnd, mode === 'erreur' ? nb : Math.max(3, nb));
      if (mode === 'suite') { p.trou = o.long - o.trous; if (suites(s.map(function (x, i) { return i < p.trou ? x : -1; })).join() !== s.join('')) continue; }
      if (mode === 'erreur') {
        p.faux = k + ent(rnd, o.long - k - 1); p.mis = (s[p.faux] + 1 + ent(rnd, nb - 1)) % nb;
        p.vu = s.slice(); p.vu[p.faux] = p.mis; if (corrections(p.vu, nb).join() !== p.faux + ':' + s[p.faux]) continue;
      }
      if (mode === 'traduire') p.fleurs = melange(['marguerite', 'tulipe', 'tournesol', 'violette'], rnd).slice(0, nb + 1);
      return p;
    }
    return null;
  }
  function corrections(vu, nb) {           // every « change one bead » that gives back a regular pattern
    var r = [], i, v; for (i = 0; i < vu.length; i++) for (v = 0; v < nb; v++) if (v !== vu[i]) { var t = vu.slice(); t[i] = v; if (periodes(t, Math.floor(vu.length / 2)).some(function (q) { return q.p > 1; })) r.push(i + ':' + v); } return r;
  }

  // ---------- hoops: a rule inside, the rest outside ----------
  function respecte(cr, x) { return (x[cr.k] === cr.v) !== !!cr.non; }
  function zone(cercles, x) { return cercles.reduce(function (z, cr, i) { return z + (respecte(cr, x) ? 1 << i : 0); }, 0); }
  function critere(rnd, k, non) { return { k: k, v: ent(rnd, k === 't' ? 2 : 4), non: !!non && k !== 't' }; }
  function memeCritere(a, b) { return a.k === b.k && a.v === b.v && a.non === b.non; }
  function cerceaux(o, rnd, manche) {
    for (var essai = 0; essai < 900; essai++) {
      var k = melange(o.sortes, rnd), cs = [critere(rnd, k[0], o.non && manche % 2)], t = [], f, c, i, n = 1 << o.cercles, compte = [0, 0, 0, 0];
      if (o.non && manche % 2 && !cs[0].non) continue;
      if (o.cercles > 1) cs.push(critere(rnd, k[1]));
      var taille = o.sortes.indexOf('t') >= 0;
      for (f = 0; f < 4; f++) for (c = 0; c < 4; c++) for (i = 0; i < (taille ? 2 : 1); i++) t.push(taille ? { f: f, c: c, t: i } : { f: f, c: c });
      // enough pieces in every part, never a part that is almost everything
      var pieces = []; melange(t, rnd).forEach(function (x) { var z = zone(cs, x), max = Math.ceil(o.pieces / n) + (n === 2 ? 0 : 1); if (pieces.length < o.pieces && compte[z] < max && !(z === 0 && n === 4 && compte[0] >= 2)) { compte[z]++; pieces.push(x); } });
      if (pieces.length < o.pieces || compte.slice(0, n).some(function (x) { return x < 1; })) continue;
      var p = { cercles: cs, pieces: pieces, taille: taille };
      if (!o.devine) return p;
      var leurres = []; while (leurres.length < 3) { var q = critere(rnd, un(rnd, o.sortes)); if (!cs.concat(leurres).some(function (x) { return memeCritere(x, q); })) leurres.push(q); }
      p.choix = melange(cs.concat(leurres), rnd); p.devine = true;
      if (etiquetages(p).length === 1) return p;
    }
    return null;
  }
  function etiquetages(p) {                // every pair of labels that agrees with the pieces as they are placed
    var r = [], a, b; for (a = 0; a < p.choix.length; a++) for (b = 0; b < p.choix.length; b++) if (a !== b && p.pieces.every(function (x) { return zone([p.choix[a], p.choix[b]], x) === zone(p.cercles, x); })) r.push([a, b]); return r;
  }

  // ---------- pots to stack: pos[i] = pile of pot i (0 = the smallest) ----------
  function coupsPots(pos) {
    var haut = [null, null, null], r = [], a, b, i; for (i = pos.length - 1; i >= 0; i--) haut[pos[i]] = i;
    for (a = 0; a < 3; a++) if (haut[a] !== null) for (b = 0; b < 3; b++) if (a !== b && (haut[b] === null || haut[b] > haut[a])) r.push([a, b, haut[a]]);
    return r;
  }
  function largeur(dep, cle, suivants, fini) {                       // the shortest way, one step at a time
    var vus = {}, file = [[dep, null, null]], i = 0; vus[cle(dep)] = 1;
    while (i < file.length) { var e = file[i++]; if (fini(e[0])) { var c = []; while (e[1]) { c.unshift(e[2]); e = e[1]; } return c; } suivants(e[0]).forEach(function (s) { var k = cle(s[0]); if (!vus[k]) { vus[k] = 1; file.push([s[0], e, s[1]]); } }); }
    return null;
  }
  function resoudrePots(pos) { return largeur(pos, String, function (p) { return coupsPots(p).map(function (c) { var q = p.slice(); q[c[2]] = c[1]; return [q, c]; }); }, function (p) { return p.every(function (x) { return x === 2; }); }); }
  function pots(o, rnd) {
    var pos = [], i, s; for (i = 0; i < o.n; i++) pos.push(0);
    if (o.mele) do { pos = pos.map(function () { return ent(rnd, 3); }); s = resoudrePots(pos); } while (s.length < o.mele || pos.every(function (x) { return x === pos[0]; }));
    return { n: o.n, dep: pos, mini: resoudrePots(pos).length };
  }

  // ---------- the crossing: cote[i] = bank of each one, the last number = bank of the boat ----------
  var CAS = { trio: { qui: ['renard', 'lapin', 'carotte'], places: 1, rameur: true }, six: { qui: ['lapin', 'lapin', 'lapin', 'renard', 'renard', 'renard'], places: 2 } };
  function danger(cas, cote) {             // who would be eaten, and where
    var n = CAS[cas].qui.length, b = cote[n], r, k;
    if (cas === 'trio') { k = 1 - b; return cote[0] === k && cote[1] === k ? ['renard', 'lapin', k] : cote[1] === k && cote[2] === k ? ['lapin', 'carotte', k] : null; }
    for (r = 0; r < 2; r++) { var l = 0, f = 0; for (k = 0; k < 6; k++) if (cote[k] === r) { if (k < 3) l++; else f++; } if (l && f > l) return ['renard', 'lapin', r, f, l]; }
    return null;
  }
  function voyages(cas, cote) {
    var C = CAS[cas], n = C.qui.length, b = cote[n], la = [], r = [], i, j; for (i = 0; i < n; i++) if (cote[i] === b) la.push(i);
    if (C.rameur) r.push([]); la.forEach(function (x) { r.push([x]); }); if (C.places > 1) for (i = 0; i < la.length; i++) for (j = i + 1; j < la.length; j++) r.push([la[i], la[j]]);
    return r;
  }
  function voguer(cote, qui) { var c = cote.slice(), n = c.length - 1; qui.forEach(function (i) { c[i] = 1 - c[i]; }); c[n] = 1 - c[n]; return c; }
  function resoudreTraversee(cas, cote) {
    return largeur(cote, String, function (c) { return voyages(cas, c).map(function (v) { return [voguer(c, v), v]; }).filter(function (s) { return !danger(cas, s[0]); }); }, function (c) { return c.every(function (x) { return x === 1; }); });
  }
  function traversee(o) { var c = CAS[o.cas].qui.map(function () { return 0; }).concat([0]); return { cas: o.cas, qui: CAS[o.cas].qui, places: CAS[o.cas].places, rameur: !!CAS[o.cas].rameur, dep: c, mini: resoudreTraversee(o.cas, c).length }; }

  // ---------- all the ways: find every one, without forgetting and without repeating ----------
  function tous(o, rnd) {
    var p = { sorte: o.sorte, choix: [], places: o.places || 2 }, i, j, k, t = [];
    if (o.sorte === 'tenues') { var c = melange([0, 1, 2, 3], rnd), d = melange([0, 1, 2, 3], rnd); p.choix = [c.slice(0, o.a), d.slice(0, o.b)]; for (i = 0; i < o.a; i++) for (j = 0; j < o.b; j++) t.push(i + '-' + j); }
    if (o.sorte === 'nombres') {
      p.choix = melange([1, 2, 3, 4, 5, 6, 7, 8, 9], rnd).slice(0, o.chiffres).sort(); p.repete = !!o.repete;
      var n = o.chiffres; for (i = 0; i < n; i++) for (j = 0; j < n; j++) if (o.repete || i !== j) { if (o.places === 2) t.push(i + '-' + j); else for (k = 0; k < n; k++) if (k !== i && k !== j) t.push(i + '-' + j + '-' + k); }
    }
    if (o.sorte === 'paires') { p.choix = melange(['renard', 'lapin', 'grenouille', 'chouette', 'chat', 'herisson'], rnd).slice(0, o.n); for (i = 0; i < o.n; i++) for (j = i + 1; j < o.n; j++) t.push(i + '-' + j); }
    p.sol = t; return p;
  }

  // ---------- buckets ----------
  function verser(caps, e, c) {            // c = [from, to] : 'eau' (pond), 'herbe' (grass) or a bucket number
    var q = e.slice(), d; if (c[0] === 'eau') q[c[1]] = caps[c[1]]; else if (c[1] === 'herbe') q[c[0]] = 0; else { d = Math.min(q[c[0]], caps[c[1]] - q[c[1]]); q[c[0]] -= d; q[c[1]] += d; } return q;
  }
  function resoudreSeaux(caps, e, but) {
    var coups = [['eau', 0], ['eau', 1], [0, 1], [1, 0], [0, 'herbe'], [1, 'herbe']];
    return largeur(e, String, function (x) { return coups.map(function (c) { return [verser(caps, x, c), c]; }); }, function (x) { return x.indexOf(but) >= 0; });
  }
  function seaux(o) { return { seaux: o.seaux, but: o.but, mini: resoudreSeaux(o.seaux, [0, 0], o.but).length }; }

  // ---------- the last flower: take 1 to k, whoever picks the last one wins ----------
  function bonCoup(n, k) { return n % (k + 1); }          // 0: every move loses against someone who knows
  function petales(o, rnd) { var n = o.n; if (o.libre && rnd() < 0.5) n = Math.round(n / (o.k + 1)) * (o.k + 1); return { n: n, k: o.k, libre: !!o.libre }; }

  // ---------- labels: exactly so many of them tell the truth ----------
  function dit(e, i, ou) { return e.t === 'ici' ? ou === i : e.t === 'pasici' ? ou !== i : e.t === 'dans' ? ou === e.c : ou !== e.c; }
  function nbVraies(p, ou) { return p.dits.filter(function (e, i) { return dit(e, i, ou); }).length; }
  function possibles(p) { var r = [], i; for (i = 0; i < p.n; i++) if (nbVraies(p, i) === p.vraies) r.push(i); return r; }
  function etiquettes(o, rnd) {
    for (var essai = 0; essai < 3000; essai++) {
      var p = { n: o.n, couleurs: melange([0, 1, 2, 3], rnd).slice(0, o.n), vraies: un(rnd, o.vraies), dits: [] }, i, t, c, vus = {};
      for (i = 0; i < o.n; i++) { t = un(rnd, ['ici', 'pasici', 'dans', 'pasdans']); do { c = ent(rnd, o.n); } while (c === i); p.dits.push(t === 'dans' || t === 'pasdans' ? { t: t, c: c } : { t: t }); }
      p.dits.forEach(function (e, i) { vus[(/^pas/.test(e.t) ? '-' : '+') + (e.c === undefined ? i : e.c)] = 1; });
      if (Object.keys(vus).length < o.n || possibles(p).length !== 1) continue;      // no two labels saying the same thing
      p.sol = possibles(p)[0]; return p;
    }
    return null;
  }

  // ---------- figures that grow ----------
  var FIGURES = {
    tour: function (n) { return colonne(n); }, tour2: function (n) { return colonne(2 * n - 1); },
    escalier: function (n) { var r = [], i, j; for (i = 0; i < n; i++) for (j = 0; j <= i; j++) r.push([i, n - 1 - j]); return r; },
    equerre: function (n) { var r = [], i; for (i = 0; i < n; i++) r.push([0, i]); for (i = 1; i < n; i++) r.push([i, n - 1]); return r; },
    te: function (n) { var r = [], i; for (i = 0; i < 2 * n - 1; i++) r.push([i, 0]); for (i = 1; i < n; i++) r.push([n - 1, i]); return r; },
    carre: function (n) { return rect(n, n); }, rectangle: function (n) { return rect(n + 1, n); },
    croix: function (n) { var r = [], i, m = n - 1; for (i = 0; i < 2 * n - 1; i++) { r.push([i, m]); if (i !== m) r.push([m, i]); } return r; },
    cadre: function (n) { return rect(n + 2, n + 2).filter(function (q) { return !q[0] || !q[1] || q[0] === n + 1 || q[1] === n + 1; }); }
  };
  function colonne(h) { var r = [], i; for (i = 0; i < h; i++) r.push([0, i]); return r; }
  function rect(w, h) { var r = [], i, j; for (i = 0; i < w; i++) for (j = 0; j < h; j++) r.push([i, j]); return r; }
  function boite(c) { var x = c.map(function (q) { return q[0]; }), y = c.map(function (q) { return q[1]; }), a = Math.min.apply(0, x), b = Math.min.apply(0, y); return { x: a, y: b, w: Math.max.apply(0, x) - a + 1, h: Math.max.apply(0, y) - b + 1 }; }
  function forme(c) { if (!c.length) return ''; var b = boite(c); return c.map(function (q) { return (q[0] - b.x) + ',' + (q[1] - b.y); }).sort().join(' '); }
  function grandit(o, rnd, bas) {        // bas: a low screen, only figures four tiles high and five wide, so that a tile stays as wide as a finger
    var l = bas ? o.figures.filter(function (x) { var b = boite(FIGURES[x](4)); return b.h <= 4 && b.w <= 5; }) : o.figures, f = un(rnd, l.length ? l : ['carre']), F = FIGURES[f], b = boite(F(4)), debut = f === 'escalier' || f === 'rectangle' || f === 'carre' ? 1 : 1, figs = [1, 2, 3].map(function (i) { return F(i + debut - 1); });
    return { figure: f, figs: figs, but: F(4), w: Math.max(3, b.w + (b.w < 6 ? 1 : 0)), h: b.h + (b.h < 5 && !bas ? 1 : 0), nombres: [1, 2, 3, 4].map(function (n) { return F(n).length; }), rang: o.rang || 0, total: o.rang ? F(o.rang).length : 0 };
  }

  var creer = L.creer;
  L.creer = function (niv, manche, rnd, bas) {
    var o = {}, k; for (k in niv) o[k] = niv[k]; if (niv.reglages) { var g = niv.reglages[(manche || 0) % niv.reglages.length]; for (k in g) o[k] = g[k]; }
    switch (niv.type) {
      case 'collier': return collier(o, rnd); case 'cerceaux': return cerceaux(o, rnd, manche || 0); case 'file': return L.qui.generer(o, rnd); case 'pots': return pots(o, rnd); case 'traversee': return traversee(o);
      case 'tous': return tous(o, rnd); case 'seaux': return seaux(o); case 'petales': return petales(o, rnd); case 'etiquettes': return etiquettes(o, rnd); case 'grandit': return grandit(o, rnd, bas);
    }
    return creer(niv, manche, rnd);
  };
  L.annees = { suites: suites, corrections: corrections, respecte: respecte, zone: zone, etiquetages: etiquetages, coupsPots: coupsPots, resoudrePots: resoudrePots, danger: danger, voguer: voguer, resoudreTraversee: resoudreTraversee,
    verser: verser, resoudreSeaux: resoudreSeaux, bonCoup: bonCoup, dit: dit, nbVraies: nbVraies, possibles: possibles, boite: boite, forme: forme, FIGURES: FIGURES };
  if (node) module.exports = N;
})(typeof window !== 'undefined' ? window : this);
