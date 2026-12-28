/* Les calculs de « La balance mystère », sans aucun dessin : le poids, les gestes permis, l'écriture, et le fabricant d'énigmes.
 * Un côté de balance : { x: boîtes orange, y: boîtes bleues, n: billes } ; n négatif, ce sont des ballons, qui tirent vers le haut (un ballon défait une bille).
 * Une balance : { G: côté, D: côté }. Une énigme : { type, … } ; missions(d) la fabrique à partir d'une solution choisie d'avance, elle est donc toujours soluble. d va de 0 (facile) à 1.
 * verifier.js en fabrique et en résout des milliers avec indice() et pas(), qui servent aussi à aider l'enfant. */
(function (racine) {
  'use strict';
  var A = {};
  function cote(x, y, n) { return { x: x || 0, y: y || 0, n: n || 0 }; }
  function copie(b) { return JSON.parse(JSON.stringify(b)); }
  A.cote = cote; A.copie = copie;
  A.poids = function (c, X, Y) { return c.x * X + c.y * (Y || 0) + c.n; };
  /* Un fléau dont le centre de gravité est sous le pivot : tan(angle) = bras × (différence des poids) ÷ (masse du fléau × sa distance au pivot). Ici, ce rapport vaut 9 billes ; au-delà de 16 degrés, il touche la butée. */
  A.angle = function (pg, pd) { return Math.max(-16, Math.min(16, Math.atan((pd - pg) / 9) * 180 / Math.PI)); };

  /* ---------- écrire et dire ---------- */
  function terme(k, l, boite) { if (!boite) return (k === 1 ? '' : k) + l; for (var s = [], i = 0; i < k; i++) s.push('□'); return s.join(' + '); }
  A.ecrireCote = function (c, boite) {
    var s = ''; if (c.x) s = terme(c.x, 'x', boite); if (c.y) s += (s ? ' + ' : '') + terme(c.y, 'y');
    if (c.n || !s) s += s ? (c.n > 0 ? ' + ' : ' − ') + Math.abs(c.n) : (c.n < 0 ? '−' : '') + Math.abs(c.n); return s;
  };
  A.signe = function (pg, pd) { return pg === pd ? '=' : pg < pd ? '<' : '>'; };
  A.ecrire = function (b, boite, s) { return A.ecrireCote(b.G, boite) + ' ' + (s || '=') + ' ' + A.ecrireCote(b.D, boite); };
  // ce que dit la voix : « 2 boîtes plus 3 égale 11 », « 3 x moins 2 égale 10 »
  A.lire = function (t) {
    t = t.replace(/□( \+ □)*/g, function (m) { var k = m.split('□').length - 1; return k === 1 ? 'une boîte' : k + ' boîtes'; });
    return t.replace(/\[\?\]/g, 'une case vide').replace(/\[(\d+)\]/g, '$1').replace(/x²/g, 'x au carré').replace(/(\d)([xy])/g, '$1 $2').replace(/f\(x\)/g, 'f de x').replace(/\) × \(/g, ', fois, ').replace(/(\d|x) × \(/g, '$1 fois, ').replace(/\) × (\d)/g, ', fois $1').replace(/[()]/g, '')
      .replace(/ = /g, ' égale ').replace(/ < /g, ' est plus petit que ').replace(/ > /g, ' est plus grand que ').replace(/ × /g, ' fois ').replace(/ ÷ /g, ' divisé par ').replace(/ \+ /g, ' plus ').replace(/ − /g, ' moins ').replace(/−(?=\d)/g, 'moins ');
  };

  /* ---------- les gestes, des deux côtés à la fois ---------- */
  A.ajouter = function (b, q) { ['G', 'D'].forEach(function (s) { ['x', 'y', 'n'].forEach(function (l) { b[s][l] += q[l] || 0; }); }); return b; };
  A.partageable = function (b, k) { return ['G', 'D'].every(function (s) { return ['x', 'y', 'n'].every(function (l) { return b[s][l] % k === 0; }); }); };
  A.partager = function (b, k) { ['G', 'D'].forEach(function (s) { ['x', 'y', 'n'].forEach(function (l) { b[s][l] /= k; }); }); return b; };
  // la lettre seule d'un côté, et de l'autre rien de cette lettre : { l, cote } sinon null
  A.seule = function (b) {
    var r = null; [['G', 'D'], ['D', 'G']].forEach(function (p) { var c = b[p[0]], o = b[p[1]]; if (!r && c.n === 0 && c.x + c.y === 1) { var l = c.x ? 'x' : 'y'; if (!o[l]) r = { l: l, autre: o }; } }); return r;
  };
  A.trouve = function (b) { var s = A.seule(b); return s && !s.autre.x && !s.autre.y ? { l: s.l, v: s.autre.n } : null; };
  // le geste suivant pour une balance à une seule lettre : { op: 'enlever' | 'ajouter' | 'partager', quoi, k }
  A.indice = function (b) {
    if (A.trouve(b)) return null; var l = b.G.y || b.D.y ? 'y' : 'x', m = Math.min(b.G[l], b.D[l]); if (m) return { op: 'enlever', quoi: l, k: m };
    var c = b.G[l] ? b.G : b.D; if (c.n) return { op: c.n > 0 ? 'enlever' : 'ajouter', quoi: 'n', k: Math.abs(c.n) }; return { op: 'partager', k: c[l] };
  };
  A.faire = function (b, i) { if (i.op === 'partager') return A.partager(b, i.k); var q = {}; q[i.quoi] = i.op === 'enlever' ? -i.k : i.k; return A.ajouter(b, q); };
  A.compter = function (b) { b = copie(b); var n = 0, i; while ((i = A.indice(b)) && n < 20) { A.faire(b, i); n++; } return n; };

  /* ---------- deux balances ---------- */
  A.remplacer = function (s, ou, c, l) {      // une boîte l, du côté c de la balance ou, devient ce que l'autre balance dit qu'elle vaut
    var r = A.seule(s[ou === 'A' ? 'B' : 'A']); if (!r || r.l !== l || !s[ou][c][l]) return false; s[ou][c][l]--; ['x', 'y', 'n'].forEach(function (q) { s[ou][c][q] += r.autre[q]; }); return true;
  };
  A.manque = function (s) { var r = ''; ['G', 'D'].forEach(function (c) { ['x', 'y'].forEach(function (l) { if (s.B[c][l] < s.A[c][l]) r = r || l; }); }); return r; };
  A.enleverA = function (s) { if (A.manque(s)) return false; ['G', 'D'].forEach(function (c) { ['x', 'y', 'n'].forEach(function (l) { s.B[c][l] -= s.A[c][l]; }); }); return true; };
  A.fois = function (b, k) { ['G', 'D'].forEach(function (c) { ['x', 'y', 'n'].forEach(function (l) { b[c][l] *= k; }); }); return b; };
  A.fini = function (s) { return !!(A.trouve(s.A) && A.trouve(s.B)); };
  function lettres(b) { return (b.G.x || b.D.x ? 'x' : '') + (b.G.y || b.D.y ? 'y' : ''); }
  A.lettres = lettres;
  A.pas = function (s) {      // le geste suivant pour deux balances
    if (A.fini(s)) return null; var r = null;
    [['A', 'B'], ['B', 'A']].forEach(function (p) { var u = A.seule(s[p[0]]); if (r || !u || A.trouve(s[p[1]])) return; ['G', 'D'].forEach(function (c) { if (!r && s[p[1]][c][u.l]) r = { op: 'remplacer', ou: p[1], cote: c, l: u.l }; }); }); if (r) return r;
    ['A', 'B'].forEach(function (p) { if (!r && lettres(s[p]).length === 1 && !A.trouve(s[p])) { r = A.indice(s[p]); r.ou = p; } }); if (r) return r;
    var a = s.A.G, b = s.B.G, k = Math.min(Math.floor(b.x / a.x), Math.floor(b.y / a.y)); return k > 1 ? { op: 'fois', k: k } : { op: 'enleverA' };
  };
  A.fairePas = function (s, i) { if (i.op === 'remplacer') return A.remplacer(s, i.ou, i.cote, i.l); if (i.op === 'fois') return A.fois(s.A, i.k); if (i.op === 'enleverA') return A.enleverA(s); return A.faire(s[i.ou], i); };
  A.compterPas = function (s) { s = copie(s); var n = 0, i; while ((i = A.pas(s)) && n < 40) { A.fairePas(s, i); n++; } return n; };

  /* ---------- la machine à nombres : deux étapes au plus, [[signe, nombre], …] ---------- */
  A.passer = function (etapes, x) { etapes.forEach(function (e) { x = e[0] === '+' ? x + e[1] : e[0] === '−' ? x - e[1] : e[0] === '×' ? x * e[1] : x / e[1]; }); return x; };
  A.inverse = function (e) { return [{ '+': '−', '−': '+', '×': '÷', '÷': '×' }[e[0]], e[1]]; };
  A.regle = function (a, b) { var e = []; if (a !== 1) e.push(['×', a]); if (b) e.push(b > 0 ? ['+', b] : ['−', -b]); return e; };
  function pgcd(a, b) { return b ? pgcd(b, a % b) : a; }
  A.pgcd = pgcd;

  /* ---------- le fabricant d'énigmes ---------- */
  A.missions = {};
  function outil(hasard) {
    var r = function (a, b) { a = Math.ceil(a); b = Math.max(a, Math.floor(b)); return a + Math.floor(hasard() * (b - a + 1)); };
    return { r: r, oui: function (p) { return hasard() < p; }, parmi: function (l) { return l[r(0, l.length - 1)]; }, tourne: function (b, p) { return hasard() < p ? { G: b.D, D: b.G } : b; } };
  }
  var M = A.missions;
  M['trou-1'] = function (d, o) { var c = o.r(3 + 2 * d, 5 + 5 * d), r = o.r(1, c - 1); return { type: 'case', G: [c - r], D: [c], ou: 'G', rang: 1, r: r }; };
  M['trou-2'] = function (d, o) { var r = o.r(2, 4 + 5 * d), a = o.r(3 + 3 * d, 6 + 5 * d), g = o.oui(0.5); return { type: 'case', G: g ? [a] : [a + r], D: g ? [a + r] : [a], ou: g ? 'G' : 'D', rang: o.r(0, 1), r: r }; };
  M['trou-3'] = function (d, o) { var t = o.r(6 + 2 * d, 9 + 9 * d), r = o.r(2, Math.min(9, t - 2)), b, a = t - r; do { b = o.r(1, t - 1); } while (t > 3 && (b === a || b === r)); return { type: 'case', G: [a], D: [b, t - b], ou: 'G', rang: o.r(0, 1), r: r }; };
  function balance(G, D, X, plus) { var e = { type: 'balance', G: G, D: D, X: X }; Object.keys(plus || {}).forEach(function (k) { e[k] = plus[k]; }); return e; }
  function posee(o, p, G, D, X, plus) { var b = o.tourne({ G: G, D: D }, p); return balance(b.G, b.D, X, plus); }
  M['boite-1'] = function (d, o) { var X = o.r(2, 4 + 4 * d), a = o.r(1 + d, 3 + 3 * d); return posee(o, d / 2, cote(1, 0, a), cote(0, 0, X + a), X, { boite: 1, panier: 1 }); };
  M['boite-2'] = function (d, o) { var X = o.r(5 + 5 * d, 9 + 21 * d), a = o.r(4 + 5 * d, 9 + 16 * d); return posee(o, 0.5, cote(1, 0, a), cote(0, 0, X + a), X, { boite: 1, operer: 1 }); };
  M['boite-3'] = function (d, o) { var k = o.r(2, 3 + 1.9 * d), X = o.r(2, 5 + 4 * d); return posee(o, d / 2, cote(k, 0, 0), cote(0, 0, k * X), X, { boite: 1, partager: 1 }); };
  M['boite-4'] = function (d, o) { var k = o.r(2, 2.4 + 1.8 * d), X = o.r(2, 4 + 5 * d), a = o.r(1, 3 + 5 * d); return posee(o, d / 2, cote(k, 0, a), cote(0, 0, k * X + a), X, { boite: 1, partager: 1, panier: 1 }); };
  M['x-1'] = function (d, o) { var k = o.r(2 + d, 3 + 2 * d), X = o.r(2, 5 + 5 * d), a = o.r(1 + 2 * d, 5 + 12 * d); return posee(o, d / 2, cote(k, 0, a), cote(0, 0, k * X + a), X, { partager: 1, operer: 1 }); };
  M['x-2'] = function (d, o) { var c = o.r(1, 1.5 + d), k = o.r(1 + d, 2 + d), X = o.r(2, 4 + 5 * d), a = d < 0.25 ? 0 : o.r(1, 9); return posee(o, 0.4, cote(c + k, 0, a), cote(c, 0, k * X + a), X, { partager: 1, operer: 1, lettre: 1 }); };
  M['x-3'] = function (d, o) { var k = o.r(1, 1.4 + 2.8 * d), X = o.r(4, 6 + 4 * d), a = o.r(1 + d, 3 + 6 * d); return posee(o, d / 2, cote(k, 0, -a), cote(0, 0, k * X - a), X, { partager: 1, operer: 1, ballons: 1 }); };
  M['x-4'] = function (d, o) {
    var X, a, c, k; if (d < 0.45) { X = -o.r(1, 3 + 6 * d); a = o.r(-X, -X + 5); return posee(o, 0.3, cote(1, 0, a), cote(0, 0, X + a), X, { partager: 1, operer: 1, ballons: 1 }); }
    c = o.r(1, 2); k = o.r(1.6, 1.6 + 1.6 * d); X = o.parmi([-4, -3, -2, -1, 2, 3, 4, 5, 6]); a = o.r(1, 6) * (X > 0 || o.oui(0.4) ? -1 : 1); return posee(o, 0.4, cote(c + k, 0, a), cote(c, 0, k * X + a), X, { partager: 1, operer: 1, ballons: 1, lettre: 1 });
  };
  M['rect-1'] = function (d, o) { var k = o.r(3 + 2 * d, 5 + 4 * d), n = o.r(12, 14 + 5 * d); return { type: 'couper', k: k, n: n }; };
  M['rect-2'] = function (d, o) { return { type: 'developper', k: o.r(2, 4 + d), m: d > 0.6 ? o.r(1, 2) : 1, a: o.r(1 + d, 3 + 3 * d) }; };
  M['rect-3'] = function (d, o) { var r = o.r(2, 3 + 2 * d), m = o.r(1, 1.5 + 1.5 * d), a; do { a = o.r(1, 3 + 2 * d); } while (pgcd(m, a) > 1); return { type: 'factoriser', p: r * m, q: r * a, r: r }; };
  M['rect-4'] = function (d, o) { var h = 4 + 1.8 * d, a = o.r(1, h), b; do { b = o.r(1, h); } while (d < 0.6 && a === b); return { type: 'carre', a: a, b: b }; };
  M['rect-5'] = function (d, o) { var h = 4 + 1.8 * d, a = o.r(1, h), b; do { b = o.r(1, h); } while (d < 0.6 && a === b); return { type: 'decarre', s: a + b, p: a * b }; };
  M['mach-1'] = function (d, o) { return { type: 'regle', un: 1, a: 1, b: 0, e: [o.oui(0.5) ? ['+', o.r(2 + 2 * d, 5 + 7 * d)] : ['×', o.r(2, 4 + 5 * d)]] }; };
  M['mach-2'] = function (d, o) { var a = o.r(2, 3 + 3 * d), b = o.r(1, 4 + 5 * d) * (d > 0.4 && o.oui(0.5) ? -1 : 1); return { type: 'regle', a: a, b: b, e: A.regle(a, b) }; };
  M['mach-3'] = function (d, o) {
    var a = o.r(2, 3 + 3 * d), b = o.r(1, 4 + 5 * d), x = o.r(2, 5 + 5 * d), m = d > 0.4 && o.oui(0.5) && a * x - b > 0, p = [m ? '−' : '+', b], e = d > 0.5 && o.oui(0.5) && !(m && x <= b) ? [p, ['×', a]] : [['×', a], p];
    return { type: 'envers', e: e, x: x, y: A.passer(e, x) };
  };
  M['mach-4'] = function (d, o) { var a = d > 0.5 && o.oui(0.4) ? -o.r(1, 2) : o.r(1, 2.4 + 0.8 * d), b = a < 0 ? o.r(5, 10) : o.r(d > 0.4 ? -3 : 0, 4); return { type: 'graphe', a: a, b: b }; };
  function systeme(A1, B1, X, Y, plus) { var e = { type: 'systeme', A: A1, B: B1, X: X, Y: Y }; Object.keys(plus || {}).forEach(function (k) { e[k] = plus[k]; }); return e; }
  M['deux-1'] = function (d, o) { var X = o.r(2, 4 + 5 * d), p = d > 0.6 ? o.r(1, 2) : 1, q = o.r(1, 3 + 4 * d), Y = p * X + q, a = o.r(1, 1.5 + d), b = p > 1 ? 1 : o.r(1, 1.4 + 0.8 * d); return systeme({ G: cote(0, 1, 0), D: cote(p, 0, q) }, { G: cote(a, b, 0), D: cote(0, 0, a * X + b * Y) }, X, Y, { partager: 1 }); };
  M['deux-2'] = function (d, o) { var X = o.r(2, 4 + 5 * d), Y, k = o.r(2, 2.4 + 2 * d), m = d > 0.4 ? o.r(1, 2) : 1; do { Y = o.r(1, 5 + 5 * d); } while (Y === X); var f = o.oui(0.5), G = function (u, v) { return f ? cote(u, v, 0) : cote(v, u, 0); }, P = f ? [X, Y] : [Y, X]; return systeme({ G: G(1, m), D: cote(0, 0, X + m * Y) }, { G: G(k, m), D: cote(0, 0, k * X + m * Y) }, P[0], P[1], { enleverA: 1, partager: 1 }); };
  M['deux-3'] = function (d, o) { var X = o.r(1, 4 + 4 * d), Y, k = o.r(2, 2 + 1.2 * d), h = o.r(1, 1.4 + d); do { Y = o.r(1, 5 + 4 * d); } while (Y === X); var f = o.oui(0.5), G = function (u, v) { return f ? cote(u, v, 0) : cote(v, u, 0); }, P = f ? [X, Y] : [Y, X]; return systeme({ G: G(1, 1), D: cote(0, 0, X + Y) }, { G: G(k + h, k), D: cote(0, 0, (k + h) * X + k * Y) }, P[0], P[1], { enleverA: 1, fois: 1, partager: 1 }); };

  A.fabriquer = function (id, d, hasard, avant) {      // avant : la clé des énigmes déjà vues dans la mission, pour ne pas les redonner
    var o = outil(hasard || Math.random), e, i = 0; d = Math.max(0, Math.min(1, d || 0)); do { e = M[id](d, o); e.cle = JSON.stringify(e); } while (avant && avant.indexOf(e.cle) >= 0 && ++i < 30); e.id = id; e.d = d; return e;
  };
  if (typeof module === 'object' && module.exports) module.exports = A; else racine.Algebre = A;
})(typeof window === 'object' ? window : this);
