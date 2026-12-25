// node outils/fabriquer.js <graine> <secondes> : fait jouer l'adversaire du jeu contre lui-même et garde les positions qui sont de bons problèmes.
// Rend une ligne par problème : { th: figure, fen, c: 'd4f5', n: nombre de pièces, g: gain }. (retourner() met toujours les blancs au trait.)
'use strict';
var E = require('../moteur.js'), T = require('../tactique.js');
var g = +process.argv[2] || 1, fin = Date.now() + 1000 * (+process.argv[3] || 60), compte = {};
function h() { g = (g + 0x6D2B79F5) | 0; var t = Math.imul(g ^ g >>> 15, 1 | g); t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t; return ((t ^ t >>> 14) >>> 0) / 4294967296; }
function fen(s) { var r = [], y, x, l, v, p; for (y = 0; y < 8; y++) { l = ''; v = 0; for (x = 0; x < 8; x++) { p = s.sq[y * 8 + x]; if (!p) v++; else { if (v) l += v; v = 0; l += p.c === 'w' ? p.t : p.t.toLowerCase(); } } r.push(l + (v || '')); } return r.join('/') + ' w - - 0 1'; }
function retourner(s) { var l = []; for (var y = 7; y >= 0; y--) { var r = ''; for (var x = 0; x < 8; x++) { var p = s.sq[y * 8 + x]; r += p ? (p.c === 'b' ? p.t : p.t.toLowerCase()) : '.'; } l.push(r); } return E.creer(l, { tour: 'w' }); }
function nom(i) { return 'abcdefgh'[i % 8] + (8 - Math.floor(i / 8)); }
function garde(th, s, m, n, gain) { compte[th] = (compte[th] || 0) + 1; console.log(JSON.stringify({ th: th, t: m.t, fen: fen(s), c: nom(m.de) + nom(m.a), n: n, g: gain })); }
function essayer(s) {
  if (E.enEchec(s, 'w')) return; var n = s.sq.filter(Boolean).length; if (n > 20) return;
  var tous = E.coups(s), mats = T.peutMater(s), b = T.bilan(s), echecs;
  if (mats.length === 1 && !mats[0].promo) { echecs = tous.filter(function (m) { return E.enEchec(E.jouer(s, m), 'b'); }); if (echecs.length >= 3) garde('mat1', s, mats[0], n, 0); return; }
  if (mats.length) return;
  if (n <= 14 && h() < 0.6) { var deux = [], k; for (k = 0; k < tous.length && deux.length < 2; k++) if (T.mateEnDeux(s, tous[k])) deux.push(tous[k]); if (deux.length === 1 && !deux[0].promo && E.coups(E.jouer(s, deux[0])).length <= 6) { garde('mat2', s, deux[0], n, 0); return; } }
  if (Math.abs(b) > 7) return;
  tous.forEach(function (m) {
    if (m.promo || m.ep) return;
    var f = T.figure(s, m), prises = tous.filter(function (c) { return c.prise; }), th = m.prise ? (f ? null : 'prise') : f && f.nom; if (!th || th === 'prise' && (prises.length < 3 || s.sq[m.a].t === 'P')) return;
    if (T.gain(s, m, 1) < 2) return; var x = T.gain(s, m, 2); if (x < 2 || x > 50) return;
    if (tous.some(function (c) { return c !== m && T.gain(s, c, 1) > x - 1 && T.gain(s, c, 2) > x - 1; })) return;
    var t = E.jouer(s, m), r = T.reponse(t, 1).coup, u = E.jouer(t, r), best = null, bv = -1e9;      // ensuite, on prend bien une des pièces visées
    if (th !== 'prise') { E.coups(u).forEach(function (c) { var v = T.gain(u, c, 1); if (v > bv) { bv = v; best = c; } }); if (!best || !best.prise) return; var par = f.par; if (best.de !== par && best.de !== m.a) return; }
    garde(th, s, m, n, x);
  });
}
// troisième argument : une figure rare (clouage, decouverte), cherchée sur des positions semées au hasard plutôt que dans des parties
var RARE = process.argv[4];
while (RARE && Date.now() < fin) {
  var l = [], i, sq = []; for (i = 0; i < 64; i++) sq.push('.');
  var poser = function (c) { var k; do { k = 'Pp'.indexOf(c) >= 0 ? 8 + Math.floor(h() * 48) : Math.floor(h() * 64); } while (sq[k] !== '.'); sq[k] = c; };
  var au = function (m) { return m[Math.floor(h() * m.length)]; };
  var tas = 'KkPPPppp' + (RARE === 'clouage' ? au('BBRQ') : au('BBRQ') + au('NNBR')) + au('RQRQrn') + au('rqrqbn') + au('rbn') + (h() < 0.5 ? 'pP' : ''); tas.split('').forEach(poser);
  for (i = 0; i < 8; i++) l.push(sq.slice(i * 8, i * 8 + 8).join(''));
  var z = E.creer(l, { tour: 'w' }), kw = E.roi(z, 'w'), kb = E.roi(z, 'b');
  if (E.enEchec(z, 'b') || E.enEchec(z, 'w') || Math.max(Math.abs(kw % 8 - kb % 8), Math.abs((kw >> 3) - (kb >> 3))) < 2) continue;
  if (E.coups(z).some(function (m) { var f = !m.prise && T.figure(z, m); return f && f.nom === RARE && T.gain(z, m, 1) >= 2; })) essayer(z);
}
while (Date.now() < fin) {
  var s = E.depuisFEN(E.DEPART), d = 0, na = h() < 0.5 ? 2 : 1, nb = h() < 0.5 ? 2 : 1;
  while (!E.statut(s) && d++ < 160 && Date.now() < fin) { s = E.jouer(s, E.choisir(s, s.tour === 'w' ? na : nb, h)); if (d > 16) essayer(s.tour === 'w' ? s : retourner(s)); }
}
console.error(JSON.stringify(compte));
