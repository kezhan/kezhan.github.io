/* La fable, comme une gravure sur du papier crème : des traits d'encre, des hachures, et trois couleurs posées à la main. */
(function (R) {
  'use strict';
  var D = R.Dessins, p = D.p, c = D.c, e = D.e, r = D.r, en = D.en, su = D.suite, n = D.n, N = '#2b2320', F = '#d9793a', J = '#f7c531', A = D.alea(11), H = [];
  for (var q = 0; q < 90; q++) H.push(A());
  function hach(x, y, l, h, k, pente, w) { return p(D.suite(k, function (i) { var u = x + l * i / k, d = H[i % 90] * 5; return 'M' + n(u) + ' ' + n(y + d) + 'l' + n(pente) + ' ' + n(h - d - H[(i + 9) % 90] * 5); }), '', N, w || 1); }
  function fond(ciel) {
    return D.dg('gra', ciel || ['#e4eef0', '#f6ecd2', '#f3e3bd']) + r(0, 0, 360, 300, 0, D.u('gra')) + p('M0 206C60 176 110 190 160 196S290 172 360 190V300H0Z', '#dfe3b8', N, 1.4) + p('M262 190v-30l9 -20l9 20v30ZM280 192v-20h26v20M306 192v-13l14 -9l14 9v13', '#f3e3bd', N, 1.4) + p('M271 140v-9M268 134h6', '', N, 1.4)
      + hach(6, 204, 150, 12, 26, -7) + hach(190, 194, 160, 12, 28, 7) + p('M0 232C90 214 220 226 360 216V300H0Z', '#c5d293', N, 1.6) + hach(4, 238, 350, 14, 44, -8, 0.9) + su(9, function (i) { return p('M' + (14 + i * 41) + ' ' + (268 + H[i] * 20) + 'q-3 -10 -7 -13m7 13q0 -11 2 -16m-2 16q3 -9 8 -11', '', N, 1.3); });
  }
  function arbre() {
    return p('M-8 300C22 250 26 170 14 100C8 60 -4 30 -10 0H58C54 34 58 58 72 84C104 76 168 82 236 74C246 74 246 82 236 84C176 92 118 92 78 104C68 160 72 246 104 300Z', '#b98d5e', N, 2) + p('M20 290C40 230 42 150 30 70M40 296C54 240 54 170 46 90M62 292C58 230 58 170 62 110M84 90C120 84 170 88 220 80', '', N, 1.2) + hach(56, 116, 16, 160, 7, 3, 1) + hach(90, 90, 120, 7, 26, 5, 0.9) + p('M34 150q10 -8 18 2q-6 12 -18 -2Z', '#8a6238', N, 1.3)
      + su(16, function (i) { var x = -14 + (i % 8) * 34 + H[i] * 12, y = (i < 8 ? 2 : 26) + H[i + 20] * 14; return feuilles(x, y, 0.9 + H[i + 5] * 0.5, i); }) + feuilles(222, 72, 0.7, 3) + feuilles(196, 68, 0.6, 5);
  }
  function feuilles(x, y, s, i) { return en(x, y, s, p('M-26 4C-30 -10 -16 -20 -8 -14C-4 -26 14 -24 16 -12C28 -14 32 2 22 8C22 20 4 22 -2 14C-10 22 -26 16 -26 4Z', i % 3 ? '#a9bf6d' : '#c9c674', N, 1.5) + p('M-14 4q5 -7 9 0M2 -6q5 -7 9 0M6 8q5 -6 9 -1M-6 -8q4 -5 7 0', '', N, 1)); }
  // le corbeau, posé en (0,0) ; bec : 0 fermé, 1 grand ouvert ; o.fier : il gonfle la poitrine
  function corbeau(x, y, s, o) {
    o = o || {}; var g = o.fier || 0, b = o.bec || 0;
    return en(x, y, s, p('M-4 -4l-3 9M6 -4l-1 9', '', N, 3) + p('M-62 14L-30 -16C-28 -44 ' + n(-8 + g * 4) + ' ' + n(-54 - g * 4) + ' ' + n(12 + g * 6) + ' -50C' + n(30 + g * 9) + ' -44 ' + n(28 + g * 9) + ' -10 4 -2C-14 2 -30 -2 -40 4Z', '#3b3a4c', N, 2) + p('M-34 -14C-20 -36 0 -34 4 -22C2 -8 -18 0 -44 4M-28 -12q8 6 18 0M-20 -20q8 6 18 0M-36 -4q8 5 16 0', '', '#9da3c4', 1.6)
      + en(18 + g * 5, -56 - g * 6, 1, p('M12 -3L36 ' + n(1 - b * 5) + 'L10 3Z', '#5b5a68', N, 1.5) + en(10, 3, 1, p('M0 -2L24 0L1 5Z', '#5b5a68', N, 1.5), b * 24) + c(0, 0, 14, '#3b3a4c', N, 2) + p('M-9 -9l-5 -7M-3 -13l-2 -8M4 -13l2 -7', '', N, 2.6) + c(4, -3, 4.2, '#fff', N, 1) + (o.oeil === 'clos' ? p('M0 -3q4 4 8 0', '', N, 2.2) : c(5, -3, 2, N)) + hach(-9, 2, 10, 8, 5, -2, 0.8), g * -8) + (o.fromage ? en(54 + g * 5, -54 - g * 6, 1, fromage(1)) : ''));
  }
  function fromage(s) { return en(0, 0, s, p('M-15 9V-3L12 -11Q18 -4 17 9Z', J, N, 1.8) + p('M-15 -3L17 -1', '', N, 1.2) + e(-6, 4, 2.6, 2.2, '#dfa31c', N, 0.8) + e(6, 4.5, 3.2, 2.4, '#dfa31c', N, 0.8)); }
  // le renard, de profil, vers la gauche quand s < 0
  function renard(x, y, s, o) {
    o = o || {}; return en(x, y, Array.isArray(s) ? s : [s, s], p('M-34 -20C-74 -8 -92 -38 -84 -62C-72 -44 -52 -50 -32 -36Z', F, N, 2) + p('M-84 -62C-92 -44 -86 -28 -74 -22C-76 -36 -78 -48 -84 -62Z', '#fff4dc', N, 1.4) + p('M-34 0L-30 -24C-42 -52 2 -58 22 -52L26 0H16L12 -20H-16L-22 0Z', F, N, 2) + p('M6 -52C2 -34 10 -24 22 -22L26 -50Z', '#fff4dc', N, 1.3) + p('M-34 0h13M15 0h13', '', N, 5)
      + en(24, -62, 1, p('M-14 -10L-15 -34L0 -18ZM4 -18L15 -34L16 -8Z', F, N, 1.8) + p('M-10 -14L-11 -25L-4 -18Z', N) + p('M-16 -8C-10 -24 12 -22 18 -8L40 6C38 12 20 14 8 12C-6 14 -18 4 -16 -8Z', F, N, 2) + p('M8 12C10 4 22 4 40 6C36 13 20 14 8 12Z', '#fff4dc', N, 1.2) + c(39, 5, 3.4, N) + (o.oeil === 'malin' ? p('M4 -5q6 -5 11 1', '', N, 2.6) : e(9, -3, 2.6, 3.4, N)), o.tete || 0) + hach(-28, -44, 26, 14, 9, 5, 0.9) + (o.chapeau ? en(34, -88, 1, p('M-16 6H18L10 -8H-6Z', '#8a3b2a', N, 1.6) + p('M-6 -6C-20 -26 -30 -14 -26 -6', '#fff4dc', N, 1.4), 12) : '') + (o.fromage ? en(66, -52, 1.1, fromage(1)) : ''));
  }
  function odeur(k) { return su(3, function (i) { return i < k ? '' : p('M' + (262 - i * 62) + ' ' + (196 - i * 26) + 'c-14 -8 -4 -18 -18 -26c-12 -6 -4 -16 -14 -22', '', i === k ? '#d29a10' : '#dcb957', i === k ? 6 : 4, i === k ? 'class="halo2"' : ''); }); }
  R.Scenes = R.Scenes || {};
  R.Scenes.corbeau = function (k, s) {
    var P = { fromage: 1 };
    if (k === 'odeur') { var x = [312, 292, 240, 186][s.n]; return fond() + arbre() + corbeau(150, 82, 0.92, P) + odeur(s.n) + renard(x, 284, [-0.86, 0.86], { tete: -8 - s.n * 8 }); }
    if (k === 'parler') { P = [{ fromage: 1 }, { fromage: 1, oeil: 'clos' }, { fromage: 1, fier: 0.7 }, { fromage: 1, fier: 1 }][s.c] || P; return fond() + arbre() + corbeau(150, 82, 0.92, P) + (s.c === 1 ? p('M206 40l12 -8M210 52h14M204 28l6 -12', '', N, 2.4) : s.c > 1 ? note(226, 40) + note(250, 58) : '') + renard(200, 284, [-0.98, 0.98], { tete: -26, oeil: s.c > 1 ? 'malin' : '', chapeau: s.c !== 1 }); }
    if (k === 'coeur') return fond(['#f7dfae', '#fbedc8', '#f3e3bd']) + arbre() + corbeau(150, 82, 0.92, { fromage: 1, fier: 1, oeil: 'clos' }) + renard(200, 284, [-0.98, 0.98], { tete: -26, oeil: 'malin' }) + pensee(292, 72, fromage(1.3)) + pensee(262, 130, '', 1);
    if (k === 'bec') {
      var v = s.e ? 1 : s.v, y = s.e ? 252 : 34 + Math.max(0, v - 0.8) * 5 * 60, f = s.fini;
      return fond(['#f7dfae', '#fbedc8', '#f3e3bd']) + arbre() + corbeau(150, 82, 0.92, { bec: v, fier: v, fromage: v <= 0.8 }) + (v > 0.35 ? note(222, 26) : '') + (v > 0.6 ? note(248, 44) + note(262, 20) : '') + (v > 0.8 && !f ? '<g' + (s.e ? ' class="halo2"' : '') + '>' + en(208, y, s.e ? 1.5 : 1, fromage(1)) + '</g>' : '') + renard(f ? 250 : 292, 284, [-0.98, 0.98], { tete: f ? 0 : -24 + v * 10, oeil: 'malin', fromage: f });
    }
    return fond(['#eec9a0', '#f7dfae', '#f3e3bd']) + arbre() + corbeau(150, 82, 0.92, s.c === 0 ? { oeil: 'clos' } : s.c === 1 ? { bec: 0.8, fier: 0.5 } : s.c === 2 ? { bec: 0.3 } : {}) + (s.c === 1 ? p('M206 34l14 -8M210 46h16', '', N, 2.4) : '') + renard(280, 284, [0.92, 0.92], { fromage: 1, oeil: 'malin' });
  };
  function note(x, y) { return e(x, y + 14, 5, 4, N) + p('M' + (x + 4) + ' ' + (y + 13) + 'V' + (y - 4) + 'q8 2 8 10', '', N, 2.2); }
  function pensee(x, y, t, z) { return z ? c(x, y, 6, '#fffaf0', N, 1.4) + c(x - 10, y + 16, 4, '#fffaf0', N, 1.4) : e(x, y, 44, 32, '#fffaf0', N, 1.8) + en(x, y, 1, t); }
})(typeof window === 'object' ? window : global);
