/* L'Odyssée, comme sur un vase grec : silhouettes noires sur la terre cuite, traits gravés, un peu de blanc et de lie-de-vin. */
(function (R) {
  'use strict';
  var D = R.Dessins, p = D.p, c = D.c, e = D.e, r = D.r, en = D.en, su = D.suite, N = '#1c1210', T = '#e39a55', B = '#f6e6c6', V = '#7d2620';
  function bande(y) { return r(0, y, 360, 20, 0, N) + su(15, function (i) { return p('M' + (i * 24 + 2) + ' ' + (y + 16) + 'V' + (y + 4) + 'h16v8h-8v-3', '', T, 2.4); }); }
  function vase(x) { return D.dr('vas', ['#ee9a52', '#dd7a36', '#b9501f'], 0.5, 0.42, 0.75) + r(0, 0, 360, 300, 0, D.u('vas')) + x + bande(0) + bande(280); }
  function sol(y) { return r(0, y, 360, 300 - y, 0, N) + p('M0 ' + (y + 5) + 'H360', '', T, 1.4); }
  // un marin de profil ; bras : [avant, arrière] en degrés
  function homme(x, y, s, o) {
    o = o || {}; var a = o.bras || [60, 120], q = function (g, l) { var t = g * Math.PI / 180; return D.n(Math.cos(t) * l) + ' ' + D.n(Math.sin(t) * l); };
    return en(x, y, [o.dos ? -s : s, s], p('M-3 -28L-11 -13L-9 0h-7M4 -28L12 -15L10 0h7', '', N, 7) + p('M-9 -58C-14 -44 -12 -34 -12 -26Q0 -20 13 -26C12 -40 11 -50 8 -58Z', N) + p('M-12 -34L-13 -24Q0 -17 14 -24L12 -34Q0 -28 -12 -34Z', o.ulysse ? B : V) + p('M-8 -30v7M-2 -28v7M4 -28v7M9 -30v7', '', N, 1.2)
      + p('M-6 -53l' + q(a[1], 24), '', N, 5.5) + p('M5 -53l' + q(a[0], 25), '', N, 5.5) + p('M-4 -55Q0 -48 4 -55', '', T, 1.2)
      + p('M-8 -62C-12 -78 -4 -84 3 -83C9 -82 10 -76 10 -73L14 -69L10 -67C10 -61 4 -59 0 -59Z', N) + p('M1 -73l5 -1.500l-4 3Z', B) + p('M6 -60L10 -52L0 -58Z', N) + (o.ulysse ? p('M-11 -74C-8 -92 0 -97 3 -98C8 -90 10 -80 10 -77Q0 -80 -11 -74Z', B, N, 1.2) : p('M-9 -76Q0 -88 9 -78', '', V, 4)) + (o.plus || ''));
  }
  // Polyphème : assis, de profil, tourné vers la gauche ; œil : ouvert, ferme, dort
  function geant(x, y, s, o) {
    o = o || {}; var b = o.main || [-62, -70];
    return en(x, y, [o.dos ? -s : s, s], p('M-10 -8L-58 -10L-62 0H-84V9H-46L-4 12H44C62 0 58 -40 46 -78C38 -104 0 -108 -14 -88C-26 -66 -18 -36 -10 -8Z', N) + p('M-6 -82C-14 -60 4 -46 16 -58M-8 -48Q6 -38 22 -46M-4 -34Q8 -26 24 -32M34 -76Q44 -52 38 -28', '', T, 1.6) + p('M-14 -14C10 -26 40 -22 54 -14L50 10H-8Z', V) + p('M-4 -14L0 8M10 -18L14 8M24 -19L28 8M38 -18L42 8', '', T, 1.2)
      + p('M-6 -84L' + (b[0] * 0.5) + ' ' + (b[1] * 0.5 - 26) + 'L' + b[0] + ' ' + b[1], '', N, 15) + c(b[0], b[1], 10, N) + p('M' + (b[0] - 9) + ' ' + (b[1] - 5) + 'l-8 -3M' + (b[0] - 10) + ' ' + b[1] + 'l-9 1M' + (b[0] - 8) + ' ' + (b[1] + 5) + 'l-7 5', '', N, 5)
      + en(0, o.tete || 0, 1, p('M26 -96C36 -132 20 -158 -8 -158C-28 -158 -36 -146 -36 -136L-48 -124L-37 -120C-40 -104 -30 -96 -20 -92C-6 -88 14 -88 26 -96Z', N) + p('M-38 -119C-46 -98 -34 -76 -16 -78C2 -80 8 -100 6 -114C-8 -104 -26 -108 -38 -119Z', V) + su(5, function (i) { return p('M' + (-32 + i * 8) + ' ' + (-104 + (i % 2) * 4) + 'q5 4 1 12', '', T, 1.3); }) + p('M-36 -112Q-28 -108 -20 -112', '', B, 2.4)
        + (o.oeil === 'ferme' ? p('M-32 -134Q-20 -126 -8 -134', '', T, 3) + p('M-28 -131l-2 5M-20 -129v5M-12 -131l2 5', '', T, 1.6) : e(-20, -134, 13, 8, B, T, 1.5) + c(-23, -134, 5, N) + c(-25, -136, 1.6, B)) + p('M-36 -146Q-20 -154 -4 -145', '', T, 2.4) + p('M8 -156C24 -152 32 -130 26 -104', '', T, 1.4) + su(6, function (i) { return p('M' + (-20 + i * 9) + ' ' + (-157 + Math.abs(i - 2) * 3) + 'q3 7 8 5', '', T, 1.3); }) + p('M12 -126q9 -4 8 5t-8 4', '', T, 1.8)));
  }
  function belier(x, y, s, o) {
    o = o || {}; return en(x, y, [o.dos ? -s : s, s], p('M-26 -14V0M-16 -12V0M18 -12V0M27 -14V0', '', N, 5.5) + p('M-38 -26C-42 -46 -20 -54 0 -52C22 -54 42 -46 38 -26C36 -10 -34 -10 -38 -26Z', N) + p('M36 -44C46 -58 58 -56 64 -46L72 -38Q66 -30 54 -32L38 -26Z', N)
      + su(11, function (i) { var a = i % 6, l = i > 5 ? 1 : 0; return p('M' + (-28 + a * 11 + l * 6) + ' ' + (-40 + l * 14) + 'q5 -6 8 0q1 6 -5 5', '', T, 1.4); }) + p('M50 -50C38 -62 28 -46 38 -40C46 -36 50 -46 43 -46', '', B, 4) + c(59, -45, 2, B) + p('M-38 -32q-9 2 -8 12', '', N, 5) + (o.plus || ''));
  }
  function feu(x, y, s) { return en(x, y, s, p('M-26 0L22 -8M-22 -8L26 0', '', N, 6) + '<g class="danse">' + p('M-16 -6C-24 -24 -8 -28 -8 -44C2 -34 0 -28 6 -26C8 -34 6 -38 8 -42C18 -28 22 -16 14 -6Z', V) + p('M-8 -6C-12 -16 -2 -20 -1 -29C6 -20 10 -14 6 -6Z', B) + '</g>'); }
  function fromages(x, y) { return p('M' + x + ' ' + y + 'h74M' + x + ' ' + (y + 26) + 'h74', '', N, 4) + su(6, function (i) { return e(x + 14 + (i % 3) * 23, y - 7 + (i > 2 ? 26 : 0), 9, 6, B, N, 1.6) + p('M' + (x + 8 + (i % 3) * 23) + ' ' + (y - 7 + (i > 2 ? 26 : 0)) + 'h12', '', N, 0.9); }); }
  // la grotte : le noir tout autour, et l'ouverture
  function grotte(ouvre) { return p('M0 0H360V300H0ZM22 262C10 150 40 52 180 46C322 50 352 150 338 262Z', N, '', 0, 'fill-rule="evenodd"') + p('M26 258C16 152 46 58 180 52C316 56 344 152 334 258', '', T, 1.6) + (ouvre ? p('M264 262C258 190 268 140 298 138C326 142 336 190 334 262Z', ouvre === 2 ? '#fbe9bd' : '#f3b36c', N, 3) : ''); }
  function rocher(x, y, s) { return en(x, y, s, p('M-40 0C-52 -40 -36 -92 0 -94C36 -92 50 -40 40 0Z', N, T, 2) + p('M-24 -14C-32 -40 -20 -70 -4 -76M10 -22C22 -40 18 -62 8 -72M-10 -30q8 4 14 -2', '', T, 1.5)); }
  function vagues(y, k) { return r(0, y, 360, 300 - y, 0, N) + su(13, function (i) { return p('M' + (i * 30 - 20 + (k || 0)) + ' ' + (y + 3) + 'c4 -16 22 -16 22 -3c0 8 -11 8 -11 1', '', N, 5) + p('M' + (i * 30 - 12) + ' ' + (y + 20) + 'q8 -7 16 0', '', T, 1.5); }); }
  function navire(x, y, s, o) {
    o = o || {}; return en(x, y, s, p('M0 -34V-140', '', N, 5) + p('M-52 -132Q0 -122 52 -132C64 -100 60 -74 50 -58Q0 -46 -50 -58C-60 -78 -62 -104 -52 -132Z', B, N, 2.5) + su(5, function (i) { return p('M' + (-40 + i * 20) + ' -129Q' + (-45 + i * 22) + ' -92 ' + (-38 + i * 19) + ' -55', '', V, 3.4); }) + p('M-96 -52C-112 -70 -106 -84 -94 -84C-88 -66 -86 -46 -70 -34H72L96 -42C96 -20 86 0 66 0H-62C-82 0 -92 -24 -96 -52Z', N) + p('M-84 -22H88M-78 -12H82', '', T, 1.5) + e(78, -24, 9, 6, B, T, 1.2) + c(80, -24, 3, N) + su(7, function (i) { return p('M' + (-54 + i * 18) + ' -8l-14 26', '', N, 3.4); }) + (o.gens || ''));
  }
  R.Scenes = R.Scenes || {};
  R.Scenes.cyclope = function (k, s) {
    var i, t;
    if (k === 'entrer') {
      if (s.c === 0) return vase(vagues(236) + navire(180, 246, 1.05, { gens: homme(-30, -34, 0.55) + homme(24, -34, 0.55, { ulysse: 1, dos: 1, bras: [20, 150], plus: e(26, -44, 8, 6, B, N, 1.5) }) }));
      return vase(grotte(1) + (s.c === 1 ? '<g class="monte">' + en(296, 262, 0.62, geant(0, -12, 1.25, { main: [-30, -30] })) + '</g>' : '') + sol(258) + fromages(48, 150) + feu(150, 258, 0.8) + belier(98, 258, 0.62) + homme(206, 258, 0.82, { ulysse: 1, bras: [s.c === 2 ? -50 : 10, 130] }) + homme(238, 258, 0.72, { dos: 1, bras: [-30, 70] }) + (s.c === 1 ? '' : homme(296, 258, 0.72, { dos: 1, bras: [200, 80] })));
    }
    if (k === 'pierre') { t = s.n; return vase(grotte(0) + sol(258) + en(290 + t, 0, 1, rocher(0, 262, 1.35)) + su([1, 2, 4, 5][t], function (j) { return homme(214 - j * 34, 258, 0.8, { ulysse: j === 0, bras: [-8, 14], plus: t ? p('M18 -86l5 -6M22 -78l8 -3', '', B, 2) : '' }); }) + geant(66, 252, 0.62, { dos: 1, oeil: 'ferme', tete: 6, main: [-40, -20] })); }
    if (k === 'nom') {
      if (s.c === 0 || s.c === 2) return vase(su(3, function (j) { return p('M' + (190 + j * 58) + ' 262C' + (184 + j * 58) + ' 190 ' + (236 + j * 58) + ' 180 ' + (250 + j * 58) + ' 262Z', N); }) + sol(258) + geant(262, 254, 0.9, { main: [-70, -100] }) + geant(330, 254, 0.7, { main: [-60, -96] }) + homme(60, 258, 0.6, { ulysse: 1, bras: [-60, -120] }));
      return vase(grotte(0) + sol(258) + feu(166, 258, 0.9) + geant(262, 250, s.c === 1 ? 1.02 : 1, { main: [-74, s.c === 1 ? -20 : -64], tete: s.c === 1 ? 4 : 0, oeil: s.c === 1 ? 'ferme' : '' }) + homme(86, 258, 0.95, { ulysse: 1, bras: [-30, 100], plus: p('M22 -72h16l-4 14h-8Z', V, N, 1.5) }) + (s.c < 0 ? bulle(88, 74, '?') : bulle(96, 74, 'Personne')));
    }
    if (k === 'belier') {
      if (s.e === 0) return vase(grotte(1) + sol(258) + belier(166, 252, 2, {}) + (s.x === 'dos' ? homme(150, 150, 0.7, { ulysse: 1, bras: [20, 160] }) : '') + homme(38, 258, 0.76, { ulysse: 1, bras: [-20, 60] }) + rocher(350, 262, 0.7));
      var x = 90 + s.v * 214; return vase(grotte(s.v > 0.6 ? 2 : 1) + (s.v > 0.75 ? p('M298 140L120 262H334V180Z', '#fbe9bd', '', 0, 'opacity=".35"') : '') + geant(182, 236, 0.86, { oeil: 'ferme', dos: x > 176, main: x > 176 ? [Math.max(-96, -(x - 182) / 0.86), -24] : [-(182 - x) / 0.86, -24], tete: 6 }) + sol(258) + en(x, 258, 1.3, belier(0, 0, 1, { plus: p('M-22 -15H16L26 -12', '', T, 12) + p('M-22 -15H16L26 -12', '', V, 9) + p('M-22 -15L-30 -30M4 -15L12 -32', '', T, 7) + p('M-22 -15L-30 -30M4 -15L12 -32', '', V, 4.500) + c(28, -14, 7.500, V, T, 1.5) + p('M24 -20C30 -28 42 -20 40 -13Z', B, N, 1.2) + c(30, -12, 1.3, B) })) + belier(x < 170 ? 306 : 40, 262, 0.55));
    }
    if (k === 'navire') {
      t = s.c === 0; return vase(p('M262 236C258 150 290 122 360 116V260H262Z', N) + p('M276 224C274 160 300 134 350 130', '', T, 1.4) + geant(318, 118, 0.52, { oeil: 'ferme', main: [-66, t ? -120 : -60] }) + (t ? '<g class="tombe-doux">' + en(260, 98, 0.46, rocher(0, 0, 1)) + '</g>' : '') + vagues(236, t ? 8 : 0) + '<g class="berce">' + navire(118, 246, 0.92, { gens: homme(-40, -34, 0.5) + homme(48, -34, 0.62, { ulysse: 1, bras: t ? [-70, -110] : [30, 110] }) }) + '</g>' + (t ? bulle(158, 58, 'Je suis Ulysse !') : ''));
    }
    // il parle à son bélier
    return vase(grotte(2) + sol(258) + geant(226, 250, 0.98, { oeil: 'ferme', tete: 9, main: [-78, -34] }) + belier(110, 258, 1.05, {}));
  };
  function bulle(x, y, t) { var l = t.length * 8.6 + 20; return r(x - l / 2, y - 18, l, 32, 10, B, N, 2) + p('M' + (x - 6) + ' ' + (y + 13) + 'l-2 14l14 -14Z', B, N, 2) + r(x - l / 2 + 3, y - 15, l - 6, 27, 8, B) + '<text x="' + x + '" y="' + (y + 6) + '" text-anchor="middle" font-size="18" fill="' + N + '">' + t + '</text>'; }
})(typeof window === 'object' ? window : global);
