/* Derrière les autres écrans des olympiades : le stade, sur la pelouse. Le menu : les médailles à gagner ; elles prennent la couleur du résultat (dedans.css).
 * Pendant une épreuve, la foule est loin et floue, la piste est sous les pieds de Bondi. */
(function () {
  'use strict';
  var O = Lieu.outils('#2e2a3b'), S = O.S, r = O.r, p = O.p, HAB = ['#ef5350', '#ffc93c', '#3f9ad6', '#59b368', '#ba68c8', '#ff9d4d', '#ffffff'];
  function defs() {
    var i, s = '<defs>' + O.degrade('d-azur', [[0, '#5bb8ee'], [1, '#d2f0fc']]) + O.degrade('d-gazon', [[0, '#8ad46d'], [1, '#5bb153']]) + O.degrade('d-tartan', [[0, '#d9683f'], [1, '#e98358']]) + '<pattern id="d-foule" width="182" height="52" patternUnits="userSpaceOnUse"><rect width="182" height="52" fill="#8fbfdc"/><path d="M0 25H182M0 51H182" stroke="#74a8c8" stroke-width="3"/>';
    for (i = 0; i < 14; i++) { var x = (i % 7) * 26 + 13, y = i < 7 ? 12 : 38; s += '<path d="M' + (x - 9) + ' ' + (y + 13) + 'q0-9 9-9t9 9z" fill="' + HAB[Math.floor(O.hasard(i + 1) * 7)] + '"/><circle cx="' + x + '" cy="' + y + '" r="6.500" fill="' + ['#a9744a', '#d9a05b', '#b9b3c6', '#f4efe6', '#8a5a3a'][Math.floor(O.hasard(i * 3 + 2) * 5)] + '"/>'; }
    return s + '</pattern></defs>';
  }
  function gradins(T, haut, bas, a) {
    var X, f = r(0, 0, T.W, T.H, 'url(#d-azur)', 0, 0) + '<g opacity="' + a + '"><path d="M0 ' + haut + 'Q' + T.W / 2 + ' ' + (haut + 24) + ' ' + T.W + ' ' + haut + 'V' + bas + 'H0z" fill="url(#d-foule)"/>';
    for (X = T.W / 8; X < T.W; X += T.W / 4) f += '<path d="M' + X + ' ' + haut + 'V' + bas + '" stroke="#e2eff7" stroke-width="9"/>';
    f += '<path d="M0 ' + haut + 'Q' + T.W / 2 + ' ' + (haut + 24) + ' ' + T.W + ' ' + haut + '" fill="none" stroke="#fff" stroke-width="7"/></g>';
    return f + r(-5, bas - 4, T.W + 10, 20, '#2b6ca6', 0, 0).replace('/>', ' opacity="' + a + '"/>') + r(-5, bas - 7, T.W + 10, 6, '#fff', 0, 0);
  }
  function gazon(T, y) { var i, f = r(-5, y, T.W + 10, T.H - y + 5, 'url(#d-gazon)', 0, 0); for (i = -4; i < 8; i += 2) f += p('M' + T.W * (0.5 + (i - 2) * 0.09) + ' ' + y + 'h' + T.W * 0.09 + 'L' + T.W * (0.5 + (i - 1) * 0.24) + ' ' + T.H + 'h-' + T.W * 0.24 + 'z', '#fff', 0).replace('/>', ' opacity=".12"/>'); return f; }
  // la piste vue de côté : huit couloirs, plus larges vers nous
  function piste(T, y, h) { var i, s = r(-5, y, T.W + 10, h, 'url(#d-tartan)', 0, 0) + '<path d="M0 ' + y + 'H' + T.W + 'M0 ' + (y + h) + 'H' + T.W + '" stroke="#fff" stroke-width="4"/>'; for (i = 1; i < 8; i++) s += '<path d="M0 ' + (y + h * (i / 8 * 0.5 + i * i / 64 * 0.5)) + 'H' + T.W + '" stroke="#fff" stroke-width="' + (1.4 + i * 0.22) + '" opacity=".85"/>'; return s; }
  function fanions(T, y) { var i, n = T.debout ? 10 : 22, w = T.W / n * 0.58, f = '<path d="M-10 ' + y + 'Q' + T.W / 2 + ' ' + (y + 36) + ' ' + (T.W + 10) + ' ' + y + '" fill="none"' + S(2.4) + '/>'; for (i = 0; i < n; i++) { var k = (i + 0.5) / n; f += p('M' + (T.W * k - w / 2) + ' ' + (y + 72 * k * (1 - k)) + 'h' + w + 'l-' + w / 2 + ' ' + w + 'z', HAB[i % 6], 2.2); } return f; }
  Lieu.dedans({
    stade: function (T) {
      var b = T.boite('#epreuves'), h = b ? b.y - 8 : T.H * 0.3, f = defs() + gradins(T, 60 * T.px, h, 0.55) + fanions(T, 58 * T.px) + gazon(T, h + 14);
      return f + piste(T, T.H - (T.debout ? 30 : 44), 60);
    },
    jeu: function (T) { var y = T.H * (T.debout ? 0.72 : 0.7), h = 60 * T.px; return defs() + gradins(T, h + (T.debout ? 90 : 60), y - 60, 0.42) + gazon(T, y - 48) + piste(T, y, T.H * (T.debout ? 0.17 : 0.2)); },
    fete: function (T) {
      var y = T.H * 0.66, i, f = defs() + gradins(T, 70 * T.px, y, 0.9) + fanions(T, 66 * T.px) + gazon(T, y + 14) + piste(T, T.H * 0.86, T.H * 0.2);
      for (i = 0; i < 70; i++) f += '<rect x="' + O.hasard(i + 1) * T.W + '" y="' + O.hasard(i * 5 + 3) * T.H * 0.95 + '" width="9" height="5" rx="1" fill="' + HAB[i % 6] + '" transform="rotate(' + O.hasard(i * 7) * 180 + ' ' + O.hasard(i + 1) * T.W + ' ' + O.hasard(i * 5 + 3) * T.H * 0.95 + ')"/>';
      return f;
    }
  }, '#epreuves');
})();
