/* La maquette de l'arche : un dessin franc, qui ne se fait pas passer pour une photo. Onze pierres en coin, un cintre de bois, une charge.
 * a.etat : { bois, pierres: { 0…10: 1 }, charge }. a.prochaine('g' | 'd') : la pierre à poser de ce côté. a.pose(i), a.enleve(), a.charge(). La clé est la pierre 5. */
(function (R) {
  'use strict';
  var N = 11, CLE = 5;
  function Arche() {
    var a = { N: N, CLE: CLE, bois: false, pierres: {}, charge: 0, chute: null, montee: 0 };
    a.nb = function () { return Object.keys(a.pierres).length; };
    a.prochaine = function (cote) { var i; if (cote === 'g') { for (i = 0; i < CLE; i++) if (!a.pierres[i]) return i; } else for (i = N - 1; i > CLE; i--) if (!a.pierres[i]) return i; return null; };
    a.pretCle = function () { return a.nb() >= N - 1 && !a.pierres[CLE]; }; a.entiere = function () { return a.nb() === N; };
    // enlever le bois : l'arche tient si elle est entière, sinon tout tombe
    a.enleve = function () { a.bois = false; if (a.entiere()) return true; a.chute = { t: performance.now(), l: Object.keys(a.pierres).map(Number) }; a.pierres = {}; return false; };
    a.coin = function (i, x, y, r1, r2) { var p = Math.PI / N, b = Math.PI + i * p, e = b + p, j = 0.008; return [[x + Math.cos(b + j) * r1, y + Math.sin(b + j) * r1], [x + Math.cos(b + j) * r2, y + Math.sin(b + j) * r2], [x + Math.cos(e - j) * r2, y + Math.sin(e - j) * r2], [x + Math.cos(e - j) * r1, y + Math.sin(e - j) * r1]]; };
    a.mesures = function (W, H) { var r2 = Math.min(W * 0.33, H * 0.5), r1 = r2 * 0.7; return { x: W / 2, y: H * 0.72, r1: r1, r2: r2 }; };
    a.peindre = function (c, W, H, t, calme) {
      var m = a.mesures(W, H), x = m.x, y = m.y, r1 = m.r1, r2 = m.r2, TEINTES = ['#cda968', '#c49c58', '#d6b678', '#bf9552', '#d0ae6e'], i, vit = false; c.save(); c.lineJoin = 'round';
      var g = c.createLinearGradient(0, 0, 0, H); g.addColorStop(0, '#2d3338'); g.addColorStop(1, '#3a3a36'); c.fillStyle = g; c.fillRect(0, 0, W, H); c.fillStyle = '#4b463c'; c.fillRect(0, y + r2 * 0.34, W, H);
      // les deux piliers
      [-1, 1].forEach(function (s) { var g0 = x + s * r1, d0 = x + s * r2 * 1.12, gx = Math.min(g0, d0), l = Math.abs(d0 - g0); for (var k = 0; k < 2; k++) { c.fillStyle = TEINTES[(k + (s > 0 ? 2 : 0)) % 5]; c.fillRect(gx + 1, y + r2 * 0.17 * k + 1, l - 2, r2 * 0.17 - 2); } });
      if (a.bois) { c.strokeStyle = '#8a5f38'; c.lineWidth = Math.max(5, r2 * 0.05); c.beginPath(); c.arc(x, y, r1 - c.lineWidth / 2, Math.PI, 2 * Math.PI); c.closePath(); c.stroke(); c.lineWidth *= 0.7; c.beginPath(); for (i = 1; i < 6; i++) { var an = Math.PI + i * Math.PI / 6; c.moveTo(x, y); c.lineTo(x + Math.cos(an) * r1 * 0.95, y + Math.sin(an) * r1 * 0.95); } [-0.72, 0, 0.72].forEach(function (k) { c.moveTo(x + k * r1, y); c.lineTo(x + k * r1, y + r2 * 0.34); }); c.stroke(); }
      // les places vides, en pointillé
      c.setLineDash([4, 5]); c.strokeStyle = 'rgba(255,255,255,.34)'; c.lineWidth = 1.5; for (i = 0; i < N; i++) if (!a.pierres[i] && a.bois) trace(a.coin(i, x, y, r1, r2)), c.stroke(); c.setLineDash([]);
      for (i = 0; i < N; i++) if (a.pierres[i]) pierre(i, 0, 0, 0);
      if (a.chute) { var q = (t - a.chute.t) / 900; if (calme || q > 1) q = 1; else vit = true; a.chute.l.forEach(function (k) { var s = k < CLE ? -1 : 1, bas = y + r2 * 0.27, cx = x + (k - CLE) / CLE * r1 * 0.8, P = a.coin(k, x, y, r1, r2), my = (P[0][1] + P[2][1]) / 2, mx = (P[0][0] + P[2][0]) / 2; pierre(k, (cx - mx) * q, Math.min(bas - (k % 3) * r2 * 0.09 - my, (bas - my) * q * q * 1.15), s * q * (1 + k % 4 * 0.5)); }); }
      if (a.charge) { var n = a.charge; for (i = 0; i < n; i++) { c.fillStyle = TEINTES[(i * 2) % 5]; c.fillRect(x - r2 * (0.42 - i * 0.1), y - r2 * 1.13 - i * r2 * 0.12, r2 * (0.84 - i * 0.2), r2 * 0.11); } if (!calme) vit = true; [-1, 1].forEach(function (s) { c.strokeStyle = '#ffe2a3'; c.lineWidth = 3 + n; c.setLineDash([9, 9]); c.lineDashOffset = calme ? 0 : -t / 45; c.beginPath(); c.moveTo(x, y - r2 * 1.02); for (var k = 0; k <= 20; k++) { var an = -Math.PI / 2 + s * k / 20 * Math.PI / 2; c.lineTo(x + Math.cos(an) * (r1 + r2) / 2, y + Math.sin(an) * (r1 + r2) / 2); } c.lineTo(x + s * (r1 + r2) / 2, y + r2 * 0.3); c.stroke(); c.setLineDash([]); }); }
      c.restore(); return vit;
      function trace(P) { c.beginPath(); P.forEach(function (p, k) { c[k ? 'lineTo' : 'moveTo'](p[0], p[1]); }); c.closePath(); }
      function pierre(k, dx, dy, r) { var P = a.coin(k, x, y, r1, r2), mx = (P[0][0] + P[2][0]) / 2, my = (P[0][1] + P[2][1]) / 2; c.save(); c.translate(mx + dx, my + dy); c.rotate(r); c.translate(-mx, -my); trace(P); c.fillStyle = k === CLE ? '#e8c987' : TEINTES[k % 5]; c.fill(); c.strokeStyle = '#7b5c2c'; c.lineWidth = 1.5; c.stroke(); c.restore(); }
    };
    return a;
  }
  R.Arche = Arche; if (typeof module === 'object' && module.exports) module.exports = Arche;
})(typeof window !== 'undefined' ? window : this);
