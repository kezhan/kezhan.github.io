/* La portée qui attend : elle défile avec la musique, et s'arrête sur la note à jouer. Portee(toile, notes, { fa, ton, mesure, levee, temps }).dessine(place, prochaine).
 * L'armure : do 0, sol un dièse, ré deux dièses, fa un bémol. Une note hors de l'armure porte son signe. */
(function (R) {
  'use strict';
  var DIATO = { 0: 0, 1: 0, 2: 1, 3: 2, 4: 2, 5: 3, 6: 3, 7: 4, 8: 4, 9: 5, 10: 6, 11: 6 }, ALT = { 1: '♯', 3: '♭', 6: '♯', 8: '♯', 10: '♭' }, ARM = { 0: {}, 7: { 3: '♯' }, 2: { 3: '♯', 0: '♯' }, 5: { 6: '♭' } }, ENCRE = '#2b1a24';
  var SOL = 'M-4.6 20.6C-6 27 3.4 29.4 3.2 22L-.6-33C-2-44.5 6.4-49 7.2-39.6C8-30 -1.6-24.6 -7.6-15.4C-14.6-4.6 -10.2 10.2 1 10.2C10.6 10.2 12.2-4.2 4-7.6C-3.2-10.6 -8.6-2.6 -4.4 2.2';
  // la place sur la portée : 0 sur la première ligne, 1 dans l'interligne au-dessus…
  function degre(m, fa) { return Math.floor(m / 12) * 7 + DIATO[m % 12] - (fa ? 25 : 37) + (fa ? 0 : 0); }      // sol : mi4 (64) sur la première ligne ; fa : sol2 (43)
  function signe(m, ton) { var a = ARM[ton] || {}, d = DIATO[m % 12], s = ALT[m % 12] || ''; return (a[d] || '') === s ? '' : s || '♮'; }
  function Portee(toile, notes, o) {
    var g = toile.getContext('2d'), P = {}, L = 0, H = 0, d = 1;
    P.taille = function () { L = toile.clientWidth; H = toile.clientHeight; d = Math.min(2, R.devicePixelRatio || 1); toile.width = L * d; toile.height = H * d; };
    function alter(x, y, s, e) { g.lineWidth = e * 0.13; g.strokeStyle = g.fillStyle; g.beginPath(); if (s === '♯') { g.moveTo(x - e * 0.16, y - e * 0.8); g.lineTo(x - e * 0.16, y + e * 0.9); g.moveTo(x + e * 0.18, y - e * 0.95); g.lineTo(x + e * 0.18, y + e * 0.75); g.stroke(); g.lineWidth = e * 0.24; g.beginPath(); g.moveTo(x - e * 0.42, y - e * 0.2); g.lineTo(x + e * 0.42, y - e * 0.45); g.moveTo(x - e * 0.42, y + e * 0.45); g.lineTo(x + e * 0.42, y + e * 0.2); g.stroke(); } else if (s === '♭') { g.moveTo(x - e * 0.25, y - e * 1.4); g.lineTo(x - e * 0.25, y + e * 0.5); g.bezierCurveTo(x + e * 0.5, y + e * 0.1, x + e * 0.45, y - e * 0.6, x - e * 0.25, y - e * 0.1); g.stroke(); } else { g.moveTo(x - e * 0.25, y - e); g.lineTo(x - e * 0.25, y + e * 0.4); g.moveTo(x + e * 0.25, y - e * 0.4); g.lineTo(x + e * 0.25, y + e); g.stroke(); g.lineWidth = e * 0.22; g.beginPath(); g.moveTo(x - e * 0.25, y - e * 0.25); g.lineTo(x + e * 0.25, y - e * 0.4); g.moveTo(x - e * 0.25, y + e * 0.4); g.lineTo(x + e * 0.25, y + e * 0.25); g.stroke(); } }
    P.dessine = function (place, suivante) {
      if (!L || toile.clientWidth !== L || toile.clientHeight !== H) P.taille(); if (!L) return; g.setTransform(d, 0, 0, d, 0, 0); g.clearRect(0, 0, L, H);
      var e = Math.min(H / 13, 26), bas = e * 7.6 + (H - e * 13) / 2, i, x0 = e * 6.2, noire = Math.max(e * 3.1, Math.min(L / 6.5, e * 5)), x, y, ici = x0 + noire * 0.55, fa = o.fa; function Y(q) { return bas - q * e / 2; }
      g.fillStyle = 'rgba(226,59,59,.13)'; g.beginPath(); g.roundRect(ici - e * 1.1, bas - e * 6.2, e * 2.2, e * 9.6, e); g.fill(); g.strokeStyle = '#6b5a66'; g.lineWidth = 1.6; for (i = 0; i < 5; i++) { g.beginPath(); g.moveTo(6, Y(i * 2)); g.lineTo(L - 6, Y(i * 2)); g.stroke(); }
      g.save(); g.beginPath(); g.rect(x0 - e * 0.6, 0, L, H); g.clip(); g.strokeStyle = '#6b5a66';
      for (var b = o.levee; b <= o.fin + 0.01; b += o.mesure) { x = ici + (b - place) * noire - noire * 0.36; if (x > x0 - e * 0.6 && x < L) { g.lineWidth = b >= o.fin - 0.01 ? 4 : 1.8; g.beginPath(); g.moveTo(x, Y(0)); g.lineTo(x, Y(8)); g.stroke(); } }
      notes.forEach(function (n) {
        x = ici + (n.b - place) * noire; if (x < -40 || x > L + 40) return; var q = degre(n.m, fa), moi = n === suivante, passe = suivante ? n.b < suivante.b : true, s = signe(n.m, o.ton), v = n.d, r = [0.75, 1.5, 3].indexOf(v) >= 0, vide, haut = q < 4; if (r) v /= 1.5; vide = v >= 2; y = Y(q); g.fillStyle = g.strokeStyle = moi ? '#d8242a' : passe ? '#b9a9b2' : ENCRE;
        g.lineWidth = 1.8; for (i = -2; i >= q; i -= 2) { g.beginPath(); g.moveTo(x - e * 0.95, Y(i)); g.lineTo(x + e * 0.95, Y(i)); g.stroke(); } for (i = 10; i <= q; i += 2) { g.beginPath(); g.moveTo(x - e * 0.95, Y(i)); g.lineTo(x + e * 0.95, Y(i)); g.stroke(); }
        g.lineWidth = e * 0.2; g.beginPath(); g.ellipse(x, y, e * (vide ? 0.55 : 0.62), e * (vide ? 0.38 : 0.45), -0.32, 0, 7); if (vide) g.stroke(); else g.fill(); var tx = x + (haut ? 1 : -1) * e * 0.56, ty = y + (haut ? -1 : 1) * e * 3.1, z = haut ? 1 : -1; if (v < 4) { g.lineWidth = e * 0.15; g.beginPath(); g.moveTo(tx, y); g.lineTo(tx, ty); g.stroke(); }
        for (i = 0; i < (v < 0.45 ? 2 : v < 0.95 ? 1 : 0); i++) { g.lineWidth = e * 0.24; g.beginPath(); g.moveTo(tx, ty + z * i * e * 0.75); g.quadraticCurveTo(tx + e * 0.9, ty + z * (i * 0.75 + 0.8) * e, tx + e * 0.6, ty + z * (i * 0.75 + 1.7) * e); g.stroke(); } if (r) { g.beginPath(); g.arc(x + e * 1.05, y - (q % 2 ? 0 : e * 0.45), e * 0.15, 0, 7); g.fill(); } if (s) alter(x - e * 1.15, y, s, e);
        g.font = '800 ' + (moi ? e * 1.25 : e * 0.88) + 'px "Baloo 2", system-ui, sans-serif'; g.textAlign = 'center'; if (x > x0 - e * 0.2) { var nom = R.Ensemble.nom(n.m).replace(/[♯♭]/, ''); g.fillText(nom, x, bas + e * 4.4); if (/[♯♭]/.test(R.Ensemble.nom(n.m))) alter(x + g.measureText(nom).width / 2 + e * 0.4, bas + e * 4.1, R.Ensemble.nom(n.m).slice(-1), e * 0.72); }
      });
      g.restore(); g.fillStyle = g.strokeStyle = ENCRE;
      if (fa) { g.lineWidth = e * 0.3; g.lineCap = 'round'; g.beginPath(); g.arc(e * 1.25, Y(6), e * 0.3, 0, 7); g.fill(); g.beginPath(); g.moveTo(e * 1.1, Y(6)); g.bezierCurveTo(e * 1.1, Y(8.8), e * 3.1, Y(8.6), e * 2.9, Y(5.6)); g.bezierCurveTo(e * 2.8, Y(3.6), e * 1.9, Y(2.2), e * 0.9, Y(1.4)); g.stroke(); [7, 5].forEach(function (q) { g.beginPath(); g.arc(e * 3.5, Y(q), e * 0.2, 0, 7); g.fill(); }); }
      else { g.save(); g.translate(e * 1.9, Y(2)); g.scale(e / 10.5, e / 10.5); g.lineWidth = 3; g.lineCap = 'round'; g.stroke(new Path2D(SOL)); g.beginPath(); g.arc(-3.6, 20.4, 2.9, 0, 7); g.fill(); g.restore(); }
      var arm = o.ton === 7 ? [[fa ? 6 : 8, '♯']] : o.ton === 2 ? [[fa ? 6 : 8, '♯'], [fa ? 3 : 5, '♯']] : o.ton === 5 ? [[fa ? 2 : 4, '♭']] : []; arm.forEach(function (a, k) { alter(e * (4.35 + k * 0.85), Y(a[0]), a[1], e); });
    };
    return P;
  }
  Portee.degre = degre; Portee.signe = signe; R.Portee = Portee;
})(window);
