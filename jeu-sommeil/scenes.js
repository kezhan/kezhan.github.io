/* The eight rooms of the dormouse's hotel: what each one draws and the levers it offers. Numbers: calculs.js. Words: plats.js. The engine is the one of the quantum café (../jeu-quantique/jeu.js).
 * A scene: { etat() → S ; leviers(S, L) ; temps(S, dt) ; dessine(c, w, h, S, t) ; vu(S) → true once the thing to see has been seen } */
(function () {
  'use strict';
  var K = window.Sommeil, PI = Math.PI, min = Math.min, max = Math.max, round = Math.round, floor = Math.floor, F = '"Baloo 2", system-ui, sans-serif';
  var C = { clair: '#fdf3dc', or: '#ffc94d', vert: '#9be08a', bleu: '#8fd8ff', rose: '#ff9db8', encre: '#21160f', mur: '#4a3879', mur2: '#433270', sol: '#241a3d', carte: '#2b1f4d', bord: '#8a73c4' };
  function T(t) { return window.Langues && Langues.t ? Langues.t(t) : t; }
  function deci(v, n) { return v.toFixed(n).replace('.', ',').replace('-', '− '); }
  function deux(n) { return (n < 10 ? '0' : '') + n; }
  function rond(c, x, y, r, k) { c.beginPath(); c.arc(x, y, max(0, r), 0, 7); c.fillStyle = k; c.fill(); }
  function oval(c, x, y, a, b, k, r) { c.beginPath(); c.ellipse(x, y, max(0, a), max(0, b), r || 0, 0, 7); c.fillStyle = k; c.fill(); }
  function rect(c, x, y, w, h, r, k, b) { if (w <= 0 || h <= 0) return; c.beginPath(); if (c.roundRect) c.roundRect(x, y, w, h, r); else c.rect(x, y, w, h); if (k) { c.fillStyle = k; c.fill(); } if (b) { c.strokeStyle = b; c.lineWidth = 3; c.stroke(); } }
  function ligne(c, p, k, e) { c.beginPath(); p.forEach(function (q, i) { c[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); c.strokeStyle = k; c.lineWidth = e || 3; c.lineCap = c.lineJoin = 'round'; c.stroke(); }
  function texte(c, t, x, y, n, k, a, large) { t = T(t); c.fillStyle = k || C.clair; c.textAlign = a || 'center'; c.textBaseline = 'middle'; c.font = '700 ' + n + 'px ' + F; while (large && n > 11 && c.measureText(t).width > large) { n--; c.font = '700 ' + n + 'px ' + F; } c.fillText(t, x, y); }
  function vers(a, b, dt, v) { var x = a + (b - a) * min(1, dt * (v || 6)); return Math.abs(b - x) < 0.002 * max(1, Math.abs(b)) ? b : x; }
  function pas(a, b, d) { return a < b ? min(b, a + d) : max(b, a - d); }                     // at a steady speed
  function gros(w, h) { return max(18, min(36, min(w, h) * 0.066)); }
  function piece(c, w, h, bas) { var n = max(6, round(w / 70)), k = w / n, i; for (i = 0; i < n; i++) { c.fillStyle = i % 2 ? C.mur2 : C.mur; c.fillRect(i * k, 0, k + 1, h); } c.fillStyle = C.sol; c.fillRect(0, bas, w, h - bas); c.fillStyle = '#8c5a3c'; c.fillRect(0, bas, w, 7); }
  function cadre(c, x, y, W, H) { rect(c, x, y, W, H, 14, C.carte, C.bord); }
  function titre(c, w, g, a, b, k) { texte(c, a, w / 2, g * 1.15, g, C.or, 'center', w - 26); if (b) texte(c, b, w / 2, g * 2.4, g * 0.78, k || C.clair, 'center', w - 26); }
  function teinte(a, b, p) { var f = function (s, i) { return parseInt(s.substr(i, 2), 16); }; return 'rgb(' + [1, 3, 5].map(function (i) { return round(f(a, i) + (f(b, i) - f(a, i)) * p); }).join(',') + ')'; }
  /* a dormouse's head: x, y = middle, u = its width, o = how wide the eyes are open (0 to 1) */
  function loir(c, x, y, u, o) {
    [-1, 1].forEach(function (s) { oval(c, x + s * u * 0.33, y - u * 0.33, u * 0.15, u * 0.17, '#8d8b96'); oval(c, x + s * u * 0.33, y - u * 0.32, u * 0.09, u * 0.1, '#d9a4a8'); });
    c.beginPath(); c.moveTo(x - u * 0.44, y - u * 0.02); c.bezierCurveTo(x - u * 0.4, y - u * 0.46, x + u * 0.4, y - u * 0.46, x + u * 0.44, y - u * 0.02); c.bezierCurveTo(x + u * 0.42, y + u * 0.26, x + u * 0.16, y + u * 0.42, x, y + u * 0.42); c.bezierCurveTo(x - u * 0.16, y + u * 0.42, x - u * 0.42, y + u * 0.26, x - u * 0.44, y - u * 0.02); c.fillStyle = '#a5a3ae'; c.fill(); oval(c, x, y + u * 0.2, u * 0.23, u * 0.2, '#f1eee8');
    [-1, 1].forEach(function (s) { var X = x + s * u * 0.2, Y = y - u * 0.04; oval(c, X, Y, u * 0.115, u * 0.09, '#5b5866'); if (o > 0.12) { oval(c, X, Y, u * 0.066, u * 0.066 * o, C.encre); rond(c, X + u * 0.02, Y - u * 0.02 * o, u * 0.018, '#fff'); } else ligne(c, [[X - u * 0.06, Y], [X, Y + u * 0.03], [X + u * 0.06, Y]], C.encre, max(1.5, u * 0.025)); ligne(c, [[x + s * u * 0.12, y + u * 0.18], [x + s * u * 0.44, y + u * 0.12]], '#e8e4da', max(1, u * 0.012)); ligne(c, [[x + s * u * 0.12, y + u * 0.22], [x + s * u * 0.43, y + u * 0.24]], '#e8e4da', max(1, u * 0.012)); });
    oval(c, x, y + u * 0.12, u * 0.055, u * 0.04, '#c9727c'); ligne(c, [[x - u * 0.07, y + u * 0.24], [x, y + u * 0.27], [x + u * 0.07, y + u * 0.24]], C.encre, max(1.5, u * 0.02));
  }
  /* a person's head, seen from the front; o = eyes, k = hair */
  function tete(c, x, y, u, o, k, long) { if (long) rect(c, x - u * 0.45, y - u * 0.3, u * 0.9, u * 0.85, u * 0.25, k); oval(c, x, y, u * 0.36, u * 0.44, '#e9b48c'); c.beginPath(); c.moveTo(x - u * 0.38, y - u * 0.02); c.bezierCurveTo(x - u * 0.45, y - u * 0.6, x + u * 0.45, y - u * 0.6, x + u * 0.38, y - u * 0.02); c.quadraticCurveTo(x + u * 0.22, y - u * 0.28, x - u * 0.05, y - u * 0.24); c.quadraticCurveTo(x - u * 0.28, y - u * 0.24, x - u * 0.38, y - u * 0.02); c.fillStyle = k; c.fill(); [-1, 1].forEach(function (s) { var X = x + s * u * 0.14; if (o > 0.12) oval(c, X, y + u * 0.02, u * 0.04, u * 0.05 * o, C.encre); else ligne(c, [[X - u * 0.05, y + u * 0.02], [X, y + u * 0.04], [X + u * 0.05, y + u * 0.02]], C.encre, max(1.5, u * 0.025)); if (o < 0.6) ligne(c, [[X - u * 0.05, y + u * 0.11], [X + u * 0.05, y + u * 0.11]], '#b97f63', max(1, u * 0.02)); }); ligne(c, [[x - u * 0.08, y + u * 0.24], [x, y + u * (o > 0.5 ? 0.27 : 0.22)], [x + u * 0.08, y + u * 0.24]], '#8c3f35', max(1.5, u * 0.025)); }
  /* a bed seen from the side, someone in it: x, y = bottom left, W = its length */
  function lit(c, x, y, W, k, qui) { var H = W * 0.34; rect(c, x, y - H * 1.25, W * 0.05, H * 1.25, 4, '#8c5a3c'); rect(c, x + W * 0.95, y - H * 0.85, W * 0.05, H * 0.85, 4, '#8c5a3c'); rect(c, x + W * 0.03, y - H * 0.5, W * 0.94, H * 0.3, 5, '#fdf3dc'); rect(c, x + W * 0.07, y - H * 0.78, W * 0.24, H * 0.34, 9, '#fff'); qui(x + W * 0.21, y - H * 0.95, W * 0.24); c.beginPath(); c.moveTo(x + W * 0.28, y - H * 0.22); c.lineTo(x + W * 0.28, y - H * 0.62); c.quadraticCurveTo(x + W * 0.5, y - H * 1.12, x + W * 0.72, y - H * 0.8); c.quadraticCurveTo(x + W * 0.9, y - H * 0.8, x + W * 0.96, y - H * 0.5); c.lineTo(x + W * 0.96, y - H * 0.22); c.closePath(); c.fillStyle = k; c.fill(); }
  function zzz(c, x, y, u, t) { for (var i = 0; i < 3; i++) { var p = (t * 0.35 + i / 3) % 1; c.globalAlpha = Math.sin(p * PI); texte(c, 'z', x + u * p * 1.1 + Math.sin(p * 7) * u * 0.1, y - u * p * 1.5, max(12, u * (0.3 + p * 0.35)), C.bleu); } c.globalAlpha = 1; }
  function heure(v) { return (floor(v) % 24) + '\u00a0h'; }
  function hm(m) { return floor(m / 60) + '\u00a0h\u00a0' + deux(round(m % 60)); }

  window.SCENES = {
    cafe: {
      etat: function () { return { n: 16, v: 16 }; },
      leviers: function (S, L) { L.glisse('Heure', 16, 28, 1, function (v) { S.n = v; }, heure); },
      temps: function (S, dt) { S.v = vers(S.v, S.n, dt, 4); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), bas = h * 0.9, r = K.cafe(S.v - 16), nuit = min(1, max(0, (S.v - 17) / 4)), i, peint = min(1, max(0, (S.v - 21) / 6)), Y = g * 3.2, u = min(w * 0.3, (bas - Y) * 0.62), cx = w * 0.28, cy = bas - u * 0.08; piece(c, w, h, bas);
        /* the bathroom, and the lady who paints it */
        var X = w * 0.53, W = w * 0.43, H = bas - Y; rect(c, X, Y, W, H, 8, '#bfe3ea', '#fdf3dc'); c.save(); c.beginPath(); c.rect(X + 3, Y + 3, W - 6, H - 3); c.clip(); for (i = 0; i < 6; i++) ligne(c, [[X, Y + H * i / 6], [X + W, Y + H * i / 6]], '#a4cdd6', 2); c.fillStyle = '#ffd93b'; c.fillRect(X, Y, W * peint, H); rect(c, X + W * 0.1, Y + H * 0.1, W * 0.32, H * 0.3, 6, teinte('#8fd0f5', '#141033', nuit), '#fdf3dc'); if (nuit > 0.7) { rond(c, X + W * 0.33, Y + H * 0.2, W * 0.045, '#fdf3dc'); } else rond(c, X + W * 0.32, Y + H * (0.18 + nuit * 0.2), W * 0.05, C.or);
        var dx = X + W * min(0.78, 0.3 + peint * 0.5), q = H * 0.3, bouge = peint > 0 && peint < 1 ? Math.sin(t * 9) : Math.sin(t * 2) * 0.3; rect(c, dx - q * 0.36, Y + H - q * 1.05, q * 0.72, q * 1.2, q * 0.2, '#e4455f'); ligne(c, [[dx + q * 0.28, Y + H - q * 0.85], [dx + q * 0.55, Y + H - q * (1.3 + bouge * 0.25)]], '#e9b48c', q * 0.15); rect(c, dx + q * 0.36, Y + H - q * (1.62 + bouge * 0.25), q * 0.42, q * 0.22, 4, '#ffd93b'); tete(c, dx, Y + H - q * 1.4, q * 0.95, 1.3, '#5b3423', true); c.restore();
        /* the cup, and what is left in it */
        var tw = u * 0.95, th = u * 0.95; ligne(c, [[cx + tw * 0.48, cy - th * 0.78], [cx + tw * 0.78, cy - th * 0.72], [cx + tw * 0.76, cy - th * 0.36], [cx + tw * 0.42, cy - th * 0.28]], '#fdf3dc', u * 0.1); rect(c, cx - tw / 2, cy - th, tw, th, u * 0.13, '#fdf3dc'); rect(c, cx - tw / 2 + 8, cy - th + 8, tw - 16, th - 16, u * 0.08, '#d9cbb0'); rect(c, cx - tw / 2 + 8, cy - 8 - (th - 16) * r, tw - 16, (th - 16) * r, u * 0.06, '#6b3e26'); if (r > 0.6) for (i = -1; i < 2; i++) ligne(c, [[cx + i * u * 0.22, cy - th - 6], [cx + i * u * 0.22 + Math.sin(t * 3 + i) * 7, cy - th - u * 0.14], [cx + i * u * 0.22, cy - th - u * 0.26]], 'rgba(253,243,220,.45)', 4);
        texte(c, 'il reste', cx, cy - th * 0.72, u * 0.13, r > 0.68 ? C.clair : '#6b3e26'); texte(c, round(100 * r) + '\u00a0%', cx, cy - th * 0.48, u * 0.27, r > 0.45 ? C.clair : '#6b3e26'); titre(c, w, g, 'Il est ' + heure(round(S.v)), S.v < 16.5 ? 'La dame vient de boire son café' : peint < 0.02 ? 'Elle a les yeux bien ouverts' : peint < 0.98 ? 'Elle repeint la salle de bains' : 'La salle de bains est finie');
      },
      vu: function (S) { return S.n >= 26 && S.v > 25.8; }
    },

    grotte: {
      etat: function () { return { k: -1, t: 0, f: [0, 0] }; },
      leviers: function (S, L) { function va(k) { return function () { S.k = k; S.t = 0; L.bruit('pluie'); }; } L.bouton('30 jours, volets fermés', va(0), true); L.bouton('30 jours, volets ouverts le matin', va(1), true); },
      temps: function (S, dt) { if (S.k >= 0) { S.t = min(30, S.t + dt * 9); if (S.t >= 30) S.f[S.k] = 1; } },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), H0 = h * 0.7, X = max(54, w * 0.1), W = w - X - 16, Y = g * 2.4, H = H0 - Y - g * 1.5, z = H / 30, i, n = floor(S.t), d = S.k === 0 ? K.derive(n) : 0; piece(c, w, h, h * 0.95); cadre(c, 8, Y - 8, w - 16, H + g * 1.6 + 8);
        function px(v) { return X + (v - 18) / 24 * W; } [18, 24, 30, 36, 42].forEach(function (v, j) { ligne(c, [[px(v), Y], [px(v), Y + H]], '#4a3879', 2); texte(c, v % 24 + '\u00a0h', px(v), Y + H + g * 0.7, g * 0.58, C.clair, j === 4 ? 'right' : 'center'); });
        for (i = 0; i <= n && i < 30 && S.k >= 0; i++) { var a = 23 + (S.k ? 0 : K.derive(i)); rect(c, px(a), Y + i * z + 1, W / 3, z - 2, 3, i === min(29, n) ? C.or : S.k ? '#7fc7a0' : '#8a73c4'); if (S.k) rect(c, px(31) + 3, Y + i * z + 1, 7, z - 2, 2, C.or); }
        texte(c, 'Jour 1', X - 6, Y + z, g * 0.5, C.clair, 'right', X - 16); texte(c, 'Jour 30', X - 6, Y + H - z, g * 0.5, C.clair, 'right', X - 16);
        titre(c, w, g, S.k < 0 ? 'Une barre, c’est une nuit' : S.k ? 'Avec la lumière : pas de retard' : 'Sans lumière : ' + floor(d) + '\u00a0h\u00a0' + deux(round(d % 1 * 60) % 60) + ' de retard');
        var b = h * 0.95, bh = b - H0, lw = min(w * 0.42, bh * 1.75); lit(c, w * 0.08, b, lw, '#e4455f', function (x, y, u) { tete(c, x, y, u, 0, '#33241c'); }); zzz(c, w * 0.08 + lw * 0.42, b - bh * 0.62, bh * 0.3, t);
        var fx = w * 0.66, fw = min(w * 0.26, bh * 1.2), fh = bh * 0.7, fy = b - bh * 0.88; if (S.k === 1) { rect(c, fx, fy, fw, fh, 6, '#9fdcff', '#fdf3dc'); rond(c, fx + fw * 0.68, fy + fh * 0.36, fh * 0.17, C.or); oval(c, fx + fw * 0.3, fy + fh * 0.96, fw * 0.28, fh * 0.22, '#6bbf4e'); } else { rect(c, fx, fy, fw, fh, 6, '#6b472f', '#8c5a3c'); for (i = 1; i < 6; i++) ligne(c, [[fx + 8, fy + fh * i / 6], [fx + fw - 8, fy + fh * i / 6]], '#4d3120', 3); }
      },
      vu: function (S) { return S.f[0] && S.f[1]; }
    },

    escalier: {
      etat: function () { return { n: 0, v: 0 }; },
      leviers: function (S, L) { L.bouton('Dormir jusqu’au matin', function () { S.n = 480; if (S.v >= 480) S.v = 0; L.bruit('pose'); }, true); L.glisse('Heures de sommeil', 0, 8, 0.5, function (v) { S.n = v * 60; }, function (v) { return hm(v * 60); }); },
      temps: function (S, dt) { S.v = pas(S.v, S.n, dt * 80); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), Y = g * 3.4, bas = h - g * 1.7, X = 12, W = w - 24, pal = ['#fdf3dc', '#ff9db8', '#8fd8ff', '#6d7ff0'], nom = ['Éveillé', 'Rêves', 'Léger', 'Profond'], m = 0, i, e = (bas - Y) / 4.6, p = K.profondeur(min(479, S.v)), y0 = function (k) { return Y + e * (0.75 + k); }; piece(c, w, h, bas);
        for (i = 0; i < 4; i++) { ligne(c, [[X, y0(i)], [X + W, y0(i)]], 'rgba(253,243,220,.14)', 2); }
        K.NUIT.forEach(function (n) { var a = X + m / 480 * W, l = n[0] / 480 * W, on = S.v >= m, f = min(1, max(0, (S.v - m) / n[0])); rect(c, a, y0(n[1]), l + 0.5, bas - y0(n[1]), 0, '#33265c'); if (on) rect(c, a, y0(n[1]), l * f + 0.5, bas - y0(n[1]), 0, pal[n[1]]); m += n[0]; });
        for (i = 0; i < 9; i += 2) texte(c, heure(23 + i), X + W * i / 8, bas + g * 0.95, g * 0.58, C.clair, i === 0 ? 'left' : i === 8 ? 'right' : 'center');
        var u = min(w * 0.14, e * 1.15), x = max(u / 2, min(w - u / 2, X + S.v / 480 * W)), y = y0(p) - u * 0.42 + Math.abs(Math.sin(S.v / 5)) * -4; loir(c, x, y, u, p === 0 && S.v > 0 ? 1 : 0); if (p) zzz(c, x + u * 0.35 > w * 0.85 ? x - u * 1.1 : x + u * 0.35, y - u * 0.3, u * 0.5, t);
        titre(c, w, g, S.v >= 480 ? 'Profond au début, rêves à la fin' : 'Il est ' + hm((23 * 60 + S.v) % 1440)); var z = w / 4; for (i = 0; i < 4; i++) { rect(c, z * i + 10, g * 2.05, g * 0.62, g * 0.62, 4, pal[i]); texte(c, nom[i], z * i + 16 + g * 0.62, g * 2.38, g * 0.62, i === p && S.v > 0 ? C.or : C.clair, 'left', z - g * 0.62 - 22); }
      },
      vu: function (S) { return S.v >= 480; }
    },

    sieste: {
      etat: function () { return { m: 0, v: 0, r: {} }; },
      leviers: function (S, L) { [10, 30, 60].forEach(function (m) { L.bouton(m + ' minutes', function () { S.m = m; S.v = 0; L.bruit('pose'); }, true); }); },
      temps: function (S, dt) { if (S.m) { S.v = pas(S.v, S.m, dt * 24); if (S.v >= S.m) S.r[S.m] = min(1, (S.r[S.m] || 0) + dt * 2.2); } },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), bas = h * 0.56, dort = S.m && S.v < S.m, f = S.m ? K.sieste(S.m) : 0.5, H = bas - g * 1.8, lw = min(w * 0.56, H * 1.75), x = w * 0.06; piece(c, w, h, bas);
        lit(c, x, bas, lw, '#3f9a8a', function (a, b, u) { tete(c, a, b, u, dort ? 0 : f > 0 ? 1.1 : 0.35, '#7a4a2a'); if (!dort && S.m && f < 0) { rect(c, a - u * 0.55, b - u * 0.62, u * 1.1, u * 0.34, u * 0.15, '#fff'); } }); if (dort) zzz(c, x + lw * 0.42, bas - lw * 0.38, lw * 0.16, t);
        var r = min(w * 0.14, H * 0.36), X = w * 0.81, Y = g * 1.9 + H * 0.45, a = S.v / 60 * 2 * PI - PI / 2; rond(c, X, Y, r * 1.12, '#8c5a3c'); rond(c, X, Y, r, '#fdf3dc'); c.beginPath(); c.moveTo(X, Y); c.arc(X, Y, r * 0.88, -PI / 2, a); c.closePath(); c.fillStyle = C.or; c.fill(); ligne(c, [[X, Y], [X + Math.cos(a) * r * 0.8, Y + Math.sin(a) * r * 0.8]], C.encre, 5); texte(c, round(S.v) + '\u00a0min', X, Y + r * 1.4, r * 0.4, C.clair);
        titre(c, w, g, !S.m ? 'Choisis une sieste' : dort ? 'Chut, on teste' : f > 0 ? 'Sept fois huit ? « 56 ! »' : 'Sept fois huit ? « Maman ! »');
        [10, 30, 60].forEach(function (m, i) { var z = w / 3, bx = z * i + 8, by = bas + 16, bw = z - 16, bh = h - by - 10, mil = by + bh * 0.52, amp = bh * 0.27, v = (S.r[m] || 0) * K.sieste(m); cadre(c, bx, by, bw, bh); texte(c, m + ' minutes', bx + bw / 2, by + g * 0.72, g * 0.66, C.clair, 'center', bw - 10); ligne(c, [[bx + 12, mil], [bx + bw - 12, mil]], C.bord, 3); if (S.r[m]) { rect(c, bx + bw * 0.3, v > 0 ? mil - amp * v : mil, bw * 0.4, amp * Math.abs(v), 5, v > 0 ? C.vert : '#ff7d8b'); texte(c, v > 0 ? 'Frais' : 'Brouillard', bx + bw / 2, by + bh - g * 0.62, g * 0.66, v > 0 ? C.vert : '#ff9aa5', 'center', bw - 10); } else texte(c, '?', bx + bw / 2, mil - g * 0.7, g, C.bord); });
      },
      vu: function (S) { return S.r[10] >= 1 && (S.r[30] >= 1 || S.r[60] >= 1); }
    },

    dette: {
      etat: function () { return { n: 0, v: 0 }; },
      leviers: function (S, L) { L.bouton('Passer les quatorze nuits', function () { if (S.v >= 14) S.v = 0; S.n = 14; L.bruit('pluie'); }, true); L.glisse('Nuits de six heures', 0, 14, 1, function (v) { S.n = v; }, String); },
      temps: function (S, dt) { S.v = pas(S.v, S.n, dt * 3.4); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), H0 = h * 0.66, X = 22, W = w - 44, Y = g * 3.6, H = H0 - Y - g * 1.2, i, A = [], B = []; piece(c, w, h, h * 0.95); cadre(c, 8, Y - g * 0.5, w - 16, H + g * 1.7);
        for (i = 0; i <= 14; i += 2) { ligne(c, [[X + W * i / 14, Y], [X + W * i / 14, Y + H]], '#3d2e69', 2); texte(c, String(i), X + W * i / 14, Y + H + g * 0.62, g * 0.55); } ligne(c, [[X, Y + H], [X + W, Y + H]], C.bord, 3); c.setLineDash([9, 9]); ligne(c, [[X, Y + H * 0.08], [X + W, Y + H * 0.08]], '#ff9aa5', 2.5); c.setLineDash([]); texte(c, 'Comme après deux nuits blanches', X + 6, Y + H * 0.08 + g * 0.55, g * 0.56, '#ff9aa5', 'left', W * 0.75);
        for (i = 0; i <= S.v + 0.001; i += 0.1) { A.push([X + W * i / 14, Y + H - K.dette(i) * H * 0.92]); B.push([X + W * i / 14, Y + H - K.ressenti(i) * H * 0.92]); } if (A.length > 1) { ligne(c, B, C.vert, 6); ligne(c, A, '#ff7d8b', 6); } rond(c, A[A.length - 1][0], A[A.length - 1][1], 7, '#ff7d8b'); rond(c, B[B.length - 1][0], B[B.length - 1][1], 7, C.vert);
        titre(c, w, g, 'Nuits de six heures : ' + round(S.v)); rect(c, 14, g * 2.1, g * 0.6, g * 0.6, 4, '#ff7d8b'); texte(c, 'Ses erreurs', 20 + g * 0.6, g * 2.42, g * 0.64, C.clair, 'left', w * 0.34); rect(c, w * 0.44, g * 2.1, g * 0.6, g * 0.6, 4, C.vert); texte(c, 'La fatigue qu’il ressent', w * 0.44 + 6 + g * 0.6, g * 2.42, g * 0.64, C.clair, 'left', w * 0.54 - g * 0.6 - 12);
        /* the client, talking to the plant */
        var b = h * 0.95, q = (b - H0) * 0.62, x = w * 0.2, pl = w * 0.84, o = 1 - S.v / 14 * 0.75, d = Math.sin(t * 1.3) * S.v / 14 * 6; rect(c, x - q * 0.45 + d * 0.5, b - q * 0.62, q * 0.9, q * 0.62, q * 0.18, '#3d78c9'); tete(c, x + d, b - q * 0.95, q * 0.88, o, '#33241c'); rect(c, pl - q * 0.24, b - q * 0.42, q * 0.48, q * 0.42, 5, '#c2704a'); [-0.9, -0.45, 0, 0.45, 0.9].forEach(function (a) { oval(c, pl + Math.sin(a) * q * 0.42, b - q * 0.42 - Math.cos(a) * q * 0.42, q * 0.1, q * 0.36, a ? '#4c9a3a' : '#6bbf4e', a); });
        var bx = x + q * 0.62, bw = pl - q * 0.75 - bx, bh = q * 0.72, by = b - q * 1.32; rect(c, bx, by, bw, bh, 12, C.clair); c.beginPath(); c.moveTo(bx + 4, by + bh * 0.35); c.lineTo(bx - 13, by + bh * 0.62); c.lineTo(bx + 4, by + bh * 0.75); c.fillStyle = C.clair; c.fill(); texte(c, S.v < 5 ? 'Je suis en forme.' : S.v < 10 ? 'On s’habitue !' : 'Pas vrai, le loir ?', bx + bw / 2, by + bh / 2, g * 0.76, C.encre, 'center', bw - 16);
      },
      vu: function (S) { return S.v >= 14; }
    },

    volant: {
      etat: function () { return { n: 12, v: 12, x: 0, d: 0 }; },
      leviers: function (S, L) { L.glisse('Heures sans dormir', 12, 24, 1, function (v) { S.n = v; }, function (v) { return v + '\u00a0h'; }); },
      temps: function (S, dt) { S.v = vers(S.v, S.n, dt, 3); S.x += dt; S.d += dt * 210; },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), Y = g * 2.1, H = h * 0.78 - Y, W = w, cx = w / 2, R = min(w * 0.62, H * 1.05), a = K.alcool(S.v), k = max(0, (S.v - 14) / 10), i, x = cx + R * 0.24 + (Math.sin(S.x * 1.1) * 0.7 + Math.sin(S.x * 2.3 + 1) * 0.3) * k * R * 0.42, u = min(R * 0.2, H * 0.17), pente = Math.cos(S.x * 1.1) * k * 0.4;
        rect(c, 0, 0, w, h, 0, C.sol); c.save(); c.beginPath(); c.rect(0, Y, W, H); c.clip(); c.fillStyle = '#23402f'; c.fillRect(0, Y, W, H); c.fillStyle = '#3a3846'; c.fillRect(cx - R / 2, Y, R, H); [-0.47, 0.47].forEach(function (s) { ligne(c, [[cx + s * R, Y], [cx + s * R, Y + H]], '#fdf3dc', 5); }); for (i = -1; i < 9; i++) { var yy = Y + ((i * H / 7 + S.d) % (H * 9 / 7)) - H / 7; rect(c, cx - 4, yy, 8, H * 0.075, 2, '#fdf3dc'); }
        for (i = 0; i < 5; i++) { var ay = Y + ((i * H * 0.27 + S.d) % (H * 1.35)) - H * 0.17; [-1, 1].forEach(function (s) { var ax = cx + s * (R / 2 + max(20, (w - R) * 0.25)), q = min((w - R) * 0.2, H * 0.09); rond(c, ax, ay + (s > 0 ? H * 0.1 : 0), q, '#3f7d4c'); rond(c, ax - q * 0.25, ay - q * 0.25 + (s > 0 ? H * 0.1 : 0), q * 0.6, '#57a063'); if (S.v > 20 && s > 0) { oval(c, ax - q * 0.3, ay + H * 0.1, q * 0.13, q * 0.18, '#fff'); oval(c, ax + q * 0.3, ay + H * 0.1, q * 0.13, q * 0.18, '#fff'); rond(c, ax - q * 0.34, ay + H * 0.1, q * 0.07, C.encre); rond(c, ax + q * 0.26, ay + H * 0.1, q * 0.07, C.encre); } }); }
        var y = Y + H * 0.72; c.translate(x, y); c.rotate(pente); c.fillStyle = 'rgba(255,240,180,.16)'; c.beginPath(); c.moveTo(-u * 0.35, -u * 0.85); c.lineTo(-u * 1.1, -H * 0.45); c.lineTo(u * 1.1, -H * 0.45); c.lineTo(u * 0.35, -u * 0.85); c.fill(); rect(c, -u * 0.5, -u * 0.9, u, u * 1.9, u * 0.26, '#e4455f'); rect(c, -u * 0.38, -u * 0.42, u * 0.76, u * 0.4, 6, '#bfe9f7'); rect(c, -u * 0.38, u * 0.45, u * 0.76, u * 0.28, 5, '#8fbccb'); oval(c, -u * 0.32, -u * 0.8, u * 0.11, u * 0.08, '#fff3b0'); oval(c, u * 0.32, -u * 0.8, u * 0.11, u * 0.08, '#fff3b0'); c.restore(); if (S.v > 18) zzz(c, min(w - u * 1.6, x + u * 0.6), y - u * 0.6, u * 0.7, t);
        var gx = 16, gy = Y + H + (h - Y - H) * 0.62, gw = w - 32, gh = max(12, (h - Y - H) * 0.24); texte(c, 'Alcool qui donne à peu près les mêmes erreurs', w / 2, Y + H + (h - Y - H) * 0.3, g * 0.7, C.clair, 'center', w - 30); rect(c, gx, gy, gw, gh, gh / 2, '#3d2e69'); rect(c, gx, gy, gw * min(1, a), gh, gh / 2, '#ff7d8b'); ligne(c, [[gx + gw / 2, gy - 5], [gx + gw / 2, gy + gh + 5]], C.or, 4);
        titre(c, w, g, S.v < 16.8 ? 'Levé depuis ' + round(S.v) + ' heures' : 'Levé depuis ' + round(S.v) + ' heures : environ ' + deci(a, 1) + ' g par litre');
      },
      vu: function (S) { return S.n >= 24 && S.v > 23.9; }
    },

    ados: {
      etat: function () { return { n: 0, v: 0 }; },
      leviers: function (S, L) { L.glisse('Début de l’école', 0, 55, 5, function (v) { S.n = v; }, function (v) { return hm(470 + v); }); },
      temps: function (S, dt) { S.v = vers(S.v, S.n, dt, 4); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), bas = h * 0.62, m = K.ecole(S.v), p = S.v / 55, H = bas - g * 3.2, lw = min(w * 0.6, H * 1.7), x = w * 0.05; piece(c, w, h, bas); titre(c, w, g, 'Une nuit d’élève : ' + hm(round(m)), p < 0.05 ? 'École à 7 h 50 : un tapis' : p > 0.98 ? 'École à 8 h 45 : presque un élève' : 'Le tapis remue');
        var fx = w * 0.68, fw = min(w * 0.27, H * 0.75), fh = fw * 1.05, fy = bas - H * 0.95; rect(c, fx, fy, fw, fh, 6, teinte('#2c2f63', '#8fd0f5', p), '#fdf3dc'); c.save(); c.beginPath(); c.rect(fx + 2, fy + 2, fw - 4, fh - 4); c.clip(); rond(c, fx + fw * 0.5, fy + fh * (1.05 - p * 0.6), fw * 0.17, C.or); c.restore(); ligne(c, [[fx + fw / 2, fy], [fx + fw / 2, fy + fh]], '#fdf3dc', 3);
        lit(c, x, bas, lw, '#5a7de0', function (a, b, u) { tete(c, a, b + (1 - p) * u * 0.18, u, p > 0.98 ? 0.7 : 0, '#1f1a24', true); }); if (p < 0.98) zzz(c, x + lw * 0.42, bas - lw * 0.4, lw * 0.15, t); var q = fw * 0.34, rx = fx + fw / 2, ry = bas - q * 0.7, b = Math.sin(t * 40) * 2; rond(c, rx - q * 0.4 + b, ry - q * 0.55, q * 0.22, '#e4455f'); rond(c, rx + q * 0.4 + b, ry - q * 0.55, q * 0.22, '#e4455f'); rond(c, rx + b, ry, q * 0.62, '#e4455f'); rond(c, rx + b, ry, q * 0.47, '#fdf3dc'); ligne(c, [[rx + b, ry - q * 0.32], [rx + b, ry], [rx + q * 0.2 + b, ry + q * 0.1]], C.encre, 3);
        /* the night, against what is needed */
        var X = 20, W = w - 40, Y = bas + 18, bh = h - Y - 10; cadre(c, 8, Y, w - 16, bh); function px(u) { return X + W * u / 10; } rect(c, px(8), Y + bh * 0.2, W * 0.2, bh * 0.5, 6, 'rgba(155,224,138,.35)'); rect(c, X, Y + bh * 0.3, px(m / 60) - X, bh * 0.3, 8, '#8fa6ff'); rect(c, X, Y + bh * 0.3, px(410 / 60) - X, bh * 0.3, 8, '#5a7de0'); texte(c, 'Sommeil', X + 12, Y + bh * 0.46, g * 0.72, C.clair, 'left'); texte(c, 'Il en faudrait', px(9), Y + bh * 0.105, g * 0.55, C.vert, 'center', W * 0.24); [0, 2, 4, 6, 8, 10].forEach(function (u) { texte(c, u + '\u00a0h', px(u), Y + bh * 0.84, g * 0.58, C.clair, u === 0 ? 'left' : u === 10 ? 'right' : 'center'); });
      },
      vu: function (S) { return S.n >= 55 && S.v > 54.5; }
    },

    examen: {
      etat: function () { return { k: -1, t: [0, 0], g: [] }; },
      leviers: function (S, L) { function va(k) { return function () { S.k = k; S.t[k] = 0.01; L.bruit('pluie'); }; } L.bouton('Nuit blanche avant la leçon', va(0), true); L.bouton('Nuit blanche après la leçon', va(1), true); },
      temps: function (S, dt) { [0, 1].forEach(function (k) { if (S.t[k]) S.t[k] = min(1, S.t[k] + dt * 0.38); }); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), Y = g * 2.1, bas = h * 0.95, i; piece(c, w, h, bas); titre(c, w, g, S.t[0] >= 1 && S.t[1] >= 1 ? 'Avant : deux fois plus de dégâts' : S.k < 0 ? 'Une éponge à leçons' : 'Et la leçon coule…');
        [0, 1].forEach(function (k) {
          var X = w * (0.03 + k * 0.485), W = w * 0.455, H = bas - Y - 10, p = S.t[k], d = K.MEMOIRE[k] * p, x = X + W / 2, u = min(W * 0.66, H * 0.3), y = Y + g * 2 + u * 0.75; cadre(c, X, Y, W, H); texte(c, k ? 'Après la leçon' : 'Avant la leçon', x, Y + g * 0.85, g * 0.74, C.clair, 'center', W - 14);
          for (i = 0; i < 4 && p > 0 && p < 1; i++) { var q = (p * 3 + i / 4) % 1; texte(c, 'ABC?'[i], x + (i - 1.5) * u * 0.24, y - u * 0.75 + q * u * 0.35, u * 0.17, C.or); }
          rect(c, x - u / 2, y - u * 0.34, u, u * 0.72, u * 0.16, p > 0 ? teinte('#ffd98a', '#a98f5e', min(1, d * 1.5)) : '#ffd98a'); [[-0.3, -0.2], [0.32, -0.18], [-0.36, 0.2], [0.05, 0.26], [0.34, 0.24], [0.02, -0.24]].forEach(function (o) { oval(c, x + o[0] * u, y + o[1] * u, u * 0.05, u * 0.035, 'rgba(120,80,20,.35)'); }); [-1, 1].forEach(function (s) { var a = p > 0 ? 0.35 : 1; oval(c, x + s * u * 0.15, y, u * 0.05, u * 0.065 * a, C.encre); ligne(c, [[x + s * u * 0.08, y + u * 0.1], [x + s * u * 0.2, y + u * 0.1]], p > 0 ? '#8b6cc0' : 'rgba(0,0,0,0)', 3); }); ligne(c, [[x - u * 0.09, y + u * 0.19], [x, y + u * (p > 0 ? 0.16 : 0.22)], [x + u * 0.09, y + u * 0.19]], C.encre, 3);
          var n = k ? 3 : 7; for (i = 0; i < n && p > 0; i++) { var e = (t * 0.7 + i * 0.37) % 1; c.globalAlpha = 1 - e; oval(c, x + ((i * 0.41) % 1 - 0.5) * u * 0.8, y + u * 0.4 + e * u * 0.42, 5, 8, C.bleu); } c.globalAlpha = 1;
          var by = y + u * 0.98, bh = Y + H - by - g * 2.1, amp = bh * 0.92; if (bh < 20) { bh = 20; amp = 18; } rect(c, x - W * 0.2, by, W * 0.4, bh, 8, '#1d1436'); rect(c, x - W * 0.2, by + bh - amp * d / 0.7, W * 0.4, amp * d / 0.7, 8, '#ff7d8b'); texte(c, p >= 1 ? 'Dégâts : ' + deci(K.MEMOIRE[k], 2) : 'Dégâts', x, Y + H - g * 0.95, g * 0.78, p >= 1 ? '#ff9aa5' : C.clair, 'center', W - 14);
        });
      },
      vu: function (S) { return S.t[0] >= 1 && S.t[1] >= 1; }
    }
  };
})();
