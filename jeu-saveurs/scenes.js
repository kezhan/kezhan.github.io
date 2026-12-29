/* The eight dishes: what each one draws and the levers it offers. Numbers: calculs.js. Words: plats.js. The engine is the one of the quantum café (../jeu-quantique/jeu.js).
 * A scene: { etat() → S ; leviers(S, L) ; temps(S, dt) ; dessine(c, w, h, S, t) ; vu(S) → true once the thing to see has been seen } */
(function () {
  'use strict';
  var K = window.Cuisine, PI = Math.PI, min = Math.min, max = Math.max, round = Math.round, floor = Math.floor, F = '"Baloo 2", system-ui, sans-serif';
  var C = { trait: '#e0a68c', clair: '#fdf3dc', or: '#ffc94d', rouge: '#ff7d6b', vert: '#9be08a', bleu: '#8fd8ff', encre: '#33130a', eau: '#4fa3d8' };
  function T(t) { return window.Langues && Langues.t ? Langues.t(t) : t; }
  function deci(v, n) { return v.toFixed(n).replace('.', ',').replace('-', '− '); }
  function rond(c, x, y, r, k) { c.beginPath(); c.arc(x, y, max(0, r), 0, 7); c.fillStyle = k; c.fill(); }
  function oval(c, x, y, a, b, k, r) { c.beginPath(); c.ellipse(x, y, max(0, a), max(0, b), r || 0, 0, 7); c.fillStyle = k; c.fill(); }
  function rect(c, x, y, w, h, r, k, b) { c.beginPath(); if (c.roundRect) c.roundRect(x, y, w, h, r); else c.rect(x, y, w, h); if (k) { c.fillStyle = k; c.fill(); } if (b) { c.strokeStyle = b; c.lineWidth = 3; c.stroke(); } }
  function forme(c, p, k) { c.beginPath(); p.forEach(function (q, i) { c[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); c.closePath(); c.fillStyle = k; c.fill(); }
  function ligne(c, p, k, e) { c.beginPath(); p.forEach(function (q, i) { c[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); c.strokeStyle = k; c.lineWidth = e || 3; c.lineCap = c.lineJoin = 'round'; c.stroke(); }
  function texte(c, t, x, y, n, k, a, large) { t = T(t); c.fillStyle = k || C.clair; c.textAlign = a || 'center'; c.textBaseline = 'middle'; c.font = '700 ' + n + 'px ' + F; while (large && n > 11 && c.measureText(t).width > large) { n--; c.font = '700 ' + n + 'px ' + F; } c.fillText(t, x, y); }
  function vers(a, b, dt, v) { var x = a + (b - a) * min(1, dt * (v || 6)); return Math.abs(b - x) < 0.002 * max(1, Math.abs(b)) ? b : x; }
  function gros(w, h) { return max(18, min(36, min(w, h) * 0.066)); }
  function mele(a, b, p) { p = max(0, min(1, p)); return 'rgb(' + [0, 1, 2].map(function (i) { return round(a[i] + (b[i] - a[i]) * p); }).join(',') + ')'; }
  function chaud(T) { return T < 60 ? mele([98, 150, 214], [255, 214, 110], (T - 20) / 40) : T < 90 ? mele([255, 214, 110], [255, 140, 60], (T - 60) / 30) : mele([255, 140, 60], [214, 58, 40], (T - 90) / 60); }
  function murs(c, w, h, bas) { var i, j, n = max(6, round(w / 62)), k = w / n; c.fillStyle = '#7a3723'; c.fillRect(0, 0, w, h); for (j = 0; j * k < bas; j++) for (i = 0; i < n; i++) rect(c, i * k + 1.5, j * k + 1.5, k - 3, k - 3, 4, (i + j) % 2 ? '#833c27' : '#7d3824'); c.fillStyle = '#4a2114'; c.fillRect(0, bas, w, h - bas); c.fillStyle = '#c98f55'; c.fillRect(0, bas, w, 10); }
  function thermo(c, x, y, H, v, bas, haut) { var r = max(9, H * 0.055), p = (min(haut, max(bas, v)) - bas) / (haut - bas), z = H - r * 2.6; rect(c, x - r * 0.62, y, r * 1.24, H - r, r * 0.62, '#fdf3dc'); rond(c, x, y + H - r * 1.3, r * 1.3, '#fdf3dc'); rond(c, x, y + H - r * 1.3, r * 0.92, '#d8433a'); rect(c, x - r * 0.28, y + r * 0.5 + z * (1 - p), r * 0.56, z * p + r, r * 0.28, '#d8433a'); for (var i = 0; i < 6; i++) ligne(c, [[x + r * 0.7, y + r * 0.5 + z * i / 5], [x + r * 1.2, y + r * 0.5 + z * i / 5]], C.clair, 2); }
  function bulles(c, x, y, W, H, t, n) { for (var i = 0; i < n; i++) { var p = (t * (0.6 + (i % 5) * 0.12) + i * 0.37) % 1; c.globalAlpha = 0.75; rond(c, x + ((i * 73) % 97) / 97 * W, y + H * (1 - p), 2 + (i % 4) * 1.4 * (0.5 + p), '#e6f6ff'); } c.globalAlpha = 1; }
  function vapeur(c, x, y, W, t, H) { for (var i = 0; i < 3; i++) { var X = x + W * (0.25 + i * 0.25), p = [], j; for (j = 0; j < 9; j++) p.push([X + Math.sin(j * 0.8 + t * 2 + i) * 5, y - j * H / 9]); c.globalAlpha = 0.4; ligne(c, p, '#ffffff', 5); c.globalAlpha = 1; } }
  /* a glass pot seen from the front: x, y = middle of the base */
  function casserole(c, x, y, W, H, t, bout) { rect(c, x - W / 2 - W * 0.3, y - H * 0.82, W * 0.32, H * 0.13, 6, '#3a3f4a'); rect(c, x - W / 2, y - H, W, H, 12, '#dfe7ee'); rect(c, x - W / 2 + 6, y - H * 0.8, W - 12, H * 0.8 - 8, 8, C.eau); if (bout) { bulles(c, x - W / 2 + 14, y - H * 0.76, W - 28, H * 0.66, t, 22); vapeur(c, x - W / 2, y - H - 4, W, t, H * 0.6); } }
  function feu(c, x, y, W, t) { for (var i = 0; i < 6; i++) { var X = x - W / 2 + W * (i + 0.5) / 6, H = 15 + Math.sin(t * 9 + i * 2) * 4; forme(c, [[X - 7, y], [X + 7, y], [X, y - H]], i % 2 ? '#ffb347' : '#5ab8ff'); } }
  function heure(s) { var m = round(s / 60); return m < 60 ? m + (m > 1 ? ' minutes' : ' minute') : floor(m / 60) + '\u00a0h\u00a0' + (m % 60 < 10 ? '0' : '') + m % 60; }
  /* a potato cut in half: every ring at its own temperature */
  function coupe(c, x, y, r, p) { oval(c, x, y, r * 1.12, r * 1.02, '#8a5a34'); for (var i = K.N - 1; i >= 0; i--) oval(c, x, y, r * 1.06 * (i + 1) / K.N, r * 0.96 * (i + 1) / K.N, chaud(p.t[i])); }

  window.SCENES = {
    sommet: {
      etat: function () { return { a: 0, v: 0 }; },
      leviers: function (S, L) { L.glisse('Altitude de la casserole', 0, 48, 0, function (v) { S.a = v * 100; }, function (v) { return String(v * 100).replace(/\B(?=(\d{3})+$)/g, '\u00a0') + '\u00a0m'; }); },
      temps: function (S, dt) { S.v = vers(S.v, S.a, dt, 4); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), p = S.v / 4800, i, bas = h * 0.9, sy = h * 0.42, sx = w * 0.6, X = w * 0.12 + (sx - w * 0.12) * p, Y = bas + (sy - bas) * p; c.fillStyle = mele([110, 180, 225], [38, 62, 118], p); c.fillRect(0, 0, w, h); forme(c, [[w * 0.45, h], [w * 0.88, h * 0.5], [w * 1.2, h]], '#5b6f96'); forme(c, [[w * 0.12 - w * 0.1, h], [w * 0.12, bas], [sx, sy], [w * 1.02, h]], '#7f8aa3'); var nx = sx - (sx - w * 0.12) * 0.34, ny = sy + (bas - sy) * 0.34; forme(c, [[sx, sy], [nx, ny], [nx + w * 0.06, ny - h * 0.03], [sx - w * 0.04, ny + h * 0.04], [sx + w * 0.05, ny - h * 0.03], [sx + w * 0.14, ny + h * 0.02]], '#ffffff'); c.fillStyle = '#4c8a55'; c.fillRect(0, h * 0.94, w, h * 0.06);
        for (i = 0; i < 34; i++) { c.globalAlpha = 0.5; rond(c, (i * 97 + t * 6) % w, sy * 0.45 + ((i * i * 7) % 100) / 100 * (h * 0.94 - sy * 0.45), 2.2, '#fff'); } c.globalAlpha = 1;
        var W = min(w * 0.19, h * 0.17); casserole(c, X, Y, W, W * 0.72, t, true); var TH = h * 0.4, tx = w - 46; thermo(c, tx, h * 0.3, TH, K.bout(S.v), 60, 100);
        rect(c, 10, 8, w - 20, g * 2.9, 12, 'rgba(51,19,10,.72)'); texte(c, 'L’eau bout à ' + round(K.bout(S.v)) + '\u00a0°C', w / 2, 8 + g * 0.95, g * 1.15, C.or, 'center', w - 40); texte(c, S.v < 300 ? 'Au bord de la mer' : S.v > 4700 ? 'Au sommet du mont Blanc' : 'L’air appuie de moins en moins', w / 2, 8 + g * 2.15, g * 0.75, C.clair, 'center', w - 40);
      },
      vu: function (S) { return S.a >= 4800 && S.v > 4780; }
    },

    sel: {
      etat: function () { return { g: 0, v: 0, tombe: 0 }; },
      leviers: function (S, L) { L.glisse('Sel dans un litre', 0, 100, 0, function (v) { if (v > S.g) S.tombe = 1; S.g = v; }, function (v) { return v + '\u00a0g'; }); },
      temps: function (S, dt) { S.v = vers(S.v, S.g, dt); S.tombe = max(0, S.tombe - dt); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), bas = h * 0.86, W = min(w * 0.44, h * 0.46), x = w * 0.36, i, Tp = 100 + K.sel(S.v); murs(c, w, h, bas); rect(c, x - W * 0.6, bas - 16, W * 1.2, 16, 5, '#2b2f38'); feu(c, x, bas - 14, W * 0.9, t); casserole(c, x, bas - 26, W, W * 0.72, t, true); if (S.tombe) for (i = 0; i < 26; i++) rond(c, x - W * 0.2 + (i * 37 % 40) / 40 * W * 0.4, bas - 26 - W * 0.72 - ((i * 0.13 + t * 1.6) % 1 - 0.6) * W * 0.5, 2.2, '#fff');
        for (i = 0; i < S.v * 1.4; i++) rond(c, x - W * 0.44 + ((i * 61) % 100) / 100 * W * 0.88, bas - 38 - ((i * 17) % 10), 1.8, '#ffffff'); var tx = w * 0.8, H = bas - g * 5; thermo(c, tx, g * 4.4, H, Tp, 95, 110); texte(c, '110', tx - 18, g * 4.4 + 8, g * 0.6, C.clair, 'right');
        texte(c, 'L’eau bout à ' + deci(Tp, 1) + '\u00a0°C', w / 2, g * 1.2, g * 1.15, C.or, 'center', w - 26); texte(c, S.v < 5 ? 'Eau sans sel' : S.v < 25 ? 'Eau des pâtes' : S.v < 45 ? 'Aussi salée que la mer' : S.v < 85 ? 'Même les poissons s’en vont' : 'Presque trois fois la mer !', w / 2, g * 2.5, g * 0.8, C.clair, 'center', w - 26);
      },
      vu: function (S) { return S.g >= 95 && S.v > 94; }
    },

    four: course({ bouton: 'Partez !', titres: ['Dans l’eau, à 100\u00a0°C', 'Au four, à 200\u00a0°C'], faire: function () { return [K.patate(0.03, 100, K.EAU), K.patate(0.03, 200, K.FOUR)]; } }),
    taille: course({ bouton: 'Plonger les deux', titres: ['La normale', 'Brigitte'], glisse: true, faire: function (S) { return [K.patate(0.0247, 100, K.EAU), K.patate(0.0247 * S.k / 10, 100, K.EAU)]; } }),

    saisir: {
      etat: function () { return { t: -1 }; },
      leviers: function (S, L) { L.bouton('Cuire les deux steaks', function () { S.t = 0; L.bruit('pluie'); }, true); },
      temps: function (S, dt) { if (S.t >= 0) S.t = min(6, S.t + dt); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), bas = h * 0.9, u = max(0, S.t), perte = 22 * min(1, u / 5); murs(c, w, h, bas); texte(c, S.t < 0 ? 'Même steak, même poids' : 'Jus perdu : ' + round(perte) + '\u00a0% et ' + round(perte) + '\u00a0%', w / 2, g * 1.2, g * 1.05, C.or, 'center', w - 26);
        [0, 1].forEach(function (s) { var x = w * (0.27 + s * 0.46), W = min(w * 0.4, h * 0.46), y = bas - W * 0.42, brun = s ? 0.12 * min(1, u / 5) : min(1, u / 1.2), sh = 1 - 0.1 * min(1, u / 5); texte(c, s ? 'Pas saisi' : 'Saisi d’abord', x, g * 2.9, g * 0.82, C.clair, 'center', w * 0.44); rect(c, x - W * 0.42, bas - W * 0.3, W * 0.84, W * 0.3, 12, '#dfe7ee'); rect(c, x - W * 0.22, bas - W * 0.23, W * 0.44, W * 0.16, 5, '#22303a'); texte(c, round(200 * (1 - perte / 100)) + '\u00a0g', x, bas - W * 0.145, W * 0.12, C.vert); rect(c, x - W * 0.5, bas - W * 0.36, W, W * 0.07, 5, '#8f9ba6'); oval(c, x, bas - W * 0.375, W * 0.46 * min(1, u / 5), W * 0.035, '#a63a2e');
          c.save(); c.translate(x, y - W * 0.12); c.scale(sh, sh); c.beginPath(); c.moveTo(-W * 0.4, 0); c.bezierCurveTo(-W * 0.44, -W * 0.3, -W * 0.05, -W * 0.33, W * 0.14, -W * 0.25); c.bezierCurveTo(W * 0.46, -W * 0.22, W * 0.44, W * 0.12, W * 0.16, W * 0.13); c.bezierCurveTo(-W * 0.05, W * 0.15, -W * 0.36, W * 0.2, -W * 0.4, 0); c.closePath(); c.fillStyle = mele(s ? [196, 70, 66] : [196, 70, 66], s ? [168, 128, 112] : [92, 46, 24], s ? min(1, u / 5) : brun); c.fill(); c.strokeStyle = '#f0d3bd'; c.lineWidth = W * 0.035; c.stroke(); if (!s && brun > 0.5) { c.save(); c.clip(); for (var i = -3; i < 4; i++) ligne(c, [[i * W * 0.14 - W * 0.1, -W * 0.34], [i * W * 0.14 + W * 0.1, W * 0.2]], 'rgba(40,18,8,.75)', W * 0.035); c.restore(); } c.restore();
          if (u > 0 && u < 5.8) vapeur(c, x - W / 2, y - W * 0.42, W, t + s, h * 0.12); if (u > 4.5) texte(c, s ? 'goût : bof' : 'goût : miam', x, y - W * 0.12, W * 0.1, C.clair); });
      },
      vu: function (S) { return S.t >= 5.5; }
    },

    mayo: {
      etat: function () { return { h: 0, e: 0, v: 0, tourne: 0, rate: 0 }; },
      leviers: function (S, L) { L.bouton('Verser 25 cl d’huile', function () { if (S.h < 400) S.h += 25; if (S.h > K.tient(S.e)) { S.rate = 1; L.bruit('ploc'); } else L.bruit('tac'); }, true); L.bouton('Une cuillerée d’eau', function () { if (S.e < 20) S.e++; L.bruit('claire'); }); },
      temps: function (S, dt) { S.v = vers(S.v, S.h, dt, 5); S.tourne = vers(S.tourne, S.h > K.tient(S.e) ? 1 : 0, dt, 5); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), bas = h * 0.92, W = min(w * 0.72, h * 0.8), H = W * 0.52, x = w / 2, y = bas - H, n = 0.14 + 0.72 * Math.sqrt(S.v / 400), i; murs(c, w, h, bas); function bol() { c.beginPath(); c.moveTo(x - W / 2, y); c.bezierCurveTo(x - W * 0.46, y + H * 1.02, x - W * 0.2, y + H, x, y + H); c.bezierCurveTo(x + W * 0.2, y + H, x + W * 0.46, y + H * 1.02, x + W / 2, y); c.closePath(); }
        bol(); c.fillStyle = 'rgba(223,240,248,.35)'; c.fill(); c.save(); bol(); c.clip(); var ny = y + H * (1 - n); c.fillStyle = mele([255, 176, 40], [255, 238, 176], S.v / 60); c.fillRect(x - W / 2, ny, W, H); if (S.tourne > 0.03) { c.globalAlpha = S.tourne; c.fillStyle = '#e3b62f'; c.fillRect(x - W / 2, ny, W, H); for (i = 0; i < 46; i++) oval(c, x - W / 2 + ((i * 53) % 101) / 101 * W, ny + ((i * 29) % 37) / 37 * H * n, 5 + i % 7, 4 + i % 4, i % 2 ? '#fff3c4' : '#f3dc85'); c.globalAlpha = 1; } else for (i = 0; i < 4; i++) { c.beginPath(); c.ellipse(x, ny + H * 0.07, W * (0.1 + i * 0.09), H * (0.02 + i * 0.012), 0, t * 2 + i, t * 2 + i + 4); c.strokeStyle = 'rgba(214,150,30,.35)'; c.lineWidth = 3; c.stroke(); } c.restore(); bol(); c.strokeStyle = '#dff0f8'; c.lineWidth = 5; c.stroke();
        var fx = x + Math.cos(t * 5) * W * 0.12; ligne(c, [[fx + W * 0.2, y - H * 0.4], [fx + W * 0.06, y + H * 0.35]], '#b98a5e', 11); for (i = -1; i < 2; i++) { c.beginPath(); c.ellipse(fx + W * 0.02, y + H * 0.55, W * (0.03 + Math.abs(i) * 0.035), H * 0.24, 0.3, 0, 7); c.strokeStyle = '#c9d3dc'; c.lineWidth = 3; c.stroke(); }
        texte(c, S.tourne > 0.5 ? 'Elle a tourné !' : S.h ? 'Elle tient bon' : 'Un jaune d’œuf, tout seul', w / 2, g * 1.15, g * 1.1, S.tourne > 0.5 ? C.rouge : C.or, 'center', w - 26); texte(c, 'Huile : ' + S.h + ' cl. Eau ajoutée : ' + S.e, w / 2, g * 2.45, g * 0.8, C.clair, 'center', w - 26); if (S.tourne > 0.5) texte(c, 'Les gouttes se touchent. Qu’est-ce qui manque entre elles ?', w / 2, g * 3.5, g * 0.68, C.clair, 'center', w - 26);
      },
      vu: function (S) { return S.h >= 100 && S.tourne < 0.02 && S.v > 99; }
    },

    oeuf: {
      etat: function () { return { d: 55, v: 55, vu65: 0 }; },
      leviers: function (S, L) { L.glisse('Température de l’eau', 55, 90, 55, function (v) { S.d = v; }, function (v) { return v + '\u00a0°C'; }); },
      temps: function (S, dt) { S.v = vers(S.v, S.d, dt); if (S.v > 64 && S.v < 68) S.vu65 += dt; },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), d = S.v, bas = h * 0.9, x = w * 0.46, y = h * 0.58, R = min(w * 0.3, h * 0.24), b = max(0, min(1, (d - 62) / 18)), j = max(0, min(1, (d - 62) / 9)), i; murs(c, w, h, bas); oval(c, x, y + R * 0.42, R * 1.42, R * 0.62, '#cfd9e2'); oval(c, x, y + R * 0.34, R * 1.3, R * 0.52, '#f4f8fb');
        var et = R * (1.22 - 0.3 * b), ha = R * (0.36 + 0.44 * b); c.globalAlpha = 0.45 + 0.55 * b; c.beginPath(); for (i = 0; i <= 60; i++) { var a = i / 60 * 2 * PI, q = 1 + (1 - b) * 0.06 * Math.sin(a * 5 + t * 1.5); c[i ? 'lineTo' : 'moveTo'](x + Math.cos(a) * et * q, y + R * 0.28 + Math.sin(a) * ha * q); } c.closePath(); c.fillStyle = mele([222, 232, 214], [255, 255, 255], b); c.fill(); c.globalAlpha = 1; c.strokeStyle = 'rgba(120,150,170,.45)'; c.lineWidth = 2; c.stroke();
        var jr = R * (0.5 - 0.06 * j), jh = R * (0.26 + 0.18 * j); oval(c, x, y + R * 0.16, jr, jh, mele([255, 150, 20], [255, 206, 84], j)); if (j < 0.7) oval(c, x - jr * 0.35, y + R * 0.16 - jh * 0.45, jr * 0.24, jh * 0.16, 'rgba(255,255,255,.7)'); thermo(c, w - 40, h * 0.34, bas - h * 0.36, d, 50, 95);
        texte(c, 'Eau à ' + round(d) + '\u00a0°C, très longtemps', w / 2, g * 1.15, g, C.or, 'center', w - 26); texte(c, 'Le blanc : ' + (d < 66 ? 'coulant' : d < 79 ? 'tremblotant' : 'ferme'), w / 2, g * 2.5, g * 0.85, C.clair, 'center', w - 26); texte(c, 'Le jaune : ' + (d < 64 ? 'coulant' : d < 71 ? 'crémeux' : 'ferme'), w / 2, g * 3.6, g * 0.85, C.clair, 'center', w - 26);
      },
      vu: function (S) { return S.vu65 > 0 && S.d >= 80 && S.v > 79.5; }
    },

    glace: {
      etat: function () { return { t: -1, v: 0 }; },
      leviers: function (S, L) { L.bouton('Verser le gros sel', function () { if (S.t < 0) S.t = 0; L.bruit('pluie'); }, true); },
      temps: function (S, dt) { if (S.t >= 0) { S.t += dt; S.v = -20 * (1 - Math.exp(-S.t * 0.55)); } },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), bas = h * 0.9, W = min(w * 0.6, h * 0.56), H = W * 0.78, x = w * 0.42, y = bas - H, p = min(1, max(0, S.t) / 5), i; murs(c, w, h, bas); forme(c, [[x - W / 2, y], [x + W / 2, y], [x + W * 0.41, bas], [x - W * 0.41, bas]], '#4b7fa8'); c.save(); c.beginPath(); c.moveTo(x - W / 2 + 7, y + 4); c.lineTo(x + W / 2 - 7, y + 4); c.lineTo(x + W * 0.41 - 7, bas - 8); c.lineTo(x - W * 0.41 + 7, bas - 8); c.closePath(); c.fillStyle = '#7fc0e6'; c.fill(); c.clip(); c.fillStyle = '#4fa3d8'; c.fillRect(x - W / 2, bas - H * (0.14 + p * 0.3), W, H);
        for (i = 0; i < 26; i++) { var X = x - W * 0.42 + (i % 7) * W * 0.14, Y = y + H * 0.12 + floor(i / 7) * H * 0.23 + (i % 2) * 6 + p * H * 0.06, z = W * 0.115 * (1 - p * 0.22); c.save(); c.translate(X, Y); c.rotate(i); rect(c, -z / 2, -z / 2, z, z, 5, 'rgba(233,247,255,.88)', 'rgba(255,255,255,.95)'); c.restore(); } c.restore();
        if (S.t >= 0 && S.t < 1.6) for (i = 0; i < 40; i++) rond(c, x - W * 0.4 + ((i * 41) % 40) / 40 * W * 0.8, y - H * 0.3 + ((S.t * 1.3 + i * 0.07) % 1) * H * 0.4, 2.6, '#fff'); var pw = W * 0.36, py = y - H * 0.12; rect(c, x - pw / 2, py, pw, H * 0.72, 9, '#c9d3dc'); rect(c, x - pw / 2 - 5, py - 7, pw + 10, 12, 6, '#eef3f7'); if (p < 1) { oval(c, x, py, pw * 0.42, 8, '#ffc2d2'); } else { rond(c, x - pw * 0.22, py - pw * 0.16, pw * 0.25, '#ff9db8'); rond(c, x + pw * 0.22, py - pw * 0.16, pw * 0.25, '#ffb7ca'); rond(c, x, py - pw * 0.42, pw * 0.27, '#ff8fb1'); }
        c.globalAlpha = p * 0.85; for (i = 0; i < 12; i++) { var fx = x - W * 0.42 + i * W * 0.077, fy = y + H * (0.2 + (i % 3) * 0.24); for (var k = 0; k < 3; k++) ligne(c, [[fx - Math.cos(k * PI / 3) * 7, fy - Math.sin(k * PI / 3) * 7], [fx + Math.cos(k * PI / 3) * 7, fy + Math.sin(k * PI / 3) * 7]], '#fff', 1.8); } c.globalAlpha = 1; thermo(c, w - 48, h * 0.3, bas - h * 0.32, S.v, -25, 5);
        texte(c, 'Dans le seau : ' + deci(S.v, 0).replace('− 0', '0') + '\u00a0°C', w / 2, g * 1.15, g * 1.1, C.or, 'center', w - 26); texte(c, S.t < 0 ? 'Des glaçons qui fondent' : p < 1 ? 'Cela fond, et cela refroidit !' : 'La glace est servie', w / 2, g * 2.45, g * 0.8, C.clair, 'center', w - 26);
      },
      vu: function (S) { return S.t > 6; }
    }
  };

  /* Two potatoes cut in half, each with its clock; the race lasts about six seconds whatever the size. */
  function course(o) {
    return {
      etat: function () { var S = { k: 10, va: false, fini: false, v: 0 }; S.p = o.faire(S); return S; },
      leviers: function (S, L) { if (o.glisse) L.glisse('Brigitte : combien de fois plus large', 10, 30, 10, function (v) { S.k = v; S.va = S.fini = false; S.p = o.faire(S); }, function (v) { return deci(v / 10, 1); }); L.bouton(o.bouton, function () { S.p = o.faire(S); S.va = true; S.fini = false; L.bruit('pose'); }, true); },
      temps: function (S, dt) { if (!S.va) return; var vite = o.glisse ? 1290 * max(1, S.k * S.k / 100) / 6 : 420; S.p.forEach(function (p) { if (!p.cuit) K.chauffe(p, dt * vite); }); if (S.p[0].cuit && S.p[1].cuit) { S.va = false; S.fini = true; } },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), haut = h > w * 1.05, RM = (haut ? min(w * 0.27, h * 0.17) : min(w * 0.19, h * 0.235)); murs(c, w, h, h * 2);
        S.p.forEach(function (p, i) { var x = haut ? w * 0.36 : w * (0.26 + i * 0.48), y = haut ? h * (0.27 + i * 0.47) : h * 0.48, r = RM * (o.glisse ? (i ? min(1, S.k / 20) : min(1, 20 / S.k) * 0.5) : 0.86), tx = haut ? w * 0.36 + RM * 1.45 + 6 : x, a = haut ? 'left' : 'center', lw = haut ? w - tx - 10 : w * 0.44, air = !o.glisse && i; rect(c, haut ? 12 : x - w * 0.22, y - RM * 1.35, haut ? w * 0.36 + RM * 1.3 - 12 : w * 0.44, RM * 2.7, 18, air ? '#3a2018' : '#3f86b5', air ? '#ff9a3c' : '#8fd8ff'); if (air) { for (var k = 0; k < 5; k++) ligne(c, [[x - RM * 1.1 + k * RM * 0.48, y + RM * 1.2], [x - RM * 0.8 + k * RM * 0.48, y + RM * 1.2]], '#ff6a2a', 6); } else bulles(c, x - RM * 1.2, y - RM * 1.25, RM * 2.4, RM * 2.45, t, 16); coupe(c, x, y, r, p);
          texte(c, o.titres[i], tx, haut ? y - g * 1.5 : y - RM * 1.35 - g * 0.8, g * 0.78, C.clair, a, lw); texte(c, heure(p.s), tx, haut ? y - g * 0.1 : y + RM * 1.35 + g * 0.9, g * 1.05, p.cuit ? C.vert : C.or, a, lw); texte(c, p.cuit ? 'Cuite !' : 'Au milieu : ' + round(p.t[0]) + '\u00a0°C', tx, haut ? y + g * 1.2 : y + RM * 1.35 + g * 2.1, g * 0.75, p.cuit ? C.vert : C.clair, a, lw); });
      },
      vu: function (S) { return S.fini && (!o.glisse || S.k >= 20); }
    };
  }
})();
