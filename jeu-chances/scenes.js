/* The eight numbers of the goat's show: what each one draws and the levers it offers. Numbers: calculs.js. Words: plats.js. The engine is the one of the quantum café (../jeu-quantique/jeu.js).
 * A scene: { etat() → S ; leviers(S, L) ; temps(S, dt) ; dessine(c, w, h, S, t) ; vu(S) → true once the thing to see has been seen } */
(function () {
  'use strict';
  var K = window.Chances, PI = Math.PI, min = Math.min, max = Math.max, round = Math.round, floor = Math.floor, F = '"Baloo 2", system-ui, sans-serif', ANS = [1, 10, 100, 1000, 4500, 10000, 100000, 1000000, 2000000];
  var C = { clair: '#fdf3dc', or: '#ffc94d', vert: '#9be08a', bleu: '#8fd8ff', encre: '#2a1a12' };
  function mille(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, '\u00a0'); }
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
  function scene(c, w, h, bas) { var i, n = max(7, round(w / 60)), k = w / n; for (i = 0; i < n; i++) { c.fillStyle = i % 2 ? '#1b5f73' : '#1f6b80'; c.fillRect(i * k, 0, k + 1, h); } c.fillStyle = '#0d3442'; c.fillRect(0, bas, w, h - bas); c.fillStyle = '#ffc94d'; c.fillRect(0, bas, w, 6); }
  function cadre(c, x, y, W, H) { rect(c, x, y, W, H, 14, '#0f3f50', '#3f8ea3'); }
  /* a goat's head: x, y = middle of the face, u = its size; b = length of the beard */
  function chevre(c, x, y, u, b, robe) {
    robe = robe || '#f3ead8'; [-1, 1].forEach(function (s) { c.beginPath(); c.moveTo(x + s * u * 0.14, y - u * 0.36); c.quadraticCurveTo(x + s * u * 0.2, y - u * 0.85, x + s * u * 0.52, y - u * 0.84); c.quadraticCurveTo(x + s * u * 0.36, y - u * 0.62, x + s * u * 0.32, y - u * 0.28); c.closePath(); c.fillStyle = '#a98a63'; c.fill(); oval(c, x + s * u * 0.52, y - u * 0.16, u * 0.24, u * 0.1, robe, s * 0.35); oval(c, x + s * u * 0.52, y - u * 0.16, u * 0.14, u * 0.05, '#e6a9a0', s * 0.35); });
    if (b) { c.beginPath(); c.moveTo(x - u * 0.16, y + u * 0.42); c.quadraticCurveTo(x - u * 0.2, y + u * 0.42 + b * 0.7, x, y + u * 0.42 + b); c.quadraticCurveTo(x + u * 0.2, y + u * 0.42 + b * 0.7, x + u * 0.16, y + u * 0.42); c.closePath(); c.fillStyle = '#d8c7a4'; c.fill(); }
    c.beginPath(); c.moveTo(x - u * 0.36, y - u * 0.3); c.bezierCurveTo(x - u * 0.3, y - u * 0.52, x + u * 0.3, y - u * 0.52, x + u * 0.36, y - u * 0.3); c.bezierCurveTo(x + u * 0.38, y + u * 0.05, x + u * 0.25, y + u * 0.5, x, y + u * 0.5); c.bezierCurveTo(x - u * 0.25, y + u * 0.5, x - u * 0.38, y + u * 0.05, x - u * 0.36, y - u * 0.3); c.fillStyle = robe; c.fill();
    [-1, 1].forEach(function (s) { oval(c, x + s * u * 0.18, y - u * 0.12, u * 0.07, u * 0.06, '#fff'); rect(c, x + s * u * 0.18 - u * 0.05, y - u * 0.14, u * 0.1, u * 0.04, u * 0.02, C.encre); }); oval(c, x, y + u * 0.28, u * 0.13, u * 0.07, '#d99a90'); ligne(c, [[x - u * 0.08, y + u * 0.39], [x, y + u * 0.42], [x + u * 0.1, y + u * 0.37]], C.encre, max(1.5, u * 0.03));
  }
  function voiture(c, x, y, u) { rect(c, x - u * 0.5, y - u * 0.3, u, u * 0.24, u * 0.08, '#e4455f'); forme(c, [[x - u * 0.3, y - u * 0.28], [x - u * 0.18, y - u * 0.5], [x + u * 0.18, y - u * 0.5], [x + u * 0.32, y - u * 0.28]], '#e4455f'); forme(c, [[x - u * 0.22, y - u * 0.29], [x - u * 0.14, y - u * 0.44], [x + u * 0.14, y - u * 0.44], [x + u * 0.23, y - u * 0.29]], '#bfe9f7'); [-1, 1].forEach(function (s) { rond(c, x + s * u * 0.28, y - u * 0.07, u * 0.1, '#22303a'); rond(c, x + s * u * 0.28, y - u * 0.07, u * 0.045, '#cfd9e2'); }); }
  function deux(S, L, a, b) { L.bouton(a[0], a[1], true); L.bouton(b[0], b[1], true); }
  function titre(c, w, g, a, b) { texte(c, a, w / 2, g * 1.15, g, C.or, 'center', w - 26); if (b) texte(c, b, w / 2, g * 2.4, g * 0.78, C.clair, 'center', w - 26); }

  window.SCENES = {
    portes: {
      etat: function () { return { r: [null, null], t: [0, 0], q: -1, prix: 1, choix: 0, a: 9 }; },
      leviers: function (S, L) { function va(k) { return function () { var i, l = []; for (i = 0; i < 100; i++) l.push(K.portes(!!k)); S.r[k] = l; S.t[k] = 0; S.q = k; L.bruit('pluie'); }; } deux(S, L, ['100 personnes gardent', va(0)], ['100 personnes changent', va(1)]); },
      temps: function (S, dt) { S.a += dt; [0, 1].forEach(function (k) { if (S.r[k]) S.t[k] = min(100, S.t[k] + dt * 42); }); if (S.a > 3.2) { S.a = 0; S.prix = floor(Math.random() * 3); S.choix = floor(Math.random() * 3); } },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), haut = h * 0.5, i, k = min(w * 0.27, haut * 0.5), y0 = g * 2.1, H = haut - y0, ouvre = 0; scene(c, w, h, haut); texte(c, S.q < 0 ? 'Une voiture, deux chèvres' : S.q ? 'On change de porte' : 'On garde sa porte', w / 2, g * 1.05, g, C.or, 'center', w - 26); while (ouvre === S.prix || ouvre === S.choix) ouvre++;
        for (i = 0; i < 3; i++) { var x = w * (0.2 + i * 0.3), fin = S.q >= 0 && S.a > 1.9, vu = (S.q >= 0 && S.a > 0.8 && i === ouvre) || fin, pris = S.q < 0 ? false : (S.q && S.a > 1.4 ? i !== S.choix && i !== ouvre : i === S.choix); rect(c, x - k / 2 - 6, y0 - 4, k + 12, H + 4, 8, pris ? C.or : '#0d3442'); if (vu) { c.fillStyle = '#0b2b37'; c.fillRect(x - k / 2, y0 + 2, k, H - 2); if (i === S.prix) voiture(c, x, haut - 6, k * 0.86); else chevre(c, x, haut - k * 0.42, k * 0.62, k * 0.1); } else { rect(c, x - k / 2, y0 + 2, k, H - 2, 4, '#c2704a'); rect(c, x - k * 0.36, y0 + H * 0.1, k * 0.72, H * 0.34, 4, '#a95c3a'); rect(c, x - k * 0.36, y0 + H * 0.54, k * 0.72, H * 0.34, 4, '#a95c3a'); rond(c, x + k * 0.36, y0 + H * 0.5, k * 0.05, C.or); texte(c, String(i + 1), x, y0 + H * 0.27, k * 0.26, C.clair); } }
        [0, 1].forEach(function (k) { var X = w * (0.05 + k * 0.48), W = w * 0.42, Y = haut + 14, HH = h - Y - 8, n = floor(S.t[k]), gagne = 0, col = (HH - g * 2.1) / W > 0.6 ? 10 : 20, z = min((W - 10) / col, (HH - g * 2.1) / (100 / col)); cadre(c, X, Y, W, HH); for (i = 0; i < 100; i++) { var ok = S.r[k] && i < n; if (ok && S.r[k][i]) gagne++; rect(c, X + W / 2 - z * col / 2 + (i % col) * z + 1, Y + g * 1.9 + floor(i / col) * z + 1, z - 2, z - 2, 3, ok ? S.r[k][i] ? C.vert : '#8c5a6a' : '#1f5a6d'); } texte(c, k ? 'Changer : ' + gagne + ' gagnent' : 'Garder : ' + gagne + ' gagnent', X + W / 2, Y + g * 0.95, g * 0.72, S.r[k] ? C.vert : C.clair, 'center', W - 14); });
      },
      vu: function (S) { return S.t[0] >= 100 && S.t[1] >= 100; }
    },

    fete: {
      etat: function () { var S = { n: 1, v: 1, j: [] }; for (var i = 0; i < 60; i++) S.j.push(floor(Math.random() * 365)); return S; },
      leviers: function (S, L) { L.glisse('Invités', 1, 60, 1, function (v) { S.n = v; }, String); },
      temps: function (S, dt) { S.v = vers(S.v, S.n, dt); },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), R = min(w * 0.4, (h - g * 3.4) * 0.43), x = w / 2, y = g * 3.1 + (h - g * 3.1) / 2, i, pris = {}, dd = 0; scene(c, w, h, h * 0.94); rond(c, x, y, R * 1.13, '#0f3f50'); for (i = 0; i < 12; i++) { var a = i / 12 * 2 * PI - PI / 2; ligne(c, [[x + Math.cos(a) * R * 0.98, y + Math.sin(a) * R * 0.98], [x + Math.cos(a) * R * 1.1, y + Math.sin(a) * R * 1.1]], '#3f8ea3', 3); }
        for (i = 0; i < S.n; i++) { var j = S.j[i], q = pris[j] || 0, b = j / 365 * 2 * PI - PI / 2; pris[j] = q + 1; if (q) dd = 1; }
        for (i = 0; i < S.n; i++) { j = S.j[i]; b = j / 365 * 2 * PI - PI / 2; if (pris[j] > 1) { ligne(c, [[x + Math.cos(b) * R * 0.42, y + Math.sin(b) * R * 0.42], [x + Math.cos(b) * R, y + Math.sin(b) * R]], C.or, 5); rond(c, x + Math.cos(b) * R, y + Math.sin(b) * R, max(7, R * 0.07), C.or); } else rond(c, x + Math.cos(b) * R, y + Math.sin(b) * R, max(4, R * 0.04), C.bleu); }
        rect(c, x - R * 0.3, y - R * 0.02, R * 0.6, R * 0.26, 6, '#ff9db8'); rect(c, x - R * 0.3, y - R * 0.06, R * 0.6, R * 0.1, 5, '#fdf3dc'); for (i = -1; i < 2; i++) { rect(c, x + i * R * 0.17 - R * 0.02, y - R * 0.22, R * 0.04, R * 0.17, 2, '#8fd8ff'); oval(c, x + i * R * 0.17, y - R * 0.27, R * 0.025, R * 0.05, C.or); }
        titre(c, w, g, 'Deux pareils : ' + deci(100 * K.pareils(round(S.v)), S.v > 99 ? 1 : 0) + '\u00a0%', dd ? 'Ici, il y en a deux du même jour !' : 'Ici, tous des jours différents');
      },
      vu: function (S) { return S.n >= 60 && S.v > 59.5; }
    },

    test: {
      etat: function () { var S = { m: 1, t: -1, ord: [], p: 0 }, i, j, x; for (i = 0; i < 1000; i++) S.ord.push(i); for (i = 999; i; i--) { j = floor(Math.random() * (i + 1)); x = S.ord[i]; S.ord[i] = S.ord[j]; S.ord[j] = x; } return S; },
      leviers: function (S, L) { L.bouton('Tester les 1 000 chèvres', function () { if (S.t < 0) S.t = 0; L.bruit('pluie'); }, true); L.glisse('Malades sur 1 000', 1, 100, 1, function (v) { S.m = v; S.p = max(S.p, v); }, String); },
      temps: function (S, dt) { if (S.t >= 0) S.t = min(1000, S.t + dt * 420); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), Y = g * 4.3, H = h - Y - 10, W = w - 20, col = max(20, round(Math.sqrt(1000 * W / H))), lig = Math.ceil(1000 / col), z = min(W / col, H / lig), x0 = w / 2 - z * col / 2, i, r = K.test(S.m), etat = {}, n; scene(c, w, h, h + 9); rect(c, 0, 0, w, h, 0, 'rgba(9,38,49,.72)'); for (i = 0; i < S.m; i++) etat[S.ord[i]] = 1; for (i = 0; i < r.faux; i++) etat[S.ord[999 - i]] = 2;
        for (i = 0; i < 1000; i++) { var x = x0 + (i % col + 0.5) * z, y = Y + (floor(i / col) + 0.5) * z, e = i <= S.t ? etat[i] : 0; rond(c, x, y, z * (e ? 0.46 : 0.3), e === 1 ? '#ff4d5e' : e === 2 ? C.or : '#3f8ea3'); if (e === 1) { rond(c, x, y, z * (0.75 + 0.15 * Math.sin(t * 5)), 'rgba(255,77,94,.35)'); rond(c, x, y, z * 0.46, '#ff4d5e'); } }
        n = S.t >= 1000; texte(c, n ? 'Vraiment malade : ' + round(100 * r.part) + ' sur 100 alertes' : 'Mille chèvres, dont ' + S.m + (S.m > 1 ? ' malades' : ' malade'), w / 2, g * 1.1, g, C.or, 'center', w - 26); if (n) { texte(c, 'Vraies alertes : ' + r.vrais, w / 2, g * 2.3, g * 0.78, '#ff8f9a', 'center', w - 26); texte(c, 'Fausses alertes : ' + r.faux, w / 2, g * 3.3, g * 0.78, C.or, 'center', w - 26); }
      },
      vu: function (S) { return S.t >= 1000 && S.p >= 50; }
    },

    series: {
      etat: function () { return { l: null, t: 0, n: 0, m: [] }; },
      leviers: function (S, L) { L.bouton('Lancer 100 fois', function () { S.l = K.piece(100); S.t = 0; S.n++; S.m.push(K.longue(S.l).n); L.bruit('pluie'); }, true); },
      temps: function (S, dt) { if (S.l) S.t = min(100, S.t + dt * 75); },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), Y = g * 3.3, H = h - Y - g * 1.9, z = 0, W = w - 24, col = 10, i, s = S.l && K.longue(S.l), fini = S.t >= 100; [10, 12, 15, 20].forEach(function (n) { var q = min(W / n, H / Math.ceil(100 / n)); if (q > z) { z = q; col = n; } }); var x0 = w / 2 - z * col / 2; scene(c, w, h, h - g * 1.6);
        for (i = 0; i < 100; i++) { var x = x0 + (i % col + 0.5) * z, y = Y + (floor(i / col) + 0.5) * z, la = S.l && i < S.t, d = fini && i >= s.de && i < s.de + s.n; if (d) rect(c, x - z / 2, y - z / 2, z, z, 0, '#e4455f'); rond(c, x, y, z * 0.41, la ? S.l[i] ? C.or : '#dfe7ee' : '#124a5c'); if (la) texte(c, S.l[i] ? 'P' : 'F', x, y + 1, z * 0.46, C.encre); }
        titre(c, w, g, !S.l ? 'Cent lancers, P pour pile, F pour face' : fini ? 'La plus longue série : ' + s.n : 'On lance…', 'Essais : ' + S.n + ' sur 3'); if (fini) for (i = 0; i < S.m.length && i < 12; i++) texte(c, String(S.m[i]), w / 2 + (i - (min(12, S.m.length) - 1) / 2) * g * 1.7, h - g * 0.75, g * 0.95, C.or);
      },
      vu: function (S) { return S.n >= 3 && S.t >= 100; }
    },

    loto: {
      etat: function () { return { i: 0, a: 1, b: 0, t: 0 }; },
      leviers: function (S, L) { L.glisse('Une grille par semaine, pendant', 0, 8, 0, function (v) { S.i = v; S.a = ANS[v]; L.bruit('tac'); }, function (v) { return mille(ANS[v]) + (v ? '\u00a0ans' : '\u00a0an'); }); },
      temps: function (S, dt) { S.b = vers(S.b, S.i / 8, dt, 3); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), bas = h * 0.92, u = min(w * 0.3, h * 0.27), x = w * 0.36, y = g * 3.7 + u * 0.75, p = 100 * K.loto(S.a), b = u * 0.1 + S.b * (bas - y - u * 0.35), i, n; scene(c, w, h, bas); chevre(c, x, y, u, b, '#e4d8c2'); ligne(c, [[x - u * 0.3, y - u * 0.02], [x - u * 0.06, y - u * 0.02]], '#6b4a2a', 2); ligne(c, [[x + u * 0.06, y - u * 0.02], [x + u * 0.3, y - u * 0.02]], '#6b4a2a', 2); n = 1 + S.i * 6; for (i = 0; i < n; i++) { c.save(); c.translate(w * 0.8 + ((i * 37) % 21 - 10) * w * 0.007, bas - 8 - i * min(9, (bas - g * 6) / 50)); c.rotate(((i * 17) % 9 - 4) * 0.03); rect(c, -w * 0.11, -7, w * 0.22, 12, 3, i % 2 ? '#fdf3dc' : '#ffe08a', '#c9a24a'); c.restore(); }
        texte(c, 'Gros lot : ' + (p < 0.0001 ? 'presque 0' : deci(p, p < 0.001 ? 5 : p < 0.01 ? 4 : p < 1 ? 2 : 0)) + '\u00a0%', w / 2, g * 1.15, g * 1.05, C.or, 'center', w - 26); texte(c, ['La première grille', 'Dix ans de patience', 'Tout un siècle', 'Mille ans', 'Depuis les pyramides', 'Depuis les premiers villages', 'Bien avant les pyramides', 'Le temps de quelques glaciations', 'Et toujours pas sûre'][S.i], w / 2, g * 2.4, g * 0.78, C.clair, 'center', w - 26);
      },
      vu: function (S) { return S.i === 8 && S.b > 0.985; }
    },

    chevreaux: {
      etat: function () { var S = { f: [], a: 0, p: 0, vu: [0, 0] }, i; for (i = 0; i < 40; i++) S.f.push(i % 4); for (i = 39; i; i--) { var j = floor(Math.random() * (i + 1)), x = S.f[i]; S.f[i] = S.f[j]; S.f[j] = x; } return S; },
      leviers: function (S, L) { function va(k) { return function () { S.a = k; S.p = 0; L.bruit('pose'); }; } deux(S, L, ['Au moins une fille', va(1)], ['L’aînée est une fille', va(2)]); },
      temps: function (S, dt) { if (S.a) { S.p = min(1, S.p + dt * 0.8); if (S.p >= 1) S.vu[S.a - 1] += dt; } },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), Y = g * 4.3, W = w - 20, H = h - Y - 10, col = [5, 8, 10].map(function (n) { return [min(W / n * 0.42, H / (40 / n) * 0.62), n]; }).sort(function (a, b) { return b[0] - a[0]; })[0][1], lig = 40 / col, z = W / col, zh = H / lig, i, reste = 0, bon = 0; scene(c, w, h, h + 9);
        for (i = 0; i < 40; i++) { var f = S.f[i], ainee = f < 2, cadette = f % 2 === 0, garde = !S.a || (S.a === 1 ? ainee || cadette : ainee), X = 10 + (i % col) * z, Yy = Y + floor(i / col) * zh, u = min(z * 0.42, zh * 0.62), gagne = S.a && ainee && cadette; if (garde) reste++; if (ainee && cadette) bon++; c.globalAlpha = garde ? 1 : 1 - 0.86 * S.p; rect(c, X + 3, Yy + 3, z - 6, zh - 6, 9, gagne && S.p > 0.9 ? '#2f8f5b' : '#0f3f50'); chevre(c, X + z * 0.29, Yy + zh * 0.56, u, 0, ainee ? '#ffb7ca' : '#a9d4ee'); chevre(c, X + z * 0.72, Yy + zh * 0.62, u * 0.78, 0, cadette ? '#ffb7ca' : '#a9d4ee'); } c.globalAlpha = 1;
        texte(c, S.p >= 1 ? 'Deux filles : ' + bon + ' familles sur ' + reste : 'Quarante familles, deux petits chacune', w / 2, g * 1.1, g, C.or, 'center', w - 26); texte(c, 'En rose, les filles. En bleu, les garçons.', w / 2, g * 2.3, g * 0.72, C.clair, 'center', w - 26); texte(c, 'L’aîné est le plus grand des deux', w / 2, g * 3.3, g * 0.72, C.clair, 'center', w - 26);
      },
      vu: function (S) { return S.vu[0] > 0.8 && S.vu[1] > 0.3; }
    },

    bus: {
      etat: function () { return { k: -1, l: K.bus(false, 120), t: 0, som: [0, 0], n: [0, 0], x: [], fait: [0, 0] }; },
      leviers: function (S, L) { function va(k) { return function () { var i, a; S.k = k; S.l = K.bus(!!k, 120); S.t = 0; S.x = []; S.som[k] = S.n[k] = 0; var gd = K.bus(!!k, 600000), j = 0; for (i = 0; i < 40000; i++) { a = i * 14.77 + 3.1; while (gd[j] < a) j++; S.som[k] += gd[j] - a; S.n[k]++; } for (i = 0; i < 26; i++) S.x.push(Math.random() * 118); L.bruit('pose'); }; } deux(S, L, ['Des bus bien réguliers', va(0)], ['Des bus au hasard', va(1)]); },
      temps: function (S, dt) { if (S.k >= 0) { S.t = min(4, S.t + dt); if (S.t > 2.6) S.fait[S.k] = 1; } },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), L0 = 14, W = w - 28, i, j, rang = 3, H = (h * 0.62 - g * 2.6) / rang, p = min(1, S.t / 2); scene(c, w, h, h * 0.64); titre(c, w, g, S.k < 0 ? 'Deux heures à l’arrêt' : S.k ? 'Des bus au hasard' : 'Des bus bien réguliers');
        for (j = 0; j < rang; j++) { var y = g * 2.4 + (j + 0.62) * H; rect(c, L0, y, W, 7, 3, '#0d3442'); for (i = 0; i < S.l.length; i++) { var q = S.l[i] / 40 - j; if (q < 0 || q >= 1) continue; var X = L0 + q * W, u = min(H * 0.66, W * 0.1); rect(c, X - u * 0.55, y - u * 0.75, u * 1.1, u * 0.62, 5, '#ffc94d'); rect(c, X - u * 0.45, y - u * 0.64, u * 0.9, u * 0.24, 3, '#bfe9f7'); rond(c, X - u * 0.3, y - u * 0.1, u * 0.12, '#22303a'); rond(c, X + u * 0.3, y - u * 0.1, u * 0.12, '#22303a'); } }
        S.x.forEach(function (a, i) { if (i / 26 > p) return; var j = floor(a / 40), y = g * 2.4 + (j + 0.62) * H + 14, X = L0 + (a / 40 - j) * W; rond(c, X, y, 4.5, '#ff8fb1'); });
        [0, 1].forEach(function (k) { var X = w * (0.05 + k * 0.48), BW = w * 0.42, Y = h * 0.64 + 16, HH = h - Y - 10, m = S.n[k] ? S.som[k] / S.n[k] : 0, on = S.n[k] && (S.k !== k || p >= 1); cadre(c, X, Y, BW, HH); texte(c, k ? 'Au hasard' : 'Réguliers', X + BW / 2, Y + HH * 0.24, g * 0.72, C.clair, 'center', BW - 14); texte(c, on ? deci(m, 1) + '\u00a0min' : '?', X + BW / 2, Y + HH * 0.6, min(HH * 0.36, g * 1.5), k ? '#ff8fb1' : C.vert, 'center', BW - 14); texte(c, 'd’attente en moyenne', X + BW / 2, Y + HH * 0.87, g * 0.56, C.clair, 'center', BW - 14); });
      },
      vu: function (S) { return S.fait[0] && S.fait[1] && S.t > 3; }
    },

    cliniques: {
      etat: function () { return { tri: false, p: 0 }; },
      leviers: function (S, L) { L.bouton('Trier les malades', function () { S.tri = !S.tri; L.bruit('pose'); }, true); },
      temps: function (S, dt) { S.p = vers(S.p, S.tri ? 1 : 0, dt, 2.4); },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), Y = g * 2, H = h - Y - 10; scene(c, w, h, h + 9); texte(c, S.p > 0.9 ? 'La Grande gagne deux fois' : 'Qui guérit le mieux ?', w / 2, g * 1.05, g, C.or, 'center', w - 26);
        ['grande', 'petite'].forEach(function (n, k) {
          var X = w * (0.03 + k * 0.485), W = w * 0.455, d = K.CLINIQUES[n], z = min((W - 14) / 10, (H - g * 5.4) / 11.6), x0 = X + W / 2 - z * 5, y0 = Y + g * 1.75, i, tot = 0; cadre(c, X, Y, W, H); texte(c, k ? 'La Petite' : 'La Grande', X + W / 2, Y + g * 0.9, g * 0.86, C.clair, 'center', W - 12);
          var fac = d[0][1], ecart = S.p * (g * 1.5); for (i = 0; i < 100; i++) { var dur = i >= fac, r = dur ? i - fac : i, ok = r < d[dur ? 1 : 0][0], mel = (i * 37 + 11) % 100, ax = mel % 10, ay = floor(mel / 10), bx = i % 10, by = floor(i / 10), px = ax + (bx - ax) * S.p, py = ay + (by - ay) * S.p; if (ok) tot++; var cx = x0 + (px + 0.5) * z, cy = y0 + (py + 0.5) * z + S.p * g * 1.05 + (dur ? ecart : 0); if (dur) rect(c, cx - z * 0.4, cy - z * 0.4, z * 0.8, z * 0.8, z * 0.18, ok ? C.vert : '#ff7d6b'); else rond(c, cx, cy, z * 0.34, ok ? C.vert : '#ff7d6b'); }
          if (S.p > 0.9) { texte(c, 'Échardes : ' + d[0][0] + ' sur ' + d[0][1], X + W / 2, y0 + g * 0.42, g * 0.62, k ? C.clair : C.or, 'center', W - 10); texte(c, 'Pattes : ' + d[1][0] + ' sur ' + d[1][1], X + W / 2, y0 + fac / 10 * z + g * 1.05 + g * 0.72, g * 0.62, k ? C.clair : C.or, 'center', W - 10); texte(c, (k ? '90\u00a0% et 50\u00a0%' : '95\u00a0% et 70\u00a0%'), X + W / 2, Y + H - g * 0.7, g * 0.8, k ? C.clair : C.or, 'center', W - 10); } else texte(c, 'Guéris : ' + tot + ' sur 100', X + W / 2, Y + H - g * 0.7, g * 0.8, k ? C.or : C.clair, 'center', W - 10);
        });
      },
      vu: function (S) { return S.tri && S.p > 0.995; }
    }
  };
})();
