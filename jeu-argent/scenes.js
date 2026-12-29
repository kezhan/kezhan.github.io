/* The eight counters: what each one draws and the levers it offers. Numbers: calculs.js. Words: plats.js. The engine is the one of the quantum café (../jeu-quantique/jeu.js).
 * A scene: { etat() → S ; leviers(S, L) ; temps(S, dt) ; dessine(c, w, h, S, t) ; vu(S) → true once the thing to see has been seen } */
(function () {
  'use strict';
  var A = window.Argent, PI = Math.PI, min = Math.min, max = Math.max, round = Math.round, F = '"Baloo 2", system-ui, sans-serif';
  var C = { trait: '#93c4b4', clair: '#fdf3dc', or: '#ffc94d', rouge: '#ff7d6b', vert: '#7be0a3', bleu: '#8fd8ff', sombre: '#15463b', encre: '#0d2a24' };
  function T(t) { return window.Langues && Langues.t ? Langues.t(t) : t; }      // the French sentence is completed first, then translated
  function nombre(n) { return String(round(n)).replace(/\B(?=(\d{3})+$)/g, '\u202f'); }
  function eur(n) { return nombre(n) + '\u00a0€'; }
  function rond(c, x, y, r, k) { c.beginPath(); c.arc(x, y, max(0, r), 0, 7); c.fillStyle = k; c.fill(); }
  function rect(c, x, y, w, h, r, k, b) { c.beginPath(); if (c.roundRect) c.roundRect(x, y, w, h, r); else c.rect(x, y, w, h); if (k) { c.fillStyle = k; c.fill(); } if (b) { c.strokeStyle = b; c.lineWidth = 3; c.stroke(); } }
  function forme(c, p, k) { c.beginPath(); p.forEach(function (q, i) { c[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); c.closePath(); c.fillStyle = k; c.fill(); }
  function ligne(c, p, k, e) { c.beginPath(); p.forEach(function (q, i) { c[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); c.strokeStyle = k; c.lineWidth = e || 3; c.lineCap = c.lineJoin = 'round'; c.stroke(); }
  function texte(c, t, x, y, n, k, a, large) { t = T(t); c.fillStyle = k || C.clair; c.textAlign = a || 'center'; c.textBaseline = 'middle'; c.font = '700 ' + n + 'px ' + F; while (large && n > 12 && c.measureText(t).width > large) { n--; c.font = '700 ' + n + 'px ' + F; } c.fillText(t, x, y); }
  function vers(a, b, dt, v) { var x = a + (b - a) * min(1, dt * (v || 6)); return Math.abs(b - x) < 0.0005 * max(1, Math.abs(b)) ? b : x; }
  function gros(w, h) { return max(19, min(38, min(w, h) * 0.068)); }
  function croissant(c, x, y, r) { c.beginPath(); c.arc(x, y, r, PI * 1.02, PI * 1.98); c.arc(x, y + r * 0.42, r * 0.62, -0.25, PI + 0.25, true); c.closePath(); c.fillStyle = '#e9a24a'; c.fill(); c.strokeStyle = '#9a5a1c'; c.lineWidth = max(1, r * 0.13); c.stroke(); }

  window.SCENES = {
    boule: {
      etat: function () { return { ans: 0, a: 0 }; },
      leviers: function (S, L) { L.glisse('Années qui passent', 0, 40, 0, function (v) { S.ans = v; }, function (v) { return String(v); }); },
      temps: function (S, dt) { S.a = vers(S.a, S.ans, dt); },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), p = S.a / 40, somme = A.boule(1000, 0.05, S.a), R = min(w * 0.2, h * 0.21) * Math.sqrt(somme / A.boule(1000, 0.05, 40)), sol = function (x) { return h * 0.5 + (x / w) * h * 0.36; }, x = w * (0.13 + p * 0.55), i;
        c.fillStyle = '#1b5a72'; c.fillRect(0, 0, w, h); for (i = 0; i < 26; i++) rond(c, (i * 97 + 31) % w, (i * 61 + 17) % (h * 0.62), 1.6 + i % 3, 'rgba(255,255,255,.5)');
        forme(c, [[0, h * 0.62], [w * 0.3, h * 0.36], [w * 0.55, h * 0.6], [w * 0.8, h * 0.42], [w, h * 0.55], [w, h], [0, h]], '#2c7590');
        forme(c, [[0, sol(0)], [w, sol(w)], [w, h], [0, h]], '#f2f8ff'); [0.06, 0.86, 0.95].forEach(function (f, k) { var X = w * f, Y = sol(X) + 3, H = h * (0.15 + k * 0.03); rect(c, X - 4, Y - H * 0.25, 8, H * 0.25, 1, '#6b4427'); forme(c, [[X - H * 0.3, Y - H * 0.2], [X + H * 0.3, Y - H * 0.2], [X, Y - H]], '#1f7a55'); });
        var y = sol(x) - R * 0.93; c.save(); c.translate(x, y); c.rotate(S.a * 0.9); rond(c, 0, 0, R, '#ffffff'); c.strokeStyle = '#a9cbe6'; c.lineWidth = max(1.5, R * 0.05); for (i = 0; i < 3; i++) { c.beginPath(); c.arc(0, 0, R * (0.35 + i * 0.22), i, i + 1.9); c.stroke(); } c.beginPath(); c.arc(0, 0, R, 0, 7); c.stroke(); c.restore();
        texte(c, eur(somme), w / 2, g * 1.2, g * 1.45, C.or, 'center', w - 30); texte(c, 'Sans les intérêts des intérêts : ' + eur(A.droite(1000, 0.05, S.a)), w / 2, g * 2.5, g * 0.72, C.clair, 'center', w - 30);
      },
      vu: function (S) { return S.ans >= 40 && S.a > 39.8; }
    },

    dette: {
      etat: function () { return { p: 40, m: 0, d: A.dette(2000, 0.2, 40), fini: false }; },
      leviers: function (S, L) { L.glisse('Tu paies chaque mois', 30, 200, 40, function (v) { S.p = v; S.m = 0; S.fini = false; S.d = A.dette(2000, 0.2, v); }, function (v) { return eur(v); }); },
      temps: function (S, dt) { var f = S.d.mois; if (f === Infinity) S.m = min(120, S.m + dt * 18); else { S.m = min(f, S.m + dt * 18); S.fini = S.m >= f; } },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), m = Math.floor(S.m), reste = S.d.mois === Infinity ? 2000 * Math.pow(1 + 0.2 / 12, m) - S.p * (Math.pow(1 + 0.2 / 12, m) - 1) / (0.2 / 12) : S.d.soldes[m], inter = A.interetDuMois(reste, 0.2), W = min(w * 0.74, h * 1.05), X = (w - W) / 2, Y = h * 0.4, H = min(h * 0.36, W * 0.5), i;
        for (i = 0; i < 40; i++) { rect(c, (i % 8) * w / 8 + 2, Math.floor(i / 8) * h * 0.17 + 2, w / 8 - 4, h * 0.17 - 4, 5, i % 2 ? '#1c5548' : '#1a4f43'); } c.fillStyle = '#123c33'; c.fillRect(0, h * 0.85, w, h * 0.15);
        var n = min(1.06, reste / 2000 * 0.84), ny = Y + H * (1 - n); c.save(); c.beginPath(); c.moveTo(X, Y); c.lineTo(X + W, Y); c.quadraticCurveTo(X + W, Y + H, X + W * 0.82, Y + H); c.lineTo(X + W * 0.18, Y + H); c.quadraticCurveTo(X, Y + H, X, Y); c.closePath(); c.fillStyle = '#e9f3ef'; c.fill(); c.clip(); c.fillStyle = C.rouge; c.beginPath(); c.moveTo(X, Y + H); for (i = 0; i <= 20; i++) c.lineTo(X + W * i / 20, ny + Math.sin(i * 0.9 + t * 3) * 3); c.lineTo(X + W, Y + H); c.closePath(); if (reste > 1) c.fill(); c.restore();
        rect(c, X - 12, Y - 10, W + 24, 16, 8, '#ffffff'); rect(c, X + W * 0.17, Y + H, W * 0.07, h * 0.05, 5, C.or); rect(c, X + W * 0.76, Y + H, W * 0.07, h * 0.05, 5, C.or);
        var rx = X + W * 0.2, ry = Y - h * 0.13, e = max(2, inter / 33.3 * 9); ligne(c, [[rx - W * 0.2, ry], [rx, ry], [rx, ry + h * 0.045]], C.or, 13); if (reste > 1) ligne(c, [[rx, ry + h * 0.06], [rx, ny]], C.rouge, e);
        var bx = X + W * 0.56, by = Y + H; rect(c, bx - 13, by - 2, 26, 13, 4, '#8a9a95'); if (reste > 1) ligne(c, [[bx, by + 14], [bx, h * 0.93]], C.rouge, min(26, max(3, S.p / 33.3 * 9))); 
        texte(c, 'Intérêts : + ' + eur(inter), rx + 18, ry + 2, g * 0.72, C.clair, 'left', w - rx - 26); texte(c, 'Tu paies : − ' + eur(S.p), bx + 24, h * 0.92, g * 0.72, C.clair, 'left', w - bx - 32);
        texte(c, 'Tu dois ' + eur(reste), w / 2, Y + H * 0.42, g * 1.05, reste / 2000 > 0.55 ? '#5a1710' : C.encre, 'center', W * 0.8);
        texte(c, S.d.mois === Infinity ? 'Elle ne se videra jamais.' : S.fini ? 'Fini en ' + duree(S.d.mois) + '. Payé en tout : ' + eur(S.d.paye) : duree(m), w / 2, g * 1.1, g * 0.95, C.or, 'center', w - 26);
      },
      vu: function (S) { return S.fini && S.p >= 80; }
    },

    matelas: {
      etat: function () { return { ans: 0, t: 2, v: 1 }; },
      leviers: function (S, L) { L.glisse('Années qui passent', 0, 30, 0, function (v) { S.ans = v; }, function (v) { return String(v); }); L.glisse('Les prix montent chaque année de', 0, 10, 2, function (v) { S.t = v; }, function (v) { return v + '\u00a0%'; }); },
      temps: function (S, dt) { S.v = vers(S.v, A.matelas(1, S.t / 100, S.ans), dt); },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), haut = g * 3.1, B = h * 0.25, H = h - haut - B - 8, k = min((w - 30) / 10, H / 10), r = k * 0.46, i, x0 = w / 2 - k * 4.5, y0 = haut + (H - k * 10) / 2 + k * 0.6, n = S.v * 100;
        for (i = 0; i < 100; i++) { c.globalAlpha = i < n ? 1 : 0.13; croissant(c, x0 + (i % 10) * k, y0 + Math.floor(i / 10) * k, r); } c.globalAlpha = 1;
        var lw = min(w * 0.84, h * 1.1), lx = (w - lw) / 2, ly = h - B; rect(c, lx - 10, ly - B * 0.1, 16, B * 0.98, 6, '#8a5a34'); rect(c, lx + lw - 6, ly + B * 0.2, 16, B * 0.68, 6, '#8a5a34'); rect(c, lx, ly + B * 0.52, lw, B * 0.2, 5, '#8a5a34'); for (i = 0; i < 5; i++) { rect(c, lx + lw * (0.3 + i * 0.075), ly + B * 0.41, lw * 0.13, B * 0.13, 3, i % 2 ? '#8fd6a5' : '#74c48e', '#3f8a5a'); } rect(c, lx, ly + B * 0.14, lw, B * 0.31, 12, '#f0ead8'); rect(c, lx + lw * 0.3, ly + B * 0.1, lw * 0.7, B * 0.3, 12, '#4f8fc0'); rect(c, lx + 10, ly, lw * 0.22, B * 0.2, 9, '#ffffff');
        texte(c, '1\u202f000\u00a0€ sous le matelas', w / 2, g, g * 0.8, C.clair, 'center', w - 26); texte(c, 'Ils achètent comme ' + eur(S.v * 1000) + ' aujourd’hui', w / 2, g * 2.2, g * 0.98, C.or, 'center', w - 26);
      },
      vu: function (S) { return S.ans >= 30 && Math.abs(S.v - A.matelas(1, S.t / 100, S.ans)) < 0.004; }
    },

    yoyo: {
      etat: function () { return { b: 0, v: 0 }; },
      leviers: function (S, L) { L.glisse('Ça baisse, puis ça remonte de', 0, 90, 0, function (v) { S.b = v; }, function (v) { return v + '\u00a0%'; }); },
      temps: function (S, dt) { S.v = vers(S.v, S.b, dt); },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), b = S.v / 100, l = [[1, C.vert, 'Dimanche'], [1 - b, C.rouge, 'Lundi'], [A.yoyo(b, b), C.or, 'Mardi']], bas = h - g * 1.9, H = bas - g * 4.1, L = min(w * 0.22, 150), i;
        ligne(c, [[14, bas - H], [w - 14, bas - H]], 'rgba(253,243,220,.28)', 2); l.forEach(function (q, k) { var x = w * (0.19 + k * 0.31), z = H * q[0]; rect(c, x - L / 2, bas - z, L, max(3, z), 10, q[1]); for (i = 1; i * 24 < z; i++) ligne(c, [[x - L / 2 + 8, bas - i * 24], [x + L / 2 - 8, bas - i * 24]], 'rgba(13,42,36,.22)', 3); texte(c, eur(q[0] * 100), x, bas - z - g * 0.75, g * 0.95, C.clair); texte(c, q[2], x, bas + g * 0.85, g * 0.72, C.trait, 'center', w * 0.29); });
        ligne(c, [[10, bas + 2], [w - 10, bas + 2]], C.trait, 4); texte(c, 'Pour revenir à 100\u00a0€, il faut + ' + round(A.remonter(round(S.v) / 100) * 100) + '\u00a0%', w / 2, g * 1.2, g * 0.95, C.or, 'center', w - 26);
      },
      vu: function (S) { return S.b >= 50 && Math.abs(S.v - S.b) < 0.5; }
    },

    casino: {
      etat: function () { var l = []; for (var i = 0; i < 100; i++) l.push(A.joueur()); return { l: l, n: 0, va: false, reste: 0 }; },
      leviers: function (S, L) { L.bouton('Lancer la nuit : 300 tours', function () { S.l = S.l.map(A.joueur); S.n = 0; S.va = true; L.bruit('pluie'); }, true); },
      temps: function (S, dt) { if (!S.va) return; S.reste += dt * 60; while (S.reste >= 1 && S.n < 300) { S.reste--; S.n++; S.l.forEach(function (j) { A.tour(j); }); } if (S.n >= 300) S.va = false; },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), larg = w > h * 1.25, col = larg ? 20 : 10, lig = 100 / col, haut = g * 3.3, RR = min(h * 0.12, w * 0.12), H = h - haut - RR * 2.2, k = min((w - 24) / col, H / lig / 1.12), i, x0 = w / 2 - k * (col - 1) / 2, y0 = haut + (H - k * lig * 1.12) / 2 + k * 0.5, n = S.l.filter(function (j) { return j.ruine; }).length;
        S.l.forEach(function (j, q) { var x = x0 + (q % col) * k, y = y0 + Math.floor(q / col) * k * 1.12, r = k * 0.4, p = [['#f2c9a5', '#c98a5e', '#8a5636'][q % 3], ['#2f7fb5', '#7a4fb0', '#1f8178'][(q * 7) % 3]]; c.globalAlpha = j.ruine ? 0.38 : 1; rect(c, x - r * 0.85, y + r * 0.05, r * 1.7, r * 1.05, r * 0.4, j.ruine ? '#78867f' : p[1]); rect(c, x - r * 0.5, y - r, r, r * 1.12, r * 0.42, p[0]); if (!j.ruine) forme(c, [[x - r * 0.17, y + r * 0.15], [x + r * 0.17, y + r * 0.15], [x + r * 0.12, y + r * 0.85], [x, y + r], [x - r * 0.12, y + r * 0.85]], C.or); if (r > 7) { rond(c, x - r * 0.2, y - r * 0.4, r * 0.075, C.encre); rond(c, x + r * 0.2, y - r * 0.4, r * 0.075, C.encre); c.beginPath(); c.arc(x, y - (j.ruine ? 0.02 : 0.24) * r, r * 0.17, j.ruine ? PI * 1.15 : 0.2, j.ruine ? PI * 1.85 : PI - 0.2); c.strokeStyle = C.encre; c.lineWidth = 1.4; c.stroke(); } }); c.globalAlpha = 1;
        var cy = h - RR * 1.08, a = S.va ? t * 5 : S.n * 0.1; for (i = 0; i < 37; i++) { c.beginPath(); c.moveTo(w / 2, cy); c.arc(w / 2, cy, RR, a + i * 2 * PI / 37, a + (i + 1) * 2 * PI / 37); c.closePath(); c.fillStyle = i ? i % 2 ? '#d8433a' : '#161616' : '#2fbf71'; c.fill(); } rond(c, w / 2, cy, RR * 0.6, '#8a5a34'); rond(c, w / 2, cy, RR * 0.2, C.or); rond(c, w / 2 + Math.cos(-a * 1.6) * RR * 0.72, cy + Math.sin(-a * 1.6) * RR * 0.72, max(3, RR * 0.09), '#fff');
        texte(c, 'Tour ' + S.n + ' sur 300', w / 2, g, g * 0.8, C.clair); texte(c, 'Poches vides : ' + n + ' sur 100', w / 2, g * 2.2, g * 1.05, C.or, 'center', w - 26);
      },
      vu: function (S) { return S.n >= 300; }
    },

    frais: {
      etat: function () { return { f: 0, v: 0 }; },
      leviers: function (S, L) { L.glisse('Frais pris chaque année', 0, 30, 0, function (v) { S.f = v; }, function (v) { return (v / 10).toFixed(1).replace('.', ',') + '\u00a0%'; }); },
      temps: function (S, dt) { S.v = vers(S.v, S.f, dt); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), part = A.mange(0.05, S.v / 1000, 30), haut = g * 3, H = h - haut, R = min(w * 0.27, H * 0.38), x = w * 0.36, y = haut + H * 0.47, a = part * 2 * PI, i;
        c.fillStyle = '#7c4c2a'; c.fillRect(0, y + R * 0.72, w, h); rect(c, x - R * 1.16, y + R * 0.8, R * 2.32, R * 0.18, 8, '#c98f55');
        c.save(); c.beginPath(); c.moveTo(x, y); c.arc(x, y, R, a / 2, 2 * PI - a / 2); c.closePath(); c.fillStyle = '#ffd35c'; c.fill(); c.clip(); [[-0.5, -0.4, 0.15], [-0.2, 0.55, 0.19], [-0.68, 0.2, 0.12], [0.1, -0.68, 0.12], [0.5, 0.5, 0.13], [-0.18, -0.08, 0.09], [0.55, -0.42, 0.1]].forEach(function (q) { rond(c, x + q[0] * R, y + q[1] * R, q[2] * R, '#e3a92c'); }); c.restore(); c.beginPath(); c.moveTo(x, y); c.arc(x, y, R, a / 2, 2 * PI - a / 2); c.closePath(); c.strokeStyle = '#c77f16'; c.lineWidth = 5; c.stroke();
        var s = min(w * 0.13, H * 0.2) * (0.42 + part * 0.9), mx = min(w - s * 1.3, x + R * 1.12 + s * 0.75), my = y + R * 0.8 - s * 0.9 + (part > 0.02 ? Math.sin(t * 9) * 1.2 : 0); ligne(c, [[mx + s * 0.8, my + s * 0.6], [mx + s * 1.35, my + s * 0.5], [mx + s * 1.2, my + s * 0.05]], '#e79aa8', max(2, s * 0.08)); c.beginPath(); c.ellipse(mx, my + s * 0.1, s, s * 0.82, 0, 0, 7); c.fillStyle = '#b9c2cc'; c.fill(); c.beginPath(); c.ellipse(mx, my + s * 0.32, s * 0.62, s * 0.52, 0, 0, 7); c.fillStyle = '#e8edf1'; c.fill(); var tx = mx - s * 0.55, ty = my - s * 0.62; rond(c, tx - s * 0.12, ty - s * 0.38, s * 0.2, '#b9c2cc'); rond(c, tx + s * 0.36, ty - s * 0.32, s * 0.22, '#b9c2cc'); rond(c, tx + s * 0.36, ty - s * 0.32, s * 0.13, '#f0aebb'); forme(c, [[tx - s * 0.62, ty + s * 0.16], [tx - s * 0.05, ty - s * 0.38], [tx + s * 0.45, ty - s * 0.18], [tx + s * 0.4, ty + s * 0.36], [tx - s * 0.1, ty + s * 0.36]], '#b9c2cc'); rond(c, tx - s * 0.6, ty + s * 0.16, s * 0.08, '#e0637f'); rond(c, tx - s * 0.16, ty - s * 0.04, s * 0.06, C.encre); for (i = -1; i < 2; i++) ligne(c, [[tx - s * 0.5, ty + s * 0.2], [tx - s * 0.75, ty + s * (0.24 + i * 0.12)]], '#8795a3', 1.5);
        texte(c, 'Ton gain : ' + eur((A.boule(10000, 0.05, 30) - 10000) * (1 - part)), w / 2, g, g * 0.95, C.or, 'center', w - 26); texte(c, 'La souris a mangé ' + round(part * 100) + '\u00a0%', w / 2, g * 2.15, g * 0.8, C.clair, 'center', w - 26);
      },
      vu: function (S) { return S.f >= 20 && Math.abs(S.v - S.f) < 0.15; }
    },

    club: {
      etat: function () { return { n: 1, v: 1 }; },
      leviers: function (S, L) { L.bouton('Un étage de plus', function () { if (S.n < 15) S.n++; L.bruit('tac'); }, true); L.bouton('+ 3 étages', function () { S.n = min(15, S.n + 3); L.bruit('pluie'); }); },
      temps: function (S, dt) { S.v = vers(S.v, S.n, dt, 5); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), haut = g * 3.4, H = h - haut - 12, e = H / max(6, S.v + 1), i, j, trop = S.n >= 13, tr = trop ? Math.sin(t * 40) * 2 : 0;
        for (i = 0; i <= Math.ceil(S.v); i++) { var W = min(w - 20, (w - 20) * (i + 0.9) / max(6.5, S.v + 1)), y = haut + i * e, craque = i >= 13; c.globalAlpha = min(1, max(0, S.v - i + 1)); rect(c, w / 2 - W / 2 + tr, y + 2, W, e - 4, min(9, e * 0.25), craque ? C.rouge : ['#e8b93c', '#d9a02d'][i % 2]); var q = min(i === 0 ? 1 : i === 1 ? 6 : 400, Math.floor(W / max(5, e * 0.62 / (1 + i * 0.12)))), d = W / q; for (j = 0; j < q; j++) { var x = w / 2 - W / 2 + (j + 0.5) * d + tr, r = min(e * 0.2, d * 0.36); rond(c, x, y + e * 0.36, r * 0.62, '#4a2f12'); rect(c, x - r, y + e * 0.36 + r * 0.7, r * 2, min(e * 0.36, r * 1.6), r * 0.6, '#4a2f12'); } } c.globalAlpha = 1;
        texte(c, 'Étage ' + S.n + ' : ' + nombre(A.etage(S.n)) + ' amis à trouver', w / 2, g, g * 0.92, trop ? C.rouge : C.or, 'center', w - 26); texte(c, trop ? 'Il n’y a plus personne sur Terre !' : 'Sur la Terre : un peu plus de 8 milliards', w / 2, g * 2.2, g * 0.78, C.clair, 'center', w - 26);
      },
      vu: function (S) { return S.n >= 13 && S.v > 12.8; }
    },

    maison: {
      etat: function () { return { ans: 10, v: 10 }; },
      leviers: function (S, L) { L.glisse('Durée du prêt, en années', 10, 30, 10, function (v) { S.ans = v; }, function (v) { return String(v); }); },
      temps: function (S, dt) { S.v = vers(S.v, S.ans, dt); },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), p = A.pret(200000, 0.035, S.ans), part = A.pret(200000, 0.035, S.v).interets / 200000, sol = h - g * 2.2, M = min(w * 0.46, (sol - g * 3.6) * 0.92), dess = function (x, f, toi) {
          var y = sol, W = M * 0.84, H = M * 0.6; c.save(); c.beginPath(); c.rect(x - M / 2 - 4, y - M * 1.2 * f - 1, M + 8, M * 1.2 * f + 2); c.clip(); rect(c, x + W * 0.2, y - M * 1.08, M * 0.11, M * 0.3, 3, '#a8553c'); rect(c, x - W / 2, y - H, W, H, 4, toi ? '#f6e3bd' : '#e7edf5'); forme(c, [[x - M / 2, y - H + 2], [x, y - M * 1.06], [x + M / 2, y - H + 2]], toi ? '#c9573f' : '#3c4a78'); rect(c, x - M * 0.09, y - M * 0.3, M * 0.18, M * 0.3, 5, toi ? '#1f8178' : '#22252f'); [-0.27, 0.27].forEach(function (q) { rect(c, x + q * M - M * 0.075, y - M * 0.42, M * 0.15, M * 0.15, 4, '#8fd8ff', '#ffffff'); }); c.restore();
          if (!toi) { c.setLineDash([6, 6]); c.beginPath(); c.moveTo(x - W / 2, y); c.lineTo(x - W / 2, y - H); c.lineTo(x - M / 2, y - H); c.lineTo(x, y - M * 1.06); c.lineTo(x + M / 2, y - H); c.lineTo(x + W / 2, y - H); c.lineTo(x + W / 2, y); c.strokeStyle = 'rgba(253,243,220,.35)'; c.lineWidth = 2.5; c.stroke(); c.setLineDash([]); } };
        c.fillStyle = '#1b5a72'; c.fillRect(0, 0, w, sol); for (var i = 0; i < 22; i++) rond(c, (i * 97 + 31) % w, g * 3 + (i * 61 + 17) % max(20, sol * 0.5), 1.2 + i % 3 * 0.6, 'rgba(255,255,255,.6)'); rond(c, w * 0.5, g * 3.6 + M * 0.2, M * 0.13, '#fff3c4'); c.beginPath(); c.moveTo(0, sol); c.quadraticCurveTo(w * 0.3, sol - M * 0.55, w * 0.62, sol); c.quadraticCurveTo(w * 0.85, sol - M * 0.4, w, sol - M * 0.18); c.lineTo(w, sol); c.fillStyle = '#23607a'; c.fill();
        c.fillStyle = '#2c6e4c'; c.fillRect(0, sol, w, h); dess(w * 0.27, 1, true); dess(w * 0.73, min(1, part), false); texte(c, 'La tienne', w * 0.27, sol + g * 1.1, g * 0.78, C.clair, 'center', w * 0.44); texte(c, 'Celle de la pie : ' + eur(p.interets), w * 0.73, sol + g * 1.1, g * 0.78, C.clair, 'center', w * 0.5);
        texte(c, 'Chaque mois : ' + eur(p.mois), w / 2, g, g * 0.85, C.clair, 'center', w - 26); texte(c, 'Rendu en tout : ' + eur(p.tout), w / 2, g * 2.2, g * 1.05, C.or, 'center', w - 26);
      },
      vu: function (S) { return S.ans >= 25 && S.v > 24.8; }
    }
  };
  function duree(m) { var a = Math.floor(m / 12), r = m % 12, l = []; if (a) l.push(a + (a > 1 ? ' ans' : ' an')); if (r || !a) l.push(r + ' mois'); return l.join(' et '); }
})();
