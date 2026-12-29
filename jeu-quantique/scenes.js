/* The nine tables of the quantum café: what each one draws and the levers it offers. Numbers: physique.js. Words: plats.js.
 * A scene: { etat() → S ; leviers(S, L) builds the controls with L.bouton / L.glisse / L.interrupteur ; temps(S, dt) ; dessine(c, w, h, S, t) ; vu(S) → true once the thing to see has been seen } */
(function () {
  'use strict';
  var Q = window.Quantique, PI = Math.PI, min = Math.min, max = Math.max, round = Math.round, F = '"Baloo 2", system-ui, sans-serif';
  var C = { fond: '#141a36', table: '#0e1329', trait: '#8fa2dc', clair: '#fdf3dc', or: '#ffc94d', bleu: '#6fd3ff', rose: '#ff8fb1', vert: '#7be0a3', gris: '#5b668f' };
  function T(t, v) { var s = v ? t.replace(/\{(\w+)\}/g, function (m, k) { return v[k] === undefined ? m : v[k]; }) : t; return window.Langues && Langues.t ? Langues.t(s) : s; }      // the French sentence is completed first, then translated
  function nombre(n) { return String(n).replace(/\B(?=(\d{3})+$)/g, '\u202f'); }
  function chiffres(n) { return window.Langues && Langues.active && Langues.langue === 'en' ? nombre(n).replace(/\u202f/g, ',') : nombre(n); }      // a number alone on the drawing
  function rond(c, x, y, r, k) { c.beginPath(); c.arc(x, y, r, 0, 7); c.fillStyle = k; c.fill(); }
  function rect(c, x, y, w, h, r, k, b) { c.beginPath(); if (c.roundRect) c.roundRect(x, y, w, h, r); else c.rect(x, y, w, h); if (k) { c.fillStyle = k; c.fill(); } if (b) { c.strokeStyle = b; c.lineWidth = 2.5; c.stroke(); } }
  function texte(c, t, x, y, n, k, a, large) { c.fillStyle = k || C.clair; c.textAlign = a || 'center'; c.textBaseline = 'middle'; c.font = '700 ' + n + 'px ' + F; while (large && n > 11 && c.measureText(t).width > large) { n--; c.font = '700 ' + n + 'px ' + F; } c.fillText(t, x, y); }
  function ligne(c, p, k, e) { c.beginPath(); p.forEach(function (q, i) { c[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); c.strokeStyle = k; c.lineWidth = e || 3; c.lineCap = 'round'; c.stroke(); }
  function halo(c, x, y, r, k) { var g = c.createRadialGradient(x, y, 0, x, y, r); g.addColorStop(0, k); g.addColorStop(1, 'rgba(20,26,54,0)'); c.fillStyle = g; c.fillRect(x - r, y - r, 2 * r, 2 * r); }

  /* ---------- the screen where grains arrive, seen from the front: every point stays, and the hills under it count them ---------- */
  var BARRES = 90;
  function plaque() { return { x: [], y: [], h: new Array(BARRES).fill(0), n: 0 }; }
  function arrive(p, x) { p.n++; p.h[min(BARRES - 1, Math.floor((x + 1) / 2 * BARRES))]++; p.x.push(x); p.y.push(Math.random()); if (p.x.length > 7000) { p.x.shift(); p.y.shift(); } p.neuf = 1; }
  function dessinePlaque(c, p, X, Y, W, H, k) {
    var bas = max(46, H * 0.26), haut = H - bas, d = window.devicePixelRatio || 1, i, m = 1; rect(c, X, Y, W, H, 14, '#0a0e20', '#34407a');
    if (!p.toile || p.w !== W || p.hh !== haut || p.depuis > p.x.length) { p.toile = document.createElement('canvas'); p.toile.width = max(1, W * d); p.toile.height = max(1, haut * d); p.w = W; p.hh = haut; p.depuis = 0; }
    var g = p.toile.getContext('2d'); g.fillStyle = k; for (i = p.depuis; i < p.x.length; i++) { g.globalAlpha = p.n < 60 ? 1 : 0.62; g.beginPath(); g.arc((p.x[i] + 1) / 2 * W * d, (0.04 + p.y[i] * 0.92) * haut * d, (p.n < 60 ? 2.6 : 1.25) * d, 0, 7); g.fill(); } p.depuis = p.x.length;
    c.drawImage(p.toile, X, Y, W, haut); for (i = 0; i < BARRES; i++) m = max(m, p.h[i]); c.fillStyle = k; for (i = 0; i < BARRES; i++) { var z = p.h[i] / max(m, 6) * (bas - 14); c.globalAlpha = 0.9; c.fillRect(X + 4 + i * (W - 8) / BARRES, Y + H - 6 - z, max(1, (W - 8) / BARRES - 0.8), z); } c.globalAlpha = 1;
    ligne(c, [[X + 4, Y + haut], [X + W - 4, Y + haut]], '#34407a', 1.5); if (!p.n) texte(c, '?', X + W / 2, Y + haut / 2, min(150, haut * 0.6), '#34407a');
  }
  /* the gun and the wall, seen from above; the grain is drawn only where one knows it is: leaving, and arriving */
  function appareil(c, X, Y, W, H, o) {
    var debout = W > H * 1.6, cx = X + W / 2, cy = Y + H / 2, A = debout ? [X + 26, cy] : [cx, Y + 26], M = debout ? X + W * 0.62 : Y + H * 0.62, e = o.ecart, a = o.fente, L = debout ? H : W, m = debout ? cy : cx, i;
    c.save(); c.beginPath(); c.rect(X, Y, W, H); c.clip();
    for (i = 0; i < 6; i++) { var r = ((o.t * 26 + i * 24) % 144) + 8; c.globalAlpha = 0.4 * (1 - r / 152) * (o.vague || 0); c.beginPath(); if (debout) c.arc(A[0] + 14, A[1], r, -1.1, 1.1); else c.arc(A[0], A[1] + 14, r, PI / 2 - 1.1, PI / 2 + 1.1); c.strokeStyle = o.k; c.lineWidth = 2.5; c.stroke();
      (e ? [-e, e] : [0]).forEach(function (q) { var s = ((o.t * 26 + i * 18) % 108) + 3; c.globalAlpha = 0.5 * (1 - s / 112) * (o.vague || 0); c.beginPath(); if (debout) c.arc(M + 4, m + q, s, -1.4, 1.4); else c.arc(m + q, M + 4, s, PI / 2 - 1.4, PI / 2 + 1.4); c.stroke(); }); }
    c.globalAlpha = 1; var bords = e ? [[-L, -e - a], [-e + a, e - a], [e + a, L]] : [[-L, -a], [a, L]]; bords.forEach(function (b) { if (debout) rect(c, M - 4, m + b[0], 8, b[1] - b[0], 2, C.trait); else rect(c, m + b[0], M - 4, b[1] - b[0], 8, 2, C.trait); });
    if (debout) rect(c, A[0] - 18, A[1] - 13, 32, 26, 8, C.or); else rect(c, A[0] - 13, A[1] - 18, 26, 32, 8, C.or);
    if (o.oeil !== undefined) { var ox = debout ? M + 26 : m, oy = debout ? m : M + 26, u = max(0.06, o.oeil); c.beginPath(); c.ellipse(ox, oy, 19, 13 * u, 0, 0, 7); c.fillStyle = C.clair; c.fill(); if (u > 0.2) { rond(c, ox, oy, min(8, 12 * u), C.rose); rond(c, ox, oy, min(4, 6 * u), '#1a1030'); } c.beginPath(); c.ellipse(ox, oy, 19, 13 * u, 0, 0, 7); c.strokeStyle = C.rose; c.lineWidth = 2; c.stroke(); }
    c.restore();
  }
  function deuxZones(w, h) { return w > h * 1.15 ? { a: [10, 10, w * 0.34 - 10, h - 20], b: [w * 0.34 + 8, 10, w * 0.66 - 18, h - 20] } : { a: [10, 6, w - 20, h * 0.3], b: [10, h * 0.3 + 12, w - 20, h * 0.7 - 22] }; }
  function verse(S, dt, f) { var n = min(S.reste, max(1, Math.ceil(S.reste * dt * 1.4))); S.attend = (S.attend || 0) - dt; if (S.reste > 0 && S.attend <= 0) { S.reste -= n; while (n--) arrive(S.p, f()); S.attend = S.reste < 8 ? 0.12 : 0; } }

  var SCENES = {
    grains: {
      etat: function () { return { p: plaque(), reste: 0 }; },
      leviers: function (S, L) { [1, 100, 5000].forEach(function (n) { L.bouton(n === 1 ? 'Un électron' : '+ ' + nombre(n), function () { S.reste += n; L.bruit(n === 1 ? 'tac' : 'pluie'); }, n === 5000); }); },
      temps: function (S, dt) { verse(S, dt, function () { return Q.tire(function (x) { return Q.deuxFentes(x, 0); }); }); },
      dessine: function (c, w, h, S, t) { var z = deuxZones(w, h); appareil(c, z.a[0], z.a[1], z.a[2], z.a[3], { ecart: 15, fente: 5, t: t, vague: S.reste ? 1 : 0.25, k: C.bleu }); dessinePlaque(c, S.p, z.b[0], z.b[1], z.b[2], z.b[3], C.bleu); texte(c, chiffres(S.p.n), z.b[0] + z.b[2] - 14, z.b[1] + 18, 17, C.or, 'right'); },
      vu: function (S) { return S.p.n >= 1500; }
    },
    espion: {
      etat: function () { var S = { p: plaque(), reste: 2500, savoir: 0, haut: 0 }; return S; },
      leviers: function (S, L) { L.glisse('L’œil est ouvert', 0, 100, 0, function (v) { S.savoir = v / 100; S.p = plaque(); S.reste = 3500; S.haut = v >= 95; }, function (v) { return v + '\u00a0%'; }); },
      temps: function (S, dt) { verse(S, dt * 1.6, function () { return Q.tire(function (x) { return Q.deuxFentes(x, S.savoir); }); }); },
      dessine: function (c, w, h, S, t) { var z = deuxZones(w, h); appareil(c, z.a[0], z.a[1], z.a[2], z.a[3], { ecart: 15, fente: 5, t: t, vague: 1 - S.savoir * 0.8, k: C.bleu, oeil: S.savoir }); dessinePlaque(c, S.p, z.b[0], z.b[1], z.b[2], z.b[3], S.savoir > 0.94 ? C.rose : C.bleu); },
      vu: function (S) { return S.haut && S.p.n > 1800; }
    },
    lunettes: {
      etat: function () { return { mis: false, a: 0, g: 0 }; },
      leviers: function (S, L) { var g; L.interrupteur('Glisser le troisième verre', false, function (v) { S.mis = v; g.disabled = !v; L.bruit('pose'); }); g = L.glisse('Il est tourné de', 0, 90, 0, function (v) { S.a = v; }, function (v) { return v + '°'; }); g.disabled = true; },
      temps: function (S, dt) { S.g += ((S.mis ? 1 : 0) - S.g) * min(1, dt * 7); },
      dessine: function (c, w, h, S, t) {
        var angles = S.mis ? [0, S.a, 90] : [0, 90], lum = Q.lunettes(angles), y = h * 0.5, R = min(h * 0.3, w * 0.1), X = [w * 0.27, w * 0.49, w * 0.71], fin = w * 0.92, i, ap = [1, 0.5, S.mis ? Q.lunettes([0, S.a]) : 0.5, lum], xs = [w * 0.1, X[0], X[1], X[2], fin];
        for (i = 0; i < 4; i++) { c.globalAlpha = Math.pow(ap[i], 0.6) * 0.85; c.fillStyle = '#ffe9a8'; c.fillRect(xs[i], y - R * 0.34, xs[i + 1] - xs[i], R * 0.68); } c.globalAlpha = 1;
        halo(c, w * 0.1, y, R * 1.6, 'rgba(255,225,140,.95)'); rond(c, w * 0.1, y, R * 0.42, '#fff4cf'); c.globalAlpha = Math.pow(lum * 8, 0.8); halo(c, fin, y, R * 1.5, 'rgba(255,225,140,1)'); c.globalAlpha = 1; rect(c, fin - 5, y - R * 1.2, 10, R * 2.4, 5, C.trait);
        [[X[0], 0, 1, 0], [X[1], S.a, S.g, (1 - S.g) * -h * 0.7], [X[2], 90, 1, 0]].forEach(function (v, k) { if (v[2] < 0.02) return; c.save(); c.translate(v[0], y + v[3]); c.scale(0.62, 1); c.beginPath(); c.arc(0, 0, R * 1.1, 0, 7); c.fillStyle = 'rgba(52,64,122,.66)'; c.fill(); c.save(); c.clip(); c.rotate(v[1] * PI / 180); c.strokeStyle = k === 1 ? C.or : C.bleu; c.lineWidth = 2; for (var j = -9; j <= 9; j++) { c.beginPath(); c.moveTo(j * R * 0.16, -R * 1.2); c.lineTo(j * R * 0.16, R * 1.2); c.stroke(); } c.restore(); c.strokeStyle = k === 1 ? C.or : C.trait; c.lineWidth = 5; c.beginPath(); c.arc(0, 0, R * 1.1, 0, 7); c.stroke(); c.restore(); });
        texte(c, T('Il arrive {n} % de la lumière', { n: (lum * 100).toFixed(1).replace(/\.0$/, '').replace('.', ',') }), w / 2, h - 22, 19, lum > 0.1 ? C.or : C.clair, 'center', w - 20); S.lum = lum;
      },
      vu: function (S) { return S.mis && S.lum > 0.118; }
    },
    mur: {
      etat: function () { return { a: 0.5, n: 0, k: 0, vols: [], reste: 0, passe: 0, epais: 0 }; },
      leviers: function (S, L) { L.glisse('Épaisseur du mur', 3, 12, 5, function (v) { S.a = v / 10; S.n = S.k = S.reste = 0; S.vols = []; }, function (v) { return String(v / 10).replace('.', ',') + '\u00a0nm'; }); L.bouton('Lancer 1\u00a0000 électrons', function () { S.reste += 1000; L.bruit('pluie'); }, true); },
      temps: function (S, dt) { var n = min(S.reste, max(1, round(700 * dt))), i, o; if (S.reste > 0) { S.reste -= n; for (i = 0; i < n; i++) { o = Math.random() < Q.tunnel(S.a); S.n++; if (o) S.k++; if (o || S.vols.length < 60 && i % 4 === 0) S.vols.push({ o: o, t: 0, y: Math.random() }); } if (S.a >= 1 && S.n >= 1000) S.epais = 1; } S.vols.forEach(function (v) { v.t += dt * 1.5; }); S.vols = S.vols.filter(function (v) { return v.t < (v.o ? 2.6 : 2); }); },
      dessine: function (c, w, h, S, t) {
        var m = w * 0.5, e = S.a * w * 0.11, H = h - 74, x, p = [], y0 = 16 + H * 0.5, K = 5.123 * S.a, am;
        for (x = 8; x < w - 8; x += 3) { if (x < m - e / 2) am = H * 0.24; else if (x < m + e / 2) am = H * 0.24 * Math.exp(-K * (x - m + e / 2) / e); else am = H * 0.24 * Math.exp(-K); p.push([x, y0 + am * Math.sin(x * 0.09 - t * 5)]); }
        c.globalAlpha = 0.45; ligne(c, p, C.bleu, 3); c.globalAlpha = 1; rect(c, m - e / 2, 12, e, H + 8, 6, 'rgba(194,112,74,.86)', '#e89a70'); for (x = 0; x < 9; x++) ligne(c, [[m - e / 2 + 2, 12 + (H + 8) * (x + 0.5) / 9], [m + e / 2 - 2, 12 + (H + 8) * (x + 0.5) / 9]], 'rgba(90,40,24,.55)', 2);
        S.vols.forEach(function (v) { var y = 24 + v.y * (H - 16), X = v.o ? v.t < 1 ? 20 + (m - e / 2 - 20) * v.t : m + e / 2 + (w - m) * (v.t - 1) / 1.6 : v.t < 1 ? 20 + (m - e / 2 - 26) * v.t : m - e / 2 - 6 - (m - 30) * (v.t - 1); rond(c, X, y, v.o && v.t > 1 ? 6 : 4, v.o && v.t > 1 ? C.or : C.bleu); });
        texte(c, T('Lancés : {n}', { n: nombre(S.n) }), w * 0.25, h - 26, 19, C.clair, 'center', w * 0.45); texte(c, T('Passés : {n}', { n: nombre(S.k) }), w * 0.76, h - 26, 22, C.or, 'center', w * 0.45);
      },
      vu: function (S) { return S.epais && !S.reste; }
    },
    souffle: {
      etat: function () { return { plein: true, c: { tombe: 0, claire: 0, grave: 0 }, reste: 0, n: 0, flash: null, f: 0 }; },
      leviers: function (S, L) { S.L = L; L.bouton('Un grain de lumière', function () { S.reste += 1; }); L.bouton('+ 100', function () { S.reste += 100; }, true); L.interrupteur('Il y a un soufflé', true, function (v) { S.plein = v; S.c = { tombe: 0, claire: 0, grave: 0 }; S.n = S.reste = 0; }); },
      temps: function (S, dt) { S.f = max(0, S.f - dt * 1.6); S.att = (S.att || 0) - dt; if (S.reste && S.att <= 0) { S.att = S.reste > 5 ? 0.02 : 0.5; S.reste--; var r = Q.souffle(S.plein); S.c[r]++; S.n++; S.flash = r; S.f = 1; if (S.reste < 3) S.L.bruit(r); if (S.plein && S.n >= 100) S.assez = 1; } },
      dessine: function (c, w, h, S, t) {
        var g = min(w * 0.3, (h - 60) * 0.34), x0 = w * 0.5 - g * 1.05, x1 = w * 0.5 + g * 0.75, y1 = h * 0.2, y0 = min(h * 0.72, y1 + g * 1.5), k = 'rgba(255,225,140,.75)', q = S.flash;
        ligne(c, [[max(18, x0 - g * 0.7), y0], [x0, y0]], k, 5); ligne(c, [[x0, y0], [x1, y0], [x1, y1]], k, 3); ligne(c, [[x0, y0], [x0, y1], [x1, y1]], k, 3); ligne(c, [[x1, y1], [x1 + g * 0.55, y1]], k, 3); c.globalAlpha = S.plein ? 0.75 : 0.18; ligne(c, [[x1, y1], [x1, max(14, y1 - g * 0.42)]], k, 3); c.globalAlpha = 1;
        [[x0, y0, 1], [x1, y1, 1], [x0, y1, 0], [x1, y0, 0]].forEach(function (m) { ligne(c, [[m[0] - 13, m[1] + 13], [m[0] + 13, m[1] - 13]], m[2] ? C.bleu : C.clair, m[2] ? 4 : 7); }); rond(c, max(18, x0 - g * 0.7), y0, 11, '#fff4cf');
        var bx = (x0 + x1) / 2, by = y0, s = min(46, g * 0.42), bas = q === 'tombe' && S.f > 0.05; rect(c, bx - s, by - s, 2 * s, 2 * s, 10, 'rgba(18,24,52,.93)', C.trait);
        if (S.plein) { var u = bas ? 0.25 : 1; c.fillStyle = '#f3c479'; c.beginPath(); c.ellipse(bx, by + s * 0.16, s * 0.6, s * 0.62 * u, 0, PI, 0); c.fill(); rect(c, bx - s * 0.56, by + s * 0.14, s * 1.12, s * 0.54, 5, C.clair); for (var i = -2; i < 3; i++) ligne(c, [[bx + i * s * 0.2, by + s * 0.24], [bx + i * s * 0.2, by + s * 0.6]], '#c9b98f', 2); } else texte(c, T('vide'), bx, by, 15, C.gris);
        cloche(c, x1 + g * 0.55 + 20, y1, 17, q === 'claire' ? S.f : 0, C.bleu); cloche(c, x1, max(26, y1 - g * 0.42 - 8), 17, q === 'grave' ? S.f : 0, C.rose);
        var l = [['tombe', 'Retombé', C.or], ['claire', 'Cloche claire', C.bleu], ['grave', 'Cloche grave', C.rose]]; l.forEach(function (a, i) { texte(c, T(a[1]), w * (i + 0.5) / 3, h - 40, 15, a[2], 'center', w / 3 - 8); texte(c, chiffres(S.c[a[0]]), w * (i + 0.5) / 3, h - 17, 21, C.clair); });
      },
      vu: function (S) { return S.assez && !S.reste; }
    },
    serveurs: {
      etat: function () { return { a: [0, 0], b: [0, 0], q: false, n: 0, k: 0, reste: 0, f: 0, x: 0, y: 0 }; },
      leviers: function (S, L) {
        var g = document.createElement('div'); g.className = 'plan'; ['a', 'b'].forEach(function (qui, i) { [0, 1].forEach(function (d) { var b = document.createElement('button'); b.type = 'button'; b.className = 'reponse'; var dire = function () { b.innerHTML = '<small></small><b></b>'; b.firstChild.textContent = [['Gauche, si « salé »', 'Gauche, si « sucré »'], ['Droite, si « salé »', 'Droite, si « sucré »']][i][d]; b.lastChild.textContent = S[qui][d] ? 'Thé' : 'Café'; b.classList.toggle('the', !!S[qui][d]); }; b.onclick = function () { S[qui][d] = 1 - S[qui][d]; dire(); S.n = S.k = S.reste = 0; L.bruit('pose'); }; dire(); g.appendChild(b); }); }); L.boite.appendChild(g);
        L.interrupteur('La paire de jumelles', false, function (v) { S.q = v; g.classList.toggle('eteint', v); S.n = S.k = S.reste = 0; }); L.bouton('1\u00a0000 services', function () { S.reste += 1000; L.bruit('pluie'); }, true);
      },
      temps: function (S, dt) { var n = min(S.reste, max(1, round(900 * dt))); if (S.reste > 0) { S.reste -= n; while (n--) { S.x = Math.random() < 0.5 ? 1 : 0; S.y = Math.random() < 0.5 ? 1 : 0; S.ok = S.q ? Math.random() < Q.JUMELLES : (S.a[S.x] !== S.b[S.y]) === !!(S.x && S.y); S.n++; if (S.ok) S.k++; } if (S.q && S.n >= 1000) S.fait = 1; } },
      dessine: function (c, w, h, S, t) {
        var y = h * 0.34, e = min(h * 0.24, w * 0.13), X = [w * 0.2, w * 0.8]; rect(c, w / 2 - 5, 10, 10, h * 0.62, 4, C.gris);
        X.forEach(function (x, i) { rect(c, x - e * 0.85, y + e * 0.55, e * 1.7, e * 1.05, 14, i ? '#7a4fb0' : '#2f7fb5'); rect(c, x - e * 0.32, y + e * 0.62, e * 0.64, e * 0.98, 5, C.clair); rond(c, x, y, e * 0.62, i ? '#e8b48c' : '#a9714b'); c.beginPath(); c.arc(x, y - e * 0.12, e * 0.64, PI, 0); c.fillStyle = i ? '#3a2130' : '#1d1712'; c.fill(); rond(c, x - e * 0.2, y + e * 0.08, 3.4, '#1a1530'); rond(c, x + e * 0.2, y + e * 0.08, 3.4, '#1a1530'); c.beginPath(); c.arc(x, y + e * 0.22, e * 0.18, 0.3, PI - 0.3); c.strokeStyle = '#1a1530'; c.lineWidth = 2; c.stroke(); if (S.q) { halo(c, x, y + e * 1.05, 26, 'rgba(255,143,177,.95)'); rond(c, x, y + e * 1.05, 6, '#fff'); } });
        if (S.q) { var p = [], i; for (i = 0; i <= 40; i++) p.push([X[0] + (X[1] - X[0]) * i / 40, y + e * 1.05 + Math.sin(i * 0.9 + t * 4) * 5]); c.globalAlpha = 0.5; ligne(c, p, C.rose, 2); c.globalAlpha = 1; }
        var L = w - 40, z = S.n ? S.k / S.n : 0, Y = h - 52; rect(c, 20, Y, L, 22, 11, '#0a0e20', '#34407a'); if (z) rect(c, 20, Y, L * z, 22, 11, z > 0.78 ? C.rose : C.bleu); ligne(c, [[20 + L * 0.75, Y - 7], [20 + L * 0.75, Y + 29]], C.or, 3);
        texte(c, S.n ? T('{n} % de services réussis', { n: round(z * 100) }) : T('Le trait doré : 75 %'), w / 2, h - 14, 18, C.clair, 'center', w - 20);
      },
      vu: function (S) { return S.fait && !S.reste; }
    },
    secret: {
      etat: function () { return { espion: false, l: [], n: 0, ko: 0, reste: 0, avec: 0 }; },
      leviers: function (S, L) { L.interrupteur('L’espion écoute', false, function (v) { S.espion = v; S.l = []; S.n = S.ko = S.avec = S.reste = 0; }); L.bouton('Envoyer 40 signes', function () { if (S.reste) return; S.l = []; S.reste = 40; L.bruit('pluie'); }, true); },
      temps: function (S, dt) { S.att = (S.att || 0) - dt; if (S.reste && S.att <= 0) { S.att = 0.02; S.reste--; var ok = Q.signe(S.espion); S.l.push({ ok: ok, d: Math.floor(Math.random() * 4) }); S.n++; if (!ok) S.ko++; if (S.espion) S.avec++; } },
      dessine: function (c, w, h, S, t) {
        var col = w > h ? 10 : 8, lig = 40 / col, H = h - 66, p = min((w - 24) / col, (H - 14) / lig), x0 = (w - p * col) / 2, y0 = 10 + (H - p * lig) / 2, i, r = p * 0.4;
        for (i = 0; i < 40; i++) { var x = x0 + (i % col + 0.5) * p, y = y0 + (Math.floor(i / col) + 0.5) * p, s = S.l[i]; rond(c, x, y, r, s ? s.ok ? '#1f5a4a' : '#8e2f4a' : '#1b2347'); if (!s) continue; c.save(); c.translate(x, y); c.rotate(s.d * PI / 4); ligne(c, [[0, r * 0.62], [0, -r * 0.62]], s.ok ? C.vert : C.rose, 3.5); ligne(c, [[-r * 0.3, -r * 0.3], [0, -r * 0.62], [r * 0.3, -r * 0.3]], s.ok ? C.vert : C.rose, 3.5); c.restore(); }
        texte(c, S.n ? T('Abîmés : {n} sur {m}', { n: nombre(S.ko), m: nombre(S.n) }) : T('Chaque rond : un signe comparé'), w / 2, h - 40, 19, S.ko ? C.rose : C.clair, 'center', w - 20); if (S.n) texte(c, T(S.ko ? 'Quelqu’un a écouté !' : 'Personne n’a écouté.'), w / 2, h - 16, 16, C.or, 'center', w - 20);
      },
      vu: function (S) { return S.avec >= 80 && !S.reste; }
    },
    fente: {
      etat: function () { return { a: 10, p: plaque(), reste: 1500, serre: 0 }; },
      leviers: function (S, L) { L.glisse('Largeur de la fente', 1, 10, 10, function (v) { S.a = v; S.p = plaque(); S.reste = 2500; S.serre = v <= 2; }, function (v) { return v * 10 + '\u00a0%'; }); },
      temps: function (S, dt) { verse(S, dt * 1.6, function () { return Q.tire(function (x) { return Q.uneFente(x, S.a); }); }); },
      dessine: function (c, w, h, S, t) { var z = deuxZones(w, h); appareil(c, z.a[0], z.a[1], z.a[2], z.a[3], { ecart: 0, fente: 2 + S.a * 2, t: t, vague: 1, k: C.or }); dessinePlaque(c, S.p, z.b[0], z.b[1], z.b[2], z.b[3], C.or); },
      vu: function (S) { return S.serre && S.p.n > 1200; }
    }
  };
  function cloche(c, x, y, r, f, k) { c.save(); c.translate(x, y); c.rotate(Math.sin(f * 24) * f * 0.4); if (f > 0) halo(c, 0, 0, r * 2.6 * f + 1, k); c.beginPath(); c.moveTo(-r, r * 0.7); c.quadraticCurveTo(-r * 0.7, r * 0.4, -r * 0.66, -r * 0.2); c.quadraticCurveTo(-r * 0.5, -r, 0, -r); c.quadraticCurveTo(r * 0.5, -r, r * 0.66, -r * 0.2); c.quadraticCurveTo(r * 0.7, r * 0.4, r, r * 0.7); c.closePath(); c.fillStyle = k; c.fill(); rond(c, 0, r * 0.86, r * 0.22, C.clair); c.restore(); }
  window.SCENES = SCENES; window.SCENES_OUTILS = { nombre: nombre };
})();
