/* The eight tricks of the cabaret: what each one draws and the levers it offers. Words: plats.js. The engine is the one of the quantum café (../jeu-quantique/jeu.js).
 * A scene: { etat() → S ; leviers(S, L) ; temps(S, dt) ; dessine(c, w, h, S, t) ; vu(S) → true once the thing to see has been seen }
 * The averages of the studies are in ETUDES (checked against the words by outils/verifier.js) ; the dots around them are drawn at random. */
(function () {
  'use strict';
  var PI = Math.PI, min = Math.min, max = Math.max, round = Math.round, floor = Math.floor, F = '"Baloo 2", system-ui, sans-serif';
  var C = { trait: '#d9a3c4', clair: '#fdf3dc', or: '#ffc94d', rouge: '#ff7d6b', vert: '#7be0a3', bleu: '#8fd8ff', encre: '#2a0d22', gris: '#8d6a80' };
  var ETUDES = { ancre: [10, 65, 25, 45], groupe: 33, case: [42, 82], leurre: [[60, 0, 40], [34, 5, 61]] };
  function T(t) { return window.Langues && Langues.t ? Langues.t(t) : t; }
  function rond(c, x, y, r, k) { c.beginPath(); c.arc(x, y, max(0, r), 0, 7); c.fillStyle = k; c.fill(); }
  function rect(c, x, y, w, h, r, k, b) { c.beginPath(); if (c.roundRect) c.roundRect(x, y, w, h, r); else c.rect(x, y, w, h); if (k) { c.fillStyle = k; c.fill(); } if (b) { c.strokeStyle = b; c.lineWidth = 3; c.stroke(); } }
  function forme(c, p, k) { c.beginPath(); p.forEach(function (q, i) { c[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); c.closePath(); c.fillStyle = k; c.fill(); }
  function ligne(c, p, k, e) { c.beginPath(); p.forEach(function (q, i) { c[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); c.strokeStyle = k; c.lineWidth = e || 3; c.lineCap = c.lineJoin = 'round'; c.stroke(); }
  function texte(c, t, x, y, n, k, a, large) { t = T(t); c.fillStyle = k || C.clair; c.textAlign = a || 'center'; c.textBaseline = 'middle'; c.font = '700 ' + n + 'px ' + F; while (large && n > 11 && c.measureText(t).width > large) { n--; c.font = '700 ' + n + 'px ' + F; } c.fillText(t, x, y); }
  function vers(a, b, dt, v) { var x = a + (b - a) * min(1, dt * (v || 6)); return Math.abs(b - x) < 0.001 ? b : x; }
  function gros(w, h) { return max(18, min(36, min(w, h) * 0.066)); }
  var PEAU = ['#f2c9a5', '#c98a5e', '#8a5636', '#e8b48c'], HABIT = ['#2f7fb5', '#1f8178', '#d9843b', '#5b5fb8'], CHEVEU = ['#3a2130', '#1d1712', '#7a4a26', '#b98a3e'];
  /* someone seen from the front; k: clothes, bouche: 1 smiles, 0 flat, -1 sad */
  function gens(c, x, y, r, i, k, bouche) {
    rect(c, x - r * 0.9, y + r * 0.1, r * 1.8, r * 1.15, r * 0.45, k || HABIT[i % 4]); rect(c, x - r * 0.52, y - r, r * 1.04, r * 1.2, r * 0.42, PEAU[(i * 3 + 1) % 4]); c.save(); c.beginPath(); c.rect(x - r, y - r * 1.3, r * 2, r * 0.72); c.clip(); rect(c, x - r * 0.6, y - r * 1.12, r * 1.2, r * 1.2, r * 0.45, CHEVEU[(i * 7) % 4]); c.restore();
    if (r < 7) return; rond(c, x - r * 0.21, y - r * 0.32, r * 0.075, '#1a1020'); rond(c, x + r * 0.21, y - r * 0.32, r * 0.075, '#1a1020'); c.strokeStyle = '#1a1020'; c.lineWidth = max(1.2, r * 0.06); c.beginPath(); if (!bouche) { c.moveTo(x - r * 0.15, y - r * 0.02); c.lineTo(x + r * 0.15, y - r * 0.02); } else if (bouche > 0) c.arc(x, y - r * 0.14, r * 0.18, 0.25, PI - 0.25); else c.arc(x, y + r * 0.08, r * 0.17, PI * 1.15, PI * 1.85); c.stroke();
  }
  /* a crowd of 100 in a box; f(i) → colour of the clothes */
  function foule(c, X, Y, W, H, f, bouche) { var col = W > H * 3.2 ? 25 : W > H * 1.5 ? 20 : W > H * 0.75 ? 10 : 10, lig = 100 / col, k = min(W / col, H / lig / 1.16), i; for (i = 0; i < 100; i++) gens(c, X + W / 2 + (i % col - (col - 1) / 2) * k, Y + H / 2 + (floor(i / col) - (lig - 1) / 2) * k * 1.16, k * 0.42, i, f(i), bouche ? bouche(i) : 1); }
  function bulle(c, x, y, W, H, t, n, k) { rect(c, x - W / 2, y - H / 2, W, H, min(14, H * 0.3), k || C.clair); forme(c, [[x - 8, y + H / 2 - 2], [x + 8, y + H / 2 - 2], [x, y + H / 2 + 11]], k || C.clair); texte(c, t, x, y + 1, n, C.encre, 'center', W - 12); }
  function melange() { var l = [], i, j, x; for (i = 0; i < 100; i++) l.push(i); for (i = 99; i > 0; i--) { j = floor(Math.random() * (i + 1)); x = l[i]; l[i] = l[j]; l[j] = x; } return l; }      // rank of each person: the first n of the ranking say yes
  function gauss() { return (Math.random() + Math.random() + Math.random() + Math.random() - 2) * 1.7; }
  function scene2(c, w, h) { var i; c.fillStyle = '#6d3a2a'; c.fillRect(0, h * 0.86, w, h); for (i = 0; i < 12; i++) ligne(c, [[w * i / 11, h * 0.86], [w * (i / 11 * 1.5 - 0.25), h]], '#55291d', 2); [0, 1].forEach(function (d) { var L = w * 0.07; c.save(); if (d) { c.translate(w, 0); c.scale(-1, 1); } for (i = 0; i < 3; i++) rect(c, i * L / 3 - 2, -10, L / 3 + 2, h * 0.88 + 10, 5, i % 2 ? '#a8243b' : '#c4304a'); c.restore(); }); }

  window.SCENES = {
    ancre: {
      etat: function () { return { t: -1, l: [[], []] }; },
      leviers: function (S, L) { L.bouton('Lancer la roue', function () { S.t = 0; S.l = [0, 1].map(function (s) { var l = [], i, m; for (i = 0; i < 50; i++) l.push(ETUDES.ancre[2 + s] + gauss() * 11); m = l.reduce(function (a, b) { return a + b; }, 0) / 50 - ETUDES.ancre[2 + s]; return l.map(function (v) { return max(1, min(92, v - m)); }); }); L.bruit('pluie'); }, true); },
      temps: function (S, dt) { if (S.t >= 0) S.t += dt; },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), H = h / 2; [0, 1].forEach(function (s) {
          var y0 = s * H, k = s ? C.or : C.bleu, R = min(H * 0.3, w * 0.13), cx = R + 20, cy = y0 + H * 0.5, fini = S.t > 1.6, a = S.t < 0 ? 0 : fini ? 0 : Math.pow(1.6 - S.t, 2) * 9, i, X = cx + R + 34, L = w - X - 22, by = y0 + H * 0.76, tas = {}; rect(c, 6, y0 + 6, w - 12, H - 12, 18, s ? '#4a2136' : '#3d2350');
          for (i = 0; i < 12; i++) { c.beginPath(); c.moveTo(cx, cy); c.arc(cx, cy, R, a + i * PI / 6 - PI / 2 - PI / 12, a + (i + 1) * PI / 6 - PI / 2 - PI / 12); c.closePath(); c.fillStyle = i ? (i % 2 ? '#c4304a' : '#fdf3dc') : k; c.fill(); } rond(c, cx, cy, R * 0.62, C.encre); texte(c, fini ? String(ETUDES.ancre[s]) : '?', cx, cy + 2, R * 0.7, k); forme(c, [[cx - 9, cy - R - 10], [cx + 9, cy - R - 10], [cx, cy - R + 8]], C.or);
          ligne(c, [[X, by], [X + L, by]], C.trait, 3); [0, 25, 50, 75, 100].forEach(function (v) { ligne(c, [[X + L * v / 100, by], [X + L * v / 100, by + 6]], C.trait, 2); texte(c, String(v), X + L * v / 100, by + g * 0.75, g * 0.55, C.trait); });
          var pt = max(3.5, min(8, L / 70)), n = fini ? min(50, floor((S.t - 1.6) * 28)) : 0; for (i = 0; i < n; i++) { var b = round(S.l[s][i] / 100 * L / (pt * 2)), q = tas[b] = (tas[b] || 0) + 1; rond(c, X + b * pt * 2, by - 3 - (q - 0.5) * pt * 2, pt * 0.9, k); }
          if (n >= 50) { var mx = X + L * ETUDES.ancre[2 + s] / 100; ligne(c, [[mx, by], [mx, y0 + H * 0.3]], C.clair, 3); texte(c, 'En moyenne : ' + ETUDES.ancre[2 + s], min(w - 80, max(X + 60, mx)), y0 + H * 0.2, g * 0.95, C.clair, 'center', L); }
        });
      },
      vu: function (S) { return S.t > 4; }
    },

    leurre: {
      etat: function () { return { m: false, v: 0, q: melange() }; },
      leviers: function (S, L) { L.interrupteur('Le pop-corn moyen est en vente', false, function (v) { S.m = v; L.bruit('pose'); }); },
      temps: function (S, dt) { S.v = vers(S.v, S.m ? 1 : 0, dt, 4); },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), E = ETUDES.leurre, sol = h * 0.6, U = min(w * 0.23, h * 0.3), l = [[0.17, 0.62, '3\u00a0€', 'Petit'], [0.5, 0.95, '6\u00a0€\u00a050', 'Moyen'], [0.83, 1.22, '7\u00a0€', 'Grand']], n = [0, 1, 2].map(function (i) { return round(E[0][i] + (E[1][i] - E[0][i]) * S.v); });
        rect(c, 10, sol, w - 20, h * 0.06, 6, '#8a4a2a'); rect(c, 18, sol + h * 0.06, w - 36, h * 0.035, 3, '#6d3a2a');
        l.forEach(function (q, i) { var x = w * q[0], H = U * q[1], W = U * (0.36 + q[1] * 0.28), j; c.globalAlpha = i === 1 ? S.v : 1; if (c.globalAlpha < 0.02) { c.globalAlpha = 1; return; } for (j = 0; j < 9; j++) rond(c, x - W * 0.46 + j * W * 0.115, sol - H - (j % 3) * W * 0.06 - W * 0.02, W * 0.13, j % 2 ? '#fff3c9' : '#ffe08a'); c.save(); c.beginPath(); c.moveTo(x - W / 2, sol - H); c.lineTo(x + W / 2, sol - H); c.lineTo(x + W * 0.38, sol); c.lineTo(x - W * 0.38, sol); c.closePath(); c.clip(); for (j = 0; j < 7; j++) { c.fillStyle = j % 2 ? '#fff' : '#d8433a'; c.fillRect(x - W / 2 + j * W / 7, sol - H, W / 7 + 1, H); } c.restore(); rect(c, x - W * 0.36, sol - H * 0.62, W * 0.72, max(26, g * 1.15), 8, C.or); texte(c, q[2], x, sol - H * 0.62 + max(26, g * 1.15) / 2 + 1, g * 0.8, C.encre, 'center', W * 0.68);
          var y = sol + h * 0.135, k = min(w * 0.028, h * 0.027), p; for (p = 0; p < n[i]; p++) gens(c, x + (p % 10 - 4.5) * k, y + floor(p / 10) * k * 1.15, k * 0.42, p + i * 3); texte(c, n[i] + ' sur 100', x, h - g * 0.7, g * 0.78, i === 2 ? C.or : C.clair, 'center', w * 0.3); c.globalAlpha = 1; });
        texte(c, 'Qui achète quoi ? (foule inventée)', w / 2, g * 0.95, g * 0.78, C.clair, 'center', w - 24);
      },
      vu: function (S) { return S.m && S.v > 0.98; }
    },

    film: {
      etat: function () { return { m: 20, v: 20 }; },
      leviers: function (S, L) { L.glisse('Tu restes jusqu’à la minute', 20, 120, 20, function (v) { S.m = v; }, function (v) { return String(v); }); },
      temps: function (S, dt) { S.v = vers(S.v, S.m, dt); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), eh = h * 0.42, ew = min(w * 0.86, eh * 1.9), ex = (w - ew) / 2, ey = 10, cx = w / 2, r = eh * 0.23, cy = ey + eh * 0.56, i, m = round(S.v), perdu = m - 20;
        scene2(c, w, h); rect(c, ex, ey, ew, eh, 10, '#cfe3ee', '#fdf3dc'); c.fillStyle = '#9fc4a4'; c.fillRect(ex + 2, ey + eh * 0.82, ew - 4, eh * 0.16);
        forme(c, [[cx - r * 0.6, cy - r * 0.6], [cx + r * 0.6, cy - r * 0.6], [cx + r * 1.5, cy + r * 1.25], [cx - r * 1.5, cy + r * 1.25]], '#c4304a'); c.save(); c.translate(cx, cy); c.rotate(Math.sin(t * 0.7) * 0.05); c.beginPath(); c.ellipse(0, 0, r * 0.86, r * 1.16, 0.12, 0, 7); c.fillStyle = '#c79a5b'; c.fill(); [[-0.4, -0.7], [0.45, 0.6], [-0.35, 0.75], [0.5, -0.55]].forEach(function (q) { c.beginPath(); c.ellipse(q[0] * r, q[1] * r, r * 0.09, r * 0.06, 0.4, 0, 7); c.fillStyle = '#9c723a'; c.fill(); }); rond(c, -r * 0.26, -r * 0.12, r * 0.08, C.encre); rond(c, r * 0.26, -r * 0.12, r * 0.08, C.encre); c.beginPath(); c.arc(0, r * 0.5, r * 0.22, PI * 1.15, PI * 1.85); c.strokeStyle = C.encre; c.lineWidth = 3; c.stroke(); var la = (t * 0.6) % 1; rond(c, r * 0.3, r * (0.02 + la * 0.5), r * 0.07 * (1 - la * 0.5), '#4fa3d8'); c.restore();
        texte(c, m < 45 ? '« … »' : m < 80 ? '« Je suis… »' : m < 118 ? '« Je suis une… »' : '« Je suis une patate. »', cx, ey + eh * 0.13, g * 0.72, C.encre, 'center', ew - 30);
        var sy = h * 0.6, k = min(w * 0.09, h * 0.075); for (i = -2; i < 3; i++) { var x = cx + i * k * 2.05; rect(c, x - k * 0.95, sy - k * 0.35, k * 1.9, k * 1.9, k * 0.4, '#8c1f35'); if (i === 0) { gens(c, x, sy, k * 0.95, 1, HABIT[0], m > 100 ? -1 : 0); if (m > 60) { c.globalAlpha = 0.9; texte(c, 'Zzz', x + k * 1.5, sy - k * (1 + 0.1 * Math.sin(t * 2)), g * 0.7, C.bleu); c.globalAlpha = 1; } } }
        var L = w * 0.86, X = (w - L) / 2, yb = h - g * 2.35; rect(c, X - 8, yb - g * 0.72, L + 16, g * 2.75, 12, 'rgba(42,13,34,.88)'); texte(c, 'Billet : 12\u00a0€, déjà partis', X + 4, yb, g * 0.76, C.clair, 'left', L - 8); texte(c, 'Soirée perdue : ' + perdu + ' minutes de plus', X + 4, yb + g * 1.05, g * 0.76, perdu ? C.rouge : C.vert, 'left', L - 8); if (perdu) rect(c, X, yb + g * 1.62, L * perdu / 100, 7, 3, C.rouge);
      },
      vu: function (S) { return S.m >= 110 && S.v > 109; }
    },

    regle: {
      etat: function () { return { n: [2, 4, 6], l: [[2, 4, 6, true]], oui: 0, non: 0, vif: 0 }; },
      leviers: function (S, L) {
        var g = document.createElement('div'); g.className = 'trio'; [0, 1, 2].forEach(function (i) { var d = document.createElement('div'), p = document.createElement('button'), b = document.createElement('b'), m = document.createElement('button'); p.type = m.type = 'button'; p.textContent = '+'; m.textContent = '−'; b.textContent = S.n[i]; [[p, 1], [m, -1]].forEach(function (q) { q[0].onclick = function () { S.n[i] = max(-20, min(99, S.n[i] + q[1])); b.textContent = S.n[i]; L.bruit('tac'); }; }); d.append(p, b, m); g.appendChild(d); }); L.boite.appendChild(g);
        L.bouton('Demander au renard', function () { var n = S.n, ok = n[0] < n[1] && n[1] < n[2]; S.l.push([n[0], n[1], n[2], ok]); S[ok ? 'oui' : 'non']++; S.vif = 1; L.bruit(ok ? 'claire' : 'ploc'); }, true);
      },
      temps: function (S, dt) { S.vif = max(0, S.vif - dt * 2.5); },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), M = min(w - 40, 460), X = (w - M) / 2, l = h * 0.115, n = min(S.l.length, floor((h - g * 4) / l)), i; scene2(c, w, h); rect(c, X - 10, 8, M + 20, h - 24, 16, '#1f4a3d', '#c98f55'); texte(c, 'Quelle est la règle ?', w / 2, g * 1.35, g * 0.95, C.or, 'center', M);
        for (i = 0; i < n; i++) { var q = S.l[S.l.length - n + i], y = g * 2.7 + (i + 0.5) * l, neuf = i === n - 1 ? 1 + S.vif * 0.15 : 1; [0, 1, 2].forEach(function (j) { texte(c, String(q[j]), X + M * (0.14 + j * 0.2), y, l * 0.55 * neuf, C.clair, 'center', M * 0.18); }); texte(c, q[3] ? 'Oui' : 'Non', X + M * 0.82, y, l * 0.5 * neuf, q[3] ? C.vert : C.rouge, 'center', M * 0.3); if (i) ligne(c, [[X + 14, y - l / 2], [X + M - 14, y - l / 2]], 'rgba(253,243,220,.14)', 2); }
        if (S.oui > 1 && !S.non) texte(c, 'Que des oui ? Cherche plutôt un non.', w / 2, h - g * 1.5, g * 0.78, C.or, 'center', M - 10);
      },
      vu: function (S) { return S.oui > 0 && S.non > 0; }
    },

    groupe: {
      etat: function () { return { t: -1, q: melange() }; },
      leviers: function (S, L) { L.bouton('Écouter les autres', function () { S.t = 0; S.q = melange(); L.bruit('tac'); }, true); },
      temps: function (S, dt) { if (S.t >= 0) S.t += dt; },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), H = h * 0.27, y = h * 0.045, e = max(6, w * 0.013), n = S.t < 0 ? 0 : min(5, floor(S.t / 0.5) + 1), f = S.t < 3 ? 0 : min(100, floor((S.t - 3) * 60)), i; [[0.17, 0.72, ''], [0.45, 0.5, 'A'], [0.64, 0.92, 'B'], [0.83, 0.72, 'C']].forEach(function (q, k) { if (k < 2) rect(c, k ? w * 0.36 : w * 0.06, y, k ? w * 0.57 : w * 0.22, H * 1.18, 12, C.clair); ligne(c, [[w * q[0], y + H * 0.98], [w * q[0], y + H * (0.98 - q[1] * 0.9)]], C.encre, e); if (q[2]) texte(c, q[2], w * q[0] + e + g * 0.55, y + H * 0.94, g * 0.72, '#a8243b'); });
        var py = h * 0.545, k = min(w / 14.5, h * 0.062); for (i = 0; i < 6; i++) { var x = w * (i + 0.5) / 6; gens(c, x, py, k, i, i === 5 ? C.or : null, i === 5 ? (n === 5 ? -1 : 0) : 0); if (i < n) bulle(c, x, py - k * 2.05, k * 1.7, k * 1.35, 'B', k * 1.05); if (i === 5) bulle(c, x, py - k * 2.05, k * 1.7, k * 1.35, n === 5 ? 'C…' : '?', k * 1.05, C.or); } rect(c, 14, py + k * 0.95, w - 28, k * 0.75, 6, '#8a4a2a'); texte(c, 'Toi', w * 5.5 / 6, py + k * 1.35, k * 0.62, C.clair);
        var Y = h * 0.68; texte(c, S.t < 3 ? 'Et 100 personnes à ta place ?' : S.q.slice(0, f).filter(function (r) { return r < ETUDES.groupe; }).length + ' sur 100 répondent B', w / 2, Y, g * 0.85, C.or, 'center', w - 24); foule(c, 10, Y + g * 0.7, w - 20, h - Y - g, function (i) { return i < f ? (S.q[i] < ETUDES.groupe ? C.rouge : C.vert) : C.gris; }, function (i) { return i < f ? (S.q[i] < ETUDES.groupe ? -1 : 1) : 0; });
      },
      vu: function (S) { return S.t > 5; }
    },

    piece: {
      etat: function () { return { g: 10, l: [0], reste: 0, pile: true, fait: false }; },
      leviers: function (S, L) { L.glisse('Si c’est pile, tu gagnes', 10, 50, 10, function (v) { S.g = v; S.l = [0]; S.reste = 0; }, function (v) { return v + '\u00a0€'; }); L.bouton('Lancer 100 fois', function () { S.l = [0]; S.reste = 100; L.bruit('pluie'); }, true); },
      temps: function (S, dt) { var n = min(S.reste, max(1, round(dt * 45))); while (S.reste && n--) { S.pile = Math.random() < 0.5; S.l.push(S.l[S.l.length - 1] + (S.pile ? S.g : -10)); S.reste--; if (!S.reste) S.fait = true; } },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), R = min(w * 0.13, h * 0.12), cy = R + 18, tour = S.reste ? Math.abs(Math.cos(t * 17)) : 1; scene2(c, w, h); c.save(); c.translate(w / 2, cy); c.scale(1, max(0.08, tour)); rond(c, 0, 0, R, '#c98a1c'); rond(c, 0, 0, R * 0.88, C.or); texte(c, S.pile ? '+' + S.g : '−10', 0, 3, R * 0.8, C.encre); c.restore();
        var y0 = cy + R + g * 2.1, H = h - y0 - g * 2.2, X = w * 0.1, L = w * 0.8, a = min.apply(null, S.l.concat(-100)), b = max.apply(null, S.l.concat(100)), Y = function (v) { return y0 + H * (1 - (v - a) / (b - a)); }; rect(c, X - 12, y0 - 10, L + 24, H + 20, 14, '#2a0d22'); ligne(c, [[X, Y(0)], [X + L, Y(0)]], C.gris, 2); texte(c, '0', X + 4, Y(0) - g * 0.45, g * 0.55, C.trait, 'left'); var fin = S.l[S.l.length - 1]; ligne(c, S.l.map(function (v, i) { return [X + L * i / 100, Y(v)]; }), fin < 0 ? C.rouge : C.vert, 3.5);
        texte(c, 'En moyenne : ' + (S.g === 10 ? '0' : '+ ' + String((S.g - 10) / 2).replace('.', ',')) + '\u00a0€ par lancer', w / 2, y0 - g * 1.05, g * 0.9, C.or, 'center', w - 24); texte(c, 'Après ' + (S.l.length - 1) + ' lancers : ' + (fin < 0 ? '− ' : '+ ') + Math.abs(fin) + '\u00a0€', w / 2, h - g * 0.95, g * 0.9, C.clair, 'center', w - 24);
      },
      vu: function (S) { return S.fait && !S.reste; }
    },

    perroquet: {
      etat: function () { return { n: 0, v: 0.12, bec: 0 }; },
      leviers: function (S, L) { L.bouton('Répète !', function () { S.n++; S.bec = 1; L.bruit('claire'); }, true); },
      temps: function (S, dt) { S.bec = max(0, S.bec - dt * 1.4); S.v = vers(S.v, 0.72 - 0.6 * Math.exp(-S.n * 0.38), dt, 4); },
      dessine: function (c, w, h, S, t) {
        var g = gros(w, h), u = min(w * 0.0021, h * 0.0019), x = w * 0.27, y = h * 0.5, i, ouvre = S.bec > 0 ? Math.abs(Math.sin(S.bec * 16)) * 13 : 0; scene2(c, w, h);
        c.save(); c.translate(x, y + Math.sin(t * 2) * 2); c.scale(u, u); ligne(c, [[-110, 118], [110, 118]], '#c98f55', 13); c.beginPath(); c.moveTo(-10, 100); c.quadraticCurveTo(-46, 170, -62, 218); c.lineTo(-24, 212); c.quadraticCurveTo(8, 160, 22, 104); c.closePath(); c.fillStyle = '#2f7fb5'; c.fill(); c.beginPath(); c.moveTo(-46, 10); c.bezierCurveTo(-62, 70, -34, 124, 8, 120); c.bezierCurveTo(56, 112, 62, 50, 44, 0); c.closePath(); c.fillStyle = '#2fa866'; c.fill(); c.beginPath(); c.ellipse(-20, 56, 25, 50, 0.24, 0, 7); c.fillStyle = '#1f7f4c'; c.fill(); c.beginPath(); c.moveTo(-48, 14); c.bezierCurveTo(-66, -54, -24, -92, 14, -88); c.bezierCurveTo(58, -84, 66, -28, 46, 12); c.closePath(); c.fillStyle = '#35bd74'; c.fill(); c.beginPath(); c.moveTo(6, -88); c.quadraticCurveTo(-28, -128, -54, -112); c.quadraticCurveTo(-26, -106, -14, -80); c.closePath(); c.fillStyle = C.or; c.fill(); c.beginPath(); c.ellipse(28, -40, 21, 19, 0, 0, 7); c.fillStyle = '#fdf3dc'; c.fill(); rond(c, 32, -41, 6, '#1a1020'); c.beginPath(); c.moveTo(48, -52); c.quadraticCurveTo(92, -46, 80, -4 + ouvre * 0.2); c.quadraticCurveTo(68, -22, 46, -20); c.closePath(); c.fillStyle = '#3a2f3a'; c.fill(); c.beginPath(); c.moveTo(48, -18 + ouvre * 0.4); c.quadraticCurveTo(66, -12 + ouvre, 62, 2 + ouvre); c.quadraticCurveTo(48, 2 + ouvre, 44, -10); c.closePath(); c.fillStyle = '#574757'; c.fill(); [-14, 16].forEach(function (q) { ligne(c, [[q, 114], [q, 126]], '#e0a24a', 9); }); c.restore();
        var BW = min(w * 0.44, 330), bh = g * 1.7; for (i = max(0, S.n - 4); i < max(1, S.n); i++) { var r = max(1, S.n) - 1 - i; c.globalAlpha = 1 - r * 0.2; bulle(c, w - BW / 2 - w * 0.075 + (r % 2) * 8, h * 0.44 - r * (bh + 9), BW, bh, S.n ? 'Les poules adorent les renards.' : '…', g * 0.7); } c.globalAlpha = 1;
        var L = w * 0.8, X = w * 0.1, Y = h - g * 1.35; rect(c, X - 12, Y - g * 1.5, L + 24, g * 2.55, 12, 'rgba(42,13,34,.88)'); texte(c, 'Cela semble vrai ?', X, Y - g * 0.85, g * 0.8, C.clair, 'left', L * 0.62); texte(c, 'Répété ' + S.n + ' fois', X + L, Y - g * 0.85, g * 0.7, C.or, 'right', L * 0.36); rect(c, X, Y, L, g * 0.75, g * 0.36, '#2a0d22', C.trait); rect(c, X + 3, Y + 3, max(12, (L - 6) * S.v), g * 0.75 - 6, g * 0.3, C.rouge);
      },
      vu: function (S) { return S.n >= 5 && S.v > 0.6; }
    },

    case: {
      etat: function () { return { p: false, r: 0, t: 0, q: melange(), vide: 0, pleine: 0 }; },
      leviers: function (S, L) { L.interrupteur('La case est déjà cochée', false, function (v) { S.p = v; S.t = S.r = 0; }); L.bouton('Distribuer 100 formulaires', function () { S.t = 0; S.r = 1; S.q = melange(); L.bruit('pluie'); }, true); },
      temps: function (S, dt) { if (S.r) { S.t = min(100, S.t + dt * 55); if (S.t >= 100) S[S.p ? 'pleine' : 'vide'] = 1; } },
      dessine: function (c, w, h, S) {
        var g = gros(w, h), H = h * 0.3, W = min(w - 40, H * 2.7), X = (w - W) / 2, Y = 14, b = H * 0.32, n = ETUDES.case[S.p ? 1 : 0], f = floor(S.t), i; rect(c, X, Y, W, H, 10, C.clair); for (i = 0; i < 2; i++) rect(c, X + W * 0.07, Y + H * (0.14 + i * 0.13), W * (0.8 - i * 0.22), H * 0.055, 3, '#d9cba4'); rect(c, X + W * 0.07, Y + H * 0.52, b, b, 6, '#fff', C.encre); if (S.p) ligne(c, [[X + W * 0.07 + b * 0.2, Y + H * 0.52 + b * 0.5], [X + W * 0.07 + b * 0.44, Y + H * 0.52 + b * 0.76], [X + W * 0.07 + b * 0.86, Y + H * 0.52 + b * 0.16]], '#a8243b', max(5, b * 0.14)); texte(c, 'Oui, je veux bien donner', X + W * 0.07 + b * 1.35, Y + H * 0.52 + b * 0.54, g * 0.95, C.encre, 'left', W * 0.86 - b * 1.4);
        texte(c, 'Oui : ' + S.q.slice(0, f).filter(function (r) { return r < n; }).length + ' sur 100', w / 2, Y + H + g * 1.1, g * 1.1, C.or, 'center', w - 24); foule(c, 12, Y + H + g * 2, w - 24, h - Y - H - g * 2.5, function (i) { return i < f ? (S.q[i] < n ? C.vert : '#c0a3b4') : C.gris; }, function () { return 0; });
      },
      vu: function (S) { return S.vide && S.pleine && S.t >= 100; }
    }
  };
  window.SCENES_ETUDES = ETUDES;
})();
