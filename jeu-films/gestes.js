/* Les gestes : ce que l'enfant fait quand le film l'attend. Un geste est une donnée de la scène ; ce fichier sait le jouer. Les endroits sont en points de l'image.
 * toucher  { ou: [[x, y, r]…] }                         toucher chaque endroit
 * deviner  { choix: [[texte, réponse, juste?]…] }       répondre avant de voir (juste : 1 pour la bonne, sinon rien n'est faux)
 * avis     { choix: [[texte, réponse]…] }               dire ce que l'on pense, jamais de note
 * choisir  { choix: [[texte, réponse]…] }               la suite du film en dépend : les scènes lisent m[id]
 * tracer   { pts: [[x, y]…], tol }                      suivre une ligne, du point clair jusqu'au bout
 * tirer    { de: [x, y], a: [x, y] }                    prendre une poignée et l'amener
 * glisser  { sens: [dx, dy], long }                     glisser n'importe où : long, en parts de la largeur de la scène (de haut en bas : de la hauteur que l'on voit)
 * eclairer { ou: [[x, y, r]…], rayon }                  promener une lumière, et trouver ce qu'elle cache ; m.lampe suit le doigt
 * bouger   {}                                           se déplacer devant le tableau, à gauche et à droite ; m.biais va de -1 à 1
 * frotter  { zone: [x, y, rx, ry] }                     frotter un endroit du doigt
 * melanger { cible: [r, v, b], pots: [[nom, [r, v, b]]…] }   verser des gouttes jusqu'à la bonne couleur ; elle est gardée dans m[id]
 * ecrire   { mot, style, court: [mot, style] }          écrire à la main ; l'encre est gardée dans m[id]
 *          cache: 1, parmi: ['3', '4', …], autre: function (lu) → phrase     sans modèle, sauf pour les petits : c'est une réponse ; le film la lit, et dit ce qu'elle donnerait (m[id + 'Lu'])
 * tourner  { centre: [x, y], rx, ry, de, tour }         mener un rond autour d'un point : de, l'angle de départ ; tour, en tours (négatif : dans le sens contraire des aiguilles d'une montre)
 * ranger   { objets: [[x, y]…], vers: [x, y, rx, ry], places: [[x, y]…] }   porter chaque objet à sa place (le toucher suffit) ; m[id] = [[x, y, rangé]…]
 * viser    { de, a, debut, cible, tol, bouton }        poser un repère sur une ligne, puis dire « c'est là » ; m[id] : l'endroit choisi, de 0 à 1
 * pincer   { corde: [[x0, y], [x1, y]], fois, note }    tirer une corde et la lâcher ; m[id] = { x, a, t } (où, de combien, et quand elle est partie)
 * orbiter  { centre: [x, y], rx, ry, de, sens, debut, cible, tol, bouton }   mener librement un rond autour d'un point, puis dire « c'est là » ; m[id] : l'endroit choisi, en tours, de 0 à 1 (sens : -1, contraire des aiguilles)
 * pinceau  { car: '日' }                                 tracer un caractère chinois, trait par trait, dans l'ordre (les traits : hanzi.js ; le juge : ../ecriture/chinois.js) ; m[id] garde l'encre
 * ranger peut dire « ordre: [2, 0, 1] » : le premier à prendre est l'objet 2 ; un autre revient à sa place, et l'aide le dit
 * Le moteur appelle Gestes.creer(g, A) et reçoit : debut, bouge, lache (le doigt, en points d'écran), dessine(c, t), montrer(), suite() (pour les robots).
 * A.avance(0..1) fait bouger l'image avec le geste ; A.fini(seul) le termine ; seul : l'enfant l'a fait lui-même. */
(function (racine) {
  'use strict';
  var FAMILLE = { deviner: 'boutons', avis: 'boutons', choisir: 'boutons' }, OR = '#ffd873';
  function dist(a, b) { return Math.hypot(a[0] - b[0], a[1] - b[1]); }
  function halo(c, p, r, t, fort) { c.save(); c.strokeStyle = 'rgba(20,14,8,.55)'; c.lineWidth = 7; c.beginPath(); c.arc(p[0], p[1], r, 0, 7); c.stroke(); c.strokeStyle = OR; c.lineWidth = 3.5; c.stroke(); var u = (t * 0.7) % 1; c.globalAlpha = (1 - u) * (fort || 0.8); c.beginPath(); c.arc(p[0], p[1], r * (1 + u * 0.6), 0, 7); c.stroke(); c.restore(); }
  function doigt(c, p) { c.save(); c.translate(p[0], p[1]); c.shadowColor = 'rgba(0,0,0,.5)'; c.shadowBlur = 8; c.fillStyle = '#fff'; c.strokeStyle = '#2a1f1a'; c.lineWidth = 2; c.beginPath(); c.moveTo(-6, 4); c.quadraticCurveTo(0, -8, 6, 4); c.lineTo(8, 22); c.quadraticCurveTo(22, 22, 22, 34); c.lineTo(18, 50); c.lineTo(-6, 50); c.quadraticCurveTo(-20, 34, -16, 28); c.quadraticCurveTo(-12, 26, -6, 32); c.closePath(); c.fill(); c.shadowBlur = 0; c.stroke(); c.restore(); }
  function anime(A, ms, f, fin) { var d = performance.now(); if (A.calme()) { f(1); fin(); return; } (function pas() { if (A.mort) return; var u = Math.min(1, (performance.now() - d) / ms); f(u * u * (3 - 2 * u)); if (u < 1) racine.requestAnimationFrame(pas); else fin(); })(); }
  function P(A, q) { return A.ecran(q[0], q[1]); }
  function melange(gouttes, pots) { var n = 0, s = [0, 0, 0]; pots.forEach(function (p, i) { var k = gouttes[i] || 0; n += k; for (var j = 0; j < 3; j++) s[j] += k * Math.log(Math.max(6, p[1][j])); }); return n ? s.map(function (v) { return Math.round(Math.exp(v / n)); }) : null; }

  var T = {
    toucher: function (g, A) {
      var vus = {}, rate = 0, n = g.ou.length, but = g.n || n; function nb() { return Object.keys(vus).length; } function r(q) { return Math.max(24, q[2] * A.k()); }
      function trouve(i, seul) { vus[i] = 1; A.bruit('trouve'); A.avance(nb() / but); if (nb() >= but) A.fini(seul); }
      return {
        debut: function (p) { var i, b = -1, bd = 1e9; for (i = 0; i < n; i++) if (!vus[i]) { var d = dist(P(A, g.ou[i]), p); if (d <= r(g.ou[i]) + 14 && d < bd) { bd = d; b = i; } } if (b >= 0) return trouve(b, true); for (i = 0; i < n; i++) if (vus[i] && dist(P(A, g.ou[i]), p) < r(g.ou[i])) return; rate++; A.bruit('non'); A.aide(rate); },
        dessine: function (c, t) { g.ou.forEach(function (q, i) { if (vus[i]) halo(c, P(A, q), r(q), 0, 0); else if (rate > 1 || A.attente() > 14) halo(c, P(A, q), r(q), t); }); },
        montrer: function () { g.ou.forEach(function (q, i) { vus[i] = 1; }); A.bruit('trouve'); A.avance(1); A.fini(false); }, suite: function () { for (var i = 0; i < n; i++) if (!vus[i]) return { clic: P(A, g.ou[i]) }; }
      };
    },
    deviner: function (g, A) {
      return { choix: g.choix.map(function (c, i) { return [c[0], function () { A.m[g.id] = i; var note = g.choix.some(function (x) { return x[2]; }); if (note) A.note(!!c[2]); A.bruit(note && !c[2] ? 'clic' : 'juste'); A.avance(1); A.fini(!note || !!c[2], c[1]); }]; }),
        montrer: null, suite: function () { var i = 0; g.choix.forEach(function (c, j) { if (c[2]) i = j; }); return { bouton: i }; } };
    },
    tracer: function (g, A) {
      var pts = g.pts, L = [0], i, ou = 0, tient = false, rate = 0, tol = g.tol || 30; for (i = 1; i < pts.length; i++) L.push(L[i - 1] + dist(pts[i - 1], pts[i])); var tout = L[L.length - 1];
      function a(s) { for (var j = 1; j < L.length - 1 && L[j] < s; j++); var u = (s - L[j - 1]) / Math.max(1e-6, L[j] - L[j - 1]); return [pts[j - 1][0] + (pts[j][0] - pts[j - 1][0]) * u, pts[j - 1][1] + (pts[j][1] - pts[j - 1][1]) * u]; }
      function T2() { return Math.max(tol * A.k(), 30); }
      function suivre(p) { var m = 1e9, s, b = ou, pasS = tout / 160, loin = Math.max(tout * 0.09, 60 / A.k()); for (s = ou; s <= Math.min(tout, ou + loin); s += pasS) { var d = dist(P(A, a(s)), p); if (d < m) { m = d; b = s; } } if (dist(P(A, pts[pts.length - 1]), p) < T2() && ou > tout * 0.86) b = tout; if (m <= T2()) { ou = Math.max(ou, b); A.avance(ou / tout); if (ou >= tout * 0.985) { tient = false; A.avance(1); A.fini(true); } } }
      return {
        debut: function (p) { tient = dist(P(A, a(ou)), p) < T2() * 1.6; if (!tient) { rate++; A.aide(rate); } else suivre(p); }, bouge: function (p) { if (tient) suivre(p); }, lache: function () { tient = false; },
        dessine: function (c, t) { var s; c.save(); c.lineCap = c.lineJoin = 'round'; c.setLineDash([3, 13]); c.lineWidth = 5; c.strokeStyle = 'rgba(20,14,8,.6)'; c.beginPath(); pts.forEach(function (q) { var e = P(A, q); c.lineTo(e[0], e[1]); }); c.stroke(); c.strokeStyle = '#fff'; c.lineWidth = 3.5; c.stroke(); c.setLineDash([]); c.shadowColor = OR; c.shadowBlur = 10; c.strokeStyle = OR; c.lineWidth = 7; c.beginPath(); for (s = 0; s <= ou; s += tout / 80) { var e = P(A, a(s)); c.lineTo(e[0], e[1]); } if (ou) c.stroke(); c.restore(); var o = P(A, a(ou)); halo(c, o, 19, t); if (!tient && !A.calme()) { var u = (t * 0.35) % 1.3; if (u < 1) { c.globalAlpha = Math.min(1, 4 * (1 - u)); doigt(c, P(A, a(ou + (tout - ou) * u * 0.6))); c.globalAlpha = 1; } } },
        montrer: function () { anime(A, 1400, function (u) { ou = Math.max(ou, tout * u); A.avance(ou / tout); }, function () { A.fini(false); }); }, suite: function () { var l = [], s; for (s = ou; s < tout; s += tout / 26) l.push(P(A, a(s))); l.push(P(A, pts[pts.length - 1])); return { geste: l }; }
      };
    },
    tirer: function (g, A) {
      var u = 0, tient = false, rate = 0; function pos() { return [g.de[0] + (g.a[0] - g.de[0]) * u, g.de[1] + (g.a[1] - g.de[1]) * u]; }
      function va(p) { var a = P(A, g.de), b = P(A, g.a), x = b[0] - a[0], y = b[1] - a[1], v = ((p[0] - a[0]) * x + (p[1] - a[1]) * y) / (x * x + y * y); u = Math.max(0, Math.min(1, v)); A.avance(u); if (u > 0.96) { u = 1; tient = false; A.avance(1); A.fini(true); } }
      return {
        debut: function (p) { tient = dist(P(A, pos()), p) < 52; if (!tient) { rate++; A.aide(rate); } }, bouge: function (p) { if (tient) va(p); }, lache: function () { tient = false; },
        dessine: function (c, t) { var a = P(A, g.de), b = P(A, g.a), o = P(A, pos()); c.save(); c.setLineDash([4, 12]); c.lineCap = 'round'; c.strokeStyle = 'rgba(20,14,8,.6)'; c.lineWidth = 6; c.beginPath(); c.moveTo(a[0], a[1]); c.lineTo(b[0], b[1]); c.stroke(); c.strokeStyle = '#fff'; c.lineWidth = 3.5; c.stroke(); c.restore(); var an = Math.atan2(b[1] - a[1], b[0] - a[0]); c.save(); c.translate(b[0], b[1]); c.rotate(an); c.fillStyle = '#fff'; c.beginPath(); c.moveTo(9, 0); c.lineTo(-8, -9); c.lineTo(-8, 9); c.fill(); c.restore(); c.save(); c.shadowColor = 'rgba(0,0,0,.5)'; c.shadowBlur = 9; c.fillStyle = OR; c.beginPath(); c.arc(o[0], o[1], 22, 0, 7); c.fill(); c.restore(); if (!tient) halo(c, o, 24, t); if (!tient && !A.calme()) { var w = (t * 0.45) % 1.3; if (w < 1) { c.globalAlpha = Math.min(1, 4 * (1 - w)); doigt(c, [o[0] + (b[0] - o[0]) * w, o[1] + (b[1] - o[1]) * w]); c.globalAlpha = 1; } } },
        montrer: function () { var d = u; anime(A, 1300, function (v) { u = d + (1 - d) * v; A.avance(u); }, function () { A.fini(false); }); }, suite: function () { var a = P(A, pos()), b = P(A, g.a), l = [], i; for (i = 0; i <= 12; i++) l.push([a[0] + (b[0] - a[0]) * i / 12, a[1] + (b[1] - a[1]) * i / 12]); return { geste: l }; }
      };
    },
    glisser: function (g, A) {
      var u = 0, avant = null; function W() { return g.sens[1] ? Math.min(A.large(), A.milieu()[1] * 2 - 40) : A.large(); } function L() { return W() * (g.long || 0.7); }      /* de haut en bas : la hauteur que l'on voit, pas la largeur */
      return {
        debut: function (p) { avant = p; }, bouge: function (p) { if (!avant) return; var d = ((p[0] - avant[0]) * g.sens[0] + (p[1] - avant[1]) * g.sens[1]) / L(); avant = p; u = Math.max(0, Math.min(1, u + d)); A.avance(u); if (u >= 0.99) { avant = null; A.avance(1); A.fini(true); } }, lache: function () { avant = null; },
        dessine: function (c, t) { if (avant || A.calme()) return; var o = A.milieu(), w = (t * 0.4) % 1.3, l = L() * 0.45; if (w < 1) { c.globalAlpha = Math.min(1, 4 * (1 - w)); doigt(c, [o[0] + g.sens[0] * l * (w - 0.5), o[1] + g.sens[1] * l * (w - 0.5)]); c.globalAlpha = 1; } },
        montrer: function () { var d = u; anime(A, 2200, function (v) { u = d + (1 - d) * v; A.avance(u); }, function () { A.fini(false); }); }, suite: function () { var o = A.milieu(), l = W() * 0.36, a = [], i; for (i = 0; i <= 14; i++) a.push([o[0] + g.sens[0] * l * (i / 7 - 1), o[1] + g.sens[1] * l * (i / 7 - 1)]); return { geste: a }; }
      };
    },
    eclairer: function (g, A) {
      var vus = {}, tient = false, t0 = 0, tenu = -1; function nb() { return Object.keys(vus).length; }
      function va(p) { var q = A.point(p[0], p[1]); A.m.lampe = q; for (var i = 0; i < g.ou.length; i++) if (!vus[i] && dist(P(A, g.ou[i]), p) < Math.max(34, g.ou[i][2] * A.k())) { if (tenu !== i) { tenu = i; t0 = performance.now(); } return; } tenu = -1; }
      function voir() { if (tenu >= 0 && !vus[tenu] && performance.now() - t0 > 320) { vus[tenu] = 1; tenu = -1; A.bruit('trouve'); A.avance(nb() / g.ou.length); if (nb() === g.ou.length) A.fini(true); } }
      return {
        debut: function (p) { tient = true; va(p); }, bouge: function (p) { if (tient) va(p); }, lache: function () { tient = false; tenu = -1; }, dessine: function (c, t) { voir(); g.ou.forEach(function (q, i) { if (vus[i]) halo(c, P(A, q), Math.max(20, q[2] * A.k()), 0, 0); }); if (!tient) { var l = A.m.lampe || g.depart || g.ou[0]; halo(c, P(A, l), 24, t); if (A.attente() > 16) g.ou.forEach(function (q, i) { if (!vus[i]) halo(c, P(A, q), 16, t, 0.5); }); } },
        montrer: function () { var i, f = g.ou[g.ou.length - 1]; for (i = 0; i < g.ou.length; i++) vus[i] = 1; A.m.lampe = [f[0], f[1]]; A.avance(1); A.fini(false); }, suite: function () { for (var i = 0; i < g.ou.length; i++) if (!vus[i]) { var p = P(A, g.ou[i]), d = P(A, A.m.lampe || g.depart || g.ou[0]); return { geste: [d, [(p[0] + d[0]) / 2, (p[1] + d[1]) / 2], p, [p[0] + 1, p[1]]], tenir: 700 }; } }
      };
    },
    bouger: function (g, A) {
      var min = 0, max = 0, tient = false; function va(p) { var b = Math.max(-1, Math.min(1, (p[0] / A.large() - 0.5) * 2.5)); A.m.biais = b; min = Math.min(min, b); max = Math.max(max, b); A.avance((max - min) / 2 * 0.99); if (min < -0.8 && max > 0.8) { A.avance(1); A.fini(true); } }
      return { debut: function (p) { tient = true; va(p); }, bouge: function (p) { if (tient) va(p); }, lache: function () { tient = false; },
        dessine: function (c, t) { if (tient || A.calme()) return; var o = A.milieu(); doigt(c, [o[0] + Math.sin(t * 1.6) * A.large() * 0.3, o[1]]); },
        montrer: function () { anime(A, 2400, function (u) { A.m.biais = Math.sin(u * 6.28); A.avance(u); }, function () { A.fini(false); }); }, suite: function () { var o = A.milieu(), L = A.large(), l = [], i; for (i = 0; i <= 8; i++) l.push([L * (0.5 - 0.42 * i / 8), o[1]]); for (i = 0; i <= 14; i++) l.push([L * (0.08 + 0.84 * i / 14), o[1]]); return { geste: l }; } };
    },
    frotter: function (g, A) {
      var u = 0, avant = null, z = g.zone, B = Math.max(260, (z[2] + z[3]) * 5); function dans(p) { var q = A.point(p[0], p[1]), m = 20 / A.k(); return Math.pow((q[0] - z[0]) / (z[2] + m), 2) + Math.pow((q[1] - z[1]) / (z[3] + m), 2) < 1.2; }
      return { debut: function (p) { avant = p; if (!dans(p)) A.aide(1); }, bouge: function (p) { if (!avant) return; if (dans(p)) { u = Math.min(1, u + dist(p, avant) / Math.min(B * A.k(), 900)); A.avance(u); } avant = p; if (u >= 1) { avant = null; A.fini(true); } }, lache: function () { avant = null; },
        dessine: function (c, t) { var o = P(A, z), r = [Math.max(30, z[2] * A.k()), Math.max(24, z[3] * A.k())]; c.save(); c.setLineDash([6, 9]); c.strokeStyle = OR; c.lineWidth = 3; c.beginPath(); c.ellipse(o[0], o[1], r[0], r[1], 0, 0, 7); c.stroke(); c.restore(); if (!avant && !A.calme()) doigt(c, [o[0] + Math.sin(t * 5) * r[0] * 0.6, o[1] + Math.sin(t * 2.5) * r[1] * 0.4]); },
        montrer: function () { var d = u; anime(A, 1400, function (v) { u = d + (1 - d) * v; A.avance(u); }, function () { A.fini(false); }); }, suite: function () { var l = [], i, rx = Math.max(24, z[2] * A.k()) * 0.8; for (i = 0; i < 40; i++) { var o = P(A, z); l.push([o[0] + (i % 4 < 2 ? -1 : 1) * rx * (i % 2 ? 1 : 0.2), o[1] + (i % 3 - 1) * 8]); } return { geste: l }; } };
    },
    melanger: function (g, A) {
      var n = g.pots.map(function () { return 0; }), B, coupe; function ecart(a, b) { return Math.sqrt((Math.pow(a[0] - b[0], 2) + Math.pow(a[1] - b[1], 2) + Math.pow(a[2] - b[2], 2)) / 3); } function css(q) { return 'rgb(' + q.join() + ')'; }
      function voir() { var q = melange(n, g.pots); coupe.style.background = q ? css(q) : 'transparent'; coupe.classList.toggle('vide', !q); if (!q) return; A.m[g.id] = q; var e = ecart(q, g.cible); A.avance(Math.max(0, Math.min(1, 1 - e / 90))); if (e <= (g.tol || 14)) { A.avance(1); A.fini(true); } }
      function meilleur() { var i, b = -1, bd = 1e9; g.pots.forEach(function (p, j) { var k = n.slice(); k[j]++; var q = melange(k, g.pots), e = ecart(q, g.cible); if (e < bd) { bd = e; b = j; } }); return b; }
      return { panneau: function (zone) {
        B = document.createElement('div'); B.className = 'palette'; B.innerHTML = '<div class="deux"><span><i class="cible"></i><small>Le modèle</small></span><span><i class="coupe vide"></i><small>Ton mélange</small></span></div><div class="pots"></div>'; B.querySelector('.cible').style.background = css(g.cible); coupe = B.querySelector('.coupe'); var z = B.querySelector('.pots');
        g.pots.forEach(function (p, i) { var b = document.createElement('button'); b.type = 'button'; b.className = 'pot'; b.dataset.pot = i; b.innerHTML = '<i style="background:' + css(p[1]) + '"></i>'; b.appendChild(document.createTextNode(p[0])); b.onclick = function () { n[i]++; A.bruit('goutte'); voir(); }; z.appendChild(b); });
        var r = document.createElement('button'); r.type = 'button'; r.className = 'pot rincer'; r.textContent = 'Rincer'; r.onclick = function () { n = n.map(function () { return 0; }); A.bruit('clic'); voir(); }; z.appendChild(r); zone.appendChild(B);
      }, montrer: function () { A.m[g.id] = g.cible.slice(); coupe.style.background = css(g.cible); A.avance(1); A.fini(false); }, suite: function () { return { pot: meilleur() }; } };
    },
    ecrire: function (g, A) {
      var petit = A.petit() && g.court, mot = petit ? g.court[0] : g.mot, style = petit ? g.court[1] : g.style || 'cur', cache = g.cache && !A.petit(), libre = cache || A.niveau() >= 9 && style !== 'chinois', M = racine.Ecrit.modele(mot, style), F, c, encre = [], trait = null, k = 1, ox = 0, oy = 0, L = 0, H = 0, attend = 0, juge = null, regle, zone, essais = 0;
      function trace(l, coul, ep, tiret) { c.save(); c.strokeStyle = coul; c.fillStyle = coul; c.lineWidth = ep; c.lineCap = c.lineJoin = 'round'; if (tiret) c.setLineDash(tiret); l.forEach(function (t) { c.beginPath(); if (t.length < 3) { c.arc(t[0].x * k + ox, t[0].y * k + oy, ep * 0.7, 0, 7); c.fill(); return; } t.forEach(function (p) { c.lineTo(p.x * k + ox, p.y * k + oy); }); c.stroke(); }); c.restore(); }
      function peindre() {
        if (!c) return; var d = Math.min(2, racine.devicePixelRatio || 1), r = F.getBoundingClientRect(); if (!r.width) return; L = r.width; H = r.height; if (F.width !== Math.round(L * d)) F.width = Math.round(L * d); if (F.height !== Math.round(H * d)) F.height = Math.round(H * d); c.setTransform(d, 0, 0, d, 0, 0); c.clearRect(0, 0, L, H);
        var b = M.b, l = b.x1 - b.x0, h = b.y1 - b.y0; k = Math.min((L - 56) / l, (H - 40) / h, 1.5); ox = L / 2 - k * (b.x0 + b.x1) / 2; oy = H / 2 - k * (b.y0 + b.y1) / 2; c.strokeStyle = '#c9b994'; c.lineWidth = 1.5; if (style !== 'chinois') { c.beginPath(); c.moveTo(12, oy); c.lineTo(L - 12, oy); c.stroke(); if (style === 'cur') { c.strokeStyle = '#e5dabd'; c.beginPath(); c.moveTo(12, oy - 100 * k); c.lineTo(L - 12, oy - 100 * k); c.stroke(); } }
        if (!libre) { trace(M.traits, '#eadfc4', Math.max(9, 22 * k)); trace(M.traits, '#a88f5c', 2, [2, 6]); var n = Math.min(encre.length, M.traits.length - 1), p = M.traits[n][0]; if (!juge) { c.fillStyle = '#3c9a57'; c.beginPath(); c.arc(p.x * k + ox, p.y * k + oy, 7, 0, 7); c.fill(); } } trace(encre, '#22305e', Math.max(4, 11 * k));
      }
      function ici(ev) { var r = F.getBoundingClientRect(); return { x: (ev.clientX - r.left - ox) / k, y: (ev.clientY - r.top - oy) / k }; }
      function garder(seul, texte) { clearTimeout(attend); A.m[g.id] = { t: encre.map(function (t) { return t.filter(function (_, i) { return i % 2 === 0 || i === t.length - 1; }).map(function (p) { return [Math.round(p.x), Math.round(p.y)]; }); }), mot: mot }; A.avance(1); A.fini(seul, texte); }
      function lu() { return racine.Ecrit.lire(encre, g.parmi, style); }
      function fini() {
        if (!cache) return juger(); clearTimeout(attend); trait = null; if (!encre.length) return juger(); var l = lu(); if (l && l.mot === mot) { A.bruit('juste'); A.note(true); return garder(true); } essais++; A.note(false); A.m[g.id + 'Lu'] = l ? l.mot : null; A.avance(0.5); var t = l ? 'J’ai lu ' + l.mot + '. ' + g.autre(l.mot) : 'Je n’arrive pas à te lire. Écris bien grand, au milieu de la feuille.';
        if (essais > 1) { cache = libre = false; t += ' Tiens, suis les pointillés.'; encre = []; boutons(); peindre(); } else { juge = { ok: false }; regle.innerHTML = ''; bouton('Je recommence', 'un', effacer); } A.dire(t);
      }
      function juger() { clearTimeout(attend); trait = null; var r = juge = racine.Ecrit.juge(encre, M, libre); if (r.vide) { juge = null; A.dire(r.texte); return; } if (r.ok) { A.bruit('juste'); return garder(true, r.texte); } essais++; A.dire(r.texte); regle.innerHTML = ''; bouton('Je garde le mien', 'un', function () { garder(true, 'Il est à toi, ce mot. Il entre dans le film.'); }); bouton('Je recommence', '', effacer); peindre(); }
      function effacer() { clearTimeout(attend); encre = []; trait = null; juge = null; boutons(); peindre(); }
      function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + cl; b.textContent = t; b.onclick = function () { A.bruit('clic'); f(); }; regle.appendChild(b); return b; }
      function boutons() { regle.innerHTML = ''; bouton('C’est écrit', 'un', fini); bouton('Effacer', '', effacer); }
      return {
        panneau: function (z) {
          zone = z; var B = document.createElement('div'); B.className = 'feuille'; B.innerHTML = (libre ? '<p class="amodele"></p>' : '') + '<canvas class="papier" role="img"></canvas><div class="rang"></div>'; if (libre) B.querySelector('p').textContent = cache ? 'Écris ta réponse' : 'À main levée : ' + mot; F = B.querySelector('canvas'); F.setAttribute('aria-label', cache ? 'La feuille où tu écris ta réponse' : 'La feuille où tu écris : ' + mot); regle = B.querySelector('.rang'); c = F.getContext('2d'); z.appendChild(B); boutons(); peindre(); var der = -1e9;
          F.onpointerdown = function (ev) { if (ev.button > 0 || trait) return; if (ev.pointerType === 'pen') der = ev.timeStamp; if (ev.pointerType === 'touch' && (ev.timeStamp - der < 1500 || ev.width > 70)) return; ev.preventDefault(); clearTimeout(attend); if (juge) { juge = null; boutons(); } try { F.setPointerCapture(ev.pointerId); } catch (e) { /* robot */ } trait = [ici(ev)]; trait.id = ev.pointerId; encre.push(trait); peindre(); };
          F.onpointermove = function (ev) { if (!trait || trait.id !== ev.pointerId) return; var l = ev.getCoalescedEvents ? ev.getCoalescedEvents() : []; (l.length ? l : [ev]).forEach(function (e) { trait.push(ici(e)); }); peindre(); };
          F.onpointerup = F.onpointercancel = function (ev) { if (!trait || trait.id !== ev.pointerId) return; trait = null; clearTimeout(attend); if (encre.length >= M.traits.length) attend = setTimeout(function () { if (A.mort || trait) return; if (cache ? (lu() || {}).mot === mot : racine.Ecrit.juge(encre, M, libre).ok) fini(); }, 1100); };
        },
        revoir: peindre, fermer: function () { clearTimeout(attend); }, montrer: function () { encre = M.traits.map(function (t) { return t.slice(); }); garder(false); },
        suite: function () { if (juge) return { bouton: '.feuille .un' }; if (encre.length >= M.traits.length) return { bouton: '.feuille .un' }; var r = F.getBoundingClientRect(), t = M.traits[encre.length], l = []; t.forEach(function (p, i) { if (i % 5 === 0 || i === t.length - 1) l.push([p.x * k + ox + r.left, p.y * k + oy + r.top]); }); return { geste: l, page: true }; }
      };
    }
    ,
    tourner: function (g, A) {
      var ry = g.ry || g.rx, u = 0, tient = false, avant = 0, rate = 0, s = g.tour < 0 ? -1 : 1, T = Math.abs(g.tour) * 6.283185; function ou(v) { var a = g.de + s * T * v; return [g.centre[0] + g.rx * Math.cos(a), g.centre[1] + ry * Math.sin(a)]; } function angle(p) { var q = A.point(p[0], p[1]); return Math.atan2((q[1] - g.centre[1]) / ry, (q[0] - g.centre[0]) / g.rx); }
      return {
        debut: function (p) { tient = dist(P(A, ou(u)), p) < 60; if (!tient) { rate++; A.aide(rate); } avant = angle(p); },
        bouge: function (p) { if (!tient) return; var a = angle(p), d = a - avant; while (d > Math.PI) d -= 6.283185; while (d < -Math.PI) d += 6.283185; avant = a; u = Math.max(0, Math.min(1, u + s * d / T)); A.avance(u); if (u > 0.985) { tient = false; A.avance(1); A.fini(true); } }, lache: function () { tient = false; },
        dessine: function (c, t) { var i, p; c.save(); c.setLineDash([3, 12]); c.lineCap = 'round'; c.strokeStyle = 'rgba(255,255,255,.75)'; c.lineWidth = 3.5; c.beginPath(); for (i = 0; i <= 40; i++) { p = P(A, ou(u + (1 - u) * i / 40)); c.lineTo(p[0], p[1]); } c.stroke(); c.restore(); p = P(A, ou(u)); halo(c, p, 25, t); if (!tient && !A.calme()) { var w = (t * 0.4) % 1.3; if (w < 1) { c.globalAlpha = Math.min(1, 4 * (1 - w)); doigt(c, P(A, ou(u + (1 - u) * w * 0.35))); c.globalAlpha = 1; } } },
        montrer: function () { var d = u; anime(A, 3000, function (v) { u = d + (1 - d) * v; A.avance(u); }, function () { A.fini(false); }); }, suite: function () { var l = [], i, n = Math.ceil(T * 9); for (i = 0; i <= n; i++) l.push(P(A, ou(u + (1 - u) * i / n))); return { geste: l }; }
      };
    },
    ranger: function (g, A) {
      var E = A.m[g.id] = g.objets.map(function (q) { return [q[0], q[1], 0]; }), pris = -1, dep = null, bouge = 0, rate = 0, n = 0, R = g.r || 30; function r() { return Math.max(26, R * A.k()); }
      function mettre(i, seul) { if (g.ordre && g.ordre[n] !== i) { E[i] = [g.objets[i][0], g.objets[i][1], 0]; pris = -1; A.m[g.id + 'Faux'] = [i, performance.now()]; A.bruit('non'); A.note(false); A.dire(g.rate(i, n)); return; } if (g.ordre) A.note(true); var q = g.places[n]; E[i] = [q[0], q[1], ++n]; pris = -1; A.bruit('trouve'); A.avance(n / E.length); if (n === E.length) A.fini(seul); }
      return {
        debut: function (p) { var i, b = -1, bd = 1e9; for (i = 0; i < E.length; i++) if (!E[i][2]) { var d = dist(P(A, E[i]), p); if (d < r() + 16 && d < bd) { bd = d; b = i; } } pris = b; dep = p; bouge = 0; if (b < 0) { rate++; A.aide(rate); } },
        bouge: function (p) { if (pris < 0) return; bouge = Math.max(bouge, dist(p, dep)); if (bouge > 8) { var q = A.point(p[0], p[1]); E[pris] = [q[0], q[1], 0]; } },
        lache: function () { if (pris < 0) return; var q = E[pris], z = g.vers, m = 26 / A.k(), i = pris; if (bouge <= 8 || Math.abs(q[0] - z[0]) < z[2] + m && Math.abs(q[1] - z[1]) < z[3] + m) return mettre(i, true); E[i] = [g.objets[i][0], g.objets[i][1], 0]; pris = -1; A.bruit('non'); },
        dessine: function (c, t) { if (pris >= 0) { var a = P(A, [g.vers[0] - g.vers[2], g.vers[1] - g.vers[3]]), b = P(A, [g.vers[0] + g.vers[2], g.vers[1] + g.vers[3]]); c.save(); c.setLineDash([7, 9]); c.lineCap = 'round'; c.strokeStyle = OR; c.lineWidth = 3.5; c.strokeRect(a[0] - 6, a[1] - 6, b[0] - a[0] + 12, b[1] - a[1] + 12); c.restore(); return; } E.forEach(function (q, i) { if (!q[2]) halo(c, P(A, q), r(), t + i * 0.2, 0.6); }); if (A.calme() || g.ordre && A.attente() < 14) return; for (var i = g.ordre ? g.ordre[n] : 0; i < E.length; i++) if (!E[i][2]) { var w = (t * 0.45) % 1.3, o = P(A, E[i]), z = P(A, g.places[n]); if (w < 1) { c.globalAlpha = Math.min(1, 4 * (1 - w)); doigt(c, [o[0] + (z[0] - o[0]) * w, o[1] + (z[1] - o[1]) * w]); c.globalAlpha = 1; } break; } },
        montrer: function () { (g.ordre || E.map(function (_, i) { return i; })).forEach(function (i) { var q = E[i]; if (!q[2]) { var z = g.places[n]; E[i] = [z[0], z[1], ++n]; } }); A.bruit('trouve'); A.avance(1); A.fini(false); }, suite: function () { for (var i = g.ordre ? g.ordre[n] : 0; i < E.length; i++) if (!E[i][2]) { var a = P(A, E[i]), b = P(A, [g.vers[0], g.vers[1]]), l = [], j; for (j = 0; j <= 8; j++) l.push([a[0] + (b[0] - a[0]) * j / 8, a[1] + (b[1] - a[1]) * j / 8]); return { geste: l }; } }
      };
    },
    viser: function (g, A) {
      var v = A.m[g.id] = g.debut || 0, tient = false, rate = 0, pose = false, B; function pos(x) { return [g.de[0] + (g.a[0] - g.de[0]) * x, g.de[1] + (g.a[1] - g.de[1]) * x]; } function met(x) { v = A.m[g.id] = Math.max(0, Math.min(1, x)); A.avance(0.5); if (!pose) { pose = true; if (B) B.disabled = false; } }
      function va(p) { var a = P(A, g.de), b = P(A, g.a), x = b[0] - a[0], y = b[1] - a[1]; met(((p[0] - a[0]) * x + (p[1] - a[1]) * y) / (x * x + y * y)); }
      return {
        debut: function (p) { var a = P(A, g.de), b = P(A, g.a), x = b[0] - a[0], y = b[1] - a[1], w = Math.max(0, Math.min(1, ((p[0] - a[0]) * x + (p[1] - a[1]) * y) / (x * x + y * y))); tient = dist(p, [a[0] + x * w, a[1] + y * w]) < 48 || dist(p, P(A, pos(v))) < 60; if (tient) va(p); else { rate++; A.aide(rate); } }, bouge: function (p) { if (tient) va(p); }, lache: function () { tient = false; },
        dessine: function (c, t) { var a = P(A, g.de), b = P(A, g.a), o = P(A, pos(v)); c.save(); c.lineCap = 'round'; c.strokeStyle = 'rgba(20,14,8,.5)'; c.lineWidth = 11; c.beginPath(); c.moveTo(a[0], a[1]); c.lineTo(b[0], b[1]); c.stroke(); c.strokeStyle = 'rgba(255,255,255,.85)'; c.lineWidth = 4; c.stroke(); c.fillStyle = OR; c.strokeStyle = '#4a2412'; c.lineWidth = 3; c.beginPath(); c.arc(o[0], o[1], 19, 0, 7); c.fill(); c.stroke(); c.restore(); if (!tient && !pose) { halo(c, o, 23, t); if (!A.calme()) { var w = Math.sin(t * 1.5) * 0.5 + 0.5, q = P(A, pos(w)); c.globalAlpha = 0.9; doigt(c, q); c.globalAlpha = 1; } } },
        panneau: function (z) { B = document.createElement('button'); B.type = 'button'; B.className = 'gros un poser'; B.textContent = g.bouton || 'C’est là'; B.disabled = !pose; B.onclick = function () { if (B.disabled) return; B.disabled = true; var j = Math.abs(v - g.cible) <= g.tol; A.note(j); A.bruit(j ? 'juste' : 'clic'); A.avance(1); A.fini(j); }; z.appendChild(B); },
        montrer: function () { var d = v; if (B) B.disabled = true; anime(A, 1300, function (x) { v = A.m[g.id] = d + (g.cible - d) * x; A.avance(0.5 + 0.5 * x); }, function () { A.fini(false); }); }, suite: function () { if (pose && Math.abs(v - g.cible) <= g.tol * 0.6) return { bouton: '.poser' }; var a = P(A, pos(v)), b = P(A, pos(g.cible)), l = [], i; for (i = 0; i <= 10; i++) l.push([a[0] + (b[0] - a[0]) * i / 10, a[1] + (b[1] - a[1]) * i / 10]); return { geste: l }; }
      };
    },
    orbiter: function (g, A) {
      var ry = g.ry || g.rx, s = g.sens || 1, v = A.m[g.id] = g.debut || 0, tient = false, rate = 0, pose = false, B; function ou(x) { var a = g.de + s * 6.283185 * x; return [g.centre[0] + g.rx * Math.cos(a), g.centre[1] + ry * Math.sin(a)]; }
      function loin(a, b) { var d = Math.abs(a - b) % 1; return Math.min(d, 1 - d); } function met(x) { v = A.m[g.id] = (x % 1 + 1) % 1; A.avance(0.5); if (!pose) { pose = true; if (B) B.disabled = false; } } function va(p) { var q = A.point(p[0], p[1]); met((Math.atan2((q[1] - g.centre[1]) / ry, (q[0] - g.centre[0]) / g.rx) - g.de) * s / 6.283185); }
      return {
        debut: function (p) { var q = A.point(p[0], p[1]), r = Math.hypot((q[0] - g.centre[0]) / g.rx, (q[1] - g.centre[1]) / ry); tient = dist(P(A, ou(v)), p) < 60 || Math.abs(r - 1) * Math.min(g.rx, ry) * A.k() < 44; if (tient) va(p); else { rate++; A.aide(rate); } }, bouge: function (p) { if (tient) va(p); }, lache: function () { tient = false; },
        dessine: function (c, t) { var p = P(A, ou(v)); halo(c, p, 27, tient ? 0 : t, tient ? 0 : 0.8); if (!tient && !pose && !A.calme()) { var w = Math.sin(t * 1.3) * 0.09; doigt(c, P(A, ou(v + w))); } },
        panneau: function (z) { B = document.createElement('button'); B.type = 'button'; B.className = 'gros un poser'; B.textContent = g.bouton || 'C’est là'; B.disabled = !pose; B.onclick = function () { if (B.disabled) return; B.disabled = true; var j = loin(v, g.cible) <= g.tol; A.note(j); A.bruit(j ? 'juste' : 'clic'); A.avance(1); A.fini(j); }; z.appendChild(B); },
        montrer: function () { var d = v, e = ((g.cible - d) % 1 + 1.5) % 1 - 0.5; if (B) B.disabled = true; anime(A, 1600, function (x) { v = A.m[g.id] = ((d + e * x) % 1 + 1) % 1; A.avance(0.5 + 0.5 * x); }, function () { A.fini(false); }); },
        suite: function () { if (pose && loin(v, g.cible) <= g.tol * 0.6) return { bouton: '.poser' }; var e = ((g.cible - v) % 1 + 1.5) % 1 - 0.5, l = [], i; for (i = 0; i <= 14; i++) l.push(P(A, ou(v + e * i / 14))); return { geste: l }; }
      };
    },
    pinceau: function (g, A) {
      var H = racine.HANZI_FILMS[g.car], X = { n: H.t.length, med: H.m }, F, c, fait = 0, trait = null, essais = 0, fautes = 0, faux = null, anim = 0, k = 1, ox = 0, oy = 0, L = 0, Hh = 0, fil = 0, fini = false;
      function chemin(i) { return H.p && H.p[i] || (H.p = H.t.map(function (d) { return new Path2D(d); }))[i]; } function xy(q) { return [q[0] * k + ox, q[1] * k + oy]; } function ligne(l, coul, ep, n) { c.strokeStyle = coul; c.lineWidth = ep; c.lineCap = c.lineJoin = 'round'; c.beginPath(); l.slice(0, n || l.length).forEach(function (q) { var e = xy(q); c.lineTo(e[0], e[1]); }); c.stroke(); }
      function encre(i, coul) { c.save(); c.translate(ox, oy + 900 * k); c.scale(k, -k); c.fillStyle = coul; c.fill(chemin(i)); c.restore(); }
      function bout(i, u) { var l = H.m[i], t = 0, j, d; for (j = 1; j < l.length; j++) t += dist(l[j - 1], l[j]); t *= u; for (j = 1; j < l.length; j++) { d = dist(l[j - 1], l[j]); if (t <= d) return [l[j - 1][0] + (l[j][0] - l[j - 1][0]) * t / d, l[j - 1][1] + (l[j][1] - l[j - 1][1]) * t / d]; t -= d; } return l[l.length - 1]; }
      function peindre() {
        if (!c) return; var d = Math.min(2, racine.devicePixelRatio || 1), r = F.getBoundingClientRect(), i; if (!r.width) return; L = r.width; Hh = r.height; if (F.width !== Math.round(L * d)) F.width = Math.round(L * d); if (F.height !== Math.round(Hh * d)) F.height = Math.round(Hh * d); c.setTransform(d, 0, 0, d, 0, 0); c.clearRect(0, 0, L, Hh);
        var z = Math.min(L, Hh) - 12; k = z / 1024; ox = (L - z) / 2; oy = (Hh - z) / 2; c.strokeStyle = 'rgba(176,58,40,.55)'; c.lineWidth = 2; c.strokeRect(ox, oy, z, z); c.setLineDash([5, 6]); c.lineWidth = 1; c.beginPath(); c.moveTo(ox + z / 2, oy); c.lineTo(ox + z / 2, oy + z); c.moveTo(ox, oy + z / 2); c.lineTo(ox + z, oy + z / 2); c.stroke(); c.setLineDash([]);
        for (i = 0; i < X.n; i++) encre(i, i < fait ? '#1f1a20' : i === fait ? '#dccaa2' : '#efe5cb');
        if (fait < X.n) { c.setLineDash([3, 8]); ligne(H.m[fait], '#96773c', 2.5); c.setLineDash([]); if (faux) ligne(faux, 'rgba(200,60,40,.65)', 7); var u = anim ? Math.min(1, (performance.now() - anim) / 900) : 0, q = xy(bout(fait, u)), l = H.m[fait], p = xy(l[0]); if (anim) { var m = [], n; for (n = 0; n <= 20; n++) m.push(bout(fait, u * n / 20)); ligne(m, 'rgba(60,154,87,.75)', 9); } c.fillStyle = '#2f8a4b'; c.beginPath(); c.arc(p[0], p[1], 12, 0, 7); c.fill(); c.fillStyle = '#fff'; c.font = '800 15px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'center'; c.textBaseline = 'middle'; c.fillText(String(fait + 1), p[0], p[1] + 1); if (anim) { c.fillStyle = '#2f8a4b'; c.beginPath(); c.arc(q[0], q[1], 7, 0, 7); c.fill(); } }
        if (trait) ligne(trait, '#1f1a20', 9);
      }
      function guide() { anim = performance.now(); (function pas() { if (A.mort || !anim) return; peindre(); if (performance.now() - anim < 1500) racine.requestAnimationFrame(pas); else { anim = 0; faux = null; peindre(); } })(); }
      function garder(seul) { fini = true; A.m[g.id] = { t: H.m.map(function (l) { return l.map(function (q) { return [Math.round(q[0]), Math.round(q[1])]; }); }), mot: g.car, fautes: fautes }; A.avance(1); if (seul) A.note(fautes <= 1); A.bruit('juste'); A.fini(seul); }
      function pose() { fait++; essais = 0; faux = null; anim = 0; A.avance(fait / X.n); if (fait < X.n) A.bruit('trouve'); peindre(); if (fait === X.n) garder(fautes < X.n * 2); }
      var DIT = { ordre: 'Ce trait vient plus tard. Le suivant part du point vert.', sens: 'C’est le bon trait, mais à l’envers. Pars du point vert.', deja: 'Celui-là est déjà fait. Le suivant part du point vert.', forme: 'Regarde : le trait part du point vert, et suit la ligne.', tape: 'Pose ton doigt sur le point vert, et suis la ligne.' };
      function juger() { var U = trait; trait = null; if (!U || fini) return peindre(); var v = racine.TraitsChinois.verdict(U, X, fait, A.petit() ? '4' : '7', 60); if (v === 'ok') return pose(); essais++; if (v !== 'tape') fautes++; if (essais > 3) return pose(); faux = U; A.bruit('non'); A.dire(DIT[v]); guide(); }
      function ici(ev) { var r = F.getBoundingClientRect(); return [(ev.clientX - r.left - ox) / k, (ev.clientY - r.top - oy) / k]; }
      return {
        panneau: function (z) {
          var B = document.createElement('div'); B.className = 'feuille carre'; B.innerHTML = '<canvas class="papier" role="img"></canvas>'; F = B.querySelector('canvas'); F.setAttribute('aria-label', 'La feuille où tu traces le caractère ' + g.car); c = F.getContext('2d'); z.appendChild(B); peindre();
          F.onpointerdown = function (ev) { if (ev.button > 0 || trait || fini) return; ev.preventDefault(); try { F.setPointerCapture(ev.pointerId); } catch (e) { /* robot */ } anim = 0; faux = null; trait = [ici(ev)]; trait.id = ev.pointerId; peindre(); };
          F.onpointermove = function (ev) { if (!trait || trait.id !== ev.pointerId) return; var l = ev.getCoalescedEvents ? ev.getCoalescedEvents() : []; (l.length ? l : [ev]).forEach(function (e) { trait.push(ici(e)); }); peindre(); };
          F.onpointerup = function (ev) { if (trait && trait.id === ev.pointerId) juger(); }; F.onpointercancel = function () { trait = null; peindre(); };
        },
        revoir: peindre, fermer: function () { anim = 0; clearTimeout(fil); },
        montrer: function () { fini = true; (function un() { if (A.mort) return; if (fait >= X.n) return garder(false); if (A.calme()) { fait = X.n; peindre(); return garder(false); } anim = performance.now(); (function pas() { if (A.mort) return; peindre(); if (performance.now() - anim < 700) return racine.requestAnimationFrame(pas); anim = 0; fait++; A.avance(fait / X.n); un(); })(); })(); },
        suite: function () { if (fini) return { attendre: 1 }; var r = F.getBoundingClientRect(), l = [], i; for (i = 0; i <= 12; i++) { var q = xy(bout(fait, i / 12)); l.push([q[0] + r.left, q[1] + r.top]); } return { geste: l, page: true }; }
      };
    },
    pincer: function (g, A) {
      var n = 0, tient = false, rate = 0, but = g.fois || 1; function long(p) { var a = P(A, g.corde[0]), b = P(A, g.corde[1]); return [(p[0] - a[0]) / (b[0] - a[0]), p[1] - a[1]]; } function va(p) { var q = long(p); A.m[g.id] = { x: Math.max(0.08, Math.min(0.92, q[0])), a: Math.max(-70, Math.min(70, q[1] / A.k())), t: 0 }; }
      function lacher(seul) { tient = false; A.m[g.id].t = performance.now(); A.bruit('corde:' + g.note); n++; A.avance(n / but); if (n >= but) A.fini(seul); }
      return {
        debut: function (p) { var q = long(p); tient = q[0] > -0.03 && q[0] < 1.03 && Math.abs(q[1]) < 56; if (tient) va(p); else { rate++; A.aide(rate); } }, bouge: function (p) { if (tient) va(p); }, lache: function () { if (!tient) return; if (Math.abs(A.m[g.id].a) < 8) A.m[g.id].a = 26; lacher(true); },
        dessine: function (c, t) { if (tient) return; var a = P(A, g.corde[0]), b = P(A, g.corde[1]), o = [(a[0] * 0.62 + b[0] * 0.38), a[1]]; if (!n || A.attente() > 8) { halo(c, o, 24, t); if (!A.calme()) { var w = (t * 0.7) % 1.5; doigt(c, [o[0], o[1] + 34 * Math.min(1, w) * (w < 1.1 ? 1 : 0)]); } } },
        montrer: function () { A.m[g.id] = { x: 0.38, a: 40, t: 0 }; n = but - 1; lacher(false); }, suite: function () { var a = P(A, g.corde[0]), b = P(A, g.corde[1]), x = a[0] * 0.6 + b[0] * 0.4; return { geste: [[x, a[1]], [x, a[1] + 14], [x, a[1] + 30]] }; }
      };
    }
  };
  T.avis = T.choisir = T.deviner;
  // l'encre de l'enfant, posée dans l'image : e, ce que « ecrire » a gardé ; x, y, l, la place en points d'écran
  function encre(c, e, x, y, l, coul, ep, u) { if (!e || !e.t || !e.t.length) return; var a = 1e9, b = -1e9, h = 1e9, d = -1e9, tout = 0, n = 0; e.t.forEach(function (t) { tout += t.length; t.forEach(function (p) { a = Math.min(a, p[0]); b = Math.max(b, p[0]); h = Math.min(h, p[1]); d = Math.max(d, p[1]); }); }); var k = l / Math.max(60, b - a, (d - h) * 1.3); c.save(); c.strokeStyle = coul; c.lineWidth = ep; c.lineCap = c.lineJoin = 'round'; e.t.forEach(function (t) { c.beginPath(); t.forEach(function (p, i) { if (n++ <= tout * (u === undefined ? 1 : u)) { c.lineTo(x + (p[0] - (a + b) / 2) * k, y + (p[1] - (h + d) / 2) * k); if (t.length === 1) c.lineTo(x + (p[0] - (a + b) / 2) * k + 1, y + (p[1] - (h + d) / 2) * k); } }); c.stroke(); }); c.restore(); }
  var G = { TYPES: Object.keys(T), famille: function (t) { return FAMILLE[t] || t; }, creer: function (g, A) { return T[g.type](g, A); }, melange: melange, halo: halo, encre: encre, OR: OR }; if (typeof module !== 'undefined') module.exports = G; else racine.Gestes = G;
})(typeof window === 'undefined' ? this : window);
