/* Le graphisme suit le niveau du joueur. Chargé par joueurs.js seulement si le ton n'est pas 0 : un petit niveau ne télécharge rien et ne voit aucun changement.
 *   ton 0  les dessins, les animaux, les décors : rien ne change
 *   ton 1  sobre : fond clair et uni, papier quadrillé, sans décor ni mascotte
 *   ton 2  la nuit : fond sombre, repère, courbes et vecteurs qui bougent, à la manière de 3Blue1Brown (nos propres animations, dessinées ici)
 * Le ton vient de Joueurs.ton() : le niveau dans ce jeu, ou le choix du joueur (page des joueurs, « Le décor des jeux »).
 * html[data-ton] porte le ton ; ton.css fait le reste. La nuit retourne les couleurs de toute la page (invert), donc un texte lisible en sobre l'est aussi la nuit ; les photos et les personnages sont remis à l'endroit.
 * Les courbes ne se montrent qu'à l'accueil des jeux, jamais derrière un exercice, et restent immobiles si l'appareil demande moins de mouvement. */
(function () {
  'use strict';
  var R = document.documentElement, ton = +R.getAttribute('data-ton'), ICI = window.Joueurs ? Joueurs.ICI : '../joueurs/', JEU = (location.pathname.match(/\/(jeu-[^/]+|jeux)\//) || [])[1] || '';
  var l = document.createElement('link'); l.rel = 'stylesheet'; l.href = ICI + 'ton.css?v=1'; (document.head || R).appendChild(l); if (ton !== 2) return;

  // quelle idée bouge derrière quel jeu ; les autres ont le repère qui se transforme
  var SUJETS = { onde: 'son notes rythmes solfege orchestre melodies carnet-musique instruments studio grandes-musiques lumiere circuits danse ', hasard: 'hasard foire monnaie tables sante ', tangente: 'calcul pomme mesures fractions 3d-fusee aeroport ponts horloge meteo terre moulin engrenages ', reseau: 'langues lecture grammaire orthographe histoire frise philo logique codes internet metro robot enquetes chimie matiere vivant ' };
  var sujet = 'repere'; Object.keys(SUJETS).forEach(function (k) { if ((' ' + SUJETS[k]).indexOf(' ' + JEU.replace('jeu-', '') + ' ') >= 0) sujet = k; });
  var BLEU = '#58c4dd', JAUNE = '#ffd45c', VERT = '#83c167', ROUGE = '#fc6255', LIGNE = 'rgba(88,196,221,.22)', c, x, L, H, u, debut = 0, calme = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;

  function trait(p, coul, ep) { x.beginPath(); p.forEach(function (q, i) { x[i ? 'lineTo' : 'moveTo'](q[0], q[1]); }); x.strokeStyle = coul; x.lineWidth = ep || 2; x.stroke(); }
  function rond(a, b, r, coul) { x.beginPath(); x.arc(a, b, r, 0, 7); x.fillStyle = coul; x.fill(); }
  function fleche(a, b, d, e, coul) {
    var t = Math.atan2(e - b, d - a), k = u * 0.3; if (Math.abs(d - a) + Math.abs(e - b) < 2) return; trait([[a, b], [d - Math.cos(t) * k * 0.7, e - Math.sin(t) * k * 0.7]], coul, 4);
    x.beginPath(); x.moveTo(d, e); x.lineTo(d - k * Math.cos(t - 0.42), e - k * Math.sin(t - 0.42)); x.lineTo(d - k * Math.cos(t + 0.42), e - k * Math.sin(t + 0.42)); x.fillStyle = coul; x.fill();
  }
  function doux(t) { t = Math.max(0, Math.min(1, t)); return t * t * (3 - 2 * t); }
  function quadrille(ox, oy) { var i; for (i = ox % u; i < L; i += u) trait([[i, 0], [i, H]], LIGNE, 1); for (i = oy % u; i < H; i += u) trait([[0, i], [L, i]], LIGNE, 1); trait([[0, oy], [L, oy]], 'rgba(255,255,255,.4)', 1.5); trait([[ox, 0], [ox, H]], 'rgba(255,255,255,.4)', 1.5); }

  var DESSINS = {
    // une matrice déplace tout le plan : les droites restent droites, l'origine ne bouge pas
    repere: function (t) {
      var M = [[1, 0, 0, 1], [1, 0, 1, 1], [0.7, 0.7, -0.7, 0.7], [1.5, 0, 0, 0.7], [0.4, 0.9, 0.9, 0.4]], n = Math.floor(t / 5), k = doux((t % 5) / 2.6), A = M[n % 5], B = M[(n + 1) % 5], m = A.map(function (a, i) { return a + (B[i] - a) * k; }), ox = Math.round(L / 2), oy = Math.round(H / 2), N = Math.ceil(Math.max(L, H) / u) + 4, i;
      function P(a, b) { return [ox + u * (m[0] * a + m[2] * b), oy - u * (m[1] * a + m[3] * b)]; }
      quadrille(ox, oy); for (i = -N; i <= N; i++) { trait([P(i, -N), P(i, N)], i ? 'rgba(88,196,221,.5)' : '#fff', i ? 1.2 : 2); trait([P(-N, i), P(N, i)], i ? 'rgba(88,196,221,.5)' : '#fff', i ? 1.2 : 2); }
      var o = P(0, 0), a = P(1, 0), b = P(0, 1), d = P(2, 1.5); fleche(o[0], o[1], a[0], a[1], VERT); fleche(o[0], o[1], b[0], b[1], ROUGE); fleche(o[0], o[1], d[0], d[1], JAUNE);
    },
    // un point qui tourne en rond dessine une onde
    onde: function (t) {
      var r = u * 1.7, ox = L < H ? L * 0.24 : L * 0.17, oy = H * (L < H ? 0.8 : 0.5), a = -t * 1.3, p = [], q = [], i, bx = ox + r + u; if (L < H) r = Math.min(r, L * 0.16); quadrille(ox, oy);
      for (i = 0; i <= 60; i++) q.push([ox + r * Math.cos(i / 60 * 6.2832), oy + r * Math.sin(i / 60 * 6.2832)]); trait(q, '#fff', 2);
      for (i = bx; i < L + 4; i += 4) p.push([i, oy + r * Math.sin(a + (i - bx) / u * 0.9)]); var y = oy + r * Math.sin(a), px = ox + r * Math.cos(a); trait(p, BLEU, 4); fleche(ox, oy, px, y, JAUNE); trait([[px, y], [bx, y]], 'rgba(255,255,255,.55)', 1.5); rond(bx, y, 6, JAUNE);
    },
    // des billes tombent au hasard, et la même courbe revient toujours
    hasard: function (t) {
      var n = 13, w = Math.min(u, L / 15), sol = H - 8, g = L / 2 - n * w / 2, C = [1, 12, 66, 220, 495, 792, 924, 792, 495, 220, 66, 12, 1], k = Math.min(1, (t % 16) / 12), i, p = [], h = H * 0.62; quadrille(Math.round(L / 2), sol);
      for (i = 0; i < n; i++) { var e = C[i] / 924 * h * k * (1 + 0.16 * Math.sin(i * 7.3 + Math.floor(t / 16)) * (1 - k * 0.7)); x.fillStyle = 'rgba(88,196,221,.55)'; x.fillRect(g + i * w + 2, sol - e, w - 4, e); }
      for (i = -4; i <= 4; i += 0.1) p.push([L / 2 + i * w * 1.73, sol - h * k * Math.exp(-i * i / 2)]); trait(p, JAUNE, 4);
      if (k < 1) for (i = 0; i < 7; i++) { var z = (t * 0.55 + i / 7) % 1, s = i * 91 + Math.floor(t * 0.55 + i / 7) * 37, b = L / 2, j; for (j = 0; j < 12; j++) b += ((s * (j + 3) * 7919 >> 3) & 1 ? 0.5 : -0.5) * w * Math.min(1, Math.max(0, z * 12 - j)); rond(b, z * z * sol, 7, JAUNE); }
    },
    // la pente en un point : la tangente qui roule sur la courbe
    tangente: function (t) {
      var oy = Math.round(H * 0.62), ox = Math.round(L * 0.12), f = function (v) { return oy - u * (1.5 * Math.sin(v * 0.75) + 0.7 * Math.sin(v * 1.9 + 1)); }, d = function (v) { return -u * (1.125 * Math.cos(v * 0.75) + 1.33 * Math.cos(v * 1.9 + 1)); }, p = [], i, W = L / u, v = W / 2 + Math.sin(t * 0.32) * W * 0.4, a = v * u, b = f(v), s = d(v) / u, k = u * 2.3 / Math.sqrt(1 + s * s);
      quadrille(ox, oy); for (i = 0; i <= W; i += 0.06) p.push([i * u, f(i)]); x.beginPath(); x.moveTo(0, oy); for (i = 0; i <= v; i += 0.06) x.lineTo(i * u, f(i)); x.lineTo(a, oy); x.fillStyle = 'rgba(131,193,103,.28)'; x.fill(); trait(p, BLEU, 4); trait([[a - k, b - k * s], [a + k, b + k * s]], JAUNE, 4); trait([[a, b], [a, oy]], 'rgba(255,255,255,.55)', 1.5); rond(a, b, 7, '#fff');
    },
    // un réseau d'idées : ce qui touche un point passe à ses voisins
    reseau: function (t) {
      var P = [], n = Math.min(46, Math.round(L * H / (u * u * 3.2))), i, j; for (i = 0; i < n; i++) P.push([L * ((i * 0.618034) % 1) + u * 0.5 * Math.sin(t * 0.3 + i), H * ((i * 0.754878) % 1) + u * 0.5 * Math.cos(t * 0.24 + i * 2)]); var onde = (t * u * 1.6) % (Math.max(L, H) * 1.3), c0 = P[Math.floor(n / 2)];
      for (i = 0; i < n; i++) for (j = 0; j < i; j++) { var d = Math.hypot(P[i][0] - P[j][0], P[i][1] - P[j][1]); if (d < u * 3) trait([P[i], P[j]], 'rgba(88,196,221,' + (0.75 * (1 - d / u / 3)).toFixed(2) + ')', 2); }
      P.forEach(function (q) { var e = Math.abs(Math.hypot(q[0] - c0[0], q[1] - c0[1]) - onde) < u * 0.7; rond(q[0], q[1], e ? 9 : 5, e ? JAUNE : BLEU); });
    }
  };
  function taille() { var z = Math.min(1.5, window.devicePixelRatio || 1); L = innerWidth; H = innerHeight; u = Math.max(46, Math.min(84, Math.min(L, H) / 8)); c.width = L * z; c.height = H * z; x.setTransform(z, 0, 0, z, 0, 0); x.lineCap = x.lineJoin = 'round'; }
  // derrière un exercice, rien ne bouge : la toile ne vit qu'à l'accueil
  function visible() { if (document.hidden) return false; var e = document.body.getAttribute('data-ecran'), a = document.getElementById('accueil') || document.getElementById('monde'); return e ? e === 'accueil' : !a || !a.hidden && a.getClientRects().length > 0 && getComputedStyle(a).visibility !== 'hidden'; }
  function peindre(t) { x.clearRect(0, 0, L, H); DESSINS[sujet](t); }
  function vivre(m) { requestAnimationFrame(vivre); if (!debut) debut = m; if (vivre.saut = !vivre.saut) return; var v = visible(); if (v !== vivre.v) { vivre.v = v; c.style.visibility = v ? 'visible' : 'hidden'; } if (v) peindre((m - debut) / 1000); }
  function poser() { c = document.createElement('canvas'); c.id = 'ton-toile'; c.setAttribute('aria-hidden', 'true'); x = c.getContext('2d'); if (!x) return; document.body.insertBefore(c, document.body.firstChild); taille(); addEventListener('resize', function () { taille(); peindre(3); }); if (calme) peindre(3); else requestAnimationFrame(vivre); window.Ton = { sujet: sujet, peindre: peindre }; }
  if (document.body) poser(); else document.addEventListener('DOMContentLoaded', poser);
})();
