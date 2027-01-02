/* « C'est combien, en vrai ? » : on parie, on vérifie soi-même en réglant, puis on garde une comparaison. Les questions sont dans nombres-donnees.js.
 * Parier ne donne ni tort ni point ; vérifier jusqu'au bout en donne. Gardé sur l'appareil : mesures-v1-nombres { faits: { « haut0 »: 1 }, muet }. Tout est ouvert. */
(function () {
  'use strict';
  var F = window.Nombres.FAMILLES, M = window.Nombres.MESURES, J = window.Joueurs, CLE = 'mesures-v1-nombres', $ = function (i) { return document.getElementById(i); }, NS = 'http://www.w3.org/2000/svg';
  var E = (function () { try { var v = JSON.parse(localStorage.getItem(CLE)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } })(), faits = {}, muet = E.muet === true;
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'maths');      // the common style: letters, sizes and inks follow the age
  F.forEach(function (f) { [0, 1, 2].forEach(function (i) { if (E.faits && E.faits[f.id + i] === 1) faits[f.id + i] = 1; }); });
  function garder() { try { localStorage.setItem(CLE, JSON.stringify({ faits: faits, muet: muet })); } catch (e) { /* on joue sans mémoire */ } }
  var niv = (function () { try { var d = J && J.actif() && J.difficulte ? J.difficulte() : null; d = d === null || isNaN(d) ? 7 : +d; return d < 6.5 ? 0 : d < 10 ? 1 : 2; } catch (e) { return 1; } })();
  function typo(t) { return String(t).replace(/ ([!?:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3})/g, '$1\u202f'); }
  function nb(n) { return String(n).replace(/\B(?=(\d{3})+(?!\d))/g, '\u202f'); }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = typo(t); return e; }
  function bouton(c, t, f) { var b = el('button', c, t); b.type = 'button'; b.onclick = f; return b; }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }
  function taire() { try { speechSynthesis.cancel(); } catch (e) { /* pas de voix */ } }
  var dernier = ''; function dire(t) { taire(); if (muet) return; try { var u = new SpeechSynthesisUtterance(t.replace(/\u202f/g, '')), v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); u.lang = 'fr-FR'; u.rate = .95; if (v[0]) u.voice = v[0]; speechSynthesis.speak(u); } catch (e) { /* pas de voix */ } }
  function dit(t, muette) { dernier = t; $('dit').textContent = typo(t); $('dit').hidden = false; if (!muette) dire(t); }
  addEventListener('pagehide', taire); $('redire').onclick = function () { dire(dernier); };
  function majSon() { $('son').setAttribute('aria-pressed', muet); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); } majSon(); $('son').onclick = function () { muet = !muet; if (muet) taire(); garder(); majSon(); };

  /* ---------- les dessins : chacun tient dans une boîte de hauteur 100, les pieds en y = 0, centré en x = 0 ---------- */
  var T = ' stroke="#1d2b4f" stroke-width="2.500" stroke-linejoin="round" stroke-linecap="round"';
  var D = {
    enfant: '<path d="M-9 0V-34H9V0H2V-20H-2V0Z" fill="#2f6fb5"' + T + '/><path d="M-12-34Q-14-62 0-64Q14-62 12-34Z" fill="#e2654b"' + T + '/><path d="M-12-54L-20-36M12-54L20-36" fill="none"' + T + '/><path d="M-15-80Q-16-98 0-99Q16-98 15-80Q14-65 0-64Q-14-65-15-80Z" fill="#f2c29b"' + T + '/><path d="M-16-82Q-15-101 0-100Q15-101 16-82Q6-92-16-82Z" fill="#5a3a22"' + T + '/><circle cx="-5" cy="-77" r="1.800"/><circle cx="6" cy="-77" r="1.800"/><path d="M-4-71Q1-67 6-71" fill="none"' + T + '/>',
    girafe: '<image href="../jeu-3d-safari/images/girafe.webp" x="-32" y="-100" width="64" height="100" preserveAspectRatio="xMidYMax meet"/>',
    elephant: '<image href="../jeu-3d-safari/images/elephant.webp" x="-73" y="-100" width="146" height="100" preserveAspectRatio="xMidYMax meet"/>',
    tour: '<path d="M-26 0Q-9-26-6-46H6Q9-26 26 0H14Q9-13 0-13Q-9-13-14 0Z" fill="#9c6b3f"' + T + '/><path d="M-5-46L-2-90H2L5-46Z" fill="#b07c4b"' + T + '/><path d="M0-90V-100" fill="none"' + T + '/><path d="M-13-24H13M-7-46H7M-4-64H4" fill="none"' + T + '/>',
    everest: '<path d="M-78 0L-34-52L-22-44L0-100L20-60L32-68L80 0Z" fill="#7c86a8"' + T + '/><path d="M-12-70L0-100L16-68L7-74L1-64L-5-74Z" fill="#fff"' + T + '/>',
    chat: '<path d="M22-14Q46-20 40-52" fill="none" stroke="#e08a3c" stroke-width="9" stroke-linecap="round"/><path d="M-22 0Q-26-52 0-54Q26-52 24 0Z" fill="#f0a050"' + T + '/><path d="M-24-88L-20-62Q-22-46 0-45Q22-46 20-62L24-88L10-80H-10Z" fill="#f0a050"' + T + '/><circle cx="-8" cy="-66" r="2.500"/><circle cx="8" cy="-66" r="2.500"/><path d="M-4-57Q0-53 4-57" fill="none"' + T + '/>',
    baleine: '<path d="M-96-34Q-90-78-20-78Q40-78 66-46L96-66Q94-44 78-34Q90-24 96-6L62-22Q20 0-40-4Q-92-6-96-34Z" fill="#4b86b8"' + T + '/><path d="M-94-30Q-60-20-10-24Q-30-4-46-4Q-90-8-94-30Z" fill="#d7e8f3"' + T + '/><circle cx="-62" cy="-44" r="3.500"/><path d="M-10-26Q0-6 18-2Q18-18 8-28Z" fill="#3f749f"' + T + '/>'
  }; D.moi = D.enfant;
  function fig(id, x, y, h) { return '<g transform="translate(' + x.toFixed(2) + ' ' + y.toFixed(2) + ') scale(' + (h / 100).toFixed(4) + ')">' + D[id] + '</g>'; }
  function txt(x, y, s, t, a, c) { return '<text x="' + x + '" y="' + y + '" font-size="' + s + '" text-anchor="' + (a || 'middle') + '"' + (c ? ' style="fill:' + c + '"' : '') + '>' + typo(t) + '</text>'; }
  function peindre(s, w, h) { $('scene').innerHTML = '<svg viewBox="0 0 ' + w + ' ' + h + '" aria-hidden="true">' + s + '</svg>'; }
  function boite() { var r = $('scene').getBoundingClientRect(), k = 360 / Math.max(200, Math.min(r.width, 640)); return [Math.max(200, r.width) * k, Math.max(120, r.height) * k]; }
  var f = null, m = null, k = 0, V = 0, but = 0, sorte = '', pari = null, fini = false, alea = [], cible = 0, reste = [], depart = 0;

  var SCENE = {
    // les hauteurs : la même échelle des deux côtés, l'objet et la pile
    pile: function (w, h) {
      var sol = h - 34, H = Math.min(h - 34 - 52, m.o === 'everest' ? 1e4 : w * .56 / (m.o === 'girafe' ? .64 : .54)), u = M[m.u][0], o = M[m.o][0], plus = Math.max(o, V * u), px = H / plus, hu = u * px, s = '<rect width="' + w + '" height="' + h + '" fill="#d6ecf8"/><rect y="' + sol + '" width="' + w + '" height="34" fill="#a9cf8c"/>', i, n = Math.floor(V), l = Math.max(9, Math.min(46, hu * .5)), x = w * .27, y;
      s += fig(m.o, w * .7, sol, o * px); if (hu >= 6) for (i = 0; i < n; i++) s += fig(m.u, x, sol - i * hu, hu); else s += '<rect x="' + (x - l / 2) + '" y="' + (sol - n * hu) + '" width="' + l + '" height="' + n * hu + '" fill="#e2a24b" stroke="#1d2b4f" stroke-width="2"/>';
      y = sol - n * hu; s += '<path d="M' + (x - 34) + ' ' + y + 'H' + (w * .7 + 30) + '" stroke="#b83a30" stroke-width="2.500" stroke-dasharray="7 6"/>' + txt(x, h - 10, 20, nb(n) + ' ' + M[m.u][n > 1 ? 2 : 1]) + txt(w * .7, h - 10, 20, M[m.o][1]); return s;
    },
    // les poids : une vraie bascule, qui penche du côté lourd
    balance: function (w, h) {
      var n = Math.floor(V), d = (n * M[m.u][0] - M[m.o][0]) / M[m.o][0], a = Math.max(-1, Math.min(1, d * 1.6)) * 13, cx = w / 2, sol = h - 40, bras = Math.min(w * .3, h * .55), cy = Math.max(h * .42, sol - 150), s = '<rect width="' + w + '" height="' + h + '" fill="#e7eefb"/><rect y="' + sol + '" width="' + w + '" height="40" fill="#cfa970"/>', dy = Math.sin(a * Math.PI / 180) * bras, g = [cx - bras, cy - dy], r = [cx + bras, cy + dy], P = Math.min(bras * .86, 96), ht = Math.max(34, Math.min(cy - 40, sol - cy, P * 1.1)), vus = Math.min(n, 60), col = Math.ceil(Math.sqrt(vus * 1.7)) || 1, i, c = Math.min(P * 1.7 / col, 34);
      s += '<path d="M' + cx + ' ' + (cy - 4) + 'V' + sol + '" stroke="#6b4a26" stroke-width="12"/><path d="M' + (cx - 46) + ' ' + sol + 'H' + (cx + 46) + '" stroke="#6b4a26" stroke-width="14" stroke-linecap="round"/><path d="M' + g[0] + ' ' + g[1] + 'L' + r[0] + ' ' + r[1] + '" stroke="#8a6236" stroke-width="10" stroke-linecap="round"/><circle cx="' + cx + '" cy="' + cy + '" r="10" fill="#e9b73a"' + T + '/>';
      [g, r].forEach(function (p) { s += '<path d="M' + (p[0] - P) + ' ' + p[1] + 'H' + (p[0] + P) + 'Q' + p[0] + ' ' + (p[1] + 34) + ' ' + (p[0] - P) + ' ' + p[1] + 'Z" fill="#e9b73a"' + T + '/>'; });
      for (i = 0; i < vus; i++) s += fig(m.u, g[0] + ((i % col) - (Math.min(col, vus - Math.floor(i / col) * col) - 1) / 2) * c, g[1] - Math.floor(i / col) * c * .82, Math.min(c * (m.u === 'elephant' ? .72 : 1.15), ht));
      s += fig(m.o, r[0], r[1], m.o === 'baleine' ? P : m.o === 'elephant' ? Math.min(P * 1.3, ht * 1.2) : ht); s += txt(g[0], h - 13, 19, nb(n) + ' ' + M[m.u][n > 1 ? 2 : 1]) + txt(r[0], h - 13, 19, M[m.o][1]); if (n > vus) s += txt(Math.max(66, g[0]), Math.max(20, g[1] - Math.ceil(vus / col) * c * .82 - 14), 17, '… et ' + nb(n - vus) + ' autres'); return s;
    },
    // les grands nombres : à chaque barreau, dix fois plus
    echelle: function (w, h) {
      var n = m.but + 1, saut = fini && (h - 20) / n < 30 ? 3 : 1, pas = (h - 20) / (m.but / saut + 1), i, s = '<rect width="' + w + '" height="' + h + '" fill="#efe6fa"/>', y, t = Math.min(20, pas * .4), L = w < 420;
      for (i = 0; i < n; i += saut) { y = h - 10 - (i / saut + 1) * pas; s += '<rect x="10" y="' + (y + 2) + '" width="' + (w - 20) + '" height="' + (pas - 4) + '" rx="' + Math.min(13, pas / 3) + '" fill="' + (i > V ? 'rgba(255,255,255,.45)' : i === V ? '#ffd873' : '#fff') + '"/>'; if (i <= V) { s += txt(20, y + pas / 2 + t * .34, t, nb(Math.pow(10, i)), 'start'); s += deux(w - 20, y + pas / 2, t * .88, f.barreaux[i], pas, L); } }
      return s;
    },
    horloge: function (w, h) {
      var r = Math.min(w, h) / 2 - 26, cx = w / 2, cy = h / 2, n = Math.floor(V), i, s = '<rect width="' + w + '" height="' + h + '" fill="#e3f3e8"/><circle cx="' + cx + '" cy="' + cy + '" r="' + (r + 9) + '" fill="#fff"' + T + '/>', C = ['#e2654b', '#f3b63f', '#3f9b6c', '#4b8fd6'];
      function p(a, q) { a = a * Math.PI / 30 - Math.PI / 2; return (cx + Math.cos(a) * q).toFixed(1) + ' ' + (cy + Math.sin(a) * q).toFixed(1); }
      for (i = 0; i < n; i++) s += '<path d="M' + cx + ' ' + cy + 'L' + p(i * 3, i < 20 ? r : r * .5) + 'A' + (i < 20 ? r : r * .5) + ' ' + (i < 20 ? r : r * .5) + ' 0 0 1 ' + p(i * 3 + 3, i < 20 ? r : r * .5) + 'Z" fill="' + C[i % 4] + '" stroke="#fff" stroke-width="2"/>';
      for (i = 0; i < 12; i++) s += '<path d="M' + p(i * 5, r - 8) + 'L' + p(i * 5, r + 5) + '"' + T + '/>'; return s + '<circle cx="' + cx + '" cy="' + cy + '" r="' + r * .36 + '" fill="#fff"' + T + '/>' + txt(cx, cy - 2, r * .2, nb(n * 3) + ' min') + txt(cx, cy + r * .15, r * .105, n + (n > 1 ? ' chansons' : ' chanson'));
    },
    ligne: function (w, h) {
      var y = h * .55, g = 26, L = w - 52, x = g + V / m.fin * L, s = '<rect width="' + w + '" height="' + h + '" fill="#e7f3fb"/><path d="M' + g + ' ' + y + 'H' + (g + L) + '" stroke="#1d2b4f" stroke-width="7" stroke-linecap="round"/><path d="M' + g + ' ' + (y - 17) + 'v34M' + (g + L) + ' ' + (y - 17) + 'v34" stroke="#1d2b4f" stroke-width="5" stroke-linecap="round"/>' + txt(g - 8, y + 46, 21, '0', 'start') + txt(g + L + 12, y + 46, 21, nb(m.fin), 'end');
      s += '<path d="M' + x + ' ' + (y - 6) + 'l-15-26h30z" fill="#b83a30"' + T + '/>' + txt(Math.max(50, Math.min(w - 50, x)), y - 42, 27, pari === null ? nb(cible) + ' ?' : nb(Math.round(V)), 'middle', '#b83a30');
      if (pari !== null) { var q = g + cible / m.fin * L, i; for (i = 1; i < 4; i++) s += '<path d="M' + (g + L * i / 4) + ' ' + (y - 11) + 'v22" stroke="#7a86a5" stroke-width="3"/>'; s += '<circle cx="' + q + '" cy="' + y + '" r="11" fill="#2f8f4a" stroke="#fff" stroke-width="4"/><path d="M' + q + ' ' + (y + 12) + 'V' + (y + 64) + '" stroke="#2f8f4a" stroke-width="3"/>' + txt(Math.max(56, Math.min(w - 56, q)), y + 90, 27, nb(cible), 'middle', '#2f7a40'); } return s;
    },
    foule: function (w, h) {
      var n = cible, c = Math.sqrt(w * h / n) * .92, col = Math.max(1, Math.round((w - 16) / c)), lig = Math.ceil(n / col), dx = (w - 16) / col, dy = (h - 16) / lig, i, x, y, r = Math.min(dx, dy) * .34, s = '<rect width="' + w + '" height="' + h + '" fill="#d6ecf8"/>';
      for (i = 0; i < n; i++) { x = 8 + (i % col + .5 + (alea[2 * i] - .5) * .5) * dx; y = 8 + (lig - Math.floor(i / col) - .5 + (alea[2 * i + 1] - .5) * .5) * dy; var bleu = pari === null ? i % col < col && i < m.bloc : Math.floor(i / m.bloc) % 2 === 0; s += '<path d="M' + (x - r * 1.4).toFixed(1) + ' ' + (y - r * .5).toFixed(1) + 'Q' + (x - r * .6).toFixed(1) + ' ' + (y - r * 1.2).toFixed(1) + ' ' + x.toFixed(1) + ' ' + y.toFixed(1) + 'Q' + (x + r * .6).toFixed(1) + ' ' + (y - r * 1.2).toFixed(1) + ' ' + (x + r * 1.4).toFixed(1) + ' ' + (y - r * .5).toFixed(1) + '" fill="none" stroke="' + (bleu ? '#1c5fa8' : '#6a5a4a') + '" stroke-width="' + Math.max(1.6, r * .42).toFixed(1) + '" stroke-linecap="round" stroke-linejoin="round"/>'; } return s;
    },
    attendre: function (w, h) {
      var cx = w / 2, cy = h / 2, r = Math.min(w, h) * .3, s = '<rect width="' + w + '" height="' + h + '" fill="' + (depart ? '#2a2440' : '#e9e2f7') + '"/>'; if (depart) return s + '<circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="#4a4170"/><path d="M' + (cx - r * .5) + ' ' + (cy - r * .1) + 'q' + r * .16 + ' ' + r * .16 + ' ' + r * .32 + ' 0M' + (cx + r * .18) + ' ' + (cy - r * .1) + 'q' + r * .16 + ' ' + r * .16 + ' ' + r * .32 + ' 0M' + (cx - r * .2) + ' ' + (cy + r * .35) + 'q' + r * .2 + ' ' + r * .18 + ' ' + r * .4 + ' 0" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round"/>';
      if (pari === null) return s + '<circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="#fff"' + T + '/>' + txt(cx, cy + r * .2, r * .62, m.s + ' s');
      var L = w - 60, mx = Math.max(pari, m.s) * 1.05; function barre(y, v, t, c) { return '<rect x="30" y="' + y + '" width="' + Math.max(8, L * v / mx) + '" height="' + h * .13 + '" rx="12" fill="' + c + '"' + T + '/>' + txt(32, y - 9, 20, t, 'start'); } return s + barre(h * .26, m.s, 'Sur la montre : ' + m.s + ' secondes', '#3f9b6c') + barre(h * .62, pari, 'Dans ta tête : ' + pari.toFixed(1).replace('.', ',') + ' secondes', '#e2a24b');
    }
  };
  // un texte à droite, sur une ou deux lignes selon la place
  function deux(x, y, t, s, pas, etroit) { if (window.Langues) s = window.Langues.t(s); var l = [s], max = etroit ? 25 : 60; if (s.length > max && pas > t * 2.1) { var c = s.lastIndexOf(' ', Math.ceil(s.length / 2) + 4); l = [s.slice(0, c), s.slice(c + 1)]; } if (s.length > max && l.length < 2) t *= max / s.length; return l.map(function (q, i) { return txt(x, y + t * .34 + (i - (l.length - 1) / 2) * t * 1.05, t, q, 'end').replace('<text', '<text translate="no"'); }).join(''); }
  function scene() { if (!f) return; var b = boite(); peindre(SCENE[sorte](b[0], b[1]), b[0], b[1]); }
  if (window.ResizeObserver) new ResizeObserver(scene).observe($('scene')); addEventListener('resize', scene);

  /* ---------- l'accueil ---------- */
  function conseil() { return F.filter(function (y) { return !faits[y.id + niv]; })[0] || F.filter(function (y) { return !(faits[y.id + 0] && faits[y.id + 1] && faits[y.id + 2]); })[0] || null; }
  var ICONE = { haut: fig('girafe', 60, 100, 96) + fig('enfant', 102, 100, 19), lourd: fig('elephant', 72, 98, 78), papier: '<g fill="#fff"' + T + '>' + [0, 1, 2, 3, 4, 5, 6].map(function (i) { return '<path d="M' + (36 + i % 2 * 4) + ' ' + (92 - i * 12) + 'h68l-12-12h-68z"/>'; }).join('') + '</g>', temps: '<circle cx="70" cy="52" r="42" fill="#fff"' + T + '/><path d="M70 52V24M70 52L90 62"' + T + '/>', ligne: '<path d="M10 62H130M10 48v28M130 48v28" fill="none" stroke="#1d2b4f" stroke-width="6" stroke-linecap="round"/><path d="M48 56l-13-24h26z" fill="#b83a30"' + T + '/>', foule: [0, 1, 2, 3, 4, 5, 6, 7, 8].map(function (i) { var x = 26 + i % 3 * 42, y = 28 + Math.floor(i / 3) * 28; return '<path d="M' + (x - 13) + ' ' + (y - 5) + 'q7-7 13 5q6-12 13-5" fill="none" stroke="' + (i < 3 ? '#1c5fa8' : '#6a5a4a') + '" stroke-width="4.500" stroke-linecap="round"/>'; }).join(''), minute: '<circle cx="70" cy="56" r="38" fill="#ffd873"' + T + '/><path d="M52 54q6 6 12 0M76 54q6 6 12 0M60 72q10 8 20 0" fill="none"' + T + '/>' };
  function accueil() {
    f = null; taire(); document.body.dataset.ecran = 'accueil'; $('retour').hidden = false; $('maison').hidden = true; $('titre').textContent = typo('C’est combien, en vrai ?'); history.replaceState(null, '', location.pathname + location.search); var z = $('outils'), t = el('div', 'tuiles'), c = conseil(); z.textContent = '';
    F.forEach(function (y) { var b = bouton(y === c ? 'ici' : '', '', function () { ouvrir(y.id); }), n = [0, 1, 2].filter(function (i) { return faits[y.id + i]; }).length; b.dataset.id = y.id; b.innerHTML = '<svg viewBox="0 0 140 104" aria-hidden="true">' + ICONE[y.id] + '</svg>'; b.appendChild(el('span', '', y.nom)); var i = el('i', '', '●'.repeat(n) + '○'.repeat(3 - n)); i.setAttribute('aria-label', n + ' sur 3'); b.appendChild(i); t.appendChild(b); }); z.appendChild(t); dit('Un nombre tout seul ne dit rien. Compare-le, et tu le sens ! Choisis une question.');
  }
  $('maison').onclick = accueil;

  /* ---------- une question ---------- */
  function ouvrir(id, marche) {
    f = F.filter(function (y) { return y.id === id; })[0]; if (!f) return accueil(); k = marche === undefined ? (faits[id + niv] ? [0, 1, 2].filter(function (i) { return !faits[id + i]; })[0] : niv) : marche; if (k === undefined) k = niv; m = f.marches[k]; sorte = window.Nombres.sorte(f, m); but = window.Nombres.but(f, m); pari = null; fini = false; V = 0; depart = 0; reste = [];
    document.body.dataset.ecran = 'question'; $('retour').hidden = true; $('maison').hidden = false; $('titre').textContent = typo(f.nom); history.replaceState(null, '', '#' + id); ({ ligne: ligne, foule: foule, attendre: attendre })[sorte] ? ({ ligne: ligne, foule: foule, attendre: attendre })[sorte]() : parier();
  }
  function parier() {
    var z = $('outils'), c = el('div', 'choix' + (m.choix.some(function (t) { return t.length > 12; }) ? ' long' : '')); z.textContent = ''; V = sorte === 'echelle' ? 0 : 1;
    melange(m.choix.map(function (t, i) { return [t, i]; })).forEach(function (q) { var b = bouton('b', q[0], function () { pari = q[1]; verifier(q[0]); }); b.dataset.i = q[1]; c.appendChild(b); }); z.appendChild(c); dit(m.q + ' Dis ton idée, on va vérifier.'); scene();
  }
  function curseur(max, pas, nom, bouge) {
    var g = el('div', 'regle'), i = el('input'), a = bouton('b', '−', function () { va(V - pas); }), b = bouton('b', '+', function () { va(V + pas); }); function va(v) { V = Math.max(+i.min, Math.min(max, v)); i.value = V; scene(); bouge(); }
    i.type = 'range'; i.min = sorte === 'echelle' || sorte === 'ligne' || sorte === 'foule' ? 0 : 1; i.max = max; i.step = 1; i.value = V; i.id = 'curseur'; i.setAttribute('aria-label', nom); i.oninput = function () { va(+i.value); }; a.setAttribute('aria-label', 'Moins'); b.setAttribute('aria-label', 'Plus'); g.appendChild(a); g.appendChild(i); g.appendChild(b); return g;
  }
  function verifier(idee) {
    var z = $('outils'), ech = sorte === 'echelle', juge = false, ok = bouton('b fort', ech ? 'J’y suis !' : 'C’est pareil !', function () {
      var tol = ech ? 0 : Math.max(.5, but * .04); if (Math.abs(V - but) <= tol) { V = but; return finir((pari === 0 ? 'Ton idée était la bonne ! ' : 'Tu disais « ' + idee.charAt(0).toLowerCase() + idee.slice(1) + ' ». ') + m.dit, true); }
      juge = true; dit(ech ? (V < but ? 'Pas encore : il en faut ' + nb(Math.pow(10, but)) + '.' : 'C’est trop.') : V < but ? (sorte === 'balance' ? 'Ça penche encore de l’autre côté. Il en faut plus.' : 'Pas encore. Il en faut plus.') : (sorte === 'balance' ? 'Maintenant ça penche trop. Il en faut moins.' : 'C’est trop. Il en faut moins.'));
    }); z.textContent = ''; z.appendChild(curseur(ech ? m.but : m.max, 1, ech ? 'Dix fois plus à chaque pas' : 'Combien', function () { if (juge) { juge = false; dit('Règle, puis touche « ' + ok.textContent + ' »', true); } })); z.appendChild(ok); V = ech ? 0 : 1; scene();
    dit(ech ? 'Vérifie : monte barreau par barreau. À chaque barreau, dix fois plus.' : 'Vérifie : fais glisser le bouton rouge jusqu’à ce que ce soit pareil.');
  }
  function entre(a, b) { return a + Math.floor(Math.random() * (b - a + 1)); }
  function ligne() {
    var z = $('outils'), l = reste.length ? reste : reste = melange(m.liste).slice(0, 3); cible = l[0]; pari = null; V = m.fin / 2; z.textContent = ''; z.appendChild(curseur(m.fin, m.fin / 20 >= 1 ? Math.max(1, m.fin / 100) : 1, 'La place du nombre', function () {}));
    z.appendChild(bouton('b fort', 'Il est là', function () { pari = V; var e = Math.abs(V - cible) / m.fin, bien = e <= .08; reste.shift(); scene(); try { if (J && J.actif()) J.resultat(bien); } catch (x) { /* sans joueur */ } var t = e < .02 ? 'Pile dessus !' : bien ? 'Tout près !' : cible < V ? 'Il est plus près de zéro. Le rond vert est à sa place.' : 'Il est plus loin de zéro. Le rond vert est à sa place.'; if (!reste.length) return finir(t); z.textContent = ''; dit(t); z.appendChild(bouton('b fort', 'Un autre nombre', ligne)); })); scene(); dit(m.q + ' ' + nb(cible) + ' ?');
  }
  function foule() {
    var z = $('outils'), i; cible = entre(m.de, m.a); alea = []; for (i = 0; i < 2 * cible; i++) alea.push(Math.random()); pari = null; V = m.bloc; var o = el('div', 'garde'), max = Math.ceil(m.a * 1.4 / m.bloc) * m.bloc; o.style.textAlign = 'center'; o.style.fontSize = '26px'; function maj() { o.textContent = nb(V); } maj(); z.textContent = ''; z.appendChild(o); z.appendChild(curseur(max, Math.max(1, Math.round(m.bloc / 5)), 'Combien', maj));
    z.appendChild(bouton('b fort', 'Je dis ce nombre', function () { pari = V; var e = Math.abs(V - cible) / cible; try { if (J && J.actif()) J.resultat(e <= .3); } catch (x) { /* sans joueur */ } scene(); finir((e < .1 ? 'Quel œil ! ' : e <= .3 ? 'Bien vu, tu es près. ' : V < cible ? 'Il y en a plus. ' : 'Il y en a moins. ') + 'Il y a ' + nb(cible) + ' oiseaux, et tu as dit ' + nb(V) + '. Maintenant, chaque paquet de ' + m.bloc + ' a sa couleur.'); })); scene(); dit(m.q);
  }
  function attendre() {
    var z = $('outils'), b; z.textContent = ''; b = bouton('b fort', 'Je pars', function () { if (!depart) { taire(); depart = performance.now(); b.textContent = 'Maintenant !'; $('dit').textContent = 'Chut… compte dans ta tête.'; return scene(); } var t = (performance.now() - depart) / 1000; if (t < 1) return; depart = 0; pari = Math.round(t * 10) / 10; var e = Math.abs(t - m.s) / m.s; scene(); finir((e < .1 ? 'Incroyable, presque pile ! ' : e < .3 ? 'Tout près ! ' : t < m.s ? 'Un peu trop tôt : le temps te semblait long. ' : 'Un peu trop tard : tu comptes lentement. ') + 'Tu as attendu ' + pari.toFixed(1).replace('.', ',') + ' secondes.', true); }); b.id = 'chrono'; z.appendChild(b); scene(); dit(m.q);
  }
  function finir(t, point) {
    fini = true; faits[f.id + k] = 1; garder(); if (point) try { if (J && J.actif()) J.resultat(true); } catch (e) { /* sans joueur */ }
    var z = $('outils'), g = el('div', 'garde'), v = el('div', 'vrai'), p = el('div', 'paire'), c, F0 = f, K = k; z.textContent = ''; scene(); g.innerHTML = '<b>À garder. </b>'; g.appendChild(document.createTextNode(typo(m.garde))); v.innerHTML = '<b>En vrai. </b>'; v.appendChild(document.createTextNode(typo(m.vrai))); z.appendChild(g); z.appendChild(v);
    if (sorte === 'foule' || sorte === 'attendre') p.appendChild(bouton('b', 'Encore', function () { ouvrir(F0.id, K); })); else p.appendChild(bouton('b', 'Les questions', accueil)); if (k < 2) p.appendChild(bouton('b fort', 'Plus loin', function () { ouvrir(F0.id, K + 1); })); else { c = conseil(); p.appendChild(bouton('b fort', c ? 'Une autre' : 'Terminé', function () { if (c) ouvrir(c.id); else accueil(); })); } z.appendChild(p); dit(t);
  }
  addEventListener('hashchange', function () { var h = location.hash.slice(1); if (h && (!f || f.id !== h)) ouvrir(h); });
  window.PageNombres = { etat: function () { return { id: f && f.id, k: k, sorte: sorte, but: but, cible: cible, V: V, pari: pari, fini: fini, faits: faits }; }, ouvrir: ouvrir };
  if (F.some(function (y) { return '#' + y.id === location.hash; })) ouvrir(location.hash.slice(1)); else accueil();
})();
