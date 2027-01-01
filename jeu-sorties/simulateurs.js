/* Les trois « essaie ici » : le mur (grimpe.js), la ville sans… (donnees.js), le carrefour (feux.js). Chacun reçoit o : { P la page, c la couleur du joueur, dire, reussi(code), fait(code), juste(oui), suite() } et rend une fonction qui l'arrête. */
(function (R) {
  'use strict';
  var E = '#26304a', VITE = /[?&]presse/.test(location.search);
  function fin1(t) { return t.replace(/ ([?!:;])/g, '\u00a0$1'); }
  function bouton(z, s) { return z.querySelector(s); }

  function montrer(z) { var b = bouton(z, '[aria-pressed="true"]'); if (b) z.scrollLeft = b.offsetLeft - z.offsetLeft - 20; }

  /* ---------- le mur ---------- */
  var TAILLE = { bac: 1.25, prise: 0.95, pied: 0.62 }, NOMS = ['ta main gauche', 'ta main droite', 'ton pied gauche', 'ton pied droit'];
  function forme(q, c, k) { var a = (k * 47) % 60 - 30, t = TAILLE[q[2]]; return '<g transform="translate(' + q[0] + ' ' + q[1] + ') rotate(' + a + ') scale(' + t + ')"><path d="M-14 3Q-16-9 0-11Q16-9 14 3Q9 12-2 11Q-12 11-14 3Z" fill="' + c + '" stroke="' + E + '" stroke-width="' + 3 / t + '"/><path d="M-6-4Q0-8 7-4" stroke="#fff" stroke-opacity=".65" stroke-width="3" fill="none"/></g>'; }
  function plie(a, b, L, s) { var dx = b[0] - a[0], dy = b[1] - a[1], l = Math.max(1, Math.hypot(dx, dy)), h = Math.sqrt(Math.max(0, L * L / 4 - l * l / 4)); return [(a[0] + b[0]) / 2 - dy / l * h * s, (a[1] + b[1]) / 2 + dx / l * h * s]; }
  function membre(a, m, b, c, w) { var d = 'M' + a.join(' ') + 'L' + m.join(' ') + 'L' + b.join(' '); return '<path d="' + d + '" stroke="' + E + '" stroke-width="' + (w + 5) + '"/><path d="' + d + '" stroke="' + c + '" stroke-width="' + w + '"/>'; }
  function grimpeur(b, p, c, vers, fatigue) {
    var G = R.Grimpe, x = b.x, y = b.y, h = y - G.TORSE, s = '';
    [2, 3].forEach(function (i) { var k = i % 2 ? 1 : -1, a = [x + k * 9, y]; s += membre(a, plie(a, p[i], G.JAMBE + 2, k > 0 ? 1 : -1), p[i], '#3d5a99', 12) + '<ellipse cx="' + p[i][0] + '" cy="' + (p[i][1] + 1) + '" rx="10" ry="7" fill="' + E + '"/>'; });
    s += '<path d="M' + (x - 17) + ' ' + (h - 4) + 'Q' + x + ' ' + (h - 13) + ' ' + (x + 17) + ' ' + (h - 4) + 'L' + (x + 13) + ' ' + (y + 6) + 'H' + (x - 13) + 'Z" fill="' + c + '" stroke="' + E + '" stroke-width="3.500"/><path d="M' + (x - 14) + ' ' + y + 'H' + (x + 14) + '" stroke="#f3b63f" stroke-width="6"/>';
    [0, 1].forEach(function (i) { var k = i ? 1 : -1, a = [x + k * 15, h]; s += membre(a, plie(a, p[i], G.BRAS + 2, k > 0 ? 1 : -1), p[i], '#f2c39b', 8) + '<circle cx="' + p[i][0] + '" cy="' + p[i][1] + '" r="7" fill="#f2c39b" stroke="' + E + '" stroke-width="3"/>'; });
    var t = Math.max(-6, Math.min(6, vers || 0)), v = h - 26; s += '<circle cx="' + x + '" cy="' + v + '" r="19" fill="#f2c39b" stroke="' + E + '" stroke-width="3.500"/><path d="M' + (x - 21) + ' ' + (v - 2) + 'Q' + (x - 21) + ' ' + (v - 25) + ' ' + x + ' ' + (v - 25) + 'Q' + (x + 21) + ' ' + (v - 25) + ' ' + (x + 21) + ' ' + (v - 2) + 'Z" fill="#fff" stroke="' + E + '" stroke-width="3.500"/><circle cx="' + (x - 6 + t) + '" cy="' + (v + 4) + '" r="2.600" fill="' + E + '"/><circle cx="' + (x + 6 + t) + '" cy="' + (v + 4) + '" r="2.600" fill="' + E + '"/><path d="M' + (x - 5 + t) + ' ' + (v + 11) + 'q5 ' + (fatigue ? '-4' : '4') + ' 10 0" stroke="' + E + '" stroke-width="2.500"/>'; return s;
  }
  function mur(o) {
    var G = R.Grimpe, m, c, force, chute = 0, vue, but = null, membreAide = 0, anim = 0, coup = 0, bloque = false, dernier = 0, Z = o.P;
    var rang = G.MURS.filter(function (x) { return !o.fait('escalade/' + x.i); })[0] || G.MURS[G.MURS.length - 1];
    Z.innerHTML = '<div class="jeu"><div class="vue" id="vue"></div><div class="cote"><div class="murs" role="group" aria-label="Choisir un mur"></div><p class="phrase" id="mot"></p><div><b>La force de tes bras</b><div class="jauge" role="img" aria-label="La force de tes bras"><i id="force"></i></div></div><div class="rang"><button type="button" class="c-bouton second gros" id="repos">Secouer mes bras</button><button type="button" class="c-bouton second gros" id="aide">Montre-moi</button><button type="button" class="c-bouton second gros" id="bas">Redescendre</button></div></div></div>';
    function mot(t, parle) { bouton(Z, '#mot').textContent = fin1(t); if (parle !== 0) o.dire(t); }
    function boutons() { var z = bouton(Z, '.murs'); z.innerHTML = G.MURS.map(function (x) { return '<button type="button" data-m="' + x.i + '" aria-pressed="' + (x === m) + '"' + (o.fait('escalade/' + x.i) ? ' class="fait"' : '') + '>' + x.n + '</button>'; }).join(''); [].forEach.call(z.children, function (b) { b.onclick = function () { mur0(G.MURS.filter(function (x) { return x.i === b.dataset.m; })[0]); }; }); }
    function choisir(x) { m = x; boutons(); montrer(bouton(Z, '.murs')); depart(); mot(m.dit); }
    function depart() { c = m.depart.slice(); force = m.bras; but = null; bloque = false; coup = 0; vue = null; peindre(); }
    function possibles() { var l = []; for (var k = 0; k < m.p.length; k++) if (c.indexOf(k) < 0 || m.p[k][2] === 'bac') { var x = G.choisir(m, c, k); if (x && c.indexOf(k) < 0) l.push(k); } return l; }
    function pose(n, f) { var a = positions(), z = n.map(function (k) { return m.p[k]; }), b0 = G.corps(m, c), b1 = G.corps(m, n), t0 = performance.now(), d = VITE ? 1 : 260; c = n; cancelAnimationFrame(anim); (function pas(t) { var u = Math.min(1, Math.max(0, (t - t0) / d)), e = u * u * (3 - 2 * u); peindre({ x: b0.x + (b1.x - b0.x) * e, y: b0.y + (b1.y - b0.y) * e }, a.map(function (q, i) { return [q[0] + (z[i][0] - q[0]) * e, q[1] + (z[i][1] - q[1]) * e - (q !== z[i] && (q[0] !== z[i][0] || q[1] !== z[i][1]) ? Math.sin(u * 3.14) * 6 : 0)]; })); if (u < 1) anim = requestAnimationFrame(pas); else { peindre(); if (f) f(); } })(t0); }
    function positions() { return c.map(function (k) { return [m.p[k][0], m.p[k][1]]; }); }
    function peindre(b, p) {
      var z = bouton(Z, '#vue'); if (!z) return; b = b || G.corps(m, c); p = p || positions(); var W = z.clientWidth || 500, H = z.clientHeight || 500, s = Math.max(H / m.h, Math.min(0.8, W / m.w)), vh = H / s, vw = W / s, cy = vh >= m.h ? (m.h - vh) / 2 : Math.max(0, Math.min(m.h - vh, b.y - vh * 0.58)), x0 = (m.w - vw) / 2, x1; if (but !== null && vh < m.h) cy = Math.max(m.p[but][1] + 44 - vh, Math.min(m.p[but][1] - 44, cy)); x1 = x0 + vw; var l = G.charge(m, c, b), pos = p === undefined ? [] : possibles(), g = Math.min(p[2][0], p[3][0]), d = Math.max(p[2][0], p[3][0]), bon = b.x > g - 6 && b.x < d + 6, bas = Math.max(p[2][1], p[3][1]) + 16, F = '';
      for (var i = 0; i < 26; i++) { var fx = x0 + (i * 137.500 % vw), fy = (i * 211) % m.h; if (m.poteau || m.p.some(function (q) { return Math.hypot(q[0] - fx, q[1] - fy) < 46; })) continue; F += '<g opacity=".28">' + forme([fx, fy, i % 3 ? 'pied' : 'prise'], ['#8aa0bd', '#b59fc9', '#9bbfa9'][i % 3], i) + '</g>'; }
      z.innerHTML = '<svg viewBox="' + [x0, cy, vw, vh].join(' ') + '" fill="none" stroke-linecap="round" stroke-linejoin="round" role="img" aria-label="Le mur et ton personnage">'
        + '<rect x="' + x0 + '" y="' + Math.min(cy, 0) + '" width="' + vw + '" height="' + (m.h + vh) + '" fill="' + (m.dev > 0.4 ? '#cdbfe0' : '#dfe8f3') + '"/>' + (m.poteau ? '<rect x="96" y="-60" width="108" height="' + (m.h + 60) + '" rx="10" fill="#f7efe0" stroke="' + E + '" stroke-width="4"/><path d="M172-60V' + m.h + '" stroke="#e3d5bb" stroke-width="40"/>' : '<path d="M' + x0 + ' 0L' + (x0 + vw * 0.42) + ' 0L' + (x0 + vw * 0.25) + ' ' + m.h + 'H' + x0 + 'ZM' + (x0 + vw * 0.8) + ' 0H' + x1 + 'V' + m.h + 'H' + (x0 + vw * 0.6) + 'Z" fill="#1d2c5012"/>') + F
        + '<rect x="' + x0 + '" y="' + (m.h - 22) + '" width="' + vw + '" height="' + vh + '" fill="#4f79b8"/>'
        + (m.dev > 0.4 ? '<g transform="translate(' + (x0 + 34) + ' ' + (cy + 70) + ')"><path d="M-6 26L18-30M-22 26H30" stroke="' + E + '" stroke-width="5"/></g>' : '')
        + '<path d="M' + m.p[m.fin][0] + ' -80L' + b.x + ' ' + (b.y - 2) + '" stroke="#3f9b6c" stroke-width="4"/>'
        + m.p.map(function (q, k) { var on = pos.indexOf(k) >= 0; return (on || k === but ? '<circle cx="' + q[0] + '" cy="' + q[1] + '" r="' + (k === but ? 27 : 22) + '" fill="' + (k === but ? '#ffd45c' : '#ffffff') + '" opacity="' + (k === but ? 1 : 0.85) + '"' + (k === but ? ' class="appel"' : '') + '/>' : '') + forme(q, m.c, k) + (k === m.fin ? '<path d="M' + q[0] + ' ' + (q[1] - 12) + 'v-26l24 8-24 9" fill="#ffd45c" stroke="' + E + '" stroke-width="3.500"/>' : ''); }).join('')
        + '<path d="M' + (g - 6) + ' ' + bas + 'H' + (d + 6) + '" stroke="' + (bon ? '#2e9a4b' : '#e2654b') + '" stroke-width="8"/><path d="M' + b.x + ' ' + b.y + 'V' + bas + '" stroke="' + (bon ? '#2e9a4b' : '#e2654b') + '" stroke-width="4" stroke-dasharray="6 8"/>'
        + grimpeur(b, p, o.c, but === null ? 0 : (m.p[but][0] - b.x) / 8, force < 30) + '</svg>';
      var j = bouton(Z, '#force'); j.style.width = Math.max(0, force / m.bras * 100) + '%'; j.className = force < m.bras * 0.35 ? 'bas' : ''; z._l = l; var rep = bouton(Z, '#repos'); if (rep) rep.disabled = !(l < 0.3 && [0, 1].every(function (i) { return m.p[c[i]][2] === 'bac'; }) && force < m.bras);
    }
    function touche(e) {
      if (bloque) return; var svg = bouton(Z, '#vue svg'), r = svg.getBoundingClientRect(), v = svg.viewBox.baseVal, x = v.x + (e.clientX - r.left) / r.width * v.width, y = v.y + (e.clientY - r.top) / r.height * v.height, k = -1, best = 46; m.p.forEach(function (q, i) { var l = Math.hypot(q[0] - x, q[1] - y); if (l < best) { best = l; k = i; } }); if (k >= 0) aller(k);
    }
    function aller(k) {
      var x = k === but ? G.peut(m, c, membreAide, k) : null, a = x ? { r: x } : G.choisir(m, c, k); if (!a || c.indexOf(k) >= 0 && m.p[k][2] !== 'bac') { if (c.indexOf(k) < 0) { mot(m.p[k][1] < G.corps(m, c).y - 40 ? 'Trop haut pour l’instant. Monte d’abord un pied !' : 'Trop loin. Rapproche-toi d’abord.'); } return; }
      var avant = force; force -= G.cout(a.r.l); but = null; coup++; if (force <= 0) { tomber(a.r.c); return; }
      pose(a.r.c, function () {
        if (G.haut(m, c)) { bloque = true; if (o.reussi('escalade/' + m.i)) boutons(); o.juste(true); peindre(); mot(m.p.length && avant > m.bras * 0.5 ? 'En haut ! Tes jambes ont bien travaillé : il te reste beaucoup de force.' : 'En haut ! Tu as tenu bon jusqu’au bout.'); fin(); return; }
        if (a.r.l > 0.45 && Date.now() - dernier > 5000) { dernier = Date.now(); mot('Ton ventre n’est plus au-dessus de tes pieds : tes bras portent tout. Bouge un pied !'); } else if (coup === 1) mot('Bien ! Le trait vert, c’est ton équilibre : garde ton ventre au-dessus de tes pieds.', 0); else if (force < m.bras * 0.35 && Date.now() - dernier > 6000) { dernier = Date.now(); mot('Tes bras fatiguent. Trouve deux grosses prises et secoue tes bras.'); }
      });
    }
    function tomber() { bloque = true; o.juste(false); var b = G.corps(m, c), y = b.y, p = positions(), t0 = performance.now(), d = VITE ? 1 : 1400, h = m.h - 90; force = 0; (function pas(t) { var u = Math.min(1, Math.max(0, (t - t0) / d)), dy = Math.max(0, h - y) * u; peindre({ x: b.x, y: y + dy }, p.map(function (q, i) { return [b.x + (i % 2 ? 1 : -1) * (i < 2 ? 30 : 12), y + dy + (i < 2 ? -70 : 70)]; })); if (u < 1) anim = requestAnimationFrame(pas); else { depart(); mot('Tes bras n’en pouvaient plus, et la corde t’a posé en douceur. Tomber, c’est normal. Change un geste et repars !'); } })(t0); }
    function fin() { var z = bouton(Z, '.rang'), n = G.MURS[G.MURS.indexOf(m) + 1]; z.innerHTML = (n ? '<button type="button" class="c-bouton gros un" id="mieux">Un autre mur : ' + n.n + '</button>' : '') + '<button type="button" class="c-bouton gros' + (n ? ' second' : ' un') + '" id="apres">Continuer la visite</button>'; if (n) bouton(z, '#mieux').onclick = function () { mur0(n); }; bouton(z, '#apres').onclick = o.suite; }
    function mur0(n) { o.mur = n; arreter(); o.relance(); }
    bouton(Z, '#vue').addEventListener('click', touche);
    bouton(Z, '#repos').onclick = function () { if (bloque) return; force = Math.min(m.bras, force + m.bras * 0.35); peindre(); mot('Un bras, puis l’autre. Tu respires, et la force revient.'); };
    bouton(Z, '#bas').onclick = function () { depart(); mot('Te voilà en bas. Regarde tout le chemin avant de repartir.'); };
    bouton(Z, '#aide').onclick = function () { if (bloque) return; var r = G.chemin(m, c); if (!r || !r.pas.length) return; but = r.pas[0][1]; membreAide = r.pas[0][0]; peindre(); mot('Pose ' + NOMS[r.pas[0][0]] + ' sur la prise qui brille.'); };
    var taille = function () { if (m) peindre(); }; window.addEventListener('resize', taille); choisir(o.mur || rang); o.mur = null;
    function arreter() { cancelAnimationFrame(anim); window.removeEventListener('resize', taille); }
    R.Essai = { mur: function () { return { m: m, c: c, force: force }; }, aller: aller }; return arreter;
  }

  /* ---------- la ville sans… ---------- */
  function ville(o) {
    var V = R.Sorties.VILLE, D = R.Dessin, N = R.Donnees, Z = o.P, k = 0, stop = 0; while (k < V.length && o.fait('metiers/' + V[k].m)) k++; if (k >= V.length) k = 0;
    function qui(m) { var s = m.length % 2 ? 'f' : 'm'; return { d: D.art('p:' + m + ':' + s, N.GENS), n: N.METIERS[m][s] }; }
    function tour() {
      var v = V[k], a = qui(v.m), r = v.r.slice(), t = 'La ville sans ' + ({ electricien: 'électricien', agriculteur: 'agriculteur', mecanicien: 'mécanicien', facteur: 'facteur', medecin: 'médecin', macon: 'maçon' })[v.m] + '. ' + v.dit; if (k % 3) r.push(r.shift()); if (k % 3 === 2) r.push(r.shift());
      Z.innerHTML = '<div class="scene"><div class="absent">' + a.d + '</div><div><p class="phrase">' + fin1(t) + '</p><div class="gens">' + r.map(function (m) { var q = qui(m); return '<button type="button" data-q="' + m + '">' + q.d + '<span>' + (v.nom ? v.nom[v.r.indexOf(m)] : q.n) + '</span></button>'; }).join('') + '</div></div></div>'; o.dire(t);
      [].forEach.call(Z.querySelectorAll('[data-q]'), function (b) { b.onclick = function () { if (b.classList.contains('rate')) return; if (b.dataset.q !== v.r[0]) { b.classList.add('rate'); o.juste(false); o.dire('Pas tout de suite. Cherche qui a besoin de lui aujourd’hui.'); return; } o.juste(true); dominos(v); }; });
    }
    function dominos(v) {
      o.reussi('metiers/' + v.m); var der = k === V.length - 1, t = der ? 'Alors, quel métier est le plus important ? Difficile à dire : chacun tient un domino. Et toi, qu’en penses-tu ?' : 'Un seul manque, et tout le monde est touché.';
      Z.innerHTML = '<h2 class="c-titre">Et les dominos tombent…</h2><div class="dominos">' + v.suite.map(function (s) { return '<div class="domino">' + qui(s[0]).d + '<span>' + fin1(s[1]) + '</span></div>'; }).join('') + '</div><p class="explique">' + fin1(t) + '</p><div class="rang"><button type="button" class="c-bouton gros' + (der ? ' second' : ' un') + '" id="mieux">' + (der ? 'Recommencer' : 'Un autre métier') + '</button><button type="button" class="c-bouton gros' + (der ? ' un' : ' second') + '" id="apres">Continuer la visite</button></div>'; Z.scrollTop = 0; o.dire(v.suite.map(function (s) { return s[1]; }).join(' ') + ' ' + t); bouton(Z, '#mieux').onclick = function () { k = (k + 1) % V.length; tour(); }; bouton(Z, '#apres').onclick = o.suite;
    }
    tour(); return function () { clearTimeout(stop); };
  }

  /* ---------- le carrefour ---------- */
  var CARS = ['#e2654b', '#4aa3df', '#f3b63f', '#8a6bd1', '#63bd77', '#ffffff'], ETAPES = [
    { i: 'agent', n: 'Comme en 1868', dit: 'Tu es l’agent. Tu as seulement deux signaux : une rue passe, l’autre s’arrête. Fais passer douze voitures.', debit: [2.3, 2.6], but: 12 },
    { i: 'orange', n: 'Avec l’orange', dit: 'Maintenant, il y a l’orange, puis une seconde où tout est rouge. Encore douze voitures : regarde la différence.', debit: [2.3, 2.6], but: 12, orange: 1 },
    { i: 'pietons', n: 'Et les piétons ?', dit: 'Des gens veulent traverser. Fais passer dix voitures et quatre piétons.', debit: [2.6, 3], but: 10, orange: 1, pietons: 4, marche: 4 },
    { i: 'auto', n: 'Le feu tout seul', dit: 'La rue bleue a beaucoup de voitures, la rue rouge en a peu. Choisis combien de temps dure chaque vert, puis essaie. Cherche l’attente la plus courte.', auto: 1, debit: [1.7, 6] }];
  function auto(e, x, y, a, c) { return '<g transform="translate(' + x + ' ' + y + ') rotate(' + a + ')"><rect x="-19" y="-11" width="38" height="22" rx="7" fill="' + c + '" stroke="' + E + '" stroke-width="3"/><path d="M4-7H11V7H4ZM-14-6H-9V6H-14Z" fill="#cfe8f7" stroke="' + E + '" stroke-width="2"/></g>'; }
  function lampe(x, y, f) { return '<rect x="' + (x - 11) + '" y="' + (y - 27) + '" width="22" height="54" rx="8" fill="' + E + '"/>' + [['r', '#ff5747', -16], ['o', '#ffb52e', 0], ['v', '#4bd37b', 16]].map(function (l) { return '<circle cx="' + x + '" cy="' + (y + l[2]) + '" r="6.500" fill="' + (f === l[0] ? l[1] : '#56607a') + '"/>'; }).join(''); }
  function plan(e, T) {
    var s = '<rect x="-400" y="-200" width="1200" height="800" fill="#a5d392"/><path d="M-400 200H800" stroke="#5d6675" stroke-width="80"/><path d="M200-200V600" stroke="#5d6675" stroke-width="80"/><path d="M-400 240H156M244 240H800M-400 160H156M244 160H800M160-200V156M160 244V600M240-200V156M240 244V600" stroke="#eef2f5" stroke-width="4"/><path d="M-400 200H120M280 200H800M200-200V120M200 280V600" stroke="#fff" stroke-width="3" stroke-dasharray="14 14"/><path d="M148 204V238" stroke="#4aa3df" stroke-width="9"/><path d="M164 148H198" stroke="#e2654b" stroke-width="9"/>';
    if (T.marche) for (var i = 0; i < 5; i++) s += '<rect x="262" y="' + (165 + i * 15) + '" width="26" height="8" fill="#fff"/>';
    [[60, 70, 30], [100, 110, 22], [320, 60, 34], [350, 330, 30], [70, 330, 36], [300, 300, 20], [-60, 90, 34], [470, 100, 32], [-70, 310, 30], [480, 320, 34]].forEach(function (a) { s += '<circle cx="' + a[0] + '" cy="' + a[1] + '" r="' + a[2] + '" fill="#6fae66" stroke="#4f8f4c" stroke-width="3"/>'; });
    e.voitures[0].forEach(function (v) { s += auto(e, v.s, 220, 0, CARS[v.c]); }); e.voitures[1].forEach(function (v) { s += auto(e, 180, v.s, 90, CARS[v.c]); });
    e.pietons.forEach(function (p, i) { var y = p.sur ? 252 - p.s * 1.05 : 258 + i * 4, x = p.sur ? 275 : 270 + i * 20; s += '<g transform="translate(' + x + ' ' + y + ')"><ellipse cx="0" cy="0" rx="11" ry="7" fill="' + CARS[p.k % 5] + '" stroke="' + E + '" stroke-width="3"/><circle r="6" fill="#5b3a20" stroke="' + E + '" stroke-width="2.500"/></g>'; });
    s += lampe(130, 278, e.feu[0]) + lampe(124, 122, e.feu[1]); if (e.t - e.peurA < 1.3) s += '<g transform="translate(200 200)"><path d="M0-58L13-24L48-34L27-6L56 14L20 18L16 54L-6 24L-38 42L-26 10L-58-2L-26-14L-34-46L-8-28Z" fill="#ffd45c" stroke="' + E + '" stroke-width="4"/><text y="10" text-anchor="middle" font-family="Baloo, sans-serif" font-weight="800" font-size="27" fill="' + E + '">Ouf !</text></g>'; return s;
  }
  function carrefour(o) {
    var F = R.Feux, Z = o.P, k = 0, e, T, cote = 0, bascule = null, raf = 0, avant = 0, fini = false; while (k < ETAPES.length && o.fait('circulation/' + ETAPES[k].i)) k++; if (k >= ETAPES.length) k = 0; if (o.etape != null) { k = o.etape; o.etape = null; }
    function mot(t, p) { bouton(Z, '#mot').textContent = fin1(t); if (p !== 0) o.dire(t); }
    function peindre() { var z = bouton(Z, '#vue'); if (!z) return; var W = z.clientWidth, H = z.clientHeight, s = Math.min(W, H) / 330, w = W / s, h = H / s; z.innerHTML = '<svg viewBox="' + [200 - w / 2, 200 - h / 2, w, h].join(' ') + '" fill="none" stroke-linecap="round" stroke-linejoin="round" role="img" aria-label="Le carrefour vu d’en haut">' + plan(e, T) + '</svg>'; }
    function demander(n) { if (fini || n === cote && !bascule) return; if (!T.orange) { cote = n; e.feu = n ? ['r', 'v'] : ['v', 'r']; marquer(); return; } if (bascule) { bascule.n = n; marquer(); return; } bascule = { n: n, t: e.t }; if (cote < 2) e.feu = cote ? ['r', 'o'] : ['o', 'r']; e.marche = 0; marquer(); }
    function marquer() { var n = bascule ? bascule.n : cote; [].forEach.call(Z.querySelectorAll('[data-v]'), function (b) { b.setAttribute('aria-pressed', String(+b.dataset.v === n)); }); }
    function pas(t) {
      raf = requestAnimationFrame(pas); var dt = Math.min(0.05, (t - avant) / 1000 || 0); avant = t; if (document.hidden) return; var tours = VITE ? 12 : 1; if (VITE) dt = 0.05;
      while (tours--) { if (T.auto) F.cycle(e, T.a, T.b); else if (bascule) { var d = e.t - bascule.t, jaune = cote < 2 ? 2 : 3; if (d >= jaune) e.feu = ['r', 'r']; if (d >= jaune + 1) { cote = bascule.n; bascule = null; e.feu = cote === 0 ? ['v', 'r'] : cote === 1 ? ['r', 'v'] : ['r', 'r']; e.marche = cote === 2; marquer(); } } F.avancer(e, dt); }
      peindre(); if (T.auto) return; var n = e.passees[0] + e.passees[1], c = bouton(Z, '#compte'); if (c) c.textContent = Math.min(n, T.but) + (n > 1 ? ' voitures sur ' : ' voiture sur ') + T.but + (T.marche ? ', ' + Math.min(e.traverses, T.marche) + (e.traverses > 1 ? ' piétons sur ' : ' piéton sur ') + T.marche : '') + (e.peurs ? '. Frayeurs : ' + e.peurs : '');
      if (!fini && n >= T.but && (!T.marche || e.traverses >= T.marche)) { fini = true; o.reussi('circulation/' + T.i); o.juste(true); fin(T.i === 'agent' ? (e.peurs ? 'Douze voitures, mais ' + (e.peurs > 1 ? e.peurs + ' frayeurs' : 'une frayeur') + ' ! Le signal change d’un coup : celles qui roulent ne peuvent pas s’arrêter. Que manque-t-il ?' : 'Douze voitures, sans frayeur. Bravo ! Mais tu as dû bien choisir le moment : le signal change d’un coup. Que manque-t-il ?') : T.i === 'orange' ? 'L’orange prévient, et la seconde rouge laisse le carrefour se vider. Une petite attente, et plus de frayeur.' : 'Tout le monde est passé ! Régler un feu, c’est partager le temps entre des gens qui attendent tous.'); }
    }
    function fin(t) { mot(t); var n = ETAPES[k + 1]; bouton(Z, '#outils').innerHTML = '<div class="rang">' + (n ? '<button type="button" class="c-bouton gros un" id="mieux">' + n.n + '</button>' : '') + '<button type="button" class="c-bouton gros' + (n ? ' second' : ' un') + '" id="apres">Continuer la visite</button></div>'; if (n) bouton(Z, '#mieux').onclick = function () { k++; lancer(); }; bouton(Z, '#apres').onclick = o.suite; }
    function lancer() {
      T = ETAPES[k]; cote = 0; bascule = null; fini = false; e = F.neuf({ debit: T.debit, pietons: T.pietons || 0, presse: !T.orange && !T.auto, graine: 3 + k * 7 }); cancelAnimationFrame(raf);
      Z.innerHTML = '<div class="jeu"><div class="vue" id="vue"></div><div class="cote"><div class="murs">' + ETAPES.map(function (x, i) { return '<button type="button" data-e="' + i + '" aria-pressed="' + (i === k) + '"' + (o.fait('circulation/' + x.i) ? ' class="fait"' : '') + '>' + x.n + '</button>'; }).join('') + '</div><p class="phrase" id="mot"></p><b id="compte"></b><div id="outils"></div></div></div>';
      [].forEach.call(Z.querySelectorAll('[data-e]'), function (b) { b.onclick = function () { k = +b.dataset.e; lancer(); }; });
      if (T.auto) reglage(); else { bouton(Z, '#outils').innerHTML = '<div class="verts"><button type="button" class="c-bouton second gros" data-v="0"><i style="--k:#4aa3df"></i>La rue bleue passe</button><button type="button" class="c-bouton second gros" data-v="1"><i style="--k:#e2654b"></i>La rue rouge passe</button>' + (T.marche ? '<button type="button" class="c-bouton second gros" data-v="2"><i style="--k:#fff"></i>Les piétons passent</button>' : '') + '</div>'; [].forEach.call(Z.querySelectorAll('[data-v]'), function (b) { b.onclick = function () { demander(+b.dataset.v); }; }); marquer(); }
      montrer(bouton(Z, '.murs')); mot(T.dit); avant = performance.now(); raf = requestAnimationFrame(pas);
    }
    function reglage() {
      T.a = 6; T.b = 6; var L = [], z = bouton(Z, '#outils'); z.innerHTML = [['a', 'Vert bleu'], ['b', 'Vert rouge']].map(function (q) { return '<div class="regle"><span>' + q[1] + '</span><button type="button" data-r="' + q[0] + '-" aria-label="' + q[1] + ' plus court">−</button><output id="r' + q[0] + '">6 s</output><button type="button" data-r="' + q[0] + '+" aria-label="' + q[1] + ' plus long">+</button></div>'; }).join('') + '<div class="rang"><button type="button" class="c-bouton gros un" id="tourner">Mesurer l’attente</button></div><ul class="essais" id="essais"></ul>';
      [].forEach.call(z.querySelectorAll('[data-r]'), function (b) { b.onclick = function () { var w = b.dataset.r[0]; T[w] = Math.max(3, Math.min(18, T[w] + (b.dataset.r[1] === '+' ? 3 : -3))); bouton(z, '#r' + w).textContent = T[w] + ' s'; }; });
      bouton(z, '#tourner').onclick = function () {
        var r = F.essai({ debit: T.debit }, T.a, T.b, 150).attente; if (!L.some(function (x) { return x.a === T.a && x.b === T.b; })) L.push({ a: T.a, b: T.b, r: r }); L.sort(function (x, y) { return x.r - y.r; }); bouton(z, '#essais').innerHTML = L.slice(0, 3).map(function (x, i) { return '<li' + (i ? '' : ' class="mieux"') + '>Bleu ' + x.a + ' s, rouge ' + x.b + ' s : ' + x.r.toFixed(1).replace('.', ',') + ' s d’attente</li>'; }).join('');
        if (L.length < 3) mot('En moyenne, une voiture a attendu ' + r.toFixed(1).replace('.', ',') + ' secondes. ' + (L.length === 1 ? 'Change un seul nombre, et mesure encore.' : L[0].r === r ? 'C’est mieux ! Continue dans ce sens.' : 'C’est plus long. Essaie dans l’autre sens.')); else if (L[0].a > L[0].b && L[0].r < 4.3) { if (o.reussi('circulation/auto')) o.juste(true); mot('Bien trouvé : un vert plus long pour la rue la plus chargée. Mais pas trop long, sinon l’autre rue attend. De vrais ingénieurs cherchent exactement cela.'); if (!bouton(z, '#apres')) { bouton(z, '.rang').insertAdjacentHTML('beforeend', '<button type="button" class="c-bouton second gros" id="apres">Continuer la visite</button>'); bouton(z, '#apres').onclick = o.suite; } } else mot('Ton meilleur réglage est en haut. Et si la rue la plus chargée avait un vert plus long que l’autre ?');
      };
    }
    lancer(); R.Essai = { feux: function () { return { e: e, T: T, k: k, cote: cote, fini: fini }; } }; return function () { cancelAnimationFrame(raf); };
  }
  R.Simulateurs = { escalade: mur, metiers: ville, circulation: carrefour }; R.ETAPES = ETAPES;
})(window);
