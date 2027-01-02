// La station météo : les jeux où l'on agit (le linge, le calendrier, les ombres, la force du vent, la montgolfière, le radar).
// GestesMeteo(J) rend une fonction par type de manche ; J prête les outils du moteur (jeu.js). Les missions sont dans annees.js.
window.GestesMeteo = function (J) {
  'use strict';
  var D = window.Dessin, M = window.METEO, E = '#26304f', TR = 'stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"', R = {};
  function f(n) { return Math.round(n * 10) / 10; }
  function picto(o, x, y, t) { return D.ic(o).replace('<svg ', '<svg x="' + f(x - t / 2) + '" y="' + f(y - t / 2) + '" width="' + t + '" height="' + t + '" '); }
  function mot(x, y, s, t) { return '<text x="' + f(x) + '" y="' + f(y) + '" text-anchor="middle" style="font-weight:800;font-size:' + t + 'px">' + s + '</text>'; }
  function cadre(cl, W, H, fond, s) { return '<svg viewBox="0 0 ' + W + ' ' + H + '" class="' + cl + '" aria-hidden="true" focusable="false"><defs><clipPath id="bordG"><rect x="6" y="6" width="' + (W - 12) + '" height="' + (H - 20) + '" rx="26"/></clipPath></defs><rect class="ombre" x="6" y="14" width="' + (W - 12) + '" height="' + (H - 20) + '" rx="26"/><g clip-path="url(#bordG)"><rect width="' + W + '" height="' + H + '" fill="' + fond + '"/>' + s + '</g><rect x="6" y="6" width="' + (W - 12) + '" height="' + (H - 20) + '" rx="26" fill="none" ' + TR + '/></svg>'; }
  function bouton(O, cle, html, nom, fn, cl) {
    var b = J.el('button', 'opt ' + (cl || 'pas'), html); b.type = 'button'; b.setAttribute('data-o', cle); if (nom) b.setAttribute('aria-label', nom);
    J.appui(b, function () { if (J.fini() || J.tropTot()) return; fn(b); }); O.appendChild(b); return b;
  }
  function valider(O, fn) { var b = bouton(O, 'valider', '<span class="mot">Valider</span><span class="pic">✓</span>', '', fn, 'valider'); b.id = 'valider'; return b; }
  function temps(O, o, fn) { return bouton(O, o, D.ic(o) + '<span class="nom">' + M.OPT[o] + '</span>', M.OPT[o], fn, 'image'); }
  function cible(g, fn) {      // un dessin du schéma que l'on touche, au doigt ou au clavier
    g.setAttribute('role', 'button'); g.setAttribute('tabindex', '0');
    J.appui(g, function () { if (J.fini() || J.tropTot()) return; fn(); });
    g.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); if (!J.fini()) fn(); } });
  }
  function glisser(sv, lire) {  // faire glisser quelque chose dans le schéma
    var tient = null; sv.classList.add('reglable');
    function va(e) { var r = sv.getBoundingClientRect(), v = sv.viewBox.baseVal; lire((e.clientX - r.left) / r.width * v.width, (e.clientY - r.top) / r.height * v.height); }
    sv.addEventListener('pointerdown', function (e) { if (J.fini() || J.tropTot() || tient !== null || (e.button && e.button !== 0)) return; tient = e.pointerId; try { sv.setPointerCapture(tient); } catch (z) {} });
    sv.addEventListener('pointermove', function (e) { if (e.pointerId === tient && !J.fini()) va(e); });
    ['pointerup', 'pointercancel'].forEach(function (n) { sv.addEventListener(n, function (e) { if (e.pointerId === tient) tient = null; }); });
  }

  /* ───────── le linge qui sèche ───────── */
  var HABITS = [
    ['le pull', '<path d="M-20 0 L-44 16 L-34 38 L-24 32 V74 H24 V32 L34 38 L44 16 L20 0 Q0 14 -20 0Z" fill="#ff6b5a"/><path d="M-24 50 H24" stroke="#fff" stroke-width="7"/>'],
    ['la chaussette', '<path d="M-14 0 H14 V44 L36 60 Q42 76 24 78 Q-2 78 -14 62Z" fill="#3fbf9f"/><path d="M-14 12 H14" stroke="#fff" stroke-width="7"/>'],
    ['la serviette', '<path d="M-30 0 H30 V72 H-30Z" fill="#ffd23c"/><path d="M-30 56 H30" stroke="#fff" stroke-width="7"/>'],
    ['le pantalon', '<path d="M-24 0 H24 L30 76 H6 L0 26 L-6 76 H-30Z" fill="#3f78c9"/>']];
  function goutte(x, y) { return '<path d="M' + x + ' ' + y + ' q-7 10 0 14 q7 -4 0 -14Z" fill="#2e8fdc" stroke="#fff" stroke-width="1.5"/>'; }
  R.linge = function (m, O) {
    var flaque = m.acte === 'flaque', secher = m.acte === 'secher', n = secher ? 2 : flaque ? 3 : m.acte === 'etendre' ? 3 : 0, reste = 4, T, bas = m.acte === 'etendre';
    var s = '<rect y="300" width="560" height="60" fill="#7cc55a"/>';
    if (flaque) s += '<g class="mare"><ellipse cx="280" cy="292" rx="190" ry="34" fill="#5bb8e8" ' + TR + '/><path d="M170 284 q40 -12 84 -4" stroke="#fff" stroke-width="6" fill="none" stroke-linecap="round"/></g><g class="buee"></g>';
    else s += '<path d="M34 46 V316 M526 46 V316" stroke="#7d5126" stroke-width="11" stroke-linecap="round"/><path d="M34 58 Q280 84 526 58" fill="none" stroke="' + E + '" stroke-width="3"/>'
      + '<g class="panier"><path d="M48 262 H512 L486 332 H74Z" fill="#d39a58" ' + TR + '/><path d="M58 285 H502 M66 308 H494" stroke="#7d5126" stroke-width="3"/></g>'
      + HABITS.map(function (h, k) {
        return '<g class="habit" data-k="' + k + '"><rect x="-54" y="-12" width="108" height="112" fill="transparent"/><g ' + TR + '>' + h[1] + '</g><path class="pince" d="M-12 -10 V8 M12 -10 V8" stroke="#7d5126" stroke-width="7" stroke-linecap="round"/><g class="eau">' + goutte(-14, 84) + goutte(4, 92) + goutte(18, 82) + '</g></g>';
      }).join('');
    T = J.tableau(cadre('t-linge', 560, 350, '#d6f0ff', s), 'linge');
    var G = Array.prototype.slice.call(T.querySelectorAll('.habit'));
    function poser(g, k, auFil) { g.style.transform = 'translate(' + (88 + k * 128) + 'px,' + (auFil ? 74 : 196) + 'px)'; g.classList.toggle('fil', auFil); }
    function mouiller() { T.setAttribute('data-n', n); }
    G.forEach(function (g, k) { poser(g, k, !bas); }); mouiller();
    if (flaque || secher) {
      O.className = ''; m.options.forEach(function (o) { temps(O, o, function (b) {
        J.changer({ t: o });
        if (o === 'pluie') { n = 3; mouiller(); J.rater(m.aide); return; }
        n--; mouiller(); J.cache(); J.son.bulle(); b.classList.remove('hesite'); void b.offsetWidth; b.classList.add('hesite');
        if (flaque) { var B = T.querySelector('.buee'); B.innerHTML = [0, 1, 2].map(function (i) { return '<path style="animation-delay:' + i * 0.15 + 's" d="M' + (200 + i * 80) + ' 250 q-14 -18 0 -34 q14 -16 0 -34" fill="none" stroke="#fff" stroke-width="8" stroke-linecap="round"/>'; }).join(''); }
        else G.forEach(function (g) { g.classList.remove('vole'); void g.getBoundingClientRect(); g.classList.add('vole'); });
        if (!n) J.plusTard(J.reussir, 900); else if (J.ecoute()) J.dire(flaque ? 'La flaque est plus petite. Encore !' : 'Il sèche un peu. Encore !');
      }); }); return;
    }
    O.className = 'seul'; O.appendChild(J.el('p', 'geste', bas ? 'Touche les habits dans le panier.' : 'Touche les habits sur le fil.'));
    G.forEach(function (g, k) { g.setAttribute('aria-label', HABITS[k][0]); cible(g, function () {
      if (g.classList.contains('pris')) return; g.classList.add('pris'); reste--; J.son.pop();
      if (bas) poser(g, k, true); else { g.style.transform = 'translate(' + (88 + k * 128) + 'px,218px) scale(.8)'; g.classList.remove('fil'); }
      if (J.ecoute() && reste) J.dire(HABITS[k][0] + ' !');
      if (!reste) J.plusTard(J.reussir, 900);
    }); });
  };

  /* ───────── le calendrier du temps, puis les tours ───────── */
  var PILE = { soleil: '#ffd23c', pluie: '#5bb8e8', neige: '#dfe9f5', vent: '#8fd6c4', orage: '#8a7fc4' };
  function cases(m, k, y, h) {
    return m.jours.map(function (j, i) { var x = 24 + i * 103; return '<g class="jour' + (i === k ? ' ici' : '') + '"><rect x="' + x + '" y="' + y + '" width="99" height="' + h + '" rx="14" fill="' + (i === k ? '#fff1b8' : '#fff') + '" stroke="' + E + '" stroke-width="' + (i === k ? 5 : 3) + '"/>' + mot(x + 49, y + 22, M.JOURS[i], 17.6) + (i < k ? picto(j, x + 49, y + 30 + (h - 36) / 2, h - 38) : i === k ? mot(x + 49, y + h - 30, '?', 46) : '') + '</g>'; }).join('');
  }
  function Maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  R.calendrier = function (m, O) {
    var k = 0, libre = true; O.className = 'serre';
    function peindre() { J.tableau(cadre('t-cal', 560, 190, '#ffe9c4', cases(m, k, 26, 130)), 'cal'); }
    peindre();
    m.options.forEach(function (o) { temps(O, o, function () {
      if (!libre) return;
      if (o !== m.jours[k]) { J.rater(J.aideTemps(o) + ' Regarde encore dehors.'); return; }
      k++; J.son.pop(); J.cache(); peindre();
      if (k === m.jours.length) { libre = false; J.plusTard(J.reussir, 700); return; }
      libre = false; J.plusTard(function () { J.changer({ t: m.jours[k] }); libre = true; J.consigne(Maj(M.JOURS[k]) + ' : quel temps fait-il ?'); }, 700);
    }); });
  };
  var REPRENDS = { soleil: 'La tour du soleil n’a pas la bonne hauteur. Compte les soleils dans le calendrier.', pluie: 'La tour de la pluie n’a pas la bonne hauteur. Compte les jours de pluie dans le calendrier.',
    neige: 'La tour de la neige n’a pas la bonne hauteur. Compte les jours de neige dans le calendrier.', vent: 'La tour du vent n’a pas la bonne hauteur. Compte les jours de vent dans le calendrier.', orage: 'La tour de l’orage n’a pas la bonne hauteur. Compte les orages dans le calendrier.' };
  R.tours = function (m, O) {
    var pile = [], faux = ''; O.className = 'serre';
    function nb(o) { return pile.filter(function (x) { return x === o; }).length; }
    function peindre() {
      var s = cases(m, 5, 20, 104) + '<path d="M60 372 H500" stroke="' + E + '" stroke-width="4" stroke-linecap="round"/>';
      m.tours.forEach(function (o, i) {
        var x = 280 + (i - (m.tours.length - 1) / 2) * 150, k; if (o === faux) s += '<rect x="' + (x - 52) + '" y="140" width="104" height="238" rx="14" fill="none" stroke="#ff6b5a" stroke-width="5" stroke-dasharray="10 8"/>';
        for (k = 0; k < nb(o); k++) s += '<g class="cube"><rect x="' + (x - 40) + '" y="' + (328 - k * 44) + '" width="80" height="42" rx="8" fill="' + PILE[o] + '" ' + TR + '/>' + picto(o, x, 349 - k * 44, 34) + '</g>';
      });
      J.tableau(cadre('t-tours', 560, 400, '#fff8ea', s), 'tours');
    }
    peindre();
    m.tours.forEach(function (o) { temps(O, o, function () { faux = ''; J.cache(); if (nb(o) >= 5) return; pile.push(o); J.son.pop(); peindre(); }); });
    bouton(O, 'enlever', '<span class="pic">−</span>', 'Enlever le dernier cube', function () { faux = ''; J.cache(); if (!pile.length) return; pile.pop(); J.son.clic(); peindre(); });
    valider(O, function () {
      faux = m.tours.filter(function (o) { return nb(o) !== m.jours.filter(function (j) { return j === o; }).length; })[0] || '';
      peindre(); if (faux) J.rater(REPRENDS[faux]); else J.reussir();
    });
  };

  /* ───────── le Soleil et les ombres ───────── */
  function soleilEn(v) { var a = Math.PI * v / 12; return { x: 320 - Math.cos(a) * 262, y: 232 - Math.sin(a) * 178 }; }
  function bout(v) { var a = Math.PI * v / 12, l = Math.min(230, 92 / Math.tan((10 + 52 * Math.sin(a)) * Math.PI / 180)); return { x: 320 + Math.cos(a) * l, y: 254 + 8 + Math.sin(a) * l * 0.85 }; }
  function ombre(v, a) { var b = bout(v), w = Math.atan2(b.y - 254, b.x - 320) * 180 / Math.PI; return '<g ' + a + '><path d="M320 254 L' + f(b.x) + ' ' + f(b.y) + '" stroke-width="15" stroke-linecap="round"/><ellipse cx="' + f(b.x) + '" cy="' + f(b.y) + '" rx="34" ry="21" transform="rotate(' + f(w) + ' ' + f(b.x) + ' ' + f(b.y) + ')"/></g>'; }
  R.ombre = function (m, O) {
    var v = m.v, tour = m.but === 'tour', sv;
    function dessiner() {
      var p = soleilEn(v), s = '<rect y="232" width="640" height="140" fill="#9ad36f"/><path d="M58 232 A262 178 0 0 1 582 232" fill="none" stroke="#e0a100" stroke-width="3" stroke-dasharray="4 10" stroke-linecap="round"/>', b = bout(m.cible);
      if (m.dessin) s += ombre(m.cible, 'fill="none" stroke="#fff" stroke-dasharray="1"').replace('<path', '<path style="display:none"').replace(/stroke-dasharray="1"/, 'stroke-width="5" stroke-dasharray="9 7"') + '<path d="M320 254 L' + f(b.x) + ' ' + f(b.y) + '" stroke="#fff" stroke-width="5" stroke-dasharray="9 7"/>';
      s += ombre(m.cache ? m.cible : v, 'fill="#3f6b38" stroke="#3f6b38" opacity=".62"');
      if (m.banc) s += '<g transform="translate(' + f(b.x) + ' ' + f(b.y) + ')" fill="#d39a58" ' + TR + '><path d="M-27 2 V16 M27 2 V16"/><rect x="-34" y="-7" width="68" height="11" rx="4"/><rect x="-34" y="-25" width="68" height="10" rx="4"/></g>';
      s += '<path d="M312 256 L315 168 H325 L328 256Z" fill="#9a6232" ' + TR + '/><path d="M320 104 C352 100 372 126 360 150 C372 178 344 190 320 184 C296 190 268 178 280 150 C268 126 288 100 320 104Z" fill="#4fae55" ' + TR + '/>';
      s += '<g class="astre" transform="translate(' + f(p.x) + ' ' + f(p.y) + ')"><circle r="44" fill="#ffd23c" opacity=".3"/><svg x="-36" y="-36" width="72" height="72" viewBox="0 0 100 100">' + D.ic('soleil').replace(/^<svg[^>]*>|<\/svg>$/g, '') + '</svg></g>' + mot(70, 268, 'matin', 26) + mot(570, 268, 'soir', 26);
      return s;
    }
    function peindre() { if (!sv) { sv = J.tableau(cadre('t-ombre', 640, 384, '#bfe6ff', '<g id="scOmbre"></g>'), 'ombre').firstChild; } document.getElementById('scOmbre').innerHTML = dessiner(); }
    function aller(z) { z = Math.max(1, Math.min(11, z)); if (z === v) return; v = z; J.son.tic(); J.cache(); peindre(); if (tour && v === m.cible) J.plusTard(J.reussir, 700); }
    peindre();
    glisser(sv, function (x, y) { aller(Math.round(Math.acos(Math.max(-1, Math.min(1, (320 - x) / 262))) * 12 / Math.PI)); });
    O.className = 'regle'; bouton(O, '-1', '◀', 'Reculer vers le matin', function () { aller(v - 1); }); bouton(O, '1', '▶', 'Avancer vers le soir', function () { aller(v + 1); });
    if (!tour) valider(O, function () {
      if (Math.abs(v - m.cible) <= m.tol) { J.reussir(); return; }
      var loin = Math.abs(v - 6), veut = Math.abs(m.cible - 6);
      if (m.cache) { J.rater((v - 6) * (m.cible - 6) <= 0 ? 'Le Soleil est toujours du côté opposé à l’ombre. Cherche de l’autre côté de l’arbre.' : loin > veut ? 'Si le Soleil était si bas, l’ombre serait plus longue. Monte-le un peu.' : 'Si le Soleil était si haut, l’ombre serait plus courte. Descends-le un peu.'); return; }
      J.rater(veut && (v - 6) * (m.cible - 6) <= 0 ? 'L’ombre est toujours du côté opposé au Soleil. Passe le Soleil de l’autre côté.' : loin > veut ? 'L’ombre est trop longue. Fais monter le Soleil plus haut.' : 'L’ombre est trop courte. Fais descendre le Soleil.');
    });
  };

  /* ───────── la force du vent, de 0 à 6 ───────── */
  function village(n) {
    var a = [0, 34, 52, 68, 74, 78, 80][n], i, s = '<rect y="270" width="560" height="110" fill="#8ccb62"/>', x, y, r;
    for (i = 4; i >= 0; i--) { r = i * 25; x = 92 + Math.sin(a * Math.PI / 180) * r; y = 112 - Math.cos(a * Math.PI / 180) * r; s += '<circle class="fum" cx="' + f(x) + '" cy="' + f(y) + '" r="' + (10 + i * 3.2) + '" fill="#fff" stroke="#8d93a6" stroke-width="2.5"/>'; }
    s += '<g ' + TR + '><path d="M80 128 H104 V170 H80Z" fill="#b5573c"/><path d="M34 190 H166 V288 H34Z" fill="#fff1d6"/><path d="M20 194 L100 134 L180 194Z" fill="#e8574a"/><path d="M84 288 V236 H116 V288Z" fill="#7d5126"/></g>';
    // le drapeau : il pend, se soulève, puis se tend
    s += '<path d="M232 292 V96" stroke="#7d5126" stroke-width="8" stroke-linecap="round"/><g ' + TR + ' fill="#3fbf9f">' + (n < 2 ? '<path d="M234 100 Q250 126 240 172 L254 176 Q268 130 246 100Z"/>' : n === 2 ? '<path d="M234 100 Q262 116 276 150 L262 176 Q246 140 234 138Z"/>' : '<path class="tendu" d="M234 100 Q264 92 290 102 Q308 108 322 102 V138 Q306 146 288 138 Q262 128 234 138Z"/>') + '</g>';
    // l'arbre
    s += '<g class="' + (n >= 5 ? 'balance' : '') + '" transform="rotate(' + (n >= 6 ? 17 : n === 5 ? 11 : 0) + ' 392 292)"><path d="M385 294 L388 214 H396 L399 294Z" fill="#9a6232" ' + TR + '/><path d="M392 128 C424 122 448 150 436 176 C446 206 418 224 392 216 C366 224 338 206 348 176 C336 150 360 122 392 128Z" fill="#4fae55" ' + TR + '/><g class="' + (n >= 2 ? 'fremit' : '') + '" fill="#8fdc7c" stroke="#2f7a3a" stroke-width="2">' + [[372, 156], [404, 150], [418, 182], [384, 192], [360, 184]].map(function (q) { return '<ellipse cx="' + q[0] + '" cy="' + q[1] + '" rx="10" ry="5.5" transform="rotate(' + (n >= 2 ? -28 : 60) + ' ' + q[0] + ' ' + q[1] + ')"/>'; }).join('') + '</g>'
      + (n >= 2 ? '<path d="M446 152 q9 7 0 15 M454 178 q9 7 0 15" fill="none" stroke="#2f7a3a" stroke-width="3.5" stroke-linecap="round"/>' : '') + '</g>';
    // les papiers
    (n >= 4 ? [[290, 222, 24], [322, 258, -32], [448, 250, 40]] : [[276, 322, 0], [304, 330, 8], [332, 320, -6]]).forEach(function (q) { s += '<g class="' + (n >= 4 ? 'vol' : '') + '"><rect x="' + (q[0] - 11) + '" y="' + (q[1] - 8) + '" width="24" height="16" rx="2" fill="#fff" ' + TR + ' transform="rotate(' + q[2] + ' ' + q[0] + ' ' + q[1] + ')"/></g>'; });
    // le parapluie de Lou
    s += '<g transform="translate(500 300) rotate(' + (n >= 6 ? 24 : 0) + ')" ' + TR + '><path d="M0 4 V-76" stroke="#7d5126" stroke-width="5"/>' + (n >= 6 ? '<path d="M0 -70 Q-34 -84 -42 -116 Q-16 -104 0 -112 Q16 -104 42 -116 Q34 -84 0 -70Z" fill="#9a55c9"/>' : '<path d="M-44 -62 Q-38 -106 0 -108 Q38 -106 44 -62 Q22 -74 0 -62 Q-22 -74 -44 -62Z" fill="#9a55c9"/>') + '</g><g transform="translate(494 300)" ' + TR + '><path d="M-15 2 Q-18 -34 0 -36 Q18 -34 15 2Z" fill="#ffcf3c"/><circle cx="0" cy="-48" r="15" fill="#f3c69b"/><path d="M-15 -50 Q-12 -68 4 -65 Q16 -62 15 -50 Q2 -58 -15 -50Z" fill="#7a4a2a"/></g>';
    return s;
  }
  R.souffle = function (m, O) {
    var v = m.v, lu = J.el('p', 'geste mesure');
    function peindre() {
      J.tableau(cadre('t-souffle', 560, 384, '#cfeaf7', village(m.lire ? m.cible : v)), 'souffle');
      lu.textContent = m.lire ? 'Force ' + v + ' : ' + M.FORCES[v] : 'Force ' + v;
    }
    function aller(d) { var z = Math.max(0, Math.min(6, v + d)); if (z === v) return; v = z; J.cache(); J.son.tic(); peindre(); }
    O.className = 'regle'; O.appendChild(lu); peindre();
    bouton(O, '-1', '−', 'Moins de vent', function () { aller(-1); }); bouton(O, '1', '+', 'Plus de vent', function () { aller(1); });
    valider(O, function () {
      if (v === m.cible) { J.reussir(); return; }
      if (m.lire) J.rater(v > m.cible ? 'Dans le paysage, on ne voit pas encore cela : le vent est moins fort.' : 'Le vent est plus fort que cela. Cherche dans le paysage ce qui bouge en plus.');
      else J.rater(v > m.cible ? 'Le vent est trop fort : trop de choses bougent. Baisse-le un peu.' : 'Le vent est trop faible : on ne voit pas encore ce qui est demandé. Augmente-le un peu.');
    });
  };

  /* ───────── la montgolfière ───────── */
  // Un geste change l'altitude, puis le vent de cette altitude pousse : la règle est dans annees.js (volBallon).
  R.ballon = function (m, O) {
    var e = { x: m.depart, h: 0 }, haut = m.vents.length - 1, libre = true, L = 66, T, B;
    function X(x) { return 49 + x * L; } function Y(h) { return 318 - h * (haut > 2 ? 78 : 104); }
    var s = '<rect y="346" width="560" height="60" fill="#8ccb62"/>', h, k, n;
    for (h = 1; h <= haut; h++) {
      s += '<rect x="0" y="' + (Y(h) - 34) + '" width="560" height="68" fill="' + ['', '#e6f6ff', '#cdebff', '#b4defa'][h] + '"/>'; n = Math.abs(m.vents[h]);
      for (k = 0; k < 8; k++) s += '<g transform="translate(' + X(k) + ' ' + Y(h) + ')' + (m.vents[h] < 0 ? ' scale(-1 1)' : '') + '" fill="none" stroke="' + (m.vents[h] < 0 ? '#e8743a' : '#2e8fdc') + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round" opacity=".75">' + (n > 1 ? '<path d="M-20 -9 L-10 0 L-20 9 M0 -9 L10 0 L0 9"/>' : '<path d="M-8 -9 L2 0 L-8 9"/>') + '</g>';
    }
    if (m.mont) s += '<path d="M' + (X(m.mont[0]) - 54) + ' 356 L' + X(m.mont[0]) + ' ' + (Y(m.mont[1]) - 26) + ' L' + (X(m.mont[0]) + 54) + ' 356Z" fill="#9c8f86" ' + TR + '/><path d="M' + (X(m.mont[0]) - 13) + ' ' + Y(m.mont[1]) + ' L' + X(m.mont[0]) + ' ' + (Y(m.mont[1]) - 26) + ' L' + (X(m.mont[0]) + 13) + ' ' + Y(m.mont[1]) + ' l-8 6 l-6 -5 l-5 5Z" fill="#fff" ' + TR + '/>';
    s += '<g transform="translate(' + X(m.but) + ' 358)"><ellipse rx="33" ry="11" fill="#ffd23c" ' + TR + '/><path d="M24 -4 V-42" stroke="' + E + '" stroke-width="4"/><path d="M24 -42 L2 -34 L24 -24Z" fill="#ff6b5a" ' + TR + '/></g>';
    s += '<g class="ballon"><path class="feu" d="M0 8 q-7 -10 0 -18 q7 8 0 18Z" fill="#ff8a2a"/><g ' + TR + '><path d="M-9 14 L-15 -8 M9 14 L15 -8"/><path d="M0 -58 C34 -58 36 -26 14 -6 H-14 C-36 -26 -34 -58 0 -58Z" fill="#ff6b5a"/><path d="M0 -58 C12 -52 12 -20 5 -6 H-5 C-12 -20 -12 -52 0 -58Z" fill="#ffd23c"/><rect x="-10" y="14" width="20" height="15" rx="3" fill="#b07a3c"/></g></g>';
    T = J.tableau(cadre('t-ballon', 560, 410, '#f3fbff', s), 'ballon'); B = T.querySelector('.ballon');
    function poser() { B.style.transform = 'translate(' + X(e.x) + 'px,' + (Y(e.h) + (e.h ? 8 : 0)) + 'px)'; T.setAttribute('data-x', e.x); T.setAttribute('data-h', e.h); }
    function revenir(t) { libre = false; J.rater(t); J.plusTard(function () { e = { x: m.depart, h: 0 }; poser(); libre = true; }, 1300); }
    poser(); O.className = 'regle';
    function geste(d) {
      if (!libre) return; J.cache();
      if (e.h + d > haut) { J.bulle('Tu es déjà dans le vent le plus haut.'); return; }
      if (!e.h && d <= 0) { J.bulle('Le ballon est posé. Chauffe l’air pour décoller.'); return; }
      var r = M.volBallon(m, e, d); B.classList.toggle('chaud', d > 0); if (d > 0) J.son.bulle(); else J.son.tic();
      e = { x: Math.max(-1, Math.min(8, r.x)), h: r.h }; poser();
      if (r.choc) { revenir('Attention, la montagne ! Passe au-dessus. On repart du début.'); return; }
      if (r.sorti) { revenir('Le vent t’a poussé hors de la carte. On repart du début : change plus tôt d’altitude.'); return; }
      if (e.h) return;
      if (e.x === m.but) { libre = false; J.plusTard(J.reussir, 800); } else J.rater(e.x < m.but ? 'Posé, mais le terrain est plus à droite. Remonte, et cherche le vent qui pousse vers la droite.' : 'Posé, mais le terrain est plus à gauche. Remonte, et cherche le vent qui pousse vers la gauche.');
    }
    bouton(O, '1', '<span class="pic">▲</span> Chauffer', '', function () { geste(1); }, 'texte'); bouton(O, '0', 'Attendre', '', function () { geste(0); }, 'texte'); bouton(O, '-1', '<span class="pic">▼</span> Refroidir', '', function () { geste(-1); }, 'texte');
  };

  /* ───────── le radar de pluie ───────── */
  function horloge(t) { return M.heure(t) + (t % 60 ? '' : '\u00a000'); }   // sur la carte, l'heure s'écrit toujours avec ses minutes
  R.radar = function (m, O) {
    var C = 52, pos = [m.b[0], m.b[1]], t = m.tb, vit = 10, lieu = m.quoi === 'lieu', lu = J.el('p', 'geste mesure'), T, aide = false, arrivee = false;
    function X(x) { return 46 + x * C; } function Y(y) { return 46 + y * C; }
    function pluie(p, coul, o, cl) { return '<g class="' + (cl || '') + '" transform="translate(' + X(p[0]) + ' ' + Y(p[1]) + ')" opacity="' + o + '"><path d="M-24 6 Q-30 -8 -16 -14 Q-10 -28 6 -22 Q22 -24 22 -10 Q32 2 20 12 Q10 26 -6 20 Q-22 22 -24 6Z" fill="' + coul + '" stroke="' + E + '" stroke-width="2.5"' + (cl === 'choix' ? ' stroke-dasharray="6 5"' : '') + '/></g>'; }
    function note(p, s) { var bas = p[1] < 1 ? 42 : -30; return '<text x="' + X(p[0]) + '" y="' + (Y(p[1]) + bas) + '" text-anchor="middle" style="font-weight:800;font-size:22px;paint-order:stroke;stroke:#fff;stroke-width:6px;stroke-linejoin:round">' + s + '</text>'; }
    function peindre() {
      var s = '', i; for (i = 0; i < 11; i++) s += '<path d="M' + (20 + i * C) + ' 20 V332"/>'; for (i = 0; i < 7; i++) s += '<path d="M20 ' + (20 + i * C) + ' H540"/>';
      s = '<path d="M60 60 Q150 10 260 52 Q400 20 488 92 Q540 190 470 270 Q360 330 230 300 Q90 322 56 220 Q20 130 60 60Z" fill="#c9e6ae"/><g stroke="#7fa7bd" stroke-width="1.6" opacity=".7">' + s + '</g>';
      if (m.ville) s += '<g transform="translate(' + X(m.ville[0]) + ' ' + Y(m.ville[1]) + ')" ' + TR + '><path d="M-18 16 V-4 L-7 -15 L4 -4 V16Z" fill="#fff1d6"/><path d="M4 16 V-12 H18 V16Z" fill="#ff6b5a"/></g>';
      if (aide) s += '<path d="M' + X(m.a[0]) + ' ' + Y(m.a[1]) + ' L' + X(m.b[0]) + ' ' + Y(m.b[1]) + '" stroke="#ff6b5a" stroke-width="6" stroke-dasharray="3 11" stroke-linecap="round"/>';
      s += pluie(m.a, '#9fd0f2', .85) + pluie(m.b, '#3a8fe0', .95); if (arrivee) s += pluie(m.ville, '#3a8fe0', .7); if (lieu) s += pluie(pos, '#8a5fd0', .72, 'choix');
      s += note(m.a, horloge(840)) + note(m.b, horloge(m.tb)) + '<g transform="translate(20 352)"><path d="M0 0 H52 M0 -7 V7 M52 -7 V7" stroke="' + E + '" stroke-width="4" stroke-linecap="round"/></g>' + mot(112, 359, '10 km', 22);
      T = J.tableau(cadre('t-radar', 560, 396, '#dff1fb', s), 'radar');
      lu.textContent = lieu ? horloge(m.t) : m.quoi === 'heure' ? horloge(t) : vit + ' km/h';
    }
    O.className = 'regle'; O.appendChild(lu); peindre();
    function bouge(dx, dy) { var x = pos[0] + dx, y = pos[1] + dy; if (x < 0 || x > 9 || y < 0 || y > 5) return; pos = [x, y]; J.cache(); J.son.tic(); peindre(); }
    if (lieu) [['g', '◀', 'Vers l’ouest', -1, 0], ['h', '▲', 'Vers le nord', 0, -1], ['b', '▼', 'Vers le sud', 0, 1], ['d', '▶', 'Vers l’est', 1, 0]].forEach(function (x) { bouton(O, x[0], x[1], x[2], function () { bouge(x[3], x[4]); }); });
    else [['-1', '−', -1], ['1', '+', 1]].forEach(function (x) { bouton(O, x[0], x[1], x[2] > 0 ? 'Augmenter' : 'Diminuer', function () {
      if (m.quoi === 'heure') t = Math.max(m.tb, Math.min(1080, t + x[2] * 30)); else vit = Math.max(10, Math.min(90, vit + x[2] * 10)); J.cache(); J.son.tic(); peindre(); }); });
    valider(O, function () {
      if (lieu ? pos[0] === m.cible[0] && pos[1] === m.cible[1] : (m.quoi === 'heure' ? t : vit) === m.cible) { if (m.ville) { arrivee = true; peindre(); } J.reussir(); return; }
      aide = true; peindre(); var pas = m.tb - 840;
      J.rater(lieu ? (m.t - m.tb === pas ? 'Suis les points rouges : compte les carreaux entre les deux images, puis avance d’autant.' : 'Suis les points rouges : c’est le chemin fait en 30 minutes. Reporte-le autant de fois qu’il y a de demi-heures.')
        : m.quoi === 'heure' ? 'Suis les points rouges : c’est le chemin fait en 30 minutes. Combien de fois faut-il le reporter jusqu’à la ville ?'
        : pas === 60 ? 'Compte les carreaux entre les deux images : chacun vaut 10 km, et il s’est passé une heure.' : 'Compte les carreaux : c’est le chemin fait en 30 minutes. En une heure, la pluie en fait deux fois plus.');
    });
  };
  return R;
};
