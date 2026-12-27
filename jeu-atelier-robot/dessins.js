/* L'atelier du robot : tous les dessins, en SVG. Rivet de face (il parle, on le monte), Rivet vu de haut (il roule, 1 unité = 1 cm), le tapis, les blocs et les icônes. Rien de copié : des briques à tenons, sans marque. */
(function (racine) {
  'use strict';
  var S = racine.Sim || (typeof require === 'function' ? require('./sim.js') : null), TRAIT = '#2d2a45', TEINTES = { noir: '#2b2838', blanc: '#ffffff', rouge: '#e8464f', vert: '#2fae66' };
  function f(n) { return Math.round(n * 100) / 100; }
  function defs() {
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>' +
      '<linearGradient id="gCorps" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#ffd257"/><stop offset="1" stop-color="#f5a524"/></linearGradient><linearGradient id="gTete" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#ffffff"/><stop offset="1" stop-color="#d9e4f2"/></linearGradient>' +
      '<linearGradient id="gBase" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#36c2b4"/><stop offset="1" stop-color="#1c8f8a"/></linearGradient><linearGradient id="gPneu" x1="0" y1="0" x2="1" y2="0"><stop offset="0" stop-color="#24222f"/><stop offset=".5" stop-color="#56536a"/><stop offset="1" stop-color="#24222f"/></linearGradient>' +
      '<radialGradient id="gBut"><stop offset="0" stop-color="#fff6cf"/><stop offset=".7" stop-color="#ffd968"/><stop offset="1" stop-color="#f7b733"/></radialGradient><linearGradient id="gTapis" x1="0" y1="0" x2="1" y2="1"><stop offset="0" stop-color="#f7fcff"/><stop offset="1" stop-color="#e3f1f3"/></linearGradient>' +
      '<linearGradient id="gRegle" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#ffe7a8"/><stop offset="1" stop-color="#f3c76b"/></linearGradient><radialGradient id="gOeil"><stop offset="0" stop-color="#bff6ff"/><stop offset="1" stop-color="#2aa7d8"/></radialGradient></defs></svg>';
  }
  var ST = ' stroke="' + TRAIT + '" stroke-width="2.6" stroke-linejoin="round" stroke-linecap="round"';

  /* ---------- Rivet de face : la largeur, les roues et les capteurs sont ceux qu'on a montés ---------- */
  function ami(r, humeur) {
    var e = r.e >= 16 ? 47 : 38, h = r.d >= 8 ? 27 : 16, sol = 58, ax = sol - h, bravo = humeur === 'bravo', oups = humeur === 'oups', s = '';
    function roue(x) { return '<g><rect x="' + (x - 8) + '" y="' + (ax - h) + '" width="16" height="' + 2 * h + '" rx="6" fill="url(#gPneu)"' + ST + '/>' + [-0.66, -0.33, 0, 0.33, 0.66].map(function (k) { return '<path d="M' + (x - 6) + ' ' + f(ax + k * h) + 'h12" stroke="#8a87a3" stroke-width="2"/>'; }).join('') + '</g>'; }
    s += '<ellipse cx="0" cy="' + (sol + 1) + '" rx="' + (e + 14) + '" ry="5" fill="#2d2a45" opacity=".16"/>';
    s += '<path d="M' + (-e) + ' ' + ax + 'H' + e + '" stroke="#8b8fa8" stroke-width="7" stroke-linecap="round"/>' + roue(-e) + roue(e);
    s += '<rect x="' + (-e + 11) + '" y="22" width="' + (2 * e - 22) + '" height="20" rx="5" fill="url(#gBase)"' + ST + '/>';                       // le socle
    s += '<rect x="-27" y="4" width="54" height="22" rx="5" fill="url(#gCorps)"' + ST + '/><path d="M-22 9H22" stroke="#fff" stroke-width="2.4" opacity=".55" stroke-linecap="round"/>';
    s += '<circle cx="-15" cy="16" r="3.6" fill="#e8464f"' + ST.replace('2.6', '1.8') + '/><circle cx="15" cy="16" r="3.6" fill="#2fae66"' + ST.replace('2.6', '1.8') + '/>';
    [-17, 0, 17].forEach(function (x) { s += '<rect x="' + (x - 5.5) + '" y="-57" width="11" height="7" rx="2.4" fill="#e6edf6"' + ST + '/>'; });   // les tenons
    s += '<g class="tete"><rect x="-29" y="-52" width="58" height="52" rx="11" fill="url(#gTete)"' + ST + '/><rect x="-22" y="-44" width="44" height="33" rx="8" fill="#23304f"' + ST + '/>';
    s += '<g class="yeux" fill="#7ff0ff">' + (bravo ? '<path d="M-14 -26q5 -9 10 0M4 -26q5 -9 10 0" fill="none" stroke="#7ff0ff" stroke-width="3.6" stroke-linecap="round"/>' : '<ellipse cx="-9" cy="-30" rx="4.4" ry="' + (oups ? 4 : 5.8) + '"/><ellipse cx="9" cy="-30" rx="4.4" ry="' + (oups ? 4 : 5.8) + '"/>') + '</g>';
    s += '<path d="' + (oups ? 'M-6 -16.500q6 -5 12 0' : bravo ? 'M-8 -20q8 9 16 0z' : 'M-6 -19q6 5 12 0') + '" fill="' + (bravo ? '#7ff0ff' : 'none') + '" stroke="#7ff0ff" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/></g>';
    s += '<path d="M29 -30h6M-29 -30h-6" stroke="' + TRAIT + '" stroke-width="5" stroke-linecap="round"/><circle cx="37" cy="-30" r="4" fill="#ff8f5a"' + ST + '/><circle cx="-37" cy="-30" r="4" fill="#ff8f5a"' + ST + '/>';
    if (r.distance) s += '<g><rect x="-20" y="25" width="40" height="15" rx="6" fill="#eef3fb"' + ST + '/><circle cx="-10" cy="32.500" r="5.500" fill="url(#gOeil)"' + ST + '/><circle cx="10" cy="32.500" r="5.500" fill="url(#gOeil)"' + ST + '/></g>';
    if (r.contact) s += '<rect x="' + (-e + 14) + '" y="42" width="' + (2 * e - 28) + '" height="8" rx="4" fill="#ff8f5a"' + ST + '/>';
    if (r.couleur) s += '<path d="M-6 52L-11 59H11L6 52z" fill="#fff3a6" opacity=".9"/><rect x="-7" y="' + (r.contact ? 46 : 42) + '" width="14" height="10" rx="3" fill="#8a63e6"' + ST + '/><circle cx="0" cy="' + (r.contact ? 51 : 47) + '" r="2.600" fill="#fff"/>';
    return '<svg viewBox="-66 -64 132 128" aria-hidden="true">' + s + '</svg>';
  }

  /* ---------- Rivet vu de haut, tourné vers la droite : 1 unité = 1 cm ---------- */
  function robot(r, ghost) {
    var h = r.e / 2, R = S.rayon(r), L = r.d / 2, t = ' stroke="' + TRAIT + '" stroke-width=".42" stroke-linejoin="round"', lb = h - 1.7, s = '';
    s += '<ellipse class="ombre" cx=".5" cy="1" rx="' + f(R + 0.3) + '" ry="' + f(R - 0.2) + '" fill="#2d2a45" opacity=".17"/>';
    function roue(y, c) { return '<g><rect x="' + -L + '" y="' + f(y - 1.15) + '" width="' + 2 * L + '" height="2.300" rx=".75" fill="#2b2937"' + t + '/><path class="pneu-' + c + '" d="M' + f(-L + 0.35) + ' ' + y + 'H' + f(L - 0.35) + '" stroke="#8a87a3" stroke-width="1.500" stroke-dasharray=".45 .8"/></g>'; }
    s += '<path d="M0 ' + -h + 'V' + h + '" stroke="#8b8fa8" stroke-width="1.100"/>' + roue(-h, 'g') + roue(h, 'd');
    s += '<circle cx="' + f(-R + 1.9) + '" cy="0" r="1.500" fill="#b9bfd3"' + t + '/>';                                                          // la bille de derrière
    if (r.contact) s += '<path class="parechocs" d="M' + f(R - 2.4) + ' ' + f(-lb + 0.2) + 'Q' + f(R + 0.7) + ' 0 ' + f(R - 2.4) + ' ' + f(lb - 0.2) + '" fill="none" stroke="' + TRAIT + '" stroke-width="1.700" stroke-linecap="round"/><path class="parechocs vif" d="M' + f(R - 2.4) + ' ' + f(-lb + 0.2) + 'Q' + f(R + 0.7) + ' 0 ' + f(R - 2.4) + ' ' + f(lb - 0.2) + '" fill="none" stroke="#ff8f5a" stroke-width="1" stroke-linecap="round"/>';
    s += '<rect x="' + f(-R + 2) + '" y="' + -lb + '" width="' + f(2 * R - 4.4) + '" height="' + 2 * lb + '" rx="1.500" fill="url(#gBase)"' + t + '/>';
    for (var y = -lb + 1.25; y <= lb - 1.2; y += (2 * lb - 2.5) / Math.max(1, Math.round((2 * lb - 2.5) / 2.4))) s += '<circle cx="' + f(-R + 3.3) + '" cy="' + f(y) + '" r=".72" fill="#5fdccd" stroke="#157a76" stroke-width=".22"/>';
    s += '<rect x="-2.700" y="-3.100" width="6.400" height="6.200" rx="1.300" fill="url(#gTete)"' + t + '/><rect x="1.100" y="-2.400" width="2" height="4.800" rx=".8" fill="#23304f"/><circle cx="2.100" cy="-1.200" r=".62" fill="#7ff0ff"/><circle cx="2.100" cy="1.200" r=".62" fill="#7ff0ff"/>';
    s += [[-1.5, -1.6], [-1.5, 1.6], [-0.1, 0]].map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r=".7" fill="#fff" stroke="#9fb0c8" stroke-width=".22"/>'; }).join('');
    if (r.distance) s += '<rect x="' + f(R - 3.1) + '" y="-2.300" width="1.700" height="4.600" rx=".6" fill="#eef3fb"' + t + '/><circle cx="' + f(R - 1.6) + '" cy="-1.200" r=".72" fill="#2aa7d8"/><circle cx="' + f(R - 1.6) + '" cy="1.200" r=".72" fill="#2aa7d8"/>';
    if (r.couleur) s += '<circle cx="' + f(S.nez(r)) + '" cy="0" r="1.050" fill="#8a63e6"' + t + '/><circle class="oeil" cx="' + f(S.nez(r)) + '" cy="0" r=".5" fill="#fff"/>';
    return '<g class="robot' + (ghost ? ' fantome' : '') + '">' + s + '</g>';
  }

  /* ---------- le tapis, ce qu'il y a dessus, et la règle devant ---------- */
  function etoile(x, y, R) { var p = []; for (var i = 0; i < 10; i++) { var a = -Math.PI / 2 + i * Math.PI / 5, q = i % 2 ? R * 0.48 : R; p.push(f(x + q * Math.cos(a)) + ' ' + f(y + q * Math.sin(a))); } return 'M' + p.join('L') + 'Z'; }
  function chemin(l) { return l.length ? 'M' + l.map(function (p) { return f(p[0]) + ' ' + f(p[1]); }).join('L') : ''; }
  var BAS = 7;
  function tapis(m, r, o) {
    var l = m.l, h = m.h, s = '', i, x, y, pas = o.pas ? S.tour(o.base || r) : 10, x0 = o.pas ? m.depart[0] % pas - pas / 2 : 0, y0 = o.pas ? m.depart[1] % pas - pas / 2 : 0; if (x0 < 0) x0 += pas; if (y0 < 0) y0 += pas;
    s += '<defs><clipPath id="bord"><rect width="' + f(l) + '" height="' + f(h) + '" rx="3"/></clipPath></defs><rect y=".9" width="' + f(l) + '" height="' + f(h) + '" rx="3" fill="#9cc3c9"/><rect width="' + f(l) + '" height="' + f(h) + '" rx="3" fill="url(#gTapis)"/><g clip-path="url(#bord)">';
    if (o.pas) for (i = -1, y = y0 - pas; y < h; y += pas, i++) for (var j = -1, xx = x0 - pas; xx < l; xx += pas, j++) { if ((i + j) % 2) s += '<rect x="' + f(xx) + '" y="' + f(y) + '" width="' + f(pas) + '" height="' + f(pas) + '" fill="#cfe7ea" opacity=".75"/>'; }
    else { s += '<path d="'; for (x = 10; x < l; x += 10) s += 'M' + x + ' 0V' + f(h); for (y = 10; y < h; y += 10) s += 'M0 ' + y + 'H' + f(l); s += '" stroke="#cbe2e6" stroke-width=".35" fill="none"/>'; }
    (m.zones || []).forEach(function (z) { s += '<rect x="' + f(z[0]) + '" y="' + f(z[1]) + '" width="' + z[2] + '" height="' + z[3] + '" rx="1" fill="' + TEINTES[z[4]] + '"/><rect x="' + f(z[0] + 0.8) + '" y="' + f(z[1] + 0.8) + '" width="' + (z[2] - 1.6) + '" height="' + (z[3] - 1.6) + '" rx=".6" fill="none" stroke="#fff" stroke-width=".3" opacity=".5"/>'; });
    if (m.ligne) s += '<path d="' + chemin(m.ligne) + '" fill="none" stroke="' + TEINTES.noir + '" stroke-width="' + S.LARGE + '" stroke-linecap="round" stroke-linejoin="round"/>';
    if (m.but) { var b = m.but, q = b[2]; s += '<g class="but" transform="translate(' + f(b[0]) + ' ' + f(b[1]) + ')"><circle r="' + (q + 2.6) + '" fill="#ffd968" opacity=".35" class="halo"/><circle r="' + (q + 1) + '" fill="url(#gBut)" stroke="' + TRAIT + '" stroke-width=".45"/><circle r="' + (q - 0.4) + '" fill="none" stroke="#fff" stroke-width=".7" stroke-dasharray="1.800 1.400"/><g transform="scale(' + f(Math.min(1.25, q / 5.2)) + ')"><path d="M-3.600 -.4L0 -3.600 3.600 -.4V3.200H-3.600z" fill="#e8464f" stroke="' + TRAIT + '" stroke-width=".5" stroke-linejoin="round"/><path d="M-2 3.200V.6H2V3.200z" fill="#fff" stroke="' + TRAIT + '" stroke-width=".4"/><path d="M-2 1.500H2M-2 2.400H2" stroke="#9fb0c8" stroke-width=".35"/></g></g>'; }
    (m.etoiles || []).forEach(function (p, i) { s += '<g class="astre astre-' + i + '"><circle cx="' + f(p[0]) + '" cy="' + f(p[1]) + '" r="4.800" fill="#fff3c4" opacity=".8"/><path d="' + etoile(p[0], p[1], 3.7) + '" fill="#ffc02e" stroke="#b8770a" stroke-width=".5" stroke-linejoin="round"/></g>'; });
    s += '<g id="traces"><path id="t-aide" fill="none" stroke="#2fae66" stroke-width="1.500" stroke-linecap="round" stroke-dasharray=".1 3"/><path id="t-vrai" fill="none" stroke="#ff8a2a" stroke-width="1.500" stroke-linecap="round" stroke-linejoin="round" opacity=".9"/><path id="t-doigt" fill="none" stroke="#7a4fd6" stroke-width="1.700" stroke-linecap="round" stroke-linejoin="round" stroke-dasharray="2.600 2.400"/><g id="t-bout"></g></g>';
    (m.plots || []).forEach(function (p) { s += '<g transform="translate(' + f(p[0]) + ' ' + f(p[1]) + ')"><circle cx=".6" cy=".9" r="' + (p[2] + 0.4) + '" fill="#2d2a45" opacity=".18"/><circle r="' + p[2] + '" fill="#ff7a2f" stroke="' + TRAIT + '" stroke-width=".45"/><circle r="' + f(p[2] * 0.68) + '" fill="#fff"/><circle r="' + f(p[2] * 0.42) + '" fill="#ff7a2f"/><circle r="' + f(p[2] * 0.16) + '" fill="#ffd2b3"/></g>'; });
    s += '</g>'; var ep = 2.3;
    (m.murs || []).forEach(function (w) { s += '<path d="M' + f(w[0] + 0.6) + ' ' + f(w[1] + 0.9) + 'L' + f(w[2] + 0.6) + ' ' + f(w[3] + 0.9) + '" stroke="#2d2a45" stroke-width="' + (ep + 0.6) + '" stroke-linecap="square" opacity=".16"/>'; });
    (m.murs || []).forEach(function (w) { s += '<path d="M' + f(w[0]) + ' ' + f(w[1]) + 'L' + f(w[2]) + ' ' + f(w[3]) + '" stroke="' + TRAIT + '" stroke-width="' + (ep + 0.7) + '" stroke-linecap="square"/>'; });
    (m.murs || []).forEach(function (w) { s += '<path d="M' + f(w[0]) + ' ' + f(w[1]) + 'L' + f(w[2]) + ' ' + f(w[3]) + '" stroke="#ef6a5b" stroke-width="' + ep + '" stroke-linecap="square"/>'; });
    (m.murs || []).forEach(function (w) { var L = Math.hypot(w[2] - w[0], w[3] - w[1]), n = Math.max(1, Math.round(L / 3)); for (var k = 0; k <= n; k++) s += '<circle cx="' + f(w[0] + (w[2] - w[0]) * k / n) + '" cy="' + f(w[1] + (w[3] - w[1]) * k / n) + '" r=".72" fill="#ff9c8c" stroke="#b8392f" stroke-width=".22"/>'; });
    // la règle : les centimètres, et un tour de roue
    var T = S.tour(r), yb = h + 2; s += '<g><rect y="' + f(yb) + '" width="' + f(l) + '" height="' + (BAS - 2.4) + '" rx="1" fill="url(#gRegle)" stroke="#c4943a" stroke-width=".3"/>';
    if (!o.pas) { s += '<path d="'; for (x = 0; x < l; x += 5) s += 'M' + x + ' ' + f(yb) + 'v' + (x % 10 ? 0.9 : 1.6); s += '" stroke="#8a6420" stroke-width=".28"/>'; for (x = 20; x < l - 3; x += 20) s += '<text x="' + x + '" y="' + f(yb + 4.2) + '" font-size="2.900" text-anchor="middle" fill="#6d4d14">' + x + '</text>'; }
    s += '<g class="untour"><rect x=".8" y="' + f(yb + (o.pas ? 1.1 : 1.9)) + '" width="' + f(T) + '" height="' + (o.pas ? 2.4 : 1.5) + '" rx=".7" fill="#ff8a2a" stroke="' + TRAIT + '" stroke-width=".3"/>' + (o.pas ? '<circle cx="' + f(T + 3.4) + '" cy="' + f(yb + 2.3) + '" r="1.800" fill="#2b2937"/><circle cx="' + f(T + 3.4) + '" cy="' + f(yb + 2.3) + '" r=".7" fill="#ffd257"/>' : '') + '</g></g>';
    s += '<g id="sens"><path id="echo" fill="#2aa7d8" opacity=".25"/><circle id="lampe" r="1.500" fill="#fff" stroke="#8a63e6" stroke-width=".5" opacity="0"/></g><g id="rivet">' + robot(r) + '</g><g id="dessus"></g>';
    return '<svg viewBox="-1.500 -1.500 ' + f(l + 3) + ' ' + f(h + BAS + 2) + '" role="img" aria-label="Le tapis, vu de haut">' + s + '</svg>';
  }

  /* ---------- les blocs ---------- */
  var FL = ' fill="none" stroke="#fff" stroke-width="4.200" stroke-linecap="round" stroke-linejoin="round"';
  function capteur(k) {                                                                 // l'image de la question
    if (k.q === 'couleur') return '<svg viewBox="0 0 40 40" aria-hidden="true"><circle cx="20" cy="20" r="14" fill="' + TEINTES[k.v] + '" stroke="#fff" stroke-width="4"/>' + (k.v === 'blanc' ? '<circle cx="20" cy="20" r="12" fill="none" stroke="' + TRAIT + '" stroke-width="1.500"/>' : '') + (k.non ? '<path d="M8 32L32 8" stroke="' + TRAIT + '" stroke-width="7" stroke-linecap="round"/><path d="M8 32L32 8" stroke="#fff" stroke-width="3.500" stroke-linecap="round"/>' : '') + '</svg>';
    if (k.q === 'distance') return '<svg viewBox="0 0 40 40" aria-hidden="true"><path d="M8 20h.01M14 13q4 7 0 14M21 8.500q7 11.500 0 23" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/><path d="M33 6v28" stroke="#ffb4a8" stroke-width="5" stroke-linecap="round"/></svg>';
    return '<svg viewBox="0 0 40 40" aria-hidden="true"><path d="M12 8q12 12 0 24" fill="none" stroke="#ffd0b5" stroke-width="5" stroke-linecap="round"/><path d="M30 6v28" stroke="#fff" stroke-width="5" stroke-linecap="round"/>' + (k.non ? '<path d="M7 33L33 7" stroke="' + TRAIT + '" stroke-width="4" stroke-linecap="round"/>' : '') + '</svg>';
  }
  function roueIcone(x, y, r) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + TRAIT + '"/><circle cx="' + x + '" cy="' + y + '" r="' + f(r * 0.4) + '" fill="#ffd257"/>'; }
  function icone(b) {
    var s = '', G = b.c === 'G';
    switch (b.t) {
      case 'A': s = '<path d="M20 33V8M10.500 17L20 7.500 29.500 17"' + FL + '/>'; break; case 'R': s = '<path d="M20 7V32M10.500 23L20 32.500 29.500 23"' + FL + '/>'; break;
      case 'V': s = '<g' + (G ? ' transform="matrix(-1 0 0 1 40 0)"' : '') + '><path d="M11 33V22a8 8 0 0 1 8 -8H30M23.500 6.500L31.500 14 23.500 21.500"' + FL + '/></g>'; break;
      case 'P': s = '<g' + (G ? ' transform="matrix(-1 0 0 1 40 0)"' : '') + '><path d="M9 31V10M3.500 15.500L9 9.500 14.500 15.500M31 9V30M25.500 24.500L31 30.500 36.500 24.500"' + FL.replace('4.200', '3.600') + '/><path d="M15.500 24q4.500 4 9 0" fill="none" stroke="#fff" stroke-width="2.200" opacity=".7"/></g>'; break;
      case 'M': [[8, b.g === undefined ? 50 : b.g], [23, b.d === undefined ? 50 : b.d]].forEach(function (q) { var k = Math.abs(q[1]) / 100 * 26; s += '<rect x="' + q[0] + '" y="6" width="9" height="28" rx="4" fill="#fff" opacity=".35"/><rect x="' + q[0] + '" y="' + f(q[1] < 0 ? 7 : 33 - k) + '" width="9" height="' + f(Math.max(3, k)) + '" rx="3.500" fill="' + (q[1] < 0 ? '#ffb4a8' : '#fff') + '"/>'; }); break;
      case 'W': s = '<circle cx="20" cy="21" r="13"' + FL + '/><path d="M20 13v8l5 4"' + FL.replace('4.200', '3.400') + '/>'; break;
      case 'S': s = '<path d="M13.500 6h13L34 13.500v13L26.500 34h-13L6 26.500v-13z" fill="#e8464f" stroke="#fff" stroke-width="3" stroke-linejoin="round"/><path d="M14 14h12v12H14z" fill="#fff"/>'; break;
      case 'J': s = '<path d="M20 35V17M12.500 23.500L20 16 27.500 23.500"' + FL + '/><path d="M7 7.500H33" stroke="' + (b.k && b.k.q === 'couleur' ? TEINTES[b.k.v] : '#ffd0b5') + '" stroke-width="7" stroke-linecap="round"/>'; break;
      case 'B': s = '<path d="M31.500 14A13 13 0 1 0 33 22M32.500 6v9h-9"' + FL + '/>'; break; case 'T': s = '<path d="M20 20c-4 -6 -7 -8 -10 -8a8 8 0 0 0 0 16c3 0 6 -2 10 -8s7 -8 10 -8a8 8 0 0 1 0 16c-3 0 -6 -2 -10 -8z"' + FL + '/>'; break;
      case 'Q': s = '<path d="M31.500 12A13.500 13.500 0 1 0 33.500 22M32.500 4v9h-9"' + FL.replace('4.200', '3.400') + '/><path d="M12.500 21q7.500 -8 15 0q-7.500 8 -15 0z" fill="#fff"/><circle cx="20" cy="21" r="2.600" fill="' + TRAIT + '"/>'; break;
      case 'I': s = '<path d="M20 35V24M20 24L9 12V7M20 24L31 12V7"' + FL + '/><circle cx="20" cy="24" r="5" fill="#ffd257" stroke="#fff" stroke-width="2"/>'; break;
      case 'roue': s = roueIcone(20, 20, 14); break; case 'mur': s = '<path d="M7 20h26" stroke="#fff" stroke-width="13"/><path d="M8 20h24M16 15v5M24 20v5" stroke="#ef6a5b" stroke-width="2.500"/>'; break; case 'ligne': s = '<path d="M5 28q9 0 15 -8t15 -8" fill="none" stroke="' + TRAIT + '" stroke-width="7" stroke-linecap="round"/>'; break;
    }
    return '<svg viewBox="0 0 40 40" aria-hidden="true">' + s + '</svg>';
  }
  /* l'image d'un défi : son tapis, en petit, avec Rivet au départ */
  function vignette(d) {
    var m = d.tapis, s = '', t = d.tapis.ligne; s += '<svg class="vignette" viewBox="0 0 ' + f(m.l) + ' ' + f(Math.min(m.h, m.l * 0.72)) + '" preserveAspectRatio="xMidYMid slice" aria-hidden="true"><rect width="200" height="200" fill="#e9f5f6"/>';
    (m.zones || []).forEach(function (z) { s += '<rect x="' + z[0] + '" y="' + z[1] + '" width="' + z[2] + '" height="' + z[3] + '" fill="' + TEINTES[z[4]] + '"/>'; }); if (t) s += '<path d="' + chemin(t) + '" fill="none" stroke="' + TEINTES.noir + '" stroke-width="5" stroke-linecap="round"/>';
    (m.murs || []).forEach(function (w) { s += '<path d="M' + f(w[0]) + ' ' + f(w[1]) + 'L' + f(w[2]) + ' ' + f(w[3]) + '" stroke="#ef6a5b" stroke-width="4" stroke-linecap="round"/>'; }); (m.plots || []).forEach(function (p) { s += '<circle cx="' + f(p[0]) + '" cy="' + f(p[1]) + '" r="' + (p[2] + 1) + '" fill="#ff7a2f" stroke="#fff" stroke-width="1.500"/>'; });
    (m.etoiles || []).forEach(function (p) { s += '<path d="' + etoile(p[0], p[1], 6) + '" fill="#ffc02e" stroke="#b8770a" stroke-width=".8"/>'; });
    if (m.but) s += '<circle cx="' + f(m.but[0]) + '" cy="' + f(m.but[1]) + '" r="8" fill="#ffd968" stroke="' + TRAIT + '" stroke-width="1"/><path d="M' + f(m.but[0] - 4.5) + ' ' + f(m.but[1]) + 'l4.500 -4.500 4.500 4.500v4h-9z" fill="#e8464f"/>';
    if (d.genre === 'prevoir') s += '<path d="M' + f(m.depart[0] + 10) + ' ' + f(m.depart[1]) + 'q14 -2 20 8t22 6" fill="none" stroke="#7a4fd6" stroke-width="3" stroke-dasharray="5 5" stroke-linecap="round"/><text x="' + f(Math.min(m.l - 14, m.depart[0] + 52)) + '" y="' + f(m.depart[1] + 20) + '" font-size="20" fill="#7a4fd6">?</text>';
    s += '<g transform="translate(' + f(m.depart[0]) + ' ' + f(m.depart[1]) + ') rotate(' + m.depart[2] + ') scale(1.250)">' + robot(d.robot) + '</g>';
    if (d.genre === 'reparer') s += '<g transform="translate(' + f(m.l - 15) + ' ' + f(Math.min(m.h, m.l * 0.72) - 14) + ')"><circle r="11" fill="#e8464f" stroke="#fff" stroke-width="2"/><path d="M0 -6V1M0 5.500v.01" stroke="#fff" stroke-width="3.600" stroke-linecap="round"/></g>'; return s + '</svg>';
  }
  /* une roue qui se déroule sur la règle : un tour, une longueur */
  function deroule(r, max) {
    var T = S.tour(r), q = r.d / 2, s = '<rect x="0" y="9" width="' + max + '" height="4.500" rx="1" fill="url(#gRegle)" stroke="#c4943a" stroke-width=".3"/><path d="'; for (var x = 0; x <= max; x += 5) s += 'M' + x + ' 9v' + (x % 10 ? 1 : 1.8); s += '" stroke="#8a6420" stroke-width=".3"/>'; for (x = 10; x < max; x += 10) s += '<text x="' + x + '" y="13" font-size="2.600" text-anchor="middle" fill="#6d4d14">' + x + '</text>';
    s += '<path class="ruban" d="M4 8.600h' + f(T) + '" stroke="#ff8a2a" stroke-width="1" style="--T:' + f(T) + '"/><g class="roule" style="--T:' + f(T) + 'px"><g transform="translate(4 ' + f(8.1 - q) + ')"><g class="tourne"><circle r="' + q + '" fill="#2b2937"/><circle r="' + f(q * 0.62) + '" fill="#ffd257" stroke="' + TRAIT + '" stroke-width=".3"/><path d="M0 ' + -f(q * 0.55) + 'V' + f(q * 0.55) + 'M' + -f(q * 0.55) + ' 0H' + f(q * 0.55) + '" stroke="' + TRAIT + '" stroke-width=".4"/><circle cy="' + f(q * 0.8) + '" r=".45" fill="#e8464f"/></g></g></g>';
    return '<svg viewBox="-1 -1 ' + (max + 2) + ' 15.500" role="img" aria-label="En un tour, cette roue avance de ' + String(Math.round(T * 10) / 10).replace('.', ',') + ' centimètres">' + s + '</svg>';
  }
  var D = { defs: defs, ami: ami, robot: robot, tapis: tapis, chemin: chemin, icone: icone, capteur: capteur, vignette: vignette, deroule: deroule, TEINTES: TEINTES, etoile: etoile, BAS: BAS };
  if (typeof module === 'object' && module.exports) module.exports = D; else racine.Dessins = D;
})(typeof self !== 'undefined' ? self : this);
