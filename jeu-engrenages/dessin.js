// L’atelier des engrenages : tous les dessins (SVG écrit à la main, aucune image).
// Les roues sont dessinées avec une dent centrée sur l'angle 0 : c'est la convention de sim.js pour caler les phases.
(function () {
  'use strict';
  var S = window.Sim, ENCRE = '#22304f', CREME = '#fff4dc';
  var COUL = { 10: '#ff6b5e', 20: '#f6b93b', 30: '#2fb9a5', 40: '#8f7be6' }, CLAIR = { 10: '#ffa197', 20: '#ffdc85', 30: '#86e2d3', 40: '#bdb0f7' };
  var ROBOT = ['#6fa8ff', '#2fb9a5', '#f6b93b', '#ff6b5e', '#8f7be6', '#ff9ad5'];
  function f(v) { return Math.round(v * 100) / 100; }
  function pol(r, a) { return f(r * Math.cos(a)) + ' ' + f(r * Math.sin(a)); }

  var cache = {};
  function dents(z) {
    if (cache[z]) return cache[z];
    var r = S.rayon(z), ra = r + 5, rf = r - 6, p = S.TAU / z, d = '', k, c;
    for (k = 0; k < z; k++) {
      c = k * p;
      d += (k ? 'L' : 'M') + pol(rf, c - 0.5 * p) + 'L' + pol(rf, c - 0.27 * p) + 'L' + pol(ra, c - 0.13 * p) + 'L' + pol(ra, c + 0.13 * p) + 'L' + pol(rf, c + 0.27 * p);
    }
    return (cache[z] = d + 'Z');
  }

  // les machines, vues de dessus, dans un disque de rayon 50
  function machine(type, R) {
    var s = '<g transform="scale(' + f(R / 50) + ')">', k, a;
    if (type === 'manege') {
      for (k = 0; k < 8; k++) { a = k * S.TAU / 8; s += '<path d="M0 0L' + pol(50, a) + 'A50 50 0 0 1 ' + pol(50, a + S.TAU / 8) + 'Z" fill="' + (k % 2 ? CREME : '#ff6b5e') + '"/>'; }
      s += '<circle r="50" fill="none" stroke="' + ENCRE + '" stroke-width="4"/>';
      for (k = 0; k < 8; k++) s += '<circle cx="' + pol(41, (k + 0.5) * S.TAU / 8).replace(' ', '" cy="') + '" r="4.5" fill="' + (k % 2 ? '#ff6b5e' : '#ffd24d') + '"/>';
      s += '<circle r="13" fill="#ffd24d" stroke="' + ENCRE + '" stroke-width="4"/><path d="M0 -13V-30l13 5-13 5" fill="#3d8bd9" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>';
    } else if (type === 'helice') {
      for (k = 0; k < 3; k++) s += '<path transform="rotate(' + k * 120 + ')" d="M0 -6C-20 -18 -18 -46 0 -50C14 -42 12 -20 0 -6Z" fill="#dff1ff" stroke="' + ENCRE + '" stroke-width="4" stroke-linejoin="round"/>';
      s += '<circle r="11" fill="#3d8bd9" stroke="' + ENCRE + '" stroke-width="4"/><circle r="3.5" fill="' + CREME + '"/>';
    } else if (type === 'musique') {
      s += '<circle r="50" fill="#4453b5" stroke="' + ENCRE + '" stroke-width="4"/><circle r="37" fill="none" stroke="#8f9cf0" stroke-width="3" stroke-dasharray="2 9" stroke-linecap="round"/>';
      s += '<g fill="' + CREME + '" stroke="none"><ellipse cx="-11" cy="15" rx="9" ry="7" transform="rotate(-20 -11 15)"/><ellipse cx="15" cy="9" rx="9" ry="7" transform="rotate(-20 15 9)"/>' +
        '<path d="M-5 14V-20L24 -27V8h-5V-14L0 -9V14z"/></g>';
    } else {
      for (k = 0; k < 6; k++) s += '<circle cx="' + pol(30, k * S.TAU / 6).replace(' ', '" cy="') + '" r="18" fill="' + (k % 2 ? '#ffd24d' : '#ff9ad5') + '" stroke="' + ENCRE + '" stroke-width="4"/>';
      s += '<circle r="17" fill="' + CREME + '" stroke="' + ENCRE + '" stroke-width="4"/><circle r="5" fill="#ff6b5e"/>';
    }
    return s + '</g>';
  }

  // la partie qui tourne d'une roue : o.machine, o.c (couche du dessus), o.or (roue d'or), o.gris
  function roue(z, o) {
    o = o || {};
    var r = S.rayon(z), rf = r - 6, s = '', n = z >= 40 ? 6 : z >= 30 ? 5 : z >= 20 ? 4 : 0, k;
    var fond = o.or ? '#ffcf3f' : o.gris ? '#8fa3b5' : (COUL[z] || '#6fa8ff'), clair = o.or ? '#ffe68a' : o.gris ? '#b9c7d4' : (CLAIR[z] || '#a9c9ff');
    if (o.c) s += '<path d="' + dents(z) + '" fill="#0b1830" opacity=".25" transform="translate(3 6)"/>';
    s += '<path class="dents" d="' + dents(z) + '" fill="' + fond + '" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>';
    s += '<circle r="' + (rf - 5) + '" fill="' + clair + '"/><circle r="' + (rf - 5) + '" fill="none" stroke="' + ENCRE + '" stroke-width="1.5" opacity=".35"/>';
    if (o.machine) s += machine(o.machine, z <= 10 ? 19 : rf - 17);
    else for (k = 0; k < n; k++) s += '<circle cx="' + pol(rf * 0.57, (k + 0.5) * S.TAU / n).replace(' ', '" cy="') + '" r="' + (z * 0.4 + 1) + '" fill="' + ENCRE + '" opacity=".2"/>';
    if (!(o.machine && z <= 10)) s += '<circle class="repere" cx="0" cy="' + -(rf - 9) + '" r="4.5" fill="#fff" stroke="' + ENCRE + '" stroke-width="2"/>';
    return s;
  }
  var ECLAIR = '<path d="M2.5 -9.5L-5.5 1.5h4.5L-2.5 9.5 5.5 -1.5H1z" fill="#ffd24d" stroke="#ffd24d" stroke-width="1" stroke-linejoin="round"/>';
  // le moyeu, qui ne tourne pas : o.moteur, o.label (nombre de dents écrit), o.machine
  function moyeu(z, o) {
    o = o || {};
    var s = '';
    if (o.label) s = '<circle r="11.5" fill="' + CREME + '" stroke="' + ENCRE + '" stroke-width="2.5"/><text class="nb" y="4.6">' + z + '</text>';
    else if (o.moteur) s = '<circle r="14" fill="' + ENCRE + '" stroke="' + CREME + '" stroke-width="2"/>' + ECLAIR;
    else if (o.machine) s = '';
    else s = '<circle r="9" fill="' + CREME + '" stroke="' + ENCRE + '" stroke-width="2.5"/><circle r="2.6" fill="' + ENCRE + '"/>';
    if (o.moteur && o.label) {
      var ra = S.rayon(z) + 5, x = f(-(ra + 2) * 0.71);
      s += '<g transform="translate(' + x + ' ' + x + ')"><circle r="11" fill="' + ENCRE + '" stroke="' + CREME + '" stroke-width="2"/><g transform="scale(.8)">' + ECLAIR + '</g></g>';
    }
    return s;
  }
  // une flèche courbe de rayon R, centrée sur l'angle mid ; sens +1 : comme les aiguilles d'une montre
  function fleche(R, sens, mid, large, pointe) {
    var e = large || 0.62, a0 = mid - e, a1 = mid + e, t = sens > 0 ? a1 : a0, l = pointe || 11, w = l * 0.72;
    var tx = -Math.sin(t) * sens, ty = Math.cos(t) * sens, nx = Math.cos(t), ny = Math.sin(t), px = R * nx, py = R * ny;
    return '<path d="M' + pol(R, a0) + 'A' + R + ' ' + R + ' 0 ' + (2 * e > Math.PI ? 1 : 0) + ' 1 ' + pol(R, a1) + '"/>' +
      '<path d="M' + f(px - tx * l + nx * w) + ' ' + f(py - ty * l + ny * w) + 'L' + f(px) + ' ' + f(py) + 'L' + f(px - tx * l - nx * w) + ' ' + f(py - ty * l - ny * w) + '"/>';
  }
  function iconeSens(sens) {
    return '<svg viewBox="-30 -30 60 60" class="ic-sens ' + (sens > 0 ? 'h' : 'a') + '" aria-hidden="true">' + fleche(19, sens, -Math.PI / 2 + sens * 0.35, 2.15, 10) + '</svg>';
  }

  // un robot debout, les pieds en (0, 0). o.k : taille, o.coul, o.txt : écrit sur le ventre, o.pend : accroché par les bras
  function robot(o) {
    var c = o.coul || ROBOT[1], k = o.k || 1, bras = o.pend ? '<path d="M-17 -34L-5 -74M17 -34L5 -74"/>' : '<path d="M-18 -32L-27 -20M18 -32L27 -20"/>';
    return '<g transform="scale(' + k + ')" stroke="' + ENCRE + '" stroke-width="' + f(2.6 / k) + '" stroke-linejoin="round" stroke-linecap="round">' +
      '<g fill="none" stroke-width="' + f(5 / k) + '">' + bras + '</g>' +
      '<rect x="-12" y="-11" width="8" height="11" rx="2" fill="#8fa3b5"/><rect x="4" y="-11" width="8" height="11" rx="2" fill="#8fa3b5"/>' +
      '<rect x="-18" y="-41" width="36" height="32" rx="8" fill="' + c + '"/>' +
      '<path d="M0 -62V-71" fill="none"/><circle cx="0" cy="-73" r="3.6" fill="#ff6b5e"/>' +
      '<rect x="-15" y="-63" width="30" height="23" rx="8" fill="' + CREME + '"/>' +
      '<circle cx="-6.5" cy="-53" r="3" fill="' + ENCRE + '" stroke="none"/><circle cx="6.5" cy="-53" r="3" fill="' + ENCRE + '" stroke="none"/>' +
      '<path d="M-5 -46.5q5 4 10 0" fill="none" stroke-width="' + f(2.2 / k) + '"/>' +
      (o.txt ? '<text class="ventre" y="-20.5" stroke="none">' + o.txt + '</text>' : '<circle cx="0" cy="-25" r="5.5" fill="' + CREME + '"/>') + '</g>';
  }
  function robotPoids(p, o) { o = o || {}; o.k = [0.7, 0.78, 1, 1.22][p] || 1; o.coul = ROBOT[p] || ROBOT[0]; return robot(o); }
  // un poids de laiton posé en (0, 0)
  function poids(p) {
    var w = 24 + p * 5, h = 20 + p * 6;
    return '<g stroke="' + ENCRE + '" stroke-width="2.6" stroke-linejoin="round"><rect x="-6" y="' + -(h + 9) + '" width="12" height="11" rx="4" fill="#c98a14"/>' +
      '<path d="M' + -w / 2 + ' 0L' + (-w / 2 + 5) + ' ' + -h + 'H' + (w / 2 - 5) + 'L' + w / 2 + ' 0Z" fill="#f6b93b"/>' +
      '<path d="M' + (-w / 2 + 7) + ' ' + (-h + 5) + 'L' + (-w / 2 + 4) + ' -6" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".55" fill="none"/></g>' +
      '<text class="nb gros" y="' + (-h / 2 + 6) + '">' + p + '</text>';
  }
  function caisse(t, coul, txt) {
    var c = coul || '#d99a5b';
    return '<g stroke="' + ENCRE + '" stroke-width="2.6" stroke-linejoin="round"><rect x="' + -t / 2 + '" y="' + -t + '" width="' + t + '" height="' + t + '" rx="5" fill="' + c + '"/>' +
      '<path d="M' + (-t / 2 + 7) + ' ' + (-t + 7) + 'L' + (t / 2 - 7) + ' -7M' + (t / 2 - 7) + ' ' + (-t + 7) + 'L' + (-t / 2 + 7) + ' -7" fill="none" opacity=".3" stroke-width="5" stroke-linecap="round"/>' +
      '<rect x="' + (-t / 2 + 5) + '" y="' + (-t + 5) + '" width="' + (t - 10) + '" height="' + (t - 10) + '" rx="3" fill="none" opacity=".35"/></g>' +
      (txt ? '<rect x="-19" y="' + (-t / 2 - 10) + '" width="38" height="20" rx="8" fill="' + CREME + '" stroke="' + ENCRE + '" stroke-width="2"/><text class="nb" y="' + (-t / 2 + 4.6) + '">' + txt + '</text>' : '');
  }
  // une poulie de rayon r
  function poulie(r) {
    return '<circle r="' + r + '" fill="#8fa3b5" stroke="' + ENCRE + '" stroke-width="3"/><circle r="' + (r - 6) + '" fill="#c9d6e2" stroke="' + ENCRE + '" stroke-width="1.5"/>' +
      '<g class="rayons-poulie"><path d="M0 ' + -(r - 8) + 'V' + (r - 8) + 'M' + -(r - 8) + ' 0H' + (r - 8) + '" stroke="' + ENCRE + '" stroke-width="2.5" opacity=".45"/></g><circle r="5" fill="' + ENCRE + '"/>';
  }

  // un chariot à roulettes posé en (0, 0), sa charge écrite dessus
  function chariot(t, txt) {
    return '<g transform="translate(0 -11)">' + caisse(t, '#6fa8ff', txt) + '</g><rect x="' + (-t / 2 - 5) + '" y="-14" width="' + (t + 10) + '" height="7" rx="3.5" fill="#8fa3b5" stroke="' + ENCRE + '" stroke-width="2.6"/>' +
      [-1, 1].map(function (c) { return '<g transform="translate(' + f(c * t * 0.3) + ' -7)"><g class="roulette"><circle r="7" fill="' + ENCRE + '"/><circle r="2.6" fill="' + CREME + '"/><path d="M0 -7V-3" stroke="' + CREME + '" stroke-width="2"/></g></g>'; }).join('');
  }
  // Typographie française : espaces insécables devant ! ? ; : et entre un nombre et son unité. Pour du texte seulement (jamais du SVG).
  function typo(t) {
    return String(t).replace(/ ([!?;])/g, '\u202f$1').replace(/ :/g, '\u00a0:').replace(/« /g, '«\u202f').replace(/ »/g, '\u202f»')
      .replace(/(\d) (kg|m|tours?|dents|fois)(?![a-zà-ÿ])/g, '$1\u00a0$2').replace(/(\d) ([×÷=+]) (?=\d)/g, '$1\u00a0$2\u00a0');
  }

  function g(x, y, k, s, plus) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')' + (plus || '') + '">' + s + '</g>'; }
  // les vignettes des ateliers (100 × 100)
  function icone(nom) {
    if (nom === 'roues') return g(36, 58, 0.5, roue(20) + moyeu(20)) + g(73.5, 36.3, 0.5, '<g transform="rotate(48)">' + roue(10) + '</g>' + moyeu(10));
    if (nom === 'vitesse') return g(64, 56, 0.36, roue(30) + moyeu(30)) + g(22.5, 44, 0.36, '<g transform="rotate(14)">' + roue(10) + '</g>' + moyeu(10)) +
      '<path d="M8 20h14M4 30h10M10 70h14M6 80h9" stroke="' + ENCRE + '" stroke-width="4" stroke-linecap="round" opacity=".6"/>';
    if (nom === 'bascule') return '<path d="M50 60L36 84H64Z" fill="#ff6b5e" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>' +
      '<g transform="rotate(-10 50 58)"><rect x="6" y="53" width="88" height="9" rx="4" fill="#d99a5b" stroke="' + ENCRE + '" stroke-width="3"/>' + g(20, 53, 0.62, robotPoids(1)) + g(66, 53, 0.62, robotPoids(3)) + '</g>';
    if (nom === 'pente') return '<path d="M10 84H92" stroke="' + ENCRE + '" stroke-width="4" stroke-linecap="round"/><path d="M12 30L64 82" stroke="#d99a5b" stroke-width="10" stroke-linecap="round"/>' +
      '<path d="M12 30L64 82" stroke="' + ENCRE + '" stroke-width="3" stroke-linecap="round" opacity=".25"/><rect x="8" y="26" width="7" height="58" rx="3" fill="#8fa3b5" stroke="' + ENCRE + '" stroke-width="2.5"/>' +
      '<circle cx="35" cy="37" r="11" fill="#3d8bd9" stroke="' + ENCRE + '" stroke-width="3"/><circle cx="31.5" cy="33.5" r="3.5" fill="#fff" opacity=".8"/>' +
      '<path d="M80 62l3.5 7.5 8 .9-6 5.4 1.7 7.9-7.2-4-7.2 4 1.7-7.9-6-5.4 8-.9z" fill="#ffd24d" stroke="' + ENCRE + '" stroke-width="2.5" stroke-linejoin="round"/>';
    if (nom === 'poulie') return '<rect x="10" y="8" width="80" height="9" rx="4" fill="#d99a5b" stroke="' + ENCRE + '" stroke-width="3"/><path d="M40 17v12" stroke="' + ENCRE + '" stroke-width="4"/>' +
      '<path d="M24 34V62M56 34V78" stroke="#fff" stroke-width="5"/><path d="M24 34V62M56 34V78" stroke="' + ENCRE + '" stroke-width="2" stroke-dasharray="4 4"/>' +
      g(40, 34, 0.66, poulie(24)) + g(24, 92, 0.62, caisse(48)) + '<circle cx="56" cy="84" r="7" fill="none" stroke="#ff6b5e" stroke-width="5"/>';
    if (nom === 'plan') return '<path d="M6 86H94" stroke="' + ENCRE + '" stroke-width="4" stroke-linecap="round"/><rect x="66" y="40" width="28" height="46" fill="#d99a5b" stroke="' + ENCRE + '" stroke-width="3"/>' +
      '<path d="M10 86L66 40V52L24 86Z" fill="#c98548" stroke="' + ENCRE + '" stroke-width="3" stroke-linejoin="round"/>' +
      '<g transform="translate(40 61) rotate(-39.4)">' + g(0, 0, 0.62, chariot(34)) + '</g>' + g(80, 40, 0.42, robotPoids(2));
    return g(50, 52, 0.62, roue(20, { machine: 'manege' })) + g(86, 80, 0.36, '<g transform="rotate(20)">' + roue(10) + '</g>') + g(14, 22, 0.36, roue(10, { machine: 'fleur' }));
  }

  // le mur de l’atelier
  function decor() {
    var s = '<defs><linearGradient id="mur" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#0f3440"/><stop offset=".7" stop-color="#17505c"/><stop offset="1" stop-color="#1d6470"/></linearGradient>' +
      '<radialGradient id="lampe"><stop offset="0" stop-color="#ffe9a8" stop-opacity=".55"/><stop offset="1" stop-color="#ffe9a8" stop-opacity="0"/></radialGradient></defs>' +
      '<rect width="1200" height="800" fill="url(#mur)"/>', k, x, y;
    for (y = 0; y < 5; y++) for (x = 0; x < 7; x++) s += '<rect x="' + (x * 180 - (y % 2) * 90 + 6) + '" y="' + (y * 140 + 6) + '" width="168" height="128" rx="10" fill="none" stroke="#0c2c36" stroke-width="3" opacity=".45"/>';
    function grande(cx, cy, z, k2, d, sens, ph) {
      return '<g transform="translate(' + cx + ' ' + cy + ') scale(' + k2 + ')"><g class="lent' + (sens < 0 ? ' inv' : '') + '" style="animation-duration:' + d + 's"><path transform="rotate(' + (ph || 0) + ')" d="' + dents(z) + '" fill="#1f5c69" stroke="#0c2c36" stroke-width="2"/>' +
        '<circle r="' + (S.rayon(z) - 28) + '" fill="#17505c" stroke="#0c2c36" stroke-width="2"/><path d="M0 ' + -(S.rayon(z) - 30) + 'V' + (S.rayon(z) - 30) + 'M' + -(S.rayon(z) - 30) + ' 0H' + (S.rayon(z) - 30) + '" stroke="#1f5c69" stroke-width="16"/>' +
        '<circle r="16" fill="#0c2c36"/></g></g>';
    }
    s += grande(150, 620, 40, 1.7, 80, 1) + grande(150 + 1.7 * 180, 620, 20, 1.7, 40, -1, 9) + grande(1050, 190, 30, 1.6, 60, -1) + grande(1050 - 1.6 * 120, 190, 10, 1.6, 20, 1, 18) + grande(700, 760, 30, 1.3, 60, 1);
    // tuyaux, lampes, étagère
    s += '<path d="M-10 130H330Q360 130 360 160V294" fill="none" stroke="#0c2c36" stroke-width="26"/><path d="M-10 130H330Q360 130 360 160V294" fill="none" stroke="#e58a4e" stroke-width="18"/>' +
      '<path d="M-10 124H330" stroke="#ffb27a" stroke-width="4" opacity=".7"/><rect x="342" y="280" width="36" height="20" rx="5" fill="#c9702f" stroke="#0c2c36" stroke-width="4"/>' +
      '<rect x="96" y="114" width="20" height="32" rx="5" fill="#c9702f" stroke="#0c2c36" stroke-width="4"/><rect x="236" y="114" width="20" height="32" rx="5" fill="#c9702f" stroke="#0c2c36" stroke-width="4"/>';
    [[930, 70], [1110, 112]].forEach(function (l) {
      s += '<path d="M' + l[0] + ' 0V' + (l[1] - 30) + '" stroke="#0c2c36" stroke-width="4"/><circle cx="' + l[0] + '" cy="' + (l[1] + 10) + '" r="130" fill="url(#lampe)"/>' +
        '<path d="M' + (l[0] - 34) + ' ' + l[1] + 'Q' + l[0] + ' ' + (l[1] - 56) + ' ' + (l[0] + 34) + ' ' + l[1] + 'Z" fill="#ffd24d" stroke="#0c2c36" stroke-width="4" stroke-linejoin="round"/>' +
        '<circle cx="' + l[0] + '" cy="' + (l[1] + 6) + '" r="9" fill="#fff4dc"/>';
    });
    s += '<rect x="820" y="560" width="330" height="14" rx="5" fill="#d99a5b" stroke="#0c2c36" stroke-width="4"/><path d="M850 574v34M1120 574v34" stroke="#0c2c36" stroke-width="6" stroke-linecap="round"/>' +
      g(880, 560, 1.1, robotPoids(2)) + g(960, 560, 0.9, caisse(50, '#d99a5b')) + g(1040, 560, 1.0, robotPoids(3)) + g(1105, 560, 0.8, caisse(44, '#6fa8ff'));
    for (k = 0; k < 14; k++) s += '<circle cx="' + (40 + k * 86) + '" cy="786" r="5" fill="#0c2c36" opacity=".6"/>';
    return s;
  }

  window.Dessin = { ENCRE: ENCRE, CREME: CREME, COUL: COUL, ROBOT: ROBOT, f: f, pol: pol, dents: dents, roue: roue, moyeu: moyeu, machine: machine, fleche: fleche, iconeSens: iconeSens,
    robot: robot, robotPoids: robotPoids, poids: poids, caisse: caisse, chariot: chariot, typo: typo, poulie: poulie, icone: icone, decor: decor, g: g,
    ETOILE: '<svg viewBox="0 0 24 24"><path d="M12 2l2.9 6.6 7.1.7-5.4 4.8 1.6 7L12 17.4 5.8 21.1l1.6-7L2 9.3l7.1-.7z" fill="#ffd24d" stroke="#e0a11b" stroke-width="1.2" stroke-linejoin="round"/></svg>',
    SUITE: '<svg viewBox="0 0 24 24"><path d="M5 12h14M13 6l6 6-6 6"/></svg>' };
})();
