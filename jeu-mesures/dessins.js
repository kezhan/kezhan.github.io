// L'atelier des mesures : tous les dessins, en SVG, tracés à la main (aucune image à télécharger).
// Chaque fonction rend un morceau de SVG (du texte) ; jeu.js les assemble. Les longueurs sont en pixels de la scène.
(function (racine) {
  'use strict';
  var D = {}, C = { encre: '#3b2a1a', bois: '#e2ad6c', bois2: '#c58a4a', bois3: '#8a5a2b', acier: '#b9c4cc', acier2: '#7d8b95', jaune: '#ffc93c', jaune2: '#e0a21c',
    rouge: '#e2574c', vert: '#58b368', bleu: '#3d8fb8', eau: '#6cc3ea', eau2: '#3f9fd0', creme: '#fff6e5', laiton: '#e8b84a', laiton2: '#b98822' };
  var COULEURS = ['#e2574c', '#3d8fb8', '#58b368', '#f28c38', '#9a6cc9', '#e36aa0', '#2fae9f'];
  var uid = 0;
  function n(x) { return Math.round(x * 10) / 10; }
  D.C = C; D.COULEURS = COULEURS;
  D.svg = function (dedans, vb, cls) { return '<svg viewBox="' + vb + '"' + (cls ? ' class="' + cls + '"' : '') + ' aria-hidden="true" focusable="false">' + dedans + '</svg>'; };

  /* ───────── Bricole le castor ───────── */
  D.castor = function (humeur) {
    var joie = humeur === 'joie';
    return D.svg('<g class="castor">' +
      '<circle cx="27" cy="34" r="13" fill="#8a5630"/><circle cx="93" cy="34" r="13" fill="#8a5630"/><circle cx="27" cy="34" r="6.500" fill="#d99a7a"/><circle cx="93" cy="34" r="6.500" fill="#d99a7a"/>' +
      '<ellipse cx="60" cy="66" rx="45" ry="41" fill="#a86a3c"/><ellipse cx="60" cy="83" rx="27" ry="20" fill="#ecd0a8"/>' +
      '<path d="M19 46Q60-12 101 46Q60 30 19 46Z" fill="' + C.jaune + '"/><path d="M17 47Q60 28 103 47Q108 54 99 53Q60 40 21 53Q12 54 17 47Z" fill="' + C.jaune2 + '"/><circle cx="60" cy="22" r="4" fill="' + C.jaune2 + '"/>' +
      '<g transform="rotate(-24 96 40)"><rect x="88" y="16" width="7" height="34" rx="1.500" fill="' + C.rouge + '"/><path d="M88 16h7l-3.500-9z" fill="#f1d3a8"/><path d="M90.300 10.500h2.400l-1.200-3.500z" fill="' + C.encre + '"/></g>' +
      '<g class="yeux">' + (joie ? '<path d="M37 60q7-9 14 0M69 60q7-9 14 0" fill="none" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/>'
        : '<circle cx="44" cy="59" r="6" fill="' + C.encre + '"/><circle cx="76" cy="59" r="6" fill="' + C.encre + '"/><circle cx="46" cy="57" r="2" fill="#fff"/><circle cx="78" cy="57" r="2" fill="#fff"/>') + '</g>' +
      '<ellipse cx="60" cy="73" rx="9" ry="6.500" fill="#4a2c1a"/><path d="M60 79v5M48 86q12 ' + (joie ? 12 : 7) + ' 24 0" fill="none" stroke="#4a2c1a" stroke-width="3" stroke-linecap="round"/>' +
      '<path d="M53 88h14v' + (joie ? 13 : 10) + 'q-7 3-14 0z" fill="#fff" stroke="#4a2c1a" stroke-width="2" stroke-linejoin="round"/><path d="M60 88v' + (joie ? 13 : 10) + '" stroke="#4a2c1a" stroke-width="1.500"/>' +
      (joie ? '<circle cx="30" cy="76" r="6" fill="#e98b6e" opacity=".6"/><circle cx="90" cy="76" r="6" fill="#e98b6e" opacity=".6"/>' : '') + '</g>', '0 0 120 112', 'bricole');
  };
  // Bricole debout, de profil simplifié : il sert de repère (1 m) pour estimer les grandes longueurs
  D.castorDebout = function (x, y, h) {
    var s = h / 100;
    return '<g transform="translate(' + n(x) + ' ' + n(y - h) + ') scale(' + n(s) + ')"><ellipse cx="34" cy="97" rx="26" ry="5" fill="#000" opacity=".1"/><path d="M52 86q22 6 20-14q-12 4-22 2z" fill="#6f4425"/>' +
      '<rect x="14" y="44" width="40" height="50" rx="16" fill="#a86a3c"/><rect x="18" y="56" width="32" height="38" rx="8" fill="' + C.bleu + '"/><path d="M22 56V46M46 56V46" stroke="' + C.bleu + '" stroke-width="5"/><rect x="28" y="64" width="12" height="9" rx="2" fill="#2c6f92"/>' +
      '<ellipse cx="22" cy="96" rx="11" ry="4.500" fill="#6f4425"/><ellipse cx="46" cy="96" rx="11" ry="4.500" fill="#6f4425"/>' +
      '<circle cx="14" cy="14" r="7" fill="#8a5630"/><circle cx="54" cy="14" r="7" fill="#8a5630"/><ellipse cx="34" cy="28" rx="25" ry="22" fill="#a86a3c"/><ellipse cx="34" cy="37" rx="14" ry="10" fill="#ecd0a8"/>' +
      '<path d="M11 18Q34-12 57 18Q34 9 11 18Z" fill="' + C.jaune + '"/><circle cx="25" cy="25" r="3.200" fill="' + C.encre + '"/><circle cx="43" cy="25" r="3.200" fill="' + C.encre + '"/><ellipse cx="34" cy="32" rx="5" ry="3.500" fill="#4a2c1a"/><rect x="30" y="39" width="8" height="6" rx="1" fill="#fff" stroke="#4a2c1a"/></g>';
  };

  /* ───────── les choses longues (couchées, de x à x + L, centrées sur y) ───────── */
  var LONGS = {
    crayon: function (x, y, L, e, c) {
      var p = Math.min(e * 1.3, L * 0.3), g = Math.min(e * 0.6, L * 0.12);
      return '<rect x="' + n(x) + '" y="' + n(y - e / 2) + '" width="' + n(g + 2) + '" height="' + n(e) + '" rx="' + n(e * 0.25) + '" fill="#f29bb0"/><rect x="' + n(x + g) + '" y="' + n(y - e / 2) + '" width="' + n(g * 0.7) + '" height="' + n(e) + '" fill="' + C.acier + '"/>' +
        '<rect x="' + n(x + g * 1.7) + '" y="' + n(y - e / 2) + '" width="' + n(L - p - g * 1.7 + 0.5) + '" height="' + n(e) + '" fill="' + c + '"/><rect x="' + n(x + g * 1.7) + '" y="' + n(y - e / 2) + '" width="' + n(L - p - g * 1.7 + 0.5) + '" height="' + n(e * 0.3) + '" fill="#fff" opacity=".28"/>' +
        '<path d="M' + n(x + L - p) + ' ' + n(y - e / 2) + 'L' + n(x + L) + ' ' + n(y) + 'L' + n(x + L - p) + ' ' + n(y + e / 2) + 'Z" fill="#f1d3a8"/><path d="M' + n(x + L - p * 0.35) + ' ' + n(y - e * 0.175) + 'L' + n(x + L) + ' ' + n(y) + 'L' + n(x + L - p * 0.35) + ' ' + n(y + e * 0.175) + 'Z" fill="' + C.encre + '"/>';
    },
    planche: function (x, y, L, e) {
      return '<rect x="' + n(x) + '" y="' + n(y - e / 2) + '" width="' + n(L) + '" height="' + n(e) + '" rx="' + n(Math.min(3, e * 0.12)) + '" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="1.500"/>' +
        '<path d="M' + n(x + L * 0.08) + ' ' + n(y - e * 0.18) + 'h' + n(L * 0.5) + 'M' + n(x + L * 0.3) + ' ' + n(y + e * 0.2) + 'h' + n(L * 0.6) + '" stroke="' + C.bois2 + '" stroke-width="1.500" stroke-linecap="round" fill="none" opacity=".8"/>';
    },
    echelle: function (x, y, L, e) {
      var s = '', k = Math.max(2, Math.round(L / (e * 0.8))), i;
      for (i = 0; i < k; i++) s += '<rect x="' + n(x + L * (i + 0.5) / k - e * 0.07) + '" y="' + n(y - e * 0.42) + '" width="' + n(e * 0.14) + '" height="' + n(e * 0.84) + '" fill="' + C.bois2 + '"/>';
      return s + '<rect x="' + n(x) + '" y="' + n(y - e / 2) + '" width="' + n(L) + '" height="' + n(e * 0.2) + '" rx="2" fill="' + C.bois + '" stroke="' + C.bois3 + '"/><rect x="' + n(x) + '" y="' + n(y + e * 0.3) + '" width="' + n(L) + '" height="' + n(e * 0.2) + '" rx="2" fill="' + C.bois + '" stroke="' + C.bois3 + '"/>';
    },
    pinceau: function (x, y, L, e, c) {
      var p = Math.min(e * 1.4, L * 0.3), v = Math.min(e * 0.8, L * 0.16);
      return '<rect x="' + n(x) + '" y="' + n(y - e * 0.3) + '" width="' + n(L - p - v + 1) + '" height="' + n(e * 0.6) + '" rx="' + n(e * 0.3) + '" fill="' + C.bois + '" stroke="' + C.bois3 + '"/>' +
        '<rect x="' + n(x + L - p - v) + '" y="' + n(y - e * 0.42) + '" width="' + n(v) + '" height="' + n(e * 0.84) + '" fill="' + C.acier + '" stroke="' + C.acier2 + '"/>' +
        '<path d="M' + n(x + L - p) + ' ' + n(y - e / 2) + 'h' + n(p * 0.55) + 'q' + n(p * 0.45) + ' ' + n(e * 0.1) + ' ' + n(p * 0.45) + ' ' + n(e / 2) + 'q0 ' + n(e * 0.4) + ' ' + n(-p * 0.45) + ' ' + n(e / 2) + 'h' + n(-p * 0.55) + 'z" fill="' + (c || C.rouge) + '"/>';
    },
    vis: function (x, y, L, e) {
      var t = Math.min(e * 0.5, L * 0.14), s = '', k = Math.max(2, Math.round((L - t) / (e * 0.34))), pas = (L - t - e * 0.5) / k, i;
      for (i = 0; i < k; i++) s += '<path d="M' + n(x + t + i * pas + pas * 0.2) + ' ' + n(y - e * 0.3) + 'l' + n(pas * 0.6) + ' ' + n(e * 0.6) + '" stroke="' + C.acier2 + '" stroke-width="1.600"/>';
      return '<path d="M' + n(x + t) + ' ' + n(y - e * 0.26) + 'H' + n(x + L - e * 0.5) + 'L' + n(x + L) + ' ' + n(y) + 'L' + n(x + L - e * 0.5) + ' ' + n(y + e * 0.26) + 'H' + n(x + t) + 'Z" fill="' + C.acier + '" stroke="' + C.acier2 + '"/>' + s +
        '<rect x="' + n(x) + '" y="' + n(y - e / 2) + '" width="' + n(t) + '" height="' + n(e) + '" rx="' + n(t * 0.3) + '" fill="' + C.acier2 + '"/>';
    },
    clou: function (x, y, L, e) {
      var t = Math.min(e * 0.3, L * 0.1);
      return '<path d="M' + n(x + t) + ' ' + n(y - e * 0.16) + 'H' + n(x + L - e * 0.7) + 'L' + n(x + L) + ' ' + n(y) + 'L' + n(x + L - e * 0.7) + ' ' + n(y + e * 0.16) + 'H' + n(x + t) + 'Z" fill="' + C.acier + '" stroke="' + C.acier2 + '"/>' +
        '<rect x="' + n(x) + '" y="' + n(y - e / 2) + '" width="' + n(t) + '" height="' + n(e) + '" rx="' + n(t * 0.4) + '" fill="' + C.acier2 + '"/>';
    },
    cheville: function (x, y, L, e) {
      var s = '', i;
      for (i = 1; i < 4; i++) s += '<path d="M' + n(x + e * 0.3) + ' ' + n(y - e / 2 + e * i / 4) + 'H' + n(x + L - e * 0.3) + '" stroke="' + C.bois2 + '" stroke-width="1.200"/>';
      return '<rect x="' + n(x) + '" y="' + n(y - e / 2) + '" width="' + n(L) + '" height="' + n(e) + '" rx="' + n(e * 0.28) + '" fill="' + C.bois + '" stroke="' + C.bois3 + '"/>' + s;
    }
  };
  D.long = function (sorte, x, y, L, e, c) { return (LONGS[sorte] || LONGS.planche)(x, y, L, e, c || COULEURS[0]); };
  D.debout = function (sorte, x, y, L, e, c) { return '<g transform="rotate(-90 ' + n(x) + ' ' + n(y) + ')">' + D.long(sorte, x, y, L, e, c) + '</g>'; };   // dressé : part de (x, y) et monte
  D.cube = function (x, y, c, i) {
    var k = COULEURS[(i || 0) % COULEURS.length];
    return '<rect x="' + n(x + 1) + '" y="' + n(y + 1) + '" width="' + n(c - 2) + '" height="' + n(c - 2) + '" rx="' + n(c * 0.16) + '" fill="' + k + '" stroke="rgba(0,0,0,.25)" stroke-width="1.500"/>' +
      '<rect x="' + n(x + c * 0.16) + '" y="' + n(y + c * 0.14) + '" width="' + n(c * 0.68) + '" height="' + n(c * 0.2) + '" rx="' + n(c * 0.1) + '" fill="#fff" opacity=".35"/>';
  };
  D.bille = function (x, y, r, i) {
    return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + COULEURS[((i || 0) * 3 + 1) % COULEURS.length] + '" stroke="rgba(0,0,0,.25)" stroke-width="1.500"/><circle cx="' + n(x - r * 0.3) + '" cy="' + n(y - r * 0.35) + '" r="' + n(r * 0.28) + '" fill="#fff" opacity=".7"/>';
  };

  /* ───────── la règle ───────── */
  // x0 : l'abscisse du zéro (même si la règle est cassée et commence plus loin) ; y : le bord du haut ; e : pixels par millimètre
  D.regleBoite = function (e, cm, debut) {
    var marge = debut ? 0 : 6 * e;
    return { gauche: debut ? debut * 10 * e : -marge, largeur: (cm - (debut || 0)) * 10 * e + marge + 6 * e, haut: Math.max(46, Math.min(92, 13 * e)) };
  };
  // simple : the first ruler, with the centimetres only
  D.regle = function (x0, y, e, cm, debut, simple) {
    var b = D.regleBoite(e, cm, debut), xg = x0 + b.gauche, s, i, h, f = Math.max(11, Math.min(22, e * 3.4)), fin = e >= 2.2;
    if (debut) {
      s = '<path d="M' + n(xg - 4) + ' ' + n(y) + 'l5 ' + n(b.haut * 0.22) + 'l-7 ' + n(b.haut * 0.2) + 'l8 ' + n(b.haut * 0.2) + 'l-6 ' + n(b.haut * 0.2) + 'l4 ' + n(b.haut * 0.18) + 'H' + n(xg + b.largeur - 5) + 'q5 0 5-5V' + n(y + 5) + 'q0-5-5-5Z" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="1.500"/>';
    } else s = '<rect x="' + n(xg) + '" y="' + n(y) + '" width="' + n(b.largeur) + '" height="' + n(b.haut) + '" rx="5" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="1.500"/>';
    s += '<path d="';
    for (i = (debut || 0) * 10; i <= cm * 10; i++) {
      if ((!fin && i % 5) || (simple && i % 10)) continue;
      h = i % 10 === 0 ? b.haut * 0.36 : i % 5 === 0 ? b.haut * 0.26 : b.haut * 0.16;
      s += 'M' + n(x0 + i * e) + ' ' + n(y) + 'v' + n(h);
    }
    s += '" stroke="' + C.encre + '" stroke-width="' + (e < 3 ? 1 : 1.3) + '" fill="none"/>';
    for (i = debut || 0; i <= cm; i++) s += '<text x="' + n(x0 + i * 10 * e) + '" y="' + n(y + b.haut * 0.36 + f) + '" font-size="' + n(f) + '" text-anchor="middle" fill="' + C.encre + '">' + i + '</text>';
    return s + '<text x="' + n(xg + b.largeur - 8) + '" y="' + n(y + b.haut - 6) + '" font-size="' + n(f * 0.8) + '" text-anchor="end" fill="' + C.bois3 + '">cm</text>';
  };

  /* ───────── la balance à plateaux ───────── */
  // (cx, cy) : le pivot ; L : demi-longueur du fléau ; th : l'inclinaison en radians (positive : le plateau droit descend)
  D.balance = function (cx, cy, L, th) {
    var co = Math.cos(th), si = Math.sin(th), pend = L * 0.5, pw = L * 0.8, H = L * 0.95;
    var g = { x: cx - L * co, y: cy - L * si }, d = { x: cx + L * co, y: cy + L * si }, deg = th * 180 / Math.PI;
    function plateau(p) {
      return '<path d="M' + n(p.x) + ' ' + n(p.y) + 'L' + n(p.x - pw * 0.42) + ' ' + n(p.y + pend) + 'M' + n(p.x) + ' ' + n(p.y) + 'L' + n(p.x + pw * 0.42) + ' ' + n(p.y + pend) + '" stroke="' + C.acier2 + '" stroke-width="2" fill="none"/>' +
        '<path d="M' + n(p.x - pw / 2) + ' ' + n(p.y + pend) + 'h' + n(pw) + 'q' + n(-pw * 0.12) + ' ' + n(L * 0.13) + ' ' + n(-pw / 2) + ' ' + n(L * 0.13) + 't' + n(-pw / 2) + ' ' + n(-L * 0.13) + 'z" fill="' + C.laiton + '" stroke="' + C.laiton2 + '" stroke-width="2"/>' +
        '<circle cx="' + n(p.x) + '" cy="' + n(p.y) + '" r="' + n(L * 0.04) + '" fill="' + C.laiton2 + '"/>';
    }
    var s = '<path d="M' + n(cx - L * 0.5) + ' ' + n(cy + H) + 'h' + n(L) + 'l' + n(-L * 0.12) + ' ' + n(-L * 0.14) + 'h' + n(-L * 0.76) + 'z" fill="' + C.bois2 + '" stroke="' + C.bois3 + '" stroke-width="2"/>' +
      '<rect x="' + n(cx - L * 0.045) + '" y="' + n(cy) + '" width="' + n(L * 0.09) + '" height="' + n(H - L * 0.13) + '" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2"/>' +
      // le cadran : trois traits, l'aiguille au milieu quand les deux plateaux pèsent autant
      '<path d="M' + n(cx - L * 0.2) + ' ' + n(cy + L * 0.42) + 'q' + n(L * 0.2) + ' ' + n(L * 0.12) + ' ' + n(L * 0.4) + ' 0" fill="' + C.creme + '" stroke="' + C.bois3 + '" stroke-width="2"/>' +
      '<path d="M' + n(cx) + ' ' + n(cy + L * 0.4) + 'v' + n(L * 0.08) + '" stroke="' + C.vert + '" stroke-width="4" stroke-linecap="round"/>' +
      '<g transform="rotate(' + n(deg) + ' ' + n(cx) + ' ' + n(cy) + ')"><rect x="' + n(cx - L) + '" y="' + n(cy - L * 0.035) + '" width="' + n(2 * L) + '" height="' + n(L * 0.07) + '" rx="' + n(L * 0.03) + '" fill="' + C.laiton + '" stroke="' + C.laiton2 + '" stroke-width="2"/>' +
      '<path d="M' + n(cx) + ' ' + n(cy) + 'v' + n(L * 0.44) + '" stroke="' + C.rouge + '" stroke-width="3.500" stroke-linecap="round"/></g>' +
      '<circle cx="' + n(cx) + '" cy="' + n(cy) + '" r="' + n(L * 0.07) + '" fill="' + C.laiton2 + '"/>' + plateau(g) + plateau(d);
    return { svg: s, g: { x: g.x, y: g.y + pend }, d: { x: d.x, y: d.y + pend }, pw: pw, bas: cy + H };
  };
  D.TAILLE_MASSE = { 1000: 1, 500: 0.84, 200: 0.7, 100: 0.61, 50: 0.53, 20: 0.47, 10: 0.42 };
  D.masse = function (x, y, g, s) {            // une masse marquée en laiton, posée sur (x, y)
    var w = s * D.TAILLE_MASSE[g], h = w * 0.82, t = g >= 1000 ? g / 1000 + '\u00a0kg' : g + '\u00a0g';
    return '<rect x="' + n(x - w * 0.16) + '" y="' + n(y - h - w * 0.16) + '" width="' + n(w * 0.32) + '" height="' + n(w * 0.2) + '" rx="' + n(w * 0.08) + '" fill="' + C.laiton2 + '"/>' +
      '<path d="M' + n(x - w / 2) + ' ' + n(y) + 'V' + n(y - h + w * 0.14) + 'q0 ' + n(-w * 0.14) + ' ' + n(w * 0.14) + ' ' + n(-w * 0.14) + 'h' + n(w * 0.72) + 'q' + n(w * 0.14) + ' 0 ' + n(w * 0.14) + ' ' + n(w * 0.14) + 'V' + n(y) + 'z" fill="' + C.laiton + '" stroke="' + C.laiton2 + '" stroke-width="1.500"/>' +
      '<rect x="' + n(x - w * 0.4) + '" y="' + n(y - h + w * 0.1) + '" width="' + n(w * 0.14) + '" height="' + n(h - w * 0.2) + '" rx="' + n(w * 0.06) + '" fill="#fff" opacity=".4"/>' +
      '<text x="' + n(x) + '" y="' + n(y - h * 0.3) + '" font-size="' + n(Math.max(9.500, w * 0.3)) + '" text-anchor="middle" fill="' + C.encre + '">' + t + '</text>';
  };

  /* ───────── les choses que l'on pèse (dans un carré de 100, posées sur le bas) ───────── */
  var CHOSES = {
    plume: '<path d="M22 92Q30 40 78 10Q84 50 40 84Z" fill="#bfe3f5" stroke="#6fb4d8" stroke-width="3" stroke-linejoin="round"/><path d="M20 96Q40 60 74 18" stroke="#6fb4d8" stroke-width="3" fill="none" stroke-linecap="round"/><path d="M40 62l-12-4M52 46l-12-6M62 34l-10-8M46 70l12 2M58 54l12 0" stroke="#6fb4d8" stroke-width="2"/>',
    ballon: '<path d="M46 92l8 0l-4-8z" fill="#c23b32"/><ellipse cx="50" cy="46" rx="42" ry="44" fill="' + C.rouge + '"/><ellipse cx="34" cy="28" rx="10" ry="15" fill="#fff" opacity=".4" transform="rotate(28 34 28)"/><path d="M50 92q-6 4 0 8" stroke="' + C.encre + '" stroke-width="2" fill="none"/>',
    cle: '<g transform="rotate(-32 50 70)"><rect x="14" y="62" width="70" height="14" rx="5" fill="' + C.acier + '" stroke="' + C.acier2 + '" stroke-width="2.500"/><path d="M14 52a17 17 0 1 0 0 34l6-10h-10v-14h10z" fill="' + C.acier + '" stroke="' + C.acier2 + '" stroke-width="2.500" stroke-linejoin="round"/><circle cx="84" cy="69" r="13" fill="' + C.acier + '" stroke="' + C.acier2 + '" stroke-width="2.500"/><circle cx="84" cy="69" r="5.500" fill="' + C.creme + '" stroke="' + C.acier2 + '" stroke-width="2"/></g>',
    pomme: '<path d="M50 36Q20 22 18 56Q18 90 42 96Q50 92 58 96Q82 90 82 56Q80 22 50 36Z" fill="#e2483d"/><path d="M50 38q-2-14 6-22" stroke="' + C.bois3 + '" stroke-width="4" fill="none" stroke-linecap="round"/><path d="M56 22q14-12 24-2q-12 10-24 2z" fill="' + C.vert + '"/><ellipse cx="34" cy="54" rx="6" ry="11" fill="#fff" opacity=".35" transform="rotate(18 34 54)"/>',
    ourson: '<circle cx="28" cy="20" r="10" fill="#b9814f"/><circle cx="72" cy="20" r="10" fill="#b9814f"/><ellipse cx="50" cy="72" rx="28" ry="25" fill="#c9905a"/><circle cx="50" cy="36" r="25" fill="#c9905a"/><ellipse cx="50" cy="76" rx="15" ry="14" fill="#ecd0a8"/><ellipse cx="50" cy="43" rx="11" ry="8.500" fill="#ecd0a8"/><circle cx="41" cy="31" r="3.500" fill="' + C.encre + '"/><circle cx="59" cy="31" r="3.500" fill="' + C.encre + '"/><ellipse cx="50" cy="40" rx="4" ry="3" fill="' + C.encre + '"/><ellipse cx="24" cy="66" rx="9" ry="13" fill="#b9814f" transform="rotate(24 24 66)"/><ellipse cx="76" cy="66" rx="9" ry="13" fill="#b9814f" transform="rotate(-24 76 66)"/><ellipse cx="34" cy="94" rx="12" ry="6" fill="#b9814f"/><ellipse cx="66" cy="94" rx="12" ry="6" fill="#b9814f"/>',
    pot: '<path d="M20 34q30-40 60 0" fill="none" stroke="' + C.acier2 + '" stroke-width="3.500"/><path d="M16 32h68v56q0 10-34 10T16 88z" fill="' + C.acier + '" stroke="' + C.acier2 + '" stroke-width="2.500"/><ellipse cx="50" cy="32" rx="34" ry="9" fill="#58b368" stroke="' + C.acier2 + '" stroke-width="2.500"/><rect x="24" y="50" width="52" height="30" rx="4" fill="#fff"/><path d="M32 72q10-22 18-6t18-10" stroke="#58b368" stroke-width="5" fill="none" stroke-linecap="round"/><path d="M70 36q4 14 0 22q-5-4-4-22z" fill="#58b368"/>',
    marteau: '<g transform="rotate(-38 50 60)"><rect x="43" y="24" width="14" height="74" rx="6" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2.500"/><path d="M22 8h50q8 0 8 8v8q0 8-8 8H22q-6 0-12-6l-4-6l4-6q6-6 12-6z" fill="' + C.acier2 + '" stroke="#55636d" stroke-width="2.500" stroke-linejoin="round"/><rect x="28" y="12" width="40" height="5" rx="2.500" fill="#fff" opacity=".35"/></g>',
    boule: '<circle cx="50" cy="74" r="24" fill="#7d8b95" stroke="#55636d" stroke-width="2.500"/><path d="M30 66q20-8 40 0M28 78q22 8 44 0" stroke="#55636d" stroke-width="2" fill="none"/><circle cx="41" cy="63" r="6" fill="#fff" opacity=".5"/>',
    rabot: '<path d="M8 70h84v20q0 8-8 8H16q-8 0-8-8z" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2.500"/><path d="M52 70l10-34h14l-6 34z" fill="' + C.acier + '" stroke="' + C.acier2 + '" stroke-width="2.500" stroke-linejoin="round"/><path d="M18 70q-2-26 12-26t12 26z" fill="' + C.bois2 + '" stroke="' + C.bois3 + '" stroke-width="2.500"/><circle cx="84" cy="62" r="8" fill="' + C.bois2 + '" stroke="' + C.bois3 + '" stroke-width="2.500"/><path d="M14 84h72" stroke="' + C.bois2 + '" stroke-width="2"/>',
    caisse: '<path d="M10 52h80l-6 44H16z" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2.500" stroke-linejoin="round"/><path d="M13 66h74M15 81h70" stroke="' + C.bois2 + '" stroke-width="2.500"/><path d="M6 46h88v8H6z" fill="' + C.bois2 + '" stroke="' + C.bois3 + '" stroke-width="2.500" stroke-linejoin="round"/>'
  };
  D.CHOSES = CHOSES;
  D.chose = function (nom, x, y, t) { return '<g transform="translate(' + n(x - t / 2) + ' ' + n(y - t) + ') scale(' + n(t / 100) + ')">' + CHOSES[nom] + '</g>'; };
  D.clous = function (x, y, l, k) {            // un tas de k clous dans la caisse (au plus 60 dessinés)
    var s = '', i, a, b;
    for (i = 0; i < Math.min(60, k); i++) {
      a = ((i * 37) % 100) / 100; b = ((i * 61) % 100) / 100;
      s += '<g transform="translate(' + n(x - l * 0.36 + a * l * 0.72) + ' ' + n(y - 3 - Math.floor(i / 12) * l * 0.07 - b * l * 0.05) + ') rotate(' + n(b * 150 - 75) + ')"><path d="M0-1.500h' + n(l * 0.2) + 'l3 1.500l-3 1.500H0z" fill="' + C.acier2 + '"/><rect x="-1.500" y="-4" width="3" height="8" rx="1" fill="#55636d"/></g>';
    }
    return s;
  };

  /* ───────── bocaux, verres, robinet ───────── */
  // x : le milieu ; y : le fond ; niv de 0 à 1 ; o : { coul, grad: { cap, pas, chiffres, u }, col (goulot), etiquette }
  D.bocal = function (x, y, l, h, niv, o) {
    o = o || {};
    var id = 'mes-c' + (++uid), r = Math.min(l * 0.18, 16), ep = Math.max(3, l * 0.035), hi = h - ep, s, g = o.grad, i, yy, gros, f;
    var haut = y - ep - hi * Math.max(0, Math.min(1, niv)), coul = o.coul || C.eau, coul2 = o.coul2 || C.eau2;
    s = '<clipPath id="' + id + '"><path d="M' + n(x - l / 2 + ep) + ' ' + n(y - h) + 'V' + n(y - ep - r) + 'q0 ' + n(r) + ' ' + n(r) + ' ' + n(r) + 'H' + n(x + l / 2 - ep - r) + 'q' + n(r) + ' 0 ' + n(r) + ' ' + n(-r) + 'V' + n(y - h) + 'z"/></clipPath>' +
      '<path d="M' + n(x - l / 2) + ' ' + n(y - h) + 'V' + n(y - r) + 'q0 ' + n(r) + ' ' + n(r) + ' ' + n(r) + 'H' + n(x + l / 2 - r) + 'q' + n(r) + ' 0 ' + n(r) + ' ' + n(-r) + 'V' + n(y - h) + '" fill="rgba(255,255,255,.55)"/>';
    if (niv > 0.001) s += '<g clip-path="url(#' + id + ')"><rect x="' + n(x - l / 2) + '" y="' + n(haut) + '" width="' + n(l) + '" height="' + n(y - haut) + '" fill="' + coul + '"/>' +
      '<ellipse class="onde" cx="' + n(x) + '" cy="' + n(haut) + '" rx="' + n(l / 2) + '" ry="' + n(Math.min(5, l * 0.04)) + '" fill="' + coul2 + '"/></g>';
    if (g) {
      f = Math.max(10, Math.min(22, hi / (g.cap / g.chiffres) * 0.62, l * 0.13));
      for (i = g.pas; i <= g.cap + 1e-9; i += g.pas) {
        yy = y - ep - hi * (i / g.cap) * (o.plein || 1); gros = Math.abs(i / g.chiffres - Math.round(i / g.chiffres)) < 1e-9;
        s += '<path d="M' + n(x + l / 2 - ep) + ' ' + n(yy) + 'h' + n(-(gros ? l * 0.2 : l * 0.11)) + '" stroke="' + C.encre + '" stroke-width="' + (gros ? 2 : 1.300) + '"/>';
        if (gros) s += '<text x="' + n(x + l / 2 - ep - l * 0.24) + '" y="' + n(yy + f * 0.35) + '" font-size="' + n(f) + '" text-anchor="end" fill="' + C.encre + '">' + Math.round(i) + '</text>';
      }
      s += '<text x="' + n(x - l / 2 + ep + 6) + '" y="' + n(y - h + f * 1.1) + '" font-size="' + n(f) + '" fill="' + C.bois3 + '">' + g.u + '</text>';
    }
    s += '<path d="M' + n(x - l / 2) + ' ' + n(y - h) + 'V' + n(y - r) + 'q0 ' + n(r) + ' ' + n(r) + ' ' + n(r) + 'H' + n(x + l / 2 - r) + 'q' + n(r) + ' 0 ' + n(r) + ' ' + n(-r) + 'V' + n(y - h) + '" fill="none" stroke="#6f93a8" stroke-width="' + n(ep) + '" stroke-linecap="round" stroke-linejoin="round"/>' +
      '<path d="M' + n(x - l / 2 + ep * 2.4) + ' ' + n(y - h * 0.86) + 'V' + n(y - h * 0.3) + '" stroke="#fff" stroke-width="' + n(ep) + '" stroke-linecap="round" opacity=".7"/>';
    return s;
  };
  D.robinet = function (x, y, s, ouvert) {      // le bec est en (x, y) ; le tuyau descend du plafond ; la manette tourne quand on ouvre
    return '<g transform="translate(' + n(x) + ' ' + n(y) + ') scale(' + n(s / 60) + ')"><path d="M-30-900V-52q0 12 12 12h6q12 0 12 12v22" fill="none" stroke="' + C.acier2 + '" stroke-width="15"/><path d="M-30-900V-52q0 12 12 12h6q12 0 12 12v22" fill="none" stroke="' + C.acier + '" stroke-width="8"/>' +
      '<rect x="-11" y="-9" width="22" height="10" rx="3" fill="' + C.acier2 + '"/><rect x="-42" y="-80" width="24" height="16" rx="4" fill="' + C.acier2 + '"/>' +
      '<g transform="rotate(' + (ouvert ? -80 : 0) + ' -30 -72)"><rect x="-36" y="-78" width="40" height="12" rx="6" fill="' + C.rouge + '" stroke="#b63c33" stroke-width="2"/></g><circle cx="-30" cy="-72" r="3.500" fill="#b63c33"/></g>';
  };
  D.sablier = function (x, y, h, f, coul, qte) {    // posé sur (x, y) ; f : part déjà coulée (0 à 1) ; qte : le sable au départ (0 à 1)
    var l = h * 0.5, b = h * 0.08, hb = (h - 2 * b) / 2, ym = y - h / 2, haut = qte * (1 - f), bas = qte * f, k = Math.sqrt(haut), j = Math.sqrt(1 - bas);
    var s = '<path d="M' + n(x - l * 0.42) + ' ' + n(y - h + b) + 'h' + n(l * 0.84) + 'L' + n(x + 3) + ' ' + n(ym) + 'L' + n(x + l * 0.42) + ' ' + n(y - b) + 'h' + n(-l * 0.84) + 'L' + n(x - 3) + ' ' + n(ym) + 'z" fill="rgba(255,255,255,.7)" stroke="#6f93a8" stroke-width="3" stroke-linejoin="round"/>';
    if (haut > 0.002) s += '<path d="M' + n(x - l * 0.38 * k) + ' ' + n(ym - hb * k * 0.96) + 'h' + n(l * 0.76 * k) + 'L' + n(x) + ' ' + n(ym - 2) + 'z" fill="' + coul + '"/>';
    if (bas > 0.002) s += '<path d="M' + n(x - l * 0.38) + ' ' + n(y - b - 2) + 'h' + n(l * 0.76) + 'L' + n(x + l * 0.38 * j) + ' ' + n(y - b - 2 - hb * 0.94 * (1 - j)) + 'q' + n(-l * 0.38 * j) + ' ' + n(-hb * 0.16 * (1 - j)) + ' ' + n(-l * 0.76 * j) + ' 0z" fill="' + coul + '"/>';
    if (f > 0 && f < 1) s += '<path class="filet" d="M' + n(x) + ' ' + n(ym) + 'V' + n(y - b - 3) + '" stroke="' + coul + '" stroke-width="2.500" stroke-dasharray="4 3"/>';
    return s + '<rect x="' + n(x - l / 2) + '" y="' + n(y - h) + '" width="' + n(l) + '" height="' + n(b) + '" rx="' + n(b / 2) + '" fill="' + C.bois2 + '" stroke="' + C.bois3 + '" stroke-width="2"/><rect x="' + n(x - l / 2) + '" y="' + n(y - b) + '" width="' + n(l) + '" height="' + n(b) + '" rx="' + n(b / 2) + '" fill="' + C.bois2 + '" stroke="' + C.bois3 + '" stroke-width="2"/>';
  };

  /* ───────── le mètre ruban ───────── */
  D.boitier = function (x, y, s) {              // la bouche du boîtier (d'où sort le ruban) est en (x, y), le boîtier à droite
    return '<g transform="translate(' + n(x) + ' ' + n(y) + ') scale(' + n(s / 60) + ')"><rect x="0" y="-46" width="60" height="56" rx="12" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="3"/><circle cx="31" cy="-18" r="17" fill="#fff" opacity=".9"/><circle cx="31" cy="-18" r="6" fill="' + C.encre + '"/><rect x="-3" y="-2" width="9" height="12" rx="2" fill="' + C.acier2 + '"/></g>';
  };
  // le ruban grossi dans la loupe : centré sur la mesure v (en cm), k pixels par centimètre
  D.loupe = function (x, y, l, h, v, k) {
    var id = 'mes-c' + (++uid), s = '<clipPath id="' + id + '"><rect x="' + n(x - l / 2) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(h) + '" rx="12"/></clipPath><rect x="' + n(x - l / 2) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(h) + '" rx="12" fill="#ffe27a"/><g clip-path="url(#' + id + ')">';
    var a = Math.max(0, Math.floor(v - l / 2 / k) - 1), b = Math.ceil(v + l / 2 / k) + 1, i, xx, t, f = Math.min(19, h * 0.3);
    if (v - l / 2 / k < 0) s += '<rect x="' + n(x - l / 2) + '" y="' + n(y) + '" width="' + n((0 - v) * k + l / 2) + '" height="' + n(h) + '" fill="#f5efe2"/>';
    for (i = a; i <= b; i++) {
      xx = x + (i - v) * k; t = i % 10 === 0 ? h * 0.42 : i % 5 === 0 ? h * 0.3 : h * 0.18;
      s += '<path d="M' + n(xx) + ' ' + n(y) + 'v' + n(t) + '" stroke="' + (i % 100 === 0 ? C.rouge : C.encre) + '" stroke-width="' + (i % 10 === 0 ? 2.200 : 1.300) + '"/>';
      if (i % 10 === 0 && i > 0) s += '<text x="' + n(xx) + '" y="' + n(y + h * 0.42 + f) + '" font-size="' + n(f) + '" text-anchor="middle" fill="' + (i % 100 === 0 ? C.rouge : C.encre) + '">' + (i % 100 === 0 ? i / 100 + '\u00a0m' : i) + '</text>';
    }
    return s + '</g><path d="M' + n(x) + ' ' + n(y - 4) + 'v' + n(h + 8) + '" stroke="' + C.rouge + '" stroke-width="3" stroke-linecap="round"/><rect x="' + n(x - l / 2) + '" y="' + n(y) + '" width="' + n(l) + '" height="' + n(h) + '" rx="12" fill="none" stroke="' + C.encre + '" stroke-width="3"/>';
  };
  // les grandes choses, vues de face : de x à x + L, posées sur y ; e : pixels par centimètre
  D.grand = function (nom, x, y, L, e) {
    var s = '', i, k, h;
    switch (nom) {
      case 'etabli':
        h = 85 * e;
        return '<rect x="' + n(x + 8 * e) + '" y="' + n(y - h) + '" width="' + n(9 * e) + '" height="' + n(h) + '" fill="' + C.bois2 + '"/><rect x="' + n(x + L - 17 * e) + '" y="' + n(y - h) + '" width="' + n(9 * e) + '" height="' + n(h) + '" fill="' + C.bois2 + '"/>' +
          '<rect x="' + n(x + 8 * e) + '" y="' + n(y - 30 * e) + '" width="' + n(L - 16 * e) + '" height="' + n(6 * e) + '" fill="' + C.bois3 + '" opacity=".7"/>' +
          '<rect x="' + n(x) + '" y="' + n(y - h) + '" width="' + n(L) + '" height="' + n(11 * e) + '" rx="2" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2"/><rect x="' + n(x + L * 0.4) + '" y="' + n(y - h + 14 * e) + '" width="' + n(L * 0.2) + '" height="' + n(9 * e) + '" rx="2" fill="' + C.acier2 + '"/>';
      case 'banc':
        h = 45 * e;
        return '<path d="M' + n(x + 10 * e) + ' ' + n(y - h) + 'l' + n(-4 * e) + ' ' + n(h) + 'h' + n(8 * e) + 'l' + n(2 * e) + ' ' + n(-h) + 'zM' + n(x + L - 10 * e) + ' ' + n(y - h) + 'l' + n(4 * e) + ' ' + n(h) + 'h' + n(-8 * e) + 'l' + n(-2 * e) + ' ' + n(-h) + 'z" fill="' + C.bois2 + '"/>' +
          '<rect x="' + n(x) + '" y="' + n(y - h) + '" width="' + n(L) + '" height="' + n(8 * e) + '" rx="3" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2"/>';
      case 'echelle':
        h = 38 * e; k = Math.max(3, Math.round(L / (30 * e)));
        for (i = 0; i < k; i++) s += '<rect x="' + n(x + L * (i + 0.5) / k - 2 * e) + '" y="' + n(y - h) + '" width="' + n(4 * e) + '" height="' + n(h) + '" fill="' + C.bois2 + '"/>';
        return s + '<rect x="' + n(x) + '" y="' + n(y - h) + '" width="' + n(L) + '" height="' + n(7 * e) + '" rx="2" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2"/><rect x="' + n(x) + '" y="' + n(y - 7 * e) + '" width="' + n(L) + '" height="' + n(7 * e) + '" rx="2" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2"/>';
      case 'etagere':
        h = 60 * e;
        for (i = 0; i < 3; i++) s += '<rect x="' + n(x + L * (0.14 + i * 0.3)) + '" y="' + n(y - h - (14 + i * 5) * e) + '" width="' + n(Math.min(L * 0.14, 16 * e)) + '" height="' + n((14 + i * 5) * e) + '" rx="2" fill="' + COULEURS[i + 1] + '"/>';
        return '<rect x="' + n(x) + '" y="' + n(y - h) + '" width="' + n(5 * e) + '" height="' + n(h) + '" fill="' + C.bois2 + '"/><rect x="' + n(x + L - 5 * e) + '" y="' + n(y - h) + '" width="' + n(5 * e) + '" height="' + n(h) + '" fill="' + C.bois2 + '"/>' + s +
          '<rect x="' + n(x) + '" y="' + n(y - h) + '" width="' + n(L) + '" height="' + n(6 * e) + '" rx="2" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2"/><rect x="' + n(x) + '" y="' + n(y - 24 * e) + '" width="' + n(L) + '" height="' + n(5 * e) + '" rx="2" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2"/>';
      default:      // la planche, posée sur deux cales
        h = 22 * e;
        return '<rect x="' + n(x + L * 0.12) + '" y="' + n(y - h + 9 * e) + '" width="' + n(10 * e) + '" height="' + n(h - 9 * e) + '" fill="' + C.bois3 + '"/><rect x="' + n(x + L * 0.88 - 10 * e) + '" y="' + n(y - h + 9 * e) + '" width="' + n(10 * e) + '" height="' + n(h - 9 * e) + '" fill="' + C.bois3 + '"/>' + D.long('planche', x, y - h + 4.500 * e, L, 9 * e);
    }
  };

  /* ───────── petites images (carré de 100) ───────── */
  function long100(sorte, c) { return '<g transform="rotate(-30 50 50)">' + D.long(sorte, 8, 50, 84, 16, c) + '</g>'; }
  var P = {
    bougie: '<rect x="38" y="44" width="24" height="46" rx="4" fill="#f6e2b8" stroke="#d9b877" stroke-width="2.500"/><path d="M50 44v-8" stroke="' + C.encre + '" stroke-width="2.500"/><path d="M50 8q14 16 0 28q-14-12 0-28z" fill="' + C.jaune + '" stroke="#f28c38" stroke-width="2.500"/><ellipse cx="50" cy="92" rx="28" ry="5" fill="' + C.bois2 + '"/>',
    ampoule: '<path d="M50 8a28 28 0 0 0-16 51q4 4 4 11h24q0-7 4-11A28 28 0 0 0 50 8z" fill="#ffe27a" stroke="' + C.jaune2 + '" stroke-width="3"/><rect x="38" y="72" width="24" height="16" rx="4" fill="' + C.acier2 + '"/><path d="M42 54l8-12l8 12" fill="none" stroke="' + C.jaune2 + '" stroke-width="3"/><path d="M8 36h10M82 36h10M18 10l7 7M82 10l-7 7" stroke="' + C.jaune + '" stroke-width="4" stroke-linecap="round"/>',
    bulle: '<circle cx="46" cy="52" r="34" fill="#d5f1fb" stroke="#7cc6e6" stroke-width="3"/><path d="M26 44q4-16 20-18" stroke="#fff" stroke-width="5" fill="none" stroke-linecap="round"/><path d="M84 14l4 10l10 2l-9 5l1 10l-8-7l-9 4l5-9l-6-8l10 1z" fill="' + C.jaune + '"/><circle cx="82" cy="78" r="8" fill="#d5f1fb" stroke="#7cc6e6" stroke-width="2.500"/>',
    porte: '<rect x="22" y="6" width="56" height="90" rx="3" fill="' + C.bois3 + '"/><path d="M26 10h34l10 8v76H26z" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2.500"/><rect x="33" y="20" width="24" height="26" rx="2" fill="' + C.bois2 + '"/><rect x="33" y="54" width="24" height="30" rx="2" fill="' + C.bois2 + '"/><circle cx="62" cy="54" r="4" fill="' + C.jaune + '"/>',
    clin: '<path d="M8 50q42-44 84 0q-42 44-84 0z" fill="#fff" stroke="' + C.encre + '" stroke-width="4" stroke-linejoin="round"/><circle cx="50" cy="50" r="17" fill="' + C.bleu + '"/><circle cx="50" cy="50" r="8" fill="' + C.encre + '"/><circle cx="56" cy="44" r="4" fill="#fff"/><path d="M20 24l-6-10M38 14l-3-11M62 14l3-11M80 24l6-10" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/>',
    nuit: '<rect x="4" y="4" width="92" height="92" rx="14" fill="#2b3f6b"/><path d="M62 16a26 26 0 1 0 22 40a22 22 0 0 1-22-40z" fill="#ffe27a"/><circle cx="24" cy="26" r="3" fill="#fff"/><circle cx="38" cy="14" r="2" fill="#fff"/><circle cx="18" cy="48" r="2" fill="#fff"/><rect x="12" y="70" width="76" height="16" rx="5" fill="#8fb4e8"/><rect x="12" y="60" width="26" height="14" rx="6" fill="#fff"/><path d="M12 86v8M88 86v8" stroke="' + C.bois2 + '" stroke-width="5"/>',
    fleur: '<path d="M30 66h40l-6 30H36z" fill="#d9744a" stroke="#a8502c" stroke-width="2.500" stroke-linejoin="round"/><path d="M50 66V34" stroke="' + C.vert + '" stroke-width="5"/><path d="M50 54q-18-2-20-16q16 0 20 16zM50 48q16-4 16-16q-14 2-16 16z" fill="' + C.vert + '"/><g fill="#f29bb0"><circle cx="50" cy="12" r="8"/><circle cx="38" cy="22" r="8"/><circle cx="62" cy="22" r="8"/><circle cx="43" cy="34" r="8"/><circle cx="57" cy="34" r="8"/></g><circle cx="50" cy="24" r="7" fill="' + C.jaune + '"/>',
    maison: '<rect x="18" y="46" width="64" height="48" fill="' + C.creme + '" stroke="' + C.bois3 + '" stroke-width="3"/><path d="M8 50L50 12l42 38z" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="3" stroke-linejoin="round"/><rect x="42" y="64" width="18" height="30" fill="' + C.bois2 + '"/><rect x="24" y="56" width="13" height="13" fill="#9fd4ee" stroke="' + C.bois3 + '" stroke-width="2"/><rect x="65" y="56" width="13" height="13" fill="#9fd4ee" stroke="' + C.bois3 + '" stroke-width="2"/><rect x="66" y="18" width="10" height="18" fill="' + C.bois3 + '"/>',
    gateau: '<ellipse cx="50" cy="88" rx="42" ry="7" fill="#ddd"/><rect x="16" y="52" width="68" height="34" rx="6" fill="#c98a52"/><path d="M16 60q8 10 17 0t17 0t17 0t17 0v-8q0-6-6-6H22q-6 0-6 6z" fill="#fbe1ea"/><rect x="47" y="26" width="6" height="20" fill="#9fd4ee"/><path d="M50 12q7 8 0 14q-7-6 0-14z" fill="' + C.jaune + '"/><circle cx="30" cy="48" r="4" fill="' + C.rouge + '"/><circle cx="70" cy="48" r="4" fill="' + C.rouge + '"/>',
    regle: '<g transform="rotate(-28 50 50)"><rect x="4" y="34" width="92" height="30" rx="4" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="2.500"/><path d="M12 34v14M22 34v8M32 34v14M42 34v8M52 34v14M62 34v8M72 34v14M82 34v8M92 34v14" stroke="' + C.encre + '" stroke-width="2.500"/></g>',
    ruban: '<rect x="30" y="18" width="62" height="60" rx="14" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="3"/><circle cx="62" cy="46" r="18" fill="#fff"/><circle cx="62" cy="46" r="6" fill="' + C.encre + '"/><path d="M34 70H6v14h34z" fill="' + C.jaune + '" stroke="' + C.jaune2 + '" stroke-width="2.500" stroke-linejoin="round"/><path d="M12 70v7M20 70v5M28 70v7" stroke="' + C.encre + '" stroke-width="2"/><rect x="2" y="68" width="6" height="20" rx="2" fill="' + C.acier2 + '"/>',
    balance: '<path d="M30 92h40l-6-8H36z" fill="' + C.bois2 + '"/><rect x="47" y="24" width="6" height="62" fill="' + C.bois + '" stroke="' + C.bois3 + '" stroke-width="2"/><g transform="rotate(-9 50 24)"><rect x="8" y="21" width="84" height="6" rx="3" fill="' + C.laiton + '" stroke="' + C.laiton2 + '" stroke-width="2"/></g><path d="M9 31l-8 26h20zM91 18l-8 26h20z" fill="none" stroke="' + C.acier2 + '" stroke-width="2"/><path d="M-2 57h24q-2 9-12 9t-12-9zM80 44h24q-2 9-12 9t-12-9z" fill="' + C.laiton + '" stroke="' + C.laiton2 + '" stroke-width="2"/><circle cx="50" cy="24" r="5" fill="' + C.laiton2 + '"/>',
    verre: '<path d="M26 10v72q0 8 8 8h32q8 0 8-8V10" fill="#eaf7fd" stroke="#6f93a8" stroke-width="4" stroke-linecap="round"/><path d="M28 50h44v32q0 6-6 6H34q-6 0-6-6z" fill="' + C.eau + '"/><path d="M72 22h-14M72 36h-9M72 50h-14M72 64h-9M72 78h-14" stroke="' + C.encre + '" stroke-width="2.500"/>',
    chrono: '<rect x="43" y="4" width="14" height="14" rx="3" fill="' + C.acier2 + '"/><path d="M74 20l8-8" stroke="' + C.acier2 + '" stroke-width="7" stroke-linecap="round"/><circle cx="50" cy="56" r="38" fill="#fff" stroke="' + C.bleu + '" stroke-width="7"/><path d="M50 24v7M50 81v7M18 56h7M75 56h7" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/><path d="M50 56l14-20" stroke="' + C.rouge + '" stroke-width="4.500" stroke-linecap="round"/><circle cx="50" cy="56" r="4.500" fill="' + C.encre + '"/>',
    fourmi: '<g fill="' + C.encre + '"><ellipse cx="24" cy="56" rx="16" ry="12"/><ellipse cx="50" cy="54" rx="11" ry="9"/><circle cx="72" cy="50" r="11"/></g><path d="M40 60l-8 24M50 62l2 24M58 60l12 22M76 40l8-16M80 44l14-8" stroke="' + C.encre + '" stroke-width="3.500" stroke-linecap="round" fill="none"/><circle cx="76" cy="48" r="2.500" fill="#fff"/>',
    sac: '<path d="M22 30q-12 30-6 58q34 10 68 0q6-28-6-58z" fill="#d9c08f" stroke="#a88f5c" stroke-width="3" stroke-linejoin="round"/><path d="M28 30q22-12 44 0q-6-14 4-22q-26 8-52 0q10 8 4 22z" fill="#c7ab74" stroke="#a88f5c" stroke-width="3" stroke-linejoin="round"/><path d="M34 58h32M38 70h24" stroke="#a88f5c" stroke-width="4" stroke-linecap="round"/>',
    seau: '<path d="M18 34q32-44 64 0" fill="none" stroke="' + C.acier2 + '" stroke-width="4"/><path d="M14 32h72l-8 58q-28 8-56 0z" fill="' + C.bleu + '" stroke="#2c6f92" stroke-width="3" stroke-linejoin="round"/><ellipse cx="50" cy="32" rx="36" ry="9" fill="' + C.eau + '" stroke="#2c6f92" stroke-width="3"/>',
    cuillere: '<g transform="rotate(-35 50 50)"><rect x="44" y="40" width="12" height="56" rx="6" fill="' + C.acier + '" stroke="' + C.acier2 + '" stroke-width="2.500"/><ellipse cx="50" cy="26" rx="19" ry="24" fill="' + C.acier + '" stroke="' + C.acier2 + '" stroke-width="2.500"/><ellipse cx="50" cy="28" rx="12" ry="16" fill="' + C.eau + '"/></g>',
    arrosoir: '<path d="M26 40h44v50H26z" fill="' + C.vert + '" stroke="#3b8f4d" stroke-width="3" stroke-linejoin="round"/><path d="M26 60L4 34l-4 8" fill="none" stroke="#3b8f4d" stroke-width="6" stroke-linejoin="round"/><path d="M70 48q26 0 26 18t-26 18" fill="none" stroke="#3b8f4d" stroke-width="6"/><path d="M30 40q18-22 36 0" fill="none" stroke="#3b8f4d" stroke-width="5"/>',
    brosse: '<g transform="rotate(-25 50 50)"><rect x="6" y="46" width="88" height="12" rx="6" fill="' + C.bleu + '"/><path d="M62 46v-16M68 46v-16M74 46v-16M80 46v-16M86 46v-16" stroke="#fff" stroke-width="4.500" stroke-linecap="round"/><path d="M60 28q14-10 28 0" fill="none" stroke="#7fe0c8" stroke-width="5" stroke-linecap="round"/></g>',
    clou: long100('clou'), crayon: long100('crayon', COULEURS[1]), vis: long100('vis'), pomme: CHOSES.pomme, marteau: CHOSES.marteau, peinture: CHOSES.pot,
    robinet: '<path d="M8 22h40q18 0 18 18v18" fill="none" stroke="currentColor" stroke-width="16"/><rect x="52" y="56" width="28" height="10" rx="3" fill="currentColor"/><path d="M66 72q9 12 0 20q-9-8 0-20z" fill="' + C.eau + '"/><rect x="26" y="2" width="30" height="10" rx="5" fill="currentColor"/>',
    bonde: '<path d="M10 16h80v10q0 34-40 34T10 26z" fill="none" stroke="currentColor" stroke-width="9" stroke-linejoin="round"/><path d="M50 62v14" stroke="currentColor" stroke-width="12"/><path d="M50 80q8 10 0 17q-8-7 0-17z" fill="' + C.eau + '"/>',
    marteauFrappe: CHOSES.marteau
  };
  P.atelier = P.maison;
  D.picto = P;
  D.p = function (nom, cls) { return D.svg(P[nom] || '', '0 0 100 100', cls || 'picto'); };

  // l'image de chaque établi, pour le mur de l'atelier
  function g(t, x) { return '<g transform="' + t + '">' + x + '</g>'; }
  /* ───────── les figures des grands établis : planches cotées, blocs de cubes, rapporteur ───────── */
  function figCote(x, y, t, ancre) { return '<text x="' + x + '" y="' + y + '" font-size="19" font-weight="800" text-anchor="' + (ancre || 'middle') + '" fill="' + (t === '?' ? C.rouge : C.encre) + '">' + t + '</text>'; }
  function figPoly(p, f, s, w) { return '<path d="M' + p.map(function (a) { return a[0].toFixed(1) + ' ' + a[1].toFixed(1); }).join('L') + 'z" fill="' + f + '" stroke="' + s + '" stroke-width="' + (w || 3) + '" stroke-linejoin="round"/>'; }
  function figPolaire(cx, cy, r, a) { a = a * Math.PI / 180; return [cx + r * Math.cos(a), cy - r * Math.sin(a)]; }
  function figTrait(a, b, coul, w) { return '<path d="M' + a[0].toFixed(1) + ' ' + a[1].toFixed(1) + 'L' + b[0].toFixed(1) + ' ' + b[1].toFixed(1) + '" stroke="' + coul + '" stroke-width="' + w + '" stroke-linecap="round" fill="none"/>'; }
  D.figure = function (f) {
    var h = '', i, j, k, x, y, w, l, u = '\u00a0' + f.u;
    if (f.genre === 'rect') {
      k = Math.min(200 / f.a, 130 / f.b); w = f.a * k; l = f.b * k; x = 46 + (200 - w) / 2; y = 34 + (130 - l) / 2;
      h = '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + l + '" rx="2" fill="' + (f.herbe ? '#cdeab8' : '#f3d3a2') + '" stroke="' + C.bois3 + '" stroke-width="3.5"/>';
      if (f.carreaux) { for (i = 1; i < f.a; i++) h += figTrait([x + i * k, y], [x + i * k, y + l], C.bois2, 1.5); for (i = 1; i < f.b; i++) h += figTrait([x, y + i * k], [x + w, y + i * k], C.bois2, 1.5); }
      h += figCote(x + w / 2, y - 9, f.a + u) + (f.carre ? '' : figCote(x + w + 9, y + l / 2 + 7, f.cache === 'b' ? '?' : f.b + u, 'start'));
      return D.svg(h, '0 0 316 180', 'figure');
    }
    if (f.genre === 'equerre') {
      k = Math.min(190 / f.L, 125 / f.H); w = f.L * k; l = f.H * k; x = 62 + (190 - w) / 2; y = 30; i = f.c * k; j = f.d * k;
      h = figPoly([[x, y], [x + w - i, y], [x + w - i, y + j], [x + w, y + j], [x + w, y + l], [x, y + l]], '#f3d3a2', C.bois3, 3.5);
      h += figCote(x + w / 2, y + l + 22, f.L + u) + figCote(x - 9, y + l / 2 + 7, f.H + u, 'end') + figCote(x + w - i / 2, y + j - 8, f.c + u) + figCote(x + w - i - 8, y + j / 2 + 7, f.d + u, 'end');
      return D.svg(h, '0 0 316 190', 'figure');
    }
    if (f.genre === 'cubes') {      // vu de trois quarts : la face de devant, le dessus et le côté ; vide : la hauteur de la caisse à remplir
      var H = f.vide || f.h; k = Math.min(230 / (f.l + f.p * 0.5), 150 / (H + f.p * 0.42)); x = 20; y = 14 + (H + f.p * 0.42) * k;
      var P = function (a, b, c) { return [x + (a + b * 0.5) * k, y - (c + b * 0.42) * k]; };
      var F = function (a, b, c, d, f1) { return figPoly([a, b, c, d], f1, C.bois3, 1.8); };
      if (f.vide) h += F(P(0, f.p, 0), P(f.l, f.p, 0), P(f.l, f.p, H), P(0, f.p, H), '#f5efe2');
      for (i = 0; i < f.l; i++) for (j = 0; j < f.h; j++) h += F(P(i, 0, j), P(i + 1, 0, j), P(i + 1, 0, j + 1), P(i, 0, j + 1), '#ffd98a');
      for (i = 0; i < f.l; i++) for (j = 0; j < f.p; j++) h += F(P(i, j, f.h), P(i + 1, j, f.h), P(i + 1, j + 1, f.h), P(i, j + 1, f.h), '#fff0c4');
      for (i = 0; i < f.p; i++) for (j = 0; j < f.h; j++) h += F(P(f.l, i, j), P(f.l, i + 1, j), P(f.l, i + 1, j + 1), P(f.l, i, j + 1), '#e9b45e');
      if (f.vide) [[[0, 0, 0], [0, 0, H]], [[f.l, 0, 0], [f.l, 0, H]], [[f.l, f.p, 0], [f.l, f.p, H]], [[0, 0, H], [f.l, 0, H]], [[f.l, 0, H], [f.l, f.p, H]], [[0, 0, H], [0, f.p, H]], [[0, f.p, H], [f.l, f.p, H]]].forEach(function (s) { h += figTrait(P.apply(null, s[0]), P.apply(null, s[1]), C.bleu, 3); });
      return D.svg(h, '0 0 ' + Math.ceil(40 + (f.l + f.p * 0.5) * k) + ' ' + Math.ceil(y + 12), 'figure');
    }
    if (f.genre === 'rapporteur') {
      var cx = 160, cy = 162, R = 140;
      h = '<path d="M' + (cx - R) + ' ' + cy + 'A' + R + ' ' + R + ' 0 0 1 ' + (cx + R) + ' ' + cy + 'z" fill="#e6f3fb" stroke="' + C.acier2 + '" stroke-width="3"/>';
      for (i = 0; i <= 180; i += 5) h += figTrait(figPolaire(cx, cy, R, i), figPolaire(cx, cy, R - (i % 10 ? 7 : 13), i), C.encre, i % 10 ? 1.4 : 2.2);
      for (i = 0; i <= 180; i += 10) { k = figPolaire(cx, cy, R - 24, i); h += '<text x="' + k[0].toFixed(1) + '" y="' + (k[1] + (i % 180 ? 4.5 : -2)).toFixed(1) + '" font-size="12.5" font-weight="700" text-anchor="middle" fill="' + C.encre + '">' + i + '</text>'; }
      k = figPolaire(cx, cy, 44, f.a); h += '<path d="M' + cx + ' ' + cy + 'L' + (cx + 44) + ' ' + cy + 'A44 44 0 0 0 ' + k[0].toFixed(1) + ' ' + k[1].toFixed(1) + 'z" fill="' + C.jaune + '" opacity=".75"/>';
      h += figTrait([cx, cy], [cx + R + 10, cy], C.encre, 4) + figTrait([cx, cy], figPolaire(cx, cy, R + 12, f.a), C.rouge, 3.2) + '<circle cx="' + cx + '" cy="' + cy + '" r="5" fill="' + C.encre + '"/>';
      return D.svg(h, '0 0 320 176', 'figure');
    }
    if (f.genre === 'coin') {
      var o = [90, 168], a = figPolaire(o[0], o[1], 62, f.a), m = figPolaire(o[0], o[1], 150, f.a), z1 = figPolaire(o[0], o[1], 92, f.a / 2), z2 = figPolaire(o[0], o[1], 92, (90 + f.a) / 2);
      h = '<path d="M' + o + 'L' + (o[0] + 62) + ' ' + o[1] + 'A62 62 0 0 0 ' + a[0].toFixed(1) + ' ' + a[1].toFixed(1) + 'z" fill="#cfe6f6"/><path d="M' + o + 'L' + a[0].toFixed(1) + ' ' + a[1].toFixed(1) + 'A62 62 0 0 0 ' + o[0] + ' ' + (o[1] - 62) + 'z" fill="' + C.jaune + '"/>';
      h += figTrait(o, [o[0] + 156, o[1]], C.encre, 4) + figTrait(o, [o[0], o[1] - 156], C.encre, 4) + figTrait(o, m, C.encre, 4) + '<path d="M' + (o[0] - 16) + ' ' + (o[1] - 156) + 'v172h172" fill="none" stroke="' + C.bois2 + '" stroke-width="7" stroke-linejoin="round" opacity=".5"/>' + figCote(z1[0].toFixed(1), (z1[1] + 7).toFixed(1), f.a + '°') + figCote(z2[0].toFixed(1), (z2[1] + 7).toFixed(1), '?');
      return D.svg(h, '50 0 230 192', 'figure');
    }
    // triangle : l'angle a en bas à gauche, l'angle b en bas à droite, le « ? » en haut
    var ta = Math.tan(f.a * Math.PI / 180), tb = Math.tan(f.b * Math.PI / 180), big = 1 / (1 / ta + 1 / tb), base = Math.min(230, 134 / big), ht = base * big, bx = 45 + (230 - base) / 2, A = [bx, 160], B = [bx + base, 160], T = [bx + ht / ta, 160 - ht];
    h = figPoly([A, B, T], '#f3d3a2', C.bois3, 3.5) + figCote((A[0] - 6).toFixed(1), 180, f.a + '°') + figCote((B[0] + 6).toFixed(1), 180, f.b + '°') + figCote(T[0].toFixed(1), (T[1] - 7).toFixed(1), '?');
    return D.svg(h, '0 0 320 188', 'figure');
  };
  D.etabli = {
    tailles: D.debout('crayon', 22, 92, 44, 16, COULEURS[1]) + D.debout('crayon', 50, 92, 64, 16, COULEURS[2]) + D.debout('crayon', 78, 92, 84, 16, COULEURS[0]),
    cubes: D.long('crayon', 8, 30, 84, 14, COULEURS[1]) + D.cube(8, 48, 28, 0) + D.cube(36, 48, 28, 2) + D.cube(64, 48, 28, 3) + '<path d="M8 84h84" stroke="' + C.bois3 + '" stroke-width="4" stroke-linecap="round"/>',
    circuit: '<path d="M4 34l34 10M62 52l34 10" stroke="' + C.bois2 + '" stroke-width="9" stroke-linecap="round"/><path d="M40 82h30" stroke="' + C.bois + '" stroke-width="9" stroke-linecap="round" stroke-dasharray="1 0"/>' + D.bille(16, 24, 11, 0) + '<path d="M50 60v10m-5-5l5 6l5-6" stroke="' + C.rouge + '" stroke-width="3.500" fill="none" stroke-linecap="round"/>',
    balance: P.balance, bocaux: P.verre, durees: D.sablier(50, 96, 92, 0.45, C.jaune2, 1),
    regle: P.regle, tracer: '<path d="M10 78h60" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round"/><circle cx="10" cy="78" r="5" fill="' + C.rouge + '"/>' + g('rotate(-45 70 78)', D.long('crayon', 70, 78, 58, 14, COULEURS[0]).replace(/^/, '')) ,
    metre: P.ruban, masses: D.masse(34, 92, 500, 56) + D.masse(74, 92, 100, 56), verres: g('translate(-14 0) scale(.72) translate(6 34)', P.verre) + g('translate(44 26) scale(.72)', P.verre),
    outils: g('scale(.56)', P.regle) + g('translate(44 0) scale(.56)', P.chrono) + g('translate(4 44) scale(.56)', P.balance) + g('translate(48 44) scale(.56)', P.verre),
    convertir: '<rect x="6" y="18" width="88" height="64" rx="8" fill="#35524a" stroke="' + C.bois2 + '" stroke-width="6"/><text x="50" y="46" font-size="19" text-anchor="middle" fill="#fff">1 m</text><text x="50" y="70" font-size="19" text-anchor="middle" fill="#ffe27a">100 cm</text>',
    problemes: '<path d="M14 8h60l14 14v70H14z" fill="#fff" stroke="' + C.bois2 + '" stroke-width="4" stroke-linejoin="round"/><path d="M24 28h40M24 42h52M24 56h30" stroke="' + C.acier + '" stroke-width="5" stroke-linecap="round"/><text x="68" y="86" font-size="36" text-anchor="middle" fill="' + C.rouge + '">?</text>',
    virgule: '<rect x="8" y="26" width="84" height="48" rx="8" fill="#35524a"/><text x="50" y="62" font-size="34" font-weight="800" text-anchor="middle" fill="#ffe27a">1,5</text>',
    heures: P.chrono,
    contour: '<rect x="16" y="26" width="68" height="48" fill="#f3d3a2"/><rect x="16" y="26" width="68" height="48" fill="none" stroke="' + C.rouge + '" stroke-width="6" stroke-dasharray="11 7"/>',
    surface: '<rect x="14" y="24" width="72" height="54" fill="#cfe6f6" stroke="' + C.bleu + '" stroke-width="4"/><path d="M32 24v54M50 24v54M68 24v54M14 42h72M14 60h72" stroke="' + C.bleu + '" stroke-width="3"/>',
    doses: P.peinture,
    echelle: '<rect x="8" y="16" width="84" height="68" rx="6" fill="#2b5f8a"/><path d="M22 66V40h24v26zM46 48h32v18H46z" fill="none" stroke="#fff" stroke-width="3.5" stroke-linejoin="round"/><path d="M22 76h20M22 72v8M42 72v8" stroke="#ffe27a" stroke-width="3"/>',
    volume: D.figure({ genre: 'cubes', l: 3, p: 2, h: 2 }).replace(/^<svg viewBox="[\d.]+ [\d.]+ ([\d.]+) ([\d.]+)"[^>]*>/, function (x, a, b) { var k = 88 / Math.max(a, b); return '<g transform="translate(' + (50 - a * k / 2).toFixed(1) + ' ' + (50 - b * k / 2).toFixed(1) + ') scale(' + k.toFixed(3) + ')">'; }).replace('</svg>', '</g>'),
    angles: '<path d="M8 72a42 42 0 0 1 84 0z" fill="#e6f3fb" stroke="' + C.acier2 + '" stroke-width="4"/><path d="M50 72h40M50 72l24-36" stroke="' + C.rouge + '" stroke-width="5" stroke-linecap="round"/><path d="M66 72a16 16 0 0 0-7-13" fill="none" stroke="' + C.jaune2 + '" stroke-width="5"/>',
    chantier: '<path d="M10 84h80" stroke="' + C.bois3 + '" stroke-width="6" stroke-linecap="round"/><path d="M20 84V44l30-24l30 24v40" fill="#fff" stroke="' + C.bois2 + '" stroke-width="5" stroke-linejoin="round"/><path d="M42 84V60h16v24" fill="' + C.jaune + '" stroke="' + C.bois3 + '" stroke-width="4"/><path d="M12 48L50 17l38 31" fill="none" stroke="' + C.rouge + '" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/>',
    plan: '<rect x="6" y="14" width="88" height="72" rx="6" fill="#2b5f8a"/><path d="M30 70V44l20-16l20 16v26z" fill="none" stroke="#fff" stroke-width="3.500" stroke-linejoin="round"/><circle cx="50" cy="54" r="6" fill="none" stroke="#fff" stroke-width="3"/><path d="M26 78h48M26 74v8M74 74v8" stroke="#ffe27a" stroke-width="2.500"/>'
  };

  /* ───────── le grand projet : le plan coté, puis l'objet fini ───────── */
  var PLANS = {
    nichoir: { trait: '<path d="M88 132V76h64v56zM78 78l42-36l42 36" /><circle cx="120" cy="98" r="10"/><path d="M120 116h34"/>',
      a: [78, 30, 162, 30], b: [120, 124, 154, 124, 'bas'],
      fini: '<rect x="88" y="76" width="64" height="56" fill="#f3d9a4" stroke="' + C.bois3 + '" stroke-width="3"/><path d="M74 80l46-40l46 40z" fill="{c}" stroke="' + C.bois3 + '" stroke-width="3" stroke-linejoin="round"/><circle cx="120" cy="98" r="10" fill="#4a2c1a"/><path d="M120 116h34" stroke="' + C.bois2 + '" stroke-width="5" stroke-linecap="round"/>' +
        '<g class="invite"><ellipse cx="148" cy="104" rx="11" ry="9" fill="#3d8fb8"/><circle cx="156" cy="96" r="6.500" fill="#3d8fb8"/><path d="M162 96l7 2l-7 3z" fill="' + C.jaune + '"/><circle cx="158" cy="95" r="1.500" fill="#fff"/><path d="M138 104l-10 4l10 2z" fill="#2c6f92"/></g>' },
    bateau: { trait: '<path d="M60 108h120l-16 26H76zM120 108V40M120 44l40 54h-40M120 56l-28 42h28"/>',
      a: [60, 146, 180, 146, 'bas'], b: [192, 40, 192, 108, 'droite'],
      fini: '<path d="M30 136q15-10 30 0t30 0t30 0t30 0t30 0t30 0v14H30z" fill="' + C.eau + '"/><path d="M60 108h120l-16 26H76z" fill="{c}" stroke="' + C.bois3 + '" stroke-width="3" stroke-linejoin="round"/><path d="M120 108V40" stroke="' + C.bois3 + '" stroke-width="5" stroke-linecap="round"/><path d="M124 46l36 52h-36z" fill="#fff" stroke="' + C.acier2 + '" stroke-width="2.500" stroke-linejoin="round"/><path d="M116 58l-26 40h26z" fill="#ffe27a" stroke="' + C.jaune2 + '" stroke-width="2.500" stroke-linejoin="round"/><g class="invite"><path d="M120 40l18-6l-18-6z" fill="' + C.rouge + '"/></g>' },
    fusee: { trait: '<path d="M100 120V62q0-24 20-36q20 12 20 36v58zM100 96l-22 30h22M140 96l22 30h-22"/><circle cx="120" cy="70" r="10"/>',
      a: [88, 62, 88, 120, 'gauche'], b: [140, 138, 162, 138, 'bas'],
      fini: '<path d="M100 96l-22 30h22zM140 96l22 30h-22z" fill="' + C.rouge + '" stroke="#a93a31" stroke-width="3" stroke-linejoin="round"/><path d="M100 120V62q0-24 20-36q20 12 20 36v58z" fill="{c}" stroke="' + C.bois3 + '" stroke-width="3" stroke-linejoin="round"/><circle cx="120" cy="70" r="10" fill="#9fd4ee" stroke="' + C.bois3 + '" stroke-width="3"/><g class="invite"><path d="M106 122q14 34 28 0z" fill="' + C.jaune + '"/><path d="M112 122q8 20 16 0z" fill="#f28c38"/></g>' }
  };
  function cote(c, texte, vise) {
    var x1 = c[0], y1 = c[1], x2 = c[2], y2 = c[3], vert = x1 === x2, k = vise ? '#ffe27a' : '#cfe6f5', s, w = texte.length * 6.200 + 10, tx, ty;
    s = '<path d="M' + x1 + ' ' + y1 + 'L' + x2 + ' ' + y2 + (vert ? 'M' + (x1 - 5) + ' ' + y1 + 'h10M' + (x2 - 5) + ' ' + y2 + 'h10' : 'M' + x1 + ' ' + (y1 - 5) + 'v10M' + x2 + ' ' + (y2 - 5) + 'v10') + '" stroke="' + k + '" stroke-width="' + (vise ? 2.500 : 1.500) + '" fill="none"/>';
    tx = vert ? (c[4] === 'gauche' ? x1 - w / 2 - 6 : x1 + w / 2 + 6) : (x1 + x2) / 2; ty = vert ? (y1 + y2) / 2 : (c[4] === 'bas' ? y1 + 15 : y1 - 15);
    if (tx - w / 2 < 4) tx = 4 + w / 2; if (tx + w / 2 > 236) tx = 236 - w / 2;
    return s + '<rect x="' + n(tx - w / 2) + '" y="' + n(ty - 9) + '" width="' + n(w) + '" height="18" rx="5" fill="' + (vise ? '#ffe27a' : '#1f4a70') + '"/><text x="' + n(tx) + '" y="' + n(ty + 4.500) + '" font-size="12.500" text-anchor="middle" fill="' + (vise ? C.encre : '#fff') + '">' + texte + '</text>';
  }
  D.plan = function (p) {
    var d = PLANS[p.objet], c = p.cotes, v = p.vise, i, s = '<rect width="240" height="190" rx="12" fill="#2b5f8a"/><path d="';
    for (i = 20; i < 240; i += 20) s += 'M' + i + ' 0v190';
    for (i = 20; i < 190; i += 20) s += 'M0 ' + i + 'h240';
    s += '" stroke="#fff" stroke-width=".600" opacity=".22"/><g fill="none" stroke="#fff" stroke-width="2.500" stroke-linejoin="round" stroke-linecap="round">' + d.trait + '</g>' + cote(d.a, c.a, v === 'a') + cote(d.b, c.b, v === 'b');
    function ligne(y, quoi, t, vise) {
      return '<rect x="6" y="' + (y - 12) + '" width="' + (quoi.length * 5.800 + t.length * 6.200 + 22) + '" height="17" rx="5" fill="' + (vise ? '#ffe27a' : 'none') + '"/><text x="12" y="' + y + '" font-size="12" fill="' + (vise ? C.encre : '#fff') + '">' + quoi + '\u00a0: <tspan font-weight="800">' + t + '</tspan></text>';
    }
    return D.svg(s + ligne(166, 'Clous', c.clous, v === 'clous') + ligne(183, 'Peinture', c.peinture, v === 'peinture'), '0 0 240 190', 'plan');
  };
  D.fini = function (objet, coul) { return D.svg(PLANS[objet].fini.replace('{c}', coul || C.rouge), '30 14 180 140', 'fini'); };
  D.PLANS = PLANS;

  racine.Dessins = D;
  if (typeof module !== 'undefined' && module.exports) module.exports = D;
})(typeof window !== 'undefined' ? window : globalThis);
