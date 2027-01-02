// La pizzeria des fractions : tous les dessins, en SVG (aucune image à télécharger, aucun emoji).
// Chaque fonction rend un morceau de SVG ; les mesures sont en unités du dessin (un pixel à l'écran dans les scènes du jeu).
(function (racine) {
  'use strict';
  var C = {
    encre: '#4a2c1a', creme: '#fff6e5', papier: '#fffdf6', bois: '#e2ad6c', bois2: '#c58a4a', bois3: '#8a5a2b',
    rouge: '#e2574c', rouge2: '#b63c33', vert: '#58b368', vert2: '#3b8f4d', jaune: '#ffc93c', jaune2: '#e0a21c', bleu: '#3d8fb8', bleu2: '#2c6f92',
    assiette: '#ffffff', assiette2: '#d9e1e8', rose: '#f7a8b8'
  };
  var COULEURS = [C.rouge, C.jaune, C.vert, C.bleu, '#f08a4b', '#ffffff'];
  var TAU = Math.PI * 2, num = 0;
  function n(x) { return Math.round(x * 10) / 10; }
  function svg(dedans, boite, cls) { return '<svg viewBox="' + (boite || '0 0 100 100') + '"' + (cls ? ' class="' + cls + '"' : '') + ' aria-hidden="true" focusable="false">' + dedans + '</svg>'; }
  function cercle(x, y, r, f, extra) { return '<circle cx="' + n(x) + '" cy="' + n(y) + '" r="' + n(r) + '" fill="' + f + '"' + (extra || '') + '/>'; }
  function pol(cx, cy, r, a) { return [cx + r * Math.cos(a), cy + r * Math.sin(a)]; }
  function secteur(cx, cy, r, a0, a1) {
    if (a1 - a0 >= TAU - 1e-6) return 'M' + n(cx - r) + ' ' + n(cy) + 'a' + n(r) + ' ' + n(r) + ' 0 1 0 ' + n(2 * r) + ' 0a' + n(r) + ' ' + n(r) + ' 0 1 0 ' + n(-2 * r) + ' 0Z';
    var p = pol(cx, cy, r, a0), q = pol(cx, cy, r, a1);
    return 'M' + n(cx) + ' ' + n(cy) + 'L' + n(p[0]) + ' ' + n(p[1]) + 'A' + n(r) + ' ' + n(r) + ' 0 ' + (a1 - a0 > Math.PI ? 1 : 0) + ' 1 ' + n(q[0]) + ' ' + n(q[1]) + 'Z';
  }

  /* ───────── pizzas, tartes et gâteaux ronds, part par part ───────── */
  var RECETTE = {
    pizza: { bord: '#e9b872', trait: '#c08a45', fond: '#e2574c', dessus: '#ffd978', a: ['#c8402f', '#a52f22'], b: ['#3b3340', '#ffd978'] },
    tarte: { bord: '#e5b06b', trait: '#b98443', fond: '#f6dfa6', dessus: '#fff1c9', a: ['#e2414f', '#ff8f9a'], b: ['#4a5aa8', '#7f8fdc'] },
    nature: { bord: '#e9b872', trait: '#c08a45', fond: '#e2574c', dessus: '#ffd978', nu: true },
    gateau: { bord: '#7a4a2b', trait: '#5b3319', fond: '#8a5230', dessus: '#a56a3e', a: ['#fffaf2', '#e8dac8'], b: ['#d7263d', '#ff7b8a'] }
  };
  // la part numéro i d'un rond coupé en k parts égales (la première part commence en haut, on tourne comme une horloge)
  function angles(i, k) { var pas = TAU / k; return [-Math.PI / 2 + i * pas, -Math.PI / 2 + (i + 1) * pas]; }
  function part(sorte, cx, cy, R, i, k, ecart) {
    var a = angles(i, k), m = (a[0] + a[1]) / 2;
    if (ecart && k > 1) { cx += ecart * Math.cos(m); cy += ecart * Math.sin(m); }
    return morceau(sorte, cx, cy, R, a[0], a[1]);
  }
  // un morceau quelconque, de l'angle a0 à l'angle a1 (pour les partages injustes)
  function morceau(sorte, cx, cy, R, a0, a1) {
    var q = RECETTE[sorte], a = [a0, a1], s = '', j, nb = q.nu ? 0 : Math.max(1, Math.round(24 * (a1 - a0) / TAU)), pas = (a[1] - a[0]) / (nb || 1);
    s += '<path d="' + secteur(cx, cy, R, a[0], a[1]) + '" fill="' + q.bord + '" stroke="' + q.trait + '" stroke-width="' + n(Math.max(1.2, R * 0.03)) + '" stroke-linejoin="round"/>';
    s += '<path d="' + secteur(cx, cy, R * 0.86, a[0], a[1]) + '" fill="' + q.fond + '"/><path d="' + secteur(cx, cy, R * 0.8, a[0], a[1]) + '" fill="' + q.dessus + '"/>';
    for (j = 0; j < nb; j++) {
      var grand = j % 2 === 0, p = pol(cx, cy, R * (grand ? 0.6 : 0.34), a[0] + (j + 0.5) * pas), c = grand ? q.a : q.b, r = R * (grand ? 0.085 : 0.052);
      s += cercle(p[0], p[1], r, c[0]) + cercle(p[0] - r * 0.25, p[1] - r * 0.25, r * 0.38, c[1]);
    }
    return s;
  }
  // un rond coupé en k parts ; garde(i) dit si la part i est encore là
  function rond(sorte, cx, cy, R, k, garde, ecart) {
    var s = '', i;
    for (i = 0; i < k; i++) if (!garde || garde(i)) s += part(sorte, cx, cy, R, i, k, ecart == null ? (k > 1 ? Math.max(1, R * 0.025) : 0) : ecart);
    return s;
  }
  function assiette(cx, cy, R) {
    return cercle(cx, cy + R * 0.05, R, 'rgba(74,44,26,.16)') + cercle(cx, cy, R, C.assiette, ' stroke="' + C.assiette2 + '" stroke-width="' + n(Math.max(1.5, R * 0.035)) + '"') + cercle(cx, cy, R * 0.74, 'none', ' stroke="' + C.assiette2 + '" stroke-width="' + n(Math.max(1, R * 0.02)) + '"');
  }
  function planche(cx, cy, R) {
    return cercle(cx, cy + R * 0.05, R, 'rgba(74,44,26,.2)') + cercle(cx, cy, R, C.bois, ' stroke="' + C.bois2 + '" stroke-width="' + n(Math.max(1.5, R * 0.04)) + '"') +
      cercle(cx, cy, R * 0.8, 'none', ' stroke="' + C.bois2 + '" stroke-width="' + n(Math.max(1, R * 0.015)) + '" opacity=".5"');
  }
  // les traits de coupe, en pointillés, là où il n'y a plus (ou pas encore) de part
  function traits(cx, cy, R, k, coul) {
    var s = '', i;
    if (k < 2) return '';
    for (i = 0; i < k; i++) { var p = pol(cx, cy, R, angles(i, k)[0]); s += '<path d="M' + n(cx) + ' ' + n(cy) + 'L' + n(p[0]) + ' ' + n(p[1]) + '" stroke="' + (coul || '#b9c4cd') + '" stroke-width="' + n(Math.max(1.5, R * 0.025)) + '" stroke-dasharray="' + n(R * 0.07) + ' ' + n(R * 0.07) + '" stroke-linecap="round"/>'; }
    return s;
  }

  /* ───────── garnitures ───────── */
  function garn(sorte, x, y, s) {
    var r = s / 2, g = '<g transform="translate(' + n(x) + ' ' + n(y) + ') scale(' + n(r / 10 * 10) / 10 + ')">';
    if (sorte === 'olive') g += '<ellipse cx="0" cy="1" rx="8.500" ry="9.500" fill="#2f2a35"/><ellipse cx="0" cy="0" rx="8.500" ry="9.500" fill="#4b4456"/><ellipse cx="0" cy="-0.500" rx="3.200" ry="3.800" fill="#e2574c"/><path d="M-5-5q2-3 5-3" stroke="#8d86a0" stroke-width="1.600" fill="none" stroke-linecap="round"/>';
    else if (sorte === 'tomate') g += '<circle r="9.500" fill="#c8362b"/><circle r="8" fill="#ee5a45"/><path d="M0-6v12M-6 0h12M-4.300-4.300l8.600 8.600M4.300-4.300l-8.600 8.600" stroke="#ffb199" stroke-width="1.300" stroke-linecap="round"/><circle r="2" fill="#ffd978"/>';
    else if (sorte === 'champi') g += '<path d="M-9.500 0a9.500 8.500 0 0 1 19 0q0 2.500-3 2.500h-13q-3 0-3-2.500z" fill="#e9d7bd" stroke="#a88660" stroke-width="1.400" stroke-linejoin="round"/><path d="M-3 2.500h6v5.500q0 2-3 2t-3-2z" fill="#f7ecd9" stroke="#a88660" stroke-width="1.400" stroke-linejoin="round"/><path d="M-5-2q5-3 10 0" stroke="#c9ad88" stroke-width="1.300" fill="none" stroke-linecap="round"/>';
    else g += '<path d="M0-10q9 3 8 11q-1 7-8 9q-7-2-8-9q-1-8 8-11z" fill="#4fa860" stroke="#2f7d42" stroke-width="1.400" stroke-linejoin="round"/><path d="M0-7v15M0-2l-4-2.500M0 2l4-2.500M0 5l-3.500-2" stroke="#2f7d42" stroke-width="1.200" fill="none" stroke-linecap="round"/>';
    return g + '</g>';
  }

  /* ───────── les amis de la pizzeria (têtes) et Pipo le souriceau ───────── */
  function bouche(h, coul) {
    if (h === 'joie') return '<path d="M-9 17q9 11 18 0z" fill="#7a2a2a" stroke="' + coul + '" stroke-width="2" stroke-linejoin="round"/>';
    if (h === 'triste') return '<path d="M-7 22q7-7 14 0" fill="none" stroke="' + coul + '" stroke-width="2.600" stroke-linecap="round"/>';
    return '<path d="M-7 18q7 6 14 0" fill="none" stroke="' + coul + '" stroke-width="2.600" stroke-linecap="round"/>';
  }
  function yeux(h) {
    if (h === 'joie') return '<path d="M-17 2q4-6 8 0M9 2q4-6 8 0" fill="none" stroke="#3b2a1a" stroke-width="3" stroke-linecap="round"/>';
    return '<circle cx="-13" cy="1" r="4.200" fill="#3b2a1a"/><circle cx="13" cy="1" r="4.200" fill="#3b2a1a"/><circle cx="-11.600" cy="-0.500" r="1.400" fill="#fff"/><circle cx="14.400" cy="-0.500" r="1.400" fill="#fff"/>' +
      (h === 'triste' ? '<path d="M-19-7l9 3M19-7l-9 3" stroke="#3b2a1a" stroke-width="2.400" stroke-linecap="round"/>' : '');
  }
  function tete(sorte, x, y, s, h) {
    var g = '<g transform="translate(' + n(x) + ' ' + n(y) + ') scale(' + (Math.round(s) / 100) + ')">';
    if (sorte === 'chat') {
      g += '<path d="M-33-8L-30-42L-8-24zM33-8L30-42L8-24z" fill="#f2a65a" stroke="#c9792c" stroke-width="2.500" stroke-linejoin="round"/><path d="M-27-16l1-17l11 9zM27-16l-1-17l-11 9z" fill="#f9c5cf"/>' +
        '<ellipse cx="0" cy="6" rx="36" ry="32" fill="#f2a65a" stroke="#c9792c" stroke-width="2.500"/><path d="M-6-25l3 9M0-26v10M6-25l-3 9" stroke="#c9792c" stroke-width="2.600" stroke-linecap="round"/>' +
        '<path d="M-22 12h-16M-22 17l-15 4M22 12h16M22 17l15 4" stroke="#fff" stroke-width="1.800" stroke-linecap="round"/><path d="M-4 9h8l-4 5z" fill="#e8798b"/>';
    } else if (sorte === 'lapin') {
      g += '<ellipse cx="-14" cy="-36" rx="9" ry="24" transform="rotate(-10 -14 -36)" fill="#f6f1ea" stroke="#c9bdaf" stroke-width="2.500"/><ellipse cx="14" cy="-36" rx="9" ry="24" transform="rotate(10 14 -36)" fill="#f6f1ea" stroke="#c9bdaf" stroke-width="2.500"/>' +
        '<ellipse cx="-14" cy="-36" rx="4" ry="16" transform="rotate(-10 -14 -36)" fill="#f9c5cf"/><ellipse cx="14" cy="-36" rx="4" ry="16" transform="rotate(10 14 -36)" fill="#f9c5cf"/>' +
        '<ellipse cx="0" cy="8" rx="33" ry="30" fill="#f6f1ea" stroke="#c9bdaf" stroke-width="2.500"/><circle cx="-21" cy="14" r="6" fill="#f9c5cf" opacity=".7"/><circle cx="21" cy="14" r="6" fill="#f9c5cf" opacity=".7"/><path d="M-4 9h8l-4 5z" fill="#e8798b"/>';
    } else if (sorte === 'ours') {
      g += '<circle cx="-27" cy="-20" r="13" fill="#b07a4e" stroke="#845631" stroke-width="2.500"/><circle cx="27" cy="-20" r="13" fill="#b07a4e" stroke="#845631" stroke-width="2.500"/><circle cx="-27" cy="-20" r="6" fill="#e6c9a8"/><circle cx="27" cy="-20" r="6" fill="#e6c9a8"/>' +
        '<ellipse cx="0" cy="6" rx="36" ry="33" fill="#b07a4e" stroke="#845631" stroke-width="2.500"/><ellipse cx="0" cy="17" rx="17" ry="14" fill="#e6c9a8"/><ellipse cx="0" cy="9" rx="5.500" ry="4" fill="#3b2a1a"/>';
    } else {
      g += '<path d="M-36-6L-34-46L-10-24zM36-6L34-46L10-24z" fill="#e8743b" stroke="#b4511f" stroke-width="2.500" stroke-linejoin="round"/><path d="M-30-18l1-18l10 9zM30-18l-1-18l-10 9z" fill="#4a2c1a"/>' +
        '<path d="M-38 0q0-26 38-26t38 26q-4 20-38 40q-34-20-38-40z" fill="#e8743b" stroke="#b4511f" stroke-width="2.500" stroke-linejoin="round"/><path d="M-34 10q12-2 20 10q6 9 14 9t14-9q8-12 20-10q-8 16-34 30q-26-14-34-30z" fill="#fff6ea"/><ellipse cx="0" cy="10" rx="5.500" ry="4" fill="#3b2a1a"/>';
    }
    return g + yeux(h) + bouche(h, '#3b2a1a') + '</g>';
  }
  // Pipo, dans une boîte de 100 sur 100
  function pipo(h) {
    var s = '<circle cx="19" cy="46" r="17" fill="#aab3c5" stroke="#7d879c" stroke-width="2.500"/><circle cx="81" cy="46" r="17" fill="#aab3c5" stroke="#7d879c" stroke-width="2.500"/><circle cx="19" cy="46" r="9.500" fill="#f9c5cf"/><circle cx="81" cy="46" r="9.500" fill="#f9c5cf"/>' +
      '<ellipse cx="50" cy="63" rx="31" ry="29" fill="#c3cad8" stroke="#7d879c" stroke-width="2.500"/>' +
      '<path d="M30 33q-12-2-10-13q2-9 12-7q3-10 18-10t18 10q10-2 12 7q2 11-10 13z" fill="#fff" stroke="#c9bdaf" stroke-width="2.500" stroke-linejoin="round"/><rect x="29" y="30" width="42" height="11" rx="4" fill="#fff" stroke="#c9bdaf" stroke-width="2.500"/>' +
      '<circle cx="31" cy="72" r="6" fill="#f9c5cf" opacity=".8"/><circle cx="69" cy="72" r="6" fill="#f9c5cf" opacity=".8"/>' +
      '<path d="M26 66l-13-3M26 70l-13 3M74 66l13-3M74 70l13 3" stroke="#7d879c" stroke-width="1.800" stroke-linecap="round"/><ellipse cx="50" cy="68" rx="5" ry="4" fill="#e8798b"/>';
    s += '<g transform="translate(50 57)">' + yeux(h) + '</g>';
    if (h === 'joie') s += '<path d="M41 75q9 11 18 0z" fill="#7a2a2a" stroke="#3b2a1a" stroke-width="2" stroke-linejoin="round"/>';
    else if (h === 'triste') s += '<path d="M43 80q7-6 14 0" fill="none" stroke="#3b2a1a" stroke-width="2.600" stroke-linecap="round"/>';
    else s += '<path d="M43 76q7 6 14 0" fill="none" stroke="#3b2a1a" stroke-width="2.600" stroke-linecap="round"/>';
    return s;
  }
  // Pipo en entier, une pelle à pizza à la main (boîte de 120 sur 130)
  function pipoGrand(h) {
    return '<path d="M96 30v70" stroke="' + C.bois2 + '" stroke-width="5" stroke-linecap="round"/><ellipse cx="96" cy="22" rx="17" ry="15" fill="' + C.bois + '" stroke="' + C.bois2 + '" stroke-width="2.500"/>' + rond('pizza', 96, 22, 12, 1) +
      '<path d="M22 128q-4-44 28-44t28 44z" fill="#fff" stroke="#c9bdaf" stroke-width="2.500" stroke-linejoin="round"/><path d="M34 92q16 12 32 0l-2 9q-14 8-28 0z" fill="' + C.rouge + '"/><circle cx="50" cy="108" r="2.600" fill="#c9bdaf"/><circle cx="50" cy="118" r="2.600" fill="#c9bdaf"/>' +
      '<path d="M74 100q14-4 20-12" fill="none" stroke="#c3cad8" stroke-width="9" stroke-linecap="round"/><circle cx="95" cy="87" r="6.500" fill="#c3cad8" stroke="#7d879c" stroke-width="2"/>' +
      '<g transform="translate(8 -4) scale(.84)">' + pipo(h) + '</g>';
  }

  /* ───────── tablette de chocolat et pizza longue : des bandes coupées en k parts ───────── */
  function barre(x, y, w, h, k, garde, sorte, sansVide) {
    var s = '', i, c = w / k, m = Math.max(1.5, Math.min(c, h) * 0.06), choco = sorte !== 'pizza';
    for (i = 0; i < k; i++) {
      var X = x + i * c + m, W = c - 2 * m;
      if (garde(i)) {
        if (choco) s += '<rect x="' + n(X) + '" y="' + n(y) + '" width="' + n(W) + '" height="' + n(h) + '" rx="' + n(m * 2) + '" fill="#6b3f24"/><rect x="' + n(X + W * 0.14) + '" y="' + n(y + h * 0.14) + '" width="' + n(W * 0.72) + '" height="' + n(h * 0.72) + '" rx="' + n(m * 1.5) + '" fill="#8a5230"/><path d="M' + n(X + W * 0.24) + ' ' + n(y + h * 0.3) + 'h' + n(W * 0.3) + '" stroke="#b07a4e" stroke-width="' + n(m) + '" stroke-linecap="round"/>';
        else s += '<rect x="' + n(X) + '" y="' + n(y) + '" width="' + n(W) + '" height="' + n(h) + '" rx="' + n(m * 2) + '" fill="#e9b872" stroke="#c08a45" stroke-width="' + n(m * 0.6) + '"/><rect x="' + n(X + W * 0.1) + '" y="' + n(y + h * 0.13) + '" width="' + n(W * 0.8) + '" height="' + n(h * 0.74) + '" rx="' + n(m * 1.4) + '" fill="#ffd978" stroke="#e2574c" stroke-width="' + n(m * 0.9) + '"/>' +
          cercle(X + W * 0.5, y + h * 0.5, Math.min(W, h) * 0.16, '#c8402f');
      } else if (!sansVide) s += '<rect x="' + n(X) + '" y="' + n(y) + '" width="' + n(W) + '" height="' + n(h) + '" rx="' + n(m * 2) + '" fill="rgba(255,255,255,.55)" stroke="#b9a58c" stroke-width="' + n(Math.max(1.5, m * 0.7)) + '" stroke-dasharray="' + n(m * 3) + ' ' + n(m * 2.4) + '"/>';
    }
    return s;
  }

  /* ───────── ce qu'on coupe en deux à 4 ans ───────── */
  function objet(sorte, x, y, w, h) {
    var cx = x + w / 2, cy = y + h / 2, R = Math.min(w, h) / 2, s = '', i, u = Math.min(w, h);
    if (sorte === 'pizza' || sorte === 'tarte' || sorte === 'gateau' && w === h) return rond(sorte, cx, cy, R, 1);
    if (sorte === 'pasteque') {
      s = cercle(cx, cy, R, '#2f7d42') + cercle(cx, cy, R * 0.9, '#d9f0c4') + cercle(cx, cy, R * 0.82, '#ef5b5b');
      for (i = 0; i < 8; i++) { var p = pol(cx, cy, R * 0.5, (i + 0.5) * TAU / 8); s += '<ellipse cx="' + n(p[0]) + '" cy="' + n(p[1]) + '" rx="' + n(R * 0.035) + '" ry="' + n(R * 0.06) + '" fill="#3b2a1a" transform="rotate(' + n((i + 0.5) * 45 + 90) + ' ' + n(p[0]) + ' ' + n(p[1]) + ')"/>'; }
      return s;
    }
    if (sorte === 'gateau') {
      s = '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(w) + '" height="' + n(h) + '" rx="' + n(u * 0.1) + '" fill="#8a5230" stroke="#5b3319" stroke-width="' + n(u * 0.03) + '"/><rect x="' + n(x + u * 0.09) + '" y="' + n(y + u * 0.09) + '" width="' + n(w - u * 0.18) + '" height="' + n(h - u * 0.18) + '" rx="' + n(u * 0.07) + '" fill="#f7a8b8"/>';
      for (i = 0; i < 4; i++) for (var j = 0; j < 2; j++) s += cercle(x + w * (0.2 + i * 0.2), y + h * (0.32 + j * 0.36), u * 0.065, '#d7263d') + cercle(x + w * (0.2 + i * 0.2) - u * 0.02, y + h * (0.32 + j * 0.36) - u * 0.02, u * 0.02, '#ff9aa6');
      return s;
    }
    if (sorte === 'baguette') {
      s = '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(w) + '" height="' + n(h) + '" rx="' + n(h / 2) + '" fill="#e0a458" stroke="#b97a35" stroke-width="' + n(h * 0.06) + '"/>';
      for (i = 0; i < 6; i++) { var bx = x + w * (0.125 + i * 0.15), d = i < 3 ? 1 : -1; s += '<path d="M' + n(bx - d * h * 0.16) + ' ' + n(y + h * 0.26) + 'L' + n(bx + d * h * 0.16) + ' ' + n(y + h * 0.74) + '" stroke="#f6d9a0" stroke-width="' + n(h * 0.1) + '" stroke-linecap="round"/>'; }
      return s;
    }
    // la tartine de confiture
    return '<rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(w) + '" height="' + n(h) + '" rx="' + n(u * 0.14) + '" fill="#f6d9a0" stroke="#c08a45" stroke-width="' + n(u * 0.05) + '"/><rect x="' + n(x + u * 0.15) + '" y="' + n(y + u * 0.15) + '" width="' + n(w - u * 0.3) + '" height="' + n(h - u * 0.3) + '" rx="' + n(u * 0.12) + '" fill="#e2414f"/>' +
      '<path d="M' + n(x + w * 0.28) + ' ' + n(y + h * 0.3) + 'h' + n(w * 0.16) + 'M' + n(x + w * 0.56) + ' ' + n(y + h * 0.3) + 'h' + n(w * 0.16) + '" stroke="#ff8f9a" stroke-width="' + n(u * 0.035) + '" stroke-linecap="round"/>';
  }
  // l'objet coupé en deux à la fraction t de sa largeur (sens 'v') ou de sa hauteur ('h'), les deux morceaux écartés
  function coupe(sorte, x, y, w, h, sens, t, ecart) {
    var id = 'cp' + (++num), o = objet(sorte, x, y, w, h), e = ecart / 2, g = 4;
    if (!ecart) return o;
    if (sens === 'v') return '<clipPath id="' + id + 'a"><rect x="' + n(x - g) + '" y="' + n(y - g) + '" width="' + n(w * t + g) + '" height="' + n(h + 2 * g) + '"/></clipPath><clipPath id="' + id + 'b"><rect x="' + n(x + w * t) + '" y="' + n(y - g) + '" width="' + n(w * (1 - t) + g) + '" height="' + n(h + 2 * g) + '"/></clipPath>' +
      '<g transform="translate(' + n(-e) + ' 0)"><g clip-path="url(#' + id + 'a)">' + o + '</g></g><g transform="translate(' + n(e) + ' 0)"><g clip-path="url(#' + id + 'b)">' + o + '</g></g>';
    return '<clipPath id="' + id + 'a"><rect x="' + n(x - g) + '" y="' + n(y - g) + '" width="' + n(w + 2 * g) + '" height="' + n(h * t + g) + '"/></clipPath><clipPath id="' + id + 'b"><rect x="' + n(x - g) + '" y="' + n(y + h * t) + '" width="' + n(w + 2 * g) + '" height="' + n(h * (1 - t) + g) + '"/></clipPath>' +
      '<g transform="translate(0 ' + n(-e) + ')"><g clip-path="url(#' + id + 'a)">' + o + '</g></g><g transform="translate(0 ' + n(e) + ')"><g clip-path="url(#' + id + 'b)">' + o + '</g></g>';
  }
  // le couteau : une lame le long du trait de coupe, un manche au bout
  function couteau(x1, y1, x2, y2, ep) {
    var dx = x2 - x1, dy = y2 - y1, L = Math.sqrt(dx * dx + dy * dy), a = Math.atan2(dy, dx) * 180 / Math.PI;
    ep = ep || 10;
    return '<g transform="translate(' + n(x1) + ' ' + n(y1) + ') rotate(' + n(a) + ')"><path d="M0 0L' + n(L * 0.72) + ' ' + n(-ep * 0.45) + 'L' + n(L * 0.72) + ' ' + n(ep * 0.45) + 'Z" fill="#dfe6ec" stroke="#8c9aa6" stroke-width="1.500" stroke-linejoin="round"/>' +
      '<rect x="' + n(L * 0.72) + '" y="' + n(-ep * 0.6) + '" width="' + n(L * 0.28) + '" height="' + n(ep * 1.2) + '" rx="' + n(ep * 0.5) + '" fill="' + C.rouge + '" stroke="' + C.rouge2 + '" stroke-width="1.500"/></g>';
  }
  // la roulette à pizza, la roue posée en (x, y)
  function roulette(x, y, s) {
    return '<g transform="translate(' + n(x) + ' ' + n(y) + ') scale(' + n(s / 100 * 100) / 100 + ')"><path d="M0-22L0-86" stroke="' + C.rouge + '" stroke-width="13" stroke-linecap="round"/><path d="M0-30L0-80" stroke="#ff8a7d" stroke-width="4" stroke-linecap="round"/>' +
      '<circle cx="0" cy="-24" r="24" fill="#dfe6ec" stroke="#8c9aa6" stroke-width="3"/><circle cx="0" cy="-24" r="15" fill="none" stroke="#b6c2cc" stroke-width="2"/><circle cx="0" cy="-24" r="5" fill="#8c9aa6"/></g>';
  }
  // une fraction en étages, dans le dessin
  function frac(x, y, a, b, t, coul) {
    var l = t * 0.62 * Math.max(String(a).length, String(b).length) + t * 0.3;
    return '<g class="frac" fill="' + (coul || C.encre) + '" font-size="' + n(t) + '" text-anchor="middle"><text x="' + n(x) + '" y="' + n(y - t * 0.2) + '">' + a + '</text><rect x="' + n(x - l / 2) + '" y="' + n(y - t * 0.06) + '" width="' + n(l) + '" height="' + n(Math.max(2.5, t * 0.11)) + '" rx="' + n(t * 0.05) + '"/><text x="' + n(x) + '" y="' + n(y + t * 0.9) + '">' + b + '</text></g>';
  }
  function bol(x, y, w, h) {
    return '<rect x="' + n(x) + '" y="' + n(y + 3) + '" width="' + n(w) + '" height="' + n(h) + '" rx="' + n(Math.min(22, Math.min(w, h) * 0.22)) + '" fill="rgba(74,44,26,.14)"/><rect x="' + n(x) + '" y="' + n(y) + '" width="' + n(w) + '" height="' + n(h) + '" rx="' + n(Math.min(22, Math.min(w, h) * 0.22)) + '" fill="#fbe3b5" stroke="' + C.bois2 + '" stroke-width="2.500"/>';
  }

  /* ───────── petits pictogrammes ───────── */
  var CLOCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M3.500 17.500h17M5 17.500a7 7 0 0 1 14 0M12 10.500V8M10 8h4" fill="none" stroke="currentColor" stroke-width="2.400" stroke-linecap="round" stroke-linejoin="round"/></svg>';
  var COUPER = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M3 20L16 7l3.500 3.500L9 18zM16 7l3-3 2 2-1.500 4.500" fill="none" stroke="currentColor" stroke-width="2.200" stroke-linecap="round" stroke-linejoin="round"/></svg>';

  /* ───────── les vignettes des activités (boîtes de 100 sur 100) ───────── */
  function mini(sorte, x, y, s) { return garn(sorte, x, y, s); }
  // un gâteau rectangulaire : a[0] colonnes sur a[1] restent, et b[0] lignes sur b[1] de ce reste sont mangées
  function aire(x, y, w, h, a, b) {
    var s = '', i, j, cw = w / a[1], ch = h / b[1];
    for (i = 0; i < a[1]; i++) for (j = 0; j < b[1]; j++) s += '<rect x="' + n(x + i * cw + 1) + '" y="' + n(y + j * ch + 1) + '" width="' + n(cw - 2) + '" height="' + n(ch - 2) + '" rx="4" fill="' + (i >= a[0] ? '#fff' : j < b[0] ? C.rouge : C.jaune || '#ffd23f') + '" stroke="' + (i >= a[0] ? '#d9c7a8' : C.bois2) + '" stroke-width="2"' + (i >= a[0] ? ' stroke-dasharray="5 5"' : '') + '/>';
    return s;
  }
  var icone = {
    partage: assiette(28, 58, 24) + assiette(72, 58, 24) + mini('olive', 21, 54, 13) + mini('olive', 35, 62, 13) + mini('olive', 65, 54, 13) + mini('olive', 79, 62, 13) + '<path d="M40 22q10-10 20 0" fill="none" stroke="' + C.rouge + '" stroke-width="4" stroke-linecap="round"/><path d="M57 15l4 8-9 1z" fill="' + C.rouge + '"/>',
    coupe: rond('pizza', 50, 54, 36, 1) + '<path d="M50 10V98" stroke="#fff" stroke-width="4" stroke-dasharray="7 6" stroke-linecap="round"/>' + couteau(50, 34, 50, 2, 9),
    moitie: rond('pizza', 32, 56, 26, 1) + rond('pizza', 76, 56, 26, 2, function (i) { return i === 0; }, 0),
    repare: assiette(50, 52, 42) + rond('pizza', 50, 52, 30, 4, null, 7),
    juste: assiette(27, 60, 23) + assiette(73, 60, 23) + rond('tarte', 27, 60, 18, 4, function (i) { return i !== 3; }, 0) + rond('tarte', 73, 60, 18, 4, function (i) { return i === 0; }, 0) + '<text x="50" y="30" text-anchor="middle" font-size="34" font-weight="800" fill="' + C.rouge + '">?</text>',
    autant: rond('nature', 27, 54, 24, 1) + rond('nature', 73, 54, 24, 1) + mini('basilic', 27, 54, 17) + mini('basilic', 73, 54, 17) + '<path d="M44 88h12M44 95h12" stroke="' + C.vert2 + '" stroke-width="4.500" stroke-linecap="round"/>',
    parts: planche(46, 54, 40) + rond('pizza', 46, 54, 33, 4, function (i) { return i !== 0; }, 1.5) + part('pizza', 62, 38, 33, 0, 4, 0),
    lire: '<rect x="12" y="10" width="76" height="80" rx="12" fill="#fff" stroke="' + C.bois2 + '" stroke-width="3"/>' + frac(50, 50, 3, 4, 34, C.rouge2),
    commande: '<path d="M22 8h56v80l-9.300-6-9.300 6-9.400-6-9.300 6-9.400-6-9.300 6z" fill="#fff" stroke="' + C.bois2 + '" stroke-width="3" stroke-linejoin="round"/>' + frac(50, 40, 2, 3, 26, C.rouge2) + '<path d="M34 70h32" stroke="#d9c7a8" stroke-width="4" stroke-linecap="round"/>',
    comparer: frac(22, 48, 1, 2, 26, C.bleu2) + frac(78, 48, 1, 4, 26, C.rouge2) + '<path d="M40 36l20 14-20 14" fill="none" stroke="' + C.encre + '" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/>',
    quantite: rond('nature', 50, 62, 34, 1) + [0, 1, 2].map(function (i) { return mini('olive', 36 + i * 14, 62, 12); }).join('') + [0, 1, 2].map(function (i) { return mini('olive', 36 + i * 14, 14, 12); }).join('') + '<path d="M50 24v8" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round" stroke-dasharray="1 5"/>',
    equiv: rond('gateau', 26, 44, 22, 2, function (i) { return i === 0; }, 0) + rond('gateau', 74, 44, 22, 4, function (i) { return i < 2; }, 1) + '<path d="M43 40h14M43 49h14" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round"/>' + frac(26, 82, 1, 2, 15) + frac(74, 82, 2, 4, 15),
    addition: part('tarte', 6, 40, 40, 1, 4, 0) + part('tarte', 54, 40, 40, 1, 4, 0) + '<path d="M41 20h18M50 11v18" stroke="' + C.vert2 + '" stroke-width="6" stroke-linecap="round"/>',
    bande: barre(8, 46, 84, 20, 4, function (i) { return i < 3; }, 'pizza') + '<path d="M10 76h80M10 70v12M31 72v8M50 72v8M71 72v8M90 70v12" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/>' + roulette(71, 46, 36),
    // les grandes recettes
    grandtas: bol(12, 26, 76, 54) + [[26, 44], [42, 40], [58, 42], [74, 46], [34, 58], [50, 56], [66, 60]].map(function (p) { return mini('olive', p[0], p[1], 13); }).join(''),
    plusquun: rond('pizza', 29, 52, 25, 4) + traits(76, 52, 22, 4) + rond('pizza', 76, 52, 22, 4, function (i) { return i < 1; }),
    compagrand: frac(22, 48, 5, 8, 26, C.bleu2) + frac(78, 48, 3, 4, 26, C.rouge2) + '<text x="50" y="58" text-anchor="middle" font-size="32" font-weight="800" fill="' + C.encre + '">?</text>',
    simple: frac(24, 48, 6, 8, 28, C.bleu2) + '<path d="M42 42h16M42 52h16" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round"/>' + frac(78, 48, 3, 4, 28, C.rouge2),
    partsdiff: part('pizza', 40, 52, 36, 1, 2, 0) + part('pizza', 58, 58, 36, 0, 6, 0) + '<path d="M42 24h16M50 16v16" stroke="' + C.vert2 + '" stroke-width="6" stroke-linecap="round"/>',
    virgule: frac(24, 48, 1, 2, 28, C.rouge2) + '<path d="M42 42h12M42 52h12" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round"/><text x="79" y="58" text-anchor="middle" font-size="24" font-weight="800" fill="' + C.bleu2 + '">0,5</text>',
    pourcent: rond('pizza', 50, 50, 38, 4, function (i) { return i !== 0; }, 1.5) + '<text x="74" y="36" text-anchor="middle" font-size="30" font-weight="800" fill="' + C.rouge2 + '">%</text>',
    morceau: aire(16, 20, 68, 60, [2, 3], [1, 2]),
    // une marche par année d'école : du CP au CM2
    moitiedes: bol(6, 30, 88, 42) + [0, 1, 2].map(function (i) { return mini('tomate', 18 + i * 13, 51, 13) + mini('tomate', 57 + i * 13, 51, 13); }).join('') + '<path d="M50 20V84" stroke="' + C.rouge + '" stroke-width="4" stroke-dasharray="7 6" stroke-linecap="round"/>',
    amis4: [[26, 26], [74, 26], [26, 74], [74, 74]].map(function (p) { return assiette(p[0], p[1], 22) + mini('olive', p[0] - 7, p[1], 13) + mini('olive', p[0] + 7, p[1], 13); }).join(''),
    double: rond('nature', 27, 52, 24, 1) + rond('nature', 73, 52, 24, 1) + mini('champi', 27, 52, 17) + mini('champi', 64, 52, 17) + mini('champi', 82, 52, 17) + '<text x="50" y="98" text-anchor="middle" font-size="24" font-weight="800" fill="' + C.vert2 + '">×2</text>',
    combien: [24, 50, 76].map(function (x) { return assiette(x, 74, 13); }).join('') + bol(14, 8, 72, 30) + [0, 1, 2, 3, 4, 5].map(function (i) { return mini('tomate', 22 + i * 11, 23, 11); }).join('') + '<path d="M50 42v12M44 49l6 6 6-6" fill="none" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/>',
    paquets: [[26, 30], [74, 30], [50, 72]].map(function (p) { return rond('nature', p[0], p[1], 22, 1) + [-9, 0, 9].map(function (d) { return mini('olive', p[0] + d, p[1] + (d ? 4 : -7), 10); }).join(''); }).join(''),
    moitienb: '<text x="28" y="44" text-anchor="middle" font-size="38" font-weight="800" fill="' + C.rouge2 + '">6</text><text x="72" y="92" text-anchor="middle" font-size="38" font-weight="800" fill="' + C.bleu2 + '">12</text><path d="M44 24q28 0 28 34M64 50l8 9 8-9" fill="none" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/>',
    motsfrac: '<rect x="30" y="8" width="40" height="36" rx="9" fill="#fff" stroke="' + C.bleu2 + '" stroke-width="4"/><rect x="30" y="56" width="40" height="36" rx="9" fill="#fff" stroke="' + C.rouge2 + '" stroke-width="4"/><path d="M24 50h52" stroke="' + C.encre + '" stroke-width="6" stroke-linecap="round"/><path d="M88 26h-9M88 74h-9" stroke="' + C.encre + '" stroke-width="4" stroke-linecap="round"/>',
    compun: part('pizza', 30, 72, 46, 0, 3, 0) + part('tarte', 66, 66, 30, 0, 8, 0),
    mange: assiette(50, 54, 42) + traits(50, 54, 34, 6) + rond('tarte', 50, 54, 34, 6, function (i) { return i > 1; }, 1.5) + '<path d="M58 14h22" stroke="' + C.rouge + '" stroke-width="7" stroke-linecap="round"/>',
    complete: assiette(50, 50, 42) + traits(50, 50, 34, 4) + rond('gateau', 50, 50, 34, 4, function (i) { return i !== 0; }, 1) + '<text x="64" y="46" text-anchor="middle" font-size="26" font-weight="800" fill="' + C.rouge2 + '">?</text>',
    mesure: '<rect x="8" y="22" width="56" height="16" fill="#bfe5a8" stroke="' + C.vert2 + '" stroke-width="3"/>' + objet('baguette', 8, 46, 84, 20) + '<path d="M8 82h84M8 76v12M36 78v8M64 76v12M92 78v8" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/>',
    ranger: barre(10, 16, 80, 18, 4, function (i) { return i < 1; }, 'pizza') + barre(10, 42, 80, 18, 4, function (i) { return i < 2; }, 'pizza') + barre(10, 68, 80, 18, 4, function (i) { return i < 3; }, 'pizza'),
    addquart: part('gateau', 42, 50, 36, 1, 2, 0) + part('gateau', 58, 50, 36, 0, 4, 0) + '<path d="M70 72h16M78 64v16" stroke="' + C.vert2 + '" stroke-width="6" stroke-linecap="round"/>',
    droite: barre(6, 36, 42, 18, 2, function () { return true; }, 'pizza') + barre(50, 36, 42, 18, 2, function (i) { return i < 1; }, 'pizza') + '<path d="M6 68h88M6 62v12M49 62v12M92 62v12" stroke="' + C.encre + '" stroke-width="3" stroke-linecap="round"/><text x="49" y="94" text-anchor="middle" font-size="20" font-weight="800" fill="' + C.encre + '">1</text>' + roulette(71, 36, 30),
    egales: barre(8, 20, 84, 24, 2, function (i) { return i < 1; }, 'pizza') + barre(8, 56, 84, 24, 6, function (i) { return i < 3; }, 'pizza'),
    rangerun: frac(18, 48, 1, 2, 24, C.bleu2) + '<text x="50" y="60" text-anchor="middle" font-size="40" font-weight="800" fill="' + C.encre + '">1</text>' + frac(82, 48, 3, 2, 24, C.rouge2),
    sommegrande: frac(18, 48, 3, 4, 26, C.bleu2) + '<path d="M38 50h22M49 39v22" stroke="' + C.vert2 + '" stroke-width="6" stroke-linecap="round"/>' + frac(80, 48, 2, 4, 26, C.rouge2),
    dixiemes: [0, 1, 2, 3, 4, 5, 6, 7, 8, 9].map(function (i) { return '<rect x="' + (10 + i * 8) + '" y="12" width="8" height="76" fill="' + (i < 3 ? C.rouge : '#fff4dc') + '" stroke="' + C.bois2 + '" stroke-width="2"/>'; }).join(''),
    decimale: frac(24, 48, 3, 10, 27, C.rouge2) + '<path d="M44 42h12M44 52h12" stroke="' + C.encre + '" stroke-width="5" stroke-linecap="round"/><text x="80" y="58" text-anchor="middle" font-size="23" font-weight="800" fill="' + C.bleu2 + '">0,3</text>',
    fois: [14, 42, 70].map(function (y) { return barre(8, y, 84, 20, 4, function (i) { return i < 3; }, 'pizza'); }).join(''),
    milliemes: '<path d="M28 14v74h44V14" fill="rgba(120,190,230,.2)" stroke="' + C.bleu2 + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/><rect x="31" y="58" width="38" height="27" fill="#fff" stroke="#c9dbe6"/><path d="M69 30H56M69 44H60M69 58H56M69 72H60" stroke="' + C.bleu2 + '" stroke-width="3" stroke-linecap="round"/>'
  };
  // les dessins des deux portes de l'accueil
  var porte = {
    4: assiette(27, 56, 24) + assiette(73, 56, 24) + rond('pizza', 27, 56, 19, 2, function (i) { return i === 1; }, 0) + rond('pizza', 73, 56, 19, 2, function (i) { return i === 0; }, 0),
    7: planche(36, 54, 33) + rond('pizza', 36, 54, 27, 4, function (i) { return i !== 0; }, 1.2) + frac(82, 50, 3, 4, 27, C.rouge2)
  };

  var D = { C: C, COULEURS: COULEURS, RECETTE: RECETTE, svg: svg, n: n, pol: pol, angles: angles, secteur: secteur, part: part, morceau: morceau, rond: rond, assiette: assiette, planche: planche, traits: traits, garn: garn, tete: tete, pipo: pipo, pipoGrand: pipoGrand,
    barre: barre, objet: objet, coupe: coupe, couteau: couteau, roulette: roulette, frac: frac, bol: bol, icone: icone, aire: aire, porte: porte, CLOCHE: CLOCHE, COUPER: COUPER };
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Dessins = D;
})(typeof window !== 'undefined' ? window : this);
