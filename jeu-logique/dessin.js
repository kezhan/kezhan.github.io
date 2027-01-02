// Le jardin des énigmes : toutes les illustrations, dessinées en SVG (rien à télécharger). Chaque fonction renvoie du texte SVG.
(function (racine) {
  'use strict';
  var D = {};
  var ENCRE = '#1d2b4f';
  function svg(contenu, vb, cls) { return '<svg viewBox="' + (vb || '0 0 100 100') + '"' + (cls ? ' class="' + cls + '"' : '') + ' aria-hidden="true" focusable="false">' + contenu + '</svg>'; }
  function oeil(x, y, r) { r = r || 4.6; return '<g class="oeil"><circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + ENCRE + '"/><circle cx="' + (x + r * 0.35) + '" cy="' + (y - r * 0.35) + '" r="' + (r * 0.36) + '" fill="#fff"/></g>'; }
  function joues(y, dx) { return '<circle cx="' + (50 - dx) + '" cy="' + y + '" r="5.5" fill="#f58aa0" opacity=".55"/><circle cx="' + (50 + dx) + '" cy="' + y + '" r="5.5" fill="#f58aa0" opacity=".55"/>'; }

  // ---------- les animaux (des têtes, de face) ----------
  var ANIMAUX = {
    renard: { le: 'le renard', un: 'un renard', du: 'du renard', fond: '#cdeee4', dessin: function () {
      return '<path d="M14 14 39 36 15 52Z" fill="#e2702a"/><path d="M86 14 61 36 85 52Z" fill="#e2702a"/><path d="M20 24 33 37 21 44Z" fill="#4a2f2a"/><path d="M80 24 67 37 79 44Z" fill="#4a2f2a"/>' +
        '<path d="M50 92C30 84 10 64 14 44 24 33 38 30 50 30s26 3 36 14c4 20-16 40-36 48Z" fill="#f28a3a"/>' +
        '<path d="M50 92C34 86 17 70 14 50c13 1 27 9 36 24 9-15 23-23 36-24-3 20-20 36-36 42Z" fill="#fff8ee"/>' +
        oeil(36, 54) + oeil(64, 54) + '<ellipse cx="50" cy="83" rx="5.5" ry="4.2" fill="' + ENCRE + '"/>';
    } },
    lapin: { le: 'le lapin', un: 'un lapin', du: 'du lapin', fond: '#ffd9c7', dessin: function () {
      return '<g class="oreilles"><ellipse cx="35" cy="26" rx="10" ry="24" transform="rotate(-9 35 26)" fill="#f7f3fb"/><ellipse cx="65" cy="26" rx="10" ry="24" transform="rotate(9 65 26)" fill="#f7f3fb"/>' +
        '<ellipse cx="35" cy="28" rx="4.6" ry="16" transform="rotate(-9 35 28)" fill="#f7a9bd"/><ellipse cx="65" cy="28" rx="4.6" ry="16" transform="rotate(9 65 28)" fill="#f7a9bd"/></g>' +
        '<ellipse cx="50" cy="65" rx="30" ry="27" fill="#f7f3fb"/>' + joues(72, 19) + oeil(38, 60) + oeil(62, 60) +
        '<path d="M46 70h8l-4 5Z" fill="#ef6f8d"/><path d="M50 75v4M50 79c-2 3-6 3-8 1M50 79c2 3 6 3 8 1" fill="none" stroke="' + ENCRE + '" stroke-width="1.8" stroke-linecap="round"/>' +
        '<rect x="46.5" y="80.5" width="7" height="6" rx="1.5" fill="#fff" stroke="' + ENCRE + '" stroke-width="1.2"/>';
    } },
    herisson: { le: 'le hérisson', un: 'un hérisson', du: 'du hérisson', fond: '#ffe9a8', dessin: function () {
      var p = [], i, n = 15;
      for (i = 0; i <= n * 2; i++) { var a = Math.PI * (1.12 - i / (n * 2) * 1.24) , r = i % 2 ? 44 : 33; p.push((50 - Math.cos(a) * r * -1).toFixed(1) + ' ' + (60 - Math.sin(a) * r).toFixed(1)); }
      return '<path d="M' + p.join('L') + 'Z" fill="#7b5236"/><circle cx="50" cy="60" r="33" fill="#8f6243"/>' +
        '<circle cx="27" cy="50" r="6.5" fill="#e9c08f"/><circle cx="73" cy="50" r="6.5" fill="#e9c08f"/>' +
        '<path d="M50 94c-17 0-26-10-26-24 0-13 12-21 26-21s26 8 26 21c0 14-9 24-26 24Z" fill="#f6d9ae"/>' + joues(76, 17) + oeil(39, 66) + oeil(61, 66) +
        '<ellipse cx="50" cy="78" rx="5" ry="4" fill="' + ENCRE + '"/><path d="M45 85c3 3 7 3 10 0" fill="none" stroke="' + ENCRE + '" stroke-width="1.8" stroke-linecap="round"/>';
    } },
    grenouille: { le: 'la grenouille', un: 'une grenouille', du: 'de la grenouille', fond: '#d6e4ff', dessin: function () {
      return '<circle cx="29" cy="36" r="15" fill="#62b947"/><circle cx="71" cy="36" r="15" fill="#62b947"/><ellipse cx="50" cy="63" rx="38" ry="29" fill="#6fca50"/>' +
        '<ellipse cx="50" cy="74" rx="26" ry="15" fill="#c9eeaa"/>' +
        '<circle cx="29" cy="35" r="10" fill="#fff"/><circle cx="71" cy="35" r="10" fill="#fff"/>' + oeil(30, 36, 5.2) + oeil(70, 36, 5.2) + joues(66, 27) +
        '<path d="M32 68c9 10 27 10 36 0" fill="none" stroke="' + ENCRE + '" stroke-width="2.4" stroke-linecap="round"/><circle cx="46" cy="56" r="1.4" fill="' + ENCRE + '"/><circle cx="54" cy="56" r="1.4" fill="' + ENCRE + '"/>';
    } },
    chouette: { le: 'la chouette', un: 'une chouette', du: 'de la chouette', fond: '#ffe0ef', dessin: function () {
      return '<path d="M18 16 40 30 20 44Z" fill="#6f51a8"/><path d="M82 16 60 30 80 44Z" fill="#6f51a8"/>' +
        '<path d="M50 94c-22 0-34-14-34-36s12-36 34-36 34 14 34 36-12 36-34 36Z" fill="#8a69c6"/><path d="M50 92c-12 0-20-8-20-20 6 5 13 6 20 6s14-1 20-6c0 12-8 20-20 20Z" fill="#e7dbfa"/>' +
        '<path d="M38 80l4 4 4-4M46 86l4 4 4-4M54 80l4 4 4-4" fill="none" stroke="#8a69c6" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/>' +
        '<circle cx="35" cy="50" r="16" fill="#fff8ee"/><circle cx="65" cy="50" r="16" fill="#fff8ee"/><circle cx="35" cy="50" r="9" fill="#ffc83d"/><circle cx="65" cy="50" r="9" fill="#ffc83d"/>' +
        oeil(35, 50, 5.4) + oeil(65, 50, 5.4) + '<path d="M44 60h12l-6 10Z" fill="#f2903a"/>';
    } },
    chat: { le: 'le chat', un: 'un chat', du: 'du chat', fond: '#dff3c4', dessin: function () {
      return '<path d="M14 18 42 34 18 56Z" fill="#59638c"/><path d="M86 18 58 34 82 56Z" fill="#59638c"/><path d="M21 28 34 36 23 46Z" fill="#f7a9bd"/><path d="M79 28 66 36 77 46Z" fill="#f7a9bd"/>' +
        '<ellipse cx="50" cy="62" rx="35" ry="30" fill="#6b76a3"/><path d="M50 32v11M40 34l2 9M60 34l-2 9" stroke="#444d73" stroke-width="3.4" stroke-linecap="round"/>' +
        '<ellipse cx="50" cy="76" rx="15" ry="11" fill="#f4f1fa"/>' +
        '<ellipse cx="36" cy="58" rx="6.4" ry="7" fill="#c6ef7d"/><ellipse cx="64" cy="58" rx="6.4" ry="7" fill="#c6ef7d"/><ellipse cx="36" cy="58" rx="2.4" ry="5.6" fill="' + ENCRE + '"/><ellipse cx="64" cy="58" rx="2.4" ry="5.6" fill="' + ENCRE + '"/>' +
        '<path d="M46.5 70h7l-3.5 4Z" fill="#ef6f8d"/><path d="M50 74c-1 4-5 5-8 3M50 74c1 4 5 5 8 3" fill="none" stroke="' + ENCRE + '" stroke-width="1.8" stroke-linecap="round"/>' +
        '<path d="M30 74 14 71M30 78 15 81M70 74l16-3M70 78l15 3" stroke="#fff" stroke-width="1.6" stroke-linecap="round" opacity=".9"/>';
    } }
  };

  // ---------- les fleurs ----------
  function petales(n, rx, ry, d, coul, cx, cy, extra) {
    var s = '', i; for (i = 0; i < n; i++) s += '<ellipse cx="' + cx + '" cy="' + (cy - d) + '" rx="' + rx + '" ry="' + ry + '" transform="rotate(' + (i * 360 / n) + ' ' + cx + ' ' + cy + ')" fill="' + coul + '"' + (extra || '') + '/>';
    return s;
  }
  var FLEURS = {
    marguerite: { le: 'la marguerite', un: 'une marguerite', du: 'de la marguerite', fond: '#bfe3f5', dessin: function () {
      return '<g class="tourne">' + petales(11, 7.6, 18, 25, '#fff', 50, 50, ' stroke="#d5d0e6" stroke-width="1.2"') + '</g><circle cx="50" cy="50" r="13" fill="#ffc83d"/><circle cx="46" cy="46" r="2" fill="#e99a1c"/><circle cx="54" cy="49" r="2" fill="#e99a1c"/><circle cx="48" cy="55" r="2" fill="#e99a1c"/>';
    } },
    tulipe: { le: 'la tulipe', un: 'une tulipe', du: 'de la tulipe', fond: '#fff1b8', dessin: function () {
      return '<path d="M50 62v32" stroke="#4e9e4b" stroke-width="5.5" stroke-linecap="round"/><path d="M50 90C38 88 30 78 30 66c10 2 18 10 20 24ZM50 90c12-2 20-12 20-24-10 2-18 10-20 24Z" fill="#62b947"/>' +
        '<g class="tourne"><path d="M26 16c0 0 8 6 12 14 3-9 8-16 12-22 4 6 9 13 12 22 4-8 12-14 12-14 4 24-4 48-24 48S22 40 26 16Z" fill="#ee4f63"/><path d="M50 8c7 10 12 24 10 40-2 8-6 14-10 16-4-2-8-8-10-16C38 32 43 18 50 8Z" fill="#f7748a"/></g>';
    } },
    tournesol: { le: 'le tournesol', un: 'un tournesol', du: 'du tournesol', fond: '#d7efc0', dessin: function () {
      var s = '', i; for (i = 0; i < 14; i++) s += '<path d="M50 6c6 8 6 18 0 26-6-8-6-18 0-26Z" transform="rotate(' + (i * 360 / 14) + ' 50 50)" fill="' + (i % 2 ? '#ffc83d' : '#f7a81c') + '"/>';
      return '<g class="tourne">' + s + '</g><circle cx="50" cy="50" r="19" fill="#7b4a2b"/><circle cx="50" cy="50" r="12" fill="#5d3620"/><g fill="#a96c3f"><circle cx="44" cy="45" r="1.8"/><circle cx="56" cy="45" r="1.8"/><circle cx="50" cy="52" r="1.8"/><circle cx="43" cy="56" r="1.8"/><circle cx="57" cy="56" r="1.8"/></g>';
    } },
    violette: { le: 'la violette', un: 'une violette', du: 'de la violette', fond: '#ffdcd0', dessin: function () {
      return '<g class="tourne">' + petales(5, 15, 18, 20, '#6a5be0', 50, 50) + petales(5, 6, 11, 14, '#473bb0', 50, 50) + '</g><circle cx="50" cy="50" r="8" fill="#ffc83d"/><circle cx="50" cy="50" r="3.4" fill="#f2903a"/>';
    } }
  };

  // ---------- formes et couleurs ----------
  var COULEURS = [
    { nom: 'rouge', f: 'rouge', hex: '#e9504a', ombre: '#b93530' }, { nom: 'bleu', f: 'bleue', hex: '#3f8fd6', ombre: '#2a69a8' },
    { nom: 'jaune', f: 'jaune', hex: '#f7c12a', ombre: '#c9930a' }, { nom: 'vert', f: 'verte', hex: '#4fae5a', ombre: '#34803f' },
    { nom: 'violet', f: 'violette', hex: '#9a62c9', ombre: '#6d3f99' }      // la cinquième maison des grandes enquêtes
  ];
  var FORMES = [
    { nom: 'rond', le: 'le rond', un: 'un rond', des: 'ronds', d: '<circle cx="50" cy="50" r="34"/>' },
    { nom: 'carré', le: 'le carré', un: 'un carré', des: 'carrés', d: '<rect x="19" y="19" width="62" height="62" rx="9"/>' },
    { nom: 'triangle', le: 'le triangle', un: 'un triangle', des: 'triangles', d: '<path d="M50 14 88 80H12Z" stroke-linejoin="round"/>' },
    { nom: 'étoile', le: 'l’étoile', un: 'une étoile', des: 'étoiles', d: '<path d="M50 10 61.5 36 90 39 68.500 58 75 86 50 71.500 25 86 31.500 58 10 39 38.500 36Z" stroke-linejoin="round"/>' }
  ];
  // Chaque couleur a aussi son motif (rayures, pois, uni, croisillons), pour qui distingue mal le rouge et le vert.
  // Les motifs eux-mêmes sont définis une fois, dans le décor.
  D.MOTIFS = '<pattern id="motif0" width="13" height="13" patternUnits="userSpaceOnUse" patternTransform="rotate(45)"><rect width="5" height="13" fill="#fff"/></pattern>' +
    '<pattern id="motif1" width="16" height="16" patternUnits="userSpaceOnUse"><circle cx="8" cy="8" r="4" fill="#fff"/></pattern>' +
    '<pattern id="motif3" width="17" height="17" patternUnits="userSpaceOnUse" patternTransform="rotate(45)"><path d="M0 2h17M2 0v17" stroke="#fff" stroke-width="3.4"/></pattern>' +
    '<pattern id="motif4" width="14" height="14" patternUnits="userSpaceOnUse"><rect width="14" height="4" fill="#fff"/></pattern>';
  function motif(c, dessin) { return c === 2 || c < 0 ? '' : '<g fill="url(#motif' + c + ')" opacity=".5">' + dessin + '</g>'; }
  // une forme colorée ; c = -1 : silhouette grise (en-tête de ligne) ; taille 0 = petite ; nb = combien (matrices)
  D.forme = function (f, c, o) {
    o = o || {};
    var coul = c < 0 ? { hex: '#fff', ombre: '#8d89a6' } : COULEURS[c], F = FORMES[f];
    var un = '<g fill="' + coul.hex + '" stroke="' + (c < 0 ? '#8d89a6' : coul.ombre) + '" stroke-width="' + (c < 0 ? 5 : 4.5) + '"' + (c < 0 ? ' stroke-dasharray="1 0"' : '') + '>' + F.d + '</g>' + motif(c, F.d) +
      (c !== 2 ? '' : '<g fill="#fff" opacity=".28" transform="translate(50 50) scale(.5) translate(-62 -64)">' + F.d + '</g>');
    if (o.nb) {
      var pos = o.nb === 1 ? [[50, 50, 0.62]] : o.nb === 2 ? [[29, 50, 0.44], [71, 50, 0.44]] : [[50, 27, 0.4], [27, 70, 0.4], [73, 70, 0.4]];
      return svg(pos.map(function (p) { return '<g transform="translate(' + p[0] + ' ' + p[1] + ') scale(' + p[2] + ') translate(-50 -50)">' + un + '</g>'; }).join(''));
    }
    if (o.petit) un = '<g transform="translate(50 50) scale(.56) translate(-50 -50)">' + un + '</g>';
    return svg(un);
  };
  D.tache = function (c) {
    var k = COULEURS[c];
    return svg('<path d="M50 10c16-6 34 4 37 20 3 12 9 22 2 36-8 14-24 24-41 22-16-2-33-8-38-24-4-14 2-26 8-36 6-10 18-14 32-18Z" fill="' + k.hex + '"/>' + motif(c, '<path d="M50 10c16-6 34 4 37 20 3 12 9 22 2 36-8 14-24 24-41 22-16-2-33-8-38-24-4-14 2-26 8-36 6-10 18-14 32-18Z"/>') + '<ellipse cx="38" cy="34" rx="12" ry="7" fill="#fff" opacity=".35" transform="rotate(-24 38 34)"/><circle cx="84" cy="84" r="6" fill="' + k.hex + '"/><circle cx="14" cy="22" r="4" fill="' + k.hex + '"/>');
  };

  // ---------- maisons ----------
  D.maison = function (c, habitant) {
    var k = COULEURS[c];
    return svg('<rect x="64" y="14" width="10" height="20" rx="2" fill="#a9735a"/>' +
      '<rect x="20" y="46" width="60" height="46" rx="4" fill="#fff6e4" stroke="#e3cfa9" stroke-width="2"/><rect x="20" y="84" width="60" height="8" fill="#e8d5b5"/>' +
      '<path d="M50 10 90 48a3 3 0 0 1-2 5H12a3 3 0 0 1-2-5Z" fill="' + k.hex + '"/><path d="M50 10 90 48a3 3 0 0 1-2 5H50Z" fill="' + k.ombre + '" opacity=".55"/>' + motif(c, '<path d="M50 10 90 48a3 3 0 0 1-2 5H12a3 3 0 0 1-2-5Z"/>') +
      '<path d="M26 40h12M62 40h12M38 30h8M54 30h8" stroke="#fff" stroke-width="2.4" stroke-linecap="round" opacity=".45"/>' +
      '<rect x="58" y="62" width="15" height="30" rx="7" fill="' + k.hex + '"/><circle cx="62" cy="78" r="1.8" fill="#fff"/>' +
      '<rect x="27" y="58" width="24" height="22" rx="4" fill="#bfe3f5" stroke="' + k.ombre + '" stroke-width="3"/>' +
      (habitant ? '' : '<path d="M39 58v22M27 69h24" stroke="' + k.ombre + '" stroke-width="2.4"/>'), '0 0 100 100', 'maison');
  };

  // ---------- les objets de la balance, la carotte, les clés ----------
  var OBJETS = {
    pomme: { g: 'f', le: 'la pomme', lourd: 'lourde', leger: 'légère', dessin: function (or) {
      var a = or ? '#ffc83d' : '#e9504a', b = or ? '#e39a12' : '#c2362f';
      return '<path d="M50 30c-8-8-30-8-34 14-3 20 10 44 24 44 5 0 7-2 10-2s5 2 10 2c14 0 27-24 24-44-4-22-26-22-34-14Z" fill="' + a + '"/><path d="M66 30c14 4 20 20 16 36-3 12-11 22-22 22 14-10 18-36 6-58Z" fill="' + b + '" opacity=".6"/>' +
        '<path d="M50 32c-1-9 2-16 7-21" fill="none" stroke="#6b4423" stroke-width="4" stroke-linecap="round"/><path d="M56 18c6-8 16-9 24-5-4 9-15 12-24 5Z" fill="#62b947"/><ellipse cx="32" cy="46" rx="6" ry="10" fill="#fff" opacity=".4" transform="rotate(20 32 46)"/>';
    } },
    poire: { g: 'f', le: 'la poire', lourd: 'lourde', leger: 'légère', dessin: function () {
      return '<path d="M50 18c9 0 13 8 14 18 2 12 16 18 16 34 0 14-13 22-30 22s-30-8-30-22c0-16 14-22 16-34 1-10 5-18 14-18Z" fill="#b9d94a"/><path d="M64 36c2 12 16 18 16 34 0 13-11 21-26 22 18-8 22-32 10-56Z" fill="#8fb52f" opacity=".7"/>' +
        '<path d="M50 20c0-6 2-10 5-13" fill="none" stroke="#6b4423" stroke-width="4" stroke-linecap="round"/><ellipse cx="38" cy="62" rx="5" ry="10" fill="#fff" opacity=".4" transform="rotate(14 38 62)"/>';
    } },
    // des fruits de taille voisine : n'importe lequel peut être le plus lourd, la balance seule le dit
    // (avant : une citrouille et un champignon, et le jeu affirmait parfois « le champignon est plus lourd que la citrouille »)
    peche: { g: 'f', le: 'la pêche', lourd: 'lourde', leger: 'légère', dessin: function () {
      return '<circle cx="50" cy="56" r="36" fill="#f7a05e"/><path d="M50 20c18 0 36 16 36 36s-16 36-34 36c20-12 24-48-2-72Z" fill="#ec6f5a" opacity=".75"/><path d="M50 22c-6 12-6 26 0 38" fill="none" stroke="#d9603f" stroke-width="3" stroke-linecap="round"/>' +
        '<path d="M50 22c0-6 1-9 4-12" fill="none" stroke="#6b4423" stroke-width="4" stroke-linecap="round"/><path d="M55 14c6-8 16-9 24-5-4 9-15 12-24 5Z" fill="#62b947"/><ellipse cx="32" cy="46" rx="6" ry="10" fill="#fff" opacity=".4" transform="rotate(20 32 46)"/>';
    } },
    citron: { g: 'm', le: 'le citron', lourd: 'lourd', leger: 'léger', dessin: function () {
      return '<path d="M8 54c6-22 22-32 42-32s36 10 42 32c-6 22-22 32-42 32S14 76 8 54Z" fill="#ffd83d"/><path d="M92 54c-6 22-22 32-42 32-10 0-19-3-26-8 28 6 50-6 56-38 5 4 9 8 12 14Z" fill="#eab308" opacity=".7"/>' +
        '<circle cx="8" cy="54" r="5" fill="#eab308"/><path d="M84 40c2-8 8-12 14-12 0 8-6 14-14 12Z" fill="#62b947"/><ellipse cx="34" cy="42" rx="10" ry="5" fill="#fff" opacity=".45" transform="rotate(-24 34 42)"/>';
    } }
  };
  D.objet = function (nom, or) { return svg(OBJETS[nom].dessin(or)); };
  D.carotte = function () {
    return svg('<path d="M48 30c-8-8-10-18-6-24 6 4 9 12 8 22 3-10 9-16 16-16 0 8-5 16-12 20Z" fill="#62b947"/><path d="M36 34c8-8 24-8 30 2 6 12-10 44-18 56-4 4-8 0-9-4-4-18-11-44-3-54Z" fill="#f2903a"/><path d="M40 50h10M44 64h8M56 44h8" stroke="#c96a1c" stroke-width="3" stroke-linecap="round"/>');
  };
  var CLES = [{ nom: 'dorée', hex: '#f7c12a', ombre: '#b9860a', le: 'la clé dorée', porte: 'le portillon doré' }, { nom: 'bleue', hex: '#3f8fd6', ombre: '#245f9c', le: 'la clé bleue', porte: 'le portillon bleu' }];
  D.cle = function (k) {
    var c = CLES[k];
    return svg('<g fill="none" stroke="' + c.ombre + '" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"><circle cx="30" cy="50" r="17" fill="' + c.hex + '"/><circle cx="30" cy="50" r="6" fill="#fff8ec"/><path d="M47 50h42v14M74 50v12" stroke="' + c.ombre + '" stroke-width="15"/><path d="M47 50h42v14M74 50v12" stroke="' + c.hex + '" stroke-width="7"/></g>');
  };
  D.portillon = function (k, vertical) {
    var c = CLES[k];
    return '<g class="portillon' + (vertical ? ' debout' : '') + '"><rect x="-22" y="-9" width="44" height="18" rx="5" fill="' + c.hex + '" stroke="' + c.ombre + '" stroke-width="3"/><path d="M-12-9v18M0-9v18M12-9v18" stroke="' + c.ombre + '" stroke-width="2.4"/>' +
      '<circle r="7.5" fill="#fff8ec" stroke="' + c.ombre + '" stroke-width="2.6"/><path d="M0-2.5v5" stroke="' + c.ombre + '" stroke-width="3" stroke-linecap="round"/></g>';
  };

  // ---------- Lili la coccinelle, la jardinière ----------
  D.lili = function () {
    return svg('<g class="antennes" fill="none" stroke="' + ENCRE + '" stroke-width="3" stroke-linecap="round"><path d="M40 26C36 14 30 10 24 10M60 26c4-12 10-16 16-16"/></g><circle cx="23" cy="10" r="4" fill="' + ENCRE + '"/><circle cx="77" cy="10" r="4" fill="' + ENCRE + '"/>' +
      '<ellipse cx="50" cy="62" rx="38" ry="33" fill="#e9504a"/><path d="M50 30v64" stroke="' + ENCRE + '" stroke-width="3"/>' +
      '<g fill="' + ENCRE + '"><circle cx="30" cy="58" r="7"/><circle cx="70" cy="58" r="7"/><circle cx="36" cy="80" r="5.5"/><circle cx="64" cy="80" r="5.5"/><circle cx="22" cy="74" r="3.6"/><circle cx="78" cy="74" r="3.6"/></g>' +
      '<path d="M22 44c4-16 16-24 28-24s24 8 28 24c-8 6-18 8-28 8s-20-2-28-8Z" fill="' + ENCRE + '"/>' +
      '<circle cx="39" cy="36" r="8" fill="#fff"/><circle cx="61" cy="36" r="8" fill="#fff"/><g class="oeil"><circle cx="40.500" cy="37" r="4" fill="' + ENCRE + '"/><circle cx="62.500" cy="37" r="4" fill="' + ENCRE + '"/><circle cx="42" cy="35.500" r="1.400" fill="#fff"/><circle cx="64" cy="35.500" r="1.400" fill="#fff"/></g>' +
      '<path d="M44 46c4 3 8 3 12 0" fill="none" stroke="#fff" stroke-width="2.4" stroke-linecap="round"/>' +
      '<path d="M26 26c8-12 40-12 48 0-2-12-12-20-24-20S28 14 26 26Z" fill="#ffd66b"/><path d="M18 28c20-8 44-8 64 0" fill="none" stroke="#e9a92c" stroke-width="5" stroke-linecap="round"/>', '0 0 100 100', 'lili');
  };

  // ---------- la balance ----------
  // sens : -1 le plateau gauche descend, 0 équilibre, 1 le droit descend. Les objets sont posés par le jeu (HTML par-dessus).
  D.balance = function () {
    return svg('<path d="M150 118 128 196h44Z" fill="#b07a3c"/><rect x="96" y="192" width="108" height="14" rx="7" fill="#8a5a2b"/>' +
      '<g class="fleau"><rect x="34" y="112" width="232" height="10" rx="5" fill="#d39a58"/><circle cx="150" cy="117" r="10" fill="#ffc83d" stroke="#b07a3c" stroke-width="3"/></g>', '0 0 300 210', 'balance');
  };

  // ---------- le décor : le jardin ----------
  // Le fond est un dessin fixe (peint une seule fois). Ce qui bouge — soleil, nuages, papillons, quelques fleurs — est posé
  // par-dessus en petits calques séparés, animés seulement par transform : le navigateur n'a jamais à redessiner le jardin.
  function calque(cls, x, y, l, h, contenu, style) {
    return '<div class="' + cls + '" style="left:' + (x / 12).toFixed(3) + '%;top:' + (y / 8).toFixed(3) + '%;width:' + (l / 12).toFixed(3) + '%;height:' + (h / 8).toFixed(3) + '%;' + (style || '') + '">' +
      '<svg viewBox="' + x + ' ' + y + ' ' + l + ' ' + h + '" aria-hidden="true" focusable="false">' + contenu + '</svg></div>';
  }
  D.decor = function () {
    var fleurs = '', vivantes = '', i, x, cs = ['#f59bb5', '#fff', '#ffc83d', '#9a7bd1', '#f2644e'];
    for (i = 0; i < 26; i++) { x = (i * 97 + 31) % 1200; var y = 690 + (i * 53) % 96, c = cs[i % 5];
      var tete = '<circle r="7" fill="' + c + '"/><circle r="3" fill="' + (c === '#ffc83d' ? '#f2903a' : '#ffe08a') + '"/>';
      fleurs += '<g transform="translate(' + x + ' ' + y + ')"><path d="M0 0v18" stroke="#3f8a4a" stroke-width="3" stroke-linecap="round"/>' + (i % 3 ? tete : '') + '</g>';
      // une fleur sur trois se balance au vent, autour du pied de sa tige
      if (i % 3 === 0) vivantes += calque('brin', x - 8, y - 8, 16, 16, '<g transform="translate(' + x + ' ' + y + ')">' + tete + '</g>', 'animation-delay:' + (-(i % 7) * 0.6) + 's'); }
    var piquets = ''; for (i = 0; i < 30; i++) piquets += '<path d="M' + (i * 42 - 10) + ' 540v-58l11-12 11 12v58Z" fill="#fff6e4" stroke="#e3cfa9" stroke-width="2"/>';
    function papillon(n, coul) {
      var aile = '<svg viewBox="-28 -16 28 28" aria-hidden="true" focusable="false"><path d="M0 0c-14-18-30-10-24 4 4 10 16 8 24-4Z" fill="' + coul + '"/></svg>';
      return '<div class="papillon p' + n + '"><span class="ailes"><i>' + aile + '</i><i>' + aile + '</i></span><b></b></div>';
    }
    return '<div class="calque"><svg class="fond" viewBox="0 0 1200 800" aria-hidden="true" focusable="false">' +
      '<defs>' + D.MOTIFS + '<linearGradient id="ciel" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#9fdcf0"/><stop offset=".62" stop-color="#e4f6ea"/><stop offset="1" stop-color="#fff3c9"/></linearGradient></defs>' +
      '<rect width="1200" height="800" fill="url(#ciel)"/>' +
      '<path d="M0 470c160-80 320-90 470-34 140 52 260 30 400-20 120-42 240-30 330 14v370H0Z" fill="#a9dd8a"/>' +
      '<g fill="#7cc66a"><circle cx="110" cy="420" r="58"/><circle cx="170" cy="440" r="44"/><circle cx="1010" cy="418" r="52"/><circle cx="1070" cy="440" r="62"/><circle cx="1140" cy="430" r="40"/></g>' +
      '<rect x="100" y="440" width="14" height="60" fill="#9c6b3f"/><rect x="1056" y="450" width="16" height="60" fill="#9c6b3f"/>' +
      '<g fill="#f2644e"><circle cx="92" cy="408" r="7"/><circle cx="132" cy="430" r="7"/><circle cx="160" cy="416" r="7"/><circle cx="1036" cy="412" r="7"/><circle cx="1090" cy="424" r="7"/><circle cx="1066" cy="398" r="7"/></g>' +
      piquets + '<rect y="500" width="1200" height="10" fill="#fff6e4" stroke="#e3cfa9" stroke-width="2"/><rect y="522" width="1200" height="10" fill="#fff6e4" stroke="#e3cfa9" stroke-width="2"/>' +
      '<path d="M0 540h1200v260H0Z" fill="#8fd273"/><path d="M0 540c200 26 420-20 620 6s400 22 580-6v30H0Z" fill="#a9dd8a"/>' +
      '<path d="M0 730c220-34 420 20 640-4s380-30 560 0v74H0Z" fill="#6fbb5c"/>' + fleurs + '</svg>' +
      calque('soleil', 948, 28, 184, 184, '<circle cx="1040" cy="120" r="88" fill="#fff3b0" opacity=".55"/><circle cx="1040" cy="120" r="58" fill="#ffd95a"/>') +
      calque('nuage n1', 106, 62, 168, 88, '<g fill="#fff" opacity=".92"><ellipse cx="190" cy="120" rx="80" ry="27"/><ellipse cx="150" cy="103" rx="40" ry="27"/><ellipse cx="215" cy="96" rx="46" ry="32"/></g>') +
      calque('nuage n2', 632, 26, 136, 68, '<g fill="#fff" opacity=".8"><ellipse cx="700" cy="70" rx="64" ry="20"/><ellipse cx="676" cy="58" rx="32" ry="20"/><ellipse cx="724" cy="53" rx="35" ry="24"/></g>') +
      vivantes + papillon(1, '#f59bb5') + papillon(2, '#ffd95a') + '</div>';
  };

  D.svg = svg;
  D.ANIMAUX = ANIMAUX; D.FLEURS = FLEURS; D.COULEURS = COULEURS; D.FORMES = FORMES; D.OBJETS = OBJETS; D.CLES = CLES;
  D.animal = function (nom) { return svg(ANIMAUX[nom].dessin()); };
  D.fleur = function (nom) { return svg(FLEURS[nom].dessin()); };
  D.etre = function (nom) { return ANIMAUX[nom] ? D.animal(nom) : D.fleur(nom); };
  D.info = function (nom) { return ANIMAUX[nom] || FLEURS[nom]; };

  // ---------- small pictures of each kind of puzzle, for the map ----------
  function c_(x, y, r, k) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + k + '"/>'; }
  function r_(x, y, w, h, k) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="4" fill="' + k + '"/>'; }
  var R = '#e9504a', B = '#3f8fd6', J = '#f7c12a', V = '#4fae5a', BOIS = '#c98d4f';
  var mini = function (x, y, t, s) { return s.replace('<svg ', '<svg x="' + x + '" y="' + y + '" width="' + t + '" height="' + t + '" '); };
  var PICTOS = {
    grille: function () { return [[0, 0, R], [1, 0, B], [2, 0, V], [0, 1, V], [1, 1, R], [2, 1, '#fff'], [0, 2, B], [1, 2, V], [2, 2, R]].map(function (q) { return r_(12 + q[0] * 26, 12 + q[1] * 26, 23, 23, '#fff6e4') + c_(23.5 + q[0] * 26, 23.5 + q[1] * 26, 8.5, q[2]); }).join(''); },
    tableau: function () { return r_(38, 12, 50, 22, '#e9dcc0') + r_(12, 38, 22, 50, '#e9dcc0') + [[0, 0, R], [1, 0, B], [0, 1, R], [1, 1, B]].map(function (q) { return r_(38 + q[0] * 26, 38 + q[1] * 26, 24, 24, '#fff6e4') + (q[1] ? r_(43 + q[0] * 26, 43 + q[1] * 26, 14, 14, q[2]) : c_(50 + q[0] * 26, 50 + q[1] * 26, 8, q[2])); }).join('') + c_(50, 23, 7, R) + c_(76, 23, 7, B) + c_(23, 50, 7, '#fff') + r_(16.500, 70, 13, 13, '#fff'); },
    laby: function () { return '<path d="M16 84V18h30v40h34V18" fill="none" stroke="#f3dfb3" stroke-width="15" stroke-linecap="round" stroke-linejoin="round"/>' + mini(64, 2, 32, D.carotte()) + c_(16, 84, 9, R); },
    maisons: function () { return mini(0, 22, 62, D.maison(0)) + mini(42, 22, 62, D.maison(1)); }, deduction: function () { return mini(4, 0, 50, D.maison(3)) + mini(48, 0, 50, D.maison(1)) + r_(10, 54, 24, 36, '#fff') + r_(38, 54, 24, 36, '#fff') + r_(66, 54, 24, 36, V) + '<path d="M15 64l14 14M29 64L15 78M43 64l14 14M57 64L43 78" stroke="' + R + '" stroke-width="5" stroke-linecap="round"/><path d="M71 72l5 6 9-13" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round"/>'; },
    formes: function () { return c_(16, 50, 12, R) + r_(33, 38, 24, 24, B) + c_(74, 50, 12, R) + '<text x="92" y="88" text-anchor="end" font-size="34" font-weight="700" fill="#fff">?</text>'; },
    nombres: function () { return '<g font-weight="700" font-size="27" text-anchor="middle" fill="#1d2b4f">' + [[22, 74, 2], [50, 50, 4], [78, 26, 6]].map(function (q) { return c_(q[0], q[1], 18, '#f6efe0') + '<text x="' + q[0] + '" y="' + (q[1] + 10) + '">' + q[2] + '</text>'; }).join('') + '</g>'; },
    matrice: function () { return [[0, 0, R], [1, 0, B], [2, 0, J], [0, 1, B], [1, 1, J], [2, 1, R], [0, 2, J], [1, 2, R]].map(function (q) { return r_(12 + q[0] * 26, 12 + q[1] * 26, 23, 23, '#fff') + r_(17 + q[0] * 26, 17 + q[1] * 26, 13, 13, q[2]); }).join('') + r_(64, 64, 23, 23, '#ffc83d') + '<text x="75.500" y="83" text-anchor="middle" font-size="21" font-weight="700" fill="#1d2b4f">?</text>'; },
    pesees: function () { return '<path d="M50 22v62M30 86h40M16 30l68 14" stroke="#fff6e4" stroke-width="6" stroke-linecap="round"/>' + mini(2, 30, 34, D.objet('citron')) + mini(64, 42, 34, D.objet('pomme')); }, balance: function () { return '<path d="M50 20v64M30 86h40M16 34h68" stroke="#fff6e4" stroke-width="6" stroke-linecap="round"/>' + mini(0, 36, 36, D.objet('pomme')) + mini(64, 36, 36, D.objet('pomme', true)); },
    collier: function () { return '<path d="M6 30Q50 100 94 30" fill="none" stroke="#fff6e4" stroke-width="4"/>' + [[14, 42, R], [33, 59, J], [54, 64, R], [74, 53, J]].map(function (q) { return c_(q[0], q[1], 10, q[2]); }).join('') + '<circle cx="90" cy="36" r="9" fill="none" stroke="#fff" stroke-width="3" stroke-dasharray="4 4"/>'; },
    cerceaux: function () { return '<circle cx="38" cy="50" r="30" fill="#fff6e4" fill-opacity=".35" stroke="' + R + '" stroke-width="6"/><circle cx="64" cy="50" r="30" fill="#fff6e4" fill-opacity=".35" stroke="' + B + '" stroke-width="6"/>' + r_(44, 43, 14, 14, J) + c_(22, 50, 7, J) + r_(74, 43, 12, 14, R); },
    file: function () { return mini(0, 30, 40, D.animal('lapin')) + mini(31, 30, 40, D.animal('renard')) + mini(62, 30, 40, D.animal('chat')); },
    pots: function () { return r_(12, 76, 76, 10, '#7d5126') + r_(20, 56, 60, 19, B) + r_(29, 36, 42, 19, J) + r_(37, 16, 26, 19, R); },
    grandit: function () { var s = '', i, j; [[4, 1], [24, 2], [56, 3]].forEach(function (q) { for (i = 0; i < q[1]; i++) for (j = 0; j <= i; j++) s += r_(q[0] + i * 14, 70 - j * 14, 13, 13, j ? J : '#fff6e4'); }); return s + '<path d="M10 92h76" stroke="#fff6e4" stroke-width="3"/>'; },
    tous: function () { return mini(4, 18, 44, D.animal('chat')) + mini(52, 18, 44, D.animal('chat')) + '<path d="M12 24q14-22 28 0z" fill="' + R + '"/><path d="M60 24q14-22 28 0z" fill="' + B + '"/><path d="M12 62h28l3 12H9zM60 62h28l3 12H57z" fill="' + V + '"/>'; },
    traversee: function () { return '<path d="M4 72q12-9 23 0t23 0 23 0 23 0v22H4z" fill="' + B + '"/>' + mini(30, 22, 40, D.animal('lapin')) + '<path d="M18 58h64c-3 14-12 20-22 20H40c-10 0-19-6-22-20z" fill="' + BOIS + '" stroke="#1d2b4f" stroke-width="3"/>'; },
    seaux: function () { return [[6, 24, 40], [54, 44, 38]].map(function (q) { return '<path d="M' + q[0] + ' ' + q[1] + 'l6 ' + (84 - q[1]) + 'h' + (q[2] - 12) + 'l6-' + (84 - q[1]) + 'z" fill="#fff" stroke="#1d2b4f" stroke-width="4" stroke-linejoin="round"/><path d="M' + (q[0] + 4) + ' 62l3 20h' + (q[2] - 14) + 'l3-20z" fill="#69b7ef"/>'; }).join(''); },
    petales: function () { return mini(4, 26, 46, D.fleur('tulipe')) + mini(50, 26, 46, D.fleur('marguerite')); },
    etiquettes: function () { return r_(12, 42, 76, 44, R) + r_(12, 42, 76, 9, '#b93530') + r_(42, 38, 16, 22, J) + r_(22, 8, 56, 26, '#fff6e4') + '<path d="M30 17h40M30 25h26" stroke="#1d2b4f" stroke-width="4" stroke-linecap="round"/>'; }
  };
  D.picto = function (type) { return svg((PICTOS[type] || PICTOS.formes)()); };

  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Dessin = D;
})(typeof window !== 'undefined' ? window : this);
