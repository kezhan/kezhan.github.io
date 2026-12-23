// L'atelier des artistes : tous les dessins. Rien n'est copié d'une œuvre : les « tableaux » sont des compositions
// originales, tracées ici en SVG (viewBox 0 0 400 300), dans l'esprit d'une manière de peindre.
(function () {
  'use strict';
  var X = {};
  function svg(dedans, vb, cls) { return '<svg' + (cls ? ' class="' + cls + '"' : '') + ' viewBox="' + (vb || '0 0 400 300') + '" aria-hidden="true">' + dedans + '</svg>'; }
  X.svg = svg;

  // ---------- Mina, la souris peintre ----------
  X.mina = function () {
    return svg(
      '<path class="queue" d="M88 104c20 4 28-10 20-22" fill="none" stroke="#d98a9a" stroke-width="5" stroke-linecap="round"/>' +
      '<path d="M30 118c0-26 14-34 30-34s30 8 30 34z" fill="#3d6fb5"/><path d="M48 86h24l-4 32H52z" fill="#fff7e3"/>' +
      '<circle cx="50" cy="98" r="3" fill="#e23d3d"/><circle cx="66" cy="106" r="3" fill="#ffd92e"/><circle cx="56" cy="110" r="2.4" fill="#3aa655"/>' +
      '<g class="oreille"><circle cx="24" cy="40" r="19" fill="#9aa0ad"/><circle cx="24" cy="40" r="11" fill="#f5b5c2"/></g>' +
      '<g class="oreille"><circle cx="96" cy="40" r="19" fill="#9aa0ad"/><circle cx="96" cy="40" r="11" fill="#f5b5c2"/></g>' +
      '<ellipse cx="60" cy="62" rx="33" ry="29" fill="#b4bac6"/><ellipse cx="60" cy="74" rx="17" ry="12" fill="#eef0f4"/>' +
      '<ellipse cx="60" cy="68" rx="5" ry="4" fill="#e7639c"/><path d="M60 72v5m0 0c-3 4-8 4-10 1m10-1c3 4 8 4 10 1" fill="none" stroke="#2b2540" stroke-width="2.2" stroke-linecap="round"/>' +
      '<path d="M42 72 26 68M42 77l-16 3M78 72l16-4M78 77l16 3" stroke="#2b2540" stroke-width="1.4" stroke-linecap="round"/>' +
      '<g class="oeil"><ellipse cx="47" cy="57" rx="4.6" ry="5.6" fill="#2b2540"/><circle cx="48.6" cy="55" r="1.7" fill="#fff"/></g>' +
      '<g class="oeil"><ellipse cx="73" cy="57" rx="4.6" ry="5.6" fill="#2b2540"/><circle cx="74.6" cy="55" r="1.7" fill="#fff"/></g>' +
      '<path d="M26 36c8-20 60-24 72-2 4 8-8 8-36 8s-40 2-36-6z" fill="#e23d3d"/><path d="M62 16c0-6 6-8 8-4" fill="none" stroke="#b02a2a" stroke-width="4" stroke-linecap="round"/>' +
      '<g class="pinceau"><path d="M100 112 112 70" stroke="#c98b3c" stroke-width="5" stroke-linecap="round"/><path d="M110 74l4-14c4-2 6 2 4 6l-4 10z" fill="#3aa655"/><circle cx="100" cy="108" r="7" fill="#b4bac6"/></g>',
      '0 0 120 120');
  };

  // ---------- le décor : un atelier sous les toits ----------
  X.decor = function () {
    var s = '<svg viewBox="0 0 1200 700" preserveAspectRatio="xMidYMid slice"><defs>' +
      '<linearGradient id="aMur" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#f6e7c8"/><stop offset="1" stop-color="#ecd3a6"/></linearGradient>' +
      '<linearGradient id="aCiel" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#8fd0f2"/><stop offset="1" stop-color="#e6f6ff"/></linearGradient></defs>' +
      '<rect width="1200" height="700" fill="url(#aMur)"/>', i;
    // la verrière
    s += '<g transform="translate(820 40)"><rect x="-12" y="-12" width="324" height="264" rx="10" fill="#8a5a36"/><rect width="300" height="240" fill="url(#aCiel)"/>' +
      '<g class="nuage"><ellipse cx="80" cy="70" rx="46" ry="18" fill="#fff"/><ellipse cx="110" cy="56" rx="30" ry="18" fill="#fff"/></g>' +
      '<path d="M0 240c40-60 90-70 130-30 40-70 120-60 170 30z" fill="#7cc48a"/>' +
      '<path d="M100 0v240M200 0v240M0 120h300" stroke="#8a5a36" stroke-width="8"/></g>';
    // des cadres au mur, à gauche
    [[70, 70, 150, 110, '#e23d3d', '#ffd92e'], [250, 50, 100, 130, '#2a4fb8', '#f58a1f'], [90, 220, 110, 90, '#3aa655', '#f27aa8']].forEach(function (c) {
      s += '<g transform="translate(' + c[0] + ' ' + c[1] + ')"><rect x="-8" y="-8" width="' + (c[2] + 16) + '" height="' + (c[3] + 16) + '" rx="4" fill="#b98a4a"/><rect width="' + c[2] + '" height="' + c[3] + '" fill="#fff7e3"/>' +
        '<circle cx="' + c[2] * 0.35 + '" cy="' + c[3] * 0.45 + '" r="' + c[3] * 0.24 + '" fill="' + c[4] + '"/><rect x="' + c[2] * 0.5 + '" y="' + c[3] * 0.4 + '" width="' + c[2] * 0.36 + '" height="' + c[3] * 0.42 + '" fill="' + c[5] + '"/></g>';
    });
    // le plancher et ses taches de peinture
    s += '<rect y="540" width="1200" height="160" fill="#b98455"/><rect y="540" width="1200" height="10" fill="#8f6238"/>';
    for (i = 0; i < 7; i++) s += '<path d="M' + (i * 190 - 40) + ' 550l-60 150" stroke="#9a6b40" stroke-width="3" opacity=".6"/>';
    [[140, 630, '#e23d3d'], [420, 600, '#ffd92e'], [700, 660, '#1aa0e0'], [980, 610, '#3aa655'], [1100, 670, '#f27aa8']].forEach(function (t) {
      s += '<ellipse cx="' + t[0] + '" cy="' + t[1] + '" rx="34" ry="12" fill="' + t[2] + '" opacity=".85"/><circle cx="' + (t[0] + 44) + '" cy="' + (t[1] - 8) + '" r="6" fill="' + t[2] + '" opacity=".85"/>';
    });
    return s + '</svg>';
  };

  // ---------- formes des tampons et des papiers découpés (dans un carré de −50 à 50) ----------
  function poly(pts) { return 'M' + pts.map(function (p) { return p[0].toFixed(1) + ' ' + p[1].toFixed(1); }).join('L') + 'z'; }
  function rayons(n, f) { var p = [], i, a, r; for (i = 0; i < n; i++) { a = i / n * Math.PI * 2 - Math.PI / 2; r = f(i, a); p.push([Math.cos(a) * r, Math.sin(a) * r]); } return poly(p); }
  function rondA(cx, cy, r) { return 'M' + (cx - r).toFixed(1) + ' ' + cy.toFixed(1) + 'a' + r + ' ' + r + ' 0 1 0 ' + 2 * r + ' 0a' + r + ' ' + r + ' 0 1 0 ' + (-2 * r) + ' 0z'; }
  X.formes = {
    rond: { n: 'rond', d: rondA(0, 0, 44) },
    etoile: { n: 'étoile', d: rayons(10, function (i) { return i % 2 ? 20 : 48; }) },
    coeur: { n: 'cœur', d: 'M0 42C-66-4-40-52 0-20C40-52 66-4 0 42z' },
    fleur: { n: 'fleur', d: [0, 1, 2, 3, 4].map(function (k) { var a = k / 5 * Math.PI * 2 - Math.PI / 2; return rondA(Math.cos(a) * 26, Math.sin(a) * 26, 20); }).join('') + rondA(0, 0, 16) },
    feuille: { n: 'feuille', d: 'M0-48C36-20 36 20 0 48C-36 20-36-20 0-48z' },
    lune: { n: 'lune', d: 'M14-44A46 46 0 1 0 14 44A36 36 0 1 1 14-44z' }
  };
  X.papiers = {
    algue: { n: 'algue', d: (function () { var p = [], i, t; for (i = 0; i <= 24; i++) { t = i / 24; p.push([(9 + 15 * Math.abs(Math.sin(t * Math.PI * 4))) * (1.15 - t * 0.6), 48 - t * 96]); } for (i = 24; i >= 0; i--) { t = i / 24; p.push([-(9 + 15 * Math.abs(Math.sin(t * Math.PI * 4 + 0.6))) * (1.15 - t * 0.6), 48 - t * 96]); } return poly(p); })() },
    galet: { n: 'galet', d: rayons(28, function (i, a) { return 38 + 7 * Math.sin(a * 2 + 1) + 4 * Math.sin(a * 3); }) },
    vague: { n: 'vague', d: (function () { var p = [], i, t; for (i = 0; i <= 20; i++) { t = i / 20; p.push([-48 + t * 96, -14 + 10 * Math.sin(t * Math.PI * 3)]); } for (i = 20; i >= 0; i--) { t = i / 20; p.push([-48 + t * 96, 12 + 10 * Math.sin(t * Math.PI * 3)]); } return poly(p); })() },
    eclat: { n: 'éclat', d: rayons(16, function (i) { return i % 2 ? 22 + (i % 3) * 2 : 40 + (i % 5) * 2; }) },
    carre: { n: 'carré', d: 'M-42-38L40-44L46 36L-38 44z' },
    triangle: { n: 'triangle', d: 'M-4-46L46 38L-44 34z' }
  };
  X.icone = function (d, c) { return svg('<path d="' + d + '" fill="' + (c || 'currentColor') + '" fill-rule="nonzero"/>', '-54 -54 108 108'); };

  // ---------- pictogrammes des outils et des boutons ----------
  var P = 'fill="none" stroke="currentColor" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"';
  X.picto = {
    pinceau: svg('<path d="M30 8 16 24" ' + P + ' stroke-width="5"/><path d="M15 23c-5 0-7 4-7 8 0 2-2 3-3 3 6 3 14 1 14-6 0-2-2-5-4-5z" fill="currentColor"/>', '0 0 40 40'),
    points: svg('<g fill="currentColor"><circle cx="9" cy="12" r="4"/><circle cx="21" cy="8" r="4"/><circle cx="31" cy="15" r="4"/><circle cx="13" cy="25" r="4"/><circle cx="26" cy="27" r="4"/><circle cx="19" cy="18" r="3"/><circle cx="8" cy="34" r="3"/><circle cx="33" cy="34" r="3"/></g>', '0 0 40 40'),
    tache: svg('<path d="M20 5c8 0 15 5 14 13-1 5 3 7 1 12-3 6-12 6-17 4-6-2-13-3-13-11 0-9 7-18 15-18z" fill="currentColor" opacity=".55"/><circle cx="17" cy="19" r="8" fill="currentColor"/>', '0 0 40 40'),
    traits: svg('<path d="M6 12l8-5M18 13l8-5M29 16l6-6M5 24l8-5M16 25l9-5M28 28l7-5M8 35l8-5M21 36l8-5" ' + P + ' stroke-width="4"/>', '0 0 40 40'),
    tampon: svg('<path d="M15 6h10v12h7v8H8v-8h7z" fill="currentColor"/><path d="M6 31h28" ' + P + ' stroke-width="5"/>', '0 0 40 40'),
    papier: svg('<path d="M5 9l20-4 10 18-14 12L6 28z" fill="currentColor" opacity=".5"/><circle cx="12" cy="30" r="4" ' + P + '/><circle cx="24" cy="33" r="4" ' + P + '/><path d="M15 27 30 8M21 30 12 9" ' + P + '/>', '0 0 40 40'),
    gomme: svg('<path d="M8 26 22 8l12 9-14 18h-8z" fill="#f5b5c2" stroke="currentColor" stroke-width="2.5" stroke-linejoin="round"/><path d="M14 18l12 9" stroke="currentColor" stroke-width="2.5"/><path d="M12 35h22" ' + P + '/>', '0 0 40 40'),
    annuler: svg('<path d="M15 9 6 17l9 8M7 17h17a9 9 0 0 1 0 18h-8" ' + P + ' stroke-width="4"/>', '0 0 40 40'),
    effacer: svg('<path d="M9 12h22M16 12V7h8v5M12 12l2 22h12l2-22M17 18v10M23 18v10" ' + P + '/>', '0 0 40 40'),
    fini: svg('<path d="M7 21l9 9 17-20" ' + P + ' stroke-width="6"/>', '0 0 40 40'),
    recule: svg('<circle cx="20" cy="20" r="6" fill="currentColor"/><path d="M3 20c5-9 11-13 17-13s12 4 17 13c-5 9-11 13-17 13S8 29 3 20z" ' + P + '/>', '0 0 40 40'),
    cadre: svg('<rect x="5" y="8" width="30" height="24" rx="2" ' + P + ' stroke-width="5"/><path d="M11 27l6-8 5 5 4-4 4 7z" fill="currentColor"/>', '0 0 40 40'),
    soleil: svg('<circle cx="50" cy="50" r="22" fill="#ffc21a"/><g stroke="#f58a1f" stroke-width="7" stroke-linecap="round"><path d="M50 10v10M50 80v10M10 50h10M80 50h10M22 22l7 7M71 71l7 7M78 22l-7 7M29 71l-7 7"/></g><path d="M41 53c4 6 14 6 18 0" fill="none" stroke="#a8560a" stroke-width="3.5" stroke-linecap="round"/><circle cx="42" cy="45" r="3" fill="#a8560a"/><circle cx="58" cy="45" r="3" fill="#a8560a"/>', '0 0 100 100'),
    flocon: svg('<circle cx="50" cy="50" r="42" fill="#dff3ff"/><g stroke="#2a7fc9" stroke-width="6" stroke-linecap="round" fill="none"><path d="M50 14v72M19 32l62 36M19 68l62-36"/><path d="M40 20l10 9 10-9M40 80l10-9 10 9M20 46l12-4-3-13M80 54l-12 4 3 13M71 29l-3 13 12 4M29 71l3-13-12-4"/></g>', '0 0 100 100'),
    portrait: svg('<rect x="14" y="6" width="72" height="88" rx="6" fill="#fff7e3" stroke="#b98a4a" stroke-width="7"/><ellipse cx="50" cy="44" rx="17" ry="21" fill="#f0c9a0"/><path d="M26 90c2-18 12-24 24-24s22 6 24 24z" fill="#3d6fb5"/><path d="M33 40c0-22 34-22 34 0-8-10-26-10-34 0z" fill="#6b4226"/>', '0 0 100 100'),
    paysage: svg('<rect x="6" y="16" width="88" height="68" rx="6" fill="#bfe6f5" stroke="#b98a4a" stroke-width="7"/><circle cx="72" cy="36" r="9" fill="#ffc21a"/><path d="M10 80V62l22-24 16 18 12-10 30 30v4z" fill="#3aa655"/>', '0 0 100 100'),
    nature: svg('<rect x="6" y="16" width="88" height="68" rx="6" fill="#f3e3c2" stroke="#b98a4a" stroke-width="7"/><path d="M10 66h80v14H10z" fill="#b07a48"/><path d="M26 52h48c0 14-10 18-24 18s-24-4-24-18z" fill="#3d6fb5"/><circle cx="40" cy="46" r="10" fill="#e23d3d"/><circle cx="58" cy="44" r="10" fill="#ffc21a"/>', '0 0 100 100'),
    galerie: svg('<path d="M50 6 20 30h60z" fill="none" stroke="#8a5a36" stroke-width="3"/><circle cx="50" cy="6" r="4" fill="#8a5a36"/><rect x="10" y="30" width="80" height="60" rx="4" fill="#fff7e3" stroke="#d9a520" stroke-width="9"/><circle cx="38" cy="54" r="12" fill="#e23d3d"/><path d="M48 80l16-28 16 28z" fill="#2a4fb8"/>', '0 0 100 100'),
    chevalet: svg('<path d="M30 92 44 8M70 92 56 8M50 60v36" stroke="#8a5a36" stroke-width="6" stroke-linecap="round"/><rect x="16" y="18" width="68" height="50" rx="3" fill="#fff" stroke="#c9b28a" stroke-width="3"/><path d="M24 54c10-22 18 4 26-14s16-6 26-14" fill="none" stroke="#e23d3d" stroke-width="6" stroke-linecap="round"/><circle cx="34" cy="34" r="6" fill="#ffd92e"/>', '0 0 100 100')
  };

  // ---------- trois tableaux à explorer (4 ans : le détail caché) ----------
  function fleurS(x, y, c) { return '<path d="M' + x + ' ' + (y + 22) + 'V' + y + '" stroke="#2f8a48" stroke-width="3"/><g fill="' + c + '"><circle cx="' + (x - 6) + '" cy="' + y + '" r="5"/><circle cx="' + (x + 6) + '" cy="' + y + '" r="5"/><circle cx="' + x + '" cy="' + (y - 6) + '" r="5"/><circle cx="' + x + '" cy="' + (y + 6) + '" r="5"/></g><circle cx="' + x + '" cy="' + y + '" r="4" fill="#ffd92e"/>'; }
  function etoileS(x, y, r, c) { var p = [], i, a, q; for (i = 0; i < 10; i++) { a = i / 10 * Math.PI * 2 - Math.PI / 2; q = i % 2 ? r * 0.45 : r; p.push((x + Math.cos(a) * q).toFixed(1) + ' ' + (y + Math.sin(a) * q).toFixed(1)); } return '<path d="M' + p.join('L') + 'z" fill="' + c + '"/>'; }
  X.scenes = {
    jardin: {
      nom: 'Le jardin de Mina',
      svg: '<rect width="400" height="300" fill="#bfe6f5"/>' +
        '<circle cx="58" cy="52" r="24" fill="#ffc21a"/><g stroke="#ffc21a" stroke-width="5" stroke-linecap="round"><path d="M58 14v8M58 82v8M20 52h8M88 52h8M31 25l6 6M79 73l6 6M85 25l-6 6M37 73l-6 6"/></g>' +
        '<ellipse cx="170" cy="48" rx="34" ry="13" fill="#fff"/><ellipse cx="192" cy="38" rx="22" ry="13" fill="#fff"/>' +
        '<path d="M0 190c70-50 150-50 220-10s130 20 180-10v130H0z" fill="#86cf7a"/><path d="M0 240c90-30 200-20 400-34v94H0z" fill="#5fb866"/>' +
        '<rect x="248" y="130" width="86" height="80" fill="#fff1d6"/><path d="M238 132l53-44 53 44z" fill="#e2574c"/><rect x="282" y="168" width="22" height="42" fill="#8a5a36"/><circle cx="299" cy="190" r="2.4" fill="#ffd92e"/>' +
        '<rect x="258" y="146" width="20" height="20" fill="#8fd0f2" stroke="#8a5a36" stroke-width="3"/><rect x="310" y="146" width="18" height="18" fill="#8fd0f2" stroke="#8a5a36" stroke-width="3"/>' +
        '<rect x="318" y="96" width="12" height="26" fill="#b0715a"/>' +
        '<path d="M300 100l8 3-8 4z" fill="#f58a1f"/><ellipse cx="293" cy="104" rx="9" ry="7" fill="#2a4fb8"/><circle cx="297" cy="101" r="1.5" fill="#fff"/><path d="M284 104l-8-4v8z" fill="#2a4fb8"/>' +
        '<rect x="106" y="150" width="14" height="70" fill="#8a5a36"/><circle cx="113" cy="128" r="42" fill="#3aa655"/><circle cx="84" cy="146" r="22" fill="#3aa655"/><circle cx="142" cy="146" r="22" fill="#3aa655"/>' +
        '<g fill="#e23d3d"><circle cx="96" cy="118" r="7"/><circle cx="128" cy="108" r="7"/><circle cx="120" cy="142" r="7"/><circle cx="86" cy="150" r="7"/><circle cx="144" cy="138" r="7"/></g>' +
        '<path d="M350 36l18 16-18 20-14-20z" fill="#f27aa8"/><path d="M350 36v36M336 52h32" stroke="#b9447a" stroke-width="2"/><path d="M350 72c-8 14 6 20-4 34s4 22-6 34" fill="none" stroke="#6b4226" stroke-width="1.6"/>' +
        '<g><ellipse cx="190" cy="232" rx="20" ry="13" fill="#f39a45"/><circle cx="172" cy="220" r="11" fill="#f39a45"/><path d="M164 213l-2-10 8 5zM178 212l5-9 2 10z" fill="#f39a45"/><circle cx="168" cy="219" r="1.6" fill="#2b2540"/><circle cx="175" cy="219" r="1.6" fill="#2b2540"/><path d="M208 232c12 0 14-12 8-18" fill="none" stroke="#f39a45" stroke-width="5" stroke-linecap="round"/></g>' +
        '<g><ellipse cx="66" cy="262" rx="20" ry="6" fill="#f0c9a0"/><circle cx="62" cy="250" r="13" fill="#b9814a"/><path d="M62 250m-7 0a7 7 0 1 0 14 0a5 5 0 1 0-10 0" fill="none" stroke="#7a4b2c" stroke-width="2.4"/><path d="M82 258l5-12M86 259l8-10" stroke="#f0c9a0" stroke-width="2.4" stroke-linecap="round"/></g>' +
        fleurS(236, 252, '#e23d3d') + fleurS(270, 262, '#8a4fc7') + fleurS(306, 250, '#f58a1f') + fleurS(342, 264, '#f27aa8') + fleurS(374, 248, '#fff'),
      details: [{ n: 'le soleil', x: 58, y: 52, r: 30 }, { n: 'le chat', x: 186, y: 224, r: 28 }, { n: 'l’oiseau', x: 293, y: 103, r: 20 }, { n: 'le cerf-volant', x: 351, y: 54, r: 24 }, { n: 'l’escargot', x: 68, y: 254, r: 24 }, { n: 'la porte', x: 293, y: 188, r: 22 }]
    },
    mer: {
      nom: 'Le petit port',
      svg: '<rect width="400" height="300" fill="#cdeefb"/><rect y="130" width="400" height="170" fill="#2f8fd0"/>' +
        '<g stroke="#8fd0f2" stroke-width="3" stroke-linecap="round" fill="none"><path d="M20 160q8-6 16 0t16 0M250 150q8-6 16 0t16 0M180 196q8-6 16 0t16 0M30 214q8-6 16 0t16 0M300 222q8-6 16 0t16 0"/></g>' +
        '<ellipse cx="250" cy="44" rx="36" ry="13" fill="#fff"/><ellipse cx="226" cy="36" rx="22" ry="12" fill="#fff"/>' +
        '<path d="M70 52q8-9 16 0q8-9 16 0" fill="none" stroke="#2b2540" stroke-width="3" stroke-linecap="round"/>' +
        '<path d="M0 136c14-16 44-18 70 0z" fill="#e8c77a"/><path d="M34 126V96" stroke="#8a5a36" stroke-width="4"/><path d="M34 96c-16-8-22 0-24 8M34 96c16-8 22 0 24 8M34 96c-6-14-18-12-22-8M34 96c6-14 18-12 22-8" fill="none" stroke="#3aa655" stroke-width="4" stroke-linecap="round"/>' +
        '<path d="M318 180V70h26v110z" fill="#fff"/><path d="M318 92h26v20h-26zM318 134h26v20h-26z" fill="#e23d3d"/><rect x="312" y="56" width="38" height="16" fill="#2b2540"/><path d="M316 56l15-16 15 16z" fill="#e23d3d"/><rect x="324" y="59" width="14" height="10" fill="#ffd92e"/><path d="M300 180h62l8 16h-78z" fill="#9aa0ad"/>' +
        '<g><path d="M110 164h70l-12 18h-46z" fill="#e2574c"/><path d="M144 164V92" stroke="#6b4226" stroke-width="3"/><path d="M148 96l34 60h-34z" fill="#fff"/><path d="M140 104l-26 52h26z" fill="#ffd92e"/></g>' +
        '<g><path d="M220 214c10-12 26-12 36 0-10 12-26 12-36 0z" fill="#f58a1f"/><path d="M220 214l-12-9v18z" fill="#f58a1f"/><circle cx="246" cy="212" r="2" fill="#2b2540"/></g>' +
        '<path d="M0 262c60-22 160-20 400-8v46H0z" fill="#f0d795"/>' +
        '<g><ellipse cx="72" cy="274" rx="15" ry="10" fill="#e23d3d"/><path d="M58 268l-8-10M86 268l8-10M60 280l-8 6M84 280l8 6" stroke="#e23d3d" stroke-width="3.5" stroke-linecap="round"/><circle cx="48" cy="255" r="5" fill="#e23d3d"/><circle cx="96" cy="255" r="5" fill="#e23d3d"/><circle cx="67" cy="271" r="1.8" fill="#2b2540"/><circle cx="77" cy="271" r="1.8" fill="#2b2540"/></g>' +
        etoileS(300, 276, 15, '#f27aa8') +
        '<g><circle cx="190" cy="274" r="14" fill="#fff"/><path d="M190 260a14 14 0 0 1 14 14h-14zM190 288a14 14 0 0 1-14-14h14z" fill="#e23d3d"/><circle cx="190" cy="274" r="5" fill="#f0d795"/></g>',
      details: [{ n: 'le phare', x: 331, y: 62, r: 26 }, { n: 'le voilier', x: 146, y: 136, r: 30 }, { n: 'le poisson', x: 234, y: 214, r: 22 }, { n: 'le crabe', x: 72, y: 268, r: 26 }, { n: 'l’étoile de mer', x: 300, y: 276, r: 20 }, { n: 'le palmier', x: 34, y: 108, r: 26 }]
    },
    nuit: {
      nom: 'Le village endormi',
      svg: '<rect width="400" height="300" fill="#1c2a6b"/><rect y="226" width="400" height="74" fill="#16204f"/>' +
        '<circle cx="326" cy="52" r="26" fill="#fff3c4"/><circle cx="314" cy="44" r="24" fill="#1c2a6b"/>' +
        etoileS(40, 40, 7, '#ffe680') + etoileS(120, 78, 5, '#ffe680') + etoileS(210, 34, 8, '#ffe680') + etoileS(262, 96, 5, '#ffe680') + etoileS(372, 118, 6, '#ffe680') + etoileS(180, 104, 4, '#fff') + etoileS(88, 22, 4, '#fff') +
        '<path d="M96 52 150 30" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".8"/>' + etoileS(152, 29, 7, '#fff') +
        '<g><rect x="30" y="170" width="70" height="70" fill="#3b4a9a"/><path d="M22 172l43-36 43 36z" fill="#7a3d6b"/><rect x="42" y="186" width="18" height="18" fill="#ffd92e"/><rect x="72" y="208" width="16" height="32" fill="#232e6b"/></g>' +
        '<g><rect x="190" y="150" width="84" height="90" fill="#4a5ab0"/><path d="M182 152l50-34 50 34z" fill="#93486f"/><rect x="202" y="168" width="18" height="20" fill="#ffd92e"/><rect x="244" y="168" width="18" height="20" fill="#232e6b"/><rect x="202" y="204" width="18" height="20" fill="#232e6b"/><rect x="242" y="206" width="20" height="34" fill="#232e6b"/></g>' +
        '<g><ellipse cx="236" cy="110" rx="13" ry="8" fill="#2b2540"/><circle cx="222" cy="104" r="7" fill="#2b2540"/><path d="M217 99l-1-7 5 4zM225 98l3-6 1 7z" fill="#2b2540"/><path d="M248 110c8-2 10-10 6-14" fill="none" stroke="#2b2540" stroke-width="3.5" stroke-linecap="round"/><circle cx="220" cy="103" r="1.5" fill="#ffd92e"/><circle cx="225" cy="103" r="1.5" fill="#ffd92e"/></g>' +
        '<g><rect x="300" y="186" width="64" height="54" fill="#3b4a9a"/><path d="M292 188l40-28 40 28z" fill="#7a3d6b"/><rect x="322" y="200" width="20" height="18" fill="#ffd92e"/></g>' +
        '<path d="M150 246V150" stroke="#0d1333" stroke-width="5"/><path d="M140 150h20l-4-14h-12z" fill="#ffe680"/><circle cx="150" cy="146" r="22" fill="#ffe680" opacity=".25"/>' +
        '<path d="M0 132c30 0 60 6 96 2" fill="none" stroke="#3a2a22" stroke-width="7" stroke-linecap="round"/>' +
        '<g><ellipse cx="60" cy="110" rx="16" ry="20" fill="#b9814a"/><path d="M46 96l4-12 8 8zM74 96l-4-12-8 8z" fill="#b9814a"/><circle cx="53" cy="104" r="6.5" fill="#fff"/><circle cx="67" cy="104" r="6.5" fill="#fff"/><circle cx="53" cy="104" r="3" fill="#2b2540"/><circle cx="67" cy="104" r="3" fill="#2b2540"/><path d="M60 108l-3 5h6z" fill="#f58a1f"/></g>',
      details: [{ n: 'la lune', x: 322, y: 50, r: 30 }, { n: 'la chouette', x: 60, y: 108, r: 26 }, { n: 'le chat sur le toit', x: 234, y: 104, r: 24 }, { n: 'le réverbère', x: 150, y: 148, r: 24 }, { n: 'l’étoile filante', x: 132, y: 38, r: 28 }, { n: 'la fenêtre allumée', x: 332, y: 209, r: 20 }]
    },
    // 7 ans : premier plan, arrière-plan, ligne d'horizon
    plage: {
      nom: 'La plage',
      svg: '<rect width="400" height="126" fill="#bfe6f5"/><circle cx="300" cy="50" r="20" fill="#ffc21a"/><ellipse cx="110" cy="46" rx="34" ry="11" fill="#fff"/><ellipse cx="90" cy="38" rx="20" ry="11" fill="#fff"/>' +
        '<rect y="125" width="400" height="100" fill="#2f8fd0"/><rect y="125" width="400" height="22" fill="#5aaede"/>' +
        '<path d="M40 126c8-16 30-22 46-12 12-8 26-2 30 12z" fill="#6f9a7a"/>' +
        '<g><path d="M214 124h22l-4 6h-14z" fill="#e2574c"/><path d="M225 124v-22l10 20z" fill="#fff"/></g>' +
        '<g stroke="#8fd0f2" stroke-width="3" stroke-linecap="round" fill="none"><path d="M60 172q8-6 16 0t16 0M250 164q8-6 16 0t16 0M150 196q10-7 20 0t20 0M300 200q10-7 20 0t20 0"/></g>' +
        '<path d="M0 214c80-14 200-12 400 0v86H0z" fill="#f0d795"/>' +
        '<g><path d="M104 296V182" stroke="#8a5a36" stroke-width="6" stroke-linecap="round"/><path d="M30 190c10-56 138-56 148 0z" fill="#e23d3d"/><path d="M67 190c4-40 20-42 37-42s33 2 37 42z" fill="#fff"/></g>' +
        '<g><path d="M250 246h54l-8 44h-38z" fill="#3aa655"/><path d="M250 246c0-22 54-22 54 0" fill="none" stroke="#2b2540" stroke-width="4"/></g>' +
        '<g><ellipse cx="352" cy="270" rx="20" ry="13" fill="#f58a1f"/><path d="M334 262l-10-12M370 262l10-12M336 278l-10 8M368 278l10 8" stroke="#f58a1f" stroke-width="4.5" stroke-linecap="round"/><circle cx="345" cy="266" r="2.2" fill="#2b2540"/><circle cx="359" cy="266" r="2.2" fill="#2b2540"/></g>',
      zones: {
        horizon: { n: 'la ligne d’horizon', y0: 112, y1: 138, marque: '<path d="M0 125h400" stroke="#fff" stroke-width="4" stroke-dasharray="10 8"/>' },
        premier: { n: 'le premier plan', y0: 214, y1: 300, marque: '<rect x="3" y="214" width="394" height="83" fill="none" stroke="#fff" stroke-width="4" stroke-dasharray="10 8"/>' },
        arriere: { n: 'l’arrière-plan', y0: 84, y1: 150, marque: '<rect x="30" y="92" width="218" height="46" rx="8" fill="none" stroke="#fff" stroke-width="4" stroke-dasharray="10 8"/>' },
        ciel: { n: 'le ciel', y0: 0, y1: 108, marque: '<rect x="3" y="3" width="394" height="106" fill="none" stroke="#fff" stroke-width="4" stroke-dasharray="10 8"/>' }
      }
    }
  };

  // ---------- petits tableaux à classer : portrait, paysage, nature morte (120 × 90) ----------
  function cadreT(dedans, fond) { return svg('<rect width="120" height="90" fill="' + fond + '"/>' + dedans + '<rect x="3" y="3" width="114" height="84" fill="none" stroke="#b98a4a" stroke-width="6"/>', '0 0 120 90', 'mini'); }
  X.tableaux = {
    dame: { genre: 'portrait', n: 'une dame au chapeau', svg: cadreT('<path d="M30 90c2-22 14-28 30-28s28 6 30 28z" fill="#8a4fc7"/><ellipse cx="60" cy="42" rx="17" ry="20" fill="#f0c9a0"/><path d="M40 42c-4 16 0 26 6 30V42zM80 42c4 16 0 26-6 30V42z" fill="#6b4226"/><ellipse cx="60" cy="24" rx="30" ry="7" fill="#e23d3d"/><path d="M44 24c0-16 32-16 32 0z" fill="#e23d3d"/><circle cx="54" cy="42" r="2" fill="#2b2540"/><circle cx="66" cy="42" r="2" fill="#2b2540"/><path d="M55 52c3 3 7 3 10 0" fill="none" stroke="#b0443a" stroke-width="2" stroke-linecap="round"/>', '#e9dcc0') },
    garcon: { genre: 'portrait', n: 'un garçon', svg: cadreT('<path d="M28 90c2-20 14-26 32-26s30 6 32 26z" fill="#3aa655"/><ellipse cx="60" cy="42" rx="19" ry="21" fill="#e8b88a"/><path d="M41 38c0-26 38-26 38 0-10-12-28-12-38 0z" fill="#2b2540"/><circle cx="53" cy="44" r="2.2" fill="#2b2540"/><circle cx="67" cy="44" r="2.2" fill="#2b2540"/><path d="M53 54c4 4 10 4 14 0" fill="none" stroke="#8a3a2a" stroke-width="2" stroke-linecap="round"/><circle cx="41" cy="44" r="4" fill="#e8b88a"/><circle cx="79" cy="44" r="4" fill="#e8b88a"/>', '#cfe3ee') },
    lac: { genre: 'paysage', n: 'un lac et des montagnes', svg: cadreT('<path d="M0 60 26 22l20 24 22-34 26 40 26-18v26z" fill="#7d8fb8"/><path d="M60 22l8-10 8 12-8-3z" fill="#fff"/><rect y="58" width="120" height="32" fill="#4aa3d8"/><path d="M0 76c30-8 60-6 120 0v14H0z" fill="#5fb866"/><circle cx="98" cy="18" r="8" fill="#ffd92e"/>', '#cdeefb') },
    champs: { genre: 'paysage', n: 'des champs et un arbre', svg: cadreT('<path d="M0 52c40-12 80-8 120 0v38H0z" fill="#e8c545"/><path d="M0 66c40-10 80-6 120 2v22H0z" fill="#86cf7a"/><path d="M0 60 120 74M30 56l30 34M70 52l-16 38" stroke="#b99a2a" stroke-width="1.5" fill="none"/><rect x="84" y="36" width="5" height="22" fill="#6b4226"/><circle cx="86" cy="30" r="14" fill="#2f8a48"/><ellipse cx="34" cy="20" rx="16" ry="6" fill="#fff"/>', '#bfe6f5') },
    fruits: { genre: 'nature morte', n: 'une coupe de fruits', svg: cadreT('<rect y="58" width="120" height="32" fill="#a86f3e"/><path d="M34 46h52c0 16-10 20-26 20s-26-4-26-20z" fill="#f4f1ea"/><rect x="52" y="64" width="16" height="6" fill="#d8d2c4"/><circle cx="48" cy="40" r="10" fill="#e23d3d"/><circle cx="66" cy="38" r="10" fill="#f58a1f"/><path d="M70 44c10-10 18-4 14 4z" fill="#ffd92e"/><circle cx="57" cy="32" r="8" fill="#8a4fc7"/><path d="M48 30c0-5 3-6 5-6" stroke="#2f8a48" stroke-width="2" fill="none"/>', '#e3d3b0') },
    vase: { genre: 'nature morte', n: 'un vase et un citron', svg: cadreT('<rect y="62" width="120" height="28" fill="#5a76a8"/><path d="M46 68c-10-14-4-26 4-30v-8h16v8c8 4 14 16 4 30z" fill="#e2574c"/><path d="M58 30V14M54 30 44 16M62 30l12-12" stroke="#2f8a48" stroke-width="2.4" fill="none"/><circle cx="58" cy="12" r="6" fill="#ffd92e"/><circle cx="42" cy="14" r="6" fill="#fff"/><circle cx="76" cy="16" r="6" fill="#f27aa8"/><ellipse cx="90" cy="64" rx="12" ry="8" fill="#ffd92e"/>', '#efe6cf') }
  };

  // ---------- la pâte à modeler (4 ans) : chaque modèle est une liste de morceaux ----------
  // forme : rond, ovale, boudin, triangle ; x, y = centre ; l, h = taille ; r = rotation (degrés) ; c = couleur ; genre = nom de l'emplacement
  X.modeles = {
    bonhomme: { n: 'le bonhomme', visage: [200, 86, 1],
      morceaux: [
        { genre: 'jambe', n: 'une jambe', forme: 'boudin', x: 176, y: 238, l: 26, h: 70, r: 0, c: '#2a4fb8' }, { genre: 'jambe', n: 'une jambe', forme: 'boudin', x: 224, y: 238, l: 26, h: 70, r: 0, c: '#2a4fb8' },
        { genre: 'bras', n: 'un bras', forme: 'boudin', x: 138, y: 150, l: 24, h: 66, r: 50, c: '#f0b48a' }, { genre: 'bras', n: 'un bras', forme: 'boudin', x: 262, y: 150, l: 24, h: 66, r: -50, c: '#f0b48a' },
        { genre: 'corps', n: 'le corps', forme: 'ovale', x: 200, y: 166, l: 78, h: 92, r: 0, c: '#e23d3d' },
        { genre: 'tete', n: 'la tête', forme: 'rond', x: 200, y: 86, l: 66, h: 66, r: 0, c: '#f0b48a' },
        { genre: 'chapeau', n: 'le chapeau', forme: 'triangle', x: 200, y: 38, l: 60, h: 44, r: 0, c: '#3aa655' }] },
    chat: { n: 'le chat', visage: [140, 128, 1],
      morceaux: [
        { genre: 'queue', n: 'la queue', forme: 'boudin', x: 292, y: 150, l: 22, h: 84, r: 24, c: '#f39a45' },
        { genre: 'patte', n: 'une patte', forme: 'boudin', x: 176, y: 232, l: 24, h: 50, r: 0, c: '#f39a45' }, { genre: 'patte', n: 'une patte', forme: 'boudin', x: 252, y: 232, l: 24, h: 50, r: 0, c: '#f39a45' },
        { genre: 'corps', n: 'le corps', forme: 'ovale', x: 214, y: 182, l: 128, h: 76, r: 0, c: '#f39a45' },
        { genre: 'oreille', n: 'une oreille', forme: 'triangle', x: 116, y: 86, l: 34, h: 36, r: -14, c: '#d97b28' }, { genre: 'oreille', n: 'une oreille', forme: 'triangle', x: 164, y: 86, l: 34, h: 36, r: 14, c: '#d97b28' },
        { genre: 'tete', n: 'la tête', forme: 'rond', x: 140, y: 128, l: 74, h: 74, r: 0, c: '#f39a45' }] },
    tortue: { n: 'la tortue', visage: [108, 168, 0.8],
      morceaux: [
        { genre: 'patte', n: 'une patte', forme: 'boudin', x: 168, y: 226, l: 30, h: 44, r: 0, c: '#5fb866' }, { genre: 'patte', n: 'une patte', forme: 'boudin', x: 262, y: 226, l: 30, h: 44, r: 0, c: '#5fb866' },
        { genre: 'queue', n: 'la queue', forme: 'triangle', x: 312, y: 196, l: 30, h: 30, r: 96, c: '#5fb866' },
        { genre: 'tete', n: 'la tête', forme: 'rond', x: 108, y: 168, l: 60, h: 60, r: 0, c: '#5fb866' },
        { genre: 'carapace', n: 'la carapace', forme: 'ovale', x: 214, y: 170, l: 160, h: 104, r: 0, c: '#8a5a36' },
        { genre: 'tache', n: 'une tache', forme: 'rond', x: 184, y: 160, l: 36, h: 36, r: 0, c: '#ffd92e' }, { genre: 'tache', n: 'une tache', forme: 'rond', x: 244, y: 160, l: 36, h: 36, r: 0, c: '#ffd92e' }] }
  };
  // le tracé d'un morceau, centré sur 0,0 (sans la rotation)
  X.morceau = function (m, mode) {
    var a = m.l / 2, b = m.h / 2, d, style = mode === 'fantome' ? 'fill="rgba(255,255,255,.35)" stroke="#fff" stroke-width="3" stroke-dasharray="7 6"' : 'fill="' + m.c + '" stroke="rgba(0,0,0,.22)" stroke-width="2.5"';
    if (m.forme === 'rond' || m.forme === 'ovale') d = '<ellipse rx="' + a + '" ry="' + b + '" ' + style + '/>';
    else if (m.forme === 'boudin') d = '<rect x="' + -a + '" y="' + -b + '" width="' + m.l + '" height="' + m.h + '" rx="' + Math.min(a, b) + '" ' + style + '/>';
    else d = '<path d="M0 ' + -b + 'L' + a + ' ' + b + 'L' + -a + ' ' + b + 'z" stroke-linejoin="round" ' + style + '/>';
    if (mode !== 'fantome') d += '<ellipse cx="' + (-a * 0.3) + '" cy="' + (-b * 0.4) + '" rx="' + a * 0.3 + '" ry="' + b * 0.18 + '" fill="#fff" opacity=".3"/>';
    return d;
  };
  X.visage = function (v) { return '<g transform="translate(' + v[0] + ' ' + v[1] + ') scale(' + v[2] + ')"><circle cx="-12" cy="-6" r="5" fill="#2b2540"/><circle cx="12" cy="-6" r="5" fill="#2b2540"/><circle cx="-10" cy="-8" r="1.6" fill="#fff"/><circle cx="14" cy="-8" r="1.6" fill="#fff"/><path d="M-12 10c6 8 18 8 24 0" fill="none" stroke="#2b2540" stroke-width="3.5" stroke-linecap="round"/></g>'; };
  X.table = '<rect width="400" height="300" fill="#f3e3c2"/><rect y="262" width="400" height="38" fill="#c79a62"/><rect y="262" width="400" height="5" fill="#a87c48"/>';

  // ---------- perspective : un chemin qui s'en va vers l'horizon ----------
  X.chemin = '<rect width="400" height="112" fill="#bfe6f5"/><circle cx="76" cy="44" r="18" fill="#ffc21a"/><ellipse cx="290" cy="38" rx="34" ry="11" fill="#fff"/>' +
    '<path d="M0 112c60-26 120-20 170-4 60-22 150-18 230 4z" fill="#9bb7c9"/><rect y="110" width="400" height="190" fill="#86cf7a"/><path d="M0 200c120-20 280-20 400 0v100H0z" fill="#6fbf6c"/>' +
    '<path d="M196 110h8L330 300H70z" fill="#e8c77a"/><path d="M200 110v6M200 130v12M200 162v22M200 212v34M200 270v30" stroke="#fff7e3" stroke-width="3" opacity=".8"/>';
  X.arbre = function (c) { return svg('<rect x="42" y="78" width="16" height="42" fill="#7a4b2c"/><circle cx="50" cy="46" r="38" fill="' + (c || '#2f8a48') + '"/><circle cx="24" cy="66" r="20" fill="' + (c || '#2f8a48') + '"/><circle cx="76" cy="66" r="20" fill="' + (c || '#2f8a48') + '"/><circle cx="38" cy="34" r="12" fill="#fff" opacity=".18"/>', '0 0 100 120'); };
  X.mouton = svg('<path d="M30 62v22M44 64v20M62 64v20M74 62v22" stroke="#2b2540" stroke-width="6" stroke-linecap="round"/><ellipse cx="52" cy="46" rx="34" ry="24" fill="#fff"/><g fill="#fff"><circle cx="26" cy="36" r="12"/><circle cx="44" cy="26" r="13"/><circle cx="64" cy="26" r="13"/><circle cx="80" cy="38" r="12"/><circle cx="78" cy="56" r="12"/><circle cx="28" cy="58" r="12"/></g><ellipse cx="18" cy="42" rx="12" ry="14" fill="#2b2540"/><circle cx="14" cy="38" r="2.4" fill="#fff"/>', '0 0 100 90');

  // ---------- nature morte : la table et les objets ----------
  X.tableNM = '<rect width="400" height="300" fill="#e9dcc0"/><path d="M0 0h400v70c-100 20-300 20-400 0z" fill="#b0443a" opacity=".85"/><rect y="196" width="400" height="104" fill="#a86f3e"/><rect y="196" width="400" height="8" fill="#c78a52"/><path d="M0 240h400M0 276h400" stroke="#8f5c30" stroke-width="2" opacity=".5"/>';
  X.objets = {
    cruche: { n: 'la cruche', l: 92, h: 146, svg: svg('<path d="M28 20h44l-6 26c22 18 26 70 6 96H28C8 116 12 64 34 46z" fill="#3d6fb5"/><path d="M72 62c26-6 28 40 6 46" fill="none" stroke="#3d6fb5" stroke-width="9"/><ellipse cx="50" cy="20" rx="22" ry="6" fill="#274a80"/><path d="M30 70c-8 16-8 44 2 60" fill="none" stroke="#fff" stroke-width="5" opacity=".35" stroke-linecap="round"/>', '0 0 110 148') },
    bol: { n: 'le bol', l: 112, h: 63, svg: svg('<path d="M4 8h112c0 40-22 54-56 54S4 48 4 8z" fill="#f4f1ea"/><ellipse cx="60" cy="8" rx="56" ry="7" fill="#d8d2c4"/><path d="M16 20c4 20 14 30 30 34" fill="none" stroke="#e2574c" stroke-width="4" stroke-linecap="round"/><rect x="42" y="60" width="36" height="6" rx="2" fill="#d8d2c4"/>', '0 0 120 68') },
    pomme: { n: 'la pomme', l: 54, h: 56, svg: svg('<path d="M50 30c-18-14-44-2-40 28 4 26 24 38 40 28 16 10 36-2 40-28 4-30-22-42-40-28z" fill="#e23d3d"/><path d="M50 30c0-10 4-18 10-22" fill="none" stroke="#6b4226" stroke-width="5" stroke-linecap="round"/><path d="M58 16c8-10 22-8 24-4-6 8-16 10-24 4z" fill="#3aa655"/><ellipse cx="28" cy="48" rx="7" ry="12" fill="#fff" opacity=".3"/>', '0 0 100 104') },
    poire: { n: 'la poire', l: 52, h: 73, svg: svg('<path d="M50 20c-14 0-16 18-20 34C22 66 12 78 14 98c2 24 20 34 36 34s34-10 36-34c2-20-8-32-16-44-4-16-6-34-20-34z" fill="#c9cf3c"/><path d="M50 20c0-8 2-12 8-16" fill="none" stroke="#6b4226" stroke-width="5" stroke-linecap="round"/><ellipse cx="34" cy="92" rx="8" ry="16" fill="#fff" opacity=".3"/>', '0 0 100 136') }
  };

  // ---------- le portrait : une tête, et les morceaux du visage ----------
  // La tête va de y = 46 (haut du crâne) à y = 254 (menton). Les yeux sont à mi-hauteur (150) ; le bas du nez à mi-chemin
  // entre les yeux et le menton (202) ; la bouche un peu plus bas ; les oreilles entre la ligne des yeux et celle du nez.
  X.tete = '<rect width="400" height="300" fill="#e3eef2"/><path d="M150 262h100v38H150z" fill="#eebf94"/><path d="M90 300c8-26 50-30 110-30s102 4 110 30z" fill="#3d6fb5"/>' +
    '<ellipse cx="200" cy="150" rx="78" ry="104" fill="#f3cba4" stroke="#c99b72" stroke-width="2.5"/>';
  X.reperes = '<g class="reperes" font-size="11" font-weight="700" fill="#2a4fb8"><path d="M96 46h208M96 254h208" stroke="#2a4fb8" stroke-width="1.5" stroke-dasharray="3 5"/><path d="M96 150h208" stroke="#e23d3d" stroke-width="2.5" stroke-dasharray="8 6"/><path d="M96 202h208" stroke="#2a4fb8" stroke-width="2.5" stroke-dasharray="8 6"/>' +
    '<text x="308" y="50">haut de la tête</text><text x="308" y="154" fill="#e23d3d">la moitié : les yeux</text><text x="308" y="206">le bas du nez</text><text x="308" y="258">le menton</text></g>';
  X.visageP = {
    oeil: { n: 'un œil', l: 36, h: 22, svg: svg('<path d="M2 16C14 2 46 2 58 16 46 30 14 30 2 16z" fill="#fff" stroke="#2b2540" stroke-width="2.5"/><circle cx="30" cy="16" r="9" fill="#6b8f3a"/><circle cx="30" cy="16" r="4" fill="#2b2540"/><circle cx="33" cy="13" r="2" fill="#fff"/><path d="M4 8C16-2 44-2 56 8" fill="none" stroke="#6b4226" stroke-width="3" stroke-linecap="round"/>', '0 -4 60 36') },
    nez: { n: 'le nez', l: 30, h: 44, svg: svg('<path d="M24 2c-2 20-8 30-16 40 4 8 12 6 16 4 4 2 12 4 16-4-6-8-10-18-10-32" fill="none" stroke="#b9814a" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/>', '0 0 48 56') },
    bouche: { n: 'la bouche', l: 50, h: 22, svg: svg('<path d="M4 10c14-8 22-2 26 0 4-2 12-8 26 0-8 14-44 14-52 0z" fill="#d8544a"/><path d="M4 10c18 6 34 6 52 0" fill="none" stroke="#8a2e28" stroke-width="2.5" stroke-linecap="round"/>', '0 0 60 26') },
    oreille: { n: 'une oreille', l: 22, h: 46, svg: svg('<ellipse cx="14" cy="26" rx="12" ry="24" fill="#f3cba4" stroke="#c99b72" stroke-width="2.5"/><path d="M14 12c6 4 6 20 0 28" fill="none" stroke="#c99b72" stroke-width="2.5" stroke-linecap="round"/>', '0 0 28 52') },
    cheveux: { n: 'les cheveux', l: 176, h: 96, svg: svg('<path d="M6 98C-4 34 38 2 92 2s96 32 86 96c-4-16-10-26-18-32-12 6-22 0-30-8-10 10-24 10-34 0-10 10-24 8-34 0-6 8-18 12-28 6-10 8-18 18-24 34z" fill="#6b4226"/><path d="M40 30c14-12 36-16 52-16" fill="none" stroke="#8a5a36" stroke-width="5" stroke-linecap="round"/>', '0 0 184 106') }
  };

  // ---------- ombre et lumière : une boule éclairée ----------
  // dx, dy : direction de la lampe vue depuis la boule (entre −1 et 1)
  var nB = 0;
  X.boule = function (dx, dy, o) {
    o = o || {}; var id = 'gB' + (++nB), cx = o.cx == null ? 200 : o.cx, cy = o.cy == null ? 168 : o.cy, r = o.r || 58, s = '';
    s += '<defs><radialGradient id="' + id + '" cx="' + (50 + dx * 34).toFixed(1) + '%" cy="' + (50 + dy * 34).toFixed(1) + '%" r="78%"><stop offset="0" stop-color="#ffe9a8"/><stop offset=".3" stop-color="#f5a03c"/><stop offset=".72" stop-color="#b8541c"/><stop offset="1" stop-color="#5c2410"/></radialGradient></defs>';
    if (o.ombre !== false) s += '<ellipse class="portee" cx="' + (cx - dx * r * 1.25).toFixed(1) + '" cy="' + (cy + r * 0.94).toFixed(1) + '" rx="' + (r * (0.95 + Math.abs(dx) * 0.5)).toFixed(1) + '" ry="' + (r * 0.2).toFixed(1) + '" fill="#2b2540" opacity=".32"/>';
    return s + '<circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="url(#' + id + ')"/>';
  };
  X.lampe = '<g class="lampeD"><circle r="26" fill="#ffe680" opacity=".45"/><circle r="15" fill="#ffd92e" stroke="#f58a1f" stroke-width="3"/><g stroke="#f58a1f" stroke-width="3.5" stroke-linecap="round"><path d="M0-22v-8M0 22v8M-22 0h-8M22 0h8M-16-16l-6-6M16 16l6 6M16-16l6-6M-16 16l-6 6"/></g></g>';
  X.fondLumiere = '<rect width="400" height="300" fill="#3a3f66"/><rect y="214" width="400" height="86" fill="#8f7a66"/><rect y="214" width="400" height="5" fill="#a8927c"/>';

  // ---------- le papillon (4 ans : symétrie) ----------
  // quatre zones sur l'aile gauche ; l'aile droite est son reflet (x → 400 − x)
  X.papillon = {
    zones: [
      { n: 'le haut de l’aile', d: 'M190 140C150 60 60 40 40 90c-14 36 30 70 150 60z' },
      { n: 'le bas de l’aile', d: 'M190 160C120 160 60 190 76 232c14 36 90 20 114-62z' },
      { n: 'le rond du haut', d: 'M79 92a26 26 0 1 0 52 0a26 26 0 1 0-52 0z' },
      { n: 'le rond du bas', d: 'M96 204a25 25 0 1 0 50 0a25 25 0 1 0-50 0z' }],
    corps: '<ellipse cx="200" cy="150" rx="11" ry="62" fill="#2b2540"/><circle cx="200" cy="80" r="14" fill="#2b2540"/><path d="M194 70c-6-20-16-28-26-30M206 70c6-20 16-28 26-30" fill="none" stroke="#2b2540" stroke-width="3.5" stroke-linecap="round"/><circle cx="168" cy="40" r="4" fill="#2b2540"/><circle cx="232" cy="40" r="4" fill="#2b2540"/>',
    axe: '<path d="M200 8v284" stroke="#2b2540" stroke-width="2" stroke-dasharray="6 7" opacity=".45"/>'
  };

  window.ARTISTES_DESSINS = X;
})();
