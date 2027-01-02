// Le cirque des mots : tous les dessins (SVG écrits à la main). Chaque image tient dans un carré de 100 sur 100,
// contours à l'encre, aplats francs. Rien n'est chargé d'ailleurs.
(function () {
  'use strict';
  var E = '#2b2140';

  function etoile(cx, cy, r1, r2, n, tourne) {
    var p = [], i, a, r;
    for (i = 0; i < n * 2; i++) {
      a = Math.PI * i / n - Math.PI / 2 + (tourne || 0); r = i % 2 ? r2 : r1;
      p.push((cx + r * Math.cos(a)).toFixed(1) + ' ' + (cy + r * Math.sin(a)).toFixed(1));
    }
    return 'M' + p.join('L') + 'Z';
  }
  function yeux(x1, x2, y, r) {
    r = r || 3.2;
    return '<circle class="n" cx="' + x1 + '" cy="' + y + '" r="' + r + '" fill="' + E + '"/><circle class="n" cx="' + x2 + '" cy="' + y + '" r="' + r + '" fill="' + E + '"/>' +
      '<circle class="n" cx="' + (x1 + 1) + '" cy="' + (y - 1.2) + '" r="' + (r / 3) + '" fill="#fff"/><circle class="n" cx="' + (x2 + 1) + '" cy="' + (y - 1.2) + '" r="' + (r / 3) + '" fill="#fff"/>';
  }
  function ronds(liste, couleur) {
    var contour = '', dedans = '';
    liste.forEach(function (c) {
      contour += '<circle cx="' + c[0] + '" cy="' + c[1] + '" r="' + c[2] + '" fill="' + couleur + '"/>';
      dedans += '<circle class="n" cx="' + c[0] + '" cy="' + c[1] + '" r="' + (c[2] - 1.2) + '" fill="' + couleur + '"/>';
    });
    return contour + dedans;
  }

  var LION = '<path d="' + etoile(50, 50, 42, 33, 13) + '" fill="#c8742a"/><circle cx="27" cy="27" r="9" fill="#f3b33d"/><circle cx="73" cy="27" r="9" fill="#f3b33d"/>' +
    '<circle cx="50" cy="52" r="25" fill="#f7c552"/>' + yeux(41, 59, 47) + '<path d="M44 56h12l-6 7z" fill="#7a3b1d"/><path class="t" d="M50 63q0 7-8 6M50 63q0 7 8 6"/>' +
    '<path class="t" d="M32 58l-9-2M32 62l-9 3M68 58l9-2M68 62l9 3"/>';
  function echelle(x) {
    return '<rect x="' + x + '" y="22" width="7" height="72" rx="3" fill="#d99a4e"/><rect x="' + (x + 29) + '" y="22" width="7" height="72" rx="3" fill="#d99a4e"/>' +
      [32, 48, 64, 80].map(function (y) { return '<rect x="' + (x + 6) + '" y="' + y + '" width="24" height="6" rx="2" fill="#f0b867"/>'; }).join('');
  }
  var BALLE = function (x, y) { return '<circle cx="' + x + '" cy="' + y + '" r="11" fill="#e23d4f"/><path class="n" d="' + etoile(x, y, 6, 2.6, 5) + '" fill="#ffc93c"/>'; };
  function clown(content) {
    return '<circle cx="19" cy="50" r="13" fill="#ff8a3c"/><circle cx="81" cy="50" r="13" fill="#ff8a3c"/><path d="M36 26L50 4l14 22z" fill="#3aa7e8"/><circle cx="50" cy="6" r="5" fill="#ffc93c"/>' +
      '<circle cx="50" cy="56" r="30" fill="#ffe3c4"/>' + (content ? '<path class="t" d="M34 46q5-7 10 0M56 46q5-7 10 0"/>' : yeux(39, 61, 46, 3.4) + '<path class="t" d="M33 40l10-3M67 40l-10-3"/>') +
      '<circle cx="50" cy="58" r="8" fill="#e23d4f"/>' +
      (content ? '<path d="M33 66q17 20 34 0z" fill="#fff"/>' : '<path class="t" d="M36 78q14-12 28 0"/><path d="M66 52q5 8 0 11q-5-3 0-11z" fill="#6cc4ff"/>');
  }
  function paysage(jour) {
    return '<rect x="8" y="10" width="84" height="80" rx="12" fill="' + (jour ? '#8fd3ff' : '#27305f') + '"/>' +
      (jour ? '<path d="' + etoile(66, 36, 19, 12, 10) + '" fill="#ffc93c"/><circle cx="66" cy="36" r="10" fill="#ffe27a"/><path d="M18 40q8-9 16 0q8-2 6 7H16q-4-5 2-7z" fill="#fff"/>'
        : '<path d="M72 20c-14 2-22 14-19 26s16 18 28 12c-10-3-16-11-15-21c1-7 3-12 6-17z" fill="#ffe27a"/>' +
          [[24, 26, 5], [38, 46, 3.5], [20, 52, 3], [46, 22, 3]].map(function (s) { return '<path class="n" d="' + etoile(s[0], s[1], s[2], s[2] / 2.4, 5) + '" fill="#fff"/>'; }).join('')) +
      '<path d="M8 78q22-22 42-6q20-14 42 2v4a12 12 0 0 1-12 12H20a12 12 0 0 1-12-12z" fill="' + (jour ? '#5cb85c' : '#2f6b4f') + '"/>';
  }
  function verre(plein) {
    return '<path d="M28 14h44l-7 74H35z" fill="#eef8ff"/>' + (plein ? '<path d="M29.6 30h40.8L65 88H35z" fill="#ff9d3c"/><circle class="n" cx="42" cy="46" r="3" fill="#ffd9a0"/><circle class="n" cx="56" cy="62" r="2.4" fill="#ffd9a0"/><path class="t" d="M58 30L70 6"/>' : '<path class="t b" d="M38 26l3 44"/>');
  }
  function malleSimple(ouverte) {
    return (ouverte ? '<rect class="n" x="16" y="40" width="68" height="10" fill="' + E + '"/><path d="M16 44q-14-12-6-30l56-8q14 6 18 38z" fill="#b92d3f"/>' +
        '<path class="n" d="' + etoile(40, 26, 7, 3, 5) + '" fill="#ffc93c"/><path class="n" d="' + etoile(62, 22, 5, 2.2, 5) + '" fill="#ffc93c"/>'
      : '<path d="M16 46q0-20 18-20h32q18 0 18 20z" fill="#b92d3f"/>') +
      '<rect x="16" y="46" width="68" height="40" rx="5" fill="#e23d4f"/><path class="t" d="M30 46v40M70 46v40"/>' +
      (ouverte ? '' : '<rect x="43" y="40" width="14" height="15" rx="3" fill="#ffc93c"/>');
  }
  function bande(x1, x2) {
    var s = '<rect x="' + x1 + '" y="40" width="' + (x2 - x1) + '" height="20" rx="5" fill="#fff"/>', x;
    for (x = x1 + 7; x < x2 - 6; x += 14) s += '<rect class="n" x="' + x + '" y="41.5" width="7" height="17" fill="#e23d4f"/>';
    return s + '<path class="t" d="M' + x1 + ' 44l-6-3M' + x1 + ' 50h-7M' + x1 + ' 56l-6 3M' + x2 + ' 44l6-3M' + x2 + ' 50h7M' + x2 + ' 56l6 3"/>';
  }

  var I = {
    'chat': '<path d="M28 42L23 14l20 14q7-3 14 0l20-14-5 28q9 12 2 26q5 18-8 22H34q-13-4-8-22q-7-14 2-26z" fill="#f4a442"/><path class="n" d="M38 90q-4-14 12-16q16 2 12 16z" fill="#ffe3c4"/>' +
      yeux(40, 60, 49, 3.6) + '<path d="M46 57h8l-4 5z" fill="#ff7b8a"/><path class="t" d="M50 62q0 6-6 6M50 62q0 6 6 6M31 57l-14-3M31 62l-14 4M69 57l14-3M69 62l14 4"/>',
    'lapin': '<ellipse cx="39" cy="27" rx="8" ry="22" fill="#fff" transform="rotate(-9 39 27)"/><ellipse cx="61" cy="27" rx="8" ry="22" fill="#fff" transform="rotate(9 61 27)"/>' +
      '<ellipse class="n" cx="39" cy="28" rx="3.5" ry="14" fill="#ffb3c0" transform="rotate(-9 39 27)"/><ellipse class="n" cx="61" cy="28" rx="3.5" ry="14" fill="#ffb3c0" transform="rotate(9 61 27)"/>' +
      '<ellipse cx="50" cy="78" rx="22" ry="16" fill="#fff"/><circle cx="50" cy="54" r="20" fill="#fff"/>' + yeux(42, 58, 51) +
      '<path d="M47 58h6l-3 4z" fill="#ff7b8a"/><path class="t" d="M50 62v3M50 65q-4 4-8 0M50 65q4 4 8 0"/>',
    'poisson': '<path d="M68 50l24-19-4 19 4 19z" fill="#ff7a2e"/><path d="M38 31q10-16 22 0z" fill="#ff7a2e"/><ellipse cx="44" cy="50" rx="34" ry="22" fill="#ff9d3c"/>' +
      '<path class="t" d="M50 31q9 19 0 38M63 36q6 14 0 28"/><circle cx="27" cy="45" r="6" fill="#fff"/><circle class="n" cx="26" cy="45" r="2.6" fill="' + E + '"/><path class="t" d="M14 56q5 3 9 0"/>',
    'lion': LION,
    'souris': '<path class="t" d="M70 80q20 4 18-16"/><circle cx="27" cy="34" r="16" fill="#b9b4c4"/><circle cx="73" cy="34" r="16" fill="#b9b4c4"/><circle class="n" cx="27" cy="34" r="8.5" fill="#ffb3c0"/><circle class="n" cx="73" cy="34" r="8.5" fill="#ffb3c0"/>' +
      '<path d="M50 30C29 30 21 51 27 67c4 13 14 22 23 22s19-9 23-22c6-16-2-37-23-37z" fill="#cfcbd8"/>' + yeux(41, 59, 54) +
      '<circle cx="50" cy="70" r="4.5" fill="#ff7b8a"/><path class="t" d="M41 69l-15-3M41 73l-15 4M59 69l15-3M59 73l15 4"/>',
    'poule': '<path d="M40 24q3-12 9-3q5-10 9 0q8-5 6 8z" fill="#e23d4f"/><path d="M30 60C22 40 34 22 50 24c12 1 18 12 16 24c14-2 24 8 20 22c-4 14-26 18-40 16c-10-1-14-12-16-26z" fill="#fff"/>' +
      '<path d="M33 40l-15 5 15 5z" fill="#ffb02e"/><path d="M34 51q-4 10 4 10q4-5 0-10z" fill="#e23d4f"/><circle class="n" cx="44" cy="38" r="3.2" fill="' + E + '"/>' +
      '<path class="t" d="M52 86v8m-6 1h12M66 85v9m-6 1h12M56 60q10 6 18-4"/>',
    'girafe': '<path d="M42 96l3-52h16l5 52z" fill="#f7c552"/><circle class="n" cx="52" cy="60" r="4" fill="#b36a2a"/><circle class="n" cx="58" cy="76" r="4.5" fill="#b36a2a"/><circle class="n" cx="50" cy="88" r="3.5" fill="#b36a2a"/>' +
      '<path class="t" d="M44 16V6M60 16V6"/><circle cx="44" cy="6" r="3.5" fill="#b36a2a"/><circle cx="60" cy="6" r="3.5" fill="#b36a2a"/>' +
      '<path d="M32 22l-12-4 8 12zM72 22l12-4-8 12z" fill="#f7c552"/><path d="M52 12c-12 0-20 8-20 20c0 14 8 24 20 24s20-10 20-24c0-12-8-20-20-20z" fill="#f7c552"/>' +
      '<ellipse cx="52" cy="46" rx="13" ry="9" fill="#ffe8a8"/>' + yeux(43, 61, 30) + '<circle class="n" cx="47" cy="46" r="1.8" fill="' + E + '"/><circle class="n" cx="57" cy="46" r="1.8" fill="' + E + '"/>',
    'tortue': '<path d="M86 70l10 4-10 4z" fill="#9bd16a"/><rect x="34" y="66" width="12" height="18" rx="5" fill="#9bd16a"/><rect x="68" y="66" width="12" height="18" rx="5" fill="#9bd16a"/>' +
      '<ellipse cx="20" cy="60" rx="13" ry="11" fill="#9bd16a"/><path d="M28 72a31 30 0 0 1 62 0z" fill="#3f9d57"/><path class="t" d="M59 42v30M44 48l7 24M74 48l-7 24"/>' +
      '<circle class="n" cx="16" cy="57" r="2.6" fill="' + E + '"/><path class="t" d="M11 64q4 3 8 0"/>',
    'hibou': '<path d="M26 34l-2-22 18 12zM74 34l2-22-18 12z" fill="#7d5033"/><ellipse cx="50" cy="56" rx="29" ry="33" fill="#a06a43"/><ellipse class="n" cx="50" cy="68" rx="16" ry="17" fill="#ecd0a8"/>' +
      '<path class="t" d="M44 66l6 4 6-4M44 76l6 4 6-4"/><circle cx="38" cy="44" r="12" fill="#fff"/><circle cx="62" cy="44" r="12" fill="#fff"/>' + yeux(38, 62, 44, 5) +
      '<path d="M45 53h10l-5 9z" fill="#ffb02e"/><path class="t" d="M40 88v6M60 88v6"/>',
    'mouton': '<rect x="33" y="72" width="8" height="20" rx="3" fill="#3a3350"/><rect x="59" y="72" width="8" height="20" rx="3" fill="#3a3350"/>' +
      ronds([[30, 52, 15], [44, 38, 15], [62, 40, 15], [74, 54, 14], [64, 68, 15], [42, 68, 15], [52, 54, 16]], '#fff') +
      '<ellipse cx="14" cy="42" rx="7" ry="4" fill="#3a3350" transform="rotate(-25 14 42)"/><ellipse cx="42" cy="38" rx="7" ry="4" fill="#3a3350" transform="rotate(25 42 38)"/>' +
      '<ellipse cx="28" cy="50" rx="13" ry="15" fill="#3a3350"/><circle class="n" cx="23" cy="47" r="2.6" fill="#fff"/><circle class="n" cx="33" cy="47" r="2.6" fill="#fff"/><path class="t b" d="M24 57q4 3 8 0"/>',
    'pomme': '<path d="M50 34C38 22 16 30 18 54c2 22 18 36 32 30c14 6 30-8 32-30c2-24-20-32-32-20z" fill="#e23d4f"/><path class="t" d="M50 34q0-12 6-18"/><path d="M56 22q14-12 24-2q-12 10-24 2z" fill="#5cb85c"/><path class="t b" d="M28 52q1-10 9-13"/>',
    'banane': '<path d="M16 28c4 38 40 62 72 42c3-2 1-8-3-7C62 70 38 54 29 26c-2-6-13-4-13 2z" fill="#ffd23f"/><path d="M16 28l3-8 9 3 1 5z" fill="#8a5a3c"/><path class="t" d="M24 40q16 30 50 30"/>',
    'fraise': '<path d="M50 92C30 82 15 58 21 41c6-15 52-15 58 0c6 17-9 41-29 51z" fill="#e8344a"/><path d="M28 36l13-13 9 8 9-8 13 13-22 7z" fill="#5cb85c"/>' +
      [[36, 52], [50, 48], [64, 52], [42, 64], [58, 64], [50, 76]].map(function (p) { return '<ellipse class="n" cx="' + p[0] + '" cy="' + p[1] + '" rx="1.8" ry="2.6" fill="#ffe27a"/>'; }).join(''),
    'poire': '<path d="M50 20c-9 0-10 12-12 22c-14 10-18 28-8 40s30 12 40 0s6-30-8-40c-2-10-3-22-12-22z" fill="#c9da44"/><path class="t" d="M50 20q0-8 5-12"/><path d="M54 14q12-8 20 2q-10 8-20-2z" fill="#5cb85c"/><path class="t b" d="M33 62q0-9 6-13"/>',
    'citron': '<path d="M8 54q4-9 13-12c14-20 44-22 60-2q8 4 11 12q-4 8-11 12c-15 18-46 18-60 0q-9-3-13-10z" fill="#ffe14a"/><path d="M48 26q6-16 22-12q-4 14-22 12z" fill="#5cb85c"/><path class="t b" d="M28 48q6-9 16-11"/>',
    'cerise': '<path class="t" d="M34 60q4-30 26-44M66 64q0-28-6-48"/><path d="M60 16q14-10 26 0q-12 12-26 0z" fill="#5cb85c"/><circle cx="33" cy="72" r="16" fill="#e23d4f"/><circle cx="68" cy="76" r="16" fill="#e23d4f"/><path class="t b" d="M24 68q2-6 8-7M59 72q2-6 8-7"/>',
    'raisin': '<path class="t" d="M50 26V10"/><path d="M52 16q14-12 28-2q-12 14-28 2z" fill="#5cb85c"/>' +
      ronds([[32, 36, 11], [50, 34, 11], [68, 36, 11], [41, 52, 11], [59, 52, 11], [50, 68, 11], [50, 84, 9]], '#8e5bd0') + '<path class="t b" d="M27 33q2-4 6-5M45 31q2-4 6-5M54 65q-3-1-6 2"/>',
    'prune': '<path class="t" d="M52 28q0-12 8-18"/><path d="M58 18q14-8 24 4q-14 8-24-4z" fill="#5cb85c"/><ellipse cx="50" cy="58" rx="26" ry="31" fill="#6f4bb5" transform="rotate(12 50 58)"/><path class="t" d="M54 30q-10 26 0 56"/><path class="t b" d="M32 50q2-9 8-12"/>',
    'chapeau': '<ellipse cx="50" cy="72" rx="44" ry="11" fill="#3b7dd8"/><path d="M25 70c-3-30 4-46 25-46s28 16 25 46q-25 9-50 0z" fill="#3b7dd8"/><path d="M24.500 58q25.500 9 51 0l-.5 12q-25 9-50 0z" fill="#ffc93c"/>',
    'chaussette': '<path d="M38 22h26v34c0 6 22 10 22 22c0 10-10 12-18 12H48c-12 0-14-10-12-20z" fill="#ff8a3c"/><rect x="35" y="10" width="32" height="14" rx="4" fill="#fff"/>' +
      '<path class="t b" d="M40 36h22M39 48h23"/><path class="t" d="M70 67q-8 6-4 22"/>',
    'pantalon': '<path d="M26 12h48l7 78H58l-8-46-8 46H19z" fill="#3b7dd8"/><path class="t" d="M26 24h48M50 24v20M32 30q4 6 10 4M68 30q-4 6-10 4"/><rect class="n" x="46" y="14" width="8" height="8" rx="2" fill="#ffc93c"/>',
    'robe': '<path d="M37 10h9q4 8 8 0h9l4 26 20 50q-37 10-74 0l20-50z" fill="#e85aa0"/><path class="t" d="M33 36h34"/><circle class="n" cx="38" cy="62" r="3.5" fill="#fff"/><circle class="n" cx="56" cy="54" r="3.5" fill="#fff"/><circle class="n" cx="64" cy="74" r="3.5" fill="#fff"/><circle class="n" cx="46" cy="78" r="3.5" fill="#fff"/>',
    'manteau': '<path d="M34 12h32l24 24-9 12-9-6 2 50H26l2-50-9 6-9-12z" fill="#a8683a"/><path d="M34 12l16 18 16-18-6 26-10-8-10 8z" fill="#d99a4e"/><path class="t" d="M50 30v62"/>' +
      '<circle class="n" cx="57" cy="50" r="3.4" fill="#ffc93c"/><circle class="n" cx="57" cy="64" r="3.4" fill="#ffc93c"/><circle class="n" cx="57" cy="78" r="3.4" fill="#ffc93c"/>',
    'botte': '<path d="M34 16h28v46c14 2 26 8 26 20v4H34z" fill="#e23d4f"/><rect x="30" y="84" width="60" height="8" rx="3" fill="' + E + '"/><rect x="31" y="8" width="34" height="14" rx="4" fill="#ffc93c"/><path class="t b" d="M42 34v20"/>',
    'jupe': '<path d="M30 20h40l18 62q-38 12-76 0z" fill="#8e5bd0"/><rect x="27" y="11" width="46" height="13" rx="4" fill="#ffc93c"/><path class="t" d="M41 28l-9 56M59 28l9 56M50 28v60"/>',
    'gant': '<path d="M32 78V52c-8-2-16-12-12-18s12 0 14 4V24c0-14 32-18 38-2c4 10 2 26-2 34v22z" fill="#3dbb7d"/><rect x="28" y="74" width="46" height="16" rx="5" fill="#bff0d8"/><path class="t" d="M46 22v16M58 20v18"/>',
    'pull': '<path d="M36 16q14 10 28 0l26 16-8 20-10-6v42H28V46l-10 6-8-20z" fill="#3dbb7d"/><path class="t b" d="M28 58h44M28 70h44"/><path class="t" d="M36 16q14 12 28 0"/>',
    'ballon': '<circle cx="50" cy="50" r="38" fill="#ffc93c"/><path class="n" d="M50 12c-14 10-18 26-18 38s4 28 18 38c-22-2-36-18-36-38s14-36 36-38z" fill="#e23d4f"/>' +
      '<path class="n" d="M50 12c14 10 18 26 18 38s-4 28-18 38c22-2 36-18 36-38s-14-36-36-38z" fill="#3aa7e8"/><circle class="t" cx="50" cy="50" r="38"/><path class="t" d="M50 12c-24 18-24 58 0 76M50 12c24 18 24 58 0 76"/>',
    'lune': '<path d="M64 10C36 12 18 36 23 60s32 36 55 24C56 80 43 62 46 42c2-13 9-25 18-32z" fill="#ffd95a"/><path d="' + etoile(74, 30, 9, 4, 5) + '" fill="#fff"/>',
    'étoile': '<path d="' + etoile(50, 53, 44, 19, 5) + '" fill="#ffc93c"/><path class="t b" d="M38 46l6-12"/>',
    'bateau': '<path class="t" d="M50 64V10"/><path d="M55 14l28 42H55z" fill="#fff"/><path d="M45 24L22 56h23z" fill="#9fd3ff"/><path d="M10 64h80L78 86H22z" fill="#e23d4f"/><path class="t" d="M4 94q8-6 16 0t16 0t16 0t16 0t16 0t12 0" stroke="#3aa7e8"/>',
    'gâteau': '<path class="t" d="M10 88h80"/><rect x="18" y="50" width="64" height="38" rx="6" fill="#f6c9a0"/><path d="M18 62V56q0-10 10-10h44q10 0 10 10v6q-8 9-16 0q-8 9-16 0q-8 9-16 0q-8 9-16 0z" fill="#ff8fb0"/>' +
      '<rect x="46" y="26" width="8" height="20" rx="2" fill="#3aa7e8"/><path d="M50 8q8 9 0 16q-8-7 0-16z" fill="#ffc93c"/>',
    'trompette': '<ellipse class="t" cx="40" cy="62" rx="20" ry="9"/><rect x="5" y="43" width="9" height="14" rx="3" fill="#ffc93c"/><rect x="12" y="46" width="54" height="8" fill="#ffc93c"/><path d="M62 42l30-18v52L62 58z" fill="#ffc93c"/>' +
      '<rect x="26" y="32" width="7" height="16" rx="2" fill="#fff"/><rect x="37" y="32" width="7" height="16" rx="2" fill="#fff"/><rect x="48" y="32" width="7" height="16" rx="2" fill="#fff"/>',
    'tambour': '<path class="t" d="M34 30L14 8M66 30L86 8"/><circle cx="13" cy="7" r="4.5" fill="#f6c9a0"/><circle cx="87" cy="7" r="4.5" fill="#f6c9a0"/><path d="M16 40v34a34 11 0 0 0 68 0V40z" fill="#e23d4f"/>' +
      '<path class="t" d="M16 46l12 34 12-30 10 34 10-34 12 30 12-34" stroke="#ffc93c"/><ellipse cx="50" cy="40" rx="34" ry="11" fill="#fff6e3"/>',
    'échelle': '<g transform="translate(18 -6)">' + echelle(14) + '</g>',
    'sapin': '<rect x="43" y="78" width="14" height="16" fill="#8a5a3c"/><path d="M50 6l22 28H62l18 24H66l20 24H14l20-24H20l18-24H28z" fill="#2f9e5b"/>',
    'maison': '<rect x="62" y="16" width="10" height="20" fill="#b9b4c4"/><rect x="20" y="46" width="60" height="44" fill="#ffe9b8"/><path d="M10 50l40-34 40 34z" fill="#e23d4f"/><rect x="43" y="62" width="15" height="28" rx="2" fill="#8a5a3c"/>' +
      '<rect x="26" y="56" width="12" height="12" fill="#9fd3ff"/><rect x="63" y="56" width="12" height="12" fill="#9fd3ff"/><circle class="n" cx="54" cy="77" r="1.8" fill="#ffc93c"/>',
    'soleil': '<path d="' + etoile(50, 50, 46, 32, 12) + '" fill="#ffb02e"/><circle cx="50" cy="50" r="26" fill="#ffd95a"/>' + yeux(41, 59, 46) + '<path class="t" d="M40 56q10 10 20 0"/>',
    'fleur': '<path class="t" d="M50 58v36" stroke="#2f9e5b" stroke-width="5"/><path d="M50 82q-18-2-22-16q16 0 22 16zM50 76q16-2 20-14q-16 0-20 14z" fill="#5cb85c"/>' +
      ronds([[50, 16, 12], [69, 27, 12], [69, 49, 12], [50, 60, 12], [31, 49, 12], [31, 27, 12]], '#ff8fb0') + '<circle cx="50" cy="38" r="11" fill="#ffc93c"/>',
    'cœur': '<path d="M50 88C20 66 8 46 16 30c8-14 26-13 34 2c8-15 26-16 34-2c8 16-4 36-34 58z" fill="#e8344a"/><path class="t b" d="M24 42q0-9 8-12"/>',
    'nuage': '<path d="M26 76C8 76 6 54 24 50c-2-18 22-26 32-12c10-14 34-4 28 14c16 4 12 24-4 24z" fill="#dff1ff"/><path class="t" d="M34 62q8 6 16 0"/>',
    'fromage': '<path d="M8 62l62-34 22 18v34H8z" fill="#ffd23f"/><path class="t" d="M8 62l84-16"/><circle cx="32" cy="70" r="5" fill="#f0a92b"/><circle cx="58" cy="64" r="6.5" fill="#f0a92b"/><circle cx="78" cy="70" r="4" fill="#f0a92b"/><circle cx="64" cy="40" r="3.5" fill="#f0a92b"/>',
    'voiture': '<path d="M6 68V52l18-4 12-20h32l12 20 14 4v16z" fill="#e23d4f"/><path d="M40 34h10v14H32zM56 34h9l9 14H56z" fill="#cfeaff"/><circle cx="28" cy="70" r="11" fill="' + E + '"/><circle cx="72" cy="70" r="11" fill="' + E + '"/>' +
      '<circle class="n" cx="28" cy="70" r="4.5" fill="#fff6e3"/><circle class="n" cx="72" cy="70" r="4.5" fill="#fff6e3"/><rect class="n" x="88" y="54" width="6" height="6" rx="2" fill="#ffc93c"/>',
    'vélo': '<circle class="t" cx="24" cy="66" r="19" stroke-width="5"/><circle class="t" cx="76" cy="66" r="19" stroke-width="5"/><path class="t" d="M24 66l16-28h26l10 28M40 38l12 28H24M66 38L52 66M66 38l-4-12h12M34 30h14M40 38l-2-8" stroke="#e23d4f" stroke-width="4.5"/>' +
      '<circle cx="52" cy="66" r="4" fill="#ffc93c"/>',
    'train': '<circle cx="18" cy="14" r="7" fill="#e8e4ef"/><circle cx="32" cy="8" r="5" fill="#e8e4ef"/><path d="M20 46l-2-22h16l-2 22z" fill="' + E + '"/><rect x="10" y="44" width="50" height="30" rx="7" fill="#3b7dd8"/><rect x="54" y="24" width="34" height="50" rx="4" fill="#e23d4f"/>' +
      '<rect x="62" y="32" width="18" height="16" rx="3" fill="#cfeaff"/><path d="M10 72L2 84h14z" fill="#ffc93c"/><circle cx="28" cy="80" r="10" fill="' + E + '"/><circle cx="52" cy="80" r="10" fill="' + E + '"/><circle cx="76" cy="78" r="12" fill="' + E + '"/>' +
      '<circle class="n" cx="28" cy="80" r="4" fill="#ffc93c"/><circle class="n" cx="52" cy="80" r="4" fill="#ffc93c"/><circle class="n" cx="76" cy="78" r="5" fill="#ffc93c"/>',
    'chaise': '<rect x="26" y="8" width="9" height="84" rx="3" fill="#d99a4e"/><rect x="34" y="14" width="8" height="8" fill="#f0b867"/><rect x="34" y="30" width="8" height="8" fill="#f0b867"/><rect x="66" y="58" width="9" height="34" rx="3" fill="#d99a4e"/>' +
      '<rect x="24" y="50" width="54" height="11" rx="4" fill="#e23d4f"/><path class="t" d="M35 74h31"/>',
    'chocolat': '<g transform="rotate(-9 50 50)"><rect x="22" y="8" width="56" height="74" rx="5" fill="#7a4526"/><path class="t" d="M41 8v46M59 8v46M22 24h56M22 40h56"/><path d="M17 54h66v36H17z" fill="#e23d4f"/><path class="n" d="M18.500 62h63v8h-63z" fill="#ffc93c"/></g>',

    // les contraires
    'c-grand': '<path class="t" d="M4 95h92"/><g transform="translate(3 0) scale(.94)">' + LION + '</g>',
    'c-petit': '<path class="t" d="M4 95h92"/><g transform="translate(27 49) scale(.46)" class="fin">' + LION + '</g>',
    'c-plein': verre(true), 'c-vide': verre(false),
    'c-ouvert': malleSimple(true), 'c-fermé': malleSimple(false),
    'c-jour': paysage(true), 'c-nuit': paysage(false),
    'c-chaud': '<path d="M50 8c10 20 30 30 26 52c-3 18-14 28-26 28S27 78 24 60c-2-14 8-18 11-32c6 6 8 10 10 14c1-14 1-24 5-34z" fill="#ff7a2e"/><path d="M50 44c6 10 14 14 12 26c-1 8-6 13-12 13s-11-5-12-13c-1-8 6-12 12-26z" fill="#ffd23f"/>' +
      '<rect x="18" y="82" width="64" height="11" rx="5" fill="#8a5a3c"/>',
    'c-froid': '<circle class="n" cx="50" cy="50" r="47" fill="#d5ecff"/><circle cx="50" cy="68" r="23" fill="#fff"/><circle cx="50" cy="35" r="16" fill="#fff"/><path d="M32 46q18 10 36 0l2 8q-20 10-40 0z" fill="#e23d4f"/><path d="M60 52l6 18-9-2z" fill="#e23d4f"/>' +
      yeux(44, 56, 31, 2.4) + '<path d="M50 35l14 4-14 3z" fill="#ff8a3c"/><rect x="38" y="6" width="24" height="14" rx="2" fill="' + E + '"/><path class="t" d="M32 20h36"/>' +
      '<path class="t" d="M14 20v12M8 26h12M10 22l8 8M18 22l-8 8M86 60v12M80 66h12M82 62l8 8M90 62l-8 8" stroke="#3aa7e8" stroke-width="2.4"/>',
    'c-content': clown(true), 'c-triste': clown(false),
    'c-long': bande(10, 90), 'c-court': bande(37, 63),
    'c-en haut': echelle(32) + BALLE(50, 12), 'c-en bas': echelle(20) + BALLE(80, 82) + '<path class="t" d="M64 95h30"/>',

    // le cirque (7 ans) : seulement ce que les phrases nomment
    'clown': clown(true),
    'balle': '<circle cx="50" cy="52" r="36" fill="#e23d4f"/><path class="n" d="' + etoile(50, 54, 19, 8, 5) + '" fill="#ffc93c"/><path class="t b" d="M26 40q5-12 17-16"/>',
    'quilles': [[26, -16], [50, 0], [74, 16]].map(function (q) {
      return '<g transform="rotate(' + q[1] + ' ' + q[0] + ' 60)"><path d="M' + (q[0] - 3.5) + ' 92l-1-30q-9-18-5-34q3-14 9.500-14t9.500 14q4 16-5 34l-1 30z" fill="#ffc93c"/>' +
        '<path d="M' + (q[0] - 8.500) + ' 34h17v9h-17z" fill="#e23d4f"/><circle cx="' + q[0] + '" cy="92" r="4.500" fill="#e23d4f"/></g>';
    }).join(''),
    'cerceau': '<path class="t" d="M50 86v8M30 95h40" stroke-width="5"/><ellipse class="t" cx="50" cy="46" rx="29" ry="37" stroke-width="13"/><ellipse class="t" cx="50" cy="46" rx="29" ry="37" stroke="#e23d4f" stroke-width="7"/>' +
      '<path class="t" d="M50 9v0.100M79 46h0.100M50 83v0.100M21 46h0.100M29.500 20l0.100 0.100M70.500 20l0.100 0.100M29.500 72l0.100 0.100M70.500 72l0.100 0.100" stroke="#ffc93c" stroke-width="5"/>',
    'baguette': '<path class="t" d="M18 86L62 38" stroke-width="13"/><path class="t" d="M18 86L62 38" stroke="#3b3560" stroke-width="7"/><path class="t" d="M53 48l9-10" stroke="#fff" stroke-width="7"/>' +
      '<path d="' + etoile(72, 26, 19, 8, 5, 0.2) + '" fill="#ffc93c"/><path class="n" d="' + etoile(30, 30, 7, 2.800, 4) + '" fill="#ffe27a"/><path class="n" d="' + etoile(86, 62, 6, 2.400, 4) + '" fill="#ffe27a"/>',
    'billet': '<g transform="rotate(-8 50 50)"><path d="M8 32h84v11a8 8 0 0 0 0 16v11H8V59a8 8 0 0 0 0-16z" fill="#ffc93c"/><path class="t" d="M66 36v30" stroke-dasharray="2 7"/>' +
      '<path d="' + etoile(38, 52, 12, 5, 5) + '" fill="#e23d4f"/><path class="t" d="M74 46h8M74 56h8"/></g>',
    'tigre': '<circle cx="25" cy="27" r="11" fill="#f59a3a"/><circle cx="75" cy="27" r="11" fill="#f59a3a"/><circle class="n" cx="25" cy="27" r="5" fill="#ffd9b0"/><circle class="n" cx="75" cy="27" r="5" fill="#ffd9b0"/>' +
      '<circle cx="50" cy="55" r="35" fill="#f59a3a"/><ellipse class="n" cx="50" cy="70" rx="18" ry="14" fill="#fff"/>' +
      '<path class="n" d="M50 21l-5 15h10zM33 25l3 13 7-9zM67 25l-3 13-7-9zM15.500 50l13 3-12 6zM84.500 50l-13 3 12 6zM19 68l11-2-7 9zM81 68l-11-2 7 9z" fill="' + E + '"/>' +
      yeux(38, 62, 50, 3.400) + '<path d="M44 62h12l-6 7z" fill="#ff7b8a"/><path class="t" d="M50 69q0 7-8 6M50 69q0 7 8 6"/>',

    // un petit chapiteau, pour les affiches
    'chapiteau': '<path class="t" d="M50 18V4"/><path d="M50 4l16 5-16 5z" fill="#ffc93c"/><path d="M50 18L8 52h84z" fill="#e23d4f"/><path class="n" d="M50 18L30 52h14zM50 18l20 34H56z" fill="#fff6e3"/><path class="t" d="M50 18L8 52h84z"/>' +
      '<path d="M14 52h72v40H14z" fill="#fff6e3"/><path class="n" d="M15.500 53.500h13v37h-13zM71.500 53.500h13v37h-13z" fill="#e23d4f"/><path d="M40 92V70q10-14 20 0v22z" fill="' + E + '"/><path class="t" d="M14 52h72v40H14z"/>'
  };

  function img(id, n) {
    var s = '<svg class="img" viewBox="0 0 100 100" aria-hidden="true" focusable="false">' + (I[id] || '') + '</svg>';
    if (!n || n < 2) return s;
    var lot = '';
    for (var i = 0; i < n; i++) lot += s;
    return '<span class="lot lot' + n + '">' + lot + '</span>';
  }

  var FAM = { animaux: ['#e8843a', '#c9652a', 'chat'], fruits: ['#3dbb7d', '#2a9a62', 'pomme'], habits: ['#3aa7e8', '#2382c2', 'chapeau'] };
  function malle(f) {
    var c = FAM[f];
    return '<svg class="img malle" viewBox="0 0 160 124" aria-hidden="true" focusable="false"><path d="M12 54q0-34 34-34h68q34 0 34 34z" fill="' + c[1] + '"/><rect x="12" y="54" width="136" height="60" rx="8" fill="' + c[0] + '"/>' +
      '<path class="t" d="M36 21v93M124 21v93"/><rect x="70" y="44" width="20" height="18" rx="4" fill="#ffc93c"/><circle cx="80" cy="86" r="21" fill="#fff6e3"/>' +
      '<g transform="translate(64 70) scale(.32)" class="fin">' + I[c[2]] + '</g></svg>';
  }

  // Capucine la renarde, la Madame Loyal du cirque
  function renarde() {
    var bras = function (d, cls, px, py, extra) {
      return '<g class="' + cls + '"><path class="t" d="' + d + '" stroke-width="24"/><path class="t" d="' + d + '" stroke="#e23d4f" stroke-width="17"/><circle cx="' + px + '" cy="' + py + '" r="11" fill="#f08a33"/>' + (extra || '') + '</g>';
    };
    return '<svg class="renarde" viewBox="0 0 240 300" aria-hidden="true" focusable="false">' +
      '<g class="queue"><path d="M150 236c44 6 78-26 62-74c26 34 22 100-34 108z" fill="#f08a33"/><path d="M212 162c10 14 14 30 12 46c-10-8-16-20-18-32z" fill="#fff"/></g>' +
      '<ellipse cx="96" cy="284" rx="24" ry="11" fill="' + E + '"/><ellipse cx="146" cy="284" rx="24" ry="11" fill="' + E + '"/>' +
      '<path d="M82 172c-12 34-18 72-14 100h104c4-28-2-66-14-100z" fill="#e23d4f"/><path d="M102 174l18 60 18-60z" fill="#fff"/>' +
      '<circle cx="120" cy="246" r="5.500" fill="#ffc93c"/><circle cx="120" cy="262" r="5.500" fill="#ffc93c"/><path class="t" d="M68 272h104" stroke="#ffc93c" stroke-width="5"/>' +
      bras('M88 186c-22 12-32 30-30 50', 'bras bg', 58, 240) +
      bras('M154 186c26-4 40-22 42-46', 'bras bd', 196, 136, '<path class="t" d="M196 136l22-44" stroke-width="5"/><path d="' + etoile(220, 86, 13, 5.500, 5) + '" fill="#ffc93c"/>') +
      '<g class="tete">' +
      '<path d="M76 96L60 30l50 36zM164 96l16-66-50 36z" fill="#f08a33"/><path class="n" d="M78 80l-8-34 26 20zM162 80l8-34-26 20z" fill="' + E + '"/>' +
      '<path d="M120 62c-36 0-64 26-62 58c2 26 34 50 62 50s60-24 62-50c2-32-26-58-62-58z" fill="#f08a33"/>' +
      '<path class="n" d="M58.500 122c4 26 34 47 61.500 47s57.500-21 61.500-47c-20 12-44 2-61.500 22c-17.500-20-41.500-10-61.500-22z" fill="#fff"/>' +
      '<path class="t" d="M120 62c-36 0-64 26-62 58c2 26 34 50 62 50s60-24 62-50c2-32-26-58-62-58z"/>' +
      '<g class="oeil"><ellipse class="n" cx="97" cy="114" rx="6" ry="8" fill="' + E + '"/><ellipse class="n" cx="143" cy="114" rx="6" ry="8" fill="' + E + '"/><circle class="n" cx="99" cy="111" r="2.200" fill="#fff"/><circle class="n" cx="145" cy="111" r="2.200" fill="#fff"/></g>' +
      '<path class="t rire" d="M88 116q9-12 18 0M134 116q9-12 18 0"/>' +
      '<circle class="n" cx="82" cy="134" r="9" fill="#ffb3a1" opacity=".7"/><circle class="n" cx="158" cy="134" r="9" fill="#ffb3a1" opacity=".7"/>' +
      '<ellipse cx="120" cy="143" rx="9" ry="6.500" fill="' + E + '"/><path class="t" d="M120 150q0 9-11 8M120 150q0 9 11 8"/>' +
      '<g transform="rotate(-7 120 60)"><ellipse cx="120" cy="62" rx="46" ry="10" fill="#34409a"/><path d="M90 60L86 10q34-10 68 0l-4 50q-30 9-60 0z" fill="#34409a"/><path d="M88.800 44q31.200 9 62.400 0l-1.200 16q-30 9-60 0z" fill="#e23d4f"/>' +
      '<path class="n" d="' + etoile(120, 28, 10, 4.200, 5) + '" fill="#ffc93c"/></g>' +
      '</g>' +
      '<path d="M120 178l-20-12v24zM120 178l20-12v24z" fill="#3aa7e8"/><circle cx="120" cy="178" r="6" fill="#ffc93c"/>' +
      '</svg>';
  }

  // le grand chapiteau de l'accueil
  function chapiteau() {
    var s = '', i, n = 9, x0 = 70, x1 = 530, y = 236, pas = (x1 - x0) / n, a, b;
    var toit = 'M300 58L' + x0 + ' ' + y;
    for (i = 0; i < n; i++) toit += 'q' + (pas / 2) + ' 26 ' + pas + ' 0';
    toit += 'Z';
    s += '<path d="' + toit + '" fill="#fff6e3"/>';
    for (i = 0; i < n; i += 2) { a = x0 + i * pas; b = a + pas; s += '<path class="n" d="M300 60L' + a + ' ' + y + 'q' + (pas / 2) + ' 26 ' + pas + ' 0Z" fill="#e23d4f"/>'; }
    s += '<path class="t" d="' + toit + '"/>';
    var mur = '<path d="M92 246h416v190H92z" fill="#fff6e3"/>';
    for (i = 0; i < 8; i += 2) mur += '<rect class="n" x="' + (94 + i * 52) + '" y="248" width="52" height="188" fill="#e23d4f"/>';
    mur += '<path class="t" d="M92 246h416v190H92z"/>';
    var entree = '<path d="M226 436V318q74-82 148 0v118z" fill="#1b1f4d"/><path d="M226 436V318q40-46 74-58q-10 96-74 176z" fill="#ffc93c"/><path d="M374 436V318q-40-46-74-58q10 96 74 176z" fill="#ffc93c"/>';
    var fanions = '', cs = ['#ffc93c', '#3aa7e8', '#3dbb7d', '#ff8fb0', '#fff6e3'];
    [[300, 58, 14, 150, -1], [300, 58, 586, 150, 1]].forEach(function (f) {
      var k, t, px, py, c = 0;
      fanions += '<path class="t" d="M' + f[0] + ' ' + f[1] + 'Q' + ((f[0] + f[2]) / 2) + ' ' + (f[3] + 10) + ' ' + f[2] + ' ' + f[3] + '" stroke-width="2.500"/>';
      for (k = 1; k < 8; k++) {
        t = k / 8; px = (1 - t) * (1 - t) * f[0] + 2 * t * (1 - t) * (f[0] + f[2]) / 2 + t * t * f[2]; py = (1 - t) * (1 - t) * f[1] + 2 * t * (1 - t) * (f[3] + 10) + t * t * f[3];
        fanions += '<path class="fanion" style="--d:' + (k * 0.17).toFixed(2) + 's" d="M' + (px - 11).toFixed(0) + ' ' + py.toFixed(0) + 'h22l-11 26z" fill="' + cs[c++ % cs.length] + '"/>';
      }
    });
    var etoiles = '';
    [[60, 60, 12], [130, 24, 8], [500, 40, 11], [560, 96, 8], [36, 190, 7], [420, 16, 6]].forEach(function (e, k) {
      etoiles += '<path class="n scint" style="--d:' + (k * 0.5) + 's" d="' + etoile(e[0], e[1], e[2], e[2] / 2.500, 5) + '" fill="#ffe27a"/>';
    });
    return '<svg class="chapiteau" viewBox="0 0 600 470" aria-hidden="true" focusable="false">' + etoiles +
      '<ellipse class="n" cx="300" cy="440" rx="290" ry="28" fill="#e9b96a"/>' + fanions +
      '<path class="t" d="M300 58V14" stroke-width="4"/><path class="drapeau" d="M300 14q20-10 40 0q-20 10-40 16z" fill="#ffc93c"/>' + s + mur + entree +
      '<path class="t" d="M70 236h460" stroke-width="5" stroke="#ffc93c"/><path class="t" d="M70 236h460" stroke-width="1.500"/></svg>';
  }

  function etoileSvg(cls) { return '<svg class="' + (cls || 'et') + '" viewBox="0 0 100 100" aria-hidden="true"><path d="' + etoile(50, 54, 46, 20, 5) + '"/></svg>'; }
  var cadenas = '<svg class="cadenas" viewBox="0 0 40 40" aria-hidden="true"><path d="M12 18v-6a8 8 0 0 1 16 0v6" fill="none"/><rect x="7" y="18" width="26" height="18" rx="5"/></svg>';

  // la table et le panier de « Où va-t-il ? » : les cinq places sont des boutons posés par-dessus (style.css, .z-…)
  function scene() {
    var tresse = '', i; for (i = 0; i < 5; i++) tresse += '<path class="t" d="M' + (586 + i * 32) + ' 262l' + (i - 2) * -3 + ' 124"/>';
    return '<svg class="img scene" viewBox="0 0 900 420" aria-hidden="true" focusable="false"><path class="n" d="M0 386h900v34H0z" fill="#e9b96a"/><path class="t" d="M0 386h900"/>' +
      '<path d="M66 208h22v178H66zM312 208h22v178h-22z" fill="#a9683a"/><rect x="36" y="186" width="328" height="26" rx="8" fill="#c98a4f"/>' +
      '<path d="M558 262h180l-20 124H578z" fill="#e0a85a"/>' + tresse + '<path class="t" d="M568 304h160M574 346h148"/><rect x="546" y="246" width="204" height="24" rx="12" fill="#c98a4f"/></svg>';
  }

  window.Dessins = { scene: scene, img: img, malle: malle, renarde: renarde, chapiteau: chapiteau, etoile: etoileSvg, cadenas: cadenas, a: function (id) { return !!I[id]; } };
})();
