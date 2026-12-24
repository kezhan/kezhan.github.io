/* La fabrique d'histoires : tous les dessins, en SVG écrit à la main.
 * Personnages : cadre 100 x 100, les pieds en bas, le visage change avec l'humeur. Objets : cadre 100 x 100, posés en bas.
 * Lieux : cadre 400 x 300. Une scène = un lieu, un ciel, des objets et des personnages posés dessus. */
(function () {
  'use strict';
  var ENCRE = '#2b2540', PEAU = '#f8d3b0';

  /* ---------- Le visage : les mêmes yeux et la même bouche pour tout le monde ---------- */
  function visage(h, f) {
    var c = f.c || ENCRE, r = f.r || 3, y = f.y, s = '', d = f.w || 5, bx = f.bx, by = f.by, k;
    [f.x1, f.x2].forEach(function (x, i) {
      k = i ? -1 : 1; // le côté intérieur du sourcil
      if (h === 'dodo') s += '<path d="M' + (x - r * 1.2) + ' ' + y + 'q' + (r * 1.2) + ' ' + (r * 1.3) + ' ' + (r * 2.4) + ' 0" fill="none" stroke="' + c + '" stroke-width="' + (r * .55) + '" stroke-linecap="round"/>';
      else if (h === 'peur' || h === 'surprise') s += '<circle cx="' + x + '" cy="' + y + '" r="' + (r * 1.7) + '" fill="#fff" stroke="' + c + '" stroke-width="' + (r * .3) + '"/><circle cx="' + x + '" cy="' + y + '" r="' + (r * .7) + '" fill="' + c + '"/>';
      else s += '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + c + '"/><circle cx="' + (x + r * .35) + '" cy="' + (y - r * .35) + '" r="' + (r * .36) + '" fill="#fff"/>';
      if (h === 'triste' || h === 'peur') s += '<path d="M' + (x - k * r * 1.5) + ' ' + (y - r * 2.1) + 'L' + (x + k * r * 1.2) + ' ' + (y - r * 3.2) + '" stroke="' + c + '" stroke-width="' + (r * .5) + '" stroke-linecap="round"/>';
      if (h === 'colere') s += '<path d="M' + (x - k * r * 1.6) + ' ' + (y - r * 2.9) + 'L' + (x + k * r * 1.3) + ' ' + (y - r * 1.5) + '" stroke="' + c + '" stroke-width="' + (r * .65) + '" stroke-linecap="round"/>';
      if (h === 'surprise') s += '<path d="M' + (x - r * 1.4) + ' ' + (y - r * 2.9) + 'q' + (r * 1.4) + ' ' + (-r * 1.1) + ' ' + (r * 2.8) + ' 0" fill="none" stroke="' + c + '" stroke-width="' + (r * .45) + '" stroke-linecap="round"/>';
    });
    if (h === 'triste') s += '<path d="M' + (f.x1 - r * .2) + ' ' + (y + r * 1.6) + 'q' + (-r * 1.1) + ' ' + (r * 2) + ' 0 ' + (r * 2.6) + 'q' + (r * 1.1) + ' ' + (-r * .6) + ' 0 ' + (-r * 2.6) + 'Z" fill="#6cc4f5"/>';
    if (h === 'peur') s += '<path d="M' + (f.x2 + r * 3.4) + ' ' + (y - r * 2) + 'q' + (-r * 1.1) + ' ' + (r * 2) + ' 0 ' + (r * 2.6) + 'q' + (r * 1.1) + ' ' + (-r * .6) + ' 0 ' + (-r * 2.6) + 'Z" fill="#6cc4f5"/>';
    if (h === 'joie' && f.joues !== false) s += '<ellipse cx="' + (f.x1 - r * 1.3) + '" cy="' + (y + r * 2.1) + '" rx="' + (r * 1.3) + '" ry="' + (r * .85) + '" fill="#ff7d8e" opacity=".5"/><ellipse cx="' + (f.x2 + r * 1.3) + '" cy="' + (y + r * 2.1) + '" rx="' + (r * 1.3) + '" ry="' + (r * .85) + '" fill="#ff7d8e" opacity=".5"/>';
    if (f.bouche !== false) {
      var t = ' fill="none" stroke="' + c + '" stroke-width="' + Math.max(1.4, d * .32) + '" stroke-linecap="round" stroke-linejoin="round"/>';
      if (h === 'joie') s += '<path d="M' + (bx - d) + ' ' + (by - d * .25) + 'Q' + bx + ' ' + (by + d * 1.7) + ' ' + (bx + d) + ' ' + (by - d * .25) + 'Z" fill="#a8323c" stroke="' + c + '" stroke-width="' + (d * .22) + '" stroke-linejoin="round"/>';
      else if (h === 'triste') s += '<path d="M' + (bx - d) + ' ' + (by + d * .5) + 'Q' + bx + ' ' + (by - d * .7) + ' ' + (bx + d) + ' ' + (by + d * .5) + '"' + t;
      else if (h === 'colere') s += '<path d="M' + (bx - d) + ' ' + (by + d * .45) + 'L' + (bx - d * .4) + ' ' + (by - d * .1) + 'L' + (bx + d * .4) + ' ' + (by - d * .1) + 'L' + (bx + d) + ' ' + (by + d * .45) + '"' + t;
      else if (h === 'peur') s += '<path d="M' + (bx - d) + ' ' + by + 'q' + (d * .25) + ' ' + (-d * .7) + ' ' + (d * .5) + ' 0t' + (d * .5) + ' 0t' + (d * .5) + ' 0t' + (d * .5) + ' 0"' + t;
      else if (h === 'surprise') s += '<ellipse cx="' + bx + '" cy="' + (by + d * .2) + '" rx="' + (d * .55) + '" ry="' + (d * .75) + '" fill="#a8323c" stroke="' + c + '" stroke-width="' + (d * .22) + '"/>';
      else if (h === 'dodo') s += '<circle cx="' + bx + '" cy="' + (by + d * .1) + '" r="' + (d * .3) + '" fill="' + c + '"/>';
      else s += '<path d="M' + (bx - d * .8) + ' ' + by + 'Q' + bx + ' ' + (by + d * .8) + ' ' + (bx + d * .8) + ' ' + by + '"' + t;
    }
    return s;
  }

  /* ---------- Les personnages ---------- */
  var P = {};
  P.ours = function (h) {
    return '<circle cx="29" cy="18" r="10" fill="#8a5a36"/><circle cx="71" cy="18" r="10" fill="#8a5a36"/><circle cx="29" cy="18" r="5" fill="#d9a877"/><circle cx="71" cy="18" r="5" fill="#d9a877"/>' +
      '<ellipse cx="23" cy="70" rx="8" ry="14" fill="#7a4e2e" transform="rotate(14 23 70)"/><ellipse cx="77" cy="70" rx="8" ry="14" fill="#7a4e2e" transform="rotate(-14 77 70)"/>' +
      '<ellipse cx="50" cy="73" rx="26" ry="23" fill="#8a5a36"/><ellipse cx="50" cy="77" rx="15" ry="15" fill="#e3bb8c"/>' +
      '<ellipse cx="36" cy="94" rx="11" ry="5.500" fill="#6f4526"/><ellipse cx="64" cy="94" rx="11" ry="5.500" fill="#6f4526"/>' +
      '<circle cx="50" cy="35" r="25" fill="#8a5a36"/><ellipse cx="50" cy="44" rx="12" ry="9" fill="#e3bb8c"/><ellipse cx="50" cy="39.500" rx="4.500" ry="3.200" fill="' + ENCRE + '"/>' +
      visage(h, { x1: 40, x2: 60, y: 31, r: 3.2, bx: 50, by: 46.500, w: 4.500 });
  };
  P.souris = function (h) {
    return '<path d="M66 86q26 6 24-18" fill="none" stroke="#e79aa5" stroke-width="3.500" stroke-linecap="round"/>' +
      '<circle cx="28" cy="26" r="16" fill="#9aa0ad"/><circle cx="72" cy="26" r="16" fill="#9aa0ad"/><circle cx="28" cy="26" r="10" fill="#f4b8c1"/><circle cx="72" cy="26" r="10" fill="#f4b8c1"/>' +
      '<ellipse cx="50" cy="75" rx="20" ry="20" fill="#9aa0ad"/><ellipse cx="50" cy="79" rx="11" ry="13" fill="#eceef2"/>' +
      '<ellipse cx="31" cy="72" rx="5" ry="9" fill="#8a909d" transform="rotate(18 31 72)"/><ellipse cx="69" cy="72" rx="5" ry="9" fill="#8a909d" transform="rotate(-18 69 72)"/>' +
      '<ellipse cx="40" cy="94" rx="8.500" ry="4.500" fill="#f4b8c1"/><ellipse cx="60" cy="94" rx="8.500" ry="4.500" fill="#f4b8c1"/>' +
      '<ellipse cx="50" cy="45" rx="23" ry="20" fill="#9aa0ad"/><path d="M33 51 20 48M33 54l-13 3M67 51l13-3M67 54l13 3" stroke="' + ENCRE + '" stroke-width="1.100" stroke-linecap="round"/><circle cx="50" cy="50" r="3.200" fill="#e8667a"/>' +
      visage(h, { x1: 41, x2: 59, y: 41, r: 3.2, bx: 50, by: 56.500, w: 4 });
  };
  P.dragon = function (h) {
    return '<path d="M66 82Q98 92 93 62l7-3-10-8-1 11Q90 78 64 72Z" fill="#4a9a4c"/>' +
      '<path d="M31 58Q6 38 8 66l9-5 2 9 9-5Z" fill="#f2a23a"/><path d="M69 58Q94 38 92 66l-9-5-2 9-9-5Z" fill="#f2a23a"/>' +
      '<ellipse cx="50" cy="73" rx="21" ry="22" fill="#5fb760"/><ellipse cx="50" cy="77" rx="12.500" ry="15" fill="#f6e3a1"/><path d="M40 70h20M39 77h22M41 84h18" stroke="#e2c871" stroke-width="1.600" stroke-linecap="round"/>' +
      '<ellipse cx="39" cy="94" rx="10" ry="5.500" fill="#4a9a4c"/><ellipse cx="61" cy="94" rx="10" ry="5.500" fill="#4a9a4c"/>' +
      '<path d="M35 20 30 4l12 9ZM65 20 70 4 58 13Z" fill="#f6e3a1"/><path d="M44 15l6-9 6 9Z" fill="#f2a23a"/>' +
      '<ellipse cx="50" cy="35" rx="24" ry="21" fill="#5fb760"/><ellipse cx="50" cy="45" rx="15" ry="9.500" fill="#84d17e"/><circle cx="45" cy="41.500" r="1.400" fill="#3b7f3e"/><circle cx="55" cy="41.500" r="1.400" fill="#3b7f3e"/>' +
      visage(h, { x1: 40, x2: 60, y: 29, r: 3.4, bx: 50, by: 48, w: 5 });
  };
  P.chevalier = function (h) {
    return '<path d="M50 14Q60-4 72 6 62 8 56 18Z" fill="#e8504a"/>' +
      '<rect x="38" y="78" width="10" height="16" rx="3" fill="#7d8796"/><rect x="52" y="78" width="10" height="16" rx="3" fill="#7d8796"/><ellipse cx="42" cy="95" rx="9" ry="4.500" fill="#4f5766"/><ellipse cx="58" cy="95" rx="9" ry="4.500" fill="#4f5766"/>' +
      '<rect x="20" y="56" width="11" height="24" rx="5.500" fill="#98a3b3"/><rect x="69" y="56" width="11" height="24" rx="5.500" fill="#98a3b3"/><circle cx="25.500" cy="81" r="5" fill="' + PEAU + '"/><circle cx="74.500" cy="81" r="5" fill="' + PEAU + '"/>' +
      '<rect x="30" y="53" width="40" height="31" rx="11" fill="#b4bfcd"/><rect x="30" y="73" width="40" height="5.500" fill="#7d8796"/><path d="M50 58.500l2.400 4.800 5.300.7-3.900 3.700 1 5.200-4.800-2.600-4.800 2.600 1-5.200-3.900-3.700 5.300-.7Z" fill="#f2c14e"/>' +
      '<circle cx="50" cy="34" r="22" fill="#b4bfcd"/><path d="M50 12v10" stroke="#7d8796" stroke-width="4" stroke-linecap="round"/><ellipse cx="50" cy="38" rx="16" ry="14" fill="' + PEAU + '"/><path d="M34 34q16-9 32 0" fill="none" stroke="#7d8796" stroke-width="4" stroke-linecap="round"/>' +
      visage(h, { x1: 43, x2: 57, y: 38, r: 2.8, bx: 50, by: 45.500, w: 4.200 });
  };
  P.sorciere = function (h, o) {
    return '<ellipse cx="50" cy="42" rx="23" ry="24" fill="#e2622f"/><circle cx="26" cy="62" r="7" fill="#e2622f"/><circle cx="74" cy="62" r="7" fill="#e2622f"/>' +
      '<ellipse cx="41" cy="95" rx="8" ry="4.500" fill="#3a2a4a"/><ellipse cx="59" cy="95" rx="8" ry="4.500" fill="#3a2a4a"/>' +
      '<path d="M36 62 24 80M64 62 76 80" stroke="#7b4bb8" stroke-width="9" stroke-linecap="round"/><circle cx="23" cy="81" r="4.800" fill="' + PEAU + '"/><circle cx="77" cy="81" r="4.800" fill="' + PEAU + '"/>' +
      '<path d="M36 56H64L75 92H25Z" fill="#7b4bb8"/><path d="M27 86l-2 6h50l-2-6Z" fill="#5c3596"/><path d="M50 64l1.800 3.600 4 .6-2.900 2.800.7 4-3.600-1.900-3.600 1.900.7-4-2.900-2.800 4-.6Z" fill="#f2c14e"/>' +
      '<circle cx="50" cy="39" r="18" fill="' + PEAU + '"/><path d="M32 36Q36 20 52 22 64 22 68 36 58 26 48 30 40 30 32 36Z" fill="#e2622f"/>' +
      (o && o.sans ? '' : '<path d="M30 24Q44-12 66 2 58 8 68 24Z" fill="#3d2a66"/><ellipse cx="50" cy="24" rx="29" ry="6.500" fill="#3d2a66"/><path d="M33 19q17 5 33 0l1 4q-17 5-35 0Z" fill="#f2c14e"/>') +
      visage(h, { x1: 43, x2: 57, y: 41, r: 2.8, bx: 50, by: 49, w: 4.200 });
  };
  P.chouette = function (h) {
    return '<path d="M27 32 23 12l17 10ZM73 32 77 12 60 22Z" fill="#6f533c"/>' +
      '<ellipse cx="50" cy="58" rx="29" ry="35" fill="#8b6b4f"/><ellipse cx="50" cy="70" rx="18" ry="21" fill="#ecd9b3"/><path d="M42 62l4 4 4-4 4 4 4-4M42 72l4 4 4-4 4 4 4-4M44 82l3 3 3-3 3 3 3-3" fill="none" stroke="#c9a977" stroke-width="1.800" stroke-linecap="round" stroke-linejoin="round"/>' +
      '<ellipse cx="22" cy="62" rx="8" ry="21" fill="#6f533c" transform="rotate(8 22 62)"/><ellipse cx="78" cy="62" rx="8" ry="21" fill="#6f533c" transform="rotate(-8 78 62)"/>' +
      '<path d="M38 92l-5 4h10ZM62 92l-5 4h10Z" fill="#f2a23a"/><circle cx="38" cy="40" r="13" fill="#f5ead0"/><circle cx="62" cy="40" r="13" fill="#f5ead0"/><path d="M45 47h10l-5 8Z" fill="#f2a23a"/>' +
      visage(h, { x1: 38, x2: 62, y: 40, r: 4.4, bx: 50, by: 60, w: 4, bouche: false, joues: false });
  };
  P.escargot = function (h) {
    return '<path d="M16 54 11 34M27 53l3-19" stroke="#9cba4e" stroke-width="3.500" stroke-linecap="round"/><circle cx="11" cy="33" r="4" fill="#b8cf6a"/><circle cx="30" cy="33" r="4" fill="#b8cf6a"/>' +
      '<path d="M8 86Q4 58 21 52 37 56 33 78H80Q96 80 94 90 92 96 84 96H16Q9 96 8 86Z" fill="#b8cf6a"/><path d="M20 96h62" stroke="#9cba4e" stroke-width="2.500" stroke-linecap="round"/>' +
      '<circle cx="60" cy="56" r="27" fill="#e8a64a"/><path d="M60 56a6 6 0 1 1 6 6 13 13 0 1 1-13-13 19 19 0 1 1 19 19" fill="none" stroke="#b9732a" stroke-width="3.400" stroke-linecap="round"/>' +
      visage(h, { x1: 15.500, x2: 26.500, y: 65, r: 2.6, bx: 21, by: 75, w: 3.800 });
  };
  P.renarde = function (h) {
    return '<path d="M68 90Q102 92 96 56 84 62 80 76Z" fill="#e8743b"/><path d="M96 56q3 14-3 24-2-12-9-17Z" fill="#fff4e2"/>' +
      '<path d="M33 94Q28 60 50 56 72 60 67 94Z" fill="#e8743b"/><path d="M42 94Q41 72 50 68 59 72 58 94Z" fill="#fff4e2"/>' +
      '<ellipse cx="40" cy="94" rx="9" ry="4.800" fill="#3b2a25"/><ellipse cx="60" cy="94" rx="9" ry="4.800" fill="#3b2a25"/>' +
      '<path d="M30 30 24 2l22 15ZM70 30 76 2 54 17Z" fill="#e8743b"/><path d="M32 23 29 9l11 8ZM68 23 71 9l-11 8Z" fill="#3b2a25"/>' +
      '<ellipse cx="50" cy="37" rx="26" ry="21" fill="#e8743b"/><path d="M24 40Q36 40 44 50 50 58 56 50 64 40 76 40 72 58 50 60 28 58 24 40Z" fill="#fff4e2"/><ellipse cx="50" cy="46" rx="4" ry="3" fill="' + ENCRE + '"/>' +
      '<circle cx="69" cy="16" r="5.500" fill="#ff8fb3"/><circle cx="69" cy="16" r="2.200" fill="#ffd447"/>' +
      visage(h, { x1: 39, x2: 61, y: 34, r: 3.2, bx: 50, by: 52.500, w: 3.800 });
  };
  P.robot = function (h) {
    return '<path d="M50 14V5" stroke="#6b7a8c" stroke-width="3" stroke-linecap="round"/><circle cx="50" cy="5" r="4.200" fill="#e8504a"/>' +
      '<rect x="36" y="80" width="10" height="13" fill="#6b7a8c"/><rect x="54" y="80" width="10" height="13" fill="#6b7a8c"/><rect x="31" y="90" width="18" height="7" rx="3.500" fill="#4f5d6e"/><rect x="51" y="90" width="18" height="7" rx="3.500" fill="#4f5d6e"/>' +
      '<rect x="15" y="52" width="11" height="25" rx="5.500" fill="#8fd0e8"/><rect x="74" y="52" width="11" height="25" rx="5.500" fill="#8fd0e8"/><circle cx="20.500" cy="79" r="5.500" fill="#6b7a8c"/><circle cx="79.500" cy="79" r="5.500" fill="#6b7a8c"/>' +
      '<rect x="44" y="42" width="12" height="8" fill="#6b7a8c"/><rect x="27" y="48" width="46" height="34" rx="8" fill="#4fa6c8"/><rect x="37" y="55" width="26" height="15" rx="4" fill="#e9f8ff"/><circle cx="43" cy="62.500" r="3" fill="#e8504a"/><circle cx="50" cy="62.500" r="3" fill="#f2c14e"/><circle cx="57" cy="62.500" r="3" fill="#5fb760"/>' +
      '<rect x="28" y="13" width="44" height="31" rx="8" fill="#8fd0e8"/><rect x="33" y="18" width="34" height="21" rx="5" fill="#e9f8ff"/><rect x="23" y="23" width="6" height="11" rx="3" fill="#6b7a8c"/><rect x="71" y="23" width="6" height="11" rx="3" fill="#6b7a8c"/>' +
      visage(h, { x1: 42, x2: 58, y: 26, r: 2.7, bx: 50, by: 33, w: 3.800, joues: false });
  };
  P.pirate = function (h) {
    return '<path d="M32 40Q20 52 26 68l8-4Q30 52 36 44Z" fill="#5b3a22"/><circle cx="29" cy="68" r="5" fill="#5b3a22"/>' +
      '<rect x="38" y="78" width="10" height="13" fill="#3b4a6b"/><rect x="52" y="78" width="10" height="13" fill="#3b4a6b"/><path d="M34 96q0-8 8-8h6v8ZM52 96v-8h6q8 0 8 8Z" fill="#2c2c3a"/>' +
      '<rect x="20" y="55" width="11" height="23" rx="5.500" fill="#fff"/><rect x="69" y="55" width="11" height="23" rx="5.500" fill="#fff"/><path d="M20 62h11M20 69h11M69 62h11M69 69h11" stroke="#e8504a" stroke-width="3"/><circle cx="25.500" cy="80" r="5" fill="#e9b98a"/><circle cx="74.500" cy="80" r="5" fill="#e9b98a"/>' +
      '<rect x="31" y="53" width="38" height="29" rx="8" fill="#fff"/><path d="M31 61h38M31 68h38" stroke="#e8504a" stroke-width="3.400"/><rect x="31" y="74" width="38" height="6.500" fill="#5b3a22"/><rect x="45.500" y="73" width="9" height="8.500" rx="2" fill="#f2c14e"/>' +
      '<circle cx="50" cy="38" r="18" fill="#e9b98a"/><path d="M32 33q18-8 36 0l-1-7q-17-8-34 0Z" fill="#e8504a"/>' +
      '<path d="M24 28Q50-10 76 28 50 16 24 28Z" fill="#2c2c3a"/><path d="M20 29Q50 14 80 29 50 22 20 29Z" fill="#2c2c3a" stroke="#f2c14e" stroke-width="1.600"/><circle cx="50" cy="14" r="4.500" fill="#f2c14e"/>' +
      visage(h, { x1: 43, x2: 57, y: 40, r: 2.8, bx: 50, by: 48, w: 4.200 });
  };
  P.lutin = function (h) {
    return '<ellipse cx="40" cy="94" rx="10" ry="4.800" fill="#3f8f4d"/><ellipse cx="60" cy="94" rx="10" ry="4.800" fill="#3f8f4d"/>' +
      '<path d="M37 62 26 78M63 62 74 78" stroke="#e8504a" stroke-width="9" stroke-linecap="round"/><circle cx="25" cy="79" r="4.800" fill="' + PEAU + '"/><circle cx="75" cy="79" r="4.800" fill="' + PEAU + '"/>' +
      '<path d="M36 57H64L70 90H30Z" fill="#e8504a"/><rect x="33" y="74" width="34" height="5.500" fill="#2b2540"/><rect x="46" y="72.500" width="8" height="8.500" rx="2" fill="#f2c14e"/>' +
      '<path d="M32 40 20 34l10 13ZM68 40l12-6-10 13Z" fill="' + PEAU + '"/><circle cx="50" cy="42" r="18" fill="' + PEAU + '"/>' +
      '<path d="M31 34Q46-8 74 8 62 14 69 34 50 24 31 34Z" fill="#4aa55a"/><circle cx="75" cy="8" r="5" fill="#f2c14e"/><path d="M30 34q20-10 40 0l1 5q-21-10-42 0Z" fill="#3f8f4d"/>' +
      visage(h, { x1: 43, x2: 57, y: 44, r: 2.8, bx: 50, by: 52, w: 4.200 });
  };
  P.crabe = function (h) {
    return '<path d="M30 78 14 88M32 84 18 95M70 78l16 10M68 84l14 11" stroke="#c43d38" stroke-width="5" stroke-linecap="round"/>' +
      '<path d="M26 66Q8 62 10 46" fill="none" stroke="#c43d38" stroke-width="6" stroke-linecap="round"/><path d="M74 66Q92 62 90 46" fill="none" stroke="#c43d38" stroke-width="6" stroke-linecap="round"/>' +
      '<path d="M10 46Q-2 38 6 26q4 8 10 6-4-8 4-12 8 12-2 26Z" fill="#e8504a"/><path d="M90 46q12-8 4-20-4 8-10 6 4-8-4-12-8 12 2 26Z" fill="#e8504a"/>' +
      '<path d="M41 56V44M59 56V44" stroke="#c43d38" stroke-width="4" stroke-linecap="round"/><circle cx="41" cy="40" r="7.500" fill="#fff" stroke="#c43d38" stroke-width="2"/><circle cx="59" cy="40" r="7.500" fill="#fff" stroke="#c43d38" stroke-width="2"/>' +
      '<ellipse cx="50" cy="72" rx="28" ry="19" fill="#e8504a"/><path d="M30 66q20-10 40 0" fill="none" stroke="#f47a6c" stroke-width="3" stroke-linecap="round"/>' +
      visage(h === 'peur' || h === 'surprise' ? 'neutre' : h, { x1: 41, x2: 59, y: 40, r: 3.2, bx: 50, by: 76, w: 5.500, joues: false });
  };

  /* ---------- Les objets (cadre 100 x 100, posés sur le bas) ---------- */
  var etoile = function (x, y, r, c) { var s = 'M', i, a, q; for (i = 0; i < 10; i++) { a = -Math.PI / 2 + i * Math.PI / 5; q = i % 2 ? r * .45 : r; s += (i ? 'L' : '') + (x + Math.cos(a) * q).toFixed(1) + ' ' + (y + Math.sin(a) * q).toFixed(1); } return '<path d="' + s + 'Z" fill="' + (c || '#f2c14e') + '"/>'; };
  var O = {
    gateau: '<ellipse cx="50" cy="91" rx="40" ry="7" fill="#fff" stroke="#d8d2e0" stroke-width="2"/><rect x="20" y="52" width="60" height="38" rx="7" fill="#f0bf74"/><path d="M20 62q0-12 10-12h40q10 0 10 12 0 9-7 9-5 0-6-6-1 9-8 9-6 0-7-7-1 6-7 6-6 0-7-6-1 7-7 7-11 0-11-12Z" fill="#ff9db8"/><rect x="48" y="30" width="4.500" height="20" fill="#7cc8f2"/><path d="M50.200 18q6 7 0 11-6-4 0-11Z" fill="#ffb52e"/><circle cx="33" cy="49" r="4.500" fill="#e8504a"/><circle cx="67" cy="49" r="4.500" fill="#e8504a"/>',
    demiGateau: '<ellipse cx="50" cy="91" rx="40" ry="7" fill="#fff" stroke="#d8d2e0" stroke-width="2"/><path d="M20 90V59q0-9 10-9h14l-5 9 7 8-6 8 7 7-3 8H27q-7 0-7-7Z" fill="#f0bf74"/><path d="M20 62q0-12 10-12h14l-5 9 4 5q-2 3-6 3-6 0-7-6-1 7-7 7-3 0-3-6Z" fill="#ff9db8"/><circle cx="31" cy="49" r="4.500" fill="#e8504a"/><circle cx="60" cy="86" r="2.500" fill="#f0bf74"/><circle cx="70" cy="88" r="2" fill="#f0bf74"/><circle cx="64" cy="80" r="1.800" fill="#ff9db8"/>',
    miette: '<ellipse cx="50" cy="88" rx="42" ry="9" fill="#fff" stroke="#d8d2e0" stroke-width="2"/><ellipse cx="50" cy="87" rx="28" ry="5" fill="#f3eff7"/><circle cx="50" cy="85" r="3" fill="#f0bf74"/><circle cx="60" cy="88" r="1.500" fill="#ff9db8"/>',
    chapeau: '<path d="M26 84Q40 10 72 26 58 38 74 84Z" fill="#3d2a66"/><ellipse cx="50" cy="86" rx="44" ry="9" fill="#3d2a66"/><path d="M28 74q22 8 44 0l2 8q-24 9-48 0Z" fill="#f2c14e"/>',
    flamme: '<path d="M6 60Q30 22 96 56 40 96 6 60Z" fill="#f2733a"/><path d="M10 60Q32 38 74 57 36 82 10 60Z" fill="#ffb52e"/><path d="M12 60q16-10 38-2-20 12-38 2Z" fill="#fff3a8"/>',
    verre: '<path d="M30 30h40l-6 64H36Z" fill="#e9f8ff" stroke="#7cc8f2" stroke-width="3" stroke-linejoin="round"/><path d="M32.500 48h35l-4.300 44H36.800Z" fill="#6cc4f5"/><path d="M40 54l2 30" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".7"/>',
    cadeau: '<rect x="18" y="48" width="64" height="46" rx="5" fill="#e8504a"/><rect x="14" y="38" width="72" height="16" rx="5" fill="#f2655c"/><rect x="43" y="38" width="14" height="56" fill="#f2c14e"/><path d="M50 38Q30 10 24 28q0 10 26 10ZM50 38Q70 10 76 28q0 10-26 10Z" fill="#f2c14e"/>',
    fleur: '<path d="M50 96V52" stroke="#4aa55a" stroke-width="5" stroke-linecap="round"/><path d="M50 78q-18-2-20-16 18 0 20 16ZM50 84q16-4 20-18-16 2-20 18Z" fill="#5fb760"/><g fill="#ff8fb3"><circle cx="50" cy="20" r="11"/><circle cx="66" cy="32" r="11"/><circle cx="60" cy="50" r="11"/><circle cx="40" cy="50" r="11"/><circle cx="34" cy="32" r="11"/></g><circle cx="50" cy="36" r="9" fill="#ffd447"/>',
    biscotte: '<path d="M22 44q0-12 12-12h34q12 0 12 12v10l-9 2 3 9-8 3 2 10-7 6H34q-12 0-12-12Z" fill="#e2a85a" stroke="#b9732a" stroke-width="4" stroke-linejoin="round"/><circle cx="38" cy="50" r="2.500" fill="#b9732a"/><circle cx="52" cy="62" r="2.500" fill="#b9732a"/><circle cx="40" cy="72" r="2.500" fill="#b9732a"/><circle cx="58" cy="46" r="2.500" fill="#b9732a"/>',
    lampe: '<circle cx="50" cy="60" r="46" fill="#fff3a8" opacity=".45"/><circle cx="50" cy="60" r="30" fill="#fff3a8" opacity=".5"/><path d="M40 28q10-14 20 0" fill="none" stroke="#5b3a22" stroke-width="4" stroke-linecap="round"/><rect x="34" y="28" width="32" height="8" rx="3" fill="#5b3a22"/><rect x="36" y="36" width="28" height="46" rx="6" fill="#ffe27a" stroke="#5b3a22" stroke-width="3"/><path d="M50 48q8 10 0 20-8-10 0-20Z" fill="#f2733a"/><rect x="30" y="82" width="40" height="10" rx="3" fill="#5b3a22"/>',
    lit: '<rect x="2" y="40" width="9" height="56" rx="4" fill="#8a5a36"/><rect x="89" y="58" width="9" height="38" rx="4" fill="#8a5a36"/><rect x="6" y="66" width="88" height="22" rx="5" fill="#f3eff7"/><rect x="26" y="62" width="70" height="28" rx="8" fill="#6c8fd6"/><path d="M26 70h70" stroke="#fff" stroke-width="5"/><circle cx="44" cy="80" r="3" fill="#ffd447"/><circle cx="62" cy="82" r="3" fill="#ffd447"/><circle cx="80" cy="79" r="3" fill="#ffd447"/>',
    oreiller: '<rect x="10" y="50" width="40" height="22" rx="10" fill="#fff" stroke="#d8d2e0" stroke-width="2"/>',
    carte: '<path d="M14 30q6-8 14-2l50-6q8 2 8 10l-2 50q-4 8-12 4l-50 6q-8-2-8-10Z" fill="#f4e3b7" stroke="#b99a55" stroke-width="3" stroke-linejoin="round"/><path d="M28 74q4-18 16-14t12-14 12-8" fill="none" stroke="#8a5a36" stroke-width="3" stroke-dasharray="5 5" stroke-linecap="round"/><path d="M62 30l12 12M74 30 62 42" stroke="#e8504a" stroke-width="4.500" stroke-linecap="round"/><path d="M24 44l6-9 6 9Z" fill="#5fb760"/>',
    pelle: '<path d="M62 14 40 62" stroke="#8a5a36" stroke-width="7" stroke-linecap="round"/><path d="M54 10l16 8" stroke="#8a5a36" stroke-width="7" stroke-linecap="round"/><path d="M26 58l28 13-8 20q-12 8-22-2-8-10 2-31Z" fill="#98a3b3"/>',
    trou: '<ellipse cx="42" cy="88" rx="38" ry="10" fill="#5b3a22"/><ellipse cx="42" cy="90" rx="30" ry="6" fill="#3b2516"/><path d="M62 92q8-30 22-22 14 6 14 22Z" fill="#e9c98a"/><circle cx="80" cy="76" r="2" fill="#c9a35e"/><circle cx="88" cy="84" r="2" fill="#c9a35e"/>',
    coffre: '<rect x="12" y="52" width="76" height="42" rx="5" fill="#8a5a36"/><path d="M12 54q0-26 38-26t38 26Z" fill="#a06a3f"/><path d="M12 54h76M28 30v64M72 30v64" stroke="#f2c14e" stroke-width="5"/><rect x="43" y="48" width="14" height="16" rx="3" fill="#f2c14e"/><circle cx="50" cy="55" r="2.500" fill="#5b3a22"/>',
    coffreOuvert: '<path d="M14 54 8 22q40-22 84 0l-6 32Z" fill="#a06a3f"/><path d="M26 20l2 34M74 20l-2 34" stroke="#f2c14e" stroke-width="5"/><rect x="12" y="52" width="76" height="42" rx="5" fill="#8a5a36"/><rect x="16" y="52" width="68" height="9" fill="#3b2516"/><path d="M28 54v40M72 54v40" stroke="#f2c14e" stroke-width="5"/>',
    tresor: '<path d="M14 54 8 22q40-22 84 0l-6 32Z" fill="#a06a3f"/><path d="M26 20l2 34M74 20l-2 34" stroke="#f2c14e" stroke-width="5"/><g fill="#ffd447" stroke="#d99a1c" stroke-width="1.600"><circle cx="30" cy="50" r="7"/><circle cx="44" cy="45" r="7"/><circle cx="58" cy="48" r="7"/><circle cx="70" cy="50" r="7"/><circle cx="38" cy="53" r="7"/><circle cx="52" cy="54" r="7"/><circle cx="64" cy="55" r="7"/></g><rect x="12" y="52" width="76" height="42" rx="5" fill="#8a5a36"/><path d="M28 54v40M72 54v40" stroke="#f2c14e" stroke-width="5"/><path d="M84 30l3 6 6 1-5 4 1 6-5-3M12 18l2 5 5 1-4 3" fill="none" stroke="#fff3a8" stroke-width="2.500" stroke-linecap="round"/>',
    ballon: '<circle cx="50" cy="62" r="34" fill="#e8504a"/><path d="M22 44q28 14 56 0M18 70q32-14 64 0" fill="none" stroke="#fff" stroke-width="4" opacity=".85"/><ellipse cx="38" cy="42" rx="8" ry="5" fill="#fff" opacity=".6" transform="rotate(-30 38 42)"/>',
    lettre: '<rect x="12" y="36" width="76" height="52" rx="5" fill="#fff" stroke="#b9b2c6" stroke-width="3"/><path d="M12 40l38 28 38-28" fill="none" stroke="#b9b2c6" stroke-width="3" stroke-linejoin="round"/><path d="M50 78q-12-8-8-14 4-4 8 2 4-6 8-2 4 6-8 14Z" fill="#e8504a"/>',
    dessin: '<rect x="14" y="16" width="72" height="78" rx="4" fill="#fff" stroke="#b9b2c6" stroke-width="3" transform="rotate(-4 50 55)"/><path d="M26 44h26m-9-9 9 9-9 9" fill="none" stroke="#e8504a" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/><path d="M66 28 54 50h24ZM66 44 52 68h28Z" fill="#3f8f6a"/><rect x="63" y="68" width="6" height="10" fill="#8a5a36"/>',
    panneau: '<rect x="46" y="40" width="8" height="56" fill="#8a5a36"/><path d="M14 20h56l18 14-18 14H14Z" fill="#e2a85a" stroke="#8a5a36" stroke-width="3.500" stroke-linejoin="round"/><path d="M28 34h34m-10-8 10 8-10 8" fill="none" stroke="#e8504a" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/>',
    sapin: '<rect x="44" y="82" width="12" height="16" fill="#8a5a36"/><path d="M50 0 72 34H62L82 62H68L92 88H8L32 62H18L38 34H28Z" fill="#3f8f6a"/><path d="M50 0 72 34H62L82 62H68L92 88H50Z" fill="#35795a"/>',
    arbre: '<path d="M43 98Q47 70 45 50h10q-2 20 2 48Z" fill="#8a5a36"/><circle cx="30" cy="42" r="22" fill="#5fae45"/><circle cx="70" cy="42" r="22" fill="#5fae45"/><circle cx="50" cy="24" r="24" fill="#6fbb52"/><circle cx="50" cy="50" r="18" fill="#6fbb52"/><circle cx="38" cy="22" r="9" fill="#8ed061"/>',
    nappe: '<path d="M6 80 22 60h56l16 20Z" fill="#fff" stroke="#e8504a" stroke-width="3" stroke-linejoin="round"/><path d="M18 66h64M12 73h76M36 60 28 80M50 60v20M64 60l8 20" stroke="#e8504a" stroke-width="2.500"/><path d="M30 60q0-16 14-16t14 16Z" fill="#c98b4a"/><path d="M32 46q12-14 24 0" fill="none" stroke="#8a5a36" stroke-width="3"/><rect x="62" y="56" width="16" height="9" rx="3" fill="#f0bf74"/><rect x="63" y="54" width="14" height="5" rx="2.500" fill="#e8504a"/><circle cx="24" cy="70" r="5" fill="#e8504a"/>',
    champignon: '<path d="M40 96q2-24 0-42h20q-2 18 0 42Z" fill="#fff4e2"/><path d="M4 58Q8 12 50 12t46 46Q50 46 4 58Z" fill="#e8504a"/><circle cx="30" cy="34" r="7" fill="#fff"/><circle cx="56" cy="26" r="6" fill="#fff"/><circle cx="74" cy="42" r="6" fill="#fff"/><circle cx="46" cy="44" r="4" fill="#fff"/>',
    feuille: '<path d="M10 96Q12 60 30 44" fill="none" stroke="#4aa55a" stroke-width="6" stroke-linecap="round"/><path d="M26 48Q40 6 94 20 86 64 26 48Z" fill="#6fbb52"/><path d="M28 47Q56 30 90 22" fill="none" stroke="#4aa55a" stroke-width="3" stroke-linecap="round"/>',
    huile: '<rect x="28" y="44" width="40" height="50" rx="8" fill="#f2c14e" stroke="#b9832a" stroke-width="3"/><path d="M40 44V34h16v10" fill="#98a3b3"/><path d="M50 34 82 20" stroke="#98a3b3" stroke-width="6" stroke-linecap="round"/><path d="M88 30q6 9 0 13-6-4 0-13Z" fill="#b9832a"/><rect x="36" y="58" width="24" height="16" rx="3" fill="#fff4e2"/>',
    notes: '<g fill="' + ENCRE + '"><ellipse cx="22" cy="72" rx="9" ry="7"/><rect x="28" y="30" width="4" height="42"/><path d="M28 30l24-8v8l-24 8Z"/><ellipse cx="46" cy="64" rx="9" ry="7"/><rect x="52" y="22" width="4" height="42"/><ellipse cx="78" cy="48" rx="8" ry="6"/><rect x="83" y="14" width="3.500" height="34"/><path d="M83 14q12 2 10 14-2-6-10-6Z"/></g>',
    marmite: '<path d="M30 30q-6-8 0-16M50 28q-6-8 0-16M70 30q-6-8 0-16" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".85"/><ellipse cx="50" cy="46" rx="38" ry="9" fill="#e8504a"/><path d="M12 46h76v26q0 22-38 22T12 72Z" fill="#3a3a48"/><ellipse cx="50" cy="46" rx="38" ry="9" fill="#f2733a"/><path d="M12 54Q0 54 4 66M88 54q12 0 8 12" fill="none" stroke="#3a3a48" stroke-width="5" stroke-linecap="round"/><circle cx="38" cy="45" r="3" fill="#e8504a"/><circle cx="58" cy="47" r="3" fill="#e8504a"/>',
    cle: '<circle cx="30" cy="50" r="18" fill="none" stroke="#f2c14e" stroke-width="9"/><path d="M48 50h42M76 50v16M88 50v12" stroke="#f2c14e" stroke-width="9" stroke-linecap="round"/><path d="M20 40a14 14 0 0 1 12-6" fill="none" stroke="#fff3a8" stroke-width="3" stroke-linecap="round"/>',
    collier: '<path d="M14 30q36 60 72 0" fill="none" stroke="#8a5a36" stroke-width="2.500"/><g fill="#ffd9e2" stroke="#e79aa5" stroke-width="2"><circle cx="22" cy="42" r="7"/><circle cx="34" cy="54" r="7"/><circle cx="66" cy="54" r="7"/><circle cx="78" cy="42" r="7"/></g><path d="M50 76q-14-6-12-18 12-8 24 0 2 12-12 18Z" fill="#fff4e2" stroke="#e2a85a" stroke-width="2.500"/><path d="M50 74V58M44 71l-3-11M56 71l3-11" stroke="#e2a85a" stroke-width="2"/>',
    chaussettes: '<path d="M18 20h22v44l14 12q4 10-6 14H34q-16-4-16-20Z" fill="#fff" stroke="#3b4a6b" stroke-width="3" stroke-linejoin="round"/><path d="M19 32h20M19 46h20M19 60h21" stroke="#e8504a" stroke-width="7"/><path d="M56 26h22v44l12 10q4 10-6 12H70q-14-4-14-18Z" fill="#fff" stroke="#3b4a6b" stroke-width="3" stroke-linejoin="round"/><path d="M57 38h20M57 52h20M57 66h21" stroke="#4fa6c8" stroke-width="7"/>',
    doudou: '<path d="M38 36Q30 4 42 6q6 4 4 28ZM62 36Q70 4 58 6q-6 4-4 28Z" fill="#c9b6e8"/><ellipse cx="50" cy="74" rx="20" ry="20" fill="#c9b6e8"/><ellipse cx="50" cy="78" rx="10" ry="11" fill="#fff"/><circle cx="50" cy="46" r="18" fill="#c9b6e8"/><ellipse cx="34" cy="92" rx="9" ry="5" fill="#b29bd9"/><ellipse cx="66" cy="92" rx="9" ry="5" fill="#b29bd9"/><circle cx="44" cy="44" r="2.600" fill="' + ENCRE + '"/><circle cx="56" cy="44" r="2.600" fill="' + ENCRE + '"/><path d="M47 52q3 3 6 0" fill="none" stroke="' + ENCRE + '" stroke-width="1.800" stroke-linecap="round"/><circle cx="50" cy="49" r="2" fill="#ff8fb3"/>',
    orage: '<g fill="#5a5f78"><circle cx="30" cy="40" r="20"/><circle cx="54" cy="30" r="24"/><circle cx="76" cy="42" r="18"/><rect x="14" y="40" width="78" height="20" rx="10"/></g><path d="M52 56 38 78h10l-6 20 22-28H54l8-14Z" fill="#ffd447" stroke="#f2a23a" stroke-width="2" stroke-linejoin="round"/>',
    rocher: '<path d="M6 96Q0 60 22 40q14-22 40-12 26 4 30 34 8 20-2 34Z" fill="#98a3b3"/><path d="M22 40q14-22 40-12-18 2-26 16-10 2-14-4Z" fill="#b4bfcd"/><path d="M30 70q8-4 14 2M62 56q8-2 12 4" fill="none" stroke="#7d8796" stroke-width="3" stroke-linecap="round"/>',
    panier: '<path d="M22 54q28-48 56 0" fill="none" stroke="#8a5a36" stroke-width="6" stroke-linecap="round"/><path d="M12 54h76l-8 36q-2 6-8 6H28q-6 0-8-6Z" fill="#c98b4a"/><path d="M15 66h70M18 78h64M32 54l4 42M50 54v42M68 54l-4 42" stroke="#a06a3f" stroke-width="3"/><ellipse cx="50" cy="54" rx="38" ry="6" fill="#5b3a22"/>',
    fraises: '<g><path d="M30 60q-16 0-14 14 4 18 16 20 12-2 16-20 2-14-14-14Z" fill="#e8504a"/><path d="M22 60l10-8 10 8-10 5Z" fill="#4aa55a"/><path d="M66 50q-16 0-14 14 4 18 16 20 12-2 16-20 2-14-14-14Z" fill="#f2655c"/><path d="M58 50l10-8 10 8-10 5Z" fill="#4aa55a"/><g fill="#ffe27a"><circle cx="26" cy="72" r="1.600"/><circle cx="36" cy="70" r="1.600"/><circle cx="31" cy="82" r="1.600"/><circle cx="62" cy="62" r="1.600"/><circle cx="72" cy="60" r="1.600"/><circle cx="67" cy="72" r="1.600"/></g></g>',
    cailloux: '<g fill="#fff" stroke="#c9c4d4" stroke-width="2"><ellipse cx="14" cy="90" rx="9" ry="6"/><ellipse cx="38" cy="82" rx="8" ry="5.500"/><ellipse cx="60" cy="88" rx="8" ry="5.500"/><ellipse cx="82" cy="78" rx="7" ry="5"/></g>',
    arcenciel: '<g fill="none" stroke-width="7"><path d="M6 92a44 44 0 0 1 88 0" stroke="#e8504a"/><path d="M13 92a37 37 0 0 1 74 0" stroke="#ffb52e"/><path d="M20 92a30 30 0 0 1 60 0" stroke="#ffe27a"/><path d="M27 92a23 23 0 0 1 46 0" stroke="#5fb760"/><path d="M34 92a16 16 0 0 1 32 0" stroke="#4fa6c8"/></g>',
    filante: '<path d="M8 86Q40 60 70 36" fill="none" stroke="#fff3a8" stroke-width="5" stroke-linecap="round" opacity=".7"/><path d="M22 90Q48 66 72 44" fill="none" stroke="#fff3a8" stroke-width="3" stroke-linecap="round" opacity=".5"/>' + etoile(76, 30, 18, '#ffd447'),
    zzz: '<g fill="none" stroke="#5b6fb0" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"><path d="M12 62h22L12 90h22"/><path d="M44 36h18L44 58h18"/><path d="M70 14h14L70 30h14"/></g>',
    coeur: '<path d="M50 90Q8 58 14 32q6-20 24-12 8 4 12 12 4-8 12-12 18-8 24 12 6 26-36 58Z" fill="#e8504a"/><ellipse cx="32" cy="36" rx="7" ry="5" fill="#fff" opacity=".5" transform="rotate(-30 32 36)"/>',
    quoi: '<path d="M50 6Q94 6 94 42q0 34-40 36L36 96l2-20Q6 70 6 42 6 6 50 6Z" fill="#fff" stroke="' + ENCRE + '" stroke-width="3.500" stroke-linejoin="round"/><path d="M36 32q2-14 16-13 13 2 12 13-1 8-12 11v7" fill="none" stroke="#7b4bb8" stroke-width="7" stroke-linecap="round"/><circle cx="52" cy="62" r="4.500" fill="#7b4bb8"/>',
    vent: '<g fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".9"><path d="M6 36h56q14 0 12-12-2-8-10-6"/><path d="M14 56h70q12 0 10 10-2 8-10 6"/><path d="M4 76h40"/></g>',
    fusee: '<path d="M30 70 14 92l22-6ZM70 70l16 22-22-6Z" fill="#e8504a"/><path d="M50 4Q76 30 70 84H30Q24 30 50 4Z" fill="#fff" stroke="#b9b2c6" stroke-width="2.500"/><path d="M50 4q13 13 18 30H32Q37 17 50 4Z" fill="#e8504a"/><circle cx="50" cy="52" r="10" fill="#7cc8f2" stroke="#4f5d6e" stroke-width="3"/><path d="M40 84q10 22 20 0Z" fill="#ffb52e"/>',
    cabane: '<rect x="14" y="48" width="72" height="48" fill="#c98b4a"/><path d="M14 60h72M14 72h72M14 84h72" stroke="#a06a3f" stroke-width="2.500"/><path d="M4 52 50 12l46 40Z" fill="#e8504a"/><rect x="40" y="64" width="20" height="32" rx="3" fill="#5b3a22"/><circle cx="55" cy="81" r="2" fill="#f2c14e"/>',
    etoile: etoile(50, 52, 44, '#ffd447') + '<path d="M40 40q4-10 12-12" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".8"/>',
    plume: '<path d="M20 92Q30 50 78 10q10 30-14 56-16 16-40 20Z" fill="#7b4bb8"/><path d="M20 92Q44 56 76 14" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round"/><path d="M40 62l-14 2M52 48l-16-2M62 36l-12-4M48 70l14 6M58 56l14 4" stroke="#5c3596" stroke-width="2.500" stroke-linecap="round"/><path d="M20 92l-6 6" stroke="' + ENCRE + '" stroke-width="4" stroke-linecap="round"/>'
  };

  /* ---------- Les lieux (cadre 400 x 300) ---------- */
  var CIELS = { jour: ['#8fd3f0', '#d5f0f8'], soir: ['#f7a46b', '#ffd9a8'], nuit: ['#1d2452', '#3a3f7c'], pluie: ['#8e9ab0', '#c3cbd8'] };
  function ciel(c, h) {
    var k = CIELS[c] || CIELS.jour, s = '<rect width="400" height="' + h + '" fill="' + k[0] + '"/><rect y="' + (h * .55) + '" width="400" height="' + (h * .45) + '" fill="' + k[1] + '" opacity=".7"/>', i, r = 7;
    if (c === 'nuit') { for (i = 0; i < 16; i++) { r = (r * 73 + 17) % 199; s += '<circle cx="' + (r * 2 + 4) + '" cy="' + ((r * 37) % Math.round(h * .8) + 6) + '" r="' + (1 + r % 2) + '" fill="#fff" opacity=".9"/>'; } s += '<circle cx="336" cy="46" r="24" fill="#fff8d6"/><circle cx="326" cy="40" r="22" fill="' + k[0] + '"/>'; }
    else if (c === 'soir') s += '<circle cx="330" cy="' + (h * .82) + '" r="34" fill="#ffe27a"/>';
    else if (c === 'pluie') s += '<g fill="#6a758c"><circle cx="70" cy="34" r="26"/><circle cx="110" cy="26" r="30"/><circle cx="150" cy="38" r="24"/><circle cx="270" cy="30" r="28"/><circle cx="312" cy="22" r="32"/><circle cx="352" cy="36" r="24"/></g>';
    else s += '<circle cx="340" cy="44" r="26" fill="#fff3a8"/><g fill="#fff" opacity=".9"><ellipse cx="90" cy="48" rx="42" ry="13"/><ellipse cx="76" cy="38" rx="22" ry="13"/><ellipse cx="108" cy="34" rx="26" ry="16"/><ellipse cx="236" cy="78" rx="34" ry="10"/><ellipse cx="248" cy="68" rx="20" ry="12"/></g>';
    return s;
  }
  var touffes = function (y, c) { var s = '', x; for (x = 14; x < 400; x += 53) s += '<path d="M' + x + ' ' + (y + (x % 3) * 12) + 'q-2-12-8-16 8 2 10 16ZM' + (x + 4) + ' ' + (y + (x % 3) * 12) + 'q4-12 10-14-6 6-6 14Z" fill="' + c + '"/>'; return s; };
  var L = {
    jardin: function (c) {
      return ciel(c, 230) + '<path d="M0 190Q100 150 210 182T400 168V300H0Z" fill="#a5dc8a"/><path d="M0 214Q120 196 240 212T400 204V300H0Z" fill="#86cc6c"/>' +
        '<g fill="#fff4e2" stroke="#d9c79a" stroke-width="2"><path d="M8 216v-34l8-9 8 9v34ZM40 216v-34l8-9 8 9v34ZM344 214v-34l8-9 8 9v34ZM376 214v-34l8-9 8 9v34Z"/><rect x="0" y="190" width="64" height="7"/><rect x="336" y="188" width="64" height="7"/></g>' +
        touffes(250, '#5fae45') + '<g><circle cx="92" cy="226" r="6" fill="#ff8fb3"/><circle cx="92" cy="226" r="2.400" fill="#ffd447"/><circle cx="300" cy="222" r="6" fill="#fff"/><circle cx="300" cy="222" r="2.400" fill="#ffd447"/><circle cx="196" cy="284" r="6" fill="#ffd447"/><circle cx="196" cy="284" r="2.400" fill="#f2733a"/></g>';
    },
    foret: function (c) {
      var s = ciel(c, 220) + '<path d="M0 170Q80 130 170 160T400 150V300H0Z" fill="#7fc49a"/>', x;
      for (x = 10; x < 400; x += 62) s += '<path d="M' + x + ' 96l26 86h-52Z" fill="#3f8f6a"/><path d="M' + (x + 30) + ' 116l22 70h-44Z" fill="#35795a"/>';
      return s + '<path d="M0 206Q140 190 260 204T400 198V300H0Z" fill="#6dbb58"/><path d="M150 300Q190 250 180 214h40q-6 40 50 86Z" fill="#e6d5a4"/>' +
        '<rect x="22" y="60" width="26" height="170" fill="#8a5a36"/><circle cx="35" cy="56" r="46" fill="#4fa24a"/><circle cx="8" cy="84" r="30" fill="#5fae45"/><circle cx="66" cy="80" r="28" fill="#5fae45"/>' +
        '<rect x="352" y="80" width="24" height="150" fill="#7a4e2e"/><circle cx="364" cy="70" r="44" fill="#5fae45"/><circle cx="394" cy="100" r="28" fill="#4fa24a"/>' + touffes(252, '#4f9a44');
    },
    riviere: function (c) {
      return ciel(c, 200) + '<path d="M0 160Q110 128 230 152T400 140V300H0Z" fill="#a5dc8a"/><path d="M0 196Q200 176 400 192V300H0Z" fill="#86cc6c"/>' +
        '<path d="M0 262Q120 236 240 256T400 244V300H0Z" fill="#6cc4f5"/><path d="M30 280q20-8 40 0M150 286q20-8 40 0M280 276q20-8 40 0" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".8"/>' +
        '<path d="M368 252V206M378 250V196M388 252V212" stroke="#4f9a44" stroke-width="4" stroke-linecap="round"/><ellipse cx="378" cy="194" rx="4.500" ry="11" fill="#8a5a36"/><ellipse cx="368" cy="204" rx="4" ry="10" fill="#8a5a36"/>' +
        '<path d="M20 200 34 150l14 50Z" fill="#3f8f6a"/><rect x="31" y="198" width="6" height="12" fill="#8a5a36"/>' + touffes(214, '#5fae45');
    },
    chateau: function (c) {
      return ciel(c, 230) + '<path d="M0 188Q130 164 250 184T400 174V300H0Z" fill="#a5dc8a"/>' +
        '<g fill="#cfd5e2"><rect x="218" y="96" width="120" height="100"/><rect x="198" y="60" width="38" height="140"/><rect x="320" y="60" width="38" height="140"/><path d="M198 60v-12h8v6h7v-6h8v6h7v-6h8v12ZM320 60v-12h8v6h7v-6h8v6h7v-6h8v12ZM236 96V86h10v5h10v-5h10v5h10v-5h10v5h10v-5h10v5h14v5Z"/></g>' +
        '<path d="M262 196v-36q16-22 32 0v36Z" fill="#6f4526"/><rect x="210" y="92" width="14" height="20" rx="7" fill="#4f5d6e"/><rect x="332" y="92" width="14" height="20" rx="7" fill="#4f5d6e"/><rect x="271" y="112" width="14" height="20" rx="7" fill="#4f5d6e"/>' +
        '<path d="M217 48V22M339 48V22" stroke="#6b7a8c" stroke-width="3"/><path d="M217 22l20 7-20 7ZM339 22l20 7-20 7Z" fill="#e8504a"/>' +
        '<path d="M0 214Q140 196 260 210T400 204V300H0Z" fill="#86cc6c"/><path d="M190 300Q250 250 262 196h32q0 50 40 104Z" fill="#e6d5a4"/>' + touffes(254, '#5fae45');
    },
    ile: function (c) {
      return ciel(c, 190) + '<rect y="176" width="400" height="124" fill="#4fb6e8"/><path d="M0 190h400" stroke="#fff" stroke-width="2" opacity=".5"/><path d="M40 206q16-6 32 0M300 200q16-6 32 0" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".8"/>' +
        '<path d="M-10 300Q30 200 200 204T410 300Z" fill="#f4dc9a"/><path d="M-10 300Q60 236 200 238T410 300Z" fill="#f9e7b4"/>' +
        '<path d="M330 236Q318 160 338 96" fill="none" stroke="#a06a3f" stroke-width="12" stroke-linecap="round"/><g fill="#4aa55a"><path d="M338 96Q300 70 268 96q40-8 70 0ZM338 96q-20-40-62-34 40 6 62 34ZM338 96q10-44 52-40-34 8-52 40ZM338 96q40-22 64 10-36-14-64-10ZM338 96q6 30-10 54 0-30 10-54Z"/></g><circle cx="332" cy="102" r="6" fill="#8a5a36"/><circle cx="344" cy="104" r="6" fill="#8a5a36"/>' +
        '<path d="M60 270q6-8 12 0M110 286q6-8 12 0" fill="none" stroke="#e2a85a" stroke-width="3" stroke-linecap="round"/>';
    },
    bateau: function (c) {
      return ciel(c, 200) + '<rect y="150" width="400" height="80" fill="#4fb6e8"/><path d="M20 168q16-6 32 0M330 176q16-6 32 0M150 162q16-6 32 0" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".8"/>' +
        '<rect x="188" y="0" width="14" height="216" fill="#8a5a36"/><path d="M204 14Q300 60 304 150H204Z" fill="#fff4e2"/><path d="M204 60h70M204 104h94" stroke="#e8504a" stroke-width="8" opacity=".85"/><path d="M188 2 150 12l38 12Z" fill="#2c2c3a"/>' +
        '<rect y="210" width="400" height="90" fill="#c98b4a"/><path d="M0 232h400M0 256h400M0 280h400M70 210v22M190 232v24M300 210v22M120 256v24M250 256v24M40 280v20M330 280v20" stroke="#a06a3f" stroke-width="2.500"/>' +
        '<rect y="178" width="400" height="9" fill="#8a5a36"/><g fill="#8a5a36"><rect x="16" y="184" width="8" height="28"/><rect x="96" y="184" width="8" height="28"/><rect x="296" y="184" width="8" height="28"/><rect x="376" y="184" width="8" height="28"/></g>';
    },
    montagne: function (c) {
      return ciel(c, 220) + '<path d="M-20 220 90 70l70 90 60-70 120 130Z" fill="#aab8d6"/><path d="M90 70 60 112l18-8 14 12 12-14 16 8ZM220 90l-22 30 16-6 10 10 10-12 14 6Z" fill="#fff"/>' +
        '<path d="M0 204Q120 180 240 198T400 190V300H0Z" fill="#eef5ff"/><path d="M0 244Q160 224 400 240V300H0Z" fill="#fff"/>' +
        '<g transform="translate(330 120) scale(1.100)"><rect x="-5" y="82" width="10" height="14" fill="#8a5a36"/><path d="M0 10 20 42H12L28 66H18L36 88H-36L-18 66H-28L-12 42H-20Z" fill="#3f8f6a"/><path d="M0 10 10 26 4 23 0 29-4 23-10 26ZM-20 42h12l-6-10ZM20 42H8l6-10Z" fill="#fff"/></g>' +
        '<g fill="#fff"><circle cx="50" cy="40" r="3"/><circle cx="130" cy="24" r="2.500"/><circle cx="250" cy="50" r="3"/><circle cx="300" cy="150" r="2.500"/><circle cx="170" cy="130" r="2.500"/><circle cx="26" cy="140" r="3"/></g>';
    },
    grotte: function () {
      return '<rect width="400" height="300" fill="#5b4a44"/><path d="M250 210V110q0-70 60-70t60 70v100Z" fill="#dfeaf7"/><path d="M250 210v-30q60-20 120 0v30Z" fill="#fff"/><g fill="#fff"><circle cx="280" cy="90" r="3"/><circle cx="330" cy="120" r="3"/><circle cx="300" cy="150" r="2.500"/><circle cx="346" cy="74" r="2.500"/></g>' +
        '<path d="M0 0h400v40q-30 14-50-6-24 30-56 2-30 26-60-4-34 28-70 0-30 24-64-2-40 30-100 0Z" fill="#46383a"/><path d="M0 210Q200 194 400 210V300H0Z" fill="#7a655c"/><path d="M40 250q20-8 40 0M220 270q20-8 40 0M320 244q14-6 28 0" fill="none" stroke="#5b4a44" stroke-width="3" stroke-linecap="round"/>';
    },
    maison: function (c) {
      var k = CIELS[c] || CIELS.jour;
      return '<rect width="400" height="216" fill="#ffe3c2"/><g fill="#ffd2a3">' + [30, 110, 190, 270, 350].map(function (x, i) { return '<circle cx="' + x + '" cy="' + (30 + (i % 2) * 40) + '" r="5"/><circle cx="' + (x - 20) + '" cy="' + (110 + (i % 2) * 40) + '" r="5"/><circle cx="' + x + '" cy="' + (180 - (i % 2) * 20) + '" r="5"/>'; }).join('') + '</g>' +
        '<rect x="262" y="34" width="100" height="92" rx="6" fill="' + k[0] + '" stroke="#fff" stroke-width="8"/><path d="M312 34v92M262 80h100" stroke="#fff" stroke-width="6"/>' + (c === 'nuit' ? '<circle cx="338" cy="58" r="10" fill="#fff8d6"/>' : '<circle cx="338" cy="58" r="11" fill="#fff3a8"/>') +
        '<path d="M250 34h124" stroke="#e8504a" stroke-width="10" stroke-linecap="round"/><rect x="34" y="40" width="56" height="44" rx="4" fill="#fff" stroke="#c98b4a" stroke-width="6"/><path d="M40 76l14-16 10 10 8-6 12 12Z" fill="#86cc6c"/><circle cx="74" cy="54" r="5" fill="#ffd447"/>' +
        '<rect y="210" width="400" height="90" fill="#d9a877"/><rect y="210" width="400" height="8" fill="#b9834f"/><path d="M0 244h400M0 272h400M90 218v26M240 218v26M160 244v28M330 244v28M60 272v28M280 272v28" stroke="#c49160" stroke-width="2.500"/>';
    },
    chambre: function (c) {
      var k = CIELS[c] || CIELS.jour, n = c === 'nuit';
      return '<rect width="400" height="216" fill="' + (n ? '#56608f' : '#cfe3f7') + '"/><g fill="' + (n ? '#6570a0' : '#b9d4ef') + '">' + [40, 130, 220, 380].map(function (x, i) { return etoile(x, 40 + (i % 2) * 70, 9, n ? '#6570a0' : '#b9d4ef') + etoile(x - 30, 150 - (i % 2) * 40, 7, n ? '#6570a0' : '#b9d4ef'); }).join('') + '</g>' +
        '<rect x="270" y="30" width="96" height="96" rx="48" fill="' + k[0] + '" stroke="#fff" stroke-width="8"/>' + (n ? '<circle cx="330" cy="66" r="14" fill="#fff8d6"/><circle cx="324" cy="62" r="13" fill="' + k[0] + '"/><circle cx="296" cy="60" r="2" fill="#fff"/><circle cx="308" cy="96" r="2" fill="#fff"/>' : '<circle cx="332" cy="62" r="13" fill="#fff3a8"/>') + '<path d="M318 30v96M270 78h96" stroke="#fff" stroke-width="6"/>' +
        '<rect y="210" width="400" height="90" fill="' + (n ? '#7a6a8f' : '#d9a877') + '"/><rect y="210" width="400" height="8" fill="' + (n ? '#5c4f72' : '#b9834f') + '"/><ellipse cx="200" cy="268" rx="150" ry="22" fill="' + (n ? '#8f4f66' : '#f2867c') + '"/><ellipse cx="200" cy="268" rx="120" ry="15" fill="none" stroke="#fff" stroke-width="3" stroke-dasharray="8 8" opacity=".7"/>';
    },
    toit: function (c) {
      var s = ciel(c || 'nuit', 300) + '<g fill="#2b3160">', x;
      [[10, 190, 60], [80, 170, 50], [300, 180, 46], [350, 160, 60]].forEach(function (b) { s += '<rect x="' + b[0] + '" y="' + b[1] + '" width="' + b[2] + '" height="130"/><path d="M' + (b[0] - 6) + ' ' + b[1] + 'l' + (b[2] / 2 + 6) + '-30 ' + (b[2] / 2 + 6) + ' 30Z"/><rect x="' + (b[0] + 12) + '" y="' + (b[1] + 20) + '" width="10" height="12" fill="#ffe27a"/>'; });
      s += '</g><path d="M-10 300 60 212h280l70 88Z" fill="#c9503f"/>';
      for (x = 40; x < 380; x += 34) s += '<path d="M' + x + ' 236q17 14 34 0M' + (x - 17) + ' 262q17 14 34 0M' + x + ' 286q17 14 34 0" fill="none" stroke="#a63c2e" stroke-width="3"/>';
      return s + '<rect x="52" y="206" width="296" height="12" rx="6" fill="#a63c2e"/><rect x="60" y="150" width="34" height="62" fill="#b9834f"/><rect x="54" y="142" width="46" height="12" rx="3" fill="#8a5a36"/>';
    },
    lune: function () {
      var s = '<rect width="400" height="300" fill="#141a3c"/>', i, r = 11;
      for (i = 0; i < 22; i++) { r = (r * 73 + 17) % 199; s += '<circle cx="' + (r * 2 + 3) + '" cy="' + ((r * 37) % 180 + 6) + '" r="' + (1 + r % 2) + '" fill="#fff" opacity=".9"/>'; }
      return s + '<circle cx="70" cy="60" r="30" fill="#4fa6c8"/><path d="M52 44q12-8 22 0 2 10-8 12-12 0-14-12ZM70 70q12-4 20 4-8 14-20 10Z" fill="#6fbb52"/>' +
        '<path d="M0 214Q200 180 400 214V300H0Z" fill="#c9cfdc"/><path d="M0 250Q200 226 400 250V300H0Z" fill="#dfe4ee"/>' +
        '<g fill="#a9b1c4"><ellipse cx="70" cy="226" rx="26" ry="7"/><ellipse cx="318" cy="222" rx="20" ry="6"/><ellipse cx="210" cy="284" rx="30" ry="8"/><ellipse cx="364" cy="276" rx="18" ry="5"/><ellipse cx="30" cy="278" rx="14" ry="4"/></g>';
    }
  };

  /* ---------- Assemblage ---------- */
  var svg = function (boite, dedans, classe) { return '<svg class="dessin' + (classe ? ' ' + classe : '') + '" viewBox="' + boite + '" aria-hidden="true" focusable="false">' + dedans + '</svg>'; };
  function corps(q, h, o) { return (P[q] || P.ours)(h || 'neutre', o); }
  function poser(dedans, x, y, t, miroir) { t = t || 1; return '<g transform="translate(' + (x + (miroir ? 50 : -50) * t) + ' ' + (y - 100 * t) + ') scale(' + (miroir ? -t : t) + ' ' + t + ')">' + dedans + '</g>'; }
  var PLUIE = (function () { var s = '<g stroke="#dfeaf7" stroke-width="3" stroke-linecap="round" opacity=".8">', x, y; for (y = 50; y < 300; y += 62) for (x = 18 + (y % 40); x < 400; x += 46) s += '<path d="M' + x + ' ' + y + 'l-6 16"/>'; return s + '</g>'; })();

  // Une scène : { l: lieu, c: ciel, o: [[objet, x, y, taille, devant]], a: [[personnage, x, y, taille, humeur, miroir, option]] }
  function scene(s) {
    var d = (L[s.l] || L.jardin)(s.c), fin = '';
    if (s.c === 'nuit' && s.l !== 'toit' && s.l !== 'lune') d += '<rect width="400" height="300" fill="#1a2250" opacity=".3"/>';
    (s.o || []).forEach(function (o) { var g = poser(O[o[0]] || '', o[1], o[2], o[3]); if (o[4]) fin += g; else d += g; });
    (s.a || []).forEach(function (a) {
      var t = a[3] || 1.4;
      d += '<ellipse cx="' + a[1] + '" cy="' + (a[2] - 2 * t) + '" rx="' + (30 * t) + '" ry="' + (5 * t) + '" fill="#000" opacity=".13"/>' + poser(corps(a[0], a[4], a[6]), a[1], a[2], t, a[5]);
    });
    d += fin; if (s.c === 'pluie') d += PLUIE;
    return '<svg class="dessin image" viewBox="0 0 400 300" preserveAspectRatio="xMidYMid slice" aria-hidden="true" focusable="false">' + d + '</svg>';
  }

  var api = {
    perso: function (q, h, o) { return svg('0 0 100 100', corps(q, h, o)); },
    tete: function (q, h, o) { return svg(q === 'escargot' ? '0 24 60 60' : q === 'crabe' ? '8 14 84 84' : q === 'chouette' ? '10 6 80 80' : '14 -4 72 72', corps(q, h, o)); },
    objet: function (o) { return svg('0 0 100 100', O[o] || ''); },
    scene: scene,
    lieu: function (l, c) { return scene({ l: l, c: c }); },
    listes: { persos: Object.keys(P), objets: Object.keys(O), lieux: Object.keys(L), humeurs: ['joie', 'triste', 'peur', 'colere', 'surprise', 'dodo', 'neutre'] }
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else window.Dessins = api;
})();
