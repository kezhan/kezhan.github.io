// La ville des métiers : tous les dessins du jeu, en SVG. Chaque fonction rend le contenu d'un dessin ;
// Dessin.art('o:truelle') l'emballe dans un <svg>. Lu par le jeu et par verifier.js (qui vérifie que chaque dessin demandé existe).
(function (racine) {
  'use strict';
  var E = '#2b2140';
  function svg(vb, corps, cls) {
    return '<svg class="d ' + (cls || '') + '" viewBox="' + vb + '" aria-hidden="true" focusable="false" stroke="' + E +
      '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round" fill="none">' + corps + '</svg>';
  }
  // un trait épais de couleur, cerné d'encre
  function trait(d, c, w) { return '<path d="' + d + '" stroke-width="' + (w + 5) + '"/><path d="' + d + '" stroke="' + c + '" stroke-width="' + w + '"/>'; }
  function g(t, corps, cls) { return '<g' + (cls ? ' class="' + cls + '"' : '') + ' transform="' + t + '">' + corps + '</g>'; }

  /* ───────────── les outils et objets (100 × 100) ───────────── */
  var O = {
    pelle: trait('M10 90 L56 44', '#c98b52', 6) + '<rect x="46" y="10" width="42" height="36" rx="7" fill="#e6c08c" transform="rotate(45 67 28)"/>' +
      '<ellipse cx="67" cy="29" rx="17" ry="10" fill="#e8a54b" transform="rotate(-45 67 29)"/><path d="M60 30l6-6M67 36l6-6M55 25l5-5" stroke-width="2.4"/>',
    pain: '<path d="M14 78 Q6 66 20 56 L66 16 Q80 8 88 20 Q94 30 82 40 L36 82 Q24 90 14 78Z" fill="#e8a54b"/><path d="M30 60l10 8M44 48l10 8M58 36l10 8M72 24l8 7" stroke="#b8742a"/>',
    banneton: '<path d="M12 46 H88 Q88 84 50 84 Q12 84 12 46Z" fill="#d9a766"/><path d="M16 58 H84 M22 70 H78" stroke="#a8743a"/><path d="M18 46 Q22 20 50 20 Q78 20 82 46Z" fill="#fff3d6"/><path d="M40 30 Q50 24 60 30" stroke="#d8c39a"/>',
    lance: trait('M6 70 Q20 92 40 74 L52 60', '#e2574c', 9) + '<path d="M48 64 L62 50 L72 60 L58 74Z" fill="#f2b632"/><path d="M62 50 L84 22 L96 34 L72 60Z" fill="#cfd6dd"/><path d="M90 24l6-6" stroke-width="5"/>' +
      '<path d="M70 44l8 8" stroke-width="2.4"/>',
    stetho: '<path d="M30 12 V40 Q30 58 46 58 Q62 58 62 40 V12" stroke-width="5"/><path d="M46 58 V70 Q46 88 62 88 Q76 88 76 74" stroke-width="5"/><circle cx="76" cy="64" r="11" fill="#cfd6dd"/><circle cx="76" cy="64" r="4" fill="#3aa7e8"/>' +
      '<circle cx="30" cy="11" r="4.5" fill="#3aa7e8"/><circle cx="62" cy="11" r="4.5" fill="#3aa7e8"/>',
    thermo: '<rect x="38" y="6" width="24" height="88" rx="12" fill="#fffaf0" transform="rotate(35 50 50)"/><rect x="42" y="18" width="16" height="34" rx="4" fill="#bfe6ff" transform="rotate(35 50 50)"/>' +
      '<circle cx="34" cy="73" r="5" fill="#ff6b5e"/><path d="M62 30l6 4M57 38l6 4M52 46l6 4" stroke-width="2.4"/>',
    otoscope: '<rect x="40" y="46" width="20" height="50" rx="8" fill="#4a4460" transform="rotate(-12 50 70)"/><path d="M26 22 H62 V48 H26Z" fill="#cfd6dd" transform="rotate(-12 44 35)"/>' +
      '<path d="M62 24 L92 22 L64 40Z" fill="#4a4460" transform="rotate(-12 44 35)"/><circle cx="40" cy="36" r="9" fill="#bfe6ff"/>',
    truelle: trait('M12 30 L34 52', '#c98b52', 9) + '<path d="M34 52 Q44 50 46 60" stroke-width="5"/><path d="M40 62 L62 44 L92 90Z" fill="#cfd6dd"/><path d="M56 60 L78 82" stroke="#fff" stroke-width="2.4"/>',
    niveau: '<rect x="4" y="34" width="92" height="30" rx="5" fill="#f2b632"/><rect x="36" y="40" width="28" height="18" rx="9" fill="#d7f5c9"/><circle cx="50" cy="49" r="5" fill="#fffaf0"/>' +
      '<path d="M44 40v18M56 40v18" stroke-width="2"/><circle cx="16" cy="49" r="5" fill="#fffaf0"/><circle cx="84" cy="49" r="5" fill="#fffaf0"/>',
    filplomb: '<rect x="22" y="6" width="56" height="12" rx="4" fill="#c98b52"/><path d="M50 18 V58" stroke-width="2.6"/><path d="M38 58 H62 L58 76 L50 96 L42 76Z" fill="#cfd6dd"/><path d="M40 66 H60" stroke-width="2.2"/>',
    sacoche: '<path d="M22 40 Q50 0 78 40" stroke-width="5"/><rect x="12" y="38" width="76" height="52" rx="10" fill="#c98b52"/><path d="M12 44 H88 V58 Q50 78 12 58Z" fill="#a8743a"/><rect x="42" y="58" width="16" height="12" rx="3" fill="#f2b632"/>' +
      '<rect x="56" y="24" width="26" height="18" rx="2" fill="#fffaf0" transform="rotate(12 69 33)"/>',
    lettre: '<rect x="8" y="24" width="84" height="56" rx="6" fill="#fffaf0"/><path d="M8 28 L50 58 L92 28"/><rect x="68" y="32" width="16" height="18" rx="2" fill="#ff6b5e"/><path d="M18 66 H44 M18 72 H36" stroke-width="2.4"/>',
    fourche: trait('M50 96 V44', '#c98b52', 6) + '<path d="M28 8 V34 Q28 44 50 44 Q72 44 72 34 V8 M50 8 V44" stroke-width="5" stroke="#8a93a0"/><path d="M28 8 V34 Q28 44 50 44 Q72 44 72 34 V8 M50 8 V44" stroke-width="1.5" stroke="' + E + '" opacity=".0"/>',
    tracteur: '<rect x="40" y="18" width="34" height="30" rx="4" fill="#bfe6ff"/><path d="M36 18 H78" stroke-width="5"/><path d="M8 46 H40 V40 H74 L78 68 H8Z" fill="#3dbb7d"/><rect x="12" y="30" width="6" height="16" fill="#4a4460"/>' +
      '<circle cx="68" cy="70" r="22" fill="#4a4460"/><circle cx="68" cy="70" r="9" fill="#f2b632"/><circle cx="24" cy="78" r="13" fill="#4a4460"/><circle cx="24" cy="78" r="5" fill="#f2b632"/>',
    cle: '<path d="M22 36 Q8 30 12 14 L24 24 L32 16 L22 6 Q40 2 44 18 Q46 24 42 30 L78 66 Q94 62 94 80 Q94 84 92 86 L82 76 L74 84 L84 94 Q66 98 62 82 Q60 76 64 72 L28 36 Q25 37 22 36Z" fill="#cfd6dd"/>',
    cric: '<rect x="14" y="80" width="72" height="10" rx="3" fill="#e2574c"/><rect x="30" y="12" width="40" height="9" rx="3" fill="#e2574c"/><path d="M50 21 L22 50 L50 80 L78 50Z" fill="none" stroke-width="7"/>' +
      '<path d="M50 21 L22 50 L50 80 L78 50Z" stroke="#f2b632" stroke-width="3"/><path d="M10 50 H96" stroke-width="4"/><circle cx="22" cy="50" r="5" fill="#cfd6dd"/><circle cx="78" cy="50" r="5" fill="#cfd6dd"/><path d="M96 44v12" stroke-width="5"/>',
    tournevis: '<rect x="56" y="8" width="24" height="42" rx="10" fill="#ff6b5e" transform="rotate(45 68 29)"/><path d="M60 22l14 14M54 28l14 14" stroke-width="2.2"/>' + '<path d="M50 50 L18 82" stroke-width="8"/><path d="M50 50 L18 82" stroke="#cfd6dd" stroke-width="4"/><path d="M14 80l6 6" stroke-width="5"/>',
    collerette: '<path d="M8 22 Q50 6 92 22 L70 78 Q50 86 30 78Z" fill="#dff3ff"/><ellipse cx="50" cy="20" rx="42" ry="9" fill="#bfe6ff"/><ellipse cx="50" cy="78" rx="20" ry="6" fill="#fffaf0"/><path d="M36 76 L24 30 M64 76 L76 30" stroke-width="2" opacity=".5"/>',
    pince: '<path d="M38 52 L22 94" stroke-width="13"/><path d="M38 52 L22 94" stroke="#ff6b5e" stroke-width="8"/><path d="M62 52 L78 94" stroke-width="13"/><path d="M62 52 L78 94" stroke="#ff6b5e" stroke-width="8"/>' +
      '<path d="M36 50 L60 10 L70 14 L56 54Z" fill="#cfd6dd"/><path d="M64 50 L40 10 L30 14 L44 54Z" fill="#cfd6dd"/><circle cx="50" cy="44" r="5" fill="#4a4460"/><path d="M42 24 Q50 30 58 24" stroke-width="2.2"/>' +
      '<path d="M50 4 V16" stroke="#f2b632" stroke-width="4"/>',
    multimetre: '<rect x="22" y="6" width="56" height="80" rx="9" fill="#f2b632"/><rect x="30" y="14" width="40" height="22" rx="3" fill="#d7f5c9"/><path d="M38 30v-9M46 30h8v-9h-8v4h8M60 30v-9" stroke-width="2.2"/><circle cx="50" cy="58" r="13" fill="#4a4460"/><path d="M50 58 L57 49" stroke="#fffaf0"/>' +
      '<path d="M36 86 Q30 98 14 92" stroke="#e2574c" stroke-width="3.5"/><path d="M64 86 Q72 98 88 90" stroke-width="3.5"/>',
    ampoule: '<path d="M50 8 Q22 8 22 36 Q22 50 34 60 V70 H66 V60 Q78 50 78 36 Q78 8 50 8Z" fill="#ffe27a"/><rect x="36" y="70" width="28" height="18" rx="4" fill="#cfd6dd"/><path d="M36 78 H64 M44 92 H56" /><path d="M42 58 L46 38 L54 38 L58 58" stroke-width="2.2"/>',
    fouet: trait('M50 96 V60', '#c98b52', 8) + '<path d="M50 60 Q20 34 34 14 Q50 2 50 60 Q50 2 66 14 Q80 34 50 60Z" stroke-width="3.4" stroke="#8a93a0"/><path d="M50 60 Q36 30 50 8 Q64 30 50 60" stroke-width="3.4" stroke="#8a93a0"/><rect x="44" y="56" width="12" height="8" rx="2" fill="#cfd6dd"/>',
    louche: trait('M72 6 Q84 40 56 62', '#cfd6dd', 6) + '<path d="M18 60 H62 Q62 90 40 90 Q18 90 18 60Z" fill="#cfd6dd"/><path d="M70 6 Q64 2 62 10" stroke-width="4"/>',
    ecumoire: trait('M84 8 L58 46', '#c98b52', 7) + '<ellipse cx="40" cy="64" rx="30" ry="24" fill="#cfd6dd" transform="rotate(-35 40 64)"/><g fill="' + E + '" stroke="none"><circle cx="30" cy="60" r="3.4"/><circle cx="42" cy="52" r="3.4"/><circle cx="40" cy="68" r="3.4"/><circle cx="52" cy="62" r="3.4"/><circle cx="28" cy="74" r="3.4"/><circle cx="50" cy="78" r="3.4"/></g>',
    casserole: '<path d="M10 40 H70 V72 Q70 84 58 84 H22 Q10 84 10 72Z" fill="#8a93a0"/><rect x="6" y="34" width="68" height="9" rx="4" fill="#cfd6dd"/><rect x="70" y="50" width="28" height="9" rx="4" fill="#4a4460"/><path d="M26 26 Q22 18 28 12 M42 26 Q38 16 44 8 M56 26 Q52 18 58 12" stroke="#b9c4d0"/>',
    avion: '<path d="M6 58 Q6 48 20 48 H74 Q94 48 94 58 Q94 66 74 66 H20 Q6 66 6 58Z" fill="#fffaf0"/><path d="M40 50 L54 20 H64 L58 50Z" fill="#3aa7e8"/><path d="M40 64 L52 90 H62 L58 64Z" fill="#3aa7e8"/><path d="M8 52 L4 32 H14 L22 48Z" fill="#ff6b5e"/>' +
      '<path d="M78 53 H88" stroke="#3aa7e8" stroke-width="4"/><g fill="#bfe6ff" stroke-width="2"><circle cx="34" cy="57" r="3"/><circle cx="46" cy="57" r="3"/><circle cx="58" cy="57" r="3"/></g>',
    casquemicro: '<path d="M18 56 Q18 14 50 14 Q82 14 82 56" stroke-width="7"/><path d="M18 56 Q18 14 50 14 Q82 14 82 56" stroke="#4a4460" stroke-width="3"/><rect x="8" y="46" width="20" height="32" rx="9" fill="#3aa7e8"/><rect x="72" y="46" width="20" height="32" rx="9" fill="#3aa7e8"/>' +
      '<path d="M18 78 Q20 92 44 90" stroke-width="3.5"/><rect x="42" y="84" width="16" height="11" rx="5" fill="#4a4460"/>',
    livre: '<path d="M50 24 Q30 12 8 20 V80 Q30 72 50 84Z" fill="#fffaf0"/><path d="M50 24 Q70 12 92 20 V80 Q70 72 50 84Z" fill="#fffaf0"/><path d="M8 80 Q30 76 50 88 Q70 76 92 80" stroke="#b565c9" stroke-width="5"/>' +
      '<path d="M18 34 Q30 30 40 36 M18 46 Q30 42 40 48 M18 58 Q30 54 40 60 M60 36 Q70 30 82 34 M60 48 Q70 42 82 46" stroke-width="2.2"/>',
    chariot: '<path d="M14 10 V78 M86 10 V78" stroke-width="5"/><rect x="14" y="36" width="72" height="8" fill="#c98b52"/><rect x="14" y="70" width="72" height="8" fill="#c98b52"/>' +
      '<g><rect x="20" y="12" width="10" height="24" fill="#ff6b5e"/><rect x="30" y="16" width="9" height="20" fill="#3aa7e8"/><rect x="39" y="10" width="11" height="26" fill="#ffc93c"/><rect x="54" y="18" width="20" height="9" fill="#3dbb7d" transform="rotate(-18 64 22)"/>' +
      '<rect x="22" y="48" width="12" height="22" fill="#b565c9"/><rect x="34" y="52" width="9" height="18" fill="#3dbb7d"/><rect x="58" y="46" width="10" height="24" fill="#ff6b5e"/><rect x="68" y="50" width="11" height="20" fill="#3aa7e8"/></g>' +
      '<circle cx="22" cy="88" r="7" fill="#4a4460"/><circle cx="78" cy="88" r="7" fill="#4a4460"/>'
  };
  O.fourche = trait('M50 96 V46', '#c98b52', 6) + '<path d="M28 6 V32 Q28 46 50 46 Q72 46 72 32 V6 M50 6 V46" stroke-width="8"/><path d="M28 6 V32 Q28 46 50 46 Q72 46 72 32 V6 M50 6 V46" stroke="#cfd6dd" stroke-width="3.5"/>';

  /* ───────────── les vignettes : étapes et situations (160 × 120) ───────────── */
  var ciel = '<rect x="2" y="2" width="156" height="116" rx="12" fill="#cfeeff"/>', sol = function (c) { return '<path d="M2 86 H158 V106 Q158 118 146 118 H14 Q2 118 2 106Z" fill="' + c + '"/>'; };
  function epi(x, y, h) { return '<path d="M' + x + ' ' + y + ' V' + (y - h) + '" stroke="#b98a1e" stroke-width="2.4"/><ellipse cx="' + x + '" cy="' + (y - h - 8) + '" rx="4.5" ry="10" fill="#f2c94c" stroke-width="2"/>'; }
  var epis = ''; for (var i = 0; i < 9; i++) epis += epi(18 + i * 15.5, 108 - (i % 2) * 6, 38 + (i % 3) * 6);
  var maison = function (x, y, c) { return '<path d="M' + x + ' ' + (y + 30) + ' H' + (x + 56) + ' V' + (y + 74) + ' H' + x + 'Z" fill="' + c + '"/><path d="M' + (x - 8) + ' ' + (y + 32) + ' L' + (x + 28) + ' ' + y + ' L' + (x + 64) + ' ' + (y + 32) + 'Z" fill="#e2574c"/>'; };
  var V = {
    ble: ciel + '<circle cx="132" cy="26" r="13" fill="#ffc93c"/>' + sol('#e9c36a') + epis,
    moisson: ciel + sol('#e9c36a') + epi(126, 104, 30) + epi(140, 100, 34) + epi(150, 106, 28) + '<path d="M2 96 H96" stroke="#b98a1e" stroke-dasharray="3 6"/>' +
      '<rect x="34" y="34" width="62" height="44" rx="6" fill="#e2574c"/><rect x="60" y="20" width="30" height="26" rx="4" fill="#bfe6ff"/><path d="M34 44 L14 30" stroke-width="7"/><path d="M34 44 L14 30" stroke="#f2b632" stroke-width="3"/>' +
      '<rect x="92" y="62" width="30" height="26" rx="5" fill="#f2b632"/><path d="M100 62v26M108 62v26M116 62v26" stroke-width="2"/><circle cx="50" cy="88" r="14" fill="#4a4460"/><circle cx="50" cy="88" r="5" fill="#f2b632"/><circle cx="82" cy="94" r="8" fill="#4a4460"/>',
    moulin: ciel + sol('#9bd67a') + '<path d="M58 104 L66 44 H94 L102 104Z" fill="#fff3d6"/><path d="M60 46 L80 26 L100 46Z" fill="#e2574c"/><rect x="73" y="82" width="14" height="22" rx="7" fill="#a8743a"/>' +
      '<g class="ailes"><path d="M80 48 L112 16 M80 48 L48 16 M80 48 L112 80 M80 48 L48 80" stroke-width="3"/><path d="M92 36 L106 10 L118 22Z M68 36 L42 22 L54 10Z M92 60 L118 74 L106 86Z M68 60 L54 86 L42 74Z" fill="#fffaf0"/></g><circle cx="80" cy="48" r="4" fill="' + E + '"/>' +
      '<path d="M116 104 Q112 80 124 78 H138 Q150 80 146 104Z" fill="#fffaf0"/><path d="M122 78 Q131 70 140 78" /><path d="M124 92 H138" stroke-width="2.2"/>',
    farine: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe9c7"/><path d="M40 104 Q30 50 50 40 H110 Q130 50 120 104Z" fill="#fffaf0"/><path d="M52 40 Q80 20 108 40 Q80 50 52 40Z" fill="#f3e6c8"/>' + g('translate(62 58) scale(.36)', epi(30, 80, 40) + epi(50, 84, 46) + epi(70, 80, 40)) +
      '<ellipse cx="122" cy="104" rx="26" ry="8" fill="#fffaf0"/><path d="M104 102 Q122 84 140 102" fill="#fffaf0"/>',
    petrin: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe9c7"/><path d="M26 56 H134 Q134 106 80 106 Q26 106 26 56Z" fill="#cfd6dd"/><ellipse cx="80" cy="56" rx="54" ry="12" fill="#e9edf1"/><path d="M48 56 Q52 38 80 40 Q108 38 112 56 Q80 66 48 56Z" fill="#f3dfb1"/>' +
      '<path d="M58 8 Q56 30 70 42" stroke-width="13"/><path d="M58 8 Q56 30 70 42" stroke="#dba577" stroke-width="8"/><path d="M104 8 Q106 30 92 42" stroke-width="13"/><path d="M104 8 Q106 30 92 42" stroke="#dba577" stroke-width="8"/>',
    leve: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe9c7"/><path d="M16 64 H104 Q104 106 60 106 Q16 106 16 64Z" fill="#d9a766"/><path d="M22 78 H98 M30 92 H90" stroke="#a8743a"/><path d="M20 64 Q24 26 60 26 Q96 26 100 64Z" fill="#f3dfb1"/>' +
      '<path d="M60 20 V8 M52 12 L60 4 L68 12" stroke="#3dbb7d" stroke-width="4"/><circle cx="128" cy="40" r="22" fill="#fffaf0"/><path d="M128 26 V40 L138 46"/><path d="M128 20v3M128 57v3M108 40h3M145 40h3" stroke-width="2"/>',
    four: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe9c7"/><rect x="18" y="14" width="124" height="96" rx="10" fill="#b6583f"/><path d="M34 100 V58 Q34 30 80 30 Q126 30 126 58 V100Z" fill="#3a2530"/><path d="M40 100 Q52 70 64 100 Q72 76 82 100 Q94 66 104 100 Q112 80 120 100Z" fill="#ff9a3c" class="flamme"/>' +
      '<ellipse cx="62" cy="88" rx="18" ry="9" fill="#e8a54b"/><ellipse cx="100" cy="88" rx="18" ry="9" fill="#e8a54b"/><path d="M54 88l5-5M62 90l5-5M92 88l5-5M100 90l5-5" stroke-width="2"/>',
    poster: ciel + sol('#c9ccd6') + '<rect x="84" y="30" width="50" height="60" rx="8" fill="#ffd23f"/><rect x="92" y="42" width="34" height="8" rx="4" fill="' + E + '"/><rect x="100" y="90" width="18" height="16" fill="#8a93a0"/><path d="M98 64 H120 M98 72 H112" stroke-width="2.2"/>' +
      g('translate(22 30) rotate(-14) scale(.56)', O.lettre) + '<path d="M70 50 Q78 44 86 46" stroke-width="2.4" stroke-dasharray="2 5"/>',
    collecte: ciel + sol('#c9ccd6') + '<rect x="120" y="50" width="26" height="36" rx="5" fill="#ffd23f"/><rect x="125" y="58" width="16" height="5" rx="2" fill="' + E + '"/>' +
      '<path d="M10 40 H78 V92 H10Z" fill="#ffd23f"/><path d="M78 54 H98 L110 72 V92 H78Z" fill="#ffd23f"/><path d="M84 60 H96 L103 72 H84Z" fill="#bfe6ff"/>' + g('translate(26 46) scale(.34)', O.lettre) + '<circle cx="32" cy="94" r="11" fill="#4a4460"/><circle cx="88" cy="94" r="11" fill="#4a4460"/><circle cx="32" cy="94" r="4" fill="#cfd6dd"/><circle cx="88" cy="94" r="4" fill="#cfd6dd"/>',
    tri: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#e9e4f5"/><rect x="14" y="12" width="132" height="56" rx="5" fill="#c98b52"/><g fill="#fffaf0"><rect x="20" y="18" width="26" height="20"/><rect x="52" y="18" width="26" height="20"/><rect x="84" y="18" width="26" height="20"/><rect x="116" y="18" width="24" height="20"/><rect x="20" y="42" width="26" height="20"/><rect x="52" y="42" width="26" height="20"/><rect x="84" y="42" width="26" height="20"/><rect x="116" y="42" width="24" height="20"/></g>' +
      '<g fill="#ffd23f" stroke-width="2"><rect x="24" y="26" width="16" height="10"/><rect x="88" y="26" width="16" height="10"/><rect x="56" y="50" width="16" height="10"/><rect x="120" y="50" width="16" height="10"/></g><rect x="8" y="88" width="144" height="12" rx="6" fill="#4a4460"/>' +
      g('translate(24 70) scale(.26)', O.lettre) + g('translate(66 70) scale(.26)', O.lettre) + g('translate(108 70) scale(.26)', O.lettre) + '<circle cx="20" cy="94" r="3" fill="#cfd6dd"/><circle cx="140" cy="94" r="3" fill="#cfd6dd"/>',
    tournee: ciel + sol('#9bd67a') + maison(104, 22, '#fff3d6') + '<circle cx="34" cy="92" r="16" fill="#fffaf0" stroke-width="4"/><circle cx="86" cy="92" r="16" fill="#fffaf0" stroke-width="4"/><path d="M34 92 L52 62 H76 L86 92 M52 62 L62 92 H34 M76 62 L72 50 H82" stroke-width="3.4"/>' +
      '<rect x="18" y="60" width="26" height="18" rx="3" fill="#ffd23f"/><circle cx="60" cy="30" r="11" fill="#dba577"/><path d="M49 28 Q50 16 60 16 Q72 16 72 27 H78" fill="#2b4a8b"/><path d="M58 42 Q50 52 56 64" stroke-width="12"/><path d="M58 42 Q50 52 56 64" stroke="#2b4a8b" stroke-width="7"/><path d="M60 46 L76 52" stroke-width="9"/><path d="M60 46 L76 52" stroke="#2b4a8b" stroke-width="5"/>',
    boite: ciel + sol('#9bd67a') + maison(14, 20, '#ffe0a3') + '<rect x="32" y="68" width="16" height="26" fill="#a8743a"/><path d="M110 60 V104" stroke-width="7"/><path d="M92 36 H132 V62 H92Z" fill="#3dbb7d"/><path d="M92 36 Q112 22 132 36" fill="#3dbb7d"/><rect x="98" y="42" width="28" height="5" rx="2" fill="' + E + '"/>' +
      g('translate(100 14) rotate(8) scale(.3)', O.lettre) + '<path d="M132 44 H142 V34" stroke="#e2574c" stroke-width="4"/>',
    plan: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#e9e4f5"/><rect x="16" y="14" width="118" height="88" rx="4" fill="#3a78c9"/><g stroke="#fffaf0" stroke-width="2.4"><path d="M34 86 V52 L62 32 L90 52 V86Z M50 86 V68 H62 V86 M70 58 H82 V70 H70Z M100 40 H122 M100 52 H122 M100 64 H114"/></g>' +
      '<path d="M112 108 L146 62" stroke-width="9"/><path d="M112 108 L146 62" stroke="#ffc93c" stroke-width="5"/><path d="M110 112 l2-8 5 4Z" fill="' + E + '"/>',
    fondations: ciel + sol('#c9a06a') + '<path d="M16 86 H144 V104 H16Z" fill="#b9bec9"/><path d="M40 86 V68 M70 86 V68 M100 86 V68 M128 86 V68" stroke-width="3" stroke="#6b7280"/><path d="M34 74 H134" stroke="#6b7280" stroke-width="2.4"/>' +
      '<path d="M10 110 Q30 98 50 110 Z" fill="#a8743a"/>' + '<rect x="96" y="20" width="44" height="30" rx="14" fill="#f2b632" transform="rotate(-18 118 35)"/><path d="M100 48 L88 66" stroke-width="8"/><path d="M100 48 L88 66" stroke="#cfd6dd" stroke-width="4"/><path d="M86 68 Q84 78 80 84" stroke="#b9bec9" stroke-width="5"/>',
    murs: ciel + sol('#c9a06a') + '<g fill="#e08a5b"><rect x="20" y="70" width="28" height="14"/><rect x="48" y="70" width="28" height="14"/><rect x="76" y="70" width="28" height="14"/><rect x="104" y="70" width="28" height="14"/><rect x="20" y="56" width="14" height="14"/><rect x="34" y="56" width="28" height="14"/><rect x="62" y="56" width="28" height="14"/><rect x="90" y="56" width="28" height="14"/><rect x="118" y="56" width="14" height="14"/>' +
      '<rect x="20" y="42" width="28" height="14"/><rect x="48" y="42" width="28" height="14"/><rect x="76" y="42" width="28" height="14"/><rect x="20" y="28" width="14" height="14"/><rect x="34" y="28" width="28" height="14"/></g><rect x="20" y="84" width="112" height="6" fill="#b9bec9"/>' + g('translate(96 6) scale(.44)', O.truelle),
    toit: ciel + sol('#9bd67a') + '<rect x="36" y="56" width="88" height="48" fill="#e08a5b"/><path d="M24 58 L80 14 L136 58Z" fill="#f3dfb1"/><path d="M52 58 L80 36 L108 58 M80 14 V58 M38 58 H122" stroke="#a8743a" stroke-width="4"/>' +
      '<path d="M24 58 L80 14 L52 14 L10 46Z" fill="#e2574c" opacity="0"/><path d="M80 14 L136 58 H108 L66 25Z" fill="#e2574c"/><path d="M92 34 L120 56 M80 25 L112 50" stroke-width="2"/><rect x="72" y="76" width="18" height="28" fill="#fffaf0"/>',
    cables: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#f3e9d6"/><path d="M2 30 H158 M2 60 H158" stroke="#e3d5ba" stroke-width="2"/><path d="M36 2 V44 Q36 58 50 58" stroke="#e2574c" stroke-width="4"/><path d="M48 2 V40 Q48 50 56 54" stroke="#3aa7e8" stroke-width="4"/>' +
      '<rect x="38" y="46" width="38" height="38" rx="7" fill="#fffaf0"/><circle cx="50" cy="65" r="3.4" fill="' + E + '"/><circle cx="64" cy="65" r="3.4" fill="' + E + '"/><path d="M118 2 V44" stroke="#8a93a0" stroke-width="9"/><path d="M118 44 Q118 58 104 58 V66" stroke-width="12"/><path d="M118 44 Q118 58 104 58 V66" stroke="#cfd6dd" stroke-width="7"/><path d="M110 40 H128" stroke-width="6"/>' +
      '<path d="M104 76 q-5 8 0 12 q5 -4 0 -12Z" fill="#3aa7e8"/><path d="M84 104 H128 V96 H84Z" fill="#cfd6dd"/>',
    peinture: ciel + sol('#9bd67a') + maison(20, 14, '#ffe27a') + '<path d="M20 74 H50 V88 H20Z" fill="#fffaf0" stroke="none"/><rect x="24" y="60" width="14" height="28" fill="#a8743a"/><rect x="50" y="52" width="18" height="14" fill="#bfe6ff"/><path d="M20 44 H76 V88 H20Z"/>' +
      '<path d="M118 104 L110 60" stroke-width="8"/><path d="M118 104 L110 60" stroke="#c98b52" stroke-width="4"/><rect x="92" y="34" width="40" height="18" rx="9" fill="#ffe27a"/><path d="M110 60 V52" stroke-width="4"/><path d="M132 86 H152 L150 106 H134Z" fill="#cfd6dd"/><path d="M132 90 H152" stroke="#ffe27a" stroke-width="5"/>',
    feu: ciel + sol('#9bd67a') + maison(46, 26, '#fff3d6') + '<rect x="66" y="74" width="16" height="26" fill="#a8743a"/><path d="M60 40 Q50 18 68 6 Q66 20 78 22 Q76 8 90 2 Q88 18 100 26 Q108 14 106 34 Q112 52 84 52 Q62 54 60 40Z" fill="#ff7a2f" class="flamme"/><path d="M72 42 Q68 28 80 22 Q80 32 90 34 Q94 44 82 46Z" fill="#ffc93c" stroke-width="2"/>' +
      '<path d="M118 20 q8 -8 14 0 q8 0 6 8" stroke="#8a93a0" stroke-width="4"/>',
    chat: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#d7f5e6"/><path d="M48 104 Q40 60 60 52 L56 30 L72 44 Q80 40 90 44 L106 30 L102 52 Q122 62 114 104Z" fill="#f4a65a"/><path d="M66 68 q4 4 8 0 M88 68 q4 4 8 0" stroke-width="2.6"/><path d="M78 78 l3 3 3-3" fill="#ff6b5e" stroke-width="2"/>' +
      '<path d="M114 96 Q140 96 132 70" stroke-width="9"/><path d="M114 96 Q140 96 132 70" stroke="#f4a65a" stroke-width="5"/>' + g('translate(104 6) rotate(20) scale(.42)', O.thermo) + '<path d="M56 86 H70 M92 86 H106" stroke-width="2"/>',
    panne: ciel + sol('#c9ccd6') + '<path d="M18 90 V70 Q18 62 28 60 L44 40 Q48 34 56 34 H92 Q100 34 104 40 L116 60 H130 Q142 62 142 74 V90Z" fill="#3aa7e8"/><path d="M50 58 L60 42 H76 V58Z M84 58 V42 H96 L106 58Z" fill="#dff3ff"/><circle cx="48" cy="92" r="13" fill="#4a4460"/><circle cx="112" cy="92" r="13" fill="#4a4460"/><circle cx="48" cy="92" r="5" fill="#cfd6dd"/><circle cx="112" cy="92" r="5" fill="#cfd6dd"/>' +
      '<path d="M118 60 L146 30" stroke-width="7"/><path d="M118 60 L146 30" stroke="#3aa7e8" stroke-width="3"/><g stroke="#8a93a0" stroke-width="4" class="fumee"><path d="M128 44 q-10 -10 0 -18 q8 -8 0 -16"/><path d="M142 26 q8 -6 2 -14"/></g>',
    noir: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#2c2748"/><g fill="#fffaf0" stroke="none" opacity=".8"><circle cx="24" cy="22" r="2"/><circle cx="130" cy="18" r="2.4"/><circle cx="144" cy="50" r="1.8"/><circle cx="18" cy="70" r="1.8"/></g>' + g('translate(46 14) scale(.68)', '<path d="M50 8 Q22 8 22 36 Q22 50 34 60 V70 H66 V60 Q78 50 78 36 Q78 8 50 8Z" fill="#6c6787"/><rect x="36" y="70" width="28" height="18" rx="4" fill="#cfd6dd"/><path d="M36 78 H64 M44 92 H56"/><path d="M38 28 L62 50 M62 28 L38 50" stroke="#ff6b5e" stroke-width="5"/>') +
      '<path d="M22 100 H138" stroke="#6c6787" stroke-width="4"/>',
    malade: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe3e0"/><rect x="10" y="74" width="140" height="36" rx="10" fill="#bfe6ff"/><rect x="14" y="52" width="46" height="32" rx="12" fill="#fffaf0"/><circle cx="46" cy="52" r="24" fill="#f6cfa9"/><path d="M24 46 Q26 26 46 26 Q66 26 68 46 Q56 34 24 46Z" fill="#7a4a21"/><path d="M36 52 q3 -3 6 0 M52 52 q3 -3 6 0" stroke-width="2.4"/><path d="M40 66 q6 -5 12 0" stroke-width="2.4"/>' +
      '<circle cx="33" cy="60" r="4" fill="#ff9c93" stroke="none"/><circle cx="60" cy="60" r="4" fill="#ff9c93" stroke="none"/><path d="M60 80 Q100 62 150 80" stroke-width="3"/>' + g('translate(94 6) scale(.52)', O.thermo),
    tel: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe3e0"/><rect x="24" y="12" width="52" height="96" rx="10" fill="#4a4460"/><rect x="30" y="22" width="40" height="66" rx="3" fill="#fffaf0"/><circle cx="50" cy="98" r="4" fill="#cfd6dd"/>' +
      '<text x="50" y="66" text-anchor="middle" font-family="Baloo 2,sans-serif" font-weight="800" font-size="30" fill="#e2574c" stroke="none">18</text><path d="M92 34 q14 14 0 28 M104 24 q24 24 0 48" stroke="#e2574c" stroke-width="5"/>' + g('translate(104 62) scale(.5)', '<path d="M30 60 Q14 30 40 16 Q38 34 52 36 Q50 16 68 6 Q66 26 80 38 Q90 60 60 70 Q38 74 30 60Z" fill="#ff7a2f"/>'),
    camion: ciel + sol('#c9ccd6') + '<path d="M8 46 H96 V92 H8Z" fill="#e2574c"/><path d="M96 56 H126 L144 74 V92 H96Z" fill="#e2574c"/><path d="M102 62 H124 L134 74 H102Z" fill="#bfe6ff"/><path d="M14 40 H88" stroke-width="6"/><path d="M14 40 H88" stroke="#cfd6dd" stroke-width="2.5"/><path d="M26 34v12M44 34v12M62 34v12M80 34v12" stroke-width="2"/>' +
      '<rect x="18" y="58" width="60" height="10" fill="#ffd23f"/><rect x="108" y="44" width="12" height="10" rx="3" fill="#3aa7e8" class="gyro"/><circle cx="34" cy="94" r="12" fill="#4a4460"/><circle cx="116" cy="94" r="12" fill="#4a4460"/><circle cx="34" cy="94" r="4.5" fill="#cfd6dd"/><circle cx="116" cy="94" r="4.5" fill="#cfd6dd"/>',
    tartine: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe9c7"/><ellipse cx="80" cy="84" rx="64" ry="22" fill="#fffaf0"/><ellipse cx="80" cy="82" rx="46" ry="13" fill="#eef3f7" stroke-width="2"/><path d="M48 76 Q44 40 62 38 Q80 30 98 38 Q116 40 112 76 Q80 90 48 76Z" fill="#e8a54b"/><path d="M56 72 Q54 48 66 46 Q80 40 94 46 Q106 48 104 72 Q80 82 56 72Z" fill="#fff0c4" stroke-width="2"/>' +
      '<path d="M66 60 Q76 52 84 62 Q92 68 98 58" stroke="#ff6b5e" stroke-width="6"/>',
    pain4: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#ffe9c7"/>' + g('translate(26 10) scale(1.06)', O.pain),
    colis: '<rect x="2" y="2" width="156" height="116" rx="12" fill="#e9e4f5"/><path d="M30 44 L80 28 L130 44 V92 L80 108 L30 92Z" fill="#d9a766"/><path d="M30 44 L80 60 L130 44 M80 60 V108" /><path d="M55 36 L105 52 V66" stroke="#fffaf0" stroke-width="7"/>' + g('translate(88 66) scale(.3)', O.livre)
  };

  /* ───────────── les lieux de travail (200 × 170) ───────────── */
  function enseigne(x, y, r, c, dessin, e) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="' + c + '"/>' + g('translate(' + (x - r * 0.72) + ' ' + (y - r * 0.72) + ') scale(' + (r * 1.44 / (e || 100)) + ')', dessin); }
  function fenetre(x, y, w, h) { return '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="3" fill="#bfe6ff"/><path d="M' + (x + w / 2) + ' ' + y + ' V' + (y + h) + ' M' + x + ' ' + (y + h / 2) + ' H' + (x + w) + '" stroke-width="2"/>'; }
  var patte = '<g fill="#fffaf0" stroke-width="2.4"><ellipse cx="50" cy="62" rx="20" ry="16"/><circle cx="24" cy="40" r="9"/><circle cx="42" cy="26" r="9"/><circle cx="62" cy="26" r="9"/><circle cx="78" cy="42" r="9"/></g>';
  var croix = '<path d="M38 14 H62 V38 H86 V62 H62 V86 H38 V62 H14 V38 H38Z" fill="#3aa7e8"/>';
  var couverts = '<path d="M30 12 V40 M22 12 V30 Q22 40 30 40 Q38 40 38 30 V12 M30 40 V90" stroke-width="5" stroke="#fffaf0"/><path d="M68 90 V12 Q84 20 82 50 H68" stroke-width="5" stroke="#fffaf0"/>';
  var flamme = '<path d="M30 62 Q14 32 40 16 Q38 34 52 36 Q50 16 68 6 Q66 26 80 38 Q92 62 62 82 Q38 84 30 62Z" fill="#ff7a2f"/><path d="M44 66 Q40 50 54 46 Q56 56 66 58 Q68 72 54 76Z" fill="#ffc93c" stroke-width="2"/>';
  var L = {
    boulangerie: '<path d="M12 62 L30 30 H170 L188 62Z" fill="#a8743a"/><rect x="22" y="60" width="156" height="105" fill="#ffe0a3"/>' +
      '<rect x="34" y="96" width="78" height="50" rx="4" fill="#bfe6ff"/><g fill="#e8a54b" stroke-width="2"><ellipse cx="52" cy="134" rx="12" ry="7"/><ellipse cx="78" cy="134" rx="12" ry="7"/><ellipse cx="66" cy="122" rx="12" ry="7"/><path d="M94 142 L98 106 Q102 102 104 108 L104 142Z"/></g><path d="M34 146 H112" stroke-width="5"/>' +
      '<rect x="128" y="100" width="36" height="65" rx="3" fill="#b6583f"/><circle cx="136" cy="134" r="2.5" fill="#ffc93c"/><path d="M18 62 H182 V80 Q172 92 162 80 Q152 92 142 80 Q132 92 122 80 Q112 92 102 80 Q92 92 82 80 Q72 92 62 80 Q52 92 42 80 Q32 92 18 80Z" fill="#ff6b5e"/>' +
      '<path d="M42 62V82M82 62V82M122 62V82M162 62V82" stroke="#fffaf0" stroke-width="8" opacity=".85"/>' + enseigne(100, 30, 24, '#fffaf0', O.pain),
    caserne: '<rect x="150" y="14" width="34" height="151" fill="#c8473f"/><rect x="146" y="8" width="42" height="12" rx="3" fill="#8a93a0"/>' + fenetre(158, 30, 18, 20) + fenetre(158, 64, 18, 20) +
      '<rect x="10" y="50" width="150" height="115" fill="#e2574c"/><rect x="6" y="42" width="158" height="12" rx="3" fill="#8a93a0"/><path d="M22 165 V98 Q22 80 50 80 Q78 80 78 98 V165Z" fill="#4a4460"/><path d="M90 165 V98 Q90 80 118 80 Q146 80 146 98 V165Z" fill="#cfd6dd"/><path d="M90 112 H146 M90 130 H146 M90 148 H146" stroke-width="2"/>' +
      '<path d="M30 165 V122 Q30 112 40 112 H60 Q70 112 70 122 V165Z" fill="#e2574c"/><rect x="36" y="118" width="28" height="16" rx="3" fill="#bfe6ff"/><circle cx="38" cy="150" r="4" fill="#ffe27a"/><circle cx="62" cy="150" r="4" fill="#ffe27a"/><rect x="44" y="104" width="12" height="8" rx="3" fill="#3aa7e8" class="gyro"/>' + enseigne(84, 60, 17, '#fffaf0', flamme),
    cabinet: '<rect x="20" y="52" width="160" height="113" fill="#fffaf0"/><rect x="12" y="40" width="176" height="16" rx="4" fill="#58b89a"/>' + fenetre(34, 78, 38, 40) + fenetre(128, 78, 38, 40) +
      '<rect x="84" y="96" width="32" height="69" rx="3" fill="#58b89a"/><rect x="90" y="104" width="20" height="24" rx="2" fill="#bfe6ff"/><path d="M26 150 H66 M30 150 V165 M62 150 V165" stroke-width="4"/>' + enseigne(100, 36, 24, '#fffaf0', croix) +
      '<path d="M136 165 Q136 146 148 146 Q160 146 160 165Z" fill="#3dbb7d"/>',
    chantier: '<path d="M150 165 V20" stroke-width="9"/><path d="M150 165 V20" stroke="#f2b632" stroke-width="5"/><path d="M60 26 H186" stroke-width="9"/><path d="M60 26 H186" stroke="#f2b632" stroke-width="5"/><path d="M150 8 L84 26 M150 8 L176 26 M150 8 V20" stroke-width="2.4"/><path d="M84 26 V58" stroke-width="2.4"/><rect x="72" y="58" width="24" height="16" fill="#e08a5b"/>' +
      '<g fill="#e08a5b"><rect x="14" y="145" width="30" height="20"/><rect x="44" y="145" width="30" height="20"/><rect x="74" y="145" width="30" height="20"/><rect x="104" y="145" width="30" height="20"/><rect x="14" y="125" width="15" height="20"/><rect x="29" y="125" width="30" height="20"/><rect x="59" y="125" width="30" height="20"/><rect x="89" y="125" width="30" height="20"/>' +
      '<rect x="14" y="105" width="30" height="20"/><rect x="44" y="105" width="30" height="20"/><rect x="74" y="105" width="30" height="20"/><rect x="14" y="85" width="15" height="20"/><rect x="29" y="85" width="30" height="20"/></g><path d="M162 165 L172 136 L182 165Z" fill="#ff7a2f"/><path d="M166 154 H178" stroke="#fffaf0" stroke-width="4"/>' +
      '<path d="M112 165 Q124 140 140 165Z" fill="#e9c36a"/>',
    poste: '<rect x="20" y="56" width="160" height="109" fill="#ffd23f"/><path d="M10 58 L30 30 H170 L190 58Z" fill="#2b4a8b"/>' + fenetre(32, 84, 40, 38) + '<rect x="86" y="92" width="36" height="73" rx="3" fill="#2b4a8b"/><rect x="92" y="100" width="24" height="26" rx="2" fill="#bfe6ff"/>' +
      '<rect x="138" y="104" width="32" height="44" rx="6" fill="#ffd23f"/><rect x="143" y="114" width="22" height="6" rx="3" fill="' + E + '"/><rect x="148" y="148" width="12" height="17" fill="#8a93a0"/>' + enseigne(100, 34, 24, '#fffaf0', O.lettre),
    ferme: '<rect x="150" y="50" width="34" height="115" rx="4" fill="#cfd6dd"/><path d="M150 54 Q167 26 184 54Z" fill="#8a93a0"/><path d="M150 84 H184 M150 114 H184 M150 144 H184" stroke-width="2"/>' +
      '<path d="M16 165 V86 L34 50 L80 30 L126 50 L144 86 V165Z" fill="#d94f44"/><path d="M10 88 L32 46 L80 24 L128 46 L150 88" stroke-width="7"/><path d="M10 88 L32 46 L80 24 L128 46 L150 88" stroke="#fffaf0" stroke-width="3"/>' +
      '<rect x="52" y="104" width="56" height="61" fill="#fffaf0"/><path d="M52 104 L108 165 M108 104 L52 165 M80 104 V165" stroke="#d94f44" stroke-width="4"/><path d="M52 104 H108 V165 H52Z"/><rect x="68" y="56" width="24" height="22" rx="3" fill="#4a4460"/>' +
      '<ellipse cx="170" cy="156" rx="22" ry="12" fill="#f2c94c"/><path d="M152 154 Q170 146 188 154" stroke="#b98a1e" stroke-width="2"/>',
    garage: '<rect x="12" y="48" width="176" height="117" fill="#8fa3bd"/><rect x="6" y="36" width="188" height="16" rx="4" fill="#3f6fb5"/><path d="M26 165 V80 H130 V165Z" fill="#4a4460"/><path d="M26 92 H130" stroke="#cfd6dd" stroke-width="6"/>' +
      '<path d="M40 150 V134 Q40 128 48 126 L58 112 Q60 108 66 108 H92 Q98 108 100 112 L108 126 Q118 128 118 136 V150Z" fill="#ffc93c"/><path d="M62 124 L68 114 H90 L96 124Z" fill="#dff3ff"/><circle cx="56" cy="152" r="9" fill="#2b2140"/><circle cx="102" cy="152" r="9" fill="#2b2140"/>' +
      '<g fill="#4a4460"><ellipse cx="160" cy="158" rx="18" ry="7"/><ellipse cx="160" cy="146" rx="18" ry="7"/><ellipse cx="160" cy="134" rx="18" ry="7"/></g>' + enseigne(160, 82, 19, '#fffaf0', O.cle),
    clinique: '<path d="M10 66 L100 20 L190 66Z" fill="#3f9c80"/><rect x="22" y="64" width="156" height="101" fill="#d7f5e6"/>' + fenetre(34, 88, 44, 40) + '<path d="M44 128 Q42 108 50 106 L48 96 L56 102 L64 96 L62 106 Q70 108 68 128Z" fill="#f4a65a" stroke-width="2.4"/>' +
      '<rect x="94" y="96" width="34" height="69" rx="3" fill="#3f9c80"/><rect x="100" y="104" width="22" height="24" rx="2" fill="#bfe6ff"/>' + fenetre(140, 88, 28, 40) + enseigne(100, 54, 21, '#58b89a', patte),
    restaurant: '<rect x="20" y="56" width="124" height="109" fill="#ffb29b"/><path d="M12 58 L28 34 H136 L152 58Z" fill="#b6583f"/><rect x="34" y="90" width="50" height="42" rx="4" fill="#bfe6ff"/><path d="M34 100 Q59 114 84 100" stroke="#ff6b5e" stroke-width="4"/>' +
      '<rect x="98" y="92" width="34" height="73" rx="3" fill="#b6583f"/><circle cx="105" cy="130" r="2.5" fill="#ffc93c"/>' + enseigne(82, 40, 22, '#ff6b5e', couverts) +
      '<path d="M172 100 V165" stroke-width="4"/><path d="M146 100 Q172 62 198 100Z" fill="#ffc93c"/><path d="M160 100 Q172 76 184 100" stroke-width="2"/><rect x="152" y="134" width="40" height="7" rx="3" fill="#fffaf0"/><path d="M158 141 V165 M186 141 V165" stroke-width="3"/>',
    aeroport: '<path d="M34 165 V70 H58 V165Z" fill="#cfd6dd"/><path d="M22 70 L28 36 H64 L70 70Z" fill="#bfe6ff"/><path d="M24 36 H68" stroke-width="6"/><path d="M46 36 V16" stroke-width="3"/><circle cx="46" cy="12" r="5" fill="#ff6b5e" class="gyro"/><path d="M40 36 L37 70 M52 36 L55 70" stroke-width="2"/>' +
      '<path d="M66 165 V118 Q130 78 194 118 V165Z" fill="#e9edf1"/><path d="M78 165 V124 H182 V165" stroke-width="2"/><g fill="#bfe6ff" stroke-width="2"><rect x="84" y="126" width="20" height="24"/><rect x="110" y="126" width="20" height="24"/><rect x="136" y="126" width="20" height="24"/><rect x="162" y="126" width="16" height="24"/></g>' +
      g('translate(104 26) rotate(-12) scale(.86)', O.avion),
    bibliotheque: '<rect x="18" y="64" width="164" height="101" fill="#efe3f5"/><path d="M8 66 L100 18 L192 66Z" fill="#b565c9"/><rect x="12" y="62" width="176" height="10" rx="3" fill="#fffaf0"/>' +
      '<g fill="#fffaf0"><rect x="28" y="72" width="14" height="86"/><rect x="62" y="72" width="14" height="86"/><rect x="124" y="72" width="14" height="86"/><rect x="158" y="72" width="14" height="86"/></g><rect x="12" y="156" width="176" height="9" rx="2" fill="#cfd6dd"/>' +
      '<path d="M82 156 V110 Q82 92 100 92 Q118 92 118 110 V156Z" fill="#7a3f8f"/><path d="M100 92 V156" stroke-width="2"/>' + enseigne(100, 48, 17, '#fffaf0', O.livre) +
      '<g stroke-width="2"><rect x="44" y="96" width="5" height="18" fill="#ff6b5e"/><rect x="49" y="100" width="5" height="14" fill="#3aa7e8"/><rect x="54" y="94" width="5" height="20" fill="#ffc93c"/><rect x="140" y="96" width="5" height="18" fill="#3dbb7d"/><rect x="145" y="100" width="5" height="14" fill="#ff6b5e"/><rect x="150" y="94" width="5" height="20" fill="#3aa7e8"/></g>'
  };

  /* ───────────── les personnages (120 × 190) ───────────── */
  var PEAU = { clair: '#f6cfa9', mat: '#dba577', fonce: '#9c6238' };
  var CHAPEAU = {
    toque: '<path d="M38 32 Q24 4 48 8 Q60 -6 72 8 Q96 4 82 32Z" fill="#fffaf0"/><rect x="37" y="28" width="46" height="11" rx="3" fill="#fffaf0"/>',
    calot: '<path d="M34 36 Q32 12 60 12 Q88 12 86 36Z" fill="#fffaf0"/><rect x="33" y="30" width="54" height="9" rx="3" fill="#fffaf0"/>',
    casquefeu: '<path d="M31 46 Q30 12 60 12 Q90 12 89 46Z" fill="#cfd6dd"/><path d="M54 14 Q60 2 66 14 V40 H54Z" fill="#f2b632"/><path d="M28 44 H92 V50 Q60 56 28 50Z" fill="#4a4460"/>',
    casquechantier: '<path d="M33 42 Q32 14 60 14 Q88 14 87 42Z" fill="#ffc93c"/><rect x="26" y="38" width="68" height="8" rx="4" fill="#ffc93c"/><path d="M60 14 V38 M46 18 V38 M74 18 V38" stroke-width="2"/>',
    casquettefacteur: '<path d="M35 40 Q33 16 60 16 Q87 16 85 40Z" fill="#2b4a8b"/><path d="M35 36 H96 Q98 44 88 44 H35Z" fill="#2b4a8b"/><path d="M36 33 H84" stroke="#ffd23f" stroke-width="4"/>',
    paille: '<ellipse cx="60" cy="36" rx="46" ry="9" fill="#f0cf6e"/><path d="M38 36 Q36 10 60 10 Q84 10 82 36Z" fill="#f0cf6e"/><path d="M39 30 Q60 36 81 30" stroke="#e2574c" stroke-width="5"/>',
    casquettepilote: '<path d="M32 34 Q26 12 60 10 Q94 12 88 34Z" fill="#27345e"/><rect x="33" y="30" width="54" height="9" rx="2" fill="#141b38"/><path d="M36 39 H84 Q86 48 60 48 Q34 48 36 39Z" fill="#141b38"/><circle cx="60" cy="24" r="6" fill="#f2b632"/>',
    casquetteorange: '<path d="M35 40 Q33 16 60 16 Q87 16 85 40Z" fill="#ff8a1f"/><path d="M35 36 H96 Q98 44 88 44 H35Z" fill="#ff8a1f"/>',
    lunettes: '<g fill="#ffffff" fill-opacity=".5" stroke-width="2.6"><circle cx="49" cy="51" r="8.5"/><circle cx="71" cy="51" r="8.5"/></g><path d="M57.5 51 H62.5" stroke-width="2.6"/>'
  };
  // haut : couleur + décor ; bas, pieds : couleurs
  var TENUE = {
    civil: { haut: '#ffd27a', deco: '<path d="M38 104 H82 M38 118 H82" stroke="#ff6b5e" stroke-width="4"/>', bas: '#3aa7e8', pieds: '#ff6b5e' },
    boulanger: { chapeau: 'calot', haut: '#fffaf0', deco: '<path d="M48 84 V96 M72 84 V96" stroke-width="2.4"/><rect x="42" y="96" width="36" height="44" rx="4" fill="#f3dfb1"/><rect x="52" y="112" width="16" height="12" rx="2" fill="#f3dfb1" stroke-width="2"/>', bas: '#8a93a0', pieds: '#4a4460' },
    pompier: { chapeau: 'casquefeu', haut: '#27345e', deco: '<path d="M37 120 H83" stroke="#ffd23f" stroke-width="7"/><path d="M37 120 H83" stroke="#e9edf1" stroke-width="2.4"/><path d="M60 84 V136" stroke-width="2"/><rect x="64" y="94" width="12" height="9" rx="2" fill="#e2574c" stroke-width="2"/>', bas: '#27345e', pieds: '#2b2140', bottes: true, gants: '#c9853f',
      jambes: '<path d="M42 160 H57 M63 160 H78" stroke="#ffd23f" stroke-width="5"/>' },
    medecin: { haut: '#fffaf0', deco: '<path d="M52 84 L60 100 L68 84" fill="#bfe6ff"/><path d="M60 100 V136" stroke-width="2"/><path d="M48 84 Q42 112 54 116 Q64 118 66 104" stroke="#4a4460" stroke-width="3"/><circle cx="66" cy="102" r="4.5" fill="#cfd6dd" stroke-width="2"/><rect x="66" y="118" width="12" height="10" rx="2" fill="#fffaf0" stroke-width="2"/>', bas: '#58b89a', pieds: '#fffaf0', long: true },
    macon: { chapeau: 'casquechantier', haut: '#ff8a1f', deco: '<path d="M47 84 V136 M73 84 V136" stroke="#e9edf1" stroke-width="5"/><path d="M37 122 H83" stroke="#e9edf1" stroke-width="5"/>', sous: '#8fa3bd', bas: '#6b7f99', pieds: '#a8743a', gants: '#e2574c', securite: true },
    facteur: { chapeau: 'casquettefacteur', haut: '#2b4a8b', deco: '<path d="M37 98 H83" stroke="#ffd23f" stroke-width="5"/><path d="M44 84 L80 124" stroke="#a8743a" stroke-width="5"/><rect x="68" y="118" width="24" height="20" rx="4" fill="#c98b52"/><rect x="72" y="112" width="12" height="9" rx="1" fill="#fffaf0" stroke-width="2"/>', bas: '#27345e', pieds: '#2b2140' },
    agriculteur: { chapeau: 'paille', haut: '#e2574c', deco: '<path d="M37 98 H83 M37 112 H83 M48 84 V136 M72 84 V136" stroke="#b63a35" stroke-width="2"/><path d="M46 84 V100 M74 84 V100" stroke="#3f9c57" stroke-width="5"/><rect x="44" y="100" width="32" height="36" rx="3" fill="#3f9c57"/><rect x="53" y="108" width="14" height="10" rx="2" fill="#3f9c57" stroke-width="2"/>', bas: '#3f9c57', pieds: '#6b4a2b', bottes: true },
    mecanicien: { haut: '#3f6fb5', deco: '<path d="M60 84 V136" stroke-width="2"/><rect x="42" y="98" width="13" height="11" rx="2" fill="#3f6fb5" stroke-width="2"/><path d="M68 112 q6 -3 8 4 q-5 5 -8 -4Z" fill="#2b2140" stroke="none" opacity=".45"/><path d="M52 84 L60 94 L68 84" fill="#fffaf0"/>', bas: '#3f6fb5', pieds: '#2b2140' },
    veterinaire: { haut: '#58b89a', deco: '<path d="M50 84 L60 100 L70 84" fill="' + PEAU.mat + '" class="peau"/>' + g('translate(64 104) scale(.16)', patte), bas: '#58b89a', pieds: '#fffaf0' },
    electricien: { chapeau: 'casquetteorange', haut: '#6b7f99', deco: '<rect x="36" y="124" width="48" height="11" rx="3" fill="#a8743a"/><rect x="42" y="120" width="8" height="20" rx="2" fill="#ffc93c" stroke-width="2"/><rect x="68" y="122" width="10" height="16" rx="2" fill="#ff6b5e" stroke-width="2"/><path d="M52 84 L60 94 L68 84" fill="#fffaf0"/><path d="M66 100 l-5 8 h7 l-5 8" stroke="#ffc93c" stroke-width="2.6"/>', bas: '#4a5a73', pieds: '#2b2140' },
    cuisinier: { chapeau: 'toque', haut: '#fffaf0', deco: '<path d="M54 84 L44 136" stroke-width="2"/><g fill="' + E + '" stroke="none"><circle cx="54" cy="100" r="2.4"/><circle cx="68" cy="100" r="2.4"/><circle cx="52" cy="114" r="2.4"/><circle cx="68" cy="114" r="2.4"/><circle cx="50" cy="128" r="2.4"/><circle cx="68" cy="128" r="2.4"/></g><path d="M48 82 Q60 96 72 82 L68 92 Q60 98 52 92Z" fill="#ff6b5e"/>', bas: '#4a4460', pieds: '#2b2140' },
    pilote: { chapeau: 'casquettepilote', haut: '#fffaf0', deco: '<path d="M52 84 L60 92 L68 84" /><path d="M57 92 H63 L65 122 L60 128 L55 122Z" fill="#27345e"/><rect x="36" y="82" width="14" height="8" rx="2" fill="#27345e"/><rect x="70" y="82" width="14" height="8" rx="2" fill="#27345e"/><path d="M39 84v4M43 84v4M47 84v4M73 84v4M77 84v4M81 84v4" stroke="#f2b632" stroke-width="2"/>', bas: '#27345e', pieds: '#2b2140' },
    bibliothecaire: { chapeau: 'lunettes', haut: '#b565c9', deco: '<path d="M52 84 L60 136 L68 84" fill="#ffe27a"/><g fill="#fffaf0" stroke-width="2"><circle cx="50" cy="106" r="2.6"/><circle cx="49" cy="122" r="2.6"/></g>' + g('translate(66 108) scale(.2)', O.livre), bas: '#4a4460', pieds: '#a8743a' }
  };
  function cheveux(style, c) {
    var dos = '', face = '<path d="M33 50 Q30 20 60 20 Q90 20 87 50 Q80 34 60 33 Q40 34 33 50Z" fill="' + c + '"/>';
    if (style === 'long') dos = '<path d="M30 50 Q26 20 60 18 Q94 20 90 50 V84 Q90 94 80 94 H40 Q30 94 30 84Z" fill="' + c + '"/>';
    if (style === 'chignon') dos = '<circle cx="60" cy="15" r="11" fill="' + c + '"/>';
    if (style === 'queue') dos = '<path d="M84 34 Q108 36 102 78 Q94 66 84 56Z" fill="' + c + '"/>';
    if (style === 'tresses') dos = '<g fill="' + c + '"><ellipse cx="30" cy="62" rx="6" ry="9"/><ellipse cx="29" cy="78" rx="5.5" ry="8"/><ellipse cx="29" cy="92" rx="5" ry="7"/><ellipse cx="90" cy="62" rx="6" ry="9"/><ellipse cx="91" cy="78" rx="5.5" ry="8"/><ellipse cx="91" cy="92" rx="5" ry="7"/></g>';
    if (style === 'boucles') { face = '<g fill="' + c + '"><circle cx="36" cy="40" r="10"/><circle cx="42" cy="27" r="11"/><circle cx="56" cy="20" r="11"/><circle cx="70" cy="22" r="11"/><circle cx="81" cy="31" r="10"/><circle cx="85" cy="44" r="9"/></g>'; }
    if (style === 'barbe') face += '<path d="M34 54 Q36 84 60 84 Q84 84 86 54 Q78 68 60 68 Q42 68 34 54Z" fill="' + c + '"/>';
    return { dos: dos, face: face };
  }
  // porte : { chapeau, haut, gants, pieds } ; absent = tout porté. `habits` : pour s'habiller, ce qui est enfilé.
  function perso(metier, p, porte) {
    var T = TENUE[metier] || TENUE.civil, C = TENUE.civil, tout = !porte; porte = porte || {};
    var peau = PEAU[p.peau] || PEAU.clair, ch = cheveux(p.coiffure, p.cheveux);
    var haut = tout || porte.haut, pieds = tout || porte.pieds, gants = (tout || porte.gants) && T.gants, chap = tout || porte.chapeau;
    var ht = haut ? T : (T.sous ? { haut: T.sous, deco: '' } : C), bas = tout || !('haut' in porte) || T.sous || porte.haut ? T.bas : T.bas;
    var s = ch.dos;
    // jambes et pieds
    s += '<rect x="42" y="132" width="15" height="42" rx="4" fill="' + bas + '"/><rect x="63" y="132" width="15" height="42" rx="4" fill="' + bas + '"/>' + (T.jambes || '');
    if (pieds) {
      if (T.bottes) s += '<path d="M40 154 H58 V176 Q58 182 50 182 H36 Q32 174 40 172Z" fill="' + T.pieds + '"/><path d="M62 154 H80 V172 Q88 174 84 182 H70 Q62 182 62 176Z" fill="' + T.pieds + '"/>';
      else s += '<path d="M40 170 H58 V182 H36 Q32 172 40 170Z" fill="' + T.pieds + '"/><path d="M62 170 H80 Q88 172 84 182 H62Z" fill="' + T.pieds + '"/>' + (T.securite ? '<path d="M36 182 Q33 174 40 172 M84 182 Q87 174 80 172" stroke="#ffc93c" stroke-width="4"/>' : '');
    } else s += '<ellipse cx="48" cy="179" rx="10" ry="5" fill="#fffaf0"/><ellipse cx="72" cy="179" rx="10" ry="5" fill="#fffaf0"/><path d="M42 172 H56 M64 172 H78" stroke="#ff6b5e" stroke-width="3"/>';
    // bras
    var manche = ht.haut;
    s += '<g class="brasg">' + trait('M40 92 Q24 106 26 128', manche, 11) + '<circle cx="26" cy="131" r="' + (gants ? 8.5 : 7) + '" fill="' + (gants ? T.gants : peau) + '"/></g>';
    s += '<g class="brasd">' + trait('M80 92 Q96 106 94 128', manche, 11) + '<circle cx="94" cy="131" r="' + (gants ? 8.5 : 7) + '" fill="' + (gants ? T.gants : peau) + '"/></g>';
    // torse
    s += '<path d="M36 94 Q36 82 48 82 H72 Q84 82 84 94 V' + (ht.long ? 150 : 138) + ' H36Z" fill="' + ht.haut + '"/>' + (ht.deco || '').replace(PEAU.mat + '" class="peau"', peau + '"');
    // tête
    s += '<rect x="54" y="70" width="12" height="14" fill="' + peau + '"/><circle cx="60" cy="50" r="27" fill="' + peau + '"/>' + ch.face;
    s += '<g fill="' + E + '" stroke="none"><circle cx="49.5" cy="51" r="3.3" class="oeil"/><circle cx="70.5" cy="51" r="3.3" class="oeil"/></g><circle cx="42" cy="60" r="4.5" fill="#ff8f85" stroke="none" opacity=".55"/><circle cx="78" cy="60" r="4.5" fill="#ff8f85" stroke="none" opacity=".55"/>' +
      '<path d="M51 61 Q60 69 69 61" stroke-width="2.8"/>';
    if (chap && T.chapeau) s += CHAPEAU[T.chapeau];
    return s;
  }

  /* ───────────── les habits à enfiler (100 × 100) ───────────── */
  function tete(ch) { return g('translate(-16 14) scale(1.1)', CHAPEAU[ch]); }
  var H = {
    casquefeu: tete('casquefeu'), casquechantier: tete('casquechantier'), toque: g('translate(-16 26) scale(1.1)', CHAPEAU.toque), paille: g('translate(-10 22)', CHAPEAU.paille), casquettepilote: tete('casquettepilote'),
    vestefeu: '<path d="M30 14 L10 30 L4 70 L22 74 L26 48 V90 H74 V48 L78 74 L96 70 L90 30 L70 14 Q50 26 30 14Z" fill="#27345e"/><path d="M26 66 H74" stroke="#ffd23f" stroke-width="8"/><path d="M26 66 H74" stroke="#e9edf1" stroke-width="2.6"/><path d="M50 22 V90" stroke-width="2"/><path d="M7 56 L24 60 M93 56 L76 60" stroke="#ffd23f" stroke-width="5"/>',
    gilet: '<path d="M32 12 L16 22 V88 H84 V22 L68 12 Q64 34 50 40 Q36 34 32 12Z" fill="#ff8a1f"/><path d="M30 24 V88 M70 24 V88" stroke="#e9edf1" stroke-width="7"/><path d="M16 66 H84" stroke="#e9edf1" stroke-width="7"/><path d="M50 40 V88" stroke-width="2"/>',
    bottes: '<path d="M14 10 H42 V62 Q62 64 58 86 H14Z" fill="#2b2140" stroke="#6c6787"/><path d="M58 10 H86 V86 H42 Q38 64 58 62Z" fill="#2b2140" stroke="#6c6787"/><path d="M14 22 H42 M58 22 H86" stroke="#ffd23f" stroke-width="5"/>',
    gantsfeu: '<path d="M8 50 Q4 36 12 34 L18 44 V16 Q24 8 28 16 V10 Q34 2 38 12 V16 Q44 10 46 20 V60 Q46 84 28 84 Q10 84 8 50Z" fill="#c9853f"/><path d="M92 50 Q96 36 88 34 L82 44 V16 Q76 8 72 16 V10 Q66 2 62 12 V16 Q56 10 54 20 V60 Q54 84 72 84 Q90 84 92 50Z" fill="#c9853f"/><path d="M12 70 H44 M56 70 H88" stroke-width="2.4"/>',
    gantschantier: '<path d="M8 50 Q4 36 12 34 L18 44 V16 Q24 8 28 16 V10 Q34 2 38 12 V16 Q44 10 46 20 V60 Q46 84 28 84 Q10 84 8 50Z" fill="#e2574c"/><path d="M92 50 Q96 36 88 34 L82 44 V16 Q76 8 72 16 V10 Q66 2 62 12 V16 Q56 10 54 20 V60 Q54 84 72 84 Q90 84 92 50Z" fill="#e2574c"/><path d="M12 70 H44 M56 70 H88" stroke="#fffaf0" stroke-width="5"/>',
    chaussures: '<path d="M8 44 H34 Q38 58 54 60 Q66 62 64 80 H8Z" fill="#a8743a" transform="translate(0 -22)"/><path d="M50 60 Q62 62 62 78" stroke="#ffc93c" stroke-width="6" transform="translate(0 -22)"/><path d="M36 60 H62 Q66 74 82 76 Q94 78 92 96 H36Z" fill="#a8743a" transform="translate(0 -6)"/><path d="M78 76 Q90 78 90 94" stroke="#ffc93c" stroke-width="6" transform="translate(0 -6)"/><path d="M8 54 H64 M36 86 H92" stroke-width="4"/>',
    sandales: '<ellipse cx="30" cy="50" rx="18" ry="38" fill="#3aa7e8" transform="rotate(-8 30 50)"/><ellipse cx="70" cy="50" rx="18" ry="38" fill="#3aa7e8" transform="rotate(8 70 50)"/><path d="M16 44 L30 26 L42 46 M58 46 L70 26 L84 44" stroke="#ffc93c" stroke-width="6"/>',
    echarpe: '<path d="M14 20 Q50 44 86 20 L90 38 Q50 62 10 38Z" fill="#ff6b5e"/><path d="M56 44 L74 40 L80 90 H58Z" fill="#ff6b5e"/><path d="M60 80 H79 M24 30 L20 42 M40 38 L38 50 M72 32 L78 42" stroke="#fffaf0" stroke-width="3"/>'
  };

  /* ───────────── la ville (1180 × 740) ───────────── */
  // où est posé chaque lieu : x, y du coin haut gauche et échelle. Les boutons des missions se posent dessus.
  var PLAN = {
    ferme: [40, 150, 0.9], bibliotheque: [250, 158, 0.86], cabinet: [440, 162, 0.84], poste: [626, 162, 0.84], restaurant: [812, 158, 0.86], aeroport: [990, 150, 0.9],
    boulangerie: [60, 420, 1.06], caserne: [300, 414, 1.1], chantier: [540, 420, 1.06], garage: [760, 420, 1.06], clinique: [960, 426, 1.02]
  };
  function arbre(x, y, k) { return g('translate(' + x + ' ' + y + ') scale(' + (k || 1) + ')', '<rect x="-5" y="-6" width="10" height="26" fill="#a8743a"/><circle cx="0" cy="-22" r="22" fill="#5fbf6b"/><circle cx="-14" cy="-8" r="13" fill="#5fbf6b"/><circle cx="14" cy="-8" r="13" fill="#5fbf6b"/>', 'arbre'); }
  function nuage(x, y, k, cls) { return g('translate(' + x + ' ' + y + ') scale(' + k + ')', '<path d="M0 30 Q-14 30 -14 18 Q-14 6 0 8 Q4 -10 24 -6 Q36 -18 52 -4 Q72 -6 72 12 Q84 14 82 24 Q80 30 70 30Z" fill="#fffaf0" stroke-width="2.6"/>', 'nuage ' + cls); }
  function ville(gens) {
    var s = '<defs><linearGradient id="vciel" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#9fdcff"/><stop offset="1" stop-color="#e4f6ff"/></linearGradient></defs>';
    s += '<rect x="-400" y="-300" width="1980" height="700" fill="url(#vciel)" stroke="none"/>';
    s += '<g class="soleil" transform="translate(1090 70)"><g class="rayons" stroke="#ffc93c" stroke-width="7"><path d="M0 -62 V-48 M0 62 V48 M-62 0 H-48 M62 0 H48 M-44 -44 L-34 -34 M44 44 L34 34 M-44 44 L-34 34 M44 -44 L34 -34"/></g><circle r="36" fill="#ffc93c"/></g>';
    s += nuage(120, 40, 1.2, 'n1') + nuage(520, 20, 0.9, 'n2') + nuage(830, 70, 1.05, 'n3');
    s += '<g class="vol">' + g('translate(-60 96) scale(.55)', O.avion) + '</g>';
    s += '<path d="M-400 250 Q-100 150 180 220 Q420 140 640 210 Q900 130 1180 220 Q1400 170 1580 240 V400 H-400Z" fill="#b7e39a" stroke-width="2.6"/>';
    s += '<rect x="-400" y="270" width="1980" height="900" fill="#9bd67a" stroke="none"/>';
    // rangée du fond
    ['ferme', 'bibliotheque', 'cabinet', 'poste', 'restaurant', 'aeroport'].forEach(function (k) { var p = PLAN[k]; s += g('translate(' + p[0] + ' ' + p[1] + ') scale(' + p[2] + ')', L[k], 'lieu'); });
    s += arbre(232, 286, 0.8) + arbre(422, 290, 0.7) + arbre(796, 288, 0.75) + arbre(978, 290, 0.7);
    // la rue du haut
    s += '<rect x="-400" y="312" width="1980" height="58" fill="#8d8fa3"/><path d="M-400 341 H1580" stroke="#fffaf0" stroke-width="4" stroke-dasharray="26 22"/>';
    s += '<g class="roule r1">' + g('translate(0 318) scale(.5)', V.camion.replace(ciel, '').replace(sol('#c9ccd6'), '')) + '</g>';
    // rangée de devant
    ['boulangerie', 'caserne', 'chantier', 'garage', 'clinique'].forEach(function (k) { var p = PLAN[k]; s += g('translate(' + p[0] + ' ' + p[1] + ') scale(' + p[2] + ')', L[k], 'lieu'); });
    s += arbre(286, 596, 0.9) + arbre(752, 596, 0.8) + arbre(1168, 590, 0.9) + arbre(22, 596, 0.8);
    // la rue du bas
    s += '<rect x="-400" y="612" width="1980" height="66" fill="#8d8fa3"/><path d="M-400 645 H1580" stroke="#fffaf0" stroke-width="4" stroke-dasharray="26 22"/>';
    s += '<g class="roule r2">' + g('translate(0 612) scale(.56)', V.collecte.replace(ciel, '').replace(sol('#c9ccd6'), '').replace(/<rect x="120"[^>]*>/, '').replace(/<rect x="125"[^>]*>/, '')) + '</g>';
    // les habitants
    if (gens) gens.forEach(function (h) { s += g('translate(' + h[2] + ' ' + h[3] + ') scale(' + (h[4] || 0.42) + ')', '<g class="habitant">' + perso(h[0], h[1]) + '</g>'); });
    s += '<g class="fleurs" stroke-width="2">';
    for (var i = 0; i < 14; i++) { var x = 30 + i * 86 + (i % 3) * 14, y = 700 + (i % 2) * 16; s += '<circle cx="' + x + '" cy="' + y + '" r="6" fill="' + ['#ff6b5e', '#fffaf0', '#ffc93c'][i % 3] + '"/><circle cx="' + x + '" cy="' + y + '" r="2" fill="#f2b632" stroke="none"/>'; }
    return s + '</g>';
  }
  // l'accueil : quatre habitants devant deux maisons
  function heros(gens) {
    var s = '<ellipse cx="260" cy="400" rx="250" ry="34" fill="#9bd67a"/>' + g('translate(20 70) scale(1.18)', L.boulangerie) + g('translate(262 56) scale(1.26)', L.caserne);
    s += nuage(60, 10, 0.9, 'n1') + nuage(360, 0, 0.7, 'n3');
    gens.forEach(function (h, i) { s += g('translate(' + (24 + i * 122) + ' ' + (226 + (i % 2) * 14) + ')', '<g class="habitant h' + i + '">' + perso(h[0], h[1]) + '</g>'); });
    return s;
  }

  // art('o:truelle'), 'l:ferme', 'v:ble', 'h:toque', 'p:macon:f' (il faut alors la table des gens)
  function contenu(spec, gens) {
    var m = String(spec).split(':'), t = m[0], k = m[1];
    if (t === 'o') return O[k] ? { vb: '0 0 100 100', s: O[k] } : null;
    if (t === 'l') return L[k] ? { vb: '0 0 200 170', s: L[k] } : null;
    if (t === 'f') return api.figure ? api.figure(m.slice(1)) : null;   // dessins-grands.js
    if (t === 'v') return V[k] ? { vb: '0 0 160 120', s: V[k] } : null;
    if (t === 'h') return H[k] ? { vb: '0 0 100 100', s: H[k] } : null;
    if (t === 'p') { var p = gens && gens[k] && gens[k][m[2]]; return p && TENUE[k] ? { vb: '-4 -6 128 196', s: perso(k, p) } : null; }
    return null;
  }
  function art(spec, gens, cls) { var c = contenu(spec, gens); return c ? svg(c.vb, c.s, (cls || '') + ' art-' + String(spec).charAt(0)) : ''; }

  var api = {
    art: art, existe: function (spec, gens) { return !!contenu(spec, gens); }, svg: svg, perso: perso, ville: ville, heros: heros, PLAN: PLAN, V: V,
    outils: Object.keys(O), lieux: Object.keys(L), vignettes: Object.keys(V), habits: Object.keys(H), tenues: Object.keys(TENUE)
  };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Dessin = api;
})(this);
