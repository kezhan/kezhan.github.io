// La tirelire et la petite épicerie : tous les dessins (SVG). Les pièces et les billets sont inventés pour le jeu :
// une feuille, des pointillés, la valeur écrite en très gros. Ils rappellent des euros sans en copier les dessins.
(function () {
  'use strict';
  var E = '#2b2140';   // l'encre des contours
  function svg(vb, corps, cl) { return '<svg class="' + (cl || '') + '" viewBox="' + vb + '" aria-hidden="true" focusable="false">' + corps + '</svg>'; }

  /* ───────────── pièces ───────────── */
  var METAL = { cuivre: ['#e4683f', '#a9401f', '#ffb090'], or: ['#ffd447', '#e3a116', '#fff0a8'], argent: ['#e6ebf2', '#aeb8c6', '#ffffff'] };
  // les diamètres des vraies pièces, en millimètres
  var DIAM = { 1: 16.25, 2: 18.75, 5: 21.25, 10: 19.75, 20: 22.25, 50: 24.25, 100: 23.25, 200: 25.75 };
  function piece(v) {
    var n = v >= 100 ? v / 100 : v, mot = v >= 100 ? 'euro' : 'centime', bord, face;
    if (v === 100) { bord = METAL.or; face = METAL.argent; } else if (v === 200) { bord = METAL.argent; face = METAL.or; } else bord = face = METAL[v <= 5 ? 'cuivre' : 'or'];
    var deux = v >= 100, taille = String(n).length > 1 ? 36 : 44;
    return svg('0 0 100 100',
      '<circle cx="50" cy="50" r="47" fill="' + bord[0] + '" stroke="' + E + '" stroke-width="5"/>' +
      '<circle cx="50" cy="50" r="' + (deux ? 33 : 38) + '" fill="' + face[0] + '" stroke="' + (deux ? E : bord[1]) + '" stroke-width="' + (deux ? 2.5 : 3) + '"' + (deux ? '' : ' stroke-dasharray="1 6" stroke-linecap="round"') + '/>' +
      (deux ? '<circle cx="50" cy="50" r="40.5" fill="none" stroke="' + bord[1] + '" stroke-width="3" stroke-dasharray="1 6.1" stroke-linecap="round"/>' : '') +
      '<path d="M24 34a30 30 0 0 1 22-13" fill="none" stroke="' + face[2] + '" stroke-width="5" stroke-linecap="round" opacity=".9"/>' +
      '<path d="M50 ' + (deux ? 21 : 16) + 'q6 4 0 9q-6-5 0-9z" fill="' + E + '" opacity=".55"/>' +
      '<text x="50" y="' + (deux ? (taille > 40 ? 65 : 63) : (taille > 40 ? 61 : 59)) + '" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="' + taille + '" fill="' + E + '">' + n + '</text>' +
      '<text x="50" y="' + (deux ? 78 : 76) + '" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="' + (deux ? 12 : 11.5) + '" letter-spacing="' + (deux ? 1 : 0.2) + '" fill="' + E + '">' + mot + (n > 1 ? 's' : '') + '</text>', 'sou-d');
  }
  /* ───────────── billets ───────────── */
  // 5 gris, 10 rouge, 20 bleu, 50 orange, comme les vrais
  var PAPIER = { 500: ['#d6d9d4', '#9aa39b'], 1000: ['#ffc0bd', '#e57f7c'], 2000: ['#b5d6f7', '#6ea6de'], 5000: ['#ffd29a', '#eb9a3c'] };
  var LARGE = { 500: 46, 1000: 49, 2000: 52, 5000: 55 };
  function billet(v) {
    var c = PAPIER[v], n = v / 100;
    return svg('0 0 200 108',
      '<rect x="3" y="3" width="194" height="102" rx="12" fill="' + c[0] + '" stroke="' + E + '" stroke-width="5"/>' +
      '<rect x="12" y="12" width="176" height="84" rx="7" fill="none" stroke="' + c[1] + '" stroke-width="3" stroke-dasharray="2 7" stroke-linecap="round"/>' +
      '<circle cx="150" cy="50" r="26" fill="' + c[1] + '" opacity=".55"/><path d="M150 30q16 12 0 38q-16-26 0-38z" fill="#fff" opacity=".7"/><path d="M150 36v30" stroke="' + c[1] + '" stroke-width="3" stroke-linecap="round"/>' +
      '<text x="64" y="70" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="62" fill="' + E + '">' + n + '</text>' +
      '<text x="64" y="91" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="15" letter-spacing="1.5" fill="' + E + '">euros</text>' +
      '<text x="150" y="92" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="700" font-size="9.5" letter-spacing="1" fill="' + E + '" opacity=".7">BILLET DE JEU</text>' +
      '<text x="182" y="27" text-anchor="end" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="16" fill="' + E + '" opacity=".75">' + n + '</text>', 'sou-d');
  }
  // une pièce ou un billet à sa taille : --d est sa largeur en « millimètres de jeu »
  function sou(v, echelle) {
    var b = v >= 500, d = (b ? LARGE[v] : DIAM[v]) * (echelle || 1);
    return '<span class="sou' + (b ? ' billet' : '') + '" style="--d:' + d.toFixed(2) + '" data-v="' + v + '">' + (b ? billet(v) : piece(v)) + '</span>';
  }

  /* ───────────── l'étal : fruits, rayon, gros articles ───────────── */
  var T = ' stroke="' + E + '" stroke-width="4" stroke-linejoin="round" stroke-linecap="round"';
  var feuille = '<path d="M52 24q14-16 30-8q-8 16-30 8z" fill="#58b85c"' + T + '/><path d="M50 30q-1-10 4-16" fill="none"' + T + '/>';
  var OBJ = {
    pomme: '<path d="M50 32c-10-10-34-6-34 20c0 20 14 38 26 38c4 0 5-2 8-2s4 2 8 2c12 0 26-18 26-38c0-26-24-30-34-20z" fill="#ee4b4b"' + T + '/><path d="M26 48q2-10 10-13" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".7"/>' + feuille,
    poire: '<path d="M50 20c-9 0-13 8-13 18c0 10-17 16-17 34c0 12 12 20 30 20s30-8 30-20c0-18-17-24-17-34c0-10-4-18-13-18z" fill="#c8d94a"' + T + '/><path d="M50 20q0-8 6-12" fill="none"' + T + '/><path d="M30 70q1-9 8-14" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".7"/>',
    citron: '<path d="M10 52q6-4 10-12c8-16 32-22 48-10q10 8 22 8q-4 6-6 14c-4 18-30 28-50 16q-10-6-24-16z" fill="#ffe14a"' + T + '/><path d="M32 40q8-10 20-11" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".8"/>',
    tomate: '<ellipse cx="50" cy="58" rx="36" ry="32" fill="#f0553f"' + T + '/><path d="M50 30l-14-8l10 12l-16 2l16 4l-4 12l8-10l8 10l-4-12l16-4l-16-2l10-12z" fill="#4caf58"' + T + '/><path d="M24 54q2-10 9-14" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".7"/>',
    carotte: '<path d="M62 30c12 6 12 20 4 28L26 92q-8 2-10-6L44 34q8-10 18-4z" fill="#f58a2e"' + T + '/><path d="M60 30q-2-14-12-20M64 30q4-12 16-16M68 34q12-6 22 0" fill="none" stroke="#4caf58" stroke-width="6" stroke-linecap="round"/><path d="M44 52l8 6M34 68l8 6" fill="none"' + T + '/>',
    oeuf: '<path d="M50 10c-18 0-32 28-32 48c0 20 14 32 32 32s32-12 32-32c0-20-14-48-32-48z" fill="#fff3dc"' + T + '/><path d="M32 46q3-14 12-20" fill="none" stroke="#fff" stroke-width="6" stroke-linecap="round"/><circle cx="62" cy="62" r="3" fill="#e0c9a0"/><circle cx="54" cy="74" r="2.500" fill="#e0c9a0"/>',
    cerise: '<path d="M46 46Q50 24 70 10" fill="none" stroke="#4c8f3a" stroke-width="5" stroke-linecap="round"/><path d="M70 10q18-4 22 10q-16 6-22-10z" fill="#58b85c"' + T + '/><circle cx="46" cy="64" r="28" fill="#e6344a"' + T + '/><path d="M30 58q2-9 10-13" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".8"/>',
    fraise: '<path d="M50 94C28 82 14 62 16 44c1-12 16-18 34-18s33 6 34 18c2 18-12 38-34 50z" fill="#ef3f52"' + T + '/><path d="M50 30l-18-10l8 14l-14 6h48l-14-6l8-14z" fill="#4caf58"' + T + '/><g fill="#ffe9a8"><circle cx="36" cy="52" r="2.800"/><circle cx="52" cy="50" r="2.800"/><circle cx="66" cy="54" r="2.800"/><circle cx="42" cy="66" r="2.800"/><circle cx="58" cy="66" r="2.800"/><circle cx="50" cy="80" r="2.800"/></g>',
    biscuit: '<circle cx="50" cy="52" r="38" fill="#e0a45a"' + T + '/><g fill="#6b3d1e"><circle cx="36" cy="40" r="5"/><circle cx="60" cy="36" r="4.500"/><circle cx="66" cy="58" r="5.500"/><circle cx="42" cy="64" r="5"/><circle cx="54" cy="76" r="4"/><circle cx="28" cy="58" r="3.500"/></g>',
    pain: '<path d="M14 78C6 62 20 30 46 18c22-10 40-4 42 8c2 16-18 46-44 58c-14 6-26 2-30-6z" fill="#e3a651"' + T + '/><path d="M34 46l12 10M48 36l12 10M62 26l12 10M24 60l10 8" fill="none" stroke="#b8742c" stroke-width="5" stroke-linecap="round"/>',
    lait: '<path d="M38 8h24v14c0 6 12 12 12 24v40q0 6-6 6H32q-6 0-6-6V46c0-12 12-18 12-24z" fill="#f6fbff"' + T + '/><rect x="36" y="4" width="28" height="10" rx="3" fill="#4aa3e8"' + T + '/><rect x="26" y="52" width="48" height="24" fill="#bfe1fb" stroke="' + E + '" stroke-width="4"/><path d="M40 64h20" stroke="#4aa3e8" stroke-width="6" stroke-linecap="round"/>',
    confiture: '<rect x="22" y="30" width="56" height="62" rx="12" fill="#c2334d"' + T + '/><rect x="18" y="14" width="64" height="20" rx="6" fill="#fff"' + T + '/><path d="M18 24h64" stroke="#ef8fa0" stroke-width="5"/><rect x="32" y="50" width="36" height="24" rx="5" fill="#fff8ea"' + T + '/><circle cx="50" cy="62" r="6" fill="#e6344a"/>',
    miel: '<path d="M24 34h52q8 16 4 40q-2 18-10 18H30q-8 0-10-18q-4-24 4-40z" fill="#f6b21d"' + T + '/><rect x="22" y="16" width="56" height="18" rx="6" fill="#8a5a2b"' + T + '/><path d="M40 52l10-6l10 6v12l-10 6l-10-6z" fill="#ffe08a"' + T + '/>',
    fromage: '<path d="M8 62L78 22q14 12 14 40v22H8z" fill="#ffd24a"' + T + '/><path d="M8 62h84" fill="none"' + T + '/><circle cx="32" cy="74" r="6" fill="#e3a116"/><circle cx="60" cy="72" r="8" fill="#e3a116"/><circle cx="76" cy="46" r="5" fill="#e3a116"/><circle cx="56" cy="48" r="4" fill="#e3a116"/>',
    jus: '<path d="M28 30h44v56q0 6-6 6H34q-6 0-6-6z" fill="#ff9d2e"' + T + '/><path d="M28 30l10-16h24l10 16z" fill="#fff8ea"' + T + '/><path d="M58 14l10-10" fill="none"' + T + '/><circle cx="50" cy="60" r="13" fill="#ffd24a"' + T + '/><path d="M50 47v26M37 60h26" stroke="' + E + '" stroke-width="3"/>',
    panier: '<path d="M22 50Q50 0 78 50" fill="none" stroke="#a9682d" stroke-width="7" stroke-linecap="round"/><circle cx="36" cy="46" r="13" fill="#ee4b4b"' + T + '/><circle cx="62" cy="44" r="13" fill="#ffe14a"' + T + '/><path d="M44 30l8 22l8-22z" fill="#58b85c"' + T + '/><path d="M10 50h80l-8 36q-1 6-8 6H26q-7 0-8-6z" fill="#d99a4e"' + T + '/><path d="M16 64h68M20 78h60M34 52l4 38M50 52v40M66 52l-4 38" stroke="#a9682d" stroke-width="3.500" stroke-linecap="round"/>',
    gateau: '<rect x="14" y="52" width="72" height="36" rx="8" fill="#f7c7a3"' + T + '/><path d="M14 62q9 10 18 0t18 0t18 0t18 0v-6q0-6-6-6H20q-6 0-6 6z" fill="#fff"' + T + '/><rect x="26" y="30" width="48" height="22" rx="7" fill="#f29bb2"' + T + '/><path d="M26 38q8 8 16 0t16 0t16 0" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round"/><path d="M50 30V18" stroke="' + E + '" stroke-width="5" stroke-linecap="round"/><circle cx="50" cy="13" r="7" fill="#e6344a"' + T + '/><path d="M8 90h84" fill="none"' + T + '/>',
    cagette: '<circle cx="30" cy="40" r="14" fill="#ff9d2e"' + T + '/><circle cx="52" cy="34" r="14" fill="#ee4b4b"' + T + '/><circle cx="72" cy="42" r="13" fill="#c8d94a"' + T + '/><path d="M8 48h84v40q0 4-4 4H12q-4 0-4-4z" fill="#e2b06a"' + T + '/><path d="M8 62h84M8 76h84" stroke="' + E + '" stroke-width="3.500"/><path d="M24 48v44M76 48v44" stroke="#a9682d" stroke-width="5"/>'
  };
  function objet(id) { return svg('0 0 100 100', OBJ[id] || OBJ.pomme, 'objet'); }

  /* ───────────── Marcel, le hérisson épicier ───────────── */
  function marchand(tablier) {
    tablier = tablier || '#3f9d6b';
    return svg('0 0 200 200',
      '<g class="m-corps">' +
      '<path class="m-piquants" d="M40 150L20 132l12-6L14 104l16-2L18 76l18 4L32 52l20 10l4-26l16 18l12-26l10 24l16-20l6 24l20-12l-2 26l22-4l-10 24l20 4l-16 20l16 12l-22 14z" fill="#8a5a2b"' + T + '/>' +
      '<ellipse cx="100" cy="128" rx="58" ry="56" fill="#f6dfb8"' + T + '/>' +
      '<path d="M58 150q42 26 84 0v34q-42 14-84 0z" fill="' + tablier + '"' + T + '/><path d="M86 168h28" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".8"/>' +
      '<circle cx="50" cy="84" r="12" fill="#f6dfb8"' + T + '/><circle cx="150" cy="84" r="12" fill="#f6dfb8"' + T + '/>' +
      '<g class="m-yeux"><ellipse cx="80" cy="112" rx="6.500" ry="8.500" fill="' + E + '"/><ellipse cx="120" cy="112" rx="6.500" ry="8.500" fill="' + E + '"/><circle cx="82" cy="109" r="2.200" fill="#fff"/><circle cx="122" cy="109" r="2.200" fill="#fff"/></g>' +
      '<ellipse cx="100" cy="126" rx="9" ry="7" fill="' + E + '"/>' +
      '<path class="m-sourire" d="M84 138q16 14 32 0" fill="none"' + T + '/><path class="m-oh" d="M92 142q8-7 16 0" fill="none"' + T + '/>' +
      '<circle cx="66" cy="130" r="8" fill="#f7a9a0" opacity=".7"/><circle cx="134" cy="130" r="8" fill="#f7a9a0" opacity=".7"/>' +
      '<g class="m-bras"><path d="M150 150q24-6 30-28" fill="none" stroke="#f6dfb8" stroke-width="16" stroke-linecap="round"/><path d="M150 150q24-6 30-28" fill="none" stroke="' + E + '" stroke-width="4" stroke-linecap="round" opacity="0"/></g>' +
      '</g>', 'marchand');
  }

  /* ───────────── Pépite, la tirelire ───────────── */
  function tirelire(couleur, ombre) {
    couleur = couleur || '#f7a6b8'; ombre = ombre || '#e07f97';
    return svg('0 0 200 160',
      '<g class="t-corps"><path d="M172 84q16-2 14-16q-2-10-10-6" fill="none" stroke="' + ombre + '" stroke-width="7" stroke-linecap="round"/>' +
      '<rect x="52" y="118" width="22" height="34" rx="9" fill="' + ombre + '"' + T + '/><rect x="124" y="118" width="22" height="34" rx="9" fill="' + ombre + '"' + T + '/>' +
      '<ellipse cx="100" cy="88" rx="74" ry="56" fill="' + couleur + '"' + T + '/>' +
      '<path d="M60 44L48 18q22 2 30 20z" fill="' + ombre + '"' + T + '/>' +
      '<rect x="84" y="34" width="46" height="9" rx="4.500" fill="' + E + '"/>' +
      '<ellipse cx="38" cy="96" rx="22" ry="18" fill="' + ombre + '"' + T + '/><circle cx="31" cy="96" r="4" fill="' + E + '"/><circle cx="45" cy="96" r="4" fill="' + E + '"/>' +
      '<g class="t-oeil"><circle cx="70" cy="70" r="6" fill="' + E + '"/><circle cx="72" cy="68" r="2" fill="#fff"/></g>' +
      '<path d="M120 60q22 2 32 18" fill="none" stroke="#fff" stroke-width="7" stroke-linecap="round" opacity=".55"/></g>', 'tirelire');
  }

  /* ───────────── la devanture, sur l'accueil ───────────── */
  function devanture() {
    function etal(x, y, id, s) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + (s || 0.5) + ')">' + OBJ[id] + '</g>'; }
    var bandes = '', i;
    for (i = 0; i < 9; i++) bandes += '<path d="M' + (60 + i * 60) + ' 96h60l10 64q-35 26-70 0z" fill="' + (i % 2 ? '#fff8ea' : '#3f9d6b') + '"' + T + '/>';
    return svg('0 0 660 470',
      '<rect x="70" y="60" width="520" height="380" rx="10" fill="#ffe3b3"' + T + '/>' +
      '<rect x="70" y="60" width="520" height="52" fill="#f2b96a"' + T + '/>' +
      '<rect x="190" y="18" width="280" height="64" rx="14" fill="#2f5d50"' + T + '/><text x="330" y="63" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="40" fill="#fff8ea" letter-spacing="2">ÉPICERIE</text>' +
      '<rect x="100" y="200" width="270" height="170" rx="8" fill="#cdeefd"' + T + '/><path d="M100 286h270M235 200v170" stroke="' + E + '" stroke-width="4"/>' +
      '<path d="M120 220l40 40M150 216l24 24" stroke="#fff" stroke-width="6" stroke-linecap="round" opacity=".8"/>' +
      etal(112, 232, 'pain') + etal(170, 234, 'fromage') + etal(250, 232, 'confiture') + etal(308, 232, 'miel') +
      etal(112, 290, 'lait') + etal(170, 292, 'gateau') + etal(250, 290, 'jus') + etal(308, 292, 'biscuit') +
      '<rect x="420" y="190" width="130" height="250" rx="8" fill="#c9784a"' + T + '/><rect x="438" y="208" width="94" height="96" rx="6" fill="#cdeefd"' + T + '/><circle cx="436" cy="330" r="7" fill="#ffd447"' + T + '/>' +
      '<rect x="456" y="226" width="58" height="34" rx="6" fill="#fff8ea"' + T + '/><text x="485" y="250" text-anchor="middle" font-family="\'Baloo 2\',system-ui,sans-serif" font-weight="800" font-size="14" fill="' + E + '">OUVERT</text>' +
      '<g class="store">' + bandes + '</g>' +
      '<path d="M84 384h302l-10 56H94z" fill="#e2b06a"' + T + '/><path d="M90 408h290" stroke="' + E + '" stroke-width="3.500"/>' +
      etal(96, 348, 'pomme', 0.46) + etal(136, 344, 'poire', 0.46) + etal(178, 348, 'tomate', 0.46) + etal(220, 344, 'citron', 0.46) + etal(262, 348, 'pomme', 0.46) + etal(304, 346, 'carotte', 0.46) + etal(338, 348, 'fraise', 0.46) +
      '<path d="M30 440h600" stroke="' + E + '" stroke-width="5" stroke-linecap="round"/>', 'devanture');
  }

  /* ───────────── petits pictogrammes ───────────── */
  var etoile = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.500l2.900 6.100 6.600.8-4.900 4.500 1.300 6.600L12 17.200 6.100 20.500l1.300-6.600L2.500 9.400l6.600-.8z"/></svg>';
  var coche = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M4 12.500l5.500 5.500L20 6.500" fill="none"/></svg>';
  var cadenas = '<svg viewBox="0 0 24 24" aria-hidden="true"><rect x="5" y="10.500" width="14" height="10" rx="2.500"/><path d="M8 10.500V7.500a4 4 0 0 1 8 0v3" fill="none"/></svg>';

  window.Dessins = { piece: piece, billet: billet, sou: sou, objet: objet, marchand: marchand, tirelire: tirelire, devanture: devanture, etoile: etoile, coche: coche, cadenas: cadenas, DIAM: DIAM, LARGE: LARGE, METAL: METAL };
})();
