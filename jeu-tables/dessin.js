// L'école des petits sorciers : tous les dessins, en SVG écrit à la main (aucune image à télécharger).
(function () {
  'use strict';
  var E = '#1a1030';   // l'encre des contours
  var T = 'stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';

  // Les ingrédients, dans une case de 60 × 60.
  var ING = {
    champignon: '<path d="M24 34h12l3 16a4 4 0 0 1-4 5H25a4 4 0 0 1-4-5z" fill="#fff3d6" ' + T + '/><path d="M6 34C6 18 17 7 30 7s24 11 24 27c0 3-48 3-48 0z" fill="#ff5d6c" ' + T + '/><circle cx="20" cy="20" r="4.5" fill="#fff"/><circle cx="37" cy="16" r="3.5" fill="#fff"/><circle cx="43" cy="27" r="3" fill="#fff"/><circle cx="29" cy="28" r="2.5" fill="#fff"/>',
    etoile: '<path d="M30 5l7.3 15.6 17 2.2-12.5 11.9 3.2 17L30 43.5 15 51.7l3.2-17L5.700 22.8l17-2.200z" fill="#ffd34d" ' + T + '/><circle cx="24" cy="27" r="2.300" fill="' + E + '"/><circle cx="36" cy="27" r="2.300" fill="' + E + '"/><path d="M25 34q5 4 10 0" fill="none" ' + T + '/>',
    cristal: '<path d="M30 4l17 14-5 30-12 8-12-8-5-30z" fill="#6fd6ff" ' + T + '/><path d="M30 4l-6 17 6 35 6-35z" fill="#b9ecff" ' + T + '/><path d="M13 18l11 3M47 18l-11 3" fill="none" ' + T + '/>',
    baie: '<circle cx="21" cy="38" r="12" fill="#a56bff" ' + T + '/><circle cx="40" cy="38" r="12" fill="#8b4dff" ' + T + '/><circle cx="31" cy="24" r="11" fill="#b98aff" ' + T + '/><path d="M31 13c2-7 9-9 15-7-1 6-7 9-15 7z" fill="#5fd17a" ' + T + '/><circle cx="17" cy="34" r="2.500" fill="#fff" opacity=".8"/><circle cx="27" cy="20" r="2.500" fill="#fff" opacity=".8"/>',
    plume: '<path d="M12 50C9 32 20 11 49 5c5 11 2 20-3 27l-8 1 4 5c-5 6-11 9-17 10l-4-5-1 7c-3 1-6 1-8 0z" fill="#ff9ec7" ' + T + '/><path d="M6 57C16 44 28 28 42 13" fill="none" ' + T + '/><path d="M22 37l9 1M29 28l10-1M25 32l-3-9" fill="none" stroke="#fff" stroke-width="2.5" stroke-linecap="round"/>',
    luciole: '<circle cx="30" cy="42" r="17" fill="#fff27a" opacity=".45"/><path d="M26 13c-1-5-5-8-9-8M34 13c1-5 5-8 9-8" fill="none" ' + T + '/><ellipse cx="30" cy="42" rx="9" ry="11" fill="#fff27a" ' + T + '/><path d="M30 20C18 20 11 29 12 42c8 0 15-5 18-13 3 8 10 13 18 13 1-13-6-22-18-22z" fill="#7a55c8" ' + T + '/><circle cx="30" cy="18" r="8" fill="#ff8a5c" ' + T + '/><circle cx="27" cy="17" r="1.8" fill="' + E + '"/><circle cx="33" cy="17" r="1.8" fill="' + E + '"/>',
    feuille: '<path d="M8 52C4 26 20 6 52 8c2 30-16 48-44 44z" fill="#5fd17a" ' + T + '/><path d="M8 52L42 18M20 40l-2-13M29 31l-2-12M24 36l14 2M33 27l12 1" fill="none" ' + T + '/>',
    biscuit: '<circle cx="30" cy="30" r="24" fill="#f2b45f" ' + T + '/><circle cx="30" cy="30" r="17" fill="none" stroke="#c9843a" stroke-width="2.500" stroke-dasharray="3 6" stroke-linecap="round"/><path d="M30 18l3.500 7.500 8.200 1-6 5.700 1.500 8.200-7.200-4-7.200 4 1.500-8.200-6-5.700 8.200-1z" fill="#fff3d6" ' + T + '/>',
    bulle: '<circle cx="30" cy="30" r="23" fill="#fff" fill-opacity=".92" ' + T + '/><path d="M19 23a13 13 0 0 1 10-8" fill="none" stroke="#9ad0ff" stroke-width="4" stroke-linecap="round"/>'
  };
  function symboles() {
    var s = '<svg width="0" height="0" style="position:absolute" aria-hidden="true" focusable="false"><defs>';
    for (var k in ING) s += '<symbol id="i-' + k + '" viewBox="0 0 60 60">' + ING[k] + '</symbol>';
    return s + '</defs></svg>';
  }
  function ic(nom, cls) { return '<svg class="ic ' + (cls || '') + '" viewBox="0 0 60 60" aria-hidden="true"><use href="#i-' + nom + '"/></svg>'; }

  // Mirette, la grenouille apprentie (dans une case de 120 × 120). L'humeur se règle sur le parent : data-humeur="joie|pense".
  function miretteInterieur() {
    return '<g class="m-corps">' +
      '<ellipse cx="27" cy="104" rx="15" ry="7" fill="#3fae58" ' + T + '/><ellipse cx="93" cy="104" rx="15" ry="7" fill="#3fae58" ' + T + '/>' +
      '<path d="M20 82c0-22 17-35 40-35s40 13 40 35c0 17-16 26-40 26S20 99 20 82z" fill="#5fd17a" ' + T + '/>' +
      '<ellipse cx="60" cy="92" rx="23" ry="13" fill="#d4f7b8"/>' +
      '<g class="m-chapeau"><path d="M37 37C44 22 54 8 70 2c-3 8 3 12 6 15 4 5 7 12 8 20z" fill="#7a55e0" ' + T + '/><path d="M26 39c10-7 58-7 68 0 3 3-4 6-34 6s-37-3-34-6z" fill="#5b3f9a" ' + T + '/>' +
      '<path d="M60 17l2.500 5.200 5.700.700-4.200 4 1.100 5.700-5.100-2.800-5.100 2.800 1.100-5.700-4.200-4 5.700-.700z" fill="#ffd34d" stroke="' + E + '" stroke-width="1.800" stroke-linejoin="round"/></g>' +
      '<circle cx="41" cy="54" r="14" fill="#5fd17a" ' + T + '/><circle cx="79" cy="54" r="14" fill="#5fd17a" ' + T + '/>' +
      '<circle cx="41" cy="54" r="8.500" fill="#fff"/><circle cx="79" cy="54" r="8.500" fill="#fff"/>' +
      '<g class="m-yeux"><circle cx="43" cy="55" r="4.500" fill="' + E + '"/><circle cx="77" cy="55" r="4.500" fill="' + E + '"/><circle cx="44.500" cy="53.500" r="1.500" fill="#fff"/><circle cx="78.500" cy="53.500" r="1.500" fill="#fff"/></g>' +
      '<circle cx="34" cy="76" r="5" fill="#ff8fb0" opacity=".7"/><circle cx="86" cy="76" r="5" fill="#ff8fb0" opacity=".7"/>' +
      '<path class="m-sourire" d="M47 76q13 11 26 0" fill="none" ' + T + '/><path class="m-oh" d="M54 80a6 5 0 1 0 12 0a6 5 0 1 0-12 0z" fill="' + E + '"/>' +
      '</g>';
  }
  function mirette(cls) { return '<svg class="mirette ' + (cls || '') + '" viewBox="0 0 120 120" aria-hidden="true">' + miretteInterieur() + '</svg>'; }

  // Le chaudron (300 × 240). La couleur de la potion vient de --potion.
  function chaudronInterieur() {
    return '<g class="flammes"><path d="M92 228c-10-18 4-24 2-40 14 8 18 22 12 40z" fill="#ff9d3c"/><path d="M140 232c-14-22 6-30 2-52 20 12 26 32 16 52z" fill="#ffc94d"/><path d="M190 228c-8-16 6-22 4-38 14 8 20 22 12 38z" fill="#ff9d3c"/></g>' +
      '<path d="M70 206l-12 24M230 206l12 24" fill="none" stroke="' + E + '" stroke-width="9" stroke-linecap="round"/>' +
      '<path d="M40 92c-8 62 26 124 110 124s118-62 110-124z" fill="#3a2d5c" ' + T + '/>' +
      '<path d="M62 120c2 40 22 70 54 82" fill="none" stroke="#6a58a0" stroke-width="7" stroke-linecap="round" opacity=".7"/>' +
      '<ellipse cx="150" cy="90" rx="122" ry="26" fill="#2a2046" ' + T + '/>' +
      '<ellipse cx="150" cy="90" rx="106" ry="18" fill="var(--potion, #5fe0b0)"/>' +
      '<ellipse cx="118" cy="86" rx="30" ry="5" fill="#fff" opacity=".28"/>' +
      '<g class="bulles" fill="var(--potion, #5fe0b0)" stroke="' + E + '" stroke-width="2.500"><circle cx="104" cy="74" r="9"/><circle cx="160" cy="68" r="12"/><circle cx="204" cy="78" r="7"/><circle cx="132" cy="60" r="6"/></g>';
  }
  function chaudron() { return '<svg class="chaudron" viewBox="0 0 300 240" aria-hidden="true">' + chaudronInterieur() + '</svg>'; }

  // Une fiole (70 × 96) : couleur du liquide dans --b.
  function fiole(contenu) {
    return '<svg class="fiole" viewBox="0 0 70 96" aria-hidden="true"><path d="M26 6h18v24c14 6 22 18 22 32 0 18-13 30-31 30S4 80 4 62c0-14 8-26 22-32z" fill="#f4efff" fill-opacity=".16" ' + T + '/>' +
      '<path d="M14 42h42c5 5 8 12 8 20 0 16-12 28-29 28S6 78 6 62c0-8 3-15 8-20z" fill="var(--b, #7af0c8)" opacity=".92"/>' +
      '<rect x="23" y="1" width="24" height="9" rx="3" fill="#c98b52" ' + T + '/><path d="M14 48a22 22 0 0 1 8-10" fill="none" stroke="#fff" stroke-width="3.500" stroke-linecap="round" opacity=".7"/>' + (contenu || '') + '</svg>';
  }

  // Une chaussette (60 × 70) : cinq modèles, reconnaissables au motif autant qu'à la couleur.
  var CHAUSSETTES = [['#ff6b7d', 'rayures'], ['#4fc3ff', 'pois'], ['#ffd34d', 'zigzag'], ['#5fd17a', 'etoiles'], ['#b98aff', 'croix']];
  function chaussette(i) {
    var c = CHAUSSETTES[i % 5], forme = 'M18 4h24v30l12 12c6 6 4 16-6 18H26c-10 0-14-10-8-18z', motif = '';
    if (c[1] === 'rayures') motif = '<path d="M14 26h32M14 38h36M18 50h36" stroke="#fff" stroke-width="5"/>';
    if (c[1] === 'pois') motif = '<g fill="#fff"><circle cx="26" cy="24" r="4"/><circle cx="37" cy="34" r="4"/><circle cx="26" cy="44" r="4"/><circle cx="42" cy="52" r="4"/><circle cx="28" cy="58" r="3"/></g>';
    if (c[1] === 'zigzag') motif = '<path d="M14 26l7 6 7-6 7 6 7-6M16 44l7 6 7-6 7 6 7-6 7 6" fill="none" stroke="#e0623c" stroke-width="4" stroke-linejoin="round"/>';
    if (c[1] === 'etoiles') motif = '<g fill="#fff"><path d="M28 20l2 4 4 1-3 3 1 4-4-2-4 2 1-4-3-3 4-1z"/><path d="M36 42l2 4 4 1-3 3 1 4-4-2-4 2 1-4-3-3 4-1z"/></g>';
    if (c[1] === 'croix') motif = '<path d="M22 22l8 8m0-8l-8 8M32 42l8 8m0-8l-8 8" stroke="#fff" stroke-width="4" stroke-linecap="round"/>';
    return '<svg class="chaussette" viewBox="0 0 60 70" aria-hidden="true"><clipPath id="cc' + i + '"><path d="' + forme + '"/></clipPath><path d="' + forme + '" fill="' + c[0] + '" ' + T + '/><g clip-path="url(#cc' + i + ')">' + motif + '</g>' +
      '<path d="M18 4h24v9H18z" fill="#fff" opacity=".55"/><path d="' + forme + '" fill="none" ' + T + '/></svg>';
  }

  // Un petit hibou gourmand (90 × 90), pour les partages.
  var HIBOUX = ['#ff9d6b', '#6fd6ff', '#ffd34d'];
  function hibou(i) {
    var c = HIBOUX[i % 3];
    return '<svg class="hibou" viewBox="0 0 90 90" aria-hidden="true"><path d="M14 20l12 8M76 20l-12 8" fill="none" ' + T + '/><path d="M12 50c0-22 14-34 33-34s33 12 33 34-14 34-33 34-33-12-33-34z" fill="' + c + '" ' + T + '/>' +
      '<ellipse cx="45" cy="62" rx="17" ry="15" fill="#fff6e0"/><circle cx="32" cy="40" r="12" fill="#fff" ' + T + '/><circle cx="58" cy="40" r="12" fill="#fff" ' + T + '/><circle cx="33" cy="41" r="5" fill="' + E + '"/><circle cx="57" cy="41" r="5" fill="' + E + '"/>' +
      '<path d="M40 50h10l-5 8z" fill="#ff8a3c" ' + T + '/></svg>';
  }

  function nenuphar() {
    return '<svg class="feuille-eau" viewBox="0 0 100 80" aria-hidden="true"><ellipse cx="50" cy="46" rx="46" ry="30" fill="#1d6b5a" opacity=".5"/><path d="M50 40L88 20C98 30 100 52 84 62 66 74 30 74 14 62-4 48 4 22 28 14 44 9 62 10 76 14z" fill="#5fd17a" ' + T + '/><path d="M50 40L20 28M50 40L24 58M50 40l8 26M50 40l32 12" fill="none" stroke="#3fae58" stroke-width="3" stroke-linecap="round"/></svg>';
  }

  // L'horloge des cinq minutes (240 × 240) : l'aiguille montre le chiffre k ; les minutes s'écrivent autour pendant l'aide.
  function horloge(k) {
    var s = '<svg class="horloge" viewBox="-20 -20 280 280" aria-hidden="true"><circle cx="120" cy="120" r="112" fill="#fff6e0" stroke="' + E + '" stroke-width="5"/><circle cx="120" cy="120" r="98" fill="none" stroke="#e7d7b0" stroke-width="3"/>';
    for (var i = 1; i <= 12; i++) {
      var a = i * Math.PI / 6, x = 120 + 80 * Math.sin(a), y = 120 - 80 * Math.cos(a), xm = 120 + 126 * Math.sin(a), ym = 120 - 126 * Math.cos(a);
      s += '<text class="h' + (i === k ? ' ici' : '') + '" x="' + x.toFixed(1) + '" y="' + (y + 9).toFixed(1) + '" text-anchor="middle">' + i + '</text>';
      s += '<g class="minute" data-i="' + i + '"><circle cx="' + xm.toFixed(1) + '" cy="' + ym.toFixed(1) + '" r="17"/><text x="' + xm.toFixed(1) + '" y="' + (ym + 6).toFixed(1) + '" text-anchor="middle">' + (i * 5) + '</text></g>';
    }
    var b = k * Math.PI / 6;
    s += '<path class="aiguille" d="M120 120L' + (120 + 62 * Math.sin(b)).toFixed(1) + ' ' + (120 - 62 * Math.cos(b)).toFixed(1) + '" stroke="#7a55e0" stroke-width="9" stroke-linecap="round"/><circle cx="120" cy="120" r="9" fill="' + E + '"/></svg>';
    return s;
  }

  // Le décor de l'accueil : l'atelier, la nuit (600 × 420).
  function atelier() {
    var etoiles = '', i, pos = [[58, 60], [120, 30], [190, 78], [520, 44], [470, 96], [555, 130], [300, 26], [398, 60]];
    for (i = 0; i < pos.length; i++) etoiles += '<path class="scintille" style="animation-delay:' + (-i * 0.6) + 's" d="M' + pos[i][0] + ' ' + (pos[i][1] - 7) + 'l2 5 5 2-5 2-2 5-2-5-5-2 5-2z" fill="#ffe9a8"/>';
    var fioles = '', cs = ['#ff7fa8', '#6fd6ff', '#ffd34d', '#7af0c8', '#b98aff'];
    for (i = 0; i < 5; i++) fioles += '<g transform="translate(' + (36 + i * 34) + ' 118) scale(.42)" style="--b:' + cs[i] + '"><path d="M26 6h18v24c14 6 22 18 22 32 0 18-13 30-31 30S4 80 4 62c0-14 8-26 22-32z" fill="' + cs[i] + '" fill-opacity=".3" stroke="' + E + '" stroke-width="6"/><path d="M9 56h52c2 2 3 4 3 7 0 16-12 27-29 27S6 79 6 63c0-3 1-5 3-7z" fill="' + cs[i] + '"/><rect x="23" y="1" width="24" height="9" rx="3" fill="#c98b52" stroke="' + E + '" stroke-width="6"/></g>';
    return '<svg class="atelier" viewBox="0 0 600 420" aria-hidden="true">' +
      '<path d="M400 190V96c0-44 28-72 66-72s66 28 66 72v94z" fill="#2d2466" ' + T + '/><circle cx="486" cy="88" r="30" fill="#ffe9a8"/><circle cx="498" cy="80" r="26" fill="#2d2466"/><path d="M466 24v166M400 120h132" stroke="' + E + '" stroke-width="3"/>' + etoiles +
      '<path d="M22 158h190" stroke="#c98b52" stroke-width="10" stroke-linecap="round"/><path d="M22 158h190" stroke="' + E + '" stroke-width="3" stroke-linecap="round" transform="translate(0 6)"/>' + fioles +
      '<ellipse cx="300" cy="396" rx="270" ry="18" fill="#000" opacity=".22"/>' +
      '<g transform="translate(150 150)">' + chaudronInterieur() + '</g>' +
      '<g class="vapeur" fill="none" stroke="#c9f7e6" stroke-width="5" stroke-linecap="round" opacity=".6"><path d="M270 196c-14-18 14-26 0-46"/><path d="M318 190c-14-18 14-26 0-46"/></g>' +
      '<path d="M436 396h96l-8-56h-80z" fill="#c98b52" ' + T + '/><path d="M428 340h112" stroke="' + E + '" stroke-width="12" stroke-linecap="round"/><path d="M430 340h108" stroke="#e0a56a" stroke-width="6" stroke-linecap="round"/>' +
      '<g class="heros" transform="translate(414 216) scale(1.150)">' + miretteInterieur() + '<g class="baguette"><path d="M8 88L-34 40" stroke="#c98b52" stroke-width="6" stroke-linecap="round"/><path d="M8 88L-34 40" stroke="' + E + '" stroke-width="2" stroke-linecap="round" opacity=".4"/><path d="M-36 24l4 9 10 1-7 7 2 10-9-5-9 5 2-10-7-7 10-1z" fill="#ffd34d" ' + T + '/></g></g>' +
      '</svg>';
  }

  // les positions des points d'un dé, de 1 à 9, dans une grille de 3 × 3
  var DE = [[], [4], [0, 8], [0, 4, 8], [0, 2, 6, 8], [0, 2, 4, 6, 8], [0, 2, 3, 5, 6, 8], [0, 2, 3, 4, 5, 6, 8], [0, 1, 2, 3, 5, 6, 7, 8], [0, 1, 2, 3, 4, 5, 6, 7, 8]];

  window.Dessin = { symboles: symboles, ic: ic, mirette: mirette, chaudron: chaudron, fiole: fiole, chaussette: chaussette, hibou: hibou, nenuphar: nenuphar, horloge: horloge, atelier: atelier, DE: DE, CHAUSSETTES: CHAUSSETTES };
})();
