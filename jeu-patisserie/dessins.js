// La petite pâtisserie : tous les dessins, en SVG écrit à la main. Aucune image extérieure.
(function (racine) {
  'use strict';
  var OMBRE = '<ellipse cx="50" cy="92" rx="27" ry="5" fill="#5a3327" opacity=".13"/>';
  function rep(n, f) { var s = ''; for (var i = 0; i < n; i++) s += f(i); return s; }
  function r1(x) { return Math.round(x * 10) / 10; }

  /* ───────── ingrédients, cadre 100 × 100 ───────── */
  var FRAISE = '<path d="M50 28c16-8 32 2 32 20 0 20-18 36-32 42C36 84 18 68 18 48c0-18 16-28 32-20z" fill="#ef4b5d"/>' +
    '<path d="M50 28c16-8 32 2 32 20 0 20-18 36-32 42 12-12 20-26 20-40 0-10-8-18-20-22z" fill="#d93650"/>' +
    '<g fill="#ffe08a"><ellipse cx="34" cy="48" rx="2" ry="3"/><ellipse cx="46" cy="60" rx="2" ry="3"/><ellipse cx="58" cy="46" rx="2" ry="3"/><ellipse cx="38" cy="68" rx="2" ry="3"/><ellipse cx="62" cy="64" rx="2" ry="3"/><ellipse cx="50" cy="76" rx="2" ry="3"/><ellipse cx="68" cy="52" rx="2" ry="3"/></g>' +
    '<path d="M50 30c-6-10-16-12-24-8 6 2 8 6 10 10-6 0-10 2-12 6 10-2 18 0 26-4 8 4 16 2 26 4-2-4-6-6-12-6 2-4 4-8 10-10-8-4-18-2-24 8z" fill="#5fae5b"/><path d="M50 30c0-8 2-14 6-18" stroke="#4a8f4a" stroke-width="4" stroke-linecap="round" fill="none"/>';
  var MYRTILLE = '<g><circle cx="36" cy="60" r="19" fill="#5567c9"/><circle cx="66" cy="58" r="18" fill="#4656b4"/><circle cx="52" cy="38" r="18" fill="#6578dc"/>' +
    '<path d="M46 32l6 4 6-4-2 7 5 4h-7l-2 6-2-6h-7l5-4z" fill="#3a4797"/><circle cx="30" cy="54" r="5" fill="#fff" opacity=".35"/><circle cx="46" cy="32" r="4" fill="#fff" opacity=".35"/>' +
    '<path d="M70 34c8-10 18-10 22-8-4 8-12 14-22 8z" fill="#5fae5b"/></g>';
  var ing = {
    oeuf: OMBRE + '<path d="M50 12c17 0 29 26 29 46a29 29 0 0 1-58 0c0-20 12-46 29-46z" fill="#fff3dc"/><path d="M50 12c17 0 29 26 29 46a29 29 0 0 1-29 29c13-6 19-18 19-31 0-18-7-36-19-44z" fill="#f1d5a6"/><ellipse cx="40" cy="38" rx="5" ry="10" fill="#fff" opacity=".8" transform="rotate(18 40 38)"/>',
    farine: OMBRE + '<path d="M22 32q28-9 56 0l6 52q-34 10-68 0z" fill="#f7ecd6"/><path d="M78 32l6 52q-12 4-22 5 6-30 2-60z" fill="#e8d6b2"/><path d="M26 18q24-7 48 0l4 14q-28-9-56 0z" fill="#e2cda3"/><path d="M26 18q24 8 48 0" stroke="#c9ad78" stroke-width="3" fill="none"/>' +
      '<circle cx="48" cy="60" r="15" fill="#fff"/><path d="M48 70V50m0 4l-6-5m6 5l6-5m-6 11l-6-5m6 5l6-5" stroke="#d99a4e" stroke-width="3" stroke-linecap="round" fill="none"/>',
    sucre: OMBRE + '<path d="M24 28q26-7 52 0l5 56q-31 9-62 0z" fill="#f9bfd0"/><path d="M76 28l5 56q-10 3-20 4 5-32 2-64z" fill="#ef9bb4"/><path d="M28 16q22-6 44 0l4 12q-26-7-52 0z" fill="#fff"/>' +
      '<rect x="33" y="44" width="30" height="24" rx="5" fill="#fff"/><rect x="39" y="50" width="9" height="9" rx="2" fill="#f9bfd0"/><rect x="50" y="54" width="8" height="8" rx="2" fill="#ef9bb4"/><rect x="12" y="76" width="14" height="14" rx="3" fill="#fff" stroke="#ecdcc8" stroke-width="2"/>',
    lait: OMBRE + '<path d="M38 20h24v8l9 14v42a6 6 0 0 1-6 6H35a6 6 0 0 1-6-6V42l9-14z" fill="#fff"/><path d="M62 28l9 14v42a6 6 0 0 1-6 6h-6V28z" fill="#e6eef5"/><rect x="35" y="9" width="30" height="12" rx="4" fill="#5bb0df"/>' +
      '<path d="M29 50h42v24H29z" fill="#bfe3f5"/><path d="M50 55c5 6 7 9 7 12a7 7 0 0 1-14 0c0-3 2-6 7-12z" fill="#fff"/>',
    beurre: OMBRE + '<path d="M12 62l44-14 32 12-44 16z" fill="#fff" stroke="#ecdcc8" stroke-width="2"/><path d="M22 46l36-12 24 9-36 13z" fill="#ffe680"/><path d="M22 46l24 10v16L22 62z" fill="#f4c93f"/><path d="M46 56l36-13v16L46 72z" fill="#ffd95c"/><path d="M30 44l30-10" stroke="#fff3b8" stroke-width="3" stroke-linecap="round"/>',
    yaourt: OMBRE + '<path d="M27 36h46l-6 50a5 5 0 0 1-5 4H38a5 5 0 0 1-5-4z" fill="#fff"/><path d="M73 36l-6 50a5 5 0 0 1-5 4h-6l5-54z" fill="#e6eef5"/><path d="M29 50h42l-2 20H31z" fill="#8fd0c0"/><circle cx="50" cy="60" r="7" fill="#fff"/>' +
      '<ellipse cx="50" cy="36" rx="25" ry="7" fill="#dff1ff"/><ellipse cx="50" cy="35" rx="19" ry="4.5" fill="#fff"/><path d="M58 34l20-22" stroke="#c9ccd6" stroke-width="5" stroke-linecap="round"/><ellipse cx="80" cy="10" rx="6" ry="8" fill="#dfe2ea" transform="rotate(40 80 10)"/>',
    chocolat: OMBRE + '<rect x="24" y="12" width="52" height="76" rx="7" fill="#6b3a22"/><g fill="#834c30"><rect x="29" y="17" width="19" height="15" rx="3"/><rect x="52" y="17" width="19" height="15" rx="3"/><rect x="29" y="36" width="19" height="15" rx="3"/><rect x="52" y="36" width="19" height="15" rx="3"/></g>' +
      '<path d="M22 52l8 5 8-5 8 5 8-5 8 5 8-5 8 5v29a5 5 0 0 1-5 5H27a5 5 0 0 1-5-5z" fill="#ef6f8a"/><path d="M22 66h56v8H22z" fill="#fff" opacity=".85"/>',
    fraise: OMBRE + FRAISE,
    citron: OMBRE + '<path d="M14 54c0-18 16-30 36-30 16 0 26 6 34 14 4 0 6 4 6 8s-4 8-8 8c-6 16-18 26-34 26-20 0-34-10-34-26z" fill="#ffd93b"/><path d="M84 38c4 0 6 4 6 8s-4 8-8 8c-6 16-18 26-34 26 18-6 28-22 28-44z" fill="#f2bd1d"/><ellipse cx="38" cy="42" rx="12" ry="6" fill="#fff" opacity=".5" transform="rotate(-18 38 42)"/><path d="M30 26c0-10 8-16 18-16-2 10-8 16-18 16z" fill="#5fae5b"/>',
    myrtille: OMBRE + MYRTILLE,
    pomme: OMBRE + '<path d="M50 30c10-8 34-4 34 22 0 20-14 36-24 36-4 0-6-2-10-2s-6 2-10 2c-10 0-24-16-24-36 0-26 24-30 34-22z" fill="#e8434f"/><path d="M50 30c10-8 34-4 34 22 0 20-14 36-24 36 10-12 14-24 14-36 0-12-10-22-24-22z" fill="#c92f41"/><ellipse cx="34" cy="48" rx="6" ry="11" fill="#fff" opacity=".4" transform="rotate(20 34 48)"/><path d="M50 32c0-8 2-14 6-20" stroke="#7a4a2a" stroke-width="5" stroke-linecap="round" fill="none"/><path d="M56 22c6-10 16-12 24-10-4 10-12 14-24 10z" fill="#5fae5b"/>',
    miel: OMBRE + '<path d="M28 34h44c6 6 8 14 8 24 0 20-6 32-14 32H34c-8 0-14-12-14-32 0-10 2-18 8-24z" fill="#f5a623"/><path d="M72 34c6 6 8 14 8 24 0 20-6 32-14 32h-6c10-10 12-34 6-56z" fill="#dd8a10"/><rect x="26" y="22" width="48" height="14" rx="5" fill="#fff"/><rect x="26" y="22" width="48" height="6" rx="3" fill="#ef6f8a"/><ellipse cx="38" cy="58" rx="6" ry="14" fill="#fff" opacity=".4"/>' +
      '<path d="M48 54l6-4 6 4v7l-6 4-6-4z" fill="#fff3c2"/>',
    huile: OMBRE + '<path d="M42 24h16v10c10 6 14 12 14 22v28a6 6 0 0 1-6 6H34a6 6 0 0 1-6-6V56c0-10 4-16 14-22z" fill="#e3d24a"/><path d="M58 34c10 6 14 12 14 22v28a6 6 0 0 1-6 6h-6c6-18 6-38-2-56z" fill="#c9b62c"/><rect x="41" y="10" width="18" height="15" rx="4" fill="#a8703a"/><rect x="34" y="52" width="26" height="24" rx="5" fill="#fff" opacity=".9"/><path d="M47 58c-6 2-8 8-6 14 6-2 10-6 10-12zm2 4c4 0 8 4 6 10-4-2-6-6-6-10z" fill="#5fae5b"/><ellipse cx="36" cy="44" rx="3" ry="7" fill="#fff" opacity=".5"/>',
    creme: OMBRE + '<path d="M30 34l10-16h20l10 16v50a6 6 0 0 1-6 6H36a6 6 0 0 1-6-6z" fill="#fff"/><path d="M60 18l10 16v50a6 6 0 0 1-6 6h-4z" fill="#e6eef5"/><path d="M40 18h20v-6H40z" fill="#c9d3dd"/><path d="M30 46h40v28H30z" fill="#f7b6c6"/><path d="M38 66c0-6 4-8 6-12 2 2 4 2 6-2 2 4 4 4 6 2 2 4 6 6 6 12z" fill="#fff"/>',
    eau: OMBRE + '<path d="M36 12h28l-3 18c12 8 15 18 15 30 0 16-8 30-26 30S24 76 24 60c0-12 3-22 15-30z" fill="#e9f6fb"/><path d="M29 46c8-4 14 4 21 0s13-4 21 0c2 6 5 10 5 14 0 16-8 30-26 30S24 76 24 60c0-4 3-8 5-14z" fill="#7cc8ea"/><path d="M71 46c2 6 5 10 5 14 0 16-8 30-26 30 14-8 18-26 14-44z" fill="#58b1da"/><path d="M36 12h28" stroke="#c7e3ee" stroke-width="4" stroke-linecap="round"/><ellipse cx="36" cy="62" rx="4" ry="10" fill="#fff" opacity=".6"/>'
  };

  /* ───────── petites choses à compter et à partager, cadre 100 × 100 ───────── */
  var CHIPS = '<g fill="#6b3a22"><circle cx="36" cy="40" r="5"/><circle cx="60" cy="34" r="4.5"/><circle cx="48" cy="58" r="5"/><circle cx="68" cy="56" r="4.5"/><circle cx="34" cy="64" r="4"/><circle cx="56" cy="74" r="4"/></g>';
  var petit = {
    biscuit: OMBRE + '<circle cx="50" cy="52" r="36" fill="#d99a4e"/><circle cx="50" cy="50" r="34" fill="#eab567"/><path d="M50 16a34 34 0 0 1 0 68c14-8 22-20 22-34S64 24 50 16z" fill="#dda552"/>' + CHIPS,
    crepe: OMBRE + '<ellipse cx="50" cy="56" rx="40" ry="26" fill="#dba24f"/><ellipse cx="50" cy="53" rx="38" ry="24" fill="#f4cf86"/><g fill="#d99a4e" opacity=".6"><ellipse cx="38" cy="48" rx="7" ry="4"/><ellipse cx="60" cy="58" rx="8" ry="4"/><ellipse cx="56" cy="42" rx="4" ry="2.5"/></g>',
    fraise: ing.fraise,
    myrtille: ing.myrtille,
    muffin: OMBRE + '<path d="M26 52h48l-7 34a5 5 0 0 1-5 4H38a5 5 0 0 1-5-4z" fill="#8fcf9f"/><path d="M36 54l3 34m11-34v36m14-36l-3 34" stroke="#6fae7c" stroke-width="3"/><path d="M18 50c0-10 8-14 12-16 2-12 12-18 20-18s18 6 20 18c4 2 12 6 12 16 0 6-6 8-12 8H30c-6 0-12-2-12-8z" fill="#eab567"/><path d="M70 34c4 2 12 6 12 16 0 6-6 8-12 8h-8c8-6 10-16 8-24z" fill="#d99a4e"/><g fill="#5567c9"><circle cx="38" cy="36" r="5"/><circle cx="56" cy="28" r="5"/><circle cx="60" cy="46" r="5"/><circle cx="34" cy="50" r="4"/></g>',
    madeleine: OMBRE + '<path d="M12 56c6-24 26-36 44-34 18 2 32 14 32 30 0 18-18 30-40 30S8 72 12 56z" fill="#dba24f"/><path d="M14 54c6-22 24-32 42-30 16 2 30 12 30 28 0 14-16 26-38 26S10 68 14 54z" fill="#f6cf7a"/><path d="M22 60c10-22 30-32 50-30M26 68c12-18 32-26 54-22M34 76c12-12 30-18 50-16" stroke="#dba24f" stroke-width="3.5" stroke-linecap="round" fill="none"/><ellipse cx="44" cy="36" rx="12" ry="5" fill="#fff" opacity=".45" transform="rotate(-20 44 36)"/>',
    cupcake: OMBRE + '<path d="M28 56h44l-6 30a5 5 0 0 1-5 4H39a5 5 0 0 1-5-4z" fill="#f7b6c6"/><path d="M37 58l3 30m10-30v32m13-32l-3 30" stroke="#ef8fa8" stroke-width="3"/><path d="M22 56c-2-8 6-12 10-12-2-8 6-12 12-11 0-8 14-10 16 0 8-1 12 6 10 11 6 0 12 4 8 12-4 6-52 6-56 0z" fill="#fff"/><path d="M70 44c6 0 12 4 8 12-2 3-14 4.500-28 4.500 12-3 20-8 20-16.500z" fill="#f3e3ea"/><circle cx="52" cy="20" r="8" fill="#ef4b5d"/><circle cx="50" cy="18" r="2.500" fill="#fff" opacity=".7"/><g stroke-width="3.500" stroke-linecap="round"><path d="M34 46l5 2" stroke="#6fbfe0"/><path d="M58 40l5-2" stroke="#f5a623"/><path d="M46 52l4 3" stroke="#8fcf9f"/><path d="M66 50l4 2" stroke="#ef6f8a"/></g>',
    macaron: OMBRE + '<path d="M14 46c0-16 16-24 36-24s36 8 36 24c0 4-2 6-6 6H20c-4 0-6-2-6-6z" fill="#f7a8bd"/><rect x="16" y="50" width="68" height="12" rx="6" fill="#fff3dc"/><path d="M14 68c0 12 16 18 36 18s36-6 36-18c0-4-2-6-6-6H20c-4 0-6 2-6 6z" fill="#ef8fa8"/><ellipse cx="38" cy="34" rx="12" ry="4" fill="#fff" opacity=".5" transform="rotate(-10 38 34)"/>',
    bonbon: OMBRE + '<path d="M8 36l20 10v12L8 68c4-10 4-22 0-32zm84 0L72 46v12l20 10c-4-10-4-22 0-32z" fill="#8fd0c0"/><circle cx="50" cy="52" r="26" fill="#ef6f8a"/><path d="M50 26a26 26 0 0 1 0 52c10-6 16-16 16-26s-6-20-16-26z" fill="#d24f6e"/><path d="M34 34c10 2 22 14 24 40M44 28c10 4 20 16 22 34" stroke="#fff" stroke-width="5" stroke-linecap="round" fill="none" opacity=".85"/>'
  };

  // une épaisseur de pile, cadre 120 × 34
  function couche(quoi) {
    if (quoi === 'macaron') return '<path d="M10 14c0-9 22-12 50-12s50 3 50 12v2H10z" fill="#f7a8bd"/><rect x="12" y="14" width="96" height="7" rx="3.5" fill="#fff3dc"/><path d="M10 20h100v2c0 8-22 11-50 11S10 30 10 22z" fill="#ef8fa8"/><ellipse cx="40" cy="8" rx="16" ry="2.500" fill="#fff" opacity=".5"/>';
    if (quoi === 'biscuit') return '<path d="M8 16c0-8 24-12 52-12s52 4 52 12v6c0 7-24 10-52 10S8 29 8 22z" fill="#d99a4e"/><ellipse cx="60" cy="15" rx="52" ry="11" fill="#eab567"/><g fill="#6b3a22"><ellipse cx="36" cy="13" rx="5" ry="2.500"/><ellipse cx="60" cy="18" rx="5" ry="2.500"/><ellipse cx="82" cy="12" rx="5" ry="2.500"/><ellipse cx="52" cy="9" rx="4" ry="2"/></g>';
    return '<path d="M4 16c0-8 26-12 56-12s56 4 56 12v4c0 8-26 12-56 12S4 28 4 20z" fill="#dba24f"/><ellipse cx="60" cy="15" rx="56" ry="11" fill="#f4cf86"/><g fill="#d99a4e" opacity=".55"><ellipse cx="38" cy="13" rx="9" ry="3"/><ellipse cx="74" cy="17" rx="11" ry="3"/><ellipse cx="66" cy="9" rx="5" ry="2"/></g>';
  }

  /* ───────── les amis, cadre 100 × 100 ───────── */
  function visage(c) {
    return '<circle cx="36" cy="52" r="5" fill="#3b2219"/><circle cx="64" cy="52" r="5" fill="#3b2219"/><circle cx="37.500" cy="50" r="1.800" fill="#fff"/><circle cx="65.500" cy="50" r="1.800" fill="#fff"/>' +
      '<ellipse cx="26" cy="64" rx="7" ry="4.500" fill="#ff9fb0" opacity=".7"/><ellipse cx="74" cy="64" rx="7" ry="4.500" fill="#ff9fb0" opacity=".7"/>' +
      '<path d="M45 61q5-4 10 0-1 6-5 6t-5-6z" fill="' + c + '"/><path d="M50 67v4m0 0q-5 6-10 2m10-2q5 6 10 2" stroke="#3b2219" stroke-width="2.500" stroke-linecap="round" fill="none"/>';
  }
  var amis = {
    lapin: '<path d="M30 40C22 20 24 2 34 2s12 20 8 36zM70 40c8-20 6-38-4-38S54 22 58 38z" fill="#f4f0ec"/><path d="M33 34c-4-12-3-24 1-24s6 12 3 24zM67 34c4-12 3-24-1-24s-6 12-3 24z" fill="#ffc2cf"/><ellipse cx="50" cy="60" rx="36" ry="32" fill="#f4f0ec"/><path d="M50 28c20 0 36 14 36 32S70 92 50 92c14-8 22-18 22-32S64 34 50 28z" fill="#e4dcd4"/>' + visage('#ff8fa6'),
    ours: '<circle cx="20" cy="30" r="15" fill="#b9814f"/><circle cx="80" cy="30" r="15" fill="#b9814f"/><circle cx="20" cy="30" r="8" fill="#e9c29a"/><circle cx="80" cy="30" r="8" fill="#e9c29a"/><ellipse cx="50" cy="58" rx="38" ry="34" fill="#c98f5a"/><path d="M50 24c21 0 38 15 38 34S71 92 50 92c15-8 24-20 24-34S65 30 50 24z" fill="#b9814f"/><ellipse cx="50" cy="68" rx="17" ry="13" fill="#f1d7b8"/>' + visage('#5a3327'),
    chat: '<path d="M14 44L16 8l28 18zM86 44L84 8 56 26z" fill="#f2a04a"/><path d="M20 34l1-16 14 9zM80 34l-1-16-14 9z" fill="#ffc2cf"/><ellipse cx="50" cy="60" rx="38" ry="32" fill="#f6b25e"/><path d="M50 28c21 0 38 14 38 32S71 92 50 92c15-8 24-18 24-32S65 34 50 28z" fill="#f2a04a"/><path d="M44 30l2 10m4-11v11m6-10l-2 10" stroke="#d9822e" stroke-width="3.500" stroke-linecap="round"/><path d="M14 62l-12-3m12 9L3 71m83-9l12-3m-12 9l11 3" stroke="#fff" stroke-width="2" stroke-linecap="round"/>' + visage('#ff8fa6'),
    renard: '<path d="M10 46L10 6l32 22zM90 46L90 6 58 28z" fill="#e9722e"/><path d="M17 36V20l14 10zM83 36V20L69 30z" fill="#4a2c22"/><path d="M50 26c24 0 42 14 42 30 0 10-20 36-42 36S8 66 8 56c0-16 18-30 42-30z" fill="#f08a3c"/><path d="M8 58c8 18 26 34 42 34s34-16 42-34c-10 4-18 2-24-4-4 8-10 12-18 12s-14-4-18-12c-6 6-14 8-24 4z" fill="#fff6ea"/>' + visage('#3b2219')
  };

  /* ───────── la souris pâtissière, cadre 120 × 130. humeur : '', 'joie', 'pense' ───────── */
  function souris(humeur) {
    var yeux = humeur === 'joie'
      ? '<path d="M38 82q7-9 14 0M68 82q7-9 14 0" stroke="#3b2219" stroke-width="4" stroke-linecap="round" fill="none"/>'
      : '<g class="yeux"><ellipse cx="45" cy="' + (humeur === 'pense' ? 78 : 80) + '" rx="5.500" ry="6.500" fill="#3b2219"/><ellipse cx="75" cy="' + (humeur === 'pense' ? 78 : 80) + '" rx="5.500" ry="6.500" fill="#3b2219"/><circle cx="47" cy="' + (humeur === 'pense' ? 75 : 77) + '" r="2" fill="#fff"/><circle cx="77" cy="' + (humeur === 'pense' ? 75 : 77) + '" r="2" fill="#fff"/></g>';
    var bouche = humeur === 'joie' ? '<path d="M50 98q10 12 20 0z" fill="#b5435a"/><path d="M54 103q6 4 12 0-6-3-12 0z" fill="#ff9fb0"/>'
      : humeur === 'pense' ? '<ellipse cx="60" cy="102" rx="4" ry="4.500" fill="#b5435a"/>'
      : '<path d="M52 99q8 7 16 0" stroke="#3b2219" stroke-width="3" stroke-linecap="round" fill="none"/>';
    return '<svg class="souris" viewBox="0 0 120 130" aria-hidden="true">' +
      '<circle cx="18" cy="62" r="18" fill="#b9b2c4"/><circle cx="102" cy="62" r="18" fill="#b9b2c4"/><circle cx="18" cy="62" r="11" fill="#ffc2cf"/><circle cx="102" cy="62" r="11" fill="#ffc2cf"/>' +
      '<ellipse cx="60" cy="86" rx="42" ry="38" fill="#cfc8d8"/><path d="M60 48c23 0 42 17 42 38s-19 38-42 38c16-9 26-22 26-38S76 55 60 48z" fill="#bdb5c9"/>' +
      '<ellipse cx="60" cy="100" rx="20" ry="15" fill="#f1edf5"/>' + yeux +
      '<ellipse cx="30" cy="94" rx="8" ry="5" fill="#ff9fb0" opacity=".75"/><ellipse cx="90" cy="94" rx="8" ry="5" fill="#ff9fb0" opacity=".75"/>' +
      '<ellipse cx="60" cy="91" rx="5.500" ry="4" fill="#ff7f9c"/>' + bouche +
      '<path d="M36 100l-22-3m22 8l-20 5m68-10l22-3m-22 8l20 5" stroke="#fff" stroke-width="2" stroke-linecap="round"/>' +
      '<path d="M34 52h52l-3-16H37z" fill="#fff"/><path d="M34 52h52v6a4 4 0 0 1-4 4H38a4 4 0 0 1-4-4z" fill="#f1e6dc"/>' +
      '<path d="M30 32c-10-4-10-22 4-22 2-10 18-12 26-4 8-8 24-6 26 4 14 0 14 18 4 22-8 6-52 6-60 0z" fill="#fff"/><path d="M86 10c14 0 14 18 4 22-4 3-16 4.500-30 4.500 14-4 24-12 26-26.500z" fill="#f1e6dc"/>' +
      '</svg>';
  }

  /* ───────── les gâteaux de la vitrine, cadre 200 × 170 ───────── */
  var PLAT = '<ellipse cx="100" cy="152" rx="88" ry="13" fill="#5a3327" opacity=".12"/><ellipse cx="100" cy="146" rx="86" ry="15" fill="#fff"/><ellipse cx="100" cy="145" rx="70" ry="10" fill="#f6ecdf"/>';
  function dans(inner, x, y, k) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')">' + inner + '</g>'; }
  function cookie(x, y, k) {
    return dans('<circle cx="50" cy="52" r="36" fill="#c98544"/><circle cx="50" cy="49" r="35" fill="#eab567"/><path d="M50 14a35 35 0 0 1 0 70c14-8 22-21 22-35S64 22 50 14z" fill="#dda552"/>' + CHIPS, x, y, k);
  }
  function tarte(sorte) {
    var fond = sorte === 'citron' ? '#ffe45c' : sorte === 'pomme' ? '#f1c46a' : '#fff0c9', dessus = '';
    if (sorte === 'fraise') dessus = rep(7, function (i) { var a = i / 7 * 6.283; return dans(FRAISE, r1(86 + Math.cos(a) * 44), r1(84 + Math.sin(a) * 9 + (Math.sin(a) > 0 ? 6 : 0)), 0.28); }) + dans(FRAISE, 84, 76, 0.32);
    if (sorte === 'citron') dessus = rep(8, function (i) { var a = i / 8 * 6.283; return '<circle cx="' + r1(100 + Math.cos(a) * 52) + '" cy="' + r1(100 + Math.sin(a) * 13) + '" r="9" fill="#fff"/><circle cx="' + r1(100 + Math.cos(a) * 52) + '" cy="' + r1(96 + Math.sin(a) * 13) + '" r="5" fill="#fff6e0"/>'; }) +
      '<circle cx="100" cy="98" r="14" fill="#ffd93b" stroke="#fff" stroke-width="4"/><path d="M100 86v24m-12-12h24m-9-9l-6 18m-6-12l18 6" stroke="#fff" stroke-width="1.500"/>';
    if (sorte === 'pomme') dessus = rep(11, function (i) { var a = i / 11 * 6.283; return '<ellipse cx="' + r1(100 + Math.cos(a) * 44) + '" cy="' + r1(100 + Math.sin(a) * 11) + '" rx="17" ry="7" fill="#f9e2a0" stroke="#d9584f" stroke-width="2" transform="rotate(' + r1(a * 57.300 + 60) + ' ' + r1(100 + Math.cos(a) * 44) + ' ' + r1(100 + Math.sin(a) * 11) + ')"/>'; }) +
      '<ellipse cx="100" cy="100" rx="14" ry="6" fill="#f9e2a0" stroke="#d9584f" stroke-width="2"/>';
    return PLAT + '<path d="M18 102q82 46 164 0l-12 34q-70 20-140 0z" fill="#d99a4e"/>' + rep(13, function (i) { var x = 30 + i * 11.700; return '<path d="M' + r1(x) + ' ' + r1(118 + Math.sin(i / 12 * 3.140) * 12) + 'l2 ' + 20 + '" stroke="#c98544" stroke-width="3" stroke-linecap="round"/>'; }) +
      '<ellipse cx="100" cy="100" rx="82" ry="24" fill="#eab567"/><ellipse cx="100" cy="100" rx="70" ry="18" fill="' + fond + '"/>' + dessus;
  }
  function muffinG(x, y, k) { return dans(petit.muffin.replace(OMBRE, ''), x, y, k); }
  function cupG(x, y, k) { return dans(petit.cupcake.replace(OMBRE, ''), x, y, k); }
  function mad(x, y, a) { return '<g transform="translate(' + x + ' ' + y + ') rotate(' + a + ') scale(.95)">' + petit.madeleine.replace(OMBRE, '') + '</g>'; }
  function flamme(x, y) { return '<path class="flamme" d="M' + x + ' ' + y + 'c5 6 7 10 7 14a7 7 0 0 1-14 0c0-4 2-8 7-14z" fill="#ffb02e"/><path class="flamme" d="M' + x + ' ' + (y + 8) + 'c2 3 3 5 3 7a3 3 0 0 1-6 0c0-2 1-4 3-7z" fill="#fff3b0"/>'; }
  var gateaux = {
    sables: PLAT + cookie(22, 62, 0.86) + cookie(92, 66, 0.86) + cookie(56, 22, 0.92),
    crepes: PLAT + rep(6, function (i) { return '<ellipse cx="' + (100 + (i % 2 ? 3 : -3)) + '" cy="' + (136 - i * 9) + '" rx="72" ry="17" fill="#dba24f"/><ellipse cx="' + (100 + (i % 2 ? 3 : -3)) + '" cy="' + (133 - i * 9) + '" rx="71" ry="16" fill="#f4cf86"/>'; }) +
      '<g fill="#d99a4e" opacity=".5"><ellipse cx="70" cy="86" rx="14" ry="4"/><ellipse cx="128" cy="92" rx="12" ry="4"/></g><path d="M60 88c10-12 60-14 76-2 10 8-6 14-14 12-2 10-4 22-8 22s-4-12-8-16c-14 4-56 0-46-16z" fill="#c9762b"/><path d="M68 86c12-6 44-8 58-2" stroke="#e8a85a" stroke-width="3" stroke-linecap="round" fill="none"/>' + dans(FRAISE, 78, 40, 0.46),
    yaourt: PLAT + '<path d="M34 84v44c0 10 30 18 66 18s66-8 66-18V84z" fill="#e9ac4f"/><path d="M34 118c0 10 30 18 66 18s66-8 66-18v10c0 10-30 18-66 18s-66-8-66-18z" fill="#d6933a"/><ellipse cx="100" cy="84" rx="66" ry="20" fill="#f9d88f"/><ellipse cx="100" cy="84" rx="56" ry="15" fill="#fbe3ac"/>' +
      rep(26, function (i) { return '<circle cx="' + r1(100 + Math.cos(i * 2.400) * (8 + i * 1.800)) + '" cy="' + r1(84 + Math.sin(i * 2.400) * (2 + i * 0.480)) + '" r="2.200" fill="#fff"/>'; }) +
      '<circle cx="100" cy="80" r="15" fill="#ffd93b" stroke="#fff" stroke-width="4"/><path d="M100 67v26m-13-13h26m-9-9l-8 18m-5-13l18 8" stroke="#fff" stroke-width="1.500"/><path d="M118 74c4-10 14-12 20-10-2 8-10 12-20 10z" fill="#5fae5b"/>',
    muffins: PLAT + muffinG(18, 50, 1) + muffinG(92, 56, 0.96) + '<g transform="translate(60 6) scale(.3)">' + MYRTILLE + '</g>',
    tartefraise: tarte('fraise'),
    chocolat: PLAT + '<path d="M36 70v60c0 9 29 16 64 16s64-7 64-16V70z" fill="#6b3a22"/><path d="M36 98c0 9 29 16 64 16s64-7 64-16v8c0 9-29 16-64 16s-64-7-64-16z" fill="#fff0d9"/><path d="M36 122c0 9 29 16 64 16s64-7 64-16v8c0 9-29 16-64 16s-64-7-64-16z" fill="#562b19"/>' +
      '<path d="M36 70c0-10 29-18 64-18s64 8 64 18v10c0 6-6 8-8 2s-8-6-10 4-10 8-12-2-8-8-10 6-10 12-12 0-8-8-10 2-10 6-12-6-8-4-10 4-8 2-10-2-6 2-8-2z" fill="#3f1f12"/><ellipse cx="100" cy="70" rx="64" ry="18" fill="#4a2618"/><ellipse cx="84" cy="64" rx="26" ry="6" fill="#fff" opacity=".12"/>' +
      '<circle cx="84" cy="62" r="9" fill="#e8434f"/><circle cx="104" cy="56" r="10" fill="#d93650"/><circle cx="118" cy="66" r="9" fill="#e8434f"/><circle cx="100" cy="68" r="8" fill="#ef5a6a"/><path d="M110 48c2-10 12-14 18-12-2 8-8 14-18 12z" fill="#5fae5b"/>',
    madeleines: PLAT + mad(8, 72, -8) + mad(96, 62, 12) + mad(50, 22, 2),
    tartecitron: tarte('citron'),
    cupcakes: PLAT + cupG(16, 50, 1) + cupG(92, 54, 0.98),
    anniversaire: PLAT + '<path d="M30 100h140v34c0 8-31 14-70 14s-70-6-70-14z" fill="#ffc2d1"/><path d="M30 100c0-8 31-14 70-14s70 6 70 14v8c0 6-6 8-9 2s-9-4-11 4-9 8-12 0-9-6-12 4-10 10-13 0-9-6-12 2-10 8-13-2-9-6-12 2-9 4-11-2-8 2-10-4-5 2-5-6z" fill="#fff"/>' +
      '<path d="M56 62h88v30c0 6-20 10-44 10s-44-4-44-10z" fill="#fff6ea"/><path d="M56 62c0-6 20-10 44-10s44 4 44 10v6c0 5-5 6-8 1s-8-3-10 3-9 6-12 0-8-4-10 2-9 6-12 0-8-4-10 2-8 4-10-1-8 1-10-3-6 0-6-4z" fill="#ef6f8a"/>' +
      rep(6, function (i) { return dans(FRAISE, 36 + i * 21, 108 + (i % 2) * 3, 0.2); }) +
      rep(3, function (i) { var x = 78 + i * 22; return '<rect x="' + (x - 4) + '" y="30" width="8" height="26" rx="3" fill="' + ['#6fbfe0', '#f5c542', '#8fcf9f'][i] + '"/><path d="M' + (x - 4) + ' 38l8-4m-8 12l8-4" stroke="#fff" stroke-width="2.500"/>' + flamme(x, 10); }),
    pancakes: PLAT + rep(4, function (i) { var y = 122 - i * 17; return '<rect x="' + (34 + (i % 2) * 4) + '" y="' + y + '" width="128" height="22" rx="11" fill="#c98544"/><rect x="' + (34 + (i % 2) * 4) + '" y="' + (y - 4) + '" width="128" height="20" rx="10" fill="#f0bd70"/>'; }) +
      '<path d="M44 70c10-12 100-12 110 0 6 8-6 12-12 10-2 12-4 30-8 30s-4-16-8-22c-10 2-24 2-34 0-2 8-2 22-6 22s-6-14-8-24c-14 0-42-4-34-16z" fill="#c9762b"/><rect x="84" y="48" width="30" height="18" rx="4" fill="#ffe680" transform="rotate(-8 99 57)"/>' +
      rep(3, function (i) { return '<circle cx="' + (128 + i * 6 - (i === 1 ? 4 : 0)) + '" cy="' + (62 - (i === 1 ? 10 : 0)) + '" r="7" fill="#5567c9"/>'; }),
    brownie: PLAT + [[30, 96], [100, 100], [64, 60]].map(function (p) { return '<path d="M' + p[0] + ' ' + (p[1] + 12) + 'l34-12 36 12v26l-36 12-34-12z" fill="#4a2618"/><path d="M' + p[0] + ' ' + (p[1] + 12) + 'l34-12 36 12-36 12z" fill="#7a452c"/><path d="M' + (p[0] + 34) + ' ' + (p[1] + 24) + 'v26l36-12V' + (p[1] + 12) + 'z" fill="#5c301d"/><path d="M' + (p[0] + 16) + ' ' + (p[1] + 10) + 'l12 3m8-6l14 3m-18 6l10 2" stroke="#9a5f40" stroke-width="2.500" stroke-linecap="round"/><circle cx="' + (p[0] + 44) + '" cy="' + (p[1] + 14) + '" r="3" fill="#f1d7b8"/>'; }).join(''),
    tartepommes: tarte('pomme'),
    fondant: PLAT + '<path d="M50 78v52c0 8 22 14 50 14s50-6 50-14V78z" fill="#562b19"/><ellipse cx="100" cy="78" rx="50" ry="16" fill="#6b3a22"/><path d="M84 96c0-6 30-6 30 0 2 18 14 22 18 34 2 10-8 16-26 16s-36-6-30-18c4-10 8-14 8-32z" fill="#3f1f12"/><path d="M92 104c2 14-6 20-6 28" stroke="#7a452c" stroke-width="4" stroke-linecap="round" fill="none"/>' +
      rep(22, function (i) { return '<circle cx="' + r1(100 + Math.cos(i * 2.400) * (6 + i * 1.700)) + '" cy="' + r1(76 + Math.sin(i * 2.400) * (2 + i * 0.500)) + '" r="2" fill="#fff"/>'; }) +
      '<circle cx="96" cy="66" r="10" fill="#e8434f"/><circle cx="110" cy="70" r="8" fill="#d93650"/><path d="M104 60c4-12 14-14 20-12-2 10-10 14-20 12z" fill="#5fae5b"/>',
    quatrequarts: PLAT + '<path d="M40 86c0-22 20-34 46-34h34c26 0 46 12 46 34v40a8 8 0 0 1-8 8H48a8 8 0 0 1-8-8z" fill="#d6933a"/><path d="M40 86c0-22 20-34 46-34h34c26 0 46 12 46 34 0 6-126 6-126 0z" fill="#eeb65a"/><path d="M70 58c20 6 50 6 66 0" stroke="#f9d88f" stroke-width="6" stroke-linecap="round" fill="none"/>' +
      '<g transform="rotate(-14 40 130)"><rect x="8" y="76" width="22" height="60" rx="8" fill="#d6933a"/><rect x="12" y="80" width="14" height="52" rx="5" fill="#ffe9a8"/></g><g transform="rotate(-4 50 130)"><rect x="30" y="74" width="22" height="62" rx="8" fill="#d6933a"/><rect x="34" y="78" width="14" height="54" rx="5" fill="#ffe9a8"/></g>',
    // les grandes recettes
    gaufres: PLAT + [[26, 96, -4], [98, 98, 5], [60, 56, 0]].map(function (p) { return '<g transform="translate(' + p[0] + ' ' + p[1] + ') rotate(' + p[2] + ')"><rect y="6" width="78" height="44" rx="9" fill="#c98544"/><rect width="78" height="44" rx="9" fill="#f0bd70"/>' +
      rep(10, function (i) { return '<rect x="' + (6 + i % 5 * 14) + '" y="' + (6 + Math.floor(i / 5) * 18) + '" width="10" height="13" rx="2.500" fill="#d99a4e"/>'; }) + '</g>'; }).join('') + dans(FRAISE, 82, 32, 0.34) + '<circle cx="80" cy="60" r="8" fill="#fff"/><circle cx="118" cy="62" r="7" fill="#fff"/>',
    charlotte: PLAT + '<path d="M40 74v58c0 9 27 15 60 15s60-6 60-15V74z" fill="#ffc2d1"/>' + rep(9, function (i) { var x = 34 + i * 14.600; return '<rect x="' + r1(x) + '" y="' + r1(62 + Math.sin(i / 8 * 3.140) * 9) + '" width="15" height="74" rx="7.500" fill="' + (i % 2 ? '#f3d08c' : '#f9dfa6') + '"/>'; }) +
      '<path d="M36 108q64 24 128 0v11q-64 24-128 0z" fill="#ef6f8a"/><path d="M100 118l-16-7v17zl16-7v17z" fill="#d94f70"/><ellipse cx="100" cy="68" rx="56" ry="15" fill="#fff6ea"/>' + rep(5, function (i) { return dans(FRAISE, 50 + i * 20, 38 + (i % 2) * 8, 0.3); }),
    eclairs: PLAT + [[24, 98], [60, 72], [32, 44]].map(function (p, i) { return '<g transform="translate(' + p[0] + ' ' + p[1] + ')"><rect y="8" width="116" height="32" rx="16" fill="#d99a4e"/><rect y="2" width="116" height="32" rx="16" fill="#f0bd70"/><path d="M8 14C14 0 102 0 108 14c4 10-6 12-12 9-8-4-10 6-20 2s-14 4-24 0-14 5-22 0-26 4-22-11z" fill="' + ['#4a2618', '#ef8fa8', '#4a2618'][i] + '"/><path d="M22 10h34" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".4"/></g>'; }).join(''),
    macarons: PLAT + [[22, 82], [84, 84], [52, 40]].map(function (p, i) { return dans(petit.macaron.replace(OMBRE, '').replace('#f7a8bd', ['#a9d8b8', '#f7a8bd', '#f9d46a'][i]).replace('#ef8fa8', ['#7fbf96', '#ef8fa8', '#eab93c'][i]), p[0], p[1], 0.72); }).join(''),
    piecemontee: PLAT + '<path d="M26 112h148v24c0 8-33 13-74 13s-74-5-74-13z" fill="#fff"/><path d="M26 112c0-7 33-12 74-12s74 5 74 12-33 12-74 12-74-5-74-12z" fill="#fff6ea"/><path d="M48 76h104v30c0 7-23 11-52 11s-52-4-52-11z" fill="#ffc2d1"/><ellipse cx="100" cy="76" rx="52" ry="10" fill="#ffe0e8"/><path d="M68 42h64v29c0 5-14 9-32 9s-32-4-32-9z" fill="#fff"/><ellipse cx="100" cy="42" rx="32" ry="7" fill="#fff6ea"/>' +
      rep(9, function (i) { return '<circle cx="' + (34 + i * 16.500) + '" cy="' + r1(130 + Math.sin(i / 8 * 3.140) * 9) + '" r="5" fill="#ef6f8a"/>'; }) + rep(7, function (i) { return '<circle cx="' + (56 + i * 14.700) + '" cy="' + r1(94 + Math.sin(i / 6 * 3.140) * 8) + '" r="4.500" fill="#fff"/>'; }) +
      rep(5, function (i) { return '<circle cx="' + (75 + i * 12.500) + '" cy="' + r1(58 + Math.sin(i / 4 * 3.140) * 6) + '" r="4" fill="#f5c542"/>'; }) + '<path d="M100 36C86 24 86 10 94 10c4 0 6 4 6 6 0-2 2-6 6-6 8 0 8 14-6 26z" fill="#ef4b5d"/>'
  };

  /* ───────── les gâteaux à couper, vus de dessus, cadre −100…100 ───────── */
  function ronde(n, ray, f) { return rep(n, function (i) { var a = (i + 0.5) / n * 6.2832; return f(r1(Math.cos(a) * ray), r1(Math.sin(a) * ray), i); }); }
  var formes = {
    rond: { barre: false, entier: '<circle r="96" fill="#e9ac4f"/><circle r="88" fill="#ffc2d1"/><circle r="88" fill="none" stroke="#fff" stroke-width="5" stroke-dasharray="3 9" stroke-linecap="round"/>' +
      ronde(24, 70, function (x, y) { return '<circle cx="' + x + '" cy="' + y + '" r="7.500" fill="#fff"/><circle cx="' + x + '" cy="' + (y - 1.500) + '" r="3.500" fill="#ffe9ef"/>'; }) +
      ronde(24, 40, function (x, y, i) { return '<circle cx="' + x + '" cy="' + y + '" r="5" fill="' + (i % 2 ? '#ef4b5d' : '#d93650') + '"/>'; }) },
    tarte: { barre: false, entier: '<circle r="97" fill="#d99a4e"/>' + ronde(24, 92, function (x, y) { return '<circle cx="' + x + '" cy="' + y + '" r="9" fill="#eab567"/>'; }) + '<circle r="84" fill="#ffe45c"/><circle r="84" fill="none" stroke="#f2bd1d" stroke-width="3"/>' +
      ronde(24, 62, function (x, y) { return '<circle cx="' + x + '" cy="' + y + '" r="8" fill="#fff"/><circle cx="' + x + '" cy="' + (y - 1.500) + '" r="4" fill="#fff3d0"/>'; }) + ronde(24, 30, function (x, y) { return '<circle cx="' + x + '" cy="' + y + '" r="4" fill="#fff" opacity=".8"/>'; }) },
    crepe: { barre: false, entier: '<circle r="96" fill="#dba24f"/><circle r="92" fill="#f4cf86"/>' + ronde(24, 74, function (x, y, i) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + (6 + i % 3 * 2) + '" ry="4" fill="#d99a4e" opacity=".5"/>'; }) +
      ronde(24, 44, function (x, y, i) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="' + (4 + (i + 1) % 3 * 2) + '" ry="3" fill="#d99a4e" opacity=".45"/>'; }) + ronde(24, 18, function (x, y) { return '<circle cx="' + x + '" cy="' + y + '" r="2.500" fill="#d99a4e" opacity=".45"/>'; }) },
    barre: { barre: true, entier: '<rect x="-96" y="-58" width="192" height="116" rx="8" fill="#4a2618"/><rect x="-90" y="-52" width="180" height="104" rx="5" fill="#7a452c"/>' +
      rep(24, function (i) { var x = -86.250 + i * 7.500; return '<circle cx="' + r1(x) + '" cy="' + (i % 2 ? -26 : -34) + '" r="2.600" fill="#f1d7b8"/><circle cx="' + r1(x) + '" cy="' + (i % 2 ? 6 : -2) + '" r="2.600" fill="#9a5f40"/><circle cx="' + r1(x) + '" cy="' + (i % 2 ? 36 : 28) + '" r="2.600" fill="#f1d7b8"/>'; }) },
    // le quatre-quarts vu de dessus : doré, fendu sur toute sa longueur (le dessin reste le même d'une part à l'autre)
    cake: { barre: true, entier: '<rect x="-96" y="-58" width="192" height="116" rx="14" fill="#c98a34"/><rect x="-90" y="-52" width="180" height="104" rx="10" fill="#eeb65a"/>' +
      '<rect x="-90" y="-52" width="180" height="26" rx="10" fill="#f3c672" opacity=".7"/><rect x="-84" y="-7" width="168" height="14" rx="7" fill="#f9dfa0"/><rect x="-84" y="-2" width="168" height="4" rx="2" fill="#d99a4e" opacity=".7"/>' }
  };

  var D = { ing: ing, petit: petit, amis: amis, gateaux: gateaux, formes: formes, souris: souris, couche: couche,
    svg: function (inner, vb, cls) { return '<svg viewBox="' + (vb || '0 0 100 100') + '"' + (cls ? ' class="' + cls + '"' : '') + ' aria-hidden="true">' + inner + '</svg>'; } };
  if (typeof module !== 'undefined' && module.exports) module.exports = D; else racine.Dessins = D;
})(typeof window !== 'undefined' ? window : this);
