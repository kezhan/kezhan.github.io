// La chasse aux mots : toutes les illustrations, dessinées à la main en SVG (une image par mot, viewBox 120 x 120),
// et Pépin l'écureuil. Chargé par index.html (window.Images) et par verifier.js (module.exports).
(function (racine) {
  'use strict';
  var E = '#1d2b4f';
  // deux traits superposés : un contour à l'encre, puis la couleur (pour les queues, les anses, les bras)
  function tube(d, couleur, l) { return '<path d="' + d + '" stroke="' + E + '" stroke-width="' + (l + 7) + '"/><path d="' + d + '" stroke="' + couleur + '" stroke-width="' + l + '"/>'; }
  function oeil(x, y, r) { return '<circle cx="' + x + '" cy="' + y + '" r="' + (r || 3.2) + '" fill="' + E + '" stroke="none"/>'; }
  function etoile(x, y, c) { return '<path class="a-brille" d="M' + x + ' ' + (y - 9) + 'l2.6 6.4 6.4 2.6-6.4 2.6-2.6 6.4-2.6-6.4-6.4-2.6 6.4-2.6z" fill="' + (c || '#fffaf0') + '" stroke-width="2"/>'; }
  var roue = function (x, y, r) { return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="#4a5468"/><circle cx="' + x + '" cy="' + y + '" r="' + (r * 0.4) + '" fill="#dfe5ee"/>'; };
  var vapeur = function (xs, y) { return '<path class="a-vapeur" d="' + xs.map(function (x) { return 'M' + x + ' ' + y + 'q-6 8 0 16'; }).join('') + '" stroke="#9aa7bd"/>'; };

  var D = {
    moto: '<path d="M38 87H70" stroke="#7d8799" stroke-width="7"/>' + roue(26, 84, 17) + roue(94, 84, 17) +
      '<path d="M94 84L78 40M68 38H85" stroke-width="5"/><path d="M26 84L44 60H72L60 84Z" fill="#dfe5ee"/>' +
      '<path d="M42 60Q58 38 80 52L72 66H44Z" fill="#ff6b5e"/><path d="M12 53H44L42 63H24Z" fill="' + E + '"/><circle cx="88" cy="50" r="7" fill="#ffcf4a"/>',
    velo: '<circle cx="28" cy="80" r="20" fill="#fffaf0"/><circle cx="92" cy="80" r="20" fill="#fffaf0"/>' +
      '<path d="M28 60V100M8 80H48M14 66L42 94M42 66L14 94M92 60V100M72 80H112M78 66L106 94M106 66L78 94" stroke-width="1.3"/>' +
      '<path d="M28 80L48 50H80L58 80ZM48 50L58 80M80 50L92 80" stroke-width="8"/><path d="M28 80L48 50H80L58 80ZM48 50L58 80M80 50L92 80" stroke="#ff6b5e" stroke-width="4"/>' +
      '<path d="M80 50L76 34H90" stroke-width="5"/><path d="M47 50L45 42M36 41H56" stroke-width="6"/><circle cx="58" cy="80" r="5" fill="#ffcf4a"/><path d="M58 80L67 92M62 92H72"/>',
    lune: '<circle cx="60" cy="60" r="54" fill="#2b3a6b" stroke="none"/><path d="M72 16A44 44 0 1 0 104 74A36 36 0 0 1 72 16Z" fill="#ffcf4a"/>' +
      '<path d="M44 56q6 5 12 0M50 76q8 5 15-1"/>' + etoile(90, 34) + etoile(100, 56, '#ffe98a') + etoile(74, 40, '#ffe98a'),
    soleil: '<g class="a-tourne"><path d="M60 5v15M60 100v15M5 60h15M100 60h15M21 21l11 11M88 88l11 11M21 99l11-11M88 32l11-11" stroke="#ff9f43" stroke-width="7"/></g>' +
      '<circle cx="60" cy="60" r="31" fill="#ffcf4a"/>' + oeil(50, 55) + oeil(70, 55) + '<path d="M47 68q13 11 26 0"/>',
    ballon: '<circle cx="60" cy="60" r="44" fill="#fffaf0"/><path d="M48 40Q70 20 82 22A44 44 0 0 1 104 56Q76 52 48 40Z" fill="#ff6b5e"/>' +
      '<path d="M48 40Q60 76 76 101A44 44 0 0 1 36 97Q38 66 48 40Z" fill="#4aa8ff"/><path d="M48 40Q28 44 17 52A44 44 0 0 1 40 21Q46 30 48 40Z" fill="#ffcf4a"/>' +
      '<circle cx="60" cy="60" r="44"/><circle cx="48" cy="40" r="5" fill="#fffaf0"/>',
    robot: '<path d="M60 8v12"/><circle class="a-brille" cx="60" cy="8" r="5" fill="#ff6b5e"/>' + tube('M32 66H19V84M88 66H101V84', '#9aa7bd', 5) + tube('M46 94V107H38M74 94V107H82', '#9aa7bd', 5) +
      '<rect x="36" y="20" width="48" height="34" rx="8" fill="#bfe3ff"/><circle cx="50" cy="35" r="6.5" fill="#fffaf0"/><circle cx="70" cy="35" r="6.5" fill="#fffaf0"/>' + oeil(50, 35, 2.4) + oeil(70, 35, 2.4) +
      '<path d="M50 46h20"/><rect x="32" y="58" width="56" height="36" rx="8" fill="#4aa8ff"/><circle cx="50" cy="71" r="5" fill="#ffcf4a"/><circle cx="68" cy="71" r="5" fill="#ff6b5e"/><path d="M44 84h32"/>',
    main: '<g fill="#ffd2a8">' + tube('M84 86L104 62', '#ffd2a8', 12) + '<rect x="29" y="32" width="14" height="46" rx="7"/><rect x="44" y="16" width="14" height="60" rx="7"/><rect x="59" y="12" width="14" height="64" rx="7"/><rect x="74" y="22" width="14" height="56" rx="7"/>' +
      '<path d="M29 62H88V84Q88 112 58 112Q29 112 29 84Z"/><path d="M31 58H86V74H31Z" stroke="none"/><path d="M82 86L100 64" stroke="#ffd2a8" stroke-width="12"/></g><path d="M44 62v10M59 62v10M74 62v10M46 92q12 8 26-2" stroke="#e9a877" stroke-width="2.5"/>',
    lapin: '<path d="M45 52Q32 8 46 6Q58 8 55 50Z" fill="#fffaf0"/><path d="M75 52Q88 8 74 6Q62 8 65 50Z" fill="#fffaf0"/><path d="M47 44Q41 18 46 14Q52 18 51 44Z" fill="#ff9ecb" stroke="none"/><path d="M73 44Q79 18 74 14Q68 18 69 44Z" fill="#ff9ecb" stroke="none"/>' +
      '<ellipse cx="60" cy="76" rx="33" ry="30" fill="#fffaf0"/>' + oeil(47, 70, 3.6) + oeil(73, 70, 3.6) + '<path d="M55 80h10l-5 6z" fill="#ff9ecb"/><path d="M60 86v5M60 91q-6 6-11 1M60 91q6 6 11 1"/>' +
      '<path d="M36 82H18M37 88L20 95M84 82h18M83 88l17 7" stroke-width="2"/><rect x="56" y="94" width="8" height="8" rx="2" fill="#fffaf0" stroke-width="2.5"/>',
    bateau: '<path d="M60 12V78"/><path d="M65 18L98 70H65Z" fill="#fffaf0"/><path d="M55 28L28 70H55Z" fill="#ff6b5e"/><path d="M14 78H106L94 100H26Z" fill="#b9774a"/><path d="M60 10l15 5-15 6z" fill="#ffcf4a"/>' +
      '<path class="a-vague" d="M4 107q9-8 18 0t18 0t18 0t18 0t18 0t18 0" stroke="#4aa8ff" stroke-width="5"/>',
    sapin: '<rect x="53" y="96" width="14" height="18" fill="#b9774a"/><path d="M60 54L98 100H22Z" fill="#2e9e6b"/><path d="M60 36L90 78H30Z" fill="#3cb37c"/><path d="M60 18L82 54H38Z" fill="#4cc38a"/>' +
      '<path class="a-brille" d="M60 3l4 9 10 1-7 7 2 10-9-5-9 5 2-10-7-7 10-1z" fill="#ffcf4a"/><g stroke-width="2"><circle cx="50" cy="68" r="4.5" fill="#ff6b5e"/><circle cx="70" cy="64" r="4.5" fill="#ffcf4a"/><circle cx="40" cy="90" r="4.5" fill="#4aa8ff"/><circle cx="80" cy="90" r="4.5" fill="#ff6b5e"/><circle cx="60" cy="86" r="4.5" fill="#ff9ecb"/><circle cx="60" cy="42" r="4" fill="#4aa8ff"/></g>',
    poisson: '<path d="M86 60L114 36V84Z" fill="#ff9f43"/><path d="M46 36Q60 14 76 36Z" fill="#ff9f43"/><ellipse cx="54" cy="60" rx="40" ry="27" fill="#ff9f43"/><path d="M38 40Q48 60 38 80"/>' +
      '<path d="M60 42q9 18 0 36M75 46q7 14 0 28" stroke="#fffaf0" stroke-width="5"/><circle cx="28" cy="54" r="6.5" fill="#fffaf0"/>' + oeil(27, 54, 2.4) + '<path d="M17 67q5 3 9 0"/>' +
      '<g class="a-vapeur" stroke-width="2"><circle cx="10" cy="34" r="4" fill="#bfe3ff"/><circle cx="19" cy="18" r="6" fill="#bfe3ff"/></g>',
    papillon: '<path d="M60 58Q30 10 12 30Q2 54 60 62Z" fill="#8b6fe8"/><path d="M60 58Q90 10 108 30Q118 54 60 62Z" fill="#8b6fe8"/><path d="M60 62Q22 66 22 88Q36 110 60 70Z" fill="#ff9ecb"/><path d="M60 62Q98 66 98 88Q84 110 60 70Z" fill="#ff9ecb"/>' +
      '<g stroke-width="2"><circle cx="32" cy="38" r="6.5" fill="#ffcf4a"/><circle cx="88" cy="38" r="6.5" fill="#ffcf4a"/><circle cx="38" cy="84" r="4.5" fill="#fffaf0"/><circle cx="82" cy="84" r="4.5" fill="#fffaf0"/></g>' +
      '<ellipse cx="60" cy="64" rx="6" ry="24" fill="' + E + '"/><path d="M58 42Q52 26 44 22M62 42Q68 26 76 22"/>',
    chat: tube('M84 98Q112 98 104 68', '#8d99ae', 7) + '<path d="M36 112Q28 70 60 66Q92 70 84 112Z" fill="#8d99ae"/><ellipse cx="60" cy="96" rx="12" ry="14" fill="#fffaf0" stroke="none"/><path d="M50 112v-9M70 112v-9"/>' +
      '<path d="M34 42L31 10L55 28Z" fill="#8d99ae"/><path d="M86 42L89 10L65 28Z" fill="#8d99ae"/><ellipse cx="60" cy="48" rx="31" ry="26" fill="#8d99ae"/>' +
      '<ellipse cx="47" cy="44" rx="5" ry="6.5" fill="#d6f59a" stroke-width="2"/><ellipse cx="73" cy="44" rx="5" ry="6.5" fill="#d6f59a" stroke-width="2"/><path d="M47 39v10M73 39v10" stroke-width="2.6"/>' +
      '<path d="M55 54h10l-5 6z" fill="#ff9ecb"/><path d="M60 60q-5 6-10 2M60 60q5 6 10 2"/><path d="M40 56H16M41 61L18 68M80 56h24M79 61l23 7" stroke-width="2"/>',
    chapeau: '<ellipse cx="60" cy="84" rx="53" ry="15" fill="#e2b07a"/><path d="M30 82Q26 28 60 28Q94 28 90 82Q60 94 30 82Z" fill="#edc391"/><path d="M29.5 68Q60 80 90.5 68L90 82Q60 94 30 82Z" fill="#ff6b5e"/>' +
      '<path d="M42 44q6-8 16-9" stroke="#fff1cf" stroke-width="4"/>',
    gateau: '<path d="M44 31v16M60 27v20M76 31v16" stroke-width="8"/><path d="M44 31v16M60 27v20M76 31v16" stroke="#4aa8ff" stroke-width="4"/>' +
      '<g class="a-flamme" stroke-width="2"><path d="M44 16q6 7 0 12q-6-5 0-12z" fill="#ffcf4a"/><path d="M60 12q6 7 0 12q-6-5 0-12z" fill="#ffcf4a"/><path d="M76 16q6 7 0 12q-6-5 0-12z" fill="#ffcf4a"/></g>' +
      '<rect x="32" y="46" width="56" height="28" rx="6" fill="#ff9ecb"/><rect x="18" y="72" width="84" height="30" rx="6" fill="#e2b07a"/><path d="M19 80q7 10 14 0t14 0t14 0t14 0t14 0t12 0" stroke="#fffaf0" stroke-width="5"/>' +
      '<g stroke="none" fill="#ff6b5e"><circle cx="44" cy="60" r="3.2"/><circle cx="60" cy="60" r="3.2"/><circle cx="76" cy="60" r="3.2"/></g><path d="M8 105H112" stroke-width="5"/>',
    lit: '<rect x="8" y="28" width="11" height="80" rx="3" fill="#b9774a"/><rect x="101" y="58" width="11" height="50" rx="3" fill="#b9774a"/><rect x="19" y="66" width="82" height="26" rx="4" fill="#fffaf0"/>' +
      '<rect x="21" y="50" width="28" height="18" rx="8" fill="#fffaf0"/><path d="M46 62H97Q101 62 101 68V92H42V66Q42 62 46 62Z" fill="#4aa8ff"/><path d="M52 72h42M52 82h42" stroke="#bfe3ff" stroke-width="3.5"/>' +
      '<g class="a-vapeur" fill="' + E + '" stroke="none" style="font-family:var(--f-titre)" font-weight="700"><text x="56" y="44" font-size="15">z</text><text x="70" y="32" font-size="20">z</text></g>',
    elephant: '<path d="M98 56Q110 68 104 86"/><rect x="46" y="78" width="17" height="30" rx="5" fill="#9aa7bd"/><rect x="77" y="78" width="17" height="30" rx="5" fill="#9aa7bd"/><ellipse cx="68" cy="62" rx="36" ry="28" fill="#aab6c9"/>' +
      tube('M22 60Q8 78 14 96Q17 105 26 100', '#aab6c9', 9) + '<circle cx="36" cy="48" r="23" fill="#aab6c9"/><path d="M22 62Q20 56 24 52" stroke="#aab6c9" stroke-width="9"/>' +
      '<path d="M42 30Q68 26 64 56Q60 74 44 64Z" fill="#8d99ae"/>' + oeil(29, 45) + '<path d="M30 64Q32 75 23 77" stroke-width="8"/><path d="M30 64Q32 75 23 77" stroke="#fffaf0" stroke-width="4"/>',
    pain: '<path d="M10 78Q10 40 60 40Q110 40 110 78Q110 96 60 96Q10 96 10 78Z" fill="#dd9a4c"/><path d="M12 82Q60 100 108 82" stroke="#b9774a" stroke-width="3"/>' +
      '<path d="M30 52Q42 60 36 78M52 46Q64 58 58 80M76 46Q88 58 82 78" stroke-width="10" stroke="#b9774a"/><path d="M30 52Q42 60 36 78M52 46Q64 58 58 80M76 46Q88 58 82 78" stroke="#fff1cf" stroke-width="5"/>' +
      '<g stroke="#2e9e6b" stroke-width="2.5"><path d="M94 30L104 8"/><path d="M98 22l8-1M96 26l-7-3M101 15l7-2M99 19l-7-4" stroke="#e8a92b" stroke-width="4"/></g>',
    sac: '<path d="M42 46Q42 12 60 12Q78 12 78 46" stroke-width="6"/><path d="M24 42H96L105 106H15Z" fill="#ff6b5e"/><path d="M22 58H98"/><rect x="50" y="51" width="20" height="15" rx="4" fill="#ffcf4a"/>' +
      '<path d="M30 70l-4 28" stroke="#ff9d93" stroke-width="4"/>',
    bol: vapeur([44, 60, 76], 12) + '<path d="M38 96h44l5 11H33z" fill="#3b8fe0"/><path d="M12 46H108Q108 98 60 98Q12 98 12 46Z" fill="#4aa8ff"/><ellipse cx="60" cy="46" rx="48" ry="10" fill="#fff1cf"/>' +
      '<path d="M17 64Q60 80 103 64" stroke="#fffaf0" stroke-width="5"/>',
    bus: '<rect x="8" y="28" width="104" height="60" rx="12" fill="#ffcf4a"/><g fill="#bfe3ff" stroke-width="2.5"><rect x="16" y="38" width="20" height="20" rx="4"/><rect x="40" y="38" width="20" height="20" rx="4"/><rect x="64" y="38" width="20" height="20" rx="4"/><rect x="90" y="38" width="14" height="42" rx="4"/></g>' +
      '<path d="M10 70H88" stroke="#ff6b5e" stroke-width="6"/>' + roue(32, 90, 11) + roue(84, 90, 11),
    cle: tube('M50 56L100 106M84 90L95 79M95 101L106 90', '#ffcf4a', 7) + '<circle cx="34" cy="40" r="23" fill="#ffcf4a"/><circle cx="34" cy="40" r="8" fill="#fffaf0"/>' + etoile(86, 30, '#ffe98a'),
    banane: '<path d="M18 30Q20 86 78 94Q100 96 108 84Q66 80 38 28Q28 18 18 30Z" fill="#ffd93b"/><path d="M30 38Q42 78 98 89" stroke="#e8a92b" stroke-width="2.5"/><path d="M18 30l3-11 11 4-4 8z" fill="#b9774a"/><path d="M102 84l6 0" stroke-width="6"/>',
    domino: '<g transform="rotate(-18 60 60)"><rect x="33" y="8" width="54" height="104" rx="10" fill="#fffaf0"/><path d="M33 60H87"/><g fill="' + E + '" stroke="none"><circle cx="46" cy="22" r="5.5"/><circle cx="60" cy="34" r="5.5"/><circle cx="74" cy="46" r="5.5"/><circle cx="47" cy="74" r="5.5"/><circle cx="73" cy="74" r="5.5"/><circle cx="47" cy="98" r="5.5"/><circle cx="73" cy="98" r="5.5"/></g></g>',
    chaussure: '<path d="M14 22H38Q44 22 46 34Q52 56 80 62Q108 68 108 86V92H14Z" fill="#ff6b5e"/><path d="M10 90H110V98Q110 105 103 105H17Q10 105 10 98Z" fill="#fffaf0"/><path d="M84 64Q90 78 108 82" />' +
      '<path d="M54 50l-9 8M64 56l-9 8M74 60l-9 8" stroke="#fffaf0" stroke-width="4.5"/><path d="M14 36H30" stroke="#ffcf4a" stroke-width="5"/><path d="M22 70q14-10 30 0" stroke="#fffaf0" stroke-width="4"/>',
    fauteuil: '<rect x="18" y="96" width="9" height="13" fill="#b9774a"/><rect x="93" y="96" width="9" height="13" fill="#b9774a"/><rect x="26" y="12" width="68" height="66" rx="18" fill="#8b6fe8"/>' +
      '<rect x="30" y="60" width="60" height="28" rx="8" fill="#b7a3f5"/><rect x="9" y="46" width="25" height="50" rx="11" fill="#a48cf0"/><rect x="86" y="46" width="25" height="50" rx="11" fill="#a48cf0"/><rect x="14" y="84" width="92" height="14" rx="5" fill="#8b6fe8"/>' +
      '<path d="M48 28v0M72 28v0M60 42v0" stroke-width="5"/>',
    dent: '<circle cx="60" cy="60" r="54" fill="#bfe3ff" stroke="none"/><path d="M36 28Q48 18 60 26Q72 18 84 28Q96 40 88 62Q84 76 82 92Q80 104 72 100Q68 96 66 78Q64 68 60 68Q56 68 54 78Q52 96 48 100Q40 104 38 92Q36 76 32 62Q24 40 36 28Z" fill="#fffaf0"/>' +
      '<path d="M42 38q6-6 12-4" stroke="#bfe3ff" stroke-width="4"/>' + etoile(92, 26, '#ffcf4a'),
    pantalon: '<path d="M34 12H86L97 108H68L60 46L52 108H23Z" fill="#4a7fd6"/><path d="M33 25H87M60 25V46"/><rect x="56" y="14" width="8" height="8" rx="2" fill="#ffcf4a" stroke-width="2"/><path d="M40 31q2 10 11 10M80 31q-2 10-11 10" stroke-width="2.2"/>' +
      '<path d="M26 98H51M69 98H94" stroke="#2f5fb0" stroke-width="3"/>',
    de: '<path d="M60 10L104 32V82L60 110L16 82V32Z" fill="#fffaf0"/><path d="M16 32L60 56V110L16 82Z" fill="#e9edf3" stroke="none"/><path d="M60 56L104 32V82L60 110Z" fill="#d5dce6" stroke="none"/><path d="M60 10L104 32V82L60 110L16 82V32ZM16 32L60 56L104 32M60 56V110"/>' +
      '<ellipse cx="60" cy="33" rx="8" ry="4.5" fill="#ff6b5e" stroke="none"/><g fill="' + E + '" stroke="none"><ellipse cx="29" cy="56" rx="4" ry="5"/><ellipse cx="47" cy="88" rx="4" ry="5"/><ellipse cx="72" cy="92" rx="4" ry="5"/><ellipse cx="82" cy="70" rx="4" ry="5"/><ellipse cx="92" cy="49" rx="4" ry="5"/></g>',
    panier: tube('M30 54Q30 10 60 10Q90 10 90 54', '#b9774a', 6) + '<path d="M14 52H106L96 106H24Z" fill="#e2b07a"/><path d="M17 68H103M20 81H100M22 94H98M38 56L41 104M60 56V104M82 56L79 104" stroke="#b9774a" stroke-width="3"/><rect x="9" y="45" width="102" height="13" rx="6.5" fill="#b9774a"/>',
    nez: '<circle cx="60" cy="60" r="48" fill="#ffd2a8"/>' + oeil(41, 46) + oeil(79, 46) + '<path d="M45 90q15 9 30 0"/><path d="M55 40Q56 60 47 69Q43 80 55 79Q60 85 65 79Q77 80 73 69Q64 60 65 40" fill="#ffb07c"/><path d="M53 74q2 3 4 2M67 74q-2 3-4 2" stroke-width="2.5"/>' +
      '<circle class="a-tourne" cx="60" cy="64" r="26" stroke="#ff6b5e" stroke-dasharray="6 7.6"/>',
    escalier: '<path d="M12 108V86H34V64H56V42H78V20H108V108Z" fill="#e2b07a"/><path d="M12 86H34M34 64H56M56 42H78M78 20H108" stroke="#b9774a" stroke-width="8"/><path d="M12 108V86H34V64H56V42H78V20H108V108Z"/>' +
      '<path d="M23 86V58M45 64V36M67 42V14M17 64L72 9" stroke-width="3"/>',
    girafe: '<path d="M43 114L52 52H76L85 114Z" fill="#ffcf4a"/><path d="M55 72l9 2-2 10-9-2zM68 90l9 1-1 11-9-2zM53 98l7 2-1 9-8-1z" fill="#b9774a" stroke="none"/>' +
      '<path d="M52 26V10M70 26V10" stroke-width="5"/><circle cx="52" cy="9" r="4.5" fill="#b9774a"/><circle cx="70" cy="9" r="4.5" fill="#b9774a"/><path d="M44 32L25 24L38 42Z" fill="#ffcf4a"/><path d="M80 32L99 24L86 42Z" fill="#ffcf4a"/>' +
      '<path d="M44 28Q62 14 80 28Q83 46 75 60Q62 72 49 60Q41 46 44 28Z" fill="#ffcf4a"/><ellipse cx="62" cy="58" rx="15" ry="10" fill="#ffe7a3"/>' + oeil(52, 38) + oeil(72, 38) + oeil(57, 57, 1.6) + oeil(67, 57, 1.6) +
      '<path d="M58 26l6 1-1 6-6-1z" fill="#b9774a" stroke="none"/>',
    phare: '<g class="a-brille" stroke="none" fill="#ffe98a"><path d="M52 24L4 8V40Z"/><path d="M68 24L116 8V40Z"/></g><path d="M18 110Q30 94 60 98Q90 94 102 110Z" fill="#9aa7bd"/><path d="M46 34H74L82 100H38Z" fill="#fffaf0"/>' +
      '<path d="M44.1 50H75.900L77.900 66H42.1Z" fill="#ff6b5e" stroke="none"/><path d="M40.200 82H79.800L82 100H38Z" fill="#ff6b5e" stroke="none"/><path d="M46 34H74L82 100H38Z"/>' +
      '<rect x="48" y="14" width="24" height="20" fill="#ffcf4a"/><path d="M43 14L60 2L77 14Z" fill="#ff6b5e"/><path d="M41 34H79" stroke-width="5"/><path d="M55 100V89q5-6 10 0v11z" fill="' + E + '"/>',
    dauphin: '<path class="a-vague" d="M4 104q9-8 18 0t18 0t18 0t18 0t18 0t18 0" stroke="#4aa8ff" stroke-width="5"/><path d="M58 34L52 12L76 36Z" fill="#3b8fe0"/>' +
      '<path d="M110 70L94 60Q70 20 34 44Q20 54 15 74L3 68L10 84L4 98L22 90Q30 68 52 64Q76 60 90 76Z" fill="#4aa8ff"/><path d="M90 76Q76 60 52 64Q40 66 32 74Q52 70 70 74Z" fill="#d7f0ff" stroke="none"/>' +
      '<path d="M60 62L54 84L74 66Z" fill="#3b8fe0"/>' + oeil(84, 60, 3) + '<path d="M96 68q6 0 10 2" stroke-width="2.5"/>',
    fleur: '<path d="M60 62V114" stroke="#2e9e6b" stroke-width="6"/><path d="M60 94Q40 78 30 92Q44 106 60 94Z" fill="#4cc38a"/><path d="M60 102Q80 86 90 100Q76 114 60 102Z" fill="#4cc38a"/>' +
      '<g fill="#ff9ecb"><circle cx="81" cy="42" r="14"/><circle cx="70.5" cy="60" r="14"/><circle cx="49.5" cy="60" r="14"/><circle cx="39" cy="42" r="14"/><circle cx="49.5" cy="24" r="14"/><circle cx="70.5" cy="24" r="14"/></g><circle cx="60" cy="42" r="13" fill="#ffcf4a"/>',
    citron: '<path d="M56 28Q60 6 84 8Q82 28 56 28Z" fill="#4cc38a"/><path d="M14 62Q22 28 60 28Q92 28 104 52L115 58L106 69Q96 98 60 98Q26 98 16 73L5 66Z" fill="#ffd93b"/><path d="M32 52Q42 40 56 38" stroke="#fff6b8" stroke-width="5"/>' +
      '<g fill="#e8a92b" stroke="none"><circle cx="50" cy="70" r="1.8"/><circle cx="66" cy="60" r="1.8"/><circle cx="76" cy="76" r="1.8"/><circle cx="58" cy="84" r="1.8"/><circle cx="84" cy="58" r="1.8"/></g>',
    glacon: '<path d="M14 110Q60 98 106 110" stroke="#4aa8ff" stroke-width="5"/><path d="M60 14L102 34V80L60 102L18 80V34Z" fill="#d7f0ff"/><path d="M60 54L102 34V80L60 102Z" fill="#a9dbfb" stroke="none"/><path d="M60 14L102 34V80L60 102L18 80V34ZM18 34L60 54L102 34M60 54V102"/>' +
      '<path d="M28 48v20M37 54v10" stroke="#fffaf0" stroke-width="4.5"/><path class="a-vapeur" d="M104 88q6 9 0 13q-6-4 0-13z" fill="#4aa8ff" stroke-width="2"/>',
    tasse: vapeur([44, 62], 6) + tube('M84 48Q108 46 106 64Q104 80 80 80', '#ff6b5e', 6) + '<ellipse cx="55" cy="100" rx="47" ry="9" fill="#fffaf0"/><path d="M22 34H88V68Q88 94 55 94Q22 94 22 68Z" fill="#ff6b5e"/><ellipse cx="55" cy="34" rx="33" ry="7.5" fill="#7a4a2a"/>' +
      '<g fill="#fffaf0" stroke="none"><circle cx="40" cy="62" r="4.5"/><circle cx="56" cy="74" r="4.5"/><circle cx="70" cy="60" r="4.5"/></g>',
    escargot: '<path d="M100 66L96 46M107 66L113 48"/>' + oeil(96, 43, 3.6) + oeil(114, 45, 3.6) + '<path d="M8 98Q10 86 24 86H92Q92 62 104 62Q114 64 112 82Q112 106 96 106H16Q8 106 8 98Z" fill="#edc391"/>' +
      '<circle cx="52" cy="62" r="34" fill="#ff9f43"/><path d="M52 62a6 6 0 0 1 6 6a12 12 0 0 1-12 12a18 18 0 0 1-18-18a24 24 0 0 1 24-24a28 28 0 0 1 28 28"/><path d="M103 86q4 3 7 0" stroke-width="2.5"/>',
    guitare: '<g transform="rotate(38 60 60) translate(9 22) scale(.8)"><rect x="54" y="-12" width="12" height="64" fill="#7a4a2a"/><rect x="50" y="-26" width="20" height="16" rx="3" fill="' + E + '"/>' +
      '<path d="M60 44Q84 44 80 62Q78 70 84 80Q94 112 60 114Q26 112 36 80Q42 70 40 62Q36 44 60 44Z" fill="#e2a55a"/><circle cx="60" cy="74" r="10" fill="' + E + '"/><rect x="48" y="95" width="24" height="6" fill="#7a4a2a" stroke-width="2"/>' +
      '<path d="M56.5 -10V97M60 -10V97M63.5 -10V97" stroke="#fffaf0" stroke-width="1.2"/></g>',
    pigeon: '<path d="M90 68L116 86L96 88Z" fill="#7d8799"/><path d="M56 90V105M70 90V105M48 107h12M62 107h12" stroke="#ff6b8a"/><path d="M28 58Q32 86 62 92Q90 94 102 74Q84 50 56 48Z" fill="#b6c1d2"/>' +
      '<path d="M28 60Q22 34 34 24Q48 16 55 30Q60 44 56 54Z" fill="#b6c1d2"/><path d="M29 53Q42 62 57 50" stroke="#4cc38a" stroke-width="5"/><path d="M30 60Q44 69 58 57" stroke="#8b6fe8" stroke-width="4"/>' +
      '<path d="M52 60Q78 54 96 74Q76 86 58 76Q50 70 52 60Z" fill="#8d99ae"/><path d="M68 62l11 16M79 64l9 12" stroke-width="2.5"/><path d="M27 30L10 35L28 39Z" fill="#f2a65a"/><circle cx="38" cy="30" r="4.5" fill="#ff9f43" stroke-width="2"/>' + oeil(38, 30, 1.8),
    bague: '<circle cx="60" cy="74" r="31" stroke-width="16"/><circle cx="60" cy="74" r="31" stroke="#ffcf4a" stroke-width="9"/><path d="M42 34L52 18H68L78 34L60 54Z" fill="#4aa8ff"/><path d="M42 34H78M52 18L60 34L68 18M60 34V54" stroke-width="2"/>' +
      etoile(94, 22, '#ffe98a') + etoile(24, 30),
    champignon: '<path d="M26 110l5-9 5 9M84 110l5-9 5 9" stroke="#2e9e6b"/><path d="M46 62Q41 98 44 106Q60 114 76 106Q79 98 74 62Z" fill="#fff1cf"/><path d="M10 66Q12 16 60 14Q108 16 110 66Q60 80 10 66Z" fill="#ff6b5e"/>' +
      '<g fill="#fffaf0" stroke-width="2"><circle cx="40" cy="40" r="8.5"/><circle cx="72" cy="32" r="6.5"/><circle cx="88" cy="54" r="7"/><circle cx="58" cy="57" r="5"/><circle cx="24" cy="58" r="4.5"/></g>',
    tambour: tube('M28 6L52 42M92 6L68 42', '#e2b07a', 4) + '<circle cx="27" cy="6" r="5" fill="#e2b07a"/><circle cx="93" cy="6" r="5" fill="#e2b07a"/><path d="M18 46V88Q18 104 60 104Q102 104 102 88V46Z" fill="#ff6b5e"/>' +
      '<path d="M19 58L32 92L46 62L60 97L74 62L88 92L101 58" stroke="#ffcf4a" stroke-width="3"/><ellipse cx="60" cy="46" rx="42" ry="13" fill="#fff1cf"/>',
    lampe: '<circle class="a-brille" cx="60" cy="42" r="46" fill="#fff3b0" stroke="none"/><rect x="56" y="62" width="8" height="34" fill="#9aa7bd"/><path d="M34 110Q34 94 60 94Q86 94 86 110Z" fill="#8b6fe8"/><path d="M40 16H80L97 62H23Z" fill="#ffcf4a"/>' +
      '<path d="M74 62v13"/><circle cx="74" cy="78" r="3.5" fill="#ff6b5e" stroke-width="2"/>',
    bonbon: '<path d="M36 60L6 36Q14 60 6 84Z" fill="#ff9ecb"/><path d="M84 60L114 36Q106 60 114 84Z" fill="#ff9ecb"/><ellipse cx="60" cy="60" rx="31" ry="25" fill="#ff6b5e"/>' +
      '<path d="M45 41Q57 60 45 79M60 36Q72 60 60 84M75 41Q87 60 75 79" stroke="#fffaf0" stroke-width="5"/><ellipse cx="60" cy="60" rx="31" ry="25"/>',
    renard: '<path d="M22 52L18 8L52 30Z" fill="#ff8c3a"/><path d="M98 52L102 8L68 30Z" fill="#ff8c3a"/><path d="M27 38L25 19L41 30Z" fill="' + E + '" stroke="none"/><path d="M93 38L95 19L79 30Z" fill="' + E + '" stroke="none"/>' +
      '<path d="M12 52Q30 26 60 26Q90 26 108 52Q92 82 60 110Q28 82 12 52Z" fill="#ff8c3a"/><path d="M12 52Q36 60 48 78L60 110Q28 82 12 52Z" fill="#fffaf0" stroke="none"/><path d="M108 52Q84 60 72 78L60 110Q92 82 108 52Z" fill="#fffaf0" stroke="none"/>' +
      '<path d="M12 52Q30 26 60 26Q90 26 108 52Q92 82 60 110Q28 82 12 52Z"/>' + oeil(44, 56, 4.2) + oeil(76, 56, 4.2) + '<ellipse cx="60" cy="103" rx="7.5" ry="5.5" fill="' + E + '"/>',
    tapis: '<path d="M30 34v-8M40 34v-8M50 34v-8M60 34v-8M70 34v-8M80 34v-8M90 34v-8M12 92v11M24 92v11M36 92v11M48 92v11M60 92v11M72 92v11M84 92v11M96 92v11M108 92v11" stroke-width="2.5"/>' +
      '<path d="M26 34H94L112 92H8Z" fill="#ff6b5e"/><path d="M36 44H84L97 82H23Z" fill="#ffcf4a" stroke-width="2.5"/><path d="M60 49L78 63L60 77L42 63Z" fill="#4aa8ff" stroke-width="2.5"/>',
    tente: '<path d="M4 102H116" stroke="#2e9e6b" stroke-width="6"/><path d="M26 78L8 98M94 78l18 20" stroke-width="2.5"/><path d="M60 20V8"/><path d="M60 7l13 4-13 5z" fill="#ff6b5e" stroke-width="2.5"/>' +
      '<path d="M60 20L108 102H12Z" fill="#ff9f43"/><path d="M60 46L81 102H39Z" fill="' + E + '"/><path d="M60 46L39 102H53Z" fill="#ffcf4a"/>',
    serpent: tube('M12 100Q4 72 32 74Q58 78 56 54Q52 30 80 30Q98 32 98 50', '#4cc38a', 12) + '<path d="M97 70v10l-4 6M97 80l4 6" stroke="#ff6b5e" stroke-width="2.8"/><ellipse cx="97" cy="56" rx="13" ry="15" fill="#4cc38a"/>' + oeil(92, 53, 2.6) + oeil(102, 53, 2.600) +
      '<g fill="#ffcf4a" stroke="none"><circle cx="22" cy="78" r="3.5"/><circle cx="40" cy="75" r="3.5"/><circle cx="55" cy="64" r="3.5"/><circle cx="58" cy="44" r="3.5"/><circle cx="72" cy="31" r="3.5"/></g>',
    chant: '<g class="a-vapeur"><path d="M84 20V52M84 20L106 14V44"/><ellipse cx="78" cy="54" rx="8" ry="6" fill="' + E + '"/><ellipse cx="100" cy="46" rx="8" ry="6" fill="' + E + '"/></g><circle cx="44" cy="72" r="36" fill="#ffd2a8"/>' +
      '<path d="M26 62q6-6 12 0M50 62q6-6 12 0"/><ellipse cx="44" cy="86" rx="10" ry="12" fill="' + E + '"/><path d="M38 92q6-5 12 0" stroke="#ff6b5e" stroke-width="4"/>'
  };

  function image(nom, titre) {
    if (!D[nom]) return '';
    return '<svg class="img" viewBox="0 0 120 120" ' + (titre ? 'role="img" aria-label="' + titre + '"' : 'aria-hidden="true"') +
      ' fill="none" stroke="' + E + '" stroke-width="3.5" stroke-linecap="round" stroke-linejoin="round">' + D[nom] + '</svg>';
  }

  // Pépin l'écureuil et son filet à mots
  function pepin(filet) {
    return '<svg class="pepin" viewBox="-8 0 216 224" aria-hidden="true" fill="none" stroke="' + E + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round">' +
      '<g class="p-queue"><path d="M124 196Q198 200 186 120Q176 62 130 74Q102 86 116 114Q150 100 148 134Q146 160 116 172Z" fill="#e0782f"/><path d="M168 128Q164 92 138 90" stroke="#f6b27a" stroke-width="7"/></g>' +
      (filet ? '<g class="p-filet"><path d="M44 132L22 44" stroke-width="11"/><path d="M44 132L22 44" stroke="#b9774a" stroke-width="5"/><path d="M-2 34Q2 78 20 80Q38 76 42 30" fill="rgba(255,255,255,.55)" stroke-width="3.5"/>' +
        '<path d="M8 40L12 74M20 40V80M32 38L28 76M0 52H40M4 66H36" stroke-width="1.6"/><ellipse cx="20" cy="33" rx="22" ry="9" fill="none" stroke-width="5"/></g>' : '') +
      '<ellipse cx="74" cy="208" rx="19" ry="9" fill="#e0782f"/><ellipse cx="116" cy="208" rx="19" ry="9" fill="#e0782f"/>' +
      '<g class="p-corps"><ellipse cx="96" cy="160" rx="42" ry="48" fill="#f0934a"/><ellipse cx="94" cy="170" rx="25" ry="33" fill="#fff1cf" stroke="none"/>' +
      (filet ? '<path d="M64 152Q46 146 42 126" stroke-width="18"/><path d="M64 152Q46 146 42 126" stroke="#f0934a" stroke-width="9"/>' : '<path d="M62 150Q48 162 56 178" stroke-width="18"/><path d="M62 150Q48 162 56 178" stroke="#f0934a" stroke-width="9"/>') +
      '<path d="M130 150Q144 162 136 178" stroke-width="18"/><path d="M130 150Q144 162 136 178" stroke="#f0934a" stroke-width="9"/></g>' +
      '<g class="p-tete"><path d="M58 58L50 16L82 42Z" fill="#f0934a"/><path d="M128 58L138 16L106 42Z" fill="#f0934a"/><path d="M62 46L58 30L72 42Z" fill="#ffc9a0" stroke="none"/><path d="M124 46L130 30L114 42Z" fill="#ffc9a0" stroke="none"/>' +
      '<ellipse cx="94" cy="82" rx="48" ry="41" fill="#f0934a"/><ellipse cx="94" cy="98" rx="32" ry="21" fill="#fff1cf" stroke="none"/>' +
      '<g class="p-yeux"><circle cx="74" cy="76" r="8.5" fill="' + E + '" stroke="none"/><circle cx="114" cy="76" r="8.5" fill="' + E + '" stroke="none"/><circle cx="77" cy="73" r="3" fill="#fff" stroke="none"/><circle cx="117" cy="73" r="3" fill="#fff" stroke="none"/></g>' +
      '<ellipse cx="94" cy="92" rx="5.5" ry="4" fill="' + E + '" stroke="none"/><path d="M94 96v5M94 101q-7 7-14 1M94 101q7 7 14 1" stroke-width="3.5"/><rect x="89" y="104" width="10" height="8" rx="2" fill="#fffaf0" stroke-width="3"/>' +
      '<circle cx="62" cy="96" r="6" fill="#ffb38a" stroke="none" opacity=".8"/><circle cx="126" cy="96" r="6" fill="#ffb38a" stroke="none" opacity=".8"/></g></svg>';
  }

  var api = { image: image, pepin: pepin, noms: Object.keys(D) };
  if (typeof module !== 'undefined' && module.exports) module.exports = api; else racine.Images = api;
})(typeof window !== 'undefined' ? window : this);
