/* Le potager des saisons : tous les dessins, en SVG. Le trait brun vient de style.css (.trait) ;
 * « nu » = sans trait, « libre » = trait choisi ici. */
window.Dessins = (function () {
  'use strict';
  const L = (c, w, d, k) => '<path class="libre' + (k ? ' ' + k : '') + '" fill="none" stroke="' + c + '" stroke-width="' + w + '" stroke-linecap="round" stroke-linejoin="round" d="' + d + '"/>';
  const reflet = d => '<path class="nu" fill="#fff" opacity=".42" d="' + d + '"/>';
  const yeux = (x1, y1, x2, y2, r) => '<g class="nu" fill="#2b2320"><circle cx="' + x1 + '" cy="' + y1 + '" r="' + (r || 3) + '"/><circle cx="' + x2 + '" cy="' + y2 + '" r="' + (r || 3) + '"/></g>';
  const fleur5 = (x, y, r, c, coeur) => { let s = '<g class="fl5">'; for (let i = 0; i < 5; i++) { const a = i * 1.2566 - 1.57; s += '<circle fill="' + c + '" cx="' + (x + Math.cos(a) * r).toFixed(1) + '" cy="' + (y + Math.sin(a) * r).toFixed(1) + '" r="' + (r * .78).toFixed(1) + '"/>'; } return s + '<circle fill="' + (coeur || '#f2a51c') + '" cx="' + x + '" cy="' + y + '" r="' + (r * .62).toFixed(1) + '"/></g>'; };
  const arbre = (f, sol, extra) => '<path class="nu" fill="' + sol + '" d="M0 78Q50 66 100 78V100H0Z"/><path fill="#8a5a36" d="M44 84Q48 60 46 44H54Q52 60 56 84Z"/>' + (f ? '<circle fill="' + f + '" cx="32" cy="40" r="18"/><circle fill="' + f + '" cx="68" cy="40" r="18"/><circle fill="' + f + '" cx="50" cy="26" r="22"/>' : L('#8a5a36', 5, 'M50 46 30 22M50 46 70 22M50 44V12M38 31 24 30M62 31 76 30')) + (extra || '');

  const AILES = '<g class="ailes"><ellipse fill="#eaf6ff" cx="46" cy="28" rx="13" ry="21" transform="rotate(-22 46 28)"/><ellipse fill="#eaf6ff" cx="66" cy="30" rx="12" ry="19" transform="rotate(22 66 30)"/></g>';
  const I = {
    /* --- Fruits et légumes --- */
    carotte: '<path fill="#58a845" d="M50 40C38 34 30 20 34 6 44 12 50 24 50 40ZM50 40C62 34 70 20 66 6 56 12 50 24 50 40ZM50 42C44 28 46 12 50 2 54 12 56 28 50 42Z"/><path fill="#f58a2c" d="M34 44Q50 32 66 44 62 74 50 97 38 74 34 44Z"/>' + L('#c9641a', 2.6, 'M40 54h9M53 63h7M44 73h7') + reflet('M39 46q4-5 9-5-5 6-5 16Z'),
    radis: '<path fill="#58a845" d="M50 42C40 38 26 26 30 6 44 12 52 26 50 42ZM50 42C60 38 74 26 70 6 56 12 48 26 50 42Z"/><path fill="#e8436a" d="M50 40C72 40 78 64 62 76Q54 82 50 97 46 82 38 76C22 64 28 40 50 40Z"/><path class="nu" fill="#fff" opacity=".9" d="M42 79Q50 85 58 79 53 85 50 95 47 85 42 79Z"/>' + reflet('M34 56q2-9 11-11-6 6-6 15Z'),
    pdt: '<path fill="#d9a865" d="M16 56C14 36 40 26 60 30 84 34 92 56 78 72 62 86 20 82 16 56Z"/><g class="nu" fill="#9a6b3a"><circle cx="36" cy="50" r="2.6"/><circle cx="58" cy="44" r="2.6"/><circle cx="66" cy="64" r="2.6"/><circle cx="42" cy="68" r="2.2"/></g>' + reflet('M24 50q4-12 16-15-9 7-10 17Z'),
    tomate: '<circle fill="#e5392f" cx="50" cy="58" r="33"/><path fill="#4c9a3f" d="M50 31 43 18 46 30 30 26 42 34 32 42 46 37 50 46 54 37 68 42 58 34 70 26 54 30 57 18Z"/>' + reflet('M26 54q4-15 17-18-10 8-11 21Z'),
    salade: '<path fill="#7cc254" d="M50 12C62 6 74 14 76 26 90 30 95 46 87 57 93 71 81 86 66 84 58 95 42 95 34 84 19 86 7 71 13 57 5 46 10 30 24 26 26 14 38 6 50 12Z"/><path fill="#a5d86a" d="M50 27C58 23 67 29 67 38 77 42 77 54 71 60 73 71 62 77 54 73 48 79 37 75 35 66 25 64 23 52 29 46 27 35 40 25 50 27Z"/><path fill="#d2f09a" d="M50 40c6-2 11 3 9 8 6 4 2 12-4 12-4 5-13 3-13-3-6-4-3-12 2-13 0-2 2-4 6-4Z"/>',
    fraise: '<path fill="#e5392f" d="M50 95C29 82 17 58 26 42 34 30 66 30 74 42 83 58 71 82 50 95Z"/><path fill="#4c9a3f" d="M50 40 32 27 41 40 24 41 41 47 50 42 59 47 76 41 59 40 68 27Z"/>' + L('#4c9a3f', 4, 'M50 36V22') + '<g class="nu" fill="#ffe27a"><ellipse cx="38" cy="58" rx="2" ry="2.8"/><ellipse cx="52" cy="56" rx="2" ry="2.8"/><ellipse cx="64" cy="60" rx="2" ry="2.8"/><ellipse cx="44" cy="70" rx="2" ry="2.8"/><ellipse cx="58" cy="72" rx="2" ry="2.8"/><ellipse cx="50" cy="83" rx="2" ry="2.8"/></g>',
    pomme: '<path fill="#e5392f" d="M50 36C38 24 15 32 17 56 19 80 38 95 50 88 62 95 81 80 83 56 85 32 62 24 50 36Z"/>' + L('#6b4326', 4, 'M50 36Q50 24 55 15') + '<path fill="#58a845" d="M55 22C61 9 76 9 83 14 77 25 64 29 55 22Z"/>' + reflet('M25 52q3-14 15-16-9 8-9 20Z'),
    poire: '<path fill="#d3dc55" d="M50 22C40 22 40 36 36 46 23 58 21 78 34 89 42 96 58 96 66 89 79 78 77 58 64 46 60 36 60 22 50 22Z"/>' + L('#6b4326', 4, 'M50 22Q50 12 56 7') + '<path fill="#58a845" d="M54 15C60 5 73 5 78 10 72 19 61 21 54 15Z"/>' + reflet('M32 62q2-12 10-16-5 8-4 18Z'),
    cerise: L('#5c8a3a', 3.6, 'M33 60Q40 30 62 14M68 64Q70 36 62 14') + '<path fill="#58a845" d="M62 14C70 3 85 5 92 12 84 23 70 23 62 14Z"/><circle fill="#c81e3a" cx="31" cy="72" r="18"/><circle fill="#c81e3a" cx="69" cy="76" r="18"/>' + reflet('M19 68q2-9 10-11-5 5-5 13ZM57 72q2-9 10-11-5 5-5 13Z'),
    citrouille: '<ellipse fill="#ee861c" cx="25" cy="62" rx="19" ry="27"/><ellipse fill="#ee861c" cx="75" cy="62" rx="19" ry="27"/><ellipse fill="#f79a2c" cx="50" cy="62" rx="25" ry="31"/><path fill="#5c8a3a" d="M45 33Q46 22 39 17L50 12Q55 23 56 33Z"/>' + reflet('M34 50q3-12 11-15-5 8-5 18Z'),
    courgette: '<g transform="rotate(-38 50 50)"><rect fill="#8a9a4a" x="80" y="43" width="14" height="14" rx="3"/><rect fill="#3f8f3f" x="6" y="35" width="78" height="30" rx="15"/>' + L('#7cc254', 3, 'M20 44h50M18 56h52') + '</g>',
    asperge: [30, 50, 70].map(x => '<path fill="#7cb84e" d="M' + (x - 8) + ' 94V34Q' + x + ' 2 ' + (x + 8) + ' 34V94Z"/>' + L('#4c8a34', 2.6, 'M' + (x - 5) + ' 26l5 6 5-6M' + (x - 5) + ' 40l5 5 5-5M' + (x - 5) + ' 54l5 5 5-5')).join('') + '<rect fill="#c9634a" x="18" y="68" width="64" height="10" rx="4"/>',
    epinard: '<path fill="#2f7d3a" d="M50 62C29 58 14 40 21 14 45 17 55 38 50 62Z"/><path fill="#3f9146" d="M50 62C71 58 86 40 79 14 55 17 45 38 50 62Z"/><path fill="#4aa350" d="M50 68C37 54 37 28 50 6 63 28 63 54 50 68Z"/>' + L('#2a6a32', 3, 'M50 22V95'),
    brocoli: '<path fill="#9ccf6a" d="M42 54h16l5 41H37Z"/><g fill="#2f8a3c"><circle cx="28" cy="46" r="17"/><circle cx="72" cy="46" r="17"/><circle cx="50" cy="30" r="21"/><circle cx="41" cy="52" r="13"/><circle cx="60" cy="52" r="13"/></g><g class="nu" fill="#4aa350"><circle cx="44" cy="26" r="5"/><circle cx="24" cy="42" r="4"/><circle cx="68" cy="40" r="4"/></g>',
    petitpois: '<path fill="#6db44e" d="M6 42Q50 26 94 42 50 94 6 42Z"/><g fill="#9ad860"><circle cx="25" cy="50" r="10"/><circle cx="42" cy="58" r="11"/><circle cx="60" cy="58" r="11"/><circle cx="76" cy="50" r="10"/></g><path fill="#4c9a3f" d="M6 42Q50 106 94 42 50 80 6 42Z"/>',
    haricot: [[32, 36, -20, '#b5452f'], [66, 48, 25, '#f3ead6'], [40, 72, 10, '#8a2f24']].map(h => '<g transform="translate(' + h[0] + ' ' + h[1] + ') rotate(' + h[2] + ')"><path fill="' + h[3] + '" d="M-22 0C-22-17 22-17 22 0 22 15 8 17 0 9-8 17-22 15-22 0Z"/></g>').join(''),
    poireau: '<g transform="rotate(18 50 50)"><path fill="#3f8f3f" d="M43 46 22 6 38 3 50 34 58 0 74 5 59 46Z"/><path fill="#f6f3de" d="M42 44h17v40H42Z"/><path class="nu" fill="#a5d86a" opacity=".8" d="M43.500 45h14v10h-14Z"/>' + L('#a88a5a', 2.6, 'M45 84v10M50.500 84v12M56 84v10') + '</g>',

    /* --- Outils du jardinier --- */
    arrosoir: '<path fill="#4fa3d8" d="M30 60 8 37l7-7 17 15Z"/><ellipse fill="#3f78c4" cx="10" cy="32" rx="10" ry="5" transform="rotate(-45 10 32)"/>' + L('#3f78c4', 6, 'M70 48q24 0 24 18T70 82') + '<path fill="#5fb4e8" d="M30 40h42v48H30Z"/>' + L('#3f78c4', 6, 'M37 40q14-24 28 0') + reflet('M35 46h6v30h-6Z'),
    soleil: L('#f2a51c', 7, 'M50 6v12M50 82v12M6 50h12M82 50h12M19 19l8 8M73 73l8 8M19 81l8-8M73 27l8-8') + '<circle fill="#ffd447" cx="50" cy="50" r="24"/>' + reflet('M34 46q3-10 12-12-6 6-6 14Z'),
    nuage: '<path fill="#fff" d="M22 74C6 74 4 54 20 50 18 34 40 26 50 38 60 24 86 32 82 50 98 54 96 74 80 74Z"/>',
    sachet: '<path fill="#fdf6e3" d="M22 14h56v76H22Z"/><path fill="#58a845" d="M22 14h56v18H22Z"/><g class="nu" fill="#9a6b3a"><ellipse cx="40" cy="52" rx="5" ry="7" transform="rotate(20 40 52)"/><ellipse cx="58" cy="60" rx="5" ry="7" transform="rotate(-25 58 60)"/><ellipse cx="46" cy="74" rx="5" ry="7" transform="rotate(50 46 74)"/></g>',
    panier: L('#8a5a36', 6, 'M22 48Q50 2 78 48') + '<path fill="#d49a58" d="M10 46h80l-9 42H19Z"/>' + L('#a8733a', 3, 'M15 60h70M18 74h64M34 48l3 38M50 48v38M66 48l-3 38'),
    goutte: '<path fill="#4fb6e8" d="M50 8C67 33 78 48 78 63a28 28 0 0 1-56 0C22 48 33 33 50 8Z"/>' + reflet('M34 62q0-12 10-22-4 12-3 26Z'),
    thermo: '<path fill="#fff" d="M42 12a8 8 0 0 1 16 0v46a18 18 0 1 1-16 0Z"/><path class="nu" fill="#e5392f" d="M46 34h8v28a12 12 0 1 1-8 0Z"/>' + L('#f2a51c', 5, 'M72 22h14M72 38h10M72 54h14'),
    terre: '<path fill="#7a4d2e" d="M6 84Q14 44 40 46 52 26 70 44 92 46 94 84Z"/><g class="nu" fill="#a8733a"><circle cx="34" cy="64" r="4"/><circle cx="58" cy="56" r="4"/><circle cx="70" cy="70" r="4"/><circle cx="46" cy="76" r="3"/></g>' + L('#f2a0a8', 6, 'M22 76q6-8 12-2'),
    air: L('#7cc8f2', 7, 'M10 34h46a12 12 0 1 0-12-12M10 54h66a12 12 0 1 1-12 12M10 74h34a10 10 0 1 1-10 10'),
    lune: '<path fill="#33406e" d="M10 10h80v80H10Z"/><path class="nu" fill="#f2c14e" d="M66 58A24 24 0 1 1 42 28a20 20 0 0 0 24 30Z"/><g class="nu" fill="#fff"><circle cx="70" cy="28" r="2.600"/><circle cx="78" cy="48" r="2"/><circle cx="26" cy="74" r="2"/></g>',
    flocon: L('#6fb4e8', 6, 'M50 8v84M14 29l72 42M14 71l72-42M38 14l12 12 12-12M38 86l12-12 12 12M12 45l16 4-4-16M88 55l-16-4 4 16M24 79l4-16-16 4M76 21l-4 16 16-4'),
    graine: '<ellipse fill="#d9b06a" cx="50" cy="50" rx="18" ry="27" transform="rotate(28 50 50)"/>' + reflet('M40 40q4-10 12-12-6 8-6 18Z'),

    /* --- Les parties d'une plante (étiquettes des paniers) --- */
    pracine: '<path class="nu" fill="#58a845" d="M44 4h12v14H44Z"/>' + L('#a8733a', 8, 'M50 16V62M50 32Q30 40 20 62M50 42Q70 50 80 72M50 62Q38 78 42 94M50 62Q64 78 60 92'),
    ptige: L('#58a845', 11, 'M50 96V6') + '<path fill="#7cc254" d="M50 62C38 60 28 52 26 42 38 42 48 50 50 62ZM50 40C62 38 72 30 74 20 62 20 52 28 50 40Z"/>',
    pfeuille: '<path fill="#58a845" d="M50 94C18 78 12 38 50 6 88 38 82 78 50 94Z"/>' + L('#2f7d3a', 3, 'M50 94V16M50 70 30 54M50 70 70 54M50 48 34 36M50 48 66 36'),
    pfleur: fleur5(50, 50, 24, '#ffd447', '#f08a1c'),
    pfruit: '<circle fill="#e5392f" cx="50" cy="52" r="38"/><circle fill="#f9a48e" cx="50" cy="52" r="29"/><path class="nu" fill="#e5392f" d="M46 26h8v52h-8ZM24 48h52v8H24Z"/><g class="nu" fill="#f6e9a8"><ellipse cx="36" cy="38" rx="3.400" ry="5"/><ellipse cx="64" cy="38" rx="3.400" ry="5"/><ellipse cx="36" cy="66" rx="3.400" ry="5"/><ellipse cx="64" cy="66" rx="3.400" ry="5"/><ellipse cx="30" cy="42" rx="2.600" ry="4"/><ellipse cx="70" cy="62" rx="2.600" ry="4"/></g>',
    pgraine: [[34, 36, 30], [64, 40, -20], [42, 68, 70], [70, 70, 10]].map(g => '<ellipse fill="#d9b06a" cx="' + g[0] + '" cy="' + g[1] + '" rx="10" ry="15" transform="rotate(' + g[2] + ' ' + g[0] + ' ' + g[1] + ')"/>').join(''),

    /* --- Les paniers de tri --- */
    bacterre: '<path class="nu" fill="#bfe6f7" d="M4 4h92v34H4Z"/><path fill="#7a4d2e" d="M4 38h92v58H4Z"/><path class="nu" fill="#6dbb58" d="M4 32h92v10H4Z"/><path fill="#58a845" d="M50 36C42 30 38 20 40 10 48 14 52 24 50 36ZM50 36C58 30 62 20 60 10 52 14 48 24 50 36Z"/><path fill="#5a3a22" d="M38 46Q50 40 62 46 60 70 50 88 40 70 38 46Z"/>',
    bacarbre: arbre('#58a845', '#8ed061', '<g class="nu" fill="#e5392f"><circle cx="34" cy="38" r="5"/><circle cx="56" cy="22" r="5"/><circle cx="68" cy="44" r="5"/></g>'),
    coupe: '<path fill="#7cc8f2" d="M8 40h84Q88 76 60 80v8h14v8H26v-8h14v-8Q12 76 8 40Z"/><circle fill="#e5392f" cx="36" cy="30" r="14"/><circle fill="#d3dc55" cx="62" cy="28" r="15"/><path class="nu" fill="#7cc8f2" d="M10 41h80v8H10Z"/>' + L('#4b2e1e', 3, 'M8 40h84'),
    marmite: L('#4b2e1e', 3, 'M36 22q-6-8 0-14M50 22q-6-8 0-14M64 22q-6-8 0-14') + '<path fill="#8f9aa8" d="M14 36h72v40a12 12 0 0 1-12 12H26a12 12 0 0 1-12-12Z"/><rect fill="#a9b4c2" x="8" y="30" width="84" height="12" rx="5"/>' + L('#4b2e1e', 6, 'M8 54H2M92 54h6') + reflet('M22 46h6v30h-6Z'),
    printemps: arbre('#ffb3d1', '#8ed061', '<g class="nu" fill="#fff"><circle cx="36" cy="34" r="4"/><circle cx="58" cy="22" r="4"/><circle cx="66" cy="42" r="4"/><circle cx="46" cy="44" r="3"/></g>'),
    ete: arbre('#3f9a44', '#6ab44e', '<circle class="nu" fill="#ffd447" cx="86" cy="14" r="10"/>'),
    automne: arbre('#e8843a', '#c9a352', '<g class="nu" fill="#f2b53c"><circle cx="34" cy="36" r="5"/><circle cx="60" cy="24" r="5"/><circle cx="20" cy="86" r="4"/><circle cx="78" cy="88" r="4"/></g>'),
    hiver: arbre('', '#f4f8ff', '<g class="nu" fill="#fff"><circle cx="20" cy="20" r="3"/><circle cx="80" cy="30" r="3"/><circle cx="28" cy="52" r="2.600"/><circle cx="74" cy="60" r="2.600"/><circle cx="50" cy="6" r="2.600"/></g>' + L('#fff', 4, 'M30 21 50 44M70 21 54 40')),
    compost: '<path fill="#5a3a22" d="M18 40h64v50H18Z"/><path fill="#6dbb58" d="M18 40Q26 20 40 30 50 12 62 28 76 20 82 40Z"/><g fill="#c98a4a"><path d="M10 38h14v54H10ZM76 38h14v54H76ZM22 50h56v10H22ZM22 68h56v10H22Z"/></g>',
    poubelle: '<path fill="#8f9aa8" d="M22 30h56l-6 62H28Z"/><rect fill="#a9b4c2" x="14" y="20" width="72" height="12" rx="5"/><rect fill="#a9b4c2" x="40" y="10" width="20" height="10" rx="4"/>' + L('#5f6b7a', 4, 'M38 44l3 36M50 44v36M62 44l-3 36'),
    bacami: '<path fill="#58a845" d="M50 96C16 80 8 38 50 4 92 38 84 80 50 96Z"/><path fill="#ff7a8a" d="M50 74C34 62 28 50 34 40 40 32 48 36 50 42 52 36 60 32 66 40 72 50 66 62 50 74Z"/>',
    bacgourmand: '<path fill="#58a845" d="M50 96C16 80 8 38 50 4 92 38 84 80 50 96Z"/><g fill="#fdf6e3"><circle cx="38" cy="40" r="9"/><circle cx="62" cy="58" r="11"/><circle cx="40" cy="70" r="6"/></g><path fill="#fdf6e3" d="M84 30a12 12 0 0 1-14-10q8-4 14 10Z"/>',

    /* --- Compost --- */
    epluchures: L('#4b2e1e', 15, 'M14 66Q28 30 46 56T86 36') + L('#f58a2c', 9, 'M14 66Q28 30 46 56T86 36') + L('#4b2e1e', 13, 'M24 88Q44 66 62 82T90 72') + L('#d9a865', 7, 'M24 88Q44 66 62 82T90 72'),
    feuilles: '<path fill="#d2762c" d="M12 60C10 34 30 16 56 14 58 40 40 60 12 60Z"/>' + L('#8a4a1c', 3, 'M14 58 50 22') + '<path fill="#e8a53a" d="M40 88C40 66 58 50 84 50 84 74 66 90 40 88Z"/>' + L('#a8641c', 3, 'M42 86 78 56'),
    cafe: '<path fill="#f6f0dc" d="M10 22H90L64 90H36Z"/><path fill="#5a3a22" d="M22 34H78L68 60Q50 70 32 60Z"/><g class="nu" fill="#3a2414"><circle cx="40" cy="44" r="3"/><circle cx="56" cy="50" r="3"/><circle cx="64" cy="42" r="2.400"/></g>',
    coquille: '<path fill="#fbf3e2" d="M18 52 30 40 38 54 49 38 60 54 70 40 82 52C82 78 67 92 50 92 33 92 18 78 18 52Z"/><path fill="#fbf3e2" d="M30 30 40 20 48 30 58 16 66 30 72 26Q68 6 50 6 34 8 30 30Z"/>',
    herbe: '<path fill="#6dbb58" d="M8 88Q12 54 32 58 40 32 58 48 76 38 82 62 96 66 92 88Z"/>' + L('#3f8a34', 3, 'M28 74l5-12M46 68l2-14M64 72l7-12M38 82l4-8M76 80l4-8'),
    plastique: '<rect fill="#3f78c4" x="40" y="4" width="20" height="9" rx="2"/><path fill="#a9daf5" d="M42 13h16v8l11 14v52a6 6 0 0 1-6 6H37a6 6 0 0 1-6-6V35l11-14Z"/><path fill="#fff" d="M31 50h38v18H31Z"/>' + reflet('M36 38h5v10h-5Z'),
    verre: '<rect fill="#b0b8c0" x="27" y="8" width="46" height="14" rx="4"/><rect fill="#d8f0ea" x="24" y="22" width="52" height="72" rx="11"/>' + reflet('M32 32h7v48h-7Z'),
    conserve: '<path fill="#c0c8d0" d="M22 18h56v68Q50 98 22 86Z"/><path fill="#e5392f" d="M22 36h56v32Q50 80 22 68Z"/><ellipse fill="#dfe5ea" cx="50" cy="18" rx="28" ry="9"/>',

    /* --- Petites bêtes --- */
    ver: L('#4b2e1e', 20, 'M14 70Q30 26 50 58T86 38') + L('#f2a0a8', 14, 'M14 70Q30 26 50 58T86 38') + L('#e07a88', 14, 'M44 51q4 6 10 7') + yeux(82, 36, 89, 40, 2.2),
    coccinelle: '<path fill="#2b2320" d="M28 36Q50 6 72 36Z"/><circle fill="#e5392f" cx="50" cy="58" r="32"/>' + L('#2b2320', 3, 'M50 26V90M40 16l-6-9M60 16l6-9') + '<g class="nu" fill="#2b2320"><circle cx="34" cy="50" r="6"/><circle cx="66" cy="50" r="6"/><circle cx="36" cy="72" r="5"/><circle cx="64" cy="72" r="5"/></g><g class="nu" fill="#fff"><circle cx="42" cy="26" r="3"/><circle cx="58" cy="26" r="3"/></g>',
    abeille: AILES + '<path fill="#2b2320" d="M84 56l11 4-11 5Z"/><ellipse fill="#f7c531" cx="52" cy="60" rx="34" ry="23"/><path class="nu" fill="#2b2320" d="M46 38.500h9v43h-9ZM64 41h9v38h-9Z"/><circle class="nu" fill="#2b2320" cx="29" cy="55" r="4"/>' + L('#2b2320', 2.600, 'M26 66q5 5 10 1M26 42l-8-10M34 40l-2-12') + '<g class="pollen nu" fill="#ffb300"><circle cx="40" cy="82" r="5"/><circle cx="56" cy="85" r="5"/><circle cx="70" cy="80" r="4"/></g>',
    herisson: '<path fill="#7a5540" d="M12 78 6 64 16 62 10 48 22 50 20 36 32 42 34 26 44 38 52 22 58 38 70 28 70 44 82 40 78 56Q86 66 80 78Z"/><path fill="#e9c9a0" d="M54 78Q56 54 74 56 86 60 96 71 92 79 80 79Z"/><circle class="nu" fill="#2b2320" cx="77" cy="65" r="3"/><circle fill="#2b2320" cx="95" cy="71" r="3.400"/>' + L('#4b2e1e', 5, 'M30 80v8M62 80v8'),
    puceron: L('#4b2e1e', 3, 'M30 50 14 42M30 62 12 64M32 74 16 86M70 50 86 42M70 62 88 64M68 74 84 86M44 20 36 6M56 20 64 6') + '<ellipse fill="#a5d86a" cx="50" cy="60" rx="24" ry="30"/><circle fill="#a5d86a" cx="50" cy="28" r="13"/>' + yeux(45, 26, 55, 26, 2.6),
    limace: L('#4b2e1e', 3.400, 'M78 34 72 14M86 36l6-16') + '<path fill="#c98a4a" d="M6 82Q8 58 38 56 60 54 70 40 76 28 86 34 94 42 86 54 82 82 60 84Z"/><g class="nu" fill="#2b2320"><circle cx="72" cy="13" r="3.400"/><circle cx="93" cy="19" r="3.400"/></g>' + L('#a8733a', 3, 'M22 70q8-4 16 0M46 68q6-4 12 0'),
    chenille: L('#4b2e1e', 3, 'M80 36l-2-14M88 38l6-12') + [16, 31, 46, 61].map((x, i) => '<circle fill="' + (i % 2 ? '#7cc254' : '#a5d86a') + '" cx="' + x + '" cy="' + (64 - (i % 2) * 6) + '" r="13"/>').join('') + '<circle fill="#7cc254" cx="80" cy="52" r="16"/>' + yeux(76, 49, 86, 49, 2.600) + L('#4b2e1e', 2.600, 'M76 58q5 4 10 0'),

    /* --- Le rouge-gorge qui explique --- */
    oiseau: L('#6b4326', 3.600, 'M42 84v10M58 84v10') + '<path fill="#6f5238" d="M74 44Q94 58 80 80 70 66 74 44Z"/><ellipse fill="#8f6c4a" cx="48" cy="54" rx="31" ry="31"/><path fill="#f0803c" d="M26 50Q30 28 50 30 68 32 68 52 64 72 46 72 28 70 26 50Z"/><path fill="#f6ecd8" d="M30 70Q48 90 66 70 48 78 30 70Z"/>' + yeux(38, 44, 56, 44, 3.600) + '<path fill="#f2c14e" d="M42 51h10l-5 9Z"/>'
  };

  const i = (id, cls) => '<svg class="dessin' + (cls ? ' ' + cls : '') + '" viewBox="0 0 100 100" aria-hidden="true"><g class="trait">' + (I[id] || '') + '</g></svg>';

  /* L'abeille qui vole : les ailes sont un dessin à part, posé sous le corps, pour battre sans redessiner l'abeille. */
  const abeille = () => '<svg class="dessin ailes-b" viewBox="0 0 100 100" aria-hidden="true"><g class="trait">' + AILES + '</g></svg><svg class="dessin corps-b" viewBox="0 0 100 100" aria-hidden="true"><g class="trait">' + I.abeille.slice(AILES.length) + '</g></svg>';

  /* ---------- Les plantes qui poussent : le stade (0 à 5) est porté par data-stade, le CSS fait grandir ---------- */
  const feuilleG = (y, t) => 'M60 ' + y + 'C' + (60 - t * .5) + ' ' + (y + 2) + ' ' + (60 - t) + ' ' + (y - 8) + ' ' + (60 - t - 4) + ' ' + (y - 20) + ' ' + (60 - t * .5) + ' ' + (y - 24) + ' ' + 58 + ' ' + (y - 14) + ' 60 ' + y + 'Z';
  const feuilleD = (y, t) => 'M60 ' + y + 'C' + (60 + t * .5) + ' ' + (y + 2) + ' ' + (60 + t) + ' ' + (y - 8) + ' ' + (60 + t + 4) + ' ' + (y - 20) + ' ' + (60 + t * .5) + ' ' + (y - 24) + ' ' + 62 + ' ' + (y - 14) + ' 60 ' + y + 'Z';
  const tom = (x, y, r) => '<g><circle fill="#e5392f" cx="' + x + '" cy="' + y + '" r="' + r + '"/><path class="nu" fill="#4c9a3f" d="M' + (x - 5) + ' ' + (y - r + 1) + 'h10l-5 6Z"/></g>';
  const fraisette = (x, y) => '<g><path fill="#e5392f" d="M' + x + ' ' + (y + 16) + 'C' + (x - 12) + ' ' + (y + 8) + ' ' + (x - 12) + ' ' + (y - 6) + ' ' + x + ' ' + (y - 6) + ' ' + (x + 12) + ' ' + (y - 6) + ' ' + (x + 12) + ' ' + (y + 8) + ' ' + x + ' ' + (y + 16) + 'Z"/><path class="nu" fill="#4c9a3f" d="M' + (x - 7) + ' ' + (y - 7) + 'h14l-7 6Z"/></g>';
  const trefle = (x, y, s) => '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><ellipse fill="#4c9a3f" cx="-15" cy="2" rx="15" ry="12"/><ellipse fill="#4c9a3f" cx="15" cy="2" rx="15" ry="12"/><ellipse fill="#5fb04a" cx="0" cy="-13" rx="14" ry="15"/></g>';
  const HAUTS = {
    radis: () => '<path fill="#4c9a3f" d="M60 140C40 132 26 108 34 84 52 92 62 116 60 140ZM60 140C80 132 94 108 86 84 68 92 58 116 60 140Z"/><path fill="#6dbb58" d="M60 140C50 122 50 92 60 70 70 92 70 122 60 140Z"/>',
    carotte: () => [[-34, 0], [34, 0], [-18, 1], [18, 1], [0, 1]].map(a => '<path fill="' + (a[1] ? '#6dbb58' : '#4c9a3f') + '" transform="rotate(' + a[0] + ' 60 140)" d="M60 140C52 118 53 88 60 66 67 88 68 118 60 140Z"/>').join('') + L('#2f7d3a', 2, 'M60 136V82'),
    salade: () => '<path fill="#6db44e" d="M60 142C30 142 8 128 12 106 22 96 36 100 42 108 40 92 50 84 60 86 70 84 80 92 78 108 84 100 98 96 108 106 112 128 90 142 60 142Z"/><path fill="#a5d86a" d="M60 140C40 140 30 126 36 114 44 108 52 112 54 118 54 106 66 106 66 118 68 112 76 108 84 114 90 126 80 140 60 140Z"/><path fill="#d2f09a" d="M60 138C50 138 46 128 52 122 56 120 64 120 68 122 74 128 70 138 60 138Z"/>',
    tomate: () => L('#4c9a3f', 6, 'M60 140V34') + L('#4c9a3f', 4, 'M60 104 38 96M60 80 84 70M60 58 44 48M60 122 80 116') +
      '<g fill="#4c9a3f"><path d="' + feuilleG(126, 34) + '"/><path d="' + feuilleD(104, 34) + '"/><path d="' + feuilleG(84, 30) + '"/><path d="' + feuilleD(62, 28) + '"/><path d="' + feuilleG(46, 20) + '"/></g><path fill="#6dbb58" d="M60 38C52 30 54 16 60 8 66 16 68 30 60 38Z"/>' +
      '<g class="fleurs">' + fleur5(36, 92, 6, '#ffd447') + fleur5(86, 66, 6, '#ffd447') + fleur5(42, 44, 6, '#ffd447') + fleur5(82, 112, 6, '#ffd447') + '</g>' +
      '<g class="fruits">' + tom(34, 98, 11) + tom(88, 72, 11) + tom(40, 50, 10) + tom(84, 118, 11) + '</g>',
    fraisier: () => L('#4c9a3f', 3.400, 'M60 140Q40 120 28 108M60 140Q66 114 60 96M60 140Q82 124 94 110M60 140Q44 132 30 134M60 140Q78 132 92 134') + trefle(26, 104, .9) + trefle(94, 106, .9) + trefle(60, 92, 1) +
      '<g class="fleurs">' + fleur5(30, 132, 6.500, '#fff', '#ffd447') + fleur5(92, 132, 6.500, '#fff', '#ffd447') + fleur5(60, 120, 6.500, '#fff', '#ffd447') + '</g>' +
      '<g class="fruits">' + fraisette(30, 130) + fraisette(92, 130) + fraisette(60, 122) + '</g>',
    citrouille: () => L('#4c9a3f', 5, 'M60 140Q40 132 24 136M60 140Q64 120 52 104M60 140Q84 134 100 122') +
      '<path fill="#4c9a3f" d="M52 108C34 112 22 100 24 84 34 86 38 80 42 72 50 76 60 74 64 84 70 96 64 106 52 108Z"/><path fill="#5fb04a" d="M24 138C8 136 4 122 10 112 18 116 24 112 30 108 36 116 42 120 40 130 38 136 32 140 24 138Z"/>' +
      '<g class="fleurs">' + fleur5(100, 120, 8, '#ffc21c', '#f08a1c') + '</g>' +
      '<g class="fruits"><g><ellipse fill="#ee861c" cx="80" cy="120" rx="12" ry="18"/><ellipse fill="#ee861c" cx="106" cy="120" rx="12" ry="18"/><ellipse fill="#f79a2c" cx="93" cy="120" rx="15" ry="21"/><path fill="#5c8a3a" d="M90 100q0-7-4-9l8-2q3 6 3 11Z"/></g></g>',
    tournesol: () => L('#4c9a3f', 7, 'M60 140V44') + '<g fill="#4c9a3f"><path d="' + feuilleG(120, 36) + '"/><path d="' + feuilleD(100, 36) + '"/><path d="' + feuilleG(78, 30) + '"/></g>' +
      '<g class="fleurs garde"><g>' + [0, 30, 60, 90, 120, 150, 180, 210, 240, 270, 300, 330].map(a => '<ellipse fill="#ffc21c" cx="60" cy="14" rx="7" ry="14" transform="rotate(' + a + ' 60 38)"/>').join('') + '<circle fill="#7a4d2e" cx="60" cy="38" r="15"/></g></g>' +
      '<g class="fruits"><g class="nu" fill="#3a2414"><circle cx="54" cy="34" r="2.200"/><circle cx="64" cy="33" r="2.200"/><circle cx="59" cy="41" r="2.200"/><circle cx="67" cy="42" r="2.200"/><circle cx="52" cy="43" r="2.200"/></g></g>'
  };
  const BULBES = {
    radis: '<path class="bulbe" fill="#e8436a" d="M60 140C82 140 86 164 72 174Q64 180 60 198 56 180 48 174C34 164 38 140 60 140Z"/>',
    carotte: '<path class="bulbe" fill="#f58a2c" d="M44 142Q60 134 76 142 72 182 60 214 48 182 44 142Z"/>'
  };
  function plante(type, stade, cls) {
    return '<svg class="dessin plante ' + type + (cls ? ' ' + cls : '') + '" data-stade="' + (stade || 0) + '" viewBox="0 0 120 220" aria-hidden="true"><g class="trait">' +
      '<path class="nu sol" d="M0 140H120V220H0Z"/><path class="nu sol2" d="M0 140H120V148H0Z"/>' +
      '<ellipse class="trou nu" cx="60" cy="143" rx="17" ry="5.500"/>' +
      '<g class="racines">' + L('#e9d8b8', 2.600, 'M60 144V178M60 152Q46 160 42 174M60 156Q74 164 80 178M60 168Q52 178 54 192') + '</g>' +
      (BULBES[type] || '') +
      '<ellipse class="graine" fill="#e8c98a" cx="60" cy="160" rx="6" ry="8.500" transform="rotate(24 60 160)"/>' +
      '<g class="germe">' + L('#f6ecd0', 3, 'M60 164Q57 176 62 186') + L('#6dbb58', 4.600, 'M60 158Q58 142 60 128') + '<path fill="#8fd05a" d="M60 130C48 128 40 120 42 112 52 112 60 120 60 130ZM60 130C72 128 80 120 78 112 68 112 60 120 60 130Z"/></g>' +
      '<g class="haut">' + HAUTS[type]() + '</g></g></svg>';
  }

  /* ---------- Les expériences : une graine sur du coton, une plante en pot ---------- */
  function bocal() {
    return '<svg class="dessin bocal" viewBox="0 0 120 150" aria-hidden="true"><g class="trait">' +
      '<path fill="#dff3f7" fill-opacity=".55" d="M12 64V128a12 12 0 0 0 12 12H96a12 12 0 0 0 12-12V64"/>' +
      '<path class="coton" fill="#fff" d="M17 134C12 118 26 106 37 112 43 100 59 100 63 110 71 100 88 103 89 113 102 108 110 122 103 134Z"/>' +
      '<g class="mouille nu" fill="#4fb6e8"><path d="M30 122q4 6 0 9-4-3 0-9ZM88 120q4 6 0 9-4-3 0-9ZM50 126q3 5 0 7-3-2 0-7ZM72 126q3 5 0 7-3-2 0-7Z"/></g>' +
      '<g class="pousse-g">' + L('#f6ecd0', 4, 'M60 106Q54 118 60 130', 'rad') + '<path class="libre tige-g" fill="none" stroke-width="5" stroke-linecap="round" d="M62 102Q50 80 60 58"/><path class="fl" d="M60 60C46 60 36 50 36 40 48 38 60 48 60 60ZM60 60C74 60 84 50 84 40 72 38 60 48 60 60Z"/></g>' +
      '<ellipse fill="#b5452f" cx="60" cy="104" rx="12" ry="8" transform="rotate(-12 60 104)"/></g></svg>';
  }
  function pot() {
    return '<svg class="dessin pot" viewBox="0 0 120 200" aria-hidden="true"><g class="trait">' +
      '<path class="soucoupe" fill="#4fb6e8" d="M10 184h100l-6 12H16Z"/>' +
      '<path fill="#c96a3c" d="M28 144H92L84 192H36Z"/><rect fill="#dd7f4c" x="21" y="134" width="78" height="15" rx="5"/>' +
      '<ellipse class="terre-p" fill="#5a3a22" cx="60" cy="136" rx="34" ry="5"/><path class="coton-p" fill="#fff" d="M26 138C24 128 34 124 40 128 44 120 56 120 60 126 66 120 78 122 80 128 88 124 96 130 94 138Z"/><ellipse class="flaque nu" fill="#4fb6e8" cx="60" cy="136" rx="30" ry="3.600"/>' +
      '<g class="plantule"><path class="libre tige-p" fill="none" stroke-width="6" stroke-linecap="round" d="M60 136V46"/>' +
      '<path class="fl g" style="transform-origin:60px 112px" d="M60 112C44 112 28 100 26 84 44 82 58 96 60 112Z"/><path class="fl d" style="transform-origin:60px 100px" d="M60 100C76 100 92 88 94 72 76 70 62 84 60 100Z"/>' +
      '<path class="fl g" style="transform-origin:60px 80px" d="M60 80C46 78 34 66 34 52 48 52 60 66 60 80Z"/><path class="fl d" style="transform-origin:60px 68px" d="M60 68C74 66 86 54 86 40 72 40 60 54 60 68Z"/>' +
      '<path class="fl" d="M60 50C51 40 53 26 60 16 67 26 69 40 60 50Z"/></g></g></svg>';
  }

  /* ---------- La planche du plant de tomate (mission « Les parties de la plante ») ---------- */
  function planche() {
    const zone = (id, nom, dessin, touche, ax, ay, lx, ly) => {
      const w = 22 + nom.length * 11.5;
      return '<g class="zone" data-partie="' + id + '" role="button" tabindex="0" aria-label="Une partie de la plante">' + dessin + touche +
        '<g class="etiq">' + L('#4b2e1e', 2.600, 'M' + ax + ' ' + ay + 'L' + lx + ' ' + ly) + '<circle class="nu" fill="#4b2e1e" cx="' + ax + '" cy="' + ay + '" r="4.500"/><rect fill="#fff8e6" x="' + (lx - w / 2) + '" y="' + (ly - 17) + '" width="' + w + '" height="34" rx="12"/><text class="nu" x="' + lx + '" y="' + (ly + 7) + '" text-anchor="middle">' + nom + '</text></g></g>';
    };
    const feuille = (x, y, rot, s) => '<g transform="translate(' + x + ' ' + y + ') rotate(' + rot + ') scale(' + s + ')"><path fill="#4c9a3f" d="M0 0C-14-22-12-70 0-104 12-70 14-22 0 0Z"/>' + L('#2f7d3a', 2.600, 'M0-6V-92M0-34-8-46M0-34 8-46M0-60-7-70M0-60 7-70') + '</g>';
    return '<svg class="dessin planche-svg" viewBox="0 0 600 420" role="img" aria-label="Un plant de tomate avec ses racines, et une tomate coupée en deux"><g class="trait">' +
      '<path class="nu" fill="#7a4d2e" d="M0 292H380V420H0Z"/><path class="nu" fill="#6dbb58" d="M0 284H380V296H0Z"/>' +
      zone('racine', 'les racines', L('#e9d8b8', 6, 'M190 292V366M190 304Q150 318 128 356M190 312Q232 326 252 362M190 336Q168 364 174 400M190 336Q214 366 206 398M158 326Q132 330 108 322M222 334Q252 336 276 328'), '<path class="touche" d="M96 300H288V410H96Z"/>', 216, 352, 306, 394) +
      zone('tige', 'la tige', L('#4c9a3f', 12, 'M190 290V52') + L('#4c9a3f', 6, 'M190 232 248 238M190 100 238 72'), L('#000', 34, 'M190 286V56', 'touche'), 190, 262, 92, 262) +
      zone('feuille', 'une feuille', feuille(190, 236, -72, 1.2) + feuille(190, 180, 68, 1.25) + feuille(190, 130, -66, 1.05) + feuille(190, 56, 0, .5), '', 124, 104, 92, 56) +
      zone('fleur', 'la fleur', fleur5(248, 62, 15, '#ffd447', '#f08a1c'), '<circle class="touche" cx="248" cy="62" r="34"/>', 262, 52, 322, 34) +
      zone('fruit', 'le fruit', '<circle fill="#e5392f" cx="262" cy="262" r="26"/><path class="nu" fill="#4c9a3f" d="M250 240h24l-12 12Z"/>' + reflet('M244 256q3-10 11-12-6 6-6 14Z'), '<circle class="touche" cx="262" cy="262" r="36"/>', 274, 280, 318, 322) +
      '<circle fill="#fff8e6" cx="478" cy="204" r="112"/><text class="nu titre-p" x="478" y="128" text-anchor="middle">Tomate coupée</text>' +
      '<circle fill="#e5392f" cx="478" cy="222" r="70"/><circle fill="#f9a48e" cx="478" cy="222" r="56"/><path class="nu" fill="#e5392f" d="M471 170h14v104h-14ZM426 215h104v14H426Z"/>' +
      zone('graine', 'les graines', '<g fill="#f6e9a8">' + [[452, 196, 20], [504, 196, -20], [452, 248, -20], [504, 248, 20], [440, 206, 50], [516, 206, -50], [440, 238, -50], [516, 238, 50]].map(g => '<ellipse cx="' + g[0] + '" cy="' + g[1] + '" rx="5.500" ry="8.500" transform="rotate(' + g[2] + ' ' + g[0] + ' ' + g[1] + ')"/>').join('') + '</g>', '<circle class="touche" cx="478" cy="222" r="62"/>', 506, 250, 500, 348) +
      '</g></svg>';
  }

  /* ---------- Les grands décors des tableaux : fraisier, courgette, tomates ---------- */
  const lobe = (x, y, s, r, c) => '<g transform="translate(' + x + ' ' + y + ') rotate(' + r + ') scale(' + s + ')"><path fill="' + c + '" d="M0 62Q-30 76-50 54-78 44-70 12-84-22-52-36-44-70-10-58 0-70 10-58 44-70 52-36 84-22 70 12 78 44 50 54 30 76 0 62Z"/>' + L('#2f7d3a', 3, 'M0 60V-44M0 20-44-12M0 20 44-12M0 40-36 36M0 40 36 36') + '</g>';
  function decor(type, fleurs) {
    const X = p => p.x * 8, Y = p => p.y * 5;
    let s = '<svg class="dessin fond" viewBox="0 0 800 500" preserveAspectRatio="none" aria-hidden="true"><g class="trait"><path class="nu" fill="#7a4d2e" d="M0 430Q400 392 800 430V500H0Z"/><path class="nu" fill="#8f5c38" d="M0 430Q400 392 800 430V442Q400 406 0 442Z"/>';
    if (type === 'fraisier') {
      s += fleurs.map(p => L('#4c9a3f', 6, 'M400 430Q' + ((X(p) + 400) / 2) + ' ' + (Y(p) + 60) + ' ' + X(p) + ' ' + (Y(p) + 20))).join('');
      s += [[150, 330, 2.4], [300, 250, 2.2], [420, 330, 2.6], [560, 230, 2.2], [650, 340, 2.4], [240, 390, 1.8], [540, 390, 1.9], [90, 400, 1.6], [720, 410, 1.6]].map(f => L('#4c9a3f', 6, 'M400 432L' + f[0] + ' ' + f[1]) + trefle(f[0], f[1], f[2])).join('');
    } else if (type === 'courgette') {
      s += L('#4c9a3f', 16, 'M60 424Q400 380 740 424');
      s += [[120, 250, 1.5, -12, '#4c9a3f'], [330, 170, 1.4, 8, '#5fb04a'], [520, 330, 1.5, -6, '#4c9a3f'], [700, 200, 1.4, 14, '#5fb04a'], [240, 370, 1.1, 10, '#5fb04a'], [620, 390, .9, -10, '#4c9a3f']].map(f => L('#4c9a3f', 8, 'M' + f[0] + ' 416V' + (f[1] + 60)) + lobe(f[0], f[1], f[2], f[3], f[4])).join('');
      s += fleurs.map(p => p.g === 'm' ? L('#6dbb58', 5, 'M' + X(p) + ' 412V' + (Y(p) + 30)) : L('#4c9a3f', 9, 'M' + X(p) + ' 414V' + (Y(p) + 90))).join('');
    } else {
      [130, 400, 670].forEach((x, k) => {
        s += '<path fill="#c98a4a" d="M' + (x - 7) + ' 20h14V436h-14Z"/>' + L('#4c9a3f', 10, 'M' + (x + 16) + ' 432Q' + (x - 30) + ' 330 ' + (x + 18) + ' 240T' + (x + 6) + ' 44');
        [[-70, 380, -60], [76, 330, 62], [-74, 260, -64], [78, 190, 60], [-66, 120, -58], [60, 70, 50]].forEach((f, n) => { s += '<g transform="translate(' + (x + 6) + ' ' + (f[1] + (k % 2) * 14) + ') rotate(' + f[2] + ') scale(' + (1.1 - n * .05) + ')"><path fill="' + (n % 2 ? '#5fb04a' : '#4c9a3f') + '" d="M0 0C-16-24-14-64 0-96 14-64 16-24 0 0Z"/>' + L('#2f7d3a', 2.600, 'M0-6V-84') + '</g>'; });
      });
    }
    return s + '</g></svg>';
  }

  /* Les fleurs à butiner et les tomates à cueillir : un dessin qui change d'état par classe CSS. */
  function fleurFraise() {
    return '<svg class="dessin" viewBox="0 0 100 100" aria-hidden="true"><g class="trait"><g class="en-fleur">' + fleur5(50, 50, 22, '#fff', '#ffd447') + '</g><g class="en-fruit"><path fill="#e5392f" d="M50 95C29 82 17 58 26 42 34 30 66 30 74 42 83 58 71 82 50 95Z"/><path fill="#4c9a3f" d="M50 40 32 27 41 40 24 41 41 47 50 42 59 47 76 41 59 40 68 27Z"/><g class="nu" fill="#ffe27a"><ellipse cx="38" cy="58" rx="2" ry="2.800"/><ellipse cx="52" cy="56" rx="2" ry="2.800"/><ellipse cx="64" cy="60" rx="2" ry="2.800"/><ellipse cx="44" cy="70" rx="2" ry="2.800"/><ellipse cx="58" cy="72" rx="2" ry="2.800"/></g></g></g></svg>';
  }
  function fleurCourgette(g) {
    const petales = '<g class="petales"><path fill="#ffc21c" d="M50 52 40 20 50 4 60 20ZM50 52 20 36 6 44 22 60ZM50 52 80 36 94 44 78 60ZM50 52 26 74 30 90 46 78ZM50 52 74 74 70 90 54 78Z"/>';
    return '<svg class="dessin" viewBox="0 0 100 160" aria-hidden="true"><g class="trait">' +
      (g === 'f' ? '<g class="mini"><rect fill="#3f8f3f" x="36" y="66" width="28" height="84" rx="14"/>' + L('#7cc254', 3, 'M44 80v56M56 80v56') + '</g>' : L('#6dbb58', 6, 'M50 62V156')) +
      petales + (g === 'f' ? '<circle fill="#f6e27a" cx="50" cy="52" r="11"/><g class="nu" fill="#c9a52c"><circle cx="46" cy="49" r="3"/><circle cx="54" cy="49" r="3"/><circle cx="50" cy="56" r="3"/></g>' : '<circle fill="#f08a1c" cx="50" cy="52" r="8"/><g class="nu grains" fill="#ffb300"><circle cx="41" cy="44" r="3"/><circle cx="59" cy="44" r="3"/><circle cx="50" cy="38" r="3"/><circle cx="42" cy="60" r="3"/><circle cx="58" cy="60" r="3"/></g>') + '</g></g></svg>';
  }
  function tomateB() {
    return '<svg class="dessin" viewBox="0 0 100 100" aria-hidden="true"><g class="trait"><circle class="peau" cx="50" cy="58" r="33"/><path fill="#4c9a3f" d="M50 31 43 18 46 30 30 26 42 34 32 42 46 37 50 46 54 37 68 42 58 34 70 26 54 30 57 18Z"/>' + reflet('M26 54q4-15 17-18-10 8-11 21Z') + '</g></svg>';
  }

  return { i: i, abeille: abeille, plante: plante, bocal: bocal, pot: pot, planche: planche, decor: decor, fleurFraise: fleurFraise, fleurCourgette: fleurCourgette, tomateB: tomateB, existe: id => !!I[id] };
})();
