/* Les détectives de la forêt : tous les dessins, en SVG écrit à la main.
 * Animaux : cadre 120 x 100. Objets et indices : 100 x 100. Abris et cachettes : 160 x 120. Empreintes : 100 x 100, le haut = l'avant. */
(function () {
  'use strict';
  var oeil = function (x, y, r) { r = r || 3; return '<circle cx="' + x + '" cy="' + y + '" r="' + r + '" fill="#2a211d"/><circle cx="' + (x + r * .35) + '" cy="' + (y - r * .35) + '" r="' + (r * .36) + '" fill="#fff"/>'; };
  var joue = function (x, y) { return '<ellipse cx="' + x + '" cy="' + y + '" rx="4.5" ry="3" fill="#f58f7c" opacity=".55"/>'; };

  var A = {};
  A.herisson =
    '<path d="M12 80Q6 52 28 36l1-10 8 7 4-11 7 9 6-11 6 10 8-9 4 10 9-7 2 11 8-4-1 11Q98 54 94 68L90 82Z" fill="#7b5a43"/>' +
    '<path d="M30 46l4-7 3 8M46 40l4-8 3 9M62 40l5-7 2 9M40 58l4-7 3 8M56 54l4-7 3 8M24 62l4-7 3 8M34 72l4-7 3 8M50 68l4-7 3 8" stroke="#5c4130" stroke-width="2.4" fill="none" stroke-linecap="round" stroke-linejoin="round"/>' +
    '<path d="M66 56Q88 46 110 68 104 82 86 84L60 84Q58 66 66 56Z" fill="#edd5ad"/>' +
    '<circle cx="72" cy="55" r="6.5" fill="#d8b488"/><circle cx="72" cy="55" r="3.2" fill="#c4956a"/>' +
    '<ellipse cx="38" cy="86" rx="9" ry="5" fill="#d8b488"/><ellipse cx="76" cy="87" rx="9" ry="5" fill="#d8b488"/>' +
    '<circle cx="110" cy="68" r="4.2" fill="#2a211d"/>' + oeil(91, 62, 3.2) + joue(88, 72) +
    '<path d="M100 76q-5 4-10 1" stroke="#a9795a" stroke-width="1.8" fill="none" stroke-linecap="round"/>';

  A.ecureuil =
    '<path d="M40 88Q6 84 10 48 14 14 44 16 60 18 56 36 48 28 40 36 30 50 48 72Z" fill="#dc7b3c"/>' +
    '<path d="M20 50q2-20 20-24" stroke="#f0a060" stroke-width="5" fill="none" stroke-linecap="round" opacity=".7"/>' +
    '<ellipse cx="60" cy="68" rx="20" ry="24" fill="#c8632d"/><ellipse cx="67" cy="72" rx="10" ry="17" fill="#f8e6c9"/>' +
    '<path d="M61 28 58 6 70 22ZM76 24 84 4 88 24Z" fill="#b25220"/>' +
    '<circle cx="74" cy="38" r="16.5" fill="#c8632d"/><ellipse cx="85" cy="45" rx="9.5" ry="7.5" fill="#f8e6c9"/>' +
    '<circle cx="93" cy="42" r="2.8" fill="#3a2a22"/>' + oeil(78, 35, 3.4) + joue(74, 46) +
    '<path d="M68 58Q84 55 87 63 81 69 69 67Z" fill="#b25220"/><ellipse cx="68" cy="92" rx="15" ry="5.5" fill="#b25220"/>';

  A.renard =
    '<path d="M76 88Q114 88 110 56 106 40 92 44 100 60 74 72Z" fill="#e2702e"/><path d="M110 56Q106 40 92 44q7 6 8 15Z" fill="#fff7ea"/>' +
    '<path d="M38 93Q34 58 60 54 86 58 82 93Z" fill="#e2702e"/><path d="M49 93Q47 68 60 62 73 68 71 93Z" fill="#fff7ea"/>' +
    '<ellipse cx="49" cy="92" rx="8" ry="4.5" fill="#3b2a25"/><ellipse cx="71" cy="92" rx="8" ry="4.5" fill="#3b2a25"/>' +
    '<path d="M35 32 30 3 55 20ZM85 32 90 3 65 20Z" fill="#e2702e"/><path d="M38 25 35 10 48 19ZM82 25 85 10 72 19Z" fill="#3b2a25"/>' +
    '<path d="M29 35Q29 16 60 16 91 16 91 35 91 50 60 68 29 50 29 35Z" fill="#e2702e"/>' +
    '<path d="M29 37Q45 40 56 55L60 68Q33 55 29 37ZM91 37Q75 40 64 55L60 68Q87 55 91 37Z" fill="#fff7ea"/>' +
    '<ellipse cx="60" cy="63" rx="5.5" ry="4.2" fill="#2a211d"/>' + oeil(47, 38, 3.4) + oeil(73, 38, 3.4);

  A.blaireau =
    '<path d="M24 93Q18 54 60 50 102 54 96 93Z" fill="#8d9197"/><path d="M40 93Q40 74 60 72 80 74 80 93Z" fill="#3a3a40"/>' +
    '<ellipse cx="38" cy="92" rx="10" ry="5" fill="#2e2e33"/><ellipse cx="82" cy="92" rx="10" ry="5" fill="#2e2e33"/>' +
    '<circle cx="37" cy="25" r="7.5" fill="#2e2e33"/><circle cx="83" cy="25" r="7.5" fill="#2e2e33"/><path d="M31 22a7 7 0 0 1 11-3M89 22a7 7 0 0 0-11-3" stroke="#fff" stroke-width="2.6" fill="none" stroke-linecap="round"/>' +
    '<path d="M33 44Q33 20 60 20 87 20 87 44 87 58 60 74 33 58 33 44Z" fill="#fff"/>' +
    '<path d="M44 21Q37 38 45 56 54 52 56 42 55 28 51 20ZM76 21Q83 38 75 56 66 52 64 42 65 28 69 20Z" fill="#2e2e33"/>' +
    '<ellipse cx="60" cy="69" rx="6" ry="4.5" fill="#2a211d"/><circle cx="48" cy="41" r="3" fill="#fff"/><circle cx="48.6" cy="41.4" r="1.9" fill="#1b1b1f"/><circle cx="72" cy="41" r="3" fill="#fff"/><circle cx="71.4" cy="41.4" r="1.9" fill="#1b1b1f"/>';

  A.lapin =
    '<ellipse cx="49" cy="21" rx="7.5" ry="20" fill="#a98d74" transform="rotate(-9 49 21)"/><ellipse cx="49" cy="22" rx="3.6" ry="14" fill="#efc1b8" transform="rotate(-9 49 22)"/>' +
    '<ellipse cx="71" cy="21" rx="7.5" ry="20" fill="#a98d74" transform="rotate(9 71 21)"/><ellipse cx="71" cy="22" rx="3.6" ry="14" fill="#efc1b8" transform="rotate(9 71 22)"/>' +
    '<circle cx="88" cy="83" r="7" fill="#fff"/><path d="M33 93Q29 60 60 58 91 60 87 93Z" fill="#a98d74"/><ellipse cx="60" cy="80" rx="13" ry="13" fill="#f4e7d6"/>' +
    '<ellipse cx="60" cy="49" rx="21" ry="17.5" fill="#a98d74"/><ellipse cx="60" cy="56" rx="11" ry="7.5" fill="#f4e7d6"/>' +
    '<path d="M57 51h6l-3 4Z" fill="#d9837a"/><path d="M60 55v4" stroke="#8a6a58" stroke-width="1.6"/>' + oeil(50, 45, 3.3) + oeil(70, 45, 3.3) + joue(44, 53) + joue(76, 53) +
    '<ellipse cx="46" cy="92" rx="10" ry="5" fill="#f4e7d6"/><ellipse cx="74" cy="92" rx="10" ry="5" fill="#f4e7d6"/>';

  A.chouette =
    '<rect x="12" y="85" width="96" height="8" rx="4" fill="#7a5540"/>' +
    '<ellipse cx="60" cy="58" rx="27" ry="31" fill="#8a6244"/><ellipse cx="60" cy="66" rx="17" ry="20" fill="#ead6b4"/>' +
    '<path d="M52 58v6M60 54v6M68 58v6M56 70v6M64 70v6M60 80v4" stroke="#8a6244" stroke-width="2.6" stroke-linecap="round"/>' +
    '<path d="M33 48Q26 70 40 86 43 66 41 50ZM87 48Q94 70 80 86 77 66 79 50Z" fill="#6c4a32"/>' +
    '<ellipse cx="60" cy="33" rx="27" ry="23" fill="#8a6244"/><circle cx="48" cy="35" r="13" fill="#f2e2c4"/><circle cx="72" cy="35" r="13" fill="#f2e2c4"/>' +
    '<circle cx="48" cy="35" r="6.5" fill="#2a211d"/><circle cx="50.4" cy="32.6" r="2.3" fill="#fff"/><circle cx="72" cy="35" r="6.5" fill="#2a211d"/><circle cx="74.4" cy="32.6" r="2.3" fill="#fff"/>' +
    '<path d="M56 41h8l-4 9Z" fill="#e8b84a"/><path d="M50 85v6M54 85v6M66 85v6M70 85v6" stroke="#e8b84a" stroke-width="2.6" stroke-linecap="round"/>';

  A.ours =
    '<path d="M26 93Q20 50 60 46 100 50 94 93Z" fill="#8a5a3a"/><ellipse cx="60" cy="75" rx="19" ry="16" fill="#a9754d"/>' +
    '<circle cx="37" cy="16" r="10" fill="#8a5a3a"/><circle cx="37" cy="16" r="5" fill="#a9754d"/><circle cx="83" cy="16" r="10" fill="#8a5a3a"/><circle cx="83" cy="16" r="5" fill="#a9754d"/>' +
    '<circle cx="60" cy="35" r="26" fill="#8a5a3a"/><ellipse cx="60" cy="44" rx="13" ry="10" fill="#dcb88e"/>' +
    '<ellipse cx="60" cy="40" rx="5.5" ry="4" fill="#2a211d"/><path d="M60 44v4m-5 1q5 4 10 0" stroke="#2a211d" stroke-width="1.8" fill="none" stroke-linecap="round"/>' + oeil(49, 31, 3) + oeil(71, 31, 3) +
    '<ellipse cx="32" cy="70" rx="8" ry="13" fill="#7a4d30" transform="rotate(14 32 70)"/><ellipse cx="88" cy="70" rx="8" ry="13" fill="#7a4d30" transform="rotate(-14 88 70)"/>' +
    '<ellipse cx="42" cy="91" rx="11" ry="6" fill="#6f452b"/><ellipse cx="78" cy="91" rx="11" ry="6" fill="#6f452b"/>';

  A.chevreuil =
    '<path d="M36 62 34 93h5.5L46 64ZM50 64 50 93h5.5L58 64ZM72 64 70 93h5.5L80 64ZM84 60 86 93h5.5L92 60Z" fill="#8a5a3a"/>' +
    '<ellipse cx="60" cy="55" rx="31" ry="14.5" fill="#bd7740"/><ellipse cx="58" cy="64" rx="22" ry="5" fill="#e6c193"/><ellipse cx="31" cy="53" rx="7" ry="9.5" fill="#fff4e0"/>' +
    '<path d="M74 52 85 24 99 28 92 60Z" fill="#bd7740"/><path d="M90 18V6M90 11l5-4M95 19V8M95 13l4-3" stroke="#6b4a2e" stroke-width="2.4" stroke-linecap="round" fill="none"/>' +
    '<ellipse cx="84" cy="15" rx="4.5" ry="9.5" fill="#bd7740" transform="rotate(-32 84 15)"/><ellipse cx="84" cy="15" rx="2.2" ry="6.5" fill="#e6c193" transform="rotate(-32 84 15)"/>' +
    '<ellipse cx="97" cy="26" rx="12.5" ry="8.5" fill="#bd7740" transform="rotate(16 97 26)"/><circle cx="108.5" cy="30" r="3.2" fill="#2a211d"/><path d="M100 33q5 2 8-1" stroke="#fff4e0" stroke-width="2.4" fill="none" stroke-linecap="round"/>' + oeil(98, 23, 2.8);

  A.cerf =
    '<path d="M34 68 32 94h6L44 70ZM48 70 48 94h6L57 70ZM72 70 70 94h6L80 70ZM84 66 86 94h6L92 66Z" fill="#6f4a30"/>' +
    '<ellipse cx="58" cy="62" rx="33" ry="16" fill="#9c6b44"/><ellipse cx="28" cy="60" rx="6.5" ry="9" fill="#f1dfc0"/>' +
    '<path d="M70 58 82 32 100 38 92 70Z" fill="#7d5235"/>' +
    '<path d="M91 32Q84 18 88 4M87 22 78 15M87 13 81 6M88 8 95 3M97 32Q100 20 110 10M100 24 108 24M104 17 112 16" stroke="#d2b286" stroke-width="3" stroke-linecap="round" fill="none"/>' +
    '<ellipse cx="84" cy="30" rx="4" ry="8.5" fill="#9c6b44" transform="rotate(-50 84 30)"/>' +
    '<ellipse cx="98" cy="38" rx="12.5" ry="8.5" fill="#9c6b44" transform="rotate(18 98 38)"/><circle cx="109" cy="43" r="3.2" fill="#2a211d"/>' + oeil(99, 35, 2.8);

  A.sanglier =
    '<path d="M28 70 26 93h7l3-21ZM44 72 44 93h7l1-21ZM70 72 70 93h7l2-22ZM84 68 86 93h7l-2-25Z" fill="#33271f"/>' +
    '<path d="M26 38l4-8 4 7 5-9 4 8 6-9 4 8 6-8 4 8 6-6 3 8" fill="#33271f"/>' +
    '<path d="M12 62Q12 36 46 33 78 29 94 45L107 57Q110 64 102 68L86 72Q60 82 30 78 12 76 12 62Z" fill="#4d3d34"/>' +
    '<path d="M12 60q-6-2-7-8" stroke="#4d3d34" stroke-width="3" fill="none" stroke-linecap="round"/>' +
    '<path d="M68 36 71 20 82 35Z" fill="#33271f"/><ellipse cx="105" cy="61" rx="5.5" ry="7.5" fill="#8a6c5d"/><circle cx="105" cy="58.5" r="1.3" fill="#33271f"/><circle cx="105" cy="63.5" r="1.3" fill="#33271f"/>' +
    '<path d="M90 68Q91 58 96 59 94 63 95 70Z" fill="#fff"/>' + oeil(86, 48, 2.8);

  A.mesange =
    '<path d="M32 60 5 71 10 58 30 51Z" fill="#4a7fc0"/><ellipse cx="55" cy="57" rx="26" ry="20" fill="#f5d640"/>' +
    '<path d="M29 51Q46 35 70 46 61 67 33 63Z" fill="#4a7fc0"/><path d="M38 52q12-5 24-2" stroke="#fff" stroke-width="3" fill="none" stroke-linecap="round"/>' +
    '<circle cx="78" cy="39" r="16.5" fill="#fff"/><path d="M62.5 34Q66 20 80 21 92 23 94 33 78 27 62.5 34Z" fill="#3f78c4"/>' +
    '<path d="M62 39h33" stroke="#22324f" stroke-width="3.2" stroke-linecap="round"/><path d="M70 52q10 6 20-5" stroke="#22324f" stroke-width="3.2" fill="none" stroke-linecap="round"/>' +
    '<path d="M94 36l11 4-11 4Z" fill="#3a3a3a"/>' + oeil(82, 38.5, 2.8) + '<path d="M50 75v13m-4 0h8M62 74v14m-4 0h8" stroke="#55606e" stroke-width="2.4" stroke-linecap="round" fill="none"/>';

  A.pic =
    '<rect x="86" y="0" width="30" height="100" fill="#7a5540"/><path d="M94 10v16M104 30v20M96 60v18M108 76v14" stroke="#5f4030" stroke-width="3" stroke-linecap="round"/>' +
    '<path d="M50 72 42 98 58 96 62 76Z" fill="#222"/><ellipse cx="60" cy="53" rx="18" ry="28" fill="#f6f1e8" transform="rotate(12 60 53)"/>' +
    '<ellipse cx="63" cy="77" rx="8" ry="7" fill="#d83a2e"/><path d="M45 32Q34 56 48 82 61 70 58 38Z" fill="#222"/><ellipse cx="47" cy="47" rx="4.2" ry="10" fill="#fff" transform="rotate(-6 47 47)"/>' +
    '<circle cx="46" cy="64" r="1.8" fill="#fff"/><circle cx="51" cy="68" r="1.8" fill="#fff"/><circle cx="47" cy="72" r="1.8" fill="#fff"/>' +
    '<circle cx="68" cy="25" r="13.5" fill="#fff"/><path d="M55.5 21Q59 9 71 10 80 12 81.5 20 68 15 55.5 21Z" fill="#222"/><ellipse cx="56" cy="26" rx="4.2" ry="6.5" fill="#d83a2e"/>' +
    '<path d="M79 29Q70 31 64 40" stroke="#222" stroke-width="3" fill="none" stroke-linecap="round"/><path d="M80 21l14 4-14 4.5Z" fill="#59595f"/>' + oeil(72, 22.5, 2.6) +
    '<path d="M70 62l16-2M70 68l16 3" stroke="#59595f" stroke-width="2.6" stroke-linecap="round"/>';

  A.coucou =
    '<rect x="20" y="78" width="96" height="7" rx="3.5" fill="#7a5540"/><path d="M36 58 3 80 10 87 42 68Z" fill="#59636c"/>' +
    '<ellipse cx="60" cy="56" rx="29" ry="16" fill="#8b97a2" transform="rotate(-12 60 56)"/><ellipse cx="66" cy="63" rx="21" ry="9.5" fill="#fbf7ee" transform="rotate(-14 66 63)"/>' +
    '<path d="M50 62l3 8M57 61l3 9M64 59l3 9M71 57l3 8M78 54l3 7" stroke="#4d565f" stroke-width="2.2" stroke-linecap="round"/>' +
    '<path d="M34 54Q54 38 78 48 64 62 38 62Z" fill="#6b7680"/><circle cx="86" cy="39" r="12.5" fill="#8b97a2"/>' +
    '<path d="M97 35l12 6-12 3.5Z" fill="#3a3a3a"/><circle cx="89" cy="37" r="4.2" fill="#f2c94a"/><circle cx="89" cy="37" r="2.4" fill="#2a211d"/>' +
    '<path d="M62 72v7M70 70v9" stroke="#f2c94a" stroke-width="3" stroke-linecap="round"/>';

  A.hirondelle =
    '<path d="M34 52 2 36 20 54 2 72Z" fill="#1f2f5c"/><path d="M54 50Q44 16 20 6 40 30 42 54ZM58 56Q54 84 34 96 44 72 44 56Z" fill="#26397a"/>' +
    '<ellipse cx="62" cy="53" rx="31" ry="11.5" fill="#1f2f5c"/><ellipse cx="62" cy="58.5" rx="24" ry="6" fill="#fff7ea"/>' +
    '<circle cx="90" cy="49" r="11" fill="#1f2f5c"/><ellipse cx="91" cy="55" rx="7.5" ry="5" fill="#b8402e"/><path d="M100 46l9 3-9 3Z" fill="#2a211d"/>' + oeil(93, 46, 2.6);

  A.chauvesouris =
    '<path d="M60 44Q40 18 6 26 13 40 9 58 22 50 30 64 40 54 50 68L60 62ZM60 44Q80 18 114 26 107 40 111 58 98 50 90 64 80 54 70 68L60 62Z" fill="#6b4a3a"/>' +
    '<path d="M58 46 30 34M56 50 26 52M62 46 90 34M64 50 94 52" stroke="#573a2c" stroke-width="1.8" stroke-linecap="round"/>' +
    '<ellipse cx="60" cy="60" rx="12" ry="18" fill="#8e654a"/><path d="M50 32 45 8 59 26ZM70 32 75 8 61 26Z" fill="#8e654a"/><path d="M51 27 48 15 55 24ZM69 27 72 15 65 24Z" fill="#e2a79a"/>' +
    '<circle cx="60" cy="38" r="12.5" fill="#8e654a"/><ellipse cx="60" cy="43" rx="3" ry="2.2" fill="#2a211d"/>' + oeil(55, 36, 2.6) + oeil(65, 36, 2.6) +
    '<path d="M54 78v6M66 78v6" stroke="#573a2c" stroke-width="2.4" stroke-linecap="round"/>';

  A.loir =
    '<path d="M32 74Q0 78 5 46 9 28 24 34 14 50 38 60Z" fill="#85878f"/><ellipse cx="56" cy="66" rx="28" ry="20" fill="#9c9ea6"/><path d="M34 78Q56 92 82 76 60 82 34 78Z" fill="#fff"/>' +
    '<circle cx="73" cy="36" r="8.5" fill="#9c9ea6"/><circle cx="73" cy="36" r="4.8" fill="#eab9b1"/><ellipse cx="85" cy="52" rx="19" ry="15.5" fill="#9c9ea6"/><path d="M76 62Q90 70 103 58 92 62 76 62Z" fill="#fff"/>' +
    '<circle cx="89" cy="48" r="7" fill="#55565c"/><circle cx="89" cy="48" r="4.8" fill="#16161a"/><circle cx="90.8" cy="46.2" r="1.7" fill="#fff"/>' +
    '<circle cx="104" cy="55" r="2.8" fill="#d9837a"/><path d="M100 58l12 3M100 55l13-2" stroke="#6c6d74" stroke-width="1.2" stroke-linecap="round"/>' +
    '<ellipse cx="46" cy="87" rx="9" ry="4.5" fill="#eab9b1"/><ellipse cx="72" cy="87" rx="9" ry="4.5" fill="#eab9b1"/>';

  A.mulot =
    '<path d="M28 78Q4 86 6 62" stroke="#c99a84" stroke-width="3" fill="none" stroke-linecap="round"/><ellipse cx="54" cy="68" rx="28" ry="19" fill="#b07a4a"/><path d="M32 80Q54 92 80 78 58 84 32 80Z" fill="#fbf1e2"/>' +
    '<circle cx="70" cy="40" r="11" fill="#b07a4a"/><circle cx="70" cy="40" r="6.5" fill="#eab9b1"/><path d="M66 56Q76 38 100 56 108 62 104 66 92 72 74 70Z" fill="#b07a4a"/>' +
    '<circle cx="106" cy="63" r="2.8" fill="#d9837a"/>' + oeil(90, 54, 3.2) + '<path d="M100 66l12 4M101 62l13-1" stroke="#7a5433" stroke-width="1.2" stroke-linecap="round"/>' +
    '<ellipse cx="44" cy="87" rx="8" ry="4" fill="#eab9b1"/><ellipse cx="70" cy="87" rx="8" ry="4" fill="#eab9b1"/>';

  A.grenouille =
    '<path d="M18 92Q14 62 42 58 54 72 42 84l18 3v5Z" fill="#7d6c34"/><path d="M24 80Q28 46 70 40 100 40 102 60 100 74 72 80 50 88 24 80Z" fill="#a39049"/>' +
    '<path d="M40 78Q70 84 100 64 98 76 72 82 52 88 40 78Z" fill="#e9dfae"/><path d="M68 74 72 92 86 93 62 93Z" fill="#8e7c3d"/>' +
    '<circle cx="80" cy="38" r="11" fill="#a39049"/><circle cx="81" cy="37" r="7" fill="#f2d25a"/><ellipse cx="81" cy="37" rx="4.4" ry="2.8" fill="#16161a"/>' +
    '<path d="M60 52Q72 44 86 51 74 60 60 52Z" fill="#5d4f28"/><path d="M84 62q10 2 17-4" stroke="#5d4f28" stroke-width="2" fill="none" stroke-linecap="round"/>' +
    '<circle cx="44" cy="62" r="3" fill="#7d6c34"/><circle cx="54" cy="54" r="2.4" fill="#7d6c34"/><circle cx="36" cy="72" r="2.2" fill="#7d6c34"/>';

  /* --- Petites choses à manger, objets, indices (100 x 100) --- */
  var O = {};
  O.chenille = '<circle cx="18" cy="66" r="11" fill="#7fbf4a"/><circle cx="34" cy="58" r="12" fill="#93cf58"/><circle cx="50" cy="52" r="12" fill="#7fbf4a"/><circle cx="66" cy="58" r="12" fill="#93cf58"/><circle cx="82" cy="52" r="14" fill="#7fbf4a"/>' +
    '<path d="M78 40l-4-10M88 40l4-10" stroke="#3f6a26" stroke-width="2.4" stroke-linecap="round"/>' + oeil(86, 50, 2.8) + '<path d="M80 58q4 3 8 0" stroke="#3f6a26" stroke-width="1.8" fill="none" stroke-linecap="round"/>' +
    '<path d="M18 77v6M34 70v8M50 64v8M66 70v8" stroke="#3f6a26" stroke-width="2.6" stroke-linecap="round"/>';
  O.herbe = '<path d="M50 92Q46 50 30 22 54 44 56 92ZM54 92Q58 40 76 14 70 50 62 92ZM44 92Q36 66 14 52 40 58 50 92ZM60 92Q68 66 88 56 72 70 66 92ZM48 92Q48 60 46 34 56 60 56 92Z" fill="#5fae45"/><path d="M52 92Q56 50 70 26" stroke="#8ccf66" stroke-width="3" fill="none" stroke-linecap="round"/><ellipse cx="52" cy="92" rx="30" ry="5" fill="#4b9338"/>';
  O.noisette = '<path d="M22 44Q14 26 30 22 36 8 50 18 64 8 70 22 86 26 78 44Z" fill="#7fb24e"/><path d="M24 42Q50 30 76 42 82 70 50 92 18 70 24 42Z" fill="#b8793f"/><path d="M34 50q-4 16 8 28" stroke="#d9a366" stroke-width="5" fill="none" stroke-linecap="round"/><path d="M24 44Q50 34 76 44" stroke="#8f5a2a" stroke-width="3" fill="none"/>';
  O.gland = '<path d="M50 8v12" stroke="#6b4a2e" stroke-width="5" stroke-linecap="round"/><path d="M26 46Q28 92 50 94 72 92 74 46Z" fill="#c9983e"/><path d="M36 54q0 22 8 30" stroke="#e6c06e" stroke-width="5" fill="none" stroke-linecap="round"/><path d="M20 46Q20 18 50 18 80 18 80 46 50 54 20 46Z" fill="#7d5a3a"/><path d="M30 28l34 18M44 22l30 18M26 40l22 10M64 24 34 46M76 34 52 50M48 22 24 36" stroke="#5f4229" stroke-width="2"/>';
  O.ver = '<path d="M14 70Q22 40 40 56T66 52 84 30" stroke="#e79a94" stroke-width="13" fill="none" stroke-linecap="round"/><path d="M50.500 62.3Q55 64 59 61.800" stroke="#f7c7bd" stroke-width="13" stroke-linecap="butt"/><path d="M20 62q6-10 12-8" stroke="#f5bdb6" stroke-width="3" fill="none" stroke-linecap="round"/><circle cx="85" cy="30" r="1.8" fill="#7a3c38"/>';
  O.champignon = '<path d="M40 54Q38 80 34 90 50 96 66 90 62 80 60 54Z" fill="#fbf3e0"/><path d="M10 56Q12 16 50 14 88 16 90 56 50 66 10 56Z" fill="#d9412f"/><circle cx="34" cy="34" r="6" fill="#fff"/><circle cx="58" cy="28" r="5" fill="#fff"/><circle cx="72" cy="46" r="5.5" fill="#fff"/><circle cx="48" cy="48" r="4" fill="#fff"/><circle cx="22" cy="50" r="3.5" fill="#fff"/>';
  O.ronce = '<path d="M14 92Q40 70 52 50T88 12" stroke="#7a5a3a" stroke-width="4" fill="none" stroke-linecap="round"/><path d="M30 78l-6-5M44 62l7 4M62 38l-6-5" stroke="#7a5a3a" stroke-width="2.6" stroke-linecap="round"/>' +
    '<path d="M52 50Q30 46 22 26 46 24 52 50ZM52 50Q64 68 88 64 78 44 52 50ZM70 30Q64 12 78 4 90 16 70 30Z" fill="#4f9a48"/><path d="M52 50 30 32M52 50 78 60M70 30 78 12" stroke="#2f6e32" stroke-width="1.8" stroke-linecap="round"/>';
  O.feuilleChene = '<path d="M50 96V70" stroke="#6b4a2e" stroke-width="4" stroke-linecap="round"/><path d="M50 78Q30 80 30 68 16 66 22 52 10 44 22 34 16 20 32 20 34 6 50 6 66 6 68 20 84 20 78 34 90 44 78 52 84 66 70 68 70 80 50 78Z" fill="#5fae45"/><path d="M50 76V14M50 60 34 50M50 60 66 50M50 42 36 32M50 42 64 32" stroke="#3f8a34" stroke-width="2.2" stroke-linecap="round" fill="none"/>';
  /* indices */
  O.boisCerf = '<ellipse cx="50" cy="88" rx="40" ry="7" fill="#000" opacity=".12"/><path d="M14 84Q30 62 50 56T86 22M34 66 22 44M52 55 46 30M68 44 70 20M86 22 94 12M86 22 74 10" stroke="#e3cfa6" stroke-width="7.5" fill="none" stroke-linecap="round" stroke-linejoin="round"/><path d="M14 84Q30 62 50 56T86 22" stroke="#c7ae7f" stroke-width="2" fill="none" stroke-linecap="round" opacity=".7"/><circle cx="14" cy="84" r="7" fill="#b89a68"/>';
  O.pousse = '<path d="M50 96V30" stroke="#7a5a3a" stroke-width="5" stroke-linecap="round"/><path d="M50 74 28 56M50 60 72 44M50 46 34 30" stroke="#7a5a3a" stroke-width="4" stroke-linecap="round"/>' +
    '<path d="M28 56l-6-2 3-5ZM72 44l6-3-2 6ZM34 30l-5-4 5-2ZM50 30l-3-6 6 1Z" fill="#f3e3bd"/><path d="M40 66Q30 70 26 80 38 80 44 70ZM60 54Q70 56 76 66 64 68 58 60Z" fill="#6fb552"/><ellipse cx="50" cy="96" rx="26" ry="4" fill="#4b9338"/>';
  O.cone = '<path d="M50 14v70" stroke="#a9794d" stroke-width="9" stroke-linecap="round"/><path d="M44 30l-7-4M56 38l8-4M44 48l-8-3M56 56l8-3M44 66l-7-2" stroke="#a9794d" stroke-width="3.4" stroke-linecap="round"/>' +
    '<path d="M40 86Q36 74 50 70 64 74 60 86 50 96 40 86Z" fill="#8a5a36"/><path d="M42 80q8-6 16 0M44 88q6-4 12 0" stroke="#6b4226" stroke-width="2" fill="none"/><path d="M46 14l-5-7M50 13V5M54 14l5-7" stroke="#a9794d" stroke-width="2.6" stroke-linecap="round"/>' +
    '<path d="M16 90l8-3 2 5ZM74 84l9-1-2 6ZM24 70l7 2-4 5Z" fill="#8a5a36"/>';
  O.coquilles = '<path d="M10 62Q10 34 34 34 54 36 52 62 32 76 10 62Z" fill="#b8793f"/><path d="M16 60Q16 42 33 42 46 44 45 60 32 68 16 60Z" fill="#5f3d20"/>' +
    '<path d="M52 70Q56 44 78 48 96 54 90 76 70 88 52 70Z" fill="#b8793f"/><path d="M58 70Q62 52 77 55 89 60 85 74 71 81 58 70Z" fill="#5f3d20"/><path d="M40 84l6-3 1 6ZM30 22l5 3-5 3Z" fill="#b8793f"/>';
  O.nidBoule = '<path d="M50 100V70M50 84 20 60M50 80 84 58" stroke="#7a5540" stroke-width="8" stroke-linecap="round"/><circle cx="50" cy="46" r="32" fill="#8a6a48"/>' +
    '<path d="M24 40q26-22 52 0M22 54q28 20 56 0M34 22q-10 26 6 52M64 20q14 26-2 54M30 30l40 34M70 30 32 66" stroke="#6b4e33" stroke-width="3" fill="none" stroke-linecap="round"/>' +
    '<path d="M22 34Q12 26 20 18 30 22 22 34ZM78 62Q90 62 88 74 76 74 78 62ZM56 14Q60 4 70 8 68 18 56 14Z" fill="#c9983e"/><ellipse cx="54" cy="48" rx="8" ry="9" fill="#3d2a1c"/>';

  /* --- Abris (160 x 120) --- */
  var B = {};
  B.mare = '<ellipse cx="80" cy="84" rx="74" ry="30" fill="#6fb552"/><ellipse cx="80" cy="82" rx="62" ry="23" fill="#5bb4d8"/><path d="M40 78q14-6 28 0M88 92q14-6 28 0" stroke="#bfe6f5" stroke-width="3" fill="none" stroke-linecap="round"/>' +
    '<ellipse cx="104" cy="76" rx="14" ry="6" fill="#4f9a48"/><path d="M104 76l10-5" stroke="#5bb4d8" stroke-width="3"/><circle cx="100" cy="72" r="4" fill="#f7b6c9"/>' +
    '<path d="M24 82V30M32 84V20M18 84V44" stroke="#4b9338" stroke-width="3.4" stroke-linecap="round"/><rect x="21" y="26" width="6" height="18" rx="3" fill="#7a5540"/><rect x="29" y="16" width="6" height="20" rx="3" fill="#7a5540"/>' +
    '<path d="M136 86Q138 60 150 48M140 86Q140 66 132 54" stroke="#4b9338" stroke-width="3.4" fill="none" stroke-linecap="round"/>';
  B.terrier = '<path d="M4 108Q18 40 80 34 142 40 156 108Z" fill="#6fb552"/><path d="M26 108Q36 58 80 54 124 58 134 108Z" fill="#a9794d"/><path d="M48 108Q50 68 80 66 110 68 112 108Z" fill="#2e2019"/>' +
    '<path d="M40 74l6 4M118 78l-7 3M60 60l3 6" stroke="#8a5f3a" stroke-width="3" stroke-linecap="round"/><path d="M30 50q4-12 0-20 10 6 6 20ZM124 46q0-12-6-18 12 2 12 18Z" fill="#4b9338"/>' +
    '<circle cx="18" cy="100" r="6" fill="#b9b3a8"/><circle cx="140" cy="102" r="5" fill="#b9b3a8"/>';
  B.trouArbre = '<path d="M46 120Q52 60 44 0H116Q108 60 114 120Z" fill="#7a5540"/><path d="M60 10v24M100 16v30M56 84v24M104 78v30M78 96v18" stroke="#5f4030" stroke-width="4" stroke-linecap="round"/>' +
    '<ellipse cx="80" cy="58" rx="19" ry="23" fill="#9a7052"/><ellipse cx="80" cy="60" rx="14" ry="18" fill="#2e2019"/>' +
    '<path d="M112 30Q134 26 152 12" stroke="#7a5540" stroke-width="7" fill="none" stroke-linecap="round"/><path d="M136 20Q138 4 154 4 152 20 136 20ZM126 26Q118 12 128 2 138 12 126 26Z" fill="#5fae45"/>' +
    '<path d="M46 26Q26 22 10 30" stroke="#7a5540" stroke-width="6" fill="none" stroke-linecap="round"/><path d="M22 28Q12 14 0 18 6 32 22 28Z" fill="#5fae45"/>';
  B.tasFeuilles = '<path d="M8 110Q30 40 80 34 130 40 152 110Z" fill="#c9762e"/>' +
    '<g transform="translate(30 78) rotate(-30)"><path d="M0 0Q14-16 30 0 14 14 0 0Z" fill="#e8a23a"/></g><g transform="translate(60 52) rotate(20)"><path d="M0 0Q14-16 30 0 14 14 0 0Z" fill="#d9552e"/></g>' +
    '<g transform="translate(84 74) rotate(-12)"><path d="M0 0Q14-16 30 0 14 14 0 0Z" fill="#f2c14e"/></g><g transform="translate(106 92) rotate(28)"><path d="M0 0Q14-16 30 0 14 14 0 0Z" fill="#e8a23a"/></g>' +
    '<g transform="translate(44 100) rotate(8)"><path d="M0 0Q14-16 30 0 14 14 0 0Z" fill="#d9552e"/></g><g transform="translate(92 48) rotate(50)"><path d="M0 0Q12-13 26 0 12 12 0 0Z" fill="#a8562a"/></g>' +
    '<g transform="translate(18 104) rotate(-8)"><path d="M0 0Q12-13 26 0 12 12 0 0Z" fill="#f2c14e"/></g><g transform="translate(118 108) rotate(-20)"><path d="M0 0Q12-13 26 0 12 12 0 0Z" fill="#d9552e"/></g>' +
    '<path d="M56 96Q60 76 80 74 100 76 104 96 80 104 56 96Z" fill="#3d2a1c"/><path d="M20 112l34-10M110 104l30 6" stroke="#6b4a2e" stroke-width="3.4" stroke-linecap="round"/>';
  B.nid = '<path d="M0 96Q50 84 80 96T160 84" stroke="#7a5540" stroke-width="10" fill="none" stroke-linecap="round"/><path d="M124 88Q134 60 150 50" stroke="#7a5540" stroke-width="6" fill="none" stroke-linecap="round"/><path d="M140 60Q138 42 154 38 156 56 140 60Z" fill="#5fae45"/>' +
    '<ellipse cx="68" cy="66" rx="13" ry="16" fill="#cfe9ee"/><ellipse cx="88" cy="66" rx="13" ry="16" fill="#dff2f5"/><ellipse cx="78" cy="62" rx="12" ry="15" fill="#bfe0e8"/>' +
    '<path d="M30 66Q34 104 80 104 126 104 130 66 80 84 30 66Z" fill="#a9794d"/><path d="M34 74q46 20 92 0M40 88q40 14 80 0M30 68l16 30M130 68l-16 30M60 80l-8 22M100 80l8 22" stroke="#7d5a3a" stroke-width="3" fill="none" stroke-linecap="round"/>' +
    '<path d="M26 64l-10-6M134 64l12-4" stroke="#a9794d" stroke-width="3" stroke-linecap="round"/>';

  /* --- Cachettes (160 x 120) : les couleurs suivent la saison (classes c-f1, c-f2, c-f3) --- */
  var C = {};
  C.buisson = '<circle cx="42" cy="82" r="38" class="c-f2"/><circle cx="118" cy="84" r="36" class="c-f2"/><circle cx="80" cy="60" r="46" class="c-f1"/><circle cx="54" cy="94" r="26" class="c-f3"/><circle cx="108" cy="96" r="24" class="c-f3"/>' +
    '<g class="c-baies"><circle cx="60" cy="50" r="5"/><circle cx="96" cy="44" r="5"/><circle cx="112" cy="74" r="5"/><circle cx="40" cy="76" r="5"/><circle cx="80" cy="78" r="5"/></g>' +
    '<path class="c-neige" d="M38 36Q56 10 80 12 106 12 122 38 100 26 80 30 58 28 38 36Z"/>';
  C.souche = '<path d="M30 120Q42 70 36 34H124Q118 70 130 120Z" fill="#8a6244"/><path d="M30 120Q20 112 6 114M130 120Q142 110 156 114" stroke="#8a6244" stroke-width="10" stroke-linecap="round" fill="none"/>' +
    '<ellipse cx="80" cy="34" rx="44" ry="14" fill="#d9b88a"/><ellipse cx="80" cy="34" rx="30" ry="9" fill="none" stroke="#b8905e" stroke-width="2.4"/><ellipse cx="80" cy="34" rx="15" ry="4.5" fill="none" stroke="#b8905e" stroke-width="2.4"/>' +
    '<path d="M52 60v30M106 56v40M78 76v30" stroke="#6c4a32" stroke-width="4" stroke-linecap="round"/><path d="M36 100Q30 84 38 74 46 84 36 100Z" class="c-mousse"/><ellipse class="c-neige" cx="80" cy="30" rx="44" ry="13"/>';
  C.fougere = '<g class="c-f1"><path d="M80 120Q70 60 30 20 46 70 68 120ZM80 120Q90 54 132 16 116 70 92 120ZM80 120Q50 90 6 78 40 100 66 120ZM80 120Q112 88 156 80 120 100 94 120ZM80 120Q78 60 80 4 88 60 88 120Z"/></g>' +
    '<g class="c-f3"><path d="M80 120Q60 80 18 50 48 86 72 120ZM82 120Q104 78 146 48 114 86 90 120Z"/></g><path class="c-neige" d="M30 20q8 2 12 14ZM132 16q-8 2-12 14ZM80 4q5 6 3 16Z"/>';
  C.rocher = '<path d="M14 120Q8 70 44 46 78 28 112 50 150 74 146 120Z" fill="#a7a59c"/><path d="M92 120Q88 86 112 78 140 84 146 120Z" fill="#8e8c84"/><path d="M40 62q16-12 34-10" stroke="#c8c6bd" stroke-width="6" fill="none" stroke-linecap="round"/>' +
    '<path d="M22 108Q30 84 50 88 64 100 54 120H18Z" class="c-mousse"/><path class="c-neige" d="M38 50Q78 22 118 54 84 42 38 50Z"/>';
  C.tronc = '<rect x="10" y="56" width="126" height="56" rx="26" fill="#8a6244"/><ellipse cx="132" cy="84" rx="20" ry="28" fill="#d9b88a"/><ellipse cx="132" cy="84" rx="11" ry="17" fill="#3d2a1c"/>' +
    '<path d="M30 70h40M50 96h46M24 86h18" stroke="#6c4a32" stroke-width="4" stroke-linecap="round"/><path d="M40 56Q46 30 60 28" stroke="#8a6244" stroke-width="8" fill="none" stroke-linecap="round"/>' +
    '<path d="M58 30Q62 14 76 16 74 30 58 30Z" class="c-f1"/><path d="M20 60Q50 46 96 58 60 62 20 60Z" class="c-mousse"/><path class="c-neige" d="M18 62Q60 40 122 58 70 56 18 62Z"/>';

  /* --- Empreintes (100 x 100), remplies avec la couleur courante. Le haut du cadre est l'avant de l'animal. --- */
  var P = {};
  // Chevreuil : deux pinces fines et pointues, environ 4,5 cm.
  P.chevreuil = '<path d="M47 8C37 26 30 54 33 80 35 92 47 92 47 80ZM53 8C63 26 70 54 67 80 65 92 53 92 53 80Z"/>';
  // Cerf : même dessin en plus large et plus arrondi, environ 8 cm.
  P.cerf = '<path d="M46 8C30 24 22 52 26 78 29 94 46 94 46 78ZM54 8C70 24 78 52 74 78 71 94 54 94 54 78Z"/>';
  // Sanglier : deux pinces larges, et derrière les deux gardes, plus écartées que les pinces.
  P.sanglier = '<path d="M46 6C32 20 25 42 29 62 32 74 46 74 46 62ZM54 6C68 20 75 42 71 62 68 74 54 74 54 62Z"/><ellipse cx="19" cy="84" rx="6" ry="10" transform="rotate(-28 19 84)"/><ellipse cx="81" cy="84" rx="6" ry="10" transform="rotate(28 81 84)"/>';
  // Renard : ovale étroit, quatre doigts et leurs griffes, petit coussinet triangulaire.
  P.renard = '<ellipse cx="41" cy="28" rx="7.5" ry="12"/><ellipse cx="59" cy="28" rx="7.5" ry="12"/><ellipse cx="27" cy="50" rx="7" ry="11.5" transform="rotate(-14 27 50)"/><ellipse cx="73" cy="50" rx="7" ry="11.5" transform="rotate(14 73 50)"/>' +
    '<path d="M50 56Q64 62 66 78 58 86 50 82 42 86 34 78 36 62 50 56Z"/><path d="M39 12l2-8 2 8ZM57 12l2-8 2 8ZM21 34l-1-8 4 7ZM79 34l1-8-4 7Z"/>';
  // Blaireau : coussinet large, cinq doigts presque alignés, longues griffes loin devant.
  P.blaireau = '<path d="M16 66Q18 50 50 48 82 50 84 66 82 84 50 86 18 84 16 66Z"/><ellipse cx="17" cy="42" rx="6.5" ry="8" transform="rotate(-24 17 42)"/><ellipse cx="33" cy="33" rx="6.5" ry="8.5" transform="rotate(-8 33 33)"/><ellipse cx="50" cy="30" rx="6.5" ry="8.5"/><ellipse cx="67" cy="33" rx="6.5" ry="8.5" transform="rotate(8 67 33)"/><ellipse cx="83" cy="42" rx="6.5" ry="8" transform="rotate(24 83 42)"/>' +
    '<path d="M10 28l-3-11 6 9ZM30 18l-2-12 5 11ZM48 14l2-12 2 12ZM70 18l2-12-5 11ZM90 28l3-11-6 9Z"/>';
  // Hérisson : petite main à cinq doigts fins.
  P.herisson = '<ellipse cx="50" cy="66" rx="17" ry="15"/><path d="M36 58 22 44M42 52 34 30M50 50V24M58 52 66 30M64 58 78 44" stroke="currentColor" stroke-width="7" stroke-linecap="round"/>';
  // Écureuil au bond : deux grandes pattes arrière (5 doigts) devant, deux petites pattes avant (4 doigts) côte à côte derrière.
  P.ecureuil = '<g><ellipse cx="24" cy="36" rx="8" ry="15" transform="rotate(-12 24 36)"/><path d="M14 22 10 8M20 19 18 4M26 19 28 4M32 21 36 8M36 26 42 16" stroke="currentColor" stroke-width="3.6" stroke-linecap="round"/></g>' +
    '<g><ellipse cx="76" cy="36" rx="8" ry="15" transform="rotate(12 76 36)"/><path d="M86 22 90 8M80 19 82 4M74 19 72 4M68 21 64 8M64 26 58 16" stroke="currentColor" stroke-width="3.6" stroke-linecap="round"/></g>' +
    '<g><ellipse cx="38" cy="80" rx="6" ry="8"/><path d="M33 73 30 64M36 72 35 62M40 72 41 62M43 73 46 64" stroke="currentColor" stroke-width="3" stroke-linecap="round"/></g>' +
    '<g><ellipse cx="62" cy="80" rx="6" ry="8"/><path d="M57 73 54 64M60 72 59 62M64 72 65 62M67 73 70 64" stroke="currentColor" stroke-width="3" stroke-linecap="round"/></g>';
  // Lapin au bond : deux longues pattes arrière côte à côte devant, deux petites pattes avant l'une derrière l'autre.
  P.lapin = '<ellipse cx="28" cy="28" rx="9" ry="24" transform="rotate(-8 28 28)"/><ellipse cx="72" cy="28" rx="9" ry="24" transform="rotate(8 72 28)"/><ellipse cx="46" cy="68" rx="7.5" ry="10"/><ellipse cx="55" cy="90" rx="7.5" ry="9.5"/>';

  var cadre = function (vb, dedans, classe) { return '<svg class="' + (classe || 'dessin') + '" viewBox="' + vb + '" aria-hidden="true">' + dedans + '</svg>'; };
  window.Dessins = {
    animal: function (id) { return cadre('0 0 120 100', A[id] || '', 'dessin animal'); },
    objet: function (id) { return A[id] ? window.Dessins.animal(id) : cadre('0 0 100 100', O[id] || '', 'dessin objet'); },
    abri: function (id) { return cadre('0 0 160 120', B[id] || '', 'dessin abri'); },
    cachette: function (id) { return cadre('0 0 160 120', C[id] || '', 'dessin cachette'); },
    empreinte: function (id) { return cadre('0 0 100 100', '<g fill="currentColor">' + (P[id] || '') + '</g>', 'dessin empreinte'); },
    empreinteBrute: function (id) { return P[id] || ''; },
    listes: { animaux: Object.keys(A), objets: Object.keys(O), abris: Object.keys(B), cachettes: Object.keys(C), empreintes: Object.keys(P) }
  };
})();
