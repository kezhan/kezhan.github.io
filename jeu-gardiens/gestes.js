/* Les gardiens de la planète : les missions que l'on fait avec le doigt (annees.js), et leurs dessins.
 * GESTES(K) rend les mécaniques ; K : les outils du moteur (jeu.js). Chaque scène est un SVG à la forme de l'écran : 600 de haut couché, 600 de large debout.
 *   arroser : promener l'arrosoir ; poser : mettre chaque chose à sa place ; compter : des colonnes à faire monter ;
 *   compost : empiler, puis tourner ; filtrer : empiler, puis verser ; panneau : incliner ; reserve : remplir juste ce qu'il faut
 * lire() rend au robot d'essai où sont les choses, dans les mesures du dessin ; ecran(x, y) les traduit en points de l'écran. */
(function () {
  'use strict';
  var G = window.G, O = G.O, M = window.MISSIONS, R = M.regles;

  /* ---------- Les dessins, dans une case de 100 ---------- */
  var ROND = '<circle cx="50" cy="50" r="48" fill="#e6f4d8"/>';
  O.nid = '<path d="M8 84C30 72 70 74 94 62" stroke="#8a6547" stroke-width="8" stroke-linecap="round" fill="none"/><path d="M16 46h68c0 22-14 34-34 34S16 68 16 46Z" fill="#a9794a"/><path d="M20 54c20 8 40 8 60 0M24 64c16 8 36 8 52 0" stroke="#7a5233" stroke-width="3.5" fill="none" stroke-linecap="round"/><ellipse cx="50" cy="46" rx="35" ry="9" fill="#5e3f27"/>';
  O.tasFeuilles = '<path d="M6 86C10 54 30 34 50 34s40 20 44 52Z" fill="#c9752e"/><g fill="#e8a13b"><ellipse cx="30" cy="62" rx="13" ry="6" transform="rotate(-30 30 62)"/><ellipse cx="68" cy="58" rx="13" ry="6" transform="rotate(28 68 58)"/><ellipse cx="50" cy="44" rx="12" ry="6" transform="rotate(-8 50 44)"/></g><g fill="#a9522a"><ellipse cx="48" cy="72" rx="12" ry="5.5" transform="rotate(20 48 72)"/><ellipse cx="80" cy="76" rx="11" ry="5" transform="rotate(-24 80 76)"/><ellipse cx="18" cy="78" rx="10" ry="5" transform="rotate(30 18 78)"/></g><path d="M38 86c0-12 24-12 24 0Z" fill="#4a2c18"/>';
  O.petiteMare = '<ellipse cx="50" cy="62" rx="46" ry="26" fill="#8fb04a"/><ellipse cx="50" cy="61" rx="39" ry="20" fill="#4fb0dc"/><path d="M26 58q8-5 16 0M54 68q9-5 18 0" stroke="#dff3fc" stroke-width="3.5" fill="none" stroke-linecap="round"/><path d="M84 62V20M92 62V32" stroke="#4f9a52" stroke-width="4" stroke-linecap="round"/><rect x="80" y="16" width="8" height="20" rx="4" fill="#7a5540"/><ellipse cx="24" cy="70" rx="10" ry="4.5" fill="#6fbb52"/>';
  O.ruche = '<path d="M14 92h72" stroke="#8a6547" stroke-width="7" stroke-linecap="round"/><path d="M50 12c14 0 18 10 20 18 12 4 14 16 12 24 6 8 4 26-4 32H22c-8-6-10-24-4-32-2-8 0-20 12-24 2-8 6-18 20-18Z" fill="#f2c14e"/><path d="M30 30c14 6 26 6 40 0M19 53c20 7 42 7 62 0M18 72c20 6 44 6 64 0" stroke="#c9922a" stroke-width="4" fill="none" stroke-linecap="round"/><ellipse cx="50" cy="64" rx="10" ry="8" fill="#5e3f27"/>';
  O.oiseau = '<path d="M14 58 2 44l20 4Z" fill="#2f6fae"/><path d="M14 56c2-22 20-34 42-32 18 2 28 14 26 28-2 18-20 28-38 26-16-2-28-10-30-22Z" fill="#4f9ad8"/><path d="M40 74c14 6 34 0 40-16-12-6-36 0-40 16Z" fill="#f7b267"/><path d="M26 52c8-10 26-10 34 2-10 12-26 12-34-2Z" fill="#2f6fae"/><path d="M80 42l16 6-15 6Z" fill="#e8a13b"/><circle cx="68" cy="40" r="5" fill="#fff"/><circle cx="69" cy="40" r="2.6" fill="#111"/><path d="M46 78v14M56 78v14" stroke="#c9772a" stroke-width="4" stroke-linecap="round"/>';
  O.herisson = '<path d="M8 76c-4-34 24-54 50-46 16 4 24 18 26 32l-8 16H14Z" fill="#6b4a33"/><path d="M12 62 2 54M16 48 6 38M26 36l-6-12M40 28l-2-13M54 27l5-12M66 32l9-10" stroke="#6b4a33" stroke-width="7" stroke-linecap="round"/><path d="M62 46c14 0 24 12 32 22-4 8-14 12-26 12-14 0-22-8-20-20 2-8 8-14 14-14Z" fill="#e9c79b"/><circle cx="94" cy="68" r="4.5" fill="#33261c"/><circle cx="74" cy="60" r="3.6" fill="#33261c"/><path d="M26 80v8M66 82v8" stroke="#c9a070" stroke-width="7" stroke-linecap="round"/>';
  O.poisson = '<path d="M68 50 94 30c-5 13-5 27 0 40Z" fill="#e8743b"/><path d="M6 52c14-26 48-28 68-2-20 24-54 24-68 2Z" fill="#f6a03c"/><path d="M34 32c8-12 20-10 26 2Z" fill="#e8743b"/><circle cx="24" cy="46" r="6" fill="#fff"/><circle cx="23" cy="46" r="3" fill="#111"/><path d="M42 42c5 5 5 13 0 18M54 42c4 5 4 12 0 16" stroke="#c9602a" stroke-width="3.5" fill="none" stroke-linecap="round"/>';
  O.abeille = '<ellipse cx="38" cy="26" rx="13" ry="21" fill="#dff3fc" stroke="#9fc4d8" stroke-width="2.5" transform="rotate(-24 38 26)"/><ellipse cx="60" cy="24" rx="12" ry="20" fill="#dff3fc" stroke="#9fc4d8" stroke-width="2.5" transform="rotate(18 60 24)"/><ellipse cx="48" cy="58" rx="36" ry="24" fill="#f6c63c"/><path d="M34 36v44M50 34v48M66 38v40" stroke="#3a322a" stroke-width="8"/><path d="M12 58 2 60l10 5Z" fill="#3a322a"/><circle cx="80" cy="56" r="15" fill="#3a322a"/><circle cx="84" cy="52" r="4" fill="#fff"/><path d="M82 42c2-8 6-10 10-10M76 42c-1-8 2-12 5-14" stroke="#3a322a" stroke-width="3" fill="none" stroke-linecap="round"/>';
  function papillon(a, b) { return '<path d="M48 46C40 14 8 10 8 34c0 16 20 22 40 18ZM52 46C60 14 92 10 92 34c0 16-20 22-40 18Z" fill="' + a + '"/><path d="M48 52C30 50 16 60 22 76c6 14 24 4 27-18ZM52 52c18-2 32 8 26 24-6 14-24 4-27-18Z" fill="' + b + '"/><g fill="#fff" opacity=".75"><circle cx="26" cy="32" r="5"/><circle cx="74" cy="32" r="5"/></g><rect x="46.5" y="34" width="7" height="44" rx="3.5" fill="#3a322a"/><path d="M49 36c-2-10-6-14-11-16M51 36c2-10 6-14 11-16" stroke="#3a322a" stroke-width="2.6" fill="none" stroke-linecap="round"/>'; }
  O.papillonJaune = papillon('#f7cf45', '#f2b91f'); O.papillonBleu = papillon('#6db4ec', '#3f8fd4'); O.papillonRouge = papillon('#f08a72', '#e2574c');
  function peluche(casse) {
    return '<circle cx="28" cy="20" r="11" fill="#b98748"/><circle cx="72" cy="20" r="11" fill="#b98748"/><ellipse cx="22" cy="62" rx="10" ry="15" fill="#b98748" transform="rotate(30 22 62)"/><ellipse cx="78" cy="62" rx="10" ry="15" fill="#b98748" transform="rotate(-30 78 62)"/><ellipse cx="36" cy="88" rx="13" ry="9" fill="#b98748"/><ellipse cx="64" cy="88" rx="13" ry="9" fill="#b98748"/><ellipse cx="50" cy="68" rx="25" ry="23" fill="#c9995c"/><circle cx="50" cy="32" r="24" fill="#c9995c"/><ellipse cx="50" cy="40" rx="11" ry="8" fill="#ecd8ae"/><circle cx="41" cy="29" r="3.4" fill="#2d2118"/><circle cx="59" cy="29" r="3.4" fill="#2d2118"/><ellipse cx="50" cy="37" rx="4" ry="3" fill="#2d2118"/>' +
      (casse ? '<path d="M36 56 50 66l-8 8 18 10 4-8-10-6 8-8-18-12Z" fill="#fff" stroke="#8a5d2c" stroke-width="2.5" stroke-linejoin="round"/>' : '<path d="M40 56 60 82" stroke="#e2574c" stroke-width="3" stroke-linecap="round"/><path d="M40 63l8-5M45 69l8-5M50 76l8-5M55 82l7-5" stroke="#e2574c" stroke-width="3" stroke-linecap="round"/>');
  }
  O.doudouCasse = peluche(true); O.doudou = peluche(false);
  O.veloPlat = '<path d="M4 70a18 18 0 0 1 36 0c0 8-2 13-4 15H8c-2-2-4-7-4-15Z" fill="none" stroke="#33414d" stroke-width="5"/><path d="M2 87h40" stroke="#33414d" stroke-width="7" stroke-linecap="round"/><circle cx="78" cy="69" r="18" fill="none" stroke="#33414d" stroke-width="5"/><path d="M22 69 40 38h28l10 31M40 38l10 31h-28M50 69l18-31M36 30h12M66 38l-3-12h12" fill="none" stroke="#e2574c" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"/><path d="M8 50l-5-5M18 46l-1-7" stroke="#f0705a" stroke-width="4" stroke-linecap="round"/>';
  function livre(casse) { return '<path d="M50 24C38 14 20 14 8 20v60c12-6 30-6 42 4 12-10 30-10 42-4V20c-12-6-30-6-42 4Z" fill="#fff" stroke="#3f78c4" stroke-width="5" stroke-linejoin="round"/><path d="M50 24v60" stroke="#3f78c4" stroke-width="4"/><path d="M17 34c8-3 17-3 25 1M17 46c8-3 17-3 25 1M17 58c8-3 17-3 25 1" stroke="#b4bcc6" stroke-width="3.5" fill="none" stroke-linecap="round"/>' + (casse ? '<path d="M94 30 76 42l8 6-18 8 6 6-10 6" fill="none" stroke="#3a322a" stroke-width="5" stroke-linejoin="round"/><path d="M94 32 78 43l8 6-17 8 6 6-10 6" fill="none" stroke="#fff" stroke-width="2"/>' : '<path d="M58 34c8-3 17-3 25 1" stroke="#b4bcc6" stroke-width="3.5" fill="none" stroke-linecap="round"/><path d="M60 66 86 44" stroke="#f2d98a" stroke-width="12"/><path d="M60 66 86 44" stroke="#e0bf5c" stroke-width="2" stroke-dasharray="3 4"/>'); }
  O.livreCasse = livre(true); O.livre = livre(false);
  function camion(casse) { return '<rect x="6" y="30" width="54" height="38" rx="5" fill="#3fa66a"/><path d="M62 42h18l14 14v14H62Z" fill="#ffcf4a"/><path d="M68 47h10l8 9H68Z" fill="#dff3fc"/><rect x="4" y="66" width="90" height="7" rx="3" fill="#33414d"/><circle cx="26" cy="76" r="11" fill="#33414d"/><circle cx="26" cy="76" r="4.5" fill="#c8d2da"/>' + (casse ? '<g transform="translate(4 9) rotate(24 76 78)"><circle cx="78" cy="79" r="11" fill="#33414d"/><circle cx="78" cy="79" r="4.5" fill="#c8d2da"/></g><path d="M58 84l-7 6M62 92l-4 5" stroke="#f0705a" stroke-width="4" stroke-linecap="round"/>' : '<circle cx="76" cy="76" r="11" fill="#33414d"/><circle cx="76" cy="76" r="4.5" fill="#c8d2da"/>'); }
  O.camionCasse = camion(true); O.camion = camion(false);
  O.aiguille = '<g transform="rotate(38 50 50)"><path d="M50 4c4 4 5 10 5 18L51.500 92h-3L45 22c0-8 1-14 5-18Z" fill="#c8d2da" stroke="#8f9aa5" stroke-width="2"/><ellipse cx="50" cy="18" rx="2" ry="6" fill="#4a5560"/></g><path d="M70 24C50 20 40 40 54 46s14 22-4 24-30-8-40 8" fill="none" stroke="#e2574c" stroke-width="4" stroke-linecap="round"/>';
  O.pompe = '<path d="M50 8v30" stroke="#8f9aa5" stroke-width="6"/><path d="M30 8h40" stroke="#33414d" stroke-width="9" stroke-linecap="round"/><rect x="41" y="34" width="18" height="48" rx="5" fill="#3f8fd4"/><path d="M28 88h44" stroke="#33414d" stroke-width="8" stroke-linecap="round"/><path d="M59 74c26 4 30-12 20-26" fill="none" stroke="#33414d" stroke-width="5" stroke-linecap="round"/><path d="M79 48l-4-9" stroke="#e8a13b" stroke-width="7" stroke-linecap="round"/>';
  O.adhesif = '<circle cx="46" cy="48" r="36" fill="#f2d98a" stroke="#d9b54c" stroke-width="3"/><circle cx="46" cy="48" r="20" fill="#fffaf0" stroke="#d9b54c" stroke-width="3"/><circle cx="46" cy="48" r="28" fill="none" stroke="#e0bf5c" stroke-width="2"/><path d="M46 84h44l-5-6 5-6H62" fill="#f2d98a" stroke="#d9b54c" stroke-width="3" stroke-linejoin="round"/>';
  O.tournevis = '<g transform="rotate(42 50 50)"><rect x="39" y="4" width="22" height="42" rx="9" fill="#e2574c"/><path d="M45 12v26M55 12v26" stroke="#b53b31" stroke-width="3.500" stroke-linecap="round"/><path d="M50 46v38" stroke="#8f9aa5" stroke-width="7"/><path d="M44 82h12l-2 14h-8Z" fill="#6d7782"/></g>';
  function chambre(s) { return '<rect x="3" y="3" width="94" height="94" rx="9" fill="#6b4a33"/><rect x="10" y="10" width="80" height="80" rx="4" fill="#3a271a"/>' + s + '<rect x="3" y="3" width="94" height="94" rx="9" fill="none" stroke="#a9794a" stroke-width="7"/>'; }
  O.chambreTiges = chambre([[22, 24], [42, 21], [62, 25], [80, 22], [19, 44], [37, 42], [56, 45], [76, 42], [23, 64], [43, 62], [62, 65], [81, 62], [20, 82], [40, 81], [59, 83], [78, 81]].map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="9.500" fill="#d9b86a"/><circle cx="' + p[0] + '" cy="' + p[1] + '" r="4.600" fill="#4a3320"/>'; }).join(''));
  O.chambreFeuilles = chambre('<g>' + [[28, 30, -30, 0], [58, 26, 20, 1], [76, 42, 70, 2], [36, 50, 40, 1], [60, 54, -20, 0], [24, 70, 80, 2], [46, 74, 10, 0], [72, 74, -40, 1]].map(function (f) { return '<g transform="translate(' + f[0] + ' ' + f[1] + ') rotate(' + f[2] + ')"><path d="M-17 0C-8-13 8-13 17 0 8 13-8 13-17 0Z" fill="' + ['#d98a3a', '#b5602e', '#e3ab4c'][f[3]] + '"/><path d="M-15 0h30" stroke="#7a4522" stroke-width="2"/></g>'; }).join('') + '</g>');
  O.chambreBois = chambre([[28, 30, 17], [66, 28, 19], [30, 66, 20], [70, 68, 18]].map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="' + p[2] + '" fill="#7a5a3c"/><circle cx="' + p[0] + '" cy="' + p[1] + '" r="' + (p[2] - 4) + '" fill="#c9a673"/><circle cx="' + p[0] + '" cy="' + p[1] + '" r="' + (p[2] - 9) + '" fill="none" stroke="#9c7748" stroke-width="2.500"/>'; }).join('') + '<path d="M14 88c10-8 20-6 30-2s26 4 42-4v8H14Z" fill="#6f9a3e"/>');
  O.chambrePaille = chambre('<path d="M26 34h48l-8 50H34Z" fill="#c9774a"/><rect x="21" y="26" width="58" height="12" rx="4" fill="#a85b33"/><g stroke="#f0d37a" stroke-width="3.500" stroke-linecap="round"><path d="M32 28l-6-12M40 28l-2-14M48 28l3-15M56 28l-3-14M64 28l7-12M70 29l10-9M28 29l-9-8M44 28l-8-10M60 28l5-12"/></g>');
  O.osmie = ROND + '<ellipse cx="40" cy="32" rx="10" ry="17" fill="#eef8fc" stroke="#9fc4d8" stroke-width="2.500" transform="rotate(-26 40 32)"/><ellipse cx="57" cy="31" rx="10" ry="17" fill="#eef8fc" stroke="#9fc4d8" stroke-width="2.500" transform="rotate(16 57 31)"/><ellipse cx="38" cy="58" rx="25" ry="17" fill="#c9752e"/><path d="M28 44c-4 8-4 20 0 28M40 42c-3 10-3 22 0 32" stroke="#8a4a1c" stroke-width="4" fill="none"/><circle cx="62" cy="55" r="14" fill="#8a5a34"/><circle cx="78" cy="57" r="10" fill="#33261c"/><circle cx="81" cy="54" r="3" fill="#fff"/><path d="M80 48c2-6 5-8 9-8M76 48c0-7 2-9 5-11" stroke="#33261c" stroke-width="2.600" fill="none" stroke-linecap="round"/><path d="M46 72v9M58 70l3 9" stroke="#33261c" stroke-width="3.500" stroke-linecap="round"/>';
  O.coccinelle = ROND + '<path d="M26 74l-7 8M44 78v9M62 76l6 9" stroke="#33261c" stroke-width="4" stroke-linecap="round"/><path d="M14 72c0-26 16-40 36-40s34 16 34 40Z" fill="#e2392c"/><path d="M50 32v40" stroke="#33261c" stroke-width="3"/><g fill="#33261c"><circle cx="34" cy="50" r="5.500"/><circle cx="28" cy="64" r="4.500"/><circle cx="62" cy="48" r="5.500"/><circle cx="58" cy="64" r="4.500"/></g><path d="M74 72c-2-14 4-20 10-20s9 8 9 20Z" fill="#33261c"/><circle cx="86" cy="62" r="3" fill="#fff"/>';
  O.cloporte = ROND + '<path d="M20 66l-5 12M30 70l-3 12M42 72l-1 12M54 72l1 12M66 70l4 12M76 66l6 10" stroke="#4a5560" stroke-width="3.500" stroke-linecap="round"/><path d="M10 68c0-24 18-38 40-38s38 14 40 38Z" fill="#8492a0"/><path d="M24 42c4 8 4 18 2 26M37 34c5 10 5 24 2 34M51 31c4 12 4 26 2 37M65 34c3 10 3 24 1 34M77 42c2 8 2 18 0 26" stroke="#5a6774" stroke-width="3.500" fill="none"/><path d="M88 58c4-8 6-9 9-9M89 62c5-4 7-5 9-4" stroke="#4a5560" stroke-width="3" fill="none" stroke-linecap="round"/><circle cx="82" cy="59" r="2.800" fill="#22292f"/>';
  O.perceOreille = ROND + '<path d="M34 62l-5 13M46 63v13M58 62l6 12M36 48l-5-12M50 46v-12M60 48l6-11" stroke="#5a3a1e" stroke-width="3.500" stroke-linecap="round"/><path d="M22 46c20-5 46-4 58 9-12 13-38 14-58 9-5-4-5-14 0-18Z" fill="#8a5428"/><path d="M32 45v19M42 44v21M52 45v20" stroke="#5a3a1e" stroke-width="3"/><path d="M22 50C12 46 6 46 3 52M22 60c-10 4-16 4-19-2" stroke="#5a3a1e" stroke-width="4.500" fill="none" stroke-linecap="round"/><circle cx="77" cy="53" r="2.800" fill="#1d130a"/><path d="M80 50c6-6 10-7 15-6M80 58c6 4 10 5 15 3" stroke="#5a3a1e" stroke-width="2.600" fill="none" stroke-linecap="round"/>';
  function grains(l, f) { return l.map(f).join(''); }
  var GR = []; (function () { var g = 7, r = function () { return (g = g * 16807 % 2147483647) / 2147483647; }; for (var i = 0; i < 60; i++) GR.push([r(), r(), r()]); })();
  O.gravier = '<path d="M8 84C12 52 30 38 50 38s38 14 42 46Z" fill="#8f8a80"/>' + grains([[26, 66], [42, 54], [60, 56], [76, 68], [34, 78], [52, 72], [68, 80], [18, 78], [84, 80]], function (p, i) { return '<ellipse cx="' + p[0] + '" cy="' + p[1] + '" rx="9.500" ry="7.500" fill="' + ['#b8b2a5', '#6f6a62', '#a39c8e'][i % 3] + '"/>'; });
  O.sable = '<path d="M6 84C18 56 34 40 50 40s32 16 44 44Z" fill="#e8c98a"/>' + grains(GR.slice(0, 26), function (p) { return '<circle cx="' + (22 + p[0] * 56).toFixed(1) + '" cy="' + (62 + p[1] * 19).toFixed(1) + '" r="1.800" fill="#c9a25c"/>'; });
  O.coton = '<g fill="#fff" stroke="#c3ced8" stroke-width="3"><circle cx="30" cy="62" r="19"/><circle cx="70" cy="62" r="19"/><circle cx="50" cy="48" r="22"/><circle cx="50" cy="70" r="18"/></g><g fill="#fff"><circle cx="34" cy="62" r="14"/><circle cx="66" cy="62" r="14"/><circle cx="50" cy="56" r="18"/></g>';
  O.cruche = '<path d="M26 22h42l6 10-6 6v44a8 8 0 0 1-8 8H34a8 8 0 0 1-8-8Z" fill="#dff0f7" stroke="#8fb4c6" stroke-width="3.500" stroke-linejoin="round"/><path d="M29 44h37v37a7 7 0 0 1-7 7H36a7 7 0 0 1-7-7Z" fill="#8a7148"/><path d="M26 36C8 36 8 70 26 70" fill="none" stroke="#8fb4c6" stroke-width="6"/><g fill="#4f3c22"><circle cx="40" cy="58" r="3"/><circle cx="54" cy="68" r="3.500"/><circle cx="42" cy="78" r="2.500"/></g><path d="M50 50c6-3 9 0 10 4-5 2-9 0-10-4Z" fill="#6f9a3e"/>';
  O.tasBrun = '<path d="M4 88C12 54 30 40 50 40s38 14 46 48Z" fill="#a9713c"/><g fill="#c98f52"><ellipse cx="30" cy="68" rx="13" ry="6" transform="rotate(-24 30 68)"/><ellipse cx="66" cy="62" rx="13" ry="6" transform="rotate(22 66 62)"/></g><path d="M20 80l34-12M44 54l26 26M70 82l16-14" stroke="#6b4526" stroke-width="5" stroke-linecap="round"/>';
  O.tasVert = '<path d="M4 88C12 56 30 42 50 42s38 14 46 46Z" fill="#6fa83e"/><path d="M22 74c6-14 18-14 24-4-8 2-10 10-20 10Z" fill="#f4cf45"/><path d="M54 60c10-8 20-2 22 8-8-3-14 3-22 0Z" fill="#e8743b"/><path d="M60 82c8-6 16-5 22 0Z" fill="#d9483a"/><path d="M36 54c4-7 12-7 16-2" stroke="#4c7f28" stroke-width="5" fill="none" stroke-linecap="round"/>';
  O.fourche = '<path d="M50 4v56" stroke="#a9794a" stroke-width="8" stroke-linecap="round"/><path d="M36 4h28" stroke="#8a6547" stroke-width="8" stroke-linecap="round"/><path d="M30 96V66h40v30M50 62v34" fill="none" stroke="#6d7782" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/>';

  window.GESTES = function (K) {
    var $ = K.$, scene = K.scene, MECA = {};
    function n1(v) { return Math.round(v * 10) / 10; }

    /* ---------- La scène : un SVG à la forme de l'écran ---------- */
    var actuelle = null;
    function ouvrir(fond, nom) {      // nom : celui du bouton du bas, posé avant de mesurer la place
      scene.innerHTML = '<div class="geste-cadre"></div><div class="actions geste-bas">' + (nom ? '<button type="button" class="gros valider" disabled>' + nom + '</button>' : '') + '</div>';
      var c = $('.geste-cadre', scene), r = c.getBoundingClientRect(), a = (r.width || 800) / (r.height || 500), debout = a < 0.95;
      var W = debout ? 600 : Math.round(Math.max(700, Math.min(2200, 600 * a))), H = debout ? Math.round(Math.max(620, Math.min(1150, 600 / a))) : 600;
      c.innerHTML = '<svg class="geste" viewBox="0 0 ' + W + ' ' + H + '" preserveAspectRatio="xMidYMid meet">' + fond(W, H) + '<g class="jeu"></g></svg>';
      var svg = $('svg', c), ech = Math.min(r.width / W, r.height / H) || 0.5;
      actuelle = { svg: svg, g: $('.jeu', svg), W: W, H: H, debout: debout, t: Math.max(26, Math.min(44, 15.5 / ech)), ech: ech, bas: $('.geste-bas', scene), bouton: $('.geste-bas button', scene) };      // t : une taille de lettre qui se lit
      return actuelle;
    }
    function point(svg, ev) { var p = svg.createSVGPoint(); p.x = ev.clientX; p.y = ev.clientY; return p.matrixTransform(svg.getScreenCTM().inverse()); }
    // suit un doigt, un seul ; lache(p, bouge) dit s'il a glissé ou seulement touché
    var doigt = null;
    function suivre(el, o) {
      el.addEventListener('pointerdown', function (ev) {
        if (ev.button || doigt !== null && doigt.isConnected && doigt !== el) return; doigt = el; var s = actuelle.svg, p0 = point(s, ev), x0 = ev.clientX, y0 = ev.clientY, bouge = false, id = ev.pointerId; ev.preventDefault();
        if (o.prend && o.prend(p0) === false) { doigt = null; return; }
        try { el.setPointerCapture(id); } catch (e) { /* rien */ }
        function va(e) { if (e.pointerId !== id) return; if (!bouge && Math.hypot(e.clientX - x0, e.clientY - y0) > 9) bouge = true; if (bouge || o.tout) o.bouge(point(s, e), p0); }
        function fin(e) { if (e.pointerId !== id) return; doigt = null; el.removeEventListener('pointermove', va); el.removeEventListener('pointerup', fin); el.removeEventListener('pointercancel', fin); if (o.lache) o.lache(point(s, e), bouge, e.type === 'pointerup'); }
        el.addEventListener('pointermove', va); el.addEventListener('pointerup', fin); el.addEventListener('pointercancel', fin);
      });
    }
    function clavier(el, fn) { el.addEventListener('keydown', function (ev) { if (fn(ev.key) === true) ev.preventDefault(); }); }
    function touche(k) { return k === 'Enter' || k === ' '; }
    function dessin(d) { return '<g class="d" transform="translate(-50 -50)">' + O[d] + '</g>'; }
    function texte(x, y, t, taille, plus) { return '<text x="' + n1(x) + '" y="' + n1(y) + '" font-size="' + n1(taille) + '"' + (plus || '') + '>' + t + '</text>'; }
    function pose(el, x, y, t, r) { el.setAttribute('transform', 'translate(' + n1(x) + ' ' + n1(y) + ') scale(' + t + ')' + (r ? ' rotate(' + n1(r) + ')' : '')); }
    function gagner(bravo, fini, errs) { K.stop(); scene.classList.add('geste-gagne'); K.$$('[role]', actuelle.g).forEach(function (x) { x.removeAttribute('tabindex'); x.setAttribute('role', 'img'); });      // c'est fini : plus rien à toucher
      K.sons.etape(); K.bien(bravo); if (K.age() === '4') K.apres(function () { fini(errs); }, 2600); else K.bouton(actuelle.bas, 'Continuer', function () { fini(errs); }); }
    function pre(W, H) {
      var h = H * 0.3, s = '<rect width="' + W + '" height="' + H + '" fill="#bfe6f7"/><circle cx="' + (W - 80) + '" cy="66" r="38" fill="#ffd94d"/><g fill="#fff" opacity=".9"><ellipse cx="' + W * 0.22 + '" cy="70" rx="64" ry="17"/><ellipse cx="' + (W * 0.22 + 20) + '" cy="54" rx="36" ry="20"/></g>';
      s += '<path d="M0 ' + h + 'C' + W * 0.25 + ' ' + (h - 46) + ' ' + W * 0.4 + ' ' + (h + 20) + ' ' + W * 0.62 + ' ' + (h - 8) + 'S' + W * 0.9 + ' ' + (h - 20) + ' ' + W + ' ' + h + 'V' + H + 'H0Z" fill="#a9d68c"/><path d="M0 ' + (h + 60) + 'C' + W * 0.3 + ' ' + (h + 20) + ' ' + W * 0.7 + ' ' + (h + 80) + ' ' + W + ' ' + (h + 40) + 'V' + H + 'H0Z" fill="#8cc66c"/>';
      GR.slice(0, 26).forEach(function (p) { var x = n1(p[0] * W), y = n1(h + 90 + p[1] * (H - h - 110)); s += '<path d="M' + x + ' ' + y + 'q-3-12-8-15M' + x + ' ' + y + 'q2-13 7-17" stroke="#6fae52" stroke-width="3.500" fill="none" stroke-linecap="round"/>'; }); return s;
    }
    function nuit(c1, c2) { return function (W, H) { return '<defs><linearGradient id="gf" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="' + c1 + '"/><stop offset="1" stop-color="' + c2 + '"/></linearGradient></defs><rect width="' + W + '" height="' + H + '" fill="url(#gf)"/>'; }; }
    function atelier(W, H) { var s = '<rect width="' + W + '" height="' + H + '" fill="#f0dcb4"/>', i; for (i = 0; i < W; i += 90) s += '<path d="M' + i + ' 0V' + H * 0.66 + '" stroke="#e2c893" stroke-width="4"/>'; return s + '<rect y="' + H * 0.66 + '" width="' + W + '" height="' + H * 0.34 + '" fill="#b98748"/><rect y="' + H * 0.66 + '" width="' + W + '" height="14" fill="#8f6332"/>'; }

    /* ----- Arroser : on promène l'arrosoir, chaque fleur boit tant que l'eau tombe sur elle ----- */
    MECA.arroser = function (e, fini) {
      var A = ouvrir(pre), n = e.fleurs, g = A.g, COUL = K.melange(['#f0705a', '#f6c63c', '#c77be0', '#ff8fb4', '#5aa8ea']), fl = [], can = { x: A.W / 2, y: A.H * 0.3 }, verse = false, avant = 0, raf = 0, fait = false, s = '', t = A.debout ? 1.05 : 1.35, x0 = A.debout ? 90 : 120, ec = (A.W - x0 - (A.debout ? 150 : 195)) / (n - 1);      // ec : d'une fleur à la suivante
      for (var i = 0; i < n; i++) {
        var x = x0 + ec * i, y = A.H * (A.debout ? 0.74 + (i % 2 ? 0.1 : 0) : 0.86); fl.push({ x: x, y: y, bu: 0 });
        s += '<g class="fleur" tabindex="0" role="button" aria-label="Fleur ' + (i + 1) + '" transform="translate(' + n1(x) + ' ' + n1(y) + ') scale(' + t + ')"><ellipse cy="6" rx="58" ry="14" fill="#6b4a33"/><ellipse class="humide" cy="6" rx="50" ry="10" fill="#3f2a1a" opacity="0"/><path d="M0 4v-62" stroke="#4f8a3a" stroke-width="9" stroke-linecap="round"/><g class="f1"><path d="M0-30c-26 0-38-12-42-28 24-2 40 10 42 28Z" fill="#5fa84a"/></g><g class="f2"><path d="M0-22c26 0 38-12 42-28-24-2-40 10-42 28Z" fill="#6fbb52"/></g>' +
          '<g class="tete"><path d="M0-56v-66" stroke="#4f8a3a" stroke-width="9" stroke-linecap="round"/><g transform="translate(0 -136)"><g fill="#b59a78">' + [0, 60, 120, 180, 240, 300].map(function (a) { return '<ellipse cy="-24" rx="14" ry="21" transform="rotate(' + a + ')"/>'; }).join('') + '</g><g class="vif" opacity="0" fill="' + COUL[i % 5] + '">' + [0, 60, 120, 180, 240, 300].map(function (a) { return '<ellipse cy="-26" rx="16" ry="25" transform="rotate(' + a + ')"/>'; }).join('') + '</g><circle r="15" fill="#ffe27a"/><circle r="15" fill="none" stroke="#c9922a" stroke-width="3"/></g></g><rect x="-66" y="-190" width="132" height="210" fill="transparent"/></g>';
      }
      g.innerHTML = s + '<g class="gouttes" fill="#3f9ad4"></g><g class="arrosoir" tabindex="0" role="button" aria-label="L’arrosoir"><circle r="58" fill="#fff" opacity=".35"/>' + dessin('arrosoir') + '</g>';
      var els = K.$$('.fleur', g), arr = $('.arrosoir', g), gouttes = $('.gouttes', g), tc = A.debout ? 1.5 : 1.7;
      function bec() { return can.x + 44 * tc; }
      function peindre() {
        pose(arr, can.x, can.y, tc, verse ? 14 : 0);
        fl.forEach(function (f, i) { var b = f.bu, m = els[i]; $('.tete', m).setAttribute('transform', 'rotate(' + n1((1 - b) * 92) + ' 0 -56)'); $('.f1', m).setAttribute('transform', 'rotate(' + n1(-(1 - b) * 55) + ' 0 -30)'); $('.f2', m).setAttribute('transform', 'rotate(' + n1((1 - b) * 55) + ' 0 -22)'); $('.vif', m).setAttribute('opacity', n1(b * 10) / 10); $('.humide', m).setAttribute('opacity', n1(b * 7) / 10); });
      }
      function sous() { return fl.findIndex(function (f) { return Math.abs(f.x - bec()) < ec * 0.5; }); }
      var h = 0;
      function tourne(t0) {
        if (!arr.isConnected || fait) return; var dt = Math.min(60, t0 - avant); avant = t0;
        if (verse) {
          var k = sous(), f = fl[k], bas = f ? f.y : A.H * 0.86, o = ''; h += dt;
          for (var i = 0; i < 9; i++) { var p = (h / 620 + i / 9) % 1, dy = can.y - 26 * tc + (bas - can.y + 26 * tc) * p; if (dy < bas) o += '<ellipse cx="' + n1(bec() + (i % 3 - 1) * 15) + '" cy="' + n1(dy) + '" rx="5" ry="9"/>'; }
          gouttes.innerHTML = o;
          if (f && f.bu < 1) { f.bu = Math.min(1, f.bu + dt / 850); if (f.bu === 1) { K.sons.pousse(); K.cacher(); K.dire(['Et une !', 'Encore une !', 'Bravo !'][i % 3]); if (fl.every(function (q) { return q.bu === 1; })) { fait = true; verse = false; gouttes.innerHTML = ''; } } }
          peindre(); if (fait) { gagner(e.bravo, fini, 0); return; }
        }
        raf = verse ? requestAnimationFrame(tourne) : 0; if (!raf) gouttes.innerHTML = '';
      }
      function ouvre(v) { if (fait) return; verse = v; if (v) { K.sons.eau(); K.veille(cherche); avant = performance.now(); if (!raf) raf = requestAnimationFrame(tourne); } else peindre(); }
      function met(x, y) { can.x = Math.max(58 * tc - 12, Math.min(A.W - 60, x)); can.y = Math.max(70, Math.min(A.H * 0.52, y)); }
      function cherche() { return els[fl.findIndex(function (f) { return f.bu < 1; })]; }
      var dx = 0, dy = 0;
      suivre(arr, { tout: true, prend: function (p) { if (fait) return false; dx = can.x - p.x; dy = can.y - p.y; ouvre(true); }, bouge: function (p) { met(p.x + dx, p.y + dy); }, lache: function () { ouvre(false); } });
      // toucher une fleur : l'arrosoir y va, et verse tant que le doigt reste (au moins le temps de boire un peu)
      els.forEach(function (m, i) {
        function ici() { met(fl[i].x - 44 * tc, A.H * 0.3); ouvre(true); }
        suivre(m, { tout: true, prend: function () { if (fait) return false; ici(); }, bouge: function (p) { met(p.x - 44 * tc, can.y); }, lache: function (p, b) { if (b) ouvre(false); else K.apres(function () { ouvre(false); }, 900); } });
        clavier(m, function (k) { if (touche(k) && !fait) { ici(); K.apres(function () { ouvre(false); }, 950); return true; } });
      });
      peindre(); K.veille(cherche);
      return { lire: function () { return { ici: [can.x, can.y], bec: 44 * tc, fleurs: fl.map(function (f) { return { x: f.x, bu: f.bu }; }) }; } };
    };

    /* ----- Poser : chaque chose à sa place, en glissant, ou en touchant l'une puis l'autre ----- */
    MECA.poser = function (e, fini) {
      var A = ouvrir(e.decor === 'atelier' ? atelier : pre), g = A.g, P = K.melange(e.places), F = K.melange(e.objets), n = P.length, petit = K.age() === '4', s = '', errs = 0, reste = n, choisi = -1, tp, to, lab = petit ? 0 : A.t + 8;
      while (F.some(function (o, i) { return o.va === P[i].id; }) && n > 2) F = K.melange(F);      // jamais juste en face
      var rangs = A.debout ? 2 : 1, col = Math.ceil(n / rangs), zoneH = A.H * (A.debout ? 0.68 : 0.58);
      tp = Math.min((A.W / col - 24) / 100, (zoneH / rangs - 20 - lab) / 100, 2.3); to = Math.min((A.W / n - 14) / 112, (A.H - zoneH - lab * (petit ? 0 : 1) - 16) / 112, 1.9);
      P = P.map(function (p, i) { var r = Math.floor(i / col), c = i % col; return { p: p, x: A.W * (c + 0.5) / col, y: zoneH / rangs * (r + 0.5) - lab / 2 + 8 }; });
      F = F.map(function (o, i) { var x = A.W * (i + 0.5) / n, y = zoneH + (A.H - zoneH) / 2 - lab / 2; return { o: o, x: x, y: y, x0: x, y0: y }; });
      function sousTitre(nom, l) { var m = nom.split(' '), a = '', b = ''; m.forEach(function (w) { if (!b && (a + ' ' + w).length * A.t * 0.52 < l || !a) a += (a ? ' ' : '') + w; else b += (b ? ' ' : '') + w; }); return [a, b]; }
      P.forEach(function (q) { s += '<g class="place" tabindex="0" role="button" aria-label="' + q.p.nom + '"><g transform="translate(' + n1(q.x) + ' ' + n1(q.y) + ') scale(' + n1(tp * 10) / 10 + ')"><rect class="bord-p" x="-56" y="-56" width="112" height="112" rx="16"/>' + dessin(q.p.d) + '</g>' + (petit ? '' : texte(q.x, q.y + 56 * tp + A.t * 0.85, q.p.nom, Math.min(A.t, A.W / col * 1.75 / q.p.nom.length))) + '</g>'; });
      F.forEach(function (f) { s += '<g class="chose" tabindex="0" role="button" aria-label="' + f.o.nom + '"><circle class="halo" r="54"/>' + dessin(f.o.d) + (petit ? '' : texte(0, 56 + A.t * 0.75 / to, f.o.nom, Math.min(A.t, A.W / n * 1.7 / f.o.nom.length) / to)) + '<rect x="-56" y="-56" width="112" height="112" fill="transparent"/></g>'; });
      g.innerHTML = s; var pe = K.$$('.place', g), ce = K.$$('.chose', g);
      function met(i) { var f = F[i]; pose(ce[i], f.x, f.y, f.fait ? f.t : to); }
      F.forEach(function (f, i) { met(i); });
      function choisir(i) { choisi = i; ce.forEach(function (c, k) { c.classList.toggle('choisi', k === i); }); }
      function visee(p) { return P.findIndex(function (q) { return Math.abs(p.x - q.x) < 58 * tp && Math.abs(p.y - q.y) < 58 * tp + lab / 2; }); }
      function tenter(i, k) {
        var f = F[i], q = P[k]; if (!f || f.fait || q.pris) return; K.veille(cherche); pe.forEach(function (p) { p.classList.remove('indice'); });
        if (f.o.va !== q.p.id) { errs++; f.x = f.x0; f.y = f.y0; met(i); K.sons.non(); K.secoue(pe[k], 'coucou'); K.aide(f.o.dire); if (f.rate) pe[P.findIndex(function (z) { return z.p.id === f.o.va; })].classList.add('indice'); f.rate = 1; choisir(petit ? i : -1); return; }
        f.fait = true; q.pris = true; reste--; choisir(-1); ce[i].classList.add('fait'); ce[i].removeAttribute('tabindex'); K.cacher(); K.sons.ok();
        f.t = q.p.apres ? to * 0.62 : tp * 0.52; f.x = q.x + (q.p.apres ? 36 * tp : 4 * tp); f.y = q.y + (q.p.apres ? 34 * tp : q.p.d === 'nid' ? -18 * tp : 8 * tp);
        if (q.p.apres) { $('.d', pe[k]).innerHTML = O[q.p.apres]; pe[k].classList.add('repare'); } met(i); pe[k].classList.add('pris');
        if (!reste) gagner(e.bravo, fini, errs); else if (petit) K.dire('Oui !');
      }
      function cherche() { var i = F.findIndex(function (f) { return !f.fait; }); return ce[i]; }
      ce.forEach(function (c, i) {
        var f = F[i], dx = 0, dy = 0;
        suivre(c, { prend: function (p) { if (f.fait || !reste) return false; dx = f.x - p.x; dy = f.y - p.y; g.appendChild(c); K.sons.prend(); }, bouge: function (p) { f.x = p.x + dx; f.y = p.y + dy; met(i); var v = visee(f); pe.forEach(function (q, k) { q.classList.toggle('vise', k === v); }); },
          lache: function (p, b, ok) { pe.forEach(function (q) { q.classList.remove('vise'); }); if (!b) { f.x = f.x0; f.y = f.y0; met(i); choisir(i); if (e.lire) K.info(f.o.dire); else K.dire(f.o.nom + '.'); return; } var v = ok ? visee(f) : -1; if (v >= 0 && !P[v].pris) tenter(i, v); else { f.x = f.x0; f.y = f.y0; met(i); } } });
        clavier(c, function (k) { if (touche(k) && !f.fait) { choisir(i); K.info(f.o.dire); return true; } });
      });
      pe.forEach(function (p, k) { function va() { if (P[k].pris || !reste) return; if (choisi >= 0) tenter(choisi, k); else if (petit) K.dire('C’est ' + P[k].p.nom + '.'); } p.addEventListener('click', va); clavier(p, function (t) { if (touche(t)) { va(); return true; } }); });
      K.veille(cherche);
      return { lire: function () { return { choses: F.map(function (f) { var q = P.find(function (z) { return z.p.id === f.o.va; }), z = P.find(function (y) { return y.p.id !== f.o.va && !y.pris; }); return { fait: !!f.fait, x: f.x, y: f.y, va: [q.x, q.y], faux: z ? [z.x, z.y] : null }; }) }; } };
    };

    /* ----- Compter : des papillons, et trois colonnes à faire monter ----- */
    MECA.compter = function (e, fini) {
      var A = ouvrir(pre, 'J’ai compté !'), g = A.g, S = e.sortes, max = e.max, nb = K.melange([2, 3, 4, 5, 6]).slice(0, 3), val = [0, 0, 0], errs = 0, fait = false, s = '', bw, bh, bx, by, zx, zy, zw, zh, c;
      if (A.debout) { bw = A.W - 40; bx = 20; bh = A.H * 0.42; by = A.H - bh - 12; zx = 10; zy = 20; zw = A.W - 20; zh = by - 36; } else { bw = Math.min(430, A.W * 0.42); bx = A.W - bw - 20; by = 20; bh = A.H - 40; zx = 16; zy = 24; zw = bx - 32; zh = A.H - 48; }
      // les papillons, chacun dans sa case, pour qu'aucun n'en cache un autre
      var tous = []; nb.forEach(function (v, k) { for (var i = 0; i < v; i++) tous.push(k); }); tous = K.melange(tous); var N = tous.length, cols = Math.max(2, Math.round(Math.sqrt(N * zw / zh))), rgs = Math.ceil(N / cols), cases = []; for (c = 0; c < cols * rgs; c++) cases.push(c); cases = K.melange(cases).slice(0, N);
      var tt = Math.min(zw / cols / 108, zh / rgs / 100, 1.5);
      tous = tous.map(function (k, i) { var q = cases[i]; return { k: k, x: zx + zw * (q % cols + 0.5) / cols + (Math.random() - 0.5) * 8, y: zy + zh * (Math.floor(q / cols) + 0.5) / rgs + (Math.random() - 0.5) * 8 }; });
      tous.forEach(function (p, i) { s += '<g class="papillon" data-k="' + p.k + '" tabindex="0" role="button" aria-label="Papillon" transform="translate(' + n1(p.x) + ' ' + n1(p.y) + ') scale(' + n1(tt * 100) / 100 + ')"><g class="vole" style="--d:' + (-i * 0.37) + 's">' + dessin(S[p.k].d) + '</g><g class="vu"><circle cx="34" cy="34" r="15" fill="#3fa66a"/><path d="M27 34l5 6 9-11" stroke="#fff" stroke-width="5" fill="none" stroke-linecap="round" stroke-linejoin="round"/></g><rect x="-52" y="-50" width="104" height="100" fill="transparent"/></g>'; });
      var pas = (bh - 118) / max, cw = (bw - 50) / 3, base = by + bh - 96;
      s += '<rect x="' + bx + '" y="' + by + '" width="' + bw + '" height="' + bh + '" rx="22" fill="#fffaf0" stroke="#1d3a36" stroke-width="5"/>';
      for (c = 0; c <= max; c++) s += '<path d="M' + (bx + 44) + ' ' + n1(base - c * pas) + 'H' + (bx + bw - 14) + '" stroke="#d8cfb4" stroke-width="3"/>' + texte(bx + 24, base - c * pas + A.t * 0.3, c, Math.min(A.t, pas * 0.9));
      S.forEach(function (q, k) { var x = bx + 40 + cw * k; s += '<g class="colonne" data-k="' + k + '" tabindex="0" role="slider" aria-valuemin="0" aria-valuemax="' + max + '" aria-valuenow="0" aria-label="Papillons ' + q.nom + '"><rect class="barre-c" x="' + n1(x + cw * 0.16) + '" width="' + n1(cw * 0.68) + '" rx="8" fill="' + q.c + '"/><g class="poignee"><rect x="' + n1(x + cw * 0.06) + '" y="-15" width="' + n1(cw * 0.88) + '" height="30" rx="15" fill="#fff" stroke="#1d3a36" stroke-width="5"/><path d="M' + n1(x + cw / 2 - 11) + ' -3l11-8 11 8M' + n1(x + cw / 2 - 11) + ' 3l11 8 11-8" fill="none" stroke="#1d3a36" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/></g><g transform="translate(' + n1(x + cw / 2) + ' ' + n1(by + bh - 42) + ') scale(.72)">' + dessin(q.d) + '</g><rect x="' + n1(x) + '" y="' + by + '" width="' + n1(cw) + '" height="' + bh + '" fill="transparent"/></g>'; });
      g.innerHTML = s; var ce = K.$$('.colonne', g), pe = K.$$('.papillon', g);
      function peindre() { ce.forEach(function (m, k) { var y = base - val[k] * pas, b = $('.barre-c', m); b.setAttribute('y', n1(y)); b.setAttribute('height', n1(Math.max(0, val[k] * pas))); $('.poignee', m).setAttribute('transform', 'translate(0 ' + n1(y) + ')'); m.setAttribute('aria-valuenow', val[k]); }); bouton.disabled = val.some(function (v) { return !v; }); }
      var bouton = A.bouton;
      function regle(k, y) { var v = Math.max(0, Math.min(max, Math.round((base - y) / pas))); if (v !== val[k]) { val[k] = v; K.sons.clic(); peindre(); } }
      ce.forEach(function (m, k) { suivre(m, { tout: true, prend: function (p) { if (fait) return false; K.veille(cherche); regle(k, p.y); }, bouge: function (p) { regle(k, p.y); }, lache: function () { K.cacher(); if (val[k]) K.dire(String(val[k])); } }); clavier(m, function (t) { var d = t === 'ArrowUp' || t === 'ArrowRight' ? 1 : t === 'ArrowDown' || t === 'ArrowLeft' ? -1 : 0; if (d && !fait) { regle(k, base - (val[k] + d) * pas); return true; } }); });
      pe.forEach(function (m) { function coche() { if (fait) return; K.sons.pop(); m.classList.toggle('coche'); } suivre(m, { prend: function () { return !fait; }, bouge: function () { }, lache: function (p, b, ok) { if (ok) coche(); } }); clavier(m, function (t) { if (touche(t)) { coche(); return true; } }); });
      function cherche() { var k = val.findIndex(function (v) { return !v; }); return k >= 0 ? ce[k] : bouton; }
      bouton.addEventListener('click', function () {
        if (fait || bouton.disabled) return; var k = val.findIndex(function (v, i) { return v !== nb[i]; });
        if (k < 0) { fait = true; bouton.hidden = true; gagner(e.bravo, fini, errs); return; }
        errs++; K.sons.non(); pe.forEach(function (m) { m.classList.toggle('appelle', +m.dataset.k === k); }); K.apres(function () { pe.forEach(function (m) { m.classList.remove('appelle'); }); }, 4000);
        K.aide('Recompte les papillons ' + S[k].nom + ' : touche chacun d’eux pour faire une marque.'); K.veille(cherche);
      });
      peindre(); K.veille(cherche);
      return { lire: function () { return { bons: nb, val: val, cols: S.map(function (q, k) { return { x: bx + 40 + cw * (k + 0.5), y: base - val[k] * pas, va: base - nb[k] * pas, faux: base - (nb[k] === max ? max - 1 : nb[k] + 1) * pas }; }), papillon: [tous[0].x, tous[0].y] }; } };
    };

    /* ----- Le compost : des couches qui alternent, puis la fourche qui tourne ----- */
    MECA.compost = function (e, fini) {
      var A = ouvrir(pre), g = A.g, n = e.couches, pile = [], errs = 0, phase = 0, tour = 0, ang = null, t = A.debout ? 1.5 : 1.8, bw = A.debout ? 330 : 380, bh = A.debout ? 330 : 380, bx = (A.W - bw) / 2, by = A.debout ? A.H * 0.34 : A.H - bh - 60, s = '', i;
      if (A.debout) by = Math.max(110, (A.H - 190 - bh) / 2);
      var L = A.debout ? [{ id: 'brun', d: 'tasBrun', nom: 'Brun et sec', x: 150, y: A.H - 130 }, { id: 'vert', d: 'tasVert', nom: 'Vert et humide', x: 450, y: A.H - 130 }] : [{ id: 'brun', d: 'tasBrun', nom: 'Brun et sec', x: bx / 2, y: A.H * 0.58 }, { id: 'vert', d: 'tasVert', nom: 'Vert et humide', x: A.W - bx / 2, y: A.H * 0.58 }];
      if (!A.debout) t = Math.min(2, (bx - 40) / 100);
      var ch = (bh - 24) / n, cx = bx + bw / 2, cy = by + bh / 2;
      s += '<rect x="' + bx + '" y="' + by + '" width="' + bw + '" height="' + bh + '" rx="10" fill="#4a3324"/><g class="couches"></g><g class="lattes" fill="#a9794a" stroke="#7a5233" stroke-width="4"><rect x="' + (bx - 16) + '" y="' + (by - 18) + '" width="30" height="' + (bh + 34) + '" rx="6"/><rect x="' + (bx + bw - 14) + '" y="' + (by - 18) + '" width="30" height="' + (bh + 34) + '" rx="6"/><rect x="' + (bx - 16) + '" y="' + (by + bh - 6) + '" width="' + (bw + 32) + '" height="26" rx="6"/></g>';
      L.forEach(function (q) { s += '<g class="tas" data-id="' + q.id + '" tabindex="0" role="button" aria-label="' + q.nom + '"><circle class="halo" r="54"/>' + dessin(q.d) + texte(0, 50 + A.t * 0.9 / t, q.nom, Math.min(A.t, (A.debout ? 280 : bx - 30) / 7.5) / t) + '<rect x="-54" y="-54" width="108" height="118" fill="transparent"/></g>'; });
      g.innerHTML = s + '<g class="fourche"><circle class="halo" r="54"/>' + dessin('fourche') + '<rect x="-54" y="-54" width="108" height="108" fill="transparent"/></g><g class="vers"></g>';
      var te = K.$$('.tas', g), co = $('.couches', g), fo = $('.fourche', g); fo.style.display = 'none';
      function remet(k) { pose(te[k], L[k].x, L[k].y, t); } L.forEach(function (q, k) { remet(k); });
      function couche(c, k, m) {      // m : de 0 (couches bien rangées) à 1 (tout mélangé)
        var y = by + bh - 8 - (k + 1) * ch, o = '', a = c === 'brun' ? ['#a9713c', '#c98f52', '#7d5229'] : ['#6fa83e', '#8cc65a', '#e8a13b'];
        o += '<path d="M' + (bx + 14) + ' ' + n1(y + 6) + 'q' + bw / 8 + '-12 ' + bw / 4 + '-2t' + bw / 4 + ' 2 ' + bw / 4 + '-3 ' + n1(bw / 4 - 28) + ' 2V' + n1(y + ch + 2) + 'H' + (bx + 14) + 'Z" fill="' + a[0] + '" opacity="' + n1((1 - m * 0.75) * 10) / 10 + '"/>';
        GR.slice(k * 9, k * 9 + 9).forEach(function (p, j) { var x = bx + 34 + p[0] * (bw - 68), yy = y + 14 + p[1] * (ch - 22), r = (p[2] - 0.5) * (A.H * 0.4) * m; yy = Math.max(by + 20, Math.min(by + bh - 18, yy + r)); o += '<ellipse cx="' + n1(x) + '" cy="' + n1(yy) + '" rx="15" ry="6" fill="' + a[1 + j % 2] + '" transform="rotate(' + n1(p[2] * 180) + ' ' + n1(x) + ' ' + n1(yy) + ')"/>'; }); return o;
      }
      function peindre() { var m = Math.min(1, tour / 3); co.innerHTML = pile.map(function (c, k) { return couche(c, k, m); }).join(''); }
      function ajoute(k) {
        if (phase) return; var c = L[k].id, mal = R.compost(pile, c); K.veille(cherche); te.forEach(function (m) { m.classList.remove('indice'); });
        if (mal) { errs++; K.sons.non(); K.secoue(te[k], 'coucou'); K.aide(e[mal]); te[1 - k].classList.add('indice'); return; }
        pile.push(c); K.sons.creuse(); K.cacher(); peindre();
        if (pile.length === n) { phase = 1; te.forEach(function (m) { m.style.display = 'none'; }); fo.style.display = ''; place(-Math.PI / 2); K.consigne(e.melanger); K.sons.etape(); }
      }
      function cherche() { return phase ? fo : te[R.compost(pile, 'brun') ? 1 : 0]; }
      var ray = bw * 0.33;
      function place(a) { pose(fo, cx + Math.cos(a) * ray, cy + Math.sin(a) * ray, A.debout ? 1.5 : 1.7); }
      te.forEach(function (m, k) {
        var q = L[k], dx = 0, dy = 0;
        suivre(m, { prend: function (p) { if (phase) return false; dx = q.x - p.x; dy = q.y - p.y; K.sons.prend(); }, bouge: function (p) { pose(m, p.x + dx, p.y + dy, t); }, lache: function (p, b, ok) { remet(k); if (!ok) return; var x = p.x + dx, y = p.y + dy; if (!b || x > bx - 40 && x < bx + bw + 40 && y > by - 80 && y < by + bh + 40) ajoute(k); } });
        clavier(m, function (c) { if (touche(c)) { ajoute(k); return true; } });
      });
      function tourne(a) { if (ang !== null) { var d = Math.atan2(Math.sin(a - ang), Math.cos(a - ang)); var av = Math.floor(tour * 2); tour += Math.abs(d) / (2 * Math.PI); if (Math.floor(tour * 2) > av) K.sons.creuse(); } ang = a; place(a); peindre(); if (tour >= 3 && phase === 1) { phase = 2; fo.style.display = 'none'; murir(); } }
      suivre(fo, { tout: true, prend: function () { if (phase !== 1) return false; ang = null; K.veille(cherche); }, bouge: function (p) { if (phase === 1) tourne(Math.atan2(p.y - cy, p.x - cx)); } });
      fo.setAttribute('tabindex', '0'); fo.setAttribute('role', 'button'); fo.setAttribute('aria-label', 'La fourche'); clavier(fo, function (k) { if (phase === 1 && (touche(k) || /^Arrow/.test(k))) { tourne((ang === null ? -Math.PI / 2 : ang) + 0.7); return true; } });
      function murir() {
        var terre = '<g class="terre"><rect x="' + (bx + 14) + '" y="' + n1(by + bh * 0.34) + '" width="' + (bw - 28) + '" height="' + n1(bh * 0.66 - 6) + '" rx="10" fill="#4f3220"/>'; GR.slice(0, 40).forEach(function (p) { terre += '<circle cx="' + n1(bx + 30 + p[0] * (bw - 60)) + '" cy="' + n1(by + bh * 0.4 + p[1] * bh * 0.52) + '" r="' + n1(3 + p[2] * 5) + '" fill="' + (p[2] > 0.5 ? '#6b4630' : '#38220f') + '"/>'; });
        [[0.3, 0.55], [0.62, 0.72], [0.45, 0.86]].forEach(function (v) { terre += '<path class="ver" d="M' + n1(bx + bw * v[0]) + ' ' + n1(by + bh * v[1]) + 'q12-16 24 0t24 0 20-4" stroke="#e08a86" stroke-width="10" fill="none" stroke-linecap="round"/>'; });
        co.classList.add('part'); $('.vers', g).innerHTML = terre + '<path d="M' + cx + ' ' + n1(by + bh * 0.35) + 'v-60" stroke="#4f9a52" stroke-width="9" stroke-linecap="round"/><path d="M' + cx + ' ' + n1(by + bh * 0.35 - 40) + 'c-34-2-48-20-48-40 28 0 48 14 48 40ZM' + cx + ' ' + n1(by + bh * 0.35 - 50) + 'c26-2 40-18 40-36-24 0-40 12-40 36Z" fill="#6fbb52"/></g>'; gagner(e.bravo, fini, errs);
      }
      K.veille(cherche);
      return { lire: function () { return { phase: phase, pile: pile.slice(), tas: L.map(function (q) { return { id: q.id, x: q.x, y: q.y }; }), bac: [cx, cy], ray: ray, tour: tour }; } };
    };

    /* ----- Le filtre : trois couches dans une bouteille renversée, puis l'eau sale ----- */
    MECA.filtrer = function (e, fini) {
      var A = ouvrir(nuit('#d8eef5', '#f6f0dc')), g = A.g, C = K.melange(e.couches), lieu = [null, null, null], errs = 0, verse = false, fait = false, s = '', D = A.debout, bw = 250, h3 = D ? Math.max(54, Math.min(92, (A.H - 440) / 3)) : 118, cx = D ? A.W * 0.66 : A.W * 0.5, haut = D ? 92 : 68, t = D ? 1.3 : Math.min(1.7, (A.W / 2 - 170) / 130);
      if (D) haut = Math.max(92, (A.H - 170 - h3 * 3 - 174) / 2); var vy = haut + h3 * 3 + 70, col = { gravier: '#a39c8e', sable: '#e8c98a', coton: '#ffffff' };
      var bac = C.map(function (c, i) { return D ? { x: A.W * (i + 0.5) / 3, y: A.H - 96 } : { x: A.W * 0.5 - bw / 2 - 64 * t - (i === 1 ? Math.max(0, Math.min(190, A.W * 0.5 - bw / 2 - 132 * t)) : 0), y: 96 + i * 190 }; }), cr = D ? { x: 104, y: haut + 60, t: 1.9 } : { x: A.W * 0.5 + bw / 2 + Math.min(200, A.W * 0.17), y: 210, t: 2.3 };
      function fente(k) { return { x: cx, y: haut + h3 * (k + 0.5) }; }
      s += '<path d="M' + (cx - bw / 2) + ' ' + (haut - 60) + 'V' + (haut + h3 * 3 - 20) + 'L' + (cx - 24) + ' ' + (haut + h3 * 3 + 30) + 'V' + (haut + h3 * 3 + 52) + 'H' + (cx + 24) + 'V' + (haut + h3 * 3 + 30) + 'L' + (cx + bw / 2) + ' ' + (haut + h3 * 3 - 20) + 'V' + (haut - 60) + '" fill="#ffffff" fill-opacity=".55" stroke="#7fa9bb" stroke-width="6" stroke-linejoin="round"/>';
      s += '<g class="fentes">'; for (var k = 0; k < 3; k++) s += '<g class="fente" data-k="' + k + '" tabindex="0" role="button" aria-label="Couche ' + (k + 1) + '"><rect class="vide" x="' + (cx - bw / 2 + 8) + '" y="' + (haut + h3 * k + 4) + '" width="' + (bw - 16) + '" height="' + (h3 - 8) + '" rx="8"/><rect x="' + (cx - bw / 2) + '" y="' + (haut + h3 * k) + '" width="' + bw + '" height="' + h3 + '" fill="transparent"/><g class="plein"></g></g>'; s += '</g><g class="eau-h"></g>';
      s += '<path d="M' + (cx - 62) + ' ' + vy + 'h124l-10 104h-104Z" fill="#fff" fill-opacity=".6" stroke="#7fa9bb" stroke-width="6" stroke-linejoin="round"/><g class="verre"></g>';
      C.forEach(function (c) { s += '<g class="matiere" data-id="' + c.id + '" tabindex="0" role="button" aria-label="' + c.nom + '"><circle class="halo" r="52"/>' + dessin(c.d) + texte(0, 46 + A.t * 0.8 / t, c.nom, A.t / t) + '<rect x="-56" y="-46" width="112" height="112" fill="transparent"/></g>'; });
      s += '<g class="cruche" tabindex="0" role="button" aria-label="Verser l’eau sale"><circle class="halo" r="56"/>' + dessin('cruche') + texte(0, 50 + A.t * 0.9 / cr.t, 'Verser', A.t / cr.t) + '<rect x="-50" y="-50" width="100" height="112" fill="transparent"/></g>'; g.innerHTML = s;
      var me = K.$$('.matiere', g), fe = K.$$('.fente', g), ce = $('.cruche', g), choisi = -1; pose(ce, cr.x, cr.y, cr.t);
      function range(i) { var k = lieu.indexOf(C[i].id); me[i].classList.toggle('mise', k >= 0); pose(me[i], bac[i].x, bac[i].y, t); }
      function grainsDe(id, k) { var y = haut + h3 * k + 4, x = cx - bw / 2 + 8, w = bw - 16, h = h3 - 8, o = '<rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="8" fill="' + col[id] + '"/>'; GR.slice(0, id === 'sable' ? 40 : id === 'gravier' ? 22 : 12).forEach(function (p, i) { var px = n1(x + 12 + p[0] * (w - 24)), py = n1(y + 10 + p[1] * (h - 20)); o += id === 'gravier' ? '<ellipse cx="' + px + '" cy="' + py + '" rx="12" ry="9" fill="' + ['#b8b2a5', '#6f6a62', '#8f8a80'][i % 3] + '"/>' : id === 'sable' ? '<circle cx="' + px + '" cy="' + py + '" r="2.600" fill="#c9a25c"/>' : '<circle cx="' + px + '" cy="' + py + '" r="13" fill="#fff" stroke="#dbe3ea" stroke-width="3"/>'; }); return o; }
      function peindre() { fe.forEach(function (f, k) { $('.plein', f).innerHTML = lieu[k] ? grainsDe(lieu[k], k) : ''; }); C.forEach(function (c, i) { range(i); }); }
      function met(i, k) { if (verse || fait) return; var id = C[i].id, av = lieu.indexOf(id), la = lieu[k]; if (av >= 0) lieu[av] = la; lieu[k] = id; K.sons.pop(); K.cacher(); vider(); choisir(-1); peindre(); K.veille(cherche); }
      function choisir(i) { choisi = i; me.forEach(function (m, j) { m.classList.toggle('choisi', j === i); }); }
      function vider() { $('.verre', g).innerHTML = ''; $('.eau-h', g).innerHTML = ''; }
      function visee(p) { if (Math.abs(p.x - cx) > bw / 2 + 40 || p.y < haut - 90 || p.y > haut + h3 * 3 + 60) return -1; return Math.max(0, Math.min(2, Math.floor((p.y - haut) / h3))); }
      function prise(el, i0, depart) {      // une matière, prise dans son tas ou dans la bouteille
        var dx = 0, dy = 0, i = -1;
        suivre(el, { prend: function (p) { i = i0(); if (verse || fait || i < 0) return false; var d = depart(i); dx = d.x - p.x; dy = d.y - p.y; g.appendChild(me[i]); K.sons.prend(); }, bouge: function (p) { me[i].classList.remove('mise'); pose(me[i], p.x + dx, p.y + dy, t); var v = visee({ x: p.x + dx, y: p.y + dy }); fe.forEach(function (f, k) { f.classList.toggle('vise', k === v); }); },
          lache: function (p, b, ok) { fe.forEach(function (f) { f.classList.remove('vise'); }); if (!b) { if (el.classList.contains('matiere')) { var l = lieu.indexOf(null); if (lieu.indexOf(C[i].id) < 0 && choisi < 0 && l >= 0) { choisir(i); } else choisir(choisi === i ? -1 : i); } range(i); return; } var v = ok ? visee({ x: p.x + dx, y: p.y + dy }) : -1; if (v >= 0) met(i, v); else { var a = lieu.indexOf(C[i].id); if (ok && a >= 0) { lieu[a] = null; vider(); } peindre(); } } });
      }
      me.forEach(function (m, i) { prise(m, function () { return i; }, function () { return bac[i]; }); clavier(m, function (k) { if (touche(k)) { choisir(i); return true; } }); });
      fe.forEach(function (f, k) { prise(f, function () { return lieu[k] ? C.findIndex(function (c) { return c.id === lieu[k]; }) : -1; }, function () { return fente(k); }); f.addEventListener('click', function () { if (choisi >= 0) met(choisi, k); }); clavier(f, function (t2) { if (touche(t2) && choisi >= 0) { met(choisi, k); return true; } }); });
      function cherche() { var i = C.findIndex(function (c) { return lieu.indexOf(c.id) < 0; }); return i >= 0 ? me[i] : ce; }
      function verser() {
        if (verse || fait) return; var mal = R.filtre(lieu); K.veille(cherche); if (mal === 'vide') { K.sons.clic(); K.aide(e.vide); return; }
        verse = true; K.cacher(); K.sons.eau(); ce.classList.add('penche'); pose(ce, D ? cx - bw / 2 - 20 : cx + bw / 2 + 40, Math.max(70, haut - 50), cr.t * 0.8, D ? 50 : -50);
        $('.eau-h', g).innerHTML = '<rect class="coule" x="' + (cx - bw / 2 + 6) + '" y="' + (haut - 44) + '" width="' + (bw - 12) + '" height="' + (mal === 'bouche' ? 46 : 20) + '" fill="#8a7148"/>' + [0, 1, 2, 3].map(function (i) { return '<ellipse cx="' + (cx - 60 + i * 38) + '" cy="' + (haut - 12 + i % 2 * 4) + '" rx="9" ry="6" fill="' + (i % 2 ? '#6f9a3e' : '#4f3c22') + '"/>'; }).join('') + (mal === 'bouche' ? '' : '<path class="filet" d="M' + cx + ' ' + (haut + h3 * 3 + 52) + 'V' + (vy + 90) + '" stroke="' + (mal ? '#b59a62' : '#7cc3e6') + '" stroke-width="9" stroke-linecap="round" stroke-dasharray="4 16"/>');
        var h = mal === 'bouche' ? 12 : 64, y = vy + 98 - h; K.apres(function () {
          var v = '<path d="M' + n1(cx - 54 + (h < 20 ? -1 : 0)) + ' ' + y + 'h108l' + n1(-h * 0.09) + ' ' + h + 'h-' + n1(108 - h * 0.18) + 'Z" fill="' + (mal ? '#a98f58' : '#9fdcf5') + '"/>'; if (mal === 'sable') GR.slice(0, 30).forEach(function (p) { v += '<circle cx="' + n1(cx - 42 + p[0] * 84) + '" cy="' + n1(y + 30 + p[1] * (h - 34)) + '" r="3" fill="#7a5a26"/>'; }); if (!mal) v += '<path d="M' + (cx - 34) + ' ' + (y + 16) + 'v26" stroke="#fff" stroke-width="6" stroke-linecap="round"/>';
          $('.verre', g).innerHTML = v; $('.eau-h', g).querySelectorAll('.filet').forEach(function (x) { x.remove(); });
        }, K.calme() ? 100 : 900);
        K.apres(function () { verse = false; ce.classList.remove('penche'); pose(ce, cr.x, cr.y, cr.t); if (!mal) { fait = true; gagner(e.bravo, fini, errs); } else { errs++; K.sons.non(); K.aide(e[mal]); } }, K.calme() ? 200 : 1700);
      }
      suivre(ce, { prend: function () { return !verse && !fait; }, bouge: function () { }, lache: function (p, b, ok) { if (ok) verser(); } }); clavier(ce, function (k) { if (touche(k)) { verser(); return true; } });
      peindre(); K.veille(cherche);
      return { lire: function () { return { verse: verse, lieu: lieu.slice(), fentes: [0, 1, 2].map(function (k) { var f = fente(k); return [f.x, f.y]; }), bac: C.map(function (c, i) { return { id: c.id, x: bac[i].x, y: bac[i].y }; }), cruche: [cr.x, cr.y] }; } };
    };

    /* ----- Le panneau solaire : on l'incline, l'aiguille dit ce qu'il reçoit ----- */
    MECA.panneau = function (e, fini) {
      var A = ouvrir(nuit('#8fd0f2', '#eaf6e2')), g = A.g, S = e.soleils, face = e.fixe ? 50 : S[0] > 0 ? -35 : 40, D = A.debout, cx = D ? A.W / 2 : A.W * 0.4, sol = D ? A.H * 0.66 : A.H - 70, cy = sol - 110, ray = D ? Math.min(cy - 60, 300) : Math.min(cy - 52, 420), L = 150, errs = 0, lachers = 0, fait = false, vu = null, s = '', rs = D ? 250 / Math.sin(58 * Math.PI / 180) : Math.min(ray * 1.5, cx - 60) / Math.sin(58 * Math.PI / 180);
      function so(a) { var r = a * Math.PI / 180; return { x: cx + Math.sin(r) * Math.min(rs, 420), y: cy - Math.cos(r) * ray }; }
      function vrai(a) { var p = so(a); return Math.atan2(p.x - cx, cy - p.y) * 180 / Math.PI; }      // l'angle tel qu'on le voit sur le dessin
      var V = S.map(vrai), best = R.meilleur(V);
      s += '<rect y="' + sol + '" width="' + A.W + '" height="' + (A.H - sol) + '" fill="#8cc66c"/>' + (e.fixe ? '<path d="M' + (cx - 190) + ' ' + sol + 'v-46L' + cx + ' ' + (cy + 30) + 'l190 ' + (sol - 46 - cy - 30) + 'v46Z" fill="#b5533c"/>' : '<path d="M' + (cx - 46) + ' ' + sol + 'L' + cx + ' ' + cy + 'l46 ' + (sol - cy) + 'Z" fill="#6d7782"/>') + '<g class="rayons"></g>';
      S.forEach(function (a, i) { var p = so(a); s += '<g class="astre" transform="translate(' + n1(p.x) + ' ' + n1(p.y) + ') scale(' + (S.length > 1 ? 0.62 : 0.9) + ')">' + dessin('soleil') + '</g>' + (S.length > 1 ? texte(p.x + A.t * [0, -0.8, 1.3][i], p.y + A.t * 1.9, ['matin', 'midi', 'après-midi'][i], A.t * 0.9) : ''); });
      s += '<g class="panneau" tabindex="0" role="slider" aria-label="Le panneau solaire" aria-valuemin="-80" aria-valuemax="80"><rect x="' + -L + '" y="-13" width="' + 2 * L + '" height="26" rx="6" fill="#1f3f73" stroke="#c8d2da" stroke-width="5"/><path d="M-100-11v22M-50-11v22M0-11v22M50-11v22M100-11v22" stroke="#6d9fe0" stroke-width="3"/><path class="face" d="M0-16v-62M-12-64l12-16 12 16" stroke="#1d3a36" stroke-width="6" fill="none" stroke-linecap="round" stroke-linejoin="round" stroke-dasharray="1"/><circle cx="' + -L + '" cy="0" r="27" fill="#fff" stroke="#1d3a36" stroke-width="6"/><circle cx="' + L + '" cy="0" r="27" fill="#fff" stroke="#1d3a36" stroke-width="6"/><g fill="none" stroke="#1d3a36" stroke-width="5" stroke-linecap="round" stroke-linejoin="round"><path d="M' + (-L - 8) + '-4l8-9 8 9M' + (-L - 8) + ' 4l8 9 8-9M' + (L - 8) + '-4l8-9 8 9M' + (L - 8) + ' 4l8 9 8-9"/></g><rect x="' + (-L - 40) + '" y="-80" width="' + (2 * L + 80) + '" height="160" fill="transparent"/></g>';
      var jx = D ? 30 : A.W * 0.74, jy = D ? A.H * 0.74 : 70, jw = D ? A.W - 60 : A.W * 0.24, lg = D ? Math.min(66, (A.H - jy - 20) / S.length - 6) : 110; s += '<g class="cadrans"></g>'; g.innerHTML = s;
      var pa = $('.panneau', g), ry = $('.rayons', g), cd = $('.cadrans', g), ga = null;
      function peindre() {
        pose(pa, cx, cy, 1, face); pa.setAttribute('aria-valuenow', Math.round(face)); var o = '';
        S.forEach(function (a, i) { var p = so(a), v = R.recu(V[i], face), w = face * Math.PI / 180; if (v > 0) for (var k = -2; k <= 2; k++) { var qx = cx + Math.cos(w) * k * 60, qy = cy + Math.sin(w) * k * 60, ux = p.x - cx, uy = p.y - cy, d = Math.hypot(ux, uy), z = Math.max(0, d - 62); if (S.length > 1 && k % 2) continue; o += '<path d="M' + n1(qx + ux / d * z) + ' ' + n1(qy + uy / d * z) + 'L' + n1(qx + ux / d * 18) + ' ' + n1(qy + uy / d * 18) + '" stroke="#ffb52e" stroke-width="' + (S.length > 1 ? 4 : 6) + '" stroke-linecap="round" stroke-dasharray="18 12"/>'; } }); ry.innerHTML = o;
        var l = e.fixe ? [Math.round(R.total(V, face))] : [Math.round(R.recu(V[0], face))], mx = e.fixe ? 300 : 100; o = '';
        var t = A.t * 1.05, y = jy + t, cache = e.fixe && vu === null && !fait; o += '<rect x="' + (jx - 14) + '" y="' + (jy - 12) + '" width="' + (jw + 28) + '" height="' + n1(t * 3.4 + 54) + '" rx="18" fill="#fffaf0" stroke="#1d3a36" stroke-width="5"/>' + texte(jx + jw / 2, y, e.fixe ? 'Énergie de la journée' : 'Énergie reçue', Math.min(t, jw / 11)) + '<rect x="' + jx + '" y="' + n1(y + 16) + '" width="' + jw + '" height="30" rx="15" fill="#e2dcc6"/><rect x="' + jx + '" y="' + n1(y + 16) + '" width="' + n1(jw * l[0] / mx) + '" height="30" rx="15" fill="' + (R.panneau(V, face) ? '#3fa66a' : '#ffb52e') + '"/>' + texte(jx + jw / 2, y + 46 + t * 1.15, l[0] + ' sur ' + mx, t * 1.1); cd.innerHTML = o;
      }
      function regle(a) { face = Math.max(-80, Math.min(80, a)); peindre(); }
      function juge() { K.veille(cherche); if (fait) return; if (R.panneau(V, face)) { fait = true; peindre(); gagner(e.bravo, fini, errs); return; } lachers++; if (lachers % 3 === 0) { errs++; K.aide(e.aide); } }      // on cherche en bougeant : seul le troisième essai compte comme une erreur
      function cherche() { return pa; }
      suivre(pa, { prend: function (p) { if (fait) return false; ga = Math.atan2(p.y - cy, p.x - cx); K.sons.prend(); }, bouge: function (p) { var a = Math.atan2(p.y - cy, p.x - cx), d = Math.atan2(Math.sin(a - ga), Math.cos(a - ga)); ga = a; if (Math.hypot(p.x - cx, p.y - cy) > 30) regle(face + d * 180 / Math.PI); }, lache: function (p, b, ok) { K.cacher(); if (b && ok) juge(); } });
      clavier(pa, function (k) { var d = /^Arrow(Right|Down)/.test(k) ? 2 : /^Arrow(Left|Up)/.test(k) ? -2 : 0; if (d && !fait) { regle(face + d); return true; } if (touche(k)) { juge(); return true; } });
      peindre(); K.veille(cherche);
      return { lire: function () { return { face: face, but: best.angle, pivot: [cx, cy], L: L }; } };
    };

    /* ----- La réserve : remplir à midi juste ce qu'il faut pour le soir, avec ce qui se perd ----- */
    MECA.reserve = function (e, fini) {
      var A = ouvrir(nuit('#cfe6f5', '#f6ead0'), 'Voir le soir'), g = A.g, D = A.debout, b = K.melange(e.besoins)[0], bon = R.reserve(e.rend, b), max = 12, mis = 0, errs = 0, fait = false, vu = false, s = '', W3 = A.W / 3, CO = { lac: '#4fb0dc', batterie: '#6fbb52', hydrogene: '#b48ae0' }[e.quoi];
      K.consigne(e.consigne.replace('{b}', b)); b = +b;
      var cu = D ? { x: A.W / 2 - 115, y: A.H * 0.36, w: 230, h: A.H * 0.36 } : { x: A.W / 2 - 130, y: 120, w: 260, h: 400 }, pas = (cu.h - 16) / max, bl = D ? 34 : Math.min(40, (W3 - 70) / 4);
      var mi = D ? { x: 24, y: 66 } : { x: (W3 - 4 * bl) / 2, y: 190 }, so = D ? { x: 24, y: A.H * 0.8 } : { x: A.W - W3 + (W3 - 4 * bl) / 2, y: 190 }, parL = D ? 12 : 4; if (D) bl = (A.W - 48) / 12;
      function place(o, i) { return { x: o.x + (i % parL) * bl, y: o.y + Math.floor(i / parL) * bl }; }
      s += (D ? texte(A.W / 2, 46, 'À midi, en trop : 12 blocs', A.t) + texte(A.W / 2, so.y - 20, 'Le soir, il en faut : ' + b, A.t) : texte(W3 / 2, 110, 'À midi, en trop', A.t) + texte(W3 / 2, 110 + A.t * 1.15, '12 blocs', A.t) + texte(A.W - W3 / 2, 110, 'Le soir, il en faut', A.t) + texte(A.W - W3 / 2, 110 + A.t * 1.15, b + ' blocs', A.t));
      s += '<g class="trop"></g><g class="soir"></g><g class="cuve" tabindex="0" role="slider" aria-valuemin="0" aria-valuemax="' + max + '" aria-label="La réserve">' + texte(cu.x + cu.w / 2, cu.y - 46 + (D ? 20 : 0), { lac: 'Le lac', batterie: 'La batterie', hydrogene: 'L’hydrogène' }[e.quoi], A.t * 1.1) + (e.quoi === 'batterie' ? '<rect x="' + (cu.x + cu.w / 2 - 34) + '" y="' + (cu.y - 20) + '" width="68" height="22" rx="6" fill="#33414d"/>' : e.quoi === 'hydrogene' ? '<path d="M' + (cu.x + cu.w / 2) + ' ' + (cu.y - 2) + 'v-16" stroke="#33414d" stroke-width="16" stroke-linecap="round"/>' : '') +
        '<rect x="' + cu.x + '" y="' + cu.y + '" width="' + cu.w + '" height="' + cu.h + '" rx="' + { lac: 14, batterie: 20, hydrogene: 60 }[e.quoi] + '" fill="#fff" fill-opacity=".7" stroke="#33414d" stroke-width="8"/><g class="niveau"></g><g class="poignee-r"></g><rect x="' + (cu.x - 30) + '" y="' + (cu.y - 20) + '" width="' + (cu.w + 60) + '" height="' + (cu.h + 40) + '" fill="transparent"/></g>'; g.innerHTML = s;
      var ce = $('.cuve', g), bouton = A.bouton;
      function bloc(p, c, cls) { return '<g class="' + (cls || '') + '"><rect x="' + n1(p.x + 2) + '" y="' + n1(p.y + 2) + '" width="' + n1(bl - 4) + '" height="' + n1(bl - 4) + '" rx="6" fill="' + c + '" stroke="#1d3a36" stroke-width="2.500"/></g>'; }
      function peindre() {
        var o = '', i, rendu = Math.floor(mis * e.rend[0] / e.rend[1] + 1e-9), y = cu.y + cu.h - 8 - mis * pas;
        for (i = 0; i < max; i++) o += bloc(place(mi, i), i < max - mis ? '#ffcf4a' : 'none'); $('.trop', g).innerHTML = o; o = '';
        for (i = 0; i < Math.max(b, vu ? rendu : 0); i++) o += bloc(place(so, i), vu && i < rendu ? i < b ? '#ffcf4a' : '#f0705a' : 'none'); $('.soir', g).innerHTML = o; o = '<g clip-path="inset(0 round 8px)">';
        for (i = 0; i < mis; i++) o += '<rect x="' + (cu.x + 10) + '" y="' + n1(cu.y + cu.h - 8 - (i + 1) * pas + 1.500) + '" width="' + (cu.w - 20) + '" height="' + n1(pas - 3) + '" rx="' + (e.quoi === 'hydrogene' && (i === 0 || i === max - 1) ? 14 : 5) + '" fill="' + CO + '"/>'; $('.niveau', g).innerHTML = o + '</g>';
        $('.poignee-r', g).innerHTML = '<rect x="' + (cu.x - 16) + '" y="' + n1(y - 21) + '" width="' + (cu.w + 32) + '" height="42" rx="21" fill="#fff" stroke="#1d3a36" stroke-width="6"/>' + texte(cu.x + cu.w / 2, y + A.t * 0.34, mis + (mis > 1 ? ' blocs' : ' bloc'), Math.min(A.t, 32)); ce.setAttribute('aria-valuenow', mis); bouton.disabled = !mis;
      }
      function regle(y) { var v = Math.max(0, Math.min(max, Math.round((cu.y + cu.h - 8 - y) / pas))); if (v !== mis) { mis = v; vu = false; K.sons.clic(); peindre(); } }
      suivre(ce, { tout: true, prend: function (p) { if (fait) return false; K.veille(cherche); regle(p.y); }, bouge: function (p) { regle(p.y); }, lache: function () { K.cacher(); } });      // l'aide s'efface quand le doigt se lève : plus tôt, le dessin changerait de taille sous lui
      clavier(ce, function (k) { var d = /^Arrow(Up|Right)/.test(k) ? 1 : /^Arrow(Down|Left)/.test(k) ? -1 : 0; if (d && !fait) { regle(cu.y + cu.h - 8 - (mis + d) * pas); return true; } });
      function cherche() { return mis ? bouton : ce; }
      bouton.addEventListener('click', function () {
        if (fait || bouton.disabled) return; vu = true; peindre(); K.veille(cherche); var rendu = Math.floor(mis * e.rend[0] / e.rend[1] + 1e-9), c = e.rend[0] + ' bloc' + (e.rend[0] > 1 ? 's' : '') + ' sur ' + e.rend[1];
        if (mis === bon) { fait = true; bouton.hidden = true; gagner('Oui ! ' + mis + ' blocs gardés, ' + b + ' retrouvés le soir, et ' + (mis - b) + ' perdu' + (mis - b > 1 ? 's' : '') + ' en route.', fini, errs); return; }
        errs++; K.sons.non(); K.aide(mis < bon ? 'La réserve rend ' + c + ' : le soir, il manque du courant. Il faut en garder plus.' : 'C’est trop : il reste du courant pour rien, et il aurait pu servir à midi. La réserve rend ' + c + '.');
      });
      peindre(); K.veille(cherche);
      return { lire: function () { return { bon: bon, mis: mis, x: cu.x + cu.w / 2, y: cu.y + cu.h - 8 - mis * pas, va: cu.y + cu.h - 8 - bon * pas, faux: cu.y + cu.h - 8 - (bon === max ? max - 1 : bon + 1) * pas, peu: cu.y + cu.h - 8 - Math.max(1, bon - 1) * pas }; } };
    };

    // pour le robot d'essai : où est ce point du dessin, sur l'écran ?
    MECA.ecran = function (x, y) { var m = actuelle.svg.getScreenCTM(), p = actuelle.svg.createSVGPoint(); p.x = x; p.y = y; p = p.matrixTransform(m); return { x: p.x, y: p.y }; };
    return MECA;
  };
})();
