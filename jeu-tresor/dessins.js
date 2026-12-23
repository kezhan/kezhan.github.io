// La carte au trésor : tous les dessins, en SVG écrit à la main. Rien n'est chargé d'ailleurs.
// Sauf mention contraire, chaque dessin tient dans un cadre de 100 x 100.
(function (racine) {
  'use strict';
  function svg(d, vb, cls) { return '<svg' + (cls ? ' class="' + cls + '"' : '') + ' viewBox="' + (vb || '0 0 100 100') + '" aria-hidden="true">' + d + '</svg>'; }
  function etoile(cx, cy, R, r) {
    var p = [], i, a, k;
    for (i = 0; i < 10; i++) { a = Math.PI * i / 5 - Math.PI / 2; k = i % 2 ? r : R; p.push((cx + k * Math.cos(a)).toFixed(1) + ',' + (cy + k * Math.sin(a)).toFixed(1)); }
    return p.join(' ');
  }

  // ---------- Pistache, le perroquet qui lit les cartes ----------
  function perroquet() {
    return '<svg viewBox="0 0 120 120" aria-hidden="true">' +
      '<path d="M78 100c10 2 20 10 22 18l-22-4z" fill="#e2574c"/><path d="M80 96c12-2 24 2 30 10l-28 2z" fill="#f4b72b"/>' +
      '<path class="aile" d="M32 66c-16 6-22 24-16 36 12-6 20-14 24-26z" fill="#1f8a5b"/>' +
      '<ellipse cx="60" cy="82" rx="29" ry="31" fill="#35b36f"/><ellipse cx="60" cy="90" rx="17" ry="20" fill="#ffe08a"/>' +
      '<path d="M88 66c14 8 18 24 12 34-10-6-16-14-18-26z" fill="#1f8a5b"/>' +
      '<path d="M49 112v6m-5 0h10M71 112v6m-5 0h10" stroke="#f08a24" stroke-width="4" stroke-linecap="round" fill="none"/>' +
      '<circle cx="60" cy="48" r="27" fill="#35b36f"/><ellipse cx="42" cy="56" rx="6" ry="4" fill="#ff9f8a" opacity=".7"/><ellipse cx="78" cy="56" rx="6" ry="4" fill="#ff9f8a" opacity=".7"/>' +
      '<path d="M51 52c0-9 18-9 18 0 0 10-4 17-9 19-5-2-9-9-9-19z" fill="#f08a24"/><path d="M52 56c5 3 11 3 16 0" fill="none" stroke="#b9590f" stroke-width="2.2" stroke-linecap="round"/>' +
      '<g class="oeil"><circle cx="45" cy="43" r="8" fill="#fff"/><circle cx="46.5" cy="44" r="4" fill="#22304a"/><circle cx="48" cy="42.4" r="1.4" fill="#fff"/></g>' +
      '<g class="oeil"><circle cx="75" cy="43" r="8" fill="#fff"/><circle cx="73.5" cy="44" r="4" fill="#22304a"/><circle cx="75" cy="42.4" r="1.4" fill="#fff"/></g>' +
      '<ellipse cx="60" cy="28" rx="37" ry="7.5" fill="#c9a66b"/><path d="M36 27c0-24 48-24 48 0z" fill="#e3c78f"/><path d="M36.4 22.5c14 4.5 33 4.5 47.2 0l.4 4.5c-14 4.5-34 4.5-48 0z" fill="#8a5a2b"/>' +
      '</svg>';
  }

  // ---------- Lison, l'exploratrice : le pion qui se promène sur les cartes ----------
  function lison() {
    return svg('<circle cx="50" cy="52" r="44" fill="#fff"/><circle cx="50" cy="52" r="38" fill="#2aa7b8"/>' +
      '<path d="M22 80c6-16 50-16 56 0a38 38 0 0 1-56 0z" fill="#e2574c"/>' +
      '<path d="M27 56c-4-14 4-24 10-26h26c6 2 14 12 10 26l-4 10H31z" fill="#5a3a22"/>' +
      '<circle cx="50" cy="54" r="19" fill="#f6c9a0"/><circle cx="42.5" cy="55" r="2.8" fill="#22304a"/><circle cx="57.5" cy="55" r="2.8" fill="#22304a"/>' +
      '<path d="M43 63q7 6 14 0" fill="none" stroke="#a24a32" stroke-width="2.6" stroke-linecap="round"/><ellipse cx="37" cy="61" rx="4" ry="2.6" fill="#f08a7a" opacity=".6"/><ellipse cx="63" cy="61" rx="4" ry="2.6" fill="#f08a7a" opacity=".6"/>' +
      '<ellipse cx="50" cy="37" rx="31" ry="6.5" fill="#c9a66b"/><path d="M30 36c0-21 40-21 40 0z" fill="#e3c78f"/><path d="M30.4 32c12 4 27 4 39.2 0l.4 4c-12 4-28 4-40 0z" fill="#8a5a2b"/>');
  }

  // ---------- le décor : la mer des Mille-Sables ----------
  function decor() {
    var s = '<svg viewBox="0 0 1200 700" preserveAspectRatio="xMidYMid slice"><defs>' +
      '<linearGradient id="tCiel" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#7fd3ea"/><stop offset="1" stop-color="#d8f4f2"/></linearGradient>' +
      '<linearGradient id="tMer" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="#27b3c4"/><stop offset="1" stop-color="#0f6f8c"/></linearGradient>' +
      '<radialGradient id="tSoleil"><stop offset="0" stop-color="#fff6c4"/><stop offset=".35" stop-color="#ffe98f" stop-opacity=".9"/><stop offset="1" stop-color="#ffe98f" stop-opacity="0"/></radialGradient></defs>' +
      '<rect width="1200" height="300" fill="url(#tCiel)"/><circle cx="960" cy="120" r="170" fill="url(#tSoleil)"/><circle cx="960" cy="120" r="52" fill="#fff3b0"/>' +
      '<g class="nuages" fill="#fff" opacity=".9"><g class="n1"><ellipse cx="200" cy="110" rx="90" ry="24"/><ellipse cx="170" cy="94" rx="44" ry="26"/><ellipse cx="236" cy="88" rx="54" ry="30"/></g>' +
      '<g class="n2"><ellipse cx="640" cy="70" rx="66" ry="18"/><ellipse cx="616" cy="58" rx="34" ry="20"/><ellipse cx="664" cy="54" rx="40" ry="22"/></g></g>' +
      '<rect y="280" width="1200" height="420" fill="url(#tMer)"/>' +
      // une île lointaine et son volcan endormi
      '<g transform="translate(120 228)"><path d="M0 60c40-10 60-58 96-58s40 40 70 44 60 4 90 14z" fill="#3f9c8f"/><path d="M-20 62c60-14 260-14 300 0z" fill="#f3dfae"/></g>' +
      '<g transform="translate(700 252)"><path d="M0 34c30-6 50-30 76-30s40 22 70 30z" fill="#57b08a"/><path d="M-14 36c50-10 150-10 180 0z" fill="#f3dfae"/>' +
      '<path d="M70 6c-2-16 2-26 8-34" stroke="#8a5a2b" stroke-width="5" fill="none" stroke-linecap="round"/><path d="M78-28c-12-8-24-4-30 4 10-2 20 0 30-4zM78-28c12-8 24-4 30 4-10-2-20 0-30-4zM78-28c-4-12 2-20 10-24 0 8-4 16-10 24z" fill="#2e9e5b"/></g>';
    var y, x, i = 0;
    for (y = 330; y < 700; y += 62) for (x = (i++ % 2) * 90 - 40; x < 1240; x += 180) s += '<path class="vague" d="M' + x + ' ' + y + 'q15-12 30 0t30 0 30 0" fill="none" stroke="#fff" stroke-width="' + (3 + (y - 330) / 120) + '" stroke-linecap="round" opacity="' + (0.16 + (y - 330) / 2400) + '"/>';
    return s + '</svg>';
  }

  // ---------- les objets du camp : vus de face, puis vus d'en haut ----------
  var palmeDessus = '', k;
  for (k = 0; k < 7; k++) palmeDessus += '<g transform="rotate(' + (k * 51.4) + ' 50 50)"><path d="M50 50C40 36 42 16 50 4c8 12 10 32 0 46z" fill="' + (k % 2 ? '#2e9e5b' : '#3bb36a') + '"/><path d="M50 48V10" stroke="#1f7a43" stroke-width="2"/></g>';
  var pierres = '';
  for (k = 0; k < 9; k++) pierres += '<circle cx="' + (50 + 34 * Math.cos(k * 0.698)).toFixed(1) + '" cy="' + (50 + 34 * Math.sin(k * 0.698)).toFixed(1) + '" r="10.5" fill="' + (k % 2 ? '#9aa3ad' : '#b3bbc4') + '"/>';

  var OBJETS = {
    tente: {
      face: '<path d="M50 16 6 88h88z" fill="#e2574c"/><path d="M50 16 30 88h40z" fill="#f6e7c8"/><path d="M50 44 41 88h18z" fill="#5a3a22"/><path d="M50 6v12" stroke="#7a4b2c" stroke-width="4" stroke-linecap="round"/><path d="M51 6l15 5-15 5z" fill="#f4b72b"/>',
      dessus: '<path d="M8 12l12 10M92 12 80 22M8 88l12-10M92 88 80 78" stroke="#7a4b2c" stroke-width="3" stroke-linecap="round"/><rect x="16" y="18" width="68" height="64" rx="4" fill="#e2574c"/><rect x="16" y="18" width="34" height="64" rx="4" fill="#c9443b"/><path d="M50 18v64" stroke="#f6e7c8" stroke-width="6"/><circle cx="50" cy="16" r="5" fill="#f4b72b"/>'
    },
    palmier: {
      face: '<path d="M44 92c2-28 3-42 8-56" stroke="#8a5a2b" stroke-width="10" fill="none" stroke-linecap="round"/><path d="M41 78h9M42 64h9M44 50h9" stroke="#6b4226" stroke-width="3" stroke-linecap="round"/>' +
        '<path d="M52 36C38 22 20 22 8 34c16-4 30-2 44 2zM52 36c14-14 32-14 44-2-16-4-30-2-44 2zM52 36C44 20 30 10 14 12c14 4 26 12 38 24zM52 36c8-16 22-26 38-24-14 4-26 12-38 24zM52 36c-4-12 0-24 6-30 2 10 0 20-6 30z" fill="#2e9e5b"/><circle cx="48" cy="40" r="5" fill="#6b4226"/><circle cx="57" cy="41" r="5" fill="#7a4b2c"/>',
      dessus: palmeDessus + '<circle cx="50" cy="50" r="7" fill="#8a5a2b"/>'
    },
    tonneau: {
      face: '<path d="M26 14h48c9 23 9 49 0 72H26c-9-23-9-49 0-72z" fill="#b5763a"/><path d="M38 14c-5 23-5 49 0 72M50 14v72M62 14c5 23 5 49 0 72" stroke="#8f5a28" stroke-width="2.5" fill="none"/><path d="M21.5 32h57M21.5 68h57" stroke="#5c4632" stroke-width="7"/><ellipse cx="50" cy="14" rx="24" ry="4" fill="#8f5a28"/>',
      dessus: '<circle cx="50" cy="50" r="40" fill="#5c4632"/><circle cx="50" cy="50" r="33" fill="#b5763a"/><path d="M36 20v60M50 17v66M64 20v60" stroke="#8f5a28" stroke-width="2.5"/><circle cx="50" cy="50" r="24" fill="none" stroke="#8f5a28" stroke-width="3"/><circle cx="60" cy="42" r="4.5" fill="#5c4632"/>'
    },
    barque: {
      face: '<path d="M6 46h88c-4 24-16 34-30 34H36C22 80 10 70 6 46z" fill="#3f8fc4"/><path d="M6 46h88l-2 9H8z" fill="#f6e7c8"/><path d="M30 46 62 14" stroke="#7a4b2c" stroke-width="5" stroke-linecap="round"/><ellipse cx="65" cy="12" rx="7" ry="11" transform="rotate(45 65 12)" fill="#a8703a"/>',
      dessus: '<path d="M50 4c24 18 28 62 14 90H36C22 66 26 22 50 4z" fill="#3f8fc4"/><path d="M50 16c16 16 19 46 9 70H41C31 62 34 32 50 16z" fill="#f6e7c8"/><path d="M33 44h34M33 66h34" stroke="#a8703a" stroke-width="8"/>'
    },
    feu: {
      face: '<path d="M14 88 78 70M86 88 22 70" stroke="#7a4b2c" stroke-width="11" stroke-linecap="round"/><path d="M50 10c4 18 26 28 26 48a26 26 0 0 1-52 0c0-10 6-18 12-24 2 8 6 12 8 12-2-12 0-26 6-36z" fill="#f08a24"/><path d="M50 46c2 8 12 14 12 22a12 12 0 0 1-24 0c0-8 10-12 12-22z" fill="#ffe08a"/>',
      dessus: pierres + '<circle cx="50" cy="50" r="22" fill="#5a4636"/><polygon points="' + etoile(50, 50, 21, 10) + '" fill="#f08a24"/><circle cx="50" cy="50" r="8" fill="#ffe08a"/>'
    },
    rocher: {
      face: '<path d="M10 86c-6-22 4-46 22-54 12-14 34-12 42 2 16 8 22 32 16 52z" fill="#9aa3ad"/><path d="M32 32c-2 14 2 26 12 34M74 34c-6 8-8 20-4 32" stroke="#7b848e" stroke-width="3.5" fill="none" stroke-linecap="round"/><path d="M12 80c10-6 22-4 30 6z" fill="#57b08a"/>',
      dessus: '<path d="M16 44c-4-18 12-34 32-34 22-2 40 12 40 32 4 22-10 42-34 42-24 2-38-16-38-40z" fill="#9aa3ad"/><path d="M34 26c8 8 10 20 6 32M62 20c-4 14 2 28 14 36M40 58c10 2 20 8 24 18" stroke="#7b848e" stroke-width="3.5" fill="none" stroke-linecap="round"/><path d="M22 60c6 0 12 6 12 14-8-2-12-8-12-14z" fill="#57b08a"/>'
    },
    coffre: {
      face: '<path d="M10 48c0-22 16-30 40-30s40 8 40 30z" fill="#a8703a"/><rect x="10" y="48" width="80" height="40" rx="4" fill="#8a5a2b"/><path d="M27 21v67M73 21v67" stroke="#f4b72b" stroke-width="8"/><path d="M10 48h80" stroke="#5c3b1c" stroke-width="4"/><rect x="41" y="41" width="18" height="20" rx="4" fill="#f4b72b"/><circle cx="50" cy="50" r="3.4" fill="#5c3b1c"/>',
      dessus: '<rect x="10" y="22" width="80" height="56" rx="8" fill="#a8703a"/><path d="M27 22v56M73 22v56" stroke="#f4b72b" stroke-width="8"/><path d="M10 50h80" stroke="#8a5a2b" stroke-width="3"/><rect x="42" y="72" width="16" height="10" rx="3" fill="#f4b72b"/>'
    },
    table: {
      face: '<rect x="15" y="50" width="9" height="38" fill="#a8703a"/><rect x="76" y="50" width="9" height="38" fill="#a8703a"/><rect x="6" y="40" width="88" height="11" rx="3" fill="#d9a05a"/><path d="M6 48h88" stroke="#a8703a" stroke-width="3"/>',
      dessus: '<rect x="8" y="20" width="84" height="60" rx="5" fill="#d9a05a"/><path d="M8 35h84M8 50h84M8 65h84" stroke="#b9823f" stroke-width="2.5"/><circle cx="16" cy="27" r="2.5" fill="#a8703a"/><circle cx="84" cy="27" r="2.5" fill="#a8703a"/><circle cx="16" cy="73" r="2.5" fill="#a8703a"/><circle cx="84" cy="73" r="2.5" fill="#a8703a"/>'
    },
    puits: {
      face: '<path d="M26 14v44M74 14v44" stroke="#7a4b2c" stroke-width="7" stroke-linecap="round"/><path d="M20 16h60" stroke="#7a4b2c" stroke-width="7" stroke-linecap="round"/><path d="M50 16v20" stroke="#c9a66b" stroke-width="3"/><path d="M43 36h14l-2 14H45z" fill="#8a5a2b"/>' +
        '<rect x="14" y="56" width="72" height="32" rx="4" fill="#9aa3ad"/><path d="M14 67h72M14 78h72M32 56v11M56 56v11M70 67v11M44 67v11M24 78v10M60 78v10" stroke="#7b848e" stroke-width="2.5"/><ellipse cx="50" cy="56" rx="36" ry="6" fill="#4aa3d8"/>',
      dessus: '<circle cx="50" cy="50" r="40" fill="#9aa3ad"/><path d="M50 10v14M50 76v14M10 50h14M76 50h14M22 22l10 10M68 68l10 10M78 22 68 32M32 68 22 78" stroke="#7b848e" stroke-width="2.5"/><circle cx="50" cy="50" r="26" fill="#4aa3d8"/><path d="M36 46q7-6 14 0t14 0" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".7"/><rect x="4" y="45" width="92" height="10" rx="4" fill="#7a4b2c"/>'
    }
  };
  function objet(nom, vue) { return svg(OBJETS[nom][vue]); }

  // ---------- les petites bêtes qui se cachent (le point le plus bas est à y = 86) ----------
  var BETES = {
    crabe: '<path d="M24 66 10 78M30 72 20 86M76 66l14 12M70 72l10 14" stroke="#b63a2c" stroke-width="6" stroke-linecap="round"/>' +
      '<path d="M24 50C8 50 2 34 10 22c2 10 8 12 14 10-4 6-2 12 4 16z" fill="#e2574c"/><path d="M76 50c16 0 22-16 14-28-2 10-8 12-14 10 4 6 2 12-4 16z" fill="#e2574c"/>' +
      '<ellipse cx="50" cy="60" rx="31" ry="21" fill="#e2574c"/><path d="M40 42V30M60 42V30" stroke="#b63a2c" stroke-width="4.5"/>' +
      '<circle cx="40" cy="27" r="8" fill="#fff"/><circle cx="60" cy="27" r="8" fill="#fff"/><circle cx="41.5" cy="28" r="3.8" fill="#22304a"/><circle cx="58.5" cy="28" r="3.8" fill="#22304a"/>' +
      '<path d="M41 66q9 8 18 0" fill="none" stroke="#7a1f16" stroke-width="3.2" stroke-linecap="round"/>',
    tortue: '<path d="M30 74v10M44 76v10M64 76v10M76 74v10" stroke="#8cc474" stroke-width="10" stroke-linecap="round"/><path d="M82 70c8-2 12 0 14 4-6 2-10 2-14 0z" fill="#8cc474"/>' +
      '<circle cx="17" cy="54" r="13" fill="#a3d68b"/><circle cx="12" cy="50" r="3" fill="#22304a"/><path d="M8 59q5 4 10 1" fill="none" stroke="#3f7a35" stroke-width="2.6" stroke-linecap="round"/>' +
      '<path d="M22 76a31 31 0 0 1 62 0z" fill="#3f8f5a"/><path d="M36 76l7-15h20l7 15M43 61l10-12 10 12" fill="none" stroke="#2c6b41" stroke-width="3.2" stroke-linejoin="round"/><path d="M20 76h66" stroke="#2c6b41" stroke-width="5" stroke-linecap="round"/>'
  };
  function bete(nom, x, sol, t) { return '<g transform="translate(' + (x - 50 * t) + ' ' + (sol - 86 * t) + ') scale(' + t + ')">' + BETES[nom] + '</g>'; }
  function pose(nom, x, y, t) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + t + ')">' + OBJETS[nom].face + '</g>'; }
  // Une petite scène : une bête et une table (ou un tonneau), pour dire « sur », « sous », « devant »…
  function scene(lieu, mot, animal) {
    var s = '<ellipse cx="80" cy="90" rx="78" ry="9" fill="#ead29a"/>', T = { sur: [80, 43.5], sous: [80, 88], acote: [141, 90], gauche: [19, 90], droite: [141, 90] }, p;
    if (lieu === 'table') { p = T[mot]; s += pose('table', 35, 6, 0.9) + bete(animal, p[0], p[1], mot === 'sous' ? 0.38 : 0.42); }
    else if (mot === 'entre') s += pose('tonneau', 4, 30, 0.64) + pose('tonneau', 92, 30, 0.64) + bete(animal, 80, 90, 0.42);
    else if (mot === 'derriere') s += bete(animal, 106, 64, 0.46) + pose('tonneau', 45, 24, 0.7);
    else if (mot === 'devant') s += pose('tonneau', 45, 18, 0.7) + '<ellipse cx="80" cy="96" rx="22" ry="3.5" fill="#d9bd7c"/>' + bete(animal, 80, 98, 0.46);
    else { p = { sur: [80, 34.5], acote: [130, 90], gauche: [30, 90], droite: [130, 90] }[mot]; s += pose('tonneau', 45, 24, 0.7) + bete(animal, p[0], p[1], 0.42); }
    return svg(s, '0 0 160 100');
  }
  // La grande scène où l'on range la pièce d'or : une table, un palmier, cinq cachettes (en % de la scène).
  var CACHETTES = { sur: [40, 41], sous: [40, 73], gauche: [14, 76], entre: [61, 76], droite: [91, 76] };
  function sceneRange() {
    return svg('<ellipse cx="100" cy="88" rx="98" ry="10" fill="#ead29a"/>' + pose('table', 50, 30, 0.6) + pose('palmier', 112, 10, 0.84), '0 0 200 100');
  }

  // ---------- les symboles de la légende ----------
  var SYMBOLES = {
    phare: '<path d="M30 90h40" stroke="#7a5a3a" stroke-width="6" stroke-linecap="round"/><path d="M36 90 42 36h16l6 54z" fill="#fff" stroke="#7a5a3a" stroke-width="2"/><path d="M40.6 50h18.8l1.4 13H39.2zM37.6 77h24.8l1.4 13H36.2z" fill="#e2574c"/><rect x="38" y="24" width="24" height="13" rx="2" fill="#f4b72b"/><path d="M33 25 50 8l17 17z" fill="#b63a2c"/><path d="M67 28l21-8M67 33l21 4M33 28 12 20M33 33l-21 4" stroke="#f4b72b" stroke-width="3.5" stroke-linecap="round"/>',
    pont: '<path d="M4 70c14-9 26 9 46 0s32 9 46 0v22H4z" fill="#4aa3d8"/><path d="M8 60c14-36 70-36 84 0H80c-10-20-50-20-60 0z" fill="#b5763a"/><path d="M24 40v20M40 32v28M60 32v28M76 40v20" stroke="#7a4b2c" stroke-width="4.5"/><path d="M6 60h88" stroke="#7a4b2c" stroke-width="7" stroke-linecap="round"/>',
    source: '<ellipse cx="50" cy="72" rx="40" ry="18" fill="#4aa3d8"/><ellipse cx="50" cy="70" rx="25" ry="9" fill="#9bd6f0"/><path d="M50 8c-11 17-17 26-17 35a17 17 0 0 0 34 0c0-9-6-18-17-35z" fill="#2f8fd0"/><path d="M42 42a9 9 0 0 0 7 9" stroke="#fff" stroke-width="3.5" fill="none" stroke-linecap="round"/>',
    grotte: '<path d="M6 90c0-42 16-72 44-72s44 30 44 72z" fill="#9aa3ad"/><path d="M31 90c0-26 6-42 19-42s19 16 19 42z" fill="#2b3340"/><path d="M18 54l9 6M70 32l9-4M20 74l7 2M80 62l-6 4" stroke="#7b848e" stroke-width="4" stroke-linecap="round"/>',
    foret: '<path d="M28 60v16M72 60v14" stroke="#7a4b2c" stroke-width="6" stroke-linecap="round"/><path d="M28 14 8 62h40zM72 20 54 62h36z" fill="#3bb36a"/><path d="M50 76v14" stroke="#7a4b2c" stroke-width="7" stroke-linecap="round"/><path d="M50 26 24 80h52z" fill="#23834a"/>',
    cabane: '<rect x="24" y="48" width="52" height="42" fill="#c98f4e"/><path d="M42 90V66a8 8 0 0 1 16 0v24z" fill="#6b4226"/><path d="M10 54 50 12l40 42z" fill="#e8bd55"/><path d="M10 54 50 12l40 42" fill="none" stroke="#b9862b" stroke-width="5" stroke-linejoin="round" stroke-linecap="round"/>',
    port: '<g fill="none" stroke="#2c4a7a" stroke-width="9" stroke-linecap="round" stroke-linejoin="round"><circle cx="50" cy="19" r="9"/><path d="M50 28v60M31 44h38M14 60c2 17 17 28 36 28s34-11 36-28"/><path d="M7 70l7-12 10 8M93 70l-7-12-10 8"/></g>',
    volcan: '<path d="M44 20c-7-6-1-13 3-15M57 20c7-6 1-12-1-17" fill="none" stroke="#9aa3ad" stroke-width="6" stroke-linecap="round"/><path d="M6 90 37 30h26l31 60z" fill="#8a6a55"/><path d="M37 30h26l7 14-9 10-9-9-9 10-11-11z" fill="#e2574c"/>',
    ruines: '<rect x="8" y="80" width="84" height="10" rx="2" fill="#aab1ba"/><rect x="17" y="30" width="15" height="50" fill="#d5dae0"/><rect x="13" y="23" width="23" height="9" fill="#aab1ba"/><path d="M43 80V46l5-9 4 7 5-5v41z" fill="#d5dae0"/><rect x="68" y="20" width="15" height="60" fill="#d5dae0"/><rect x="64" y="13" width="23" height="9" fill="#aab1ba"/><path d="M22 36v40M27 36v40M73 26v50M78 26v50M48 50v26" stroke="#aab1ba" stroke-width="2.2"/>',
    epave: '<path d="M46 60 54 12" stroke="#6b4226" stroke-width="6" stroke-linecap="round"/><path d="M55 14c14 5 22 16 23 28l-28 3z" fill="#f6e7c8"/><path d="M6 52l72 6 16-16c2 24-12 42-34 42H34C18 84 8 70 6 52z" fill="#8a5a2b"/><path d="M22 62h8M40 64h8M58 66h8" stroke="#5c3b1c" stroke-width="4" stroke-linecap="round"/><path d="M2 88c8-8 16 8 24 0s16 8 24 0 16 8 24 0 16 8 24 0" fill="none" stroke="#4aa3d8" stroke-width="7" stroke-linecap="round"/>'
  };
  function sym(nom) { return svg(SYMBOLES[nom], null, 'sym'); }

  // ---------- les trésors de la collection ----------
  function coffre(ouvert) {
    if (!ouvert) return svg(OBJETS.coffre.face, null, 'coffre');
    return svg('<path d="M14 46 22 8h56l8 38z" fill="#8a5a2b"/><path d="M22 14h56M19 30h62" stroke="#5c3b1c" stroke-width="3"/><path d="M33 9l-4 37M67 9l4 37" stroke="#f4b72b" stroke-width="7"/>' +
      '<ellipse cx="50" cy="48" rx="36" ry="12" fill="#f4b72b"/><circle cx="34" cy="42" r="9" fill="#ffd45e" stroke="#b77c12" stroke-width="2.5"/><circle cx="52" cy="38" r="10" fill="#ffd45e" stroke="#b77c12" stroke-width="2.5"/><circle cx="68" cy="44" r="8" fill="#ffd45e" stroke="#b77c12" stroke-width="2.5"/><path d="M44 30l4-8 4 8z" fill="#5fd0e8"/><circle cx="24" cy="46" r="5" fill="#e2574c"/>' +
      '<rect x="10" y="50" width="80" height="40" rx="4" fill="#a8703a"/><path d="M27 50v40M73 50v40" stroke="#f4b72b" stroke-width="8"/><rect x="41" y="50" width="18" height="16" rx="4" fill="#f4b72b"/><circle cx="50" cy="57" r="3.4" fill="#5c3b1c"/>', null, 'coffre');
  }
  var TRESORS = {
    piece: '<circle cx="50" cy="50" r="40" fill="#f4b72b" stroke="#b77c12" stroke-width="6"/><circle cx="50" cy="50" r="29" fill="none" stroke="#b77c12" stroke-width="3" stroke-dasharray="3 5"/><polygon points="' + etoile(50, 51, 19, 8) + '" fill="#b77c12"/>',
    coquillage: '<path d="M38 82h24v10H38z" fill="#e7639c"/><path d="M50 88C22 82 6 58 10 34c12-22 68-22 80 0 4 24-12 48-40 54z" fill="#f9b4c4"/><path d="M50 86 20 32M50 86 34 22M50 86V18M50 86 66 22M50 86 80 32" stroke="#e7639c" stroke-width="3.5" stroke-linecap="round"/>',
    perle: '<path d="M8 54c6-44 78-44 84 0-22-12-62-12-84 0z" fill="#b9c6e2"/><path d="M8 56c0 0 10 32 42 32s42-32 42-32c-22 10-62 10-84 0z" fill="#7f93b8"/><ellipse cx="50" cy="58" rx="40" ry="9" fill="#5d6f94"/><circle cx="50" cy="54" r="16" fill="#fff" stroke="#c9d4ee" stroke-width="2.5"/><circle cx="44" cy="48" r="4.5" fill="#e3ecff"/>',
    boussole: '<rect x="42" y="4" width="16" height="14" rx="5" fill="#b77c12"/><circle cx="50" cy="55" r="40" fill="#f4b72b" stroke="#b77c12" stroke-width="4"/><circle cx="50" cy="55" r="30" fill="#fff7e3"/><path d="M50 30l9 25H41z" fill="#e2574c"/><path d="M50 80l9-25H41z" fill="#22304a"/><circle cx="50" cy="55" r="4.5" fill="#f4b72b"/>',
    longuevue: '<g transform="rotate(-28 50 50)"><rect x="4" y="40" width="36" height="20" rx="3" fill="#8a5a2b"/><rect x="38" y="35" width="32" height="30" rx="3" fill="#b5763a"/><rect x="68" y="30" width="26" height="40" rx="5" fill="#f4b72b"/><rect x="36" y="35" width="6" height="30" fill="#f4b72b"/><rect x="2" y="38" width="6" height="24" rx="2" fill="#f4b72b"/><path d="M74 38v24" stroke="#fff" stroke-width="3" opacity=".6" stroke-linecap="round"/></g>',
    cle: '<g fill="none" stroke="#b77c12" stroke-width="16" stroke-linecap="round" stroke-linejoin="round"><circle cx="28" cy="50" r="16"/><path d="M46 50h44M72 50v18M88 50v13"/></g><g fill="none" stroke="#f4b72b" stroke-width="9" stroke-linecap="round" stroke-linejoin="round"><circle cx="28" cy="50" r="16"/><path d="M46 50h44M72 50v18M88 50v13"/></g>',
    bague: '<circle cx="50" cy="62" r="27" fill="none" stroke="#b77c12" stroke-width="15"/><circle cx="50" cy="62" r="27" fill="none" stroke="#f4b72b" stroke-width="9"/><path d="M33 28 50 6l17 22-17 16z" fill="#e2574c"/><path d="M33 28h34L50 6z" fill="#f08a7a"/>',
    couronne: '<path d="M12 80 6 26l24 22 20-34 20 34 24-22-6 54z" fill="#f4b72b"/><rect x="10" y="76" width="80" height="13" rx="4" fill="#b77c12"/><circle cx="50" cy="60" r="7" fill="#e2574c"/><circle cx="27" cy="63" r="5" fill="#2aa7b8"/><circle cx="73" cy="63" r="5" fill="#2aa7b8"/><circle cx="6" cy="26" r="5" fill="#f4b72b"/><circle cx="50" cy="14" r="5" fill="#f4b72b"/><circle cx="94" cy="26" r="5" fill="#f4b72b"/>',
    diamant: '<path d="M50 92 6 40l18-26h52l18 26z" fill="#5fd0e8"/><path d="M6 40h88L76 14H24z" fill="#9be6f5"/><path d="M6 40h88M24 14l10 26 16-26 16 26 10-26M34 40l16 52 16-52" fill="none" stroke="#fff" stroke-width="3" stroke-linejoin="round" opacity=".9"/>'
  };
  function tresor(nom) { return nom === 'coffre' ? coffre(true) : svg(TRESORS[nom], null, 'tresor'); }

  // ---------- petits signes ----------
  function fleche(d) { return svg('<g transform="rotate(' + { N: 0, E: 90, S: 180, O: 270 }[d] + ' 50 50)"><path d="M50 8 88 50H65v40H35V50H12z" fill="currentColor"/></g>', null, 'fleche'); }
  function croix() { return svg('<path d="M22 24c18 14 38 36 56 54M78 22C60 40 40 60 24 80" fill="none" stroke="#d8443a" stroke-width="14" stroke-linecap="round"/>', null, 'croix'); }
  function drapeau() { return svg('<path d="M34 92V10" stroke="#5c3b1c" stroke-width="7" stroke-linecap="round"/><path d="M36 12c16-6 26 8 46 0v32c-20 8-30-6-46 0z" fill="#d8443a"/><circle cx="34" cy="92" r="6" fill="#5c3b1c"/>', null, 'drap'); }
  // la rose des vents ; nord : 0 en haut, 1 à droite, 2 en bas, 3 à gauche
  function rose(nord) {
    var P = [[0, -47], [47, 0], [0, 47], [-47, 0]], s = '<circle r="58" fill="#fff7e3" stroke="#8a5a2b" stroke-width="3"/><circle r="36" fill="none" stroke="#d9c08a" stroke-width="2"/>' +
      '<g transform="rotate(' + (nord * 90) + ')"><path d="M-22-22 0-6 22-22 6 0 22 22 0 6-22 22-6 0z" fill="#e6d3a3"/><path d="M0-36 9 0H-9z" fill="#d8443a"/><path d="M0 36 9 0H-9z" fill="#3a2a1c"/><path d="M-36 0 0-9V9zM36 0 0-9V9z" fill="#a58a5c"/></g><circle r="5" fill="#f4b72b" stroke="#8a5a2b" stroke-width="2"/>';
    ['N', 'E', 'S', 'O'].forEach(function (l, i) { var p = P[(i + nord) % 4]; s += '<text x="' + p[0] + '" y="' + p[1] + '"' + (i ? '' : ' class="n"') + '>' + l + '</text>'; });
    return '<svg class="rose" viewBox="-60 -60 120 120" role="img" aria-label="La boussole : le nord est ' + ['en haut', 'à droite', 'en bas', 'à gauche'][nord] + '">' + s + '</svg>';
  }
  // le thermomètre du « chaud ou froid » : 0 froid, 1 tiède, 2 chaud, 3 brûlant (la forme change avec la couleur)
  var TEMP = [
    '<g stroke="#2f7fd0" stroke-width="8" stroke-linecap="round" fill="none"><path d="M50 10v80M15 30l70 40M15 70l70-40"/><path d="M39 17l11 11 11-11M39 83l11-11 11 11"/></g>',
    '<circle cx="50" cy="50" r="21" fill="#f4b72b"/><path d="M50 8v12M50 80v12M8 50h12M80 50h12M20 20l9 9M71 71l9 9M80 20l-9 9M29 71l-9 9" stroke="#f4b72b" stroke-width="8" stroke-linecap="round"/>',
    '<path d="M50 10c4 20 26 30 26 50a26 26 0 0 1-52 0c0-10 6-18 12-24 2 8 6 12 8 12-2-12 0-28 6-38z" fill="#f08a24"/><path d="M50 50c2 8 12 14 12 22a12 12 0 0 1-24 0c0-8 10-14 12-22z" fill="#ffe08a"/>',
    '<path d="M22 34c2 10 12 14 12 26a12 12 0 0 1-24 0c0-10 10-14 12-26zM80 30c2 10 12 16 12 28a12 12 0 0 1-24 0c0-10 10-16 12-28z" fill="#f08a24"/><path d="M50 4c4 22 28 32 28 54a28 28 0 0 1-56 0c0-12 6-20 13-27 2 9 6 13 9 13-2-13 0-29 6-40z" fill="#d8443a"/><path d="M50 46c2 9 13 15 13 24a13 13 0 0 1-26 0c0-9 11-15 13-24z" fill="#ffe08a"/>'
  ];
  function temp(n) { return svg(TEMP[n], null, 'temp'); }
  function ile(i) {
    var v = ['#6cc17a', '#57b08a', '#7fca6a'][i % 3];
    return svg('<ellipse cx="60" cy="64" rx="58" ry="14" fill="#bfeef2" opacity=".55"/><path d="M12 62c2-24 26-36 50-34s42 12 46 34c-30 9-66 9-96 0z" fill="#f3dfae"/><path d="M30 48c8-14 26-18 42-14s20 12 20 16c-20 7-44 7-62-2z" fill="' + v + '"/>' +
      '<path d="M84 52c-1-12 1-20 4-26" stroke="#8a5a2b" stroke-width="4" fill="none" stroke-linecap="round"/><path d="M88 26c-8-6-16-4-20 2 7-1 13 0 20-2zM88 26c8-6 16-4 20 2-7-1-13 0-20-2zM88 26c-2-8 2-13 6-16 0 5-2 11-6 16z" fill="#2e9e5b"/>', '0 0 120 80', 'ile');
  }

  racine.TRESOR_DESSINS = {
    perroquet: perroquet, lison: lison, decor: decor, objet: objet, scene: scene, sceneRange: sceneRange, CACHETTES: CACHETTES, sym: sym, coffre: coffre, tresor: tresor,
    fleche: fleche, croix: croix, drapeau: drapeau, rose: rose, temp: temp, ile: ile, objets: Object.keys(OBJETS), symboles: Object.keys(SYMBOLES), tresors: Object.keys(TRESORS).concat(['coffre'])
  };
})(typeof window !== 'undefined' ? window : this);
