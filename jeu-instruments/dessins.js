/* Les dessins : tout est en SVG, fait pour ce jeu. La mésange Mimi, le kiosque du soir, et les instruments. */
window.Dessins = (function () {
  'use strict';
  var D = {}, M = window.Musique;
  D.defs = function () {
    return '<svg width="0" height="0" style="position:absolute" aria-hidden="true"><defs>'
      + '<linearGradient id="boisV" x1="0" x2="1"><stop offset="0" stop-color="#8d4f26"/><stop offset=".22" stop-color="#d99a5b"/><stop offset=".42" stop-color="#f0bd80"/><stop offset=".72" stop-color="#b9713a"/><stop offset="1" stop-color="#6f3917"/></linearGradient>'
      + '<linearGradient id="boisH" x1="0" x2="0" y1="0" y2="1"><stop offset="0" stop-color="#8d4f26"/><stop offset=".22" stop-color="#d99a5b"/><stop offset=".42" stop-color="#f0bd80"/><stop offset=".72" stop-color="#b9713a"/><stop offset="1" stop-color="#6f3917"/></linearGradient>'
      + '<linearGradient id="ivV" x1="0" x2="1"><stop offset="0" stop-color="#cbb48d"/><stop offset=".35" stop-color="#fffaf0"/><stop offset="1" stop-color="#b79c70"/></linearGradient><linearGradient id="ivH" x1="0" x2="0" y1="0" y2="1"><stop offset="0" stop-color="#cbb48d"/><stop offset=".35" stop-color="#fffaf0"/><stop offset="1" stop-color="#b79c70"/></linearGradient>'
      + '<radialGradient id="laiton" cx=".4" cy=".35" r=".75"><stop offset="0" stop-color="#fff3b8"/><stop offset=".4" stop-color="#eebf48"/><stop offset=".8" stop-color="#c08a1d"/><stop offset="1" stop-color="#8f6111"/></radialGradient>'
      + '<radialGradient id="peau" cx=".45" cy=".4" r=".7"><stop offset="0" stop-color="#fffdf6"/><stop offset=".75" stop-color="#f1e6cf"/><stop offset="1" stop-color="#d3c19c"/></radialGradient>'
      + '<linearGradient id="rouge" x1="0" x2="1"><stop offset="0" stop-color="#7c1720"/><stop offset=".3" stop-color="#e2483f"/><stop offset=".5" stop-color="#ff8370"/><stop offset=".75" stop-color="#c22c2f"/><stop offset="1" stop-color="#6b121b"/></linearGradient>'
      + '<linearGradient id="chrome" x1="0" x2="1"><stop offset="0" stop-color="#7e8aa0"/><stop offset=".4" stop-color="#fff"/><stop offset="1" stop-color="#77839a"/></linearGradient></defs></svg>';
  };
  /* ---------- le décor : le parc, le soir, vu du kiosque ---------- */
  D.decor = function () {
    var g = '', i, x; for (i = 0; i < 26; i++) g += '<circle cx="' + (i * 173 % 1000) + '" cy="' + (i * 97 % 260 + 8) + '" r="' + (1 + i % 3 * 0.6) + '" fill="#fff" opacity="' + (0.35 + i % 4 * 0.14) + '"/>';
    for (i = 0; i <= 14; i++) { x = i * 72; g += '<path d="M' + (x + 36) + ' ' + (118 + (i % 2) * 5) + 'v9" stroke="#3b2a55" stroke-width="2"/><circle cx="' + (x + 36) + '" cy="' + (134 + (i % 2) * 5) + '" r="16" fill="#ffd978" opacity=".18"/><circle cx="' + (x + 36) + '" cy="' + (134 + (i % 2) * 5) + '" r="6.500" fill="' + ['#ffd35c', '#ff9b7a', '#9fe3c0'][i % 3] + '"/>'; }
    return '<svg viewBox="0 0 1000 700" preserveAspectRatio="xMidYMid slice"><defs><linearGradient id="ciel" x1="0" x2="0" y1="0" y2="1"><stop offset="0" stop-color="#2b2556"/><stop offset=".45" stop-color="#7a4a86"/><stop offset=".75" stop-color="#f0936c"/><stop offset="1" stop-color="#ffc98a"/></linearGradient></defs><rect width="1000" height="700" fill="url(#ciel)"/>' + g
      + '<path d="M0 112Q36 128 72 112T144 112T216 112T288 112T360 112T432 112T504 112T576 112T648 112T720 112T792 112T864 112T936 112T1008 112" fill="none" stroke="#3b2a55" stroke-width="2.500"/>'
      + '<path d="M0 470Q120 380 250 440T520 420T780 430T1000 390V700H0z" fill="#6b4376"/><path d="M0 520Q160 440 330 500T640 480T1000 470V700H0z" fill="#4d3363"/>'
      + '<path d="M0 590H1000V700H0z" fill="#8a5230"/><path d="M0 590H1000V600H0z" fill="#c98a52"/><path d="M0 628H1000M0 664H1000M130 600V628M420 600V628M730 600V628M260 628V664M590 628V664M880 628V664M90 664V700M480 664V700M800 664V700" stroke="#6b3b20" stroke-width="3"/></svg>';
  };
  /* ---------- Mimi, la mésange bleue ---------- */
  D.mimi = function (h) {
    var bec = { chante: '<path d="M64 41L82 35L70 45L80 51L64 49z" fill="#3c4457"/>', bravo: '<path d="M64 41L82 35L70 45L80 51L64 49z" fill="#3c4457"/>' }[h] || '<path d="M64 41L80 45L64 50z" fill="#3c4457"/>';
    return '<svg viewBox="0 0 100 100"><path d="M26 62L4 82L12 86L34 76z" fill="#2f69b0"/><ellipse cx="46" cy="62" rx="27" ry="25" fill="#ffd84d"/><path d="M50 50Q56 66 50 86" stroke="#4c6a86" stroke-width="3" fill="none"/>'
      + (h === 'bravo' ? '<path d="M28 56Q14 40 8 20Q28 26 44 52z" fill="#4a90d9"/>' : '<path d="M24 52Q20 78 42 78Q48 62 40 50z" fill="#4a90d9"/><path d="M27 66Q34 72 43 70" stroke="#fff" stroke-width="3" fill="none"/>')
      + '<circle cx="50" cy="36" r="21" fill="#fff"/><path d="M30 31A21 21 0 0 1 70 30Q50 20 30 31z" fill="#4a90d9"/><path d="M30 39Q50 32 70 39" stroke="#28406b" stroke-width="4.500" fill="none"/><path d="M42 56Q50 60 60 54" stroke="#28406b" stroke-width="5" fill="none" stroke-linecap="round"/>'
      + (h === 'bravo' ? '<path d="M51 38Q56 31 61 38" stroke="#1d2540" stroke-width="3.500" fill="none" stroke-linecap="round"/>' : '<circle cx="56" cy="37" r="4.500" fill="#1d2540"/><circle cx="57.500" cy="35.500" r="1.500" fill="#fff"/>') + bec + '<path d="M42 86V95M54 86V95M37 95H47M49 95H59" stroke="#5b6478" stroke-width="3" stroke-linecap="round"/></svg>';
  };
  // la clé de sol, la même que dans le solfège : elle s'enroule sur la ligne du sol
  D.cle = function () { return '<svg id="cle" viewBox="-20 -50 40 80"><g fill="none" stroke="#2b2140" stroke-width="3.2" stroke-linecap="round"><path d="M-4.6 20.6C-6 27 3.4 29.4 3.2 22L-.6-33C-2-44.5 6.4-49 7.2-39.6C8-30 -1.6-24.6 -7.6-15.4C-14.6-4.6 -10.2 10.2 1 10.2C10.6 10.2 12.2-4.2 4-7.6C-3.2-10.6 -8.6-2.6 -4.4 2.2"/><circle cx="-3.6" cy="20.4" r="2.9" fill="#2b2140"/></g></svg>'; };
  // une note sur la portée (interligne 11, première ligne à 66) : ronde, blanche, noire, croche ; pointée quand elle dure moitié plus
  D.noteEcrite = function (deg, d, signe) {
    var y = 71.5 - deg * 5.5, bas = deg >= 6, pointee = [0.75, 1.5, 3].indexOf(d) >= 0, v = pointee ? d / 1.5 : d, vide = v >= 2, q = v >= 4 ? 0 : v < 0.5 ? 2 : v < 1 ? 1 : 0, x = bas ? 15.5 : 28.5, s = '', i, yb = bas ? y + 34 : y - 34, z = bas ? -1 : 1;
    if (deg === 0) s += '<path d="M10 ' + y + 'H34" stroke-width="1.6"/>'; s += '<ellipse cx="22" cy="' + y + '" rx="' + (vide ? 6.2 : 7) + '" ry="' + (vide ? 4 : 5) + '" transform="rotate(-18 22 ' + y + ')" fill="' + (vide ? 'none' : '#2b2140') + '" stroke-width="2.4"/>';
    if (v < 4) s += '<path d="M' + x + ' ' + (y - z * 1.5) + 'V' + yb + '" stroke-width="2"/>'; for (i = 0; i < q; i++) s += '<path d="M' + x + ' ' + (yb + z * i * 8) + 'q1 ' + z * 8 + ' 8 ' + z * 11 + 'q3 ' + z * 5 + ' 0 ' + z * 11 + '" stroke-width="2.4"/>'; if (pointee) s += '<circle cx="35" cy="' + (y - (deg % 2 ? 0 : 5) - 0) + '" r="2" fill="#2b2140" stroke="none"/>';
    if (signe) s += '<g transform="translate(9 ' + y + ')">' + ({ '♯': '<path d="M-2 -8V9M2.4 -9.500V7.500" stroke-width="1.500"/><path d="M-5 -1.800L5.400 -4.600M-5 4.600L5.400 1.800" stroke-width="2.800"/>', '♭': '<path d="M-3 -14V5C2 2 4.500 -1 3 -3.500C1.500 -5.500 -2 -4 -3 -1.500" stroke-width="1.700"/>', '♮': '<path d="M-2.600 -10V4.500M2.600 -4.500V10" stroke-width="1.500"/><path d="M-2.600 -2.500L2.600 -4M-2.600 4L2.600 2.500" stroke-width="2.600"/>' })[signe] + '</g>';
    return '<svg class="ecrite" viewBox="0 0 44 100"><g fill="none" stroke="#2b2140" stroke-linecap="round">' + s + '</g></svg>';
  };
  D.etoile = function (ok) { return '<svg class="et' + (ok ? ' ok' : '') + '" viewBox="0 0 24 24" aria-hidden="true"><path d="M12 1.800l3.100 6.700 7.300.9-5.400 5 1.400 7.300L12 18.100l-6.400 3.600L7 14.400l-5.400-5 7.300-.9z"/></svg>'; };
  D.signe = function (n) {
    return '<svg viewBox="0 0 24 24" aria-hidden="true">' + ({
      joue: '<path d="M7 4.500v15l12.500-7.500z" fill="currentColor"/>', stop: '<rect x="6" y="6" width="12" height="12" rx="2" fill="currentColor"/>', encore: '<path d="M19 12a7 7 0 1 1-2.500-5.400M17 2.500v4.600h-4.600"/>',
      note: '<path d="M9 18V5l10-2v13"/><circle cx="6.500" cy="18" r="2.700" fill="currentColor"/><circle cx="16.500" cy="16" r="2.700" fill="currentColor"/>', main: '<path d="M12 3v14M6.500 12l5.500 5.500 5.500-5.500M5 21h14"/>', suite: '<path d="M5 12h13M13 6l6 6-6 6"/>', souffle: '<path d="M3 9h10a3 3 0 1 0-3-3M3 13h14a3 3 0 1 1-3 3M3 17h6"/>', reglage: '<path d="M4 7h10M18 7h2M4 17h2M10 17h10"/><circle cx="16" cy="7" r="2.300"/><circle cx="8" cy="17" r="2.300"/>'
    })[n] + '</svg>';
  };
  /* ---------- les images de l'accueil ---------- */
  D.vignette = function (id) {
    var s = '', i;
    if (id === 'xylo') {
      for (i = 0; i < 8; i++) s += '<rect x="' + (14 + i * 22) + '" y="' + (18 + i * 5) + '" width="19" height="' + (112 - i * 10) + '" rx="5" fill="' + M.NOTES[i].c + '"/><rect x="' + (17 + i * 22) + '" y="' + (18 + i * 5) + '" width="4" height="' + (112 - i * 10) + '" rx="2" fill="#fff" opacity=".35"/><circle cx="' + (23.5 + i * 22) + '" cy="' + (29 + i * 5) + '" r="2.500" fill="#fff"/><circle cx="' + (23.5 + i * 22) + '" cy="' + (119 - i * 5) + '" r="2.500" fill="#fff"/>';
      return '<svg viewBox="0 0 200 150"><path d="M6 32L194 66V80L6 50zM6 112L194 84V98L6 130z" fill="#a9683a"/>' + s + '<g stroke-linecap="round"><path d="M92 74L150 142" stroke="#f3d9ae" stroke-width="5"/><circle cx="91" cy="72" r="10" fill="#fff4dc" stroke="#d2ab71" stroke-width="2"/></g></svg>';
    }
    if (id === 'ukulele' || id === 'guitare') return D.guitare(id === 'ukulele');
    if (id === 'violon' || id === 'erhu' || id === 'guzheng') return window.CordesDessins.instrument(id);
    if (id === 'monde') return '<svg viewBox="0 0 300 150" aria-hidden="true">' + ['harpe', 'kora', 'sitar', 'berimbau'].map(function (x, i) { return window.CordesDessins.instrument(x).replace('<svg ', '<svg x="' + (i * 72 - 8) + '" y="0" width="100" height="150" '); }).join('') + '</svg>';
    if (id === 'batterie') return '<svg viewBox="0 0 320 240">' + D.batterie(true) + '</svg>';
    return '<svg viewBox="0 0 200 150"><g transform="rotate(-24 100 75) translate(4 57)"><path d="M0 12Q2 4 16 3H42V33H16Q2 32 0 24z" fill="url(#ivH)"/><path d="M42 2H150V34H42z" fill="url(#boisH)"/><path d="M150 0H190Q196 18 190 36H150z" fill="url(#ivH)"/><path d="M24 9h12l-3 9h-9z" fill="#3a2414"/><g fill="#3a1d0c">' + [60, 73, 86, 102, 115, 128, 141].map(function (x) { return '<circle cx="' + x + '" cy="17" r="4"/>'; }).join('') + '</g></g><g fill="#8a4cc8" stroke="#8a4cc8" stroke-width="3.500" transform="translate(-92 -4)"><path d="M150 40V18l14-4v22" fill="none"/><circle cx="146" cy="41" r="5"/><circle cx="160" cy="37" r="5"/></g></svg>';
  };
  // un ukulélé ou une guitare, en entier, penché : la caisse à gauche, la tête à droite
  D.guitare = function (uke) {
    var n = uke ? 4 : 6, i, s = '', y, a = uke ? ['#e58f45', '#8a4318', '#5b2a0f'] : ['#f6cd84', '#b5652a', '#6b3413'], h = uke ? 15 : 17, id = uke ? 'cu' : 'cg', L = uke ? 152 : 172;
    for (i = 0; i < n; i++) { y = 60 - h / 2 + 2.5 + i * (h - 5) / (n - 1); s += '<path d="M40 ' + y + 'H' + L + '" stroke="#fffaf0" stroke-width="' + (uke ? 1.1 : 1.5 - i * 0.14) + '"/>'; }
    for (i = 0; i < 3; i++) { y = L + 7 + i * 7; if (uke && i > 1) break; s += '<circle cx="' + y + '" cy="' + (60 - h / 2 - 5) + '" r="3" fill="#e9edf5"/><circle cx="' + y + '" cy="' + (60 + h / 2 + 5) + '" r="3" fill="#e9edf5"/>'; }
    var corps = uke ? 'M14 60C14 34 34 27 52 33C64 37 68 39 78 36C96 31 106 42 106 60S96 89 78 84C68 81 64 83 52 87C34 93 14 86 14 60z' : 'M6 60C6 26 30 17 53 25C66 30 72 34 84 31C104 26 116 40 116 60S104 94 84 89C72 86 66 90 53 95C30 103 6 94 6 60z', fr = '';
    for (i = 1; i < 8; i++) fr += 'M' + (L - i * (uke ? 7.5 : 8.5)) + ' ' + (60 - h / 2) + 'v' + h;
    return '<svg viewBox="0 0 200 150"><defs><radialGradient id="' + id + '" cx=".38" cy=".4" r=".75"><stop offset="0" stop-color="#ffe3ac"/><stop offset=".45" stop-color="' + a[0] + '"/><stop offset="1" stop-color="' + a[1] + '"/></radialGradient></defs><g transform="rotate(-24 100 75) translate(0 15)">'
      + '<path d="' + corps + '" fill="url(#' + id + ')" stroke="' + a[2] + '" stroke-width="4"/><circle cx="76" cy="60" r="' + (uke ? 13 : 16) + '" fill="#2a1408" stroke="#fff1d0" stroke-width="2.500"/><circle cx="76" cy="60" r="' + (uke ? 16.5 : 20) + '" fill="none" stroke="' + a[2] + '" stroke-width="1.500"/>'
      + '<path d="M' + (uke ? 92 : 98) + ' ' + (60 - h / 2) + 'H' + L + 'v' + h + 'H' + (uke ? 92 : 98) + 'z" fill="#4a2614"/><path d="' + fr + '" stroke="#d8dde8" stroke-width="1.300"/><path d="M' + L + ' ' + (60 - h / 2 - 3) + 'h' + (uke ? 19 : 26) + 'q4 ' + (h / 2 + 3) + ' 0 ' + (h + 6) + 'h-' + (uke ? 19 : 26) + 'z" fill="' + a[1] + '" stroke="' + a[2] + '" stroke-width="2"/><path d="M' + L + ' ' + (60 - h / 2) + 'v' + h + '" stroke="#fff" stroke-width="3"/><path d="M38 ' + (60 - h / 2 - 3) + 'v' + (h + 6) + '" stroke="' + a[2] + '" stroke-width="6" stroke-linecap="round"/>' + s + '</g></svg>';
  };
  /* ---------- la batterie, vue du tabouret : 320 x 240 ---------- */
  D.ZONES = { y: [246, 44, 48], t: [166, 62, 40], h: [54, 86, 50], c: [98, 156, 44], g: [196, 168, 62] };      // centre et rayon de chaque pièce
  D.batterie = function () {
    function tambour(x, y, r, h) { return '<path d="M' + (x - r) + ' ' + y + 'V' + (y + h) + 'A' + r + ' ' + r * 0.42 + ' 0 0 0 ' + (x + r) + ' ' + (y + h) + 'V' + y + 'z" fill="url(#rouge)"/><ellipse cx="' + x + '" cy="' + y + '" rx="' + (r + 2) + '" ry="' + (r * 0.46 + 2) + '" fill="url(#chrome)"/><ellipse cx="' + x + '" cy="' + y + '" rx="' + (r - 2) + '" ry="' + (r * 0.42) + '" fill="url(#peau)"/>'; }
    function cymbale(x, y, r, a) { return '<g transform="rotate(' + a + ' ' + x + ' ' + y + ')"><ellipse cx="' + x + '" cy="' + (y + 2) + '" rx="' + r + '" ry="' + r * 0.27 + '" fill="#8f6111"/><ellipse cx="' + x + '" cy="' + y + '" rx="' + r + '" ry="' + r * 0.26 + '" fill="url(#laiton)"/><ellipse cx="' + x + '" cy="' + y + '" rx="' + r * 0.66 + '" ry="' + r * 0.16 + '" fill="none" stroke="#a87a1c" opacity=".6"/><ellipse cx="' + x + '" cy="' + (y - 2) + '" rx="' + r * 0.2 + '" ry="' + r * 0.1 + '" fill="#ffe89a"/></g>'; }
    var i, vis = ''; for (i = 0; i < 8; i++) vis += '<rect x="193" y="107" width="6" height="12" rx="2" fill="url(#chrome)" transform="rotate(' + (i * 45 + 22) + ' 196 168)"/>';
    return '<g stroke="url(#chrome)" stroke-width="0"><path d="M52 86h4v130h-4zM244 44h4v176h-4zM164 62h4v60h-4z" fill="#a4aec0"/><path d="M34 220l18-24h4l18 24h-6l-14-17-14 17zM226 224l18-24h4l18 24h-6l-14-17-14 17z" fill="#8792a8"/></g>'
      + '<g data-p="g"><circle cx="196" cy="168" r="62" fill="url(#rouge)"/><circle cx="196" cy="168" r="53" fill="url(#chrome)"/><circle cx="196" cy="168" r="50" fill="url(#peau)"/>' + vis + '<path d="M196 136q16 14 31 32q-15 17-31 32q-16-15-31-32q15-18 31-32z" fill="none" stroke="#e2483f" stroke-width="3" opacity=".6"/><circle cx="196" cy="168" r="11" fill="#e2483f" opacity=".85"/></g>'
      + '<g data-p="t">' + tambour(166, 60, 36, 30) + '</g><g data-p="c"><path d="M96 175h4v40h-4zM78 222l18-14h4l18 14z" fill="#8792a8"/>' + tambour(98, 150, 42, 22) + '</g>'
      + '<g data-p="h">' + cymbale(54, 94, 46, 0) + cymbale(54, 84, 46, 0) + '<circle cx="54" cy="79" r="3" fill="#77839a"/></g><g data-p="y">' + cymbale(246, 44, 54, 9) + '<circle cx="246" cy="39" r="3" fill="#77839a"/></g>';
  };
  /* ---------- la flûte à bec : debout (120 x 400) ou couchée (400 x 120). Les places des trous sont en pour cent. ---------- */
  D.PLACES = [15.5, 25, 35.4, 45.8, 58.6, 69, 79.4, 89.8];      // le long de la flûte : le pouce (sur le côté, car il est derrière), puis les sept trous
  D.flute = function (debout) {
    var v = debout, c = v ? 'V' : 'H';
    function r(a, b, l, e, f, rx) { return v ? '<rect x="' + b + '" y="' + a + '" width="' + e + '" height="' + l + '" rx="' + (rx || 0) + '" fill="' + f + '"/>' : '<rect x="' + a + '" y="' + b + '" width="' + l + '" height="' + e + '" rx="' + (rx || 0) + '" fill="' + f + '"/>'; }
    return '<svg viewBox="0 0 ' + (v ? '120 400' : '400 120') + '" preserveAspectRatio="none" aria-hidden="true">' + r(2, 44, 40, 32, 'url(#iv' + c + ')', 12) + r(26, 36, 42, 48, 'url(#iv' + c + ')', 6) + r(66, 34, 150, 52, 'url(#bois' + c + ')', 4) + r(203, 30, 13, 60, 'url(#iv' + c + ')', 4) + r(215, 33, 164, 54, 'url(#bois' + c + ')', 4) + r(376, 27, 22, 66, 'url(#iv' + c + ')', 8)
      + (v ? '<path d="M50 42h20v13l-20 6z" fill="#3a2414"/>' : '<path d="M42 50v20h13l6-20z" fill="#3a2414"/>') + '</svg>';
  };
  return D;
})();
