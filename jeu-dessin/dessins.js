// J'apprends à dessiner : Fusain le blaireau, les icônes et le décor de l'accueil, en SVG dessiné à la main.
(function () {
  'use strict';
  var E = '#2b2140';
  // Fusain, un blaireau peintre : béret, foulard, et un pinceau dans la patte
  function fusain() {
    return '<svg viewBox="0 0 220 240" class="fusain" focusable="false"><g stroke="' + E + '" stroke-width="6" stroke-linejoin="round" stroke-linecap="round">' +
      '<path d="M166 196c26 2 40-10 44-30-18 2-34-2-46 8z" fill="#8f93a8"/>' +
      '<path d="M54 232c-10-52 8-98 56-98s66 46 56 98z" fill="#8f93a8"/><path d="M78 232c-6-38 6-66 32-66s38 28 32 66z" fill="#fff8ee" stroke="none"/><path d="M42 234c-4-14 14-24 34-20 10 2 14 12 12 20zM178 234c4-14-14-24-34-20-10 2-14 12-12 20z" fill="#4a4660"/>' +
      '<path d="M58 178c-18 6-26 20-22 34 10 4 22 0 30-10" fill="#6f738a"/>' +
      '<g class="bras"><path d="M172 176L190 96" stroke-width="16"/><path d="M172 176L190 96" stroke="#f2b04a" stroke-width="7"/><path d="M182 98l18 4 3-15-17-4z" fill="#c9d0de"/><path d="M185 82c-3-16 6-28 18-38 2 16 4 28-3 41z" fill="#f2603c"/><path d="M150 160c20-2 34 4 36 18-8 10-26 12-38 6" fill="#6f738a"/></g>' +
      '<path d="M60 66c-20-4-26-26-12-36 14-6 26 4 28 18zM160 66c20-4 26-26 12-36-14-6-26 4-28 18z" fill="#4a4660"/>' +
      '<path d="M110 32c44 0 68 28 66 62-2 32-28 56-66 56s-64-24-66-56c-2-34 22-62 66-62z" fill="#fff8ee"/></g>' +
      '<path d="M70 44c16-8 28-8 26 14-2 24-8 48-26 66-14-10-22-22-23-34-1-18 7-36 23-46zM150 44c-16-8-28-8-26 14 2 24 8 48 26 66 14-10 22-22 23-34 1-18-7-36-23-46z" fill="#4a4660"/>' +
      '<g class="yeux"><circle cx="80" cy="84" r="11" fill="#fff"/><circle cx="140" cy="84" r="11" fill="#fff"/><circle cx="82" cy="85" r="6.5" fill="' + E + '"/><circle cx="142" cy="85" r="6.5" fill="' + E + '"/></g>' +
      '<ellipse cx="110" cy="112" rx="13" ry="9.5" fill="' + E + '"/><ellipse cx="106" cy="109" rx="4" ry="2.4" fill="#fff"/><path d="M110 121v6M94 126c6 8 26 8 32 0" fill="none" stroke="' + E + '" stroke-width="5" stroke-linecap="round"/>' +
      '<circle cx="64" cy="118" r="8" fill="#ffb3a0" opacity=".7"/><circle cx="156" cy="118" r="8" fill="#ffb3a0" opacity=".7"/>' +
      '<g stroke="' + E + '" stroke-width="6" stroke-linejoin="round"><path d="M52 44C46 14 84 0 116 4c34 2 60 18 54 34-34-10-78-10-118 6z" fill="#e2473c"/><path d="M116 4l4-10" stroke-linecap="round"/><path d="M74 146c20 12 52 12 72 0l6 14c-24 16-60 16-84 0z" fill="#ffc52e"/></g></svg>';
  }
  function i(d, o) { return '<svg viewBox="0 0 32 32" class="ico" aria-hidden="true" focusable="false">' + d + '</svg>'; }
  var ICO = {
    crayon: i('<path d="M6 26l2-8L21 5l6 6-13 13z" fill="#ffc52e"/><path d="M6 26l2-8 6 6z" fill="#ffe9cf"/><path d="M18 8l6 6"/>'),
    pinceau: i('<path d="M27 4L15 16l3 3L29 6z" fill="#c98f5f"/><path d="M15 15c-5 0-7 3-7 7 0 3-2 4-4 4 8 4 15 0 15-7z" fill="#ef5b4c"/>'),
    craie: i('<path d="M7 20L20 7c3-2 7 2 5 5L12 25z" fill="#fffdf7"/><path d="M7 20c-2 3 2 7 5 5-3-1-4-2-5-5z" fill="#d7e6f7"/><path d="M4 28h6M14 28h2" />'),
    gomme: i('<path d="M5 19L17 7l9 9-12 11H9l-4-4z" fill="#ff9fb4"/><path d="M11 13l9 9" /><path d="M5 19l6-6 9 9-6 5H9l-4-4z" fill="#fffdf7"/>'),
    annuler: i('<path d="M11 7l-6 6 6 6M5 13h13c5 0 9 3 9 7s-3 6-7 6h-4" fill="none"/>'),
    refaire: i('<path d="M21 7l6 6-6 6M27 13H14c-5 0-9 3-9 7s3 6 7 6h4" fill="none"/>'),
    neuve: i('<path d="M7 4h13l6 6v18H7z" fill="#fffdf7"/><path d="M20 4v6h6M16 14v9M12 18.500h8" fill="none"/>'),
    papier: i('<path d="M5 6h15v20H5z" fill="#fffdf7"/><path d="M13 9h14v18H13z" fill="#2f3f4a"/><path d="M16 21c2-7 4-7 4-2s3 3 4-3" stroke="#fffdf7" fill="none"/>'),
    garder: i('<rect x="4" y="5" width="24" height="22" rx="2" fill="#ffc52e"/><rect x="9" y="10" width="14" height="12" fill="#bfe6f8"/><path d="M9 21l5-5 4 3 3-3 2 2v4H9z" fill="#6fbf5a"/>'),
    enregistrer: i('<path d="M16 4v15M10 14l6 6 6-6M5 22v5h22v-5" fill="none"/>'),
    montre: i('<path d="M3 16c4-7 9-9 13-9s9 2 13 9c-4 7-9 9-13 9s-9-2-13-9z" fill="#fffdf7"/><circle cx="16" cy="16" r="4.500" fill="#2f7fd6"/>'),
    rejouer: i('<path d="M10 6l16 10-16 10z" fill="#ffc52e"/>'),
    etoile: i('<path d="M16 3l4 8.600 9.300 1.200-6.900 6.400 1.800 9.300L16 23.900 7.800 28.500l1.800-9.300L2.700 12.800 12 11.600z" fill="#ffc52e"/>'),
    cadenas: i('<rect x="7" y="14" width="18" height="13" rx="3" fill="#ffd98a"/><path d="M11 14v-4c0-7 10-7 10 0v4M16 19v3" fill="none"/>'),
    oui: i('<path d="M6 17l7 7L26 9" fill="none"/>'),
    idee: i('<path d="M16 3c-6 0-10 4-10 9 0 4 3 6 4 9h12c1-3 4-5 4-9 0-5-4-9-10-9z" fill="#ffd95a"/><path d="M11 25h10M13 29h6M16 21v-7l-3-3M16 14l3-3" fill="none"/>'),
    decrocher: i('<path d="M7 9h18l-2 19H9zM4 9h24M12 9V5h8v4M13 14v9M19 14v9" fill="#fffdf7"/>')
  };
  // l'accueil : le chevalet, avec un tableau qui se dessine tout seul (une seule fois)
  function chevalet() {
    return '<svg viewBox="0 0 560 560" focusable="false"><g stroke="' + E + '" stroke-width="9" stroke-linecap="round" stroke-linejoin="round"><path d="M280 20v520M150 380L92 544M410 380l58 164" stroke-width="30"/><path d="M280 20v520M150 380L92 544M410 380l58 164" stroke="#d79a63" stroke-width="13"/>' +
      '<rect x="50" y="60" width="460" height="340" rx="10" fill="#fffdf7"/><path d="M54 300c70-26 140 22 226 0s160-24 226 2v94H54z" fill="#4fb3e3" stroke="none"/><path d="M54 340c90-24 150 20 236 2s150-20 216 0v54H54z" fill="#2b86c9" stroke="none"/><circle cx="430" cy="130" r="34" fill="#ffd24d" stroke="none"/>' +
      '<g class="peint"><path d="M175 232L95 172v120z" fill="#ffd24d"/><path d="M225 172c16-44 84-46 104 4z" fill="#ffd24d"/><path d="M165 232c26-84 214-92 246 0-32 92-220 84-246 0z" fill="#ff8f3d"/><circle cx="352" cy="212" r="19" fill="#fff"/><path d="M400 252c-14 14-26 16-42 14M222 206c18 16 18 36 0 52M262 200c20 20 20 44 0 64" fill="none"/></g><circle cx="355" cy="213" r="8" fill="' + E + '" stroke="none"/>' +
      '<path d="M54 330c70-22 140 20 226 0s160-20 226 2" fill="none" stroke="#fffdf7" stroke-width="7" opacity=".8"/><rect x="34" y="396" width="492" height="26" rx="8" fill="#d79a63"/></g>' +
      '<g stroke="' + E + '" stroke-width="7">' + [['#ef5b4c', 90], ['#ffc52e', 150], ['#4cae72', 410], ['#8e63d6', 470]].map(function (q) { return '<path d="M' + (q[1] - 20) + ' 366h40v32h-40z" fill="#e9edf5"/><ellipse cx="' + q[1] + '" cy="366" rx="20" ry="7" fill="' + q[0] + '"/>'; }).join('') + '</g></svg>';
  }
  function taches() {
    var c = ['#f2603c', '#ffc52e', '#2f9fd6', '#5fbf73', '#a26be0', '#f08ab5'], p = [[60, 120, 34], [940, 90, 46], [890, 610, 40], [40, 560, 52], [520, 40, 22], [700, 660, 24], [300, 690, 30]];
    return '<svg viewBox="0 0 1000 700" preserveAspectRatio="xMidYMid slice">' + p.map(function (q, k) { var s = '', j; for (j = 0; j < 7; j++) { var a = j * 0.9 + k, r = q[2] * (1.25 + (j * 7 + k * 3) % 5 * 0.16); s += '<circle cx="' + (q[0] + r * Math.cos(a)).toFixed(1) + '" cy="' + (q[1] + r * Math.sin(a)).toFixed(1) + '" r="' + (q[2] * (0.14 + (j + k) % 4 * 0.09)).toFixed(1) + '"/>'; } return '<g fill="' + c[k % 6] + '"><circle cx="' + q[0] + '" cy="' + q[1] + '" r="' + q[2] + '"/>' + s + '</g>'; }).join('') + '</svg>';
  }
  window.Dessins = { fusain: fusain, ICO: ICO, chevalet: chevalet, taches: taches };
})();
