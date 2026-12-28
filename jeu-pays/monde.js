/* La carte du monde entier, pour voir une famille de drapeaux d'un coup d'œil. Contours : jeu-tour-du-monde/monde.js (Natural Earth, domaine public). Projection équivalente : une grande surface est vraiment grande. */
(function (R) {
  'use strict';
  var NOMS = { nl: 'Pays-Bas', lu: 'Luxembourg', id: 'Indonésie', mc: 'Monaco', pl: 'Pologne', no: 'Norvège', is: 'Islande', td: 'Tchad', ro: 'Roumanie', au: 'Australie', nz: 'Nouvelle-Zélande', sn: 'Sénégal', ml: 'Mali', dk: 'Danemark', se: 'Suède', fi: 'Finlande', gb: 'Royaume-Uni', tv: 'Tuvalu', et: 'Éthiopie', gh: 'Ghana', gn: 'Guinée', cm: 'Cameroun', bj: 'Bénin', bf: 'Burkina Faso', cg: 'Congo', gw: 'Guinée-Bissau', tg: 'Togo', st: 'Sao Tomé-et-Principe', fr: 'France', it: 'Italie', ie: 'Irlande', be: 'Belgique', ru: 'Russie', si: 'Slovénie', sk: 'Slovaquie', cz: 'Tchéquie', bg: 'Bulgarie', jo: 'Jordanie', ae: 'Émirats arabes unis', kw: 'Koweït', ps: 'Palestine', ye: 'Yémen', sd: 'Soudan', tr: 'Turquie', tn: 'Tunisie', dz: 'Algérie', pk: 'Pakistan', az: 'Azerbaïdjan', my: 'Malaisie', co: 'Colombie', ve: 'Venezuela', hn: 'Honduras', jp: 'Japon', ca: 'Canada', ch: 'Suisse', at: 'Autriche', lv: 'Lettonie', pe: 'Pérou', ge: 'Géorgie' };
  var PETITS = { mc: [7.4, 43.7], tv: [179.2, -8.5], st: [6.6, 0.3], lu: [6.1, 49.8] };      // trop petits à cette échelle : un rond
  function pr(lon, lat) { return [lon / 180 * 1.6, -Math.sin(lat * Math.PI / 180) * 1.02]; }
  var CONTOURS = Array.isArray(R.MONDE) ? R.MONDE : [], chemins = null;      // gardé dès le chargement : jeux/monde.js, appelé plus tard, a une autre variable MONDE
  function faire() {
    chemins = []; CONTOURS.forEach(function (P) { if (P[0] === 'Antarctique') return; var d = ''; P[2].forEach(function (a) { var av = null; for (var i = 0; i < a.length; i += 2) { var lon = a[i] / 10; if (av !== null) { while (lon - av > 180) lon -= 360; while (lon - av < -180) lon += 360; } av = lon; var z = pr(lon, a[i + 1] / 10); d += (i ? 'L' : 'M') + z[0].toFixed(3) + ' ' + z[1].toFixed(3); } d += 'z'; }); chemins.push([P[0], d]); }); return chemins;
  }
  var W = { NOMS: NOMS, compte: 0 };
  // zoom : [ouest, nord, est, sud], en degrés ; allumes : les codes à colorier
  W.svg = function (x, y, w, h, allumes, zoom, ton) {
    var l = chemins || faire(), a = pr(zoom ? zoom[0] : -170, zoom ? zoom[1] : 80), b = pr(zoom ? zoom[2] : 180, zoom ? zoom[3] : -56), k = Math.min(w / (b[0] - a[0]), h / (b[1] - a[1])), tx = x + w / 2 - (a[0] + b[0]) / 2 * k, ty = y + h / 2 - (a[1] + b[1]) / 2 * k, noms = allumes.map(function (c) { return NOMS[c]; }), id = 'mo' + (W.compte = (W.compte + 1) % 50);
    var s = '<clipPath id="' + id + '"><rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '"/></clipPath><g clip-path="url(#' + id + ')"><rect x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" fill="url(#gCarte)"/><g transform="translate(' + tx.toFixed(1) + ' ' + ty.toFixed(1) + ') scale(' + k.toFixed(2) + ')" stroke-linejoin="round">';
    l.forEach(function (P) { var o = noms.indexOf(P[0]) >= 0; s += '<path d="' + P[1] + '" fill="' + (o ? ton || '#ff9238' : '#f1e6cb') + '" stroke="' + (o ? '#1d2440' : '#b7a57c') + '" stroke-width="' + ((o ? 1.3 : 0.7) / k).toFixed(5) + '"/>'; }); s += '</g>';
    allumes.forEach(function (c) { if (!PETITS[c]) return; var z = pr(PETITS[c][0], PETITS[c][1]); s += '<circle cx="' + (tx + z[0] * k).toFixed(1) + '" cy="' + (ty + z[1] * k).toFixed(1) + '" r="6" fill="' + (ton || '#ff9238') + '" stroke="#1d2440" stroke-width="2"/>'; }); return s + '</g>';
  };
  R.Monde = W; if (typeof module !== 'undefined' && module.exports) module.exports = W;
})(typeof window !== 'undefined' ? window : globalThis);
