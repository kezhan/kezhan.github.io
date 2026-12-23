// La ronde du temps : tous les dessins (SVG), faits main. Timi le petit loir, les ciels, les saisons, la roue de l'année,
// les poings, la ronde de la Terre autour du Soleil.
(function () {
'use strict';
var E = '#2b2540', POIL = '#c98a52', POIL2 = '#a96c3a', CLAIR = '#fbe9cf', ROSE = '#f6a79d';
var T = 'stroke="' + E + '" stroke-width="3" stroke-linejoin="round" stroke-linecap="round"';
var CALME = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : { matches: false };
var COUL_SAISON = ['#8fd694', '#ffd25e', '#f2a154', '#a9d6f5'], COUL_SAISON2 = ['#4aa85a', '#f2a100', '#c9641d', '#4f8fc7'];
var COUL_JOURS = ['#ff7a66', '#ffa94d', '#ffd43b', '#69c56f', '#4dabf7', '#7c7ff2', '#d67ae8'];
var MOIS_COURT = ['janv.', 'févr.', 'mars', 'avril', 'mai', 'juin', 'juil.', 'août', 'sept.', 'oct.', 'nov.', 'déc.'];
var n = 0;
function id() { return 'rt' + (++n); }
function svg(vb, dedans, cl) { return '<svg class="' + (cl || 'dessin') + '" viewBox="' + vb + '" aria-hidden="true" focusable="false">' + dedans + '</svg>'; }
function pol(cx, cy, r, a) { a = a * Math.PI / 180; return [(cx + r * Math.cos(a)).toFixed(1), (cy + r * Math.sin(a)).toFixed(1)]; }

/* ───────── Timi ───────── o : { habit: 'hiver' | 'ete' | 'pluie' | 'pyjama', dort, bras: 'haut', bouche: 'o' } ; dessiné dans 120 × 150 */
function timiG(o) {
  o = o || {};
  var s = '', h = o.habit;
  s += '<path d="M82 124c30 8 42-24 24-42 0 16-12 24-26 24z" fill="' + POIL2 + '" ' + T + '/>';
  s += '<path d="M97 112c8-4 11-12 9-20" fill="none" stroke="' + E + '" stroke-width="2" stroke-linecap="round" opacity=".45"/>';
  // pieds
  var pied = h === 'pluie' ? '#3fbf9f' : h === 'hiver' ? '#7a4e2b' : POIL2;
  s += '<ellipse cx="45" cy="141" rx="14" ry="7.5" fill="' + pied + '" ' + T + '/><ellipse cx="75" cy="141" rx="14" ry="7.5" fill="' + pied + '" ' + T + '/>';
  if (h === 'pluie') s += '<path d="M34 128h22v10H34zM64 128h22v10H64z" fill="#3fbf9f" ' + T + '/>';
  // corps
  var corps = h === 'hiver' ? '#4f7fd1' : h === 'pluie' ? '#ffcf3f' : h === 'pyjama' ? '#9db7f5' : POIL;
  s += '<ellipse cx="60" cy="107" rx="30" ry="32" fill="' + corps + '" ' + T + '/>';
  if (!h) s += '<ellipse cx="60" cy="112" rx="18" ry="21" fill="' + CLAIR + '"/>';
  if (h === 'ete') s += '<path d="M31 112c2 16 12 27 29 27s27-11 29-27c-18 6-40 6-58 0z" fill="#ff6b5a" ' + T + '/><path d="M60 118v20" stroke="' + E + '" stroke-width="2.5"/><ellipse cx="60" cy="101" rx="17" ry="13" fill="' + CLAIR + '"/>';
  if (h === 'hiver') s += '<path d="M60 84v54" stroke="' + E + '" stroke-width="2.5"/><circle cx="66" cy="104" r="2.6" fill="' + E + '"/><circle cx="66" cy="120" r="2.6" fill="' + E + '"/>';
  if (h === 'pluie') s += '<path d="M60 84v54" stroke="' + E + '" stroke-width="2.5"/><circle cx="54" cy="104" r="2.6" fill="' + E + '"/><circle cx="54" cy="120" r="2.6" fill="' + E + '"/>';
  if (h === 'pyjama') s += '<circle cx="50" cy="102" r="3" fill="#fff"/><circle cx="70" cy="112" r="3" fill="#fff"/><circle cx="54" cy="124" r="3" fill="#fff"/><circle cx="72" cy="95" r="3" fill="#fff"/>';
  // bras
  var manche = h === 'hiver' ? '#4f7fd1' : h === 'pluie' ? '#ffcf3f' : h === 'pyjama' ? '#9db7f5' : POIL;
  if (o.bras === 'haut') s += '<ellipse cx="27" cy="82" rx="7.5" ry="15" transform="rotate(-28 27 82)" fill="' + manche + '" ' + T + '/><ellipse cx="93" cy="82" rx="7.5" ry="15" transform="rotate(28 93 82)" fill="' + manche + '" ' + T + '/>';
  else s += '<ellipse cx="32" cy="106" rx="7.5" ry="14" transform="rotate(16 32 106)" fill="' + manche + '" ' + T + '/><ellipse cx="88" cy="106" rx="7.5" ry="14" transform="rotate(-16 88 106)" fill="' + manche + '" ' + T + '/>';
  // oreilles et tête
  s += '<circle cx="31" cy="29" r="15" fill="' + POIL + '" ' + T + '/><circle cx="31" cy="30" r="7.5" fill="' + ROSE + '"/><circle cx="89" cy="29" r="15" fill="' + POIL + '" ' + T + '/><circle cx="89" cy="30" r="7.5" fill="' + ROSE + '"/>';
  if (h === 'pluie') s += '<path d="M20 60c-4-36 16-56 40-56s44 20 40 56c-6 10-14 16-22 18H42c-8-2-16-8-22-18z" fill="#ffcf3f" ' + T + '/>';
  s += '<ellipse cx="60" cy="55" rx="37" ry="32" fill="' + POIL + '" ' + T + '/>';
  s += '<path d="M33 44c5-12 15-12 18 4M87 44c-5-12-15-12-18 4" fill="' + POIL2 + '" opacity=".55"/>';
  s += '<ellipse cx="60" cy="67" rx="21" ry="15" fill="' + CLAIR + '"/>';
  s += '<circle cx="33" cy="66" r="6.5" fill="' + ROSE + '" opacity=".75"/><circle cx="87" cy="66" r="6.5" fill="' + ROSE + '" opacity=".75"/>';
  // yeux
  if (o.dort) s += '<path d="M39 53c4 5 10 5 14 0M67 53c4 5 10 5 14 0" fill="none" ' + T + '/>';
  else s += '<g class="yeux"><circle cx="46" cy="52" r="6.2" fill="' + E + '"/><circle cx="74" cy="52" r="6.2" fill="' + E + '"/><circle cx="48" cy="49.6" r="2.2" fill="#fff"/><circle cx="76" cy="49.6" r="2.2" fill="#fff"/></g>';
  s += '<ellipse cx="60" cy="61" rx="4.6" ry="3.4" fill="#8a4a3a"/>';
  if (o.dort) s += '<path d="M56 70c3 2 5 2 8 0" fill="none" ' + T + '/>';
  else if (o.bouche === 'o') s += '<ellipse cx="60" cy="72" rx="4.5" ry="5.5" fill="#8a4a3a" stroke="' + E + '" stroke-width="2.5"/>';
  else s += '<path d="M51 68c4 8 14 8 18 0z" fill="#fff" ' + T + '/>';
  s += '<path d="M22 60l-12-3M22 67l-12 3M98 60l12-3M98 67l12 3" stroke="' + E + '" stroke-width="2" stroke-linecap="round" opacity=".5"/>';
  // sur la tête et autour du cou
  if (h === 'hiver') {
    s += '<path d="M25 44c0-26 16-38 35-38s35 12 35 38c-22-8-48-8-70 0z" fill="#ff6b5a" ' + T + '/><path d="M23 46c22-9 52-9 74 0v-9c-22-9-52-9-74 0z" fill="#fff" ' + T + '/><circle cx="60" cy="5" r="8" fill="#fff" ' + T + '/>';
    s += '<path d="M32 82c18 8 38 8 56 0l2 10c-20 8-40 8-60 0z" fill="#ffc93c" ' + T + '/><path d="M72 88l14-2 4 30-14 2z" fill="#ffc93c" ' + T + '/><path d="M76 108l12-2M75 100l12-2" stroke="' + E + '" stroke-width="2"/>';
  }
  if (h === 'ete') s += '<ellipse cx="60" cy="30" rx="50" ry="9" fill="#ffd97a" ' + T + '/><path d="M33 29c0-20 12-27 27-27s27 7 27 27c-18 4-36 4-54 0z" fill="#ffe7a3" ' + T + '/><path d="M33 25c18 4 36 4 54 0" fill="none" stroke="#ff6b5a" stroke-width="5"/>';
  if (h === 'pluie') s += '<path d="M24 42c4-22 18-32 36-32s32 10 36 32c-10-10-22-15-36-15s-26 5-36 15z" fill="#ffcf3f" ' + T + '/>';
  if (h === 'pyjama') s += '<path d="M28 38c4-20 16-30 32-30 14 0 24 6 30 18 8 2 14 10 12 20l-8-2c-18-8-44-10-66-6z" fill="#7f9ae8" ' + T + '/><circle cx="103" cy="50" r="7" fill="#fff" ' + T + '/>';
  return s;
}
function timi(o) { return svg('-6 -8 132 162', '<g class="timi-corps">' + timiG(o) + '</g>', 'dessin timi ' + ((o && o.cl) || '')); }
function timiEn(x, y, k, o) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')">' + timiG(o) + '</g>'; }

/* ───────── les moments de la journée ───────── m : 0 matin, 1 midi, 2 soir, 3 nuit ; quoi : 'tout', 'ciel', 'activite' */
var CIELS = [['#ffe3a6', '#ffc7a8', '#c8e9ff'], ['#58b9f5', '#9ad8ff', '#d6f1ff'], ['#5b4a9c', '#f0739a', '#ffb65c'], ['#141a45', '#27306b', '#3d4a8f']];
function rayons(cx, cy, r1, r2, k, c) { var s = ''; for (var i = 0; i < k; i++) { var a = pol(cx, cy, r1, i * 360 / k), b = pol(cx, cy, r2, i * 360 / k); s += '<path d="M' + a[0] + ' ' + a[1] + 'L' + b[0] + ' ' + b[1] + '" stroke="' + c + '" stroke-width="4" stroke-linecap="round"/>'; } return s; }
function etoile(x, y, r, c) { var p = ''; for (var i = 0; i < 10; i++) { var q = pol(x, y, i % 2 ? r * 0.45 : r, -90 + i * 36); p += (i ? 'L' : 'M') + q[0] + ' ' + q[1]; } return '<path d="' + p + 'Z" fill="' + (c || '#ffe680') + '"/>'; }
function nuage(x, y, k, c) { return '<g transform="translate(' + x + ' ' + y + ') scale(' + k + ')" fill="' + (c || '#fff') + '"><ellipse cx="0" cy="0" rx="22" ry="11"/><ellipse cx="-12" cy="-7" rx="12" ry="10"/><ellipse cx="6" cy="-10" rx="14" ry="12"/></g>'; }
function maison(x, y, allume) {
  return '<g transform="translate(' + x + ' ' + y + ')"><path d="M0 22h40v28H0z" fill="#fff3d9" ' + T + '/><path d="M-6 24L20 2l26 22z" fill="#e2634f" ' + T + '/><path d="M24 30h10v10H24z" fill="' + (allume ? '#ffe066' : '#9cc9ea') + '" ' + T + '/><path d="M7 34h10v16H7z" fill="#b07a3c" ' + T + '/></g>';
}
function cielG(m, tout) {
  var sx = tout ? 34 : m === 0 ? 52 : 150, mx = tout ? 46 : 100;
  var g = id(), c = CIELS[m], s = '<defs><linearGradient id="' + g + '" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="' + c[0] + '"/><stop offset=".6" stop-color="' + c[1] + '"/><stop offset="1" stop-color="' + c[2] + '"/></linearGradient></defs>';
  s += '<rect width="200" height="140" fill="url(#' + g + ')"/>';
  if (m === 0) s += '<g class="astre">' + rayons(sx, 100, 30, 44, 12, '#ffb52e') + '<circle cx="' + sx + '" cy="100" r="24" fill="#ffd23f" stroke="#f2a100" stroke-width="3"/></g>' + nuage(150, 36, 0.8, '#fff6ea') + '<path d="M118 52q5-6 10 0q5-6 10 0" fill="none" stroke="' + E + '" stroke-width="2.5" stroke-linecap="round"/>';
  if (m === 1) s += '<g class="astre">' + rayons(mx, 34, 26, 38, 12, '#ffb52e') + '<circle cx="' + mx + '" cy="34" r="21" fill="#ffd23f" stroke="#f2a100" stroke-width="3"/></g>' + nuage(tout ? 120 : 38, tout ? 30 : 48, 0.9) + nuage(170, 58, 0.7);
  if (m === 2) s += '<g class="astre"><circle cx="' + sx + '" cy="102" r="25" fill="#ff7b3d" stroke="#e2452a" stroke-width="3"/></g>' + nuage(tout ? 120 : 60, 40, 0.9, '#ffc0b0') + etoile(tout ? 180 : 30, 22, 6) + '<path d="M0 78h200" stroke="#ffd9a0" stroke-width="2" opacity=".5"/>';
  if (m === 3) s += '<g class="astre"><path d="M150 18a24 24 0 1 0 18 40a20 20 0 1 1-18-40z" fill="#fff4c2" stroke="#e8d48a" stroke-width="2.5"/></g>' + etoile(40, 26, 7) + etoile(86, 16, 5) + etoile(108, 48, 4) + etoile(22, 62, 4) + etoile(184, 80, 5) + etoile(64, 58, 3);
  var herbe = ['#9fd67a', '#7fcf6a', '#7c6a8f', '#2d3f6e'][m], herbe2 = ['#7cc365', '#5fb857', '#5e4e7a', '#22305a'][m];
  s += '<path d="M0 104c40-16 80-12 110 0s60 8 90-4v40H0z" fill="' + herbe + '"/><path d="M0 120c50-12 120-10 200 0v20H0z" fill="' + herbe2 + '"/>';
  return s;
}
function table(x, y) { return '<g transform="translate(' + x + ' ' + y + ')"><path d="M0 0h74v8H0z" fill="#d39a58" ' + T + '/><path d="M8 8v30M66 8v30" stroke="' + E + '" stroke-width="4" stroke-linecap="round"/></g>'; }
function activiteG(m) {
  var s = '';
  if (m === 0) s += timiEn(26, 34, 0.66, { bras: 'haut', habit: 'pyjama' }) + table(104, 96) + '<path d="M124 82h30c0 12-6 14-15 14s-15-2-15-14z" fill="#fff" ' + T + '/><path d="M132 74c-3-5 3-7 0-12M146 74c-3-5 3-7 0-12" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".9"/><path d="M160 88h14l-2 8h-10z" fill="#e8b76a" ' + T + '/>';
  if (m === 1) s += timiEn(26, 34, 0.66, {}) + table(104, 96) + '<ellipse cx="141" cy="92" rx="22" ry="5.5" fill="#fff" ' + T + '/><path d="M128 90c2-9 24-9 26 0z" fill="#69c56f" ' + T + '/><circle cx="136" cy="84" r="4" fill="#ff6b5a"/><circle cx="146" cy="85" r="4" fill="#ffa94d"/><path d="M112 78v16M170 78v16M167 78v6M173 78v6" stroke="' + E + '" stroke-width="2.5" stroke-linecap="round"/>';
  if (m === 2) s += timiEn(34, 34, 0.66, { habit: 'pyjama' }) + '<path d="M62 104l22-6 22 6v18l-22-6-22 6z" fill="#fff" ' + T + '/><path d="M84 98v18" stroke="' + E + '" stroke-width="2.5"/><path d="M146 132v-46" stroke="' + E + '" stroke-width="4" stroke-linecap="round"/><path d="M130 86l8-22h16l8 22z" fill="#ffd23f" ' + T + '/><path d="M134 132h24" stroke="' + E + '" stroke-width="4" stroke-linecap="round"/><ellipse cx="146" cy="96" rx="22" ry="8" fill="#ffe680" opacity=".45"/>';
  if (m === 3) s += '<g transform="translate(24 62)"><path d="M0 30h150v32H0z" fill="#b07a3c" ' + T + '/><path d="M-2 4v60M152 22v42" stroke="' + E + '" stroke-width="6" stroke-linecap="round"/><ellipse cx="30" cy="26" rx="26" ry="10" fill="#fff" ' + T + '/></g>' + timiEn(22, 34, 0.52, { dort: true, habit: 'pyjama' }) +
    '<path d="M62 88c30-14 70-10 112 4v30H62z" fill="#6f8fe6" ' + T + '/><path d="M62 96c30-12 70-8 112 4" fill="none" stroke="#fff" stroke-width="4" stroke-dasharray="2 10" stroke-linecap="round"/><g class="zzz" fill="#fff" font-family="Baloo 2,sans-serif" font-weight="800"><text x="96" y="62" font-size="18">z</text><text x="110" y="46" font-size="22">z</text><text x="128" y="28" font-size="26">Z</text></g>';
  return s;
}
var INTERIEURS = ['#ffe9c4', '#fff3d6', '#f6cfa8', '#3d4a8f'];
function moment(m, quoi) {
  var s;
  if (quoi === 'activite') s = '<rect width="200" height="140" fill="' + INTERIEURS[m === 3 ? 3 : 1] + '"/><path d="M0 132h200v8H0z" fill="#d7b98c"/>' + activiteG(m);
  else if (quoi === 'ciel') s = cielG(m) + maison(m === 2 ? 30 : 128, 62, m >= 2);
  else s = cielG(m, true) + (m === 3 ? activiteG(m) : '<g transform="translate(46 30) scale(.79)">' + activiteG(m) + '</g>');
  return svg('0 0 200 140', s, 'dessin vignette');
}

/* ───────── les saisons ───────── s : 0 printemps, 1 été, 2 automne, 3 hiver ; o : { pluie, timi: habit ou '' } */
function fleur(x, y, c, k) { var s = '<g transform="translate(' + x + ' ' + y + ') scale(' + (k || 1) + ')"><path d="M0 0v12" stroke="#3f9a4d" stroke-width="2.5" stroke-linecap="round"/>'; for (var i = 0; i < 5; i++) { var p = pol(0, 0, 4.2, i * 72 - 90); s += '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="3.4" fill="' + c + '"/>'; } return s + '<circle r="2.6" fill="#ffd23f"/></g>'; }
function flocon(x, y, r, c) { var s = ''; for (var i = 0; i < 3; i++) { var a = pol(x, y, r, i * 60), b = pol(x, y, r, i * 60 + 180); s += '<path d="M' + a[0] + ' ' + a[1] + 'L' + b[0] + ' ' + b[1] + '"/>'; } return '<g stroke="' + (c || '#fff') + '" stroke-width="' + Math.max(1.6, r / 3) + '" stroke-linecap="round">' + s + '</g>'; }
function feuille(x, y, a, c, k) { return '<path transform="translate(' + x + ' ' + y + ') rotate(' + a + ') scale(' + (k || 1) + ')" d="M0-8c7 2 8 10 0 16c-8-6-7-14 0-16z" fill="' + c + '" stroke="' + E + '" stroke-width="1.2"/>'; }
function arbre(s) {
  var t = '<path d="M56 126c2-22 0-34-6-50l8 4c0-10 2-16 6-22c2 8 2 14 2 20l10-8c-6 16-8 34-6 56z" fill="#8a5a33" ' + T + '/>';
  var feuilles = function (c1, c2) { return '<g class="houppier"><circle cx="38" cy="58" r="22" fill="' + c1 + '" ' + T + '/><circle cx="84" cy="56" r="22" fill="' + c1 + '" ' + T + '/><circle cx="61" cy="36" r="27" fill="' + c1 + '" ' + T + '/><circle cx="61" cy="58" r="20" fill="' + c1 + '"/><path d="M44 30c6-8 16-10 24-6M30 56c2-6 6-9 11-10" fill="none" stroke="' + c2 + '" stroke-width="4" stroke-linecap="round"/></g>'; };
  if (s === 0) t += feuilles('#bfe6a1', '#e6f7d2') + [[40, 44], [62, 24], [80, 46], [30, 62], [60, 52], [90, 62], [50, 68], [72, 34]].map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="5" fill="#ffb3cf" stroke="#f277a6" stroke-width="1.5"/>'; }).join('');
  if (s === 1) t += feuilles('#4fb45d', '#8bd58f') + [[42, 50], [70, 30], [84, 60], [56, 62]].map(function (p) { return '<circle cx="' + p[0] + '" cy="' + p[1] + '" r="4.6" fill="#ff5b4d" stroke="' + E + '" stroke-width="1.4"/>'; }).join('');
  if (s === 2) t += feuilles('#f29a3a', '#ffd06b') + '<g class="tombe">' + feuille(22, 84, 30, '#e2542f') + feuille(98, 92, -40, '#ffc93c') + feuille(112, 70, 60, '#f29a3a') + feuille(14, 104, -20, '#ffc93c') + '</g>';
  if (s === 3) t += '<path d="M58 66c-10-10-20-14-28-14M62 60c-2-14-2-22 2-32M68 68c10-12 18-16 28-18M40 54c-2-6-2-10 0-14M88 52c0-6 2-10 6-12" fill="none" stroke="#8a5a33" stroke-width="5" stroke-linecap="round"/><path d="M30 50c8-1 16 3 22 8M62 30c1 6 1 12 0 18M74 60c6-6 12-9 20-10" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/>';
  return t;
}
function saison(s, o) {
  o = o || {};
  var g = id(), ciel = [['#bfe8ff', '#e9f8ff'], ['#4db4f5', '#bfe8ff'], ['#c9d3e6', '#f6e3c4'], ['#b9c8e6', '#eef4ff']][s];
  if (o.pluie) ciel = ['#9aa8c4', '#d8deea'];
  var d = '<defs><linearGradient id="' + g + '" x1="0" y1="0" x2="0" y2="1"><stop offset="0" stop-color="' + ciel[0] + '"/><stop offset="1" stop-color="' + ciel[1] + '"/></linearGradient></defs><rect width="200" height="140" fill="url(#' + g + ')"/>';
  var sol = ['#8fd67a', '#b6d96a', '#d9b36a', '#fff'][s], sol2 = ['#6fc35f', '#f0d264', '#c4944c', '#e3edfa'][s];
  if (s === 1) d += '<g class="astre">' + rayons(160, 30, 24, 36, 12, '#ffb52e') + '<circle cx="160" cy="30" r="20" fill="#ffd23f" stroke="#f2a100" stroke-width="3"/></g>';
  if (s === 0) d += '<circle cx="164" cy="28" r="15" fill="#ffe27a"/>' + nuage(120, 30, 0.7) + '<path d="M132 60q5-6 10 0q5-6 10 0" fill="none" stroke="' + E + '" stroke-width="2.5" stroke-linecap="round"/>';
  if (s === 2 || o.pluie) d += nuage(150, 30, 1.1, '#8f9bb8') + nuage(96, 22, 0.8, '#a9b3cb');
  if (s === 3 && !o.pluie) d += nuage(150, 26, 0.9, '#fff');
  d += '<path d="M0 108c50-14 120-12 200-2v34H0z" fill="' + sol + '"/><path d="M0 124c60-10 130-8 200 0v16H0z" fill="' + sol2 + '"/>';
  d += arbre(s);
  if (s === 0) d += fleur(112, 112, '#ff8fb3') + fleur(132, 120, '#fff') + fleur(18, 118, '#c79bf2') + fleur(176, 112, '#ff8fb3') + fleur(156, 122, '#ffd23f', 0.9);
  if (s === 1) d += '<g stroke="#d99a16" stroke-width="2.5" stroke-linecap="round">' + [108, 118, 128, 138, 174, 184].map(function (x, i) { return '<path d="M' + x + ' 128v-' + (16 + i % 3 * 3) + '"/><ellipse cx="' + x + '" cy="' + (108 - i % 3 * 3) + '" rx="2.6" ry="6" fill="#f2c230" stroke="none"/>'; }).join('') + '</g>';
  if (s === 2) d += '<path d="M150 126v-8" stroke="' + E + '" stroke-width="5" stroke-linecap="round"/><path d="M138 118c2-14 22-14 24 0z" fill="#e2452a" ' + T + '/><circle cx="146" cy="113" r="2" fill="#fff"/><circle cx="154" cy="112" r="2" fill="#fff"/>' + feuille(120, 126, 70, '#e2542f') + feuille(178, 122, -60, '#ffc93c') + feuille(98, 132, 20, '#f29a3a');
  if (s === 3) d += '<g ' + T + '><circle cx="152" cy="112" r="15" fill="#fff"/><circle cx="152" cy="90" r="10.5" fill="#fff"/></g><circle cx="148.5" cy="88" r="1.8" fill="' + E + '"/><circle cx="155.5" cy="88" r="1.8" fill="' + E + '"/><path d="M152 92l9 3-9 1z" fill="#ff8a3d"/><path d="M142 99c7 4 13 4 20 0" fill="none" stroke="#ff6b5a" stroke-width="4" stroke-linecap="round"/>';
  if (o.pluie) { d += '<g class="pluie" stroke="#5b8fd6" stroke-width="3" stroke-linecap="round">'; for (var i = 0; i < 16; i++) d += '<path d="M' + (12 + i * 12) + ' ' + (44 + (i * 37) % 60) + 'l-4 10"/>'; d += '</g>'; }
  else if (s === 3) { d += '<g class="neige">'; for (var k = 0; k < 14; k++) d += flocon(10 + k * 14, 14 + (k * 47) % 90, 3 + k % 3, '#fff'); d += '</g>'; }
  if (o.timi !== undefined) d += timiEn(92, 52, 0.56, { habit: o.timi || null, bouche: o.timi ? '' : 'o' });
  return svg('0 0 200 140', d, 'dessin vignette');
}
function chambre(h) {
  var d = '<rect width="200" height="140" fill="#4a4f9c"/><path d="M0 118h200v22H0z" fill="#8a6a4a"/>';
  d += '<path d="M18 22h46v44H18z" fill="#141a45" ' + T + '/><path d="M41 22v44M18 44h46" stroke="' + E + '" stroke-width="3"/><path d="M52 30a8 8 0 1 0 6 13a7 7 0 1 1-6-13z" fill="#fff4c2"/>' + etoile(28, 34, 4) + etoile(34, 56, 3);
  d += '<g transform="translate(112 74)"><path d="M0 22h80v24H0z" fill="#b07a3c" ' + T + '/><path d="M-2 0v48M82 14v34" stroke="' + E + '" stroke-width="5" stroke-linecap="round"/><ellipse cx="18" cy="19" rx="16" ry="7" fill="#fff" ' + T + '/><path d="M34 14c14-6 30-4 46 4v14H34z" fill="#6f8fe6" ' + T + '/></g>';
  d += '<path d="M92 118v-34" stroke="' + E + '" stroke-width="3" stroke-linecap="round"/><path d="M82 84l5-16h10l5 16z" fill="#ffd23f" ' + T + '/><ellipse cx="92" cy="92" rx="22" ry="8" fill="#ffe680" opacity=".3"/>';
  d += timiEn(22, 52, 0.56, { habit: h || null, bouche: h ? '' : 'o' });
  return svg('0 0 200 140', d, 'dessin vignette');
}
function tenue(h) { return svg('-12 -14 144 172', '<rect x="-12" y="-14" width="144" height="172" fill="#fff7e6"/>' + timiG({ habit: h, dort: false }), 'dessin vignette'); }
function icone(s, x, y, k) {
  var d = s === 0 ? fleur(0, -3, '#ff8fb3', 2.2) : s === 1 ? rayons(0, 0, 12, 18, 10, '#f2a100') + '<circle r="10" fill="#ffd23f" stroke="#f2a100" stroke-width="2"/>'
    : s === 2 ? feuille(0, 0, 25, '#e2542f', 2.1) : flocon(0, 0, 15, '#2f6fb0');
  return '<g transform="translate(' + x + ' ' + y + ') scale(' + (k || 1) + ')">' + d + '</g>';
}

/* ───────── la roue de l'année ───────── o : { saisons, eteints (mois gris tant qu'ils ne sont pas rangés), centre } */
function secteur(r1, r2, a1, a2) {
  var p = pol(0, 0, r2, a1), q = pol(0, 0, r2, a2), r = pol(0, 0, r1, a2), s = pol(0, 0, r1, a1), g = a2 - a1 > 180 ? 1 : 0;
  return 'M' + p[0] + ' ' + p[1] + 'A' + r2 + ' ' + r2 + ' 0 ' + g + ' 1 ' + q[0] + ' ' + q[1] + 'L' + r[0] + ' ' + r[1] + 'A' + r1 + ' ' + r1 + ' 0 ' + g + ' 0 ' + s[0] + ' ' + s[1] + 'Z';
}
var COUL_MOIS = ['#9fd0f2', '#b9dcf5', '#a8e0b0', '#8fd694', '#79cc86', '#ffe27a', '#ffd25e', '#ffc04d', '#f5b267', '#f2a154', '#e59a6a', '#a9d6f5'];
var DUREES = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31];
function angle(m, j) { return -90 + ((m - 1) + (j - 1) / DUREES[m - 1]) * 30; }   // janvier commence en haut, la roue tourne comme une horloge
function roue(o) {
  o = o || {};
  var MOIS = window.Dates.MOIS, SA = window.Dates.SAISONS, DEB = window.Dates.DEBUTS, s = '', i;
  s += '<circle r="206" fill="' + E + '"/><circle r="201" fill="#fff7e6"/>';
  s += '<g class="tourne">';
  for (i = 0; i < 12; i++) {
    var a = -90 + i * 30, mid = a + 15;
    s += '<g class="mois' + (o.eteints ? ' eteint' : '') + '" data-m="' + (i + 1) + '"><path d="' + secteur(146, 198, a, a + 30) + '" fill="' + COUL_MOIS[i] + '" stroke="' + E + '" stroke-width="2.5"/>' +
      '<text transform="rotate(' + (mid + 90) + ') translate(0 -166)" text-anchor="middle" font-size="' + (MOIS[i].length > 8 ? 14.5 : 17) + '">' + MOIS[i] + '</text>' +
      '<text class="rang" transform="rotate(' + (mid + 90) + ') translate(0 -183)" text-anchor="middle" font-size="11">' + (i + 1) + '</text></g>';
  }
  s += '<g class="anneau' + (o.saisons ? '' : ' cache') + '">';
  for (i = 0; i < 4; i++) {
    var a1 = angle(DEB[i].m, DEB[i].j), a2 = angle(DEB[(i + 1) % 4].m, DEB[(i + 1) % 4].j); if (a2 < a1) a2 += 360;
    var m2 = (a1 + a2) / 2, pi = pol(0, 0, 110, m2 + 22);
    s += '<path d="' + secteur(92, 144, a1, a2) + '" fill="' + COUL_SAISON[i] + '" stroke="' + E + '" stroke-width="2.5"/>' + '<g transform="rotate(' + (m2 + 112) + ' ' + pi[0] + ' ' + pi[1] + ')">' + icone(i, pi[0], pi[1], 0.95) + '</g>' +
      '<text transform="rotate(' + (m2 + 80) + ') translate(0 -112)" text-anchor="middle" font-size="19" class="nomsaison">' + SA[i] + '</text>';
  }
  s += '</g></g>';
  s += '<circle r="90" fill="#fff7e6" stroke="' + E + '" stroke-width="3"/>';
  s += o.centre === 'vide' ? '' : o.centre === 'timi' ? '<g class="au-centre">' + timiEn(-52, -66, 0.88, { bras: 'haut' }) + '</g>' : '<g class="soleil">' + rayons(0, 0, 54, 74, 16, '#ffb52e') + '<circle r="48" fill="#ffd23f" stroke="#f2a100" stroke-width="4"/><circle cx="-16" cy="-8" r="5" fill="' + E + '"/><circle cx="16" cy="-8" r="5" fill="' + E + '"/><path d="M-18 12c10 14 26 14 36 0" fill="none" ' + T + '/><circle cx="-28" cy="8" r="7" fill="#ff9d6b" opacity=".7"/><circle cx="28" cy="8" r="7" fill="#ff9d6b" opacity=".7"/></g>';
  s += '<path class="repere" d="M-15 -224h30l-15 26z" fill="#ff6b5a" ' + T + '/>';
  return svg('-212 -228 424 440', s, 'dessin roue');
}
// la roue des quatre saisons des petits : q[i] vrai si le quart est posé
function roue4(q) {
  var s = '<circle r="206" fill="' + E + '"/><g class="tourne">', i;
  for (i = 0; i < 4; i++) {
    var a = -135 + i * 90, p = pol(0, 0, 122, a + 45);
    s += '<g class="quart' + (q[i] ? ' pose' : '') + '" data-s="' + i + '"><path d="' + secteur(62, 200, a, a + 90) + '" fill="' + (q[i] ? COUL_SAISON[i] : '#fff7e6') + '" stroke="' + E + '" stroke-width="3"/>' +
      (q[i] ? scenette(i, p[0], p[1]) : '<g transform="translate(' + p[0] + ' ' + p[1] + ')"><text class="qm" y="22" text-anchor="middle" font-size="64" fill="#cdbfa6">?</text></g>') + '</g>';
  }
  s += '</g><circle r="60" fill="#ffd23f" stroke="' + E + '" stroke-width="3"/>' + rayons(0, 0, 36, 50, 12, '#f2a100') + '<circle r="30" fill="#ffe680" stroke="#f2a100" stroke-width="3"/>';
  s += '<path class="repere" d="M-15 -224h30l-15 26z" fill="#ff6b5a" ' + T + '/>';
  return svg('-212 -228 424 440', s, 'dessin roue');
}
function scenette(i, x, y) {
  var c = '<g transform="translate(' + x + ' ' + y + ') rotate(' + (i * 90) + ')"><g transform="scale(1.9)">';
  if (i === 0) c += fleur(-14, -6, '#ff8fb3', 1.5) + fleur(10, -12, '#fff', 1.3) + fleur(2, 6, '#c79bf2', 1.2);
  if (i === 1) c += rayons(0, 0, 14, 22, 12, '#f2a100') + '<circle r="12" fill="#ffd23f" stroke="#f2a100" stroke-width="2"/>';
  if (i === 2) c += feuille(-10, -4, 30, '#e2542f', 1.8) + feuille(10, 2, -30, '#ffc93c', 1.6) + feuille(0, 14, 80, '#f29a3a', 1.2);
  if (i === 3) c += flocon(-10, -6, 11, '#2f6fb0') + flocon(12, 4, 8, '#2f6fb0') + flocon(-4, 14, 6, '#2f6fb0');
  return c + '</g></g>';
}

/* ───────── les jours : un petit train ───────── */
function wagon(i, o) {
  o = o || {};
  var c = o.vide ? '#fff7e6' : COUL_JOURS[i], nom = window.Dates.JOURS[i];
  return svg('0 0 100 86', '<path d="M6 16h88a6 6 0 0 1 6 6v36a6 6 0 0 1-6 6H6a6 6 0 0 1-6-6V22a6 6 0 0 1 6-6z" transform="translate(0 -2)" fill="' + c + '" ' + T + (o.vide ? ' stroke-dasharray="7 7"' : '') + '/>' +
    '<circle cx="24" cy="70" r="11" fill="#fff" ' + T + '/><circle cx="76" cy="70" r="11" fill="#fff" ' + T + '/><circle cx="24" cy="70" r="3" fill="' + E + '"/><circle cx="76" cy="70" r="3" fill="' + E + '"/>' +
    '<text x="50" y="' + (o.vide ? 52 : 45) + '" text-anchor="middle" font-size="' + (o.vide ? 36 : nom.length > 7 ? 16.5 : 19) + '">' + (o.vide ? (o.q ? '?' : '') : nom) + '</text>', 'dessin wagon');
}
function loco() {
  return svg('0 0 110 86', '<path d="M8 28h50V8h36v54H8z" fill="#ff6b5a" ' + T + '/><path d="M66 16h20v18H66z" fill="#cfeeff" ' + T + '/><path d="M18 28V12h16v16" fill="#2b2540" ' + T + '/><g class="fumee" fill="#fff"><circle cx="26" cy="4" r="6"/><circle cx="14" cy="-4" r="4"/></g>' +
    '<circle cx="28" cy="68" r="13" fill="#fff" ' + T + '/><circle cx="78" cy="68" r="13" fill="#fff" ' + T + '/><circle cx="28" cy="68" r="3.5" fill="' + E + '"/><circle cx="78" cy="68" r="3.5" fill="' + E + '"/>', 'dessin wagon loco');
}

/* ───────── le gâteau d'anniversaire ───────── */
function gateau(nb, souffle) {
  var s = '<ellipse cx="130" cy="176" rx="118" ry="16" fill="#fff" ' + T + '/>';
  s += '<path d="M30 110h200v56a12 12 0 0 1-12 12H42a12 12 0 0 1-12-12z" fill="#f7c59f" ' + T + '/>';
  s += '<path d="M30 110h200v18c-10 12-22 12-33 0c-11 12-23 12-34 0c-11 12-22 12-33 0c-11 12-23 12-34 0c-11 12-22 12-33 0c-11 12-22 10-33 0z" fill="#ff8fb3" ' + T + '/>';
  s += '<path d="M30 150h200" stroke="#fff" stroke-width="6" stroke-dasharray="1 16" stroke-linecap="round"/>';
  for (var i = 0; i < nb; i++) {
    var x = 130 + (i - (nb - 1) / 2) * Math.min(26, 190 / Math.max(nb, 1)), c = COUL_JOURS[(i * 2 + 4) % 7];
    s += '<g class="bougie"><path d="M' + (x - 5) + ' 66h10v46h-10z" fill="' + c + '" ' + T + '/><path d="M' + (x - 5) + ' 80l10-6M' + (x - 5) + ' 96l10-6" stroke="#fff" stroke-width="3"/>' +
      (souffle ? '<path d="M' + x + ' 62c-4-8 4-10 0-18" fill="none" stroke="#b9b3c9" stroke-width="3" stroke-linecap="round"/>' : '<path class="flamme" d="M' + x + ' 40c8 10 8 18 0 22c-8-4-8-12 0-22z" fill="#ffb52e" stroke="#ff6b5a" stroke-width="2.5"/>') + '</g>';
  }
  return svg('0 20 260 180', s, 'dessin gateau');
}

/* ───────── l'astuce des poings ───────── o : { noms, mois (celui qu'on montre) } */
function poings(o) {
  o = o || {};
  var s = '', PEAU = '#f3c9a0', OMBRE = '#dca878', xs = [40, 94, 148, 202, 278, 332, 386, 440], m = 0, i, pts = [];
  var main = function (x0, pouce) {
    return '<path d="M' + (x0 - 22) + ' 100c-6 44 2 74 18 92h170c18-18 26-48 20-92z" fill="' + PEAU + '" ' + T + '/>' +
      '<ellipse cx="' + pouce + '" cy="188" rx="34" ry="13" fill="' + PEAU + '" ' + T + '/><path d="M' + (x0 + 6) + ' 164h150" stroke="' + OMBRE + '" stroke-width="3" stroke-linecap="round"/>';
  };
  s += main(40, 184) + main(278, 296);
  for (i = 0; i < 8; i++) s += '<circle cx="' + xs[i] + '" cy="92" r="24" fill="' + PEAU + '" ' + T + '/><path d="M' + (xs[i] - 10) + ' 83c5-5 15-5 20 0" fill="none" stroke="' + OMBRE + '" stroke-width="3" stroke-linecap="round"/>';
  // les mois : bosse, creux, bosse… ; juillet et août sont deux bosses voisines, une sur chaque poing
  for (i = 0; i < 7; i++) pts.push({ x: xs[Math.floor(i / 2)] + (i % 2 ? 27 : 0), bosse: i % 2 === 0 });
  for (i = 0; i < 5; i++) pts.push({ x: xs[4 + Math.floor(i / 2)] + (i % 2 ? 27 : 0), bosse: i % 2 === 0 });
  for (m = 0; m < 12; m++) {
    var p = pts[m], y = p.bosse ? 56 : 144, actif = o.mois === m + 1;
    s += '<g class="repere-mois' + (actif ? ' actif' : '') + '">' + (actif ? '<circle cx="' + p.x + '" cy="' + (p.bosse ? 92 : 139) + '" r="' + (p.bosse ? 30 : 22) + '" fill="' + (p.bosse ? 'none' : '#fff') + '" stroke="#ff6b5a" stroke-width="5"/>' : '') +
      (p.bosse ? '' : '<path d="M' + p.x + ' 112v12" stroke="' + E + '" stroke-width="3" stroke-linecap="round"/>') +
      '<text x="' + p.x + '" y="' + y + '" text-anchor="middle" font-size="' + (o.noms ? 18 : 22) + '">' + (o.noms ? MOIS_COURT[m] : m + 1) + '</text>' +
      (actif ? '<text x="' + p.x + '" y="' + (p.bosse ? 32 : 186) + '" text-anchor="middle" font-size="20" fill="#e2452a" style="fill:#e2452a">' + (m === 1 ? '28 ou 29' : p.bosse ? '31' : '30') + '</text>' : '') + '</g>';
  }
  s += '<text x="240" y="230" text-anchor="middle" font-size="16" opacity=".85">une bosse : 31 jours · un creux : 30 jours (février : 28 ou 29)</text>';
  return svg('0 10 480 228', s, 'dessin poings');
}

/* ───────── la Terre autour du Soleil ───────── pos : 0 juin (gauche), 1 septembre (devant), 2 décembre (droite), 3 mars (derrière) */
var ORBITE = [{ x: 62, y: 130, mois: 'juin', s: 1 }, { x: 210, y: 206, mois: 'septembre', s: 2 }, { x: 358, y: 130, mois: 'décembre', s: 3 }, { x: 210, y: 58, mois: 'mars', s: 0 }];
function terreG(i, k) {
  var c = id(), o = ['M-26 -26h26v52h-26z', 'M-26 12h52v14h-52z', 'M0 -26h26v52h-26z', 'M-26 -26h52v10h-52z'][i];
  return '<g transform="scale(' + (k || 1) + ')"><defs><clipPath id="' + c + '"><circle r="21"/></clipPath></defs>' +
    '<g transform="rotate(23.4)"><path d="M0 -34v68" stroke="' + E + '" stroke-width="3" stroke-linecap="round"/><circle r="21" fill="#4aa3e8" ' + T + '/>' +
    '<g clip-path="url(#' + c + ')"><path d="M-6 -20c8-2 14 2 12 8c-2 5-8 4-10 9c-2 4 2 8 0 11c-5-2-8-9-8-15s2-10 6-13zM8 4c6-2 12 2 12 8s-6 10-12 8c-4-4-4-12 0-16z" fill="#69c56f"/><path d="M-22 0h44" stroke="#fff" stroke-width="1.5" stroke-dasharray="3 4" opacity=".8"/></g>' +
    '<circle cx="-2" cy="-11" r="3.6" fill="#ff3d3d" stroke="#fff" stroke-width="1.5"/><text x="0" y="-37" text-anchor="middle" font-size="13">N</text></g>' +
    '<g clip-path="url(#' + c + ')"><path d="' + o + '" fill="#101a4a" opacity=".5"/></g></g>';
}
function orbite(o) {
  o = o || {};
  var s = '<rect x="0" y="0" width="420" height="270" rx="18" fill="#141a45"/>', i;
  for (i = 0; i < 26; i++) s += '<circle cx="' + ((i * 97) % 410 + 5) + '" cy="' + ((i * 61) % 260 + 5) + '" r="' + (1 + i % 3 * 0.5) + '" fill="#fff" opacity="' + (0.35 + (i % 4) * 0.15) + '"/>';
  s += '<ellipse cx="210" cy="132" rx="148" ry="74" fill="none" stroke="#8fa0e0" stroke-width="2.5" stroke-dasharray="3 9" stroke-linecap="round"/>';
  s += '<path d="M118 196l12 8-14 4" fill="none" stroke="#8fa0e0" stroke-width="3" stroke-linecap="round" stroke-linejoin="round"/>';
  s += '<g class="soleil">' + rayons(210, 132, 34, 46, 14, '#ffb52e') + '<circle cx="210" cy="132" r="29" fill="#ffd23f" stroke="#f2a100" stroke-width="3"/></g>';
  for (i = 0; i < 4; i++) {
    var p = ORBITE[i];
    s += '<g class="terre" data-pos="' + i + '" tabindex="0" role="button" aria-label="La Terre, position ' + (i + 1) + '"><circle cx="' + p.x + '" cy="' + p.y + '" r="46" fill="#fff" opacity="0" class="cible"/><circle class="halo" cx="' + p.x + '" cy="' + p.y + '" r="36" fill="none" stroke="#ffe680" stroke-width="4"/>' +
      '<g transform="translate(' + p.x + ' ' + p.y + ')">' + terreG(i, 1.2) + '</g>' +
      '<text class="etiquette" x="' + (i === 3 ? p.x - 44 : p.x) + '" y="' + (i === 1 ? p.y + 52 : i === 3 ? p.y + 4 : p.y + 54) + '" text-anchor="' + (i === 3 ? 'end' : 'middle') + '" font-size="15" fill="#fff">' + p.mois + '</text></g>';
  }
  return svg('0 0 420 270', s, 'dessin orbite');
}

/* ───────── les années bissextiles : un collier de perles ───────── */
function perles() {
  var s = '<path d="M20 70h440" stroke="' + E + '" stroke-width="3"/>', i;
  for (i = 0; i < 8; i++) {
    var b = i % 4 === 3, x = 48 + i * 55;
    s += '<circle cx="' + x + '" cy="70" r="' + (b ? 27 : 22) + '" fill="' + (b ? '#ffd23f' : '#cfe6fb') + '" ' + T + '/><text x="' + x + '" y="76" text-anchor="middle" font-size="' + (b ? 18 : 15) + '">' + (b ? 366 : 365) + '</text>';
  }
  s += '<path d="M213 112c-60 20-112 20-165 0M433 112c-60 20-112 20-165 0" fill="none" stroke="#ff6b5a" stroke-width="3" stroke-linecap="round" stroke-dasharray="2 8"/><text x="130" y="152" text-anchor="middle" font-size="18">4 ans</text><text x="350" y="152" text-anchor="middle" font-size="18">4 ans</text>';
  s += '<text x="240" y="-6" text-anchor="middle" font-size="20">3 années ordinaires, puis 1 année bissextile :</text><text x="240" y="20" text-anchor="middle" font-size="20">février a 29 jours, l’année en compte 366</text>';
  return svg('0 -28 480 190', s, 'dessin perles');
}

/* ───────── le décor du fond ───────── */
// Chaque morceau qui bouge est un élément à part, animé par transform ou opacity : le navigateur ne repeint rien.
function decor() {
  var h = '<div class="d-soleil">' + svg('0 0 200 200', rayons(100, 100, 70, 96, 16, '#ffd98a') + '<circle cx="100" cy="100" r="60" fill="#ffe08a"/>', 'd') + '</div>';
  h += '<div class="d-lune">' + svg('1030 60 120 110', '<path d="M1090 70a52 52 0 1 0 40 86a44 44 0 1 1-40-86z" fill="#fff8d6"/>', 'd') + '</div>';
  for (var g = 0; g < 3; g++) {
    var e = '';
    for (var i = g; i < 18; i += 3) e += etoile((i * 173) % 480, 14 + (i * 89) % 300, 4 + i % 4, '#fff8d6');
    h += '<div class="d-etoiles e' + g + '"><svg viewBox="-10 0 500 330" preserveAspectRatio="xMaxYMin meet" aria-hidden="true" focusable="false">' + e + '</svg></div>';
  }
  h += '<div class="d-nuages"><svg viewBox="200 40 700 200" preserveAspectRatio="xMidYMin meet" aria-hidden="true" focusable="false">' + nuage(260, 150, 2.2, '#ffffff') + nuage(560, 90, 1.6, '#ffffff') + nuage(820, 210, 1.9, '#f3ecff') + '</svg></div>';
  h += '<svg class="d-collines" viewBox="0 560 1200 260" preserveAspectRatio="none" aria-hidden="true" focusable="false"><path d="M0 640c160-70 330-80 520-30s420 40 680-40v250H0z" fill="#8fd694" opacity=".85"/><path d="M0 720c220-60 520-50 760-10s320 20 440-20v130H0z" fill="#6fc37c"/></svg>';
  return h;
}
// à 4 ans, sans voix : un petit dessin dans la consigne. Le symbole d'une saison ; une flèche pour hier (−1) ou demain (+1).
function symbole(s) { return svg('-30 -30 60 60', '<circle r="28" fill="' + COUL_SAISON[s] + '" stroke="' + E + '" stroke-width="3"/>' + icone(s, 0, 0, 1), 'dessin symbole'); }
function fleche(sens) {
  return svg('0 0 120 60', '<rect x="2" y="2" width="116" height="56" rx="14" fill="#fff" stroke="' + E + '" stroke-width="3"/><g transform="' + (sens > 0 ? '' : 'translate(120 0) scale(-1 1)') + '"><circle cx="28" cy="30" r="11" fill="' + POIL + '" ' + T + '/><path d="M48 30h44M78 16l16 14-16 14" fill="none" stroke="#ff6b5a" stroke-width="8" stroke-linecap="round" stroke-linejoin="round"/></g>', 'dessin symbole');
}

window.Dessin = { timi: timi, moment: moment, saison: saison, chambre: chambre, tenue: tenue, roue: roue, roue4: roue4, wagon: wagon, loco: loco, gateau: gateau, poings: poings, orbite: orbite, perles: perles, decor: decor, symbole: symbole, fleche: fleche,
  ORBITE: ORBITE, COUL_SAISON: COUL_SAISON, COUL_SAISON2: COUL_SAISON2, COUL_JOURS: COUL_JOURS, CALME: CALME, angle: angle };
})();
