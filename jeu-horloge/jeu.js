/* L'horloge du réveillon.
 * Une seule grandeur fait tout vivre : T, l'heure de l'horloge en minutes depuis minuit (0 à 1440).
 * Les aiguilles en découlent (celle des heures avance avec celle des minutes) et `peindre()` redessine le village
 * pour cette heure : ciel, soleil, lune, fenêtres, lutins, train, sapin, traîneau.
 * Rien n'est envoyé. Le navigateur garde seulement le son coupé ou non et le nombre de journées terminées par âge
 * (clé `horloge-reveillon-v1`), et ../cartes/paquet.js pose un paquet de cartes dans l'album quand une journée est finie. */
(function () {
'use strict';

var $ = function (s) { return document.querySelector(s); };
var $$ = function (s) { return Array.prototype.slice.call(document.querySelectorAll(s)); };
var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
var mod = function (a, n) { return ((a % n) + n) % n; };
var lerp = function (a, b, k) { return a + (b - a) * k; };
var borne = function (x, a, b) { return Math.max(a, Math.min(b, x)); };
var doux = function (a, b, x) { var k = borne((x - a) / (b - a), 0, 1); return k * k * (3 - 2 * k); };
var hex = function (c) { return [parseInt(c.slice(1, 3), 16), parseInt(c.slice(3, 5), 16), parseInt(c.slice(5, 7), 16)]; };
var mel = function (a, b, k) { return 'rgb(' + Math.round(lerp(a[0], b[0], k)) + ',' + Math.round(lerp(a[1], b[1], k)) + ',' + Math.round(lerp(a[2], b[2], k)) + ')'; };
var polaire = function (r, deg) { var a = (deg - 90) * Math.PI / 180; return [r * Math.cos(a), r * Math.sin(a)]; };

/* ───────────────────────── mémoire, saison, paquet de cartes ───────────────────────── */

var CLE = 'horloge-reveillon-v1', memo = { muet: false, fini: { 4: 0, 7: 0 } };
try {
  var lu = JSON.parse(localStorage.getItem(CLE) || '{}');
  memo.muet = lu.muet === true;
  [4, 7].forEach(function (a) { var n = lu.fini && lu.fini[a]; if (n > 0 && n < 1e6) memo.fini[a] = Math.floor(n); });
} catch (e) { /* mémoire illisible ou interdite : le jeu marche sans */ }
function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* navigation privée */ } }

/* Du 15 novembre au 6 janvier, la fin souhaite un joyeux Noël ; le reste de l'année, le conte reste le même mais on n'y est pas.
 * ?saison=noel ou ?saison=hors force l'une ou l'autre pour essayer. */
var NOEL = (function () {
  var q = /[?&]saison=(noel|hors)/.exec(location.search), d = new Date(), m = d.getMonth(), j = d.getDate();
  return q ? q[1] === 'noel' : (m === 10 && j >= 15) || m === 11 || (m === 0 && j <= 6);
})();

/* Un paquet de Cartes des sciences par journée terminée, une fois par jour et par âge (la raison évite les paquets en boucle).
 * Si ../cartes/paquet.js manque (jeu ouvert seul), la journée se termine sans paquet. */
document.head.appendChild(document.createElement('script')).src = '../cartes/paquet.js';
function paquet() {
  var d = new Date(), jour = d.getFullYear() + '-' + ('0' + (d.getMonth() + 1)).slice(-2) + '-' + ('0' + d.getDate()).slice(-2);
  try { return window.Paquet ? window.Paquet.donner(String(age), 'horloge-' + age + '-' + jour) || '' : ''; } catch (e) { return ''; }
}

/* ───────────────────────── dessins ───────────────────────── */

function lutin(x, y, s, o) {
  o = o || {};
  return '<g transform="translate(' + x + ' ' + y + ') scale(' + (o.miroir ? -s : s) + ' ' + s + ')"' + (o.id ? ' id="' + o.id + '"' : '') + '>' +
    '<ellipse cx="-6" cy="0" rx="7" ry="4" fill="#5b2e23"/><ellipse cx="6" cy="0" rx="7" ry="4" fill="#5b2e23"/>' +
    '<path d="M-13 -1 L-9 -27 Q0 -33 9 -27 L13 -1Z" fill="' + (o.habit || '#2f9e6e') + '"/>' +
    '<rect x="-12.4" y="-13" width="24.8" height="5" fill="#1d2340"/><rect x="-3" y="-14" width="6" height="7" rx="1" fill="#f6c85f"/>' +
    '<circle cx="-10.5" cy="-36" r="3.2" fill="#f0b98c"/><circle cx="10.5" cy="-36" r="3.2" fill="#f0b98c"/>' +
    '<circle cx="0" cy="-37" r="10.5" fill="#f6c9a0"/>' +
    '<path d="M-11 -42 Q-2 -76 17 -64 Q6 -58 11 -42 Q0 -47 -11 -42Z" fill="' + (o.bonnet || '#d8443a') + '"/>' +
    '<circle cx="17" cy="-64" r="4.2" fill="#ffffff"/>' +
    '<path d="M-11.6 -42.5 Q0 -49 11.6 -42.5 L11 -39 Q0 -44.5 -11 -39Z" fill="#ffffff"/>' +
    '<circle cx="-4" cy="-37" r="1.7" fill="#1d2340"/><circle cx="4" cy="-37" r="1.7" fill="#1d2340"/>' +
    '<circle cx="-7" cy="-33" r="2.2" fill="#f29a8a"/><circle cx="7" cy="-33" r="2.2" fill="#f29a8a"/>' +
    '<path d="M-3.5 -32 Q0 -29 3.5 -32" fill="none" stroke="#b5533c" stroke-width="1.5" stroke-linecap="round"/>' +
    (o.plus || '') + '</g>';
}

function maison(x, base, w, h, mur, toit, pic) {
  var haut = base - h, cx = x + w / 2;
  return '<rect x="' + x + '" y="' + haut + '" width="' + w + '" height="' + h + '" fill="' + mur + '"/>' +
    '<path d="M' + (x - 14) + ' ' + (haut + 8) + ' L' + cx + ' ' + (haut - pic) + ' L' + (x + w + 14) + ' ' + (haut + 8) + 'Z" fill="' + toit + '"/>' +
    '<path d="M' + (x - 14) + ' ' + (haut + 6) + ' L' + cx + ' ' + (haut - pic) + ' L' + (x + w + 14) + ' ' + (haut + 6) + '" fill="none" stroke="#ffffff" stroke-width="13" stroke-linecap="round" stroke-linejoin="round"/>';
}

function fenetre(x, y, w, h, rx) {
  return '<g class="lum"><rect class="lueur" x="' + (x - 7) + '" y="' + (y - 7) + '" width="' + (w + 14) + '" height="' + (h + 14) + '" rx="' + ((rx || 4) + 7) + '" fill="#ffd76a" opacity="0"/>' +
    '<rect x="' + (x - 3) + '" y="' + (y - 3) + '" width="' + (w + 6) + '" height="' + (h + 6) + '" rx="' + ((rx || 4) + 2) + '" fill="#ffffff"/>' +
    '<rect class="fen" x="' + x + '" y="' + y + '" width="' + w + '" height="' + h + '" rx="' + (rx || 4) + '"/>' +
    '<path d="M' + (x + w / 2) + ' ' + y + 'v' + h + 'M' + x + ' ' + (y + h / 2) + 'h' + w + '" stroke="#ffffff" stroke-width="3"/></g>';
}

function pin(x, y, s) {
  return '<g transform="translate(' + x + ' ' + y + ') scale(' + s + ')"><path d="M0 -70 L26 0 H-26Z" fill="#3f8f72"/><path d="M0 -70 L11 -40 Q0 -34 -11 -40Z" fill="#ffffff"/><rect x="-4" y="0" width="8" height="10" fill="#7a4a2a"/></g>';
}

function etoile5(cx, cy, R, r) {
  var p = [];
  for (var i = 0; i < 10; i++) { var q = polaire(i % 2 ? r : R, i * 36); p.push((cx + q[0]).toFixed(1) + ',' + (cy + q[1]).toFixed(1)); }
  return p.join(' ');
}

function construire() {
  var s = '', i, q;
  s += '<defs>' +
    '<linearGradient id="gCiel" gradientUnits="userSpaceOnUse" x1="0" y1="-260" x2="0" y2="620"><stop id="c1" offset="0"/><stop id="c2" offset="1"/></linearGradient>' +
    '<radialGradient id="gHalo"><stop offset="0" stop-color="#fff3b0" stop-opacity=".95"/><stop offset=".4" stop-color="#ffe9a0" stop-opacity=".35"/><stop offset="1" stop-color="#fff3b0" stop-opacity="0"/></radialGradient>' +
    '<radialGradient id="gLune"><stop offset="0" stop-color="#ffffff" stop-opacity=".6"/><stop offset="1" stop-color="#ffffff" stop-opacity="0"/></radialGradient>' +
    '<radialGradient id="gCadran" cx=".5" cy=".38" r=".75"><stop offset="0" stop-color="#fffefa"/><stop offset="1" stop-color="#ffe9c2"/></radialGradient>' +
    '<clipPath id="clipBaie"><rect x="216" y="474" width="168" height="96" rx="6"/></clipPath>' +
    '</defs>';
  s += '<rect x="-3000" y="-3000" width="7200" height="3700" fill="url(#gCiel)"/>';

  // étoiles (tirage fixe pour que le ciel soit le même à chaque visite)
  var g = 7;
  var alea = function () { g = (g * 16807) % 2147483647; return g / 2147483647; };
  s += '<g id="etoiles">';
  for (i = 0; i < 90; i++) {
    s += '<circle class="etoile" cx="' + Math.round(-700 + alea() * 2600) + '" cy="' + Math.round(-560 + alea() * 1010) + '" r="' + (0.9 + alea() * 1.9).toFixed(1) +
      '" fill="#ffffff" style="animation-delay:-' + (alea() * 3.2).toFixed(2) + 's"/>';
  }
  s += '</g>';
  s += '<g id="soleil"><circle r="110" fill="url(#gHalo)"/><circle r="34" fill="#ffd95a"/><circle r="27" fill="#ffe680"/></g>';
  s += '<g id="lune"><circle r="100" fill="url(#gLune)"/><circle r="36" fill="#fdf6d8"/><circle cx="-11" cy="-8" r="8" fill="#ece1b6"/><circle cx="13" cy="11" r="5.5" fill="#ece1b6"/><circle cx="9" cy="-16" r="3.5" fill="#ece1b6"/></g>';

  // le traîneau
  var renne = function (x) {
    return '<g transform="translate(' + x + ' 0)"><path d="M-12 4 l-4 16 M-4 5 l2 15 M8 5 l-2 15 M14 3 l5 15" stroke="#7a4a2a" stroke-width="3.2" stroke-linecap="round" fill="none"/>' +
      '<ellipse cx="0" cy="0" rx="17" ry="8.5" fill="#b07a45"/><path d="M12 -4 L22 -16" stroke="#b07a45" stroke-width="7" stroke-linecap="round"/>' +
      '<ellipse cx="25" cy="-18" rx="8" ry="5.5" fill="#b07a45"/><path d="M22 -23 l-3 -11 m1.5 5.5 l-6 -2 M26 -23 l3 -11 m-1.5 5.5 l6 -3" stroke="#e9c98f" stroke-width="2.2" stroke-linecap="round" fill="none"/>' +
      '<circle cx="33" cy="-18" r="2.6" fill="#ff4d4d"/><circle cx="26" cy="-20" r="1.2" fill="#1d2340"/></g>';
  };
  s += '<g id="traineau" opacity="0"><g>' +
    '<path d="M-150 6 l5 3 l-5 3 l-5 -3z M-118 -12 l4 2.4 l-4 2.4 l-4 -2.4z M-92 12 l6 3.6 l-6 3.6 l-6 -3.6z M-182 -6 l3 1.8 l-3 1.8 l-3 -1.8z" fill="#f6c85f"/>' +
    '<path d="M14 -2 Q40 -6 62 -2 M14 -2 Q70 -14 118 -4" stroke="#f6c85f" stroke-width="1.6" fill="none"/>' +
    renne(72) + renne(126) +
    '<path d="M-56 20 H12 Q26 20 26 8" fill="none" stroke="#f6c85f" stroke-width="3.5" stroke-linecap="round"/><path d="M-40 12 v8 M-4 12 v8" stroke="#f6c85f" stroke-width="3"/>' +
    '<circle cx="-40" cy="-14" r="13" fill="#7a4a2a"/><rect x="-46" y="-30" width="10" height="9" fill="#2f9e6e"/>' +
    '<path d="M-56 -8 Q-58 13 -36 13 H6 Q22 13 22 -4 Q12 3 2 -8Z" fill="#d8443a"/><path d="M-56 -8 H2" stroke="#ffffff" stroke-width="3.5" stroke-linecap="round"/>' +
    '<ellipse cx="-16" cy="-10" rx="11" ry="11" fill="#d8443a"/><circle cx="-13" cy="-25" r="7.5" fill="#f6c9a0"/><path d="M-19 -22 Q-13 -10 -6 -22 Q-13 -18 -19 -22Z" fill="#ffffff"/>' +
    '<path d="M-21 -28 Q-18 -42 -4 -36 Q-10 -32 -6 -28Z" fill="#d8443a"/><circle cx="-3" cy="-36" r="3" fill="#ffffff"/><path d="M-21 -28 H-5" stroke="#ffffff" stroke-width="3.5" stroke-linecap="round"/>' +
    '</g></g>';

  /* tout ce qui se teinte en bleu la nuit */
  s += '<g id="terre">';
  s += '<path d="M-3000 700 L-3000 520 Q-900 470 -300 500 Q0 450 220 480 Q480 520 760 450 Q1000 400 1300 470 Q1800 540 4200 500 L4200 700Z" fill="#cfe0f7"/>';
  s += pin(-260, 498, 1) + pin(-120, 486, .8) + pin(760, 458, .9) + pin(1150, 446, 1.1) + pin(1215, 462, .8) + pin(1420, 492, 1) + pin(1560, 512, .8) + pin(-480, 500, .9);
  s += '<path d="M-3000 700 L-3000 580 Q-400 560 0 566 Q300 540 520 572 Q800 600 1000 566 Q1400 540 4200 590 L4200 700Z" fill="#e4eefc"/>';
  // maison rouge, maison bleue
  s += maison(24, 574, 116, 74, '#e2574c', '#7a3b2e', 58) + fenetre(42, 518, 28, 28) + '<rect x="92" y="524" width="30" height="50" rx="4" fill="#5b2e23"/><circle cx="116" cy="550" r="2.5" fill="#f6c85f"/>';
  s += maison(612, 576, 108, 80, '#5d8fd6', '#34406f', 54) + fenetre(628, 516, 26, 28) + fenetre(678, 516, 26, 28);
  // la maison des lutins et sa grande baie
  s += '<rect x="372" y="350" width="30" height="62" fill="#8a5a3a"/><rect x="367" y="344" width="40" height="12" rx="6" fill="#ffffff"/>';
  s += '<g id="fumeeMaison" class="fumee"><circle cx="387" cy="334" r="9" fill="#ffffff"/><circle cx="387" cy="334" r="9" fill="#ffffff"/><circle cx="387" cy="334" r="9" fill="#ffffff"/></g>';
  s += maison(170, 618, 270, 170, '#c98a4b', '#a3352e', 106);
  s += '<path d="M170 462 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0 q11 14 22.5 0" fill="none" stroke="#ffffff" stroke-width="5" stroke-linecap="round"/>';
  s += fenetre(288, 394, 34, 34, 17);
  s += '<circle cx="418" cy="520" r="13" fill="none" stroke="#1f7d55" stroke-width="8"/><circle cx="418" cy="532" r="4.5" fill="#d8443a"/>';
  s += '<rect x="204" y="462" width="192" height="120" rx="14" fill="#ffffff"/><rect x="196" y="578" width="208" height="11" rx="5.5" fill="#ffffff"/>';
  s += '<g class="lum" clip-path="url(#clipBaie)">' +
    '<rect id="baieFond" x="216" y="474" width="168" height="96" fill="#fdf0d5"/>' +
    '<rect x="216" y="556" width="168" height="14" fill="#b9824a"/>' +
    '<rect x="350" y="520" width="34" height="36" fill="#a3352e"/><rect x="356" y="530" width="22" height="26" rx="3" fill="#3a1d18"/><rect x="345" y="515" width="44" height="7" rx="2" fill="#ffffff"/>' +
    '<path id="feuInt" class="flamme" d="M360 556 Q357 543 367 532 Q377 543 374 556Z" fill="#ffb020"/>' +
    '<g id="intTable"><rect x="262" y="534" width="84" height="6" rx="3" fill="#8a5a3a"/><path d="M270 540 v16 M338 540 v16" stroke="#8a5a3a" stroke-width="5"/>' +
      '<g id="intLutin">' + lutin(242, 556, .62) + '</g>' +
      '<g id="repas-petitdej"><path d="M290 521 h26 q0 13 -13 13 q-13 0 -13 -13z" fill="#ffffff" stroke="#4f7fd0" stroke-width="2"/><path d="M298 516 q-3 -5 0 -9 M307 516 q-3 -5 0 -9" stroke="#b9bfd9" stroke-width="2" fill="none" stroke-linecap="round"/><path d="M320 533 q9 -15 19 0 q-9 -6 -19 0z" fill="#e0a04a"/></g>' +
      '<g id="repas-dejeuner"><ellipse cx="302" cy="531" rx="18" ry="4.5" fill="#ffffff" stroke="#d6dbef" stroke-width="1.5"/><circle cx="295" cy="526" r="5.5" fill="#e58a3a"/><circle cx="306" cy="525" r="6" fill="#6bbf59"/><circle cx="312" cy="528" r="3.5" fill="#d8443a"/><rect x="326" y="520" width="8" height="14" rx="2" fill="#bfe3ff"/></g>' +
      '<g id="repas-gouter"><rect x="292" y="518" width="16" height="16" rx="3" fill="#d8443a"/><path d="M308 522 q7 4 0 9" fill="none" stroke="#d8443a" stroke-width="3"/><path d="M297 514 q-3 -5 0 -9 M304 514 q-3 -5 0 -9" stroke="#b9bfd9" stroke-width="2" fill="none" stroke-linecap="round"/><ellipse cx="326" cy="530" rx="9" ry="4" fill="#c98a4b"/><circle cx="323" cy="529" r="1.3" fill="#5b2e23"/><circle cx="329" cy="531" r="1.3" fill="#5b2e23"/></g>' +
      '<g id="repas-reveillon"><rect x="286" y="521" width="34" height="13" rx="6.5" fill="#7a4a2a"/><circle cx="318" cy="527.5" r="6.5" fill="#e9c98f"/><circle cx="318" cy="527.5" r="3" fill="none" stroke="#7a4a2a" stroke-width="1.4"/><circle cx="298" cy="520" r="2.6" fill="#d8443a"/><path d="M301 520 q5 -5 8 0 q-4 3 -8 0z" fill="#2f9e6e"/>' +
        '<rect x="331" y="514" width="5" height="20" fill="#ffffff"/><ellipse class="flamme" cx="333.5" cy="509" rx="3.2" ry="5.5" fill="#ffb020"/><rect x="270" y="518" width="5" height="16" fill="#ffffff"/><ellipse class="flamme" cx="272.5" cy="513" rx="3.2" ry="5.5" fill="#ffb020"/></g>' +
    '</g>' +
    '<g id="intLit"><rect x="226" y="512" width="8" height="44" rx="3" fill="#8a5a3a"/><rect x="230" y="540" width="116" height="16" rx="5" fill="#8a5a3a"/><ellipse cx="252" cy="532" rx="15" ry="7.5" fill="#ffffff"/>' +
      '<g id="intDort"><circle cx="255" cy="524" r="9.5" fill="#f6c9a0"/><path d="M250 524 q2 2 4 0 M257 524 q2 2 4 0" stroke="#1d2340" stroke-width="1.4" fill="none" stroke-linecap="round"/><path d="M247 520 Q244 506 228 512 Q238 514 240 522Z" fill="#d8443a"/><circle cx="228" cy="512" r="3.4" fill="#ffffff"/></g>' +
      '<g id="intAssis">' + lutin(262, 546, .62) + '<path d="M250 522 l-8 -10 M274 522 l8 -10" stroke="#2f9e6e" stroke-width="5" stroke-linecap="round"/></g>' +
      '<path d="M244 542 q0 -15 17 -15 h66 q17 0 17 15z" fill="#d8443a"/><path d="M262 527 h64" stroke="#ffffff" stroke-width="4" stroke-linecap="round"/></g>' +
    '<rect id="baieNuit" x="216" y="474" width="168" height="96" fill="#0b1038" opacity="0"/>' +
    '<g id="zzz" class="zzz" fill="#ffffff"><text x="270" y="514" font-size="15">z</text><text x="284" y="502" font-size="19">z</text><text x="300" y="490" font-size="23">Z</text></g>' +
    '</g>';
  // réverbère
  s += '<rect x="453" y="534" width="5" height="90" fill="#34406f"/><path d="M445 536 h21 l-4 -16 h-13z" fill="#34406f"/>';
  s += '<g class="lum"><circle id="haloLampe" cx="455.5" cy="527" r="46" fill="url(#gHalo)" opacity="0"/><rect class="fen" x="449" y="521" width="13" height="13" rx="3"/></g>';
  // le sapin
  s += '<rect x="548" y="594" width="24" height="26" fill="#7a4a2a"/><path d="M560 468 L652 604 H468Z" fill="#1f7d55"/><path d="M560 408 L632 522 H488Z" fill="#2a9163"/><path d="M560 354 L612 446 H508Z" fill="#35a672"/>';
  s += '<path d="M560 354 L575 381 Q560 390 545 381Z" fill="#ffffff"/><path d="M512 440 Q560 464 608 438 M494 514 Q560 542 626 512 M476 594 Q560 622 644 590" fill="none" stroke="#e9c98f" stroke-width="3"/>';
  var boules = [[540, 430, '#ff5a4d'], [582, 436, '#ffd24a'], [522, 498, '#4fb4ff'], [561, 490, '#ff5a4d'], [600, 500, '#7be07b'], [500, 574, '#ffd24a'], [541, 562, '#7be07b'], [586, 570, '#4fb4ff'], [626, 578, '#ff5a4d'], [560, 404, '#4fb4ff']];
  s += '<g class="lum" id="lumSapin">';
  for (i = 0; i < boules.length; i++) s += '<circle class="ampoule" cx="' + boules[i][0] + '" cy="' + boules[i][1] + '" r="6.5" fill="' + boules[i][2] + '"/>';
  s += '<polygon id="etoileSapin" points="' + etoile5(560, 346, 19, 8) + '" fill="#c9b070"/></g>';
  // le sol devant
  s += '<path d="M-3000 3000 L-3000 624 Q200 596 520 612 Q820 628 1200 610 Q2000 590 4200 620 L4200 3000Z" fill="#f7fbff"/>';
  s += '<g class="lum" id="cadeaux" transform="translate(-268 8)"><g class="cadeau"><rect x="494" y="596" width="36" height="30" rx="3" fill="#d8443a"/><path d="M512 596 v30 M494 610 h36" stroke="#f6c85f" stroke-width="5"/><path d="M512 596 q-10 -12 -14 -2 q4 6 14 2 q10 -12 14 -2 q-4 6 -14 2" fill="#f6c85f"/></g>' +
    '<g class="cadeau"><rect x="592" y="592" width="40" height="34" rx="3" fill="#4f7fd0"/><path d="M612 592 v34 M592 608 h40" stroke="#ffffff" stroke-width="5"/><path d="M612 592 q-10 -12 -14 -2 q4 6 14 2 q10 -12 14 -2 q-4 6 -14 2" fill="#ffffff"/></g>' +
    '<g class="cadeau"><rect x="540" y="606" width="34" height="24" rx="3" fill="#f6c85f"/><path d="M557 606 v24" stroke="#d8443a" stroke-width="5"/><path d="M557 606 q-9 -11 -13 -2 q4 5 13 2 q9 -11 13 -2 q-4 5 -13 2" fill="#d8443a"/></g></g>';
  // la tour de l'horloge
  s += '<g id="tour"><rect x="885" y="72" width="40" height="52" fill="#f0d7a6"/><rect x="893" y="82" width="24" height="40" rx="12" fill="#5b2e23"/>';
  s += '<g transform="translate(905 84)"><g id="clocheHaut"><path d="M0 0 C-2 0 -3 2 -3 3 C-9 5 -10 12 -10 17 C-10 20 -13 21 -13 24 H13 C13 21 10 20 10 17 C10 12 9 5 3 3 C3 2 2 0 0 0Z" fill="#f6c85f"/><circle cx="0" cy="26" r="3" fill="#e0a11b"/></g></g>';
  s += '<path d="M866 80 L905 36 L944 80Z" fill="#a3352e"/><path d="M866 78 L905 36 L944 78" fill="none" stroke="#ffffff" stroke-width="11" stroke-linecap="round" stroke-linejoin="round"/>';
  s += '<rect x="815" y="470" width="180" height="170" fill="#f0d7a6"/><rect x="973" y="470" width="22" height="170" fill="#e0c28d"/>';
  s += '<path d="M826 520 h26 M960 600 h-22 M830 610 h20 M948 512 h18" stroke="#dcbf8a" stroke-width="6" stroke-linecap="round"/>';
  s += '<rect x="798" y="630" width="214" height="18" rx="5" fill="#c9a56b"/><path d="M800 630 q26 -12 52 0 q26 -10 54 0 q26 -12 52 0 q26 -10 52 0" fill="#ffffff"/></g>';
  // rails, panneau de gare, bonhomme de neige, lutins dehors
  s += '<rect x="691" y="604" width="5" height="62" fill="#7a4a2a"/><rect x="660" y="582" width="68" height="28" rx="7" fill="#1f7d55"/><rect x="660" y="582" width="68" height="28" rx="7" fill="none" stroke="#ffffff" stroke-width="2.5"/><text x="694" y="602" text-anchor="middle" font-size="17" fill="#ffffff">GARE</text>';
  s += '<g id="bonhomme" transform="translate(6 -36)"><g id="bh1"><circle cx="70" cy="626" r="23" fill="#ffffff" stroke="#c9d6ee" stroke-width="2"/></g>' +
    '<g id="bh2"><circle cx="70" cy="592" r="17" fill="#ffffff" stroke="#c9d6ee" stroke-width="2"/><circle cx="70" cy="590" r="2.2" fill="#1d2340"/><circle cx="70" cy="599" r="2.2" fill="#1d2340"/><path d="M54 590 l-18 -10 M86 590 l18 -10" stroke="#7a4a2a" stroke-width="3" stroke-linecap="round"/></g>' +
    '<g id="bh3"><circle cx="70" cy="566" r="13" fill="#ffffff" stroke="#c9d6ee" stroke-width="2"/><circle cx="66" cy="563" r="1.8" fill="#1d2340"/><circle cx="75" cy="563" r="1.8" fill="#1d2340"/><path d="M70 567 l13 3 l-13 2z" fill="#ff8a2a"/><rect x="58" y="540" width="24" height="15" rx="2" fill="#1d2340"/><rect x="53" y="553" width="34" height="4" rx="2" fill="#1d2340"/><path d="M60 577 q10 6 20 0" stroke="#d8443a" stroke-width="5" fill="none" stroke-linecap="round"/></g></g>';
  s += '<g id="lutinDehors">' + lutin(130, 628, .9, { habit: '#4f7fd0' }) + '</g>';
  s += '<g class="lum" id="lanterne"><circle cx="152" cy="604" r="30" fill="url(#gHalo)"/><rect x="147" y="596" width="10" height="13" rx="2" fill="#ffd24a" stroke="#7a4a2a" stroke-width="2"/></g>';
  s += '<g id="luge"><g id="lugeIn"><path d="M-30 0 H22 Q32 0 32 -9" fill="none" stroke="#a3352e" stroke-width="4.5" stroke-linecap="round"/><rect x="-24" y="-9" width="42" height="6" rx="3" fill="#e0a04a"/>' + lutin(-4, -8, .8, { habit: '#d8443a', bonnet: '#2f9e6e' }) + '</g></g>';
  s += '<line x1="-3000" x2="4200" y1="680" y2="680" stroke="#9a7f6c" stroke-width="8" stroke-dasharray="8 14"/><line x1="-3000" x2="4200" y1="675" y2="675" stroke="#59627f" stroke-width="4"/>';
  // le train (l'avant est à droite, à x = 0)
  var roue = function (x) { return '<circle cx="' + x + '" cy="-11" r="10.5" fill="#1d2340"/><circle cx="' + x + '" cy="-11" r="3.5" fill="#f6c85f"/>'; };
  s += '<g id="train"><g class="fumee"><circle cx="-32" cy="-76" r="10" fill="#ffffff"/><circle cx="-32" cy="-76" r="10" fill="#ffffff"/><circle cx="-32" cy="-76" r="10" fill="#ffffff"/></g>' +
    '<path d="M-112 -18 H-296" stroke="#1d2340" stroke-width="4"/>' +
    '<rect x="-284" y="-46" width="76" height="30" rx="6" fill="#4f7fd0"/><rect x="-270" y="-62" width="22" height="18" rx="2" fill="#f6c85f"/><rect x="-244" y="-58" width="20" height="14" rx="2" fill="#d8443a"/>' + roue(-266) + roue(-226) +
    '<rect x="-198" y="-46" width="76" height="30" rx="6" fill="#2f9e6e"/><rect x="-186" y="-60" width="20" height="16" rx="2" fill="#d8443a"/><circle cx="-148" cy="-54" r="10" fill="#f6c85f"/>' + roue(-180) + roue(-140) +
    '<rect x="-112" y="-70" width="44" height="56" rx="7" fill="#a3352e"/><rect x="-116" y="-76" width="52" height="9" rx="4.5" fill="#ffffff"/>' +
    '<rect x="-74" y="-48" width="64" height="34" rx="10" fill="#d8443a"/><path d="M-40 -48 L-44 -70 H-20 L-24 -48Z" fill="#1d2340"/><circle cx="-56" cy="-48" r="8" fill="#f6c85f"/>' +
    '<path d="M-12 -22 L8 -6 H-12Z" fill="#f6c85f"/>' + roue(-96) + roue(-62) + roue(-28) +
    '<g class="lum"><circle id="phare" cx="-8" cy="-38" r="26" fill="url(#gHalo)" opacity="0"/><rect class="fen" x="-104" y="-62" width="26" height="20" rx="4"/><circle cx="-10" cy="-38" r="5" fill="#fff3b0"/></g></g>';
  s += '</g>';

  /* l'horloge : elle reste éclairée la nuit */
  s += '<g id="horloge" transform="translate(905 310)"><g id="cadreHorloge">';
  s += '<circle r="198" fill="#8a5a2b"/><circle r="196" fill="none" stroke="#f6c85f" stroke-width="5"/><circle r="184" fill="none" stroke="#ffffff" stroke-width="18"/>';
  s += '<circle r="184" fill="none" stroke="#d8443a" stroke-width="18" stroke-dasharray="24.086 24.086" transform="rotate(-3)"/>';
  s += '<circle r="174" fill="url(#gCadran)"/><circle r="174" fill="none" stroke="#e9c98f" stroke-width="3"/>';
  for (i = 0; i < 60; i++) {
    var a = polaire(i % 5 ? 164 : 157, i * 6), b = polaire(170, i * 6);
    s += '<line x1="' + a[0].toFixed(1) + '" y1="' + a[1].toFixed(1) + '" x2="' + b[0].toFixed(1) + '" y2="' + b[1].toFixed(1) + '" stroke="' + (i % 5 ? '#a9aecb' : '#1d2340') + '" stroke-width="' + (i % 5 ? 2 : 5) + '" stroke-linecap="round"/>';
  }
  s += '<path id="secteur" class="aide-h" fill="#f6c85f" fill-opacity=".45" stroke="#e0a11b" stroke-width="3"/>';
  /* la neige du haut se pose avant les aides : le repère « 0 » des minutes et sa lueur, pour une heure pile, restent visibles dessus */
  s += '<path id="neigeHorloge" d="M-98 -170 A196 196 0 0 1 98 -170 q-14 16 -28 0 q-14 11 -28 0 q-14 18 -28 0 q-14 10 -28 0 q-14 16 -28 0 q-14 11 -28 0 q-14 14 -28 0Z" fill="#ffffff"/>';
  s += '<circle id="brilleH" class="aide-h brille" r="29"/>';
  for (i = 1; i <= 12; i++) { q = polaire(128, i * 30); s += '<text x="' + q[0].toFixed(1) + '" y="' + (q[1] + 14).toFixed(1) + '" text-anchor="middle" font-size="42" fill="#1d2340">' + i + '</text>'; }
  s += '<g id="aideMin" class="aide-h">';
  for (i = 0; i < 12; i++) { q = polaire(184, i * 30); s += '<circle cx="' + q[0].toFixed(1) + '" cy="' + q[1].toFixed(1) + '" r="15" fill="#1d2340"/><text x="' + q[0].toFixed(1) + '" y="' + (q[1] + 5.5).toFixed(1) + '" text-anchor="middle" font-size="16" fill="#ffffff">' + (i * 5) + '</text>'; }
  s += '</g><circle id="brilleM" class="aide-h brille" r="21" fill-opacity=".9"/>';
  s += '<line id="fantH" class="aide-h fant" y1="0" y2="-90" stroke-width="15"/><line id="fantM" class="aide-h fant" y1="0" y2="-150" stroke-width="10"/>';
  s += '<g id="aigH"><line y1="18" y2="-90" stroke="#145c3d" stroke-width="21" stroke-linecap="round"/><line y1="18" y2="-90" stroke="#2f9e6e" stroke-width="13" stroke-linecap="round"/></g>';
  s += '<g id="aigM"><line y1="24" y2="-150" stroke="#8e1f1a" stroke-width="14" stroke-linecap="round"/><line y1="24" y2="-150" stroke="#e8483d" stroke-width="7" stroke-linecap="round"/></g>';
  s += '<circle r="14" fill="#f6c85f" stroke="#8a5a2b" stroke-width="4"/><circle r="4" fill="#8a5a2b"/>';
  s += '</g><circle id="zone" r="204" fill="#ffffff" fill-opacity="0" tabindex="0" role="slider" aria-label="Horloge : tourne les aiguilles" aria-valuemin="0" aria-valuemax="1440"/>';
  s += '<circle id="anneauFocus" r="203" fill="none" stroke="#ffffff" stroke-width="5" stroke-dasharray="4 10"/></g>';

  var fleche = '<path d="M0 -15 A15 15 0 1 1 -13 7.5" fill="none" stroke="#ffffff" stroke-width="5.5" stroke-linecap="round"/><path d="M-19 -2 L-21 12 L-7 6Z" fill="#ffffff" stroke="#ffffff" stroke-width="3" stroke-linejoin="round"/>';
  s += '<g id="boutons">' +
    '<g id="btnMoins" class="btn" role="button" tabindex="0" aria-label="Reculer les aiguilles" transform="translate(741 480)"><circle r="43" fill="#fff" fill-opacity="0"/><g class="fond"><circle r="36" fill="#1d2340" stroke="#f6c85f" stroke-width="4"/><g transform="scale(-1 1)">' + fleche + '</g></g></g>' +
    '<g id="btnPlus" class="btn" role="button" tabindex="0" aria-label="Avancer les aiguilles" transform="translate(1069 480)"><circle r="43" fill="#fff" fill-opacity="0"/><g class="fond"><circle r="36" fill="#1d2340" stroke="#f6c85f" stroke-width="4"/>' + fleche + '</g></g>' +
    '<g id="btnCloche" class="btn" role="button" tabindex="0" aria-label="Sonner la cloche pour vérifier" transform="translate(905 573)"><g class="fond"><circle r="50" fill="#b5802f"/><circle r="45" cy="-3" fill="#f6c85f"/><circle r="45" cy="-3" fill="none" stroke="#fff3b0" stroke-width="3"/>' +
      '<path transform="translate(0 -5) scale(1.15)" d="M0 -24 C-4 -24 -5 -20 -5 -18 C-16 -14 -17 -2 -17 6 C-17 12 -22 14 -22 18 H22 C22 14 17 12 17 6 C17 -2 16 -14 5 -18 C5 -20 4 -24 0 -24Z" fill="#a3352e"/><circle cx="0" cy="22" r="5.5" fill="#a3352e"/></g></g>' +
    '</g>';
  $('#scene').innerHTML = s;
}

/* les vignettes des moments de la journée (100 × 100) */
var ICONES = {
  reveil: '<rect width="100" height="100" fill="#ffc9a3"/><circle cx="50" cy="68" r="24" fill="#ffb020"/><path d="M50 30v-12M22 42l-9-8M78 42l9-8M12 66H2M88 66h10" stroke="#ffb020" stroke-width="6" stroke-linecap="round"/><path d="M0 72 Q50 54 100 72 V100 H0Z" fill="#ffffff"/><circle cx="42" cy="62" r="2.5" fill="#1d2340"/><circle cx="58" cy="62" r="2.5" fill="#1d2340"/><path d="M44 68 q6 5 12 0" stroke="#1d2340" stroke-width="2.5" fill="none" stroke-linecap="round"/>',
  petitdej: '<rect width="100" height="100" fill="#ffe7a6"/><path d="M40 28 q-6 -8 0 -16 M56 28 q-6 -8 0 -16" stroke="#ffffff" stroke-width="5" fill="none" stroke-linecap="round"/><path d="M16 40 H80 Q80 78 48 78 Q16 78 16 40Z" fill="#ffffff" stroke="#4f7fd0" stroke-width="5"/><ellipse cx="48" cy="42" rx="27" ry="6" fill="#7a4a2a"/><path d="M62 90 q14 -24 30 0 q-15 -9 -30 0z" fill="#e0a04a" stroke="#b8792c" stroke-width="2"/>',
  neige: '<rect width="100" height="100" fill="#9fd6ff"/><path d="M0 80 Q50 68 100 80 V100 H0Z" fill="#ffffff"/><circle cx="50" cy="68" r="20" fill="#ffffff" stroke="#c9d6ee" stroke-width="2"/><circle cx="50" cy="40" r="14" fill="#ffffff" stroke="#c9d6ee" stroke-width="2"/><rect x="38" y="12" width="24" height="15" rx="2" fill="#1d2340"/><rect x="32" y="25" width="36" height="5" rx="2" fill="#1d2340"/><circle cx="45" cy="38" r="2" fill="#1d2340"/><circle cx="55" cy="38" r="2" fill="#1d2340"/><path d="M50 42 l13 3 l-13 3z" fill="#ff8a2a"/><path d="M40 52 q10 6 20 0" stroke="#d8443a" stroke-width="5" fill="none" stroke-linecap="round"/><circle cx="16" cy="22" r="3" fill="#ffffff"/><circle cx="84" cy="34" r="3" fill="#ffffff"/><circle cx="80" cy="12" r="2.5" fill="#ffffff"/>',
  midi: '<rect width="100" height="100" fill="#8fd0ff"/><circle cx="50" cy="16" r="11" fill="#ffd95a"/><path d="M50 -2v4M30 10l-6-3M70 10l6-3M32 26l-5 4M68 26l5 4" stroke="#ffd95a" stroke-width="4" stroke-linecap="round"/><circle cx="50" cy="66" r="25" fill="#ffffff" stroke="#d6dbef" stroke-width="3"/><circle cx="43" cy="62" r="8" fill="#e58a3a"/><circle cx="57" cy="60" r="8" fill="#6bbf59"/><circle cx="52" cy="74" r="6" fill="#d8443a"/><path d="M14 46v18m-4-18v8q4 5 8 0v-8M14 64v24M88 46v42M88 46q-8 6 -5 22h5" stroke="#1d2340" stroke-width="3.5" fill="none" stroke-linecap="round"/>',
  gouter: '<rect width="100" height="100" fill="#ffbe85"/><path d="M34 30 q-6 -8 0 -16 M50 30 q-6 -8 0 -16" stroke="#ffffff" stroke-width="5" fill="none" stroke-linecap="round"/><rect x="20" y="38" width="44" height="44" rx="8" fill="#d8443a"/><path d="M64 48 q18 10 0 24" fill="none" stroke="#d8443a" stroke-width="7"/><ellipse cx="42" cy="42" rx="18" ry="5" fill="#7a4a2a"/><circle cx="36" cy="41" r="3.5" fill="#ffffff"/><circle cx="46" cy="43" r="3.5" fill="#ffffff"/><circle cx="80" cy="80" r="13" fill="#c98a4b"/><circle cx="76" cy="77" r="2.3" fill="#5b2e23"/><circle cx="84" cy="80" r="2.3" fill="#5b2e23"/><circle cx="78" cy="86" r="2.3" fill="#5b2e23"/>',
  reveillon: '<rect width="100" height="100" fill="#6b5bb5"/><rect x="14" y="56" width="62" height="26" rx="13" fill="#7a4a2a"/><circle cx="72" cy="69" r="13" fill="#e9c98f"/><path d="M72 69 m-7 0 a7 7 0 1 0 7 -7" fill="none" stroke="#7a4a2a" stroke-width="2.5"/><path d="M18 56 q10 8 20 0 q10 8 20 0" fill="#ffffff"/><circle cx="40" cy="50" r="4.5" fill="#d8443a"/><path d="M44 50 q9 -9 15 0 q-8 6 -15 0z" fill="#2f9e6e"/><rect x="24" y="24" width="7" height="30" fill="#ffffff"/><ellipse cx="27.5" cy="17" rx="5" ry="8" fill="#ffb020"/><rect x="84" y="34" width="7" height="48" fill="#ffffff"/><ellipse cx="87.5" cy="27" rx="5" ry="8" fill="#ffb020"/>',
  dodo: '<rect width="100" height="100" fill="#27306b"/><path d="M74 12 a16 16 0 1 0 14 24 a13 13 0 0 1 -14 -24z" fill="#fdf6d8"/><circle cx="20" cy="16" r="2" fill="#ffffff"/><circle cx="46" cy="10" r="1.6" fill="#ffffff"/><rect x="8" y="46" width="8" height="44" rx="3" fill="#8a5a3a"/><rect x="10" y="74" width="82" height="14" rx="5" fill="#8a5a3a"/><ellipse cx="30" cy="66" rx="15" ry="8" fill="#ffffff"/><circle cx="32" cy="58" r="10" fill="#f6c9a0"/><path d="M27 58 q2 2 4 0 M34 58 q2 2 4 0" stroke="#1d2340" stroke-width="1.6" fill="none" stroke-linecap="round"/><path d="M24 54 Q20 40 6 46 Q16 48 18 56Z" fill="#d8443a"/><path d="M24 76 q0 -16 18 -16 h32 q16 0 16 16z" fill="#d8443a"/><text x="50" y="44" font-size="17" fill="#ffffff" font-family="Baloo 2,sans-serif" font-weight="800">z</text><text x="60" y="32" font-size="22" fill="#ffffff" font-family="Baloo 2,sans-serif" font-weight="800">Z</text>',
  perenoel: '<rect width="100" height="100" fill="#141a4d"/><circle cx="60" cy="36" r="27" fill="#fdf6d8"/><circle cx="14" cy="18" r="2" fill="#ffffff"/><circle cx="26" cy="46" r="1.6" fill="#ffffff"/><circle cx="90" cy="70" r="2" fill="#ffffff"/><g transform="translate(44 40) scale(.5) rotate(-8)"><ellipse cx="72" cy="0" rx="17" ry="8.5" fill="#7a4a2a"/><ellipse cx="97" cy="-18" rx="8" ry="5.5" fill="#7a4a2a"/><path d="M84 -4 L94 -16 M60 4 l-4 16 M68 5 l2 15 M80 5 l-2 15 M86 3 l5 15" stroke="#7a4a2a" stroke-width="5" stroke-linecap="round"/><circle cx="105" cy="-18" r="3.4" fill="#ff4d4d"/><path d="M-56 20 H12 Q26 20 26 8" fill="none" stroke="#b5802f" stroke-width="5" stroke-linecap="round"/><path d="M-56 -8 Q-58 13 -36 13 H6 Q22 13 22 -4 Q12 3 2 -8Z" fill="#d8443a"/><circle cx="-40" cy="-14" r="13" fill="#7a4a2a"/><ellipse cx="-16" cy="-10" rx="11" ry="11" fill="#d8443a"/><circle cx="-13" cy="-25" r="7.5" fill="#f6c9a0"/><path d="M-21 -28 Q-18 -42 -4 -36 Q-10 -32 -6 -28Z" fill="#d8443a"/></g><path d="M0 86 Q50 72 100 86 V100 H0Z" fill="#ffffff"/><rect x="12" y="72" width="22" height="18" rx="2" fill="#2f9e6e"/><path d="M23 72v18" stroke="#f6c85f" stroke-width="4"/>',
  train: '<rect width="100" height="100" fill="#cfe9ff"/><path d="M0 84 H100 V100 H0Z" fill="#ffffff"/><circle cx="52" cy="14" r="8" fill="#ffffff"/><circle cx="38" cy="8" r="6" fill="#ffffff"/><rect x="12" y="30" width="32" height="46" rx="6" fill="#a3352e"/><rect x="18" y="38" width="20" height="16" rx="3" fill="#ffd76a"/><rect x="40" y="48" width="46" height="28" rx="9" fill="#d8443a"/><path d="M62 48 L58 28 H76 L72 48Z" fill="#1d2340"/><path d="M84 68 L96 80 H84Z" fill="#f6c85f"/><circle cx="26" cy="80" r="9" fill="#1d2340"/><circle cx="50" cy="80" r="9" fill="#1d2340"/><circle cx="74" cy="80" r="9" fill="#1d2340"/><circle cx="26" cy="80" r="3" fill="#f6c85f"/><circle cx="50" cy="80" r="3" fill="#f6c85f"/><circle cx="74" cy="80" r="3" fill="#f6c85f"/>',
  sapin: '<rect width="100" height="100" fill="#2a3566"/><rect x="44" y="82" width="12" height="12" fill="#7a4a2a"/><path d="M50 44 L84 86 H16Z" fill="#1f7d55"/><path d="M50 26 L76 62 H24Z" fill="#2a9163"/><path d="M50 10 L68 38 H32Z" fill="#35a672"/><polygon points="50,2 52.6,8.4 59.5,8.9 54.2,13.4 55.9,20.1 50,16.4 44.1,20.1 45.8,13.4 40.5,8.9 47.4,8.4" fill="#f6c85f"/><circle cx="42" cy="34" r="4" fill="#ff5a4d"/><circle cx="58" cy="50" r="4" fill="#ffd24a"/><circle cx="38" cy="56" r="4" fill="#4fb4ff"/><circle cx="64" cy="74" r="4" fill="#ff5a4d"/><circle cx="46" cy="72" r="4" fill="#7be07b"/><circle cx="28" cy="78" r="4" fill="#ffd24a"/>',
  luge: '<rect width="100" height="100" fill="#9fd6ff"/><path d="M0 40 L100 86 V100 H0Z" fill="#ffffff"/><g transform="translate(50 60) rotate(24)"><path d="M-30 0 H22 Q32 0 32 -9" fill="none" stroke="#a3352e" stroke-width="5" stroke-linecap="round"/><rect x="-24" y="-10" width="42" height="7" rx="3" fill="#e0a04a"/><path d="M-14 -10 L-10 -34 Q0 -40 8 -34 L12 -10Z" fill="#2f9e6e"/><circle cx="0" cy="-44" r="10" fill="#f6c9a0"/><path d="M-10 -48 Q-2 -78 -26 -66 Q-12 -62 10 -48Z" fill="#d8443a"/><circle cx="-26" cy="-66" r="4" fill="#ffffff"/></g>',
  lanterne: '<rect width="100" height="100" fill="#4b3f94"/><circle cx="50" cy="56" r="40" fill="#ffd76a" opacity=".35"/><path d="M50 8 v14" stroke="#f6c85f" stroke-width="4"/><path d="M34 26 h32 l-6 -8 h-20z" fill="#1d2340"/><rect x="32" y="26" width="36" height="50" rx="6" fill="#ffd76a" stroke="#1d2340" stroke-width="5"/><path d="M50 26v50" stroke="#1d2340" stroke-width="3"/><ellipse cx="50" cy="56" rx="6" ry="11" fill="#ff8a2a"/><rect x="30" y="76" width="40" height="8" rx="3" fill="#1d2340"/>'
};
ICONES.lutin = '<rect width="100" height="100" fill="#bfe6ff"/><path d="M0 84 Q50 72 100 84 V100 H0Z" fill="#ffffff"/><circle cx="16" cy="20" r="3" fill="#ffffff"/><circle cx="84" cy="30" r="3" fill="#ffffff"/><circle cx="78" cy="62" r="2.5" fill="#ffffff"/>' + lutin(50, 90, 1.12, { habit: '#4f7fd0' });
function icone(k) { return '<svg class="ico" viewBox="0 0 100 100" aria-hidden="true">' + ICONES[k] + '</svg>'; }

/* ───────────────────────── le village selon l'heure ───────────────────────── */

var CIEL = [[0, '#0b1038', '#27306e'], [5.6, '#121948', '#39387f'], [7.1, '#4a5bb0', '#ff9f7a'], [8.5, '#6fb7ee', '#ffe3c4'], [10, '#5fb0ee', '#d5efff'],
  [14.6, '#58a9ea', '#d9f0ff'], [16.3, '#6a8fd8', '#ffd9a8'], [17.5, '#4b3f94', '#ff8f66'], [18.7, '#1a1f55', '#5a4690'], [20.4, '#0b1038', '#27306e'], [24, '#0b1038', '#27306e']]
  .map(function (c) { return [c[0], hex(c[1]), hex(c[2])]; });
var NUIT = [0.40, 0.46, 0.80];
var el = {}, teintes = [], fens = [], lueurs = [], dernierD = -1, dernierEtat = '';

function preparer() {
  ['c1', 'c2', 'etoiles', 'soleil', 'lune', 'traineau', 'train', 'aigH', 'aigM', 'zone', 'baieFond', 'baieNuit', 'zzz', 'intTable', 'intLit', 'intDort', 'intAssis',
    'intLutin', 'feuInt', 'haloLampe', 'lumSapin', 'etoileSapin', 'bh1', 'bh2', 'bh3', 'lutinDehors', 'lanterne', 'luge', 'lugeIn', 'fumeeMaison', 'phare', 'cadeaux',
    'clocheHaut', 'cadreHorloge', 'brilleH', 'brilleM', 'aideMin', 'secteur', 'fantH', 'fantM', 'btnCloche', 'btnPlus', 'btnMoins', 'horloge', 'tour', 'boutons']
    .forEach(function (id) { el[id] = document.getElementById(id); });
  // tout ce qui est dans #terre (hors .lum) reçoit une teinte de nuit calculée depuis sa couleur de jour
  (function marche(n) {
    for (var c = n.firstElementChild; c; c = c.nextElementSibling) {
      if (c.classList.contains('lum')) continue;
      var f = c.getAttribute('fill'), st = c.getAttribute('stroke');
      if (f && f.charAt(0) === '#') teintes.push([c, 'fill', hex(f)]);
      if (st && st.charAt(0) === '#') teintes.push([c, 'stroke', hex(st)]);
      marche(c);
    }
  })(document.getElementById('terre'));
  fens = $$('#scene .fen'); lueurs = $$('#scene .lueur');
}

var VITRE_J = hex('#a9d6f7'), VITRE_N = hex('#27315f'), VITRE_L = hex('#ffd76a');
function etatMaison(h) {
  if (h < 7) return 'dodo'; if (h < 8) return 'reveil'; if (h < 9) return 'petitdej'; if (h < 12) return 'matin';
  if (h < 13.5) return 'dejeuner'; if (h < 16) return 'luge'; if (h < 17) return 'gouter'; if (h < 19.5) return 'soir';
  if (h < 21) return 'reveillon'; return 'dodo';
}
var montre = function (e, oui) { e.style.display = oui ? '' : 'none'; };

function peindre(t, pTraineau) {
  t = mod(t, 1440);
  var h = t / 60, i;
  // ciel
  for (i = 0; i < CIEL.length - 1 && CIEL[i + 1][0] <= h; i++);
  var A = CIEL[i], B = CIEL[Math.min(i + 1, CIEL.length - 1)], k = B[0] > A[0] ? (h - A[0]) / (B[0] - A[0]) : 0;
  el.c1.setAttribute('stop-color', mel(A[1], B[1], k)); el.c2.setAttribute('stop-color', mel(A[2], B[2], k));
  var d = 1 - doux(6.3, 8.4, h) + doux(16.4, 18.6, h);
  el.etoiles.setAttribute('opacity', doux(.45, .95, d).toFixed(2));
  el.etoiles.classList.toggle('jour', d <= .45);   // en plein jour, les 90 étoiles invisibles ne scintillent plus pour rien
  var p = (h - 7.3) / 10.4;
  el.soleil.setAttribute('transform', 'translate(' + (500 - 600 * Math.cos(Math.PI * p)).toFixed(1) + ' ' + (640 - 340 * Math.sin(Math.PI * borne(p, -.2, 1.2))).toFixed(1) + ')');
  montre(el.soleil, p > -.15 && p < 1.15);
  var pl = ((h < 12 ? h + 24 : h) - 17.5) / 14;
  el.lune.setAttribute('transform', 'translate(' + (500 - 600 * Math.cos(Math.PI * pl)).toFixed(1) + ' ' + (640 - 340 * Math.sin(Math.PI * borne(pl, -.2, 1.2))).toFixed(1) + ')');
  montre(el.lune, pl > -.15 && pl < 1.15);
  // traîneau : il traverse le ciel autour de minuit
  var dm = mod(t + 720, 1440) - 720, pt = pTraineau != null ? pTraineau : (Math.abs(dm) < 30 ? (dm + 30) / 60 : null);
  if (pt == null) el.traineau.setAttribute('opacity', 0);
  else {
    el.traineau.setAttribute('opacity', 1);
    el.traineau.setAttribute('transform', 'translate(' + (-380 + 1680 * pt).toFixed(1) + ' ' + (330 - 40 * Math.sin(Math.PI * pt)).toFixed(1) + ') rotate(' + (-12 + 24 * pt).toFixed(1) + ')');
  }
  // teinte de nuit
  var dq = Math.round(d * 40) / 40;
  if (dq !== dernierD) {
    dernierD = dq;
    for (i = 0; i < teintes.length; i++) {
      var c = teintes[i][2];
      teintes[i][0].setAttribute(teintes[i][1], 'rgb(' + Math.round(c[0] * (1 - dq * (1 - NUIT[0]))) + ',' + Math.round(c[1] * (1 - dq * (1 - NUIT[1]))) + ',' + Math.round(c[2] * (1 - dq * (1 - NUIT[2]))) + ')');
    }
  }
  // lumières
  var eveil = doux(6.4, 6.9, h) * (1 - doux(21.6, 22.1, h)), L = eveil * doux(.25, .7, d), vitre = mel([lerp(VITRE_J[0], VITRE_N[0], d), lerp(VITRE_J[1], VITRE_N[1], d), lerp(VITRE_J[2], VITRE_N[2], d)], VITRE_L, L);
  for (i = 0; i < fens.length; i++) fens[i].setAttribute('fill', vitre);
  for (i = 0; i < lueurs.length; i++) lueurs[i].setAttribute('opacity', (L * .45).toFixed(2));
  var lampe = doux(.3, .65, d);
  el.haloLampe.setAttribute('opacity', lampe.toFixed(2)); el.phare.setAttribute('opacity', lampe.toFixed(2));
  fens[fens.length - 1].setAttribute('fill', mel(VITRE_J, VITRE_L, Math.max(L, lampe)));
  fens[fens.length - 2].setAttribute('fill', mel(hex('#59627f'), hex('#fff3b0'), lampe));
  var sapinOn = h >= 18 || h < 7;
  el.lumSapin.classList.toggle('allume', sapinOn);
  el.etoileSapin.setAttribute('fill', sapinOn ? '#ffe066' : '#c9b070');
  // la maison des lutins
  var etat = etatMaison(h);
  if (etat !== dernierEtat) {
    dernierEtat = etat;
    var lit = etat === 'dodo' || etat === 'reveil', repas = { petitdej: 1, dejeuner: 1, gouter: 1, reveillon: 1 }[etat];
    montre(el.intLit, lit); montre(el.intTable, !lit); montre(el.intDort, etat === 'dodo'); montre(el.intAssis, etat === 'reveil');
    montre(el.zzz, etat === 'dodo'); montre(el.intLutin, !!repas); montre(el.feuInt, etat !== 'dodo');
    ['petitdej', 'dejeuner', 'gouter', 'reveillon'].forEach(function (r) { montre(document.getElementById('repas-' + r), etat === r); });
    montre(el.lutinDehors, etat === 'matin' || etat === 'soir'); montre(el.lanterne, etat === 'soir');
    montre(el.luge, etat === 'luge');
  }
  el.baieNuit.setAttribute('opacity', (etat === 'dodo' ? .62 : 0));
  el.baieFond.setAttribute('fill', mel(hex('#fdf0d5'), hex('#ffdc8f'), doux(.3, .7, d)));
  montre(el.fumeeMaison, eveil > .5);
  montre(el.bh1, h >= 9); montre(el.bh2, h >= 9.5); montre(el.bh3, h >= 10.25);
  if (etat === 'luge') {
    var u = mod(t, 40) / 40, tri = u < .5 ? u * 2 : 2 - u * 2;
    el.luge.setAttribute('transform', 'translate(' + (190 + 240 * tri).toFixed(1) + ' 638)');
    el.lugeIn.setAttribute('transform', u < .5 ? '' : 'scale(-1 1)');
  }
  // le train est en gare à chaque heure pile
  var off = mod(t + 30, 60) - 30;
  el.train.setAttribute('transform', 'translate(' + (640 + off * 60).toFixed(1) + ' 676)');
}

function periode(t) {
  var h = mod(t, 1440) / 60, soleil = '<svg viewBox="0 0 20 20"><circle cx="10" cy="10" r="5" fill="#ffb020"/><path d="M10 1v2.5M10 16.5V19M1 10h2.5M16.5 10H19M3.6 3.6l1.8 1.8M14.6 14.6l1.8 1.8M3.6 16.4l1.8-1.8M14.6 5.4l1.8-1.8" stroke="#ffb020" stroke-width="2" stroke-linecap="round"/></svg>',
    lune = '<svg viewBox="0 0 20 20"><path d="M13 2.5a8 8 0 1 0 4.5 12.2A6.6 6.6 0 0 1 13 2.5z" fill="#4b5bb8"/></svg>';
  if (h < 6.5 || h >= 21) return lune + 'la nuit';
  if (h < 12) return soleil + 'le matin';
  if (h < 13.5) return soleil + 'midi';
  if (h < 17.5) return soleil + 'l’après-midi';
  return lune + 'le soir';
}

/* ───────────────────────── l'heure en mots ───────────────────────── */

var NOMS = ['douze', 'une', 'deux', 'trois', 'quatre', 'cinq', 'six', 'sept', 'huit', 'neuf', 'dix', 'onze'], NB = { 5: 'cinq', 10: 'dix', 20: 'vingt', 25: 'vingt-cinq' };
function hNom(H) { H = mod(H, 24); if (H === 0) return 'minuit'; if (H === 12) return 'midi'; return NOMS[H % 12] + (H % 12 === 1 ? ' heure' : ' heures'); }
function enMots(t) {
  t = mod(Math.round(t), 1440);
  var H = Math.floor(t / 60), m = t % 60;
  if (m === 0) return hNom(H);
  if (m === 15) return hNom(H) + ' et quart';
  if (m === 30) return hNom(H) + (H % 12 === 0 ? ' et demi' : ' et demie');
  if (m === 45) return hNom(H + 1) + ' moins le quart';
  if (m > 30) return hNom(H + 1) + ' moins ' + NB[60 - m];
  return hNom(H) + ' ' + NB[m];
}
function enChiffres(t) { t = mod(Math.round(t), 1440); return (Math.floor(t / 60) % 12 || 12) + ' h ' + ('0' + (t % 60)).slice(-2); }

/* ───────────────────────── les missions ───────────────────────── */

var MOMENTS = {
  reveil: { t: 420, nom: 'Le réveil, le matin' }, petitdej: { t: 480, nom: 'Le petit-déjeuner' }, neige: { t: 600, nom: 'Les jeux dans la neige' },
  midi: { t: 720, nom: 'Le repas de midi' }, gouter: { t: 960, nom: 'Le goûter' }, reveillon: { t: 1200, nom: 'Le repas du réveillon, le soir' },
  dodo: { t: 1260, nom: 'Au lit, c’est la nuit' }, perenoel: { t: 1440, nom: 'Le Père Noël passe, à minuit' }
};
var VERTE = '<b class="v">petite aiguille verte</b>', ROUGE = '<b class="r">grande aiguille rouge</b>';
function h4(n, cible, depart, ic, titre, bravo, guide, evt) {
  return { type: 'heure', cible: cible, depart: depart, ic: ic, titre: titre, badge: String(n), guide: guide, evt: evt,
    consigne: 'Mets la ' + VERTE + ' sur le ' + n + ', puis sonne la cloche.', bravo: bravo };
}
function ordre(cartes, titre, depart) {
  return { type: 'ordre', depart: depart, cartes: cartes, titre: titre, consigne: 'Touche les images dans l’ordre, du matin jusqu’à la nuit. Que font les lutins en premier ?', bravo: 'La journée est dans le bon ordre !' };
}
/* À chaque rang, plusieurs variantes de même difficulté : `tirer` en prend une au hasard pour chaque partie. */
var M4 = [
  [ordre(['reveil', 'midi', 'dodo'], 'La journée des lutins', 360), ordre(['petitdej', 'midi', 'dodo'], 'La journée des lutins', 360),
    ordre(['reveil', 'neige', 'dodo'], 'La journée des lutins', 360), ordre(['petitdej', 'neige', 'dodo'], 'La journée des lutins', 360)],
  [h4(7, 420, 300, 'reveil', 'Les lutins se réveillent à 7 heures.', 'Il est 7 heures. Debout, les lutins !', true),
    h4(8, 480, 360, 'petitdej', 'Le petit-déjeuner est à 8 heures.', 'Il est 8 heures. Bon appétit !', true)],
  [h4(8, 480, 420, 'petitdej', 'Le petit-déjeuner est à 8 heures.', 'Il est 8 heures. Bon appétit !', true),
    h4(9, 540, 480, 'lutin', 'Les lutins sortent jouer à 9 heures.', 'Il est 9 heures. Vite, dans la neige !', true)],
  [h4(10, 600, 480, 'train', 'Le train des jouets arrive à 10 heures.', 'Il est 10 heures. Tchou tchou, le train est en gare !', false, 'train'),
    h4(11, 660, 540, 'train', 'Le train des jouets arrive à 11 heures.', 'Il est 11 heures. Tchou tchou, le train est en gare !', false, 'train'),
    h4(11, 660, 540, 'neige', 'Le bonhomme de neige est fini à 11 heures.', 'Il est 11 heures. Il a même un chapeau !')],
  [ordre(['petitdej', 'neige', 'gouter', 'dodo'], 'Du matin jusqu’au soir'), ordre(['reveil', 'neige', 'gouter', 'dodo'], 'Du matin jusqu’au soir'),
    ordre(['reveil', 'midi', 'gouter', 'dodo'], 'Du matin jusqu’au soir')],
  [h4(12, 720, 600, 'midi', 'À midi, on passe à table : il est 12 heures.', 'Il est midi. Les deux aiguilles sont sur le 12 !')],
  [h4(2, 840, 720, 'luge', 'La course de luge démarre à 2 heures.', 'Il est 2 heures. Trois, deux, un… partez !'),
    h4(3, 900, 780, 'train', 'Le train des jouets arrive à 3 heures.', 'Il est 3 heures. Tchou tchou, le train est en gare !', false, 'train'),
    h4(4, 960, 840, 'gouter', 'Le goûter est à 4 heures.', 'Il est 4 heures. Miam, un chocolat chaud !')],
  [ordre(['reveil', 'midi', 'reveillon', 'perenoel'], 'Le grand jour du réveillon'), ordre(['petitdej', 'midi', 'reveillon', 'perenoel'], 'Le grand jour du réveillon'),
    ordre(['reveil', 'neige', 'reveillon', 'perenoel'], 'Le grand jour du réveillon'), ordre(['petitdej', 'neige', 'reveillon', 'perenoel'], 'Le grand jour du réveillon')],
  [h4(5, 1020, 900, 'lanterne', 'Les lutins allument les lanternes à 5 heures.', 'Il est 5 heures. Que de jolies lumières !'),
    h4(6, 1080, 960, 'sapin', 'Le sapin s’allume à 6 heures du soir.', 'Il est 6 heures. Comme le sapin brille !')],
  [h4(8, 1200, 1080, 'reveillon', 'Le repas du réveillon commence à 8 heures du soir.', 'Il est 8 heures. Joyeux réveillon !'),
    h4(9, 1260, 1140, 'dodo', 'Les lutins vont au lit à 9 heures.', 'Il est 9 heures. Bonne nuit, les lutins !')]
];
function h7(cible, depart, ic, badge, titre, consigne, suite, astuce, evt) {
  return { type: 'heure', cible: cible, depart: depart, ic: ic, badge: badge, long: true, titre: titre, consigne: consigne, bravo: 'Il est ' + enMots(cible) + '. ' + suite, astuce: astuce, evt: evt };
}
function duree(depart, min, ic, badge, titre, consigne, suite, astuce, evt) {
  var m = h7(depart + min, depart, ic, badge, titre, consigne, suite, astuce, evt); m.duree = min; return m;
}
/* La première journée des 7 ans se joue en heures, demies et quarts (le programme du CE1) ; seule la dernière mission compte les minutes de cinq en cinq.
 * Quand l'enfant a déjà terminé une journée, le goûter et les lanternes deviennent des défis en minutes eux aussi : `tirer` choisit. */
function defi7() { var m = h7.apply(null, arguments); m.defi = true; return m; }
var compte = function (n) { return [5, 10, 15, 20, 25].slice(0, n / 5).join(', '); };
function gouter(n) {
  return defi7(960 + n, 930, 'gouter', '4 h ' + n, 'Défi ! Le goûter est servi à ' + enMots(960 + n) + '.', 'Règle l’horloge sur 4 h ' + n + '.', 'Le chocolat est bien chaud !',
    'De chiffre en chiffre, la ' + ROUGE + ' compte 5 minutes : ' + compte(n) + '.');
}
function lanternes(n) {
  return defi7(1080 - n, 1020, 'lanterne', '6 h moins ' + n, 'Défi ! Les lutins sortent les lanternes à ' + enMots(1080 - n) + '.', 'Il manque ' + n + ' minutes avant 6 heures.', 'Dans ' + NB[n] + ' minutes, le sapin s’allume !',
    'Moins ' + NB[n] + ' : il manque ' + n + ' minutes. La ' + ROUGE + ' est sur le ' + (12 - n / 5) + ', ' + { 5: 'un chiffre', 10: 'deux chiffres', 20: 'quatre chiffres' }[n] + ' avant le 12.');
}
function pereNoel(n) {
  return duree(1440 - n, n, 'perenoel', '+ ' + n + ' minutes', 'Défi ! Il est ' + enMots(1440 - n) + '. Le Père Noël passe dans ' + n + ' minutes.', 'Avance l’horloge jusqu’à son passage.', 'Le voilà !',
    n + ' minutes : la ' + ROUGE + ' avance de ' + n / 5 + ' chiffres, ' + compte(n) + '.');
}
var M7 = [
  [h7(420, 330, 'reveil', '7 h 00', 'Les lutins se réveillent à sept heures pile.', 'Règle l’horloge sur sept heures, puis sonne la cloche.', 'Debout, les lutins !',
      'Pour une heure pile, la ' + ROUGE + ' est tout en haut, sur le 12.'),
    h7(480, 390, 'petitdej', '8 h 00', 'Le petit-déjeuner est servi à 8 heures pile.', 'Règle l’horloge sur huit heures, puis sonne la cloche.', 'Bon appétit, les lutins !',
      'Pour une heure pile, la ' + ROUGE + ' est tout en haut, sur le 12.'),
    h7(540, 450, 'train', '9 h 00', 'Le train des jouets entre en gare à neuf heures pile.', 'Règle l’horloge sur neuf heures, puis sonne la cloche.', 'Tchou tchou !',
      'Pour une heure pile, la ' + ROUGE + ' est tout en haut, sur le 12.', 'train')],
  [h7(510, 420, 'petitdej', '8 h 30', 'Les lutins finissent leur petit-déjeuner à huit heures et demie.', 'Règle l’horloge sur 8 h 30.', 'Les bols sont vides !',
      'Et demie : la ' + ROUGE + ' fait un demi-tour et descend sur le 6.'),
    h7(570, 480, 'lutin', '9 h 30', 'Les lutins sortent jouer à neuf heures et demie.', 'Règle l’horloge sur 9 h 30.', 'Vite, dans la neige !',
      'Et demie : la ' + ROUGE + ' fait un demi-tour et descend sur le 6.')],
  [h7(615, 570, 'neige', '10 h 15', 'Le bonhomme de neige est terminé à dix heures et quart.', 'Règle l’horloge sur 10 h 15.', 'Il a même un chapeau !',
      'Et quart : la ' + ROUGE + ' fait un quart de tour, jusqu’au 3.'),
    h7(675, 600, 'lutin', '11 h 15', 'La bataille de boules de neige commence à onze heures et quart.', 'Règle l’horloge sur 11 h 15.', 'Attention, ça vole !',
      'Et quart : la ' + ROUGE + ' fait un quart de tour, jusqu’au 3.')],
  [h7(750, 660, 'midi', '12 h 30', 'Le repas est prêt à midi et demi.', 'Règle l’horloge sur 12 h 30.', 'À table !',
      'Et demi : la ' + ROUGE + ' descend sur le 6.'),
    h7(810, 720, 'luge', '1 h 30', 'Les lutins sortent les luges à une heure et demie.', 'Règle l’horloge sur 1 h 30.', 'En piste !',
      'Et demie : la ' + ROUGE + ' descend sur le 6.')],
  [h7(885, 810, 'luge', '3 h moins le quart', 'La course de luge démarre à trois heures moins le quart.', 'Il manque un quart d’heure avant 3 heures.', 'Trois, deux, un… partez !',
      'Moins le quart : la ' + ROUGE + ' est sur le 9. Il reste un quart de tour avant 3 heures.'),
    h7(945, 840, 'luge', '4 h moins le quart', 'La dernière descente de luge part à quatre heures moins le quart.', 'Il manque un quart d’heure avant 4 heures.', 'Accrochez-vous !',
      'Moins le quart : la ' + ROUGE + ' est sur le 9. Il reste un quart de tour avant 4 heures.')],
  [h7(975, 930, 'gouter', '4 h 15', 'Le goûter est servi à quatre heures et quart.', 'Règle l’horloge sur 4 h 15.', 'Le chocolat est bien chaud !',
      'Et quart : la ' + ROUGE + ' fait un quart de tour, jusqu’au 3.'),
    h7(990, 930, 'gouter', '4 h 30', 'Le goûter est servi à quatre heures et demie.', 'Règle l’horloge sur 4 h 30.', 'Le chocolat est bien chaud !',
      'Et demie : la ' + ROUGE + ' descend sur le 6.'), gouter(10), gouter(20), gouter(25)],
  [h7(1050, 1020, 'lanterne', '5 h 30', 'Les lutins sortent les lanternes à cinq heures et demie.', 'Règle l’horloge sur 5 h 30.', 'Que de jolies lumières !',
      'Et demie : la ' + ROUGE + ' descend sur le 6.'),
    h7(1065, 1020, 'lanterne', '6 h moins le quart', 'Les lutins sortent les lanternes à six heures moins le quart.', 'Il manque un quart d’heure avant 6 heures.', 'Que de jolies lumières !',
      'Moins le quart : la ' + ROUGE + ' est sur le 9. Il reste un quart de tour avant 6 heures.'), lanternes(5), lanternes(10), lanternes(20)],
  [duree(1110, 30, 'train', '+ ½ heure', 'Il est six heures et demie. Le dernier train arrive dans une demi-heure.', 'Avance l’horloge jusqu’à l’heure d’arrivée du train.', 'Le dernier train entre en gare !',
      'Une demi-heure, c’est 30 minutes : la ' + ROUGE + ' fait un demi-tour.', 'train'),
    duree(1125, 15, 'train', '+ ¼ d’heure', 'Il est sept heures moins le quart. Le dernier train arrive dans un quart d’heure.', 'Avance l’horloge jusqu’à l’heure d’arrivée du train.', 'Le dernier train entre en gare !',
      'Un quart d’heure, c’est 15 minutes : la ' + ROUGE + ' fait un quart de tour.', 'train')],
  [duree(1155, 15, 'reveillon', '+ ¼ d’heure', 'Il est sept heures et quart. Le réveillon commence dans un quart d’heure.', 'Avance l’horloge jusqu’au début du repas.', 'Le réveillon commence !',
      'Un quart d’heure, c’est 15 minutes : la ' + ROUGE + ' fait un quart de tour.'),
    duree(1140, 30, 'reveillon', '+ ½ heure', 'Il est sept heures. Le réveillon commence dans une demi-heure.', 'Avance l’horloge jusqu’au début du repas.', 'Le réveillon commence !',
      'Une demi-heure, c’est 30 minutes : la ' + ROUGE + ' fait un demi-tour.')],
  [pereNoel(10), pereNoel(20), pereNoel(25)]
];
/* ───────── de 3 à 12 ans, quand un joueur est choisi ─────────
 * Une question à réponses (type 'choix') a une seule bonne réponse, `bon` ; chaque autre réponse porte dans `non` l'explication de l'erreur qu'elle trahit.
 * `calc` garde les nombres de la question : verifier.js refait le calcul de son côté. `fin` : où va l'horloge une fois la réponse trouvée. */
function image(depart, bon, autre, titre, consigne, non, bravo) {
  var o = { type: 'choix', petit: true, depart: depart, bon: bon, non: {}, titre: titre, consigne: consigne, bravo: bravo }; o.non[autre] = non; return o;
}
// À trois ans : cinq missions, deux images à la fois, et l'aiguille à un ou deux pas du chiffre qui brille.
var M3 = [
  [image(420, 'reveil', 'dodo', 'C’est le matin !', 'Le soleil se lève. Touche l’image du matin.', 'Au lit, c’est pour la nuit. Le matin, on se réveille !', 'Bonjour, les lutins !'),
    image(480, 'petitdej', 'dodo', 'C’est le matin !', 'Le soleil brille. Touche l’image du matin.', 'Au lit, c’est pour la nuit. Le matin, on prend le petit-déjeuner !', 'Bon appétit, les lutins !')],
  [ordre(['neige', 'dodo'], 'Le jour, puis la nuit'), ordre(['midi', 'dodo'], 'Le jour, puis la nuit')].map(function (m) {
    m.consigne = 'Touche d’abord l’image du jour. Touche ensuite celle de la nuit.'; m.bravo = 'Le jour, on joue. La nuit, on dort !'; return m;
  }),
  [h4(1, 780, 720, 'train', 'Le train arrive à 1 heure.', 'Il est 1 heure. Tchou tchou !', true, 'train'),
    h4(2, 840, 780, 'train', 'Le train arrive à 2 heures.', 'Il est 2 heures. Tchou tchou !', true, 'train')],
  [h4(3, 900, 780, 'train', 'Le train repart à 3 heures.', 'Il est 3 heures. Tchou tchou !', true, 'train'),
    h4(3, 900, 840, 'luge', 'On fait de la luge à 3 heures.', 'Il est 3 heures. En piste !', true)],
  [image(1320, 'dodo', 'luge', 'C’est la nuit !', 'La lune brille. Touche l’image de la nuit.', 'La luge, c’est pour le jour. La nuit, on dort !', 'Chut, les lutins dorment !'),
    image(1320, 'dodo', 'neige', 'C’est la nuit !', 'La lune brille. Touche l’image de la nuit.', 'Les jeux dans la neige, c’est pour le jour. La nuit, on dort !', 'Chut, les lutins dorment !')]
];
// À cinq ans : les missions des petits, sans le chiffre qui brille d'avance, et quatre images dès le début.
var M5 = [M4[4].map(function (m) { m = Object.create(m); m.depart = 360; return m; })].concat(M4.slice(1, 4), [M4[7].map(function (m) { m = Object.create(m); m.titre = 'Du matin jusqu’à minuit'; return m; })], M4.slice(5))
  .map(function (l) { return l.map(function (m) { if (!m.guide) return m; m = Object.create(m); m.guide = false; return m; }); });
// À six ans : les heures pile et les demies d'abord ; un seul quart, bien expliqué.
var M6 = [M7[0], M7[1],
  [h7(630, 570, 'neige', '10 h 30', 'Le bonhomme de neige est terminé à dix heures et demie.', 'Règle l’horloge sur 10 h 30.', 'Il a même un chapeau !', 'Et demie : la ' + ROUGE + ' fait un demi-tour et descend sur le 6.'),
    h7(660, 600, 'lutin', '11 h 00', 'La bataille de boules de neige commence à onze heures pile.', 'Règle l’horloge sur onze heures.', 'Attention, ça vole !', 'Pour une heure pile, la ' + ROUGE + ' est tout en haut, sur le 12.')],
  M7[3],
  [h7(870, 810, 'luge', '2 h 30', 'La course de luge démarre à deux heures et demie.', 'Règle l’horloge sur 2 h 30.', 'Trois, deux, un… partez !', 'Et demie : la ' + ROUGE + ' descend sur le 6.'),
    h7(900, 810, 'train', '3 h 00', 'Le train des jouets entre en gare à trois heures pile.', 'Règle l’horloge sur trois heures.', 'Tchou tchou !', 'Pour une heure pile, la ' + ROUGE + ' est tout en haut, sur le 12.', 'train')],
  [M7[5][0]], [M7[6][0]], [M7[7][0]],
  [h7(1200, 1110, 'reveillon', '8 h 00', 'Le réveillon commence à huit heures pile.', 'Règle l’horloge sur huit heures.', 'Joyeux réveillon !', 'Pour une heure pile, la ' + ROUGE + ' est tout en haut, sur le 12.')],
  [duree(1410, 30, 'perenoel', '+ ½ heure', 'Il est onze heures et demie. Le Père Noël passe dans une demi-heure.', 'Avance l’horloge jusqu’à son passage.', 'Le voilà !', 'Une demi-heure, c’est 30 minutes : la ' + ROUGE + ' fait un demi-tour.')]
];

// ---------- les grands, de 9 à 12 ans : l'heure sur 24 heures, les durées, les fuseaux ----------
function h24(t) { if (t !== 1440) t = mod(t, 1440); return Math.floor(t / 60) + ' h' + (t % 60 ? ' ' + ('0' + t % 60).slice(-2) : ''); }
function dur(n) { var h = Math.floor(n / 60), m = n % 60; return !h ? m + ' min' : h + ' h' + (m ? ' ' + ('0' + m).slice(-2) : ''); }
function lecture(t) { return t >= 780 ? h24(t) + ', c’est ' + enMots(t) + ' ' + (t < 1080 ? 'de l’après-midi' : 'du soir') + '.' : 'Il est bien ' + h24(t) + '.'; }
function grande(cible, depart, ic, titre, consigne, astuce, bravo, calc) { return { type: 'heure', grand: true, cible: cible, depart: depart, ic: ic, titre: titre, consigne: consigne, astuce: astuce, bravo: bravo, calc: calc }; }
// compter comme sur une frise : les heures entières, puis on s'arrête à l'heure pile
function bonds(t, n, s) {
  var h = Math.floor(n / 60), m = n % 60, a = t + s * h * 60, pile = s > 0 ? mod(-a, 60) : mod(a, 60), x = '';
  if (h) x = 'Les heures d’abord : ' + h24(t) + (s > 0 ? ' + ' : ' − ') + h + ' h = ' + h24(a) + '. ' + (m ? 'Puis ' : ''); else x = 'Fais ' + (s > 0 ? 'des bonds en avant. ' : 'des bonds en arrière. ');
  if (m) x += m + ' minutes : ' + (pile && m > pile ? pile + ' pour ' + (s > 0 ? 'arriver à ' : 'revenir à ') + h24(a + s * pile) + ', et encore ' + (m - pile) + '.' : 'la ' + ROUGE + (s > 0 ? ' avance' : ' recule') + ' de ' + (m === 5 ? '1 chiffre.' : m / 5 + ' chiffres.'));
  return x.trim();
}
function finit(debut, n, ic, titre, consigne) { return grande(debut + n, debut, ic, titre, consigne, bonds(debut, n, 1), lecture(debut + n), { op: '+', a: debut, n: n }); }
function commence(fin, n, depart, ic, titre, consigne) { return grande(fin - n, depart, ic, titre, consigne, 'On recule dans le temps. ' + bonds(fin, n, -1), lecture(fin - n), { op: '-', a: fin, n: n }); }
function heure24(t, depart, ic, titre) {
  return grande(t, depart, ic, titre, 'Mets l’horloge à l’heure.', 'Après midi, on continue de compter : 13 h, 14 h, 15 h… Enlève 12 pour trouver le chiffre : ' + Math.floor(t / 60) + ' − 12 = ' + (Math.floor(t / 60) - 12) + '.', lecture(t), { op: '24', a: t });
}
function choix(depart, titre, consigne, bon, non, bravo, calc, fin) { return { type: 'choix', depart: depart, fin: fin, titre: titre, consigne: consigne, bon: bon, non: non, bravo: bravo, calc: calc }; }
function ecart(a, b, titre) {
  var h = Math.floor(b / 60) - Math.floor(a / 60), non = {}, pile = mod(-a, 60), n = b - a;
  non[dur(h * 60 + Math.abs(b % 60 - a % 60))] = 'On ne peut pas soustraire les minutes à part. Fais un bond de ' + h24(a) + ' à ' + h24(a + pile) + ' : ' + pile + ' minutes. Continue ensuite jusqu’à ' + h24(b) + '.';
  non[dur(n + 60)] = 'Une heure de trop ! De ' + h24(a) + ' à ' + h24(a + n - n % 60) + ', il y a seulement ' + Math.floor(n / 60) + ' h. Ajoute ensuite les minutes.';
  return choix(a, titre, 'Combien de temps est-ce que cela dure ?', dur(n), non, 'De ' + h24(a) + ' à ' + h24(a + pile) + ' : ' + pile + ' min. Puis jusqu’à ' + h24(b) + ' : ' + dur(n - pile) + '. En tout, ' + dur(n) + '.', { op: 'ecart', a: a, b: b }, b);
}
function enHeures(depart, min, quoi) {
  var h = Math.floor(min / 60), m = min % 60, non = {};
  non[Math.floor(min / 100) + ' h ' + ('0' + min % 100).slice(-2)] = 'Une heure fait 60 minutes, pas 100. Combien de fois 60 dans ' + min + ' ?';
  non[dur(min + 60)] = 'C’est trop : ' + (h + 1) + ' h, c’est déjà ' + (h + 1) * 60 + ' minutes.';
  return choix(depart, quoi + ' dure ' + min + ' minutes.', 'Combien cela fait-il en heures et minutes ?', dur(min), non, min + ' = ' + (h > 1 ? h + ' × 60' : '60') + ' + ' + m + ' : cela fait ' + dur(min) + '.', { op: 'min', n: min });
}
function virgule(depart, texte, min, quoi) {
  var h = Math.floor(min / 60), d = texte.split(',')[1], non = {}, part = { 5: 'la moitié', 25: 'un quart', 75: 'trois quarts' }[d];
  non[h ? h + ' h ' + (d.length < 2 ? d + '0' : d) : d + ' min'] = 'Après la virgule, ce ne sont pas des minutes : 0,' + d + ' heure, c’est ' + part + ' d’une heure.';
  non[dur(min + (d === '75' ? -15 : 15))] = '0,' + d + ' heure, c’est ' + part + ' de 60 minutes. Calcule bien ' + part + ' de 60.';
  return choix(depart, quoi + ' ' + texte + (h > 1 ? ' heures.' : ' heure.'), 'Combien est-ce en heures et minutes ?', dur(min), non, '0,' + d + ' heure = ' + part + ' de 60 minutes = ' + min % 60 + ' minutes. Bien joué !', { op: 'virgule', texte: texte, n: min });
}
// les décalages avec Paris en hiver (le 24 décembre) : le village des lutins est à l'heure de Paris
var VILLES = { 'Nouméa': [600, 'en Nouvelle-Calédonie'], 'Sydney': [600, 'en Australie'], 'Tokyo': [480, 'au Japon'], 'Séoul': [480, 'en Corée du Sud'], 'Pékin': [420, 'en Chine'], 'New Delhi': [270, 'en Inde'], 'Saint-Denis': [180, 'à La Réunion'], 'Moscou': [120, 'en Russie'],
  'New York': [-360, 'aux États-Unis'], 'Montréal': [-360, 'au Canada'], 'Fort-de-France': [-300, 'en Martinique'] };
function minuitA(ville, depart) {
  var d = VILLES[ville][0];
  return grande(1440 - d, depart, 'perenoel', 'À ' + ville + ', ' + VILLES[ville][1] + ', il est ' + dur(d) + ' de plus qu’au village.', 'Quelle heure est-il au village quand minuit sonne à ' + ville + ' ?',
    'À ' + ville + ', il est déjà plus tard. Au village, il est donc plus tôt. Minuit, c’est 24 h : calcule 24 h − ' + dur(d) + '.', 'Il est ' + h24(1440 - d) + ' au village, et le Père Noël est déjà à ' + ville + ' !', { op: 'minuit', ville: ville, d: d });
}
function lendemain(ville, t) {
  var d = VILLES[ville][0], x = t + d - 1440, non = {};
  non[h24(x) + '<small>le 24 décembre</small>'] = 'L’heure est juste, mais minuit est déjà passé à ' + ville + '. Quel jour vient après le 24 ?';
  non[h24(t - d) + '<small>le 24 décembre</small>'] = 'Là-bas, il est plus tard, pas plus tôt. Il faut ajouter ' + dur(d) + '.';
  return choix(t, 'Au village, il est ' + h24(t) + ', le 24 décembre. À ' + ville + ', il est ' + dur(d) + ' de plus.', 'Quelle heure et quel jour est-il à ' + ville + ' ?', h24(x) + '<small>le 25 décembre</small>', non,
    h24(t) + ' + ' + dur(d) + ' = ' + (t + d) / 60 + ' h. On enlève 24 h : il est ' + h24(x) + ', le lendemain !', { op: 'lendemain', ville: ville, d: d, a: t });
}
function avion(ville, vol) {
  var t = 1380, d = VILLES[ville][0], paris = mod(t + vol, 1440), non = {};
  non[h24(paris)] = h24(paris) + ', c’est l’heure de Paris à l’arrivée. À ' + ville + ', il est ' + dur(-d) + ' de moins.';
  non[h24(paris - d)] = 'À ' + ville + ', il est plus tôt qu’à Paris : il faut enlever ' + dur(-d) + ', pas les ajouter.';
  return choix(t, 'Défi ! Un avion quitte Paris à ' + h24(t) + '. Il vole ' + dur(vol) + ' jusqu’à ' + ville + ', où il est ' + dur(-d) + ' de moins.', 'Quelle heure est-il à ' + ville + ' quand il se pose ?', h24(paris + d), non,
    'À Paris, il est ' + h24(paris) + '. On enlève ' + dur(-d) + ' : ' + h24(paris + d) + ' à ' + ville + '.', { op: 'avion', ville: ville, d: d, n: vol, a: t });
}
function vitesse(depart, v, min) {
  var non = {}, h = Math.floor(min / 60), m = min % 60, km = v * min / 60, part = { 15: 'un quart d’heure', 30: 'une demi-heure', 45: 'trois quarts d’heure' }[m];
  non[(h ? v * h + m : min) + ' km'] = 'Les minutes ne sont pas des kilomètres. En 1 h, le train fait ' + v + ' km. Et en ' + part + ' ?';
  non[(h ? v * (h + 1) : v) + ' km'] = 'Ce serait vrai pour ' + (h + 1) + ' h. Ici, il roule moins longtemps.';
  return choix(depart, 'Le train roule à ' + v + ' km/h pendant ' + dur(min) + '.', 'Quelle distance parcourt-il ?', km + ' km', non, (h ? 'En ' + h + ' h : ' + v * h + ' km. ' : '') + 'En ' + part + ' : ' + v * m / 60 + ' km.' + (h ? ' En tout, ' + km + ' km.' : ''), { op: 'vitesse', v: v, n: min });
}
function angle(depart, n) {
  var non = {}; non[n * 10 + '°'] = 'Entre deux chiffres, l’angle est plus grand que 10°. Il y a 12 chiffres sur le tour complet : calcule 360° ÷ 12.'; non[n * 5 + '°'] = n * 5 + ', ce sont des minutes. Un tour complet fait 360°, et il y a 12 chiffres sur le tour.';
  return choix(depart, 'Il est ' + n + ' heures pile. Les deux aiguilles forment un angle.', 'Combien mesure-t-il ?', n * 30 + '°', non, '360° ÷ 12 = 30° entre deux chiffres. ' + (n > 1 ? n + ' × 30° = ' + n * 30 + '°.' : ''), { op: 'angle', n: n });
}
var M9 = [
  [finit(470, 35, 'petitdej', 'Le petit-déjeuner commence à 7 h 50. Il dure 35 minutes.', 'Mets l’horloge à l’heure où il finit.'),
    finit(465, 40, 'petitdej', 'Le petit-déjeuner commence à 7 h 45. Il dure 40 minutes.', 'Mets l’horloge à l’heure où il finit.')],
  [ecart(520, 615, 'Les lutins déblaient la neige de 8 h 40 à 10 h 15.'), ecart(530, 625, 'La boulangerie des lutins ouvre de 8 h 50 à 10 h 25.'), ecart(525, 605, 'Le ménage de la gare dure de 8 h 45 à 10 h 05.')],
  [commence(730, 45, 600, 'midi', 'Le gâteau doit sortir du four à 12 h 10. Il cuit 45 minutes.', 'À quelle heure faut-il l’enfourner ?'),
    commence(735, 40, 600, 'midi', 'La tarte doit sortir du four à 12 h 15. Elle cuit 40 minutes.', 'À quelle heure faut-il l’enfourner ?')],
  [heure24(875, 720, 'luge', 'La course de luge démarre à 14 h 35.'), heure24(820, 720, 'luge', 'La course de luge démarre à 13 h 40.')],
  [enHeures(900, 105, 'Le film de Noël'), enHeures(900, 130, 'Le grand film de Noël'), enHeures(900, 110, 'Le spectacle')],
  [finit(945, 100, 'lanterne', 'Le spectacle commence à 15 h 45. Il dure 1 h 40.', 'Mets l’horloge à l’heure où il finit.'), finit(950, 95, 'lanterne', 'Le film commence à 15 h 50. Il dure 1 h 35.', 'Mets l’horloge à l’heure où il finit.')],
  [choix(1060, 'Combien de tours fait la grande aiguille en une journée entière ?', 'Une journée dure 24 heures.', '24 tours', { '12 tours': 'La grande aiguille fait un tour par heure. Combien d’heures dans une journée entière ?', '2 tours': '2 tours, c’est la petite aiguille. La grande est bien plus rapide : un tour par heure.' }, 'Un tour par heure, donc 24 tours. La petite aiguille n’en fait que 2.', { op: 'tours', n: 24 }),
    choix(1060, 'Combien de tours fait la petite aiguille en une journée entière ?', 'Une journée dure 24 heures.', '2 tours', { '1 tour': 'En un tour, la petite aiguille compte 12 heures seulement. Et la journée en a 24.', '24 tours': '24 tours, c’est la grande aiguille : un tour par heure. La petite met 12 heures.' }, 'Un tour en 12 heures, donc 2 tours. Voilà pourquoi 3 heures existe le jour et la nuit !', { op: 'tours', n: 2 }),
    choix(1060, 'Le train repart dans 3 minutes et 20 secondes.', 'Combien cela fait-il de secondes ?', '200 secondes', { '320 secondes': 'Une minute fait 60 secondes, pas 100. Calcule 3 × 60, puis ajoute 20.', '180 secondes': '3 × 60 = 180, c’est bien. Il reste à ajouter les 20 secondes.' }, '3 × 60 = 180, et 180 + 20 = 200.', { op: 'secondes', m: 3, s: 20 })],
  [commence(1215, 90, 1080, 'sapin', 'Le réveillon commence à 20 h 15. Les lutins ont besoin de 1 h 30 pour tout préparer.', 'À quelle heure doivent-ils s’y mettre ?'),
    commence(1220, 95, 1080, 'sapin', 'Le réveillon commence à 20 h 20. Les lutins ont besoin de 1 h 35 pour tout préparer.', 'À quelle heure doivent-ils s’y mettre ?')],
  [ecart(1185, 1265, 'Le repas du réveillon dure de 19 h 45 à 21 h 05.'), ecart(1180, 1265, 'Le repas du réveillon dure de 19 h 40 à 21 h 05.'), ecart(1190, 1265, 'Le repas du réveillon dure de 19 h 50 à 21 h 05.')],
  [commence(1440, 125, 1275, 'dodo', 'Défi ! Le Père Noël doit arriver à minuit. Sa route dure 2 h 05.', 'À quelle heure doit-il décoller ?'), commence(1440, 95, 1275, 'dodo', 'Défi ! Le Père Noël doit arriver à minuit. Sa route dure 1 h 35.', 'À quelle heure doit-il décoller ?')]
];
var M12 = [
  [virgule(480, '1,5', 90, 'Le contrôle du traîneau dure'), virgule(480, '2,25', 135, 'Le contrôle du traîneau dure'), virgule(480, '1,75', 105, 'Le contrôle du traîneau dure')],
  [finit(575, 165, 'midi', 'Le premier essai de vol part à 9 h 35. Il dure 2 h 45.', 'Mets l’horloge à l’heure du retour.'), finit(580, 155, 'midi', 'Le premier essai de vol part à 9 h 40. Il dure 2 h 35.', 'Mets l’horloge à l’heure du retour.')],
  [minuitA('Nouméa', 750), minuitA('Sydney', 750)],
  [angle(900, 3), angle(840, 2)],
  [minuitA('Tokyo', 900), minuitA('Séoul', 900), minuitA('Pékin', 900)],
  [vitesse(1050, 80, 90), vitesse(1050, 100, 75), vitesse(1050, 80, 45)],
  [minuitA('New Delhi', 1080), minuitA('Saint-Denis', 1110)],
  [lendemain('Tokyo', 1260), lendemain('Nouméa', 1260), lendemain('Pékin', 1260)],
  [commence(1440, 85, 1275, 'dodo', 'Le Père Noël est encore à Moscou. Il doit être au village à minuit, après 1 h 25 de vol.', 'Quelle heure est-il au village quand il décolle ?'), commence(1440, 110, 1275, 'dodo', 'Le Père Noël est encore à Moscou. Il doit être au village à minuit, après 1 h 50 de vol.', 'Quelle heure est-il au village quand il décolle ?')],
  [avion('New York', 480), avion('Montréal', 420), avion('Fort-de-France', 540)]
];
/* Le tirage d'une partie. La journée ne recule jamais : une heure n'est gardée que si elle vient après celle de la mission d'avant, et l'horloge
 * repart de là. Deux durées de suite ne sont jamais les mêmes, et deux parties de suite non plus. */
var derniere = '';
function tirer(plan, defis) {
  var liste, cle;
  do {
    var avant = 0, suite = false, dureeAvant = 0;
    liste = plan.map(function (choix) {
      var fort = (defis === undefined ? memo.fini[7] > 0 : defis) && choix.some(function (m) { return m.defi; });
      choix = choix.filter(function (m) { return !!m.defi === fort; });
      var bons = choix.filter(function (m) { return m.type !== 'heure' || (m.cible > avant && (!m.duree || (m.depart >= avant && m.duree !== dureeAvant))); }),
        m = bons[Math.floor(Math.random() * bons.length)];
      if (m.type === 'choix') { avant = m.fin || m.depart; suite = true; dureeAvant = 0; return m; }
      if (m.type !== 'heure') { suite = false; return m; }
      if (suite && m.depart < avant) { m = Object.create(m); m.depart = avant; }
      avant = m.cible; suite = true; dureeAvant = m.duree || 0;
      return m;
    });
    cle = liste.map(function (m) { return m.cartes || m.cible || m.titre + m.bon; }).join(' ');
  } while (cle === derniere);
  derniere = cle;
  return liste;
}

/* ───────────────────────── sons et voix ───────────────────────── */

var ctx = null, muet = memo.muet;
function audio() {
  if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } }
  if (ctx && ctx.state === 'suspended') ctx.resume();
}
function note(f, quand, dur, type, vol, vers) {
  if (muet || !ctx) return;
  var t = ctx.currentTime + (quand || 0), o = ctx.createOscillator(), g = ctx.createGain();
  o.type = type || 'sine'; o.frequency.setValueAtTime(f, t);
  if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + dur);
  g.gain.setValueAtTime(0.0001, t); g.gain.exponentialRampToValueAtTime(vol || .15, t + .012); g.gain.exponentialRampToValueAtTime(0.0001, t + dur);
  o.connect(g); g.connect(ctx.destination); o.start(t); o.stop(t + dur + .05);
}
function carillon(f, quand, dur, vol) { note(f, quand, dur, 'sine', vol); note(f * 2.01, quand, dur * .7, 'sine', vol * .45); note(f * 3.02, quand, dur * .4, 'sine', vol * .22); note(f * 4.2, quand, dur * .22, 'sine', vol * .1); }
var sons = {
  tic: function () { note(1500, 0, .03, 'triangle', .05); },
  pose: function () { note(660, 0, .09, 'sine', .1); },
  pop: function () { note(520, 0, .12, 'sine', .14, 1040); },
  ding: function () { carillon(1046.5, 0, 1.4, .16); carillon(1318.5, .16, 1.4, .14); carillon(1568, .32, 1.8, .14); },
  oups: function () { note(392, 0, .18, 'sine', .1); note(311, .16, .28, 'sine', .1); },
  sifflet: function () { [0, .42].forEach(function (q) { note(880, q, .32, 'square', .035); note(1108, q, .32, 'square', .03); }); },
  dong: function (q) { carillon(196, q, 2.8, .22); carillon(392, q, 1.6, .06); },
  vive: function (q) {
    var E = 659.3, G = 784, C = 523.3, D = 587.3, F = 698.5, air = [[E, 1], [E, 1], [E, 2], [E, 1], [E, 1], [E, 2], [E, 1], [G, 1], [C, 1.5], [D, .5], [E, 4],
      [F, 1], [F, 1], [F, 1.5], [F, .5], [F, 1], [E, 1], [E, 1], [E, .5], [E, .5], [G, 1], [G, 1], [F, 1], [D, 1], [C, 4]], x = q, b = .2;
    air.forEach(function (n) { carillon(n[0], x, Math.min(1.2, n[1] * b * 1.8), .09); x += n[1] * b; });
  }
};
var voix = null;
function choisirVoix() {
  if (!window.speechSynthesis) return;
  // une voix installée sur l'appareil d'abord : rien ne part vers un service de synthèse en ligne
  var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }), sur = v.filter(function (x) { return x.localService; });
  if (sur.length) v = sur;
  voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null;
}
var phrase = function (a, b) { return a + (/[.!?…]$/.test(a) ? ' ' : '. ') + b; };   // un titre sans point : la voix marque quand même la pause
function dire(txt) {
  if (muet || !window.speechSynthesis) return;
  try {
    speechSynthesis.cancel();
    var u = new SpeechSynthesisUtterance(String(txt).replace(/<small>/g, ', ').replace(/<[^>]+>/g, '').replace(/ − /g, ' moins ').replace(/ × /g, ' fois ').replace(/ ÷ /g, ' divisé par ').replace(/ = /g, ' égale ').replace(/ \+ /g, ' plus ').replace(/km\/h/g, 'kilomètres à l’heure').replace(/ km(?![a-z])/g, ' kilomètres').replace(/ min(?![a-z])/g, ' minutes').replace(/°/g, ' degrés').replace(/½/g, 'une demi').replace(/¼/g, 'un quart').replace(/ h 00/g, ' heures'));
    u.lang = 'fr-FR'; u.rate = .92; u.pitch = 1.08; if (voix) u.voice = voix;
    speechSynthesis.speak(u);
  } catch (e) { /* pas de voix : les images et le texte suffisent */ }
}

/* ───────────────────────── l'état du jeu ───────────────────────── */

var T = 610, decal = 0, pTraineau = null, sale = false;
var age = 4, missions = M4, idx = 0, essais = 0, rang = 0, phase = 'titre', occupe = false, minuteries = [];
// l'âge exact du joueur, quand il y en a un : son cran choisit la journée ; sans joueur, les deux journées habituelles
var JR = window.Joueurs;
function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
function cran() { return joueur() ? JR.difficulte() : 0; }
function journee(a) {
  var c = cran(); if (!c) return tirer(a === 4 ? M4 : M7);
  if (a === 4) return tirer(c < 4 ? M3 : c < 5 ? M4 : M5);
  return c < 7 ? tirer(M6) : c < 8.8 ? tirer(M7, c >= 7.8 || memo.fini[7] > 0) : tirer(c < 10.5 ? M9 : M12);
}
var pas = function () { return age === 4 ? 60 : 5; };

function dessiner() {
  sale = false;
  var m = mod(T, 720);
  el.aigH.setAttribute('transform', 'rotate(' + (m / 2).toFixed(2) + ')');
  el.aigM.setAttribute('transform', 'rotate(' + (mod(T, 60) * 6).toFixed(2) + ')');
  peindre(T + decal, pTraineau);
  if (phase !== 'titre') { var p = periode(T + decal), pe = $('#periode'); if (pe.dataset.p !== p) { pe.dataset.p = p; pe.innerHTML = p; } }
}
function salir() { if (!sale) { sale = true; requestAnimationFrame(dessiner); } }
function plusTard(f, ms) { var id = setTimeout(f, ms); minuteries.push(id); return id; }
function toutArreter() { minuteries.forEach(clearTimeout); minuteries = []; anim.n++; occupe = false; if (window.speechSynthesis) speechSynthesis.cancel(); }

/* fait glisser T (ou autre chose) dans le temps ; sans animation si l'on préfère le calme */
var anim = { n: 0 };
function glisser(de, vers, ms, pose, fin) {
  var n = ++anim.n, t0 = performance.now();
  if (CALME.matches || ms <= 0) { pose(vers); salir(); if (fin) fin(); return; }
  (function tour(now) {
    if (n !== anim.n) return;
    var k = borne((now - t0) / ms, 0, 1), e = k < .5 ? 2 * k * k : 1 - Math.pow(-2 * k + 2, 2) / 2;
    pose(lerp(de, vers, e)); salir();
    if (k < 1) requestAnimationFrame(tour); else if (fin) fin();
  })(t0);
}
function allerA(cible, fin, msMax) {
  var ecart = Math.abs(cible - T);
  if (ecart < .01) { if (fin) fin(); return; }
  occupe = true;
  glisser(T, cible, Math.min(msMax || 2200, 500 + ecart * 4), function (v) { T = v; }, function () { T = cible; occupe = false; salir(); if (fin) fin(); });
}

/* ───────────────────────── les aides visuelles ───────────────────────── */

function cacherAides() {
  ['brilleH', 'brilleM', 'aideMin', 'secteur', 'fantH', 'fantM'].forEach(function (k) { el[k].classList.remove('vu'); });
  el.btnCloche.classList.remove('pret');
  $('#aide').hidden = true;
}
function brillerHeure(n) { var q = polaire(128, n * 30); el.brilleH.setAttribute('cx', q[0]); el.brilleH.setAttribute('cy', q[1]); el.brilleH.classList.add('vu'); }
function brillerMinute(m) { var q = polaire(184, m * 6); el.brilleM.setAttribute('cx', q[0]); el.brilleM.setAttribute('cy', q[1]); el.aideMin.classList.add('vu'); el.brilleM.classList.add('vu'); }
function fantomes(cible, lesDeux) {
  el.fantH.setAttribute('transform', 'rotate(' + mod(cible, 720) / 2 + ')'); el.fantH.classList.add('vu');
  if (lesDeux) { el.fantM.setAttribute('transform', 'rotate(' + mod(cible, 60) * 6 + ')'); el.fantM.classList.add('vu'); }
}
function secteur(depart, min) {
  var a0 = mod(depart, 60) * 6, a1 = a0 + min * 6, p0 = polaire(150, a0), p1 = polaire(150, a1);
  el.secteur.setAttribute('d', 'M0 0 L' + p0[0].toFixed(1) + ' ' + p0[1].toFixed(1) + ' A150 150 0 ' + (min > 30 ? 1 : 0) + ' 1 ' + p1[0].toFixed(1) + ' ' + p1[1].toFixed(1) + 'Z');
  el.secteur.classList.add('vu');
}
/* une espace insécable avant « ! », « ? », « : » : la ponctuation ne part jamais seule à la ligne suivante */
var typo = function (t) { return t.replace(/ ([!?:;])/g, '\u00a0$1').replace(/(\d) (h|min|km)(?![a-zà-ÿ])/g, '$1\u00a0$2').replace(/ h (?=\d\d)/g, ' h\u00a0').replace(/\u00a0h (?=\d\d)/g, '\u00a0h\u00a0'); };
function aider(html) { var a = $('#aide'); a.innerHTML = typo(html); a.hidden = false; dire(html); }

/* ───────────────────────── déroulement ───────────────────────── */

function ecran(nom) {
  phase = nom === 'jeu' ? 'mission' : nom;
  document.body.dataset.ecran = nom;
  $('#accueil').hidden = nom !== 'titre'; $('#carte').hidden = nom !== 'jeu'; $('#final').hidden = true; $('#maison').hidden = nom === 'titre';
  cadrer();
}

function titre() {
  toutArreter(); cacherAides(); arreterFeu();
  ecran('titre'); document.body.dataset.type = '';
  $$('.age').forEach(function (b) {
    var n = memo.fini[b.dataset.age], md = b.querySelector('.medaille');
    md.hidden = !n; md.textContent = n > 1 ? '★ ' + n : '★';
    md.setAttribute('aria-label', n ? 'Journée terminée ' + n + ' fois' : '');
  });
  el.cadeaux.classList.remove('fete'); pTraineau = null;
  T = 610; decal = CALME.matches ? 440 : 400;   // l'horloge est arrêtée sur 10 h 10, la journée passe sans elle
  var dernier = performance.now(), n = anim.n;
  if (!CALME.matches) (function tour(now) {
    if (n !== anim.n || phase !== 'titre') return;
    if (now - dernier >= 30) { decal += (now - dernier) * .03; dernier = now; salir(); }   // 30 images par seconde suffisent à cette journée qui passe
    requestAnimationFrame(tour);
  })(dernier);
  salir();
}

function commencer(a) {
  toutArreter(); audio(); choisirVoix();
  age = a; missions = journee(a); idx = 0; guirlande(missions.length);
  T = mod(T + decal, 1440); decal = 0;
  ecran('jeu');
  mission();
}

function mission() {
  var m = missions[idx], carte = $('#carte');
  essais = 0; rang = 0; cacherAides();
  phase = 'mission';
  document.body.dataset.type = m.type;
  carte.className = m.type === 'choix' ? 'ordre qcm' : m.type;
  carte.style.animation = 'none'; void carte.offsetWidth; carte.style.animation = '';
  $('#num').textContent = 'Mission ' + (idx + 1) + ' / ' + missions.length;
  $('#titre').innerHTML = typo(m.titre); $('#consigne').innerHTML = typo(m.consigne);
  var im = $('#images');
  if (m.type === 'ordre') {
    var ordreMel = m.cartes.slice();
    do { ordreMel.sort(function () { return Math.random() - .5; }); } while (ordreMel[0] === m.cartes[0]);
    im.innerHTML = ordreMel.map(function (k) { return '<button type="button" class="tuile" data-k="' + k + '" aria-label="' + MOMENTS[k].nom + '">' + icone(k) + '</button>'; }).join('');
  } else if (m.type === 'choix') {
    var rep = [m.bon].concat(Object.keys(m.non)).map(function (k) { return [Math.random(), k]; }).sort(function (a, b) { return a[0] - b[0]; });
    im.innerHTML = rep.map(function (r) { return '<button type="button" class="tuile"' + (m.petit ? ' aria-label="' + (MOMENTS[r[1]] || { nom: 'La luge' }).nom + '">' + icone(r[1]) : '><span class="badge long' + (r[1].indexOf('<') < 0 && r[1].length > 9 ? ' mot' : '') + '">' + r[1] + '</span>') + '</button>'; }).join('');
    $$('.tuile').forEach(function (b, i) { b.dataset.k = rep[i][1]; });
  } else {
    im.innerHTML = icone(m.ic) + (m.grand ? '' : '<div class="badge' + (m.long ? ' long' : '') + '">' + m.badge + '</div>');
    el.zone.setAttribute('aria-valuetext', enMots(T));
  }
  dire(phrase(m.titre, m.consigne));
  if (age === 4 && m.type === 'heure' && !m.guide) {     // l'enfant ne trouve pas : au bout d'un moment, le bon chiffre se met à briller
    var ici = idx;
    plusTard(function () { if (idx === ici && phase === 'mission' && essais === 0 && mod(T - m.cible, 720) !== 0) brillerHeure(mod(m.cible / 60, 12) || 12); }, 14000);
  }
  if (m.depart != null) allerA(m.depart, function () { if (m.guide) brillerHeure(mod(m.cible / 60, 12) || 12); }, m.type !== 'heure' ? 1200 : 2200);
}

function repondre(b, m) {
  $('#aide').hidden = true;
  if (b.dataset.k === m.bon) {
    $$('.tuile').forEach(function (x) { x.disabled = true; x.classList.remove('indice', 'faux'); }); b.classList.add('ok'); sons.pop(); phase = 'attente';
    if (m.fin != null) allerA(m.fin, reussir, 1600); else reussir();
    return;
  }
  essais++; sons.oups(); b.disabled = true; void b.offsetWidth; b.classList.add('faux', 'non');
  if (m.petit) $$('.tuile').forEach(function (x) { if (x.dataset.k === m.bon) x.classList.add('indice'); });
  aider((m.petit ? '' : 'Pas tout à fait. ') + m.non[b.dataset.k]);
}

function choisirCarte(b) {
  var m = missions[idx];
  if (phase === 'mission' && m.type === 'choix' && !b.disabled) return repondre(b, m);
  if (phase !== 'mission' || m.type !== 'ordre' || b.disabled) return;   // même pendant que l'horloge tourne : elle repart aussitôt vers le nouveau moment
  var k = b.dataset.k;
  $$('.tuile').forEach(function (x) { x.classList.remove('indice', 'faux'); });
  if (k === m.cartes[rang]) {
    b.disabled = true; b.style.order = rang; b.dataset.rang = rang + 1; b.classList.add('ok');
    rang++; sons.pop(); $('#aide').hidden = true;
    dire(MOMENTS[k].nom);
    allerA(MOMENTS[k].t, function () { if (rang === m.cartes.length) reussir(); }, 1800);
  } else {
    essais++; sons.oups();
    void b.offsetWidth; b.classList.add('faux');
    var bon = $('.tuile[data-k="' + m.cartes[rang] + '"]'); bon.classList.add('indice');
    aider(rang === 0 ? 'Pas encore ! Regarde l’image qui brille : c’est par là que la journée commence.' : 'Pas encore ! Regarde l’image qui brille : elle vient juste avant.');
  }
}

function verifier() {
  var m = missions[idx];
  if (phase !== 'mission' || m.type !== 'heure' || occupe) return;
  audio();
  T = Math.round(T / pas()) * pas(); salir();
  if (mod(T - m.cible, 720) === 0) return reussir();
  essais++; sons.oups();
  el.cadreHorloge.classList.remove('non'); void el.cadreHorloge.getBoundingClientRect(); el.cadreHorloge.classList.add('non');
  cacherAides();
  var n = mod(Math.floor(m.cible / 60), 12) || 12, cm = mod(m.cible, 60);
  if (age === 4) {
    if (essais === 1 && !m.guide) { brillerHeure(n); aider('Presque ! Cherche le ' + n + ' qui brille, et pose la ' + VERTE + ' dessus.'); }
    else { brillerHeure(n); fantomes(m.cible, false); aider('Regarde l’aiguille dorée : tourne la ' + VERTE + ' jusqu’à elle, sur le ' + n + '.'); }
    return;
  }
  if (essais >= 2) {
    fantomes(m.cible, true); el.aideMin.classList.add('vu');
    aider(m.grand ? 'Pose tes aiguilles sur les aiguilles dorées, puis relis l’énoncé : il faut trouver ' + h24(m.cible) + '.' : 'Ton horloge montre ' + enChiffres(T) + '. Pose tes aiguilles sur les aiguilles dorées : ' + enMots(m.cible) + '.');
  } else if (m.grand) {
    aider(m.astuce);
  } else if (mod(T, 60) !== cm) {
    brillerMinute(cm);
    if (m.duree) secteur(m.depart, m.duree);
    aider(m.astuce);
  } else {
    brillerHeure(n);
    aider('Les minutes sont justes ! Regarde maintenant la ' + VERTE + ' : elle doit être ' + (cm === 0 ? 'sur le ' + n : 'entre le ' + n + ' et le ' + (n % 12 + 1)) + '.');
  }
}

var BRAVOS = ['Bravo !', 'Super !', 'Magnifique !', 'Parfait !', 'Quel as de l’horloge !'];
function reussir() {
  var m = missions[idx];
  phase = 'succes'; cacherAides();
  if (joueur()) JR.resultat(m.type === 'ordre' ? essais < 2 : !essais);
  sons.ding(); if (m.evt === 'train') plusTard(sons.sifflet, 700);
  el.clocheHaut.classList.remove('sonne'); void el.clocheHaut.getBoundingClientRect(); el.clocheHaut.classList.add('sonne');
  eclats();
  if (m.type === 'heure' && mod(T - m.cible, 1440) !== 0) {   // bonne lecture, mais l'autre moitié de la journée : le village rejoint la bonne
    decal = T - m.cible; T = m.cible;
    glisser(decal, 0, 900, function (v) { decal = v; });
  }
  var b = $$('#guirlande i')[idx];
  if (b) { b.classList.add('on', 'pop'); plusTard(sons.pop, 350); }
  var bravo = BRAVOS[(idx + age) % BRAVOS.length];
  $('#carte').classList.add('bravo');
  $('#titre').textContent = typo(bravo); $('#consigne').textContent = typo(m.bravo);
  dire(bravo + ' ' + m.bravo);
  plusTard(function () { idx++; if (idx < missions.length) mission(); else finale(); }, 3600);
}

function finale() {
  ecran('fin'); document.body.dataset.type = '';
  memo.fini[age]++; noter();
  var adresse = paquet(), lien = $('#paquet');
  lien.hidden = !adresse; if (adresse) lien.href = adresse;
  $('#final .sur').textContent = NOEL ? 'Minuit sonne !' : 'L’horloge est réparée';
  if (missions.length !== 10) $('#final .histoire').textContent = 'Tu as rallumé les ' + missions.length + ' lumières : l’horloge du village est réparée, et le Père Noël est passé juste à l’heure.';
  else if (missions[0].calc) $('#final .histoire').textContent = missions[2].calc.op === 'minuit' ? 'Durées, vitesses, fuseaux horaires : grâce à tes calculs, le Père Noël a fait le tour du monde juste à l’heure.' : 'Heures de 0 à 24, durées, minutes à retrancher : grâce à tes calculs, le Père Noël est passé juste à l’heure.';
  $('#final h2').textContent = NOEL ? 'Joyeux Noël\u00a0!' : 'Minuit pile\u00a0!';
  var feter = function () {
    T = 1440; salir();
    [0, 1.1, 2.2, 3.3].forEach(function (q) { sons.dong(q); });
    sons.vive(4.6);
    el.cadeaux.classList.add('fete');
    $('#final').hidden = false; cadrer();
    dire('Minuit ! ' + (NOEL ? 'Joyeux Noël ! ' : '') + 'L’horloge du village est réparée, et le Père Noël est passé juste à l’heure. Bravo !' + (adresse ? ' Tu as gagné un paquet de cartes !' : ''));
    lancerFeu();
    if (CALME.matches) { pTraineau = .5; salir(); return; }
    var n = anim.n, t0 = performance.now();
    (function vol(now) {
      if (n !== anim.n || phase !== 'fin') return;
      pTraineau = mod((now - t0) / 9000 + .12, 1.25); salir(); requestAnimationFrame(vol);
    })(t0);
  };
  if (mod(T, 1440) === 0) { T = 1440; feter(); }
  else { occupe = true; glisser(T, 1440, 3200, function (v) { T = v; }, function () { occupe = false; feter(); }); }
}

/* ───────────────────────── les aiguilles au doigt ───────────────────────── */

function angleDe(ev, repere) {
  var p = new DOMPoint(ev.clientX, ev.clientY).matrixTransform(repere);
  return { a: mod(Math.atan2(p.x, -p.y) * 180 / Math.PI, 360), r: Math.hypot(p.x, p.y) };
}
var ecartAngle = function (a, b) { return mod(a - b + 180, 360) - 180; };
var prise = null, dernierTic = 0;

function jouable() { return phase === 'mission' && !occupe && missions[idx].type === 'heure'; }
function poser() {
  var v = Math.round(T / pas()) * pas();
  T = borne(v, 0, 1440); salir();
  el.zone.setAttribute('aria-valuetext', enMots(T));
  if (age === 4) el.btnCloche.classList.toggle('pret', mod(T - missions[idx].cible, 720) === 0);
}
function tourner(dt) {
  var avant = T;
  T = mod(T + dt, 1440);
  if (Math.floor(avant / 5) !== Math.floor(T / 5) && performance.now() - dernierTic > 45) { dernierTic = performance.now(); sons.tic(); }
  salir();
}

function brancher() {
  var z = el.zone;
  z.addEventListener('pointerdown', function (ev) {
    if (!jouable()) return;
    ev.preventDefault(); audio(); anim.n++;
    var repere = el.horloge.getScreenCTM().inverse(), p = angleDe(ev, repere), aig = 'h';   // le repère de l'horloge, lu une fois par geste
    if (age !== 4) {
      var dh = Math.abs(ecartAngle(p.a, mod(T, 720) / 2)), dmn = Math.abs(ecartAngle(p.a, mod(T, 60) * 6));
      aig = (dh < dmn && dh < 35 && p.r < 118) ? 'h' : 'm';
    }
    prise = { id: ev.pointerId, a: p.a, aig: aig, bouge: 0, x: ev.clientX, y: ev.clientY, repere: repere };
    try { z.setPointerCapture(ev.pointerId); } catch (e) { /* rien */ }
    el.btnCloche.classList.remove('pret');
  });
  z.addEventListener('pointermove', function (ev) {
    if (!prise || ev.pointerId !== prise.id) return;
    var p = angleDe(ev, prise.repere);
    if (p.r < 14) return;                       // trop près du centre : l'angle ne veut plus rien dire
    var d = ecartAngle(p.a, prise.a);
    prise.a = p.a; prise.bouge += Math.hypot(ev.clientX - prise.x, ev.clientY - prise.y); prise.x = ev.clientX; prise.y = ev.clientY;
    tourner(prise.aig === 'm' ? d / 6 : d * 2);
  });
  var lacher = function (ev) {
    if (!prise || ev.pointerId !== prise.id) return;
    var pr = prise; prise = null;
    if (pr.bouge < 6 && ev.type === 'pointerup') {   // un simple toucher : l'aiguille va jusqu'au doigt
      var p = angleDe(ev, pr.repere), cible;
      if (pr.aig === 'h') {
        var mn = age === 4 ? 0 : mod(Math.round(T / 5) * 5, 60), hh = Math.round((p.a * 2 - mn) / 60) * 60 + mn, base = Math.floor(T / 720) * 720;
        cible = [base + mod(hh, 720), base + mod(hh, 720) - 720, base + mod(hh, 720) + 720].sort(function (x, y) { return Math.abs(x - T) - Math.abs(y - T); })[0];
      } else {
        var m5 = mod(Math.round(p.a / 30) * 5, 60);
        cible = T + (30 - mod(mod(T, 60) - m5 + 30, 60));   // le plus court chemin ; une demi-heure d'écart : en avant, comme une horloge
      }
      occupe = true; sons.pose();            // le 12 se franchit comme sur une vraie horloge : minuit n'arrête pas l'aiguille
      glisser(T, cible, 450, function (v) { T = v; }, function () { occupe = false; T = mod(cible, 1440); poser(); });
      return;
    }
    sons.pose(); poser();
  };
  z.addEventListener('pointerup', lacher); z.addEventListener('pointercancel', lacher);
  z.addEventListener('keydown', function (ev) {
    if (!jouable()) return;
    var s = { ArrowRight: 1, ArrowUp: 1, ArrowLeft: -1, ArrowDown: -1 }[ev.key];
    if (s) { ev.preventDefault(); audio(); T = mod(Math.round(T / pas()) * pas() + s * pas(), 1440); sons.tic(); poser(); }
    if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); verifier(); }
  });
  var bouton = function (g, f) {
    g.addEventListener('click', f);
    g.addEventListener('keydown', function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); f(); } });
  };
  var cran = function (s) {
    return function () {
      if (!jouable()) return;
      audio(); sons.tic();
      var cible = Math.round(T / pas()) * pas() + s * pas();
      occupe = true;
      glisser(T, cible, age === 4 ? 420 : 160, function (v) { T = v; }, function () { occupe = false; T = mod(cible, 1440); poser(); });
    };
  };
  bouton(el.btnPlus, cran(1)); bouton(el.btnMoins, cran(-1)); bouton(el.btnCloche, verifier);

  $('#images').addEventListener('click', function (ev) { var b = ev.target.closest('.tuile'); if (b) { audio(); choisirCarte(b); } });
  $$('.age').forEach(function (b) { b.addEventListener('click', function () { commencer(+b.dataset.age); }); });
  $('#redire').addEventListener('click', function () {
    audio(); var a = $('#aide');
    dire(a.hidden ? phrase($('#titre').textContent, $('#consigne').textContent) : a.textContent);
  });
  $('#rejouer').addEventListener('click', function () { arreterFeu(); el.cadeaux.classList.remove('fete'); pTraineau = null; commencer(age); });
  $('#changer').addEventListener('click', titre);
  $('#maison').addEventListener('click', titre);
  $('#son').addEventListener('click', function () {
    muet = !muet; memo.muet = muet; noter(); this.setAttribute('aria-pressed', muet); this.setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son');
    if (muet && window.speechSynthesis) speechSynthesis.cancel(); else audio();
  });
  window.addEventListener('resize', cadrer);
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(cadrer);
  if (window.speechSynthesis) { choisirVoix(); speechSynthesis.addEventListener && speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });
}

/* ───────────────────────── décor autour ───────────────────────── */

/* Le cadre montre toujours l'horloge en grand : sur un écran étroit, on garde la droite du village.
 * Écran debout : le village entier reste en bas, et l'horloge, agrandie, monte dans le ciel entre la carte et les toits (sa tour n'y tiendrait pas).
 * Les flèches et la cloche la suivent, et la barre du bas se range à côté de la cloche pour ne rien cacher du village. */
function cadrer() {
  var W = window.innerWidth, H = window.innerHeight, w = 700 * W / H, sc = $('#scene'), ciel = false;
  if (W <= H) {
    var large = Math.max(840, 1528 * W / H), s = W / large, village = 382 * s, voile = $('.voile:not([hidden])'), carte = W < 600 ? 290 : 316,
      place = function (haut) { return Math.min((W - 8) / 408, (H - haut - village - 6) / 521); }, ks = place(carte);
    ciel = 408 * ks >= 240;                      // trop peu de hauteur pour une horloge maniable : on garde l'ancien cadre
  }
  document.body.dataset.pose = ciel ? 'ciel' : '';
  montre(el.tour, !ciel);
  if (ciel) {
    var rang = 100 * ks;
    if (voile) {                                 // sous le panneau d'accueil ou de fin, l'horloge se fait plus petite
      var bas = voile.offsetTop + voile.offsetHeight + 8;
      ks = Math.min(ks, place(bas)); rang = 100 * ks;
      if (rang < 52) { rang = 52; ks = Math.max(.1, (H - bas - village - 58) / 421); }
    }
    var k = ks / s, pose = 'translate(372 ' + (318 - (rang + 6 + 217 * ks) / s).toFixed(1) + ') scale(' + k.toFixed(3) + ')';
    sc.setAttribute('viewBox', (372 - large / 2).toFixed(0) + ' 0 ' + large.toFixed(0) + ' 700');
    el.horloge.setAttribute('transform', pose); el.boutons.setAttribute('transform', pose + ' translate(-905 -310)');
    $('#barre').style.bottom = (village + 6 + (rang - 44) / 2).toFixed(0) + 'px';
    return;
  }
  // petit téléphone debout : une horloge un peu plus petite, posée au même endroit, dont la carte ne cache plus le haut
  el.horloge.setAttribute('transform', W < 600 && W < H ? 'translate(905 344) scale(.84)' : 'translate(905 310)'); el.boutons.removeAttribute('transform'); $('#barre').style.bottom = '';
  if (w >= 1200) sc.setAttribute('viewBox', '0 0 1200 700');
  else { w = Math.min(1199, Math.max(430, window.innerWidth / 1.1, w)); sc.setAttribute('viewBox', Math.max(0, 1120 - w).toFixed(0) + ' 0 ' + w.toFixed(0) + ' 700'); }
}

var guirlande;                                   // une ampoule par mission
function decor() {
  var n = $('#neige'), s = '', i;
  for (i = 0; i < 44; i++) {
    var taille = 3 + Math.random() * 5;
    s += '<i style="left:' + (Math.random() * 100).toFixed(1) + '%;width:' + taille.toFixed(1) + 'px;height:' + taille.toFixed(1) + 'px;opacity:' + (.45 + Math.random() * .5).toFixed(2) +
      ';--dx:' + Math.round(-40 + Math.random() * 80) + 'px;animation-duration:' + (7 + Math.random() * 9).toFixed(1) + 's;animation-delay:-' + (Math.random() * 16).toFixed(1) + 's' +
      (CALME.matches ? ';top:' + (Math.random() * 96).toFixed(1) + '%' : '') + '"></i>';
  }
  n.innerHTML = s;
  var c = ['#ff5a4d', '#ffd24a', '#5fd38a', '#4fb4ff'], g = '<svg class="fil" viewBox="0 0 100 40" preserveAspectRatio="none"><path d="M0 2 Q5 12 10 6 T20 8 T30 6 T40 8 T50 6 T60 8 T70 6 T80 8 T90 6 T100 3" fill="none" stroke="#2a3058" stroke-width="2" vector-effect="non-scaling-stroke"/></svg>';
  guirlande = function (n) {
    for (var k = 0, l = ''; k < n; k++) l += '<i style="left:' + (k + .5) * 100 / n + '%;--c:' + c[k % 4] + '"></i>';
    $('#guirlande').innerHTML = g + l;
  };
  guirlande(10);
  $('[data-lutin="petit"]').innerHTML = '<svg viewBox="-26 -78 52 84">' + lutin(0, 0, .72) + '</svg>';
  $('[data-lutin="grand"]').innerHTML = '<svg viewBox="-26 -78 52 84">' + lutin(0, 0, 1, { habit: '#4f7fd0' }) + '</svg>';
}

function eclats() {
  if (CALME.matches) return;
  var r = el.zone.getBoundingClientRect(), cx = r.left + r.width / 2, cy = r.top + r.height / 2, boite = $('#eclats'), s = '';
  for (var i = 0; i < 16; i++) {
    var a = i / 16 * Math.PI * 2, d = r.width * (.5 + Math.random() * .35);
    s += '<b style="left:' + cx + 'px;top:' + cy + 'px;--dx:' + Math.round(Math.cos(a) * d) + 'px;--dy:' + Math.round(Math.sin(a) * d) + 'px;color:' + ['#f6c85f', '#ffffff', '#ff8a7a', '#8fe3b4'][i % 4] + '">★</b>';
  }
  boite.innerHTML = s;
  setTimeout(function () { boite.innerHTML = ''; }, 1100);
}

var feu = { actif: false, p: [], n: 0 };
function lancerFeu() {
  if (CALME.matches) return;
  var cv = $('#feu'), c = cv.getContext('2d'), dpr = Math.min(2, window.devicePixelRatio || 1), n = ++feu.n, t0 = performance.now(), prochain = 0, dernier = t0;
  var taille = function () { cv.width = innerWidth * dpr; cv.height = innerHeight * dpr; };
  taille(); feu.actif = true; feu.p = [];
  var couleurs = ['#f6c85f', '#ff6b5e', '#7be07b', '#ffffff', '#7fc4ff', '#ff9ad5'];
  (function tour(now) {
    if (n !== feu.n) return;
    if (cv.width !== Math.round(innerWidth * dpr)) taille();
    var dt = Math.min(.05, (now - dernier) / 1000), age = now - t0, i; dernier = now;
    if (now > prochain && age < 26000) {
      prochain = now + (age < 9000 ? 520 : 1500) + Math.random() * 400;
      var x = (.08 + Math.random() * .84) * cv.width, y = (.1 + Math.random() * .38) * cv.height, col = couleurs[Math.floor(Math.random() * couleurs.length)], nb = 46;
      for (i = 0; i < nb; i++) { var a = i / nb * Math.PI * 2, v = (70 + Math.random() * 190) * dpr; feu.p.push({ x: x, y: y, vx: Math.cos(a) * v, vy: Math.sin(a) * v, vie: 1, c: i % 5 ? col : '#ffffff' }); }
    }
    c.clearRect(0, 0, cv.width, cv.height);
    for (i = feu.p.length - 1; i >= 0; i--) {
      var q = feu.p[i];
      q.vie -= dt * .75; if (q.vie <= 0) { feu.p.splice(i, 1); continue; }
      q.vx *= .985; q.vy = q.vy * .985 + 60 * dpr * dt; q.x += q.vx * dt; q.y += q.vy * dt;
      c.globalAlpha = Math.min(1, q.vie * 1.6); c.fillStyle = q.c;
      c.beginPath(); c.arc(q.x, q.y, (1.6 + q.vie * 3.4) * dpr, 0, 6.3); c.fill();
      c.globalAlpha *= .22; c.beginPath(); c.arc(q.x, q.y, (5 + q.vie * 9) * dpr, 0, 6.3); c.fill();
    }
    c.globalAlpha = 1;
    if (age < 26000 || feu.p.length) requestAnimationFrame(tour);
  })(t0);
}
function arreterFeu() { feu.n++; feu.p = []; var cv = $('#feu'); cv.getContext('2d').clearRect(0, 0, cv.width, cv.height); }

/* ───────────────────────── départ ───────────────────────── */

construire(); preparer(); decor(); cadrer(); brancher();
if (muet) { $('#son').setAttribute('aria-pressed', 'true'); $('#son').setAttribute('aria-label', 'Remettre le son'); }
if (!NOEL) $('#accueil .sur').textContent = 'Il était une fois, un 24 décembre…';
if (cran() >= 8.8) $('.age[data-age="7"] .quoi').textContent = 'Durées, heures sur 24 et fuseaux horaires';
titre();
})();
