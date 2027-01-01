/* Le petit train des nombres.
   Le pays est un long ruban dessiné une fois en SVG ; le train reste au milieu et c'est le pays qui défile (deux plans, parallaxe).
   Les questions viennent de calculs.js (fabriqué et vérifié par outils/generer-calculs.js). Rien n'est envoyé nulle part :
   seuls le choix du son (« train-muet ») et la gare atteinte (« train-voyage ») sont gardés dans le navigateur, et le paquet
   de cartes passe par ../cartes/paquet.js s'il est là. Les essais rejouables sont dans outils/jouer.js. */
(function () {
'use strict';

var DONNEES = window.TRAIN_CALCULS, PLUS = window.TRAIN_PLUS, JR = window.Joueurs;
// Six étapes (★ 1 2 3 4 5), un voyage de dix gares chacune : ★ sans lecture, puis une par année d'école (TRAIN_VOYAGES : les rangs dans SUITES['7']).
// Le niveau du joueur choisit la première étape ; toutes restent ouvertes dans le plan du voyage. Dans ★, le départ glisse aussi avec le niveau.
function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
var SUITES = { '4': PLUS.petits.concat(DONNEES['4'], PLUS.moyens), '7': DONNEES['7'].concat(PLUS.grands, PLUS.ecole) }, VOYAGES = window.TRAIN_VOYAGES, BASE = { '4': PLUS.petits.length, '7': 0 };
var DES = [3.2, 3.4, 3.6, 4, 4.2, 4.4, 4.6, 4.8, 5, 5.2];      // l'âge où les gares d'origine de ★ deviennent naturelles
function debutPetits() {        // la première des dix gares de ★, dans la suite « petits, 4 ans »
  if (!joueur()) return BASE['4'];
  return Math.min(BASE['4'], JR.avance(SUITES['4'].map(function (e, i) { return e.des || DES[i - BASE['4']]; }).slice(0, BASE['4'] + 1)));
}
function voyage(m) { var d = m ? 0 : debutPetits(); return { m: m, age: m ? '7' : '4', rangs: m ? VOYAGES[m] : suite(d, d + 9) }; }
function finie(m) { return !!PLAN && reste(voyage(m)) < 0 && trouvees(voyage(m)).length > 9; }
function marche0(age) {         // l'étape proposée : d'après le niveau, puis la suivante quand elle est finie
  var c = joueur() ? JR.difficulte() : age === '4' ? 4 : 6, k;
  if (age === '4' && (c < 5 || c < 6 && !finie(0)) && (joueur() || !finie(0))) return 0;
  k = c >= 10.5 ? 5 : c >= 9 ? 4 : c >= 8 ? 3 : c >= 7 ? 2 : 1; while (k < 5 && finie(k)) k++; return k;
}
function etapeEnCours() { return SUITES[J.age][J.v.rangs[J.etape]]; }
var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
var $ = function (id) { return document.getElementById(id); };
var corps = document.body, decor = $('decor'), rame = $('rame'), pieces = $('pieces'), carte = $('carte');
var W = 1200, H = 700, S = 1, RAIL = 480, QUAI = 190, DS = 1, D = 2800, cam = 0, SOUS_CARTE = 215;
var ENCRE = '#23304a', COULEURS = ['#e2533b', '#f08a3c', '#eaa416', '#7fb842', '#3fa37a', '#2f9aa8', '#3f79c4', '#6b62c9', '#b05cc0', '#e0608f'];

function borne(x, a, b) { return Math.max(a, Math.min(b, x)); }
function suite(a, b) { var t = []; for (var i = a; i <= b; i++) t.push(i); return t; }
function melange(t) { t = t.slice(); for (var i = t.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
function copie(o) { return JSON.parse(JSON.stringify(o)); }
function elt(html) { var d = document.createElement('div'); d.innerHTML = html; return d.firstElementChild; }

/* ───────────────────────── les dessins ───────────────────────── */

function tete(k, cx, cy, r) {        // six amis : ours, lapin, chat, grenouille, poussin, renard
  var c = ['#b9794a', '#f1ede6', '#f29a3e', '#7cc35a', '#ffd84d', '#e8693a'][k % 6], h = '', o = function (dx, dy, rr, f) { return '<circle cx="' + (cx + dx * r) + '" cy="' + (cy + dy * r) + '" r="' + rr * r + '" fill="' + f + '"/>'; };
  var tri = function (s, f) { return '<path d="M' + (cx + s * .95 * r) + ' ' + (cy - .25 * r) + 'L' + (cx + s * .78 * r) + ' ' + (cy - 1.25 * r) + 'L' + (cx + s * .2 * r) + ' ' + (cy - .8 * r) + 'Z" fill="' + f + '"/>'; };
  k = k % 6;
  if (k === 0) h += o(-.72, -.72, .36, c) + o(.72, -.72, .36, c) + o(-.72, -.72, .18, '#8a5632') + o(.72, -.72, .18, '#8a5632');
  if (k === 1) h += '<ellipse cx="' + (cx - .42 * r) + '" cy="' + (cy - 1.2 * r) + '" rx="' + .24 * r + '" ry="' + .68 * r + '" fill="' + c + '"/><ellipse cx="' + (cx + .42 * r) + '" cy="' + (cy - 1.2 * r) + '" rx="' + .24 * r + '" ry="' + .68 * r + '" fill="' + c + '"/><ellipse cx="' + (cx - .42 * r) + '" cy="' + (cy - 1.2 * r) + '" rx="' + .1 * r + '" ry="' + .45 * r + '" fill="#f4b6c2"/><ellipse cx="' + (cx + .42 * r) + '" cy="' + (cy - 1.2 * r) + '" rx="' + .1 * r + '" ry="' + .45 * r + '" fill="#f4b6c2"/>';
  if (k === 2) h += tri(-1, c) + tri(1, c);
  if (k === 5) h += tri(-1, '#5b3a2e') + tri(1, '#5b3a2e');
  if (k === 3) h += o(-.5, -.82, .36, c) + o(.5, -.82, .36, c);
  h += o(0, 0, 1, c);
  if (k === 4) h += '<path d="M' + cx + ' ' + (cy - r) + 'q' + .1 * r + ' ' + -.5 * r + ' ' + .45 * r + ' ' + -.4 * r + '" stroke="#f0a82a" stroke-width="' + .16 * r + '" fill="none" stroke-linecap="round"/>';
  if (k === 5) h += '<path d="M' + (cx - r * .95) + ' ' + (cy + .2 * r) + 'Q' + cx + ' ' + (cy - .1 * r) + ' ' + (cx + r * .95) + ' ' + (cy + .2 * r) + 'Q' + (cx + .5 * r) + ' ' + (cy + r) + ' ' + cx + ' ' + (cy + r) + 'Q' + (cx - .5 * r) + ' ' + (cy + r) + ' ' + (cx - r * .95) + ' ' + (cy + .2 * r) + '" fill="#fff6e3"/>';
  if (k === 0 || k === 2) h += '<ellipse cx="' + cx + '" cy="' + (cy + .38 * r) + '" rx="' + .46 * r + '" ry="' + .36 * r + '" fill="#fff0d8"/>';
  if (k === 3) h += o(-.5, -.82, .22, '#fff') + o(.5, -.82, .22, '#fff') + o(-.5, -.82, .11, ENCRE) + o(.5, -.82, .11, ENCRE);
  else h += o(-.38, -.12, .12, ENCRE) + o(.38, -.12, .12, ENCRE);
  if (k === 4) h += '<path d="M' + (cx - .22 * r) + ' ' + (cy + .12 * r) + 'h' + .44 * r + 'l' + -.22 * r + ' ' + .34 * r + 'z" fill="#f08a3c"/>';
  else if (k === 3) h += '<path d="M' + (cx - .45 * r) + ' ' + (cy + .25 * r) + 'q' + .45 * r + ' ' + .4 * r + ' ' + .9 * r + ' 0" stroke="' + ENCRE + '" stroke-width="' + .1 * r + '" fill="none" stroke-linecap="round"/>';
  else h += o(0, .22, .12, k === 1 ? '#e58aa0' : ENCRE) + '<path d="M' + (cx - .2 * r) + ' ' + (cy + .45 * r) + 'q' + .2 * r + ' ' + .18 * r + ' ' + .4 * r + ' 0" stroke="' + ENCRE + '" stroke-width="' + .08 * r + '" fill="none" stroke-linecap="round"/>';
  return '<g class="tete">' + h + o(-.62, .3, .16, 'rgba(240,120,120,.45)') + o(.62, .3, .16, 'rgba(240,120,120,.45)') + '</g>';
}
function ami(k, x, y) {              // un ami debout, pieds en (x, y)
  var c = ['#e2533b', '#3f79c4', '#3fa37a', '#f5b93a', '#b05cc0', '#2f9aa8'][k % 6];
  return '<g class="ami"><rect x="' + (x - 13) + '" y="' + (y - 30) + '" width="26" height="30" rx="11" fill="' + c + '"/>' + tete(k, x, y - 42, 17) + '</g>';
}
function roue(cx, cy, r) {
  return '<g class="roue"><circle cx="' + cx + '" cy="' + cy + '" r="' + r + '" fill="#2b3350"/><circle cx="' + cx + '" cy="' + cy + '" r="' + r * .66 + '" fill="#f3e3c2"/>' +
    '<path d="M' + (cx - r * .66) + ' ' + cy + 'h' + r * 1.32 + 'M' + cx + ' ' + (cy - r * .66) + 'v' + r * 1.32 + '" stroke="#2b3350" stroke-width="' + r * .2 + '"/><circle cx="' + cx + '" cy="' + cy + '" r="' + r * .26 + '" fill="#e2533b"/></g>';
}
function svg(w, h, dedans) { return '<svg width="' + w + '" height="' + h + '" viewBox="0 0 ' + w + ' ' + h + '">' + dedans + '</svg>'; }

function dessinLoco() {
  return '<path d="M2 110 22 88v22z" fill="#2b3350"/><rect x="152" y="100" width="22" height="6" rx="3" fill="#2b3350"/>' +
    '<rect x="96" y="20" width="62" height="78" rx="10" fill="#c9412c"/><rect x="88" y="10" width="78" height="15" rx="7.5" fill="#2b3350"/>' +
    '<rect x="108" y="34" width="38" height="30" rx="8" fill="#cfeefa"/>' + tete(0, 127, 55, 12) + '<rect x="104" y="64" width="46" height="6" rx="3" fill="#a8331f"/>' +
    '<rect x="38" y="20" width="18" height="34" fill="#2b3350"/><rect x="31" y="13" width="32" height="12" rx="6" fill="#2b3350"/>' +
    '<rect x="14" y="48" width="98" height="48" rx="24" fill="#e2533b"/><rect x="40" y="76" width="70" height="8" fill="#f5b93a"/>' +
    '<circle cx="82" cy="48" r="11" fill="#f5b93a"/><rect x="79" y="32" width="6" height="8" rx="3" fill="#f5b93a"/>' +
    '<circle cx="34" cy="72" r="23" fill="#ffe2b4"/><circle cx="26" cy="67" r="3.6" fill="' + ENCRE + '"/><circle cx="41" cy="67" r="3.6" fill="' + ENCRE + '"/>' +
    '<path d="M24 78q9.5 9 19 0" stroke="' + ENCRE + '" stroke-width="3" fill="none" stroke-linecap="round"/><circle cx="20" cy="76" r="4" fill="rgba(240,110,110,.5)"/><circle cx="47" cy="76" r="4" fill="rgba(240,110,110,.5)"/>' +
    '<rect x="12" y="94" width="150" height="13" rx="5" fill="#2b3350"/>' + roue(134, 110, 20) + roue(54, 115, 15) + roue(92, 115, 15);
}
function chassis() { return '<rect x="-5" y="100" width="14" height="6" rx="3" fill="#2b3350"/><rect x="8" y="95" width="134" height="11" rx="4" fill="#2b3350"/>'; }
function points(n, x0, y0, pas, r, plein, vide) {     // n points rangés par 5, comme une boîte de dix
  var h = '';
  for (var i = 0; i < 10; i++) if (i < n || vide) h += '<circle cx="' + (x0 + (i % 5) * pas) + '" cy="' + (y0 + Math.floor(i / 5) * pas * 1.25) + '" r="' + r + '" fill="' + (i < n ? plein : vide) + '"/>';
  return h;
}
function dessinWagonNum(n) {
  var c = COULEURS[(n - 1) % 10];
  return chassis() + '<rect x="10" y="28" width="130" height="70" rx="12" fill="' + c + '"/><rect x="10" y="84" width="130" height="14" rx="6" fill="rgba(0,0,0,.14)"/>' +
    '<rect x="4" y="21" width="142" height="13" rx="6.5" fill="#2b3350"/>' +
    '<circle cx="42" cy="60" r="24" fill="#fff6e3"/><text x="42" y="' + (n > 9 ? 72 : 74) + '" text-anchor="middle" font-size="' + (n > 9 ? 32 : 40) + '" font-weight="800" fill="' + ENCRE + '">' + n + '</text>' +
    (n > 10 ? '' : points(n, 80, n > 5 ? 52 : 60, 12.5, 5, '#fff', 'rgba(255,255,255,.22)')) + roue(40, 116, 13) + roue(110, 116, 13);
}
function dessinFantome(n) {
  return '<rect class="trou" x="12" y="24" width="126" height="74" rx="14" fill="rgba(255,246,227,.55)" stroke="' + ENCRE + '" stroke-width="4" stroke-dasharray="10 9"/>' +
    '<text x="42" y="76" text-anchor="middle" font-size="44" font-weight="800" fill="#e2533b">?</text>' +
    '<g class="indice-points">' + (n > 10 ? '' : points(n, 80, n > 5 ? 52 : 60, 12.5, 5, '#e2533b', '')) + '</g>' +
    '<circle cx="40" cy="116" r="12" fill="none" stroke="' + ENCRE + '" stroke-width="3" stroke-dasharray="6 6" opacity=".5"/><circle cx="110" cy="116" r="12" fill="none" stroke="' + ENCRE + '" stroke-width="3" stroke-dasharray="6 6" opacity=".5"/>';
}
function caisses(n, cx, bas, large, max, delai) {      // n caisses empilées par rangées, la rangée du bas d'abord
  var rangs = n > 3 ? 2 : 1, cols = Math.ceil(n / rangs), c = Math.min(large / Math.max(cols, 3), max), h = '';
  for (var i = 0; i < n; i++) {
    var x = cx - cols * c / 2 + (i % cols) * c, y = bas - (Math.floor(i / cols) + 1) * c;
    h += '<g class="caisse" style="animation-delay:' + ((delai || 0) + i * 45) + 'ms"><rect x="' + (x + 1) + '" y="' + (y + 1) + '" width="' + (c - 2) + '" height="' + (c - 2) + '" rx="' + c * .14 + '" fill="#e6ad62" stroke="#9c6a34" stroke-width="2"/>' +
      '<path d="M' + (x + 2) + ' ' + (y + c * .36) + 'h' + (c - 4) + 'M' + (x + 2) + ' ' + (y + c * .66) + 'h' + (c - 4) + '" stroke="#9c6a34" stroke-width="1.6" opacity=".7"/></g>';
  }
  return h;
}
function dessinPlat(n, ferme, delai) {
  var h = chassis() + '<rect x="6" y="88" width="138" height="9" rx="3" fill="#8a6442"/><rect x="8" y="58" width="6" height="34" rx="2" fill="#8a6442"/><rect x="136" y="58" width="6" height="34" rx="2" fill="#8a6442"/>' +
    '<g class="tas">' + (ferme && !(n <= 12) ? '' : caisses(n, 75, 88, 116, 32, delai)) + '</g>';
  if (ferme) h += '<g class="capot"><rect x="10" y="24" width="130" height="72" rx="12" fill="#2f8fa0"/><rect x="4" y="18" width="142" height="13" rx="6.5" fill="#2b3350"/>' +
    '<path d="M75 34v58M40 34v58M110 34v58" stroke="rgba(0,0,0,.14)" stroke-width="3"/><rect x="10" y="84" width="130" height="12" rx="6" fill="rgba(0,0,0,.14)"/>' +
    '<circle cx="75" cy="60" r="23" fill="#fff6e3"/><text x="75" y="' + (n > 9 ? 71 : 73) + '" text-anchor="middle" font-size="' + (String(n).length > 4 ? 16 : String(n).length > 3 ? 20 : String(n).length > 2 ? 24 : n > 9 ? 30 : 38) + '" font-weight="800" fill="' + ENCRE + '">' + n + '</text></g>';
  return h + roue(40, 116, 13) + roue(110, 116, 13);
}
function dessinVoiture(total, la, avant) {       // la voiture des voyageurs : 5 fenêtres par étage (6 places : deux étages de 3, comme sur un dé)
  var par = total === 6 ? 3 : 5, rangs = Math.ceil(total / par), bas = 40 + rangs * 90, h = '<rect x="-6" y="' + (bas - 2) + '" width="20" height="6" rx="3" fill="#2b3350"/>' +
    '<rect x="10" y="16" width="540" height="' + (rangs * 90 + 24) + '" rx="26" fill="#f5b93a"/><rect x="10" y="' + (bas - 26) + '" width="540" height="26" rx="13" fill="#e79b22"/>' +
    '<rect x="2" y="8" width="556" height="17" rx="8.5" fill="#c9412c"/>';
  for (var i = 0; i < total; i++) {
    var x = 30 + (5 - par) * 51 + (i % par) * 102, y = 36 + Math.floor(i / par) * 90, plein = i < la;
    h += '<g class="fenetre ' + (plein ? (i >= avant ? 'neuf' : '') : 'vide') + '" style="--d:' + (i - avant) + '"><rect x="' + x + '" y="' + y + '" width="86" height="66" rx="16" fill="' + (plein ? '#dff3f8' : '#fff6e3') + '" stroke="' + (plein ? '#c9860f' : ENCRE) + '" stroke-width="4"' + (plein ? '' : ' stroke-dasharray="9 8"') + '/>' +
      (plein ? tete(i * 5 + 1 + (i > 4 ? 2 : 0), x + 43, y + 43, 21) : '') + '</g>';
  }
  return h + '<rect x="14" y="' + bas + '" width="532" height="11" rx="4" fill="#2b3350"/>' + roue(100, bas + 16, 16) + roue(160, bas + 16, 16) + roue(400, bas + 16, 16) + roue(460, bas + 16, 16);
}
function dessinBanc(k, restes, large) {                 // les amis qui attendent sur le quai ; « restes » : ceux qui n'ont pas pu monter
  var h = '', rangs = large > 5 ? 2 : 1, monte = restes == null ? 0 : k - restes, L = Math.max(Math.min(large, 5), 3) * 40 + 20;
  for (var i = 0; i < k; i++) {
    var n = i >= 5 ? k - 5 : Math.min(k, 5), x = L / 2 + ((i % 5) - (n - 1) / 2) * 39, y = rangs === 2 ? (k > 5 ? 38 + Math.floor(i / 5) * 44 : 60) : 48;
    h += '<g opacity="' + (i < monte ? .18 : 1) + '">' + tete(i * 7 + k, x, y, 15.5) + '</g>';
  }
  return '<svg viewBox="0 0 ' + L + ' ' + (rangs === 2 ? 116 : 80) + '">' + h + '<rect x="10" y="' + (rangs === 2 ? 104 : 68) + '" width="' + (L - 20) + '" height="8" rx="4" fill="#c79a5e"/></svg>';
}
function dessinPaquet(k) {
  return '<svg viewBox="0 0 190 96"><g>' + caisses(k, 95, 74, 190, k > 3 ? 34 : 40, 0).replace(/class="caisse"[^>]*/g, '') + '</g><rect x="20" y="76" width="150" height="9" rx="4" fill="#8a6442"/></svg>';
}

/* ───────────────────────── les dix gares et leur trésor ───────────────────────── */
// Chaque trésor est dessiné dans une boîte x de -100 à 100, y de -200 à 0 : il sert en grand dans le pays et en petit sur la ligne.

function arbreRond(x, e, c) { return '<g transform="translate(' + x + ' 0) scale(' + e + ')"><rect x="-6" y="-46" width="12" height="46" rx="4" fill="#8a5a36"/><circle cx="0" cy="-72" r="36" fill="' + (c || '#5fae6b') + '"/><circle cx="-20" cy="-52" r="22" fill="' + (c || '#5fae6b') + '"/><circle cx="22" cy="-54" r="24" fill="' + (c || '#5fae6b') + '"/><circle cx="-10" cy="-82" r="14" fill="rgba(255,255,255,.14)"/></g>'; }
function sapin(x, e, c) { return '<g transform="translate(' + x + ' 0) scale(' + e + ')"><rect x="-5" y="-22" width="10" height="22" fill="#7a5233"/><path d="M0-128 30-78H16L40-40H-40L-16-78H-30z" fill="' + (c || '#3f8f63') + '"/><path d="M0-128 30-78H0z" fill="rgba(255,255,255,.1)"/><path d="M-44-14H44L22-52H-22z" fill="' + (c || '#3f8f63') + '"/></g>'; }
function buisson(x, e, c) { return '<g transform="translate(' + x + ' 0) scale(' + e + ')"><circle cx="-16" cy="-12" r="16" fill="' + (c || '#6fb96c') + '"/><circle cx="4" cy="-20" r="22" fill="' + (c || '#6fb96c') + '"/><circle cx="24" cy="-10" r="14" fill="' + (c || '#6fb96c') + '"/></g>'; }
function tournesol(x, hh) { var p = ''; for (var i = 0; i < 12; i++) p += '<ellipse cx="0" cy="-17" rx="6" ry="11" fill="#f7c531" transform="rotate(' + i * 30 + ')"/>';
  return '<g transform="translate(' + x + ' 0)"><path d="M0 0V' + -hh + '" stroke="#4f9a4e" stroke-width="7" stroke-linecap="round"/><ellipse cx="-13" cy="' + -hh * .45 + '" rx="14" ry="7" fill="#5fae5a" transform="rotate(-25 -13 ' + -hh * .45 + ')"/><ellipse cx="13" cy="' + -hh * .62 + '" rx="14" ry="7" fill="#5fae5a" transform="rotate(25 13 ' + -hh * .62 + ')"/><g transform="translate(0 ' + -hh + ')">' + p + '<circle r="13" fill="#7a4a22"/><circle r="7" fill="#5e3616"/></g></g>'; }

var TRESORS = {
  depot: function () { return '<path d="M-26 0-18-96H18L26 0z" fill="#b8c4cf"/><rect x="-44" y="-150" width="88" height="58" rx="10" fill="#e2533b"/><rect x="-44" y="-128" width="88" height="10" fill="#c9412c"/><path d="M-50-150H50L0-178z" fill="#2b3350"/><path d="M44-120h34v26" stroke="#2b3350" stroke-width="7" fill="none" stroke-linecap="round"/>' + arbreRond(-78, .7) + buisson(70, .9); },
  moulin: function () { var a = ''; for (var i = 0; i < 4; i++) a += '<g transform="rotate(' + i * 90 + ')"><rect x="-4" y="-80" width="8" height="80" fill="#8a5a36"/><rect x="4" y="-80" width="20" height="56" rx="3" fill="#fff6e3" stroke="#8a5a36" stroke-width="3"/><path d="M4-61h20M4-43h20M14-80v56" stroke="#8a5a36" stroke-width="2"/></g>';
    return '<path d="M-36 0-22-112H22L36 0z" fill="#fff6e3"/><path d="M-36 0-32-30H32L36 0z" fill="#ecdcbd"/><path d="M-28-110Q0-160 28-110z" fill="#e2533b"/><path d="M-12 0v-30a12 12 0 0 1 24 0V0z" fill="#8a5a36"/><rect x="-9" y="-78" width="18" height="20" rx="9" fill="#9bd3e6"/><g transform="translate(0 -118)"><g class="tourne">' + a + '<circle r="9" fill="#2b3350"/></g></g>'; },
  verger: function () { var p = function (x, y) { return '<circle cx="' + x + '" cy="' + y + '" r="7" fill="#e2533b"/>'; };
    return arbreRond(-46, 1.25, '#58a862') + p(-66, -96) + p(-36, -110) + p(-52, -70) + p(-22, -80) + p(-76, -64) + arbreRond(48, 1.05, '#6bb869') + p(34, -82) + p(60, -92) + p(52, -62) + p(74, -66) +
      '<path d="M-14-22h36l-5 22h-26z" fill="#c79a5e"/><path d="M-12-22a16 14 0 0 1 32 0" stroke="#a87b43" stroke-width="4" fill="none"/>' + p(-3, -25) + p(8, -27) + p(16, -23); },
  lac: function () { return '<ellipse cx="0" cy="-20" rx="100" ry="26" fill="#5db7d6"/><ellipse cx="-30" cy="-26" rx="40" ry="5" fill="#8fd3e8"/><ellipse cx="40" cy="-12" rx="34" ry="4" fill="#8fd3e8"/>' +
      '<g class="tangue"><path d="M-44-34H44L30-12H-30z" fill="#e2533b"/><rect x="-3" y="-140" width="6" height="108" fill="#8a5a36"/><path d="M6-136 52-46H6z" fill="#fff6e3"/><path d="M-6-120-40-46H-6z" fill="#f5b93a"/><path class="flotte" d="M3-140h22l-8 7 8 7H3z" fill="#e2533b"/></g>' +
      '<path d="M-84-10v-34M-74-8v-26M80-14v-30" stroke="#4f9a4e" stroke-width="5" stroke-linecap="round"/><ellipse cx="-84" cy="-48" rx="5" ry="11" fill="#7a4a22"/><ellipse cx="80" cy="-48" rx="5" ry="11" fill="#7a4a22"/>'; },
  foret: function () { return sapin(-56, 1.15, '#2f7f58') + sapin(54, 1.3, '#3a8c60') + sapin(0, 1.5, '#3f9868') + '<path d="M-90 0a14 12 0 0 1 28 0z" fill="#e2533b"/><rect x="-80" y="-2" width="8" height="8" fill="#fff6e3"/><circle cx="-80" cy="-6" r="2.5" fill="#fff"/><circle cx="-70" cy="-4" r="2" fill="#fff"/>' + buisson(84, .7, '#4f9a66'); },
  pont: function () { return '<ellipse cx="0" cy="-8" rx="100" ry="14" fill="#5db7d6"/><path d="M-100 0V-96H100V0H88V-34A22 30 0 0 0 44-34V0H22V-34A22 30 0 0 0-22-34V0H-44V-34A22 30 0 0 0-88-34V0z" fill="#d9c6a5"/><path d="M-100-96H100v12H-100z" fill="#bfa986"/><path d="M-100-104H100" stroke="#2b3350" stroke-width="5"/>' +
      '<g transform="translate(-30 -104) scale(.36)"><g transform="translate(0 -110)">' + dessinLoco() + '</g><g transform="translate(168 -110)">' + dessinWagonNum(1) + '</g></g>'; },
  montagne: function () { return '<path d="M-100 0-36-150 28 0z" fill="#8ea8cc"/><path d="M-36-150-56-102-42-112-34-98-24-112-14-98z" fill="#fff"/><path d="M-20 0 46-190 100-40V0z" fill="#7a97c2"/><path d="M46-190 22-122 36-134 46-116 58-134 72-116z" fill="#fff"/>' +
      '<rect x="-64" y="-34" width="52" height="34" fill="#b9794a"/><path d="M-72-34-38-62-4-34z" fill="#e2533b"/><rect x="-46" y="-22" width="14" height="22" fill="#7a4a22"/>' + sapin(-88, .5, '#3a8c60') + sapin(10, .45, '#3a8c60'); },
  chateau: function () { var cr = function (x, y, w) { var h = ''; for (var i = 0; i < w / 12; i += 2) h += '<rect x="' + (x + i * 12) + '" y="' + (y - 10) + '" width="12" height="10" fill="#d9c6e3"/>'; return h; };
    return '<rect x="-52" y="-100" width="104" height="100" fill="#e6d7ee"/>' + cr(-52, -100, 104) + '<rect x="-84" y="-128" width="40" height="128" fill="#d9c6e3"/><rect x="44" y="-128" width="40" height="128" fill="#d9c6e3"/>' +
      '<path d="M-90-128-64-176-38-128z" fill="#3f79c4"/><path d="M38-128 64-176 90-128z" fill="#3f79c4"/><rect x="-18" y="-148" width="36" height="50" fill="#e6d7ee"/><path d="M-24-148 0-192 24-148z" fill="#e2533b"/>' +
      '<path d="M-18 0v-36a18 18 0 0 1 36 0V0z" fill="#7a4a22"/><rect x="-72" y="-100" width="14" height="22" rx="7" fill="#2b3350"/><rect x="58" y="-100" width="14" height="22" rx="7" fill="#2b3350"/><rect x="-7" y="-134" width="14" height="20" rx="7" fill="#2b3350"/>' +
      '<path d="M-64-176v-18" stroke="#2b3350" stroke-width="3"/><path class="flotte" d="M-64-196h22l-6 6 6 6h-22z" fill="#f5b93a"/><path d="M64-176v-18" stroke="#2b3350" stroke-width="3"/><path class="flotte" d="M64-196h22l-6 6 6 6H64z" fill="#f5b93a"/>'; },
  tournesols: function () { return '<ellipse cx="0" cy="-4" rx="100" ry="12" fill="#6fb04f"/>' + tournesol(-68, 96) + tournesol(-24, 150) + tournesol(26, 118) + tournesol(70, 170) + tournesol(0, 70); },
  phare: function () { return '<path d="M-100 0V-18q30-10 50 0t50 0 50 0V0z" fill="#5db7d6"/><path d="M-60 0q10-44 60-44t60 44z" fill="#9aa5b1"/><path class="balaye" d="M0-164 110-196V-132z" fill="#fff3a8"/>' +
      '<path d="M-24-36-16-150H16L24-36z" fill="#fff6e3"/><path d="M-22.600-64-20.600-92H20.600L22.600-64zM-18.600-120-16.500-146H16.500L18.600-120z" fill="#e2533b"/>' +
      '<rect x="-22" y="-156" width="44" height="8" rx="3" fill="#2b3350"/><rect x="-13" y="-178" width="26" height="24" fill="#fff3a8" stroke="#2b3350" stroke-width="3"/><path d="M-18-178 0-196 18-178z" fill="#e2533b"/><rect x="-6" y="-58" width="12" height="22" rx="6" fill="#2b3350"/>'; },
  fete: function () { var c = '', co = ['#e2533b', '#f5b93a', '#3f79c4', '#3fa37a', '#b05cc0', '#f08a3c', '#2f9aa8', '#e0608f'];
    for (var i = 0; i < 8; i++) { var a = i * Math.PI / 4; c += '<path d="M0 0L' + 70 * Math.cos(a) + ' ' + 70 * Math.sin(a) + '" stroke="#2b3350" stroke-width="3"/><circle cx="' + 70 * Math.cos(a) + '" cy="' + 70 * Math.sin(a) + '" r="12" fill="' + co[i] + '"/>'; }
    return '<path d="M-44 0 0-104 44 0" stroke="#2b3350" stroke-width="8" fill="none" stroke-linejoin="round"/><g transform="translate(0 -104)"><g class="tourne lent"><circle r="70" fill="none" stroke="#2b3350" stroke-width="5"/><circle r="40" fill="none" stroke="#2b3350" stroke-width="2"/>' + c + '<circle r="9" fill="#f5b93a"/></g></g>' +
      '<path d="M54 0v-34h44V0z" fill="#fff6e3"/><path d="M65 0v-34h11V0zM87 0v-34h11V0z" fill="#e2533b"/><path d="M48-34 76-62 104-34z" fill="#e2533b"/><path d="M76-62v-12" stroke="#2b3350" stroke-width="3"/><path class="flotte" d="M76-76h16l-5 5 5 5H76z" fill="#f5b93a"/>'; }
};
var GARES = [
  { nom: 'Gare du Départ', court: 'DÉPART', t: 'depot', toit: '#e2533b', fond: '#cdeaf5', paysage: 'pre' },
  { nom: 'Gare du Moulin', court: 'LE MOULIN', t: 'moulin', toit: '#3f79c4', fond: '#cdeaf5', paysage: 'pre' },
  { nom: 'Gare du Verger', court: 'LE VERGER', t: 'verger', toit: '#3fa37a', fond: '#d6efd8', paysage: 'pre' },
  { nom: 'Gare du Lac', court: 'LE LAC', t: 'lac', toit: '#2f9aa8', fond: '#d3eef3', paysage: 'pre' },
  { nom: 'Gare de la Forêt', court: 'LA FORÊT', t: 'foret', toit: '#2f7f58', fond: '#d3ecd9', paysage: 'foret' },
  { nom: 'Gare du Grand Pont', court: 'LE GRAND PONT', t: 'pont', toit: '#b05cc0', fond: '#d9ecf6', paysage: 'foret' },
  { nom: 'Gare de la Montagne', court: 'LA MONTAGNE', t: 'montagne', toit: '#6b62c9', fond: '#dbe7f7', paysage: 'mont' },
  { nom: 'Gare du Château', court: 'LE CHÂTEAU', t: 'chateau', toit: '#e0608f', fond: '#e9e1f4', paysage: 'mont' },
  { nom: 'Gare des Tournesols', court: 'LES TOURNESOLS', t: 'tournesols', toit: '#f08a3c', fond: '#fdebb9', paysage: 'or' },
  { nom: 'Gare du Phare', court: 'LE PHARE', t: 'phare', toit: '#e2533b', fond: '#cfe6f4', paysage: 'mer' },
  { nom: 'Gare de la Fête', court: 'LA FÊTE', t: 'fete', toit: '#b05cc0', fond: '#ffd9b8', paysage: 'mer' }
];
function medaillon(i) {
  var g = GARES[i];
  return '<svg viewBox="-112 -204 224 224" aria-hidden="true"><rect x="-112" y="-204" width="224" height="224" fill="' + g.fond + '"/><rect x="-112" y="-10" width="224" height="40" fill="#8fcf7a"/>' + TRESORS[g.t]() + '</svg>';
}
function batimentGare(i) {
  var g = GARES[i], f = '', co = ['#e2533b', '#f5b93a', '#3f79c4', '#3fa37a', '#b05cc0'];
  for (var k = 0; k < 9; k++) { var x = 100 + k * 24, y = -196 + Math.sin(k / 8 * Math.PI) * 22; f += '<path class="fanion" d="M' + (x - 9) + ' ' + y + 'h18l-9 20z" fill="' + co[(k + i) % 5] + '"/>'; }
  return '<path d="M96-200Q200-150 300-196" stroke="#2b3350" stroke-width="2.5" fill="none"/><g>' + f + '</g><rect x="297" y="-196" width="6" height="196" fill="#8a5a36"/>' +
    '<rect x="-150" y="-10" width="300" height="10" fill="#cdbb9b"/><rect x="-124" y="-122" width="248" height="112" fill="#fff3d6"/><rect x="-124" y="-40" width="248" height="30" fill="#f0dfba"/>' +
    '<path d="M-22-10v-56a22 22 0 0 1 44 0v56z" fill="' + g.toit + '"/><rect x="-96" y="-92" width="44" height="50" rx="10" fill="#9bd3e6"/><rect x="52" y="-92" width="44" height="50" rx="10" fill="#9bd3e6"/>' +
    '<rect x="-84" y="-206" width="168" height="86" fill="#ffe9bd"/><path d="M-102-206H102L74-250H-74z" fill="' + g.toit + '"/><path d="M-102-206H102l-6-10H-96z" fill="rgba(0,0,0,.14)"/>' +
    '<circle cx="0" cy="-226" r="15" fill="#fff6e3" stroke="#2b3350" stroke-width="4"/><path d="M0-226v-9M0-226h7" stroke="#2b3350" stroke-width="3" stroke-linecap="round"/>' +
    '<rect x="-78" y="-196" width="156" height="34" rx="9" fill="#2b3350"/><text x="0" y="-171" text-anchor="middle" font-size="' + (g.court.length > 13 ? 15 : g.court.length > 10 ? 17 : 21) + '" fill="#fff6e3" letter-spacing="1">' + g.court + '</text>' +
    '<rect x="-66" y="-154" width="30" height="34" rx="8" fill="#9bd3e6"/><rect x="36" y="-154" width="30" height="34" rx="8" fill="#9bd3e6"/><rect x="-15" y="-154" width="30" height="34" rx="8" fill="#9bd3e6"/>' +
    '<rect x="-136" y="-128" width="272" height="9" rx="3" fill="' + g.toit + '"/><path d="M-130-119v20M-112-119v20M112-119v20M130-119v20" stroke="' + g.toit + '" stroke-width="4"/>' +
    '<path d="M0-250v-30" stroke="#2b3350" stroke-width="3"/><path class="flotte" d="M0-282h26l-8 8 8 8H0z" fill="#f5b93a"/>' +
    ami(i * 2 + 1, -108, -128) + ami(i * 2 + 4, 108, -128);
}

/* ───────────────────────── le pays ───────────────────────── */

// Le pays est long (dix gares) : il est découpé en tranches, et seules celles qu'on voit sont dessinées et animées.
var TRANCHES = [], LOTS = {}, NS = 'http://www.w3.org/2000/svg';
function tranche(plan, a, b, html) { var t = { plan: plan, f: plan.charAt(0) === 'l' ? .3 : 1, a: a, b: b, html: html, g: null, vu: false }; TRANCHES.push(t); return t; }
function semer(plan, x, demi, html) {      // les petites choses (arbres, fleurs, poteaux) sont regroupées par morceaux de 900
  var k = plan + Math.floor(x / 900), t = LOTS[k] || (LOTS[k] = tranche(plan, x - demi, x + demi, ''));
  t.a = Math.min(t.a, x - demi); t.b = Math.max(t.b, x + demi); t.html += html;
}
function voirTranches(jusque) {            // « jusque » : prépare aussi (sans les montrer) les tranches du trajet qui vient
  var demi = (window.innerWidth / S / 2 + 40) / DS;
  TRANCHES.forEach(function (t) {
    var d = cam * t.f, vu = t.a + d < demi && t.b + d > -demi;
    if (jusque != null && t.html && t.a + jusque * t.f < demi && t.b + d > -demi) { t.g.innerHTML = t.html; t.html = ''; }
    if (vu === t.vu) return;
    t.vu = vu; if (vu && t.html) { t.g.innerHTML = t.html; t.html = ''; }
    t.g.style.display = vu ? '' : 'none';
  });
}
function construireDecor() {
  var g = 7, r = function () { g = (g * 16807) % 2147483647; return g / 2147483647; };
  var h = '<defs><linearGradient id="gCiel" gradientUnits="userSpaceOnUse" x1="0" y1="-760" x2="0" y2="0"><stop id="cielHaut" offset="0" stop-color="#a9dcf2"/><stop id="cielBas" offset="1" stop-color="#fff0cf"/></linearGradient></defs>' +
    '<g id="cadreCiel"><rect x="-4000" y="-5000" width="8000" height="5000" fill="url(#gCiel)"/></g>' +
    '<g id="soleil"><circle r="92" fill="rgba(255,244,190,.35)"/><circle r="62" fill="rgba(255,238,160,.6)"/><circle r="44" fill="#ffd95a"/></g><g id="nuages">';
  [['', 0, 1], ['b', 1, .7], ['c', 2, 1.25]].forEach(function (n) {
    h += '<g class="nuage ' + n[0] + '"><g class="forme" data-n="' + n[1] + '" data-e="' + n[2] + '"><ellipse cx="0" cy="0" rx="70" ry="24" fill="#fff"/><circle cx="-26" cy="-16" r="26" fill="#fff"/><circle cx="18" cy="-24" r="32" fill="#fff"/><circle cx="50" cy="-6" r="20" fill="#fff"/></g></g>';
  });
  h += '</g>';

  // le plan lointain : collines, montagnes ou mer selon la gare
  var x, i, e, bout;
  for (x = 1700; x > -10 * D * .3 - 1700; x -= 215) {
    var gi = borne(Math.round(-x / (D * .3)), 0, 10), p = GARES[gi].paysage, a = r(), b = r();
    if (p === 'mont') { var hm = 250 + a * 170; semer('loinA', x, 310, '<path d="M' + (x - 300) + ' 0L' + x + ' ' + -hm + 'L' + (x + 300) + ' 0z" fill="' + (b > .5 ? '#9fb6d6' : '#8ea8cc') + '"/><path d="M' + x + ' ' + -hm + 'l-54 76 26-12 28 26 28-26 26 12z" fill="#fff"/>'); }
    if (p === 'mer') { bout = '<rect x="' + (x - 110) + '" y="-76" width="222" height="80" fill="#5db7d6"/><rect x="' + (x - 110) + '" y="-76" width="222" height="7" fill="#8fd3e8"/>';
      if (a > .55) bout += '<g transform="translate(' + x + ' ' + (-66 + b * 20) + ')"><path d="M-18 0h36l-7 10h-22z" fill="#e2533b"/><path d="M2-2v-40l22 40z" fill="#fff6e3"/></g>';
      semer('loinA', x, 120, bout);
      if (b > .5) semer('loinB', x, 310, '<ellipse cx="' + x + '" cy="0" rx="' + (200 + a * 100) + '" ry="' + (30 + b * 26) + '" fill="#f3e2b0"/>'); }
    else {
      var cs = p === 'or' ? ['#f1d77a', '#e8c765', '#f5e08e'] : p === 'foret' ? ['#7fbf7a', '#6fb173', '#8cc983'] : p === 'mont' ? ['#9ccf8f', '#8cc385', '#a9d79a'] : ['#a8dc8c', '#9bd382', '#b4e296'];
      var ry = (p === 'mont' ? 60 : 100) + a * 90, rx = 260 + b * 130;
      bout = '<ellipse cx="' + x + '" cy="6" rx="' + rx + '" ry="' + ry + '" fill="' + cs[Math.floor(r() * 3)] + '"/>';
      if (p === 'foret') for (i = 0; i < 3; i++) bout += sapin(x - 120 + i * 110 + r() * 40, .45 + r() * .2, '#4f9a66').replace('translate(', 'translate(0 ' + (-ry * .72) + ') translate(');
      semer('loinB', x, 400, bout);
    }
  }
  h += '<g id="cadreLoin"><g id="loin"><g id="loinA"></g><g id="loinB"></g></g></g>';
  h += '<g id="cadreSol"><rect x="-4000" y="-36" width="8000" height="5000" fill="#8fcf7a"/><rect x="-4000" y="-36" width="8000" height="10" fill="#a4dc8c"/></g>';

  // le plan proche : une gare et son trésor tous les D, et ce qu'on croise entre deux
  var pres;
  for (i = 0; i <= 10; i++) {
    var x0 = -i * D, pg = GARES[i].paysage;
    var verdure = function (xx, ee) {
      if (pg === 'foret' || (pg === 'mont' && r() > .4)) return sapin(xx, ee * 1.15, r() > .5 ? '#3a8c60' : '#2f7f58');
      if (pg === 'or') return r() > .6 ? '<g transform="translate(' + xx + ' 0) scale(' + ee * .7 + ')">' + tournesol(0, 100 + r() * 60) + '</g>' : r() > .4 ? '<g transform="translate(' + xx + ' 0) scale(' + ee + ')"><path d="M-34 0v-30a34 30 0 0 1 68 0V0z" fill="#f0c95a"/><path d="M-34-22h68M-34-8h68" stroke="#d9a93a" stroke-width="3"/></g>' : arbreRond(xx, ee, '#7cba5c');
      if (pg === 'mer') return r() > .5 ? '<g transform="translate(' + xx + ' 0) scale(' + ee + ')"><rect x="-5" y="-90" width="10" height="90" rx="4" fill="#8a5a36"/><ellipse cx="0" cy="-98" rx="52" ry="24" fill="#3f9868"/><ellipse cx="-16" cy="-108" rx="26" ry="12" fill="rgba(255,255,255,.12)"/></g>' : buisson(xx, ee * 1.2, '#7fbf7a');
      return r() > .3 ? arbreRond(xx, ee, r() > .5 ? '#5fae6b' : '#6fbb62') : buisson(xx, ee * 1.3);
    };
    pres = '<g transform="translate(' + x0 + ' -34)">';
    pres += '<ellipse cx="350" cy="0" rx="330" ry="128" fill="#9bd686"/><ellipse cx="350" cy="0" rx="330" ry="128" fill="' + (pg === 'or' ? 'rgba(245,215,110,.5)' : pg === 'mer' ? 'rgba(243,226,176,.6)' : 'rgba(255,255,255,0)') + '"/>';
    pres += verdure(-560, .9) + verdure(-640, 1.1) + verdure(700, 1) + verdure(790, .8) + verdure(-800, .9);
    pres += '<g transform="translate(350 -112) scale(1.5)">' + TRESORS[GARES[i].t]() + '</g>';
    pres += '<g class="gare" id="gare' + i + '" transform="translate(-330 0)">' + batimentGare(i) + '</g>';
    tranche('presA', x0 - 900, x0 + 900, pres + '</g>');
    if (i < 10) for (x = x0 - 900; x > x0 - D + 860; x -= 150 + r() * 130) { e = .7 + r() * .5; pg = GARES[x > x0 - D / 2 ? i : i + 1].paysage; semer('presA', x, 110, '<g transform="translate(' + x + ' -34)">' + verdure(0, e) + '</g>'); }
  }
  for (x = 1300; x > -10 * D - 1400; x -= 420) if (Math.abs(x + Math.round(-x / D) * D) > 880 && x < 0) semer('presB', x - 190, 230, '<g transform="translate(' + x + ' -34)"><rect x="-4" y="-150" width="8" height="150" fill="#8a5a36"/><rect x="-22" y="-140" width="44" height="6" rx="3" fill="#8a5a36"/>' + (Math.abs(x - 420 + Math.round(-(x - 420) / D) * D) > 880 ? '<path d="M-20-138Q-210-112-400-138M20-138Q-190-108-380-138" stroke="rgba(35,48,74,.35)" stroke-width="2" fill="none"/>' : '') + '</g>');
  for (x = 1500; x > -10 * D - 1500; x -= 70 + r() * 90) { var y = 40 + r() * 260, cf = ['#fff', '#f5b93a', '#e2533b', '#fff', '#b05cc0'][Math.floor(r() * 5)];
    semer('devant', x, 30, '<g transform="translate(' + x + ' ' + y + ')"><path d="M0 0q-6-14-12-12M0 0q0-18 2-20M0 0q8-12 14-10" stroke="#5fae5a" stroke-width="4" fill="none" stroke-linecap="round"/>' + (r() > .45 ? '<circle cx="2" cy="-22" r="7" fill="' + cf + '"/><circle cx="2" cy="-22" r="3" fill="#f7c531"/>' : '') + '</g>'); }
  h += '<g id="cadrePres"><g id="pres"><g id="presA"></g><g id="presB"></g></g></g>';
  h += '<g id="voie"><rect x="-4000" y="-7" width="8000" height="26" fill="#cdbb9b"/><rect x="-4000" y="15" width="8000" height="5" fill="#b9a583"/><g id="traverses">';
  for (x = -2600; x < 2640; x += 40) h += '<rect x="' + x + '" y="5" width="16" height="9" rx="2" fill="#8a6442"/>';
  h += '</g><rect x="-4000" y="0" width="8000" height="6" rx="3" fill="#5d6577"/><rect x="-4000" y="0" width="8000" height="2" fill="#aab2c0"/></g>';
  h += '<g id="cadreDevant"><g id="devant"></g></g>';
  decor.innerHTML = h;
  TRANCHES.forEach(function (t) { t.g = document.createElementNS(NS, 'g'); t.g.style.display = 'none'; $(t.plan).appendChild(t.g); });
}
function mix(a, b, t) { var p = function (c, i) { return parseInt(c.substr(1 + i * 2, 2), 16); }, o = '#';
  for (var i = 0; i < 3; i++) o += ('0' + Math.round(p(a, i) + (p(b, i) - p(a, i)) * t).toString(16)).slice(-2); return o; }
var CIELS = [[0, '#a9dcf2', '#fff0cf'], [.45, '#74c6ee', '#e2f5ee'], [.8, '#7fb4e6', '#ffe2b0'], [1, '#6f84d2', '#ffb98a']];
function placerPays() {
  var p = cam / (10 * D), cx = W / 2, base = 'translate(' + cx + ' ' + RAIL + ') scale(' + DS + ')';
  $('cadreCiel').setAttribute('transform', 'translate(' + cx + ' ' + (RAIL - 30 * DS) + ')');
  $('cadreLoin').setAttribute('transform', 'translate(' + cx + ' ' + (RAIL - 30 * DS) + ') scale(' + DS + ')');
  $('cadreSol').setAttribute('transform', base); $('cadrePres').setAttribute('transform', base); $('cadreDevant').setAttribute('transform', base);
  $('voie').setAttribute('transform', 'translate(' + cx + ' ' + RAIL + ')');
  $('loin').setAttribute('transform', 'translate(' + cam * .3 + ' 0)');
  $('pres').setAttribute('transform', 'translate(' + cam + ' 0)'); $('devant').setAttribute('transform', 'translate(' + cam + ' 0)');
  $('traverses').setAttribute('transform', 'translate(' + ((cam * DS) % 40) + ' 0)');
  for (var i = 1; i < CIELS.length; i++) if (p <= CIELS[i][0]) { var t = (p - CIELS[i - 1][0]) / (CIELS[i][0] - CIELS[i - 1][0]);
    var haut = mix(CIELS[i - 1][1], CIELS[i][1], t), bas = mix(CIELS[i - 1][2], CIELS[i][2], t);
    $('cielHaut').setAttribute('stop-color', haut); $('cielBas').setAttribute('stop-color', bas);
    if (!rame.classList.contains('roule') && haut !== fondPage) corps.style.background = fondPage = haut;      // le tour de la scène : pas pendant que le train roule
    break; }
  var hautCiel = RAIL - 160 * DS - 80;
  $('soleil').setAttribute('transform', 'translate(' + (W * (.9 - .72 * p)).toFixed(1) + ' ' + (RAIL - 150 * DS - Math.sin(Math.PI * (.22 + .66 * p)) * hautCiel * .92).toFixed(1) + ')');
  voirTranches();
}
var fondPage = '';
function placerNuages() {
  var hautCiel = RAIL - 160 * DS - 80;
  [].forEach.call(decor.querySelectorAll('.forme'), function (f) { var n = +f.dataset.n; f.setAttribute('transform', 'translate(' + (W / 2 + (n - 1) * 380) + ' ' + (88 + [.1, .42, .24][n] * hautCiel) + ') scale(' + f.dataset.e + ')'); });
}
function taille() {
  var iw = window.innerWidth, ih = window.innerHeight, haut = iw / ih < .9;
  W = haut ? 760 : 1200;
  H = borne(W * ih / iw, haut ? 1000 : 520, haut ? 1700 : 1000);
  S = Math.min(iw / W, ih / H);
  QUAI = haut ? Math.round(borne(H * .34, 360, 600)) : Math.round(borne(H * .3, 150, 270));
  RAIL = Math.round(H - QUAI - 34);
  DS = borne(Math.min((RAIL - 64) / 440, W / 960), .5, 1.3);
  // les boutons gardent au moins 46 px d'écran, même quand la scène est très réduite (téléphone)
  var bas = H < 640 && !haut, doigt = Math.ceil(46 / S), cible = Math.max(haut ? 80 : bas ? 58 : 52, doigt), hautCarte = cible + (haut ? 28 : bas ? 16 : 24);
  SOUS_CARTE = hautCarte + 139;
  var st = document.documentElement.style;
  st.setProperty('--cible', cible + 'px'); st.setProperty('--redire', Math.max(haut ? 84 : bas ? 58 : 60, doigt) + 'px'); st.setProperty('--haut-carte', hautCarte + 'px');
  st.setProperty('--W', W + 'px'); st.setProperty('--H', H + 'px'); st.setProperty('--s', S); st.setProperty('--rail', RAIL + 'px'); st.setProperty('--quai', QUAI + 'px');
  corps.classList.toggle('haut', haut); corps.classList.toggle('bas', bas);
  placerPays(); placerNuages(); ajusterRame(); ajusterPieces();
}

/* ───────────────────────── le son ───────────────────────── */

var ctx = null, muet = false, voix = null;
try { muet = localStorage.getItem('train-muet') === '1'; } catch (e) { /* pas de mémoire : le son reste allumé */ }
function audio() {
  if (muet) return null;
  if (!ctx) { var A = window.AudioContext || window.webkitAudioContext; if (A) { try { ctx = new A(); } catch (e) { ctx = null; } } }
  if (ctx && ctx.state === 'suspended') ctx.resume();
  return ctx;
}
function ton(f, quand, duree, type, vol, vers) {
  var c = audio(); if (!c) return;
  var t = c.currentTime + (quand || 0), o = c.createOscillator(), g = c.createGain();
  o.type = type || 'sine'; o.frequency.setValueAtTime(f, t); if (vers) o.frequency.exponentialRampToValueAtTime(vers, t + duree);
  g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(vol || .2, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + duree);
  o.connect(g); g.connect(c.destination); o.start(t); o.stop(t + duree + .05);
}
var tamponBruit = null;
function souffle(quand, duree, vol, f) {
  var c = audio(); if (!c) return;
  if (!tamponBruit) { tamponBruit = c.createBuffer(1, c.sampleRate * .5, c.sampleRate); var d = tamponBruit.getChannelData(0); for (var i = 0; i < d.length; i++) d[i] = Math.random() * 2 - 1; }
  var t = c.currentTime + (quand || 0), s = c.createBufferSource(), fi = c.createBiquadFilter(), g = c.createGain();
  s.buffer = tamponBruit; fi.type = 'bandpass'; fi.frequency.value = f || 900; fi.Q.value = .8;
  g.gain.setValueAtTime(.0001, t); g.gain.exponentialRampToValueAtTime(vol, t + .02); g.gain.exponentialRampToValueAtTime(.0001, t + duree);
  s.connect(fi); fi.connect(g); g.connect(c.destination); s.start(t); s.stop(t + duree + .05);
}
var GAMME = [262, 294, 330, 349, 392, 440, 494, 523, 587, 659, 698, 784, 880, 988, 1047];
var sons = {
  pose: function (n) { ton(GAMME[borne(n - 1, 0, 14)], 0, .28, 'triangle', .22); souffle(0, .06, .08, 400); },
  clic: function () { ton(520, 0, .08, 'triangle', .12); },
  non: function () { ton(247, 0, .16, 'sine', .16); ton(208, .13, .24, 'sine', .16); },
  oui: function () { [523, 659, 784, 1047].forEach(function (f, i) { ton(f, i * .085, .3, 'triangle', .18); }); },
  sifflet: function () { [0, .42].forEach(function (q, i) { ton(784, q, i ? .55 : .3, 'square', .045); ton(988, q, i ? .55 : .3, 'square', .04); souffle(q, i ? .5 : .28, .05, 2400); }); },
  tchou: function (fort) { souffle(0, .13, fort ? .13 : .08, fort ? 700 : 1100); },
  fanfare: function () { [[392, 0], [523, .14], [659, .28], [784, .42], [659, .62], [784, .76], [1047, .92]].forEach(function (n) { ton(n[0], n[1], n[0] > 1000 ? .7 : .22, 'triangle', .2); ton(n[0] / 2, n[1], .2, 'sine', .1); }); },
  echange: function () { ton(392, 0, .12, 'triangle', .16); ton(784, .1, .3, 'triangle', .18); }
};
function choisirVoix() {
  if (!window.speechSynthesis) return;
  var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); });
  voix = v.filter(function (x) { return x.localService && /fr[-_]FR/i.test(x.lang); })[0] || v.filter(function (x) { return x.localService; })[0] || v[0] || null;
}
function dire(txt) {
  if (muet || document.hidden || !window.speechSynthesis || !txt) return;
  try { speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(String(txt).replace(/<[^>]+>/g, '').replace(/×/g, ' fois '));
    u.lang = 'fr-FR'; u.rate = .92; u.pitch = 1.08; if (voix) u.voice = voix; speechSynthesis.speak(u);
  } catch (e) { /* pas de voix : les images suffisent */ }
}

/* ───────────────────────── l'état et les outils du jeu ───────────────────────── */

var J = { age: '4', etape: 0, v: { m: 0, age: '4', rangs: [] }, file: [], qi: 0, q: null, err: 0, revoir: [], gen: 0, occupe: true, agir: null, consigne: '' };
var minuteries = [], tchous = null, prise = null;
function apres(ms, f) { var g = J.gen; minuteries.push(setTimeout(function () { if (g === J.gen) f(); }, ms)); }
function toutArreter() { J.gen++; prise = null; corps.classList.remove('roule', 'glisse'); minuteries.forEach(clearTimeout); minuteries = []; clearInterval(tchous); J.occupe = true; if (window.speechSynthesis) speechSynthesis.cancel();
  rame.classList.remove('roule'); corps.classList.remove('voyage'); $('timbre').hidden = true; $('fete').innerHTML = ''; [].forEach.call(document.querySelectorAll('.piece.vol'), function (x) { x.remove(); }); }

function veh(classe, dessin, w, h) { var v = elt('<div class="veh ' + classe + '">' + svg(w || 150, h || 130, dessin) + '</div>'); v.dataset.w = w || 150; v.dataset.h = h || 130; return v; }
function loco() { var v = veh('loco', dessinLoco(), 170, 130); v.appendChild(elt('<span class="fumee"></span>')); return v; }
function wagonNum(n, classe) { var v = veh('num ' + (classe || ''), dessinWagonNum(n)); v.dataset.n = n; return v; }
function fantome(n) { var v = veh('fantome actif', dessinFantome(n)); v.dataset.n = n; return v; }
function plat(n, ferme, delai) { return veh('plat' + (ferme ? ' ferme' : ''), dessinPlat(n, ferme, delai)); }
function montrerRame(liste, entree) { rame.innerHTML = ''; liste.forEach(function (v, i) { if (entree && i) { v.classList.add('entre'); v.style.animationDelay = i * 60 + 'ms'; } rame.appendChild(v); });
  if (entree) { rame.style.transition = 'none'; ajusterRame(); void rame.offsetWidth; rame.style.transition = ''; }      // un nouveau train arrive tout de suite à la bonne taille
  else ajusterRame(); }
function ajusterRame() {
  var large = 0, haut = 0; [].forEach.call(rame.children, function (v) { large += +v.dataset.w; haut = Math.max(haut, +v.dataset.h); });
  if (!large) return;
  var k = Math.min((W - 60) / large, haut > 150 ? (RAIL - SOUS_CARTE + 65) / haut : Math.min(1.3, (RAIL - SOUS_CARTE) / 130));
  document.documentElement.style.setProperty('--k', borne(k, .2, 1.3).toFixed(3));
}
function ajusterPieces() {
  var n = pieces.children.length; if (!n) return;
  var nombre = pieces.firstElementChild.classList.contains('nombre'), ratio = 0, mieux = 0;
  [].forEach.call(pieces.querySelectorAll('.piece > svg'), function (s) { var v = s.viewBox.baseVal; if (v && v.width) ratio = Math.max(ratio, v.height / v.width); });
  var banc = pieces.firstElementChild.classList.contains('banc'), max = banc ? 360 : nombre ? (W < 1000 ? 250 : 190) : 240, par = n;
  for (var rangs = 1; rangs <= 3; rangs++) { var parRang = Math.ceil(n / rangs), place = (QUAI - 42 - (rangs - 1) * 12) / rangs;
    var pw = Math.min((W - 48) / parRang - 18, nombre ? (place - 14) / .667 : (place - 12) / ratio + 16, max);
    if (pw > mieux + 1) { mieux = pw; par = parRang; } }
  mieux = Math.floor(Math.max(mieux, 56));
  pieces.style.setProperty('--pw', mieux + 'px'); pieces.style.width = Math.min(W, par * (mieux + 18) + 48) + 'px';   // des rangées égales
}
function poserPieces(liste) { prise = null; corps.classList.remove('glisse'); pieces.innerHTML = ''; liste.forEach(function (p, i) { p.style.animationDelay = i * 60 + 'ms'; pieces.appendChild(p); }); ajusterPieces(); }
function piece(classe, dedans, valeur, nom) { var p = elt('<button type="button" class="piece ' + classe + '" aria-label="' + nom + '">' + dedans + '</button>'); p.dataset.v = valeur; return p; }
function pieceNombre(n) { return piece('nombre', n, n, n); }
function pieceWagon(n) { return piece('wagon', '<svg viewBox="-6 14 162 120">' + dessinWagonNum(n) + '</svg>', n, 'Wagon ' + n); }
function trouvePiece(v) { return [].filter.call(pieces.children, function (p) { return +p.dataset.v === v && !p.classList.contains('partie'); })[0]; }
function indice(v) { var p = trouvePiece(v); if (p) p.classList.add('indice'); }
function pause(ms) { J.occupe = true; apres(ms, function () { J.occupe = false; }); }      // après une erreur, un temps pour regarder l'aide : taper partout très vite ne sert à rien
function faux(p) { sons.non(); J.err++; if (p) { p.classList.remove('non'); void p.offsetWidth; p.classList.add('non'); } }
function secoue(e) { e.classList.remove('non'); void e.offsetWidth; e.classList.add('non'); }

function voler(p, cible, depuis, fin) {       // la pièce quitte le quai et rejoint sa place dans le train
  var g = J.gen, fini = function () { if (g === J.gen) fin(); };
  p.classList.add('partie');
  if (CALME.matches || !p.animate) { fini(); return; }
  var a = depuis || p.getBoundingClientRect(), b = cible.getBoundingClientRect(), v = p.cloneNode(true);
  v.className = 'piece vol'; v.style.cssText = 'position:fixed;z-index:50;margin:0;animation:none;pointer-events:none;left:' + a.left + 'px;top:' + a.top + 'px;width:' + a.width + 'px;height:' + a.height + 'px;padding:' + 8 * S + 'px;border-radius:' + 22 * S + 'px;transform-origin:0 0';
  document.body.appendChild(v);
  var an = v.animate([{ transform: 'none' }, { transform: 'translate(' + (b.left - a.left) + 'px,' + (b.top - a.top) + 'px) scale(' + b.width / a.width + ')', opacity: .9 }], { duration: 380, easing: 'cubic-bezier(.4,0,.3,1)' });
  an.onfinish = an.oncancel = function () { v.remove(); fini(); };
}
function bulle(v, txt, classe) { var old = v.querySelector('.bulle'); if (old) old.remove(); v.appendChild(elt('<span class="bulle ' + (classe || '') + '">' + txt + '</span>')); }
function oteBulles() { [].forEach.call(rame.querySelectorAll('.bulle'), function (b) { b.remove(); }); }
function defile(vehs, textes, pas, fin) {      // les bulles apparaissent wagon après wagon : c'est le comptage de b en b
  oteBulles();
  var dernier = -1; textes.forEach(function (t, i) { if (t != null) dernier = i; });
  rame.classList.toggle('serre', vehs.length > 7 && textes.some(function (t) { return String(t).length > 2; }));      // un long train et de grands nombres : des bulles plus petites
  vehs.forEach(function (v, i) { apres(i * pas, function () {
    if (textes[i] != null) bulle(v, textes[i], i === dernier ? (textes[i] === '?' ? 'q' : 'total') : '');
    v.classList.add('allume'); sons.pose(i + 1); apres(pas * .9, function () { v.classList.remove('allume'); });
  }); });
  apres(vehs.length * pas + 100, fin || function () {});
}
function etoiles(e) {
  if (CALME.matches) return;
  var r = e.getBoundingClientRect(), j = $('jeu').getBoundingClientRect(), f = $('fete');
  for (var i = 0; i < 7; i++) { var b = elt('<b>★</b>'), a = Math.random() * 6.28, d = 50 + Math.random() * 60;
    b.style.left = ((r.left + r.width / 2 - j.left) / S) + 'px'; b.style.top = ((r.top + r.height / 2 - j.top) / S) + 'px';
    b.style.setProperty('--dx', Math.cos(a) * d + 'px'); b.style.setProperty('--dy', Math.sin(a) * d + 'px'); f.appendChild(b); (function (b) { setTimeout(function () { b.remove(); }, 950); })(b); }
}

/* ───────────────────────── la carte de consigne ───────────────────────── */

function ecrire(etiq, phrase, eq, pourquoi) { $('etiq').textContent = etiq || ''; $('phrase').innerHTML = phrase || ''; $('eq').innerHTML = eq || ''; $('pourquoi').innerHTML = pourquoi || ''; }
function picto(quoi, de) {
  var c = function (n) { return '<span style="--c:' + COULEURS[(n - 1) % COULEURS.length] + '">' + n + '</span>'; }, q = '<span class="q">?</span>';
  $('phrase').innerHTML = '<span class="picto">' + (quoi === 'ordre' ? c(1) + c(2) + q : quoi === 'manque' ? c(de || 1) + q + c((de || 1) + 2) :
    '<span class="rond"></span><span class="rond"></span><span class="rond"></span><span class="rond q"></span><span class="rond q"></span>') + '</span>';
}
function majPips() { var h = ''; J.file.forEach(function (q, i) { h += '<i class="' + (i < J.qi ? 'ok' : i === J.qi ? 'la' : '') + '"></i>'; }); $('pips').innerHTML = h; }
function etiquette(q) { $('etiq').classList.toggle('revient', !!q.revient); return J.age === '7' ? (q.revient ? 'On y revient · ' : '') + etapeEnCours().titre : ''; }

/* ───────────────────────── les sortes de questions ───────────────────────── */

var TYPES = {};

// 4 ans : accrocher les wagons dans l'ordre
TYPES.ordre = function (q) {
  var liste = [loco()].concat(suite(1, q.poses).map(function (n) { return wagonNum(n); })), prochain = q.poses + 1, trou = fantome(prochain);
  liste.push(trou); montrerRame(liste, true);
  poserPieces(q.tas.map(pieceWagon)); picto('ordre');
  var rates = 0;
  J.consigne = q.poses ? 'Quel wagon vient après le ' + q.poses + '\u00a0? Touche-le\u00a0!' : 'Remets les wagons dans l’ordre. Touche le premier\u00a0!';
  J.agir = function (p, n, depuis) {
    if (n !== prochain) {       // l'aide : d'abord les points à compter dans le wagon à trouver, puis le bon wagon qui s'allume
      faux(p); trou.classList.add('aide'); rates++; pause(700);
      if (rates >= 2) { indice(prochain); dire('C’est le ' + prochain + '. Touche le wagon qui brille.'); } else dire('Ça, c’est le ' + n + '. Compte les points rouges du wagon qui manque.');
      return;
    }
    J.occupe = true; rates = 0; [].forEach.call(pieces.children, function (x) { x.classList.remove('indice'); });
    voler(p, trou, depuis, function () {
      rame.insertBefore(wagonNum(n, 'neuf'), trou); sons.pose(n); dire(String(n)); prochain++;
      if (prochain > q.a) { trou.remove(); ajusterRame(); reussi(); return; }
      trou.querySelector('svg').innerHTML = dessinFantome(prochain); trou.classList.remove('aide'); J.occupe = false; ajusterRame();
    });
  };
};

// 4 ans : trouver le wagon qui manque
TYPES.manque = function (q) {
  var trous = [], t = 0, rates = 0, mis = [];
  var de = q.de || 1;
  montrerRame([loco()].concat(suite(de, de + q.a - 1).map(function (n) { if (q.trous.indexOf(n) < 0) return wagonNum(n); var f = fantome(n); f.classList.remove('actif'); trous.push(f); return f; })), true);
  trous[0].classList.add('actif');
  poserPieces(q.choix.map(pieceWagon)); picto('manque', q.de && q.trous[0] - 1);
  J.consigne = q.trous.length > 2 ? 'Il manque trois wagons. Touche-les\u00a0!' : q.trous.length > 1 ? 'Il manque deux wagons. Touche-les\u00a0!' : 'Il manque un wagon. Touche-le\u00a0!';
  J.agir = function (p, n, depuis) {
    var ici = q.trous.indexOf(n), trou = trous[ici < 0 ? t : ici];      // deux wagons manquent : l'un ou l'autre d'abord, les deux sont justes
    if (ici < 0) {
      faux(p); trou.classList.add('aide'); rates++;
      if (rates === 1) { J.occupe = true; dire('Ça, c’est le ' + n + '. Compte les wagons depuis le début.'); var avant = [].slice.call(rame.querySelectorAll('.veh.num, .veh.fantome')).slice(0, q.trous[t] - de + 1);   // on recompte depuis 1 jusqu'au trou
        defile(avant, avant.map(function () { return null; }), 300, function () { J.occupe = false; }); }
      else { indice(q.trous[t]); dire('C’est le ' + q.trous[t] + '. Touche le wagon qui brille.'); pause(700); }
      return;
    }
    J.occupe = true; rates = 0; [].forEach.call(pieces.children, function (x) { x.classList.remove('indice'); });
    voler(p, trou, depuis, function () {
      rame.replaceChild(wagonNum(n, 'neuf'), trou); sons.pose(n); dire(String(n)); mis.push(n); while (mis.indexOf(q.trous[t]) >= 0) t++;
      if (t >= trous.length) { reussi(); return; }
      trous[t].classList.add('actif'); J.occupe = false;
    });
  };
};

// 4 ans : compléter à 5, à 6 ou à 10 en faisant monter le bon groupe d'amis
TYPES.complete = function (q) {
  var rangs = Math.ceil(q.total / 5), hv = 72 + rangs * 90, v = veh('voiture', dessinVoiture(q.total, q.la, 99), 560, hv), manque = q.total - q.la;
  montrerRame([loco(), v], true);
  var large = Math.max.apply(null, q.choix);
  poserPieces(q.choix.map(function (k) { return piece('banc', dessinBanc(k, null, large), k, k + (k > 1 ? ' amis' : ' ami')); })); picto('complete');
  J.consigne = 'Il faut ' + q.total + ' amis dans le wagon. Touche le groupe qui remplit toutes les places\u00a0!';
  var peindre = function (la, avant) { v.querySelector('svg').innerHTML = dessinVoiture(q.total, la, avant); };
  J.agir = function (p, k) {
    J.occupe = true; var montent = Math.min(k, manque);
    for (var i = 1; i <= montent; i++) (function (i) { apres((i - 1) * 190, function () { peindre(q.la + i, q.la + i - 1); sons.pose(q.la + i); }); })(i);
    apres(montent * 190 + 150, function () {
      if (k === manque) { dire('Bravo\u00a0! ' + q.la + ' et ' + k + ', ça fait ' + q.total + '\u00a0!'); reussi(1400); return; }
      faux(p); dire((k < manque ? 'Il reste des places vides\u00a0: il faut plus d’amis.' : 'Il y a trop d’amis\u00a0: il n’y a pas assez de places.') + (J.err >= 2 ? ' Touche le groupe qui brille.' : ''));
      if (k < manque) [].forEach.call(v.querySelectorAll('.fenetre.vide'), function (f) { f.classList.add('clignote'); });   // il reste des places vides
      else p.innerHTML = dessinBanc(k, k - manque, large);                                                                    // il reste des amis sur le quai
      apres(J.err >= 2 ? 2600 : 1500, function () { peindre(q.la, 99); p.innerHTML = dessinBanc(k, null, large); p.classList.add('essaye'); if (J.err >= 2) indice(manque); J.occupe = false; });
    });
  };
};

// 7 ans : a wagons de b caisses, combien en tout ?
function equation(q, rep) { return q.a + ' × ' + q.b + ' = <i>' + (rep == null ? '?' : rep) + '</i>'; }
function wagonsCharges() { return [].slice.call(rame.querySelectorAll('.veh.plat')); }
function cumul(q, jusque) { return suite(1, q.a).map(function (i) { return i <= jusque ? i * q.b : '?'; }); }
function demanderTotal(q) {
  var rates = 0;
  poserPieces(q.choix.map(pieceNombre));
  J.agir = function (p, n) {
    var ws = wagonsCharges();
    if (q.b <= 12) ws.forEach(function (w) { w.classList.add('ouvert'); });
    if (n !== q.rep) {
      faux(p); p.classList.add('essaye'); p.disabled = true; J.occupe = true; rates++;
      // l'aide : on compte de b en b au-dessus des wagons ; au deuxième essai raté, jusqu'au bout
      var tout = rates >= 2 || q.a === 1;
      $('pourquoi').textContent = 'On compte de ' + q.b + ' en ' + q.b + '.';
      defile(ws, tout ? cumul(q, q.a) : cumul(q, q.a - 1), 380, function () { if (tout) indice(q.rep); J.occupe = false; });
      return;
    }
    J.occupe = true; p.classList.add('juste'); [].forEach.call(pieces.children, function (x) { x.classList.remove('indice'); });
    $('eq').innerHTML = equation(q, q.rep);
    if (q.a <= 6 && q.a > 1) $('pourquoi').textContent = suite(1, q.a).map(function () { return q.b; }).join(' + ') + ' = ' + q.rep;
    defile(ws, cumul(q, q.a), Math.max(120, 230 - q.a * 10), reussi);
  };
}
TYPES.fois = function (q) {
  montrerRame([loco()].concat(suite(1, q.a).map(function (i) { return plat(q.b, q.ferme, 250 + i * 110); })), true);
  ecrire(etiquette(q), '<b>' + q.a + '</b> wagon' + (q.a > 1 ? 's' : '') + ' de <b>' + q.b + '</b> caisses', equation(q));
  J.consigne = q.a + ' wagons de ' + q.b + ' caisses. Combien de caisses en tout\u00a0?';
  demanderTotal(q);
};
TYPES.charge = function (q) {
  var j = 0;
  montrerRame([loco()].concat(suite(1, q.a).map(function () { return plat(0); })), true);
  ecrire(etiquette(q), 'Charge <b>' + q.a + '</b> wagons de <b>' + q.b + '</b> caisses', '', 'Le même paquet dans chaque wagon.');
  J.consigne = 'Charge ' + q.a + ' wagons de ' + q.b + ' caisses\u00a0: le même paquet dans chaque wagon.';
  poserPieces(q.paquets.map(function (k) { return piece('paquet', dessinPaquet(k), k, 'Paquet de ' + k + (k > 1 ? ' caisses' : ' caisse')); }));
  J.agir = function (p, k) {
    var w = wagonsCharges()[j], tas = w.querySelector('.tas');
    tas.innerHTML = caisses(k, 75, 88, 116, 32, 0); sons.pose(j + 3); J.occupe = true;
    if (k === q.b) {
      j++; bulle(w, q.b);
      if (j < q.a) { J.occupe = false; return; }
      apres(650, function () { oteBulles(); ecrire(etiquette(q), '<b>' + q.a + '</b> wagons de <b>' + q.b + '</b> caisses\u00a0: combien en tout\u00a0?', equation(q));
        J.consigne = q.a + ' wagons de ' + q.b + ' caisses. Combien de caisses en tout\u00a0?'; dire('Combien de caisses en tout\u00a0?'); demanderTotal(q); J.occupe = false; });
      return;
    }
    bulle(w, k + ' ≠ ' + q.b, 'q'); $('pourquoi').textContent = 'Ce paquet a ' + k + (k > 1 ? ' caisses' : ' caisse') + '\u00a0: il en faut ' + q.b + '.';
    apres(500, function () { faux(p); secoue(w); });
    apres(1300, function () { [].forEach.call(tas.children, function (c) { c.classList.add('part'); }); });
    apres(1700, function () { tas.innerHTML = ''; oteBulles(); if (j) wagonsCharges().slice(0, j).forEach(function (x) { bulle(x, q.b); }); if (J.err >= 2) indice(q.b); J.occupe = false; });
  };
};

// 7 ans : dizaines et unités
function tableau(d, u, cibleD, cibleU) {
  return '<span class="du"><span id="caseD"><small>dizaines</small><b>' + d + (cibleD != null ? '<em> → ' + cibleD + '</em>' : '') + '</b></span><span id="caseU"><small>unités</small><b>' + u + (cibleU != null ? '<em> → ' + cibleU + '</em>' : '') + '</b></span></span>';
}
function rameNombre(d, u, neuf, delai) {
  var l = [loco()];
  for (var i = 0; i < d; i++) { var w = plat(10, 0, delai == null ? -1e4 : delai + i * 90); w.classList.add('dix'); if (neuf === 'd' && i === d - 1) w.classList.add('neuf'); l.push(w); }
  var un = veh('plat unites', dessinPlat(u, 0, delai == null ? -1e4 : delai + d * 90)); l.push(un);
  return l;
}
TYPES.compose = function (q) {
  var d = 0, u = 0, D0 = Math.floor(q.n / 10), U0 = q.n % 10, aide = false;
  var peindre = function (neuf) {
    montrerRame(rameNombre(d, u, neuf));
    [].forEach.call(rame.querySelectorAll('.plat'), function (w) {       // ce qui est chargé peut être enlevé : un rond « − » le montre
      if (!w.classList.contains('dix') && !u) return;
      w.classList.add('touche'); w.appendChild(elt('<span class="moins">−</span>')); });
    if (neuf === 'u') { var cs = rame.querySelectorAll('.unites .caisse'); if (cs.length) cs[cs.length - 1].style.animationDelay = '0ms'; }
    $('eq').innerHTML = tableau(d, u, aide && d !== D0 ? D0 : null, aide && u !== U0 ? U0 : null);
  };
  ecrire(etiquette(q), 'Charge <b>' + q.n + '</b> caisses', '', 'Un wagon plein = 10 caisses');
  J.consigne = 'Charge ' + q.n + ' caisses, avec des wagons de dix et des caisses toutes seules. S’il y en a trop, touche un wagon pour en enlever. Puis appuie sur Départ.';
  peindre();
  poserPieces([
    piece('outil', '<svg viewBox="-6 14 162 120">' + dessinPlat(10, 0, -1e4) + '</svg><b>+</b>', 10, 'Ajouter un wagon de 10 caisses'),
    piece('outil', '<svg viewBox="0 0 162 120"><g transform="translate(34 14) scale(2.3)">' + caisses(1, 20, 40, 120, 40, -1e4) + '</g></svg><b>+</b>', 1, 'Ajouter une caisse'),
    piece('depart', '<svg viewBox="0 0 40 40"><path d="M9 36V5" stroke="#fff" stroke-width="4" stroke-linecap="round"/><path d="M11 6h22l-6 8 6 8H11z" fill="#fff"/></svg>Départ', 0, 'Départ\u00a0: vérifier le chargement')
  ]);
  J.agir = function (p, v) {
    if (v === 10) { if (d < 9) { d++; sons.pose(d); peindre('d'); } else secoue(p); return; }
    if (v === 1) {
      if (u < 9) { u++; sons.clic(); peindre('u'); }
      else if (d < 9) { u = 0; d++; sons.echange(); peindre('d'); $('pourquoi').textContent = '10 caisses = 1 wagon plein\u00a0!'; }   // dix unités deviennent une dizaine
      else secoue(p);
      return;
    }
    if (10 * d + u === q.n) {
      J.occupe = true; $('eq').innerHTML = tableau(d, u) + ' = <i>' + q.n + '</i>'; $('caseD').classList.add('ok'); $('caseU').classList.add('ok');
      $('pourquoi').textContent = D0 + ' dizaine' + (D0 > 1 ? 's' : '') + ' et ' + U0 + ' unité' + (U0 > 1 ? 's' : '');
      [].forEach.call(rame.querySelectorAll('.moins'), function (m) { m.parentNode.classList.remove('touche'); m.remove(); });
      var ws = wagonsCharges(); defile(ws, suite(1, D0).map(function (i) { return i * 10; }).concat([U0 ? q.n : null]), 190, reussi);
      return;
    }
    faux(p); aide = J.err >= 2; $('eq').innerHTML = tableau(d, u, aide && d !== D0 ? D0 : null, aide && u !== U0 ? U0 : null);
    if (d !== D0) secoue($('caseD')); if (u !== U0) secoue($('caseU'));
    $('pourquoi').textContent = d !== D0 ? 'Regarde le chiffre des dizaines\u00a0: ' + D0 + (D0 > 1 ? ' wagons pleins.' : ' wagon plein.') + (d > D0 ? ' Touche un wagon pour l’enlever.' : '') :
      'Regarde le chiffre des unités\u00a0: ' + (U0 ? U0 + ' caisse' + (U0 > 1 ? 's' : '') + ' en plus.' : '0, pas de caisse en plus.') + (u > U0 ? ' Touche le dernier wagon pour enlever une caisse.' : '');
  };
  J.toucheWagon = function (w) {
    if (w.classList.contains('dix')) { if (d > 0) { d--; sons.clic(); peindre(); } }
    else if (u > 0) { u--; sons.clic(); peindre(); }
  };
};
TYPES.lis = function (q) {
  montrerRame(rameNombre(q.d, q.u, null, 300), true);
  ecrire(etiquette(q), 'Combien de caisses dans le train\u00a0?', '<i>?</i>', 'Un wagon plein = 10 caisses');
  J.consigne = 'Combien de caisses dans le train\u00a0? Un wagon plein, c’est dix caisses.';
  poserPieces(q.choix.map(pieceNombre));
  var textes = suite(1, q.d).map(function (i) { return i * 10; });
  J.agir = function (p, n) {
    var ws = wagonsCharges();
    if (n !== q.rep) {
      faux(p); p.classList.add('essaye'); p.disabled = true; J.occupe = true;
      $('eq').innerHTML = tableau(q.d, q.u); $('pourquoi').textContent = 'On compte les wagons pleins de 10 en 10, puis les caisses.';
      var tout = J.err >= 2, aide = textes.slice();
      if (!q.u && !tout) aide[aide.length - 1] = '?';        // pas de caisse seule : on s'arrête avant le dernier wagon plein, sans donner la réponse
      defile(ws, aide.concat([q.u ? (tout ? q.rep : '+ ' + q.u) : null]), 360, function () { if (tout) indice(q.rep); J.occupe = false; });
      return;
    }
    J.occupe = true; p.classList.add('juste'); [].forEach.call(pieces.children, function (x) { x.classList.remove('indice'); });
    $('eq').innerHTML = tableau(q.d, q.u) + ' = <i>' + q.rep + '</i>'; $('pourquoi').textContent = q.d + ' dizaine' + (q.d > 1 ? 's' : '') + ' et ' + q.u + ' unité' + (q.u > 1 ? 's' : '');
    defile(ws, textes.concat([q.u ? q.rep : null]), 180, reussi);
  };
};

// Pour les grands (un joueur de 9 ans et plus). Toutes ces questions marchent pareil : quatre réponses, et une aide qui compte
// au-dessus des wagons, une fois jusqu'à l'avant-dernier, puis jusqu'au bout.
function nb(x) { return String(x).replace('.', ','); }
function pieceMot(n, m) { var p = piece('nombre', m, n, m); if (String(m).length > 2) p.classList.add(String(m).length > 3 ? 'long' : 'trois'); return p; }
function demander(q, o) {      // o : wagons() (à compter), textes, aide, juste, egal(rep), mot(n)
  var rates = 0, mot = o.mot || function (n) { return n; };
  poserPieces(q.choix.map(function (n) { return pieceMot(n, mot(n)); }));
  J.agir = function (p, n) {
    var ws = o.wagons(), t = o.textes, tout, i;
    if (n !== q.rep) {
      faux(p); p.classList.add('essaye'); p.disabled = true; J.occupe = true; rates++; tout = rates >= 2;
      $('pourquoi').textContent = o.aide;
      defile(ws, tout ? t : t.map(function (x, i) { return i === t.length - 1 || o.cache ? '?' : x; }), 420, function () { if (tout) indice(q.rep); J.occupe = false; });
      return;
    }
    J.occupe = true; p.classList.add('juste'); [].forEach.call(pieces.children, function (x) { x.classList.remove('indice'); });
    $('eq').innerHTML = o.egal('<i>' + mot(q.rep) + '</i>'); $('pourquoi').textContent = o.juste;
    defile(ws, t, Math.max(120, 230 - ws.length * 10), function () { reussi(600); });
  };
}
TYPES.combien = function (q) {      // n caisses, b par wagon : combien de wagons ? (le dernier peut n'être pas plein)
  var w1 = plat(q.b, 1), trou = veh('fantome actif', dessinFantome(1).replace(/<text[\s\S]*?<\/text>/, '')), poses = null, textes = suite(1, q.rep).map(function (i) { return Math.min(q.n, i * q.b); }), reste = q.n - (q.rep - 1) * q.b;
  bulle(trou, '?', 'q'); montrerRame([loco(), w1, trou], true);
  ecrire(etiquette(q), '<b>' + q.n + '</b> caisses, <b>' + q.b + '</b> au plus par wagon', 'Combien de wagons\u00a0?', q.n % q.b ? 'On emporte toutes les caisses.' : '');
  J.consigne = 'Il y a ' + q.n + ' caisses à emporter. Un wagon porte ' + q.b + ' caisses au plus. Combien de wagons faut-il, au moins\u00a0?';
  demander(q, {
    wagons: function () {      // l'aide accroche les wagons un à un ; le dernier porte ce qui reste
      if (!poses) { poses = suite(1, q.rep).map(function (i) { return plat(i === q.rep ? reste : q.b, 1); }); montrerRame([loco()].concat(poses), true); }
      return poses;
    },
    textes: textes, aide: 'On accroche des wagons de ' + q.b + ' jusqu’à ' + q.n + '.',
    egal: function (r) { return r + ' ' + (q.rep > 1 ? 'wagons' : 'wagon'); },
    juste: q.n % q.b ? (q.rep - 1) + ' × ' + q.b + ' = ' + (q.rep - 1) * q.b + ', et encore un wagon pour ' + (reste > 1 ? 'les ' + reste + ' dernières' : 'la dernière') + '.' : q.rep + ' × ' + q.b + ' = ' + q.n
  });
};
TYPES.deux = function (q) {        // a wagons de b et c wagons de d
  var ws = suite(1, q.a + q.c).map(function (i) { var v = plat(i <= q.a ? q.b : q.d, 1); if (i > q.a) v.classList.add('autre'); return v; }), x = q.a * q.b, y = q.c * q.d;
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), '<b>' + q.a + '</b> wagons de <b>' + q.b + '</b> et <b>' + q.c + '</b> wagons de <b>' + q.d + '</b>', q.a + ' × ' + q.b + ' + ' + q.c + ' × ' + q.d + ' = <i>?</i>');
  J.consigne = q.a + ' wagons de ' + q.b + ' caisses, et ' + q.c + ' wagons de ' + q.d + ' caisses. Combien de caisses en tout\u00a0?';
  demander(q, { wagons: function () { return ws; }, textes: suite(1, q.a + q.c).map(function (i) { return i <= q.a ? i * q.b : x + (i - q.a) * q.d; }),
    aide: 'D’abord ' + q.a + ' × ' + q.b + ' = ' + x + '. Puis ' + q.c + ' × ' + q.d + '.', egal: function (r) { return q.a + ' × ' + q.b + ' + ' + q.c + ' × ' + q.d + ' = ' + r; }, juste: x + ' + ' + y + ' = ' + q.rep });
};
TYPES.part = function (q) {        // une fraction (ou un pourcentage) d'un train de wagons pareils
  var u = q.n / q.den, ws = suite(1, q.den).map(function (i) { var v = plat('?', 1); if (i <= q.k) v.classList.add('autre'); return v; }), f = q.pct ? q.k * 10 + '\u00a0%' : q.k + '/' + q.den;
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), q.den + ' wagons pareils, <b>' + q.n + '</b> caisses en tout', '<b>' + f + '</b> de ' + q.n + ' = <i>?</i>', q.pct ? '10\u00a0% du train, c’est un wagon sur dix.' : 'Les wagons orange\u00a0: ' + q.k + ' sur ' + q.den + '.');
  J.consigne = q.den + ' wagons pareils portent ' + q.n + ' caisses en tout. Combien de caisses dans ' + (q.pct ? q.k * 10 + ' pour cent du train\u00a0?' : q.k + ' wagons\u00a0?');
  demander(q, { wagons: function () { return ws.slice(0, q.k); }, textes: suite(1, q.k).map(function (i) { return i * u; }), aide: 'Un wagon\u00a0: ' + q.n + ' ÷ ' + q.den + ' = ' + u + ' caisses.',
    egal: function (r) { return '<b>' + f + '</b> de ' + q.n + ' = ' + r; }, juste: q.n + ' ÷ ' + q.den + ' = ' + u + ', et ' + q.k + ' × ' + u + ' = ' + q.rep });
};
function heure(h, m) { return h + '\u00a0h' + (m ? '\u00a0' + (m < 10 ? '0' : '') + m : ''); }
TYPES.duree = function (q) {       // de telle heure à telle heure, combien de minutes ? On s'arrête aux heures rondes.
  var fin = q.h * 60 + q.m + q.d, bouts = [], t = q.h * 60 + q.m, ws, cu = 0, a = heure(q.h, q.m), b = heure(Math.floor(fin / 60), fin % 60);
  while (t < fin) { var v = Math.min(fin, (Math.floor(t / 60) + 1) * 60); bouts.push(v - t); t = v; }
  ws = bouts.map(function () { return plat('?', 1); }); montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), 'Départ <b>' + a + '</b>, arrivée <b>' + b + '</b>', 'Combien de minutes\u00a0?');
  J.consigne = 'Le train part à ' + a + ' et arrive à ' + b + '. Combien de minutes dure le voyage\u00a0?';
  demander(q, { wagons: function () { return ws; }, textes: bouts.map(function (x) { cu += x; return cu; }), aide: 'De ' + a + ' à ' + heure(q.h + 1, 0) + '\u00a0: ' + bouts[0] + ' minutes. Et après\u00a0?',
    egal: function (r) { return r + ' minutes'; }, juste: bouts.join(' + ') + ' = ' + q.d + (q.d > 60 ? ', c’est ' + heure(Math.floor(q.d / 60), q.d % 60) : '') + '.' });
};
TYPES.tonnes = function (q) {      // des nombres à virgule (gardés en dixièmes)
  var mot = function (x) { return nb(x / 10); }, ws = suite(1, q.a).map(function () { return plat(mot(q.b), 1); });
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), '<b>' + q.a + '</b> wagons de <b>' + mot(q.b) + '</b> tonne' + (q.b >= 20 ? 's' : ''), q.a + ' × ' + mot(q.b) + ' = <i>?</i>');
  J.consigne = q.a + ' wagons de ' + mot(q.b) + ' tonne' + (q.b >= 20 ? 's' : '') + ' chacun. Combien de tonnes en tout\u00a0?';
  demander(q, { mot: mot, wagons: function () { return ws; }, textes: suite(1, q.a).map(function (i) { return mot(i * q.b); }), aide: q.a + ' × ' + Math.floor(q.b / 10) + ', puis ' + q.a + ' × 0,' + q.b % 10 + '.',
    egal: function (r) { return q.a + ' × ' + mot(q.b) + ' = ' + r; }, juste: q.a * Math.floor(q.b / 10) + ' + ' + mot(q.a * (q.b % 10)) + ' = ' + mot(q.rep) });
};
TYPES.vitesse = function (q) {     // tant de kilomètres en une heure : un wagon par demi-heure
  var ws = suite(1, q.demis).map(function () { return plat('½\u00a0h', 1); }), h = Math.floor(q.demis / 2), d = heure(h, q.demis % 2 ? 30 : 0), m = q.v / 2;
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), '<b>' + q.v + ' km</b> en une heure', 'En ' + d + '\u00a0:\u00a0<i>?</i> km', 'Un wagon = une demi-heure.');
  J.consigne = 'Le train fait ' + q.v + ' kilomètres en une heure. Combien de kilomètres en ' + d + '\u00a0?';
  demander(q, { wagons: function () { return ws; }, textes: suite(1, q.demis).map(function (i) { return i * m; }), aide: 'En une demi-heure, il fait ' + m + ' km.',
    egal: function (r) { return 'En ' + d + '\u00a0: ' + r + ' km'; }, juste: q.demis % 2 ? (h > 1 ? h + ' × ' + q.v + ' + ' : q.v + ' + ') + m + ' = ' + q.rep : h + ' × ' + q.v + ' = ' + q.rep });
};


// Les sortes venues avec les six étapes (ticket K52) ; même façon de répondre et d'aider que ci-dessus.
function bond(a, b, s) {       // le premier pas d'une addition ou d'une soustraction de tête
  var u = a % 10, v = b % 10, op = s > 0 ? ' + ' : ' − ', n = s > 0 ? 10 - u : u, gros = b >= 10 ? b - v : 0;
  if (a < 10 && b < 10 && a + s * b <= 10) return s > 0 ? 'Pars de ' + Math.max(a, b) + ', et compte encore ' + Math.min(a, b) + '.' : 'Pars de ' + a + ', et recule de ' + b + '.';
  if (gros && v) return 'D’abord ' + a + op + gros + ' = ' + (a + s * gros) + '. Et après\u00a0?';
  if (!gros && u && n < b) return 'D’abord ' + a + op + n + ' = ' + (a + s * n) + '. Et après\u00a0?';
  return s > 0 ? 'Pars de ' + a + ', et ajoute ' + b + '.' : 'Pars de ' + a + ', et enlève ' + b + '.';
}
TYPES.ajoute = function (q) {      // deux wagons ensemble, ou un chargement dont on enlève des caisses
  var op = q.s > 0 ? ' + ' : ' − ', petit = q.a <= 10 && q.b <= 10, ws = q.s > 0 ? [plat(q.a, petit ? 0 : 1, 250), plat(q.b, petit ? 0 : 1, 360)] : q.a <= 10 ? [plat(q.a, 0, 250)] : q.a <= 20 ? [plat(10, 0, 250), plat(q.a - 10, 0, 360)] : [plat(q.a, 1)];
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), q.s > 0 ? '<b>' + q.a + '</b> caisses, et encore <b>' + q.b + '</b>' : '<b>' + q.a + '</b> caisses, on en enlève <b>' + q.b + '</b>', q.a + op + q.b + ' = <i>?</i>');
  J.consigne = q.s > 0 ? 'Il y a ' + q.a + ' caisses dans un wagon, et ' + q.b + ' dans l’autre. Combien de caisses en tout\u00a0?' : 'Le train porte ' + q.a + ' caisses. On en enlève ' + q.b + '. Combien en reste-t-il\u00a0?';
  demander(q, { wagons: function () { return ws; }, textes: q.s > 0 ? [q.a, q.rep] : ws.length > 1 ? [null, q.rep] : [q.rep], aide: bond(q.a, q.b, q.s), egal: function (r) { return q.a + op + q.b + ' = ' + r; }, juste: q.s > 0 ? '' : q.rep + ' + ' + q.b + ' = ' + q.a });
};
TYPES.cent = function (q) {        // des wagons de cent, de dix, et des caisses seules
  var ws = suite(1, q.c).map(function () { var v = plat(100, 1); v.classList.add('autre'); return v; }).concat(suite(1, q.d).map(function (i) { return plat(10, 0, 250 + i * 60); }), q.u ? [plat(q.u, 0, 600)] : []), cu = 0;
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), 'Combien de caisses dans le train\u00a0?', '<i>?</i>', 'Un wagon orange = 100 caisses. Un wagon ouvert plein = 10 caisses.');
  J.consigne = 'Combien de caisses dans le train\u00a0? Un wagon orange porte cent caisses, un wagon ouvert plein en porte dix.';
  demander(q, { wagons: function () { return ws; }, textes: ws.map(function (w, i) { return cu += i < q.c ? 100 : i < q.c + q.d ? 10 : q.u; }), aide: 'De 100 en 100, de 10 en 10, puis une par une.', egal: function (r) { return r + ' caisses'; }, juste: q.c * 100 + ' + ' + q.d * 10 + ' + ' + q.u + ' = ' + q.rep });
};
TYPES.partage = function (q) {     // n caisses, a wagons pareils : combien dans chacun ?
  var ws = suite(1, q.a).map(function () { return plat('?', 1); });
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), '<b>' + q.n + '</b> caisses dans <b>' + q.a + '</b> wagons pareils', q.n + ' ÷ ' + q.a + ' = <i>?</i>');
  J.consigne = 'On partage ' + q.n + ' caisses entre ' + q.a + ' wagons, pareil dans chacun. Combien de caisses dans un wagon\u00a0?';
  demander(q, { wagons: function () { return ws; }, textes: suite(1, q.a).map(function (i) { return i * q.rep; }), cache: true, aide: 'Cherche dans la table de ' + q.a + '\u00a0: ' + q.a + ' × ? = ' + q.n + '.', egal: function (r) { return q.n + ' ÷ ' + q.a + ' = ' + r; }, juste: q.a + ' × ' + q.rep + ' = ' + q.n });
};
TYPES.poids = function (q) {       // des tonnes à virgule, gardées en dixièmes ou en centièmes (r)
  var mot = function (x) { return nb(x / q.r); }, op = q.s > 0 ? ' + ' : ' − ', ws = q.s > 0 ? [plat(mot(q.a), 1), plat(mot(q.b), 1)] : [plat(mot(q.a), 1)], e = q.b - q.b % q.r, x = q.a + q.s * e;
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), q.s > 0 ? 'Un wagon de <b>' + mot(q.a) + '\u00a0t</b>, un autre de <b>' + mot(q.b) + '\u00a0t</b>' : 'Un wagon de <b>' + mot(q.a) + '\u00a0t</b>, on enlève <b>' + mot(q.b) + '\u00a0t</b>', mot(q.a) + op + mot(q.b) + ' = <i>?</i>', 't = tonne');
  J.consigne = q.s > 0 ? 'Un wagon pèse ' + mot(q.a) + ' tonnes, l’autre ' + mot(q.b) + '. Combien de tonnes en tout\u00a0?' : 'Le wagon porte ' + mot(q.a) + ' tonnes. On en enlève ' + mot(q.b) + '. Combien de tonnes reste-t-il\u00a0?';
  demander(q, { mot: mot, wagons: function () { return ws; }, textes: q.s > 0 ? [mot(q.a), mot(q.rep)] : [mot(q.rep)], aide: e && e !== q.b ? 'D’abord ' + mot(q.a) + op + mot(e) + ' = ' + mot(x) + '. Et après\u00a0?' : 'Les unités avec les unités, les dixièmes avec les dixièmes.',
    egal: function (r) { return mot(q.a) + op + mot(q.b) + ' = ' + r; }, juste: q.s > 0 ? '' : mot(q.rep) + ' + ' + mot(q.b) + ' = ' + mot(q.a) });
};
TYPES.heures = function (q) {      // toujours la même vitesse : un wagon par heure
  var ws = suite(1, q.h).map(function () { return plat('1\u00a0h', 1); }), d = heure(q.h, 0);
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), '<b>' + q.v + ' km</b> en une heure', 'En ' + d + '\u00a0:\u00a0<i>?</i> km', 'Un wagon = une heure.');
  J.consigne = 'Le train fait ' + q.v + ' kilomètres en une heure. Combien de kilomètres en ' + d + '\u00a0?';
  demander(q, { wagons: function () { return ws; }, textes: suite(1, q.h).map(function (i) { return i * q.v; }), aide: q.h > 2 ? 'En 2 heures, il fait ' + q.v + ' + ' + q.v + ' = ' + 2 * q.v + ' km.' : 'La deuxième heure, il fait encore ' + q.v + ' km.', egal: function (r) { return 'En ' + d + '\u00a0: ' + r + ' km'; }, juste: q.h + ' × ' + q.v + ' = ' + q.rep });
};
TYPES.etapes = function (q) {      // on descend, puis on monte : deux calculs à la suite (r : 1, ou 10 pour des tonnes à virgule)
  var mot = function (x) { return nb(x / q.r); }, t = q.r > 1, ws = [plat(mot(q.n), 1), plat('−' + mot(q.m), 1), plat('+' + mot(q.p), 1)], x = q.n - q.m; ws[2].classList.add('autre');
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), t ? '<b>' + mot(q.n) + '\u00a0t</b>. On enlève <b>' + mot(q.m) + '\u00a0t</b>, on ajoute <b>' + mot(q.p) + '\u00a0t</b>' : '<b>' + q.n + '</b> voyageurs. <b>' + q.m + '</b> descendent, <b>' + q.p + '</b> montent', mot(q.n) + ' − ' + mot(q.m) + ' + ' + mot(q.p) + ' = <i>?</i>');
  J.consigne = t ? 'Le train porte ' + mot(q.n) + ' tonnes. On enlève ' + mot(q.m) + ' tonnes, puis on ajoute ' + mot(q.p) + ' tonnes. Combien porte-t-il maintenant\u00a0?' : 'Il y a ' + q.n + ' voyageurs dans le train. À la gare, ' + q.m + ' descendent et ' + q.p + ' montent. Combien sont-ils maintenant\u00a0?';
  demander(q, { mot: mot, wagons: function () { return ws; }, textes: [mot(q.n), mot(x), mot(q.rep)], aide: 'D’abord ' + mot(q.n) + ' − ' + mot(q.m) + ' = ' + mot(x) + '. Et après\u00a0?', egal: function (r) { return mot(q.n) + ' − ' + mot(q.m) + ' + ' + mot(q.p) + ' = ' + r; }, juste: mot(x) + ' + ' + mot(q.p) + ' = ' + mot(q.rep) });
};
TYPES.billets = function (q) {     // k billets coûtent p euros : et m billets ? On passe par le prix d'un seul.
  var u = q.p / q.k, ws = suite(1, q.m).map(function () { return plat('?', 1); });
  montrerRame([loco()].concat(ws), true);
  ecrire(etiquette(q), '<b>' + q.k + '</b> billets coutent <b>' + q.p + '\u00a0€</b>', q.m + ' billets\u00a0:\u00a0<i>?</i>\u00a0€', 'Un wagon = un billet.');
  J.consigne = q.k + ' billets coutent ' + q.p + ' euros. Combien coutent ' + q.m + ' billets\u00a0?';
  demander(q, { wagons: function () { return ws; }, textes: suite(1, q.m).map(function (i) { return i * u; }), aide: 'Un seul billet\u00a0: ' + q.p + ' ÷ ' + q.k + ' = ' + u + '\u00a0€.', egal: function (r) { return q.m + ' billets\u00a0: ' + r + '\u00a0€'; }, juste: q.m + ' × ' + u + ' = ' + q.rep });
};

/* ───────────────────────── le fil du voyage ───────────────────────── */

function alleger(q) {      // à 3 ans : deux réponses au lieu de trois
  var d = joueur() && JR.difficulte(), bonne = q.t === 'complete' ? [q.total - q.la] : q.trous;
  if (d && d < 4 && q.choix && q.choix.length > bonne.length + 1 && (q.t === 'complete' || q.t === 'manque')) { var non = melange(q.choix.filter(function (x) { return bonne.indexOf(x) < 0; })); q.choix = bonne.concat(non[0]); }
  return q;
}
function varier(q) {       // d'une partie à l'autre, les réponses ne sont pas rangées au même endroit (les nombres, eux, viennent tels quels de calculs.js)
  alleger(q); if (q.choix) q.choix = melange(q.choix);
  if (q.paquets) q.paquets = melange(q.paquets);
  if (q.tas && q.tas.length > 1) do { q.tas = melange(q.tas); } while (q.tas.every(function (x, i) { return x === q.poses + 1 + i; }));
  return q;
}
function meme(q) { return JSON.stringify([q.t, q.a, q.b, q.poses, q.trous, q.total, q.la, q.n, q.d, q.u, q.ferme, q.de, q.s, q.r, q.p, q.c, q.k, q.den, q.h, q.m, q.v, q.demis]); }      // la même question, quel que soit l'ordre des réponses
function tirer(pool, nb) {
  var vus = {}, t = [];
  melange(pool).forEach(function (q) { var c = meme(q); if (!vus[c] && t.length < nb) { vus[c] = 1; t.push(varier(copie(q))); } });
  return t;
}
function preparerEtape(seule) {
  var e = etapeEnCours();
  J.file = seule == null ? tirer(e.pool, e.nb) : [varier(copie(e.pool[seule]))];
  garder();
  J.revoir.splice(0).forEach(function (q) { q.revient = true; J.file.push(q); });     // les calculs ratés à la gare d'avant reviennent ici, en fin d'étape
  J.qi = 0; carte.hidden = false; corps.classList.remove('voyage');
  [].forEach.call($('ligne').children, function (li, i) { li.classList.toggle('ici', i === J.etape); });
  poser();
}
function poser() {
  var q = J.q = J.file[J.qi]; J.err = 0; J.toucheWagon = null; J.occupe = false;
  ecrire(etiquette(q)); majPips();
  TYPES[q.t](q);
  if (J.v.m <= 2) dire(J.consigne);      // jusqu'à la deuxième étape, la question est dite : on ne lit pas encore bien
}
// Le voyage en cours est gardé dans le navigateur (l'âge et la gare) : après un rechargement, on peut le continuer.
function garder() { try { if (J.etape > 0) localStorage.setItem('train-voyage', JSON.stringify({ age: J.age, etape: J.etape, m: J.v.m, rangs: J.v.rangs, vus: 1 })); } catch (e) { /* pas de mémoire : on repartira du début */ } }
function oublier() { try { localStorage.removeItem('train-voyage'); } catch (e) { /* rien à oublier */ } }
function garde() {
  try { var v = JSON.parse(localStorage.getItem('train-voyage') || 'null');
    if (v && (v.age === '4' || v.age === '7') && v.etape === Math.floor(v.etape) && v.etape >= 1 && v.etape <= 9) {
      var n = SUITES[v.age].length, d = v.debut, bons = Array.isArray(v.rangs) && v.rangs.length === 10 && v.rangs.every(function (x) { return x === Math.floor(x) && x >= 0 && x < n; });
      if (!bons) { if (d !== Math.floor(d) || d < 0 || d > 18) d = BASE[v.age]; if (v.age === '4') d = Math.min(d, 8); v.rangs = suite(d, d + 9); v.m = v.age === '4' ? 0 : d < 1 ? 2 : d < 6 ? 3 : d < 9 ? 4 : 5; }      // un voyage gardé avant les six étapes : il se finit tel quel
      if (!(v.m === Math.floor(v.m) && v.m >= 0 && v.m <= 5) || (v.m === 0) !== (v.age === '4')) v.m = v.age === '4' ? 0 : 2;
      return v; }      // même si l'enfant a changé de niveau en route : un voyage commencé se finit
  } catch (e) { /* illisible : comme s'il n'y avait rien */ }
  return null;
}
function reussi(plus) {      // « plus » : le temps d'entendre une phrase un peu longue
  var q = J.q; J.occupe = true; if (joueur()) JR.resultat(J.err <= (q.t === 'ordre' ? 1 : 0)); sons.oui(); etoiles(rame.lastElementChild);
  // une question ratée revient un peu plus tard : à la gare suivante (au plus deux fois à 7 ans, une fois à 4 ans) ;
  // pour les wagons à ranger, il faut s'être trompé au moins trois fois
  if (J.err > (q.t === 'ordre' ? 2 : 0) && (q.retours || 0) < (J.age === '7' ? 2 : 1)) { var c = copie(q); c.retours = (q.retours || 0) + 1; delete c.revient; J.revoir.push(c); }
  J.qi++; majPips();
  apres((J.age === '7' ? 1700 : 1300) + (plus && !muet && window.speechSynthesis ? plus : 0), function () {
    if (J.qi < J.file.length) { poser(); return; }
    if (J.etape === 9 && J.revoir.length) { J.revoir.splice(0).forEach(function (r) { r.revient = true; J.file.push(r); }); poser(); return; }   // dernière gare : on les revoit avant de partir
    depart();
  });
}
function fumer() { var f = rame.querySelector('.fumee'); if (!f || CALME.matches) return; var i = document.createElement('i'); i.style.setProperty('--fx', (30 + Math.random() * 60) + 'px'); f.appendChild(i); setTimeout(function () { i.remove(); }, 1500); }
function depart() {
  J.occupe = true; carte.hidden = true; corps.classList.add('voyage'); oteBulles();
  [].forEach.call(rame.querySelectorAll('.fantome'), function (f) { f.remove(); });
  sons.sifflet(); fumer();
  var de = J.etape * D, vers = de + D;
  apres(120, function () { voirTranches(vers); });       // le bout de pays qui arrive est préparé pendant le coup de sifflet, pas pendant que ça roule
  apres(750, function () {
    var t0 = null, duree = CALME.matches ? 700 : 4300, g = J.gen, n = 0;
    if (CALME.matches) { decor.style.opacity = 0; apres(350, function () { cam = vers; placerPays(); decor.style.opacity = 1; }); apres(duree, function () { arrivee(J.etape + 1); }); return; }
    rame.classList.add('roule'); corps.classList.add('roule');      // pendant que ça roule, le décor ne s'anime plus (drapeaux, moulin, nuages) : tout l'effort va au défilement
    tchous = setInterval(function () { if (document.hidden) return; sons.tchou(n++ % 2 === 0); if (n % 2) fumer(); }, 210);
    var pas = function (t) {
      if (g !== J.gen) return;
      if (t0 === null) t0 = t;
      var x = Math.min(1, (t - t0) / duree), e = x < .5 ? 4 * x * x * x : 1 - Math.pow(-2 * x + 2, 3) / 2;
      cam = de + D * e; placerPays();
      if (x < 1) requestAnimationFrame(pas); else { clearInterval(tchous); rame.classList.remove('roule'); corps.classList.remove('roule'); arrivee(J.etape + 1); }
    };
    requestAnimationFrame(pas);
  });
}
function confettis(n) {
  if (CALME.matches) return;
  var f = $('fete'), co = ['#e2533b', '#f5b93a', '#3f79c4', '#3fa37a', '#b05cc0', '#fff6e3'];
  for (var i = 0; i < n; i++) { var c = document.createElement('i');
    c.style.left = Math.random() * 100 + '%'; c.style.background = co[i % 6]; c.style.animationDuration = (1.6 + Math.random() * 1.6) + 's'; c.style.animationDelay = Math.random() * .8 + 's';
    c.style.setProperty('--dx', (Math.random() * 240 - 120) + 'px'); c.style.setProperty('--r', (Math.random() * 900 - 450) + 'deg'); f.appendChild(c);
    (function (c) { setTimeout(function () { c.remove(); }, 4200); })(c); }
}
function arrivee(i) {
  var g = GARES[i], li = $('ligne').children[i - 1], timbre = $('timbre'), gare = $('gare' + i);
  cam = i * D; placerPays();
  if (PLAN) { if (!PLAN.direct()) trouvees(J.v); PLAN.noter('jeu-train', J.age, J.v.rangs[i - 1], 0); }
  sons.sifflet(); apres(500, function () { sons.fanfare(); dire(g.nom + '\u00a0!'); });
  if (gare) gare.classList.add('fete-gare'); confettis(i === 10 ? 60 : 32);
  timbre.className = ''; timbre.style.transform = ''; timbre.firstElementChild.innerHTML = medaillon(i); timbre.lastElementChild.innerHTML = '<span>' + g.nom + '</span>'; timbre.hidden = false;
  apres(2500, function () {                    // le trésor de la gare rejoint sa place sur la ligne
    var a = timbre.getBoundingClientRect(), b = li.getBoundingClientRect();
    timbre.classList.add('file'); timbre.style.transform = 'translate(' + ((b.left + b.width / 2 - a.left) / S) + 'px,' + ((b.top + b.height / 2 - a.top) / S + 4) + 'px) scale(.18)';
    apres(520, function () { li.classList.add('vu'); sons.pose(i + 4); });
  });
  apres(3300, function () {
    timbre.hidden = true; if (gare) gare.classList.remove('fete-gare');
    if (i === 10) { var m = reste(J.v); if (m < 0) { fin(); return; } J.etape = m; if (m) garder(); else oublier(); voirPlan(J.v); return; }
    J.etape = i; preparerEtape();
  });
}
function fin() {
  var h = '', adr = '';
  corps.dataset.ecran = 'fin'; corps.classList.remove('voyage'); oublier();
  for (var i = 1; i <= 10; i++) h += '<li style="animation-delay:' + i * 90 + 'ms">' + medaillon(i) + GARES[i].nom.replace(/^Gare (du|de la|des) /, function (m, a) { return ({ du: 'Le ', 'de la': 'La ', des: 'Les ' })[a]; }) + '</li>';
  $('pays').innerHTML = h;
  // un paquet de cartes par voyage terminé, une seule fois par jour et par âge ; sans ../cartes/paquet.js le jeu se passe de cadeau
  try { var j = new Date(), jour = j.getFullYear() + '-' + (j.getMonth() + 1) + '-' + j.getDate();
    if (window.Paquet && typeof window.Paquet.donner === 'function') adr = window.Paquet.donner(J.age, 'train-voyage-' + J.age + '-' + jour) || '';
  } catch (e) { adr = ''; }
  $('cadeau').hidden = !adr; if (adr) $('paquet').href = adr;
  $('suivant').hidden = J.v.m > 4;
  $('final').hidden = false; if ($('gare10')) $('gare10').classList.add('fete-gare');
  sons.fanfare(); confettis(60); apres(1800, function () { confettis(40); });
  J.consigne = 'Terminus\u00a0! Bravo, tu as découvert tout le pays.' + (adr ? ' Touche le bouton jaune pour ouvrir ton paquet de cartes.' : ' Touche le bouton bleu pour refaire le voyage.');
  dire(J.consigne);
}
/* Le plan du voyage (../joueurs/plan.js) : les dix gares, leur trésor et ce qu'on y compte. Les gares réussies sont notées par leur rang dans SUITES, pour qu'un voyage qui
 * commence plus loin les retrouve. Le voyage finit quand les dix gares sont réussies. */
var PLAN = window.PlanDuJeu;
function memes(a, b) { return a.age === b.age && a.rangs.join() === b.rangs.join(); }
function trouvees(w) {      // les gares déjà réussies de ce voyage, de 0 à 9
  if (!PLAN) return suite(0, J.etape - 1);
  var v = garde(), i; if (v && !v.vus && memes(v, w)) for (i = 0; i < v.etape; i++) PLAN.noter('jeu-train', w.age, w.rangs[i], 0);      // un voyage gardé avant le plan
  return PLAN.faits('jeu-train', w.age, 0).map(function (k) { return w.rangs.indexOf(k); }).filter(function (k) { return k >= 0; });
}
function reste(w) { return PLAN && !PLAN.direct() ? PLAN.manque(trouvees(w), 10) : -1; }
function nomEtape(e) { var q = e.pool[e.pool.length - 1], n = q.total || q.a; return e.titre || (q.t === 'ordre' ? 'Ranger de 1 à ' + n : q.t === 'manque' ? 'Le wagon perdu, jusqu’à ' + n : 'Compléter à ' + n); }
function voirPlan(w) {
  toutArreter(); var v = garde(), l = trouvees(w), mot = 'Voici le voyage. Touche une gare\u00a0: celle qui brille est la prochaine.', prochaine = PLAN.manque(l, 10);
  if (v && memes(v, w) && l.indexOf(v.etape) < 0) prochaine = v.etape;
  PLAN.ouvrir({ titre: 'Le plan du voyage', phrase: mot, fond: 'linear-gradient(#1f6f86,#2f7f58)', faits: l, suite: prochaine,
    series: suite(0, 5).map(function (m) { return { nom: m ? String(m) : '★', ici: m === w.m, ouvrir: function () { voirPlan(voyage(m)); } }; }),
    missions: suite(0, 9).map(function (i) { return { nom: nomEtape(SUITES[w.age][w.rangs[i]]), quoi: 'vers la ' + GARES[i + 1].nom.replace('Gare', 'gare'), image: medaillon(i + 1).replace('<svg ', '<svg class="c" ') }; }),
    choisir: function (i) { demarrer(w, i); }, retour: accueil });
  if (w.m <= 2) dire(mot);
}
function demarrer(w, etape) {
  toutArreter(); var age = w.age;
  J.age = age; J.v = w; J.etape = etape || 0; J.revoir = []; cam = J.etape * D; placerPays();
  corps.dataset.age = age; corps.dataset.ecran = 'jeu';
  $('accueil').hidden = true; $('final').hidden = true; $('maison').hidden = false;
  var l = trouvees(J.v); [].forEach.call($('ligne').children, function (li, i) { li.classList.toggle('vu', i < J.etape && l.indexOf(i) >= 0); });
  [].forEach.call(decor.querySelectorAll('.fete-gare'), function (x) { x.classList.remove('fete-gare'); });
  audio(); sons.sifflet();
  preparerEtape();
}
function accueil() {
  toutArreter();
  corps.dataset.ecran = 'titre'; cam = 0; placerPays();
  $('accueil').hidden = false; $('final').hidden = true; carte.hidden = true; $('maison').hidden = true; pieces.innerHTML = '';
  var v = garde(), b = $('reprendre');
  b.hidden = !v;
  if (v) { b.firstElementChild.innerHTML = medaillon(v.etape); b.lastElementChild.innerHTML = 'Continuer le voyage<small>' + (v.m ? 'Étape ' + v.m + ' · ' : '★ · ') + GARES[v.etape].nom + '</small>'; }
  montrerRame([loco(), wagonNum(1), wagonNum(2), wagonNum(3)]);
}

/* ───────────────────────── les gestes ───────────────────────── */

var dernierLacher = 0;
function jouer(p, depuis) {
  if (J.occupe || !J.agir || p.disabled || p.classList.contains('partie')) return;
  audio(); p.classList.remove('indice');
  J.agir(p, +p.dataset.v, depuis);
}
pieces.addEventListener('pointerdown', function (e) {
  var p = e.target.closest('.piece'); if (!p || J.occupe || p.disabled || (e.button && e.pointerType === 'mouse')) return;
  if (prise && prise.bouge) return;        // un deuxième doigt pendant qu'une pièce est tenue : on l'ignore
  prise = { p: p, x: e.clientX, y: e.clientY, bouge: false, id: e.pointerId };
});
window.addEventListener('pointermove', function (e) {
  if (!prise || e.pointerId !== prise.id) return;
  var dx = e.clientX - prise.x, dy = e.clientY - prise.y;
  if (!prise.bouge && dx * dx + dy * dy > 144) { prise.bouge = true; prise.p.classList.add('prise'); corps.classList.add('glisse'); try { prise.p.setPointerCapture(prise.id); } catch (er) { /* tant pis */ } }
  if (prise.bouge) prise.p.style.transform = 'translate(' + dx / S + 'px,' + dy / S + 'px) scale(1.06)';
});
function lacher(e) {
  if (!prise || e.pointerId !== prise.id) return;
  var p = prise.p, bouge = prise.bouge; prise = null;
  if (!bouge) {      // un simple appui : on répond dès que le doigt se lève, sans attendre le « click » du navigateur (qui sera ignoré)
    if (e.type === 'pointerup' && p.contains(document.elementFromPoint(e.clientX, e.clientY))) { dernierLacher = Date.now(); jouer(p); }
    return;
  }
  var r = p.getBoundingClientRect(), haut = e.clientY < pieces.getBoundingClientRect().top + 24 * S;
  p.classList.remove('prise'); corps.classList.remove('glisse'); p.style.transform = ''; dernierLacher = Date.now();
  if (haut && e.type === 'pointerup') jouer(p, r);       // lâchée sur le train : même effet qu'un appui
}
window.addEventListener('pointerup', lacher); window.addEventListener('pointercancel', lacher);
pieces.addEventListener('click', function (e) { var p = e.target.closest('.piece'); if (p && Date.now() - dernierLacher > 350) jouer(p); });
rame.addEventListener('click', function (e) { var w = e.target.closest('.veh.touche'); if (w && J.toucheWagon && !J.occupe) J.toucheWagon(w); });

$('redire').addEventListener('click', function () { audio(); dire(J.consigne); });
$('redire-fin').addEventListener('click', function () { audio(); dire(J.consigne); });
$('maison').addEventListener('click', function () { if (PLAN && !PLAN.direct() && corps.dataset.ecran === 'jeu') { carte.hidden = true; voirPlan(J.v); } else accueil(); });
$('rejouer').addEventListener('click', function () { demarrer(J.v); });
$('suivant').addEventListener('click', function () { var w = voyage(Math.min(5, J.v.m + 1)); if (PLAN && !PLAN.direct()) voirPlan(w); else demarrer(w); });
$('changer').addEventListener('click', accueil);
$('reprendre').addEventListener('click', function () { var v = garde(); if (v) demarrer({ m: v.m, age: v.age, rangs: v.rangs }, v.etape); else accueil(); });
[].forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { if (PLAN && !PLAN.direct()) { audio(); var g = garde(); voirPlan(g && g.age === b.dataset.age && g.m >= marche0(g.age) ? { m: g.m, age: g.age, rangs: g.rangs } : voyage(marche0(b.dataset.age))); } else demarrer(voyage(marche0(b.dataset.age))); }); });
function majSon() { $('son').setAttribute('aria-pressed', muet ? 'true' : 'false'); $('son').setAttribute('aria-label', muet ? 'Remettre le son' : 'Couper le son'); }
$('son').addEventListener('click', function () {
  muet = !muet; majSon();
  try { localStorage.setItem('train-muet', muet ? '1' : '0'); } catch (e) { /* pas de mémoire */ }
  if (muet) { if (window.speechSynthesis) speechSynthesis.cancel(); } else { audio(); sons.clic(); }
});

/* ───────────────────────── au départ ───────────────────────── */

construireDecor();
if (joueur()) { $('maison').setAttribute('aria-label', 'Revenir à l’accueil'); $('changer').textContent = 'Accueil';
  var m7 = marche0('7'); if (m7 > 1) document.querySelector('.age[data-age="7"] .quoi').textContent = m7 > 2 ? 'Tables, partages, horaires et grands convois' : 'Groupes égaux, tables et dizaines'; }
var h = ''; for (var i = 1; i <= 10; i++) h += '<li title="' + GARES[i].nom + '">' + medaillon(i) + '</li>';
$('ligne').innerHTML = h;
document.querySelector('[data-dessin="4"]').innerHTML = '<svg viewBox="0 0 500 134"><g transform="translate(10 2)">' + dessinLoco() + '</g><g transform="translate(184 2)">' + dessinWagonNum(1) + '</g><g transform="translate(338 2)">' + dessinWagonNum(2) + '</g></svg>';
document.querySelector('[data-dessin="7"]').innerHTML = '<svg viewBox="0 0 500 134"><g transform="translate(10 2)">' + dessinLoco() + '</g><g transform="translate(184 2)">' + dessinPlat(4, 0, -1e4) + '</g><g transform="translate(338 2)">' + dessinPlat(4, 0, -1e4) + '</g></svg>';
majSon(); accueil(); taille();
window.addEventListener('resize', taille);
if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
window.addEventListener('pagehide', function () { if (window.speechSynthesis) speechSynthesis.cancel(); });
document.addEventListener('visibilitychange', function () {      // onglet caché : plus de voix ni de sons
  if (!document.hidden) return;
  if (window.speechSynthesis) speechSynthesis.cancel();
  if (ctx && ctx.state === 'running' && ctx.suspend) ctx.suspend();
});
setInterval(function () { if (document.hidden) return; if (corps.dataset.ecran !== 'jeu' || !rame.classList.contains('roule')) fumer(); }, 1700);

// pour les essais automatiques (aucune donnée ne sort de la page)
window.__train = { etat: J, voyage: voyage, marche0: marche0, demarrer: demarrer, aller: function (etape, seule) { toutArreter(); if (PLAN) suite(0, etape - 1).forEach(function (i) { PLAN.noter('jeu-train', J.age, J.v.rangs[i], 0); }); J.etape = etape; J.revoir = []; cam = etape * D; placerPays(); [].forEach.call($('ligne').children, function (li, i) { li.classList.toggle('vu', i < etape); }); preparerEtape(seule); } };
})();
