/* Le pays des émotions — les habitants.
   Six petits personnages en papier découpé. Chacun peut montrer toutes les émotions : c'est le visage (yeux, paupières,
   sourcils, bouche) et le corps (bras, oreilles, posture) qui changent, jamais la couleur du personnage. */
(function () {
'use strict';
var ENCRE = '#3d3357', n = 0;

var QUI = {
  pilou: { nom: 'Pilou', g: 'm', c: '#ffb88c', f: '#e98a5c', v: '#ffe2cc', o: 'feuille' },
  mina:  { nom: 'Mina',  g: 'f', c: '#c9b8f7', f: '#9984dc', v: '#ece5ff', o: 'antenne' },
  bao:   { nom: 'Bao',   g: 'm', c: '#8adbc6', f: '#4eb29b', v: '#d6f6ec', o: 'rond' },
  zelie: { nom: 'Zélie', g: 'f', c: '#ffdc7a', f: '#e6ae32', v: '#fff4cf', o: 'touffe' },
  nour:  { nom: 'Nour',  g: 'f', c: '#ffa6ba', f: '#e8708c', v: '#ffdde5', o: 'pointe' },
  tom:   { nom: 'Tom',   g: 'm', c: '#97caf6', f: '#5b99d4', v: '#dceeff', o: 'boucle' }
};

/* Les expressions. y : yeux, s : sourcils, b : bouche, bras, or : oreilles (degrés, + = tombantes), x : petits signes autour. */
var EMO = {
  calme:      { y: {}, s: { c: 5 }, b: { t: 'petit' }, bras: 'bas' },
  neutre:     { y: {}, s: { c: 2 }, b: { t: 'plat' }, bras: 'bas' },
  repos:      { y: { arc: 'bas' }, s: { c: 5, y: -2 }, b: { t: 'sourire', s: .8 }, bras: 'bas', x: ['joues'] },

  joie1:      { y: {}, s: { a: -3, c: 6 }, b: { t: 'sourire' }, bras: 'bas', x: ['joues'] },
  joie:       { y: { bas: .24 }, s: { y: -3, a: -5, c: 7 }, b: { t: 'grand' }, bras: 'haut', x: ['joues'], or: -6 },
  joie3:      { y: { arc: 'haut' }, s: { y: -6, a: -6, c: 8 }, b: { t: 'rire' }, bras: 'haut', x: ['joues', 'etoiles'], or: -10 },

  tristesse1: { y: { lid: [.1, .36], dy: 4 }, s: { a: -14, c: 3 }, b: { t: 'moue' }, bras: 'bas', or: 20 },
  tristesse:  { y: { lid: [.1, .5], dy: 4, larme: 1 }, s: { a: -25, y: 1, c: 3 }, b: { t: 'triste' }, bras: 'bas', or: 40, corps: 'scale(1.02,.97)' },
  tristesse3: { y: { arc: 'pleur', larme: 2 }, s: { a: -30, y: 3, c: 2 }, b: { t: 'pleure' }, bras: 'bas', or: 55, corps: 'scale(1.03,.95)' },

  colere1:    { y: { lid: [.36, .04] }, s: { a: 15, y: 6, c: 1 }, b: { t: 'serre' }, bras: 'croise' },
  colere:     { y: { lid: [.55, .04], pr: 6.4 }, s: { a: 27, y: 9, c: 1 }, b: { t: 'dents' }, bras: 'poings', x: ['vapeur'], or: -4 },
  colere3:    { y: { lid: [.62, .04], pr: 6 }, s: { a: 33, y: 11, c: 0 }, b: { t: 'crie' }, bras: 'haut', x: ['vapeur', 'rouge'], or: -8 },

  peur:       { y: { rx: 15, ry: 19, pr: 4 }, s: { a: -18, y: -9, c: 5 }, b: { t: 'peur' }, bras: 'bouche', x: ['frisson', 'goutte'], or: 26, corps: 'scale(.96,.98)' },
  peur3:      { y: { rx: 16, ry: 20.5, pr: 3.4 }, s: { a: -24, y: -11, c: 5 }, b: { t: 'peur', s: 1.2 }, bras: 'bouche', x: ['frisson', 'goutte', 'goutte2'], or: 34, corps: 'scale(.94,.96)' },

  surprise:   { y: { rx: 15.5, ry: 19.5, pr: 6.4 }, s: { y: -15, c: 10 }, b: { t: 'o' }, bras: 'ecarte', x: ['traits'], or: -12 },
  degout:     { y: { lid: [.42, .42], bas: .18, dx: 5, pr: 6.4 }, s: { a: [22, -6], y: [7, -5], c: 2 }, b: { t: 'beurk' }, bras: 'recule', x: ['nez'], corps: 'rotate(7)' },

  fier:       { y: { arc: 'haut' }, s: { y: -5, a: -2, c: 7 }, b: { t: 'coin' }, bras: 'hanches', x: ['etoiles', 'joues'], or: -8, corps: 'rotate(-3) scale(1,1.03)' },
  jaloux:     { y: { lid: [.5, .22], dx: -7, dy: 1, pr: 6.4 }, s: { a: 17, y: 7, c: 1 }, b: { t: 'pince' }, bras: 'croise' },
  decu:       { y: { lid: [.3, .3], dy: 5 }, s: { a: -12, y: 2, c: 2 }, b: { t: 'moue' }, bras: 'bas', or: 28, x: ['soupir'], corps: 'scale(1,.97)' },
  gene:       { y: { dx: 6, dy: 3, lid: [.14, .14] }, s: { a: -12, y: -2, c: 4 }, b: { t: 'gene' }, bras: 'gratte', x: ['rouge', 'goutte'] },
  inquiet:    { y: { dx: -4, dy: -2, pr: 6 }, s: { a: -21, y: -3, c: 3 }, b: { t: 'ondule', s: .78 }, bras: 'joint', or: 14 },
  soulage:    { y: { arc: 'bas' }, s: { a: -8, y: -4, c: 5 }, b: { t: 'ouf' }, bras: 'coeur', x: ['ouf', 'joues'] }
};
EMO.joie2 = EMO.joie; EMO.tristesse2 = EMO.tristesse; EMO.colere2 = EMO.colere; EMO.peur1 = EMO.inquiet; EMO.peur2 = EMO.peur;

function f(v) { return Math.round(v * 10) / 10; }

function oeil(cote, y) {
  var cx = cote * 29, cy = -22;
  if (y.arc === 'haut') return '<path class="trait" d="M' + (cx - 12) + ',' + (cy + 5) + ' Q' + cx + ',' + (cy - 13) + ' ' + (cx + 12) + ',' + (cy + 5) + '"/>';
  if (y.arc === 'bas') return '<path class="trait" d="M' + (cx - 12) + ',' + (cy - 2) + ' Q' + cx + ',' + (cy + 11) + ' ' + (cx + 12) + ',' + (cy - 2) + '"/>';
  if (y.arc === 'pleur') return '<path class="trait" d="M' + (cx - cote * 11) + ',' + (cy - 5) + ' Q' + (cx + cote * 2) + ',' + (cy - 8) + ' ' + (cx + cote * 13) + ',' + (cy + 5) + '"/>';
  var rx = y.rx || 13, ry = y.ry || 15.5, id = 'pe' + (++n), lid = y.lid || [0, 0];
  var xi = cx - cote * (rx + 2), xe = cx + cote * (rx + 2);
  var yi = cy - ry - 2 + lid[0] * 2 * ry + (lid[0] ? 2 : 0), ye = cy - ry - 2 + lid[1] * 2 * ry + (lid[1] ? 2 : 0);
  var bas = cy + ry + 2 - (y.bas || 0) * 2 * ry, kb = y.bas ? 6 : 0;
  var h = '<clipPath id="' + id + '"><path d="M' + f(xi) + ',' + f(yi) + ' L' + f(xe) + ',' + f(ye) + ' L' + f(xe) + ',' + f(bas) + ' Q' + cx + ',' + f(bas - kb) + ' ' + f(xi) + ',' + f(bas) + 'Z"/></clipPath>' +
    '<clipPath id="' + id + 'e"><ellipse cx="' + cx + '" cy="' + cy + '" rx="' + rx + '" ry="' + ry + '"/></clipPath>';
  var px = cx + (y.dx || 0), py = cy + (y.dy || 0), pr = y.pr || 7.6;
  h += '<g clip-path="url(#' + id + ')"><ellipse class="blanc" cx="' + cx + '" cy="' + cy + '" rx="' + rx + '" ry="' + ry + '"/>' +
    '<g clip-path="url(#' + id + 'e)"><circle class="pupille" cx="' + px + '" cy="' + py + '" r="' + pr + '"/><circle fill="#fff" cx="' + f(px - pr * .32) + '" cy="' + f(py - pr * .36) + '" r="' + f(pr * .32) + '"/></g>' +
    '<ellipse class="bord" cx="' + cx + '" cy="' + cy + '" rx="' + rx + '" ry="' + ry + '"/></g>';
  h += '<g clip-path="url(#' + id + 'e)">';
  if (lid[0] || lid[1]) h += '<path class="trait" d="M' + f(xi) + ',' + f(yi) + ' L' + f(xe) + ',' + f(ye) + '"/>';
  if (y.bas) h += '<path class="trait fin" d="M' + f(xe) + ',' + f(bas) + ' Q' + cx + ',' + f(bas - kb) + ' ' + f(xi) + ',' + f(bas) + '"/>';
  return h + '</g>';
}
function larme(cote, y) {
  var x = cote * 29 + cote * 10, y0 = y.arc ? -12 : -4;
  return '<path class="larme" style="animation-delay:' + (cote > 0 ? 0 : .9) + 's" d="M' + x + ',' + y0 + ' q-6,10 0,14 q6,-4 0,-14z"/>';
}
function yeux(y) {
  var h = oeil(-1, y) + oeil(1, y);
  if (y.larme) h += larme(1, y);
  if (y.larme > 1) h += larme(-1, y);
  return h;
}
function sourcils(s) {
  var h = '', k, cote, a, y, c = s.c == null ? 4 : s.c;
  for (k = 0; k < 2; k++) {
    cote = k ? 1 : -1;
    a = s.a == null ? 0 : (s.a.length ? s.a[k] : s.a); y = s.y == null ? 0 : (s.y.length ? s.y[k] : s.y);
    h += '<path class="trait gras" transform="translate(' + cote * 29 + ',' + (-50 + y) + ') rotate(' + (-cote * a) + ')" d="M-13,0 Q0,' + (-c * 1.6) + ' 13,0"/>';
  }
  return h;
}
var BOUCHES = {
  sourire: '<path class="trait" d="M-17,-4 Q0,14 17,-4"/>',
  petit: '<path class="trait" d="M-11,-2 Q0,8 11,-2"/>',
  grand: '<path class="gueule" d="M-24,-8 Q0,-2 24,-8 Q24,21 0,21 Q-24,21 -24,-8Z"/><path class="langue" d="M-13,14.5 Q0,4 13,14.5 Q7,19.5 0,19.5 Q-7,19.5 -13,14.5Z"/>',
  rire: '<g transform="scale(1.22)"><path class="gueule" d="M-24,-9 Q0,-3 24,-9 Q25,22 0,22 Q-25,22 -24,-9Z"/><path fill="#fff" d="M-21,-7 Q0,-1.5 21,-7 L20,-1.5 Q0,3.5 -20,-1.5Z"/><path class="langue" d="M-13,15.5 Q0,6 13,15.5 Q7,20.5 0,20.5 Q-7,20.5 -13,15.5Z"/></g>',
  triste: '<path class="trait" d="M-15,8 Q0,-8 15,8"/>',
  moue: '<path class="trait" d="M-10,4 Q0,-4 10,4"/>',
  pleure: '<path class="gueule" d="M-17,13 Q-19,-9 0,-9 Q19,-9 17,13 Q0,3 -17,13Z"/>',
  plat: '<path class="trait" d="M-12,0 H12"/>',
  o: '<ellipse class="gueule" rx="9" ry="12.5"/>',
  dents: '<path class="ratelier" d="M-21,11 Q-25,-10 0,-10 Q25,-10 21,11 Q0,3 -21,11Z"/><path class="trait fin" d="M-22.5,0 Q0,-6 22.5,0 M-11,-8.5 V5 M0,-10 V3.5 M11,-8.5 V5"/>',
  serre: '<path class="trait gras" d="M-14,5 Q0,-5 14,5"/>',
  crie: '<path class="gueule" d="M-21,15 Q-28,-13 0,-13 Q28,-13 21,15 Q0,7 -21,15Z"/><path fill="#fff" d="M-19,-7 Q0,-13.5 19,-7 L18,-2 Q0,-7 -18,-2Z"/><path class="langue" d="M-11,9.5 Q0,1 11,9.5 Q0,6.5 -11,9.5Z"/>',
  ondule: '<path class="trait" d="M-18,0 q4.5,-7 9,0 t9,0 t9,0 t9,0"/>',
  peur: '<path class="ratelier" d="M-17,-7 Q0,-11 17,-7 Q21,4 15,10 Q0,14 -15,10 Q-21,4 -17,-7Z"/><path class="trait fin" d="M-18,2 l6,-3.4 6,3.4 6,-3.4 6,3.4 6,-3.4 6,3.4"/>',
  beurk: '<path class="trait" d="M-22,-3 Q-11,-12 0,-3 Q11,6 22,-5"/><path class="langue bordee" d="M-8,-2 Q-13,25 3,26 Q19,26 14,5Z"/><path class="trait fin" d="M3,7 V18"/>',
  coin: '<path class="trait" d="M-15,-3 Q3,13 18,-8"/><path class="trait fin" d="M15,-12 q5,2 5,7"/>',
  gene: '<path class="trait" d="M-13,1 q4.3,6 8.6,0 t8.6,0 t8.6,0"/>',
  pince: '<path class="trait" d="M-12,4 Q-2,-4 13,-1"/><path class="trait fin" d="M11,-5 q4,3 3,8"/>',
  ouf: '<path class="gueule" d="M-10,-4 Q0,-1 10,-4 Q9,9 0,9 Q-9,9 -10,-4Z"/>'
};
function bouche(b) { return '<g transform="translate(' + (b.dx || 0) + ',' + (22 + (b.dy || 0)) + ') scale(' + (b.s || 1) + ')">' + BOUCHES[b.t] + '</g>'; }

/* Les bras : [épaule, coude, main] pour le bras de droite ; celui de gauche est son reflet, sauf indication. */
var BRAS = {
  bas:     { d: [68, 8, 92, 34, 84, 60] },
  haut:    { d: [66, -8, 104, -34, 98, -78] },
  ecarte:  { d: [68, 0, 106, -2, 114, -34] },
  hanches: { d: [66, -4, 116, 22, 74, 46] },
  poings:  { d: [68, 4, 102, 26, 98, 60], poing: 1 },
  bouche:  { d: [70, 26, 76, 60, 37, 47], devant: 1 },
  croise:  { d: [72, 30, 56, 74, -22, 60], g: [-72, 30, -56, 80, 22, 69], devant: 1 },
  recule:  { d: [72, 34, 40, 84, -50, 70], g: [-64, 4, -108, 2, -122, -30], devant: 1 },
  dos:     { d: [68, 8, 88, 26, 72, 44], sansMain: 1 },
  gratte:  { d: [64, -8, 116, -50, 66, -80], g: [-68, 8, -88, 26, -72, 44] },
  coeur:   { d: [68, 8, 92, 34, 84, 60], g: [-70, 18, -64, 62, -14, 52], devant: 1 },
  joint:   { d: [70, 24, 64, 66, 11, 58], devant: 1 }
};
function unBras(p, q, pose, gauche) {
  var h = '<path class="bras" stroke="' + q.f + '" d="M' + p[0] + ',' + p[1] + ' Q' + p[2] + ',' + p[3] + ' ' + p[4] + ',' + p[5] + '"/>';
  if (!(pose.sansMain || (gauche && pose === BRAS.gratte))) h += '<circle fill="' + q.f + '" cx="' + p[4] + '" cy="' + p[5] + '" r="' + (pose.poing ? 12 : 10.5) + '"/>';
  return h;
}
function bras(nom, q, devant) {
  var pose = BRAS[nom] || BRAS.bas, d = pose.d, g = pose.g || [-d[0], d[1], -d[2], d[3], -d[4], d[5]], h = '';
  // un bras est « devant » s'il passe sur le ventre ; sinon il sort de derrière le corps
  var gDevant = pose.devant && (pose.g ? Math.abs(g[4]) < 60 : true), dDevant = pose.devant && Math.abs(d[4]) < 60;
  if (!!gDevant === !!devant) h += unBras(g, q, pose, true);
  if (!!dDevant === !!devant) h += unBras(d, q, pose, false);
  return h;
}
function oreilles(q, a) {
  a = a || 0; var h = '', k, c;
  for (k = 0; k < 2; k++) {
    c = k ? 1 : -1;
    if (q.o === 'feuille') h += '<g transform="translate(' + c * 36 + ',-70) rotate(' + c * (20 + a) + ')"><path fill="' + q.f + '" d="M0,6 C-17,-10 -15,-38 0,-52 C15,-38 17,-10 0,6Z"/><path stroke="' + q.c + '" stroke-width="3" stroke-linecap="round" fill="none" d="M0,-8 V-36"/></g>';
    else if (q.o === 'antenne') h += '<g transform="translate(' + c * 22 + ',-78) rotate(' + c * (12 + a * 1.2) + ')"><path stroke="' + q.f + '" stroke-width="5.5" stroke-linecap="round" fill="none" d="M0,4 Q' + c * 7 + ',-20 0,-38"/><circle fill="' + q.f + '" cy="-40" r="8.5"/></g>';
    else if (q.o === 'rond') h += '<g transform="translate(' + c * (52 + a * .12) + ',' + (-64 + a * .3) + ')"><circle fill="' + q.f + '" r="21"/><circle fill="' + q.v + '" r="10.5"/></g>';
    else if (q.o === 'pointe') h += '<g transform="translate(' + c * 42 + ',-64) rotate(' + c * (10 + a) + ')"><path fill="' + q.f + '" d="M-18,6 Q-6,-34 3,-42 Q15,-20 18,6Z"/><path fill="' + q.v + '" d="M-8,2 Q-2,-20 3,-27 Q8,-14 9,2Z"/></g>';
  }
  if (q.o === 'touffe') for (k = -1; k < 2; k++) h += '<g transform="translate(' + k * 9 + ',-80) rotate(' + k * (26 + a * .9) + ')"><path fill="' + q.f + '" d="M0,6 C-10,-6 -9,-26 0,' + (k ? -32 : -40) + ' C9,-26 10,-6 0,6Z"/></g>';
  if (q.o === 'boucle') h += '<g transform="translate(0,-80) rotate(' + a * .9 + ')"><path stroke="' + q.f + '" stroke-width="7" stroke-linecap="round" fill="none" d="M0,4 C-6,-22 20,-34 21,-15 C21,-3 6,-6 9,-16"/></g>';
  return h;
}
var EXTRAS = {
  joues: '<ellipse class="joue" cx="-51" cy="3" rx="11" ry="7"/><ellipse class="joue" cx="51" cy="3" rx="11" ry="7"/>',
  rouge: '<ellipse class="joue fort" cx="-50" cy="3" rx="15" ry="10"/><ellipse class="joue fort" cx="50" cy="3" rx="15" ry="10"/>',
  nez: '<path class="trait fin" d="M-6,-13 l5,4 M6,-13 l-5,4 M-4,-5 h8"/>',
  goutte: '<path class="goutte" d="M61,-66 q-8,12 0,17 q8,-5 0,-17z"/>',
  goutte2: '<path class="goutte" d="M-63,-58 q-7,10 0,15 q7,-5 0,-15z"/>'
};
var AUTOUR = {
  vapeur: '<g class="vapeur"><g transform="translate(-84,-82)"><path d="M-12,6 a8,8 0 0 1 3,-15 a10,10 0 0 1 18,0 a8,8 0 0 1 3,15z"/></g><g transform="translate(86,-90) scale(.85)"><path d="M-12,6 a8,8 0 0 1 3,-15 a10,10 0 0 1 18,0 a8,8 0 0 1 3,15z"/></g></g>',
  frisson: '<g class="frisson"><path d="M-100,-30 q-7,8 0,16 t0,16 t0,16"/><path d="M100,-30 q7,8 0,16 t0,16 t0,16"/><path d="M-112,-10 q-6,7 0,14 t0,14"/><path d="M112,-10 q6,7 0,14 t0,14"/></g>',
  traits: '<g class="traits"><path d="M0,-112 V-128 M-26,-106 L-36,-120 M26,-106 L36,-120"/></g>',
  etoiles: '<g class="etoiles"><path transform="translate(-92,-74)" d="M0-14l4 10 10 4-10 4-4 10-4-10-10-4 10-4z"/><path transform="translate(96,-52) scale(.7)" d="M0-14l4 10 10 4-10 4-4 10-4-10-10-4 10-4z"/><path transform="translate(-104,-22) scale(.5)" d="M0-14l4 10 10 4-10 4-4 10-4-10-10-4 10-4z"/></g>',
  ouf: '<g class="souffle"><path d="M44,34 a7,7 0 0 1 4,-13 a9,9 0 0 1 16,0 a7,7 0 0 1 3,13z"/><path d="M76,22 a5,5 0 0 1 3,-9 a6,6 0 0 1 11,0 a5,5 0 0 1 2,9z"/></g>',
  soupir: '<g class="souffle"><path d="M40,40 a6,6 0 0 1 3,-11 a8,8 0 0 1 14,0 a6,6 0 0 1 3,11z"/></g>'
};

/* Le visage seul : sert au personnage entier et aux boutons de la fabrique de visages. */
function visage(spec) {
  var x = (spec.x || []), h = '';
  x.forEach(function (k) { if (EXTRAS[k]) h += EXTRAS[k]; });
  if (spec.y) h += '<g class="p-yeux' + (spec.y.arc ? '' : ' cligne') + '">' + yeux(spec.y) + '</g>';
  if (spec.s) h += sourcils(spec.s);
  if (spec.b) h += bouche(spec.b);
  return h;
}

/* Un personnage. qui : clé de QUI ; emo : clé de EMO ou une expression composée ; o : { masque, tete, sansAnim, classe } */
function perso(qui, emo, o) {
  o = o || {};
  var q = QUI[qui] || QUI.pilou, nomEmo = typeof emo === 'string' ? emo : (o.anim || 'calme'), e = typeof emo === 'string' ? (EMO[emo] || EMO.calme) : emo;
  var autour = '', dedans;
  (e.x || []).forEach(function (k) { if (AUTOUR[k] && !o.tete && !o.masque) autour += AUTOUR[k]; });
  var face = o.masque ? '<circle cx="0" cy="-12" r="40" fill="#fff" opacity=".85"/><text class="mystere" x="0" y="8">?</text>' : visage(e);
  var pose = o.masque ? 'bas' : e.bras;
  dedans = oreilles(q, o.masque ? 0 : e.or) +
    (o.tete ? '' : '<ellipse fill="' + q.f + '" cx="-30" cy="90" rx="21" ry="11"/><ellipse fill="' + q.f + '" cx="30" cy="90" rx="21" ry="11"/>' + bras(pose, q, false)) +
    '<path fill="' + q.c + '" d="M0,-86 C54,-86 80,-40 80,10 C80,62 47,90 0,90 C-47,90 -80,62 -80,10 C-80,-40 -54,-86 0,-86Z"/>' +
    '<ellipse fill="' + q.v + '" cx="0" cy="58" rx="40" ry="26"/>' +
    '<g class="p-visage">' + face + '</g>' + (o.tete ? '' : bras(pose, q, true));
  var vb = o.tete ? '-88 -104 176 176' : '-130 -136 260 244';
  return '<svg class="perso e-' + nomEmo.replace(/\d$/, '') + (o.sansAnim ? ' fige' : '') + (o.classe ? ' ' + o.classe : '') + '" viewBox="' + vb + '" aria-hidden="true" focusable="false">' +
    (o.tete ? '' : '<ellipse cx="0" cy="100" rx="62" ry="8" fill="' + ENCRE + '" opacity=".1"/>') +
    '<g class="p-tout">' + autour + '<g' + (e.corps && !o.masque && !o.tete ? ' transform="translate(0,90) ' + e.corps + ' translate(0,-90)"' : '') + '>' + dedans + '</g></g></svg>';
}
/* Un morceau de visage sur un rond de peau, pour les boutons de la fabrique. quoi : 'y', 's' ou 'b'. */
function morceau(quoi, emo, qui) {
  var q = QUI[qui] || QUI.pilou, e = EMO[emo], spec = {}, vb = quoi === 'b' ? '-36 -6 72 56' : quoi === 's' ? '-52 -70 104 44' : '-52 -46 104 50';
  spec[quoi] = e[quoi];
  return '<svg class="perso fige morceau" viewBox="' + vb + '" aria-hidden="true" focusable="false"><rect x="-60" y="-80" width="120" height="140" fill="' + q.c + '"/>' + visage(spec) + '</svg>';
}

window.Persos = { QUI: QUI, EMO: EMO, perso: perso, morceau: morceau, visage: visage };
})();
