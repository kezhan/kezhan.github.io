/* Mon corps, quelle machine ! — tous les dessins du jeu, en SVG écrit à la main.
   Les enfants sont dessinés dans un repère « personnage » : x = 0 au milieu, y = 0 au sommet de la tête. */
var D = (function () {
'use strict';
var ENCRE = '#3b2a4f';

function fonce(hex, t) {
  var n = parseInt(hex.slice(1), 16), f = 1 - t;
  return 'rgb(' + Math.round((n >> 16) * f) + ',' + Math.round((n >> 8 & 255) * f) + ',' + Math.round((n & 255) * f) + ')';
}
function g(t, c, cl) { return '<g' + (cl ? ' class="' + cl + '"' : '') + (t ? ' transform="' + t + '"' : '') + '>' + c + '</g>'; }
function miroir(c) { return g('scale(-1,1)', c); }
function au(c, x, y, s) { return g('translate(' + x + ',' + y + ')' + (s && s !== 1 ? ' scale(' + s + ')' : ''), c); }

/* ---------- les enfants ---------- */
var ENFANTS = [
  { nom: 'Lina', il: 'elle', peau: '#8d5a3b', cheveux: '#2a1a16', coiffure: 'couettes', haut: '#ffc54a', bas: '#19b6a4' },
  { nom: 'Tom', il: 'il', peau: '#f7d3b5', cheveux: '#d8742f', coiffure: 'court', haut: '#5aa9e6', bas: '#3d4a80' },
  { nom: 'Mei', il: 'elle', peau: '#f1c9a0', cheveux: '#1d1d26', coiffure: 'carre', haut: '#ff7f6b', bas: '#7a5cc4' },
  { nom: 'Sami', il: 'il', peau: '#c08a5c', cheveux: '#3b2418', coiffure: 'boucles', haut: '#7bc96f', bas: '#e8683f', lunettes: true }
];

function cheveuxDos(e) {
  var c = e.cheveux;
  if (e.coiffure === 'couettes') return '<circle cx="-58" cy="22" r="27" fill="' + c + '"/><circle cx="58" cy="22" r="27" fill="' + c + '"/>';
  if (e.coiffure === 'carre') return '<rect x="-74" y="4" width="148" height="130" rx="62" fill="' + c + '"/>';
  return '';
}
function cheveuxDevant(e) {
  var c = e.cheveux;
  if (e.coiffure === 'boucles') return [[-50, 38, 21], [-28, 17, 23], [0, 10, 25], [28, 17, 23], [50, 38, 21], [-61, 60, 14], [61, 60, 14]]
    .map(function (b) { return '<circle cx="' + b[0] + '" cy="' + b[1] + '" r="' + b[2] + '" fill="' + c + '"/>'; }).join('');
  if (e.coiffure === 'carre') return '<path d="M-65 70C-68 22-34 4 0 4s68 18 65 66C44 52 22 42 0 42s-44 10-65 28z" fill="' + c + '"/>';
  return '<path d="M-65 66C-70 20-32 4 0 4s70 16 65 62C50 38 26 28 0 30c-26-2-50 8-65 36z" fill="' + c + '"/>' +
    (e.coiffure === 'couettes' ? '<circle cx="-47" cy="35" r="7" fill="#ff7f6b"/><circle cx="47" cy="35" r="7" fill="#ff7f6b"/>' : '');
}
function cheveux(e) { return cheveuxDos(e) + cheveuxDevant(e); }
function oreille(e, cote) { return '<circle cx="' + cote * 63 + '" cy="78" r="13" fill="' + e.peau + '"/><circle cx="' + cote * 63 + '" cy="78" r="6" fill="' + fonce(e.peau, .14) + '"/>'; }
function crane(e) { return '<circle cx="0" cy="72" r="64" fill="' + e.peau + '"/>'; }
function oeil(e, cote, ferme) {
  var x = cote * 23;
  if (ferme) return '<path d="M' + (x - 8) + ' 73q8 6 16 0" fill="none" stroke="' + ENCRE + '" stroke-width="3.2" stroke-linecap="round"/>';
  return '<circle cx="' + x + '" cy="72" r="7.5" fill="' + ENCRE + '"/><circle cx="' + (x - 2.5) + '" cy="69.5" r="2.5" fill="#fff"/>';
}
function nez(e) { return '<path d="M-5 85q5 7 10 0" fill="none" stroke="' + fonce(e.peau, .28) + '" stroke-width="3.6" stroke-linecap="round"/>'; }
function bouche(e, ouverte) {
  if (ouverte) return '<ellipse cx="0" cy="101" rx="15" ry="10" fill="#7a2a3a"/><path d="M-9 94h18v3a3 3 0 0 1-3 3h-12a3 3 0 0 1-3-3z" fill="#fff"/>';
  return '<path d="M-17 97q17 17 34 0" fill="none" stroke="#b5453c" stroke-width="4.6" stroke-linecap="round"/>';
}
function joues() { return '<circle cx="-40" cy="93" r="9" fill="#ff8f7a" opacity=".45"/><circle cx="40" cy="93" r="9" fill="#ff8f7a" opacity=".45"/>'; }
function lunettes() { return '<g fill="none" stroke="' + ENCRE + '" stroke-width="3"><circle cx="-23" cy="72" r="15"/><circle cx="23" cy="72" r="15"/><path d="M-8 72h16"/></g>'; }
function tete(e, o) {
  o = o || {};
  return g('', cheveuxDos(e) + oreille(e, -1) + oreille(e, 1) + crane(e) + cheveuxDevant(e) + oeil(e, -1, o.dort) + oeil(e, 1, o.dort) +
    (e.lunettes && !o.dort ? lunettes() : '') + nez(e) + bouche(e, o.bouche) + joues(), 'p-tete');
}
/* o.grand : jambes plus longues (les enfants de 7 ans et le squelette) */
function jambe(e, cote, o) {
  var G = o && o.grand ? 40 : 0, c = '<rect x="-50" y="296" width="34" height="' + (140 + G) + '" rx="17" fill="' + e.peau + '"/>' +
    '<ellipse cx="-44" cy="' + (440 + G) + '" rx="27" ry="14" fill="' + e.peau + '"/>' +
    '<path d="M-56 298h46v32a14 14 0 0 1-14 14h-18a14 14 0 0 1-14-14z" fill="' + e.bas + '"/>';
  return g(cote > 0 ? 'scale(-1,1)' : '', g('', c, 'p-jambe ' + (cote > 0 ? 'jd' : 'jg')));
}
function bras(e, cote) {
  var c = '<path d="M-50 162L-96 268" stroke="' + e.peau + '" stroke-width="28" stroke-linecap="round"/><circle cx="-99" cy="276" r="18" fill="' + e.peau + '"/>' +
    '<path d="M-50 162L-66 200" stroke="' + e.haut + '" stroke-width="36" stroke-linecap="round"/>';
  return g(cote > 0 ? 'scale(-1,1)' : '', g('', c, 'p-bras ' + (cote > 0 ? 'bd' : 'bg')));
}
function tronc(e) {
  return g('', '<rect x="-13" y="120" width="26" height="30" fill="' + fonce(e.peau, .12) + '"/>' +
    '<rect x="-58" y="138" width="116" height="168" rx="28" fill="' + e.haut + '"/>' +
    '<path d="M-58 280h116v8a18 18 0 0 1-18 18h-80a18 18 0 0 1-18-18z" fill="' + e.bas + '"/>', 'p-tronc');
}
function enfant(e, o) {
  return g('', g('', jambe(e, -1, o) + jambe(e, 1, o), 'p-jambes') + tronc(e) + bras(e, -1) + bras(e, 1) + tete(e, o), 'enfant' + (o && o.classe ? ' ' + o.classe : ''));
}
function silhouette(c, o) {
  var e = { peau: c, haut: c, bas: c };
  return g('', jambe(e, -1, o) + jambe(e, 1, o) + tronc(e) + bras(e, -1) + bras(e, 1) + '<circle cx="0" cy="72" r="64" fill="' + c + '"/><rect x="-13" y="120" width="26" height="30" fill="' + c + '"/>');
}
/* le buste en grand, pour voir à l'intérieur : tête en (330,105), torse jusqu'en bas de la scène */
function buste(e, o) {
  return '<rect x="308" y="170" width="44" height="46" fill="' + fonce(e.peau, .12) + '"/>' +
    '<path d="M196 262a62 62 0 0 1 62-62h144a62 62 0 0 1 62 62V620H196z" fill="' + e.peau + '"/>' +
    '<rect x="220" y="214" width="220" height="400" rx="52" fill="#fff" opacity=".42"/>' +
    au(tete(e, o), 330, 18.6, 1.2);
}

/* ---------- les vêtements (repère personnage) ---------- */
var V = {
  bonnet: function () { return '<path d="M-68 52C-70 4-36-8 0-8s70 12 68 60z" fill="#e8504a"/><rect x="-72" y="38" width="144" height="24" rx="12" fill="#fff3e0"/><circle cx="0" cy="-14" r="15" fill="#fff3e0"/>'; },
  echarpe: function () { return '<rect x="-46" y="120" width="92" height="28" rx="14" fill="#19b6a4"/><path d="M12 136h28v62a7 7 0 0 1-7 7h-14a7 7 0 0 1-7-7z" fill="#19b6a4"/><path d="M12 176h28M12 190h28" stroke="#fff3e0" stroke-width="5"/>'; },
  manteau: function (c, c2) {
    c = c || '#7a5cc4'; c2 = c2 || '#fff3e0';
    return '<path d="M-52 164L-94 256M52 164L94 256" stroke="' + c + '" stroke-width="42" stroke-linecap="round"/>' +
      '<path d="M-66 152a26 26 0 0 1 26-24h80a26 26 0 0 1 26 24v150a16 16 0 0 1-16 16h-100a16 16 0 0 1-16-16z" fill="' + c + '"/>' +
      '<path d="M0 128v190" stroke="' + fonce(c, .2) + '" stroke-width="4"/><circle cx="14" cy="180" r="6" fill="' + c2 + '"/><circle cx="14" cy="225" r="6" fill="' + c2 + '"/><circle cx="14" cy="270" r="6" fill="' + c2 + '"/>' +
      '<rect x="-44" y="122" width="88" height="22" rx="11" fill="' + c2 + '"/>';
  },
  bottes: function (c, c2) {
    c = c || '#8a5a3c';
    var b = '<path d="M-56 386h40v46h-40z" fill="' + c + '"/><path d="M-78 452a22 22 0 0 1 22-24h40v24a6 6 0 0 1-6 6h-50a6 6 0 0 1-6-6z" fill="' + c + '"/>' +
      (c2 ? '<rect x="-60" y="378" width="48" height="16" rx="8" fill="' + c2 + '"/>' : '<path d="M-78 452h62" stroke="' + fonce(c, .25) + '" stroke-width="5"/>');
    return b + miroir(b);
  },
  lunettes: function () { return '<rect x="-43" y="59" width="38" height="27" rx="12" fill="#2b2140"/><rect x="5" y="59" width="38" height="27" rx="12" fill="#2b2140"/><path d="M-6 68h12M-43 68l-18-5M43 68l18-5" stroke="#2b2140" stroke-width="5" stroke-linecap="round"/><path d="M-36 66l8-3M12 66l8-3" stroke="#fff" stroke-width="3" stroke-linecap="round" opacity=".6"/>'; },
  chapeau: function () { return '<ellipse cx="0" cy="28" rx="98" ry="20" fill="#f3c66b"/><path d="M-54 28C-54-12-32-24 0-24s54 12 54 52z" fill="#f7d98c"/><path d="M-54 22q54 14 108 0v-12q-54 14-108 0z" fill="#ff7f6b"/>'; },
  parapluie: function () { return '<path d="M99 284V-46" stroke="#8a5a3c" stroke-width="7" stroke-linecap="round"/><path d="M-41-40C-30-136 228-136 239-40q-23-20-46 0-24-20-47 0-23-20-47 0-23-20-46 0-24-20-47 0z" fill="#ff7f6b"/><path d="M52-40c4-50 20-80 47-88 27 8 43 38 47 88-23-20-47 0-47 0s-24-20-47 0z" fill="#ffc54a"/><circle cx="99" cy="-130" r="6" fill="#8a5a3c"/>'; },
  sandales: function () {
    var s = '<ellipse cx="-44" cy="450" rx="31" ry="8" fill="#8a5a3c"/><path d="M-66 440q22-16 44 0" fill="none" stroke="#19b6a4" stroke-width="7" stroke-linecap="round"/><path d="M-44 432v-12" stroke="#19b6a4" stroke-width="7" stroke-linecap="round"/><path d="M-58 420h28" stroke="#19b6a4" stroke-width="7" stroke-linecap="round"/>';
    return s + miroir(s);
  }
};

/* ---------- le squelette (repère personnage « grand ») ---------- */
var OS = '#fffaf0', OSB = '#bfae98';
function os(x1, y1, x2, y2, w) {
  var dx = x2 - x1, dy = y2 - y1, L = Math.sqrt(dx * dx + dy * dy), nx = -dy / L * w * .5, ny = dx / L * w * .5, r = w * .62, b = '', d = 'M' + x1 + ' ' + y1 + 'L' + x2 + ' ' + y2;
  function bouts(rr, c) {
    return [[x1, y1], [x2, y2]].map(function (p) {
      return '<circle cx="' + (p[0] + nx) + '" cy="' + (p[1] + ny) + '" r="' + rr + '" fill="' + c + '"/><circle cx="' + (p[0] - nx) + '" cy="' + (p[1] - ny) + '" r="' + rr + '" fill="' + c + '"/>';
    }).join('');
  }
  b += '<path d="' + d + '" stroke="' + OSB + '" stroke-width="' + (w + 5) + '" stroke-linecap="round"/>' + bouts(r + 2.5, OSB);
  b += '<path d="' + d + '" stroke="' + OS + '" stroke-width="' + w + '" stroke-linecap="round"/>' + bouts(r, OS);
  return b;
}
var S = {
  crane: function () {
    return '<path d="M-52 66C-54 22-28 8 0 8s54 14 52 58c0 18-10 27-18 33v13a9 9 0 0 1-9 9h-50a9 9 0 0 1-9-9V99c-8-6-18-15-18-33z" fill="' + OS + '" stroke="' + OSB + '" stroke-width="3"/>' +
      '<ellipse cx="-21" cy="68" rx="13" ry="14" fill="#5a4a78"/><ellipse cx="21" cy="68" rx="13" ry="14" fill="#5a4a78"/><circle cx="-17" cy="63" r="4" fill="#fff" opacity=".7"/><circle cx="25" cy="63" r="4" fill="#fff" opacity=".7"/>' +
      '<path d="M0 84l-6 10h12z" fill="#5a4a78"/><path d="M-20 108q20 10 40 0" fill="none" stroke="#5a4a78" stroke-width="3" stroke-linecap="round"/><path d="M-10 111v6M0 113v6M10 111v6" stroke="#5a4a78" stroke-width="2.5" stroke-linecap="round"/>';
  },
  colonne: function () {
    var b = '', y;
    for (y = 132; y < 292; y += 13) b += '<rect x="-10" y="' + y + '" width="20" height="10" rx="4.5" fill="' + OS + '" stroke="' + OSB + '" stroke-width="2.5"/>';
    return b;
  },
  cotes: function () {
    var b = '', i, y, d;
    for (i = 0; i < 5; i++) {
      y = 158 + i * 19;
      d = 'M-6 ' + y + 'C-22 ' + (y - 9) + ' -50 ' + (y - 5) + ' -48 ' + (y + 9) + 'C-46 ' + (y + 19) + ' -26 ' + (y + 16) + ' -8 ' + (y + 12);
      b += '<path d="' + d + '" fill="none" stroke="' + OSB + '" stroke-width="11" stroke-linecap="round"/><path d="' + d + '" fill="none" stroke="' + OS + '" stroke-width="7" stroke-linecap="round"/>';
    }
    return b + miroir(b) + '<rect x="-7" y="150" width="14" height="96" rx="7" fill="' + OS + '" stroke="' + OSB + '" stroke-width="2.5"/>';
  },
  bassin: function () {
    return '<path d="M-48 284c-10 2-14 16-8 28 7 14 24 18 36 11l9-9h22l9 9c12 7 29 3 36-11 6-12 2-26-8-28-14-2-24 10-37 10h-22c-13 0-23-12-37-10z" fill="' + OS + '" stroke="' + OSB + '" stroke-width="3"/>' +
      '<ellipse cx="-27" cy="304" rx="9" ry="7" fill="#5a4a78" opacity=".55"/><ellipse cx="27" cy="304" rx="9" ry="7" fill="#5a4a78" opacity=".55"/>';
  },
  humerus: function () { return os(-58, 164, -75, 210, 11); },
  avantbras: function () { return os(-74, 224, -87, 264, 6) + os(-82, 222, -96, 262, 6); },
  main: function () { return '<g stroke="' + OSB + '" stroke-width="7" stroke-linecap="round"><path d="M-95 272l-10 14M-97 272l-3 17M-99 272l5 16"/></g><g stroke="' + OS + '" stroke-width="4" stroke-linecap="round"><path d="M-95 272l-10 14M-97 272l-3 17M-99 272l5 16"/></g>'; },
  femur: function () { return os(-32, 320, -33, 392, 13); },
  tibia: function () { return os(-29, 406, -30, 466, 9) + os(-39, 408, -40, 464, 5); },
  pied: function () { return '<ellipse cx="-44" cy="480" rx="22" ry="8" fill="' + OS + '" stroke="' + OSB + '" stroke-width="2.5"/>'; },
  clavicule: function () { return '<path d="M-12 148L-54 154" stroke="' + OSB + '" stroke-width="10" stroke-linecap="round"/><path d="M-12 148L-54 154" stroke="' + OS + '" stroke-width="6" stroke-linecap="round"/>'; }
};

/* ---------- les organes (icônes centrées, environ ±45) ---------- */
var O = {
  cerveau: function () { return '<path d="M-38 6c-8-22 6-40 24-38 8-10 28-10 34 0 18-2 26 16 18 30 6 16-10 30-26 26-10 10-28 8-34-2-12 2-20-6-16-16z" fill="#f6a5c0"/><g fill="none" stroke="#d9799c" stroke-width="3.5" stroke-linecap="round"><path d="M-20-10c8-8 16 4 8 10M6-24c-4 10 10 12 8 22M-10 14c8-6 14 4 22 0M0-30v10M24 0c-6 2-8 8-4 12"/></g>'; },
  coeur: function (visage) {
    return '<path d="M-14-26v-18" stroke="#6fa8ff" stroke-width="10" stroke-linecap="round"/><path d="M4-22c0-14 6-22 20-22" fill="none" stroke="#e8434d" stroke-width="11" stroke-linecap="round"/>' +
      '<path d="M0 40C-46 12-48-22-25-32-10-38 0-28 0-19 0-28 10-38 25-32 48-22 46 12 0 40z" fill="#f2545b"/><path d="M-28-14c2-8 8-12 14-12" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".55"/>' +
      (visage ? '<circle cx="-11" cy="-2" r="3.6" fill="' + ENCRE + '"/><circle cx="11" cy="-2" r="3.6" fill="' + ENCRE + '"/><path d="M-8 9q8 8 16 0" fill="none" stroke="' + ENCRE + '" stroke-width="3" stroke-linecap="round"/>' : '');
  },
  poumons: function () {
    var l = '<path d="M-7-12C-22-22-42 2-44 30c-1 14 8 20 20 18 11-2 17-10 17-24z" fill="#f7a8b4"/><path d="M-14 4c-8 4-14 12-16 22" fill="none" stroke="#e58a9a" stroke-width="3" stroke-linecap="round"/>';
    return '<path d="M0-44v26M0-18l-10 10M0-18l10 10" fill="none" stroke="#9ad0e8" stroke-width="8" stroke-linecap="round"/>' + l + miroir(l);
  },
  estomac: function () { return '<path d="M-10-46v12M-18 28l-18-2" stroke="#f4a59b" stroke-width="10" stroke-linecap="round"/><path d="M-10-36C-10-22 18-24 24-4 30 20 4 34-18 28" fill="none" stroke="#f08c84" stroke-width="30" stroke-linecap="round"/><path d="M4-18c8 4 12 12 10 20" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".45"/>'; },
  intestins: function () { return '<path d="M-30 34V-18a10 10 0 0 1 10-10h40a10 10 0 0 1 10 10V34" fill="none" stroke="#e59aa9" stroke-width="16" stroke-linecap="round"/><path d="M-13-2H11a6 6 0 0 1 0 12H-11a6 6 0 0 0 0 12H14" fill="none" stroke="#f7b98e" stroke-width="9" stroke-linecap="round"/>'; },
  /* les deux poumons en grand, dans le buste : le groupe .lobes se gonfle */
  poumonsGrands: function () {
    var l = '<path d="M318 266C292 250 252 290 246 352c-3 34 16 48 44 42 22-5 30-22 30-52z" fill="#f7a8b4"/><path d="M304 300c-18 8-30 26-34 50M306 330c-10 6-16 16-18 28" fill="none" stroke="#e58a9a" stroke-width="5" stroke-linecap="round"/>';
    return '<path d="M330 196v62M330 258l-22 22M330 258l22 22" fill="none" stroke="#9ad0e8" stroke-width="16" stroke-linecap="round"/><path d="M322 212h16M322 228h16M322 244h16" stroke="#6fb3d4" stroke-width="3"/>' +
      '<g class="lobes">' + l + g('translate(660,0) scale(-1,1)', l) + '</g>';
  }
};

/* ---------- le tube digestif, dans le repère de la scène (buste en 330) ---------- */
var TUBE = [
  'M140 139L312 139',
  'M312 139Q331 141 330 170L330 286',
  'M330 286C332 302 374 298 383 322 391 346 364 362 340 356',
  'M340 356C322 356 316 380 300 392 286 402 372 398 376 414 380 432 292 424 290 442 288 460 372 452 374 468 376 486 300 484 284 492',
  'M284 492C264 494 258 482 258 468L258 394C258 380 266 372 282 372L382 372C398 372 406 380 406 396L406 494C406 520 380 528 356 530 340 532 334 540 334 552L334 578'
];
function digestif() {
  function t(d, c, w) { return '<path d="' + d + '" fill="none" stroke="' + c + '" stroke-width="' + w + '" stroke-linecap="round" stroke-linejoin="round"/>'; }
  return '<g id="tube">' +
    g('', t(TUBE[1], '#e78f86', 20) + t(TUBE[1], '#f6b1a8', 14), 'org o1') +
    g('', t(TUBE[3], '#e39a6c', 24) + t(TUBE[3], '#f9c59d', 17), 'org o3') +
    g('', t(TUBE[4], '#cf7f95', 34) + t(TUBE[4], '#eeacbc', 26), 'org o4') +
    g('', t(TUBE[2], '#e0736c', 52) + t(TUBE[2], '#f59a92', 44) + '<path d="M352 306c12 4 18 14 16 24" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".45"/>', 'org o2') +
    '</g>';
}

/* ---------- les organes des sens (dans une bulle) ---------- */
var SENS = {
  oeil: function () { return '<path d="M-40 0Q0-34 40 0 0 34-40 0z" fill="#fff" stroke="' + ENCRE + '" stroke-width="4" stroke-linejoin="round"/><circle r="15" fill="#7a5230"/><circle r="7.5" fill="#22181c"/><circle cx="-5" cy="-5" r="4" fill="#fff"/><path d="M-26-20l-5-8M-9-27l-2-9M9-27l2-9M26-20l5-8" stroke="' + ENCRE + '" stroke-width="3.5" stroke-linecap="round"/>'; },
  oreille: function () { return '<path d="M-10-38c28-8 42 14 34 34-5 14-18 16-20 28-2 13-20 16-27 5" fill="#e9b48a" stroke="#c98d62" stroke-width="4" stroke-linecap="round"/><path d="M-4-20c14-3 19 8 14 17-4 7-12 7-12 16" fill="none" stroke="#c98d62" stroke-width="4" stroke-linecap="round"/><path d="M34-18q8 10 0 20M42-28q14 20 0 40" fill="none" stroke="#19b6a4" stroke-width="4" stroke-linecap="round"/>'; },
  nez: function () { return '<path d="M-6-38C-8-12-30 6-26 20c3 10 14 11 19 6 4 6 10 6 14 0 5 5 16 4 19-6C30 6 8-12 6-38z" fill="#e9b48a" stroke="#c98d62" stroke-width="4" stroke-linejoin="round"/><ellipse cx="-11" cy="18" rx="5" ry="3.5" fill="#a86f48"/><ellipse cx="11" cy="18" rx="5" ry="3.5" fill="#a86f48"/>'; },
  langue: function () { return '<path d="M-38-12Q0-32 38-12 32 26 0 28-32 26-38-12z" fill="#7a2a3a"/><path d="M-26-14h52v4a5 5 0 0 1-5 5h-42a5 5 0 0 1-5-5z" fill="#fff"/><path d="M-16-2q16-10 32 0v26a16 16 0 0 1-32 0z" fill="#ff8fa3"/><path d="M0 2v22" stroke="#e86f88" stroke-width="3" stroke-linecap="round"/>'; },
  main: function () { return '<g fill="#e9b48a" stroke="#c98d62" stroke-width="3"><rect x="-22" y="-36" width="10" height="34" rx="5"/><rect x="-10" y="-42" width="10" height="40" rx="5"/><rect x="2" y="-40" width="10" height="38" rx="5"/><rect x="14" y="-32" width="10" height="30" rx="5"/><rect x="-36" y="-2" width="24" height="11" rx="5.5" transform="rotate(-38 -24 4)"/></g><rect x="-22" y="-10" width="46" height="46" rx="16" fill="#e9b48a" stroke="#c98d62" stroke-width="3"/><rect x="-20" y="-12" width="42" height="12" fill="#e9b48a"/>'; }
};

/* ---------- les petits objets (centrés, environ ±40) ---------- */
function bol(c, dedans) { return dedans + '<path d="M-38-2h76c0 24-16 38-38 38S-38 22-38-2z" fill="' + c + '"/><rect x="-40" y="-6" width="80" height="9" rx="4.5" fill="' + fonce(c, .12) + '"/>'; }
var OBJ = {
  arcenciel: function () { return ['#f2545b', '#ffa64a', '#ffd84a', '#5ccf7a', '#5aa9e6', '#9a6fe0'].map(function (c, i) { var r = 40 - i * 5.5; return '<path d="M' + -r + ' 22a' + r + ' ' + r + ' 0 0 1 ' + 2 * r + ' 0" fill="none" stroke="' + c + '" stroke-width="6"/>'; }).join('') + '<ellipse cx="-36" cy="24" rx="15" ry="9" fill="#fff"/><ellipse cx="36" cy="24" rx="15" ry="9" fill="#fff"/>'; },
  cloche: function () { return '<circle cy="-34" r="6" fill="#c98a1a"/><path d="M-30 18c8-10 6-50 30-50s22 40 30 50z" fill="#ffc54a"/><rect x="-34" y="14" width="68" height="10" rx="5" fill="#e6a82a"/><circle cy="30" r="8" fill="#c98a1a"/><path d="M-44-20q-8 12 0 24M44-20q8 12 0 24" fill="none" stroke="#19b6a4" stroke-width="4" stroke-linecap="round"/>'; },
  fleur: function () { var p = '', i; for (i = 0; i < 6; i++) p += '<ellipse cx="0" cy="-18" rx="10" ry="14" fill="#ff8fb0" transform="translate(0,-10) rotate(' + i * 60 + ')"/>'; return '<path d="M0-6V40" stroke="#3fae6a" stroke-width="6" stroke-linecap="round"/><path d="M0 22c12-14 24-10 26-2-8 10-18 10-26 2zM0 30c-12-12-22-8-24 0 8 8 16 8 24 0z" fill="#3fae6a"/>' + p + '<circle cy="-10" r="9" fill="#ffc54a"/>'; },
  glace: function () { return '<path d="M-18-2L0 42 18-2z" fill="#e3a45a"/><path d="M-12 6l22 10M-8 18l14 6M12 6L-6 16" stroke="#c98540" stroke-width="2.5"/><circle cx="-10" cy="-10" r="17" fill="#ff9fb0"/><circle cx="12" cy="-10" r="17" fill="#fff0c9"/><circle cx="1" cy="-26" r="16" fill="#9ad8c9"/><circle cx="4" cy="-42" r="5" fill="#f2545b"/>'; },
  nounours: function () { return '<circle cx="-24" cy="-28" r="12" fill="#c68a55"/><circle cx="24" cy="-28" r="12" fill="#c68a55"/><ellipse cx="0" cy="24" rx="26" ry="20" fill="#c68a55"/><circle cy="-8" r="30" fill="#d39a66"/><ellipse cx="0" cy="2" rx="13" ry="10" fill="#f3d6b0"/><circle cx="-11" cy="-14" r="4" fill="' + ENCRE + '"/><circle cx="11" cy="-14" r="4" fill="' + ENCRE + '"/><ellipse cx="0" cy="-2" rx="5" ry="3.5" fill="' + ENCRE + '"/><path d="M-5 6q5 4 10 0" fill="none" stroke="' + ENCRE + '" stroke-width="2.5" stroke-linecap="round"/><ellipse cx="0" cy="28" rx="13" ry="10" fill="#f3d6b0"/>'; },
  papillon: function () { var a = '<path d="M-3-4C-18-38-44-34-42-12c1 14 22 16 39 12z" fill="#9a6fe0"/><path d="M-3 2C-22 4-38 14-32 28c6 12 24 4 29-22z" fill="#ff8fb0"/><circle cx="-26" cy="-14" r="6" fill="#ffd84a"/><circle cx="-20" cy="18" r="4.5" fill="#fff"/>'; return a + miroir(a) + '<rect x="-4" y="-18" width="8" height="42" rx="4" fill="' + ENCRE + '"/><path d="M-2-18q-6-12-12-14M2-18q6-12 12-14" fill="none" stroke="' + ENCRE + '" stroke-width="3" stroke-linecap="round"/>'; },
  tambour: function () { return '<path d="M-34-10v30c0 9 15 16 34 16s34-7 34-16v-30z" fill="#f2545b"/><path d="M-34 2l17 22 17-20 17 20 17-22" fill="none" stroke="#ffd84a" stroke-width="3.5"/><ellipse cy="-10" rx="34" ry="13" fill="#fff3e0" stroke="#ffc54a" stroke-width="5"/><path d="M-40-40l30 26M40-40L10-14" stroke="#8a5a3c" stroke-width="6" stroke-linecap="round"/><circle cx="-10" cy="-14" r="5" fill="#8a5a3c"/><circle cx="10" cy="-14" r="5" fill="#8a5a3c"/>'; },
  pain: function () { return '<ellipse rx="42" ry="22" fill="#d9964a" transform="rotate(-18)"/><g stroke="#f7d9a0" stroke-width="5" stroke-linecap="round" transform="rotate(-18)"><path d="M-22-8l8 14M-4-10l8 16M14-10l8 14"/></g>'; },
  painchaud: function () { return g('translate(0,10)', OBJ.pain()) + '<g fill="none" stroke="#c9b8a8" stroke-width="4" stroke-linecap="round"><path d="M-16-22q-6-8 0-14t0-12M2-26q-6-8 0-14t0-12M20-22q-6-8 0-14t0-12"/></g>'; },
  citron: function () { return '<path d="M-40 0C-30-26 0-30 0-30s30 4 40 30C30 26 0 30 0 30s-30-4-40-30z" fill="#ffd84a"/><path d="M-22-10c6-8 14-12 22-12" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".6"/><path d="M32-22c6-10 2-16-4-18-4 8-2 14 4 18z" fill="#3fae6a"/>'; },
  glacon: function () { return '<path d="M-28-14L0-30l28 16v30L0 32-28 16z" fill="#bfe6f7"/><path d="M-28-14L0 2l28-16M0 2v30" fill="none" stroke="#fff" stroke-width="4" stroke-linejoin="round"/><path d="M-18 4v12" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".8"/><path d="M-40 34q8-8 16 0M24 38q8-8 16 0" fill="none" stroke="#9ad0e8" stroke-width="4" stroke-linecap="round"/>'; },
  /* aliments */
  carotte: function () { return '<g transform="rotate(35)"><path d="M-12-14c4-6 20-6 24 0L3 42c-1 4-5 4-6 0z" fill="#ff9a3c"/><path d="M-6-2h8M-3 12h8M-4 24h5" stroke="#e07a1c" stroke-width="3" stroke-linecap="round"/><path d="M0-14c-10-12-12-24-6-28 6 4 8 14 6 28zM0-14c10-12 12-24 6-28-6 4-8 14-6 28zM0-14c0-14 0-24 0-30" fill="#3fae6a" stroke="#3fae6a" stroke-width="5" stroke-linejoin="round"/></g>'; },
  brocoli: function () { return '<path d="M-8 4h16l4 34a6 6 0 0 1-6 6H-6a6 6 0 0 1-6-6z" fill="#8fce6a"/><circle cx="-20" cy="-6" r="17" fill="#3fae6a"/><circle cx="20" cy="-6" r="17" fill="#3fae6a"/><circle cx="0" cy="-20" r="20" fill="#47ba72"/><circle cx="-8" cy="2" r="12" fill="#47ba72"/><circle cx="10" cy="2" r="12" fill="#3fae6a"/>'; },
  pomme: function () { return '<path d="M0-18c-22-14-42 2-38 26 3 20 18 32 28 30 4-1 6-2 10-2s6 1 10 2c10 2 25-10 28-30C42-16 22-32 0-18z" fill="#f2545b"/><path d="M0-18c0-10 4-18 10-22" fill="none" stroke="#8a5a3c" stroke-width="5" stroke-linecap="round"/><path d="M8-30c8-10 20-8 24-4-6 10-18 10-24 4z" fill="#3fae6a"/><path d="M-24-4c2-8 8-12 14-12" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".55"/>'; },
  pates: function () { return bol('#5aa9e6', '<path d="M-30-4c0-22 60-22 60 0z" fill="#ffd66b"/><g fill="none" stroke="#e8b23a" stroke-width="4" stroke-linecap="round"><path d="M-22-8q8-12 16 0t16 0 12-4M-14-16q8-8 16 0t14-2"/></g>'); },
  riz: function () { return bol('#19b6a4', '<path d="M-30-4c0-24 60-24 60 0z" fill="#fffdf5"/><g stroke="#e3d9c3" stroke-width="3" stroke-linecap="round"><path d="M-14-12l5-2M0-18l5 2M12-10l5-2M-4-8l5 1"/></g>'); },
  poisson: function () { return '<path d="M-40 0C-24-24 10-24 26-4l14-14v36L26 4C10 24-24 24-40 0z" fill="#6fb7e8"/><path d="M-8-14q8 14 0 28" fill="none" stroke="#fff" stroke-width="3.5" stroke-linecap="round" opacity=".7"/><circle cx="-24" cy="-4" r="4" fill="' + ENCRE + '"/><path d="M-34 6q5 4 10 0" fill="none" stroke="' + ENCRE + '" stroke-width="2.5" stroke-linecap="round"/>'; },
  oeuf: function () { return '<path d="M-36 4c-6-20 12-36 28-30 12-12 38-4 40 14 2 10 8 14 4 26-5 14-26 22-44 18-18 2-24-12-28-28z" fill="#fffdf5" stroke="#eadfcb" stroke-width="3"/><circle cx="2" cy="4" r="14" fill="#ffc54a"/><path d="M-6-2c2-4 6-6 10-6" fill="none" stroke="#fff" stroke-width="3.5" stroke-linecap="round" opacity=".7"/>'; },
  fromage: function () { return '<path d="M-40 6L24-26c10 4 16 14 16 26v28h-80z" fill="#ffd24a"/><path d="M-40 6h80" stroke="#e8b23a" stroke-width="3"/><circle cx="-14" cy="20" r="6" fill="#e8b23a"/><circle cx="12" cy="16" r="8" fill="#e8b23a"/><circle cx="14" cy="-8" r="5" fill="#e8b23a"/><circle cx="28" cy="26" r="4" fill="#e8b23a"/>'; },
  lait: function () { return '<path d="M-22-36h44l-5 68a6 6 0 0 1-6 5h-22a6 6 0 0 1-6-5z" fill="#eaf6fb" stroke="#bcd9e6" stroke-width="3"/><path d="M-20-16h40l-4 48a4 4 0 0 1-4 3.5h-24a4 4 0 0 1-4-3.5z" fill="#fff"/><path d="M-20-16h40" stroke="#dfeef5" stroke-width="3"/>'; },
  yaourt: function () { return '<path d="M-24-20h48l-6 50a6 6 0 0 1-6 5h-24a6 6 0 0 1-6-5z" fill="#fff" stroke="#e3d9c3" stroke-width="3"/><rect x="-28" y="-26" width="56" height="9" rx="4.5" fill="#9ad8c9"/><path d="M-19 0h38l-2 16h-34z" fill="#ff9fb0"/><path d="M14-26l20-20" stroke="#bcbcc8" stroke-width="6" stroke-linecap="round"/>'; },
  eau: function () { return '<path d="M-22-36h44l-5 68a6 6 0 0 1-6 5h-22a6 6 0 0 1-6-5z" fill="#eaf6fb" stroke="#bcd9e6" stroke-width="3"/><path d="M-20-12h40l-4 44a4 4 0 0 1-4 3.5h-24a4 4 0 0 1-4-3.5z" fill="#7cc8f2"/><path d="M-10-2v20" stroke="#fff" stroke-width="4" stroke-linecap="round" opacity=".7"/>'; },
  soda: function () { return '<path d="M6-28L14-46" stroke="#f2545b" stroke-width="5" stroke-linecap="round"/><rect x="-26" y="-30" width="52" height="8" rx="4" fill="#d9d9e3"/><path d="M-22-22h44l-5 54a6 6 0 0 1-6 5h-22a6 6 0 0 1-6-5z" fill="#f2545b"/><path d="M-21-4h42l-1 14h-40z" fill="#fff"/><circle cx="-8" cy="20" r="2.5" fill="#fff" opacity=".7"/><circle cx="6" cy="24" r="2" fill="#fff" opacity=".7"/>'; },
  bonbons: function () { return '<g transform="rotate(-20)"><path d="M-22 0l-18-12v24zM22 0l18-12v24z" fill="#ff9fb0"/><ellipse rx="24" ry="17" fill="#ff6f9a"/><path d="M-10-14q10 14 0 28M6-16q10 16 0 32" fill="none" stroke="#fff" stroke-width="4" opacity=".8"/></g>'; },
  bouchee: function () { return '<circle r="14" fill="#9ed14a"/><path d="M-7-5c2-4 6-6 10-6" fill="none" stroke="#fff" stroke-width="3.5" stroke-linecap="round" opacity=".7"/>'; },
  /* divers */
  eponge: function () { return '<rect x="-34" y="-22" width="68" height="44" rx="14" fill="#ffd84a"/><rect x="-34" y="-22" width="68" height="16" rx="8" fill="#5ccf7a"/><circle cx="-14" cy="6" r="4" fill="#e8b23a"/><circle cx="6" cy="10" r="5" fill="#e8b23a"/><circle cx="18" cy="0" r="3" fill="#e8b23a"/>'; },
  bulles: function () { return '<g fill="#eaf8ff" stroke="#7cc8f2" stroke-width="4"><circle cx="-14" cy="8" r="22"/><circle cx="20" cy="-14" r="15"/><circle cx="22" cy="24" r="10"/></g><path d="M-26 0c2-6 6-9 11-10" fill="none" stroke="#fff" stroke-width="4" stroke-linecap="round"/>'; },
  flocon: function () { var b = '', i; for (i = 0; i < 6; i++) b += '<path d="M0 0V-36M0-22l-9-9M0-22l9-9" transform="rotate(' + i * 60 + ')"/>'; return '<g fill="none" stroke="#7cc8f2" stroke-width="5.5" stroke-linecap="round">' + b + '</g>'; },
  nuage: function () { return '<g fill="#aebbd0"><circle cx="-18" cy="-8" r="18"/><circle cx="8" cy="-16" r="22"/><circle cx="28" cy="-4" r="14"/><rect x="-36" y="-10" width="78" height="22" rx="11"/></g><path d="M-20 22l-5 14M0 22l-5 14M20 22l-5 14" stroke="#5aa9e6" stroke-width="5" stroke-linecap="round"/>'; },
  soleil: function () { var b = '', i; for (i = 0; i < 8; i++) b += '<path d="M0-30V-42" transform="rotate(' + i * 45 + ')"/>'; return '<g class="rayons" stroke="#ffb02e" stroke-width="7" stroke-linecap="round">' + b + '</g><circle r="22" fill="#ffc54a"/>'; },
  lune: function () { return '<path d="M12-30a32 32 0 1 0 22 46A26 26 0 0 1 12-30z" fill="#ffe9a8"/><path d="M-30-30l3 7 7 3-7 3-3 7-3-7-7-3 7-3z" fill="#ffe9a8"/>'; },
  course: function () { return '<circle cx="8" cy="-28" r="11" fill="#ff7f6b"/><path d="M4-14L-6 8l14 10-4 22M-6 8l-20 4M0-6l18 6 10-10M8 18l-22 14" fill="none" stroke="#ff7f6b" stroke-width="8" stroke-linecap="round" stroke-linejoin="round"/><path d="M-42-10h14M-44 6h10" stroke="#ffc54a" stroke-width="5" stroke-linecap="round"/>'; },
  doigt: function () { return '<path d="M-6-34a7 7 0 0 1 14 0v22l14 3a9 9 0 0 1 7 10l-3 20a12 12 0 0 1-12 10H6a12 12 0 0 1-10-6L-18 6a6.5 6.5 0 0 1 11-7l1 2z" fill="#fff" stroke="' + ENCRE + '" stroke-width="4" stroke-linejoin="round"/>'; },
  etoile: function (c) { return '<path d="M0-30l8.8 18 19.8 2.8-14.3 14 3.4 19.7L0 15.2-17.7 24.5l3.4-19.7-14.3-14 19.8-2.8z" fill="' + (c || '#ffc54a') + '" stroke="#e39a12" stroke-width="3" stroke-linejoin="round"/>'; },
  paquet: function () { return '<g transform="rotate(-8)"><rect x="-30" y="-40" width="60" height="80" rx="9" fill="#7a5cc4"/><rect x="-30" y="-40" width="60" height="16" rx="8" fill="#5f44a8"/><path d="M-30-24l6 6 6-6 6 6 6-6 6 6 6-6 6 6 6-6 6 6 6-6" fill="none" stroke="#5f44a8" stroke-width="3"/>' + g('translate(0,10) scale(.62)', '<path d="M0-30l8.8 18 19.8 2.8-14.3 14 3.4 19.7L0 15.2-17.7 24.5l3.4-19.7-14.3-14 19.8-2.8z" fill="#ffc54a"/>') + '</g>'; },
  assiette: function () { return '<circle r="40" fill="#fff" stroke="#d9cfe6" stroke-width="4"/><circle r="29" fill="#f6f1fb"/><path d="M0-29V29M0 0h29" stroke="#d9cfe6" stroke-width="3"/>' + g('translate(-14,0) scale(.36)', OBJ.brocoli()) + g('translate(13,-13) scale(.26)', OBJ.pates()) + g('translate(13,13) scale(.28)', OBJ.poisson()); },
  osCroises: function () { return g('rotate(40)', os(0, -30, 0, 30, 11)) + g('rotate(-40)', os(0, -30, 0, 30, 11)); },
  miniEnfant: function (e) { return g('translate(0,-42) scale(.19)', enfant(e)); },
  miniTete: function (e) { return g('translate(0,-46) scale(.62)', tete(e)); },
  etiquette: function () { return '<rect x="-38" y="-16" width="76" height="32" rx="16" fill="#fff" stroke="#19b6a4" stroke-width="4"/><path d="M-22 0h44" stroke="' + ENCRE + '" stroke-width="5" stroke-linecap="round"/>'; }
};
function icone(nom) { var a = [].slice.call(arguments, 1); return (OBJ[nom] || O[nom] || SENS[nom]).apply(null, a); }
function svg(c, taille) { return '<svg viewBox="-50 -50 100 100" width="' + (taille || 56) + '" height="' + (taille || 56) + '" aria-hidden="true">' + c + '</svg>'; }

return { ENCRE: ENCRE, os: os, ENFANTS: ENFANTS, fonce: fonce, g: g, au: au, miroir: miroir, enfant: enfant, silhouette: silhouette, buste: buste, tete: tete, tronc: tronc, bras: bras, jambe: jambe,
  crane: crane, cheveux: cheveux, oreille: oreille, oeil: oeil, nez: nez, bouche: bouche, joues: joues,
  V: V, S: S, O: O, SENS: SENS, OBJ: OBJ, TUBE: TUBE, digestif: digestif, icone: icone, svg: svg };
})();
