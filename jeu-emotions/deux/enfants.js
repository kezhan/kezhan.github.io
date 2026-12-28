/* Les deux côtés — les personnages : des enfants, un papa, une mamie, un chien, en papier découpé.
   Le visage vient des habitants du pays (persos.js : les mêmes yeux, sourcils et bouches pour chaque émotion) ; ici on ajoute la tête, les cheveux, les gestes, les habits.
   Repère : les pieds sont en (0, 0), un enfant mesure environ 250 de haut. */
(function () {
'use strict';
var P = window.Persos, E = '#3d3357';

var QUI = {
  oscar: { nom: 'Oscar', g: 'm', peau: '#f6c9a4', cheveux: '#a8582e', coupe: 'epis', haut: '#3fa7b8', bas: '#46507c', pieds: '#ff7d6b', motif: 'raies', voix: .95 },
  lila:  { nom: 'Lila', g: 'f', peau: '#f6c9a4', cheveux: '#a8582e', coupe: 'couettes', haut: '#ffd166', bas: '#ff9fb5', pieds: '#8a72d6', robe: 1, z: .8, voix: 1.45 },
  felix: { nom: 'Félix', g: 'm', peau: '#ffd9bd', cheveux: '#e8b65a', coupe: 'court', haut: '#7fc98f', bas: '#46507c', pieds: '#fff', motif: 'numero', voix: 1 },
  rosa:  { nom: 'Rosa', g: 'f', peau: '#dba17a', cheveux: '#3a2a2e', coupe: 'tresses', haut: '#ff7d6b', bas: '#fff1dc', pieds: '#3a2a2e', robe: 1, motif: 'pois', voix: 1.3 },
  zoe:   { nom: 'Zoé', g: 'f', peau: '#8d5a3c', cheveux: '#2d2024', coupe: 'boules', haut: '#ff9fb5', bas: '#5b99d4', pieds: '#ffd166', motif: 'coeur', voix: 1.35 },
  ismael:{ nom: 'Ismaël', g: 'm', peau: '#d79c72', cheveux: '#2d2024', coupe: 'boucles', haut: '#9a84dd', bas: '#5d6b52', pieds: '#ff7d6b', lunettes: 1, voix: .95 },
  maud:  { nom: 'Maud', g: 'f', peau: '#ffd9bd', cheveux: '#d9703a', coupe: 'carre', haut: '#3fbfa6', bas: '#46507c', pieds: '#ffd166', roues: 1, voix: 1.25 },
  kenji: { nom: 'Kenji', g: 'm', peau: '#f7d3ab', cheveux: '#262233', coupe: 'bol', haut: '#ff9a4d', bas: '#5b99d4', pieds: '#fff', motif: 'raies', voix: 1 },
  papa:  { nom: 'Papa', g: 'm', peau: '#a9714b', cheveux: '#2d2024', coupe: 'court', haut: '#5b7fc4', bas: '#3d3357', pieds: '#6b4630', barbe: 1, cravate: 1, jambes: 104, buste: 92, z: 1.1, voix: .6 },
  anouk: { nom: 'Anouk', g: 'f', peau: '#a9714b', cheveux: '#2d2024', coupe: 'chignons', haut: '#ff7d6b', bas: '#ffd166', pieds: '#3fbfa6', motif: 'pois', z: .82, voix: 1.45 },
  jade:  { nom: 'Jade', g: 'f', peau: '#f7d3ab', cheveux: '#262233', coupe: 'long', haut: '#7fb8ee', bas: '#46507c', pieds: '#ff9fb5', motif: 'etoile', voix: 1.25 },
  noe:   { nom: 'Noé', g: 'm', peau: '#6f4430', cheveux: '#211a20', coupe: 'ras', haut: '#ffd166', bas: '#3fa7b8', pieds: '#fff', motif: 'fusee', voix: .95 },
  theo:  { nom: 'Théo', g: 'm', peau: '#f9cfae', cheveux: '#6e4327', coupe: 'epis', haut: '#ff7d6b', bas: '#3d3357', pieds: '#7fc98f', motif: 'numero', jambes: 74, taches: 1, voix: .9 },
  idris: { nom: 'Idris', g: 'm', peau: '#b97b52', cheveux: '#2d2024', coupe: 'boucles', haut: '#7fc98f', bas: '#46507c', pieds: '#ffd166', motif: 'eclair', z: .84, voix: 1.2 },
  elio:  { nom: 'Élio', g: 'm', peau: '#eebb92', cheveux: '#5a3524', coupe: 'court', haut: '#5b99d4', bas: '#5d6b52', pieds: '#ff7d6b', motif: 'etoile', voix: 1.05 },
  mamie: { nom: 'Mamie', g: 'f', peau: '#f3c6a2', cheveux: '#e9e4ee', coupe: 'chignon', haut: '#b9a4f0', bas: '#8a72d6', pieds: '#6b4630', robe: 1, lunettes: 1, jambes: 66, buste: 82, large: 1.2, z: 1.06, rides: 1, voix: .85 },
  maitresse: { nom: 'La maîtresse', g: 'f', peau: '#c98d66', cheveux: '#5a3524', coupe: 'chignon', haut: '#3fa7b8', bas: '#46507c', pieds: '#3d3357', lunettes: 1, jambes: 100, buste: 84, z: 1.06, voix: .95 }
};

/* Les bras. Épaule en (±30, 0) ; [coude, main] à partir de l'épaule. d : bras de droite, g : bras de gauche (sinon le reflet). devant : passe devant le corps. */
var BRAS = {
  bas:     { d: [16, 26, 14, 56] },
  haut:    { d: [44, -4, 46, -58], },
  ecarte:  { d: [34, 14, 52, -14] },
  hanches: { d: [38, 26, 4, 48], devant: 1 },
  poings:  { d: [22, 24, 16, 52], poing: 1 },
  bouche:  { d: [16, 38, -12, -14], g: [-16, 38, 12, -14], devant: 1 },
  croise:  { d: [12, 40, -44, 26], g: [-12, 44, 44, 34], devant: 1 },
  recule:  { d: [30, 22, 34, -20], g: [-30, 22, -34, -20] },
  dos:     { d: [20, 28, -8, 44], sansMain: 1 },
  gratte:  { d: [50, -30, 24, -94], g: [-16, 26, -14, 56] },
  coeur:   { d: [16, 26, 14, 56], g: [-14, 38, 26, 20], devant: 1 },
  joint:   { d: [14, 40, -24, 30], g: [-14, 40, 24, 30], devant: 1 },
  tient:   { d: [22, 42, -4, 32], g: [-22, 42, 4, 32], devant: 1 },
  tend:    { d: [30, 24, 62, 4], g: [-16, 26, -14, 56], devant: 1 },
  signe:   { d: [46, 4, 50, -52], g: [-16, 26, -14, 56], agite: 1 },
  leve:    { d: [16, 26, 14, 56], g: [-34, -20, -20, -104] },
  chut:    { d: [18, 40, -26, -8], g: [-16, 26, -14, 56], devant: 1 },
  serre:   { d: [40, 20, 62, 12], g: [10, 40, 80, 24], devant: 1 },
  marche:  { d: [26, 22, 34, 44], g: [-20, 26, -4, 48] }
};

function f(v) { return Math.round(v * 10) / 10; }
function bras(q, pose, y, devant, l) {
  var p = BRAS[pose] || BRAS.bas, h = '', x = 30 * l;
  if (!!p.devant !== !!devant) return '';
  var c = q.haut;
  [[p.g || [-p.d[0], p.d[1], -p.d[2], p.d[3]], -1], [p.d, 1]].forEach(function (b) {
    var a = b[0], s = b[1], mx = s * x + a[2], my = y + a[3];
    h += '<g' + (p.agite && s > 0 ? ' class="agite"' : '') + '><path d="M' + s * x + ',' + y + ' Q' + (s * x + a[0]) + ',' + (y + a[1]) + ' ' + mx + ',' + my + '" fill="none" stroke="' + E + '" stroke-opacity=".16" stroke-width="22" stroke-linecap="round"/>' +
      '<path d="M' + s * x + ',' + y + ' Q' + (s * x + a[0]) + ',' + (y + a[1]) + ' ' + mx + ',' + my + '" fill="none" stroke="' + c + '" stroke-width="18" stroke-linecap="round"/>' +
      (p.sansMain ? '' : '<circle cx="' + mx + '" cy="' + my + '" r="' + (p.poing ? 11.5 : 10.5) + '" fill="' + q.peau + '" stroke="' + E + '" stroke-opacity=".2" stroke-width="1.5"/>') + '</g>';
  });
  return h;
}

/* Les cheveux : ce qui passe derrière la tête, puis devant. La tête est un ovale de 58 x 55 centré en (0, 0). */
var CALOTTE = 'M-60,2 C-66,-84 66,-84 60,2 ';
var COUPES = {
  court:   ['', '<path d="' + CALOTTE + 'C56,-20 46,-30 28,-30 C4,-30 -10,-40 -22,-38 C-44,-34 -54,-18 -60,2Z"/>'],
  epis:    ['', '<path d="M-60,2 C-70,-24 -62,-44 -50,-50 L-54,-66 L-34,-60 L-28,-78 L-10,-64 L4,-82 L16,-64 L36,-74 L38,-56 L56,-56 L52,-42 C64,-28 64,-10 60,2 C55,-18 46,-28 34,-32 L22,-24 L10,-36 L-4,-24 L-18,-36 L-30,-24 C-48,-24 -56,-14 -60,2Z"/>'],
  bol:     ['', '<path d="M-62,10 C-72,-86 72,-86 62,10 L52,8 C54,-8 52,-18 48,-26 Q0,-34 -48,-26 C-52,-18 -54,-8 -52,8Z"/>'],
  ras:     ['', '<path d="M-59,-8 C-60,-76 60,-76 59,-8 C52,-30 36,-38 0,-38 C-36,-38 -52,-30 -59,-8Z"/>'],
  boucles: ['', '<g><circle cx="-52" cy="-18" r="15"/><circle cx="-46" cy="-40" r="18"/><circle cx="-24" cy="-54" r="19"/><circle cx="2" cy="-60" r="20"/><circle cx="28" cy="-54" r="19"/><circle cx="48" cy="-38" r="17"/><circle cx="53" cy="-16" r="14"/><circle cx="-30" cy="-38" r="13"/><circle cx="-8" cy="-42" r="14"/><circle cx="16" cy="-42" r="14"/><circle cx="36" cy="-34" r="11"/></g>'],
  carre:   ['<path d="M-66,-10 C-72,-88 72,-88 66,-10 L70,44 Q56,54 40,46 L-40,46 Q-56,54 -70,44Z"/>', '<path d="' + CALOTTE + 'L58,8 C58,-14 50,-28 40,-34 Q10,-22 -26,-30 C-44,-34 -56,-14 -58,8Z"/>'],
  long:    ['<path d="M-64,-10 C-72,-88 72,-88 64,-10 C66,30 70,70 60,104 Q30,112 0,104 Q-30,112 -60,104 C-70,70 -66,30 -64,-10Z"/>', '<path d="' + CALOTTE + 'C58,-20 40,-34 2,-46 C-10,-34 -48,-26 -60,2Z"/>'],
  tresses: ['<g><path d="M-52,20 q-20,18 -10,36 q-12,16 0,34 q4,12 10,14 q10,-6 8,-20 q10,-18 0,-32 q8,-18 2,-34Z"/><path d="M52,20 q20,18 10,36 q12,16 0,34 q-4,12 -10,14 q-10,-6 -8,-20 q-10,-18 0,-32 q-8,-18 -2,-34Z"/></g><circle cx="-54" cy="86" r="7" fill="#ffd166"/><circle cx="54" cy="86" r="7" fill="#ffd166"/>', '<path d="M-60,6 C-68,-86 68,-86 60,6 C54,-22 32,-40 0,-52 C-32,-40 -54,-22 -60,6Z"/>'],
  couettes:['<g class="saute"><path d="M-54,-30 C-96,-44 -104,6 -86,26 C-74,20 -62,0 -52,-8Z"/><path d="M54,-30 C96,-44 104,6 86,26 C74,20 62,0 52,-8Z"/></g>', '<path d="' + CALOTTE + 'C56,-20 46,-30 30,-32 L16,-24 L2,-34 L-14,-24 L-30,-32 C-46,-30 -56,-20 -60,2Z"/><circle cx="-56" cy="-26" r="8" fill="#ff7d6b"/><circle cx="56" cy="-26" r="8" fill="#ff7d6b"/>'],
  boules:  ['<g class="saute"><circle cx="-50" cy="-58" r="29"/><circle cx="50" cy="-58" r="29"/></g>', '<path d="M-60,4 C-68,-82 68,-82 60,4 C54,-24 36,-40 0,-44 C-36,-40 -54,-24 -60,4Z"/><path d="M-41,-49 q8,-10 18,-7 M41,-49 q-8,-10 -18,-7" stroke="#ffd166" stroke-width="6" fill="none" stroke-linecap="round"/>'],
  chignons:['<g class="saute"><circle cx="-34" cy="-66" r="19"/><circle cx="34" cy="-66" r="19"/></g>', '<path d="M-60,4 C-68,-82 68,-82 60,4 C54,-24 36,-38 6,-42 L0,-60 L-6,-42 C-36,-38 -54,-24 -60,4Z"/>'],
  chignon: ['<circle cx="0" cy="-72" r="25"/><path d="M-62,-4 C-68,-80 68,-80 62,-4 L56,22 H-56Z"/>', '<path d="M-60,6 C-68,-84 68,-84 60,6 C58,-14 50,-28 30,-36 Q6,-44 -4,-42 C-36,-40 -54,-20 -60,6Z"/>']
};
var MOTIFS = {
  raies: '<path d="M-34,24 H34 M-35,42 H35 M-35,60 H35" stroke="#fff" stroke-opacity=".75" stroke-width="6"/>',
  pois: '<g fill="#fff" fill-opacity=".85"><circle cx="-16" cy="22" r="4"/><circle cx="8" cy="28" r="4"/><circle cx="-8" cy="44" r="4"/><circle cx="18" cy="48" r="4"/><circle cx="-22" cy="60" r="4"/></g>',
  coeur: '<path d="M0,52 C-24,36 -18,20 -8,20 Q0,20 0,28 Q0,20 8,20 C18,20 24,36 0,52Z" fill="#fff"/>',
  etoile: '<path transform="translate(0,38) scale(1.25)" d="M0-14l4 10 10 1-8 7 3 11-9-6-9 6 3-11-8-7 10-1z" fill="#ffd166"/>',
  eclair: '<path d="M6,16 L-12,40 H-1 L-6,60 L14,34 H3Z" fill="#fff"/>',
  numero: '<circle cx="0" cy="38" r="15" fill="#fff"/><path d="M-5,32 L2,28 V48" fill="none" stroke="' + E + '" stroke-width="4.5" stroke-linecap="round" stroke-linejoin="round"/>',
  fusee: '<g transform="translate(0,38) rotate(24)"><path d="M0,-22 C12,-12 11,6 8,14 H-8 C-11,6 -12,-12 0,-22Z" fill="#fff"/><circle cy="-4" r="4.5" fill="#5b99d4"/><path d="M-8,6 L-16,18 L-7,14Z M8,6 L16,18 L7,14Z" fill="#ff7d6b"/><path d="M-4,16 L0,28 L4,16Z" fill="#ff7d6b"/></g>'
};

/* o : { pose, t (tourne la tête : -1 gauche, 1 droite), assis, z, tient (dessin tenu), bandeau } */
function enfant(qui, emo, o) {
  o = o || {};
  var q = QUI[qui], e = P.EMO[emo] || P.EMO.calme, pose = o.pose || e.bras || 'bas', l = q.large || 1, t = o.t || 0;
  var J = q.roues ? 62 : o.assis ? 26 : (q.jambes || 60), B = q.buste || 68, cou = -(J + B), tete = cou - 44, h = '', x = e.x || [];
  // les jambes
  var jupe = q.robe && !o.assis, peauJ = q.robe ? q.peau : q.bas;
  if (q.roues) h += '<g><rect x="-40" y="-150" width="80" height="96" rx="14" fill="#4b4670"/><path d="M-44,-150 h-14 M44,-150 h14" stroke="#4b4670" stroke-width="9" stroke-linecap="round"/></g>';
  if (o.assis || q.roues) h += '<path d="M-14,' + (-J + 6) + ' Q-34,' + (-J + 4) + ' -30,' + (q.roues ? -22 : -8) + ' M14,' + (-J + 6) + ' Q34,' + (-J + 4) + ' 30,' + (q.roues ? -22 : -8) + '" fill="none" stroke="' + peauJ + '" stroke-width="22" stroke-linecap="round"/>' +
    '<ellipse cx="-32" cy="' + (q.roues ? -12 : -6) + '" rx="17" ry="9" fill="' + q.pieds + '" stroke="' + E + '" stroke-opacity=".25" stroke-width="2"/><ellipse cx="32" cy="' + (q.roues ? -12 : -6) + '" rx="17" ry="9" fill="' + q.pieds + '" stroke="' + E + '" stroke-opacity=".25" stroke-width="2"/>';
  else {
    var pas = pose === 'marche' || o.court ? 12 : 0;
    h += '<path d="M' + -14 * l + ',' + (-J + 4) + ' L' + (-15 * l - pas) + ',-10 M' + 14 * l + ',' + (-J + 4) + ' L' + (15 * l + pas) + ',' + (-10 - pas / 2) + '" stroke="' + peauJ + '" stroke-width="' + (q.robe ? 13 : 20) + '" stroke-linecap="round" fill="none"/>' +
      '<ellipse cx="' + (-18 * l - pas) + '" cy="-7" rx="17" ry="9" fill="' + q.pieds + '" stroke="' + E + '" stroke-opacity=".25" stroke-width="2"/><ellipse cx="' + (18 * l + pas) + '" cy="' + (-7 - pas / 2) + '" rx="17" ry="9" fill="' + q.pieds + '" stroke="' + E + '" stroke-opacity=".25" stroke-width="2"/>';
  }
  var arriere = COUPES[q.coupe][0], avant = COUPES[q.coupe][1], ch = 'fill="' + q.cheveux + '"';
  h = '<g ' + ch + ' transform="translate(0,' + tete + ')">' + arriere + '</g>' + h + bras(q, pose, cou + 14, false, l);
  // le buste
  h += '<path d="M' + -26 * l + ',' + (cou - 2) + ' Q0,' + (cou - 8) + ' ' + 26 * l + ',' + (cou - 2) + ' Q' + 37 * l + ',' + (cou + 4) + ' ' + 36 * l + ',' + (cou + 26) + (jupe ? ' L' + 48 * l + ',' + (-J + 20) + ' Q0,' + (-J + 32) + ' ' + -48 * l + ',' + (-J + 20) : ' L' + 35 * l + ',' + (-J + 6) + ' Q0,' + (-J + 14) + ' ' + -35 * l + ',' + (-J + 6)) + ' L' + -36 * l + ',' + (cou + 26) + ' Q' + -37 * l + ',' + (cou + 4) + ' ' + -26 * l + ',' + (cou - 2) + 'Z" fill="' + q.haut + '" stroke="' + E + '" stroke-opacity=".14" stroke-width="3"/>';
  if (q.motif && !o.pull) h += '<g transform="translate(0,' + cou + ')">' + MOTIFS[q.motif] + '</g>';
  if (q.cravate) h += '<path d="M-12,' + (cou - 4) + ' L0,' + (cou + 8) + ' L12,' + (cou - 4) + 'Z" fill="#fff"/><path d="M0,' + (cou + 6) + ' l8,8 -4,44 -4,8 -4,-8 -4,-44Z" fill="#ff7d6b"/>';
  if (o.pull) h += '<svg x="-32" y="' + (cou + 6) + '" width="64" height="64" viewBox="0 0 100 100">' + window.Lieux.HERISSON + '</svg>';
  if (q.roues) h += '<g fill="none"><ellipse cx="-58" cy="-46" rx="13" ry="46" stroke="' + E + '" stroke-width="8"/><ellipse cx="58" cy="-46" rx="13" ry="46" stroke="' + E + '" stroke-width="8"/><ellipse cx="-58" cy="-46" rx="7" ry="36" stroke="#ffd166" stroke-width="4"/><ellipse cx="58" cy="-46" rx="7" ry="36" stroke="#ffd166" stroke-width="4"/></g>';
  // la tête
  var lob = q.taches ? '<g fill="#c9825c" opacity=".6"><circle cx="-30" cy="8" r="2"/><circle cx="-37" cy="4" r="2"/><circle cx="-34" cy="13" r="2"/><circle cx="30" cy="8" r="2"/><circle cx="37" cy="4" r="2"/><circle cx="34" cy="13" r="2"/></g>' : '';
  h += '<g class="tete" transform="translate(0,' + tete + ')"><circle cx="-57" cy="5" r="11" fill="' + q.peau + '"/><circle cx="57" cy="5" r="11" fill="' + q.peau + '"/>' +
    '<path d="M0,-56 C40,-56 60,-32 59,2 C58,34 34,54 0,54 C-34,54 -58,34 -59,2 C-60,-32 -40,-56 0,-56Z" fill="' + q.peau + '" stroke="' + E + '" stroke-opacity=".12" stroke-width="3"/>' + lob +
    (q.barbe ? '<path d="M-58,4 C-56,40 -32,62 0,62 C32,62 56,40 58,4 C50,16 44,22 32,18 Q0,8 -32,18 C-44,22 -50,16 -58,4Z" ' + ch + '/><ellipse cx="' + t * 8 + '" cy="26" rx="21" ry="13" fill="' + q.peau + '"/>' : '') +
    '<g ' + ch + '>' + avant + '</g>' +
    '<g transform="translate(' + t * 9 + ',' + (q.barbe ? 9 : 12) + ') scale(.76)" class="v-' + emo + '">' + P.visage(regard(e, t)) +
    (q.lunettes ? '<g fill="#fff" fill-opacity=".14" stroke="' + E + '" stroke-width="5"><circle cx="-29" cy="-21" r="22"/><circle cx="29" cy="-21" r="22"/><path fill="none" d="M-7,-24 Q0,-29 7,-24"/></g>' : '') +
    (q.rides ? '<path d="M-52,-4 q-5,3 -7,8 M52,-4 q5,3 7,8" fill="none" stroke="' + E + '" stroke-opacity=".4" stroke-width="3" stroke-linecap="round"/>' : '') + '</g>' + signes(x) + '</g>';
  h += bras(q, pose, cou + 14, true, l);
  if (o.pans) h += '<rect x="-15" y="' + (cou + 34) + '" width="24" height="13" rx="6" fill="#fff" stroke="#e8708c" stroke-width="2.5" transform="rotate(-18 -3 ' + (cou + 40) + ')"/><path d="M-6,' + (cou + 41) + ' h6 M-3,' + (cou + 38) + ' v6" stroke="#e8708c" stroke-width="2.5"/>';
  if (o.tient && window.Lieux) {
    var m = BRAS[pose] || BRAS.tient, s = o.taille || 56, bx = pose === 'tient' ? 0 : pose === 'leve' ? -30 * l + m.g[2] : 30 * l + m.d[2], by = cou + 14 + (pose === 'tient' ? m.d[3] - 6 : pose === 'leve' ? m.g[3] : m.d[3]);
    h += window.Lieux.objet(o.tient, bx - s / 2, by - s * .72, s);
  }
  return { h: h, haut: (tete - 60) * (q.z || 1), tete: tete * (q.z || 1), z: q.z || 1 };
}
/* Le regard suit la tête : on voit qui regarde qui. */
function regard(e, t) {
  if (!t || !e.y || e.y.arc) return e;
  var y = {}, k; for (k in e.y) y[k] = e.y[k]; y.dx = t * 5;
  return { y: y, s: e.s, b: e.b, x: e.x };
}
/* Les petits signes autour de la tête : vapeur, étoiles, sueur. */
function signes(x) {
  var h = '';
  if (x.indexOf('vapeur') >= 0) h += '<g class="fume" fill="#fff" stroke="' + E + '" stroke-width="2.5" stroke-linejoin="round"><path d="M-84,-40 a7,7 0 0 1 3,-13 a9,9 0 0 1 16,0 a7,7 0 0 1 3,13z"/><path d="M64,-46 a7,7 0 0 1 3,-13 a9,9 0 0 1 16,0 a7,7 0 0 1 3,13z"/></g>';
  if (x.indexOf('etoiles') >= 0) h += '<g class="brille" fill="#ffd166" stroke="#e6a51e" stroke-width="1.5" stroke-linejoin="round"><path transform="translate(-78,-44)" d="M0-13l4 9 9 4-9 4-4 9-4-9-9-4 9-4z"/><path transform="translate(80,-38) scale(.75)" d="M0-13l4 9 9 4-9 4-4 9-4-9-9-4 9-4z"/></g>';
  if (x.indexOf('frisson') >= 0) h += '<g class="frisson" fill="none" stroke="' + E + '" stroke-opacity=".5" stroke-width="4" stroke-linecap="round"><path d="M-76,-22 q-6,7 0,14 t0,14"/><path d="M76,-22 q6,7 0,14 t0,14"/></g>';
  if (x.indexOf('traits') >= 0) h += '<g fill="none" stroke="' + E + '" stroke-opacity=".5" stroke-width="4.5" stroke-linecap="round"><path d="M0,-78 v-13 M-26,-74 l-7,-12 M26,-74 l7,-12"/></g>';
  return h;
}
/* La tête seule, dans un rond : pour les boutons. */
function portrait(qui, emo) {
  var p = enfant(qui, emo, { pose: 'bas' }), y = p.tete / p.z;
  return '<svg class="perso rondtete" viewBox="-86 ' + (y - 92) + ' 172 172" aria-hidden="true" focusable="false">' + p.h + '</svg>';
}

/* Biscuit. grand : comme on le voit quand on a peur. */
function chien(emo, monstre) {
  var c = monstre ? '#7a5140' : '#d79a5f', f2 = monstre ? '#523127' : '#a86f3e', v = monstre ? '#c9a48c' : '#fbe6cb';
  return '<g><g class="queue"><path d="M52,-52 q34,-14 30,-46" fill="none" stroke="' + f2 + '" stroke-width="15" stroke-linecap="round"/></g>' +
    '<ellipse cx="14" cy="-42" rx="46" ry="34" fill="' + c + '"/><ellipse cx="6" cy="-32" rx="26" ry="22" fill="' + v + '"/>' +
    '<g fill="' + c + '"><rect x="-26" y="-30" width="17" height="30" rx="8"/><rect x="2" y="-28" width="17" height="28" rx="8"/><rect x="36" y="-32" width="18" height="32" rx="8"/></g>' +
    '<g transform="translate(-22,-84)"><path d="M-34,-22 C-58,-18 -58,20 -44,28 C-34,22 -30,4 -26,-8Z M34,-22 C58,-18 58,20 44,28 C34,22 30,4 26,-8Z" fill="' + f2 + '"/><ellipse rx="38" ry="35" fill="' + c + '"/><ellipse cy="14" rx="23" ry="17" fill="' + v + '"/><ellipse cy="4" rx="9" ry="6.5" fill="' + E + '"/>' +
    (monstre
      ? '<g><circle cx="-15" cy="-10" r="9" fill="#ffe08a"/><circle cx="15" cy="-10" r="9" fill="#ffe08a"/><circle cx="-14" cy="-9" r="3.4" fill="' + E + '"/><circle cx="14" cy="-9" r="3.4" fill="' + E + '"/><path d="M-28,-24 L-6,-15 M28,-24 L6,-15" stroke="' + E + '" stroke-width="5" stroke-linecap="round"/><path d="M-26,14 Q0,6 26,14 Q20,38 0,38 Q-20,38 -26,14Z" fill="#7a2b45" stroke="' + E + '" stroke-width="2.5"/><path d="M-23,13 l5,9 5,-10 5,10 5,-11 5,11 5,-10 5,10 6,-9Z M-17,32 l5,-7 5,9 5,-9 5,9 5,-9 5,7Z" fill="#fff"/></g>'
      : '<g><circle cx="-14" cy="-8" r="5" fill="' + E + '"/><circle cx="14" cy="-8" r="5" fill="' + E + '"/><circle cx="-16" cy="-10" r="1.7" fill="#fff"/><circle cx="12" cy="-10" r="1.7" fill="#fff"/><path d="M0,10 v6 M-12,15 Q-6,23 0,16 Q6,23 12,15" fill="none" stroke="' + E + '" stroke-width="3" stroke-linecap="round"/><path d="M-6,20 Q0,17 6,20 Q8,34 0,35 Q-8,34 -6,20Z" fill="#ff8fa3"/></g>') +
    '</g><path d="M-44,-58 Q-22,-46 2,-58" fill="none" stroke="#ff7d6b" stroke-width="8" stroke-linecap="round"/><circle cx="-22" cy="-49" r="6" fill="#ffd166"/></g>';
}
window.Enfants = { QUI: QUI, BRAS: BRAS, enfant: enfant, portrait: portrait, chien: chien };
})();
