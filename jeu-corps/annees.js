/* Mon corps, quelle machine ! — six steps, one per school year (K52): the five missions added for the first years, their two
   engines (the cardboard puppet, the height chart), and the list that says which mission is in which step.
   A mission keeps its series (4, 7 or 9) and its number for ever: that is how the progress is saved. New ones go at the end. */
window.CorpsAnnees = function (T) {
'use strict';
var F = T.F, E = D.ENFANTS, melange = T.melange;
function trait(d, c, w, plus) { return '<path d="' + d + '" fill="none" stroke="' + c + '" stroke-width="' + w + '" stroke-linecap="round" stroke-linejoin="round"' + (plus || '') + '/>'; }
function k(c, s) { return D.g('scale(' + (s || 1) + ')', c); }

/* ---------- five pictures to put in order ---------- */
function mOrdre(items, consigne, picto) {
  var D5 = T.debout(), pl = D5 ? [[115, 130], [330, 130], [545, 130], [222, 376], [438, 376]] : [110, 305, 500, 695, 890].map(function (x) { return [x, 150]; });
  return { type: 'glisse', noms: false, cadre: [0, 0, 660, 880], pause: 2600, consigne: consigne, picto: picto,
    decor: pl.map(function (q, i) { return '<g transform="translate(' + q + ')"><rect x="-90" y="-112" width="180" height="224" rx="26" fill="#fff"/><rect class="trou" x="-90" y="-112" width="180" height="224" rx="26"/><text class="chip" y="26" style="font-size:74px" opacity=".2">' + (i + 1) + '</text></g>' + (i < 4 && !(D5 && i === 2) ? trait('M' + (q[0] + 97) + ' ' + q[1] + 'l9 0', '#3b2a4f', 5) : ''); }).join('') +
      (D5 ? '<rect class="plateau" x="10" y="500" width="640" height="372" rx="36"/>' : '<rect class="plateau" x="20" y="300" width="960" height="286" rx="36"/>'),
    cibles: items.map(function (o, i) { return { type: 't' + i, x: pl[i][0], y: pl[i][1], r: 96, ef: .96 }; }),
    pieces: T.ranger(items.map(function (o, i) { return { type: 't' + i, nom: o[0], svg: o[1], e: D5 ? .78 : 1.1, pr: 84, ok: o[2], aide: o[3] }; }), D5 ? [[115, 596], [330, 596], [545, 596], [222, 776], [438, 776]] : pl.map(function (q) { return [q[0], 444]; })) };
}
// a person at some age: the child's drawing, with a longer body and a smaller head as the years go by
function personne(e, l, h, t) { return D.g('translate(0,' + (-138 * h + 126 * t) + ') scale(' + l + ',' + h + ')', D.jambe(e, -1) + D.jambe(e, 1) + D.tronc(e) + D.bras(e, -1) + D.bras(e, 1)) + k(D.tete(e), t); }
function debout(c, haut, s) { return D.g('translate(0,' + (98 - haut * s) + ') scale(' + s + ')', c); }
function vie() {
  var e = E[1], gris = {}, ado = {}, x; for (x in e) { gris[x] = e[x]; ado[x] = e[x]; } gris.cheveux = '#e6e3ea'; gris.lunettes = true; gris.haut = '#8f7bd0'; gris.bas = '#5d5a70'; ado.haut = '#19b6a4';
  var grand = {}; for (x in e) grand[x] = e[x]; grand.haut = '#e8683f'; grand.bas = '#2f3270';
  return [
    ['le bébé', D.g('translate(0,-6)', '<ellipse cy="62" rx="44" ry="38" fill="#bfe3ff"/><ellipse cx="-38" cy="86" rx="26" ry="14" fill="' + e.peau + '"/><ellipse cx="38" cy="86" rx="26" ry="14" fill="' + e.peau + '"/><path d="M-34 50l-24 20M34 50l24 20" stroke="' + e.peau + '" stroke-width="17" stroke-linecap="round"/>' + D.g('translate(0,-52) scale(.72)', D.tete(e)) + '<circle cy="22" r="10" fill="#ff7f6b"/><circle cy="22" r="4.5" fill="#fff"/>'), 'D’abord le bébé : il ne sait pas encore marcher.', 'Le bébé ne marche pas encore : c’est le tout début.'],
    ['l’enfant', debout(D.enfant(e), 454, .33), 'Puis l’enfant : il court, il apprend, il perd ses dents de lait.', 'L’enfant est plus grand que le bébé, et plus petit que les autres.'],
    ['l’adolescent', debout(personne(ado, .9, 1.2, .82), 488, .36), 'Puis l’adolescent : son corps grandit très vite et change.', 'L’adolescent n’est plus un enfant, et pas encore un adulte.'],
    ['l’adulte', debout(personne(grand, 1.12, 1.3, .8) + trait('M-26 86q26 26 52 0', e.cheveux, 9), 512, .38), 'Puis l’adulte : il a fini de grandir.', 'L’adulte a fini de grandir. Il vient après l’adolescent.'],
    ['la personne âgée', debout(personne(gris, 1.1, 1.22, .8) + trait('M118 300c0-26 34-26 34 0M118 300V506', '#8a5a3c', 12), 490, .37), 'Enfin la personne âgée : ses cheveux sont devenus blancs. Elle a beaucoup de souvenirs !', 'Ses cheveux sont blancs : c’est la personne qui a vécu le plus longtemps.']
  ];
}
function robinet(eau) { return D.g('translate(-14,-62)', '<path d="M-52-14h62a34 34 0 0 1 34 34v10h-30v-6a10 10 0 0 0-10-10h-56z" fill="#c3cede" stroke="#8fa0b8" stroke-width="4"/><rect x="-26" y="-38" width="14" height="26" fill="#c3cede"/><rect x="-44" y="-46" width="50" height="14" rx="7" fill="#ff7f6b"/>' + (eau ? trait('M24 34v92', '#7cc4f5', 17) + trait('M21 40v80', '#d9f0ff', 4) : '')); }
function main(x, y, s, r) { return D.g('translate(' + x + ',' + y + ') rotate(' + (r || 0) + ') scale(' + s + ')', D.SENS.main()); }
function mousse(l) { return l.map(function (b) { return '<circle cx="' + b[0] + '" cy="' + b[1] + '" r="' + b[2] + '" fill="#fff" stroke="#a9d8f5" stroke-width="3"/>'; }).join(''); }
function lavage() {
  return [
    ['mouiller', robinet(1) + main(10, 54, .95), 'D’abord, on mouille ses mains.', 'L’eau d’abord : sur des mains sèches, le savon ne mousse pas.'],
    ['prendre du savon', main(0, 40, 1) + D.g('translate(0,-40)', '<rect x="-46" y="-26" width="92" height="52" rx="22" fill="#8fdcb0" stroke="#4fa878" stroke-width="4"/><rect x="-28" y="-12" width="56" height="24" rx="12" fill="#c9f2d9"/>'), 'Ensuite, on prend du savon.', 'Le savon vient quand les mains sont mouillées, et avant de frotter.'],
    ['frotter', main(-30, 16, .95, -24) + main(32, 22, .95, 24) + mousse([[-50, -36, 17], [-16, -50, 22], [24, -44, 18], [54, -30, 13], [-60, 62, 13], [8, 74, 17], [56, 70, 12]]), 'On frotte longtemps : la paume, le dos des mains, entre les doigts, les ongles.', 'On frotte quand il y a du savon : c’est là que la saleté se décolle.'],
    ['rincer', robinet(1) + main(10, 54, .95) + mousse([[-40, 84, 12], [-18, 98, 9], [46, 92, 13], [58, 66, 8]]), 'On rince : l’eau emporte le savon, la saleté et les microbes.', 'On rince après avoir frotté : l’eau emporte toute la mousse.'],
    ['sécher', main(-34, 4, .9, -16) + '<path d="M-20-78h94v150l-16-12-16 12-16-12-16 12-16-12-14 12z" fill="#ffd76e" stroke="#d99a1c" stroke-width="4"/>' + trait('M-8-50h70M-8-36h70', '#fff', 7), 'Et on sèche bien ses mains. Elles sont toutes propres !', 'La serviette sert à la toute fin, quand il n’y a plus de mousse.']
  ];
}

/* ---------- the cardboard puppet ---------- */
var JO = { eg: ['l’épaule', -62, 186], ed: ['l’épaule', 62, 186], cg: ['le coude'], cd: ['le coude'], hg: ['la hanche', -36, 336], hd: ['la hanche', 36, 336], gg: ['le genou'], gd: ['le genou'] };
var HAUTS = { eg: 'cg', ed: 'cd', hg: 'gg', hd: 'gd' }, LONG = { eg: 92, ed: 92, cg: 92, cd: 92, hg: 102, hd: 102, gg: 104, gd: 104 }, ORDRE = ['eg', 'ed', 'cg', 'cd', 'hg', 'hd', 'gg', 'gd'];
function signe(j) { return j.charAt(1) === 'g' ? 1 : -1; }
function pantin(a, pour) {   // a: the angle of each joint in degrees, 0 = straight down, positive = outwards
  function bout(j, c, w, pieds) { var l = LONG[j]; return trait('M0 0V' + l, '#8a5a2c', w + 7) + trait('M0 0V' + l, c, w) + (pieds || '') + (pour ? '<path class="prise-p" data-j="' + j + '" d="M0 12V' + (l + 18) + '" stroke="#000" stroke-opacity="0" stroke-width="' + (w + 30) + '" stroke-linecap="round" fill="none"/>' : ''); }
  function clou(j) { return '<circle class="clou" data-j="' + j + '" r="12" fill="#ffc54a" stroke="#8a5a2c" stroke-width="4"/>'; }
  function membre(h) {
    var b = HAUTS[h], bras = h.charAt(0) === 'e', c = bras ? '#f0b063' : '#e39a4a', w = bras ? 34 : 40, fin = bras ? '<circle cy="' + (LONG[b] + 12) + '" r="21" fill="#f6c98c" stroke="#8a5a2c" stroke-width="4"/>' : '<ellipse cx="' + -12 * signe(h) + '" cy="' + (LONG[b] + 8) + '" rx="32" ry="17" fill="#c9762e" stroke="#8a5a2c" stroke-width="4"/>';
    return '<g class="seg" data-s="' + h + '" transform="translate(' + JO[h][1] + ',' + JO[h][2] + ') rotate(' + a[h] * signe(h) + ')">' + bout(h, c, w) +
      '<g class="seg" data-s="' + b + '" transform="translate(0,' + LONG[h] + ') rotate(' + a[b] * signe(b) + ')">' + bout(b, c, w - 4, fin) + clou(b) + '</g>' + (bras ? clou(h) : '') + '</g>';
  }
  return membre('hg') + membre('hd') + '<path d="M-66 156h132l-14 196h-104z" fill="#f6c98c" stroke="#8a5a2c" stroke-width="5" stroke-linejoin="round"/>' + trait('M-40 190h80M-36 220h72M-34 250h68', '#e39a4a', 5) + D.au(clou('hg'), -36, 336) + D.au(clou('hd'), 36, 336) +
    '<circle cy="92" r="60" fill="#f6c98c" stroke="#8a5a2c" stroke-width="5"/><circle cx="-22" cy="84" r="7" fill="#3b2a4f"/><circle cx="22" cy="84" r="7" fill="#3b2a4f"/>' + trait('M-20 112q20 18 40 0', '#b5453c', 5) + '<circle cx="-38" cy="106" r="8" fill="#ff8f7a" opacity=".6"/><circle cx="38" cy="106" r="8" fill="#ff8f7a" opacity=".6"/>' + membre('eg') + membre('ed');
}
function pose(l) { var a = {}; ORDRE.forEach(function (j, i) { a[j] = l[i]; }); return a; }
var POSES = [
  [pose([145, 145, 0, 0, 0, 0, 0, 0]), 'Le pantin crie hourra ! Lève ses bras comme sur le modèle.'],
  [pose([90, 90, 90, 90, 0, 0, 0, 0]), 'Il montre ses muscles ! Cette fois, plie aussi les coudes.'],
  [pose([90, 90, 90, -90, 60, 60, -60, -60]), 'Il saute comme une grenouille ! Plie les genoux, et regarde bien chaque bras.']
];
var AIDES = {   // shoulder, hip: not high enough, too high; elbow, knee: not bent enough, too bent, wrong way
  e: ['Encore ! Lève plus haut le bras, à partir de l’épaule.', 'C’est trop haut. Baisse un peu le bras.'],
  h: ['Encore ! Lève plus haut la jambe, à partir de la hanche.', 'C’est trop haut. Baisse un peu la jambe.'],
  c: ['Plie encore le coude : regarde le modèle.', 'C’est trop plié. Tends un peu le coude.', 'Le coude se plie de l’autre côté : regarde le modèle.'],
  g: ['Plie encore le genou : regarde le modèle.', 'C’est trop plié. Tends un peu le genou.', 'Le genou se plie de l’autre côté : regarde le modèle.']
};
function moteurPantin(m, fin) {
  var D5 = T.debout(), f = D5 ? F(330, 0, 1.06) : F(330, 14, 1), mo = D5 ? F(330, 628, .42) : F(800, 150, .58), i = 0, a = pose([12, 12, 0, 0, 0, 0, 0, 0]), tenu = null, bloque = false, err = 0;
  T.monter((D5 ? '' : T.rond(330, 300, 292)) + '<g transform="' + f.tr + '" id="pantin"></g><g id="modele"></g>', [20, 0, 620, 880]); T.etapes(POSES.length);
  function dessine() {
    var P = T.$('#pantin'); if (!P.innerHTML) P.innerHTML = pantin(a, true);
    ORDRE.forEach(function (j) { var h = JO[j].length > 1, s = T.$('#pantin .seg[data-s="' + j + '"]'), par = j === 'cg' ? 'eg' : j === 'cd' ? 'ed' : j === 'gg' ? 'hg' : 'hd'; s.setAttribute('transform', 'translate(' + (h ? JO[j][1] : 0) + ',' + (h ? JO[j][2] : LONG[par]) + ') rotate(' + a[j] * signe(j) + ')'); T.$('#pantin .clou[data-j="' + j + '"]').setAttribute('fill', juste(j) ? '#49c46f' : '#ffc54a'); });
  }
  function juste(j) { return Math.abs(a[j] - POSES[i][0][j]) < 16; }
  function parent(j) { for (var h in HAUTS) if (HAUTS[h] === j) return h; return null; }
  // where a joint is, and the direction of its segment, in the puppet's own drawing
  function lieu(j, angles) { var h = parent(j), A = angles || a; if (!h) return { x: JO[j][1], y: JO[j][2], d: A[j] * signe(j) }; var d = A[h] * signe(h), r = d * Math.PI / 180; return { x: JO[h][1] - Math.sin(r) * LONG[h], y: JO[h][2] + Math.cos(r) * LONG[h], d: d + A[j] * signe(j) }; }
  function point(j, d, part) { var L = lieu(j), r = (d === undefined ? L.d : d) * Math.PI / 180, n = LONG[j] * (part || .7); return f(L.x - Math.sin(r) * n, L.y + Math.cos(r) * n); }
  function demander() {
    bloque = false; err = 0; T.$('#modele').innerHTML = '<rect x="' + (mo(0, 0)[0] - (D5 ? 250 : 180)) + '" y="' + (D5 ? 600 : 96) + '" width="' + (D5 ? 500 : 360) + '" height="' + (D5 ? 272 : 420) + '" rx="30" fill="#fff" stroke="#3b2a4f" stroke-width="3"/><g transform="' + mo.tr + '">' + pantin(POSES[i][0]) + '</g><text class="chip" x="' + (D5 ? 150 : 800) + '" y="' + (D5 ? 646 : 140) + '">le modèle</text>';
    dessine(); T.consigne(POSES[i][1], D.svg(D.OBJ.doigt()));
  }
  function conseil(j) {
    var v = POSES[i][0][j], A = AIDES[j.charAt(0)];
    if (JO[j].length > 1) return a[j] < v ? A[0] : A[1];
    if (v * a[j] < 0 && Math.abs(v) > 20) return A[2];
    return Math.abs(a[j]) < Math.abs(v) ? A[0] : A[1];
  }
  // a folded forearm lies over the upper arm: the finger takes the limb it is nearest to
  function proche(q) {
    var m = null, d = 1e9; ORDRE.forEach(function (j) { var A = point(j, undefined, .22), B = point(j, undefined, 1.1), x = B[0] - A[0], y = B[1] - A[1], u = Math.max(0, Math.min(1, ((q.x - A[0]) * x + (q.y - A[1]) * y) / (x * x + y * y))), e = Math.hypot(q.x - A[0] - u * x, q.y - A[1] - u * y); if (e < d) { d = e; m = j; } });
    return m;
  }
  T.scene.onpointerdown = function (ev) { if (bloque || tenu || !ev.target.closest('.prise-p')) return; tenu = { j: proche(T.pt(ev)), id: ev.pointerId }; try { T.scene.setPointerCapture(ev.pointerId); } catch (e) {} T.sons.prend(); ev.preventDefault(); };
  T.scene.onpointermove = function (ev) {
    if (!tenu || ev.pointerId !== tenu.id) return; var q = T.pt(ev), j = tenu.j, L = lieu(j), c = f(L.x, L.y), h = parent(j), v = Math.atan2(-(q.x - c[0]), q.y - c[1]) * 180 / Math.PI;
    v = (v - (h ? a[h] * signe(h) : 0)) * signe(j); while (v > 200) v -= 360; while (v < -160) v += 360;
    a[j] = j.charAt(0) === 'e' ? Math.max(-20, Math.min(175, v)) : j.charAt(0) === 'h' ? Math.max(-15, Math.min(100, v)) : Math.max(-130, Math.min(130, v)); dessine();
  };
  T.scene.onpointerup = T.scene.onpointercancel = function (ev) {
    if (!tenu || ev.pointerId !== tenu.id) return; var j = tenu.j, L, p, t; tenu = null;
    if (juste(j)) {
      a[j] = POSES[i][0][j]; dessine(); L = lieu(j); p = f(L.x, L.y); T.sons.pose(); T.etincelles(p[0], p[1]); T.bulle(p[0], p[1] - 40, JO[j][0]);
      if (ORDRE.every(juste)) { bloque = true; ORDRE.forEach(function (x) { a[x] = POSES[i][0][x]; }); dessine(); T.etapeFaite(i); t = ['Hourra ! Le bras tourne autour de l’épaule.', 'Bravo ! Le coude plie le bras en deux.', 'Bravo ! Tu as plié les épaules, les coudes, les hanches et les genoux.'][i]; T.dire(t); T.montrer(t); i++; if (i < POSES.length) T.apres(2400, demander); else { i--; T.apres(2600, fin); } }
    } else { err++; if (Math.abs(a[j]) > 2 || POSES[i][0][j]) { T.sons.oups(); t = conseil(j); T.dire(t); T.montrer(t); if (err > 2) { p = point(j); L = point(j, lieu(j, autre(j)).d); T.mainAide(p[0], p[1], L[0], L[1]); } } }
  };
  function autre(j) { var b = {}, x; for (x in a) b[x] = a[x]; b[j] = POSES[i][0][j]; return b; }
  T.sonde(function () { var j = ORDRE.filter(function (x) { return !juste(x); })[0]; if (!j) return { type: 'pantin', bloque: true, reste: POSES.length - i }; var d = lieu(j, autre(j)).d; return { type: 'pantin', bloque: bloque, reste: POSES.length - i, j: j, de: point(j, undefined, .55), a: point(j, d, .55), faux: point(j, d + (lieu(j).d > d ? -40 : 40), .55) }; });
  demander();
}

/* ---------- the height chart ---------- */
var TAILLE = [[5, 110], [6, 116], [7, 122]], QUEST = [
  { q: 'Entre 5 ans et 6 ans, de combien * a-t-il grandi ?', bon: '6 cm', ok: 'De 110 à 116, il y a 6 : il a grandi de 6 cm.', faux: [['116 cm', '116 cm, c’est sa taille à 6 ans. Pour savoir de combien il a grandi, compte de 110 jusqu’à 116.'], ['10 cm', 'Regarde les deux traits : 110, puis 116. Compte 111, 112, 113… jusqu’à 116.']] },
  { q: 'Et depuis ses 5 ans, de combien * a-t-il grandi en tout ?', bon: '12 cm', ok: 'De 110 à 122, il y a 12 : 6 cm la première année, et encore 6 cm la deuxième.', faux: [['6 cm', '6 cm, c’est en une seule année. Il s’est passé deux ans, de 5 ans à 7 ans.'], ['22 cm', 'De 110 à 120, il y a 10. Puis encore 2 jusqu’à 122. Combien en tout ?']] }];
function moteurToise(m, fin) {
  var e = E[1], D5 = T.debout(), SOL = 566, PX = 3.7, X = 330, i = 0, cm = 138, prise = null, bloque = false, pos = {}, marques = '';
  function y(c) { return SOL - c * PX; }
  T.monter('<rect x="60" y="14" width="500" height="576" rx="36" fill="#fff"/><rect x="60" y="' + SOL + '" width="500" height="24" fill="#d9b48a"/><rect x="92" y="' + y(142) + '" width="66" height="' + 142 * PX + '" fill="#ffe7a8" stroke="#3b2a4f" stroke-width="3"/>' +
    [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14].map(function (d) { return trait('M158 ' + y(d * 10) + 'h-22', '#3b2a4f', 4) + (d < 14 ? trait('M158 ' + y(d * 10 + 5) + 'h-12', '#3b2a4f', 2.5) : '') + (d ? '<text class="chip" style="font-size:20px" x="114" y="' + (y(d * 10) + 7) + '">' + d * 10 + '</text>' : ''); }).join('') +
    '<g id="marques"></g><g id="enfantT"></g><g id="planche"></g><g id="carnet"></g><g id="reponses"></g>', [40, 0, 540, 880]); T.etapes(TAILLE.length + QUEST.length);
  // the notebook: one line per birthday, filled by the child's own measures
  function carnet() {
    var x = D5 ? 60 : 610, yy = D5 ? 604 : 20, w = D5 ? 500 : 360, c = D5 ? w / 3 : 0;
    T.$('#carnet').innerHTML = '<rect x="' + x + '" y="' + yy + '" width="' + w + '" height="' + (D5 ? 130 : 236) + '" rx="26" fill="#fff" stroke="#3b2a4f" stroke-width="3"/>' + TAILLE.map(function (t, n) {
      var su = n < i, cx = D5 ? x + c * (n + .5) : x + 90, y1 = D5 ? yy + 48 : yy + 58 + n * 74, x2 = D5 ? cx : x + 255, y2 = D5 ? yy + 98 : y1;
      return (n ? trait(D5 ? 'M' + (x + c * n) + ' ' + (yy + 22) + 'v86' : 'M' + (x + 26) + ' ' + (y1 - 47) + 'h' + (w - 52), '#d9d3e4', 3) : '') + '<text class="chip" x="' + cx + '" y="' + y1 + '" style="font-size:28px">' + t[0] + ' ans</text><text class="chip" x="' + x2 + '" y="' + y2 + '" style="font-size:' + (D5 ? 32 : 36) + 'px;fill:' + (su ? '#0e7d70' : '#b9b2c6') + '">' + (su ? t[1] + ' cm' : '? cm') + '</text>';
    }).join('');
  }
  function planche() { T.$('#planche').innerHTML = i < TAILLE.length ? '<g transform="translate(0,' + y(cm) + ')"><rect x="134" y="-17" width="316" height="17" rx="5" fill="#ff7f6b" stroke="#3b2a4f" stroke-width="3"/><rect x="436" y="-44" width="116" height="48" rx="14" fill="#3b2a4f"/><text class="chip" x="494" y="-11" style="fill:#fff;font-size:25px">' + Math.round(cm) + ' cm</text><rect id="poignee" x="60" y="-64" width="500" height="92" fill="#000" fill-opacity="0"/></g>' : ''; }
  function enfant(n) { var t = TAILLE[Math.min(n, TAILLE.length - 1)], s = t[1] * PX / 454; T.$('#enfantT').innerHTML = D.g('translate(' + X + ',' + y(t[1]) + ') scale(' + s + ')', D.enfant(e, { classe: '' })); }
  function demander() {
    bloque = false; carnet();
    if (i < TAILLE.length) { cm = 138; enfant(i); planche(); T.consigne((i ? 'Un an plus tard, ' : '') + e.nom + ' a ' + TAILLE[i][0] + ' ans. Descends la planche jusqu’à toucher sa tête.', D.svg(D.OBJ.doigt())); return; }
    planche(); var Q = QUEST[i - TAILLE.length], l = melange([[Q.bon]].concat(Q.faux)); pos = {};
    T.$('#reponses').innerHTML = l.map(function (r, n) { var x = D5 ? 130 + n * 180 : 790, yy = D5 ? 800 : 330 + n * 96; pos[r[0]] = [x, yy]; return '<g class="rep" role="button" aria-label="' + r[0] + '" data-r="' + r[0] + '" transform="translate(' + x + ',' + yy + ')"><rect x="-84" y="-42" width="168" height="84" rx="24" fill="#fff" stroke="#3b2a4f" stroke-width="4"/><text class="chip" y="11" style="font-size:32px">' + r[0] + '</text></g>'; }).join('');
    T.consigne(Q.q.replace('*', e.nom), D.svg(D.OBJ.miniEnfant(e)));
  }
  function suite(t) { bloque = true; T.etapeFaite(i); T.dire(t); T.montrer(t); i++; carnet(); T.apres(2600, i < TAILLE.length + QUEST.length ? demander : fin); }
  T.scene.onpointerdown = function (ev) {
    if (bloque || prise) return; var q = T.pt(ev), r = ev.target.closest('.rep');
    if (r) {
      var Q = QUEST[i - TAILLE.length], v = r.dataset.r, t; if (r.classList.contains('ecarte')) return;
      if (v === Q.bon) { r.querySelector('rect').setAttribute('fill', '#bdeecb'); T.sons.pose(); T.etincelles(pos[v][0], pos[v][1]); suite(Q.ok); }
      else { T.sons.oups(); r.classList.add('ecarte'); r.setAttribute('opacity', '.4'); t = Q.faux.filter(function (x) { return x[0] === v; })[0][1]; T.dire(t); T.montrer(t); bloque = true; T.apres(900, function () { bloque = false; }); }
      return;
    }
    if (ev.target.id === 'poignee') { prise = { id: ev.pointerId, d: q.y - y(cm) }; try { T.scene.setPointerCapture(ev.pointerId); } catch (x) {} T.sons.prend(); ev.preventDefault(); }
  };
  T.scene.onpointermove = function (ev) { if (!prise || ev.pointerId !== prise.id) return; cm = Math.max(TAILLE[i][1], Math.min(141, (SOL - (T.pt(ev).y - prise.d)) / PX)); planche(); };
  T.scene.onpointerup = T.scene.onpointercancel = function (ev) {
    if (!prise || ev.pointerId !== prise.id) return; prise = null; var t = TAILLE[i], dit;
    if (cm - t[1] < 1.6) {
      cm = t[1]; planche(); T.sons.pose(); T.etincelles(X, y(cm)); marques += trait('M158 ' + y(cm) + 'h286', '#19b6a4', 4, ' stroke-dasharray="2 9"') + '<text class="chip" x="494" y="' + (y(cm) + 9) + '" style="font-size:19px;fill:#0e7d70">' + t[0] + ' ans : ' + cm + '</text>';
      T.apres(1500, function () { var g = T.$('#marques'); if (g) g.innerHTML = marques; }); suite('À ' + t[0] + ' ans, ' + e.nom + ' mesure ' + cm + ' cm.');
    } else { T.sons.oups(); dit = 'La planche ne touche pas encore sa tête : on lirait un nombre trop grand. Descends-la encore.'; T.dire(dit); T.montrer(dit); }
  };
  T.sonde(function () { if (i < TAILLE.length) return { type: 'toise', bloque: bloque, reste: 9 - i, de: [X, y(cm) - 8], a: [X, y(TAILLE[i][1]) + 30], faux: [X, y((cm + TAILLE[i][1]) / 2) - 8] }; var Q = QUEST[Math.min(QUEST.length - 1, i - TAILLE.length)]; return { type: 'toise', bloque: bloque, reste: 9 - i, bon: pos[Q.bon], faux: pos[Q.faux[0][0]] }; });
  demander();
}

/* ---------- my teeth: what each one is for, the wobbly one and the new one ---------- */
function mMesDents() {
  // from the back of the mouth to the front, then the other side: kind, width, height
  var H = [['molaire', 92, 76], ['molaire', 88, 80], ['canine', 62, 92], ['incisive', 62, 84], ['incisive', 78, 92]], formes = { molaire: '', canine: '', incisive: '', bouge: '', neuve: '' }, cs = { molaire: [], canine: [], incisive: [], bouge: [], neuve: [] }, dessin = '', HY = 210, BY = 402;
  function dent(t, w, h, x, haut, sorte) {
    var s = haut ? 1 : -1, y0 = haut ? HY : BY, c = '#fffdf6', d = t === 'canine' ? 'M' + -w / 2 + ' 0C' + -w / 2 + ' ' + h * .5 + ' -10 ' + h + ' 0 ' + h + 'S' + w / 2 + ' ' + h * .5 + ' ' + w / 2 + ' 0z' : t === 'molaire' ? 'M' + -w / 2 + ' 0v' + (h - 20) + 'q0 20 18 20q12 0 ' + (w / 2 - 18) + '-9q' + (w / 2 - 30) + ' 9 ' + (w / 2 - 18) + ' 9q18 0 18-20v' + -(h - 20) + 'z' :
      sorte === 'neuve' ? 'M' + -w / 2 + ' 0v' + h + 'l' + w / 6 + '-7l' + w / 6 + ' 7l' + w / 6 + '-7l' + w / 6 + ' 7l' + w / 6 + '-7l' + w / 6 + ' 7v' + -h + 'z' : 'M' + -w / 2 + ' 0v' + (h - 12) + 'q0 12 12 12h' + (w - 24) + 'q12 0 12-12v' + -(h - 12) + 'z';
    var tr = 'translate(' + x + ',' + y0 + ') scale(1,' + s + ')' + (sorte === 'bouge' ? ' rotate(13)' : ''), z = sorte || t;
    dessin += '<g transform="' + tr + '">' + '<g' + (sorte === 'bouge' ? ' class="branle"' : '') + '><path d="' + d + '" fill="' + c + '" stroke="#d3c2aa" stroke-width="4"/>' + (t === 'molaire' ? trait('M-20 ' + (h - 24) + 'q20 12 40 0', '#dccbb2', 4) : '') + '</g></g>';
    formes[z] += '<g transform="' + tr + '"><rect x="' + (-w / 2 - 2) + '" y="-6" width="' + (w + 4) + '" height="' + (h + 14) + '"/></g>'; cs[z].push([x, y0 + s * h / 2]);
  }
  [1, 0].forEach(function (haut) { [-1, 1].forEach(function (c) { var x = haut ? 384 : 372; H.forEach(function (t, n) { var w = t[1] * (haut ? 1 : .96), xx = 480 + c * (x - w / 2); x -= w; var sorte = !haut && c < 0 && n === 4 ? 'bouge' : haut && c > 0 && n === 4 ? 'neuve' : ''; dent(t[0], w - 4, sorte === 'neuve' ? 46 : sorte === 'bouge' ? 74 : t[2] * (haut ? 1 : .88), xx, haut, sorte); }); }); });
  function z(id, nom, ca, role) { return { id: id, nom: nom, ca: ca, role: role, forme: formes[id], cs: cs[id], r: id === 'molaire' ? 46 : 36 }; }
  var zones = [z('incisive', 'les incisives', 'ce sont les incisives', 'elles coupent'), z('canine', 'les canines', 'ce sont les canines', 'elles déchirent'), z('molaire', 'les molaires', 'ce sont les molaires', 'elles écrasent'), z('bouge', 'la dent qui bouge', 'c’est une dent de lait qui bouge', 'elle va bientôt tomber'), z('neuve', 'la dent neuve', 'c’est une dent neuve', 'elle n’a pas fini de sortir')];
  var Q = { incisive: ['Tu croques dans une pomme. Quelles dents la coupent, comme des ciseaux ?', 'Les incisives, devant : plates et fines, elles coupent.', 'pomme'], canine: ['Le pain est un peu dur. Quelles dents pointues le déchirent ?', 'Les canines : elles sont pointues, elles déchirent.', 'pain'], molaire: ['Tu mâches une carotte. Quelles grosses dents l’écrasent ?', 'Les molaires, au fond : larges et plates, elles écrasent.', 'carotte'],
    bouge: ['Une dent de lait bouge ! Laquelle va bientôt tomber ?', 'Oui, celle-ci ! Une dent définitive pousse dessous et va prendre sa place.'], neuve: ['Une dent définitive vient de percer. Laquelle n’a pas fini de sortir ?', 'Oui ! Elle est encore courte, et son bord a de petites vagues. Elle est là pour toute la vie.'] };
  var haut = T.debout() ? 1.5 : 1;   // upright screen: a mouth wide open
  if (haut > 1) zones.forEach(function (o) { o.forme = '<g transform="scale(1,1.5)">' + o.forme + '</g>'; o.cs = o.cs.map(function (c) { return [c[0], c[1] * 1.5]; }); });
  return { type: 'touche', roles: true, f: F(0, 0, 1), zones: zones, cadre: [66, 100, 828, 770],
    decor: '<g transform="scale(1,' + haut + ')"><path d="M480 84C250 70 84 160 76 300c6 150 180 236 404 236s398-86 404-236C876 160 710 70 480 84z" fill="#d9626b"/><path d="M480 138C290 130 116 180 112 300c6 122 160 184 368 184s362-62 368-184C844 180 670 130 480 138z" fill="#7a2a3a"/><ellipse cx="480" cy="440" rx="190" ry="60" fill="#ef8d93"/><path d="M100 226C140 130 300 118 480 118s340 12 380 108v4H100z" fill="#f7a5ab"/><path d="M104 388C150 490 300 506 480 506s330-16 376-118v-4H104z" fill="#f7a5ab"/>' + dessin + '</g>',
    etapes: melange(['incisive', 'canine', 'molaire']).concat(melange(['bouge', 'neuve'])).map(function (id) { return { z: id, dit: Q[id][0], ok: Q[id][1], picto: Q[id][2] ? D.svg(D.OBJ[Q[id][2]]()) : undefined }; }) };
}

var dentIcone = '<path d="M-34-20C-38-46-10-44 0-34 10-44 38-46 34-20 32 4 28 42 17 42 8 42 10 14 0 12-10 14-8 42-17 42-28 42-32 4-34-20z" fill="#fff" stroke="#bcd4e2" stroke-width="4"/>';
return {
  moteurs: { pantin: moteurPantin, toise: moteurToise },
  plus: {
    4: [
      { e: 2, titre: 'Les mains propres', icone: k(D.SENS.main(), .95), savoir: 'On se lave les mains avant de manger et après être allé aux toilettes.', creer: function () { return mOrdre(lavage(), 'Comment se lave-t-on les mains ? Remets les images dans l’ordre.', D.svg(D.OBJ.bulles())); } },
      { e: 0, titre: 'Le pantin en carton', icone: D.g('translate(0,-48) scale(.18)', pantin(POSES[1][0])), savoir: 'Ton corps se plie seulement aux articulations : l’épaule, le coude, la hanche, le genou…', creer: function () { return { type: 'pantin' }; } },
      { e: 1, titre: 'Du bébé au grand-père', icone: D.g('translate(0,-46) scale(.2)', D.enfant(E[1])), savoir: 'Tout le monde naît, grandit, puis vieillit. Toi aussi, tu as été un tout petit bébé !', creer: function () { return mOrdre(vie(), 'Voici la même personne à cinq âges. Range les images, du plus jeune au plus âgé.', D.svg(D.OBJ.miniEnfant(E[1]))); } }
    ],
    7: [
      { e: 3, titre: 'Mes dents', icone: dentIcone, savoir: 'On a 20 dents de lait. Les dents définitives, elles, ne repoussent pas : brosse-les matin et soir !', creer: mMesDents },
      { e: 1, titre: 'Comme j’ai grandi !', icone: '<rect x="-36" y="-44" width="22" height="88" rx="4" fill="#ffe7a8" stroke="#3b2a4f" stroke-width="3"/>' + trait('M-22-30h8M-22-14h8M-22 2h8M-22 18h8', '#3b2a4f', 3) + D.g('translate(14,-32) scale(.16)', D.enfant(E[1])) + trait('M-14-36h52', '#ff7f6b', 7), savoir: 'Entre 5 et 10 ans, un enfant grandit d’à peu près 6 cm par an. Chacun grandit à son rythme.', creer: function () { return { type: 'toise' }; } }
    ]
  },
  // the six steps: [series, number of the mission]
  ETAPES: [
    ['Mon corps, de la tête aux pieds', [[4, 0], [4, 1], [4, 2], [4, 3], [4, 5], [4, 7], [4, 8], [4, 9]]],
    ['Je sens, je bouge, je grandis', [[4, 4], [4, 10], [4, 11], [4, 6], [4, 12]]],
    ['Mes dents, mes repas, ma taille', [[7, 10], [7, 2], [7, 7], [7, 11], [7, 8]]],
    ['Les os, les muscles et le cœur', [[7, 0], [7, 1], [9, 1], [7, 5], [7, 9]]],
    ['Digérer, respirer, réagir', [[7, 3], [7, 4], [7, 6], [9, 4], [9, 0], [9, 2]]],
    ['Le sang, l’œil et les grands calculs', [[9, 3], [9, 5], [9, 6], [9, 7], [9, 8], [9, 9]]]
  ]
};
};
