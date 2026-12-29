// Contrôle des missions : node verifier.js
// Les cartes sont tirées au sort : pour chaque étape, on rejoue les 300 premières séries et on résout chaque carte
// avec un solveur écrit ici, à part. Il faut que la carte soit jouable et qu'elle n'ait qu'une seule bonne réponse.
'use strict';
var D = require('./grands.js'), C = require('./cartes.js'), X;
X = require('./dessins.js').TRESOR_DESSINS;
var SERIES = 300, erreurs = 0, total = 0, tirages = 0;
if (D.temp.length !== 4 || !D.temp.every(function (t) { return /\S+ [!…]? ?\S+ \S+/.test(t) && /[.]$/.test(t); })) { erreurs++; console.log('  FAUX chaud ou froid : à 4 ans, chaque température doit dire où est le trésor'); }
var HAUT = { N: [0, -1], E: [1, 0], S: [0, 1], O: [-1, 0] }, ROSE = 'NESO';
function dire(ok, quoi, detail) { total++; if (!ok) erreurs++; console.log((ok ? '  ok   ' : '  FAUX ') + quoi + (detail ? ' : ' + detail : '')); }
function k(c) { return c[0] + ',' + c[1]; }
function dans(c, w, h) { return c[0] >= 0 && c[1] >= 0 && c[0] < w && c[1] < h; }
function uniques(t) { return new Set(t).size === t.length; }
// le pas à l'écran quand la carte montre le nord sur un autre côté : calculé ici par rotation, sans cartes.js
function ecran(d, nord) { var v = HAUT[d], i; for (i = 0; i < (nord || 0); i++) v = [-v[1], v[0]]; return v; }
function suivre(depart, jambes, nord) { var c = depart.slice(), ch = [c.slice()]; jambes.forEach(function (j) { var v = ecran(j.d, nord), i; for (i = 0; i < j.n; i++) { c = [c[0] + v[0], c[1] + v[1]]; ch.push(c); } }); return ch; }
function symsDistincts(e) { return uniques(e.syms.map(function (s) { return s.x + ',' + s.y; })) && e.syms.every(function (s) { return D.symboles[s.s] && dans([s.x, s.y], e.w || e.n, e.h || e.n); }); }
function largeur(w, h, depart, passe) {   // les distances depuis une case
  var d = {}, file = [depart], c, v, i; d[k(depart)] = 0;
  while (file.length) { c = file.shift(); for (i = 0; i < 4; i++) { v = [c[0] + HAUT[ROSE[i]][0], c[1] + HAUT[ROSE[i]][1]]; if (dans(v, w, h) && !(k(v) in d) && passe(c, v, i)) { d[k(v)] = d[k(c)] + 1; file.push(v); } } }
  return d;
}
function trajetOk(e, nord) {
  var ch = suivre(e.depart, e.jambes, nord), fin = ch[ch.length - 1];
  if (!ch.every(function (c) { return dans(c, e.w, e.h); })) return 'le trajet sort de la carte';
  if (!uniques(ch.map(k))) return 'le trajet repasse sur ses pas';
  if (e.jambes.length !== e.jambes.filter(function (j, i) { return j.n >= 1 && (!i || (ROSE.indexOf(j.d) + ROSE.indexOf(e.jambes[i - 1].d)) % 2 === 1); }).length) return 'deux lignes droites de suite dans le même axe';
  if (k(fin) !== k(e.arrivee) || k(fin) === k(e.depart)) return 'arrivée fausse';
  if (JSON.stringify(ch) !== JSON.stringify(e.chemin)) return 'chemin dessiné différent du trajet';
  return '';
}

var CONTROLES = {
  ou: function (e) {
    var tous = [e.mot].concat(e.autres);
    if (!uniques(e.choix) || e.choix.length !== tous.length || e.choix[e.reponse] !== e.mot) return 'choix ou réponse incohérents';
    if (!tous.every(function (m) { return D.permis[e.objet].indexOf(m) >= 0 && D.mots[m]; })) return 'mot impossible à montrer avec ' + e.objet;
    if (tous.indexOf('acote') >= 0 && (tous.indexOf('gauche') >= 0 || tous.indexOf('droite') >= 0)) return '« à côté » et « à gauche / à droite » se confondent';
    if (!D.animaux[e.animal]) return 'animal inconnu';
    return '';
  },
  range: function (e) { return D.range[e.mot] && X.CACHETTES[e.mot] && Object.keys(D.range).join() === Object.keys(X.CACHETTES).join() ? '' : 'cachette inconnue'; },
  fleches: function (e) {
    var c = e.depart.slice(), vus = [k(c)], i, v;
    if (e.dirs.length !== e.n) return 'il manque des flèches';
    for (i = 0; i < e.dirs.length; i++) { v = HAUT[e.dirs[i]]; c = [c[0] + v[0], c[1] + v[1]]; if (!dans(c, e.w, e.h)) return 'les flèches sortent du quadrillage'; vus.push(k(c)); }
    return uniques(vus) ? '' : 'le chemin repasse sur une case';
  },
  plan: function (e) {
    if (e.objets.length !== e.n || !uniques(e.objets) || !e.objets.every(function (o) { return D.objets[o] && X.objets.indexOf(o) >= 0; })) return 'objets en double ou inconnus';
    if (e.objets.filter(function (o) { return o === e.cible; }).length !== 1) return 'la cible doit être une seule fois sur le plan';
    if (e.proches && !C.FAMILLES.some(function (f) { return f.every(function (o) { return e.objets.indexOf(o) >= 0; }) && f.indexOf(e.cible) >= 0; })) return 'pas de sosie sur le plan';
    return '';
  },
  laby: function (e) {
    var w = e.w, h = e.h, aretes = 0, x, y, i, v, d;
    for (y = 0; y < h; y++) for (x = 0; x < w; x++) for (i = 0; i < 4; i++) if (e.ouv[y * w + x] & (1 << i)) {
      v = [x + HAUT[ROSE[i]][0], y + HAUT[ROSE[i]][1]];
      if (!dans(v, w, h) || !(e.ouv[v[1] * w + v[0]] & (1 << ((i + 2) % 4)))) return 'un passage ne s’ouvre que d’un côté';
      aretes++;
    }
    d = largeur(w, h, e.depart, function (a, b, i) { return e.ouv[a[1] * w + a[0]] & (1 << i); });
    if (Object.keys(d).length !== w * h) return 'une partie du labyrinthe est fermée';
    if (aretes / 2 !== w * h - 1) return 'il y a une boucle : plusieurs chemins';
    if (!(d[k(e.tresor)] >= Math.min(w, h))) return 'le coffre est trop près du départ';
    return d[k(e.tresor)] === e.long ? '' : 'longueur annoncée fausse';
  },
  chaud: function (e) { return dans(e.tresor, e.w, e.h) && dans(e.depart, e.w, e.h) && k(e.tresor) !== k(e.depart) ? '' : 'trésor ou départ mal placés'; },

  cases: function (e) {
    if (!symsDistincts(e) || !uniques(e.syms.map(function (s) { return s.s; }))) return 'symboles mal posés';
    if (!dans(e.cible, e.w, e.h) || e.w > 8) return 'case hors de la carte';
    if (e.mode === 'lis' && e.syms.filter(function (s) { return s.s === e.sym && s.x === e.cible[0] && s.y === e.cible[1]; }).length !== 1) return 'le symbole demandé n’est pas dans la case';
    return '';
  },
  noeuds: function (e) {
    var c = e.cible;
    if (!(c[0] >= 0 && c[1] >= 0 && c[0] <= e.w && c[1] <= e.h) || c[0] === c[1]) return 'point hors de la grille, ou ambigu';
    if (e.mode !== 'lis') return '';
    if (e.choix.length !== 4 || !uniques(e.choix.map(k)) || k(e.choix[e.reponse]) !== k(c)) return 'choix incohérents';
    return e.choix.every(function (p) { return p[0] >= 0 && p[1] >= 0 && p[0] <= e.w && p[1] <= e.h; }) ? '' : 'un choix est hors de la grille';
  },
  boussole: function (e) {
    var pb = trajetOk(e, e.nord || 0);
    if (pb) return pb;
    if (e.jambes.length !== e.jambes.filter(function (j) { return j.n <= (e.max || 3); }).length) return 'ligne droite trop longue';
    return symsDistincts(e) && !e.syms.some(function (s) { return k([s.x, s.y]) === k(e.depart) || k([s.x, s.y]) === k(e.arrivee); }) ? '' : 'décor mal posé';
  },
  legende: function (e) {
    var compte = {}, ici;
    if (!symsDistincts(e)) return 'symboles mal posés';
    e.syms.forEach(function (s) { compte[s.s] = (compte[s.s] || 0) + 1; });
    if (Object.keys(compte).sort().join() !== e.sortes.slice().sort().join() || !uniques(e.sortes)) return 'la légende ne correspond pas à la carte';
    if (e.mode === 'combien') return compte[e.sym] === e.reponse && e.choix.filter(function (n) { return n === e.reponse; }).length === 1 && D.symboles[e.sym].pl && e.sym !== 'ruines' ? '' : 'compte faux';
    ici = e.syms.filter(function (s) { return s.x === e.cible[0] && s.y === e.cible[1]; });
    if (ici.length !== 1 || ici[0].s !== e.sym) return 'la case ne contient pas le symbole';
    if (e.mode === 'trouve' && compte[e.sym] !== 1) return 'le symbole à trouver est dessiné plusieurs fois';
    return '';
  },
  coder: function (e) {
    var pb = trajetOk(e, 0);
    if (pb) return pb;
    return symsDistincts(e) && !e.syms.some(function (s) { return e.chemin.map(k).indexOf(k([s.x, s.y])) >= 0; }) ? '' : 'un dessin est posé sur le trajet';
  },
  decoder: function (e) {
    var fins = [], codes = [], pb = '';
    e.routes.forEach(function (r) {
      var ch = suivre(e.depart, r.jambes, 0);
      if (!ch.every(function (c) { return dans(c, e.w, e.h); })) pb = 'un chemin sort de la carte';
      if (!uniques(ch.map(k))) pb = 'un chemin repasse sur ses pas';
      if (JSON.stringify(ch) !== JSON.stringify(r.chemin)) pb = 'chemin dessiné différent du code';
      fins.push(k(ch[ch.length - 1])); codes.push(JSON.stringify(r.jambes));
    });
    if (pb) return pb;
    if (e.routes.length !== 3 || !uniques(fins) || !uniques(codes)) return 'deux chemins se confondent';
    return codes[e.reponse] === JSON.stringify(e.jambes) && codes.filter(function (c) { return c === JSON.stringify(e.jambes); }).length === 1 ? '' : 'le message ne décrit pas un seul chemin';
  },
  echelle: function (e) {
    var ch = e.chemin, i, virages = 0;
    if (k(ch[0]) !== k([e.a.x, e.a.y]) || k(ch[ch.length - 1]) !== k([e.b.x, e.b.y]) || e.a.s === e.b.s) return 'le chemin ne relie pas les deux lieux';
    for (i = 1; i < ch.length; i++) { if (Math.abs(ch[i][0] - ch[i - 1][0]) + Math.abs(ch[i][1] - ch[i - 1][1]) !== 1 || !dans(ch[i], e.w, e.h)) return 'chemin coupé'; if (i > 1 && (ch[i][0] - ch[i - 1][0] !== ch[i - 1][0] - ch[i - 2][0])) virages++; }
    if (virages !== (e.forme === 'droit' ? 0 : 1)) return 'forme du chemin inattendue';
    if (e.carreaux !== ch.length - 1 || e.reponse !== (ch.length - 1) * e.unite || e.carreaux < 2) return 'distance fausse';
    if (e.choix.length !== 4 || !uniques(e.choix) || e.choix.some(function (n) { return n <= 0; }) || e.choix.filter(function (n) { return n === e.reponse; }).length !== 1) return 'choix incohérents';
    return e.syms.every(function (s) { return ch.map(k).indexOf(s.x + ',' + s.y) < 0 && s.s !== e.a.s && s.s !== e.b.s; }) ? '' : 'un dessin gêne le chemin';
  },
  court: function (e) {
    var mur = {}, d;
    e.murs.forEach(function (m) { mur[m.x + ',' + m.y] = 1; });
    if (mur[k(e.depart)] || mur[k(e.tresor)] || k(e.depart) === k(e.tresor) || !uniques(e.murs.map(function (m) { return m.x + ',' + m.y; }))) return 'départ, coffre ou obstacles mal posés';
    d = largeur(e.w, e.h, e.depart, function (a, b) { return !mur[k(b)]; });
    if (!(k(e.tresor) in d)) return 'le coffre est enfermé';
    if (d[k(e.tresor)] !== e.min || e.min < e.minimum) return 'plus court chemin annoncé : ' + e.min + ', trouvé : ' + d[k(e.tresor)];
    if (e.detour && e.min <= Math.abs(e.depart[0] - e.tresor[0]) + Math.abs(e.depart[1] - e.tresor[1])) return 'aucun détour à faire';
    return '';
  },
  pivot: function (e) {
    // on fait tourner toute la carte, case par case, dans un tableau : la croix doit tomber sur la réponse, et sur elle seule
    var n = e.n, g = [], t, x, y, tour, g2, trouve = [], autre;
    for (y = 0; y < n; y++) { g.push([]); for (x = 0; x < n; x++) g[y].push(''); }
    if (!symsDistincts(e) || !uniques(e.syms.map(function (s) { return s.s; }))) return 'repères mal posés';
    e.syms.forEach(function (s) { g[s.y][s.x] = s.s; }); if (g[e.tresor[1]][e.tresor[0]]) return 'la croix est sur un repère'; g[e.tresor[1]][e.tresor[0]] = 'X';
    function quart(m) { var r = [], i, j; for (i = 0; i < n; i++) { r.push([]); for (j = 0; j < n; j++) r[i].push(m[n - 1 - j][i]); } return r; }
    g2 = g; for (t = 0; t < e.tours; t++) g2 = quart(g2);
    for (y = 0; y < n; y++) for (x = 0; x < n; x++) if (g2[y][x] === 'X') trouve.push([x, y]);
    if (trouve.length !== 1 || k(trouve[0]) !== k(e.image) || k(e.image) === k(e.tresor)) return 'image de la croix fausse';
    if (!e.tournes.every(function (s) { return g2[s.y][s.x] === s.s; }) || e.tournes.length !== e.syms.length) return 'repères tournés faux';
    for (tour = 0; tour < 4; tour++) {   // aucune autre rotation ne doit donner les mêmes repères
      if (tour === e.tours % 4) continue;
      autre = g; for (t = 0; t < tour; t++) autre = quart(autre);
      if (e.tournes.every(function (s) { return autre[s.y][s.x] === s.s; })) return 'carte symétrique : deux lectures possibles';
    }
    return e.syms.some(function (s) { return Math.max(Math.abs(s.x - e.tresor[0]), Math.abs(s.y - e.tresor[1])) === 1; }) ? '' : 'aucun repère près de la croix';
  },
  // ---------- le troisième archipel : chaque énigme est résolue ici à partir de « brut » et de ce qui est écrit à l'écran ----------
  vents: function (e) {
    var b = e.brut, c = b.depart.slice(), vus = [k(c)], ROSE8 = ['le nord', 'le nord-est', 'l’est', 'le sud-est', 'le sud', 'le sud-ouest', 'l’ouest', 'le nord-ouest'], pb = '';
    e.lignes.forEach(function (l) {   // on relit la phrase affichée, et l'on marche en degrés, avec la trigonométrie
      var t = l.replace(/<[^>]*>/g, ''), n = parseInt(t, 10), a = b.degres ? parseInt((/cap (\d+)°/.exec(t) || [])[1], 10) : ROSE8.indexOf(t.replace(/^.* vers /, '')) * 45, dx = Math.round(Math.sin(a * Math.PI / 180)), dy = -Math.round(Math.cos(a * Math.PI / 180));
      if (!(n >= 1) || !(a >= 0)) pb = 'phrase illisible : ' + t; while (n-- > 0) { c = [c[0] + dx, c[1] + dy]; vus.push(k(c)); if (!dans(c, e.w, e.h)) pb = 'le trajet sort de la carte'; }
    });
    return pb || (k(c) !== k(e.cible) ? 'arrivée fausse' : !uniques(vus) ? 'le trajet repasse sur ses pas' : vus.join(' ') !== e.chemin.map(k).join(' ') ? 'chemin dessiné différent' : e.syms.some(function (s) { return k([s.x, s.y]) === k(e.cible); }) ? 'un dessin sur l’arrivée' : '');
  },
  relatif: function (e) {
    var c = e.brut.depart.slice(), v = null, pb = '', noms = { 'nord': [0, -1], 'est': [1, 0], 'sud': [0, 1], 'ouest': [-1, 0] };
    e.lignes.join('\n').replace(/, tourne/g, '.\nTourne').split('\n').forEach(function (l) { var t = l.replace(/<[^>]*>/g, ''), m;
      if ((m = /regarde vers (?:le |l’)(\w+)\./.exec(t))) v = noms[m[1]]; else if ((m = /^Avance de (\d)(?: cases?)?\.?$/.exec(t))) { m = +m[1]; while (m--) { c = [c[0] + v[0], c[1] + v[1]]; if (!dans(c, e.w, e.h)) pb = 'sort de la carte'; } } else if (/^Tourne à droite/.test(t)) v = [-v[1], v[0]]; else if (/^Tourne à gauche/.test(t)) v = [v[1], -v[0]]; else pb = 'phrase illisible : ' + t; });
    if (pb) return pb;
    if (e.brut.mode === 'regard') return noms[e.choix[e.reponse]] && k(noms[e.choix[e.reponse]]) === k(v) && e.choix.length === 4 ? '' : 'direction finale fausse';
    return k(c) === k(e.cible) && k(c) === k(e.chemin[e.chemin.length - 1]) ? '' : 'arrivée fausse';
  },
  croise: function (e) {   // toutes les cases de la carte : une seule convient aux deux phrases
    var b = e.brut, bonnes = [], x, y; function voit(p, d, c) { var dx = c[0] - p[0], dy = c[1] - p[1], s = (/N/.test(d) ? 'N' : /S/.test(d) ? 'S' : '') + (/E/.test(d) ? 'E' : /O/.test(d) ? 'O' : ''), r = (dy < 0 ? 'N' : dy > 0 ? 'S' : '') + (dx > 0 ? 'E' : dx < 0 ? 'O' : ''); return r === s && (!dx || !dy || Math.abs(dx) === Math.abs(dy)); }
    for (y = 0; y < e.h; y++) for (x = 0; x < e.w; x++) if (voit(b.a, b.da, [x, y]) && voit(b.b, b.db, [x, y])) bonnes.push([x, y]);
    if (bonnes.length !== 1 || k(bonnes[0]) !== k(e.cible)) return bonnes.length + ' cases possibles';
    return symsDistincts(e) && !e.syms.some(function (s) { return k([s.x, s.y]) === k(e.cible); }) ? '' : 'dessins mal posés';
  },
  message: function (e) {
    var b = e.brut, lu = (e.lignes[0].match(/[A-H]\d/g) || []).map(function (n) { var x = 'ABCDEFGH'.indexOf(n[0]) + b.cle[0], y = +n[1] - 1 + b.cle[1]; return (e.fond[y] && e.fond[y][x] || {}).t; }).join('');
    var c = b.cle[0] ? (b.cle[0] > 0 ? 'à droite' : 'à gauche') : b.cle[1] ? (b.cle[1] > 0 ? 'au-dessous' : 'au-dessus') : '';
    if (lu !== e.choix[e.reponse] || e.choix.length !== 4 || !uniques(e.choix) || !e.choix.every(function (m) { return m.length === lu.length; })) return 'le message donne ' + lu + ' : ' + e.choix;
    return c ? e.lignes[1].indexOf(c) > 0 ? '' : 'clé mal dite' : e.lignes.length === 1 ? '' : 'clé en trop';
  },
  kilometres: function (e) {
    var b = e.brut, n = b.chemin.length - 1, i, nb = function (t) { return parseFloat(t.replace(/\u202f/g, '').replace(',', '.')); }, r = nb(e.choix[e.reponse]), t = e.lignes.join(' ').replace(/<[^>]*>/g, '').replace(/\u202f/g, '');
    for (i = 1; i <= n; i++) if (Math.abs(b.chemin[i][0] - b.chemin[i - 1][0]) + Math.abs(b.chemin[i][1] - b.chemin[i - 1][1]) !== 1 || !dans(b.chemin[i], e.w, e.h)) return 'chemin coupé';
    if (!uniques(e.choix) || e.choix.length !== 4 || e.syms.slice(2).some(function (s) { return b.chemin.map(k).indexOf(s.x + ',' + s.y) >= 0; }) || !symsDistincts(e)) return 'choix ou dessins';
    if (b.mode === 'inverse') return Math.abs(r * n / 1000 - nb((/mesure <b>([^ ]+) km/.exec(e.consigne) || [])[1])) < 1e-9 ? '' : 'échelle fausse';
    var u = +(/carreau = (\d+)/.exec(t) || [])[1]; if (b.mode === 'km') return Math.abs(r * 1000 - n * u) < 1e-9 ? '' : 'distance fausse';
    return r * +(/avance de (\d+)/.exec(t) || [])[1] === n * u && r === Math.round(r) && r > 1 ? '' : 'durée fausse';
  },
  relief: function (e) {
    var b = e.brut, max = [], x, y, r = e.choix ? parseInt(e.choix[e.reponse], 10) : 0, m = 0, i, H = b.H, alt = function (c) { return H[c[1]][c[0]] * 100; };
    for (y = 0; y < e.h; y++) for (x = 0; x < e.w; x++) { if (H[y][x] === 5) max.push(x + ',' + y); if (H[y][x] < 0 || H[y][x] > 5 || e.fond[y][x].c !== 'h' + H[y][x] || e.legende[H[y][x]][1] !== H[y][x] * 100 + ' m') return 'couleur ou légende fausse'; }
    if (e.choix && (!uniques(e.choix) || e.choix.length !== 4)) return 'choix'; if (!symsDistincts(e)) return 'dessins';
    if (b.mode === 'sommet') return max.length === 1 && max[0] === k(e.cible) ? '' : 'pas un seul sommet';
    if (b.mode === 'altitude') return r === alt(b.a) ? '' : 'altitude fausse'; if (b.mode === 'denivele') return r === alt(b.b) - alt(b.a) && r > 0 ? '' : 'dénivelé faux';
    for (i = 1; i < b.chemin.length; i++) m += Math.max(0, alt(b.chemin[i]) - alt(b.chemin[i - 1])); return m === r && m > 0 && JSON.stringify(e.routes[0]) === JSON.stringify(b.chemin) ? '' : 'montées fausses';
  },
  temps: function (e) {
    var MIN = { tsable: 1, tbois: 3, tmarais: 5 }, pb = '', t = e.routes.map(function (ch) { var i, n = 0; for (i = 1; i < ch.length; i++) { if (Math.abs(ch[i][0] - ch[i - 1][0]) + Math.abs(ch[i][1] - ch[i - 1][1]) !== 1) pb = 'chemin coupé'; n += MIN[e.fond[ch[i][1]][ch[i][0]].c]; } if (k(ch[0]) !== k(e.depart) || k(ch[ch.length - 1]) !== k(e.arrivee) || ch.length !== e.routes[0].length) pb = 'chemins différents'; return n; });
    if (!e.legende.every(function (l) { return l[1].indexOf(': ' + MIN[l[0]] + ' min') > 0; })) pb = 'légende';
    return pb || (t[e.reponse] === Math.min.apply(0, t) && t.filter(function (n) { return n === t[e.reponse]; }).length === 1 ? '' : 'plus rapide faux : ' + t);
  },
  repere: function (e) {
    var b = e.brut, lit = function (t) { var m; t = t.replace(/<[^>]*>/g, '').replace(/−/g, '-'); if ((m = /\((-?\d) ; (-?\d)\)/.exec(t))) return [+m[1], +m[2]]; t = t.replace(/° N · /, '° nord, ').replace(/° S · /, '° sud, ').replace(/° E$/, '° est').replace(/° O$/, '° ouest'); m = /(\d+)° (nord|sud), (\d+)° (est|ouest)/.exec(t); return m && [m[3] / 10 * (m[4] === 'est' ? 1 : -1), m[1] / 10 * (m[2] === 'nord' ? 1 : -1)]; }, p = b.p;
    if (Math.abs(p[0]) > b.a || Math.abs(p[1]) > b.b || p[0] === p[1]) return 'point hors de la grille';
    if (b.mode === 'va') return k(lit(e.consigne)) === k(p) && k(e.cible) === k([p[0] + b.a, b.b - p[1]]) ? '' : 'case fausse';
    if (!uniques(e.choix) || e.choix.length !== 4 || k(lit(e.choix[e.reponse])) !== k(p)) return 'choix faux : ' + e.choix;
    if (b.mode === 'lis') return k(e.drapeau) === k([p[0] + b.a, b.b - p[1]]) ? '' : 'drapeau mal planté';
    var d = lit(e.consigne), m = /avance de (\d) vers la (droite|gauche), puis de (\d) vers le (haut|bas)/.exec(e.consigne.replace(/<[^>]*>/g, '')); return m && d[0] + (m[2] === 'droite' ? 1 : -1) * m[1] === p[0] && d[1] + (m[4] === 'haut' ? 1 : -1) * m[3] === p[1] ? '' : 'déplacement faux';
  },
  menteurs: function (e) {   // on relit les pancartes, coffre par coffre
    var P = e.lignes.map(function (l, i) { var t = l.replace(/<[^>]*>/g, ''), m = /le coffre ([A-D])/.exec(t); return { c: m ? 'ABCD'.indexOf(m[1]) : / ici/.test(t) ? i : -1, oui: !/n’est pas/.test(t) }; }), n = P.length, bons = [], x, v;
    for (x = 0; x < n; x++) { v = P.filter(function (p) { return p.oui ? p.c === x : p.c !== x; }).length; if (/ment\./.test(e.consigne) ? v === n - 1 : v === 1) bons.push(x); }
    return n === e.n && P.every(function (p) { return p.c >= 0; }) && bons.length === 1 && bons[0] === e.reponse && e.solution === e.reponse ? '' : 'solutions : ' + bons;
  },
  chasse: function (e) {
    var ici = null, vus = [], pb = '';
    if (!symsDistincts(e) || !uniques(e.syms.map(function (s) { return s.s; }))) return 'symboles mal posés';
    if (e.etapes.length !== e.indices.length || e.etapes[0].k === 'pas' || e.etapes[0].k === 'echelle') return 'la chasse doit partir d’un lieu ou d’une case';
    e.etapes.forEach(function (i, n) {
      var c, v, s;
      if (i.k !== e.indices[n]) pb = 'indice inattendu';
      if (i.k === 'lieu') { s = e.syms.filter(function (x) { return x.s === i.s; }); if (s.length !== 1) { pb = 'lieu absent ou en double'; return; } c = [s[0].x, s[0].y]; }
      else if (i.k === 'case') c = i.c;
      else { v = ecran(i.d, e.nord); c = [ici[0] + v[0] * i.n, ici[1] + v[1] * i.n]; if (i.n < 1 || (i.k === 'echelle' && i.n < 2)) pb = 'distance trop courte'; }
      if (!dans(c, e.w, e.h) || k(c) !== k(i.c)) pb = 'l’indice ' + (n + 1) + ' ne mène pas à la case prévue';
      vus.push(k(c)); ici = c;
    });
    if (pb) return pb;
    if (!uniques(vus)) return 'la chasse repasse par une case';
    if (k(ici) !== k(e.tresor) || e.syms.some(function (s) { return k([s.x, s.y]) === k(ici); })) return 'le trésor n’est pas sur une case vide';
    return '';
  }
};

// ---------- les données elles-mêmes ----------
console.log('Les mots et les dessins');
Object.keys(D.motsCodes).forEach(function (l) { dire(D.motsCodes[l].length === D.motsCodes.fr.length && D.motsCodes[l].every(function (g) { return g.length === 4 && g.every(function (m, i) { return /^[A-Z]{5,6}$/.test(m) && m[0] === g[0][0] && m.length === g[0].length && g.indexOf(m) === i; }); }), 'message codé, mots « ' + l + ' » : quatre mots différents, de même longueur et de même début'); });
dire(Object.keys(D.symboles).sort().join() === C.SYMS.slice().sort().join() && X.symboles.slice().sort().join() === C.SYMS.slice().sort().join(), 'chaque symbole a un nom et un dessin');
dire(C.COMPTABLES.every(function (s) { return D.symboles[s] && D.symboles[s].pl; }), 'les symboles à compter ont un pluriel');
dire(Object.keys(D.objets).sort().join() === C.OBJETS.slice().sort().join() && X.objets.slice().sort().join() === C.OBJETS.slice().sort().join(), 'chaque objet du camp a un nom, une vue de face et une vue d’en haut');
dire(Object.keys(D.tresors).sort().join() === X.tresors.slice().sort().join(), 'chaque trésor a un nom et un dessin');
dire(Object.keys(D.permis).every(function (l) { return D.lieux[l] && D.permis[l].every(function (m) { return D.mots[m]; }); }), 'les mots de l’espace sont tous connus');
dire(Object.keys(CONTROLES).sort().join() === C.sortes.slice().sort().join(), 'chaque sorte de carte a son contrôle');

Object.keys(D.missions).forEach(function (age) {
  var M = D.missions[age], tresors = M.map(function (q) { return q.tresor; });
  console.log('\n' + age + ' ans : ' + M.length + ' missions');
  dire(M.length === 10 && uniques(tresors) && tresors.every(function (t) { return D.tresors[t]; }) && tresors[9] === 'coffre', 'dix missions, dix trésors différents, le grand coffre à la fin');
  dire(M.map(function (q) { return q.memo; }).sort().join('') === '0123456789', 'une place de sauvegarde par mission');
  // la montée : dans une même sorte de carte, les flèches s'allongent et les choix restent à la portée de l'âge ; ce qui dépasse l'âge est un « Défi » en fin de voyage
  if (age === '9') dire(M.every(function (q) { return q.etapes.length >= 3; }), 'au moins trois étapes par île');
  if (age === '4') (function () {
    var n = 0, bon = true;
    M.forEach(function (q) { q.etapes.forEach(function (d) { if (d.type === 'fleches') { if (d.n < n || d.n > 6) bon = false; n = d.n; } if (d.type === 'plan' && d.n > 5 || d.type === 'ou' && d.autres.length > 2) bon = false; }); });
    dire(bon, 'flèches de plus en plus longues (6 au plus), cinq dessins au plus sur le plan');
  })();
  M.forEach(function (q, i) { if (q.etapes.some(function (d) { return d.type === 'noeuds' || d.mot === 'gauche'; })) dire(i >= 7 && /^Défi/.test(q.titre), 'défi annoncé, vers la fin : ' + q.titre); });
  M.forEach(function (q, i) {
    if (!q.titre || !q.chute || !q.etapes.length) dire(false, (i + 1) + ' ' + q.titre, 'titre, chute ou étapes manquants');
    q.etapes.forEach(function (def, j) {
      var c = CONTROLES[def.type], pb = c ? '' : 'sorte inconnue', s, e, vues = {};
      for (s = 0; s < SERIES + 60 && !pb; s++) {
        // au-delà des séries : les cartes d'une île rejouée (jeu.js : série + 1009 × fois)
        e = C.fabriquer(def, C.alea(C.graine(Number(age), i, j, s < SERIES ? s : (s - SERIES) % 20 + 1009 * (1 + Math.floor((s - SERIES) / 20)))));
        if (def.type === 'court') e.minimum = def.min;
        pb = c(e); tirages++; vues[JSON.stringify(e)] = 1;
        if (!pb && /undefined|NaN|null|'/.test(JSON.stringify([e.consigne, e.lignes, e.aides, e.fin]).replace(/^\[null,null,null,null\]$/, ''))) pb = 'texte abîmé';
        if (pb) pb = 'série ' + s + ' : ' + pb;
      }
      if (!pb && def.type !== 'range' && Object.keys(vues).length < (def.type === 'ou' ? 2 : def.type === 'noeuds' || def.type === 'repere' ? 12 : 20)) pb = 'les cartes ne changent pas assez d’une série à l’autre (' + Object.keys(vues).length + ')';
      dire(!pb, (i + 1) + '.' + (j + 1) + ' ' + q.titre + ' [' + def.type + (def.mode ? ' ' + def.mode : '') + ']', pb);
    });
  });
});
console.log('\n' + (total - erreurs) + ' / ' + total + ' contrôles réussis sur ' + tirages + ' cartes tirées' + (erreurs ? ' : ' + erreurs + ' à corriger' : ' : toutes jouables, chacune avec une seule bonne réponse'));
process.exit(erreurs ? 1 : 0);
