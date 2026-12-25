// Contrôle des missions : node verifier.js
// Les cartes sont tirées au sort : pour chaque étape, on rejoue les 300 premières séries et on résout chaque carte
// avec un solveur écrit ici, à part. Il faut que la carte soit jouable et qu'elle n'ait qu'une seule bonne réponse.
'use strict';
var D = require('./donnees.js'), C = require('./cartes.js'), G = require('./grands.js'), X;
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

// ---------- 3 ans ----------
CONTROLES.pres = function (e) {
  function d(a, b) { return Math.max(Math.abs(a[0] - b[0]), Math.abs(a[1] - b[1])); }
  if ([e.depart, e.pres, e.loin].some(function (c) { return !dans(c, e.w, e.h); })) return 'hors de la plage';
  return d(e.depart, e.pres) === 1 && d(e.depart, e.loin) >= 3 && (e.mot === 'pres' || e.mot === 'loin') ? '' : 'la différence entre près et loin ne saute pas aux yeux';
};
// ---------- 9 à 12 ans : chaque réponse est recalculée ici, sans les fonctions de grands.js ----------
function nombre(t) { return Number(String(t).replace(/[\u202f\u00a0 ]/g, '').replace(',', '.').replace('−', '-').match(/-?[\d.]+/)[0]); }
function metres(t) { return nombre(t) * (/km$/.test(t) ? 1000 : 1); }
function rayon(a, b) { return Math.hypot(a[0] - b[0], a[1] - b[1]); }
function qcm(e, n, juste) {   // n réponses différentes, une seule juste, une explication à chaque erreur
  if (e.choix.length !== n || !uniques(e.choix.map(function (c) { return c.t; }))) return 'réponses en double ou en trop : ' + e.choix.map(function (c) { return c.t; }).join(' | ');
  var bons = e.choix.map(function (c, i) { return juste(c.t, i) ? i : -1; }).filter(function (i) { return i >= 0; });
  if (bons.length !== 1 || bons[0] !== e.reponse) return 'bonne réponse : ' + bons.join(',') + ', annoncée : ' + e.reponse;
  if (!e.choix.every(function (c, i) { return i === e.reponse ? !c.aide : /^[A-ZÀÇÉÊ0-9].{15,150}[.!?]$/.test(c.aide); })) return 'aide absente, trop longue ou mal écrite : ' + JSON.stringify(e.choix);
  return /^.{15,130}[.!]$/.test(e.pourquoi) ? '' : 'explication finale absente ou trop longue : ' + e.pourquoi;
}
// un huitième de tour, recalculé avec le sinus et le cosinus
function huit(i) { var a = i * Math.PI / 4; return [Math.round(Math.sin(a)), Math.round(-Math.cos(a))]; }
CONTROLES.vents = function (e) {
  var c = e.depart, ch = [c], i, fin;
  e.legs.forEach(function (j) { var v = huit(j.d), n; for (n = 0; n < j.n; n++) { c = [c[0] + v[0], c[1] + v[1]]; ch.push(c); } });
  fin = ch[ch.length - 1];
  if (e.legs.length !== e.jambes || !e.legs.every(function (j) { return j.n >= 1 && j.n <= e.max; })) return 'ordres de marche inattendus';
  if (!ch.every(function (p) { return dans(p, e.w, e.h); }) || !uniques(ch.map(k))) return 'le trajet sort ou se recoupe';
  if (JSON.stringify(ch) !== JSON.stringify(e.chemin) || k(fin) !== k(e.arrivee)) return 'arrivée fausse';
  if (e.quart ? e.legs.some(function (j) { return j.d % 2; }) : !e.legs.some(function (j) { return j.d % 2; })) return e.quart ? 'une diagonale trop tôt' : 'aucune diagonale';
  for (i = 1; i < e.legs.length; i++) if ((e.legs[i].d - e.legs[i - 1].d + 8) % 4 === 0) return 'deux ordres sur la même ligne';
  return symsDistincts(e) && !e.syms.some(function (s) { return k([s.x, s.y]) === k(e.depart) || k([s.x, s.y]) === k(fin); }) ? '' : 'décor mal posé';
};
CONTROLES.cap = function (e) {
  var a = e.retour ? e.arrivee : e.depart, b = e.retour ? e.depart : e.arrivee, angle = (Math.round(Math.atan2(b[0] - a[0], a[1] - b[1]) * 180 / Math.PI) + 360) % 360;
  if (!e.chemin.every(function (c) { return dans(c, e.w, e.h); }) || k(e.chemin[0]) !== k(e.depart) || k(e.chemin[e.n]) !== k(e.arrivee)) return 'chemin faux';
  if (e.pourquoi.indexOf(angle + '°.') < 0) return 'l’explication donne un autre cap';
  return qcm(e, 4, function (t) { return nombre(t) === angle; });
};
CONTROLES.regle = function (e) {
  if (e.mode === 'detail') return qcm(e, 3, function (t) { return nombre(t.split('/')[1]) === Math.min.apply(null, e.denos); });
  if (e.cm < 3 || e.zero + e.cm > 11 || e.a === e.b || (e.decale ? e.zero < 1 : e.zero !== 0)) return 'règle mal posée';
  if (e.mode === 'fraction') return qcm(e, 4, function (t) { return Math.abs(metres(t) - e.cm * e.deno / 100) < 0.001; });
  if (e.mode === 'carte') return e.km !== e.cm * e.unite ? 'distance fausse' : qcm(e, 4, function (t) { return nombre(t) * e.unite === e.km; });
  return qcm(e, 4, function (t) { return nombre(t) === e.cm * e.unite; });
};
CONTROLES.cercles = function (e) {
  var bons = [], pb = '', tout = e.points.concat(e.lieux.map(function (l) { return l.p; })), i, j;
  if (e.lieux.length !== (e.mode === 'trois' ? 3 : 2) || e.points.length !== 4 || !uniques(e.lieux.map(function (l) { return l.s; }))) return 'lieux ou points manquants';
  e.points.forEach(function (p, n) {
    var faux = [];
    e.lieux.forEach(function (l, m) {
      var d = rayon(p, l.p) - l.r;
      if (e.mode === 'moins') { if (Math.abs(d) < 0.35) pb = 'un point est trop près du bord d’un cercle'; if (m ? d < 0 : d > 0) faux.push(m); }
      else { if (Math.abs(d) > 0.03 && Math.abs(d) < 0.5) pb = 'un point est presque sur un cercle'; if (Math.abs(d) > 0.03) faux.push(m); }
    });
    if (!faux.length) bons.push(n); if ((faux.length ? faux[0] : -1) !== e.fautifs[n]) pb = 'l’aide accuse le mauvais indice';
  });
  if (e.mode === 'trois' && e.points.filter(function (p) { return e.lieux.slice(0, 2).every(function (l) { return Math.abs(rayon(p, l.p) - l.r) <= 0.03; }); }).length !== 2) pb = pb || 'les deux premiers cercles suffisent';
  for (i = 0; i < tout.length; i++) { if (tout[i][0] < 0.5 || tout[i][1] < 0.5 || tout[i][0] > e.W - 0.5 || tout[i][1] > e.H - 0.5) pb = 'un point sort de la carte'; for (j = i + 1; j < tout.length; j++) if (rayon(tout[i], tout[j]) < 1) pb = 'deux points se touchent'; }
  return pb || (bons.length === 1 && bons[0] === e.reponse ? '' : 'points possibles : ' + bons.join(',') + ', annoncé : ' + e.reponse);
};
CONTROLES.niveaux = function (e) {
  var L = e.lignes.map(function (l) { return { x: l.x, y: l.y, a: l.r || l.rx, b: l.r || l.ry, h: l.h }; }), i, t, p, long, haut, pb = '';
  function dedans(l, q) { return Math.pow((q[0] - l.x) / l.a, 2) + Math.pow((q[1] - l.y) / l.b, 2); }
  function emboite(gr, pt) { for (t = 0; t < 72; t++) { p = [pt.x + pt.a * Math.cos(t * Math.PI / 36), pt.y + pt.b * Math.sin(t * Math.PI / 36)]; if (dedans(gr, p) > 0.97) pb = 'deux lignes se touchent'; } }
  if (e.mode === 'profil') {
    if (e.deux) L.forEach(function (l, n) { if (l.h) emboite(L[l.h === 1 ? 0 : n - 1], l); }); else for (i = 1; i < L.length; i++) emboite(L[i - 1], L[i]);
    if (pb) return pb;
    // la hauteur vraie sous le trait rouge, point par point, comparée à celle de chaque profil proposé
    return qcm(e, 3, function (_, n) {
      var c = e.choix[n].coupe, x, y, j, vraie, bon = true;
      for (x = 3; x <= 97; x += 0.5) {
        vraie = 0; L.forEach(function (l) { if (dedans(l, [x, 30]) < 1) vraie = Math.max(vraie, l.h); });
        if (dedans(L[0], [x, 30]) >= 1) continue;
        for (j = 1; j < c.length && c[j][0] < x; j++); y = c[j - 1][1] + (c[j][1] - c[j - 1][1]) * (x - c[j - 1][0]) / ((c[j][0] - c[j - 1][0]) || 1);
        if (y < vraie - 0.001 || y > vraie + 1.001) bon = false;
      }
      return bon;
    });
  }
  for (i = 1; i < L.length; i++) emboite(L[i - 1], L[i]);
  if (pb) return pb;
  if (e.mode === 'pente') {
    long = e.departs.map(function (q) { if (Math.abs(dedans(L[0], q) - 1) > 0.01) pb = 'un sentier ne part pas du rivage'; return rayon(q, e.sommet); });
    t = long.slice().sort(function (a, b) { return a - b; }); if (t[1] / t[0] < 1.25 || t[2] / t[1] < 1.25) return 'deux pentes se ressemblent trop';
    return pb || qcm(e, 3, function (_, n) { return long[n] === (e.douce ? t[2] : t[0]); });
  }
  haut = 0; t = false; L.forEach(function (l, n) { var d = Math.sqrt(dedans(l, e.point)); if (Math.abs(d - 1) < 0.02) t = n; else if (d < 1) haut = n; });
  if (e.entre) return t !== false ? 'la croix touche une ligne' : qcm(e, 3, function (x) { var m = x.match(/\d+/g).map(Number); return m[0] === haut * e.ecart && m[1] === (haut + 1) * e.ecart; });
  return t === false ? 'la croix n’est sur aucune ligne' : e.etiquettes.indexOf(t) >= 0 ? 'la réponse est écrite sur la carte' : qcm(e, 4, function (x) { return nombre(x) === t * e.ecart; });
};
CONTROLES.repere = function (e) {
  var x = e.cible[0], y = e.cible[1], u = e.unite, m;
  if (!x || !y || Math.abs(x) > e.w / 2 || Math.abs(y) > e.h / 2 || Math.abs(x) === Math.abs(y) || (!e.geo && x > 0 && y > 0)) return 'point hors du repère, sur un axe ou trop facile';
  function lu(t) {
    if (e.geo) { m = t.match(/^(\d+)° ([NS]), (\d+)° ([EO])$/); return m && [m[3] / u * (m[4] === 'E' ? 1 : -1), m[1] / u * (m[2] === 'N' ? 1 : -1)]; }
    m = t.match(/^\(([−\d]+) ; ([−\d]+)\)$/); return m && [nombre(m[1]), nombre(m[2])];
  }
  if (!lu(e.nom) || k(lu(e.nom)) !== k([x, y])) return 'position mal écrite : ' + e.nom;
  return e.mode === 'lis' ? qcm(e, 4, function (t) { return k(lu(t)) === k([x, y]); }) : '';
};
CONTROLES.indices = function (e) {
  var S = e.syms.map(function (s) { return [s.x, s.y]; }), noms = e.syms.map(function (s) { return D.symboles[s.s]; }), ok, bons;
  if (!symsDistincts(e) || !uniques(e.points.concat(S).map(k)) || e.points.length !== 5) return 'cachettes mal posées';
  // on relit chaque indice tel qu'il est écrit
  function va(t, p) {
    var m = t.match(/^plus (au nord|au sud|à l’est|à l’ouest) que (.+)$/), a, b;
    if (m) { a = S[noms.findIndex(function (n) { return n.le === m[2]; })]; return { 'au nord': p[1] < a[1], 'au sud': p[1] > a[1], 'à l’est': p[0] > a[0], 'à l’ouest': p[0] < a[0] }[m[1]]; }
    m = t.match(/^plus près (.+) que (.+)$/); a = S[noms.findIndex(function (n) { return n.du === m[1]; })]; b = S[noms.findIndex(function (n) { return n.du === m[2]; })];
    if (Math.abs(rayon(p, a) - rayon(p, b)) < 0.7) throw new Error('distances trop proches');
    return rayon(p, a) < rayon(p, b);
  }
  try { ok = e.points.map(function (p) { return e.ind.map(function (i) { return va(i.t, p); }); }); } catch (x) { return x.message; }
  bons = ok.map(function (o, i) { return o.every(Boolean) ? i : -1; }).filter(function (i) { return i >= 0; });
  if (e.ind.length !== 3 || bons.length !== 1 || bons[0] !== e.reponse) return 'cachettes possibles : ' + bons.join(',');
  return [0, 1, 2].every(function (n) { return ok.filter(function (o) { return o.every(function (v, i) { return v || i === n; }); }).length > 1; }) ? '' : 'un indice ne sert à rien';
};

// ---------- les données elles-mêmes ----------
console.log('Les mots et les dessins');
dire(Object.keys(D.symboles).sort().join() === C.SYMS.slice().sort().join() && X.symboles.slice().sort().join() === C.SYMS.slice().sort().join(), 'chaque symbole a un nom et un dessin');
dire(C.COMPTABLES.every(function (s) { return D.symboles[s] && D.symboles[s].pl; }), 'les symboles à compter ont un pluriel');
dire(Object.keys(D.objets).sort().join() === C.OBJETS.slice().sort().join() && X.objets.slice().sort().join() === C.OBJETS.slice().sort().join(), 'chaque objet du camp a un nom, une vue de face et une vue d’en haut');
dire(Object.keys(D.tresors).sort().join() === X.tresors.slice().sort().join(), 'chaque trésor a un nom et un dessin');
dire(Object.keys(D.permis).every(function (l) { return D.lieux[l] && D.permis[l].every(function (m) { return D.mots[m]; }); }), 'les mots de l’espace sont tous connus');
dire(Object.keys(CONTROLES).sort().join() === C.sortes.slice().sort().join(), 'chaque sorte de carte a son contrôle');

Object.keys(D.missions).forEach(function (age) {
  var M = D.missions[age], tresors = M.map(function (q) { return q.tresor; });
  console.log('\n' + age + ' ans : ' + M.length + ' missions');
  var combien = age === '3' ? 6 : 10;
  dire(M.length === combien && uniques(tresors) && tresors.every(function (t) { return D.tresors[t]; }) && tresors[combien - 1] === 'coffre', combien + ' missions, ' + combien + ' trésors différents, le grand coffre à la fin');
  dire(M.map(function (q) { return q.memo; }).sort().join('') === '0123456789'.slice(0, combien), 'une place de sauvegarde par mission');
  if (age === '3') dire(M.every(function (q) { return q.etapes.length <= 3 && q.etapes.every(function (d) { return d.type === 'ou' ? d.autres.length === 1 : d.type === 'plan' ? d.n === 2 : d.type === 'fleches' ? d.n === 1 && d.w * d.h === 3 : d.type === 'pres' || d.type === 'laby' && d.w * d.h <= 6; }); }), 'à trois ans : trois étapes au plus, deux réponses');
  else dire(D.ages[age].length === combien && D.ages[age].every(function (a, i, t) { return a >= 3 && a <= 12 && (!i || a >= t[i - 1]); }), 'la table des âges monte, une valeur par mission');
  // la montée : dans une même sorte de carte, les flèches s'allongent et les choix restent à la portée de l'âge ; ce qui dépasse l'âge est un « Défi » en fin de voyage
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
        if (pb) pb = 'série ' + s + ' : ' + pb;
      }
      if (!pb && def.type !== 'range' && Object.keys(vues).length < (def.type === 'ou' || def.milieu ? 2 : def.type === 'pres' ? 4 : def.w === 2 ? 4 : def.type === 'laby' && age === '3' ? 6 : def.mode === 'profil' || def.type === 'noeuds' || def.type === 'repere' ? 12 : 20)) pb = 'les cartes ne changent pas assez d’une série à l’autre (' + Object.keys(vues).length + ')';
      dire(!pb, (i + 1) + '.' + (j + 1) + ' ' + q.titre + ' [' + def.type + (def.mode ? ' ' + def.mode : '') + ']', pb);
    });
  });
});
console.log('\n' + (total - erreurs) + ' / ' + total + ' contrôles réussis sur ' + tirages + ' cartes tirées' + (erreurs ? ' : ' + erreurs + ' à corriger' : ' : toutes jouables, chacune avec une seule bonne réponse'));
process.exit(erreurs ? 1 : 0);
