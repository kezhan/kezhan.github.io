// Contrôle de tous les défis : node verifier.js
// Pour chaque défi, on prouve qu'il a une solution (en la cherchant, pas en la supposant) et que sa consigne n'est pas ambiguë.
'use strict';
var D = require('./donnees.js'), G = require('./geo.js'), erreurs = 0, total = 0;
function dire(ok, quoi, detail) { total++; if (!ok) erreurs++; console.log((ok ? '  ok   ' : '  FAUX ') + quoi + (detail ? ' : ' + detail : '')); }
var FORMES = ['rond', 'carre', 'rect', 'tri', 'demi', 'equerre', 'ovale'], PERLES = ['rond', 'carre', 'tri', 'rect'];

// ---------- 4 ans ----------
function trouverObjets(d) {
  var bons = d.objets.filter(function (o) { return D.objets[o] && D.objets[o].f === d.forme; });
  if (!d.objets.every(function (o) { return D.objets[o]; })) return 'objet inconnu';
  if (new Set(d.objets).size !== d.objets.length) return 'objet en double';
  if (!bons.length || bons.length === d.objets.length) return 'il faut au moins un bon et un mauvais objet';
  if (d.forme === 'rectangle' && d.objets.some(function (o) { return D.objets[o].f === 'carre'; })) return 'un carré parmi des rectangles : ambigu';
  return '';
}
function boiteCase(c) { var t = G.tailleForme(c), q = ((c.r || 0) % 180 + 180) % 180 === 90, w = q ? t[1] : t[0], h = q ? t[0] : t[1]; return { x0: c.x - w / 2, y0: c.y - h / 2, x1: c.x + w / 2, y1: c.y + h / 2 }; }
function poser(d) {
  var i, j, c, b, a, sym, k, ok;
  for (i = 0; i < d.cases.length; i++) {
    c = d.cases[i]; b = boiteCase(c);
    if (FORMES.indexOf(c.f) < 0 || !D.couleurs[c.k]) return 'forme ou couleur inconnue';
    if (G.tailleForme(c).some(function (v) { return !(v > 0.6); })) return 'pièce trop petite pour un doigt';
    if (b.x0 < 0 || b.y0 < 0 || b.x1 > d.zone[0] || b.y1 > d.zone[1]) return 'la case ' + i + ' sort de la planche';
    if ((c.r || 0) % 90 || (c.t || 0) % 90) return 'angle qui n’est pas un quart de tour';
    sym = G.symetrie(c.f);
    if (c.t && (sym === 0 || c.t % sym === 0)) return 'la case ' + i + ' est dite tournée, mais cela ne se voit pas';
    // la pièce part tournée de t : des quarts de tour doivent la ramener dans le sens de sa case
    ok = sym === 0; for (k = 0; k < 4 && !ok; k++) if (((c.t || 0) + k * 90) % sym === 0) ok = true;
    if (!ok) return 'la pièce ' + i + ' ne peut pas retrouver son sens';
    // une petite case posée sur une grande doit être dessinée après elle, sinon elle serait cachée
    for (j = i + 1; j < d.cases.length; j++) { a = boiteCase(d.cases[j]); if (b.x0 >= a.x0 && b.y0 >= a.y0 && b.x1 <= a.x1 && b.y1 <= a.y1 && G.signature(c) !== G.signature(d.cases[j])) return 'la case ' + i + ' serait cachée par la case ' + j; }
  }
  return '';
}
function mesure(d) {
  var t = d.tailles.slice().sort(function (a, b) { return a - b; }), i;
  for (i = 1; i < t.length; i++) if (t[i] / t[i - 1] < 1.15) return 'deux tailles trop proches';
  return '';
}
function suite(d) {
  var trous = d.ligne.filter(function (x) { return x === null; }).length, bons = G.bonnesPerles(d), tout = d.ligne.concat(d.choix).filter(Boolean);
  if (trous !== 1) return 'il faut un seul trou';
  if (new Set(d.choix).size !== d.choix.length) return 'choix en double';
  if (!tout.every(function (p) { var m = p.split(' '); return PERLES.indexOf(m[0]) >= 0 && D.couleurs[m[1]] && (m.length === 2 || m[2] === 'p'); })) return 'perle inconnue';
  if (bons.length !== 1) return 'choix qui marchent : ' + bons.join(', ');
  return '';
}

// ---------- 7 ans ----------
function cibleDe(d) {
  var polys = d.c ? d.c.map(function (p) { return p.map(function (q) { return [q[0] - q[1], q[0] + q[1]]; }); }) :
    d.r ? d.r : G.casesDe(d.zone).map(function (c) { return [[c[0], c[1]], [c[0] + 1, c[1]], [c[0] + 1, c[1] + 1], [c[0], c[1] + 1]]; });
  var b = G.boite([].concat.apply([], polys));
  polys = polys.map(function (p) { return p.map(function (q) { return [q[0] - b.x0 + 1, q[1] - b.y0 + 1]; }); });
  if (![].concat.apply([], polys).every(function (q) { return q[0] === Math.round(q[0]) && q[1] === Math.round(q[1]); })) return null;
  return G.pixeliser(polys);
}
var silhouettes = {};
function couvrir(d) {
  var cible = cibleDe(d), aire = 0, r, cibleT, i, j, m, dedans, cle;
  if (!cible) return { err: 'silhouette hors du quadrillage' };
  d.pieces.forEach(function (t) { aire += G.PIECES[t].aire; });
  if (cible.length !== Math.round(aire * 4)) return { err: 'aire de la silhouette ' + cible.length / 4 + ', aire des pièces ' + aire };
  r = G.resoudre(cible, d.pieces, 500);
  if (!r.n) return { err: 'aucune solution' };
  // contre-épreuve géométrique, avec les mêmes calculs que le jeu : chaque pièce est dans la silhouette, aucune n'en chevauche une autre
  cibleT = cible.map(function (id) { return G.sens(G.triangle(id)); });
  for (i = 0; i < r.sol.length; i++) {
    m = G.morceaux(r.sol[i].type, r.sol[i]); dedans = G.aireCommune(m, cibleT);
    if (Math.abs(dedans - G.PIECES[r.sol[i].type].aire) > 1e-6) return { err: 'une pièce de la solution dépasse' };
    for (j = i + 1; j < r.sol.length; j++) if (G.aireCommune(m, G.morceaux(r.sol[j].type, r.sol[j])) > 1e-6) return { err: 'deux pièces de la solution se chevauchent' };
    if (!G.entiers(G.sommets(r.sol[i].type, r.sol[i]))) return { err: 'solution hors du quadrillage : l’aimantation ne la trouverait pas' };
  }
  cle = d.jeu + ':' + d.pieces.join('') + ':' + cible.join(',');
  if (silhouettes[cle]) return { err: 'même défi que ' + silhouettes[cle] };
  silhouettes[cle] = d.nom || d.dire;
  return { n: r.n };
}
function ambigu(m) { return m.rentrants > 0; }
function polygone(d) {
  var m, bons, bonne;
  if (d.t === 'trouver') {
    if (!d.polys.every(function (p) { return D.polys[p] && G.analyser(D.polys[p]); })) return 'polygone inconnu ou mal formé';
    if (new Set(d.polys).size !== d.polys.length) return 'figure en double';
    if (d.regle.droits != null && d.polys.some(function (p) { return ambigu(G.analyser(D.polys[p])); })) return 'figure à angle rentrant dans une question d’angles droits';
    bons = d.polys.filter(function (p) { return G.respecte(G.analyser(D.polys[p]), d.regle); });
    return bons.length && bons.length < d.polys.length ? '' : 'il faut au moins une bonne et une mauvaise figure';
  }
  m = D.polys[d.poly] && G.analyser(D.polys[d.poly]);
  if (!m) return 'polygone inconnu ou mal formé';
  if (m.cotes !== D.polys[d.poly].length) return 'sommets alignés dans la figure';
  if (d.quoi === 'droits' && ambigu(m)) return 'angle rentrant : angle droit ambigu';
  if (d.t === 'pointer') return d.quoi === 'droits' && !m.droits ? 'aucun angle droit à montrer' : '';
  bonne = d.quoi === 'droits' ? m.droits : m.cotes;
  if (new Set(d.choix).size !== d.choix.length) return 'choix en double';
  return d.choix.indexOf(bonne) >= 0 ? '' : 'la bonne réponse (' + bonne + ') n’est pas proposée';
}
// toutes les figures d'un seul morceau de n carreaux dans une grille (pour les défis de coloriage)
function figures(w, h, n) {
  var vues = {}, liste = [];
  function pousser(cases) {
    var k = cases.map(function (c) { return c[1] * w + c[0]; }).sort(function (a, b) { return a - b; }).join(',');
    if (vues[k]) return; vues[k] = 1;
    if (cases.length === n) { liste.push(cases); return; }
    cases.forEach(function (c) { [[1, 0], [-1, 0], [0, 1], [0, -1]].forEach(function (d) {
      var x = c[0] + d[0], y = c[1] + d[1];
      if (x < 0 || y < 0 || x >= w || y >= h || cases.some(function (q) { return q[0] === x && q[1] === y; })) return;
      pousser(cases.concat([[x, y]]));
    }); });
  }
  for (var y = 0; y < h; y++) for (var x = 0; x < w; x++) pousser([[x, y]]);
  return liste;
}
function colorier(d) {
  var w = d.grille[0], h = d.grille[1], n = 0, a, b, x, y, cases, r = d.regle;
  if (r.aire != null && !r.rectangle && !r.carre) n = figures(w, h, r.aire).filter(function (f) { return G.respecteCases(G.mesurerCases(f), r); }).length;
  else for (a = 1; a <= w; a++) for (b = 1; b <= h; b++) { cases = []; for (y = 0; y < b; y++) for (x = 0; x < a; x++) cases.push([x, y]); if (G.respecteCases(G.mesurerCases(cases), r)) n++; }
  return n;
}
function geoplan(d) {
  var n = d.n, pts = [], i, j, k, l, nb = 0, m;
  if (!d.exemple.every(function (p) { return p[0] >= 0 && p[1] >= 0 && p[0] < n && p[1] < n; })) return { err: 'exemple hors de la planche' };
  m = G.analyser(d.exemple);
  if (!G.respecte(m, d.regle)) return { err: 'l’exemple ne respecte pas la consigne' };
  if (m.cotes !== d.exemple.length) return { err: 'l’exemple passe par un clou inutile' };
  // pour les triangles et les quadrilatères, on compte toutes les réponses possibles sur la planche
  for (i = 0; i < n * n; i++) pts.push([i % n, (i / n) | 0]);
  if (m.cotes === 3) { for (i = 0; i < pts.length; i++) for (j = i + 1; j < pts.length; j++) for (k = j + 1; k < pts.length; k++) if (G.respecte(G.analyser([pts[i], pts[j], pts[k]]), d.regle)) nb++; }
  else if (m.cotes === 4) { for (i = 0; i < pts.length; i++) for (j = i + 1; j < pts.length; j++) for (k = j + 1; k < pts.length; k++) for (l = k + 1; l < pts.length; l++)
    [[i, j, k, l], [i, j, l, k], [i, k, j, l]].forEach(function (o) { if (G.respecte(G.analyser(o.map(function (q) { return pts[q]; })), d.regle)) nb++; }); }
  else nb = -1;
  return { n: nb };
}
function tracer(d) {
  var w = d.grille[0], h = d.grille[1], traits = [], donnes, but;
  d.chemins.forEach(function (c) { for (var i = 0; i + 1 < c.length; i++) traits.push([c[i][0], c[i][1], c[i + 1][0], c[i + 1][1]]); });
  if (!d.chemins.every(function (c) { return c.length > 1 && c.every(function (p) { return p[0] >= 0 && p[1] >= 0 && p[0] <= w && p[1] <= h && p[0] === Math.round(p[0]) && p[1] === Math.round(p[1]); }); })) return { err: 'point hors du quadrillage' };
  if (G.bouts(traits).length < 4) return { err: 'figure trop pauvre' };
  if (!d.miroir) return { n: G.bouts(traits).length };
  if (w % 2) return { err: 'un miroir demande une largeur paire' };
  if (traits.some(function (t) { return t[0] > w / 2 || t[2] > w / 2; })) return { err: 'le demi-dessin dépasse l’axe' };
  donnes = G.bouts(traits); but = G.bouts(G.miroir(traits, w)).filter(function (b) { return donnes.indexOf(b) < 0; });
  return but.length >= 4 ? { n: but.length } : { err: 'reflet trop pauvre' };
}

// ---------- on passe tout en revue ----------
var ids = {};
['4', '7'].forEach(function (age) {
  console.log('\n=== ' + age + ' ans ===');
  D.ateliers[age].forEach(function (at) {
    console.log('\n' + at.titre + ' (' + at.defis.length + ' défis)');
    dire(!ids[at.id] && at.titre && at.fin && at.defis.length >= 5, 'fiche de l’atelier'); ids[at.id] = 1;
    at.defis.forEach(function (d, i) {
      var nom = (i + 1) + '. ' + d.t + ' ' + (d.nom || d.forme || d.objet || d.poly || d.quoi || ''), r, e;
      switch (d.t) {
        case 'trouver': e = d.objets ? trouverObjets(d) : polygone(d); dire(!e, nom, e); break;
        case 'poser': e = poser(d); dire(!e, nom, e || d.cases.length + ' pièces, ' + d.cases.filter(function (c) { return c.t; }).length + ' à tourner'); break;
        case 'comparer': case 'ranger': e = mesure(d); dire(!e, nom, e); break;
        case 'suite': e = suite(d); dire(!e, nom, e || 'réponse ' + G.bonnesPerles(d)[0]); break;
        case 'couvrir': r = couvrir(d); dire(!r.err, nom + (d.jeu === 'pavage' ? d.pieces.join(' ') : ''), r.err || r.n + (r.n >= 500 ? ' solutions ou plus' : r.n > 1 ? ' solutions' : ' solution')); break;
        case 'pointer': case 'compter': e = polygone(d); dire(!e, nom, e); break;
        case 'mesurer': r = G.mesurerCases(G.casesDe(d.fig)); dire(r.entier && r.aire > 0, nom, 'aire ' + r.aire + ', périmètre ' + r.perimetre); break;
        case 'colorier': r = colorier(d); dire(r > 0, nom + JSON.stringify(d.regle), r + (r > 1 ? ' figures conviennent' : ' figure convient')); break;
        case 'geoplan': r = geoplan(d); dire(!r.err && r.n !== 0, nom + JSON.stringify(d.regle), r.err || (r.n < 0 ? 'exemple vérifié' : r.n + ' réponses possibles')); break;
        case 'tracer': r = tracer(d); dire(!r.err, nom, r.err || r.n + ' bouts de trait à tracer'); break;
        default: dire(false, nom, 'type inconnu');
      }
      if (age === '7' && d.t !== 'couvrir' && d.t !== 'tracer') dire(!!d.dire, '   consigne écrite');
    });
  });
});
console.log('\n' + total + ' contrôles, ' + erreurs + ' erreur' + (erreurs > 1 ? 's' : ''));
process.exit(erreurs ? 1 : 0);
