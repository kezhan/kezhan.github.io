// La carte au trésor : la fabrique de cartes. Chaque étape d'une mission (donnees.js) décrit une sorte de carte ;
// ici on la tire au sort, avec une graine : la même mission redonne la même carte, une nouvelle série en donne d'autres.
// Lu par le jeu (jeu.js) et par le script de contrôle (node verifier.js), qui rejoue des centaines de tirages.
(function (racine) {
  'use strict';
  // Sur l'écran : x grandit vers la droite, y grandit vers le bas.
  var VEC = { N: [0, -1], E: [1, 0], S: [0, 1], O: [-1, 0] }, CARD = ['N', 'E', 'S', 'O'];
  var SYMS = ['phare', 'pont', 'source', 'grotte', 'foret', 'cabane', 'port', 'volcan', 'ruines', 'epave'];
  var COMPTABLES = ['pont', 'source', 'grotte', 'foret', 'cabane', 'volcan'];   // ceux qu'on peut dessiner plusieurs fois et compter
  var OBJETS = ['tente', 'palmier', 'tonneau', 'barque', 'feu', 'rocher', 'coffre', 'table', 'puits'];
  var FAMILLES = [['tonneau', 'puits', 'feu'], ['tente', 'coffre', 'table']];   // vus d'en haut, ils se ressemblent : ronds, ou rectangles

  // ---------- le hasard, avec une graine ----------
  function alea(g) {
    var a = g >>> 0;
    function r() { a = (a + 0x6D2B79F5) >>> 0; var t = a; t = Math.imul(t ^ (t >>> 15), t | 1); t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }
    r.n = function (k) { return Math.floor(r() * k); };
    r.entre = function (a, b) { return a + r.n(b - a + 1); };
    r.un = function (t) { return t[r.n(t.length)]; };
    r.melange = function (t) { var m = t.slice(), i, j, x; for (i = m.length - 1; i > 0; i--) { j = r.n(i + 1); x = m[i]; m[i] = m[j]; m[j] = x; } return m; };
    return r;
  }
  function graine(age, mission, etape, serie) { return (Math.imul(age + 1, 7919) ^ Math.imul(mission + 1, 104729) ^ Math.imul(etape + 1, 1299709) ^ Math.imul(serie + 1, 15485863)) >>> 0; }

  // ---------- outils de quadrillage ----------
  function cle(c) { return c[0] + ',' + c[1]; }
  function dedans(c, w, h) { return c[0] >= 0 && c[1] >= 0 && c[0] < w && c[1] < h; }
  function ecart(a, b) { return Math.max(Math.abs(a[0] - b[0]), Math.abs(a[1] - b[1])); }
  function pas4(a, b) { return Math.abs(a[0] - b[0]) + Math.abs(a[1] - b[1]); }
  // le pas à l'écran d'un point cardinal, selon le côté où la carte montre le nord (0 : en haut, 1 : à droite, 2 : en bas, 3 : à gauche)
  function pas(d, nord) { return VEC[CARD[(CARD.indexOf(d) + (nord || 0)) % 4]]; }
  function marcher(depart, jambes, nord) {
    var c = [depart.slice()], x = depart[0], y = depart[1];
    jambes.forEach(function (j) { var v = pas(j.d, nord), k; for (k = 0; k < j.n; k++) { x += v[0]; y += v[1]; c.push([x, y]); } });
    return c;
  }
  function sansRepasser(ch) { var vu = {}; return ch.every(function (c) { if (vu[cle(c)]) return false; vu[cle(c)] = 1; return true; }); }
  // un quart de tour vers la droite, t fois, sur une carte carrée de n cases de côté
  function tourner(c, n, t) { var x = c[0], y = c[1], k, nx; for (k = 0; k < t; k++) { nx = n - 1 - y; y = x; x = nx; } return [x, y]; }
  function toutes(w, h) { var t = [], x, y; for (y = 0; y < h; y++) for (x = 0; x < w; x++) t.push([x, y]); return t; }
  function libres(r, w, h, pris) { return r.melange(toutes(w, h).filter(function (c) { return !pris[cle(c)]; })); }
  // poser des symboles sur des cases libres, toutes différentes
  function poser(r, w, h, sortes, pris) {
    pris = pris || {};
    var l = libres(r, w, h, pris);
    return sortes.slice(0, l.length).map(function (s, i) { pris[cle(l[i])] = 1; return { s: s, x: l[i][0], y: l[i][1] }; });
  }
  // le plus court chemin (en largeur d'abord) ; peut(a, b) dit si l'on passe de la case a à sa voisine b
  function route(w, h, depart, arrivee, peut) {
    var d = {}, file = [depart], c, k, v, ch;
    d[cle(depart)] = null;
    while (file.length) {
      c = file.shift();
      if (c[0] === arrivee[0] && c[1] === arrivee[1]) { ch = []; while (c) { ch.unshift(c); c = d[cle(c)]; } return ch; }
      for (k = 0; k < 4; k++) { v = [c[0] + VEC[CARD[k]][0], c[1] + VEC[CARD[k]][1]]; if (dedans(v, w, h) && !(cle(v) in d) && peut(c, v, k)) { d[cle(v)] = c; file.push(v); } }
    }
    return null;
  }
  // un trajet en lignes droites : « 3 pas vers le nord, 2 vers l'est »
  function trajet(r, w, h, nb, max, nord) {
    var t, i, depart, jambes, d, ch, cote;
    for (t = 0; t < 3000; t++) {
      depart = [r.n(w), r.n(h)]; jambes = []; d = r.n(4);
      for (i = 0; i < nb; i++) { jambes.push({ d: CARD[d], n: r.entre(nb === 1 ? 2 : 1, max) }); d = (d + (r.n(2) ? 1 : 3)) % 4; }
      ch = marcher(depart, jambes, nord);
      if (ch.every(function (c) { return dedans(c, w, h); }) && sansRepasser(ch) && jambes.some(function (j) { return j.n > 1; })) return { depart: depart, jambes: jambes, chemin: ch, arrivee: ch[ch.length - 1] };
    }
    cote = CARD[(1 - (nord || 0) + 4) % 4];   // en dernier recours : tout droit vers la droite de l'écran
    jambes = [{ d: cote, n: Math.min(max, w - 1) }]; ch = marcher([0, 0], jambes, nord);
    return { depart: [0, 0], jambes: jambes, chemin: ch, arrivee: ch[ch.length - 1] };
  }
  function decor(r, w, h, n, eviter) { var pris = {}; eviter.forEach(function (c) { pris[cle(c)] = 1; }); return poser(r, w, h, r.melange(SYMS).slice(0, n), pris); }

  // =====================================================================================
  //  les fabriques, une par sorte d'étape
  // =====================================================================================
  var FAB = {};

  // ---------- 3 ans ----------
  // deux coffres : l'un à côté de Lison, l'autre à l'autre bout de la plage
  FAB.pres = function (d, r) {
    var dir = r.n(2), y = r.n(d.h), x = function (n) { return dir ? n : d.w - 1 - n; };
    return { depart: [x(0), y], pres: [x(1), y], loin: [x(d.w - 1), r.n(d.h)] };
  };

  // ---------- 4 ans ----------
  FAB.ou = function (d, r) { var choix = r.melange([d.mot].concat(d.autres)); return { animal: d.animal || r.un(['crabe', 'tortue']), choix: choix, reponse: choix.indexOf(d.mot) }; };
  FAB.range = function () { return {}; };
  FAB.fleches = function (d, r) {
    var t, x, y, ch, dirs, vu, k, opt, v, i;
    for (t = 0; t < 2000; t++) {
      x = d.milieu ? (d.w - 1) / 2 : r.n(d.w); y = d.milieu ? (d.h - 1) / 2 : r.n(d.h); ch = [[x, y]]; dirs = []; vu = {}; vu[x + ',' + y] = 1;
      for (k = 0; k < d.n; k++) {
        opt = CARD.filter(function (c) { var p = [x + VEC[c][0], y + VEC[c][1]]; return dedans(p, d.w, d.h) && !vu[cle(p)]; });
        if (!opt.length) break;
        v = r.un(opt); x += VEC[v][0]; y += VEC[v][1]; vu[x + ',' + y] = 1; ch.push([x, y]); dirs.push(v);
      }
      if (dirs.length === d.n && (d.n < 3 || dirs.some(function (c) { return c !== dirs[0]; }))) return { depart: ch[0], dirs: dirs, chemin: ch };
    }
    dirs = []; ch = [[0, 0]]; for (i = 1; i < d.w && dirs.length < d.n; i++) { dirs.push('E'); ch.push([i, 0]); }
    return { depart: [0, 0], dirs: dirs, chemin: ch };
  };
  FAB.plan = function (d, r) {
    var fam = d.proches ? r.un(FAMILLES) : [], cible = d.proches ? r.un(fam) : r.un(OBJETS);
    var autres = r.melange(OBJETS.filter(function (o) { return o !== cible && fam.indexOf(o) < 0 && !(d.distinct && FAMILLES.some(function (f) { return f.indexOf(o) >= 0 && f.indexOf(cible) >= 0; })); }));   // distinct : pas de sosie, pour les tout-petits
    var objets = [cible].concat(fam.filter(function (o) { return o !== cible; })).concat(autres).slice(0, d.n);
    return { cible: cible, objets: r.melange(objets) };
  };
  FAB.laby = function (d, r) {
    var w = d.w, h = d.h, ouv = [], vu = {}, depart = [r.un([0, w - 1]), r.un([0, h - 1])], pile = [depart], c, v, loin = depart, long = 0;
    toutes(w, h).forEach(function () { ouv.push(0); });
    vu[cle(depart)] = 1;
    while (pile.length) {   // on creuse des couloirs tant qu'il reste des cases jamais visitées : un seul chemin mène partout
      c = pile[pile.length - 1];
      v = [0, 1, 2, 3].map(function (k) { return { k: k, c: [c[0] + VEC[CARD[k]][0], c[1] + VEC[CARD[k]][1]] }; }).filter(function (o) { return dedans(o.c, w, h) && !vu[cle(o.c)]; });
      if (!v.length) { pile.pop(); continue; }
      v = r.un(v); ouv[c[1] * w + c[0]] |= 1 << v.k; ouv[v.c[1] * w + v.c[0]] |= 1 << ((v.k + 2) % 4); vu[cle(v.c)] = 1; pile.push(v.c);
      if (pile.length - 1 > long) { long = pile.length - 1; loin = v.c; }
    }
    return { ouv: ouv, depart: depart, tresor: loin, long: long };   // le coffre est au bout du plus long couloir
  };
  FAB.chaud = function (d, r) {
    var tresor = [r.n(d.w), r.n(d.h)], loin = 0, cases = toutes(d.w, d.h);
    cases.forEach(function (c) { loin = Math.max(loin, ecart(c, tresor)); });
    return { tresor: tresor, depart: r.un(cases.filter(function (c) { return ecart(c, tresor) >= Math.min(3, loin); })) };
  };

  // ---------- 7 ans ----------
  FAB.cases = function (d, r) {
    var pris = {}, syms = poser(r, d.w, d.h, r.melange(SYMS).slice(0, d.ns || 5), pris);
    if (d.mode === 'lis') return { syms: syms, sym: syms[0].s, cible: [syms[0].x, syms[0].y] };
    return { syms: syms, cible: libres(r, d.w, d.h, pris)[0] };
  };
  FAB.noeuds = function (d, r) {
    var x, y, autres, choix;
    do { x = r.entre(1, d.w); y = r.entre(1, d.h); } while (x === y);   // (3 ; 3) ne dirait pas dans quel ordre on lit
    if (d.mode !== 'lis') return { cible: [x, y] };
    autres = r.melange([[x + 1, y], [x - 1, y], [x, y + 1], [x, y - 1]]).concat(r.melange([[x - 1, y - 1], [x + 1, y - 1], [x - 1, y + 1], [x + 1, y + 1]])).filter(function (p) { return p[0] >= 0 && p[1] >= 0 && p[0] <= d.w && p[1] <= d.h && !(p[0] === y && p[1] === x); });
    choix = [[x, y]].concat(y <= d.w && x <= d.h ? [[y, x]] : []).concat(autres).slice(0, 4);   // le piège classique : les deux nombres échangés
    choix = r.melange(choix);
    return { cible: [x, y], choix: choix, reponse: choix.map(cle).indexOf(cle([x, y])) };
  };
  FAB.boussole = function (d, r) {
    var t = trajet(r, d.w, d.h, d.jambes, d.max || 3, d.nord || 0);
    t.syms = decor(r, d.w, d.h, 4, [t.depart, t.arrivee]);
    return t;
  };
  FAB.legende = function (d, r) {
    var multi = r.melange(COMPTABLES).slice(0, 2), seuls = r.melange(SYMS.filter(function (s) { return multi.indexOf(s) < 0; })).slice(0, 3);
    var n = r.entre(2, 4), liste = [], i, syms, un;
    for (i = 0; i < n; i++) liste.push(multi[0]);
    liste.push(multi[1], multi[1]); liste = liste.concat(seuls);
    syms = poser(r, d.w, d.h, liste, {});
    un = syms[syms.length - 1 - r.n(3)];   // un symbole dessiné une seule fois
    if (d.mode === 'trouve') return { syms: syms, sortes: r.melange(multi.concat(seuls)), sym: un.s, cible: [un.x, un.y] };
    if (d.mode === 'combien') return { syms: syms, sortes: r.melange(multi.concat(seuls)), sym: multi[0], reponse: n, choix: [1, 2, 3, 4, 5] };
    un = r.un(syms);
    return { syms: syms, sortes: r.melange(multi.concat(seuls)), sym: un.s, cible: [un.x, un.y] };
  };
  FAB.coder = function (d, r) {
    var t = trajet(r, d.w, d.h, d.jambes, d.max || 3, 0);
    t.syms = decor(r, d.w, d.h, 3, t.chemin);
    return t;
  };
  FAB.decoder = function (d, r) {
    var MIROIR = [{}, { E: 'O', O: 'E' }, { N: 'S', S: 'N' }], t, e, routes, fins, ordre;
    function variante(j, m) { return j.map(function (x) { return { d: m[x.d] || x.d, n: x.n }; }); }
    for (e = 0; e < 3000; e++) {
      t = trajet(r, d.w, d.h, d.jambes, d.max || 2, 0);
      routes = MIROIR.map(function (m) { var j = variante(t.jambes, m); return { jambes: j, chemin: marcher(t.depart, j, 0) }; });
      fins = routes.map(function (x) { return cle(x.chemin[x.chemin.length - 1]); });
      if (routes.every(function (x) { return x.chemin.every(function (c) { return dedans(c, d.w, d.h); }); }) && fins[0] !== fins[1] && fins[0] !== fins[2] && fins[1] !== fins[2]) break;
    }
    ordre = r.melange([0, 1, 2]);
    return { depart: t.depart, routes: ordre.map(function (i) { return routes[i]; }), reponse: ordre.indexOf(0), jambes: t.jambes };
  };
  FAB.echelle = function (d, r) {
    var a, b, ch, n, u = d.unite, x, y, t, sortes = r.melange(SYMS), pris = {}, choix;
    for (t = 0; t < 3000; t++) {
      a = [r.n(d.w), r.n(d.h)]; b = [r.n(d.w), r.n(d.h)];
      if (d.forme === 'droit' ? ((a[0] === b[0]) === (a[1] === b[1]) || pas4(a, b) < 2) : (a[0] === b[0] || a[1] === b[1] || pas4(a, b) < 3)) continue;
      break;
    }
    if (t === 3000) { a = [0, d.h - 1]; b = d.forme === 'droit' ? [d.w - 1, d.h - 1] : [d.w - 1, 0]; }
    ch = [a.slice()]; x = a[0]; y = a[1];
    if (r.n(2)) { while (x !== b[0]) { x += x < b[0] ? 1 : -1; ch.push([x, y]); } while (y !== b[1]) { y += y < b[1] ? 1 : -1; ch.push([x, y]); } }
    else { while (y !== b[1]) { y += y < b[1] ? 1 : -1; ch.push([x, y]); } while (x !== b[0]) { x += x < b[0] ? 1 : -1; ch.push([x, y]); } }
    n = ch.length - 1; ch.forEach(function (c) { pris[cle(c)] = 1; });
    choix = [n * u, n, (n + 1) * u, (n - 1) * u].sort(function (p, q) { return p - q; });   // « n » tout seul : l'erreur de qui oublie l'échelle
    return { a: { s: sortes[0], x: a[0], y: a[1] }, b: { s: sortes[1], x: b[0], y: b[1] }, chemin: ch, carreaux: n, reponse: n * u, choix: choix, syms: poser(r, d.w, d.h, sortes.slice(2, 4), pris) };
  };
  FAB.court = function (d, r) {
    var t, l, murs, pris, depart, tresor, ch;
    function passe(a, b) { return !pris[cle(b)]; }
    for (t = 0; t < 4000; t++) {
      pris = {}; l = libres(r, d.w, d.h, {});
      murs = l.slice(0, d.obst).map(function (c) { pris[cle(c)] = 1; return { x: c[0], y: c[1], s: r.n(3) ? 'rocher' : 'eau' }; });
      depart = l[d.obst]; tresor = l[d.obst + 1];
      ch = route(d.w, d.h, depart, tresor, passe);
      if (ch && ch.length - 1 >= d.min && (!d.detour || ch.length - 1 > pas4(depart, tresor))) return { murs: murs, depart: depart, tresor: tresor, min: ch.length - 1 };
    }
    return { murs: [], depart: [0, d.h - 1], tresor: [d.w - 1, 0], min: d.w + d.h - 2 };
  };
  FAB.pivot = function (d, r) {
    var t, pris, syms, tresor, image, n = d.n;
    for (t = 0; t < 3000; t++) {
      pris = {}; syms = poser(r, n, n, r.melange(SYMS).slice(0, d.ns || 4), pris);
      tresor = libres(r, n, n, pris)[0]; image = tourner(tresor, n, d.tours);
      if (cle(image) !== cle(tresor) && syms.some(function (s) { return ecart([s.x, s.y], tresor) === 1; })) break;   // un repère touche la case du trésor
    }
    return { syms: syms, tresor: tresor, image: image, tournes: syms.map(function (s) { var c = tourner([s.x, s.y], n, d.tours); return { s: s.s, x: c[0], y: c[1] }; }) };
  };
  FAB.chasse = function (d, r) {
    var t, pris, syms, ici, etapes, bon, vus, nord = d.nord || 0;
    for (t = 0; t < 4000; t++) {
      pris = {}; syms = poser(r, d.w, d.h, r.melange(SYMS).slice(0, 6), pris); ici = null; etapes = []; bon = true; vus = {};
      d.indices.forEach(function (k, i) {
        var c, s, opt = [];
        if (!bon) return;
        if (k === 'lieu') { s = syms[i]; c = [s.x, s.y]; etapes.push({ k: k, s: s.s, c: c }); }
        else if (k === 'case') { c = libres(r, d.w, d.h, pris)[0]; etapes.push({ k: k, c: c }); }
        else {
          CARD.forEach(function (card) { var n, v = pas(card, nord), p; for (n = k === 'pas' ? 1 : 2; n <= 4; n++) { p = [ici[0] + v[0] * n, ici[1] + v[1] * n]; if (dedans(p, d.w, d.h) && !vus[cle(p)]) opt.push({ k: k, d: card, n: n, c: p }); } });
          if (!opt.length) { bon = false; return; }
          s = r.un(opt); c = s.c; etapes.push(s);
        }
        if (vus[cle(c)]) bon = false;
        vus[cle(c)] = 1; ici = c;
      });
      if (bon && !pris[cle(ici)]) break;   // on creuse sur une case vide, jamais sur un dessin
    }
    return { syms: syms, etapes: etapes, tresor: ici };
  };

  function fabriquer(def, r) { var f = FAB[def.type](def, r), o = {}, k; for (k in def) o[k] = def[k]; for (k in f) o[k] = f[k]; return o; }

  var CARTES = { alea: alea, graine: graine, fabriquer: fabriquer, pas: pas, marcher: marcher, tourner: tourner, route: route, cle: cle, ecart: ecart,
    VEC: VEC, CARD: CARD, SYMS: SYMS, COMPTABLES: COMPTABLES, OBJETS: OBJETS, FAMILLES: FAMILLES, FAB: FAB, poser: poser, libres: libres, get sortes() { return Object.keys(FAB); } };
  if (typeof module !== 'undefined' && module.exports) module.exports = CARTES;
  else racine.TRESOR_CARTES = CARTES;
})(typeof window !== 'undefined' ? window : this);
