#!/usr/bin/env node
/* La maison des grands : contrôle des données.
   node verifier.js
   Chaque activité, chaque manche, sur 300 tirages : textes, dessins, et surtout
   une solution juste pour chaque défi (et un refus pour les mauvaises réponses). */
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm');
var M = require('./donnees.js');
var bac = { window: {}, console: console };
vm.runInNewContext(fs.readFileSync(path.join(__dirname, 'dessins.js'), 'utf8'), bac);
var D = bac.window.Dessins;

var TIRAGES = 300, nb = 0, rates = [], vus = {};
function ok(c, msg) { nb++; if (!c && !vus[msg]) { vus[msg] = 1; rates.push(msg); } return !!c; }
function texte(s, max, ou) {
  ok(typeof s === 'string' && s.trim().length > 2, ou + ' : texte manquant');
  if (typeof s !== 'string') return;
  ok(s.length <= max, ou + ' : texte trop long (' + s.length + ' > ' + max + ') « ' + s + ' »');
  ok(!/'/.test(s), ou + ' : apostrophe droite « ' + s + ' »');
  ok(!/ [!?:;]/.test(s), ou + ' : espace sécable avant la ponctuation « ' + s + ' »');
  ok(!/undefined|NaN|\[object/.test(s), ou + ' : texte cassé « ' + s + ' »');
  ok(!/  /.test(s), ou + ' : double espace « ' + s + ' »');
}
function dessin(id, ou) { ok(typeof id === 'string' && !!D.G[id], ou + ' : dessin inconnu « ' + id + ' »'); }
function uniques(liste, ou) { var v = {}; liste.forEach(function (x) { ok(!v[x.id], ou + ' : identifiant en double « ' + x.id + ' »'); v[x.id] = 1; ok(/^[A-Za-z0-9_-]+$/.test(x.id), ou + ' : identifiant bizarre « ' + x.id + ' »'); }); }
function parId(l, id) { return l.filter(function (x) { return x.id === id; })[0]; }

/* ───────── les dessins eux-mêmes ───────── */
Object.keys(D.G).forEach(function (id) {
  var s; try { s = D.un(id); } catch (e) { s = ''; ok(false, 'dessin ' + id + ' : ' + e.message); }
  ok(/^<svg[^>]*viewBox/.test(s) && /<\/svg>$/.test(s), 'dessin ' + id + ' : pas un SVG complet');
  ok(!/NaN|undefined|Infinity/.test(s), 'dessin ' + id + ' : valeur cassée');
  ok(!/<image|href=|url\(http|<script|<foreignObject/i.test(s), 'dessin ' + id + ' : ressource externe');
});
Object.keys(D.QUI).forEach(function (q) { ['', 'joie', 'oups'].forEach(function (h) { var s = D.svg(D.tete(q, h)); ok(/^<svg/.test(s) && s.length > 200 && !/NaN|undefined/.test(s), 'tête ' + q + ' ' + h); }); });
ok(D.noe({}, '').length > 200 && !/NaN|undefined/.test(D.noe({ slip: 1, pantalon: 1, tshirt: 1, bottes: 1, bonnet: 1 }, 'joie')), 'Noé à habiller');
Object.keys(D.GESTES).forEach(function (o) { D.GESTES[o].forEach(function (f, i) { var s = typeof f === 'function' ? f() : f; ok(typeof s === 'string' && s.length > 20 && !/NaN|undefined/.test(s), 'geste ' + o + ' ' + i); dessin('g-' + o + '-' + i, 'geste ' + o); }); });

/* ───────── les tables de référence ───────── */
M.JOURS.forEach(function (j) {
  ok(M.EMPLOI[j] && M.EMPLOI[j].length >= 2 && M.EMPLOI[j].length <= 3, 'emploi du temps : ' + j);
  (M.EMPLOI[j] || []).forEach(function (m) { ok(!!M.MATIERES[m], 'emploi du temps : matière inconnue ' + m); });
});
Object.keys(M.MATIERES).forEach(function (m) { var x = M.MATIERES[m]; dessin(x.img, 'matière ' + m); texte(x.mot, 12, 'matière ' + m); texte(x.objet, 22, 'objet de ' + m); ok(M.JOURS.some(function (j) { return M.EMPLOI[j].indexOf(m) >= 0; }), 'matière jamais au programme : ' + m); });
ok(Object.keys(M.MATIERES).map(function (m) { return M.MATIERES[m].img; }).filter(function (x, i, t) { return t.indexOf(x) !== i; }).length === 0, 'deux matières ont le même objet');
ok(M.lendemain('dimanche') === 'lundi' && M.lendemain('lundi') === 'mardi', 'lendemain');
ok(M.PARCOURS.length === 6 && M.PARCOURS.every(function (r) { return !!M.RAYONS[r]; }), 'parcours du magasin');
Object.keys(M.RAYONS).forEach(function (r) { dessin(M.RAYONS[r].img, 'rayon ' + r); ok(Object.keys(M.PRODUITS).filter(function (p) { return M.PRODUITS[p][1] === r; }).length >= 2, 'rayon ' + r + ' : moins de deux produits'); });
Object.keys(M.PRODUITS).forEach(function (p) { dessin(p, 'produit'); texte(M.PRODUITS[p][0], 22, 'produit ' + p); ok(!!M.RAYONS[M.PRODUITS[p][1]], 'produit ' + p + ' : rayon inconnu'); });
Object.keys(M.COLLECTE).forEach(function (j) { ok(M.SEMAINE.indexOf(j) >= 0 && /^(gris|jaune)$/.test(M.COLLECTE[j]), 'collecte ' + j); });
M.SEMAINE.forEach(function (j) { var b = M.bacDuSoir(j), d = M.COLLECTE[M.lendemain(j)]; ok(b === (d || 'aucun'), 'bac du ' + j + ' soir'); });
Object.keys(M.SYMBOLES).forEach(function (s) { dessin(s, 'symbole'); texte(M.SYMBOLES[s], 24, 'symbole ' + s); });
Object.keys(M.CHALEUR).forEach(function (s) { ok(!!M.SYMBOLES[s] && [30, 40, 60].indexOf(M.CHALEUR[s]) >= 0, 'chaleur ' + s); });
Object.keys(M.ALIMENTS).forEach(function (a) { dessin(a, 'aliment'); texte(M.ALIMENTS[a][0], 18, 'aliment ' + a); ok(/^(fruit|cereale|lait|eau|sucre)$/.test(M.ALIMENTS[a][1]), 'aliment ' + a + ' : famille'); });
Object.keys(M.UNITES).forEach(function (u) { ok(M.UNITES[u].length === 2, 'unité ' + u); });
[4, 7].forEach(function (a) { ok(M.GRADES[a].length === 5, 'grades ' + a); M.GRADES[a].forEach(function (g) { texte(g, 24, 'grade'); }); });

/* ───────── une manche ───────── */
function panneau(p, ou) {
  if (!p) return;
  ok(/^(image|duo|emploi|etiquette|plan|listes|collecte|note|tour|regles|meteo)$/.test(p.p), ou + ' : panneau inconnu ' + p.p);
  if (p.img) dessin(p.img, ou + ' panneau');
  if (p.mot) texte(p.mot, 40, ou + ' panneau');
  if (p.duo) { ok(p.duo.length === 3, ou + ' : duo'); ok(!!D.QUI[p.duo[0]] && !!D.QUI[p.duo[2]] && !!D.G[p.duo[1]], ou + ' : duo inconnu ' + p.duo); }
  (p.symboles || []).forEach(function (s) { dessin(s, ou); ok(!!M.SYMBOLES[s], ou + ' : symbole sans légende ' + s); });
  if (p.p === 'emploi') ok(M.SEMAINE.indexOf(p.auj) >= 0, ou + ' : jour inconnu');
  if (p.p === 'collecte') ok(M.SEMAINE.indexOf(p.auj) >= 0, ou + ' : jour inconnu');
  if (p.p === 'listes') { p.liste.concat(p.chariot).forEach(function (x) { ok(!!M.PRODUITS[x], ou + ' : produit inconnu ' + x); }); }
}

function depose(d, ou, m) {
  ok(/^(bacs|cases|table|plan|colonnes|perso|sac)$/.test(d.forme), ou + ' : forme inconnue ' + d.forme);
  ok(d.zones.length >= 1 && d.pieces.length >= 2, ou + ' : trop peu de zones ou de pièces');
  ok(d.pieces.length <= 12, ou + ' : trop de pièces (' + d.pieces.length + ')');
  uniques(d.zones, ou + ' zones'); uniques(d.pieces, ou + ' pièces');
  d.zones.forEach(function (z) { texte(z.mot, 30, ou + ' zone ' + z.id); if (z.img) dessin(z.img, ou + ' zone'); if (z.tete) ok(!!D.QUI[z.tete], ou + ' : personne inconnue ' + z.tete); });
  d.pieces.forEach(function (p) {
    texte(p.mot, 30, ou + ' pièce ' + p.id); if (p.img) dessin(p.img, ou + ' pièce ' + p.id); else ok(d.forme !== 'perso' && d.forme !== 'table', ou + ' : pièce sans dessin ' + p.id);
    if (p.z) ok(!!parId(d.zones, p.z), ou + ' : la pièce ' + p.id + ' vise une zone inconnue ' + p.z);
    if (p.g) ok(d.zones.some(function (z) { return z.g === p.g; }), ou + ' : la pièce ' + p.id + ' n’a aucune zone ' + p.g);
    (p.apres || []).forEach(function (a) { ok(a !== p.id, ou + ' : ' + p.id + ' après lui-même'); });
    if (p.apres && p.apres.some(function (a) { return parId(d.pieces, a); })) texte(p.avant, 110, ou + ' ordre de ' + p.id);
    if (p.aide) texte(p.aide, 120, ou + ' aide de ' + p.id);
  });
  if (d.forme === 'perso') {
    d.pieces.forEach(function (p) { if (p.z) { var porte = {}; porte[p.id] = 1; ok(D.noe(porte, '') !== D.noe({}, ''), ou + ' : l’habit ' + p.id + ' ne se voit pas sur Noé'); } });
    Object.keys(d.base || {}).forEach(function (b) { var porte = {}; porte[b] = 1; ok(D.noe(porte, '') !== D.noe({}, ''), ou + ' : l’habit de départ ' + b + ' ne se voit pas'); });
    if (d.meteo) { dessin(d.meteo.img, ou + ' météo'); texte(d.meteo.mot, 24, ou + ' météo'); }
  }
  if (d.forme === 'table') d.zones.forEach(function (z) { ok(z.x >= 0 && z.y >= 0 && z.x + z.w <= 100.5 && z.y + z.h <= 100.5, ou + ' : la place ' + z.id + ' sort du set'); ok(z.cap === 1, ou + ' : place sans capacité'); });
  if (d.forme === 'cases') d.zones.forEach(function (z, i) { ok(z.num === i + 1 && z.cap === 1, ou + ' : cases mal numérotées'); });

  var sol = M.resoudre(d);
  ok(!!sol, ou + ' : AUCUNE SOLUTION');
  if (!sol) return;
  if (d.direct) {
    // on rejoue les poses une à une, comme le jeu : place acceptée, ordre respecté, place libre
    var compte = {}, faits = Object.assign({}, d.base || {});
    sol.forEach(function (pz) {
      var p = parId(d.pieces, pz[0]), z = parId(d.zones, pz[1]);
      ok(M.accepte(p, z), ou + ' : pose refusée ' + pz);
      ok(!(p.apres || []).some(function (a) { return !faits[a] && parId(d.pieces, a); }), ou + ' : ordre non respecté pour ' + p.id);
      ok(!z.cap || (compte[z.id] || 0) < z.cap, ou + ' : zone pleine ' + z.id);
      compte[z.id] = (compte[z.id] || 0) + 1; faits[p.id] = 1;
    });
    var bonnes = d.pieces.filter(function (p) { return p.z || p.g; }), pieges = d.pieces.filter(function (p) { return !(p.z || p.g); });
    if (d.fin === 'zones') { ok(d.zones.every(function (z) { return compte[z.id] === z.cap; }), ou + ' : il reste des places vides'); }
    else ok(sol.length === bonnes.length, ou + ' : des pièces ne trouvent pas leur place');
    ok(bonnes.length >= 2, ou + ' : moins de deux pièces à poser');
    pieges.forEach(function (p) { ok(!d.zones.some(function (z) { return M.accepte(p, z); }), ou + ' : le piège ' + p.id + ' est accepté'); texte(p.aide, 120, ou + ' piège ' + p.id); });
    // une erreur doit être possible (sinon ce n'est pas un défi) : une pièce refusée quelque part, un ordre, ou un piège
    var refus = pieges.length > 0 || bonnes.some(function (p) { return d.zones.some(function (z) { return !M.accepte(p, z); }) || (p.apres || []).some(function (a) { return parId(d.pieces, a); }); });
    ok(refus || bonnes.length > d.zones.length, ou + ' : aucune erreur possible');
    if (d.forme === 'bacs' || d.forme === 'plan') bonnes.forEach(function (p) { ok(!!p.aide, ou + ' : pas d’aide pour ' + p.id); });
  } else {
    ok(!M.verdict(d, sol), ou + ' : la solution trouvée est refusée');
    ok(!!M.verdict(d, {}), ou + ' : valider sans rien poser est accepté');
    ok((d.regles || []).length >= 1, ou + ' : aucune règle');
    (d.regles || []).forEach(function (r, i) {
      ok(/^(tous|bon|dans|avant|pasDans|fam|famMax|famPas|chacun)$/.test(r.r), ou + ' : règle inconnue ' + r.r);
      texte(r.aide, 120, ou + ' règle ' + i);
      if (r.dit) texte(r.dit, 60, ou + ' règle ' + i);
      if (r.p) ok(!!parId(d.pieces, r.p), ou + ' : règle sur une carte absente ' + r.p);
      if (r.r === 'dans' || r.r === 'pasDans') r.z.forEach(function (z) { ok(!!parId(d.zones, z), ou + ' : règle sur une zone absente ' + z); });
      if (r.r === 'avant') ok(d.zones.findIndex(function (z) { return z.id === r.z; }) > 0, ou + ' : « avant ' + r.z + ' » impossible');
      if (r.r === 'fam' || r.r === 'famPas') ok(!!parId(d.zones, r.z), ou + ' : règle sur une zone absente');
      if (r.fam && r.r !== 'famPas' && !(r.r === 'fam' && r.min === 0)) ok(d.pieces.some(function (p) { return p.fam === r.fam; }), ou + ' : famille absente ' + r.fam);
    });
    // chaque règle sert : il existe un rangement complet qu'elle seule refuse… on vérifie au moins qu'un mauvais rangement est refusé
    var ids = Object.keys(sol).filter(function (k) { return sol[k]; }), faux = 0, essais = 0, a, b, autre;
    for (a = 0; a < ids.length; a++) for (b = 0; b < d.zones.length; b++) {
      if (d.zones[b].id === sol[ids[a]]) continue;
      autre = Object.assign({}, sol); autre[ids[a]] = d.zones[b].id; essais++;
      if (M.verdict(d, autre)) faux++;
    }
    if (d.zones.length > 1) ok(faux > 0, ou + ' : déplacer une carte n’est jamais refusé');
    if (d.forme === 'cases') {
      ok(ids.length === d.pieces.length && d.pieces.every(function (p) { return sol[p.id] === p.z; }), ou + ' : l’ordre trouvé n’est pas l’ordre voulu');
      // l'ordre d'arrivée ne doit pas déjà être le bon
      ok(d.pieces.some(function (p, i) { return p.z !== d.zones[i].id; }), ou + ' : les cartes arrivent déjà dans l’ordre');
      // l'ordre est unique : toute permutation différente est refusée
      for (a = 0; a < ids.length; a++) for (b = a + 1; b < ids.length; b++) { autre = Object.assign({}, sol); autre[ids[a]] = sol[ids[b]]; autre[ids[b]] = sol[ids[a]]; ok(!!M.verdict(d, autre), ou + ' : deux cartes échangées sont acceptées'); }
    }
    // le jeu rend les cartes fautives : en les enlevant, on ne doit pas tourner en rond (le verdict suivant existe ou tout est juste)
    var v = M.verdict(d, {}); ok(v && typeof v.aide === 'string' && Array.isArray(v.fautifs), ou + ' : verdict mal formé');
  }
  // contrôles de cohérence propres à certaines activités
  if (m.id === 'cartable') {
    var cours = M.EMPLOI[M.lendemain(d.auj)], dedans = d.pieces.filter(function (p) { return p.z; }).map(function (p) { return p.id; }).sort();
    var attendu = ['trousse', 'agenda'].concat(cours.map(function (c) { return M.MATIERES[c].img; })).sort();
    ok(M.JOURS.indexOf(M.lendemain(d.auj)) >= 0, ou + ' : le lendemain n’est pas un jour d’école');
    ok(dedans.join() === attendu.join(), ou + ' : le cartable ne correspond pas à l’emploi du temps (' + dedans + ' / ' + attendu + ')');
    ok(d.panneau && d.panneau.p === 'emploi' && d.panneau.auj === d.auj, ou + ' : emploi du temps absent');
  }
  if (m.id === 'courses' && d.forme === 'plan') d.pieces.forEach(function (p) { ok(parId(d.zones, p.z).rayon === M.PRODUITS[p.id][1], ou + ' : ' + p.id + ' dans le mauvais rayon'); });
  if (m.id === 'courses' && d.forme === 'cases') {
    var rangs = d.pieces.slice().sort(function (x, y) { return x.z < y.z ? -1 : 1; }).map(function (p) { return M.PARCOURS.indexOf(M.PRODUITS[p.id][1]); });
    ok(rangs.every(function (r, i) { return r >= 0 && (i === 0 || r > rangs[i - 1]); }), ou + ' : l’ordre des courses ne suit pas le parcours du magasin (' + rangs + ')');
  }
  if (m.id === 'table') {
    ok(d.convives.length >= 1 && d.convives.every(function (c) { return !!D.QUI[c]; }), ou + ' : convives');
    ok(d.zones.filter(function (z) { return z.g === 'assiette'; }).length === d.convives.length, ou + ' : une assiette par personne');
  }
}

function relier(d, ou) {
  uniques(d.items, ou); texte(d.aide, 170, ou + ' aide');
  d.items.forEach(function (it) { if (it.img) dessin(it.img, ou + ' ' + it.id); texte(it.mot, 30, ou + ' ' + it.id); });
  var parK = {}; d.items.forEach(function (it) { (parK[it.k] = parK[it.k] || []).push(it); });
  ok(Object.keys(parK).length >= 2 && Object.keys(parK).length <= 6, ou + ' : nombre de paires');
  Object.keys(parK).forEach(function (k) {
    ok(parK[k].length === 2, ou + ' : la paire ' + k + ' a ' + parK[k].length + ' éléments');
    if (d.forme === 'colonnes') ok(parK[k].map(function (x) { return x.cote; }).sort().join() === 'd,g', ou + ' : paire ' + k + ' pas répartie gauche/droite');
    else ok(parK[k][0].img === parK[k][1].img, ou + ' : la paire ' + k + ' n’a pas deux images pareilles');
  });
  if (d.forme === 'paires') { var im = Object.keys(parK).map(function (k) { return parK[k][0].img; }); ok(im.filter(function (x, i) { return im.indexOf(x) !== i; }).length === 0, ou + ' : deux paires identiques'); }
  if (d.forme === 'colonnes') { var dr = d.items.filter(function (x) { return x.cote === 'd'; }).map(function (x) { return x.mot; }); ok(dr.filter(function (x, i) { return dr.indexOf(x) !== i; }).length === 0, ou + ' : deux réponses identiques'); }
}

function dose(d, ou) {
  uniques(d.pots, ou); ok(d.pots.length >= 1 && d.pots.length <= 4, ou + ' : nombre de pots');
  d.pots.forEach(function (p) {
    dessin(p.img, ou); texte(p.mot, 24, ou); texte(p.peu, 90, ou + ' peu'); texte(p.trop, 90, ou + ' trop');
    ok(!!M.UNITES[p.unite], ou + ' : unité inconnue ' + p.unite);
    ok(p.besoin >= 1 && p.besoin < p.max && p.max <= 6, ou + ' : dose impossible (' + p.besoin + ' / ' + p.max + ')');
  });
  if (d.pots.length === 1) ok(d.txt.indexOf(String(d.pots[0].besoin)) >= 0 || /un|deux|trois|quatre|cinq/i.test(d.txt), ou + ' : la consigne ne dit pas combien');
}

function geste(d, ou) {
  var etats = D.GESTES[d.objet];
  ok(!!etats, ou + ' : objet inconnu ' + d.objet);
  if (!etats) return;
  ok(d.depart >= 0 && d.depart + d.etapes.length <= etats.length - 1, ou + ' : plus d’étapes que de dessins (' + d.depart + ' + ' + d.etapes.length + ' / ' + etats.length + ')');
  d.etapes.forEach(function (e, i) {
    texte(e.txt, 120, ou + ' étape ' + i); texte(e.aide, 110, ou + ' aide ' + i);
    [e.de, e.vers].concat(e.faux || []).forEach(function (pt) { ok(pt.length === 2 && pt[0] >= 4 && pt[0] <= 116 && pt[1] >= 4 && pt[1] <= 96, ou + ' étape ' + i + ' : point hors du dessin ' + pt); });
    ok(Math.hypot(e.de[0] - e.vers[0], e.de[1] - e.vers[1]) >= 16, ou + ' étape ' + i + ' : départ et arrivée trop proches');
    (e.faux || []).forEach(function (f) { ok(Math.hypot(f[0] - e.vers[0], f[1] - e.vers[1]) >= 22, ou + ' étape ' + i + ' : faux rond trop près du bon'); ok(Math.hypot(f[0] - e.de[0], f[1] - e.de[1]) >= 16, ou + ' étape ' + i + ' : faux rond sur le départ'); });
  });
}

function reglage(d, ou) {
  uniques(d.boutons, ou);
  var s = d.panneau.symboles, chaud = 0; s.forEach(function (x) { if (M.CHALEUR[x]) chaud = M.CHALEUR[x]; });
  ok(d.boutons.length >= 2, ou + ' : moins de deux boutons');
  ok(d.boutons.some(function (b) { return b.options.some(function (o) { return !o.ok; }); }), ou + ' : aucune erreur possible');
  d.boutons.forEach(function (b) {
    texte(b.mot, 16, ou + ' ' + b.id); texte(b.aide, 110, ou + ' aide ' + b.id); uniques(b.options, ou + ' ' + b.id);
    ok(b.options.some(function (o) { return o.ok; }), ou + ' : aucun bon réglage pour ' + b.id);
    b.options.forEach(function (o) { texte(o.mot, 12, ou + ' ' + b.id); });
    var bon = b.options.filter(function (o) { return o.ok; }).map(function (o) { return o.id; }).join();
    if (b.id === 'lavage') ok(bon === (s.indexOf('laveMain') >= 0 ? 'main' : 'machine'), ou + ' : lavage contraire à l’étiquette');
    if (b.id === 'chaleur') ok(bon === [30, 40, 60].filter(function (c) { return c <= chaud; }).map(function (c) { return 'c' + c; }).join() && chaud > 0, ou + ' : température contraire à l’étiquette');
    if (b.id === 'seche') ok(bon === (s.indexOf('secheOui') >= 0 ? 'oui' : 'non') && (s.indexOf('secheOui') >= 0) !== (s.indexOf('sechePas') >= 0), ou + ' : sèche-linge contraire à l’étiquette');
    if (b.id === 'fer') ok(bon === (s.indexOf('ferOui') >= 0 ? 'oui' : 'non') && (s.indexOf('ferOui') >= 0) !== (s.indexOf('ferPas') >= 0), ou + ' : repassage contraire à l’étiquette');
  });
  ok(!(s.indexOf('laveMain') >= 0 && chaud), ou + ' : étiquette contradictoire');
}

function phrase(d, ou) {
  uniques(d.tuiles, ou); ok(d.tuiles.length >= 3 && d.tuiles.length <= 9, ou + ' : nombre d’étiquettes');
  d.tuiles.forEach(function (t) { ok(typeof t.mot === 'string' && t.mot.length >= 1 && t.mot.length <= 22 && !/'/.test(t.mot), ou + ' : étiquette ' + t.id); });
  ok(d.accepte.length >= 1, ou + ' : aucune phrase acceptée');
  d.accepte.forEach(function (a) {
    a.forEach(function (id) { ok(!!parId(d.tuiles, id), ou + ' : étiquette absente ' + id); });
    ok(a.filter(function (x, i) { return a.indexOf(x) !== i; }).length === 0, ou + ' : étiquette utilisée deux fois');
    var s = a.map(function (id) { return (parId(d.tuiles, id) || {}).mot; }).join(' ');
    ok(/^[A-ZÀÉÈÊÎÔÇ]/.test(s) || /^\d|^[-•]/.test(s), ou + ' : la phrase ne commence pas par une majuscule « ' + s + ' »');
    ok(/[.!?…]$/.test(s) || d.sansPoint, ou + ' : la phrase ne finit pas par un point « ' + s + ' »');
  });
  ok(d.accepte[0].map(function (id) { return parId(d.tuiles, id).mot; }).join(' ') === M.typo(d.modele), ou + ' : le modèle ne correspond pas à la phrase');
  ok(d.tuiles.slice(0, d.accepte[0].length).map(function (t) { return t.id; }).join() !== d.accepte[0].join(), ou + ' : les étiquettes arrivent déjà dans l’ordre');
}

function choix(d, ou) {
  uniques(d.options, ou); ok(d.options.length >= 2 && d.options.length <= 5, ou + ' : nombre de réponses');
  ok(d.options.filter(function (o) { return o.ok; }).length === 1, ou + ' : il faut exactement une bonne réponse');
  d.options.forEach(function (o) { texte(o.mot, d.tuiles ? 30 : 60, ou + ' ' + o.id); if (o.img) dessin(o.img, ou); if (d.tuiles) ok(!!o.img, ou + ' : tuile sans dessin'); if (!o.ok) texte(o.aide, 150, ou + ' aide ' + o.id); });
  var mots = d.options.map(function (o) { return o.mot; }); ok(mots.filter(function (x, i) { return mots.indexOf(x) !== i; }).length === 0, ou + ' : deux réponses identiques');
  if (d.panneau && d.panneau.p === 'collecte') ok(d.options.filter(function (o) { return o.ok; })[0].id === M.bacDuSoir(d.auj), ou + ' : mauvais bac pour ' + d.auj + ' soir');
  if (d.panneau && d.panneau.p === 'listes') {
    var manque = d.panneau.liste.filter(function (x) { return d.panneau.chariot.indexOf(x) < 0; });
    ok(manque.length === 1 && d.options.filter(function (o) { return o.ok; })[0].id === manque[0], ou + ' : l’oubli ne correspond pas aux listes');
    d.options.forEach(function (o) { if (!o.ok) ok(d.panneau.chariot.indexOf(o.id) >= 0, ou + ' : fausse réponse absente du chariot'); });
    ok(d.panneau.chariot.every(function (x) { return d.panneau.liste.indexOf(x) >= 0; }), ou + ' : chariot hors liste');
  }
}

var MOTEURS = { depose: depose, relier: relier, dose: dose, geste: geste, reglage: reglage, phrase: phrase, choix: choix };
var types = {}, ids = {}, defis = {};
[4, 7].forEach(function (age) {
  var liste = M.MISSIONS[age];
  ok(liste.length === (age === 4 ? 8 : 10), age + ' ans : ' + liste.length + ' activités');
  liste.forEach(function (m) {
    var ou0 = age + ' ans ' + m.id;
    ok(!ids[m.id], ou0 + ' : identifiant d’activité en double'); ids[m.id] = 1;
    texte(m.nom, 26, ou0 + ' nom'); texte(m.retenir, 150, ou0 + ' à retenir'); texte(m.defi, 150, ou0 + ' défi en vrai');
    ok(!defis[m.defi], ou0 + ' : défi en double'); defis[m.defi] = 1;
    dessin(m.ico, ou0 + ' icône'); ok(/^#[0-9a-f]{6}$/i.test(m.teinte), ou0 + ' : teinte');
    ok(m.manches.length >= 4 && m.manches.length <= 6, ou0 + ' : ' + m.manches.length + ' manches');
    m.manches.forEach(function (manche, i) {
      var ou = ou0 + ' manche ' + (i + 1), g, d, variantes = {};
      for (g = 1; g <= TIRAGES; g++) {
        try { d = M.concret(manche, M.alea(g)); } catch (e) { ok(false, ou + ' : plantage au tirage ' + g + ' : ' + e.message); continue; }
        ok(!!MOTEURS[d.t], ou + ' : moteur inconnu ' + d.t);
        if (!MOTEURS[d.t]) continue;
        types[age + d.t] = 1; variantes[JSON.stringify(d)] = 1;
        texte(d.txt, age === 4 ? 120 : 140, ou + ' consigne'); texte(d.savoir, 150, ou + ' à savoir');
        panneau(d.panneau, ou);
        try { MOTEURS[d.t](d, ou, m); } catch (e2) { ok(false, ou + ' : contrôle planté au tirage ' + g + ' : ' + e2.message); }
        if (typeof manche !== 'function') break;
      }
      if (typeof manche === 'function' && d && !(d.t === 'choix' && d.auj)) ok(Object.keys(variantes).length >= 2, ou + ' : toujours le même tirage');
    });
    // même graine, même manche (pour rejouer un essai)
    m.manches.forEach(function (manche, i) { if (typeof manche !== 'function') return; var u = '', v = ''; try { u = JSON.stringify(M.concret(manche, M.alea(7))); v = JSON.stringify(M.concret(manche, M.alea(7))); } catch (e) { u = 'x'; } ok(u === v, ou0 + ' manche ' + (i + 1) + ' : tirage non reproductible'); });
  });
  ok(Object.keys(types).filter(function (k) { return k.charAt(0) === String(age); }).length >= (age === 4 ? 4 : 6), age + ' ans : pas assez de variété de manipulations');
});

/* ───────── les fichiers ───────── */
var html = fs.readFileSync(path.join(__dirname, 'index.html'), 'utf8'), css = fs.readFileSync(path.join(__dirname, 'style.css'), 'utf8'), js = fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8');
ok(/<html lang="fr"/.test(html), 'index.html : langue');
ok(/href="\.\.\/jeux\/"/.test(html), 'index.html : lien retour vers ../jeux/');
ok(/\.\.\/cartes\/paquet\.js/.test(html), 'index.html : paquet de cartes');
ok(/Baloo\+2/.test(html), 'index.html : police Baloo 2');
ok(/name="viewport"/.test(html), 'index.html : viewport');
['donnees.js', 'dessins.js', 'jeu.js', 'style.css'].forEach(function (f) { ok(html.indexOf(f) >= 0 && fs.existsSync(path.join(__dirname, f)), 'index.html : ' + f); });
ok(!/<img|\.png|\.jpg|\.gif/.test(html.replace(/apercu\.jpg/g, '')) && !/url\((?!["']?data:)/.test(css), 'aucune image externe');
ok(/prefers-reduced-motion/.test(css), 'style.css : mouvement réduit');
ok(/speechSynthesis/.test(js) && /fr-FR/.test(js), 'jeu.js : voix française');
ok(/AudioContext/.test(js), 'jeu.js : sons');
ok(/localStorage/.test(js) && /maison-v1/.test(js), 'jeu.js : progression');
ok(/Paquet\.donner/.test(js), 'jeu.js : paquets de cartes');
ok(!/[\u{1F300}-\u{1FAFF}\u2600-\u2604\u2607-\u26FF]/u.test(html + js + fs.readFileSync(path.join(__dirname, 'donnees.js'), 'utf8')), 'aucun emoji');
ok(fs.existsSync(path.join(__dirname, 'apercu.jpg')), 'apercu.jpg présent');

console.log(nb + ' contrôles, ' + rates.length + ' échec' + (rates.length > 1 ? 's' : ''));
rates.slice(0, 60).forEach(function (r) { console.log('  ✗ ' + r); });
process.exit(rates.length ? 1 : 0);
