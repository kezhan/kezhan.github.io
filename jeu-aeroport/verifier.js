#!/usr/bin/env node
// node verifier.js : contrôle toutes les données de « L'aéroport des petits pilotes », sans navigateur.
// Pour 300 tirages de chaque activité : cinq défis bien formés, des textes soignés, des images qui existent,
// une solution juste (et l'état de départ qui ne l'est pas), des réponses uniques recalculées ici d'une autre façon,
// des simulations gagnables (montgolfière et souffle joués par le pilote automatique), des scènes qui se dessinent
// à toutes les tailles sans « NaN ». Vérifie aussi quelques lois de la physique du jeu. Code de sortie 1 au moindre échec.
'use strict';
var fs = require('fs'), path = require('path');
var A = require('./donnees.js'), D = require('./dessins.js');
globalThis.Aero = A; globalThis.Dessins = D; require('./scenes.js'); require('./grands.js');
var TIRAGES = 300, echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai && echecs.length < 60) { echecs.push(quoi); console.log('  ✗ ' + quoi); } else if (!vrai) echecs.push(quoi); return vrai; }
function textes(o, t) { t = t || []; if (typeof o === 'string') t.push(o); else if (o && typeof o === 'object') Object.keys(o).forEach(function (k) { textes(o[k], t); }); return t; }
function image(nom) { return !!(D.o[nom] || D.picto[nom]); }

/* ───────── les scènes se dessinent-elles ? (sans navigateur : on regarde seulement le SVG produit) ───────── */
var bidon = function () {}, sons = new Proxy({}, { get: function () { return bidon; } }), ageCourant = 4;
var T = A.SCENES({ gagne: bidon, oups: bidon, ecrire: bidon, dire: bidon, sons: sons, majBas: bidon, age: function () { return ageCourant; }, bloque: function () { return false; } });
var TAILLES = [[358, 560], [820, 250], [600, 230], [990, 520], [1330, 500]];
function dessine(d, S, ou) {
  TAILLES.forEach(function (t) {
    var s;
    try { s = T[d.type].html ? T[d.type].html(S, d) : T[d.type].vue(S, t[0], t[1], d); if (T[d.type].bas) s += T[d.type].bas(S, d); }
    catch (e) { ok(false, ou + ' : la scène ne se dessine pas en ' + t.join('x') + ' (' + e.message + ')'); return; }
    ok(!/NaN|undefined|Infinity|null/.test(s.replace(/"null"/g, '')), ou + ' : dessin abîmé en ' + t.join('x') + ' (' + (/.{30}(NaN|undefined|Infinity|null).{30}/.exec(s) || [''])[0] + ')');
    ok((s.match(/<g/g) || []).length === (s.match(/<\/g>/g) || []).length, ou + ' : balises <g> mal fermées');
  });
}

/* ───────── les contrôles propres à chaque sorte de défi ───────── */
var V = {};
V.tri = function (d, ou, id) {
  var bacs = d.bacs.map(function (b) { return b.id; }), ids = {}, pris = {};
  ok(d.objets.length >= 3 && d.objets.length <= 4, ou + ' : 3 ou 4 objets');
  d.objets.forEach(function (o) {
    ok(bacs.indexOf(o.bac) >= 0, ou + ' : bac inconnu pour ' + o.id); ok(!ids[o.id], ou + ' : objet en double ' + o.id); ids[o.id] = 1; pris[o.bac] = 1;
    ok(o.texte || image(o.img), ou + ' : image absente ' + o.img); ok(o.dit && o.dit.length > 10, ou + ' : pas d\'explication pour ' + o.id);
    if (id === 'vole') ok((o.bac === 'ciel') === !!A.CHOSES[o.id].f, ou + ' : ' + o.id + ' vole-t-il ?');
    if (id === 'familles') ok(o.bac === A.CHOSES[o.id].f, ou + ' : famille de ' + o.id);
    if (d.decor === 'pistes') ok((o.besoin <= 1200) === (o.bac === 'courte') && o.besoin <= 3000, ou + ' : piste pour ' + o.besoin + ' m');
    d.bacs.forEach(function (b) { ok(A.bonBac(d, o.id, b.id) === (b.id === o.bac), ou + ' : bonBac ' + o.id + '/' + b.id); });
  });
  ok(Object.keys(pris).length >= 2, ou + ' : au moins deux bacs doivent servir');
  if (d.decor === 'forces') ok(d.objets.length === 4 && Object.keys(pris).length === 4, ou + ' : quatre forces, quatre flèches');
};
V.ranger = function (d, ou) {
  var v = d.objets.map(function (o) { return o.v; }), tri = v.slice().sort(function (a, b) { return a - b; }), i;
  for (i = 1; i < tri.length; i++) ok(tri[i] > tri[i - 1], ou + ' : deux objets de même rang');
  ok(v.join() !== tri.join() && v.join() !== tri.slice().reverse().join(), ou + ' : déjà rangé au départ');
  d.objets.forEach(function (o) { ok(image(o.img), ou + ' : image absente ' + o.img); });
  var S = A.solution(d), S2 = { cases: S.cases.slice() }; S2.cases.reverse(); ok(!A.juge(d, S2).ok, ou + ' : l\'ordre inverse ne doit pas passer');
  S2 = { cases: S.cases.slice() }; var x = S2.cases[0]; S2.cases[0] = S2.cases[1]; S2.cases[1] = x; ok(!A.juge(d, S2).ok && A.juge(d, S2).aide, ou + ' : deux voisins échangés doivent être refusés, avec une aide');
};
V.souffle = function (d, ou) {
  ok(d.zone[0] > d.de + 20 && d.zone[1] <= 96 && d.zone[1] - d.zone[0] >= 10, ou + ' : zone mal placée'); ok(image(d.objet), ou + ' : image');
  var S = A.solution(d); ok(S.resultat === 'bon' && S.duree < 15, ou + ' : le pilote n\'y arrive pas (' + S.resultat + ', ' + S.duree + ' s)');
  var S2 = A.debut(d), r = null, t = 0; while (!r && t < 20) { r = A.soufflePas(d, S2, false, 1 / 60); t += 1 / 60; } ok(!r, ou + ' : sans souffler, rien ne doit se passer');
  S2 = A.debut(d); r = null; t = 0; while (!r && t < 30) { r = A.soufflePas(d, S2, true, 1 / 60); t += 1 / 60; }
  ok(d.mur ? r === 'bon' : r === 'trop', ou + ' : en soufflant sans arrêt, ' + (d.mur ? 'on arrive' : 'on va trop loin') + ' (' + r + ')');
  // un enfant moins précis : il réagit avec un quart de seconde de retard
  S2 = A.debut(d); r = null; t = 0; var file = [];
  while (r !== 'bon' && t < 40) { file.push(A.soufflePilote(d, S2)); r = A.soufflePas(d, S2, file.length > 15 ? file.shift() : false, 1 / 60); if (r === 'trop') { S2.x = d.de; S2.v = 0; } t += 1 / 60; }
  ok(r === 'bon', ou + ' : avec un quart de seconde de retard, on doit encore y arriver');
};
V.chute = function (d, ou) {
  var t = d.objets.map(function (o) { return o.t; }), rep = d.rep, autres = t.filter(function (x, i) { return i !== rep; });
  d.objets.forEach(function (o) { ok(image(o.id), ou + ' : image absente ' + o.id); });
  if (d.q === 'premier') ok(autres.every(function (x) { return x < 0 || x - t[rep] >= 0.8; }) && t[rep] > 0, ou + ' : le premier arrivé n\'est pas net');
  else if (d.q === 'dernier') ok(autres.every(function (x) { return x > 0 && t[rep] - x >= 0.8; }), ou + ' : le dernier arrivé n\'est pas net');
  else ok(t[rep] < 0 && autres.every(function (x) { return x > 0; }), ou + ' : un seul doit monter');
  ok(d.question && d.mot, ou + ' : question et explication');
};
V.ballon = function (d, ou) {
  d.etapes.forEach(function (e) {
    if (!e.poser) ok(e.y[0] >= 20 && e.y[1] <= A.BALLON.haut - 40 && e.y[1] - e.y[0] >= 70 && e.tenir > 0, ou + ' : bande mal placée ' + e.y);
    if (e.x) ok(e.x[0] >= 4 && e.x[1] <= 96 && e.x[1] - e.x[0] >= 16, ou + ' : cible mal placée ' + e.x);
    if (e.x && d.montagne) ok(e.x[0] > d.montagne.x + d.montagne.l + 3 || e.x[1] < d.montagne.x - d.montagne.l - 3, ou + ' : la cible est dans la montagne');
    if (e.poser && e.x) ok(d.x0 < e.x[0] - 5 || d.x0 > e.x[1] + 5, ou + ' : on part déjà sur la cible');
  });
  if (d.montagne) ok(!A.dansMontagne(d, d.x0, 0) && d.vents.every(function (v) { return v.de > d.montagne.h + 20; }), ou + ' : la montagne gêne le départ ou dépasse dans le vent');
  [1 / 60, 1 / 30, 1 / 25].forEach(function (dt) {
    var S = A.debut(d), t = 0, r = null, chocs = 0;
    while (r !== 'gagne' && t < 90) { r = A.ballonPas(d, S, A.ballonPilote(d, S), dt); if (r === 'dur' || r === 'cote' || r === 'montagne') chocs++; t += dt; }
    ok(r === 'gagne' && chocs === 0, ou + ' : le pilote échoue à ' + Math.round(1 / dt) + ' images/s (' + r + ', ' + chocs + ' chocs, ' + Math.round(t) + ' s)');
  });
  // un pilote distrait : il ne décide que cinq fois par seconde
  var S = A.debut(d), t = 0, r = null, cmd = null, k = 0;
  while (r !== 'gagne' && t < 150) { if (k++ % 12 === 0) cmd = A.ballonPilote(d, S); r = A.ballonPas(d, S, cmd, 1 / 60); t += 1 / 60; }
  ok(r === 'gagne', ou + ' : un pilote plus lent doit finir par y arriver');
  S = A.debut(d); r = null; t = 0; while (r !== 'gagne' && t < 30) { r = A.ballonPas(d, S, null, 1 / 60); t += 1 / 60; } ok(r !== 'gagne', ou + ' : sans rien faire, on ne gagne pas');
  S = A.debut(d); r = null; t = 0; while (r !== 'gagne' && t < 30) { r = A.ballonPas(d, S, 'feu', 1 / 60); t += 1 / 60; } ok(r !== 'gagne', ou + ' : en chauffant sans arrêt, on ne gagne pas');
};
V.grille = function (d, ou) {
  var ch = A.chemin(d), but = d.pistes.filter(function (p) { return p.coul === d.coul; });
  ok(but.length === 1, ou + ' : une seule piste de la bonne couleur'); ok(ch && ch.length >= d.cols - 1, ou + ' : pas de chemin');
  ok(d.murs.indexOf(d.depart.join(',')) < 0 && d.pistes.every(function (p) { return d.murs.indexOf(p.c + ',' + p.r) < 0; }), ou + ' : un camion sur le départ ou sur une piste');
  ok(Object.keys(d.pistes.reduce(function (s, p) { s[p.coul] = 1; return s; }, {})).length === d.pistes.length, ou + ' : deux pistes de même couleur');
  ok(A.solution(d).resultat === 'bon', ou + ' : le chemin ne mène pas à la piste');
  var S = A.debut(d); ok(A.grilleVa(d, S, -1, 0) === 'mur' && S.c === d.depart[0], ou + ' : on ne sort pas de la grille');
};
V.exp = function (d, ou) {
  ok(d.options.length === 3 && d.rep >= 0 && d.rep < 3, ou + ' : trois réponses');
  ok(Object.keys(d.options.reduce(function (s, x) { s[x] = 1; return s; }, {})).length === 3, ou + ' : réponses en double'); ok(d.question && d.mot.length > 30, ou + ' : question et explication');
};
V.tableau = function (d, ou) {
  var v = d.vols, k = d.verif[1], i;
  for (i = 0; i < v.length; i++) {
    ok(v[i].h >= 6 * 60 && v[i].h + v[i].retard <= 22 * 60 && v[i].h % 5 === 0, ou + ' : heure étrange');
    if (i) ok(v[i].h > v[i - 1].h, ou + ' : le tableau n\'est pas dans l\'ordre des heures');
  }
  ['ville', 'porte'].forEach(function (c) { ok(Object.keys(v.reduce(function (s, x) { s[x[c]] = 1; return s; }, {})).length === v.length, ou + ' : ' + c + ' en double'); });
  if (d.mode === 'options') ok(d.options.length === 3 && Object.keys(d.options.reduce(function (s, x) { s[x] = 1; return s; }, {})).length === 3, ou + ' : trois réponses différentes');
  if (d.verif[0] === 'porte') ok(d.options[d.rep] === A.fr('Porte ' + v[k].porte) && d.dit.indexOf(A.fr(A.deVille(v[k].ville))) > 0, ou + ' : porte');
  if (d.verif[0] === 'heure') ok(d.rep === k && d.dit.indexOf(A.fr(A.heure(v[k].h))) > 0, ou + ' : heure');
  if (d.verif[0] === 'retard') { var m = v[k].h + v[k].retard; ok(v[k].retard > 0 && d.options[d.rep] === A.fr(Math.floor(m / 60) + ' h ' + ('0' + m % 60).slice(-2)) && Math.floor(m / 60) > Math.floor(v[k].h / 60), ou + ' : retard (on doit passer l\'heure)'); ok(v.filter(function (x) { return x.retard; }).length === 1, ou + ' : un seul retard'); }
  if (d.verif[0] === 'attente') { var att = v[k].h - d.heure; ok(att > 0 && att < 60 && d.options[d.rep] === A.fr(att + ' minutes') && v.every(function (x) { return !x.retard; }), ou + ' : attente ' + att); }
  function lis(t) { return minutes(t); }
  if (d.verif[0] === 'attend') { var a9 = v[k].h - d.heure; ok(a9 > 60 && lis(d.options[d.rep]) === a9, ou + ' : attente ' + a9); }
  if (d.verif[0] === 'change') { var libres = v.filter(function (x) { return x.h >= d.heure + 45; }); ok(libres[0] === v[d.rep] && v.some(function (x) { return x.h > d.heure && x.h < d.heure + 45; }), ou + ' : correspondance'); }
  if (d.verif[0] === 'arrive') ok(v[k].retard > 0 && lis(d.options[d.rep]) === v[k].h + v[k].retard + d.duree && d.dit.indexOf(A.duree(d.duree)) > 0, ou + ' : arrivée');
  if (d.verif[0] === 'maison') ok(lis(d.options[d.rep]) === v[k].h - 120 - d.trajet && lis(d.options[d.rep]) >= 300, ou + ' : départ de la maison');
  if (d.verif[0] === 'troisieme') ok(v.filter(function (x) { return A.vraiDepart(x) < A.vraiDepart(v[d.rep]); }).length === 2 && v.filter(function (x) { return A.vraiDepart(x) === A.vraiDepart(v[d.rep]); }).length === 1 && v.filter(function (x) { return x.retard; }).length === 3, ou + ' : troisième');
  if (d.verif[0] === 'dernier') { var dep = v.map(A.vraiDepart), max = Math.max.apply(null, dep); ok(dep.indexOf(max) === d.rep && dep.lastIndexOf(max) === d.rep && d.rep !== v.length - 1, ou + ' : le dernier à partir doit être unique, et pas la dernière ligne'); ok(v.filter(function (x) { return x.retard; }).length === 2, ou + ' : deux retards'); }
};
V.vent = function (d, ou) {
  var e = d.caps.map(function (c) { return A.ecartCap(c, d.vent); }), tri = e.slice().sort(function (a, b) { return a - b; });
  ok(e[d.rep] === tri[0] && tri[0] <= 20 && tri[1] >= 60, ou + ' : l\'avion face au vent doit être net (' + e + ')'); ok(d.caps.length === d.pistes.length * 2, ou + ' : deux sens par piste');
};
V.aile = function (d, ou) {
  var bons = A.reglagesAile(d).filter(function (k) { return A.juge(d, k).ok; });
  ok(bons.length >= 1 && bons.length <= A.reglagesAile(d).length / 2, ou + ' : ' + bons.length + ' réglages gagnants');
  if (d.but === 'max') ok(bons.length === 1 && bons[0].angle === A.AILE.decroche, ou + ' : la plus grande portance est à ' + A.AILE.decroche + ' degrés');
  ok(A.reglagesAile(d).every(function (k) { var r = A.juge(d, k); return r.ok || (r.aide && r.aide.length > 20); }), ou + ' : chaque échec doit être expliqué');
};
V.forces = function (d, ou) {
  var s = A.solution(d), nb = 0, L, T2; ok(s.L >= 1 && s.L <= 9 && s.T >= 1 && s.T <= 9, ou + ' : solution hors des réglages');
  for (L = 1; L <= 9; L++) for (T2 = 1; T2 <= 9; T2++) { var r = A.juge(d, { L: L, T: T2 }); if (r.ok) nb++; else ok(r.aide && r.aide.length > 20, ou + ' : échec sans explication'); }
  ok(nb >= 1 && nb <= 40, ou + ' : ' + nb + ' réglages gagnants');
};
V.lancer = function (d, ou) {
  ok(image(d.modele), ou + ' : image');
  if (d.lire) { var x = A.vol(d.modele, d.angle0, d.force0).dist; A.tousVols(d.modele).forEach(function (k) { var o = A.optionsDistance(k.dist); ok(o.options.length === 3 && o.options.indexOf(o.bon) >= 0 && o.options[1] - o.options[0] >= 3 && o.options[2] - o.options[1] >= 3 && o.options[0] >= 1, ou + ' : réponses de mesure pour ' + k.dist); }); ok(x > 2, ou + ' : lancer de départ trop court'); return; }
  var bons = A.tousVols(d.modele).filter(function (k) { return k.dist >= d.zone[0] && k.dist <= d.zone[1]; });
  ok(bons.length >= 2 && bons.length <= 12, ou + ' : ' + bons.length + ' lancers gagnants sur 35'); ok(d.zone[0] >= 3 && (d.zone[1] > 50 || d.zone[1] <= 14.5), ou + ' : zone hors de la règle');
};
V.para = function (d, ou) {
  if (d.mode === 'pari') { var t = [d.ref.t, d.t0]; ok(t[d.rep] > t[1 - d.rep] && Math.abs(A.tempsChute(1, t[0]) - A.tempsChute(1, t[1])) > 2, ou + ' : la grande toile doit arriver nettement après'); return; }
  var bons = A.PARA.tailles.filter(function (t) { return A.juge(d, { t: t }).ok; });
  ok(bons.length >= 1 && bons.length <= 3 && bons.indexOf(d.t0) < 0, ou + ' : tailles gagnantes ' + bons); if (d.but.egal || d.but.tmin != null) ok(bons.length === 1, ou + ' : une seule toile doit convenir (' + bons + ')');
  A.PARA.tailles.forEach(function (t) { var r = A.juge(d, { t: t }); ok(r.ok || (r.aide && r.aide.length > 20), ou + ' : échec sans explication'); });
};

// la série difficile : chaque réponse est recalculée à partir de ce que montre le dessin (les étiquettes), pas de la fabrique
function lu(d, nom) { var c = d.p.cartes.filter(function (x) { return x.nom === A.fr(nom); })[0]; return c && c.val ? +c.val.replace(/\u2212[\u00a0 ]?/, '-').replace(/[\u00a0 ](?=\d{3})/g, '').match(/-?\d+/)[0] : null; }
function minutes(t) { var m = /(\d+)\u00a0h(?:\u00a0(\d+))?/.exec(t); return m ? +m[1] * 60 + +(m[2] || 0) : +/\d+/.exec(t)[0]; }
var CALCULS = {
  fuseaux: function (d) {
    var p = d.p, dec = function (v) { return v.ecart === 'heure de Paris' ? 0 : (v.ecart[0] === '+' ? 1 : -1) * +/\d+/.exec(v.ecart)[0]; }, su = p.villes.filter(function (v) { return v.h != null; })[0], q = p.villes[p.demande != null ? p.demande : p.villes.findIndex(function (v) { return v.h == null; })];
    p.villes.forEach(function (v) { ok(dec(v) === A.FUSEAUX[v.nom], 'fuseau de ' + v.nom); });
    return ((su.h - dec(su) + (p.trajet ? +/\d+/.exec(p.trajet)[0] : 0) + dec(q)) % 24 + 24) % 24;
  },
  route: function (d) {
    var v = lu(d, 'Vitesse'), D0 = lu(d, 'Distance'), c = d.p.cartes.filter(function (x) { return x.nom === 'Durée'; })[0], h = c.val ? minutes(c.val) / 60 : null;
    if (d.p.vent) v = lu(d, "Dans l'air") + d.p.vent * lu(d, 'Vent');
    return D0 == null ? v * h : h == null ? D0 / v : D0 / h;
  },
  jauge: function (d) {
    var p = d.p; if (p.parts) return lu(d, 'Réservoir plein') * p.niveau / p.parts;
    var h = lu(d, 'Durée'); return h == null ? (lu(d, 'Il reste') - lu(d, 'Réserve')) / lu(d, 'Par heure') : lu(d, 'Par heure') * h + (lu(d, 'Réserve') || 0);
  },
  boussole: function (d) {
    if (d.p.tourne) return ((lu(d, 'Cap') + d.p.tourne) % 360 + 360) % 360;
    var n = /vers (l\u2019est|l\u2019ouest|le nord-est|le nord-ouest|le sud-est|le sud-ouest|le sud)/.exec(d.dit)[1]; return { 'l\u2019est': 90, 'le sud': 180, 'l\u2019ouest': 270, 'le nord-est': 45, 'le sud-est': 135, 'le sud-ouest': 225, 'le nord-ouest': 315 }[n];
  },
  piste: function (d) { return (+d.p.num * 10 + 180) / 10; },
  valises: function (d) {
    var p = d.p.poids.map(function (x) { return +/\d+/.exec(x)[0]; }), s = p.reduce(function (a, b) { return a + b; }, 0);
    if (p.length === 1) return lu(d, 'Au plus') * 1000 - s * 1000 - +/(\d+)\u00a0g/.exec(d.p.poids[0])[1];
    ok(p.length === 4, 'valises : quatre'); return d.p.cartes[0].nom === 'En moyenne' ? s / 4 : s;
  },
  soute: function (d) { var m = lu(d, 'Une caisse'), M = lu(d, 'Soute, au plus'), k = 0; while ((k + 1) * m <= M) k++; ok(k * m < M, 'soute : le compte ne doit pas tomber juste'); return k; },
  levier: function (d) { ok(d.p.a <= 6 && d.p.b <= 6 && d.p.a !== d.p.b, 'levier : bras'); return d.p.m * d.p.a / d.p.b; },
  ciel: function (d) {
    if (lu(d, 'Altimètre') != null) return lu(d, 'Altimètre') / 1000 * 300; if (lu(d, 'Descente') != null) return lu(d, 'Altitude') / lu(d, 'Descente');
    var s = lu(d, 'Au sol'), t = lu(d, 'Dehors'); return t == null ? s - 6 * lu(d, 'Altitude') / 1000 : (s - t) / 6 * 1000;
  }
};
V.calcul = function (d, ou) {
  var x = CALCULS[d.image](d); ok(Math.abs(x - d.rep) < 1e-6 && Number.isInteger(d.rep) && Math.abs(d.rep) < 100000, ou + ' : ' + d.rep + ' au lieu de ' + x);
  ok(!!d.signe || d.rep >= 0, ou + ' : il faut la touche moins'); ok(d.aide.length > 20 && d.aide.length <= 215 && d.mot.length > 10 && d.mot.length <= 215, ou + ' : aide ou mot');
  ok(!(d.pieges || {})[d.rep], ou + ' : piège sur la bonne réponse'); if (d.image === 'fuseaux') ok(d.rep >= 0 && d.rep < 24, ou + ' : heure');
  d.p.cartes && d.p.cartes.forEach(function (c) { ok(c.nom.length <= 15 && (!c.val || c.val.length <= 14), ou + ' : étiquette trop longue ' + c.nom + ' / ' + c.val); });
  [d.rep + 1, d.rep * 2 + 3, -d.rep - 1].forEach(function (f) { var r = A.juge(d, { saisie: String(f) }); ok(!r.ok && r.aide, ou + ' : ' + f + ' ne doit pas passer'); });
};

/* ───────── tous les tirages ───────── */
var variantes = {};
[4, 7, 9].forEach(function (age) {
  ageCourant = age;
  ok(A.ACT[age].length >= 7, age + ' ans : au moins sept activités');
  A.ACT[age].forEach(function (act) {
    ok(D.act[act.id], act.id + ' : pas de vignette'); ok(act.nom && act.nom.length <= 30, act.id + ' : nom trop long');
    variantes[act.id] = {};
    for (var g = 0; g < TIRAGES; g++) {
      var defis;
      try { defis = A.defis(age, act.id, g); } catch (e) { ok(false, act.id + ' tirage ' + g + ' : ' + e.message); continue; }
      ok(defis.length === 5, act.id + ' : cinq défis');
      ok(JSON.stringify(defis) === JSON.stringify(A.defis(age, act.id, g)), act.id + ' : même graine, mêmes défis');
      variantes[act.id][JSON.stringify(defis)] = 1;
      defis.forEach(function (d, k) {
        var ou = age + ' ans ' + act.id + ' ' + (k + 1) + ' (tirage ' + g + ')';
        if (!ok(A.REGLES[d.type] && V[d.type] && T[d.type], ou + ' : sorte inconnue ' + d.type)) return;
        ok(d.dit && d.dit.length >= 12 && d.dit.length <= 215 && /[.!?…]$/.test(d.dit), ou + ' : consigne absente, trop longue ou sans point final (' + (d.dit || '').length + ')');
        textes(d).forEach(function (t) {
          ok(t.indexOf('\'') < 0, ou + ' : apostrophe droite dans « ' + t + ' »');
          ok(!/ [!?:;]/.test(t), ou + ' : espace sécable avant la ponctuation dans « ' + t + ' »');
          ok(!/undefined|NaN|null/.test(t), ou + ' : texte abîmé « ' + t + ' »');
        });
        var S0 = A.debut(d), sol = A.solution(d);
        ok(sol && A.juge(d, sol).ok, ou + ' : la solution n\'est pas acceptée');
        ok(!A.juge(d, S0).ok, ou + ' : l\'état de départ est déjà gagnant');
        V[d.type](d, ou, act.id);
        if (g < 12) { dessine(d, T[d.type].init(d), ou); var S1 = T[d.type].init(d); Object.keys(sol).forEach(function (c) { S1[c] = sol[c]; }); S1.vu = true; S1.phase = S1.phase && 'bas'; S1.pose = d.type === 'lancer' ? 5.4 : S1.pose; dessine(d, S1, ou + ' (résolu)'); }
      });
    }
  });
});
Object.keys(variantes).forEach(function (id) { var n = Object.keys(variantes[id]).length; ok(n >= (id === 'air' ? 6 : id === 'aile' ? 12 : id === 'souffle' || id === 'ballon' || id === 'chaud' ? 3 : 30), id + ' : seulement ' + n + ' variantes sur ' + TIRAGES + ' tirages'); });

/* ───────── la physique du jeu ───────── */
(function () {
  var v, a;
  for (v = 1; v <= 10; v++) { ok(A.portance(v, 10, 'plate') > A.portance(v - 1, 10, 'plate'), 'portance : elle grandit avec la vitesse'); ok(A.portance(v, 5, 'bombee') > A.portance(v, 5, 'plate'), 'portance : l\'aile bombée porte plus'); }
  ok(Math.abs(A.portance(8, 10, 'plate') / A.portance(4, 10, 'plate') - 4) < 0.01, 'portance : deux fois plus vite, quatre fois plus de portance');
  for (a = 5; a <= 15; a += 5) ok(A.portance(6, a, 'plate') > A.portance(6, a - 5, 'plate'), 'portance : elle grandit avec l\'inclinaison jusqu\'à 15 degrés');
  ok(A.portance(6, 20, 'plate') < A.portance(6, 15, 'plate') * 0.6 && A.portance(6, 25, 'bombee') < A.portance(6, 15, 'bombee') * 0.6, 'portance : au-delà de 15 degrés, l\'aile décroche');
  ok(A.portance(0, 15, 'bombee') === 0, 'portance : sans vent, pas de portance');
  for (a = 2; a <= 6; a++) ok(A.vitesseChute(1, a) < A.vitesseChute(1, a - 1) && A.vitesseChute(2, a) > A.vitesseChute(1, a), 'parachute : toile plus grande, chute plus lente ; charge plus lourde, chute plus rapide');
  ok(Math.abs(A.vitesseChute(2, 4) - A.vitesseChute(1, 2)) < 1e-9 && Math.abs(A.vitesseChute(3, 6) - A.vitesseChute(1, 2)) < 1e-9, 'parachute : charge double et toile double, même vitesse');
  ['fleche', 'planeur'].forEach(function (m) {
    var vols = A.tousVols(m), d = vols.map(function (k) { return k.dist; });
    ok(Math.max.apply(null, d) <= 14.5 && Math.min.apply(null, d) >= 0.5, m + ' : tous les lancers restent sur la règle (' + Math.min.apply(null, d) + ' à ' + Math.max.apply(null, d) + ' m)');
    ok(A.vol(m, 10, 5).dist > A.vol(m, 10, 1).dist && A.vol(m, 60, 3).dist < A.vol(m, 10, 3).dist, m + ' : plus fort va plus loin, trop vers le haut va moins loin');
    vols.forEach(function (k) { var x = A.vol(m, k.angle, k.force); ok(x.pts.every(function (p) { return p[1] >= 0 && p[1] < 5.4 && p[0] > -1.6; }) && x.duree < 6, m + ' ' + k.angle + '/' + k.force + ' : le vol sort du cadre (haut ' + x.haut.toFixed(1) + ' m, ' + x.duree.toFixed(1) + ' s)'); });
  });
  ok(A.vol('planeur', 0, 2).dist > A.vol('fleche', 0, 2).dist, 'papier : lancé doucement, le planeur va plus loin que la flèche');
  // la montgolfière : chauffer fait monter, laisser refroidir fait redescendre, la soupape fait descendre plus vite
  var d = { type: 'ballon', etapes: [{ y: [300, 400], tenir: 99 }], x0: 50 }, S = A.debut(d), i;
  for (i = 0; i < 240; i++) A.ballonPas(d, S, 'feu', 1 / 60); ok(S.y > 60 && S.vy > 0 && S.T > A.BALLON.Tneutre, 'ballon : en chauffant, il monte');
  var S2 = JSON.parse(JSON.stringify(S)); for (i = 0; i < 300; i++) { A.ballonPas(d, S, null, 1 / 60); A.ballonPas(d, S2, 'soupape', 1 / 60); } ok(S.vy < 0 && S2.y < S.y, 'ballon : en refroidissant il redescend, plus vite avec la soupape');
  ok(A.ecartCap(350, 10) === 20 && A.ecartCap(90, 270) === 180, 'vent : écart entre deux caps');
  ok(A.heure(545) === '9 h 05' && A.heure(600) === '10 h 00', 'heures : écriture');
})();

/* ───────── les dessins et les fichiers ───────── */
Object.keys(A.CHOSES).forEach(function (k) { ok(image(k), 'chose sans dessin : ' + k); ok(A.CHOSES[k].dit.length > 15, 'chose sans phrase : ' + k); });
Object.keys(A.OBJETS).forEach(function (k) { ok(image(k), 'objet sans dessin : ' + k); });
['oeuf', 'oeufCasse', 'caisse', 'caisseCassee', 'nid', 'port', 'enfant', 'soleil', 'bouee', 'camion', 'etoile', 'arbre', 'fleur', 'hangar', 'ballonVide', 'ballonBleu', 'flamme', 'soupape', 'vent', 'lacher', 'pousser', 'gonfler', 'lancer', 'plus', 'moins', 'coche', 'petit', 'grand'].forEach(function (k) { ok(image(k), 'dessin absent : ' + k); });
Object.keys(D.o).concat(Object.keys(D.picto)).forEach(function (k) { var s = D.o[k] || D.picto[k]; ok((s.match(/<g/g) || []).length === (s.match(/<\/g>/g) || []).length && !/NaN|undefined/.test(s), 'dessin abîmé : ' + k); });
['', 'joie', 'souffle', 'oups'].forEach(function (h) { ok(/^<svg/.test(D.pilou(h)) && !/undefined/.test(D.pilou(h)), 'Pilou ' + h); });
var html = fs.readFileSync(path.join(__dirname, 'index.html'), 'utf8');
(html.match(/(?:src|href)="([^"#:]+)"/g) || []).forEach(function (x) { var f = /"([^"]+)"/.exec(x)[1]; if (f.slice(-1) === '/') f += 'index.html'; ok(fs.existsSync(path.join(__dirname, f)), 'index.html : fichier absent ' + f); });
ok(/lang="fr"/.test(html) && /href="\.\.\/jeux\/"/.test(html) && /Baloo\+2/.test(html) && /\.\.\/cartes\/paquet\.js/.test(html), 'index.html : langue, retour vers ../jeux/, police Baloo 2, paquet de cartes');
ok(/speechSynthesis/.test(fs.readFileSync(path.join(__dirname, 'jeu.js'), 'utf8')) && /prefers-reduced-motion/.test(fs.readFileSync(path.join(__dirname, 'style.css'), 'utf8')), 'voix et moins de mouvement');
['index.html', 'style.css', 'jeu.js', 'scenes.js', 'donnees.js', 'dessins.js'].forEach(function (f) { ok(!/[\u{1F300}-\u{1FAFF}\u{2600}-\u{27BF}]/u.test(fs.readFileSync(path.join(__dirname, f), 'utf8').replace(/[★✗]/g, '')), f + ' : pas d\'emoji'); });
(function () {                                   // apercu.jpg : 640 x 360
  var f = path.join(__dirname, 'apercu.jpg'); if (!ok(fs.existsSync(f), 'apercu.jpg absent')) return;
  var b = fs.readFileSync(f), i = 2, w = 0, h = 0;
  while (i < b.length - 9) { if (b[i] !== 0xff) { i++; continue; } var m = b[i + 1]; if (m >= 0xc0 && m <= 0xc3) { h = b.readUInt16BE(i + 5); w = b.readUInt16BE(i + 7); break; } i += 2 + b.readUInt16BE(i + 2); }
  ok(w === 640 && h === 360, 'apercu.jpg : ' + w + 'x' + h + ' au lieu de 640x360');
})();

console.log(faits + ' contrôles, ' + echecs.length + ' échec(s)');
process.exit(echecs.length ? 1 : 0);
