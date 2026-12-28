#!/usr/bin/env node
// node verifier.js — relit toutes les données de La caserne des pompiers, sans navigateur.
// Contrôle que chaque mission est complète, que chaque manche (tirée 300 fois au hasard) a bien une solution juste et une seule,
// que les dessins existent, que les pièces et les plans sont jouables, que les numéros d'urgence sont les bons,
// et que les textes sont propres (longueur, typographie, pas d'émoji). Code de sortie 1 au moindre défaut.
'use strict';
global.window = {};
var M = require('./grands.js');
require('./dessins.js');
var D = global.window.Dessins, G = D.G;

var defauts = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai) { if (defauts.indexOf(quoi) < 0) defauts.push(quoi); } return vrai; }
function dessin(nom, ou) { ok(typeof G[nom] === 'string' && G[nom].length > 20, ou + ' : dessin « ' + nom + ' » absent'); }

/* ───────── les textes ───────── */
var LONG = { txt: 110, savoir: 140, aide: 135, retenir: 130, dit: 125, nom: 26, indice: 60, dire: 190 };
function texte(s, sorte, ou, max) {
  max = max || LONG[sorte] || 80;
  ok(typeof s === 'string' && s.trim() === s && s.length > 0, ou + ' : texte « ' + sorte + ' » vide ou mal bordé');
  if (typeof s !== 'string') return;
  ok(s.length <= max, ou + ' : « ' + sorte + ' » trop long (' + s.length + ' > ' + max + ') : ' + s);
  ok(!/'/.test(s), ou + ' : apostrophe droite : ' + s);
  ok(!/ [?!:;»]/.test(s) && !/« /.test(s), ou + ' : espace sécable avant un signe double : ' + s);
  ok(!/  /.test(s), ou + ' : double espace : ' + s);
  ok(!/[\u{1F000}-\u{1FFFF}\u{2600}-\u{27BF}\u{FE0F}]/u.test(s), ou + ' : émoji : ' + s);
  if (/^(txt|savoir|aide|retenir|dit|dire)$/.test(sorte)) ok(/[.!?…»]$/.test(s), ou + ' : « ' + sorte + ' » sans ponctuation finale : ' + s);
  ok(/^[A-ZÀÂÇÉÈÊÎÔ«0-9]/.test(s), ou + ' : « ' + sorte + ' » sans majuscule : ' + s);
}

/* ───────── les dessins : des balises bien fermées ───────── */
Object.keys(G).forEach(function (k) {
  var s = G[k];
  ok((s.match(/<g[ >]/g) || []).length === (s.match(/<\/g>/g) || []).length, 'dessin ' + k + ' : groupes mal fermés');
  ok(!/NaN|undefined/.test(s), 'dessin ' + k + ' : valeur manquante');
  ok((s.match(/"/g) || []).length % 2 === 0, 'dessin ' + k + ' : guillemets impairs');
});
Object.keys(D.FOND).forEach(function (k) { ok(!/NaN|undefined/.test(D.FOND[k]), 'fond ' + k + ' : valeur manquante'); ok(M.PIECES[k], 'fond ' + k + ' sans pièce'); });
['', 'joie', 'oups'].forEach(function (h) { ok(!/NaN|undefined/.test(D.tete(h) + D.pimpon(h, {}) + D.pimpon(h)), 'Pimpon ' + h + ' : valeur manquante'); });

/* ───────── les pièces de la maison ───────── */
Object.keys(M.PIECES).forEach(function (id) {
  var p = M.PIECES[id];
  ok(D.FOND[id], 'pièce ' + id + ' : pas de fond'); ok(/^(la|le) /.test(p.nom), 'pièce ' + id + ' : nom');
  var ids = {};
  p.objets.forEach(function (o) {
    var ou = 'pièce ' + id + ' / ' + o.id;
    dessin(o.img, ou); texte(o.mot, 'mot', ou, 26); texte(o.dit, 'dit', ou);
    ok(o.s >= 16, ou + ' : trop petit pour le doigt (' + o.s + ')');
    ok(o.x >= 0 && o.y >= 0 && o.x + o.s <= 120 && o.y + o.s <= 100, ou + ' : sort de la pièce');
    ok(!o.d === /[Pp]as de danger/.test(o.dit), ou + ' : « pas de danger » doit être dit des objets sûrs, et seulement d’eux');
    ok(!o.m || o.m === 'r' || o.m === 'c', ou + ' : mode inconnu');
    ok(!ids[o.id + (o.m || '')], ou + ' : identifiant en double'); ids[o.id + (o.m || '')] = 1;
  });
  ['ranger', 'chercher'].forEach(function (mode) {
    var joue = M.MISSIONS[mode === 'ranger' ? 4 : 7].some(function (m) { return m.manches.some(function (x) { return x.t === 'piece' && x.piece === id && x.mode === mode; }); });
    if (!joue) return;
    var objs = M.objetsDe(id, mode), dangers = objs.filter(function (o) { return o.d; }), vus = {};
    ok(dangers.length === (mode === 'ranger' ? 3 : 5), 'pièce ' + id + ' (' + mode + ') : ' + dangers.length + ' dangers');
    ok(objs.length - dangers.length >= 2, 'pièce ' + id + ' (' + mode + ') : il faut au moins deux objets sans danger');
    if (mode === 'ranger') ok(p.haut && p.haut[0] + 34 <= 120 && p.haut[1] >= 0, 'pièce ' + id + ' : étagère du haut');
    objs.forEach(function (a, i) {
      ok(!vus[a.id], 'pièce ' + id + ' (' + mode + ') : ' + a.id + ' en double'); vus[a.id] = 1;
      objs.slice(i + 1).forEach(function (b) {
        var ox = Math.min(a.x + a.s, b.x + b.s) - Math.max(a.x, b.x), oy = Math.min(a.y + a.s, b.y + b.s) - Math.max(a.y, b.y);
        ok(!(ox > 0.01 && oy > 0.01), 'pièce ' + id + ' (' + mode + ') : ' + a.id + ' et ' + b.id + ' se chevauchent');
      });
      if (mode === 'ranger' && p.haut) ok(!(a.x + a.s > p.haut[0] && a.x < p.haut[0] + 34 && a.y < p.haut[1] + 18), 'pièce ' + id + ' : ' + a.id + ' est sous l’étagère du haut');
    });
  });
});

/* ───────── les plans d'évacuation ───────── */
Object.keys(M.PLANS).forEach(function (id) {
  var l = M.PLANS[id].lignes, ou = 'plan ' + id, n = { D: 0, R: 0, S: 0, F: 0, A: 0 };
  ok(l.length % 2 === 1 && l.every(function (x) { return x.length === l[0].length; }) && l[0].length % 2 === 1, ou + ' : lignes inégales');
  l.forEach(function (x, y) { for (var i = 0; i < x.length; i++) { var c = x.charAt(i);
    if (y % 2 === 0 && i % 2 === 0) ok(c === '+', ou + ' : coin attendu en ' + i + ',' + y);
    else if (y % 2 === 0) ok(c === '-' || c === ' ', ou + ' : mur horizontal attendu en ' + i + ',' + y);
    else if (i % 2 === 0) ok(c === '|' || c === ' ', ou + ' : mur vertical attendu en ' + i + ',' + y);
    else { ok(' DSFAEoR'.indexOf(c) >= 0, ou + ' : case inconnue « ' + c + ' »'); if (n[c] !== undefined) n[c]++; }
    if (y === 0 || y === l.length - 1 || i === 0 || i === x.length - 1) ok(c !== ' ', ou + ' : le tour du plan doit être fermé');
  } });
  ok(n.D === 1 && n.R === 1 && n.S >= 1, ou + ' : il faut un départ, un point de rassemblement, au moins une sortie');
  var p = M.lirePlan(id), sur = M.chemin(p, 'FA'), direct = M.chemin(p, '');
  ok(p.w <= 8 && p.h <= 6 && Math.min(p.w, p.h) <= 5, ou + ' : trop grand pour un téléphone');
  if (!ok(!!sur, ou + ' : aucun chemin sûr')) return;
  ok(sur.some(function (c) { return 'SE'.indexOf(p.cases[c[1]][c[0]]) >= 0; }), ou + ' : le chemin sûr doit passer par une sortie');
  ok(sur.every(function (c) { return 'FA'.indexOf(p.cases[c[1]][c[0]]) < 0; }), ou + ' : le chemin sûr traverse une case interdite');
  sur.forEach(function (c, i) { if (i) ok(p.ouvert(sur[i - 1][0], sur[i - 1][1], c[0] - sur[i - 1][0], c[1] - sur[i - 1][1]), ou + ' : le chemin sûr traverse un mur'); });
  ok('oR'.indexOf(p.cases[p.but[1]][p.but[0]]) >= 0 && 'oR'.indexOf(p.cases[p.depart[1]][p.depart[0]]) < 0, ou + ' : on part de l’intérieur et on se retrouve dehors');
  if (n.F && !M.PLANS[id].lire) ok(direct.length < sur.length, ou + ' : la fumée doit barrer le chemin le plus court (' + direct.length + ' contre ' + sur.length + ')');
  if (n.A) ok(sur.some(function (c) { return p.cases[c[1]][c[0]] === 'E'; }), ou + ' : avec un ascenseur, le bon chemin passe par l’escalier');
  // ouvert() est symétrique
  for (var y = 0; y < p.h; y++) for (var x = 0; x < p.w - 1; x++) ok(p.ouvert(x, y, 1, 0) === p.ouvert(x + 1, y, -1, 0), ou + ' : mur à sens unique');
});

/* ───────── les manches ───────── */
var SON_IMG = { pinpon: 'camion', sonnette: 'velo', cuicui: 'oiseau' };
function manche(d, ou, age) {
  texte(d.txt, 'txt', ou); texte(d.savoir, 'savoir', ou); if (d.dire) texte(d.dire, 'dire', ou);
  if (d.img) dessin(d.img, ou); if (d.apres) dessin(d.apres, ou);
  if (d.t === 'choix') {
    var bons = d.options.filter(function (o) { return o.ok; });
    ok(d.options.length >= 2 && d.options.length <= 4, ou + ' : ' + d.options.length + ' réponses');
    ok(bons.length === 1, ou + ' : il faut une seule bonne réponse (' + bons.length + ')');
    var mots = {};
    d.options.forEach(function (o) {
      if (o.img) dessin(o.img, ou);
      ok(o.mot || (o.nom && o.img), ou + ' : réponse sans mot ni image nommée');
      if (o.mot) texte(o.mot, 'mot', ou, 52); if (o.nom) texte(o.nom, 'mot', ou, 45);
      if (!o.ok) texte(o.aide, 'aide', ou + ' (' + (o.mot || o.nom) + ')');
      ok(!mots[o.mot || o.nom], ou + ' : deux réponses identiques'); mots[o.mot || o.nom] = 1;
      if (age === 4) ok(!!o.img, ou + ' : à 4 ans, chaque réponse a une image');
    });
    if (age === 4) ok(d.options.length <= 3, ou + ' : à 4 ans, trois réponses au plus');
    if (d.son) { ok(M.SONS[d.son] && SON_IMG[d.son], ou + ' : bruit inconnu'); ok(bons[0] && bons[0].img === SON_IMG[d.son], ou + ' : le bruit ne correspond pas à la bonne réponse'); }
    if (d.plan) {      // le plan à lire : on recompte les pas nous-mêmes, en élargissant case par case
      var pl = M.lirePlan(d.plan), R = {}, front = [pl.depart], pas = 0, trouve = []; R[pl.depart] = 0;
      while (front.length) { pas++; var apres = []; front.forEach(function (c) { if (pl.cases[c[1]][c[0]] === 'S') return; [[0, 1], [0, -1], [1, 0], [-1, 0]].forEach(function (v) { var x = c[0] + v[0], y = c[1] + v[1]; if (!pl.ouvert(c[0], c[1], v[0], v[1]) || R[[x, y]] !== undefined || 'FAoR'.indexOf(pl.cases[y][x]) >= 0) return; R[[x, y]] = pas; apres.push([x, y]); }); }); front = apres; }
      for (var cx = 0; cx < pl.w; cx++) for (var cy = 0; cy < pl.h; cy++) if (pl.cases[cy][cx] === 'S') trouve.push(R[[cx, cy]] || Infinity);
      var court = Math.min.apply(null, trouve); ok(trouve.length === 3 && trouve.filter(function (z) { return z === court; }).length === 1 && court < Infinity, ou + ' : ' + d.plan + ' doit avoir une seule meilleure sortie');
      ok(bons[0].mot.replace(/\D/g, '') === String(trouve.indexOf(court) + 1) && d.savoir.indexOf(court + ' cases') > 0, ou + ' : ' + d.plan + ' : la meilleure sortie est la ' + (trouve.indexOf(court) + 1));
    }
    if (d.apres) ok(bons[0] && d.apres === 'triangle_' + { 'L’air': 'air', 'La chaleur': 'chaleur', 'Le combustible': 'combustible' }[bons[0].mot], ou + ' : le côté enlevé ne correspond pas à la bonne réponse');
  } else if (d.t === 'tri') {
    var ids = d.bacs.map(function (b) { return b.id; }), vus = {};
    ok(d.bacs.length >= 2 && d.bacs.length <= 5, ou + ' : ' + d.bacs.length + ' cases'); if (age === 4) ok(d.bacs.length <= 3, ou + ' : à 4 ans, trois cases au plus');
    d.bacs.forEach(function (b) { texte(b.mot, 'mot', ou, 20); if (b.img) dessin(b.img, ou); else ok(/^(\d+|[A-F]|L)$/.test(b.gros), ou + ' : case sans image'); });
    ok(d.items.length === d.n, ou + ' : ' + d.items.length + ' cartes tirées pour ' + d.n);
    d.items.forEach(function (it) {
      ok(ids.indexOf(it.bac) >= 0, ou + ' : case inconnue pour « ' + it.mot + ' »'); texte(it.mot, 'mot', ou, 54); texte(it.aide, 'aide', ou + ' (' + it.mot + ')');
      if (it.img) dessin(it.img, ou); else ok(age !== 4, ou + ' : à 4 ans, chaque carte a une image');
      ok(!vus[it.mot], ou + ' : carte en double « ' + it.mot + ' »'); vus[it.mot] = 1;
      Object.keys(it.aussi || {}).forEach(function (b) { ok(ids.indexOf(b) >= 0 && b !== it.bac, ou + ' : « aussi » incohérent'); texte(it.aussi[b], 'aide', ou, 140); });
    });
    if (d.n >= d.bacs.length && d.bacs.length <= 3) d.bacs.forEach(function (b) { ok(d.items.some(function (it) { return it.bac === b.id; }), ou + ' : aucune carte pour la case « ' + b.mot + ' »'); });
  } else if (d.t === 'ordre') {
    ok(d.etapes.length >= 3 && d.etapes.length <= 5, ou + ' : ' + d.etapes.length + ' étapes');
    ok(d.melange.slice().sort().join() === d.etapes.map(function (e, i) { return i; }).join() && d.melange.some(function (v, i) { return v !== i; }), ou + ' : mélange incorrect');
    d.etapes.forEach(function (e, i) { texte(e.mot, 'mot', ou, 44); if (e.img) dessin(e.img, ou); if (d.habille) { ok(e.id === M.TENUE[i].id, ou + ' : la tenue se met dans l’ordre pantalon, bottes, veste, casque, gants'); texte(e.indice, 'indice', ou); } });
    ok(d.habille || age !== 4, ou + ' : à 4 ans, on ne remet en ordre que des images');
  } else if (d.t === 'piece') {
    ok(M.PIECES[d.piece] && (d.mode === 'ranger' || d.mode === 'chercher'), ou + ' : pièce ou mode inconnu');
    ok(d.mode === (age === 4 ? 'ranger' : 'chercher'), ou + ' : mode de la pièce selon l’âge');
    if (d.mode === 'chercher') ok(/^Cinq dangers/.test(d.txt), ou + ' : la consigne annonce cinq dangers');
  } else if (d.t === 'lance') { ok(d.cibles >= 3 && d.cibles <= 5, ou + ' : nombre de flammes');
  } else if (d.t === 'echelle') { ok((d.arbres === 1 || d.arbres === 3) && d.chats >= 1 && d.chats <= d.arbres, ou + ' : arbres et chats');
  } else if (d.t === 'plan') { ok(!!M.PLANS[d.plan], ou + ' : plan inconnu');
  } else ok(false, ou + ' : sorte de manche inconnue « ' + d.t + ' »');
}

[4, 7, 9].forEach(function (age) {
  var L = M.MISSIONS[age], ids = {};
  ok(L.length === (age === 4 ? 8 : 9), age + ' ans : ' + L.length + ' missions');
  L.forEach(function (m) {
    var ou0 = age + ' ans / ' + m.id;
    ok(/^[a-z]+$/.test(m.id) && !ids[m.id], ou0 + ' : identifiant'); ids[m.id] = 1;
    texte(m.nom, 'nom', ou0, 22); texte(m.retenir, 'retenir', ou0); dessin(m.ico, ou0); ok(/^#[0-9a-f]{6}$/.test(m.teinte), ou0 + ' : teinte');
    ok(m.manches.length >= 3 && m.manches.length <= 7, ou0 + ' : ' + m.manches.length + ' manches');
    for (var g = 1; g <= 300; g++) {
      var rnd = M.alea(g * 7919 + age), vus = {};
      m.manches.forEach(function (x, i) { manche(M.concret(x, rnd, vus), ou0 + ' ' + (i + 1), age); });
    }
    // dans une même mission, une carte ou un pictogramme ne revient pas tant qu'il en reste de nouveaux
    var rnd2 = M.alea(42), vus2 = {}, cartes = {}, total = 0, pool = {};
    m.manches.forEach(function (x) {
      var d = M.concret(x, rnd2, vus2);
      if (d.t === 'tri') { x.items.forEach(function (it) { pool[it.mot] = 1; }); d.items.forEach(function (it) { cartes[it.mot] = (cartes[it.mot] || 0) + 1; total++; }); }
    });
    if (total && total <= Object.keys(pool).length) ok(Object.keys(cartes).every(function (k) { return cartes[k] === 1; }), ou0 + ' : une carte revient alors qu’il en reste de nouvelles');
  });
});

/* ───────── ce qui doit être exact ───────── */
(function () {
  var num = M.MISSIONS[7].filter(function (m) { return m.id === 'numeros'; })[0], vrai = [[/SAMU/, '15'], [/police/i, '17'], [/pompiers/i, '18'], [/Europe/, '112']];
  num.manches[0].items.forEach(function (it) { var v = vrai.filter(function (x) { return x[0].test(it.mot); })[0]; ok(v && v[1] === it.bac, 'numéros : « ' + it.mot + ' » doit aller au ' + (v && v[1])); });
  ok(num.manches[0].bacs.map(function (b) { return b.id; }).join() === '15,17,18,112', 'numéros : 15, 17, 18 et 112');
  num.manches[1].items.forEach(function (it) {
    if (/Italie|étranger|Espagne/.test(it.mot)) ok(it.bac === '112' && !it.aussi, 'numéros : à l’étranger, seul le 112 est sûr');
    else if (it.bac !== 'aucun') ok(it.aussi && it.aussi['112'], 'numéros : en France, le 112 est toujours accepté (« ' + it.mot + ' »)');
    if (it.bac === 'aucun') ok(!it.aussi, 'numéros : pas d’appel, pas d’autre réponse');
    if (/fumée|gaz|rivière|accident/i.test(it.mot) && !/Italie/.test(it.mot)) ok(it.bac === '18', 'numéros : « ' + it.mot + ' » → le 18');
    if (/malaise|avalé/.test(it.mot)) ok(it.bac === '15', 'numéros : « ' + it.mot + ' » → le 15');
    if (/vitre|inconnu/.test(it.mot)) ok(it.bac === '17', 'numéros : « ' + it.mot + ' » → le 17');
  });
  ok(M.PICTOS.length === 9, 'les neuf pictogrammes de danger'); M.PICTOS.forEach(function (p) { dessin('clp_' + p.id, 'pictogramme ' + p.id); texte(p.mot, 'mot', 'pictogramme ' + p.id, 45); texte(p.savoir, 'savoir', 'pictogramme ' + p.id); });
  M.OUTILS.forEach(function (o) { dessin(o.img, 'outil ' + o.img); texte(o.nom, 'nom', 'outil ' + o.img, 26); texte(o.savoir, 'savoir', 'outil ' + o.img); ok(/^[a-zà-ÿ]/.test(o.pour) && o.pour.length <= 40, 'outil ' + o.img + ' : usage'); });
  ok(M.TENUE.map(function (t) { return t.id; }).join() === 'pantalon,bottes,veste,casque,gants', 'la tenue dans l’ordre');
  // le triangle du feu : trois côtés, chacun enlevé une fois
  var tri = M.MISSIONS[7].filter(function (m) { return m.id === 'triangle'; })[0], cotes = tri.manches.filter(function (x) { return x.apres; }).map(function (x) { return x.apres; }).sort().join();
  ok(cotes === 'triangle_air,triangle_chaleur,triangle_combustible', 'triangle du feu : les trois côtés sont enlevés tour à tour');
  ok(tri.manches[0].items.filter(function (it) { return it.bac === 'oui'; }).length === 3, 'triangle du feu : trois ingrédients');
  // les consignes de prudence qu'on ne doit jamais contredire
  var tout = JSON.stringify(M.MISSIONS);
  [4, 7, 9].forEach(function (age) { M.MISSIONS[age].forEach(function (m) { m.manches.forEach(function (x) { (x.options || []).forEach(function (o) {
    if (/cache|ascenseur|traverse la fumée|retourne|goûte|joue avec|de l’eau dessus|éteindre tout seul/.test(o.mot || '')) ok(!o.ok, 'prudence : « ' + o.mot + ' » ne peut pas être une bonne réponse');
    if (/adulte/.test(o.mot || '') && /appelle|préviens|montre|voir/.test(o.mot)) ok(o.ok, 'prudence : prévenir un adulte est toujours la bonne réponse (« ' + o.mot + ' »)');
  }); }); }); });
  ok(/18/.test(tout) && /112/.test(tout) && !/\b(911|999)\b/.test(tout), 'seulement des numéros français et européens');
})();

/* ───────── la série la plus difficile : on refait les calculs à partir de ce qui est écrit ───────── */
(function () {
  function nb(s) { return (s.match(/\d+/g) || []).map(Number); }
  function min(h, m) { return h * 60 + m; }
  var R = {
    appel: function (n) { return n[0] - n[1] - n[2]; }, duree: function (n) { return min(n[2], n[3]) - min(n[0], n[1]); }, citerne: function (n) { return n[0] / n[1]; }, etage: function (n) { return n[0] * n[1]; },
    arrivee: function (n) { var t = min(n[0], n[1]) + n[2] + n[3]; return Math.floor(t / 60) + ' h ' + String(t % 60).padStart(2, '0'); }, rythme: function (n) { return n[0] * n[1]; }
  };
  ok(Object.keys(R).sort().join() === Object.keys(M.CALCULS).sort().join(), 'calculs : une vérification pour chaque sorte');
  Object.keys(R).forEach(function (k) { for (var g = 1; g <= 500; g++) {
    var c = M.CALCULS[k](M.alea(g * 31)), v = R[k](nb(c.txt)), juste = String(c.juste).split(' ')[1] === 'h' ? c.juste : +nb(String(c.juste))[0];
    ok(v === juste, 'calcul ' + k + ' : ' + c.txt + ' → ' + v + ', pas ' + c.juste);
    ok(c.faux.every(function (f) { return String(f[0]) !== String(c.juste) && !/-|NaN/.test(f[0]); }) && String(c.faux[0][0]) !== String(c.faux[1][0]), 'calcul ' + k + ' : mauvaises réponses à revoir : ' + JSON.stringify(c));
  } });
  var pays = M.MISSIONS[9].filter(function (m) { return m.id === 'pays'; })[0];
  pays.manches[0].items.forEach(function (it) { var v = /cambrioleur|menace/.test(it.mot) ? '113' : /ballon|piles/.test(it.mot) ? 'aucun' : '112'; ok(it.bac === v, 'Luxembourg : « ' + it.mot + ' » → ' + v); });
  ok(pays.manches[1].items.map(function (i) { return parseInt(i.mot, 10) + i.bac; }).join() === '113lu,15fr,17fr,18fr,112eu', 'numéros par pays');
  M.MESSAGES.forEach(function (x) { ok((x[1] === 'ou') === !/ à (Esch|Diekirch|Wiltz|Ettelbruck)|Mersch/.test(x[0]), 'message : endroit de « ' + x[0] + ' »'); });
})();

/* « Au feu ! » (sortie.js) : chaque étape a sa scène, chaque choix une seule bonne réponse et une explication partout, chaque dessin existe */
(function () {
  var fs = require('fs'), src = fs.readFileSync(require('path').join(__dirname, 'sortie.js'), 'utf8'), g = { window: {} }; require('vm').runInNewContext(src, g); var S = g.window.Sortie;
  var des = { window: {} }; require('vm').runInNewContext(fs.readFileSync(require('path').join(__dirname, 'dessins.js'), 'utf8'), des); var G = des.window.Dessins.G;
  ok(S.HISTOIRES.length === 3, 'trois sorties');
  S.HISTOIRES.forEach(function (h) { ok(!!G[h.ico] && h.regle.length > 30, 'sortie ' + h.id);
    h.etapes.forEach(function (e, i) { var ou = 'sortie ' + h.id + ', étape ' + (i + 1); ok(new RegExp('\\n  ' + e[1] + ': function').test(src), ou + ' : scène ' + e[1]); ok(new RegExp('\\n  ' + e[0] + ': function').test(src), ou + ' : sorte ' + e[0]);
      if (e[0] !== 'choix') return; ok(/[.?!]$/.test(e[2]), ou + ' : consigne'); ok(e[3].filter(function (c) { return c[2]; }).length === 1, ou + ' : une seule bonne réponse');
      e[3].forEach(function (c) { ok(!!G[c[0]], ou + ' : dessin ' + c[0]); ok(c[3].length > 15 && /[.!]$/.test(c[3]), ou + ' : explication de « ' + c[1] + ' »'); }); }); });
  S.CHEZNOUS.forEach(function (c) { ok(!!G[c[0]], 'chez nous : dessin ' + c[0]); });
})();

// le moment « comprendre l'autre » (autre.html)
var autre = require('../joueurs/outils/autre-verifier.js')(__dirname); ok(!autre.length, 'sous le lit : ' + autre.join(' ; '));

console.log(faits + ' contrôles, ' + defauts.length + ' défaut' + (defauts.length > 1 ? 's' : ''));
if (defauts.length) { console.log(defauts.slice(0, 80).map(function (x) { return ' - ' + x; }).join('\n')); process.exit(1); }
