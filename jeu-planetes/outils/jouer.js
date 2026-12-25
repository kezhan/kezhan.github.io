#!/usr/bin/env node
// node jeu-planetes/outils/jouer.js [--age=4] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue les dix missions d'une série à la suite (--age=9 : la troisième), au doigt : toucher un astre, ranger, pousser, viser, tourner la Terre, déplacer la Lune.
// Des erreurs voulues et leur explication, le journal de bord, un rechargement après la mission 3, l'autre âge, la fête, rejouer, le retour.
// (verifier.js, plus ancien, joue à la souris et essaie les navigateurs difficiles.)
'use strict';
var R = require('../../outils-jeux/robot.js');
var sonde = function (J) { return J.eval(function () { return MissionPlanetes.sonde(); }); }, etat = function (J) { return J.eval(function () { return MissionPlanetes.etat(); }); };
var ecran = function (J, pts) { return J.eval(function (l) { return l.map(function (q) { var e = MissionPlanetes.ecran(q.x, q.y); return { x: e.x, y: e.y }; }); }, pts); };
async function toucher(J, q) { q = (await ecran(J, [q]))[0]; await J.point(q.x, q.y); }
async function glisser(J, l, pas) { await J.glisser(await ecran(J, l), pas || 6); }
async function libre(J, ou) { await J.attendre(function () { var e = MissionPlanetes.etat(); return e.suivant || !e.occupe; }, null, ou + ' : la main rendue à l’enfant'); }
// une erreur voulue : l'explication attendue est écrite et dite
async function erreur(J, ou, faire, attendu) {
  await J.marque(); await faire(); J.fautes++; J.verifie(await J.attendre(function (r) { return new RegExp(r).test(document.getElementById('detail').textContent); }, attendu, '', 12000), ou + ' : pas d’explication (« ' + await J.texte('#detail') + ' »)');
  await J.consigne('#detail', ou + ', aide', .8); await J.controle(ou + ' aide'); await libre(J, ou);
}
var norme = function (a) { return ((a % 360) + 540) % 360 - 180; };
// 44 px au moins autour d'un point de la scène
async function prise(J, q, sel, ou) {
  var n = await J.eval(function (a) { var e = MissionPlanetes.ecran(a.x, a.y), p = [e, e], f = function (dx, dy) { var x = document.elementFromPoint(e.x + dx, e.y + dy); return x && x.closest(a.sel); }, o = f(0, 0); return !o ? 'recouvert' : [[-21, 0], [21, 0], [0, -21], [0, 21]].filter(function (d) { return f(d[0], d[1]) !== o; }).length > 1 ? 'moins de 44 px' : ''; }, { x: q.x, y: q.y, sel: sel });
  J.verifie(!n, ou + ' : cible de la scène, ' + n);
}

var FACONS = {
  releve: async function (J, ou) {
    var n = (await sonde(J)).total;
    for (var i = 0; i < n; i++) {
      var s = await sonde(J), o = ou + ', question ' + (i + 1); await J.consigne('#detail', o, .8); await J.controle(o);
      if (i < 2) { await J.marque(); await J.touche('#choix [data-v="' + s.faux[i] + '"]'); J.fautes++; await J.consigne('#detail', o + ', aide', .8); J.verifie((await sonde(J)).etape === i, o + ' : mauvaise réponse acceptée'); }
      await J.marque(); await J.touche('#choix [data-v="' + s.bonne + '"]');
      await J.attendre(function (i) { var e = MissionPlanetes.etat(), x = MissionPlanetes.sonde(); return e.suivant || x && x.etape > i && !e.occupe; }, i, o + ' : la suite');
    }
  },
  trouve: async function (J, ou) {
    var s = await sonde(J), faux = s.astres.filter(function (a) { return a.id !== s.cible; }); for (var a of s.astres) await prise(J, a, '.corps', ou);
    for (var i = 0; i < 2; i++) await erreur(J, ou, function () { return toucher(J, faux[i % faux.length]); }, '^Ça, c’est'); await J.marque(); await toucher(J, s.astres.filter(function (a) { return a.id === s.cible; })[0]);
  },
  range: async function (J, ou) {
    var s = await sonde(J), n = s.objets.length; for (var a of s.objets) await prise(J, a, '.corps', ou);
    for (var i = 0; i < n; i++) {
      s = await sonde(J); var o = s.objets.filter(function (x) { return !x.place; })[0], but = s.places.filter(function (x) { return x.id === o.id; })[0];
      if (!i) for (var k = 0; k < 2; k++) { var autre = s.places.filter(function (x) { return x.id !== o.id; })[k % (n - 1)]; await erreur(J, ou, function () { return glisser(J, [o, autre]); }, '^Presque'); await J.pause(600); J.verifie(!(await sonde(J)).objets.filter(function (x) { return x.id === o.id; })[0].place, ou + ' : mauvaise place acceptée'); }
      if (i === n - 1) await J.marque(); if (i === 1) { await toucher(J, o); await J.pause(200); await toucher(J, but); } else await glisser(J, [o, but]);
      J.verifie(await J.attendre(function (id) { return MissionPlanetes.sonde().objets.some(function (x) { return x.id === id && x.place; }); }, o.id, '', 3000), ou + ' : ' + o.id + ' ne se laisse pas poser à sa place'); await J.pause(500);
    }
  },
  poussee: async function (J, ou) {
    var b = (await sonde(J)).boutons, q = function (n) { return { x: b[n][0], y: b[n][1] }; };
    await erreur(J, ou, function () { return toucher(J, q('petit')); }, 'retombée'); await erreur(J, ou, function () { return toucher(J, q('grand')); }, 'Trop fort'); await J.marque(); await toucher(J, q('moyen'));
  },
  lancer: async function (J, ou) {
    var s = await sonde(J), viser = async function (a, f) { var r = a * Math.PI / 180, bout = function (L) { return { x: s.depart.x + L * Math.cos(r), y: s.depart.y - L * Math.sin(r) }; }; await glisser(J, [bout(90), bout(62 + f * 150)], 5); };
    await erreur(J, ou, function () { return J.touche('#decollage'); }, 'Oups|filé|revenu'); for (var i = 0; i < 3; i++) { await viser(150 + i * 12, .3); await erreur(J, ou, function () { return J.touche('#decollage'); }, i === 2 ? 'coup de pouce' : 'Oups|filé|revenu'); }
    await viser(s.aide.angle, s.aide.force); var v = await sonde(J); J.verifie(Math.abs(norme(v.angle - s.aide.angle)) < 2, ou + ' : la flèche ne suit pas le doigt'); await J.marque(); await J.touche('#decollage');
  },
  jour: async function (J, ou) {
    var tourner = async function (s, delta) { var n = Math.max(4, Math.ceil(Math.abs(delta) / 12)), l = []; for (var k = 0; k <= n; k++) { var a = (200 - delta * k / n) * Math.PI / 180; l.push({ x: s.centre.x + s.rayon * Math.cos(a), y: s.centre.y + s.rayon * Math.sin(a) }); } await glisser(J, l, 1); };
    for (var e = 0, fin = (await sonde(J)).total; e < fin; e++) {
      var s = await sonde(J);
      if (!e) for (var k = 0; k < 3; k++) { s = await sonde(J); var d = norme(s.but + 90 + k * 40 - s.rot); if (k < 2) { J.fautes++; await tourner(s, d); await J.pause(200); J.verifie((await sonde(J)).etape === 0, ou + ' : mauvaise heure acceptée'); } else await erreur(J, ou, function () { return tourner(s, d); }, 'coup de pouce'); }
      s = await sonde(J); await J.marque();
      if (e) { var n = Math.round(norme(s.but - s.rot) / 15), b = await J.eval(function (g) { var r = document.querySelectorAll('#scene .tourne')[g].getBoundingClientRect(); return { x: r.x + r.width / 2, y: r.y + r.height / 2, c: Math.min(r.width, r.height) }; }, n > 0 ? 0 : 1); J.verifie(b.c >= 43.5, ou + ' : bouton pour tourner de ' + Math.round(b.c) + ' px'); for (k = 0; k < Math.abs(n); k++) await J.point(b.x, b.y); } else await tourner(s, norme(s.but - s.rot));
      await J.attendre(function (e) { var x = MissionPlanetes.sonde(); return !x || x.etape > e; }, e, ou + ' : l’étape ' + (e + 1)); if (!e) { await J.pause(200); await J.consigne('#detail', ou + ', étape 2', .8); }
    }
  },
  phases: async function (J, ou) {
    for (var e = 0, fin = (await sonde(J)).total; e < fin; e++) {
      var s = await sonde(J), sur = function (p) { p *= Math.PI / 180; return { x: s.centre.x - s.rayon * Math.cos(p), y: s.centre.y + s.rayon * Math.sin(p) }; }; if (!e) await prise(J, s.lune, '.corps', ou);
      if (!e) for (var k = 0; k < 3; k++) { s = await sonde(J); var va = function () { return glisser(J, [s.lune, sur(s.but + 90 + k * 40)]); }; if (k < 2) { J.fautes++; await va(); await J.pause(200); } else await erreur(J, ou, va, 'coup de pouce'); J.verifie((await sonde(J)).etape === 0, ou + ' : mauvaise place de la Lune acceptée'); }
      s = await sonde(J); await J.marque(); await glisser(J, [s.lune, s.ou]); await J.attendre(function (e) { var x = MissionPlanetes.sonde(); return !x || x.etape > e; }, e, ou + ' : l’étape ' + (e + 1)); if (!e) { await J.pause(200); await J.consigne('#detail', ou + ', étape 2', .8); }
    }
  }
};
async function mission(J, i) {
  await J.attendre(function (i) { var e = MissionPlanetes.etat(); return e.ecran === 'jeu' && e.mission === i && !e.suivant; }, i, 'mission ' + (i + 1)); await J.pause(400);
  var ou = 'm' + (i + 1); await J.consigne('#titre', ou, .8); await J.consigne('#detail', ou, .8); await J.controle(ou); if (!i) await J.reecoute('#redire');
  await FACONS[(await etat(J)).type](J, ou); await J.attendre(function () { return MissionPlanetes.etat().suivant; }, null, ou + ' : la réussite', 40000); J.defis++; await J.consigne('#detail', ou + ', bravo', .8); await J.pause(1600); await J.controle(ou + ' bravo');
}
async function choisir(J, age) { J.age = age; await J.marque(); await J.touche('.age[data-age="' + (age === 4 ? 4 : 7) + '"]'); if (age === 9) await J.touche('#plusDifficile'); await J.attendre(function () { return MissionPlanetes.etat().ecran === 'jeu'; }, null, 'le jeu'); }
async function journal(J) {
  await J.marque(); await J.touche('#carnet'); await J.consigne('#fiche', 'journal', .8); await J.controle('journal'); await J.reecoute('#journalRedire', 'journal'); await J.marque(); await J.touche('#pages button[data-k]'); await J.consigne('#fiche p', 'fiche du journal', .8); await J.controle('journal, fiche');
  await J.reecoute('#journalRedire', 'fiche du journal'); await J.touche('#fermer'); await J.marque(); await J.touche('#redire'); await J.consigne('#detail', 'consigne redite après le journal', .8);
}
async function partie(J, age) {
  if (age === 9) { await J.eval(function () { localStorage.setItem('planetes-progres', '{"fini7":1}'); }); await J.recharger(); }
  await J.controle('accueil'); await choisir(J, age);
  for (var i = 0; i < 10; i++) {
    await mission(J, i);
    if (i === 2) { await J.recharger(); await choisir(J, age); J.verifie((await etat(J)).mission === 3, 'le rechargement ne reprend pas à la mission suivante'); continue; }
    if (i === 4) { await J.touche('#suivant'); await J.touche('#maison'); await choisir(J, age === 4 ? 7 : 4); J.verifie((await etat(J)).mission === 0, 'l’avancement d’un âge passe à l’autre'); await J.pause(400); await J.touche('#maison'); await choisir(J, age); await J.pause(300); await journal(J); await J.touche('#maison'); await choisir(J, age); continue; }
    await J.marque(); await J.touche('#suivant');
  }
  await J.attendre(function () { return MissionPlanetes.etat().ecran === 'fin'; }, null, 'la fête'); await J.consigne('#finTexte', 'fête', .8); await J.pause(800); await J.controle('fête'); J.verifie(await J.voit('#paquet'), 'pas de paquet de cartes à la fin');
  await J.marque(); await J.touche('#rejouer'); await J.attendre(function () { var e = MissionPlanetes.etat(); return e.ecran === 'jeu' && e.mission === 0; }, null, 'rejouer'); await J.touche('#maison'); await J.retour();
}
// toléré : la petite poignée de la flèche (toute la zone autour de la fusée répond au doigt) et le halo du Soleil, qui déborde sans être à toucher (prise() mesure le reste)
R.lancer({ jeu: 'jeu-planetes', vitesse: 3, tolere: /Flèche de visée|en hauteur : g « Un astre à ranger/, pret: function () { return !!window.MissionPlanetes; }, partie: partie });
