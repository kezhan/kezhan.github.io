#!/usr/bin/env node
// node jeu-3d-volcan/outils/jouer.js [--age=4] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue les neuf missions des deux âges au doigt, pas à pas : une erreur à chaque question, l'aide, un rechargement au milieu de la mission 4,
// l'autre âge après la mission 6, la fin et le retour. L'endroit à toucher dans la scène est cherché point par point, avec le toucher du jeu.
'use strict';
var fs = require('fs'), path = require('path'), R = require('../../outils-jeux/robot.js');
var D = import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, '..', 'donnees.js')).toString('base64'));
var plat = function (t) { return (t || '').replace(/[\s\u00a0\u202f]+/g, ' ').trim(); };

// un point libre de l'écran où le doigt touche un des noms (inverse : autre chose, bien à l'écart). Un lancer de rayon sur l'île coûte cher :
// on sonde de loin en loin (la sonde est gardée tant que la caméra ne bouge pas), puis de près autour du bon endroit.
function cherche(J, noms, inverse) {
  return J.eval(function (a) {
    var M = __jeu.M, toile = document.getElementById('toile'), W = innerWidth, H = innerHeight, c = M.cam(), libre = function (x, y) { return x > 5 && y > 5 && x < W - 5 && y < H - 5 && document.elementFromPoint(x, y) === toile; };
    var ok = function (l) { return l.some(function (n) { return a.noms.indexOf(n) >= 0; }); }, cle = [c.x, c.y, c.z].map(function (v) { return v.toFixed(2); }) + '|' + M.voulu + '|' + JSON.stringify([M.E.niveau, M.E.flux, M.E.sauves, M.E.plonges]) + '|' + document.getElementById('jeu').innerText.length;
    var m = window.__sonde && __sonde.cle === cle ? __sonde : (window.__sonde = { cle: cle, l: [], pas: 0 }); if (!m.pas) M.sous(0, 0);
    function sonder(pas, dx) { for (var y = 12 + dx; y < H - 6; y += pas) for (var x = 12 + dx; x < W - 6; x += pas) if (libre(x, y)) m.l.push([x, y, M.sousPoint(x, y).noms]); m.pas = pas; }
    if (!m.pas) sonder(48, 0); if (!a.inverse && m.pas === 48 && !m.l.some(function (q) { return ok(q[2]); })) sonder(47, 24);
    var justes = m.l.filter(function (q) { return ok(q[2]); });
    if (a.inverse) {
      var f = m.l.filter(function (q) { return q[2].length && !ok(q[2]) && !justes.some(function (j) { return Math.hypot(j[0] - q[0], j[1] - q[1]) < 60; }); });
      for (var i = 0; i < f.length; i++) { var q = f[(i * 7 + 3) % f.length]; if (!ok(M.sous(q[0], q[1]).noms)) return { x: q[0], y: q[1], nom: q[2][0] }; } return null;
    }
    var v = null;
    if (justes.length) { var s = -1; justes.forEach(function (q) { var n = justes.filter(function (r) { return Math.hypot(r[0] - q[0], r[1] - q[1]) < 75; }).length; if (n > s) { s = n; v = q; } }); }
    else for (var k = 0; k < m.l.length && !v; k++) if (ok(M.sous(m.l[k][0], m.l[k][1]).noms)) { v = m.l[k]; }
    if (!v) return null;
    var pts = []; for (var y = -44; y <= 44; y += 11) for (var x = -44; x <= 44; x += 11) if (pts.length < 40 && libre(v[0] + x, v[1] + y) && ok(M.sous(v[0] + x, v[1] + y).noms)) pts.push([v[0] + x, v[1] + y]);
    return { x: v[0], y: v[1], nom: v[2][0], aire: pts.length * 121 };
  }, { noms: noms, inverse: !!inverse });
}
async function posee(J) { var vue = function () { return J.eval(function () { var c = __jeu.M.cam(); return [c.x, c.y, c.z].map(function (v) { return v.toFixed(2); }).join(); }); }, a = await vue(); for (var i = 0; i < 30; i++) { await J.pause(350); var b = await vue(); if (a === b) return; a = b; } }
async function toucher(J, noms, ou) {
  for (var i = 0, c = null; i < 12 && !c; i++) { await posee(J); c = await cherche(J, noms); if (!c) await J.pause(400); }
  if (!c) { await J.image('introuvable', true); throw new Error(ou + ' : ' + noms[0] + ' introuvable à l’écran'); }
  J.verifie(c.aire >= 44 * 44, ou + ' : ' + noms[0] + ' offre moins de 44 px au doigt'); await J.point(c.x, c.y);
}
async function erreur(J, attendu, ou, point) {
  for (var k = 0; k < 4; k++) {        // ce qui bouge encore (une roche qui plonge) a pu passer sous le doigt : on vise de nouveau
    if (point) { var f = await point(); if (!J.verifie(f, ou + ' : rien d’autre à toucher')) return; await J.point(f.x, f.y); }
    if (await J.attendre(function () { return !document.getElementById('aide').hidden; }, null, '', 1500)) break; await J.eval(function () { window.__sonde = null; });
  }
  var t = await J.consigne('#aide', ou + ', aide'); J.fautes++; if (attendu) J.verifie(attendu.some(function (a) { return a && plat(t).indexOf(plat(a)) === 0; }), ou + ' : l’aide n’explique pas l’erreur « ' + t + ' »');
}
async function maintenir(J) {
  var b = await J.eval(function () { var r = document.querySelector('.outil').getBoundingClientRect(); return { x: r.x + r.width / 2, y: r.y + r.height / 2 }; });
  await J.doigt('touchStart', b.x, b.y); await J.attendre(function () { return !document.querySelector('.outil'); }, null, 'la jauge pleine'); await J.doigt('touchEnd');
}
var GESTES = {
  async tourner(J) { var w = J.taille[0], h = J.taille[1]; for (var k = 0; k < 6 && await J.eval(function () { return __jeu.M.tour < 1.2; }); k++) await J.glisser([{ x: w * .25, y: h * .55 }, { x: w * .75, y: h * .55 }], 12); },
  async couper(J) { await J.touche('.outil'); },
  async pomper(J) { for (var k = 0; k < 20 && await J.voit('.outil'); k++) { await J.touche('.outil', true); await J.pause(140); } },
  pression: maintenir, seisme: maintenir,
  async deuxLaves(J, p, ou) { for (var k = 1; k < 3; k++) { await J.marque(); await J.touche('#outils .outil:nth-child(' + k + ')'); await J.consigne('#texte', ou + ' lave ' + k); await J.controle(ou + ' lave ' + k); await J.attendre(function (k) { var b = document.querySelector('#outils .outil:nth-child(' + k + ')'); return b && b.classList.contains('vu') && !b.disabled; }, k, 'le bouton ' + k + ' après l’éruption'); } },
  async plaques(J, p, ou) { for (var k = 1; k < 4; k++) { await J.marque(); await J.touche('#outils .outil:nth-child(' + k + ')'); await J.pause(2500); await J.consigne('#texte', ou + ' plaques ' + k); await J.controle(ou + ' plaques ' + k); } },
  async animaux(J, p, ou) {
    if (await cherche(J, ['bateau'])) await erreur(J, null, ou, function () { return cherche(J, ['bateau']); }); var noms = ['tortue', 'crabe', 'oiseau', 'chevre', 'lezard'], w = J.taille[0], h = J.taille[1];
    for (var i = 0; i < 40; i++) {
      var reste = await J.eval(function (l) { return l.filter(function (n) { return __jeu.M.E.sauves.indexOf(n) < 0; }); }, noms), c = null; if (!reste.length) return;
      for (var k = 0; k < reste.length && !c; k++) c = await cherche(J, [reste[k]]);
      if (c) { await J.point(c.x, c.y); await J.attendre(function (n) { return __jeu.M.E.sauves.length > n; }, 5 - reste.length, '', 6000); await J.pause(1500); }
      else { await J.glisser([{ x: w * .3, y: h * .5 }, { x: w * .3 + Math.min(180, w * .4), y: h * .5 }]); await J.pause(300); }
    }
    throw new Error('les cinq animaux ne se trouvent pas');
  },
  async grandir(J, p, ou) {
    await erreur(J, null, ou, function () { return cherche(J, ['mer']); });
    for (var k = 0; k < 3; k++) { await toucher(J, ['volcan', 'cratere', 'lave', 'cone'], ou); await J.attendre(function (k) { return document.querySelectorAll('#points i.fait').length > k || document.getElementById('points').hidden; }, k, 'la coulée ' + (k + 1)); await J.pause(400); }
  },
  async flotter(J, p, ou) { var l = ['basalte', 'obsidienne', 'ponce']; for (var k = 0; k < 3; k++) { await toucher(J, [l[k]], ou); await J.attendre(function (k) { return document.querySelectorAll('#points i.fait').length > k || document.getElementById('points').hidden; }, k, 'la roche ' + l[k]); await J.pause(300); } },
  async ouvrirTerre(J, p, ou) { await posee(J); var c = await cherche(J, ['mer'], true); await J.point(c ? c.x : J.taille[0] / 2, c ? c.y : J.taille[1] / 2); }
};
async function choix(J, p, ou) {
  var b = function (o) { return J.eval(function (l) { var x = [].filter.call(document.querySelectorAll('#choix .rep'), function (b) { return b.textContent.trim() === l; })[0]; if (!x) return false; x.id = 'laReponse'; return true; }, o.l); };
  var bon = p.options.filter(function (o) { return o.ok; })[0], faux = p.options.filter(function (o) { return !o.ok; })[0];
  J.verifie(await b(faux), ou + ' : réponse absente « ' + faux.l + ' »'); await J.touche('#laReponse'); await J.eval(function () { document.getElementById('laReponse').id = ''; });
  await erreur(J, [faux.aide], ou); await J.controle(ou + ' aide'); await J.marque(); J.verifie(await b(bon), ou + ' : bonne réponse absente'); await J.touche('#laReponse');
}
async function pas(J, d, age, i, n) {
  var p = d.MISSIONS[age][i].pas[n], ou = 'm' + (i + 1) + ' pas ' + (n + 1);
  await J.attendre(function (a) { var e = __jeu.etat; return e.ecran === 'jeu' && e.i === a[0] && e.pas === a[1] && document.getElementById('texte').textContent && !document.getElementById('voile').classList.contains('vu'); }, [i, n], ou);
  var t = await J.consigne('#texte', ou); J.verifie(plat(t).indexOf(plat(p.txt)) === 0, ou + ' : une autre consigne est affichée « ' + t + ' »');
  if (!n && !i) await J.reecoute('#redire'); await J.marque(); if (p.t !== 'dis') await J.controle(ou);
  if (p.t === 'touche') { await erreur(J, Object.values(p.aides || {}).concat(p.aide), ou, function () { return cherche(J, p.bon, true); }); await J.marque(); await toucher(J, p.bon, ou); }
  else if (p.t === 'choix') await choix(J, p, ou);
  else if (p.t === 'ordre') {
    await posee(J); await erreur(J, [p.aide], ou, function () { return cherche(J, [p.suite[p.suite.length - 1]]); }); await J.marque();
    for (var k = 0; k < p.suite.length; k++) { await toucher(J, [p.suite[k]], ou); await J.attendre(function (k) { return document.querySelectorAll('#points i.fait').length > k || document.getElementById('points').hidden; }, k, 'la couche ' + p.suite[k]); }
  } else if (p.t === 'action') { await GESTES[p.a](J, p, ou); if (p.oui) { await J.attendre(function (t) { return document.getElementById('texte').textContent === t || __jeu.etat.ecran !== 'jeu'; }, p.oui, ou + ' : la réussite'); } }
  // « Continuer » jusqu'au pas suivant (à 4 ans, le jeu continue aussi tout seul)
  for (var g = 0; g < 200; g++) { if (await J.eval(function (a) { var e = __jeu.etat; return e.ecran === 'fin' || e.i !== a[0] || e.pas > a[1]; }, [i, n])) return; if (await J.voit('#suite')) await J.touche('#suite', true); await J.pause(200); }
  await J.image('bloque', true); throw new Error(ou + ' : bloqué après la réussite');
}
async function partie(J, age) {
  var d = await D, L = d.MISSIONS[age]; await J.controle('accueil'); J.age = age; await J.touche('.age[data-age="' + age + '"]'); await J.attendre(function () { return __jeu.etat.ecran === 'plan'; }, null, 'le plan'); await J.controle('plan');
  if (age === 4) { await J.pause(200); J.verifie(/mission entourée/.test(await J.dit()), 'le plan n’est pas annoncé'); await J.reecoute('#redire', 'plan'); }
  J.verifie(await J.eval(function () { return document.querySelectorAll('.carte:not([disabled])').length; }) === 1, 'au début, seule la première mission doit être ouverte'); await J.marque(); await J.touche('.carte.suivante');
  for (var i = 0; i < L.length; i++) {
    for (var n = 0; n < L[i].pas.length; n++) {
      await pas(J, d, age, i, n);
      if (i === 3 && !n && !J.recharge) { J.recharge = true; await J.recharger(); await J.touche('#son'); await J.touche('#son'); await J.touche('#redire'); n = -1; }   // la page rechargée reprend au début de la même mission (la voix attend un toucher)
    }
    await J.attendre(function () { return __jeu.etat.ecran === 'fin' && !document.getElementById('voile').classList.contains('vu'); }, null, 'fin de la mission ' + (i + 1)); await J.consigne('#finTitre', 'fin de mission'); await J.controle('fin m' + (i + 1)); J.defis++;
    J.verifie(await J.voit('#paquet') === (i % 3 === 2), 'mission ' + (i + 1) + ' : paquet de cartes ' + (i % 3 === 2 ? 'absent' : 'donné trop tôt'));
    if (i === 5) {
      await J.touche('#finPlan'); await J.attendre(function () { return __jeu.etat.ecran === 'plan' && !document.getElementById('voile').classList.contains('vu'); }, null, 'le plan'); await J.touche('#changerAge'); J.age = 11 - age; await J.marque(); await J.touche('.age[data-age="' + J.age + '"]');
      J.verifie(await J.eval(function () { return document.querySelectorAll('.carte:not([disabled])').length; }) === 1, 'l’autre âge doit repartir de la mission 1'); await J.touche('.carte.suivante'); await J.attendre(function () { return __jeu.etat.ecran === 'jeu' && document.getElementById('texte').textContent; }, null, 'mission 1 de l’autre âge'); await J.consigne('#texte', 'autre âge');
      await J.touche('#versPlan'); await J.attendre(function () { return __jeu.etat.ecran === 'plan' && !document.getElementById('voile').classList.contains('vu'); }, null, 'le plan'); await J.touche('#changerAge'); J.age = age; await J.touche('.age[data-age="' + age + '"]'); await J.controle('plan au milieu');
      J.verifie(await J.eval(function () { return document.querySelector('.carte.suivante').dataset.i; }) === '6', 'au retour, la mission 7 doit être la suivante'); await J.marque(); await J.touche('.carte.suivante');
    } else if (i < L.length - 1) { await J.marque(); await J.touche('#finSuite'); }
  }
  J.verifie(/tout réussi/.test(await J.texte('#finTitre')) && !await J.voit('#finSuite'), 'pas de grande fin'); await J.touche('#finPlan'); await J.attendre(function () { return __jeu.etat.ecran === 'plan'; }, null, 'le plan'); await J.controle('plan fini'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-volcan', en3d: true, vitesse: 5, pret: function () { return window.__jeu; }, partie: partie });
