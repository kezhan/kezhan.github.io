#!/usr/bin/env node
// node jeu-3d-dinos/outils/jouer.js [--age=4] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue les huit missions des deux âges au doigt : les os glissés du plateau à leur place, les animaux touchés, les questions, la frise, la fouille au pinceau.
// Une erreur voulue partout, un rechargement dans la mission 3, l'autre âge après la mission 5, les deux fins de salle et le retour.
// (jouer.mjs, plus ancien, regarde aussi les performances et les pannes.)
'use strict';
var R = require('../../outils-jeux/robot.js'), fs = require('fs'), path = require('path'), D;
var plat = function (t) { return String(t).replace(/[\s\u00a0\u202f]/g, ''); };
var ecrit = function (J, sel, t, quoi) { return J.attendre(function (a) { var e = document.querySelector(a[0]); return e && !e.closest('[hidden]') && !e.hidden && e.textContent.replace(/[\s\u00a0\u202f]/g, '') === a[1]; }, [sel, plat(t)], quoi); };
var calme = function (J) { return J.attendre(function () { return !document.getElementById('voile').classList.contains('vu'); }, null, 'la fin du fondu'); };
var suite = async function (J) { await J.attendre(function () { return !document.getElementById('suite').hidden; }, null, 'le gros bouton jaune'); await J.marque(); await J.touche('#suite'); };
var pieces = function (J) { return J.eval(function () { return __jeu.pieces ? __jeu.pieces() : []; }); };

async function monte(J, e, ou) {
  await J.attendre(function () { return __jeu.pieces && __jeu.pieces().length > 0; }, null, ou + ' : les os'); await calme(J); await J.consigne('#texte', ou); await J.controle(ou);
  var l = await pieces(J), n = l.length, W = J.taille[0], H = J.taille[1]; J.verifie(n === D.groupes(e.a, J.age).length, ou + ' : il manque des os');
  l.forEach(function (q) { J.verifie(q.de.x > 8 && q.de.x < W - 8 && q.de.y > 50 && q.de.y < H - 5, ou + ' : hors de l’écran, ' + q.nom); J.verifie(q.vers.x > 0 && q.vers.x < W && q.vers.y > 40 && q.vers.y < H, ou + ' : place hors de l’écran, ' + q.nom); });
  // deux fois au mauvais endroit : l'os revient et une aide le dit
  for (var k = 0; k < 2; k++) {
    var q = (await pieces(J))[0]; await J.marque(); await J.glisser([q.de, { x: q.vers.x > W / 2 ? 14 : W - 14, y: H * .3 }]); await J.attendre(function () { return !document.getElementById('aide').hidden; }, null, ou + ' : l’aide'); await J.consigne('#aide', ou + ', aide'); J.fautes++;
    J.verifie((await pieces(J)).length === n, ou + ' : os accepté n’importe où'); await J.pause(700);
  }
  await J.controle(ou + ' aide');
  for (var i = 0; i < n * 3; i++) { l = await pieces(J); if (!l.length) break; q = l[0]; await J.glisser([q.de, q.vers]); await J.attendre(function (n) { return __jeu.pieces().length < n; }, l.length, '', 1500); }
  await J.attendre(function () { return !document.getElementById('suite').hidden; }, null, ou + ' : le squelette debout'); await J.consigne('#texte', ou + ', debout'); await J.controle(ou + ' debout');
  await J.glisser([{ x: W * .4, y: H * .5 }, { x: W * .6, y: H * .5 }]); await J.pause(1500); await suite(J);
  await J.attendre(function () { return !document.getElementById('fiche').hidden; }, null, ou + ' : la fiche'); await J.consigne('#ficheFaits', ou + ', fiche', .3); await J.controle(ou + ' fiche');
  if (J.age === 4) await J.reecoute('#redire', 'la fiche'); await suite(J);
}
async function toucher(J, e, ou) {
  for (var i = 0; i < e.manches.length; i++) {
    var M = e.manches[i], o = ou + ' manche ' + (i + 1); await ecrit(J, '#texte', M.q, o); await calme(J); await J.consigne('#texte', o); await J.pause(300); await J.controle(o);
    var l = await J.eval(function () { return __jeu.cibles(); }); J.verifie(l.filter(function (c) { return c.bon; }).length === 1, o + ' : une seule bonne réponse'); l.forEach(function (c) { J.verifie(c.x > 10 && c.x < J.taille[0] - 10 && c.y > 50 && c.y < J.taille[1] - 5, o + ' : hors de l’écran, ' + c.id); });
    for (var k = 0; k < 2; k++) { var f = l.filter(function (c) { return !c.bon; }); f = f[k % f.length]; await J.marque(); await J.point(f.x, f.y); await J.attendre(function () { return !document.getElementById('aide').hidden; }, null, o + ' : l’aide'); await J.consigne('#aide', o + ', aide'); J.fautes++; await J.pause(700); }
    await J.controle(o + ' aide'); f = l.filter(function (c) { return c.bon; })[0]; await J.marque(); await J.point(f.x, f.y); await ecrit(J, '#texte', M.bravo, o + ' : la réussite');
    if (J.age === 4) J.verifie((await J.dit()).length > 5, o + ' : réussite muette');
  }
}
async function reponses(J, options, bravo, o) {
  for (var i = 0; i < options.length; i++) if (!options[i].ok) { await J.marque(); await J.touche('#choix .option:nth-child(' + (i + 1) + ')'); await J.consigne('#aide', o + ', aide'); J.fautes++; }
  await J.controle(o + ' aide'); await J.marque(); await J.touche('#choix .option:nth-child(' + (options.findIndex(function (x) { return x.ok; }) + 1) + ')'); await ecrit(J, '#texte', bravo, o + ' : la réussite'); await J.consigne('#texte', o + ', réussite');
}
async function choix(J, e, ou) {
  for (var i = 0; i < e.manches.length; i++) {
    var M = e.manches[i], o = ou + ' question ' + (i + 1); await ecrit(J, '#texte', M.q, o); await calme(J); await J.consigne('#texte', o); await J.pause(300); await J.controle(o);
    if (J.age === 4) { var d = await J.dit(); M.options.forEach(function (x) { J.verifie(d.indexOf(x.t) >= 0, o + ' : la réponse « ' + x.t + ' » n’est pas lue'); }); } await reponses(J, M.options, M.bravo, o);
  }
  await suite(J);
}
async function frise(J, e, ou) {
  for (var i = 0; i < e.animaux.length; i++) {
    var d = D.ANIMAUX[e.animaux[i]], o = ou + ' ' + e.animaux[i]; await ecrit(J, '#texte', 'Quand vivait ' + d.le + ' ? Pose-le sur la frise du temps.', o); await calme(J); await J.pause(300); await J.controle(o);
    for (var p of D.PERIODES) if (p.cle !== d.periode) { await J.touche('.periode[data-p="' + p.cle + '"]'); var a = await J.consigne('#aide', o + ', aide'); J.verifie(/gauche/.test(a) === (D.PERIODES.indexOf(p) > D.PERIODES.findIndex(function (q) { return q.cle === d.periode; })), o + ' : aide du mauvais côté'); J.fautes++; }
    await J.controle(o + ' aide'); await J.touche('.periode[data-p="' + d.periode + '"]'); await ecrit(J, '#texte', 'Oui ! ' + d.quand, o + ' : la réussite');
  }
  await J.attendre(function () { return !document.getElementById('suite').hidden; }, null, ou + ' : la frise complète'); await J.controle(ou + ' complète'); await suite(J);
}
async function fouille(J, e, ou) {
  await J.attendre(function () { return !!__jeu.fouille; }, null, ou + ' : la fouille'); await calme(J); await J.consigne('#texte', ou); await J.controle(ou);
  await J.attendre(function () { return !document.getElementById('aide').hidden; }, null, ou + ' : l’aide quand on ne fait rien'); await J.controle(ou + ' aide');
  var z = await J.eval(function () { return __jeu.fouille(); }), W = J.taille[0], H = J.taille[1]; J.verifie(z.x1 > 0 && z.x0 < W && z.y0 > 0 && z.y1 < H + 4, ou + ' : le sable sort de l’écran');
  for (var tour = 0; tour < 3; tour++) for (var k = 0; k <= 12; k++) {
    if (await J.eval(function () { return !__jeu.fouille || __jeu.fouille().reste <= .2; })) break;
    var y = Math.min(H - 4, z.y0 + (z.y1 - z.y0) * (k + tour / 3) / 12); await J.glisser([{ x: Math.max(4, z.x0 - 10), y: y }, { x: Math.min(W - 4, z.x1 + 10), y: y }], 14);
  }
  await ecrit(J, '#texte', e.q, ou + ' : la question après la fouille'); await J.pause(300); await J.controle(ou + ' question'); J.verifie(e.options.filter(function (i) { return i === e.a; }).length === 1, ou + ' : une seule bonne réponse');
  await reponses(J, e.options.map(function (i) { return { ok: i === e.a }; }), e.bravo, ou); await suite(J);
}
var SORTES = { monte: monte, touche: toucher, choix: choix, frise: frise, fouille: fouille };

async function choisir(J, age) { J.age = age; await J.marque(); await J.touche('.age[data-age="' + age + '"]'); await J.attendre(function () { return document.body.dataset.ecran === 'plan'; }, null, 'le plan'); if (age === 4) J.verifie((await J.dit()).length > 10, 'le plan n’est pas annoncé'); }
async function mission(J, i) { await J.marque(); await J.touche('.mission[aria-label^="Mission ' + (i + 1) + '"]'); await J.attendre(function (i) { return __jeu.etat.mission === i && document.body.dataset.ecran === 'jeu'; }, i, 'mission ' + (i + 1)); }
async function partie(J, age) {
  D = D || await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, '../donnees.js')).toString('base64'));
  await J.controle('accueil'); await choisir(J, age); await J.controle('plan'); J.verifie(await J.eval(function () { return document.querySelectorAll('.mission:not(:disabled)').length; }) === 1, 'au début, seule la première mission doit être ouverte');
  var N = D.MISSIONS[age].length;
  for (var m = 0; m < N; m++) {
    var E = D.MISSIONS[age][m].etapes; await mission(J, m);
    if (m === 2) { await J.attendre(function () { return !document.getElementById('consigne').hidden; }, null, 'la mission 3'); await J.recharger(); await J.controle('accueil après rechargement'); await choisir(J, age); await mission(J, m); }
    for (var k = 0; k < E.length; k++) { var ou = 'm' + (m + 1) + (E.length > 1 ? ' étape ' + (k + 1) : ''); await J.attendre(function (t) { return __jeu.etat.etape === t; }, E[k].t, ou); if (!m && !k) { await J.attendre(function () { return !document.getElementById('consigne').hidden; }, null, ou); await J.pause(300); await J.reecoute('#redire'); } await SORTES[E[k].t](J, E[k], ou); }
    J.defis++;
    if (m % 4 === 3) { await J.attendre(function () { return document.body.dataset.ecran === 'fin'; }, null, 'la fin de la salle'); await J.consigne('#finTxt', 'fin de la salle'); await J.controle('fin salle ' + (m + 1) / 4); J.verifie(await J.voit('#paquet'), 'pas de paquet de cartes'); if (age === 4) await J.reecoute('#redire', 'fin de salle'); await J.touche('#finSuite'); }
    await J.attendre(function () { return document.body.dataset.ecran === 'plan'; }, null, 'le plan après la mission ' + (m + 1)); await calme(J);
    if (m === 4) { await J.touche('#changerAge'); await choisir(J, 11 - age); J.verifie(await J.eval(function () { return document.querySelectorAll('.mission:not(:disabled)').length; }) === 1, 'l’autre âge doit partir de la mission 1'); await mission(J, 0); await J.pause(1200); await J.touche('#versPlan'); await J.touche('#changerAge'); await choisir(J, age); }
  }
  J.verifie(await J.eval(function () { return document.querySelectorAll('.mission.faite').length; }) === N, 'des missions réussies ne sont pas gardées'); await J.controle('plan fini'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-dinos', en3d: true, vitesse: 5, pret: function () { return window.__jeu && __jeu.pret && /accueil|plan/.test(document.body.dataset.ecran); }, partie: partie });
