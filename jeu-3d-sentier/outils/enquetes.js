#!/usr/bin/env node
// node jeu-3d-sentier/outils/enquetes.js [--taille=390x844] [--de=1] [--a=10] [--niveau=3] …   (options et principe : outils-jeux/robot.js)
// Joue « Les enquêtes de la forêt » au doigt : à chaque question une erreur, l'aide, puis la bonne réponse lue dans le tirage (../verifier.js, lui, recalcule ces réponses depuis la scène).
// Les gestes de la scène sont de vrais gestes : tourner, reculer, glisser la poutre, toucher les sentiers, les écailles, la carte. Ensuite un rechargement, les étoiles et le retour.
'use strict';
if (!process.argv.some(function (a) { return /^--age/.test(a); })) process.argv.push('--age=9');
var R = require('../../outils-jeux/robot.js'), C = require('../../outils-jeux/tous.js'), DE = +C.option('de') || 1, A = +C.option('a') || 10, NIV = +C.option('niveau');
async function aide(J, ou) { await J.consigne('#eqAide', ou + ', aide'); J.fautes++; J.verifie(await J.eval(function () { return document.getElementById('eqAide').className === 'aide'; }), ou + ' : l’erreur n’amène pas d’aide'); await J.controle(ou + ' aide'); }
async function tape(J, x) { for (var c of String(x).replace('.', ',')) await J.touche('.pave [data-c="' + c + '"]'); await J.touche('.pave [data-c="ok"]'); }
/** Un point de la scène touché pour de vrai : il doit être à découvert. */
async function scene(J, p, quoi) { J.verifie(await J.eval(function (p) { var e = document.elementFromPoint(p.x, p.y); return !!e && (e.id === 'toile' || !!e.closest('#papier')); }, p), quoi + ' : caché ou hors de la scène'); await J.point(p.x, p.y); await J.pause(150); }
async function gestes(J, q, ou) {
  var s = q.scene;
  if (s.lieu === 'clairiere') {
    var r = s.reperes.find(function (x) { return x.id === q.d.id; }), av = await J.eval(function () { return Foret.F.T.cap; }), l = await J.eval(function () { return Foret.F.libre(); }); await J.glisser([{ x: l.x + l.w * .8, y: l.y + 60 }, { x: l.x + l.w * .3, y: l.y + 60 }]); J.verifie(await J.eval(function () { return Foret.F.T.cap; }) > av + 15, ou + ' : glisser ne tourne pas');
    for (var k = 0; k < 30; k++) { var d = await J.eval(function (c) { return ((c - Foret.F.T.cap) % 360 + 540) % 360 - 180; }, r.cap); if (Math.abs(d) < 8) break; await J.touche('#eqOutils button:nth-child(' + (d > 0 ? 2 : 1) + ')'); } J.verifie(Math.abs(d) < 8, ou + ' : impossible de viser le repère'); await J.controle(ou + ' visé');
  }
  if (s.traces && q.d.k === 'compte') { var p = await J.eval(function () { var k = Foret.F.T.marques, l = Foret.F.libre(); for (var m of k) { var e = Foret.F.versEcran(m.position); if (e.x > l.x + 20 && e.x < l.x + l.w - 20) return e; } return null; }); if (J.verifie(p, ou + ' : aucune empreinte à l’écran')) { await scene(J, p, ou + ' empreinte'); J.verifie(await J.eval(function () { return Foret.F.T.marques.filter(function (k) { return k.userData.on; }).length; }) === 1, ou + ' : l’empreinte touchée ne se marque pas'); } if (await J.voit('#eqOutils button')) await J.touche('#eqOutils button:last-child'); }
  if (s.lieu === 'colline') { await J.touche('#eqOutils button:last-child'); await J.controle(ou + ' de côté'); await J.touche('#eqOutils button:first-child'); }
  if (s.vue === 'deroule') { for (k = 0; k < 4; k++) await J.touche('#eqOutils button'); await J.controle(ou + ' baguettes'); }
  if (s.vue === 'oeil' && q.t === 'choix') for (k = 0; k < 3; k++) await J.touche('#eqOutils button:last-child');
  if (s.lieu === 'pin' && s.famille && !s.numeros) { for (k = 0; k < s.famille; k++) { var e = await J.eval(function (k) { var F = Foret.F; return F.versEcran(F.T.pts[k]); }, k); await scene(J, e, ou + ' écaille'); } var on = await J.eval(function () { return Foret.F.T.mis.size; }); J.verifie(on === s.famille, ou + ' : ' + on + ' spirales allumées sur ' + s.famille); await J.controle(ou + ' spirales'); }
  if (s.lieu === 'souche' && q.d.k === 'mince') { var a = await J.eval(function (i) { var r = document.querySelectorAll('#papier .an')[i].getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, s.A.length - 1); await scene(J, a, ou + ' anneau'); J.verifie(await J.voit('#papier .an.mis'), ou + ' : l’anneau touché ne se marque pas'); }
}
async function question(J, ou) {
  var q = await J.eval(function () { var q = Foret.E.q; return { n: Foret.E.n, N: Foret.E.tours.length, t: q.t, bon: q.bon, d: q.d, scene: q.scene }; }); ou += ' tour ' + (q.n + 1); await J.consigne('#eqDit', ou); await J.pause(700); await J.controle(ou); if (!q.n) await J.reecoute('#redire'); await gestes(J, q, ou);
  if (q.t === 'calcul') { await tape(J, q.bon === 7 ? 8 : 7); await aide(J, ou); await tape(J, q.bon); }
  else if (q.t === 'choix') { await J.touche('#eqRep button:not([data-bon])'); await aide(J, ou); await J.touche('#eqRep [data-bon]'); }
  else if (q.t === 'tous') { await J.touche('.verifie'); await aide(J, ou); var b = q.scene.brins; for (var i = 0; i < b[0]; i++) for (var k = 0; k < b[1]; k++) { await J.touche('.brin:nth-of-type(' + (i + 1) + ')'); await J.touche('.brin:nth-of-type(' + (b[0] + k + 1) + ')'); } await J.controle(ou + ' trouvés'); J.verifie(await J.eval(function () { return Foret.E.trouves.length; }) === b[0] * b[1], ou + ' : des promenades ne sont pas notées'); await J.touche('.verifie'); }
  else if (q.t === 'place') { var p = function (c) { return J.eval(function (c) { return Foret.F.T.surEcran(c); }, c); }; await scene(J, await p([q.bon[0] ? 0 : 1, q.bon[1] ? 0 : 1]), ou + ' croisement'); await aide(J, ou); await scene(J, await p(q.bon), ou + ' croisement'); }
  else if (q.t === 'recule') { await J.touche('#eqOutils button:first-child'); await J.touche('.verifie'); await aide(J, ou); for (i = 0; i < 40; i++) { var d = await J.eval(function () { return Foret.F.T.d; }); if (d === q.bon) break; await J.touche('#eqOutils button:nth-child(' + (d < q.bon ? 2 : 1) + ')'); } await J.controle(ou + ' trouvé'); await J.touche('.verifie'); }
  else { await J.touche('.verifie'); await aide(J, ou); var m = await J.eval(function () { var r = document.querySelector('#papier .poutre').getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }); await J.glisser([m, { x: m.x - 60, y: m.y }]); J.verifie(await J.eval(function () { return Foret.F.T.o; }) > 0, ou + ' : la poutre ne glisse pas'); for (i = 0; i < 30; i++) { var o = await J.eval(function () { return Foret.F.T.o; }); if (o === q.bon) break; await J.touche('#eqOutils button:nth-child(' + (o < q.bon ? 1 : 2) + ')'); } await J.controle(ou + ' collé'); await J.touche('.verifie'); }
  await J.attendre(function () { return !document.getElementById('eqSuite').hidden; }, null, ou + ' : la réussite'); await J.consigne('#eqAide', ou + ', réussite'); await J.controle(ou + ' réussite'); await J.touche('#eqSuite'); return q;
}
async function partie(J) {
  var muet = function () { return J.eval(function () { window.__dessine = false; }); }; await J.controle('accueil'); await J.touche('#versForet'); await J.attendre(function () { return window.Foret && window.__tous; }, null, 'la page des enquêtes'); await muet(); await J.pause(400); await J.controle('enquêtes'); J.verifie(await J.eval(function () { return document.querySelectorAll('.enquete').length; }) === 10, 'les dix enquêtes sont là');
  for (var m = DE - 1; m < A; m++) {
    await J.touche('.enquete[data-i="' + m + '"]'); var ou = 'e' + (m + 1), but = NIV || m % 4 + 1; await J.attendre(function (m) { return Foret.E.i === m && Foret.E.attend === 'question'; }, m, ou); await J.consigne('#eqDit', ou + ' question'); await J.controle(ou + ' question');
    for (var k = 0; k < 4; k++) { var n = await J.eval(function () { return Foret.niveau(); }); if (n !== but) await J.touche(n < but ? '#eqPlus' : '#eqMoins'); } J.verifie(await J.eval(function () { return document.querySelectorAll('#eqCrans .mis').length; }) === but, ou + ' : le niveau ne suit pas les boutons'); await J.touche('#eqSuite');
    for (k = 0; k < 9; k++) { await J.attendre(function (n) { return Foret.E.n === n && Foret.E.attend && !document.getElementById('eqRep').hidden; }, k, ou + ' tour ' + (k + 1)); var q = await question(J, ou); if (q.n === q.N - 1) break; }
    await J.attendre(function () { return Foret.E.attend === 'fini'; }, null, ou + ' : la fin'); await J.consigne('#eqDit', ou + ' fin'); await J.consigne('.vrai p', ou + ' à faire en vrai'); J.verifie(await J.voit('.cadeau'), ou + ' : pas de paquet de cartes'); await J.controle(ou + ' fin'); J.defis++; await J.touche('#versCarte');
    if (m === DE - 1) { await J.paroles(); await J.page.reload({ waitUntil: 'load' }); await J.attendre(function () { return window.Foret && window.__tous; }, null, 'le rechargement'); await muet(); }
  }
  J.verifie(await J.eval(function () { return document.querySelectorAll('.enquete.faite').length; }) === A - DE + 1, 'des enquêtes finies ne sont pas gardées');
  await J.touche('#retour'); await J.attendre(function () { return window.Sentier && document.getElementById('versForet'); }, null, 'le retour au sentier'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-sentier', en3d: true, vitesse: 6, pret: function () { return window.Sentier && Sentier.etat().monde; }, partie: partie });
