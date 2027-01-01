#!/usr/bin/env node
// node jeu-3d-safari/outils/enquetes.js [--taille=390x844] [--de=1] [--a=10] [--niveau=3] …   (options et principe : outils-jeux/robot.js)
// Joue « Les grandes enquêtes » au doigt : à chaque question une erreur, l'aide, puis la bonne réponse, lue dans les données du tirage
// (../verifier.js, lui, recalcule ces réponses depuis la scène). Les niveaux changent d'une enquête à l'autre, par les vrais boutons. Ensuite un
// rechargement, les étoiles, le passage aux missions photo et le retour.
'use strict';
if (!process.argv.some(function (a) { return /^--age/.test(a); })) process.argv.push('--age=9');
var R = require('../../outils-jeux/robot.js'), C = require('../../outils-jeux/tous.js'), DE = +C.option('de') || 1, A = +C.option('a') || 10, NIV = +C.option('niveau');
var tour = function (J) { return J.eval(function () { var E = __safari.Eq.E, q = E.q; return { n: E.n, N: E.tours.length, t: q.t, bon: q.bon, libre: q.libre, ordre: q.ordre, heures: q.heures, carte: q.scene.carte, clair: q.scene.clair, loupes: q.scene.loupes }; }); };
var attend = function (J, n, ou) { return J.attendre(function (n) { var E = __safari.Eq.E; return E.n === n && E.attend && E.attend !== 'fini' && !document.getElementById('eqRep').hidden; }, n, ou); };
async function aide(J, ou) { await J.consigne('#eqAide', ou + ', aide'); J.fautes++; await J.controle(ou + ' aide'); }
async function tape(J, x) { for (var c of String(x).replace('.', ',')) await J.touche('.pave [data-c="' + c + '"]'); await J.touche('.pave [data-c="ok"]'); }
async function croisement(J, p) { var a = await J.eval(function (p) { return __safari.Eq.releves.versEcran((p[0] - 2.5) * 8, (p[1] - 2) * 8); }, p); J.verifie(await J.eval(function (a) { return document.elementFromPoint(a.x, a.y) === document.getElementById('toile'); }, a), 'un croisement est caché par le panneau'); await J.point(a.x, a.y); await J.pause(120); }

async function question(J, ou) {
  var q = await tour(J); ou += ' tour ' + (q.n + 1); await J.consigne('#eqDit', ou); await J.pause(500); await J.controle(ou); if (!q.n) await J.reecoute('#redire');
  if (q.t === 'calcul') { await tape(J, q.bon === 7 ? 8 : 7); await aide(J, ou); if (q.clair && !q.n) { var nb = await J.eval(function () { var s = __safari.Eq.E.q.scene, g = s.grille, i = s.clair[0]; return __safari.Eq.releves.versEcran((i % g.cols - (g.cols - 1) / 2) * g.cote, (Math.floor(i / g.cols) - (g.rangs - 1) / 2) * g.cote); }); await J.point(nb.x, nb.y); J.verifie(await J.attendre(function () { return __safari.Eq.releves.pres(); }, null, '', 2000), ou + ' : le carré ne s’ouvre pas'); } await tape(J, q.bon); }
  else if (q.t === 'choix') { if (!q.libre) { await J.touche('#eqRep button:not([data-bon])'); await aide(J, ou); } await J.touche('#eqRep [data-bon]'); }
  else if (q.t === 'ordre') {
    for (var id of q.ordre.slice().reverse()) await J.touche('#eqRep [data-id="' + id + '"]'); await aide(J, ou); await J.attendre(function () { return __safari.Eq.E.attend === 'ordre'; }, null, ou + ' : on recommence');
    var l = await J.eval(function (c) { return __safari.Eq.releves.versEcran(c[0], c[1]); }, q.loupes[0]); await J.point(l.x, l.y); J.verifie(await J.attendre(function () { return __safari.Eq.releves.pres(); }, null, '', 2000), ou + ' : la loupe ne s’ouvre pas'); for (id of q.ordre) await J.touche('#eqRep [data-id="' + id + '"]');
  } else if (q.t === 'barres') { await J.touche('.verifie'); await aide(J, ou); for (var h = 0; h < 4; h++) { await J.touche('.heures [data-h="' + h + '"]'); for (var k = 0; k < q.bon[h]; k++) await J.touche('.regle button:last-of-type'); } await J.controle(ou + ' barres'); await J.touche('.verifie'); }
  else {
    var ch = await J.eval(async function (c) { var G = await import('./grands.js'); return [G.parcours(c.camp, c.oasis, c.fermes.concat([c.puits])), G.parcours(c.camp, c.puits, c.fermes.concat([c.oasis])), G.parcours(c.puits, c.oasis, c.fermes)]; }, q.carte);
    if (ch[0]) { for (var p of ch[0].slice(1)) await croisement(J, p); await aide(J, ou); for (k = 0; k < 2; k++) await J.touche('#eqRep button:nth-of-type(' + (k + 1) + ')'); } for (p of ch[1].slice(1).concat(ch[2].slice(1))) await croisement(J, p);
  }
  await J.attendre(function () { return !document.getElementById('eqSuite').hidden; }, null, ou + ' : la réussite'); await J.consigne('#eqAide', ou + ', réussite'); await J.controle(ou + ' réussite'); await J.touche('#eqSuite'); return q;
}
async function partie(J) {
  await J.controle('accueil'); await J.touche('#accueil .versEnquetes'); await J.attendre(function () { return __safari.etat.ecran === 'enquetes'; }, null, 'la carte des enquêtes'); await J.controle('enquêtes'); J.verifie(await J.eval(function () { return document.querySelectorAll('.enquete:not(:disabled)').length; }) === 10, 'les dix enquêtes sont ouvertes');
  for (var m = DE - 1; m < A; m++) {
    await J.touche('.enquete[data-i="' + m + '"]'); var ou = 'e' + (m + 1), but = NIV || m % 4 + 1; await J.attendre(function (m) { return __safari.etat.ecran === 'enquete' && __safari.Eq.E.i === m; }, m, ou); await J.consigne('#eqDit', ou + ' question'); await J.controle(ou + ' question');
    for (var k = 0; k < 4; k++) { var n = await J.eval(function () { return __safari.Eq.niveau(); }); if (n !== but) await J.touche(n < but ? '#eqPlus' : '#eqMoins'); } J.verifie(await J.eval(function () { return document.querySelectorAll('#eqCrans .mis').length; }) === but, ou + ' : le niveau ne suit pas les boutons'); await J.touche('#eqSuite');
    for (k = 0; k < 9; k++) { await attend(J, k, ou + ' tour ' + (k + 1)); var q = await question(J, ou); if (q.n === q.N - 1) break; }
    await J.attendre(function () { return __safari.Eq.E.attend === 'fini'; }, null, ou + ' : la fin'); await J.consigne('#eqDit', ou + ' fin'); await J.consigne('.vrai p', ou + ' à faire en vrai'); J.verifie(await J.voit('.cadeau'), ou + ' : pas de paquet de cartes'); await J.controle(ou + ' fin'); J.defis++; await J.touche('#versPlan');
    J.verifie(await J.eval(function () { return !__safari.M.releve; }), ou + ' : le relevé reste ouvert'); if (m === DE) { await J.recharger(); J.verifie(await J.eval(function () { return __safari.etat.ecran; }) === 'enquetes', 'après rechargement, on retrouve les enquêtes'); }
  }
  J.verifie(await J.eval(function () { return document.querySelectorAll('.enquete.faite').length; }) === A - DE + 1, 'des enquêtes finies ne sont pas gardées');
  await J.touche('#eqPhotos'); await J.attendre(function () { return __safari.etat.ecran === 'plan'; }, null, 'les missions photo'); await J.touche('.mission'); await J.attendre(function () { return __safari.etat.ecran === 'jeu' && __safari.etat.attend; }, null, 'une mission photo'); await J.touche('#versPlan'); await J.touche('#plan .versEnquetes'); await J.attendre(function () { return __safari.etat.ecran === 'enquetes'; }, null, 'retour aux enquêtes'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-safari', en3d: true, vitesse: 6, pret: function () { return window.__safari && /accueil|plan|enquetes/.test(__safari.etat.ecran); }, partie: partie });
