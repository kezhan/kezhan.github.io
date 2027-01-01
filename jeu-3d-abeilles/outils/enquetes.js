#!/usr/bin/env node
// node jeu-3d-abeilles/outils/enquetes.js [--taille=390x844] [--de=1] [--a=10] [--niveau=3] …   (options et principe : outils-jeux/robot.js)
// Joue « Les grandes enquêtes » au doigt : à chaque question une erreur, l'aide, puis la bonne réponse, lue dans les données du tirage
// (../verifier.js, lui, recalcule ces réponses depuis la scène). Les niveaux changent d'une enquête à l'autre, par les vrais boutons. Ensuite un
// rechargement, les étoiles, le passage aux missions de la ruche et le retour.
'use strict';
if (!process.argv.some(function (a) { return /^--age/.test(a); })) process.argv.push('--age=9');
var R = require('../../outils-jeux/robot.js'), C = require('../../outils-jeux/tous.js'), DE = +C.option('de') || 1, A = +C.option('a') || 10, NIV = +C.option('niveau');
var tour = function (J) { return J.eval(function () { var E = __ruche.grandes.E, q = E.q, s = q.scene; return { n: E.n, N: E.tours.length, t: q.t, bon: q.bon, bons: q.bons, une: q.une, pas: q.pas, danse: q.danse, pose: s.pose, arbre: s.arbre, parts: s.parts, danses: s.danses, fleurs: s.fleurs && s.fleurs.map(function (f) { return [f.u, f.v]; }), nid: s.nid, chaud: s.chaud }; }); };
var attend = function (J, n, ou) { return J.attendre(function (n) { var E = __ruche.grandes.E; return E.n === n && E.attend && E.attend !== 'fini' && !document.getElementById('eqRep').hidden; }, n, ou); };
var fini = function () { return !document.getElementById('eqSuite').hidden; };
async function aide(J, ou) { J.verifie(await J.attendre(function () { return document.getElementById('eqAide').className === 'aide' && !document.getElementById('eqAide').hidden; }, null, '', 15000), ou + ' : une erreur, et pas d’aide'); await J.consigne('#eqAide', ou + ', aide'); J.fautes++; await J.controle(ou + ' aide'); }
async function tape(J, x) { for (var c of String(x).replace('.', ',')) await J.touche('.pave [data-c="' + c + '"]'); await J.touche('.pave [data-c="ok"]'); }
/** Toucher un point de la scène : il doit se voir, sans panneau ni bouton dessus. f reçoit les relevés et rend [x, y]. */
async function scene(J, f, a, quoi) {
  var p = await J.eval(function (l) { var R = __ruche.grandes.releves, q = new Function('R', 'a', 'return (' + l[0] + ')(R, a)')(R, l[1]), e = R.versEcran(q[0], q[1]); e.libre = document.elementFromPoint(e.x, e.y) === document.getElementById('toile'); return e; }, [f.toString(), a]);
  J.verifie(p.libre, quoi + ' : caché, ou hors de l’écran (' + Math.round(p.x) + ', ' + Math.round(p.y) + ')'); await J.point(p.x, p.y); await J.pause(200);
}
var CEL = function (R, a) { return R.lieuDe(a[0], a[1]); }, BETE = function (R, a) { var b = R.reperes.betes.find(function (b) { return b.id.join() === a.join(); }); return [b.x, b.y]; }, GOUTTE = function (R, a) { var g = R.reperes.gouttes[a]; return [g.x, g.y]; }, DANSE = function (R, a) { var d = R.reperes.danseuses[a]; return [d.x, d.y]; }, LIEU = function (R, a) { return a; };
async function tourne(J, q, but) { for (var k = 0; k < 40; k++) { var a = await J.eval(function () { return __ruche.grandes.E.cap; }); if (a === but) return; await J.touche('#eqRep .tourne:' + ((but - a + 360) % 360 <= 180 ? 'last-child' : 'first-child')); } J.echec('la flèche n’arrive jamais sur ' + but); }

async function question(J, ou) {
  var q = await tour(J), k, e, G; ou += ' tour ' + (q.n + 1); await J.consigne('#eqDit', ou); await J.pause(700); await J.controle(ou); if (!q.n) await J.reecoute('#reecouter');
  if (q.t === 'calcul') { await tape(J, q.bon === 7 ? 8 : 7); await aide(J, ou); await tape(J, q.bon); }
  else if (q.t === 'choix') { await J.touche('#eqRep button:not([data-bon])'); await aide(J, ou); await J.touche('#eqRep [data-bon]'); }
  else if (q.t === 'cases') {
    if (q.arbre) { var v = q.bons[0][0], m = q.arbre[v].indexOf('M'); if (m >= 0) { await scene(J, BETE, [v, m], ou + ', un mâle'); await aide(J, ou); } for (e of q.bons) await scene(J, BETE, e, ou + ', ' + e); }
    else { e = q.une ? Object.keys(q.pose).filter(function (k) { return !q.bons.some(function (b) { return b.join() === k; }); })[0].split(',').map(Number) : await J.eval(function (r) { var R = __ruche.grandes.releves, t = document.getElementById('toile'); for (var k = 0; k <= r; k++) { var p = R.versEcran.apply(R, R.lieuDe(-k, r)); if (document.elementFromPoint(p.x, p.y) === t) return [-k, r]; } return [0, r]; }, q.bons.length > 6 ? 3 : 2); await scene(J, CEL, e, ou + ', une fausse alvéole'); await aide(J, ou); for (e of q.une ? q.bons.slice(0, 1) : q.bons) await scene(J, CEL, e, ou + ', ' + e); }
  }
  else if (q.t === 'gouttes') { await J.touche('#eqRep .valide'); await aide(J, ou); for (k = q.parts.sucre; k < q.parts.sucre + q.parts.eau - q.bon; k++) await scene(J, GOUTTE, k, ou + ', goutte ' + k); await J.controle(ou + ' sec'); await J.touche('#eqRep .valide'); }
  else if (q.t === 'boussole') { await tourne(J, q, (q.bon + q.pas) % 360); await J.touche('#eqRep .valide'); await aide(J, ou); await tourne(J, q, q.bon); await J.touche('#eqRep .valide'); }
  else if (q.t === 'danseuse') { k = q.danses[0].T > q.danses[1].T ? 0 : 1; await scene(J, DANSE, 1 - k, ou + ', la mauvaise'); await aide(J, ou); await scene(J, DANSE, k, ou + ', la bonne'); }
  else if (q.t === 'chrono') {      // l'erreur : arrêter tout de suite ; ensuite, comme un enfant, au début et à la fin du frétillement ; une machine lente rate : au troisième essai le jeu aide
    await J.touche('#eqRep .valide'); await J.pause(60); await J.touche('#eqRep .valide'); await aide(J, ou);
    for (k = 0; k < 2 && !await J.eval(fini); k++) { await J.attendre(function () { return !__ruche.grandes.releves.fretille; }, null, ou + ' : elle se retourne'); await J.attendre(function () { return __ruche.grandes.releves.fretille; }, null, ou + ' : elle frétille'); await J.touche('#eqRep .valide'); await J.attendre(function () { return !__ruche.grandes.releves.fretille; }, null, ou + ' : elle finit'); await J.touche('#eqRep .valide'); }
  }
  else if (q.t === 'tournee') {
    G = await J.eval(async function (q) { var G = await import('./grands.js'), l = G.ordres(q.fleurs).map(function (o) { return [G.longueur(q.nid, o), o]; }); l.sort(function (a, b) { return a[0] - b[0]; }); return [l[l.length - 1], l[0]]; }, q); J.verifie(G[1][0] === q.bon, ou + ' : ce tour n’est pas le plus court');
    for (e of G[0][1]) await scene(J, LIEU, e, ou + ', une fleur'); await aide(J, ou); for (e of G[1][1]) await scene(J, LIEU, e, ou + ', une fleur');
  }
  else if (q.t === 'chaleur') {      // comme un enfant : on part du milieu et l'on suit la chaleur
    var ici = [0, 0], V = [[1, 0], [0, 1], [-1, 1], [-1, 0], [0, -1], [1, -1]], deg = function (c) { return J.eval(function (c) { return __ruche.grandes.releves.degres(c[0], c[1]); }, c); };
    for (k = 0; k < 15 && !await J.eval(fini); k++) { await scene(J, CEL, ici, ou + ', alvéole ' + ici); var t = await deg(ici), mieux = null; for (e of V) { var c = [ici[0] + e[0], ici[1] + e[1]]; if (await deg(c) > t) { mieux = c; break; } } if (!mieux) break; ici = mieux; }
  }
  await J.attendre(fini, null, ou + ' : la réussite'); await J.pause(300); J.verifie(await J.eval(function () { return document.getElementById('eqAide').className === 'bravo'; }), ou + ' : pas de bravo'); await J.consigne('#eqAide', ou + ', réussite'); await J.controle(ou + ' réussite'); await J.touche('#eqSuite'); return q;
}
async function partie(J) {
  await J.controle('accueil'); await J.touche('#accueil .versEnquetes'); await J.attendre(function () { return !document.getElementById('enquetes').hidden; }, null, 'la carte des enquêtes'); await J.pause(600); await J.controle('enquêtes'); J.verifie(await J.eval(function () { return document.querySelectorAll('.enquete:not(:disabled)').length; }) === 10, 'les dix enquêtes sont ouvertes');
  for (var m = DE - 1; m < A; m++) {
    await J.touche('.enquete[data-i="' + m + '"]'); var ou = 'e' + (m + 1), but = NIV || m % 4 + 1; await J.attendre(function (m) { return !document.getElementById('enquete').hidden && __ruche.grandes.E.i === m; }, m, ou); await J.consigne('#eqDit', ou + ' question'); await J.controle(ou + ' question');
    for (var k = 0; k < 4; k++) { var n = await J.eval(function () { return __ruche.grandes.niveau(); }); if (n !== but) await J.touche(n < but ? '#eqPlus' : '#eqMoins'); } J.verifie(await J.eval(function () { return document.querySelectorAll('#eqCrans .mis').length; }) === but, ou + ' : le niveau ne suit pas les boutons'); await J.touche('#eqSuite');
    for (k = 0; k < 9; k++) { await attend(J, k, ou + ' tour ' + (k + 1)); var q = await question(J, ou); if (q.n === q.N - 1) break; }
    await J.attendre(function () { return __ruche.grandes.E.attend === 'fini'; }, null, ou + ' : la fin'); await J.consigne('#eqDit', ou + ' fin'); await J.consigne('.vrai p', ou + ' à faire en vrai'); J.verifie(await J.voit('.cadeau'), ou + ' : pas de paquet de cartes'); await J.controle(ou + ' fin'); J.defis++; await J.touche('#maison'); await J.attendre(function () { return !document.getElementById('enquetes').hidden; }, null, 'retour à la carte');
    J.verifie(await J.eval(function () { return !__ruche.monde.releve; }), ou + ' : le relevé reste ouvert'); if (m === DE) { await J.recharger(); await J.touche('#accueil .versEnquetes'); }
  }
  J.verifie(await J.eval(function () { return document.querySelectorAll('.enquete.faite').length; }) === A - DE + 1, 'des enquêtes finies ne sont pas gardées');
  await J.touche('#eqMissions'); await J.touche('#accueil [data-age="7"]'); await J.attendre(function () { return !document.getElementById('rayon').hidden; }, null, 'le rayon des missions'); await J.pause(600); await J.controle('rayon'); await J.touche('#rayon .versEnquetes'); await J.touche('#eqMissions'); await J.attendre(function () { return !document.getElementById('rayon').hidden; }, null, 'retour au rayon'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-abeilles', en3d: true, vitesse: 4, pret: function () { return window.__ruche && !document.getElementById('accueil').hidden; }, partie: partie });
