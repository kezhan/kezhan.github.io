#!/usr/bin/env node
// node jeu-3d-cubes/outils/jouer.js [--age=4|7|9] [--taille=390x844] …   (options et principe : outils-jeux/robot.js)
// Joue les dix défis de chaque série au doigt : cubes posés case par case, solides, objets et patrons touchés dans la scène, réponses du panneau.
// Des erreurs voulues à chaque défi, l'annulation, un rechargement au défi 3, l'autre âge après le défi 5, le chantier libre, la fin et le retour.
// (jouer.mjs, plus ancien, regarde aussi les pannes et les performances.)
'use strict';
var R = require('../../outils-jeux/robot.js'), fs = require('fs'), path = require('path'), D;
var etat = function (J) { return J.eval(function () { var e = __cubes.etat(); return { rang: e.rang, gagne: e.gagne, essais: e.essais, occupe: e.occupe, h: __cubes.monde.hauteurs() }; }); };
var posee = function (J) { return J.attendre(function () { var v = __cubes.monde.vue; return Math.abs(v.dist - v.distC) < .05 && Math.abs(v.az - v.azC) < .004 && Math.abs(v.el - v.elC) < .004 && v.cible.distanceTo(v.cibleC) < .02; }, null, 'la caméra en place'); };
async function viser(J, f, a, quoi) {          // le point d'un objet de la scène : à l'écran, et pas sous un bouton
  await posee(J); var c = await J.eval(new Function('a', 'var M = __cubes.monde, c = (' + f + ')(M, a), e = document.elementFromPoint(c.x, c.y); return { x: c.x, y: c.y, libre: !!e && e.id === "monde" };'), a);
  J.verifie(c.libre, quoi + ' : hors de l’écran ou caché par un bouton'); await J.point(c.x, c.y);
}
async function poser(J, x, z) {
  var avant = (await etat(J)).h[z][x];
  for (var i = 0; i < 3; i++) { await viser(J, 'function (M, a) { return M.ecranCase(a[0], a[1]); }', [x, z], 'case ' + x + ',' + z); if (await J.attendre(function (a) { return __cubes.monde.hauteurs()[a[1]][a[0]] > a[2]; }, [x, z, avant], '', 1500)) { await J.pause(200); return; } }
  J.echec('le cube ne se pose pas sur la case ' + x + ',' + z + ' (hauteur ' + avant + ')');
}
async function erreur(J, ou, faire, n) { await J.marque(); await faire(); await J.attendre(function (n) { return __cubes.etat().essais === n; }, n, ou + ' : l’erreur ' + n); await J.consigne('#aide', ou + ', aide'); J.fautes++; await J.controle(ou + ' erreur ' + n); }
async function toucherChoix(J, k) { await J.attendre(function () { return !__cubes.etat().occupe; }, null, 'le plateau libre'); await viser(J, 'function (M, k) { return M.ecranChoix(k); }', k, 'choix ' + (k + 1)); }

async function defi(J, i) {
  var d = D.DEFIS[J.age][i], bon = D.reponse(d), ou = 'défi ' + (i + 1) + ' ' + d.type, e, n = 0;
  await J.attendre(function (i) { var e = __cubes.etat(); return document.body.dataset.ecran === 'jeu' && e.rang === i && !e.gagne && !document.querySelector('#suivant:not([hidden])'); }, i, ou);
  await J.consigne('#consigne', ou, .4); await J.pause(600); await posee(J); await J.controle(ou);
  if (d.nombre) d = Object.assign({}, d, { plan: extreme(d) });
  if (d.type === 'copie' || d.type === 'vues' || d.type === 'miroir' || d.type === 'code') {
    var dx = d.type === 'miroir' ? D.plateau(d).libreDepuis : 0, plan = D.lire(d.plan), faux = dx + (d.type === 'copie' ? 2 : 0), base = D.total((await etat(J)).h);
    if (d.type === 'miroir') plan = plan.map(function (r) { return r.slice().reverse(); });
    await erreur(J, ou, function () { return J.touche('#verifier'); }, ++n);
    await poser(J, faux, 2); await poser(J, faux, 2); await erreur(J, ou, function () { return J.touche('#verifier'); }, ++n);
    await J.touche('#annuler'); await J.pause(300); if (await J.voit('#effacer')) await J.touche('#effacer'); else await J.touche('#annuler'); await J.pause(300); J.verifie(D.total((await etat(J)).h) === base, ou + ' : annuler et effacer ne vident pas le plateau');
    // la gomme, une fois
    await poser(J, faux, 2); await J.touche('#gomme'); await viser(J, 'function (M, a) { return M.ecranCase(a[0], a[1]); }', [faux, 2], 'gomme'); await J.pause(300); J.verifie(D.total((await etat(J)).h) === base, ou + ' : la gomme n’enlève pas le cube'); await J.touche('#gomme'); await J.touche('#palette button[data-c="' + i % 6 + '"]');
    await J.marque(); for (var z = 0; z < plan.length; z++) for (var x = 0; x < plan[0].length; x++) for (var y = 0; y < plan[z][x]; y++) await poser(J, x + dx, z);
    if (d.nombre) {           // les vues sont bonnes, mais il y a un cube de trop (ou de moins)
      J.verifie(/\d/.test(await J.eval(function () { return document.querySelector('.compteur b').textContent; })), ou + ' : le compteur'); var c = voisine(d); if (d.nombre === 'min') { await poser(J, c[0], c[1]); await erreur(J, ou, function () { return J.touche('#verifier'); }, ++n); } else { await J.touche('#gomme'); await viser(J, 'function (M, a) { return M.ecranCase(a[0], a[1]); }', c, 'gomme'); await J.pause(300); await J.touche('#gomme'); await erreur(J, ou, function () { return J.touche('#verifier'); }, ++n); }
      J.verifie(/trois vues sont bonnes/.test(await J.eval(function () { return document.querySelector('#aide').textContent; })), ou + ' : les vues étaient bonnes'); await J.touche('#annuler'); await J.pause(300); await J.marque();
    }
    if (J.age > 4) await J.touche('#verifier');
  } else if (d.type === 'compte' || ['caches', 'ombre', 'boite', 'manque', 'peint', 'de'].indexOf(d.type) >= 0) {
    if (d.type === 'compte') { var N = D.total(D.lire(d.plan)); for (x = 0; x < N; x++) { if (await J.eval(function (x) { return !!__cubes.monde.cubes()[x].userData.marque; }, x)) continue; await J.marque(); var fait = false; for (y = 0; y < 6 && !fait; y++) { await viser(J, 'function (M, a) { var c = M.cubes()[a[0]].position, d = [[0, .3, 0], [0, 0, .5], [.5, 0, 0], [.3, -.3, .5], [-.3, -.3, .5], [.5, -.3, -.3]][a[1]]; return M.ecran(c.x + d[0], c.y + d[1], c.z + d[2]); }', [x, y], 'cube ' + (x + 1)); fait = await J.attendre(function (x) { return !!__cubes.monde.cubes()[x].userData.marque; }, x, '', 500); } if (J.age === 4) J.verifie((await J.dit()).trim().length > 1, ou + ' : le compte n’est pas dit'); } J.verifie(await J.eval(function () { return __cubes.monde.cubes().filter(function (c) { return c.userData.marque; }).length; }) === N, ou + ' : tous les cubes ne se laissent pas compter'); }
    if (d.type === 'caches') { await J.touche('#droite'); await J.pause(500); await J.touche('#gauche'); await posee(J); }
    for (var k = 0; k < d.choix.length; k++) if (k !== bon) { await J.attendre(function () { return !__cubes.etat().occupe; }, null, 'le plateau libre'); await erreur(J, ou, J.touche.bind(J, '.rep[data-k="' + k + '"]'), ++n); }
    await J.attendre(function () { return !__cubes.etat().occupe; }, null, 'le plateau libre'); await J.pause(400);
    await J.marque(); await J.touche('.rep[data-k="' + bon + '"]');
  } else {
    var l = d.choix || d.patrons; for (k = 0; k < l.length; k++) if (k !== bon) await erreur(J, ou, toucherChoix.bind(null, J, k), ++n);
    await J.pause(600); await J.marque(); await toucherChoix(J, bon);
  }
  await J.attendre(function () { return __cubes.etat().gagne; }, null, ou + ' : la réussite'); await J.consigne('#aide', ou + ', réussite'); await J.attendre(function () { return !document.getElementById('suivant').hidden; }, null, ou + ' : la flèche'); await J.controle(ou + ' réussi'); await J.reecoute('#redire', ou); J.defis++;
}
// la construction qui a le moins (ou le plus) de cubes, et une case où un cube de plus (ou de moins) ne change aucune vue
function extreme(d) { var h = D.lire(d.plan), v = D.vues(h), but = D.extremes(v)[d.nombre]; return D.solutionsDesVues(v, D.plateau(d).hmax, 3e6).filter(function (s) { return D.total(s) === but; })[0].map(function (r) { return r.join(''); }); }
function voisine(d) { var h = D.lire(d.plan), v = JSON.stringify(D.vues(h)), p = d.nombre === 'min' ? 1 : -1; for (var z = h.length - 1; z >= 0; z--) for (var x = 0; x < h[0].length; x++) { if (!h[z][x]) continue; h[z][x] += p; var ok = h[z][x] <= D.plateau(d).hmax && JSON.stringify(D.vues(h)) === v; h[z][x] -= p; if (ok) return [x, z]; } }
async function choisir(J, age) {              // la série difficile : la seconde porte, puis « Plus difficile » si elle s'ouvre sur la série 7
  J.age = age; await J.marque(); await J.touche('.age[data-age="' + Math.min(age, 7) + '"]'); await J.pause(300);
  if (age === 9 && await J.eval(function () { return document.body.dataset.serie === '7'; })) { await J.marque(); await J.touche('#panneau .plusDifficile'); }
}
async function partie(J, age) {
  D = D || await import('data:text/javascript;base64,' + fs.readFileSync(path.join(__dirname, '../defis.js')).toString('base64'));
  await J.controle('accueil'); await J.reecoute('#reecouter', 'accueil'); await choisir(J, age); var N = D.DEFIS[age].length;
  for (var i = 0; i < N; i++) {
    if (i === 2) { await J.attendre(function () { return __cubes.etat().rang === 2; }, null, 'le défi 3'); await J.recharger(); await choisir(J, age); }
    await defi(J, i);
    if (i === 4) {
      await J.touche('#maison'); await choisir(J, age === 4 ? 7 : 4); await defi(J, 0); await J.touche('#maison'); await J.marque(); await J.touche('#libre'); await J.attendre(function () { return __cubes.etat().libre; }, null, 'le chantier libre'); await J.consigne('#consigne', 'chantier libre', .3); await J.pause(500); await poser(J, 2, 2); await poser(J, 2, 2); await J.controle('chantier libre');
      await J.recharger(); await J.touche('#libre'); await J.pause(600); J.verifie((await etat(J)).h[2][2] === 2, 'le chantier libre n’est pas retrouvé'); await J.touche('#maison'); await choisir(J, age); continue;
    }
    await J.marque(); await J.touche('#suivant');
  }
  await J.attendre(function () { return document.body.dataset.ecran === 'fin'; }, null, 'la fin'); await J.consigne('#final h2', 'fin'); await J.pause(500); await J.controle('fin'); J.verifie(await J.voit('#paquet'), 'pas de paquet de cartes'); await J.reecoute('#reecouter', 'fin');
  await J.recharger(); J.verifie(await J.eval(function (a) { return __cubes.etat().garde.faits[a].length; }, age) === N, 'les défis réussis ne sont pas gardés'); await J.retour();
}
R.lancer({ jeu: 'jeu-3d-cubes', en3d: true, vitesse: 5, pret: function () { return window.__cubes && __cubes.monde.decorCharge !== undefined; }, partie: partie });
