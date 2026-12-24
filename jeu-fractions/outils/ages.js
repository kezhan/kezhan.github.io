// Les cinq âges d'essai pour outils-jeux/ages.js : ce que montre la carte, l'activité de départ en entier, puis (dès 9 ans) chaque défi des grandes recettes, avec une erreur.
'use strict';
var F = require('../donnees.js');
async function zone(J, id) {      // touche le milieu d'une zone du dessin
  var p = await J.eval(function (id) { var e = document.querySelector('#sv [data-id="' + id + '"]'); e = e && (e.querySelector('.zone') || e); if (!e) return null; var b = e.getBoundingClientRect(); return /^a\d/.test(id) ? { x: b.left + 10, y: b.top + 10 } : { x: b.left + b.width / 2, y: b.top + b.height / 2 }; }, id);
  if (!p) throw new Error('introuvable : ' + id); await J.page.touchscreen.tap(p.x, p.y); await J.pause(150);
}
async function bouton(J, b) { await J.page.locator('#bas [data-b="' + b + '"]').tap(); await J.pause(100); }
async function ecrire(J, a, b) { for (var c of String(a)) await bouton(J, 'n' + c); if (b != null) { await zone(J, 'bas'); for (c of String(b)) await bouton(J, 'n' + c); } await bouton(J, 'ok'); }
async function etat(J) { return J.eval(function () { var e = Fractions.encours; return { d: e.d, k: e.d.k, ecran: document.body.dataset.ecran, cls: document.querySelector('#texte').className }; }); }
async function pret(J, k) { await J.attendre(function (k) { var e = Fractions.encours; return document.body.dataset.ecran === 'jeu' && e.d.k === k && document.querySelector('#texte').className === ''; }, k, 'défi ' + (k + 1), 20000); await J.pause(500); }
async function reussir(J, d) {
  var s = F.resoudre(d), i;
  if (d.type === 'partage') { for (i = 0; i < d.total; i++) { await zone(J, 'o' + i); await zone(J, 'a' + i % d.amis.length); } }
  else if (d.type === 'choisir') await zone(J, 'c' + d.bon);
  else if (d.type === 'servir') { if (!d.fixe) await bouton(J, 'c' + s.n); for (i = 0; i < s.k; i++) await zone(J, 'p' + i); await bouton(J, 'ok'); }
  else if (d.type === 'quantite') { for (i = 0; i < d.total * d.num / d.den; i++) await zone(J, 'o' + i); await bouton(J, 'ok'); }
  else if (d.type === 'qcm') await bouton(J, 'q' + d.bon);
  else if (d.type === 'comparer') await zone(J, s.rep);
  else if (d.type === 'nombre') await ecrire(J, d.rep);
  else await ecrire(J, d.num, d.den);
  await J.attendre(function () { return document.querySelector('#texte').className === 'oui' || document.body.dataset.ecran === 'fete'; }, null, 'bonne réponse acceptée (' + d.act + ' ' + (d.k + 1) + ')');
}
async function rater(J, d) {
  if (d.type === 'qcm') await bouton(J, 'q' + (d.bon + 1) % d.choix.length);
  else if (d.type === 'comparer') await zone(J, F.resoudre(d).rep === 'g' ? 'd' : 'g');
  else if (d.type === 'nombre') await ecrire(J, d.rep + 1); else await ecrire(J, d.num + 1, d.den);
  await J.attendre(function () { return document.querySelector('#texte').className === 'aide'; }, null, 'une aide'); await J.pause(700);
}
module.exports = {
  pret: function () { return !!window.__fractions && !!document.querySelector('.porte .dessin svg'); },
  partie: async function (J, age) {
    await J.controle('accueil'); await J.clic(age <= 5 ? '#age4' : '#age7'); await J.pause(600); await J.controle('carte');
    var c = await J.eval(function () { var p = document.querySelector('.plat.prochain'); return { i: +p.dataset.i, n: __fractions.acts().length, vus: document.querySelectorAll('.plat').length, libres: document.querySelectorAll('.plat.libre').length, bouton: !document.getElementById('versGrandes').hidden }; }), k, n, d, i;
    J.note('départ à l’activité ' + (c.i + 1) + ' sur ' + c.n); J.verifie(c.i === { 3: 0, 5: 2, 7: 0, 9: 5, 12: 14 }[age] && c.n === (age <= 5 ? 6 : age < 9 ? 8 : 16) && c.vus === (age <= 5 ? 6 : 8) && c.bouton === age >= 9, age + ' ans : carte ' + JSON.stringify(c));
    if (c.bouton) { await J.clic('#versGrandes'); await J.pause(500); await J.controle('autre page'); await J.clic('#versGrandes'); await J.pause(300); }
    await J.page.locator('.plat.prochain').tap({ force: true }); n = age === 3 ? 3 : 5;
    J.verifie(await J.eval(function () { return __fractions.jeu.defis.length; }) === n, n + ' défis');
    for (k = 0; k < n; k++) { await pret(J, k); d = (await etat(J)).d; await J.controle(d.act + (k + 1)); if (age === 3 && d.cartes) J.verifie(d.cartes.length === 2, 'à 3 ans, deux cartes'); await reussir(J, d); }
    await J.attendre(function () { return document.body.dataset.ecran === 'fete'; }, null, 'la fête', 20000); await J.pause(900); await J.controle('fete');
    J.verifie(await J.eval(function () { return Joueurs.force(Joueurs.actif(), 'jeu-fractions'); }) > age, 'le cran monte avec les réussites'); await J.clic('#versCarte'); await J.pause(300);
    if (age < 9) return;
    for (i = age === 9 ? 8 : 12; i < (age === 9 ? 12 : 16); i++) {
      await J.eval(function (i) { __fractions.lancer(i); }, i);
      for (k = 0; k < 5; k++) { await pret(J, k); d = (await etat(J)).d; await J.controle(d.act + (k + 1)); if (k % 2 === 0) { await rater(J, d); await J.controle(d.act + (k + 1) + ' aide'); } await reussir(J, d); await J.pause(300); await J.controle(d.act + (k + 1) + ' juste'); }
    }
  }
};
