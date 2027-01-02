// Les âges d'essai pour outils-jeux/ages.js : l'étape proposée, la mission qui brille, une mission entière jouée au toucher avec des erreurs voulues, puis les six étapes ouvertes.
'use strict';
var mains = require('./mains.js');
async function tape(page, sel) { await page.locator(sel).first().tap({ force: true }); }
function etat(J) { return J.eval(function () { var e = window.Chasse.etat(); e.texte = document.querySelector('#consigne').textContent; e.genre = document.querySelector('#bulle').dataset.genre; e.fois = (JSON.parse(localStorage.getItem('joueurs-crans-essai1') || '{}')['jeu-orthographe'] || [0, 0])[1]; return e; }); }
async function mission(J, k, i, neuve) {
  var m = await J.eval(function (a) { var x = Chasse.marches[a[0]][a[1]]; return { id: x.id, serie: x.serie, n: 0 }; }, [k, i]), e, f, n, t, avant;
  await J.clic('#missions .mission[data-i="' + i + '"]'); await J.pause(450);
  for (t = 0; t < 12; t++) {
    e = await etat(J); if (e.bravo) break; n = m.id + '.' + (t + 1); avant = e.fautes; J.verifie(e.id === m.id && e.age === m.serie && e.qi === t, 'question attendue ' + n + ', reçue ' + [e.id, e.age, e.qi]); await J.controle(n);
    await mains.repondre(J.page, t === 1, tape, async function () { await J.pause(450); var x = await etat(J); J.verifie(x.genre === 'aide' && x.texte.length > 15, 'une erreur est expliquée (' + n + ') : ' + x.texte); J.verifie(x.fautes > avant && !x.fini, 'l’erreur est comptée (' + n + ')'); await J.controle(n + ' aide'); });
    await J.attendre(function () { return Chasse.etat().fini; }, null, 'la réussite de ' + n);
    f = await etat(J); J.verifie(f.genre === 'bravo' && f.texte.length > 10, 'la règle est rappelée (' + n + ')'); J.verifie(f.fois === e.fois + (neuve ? 1 : 0), 'une question compte ' + (neuve ? 'une fois' : 'zéro fois') + ' pour le niveau (' + n + ', ' + e.fois + ' → ' + f.fois + ')');
    await J.pause(300); await J.controle(n + ' bravo'); await tape(J.page, '#suivant'); await J.pause(350);
  }
  J.verifie((await etat(J)).bravo, m.id + ' se termine'); await J.pause(600); await J.controle(m.id + ' fin'); await J.clic('#versCarte'); await J.pause(350);
  J.verifie(await J.eval(function (m) { var x = JSON.parse(localStorage.getItem('chasse-aux-mots')); return x.p[m.serie][m.id] >= 1; }, m), 'réussite gardée : ' + m.id);
}
module.exports = {
  pret: function () { return !!window.Chasse && !!document.querySelector('#heros svg'); },
  partie: async function (J, age) {
    var porte = '.age[data-age="' + (age < 6 ? 4 : 7) + '"]', voulu = age < 6 ? 0 : age < 7 ? 1 : age < 8 ? 2 : age < 9 ? 3 : age < 10 ? 4 : 5, c, k;
    function carte() { return J.eval(function () { var x = document.querySelectorAll('.mission.prochain'), i = document.querySelectorAll('.marche.ici'); return { un: x.length, i: x.length ? +x[0].dataset.i : -1, marche: Chasse.etat().marche, ici: i.length === 1 ? +i[0].dataset.m : -1, marches: document.querySelectorAll('.marche').length, faits: document.querySelectorAll('.mission.fait').length }; }); }
    await J.controle('accueil'); await J.clic(porte); await J.pause(500); await J.controle('carte'); c = await carte();
    J.verifie(c.marches === 6 && c.ici === c.marche, 'six étapes, celle où l’on est allumée'); J.verifie(c.marche === voulu, age + ' ans : étape ' + c.marche + ' au lieu de ' + voulu); J.verifie(c.un === 1 && (age > 3 && age < 6 || c.i === 0), 'une mission et une seule est proposée : ' + c.i);
    await mission(J, c.marche, c.i, true); await mission(J, c.marche, c.i, false);
    await mission(J, c.marche, await J.eval(function (k) { return Chasse.marches[k].findIndex(function (m) { return !!m.fiche; }); }, c.marche), true);
    for (k = 0; k < 6; k++) { await J.clic('.marche[data-m="' + k + '"]'); await J.pause(350); J.verifie((await carte()).marche === k, 'l’étape ' + k + ' s’ouvre'); await J.controle('étape ' + k); }
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(300); J.verifie((await carte()).faits === 2, 'après rechargement, les étoiles sont là'); await J.controle('retour');
  }
};
