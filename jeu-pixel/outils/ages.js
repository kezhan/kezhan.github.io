// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, l'escalier ; à 9 ans, trois étapes jouées avec une erreur voulue ; à 12 ans, les douze étapes.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-pixel'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.getAttribute('data-serie'), facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
module.exports = {
  pret: function () { return !!window.Modeles && !!Modeles.ETAPES[9] && !!window.__pixel && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); }, etat = function () { return J.eval(function () { return __pixel.etat(); }); };
    var toucher = async function (i) { var p = await J.eval(function (i) { return __pixel.xy(i); }, i); await J.page.mouse.click(p.x, p.y); };
    await J.pause(400); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('mur');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(500); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await clic('#plusDifficile'); await J.pause(500); J.verifie((await vu(J)).serie === '9', 'on remonte');
    var n = age > 9 ? 12 : 3, avant = await avis(J);
    await clic('#cadres .cadre.ici'); await J.pause(600);
    for (var k = 0; k < n; k++) {
      var e = await etat(), nom = 'étape ' + (k + 1) + ' ' + e.type; J.verifie(e.i === k && !e.fini, nom + ' : pas la bonne étape'); await J.controle(nom);
      if (e.type === 'repere') {
        for (var t = 0; t < 40 && !(await etat()).fini; t++) {
          e = await etat(); if (e.attend || !e.question) { await J.pause(300); continue; } var idx = e.question.lig * e.cols + e.question.col;
          if (t === 0) { await toucher((idx + 1) % e.cases.length); await J.pause(300); await J.controle(nom + ' aide'); }
          if (e.question.t === 'touche') await toucher(idx); else await J.eval(function (n) { [].find.call(document.querySelectorAll('.choix.noms .nombre'), function (b) { return b.textContent.trim() === n; }).click(); }, e.question.c);
          await J.pause(300);
        }
      } else {
        // une case fausse, puis tout juste ; à chaque fois « Vérifier »
        var premier = e.cible.split('').findIndex(function (x, i) { return x === '.' && e.fixes.indexOf(i) < 0; }); if (premier < 0) premier = e.cible.split('').findIndex(function (x, i) { return e.fixes.indexOf(i) < 0 && x !== e.cible.match(/[A-Z]/)[0]; });
        if (e.fixes.length) J.verifie(e.fixes.every(function (i) { return e.cases[i] === e.cible[i]; }), nom + ' : case donnée fausse');
        await toucher(premier); await clic('#verifier'); await J.pause(400); J.verifie(!(await etat()).fini && !(await J.eval(function () { return document.querySelector('#aide').hidden; })), nom + ' : l’erreur n’est pas expliquée'); await J.controle(nom + ' aide'); await J.pause(300); await toucher(premier); await J.pause(200);
        var lettres = e.cible.split('').filter(function (x, i, l) { return x !== '.' && l.indexOf(x) === i; });
        for (var q = 0; q < lettres.length; q++) { await J.page.click('#palette .pot[data-c="' + lettres[q] + '"]', { force: true }); for (var i = 0; i < e.cible.length; i++) if (e.cible[i] === lettres[q] && e.fixes.indexOf(i) < 0) await toucher(i); }
        await J.pause(150); await clic('#verifier'); await J.pause(300); J.verifie((await etat()).fini, nom + ' : pas gagnée une fois juste');
      }
      await J.pause(2000); if (k % 5 === 0) await J.controle(nom + ' bravo'); await clic('#suivant'); await J.pause(700);
    }
    var v = await avis(J) - avant; J.verifie(v === n, v + ' avis au moteur pour ' + n + ' étapes'); if (n === 12) { J.verifie(await J.eval(function () { return !document.querySelector('#fin').hidden; }), 'le mur rempli'); await J.controle('fin'); }
  }
};
