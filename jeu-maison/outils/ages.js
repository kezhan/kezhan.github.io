// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, l'escalier ; à 9 ans, deux activités avec une erreur voulue ; à 12 ans, les huit.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-maison'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.getAttribute('data-serie'), facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
var etat = function (J) { return J.eval(function () { var j = Maison.jeu; return { n: j.m && j.m.manches.length, erreurs: j.erreurs, sol: Maison.solution(), place: j.d.t === 'depose' ? Maison.resoudre(j.d) : null }; }); };
module.exports = {
  requete: 'presse',
  pret: function () { return !!window.Maison && !!Maison.MISSIONS[9] && Maison.MISSIONS[9].length === 8 && !!Maison.jeu && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    // le jeu écoute le doigt et la souris : on clique pour de vrai, sans forcer
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', clic = function (s) { return J.page.click(s, { timeout: 8000 }); };
    await J.pause(500); await J.controle('accueil'); await clic('#age' + porte); await J.pause(600); await J.controle('foyer');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(400); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await clic('#plusDifficile'); await J.pause(400); J.verifie((await vu(J)).serie === '9', 'on remonte');
    var n = age > 9 ? 8 : 2, avant = await avis(J); await J.page.click('.mission.prochain', { force: true });      // elle bouge sans arrêt : Playwright attendrait pour toujours
    for (var k = 0; k < n; k++) {
      for (var i = 0, total = 9; i < total; i++) {
        await J.attendre(function (o) { var j = Maison.jeu; return document.body.dataset.ecran === 'jeu' && j.k === o[0] && j.i === o[1] && !j.gagnee && j.d; }, [k, i], 'manche ' + (k + 1) + '.' + (i + 1)); var e = await etat(J), nom = (k + 1) + '-' + (i + 1), s = e.sol, rate = age === 9 || i === 2, x; total = e.n; await J.pause(350); await J.controle(nom);
        if (rate) {
          if (s.sorte === 'choix') await clic('.option[data-k="' + s.faux[0] + '"]');
          else if (s.sorte === 'reglage') { for (x of s.boutons) await clic('.cran[data-b="' + x.id + '"][data-o="' + (x.faux[0] || x.bons[0]) + '"]'); await clic('#valider'); }
          else if (await J.page.locator('#valider').count()) await clic('#valider');
          if (s.sorte !== 'depose' || await J.page.locator('#valider').count()) { await J.pause(300); await J.controle(nom + ' aide'); J.verifie((await etat(J)).erreurs > 0, nom + ' : erreur non comptée'); }
        }
        if (s.sorte === 'choix') await clic('.option[data-k="' + s.bon[0] + '"]');
        else if (s.sorte === 'reglage') { for (x of s.boutons) await clic('.cran[data-b="' + x.id + '"][data-o="' + x.bons[0] + '"]'); await clic('#valider'); }
        else {
          var poses = Array.isArray(e.place) ? e.place : Object.keys(e.place).filter(function (p) { return e.place[p]; }).map(function (p) { return [p, e.place[p]]; });
          for (x of poses) { await clic('.reserve .piece[data-p="' + x[0] + '"]'); await J.page.click('.zone[data-z="' + x[1] + '"]', { position: { x: 12, y: 12 }, timeout: 8000 }); await J.pause(60); }
          if (await J.page.locator('#valider').count()) { await J.controle(nom + ' rempli'); await clic('#valider'); }
        }
        await J.attendre(function () { return Maison.jeu.gagnee; }, null, nom + ' gagnée'); await J.pause(200); await J.controle(nom + ' juste'); await J.page.click('#suite', { force: true });
      }
      await J.attendre(function () { return document.body.dataset.ecran === 'fete'; }, null, 'la fête ' + (k + 1)); await J.pause(700); await J.controle('fete ' + (k + 1)); if (k % 3 === 2) J.verifie(await J.page.locator('.cadeau').count() === 1, 'pas de paquet après ' + (k + 1) + ' activités');
      if (k < n - 1) await clic('#suivant');
    }
    var v = await avis(J) - avant; J.verifie(v === n, v + ' avis au moteur pour ' + n + ' activités'); J.note(n + ' activités'); await clic('#versFoyer'); await J.pause(500); await J.controle('foyer fini');
  }
};
