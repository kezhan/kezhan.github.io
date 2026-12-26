// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, l'escalier ; à 9 ans, deux épreuves avec une erreur voulue ; à 12 ans, les huit.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-olympiades'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.getAttribute('data-serie'), facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
var etat = function (J) { return J.eval(function () { var j = Olympiades.jeu; return { ecran: document.body.dataset.ecran, i: j.i, k: j.k, n: j.m && j.m.manches.length, gagnee: j.gagnee, erreurs: j.erreurs, sol: j.d && j.S !== undefined ? Olympiades.solution() : null }; }); };
module.exports = {
  requete: 'presse',
  pret: function () { return !!window.Olympiades && !!Olympiades.MISSIONS[9] && Olympiades.MISSIONS[9].length === 8 && !!Olympiades.jeu && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('#age' + porte); await J.pause(600); await J.controle('stade');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await J.page.click('#plusFacile'); await J.pause(400); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.page.click('#plusDifficile'); await J.pause(400); J.verifie((await vu(J)).serie === '9', 'on remonte');
    var n = age > 9 ? 8 : 2, avant = await avis(J); await clic('.mission.prochain');
    for (var k = 0; k < n; k++) {
      for (var i = 0, total = 9; i < total; i++) {
        await J.attendre(function (o) { var j = Olympiades.jeu; return document.body.dataset.ecran === 'jeu' && j.k === o[0] && j.i === o[1] && !j.gagnee && j.d; }, [k, i], 'manche ' + (k + 1) + '.' + (i + 1)); var e = await etat(J), nom = (k + 1) + '-' + (i + 1); total = e.n; await J.pause(300); await J.controle(nom);
        var s = e.sol;
        if (s && s.sorte === 'choix') {
          if (age === 9 || i === 2) { await clic('.option[data-k="' + s.faux[0] + '"]'); await J.pause(300); await J.controle(nom + ' aide'); J.verifie((await etat(J)).erreurs > 0, nom + ' : erreur non comptée'); }
          await clic('.option[data-k="' + s.bon[0] + '"]');
        } else if (s && s.sorte === 'ordre') { for (var id of s.bon) { await clic('.pioche .carte[data-id="' + id + '"]'); await J.pause(150); } }
        else { // l'adresse : le bouton, au bon moment, lu dans la page
          await J.eval(function () { return new Promise(function (fini) { var t = setInterval(function () { var s = Olympiades.solution(), j = Olympiades.jeu; if (j.gagnee) { clearInterval(t); fini(); return; } if (s && s.bon === true || s && s.pret === true) { var b = document.querySelector('#bas .action'); b.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true })); } }, 4); setTimeout(function () { clearInterval(t); fini(); }, 9000); }); });
        }
        await J.attendre(function () { return Olympiades.jeu.gagnee; }, null, nom + ' gagnée'); await J.pause(200); await J.controle(nom + ' juste'); await clic('#suite');
      }
      await J.attendre(function () { return document.body.dataset.ecran === 'fete'; }, null, 'la fête ' + (k + 1)); await J.pause(700); await J.controle('fete ' + (k + 1)); if (k % 3 === 2) J.verifie(await J.page.locator('.cadeau').count() === 1, 'pas de paquet après ' + (k + 1) + ' épreuves');
      if (k < n - 1) await clic('#suivant');
    }
    var v = await avis(J) - avant; J.verifie(v === n, v + ' avis au moteur pour ' + n + ' épreuves'); J.note(n + ' épreuves'); await clic('#versStade'); await J.pause(500); await J.controle('stade fini');
  }
};
