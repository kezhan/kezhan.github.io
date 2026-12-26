// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, les paliers ; à 9 et 12 ans, le plan à chiffres construit au doigt (après une erreur)
// et le volume de la boîte. Les dix défis en entier, à toutes les tailles : outils/jouer.js --age=9.
'use strict';
var vu = function (J) { return J.eval(function () { var o = function (s) { var e = document.querySelector('#panneau ' + s); return !e.hidden; }; return { serie: document.body.dataset.serie, facile: o('.plusFacile'), difficile: o('.plusDifficile') }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-3d-cubes'] || [0, 0])[1]; }); };
module.exports = {
  pret: function () { return !!window.__cubes && __cubes.monde.decorCharge !== undefined && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', tape = async function (s) { var b = await J.page.locator(s).first().boundingBox(); await J.page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
    var posee = function () { return J.attendre(function () { var v = __cubes.monde.vue; return Math.abs(v.dist - v.distC) < .05 && Math.abs(v.az - v.azC) < .004 && Math.abs(v.el - v.elC) < .004; }, null, 'la caméra', 60000); };
    await J.pause(900); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(1500); await posee(); await J.controle('défi 1');
    var c = await vu(J), x, y, z, plan, p, avant;
    J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu !== '9'), 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    avant = await avis(J); plan = await J.eval(function () { return __cubes.etat().defi.plan; });
    for (z = 0; z < 4; z++) for (x = 0; x < 4; x++) for (y = 0; y < +plan[z][x]; y++) {
      if (z === 3 && x === 3) { await tape('#verifier'); await J.pause(300); J.verifie(await J.eval(function () { return __cubes.etat().essais; }) === 1, 'l’erreur est vue'); await J.controle('erreur'); }
      p = await J.eval(function (a) { return __cubes.monde.ecranCase(a[0], a[1]); }, [x, z]); await J.page.touchscreen.tap(p.x, p.y); await J.pause(250);
      J.verifie(await J.eval(function (a) { return __cubes.monde.hauteurs()[a[1]][a[0]]; }, [x, z]) === y + 1, 'cube mal posé en ' + x + ',' + z);
    }
    await tape('#verifier'); await J.attendre(function () { return __cubes.etat().gagne && !document.querySelector('#suivant').hidden; }, null, 'le plan réussi', 60000); await J.controle('réussi'); J.verifie(await avis(J) !== avant, 'l’erreur change le niveau'); x = await avis(J);
    await tape('#suivant'); await J.pause(900); await posee(); await J.controle('boîte'); await tape('.rep[data-k="2"]'); await J.attendre(function () { return !document.querySelector('#suivant').hidden; }, null, 'la boîte pleine', 60000); y = await avis(J); J.verifie(y > x, 'la réussite du premier coup monte le niveau : ' + x + ' → ' + y); await J.controle('boîte pleine'); J.note('niveau ' + avant + ' → ' + x + ' → ' + y);
    await tape('#panneau .plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend : ' + JSON.stringify(c)); await tape('#panneau .plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9' && await J.eval(function () { return __cubes.etat().rang; }) === 2, 'on remonte, au défi 3');
  }
};
