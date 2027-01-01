// Les âges d'essai pour outils-jeux/ages.js : la porte mène à la marche du niveau, la première mission se montre, et l'on peut toujours prendre une marche plus basse ou plus haute sur le plan.
'use strict';
const M = require('../marches.js');
module.exports = {
  pret: function () { return !!window.Horloge; },
  partie: async function (J, age) {
    const attendue = M.marche0(age <= 5 ? 4 : 7, age, function () { return false; });
    await J.controle('accueil'); await J.clic('.age:visible'); await J.attendre(function () { return Horloge.etat().mission; }, null, 'la première mission');
    const e = await J.eval(function () { return Horloge.etat().etape; }); J.note('marche ' + M.MARCHES.indexOf(e)); J.verifie(e === attendue, age + ' ans : la marche ' + M.MARCHES.indexOf(e) + ' au lieu de ' + M.MARCHES.indexOf(attendue));
    await J.pause(600); await J.controle('première mission'); J.verifie(String(await J.dit()).length > 20, 'la consigne est dite');
    if (e === 4) J.verifie(await J.eval(function () { return !/\d/.test(document.querySelector('#titre').textContent + document.querySelector('#consigne').textContent); }), 'aucun nombre à la marche ★');
    await J.clic('#maison'); await J.eval(function () { window.PLAN_DIRECT = false; }); await J.clic('.age:visible'); await J.attendre(function () { var p = document.getElementById('plan-jeu'); return p && p.shadowRoot && p.shadowRoot.querySelectorAll('.s button').length === 6; }, null, 'les six marches sur le plan');
    J.verifie(await J.eval(function () { return document.getElementById('plan-jeu').shadowRoot.querySelectorAll('button:disabled').length; }) === 0, 'toutes les marches sont ouvertes'); await J.controle('le plan');
  }
};
