// Les cinq âges d'essai pour outils-jeux/ages.js : la carte qui brille suit l'âge, les boutons aussi ; la main de l'eau jouée en entier.
'use strict';
const S = require('./solution.js'), V = require('../situations.js');
module.exports = {
  pret: function () { return !!window.Baignade; },
  partie: async function (J, age) {
    const c = await J.eval(function () { var q = Baignade.conseil(); return { id: q.id, niv: q.niv }; }); J.note('proposé : ' + c.id); J.verifie(age <= 5 ? c.niv <= 5 : age <= 7 ? c.niv >= 3 && c.niv <= 7 : c.niv >= 6, age + ' ans : « ' + c.id + ' » proposé');
    await J.controle('accueil'); J.verifie(await J.eval(function () { return document.querySelectorAll('.carte.ici').length; }) === 1, 'une seule carte brille'); J.verifie(await J.eval(function () { return /adulte/.test(document.querySelector('.toujours').textContent); }), 'l’adulte est nommé dès l’accueil');
    await J.clic('.carte.ici'); await J.controle('première question'); J.verifie(String(await J.dit()).length > 20, 'la question est dite');
    if (await J.eval(function () { return !!document.querySelector('.parier'); })) await J.clic('.parier'); await J.attendre(function () { var e = Baignade.etat(); return !e.verrou && !e.occupe; }, null, 'la suite'); await J.controle('premier geste');
    await J.eval(function () { Baignade.ouvrir('main'); }); await J.clic('.parier'); await J.attendre(function () { var e = Baignade.etat(); return e.k === 1 && !e.verrou; }, null, 'les cinq doigts');
    for (let i = 0; i < 8; i++) { const e = await J.eval(function () { return JSON.parse(JSON.stringify(Baignade.etat())); }); if (e.k !== 1 || e.e.i >= 5) break; const g = S.coup(V.un('main'), e.e); await J.eval(function (g) { ['[data-p="' + g.p + '"]', '[data-z="' + g.z + '"]'].forEach(function (q) { var t = document.querySelector(q); if (t) t.dispatchEvent(new KeyboardEvent('keydown', { key: 'Enter', bubbles: true, cancelable: true })); }); }, g); }
    await J.attendre(function () { return Baignade.etat().k === 2 && !Baignade.etat().verrou; }, null, 'la dernière question'); await J.clic('.reponse[data-n="0"]'); await J.attendre(function () { return Baignade.etat().fin; }, null, 'la fin', 15000); await J.controle('la fin');
    J.verifie(await J.eval(function () { return /adulte/.test(document.querySelector('#feuille .toujours').textContent); }), 'la règle de l’adulte est redite à la fin');
  }
};
