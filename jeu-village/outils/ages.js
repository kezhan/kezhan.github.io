// Les cinq âges d'essai pour outils-jeux/ages.js : la carte qui brille suit l'âge, les quantités aussi ; une situation jouée jusqu'au premier geste.
'use strict';
const S = require('./solution.js'), V = require('../situations.js');
module.exports = {
  pret: function () { return !!window.Decide; },
  partie: async function (J, age) {
    const c = await J.eval(function () { var q = Decide.conseil(); return { id: q.id, niv: q.niv }; }); J.note('proposé : ' + c.id); J.verifie(age <= 5 ? c.niv <= 5 : age <= 7 ? c.niv >= 4 && c.niv <= 7 : c.niv >= 7, age + ' ans : « ' + c.id + ' » proposé');
    await J.controle('accueil'); J.verifie(await J.eval(function () { return document.querySelectorAll('.carte.ici').length; }) === 1, 'une seule carte brille'); await J.clic('.carte.ici'); await J.controle('première question'); J.verifie(String(await J.dit()).length > 20, 'la question est dite');
    if (await J.eval(function () { return !!document.querySelector('.parier'); })) await J.clic('.parier'); await J.attendre(function () { var e = Decide.etat(); return !e.verrou && !e.occupe; }, null, 'la suite'); await J.controle('premier geste');
    J.verifie(await J.eval(function () { return Decide.etat().petit; }) === (age <= 5), 'la marche ★ est proposée aux plus petits'); if (age <= 5) await J.eval(function () { document.querySelector('#etoile').click(); });
    await J.eval(function () { Decide.ouvrir('bonne'); }); J.verifie(await J.eval(function () { return Decide.etat().e.l.length; }) === (age <= 5 ? 4 : 6), 'moins de cartes pour les petits'); await J.clic('.parier'); await J.attendre(function () { return !Decide.etat().verrou; }, null, 'le tri');
    for (let i = 0; i < 12; i++) { const e = await J.eval(function () { return JSON.parse(JSON.stringify(Decide.etat())); }); if (e.k !== 1) break; const g = S.coup(V.un('bonne'), e.e); await J.eval(function (g) { document.querySelector('[data-z="' + g.z + '"]').dispatchEvent(new MouseEvent('click', { bubbles: true })); }, g); }
    await J.clic('.reponse[data-n="0"]'); await J.attendre(function () { return Decide.etat().fin; }, null, 'la fin', 15000); await J.controle('la fin');
    J.verifie(await J.eval(function () { return !document.querySelector('.methode'); }) === (age <= 5), 'l’astuce est nommée aux plus grands seulement');
  }
};
