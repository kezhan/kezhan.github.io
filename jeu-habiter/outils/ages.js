// Les cinq âges d'essai pour outils-jeux/ages.js : la carte qui brille suit l'âge, les quantités aussi ; une situation jouée jusqu'au premier geste.
'use strict';
const S = require('./solution.js'), V = require('../situations.js');
module.exports = {
  pret: function () { return !!window.Habiter; },
  partie: async function (J, age) {
    const c = await J.eval(function () { var q = Habiter.conseil(); return { id: q.id, niv: q.niv }; }); J.note('proposé : ' + c.id); J.verifie(age <= 5 ? c.niv <= 5 : age <= 7 ? c.niv >= 4 && c.niv <= 7 : c.niv >= 7, age + ' ans : « ' + c.id + ' » proposé');
    await J.controle('accueil'); J.verifie(await J.eval(function () { return document.querySelectorAll('.carte.ici').length; }) === 1, 'une seule carte brille'); await J.clic('.carte.ici'); await J.controle('première question'); J.verifie(String(await J.dit()).length > 20, 'la question est dite');
    if (await J.eval(function () { return !!document.querySelector('.parier'); })) await J.clic('.parier'); await J.attendre(function () { var e = Habiter.etat(); return !e.verrou && !e.occupe; }, null, 'la suite'); await J.controle('premier geste');
    J.verifie(await J.eval(function () { return Habiter.etat().petit; }) === (age <= 5), 'la marche ★ est proposée aux plus petits'); if (age <= 5) await J.eval(function () { document.querySelector('#etoile').click(); });
    await J.eval(function () { Habiter.ouvrir('quatre'); }); await J.clic('.parier'); await J.attendre(function () { return !Habiter.etat().verrou; }, null, 'les quatre exemples'); for (let i = 0; i < 4; i++) await J.eval(function (i) { document.querySelectorAll('#outils .gros')[i].click(); }, i);
    await J.attendre(function () { return Habiter.etat().k === 2 && !Habiter.etat().verrou; }, null, 'le tri'); J.verifie(await J.eval(function () { return Habiter.etat().e.l.length; }) === (age <= 5 ? 6 : 8), 'moins de cartes pour les petits');
    for (let i = 0; i < 12; i++) { const e = await J.eval(function () { return JSON.parse(JSON.stringify(Habiter.etat())); }); if (e.k !== 2) break; const g = S.coup(V.un('quatre'), e.e); await J.eval(function (g) { document.querySelector('[data-z="' + g.z + '"]').dispatchEvent(new MouseEvent('click', { bubbles: true })); }, g); }
    await J.clic('.reponse[data-n="0"]'); await J.attendre(function () { return Habiter.etat().k === 4 && !Habiter.etat().verrou; }, null, 'la dernière question'); await J.clic('.parier'); await J.attendre(function () { return Habiter.etat().fin; }, null, 'la fin', 15000); await J.controle('la fin');
    J.verifie(await J.eval(function () { return !document.querySelector('.methode'); }) === (age <= 5), 'l’astuce est nommée aux plus grands seulement');
  }
};
