// Les cinq âges d'essai pour outils-jeux/ages.js : le même chemin, plus court et modèle sous les yeux pour les petits, de mémoire et avec les accents pour les grands.
'use strict';
const P = require('../points.js');
module.exports = {
  pret: function () { return !!window.Braille; },
  partie: async function (J, age) {
    const etat = () => J.eval(function () { return JSON.parse(JSON.stringify(Braille.etat())); }); await J.controle('accueil'); await J.clic('[data-va="poser"]'); let e = await etat(); J.verifie(age <= 5 ? e.n === 5 : e.n > 4, e.n + ' pas'); J.verifie(/Trouve trois/.test(await J.dit()), 'la consigne est dite');
    for (const c of 'abc') { e = await etat(); for (let q = 1; q < 7; q++) if (e.leves.includes(q) !== P.points(c).includes(q)) await J.clic('.cellule [data-p="' + q + '"]'); e = await etat(); } J.verifie(e.fini, 'trois lettres'); await J.controle('trois lettres'); await J.clic('#bas .fort'); e = await etat(); J.verifie(e.pas.modele === (age >= 9 ? 2 : 1), age + ' ans : le modèle ' + e.pas.modele); await J.controle('une lettre');
    await J.eval(function () { Braille.ouvrir('lire'); }); e = await etat(); const m = e.n; await J.controle('au doigt'); await J.eval(function () { Braille.ouvrir('regle'); }); e = await etat(); J.verifie(age <= 5 ? e.n === 4 : e.n >= 7, 'la règle : ' + e.n + ' pas'); J.note(m + ' lectures'); await J.controle('la règle');
  }
};
