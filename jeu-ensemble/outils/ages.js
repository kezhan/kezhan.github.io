// Les cinq âges d'essai pour outils-jeux/ages.js : l'accueil, les places, un morceau commencé puis attendu, un essai et une histoire, avec le texte court jusqu'à 6 ans et le long ensuite.
'use strict';
module.exports = {
  pret: function () { return !!window.JeuEnsemble && !!JeuEnsemble.etat().ecran; },
  partie: async function (J, age) {
    var court = await J.eval(function () { return JeuEnsemble.etat().court; }); J.verifie(court === age < 7, 'texte ' + (court ? 'court' : 'long'));
    await J.controle('accueil'); await J.clic('#porte-jouer'); await J.controle('morceaux'); await J.clic('[data-air="hot_cross_buns"]'); await J.controle('places');
    J.verifie(await J.eval(function () { return document.querySelector('.siege [aria-pressed="true"]').dataset.niveau; }) === (court ? 'facile' : 'vrai'), 'la partie proposée suit l’âge');
    await J.clic('#partir'); await J.attendre(function () { return JeuEnsemble.etat().X.M && JeuEnsemble.etat().X.M.attente > 0; }, null, 'la musique attend l’enfant'); await J.controle('concert');
    await J.eval(function () { var X = JeuEnsemble.etat().X, a = X.M.attend(0), w = document.querySelectorAll('.touche'); w[w.length > 1 ? a.k : 0].dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, pointerId: 3 })); });
    J.verifie(await J.eval(function () { return JeuEnsemble.etat().X.M.sieges[0].i; }) === 1, 'la première note est prise');
    await J.clic('#maison'); await J.clic('#labo-la'); await J.attendre(function () { return JeuEnsemble.etat().etat === 'joue'; }, null, 'le la sonne'); await J.controle('labo'); await J.clic('#maison'); await J.clic('#histoire-canon'); await J.clic('.reponse[data-n="0"]'); await J.controle('histoire'); J.verifie(String(await J.dit()).length > 20, 'l’histoire est dite');
    await J.clic('#maison'); await J.clic('#porte-monde'); await J.controle('carte'); await J.clic('[data-lieu="chine"]'); await J.clic('[data-inst="erhu"]'); await J.controle('erhu'); J.verifie(await J.eval(function () { return document.querySelectorAll('.panneau dt').length; }) === (court ? 0 : 3), 'la fiche suit l’âge');
  }
};
