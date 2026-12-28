// Pour outils-jeux/ages.js : le cahier s'ouvre, une ligne se joue avec une erreur voulue, les étoiles et les avis au moteur suivent.
'use strict';
module.exports = {
  pret: function () { return !!window.Cahier; },
  partie: async function (J, age) {
    void age; await J.controle('cahier'); var avis = function () { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-programme'] || [0, 0])[1]; }); }, pts = function () { return J.eval(function () { return Joueurs.compte(Joueurs.actif().id).solde; }); }, a0 = await avis(), p0 = await pts();
    await J.clic('[data-classe="fr-cp-maths"]');      // le cahier s'ouvre à la page qui va à l'enfant : ici, on choisit le CP
    await J.eval(function () { Cahier.commencer(Cahier.lignes().filter(function (l) { return l.id === 'pm2'; })[0].cle); });
    var main = 0; for (var k = 0; k < 5; k++) {
      await J.attendre(function (n) { return Cahier.etat().pret && Cahier.etat().k === n; }, k, 'la question ' + (k + 1)); await J.controle('question ' + (k + 1)); if (await J.eval(function () { return !!document.querySelector('.main .auclavier'); })) { main++; await J.clic('.main .auclavier'); await J.controle('au clavier'); }      // une question par feuille s'écrit à la main : ici, l'enfant préfère le clavier (a-la-main.js écrit pour de bon)
      var bon = await J.eval(function () { return Cahier.question().bon; });
      if (!k) { await J.clic('[data-t="0"]'); await J.clic('#ok'); await J.pause(200); J.verifie(await J.eval(function () { return !document.querySelector('#aide').hidden && Cahier.etat().k === 0; }), 'une erreur est expliquée'); await J.controle('aide'); }
      for (var c of String(bon)) await J.clic('[data-t="' + c + '"]'); await J.clic('#ok'); await J.attendre(function () { return Cahier.etat().pret && !!document.querySelector('#continuer'); }, null, 'Continuer'); await J.controle('réponse ' + (k + 1)); await J.clic('#continuer');
    }
    J.verifie(main === 1, 'une question à écrire à la main dans la feuille : ' + main); await J.pause(400); await J.controle('bilan'); J.verifie(await J.eval(function () { return Cahier.memo.faits['fr-cp-maths/pm2'] === 2; }), 'deux étoiles avec une erreur'); J.verifie(await avis() - a0 === 5, 'cinq avis au moteur : ' + (await avis() - a0)); J.verifie(await pts() > p0, 'des points gagnés : ' + (await pts() - p0)); J.note('+' + (await pts() - p0) + ' points');
    await J.clic('#suivante'); await J.pause(400); await J.controle('ligne suivante'); await J.clic('#maison'); await J.pause(300); J.verifie(await J.eval(function () { return document.querySelectorAll('.ligne.faite').length === 1; }), 'la ligne est cochée'); await J.controle('cahier après');
  }
};
