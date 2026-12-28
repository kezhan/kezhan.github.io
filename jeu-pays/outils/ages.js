// Les cinq âges d'essai pour outils-jeux/ages.js : l'accueil, puis quatre pas du premier voyage (le drapeau, les deux pays, le temps, le tableau) joués en entier au niveau de l'enfant.
'use strict';
module.exports = {
  pret: function () { return !!window.Pays; },
  partie: async function (J, age) {
    await J.controle('accueil'); J.verifie(await J.eval(function () { return document.querySelectorAll('.enigme').length === 9 && document.querySelectorAll('.ici').length === 1 && !!document.querySelector('.planete.ici'); }), 'la carte brille, et neuf énigmes');
    J.verifie(await J.eval(function () { return !document.querySelector('.enigme:disabled'); }), 'rien n’est fermé'); await J.clic('.planete.ici'); const niv = await J.eval(function () { return Pays.etat().niv; }); J.note('niveau ' + niv); J.verifie(age <= 5 ? niv === 0 : age === 7 ? niv <= 1 : niv >= 1, age + ' ans : niveau ' + niv);
    for (const pas of [0, 1, 3, 6]) {
      await J.eval(function (i) { Pays.ouvrir('nl-lu', i); }, pas); const n = await J.eval(function () { return Pays.etat().n; });
      for (let k = 0; k < n; k++) {
        await J.controle('pas ' + (pas + 1) + ' étape ' + (k + 1)); J.verifie(String(await J.dit()).length > 10, 'la consigne est dite');
        for (let c = 0; c < 80; c++) {
          await J.attendre(function () { return !Pays.etat().occupe; }, null, 'la fin du mouvement', 15000); if (await J.eval(function () { return Pays.etat().passe; })) break;
          await J.eval(function () {
            var c = Pays.coup(); function touche(s, k) { var t = document.querySelector(s); if (t) t.dispatchEvent(new KeyboardEvent('keydown', { key: k, bubbles: true, cancelable: true })); }
            if (!c) return; if (c.p) { if (Pays.etat().main !== c.p) touche('[data-p="' + c.p + '"]', 'Enter'); touche('[data-z="' + c.z + '"]', 'Enter'); } else if (c.g) touche('[data-g="' + c.g + '"]', 'Enter'); else if (c.t) touche('[data-t="' + c.t + '"]', 'ArrowRight'); else { var b = document.querySelectorAll('#outils .gros')[c.b]; if (b) b.click(); }
          });
        }
        J.verifie(await J.eval(function () { return Pays.etat().passe; }), 'pas ' + (pas + 1) + ' étape ' + (k + 1) + ' : menée au bout'); await J.controle('pas ' + (pas + 1) + ' étape ' + (k + 1) + ', fin');
        if (k < n - 1) { await J.clic('.suite'); await J.attendre(function (k) { return Pays.etat().k === k; }, k + 1, 'l’étape suivante'); }
      }
      J.verifie(await J.eval(function (i) { return !!Pays.etat().faits['nl-lu-' + i]; }, pas), 'le pas ' + (pas + 1) + ' est gardé');
    }
  }
};
