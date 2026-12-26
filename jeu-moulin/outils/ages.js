// Les cinq âges d'essai pour outils-jeux/ages.js : la série proposée, et les niveaux déjà sus ; à 9 ans, un sac est moulu en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-moulin'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, sacs: document.querySelectorAll('.sac').length, niveau: (/Niveau (\d)/.exec(document.querySelector('.sac').getAttribute('aria-label')) || [])[1], facile: !!document.querySelector('#plusFacile'), difficile: !!document.querySelector('#plusDifficile') }; }); };
module.exports = {
  pret: function () { return !!window.Moulin && !!window.MOULIN_DONNEES.activites[9] && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('carte');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.sacs + ' sacs, on commence au niveau ' + c.niveau);
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J); await clic('.sac[data-id="homo"]'); await J.pause(700);
    for (var t = 0, faute = false; t < 30; t++) {
      var e = await J.eval(function () { var m = Moulin.encours; if (m && !m.q) m = null; return { fin: !document.querySelector('#fin').hidden, gagne: m && m.gagne, bon: m && m.q.choix.indexOf(m.q.bon), n: m && m.q.choix.length }; });
      if (e.fin) break;
      if (e.n === null) { await J.pause(300); continue; }
      if (e.gagne) { await J.pause(500); await J.controle('règle'); await clic('#continuer'); await J.pause(500); continue; }
      if (!faute) { faute = true; await clic('.tuile[data-i="' + (e.bon ? 0 : 1) + '"]'); await J.pause(900); await J.controle('indice'); }
      await clic('.tuile[data-i="' + e.bon + '"]'); await J.pause(400);
    }
    await J.pause(1200); await J.controle('pain cuit'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 sac');
  }
};
