// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les missions proposées ; à 9 ans, « Le cœur et le souffle » est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-sante'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () {
  return { serie: document.body.dataset.serie, libres: document.querySelectorAll('.mission:not(:disabled)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
// la bonne réponse du moment (ou une mauvaise)
var cible = function (J, k, faux) { return J.eval(function (q) {
  var m = Missions.M[9][0].manches[q.k], net = function (s) { return s.replace(/\s+/g, ' ').trim(); }, r = null;
  if (m.t === 'ordre') { var p = document.querySelectorAll('.carte.pose').length; return p < m.cartes.length ? '.carte[data-k="' + p + '"]' : null; }
  if (m.t === 'tri') { var f = document.querySelector('.fiche .mot'); if (!f) return null; var it = m.items.filter(function (x) { return net(x.mot) === net(f.textContent); })[0]; return '.bac[data-id="' + it.bac + '"]'; }
  document.querySelectorAll('.option').forEach(function (b) { var o = m.options.filter(function (x) { return net(x.mot) === net(b.querySelector('.mot').textContent); })[0]; if (!b.disabled && !!o.ok !== q.faux) r = '.option[data-k="' + b.dataset.k + '"]'; });
  return r;
}, { k: k, faux: !!faux }); };
module.exports = {
  pret: function () { return !!window.Missions && !!Missions.M[9] && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    await J.pause(500); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(800); await J.controle('missions');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' missions ouvertes');
    if (voulu !== '9') return;
    await J.clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await J.clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J), n = await J.eval(function () { return Missions.M[9][0].manches.length; }); await J.page.click('.mission[data-k="0"]', { force: true }); await J.pause(1000);
    for (var k = 0; k <= n; k++) {   // l'étape ratée revient à la fin : une étape de plus
      if (!k) { await J.page.click(await cible(J, k, true), { force: true }); await J.pause(900); await J.controle('aide'); }
      for (var t = 0; t < 8; t++) { var s = await cible(J, k % n); if (!s || await J.eval(function () { return !document.querySelector('#continuer').hidden && document.querySelector('#continuer').offsetWidth > 0; })) break; await J.page.click(s, { force: true }); await J.pause(700); }
      await J.pause(900); await J.controle('manche ' + (k + 1) + ' réussie'); await J.page.click('#continuer', { force: true }); await J.pause(1000);
    }
    await J.controle('mission réussie'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 mission');
  }
};
