// Les cinq âges d'essai pour outils-jeux/ages.js : la série et les missions ouvertes ; à 9 ans, « S'arrêter à temps » est jouée avec une erreur voulue ;
// à 12 ans, les neuf missions de la série difficile sont jouées, avec une erreur à chaque premier tour.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-route'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, libres: document.querySelectorAll('.mission:not(:disabled)').length, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
async function mission(J, i, id) {
  var clic = function (s) { return J.page.click(s, { force: true }); };
  await clic('.mission[data-i="' + i + '"]'); await J.pause(900);
  var n = 0, fautes = 0, rien = 0;
  while (rien < 80) {
    var e = await J.eval(function () { return { ecran: document.body.dataset.ecran, voile: !document.querySelector('#voile').hidden, suite: !!document.querySelector('#actions .act'), t: Grands.tour() }; });
    if (e.ecran === 'bravo') break;
    if (e.voile) { await J.pause(2000); await J.controle(id + ' aide ' + n); await clic('#agentOk'); await J.pause(2000); continue; }
    if (e.suite) { await J.pause(2000); await J.controle(id + ' ' + n + ' fini'); await clic('#actions .act'); await J.pause(900); n++; rien = 0; continue; }
    if (!e.t) { rien++; await J.pause(300); continue; }
    await J.pause(2000); if (!fautes || n < 6) await J.controle(id + ' ' + n);
    var rate = !fautes; if (rate) fautes++;
    if (e.t.t === 'calcul') { for (var c of String(e.t.bon + (rate ? 1 : 0)).split('').concat('ok')) await clic('.clavier [data-k="' + c + '"]'); }
    else if (e.t.t === 'choix') { var k = e.t.rep.findIndex(function (r) { return !r[1] !== rate; }); await clic('.reponses [data-k="' + k + '"]'); }
    else for (var b of rate ? [e.t.ordre[1]] : e.t.ordre) await clic('.vh[data-k="' + b + '"]');
    await J.pause(600);
  }
  await J.pause(700); await J.controle(id + ' bravo');
  J.verifie(await J.eval(function () { return document.querySelector('#bravo').dataset.etoiles; }) === '2', id + ' : une faute doit laisser deux étoiles');
}
module.exports = {
  mission: mission,
  pret: function () { return !!window.Jeu && !!window.Grands && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(900); await J.controle('missions');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie + ', ' + c.libres + ' missions ouvertes');
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(700); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await J.controle('série 7'); await clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    var avant = await avis(J), ids = await J.eval(function () { return Grands.MISSIONS.map(function (m) { return m.id; }); });
    for (var i = 0; i < (age === 9 ? 1 : ids.length); i++) { await mission(J, i, ids[i]); await clic('#maison'); await J.pause(700); }
    var v = await avis(J) - avant; J.verifie(v === i, v + ' avis au moteur pour ' + i + ' missions');
  }
};
