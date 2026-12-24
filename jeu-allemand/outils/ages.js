// Les cinq âges d'essai pour outils-jeux/ages.js : la bonne série, la bonne gare de départ, puis de vraies gares avec des erreurs voulues.
'use strict';
var A = require('../donnees.js'), J0 = require('./jouer.js'); require('../petits.js'); require('../grands.js');
var ATTENDU = { 3: { serie: 3, gare: 0 }, 5: { serie: 4, gare: 1 }, 7: { serie: 7, gare: 0 }, 9: { serie: 9, gare: 0 }, 12: { serie: 9, gare: 6 } };
var JOUE = { 3: [0, 2, 5], 5: [1, 6], 7: [0, 1], 9: [0, 1, 2, 3], 12: [6, 4, 5, 7, 8] };
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); }
function mesure(J) { return J.eval(function () { var S = TrainAllemand.partie(); return { ecran: TrainAllemand.ecran(), t: S && (S.dec ? 'decouverte' + S.dec.n : S.q.type), k: S && S.k, passe: S && S.passe, emp: window.__emp(), verrou: S && S.verrou, enc: S && S.q && !!S.q.encore }; }); }
function crans(J) { return J.eval(function () { return (JSON.parse(localStorage.getItem('joueurs-crans-essai1') || '{}')['jeu-allemand'] || [0, 0]).slice(0, 2); }); }
async function gare(J, i, avecErreurs) {
  var tour = 0, vu = '', rate = {}, questions = {}, avant = (await crans(J))[1];
  await J.attendre(function () { return TrainAllemand.ecran() === 'jeu'; }, null, 'la gare ' + (i + 1));
  while (tour++ < 260) {
    var e = await mesure(J); if (e.ecran === 'arrivee') break; var ou = 'gare ' + (i + 1) + ' ' + e.k + ' ' + e.t; if (vu !== ou && !e.verrou) { vu = ou; await J.pause(500); await J.controle(ou); if (!/^dec/.test(e.t)) questions[e.k] = 1; if (!e.passe) { var dits = (await J.dit()).length; await tape(J, '#muri'); await J.pause(200); J.verifie((await J.dit()).length > dits, 'le hibou redit la consigne (' + e.t + ')'); } }
    var faux = avecErreurs && !/^dec/.test(e.t) && !e.passe && !rate[e.t], g = await J.eval(J0.geste, faux); if (faux && !g) { faux = false; g = await J.eval(J0.geste, false); } if (!g || g.rien) { await J.pause(60); continue; }
    if (e.passe) { await J.pause(200); await J.controle(ou + ' règle'); }
    await J.pause(420); await tape(J, g.t); try { await J.page.waitForFunction(function (x) { var S = TrainAllemand.partie(); return window.__emp() !== x && !(S && S.verrou && !S.passe) && !document.querySelector('.vole'); }, e.emp, { timeout: 9000, polling: 20 }); } catch (x) { throw new Error('ages.js bloqué ' + ou + ' ' + JSON.stringify(g)); }
    if (faux && !g.prep && !g.bon) { rate[e.t] = 1; var a = await J.eval(function () { var p = document.getElementById('panneau'); return !p.hidden && !p.classList.contains('bravo') ? p.textContent.trim() : ''; }); J.verifie(a.length > 15 && !/undefined/.test(a), 'une erreur est expliquée (' + e.t + ') : ' + a); await J.pause(300); await J.controle(ou + ' aide'); await J.pause(420); }
  }
  await J.attendre(function () { return TrainAllemand.ecran() === 'arrivee'; }, null, 'l’arrivée'); await J.pause(300); await J.controle('arrivée ' + (i + 1));
  return (await crans(J))[1] - avant - Object.keys(questions).length;
}
module.exports = {
  pret: function () { return !!window.TrainAllemand && !!document.querySelector('#vitrine svg'); },
  partie: async function (J, age) {
    var porte = age < 6 ? '#age4' : '#age7', v = ATTENDU[age], i, d; await J.eval('window.__emp = ' + J0.empreinte); await J.eval(function () { localStorage.setItem('joueurs-videos', 'non'); });      // la petite carte du cinéma recevrait les touchers de l'essai
    await J.controle('accueil'); await J.clic(porte); await J.pause(900); await J.controle('carte');
    var c = await J.eval(function () { return { serie: TrainAllemand.serie(), gare: +document.querySelector('.gare.ici').dataset.gare, autre: !document.querySelector('#autreSerie').hidden }; });
    J.verifie(c.serie === v.serie && c.gare === v.gare && c.autre === (age === 3 || age >= 9), age + ' ans : ' + JSON.stringify(c)); J.note('série ' + c.serie + ', gare ' + (c.gare + 1));
    if (age < 6) await J.attendre(function () { return __voix.dit.some(function (d) { return /Touche une gare/.test(d.texte); }); }, null, 'la carte se dit');
    if (c.autre) { await tape(J, '#autreSerie'); await J.pause(600); await J.controle('autre série'); J.verifie(await J.eval(function () { return TrainAllemand.serie(); }) === (age === 3 ? 4 : 7), 'on change de série'); await tape(J, '#autreSerie'); await J.pause(600); J.verifie(await J.eval(function () { return TrainAllemand.serie(); }) === v.serie, 'et on revient'); }
    for (i of JOUE[age]) { if (i === v.gare) await J.clic('[data-gare="' + i + '"]'); else await J.eval(function (x) { TrainAllemand.entre(x[0], x[1]); }, [v.serie, i]); d = await gare(J, i, true); J.verifie(d === 0, 'une réponse comptée par question, gare ' + (i + 1) + ' : écart ' + d); }
    i = JOUE[age][0]; if (age === 3 || age === 9) { d = (await crans(J))[1]; await J.eval(function (x) { TrainAllemand.entre(x[0], x[1]); }, [v.serie, i]); await gare(J, i, false); J.verifie((await crans(J))[1] === d, 'une gare déjà réussie ne compte plus'); }
    await J.clic('[data-v="route"]'); await J.pause(2500); await J.controle('carte après'); await J.clic('#dico'); await J.pause(300); await J.controle('dictionnaire');
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); var f = await J.eval(function (a) { return Object.keys(TrainAllemand.etat().fait[a]).sort().join(); }, v.serie); J.verifie(f === JOUE[age].map(function (k) { return A.GARES[v.serie][k].id; }).sort().join(), 'après rechargement, les gares réussies sont là : ' + f);
  }
};
