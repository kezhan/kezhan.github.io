// Les cinq âges d'essai pour outils-jeux/ages.js : la série et la mission proposées, puis des missions entières avec des erreurs voulues, et la voix de qui ne lit pas encore.
'use strict';
var fs = require('fs'), path = require('path'), vm = require('vm'), f = { window: {}, document: {} };
['donnees.js', 'petits.js', 'grands.js'].forEach(function (n) { vm.runInNewContext(fs.readFileSync(path.join(__dirname, '..', n), 'utf8'), f); });
var H = f.window.Histoire;
var tape = async function (J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(80); };
var niveau = function (J) { return J.eval(function () { return Joueurs.crans(Joueurs.actif().id).g['jeu-histoire'] || [0, 0]; }); };
var nu = function (t) { return t.replace(/<[^>]+>/g, '').replace(/\u00a0/g, ' ').trim(); };
async function suite(J) { await J.attendre(function () { return !!document.querySelector('.aide.visible #aide-suite') || !document.querySelector('#fin').hidden; }, null, 'le bouton de suite'); await J.pause(350); if (await J.eval(function () { return !!document.querySelector('.aide.visible #aide-suite'); })) await J.eval(function () { var b = document.querySelector('.aide.visible #aide-suite'); if (b) b.click(); }); await J.pause(150); }
async function lit(J, cherche, quoi) { await J.attendre(function (t) { return __voix.dit.some(function (d) { return d.texte.indexOf(t) >= 0; }); }, cherche, quoi, 30000); }
async function jouer(J, m, erreurs) {
  await J.attendre(function (t) { return document.body.dataset.ecran === 'jeu' && document.querySelector('#voyage').hidden && document.querySelector('#barre-centre').textContent.indexOf(t) >= 0; }, m.titre, m.titre); await J.pause(700); await J.controle(m.id);
  var nb = m.type === 'reperes' ? 1 : m.n || (m.questions || m.manches || m.etapes).length, k, x, avant = await niveau(J);
  if (m.type === 'reperes') {
    var pose = async function (id, j) { await tape(J, '#pioche .carte[data-id="' + id + '"]'); await tape(J, '.case[data-j="' + j + '"]'); };
    if (erreurs) { await pose(m.cartes[0], m.cartes.length - 1); await J.controle(m.id + ' aide'); await tape(J, '#pioche .carte.choisie'); }
    for (k = 0; k < m.cartes.length; k++) await pose(m.cartes[k], k);
    await J.controle(m.id + ' fini'); await suite(J);
  } else if (m.type === 'intrus') {
    for (k = 0; k < nb; k++) {
      x = await J.eval(function (l) { return [].map.call(document.querySelectorAll('.objet'), function (o) { return o.dataset.id; }).filter(function (i) { return l.indexOf(i) >= 0; })[0]; }, m.manches.map(function (z) { return z.intrus; }));
      await J.eval(function (id) { document.querySelector('.objet[data-id="' + id + '"]').dispatchEvent(new MouseEvent('click', { bubbles: true })); }, x); await J.pause(300);
      var z = m.manches.filter(function (y) { return y.intrus === x; })[0], bonne = z.raisons.filter(function (y) { return y.ok; })[0].t; await J.controle(m.id + ' raisons ' + (k + 1));
      await J.eval(function (t) { [].filter.call(document.querySelectorAll('.raison'), function (b) { return b.textContent === t; })[0].click(); }, bonne); await suite(J);
    }
  } else for (k = 0; k < nb; k++) {
    var q = await J.eval(function () { return { q: document.querySelector('.question-vie').textContent, r: [].map.call(document.querySelectorAll('#tableau .carte'), function (b) { return b.dataset.id || b.textContent; }) }; });
    x = m.questions.filter(function (y) { return nu(y.q) === q.q.replace(/\u00a0/g, ' ').trim(); })[0]; J.verifie(!!x, 'question inconnue : ' + q.q); if (!x) return;
    var bon = function (r) { return x.bon ? r === x.bon : x.choix.some(function (c) { return c.ok && nu(c.t).toLowerCase() === r.replace(/\u00a0/g, ' ').toLowerCase(); }); }, i = q.r.findIndex(bon), faux = q.r.findIndex(function (r) { return !bon(r); });
    J.verifie(q.r.filter(bon).length === 1, 'une bonne réponse et une seule : ' + q.q);
    if (J.parle) await lit(J, nu(x.q).slice(0, 12), 'la question est dite');
    if (erreurs && k % 2 === 0) { await J.page.locator('#tableau .carte').nth(faux).tap({ force: true }); await J.pause(200); J.verifie(await J.eval(function () { return document.querySelector('.aide.visible.astuce .aide-texte').textContent.length > 15; }), 'une erreur est expliquée'); await J.controle(m.id + ' aide ' + (k + 1)); }
    await J.page.locator('#tableau .carte').nth(i).tap({ force: true }); await J.pause(150); await J.controle(m.id + ' juste ' + (k + 1)); await suite(J);
  }
  await J.attendre(function () { return !document.querySelector('#fin').hidden; }, null, 'la fin de ' + m.id); await J.pause(900); await J.controle(m.id + ' fin');
  var apres = await niveau(J); J.verifie(apres[1] - avant[1] === nb, m.id + ' : ' + (apres[1] - avant[1]) + ' avis au moteur pour ' + nb + ' question(s)'); return apres;
}
module.exports = {
  pret: function () { return !!window.Histoire && !!document.querySelector('#vedette svg') && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var serie = { 3: 3, 5: 4, 7: 7, 9: 9, 12: 9 }[age], M = H.MISSIONS[serie], depart = { 3: 0, 5: 1, 7: 1, 9: 0, 12: 8 }[age], porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', c, n;
    await J.controle('accueil'); await J.clic(porte); await J.pause(500); await J.controle('machine');
    c = await J.eval(function () { return { serie: document.body.dataset.serie, p: document.querySelector('.pastille.prochaine').dataset.mission, n: document.querySelectorAll('.pastille.prochaine').length, avant: !document.querySelector('#serie-avant').hidden, active: document.querySelectorAll('.epoque.active').length }; });
    J.verifie(+c.serie === serie && c.p === M[depart].id && c.n === 1 && c.active === 1 && c.avant === (serie !== 3), 'départ à ' + age + ' ans : ' + JSON.stringify(c)); J.note('série ' + c.serie + ', mission ' + c.p);
    if (serie === 4) { await J.clic('.pastille.prochaine'); await J.attendre(function () { return document.body.dataset.ecran === 'jeu' && document.querySelector('#voyage').hidden; }, null, 'la mission'); await J.pause(400); await J.controle('mission'); await J.clic('#btn-machine'); await J.pause(300); await J.clic('#serie-avant'); await J.pause(300); J.verifie(await J.eval(function () { return document.body.dataset.serie; }) === '3', 'les missions plus faciles s’ouvrent'); await J.controle('plus facile'); return; }
    if (serie === 9) { await J.clic('#serie-avant'); await J.pause(300); await J.controle('série d’avant'); J.verifie(await J.eval(function () { return document.body.dataset.serie; }) === '7', 'on peut revenir à la série d’avant'); await J.clic('#serie-apres'); await J.pause(300); }
    var plan = age === 3 ? M : age === 7 ? M.slice(1, 3) : age === 9 ? M.slice(0, 6) : M.slice(6);
    for (var m of plan) { await J.clic('.pastille[data-mission="' + m.id + '"]'); await jouer(J, m, plan.indexOf(m) % 2 === 0); await J.eval(function () { document.querySelector('#btn-machine').click(); }); await J.pause(200); }
    await J.controle('après'); await J.clic('#btn-carnet'); await J.pause(300); await J.controle('carnet'); await J.clic('#carnet-fermer');
    // une mission déjà réussie ne compte plus
    n = await niveau(J); if (serie !== 7) { await J.clic('.pastille[data-mission="' + plan[1].id + '"]').catch(function () {}); }
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(400);
    J.verifie(await J.eval(function (s) { return document.body.dataset.serie !== s || document.querySelectorAll('.pastille.faite').length; }, String(serie)) === plan.length || age === 3 || age === 7, 'après rechargement, les réussites sont là'); J.verifie((await niveau(J))[1] === n[1], 'rien n’est compté deux fois');
    if (age === 3) J.verifie(await J.eval(function () { return document.body.dataset.serie; }) === '4', 'toutes les petites missions finies : la série suivante s’ouvre');
    // cinq ans d'âge, mais un très bon niveau : les questions et les réponses s'écoutent
    if (age === 9) {
      await J.eval(function () { var d = JSON.parse(localStorage.getItem('joueurs-v1')); d.liste[0].age = '5'; localStorage.setItem('joueurs-v1', JSON.stringify(d)); var s = JSON.parse(localStorage.getItem('jeu-histoire-v1')); s.fait[9] = {}; localStorage.setItem('jeu-histoire-v1', JSON.stringify(s)); var k = 'joueurs-crans-essai1', x = JSON.parse(localStorage.getItem(k)); x['jeu-histoire'] = [10.2, 40, 0, '7']; localStorage.setItem(k, JSON.stringify(x)); });
      await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(400); J.verifie(await J.eval(function () { return document.body.dataset.serie; }) === '9', 'à 5 ans avec un très bon niveau, les grandes missions');
      await J.clic('.pastille[data-mission="p2"]'); await lit(J, 'Couche 1', 'le document est lu'); await J.attendre(function () { return !!document.querySelector('.reponse.lue'); }, null, 'une réponse s’éclaire pendant la lecture', 60000); await J.controle('lecture'); J.note('lecture à voix haute');
    }
  }
};
