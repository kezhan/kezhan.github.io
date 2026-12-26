// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, l'escalier ; à 9 ans, deux enquêtes avec une erreur voulue ; à 12 ans, les huit.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-foret'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.getAttribute('data-serie'), facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
var etat = function (J) { return J.eval(function () { return __foret.etat(); }); };
module.exports = {
  pret: function () { return !!window.Grands && !!window.__foret && !!Foret.ENQUETES[9] && !!document.documentElement.getAttribute('data-palier'); },
  jouerGrand: async function (J, nom, faute) {
    var k = 0, e;
    for (;;) {
      await J.attendre(function (k) { var s = __foret.etat(); return s.fin || s.essai.etape === 'grand' && s.essai.i === k && !s.essai.fini; }, k, nom + ' étape ' + k); e = (await etat(J)); if (e.fin) break; e = e.essai;
      if (!faute || k < 9) await J.controle(nom + ' ' + (k + 1));
      if (e.r === 'choix') {
        var clic = async function (juste) { await J.eval(function (o) { var b = [].slice.call(document.querySelectorAll('.rep9')).filter(function (x) { return !x.disabled && (x.textContent.replace(/\u00a0/g, ' ') === o.bon.replace(/\u00a0/g, ' ')) === o.juste; })[0]; b.click(); }, { bon: e.bon, juste: juste }); };
        if (faute) { await clic(false); await J.pause(300); await J.controle(nom + ' ' + (k + 1) + ' aide'); await J.pause(1200); } await clic(true);
      } else {
        var noeud = function (x) { return J.page.click('.noeud[data-n="' + x + '"]', { force: true }); };
        if (faute) { var faux = await J.eval(function (b) { return [].slice.call(document.querySelectorAll('.noeud:not([disabled])')).map(function (x) { return x.dataset.n; }).filter(function (x) { return b.indexOf(x) < 0; })[0]; }, e.bon); for (var t = 0; t < 2; t++) { await noeud(faux); await J.page.click('#valider9', { force: true }); await J.pause(1300); } await J.controle(nom + ' ' + (k + 1) + ' aide'); }
        for (var z of e.bon) await noeud(z); await J.page.click('#valider9', { force: true });
      }
      await J.pause(250); var s = (await etat(J)).essai; J.verifie(s.fini || s.i > k, nom + ' étape ' + (k + 1) + ' : la bonne réponse est refusée');
      if (await J.eval(function () { return !document.querySelector('#suite9').hidden; })) { if (!faute) await J.controle(nom + ' ' + (k + 1) + ' juste'); else await J.controle(nom + ' ' + (k + 1) + ' juste'); await J.page.click('#suite9', { force: true }); }
      k++;
    }
    return k;
  },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(900); await J.controle('carte');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(500); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    var n = age > 9 ? 8 : 2, avant = await avis(J), l = await J.eval(function () { return Foret.ENQUETES[9].map(function (q) { return { id: q.id, saison: q.saison }; }); });
    await clic('.enquete.prochaine');
    for (var i = 0; i < n; i++) {
      await J.attendre(function (id) { var s = __foret.etat(); return s.q === id && !s.fin; }, l[i].id, 'l’enquête ' + l[i].id); await this.jouerGrand(J, l[i].id, age === 9 || i % 3 === 2);
      await J.pause(1500); if (i % 3 === 0) await J.controle(l[i].id + ' page');
      var finie = i === 7 || l[i + 1].saison !== l[i].saison; await clic('#fin-suite'); if (finie) { await J.attendre(function () { return !!document.querySelector('.finale'); }, null, 'la fin de saison'); await J.pause(700); await J.controle('fin ' + l[i].saison); J.verifie(await J.page.locator('#lien-paquet').count() === 1, 'pas de paquet pour ' + l[i].saison); await clic('#fin-suite'); }
    }
    var v = await avis(J) - avant; J.verifie(v === n, v + ' avis au moteur pour ' + n + ' enquêtes'); J.note(n + ' enquêtes');
    if (n === 8) { await J.pause(700); await J.controle('carte finie'); await clic('#btn-carnet'); await J.pause(700); await J.controle('carnet'); }
  }
};
