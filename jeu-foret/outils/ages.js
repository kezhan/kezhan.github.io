// Les âges d'essai pour outils-jeux/ages.js : l'étape proposée, on descend à l'étoile, on monte à 5 ; dès 9 ans, une enquête de l'étape 4 (avec une erreur voulue) et une de l'étape 5.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-foret'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { m: +document.querySelector('.marche.ici').getAttribute('data-e'), n: document.querySelectorAll('.marche').length, enquetes: document.querySelectorAll('.enquete').length, c: Joueurs.difficulte() }; }); };
var etat = function (J) { return J.eval(function () { return __foret.etat(); }); };
module.exports = {
  pret: function () { return !!window.Grands && !!window.__foret && !!Foret.ETAPES && !!document.documentElement.getAttribute('data-palier'); },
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
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(900); await J.controle('carte');
    var v = await vu(J), voulu = v.c < 6 ? 0 : v.c < 7 ? 1 : v.c < 8 ? 2 : v.c < 9 ? 3 : v.c < 10.5 ? 4 : 5;
    J.verifie(v.m === voulu && v.n === 6 && v.enquetes >= 5, 'étape ' + v.m + ' au lieu de ' + voulu + ', ' + v.enquetes + ' enquêtes'); J.note('étape ' + (v.m || '★') + ' (niveau ' + v.c + ')');
    await clic('.marche[data-e="0"]'); await J.pause(700); J.verifie((await vu(J)).m === 0, 'on descend à l’étoile'); await J.controle('étape étoile');
    await clic('.marche[data-e="5"]'); await J.pause(700); J.verifie((await vu(J)).m === 5, 'on monte à l’étape 5'); await J.controle('étape 5');
    if (age < 9) return;
    // deux enquêtes, la première avec une erreur voulue : une par étape difficile
    for (var k = 0; k < 2; k++) {
      var e = 4 + k, id = ['cle-arbres', 'reseau-printemps'][k], avant = await avis(J); await clic('.marche[data-e="' + e + '"]'); await J.pause(700); await clic('.enquete[data-id="' + id + '"]');
      await J.attendre(function (id) { var s = __foret.etat(); return s.q === id && !s.fin; }, id, 'l’enquête ' + id); await this.jouerGrand(J, id, !k); await J.pause(1500); await J.controle(id + ' page');
      var d = await avis(J) - avant; J.verifie(d === 1, d + ' avis au moteur pour ' + id); await clic('#fin-carte'); await J.pause(700);
    }
  }
};
