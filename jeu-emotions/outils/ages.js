// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, l'escalier ; à 9 ans, deux missions avec des erreurs voulues ; à 12 ans, les dix.
// Le robot lit l'histoire à l'écran et cherche la réponse dans les données : la bonne question doit donc être affichée.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-emotions'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.getAttribute('data-serie'), facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
// les numéros des boutons justes (dans l'ordre s'il le faut) et un faux, d'après ce qui est écrit
var entiers = function (J) { return J.eval(function () { return [].every.call(document.querySelectorAll('#choix .opt, #bulleSuite:not([hidden])'), function (b) { var r = b.getBoundingClientRect(); return r.bottom <= innerHeight + 1 && r.top >= 0; }); }); };
var lire = function (J) { return J.eval(function () {
  var net = function (t) { return t.replace(/\s+/g, ' ').trim().toLowerCase(); }, q = net(document.querySelector('#texte').textContent), h = net(document.querySelector('.histoire-carte').textContent), r = null;
  Missions.M[9].forEach(function (d) { d.manches.forEach(function (m) { if (net(m.texte) !== h) return; m.etapes.forEach(function (e) { if (net(e.q.replace('{nom}', Persos.QUI[m.quis[0]].nom)) === q) r = e; }); }); }); if (!r) return null;
  var f = r.de !== undefined, b = [].map.call(document.querySelectorAll('#choix .opt'), function (x) { return { i: +x.dataset.i, t: net(x.querySelector('b').textContent) }; }), justes = r.mots ? r.cible.map(function (c) { var m = Missions.MOTS[c] || Missions.NUANCES[c]; return [m.m, m.f].map(function (x) { return (m.a ? 'a ' : '') + x; }); }) : r.tri ? [[r.tri[r.bon]]] : r.ordre ? r.ordre.map(function (x) { return [x]; }) : (r.accord || r.idees).filter(function (x) { return x.ok; }).map(function (x) { return [x.t]; });
  var bons = justes.map(function (l) { return (b.filter(function (x) { return l.some(function (y) { return net(y) === x.t; }); })[0] || { i: -1 }).i; }), faux = r.ordre ? [bons[1]] : b.map(function (x) { return x.i; }).filter(function (i) { return bons.indexOf(i) < 0; }); return { bons: bons, faux: faux, q: q };
}); };
module.exports = {
  requete: 'presse',
  pret: function () { return !!window.Missions && !!Missions.M[9] && Missions.M[9].length === 10 && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', clic = function (s) { return J.page.click(s, { timeout: 8000 }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(700); await J.controle('carte');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(400); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await clic('#plusDifficile'); await J.pause(700); J.verifie((await vu(J)).serie === '9', 'on remonte');
    var n = age > 9 ? 10 : 2, avant = await avis(J); await J.page.click('.mission.prochaine', { force: true });      // elle bouge sans arrêt, comme les flèches : Playwright attendrait pour toujours
    for (var k = 0; k < n; k++) {
      for (var i = 0; i < 40; i++) {
        await J.attendre(function () { return !document.querySelector('#bravo').hidden || !!document.querySelector('#choix .opt') && document.querySelector('#bulleSuite').hidden && !document.querySelector('#choix .fini'); }, null, 'question ' + (k + 1) + '.' + (i + 1));
        if (await J.eval(function () { return !document.querySelector('#bravo').hidden; })) break;
        var e = await lire(J), nom = (k + 1) + '-' + (i + 1); if (!e || e.bons.indexOf(-1) >= 0 || !e.bons.length) { J.verifie(false, nom + ' : question introuvable ' + JSON.stringify(e)); return; } await J.pause(300); await J.controle(nom); J.verifie(await entiers(J), nom + ' : un bouton sort de l’écran');
        if ((age === 9 || i === 1) && e.faux.length) { await clic('#choix .opt[data-i="' + e.faux[0] + '"]'); await J.pause(250); await J.controle(nom + ' aide'); J.verifie(await J.eval(function () { return document.querySelector('#bulleTexte').textContent.length > 15 && document.querySelector('#bulleSuite').hidden; }), nom + ' : pas d’explication'); }
        for (var b of e.bons) await clic('#choix .opt[data-i="' + b + '"]');
        await J.attendre(function () { return !document.querySelector('#bulleSuite').hidden; }, null, nom + ' juste'); await J.pause(480); await J.controle(nom + ' juste'); J.verifie(await entiers(J), nom + ' juste : un bouton sort de l’écran'); await J.page.click('#bulleSuite', { force: true }); await J.pause(60);
        while (await J.eval(function () { return document.querySelector('#bravo').hidden && !document.querySelector('#bulleSuite').hidden; })) { await J.pause(500); await J.page.click('#bulleSuite', { force: true }); await J.pause(60); }
      }
      await J.pause(900); await J.controle('bravo ' + (k + 1)); if (k === n - 1) { await clic('#versCarte'); } else await J.page.click('#suite', { force: true });
      if (k % 5 === 4) { await J.pause(700); J.verifie(await J.page.isVisible('#cadeau') && await J.page.isVisible('#ouvrir'), 'pas de paquet au bout du chemin'); await J.controle('cadeau ' + (k + 1)); await clic('#continuer'); }
    }
    var v = await avis(J) - avant; J.verifie(v === n, v + ' avis au moteur pour ' + n + ' missions'); J.note(n + ' missions'); await J.pause(500); await J.controle('carte finie');
  }
};
