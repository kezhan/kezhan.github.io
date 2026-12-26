// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, l'escalier ; à 9 ans, la première histoire est jouée en entier, avec une erreur voulue.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-histoires'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
var net = 't.replace(/\\s+/g, " ").replace(/\'/g, "’").trim()';
module.exports = {
  pret: function () { return !!window.Histoires && !!Histoires.LIVRES[9] && !!document.documentElement.getAttribute('data-palier') && document.body.dataset.ecran === 'accueil'; },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9';
    var clic = function (s) { return J.page.click(s, { force: true }); };
    await J.pause(500); await J.controle('accueil'); await clic('.age[data-age="' + porte + '"]'); await J.pause(600); await J.controle('rayon');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(500); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await clic('#plusDifficile'); await J.pause(500); J.verifie((await vu(J)).serie === '9', 'on remonte');
    if (age > 9) return;
    var avant = await avis(J), faute = false; await clic('.livre[data-id]'); await J.pause(500);
    for (var t = 0; t < 120; t++) {
      var x = await J.eval(function (N) {
        var net = new Function('t', 'return ' + N), H = Histoires.LIVRES[9][0], justes = [];
        if (!document.querySelector('#fin').hidden) return 'fini';
        H.questions.concat(H.preuves).forEach(function (q) { justes.push(q.r[0]); }); H.mots.forEach(function (m) { justes.push(m[2]); }); justes.push(H.resume[0]);
        H.liaison.replace(/\{([^|}]+)/g, function (z, m) { justes.push(m); }); H.pensees.forEach(function (p) { if (net(document.querySelector('#scene').textContent).indexOf(net(p.t)) >= 0) justes.push(Histoires.PERSOS[p.bon].nom); });
        justes = justes.map(net); document.querySelectorAll('[data-essai]').forEach(function (e) { e.removeAttribute('data-essai'); });
        var page = document.querySelector('#l-apres'); if (page) { page.setAttribute('data-essai', 'bon'); return 'bon'; }
        if (document.querySelector('.case')) { var v = document.querySelector('.case:not(:has(.carte-o))'); if (!v) return ''; var o = document.querySelector('.reserve .carte-o[data-v="' + v.dataset.k + '"]'); if (o) { o.setAttribute('data-essai', 'bon'); return 'bon'; } return ''; }
        var l = [].slice.call(document.querySelectorAll('.option:not(:disabled)')); if (l.length < 2 || document.querySelector('.option.juste')) return '';
        var b = l.find(function (e) { return justes.indexOf(net(e.textContent.replace(/[«»]/g, ''))) >= 0; }); if (!b) return 'perdu : ' + document.querySelector('#consigne-txt').textContent;
        b.setAttribute('data-essai', 'bon'); l.find(function (e) { return e !== b; }).setAttribute('data-essai', 'faux'); return 'choix';
      }, net);
      if (x === 'fini') break;
      if (/perdu/.test(x)) { J.verifie(false, x); return; }
      if (x === 'choix' && !faute) { faute = true; await clic('[data-essai="faux"]'); await J.pause(900); await J.controle('aide'); continue; }
      if (x) await clic('[data-essai="bon"]'); await J.pause(300);
    }
    await J.pause(1500); await J.controle('histoire finie'); J.verifie(await J.eval(function () { return !document.querySelector('#fin').hidden; }), 'l’histoire se termine'); var v = await avis(J) - avant; J.verifie(v === 1, v + ' avis au moteur pour 1 histoire');
  }
};
