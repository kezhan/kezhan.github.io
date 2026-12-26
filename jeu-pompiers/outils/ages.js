// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, l'escalier ; à 9 ans, trois missions avec des erreurs voulues ; à 12 ans, les neuf.
// Le robot demande la solution au jeu ; les solutions elles-mêmes sont recalculées par verifier.js.
'use strict';
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-pompiers'] || [0, 0])[1]; }); };
var vu = function (J) { return J.eval(function () { return { serie: document.body.getAttribute('data-serie'), facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden }; }); };
var etat = function (J) { return J.eval(function () { var j = Pompiers.jeu; return { ecran: document.body.dataset.ecran, gagnee: j.gagnee, erreurs: j.erreurs, s: j.gagnee ? null : Pompiers.solution(), d: j.d && { court: j.d.court, items: (j.d.items || []).length } }; }); };
var entiers = function (J) { return J.eval(function () { return [].filter.call(document.querySelectorAll('#bas button, #suite, #scene svg, .palier'), function (b) { var r = b.getBoundingClientRect(); return r.width && (r.bottom > innerHeight + 1 || r.top < 0 || r.right > innerWidth + 1 || r.left < -1); }).length === 0; }); };
module.exports = {
  requete: 'presse',
  pret: function () { return !!window.Pompiers && !!Pompiers.jeu && Pompiers.MISSIONS[9].length === 9 && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', clic = function (s) { return J.page.click(s, { timeout: 8000 }); }, force = function (s) { return J.page.click(s, { force: true, timeout: 8000 }); };
    var controle = async function (nom) { await J.controle(nom); J.verifie(await entiers(J), nom + ' : quelque chose sort de l’écran'); };
    await J.pause(400); await controle('accueil'); await clic('#age' + porte); await J.pause(500); await controle('carte');
    var c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4'), 'série ' + c.serie + ' (attendue ' + voulu + ') : plus facile ' + c.facile + ', plus difficile ' + c.difficile); J.note('série ' + c.serie);
    if (voulu !== '9') return;
    await clic('#plusFacile'); await J.pause(300); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend'); await clic('#plusDifficile'); await J.pause(400); J.verifie((await vu(J)).serie === '9', 'on remonte');
    var n = age > 9 ? 9 : 3, avant = await avis(J); await force('.mission[data-i="0"]');
    for (var k = 0; k < n; k++) {
      for (var i = 0; i < 9; i++) {
        await J.pause(250); var e = await etat(J); if (e.ecran !== 'jeu') break;
        var nom = (k + 1) + '-' + (i + 1), s = e.s, rate = age === 9 || i === 1, err = e.erreurs, j; await controle(nom);
        var faute = async function () { await J.pause(120); var x = await etat(J); J.verifie(x.erreurs === err + 1 && !x.gagnee, nom + ' : erreur non signalée'); err = x.erreurs; await controle(nom + ' aide'); };
        if (s.sorte === 'choix') { if (rate) { await clic('.option[data-k="' + s.faux[0] + '"]'); await faute(); } await clic('.option[data-k="' + s.bon[0] + '"]'); }
        else if (s.sorte === 'ordre') { if (rate) { await clic('.etape[data-k="' + s.faux[0] + '"]'); await faute(); } for (j = 0; j < 5; j++) await clic('.etape[data-k="' + j + '"]'); }
        else if (s.sorte === 'tri') for (j = 0; j < e.d.items; j++) {
          s = (await etat(J)).s; if (rate && !j) { await clic('.bac[data-b="' + s.faux[0] + '"]'); await faute(); }
          await clic('.bac[data-b="' + s.bon + '"]'); await J.attendre(function () { return !Pompiers.jeu.bloque; }, null, nom + ' carte ' + j);
        }
        else {
          var caseA = function (q) { return clic('.case[data-c="' + q.join(',') + '"]'); };
          if (rate) {      // un chemin sûr, mais avec un détour : le jeu doit demander mieux
            var long = await J.eval(function () { var p = Pompiers.lirePlan(Pompiers.solution().plan), ch = Pompiers.chemin(p, 'FA'), vu = {}; ch.forEach(function (c) { vu[c] = 1; });
              for (var a = 0; a < ch.length - 1; a++) { var A = ch[a], B = ch[a + 1], dx = B[0] - A[0], dy = B[1] - A[1], cotes = [[-dy, dx], [dy, -dx]]; for (var z = 0; z < 2; z++) { var v = cotes[z], C = [A[0] + v[0], A[1] + v[1]], E = [B[0] + v[0], B[1] + v[1]], bon = function (q) { return p.cases[q[1]] && p.cases[q[1]][q[0]] && 'FAR'.indexOf(p.cases[q[1]][q[0]]) < 0 && !vu[q]; };
                if (bon(C) && bon(E) && p.ouvert(A[0], A[1], v[0], v[1]) && p.ouvert(C[0], C[1], dx, dy) && p.ouvert(E[0], E[1], -v[0], -v[1])) return ch.slice(0, a + 1).concat([C, E], ch.slice(a + 1)); } } return null; });
            if (long) { for (j = 1; j < long.length; j++) await caseA(long[j]); await faute(); await clic('[data-a="efface"]'); J.note('détour refusé'); }
          }
          for (j = 1; j < s.chemin.length; j++) await caseA(s.chemin[j]);
        }
        await J.attendre(function () { return Pompiers.jeu.gagnee; }, null, nom + ' juste'); await J.pause(200); await controle(nom + ' juste'); await force('#suite');
      }
      await J.pause(700); await controle('fete ' + (k + 1)); if (k % 3 === 2) J.verifie(await J.page.isVisible('.cadeau a'), 'pas de paquet après trois missions');
      if (k === n - 1) await clic('#versCaserne'); else await force('#suivant');
    }
    var v = await avis(J) - avant; J.verifie(v === n, v + ' avis au moteur pour ' + n + ' missions'); J.note(n + ' missions'); await J.pause(400); await controle('carte finie');
  }
};
