// Les cinq âges d'essai pour outils-jeux/ages.js : de vraies leçons jouées au toucher dans les quatre langues, avec des erreurs voulues.
'use strict';
var L = require('../lecons.js'), D = require('../donnees.js');
var JOUE = { 3: [['lb', 'ferme', 'A'], ['zh', 'couleurs', 'Z']], 5: [['lb', 'salut', 'A'], ['zh', 'nombres', 'B']], 7: [['lb', 'ferme', 'A'], ['de', 'phrases1', 'A'], ['zh', 'fruits', 'B']], 9: [['de', 'ferme', 'B'], ['lb', 'etre', 'A'], ['zh', 'phrases2', 'B']], 12: [['lb', 'phrases3', 'A'], ['en', 'avoir', 'A'], ['zh', 'etre', 'A'], ['de', 'grands', 'Z'], ['zh', 'sauvages', 'Z']] };
function voir(J) { return J.eval(function () { var S = EcoleLangues.partie(); return { ecran: EcoleLangues.ecran(), i: S && S.i, n: S && S.liste.length, q: S && S.q, verrou: S && S.verrou, pris: S && S.pris.length, compte: S && S.total }; }); }
async function tape(J, sel) { var x = J.page.locator(sel).first(); await x.evaluate(function (e) { e.scrollIntoView({ block: 'center', behavior: 'instant' }); }); await x.tap({ force: true }); }
async function lecon(J, l, ch, p, erreurs) {
  await J.eval(function (l) { EcoleLangues.langue(l); }, l); await J.eval(function (x) { EcoleLangues.entre(x[0], x[1]); }, [ch, p]);
  var vu = -1, types = {}, garde = 0, ou = l + ' ' + ch + p, faux = 0;
  while (garde++ < 400) {
    var e = await voir(J), q = e.q; if (e.ecran === 'fin') break; if (e.i === vu || e.verrou) { await J.pause(120); continue; } vu = e.i; await J.pause(320); if (!types[q.t]) { types[q.t] = 1; await J.controle(ou + ' ' + q.t); }
    var rater = erreurs && !types['x' + q.t] && !q.encore;
    if (/^(carte|modele|tableau|parle)$/.test(q.t)) { await J.attendre(function () { return !document.querySelector('#suite').hidden; }, null, 'Continuer ' + ou); await tape(J, '#suite'); continue; }
    if (q.choix) {
      if (rater) { types['x' + q.t] = 1; faux++; var mal = q.choix.filter(function (x) { return x !== q.bon; })[0]; await tape(J, '.rep[data-v="' + mal + '"]'); await J.pause(700); J.verifie(await J.eval(function () { return document.querySelectorAll('.rep.indice').length === 1 && document.querySelector('#mot').textContent.length > 12; }), 'l’erreur est expliquée : ' + ou + ' ' + q.t); await J.controle(ou + ' ' + q.t + ' erreur'); }
      await tape(J, '.rep[data-v="' + q.bon + '"]');
    } else {
      var but = q.t === 'lettres' ? q.mot.split('') : q.mots, libre = q.tuiles.map(function (x, i) { return { x: x, i: i }; }), ordre = but.map(function (x) { var k = libre.findIndex(function (y) { return y.x === x; }); return libre.splice(k, 1)[0].i; });
      if (rater && but.length > 1 && but[0] !== but[but.length - 1]) { types['x' + q.t] = 1; faux++; for (var a of ordre.slice().reverse()) await tape(J, '.tuile[data-i="' + a + '"]'); await J.pause(300); if (!(await voir(J)).verrou || (await J.eval(function () { return !!document.querySelector('.ligne.faux'); }))) { await J.controle(ou + ' ' + q.t + ' erreur'); await J.attendre(function () { var S = EcoleLangues.partie(); return !S || !S.verrou; }, null, 'recommencer ' + ou); } if ((await voir(J)).i !== vu) continue; }
      for (var b of ordre) await tape(J, '.tuile[data-i="' + b + '"]');
    }
    await J.attendre(function (i) { var S = EcoleLangues.partie(); return !S || S.i !== i; }, vu, 'la suite après ' + ou + ' ' + q.t);
  }
  J.verifie((await voir(J)).ecran === 'fin', 'leçon finie : ' + ou); await J.pause(500); await J.controle('fin ' + ou); J.verifie(await J.eval(function (k) { return EcoleLangues.etat().lecons[k[0]][k[1]] >= 1; }, [l, ch + p]), 'leçon gardée : ' + ou); return faux;
}
// ce que le moteur de niveau a gardé pour ce jeu : [niveau, réponses comptées, …]. EcoleLangues.niveau() ne dit rien ici : outils-jeux/ages.js fait toujours lire au jeu le niveau de départ (sauf --vivant).
function garde(J) { return J.eval(function () { var o = JSON.parse(localStorage.getItem('joueurs-crans-' + Joueurs.courant().id) || '{}'); return o['jeu-langues'] || null; }); }
module.exports = {
  pret: function () { return !!window.EcoleLangues && !!document.querySelector('.porte img'); },
  partie: async function (J, age) {
    await J.eval(function () { localStorage.setItem('joueurs-videos', 'non'); }); await J.controle('accueil'); J.verifie(await J.eval(function () { return document.querySelectorAll('.porte').length === 4; }), 'quatre portes');
    await tape(J, '.porte[data-lang="' + JOUE[age][0][0] + '"]'); await J.attendre(function () { return EcoleLangues.ecran() === 'carte'; }, null, 'le chemin'); await J.pause(400); await J.controle('chemin');
    var c = await J.eval(function () { return [].map.call(document.querySelectorAll('.etape'), function (b) { return b.dataset.ch; }); }), v = L.visibles(await J.eval(function () { return EcoleLangues.niveau(); })).map(function (x) { return x.id; }); J.verifie(c.join() === v.join() && (age < 9 || c.length === D.CHAPITRES.length) && (age > 5 || c.indexOf('etre') < 0), 'chapitres à ' + age + ' ans : ' + c);
    if (age >= 6) { await tape(J, '.etape.ici'); await J.pause(300); await J.controle('leçons'); await tape(J, '.ferme'); }
    var avant = await garde(J), i, x; for (i = 0; i < JOUE[age].length; i++) { x = JOUE[age][i]; await lecon(J, x[0], x[1], x[2], i < 2); J.note(x.join(' ')); }
    var apres = await garde(J); J.verifie(!avant && apres && apres[1] > 10 && apres[0] !== age, 'le niveau suit les réponses : ' + JSON.stringify([avant, apres])); J.verifie(await J.eval(function () { return Joueurs.compte(Joueurs.courant().id).solde > 0; }), 'des points gagnés');
    // une évolution donnée par le toucher, puis l'album des formes
    await J.eval(function () { var e = EcoleLangues.etat(); e.lecons.zh = { salutZ: 3, nombresZ: 3 }; EcoleLangues.evolue('zh', 1); }); await J.controle('évolution'); for (i = 0; i < 6 && await J.eval(function () { return !!document.querySelector('button.oeuf'); }); i++) await tape(J, '.oeuf').catch(function () { /* l'œuf s'ouvre aussi tout seul, au bout d'un moment : il a pu partir sous le doigt */ });
    await J.attendre(function () { return !!document.querySelector('#finEvolution'); }, null, 'la nouvelle forme'); await J.pause(1200); await J.controle('évolué'); J.verifie(await J.eval(function () { return /long2/.test(document.querySelector('.neuf img').src); }), 'le dragon a changé de forme'); await tape(J, '#finEvolution');
    await tape(J, '#versCarte'); await J.pause(300); await tape(J, '#evolutions'); await J.pause(300); await J.controle('évolutions'); await tape(J, '.ferme'); await J.controle('chemin après'); if (await J.eval(function () { return !document.querySelector('#ouvrirCarnet').hidden; })) { await tape(J, '#ouvrirCarnet'); await J.pause(300); await J.controle('carnet'); }
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); x = JOUE[age][0]; J.verifie(await J.eval(function (k) { return EcoleLangues.etat().lecons[k[0]][k[1]] >= 1; }, [x[0], x[1] + x[2]]), 'gardé après un rechargement');
  }
};
