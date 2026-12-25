// Les cinq âges d'essai pour outils-jeux/ages.js : la série et l'étape proposées, puis des étapes entières avec des erreurs voulues, et la voix de qui ne lit pas encore.
'use strict';
var niveau = function (J) { return J.eval(function () { return Joueurs.crans(Joueurs.actif().id).g['jeu-calendrier'] || [0, 0]; }); };
var etat = function (J) { return J.eval(function () { var e = RondeDuTemps.etat, q = e.q || {}; return { ecran: e.ecran, serie: e.serie, i: e.i, nq: e.nq, etoiles: e.etoiles, type: q.type, reponse: q.reponse, dit: q.dit || q.texte, options: (q.options || []).map(function (o) { return !!o.ok; }), n: RondeDuTemps.etapes[e.serie][e.i].n, id: RondeDuTemps.etapes[e.serie][e.i].id || e.i }; }); };
async function pave(J, v) { for (var c of String(v)) await J.clic('.touches [data-c="' + c + '"]'); await J.clic('.touches [data-c="ok"]'); }
async function repondre(J, e, bien) {
  await J.attendre(function () { return !document.querySelector('#plateau').classList.contains('attente') && !RondeDuTemps.etat.occupe; }, null, 'les réponses prêtes');
  if (e.type === 'nombre') await pave(J, bien ? e.reponse : e.reponse + 1); else await J.page.locator('#reponses .option').nth(e.options.indexOf(bien)).click();
}
// joue une étape entière ; erreurs : une faute à la première question. Rend le nombre de questions vues.
async function jouer(J, erreurs) {
  var vues = 0, faute = erreurs, e = await etat(J), avant = await niveau(J), nom = 's' + e.serie + ' ' + e.id;
  for (;;) {
    e = await etat(J); vues++; await J.pause(250);
    if (vues <= 1 || e.serie === 9) await J.controle(nom + ' ' + vues);
    if (e.serie === 3) J.verifie((await J.dit()).some(function (t) { return t.replace(/\u00a0/g, ' ') === e.dit.replace(/\u00a0/g, ' '); }), 'la question est dite : ' + e.dit);
    J.verifie(e.type === 'nombre' || e.options.filter(Boolean).length === 1, 'une bonne réponse et une seule');
    if (faute) {
      faute = false; await repondre(J, e, false); await J.attendre(function () { return !document.querySelector('#aide').hidden && !document.querySelector('#compris').disabled; }, null, 'l’explication');
      J.verifie(await J.eval(function () { return document.querySelector('#aideTexte').textContent.length > 15; }), 'une erreur est expliquée'); await J.controle(nom + ' aide'); await J.clic('#compris');
    } else { await repondre(J, e, true); await J.attendre(function (n) { return RondeDuTemps.etat.ecran === 'bravo' || RondeDuTemps.etat.nq > n; }, e.nq, 'la suite'); }
    if ((await etat(J)).ecran === 'bravo') break;
  }
  await J.pause(700); await J.controle(nom + ' bravo'); var apres = await niveau(J);
  J.verifie(apres[1] - avant[1] === vues, nom + ' : ' + (apres[1] - avant[1]) + ' avis au moteur pour ' + vues + ' question(s)');
}
var carte = function (J) { return J.eval(function () { var p = document.querySelectorAll('.etape.prochaine'); return { serie: RondeDuTemps.etat.serie, i: p.length === 1 ? +p[0].dataset.i : -1, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden, faites: document.querySelectorAll('.etape.faite').length }; }); };
module.exports = {
  pret: function () { return !!window.RondeDuTemps && !!document.querySelector('#grandeRoue svg') && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var serie = { 3: 3, 5: 4, 7: 7, 9: 9, 12: 9 }[age], depart = { 3: 0, 5: 2, 7: 1, 9: 0, 12: 8 }[age], porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', c, n, k;
    await J.controle('accueil'); await J.clic(porte); await J.pause(400); await J.controle('carte'); c = await carte(J);
    J.verifie(c.serie === serie && c.i === depart && c.facile === (serie !== 3) && c.difficile === (serie === 3), 'départ à ' + age + ' ans : ' + JSON.stringify(c)); J.note('série ' + c.serie + ', étape ' + (c.i + 1));
    if (serie !== 3) { await J.clic('#plusFacile'); await J.pause(200); J.verifie((await carte(J)).serie === { 4: 3, 7: 4, 9: 7 }[serie], 'on peut revenir à la série d’avant'); await J.controle('série d’avant'); await J.clic('#plusDifficile').catch(function () {}); await J.pause(200); if ((await carte(J)).serie !== serie) { J.verifie(false, 'on revient à sa série'); return; } }
    if (serie === 4 || serie === 7) {      // les anciennes séries : chaque écran s'ouvre, sans « 4 ans » ni « 7 ans »
      n = await J.eval(function (s) { return RondeDuTemps.etapes[s].length; }, serie);
      for (k = 0; k < n; k++) { await J.eval(function (x) { RondeDuTemps.aller(x[0], x[1], 1); }, [serie, k]); await J.pause(200); await J.controle('s' + serie + ' étape ' + (k + 1)); }
      return;
    }
    var plan = age === 3 ? [0, 1, 2, 3, 4, 5] : age === 9 ? [0, 1, 2, 3, 4] : [5, 6, 7, 8, 9, 10];
    for (k of plan) { await J.eval(function (x) { RondeDuTemps.aller(x[0], x[1]); }, [serie, k]); await jouer(J, k % 2 === 0); }
    n = await niveau(J);
    if (age === 3) { await J.clic('#suivant'); await J.pause(700); await J.controle('fin'); await J.clic('#finPlus'); await J.pause(200); J.verifie((await carte(J)).serie === 4, 'les petites images finies, la série suivante s’ouvre'); }
    // une étape déjà réussie ne compte plus, et tout est là après rechargement
    await J.eval(function (x) { RondeDuTemps.aller(x[0], x[1]); }, [serie, plan[1]]); await repondre(J, await etat(J), true); await J.pause(300); J.verifie((await niveau(J))[1] === n[1], 'une étape refaite ne compte pas');
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(300); c = await carte(J); J.verifie(age === 3 ? c.serie === 4 : c.serie === 9 && c.faites === plan.length, 'après rechargement : ' + JSON.stringify(c)); await J.controle('après');
    // cinq ans d'âge, mais un très bon niveau : la question, la règle et les réponses s'écoutent
    if (age === 9) {
      await J.eval(function () { var d = JSON.parse(localStorage.getItem('joueurs-v1')); d.liste[0].age = '5'; localStorage.setItem('joueurs-v1', JSON.stringify(d)); });
      await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(300); J.verifie((await carte(J)).serie === 9, 'à 5 ans avec un très bon niveau, les grands calculs');
      await J.eval(function () { __voix.dit.length = 0; RondeDuTemps.aller(9, 4); }); await J.attendre(function () { return !!document.querySelector('.option.lue'); }, null, 'une réponse s’éclaire pendant la lecture', 40000); await J.controle('lecture');
      J.verifie((await J.dit()).some(function (t) { return t.indexOf('se divise par 400') > 0; }), 'la règle est lue'); J.note('lecture à voix haute');
    }
  }
};
