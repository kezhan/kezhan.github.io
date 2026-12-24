// ETAPES=sons,tons devant la commande : seulement ces missions-là, pour en jouer plusieurs parties en même temps.
// Les cinq âges d'essai pour outils-jeux/ages.js : l'étape où le panda attend, puis de vraies missions, tracées au pinceau, avec des erreurs voulues.
'use strict';
var L = require('../grands.js'); require('../petits.js');
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(60); }
function etat(J) { return J.eval(function () { var P = window.__pinceau, a = P.J.liste[P.J.n]; return { ecran: document.body.getAttribute('data-ecran'), n: P.J.n, a: a && JSON.parse(JSON.stringify(a)), total: P.J.liste.length, fautes: P.J.fautes, serie: P.etat.age, bulle: document.getElementById('bulle').textContent, suivant: !document.getElementById('suivant').disabled }; }); }
// un vrai trait : on suit le milieu du trait attendu, ou on le fait à l'envers
async function trait(J, envers) {
  var p = await J.eval(function () { return window.__pinceau.T.attendu(); }), i; if (envers) p.reverse();
  await J.page.mouse.move(p[0][0], p[0][1]); await J.page.mouse.down();
  for (i = 1; i < p.length; i++) await J.page.mouse.move(p[i][0], p[i][1], { steps: 2 });
  await J.page.mouse.up();
}
async function tracer(J, erreur) {
  if (erreur) { var b = (await etat(J)).bulle; await trait(J, true); J.verifie((await etat(J)).bulle !== b, 'un trait à l’envers est expliqué'); }
  for (var g = 0; g < 40; g++) { if (await J.eval(function () { return !window.__pinceau.T.actif; })) return; await trait(J); }
  J.verifie(false, 'le caractère n’est jamais fini');
}
async function aide(J, sel, nom) {
  var b = (await etat(J)).bulle; await tape(J, sel); var e = await etat(J); J.verifie(e.bulle !== b && e.bulle.length > 15 && e.fautes === 1, 'une erreur est expliquée (' + nom + ') : ' + e.bulle); await J.pause(700); await J.controle(nom + ' aide');
}
async function activite(J, e, nom, erreur) {
  var a = e.a, q, i, c, w, T = '#quiz .tuile';
  if (a.t === 'geste' || a.t === 'trace' || a.t === 'ton') return tracer(J, erreur && a.t !== 'ton');
  if (a.t === 'tons') { for (i = 1; i <= 4; i++) await tape(J, T + '[data-t="' + i + '"]'); return; }
  if (a.t === 'lecon') { await tape(J, T); return; }
  if (a.t === 'q' || a.t === 'calcul') {
    q = L.question(a);
    if (q.c) { if (erreur) await aide(J, T + '[data-i="1"]', nom); await tape(J, T + '[data-i="0"]'); }
    else { if (erreur) await aide(J, T + '[data-w="' + q.l[0] + '"]', nom); for (w of q.o) await tape(J, T + '[data-w="' + w + '"]:not(.pose)'); }
    i = (await etat(J)).bulle; J.verifie(/^Oui !/.test(i) && i.length > 12, 'la réussite est expliquée (' + nom + ') : ' + i); return;
  }
  if (a.t === 'image' || a.t === 'pareil') { J.verifie(await J.page.locator(T).count() === 2, 'deux réponses (' + nom + ')'); if (erreur) await aide(J, T + '[data-c="' + a.autre + '"]', nom); return tape(J, T + '[data-c="' + a.c + '"]'); }
  if (a.t === 'ou') { if (erreur) await aide(J, T + ':not([data-c="' + a.c + '"])', nom); return tape(J, T + '[data-c="' + a.c + '"]'); }
  if (a.t === 'relie') { for (c of a.cs) { await tape(J, T + '[data-c="' + c + '"]'); await tape(J, T + '[data-s="' + L.CAR[c].s + '"]'); } return; }
  if (a.t === 'regle') return tape(J, T + '[data-v="' + L.REGLES[a.r].a + '"]');
  if (a.t === 'mot') { for (c of Array.from(a.m)) await tape(J, T + '[data-c="' + c + '"]:not(.pose)'); return; }
  c = L.CAR[a.c]; c = { sens: c.s, pinyin: c.p, compte: c.n }[a.t];
  if (erreur) await aide(J, T + ':not([data-v="' + c + '"])', nom); await tape(J, T + '[data-v="' + c + '"]');
}
async function etape(J, id, refaite) {
  var serie = (await etat(J)).serie, i = L.ETAPES[serie].findIndex(function (e) { return e.id === id; }), e, vus = 0, q = 0, tr = 0; J.verifie(i >= 0, 'étape ' + id);
  function solde() { return J.eval(function () { return Joueurs.compte(Joueurs.actif().id).solde; }); }
  await J.pause(6500); var avant = await solde(), pendant;   // la réussite d'avant a fini de s'écrire
  await J.eval(function () { window.__dits = []; }); await tape(J, '.etape[data-i="' + i + '"]');
  while ((e = await etat(J)).ecran === 'jeu') {
    var nom = id + ' ' + (e.n + 1) + ' ' + e.a.t, compte = /^(ou|sens|pinyin|compte|relie|ton|mot|q|calcul|image|pareil)$/.test(e.a.t);
    J.verifie(e.n === vus, 'activité ' + vus + ' attendue, ' + e.n + ' reçue (' + nom + ')'); await J.pause(500); if (!refaite && (e.a.t !== 'trace' || e.n < 4)) await J.controle(nom);
    await activite(J, e, nom, !refaite && vus % 2 === 0); await J.attendre(function (n) { var P = window.__pinceau; return P.J.n !== n || !document.getElementById('suivant').disabled || document.body.getAttribute('data-ecran') !== 'jeu'; }, e.n, 'la fin de ' + nom);
    if (!refaite && /^(q|calcul|regle)$/.test(e.a.t)) { await J.pause(500); await J.controle(nom + ' réussie'); }
    await J.eval(function (n) { if (window.__pinceau.J.n === n && document.body.getAttribute('data-ecran') === 'jeu') document.getElementById('suivant').click(); }, e.n);
    pendant = await solde(); if (vus < e.total - 1) J.verifie(pendant === avant, 'pas de points avant la fin de la mission (' + nom + ') : ' + avant + ' → ' + pendant); if (compte) q++; if ((e.a.t === 'trace' || e.a.t === 'geste') && (e.a.m === 'memoire' || e.a.m === 'contour')) tr = 1; vus++; if (vus > 40) throw new Error(id + ' sans fin');
  }
  var d = await J.eval(function () { return window.__dits.length; }); J.verifie(d === (refaite ? 0 : q + tr), id + (refaite ? ' refaite' : '') + ' : ' + d + ' résultats dits au moteur, ' + (refaite ? 0 : q + tr) + ' attendus');
  await J.pause(1500); if (!refaite) { pendant = await solde(); J.verifie(pendant > avant && pendant <= avant + 5, id + ' rapporte des points une fois : ' + avant + ' → ' + pendant); await J.controle(id + ' fin'); } await tape(J, '#maison'); await J.pause(500); J.note(id);
}
module.exports = {
  pret: function () { return !!window.__pinceau; },
  partie: async function (J, age) {
    var porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', serie = { 3: '3', 5: '4', 7: '7', 9: '9', 12: '9' }[age], attendue = { 3: 'couche', 5: 'gestes2', 7: 'gestes2', 9: 'additions', 12: 'phrases' }[age];
    await J.eval(function () { localStorage.setItem('joueurs-videos', 'non'); });   // la petite vidéo proposée après une réussite se poserait sur les boutons que l'essai touche
    await J.controle('accueil'); await J.eval(function () { var f = Joueurs.resultat; window.__dits = []; Joueurs.resultat = function (x) { window.__dits.push(x); return f.apply(this, arguments); }; });
    await tape(J, porte); await J.pause(700); await J.controle('chemin');
    var c = await J.eval(function () { var b = document.querySelector('.etape.ici'); return { serie: window.__pinceau.etat.age, i: b && +b.getAttribute('data-i'), autre: document.getElementById('autreChemin').hidden ? '' : document.getElementById('autreChemin').textContent, ecoute: !document.getElementById('reecouter').hidden }; });
    J.verifie(c.serie === serie && L.ETAPES[serie][c.i].id === attendue && c.ecoute === age < 6 && !!c.autre === (age === 3 || age >= 9), age + ' ans : ' + JSON.stringify(c));
    if (age >= 9) { await tape(J, '#autreChemin'); await J.pause(500); J.verifie((await etat(J)).serie === '7', 'les premiers caractères restent là'); await J.controle('premiers caractères'); await tape(J, '#autreChemin'); await J.pause(500); }
    var plan = { 3: ['couche', 'montagne', 'debout', 'soleil', 'glisse', 'feu', 'point', 'arbre'], 5: ['gestes2', 'un-deux-trois'], 7: ['gestes2', 'tons'], 9: ['additions', 'cles', 'nombres', 'devinettes', 'pieges'], 12: ['phrases', 'compteurs', 'questions', 'sons', 'tons', 'histoire', 'maitre'] }[age], x;
    if (process.env.ETAPES) plan = process.env.ETAPES.split(',').filter(function (id) { return plan.indexOf(id) >= 0; });
    for (x of plan) await etape(J, x);
    await etape(J, plan[0], true);
    await tape(J, '#versCarnet').catch(function () {}); await J.pause(500); await J.controle('carnet'); await tape(J, '#maison');
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await tape(J, '.age:visible'); await J.pause(500);
    var r = await J.eval(function () { return { serie: window.__pinceau.etat.age, faites: document.querySelectorAll('.etape.faite').length, compte: Joueurs.compte(Joueurs.actif().id).solde, niveau: Joueurs.difficulte() }; });
    J.verifie(age === 3 ? /[34]/.test(r.serie) : age === 5 ? /[47]/.test(r.serie) : age === 7 ? /[79]/.test(r.serie) : r.serie === serie && r.faites === plan.length, 'après rechargement : ' + JSON.stringify(r)); J.verifie(r.compte > 0, 'des points sont gagnés'); J.note(JSON.stringify(r)); await J.controle('retour');
  }
};
