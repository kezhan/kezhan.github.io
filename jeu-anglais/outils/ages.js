// Les cinq âges d'essai pour outils-jeux/ages.js : le bon voyage, la bonne escale proposée, puis des escales jouées en entier avec des erreurs voulues,
// le niveau qui bouge une fois par question nouvelle, le bouton de l'autre série, et la partie retrouvée après un rechargement.
'use strict';
var G = require('../grands.js');
function lire(J) {
  return J.eval(function () {
    var R = window.VoyageBallon.tour(), c = JSON.parse(localStorage.getItem('joueurs-crans-essai1') || '{}')['jeu-anglais'];
    return { ecran: document.body.dataset.ecran, t: R && R.t, k: document.querySelectorAll('#perles .ok').length, bon: R && R.bon, pieces: R && R.pieces, extras: R && R.extras, opts: R && R.opts && R.opts.map(function (o) { return o.k; }), grand: !!(R && R.grand), encore: !!(R && R.encore), nMots: R && (R.mots || R.phrases || []).length, n: c ? c[1] : 0, niveau: c ? c[0] : 0 };
  });
}
async function touche(J, sel, n) { await J.page.locator(sel).nth(n || 0).tap({ force: true }); await J.pause(80); }
async function escale(J, i, erreurs) {
  await J.pause(600); await touche(J, '#plan .lieu[data-i="' + i + '"] .touche'); await J.attendre(function () { return document.body.dataset.ecran === 'jeu'; }, null, 'l’escale ' + (i + 1));
  var tours = 0, comptes = 0, n0 = (await lire(J)).n, e, k, f, faites = 0;
  for (;;) {
    e = await lire(J); if (e.ecran !== 'jeu') break; if (++tours > 30) throw new Error('escale sans fin');
    var nom = 'e' + (i + 1) + '-' + tours + e.t; await J.pause(560); await J.controle(nom);
    if (e.t === 'lecon' || e.t === 'decouvre') { for (k = 0; k < e.nMots; k++) await touche(J, '#zone .carte', k); if (e.t === 'lecon' || J.age >= 6) await touche(J, '#parti'); }
    if (e.t === 'choix') {
      if (!e.encore) comptes++; J.verifie(J.age !== 3 || e.opts.length === 2, 'deux réponses à 3 ans');
      var sorte = e.t + (J.eval && await J.eval(function () { var z = document.querySelector('#zone'), q = document.querySelector('#consigne').textContent; return (z.querySelector('.grille.img') ? 'img' : '') + q.slice(0, 14); }));
      if (faites < erreurs && !J.vus[sorte]) { J.vus[sorte] = 1; faites++; f = e.opts.filter(function (o) { return o !== e.bon; }); for (var x of e.grand ? f : f.slice(0, 1)) { await touche(J, '#zone .carte[data-k="' + x + '"]'); J.verifie(await J.eval(function () { return document.querySelector('#aide').textContent.trim().length > 8 || !!document.querySelector('#aide svg'); }), 'une erreur est expliquée (' + nom + ')'); await J.controle(nom + ' aide'); await J.pause(760); } }
      await touche(J, '#zone .carte[data-k="' + e.bon + '"]');
    }
    if (e.t === 'ordre') {
      if (!e.encore) comptes++;
      if (e.extras && e.grand && faites < erreurs && !J.vus.ordre) { J.vus.ordre = 1; faites++; for (k = 0; k < 2; k++) { await J.page.evaluate(function (t) { [].filter.call(document.querySelectorAll('.tuile'), function (b) { return b.dataset.t === t; })[0].click(); }, e.extras[0]); await J.controle(nom + ' aide'); await J.pause(760); } }
      for (var m of e.pieces) { await J.page.evaluate(function (t) { [].filter.call(document.querySelectorAll('.tuile:not(.prise)'), function (b) { return b.dataset.t === t; })[0].click(); }, m); await J.pause(60); }
    }
    if (e.t === 'memoire') { var l = await J.eval(function () { return window.VoyageBallon.tour().cartes.map(function (c) { return c.id; }); }); for (k = 0; k < l.length; k++) if (l.indexOf(l[k]) === k) { await touche(J, '#zone .carte[data-j="' + k + '"]'); await touche(J, '#zone .carte[data-j="' + l.lastIndexOf(l[k]) + '"]'); await J.pause(500); } }
    if (e.grand) { await J.attendre(function () { return !!document.querySelector('#suite'); }, null, 'le bouton Continuer'); await J.pause(560); await J.controle(nom + ' réussi'); await touche(J, '#suite'); }
    await J.attendre(function (q) { return document.body.dataset.ecran !== 'jeu' || document.querySelectorAll('#perles .ok').length !== q; }, e.k, 'la suite de ' + nom);
  }
  await J.pause(1400); await J.controle('e' + (i + 1) + '-fin'); e = await lire(J); J.verifie(e.n - n0 === comptes, 'une réponse comptée par question : ' + (e.n - n0) + ' pour ' + comptes); return { compte: comptes, niveau: e.niveau };
}
function carte(J) { return J.eval(function () { var i = document.querySelector('.lieu.ici'), a = document.querySelector('#autrePage'); return { ici: i ? +i.dataset.i : -1, noms: document.querySelectorAll('.lieu').length + document.querySelector('.lieu').getAttribute('aria-label'), autre: a.hidden ? '' : a.textContent, titre: document.querySelector('#titre').textContent }; }); }
module.exports = {
  pret: function () { return !!window.VoyageBallon && !!document.querySelector('.age[data-entree]'); },
  partie: async function (J, age) {
    // la carte « Une petite vidéo ? » (videos/lecteur.js) peut couvrir un bouton pendant 15 s : l'essai du jeu la coupe avec le réglage des parents
    await J.eval(function () { localStorage.setItem('joueurs-videos', 'non'); });
    J.vus = {}; var clef = { 3: '3', 5: '4', 7: '7', 9: '9', 12: '9' }[age], porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', depart = { 3: 0, 5: 3, 7: 2, 9: 0, 12: 6 }[age];
    await J.pause(500); await J.controle('accueil'); await J.clic(porte); await J.pause(900); await J.controle('carte'); var c = await carte(J);
    J.verifie(c.ici === depart && /gare/.test(c.noms) === (clef === '9') && c.autre === ({ 3: 'Plus d’escales', 9: 'Premières escales', 12: 'Premières escales' }[age] || ''), age + ' ans : ' + JSON.stringify(c)); J.note('escale ' + (depart + 1) + ', « ' + c.titre + ' »');
    if (c.autre) { await touche(J, '#autrePage'); await J.pause(700); await J.controle('autre-serie'); var d = await carte(J); J.verifie(/maison/.test(d.noms) && d.autre === (age === 3 ? 'Petites escales' : 'Grandes escales'), 'l’autre série : ' + JSON.stringify(d)); await touche(J, '#autrePage'); await J.pause(700); J.verifie((await carte(J)).noms === c.noms, 'et retour'); }
    var plan = { 3: [0, 1, 2], 5: [3], 7: [2, 3], 9: [0, 1, 2, 3], 12: [6, 7, 4, 5] }[age], k, r;
    if (age === 12) { await J.eval(function () { var x = JSON.parse(localStorage.getItem('voyage-en-ballon-anglais')); x.fait['9'] = { gare: 3 }; localStorage.setItem('voyage-en-ballon-anglais', JSON.stringify(x)); }); await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.pause(900); if (await J.eval(function () { return document.body.dataset.ecran; }) === 'accueil') { await J.clic(porte); await J.pause(600); } }
    for (k of plan) { r = await escale(J, k, age <= 5 ? 1 : 3); J.note('e' + (k + 1) + ' : ' + r.compte + ' questions, niveau ' + r.niveau); if (await J.eval(function () { return document.querySelector('#fin').classList.contains('presque'); })) J.verifie(false, 'escale non validée : ' + (k + 1)); await J.clic('#continuer'); await J.pause(900); }
    if (age === 3) J.verifie((await J.dit()).filter(function (t) { return /^Où est-ce/.test(t.replace(/\u00a0/g, ' ')); }).length >= 9, 'chaque question est dite');
    var s = await J.eval(function () { return JSON.parse(localStorage.getItem('voyage-en-ballon-anglais')); }); plan.forEach(function (i) { var ids = age >= 9 ? G.ESCALES.map(function (x) { return x.id; }) : ['maison', 'parc', 'ecole', 'zoo']; J.verifie(s.fait[clef][ids[i]] > 0, 'réussite gardée : ' + ids[i]); });
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.pause(900); J.verifie(await J.eval(function () { return document.body.dataset.ecran === 'carte' && document.querySelectorAll('.lieu.fait').length; }) === plan.length + (age === 12 ? 1 : 0), 'après rechargement, la carte et ses étoiles sont là'); await J.controle('retour');
  }
};
