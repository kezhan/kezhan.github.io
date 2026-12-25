// Les cinq âges d'essai pour outils-jeux/ages.js : la mission qui brille, puis des missions entières jouées au toucher, avec des erreurs voulues.
'use strict';
var Mots = require('../petits.js'); require('../grands.js');
// ce qu'on attend à chaque âge : la série, la mission proposée, les missions jouées (de 9 à 12 ans, les douze grandes missions sont jouées au moins une fois)
var PLAN = {
  3: { serie: 3, brille: 'montre', joue: ['montre', 'devine', 'jumelles', 'ranger', 'combien', 'petitechasse'] },
  5: { serie: 4, brille: 'trois', joue: ['lettre', 'trois'] },
  7: { serie: 7, brille: 'ecrire', joue: ['ecrire', 'm'] },
  9: { serie: 9, brille: 'jumeaux2', joue: ['jumeaux2', 'chaine', 'doubles', 'pluriels', 'finales', 'fautes'] },
  12: { serie: 9, brille: 'adverbes', joue: ['avecetre', 'jumeaux3', 'cachees', 'adverbes', 'avecavoir', 'grandedictee'] }
};
async function tape(J, sel) { await J.page.locator(sel).first().tap({ force: true }); await J.pause(50); }
function etat(J) { return J.eval(function () { var e = window.Chasse.etat(); e.texte = document.querySelector('#consigne').textContent; e.genre = document.querySelector('#bulle').dataset.genre; e.niveau = Joueurs.difficulte(); e.fois = (JSON.parse(localStorage.getItem('joueurs-crans-essai1') || '{}')['jeu-orthographe'] || [0, 0])[1]; return e; }); }
async function aide(J, n, avant) {
  await J.pause(350); var e = await etat(J); J.verifie(e.genre === 'aide' && e.texte.length > 15, 'une erreur est expliquée (' + n + ') : ' + e.texte); J.verifie(e.fautes === avant.fautes + 1 && !e.fini, 'l’erreur est comptée une fois (' + n + ')'); await J.controle(n + ' aide');
}
async function epeler(J, lettres, melange) { for (var l of lettres) await tape(J, '.tuile[data-l="' + l + '"]:not(:disabled)'); }
async function question(J, e, n, erreur) {
  var q = e.q, W, i, c, T, vides;
  if (q.t === 'montre' || q.t === 'jumelle') {
    J.verifie((await J.dit()).some(function (t) { return t.toLowerCase() === q.dit.toLowerCase(); }), 'la question est dite : ' + q.dit); W = q.mot || q.lettre;
    if (erreur) { await tape(J, '.rep[data-v="' + q.autre + '"]'); await aide(J, n, e); J.verifie(await J.eval(function () { return document.querySelectorAll('.rep.indice').length === 1; }), 'la bonne image s’éclaire (' + n + ')'); }
    await tape(J, '.rep[data-v="' + W + '"]');
  } else if (q.t === 'trous') {
    T = Mots.morceaux(q).filter(function (x) { return x.bon; });
    if (erreur) { for (c of T) await tape(J, '#zone .rep[data-v="' + (c === T[T.length - 1] ? c.choix[1] : c.bon) + '"]'); await J.controle(n + ' rempli'); await tape(J, '.verifier'); await aide(J, n, e); await tape(J, '#zone .rep[data-v="' + T[T.length - 1].bon + '"]'); }
    else { await tape(J, '#zone .rep[data-v="' + T[0].choix[1] + '"]'); await tape(J, '.phrase .trou[data-i="0"]'); for (c of T) await tape(J, '#zone .rep[data-v="' + c.bon + '"]'); }      // on change d'avis avant de vérifier : ce n'est pas une erreur
    await tape(J, '.verifier');
  } else if (q.t === 'faute') {
    c = Mots.morceaux(q).filter(function (x) { return x.bon; })[0];
    if (erreur) { await tape(J, '.motPhrase:not([data-faute])'); await aide(J, n, e); J.verifie((await etat(J)).texte.indexOf('bien écrit') > 0, 'le mot touché est jugé'); }
    await tape(J, '.motPhrase[data-faute]'); await J.pause(200); await J.controle(n + ' trouvé'); await tape(J, '#zone .rep[data-v="' + c.bon + '"]');
  } else if (q.t === 'dictee') {
    W = Array.from(q.ecrit);
    if (erreur) { await epeler(J, W.slice(1).concat(W[0])); await J.pause(500); await aide(J, n, e); }
    else { await tape(J, '.tuile'); await tape(J, '.gomme'); }
    vides = await J.eval(function () { return [].map.call(document.querySelectorAll('.case'), function (x) { return !x.textContent; }); }); await epeler(J, W.filter(function (l, k) { return vides[k]; })); await J.pause(500);
  } else if (q.t === 'ecrire') {
    W = await J.eval(function (a) { var m = Mots.LEX[a[0]].mot; return Array.from(a[1] < 5 ? m.toUpperCase() : m); }, [q.mot, e.age]);
    if (erreur && !q.modele) { await epeler(J, W.slice(1).concat(W[0])); await J.pause(500); await aide(J, n, e); }
    vides = await J.eval(function () { return [].map.call(document.querySelectorAll('.case'), function (x) { return !x.textContent; }); }); await epeler(J, W.filter(function (l, k) { return vides[k]; })); await J.pause(500);
  } else {
    W = q.bon || Mots.LEX[q.mot].mot.charAt(0).toUpperCase(); if (erreur) { await tape(J, '.rep:not([data-v="' + W + '"])'); await aide(J, n, e); } await tape(J, '.rep[data-v="' + W + '"]');
  }
}
async function mission(J, serie, id, neuve) {
  var liste = Mots.M[serie], i = liste.findIndex(function (m) { return m.id === id; }), n, e, f, k, debut = (await etat(J)).fois;
  await tape(J, '#missions .mission[data-i="' + i + '"]'); await J.pause(400);
  for (k = 0; k < liste[i].q.length; k++) {
    e = await etat(J); n = id + '.' + (k + 1); J.verifie(e.age === serie && e.mi === i && e.qi === k, 'question attendue ' + n + ', reçue ' + [e.age, e.mi, e.qi]); await J.controle(n);
    await question(J, e, n, J.age === 7 ? k === 0 : k % 2 === 0);      // à 7 ans, une erreur sur deux ferait redescendre à la série facile
    await J.attendre(function () { return Chasse.etat().fini; }, null, 'la réussite de ' + n);
    f = await etat(J); J.verifie(f.genre === 'bravo' && f.texte.length > 10, 'la règle est rappelée (' + n + ')'); J.verifie(f.fois === e.fois + (neuve ? 1 : 0), 'une question compte ' + (neuve ? 'une fois' : 'zéro fois') + ' pour le niveau (' + n + ', ' + e.fois + ' → ' + f.fois + ')'); await J.pause(300); await J.controle(n + ' bravo'); await tape(J, '#suivant');
  }
  await J.attendre(function () { return Chasse.etat().bravo; }, null, 'la fin de ' + id); await J.pause(700); await J.controle(id + ' fin'); await J.clic('#versCarte'); await J.pause(300); return debut;
}
module.exports = {
  pret: function () { return !!window.Chasse && !!document.querySelector('#heros svg'); },
  partie: async function (J, age) {
    var p = PLAN[age], porte = '.age[data-age="' + (p.serie < 5 ? 4 : 7) + '"]', id, c, rang = Mots.M[p.serie].findIndex(function (m) { return m.id === p.brille; });
    await J.controle('accueil'); await J.clic(porte); await J.pause(500); await J.controle('carte');
    c = await J.eval(function () { var x = document.querySelectorAll('.mission.prochain'), a = document.querySelector('#autreSerie'); return { un: x.length, i: +x[0].dataset.i, serie: Chasse.etat().age, ouvertes: document.querySelectorAll('.mission:not(.ferme)').length, autre: a.hidden ? '' : a.textContent }; });
    J.verifie(c.un === 1 && c.i === rang && c.serie === p.serie && c.ouvertes === rang + 1, age + ' : ' + JSON.stringify(c)); J.verifie((c.autre !== '') === (age !== 7), 'l’autre série : ' + c.autre); J.note('mission ' + p.brille);
    if (c.autre) { await J.clic('#autreSerie'); await J.pause(300); await J.controle('autre série'); J.verifie((await etat(J)).age === { 3: 4, 4: 3, 9: 7 }[p.serie], 'la série d’avant s’ouvre'); await J.clic('#autreSerie'); await J.pause(300); J.verifie((await etat(J)).age === p.serie, 'et on revient'); }
    for (id of p.joue) await mission(J, p.serie, id, true);
    if (age === 3) { J.verifie((await J.eval(function () { return document.querySelectorAll('.mission.fait').length; })) === 6, 'les six petites missions sont finies'); }
    if (age === 7 || age === 3) await mission(J, p.serie, p.joue[0], false);
    c = await J.eval(function () { return JSON.parse(localStorage.getItem('chasse-aux-mots')); }); p.joue.forEach(function (x) { J.verifie(c.p[p.serie][x] >= 1 && c.p[p.serie][x] <= 3, 'réussite gardée : ' + x); });
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(300); c = await J.eval(function () { return { n: document.querySelectorAll('.mission.fait').length, a: Chasse.etat().age }; });
    if (age === 3) J.verifie(c.a === 4, 'tout est fini : la porte ouvre la série suivante'); else J.verifie(c.n === p.joue.length, 'après rechargement, les étoiles sont là'); await J.controle('retour');
  }
};
