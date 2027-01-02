// Les niveaux d'essai pour outils-jeux/ages.js, en français ou en anglais : l'étape et la page « à toi » qui convient, puis des pages jouées pour de vrai, avec des erreurs voulues
// (la mauvaise tuile, le trait à l'envers), la fin de page, l'étape voisine, une page refaite, le rechargement et l'étape d'après.
'use strict';
function etat(J) { return J.eval(function () { return window.EcoleLettres.etat(); }); }
function conseil(J) { return J.eval(function () { var c = document.querySelector('#conseil'); return c.hidden ? '' : c.innerText.replace(/\u00a0/g, ' '); }); }
async function trace(J, envers) {
  var P = await J.eval(function () { return window.EcoleLettres.trait(); }), m = J.page.mouse, i; if (!P) return; if (envers) P.reverse();
  await m.move(P[0].x, P[0].y); await m.down(); for (i = 3; i < P.length; i += 3) await m.move(P[i].x, P[i].y); await m.move(P[P.length - 1].x, P[P.length - 1].y); await m.up(); await J.pause(20);
}
function texte(J, s) { return J.eval(function (s) { return document.querySelector(s).innerText.replace(/\u00a0/g, ' '); }, s); }
async function fiche(J, nom, erreur) {
  var e = await etat(J), rang = e.rang, garde = 0, c, t, dit;
  if (e.question) {
    e.q = await J.eval(function (q) { function t(x) { return window.Langues && Langues.t ? Langues.t(x) : x; } var n = {}; Object.keys(q.non).forEach(function (k) { n[k] = t(q.non[k]); }); return { texte: t(q.texte), dit: t(q.dit), oui: t(q.oui), non: n, bon: q.bon }; }, e.q); ['texte', 'dit', 'oui'].forEach(function (k) { e.q[k] = e.q[k].replace(/\u00a0/g, ' '); });
    J.verifie(await texte(J, '#qTxt') === e.q.texte, 'la question s’affiche'); J.verifie((await J.dit()).some(function (x) { return x.indexOf(e.q.dit) === 0; }), 'la question est dite : ' + e.q.dit); await J.controle(nom + ' question');
    J.verifie(await J.eval(function () { return window.EcoleLettres.trait() === null && getComputedStyle(document.querySelector('#modele .f')).visibility === 'hidden'; }), 'le modèle ne montre pas la réponse');
    if (erreur) { c = e.ordre.filter(function (x) { return x !== e.q.bon; })[0]; await J.clic('.tuile[data-c="' + e.ordre.indexOf(c) + '"]'); t = await conseil(J); J.verifie(t === e.q.non[c], 'l’erreur « ' + c + ' » est expliquée : ' + t); dit = await J.dit(); J.verifie(dit.indexOf(t) >= 0, 'et dite à voix haute'); await J.controle(nom + ' aide'); }
    await J.clic('.tuile[data-c="' + e.ordre.indexOf(e.q.bon) + '"]'); J.verifie(await texte(J, '#qTxt') === e.q.oui, 'la règle s’affiche'); await J.controle(nom + ' règle');
    if (await J.eval(function () { var b = document.querySelector('#qVa'); return !!b.getClientRects().length; })) await J.clic('#qVa'); await J.attendre(function () { return !window.EcoleLettres.etat().question; }, null, 'le tracé après la question'); await J.controle(nom + ' tracé'); erreur = false;
  } else { await J.pause(100); await J.controle(nom); }
  for (;;) {
    e = await etat(J); if (e.ecran !== 'ecrire' || e.rang !== rang) break; if (++garde > 60) throw new Error('fiche sans fin : ' + JSON.stringify(e));
    if (erreur) { erreur = false; await trace(J, true); e = await etat(J); t = await conseil(J); J.verifie(!!t && e.raison === 'sens' || e.raison === 'ok', 'un trait à l’envers reçoit un conseil (' + nom + ') : ' + e.raison); await J.controle(nom + ' conseil'); continue; }
    var f = e.fautes; await trace(J); e = await etat(J); J.verifie(e.fautes <= f, 'le bon tracé est accepté (' + nom + ', ' + e.fiche + ', trait ' + e.ti + ') : ' + e.raison);
  }
  if (rang < 2) await J.controle(nom + ' bravo');
  await J.eval(function () { var b = document.querySelector('#suivant'); if (!b.disabled) b.click(); }); await J.pause(40);
}
async function page(J, id, erreurs) {
  var i = await J.eval(function (id) { return window.EcoleLettres.pages().map(function (p) { return p.id; }).indexOf(id); }, id), n, k;
  await J.clic('.fiche[data-i="' + i + '"]'); await J.pause(60); n = (await etat(J)).total; for (k = 0; k < n; k++) await fiche(J, id + ' ' + (k + 1), k < erreurs);
  J.verifie((await etat(J)).ecran === 'fin', 'la page ' + id + ' se finit'); await J.attendre(function () { return document.querySelector('#fin').classList.contains('suiteVue'); }, null, 'les boutons de fin'); await J.pause(600); await J.controle(id + ' fin'); await J.clic('#pageSuivante'); await J.pause(200);
}
function compte(J) { return J.eval(function () { return { cran: (JSON.parse(localStorage.getItem('joueurs-crans-essai1') || '{}')['jeu-lettres'] || [0, 0]), points: window.Joueurs.compte('essai1').solde, pages: JSON.parse(localStorage.getItem('ecole-des-lettres')).pages }; }); }
module.exports = {
  pret: function () { return !!window.EcoleLettres && !!document.querySelector('#titre path'); },
  partie: async function (J, age) {
    // un petit commence par la maternelle ; ensuite une étape par année d'école
    var marche = age < 6 ? 0 : age < 7 ? 1 : age < 8 ? 2 : age < 9 ? 3 : age < 10.5 ? 4 : 5, porte = '.age[data-age="' + (age < 6 ? 4 : 7) + '"]', a, id, voisine = marche ? marche - 1 : 1;
    await J.controle('accueil'); await J.clic(porte); await J.pause(600); await J.controle('pages');
    a = await J.eval(function () { var e = window.EcoleLettres.etat(), l = window.EcoleLettres.pages(), C = e.anglais ? window.Lettres.EN : window.Lettres; return { marche: e.marche, atoi: e.atoi, id: l[e.atoi].id, ids: l.map(function (p) { return p.id; }), niveau: (C.DES[e.marche] || [])[e.atoi], vues: document.querySelectorAll('.atoi').length, ici: document.querySelectorAll('.marche.ici').length, rangs: document.querySelectorAll('.marche').length }; });
    J.verifie(a.marche === marche && a.vues === 1 && a.ici === 1 && a.rangs === 6 && (marche > 1 ? a.atoi === 0 : a.niveau <= age + 1 && a.niveau >= age - 1.2), 'étape et page « à toi » : ' + JSON.stringify(a)); J.note('étape ' + marche + ', à toi ' + a.id);
    await J.clic('.marche[data-m="' + voisine + '"]'); await J.pause(300); await J.controle('étape voisine'); J.verifie((await etat(J)).marche === voisine, 'l’étape voisine s’ouvre'); await J.clic('.marche[data-m="' + marche + '"]'); await J.pause(300); J.verifie((await etat(J)).marche === marche, 'et l’on revient');
    var plan = process.env.PAGES ? process.env.PAGES.split(',') : age < 4 ? ['tombe', 'rondtrait', 'montagne', 'lettres'] : marche === 0 ? ['ponts'] : marche === 1 ? [a.ids[0], a.ids[8]] : [a.ids[0], a.ids[a.ids.length - 1]];
    for (id of plan) await page(J, id, process.env.PAGES ? 0 : age < 4 ? 1 : 2);
    var c = await compte(J); J.verifie(c.cran[1] > 0, 'les réussites sont dites au moteur : ' + JSON.stringify(c)); J.verifie(plan.every(function (p) { return Object.keys(c.pages).some(function (s) { return c.pages[s][p]; }); }), 'les pages finies sont gardées'); J.verifie(c.points > 0, 'les pages rapportent des points');
    if (age < 4) { await page(J, plan[0], 0); var d = await compte(J); J.note('refaite ' + c.cran[1] + '→' + d.cran[1]); J.verifie(d.cran[1] === c.cran[1], 'une page déjà réussie ne compte pas comme exercice'); }
    J.note('moteur ' + JSON.stringify(c.cran) + ' points ' + c.points);
    await J.clic('#versCahier'); await J.pause(200); await J.controle('cahier'); if (marche > 1) J.verifie(await J.eval(function () { return document.querySelectorAll('.case:not(.ecrit) .mini').length === 0; }), 'le cahier ne montre pas les réponses à trouver');
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(300); await J.controle('retour'); J.verifie((await etat(J)).marche === marche, 'on retrouve son étape');
    // l'étape finie : celle d'au-dessus est proposée
    await J.eval(function () { var e = window.EcoleLettres.garde(); window.EcoleLettres.pages().forEach(function (p) { e.pages[p.s][p.id] = e.pages[p.s][p.id] || 1; }); localStorage.setItem('ecole-des-lettres', JSON.stringify(e)); });
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(300); if (age >= 5) J.verifie((await etat(J)).marche === Math.min(5, marche + 1), 'étape réussie : on entre dans celle d’au-dessus');
  }
};
