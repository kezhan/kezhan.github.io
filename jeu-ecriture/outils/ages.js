// Les cinq niveaux d'essai pour outils-jeux/ages.js : la page « à toi » qui convient, puis des pages écrites pour de vrai, trait après trait, avec des erreurs voulues
// (le trait à l'envers, la mauvaise réponse écrite en entier, le mauvais accent), la fin de page, le retour à la série d'avant et le rechargement.
'use strict';
function etat(J) { return J.eval(function () { return window.CahierEcriture.etat(); }); }
async function trace(J, P, pas) {      // P : points en pixels de la page
  if (!P || !P.length) return; var m = J.page.mouse, i; await m.move(P[0].x, P[0].y); await m.down();
  for (i = pas || 3; i < P.length; i += pas || 3) await m.move(P[i].x, P[i].y);
  await m.move(P[P.length - 1].x + (P.length < 2 ? 0.5 : 0), P[P.length - 1].y); await m.up(); await J.pause(20);
}
function attendu(J) { return J.eval(function () { return window.CahierEcriture.attendu(); }); }
function conseil(J) { return J.eval(function () { var c = document.querySelector('#conseil'); return c.hidden ? '' : c.textContent.replace(/\u00a0/g, ' '); }); }
function carte(J) { return J.eval(function () { return document.querySelector('#questionTxt').textContent.replace(/\u00a0/g, ' '); }); }
async function fiche(J, nom, erreur) {      // écrit la fiche jusqu'au bout de sa dernière phase
  var e = await etat(J), rang = e.rang, garde = 0, t, P, k;
  if (e.phase === 'copie') {
    await J.controle(nom + ' phrase'); t = await carte(J); J.verifie(t === e.txt, 'la phrase à retenir se lit : ' + t);
    await J.clic('#cache'); await J.pause(100); J.verifie(await J.eval(function () { return document.body.innerText.replace(/\u00a0/g, ' ').indexOf(window.CahierEcriture.etat().txt) < 0; }), 'la phrase « ' + e.txt + ' » est bien cachée');
  } else await J.controle(nom);
  if (e.phase === 'question') J.verifie(await carte(J) === e.q.texte && (('|' + e.q.texte.split(/[ ,.…«»?]+/).join('|') + '|').indexOf('|' + e.txt + '|') < 0 || /^(marron|nez)$/.test(e.txt)), 'la question ne donne pas la réponse : ' + e.txt);
  if (erreur && e.q && Object.keys(e.q.pieges).length) for (k of Object.keys(e.q.pieges)) {
    P = await J.eval(function (m) { return window.CahierEcriture.piege(m)[0]; }, k); await trace(J, P); t = await conseil(J); var e2 = await etat(J);
    if (e2.raison === 'ok') { J.verifie(e2.ti > 0 || e2.pos > 0, 'état'); break; }      // le début est le même que la bonne réponse : la différence vient plus loin
    if (e2.fautes === 1) { J.verifie(t === e.q.pieges[k], 'écrire « ' + k + ' » au lieu de « ' + e.txt + ' » est expliqué : ' + t + ' (' + e2.raison + ')'); await J.controle(nom + ' aide'); }
  }
  if (erreur && !e.q && e.phase !== 'copie') { P = await attendu(J); if (P.length > 6) { await trace(J, P.slice().reverse()); t = await conseil(J); J.verifie(!!t, 'un trait à l’envers reçoit un conseil (' + nom + ')'); await J.controle(nom + ' aide'); } }
  for (;;) {
    e = await etat(J); if (e.ecran !== 'ecrire' || e.rang !== rang) return;
    if (++garde > 150) throw new Error('fiche sans fin : ' + JSON.stringify(e));
    if (e.fini) { if (e.q && !e.vuRegle) { t = await carte(J); if (J.verifie(t === e.q.oui, 'la règle s’affiche : ' + t)) await J.controle(nom + ' règle'); } var ph = e.phase;
      await J.attendre(function (x) { var e = window.CahierEcriture.etat(); return e.ecran !== 'ecrire' || e.rang !== x[0] || e.phase !== x[1]; }, [rang, ph], 'la suite de ' + nom); continue; }
    P = await attendu(J);
    if (erreur && e.etape === 'accents9' && e.traits > 1 && e.ti > 0 && P.length > 3 && P.length < 20) {      // l'accent retourné
      erreur = false; await trace(J, P.length > 13 ? [P[0], P[P.length - 1]] : P.map(function (p) { return { x: P[0].x + P[P.length - 1].x - p.x, y: p.y }; }), 1); t = await conseil(J); J.verifie(/accent/.test(t), 'le mauvais accent est refusé et expliqué (' + e.txt + ') : ' + t); await J.controle(nom + ' accent');
    }
    var avant = (await etat(J)).fautes; await trace(J, P, P.length < 14 ? 1 : 3); e = await etat(J); J.verifie(e.fautes === avant || !e.fautes, 'le bon tracé est accepté (' + nom + ', « ' + e.txt + ' », trait ' + e.ti + ', ' + e.phase + ') : ' + e.raison + ' ' + JSON.stringify(e.vu));
  }
}
async function pageEntiere(J, id, combien) {
  await J.page.locator('.etape').nth(await J.eval(function (id) { var a = window.CahierEcriture.serie(); return a.indexOf(id); }, id)).click(); await J.pause(60);
  var nb = (await etat(J)).nb, i; for (i = 0; i < nb; i++) { if (i >= combien) { await J.clic('#passe'); await J.pause(30); continue; } await fiche(J, id + ' ' + (i + 1), i < 2 || id === 'accents9'); }
  var e = await etat(J); if (e.ecran === 'fin') { await J.pause(700); await J.controle(id + ' fin'); await J.eval(function () { document.querySelector('#maison').click(); }); await J.pause(60); }
}
module.exports = {
  pret: function () { return !!window.CahierEcriture && !!document.querySelector('#titre path'); },
  partie: async function (J, age) {
    var serie = { 3: '3', 5: '4', 7: '7', 9: '9', 12: '9' }[age], porte = '.age[data-age="' + (age <= 5 ? 4 : 7) + '"]', a, id;
    await J.controle('accueil'); await J.clic(porte); await J.pause(500); await J.controle('pages');
    a = await J.eval(function () { return { age: window.CahierEcriture.etat().age, atoi: [].map.call(document.querySelectorAll('.etape'), function (x) { return x.classList.contains('atoi'); }).indexOf(true), autre: document.querySelector('#autreSerie').hidden ? '' : document.querySelector('#autreSerie').textContent, ids: window.CahierEcriture.serie() }; });
    J.verifie(a.age === serie && a.atoi === { 3: 0, 5: 5, 7: 2, 9: 0, 12: 10 }[age] && !!a.autre === (age !== 7 && age !== 5), 'série et page « à toi » : ' + JSON.stringify(a)); J.note('à toi ' + a.ids[a.atoi]);
    if (age === 3 || age >= 9) {
      await J.clic('#autreSerie'); await J.pause(400); await J.controle('autre série'); J.verifie(await J.eval(function () { return window.CahierEcriture.etat().age; }) === (age === 3 ? '4' : '7'), 'l’autre série s’ouvre');
      await J.clic('#autreSerie'); await J.pause(200); J.verifie(await J.eval(function () { return window.CahierEcriture.etat().age; }) === serie, 'et l’on revient');
    }
    if (process.env.PAGES && age >= 9) { for (id of process.env.PAGES.split(',')) await pageEntiere(J, id, 99); return; }      // PAGES=maj3,maj4 : ces grandes pages, en entier
    var plan = { 3: ['tombe', 'roule', 'glisse', 'saute', 'tourne', 'ondule'], 5: ['ponts'], 7: ['ronds', 'dictee'], 9: ['propres', 'accents9', 'copie', 'pluriels'], 12: ['homophones', 'verbes', 'accords', 'savants', 'dictee10'] }[age], n = age === 3 ? 2 : 3;
    for (id of plan) await pageEntiere(J, id, id === 'ronds' ? 1 : n);
    var c = await J.eval(function () { var x = JSON.parse(localStorage.getItem('joueurs-crans-essai1') || '{}')['jeu-ecriture']; return { cran: x, fait: window.CahierEcriture.garde().fait }; });
    J.verifie(!!c.cran && c.cran[1] > 0, 'les réussites sont dites au moteur : ' + JSON.stringify(c.cran)); if (age !== 7) J.verifie(plan.every(function (p) { return c.fait[serie][p]; }), 'les pages finies sont gardées : ' + JSON.stringify(c.fait[serie]));
    if (age === 3) { var avant = c.cran[1]; await pageEntiere(J, 'tombe', 2); c = await J.eval(function () { return JSON.parse(localStorage.getItem('joueurs-crans-essai1'))['jeu-ecriture'][1]; }); J.note('refaite ' + avant + '→' + c); J.verifie(c === avant, 'une page déjà réussie ne compte pas comme exercice : ' + avant + ' puis ' + c); }
    await J.eval(function () { document.querySelector('#versCarnet').click(); }); await J.pause(200); await J.controle('carnet');
    await J.page.reload(); await J.page.waitForFunction(module.exports.pret); await J.clic(porte); await J.pause(300); await J.controle('retour');
  }
};
