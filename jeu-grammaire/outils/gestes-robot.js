// Les mains du robot (jeu-grammaire, et jeu-orthographe qui emploie les mêmes gestes) : se tromper une fois exprès, ou répondre juste, à n'importe quelle question du cirque. Servent à jouer.js et à ages.js.
//   page : la page de Playwright ; pause(ms) ; doigt(page, sélecteur) : toucher pour de vrai (par défaut, un clic de Playwright)
'use strict';
var Z = ':is(#reponses, #zone) ';
function lire(page) {
  return page.evaluate(function () {
    var q = window.__cirque ? window.__cirque.etat.q : window.Chasse.etat().q.g;
    return { forme: q.forme, bonne: q.bonne, nb: q.options.length, permis: q.permis || 0, guide: q.guide, noms: q.noms, boites: q.boites && q.boites.length, justes: q.justes, mots: q.mots,
      cartes: q.cartes && q.cartes.map(function (c) { return c.b; }), morceaux: q.morceaux && q.morceaux.map(function (m) { return { e: m.e, nom: m.nom, ok: m.ok, o: m.o && m.o.length, ici: m.ici, bonne: m.bonne }; }) };
  });
}
function clic(page, sel) { return page.locator(sel).first().click(); }
// une faute : rend le nombre de fautes faites (plusieurs quand la question en pardonne une)
async function rater(page, pause, doigt) {
  doigt = doigt || clic; var q = await lire(page), n = 0, i, k;
  if (q.bonne >= 0) { await doigt(page, Z + 'button[data-i="' + (q.bonne + 1) % q.nb + '"]'); await pause(200); return 1; }
  for (n = 0; n <= q.permis; n++) {
    if (q.forme === 'ranger') { await doigt(page, Z + '.carte[data-c="0"]'); await pause(40); await doigt(page, Z + '.boite[data-b="' + (q.cartes[0] + 1) % q.boites + '"]'); }
    else if (q.forme === 'etiq') {
      // un piège s'il y en a, sinon une étiquette au mauvais endroit
      i = q.morceaux.findIndex(function (m) { return m.e === ''; }); k = 0;
      if (i < 0) { i = q.morceaux.findIndex(function (m) { return m.e; }); k = q.noms.findIndex(function (x) { return x !== q.morceaux[i].nom; }); await doigt(page, Z + '[data-s="' + i + '"]'); await pause(40); await doigt(page, Z + '.etiquette[data-e="' + k + '"]'); }
      else { await doigt(page, Z + '.etiquette[data-e="0"]'); await pause(40); await doigt(page, Z + '[data-s="' + i + '"]'); }
    } else if (q.forme === 'roues') { if (q.morceaux.every(function (m) { return !m.o || m.ici === m.bonne; })) await doigt(page, Z + '.roue[data-r="0"]'); await pause(40); await doigt(page, Z + '.verifier'); }
    else { var l = [], best = q.justes[0].split(' '); for (i = 0; i < best.length; i++) l.push(best[best.length - 1 - i]); await ranger(page, pause, doigt, q.mots, l); }
    await pause(200);
  }
  return n;
}
async function ranger(page, pause, doigt, mots, voulu) {
  var pris = []; for (var i = 0; i < voulu.length; i++) { var k = mots.findIndex(function (w, j) { return w === voulu[i] && pris.indexOf(j) < 0; }); pris.push(k); if (await page.locator(Z + '.rail [data-c="' + k + '"]').count()) continue; await doigt(page, Z + '.pile [data-c="' + k + '"]'); await pause(40); }
}
// tout juste, jusqu'au bout de la question (même après une faute)
async function reussir(page, pause, doigt) {
  doigt = doigt || clic; var q = await lire(page), i;
  if (q.bonne >= 0) return doigt(page, Z + 'button[data-i="' + q.bonne + '"]');
  if (q.forme === 'ranger') for (i = 0; i < q.cartes.length; i++) { if (!await page.locator(Z + '.carte[data-c="' + i + '"]').isVisible()) continue; await doigt(page, Z + '.carte[data-c="' + i + '"]'); await pause(30); await doigt(page, Z + '.boite[data-b="' + q.cartes[i] + '"]'); await pause(30); }
  else if (q.forme === 'etiq') for (i = 0; i < q.morceaux.length; i++) { var m = q.morceaux[i]; if (!m.e || m.ok) continue; if (q.noms.length > 1 && q.guide) { await doigt(page, Z + '[data-s="' + i + '"]'); await pause(30); await doigt(page, Z + '.etiquette[data-e="' + q.noms.indexOf(m.nom) + '"]'); } else { if (q.noms.length > 1) { await doigt(page, Z + '.etiquette[data-e="' + q.noms.indexOf(m.nom) + '"]'); await pause(30); } await doigt(page, Z + '[data-s="' + i + '"]'); } await pause(30); }
  else if (q.forme === 'roues') { var r = 0; for (i = 0; i < q.morceaux.length; i++) { var x = q.morceaux[i]; if (!x.o) continue; for (var t = (x.bonne - x.ici + x.o) % x.o; t > 0; t--) { await doigt(page, Z + '.roue[data-r="' + r + '"]'); await pause(30); } r++; } await doigt(page, Z + '.verifier'); }
  else {
    for (i = 0; i < 12 && await page.locator(Z + '.rail .carte').count() > 0; i++) { await doigt(page, Z + '.rail .carte'); await pause(30); }
    await ranger(page, pause, doigt, q.mots, q.justes[0].split(' '));
  }
}
module.exports = { lire: lire, rater: rater, reussir: reussir };
