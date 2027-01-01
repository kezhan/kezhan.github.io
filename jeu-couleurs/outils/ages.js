// Les âges d'essai pour outils-jeux/ages.js : la série ouverte, les paliers ; à 9 et 12 ans, les dix défis de la série difficile en entier, au doigt,
// avec des erreurs voulues sur chacun. resoudre et tromper servent aussi à outils/jouer.js.
'use strict';
// le défi affiché, retrouvé par sa consigne (les variantes changent d'une série à l'autre)
function defi(page) {
  return page.evaluate(function () {
    var net = function (t) { return t.replace(/\u00a0/g, ' ').trim(); }, dit = net(document.querySelector('#consigne').textContent), f = null;
    Defis[9].forEach(function (d) { Defis.formes(d).forEach(function (x) { if (net(x.dit) !== dit) return; if (x.genre === 'fonds') { var r = document.querySelectorAll('#trio rect[width="53"]'); if (r.length && ![].every.call(r, function (e, i) { return parseInt(e.getAttribute('fill').slice(1, 3), 16) === x.gris[i]; })) return; } if (x.genre === 'panneaux' && !x.liste.every(function (p) { return [].some.call(document.querySelectorAll('#poste [aria-label]'), function (e) { return e.getAttribute('aria-label') === 'Panneau ' + p[0] + ' sur ' + p[1]; }); })) return; f = x; }); }); return f ? JSON.parse(JSON.stringify(f)) : null;
  });
}
async function tape(page, s) {
  var b = await page.locator(s).first().boundingBox(); if (!b) throw new Error('pas à l\'écran : ' + s);
  await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); await new Promise(function (r) { setTimeout(r, 40); });
}
async function regler(page, c) {
  for (var i = 0; i < 3; i++) for (var n = 0; n < 6; n++) {
    var v = +(await page.textContent('.molette[data-canal="' + i + '"] output')); if (v === c[i]) break;
    await tape(page, '.molette[data-canal="' + i + '"] .' + (v < c[i] ? 'plus' : 'moins'));
    await page.waitForFunction(function (a) { return +document.querySelector('.molette[data-canal="' + a[0] + '"] output').textContent !== a[1]; }, [i, v], { timeout: 4000 });
  }
}
// la place d'un quartier du cercle : son milieu, pas celui de sa boîte
async function quartier(page, i) {
  var b = await page.locator('.roue').boundingBox(), c = Math.min(b.width, b.height) / 300, a = (i * 30 - 90) * Math.PI / 180;
  await page.touchscreen.tap(b.x + b.width / 2 + 118 * c * Math.cos(a), b.y + b.height / 2 + 118 * c * Math.sin(a)); await new Promise(function (r) { setTimeout(r, 60); });
}
// une n-ième erreur sur ce défi ; rend false s'il n'y a plus d'erreur à faire
async function tromper(page, d, n) {
  if (d.cible) { await regler(page, d.genre === 'blanc' && !n ? [255, 255, 255] : [[0, 0, 0], [51, 0, 51], [255, 51, 0]][n]); await tape(page, '#valider'); return true; }
  if (d.genre === 'choix') { await tape(page, '.carte[data-v="' + d.autres[n].join() + '"]'); return true; }
  if (d.genre === 'cercle') { await quartier(page, [2, 6, 10].concat([1, 3, 5]).filter(function (i) { return i !== (d.de + 6) % 12; })[n]); return true; }
  if (d.genre === 'fonds') { var l = ['0,1', '1,2', '0,2'].filter(function (x) { return x !== d.bon.join(); })[n]; if (!l) return false; await tape(page, '.carte[data-v="' + l + '"]'); return true; }
  await tape(page, '.carte[data-v="' + (3 - n % 2) + '"]'); return true;
}
async function resoudre(page, d) {
  if (d.cible) { await regler(page, d.cible); await tape(page, '#valider'); }
  else if (d.genre === 'cercle') await quartier(page, (d.de + 6) % 12);
  else if (d.genre === 'panneaux') for (var i = 0; i < 4; i++) await tape(page, '.carte[data-v="' + i + '"]');
  else await tape(page, '.carte[data-v="' + d.bon.join() + '"]');
  await page.waitForSelector('#bravo:not([hidden])', { timeout: 9000 });
}
var vu = function (J) { return J.eval(function () { return { serie: document.body.dataset.serie, facile: !document.querySelector('#plusFacile').hidden, difficile: !document.querySelector('#plusDifficile').hidden, n: document.querySelectorAll('#progres li').length }; }); };
var avis = function (J) { return J.eval(function () { return (Joueurs.crans(Joueurs.actif().id).g['jeu-couleurs'] || [0, 0]).slice(0, 2).join('/'); }); };
module.exports = {
  defi: defi, tromper: tromper, resoudre: resoudre, tape: tape,
  pret: function () { return !!window.Defis && !!Defis[9] && !!document.documentElement.getAttribute('data-palier'); },
  partie: async function (J, age) {
    var porte = await J.eval(function () { return document.documentElement.getAttribute('data-palier'); }), voulu = age < 6 ? '4' : age < 9 ? '7' : '9', c, d, k, n, a, m;
    await J.pause(300); await J.controle('accueil'); await J.clic('.age[data-age="' + porte + '"]'); await J.pause(500);
    c = await vu(J); J.verifie(c.serie === voulu && c.facile === (voulu !== '4') && c.difficile === (voulu === '4') && c.n === 10, 'série ' + c.serie + ' (attendue ' + voulu + ') : ' + JSON.stringify(c)); J.note('série ' + c.serie); await J.controle('defi 1');
    if (voulu !== '9') return;
    await tape(J.page, '#plusFacile'); await J.pause(400); c = await vu(J); J.verifie(c.serie === '7' && c.facile && c.difficile, 'on redescend : ' + JSON.stringify(c)); await J.controle('paliers');
    await tape(J.page, '#plusDifficile'); await J.pause(400); J.verifie((await vu(J)).serie === '9', 'on remonte');
    for (k = 0; k < 10; k++) {
      d = await defi(J.page); if (!J.verifie(!!d, 'défi ' + (k + 1) + ' : consigne inconnue')) return;
      a = await avis(J); if (k) await J.controle('defi ' + (k + 1));
      for (n = 0; n < (k % 2 ? 1 : 3); n++) if (await tromper(J.page, d, n)) {
        await J.pause(250); m = await J.eval(function () { var x = document.querySelector('#aide'); return x.hidden ? '' : x.textContent; }); J.verifie(m && await J.eval(function () { return document.querySelector('#bravo').hidden; }), d.genre + ' : pas d\'aide après l\'erreur ' + (n + 1));
        if (n !== 1) await J.controle('defi ' + (k + 1) + ' erreur ' + (n + 1));
      }
      await resoudre(J.page, d); J.verifie(await avis(J) !== a, d.genre + ' : le niveau n\'a pas bougé'); await J.pause(200); await J.controle('defi ' + (k + 1) + ' bravo');
      await tape(J.page, '#suivant'); await J.pause(300);
    }
    await J.pause(400); m = await J.eval(function () { var t = JSON.parse(localStorage.getItem('labo-couleurs')); return { ecran: document.body.dataset.ecran, tour: t.tour[9], ou: t.ou[9], paquet: !document.querySelector('#paquet').hidden, solde: Joueurs.compte(Joueurs.actif().id).solde }; });
    J.verifie(m.ecran === 'fin' && m.tour === 1 && m.ou === 0 && m.paquet && m.solde > 0, 'la fin : ' + JSON.stringify(m)); await J.controle('fin'); J.note('dix défis, niveau ' + await avis(J) + ', ' + m.solde + ' points');
  }
};
