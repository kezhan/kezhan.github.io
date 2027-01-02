// Les mains du robot de la chasse aux mots : répondre à n'importe quelle question, avec ou sans faute voulue. Servent à jouer.js et à ages.js.
//   page : la page de Playwright ; q : Chasse.etat().q ; doigt(page, sélecteur) : toucher pour de vrai ; aide() : appelé après la faute, pour lire l'explication
'use strict';
var gestes = require('../../jeu-grammaire/outils/gestes-robot.js');
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
// ce que la page sait de la bonne réponse
function lire(page) {
  return page.evaluate(function () {
    var e = Chasse.etat(), q = e.q, L = Chasse.anglais ? Mots.EN.LEX : Mots.LEX, haut = !Chasse.anglais && (e.age === 3 || e.age === 4), r = { t: q.t }, w = q.mot && L[q.mot] ? L[q.mot].mot : '';
    if (q.t === 'syllabes') r.n = L[q.mot].syll.length;
    else if (q.t === 'ecrire') { r.tuiles = Array.from(haut ? w.toUpperCase() : w); r.modele = !!q.modele; }
    else if (q.t === 'dictee') r.tuiles = q.blocs || Array.from(q.ecrit);
    else if (q.t === 'trous' || q.t === 'faute') r.trous = Mots.morceaux(q).filter(function (x) { return x.bon; });
    else if (q.t === 'montre') r.bon = q.mot; else if (q.t === 'jumelle') r.bon = q.lettre;
    else if (q.t === 'lettre') r.bon = haut ? w.charAt(0).toUpperCase() : w.charAt(0);
    else if (q.t === 'debut') r.bon = q.choix.filter(function (c) { return L[c].son === L[q.mot].son; })[0];
    else if (q.t !== 'geste') r.bon = q.bon || q.choix[0];
    return r;
  });
}
async function repondre(page, fauter, doigt, aide) {
  var q = await lire(page), i, T, W, pleines; function d(s) { return doigt(page, s); }
  function rep(v) { return '#zone .rep[data-v="' + v + '"]'; } function tuile(l) { return '.tuiles .tuile[data-l="' + l + '"]:not(:disabled)'; }
  if (q.t === 'geste') {
    if (fauter) { await gestes.rater(page, pause, doigt); await aide(); }
    return gestes.reussir(page, pause, doigt);
  }
  if (q.t === 'syllabes') {
    async function taper(k) { for (var j = 0; j < k; j++) { await d('.tam'); await pause(60); } await d('#zone .fini'); }
    if (fauter) { await taper(q.n + 1); await aide(); for (i = 0; i < 80 && await page.evaluate(function () { return Chasse.etat().occupe; }); i++) await pause(80); }
    return taper(q.n);
  }
  if (q.tuiles) {
    W = q.tuiles;
    if (fauter) {
      if (q.modele) await d(tuile(W.filter(function (l) { return l !== W[0]; })[0]));
      else { T = W.slice(1).concat(W[0]); if (T.join('|') === W.join('|')) T = W; for (i = 0; i < T.length; i++) { await d(tuile(T[i])); await pause(40); } await pause(500); }
      await aide();
    }
    pleines = await page.evaluate(function () { return [].map.call(document.querySelectorAll('.cases .case'), function (c) { return c.textContent; }); });
    for (i = 0; i < W.length; i++) if (!pleines[i]) { await d(tuile(W[i])); await pause(40); }
    return;
  }
  if (q.t === 'trous') {
    T = q.trous; if (fauter) { for (i = 0; i < T.length; i++) await d(rep(i === T.length - 1 ? T[i].choix.filter(function (c) { return c !== T[i].bon; })[0] : T[i].bon)); await d('#zone .verifier'); await aide(); await d(rep(T[T.length - 1].bon)); }
    else for (i = 0; i < T.length; i++) await d(rep(T[i].bon));
    return d('#zone .verifier');
  }
  if (q.t === 'faute') {
    if (fauter) { await d('.motPhrase:not([data-faute])'); await aide(); }
    await d('.motPhrase[data-faute]'); await pause(250); return d(rep(q.trous[0].bon));
  }
  if (await page.locator(rep(q.bon)).count() !== 1) throw new Error('il faut une bonne réponse, une seule : ' + JSON.stringify(q));
  if (fauter) { await d('#zone .rep:not([data-v="' + q.bon + '"])'); await aide(); }
  return d(rep(q.bon));
}
module.exports = { lire: lire, repondre: repondre };
