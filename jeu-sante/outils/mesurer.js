// Mesure la fluidité des « petits docteurs » comme sur une tablette modeste : Chromium, écran 1180 × 820, au toucher,
// processeur ralenti 4 fois. Écrit un JSON sur la sortie standard (les messages vont sur la sortie d'erreur).
//   (depuis la racine du site)  python3 -m http.server 8811 &
//   JEU_URL=http://localhost:8811/jeu-sante/ PASSES=5 node jeu-sante/outils/mesurer.js > mesures.json
// Pour chaque scène (accueil, carte, en jeu, fête de fin de mission), sur quelques secondes :
//   images/s, écart entre deux images (médiane, 95e centile, pire), temps de script, de style, de mise en page et de tâche
//   du fil principal rapportés au nombre d'images, longues tâches (plus de 50 ms : nombre et plus longue).
// Et le délai toucher → réaction : du doigt posé à la première image qui suit le premier changement du DOM.
// On garde la médiane de plusieurs passes. Le script ne dépend d'aucune fonction du jeu (il lit l'écran) : il marche sur
// toutes les versions du jeu.
'use strict';
console.log = function () { process.stderr.write(Array.prototype.join.call(arguments, ' ') + '\n'); };   // la sortie standard est réservée au JSON
var J = require('./jouer.js');
var PASSES = +process.env.PASSES || 5, TAUX = +process.env.TAUX || 4;
function dit(t) { process.stderr.write(t + '\n'); }
function mediane(l) { var a = l.filter(function (x) { return typeof x === 'number' && isFinite(x); }).sort(function (x, y) { return x - y; }); if (!a.length) return null; var m = a.length >> 1; return a.length % 2 ? a[m] : (a[m - 1] + a[m]) / 2; }
function arrondi(x, n) { if (x === null || x === undefined) return null; var k = Math.pow(10, n === undefined ? 2 : n); return Math.round(x * k) / k; }
function centile(l, q) { var a = l.slice().sort(function (x, y) { return x - y; }); return a.length ? a[Math.min(a.length - 1, Math.floor(q * a.length))] : null; }

// la sonde posée dans la page avant le jeu : compte les images et les longues tâches, et chronomètre les réactions
function sonde() {
  var S = window.__sonde = { images: [], longues: [], actif: false };
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { S.longues.push({ t: e.startTime, d: e.duration }); }); }).observe({ entryTypes: ['longtask'] }); } catch (e) { /* rien */ }
  function image(t) { if (S.actif) S.images.push(t); requestAnimationFrame(image); }
  requestAnimationFrame(image);
  S.debut = function () { S.images = []; S.t0 = performance.now(); S.actif = true; };
  S.fin = function () { S.actif = false; var t1 = performance.now(), t0 = S.t0; return { duree: t1 - t0, images: S.images.slice(), longues: S.longues.filter(function (x) { return x.t + x.d > t0 && x.t < t1; }) }; };
  // du doigt posé à la première image après le premier changement du DOM provoqué par le clic
  S.guetter = function () {
    return new Promise(function (fini) {
      var t0 = 0, clic = false, vu = false;
      function pose(e) { t0 = e.timeStamp; removeEventListener('pointerdown', pose, true); }
      function clique() { clic = true; removeEventListener('click', clique, true); }
      addEventListener('pointerdown', pose, true); addEventListener('click', clique, true);
      var mo = new MutationObserver(function () {
        if (!clic || vu) return; vu = true; mo.disconnect();
        var tm = performance.now();
        requestAnimationFrame(function (t) { fini({ script: tm - t0, image: Math.max(t, performance.now()) - t0 }); });
      });
      mo.observe(document.documentElement, { subtree: true, childList: true, attributes: true, characterData: true });
      setTimeout(function () { if (!vu) { mo.disconnect(); removeEventListener('pointerdown', pose, true); removeEventListener('click', clique, true); fini(null); } }, 2500);
    });
  };
}

async function unePasse(nav, n) {
  var p = await J.ouvrir(nav, { w: 1180, h: 820, avant: sonde });
  var c = await J.cdp(p), R = { scenes: {}, reactions: {} };
  await c.send('Performance.enable');
  await c.send('Emulation.setCPUThrottlingRate', { rate: TAUX });
  async function compteurs() { var m = (await c.send('Performance.getMetrics')).metrics, o = {}; m.forEach(function (x) { o[x.name] = x.value; }); return o; }
  async function scene(nom, action) {
    var a = await compteurs();
    await p.evaluate(function () { window.__sonde.debut(); });
    await action();
    var s = await p.evaluate(function () { return window.__sonde.fin(); }), b = await compteurs();
    var ecarts = []; for (var k = 1; k < s.images.length; k++) ecarts.push(s.images[k] - s.images[k - 1]);
    var ni = Math.max(1, s.images.length);
    R.scenes[nom] = {
      imagesParSeconde: arrondi(1000 * s.images.length / s.duree, 1),
      ecartMedian: arrondi(mediane(ecarts), 1), ecart95: arrondi(centile(ecarts, 0.95), 1), ecartPire: arrondi(Math.max.apply(null, ecarts.concat(0)), 1),
      imagesLentes: ecarts.filter(function (x) { return x > 34; }).length,
      scriptParImage: arrondi(1000 * (b.ScriptDuration - a.ScriptDuration) / ni), styleParImage: arrondi(1000 * (b.RecalcStyleDuration - a.RecalcStyleDuration) / ni),
      miseEnPageParImage: arrondi(1000 * (b.LayoutDuration - a.LayoutDuration) / ni), tacheParImage: arrondi(1000 * (b.TaskDuration - a.TaskDuration) / ni),
      filPrincipalOccupe: arrondi(100 * 1000 * (b.TaskDuration - a.TaskDuration) / s.duree, 1),
      longuesTaches: s.longues.length, plusLongueTache: arrondi(Math.max.apply(null, s.longues.map(function (x) { return x.d; }).concat(0)), 0)
    };
  }
  async function reaction(nom, sel) {
    var b = await p.evaluate(function (s) { var e = document.querySelector(s); if (!e || !e.getClientRects().length) return null; var r = e.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, sel);
    if (!b) { dit('  (passe ' + n + ') cible introuvable pour « ' + nom + ' » : ' + sel); return; }
    // on laisse l'écran se poser : un toucher envoyé dans les dixièmes de seconde qui suivent l'apparition d'un bouton
    // est parfois perdu par le navigateur (et la version corrigée du jeu l'ignore exprès) ; s'il se perd, on recommence
    var r = null;
    for (var essai = 0; essai < 4 && !r; essai++) {
      await J.pause(650);
      await p.waitForFunction(function () { return !/\b(attend|ecoute)\b/.test(document.body.className); }, null, { timeout: 5000 }).catch(function () {});
      await p.evaluate(function () { window.__sonde.attente = window.__sonde.guetter(); });   // les guetteurs sont posés avant le toucher
      await p.touchscreen.tap(b.x, b.y);
      r = await p.evaluate(function () { return window.__sonde.attente; });
    }
    if (r) R.reactions[nom] = { script: arrondi(r.script, 1), image: arrondi(r.image, 1) }; else dit('  (passe ' + n + ') pas de réaction mesurée pour « ' + nom + ' »');
    await J.pause(350);
  }
  async function manche(mi) { var e = await J.lire(p); return { e: e, m: (await J.donnees(p, mi, e.manche)).manche }; }
  async function finir() { await J.attendre(p, function (x) { return x.continuer; }, 8000, 'manche non terminée', 'mesure'); }

  await J.pause(600);
  // 1. l'accueil (on touche d'abord un coin vide pour que le jeu soit « réveillé »)
  await p.touchscreen.tap(600, 30); await J.pause(200);
  await scene('accueil', function () { return J.pause(4000); });
  await reaction('accueil : âge → carte', '.age[data-age="4"]');
  // 2. la carte des missions
  await scene('carte', function () { return J.pause(3000); });
  await reaction('carte : mission → jeu', '.mission[data-k="0"]');
  // 3. en jeu : on frotte les mains (le doigt glisse pendant 3 secondes), puis une manche à cartes au repos
  var q = await manche(0);
  if (q.m && q.m.t === 'frotte') {
    var boite = await p.locator('#scene svg.grande').boundingBox();
    await scene('jeu : frotter', async function () {
      var t0 = Date.now(), k = 0, x, y;
      await J.doigt(p, 'touchStart', [{ x: boite.x + boite.width * 0.1, y: boite.y + boite.height * 0.2 }]);
      while (Date.now() - t0 < 3000) {
        var f = (Date.now() - t0) / 3000, ligne = Math.floor(f * 6), dans = f * 6 - ligne;
        x = boite.x + boite.width * (0.08 + 0.84 * (ligne % 2 ? 1 - dans : dans)); y = boite.y + boite.height * (0.2 + 0.13 * ligne) + (k++ % 2 ? 6 : -6);
        await J.doigt(p, 'touchMove', [{ x: x, y: y }]); await J.pause(12);
      }
      await J.doigt(p, 'touchEnd', []);
    });
    await J.frotter(p, 'mesure'); await finir();
    await reaction('jeu : Continuer → manche suivante', '#continuer');
  }
  q = await manche(0);
  var pl = await J.plan(p, q.m);
  if (pl.faux && pl.faux.length) await reaction('jeu : mauvaise réponse → aide', pl.faux[pl.faux.length - 1]);
  await scene('jeu : aide affichée', function () { return J.pause(3000); });
  await J.jouerManche(p, q.m, 'mesure'); await finir(); await J.toucher(p, '#continuer', 'mesure'); await J.pause(400);
  // les manches suivantes ; sur un choix, on mesure la bonne réponse
  for (var tour = 0; tour < 12; tour++) {
    q = await manche(0);
    if (q.e.bravo) break;
    if (q.m.t === 'choix' && !R.reactions['jeu : bonne réponse → bravo']) { pl = await J.plan(p, q.m); await reaction('jeu : bonne réponse → bravo', pl.bon); }
    else await J.jouerManche(p, q.m, 'mesure');
    await finir();
    var reste = q.e.etapes.filter(function (s, k) { return s !== 'fait' && k !== q.e.manche; }).length;
    if (reste === 0) break;   // la dernière : « Continuer » ouvre la fête
    await J.toucher(p, '#continuer', 'mesure'); await J.pause(400);
  }
  // 4. la fête de fin de mission, dès le toucher qui l'ouvre
  await J.pause(700);
  await p.waitForFunction(function () { return !/\b(attend|ecoute)\b/.test(document.body.className); }, null, { timeout: 5000 }).catch(function () {});
  var bc = await p.locator('#continuer').boundingBox();
  await scene('fête', async function () { await p.touchscreen.tap(bc.x + bc.width / 2, bc.y + bc.height / 2); await J.pause(3500); });
  if (!(await J.lire(p)).bravo) throw new Error('la fête ne s’est pas ouverte (toucher perdu) : passe écartée');
  // une seconde fête, pour le délai du toucher qui l'ouvre et celui qui la referme
  await reaction('fête : Toutes les missions → carte', '#versCarte');
  p.erreurs.forEach(function (e) { dit('  (passe ' + n + ') ' + e); });
  await p.context().close();
  return R;
}

(async function () {
  var chromium = require('playwright').chromium, nav = await chromium.launch(), passes = [];
  for (var n = 1; n <= PASSES; n++) {
    try { passes.push(await unePasse(nav, n)); dit('passe ' + n + ' sur ' + PASSES + ' faite'); } catch (e) { dit('passe ' + n + ' ratée : ' + (e && e.message)); }
  }
  await nav.close();
  var sortie = { jeu: J.URL_JEU, ecran: '1180 × 820, tactile', ralentissement: TAUX, passes: passes.length, unites: 'millisecondes (médiane des passes) ; filPrincipalOccupe en % du temps', scenes: {}, reactions: {} };
  if (passes.length) {
    Object.keys(passes[0].scenes).forEach(function (s) { sortie.scenes[s] = {}; Object.keys(passes[0].scenes[s]).forEach(function (k) { sortie.scenes[s][k] = arrondi(mediane(passes.map(function (x) { return x.scenes[s] && x.scenes[s][k]; }))); }); });
    var noms = {}; passes.forEach(function (x) { Object.keys(x.reactions).forEach(function (k) { noms[k] = 1; }); });
    Object.keys(noms).forEach(function (r) { sortie.reactions[r] = { script: arrondi(mediane(passes.map(function (x) { return x.reactions[r] && x.reactions[r].script; })), 1), image: arrondi(mediane(passes.map(function (x) { return x.reactions[r] && x.reactions[r].image; })), 1), pire: arrondi(Math.max.apply(null, passes.map(function (x) { return x.reactions[r] ? x.reactions[r].image : 0; })), 1) }; });
  }
  if (J.soucis.length) sortie.anomalies = J.soucis.slice();
  process.stdout.write(JSON.stringify(sortie, null, 2) + '\n');
  process.exit(passes.length ? 0 : 1);
})();
