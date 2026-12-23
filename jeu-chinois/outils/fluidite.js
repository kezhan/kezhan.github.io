// node outils/fluidite.js [http://localhost:8731/jeu-chinois/]
// Mesure la fluidité comme sur une tablette modeste : processeur ralenti 4 fois (CDP Emulation.setCPUThrottlingRate), écran 1180 x 820 à 2 pixels par point.
//  - pendant la démonstration animée de 熊 (14 traits) : temps de script par image, images de plus de 20 ms ;
//  - pendant le tracé au doigt : temps de script par mouvement, et délai entre le mouvement du doigt et l'encre posée sur la feuille.
// Les chiffres valent pour comparer deux versions sur la même machine, pas comme mesure absolue d'une vraie tablette.
'use strict';
var chromium = require('playwright').chromium;
var URL_JEU = process.argv[2] || 'http://localhost:8731/jeu-chinois/';
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
function med(a) { a = a.slice().sort(function (x, y) { return x - y; }); return a.length ? a[Math.floor(a.length / 2)] : 0; }
function p95(a) { a = a.slice().sort(function (x, y) { return x - y; }); return a.length ? a[Math.floor(a.length * 0.95)] : 0; }

(async function () {
  var nav = await chromium.launch(), ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, deviceScaleFactor: +(process.env.DPR || 2), hasTouch: true }), page = await ctx.newPage();
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });
  // les sondes : durée de chaque image, et pour chaque mouvement du doigt, l'instant où de l'encre est posée
  await page.addInitScript(function () {
    var S = window.__sonde = { images: [], delais: [], gestion: [], attente: null, t0: 0 };
    (function boucle(h) { if (S.t0) S.images.push(h - S.t0); S.t0 = h; requestAnimationFrame(boucle); })(0);
    document.addEventListener('pointermove', function (e) { if (e.target.id === 'vif' && S.attente == null) S.attente = performance.now(); }, true);
    var fill = CanvasRenderingContext2D.prototype.fill;
    CanvasRenderingContext2D.prototype.fill = function () { var r = fill.apply(this, arguments); if (S.attente != null && this.canvas.id === 'vif') { S.delais.push(performance.now() - S.attente); S.attente = null; } return r; };
  });
  await page.goto(URL_JEU); await page.waitForFunction('window.__pinceau');
  var cdp = await ctx.newCDPSession(page);
  await cdp.send('Performance.enable');
  async function metriques() { var m = (await cdp.send('Performance.getMetrics')).metrics, o = {}; m.forEach(function (x) { o[x.name] = x.value; }); return o; }
  await page.click('.age[data-age="7"]'); await page.click('.etape[data-i="13"]');
  await page.waitForFunction(function () { return window.__pinceau.J.liste.length > 0; });
  if (process.env.CSS) await page.addStyleTag({ content: process.env.CSS });   // pour essayer une idée sans toucher au jeu
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });

  // 1. la démonstration animée (elle part toute seule en mode « demo »)
  await page.evaluate(function () { window.__pinceau.T.demoTout(); window.__sonde.images = []; });
  var a = await metriques(); await pause(6000); var b = await metriques();
  var im = await page.evaluate(function () { return window.__sonde.images.slice(); });
  console.log('Démonstration animée (6 s, processeur ÷ 4)');
  console.log('  images : ' + im.length + ', soit ' + (im.length / 6).toFixed(1) + ' par seconde ; médiane ' + med(im).toFixed(1) + ' ms, 95e centile ' + p95(im).toFixed(1) + ' ms, de plus de 20 ms : ' + im.filter(function (x) { return x > 20; }).length + ', de plus de 34 ms : ' + im.filter(function (x) { return x > 34; }).length);
  console.log('  script par image : ' + ((b.ScriptDuration - a.ScriptDuration) * 1000 / im.length).toFixed(2) + ' ms ; tâches par image : ' + ((b.TaskDuration - a.TaskDuration) * 1000 / im.length).toFixed(2) + ' ms');

  if (process.env.SEULEMENT === 'demo') { await nav.close(); return; }
  // 2. le tracé : les traits de 熊 l'un après l'autre, 60 mouvements par trait, un toutes les 8 ms environ
  await page.evaluate(function () { var T = window.__pinceau.T; T.recommence(); });
  await pause(400);
  var n = 0, total = 0, delais = [], script = 0, taches = 0, duree = 0;
  for (var k = 0; k < 14; k++) {
    var pts = await page.evaluate(function () { return window.__pinceau.T.attendu(); });
    if (!pts) break;
    var fin = [], i, j;
    for (i = 0; i < pts.length - 1; i++) for (j = 0; j < 12; j++) fin.push([pts[i][0] + (pts[i + 1][0] - pts[i][0]) * j / 12, pts[i][1] + (pts[i + 1][1] - pts[i][1]) * j / 12]);
    fin.push(pts[pts.length - 1]);
    await page.mouse.move(fin[0][0], fin[0][1]); await page.mouse.down();
    await page.evaluate(function () { window.__sonde.delais = []; window.__sonde.images = []; });
    var m0 = await metriques(), t0 = Date.now();
    for (i = 1; i < fin.length; i++) await page.mouse.move(fin[i][0], fin[i][1]);
    var m1 = await metriques(); duree += Date.now() - t0;
    var s = await page.evaluate(function () { return { d: window.__sonde.delais.slice(), im: window.__sonde.images.length }; });
    await page.mouse.up(); await pause(500);
    delais = delais.concat(s.d); script += m1.ScriptDuration - m0.ScriptDuration; taches += m1.TaskDuration - m0.TaskDuration; n += fin.length - 1; total += s.im;
  }
  var fait = await page.evaluate(function () { return window.__pinceau.T.i; });
  console.log('Tracé au doigt (' + n + ' mouvements sur ' + fait + ' traits de 熊, processeur ÷ 4)');
  console.log('  délai doigt → encre : médiane ' + med(delais).toFixed(2) + ' ms, 95e centile ' + p95(delais).toFixed(2) + ' ms, maximum ' + Math.max.apply(null, delais.concat([0])).toFixed(2) + ' ms (' + delais.length + ' mesures)');
  console.log('  script par mouvement : ' + (script * 1000 / n).toFixed(3) + ' ms ; script par image : ' + (script * 1000 / Math.max(total, 1)).toFixed(2) + ' ms ; tâches par image : ' + (taches * 1000 / Math.max(total, 1)).toFixed(2) + ' ms');
  await nav.close();
})().catch(function (e) { console.error(e); process.exit(1); });
