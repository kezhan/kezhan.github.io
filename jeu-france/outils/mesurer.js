// Mesure la fluidité du jeu comme sur une tablette modeste : Chromium, écran 1180 x 820, au toucher, processeur ralenti 4 fois.
//   (depuis la racine du site)  python3 -m http.server 8813 &
//   JEU_URL=http://localhost:8813/jeu-france/ node jeu-france/outils/mesurer.js        → un JSON sur la sortie standard
//   PASSES=7 node jeu-france/outils/mesurer.js                                          → plus de passes (5 par défaut) ; on garde la médiane
// Pour chaque moment (accueil, question avec la carte, vol du ballon, aide après une erreur, fête de fin d'étape) :
//   - parImage : temps de script, de mise en page, de calcul des styles et de tâche (fil principal) par image, en ms ;
//   - images, ips, imageLongue : nombre d'images, images par seconde, plus long écart entre deux images (ms) ;
//   - longues : tâches de plus de 50 ms (nombre, et durée de la plus longue) ;
//   - parImage.peinture et parImage.trame : temps de peinture (fil principal) et de tramage (« raster », tous fils confondus) par image,
//     lus dans la trace de Chromium ; absents si la trace n'a pas pu être prise ;
//   - toucher : délai entre le doigt posé et la fin de la première image où la page a réagi (ms).
// Ne dépend que de window.JeuFrance.etat() et .viser(), présents depuis la première version du jeu.
'use strict';
var chromium = require('playwright').chromium;
var URL = process.env.JEU_URL || 'http://localhost:8813/jeu-france/', PASSES = +process.env.PASSES || 5, RALENTI = +process.env.RALENTI || 4, FENETRE = 3000;

function dansLaPage() {
  var m = window.__mesure = { longues: [], images: null, reaction: null };
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { m.longues.push([e.startTime, e.duration]); }); }).observe({ entryTypes: ['longtask'] }); } catch (e) { /* pas de longtask */ }
  m.demarrer = function () { m.images = []; m.debut = performance.now(); performance.mark('mesure-debut'); (function image(t) { if (!m.images) return; m.images.push(t); m.raf = requestAnimationFrame(image); })(performance.now()); };
  m.arreter = function () {
    var im = m.images, fin = performance.now(), ecarts = []; m.images = null; cancelAnimationFrame(m.raf); performance.mark('mesure-fin');
    for (var i = 2; i < im.length; i++) ecarts.push(im[i] - im[i - 1]);
    var lt = m.longues.filter(function (x) { return x[0] + x[1] > m.debut && x[0] < fin; });
    return { duree: fin - m.debut, images: Math.max(1, im.length - 1), imageLongue: ecarts.length ? Math.max.apply(null, ecarts) : 0, longues: lt.length, longueMax: lt.length ? Math.max.apply(null, lt.map(function (x) { return x[1]; })) : 0 };
  };
  // délai toucher → réaction : du touchstart à la fin de la première image qui suit un changement du DOM
  m.guetter = function () {
    m.reaction = null; var t0 = null, vu = false;
    var obs = new MutationObserver(function () {
      if (t0 === null || vu) return; vu = true; obs.disconnect();
      requestAnimationFrame(function () { var c = new MessageChannel(); c.port1.onmessage = function () { m.reaction = performance.now() - t0; }; c.port2.postMessage(0); });
    });
    obs.observe(document.documentElement, { subtree: true, childList: true, attributes: true, characterData: true });
    window.addEventListener('touchstart', function debut(e) { t0 = e.timeStamp || performance.now(); window.removeEventListener('touchstart', debut, true); }, true);
  };
}

async function metriques(cdp) { var r = await cdp.send('Performance.getMetrics'), o = {}; r.metrics.forEach(function (x) { o[x.name] = x.value; }); return o; }
async function etat(p) { return p.evaluate(function () { return window.JeuFrance.etat(); }); }
async function attendre(p, phases, max) { var t = Date.now(); for (;;) { var e = await etat(p); if (phases.indexOf(e.phase) > -1) return e; if (Date.now() - t > (max || 20000)) throw new Error('phase attendue : ' + phases + ', obtenue : ' + e.phase); await p.waitForTimeout(100); } }
async function point(p, e, id) {
  if (e.carte) return p.evaluate(function (i) { return window.JeuFrance.viser(i); }, id);
  var b = await p.locator('#choix [data-id="' + id + '"]').boundingBox(); return { x: b.x + b.width / 2, y: b.y + b.height / 2 };
}
async function milieu(p, sel) { var b = await p.locator(sel).boundingBox(); return { x: b.x + b.width / 2, y: b.y + b.height / 2 }; }
// touche l'écran et rend le délai de réaction
async function toucher(p, pt) {
  await p.evaluate(function () { window.__mesure.guetter(); });
  await p.touchscreen.tap(pt.x, pt.y);
  for (var i = 0; i < 100; i++) { var r = await p.evaluate(function () { return window.__mesure.reaction; }); if (r !== null) return r; await p.waitForTimeout(50); }
  return null;
}
// observe la page pendant une fenêtre ; « avant » (facultatif) est l'action qui lance ce qu'on veut mesurer
async function fenetre(p, cdp, avant, duree) {
  var m0 = await metriques(cdp);
  await p.evaluate(function () { window.__mesure.demarrer(); });
  var delai = avant ? await avant() : undefined;
  await p.waitForTimeout(duree || FENETRE);
  var f = await p.evaluate(function () { return window.__mesure.arreter(); }), m1 = await metriques(cdp);
  function par(k) { return +(((m1[k] - m0[k]) * 1000) / f.images).toFixed(3); }
  var o = { images: f.images, ips: +(f.images / f.duree * 1000).toFixed(1), imageLongue: +f.imageLongue.toFixed(1),
    parImage: { script: par('ScriptDuration'), miseEnPage: par('LayoutDuration'), styles: par('RecalcStyleDuration'), tache: par('TaskDuration') },
    occupation: +((m1.TaskDuration - m0.TaskDuration) * 1000 / f.duree * 100).toFixed(1),      // % du temps où le fil principal travaille
    longues: f.longues, longueMax: +f.longueMax.toFixed(0) };
  if (delai !== undefined) o.toucher = delai === null ? null : +delai.toFixed(1);
  return o;
}

// lit la trace : dans chaque fenêtre (entre deux marques), le temps passé à peindre et à tramer, rapporté au nombre d'images
function peinture(trace, fenetres) {
  var ev = trace.traceEvents || trace, debuts = [], fins = [];
  ev.forEach(function (e) { if (e.name === 'mesure-debut') debuts.push(e.ts); if (e.name === 'mesure-fin') fins.push(e.ts); });
  debuts.sort(function (a, b) { return a - b; }); fins.sort(function (a, b) { return a - b; });
  fenetres.forEach(function (f, i) {
    if (!f || debuts[i] == null || fins[i] == null) return;
    var p = 0, t = 0;
    ev.forEach(function (e) {
      if (e.ph !== 'X' || !e.dur || e.ts < debuts[i] || e.ts > fins[i]) return;
      if (e.name === 'Paint' || e.name === 'PrePaint' || e.name === 'Layerize') p += e.dur; else if (e.name === 'RasterTask') t += e.dur;
    });
    f.parImage.peinture = +(p / 1000 / f.images).toFixed(3); f.parImage.trame = +(t / 1000 / f.images).toFixed(3);
  });
}

async function passe(nav) {
  var ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, deviceScaleFactor: 1, hasTouch: true }), p = await ctx.newPage(), r = {};
  await p.addInitScript(dansLaPage);
  await p.addInitScript(function () { try { if (!localStorage.getItem('france-progres')) localStorage.setItem('france-progres', JSON.stringify({ son: false, 4: { a1: 1, a2: 1, a3: 1, a4: 1, a5: 1, a6: 1, a7: 1 }, 7: { b1: 1, b2: 1, b3: 1, b4: 1, b5: 1 }, paquets: {} })); } catch (e) { /* rien */ } });
  var trace = false;
  try { await nav.startTracing(p, { categories: ['devtools.timeline', 'disabled-by-default-devtools.timeline', 'blink.user_timing'] }); trace = true; } catch (err) { /* pas de trace : on s'en passe */ }
  var cdp = await ctx.newCDPSession(p);
  await cdp.send('Performance.enable');
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });
  await p.goto(URL); await p.waitForTimeout(1500);

  // 1. l'accueil au repos, puis le toucher qui ouvre le carnet
  r.accueil = await fenetre(p, cdp);
  r.accueil.toucher = +(await toucher(p, await milieu(p, '.age[data-age="7"]'))).toFixed(1);
  await p.waitForTimeout(1500);

  // 2. le carnet → une étape avec la carte (7 ans, « Voyage en ballon ») : le toucher fait dessiner la carte
  r.ouvrirCarte = { toucher: +(await toucher(p, await milieu(p, '.tampon[data-i="5"]'))).toFixed(1) };
  var e = await attendre(p, ['quiz']); await p.waitForTimeout(1200);

  // 3. en jeu, la carte affichée, sans rien toucher
  r.jeuCarte = await fenetre(p, cdp);

  // 4. bonne réponse : le ballon vole au-dessus de la carte
  e = await etat(p); var pt = await point(p, e, e.bon);
  r.jeuVol = await fenetre(p, cdp, function () { return toucher(p, pt); });
  e = await attendre(p, ['lu', 'quiz']); if (e.phase === 'lu') { await p.touchscreen.tap.apply(p.touchscreen, Object.values(await milieu(p, '#suite'))); await attendre(p, ['quiz']); }
  await p.waitForTimeout(800);

  // 5. mauvaise réponse : l'aide s'affiche, la bonne réponse clignote
  e = await etat(p); pt = await point(p, e, e.cibles.filter(function (c) { return c !== e.bon; })[0]);
  r.jeuAide = await fenetre(p, cdp, function () { return toucher(p, pt); });

  // 6. la fête de fin d'étape : on joue toute une étape (7 ans, « Les points cardinaux ») puis on mesure dès que le carton paraît
  var b = await milieu(p, '#versCarnet'); await p.touchscreen.tap(b.x, b.y); await p.waitForTimeout(800);
  b = await milieu(p, '.tampon[data-i="0"]'); await p.touchscreen.tap(b.x, b.y); await p.waitForTimeout(800);
  await p.evaluate(function () {
    var br = document.getElementById('bravo'); window.__fete = false;
    new MutationObserver(function (l, o) { if (!br.hidden) { o.disconnect(); window.__fete = true; window.__mesure.demarrer(); } }).observe(br, { attributes: true });
  });
  var m0 = null;
  for (var tours = 0; tours < 300; tours++) {
    if (await p.evaluate(function () { return window.__fete; })) break;
    e = await etat(p);
    if (e.phase === 'observe') { b = await milieu(p, '#pret'); await p.touchscreen.tap(b.x, b.y); await p.waitForTimeout(500); continue; }
    if (e.phase === 'lu') { b = await milieu(p, '#suite'); await p.touchscreen.tap(b.x, b.y); await p.waitForTimeout(500); continue; }
    if (e.phase === 'quiz') { pt = await point(p, e, e.bon); if (e.reste === 0) m0 = await metriques(cdp); await p.touchscreen.tap(pt.x, pt.y); await p.waitForTimeout(e.reste === 0 ? 50 : 500); continue; }
    await p.waitForTimeout(50);
  }
  if (!(await p.evaluate(function () { return window.__fete; }))) throw new Error('la fête de fin d’étape n’est pas arrivée');
  // la fenêtre a démarré dans la page à l'instant où le carton est apparu ; les compteurs du processeur, eux, partent de la dernière réponse
  var mDebut = await metriques(cdp);
  await p.waitForTimeout(FENETRE);
  var f = await p.evaluate(function () { return window.__mesure.arreter(); }), mFin = await metriques(cdp);
  function par(k) { return +(((mFin[k] - mDebut[k]) * 1000) / f.images).toFixed(3); }
  r.fete = { images: f.images, ips: +(f.images / f.duree * 1000).toFixed(1), imageLongue: +f.imageLongue.toFixed(1),
    parImage: { script: par('ScriptDuration'), miseEnPage: par('LayoutDuration'), styles: par('RecalcStyleDuration'), tache: par('TaskDuration') },
    occupation: +((mFin.TaskDuration - mDebut.TaskDuration) * 1000 / f.duree * 100).toFixed(1), longues: f.longues, longueMax: +f.longueMax.toFixed(0) };
  if (m0) r.fete.tacheDepuisDerniereReponse = +((mFin.TaskDuration - m0.TaskDuration) * 1000).toFixed(0);
  // 7. le toucher sur « étape suivante » : la carte de l'étape suivante se dessine
  r.fete.toucher = +(await toucher(p, await milieu(p, '#bravoSuite'))).toFixed(1);
  if (trace) { try { peinture(JSON.parse((await nav.stopTracing()).toString()), [r.accueil, r.jeuCarte, r.jeuVol, r.jeuAide, r.fete]); } catch (err) { process.stderr.write('trace illisible : ' + err.message + '\n'); } }
  await ctx.close();
  return r;
}

function mediane(t) { t = t.filter(function (x) { return typeof x === 'number'; }).sort(function (a, b) { return a - b; }); if (!t.length) return null; var n = t.length; return n % 2 ? t[(n - 1) / 2] : +((t[n / 2 - 1] + t[n / 2]) / 2).toFixed(3); }
function fusion(liste) {           // la médiane, champ par champ
  var o = {};
  Object.keys(liste[0]).forEach(function (k) { o[k] = typeof liste[0][k] === 'object' && liste[0][k] !== null ? fusion(liste.map(function (x) { return x[k]; })) : mediane(liste.map(function (x) { return x[k]; })); });
  return o;
}

(async function () {
  var nav = await chromium.launch(), passes = [];
  for (var i = 0; i < PASSES; i++) {
    try { passes.push(await passe(nav)); process.stderr.write('passe ' + (i + 1) + '/' + PASSES + ' faite\n'); }
    catch (err) { process.stderr.write('passe ' + (i + 1) + ' ratée : ' + err.message + '\n'); }
  }
  await nav.close();
  if (!passes.length) { console.log(JSON.stringify({ erreur: 'aucune passe réussie' })); process.exit(1); }
  console.log(JSON.stringify({ url: URL, ecran: '1180x820', ralenti: RALENTI, passes: passes.length, fenetre_ms: FENETRE, unites: 'ms (médiane des passes)', mediane: fusion(passes), toutes: passes }, null, 1));
})();
