// Mesure la fluidité du jeu comme sur une tablette lente : Chromium, 1180x820, toucher, processeur ralenti 4 fois (CDP).
//   (depuis la racine du site)  python3 -m http.server 8812 &
//   node jeu-grammaire/outils/mesurer.js            → JSON sur la sortie standard
//   JEU_URL=http://localhost:8812/jeu-grammaire/ PASSES=5 node jeu-grammaire/outils/mesurer.js
// Pour chaque scène (accueil à l'arrivée puis posé, programme, en jeu, fête de fin) :
//   - au repos, sans rien injecter qui force des images : temps du fil principal par seconde (TaskDuration, ScriptDuration,
//     LayoutDuration, RecalcStyleDuration de Performance.getMetrics), temps processeur du processus GPU (composition et tramage,
//     SystemInfo.getProcessInfo), nombre d'animations CSS en cours, longues tâches ;
//   - avec un compteur d'images (requestAnimationFrame) : images par seconde, plus long intervalle, coût par image ;
//   - le délai toucher → réaction : du toucher (horodatage de l'événement) à la première image peinte après que le DOM a changé.
// Médiane de plusieurs passes (PASSES, 3 par défaut). Ne dépend que du DOM du jeu et de window.__cirque.etat.q.bonne.
'use strict';
var chromium = require('playwright').chromium;
var URL = process.env.JEU_URL || 'http://localhost:8812/jeu-grammaire/';
var cdpNav = null;
var PASSES = +process.env.PASSES || 3, RALENTI = +process.env.RALENTI || 4, DUREE = +process.env.DUREE || 3000;

function mediane(t) { var a = t.filter(function (x) { return typeof x === 'number' && isFinite(x); }).sort(function (x, y) { return x - y; }); if (!a.length) return null; var m = a.length >> 1; return a.length % 2 ? a[m] : (a[m - 1] + a[m]) / 2; }
function arrondi(x, n) { if (x === null || x === undefined) return null; var k = Math.pow(10, n === undefined ? 1 : n); return Math.round(x * k) / k; }

async function metriques(cdp) {
  var m = (await cdp.send('Performance.getMetrics')).metrics, o = {};
  m.forEach(function (x) { o[x.name] = x.value; });
  return o;
}
// le fil principal au repos pendant `ms` : rien n'est injecté, on lit seulement les compteurs du navigateur
// temps processeur des processus du navigateur. Le processus GPU fait la composition et le tramage : c'est là que se voit le coût
// des animations « gratuites » pour le fil principal. (Le processus de rendu, lui, compte aussi le fil qui simule le ralentissement.)
async function processeur() {
  var o = { gpu: NaN, rendu: NaN };
  try { var i = await cdpNav.send('SystemInfo.getProcessInfo'); o = { gpu: 0, rendu: 0 }; i.processInfo.forEach(function (p) { if (/gpu/i.test(p.type)) o.gpu += p.cpuTime; else if (/renderer/i.test(p.type)) o.rendu += p.cpuTime; }); } catch (e) { /* tant pis */ }
  return o;
}
async function repos(page, cdp, ms) {
  await page.evaluate(function () { window.__longues = []; });
  var a = await metriques(cdp), ca = await processeur(), t0 = Date.now();
  await page.waitForTimeout(ms);
  var b = await metriques(cdp), cb = await processeur(), s = (Date.now() - t0) / 1000;
  var l = await page.evaluate(function () { return { longues: window.__longues.slice(), anims: document.getAnimations ? document.getAnimations().filter(function (x) { return x.playState === 'running'; }).length : -1 }; });
  return {
    gpu_ms_par_s: (cb.gpu - ca.gpu) * 1000 / s, rendu_ms_par_s_avec_le_ralentisseur: (cb.rendu - ca.rendu) * 1000 / s,
    tache_ms_par_s: (b.TaskDuration - a.TaskDuration) * 1000 / s, script_ms_par_s: (b.ScriptDuration - a.ScriptDuration) * 1000 / s,
    style_ms_par_s: (b.RecalcStyleDuration - a.RecalcStyleDuration) * 1000 / s, mise_en_page_ms_par_s: (b.LayoutDuration - a.LayoutDuration) * 1000 / s,
    recalculs_style_par_s: (b.RecalcStyleCount - a.RecalcStyleCount) / s, mises_en_page_par_s: (b.LayoutCount - a.LayoutCount) / s,
    animations_en_cours: l.anims, longues_taches: l.longues.length, plus_longue_tache_ms: l.longues.length ? Math.max.apply(null, l.longues) : 0
  };
}
// les images : un compteur requestAnimationFrame pendant `ms` ; `action` (facultative) est lancée juste après le départ
async function images(page, cdp, ms, action) {
  await page.evaluate(function () {
    window.__longues = []; window.__im = { t: [], stop: false };
    (function pas(t) { window.__im.t.push(t); if (!window.__im.stop) requestAnimationFrame(pas); })(performance.now());
  });
  var a = await metriques(cdp), ca = await processeur();
  if (action) await action();
  await page.waitForTimeout(ms);
  var b = await metriques(cdp), cb = await processeur();
  var r = await page.evaluate(function () {
    window.__im.stop = true;
    var t = window.__im.t, d = [], i; for (i = 1; i < t.length; i++) d.push(t[i] - t[i - 1]);
    d.sort(function (x, y) { return x - y; });
    return { n: d.length, duree: t[t.length - 1] - t[0], max: d[d.length - 1] || 0, p95: d[Math.floor(d.length * 0.95)] || 0, lentes: d.filter(function (x) { return x > 34; }).length, longues: window.__longues.slice() };
  });
  var n = Math.max(1, r.n);
  return {
    images_par_s: r.n * 1000 / Math.max(1, r.duree), gpu_ms_par_s: (cb.gpu - ca.gpu) * 1000 * 1000 / Math.max(1, r.duree), intervalle_p95_ms: r.p95, intervalle_max_ms: r.max, images_de_plus_de_34_ms: r.lentes,
    tache_ms_par_image: (b.TaskDuration - a.TaskDuration) * 1000 / n, script_ms_par_image: (b.ScriptDuration - a.ScriptDuration) * 1000 / n,
    style_ms_par_image: (b.RecalcStyleDuration - a.RecalcStyleDuration) * 1000 / n, mise_en_page_ms_par_image: (b.LayoutDuration - a.LayoutDuration) * 1000 / n,
    longues_taches: r.longues.length, plus_longue_tache_ms: r.longues.length ? Math.max.apply(null, r.longues) : 0
  };
}
// le délai toucher → réaction : horodatage du premier événement du toucher, puis première image peinte après un changement du DOM
async function toucher(page, selecteur) {
  var el = page.locator(selecteur).first(), boite = await el.boundingBox();
  if (!boite) throw new Error('rien à toucher : ' + selecteur);
  await page.evaluate(function () {
    window.__tap = { t0: 0, t1: 0 };
    var noter = function (e) { if (!window.__tap.t0) window.__tap.t0 = e.timeStamp; };
    ['pointerdown', 'touchstart', 'mousedown'].forEach(function (n) { window.addEventListener(n, noter, { capture: true, once: true, passive: true }); });
    var mo = new MutationObserver(function () {
      mo.disconnect();
      // la première image après le changement : rAF (avant la peinture) puis une tâche (après la peinture)
      requestAnimationFrame(function () { var c = new MessageChannel(); c.port1.onmessage = function () { window.__tap.t1 = performance.now(); }; c.port2.postMessage(0); });
    });
    mo.observe(document.body, { subtree: true, childList: true, attributes: true, characterData: true });
  });
  await page.touchscreen.tap(boite.x + boite.width / 2, boite.y + boite.height / 2);
  await page.waitForFunction(function () { return window.__tap.t1 > 0; }, null, { timeout: 8000 });
  return page.evaluate(function () { return window.__tap.t1 - window.__tap.t0; });
}
async function bonne(page) { return page.evaluate(function () { return window.__cirque.etat.q.bonne; }); }
async function attendreQuestion(page, k) { await page.waitForFunction(function (n) { var e = window.__cirque.etat; return e.ecran === 'piste' && e.k === n && !e.verrou; }, k, { timeout: 15000 }); }

async function passe(nav) {
  var ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true, deviceScaleFactor: 1 });
  var page = await ctx.newPage(), cdp = await ctx.newCDPSession(page), o = {};
  await page.addInitScript(function () {
    window.__longues = [];
    try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { window.__longues.push(e.duration); }); }).observe({ entryTypes: ['longtask'] }); } catch (e) { /* pas de longtask ici */ }
  });
  await cdp.send('Performance.enable');
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });
  await page.goto(URL); await page.waitForTimeout(1500);

  // l'accueil à l'arrivée (ses animations jouent), puis posé : on attend au plus 12 s que les animations finies se terminent
  // (sur une version où elles tournent en boucle, l'attente échoue et les deux mesures disent la même chose)
  o.accueil = { arrivee: { repos: await repos(page, cdp, DUREE), images: await images(page, cdp, DUREE) } };
  try { await page.waitForFunction(function () { return document.getAnimations().filter(function (x) { return x.playState === 'running'; }).length === 0; }, null, { timeout: 12000 }); } catch (e) { /* boucle sans fin */ }
  await page.waitForTimeout(300);
  o.accueil.repos = await repos(page, cdp, DUREE); o.accueil.images = await images(page, cdp, DUREE);
  o.accueil.toucher_ms = await toucher(page, '.age[data-age="4"]');
  await page.waitForTimeout(800);
  o.programme = { repos: await repos(page, cdp, DUREE), images: await images(page, cdp, DUREE) };
  o.programme.toucher_ms = await toucher(page, '.affiche:not([disabled])');
  await attendreQuestion(page, 1); await page.waitForTimeout(900);
  o.jeu = { repos: await repos(page, cdp, DUREE), images: await images(page, cdp, DUREE) };
  // une erreur (l'aide s'affiche), puis la bonne réponse (confettis, étoile, question suivante)
  var b = await bonne(page);
  o.jeu.toucher_faux_ms = await toucher(page, '#reponses button[data-i="' + (b ? 0 : 1) + '"]');
  await page.waitForTimeout(700);
  o.jeu.toucher_juste_ms = await toucher(page, '#reponses button[data-i="' + b + '"]');
  await page.waitForTimeout(400);
  await page.locator('#continuer').tap();
  // la suite de l'étape, sans erreur ; on mesure les images pendant une bonne réponse (confettis + passage à la question suivante)
  var k = 2, justes = [], fini = false, vu = false;
  while (!fini && k < 20) {
    await attendreQuestion(page, k); await page.waitForTimeout(500);
    b = await bonne(page);
    var sel = '#reponses button[data-i="' + b + '"]';
    if (!vu) { vu = true; o.jeu.pendant_une_bonne_reponse = await images(page, cdp, 2600, function () { return page.locator(sel).tap(); }); }
    else {
      var dernier = await page.evaluate(function () { var e = window.__cirque.etat, r = e.regle; return e.premiers + 1 >= r.objectif || e.resultats.length + 1 >= r.total; });
      if (dernier) {
        // la dernière bonne réponse : la question se termine, puis la fête (carton, étoiles, confettis)
        o.fete = { images: await images(page, cdp, 5200, function () { return page.locator(sel).tap(); }) };
        fini = true;
      } else justes.push(await toucher(page, sel));
    }
    k++;
  }
  o.jeu.toucher_juste_suivants_ms = mediane(justes);
  await page.waitForSelector('#bravo:not([hidden])', { timeout: 8000 });
  await page.waitForTimeout(2500);
  o.fete.repos_apres = await repos(page, cdp, DUREE);
  o.fete.toucher_ms = await toucher(page, '#bravo .boutons button:not([hidden])');
  await ctx.close();
  return o;
}

function fusion(liste) {       // médiane champ par champ
  var o = {};
  Object.keys(liste[0]).forEach(function (c) {
    var v = liste.map(function (x) { return x[c]; });
    o[c] = v[0] !== null && typeof v[0] === 'object' ? fusion(v) : arrondi(mediane(v), 2);
  });
  return o;
}

(async function () {
  var nav = await chromium.launch(), passes = [];
  try {
    cdpNav = await nav.newBrowserCDPSession();
    for (var i = 0; i < PASSES; i++) { passes.push(await passe(nav)); process.stderr.write('passe ' + (i + 1) + '/' + PASSES + '\n'); }
  } finally { await nav.close(); }
  console.log(JSON.stringify({ url: URL, ecran: '1180x820', ralenti: RALENTI, passes: PASSES, mediane: fusion(passes) }, null, 1));
})().catch(function (e) { console.error(e); process.exit(1); });
