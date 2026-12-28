// node jeu-monnaie/outils/mesurer.js [adresse] : mesure la fluidité comme sur une tablette lente.
// Chromium en 1180 × 820, processeur ralenti 4 fois (CDP Emulation.setCPUThrottlingRate). Pour chaque moment du jeu :
//   – images par seconde (requestAnimationFrame compté dans la page) ;
//   – travail par image : (ScriptDuration + LayoutDuration + RecalcStyleDuration) de Performance.getMetrics, divisé par le nombre d'images ;
//   – longues tâches (PerformanceObserver « longtask », plus de 50 ms) : nombre et durée de la plus longue ;
//   – délai toucher → réaction : du pointerdown (horodatage de l'événement) à la fin de la première image
//     qui suit le premier changement de la page (MutationObserver, puis requestAnimationFrame, puis une tâche juste après) ;
//   – animations CSS en cours et images dessinées sur le canvas de la fête.
// Les moments : l'accueil au repos, la carte des étapes, en jeu au repos (tri des pièces, 4 ans), en jeu en payant (7 ans),
// la fête de fin d'étape, puis un onglet caché (rien ne doit tourner).
// Sur une machine partagée, une seule mesure à la fois :  flock /tmp/perf.lock node jeu-monnaie/outils/mesurer.js
// Les chiffres bougent d'une fois à l'autre : lancer deux fois.
'use strict';
const { chromium } = require('playwright');
const ADR = process.argv[2] || 'http://localhost:8765/jeu-monnaie/';

(async () => {
  const nav = await chromium.launch();
  const ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true });
  const p = await ctx.newPage();
  await p.route(/fonts\.g/, r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));
  await p.addInitScript(() => {
    window.__m = { images: 0, longues: [], delais: [], canvas: 0 };
    const tour = () => { window.__m.images++; requestAnimationFrame(tour); };
    requestAnimationFrame(tour);
    try { new PerformanceObserver(l => l.getEntries().forEach(e => window.__m.longues.push(Math.round(e.duration)))).observe({ entryTypes: ['longtask'] }); } catch (e) { }
    const cr = CanvasRenderingContext2D.prototype.clearRect; CanvasRenderingContext2D.prototype.clearRect = function () { window.__m.canvas++; return cr.apply(this, arguments); };
    let t0 = 0, attend = false;
    addEventListener('pointerdown', e => { t0 = e.timeStamp; attend = true; }, true);
    addEventListener('DOMContentLoaded', () => {
      new MutationObserver(() => {
        if (!attend) return; attend = false;
        const depart = t0;
        requestAnimationFrame(() => { const c = new MessageChannel(); c.port1.onmessage = () => window.__m.delais.push(Math.round(performance.now() - depart)); c.port2.postMessage(0); });
      }).observe(document.body, { subtree: true, childList: true, attributes: true, characterData: true });
    });
    if (window.speechSynthesis) Object.getPrototypeOf(speechSynthesis).speak = function () { };
  });
  const cdp = await ctx.newCDPSession(p);
  await cdp.send('Performance.enable');
  await p.goto(ADR + '?tout'); await p.waitForSelector('.age');
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
  const metriques = async () => { const m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(x => { m[x.name] = x.value; }); return m; };
  const lignes = [];
  // mesure pendant « ms » ; « gestes » est joué pendant la fenêtre
  async function fenetre(nom, ms, gestes) {
    await p.evaluate(() => { const m = window.__m; m.images = 0; m.longues = []; m.delais = []; m.canvas = 0; });
    const a = await metriques(), t = Date.now();
    if (gestes) await gestes();
    const reste = ms - (Date.now() - t); if (reste > 0) await p.waitForTimeout(reste);
    const b = await metriques(), d = (Date.now() - t) / 1000;
    const m = await p.evaluate(() => Object.assign({ anims: document.getAnimations().filter(x => x.playState === 'running').length }, window.__m));
    const travail = (b.ScriptDuration - a.ScriptDuration + b.LayoutDuration - a.LayoutDuration + b.RecalcStyleDuration - a.RecalcStyleDuration) * 1000;
    const del = m.delais.slice().sort((x, y) => x - y);
    const l = { moment: nom, 'images/s': +(m.images / d).toFixed(1), 'travail par image (ms)': +(travail / Math.max(1, m.images)).toFixed(2), 'script (ms/s)': +((b.ScriptDuration - a.ScriptDuration) * 1000 / d).toFixed(1),
      'style+mise en page (ms/s)': +((b.LayoutDuration - a.LayoutDuration + b.RecalcStyleDuration - a.RecalcStyleDuration) * 1000 / d).toFixed(1),
      'longues tâches': m.longues.length, 'la plus longue (ms)': m.longues.length ? Math.max.apply(null, m.longues) : 0,
      'toucher→réaction médian (ms)': del.length ? del[Math.floor(del.length / 2)] : '', 'max (ms)': del.length ? del[del.length - 1] : '', touchers: del.length, 'animations CSS': m.anims, 'canvas redessiné': m.canvas };
    lignes.push(l); return l;
  }
  const tap = async (sel, n = 0) => { await p.locator(sel).nth(n).tap(); };
  const pause = ms => p.waitForTimeout(ms);
  const libre = () => p.waitForFunction(() => !JeuMonnaie.etat().occupe, null, { timeout: 8000 });

  await pause(1500);
  await fenetre('accueil, au repos', 4000);
  await fenetre('accueil → carte → accueil (6 touchers)', 4500, async () => { for (let i = 0; i < 3; i++) { await tap('.age[data-age="7"]'); await pause(650); await tap('#maison'); await pause(650); } });
  await tap('.age[data-age="4"]'); await pause(1200);
  await fenetre('carte des étapes, au repos', 3000);
  // en jeu, 4 ans : le tri des pièces (une file qui bouge, deux tirelires)
  await tap('.etape[data-k="3"]'); await pause(1200);
  await fenetre('en jeu au repos (tri, 4 ans)', 4000);
  await fenetre('en jeu, on trie (4 ans)', 4000, async () => {
    for (let i = 0; i < 4; i++) { const f = await p.evaluate(() => JeuMonnaie.etat().file); if (!f || f.length < 2) break; await tap('.boite.' + f[0].cat); await pause(700); }
  });
  await tap('#maison'); await tap('#maison'); await tap('.age[data-age="7"]'); await pause(900);
  // en jeu, 7 ans : payer le compte juste, des pièces posées et reprises
  await tap('.etape[data-k="2"]'); await pause(1200);
  await fenetre('en jeu au repos (payer, 7 ans)', 3000);
  await fenetre('en jeu, on pose et reprend des pièces (7 ans)', 6000, async () => {
    for (let i = 0; i < 5; i++) { if (!await p.locator('.bourse .tas:not(.pris)').count()) break; await tap('.bourse .tas:not(.pris)'); await pause(480); }
    for (let i = 0; i < 4; i++) { if (!await p.locator('.plateau .pris-b').count()) break; await tap('.plateau .pris-b'); await pause(480); }
  });
  // une bonne réponse (gerbe de pièces), puis le clavier
  await tap('#maison'); await tap('.etape[data-k="1"]'); await pause(1200);
  await fenetre('en jeu, clavier puis bonne réponse (7 ans)', 3500, async () => {
    const s = String(await p.evaluate(() => JeuMonnaie.exercice().solution));
    for (const c of s) { await tap('.touches [data-n="' + c + '"]'); await pause(300); }
    await tap('.touches [data-n="ok"]'); await pause(1500);
  });
  await libre();
  // la fête : on finit l'étape 1 des 4 ans, puis on regarde la pluie de pièces
  await tap('#maison'); await tap('#maison'); await tap('.age[data-age="4"]'); await pause(400); await tap('.etape[data-k="0"]'); await pause(800);
  for (let i = 0; i < 2; i++) { await libre(); await tap('.num[data-n="' + await p.evaluate(() => JeuMonnaie.exercice().solution) + '"]'); await pause(2200); }
  await libre();
  await fenetre('la fête de fin d’étape (dernière réponse, bravo, pluie)', 7000, async () => {
    await tap('.num[data-n="' + await p.evaluate(() => JeuMonnaie.exercice().solution) + '"]');
    await p.waitForSelector('#bravo:not([hidden])'); await pause(3000);
  });
  await fenetre('la fête, 5 s plus tard (au repos)', 3000);
  await fenetre('la fête → étape suivante (1 toucher)', 2500, async () => { await tap('#suite'); });
  // onglet caché : plus rien ne doit tourner
  await tap('#maison'); await tap('.etape[data-k="3"]'); await pause(800);
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', { get: () => true, configurable: true }); Object.defineProperty(document, 'visibilityState', { get: () => 'hidden', configurable: true }); document.dispatchEvent(new Event('visibilitychange')); });
  await pause(300);
  await fenetre('onglet caché (tri, 4 ans)', 3000);

  console.log('Processeur ralenti 4 fois, 1180 × 820, ' + new Date().toISOString());
  const cols = Object.keys(lignes[0]);
  console.log(cols.join(' | '));
  lignes.forEach(l => console.log(cols.map(c => l[c]).join(' | ')));
  await nav.close();
})().catch(e => { console.error(e); process.exit(1); });
