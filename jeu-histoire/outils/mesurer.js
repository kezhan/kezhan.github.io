#!/usr/bin/env node
/* Mesure la fluidité de « La machine à remonter le temps » avec le processeur ralenti 4 fois.
 *
 * Usage :
 *   node jeu-histoire/outils/mesurer.js [--url http://hote:port/jeu-histoire/] [--passes 3] [--ralenti 4]
 *   (sur une machine partagée : flock /tmp/claude-perf.lock node jeu-histoire/outils/mesurer.js)
 *
 * Sans --url, le script sert lui-même le dépôt sur un port libre, puis s'arrête.
 * Pour chaque écran (accueil, tableau de bord, voyage, scène, tableau, fête de fin), il relève sur ~3 s :
 *   - le temps de script par image (ScriptDuration / nombre d'images) et le temps total du fil principal par image ;
 *   - le nombre et la durée maximale des longues tâches (> 50 ms) ;
 *   - le délai entre un toucher (horodatage de l'événement) et la première image qui suit la réaction du jeu.
 * Il affiche la médiane des passes, en JSON sur la dernière ligne.
 */
'use strict';
const path = require('path'), http = require('http'), fs = require('fs');
const { chromium } = require('playwright');

const arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i > 0 ? process.argv[i + 1] : d; };
const PASSES = +arg('passes', 3), RALENTI = +arg('ralenti', 4);
const RACINE = path.resolve(__dirname, '..', '..');
const TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml', '.json': 'application/json' };

function servir() {
  return new Promise(ok => {
    const s = http.createServer((q, r) => {
      let p = decodeURIComponent(q.url.split('?')[0]); if (p.endsWith('/')) p += 'index.html';
      const f = path.join(RACINE, p); if (!f.startsWith(RACINE)) { r.writeHead(403); return r.end(); }
      fs.readFile(f, (e, d) => { if (e) { r.writeHead(404); return r.end('404'); } r.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', () => ok(s));
  });
}
const mediane = t => { t = t.filter(x => x != null).sort((a, b) => a - b); return t.length ? t[Math.floor(t.length / 2)] : null; };
const arr = (x, n) => x == null ? null : +x.toFixed(n == null ? 2 : n);

async function passe(navigateur, url) {
  const ctx = await navigateur.newContext({ viewport: { width: 1180, height: 820 }, deviceScaleFactor: 2, hasTouch: true });
  const page = await ctx.newPage();
  // Les polices de Google ne sont pas toujours joignables : on ne les attend pas.
  await page.route(/fonts\.(googleapis|gstatic)\.com/, r => r.abort());
  await page.addInitScript(() => {
    // l'époque « p » à 4 ans : la mission 2 déjà faite, pour que la mission 1 déclenche le tampon et la grande fête
    try { if (!localStorage.getItem('jeu-histoire-v1')) localStorage.setItem('jeu-histoire-v1', JSON.stringify({ muet: true, fait: { 4: { p2: 1 }, 7: {} }, tampons: { 4: {}, 7: {} } })); } catch (e) { /* rien */ }
    window.__m = { longues: [], images: 0, toucher: 0, reaction: 0 };
    try { new PerformanceObserver(l => l.getEntries().forEach(e => window.__m.longues.push(e.duration))).observe({ entryTypes: ['longtask'] }); } catch (e) { /* rien */ }
    (function f() { window.__m.images++; requestAnimationFrame(f); })();
    const debut = e => { window.__m.toucher = e.timeStamp; window.__m.reaction = 0; };
    addEventListener('touchstart', debut, { capture: true, passive: true });
    document.addEventListener('DOMContentLoaded', () => {
      new MutationObserver(() => { const m = window.__m; if (m.toucher && !m.reaction) { m.reaction = -1; requestAnimationFrame(t => { m.reaction = performance.now() - m.toucher; }); } })
        .observe(document.documentElement, { subtree: true, childList: true, attributes: true, characterData: true });
    });
  });
  const cdp = await ctx.newCDPSession(page);
  await cdp.send('Performance.enable');
  await page.goto(url, { waitUntil: 'load' });
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });
  await page.waitForTimeout(800);

  const metriques = async () => { const m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(z => { m[z.name] = z.value; }); return m; };
  const res = {};
  async function observer(nom, ms, action) {
    await page.evaluate(() => { window.__m.longues = []; window.__m.images = 0; });
    const a = await metriques(); if (action) await action(); await page.waitForTimeout(ms); const b = await metriques();
    const m = await page.evaluate(() => ({ n: window.__m.images, l: window.__m.longues.slice() }));
    res[nom] = Object.assign(res[nom] || {}, { script: arr((b.ScriptDuration - a.ScriptDuration) * 1000 / Math.max(1, m.n), 3), fil: arr((b.TaskDuration - a.TaskDuration) * 1000 / Math.max(1, m.n), 3), images: arr(m.n * 1000 / ms, 1), longues: m.l.length, longueMax: arr(m.l.length ? Math.max.apply(null, m.l) : 0, 0) });
  }
  async function toucher(nom, sel) {
    const b = await page.locator(sel).first().boundingBox(); if (!b) throw new Error('introuvable : ' + sel);
    await page.evaluate(() => { window.__m.toucher = 0; window.__m.reaction = 0; });
    await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);
    await page.waitForFunction(() => window.__m.reaction > 0, null, { timeout: 8000 }).catch(() => {});
    const d = await page.evaluate(() => window.__m.reaction);
    res[nom] = Object.assign(res[nom] || {}, { toucher: d > 0 ? arr(d, 0) : null });
  }

  // 1. L'accueil
  await observer('accueil', 3000);
  await toucher('accueil', '.age[data-age="4"]');
  await page.waitForSelector('#machine:not([hidden])');
  // 2. Le tableau de bord
  await page.waitForTimeout(500);
  await observer('machine', 3000);
  // 3. Le voyage (le toucher lance le tunnel du temps)
  await observer('voyage', 2600, () => toucher('machine', '.epoque-bouton[data-ep="p"]'));
  await page.waitForFunction(() => document.querySelector('#voyage').hidden, null, { timeout: 15000 });
  // 4. En jeu : la scène et ses objets
  await page.waitForTimeout(700);
  await observer('scene', 3000);
  const ids = await page.evaluate(() => window.Histoire.MISSIONS[4][0].chercher.slice());
  const presents = await page.evaluate(() => Array.from(document.querySelectorAll('#hublot .objet')).map(o => o.dataset.id));
  const cibles = presents.filter(id => ids.indexOf(id) >= 0).concat(presents.filter(id => ids.indexOf(id) < 0)).slice(0, 4);
  // les objets à trouver sont affichés dans le plateau : on touche ceux qui ne sont pas encore pris
  const aToucher = await page.evaluate(() => Array.from(document.querySelectorAll('#hublot .objet')).map(o => o.dataset.id));
  let premier = true;
  for (const id of aToucher) {
    if (await page.evaluate(() => !document.querySelector('#fin').hidden)) break;
    const s = '#hublot .objet[data-id="' + id + '"]:not(.pris) .touche';
    if (!await page.locator(s).count()) continue;
    if (premier) { await toucher('scene', s); premier = false; } else { const b = await page.locator(s).boundingBox(); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); }
    await page.waitForTimeout(350);
    if (await page.locator('#aide-suite').count()) break;
  }
  void cibles;
  // 5. La fête de fin (fanfare, tampon, confettis)
  await page.waitForSelector('#aide-suite', { timeout: 20000 });
  await observer('fete', 3500, async () => { const b = await page.locator('#aide-suite').boundingBox(); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); });
  await page.waitForSelector('#fin:not([hidden]) #fin-suite');
  await toucher('fete', '#fin-suite');   // mission suivante de la même époque : l'intrus
  await page.waitForFunction(() => document.querySelector('#fin').hidden);
  // 6. Un tableau (habillage) : on y va par la machine
  await page.touchscreen.tap(40, 30); await page.waitForSelector('#machine:not([hidden])').catch(() => {});
  await page.evaluate(() => { const m = JSON.parse(localStorage.getItem('jeu-histoire-v1')); m.fait[4].p1 = 1; m.fait[4].p2 = 1; m.fait[4].e1 = 1; localStorage.setItem('jeu-histoire-v1', JSON.stringify(m)); });
  await page.reload({ waitUntil: 'load' }); await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });
  await page.waitForTimeout(500);
  { const b = await page.locator('.age[data-age="4"]').boundingBox(); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); }
  await page.waitForSelector('#machine:not([hidden])');
  { const b = await page.locator('.epoque-bouton[data-ep="e"]').boundingBox(); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); }
  await page.waitForSelector('#choix .carte', { timeout: 15000 });
  await page.waitForFunction(() => document.querySelector('#voyage').hidden, null, { timeout: 15000 });
  await page.waitForTimeout(700);
  await observer('tableau', 3000);
  await toucher('tableau', '#choix .carte[data-id="nemes"]');
  await ctx.close();
  return res;
}

(async () => {
  let serveur = null, url = arg('url', '');
  if (!url) { serveur = await servir(); url = 'http://127.0.0.1:' + serveur.address().port + '/jeu-histoire/'; }
  const navigateur = await chromium.launch();
  const toutes = [];
  try {
    for (let i = 0; i < PASSES; i++) { const r = await passe(navigateur, url); toutes.push(r); console.error('passe ' + (i + 1) + ' : ' + JSON.stringify(r)); }
  } finally { await navigateur.close(); if (serveur) serveur.close(); }
  const bilan = {};
  Object.keys(toutes[0]).forEach(e => { bilan[e] = {}; Object.keys(toutes[0][e]).forEach(k => { bilan[e][k] = mediane(toutes.map(t => t[e] && t[e][k])); }); });
  console.log('\nÉcran      script/image  fil/image  images/s  longues tâches (max)  toucher→réaction');
  Object.keys(bilan).forEach(e => { const b = bilan[e]; console.log(e.padEnd(10) + ' ' + String(b.script + ' ms').padEnd(13) + ' ' + String(b.fil + ' ms').padEnd(10) + ' ' + String(b.images).padEnd(9) + ' ' + String(b.longues + ' (' + b.longueMax + ' ms)').padEnd(21) + ' ' + (b.toucher == null ? '—' : b.toucher + ' ms')); });
  console.log(JSON.stringify(bilan));
})().catch(e => { console.error(e); process.exit(1); });
