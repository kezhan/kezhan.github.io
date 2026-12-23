// Fluidité sur une tablette lente : node outils/fluidite.js [taux] [--url http://localhost:8765]
// Sert le site (python3 -m http.server 8765 à la racine), ralentit le processeur de Chromium (taux 4 par défaut) et mesure :
// temps avant le premier écran jouable, images par seconde, tâches de plus de 50 ms, délai entre le toucher et l'image suivante.
'use strict';
const { chromium } = require('playwright');
const path = require('path');
const jeu = path.basename(path.dirname(__dirname)).replace('jeu-', ''), args = process.argv.slice(2), iu = args.indexOf('--url');
const TAUX = +(args.filter(a => /^\d+$/.test(a))[0] || 4), URL0 = (iu >= 0 ? args[iu + 1] : 'http://localhost:8765') + '/jeu-' + jeu + '/';
const PRET = { codes: '.badge', foret: '.age', ponts: '.age' }[jeu];
const INIT = sel => `
  window.__lt = []; window.__ev = [];
  try { new PerformanceObserver(l => l.getEntries().forEach(e => window.__lt.push(Math.round(e.duration)))).observe({ type: 'longtask', buffered: true }); } catch (e) {}
  try { new PerformanceObserver(l => l.getEntries().forEach(e => { if (/pointerdown|pointerup|click|touchstart|touchend|mousedown|mouseup/.test(e.name)) window.__ev.push([e.name, Math.round(e.duration), Math.round(e.processingStart - e.startTime)]); })).observe({ type: 'event', durationThreshold: 16, buffered: true }); } catch (e) {}
  (function guette() { const e = document.querySelector(${JSON.stringify(sel)}); if (e && e.getBoundingClientRect().width > 0 && document.fonts.status !== 'loading') requestAnimationFrame(() => requestAnimationFrame(() => { window.__pret = Math.round(performance.now()); })); else requestAnimationFrame(guette); })();
  window.__images = ms => new Promise(fin => { const t = []; let d = 0, t0 = 0; requestAnimationFrame(function f(n) { if (!t0) { t0 = d = n; } else { t.push(n - d); d = n; } if (n - t0 < ms) requestAnimationFrame(f); else fin(t); }); });
`;
const lignes = [];
async function scene(page, nom, ms) {
  await page.evaluate(() => { window.__lt.length = 0; });
  const t = await page.evaluate(ms => window.__images(ms), ms || 3000), lt = await page.evaluate(() => window.__lt.slice());
  const somme = t.reduce((a, b) => a + b, 0), ips = t.length / somme * 1000, lentes = t.filter(x => x > 34).length, pire = Math.max(...t);
  lignes.push({ scene: nom, ips: +ips.toFixed(1), 'images>34ms': lentes + '/' + t.length, 'pire image (ms)': Math.round(pire), 'tâches>50ms': lt.length, 'pire tâche (ms)': lt.length ? Math.max(...lt) : 0 });
}
const touches = [];
async function toucher(page, nom, sel, pos) {
  await page.evaluate(() => { window.__ev.length = 0; }); await page.waitForTimeout(300);
  const b = pos || await page.locator(sel).first().boundingBox(); const x = pos ? pos[0] : b.x + b.width / 2, y = pos ? pos[1] : b.y + b.height / 2;
  await page.mouse.move(x, y); await page.mouse.down(); await page.mouse.up(); await page.waitForTimeout(700);
  const ev = await page.evaluate(() => window.__ev.slice());
  touches.push({ toucher: nom, 'jusqu’à l’image suivante (ms)': ev.length ? Math.max(...ev.map(e => e[1])) : '<16', 'attente avant traitement (ms)': ev.length ? Math.max(...ev.map(e => e[2])) : 0 });
}
const attendre = (page, f, a) => page.waitForFunction(f, a, { timeout: 60000, polling: 100 });

const SCENARIOS = {
  async codes(page) {
    await scene(page, 'accueil');
    await toucher(page, 'badge 4 ans', '.badge[data-age="4"]'); await page.waitForSelector('#tableau:not([hidden])'); await scene(page, 'tableau des enquêtes');
    await toucher(page, 'fiche d’enquête', '.fiche'); await attendre(page, () => document.querySelector('#feuille').children.length > 0 && document.body.dataset.ecran === 'enquete'); await page.waitForTimeout(1500);
    await scene(page, 'enquête 4 ans (étape affichée)');
    await toucher(page, 'une réponse', '#feuille button'); await scene(page, 'après une réponse', 2500);
  },
  async foret(page) {
    await scene(page, 'accueil');
    await toucher(page, 'bouton 4 ans', '.age[data-age="4"]'); await page.waitForSelector('#carte:not([hidden])'); await scene(page, 'carte des saisons');
    await toucher(page, 'enquête', '.enquete.prochaine'); await attendre(page, () => window.__foret.etat().essai.etape === 'cherche'); await page.waitForTimeout(800);
    await scene(page, 'cachettes (4 ans)');
    const bon = (await page.evaluate(() => window.__foret.etat())).essai.bon;
    await toucher(page, 'bonne cachette', '.cachette-bouton[data-i="' + bon + '"]'); await attendre(page, () => window.__foret.etat().essai.etape === 'associe'); await page.waitForTimeout(600);
    await scene(page, 'abri ou repas (4 ans)');
    const o = await page.evaluate(() => window.__foret.etat().essai.bon);
    await toucher(page, 'bonne image', '.option[data-o="' + o + '"]'); await attendre(page, () => window.__foret.etat().fin); await page.waitForTimeout(300);
    await scene(page, 'page du carnet + fête', 3500); await scene(page, 'page du carnet (après la fête)', 2500);
  },
  async ponts(page) {
    await scene(page, 'accueil (pont de démonstration)');
    await toucher(page, 'bouton 4 ans', '.age[data-age="4"]'); await page.waitForSelector('#carte:not([hidden])'); await scene(page, 'carte des chantiers');
    await toucher(page, 'chantier 1', '#pierres button'); await attendre(page, () => window.__ponts.etat().ecran === 'jeu'); await page.waitForTimeout(600);
    await scene(page, 'planche (4 ans), rien ne bouge');
    const p = await page.evaluate(() => { const J = window.__ponts.jeu(), P = window.Physique, v = window.__ponts.etat().vue, b = J.planches.filter(p => P.jugerPlanche(J.niv, p.l) === 'bonne')[0]; return [v.ox + (b.bx + b.l / 2) * v.s, v.oy + (b.by + 8) * v.s]; });
    await toucher(page, 'bonne planche (canvas)', null, p); await scene(page, 'traversée + fête (4 ans)', 3500);
    await page.click('#maison', { force: true }); await page.click('#changer', { force: true }); await page.click('.age[data-age="7"]', { force: true }); await page.click('#pierres button', { force: true });
    await attendre(page, () => window.__ponts.etat().ecran === 'jeu' && window.__ponts.etat().age === '7'); await page.waitForTimeout(600);
    await scene(page, 'pont (7 ans), rien ne bouge');
    await toucher(page, 'bouton Tester', '#tester'); await scene(page, 'essai du pont (7 ans)', 3500);
  }
};

(async () => {
  const nav = await chromium.launch();
  const ctx = await nav.newContext({ viewport: { width: 1024, height: 768 }, deviceScaleFactor: 2, hasTouch: true, locale: 'fr-FR' });
  await ctx.addInitScript(INIT(PRET));
  const page = await ctx.newPage(); const cdp = await ctx.newCDPSession(page);
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: TAUX });
  await page.goto(URL0); await attendre(page, () => window.__pret > 0);
  const pret = await page.evaluate(() => window.__pret), chargement = await page.evaluate(() => window.__lt.slice());
  await SCENARIOS[jeu](page);
  console.log('\n=== jeu-' + jeu + ' · 1024×768 ×2 · processeur ralenti ×' + TAUX + ' ===');
  console.log('premier écran jouable : ' + pret + ' ms ; tâches longues au chargement : ' + (chargement.length ? chargement.join(', ') + ' ms' : 'aucune'));
  console.table(lignes); console.table(touches);
  await nav.close();
})().catch(e => { console.error(e); process.exit(2); });
