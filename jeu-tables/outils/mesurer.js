// node outils/mesurer.js [adresse] : mesure la fluidité du jeu sur une tablette lente (Chromium, Playwright).
// Écran de 1180 × 820, processeur ralenti 4 fois (CDP Emulation.setCPUThrottlingRate). Pour chaque moment (accueil, carte des potions,
// en jeu à 4 ans, en jeu à 7 ans, la fête de fin d'étape), pendant quelques secondes :
//   - travail par image : (ScriptDuration + LayoutDuration + RecalcStyleDuration) de Performance.getMetrics, divisé par le nombre d'images ;
//   - « tout » : TaskDuration (tout le fil principal, peinture comprise) divisé par le nombre d'images ;
//   - images par seconde (requestAnimationFrame), longues tâches (> 50 ms : nombre et durée de la plus longue, PerformanceObserver) ;
//   - délai toucher → réaction : du pointerdown à la première image qui suit le premier changement de la page (MutationObserver puis rAF).
// Le jeu doit être servi depuis la racine du site : python3 -m http.server 8765, puis
//   flock <verrou> node jeu-tables/outils/mesurer.js        (une seule mesure à la fois sur la machine ; refaire deux fois, c'est bruité)
// Ne juge pas : affiche les chiffres. Code 1 seulement si le jeu ne se laisse pas jouer.
'use strict';
const { chromium } = require('playwright');
const ADR = process.argv[2] || 'http://localhost:8765/jeu-tables/';
const RALENTI = 4;

(async () => {
  const nav = await chromium.launch();
  const ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true });
  const p = await ctx.newPage();
  const erreurs = [];
  p.on('pageerror', e => erreurs.push(e.message));
  await p.route('**/fonts.g*/**', r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));
  await p.addInitScript(() => {
    window.__m = { images: 0, longues: [], t0: 0, delai: null };
    (function boucle() { window.__m.images++; requestAnimationFrame(boucle); })();
    try { new PerformanceObserver(l => l.getEntries().forEach(e => window.__m.longues.push(Math.round(e.duration)))).observe({ entryTypes: ['longtask'] }); } catch (e) { /* tant pis */ }
    addEventListener('pointerdown', () => { window.__m.t0 = performance.now(); window.__m.delai = null; window.__m.vu = false; }, true);
    addEventListener('DOMContentLoaded', () => {
      new MutationObserver(() => {
        const m = window.__m;
        if (!m.t0 || m.vu) return;
        m.vu = true;
        requestAnimationFrame(() => { m.delai = performance.now() - m.t0; m.t0 = 0; });
      }).observe(document.documentElement, { subtree: true, childList: true, attributes: true, characterData: true });
    });
  });
  const cdp = await ctx.newCDPSession(p);
  await cdp.send('Performance.enable');
  await p.goto(ADR); await p.waitForSelector('.age');
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });

  const metriques = async () => { const r = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(m => { r[m.name] = m.value; }); return r; };
  const lignes = [];
  // mesurer pendant ms millisecondes ; action (facultative) est lancée au début de la fenêtre
  async function fenetre(nom, ms, action) {
    await p.evaluate(() => { window.__m.images = 0; window.__m.longues = []; });
    const a = await metriques(), t = Date.now();
    if (action) await action();
    await p.waitForTimeout(Math.max(0, ms - (Date.now() - t)));
    const b = await metriques(), duree = (Date.now() - t) / 1000;
    const m = await p.evaluate(() => ({ images: window.__m.images, longues: window.__m.longues }));
    const travail = (b.ScriptDuration - a.ScriptDuration) + (b.LayoutDuration - a.LayoutDuration) + (b.RecalcStyleDuration - a.RecalcStyleDuration);
    const l = { nom, ips: m.images / duree, travail: 1000 * travail / Math.max(1, m.images), tout: 1000 * (b.TaskDuration - a.TaskDuration) / Math.max(1, m.images),
      longues: m.longues.length, max: m.longues.length ? Math.max.apply(null, m.longues) : 0, delai: null };
    lignes.push(l); return l;
  }
  // toucher un élément et rendre le délai jusqu'à l'image qui montre le changement (médiane de plusieurs touchers si on en donne plusieurs)
  async function toucher(sel, n) {
    const b = await p.locator(sel).nth(n || 0).boundingBox();
    await p.evaluate(() => { window.__m.delai = null; });
    await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);
    await p.waitForFunction(() => window.__m.delai != null, null, { timeout: 5000 });
    return p.evaluate(() => window.__m.delai);
  }
  const mediane = l => l.slice().sort((a, b) => a - b)[Math.floor(l.length / 2)];

  // 1. l'accueil, au repos, puis le toucher sur « 4 ans »
  let l = await fenetre('accueil (au repos)', 3000);
  l.delai = await toucher('.age[data-age="4"]');
  await p.waitForTimeout(400);
  // 2. la carte des potions
  l = await fenetre('carte des potions (au repos)', 2500);
  l.delai = await toucher('.potion[data-i="0"]');
  await p.waitForSelector('.etagere .ing'); await p.waitForTimeout(600);
  // 3. en jeu à 4 ans : le chaudron (au repos), puis des ingrédients qu'on pose
  l = await fenetre('en jeu, 4 ans : le chaudron (au repos)', 3000);
  const d4 = [];
  l = await fenetre('en jeu, 4 ans : on pose des ingrédients', 3000, async () => { for (let i = 0; i < 4; i++) { d4.push(await toucher(await p.locator('.etagere .ing').count() ? '.etagere .ing' : '.dedans .ing')); await p.waitForTimeout(450); } });   // étagère vide : on en reprend un
  l.delai = mediane(d4);
  // 4. la fête : on termine l'étape vite (attentes raccourcies), sauf le dernier exercice, joué au rythme réel
  await p.evaluate(() => __tables.rythme(0.1));
  for (;;) {
    const e = await p.evaluate(() => { const J = __tables.etat; return { n: J.ex.n, etoiles: J.etoiles, but: J.but, gen: J.gen, fini: J.fini }; });
    const dedans = await p.locator('.dedans .ing').count();
    for (let i = dedans; i < e.n; i++) await p.locator('.etagere .ing').first().click();
    for (let i = e.n; i < dedans; i++) await p.locator('.dedans .ing').first().click();
    if (e.etoiles === e.but - 1) break;
    await p.locator('.gros').click();
    await p.waitForFunction(g => __tables.etat.gen !== g, e.gen, { timeout: 8000 });
    await p.waitForSelector('.etagere .ing');
  }
  await p.evaluate(() => __tables.rythme(1)); await p.waitForTimeout(500);
  let dFete = 0;
  l = await fenetre('la fête (dernière étoile, bravo, confettis)', 5000, async () => { dFete = await toucher('.gros'); });
  l.delai = dFete;
  if (await p.locator('#bravo').isHidden()) erreurs.push('le bravo ne s’est pas ouvert');
  l = await fenetre('le bravo, après les confettis (au repos)', 2000);
  l.delai = await toucher('#versCarte');
  // 5. en jeu à 7 ans : une multiplication avec son rectangle et le clavier
  await p.locator('#changer').click(); await p.locator('.age[data-age="7"]').click();
  await p.evaluate(() => __tables.etape(2)); await p.waitForSelector('.touche'); await p.waitForTimeout(600);
  l = await fenetre('en jeu, 7 ans : rectangle et clavier (au repos)', 3000);
  const d7 = [];
  l = await fenetre('en jeu, 7 ans : on tape des chiffres', 3000, async () => { for (const k of ['1', '2', 'eff', 'eff', '3']) { d7.push(await toucher('.touche[data-k="' + k + '"]')); await p.waitForTimeout(350); } });
  l.delai = mediane(d7);
  // 6. le tableau magique
  await p.evaluate(() => __tables.tableau()); await p.waitForSelector('#cote .pythagore'); await p.waitForTimeout(600);
  l = await fenetre('le tableau magique (au repos)', 2500);
  l.delai = await toucher('.touche[data-k="7"]');

  await nav.close();
  const f = (x, n) => x.toFixed(n === undefined ? 2 : n).padStart(7);
  console.log('Écran 1180 × 820, processeur ralenti ' + RALENTI + ' fois.\n');
  console.log('moment'.padEnd(52) + ' img/s  script+mise en page  tout le fil   longues tâches   toucher → réaction');
  console.log(''.padEnd(52) + '        (ms par image)       (ms / image)  (nb, max en ms)  (ms)');
  lignes.forEach(x => console.log(x.nom.padEnd(52) + f(x.ips, 1) + '       ' + f(x.travail) + '          ' + f(x.tout) + '       ' + String(x.longues).padStart(3) + ', ' + String(x.max).padStart(4) + '        ' + (x.delai == null ? '      –' : f(x.delai, 0))));
  if (erreurs.length) { console.log('\nSouci : ' + erreurs.join(' | ')); process.exit(1); }
})().catch(e => { console.error(e); process.exit(1); });
