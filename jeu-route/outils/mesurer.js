// node jeu-route/outils/mesurer.js [adresse] [ralenti] : mesure la fluidité du jeu dans Chromium (Playwright), en 1180 × 820,
// processeur ralenti 4 fois (session CDP, Emulation.setCPUThrottlingRate), sur l'accueil, la liste des missions, en jeu
// (dans le quartier puis devant une scène de papier) et pendant la fête.
// Pour chaque moment : images par seconde, temps de script + mise en page + styles par image (Performance.getMetrics),
// tâches longues (> 50 ms : nombre, durée max) et délai toucher → réaction (du pointerdown à la fin du rendu de la première
// image qui suit le clic). Deux passes de suite : les chiffres bougent un peu d'une passe à l'autre.
// Le jeu doit être servi depuis la racine du site (python3 -m http.server 8765). Sur une machine partagée :
//   flock /tmp/perf.lock node jeu-route/outils/mesurer.js
'use strict';
const { chromium } = require('playwright');
const ADR = process.argv[2] || 'http://localhost:8765/jeu-route/';
const RALENTI = +(process.argv[3] || 4);
const pause = ms => new Promise(r => setTimeout(r, ms));

async function passe(nav, no) {
  const ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, deviceScaleFactor: 2 });
  const p = await ctx.newPage();
  const erreurs = [];
  p.on('pageerror', e => erreurs.push(e.message));
  await p.route('**/fonts.g*/**', r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));
  await p.addInitScript(() => {
    window.__longues = [];
    try { new PerformanceObserver(l => l.getEntries().forEach(e => window.__longues.push({ t: e.startTime, d: e.duration }))).observe({ entryTypes: ['longtask'] }); } catch (e) { /* rien */ }
    window.__images = 0; (function tour() { window.__images++; requestAnimationFrame(tour); })();
    // le délai : du pointerdown (heure de l'événement) à la fin du rendu de la première image après le clic
    window.__delai = () => new Promise(res => {
      let t0 = 0;
      const bas = e => { t0 = e.timeStamp; };
      const clic = () => { removeEventListener('pointerdown', bas, true); removeEventListener('click', clic, false);
        requestAnimationFrame(() => { const c = new MessageChannel(); c.port1.onmessage = () => res(performance.now() - t0); c.port2.postMessage(0); }); };
      addEventListener('pointerdown', bas, true); addEventListener('click', clic, false);
    });
  });
  const cdp = await ctx.newCDPSession(p);
  await cdp.send('Performance.enable');
  await p.goto(ADR); await p.waitForSelector('.age');
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });
  const lire = async () => { const m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(x => { m[x.name] = x.value; }); m.images = await p.evaluate(() => window.__images); m.t = await p.evaluate(() => performance.now()); return m; };
  const res = {};
  async function fenetre(nom, ms) {
    const a = await lire(); await pause(ms); const b = await lire();
    const n = Math.max(1, b.images - a.images), s = (b.t - a.t) / 1000;
    const longues = (await p.evaluate(() => window.__longues)).filter(l => l.t >= a.t && l.t <= b.t);
    res[nom] = { ips: +(n / s).toFixed(1), scriptParImage: +((b.ScriptDuration - a.ScriptDuration) / n * 1000).toFixed(2),
      miseEnPageParImage: +(((b.LayoutDuration - a.LayoutDuration) + (b.RecalcStyleDuration - a.RecalcStyleDuration)) / n * 1000).toFixed(2),
      tachesParImage: +((b.TaskDuration - a.TaskDuration) / n * 1000).toFixed(2),
      longues: longues.length, longueMax: Math.round(longues.reduce((m, l) => Math.max(m, l.d), 0)) };
  }
  // (le jeu ignore un toucher parti moins de 0,4 s après l'apparition d'une question : on attend un peu)
  const clic = async sel => { await p.waitForSelector(sel, { timeout: 90000 }); await pause(900); await p.locator(sel).first().click({ force: true, timeout: 20000 }); };
  async function toucher(nom, sel) {
    const el = p.locator(sel).first(); await el.waitFor({ state: 'visible', timeout: 60000 });
    const att = p.evaluate(() => window.__delai()); await pause(120);
    const b = await el.boundingBox(); await p.mouse.click(b.x + b.width / 2, b.y + b.height / 2);
    res[nom].delai = Math.round(await att);
  }

  await pause(1500);
  await fenetre('accueil', 4000); await toucher('accueil', '.age[data-age="4"]');
  await pause(1200);
  await fenetre('missions', 3000); await toucher('missions', '.mission[data-i="0"]');
  // en jeu, dans le quartier : la première mission des 4 ans, jouée jusqu'au bravo
  await p.waitForSelector('.cible[aria-label="Papa"]', { timeout: 60000 }); await pause(600);
  await fenetre('jeu (quartier)', 4000); await toucher('jeu (quartier)', '.cible[aria-label="Papa"]');
  await clic('.cible[aria-label="Le trottoir"]');
  await clic('#actions .act[aria-label="Près des maisons"]');
  await clic('#actions .act.rouge');
  await p.waitForSelector('body[data-ecran="bravo"]', { timeout: 60000 });
  await fenetre('fête', 3000); await toucher('fête', '#suivant');
  // en jeu, devant une scène de papier : les panneaux des 7 ans
  await p.evaluate(() => { Jeu.choisirAge('7'); Jeu.lancer(4); });
  await p.waitForSelector('#scene .reponses .carte', { timeout: 60000 }); await pause(600);
  await fenetre('jeu (scène)', 3000); await toucher('jeu (scène)', '#scene .reponses .carte');
  res.erreurs = erreurs;
  await ctx.close();
  return res;
}

(async () => {
  const nav = await chromium.launch();
  console.log('1180 × 820, écran 2x, processeur ralenti ' + RALENTI + ' fois — ' + ADR);
  for (let no = 1; no <= 2; no++) {
    const r = await passe(nav, no);
    console.log('\npasse ' + no);
    console.log('moment            img/s  script/img  styles+page/img  tâches/img  longues (max)   toucher → réaction');
    Object.keys(r).filter(k => k !== 'erreurs').forEach(k => { const x = r[k];
      console.log(k.padEnd(17) + String(x.ips).padStart(6) + (x.scriptParImage + ' ms').padStart(12) + (x.miseEnPageParImage + ' ms').padStart(17) + (x.tachesParImage + ' ms').padStart(12) + (x.longues + ' (' + x.longueMax + ' ms)').padStart(15) + (x.delai + ' ms').padStart(18)); });
    if (r.erreurs.length) console.log('erreurs : ' + r.erreurs.join(' | '));
  }
  await nav.close();
})().catch(e => { console.error(e); process.exit(1); });
