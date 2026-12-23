// node jeu-pixel/outils/mesurer.js [adresse] : mesure la fluidité du jeu dans Chromium (Playwright), processeur ralenti 4 fois, en 1180x820.
// Trois moments : l'accueil (au repos), en jeu (le grand dessin de 12 x 12 : 24 carreaux posés un par un, un trait glissé, puis une aide qui clignote)
// et la fête (dernier carreau d'une étape → vague, pluie de carreaux, carton « Bravo »).
// Pour chacun : temps de script + style + mise en page par image (Performance.getMetrics), images par seconde et plus long écart entre deux images
// (compteur requestAnimationFrame), tâches longues (> 50 ms : nombre et durée max, PerformanceObserver) et délai toucher → réaction
// (de l'horodatage du pointerdown à la deuxième image qui suit le changement, donc une fois l'image peinte).
// Le jeu doit être servi depuis la racine du site : python3 -m http.server 8765. Une seule mesure à la fois sur la machine (flock), deux passes à comparer.
'use strict';
const { chromium } = require('playwright');
const ADR = process.argv[2] || 'http://localhost:8765/jeu-pixel/';
const med = a => { const b = a.slice().sort((x, y) => x - y); return b.length ? b[Math.floor(b.length / 2)] : NaN; };
const r1 = v => Math.round(v * 10) / 10;

(async () => {
  const nav = await chromium.launch();
  const ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true });
  const p = await ctx.newPage();
  await p.route('**/fonts.g*/**', r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));
  await p.addInitScript(() => {
    try { const f = {}; ['chasse', 'cerises', 'champignon', 'matou', 'reflet', 'barque', 'glisse1', 'poussin', 'voilier', 'fuseeG', 'rosace', 'arbre', 'glisse2', 'gateau'].forEach(k => { f[k] = 1; });
      if (!localStorage.getItem('pixel-atelier')) localStorage.setItem('pixel-atelier', JSON.stringify({ son: true, fait: { 4: {}, 7: f }, galerie: [] })); } catch (e) { /* rien */ }
    const S = window.__mes = { images: 0, ecartMax: 0, dernier: 0, longues: [], delais: [], actif: false };
    (function pas(t) { if (S.actif) { S.images++; if (S.dernier) S.ecartMax = Math.max(S.ecartMax, t - S.dernier); S.dernier = t; } else S.dernier = 0; requestAnimationFrame(pas); })(0);
    try { new PerformanceObserver(l => { if (S.actif) l.getEntries().forEach(e => S.longues.push(e.duration)); }).observe({ entryTypes: ['longtask'] }); } catch (e) { /* rien */ }
    // délai toucher → réaction : horodatage du pointerdown, puis deux images plus tard (la première porte le changement, la seconde prouve qu'elle est peinte)
    addEventListener('pointerdown', e => { const t0 = e.timeStamp; requestAnimationFrame(() => requestAnimationFrame(t => { if (S.actif) S.delais.push(t - t0); })); }, true);
  });
  await p.goto(ADR); await p.waitForSelector('.age');
  const cdp = await ctx.newCDPSession(p);
  await cdp.send('Performance.enable');
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
  const metriques = async () => { const m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(x => { m[x.name] = x.value; }); return m; };
  const resultats = {};
  async function fenetre(nom, action) {
    await p.evaluate(() => { const S = __mes; S.images = 0; S.ecartMax = 0; S.dernier = 0; S.longues = []; S.delais = []; S.actif = true; });
    const a = await metriques(), t0 = Date.now();
    await action();
    const b = await metriques(), duree = (Date.now() - t0) / 1000;
    const S = await p.evaluate(() => { const S = __mes; S.actif = false; return { images: S.images, ecartMax: S.ecartMax, longues: S.longues, delais: S.delais }; });
    const cout = (b.ScriptDuration - a.ScriptDuration) + (b.LayoutDuration - a.LayoutDuration) + (b.RecalcStyleDuration - a.RecalcStyleDuration);
    resultats[nom] = { duree_s: r1(duree), images: S.images, images_par_s: r1(S.images / duree), ms_script_par_image: r1(cout * 1000 / Math.max(1, S.images)),
      part_script: Math.round(cout / duree * 100) + ' %', ecart_max_ms: r1(S.ecartMax), taches_longues: S.longues.length, tache_max_ms: r1(Math.max(0, ...S.longues)),
      delai_median_ms: r1(med(S.delais)), delai_max_ms: r1(Math.max(0, ...S.delais)), touchers: S.delais.length };
  }
  const xy = i => p.evaluate(i => __pixel.xy(i), i);
  const etat = () => p.evaluate(() => __pixel.etat());

  // 1. l'accueil, au repos, puis trois allers-retours accueil ↔ mur (le toucher d'un bouton)
  await p.waitForTimeout(800);
  await fenetre('accueil (repos, 4 s)', async () => { await p.waitForTimeout(4000); });
  await fenetre('accueil (boutons)', async () => { for (let k = 0; k < 3; k++) { await p.click('.age[data-age="7"]'); await p.waitForTimeout(500); await p.click('#maison'); await p.waitForTimeout(500); } });

  // 2. en jeu : le chef-d'œuvre 12 x 12
  await p.click('.age[data-age="7"]'); await p.waitForTimeout(400);
  await p.locator('#cadres .cadre').last().click(); await p.waitForTimeout(900);
  let e = await etat();
  const pleines = []; e.cible.split('').forEach((k, i) => { if (k !== '.') pleines.push(i); });
  await fenetre('en jeu (24 carreaux posés)', async () => {
    for (let n = 0; n < 24; n++) { const q = await xy(pleines[(n * 7) % pleines.length]); await p.mouse.click(q.x, q.y); await p.waitForTimeout(120); }
  });
  await fenetre('en jeu (trait glissé)', async () => {
    for (let l = 0; l < 3; l++) { const a = await xy((6 + l) * e.cols), b = await xy((6 + l) * e.cols + e.cols - 1); await p.mouse.move(a.x, a.y); await p.mouse.down(); await p.mouse.move(b.x, b.y, { steps: 24 }); await p.mouse.up(); await p.waitForTimeout(200); }
  });
  await fenetre('en jeu (aide qui clignote, 3 s)', async () => { await p.click('#verifier'); await p.waitForTimeout(3000); });

  // 3. la fête : la première étape des 4 ans, du dernier carreau au carton « Bravo », puis le bouton « suivant »
  await p.click('#maison'); await p.waitForTimeout(300); await p.click('#maison'); await p.waitForTimeout(300);
  await p.click('.age[data-age="4"]'); await p.waitForTimeout(400);
  await p.locator('#cadres .cadre').first().click(); await p.waitForTimeout(900);
  e = await etat();
  const aFaire = []; e.cible.split('').forEach((k, i) => { if (k !== '.' && e.cases[i] !== k) aFaire.push([k, i]); });
  aFaire.sort((a, b) => a[0] < b[0] ? -1 : a[0] > b[0] ? 1 : 0);
  let pot = '';
  for (let n = 0; n < aFaire.length - 1; n++) { if (aFaire[n][0] !== pot) { pot = aFaire[n][0]; await p.click('#palette .pot[data-c="' + pot + '"]'); } const q = await xy(aFaire[n][1]); await p.mouse.click(q.x, q.y); await p.waitForTimeout(60); }
  const fin = aFaire[aFaire.length - 1]; if (fin[0] !== pot) await p.click('#palette .pot[data-c="' + fin[0] + '"]');
  await p.waitForTimeout(500);
  await fenetre('fête (vague, pluie, bravo, 4 s)', async () => { const q = await xy(fin[1]); await p.mouse.click(q.x, q.y); await p.waitForTimeout(4000); });
  const bravo = await p.evaluate(() => !document.getElementById('bravo').hidden);
  await fenetre('bravo (bouton suivant)', async () => { await p.click('#suivant'); await p.waitForTimeout(900); });

  await nav.close();
  console.log('Processeur ralenti 4 fois, 1180x820. « ms_script_par_image » = (script + style + mise en page) / nombre d’images.');
  console.table(resultats);
  if (!bravo) { console.log('ECHEC : le carton « Bravo » ne s’est pas ouvert, la mesure de la fête ne vaut rien.'); process.exit(1); }
})().catch(e => { console.error(e); process.exit(1); });
