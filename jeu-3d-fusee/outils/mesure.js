// Mission fusée — les mesures : pour chaque mission des deux âges, ce que la carte graphique doit dessiner
// (appels de dessin, triangles, textures, taille de l'image), et le délai entre le doigt et la réaction
// avec un processeur ralenti quatre fois.
//   python3 -m http.server 8765   (à la racine du site)
//   node jeu-3d-fusee/outils/mesure.js [dossier des captures] [largeur] [hauteur]
// Le rendu logiciel d'ici ne dit pas la vitesse d'une vraie tablette : seuls les comptes sont sûrs.
const { chromium } = require('playwright');
const fs = require('fs');
const [, , DOS = '', W = '1180', H = '820'] = process.argv;
const BASE = process.env.FUSEE_URL || 'http://localhost:8765/jeu-3d-fusee/';
const pause = ms => new Promise(r => setTimeout(r, ms));

(async () => {
  const nav = await chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });
  const ctx = await nav.newContext({ viewport: { width: +W, height: +H }, hasTouch: true, deviceScaleFactor: 2 });
  const lignes = [];
  for (const age of [4, 7]) for (let m = 1; m <= 8; m++) {
    const p = await ctx.newPage();
    await p.goto(`${BASE}?age=${age}&m=${m}&q=0&vite=3`);
    await p.waitForFunction(() => window.__jeu && __jeu.ecran === 'jeu' && __jeu.etat.attente, null, { timeout: 90000 }).catch(() => {});
    await pause(2500);
    const r = await p.evaluate(async () => {
      const R = __jeu.rendu, i = R.info; let appels = 0, tri = 0, n = 0, t0 = performance.now();
      await new Promise(ok => { const pas = () => { appels = Math.max(appels, i.render.calls); tri = Math.max(tri, i.render.triangles); if (++n < 12) requestAnimationFrame(pas); else ok(); }; requestAnimationFrame(pas); });
      const c = R.domElement;
      return { appels, tri, tex: i.memory.textures, geo: i.memory.geometries, prog: i.programs.length, px: c.width + 'x' + c.height, ombres: R.shadowMap.enabled, ms: Math.round((performance.now() - t0) / 12), q: __jeu.E.qualite, etape: __jeu.etat.etape };
    });
    lignes.push({ age, m, ...r });
    console.log(`${age} ans, mission ${m} (${r.etape}) : ${r.appels} appels, ${r.tri} triangles, ${r.tex} textures, ${r.geo} géométries, ${r.prog} programmes, image ${r.px}, ombres ${r.ombres ? 'oui' : 'non'}, ${r.ms} ms/image ici`);
    if (DOS) { fs.mkdirSync(DOS, { recursive: true }); await p.screenshot({ path: `${DOS}/a${age}-m${m}.jpg`, type: 'jpeg', quality: 78 }); }
    await p.close();
  }
  // le rendu s'arrête-t-il quand l'onglet est caché ? et à l'accueil, combien d'images par seconde ?
  // le délai doigt → réaction, processeur ralenti 4 fois : sur le gros bouton de l'alunissage (4 ans) et sur une réponse
  const p = await ctx.newPage();
  const cdp = await ctx.newCDPSession(p);
  await p.addInitScript(() => {
    window.__delais = [];
    addEventListener('pointerdown', e => { const t = performance.now(), d = t - e.timeStamp; requestAnimationFrame(() => requestAnimationFrame(() => window.__delais.push({ file: d, image: performance.now() - e.timeStamp }))); }, true);
  });
  await p.goto(`${BASE}?age=4&m=8&q=0`);
  await p.waitForFunction(() => window.__jeu && __jeu.etat.etape === 'descente', null, { timeout: 90000 });
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
  await pause(1500);
  const b = await p.evaluate(() => { const r = document.querySelector('#manette .touche').getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; });
  const tenues = [];
  for (let i = 0; i < 12; i++) {
    const t0 = Date.now();
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: b.x, y: b.y, id: 1 }] });
    await p.waitForFunction(() => __jeu.tenu.feu === true, null, { polling: 'raf', timeout: 10000 });
    tenues.push(Date.now() - t0);
    await pause(120);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await p.waitForFunction(() => __jeu.tenu.feu === false, null, { polling: 'raf', timeout: 10000 });
    await pause(200);
  }
  const d = await p.evaluate(() => window.__delais);
  const med = a => a.slice().sort((x, y) => x - y)[Math.floor(a.length / 2)], max = a => Math.max(...a);
  console.log(`doigt → réaction, processeur ÷4 (${d.length} appuis) : attente de l'événement, médiane ${Math.round(med(d.map(x => x.file)))} ms, pire ${Math.round(max(d.map(x => x.file)))} ms ; jusqu'à l'image suivante, médiane ${Math.round(med(d.map(x => x.image)))} ms, pire ${Math.round(max(d.map(x => x.image)))} ms ; vu de l'essai, médiane ${med(tenues)} ms`);
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: 1 });
  await nav.close();
})().catch(e => { console.error(e); process.exit(2); });
