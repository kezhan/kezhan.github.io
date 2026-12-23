// Essai de bout en bout avec Playwright (souris, toucher, vol, ouverture d'un jeu, retour, repli sans WebGL).
// Servir la racine du site (python3 -m http.server 8765), puis : node ile-des-jeux/outils/essai.js
const { chromium } = require('playwright');
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
const URL = 'http://localhost:8765/ile-des-jeux/';
const ok = (c, m) => console.log((c ? 'OK   ' : 'ÉCHEC') + ' ' + m);
const pret = (p) => p.waitForFunction(() => window.ileDesJeux && window.ileDesJeux.etat().images > 3, null, { timeout: 90000 });
const etat = (p) => p.evaluate(() => ileDesJeux.etat());
const lieu = (p, n) => p.evaluate((n) => ileDesJeux.lieux().find(l => l.nom === n), n);
// la scène est-elle vraiment dessinée ? on compte les couleurs d'une capture du canvas
async function couleurs(p) {
  const png = await p.locator('#toile canvas').screenshot();
  return p.evaluate(async (b64) => {
    const img = new Image(); img.src = 'data:image/png;base64,' + b64; await img.decode();
    const c = document.createElement('canvas'); c.width = 200; c.height = 140;
    const g = c.getContext('2d'); g.drawImage(img, 0, 0, 200, 140);
    const d = g.getImageData(0, 0, 200, 140).data, vus = new Set(); let vert = 0, bleu = 0;
    for (let i = 0; i < d.length; i += 4) { vus.add((d[i] >> 4) << 8 | (d[i + 1] >> 4) << 4 | d[i + 2] >> 4); if (d[i + 1] > d[i] + 25 && d[i + 1] > d[i + 2] + 25) vert++; if (d[i + 2] > d[i] + 40) bleu++; }
    return { nuances: vus.size, vert: vert / 28000, bleu: bleu / 28000 };
  }, png.toString('base64'));
}
(async () => {
  const b = await chromium.launch({ args: ARGS });
  // ---------- souris, tablette paysage ----------
  let ctx = await b.newContext({ viewport: { width: 1180, height: 820 } });
  let p = await ctx.newPage();
  const erreurs = [];
  p.on('pageerror', e => erreurs.push(e.message));
  p.on('console', m => { if (m.type() === 'error' && !/404/.test(m.text())) erreurs.push(m.text()); });
  await p.goto(URL); await pret(p);
  const c = await couleurs(p);
  ok(c.nuances > 150 && c.vert > 0.03 && c.bleu > 0.2, `la scène se dessine : ${c.nuances} nuances, ${(c.vert * 100).toFixed(0)} % de vert, ${(c.bleu * 100).toFixed(0)} % de bleu`);
  const gl = await p.evaluate(() => { const g = document.querySelector('#toile canvas').getContext('webgl2'); const e = g.getExtension('WEBGL_debug_renderer_info'); return e ? g.getParameter(e.UNMASKED_RENDERER_WEBGL) : 'inconnu'; });
  console.log('     rendu :', gl);
  ok(await p.locator('#liste-jeux a.jeu').count() === 11, 'la liste ordinaire a 11 liens : ' + await p.locator('#liste-jeux a.jeu').count());
  const ouverts = (await p.evaluate(() => ileDesJeux.lieux())).filter(l => l.ouvert).length;
  ok(ouverts === 11, `11 lieux ouverts, les autres en chantier : ${ouverts} / ${(await p.evaluate(() => ileDesJeux.lieux())).length}`);
  // tourner à la souris
  let a = await lieu(p, 'horloge');
  await p.mouse.move(600, 420); await p.mouse.down(); await p.mouse.move(420, 430, { steps: 6 }); await p.mouse.up();
  await p.waitForTimeout(400);
  let a2 = await lieu(p, 'horloge');
  ok(Math.abs(a2.x - a.x) > 40, `glisser à la souris fait tourner l'île (horloge ${a.x.toFixed(0)} → ${a2.x.toFixed(0)} px)`);
  ok((await etat(p)).lieu === null, 'glisser ne choisit pas de lieu');
  // molette
  const avant = await lieu(p, 'horloge'), av2 = await lieu(p, 'marche');
  await p.mouse.wheel(0, -500); await p.waitForTimeout(400);
  const apres = await lieu(p, 'horloge'), ap2 = await lieu(p, 'marche');
  ok(Math.hypot(apres.x - ap2.x, apres.y - ap2.y) > Math.hypot(avant.x - av2.x, avant.y - av2.y) * 1.2, 'la molette rapproche');
  await p.mouse.wheel(0, 900); await p.waitForTimeout(300);
  // survol
  a = await lieu(p, 'horloge');
  await p.mouse.move(a.x + 3, a.y + 3); await p.waitForTimeout(200); await p.mouse.move(a.x, a.y); await p.waitForTimeout(300);
  ok(await p.locator('#bulle').isVisible(), 'survol : bulle « ' + await p.locator('#bulle').textContent() + ' »');
  // toucher un lieu : la caméra vole
  await p.mouse.click(a.x, a.y);
  await p.waitForTimeout(250);
  let e = await etat(p);
  ok(e.lieu === 'horloge' && e.enVol, 'un clic choisit le lieu et la caméra vole (enVol=' + e.enVol + ')');
  await p.waitForFunction(() => !ileDesJeux.etat().enVol, null, { timeout: 30000 });
  ok(await p.locator('#etiquette').isVisible(), 'étiquette : ' + await p.locator('#etiquette h2').textContent() + ' / image ' + await p.locator('#etiquette img').evaluate(i => i.complete && i.naturalWidth));
  
  // second clic : ouvre le jeu
  a = await lieu(p, 'horloge');
  await Promise.all([p.waitForURL(/jeu-horloge/, { timeout: 30000 }), p.mouse.click(a.x, a.y)]);
  ok(/jeu-horloge\/$/.test(p.url()), 'un second clic ouvre le jeu : ' + p.url());
  await p.goBack(); await pret(p);
  e = await etat(p);
  ok(e.lieu === 'horloge' && await p.locator('#etiquette').isVisible(), 'retour : on retrouve le lieu et son étiquette (' + e.lieu + ')');
  // le bouton Jouer
  await Promise.all([p.waitForURL(/jeu-horloge/), p.click('#etiquette .jouer')]);
  ok(true, 'le bouton Jouer ouvre aussi le jeu');
  await p.goBack(); await pret(p);
  await p.click('#retour'); await p.waitForFunction(() => !ileDesJeux.etat().enVol); 
  ok((await etat(p)).lieu === null && !(await p.locator('#etiquette').isVisible()), '« Toute l\'île » referme l\'étiquette');
  // lieu en chantier
  for (let n = 0; n < 14; n++) { a = await lieu(p, 'patisserie'); if (!a.cache && a.y > 100 && a.y < 720 && a.x > 40 && a.x < 1140) break; await p.keyboard.press('ArrowRight'); await p.waitForTimeout(450); }
  await p.mouse.click(a.x, a.y); await p.waitForFunction(() => !ileDesJeux.etat().enVol);
  ok((await etat(p)).lieu === 'patisserie' && !(await p.locator('#etiquette .jouer').isVisible()), 'lieu en chantier : « ' + await p.locator('#etiquette .quoi').textContent() + ' », pas de bouton Jouer');
  a = await lieu(p, 'patisserie'); await p.mouse.click(a.x, a.y); await p.waitForTimeout(500);
  ok(/ile-des-jeux\/$/.test(p.url()), 'un second clic sur un lieu en chantier n\'ouvre rien');
  // quartier
  await p.click('#quartiers button[data-q="musique"]'); await p.waitForFunction(() => !ileDesJeux.etat().enVol);
  e = await etat(p);
  ok(e.quartier === 'musique' && await p.locator('#quartiers button[data-q="musique"]').getAttribute('aria-pressed') === 'true', 'le bouton de quartier vole vers le quartier');
  
  // l'heure
  const h0 = (await etat(p)).heure; await p.click('#bouton-heure'); await p.waitForTimeout(2500);
  ok((await etat(p)).heure > h0 + 0.2, 'le bouton du soleil avance l\'heure (' + h0.toFixed(2) + ' → ' + (await etat(p)).heure.toFixed(2) + ')');
  // pause quand l'onglet est caché
  const n0 = (await etat(p)).images;
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => true }); document.dispatchEvent(new Event('visibilitychange')); });
  await p.waitForTimeout(800); const n1 = (await etat(p)).images; await p.waitForTimeout(800); const n2 = (await etat(p)).images;
  ok(n2 === n1 && !(await etat(p)).enMarche, `onglet caché : le dessin s'arrête (${n0} → ${n1} → ${n2} images)`);
  await p.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => false }); document.dispatchEvent(new Event('visibilitychange')); });
  await p.waitForTimeout(800);
  ok((await etat(p)).images > n2, 'onglet revenu : le dessin reprend');
  // la liste, hors de l'écran : pause aussi
  await p.click('.barre a.bouton'); await p.waitForTimeout(1500);
  ok(!(await etat(p)).enMarche, 'la liste à l\'écran, l\'île hors de vue : le dessin s\'arrête');
  
  await p.keyboard.press('Tab'); 
  console.log('     erreurs de la page :', erreurs.length ? erreurs : 'aucune');
  await ctx.close();

  // ---------- toucher (tablette), mouvement réduit ----------
  ctx = await b.newContext({ viewport: { width: 1024, height: 600 }, hasTouch: true, isMobile: true, reducedMotion: 'reduce' });
  p = await ctx.newPage(); await p.goto(URL); await pret(p);
  const cdp = await ctx.newCDPSession(p);
  const doigt = (type, pts) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map(([x, y], id) => ({ x, y, id })) });
  a = await lieu(p, 'horloge');
  await doigt('touchStart', [[700, 330]]); for (let i = 1; i <= 6; i++) await doigt('touchMove', [[700 - i * 30, 330]]); await doigt('touchEnd', []);
  await p.waitForTimeout(400);
  a2 = await lieu(p, 'horloge');
  ok(Math.abs(a2.x - a.x) > 40, `glisser du doigt fait tourner l'île (${a.x.toFixed(0)} → ${a2.x.toFixed(0)} px)`);
  const d0 = Math.hypot(a2.x - (await lieu(p, 'marche')).x, a2.y - (await lieu(p, 'marche')).y);
  await doigt('touchStart', [[450, 300], [570, 300]]); for (let i = 1; i <= 6; i++) await doigt('touchMove', [[450 - i * 20, 300], [570 + i * 20, 300]]); await doigt('touchEnd', []);
  await p.waitForTimeout(400);
  const h3 = await lieu(p, 'horloge'), m3 = await lieu(p, 'marche');
  ok(Math.hypot(h3.x - m3.x, h3.y - m3.y) > d0 * 1.3, 'pincer avec deux doigts rapproche');
  ok((await etat(p)).lieu === null, 'pincer ne choisit pas de lieu');
  for (let n = 0; n < 14; n++) { a = await lieu(p, 'musee'); if (!a.cache && a.y > 90 && a.y < 520 && a.x > 40 && a.x < 990) break; await doigt('touchStart', [[600, 300]]); for (let i = 1; i <= 4; i++) await doigt('touchMove', [[600 - i * 25, 300]]); await doigt('touchEnd', []); await p.waitForTimeout(700); }
  await p.touchscreen.tap(a.x, a.y); await p.waitForTimeout(300);
  e = await etat(p);
  ok(e.lieu === 'musee' && !e.enVol, 'toucher un lieu, mouvement réduit : la caméra y est sans voler (enVol=' + e.enVol + ')');
  await p.waitForTimeout(600);
  
  a = await lieu(p, 'musee');
  await Promise.all([p.waitForURL(/cartes/, { timeout: 30000 }), p.touchscreen.tap(a.x, a.y)]);
  ok(/cartes\/$/.test(p.url()), 'un second toucher ouvre le jeu : ' + p.url());
  await p.goBack(); await pret(p);
  ok((await etat(p)).lieu === 'musee', 'retour au toucher : on retrouve le lieu');
  await ctx.close();
  await b.close();

  // ---------- sans WebGL ----------
  const b2 = await chromium.launch({ args: ['--disable-gpu', '--disable-3d-apis'] });
  p = await b2.newPage({ viewport: { width: 1024, height: 600 } });
  await p.goto(URL); await p.waitForSelector('#liste-jeux a.jeu');
  ok(await p.evaluate(() => document.documentElement.classList.contains('sans-3d')) && !(await p.locator('#toile').isVisible()), 'sans WebGL : la page est la liste (' + await p.locator('#liste-jeux a.jeu').count() + ' liens)');
  
  await b2.close();
})().catch(e => { console.log('ÉCHEC du script', e); process.exit(1); });
