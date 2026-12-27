/* Cas tordus du « Pays des émotions » : sauvegarde abîmée, localStorage interdit, paquet de cartes absent, pas de voix,
 * son coupé, mouvement réduit, doubles touchers, deux doigts sur la fleur, rechargement, variété des parties.
 *   node jeu-emotions/outils/robustesse.js      (le site doit être servi sur http://localhost:8811) */
const { chromium } = require('playwright');
const URL0 = 'http://localhost:8811/jeu-emotions/';
const soucis = []; const note = (ou, q) => { soucis.push(ou + ' : ' + q); console.log('  ! ' + ou + ' : ' + q); };
async function ouvrir(nav, nom, opt, avant) {
  const ctx = await nav.newContext(Object.assign({ viewport: { width: 1024, height: 768 }, hasTouch: true, isMobile: true, locale: 'fr-FR' }, opt || {}));
  const page = await ctx.newPage(); page.setDefaultTimeout(8000);
  page.on('console', m => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) note(nom, 'console : ' + m.text()); });
  page.on('pageerror', e => note(nom, 'erreur JS : ' + e.message));
  if (avant) await avant(page, ctx);
  await page.goto(URL0); await page.waitForSelector('#accueil:not([hidden])');
  const tap = async sel => { if (/^\.mission/.test(sel)) await page.waitForTimeout(520); const el = typeof sel === 'string' ? page.locator(sel).first() : sel; await el.evaluate(n => { const b = n.getBoundingClientRect(); if (b.top < 0 || b.bottom > innerHeight) n.scrollIntoView({ block: 'center' }); }); const b = await el.boundingBox(); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
  return { ctx, page, tap };
}
// jouer une mission à boutons jusqu'au bravo, en essayant les réponses dans l'ordre
async function finir(page, tap) {
  for (let g = 0, tour = 0; g < 120; g++) {
    if (!await page.locator('#bravo').isHidden()) return true;
    if (await page.locator('#bulleSuite').isVisible()) { await page.waitForTimeout(500); await tap('#bulleSuite'); await page.waitForTimeout(300); tour = 0; continue; }
    const o = page.locator('.options:not(.fini) .opt:not(.bon)'); const k = await o.count();
    if (k) { await tap(o.nth(tour++ % k)); await page.waitForTimeout(200); } else await page.waitForTimeout(150);
  }
  return false;
}
(async () => {
  const nav = await chromium.launch();
  for (const v of ['null', '[]', 'abc', '{"fait":null}', '{"fait":"x"}', '{"fait":{"4":{"joie":1},"7":7}}', '{"fait":{"4":["joie","inconnue",3,null]},"muet":"non"}', '""']) {
    const { ctx, page, tap } = await ouvrir(nav, 'sauvegarde ' + v, {}, async p => { await p.addInitScript(x => { if (!sessionStorage.getItem('pose')) { localStorage.setItem('jeu-emotions', x); sessionStorage.setItem('pose', '1'); } }, v); });
    await tap('.age[data-age="7"]'); await page.waitForSelector('#carte:not([hidden])'); await tap('#changer');
    await tap('.age[data-age="4"]'); await tap('.mission[data-i="1"]'); if (!await finir(page, tap)) note('sauvegarde ' + v, 'mission non terminée');
    const m = await page.evaluate(() => JSON.parse(localStorage.getItem('jeu-emotions')));
    if (!m || !Array.isArray(m.fait[4]) || m.fait[4].indexOf('colere') < 0 || m.fait[4].some(x => typeof x !== 'string')) note('sauvegarde ' + v, 'enregistrement incorrect : ' + JSON.stringify(m));
    await ctx.close();
  }
  { const { ctx, page, tap } = await ouvrir(nav, 'localStorage interdit', {}, async p => { await p.addInitScript(() => { const non = () => { throw new DOMException('interdit', 'SecurityError'); }; Storage.prototype.getItem = non; Storage.prototype.setItem = non; }); });
    await tap('.age[data-age="4"]'); await tap('.mission[data-i="0"]'); if (!await finir(page, tap)) note('localStorage interdit', 'mission non terminée');
    await tap('#versCarte'); await page.waitForSelector('.mission.faite'); await ctx.close(); }
  // paquet absent, pas de voix : on termine tout un chemin (5 missions déjà notées sauf une) et le cadeau s'affiche sans lien mort
  { const { ctx, page, tap } = await ouvrir(nav, 'sans paquet ni voix', {}, async (p, c) => { await c.route('**/cartes/paquet.js', r => r.abort()); await p.addInitScript(() => { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) {} localStorage.setItem('jeu-emotions', JSON.stringify({ fait: { 4: ['colere', 'surprise', 'atelier1', 'fleur1'], 7: [] } })); }); });
    await tap('.age[data-age="4"]'); await tap('.mission[data-i="0"]'); if (!await finir(page, tap)) note('sans paquet', 'mission non terminée');
    await tap('#redire').catch(() => {}); await tap('#versCarte'); await page.waitForSelector('#cadeau:not([hidden])').catch(() => note('sans paquet', 'pas d’écran de fin de chemin'));
    if (await page.locator('#ouvrir').isVisible()) note('sans paquet', 'bouton vers un paquet inexistant');
    await tap('#continuer'); await page.waitForSelector('#carte:not([hidden])'); await ctx.close(); }
  // avec paquet : donné une seule fois par chemin
  { const { ctx, page, tap } = await ouvrir(nav, 'paquet', {}, async p => { await p.addInitScript(() => { if (!localStorage.getItem('jeu-emotions')) localStorage.setItem('jeu-emotions', JSON.stringify({ fait: { 4: ['colere', 'surprise', 'atelier1', 'fleur1'], 7: [] } })); }); });
    await tap('.age[data-age="4"]'); await tap('.mission[data-i="0"]'); await finir(page, tap); await tap('#versCarte'); await page.waitForSelector('#cadeau:not([hidden])');
    if (!await page.locator('#ouvrir').isVisible()) note('paquet', 'pas de paquet au bout du chemin');
    const n1 = await page.evaluate(() => JSON.parse(localStorage.getItem('cartes-album-4') || '{}').paquets);
    await tap('#continuer'); await tap('.mission[data-i="0"]'); await finir(page, tap); await tap('#versCarte'); await page.waitForTimeout(400);
    const n2 = await page.evaluate(() => JSON.parse(localStorage.getItem('cartes-album-4') || '{}').paquets);
    if (n1 !== 1 || n2 !== 1) note('paquet', 'paquets donnés : ' + n1 + ' puis ' + n2 + ' (attendu 1 puis 1)');
    await ctx.close(); }
  { const { ctx, page, tap } = await ouvrir(nav, 'muet, mouvement réduit', { reducedMotion: 'reduce' });
    await tap('#son'); await page.evaluate(() => { window.__parle = 0; const s = speechSynthesis.speak.bind(speechSynthesis); speechSynthesis.speak = u => { window.__parle++; s(u); }; });
    await tap('.age[data-age="4"]'); await tap('.mission[data-i="4"]'); await page.waitForSelector('.fleur');
    for (let i = 0; i < 4; i++) { const a = await page.locator('#etapes i.ok').count(); await tap('.fleur'); await page.waitForFunction(n => document.querySelectorAll('#etapes i.ok').length > n, a, { timeout: 12000 }).catch(() => note('mouvement réduit', 'la fleur ne compte pas')); }
    await page.waitForTimeout(600); await tap('#bulleSuite'); await page.waitForSelector('#bravo:not([hidden])').catch(() => note('mouvement réduit', 'pas de bravo'));
    if (await page.evaluate(() => window.__parle)) note('muet', 'la voix parle alors que le son est coupé');
    if (await page.evaluate(() => getComputedStyle(document.querySelector('#confettis')).display !== 'none')) note('mouvement réduit', 'confettis quand même');
    await page.reload(); if (await page.getAttribute('#son', 'aria-pressed') !== 'true') note('muet', 'réglage non gardé');
    await ctx.close(); }
  { const { ctx, page, tap } = await ouvrir(nav, 'doubles touchers');
    const deux = async sel => { const b = await (typeof sel === 'string' ? page.locator(sel).first() : sel).boundingBox(); const x = b.x + b.width / 2, y = b.y + b.height / 2; await page.touchscreen.tap(x, y); await page.touchscreen.tap(x, y); };
    await deux('.age[data-age="4"]'); await page.waitForSelector('#carte:not([hidden])'); await page.waitForTimeout(520); await deux('.mission[data-i="0"]'); await page.waitForSelector('.opt');
    // double toucher sur chaque carte : jamais deux manches avalées d'un coup
    for (let g = 0; g < 40 && await page.locator('#bravo').isHidden(); g++) {
      if (await page.locator('#bulleSuite').isVisible()) { const avant = await page.locator('#etapes i.ok').count(); await page.waitForTimeout(500); await deux('#bulleSuite'); await page.waitForTimeout(400); const ap = await page.locator('#etapes i.ok').count(); if (ap > avant + 1) note('double toucher', 'deux manches passées d’un coup'); continue; }
      const o = page.locator('.options:not(.fini) .opt:not(.bon):not(.vu)'); if (await o.count()) { await deux(o.first()); await page.waitForTimeout(250); } else await page.waitForTimeout(150);
    }
    if (await page.locator('#bravo').isHidden()) note('double toucher', 'mission non terminée');
    await deux('#suite'); await page.waitForTimeout(500);
    if (await page.evaluate(() => document.body.dataset.ecran) !== 'jeu' || !await page.locator('#bravo').isHidden()) note('double toucher', '« Mission suivante » touché deux fois : écran incohérent');
    // la fleur : deux doigts, puis un appui long, puis des tapotements nerveux → toujours 4 respirations, jamais de blocage
    await tap('#maison'); await tap('.mission[data-i="4"]'); await page.waitForSelector('.fleur');
    const cdp = await ctx.newCDPSession(page), f = await page.locator('.fleur').boundingBox(), cx = f.x + f.width / 2, cy = f.y + f.height / 2;
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ id: 1, x: cx - 20, y: cy }, { id: 2, x: cx + 20, y: cy }] }); await page.waitForTimeout(300);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    for (let i = 0; i < 12; i++) { await page.touchscreen.tap(cx, cy); await page.waitForTimeout(130); }
    await page.waitForFunction(() => document.querySelectorAll('#etapes i.ok').length >= 1, null, { timeout: 12000 }).catch(() => note('fleur', 'tapotements : aucune respiration comptée'));
    for (let g = 0; g < 8 && !await page.locator('#bulleSuite').isVisible(); g++) { const a = await page.locator('#etapes i.ok').count(); await tap('.fleur'); await page.waitForFunction(n => document.querySelectorAll('#etapes i.ok').length > n, a, { timeout: 12000 }).catch(() => {}); }
    if (await page.locator('#etapes i.ok').count() !== 4) note('fleur', await page.locator('#etapes i.ok').count() + ' respirations comptées au lieu de 4');
    // retour à la carte pendant que la fleur bouge : rien ne continue derrière
    await tap('#maison'); await tap('.mission[data-i="4"]'); await tap('.fleur'); await page.waitForTimeout(300); await tap('#maison'); await page.waitForTimeout(600);
    await page.reload(); await page.waitForSelector('#accueil:not([hidden])'); await tap('.age[data-age="4"]');
    if (!await page.locator('.mission[data-i="0"].faite').count()) note('rechargement', 'progression perdue');
    await ctx.close(); }
  { const { ctx, page, tap } = await ouvrir(nav, 'variété'); const vus = new Set();
    for (let i = 0; i < 6; i++) { await tap('.age[data-age="7"]'); await tap('.mission[data-i="1"]'); await page.waitForSelector('.opt'); vus.add(await page.evaluate(() => Array.from(document.querySelectorAll('.opt')).map(o => o.textContent).join('|'))); await tap('#maison'); await tap('#changer'); }
    if (vus.size < 2) note('variété', 'les réponses sont toujours dans le même ordre');
    await ctx.close(); }
  await nav.close();
  console.log(soucis.length ? '\n' + soucis.length + ' souci(s)' : '\nRobustesse : tout va bien.');
  process.exit(soucis.length ? 1 : 0);
})();
