/* Cas tordus des « Gardiens de la planète » : sauvegarde abîmée, localStorage interdit, paquet de cartes absent, pas de voix,
 * son coupé, mouvement réduit, doubles touchers, deux doigts, rechargement en cours de partie.
 *   node jeu-gardiens/outils/robustesse.js      (le site doit être servi sur http://localhost:8123) */
const { chromium } = require('playwright');
const URL0 = 'http://localhost:8123/jeu-gardiens/';
const soucis = []; const note = (ou, q) => { soucis.push(ou + ' : ' + q); console.log('  ! ' + ou + ' : ' + q); };
async function ouvrir(nav, nom, opt, avant) {
  const ctx = await nav.newContext(Object.assign({ viewport: { width: 1024, height: 768 }, hasTouch: true, isMobile: true, locale: 'fr-FR' }, opt || {}));
  const page = await ctx.newPage(); page.setDefaultTimeout(8000);
  page.on('console', m => { if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) note(nom, 'console : ' + m.text()); });
  page.on('pageerror', e => note(nom, 'erreur JS : ' + e.message));
  if (avant) await avant(page, ctx);
  await page.goto(URL0); await page.waitForSelector('html.pret');
  const tap = async sel => { if (/^\.mission/.test(sel)) await page.waitForTimeout(520); const el = typeof sel === 'string' ? page.locator(sel).first() : sel; const b = await el.boundingBox(); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
  return { ctx, page, tap };
}
// la mission « Les lumières » (4 ans) : six lampes à toucher
async function lumieres(page, tap) {
  await tap('.age[data-age="4"]'); await page.waitForSelector('#carte:not([hidden])');
  if (await page.locator('.mission[data-id="maison1"].fermee').count()) await page.evaluate(() => { });
  await tap('.mission:not(.fermee)'); await page.waitForSelector('#jeu:not([hidden])');
}
async function finirPremiere(page, tap) {   // tri1 : poser chaque objet dans son bac
  for (;;) { const o = page.locator('.plateau .objet'); if (!await o.count()) break; await tap('.bac[data-bac="' + await o.first().getAttribute('data-bac') + '"]'); await page.waitForTimeout(520); }
  await page.waitForSelector('#fin:not([hidden])');
}
(async () => {
  const nav = await chromium.launch();
  // 1. sauvegardes abîmées
  for (const v of ['null', '[]', 'abc', '{"fait":null}', '{"fait":"x"}', '{"fait":{"4":null,"7":7}}', '{"fait":{"4":{"tri1":"oui","maison1":99,"x":1}},"muet":"non"}', '""', '{"fait":[1,2]}']) {
    const { ctx, page, tap } = await ouvrir(nav, 'sauvegarde ' + v, {}, async p => { await p.addInitScript(x => { if (!sessionStorage.getItem('pose')) { localStorage.setItem('gardiens-planete', x); sessionStorage.setItem('pose', '1'); } }, v); });
    await tap('.age[data-age="7"]'); await page.waitForSelector('#carte:not([hidden])'); await tap('#btn-retour');
    await lumieres(page, tap); await finirPremiere(page, tap);
    const m = await page.evaluate(() => JSON.parse(localStorage.getItem('gardiens-planete')));
    if (!m || !m.fait || m.fait[4].tri1 !== 3) note('sauvegarde ' + v, 'la partie n’est pas enregistrée proprement : ' + JSON.stringify(m));
    await ctx.close();
  }
  // 2. localStorage interdit
  { const { ctx, page, tap } = await ouvrir(nav, 'localStorage interdit', {}, async p => { await p.addInitScript(() => { const non = () => { throw new DOMException('interdit', 'SecurityError'); }; Storage.prototype.getItem = non; Storage.prototype.setItem = non; }); });
    await lumieres(page, tap); await finirPremiere(page, tap);
    if (await page.locator('#lien-paquet').count()) note('localStorage interdit', 'un paquet est annoncé alors que rien ne peut être gardé');
    await tap('#fin-suite'); await page.waitForSelector('.mission[data-id="tri1"].faite'); await ctx.close(); }
  // 3. paquet.js absent, pas de voix
  { const { ctx, page, tap } = await ouvrir(nav, 'sans paquet ni voix', {}, async (p, c) => { await c.route('**/cartes/paquet.js', r => r.abort()); await p.addInitScript(() => { delete window.speechSynthesis; try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) {} delete window.SpeechSynthesisUtterance; }); });
    await lumieres(page, tap); await finirPremiere(page, tap);
    if (await page.locator('#lien-paquet').count()) note('sans paquet', 'lien vers un paquet inexistant');
    await tap('#redire').catch(() => {}); await ctx.close(); }
  // 4. son coupé + mouvement réduit : la partie se joue pareil, sans fête
  { const { ctx, page, tap } = await ouvrir(nav, 'muet, mouvement réduit', { reducedMotion: 'reduce' });
    await tap('#btn-son'); if (await page.getAttribute('#btn-son', 'aria-pressed') !== 'true') note('muet', 'le bouton son ne change pas d’état');
    await page.evaluate(() => { window.__parle = 0; const s = speechSynthesis.speak.bind(speechSynthesis); speechSynthesis.speak = u => { window.__parle++; s(u); }; });
    await lumieres(page, tap); await finirPremiere(page, tap);
    if (await page.evaluate(() => window.__parle)) note('muet', 'la voix parle alors que le son est coupé');
    if (!await page.evaluate(() => document.querySelector('#fete').hidden)) note('mouvement réduit', 'la fête tourne quand même');
    await page.reload(); await page.waitForSelector('html.pret');
    if (await page.getAttribute('#btn-son', 'aria-pressed') !== 'true') note('muet', 'le réglage du son n’est pas gardé');
    await ctx.close(); }
  // 5. doubles touchers et deux doigts
  { const { ctx, page, tap } = await ouvrir(nav, 'doubles touchers');
    const deux = async sel => { const b = await page.locator(sel).first().boundingBox(); const x = b.x + b.width / 2, y = b.y + b.height / 2; await page.touchscreen.tap(x, y); await page.touchscreen.tap(x, y); };
    await deux('.age[data-age="7"]'); await page.waitForSelector('#carte:not([hidden])'); await page.waitForTimeout(520); await deux('.mission[data-id="tri"]'); await page.waitForSelector('#jeu:not([hidden])');
    // 7 ans : carte choisie puis double toucher sur le bon bac → un seul objet rangé, pas de fausse aide
    let n = await page.locator('.plateau .objet').count();
    const o = page.locator('.plateau .objet').first(), bac = await o.getAttribute('data-bac'); await tap(o); await deux('.bac[data-bac="' + bac + '"]'); await page.waitForTimeout(600);
    if (await page.locator('.plateau .objet').count() !== n - 1) note('double toucher', 'le bac a avalé ' + (n - await page.locator('.plateau .objet').count()) + ' objets');
    if (await page.evaluate(() => { const a = document.querySelector('#aide'); return !a.hidden && a.className.indexOf('astuce') >= 0; })) note('double toucher', 'une aide d’erreur apparaît après une bonne réponse');
    // deux doigts posés sur deux objets différents, lâchés sur leurs bacs : pas de blocage, compte juste
    const cdp = await ctx.newCDPSession(page); const objs = page.locator('.plateau .objet'); const a = await objs.nth(0).boundingBox(), b = await objs.nth(1).boundingBox();
    const ba = await page.locator('.bac[data-bac="' + await objs.nth(0).getAttribute('data-bac') + '"] .bac-img').boundingBox(), bb = await page.locator('.bac[data-bac="' + await objs.nth(1).getAttribute('data-bac') + '"] .bac-img').boundingBox();
    const c = r => ({ x: r.x + r.width / 2, y: r.y + r.height / 2 }); n = await objs.count();
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ id: 1, ...c(a) }, { id: 2, ...c(b) }] });
    for (let i = 1; i <= 6; i++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ id: 1, x: c(a).x + (c(ba).x - c(a).x) * i / 6, y: c(a).y + (c(ba).y - c(a).y) * i / 6 }, { id: 2, x: c(b).x + (c(bb).x - c(b).x) * i / 6, y: c(b).y + (c(bb).y - c(b).y) * i / 6 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); await page.waitForTimeout(700);
    const apresN = await objs.count(); if (apresN !== n - 2 && apresN !== n - 1 && apresN !== n) note('deux doigts', 'compte incohérent : ' + n + ' → ' + apresN);
    // on finit : la mission doit se terminer exactement quand le plateau est vide
    for (;;) { const k = await objs.count(); if (!k) break; if (!await page.locator('#fin').isHidden()) { note('deux doigts', 'la mission se termine avec ' + k + ' objets sur le plateau'); break; } await tap(objs.first()); await tap('.bac[data-bac="' + await objs.first().getAttribute('data-bac') + '"]'); await page.waitForTimeout(450); }
    await page.waitForSelector('#fin:not([hidden])').catch(() => note('deux doigts', 'la mission ne se termine pas'));
    await deux('#fin-suite'); await page.waitForSelector('#carte:not([hidden])');
    // ordonner : double toucher sur une carte = une seule carte posée ; double toucher sur Vérifier ne saute pas le bravo
    await page.evaluate(() => { const m = JSON.parse(localStorage.getItem('gardiens-planete')); m.fait[7].recycle = 3; localStorage.setItem('gardiens-planete', JSON.stringify(m)); }); await page.reload(); await page.waitForSelector('html.pret');
    await tap('.age[data-age="7"]'); await tap('.mission[data-id="temps"]'); await page.waitForSelector('.reserve .carte');
    await deux('.reserve .carte'); await page.waitForTimeout(200);
    if (await page.locator('.rang .carte').count() !== 1) note('double toucher', 'ordonner : ' + await page.locator('.rang .carte').count() + ' cartes posées d’un double toucher');
    await tap('.rang .carte'); for (let i = 0; i < 3; i++) { await tap('.reserve .carte[data-rang="' + i + '"]'); await page.waitForTimeout(320); }
    await deux('.verifier'); await page.waitForTimeout(300);
    if (!await page.locator('.gros.suite').count()) note('double toucher', 'le double toucher sur Vérifier a sauté l’écran du bravo');
    // rechargement en cours de partie : retour à l'accueil, progression gardée, rien de cassé
    await page.reload(); await page.waitForSelector('html.pret');
    if (await page.evaluate(() => document.body.dataset.ecran) !== 'accueil') note('rechargement', 'pas de retour à l’accueil');
    await tap('.age[data-age="7"]'); if (!await page.locator('.mission[data-id="tri"].faite').count()) note('rechargement', 'progression perdue');
    await ctx.close(); }
  // 6. variété : deux parties ne donnent pas les mêmes objets ni le même ordre
  { const { ctx, page, tap } = await ouvrir(nav, 'variété'); const vus = new Set();
    for (let i = 0; i < 6; i++) { await tap('.age[data-age="7"]'); await tap('.mission[data-id="tri"]'); await page.waitForSelector('.plateau .objet'); vus.add(await page.evaluate(() => Array.from(document.querySelectorAll('.plateau .objet')).map(o => o.getAttribute('aria-label')).sort().join('|')));
      const bacs = await page.evaluate(() => new Set(Array.from(document.querySelectorAll('.plateau .objet')).map(o => o.dataset.bac)).size); if (bacs !== 5) note('variété', 'un bac reste sans objet');
      await tap('#btn-retour'); await tap('#btn-retour'); }
    if (vus.size < 3) note('variété', 'le tri de 7 ans propose toujours les mêmes déchets (' + vus.size + ' tirages différents sur 6)');
    await ctx.close(); }
  await nav.close();
  console.log(soucis.length ? '\n' + soucis.length + ' souci(s)' : '\nRobustesse : tout va bien.');
  process.exit(soucis.length ? 1 : 0);
})();
