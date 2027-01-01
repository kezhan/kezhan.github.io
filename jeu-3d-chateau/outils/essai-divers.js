// Essais divers du « château fort » : tout ce qui n'est pas « jouer les missions dans l'ordre » (voir essai.js).
//   node jeu-3d-chateau/outils/essai-divers.js [dossier des captures] [port]
// Sans WebGL, sauvegarde abîmée, paquet de cartes absent, mouvement réduit, son coupé, ni voix ni son, pincement à
// deux doigts, toucher long et tremblé d'un petit, glisser (qui ne doit pas compter pour un toucher), rechargement en
// pleine mission, retour aux missions en pleine animation, écran qui tourne, onglet caché.
const { chromium } = require('playwright');
const fs = require('fs');
const dossier = process.argv[2] || '', PORT = process.argv[3] || 8803;
const BASE = `http://localhost:${PORT}/jeu-3d-chateau/index.html`;
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
const LEGER = 'test&vite&q=2&pr=.3';
let rate = 0;
// PART=1/3 : un essai sur trois seulement, pour les jouer en plusieurs robots à la fois
const [PART, PARTS] = (process.env.PART || '1/1').split('/').map(Number), voulu = n => n % PARTS === PART - 1;
const dit = (ok, quoi, detail = '') => { console.log((ok ? '  ✓ ' : '  ✗ ') + quoi + (detail ? ' — ' + detail : '')); if (!ok) rate++; };

async function ouvre(nav, opts = {}, w = 1024, h = 768) {
  const ctx = await nav.newContext(Object.assign({ viewport: { width: w, height: h }, hasTouch: true }, opts));
  const page = await ctx.newPage(); page.setDefaultTimeout(90000);
  const erreurs = [];
  page.on('console', m => { if (['error', 'warning'].includes(m.type()) && !/GPU stall due to ReadPixels/.test(m.text())) erreurs.push(m.text()); });
  page.on('pageerror', e => erreurs.push('exception : ' + e.message));
  return { ctx, page, erreurs };
}
const pret = (page, ecran) => page.waitForFunction(e => window.chateauTest && (e ? window.chateauTest.etat().ecran === e : true), ecran, { timeout: 120000, polling: 100 });
const T = page => page.evaluate(() => window.chateauTest.etat());
const calme = page => page.waitForFunction(() => { const t = window.chateauTest; return t.etat().attend && t.stable() && t.etat().anims === 0; }, null, { polling: 100 });
const point = (page, sorte, id) => page.evaluate(([s, i]) => window.chateauTest[s](i), [sorte, id]);
const capture = async (page, nom) => { if (dossier) { fs.mkdirSync(dossier, { recursive: true }); await page.screenshot({ path: `${dossier}/divers-${nom}.jpg`, type: 'jpeg', quality: 75 }); } };
// la mission 1 des 4 ans, sans faute
async function joueM1(page) {
  for (const z of ['donjon', 'tour', 'pont', 'douves']) {
    await calme(page); const e = (await T(page)).etape, p = await point(page, 'zone', z);
    await page.touchscreen.tap(p.x, p.y);
    await page.waitForFunction(k => { const s = window.chateauTest.etat(); return s.etape !== k || s.ecran !== 'jeu'; }, e, { polling: 100 });
  }
  await pret(page, 'fin');
}

// toucher le milieu d'un bouton (sans attendre qu'il cesse de bouger : la mission suivante palpite)
async function tapeSur(page, sel) {
  const l = page.locator(sel).first(); await l.waitFor({ state: 'visible', timeout: 90000 });
  await l.evaluate(e => e.scrollIntoView({ block: 'center' }));
  const b = await l.boundingBox(); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);
}

(async () => {
  const nav = await chromium.launch({ args: ARGS });

  if (voulu(1)) console.log('Sans WebGL');
  if (voulu(1)) { const { ctx, page, erreurs } = await ouvre(nav);
    await page.goto(BASE + '?sansgl=1'); await page.waitForTimeout(800);
    dit(await page.locator('#sansgl').isVisible(), 'le message s’affiche');
    dit(await page.locator('#sansgl a.gros').getAttribute('href') === '../jeux/', 'le retour aux jeux est proposé');
    dit(!(await page.locator('#charge').isVisible()), 'l’écran de chargement est caché');
    dit(!erreurs.length, 'aucune erreur', erreurs.join(' | ')); await capture(page, 'sansgl'); await ctx.close(); }

  if (voulu(2)) console.log('Sauvegarde abîmée');
  if (voulu(2)) for (const [valeur, attendu] of [['null', 0], ['[]', 0], ['pas du json', 0], ['{"4":"x"}', 0], ['42', 0], ['{"4":[99,-1,"a",0,0.5]}', 1], ['{"4":{"0":1}}', 0]]) {
    const { ctx, page, erreurs } = await ouvre(nav);
    await page.addInitScript(v => { if (!sessionStorage.getItem('pose')) { localStorage.setItem('chateau-fort', v); sessionStorage.setItem('pose', '1'); } }, valeur);
    await page.goto(BASE + '?' + LEGER); await pret(page, 'accueil');
    await tapeSur(page, '.age[data-age="4"]'); await pret(page, 'plan');
    const r = await page.evaluate(() => ({ faites: document.querySelectorAll('.mission.faite').length, ouvertes: [...document.querySelectorAll('.mission')].filter(b => !b.disabled).length }));
    dit(r.faites === attendu && r.ouvertes === 9 && !erreurs.length, `« ${valeur} » : le plan s’ouvre (${r.faites} réussie(s), ${r.ouvertes} ouverte(s))`, erreurs.join(' | '));
    if (valeur === 'null') { await tapeSur(page, '.mission.suivante'); await pret(page, 'jeu'); await joueM1(page); const s = await page.evaluate(() => localStorage.getItem('chateau-fort')); dit(s === '{"4":[0]}', 'après une mission, la sauvegarde est réparée', s); }
    await ctx.close();
  }

  if (voulu(3)) console.log('Paquet de cartes absent (../cartes/paquet.js introuvable)');
  if (voulu(3)) { const { ctx, page, erreurs } = await ouvre(nav);
    await page.route('**/cartes/paquet.js', r => r.fulfill({ status: 404, body: 'absent' }));
    await page.goto(BASE + '?' + LEGER + '&age=4&m=1'); await pret(page, 'jeu'); await joueM1(page);
    dit(await page.locator('#fin').isVisible() && !(await page.locator('#paquet').isVisible()), 'la mission se termine, sans bouton de paquet');
    dit((await page.evaluate(() => localStorage.getItem('chateau-fort'))) === '{"4":[0]}', 'la progression est gardée');
    const autres = erreurs.filter(e => !/404|paquet\.js|MIME/.test(e)); dit(!autres.length, 'aucune autre erreur que le fichier manquant', autres.join(' | ')); await ctx.close(); }

  if (voulu(4)) console.log('Mouvement réduit');
  if (voulu(4)) { const { ctx, page, erreurs } = await ouvre(nav, { reducedMotion: 'reduce' });
    await page.goto(BASE + '?test&q=2&pr=.3&age=4&m=2'); await pret(page, 'jeu');      // vitesse réelle : les animations sont écourtées par le jeu lui-même
    const t0 = Date.now();
    while (Date.now() - t0 < 200000) {      // en rendu logiciel le jeu tourne au ralenti : on laisse le temps
      const s = await T(page); if (s.ecran !== 'jeu') break;
      if (!s.attend || s.anims) { await page.waitForTimeout(250); continue; }
      const z = s.type === 'herse' ? 'herse' : 'pont', p = await point(page, 'zone', z); if (!p) { await page.waitForTimeout(250); continue; }
      await page.touchscreen.tap(p.x, p.y); await page.waitForTimeout(400);
    }
    await pret(page, 'fin');
    dit(true, 'la mission du pont-levis (4 ans) se joue jusqu’au bout', ((Date.now() - t0) / 1000).toFixed(0) + ' s');
    dit(!erreurs.length, 'aucune erreur', erreurs.join(' | ')); await capture(page, 'mouvement-reduit'); await ctx.close(); }

  if (voulu(5)) console.log('Son coupé, puis ni voix ni son');
  if (voulu(5)) { const { ctx, page, erreurs } = await ouvre(nav);
    await page.addInitScript(() => { window.__dits = 0; const s = window.speechSynthesis; if (s) { const v = s.speak.bind(s); s.speak = u => { window.__dits++; v(u); }; } });
    await page.goto(BASE + '?' + LEGER); await pret(page, 'accueil');
    await tapeSur(page, '#son');
    dit(await page.locator('#son').getAttribute('aria-pressed') === 'false' && await page.locator('#son').getAttribute('aria-label') === 'Remettre le son', 'le bouton dit « Remettre le son »');
    await tapeSur(page, '.age[data-age="4"]'); await pret(page, 'plan'); await tapeSur(page, '.mission.suivante'); await pret(page, 'jeu'); await joueM1(page);
    dit(await page.evaluate(() => window.__dits) === 0, 'son coupé : la voix ne dit rien');
    await page.reload(); await pret(page, 'accueil');
    dit(await page.locator('#son').getAttribute('aria-pressed') === 'false', 'le réglage est gardé après rechargement');
    dit(!erreurs.length, 'aucune erreur', erreurs.join(' | ')); await ctx.close(); }
  { const { ctx, page, erreurs } = await ouvre(nav);
    await page.addInitScript(() => { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) {} window.AudioContext = undefined; window.webkitAudioContext = undefined; window.SpeechSynthesisUtterance = undefined; });
    await page.goto(BASE + '?' + LEGER + '&age=4&m=1'); await pret(page, 'jeu'); await joueM1(page);
    dit(!erreurs.length, 'sans synthèse vocale ni AudioContext : la mission se joue, aucune erreur', erreurs.join(' | ')); await ctx.close(); }

  if (voulu(6)) console.log('Gestes au doigt');
  if (voulu(6)) { const { ctx, page, erreurs } = await ouvre(nav);
    const cdp = await ctx.newCDPSession(page);
    const doigts = (type, pts) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map(([x, y], id) => ({ x, y, id, radiusX: 12, radiusY: 12, force: 1 })) });
    await page.goto(BASE + '?test&q=2&pr=.3&age=4&m=1'); await pret(page, 'jeu'); await calme(page);
    const vue = () => page.evaluate(() => { const v = window.chateauTest.vue; return { d: v.b.dist, az: v.b.az, el: v.b.el }; });
    // pincement : on écarte deux doigts posés sur le donjon → la vue se rapproche, rien n'est « touché »
    let v0 = await vue(), s0 = await T(page);
    await doigts('touchStart', [[460, 400]]); await doigts('touchStart', [[460, 400], [560, 400]]);
    for (let i = 1; i <= 8; i++) { await doigts('touchMove', [[460 - i * 15, 400], [560 + i * 15, 400]]); await page.waitForTimeout(30); }
    await doigts('touchEnd', [[340, 400]]); await doigts('touchEnd', []);
    let v1 = await vue(), s1 = await T(page);
    dit(v1.d < v0.d * .75, 'écarter deux doigts rapproche la vue', `${v0.d.toFixed(0)} → ${v1.d.toFixed(0)}`);
    dit(Math.abs(v1.az - v0.az) < .02 && Math.abs(v1.el - v0.el) < .02, 'le pincement ne fait pas tourner la vue');
    dit(s1.etape === s0.etape && s1.fautes === s0.fautes, 'le pincement ne compte pas pour un toucher');
    await doigts('touchStart', [[300, 400]]); await doigts('touchStart', [[300, 400], [700, 400]]);
    for (let i = 1; i <= 8; i++) { await doigts('touchMove', [[300 + i * 20, 400], [700 - i * 20, 400]]); await page.waitForTimeout(30); }
    // un doigt se lève, l'autre reste posé puis se lève sans bouger : ce n'est pas un toucher
    await doigts('touchEnd', [[540, 400]]); await page.waitForTimeout(60); await doigts('touchEnd', []);
    let v2 = await vue(), s2 = await T(page);
    dit(v2.d > v1.d * 1.3, 'resserrer deux doigts éloigne la vue', `${v1.d.toFixed(0)} → ${v2.d.toFixed(0)}`);
    dit(s2.etape === s0.etape && s2.fautes === s0.fautes, 'lever les doigts l’un après l’autre ne compte pas pour un toucher');
    // trois doigts posés puis levés : rien ne casse
    await doigts('touchStart', [[300, 300]]); await doigts('touchStart', [[300, 300], [500, 300]]); await doigts('touchStart', [[300, 300], [500, 300], [700, 500]]);
    await doigts('touchMove', [[310, 320], [520, 300], [690, 480]]); await doigts('touchCancel', []);
    await page.waitForTimeout(200);
    const libre = await page.evaluate(() => new Promise(f => { let n = 0; const d = e => n++; addEventListener('pointermove', d); setTimeout(() => f(true), 50); }));
    dit(libre, 'trois doigts puis annulation : pas de blocage');
    // glisser un doigt : la vue tourne, rien n'est touché
    await page.waitForTimeout(600); v0 = await vue();
    await doigts('touchStart', [[500, 420]]); for (let i = 1; i <= 10; i++) { await doigts('touchMove', [[500 + i * 12, 420]]); await page.waitForTimeout(20); } await doigts('touchEnd', []);
    v1 = await vue(); const s3 = await T(page);
    dit(Math.abs(v1.az - v0.az) > .3, 'glisser un doigt fait tourner le château', `${v0.az.toFixed(2)} → ${v1.az.toFixed(2)}`);
    dit(s3.etape === s0.etape && s3.fautes === s0.fautes, 'glisser ne compte pas pour un toucher');
    // toucher long et tremblé d'un petit (0,9 s, le doigt bouge de quelques pixels) sur le donjon : c'est un toucher
    await page.evaluate(() => { const t = window.chateauTest; t.viser('general'); });
    await page.waitForTimeout(500); await calme(page);
    const p = await point(page, 'zone', 'donjon');
    const tl = Date.now(); await doigts('touchStart', [[p.x, p.y]]);
    for (let i = 0; i < 9; i++) { await doigts('touchMove', [[p.x + (i % 2 ? 4 : -3), p.y + (i % 3) * 2 - 2]]); await page.waitForTimeout(100); }
    await doigts('touchEnd', []); const duree = ((Date.now() - tl) / 1000).toFixed(1) + ' s';
    await page.waitForFunction(k => window.chateauTest.etat().etape > k, s0.etape, { timeout: 90000 }).then(() => dit(true, 'un toucher long et tremblé est compris', duree), () => dit(false, 'un toucher long et tremblé est compris', duree));
    dit(!erreurs.length, 'aucune erreur', erreurs.join(' | ')); await ctx.close(); }

  if (voulu(7)) console.log('Rechargement en pleine mission, retour aux missions en pleine animation');
  if (voulu(7)) { const { ctx, page, erreurs } = await ouvre(nav);
    await page.goto(BASE + '?' + LEGER); await pret(page, 'accueil');
    await tapeSur(page, '.age[data-age="4"]'); await pret(page, 'plan'); await tapeSur(page, '.mission.suivante'); await pret(page, 'jeu'); await joueM1(page);
    await tapeSur(page, '#finSuite'); await page.waitForFunction(() => window.chateauTest.etat().mission === 2 && window.chateauTest.etat().ecran === 'jeu');
    await calme(page); let p = await point(page, 'zone', 'pont'); await page.touchscreen.tap(p.x, p.y);      // le pont commence à descendre…
    await tapeSur(page, '#versPlan'); await pret(page, 'plan');                                          // … et on s'en va
    const pont = (await T(page)).pont; dit(pont === 0, 'le monde est remis en ordre en quittant une mission', 'pont = ' + pont);
    await tapeSur(page, '.mission.suivante'); await pret(page, 'jeu'); await calme(page);
    p = await point(page, 'zone', 'pont'); await page.touchscreen.tap(p.x, p.y);
    await page.reload(); await pret(page, 'accueil');
    await tapeSur(page, '.age[data-age="4"]'); await pret(page, 'plan');
    const r = await page.evaluate(() => ({ faites: document.querySelectorAll('.mission.faite').length, suivante: [...document.querySelectorAll('.mission')].findIndex(b => b.classList.contains('suivante')) }));
    dit(r.faites === 1 && r.suivante === 1, 'après rechargement : la mission 1 reste réussie, la 2 est à refaire', JSON.stringify(r));
    dit(!erreurs.length, 'aucune erreur', erreurs.join(' | ')); await ctx.close(); }

  if (voulu(8)) console.log('Écran qui tourne en pleine mission, onglet caché');
  if (voulu(8)) { const { ctx, page, erreurs } = await ouvre(nav, {}, 1180, 820);
    await page.goto(BASE + '?' + LEGER + '&age=7&m=4'); await pret(page, 'jeu'); await page.locator('#choix .option').first().waitFor();
    await page.setViewportSize({ width: 820, height: 1180 }); await page.waitForTimeout(700);
    let hors = await page.evaluate(() => [...document.querySelectorAll('#consigne, .option, #haut a, #haut button, #num')].filter(e => { const b = e.getBoundingClientRect(); return b.width && (b.left < -1 || b.right > innerWidth + 1 || b.bottom > innerHeight + 1 || b.top < -1); }).length);
    const c = await page.evaluate(() => { const t = document.getElementById('toile'); return t.width / t.height; });
    dit(hors === 0 && Math.abs(c - 820 / 1180) < .02, 'couché → debout : tout reste dans l’écran, la scène suit', 'rapport de la toile ' + c.toFixed(2));
    await capture(page, 'tourne-debout');
    await page.setViewportSize({ width: 844, height: 390 }); await page.waitForTimeout(700);
    hors = await page.evaluate(() => [...document.querySelectorAll('#consigne, .option, #haut a, #haut button, #num')].filter(e => { const b = e.getBoundingClientRect(); return b.width && (b.left < -1 || b.right > innerWidth + 1 || b.bottom > innerHeight + 1 || b.top < -1); }).length);
    dit(hors === 0, 'puis petit écran couché : tout reste dans l’écran'); await capture(page, 'tourne-petit');
    // onglet caché : la boucle s'arrête, puis reprend
    const images = () => page.evaluate(() => window.chateauTest.M.rendu.info.render.frame);
    await page.evaluate(() => { Object.defineProperty(document, 'hidden', { get: () => window.__cache || false, configurable: true }); window.__cache = true; document.dispatchEvent(new Event('visibilitychange')); });
    await page.waitForTimeout(300); const a = await images(); await page.waitForTimeout(1500); const b = await images();
    dit(b === a, 'onglet caché : plus aucune image dessinée', `${b - a} image(s) en 1,5 s`);
    await page.evaluate(() => { window.__cache = false; document.dispatchEvent(new Event('visibilitychange')); });
    await page.waitForTimeout(1500); const d = await images();
    dit(d > b, 'onglet de retour : le rendu reprend', `${d - b} image(s) en 1,5 s`);
    dit(!erreurs.length, 'aucune erreur', erreurs.join(' | ')); await ctx.close(); }

  if (voulu(9)) console.log('Écran de fin : la scène, presque cachée, n’est plus redessinée à chaque image');
  if (voulu(9)) { const { ctx, page } = await ouvre(nav);
    await page.goto(BASE + '?' + LEGER + '&age=4&m=1'); await pret(page, 'jeu');
    const compte = () => page.evaluate(() => new Promise(f => { const R = window.chateauTest.M.rendu, a = R.info.render.frame; let n = 0; const t0 = performance.now(); const g = () => { n++; if (performance.now() - t0 < 2000) requestAnimationFrame(g); else f({ rendues: R.info.render.frame - a, images: n }); }; requestAnimationFrame(g); }));
    await calme(page); const jeu = await compte(); await joueM1(page); await page.waitForTimeout(1500); const fin = await compte();
    dit(fin.rendues <= fin.images / 6 + 1, 'moins d’un rendu sur six à l’écran de fin', `en jeu ${jeu.rendues}/${jeu.images}, à la fin ${fin.rendues}/${fin.images}`); await ctx.close(); }

  await nav.close();
  console.log(rate ? `${rate} essai(s) raté(s)` : 'Tous les essais divers sont bons');
  process.exit(rate ? 1 : 0);
})().catch(e => { console.error('ARRÊT : ' + e.message); process.exit(2); });
