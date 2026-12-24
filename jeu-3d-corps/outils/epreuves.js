// Les cas tordus.  node outils/epreuves.js [sauvegarde | doigts | tunnel | ecran | divers]   (sans argument : tout)
const { serveur, navigateur, page, pret, vite, aide, ou, jouer } = require('./commun.js');
const soucis = [], ok = (v, quoi) => { console.log(v ? '  ✓' : '  ✗', quoi); if (!v) soucis.push(quoi); };
const ecran = p => p.evaluate(() => window.__jeu.etat.ecran), etat = p => p.evaluate(() => ({ ...window.__jeu.etat }));
const attendu = p => p.waitForFunction(() => window.__jeu.etat.attendu);
let s, nav;
const ouvre = async (q, o = {}, W = 1024, H = 768) => { const p = await page(nav, W, H, soucis, o); await p.goto(s.base + q); await pret(p); await vite(p, 4); return p; };
const P = {
  async sauvegarde() {
    for (const v of ['null', '[]', '{', '12', '{"4":"coeur"}', '{"4":[null,7,"rien"]}', '{"4":{"a":1},"7":null}', '{"4":["coeur","coeur"]}']) {
      const p = await ouvre('?age=4&q=3', { avant: `localStorage.setItem('voyage-corps', ${JSON.stringify(v)})` });
      ok(await ecran(p) === 'plan' && await p.locator('.mission:not(:disabled)').count() >= 1, 'sauvegarde abîmée : ' + v); await p.context().close();
    }
    const p = await ouvre('?age=4&m=1&q=3', { avant: "Object.defineProperty(window, 'localStorage', { get() { throw new Error('interdit'); } })" });
    const r = await jouer(p, { faux: false }); ok(r.ok, 'localStorage interdit : mission jouée');
    await p.locator('#suite').tap(); ok(await p.locator('.mission.faite').count() === 1, 'localStorage interdit : l’étoile reste pour la séance'); await p.context().close();
  },
  async doigts() {
    let p = await ouvre('?age=4&m=1&q=3'); await attendu(p);
    const cdp = await p.context().newCDPSession(p), T = (type, pts) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map(([x, y, id]) => ({ x, y, id })) });
    const suite = () => p.waitForFunction(() => window.__jeu.etat.type === 'tape' && window.__jeu.etat.attendu, null, { timeout: 30000 }).then(() => true, () => false);
    let q = await ou(p, 'coeur');
    await T('touchStart', [[q.x, q.y, 0]]); await T('touchCancel', []); await p.waitForTimeout(300);
    ok((await etat(p)).attendu, 'geste annulé par le système : ne compte pas');
    await p.touchscreen.tap(15, 740); await p.touchscreen.tap(15, 740); ok(/cœur/.test(await aide(p)), 'toucher à côté deux fois : une aide → ' + await aide(p));
    q = await ou(p, 'coeur'); await T('touchStart', [[q.x, q.y, 0]]);
    for (let i = 0; i < 30; i++) await T('touchMove', [[q.x + (i % 2 ? 6 : -6), q.y + (i % 3) * 3, 0]]);
    await T('touchEnd', []); ok(await suite(), 'doigt qui tremble : le toucher compte'); await p.context().close();
    p = await ouvre('?age=4&m=1&q=3'); await attendu(p); q = await ou(p, 'coeur');
    { const c = await p.context().newCDPSession(p), T2 = (type, pts) => c.send('Input.dispatchTouchEvent', { type, touchPoints: pts.map(([x, y, id]) => ({ x, y, id })) });
      await T2('touchStart', [[30, 700, 0]]); await p.waitForTimeout(400); await T2('touchStart', [[30, 700, 0], [q.x, q.y, 1]]); await T2('touchEnd', []);
      ok(await p.waitForFunction(() => window.__jeu.etat.type === 'tape', null, { timeout: 30000 }).then(() => true, () => false), 'une paume posée n’empêche pas de jouer'); }
    await p.context().close();
    p = await ouvre('?age=7&m=9&q=3'); await attendu(p); q = await ou(p, 'coeur');
    await Promise.all([1, 2, 3, 4].map(() => p.touchscreen.tap(q.x, q.y))); await p.waitForTimeout(600);
    ok((await etat(p)).etape <= 1, 'toucher en rafale : une seule étape passée');
    ok((await jouer(p, { faux: false })).ok, 'la mission se finit après la rafale');
    await p.context().close();
    p = await ouvre('?age=4&m=1&q=3'); await attendu(p); await p.waitForTimeout(1200);
    const f = await p.evaluate(() => { const r = window.__jeu.ou('coeur'); return r; });
    // le foie est visible sans être dans la question : il est nommé pour ce qu'il est
    const v = await p.evaluate(([x, y]) => window.__jeu.nomme(x, y), await p.evaluate(() => { const e = window.__jeu.ouRepere('foie'); return [e.x, e.y]; }));
    ok(f && v === 'foie', 'un organe hors question est reconnu (foie) : ' + v); await p.context().close();
  },
  async tunnel() {
    for (const [age, m, k] of [[4, 6, 2], [7, 3, 3]]) {
      const p = await ouvre(`?age=${age}&m=${m}&q=3`);
      const t = Date.now(); while ((await etat(p)).type !== 'tunnel' && Date.now() - t < 90000) { const a = (await etat(p)).attendu; if (a) { const q = await ou(p, a[0]); if (q) await p.touchscreen.tap(q.x, q.y); } await p.waitForTimeout(150); }
      await attendu(p); await vite(p, 12); await p.waitForTimeout(12000);
      const c = await p.evaluate(() => [window.__jeu.T.compte, Math.round(window.__jeu.T.q)]);
      ok(c[0] === 0, `${age} ans, tunnel : sans toucher, on ne gagne pas (${c[0]} bulle sur ${c[1]} m)`); ok(/doigt/.test(await aide(p)) || age === 7, 'l’aide explique de piloter');
      await p.context().close();
    }
    const p = await ouvre('?age=7&m=8&q=3', { calme: true }); await attendu(p); await p.waitForTimeout(3500);
    const a = await p.evaluate(() => window.__jeu.T.q); await p.waitForTimeout(1500); const b = await p.evaluate(() => window.__jeu.T.q);
    ok(b > a, 'mouvement réduit : le tunnel avance sans qu’on touche'); await p.context().close();
  },
  async ecran() {
    let p = await ouvre('?age=7&m=3&q=3'); await attendu(p); await p.setViewportSize({ width: 768, height: 1024 }); await p.waitForTimeout(500);
    ok((await jouer(p, { faux: false, surEtape: async () => { const v = p.viewportSize(); await p.setViewportSize({ width: v.height, height: v.width }); } })).ok, 'écran tourné à chaque étape (7 ans, mission 3)'); await p.context().close();
    p = await ouvre('?age=4&m=7&q=3'); await p.setViewportSize({ width: 390, height: 844 });
    ok((await jouer(p, { faux: false, surEtape: async () => { const v = p.viewportSize(); await p.setViewportSize({ width: v.height, height: v.width }); } })).ok, 'écran tourné (4 ans, le bras)'); await p.context().close();
    p = await ouvre('?age=4&m=6&q=3&tout'); await attendu(p); const q = await ou(p, 'coeur'); await p.touchscreen.tap(q.x, q.y);
    await p.waitForFunction(() => document.getElementById('voile').classList.contains('vu'), null, { polling: 20 }); await p.locator('#versPlan').tap(); await p.waitForTimeout(500);
    ok(await ecran(p) === 'plan' && !await p.evaluate(() => document.getElementById('voile').classList.contains('vu')), 'retour à la carte pendant le fondu : le voile est ouvert');
    for (const i of [7, 6, 5, 0]) { await p.locator('.mission').nth(i).tap({ force: true }); await p.waitForTimeout(150); if (i) await p.locator('#versPlan').tap(); }
    ok((await jouer(p, { faux: false })).ok, 'quatre missions ouvertes coup sur coup : la dernière se joue');
    await p.reload(); await pret(p); ok(await p.evaluate(() => window.__jeu.etat.ecran) === 'jeu', 'rechargement en cours de partie');
    await p.locator('#versPlan').tap(); await p.locator('#changerAge').tap(); await p.locator('.age[data-age="7"]').tap(); ok(await ecran(p) === 'plan', 'changer d’âge'); await p.context().close();
  },
  async divers() {
    // une première image très lente (tablette qui prépare ses matières) ne doit pas figer la caméra en mouvement réduit
    { const p = await ouvre('?age=7&m=4&q=3', { calme: true, avant: "{ const c = WebGL2RenderingContext.prototype; let t0 = 0; for (const f of ['drawElements', 'drawArrays']) { const g = c[f]; c[f] = function (...a) { if (window.__jeu && window.__jeu.etat.ecran === 'jeu' && window.__jeu.images <= 1 && !t0) { t0 = performance.now(); while (performance.now() - t0 < 900); } return g.apply(this, a); }; } }" });
      await attendu(p); await p.waitForTimeout(3000); const c = await p.evaluate(() => { const v = window.__jeu.vue; return [window.__jeu.images, Math.abs(v.h - v.b.h)]; }); ok(c[0] > 5 && c[1] < .01, 'images lentes en mouvement réduit : la caméra arrive quand même (' + c[0] + ' images)'); await p.context().close(); }
    let p = await ouvre('?age=4&m=1&q=3', { avant: "delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.AudioContext = window.webkitAudioContext = undefined;" });
    ok((await jouer(p, {})).ok, 'ni voix ni son sur l’appareil'); await p.context().close();
    p = await ouvre('?age=4&m=2&q=3'); await p.locator('#son').tap(); ok((await jouer(p, {})).ok, 'son coupé');
    await p.evaluate(() => { Object.defineProperty(document, 'hidden', { value: true, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); });
    let a = await p.evaluate(() => window.__jeu.images); await p.waitForTimeout(1200); ok(await p.evaluate(() => window.__jeu.images) === a, 'onglet caché : plus une image dessinée');
    await p.evaluate(() => { Object.defineProperty(document, 'hidden', { value: false, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); });
    await p.waitForTimeout(500); ok(await p.evaluate(() => window.__jeu.images) > a, 'onglet revenu : le dessin repart');
    await p.locator('#suite').tap(); await p.waitForTimeout(2500); a = await p.evaluate(() => window.__jeu.images); await p.waitForTimeout(1200); ok(await p.evaluate(() => window.__jeu.images) === a, 'carte du voyage : rendu arrêté'); await p.context().close();
    p = await page(nav, 1024, 768, soucis); await p.goto(s.base + '?sansgl=1'); ok(await p.locator('#sansgl a.gros').isVisible(), 'sans WebGL : message et retour'); await p.context().close(); soucis.splice(0, soucis.length, ...soucis.filter(x => !/pas de WebGL/.test(x)));
    p = await ouvre('?age=4&m=1&q=3'); await p.evaluate(() => { const x = document.getElementById('toile').getContext('webgl2').getExtension('WEBGL_lose_context'); x.loseContext(); setTimeout(() => x.restoreContext(), 300); });
    await p.waitForTimeout(1500); await pret(p); await vite(p, 4); ok((await jouer(p, { faux: false })).ok, 'carte graphique perdue puis rendue : le jeu repart'); await p.context().close(); soucis.splice(0, soucis.length, ...soucis.filter(x => !/Context Lost|Context Restored/i.test(x)));
  }
};
(async () => {
  s = await serveur(); nav = await navigateur();
  for (const n of process.argv[2] ? [process.argv[2]] : Object.keys(P)) { console.log(n); await P[n]().catch(e => { soucis.push(n + ' : ' + e.message); console.log('  ✗', e.message.split('\n')[0]); }); }
  await nav.close(); s.ferme(); console.log(soucis.length ? '✗ ' + soucis.length + ' souci(s)\n  ' + soucis.join('\n  ') : '✓ tout va bien'); process.exit(soucis.length ? 1 : 0);
})();
