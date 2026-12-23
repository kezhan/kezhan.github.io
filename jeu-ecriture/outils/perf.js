// Fluidité sur tablette : processeur ralenti 4 fois (CDP Emulation.setCPUThrottlingRate), écran 1180x820 à 2 pixels par point.
// Pendant le tracé au doigt (vrais événements tactiles, 120 par seconde) et pendant la démonstration animée, on mesure :
//   - le temps de fil principal par image (script, style, mise en page, total des tâches), d'après Performance.getMetrics ;
//   - l'intervalle entre deux images (médiane, 95e centile, pire) ;
//   - le délai doigt -> encre : de l'horodatage du pointermove jusqu'au trait posé dans le canvas, puis jusqu'à l'image suivante ;
//   - le temps de traitement du lever du crayon (le jugement du geste), quand il dépasse 16 ms.
//
//   python3 -m http.server 8732                  (depuis la racine du dépôt)
//   node jeu-ecriture/outils/perf.js             (le jeu du disque)
//   node jeu-ecriture/outils/perf.js --ref HEAD~5   (une ancienne version, pour comparer)
const { chromium } = require('playwright');
const { execSync } = require('child_process');
const path = require('path');
const A = process.argv.slice(2), opt = (n, d) => { const i = A.indexOf('--' + n); return i < 0 ? d : A[i + 1]; };
const URL0 = opt('url', 'http://127.0.0.1:8732/jeu-ecriture/'), REF = opt('ref', ''), FREIN = +opt('frein', 4), RACINE = path.resolve(__dirname, '..', '..');
const VA = "va: function (a, id, r, ph) { age = String(a); document.body.dataset.age = age; etape = M.ETAPES[age].filter(function (e) { return e.id === id; })[0]; liste = fichesDe(etape); ecrits = []; rang = r || 0; iPhase = ph || 0; ecran('ecrire'); lance(); return liste.length; },";

function echant(P, pas) {
  const out = [P[0]]; let reste = pas;
  for (let i = 1; i < P.length; i++) { const a = P[i - 1], b = P[i], d = Math.hypot(b.x - a.x, b.y - a.y); if (!d) continue; let u = reste; while (u <= d) { out.push({ x: a.x + (b.x - a.x) * u / d, y: a.y + (b.y - a.y) * u / d }); u += pas; } reste = u - d; }
  return out;
}
const q = (v, p) => { const s = v.slice().sort((a, b) => a - b); return s.length ? s[Math.min(s.length - 1, Math.floor(p * (s.length - 1)))] : NaN; };
const f1 = x => (Math.round(x * 10) / 10).toFixed(1).padStart(6);

(async () => {
  const b = await chromium.launch(), ctx = await b.newContext({ viewport: { width: 1180, height: 820 }, deviceScaleFactor: 2, hasTouch: true });
  await ctx.addInitScript(() => {
    try { localStorage.setItem('cahier-ecriture', JSON.stringify({ son: false, main: 'd', prenom: 'Zoé', fait: { 4: {}, 7: {} }, cours: { 4: {}, 7: {} }, ecrit: { 4: {}, 7: {} }, carnet: { 4: {}, 7: {} } })); } catch (e) { }
    // sondes : l'heure de chaque trait posé dans le canvas, de chaque pointermove, de chaque image
    window.__s = { ev: [], img: [], on: false, leve: [] };
    // le temps de traitement du lever du crayon (le jugement du geste), mesuré par le navigateur (Event Timing)
    try { new PerformanceObserver(l => l.getEntries().forEach(e => { if (e.name === 'pointerup') window.__s.leve.push(e.processingEnd - e.processingStart); })).observe({ type: 'event', durationThreshold: 16, buffered: false }); } catch (e) { }
    const S = window.__s, st = CanvasRenderingContext2D.prototype.stroke;
    CanvasRenderingContext2D.prototype.stroke = function () { const r = st.apply(this, arguments); if (S.on && S.cur) { S.cur.dessin = performance.now(); } return r; };
    addEventListener('pointermove', e => { if (!S.on) return; S.cur = { t: e.timeStamp, recu: performance.now() }; S.ev.push(S.cur); }, true);
    (function boucle(h) { if (S.on) { S.img.push(h); const n = performance.now(); for (let i = S.ev.length - 1; i >= 0 && S.ev[i].image === undefined; i--) S.ev[i].image = n; } requestAnimationFrame(boucle); })(0);
  });
  const p = await ctx.newPage(), cdp = await ctx.newCDPSession(p);
  p.on('pageerror', e => console.log('ERREUR', e.message));
  if (REF) for (const f of ['jeu.js', 'modeles.js', 'style.css', 'index.html']) {
    let src = execSync('git show ' + REF + ':jeu-ecriture/' + f, { cwd: RACINE, maxBuffer: 1 << 26 }).toString();
    if (f === 'jeu.js' && !/\bva: function/.test(src)) src = src.replace('garde: function () { return JSON.parse(JSON.stringify(etat)); }', VA + ' garde: function () { return JSON.parse(JSON.stringify(etat)); }');
    await p.route(u => new URL(u).pathname === '/jeu-ecriture/' + (f === 'index.html' ? '' : f), r => r.fulfill({ body: src, contentType: f.endsWith('.js') ? 'text/javascript' : f.endsWith('.css') ? 'text/css' : 'text/html' }));
  }
  await p.goto(URL0); await p.waitForFunction(() => window.CahierEcriture && window.CahierEcriture.va);
  await cdp.send('Performance.enable'); await cdp.send('Emulation.setCPUThrottlingRate', { rate: FREIN });
  const metr = async () => { const m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(x => { m[x.name] = x.value; }); return m; };
  const T = (type, pt) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: pt ? [{ x: pt.x, y: pt.y, id: 1, radiusX: 9, radiusY: 9, force: 0.5 }] : [] });
  console.log('Fluidité — ' + (REF ? 'version ' + REF : 'version du disque') + ', processeur ralenti ' + FREIN + ' fois, 1180x820 à 2 px/pt');
  console.log('                                              par image, fil principal (ms)         intervalle entre images (ms)   doigt -> encre (ms)');
  console.log('scène                                images   script  style  m.e.p.  tâches      médiane    p95   pire          canvas: méd.   p95  | image: méd.   p95');

  async function mesure(nom, action, traceAussi) {
    await p.waitForTimeout(300);
    await p.evaluate(() => { const S = window.__s; S.ev = []; S.img = []; S.leve = []; S.cur = null; S.on = true; });
    const m0 = await metr(); await action(); const m1 = await metr();
    await p.waitForTimeout(250);
    const S = await p.evaluate(() => { const s = window.__s; s.on = false; const l = s.leve; s.leve = []; return { ev: s.ev, img: s.img, leve: l }; });
    const n = Math.max(1, S.img.length), d = k => (m1[k] - m0[k]) * 1000 / n, iv = S.img.slice(1).map((h, i) => h - S.img[i]);
    const lc = S.ev.filter(e => e.dessin).map(e => e.dessin - e.t), li = S.ev.filter(e => e.image !== undefined).map(e => e.image - e.t);
    console.log(nom.padEnd(36) + String(n).padStart(6) + '  ' + f1(d('ScriptDuration')) + ' ' + f1(d('RecalcStyleDuration')) + '  ' + f1(d('LayoutDuration')) + '  ' + f1(d('TaskDuration')) + '       ' + f1(q(iv, 0.5)) + ' ' + f1(q(iv, 0.95)) + ' ' + f1(Math.max(...iv)) +
      (traceAussi ? '              ' + f1(q(lc, 0.5)) + ' ' + f1(q(lc, 0.95)) + '  |      ' + f1(q(li, 0.5)) + ' ' + f1(q(li, 0.95)) + '   (' + lc.length + ' points)' + '   lever du crayon : ' + (S.leve.length ? S.leve.map(x => Math.round(x)).join(', ') + ' ms' : 'moins de 16 ms') : ''));
  }
  async function ecrit(pts, hz) {        // un doigt qui écrit : un point tous les 1000/hz ms
    const t0 = Date.now(); await T('touchStart', pts[0]);
    for (let i = 1; i < pts.length; i++) { const due = t0 + i * 1000 / hz, w = due - Date.now(); if (w > 0) await new Promise(r => setTimeout(r, w)); await T('touchMove', pts[i]); }
    await T('touchEnd');
  }
  const va = (a, id, r, ph) => p.evaluate(([a2, i2, r2, f2]) => window.CahierEcriture.va(a2, i2, r2, f2), [a, id, r, ph]);
  const attendu = () => p.evaluate(() => window.CahierEcriture.attendu());

  // 1. tracé : le chiffre 0 des 4 ans (pointillés), puis « maman » d'un seul fil (7 ans), puis une phrase à copier
  await va('4', 'chiffres1', 0, 0); await p.waitForTimeout(2500);
  let E = echant(await attendu(), 4); await mesure('tracé : chiffre 0 (4 ans)', () => ecrit(E, 120), true);
  await va('7', 'mots2', 2, 0); await p.waitForTimeout(600);
  E = echant(await attendu(), 4); await mesure('tracé : mot « maman » (7 ans)', () => ecrit(E, 120), true);
  await va('7', 'phrases', 0, 0); await p.waitForTimeout(600);
  E = echant(await attendu(), 3); await mesure('tracé : phrase, 1er trait (7 ans)', () => ecrit(E, 120), true);
  // 2. le tracé refusé : le jugement le plus long (tout le mot à l'envers), puis l'encre qui pâlit
  await va('7', 'mots2', 2, 0); await p.waitForTimeout(600);
  E = echant((await attendu()).reverse(), 4); await mesure('tracé refusé : « maman » à l’envers', async () => { await ecrit(E, 120); await p.waitForTimeout(600); }, true);
  // 3. la démonstration animée
  await va('4', 'vagues', 0, 0); await mesure('démonstration : les vagues (4 ans)', async () => { await p.waitForTimeout(3500); });
  await va('7', 'mots2', 2, 0); await mesure('démonstration : « maman »', async () => { await p.waitForTimeout(3500); });
  await va('7', 'phrases', 0, 0); await mesure('démonstration : une phrase', async () => { await p.waitForTimeout(3500); });
  // 4. au repos : la page d'écriture ouverte, personne ne touche (le point de départ qui bat)
  await va('7', 'boucles', 0, 1); await p.waitForTimeout(6000); await mesure('au repos, page ouverte', () => p.waitForTimeout(2000));
  // 5. le sommaire et la fin (confettis)
  await p.evaluate(() => { document.getElementById('maison').click(); }); await p.waitForTimeout(1200); await mesure('sommaire au repos', () => p.waitForTimeout(1500));
  await b.close();
})();
