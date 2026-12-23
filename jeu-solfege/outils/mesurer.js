// Mesure la fluidité sur une tablette lente : processeur ralenti 4 fois, écran 1180x820.
//   node mesurer.js <adresse de base> [--fois=3] [--ralenti=4]
//   ex. : node mesurer.js http://127.0.0.1:8201/
// Trois moments, toujours le même parcours : l'accueil, en jeu (4 ans, étape 1, l'oiseau caché chante), la fête (dernière bonne réponse,
// confettis et carton « étape réussie »). Pour chacun, sur une fenêtre de 3 s :
//   script (ms par image, moyenne et p95), fil principal (tout le travail : script, style, mise en page, peinture ; ms par image),
//   tâches longues (> 50 ms : nombre, durée totale, la pire), images par seconde et images perdues (%),
//   cpuFil / cpuScript : millisecondes de processeur consommées par seconde par le fil de la page (en tout / en script),
//   la mesure la plus fiable quand la machine est chargée par autre chose,
//   et le délai entre un toucher et la première image qui montre la réaction (ms).
// Le parcours est rejoué --fois fois ; la dernière ligne « RESULTAT {...} » donne la médiane (et le détail de chaque tour).
'use strict';
const { chromium } = require('playwright');
const args = process.argv.slice(2), libres = args.filter(a => !a.startsWith('--'));
const opt = (n, d) => { const a = args.find(x => x.startsWith('--' + n + '=')); return a ? a.split('=')[1] : d; };
if (!libres.length) { console.error('usage : node mesurer.js <adresse de base> [--fois=3] [--ralenti=4]'); process.exit(2); }
const BASE = libres[0].replace(/\/?$/, '/'), FOIS = +opt('fois', 3), RALENTI = +opt('ralenti', 4), FENETRE = 3000, IMAGE = 1000 / 60;
const pause = ms => new Promise(r => setTimeout(r, ms));
const mediane = t => { const a = t.filter(x => x !== null && x !== undefined && !isNaN(x)).sort((x, y) => x - y); return a.length ? (a.length % 2 ? a[(a.length - 1) / 2] : (a[a.length / 2 - 1] + a[a.length / 2]) / 2) : null; };
const arrondi = (x, n) => x === null ? null : +x.toFixed(n === undefined ? 1 : n);

// la sonde posée dans la page : l'heure de chaque image, les tâches longues, et le délai toucher → image
function sonde() {
  var m = window.__mesure = { images: [], longues: [], delai: null };
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { m.longues.push([e.startTime, e.duration]); }); }).observe({ entryTypes: ['longtask'] }); } catch (e) { /* pas de mesure des tâches longues */ }
  (function image(t) { m.images.push(t); if (m.images.length > 30000) m.images.splice(0, 10000); requestAnimationFrame(image); })(performance.now());
  addEventListener('touchstart', function (e) {
    var t0 = e.timeStamp; m.delai = null;
    var mo = new MutationObserver(function () {
      mo.disconnect();
      requestAnimationFrame(function () { var c = new MessageChannel(); c.port1.onmessage = function () { if (m.delai === null) m.delai = performance.now() - t0; }; c.port2.postMessage(0); });
    });
    mo.observe(document.documentElement, { subtree: true, childList: true, attributes: true, characterData: true });
  }, { capture: true, passive: true });
}
// réunit des intervalles [début, fin] qui se chevauchent, puis les range par image de 16,7 ms
function parImage(intervalles, t0, t1) {
  const n = Math.max(1, Math.round((t1 - t0) / IMAGE)), cases = new Array(n).fill(0);
  intervalles.sort((a, b) => a[0] - b[0]);
  let fin = -Infinity;
  for (const [a0, b0] of intervalles) {
    const a = Math.max(a0, fin, t0), b = Math.min(b0, t1); if (b > fin) fin = Math.max(fin, b0);
    if (b <= a) continue;
    for (let i = Math.floor((a - t0) / IMAGE); i < n && t0 + i * IMAGE < b; i++) cases[i] += Math.max(0, Math.min(b, t0 + (i + 1) * IMAGE) - Math.max(a, t0 + i * IMAGE));
  }
  const tri = cases.slice().sort((x, y) => x - y);
  return { moy: cases.reduce((s, x) => s + x, 0) / n, p95: tri[Math.min(n - 1, Math.floor(n * 0.95))] };
}
const SCRIPT = { FunctionCall: 1, EvaluateScript: 1, TimerFire: 1, FireAnimationFrame: 1, EventDispatch: 1, RunMicrotasks: 1, 'v8.callFunction': 1, FireIdleCallback: 1 };

async function tour(navigateur) {
  const ctx = await navigateur.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true, deviceScaleFactor: 1, locale: 'fr-FR' });
  await ctx.route(u => !u.href.startsWith(BASE), r => r.abort());
  await ctx.addInitScript(sonde);
  const page = await ctx.newPage(), cdp = await ctx.newCDPSession(page);
  const E = (f, a) => page.evaluate(f, a);
  await page.goto(BASE + 'jeu-solfege/index.html?essai', { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.__essai && document.querySelector('#heros svg'));
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });
  const milieu = async sel => { const b = await E(sel => { const r = document.querySelector(sel).getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, sel); return b; };
  async function toucher(sel) {
    const p = await milieu(sel);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: p.x, y: p.y }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  }
  async function delai(sel) {             // touche, puis attend la première image qui suit la réaction
    await E(() => { window.__mesure.delai = null; });
    await toucher(sel);
    try { await page.waitForFunction(() => window.__mesure.delai !== null, null, { timeout: 8000, polling: 30 }); } catch (e) { return null; }
    return E(() => window.__mesure.delai);
  }
  // une fenêtre de mesure ; pendant() agit (touchers) sans rien évaluer d'autre dans la page
  async function fenetre(nom, pendant) {
    await navigateur.startTracing(page, { categories: ['devtools.timeline', 'disabled-by-default-devtools.timeline', 'toplevel'] });
    const a = await E(nom => { console.timeStamp('debut-' + nom); return performance.now(); }, nom);
    const t = Date.now();
    if (pendant) await pendant();
    await pause(Math.max(0, FENETRE - (Date.now() - t)));
    const r = await E(([nom, a]) => { const b = performance.now(); console.timeStamp('fin-' + nom); const m = window.__mesure; return { b, images: m.images.filter(t => t >= a && t <= b), longues: m.longues.filter(l => l[0] + l[1] >= a && l[0] <= b) }; }, [nom, a]);
    const trace = JSON.parse((await navigateur.stopTracing()).toString()), ev = trace.traceEvents || trace;
    const duree = r.b - a, im = r.images;
    let perdues = 0; for (let i = 1; i < im.length; i++) perdues += Math.max(0, Math.round((im[i] - im[i - 1]) / IMAGE) - 1);
    const res = { ips: arrondi((im.length - 1) / duree * 1000), perdues: arrondi(100 * perdues / Math.max(1, perdues + im.length - 1)),
      longues: r.longues.length, longuesMs: arrondi(r.longues.reduce((s, l) => s + l[1], 0), 0), pire: arrondi(r.longues.reduce((s, l) => Math.max(s, l[1]), 0), 0) };
    // dans la trace : le fil de la page est celui qui porte nos repères
    const d = ev.find(e => e.name === 'TimeStamp' && e.args && e.args.data && e.args.data.message === 'debut-' + nom), f = ev.find(e => e.name === 'TimeStamp' && e.args && e.args.data && e.args.data.message === 'fin-' + nom);
    if (d && f) {
      const fil = ev.filter(e => e.pid === d.pid && e.tid === d.tid && e.ph === 'X' && e.ts + (e.dur || 0) > d.ts && e.ts < f.ts), t0 = d.ts / 1000, t1 = f.ts / 1000;
      const s = parImage(fil.filter(e => SCRIPT[e.name]).map(e => [e.ts / 1000, (e.ts + e.dur) / 1000]), t0, t1);
      const taches = fil.filter(e => e.name === 'RunTask' || e.name === 'ThreadControllerImpl::RunTask');
      const p = parImage((taches.length ? taches : fil).map(e => [e.ts / 1000, (e.ts + e.dur) / 1000]), t0, t1);   // à défaut de tâches nommées : tout ce que fait le fil
      if (process.env.MESURE_DETAIL) { const par = {}; fil.forEach(e => { par[e.name] = (par[e.name] || 0) + e.dur / 1000; }); console.log(nom, Object.entries(par).sort((x, y) => y[1] - x[1]).slice(0, 14).map(x => x[0] + ' ' + x[1].toFixed(0)).join(', ')); }
      // temps de processeur réellement consommé par le fil de la page (tdur), par seconde : ne dépend pas de la charge de la machine
      const cpu = l => { let fin = 0, tot = 0; l.slice().sort((x, y) => x.ts - y.ts).forEach(e => { if (e.ts >= fin) { tot += (e.tdur || 0) / 1000; fin = e.ts + (e.dur || 0); } }); return arrondi(tot / ((t1 - t0) / 1000), 0); };
      res.cpuFil = cpu(taches.length ? taches : fil); res.cpuScript = cpu(fil.filter(e => SCRIPT[e.name])); res.cpuImage = res.ips ? arrondi(res.cpuFil / res.ips, 1) : null;   // processeur par image affichée
      res.scriptMoy = arrondi(s.moy, 2); res.scriptP95 = arrondi(s.p95, 2); res.filMoy = arrondi(p.moy, 2); res.filP95 = arrondi(p.p95, 2);
    }
    return res;
  }
  const R = {};
  // 1. l'accueil, sans y toucher ; puis le toucher d'un âge (cinq fois)
  await pause(1200);
  R.accueil = await fenetre('accueil');
  const d1 = [];
  for (let i = 0; i < 5; i++) {
    d1.push(await delai('.age[data-age="4"]')); await page.waitForFunction(() => window.__essai.ecran === 'carte');
    if (i < 4) { await pause(250); await toucher('#maison'); await page.waitForFunction(() => window.__essai.ecran === 'accueil'); await pause(250); }
  }
  R.accueil.toucher = arrondi(mediane(d1), 0);
  // 2. en jeu : 4 ans, étape 1 ; l'oiseau caché rechante deux fois pendant la fenêtre
  await pause(300); await toucher('.etape[data-i="0"]');
  await page.waitForFunction(() => window.__essai.ecran === 'jeu' && !!window.__essai.aide); await pause(500);
  await toucher('#aideOk');
  const libre = () => page.waitForFunction(() => { const e = window.__essai; return e.q && !e.verrou && !e.aide; }, null, { polling: 50 });
  await libre(); await pause(300);
  R.jeu = await fenetre('jeu', async () => { await pause(300); await toucher('#ecouter'); await pause(1400); await toucher('#ecouter'); });
  const d2 = [], but = await E(() => window.Solfege.ETAPES[4][0].but);
  for (let k = 0; k < but - 1; k++) {
    await libre(); await pause(150);
    const v = await E(() => { window.__essai.q.__vue = 1; return window.__essai.q.sol.carte; });
    d2.push(await delai('#reponses .carte[data-v="' + v + '"]'));
    await page.waitForFunction(() => window.__essai.q && !window.__essai.q.__vue, null, { polling: 50 });
  }
  R.jeu.toucher = arrondi(mediane(d2), 0);
  // 3. la fête : la dernière bonne réponse, l'oiseau qui se pose, les confettis, le carton
  await libre(); await pause(150);
  const v = await E(() => window.__essai.q.sol.carte);
  if ((await E(() => window.__essai.acquis)) !== but - 1) throw new Error('parcours inattendu : ' + (await E(() => window.__essai.acquis)) + ' réussites avant la dernière');
  R.fete = await fenetre('fete', async () => { await pause(200); await toucher('#reponses .carte[data-v="' + v + '"]'); });
  if (await E(() => document.querySelector('#bravo').hidden)) throw new Error('le carton « étape réussie » n’est pas apparu');
  R.fete.toucher = arrondi(await delai('#suivante'), 0);
  await ctx.close();
  return R;
}

(async () => {
  const navigateur = await chromium.launch(), tours = [];
  try {
    for (let i = 0; i < FOIS; i++) { const r = await tour(navigateur); tours.push(r); console.log('tour ' + (i + 1) + ' ' + JSON.stringify(r)); }
  } catch (e) { console.error(e); await navigateur.close(); process.exit(1); }
  await navigateur.close();
  const res = { base: BASE, ralenti: RALENTI, ecran: '1180x820', fois: FOIS };
  ['accueil', 'jeu', 'fete'].forEach(m => { res[m] = {}; Object.keys(tours[0][m]).forEach(k => { res[m][k] = arrondi(mediane(tours.map(t => t[m][k])), 2); }); });
  res.tours = tours;
  console.log('RESULTAT ' + JSON.stringify(res));
})();
