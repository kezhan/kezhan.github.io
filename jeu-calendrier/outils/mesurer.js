// La ronde du temps : mesure de fluidité, processeur ralenti 4 fois, à 1180 × 820.
//   node jeu-calendrier/outils/mesurer.js [URL de base] [--ralenti=4] [--secondes=3]
// Même parcours quelle que soit la version (il marche aussi sur la copie d'avant les corrections) :
//   accueil (au repos) → 4 ans, étape 5 « La chanson des jours » (au repos, puis les bonnes réponses) → l'écran bravo et ses confettis
//   → 7 ans, étape 9 (la roue de l'année, au repos).
// Pour chaque moment : temps de script par image (moyenne et p95, en ms, d'après la trace du fil principal), tâches longues (> 50 ms),
// images par seconde et images perdues (requestAnimationFrame), et le délai toucher → réaction visible (première image après le changement).
// Dernière ligne : RESULTAT {json}
'use strict';
const { chromium } = require('playwright');
const args = process.argv.slice(2), libres = args.filter(a => !a.startsWith('--'));
const opt = (n, d) => { const a = args.find(x => x.startsWith('--' + n + '=')); return a ? a.split('=')[1] : d; };
let BASE = (libres[0] || 'http://localhost:8203').replace(/\/+$/, '');
if (!/jeu-calendrier$/.test(BASE)) BASE += '/jeu-calendrier';
const RALENTI = +opt('ralenti', 4), SECONDES = +opt('secondes', 3);
const arr = x => Math.round(x * 100) / 100;
const mediane = t => { if (!t.length) return null; const s = t.slice().sort((a, b) => a - b); return s[Math.floor(s.length / 2)]; };
const centile = (t, p) => { if (!t.length) return 0; const s = t.slice().sort((a, b) => a - b); return s[Math.min(s.length - 1, Math.floor(s.length * p))]; };

const SCRIPT = { EvaluateScript: 1, FunctionCall: 1, TimerFire: 1, FireAnimationFrame: 1, EventDispatch: 1, RunMicrotasks: 1, 'v8.callFunction': 1, MinorGC: 1, MajorGC: 1, 'V8.GC_MC_BACKGROUND_MARKING': 0 };
const RENDU = { Layout: 1, UpdateLayoutTree: 1, Paint: 1, PrePaint: 1, Layerize: 1, Commit: 1, HitTest: 1, RecalculateStyles: 1, ParseHTML: 1, UpdateLayer: 1, CompositeLayers: 1 };
function union(inter) {   // durée totale par tranche de 16,67 ms d'une liste d'intervalles [début, fin] en µs
  inter.sort((a, b) => a[0] - b[0]); const r = []; let c = null;
  inter.forEach(i => { if (c && i[0] <= c[1]) c[1] = Math.max(c[1], i[1]); else { c = [i[0], i[1]]; r.push(c); } });
  return r;
}
function lireTrace(tampon, t0, t1) {
  let ev; try { ev = JSON.parse(tampon.toString()).traceEvents || []; } catch (e) { return { erreur: 'trace illisible' }; }
  // le fil principal de la page : le CrRendererMain qui a le plus d'évènements
  const noms = {}, compte = {};
  ev.forEach(e => { if (e.ph === 'M' && e.name === 'thread_name' && e.args && e.args.name === 'CrRendererMain') noms[e.pid + ':' + e.tid] = 1; });
  ev.forEach(e => { const k = e.pid + ':' + e.tid; if (noms[k] && e.ph === 'X') compte[k] = (compte[k] || 0) + 1; });
  const fil = Object.keys(compte).sort((a, b) => compte[b] - compte[a])[0]; if (!fil) return { erreur: 'fil principal introuvable' };
  const X = ev.filter(e => e.ph === 'X' && (e.pid + ':' + e.tid) === fil && e.dur !== undefined);
  if (!X.length) return { erreur: 'trace vide' };
  const debut = Math.min.apply(null, X.map(e => e.ts)), fin = Math.max.apply(null, X.map(e => e.ts + e.dur));
  const parImage = (inter) => { const pas = 16667, n = Math.max(1, Math.ceil((fin - debut) / pas)), b = new Array(n).fill(0); union(inter).forEach(i => { for (let k = Math.floor((i[0] - debut) / pas); k <= Math.floor((i[1] - debut) / pas) && k < n; k++) { const a = debut + k * pas; b[k] += Math.max(0, Math.min(i[1], a + pas) - Math.max(i[0], a)) / 1000; } }); return b; };
  const s = parImage(X.filter(e => SCRIPT[e.name]).map(e => [e.ts, e.ts + e.dur]));
  const r = parImage(X.filter(e => RENDU[e.name]).map(e => [e.ts, e.ts + e.dur]));
  const taches = X.filter(e => (e.name === 'RunTask' || e.name === 'ThreadControllerImpl::RunTask') && e.dur > 50000);
  const longues = union(taches.map(e => [e.ts, e.ts + e.dur]));
  const moy = t => t.reduce((a, b) => a + b, 0) / t.length;
  return { scriptMoy: arr(moy(s)), scriptP95: arr(centile(s, 0.95)), scriptMax: arr(Math.max.apply(null, s)), renduMoy: arr(moy(r)), renduP95: arr(centile(r, 0.95)),
    longues: longues.length, longuesMs: Math.round(longues.reduce((a, i) => a + (i[1] - i[0]) / 1000, 0)), longueMax: Math.round(Math.max.apply(null, [0].concat(longues.map(i => (i[1] - i[0]) / 1000)))) };
}

(async () => {
  const nav = await chromium.launch();
  const ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true, deviceScaleFactor: 1, locale: 'fr-FR', timezoneId: 'Europe/Paris' });
  const page = await ctx.newPage(), erreurs = [];
  await page.route('**/*', r => /^https?:\/\/(localhost|127\.0\.0\.1)/.test(r.request().url()) ? r.continue() : r.abort());
  page.on('pageerror', e => erreurs.push(e.message));
  // tout est déjà ouvert : la même sauvegarde pour les deux versions
  await page.addInitScript(() => {
    try { if (!sessionStorage.getItem('mesure')) { sessionStorage.setItem('mesure', '1'); localStorage.setItem('ronde-du-temps', JSON.stringify({ son: true, fait: { 4: new Array(10).fill(true), 7: new Array(12).fill(true) } })); } } catch (e) { /* rien */ }
    // le délai toucher → réaction : du touchstart à la première image qui suit le premier changement du document
    window.__delais = []; let t0 = 0, attend = false;
    addEventListener('touchstart', () => { t0 = performance.now(); attend = true; }, true);
    const voir = () => { if (!attend) return; attend = false; const d = t0; requestAnimationFrame(t => { window.__delais.push(Math.max(0, performance.now() - d)); }); };
    document.addEventListener('DOMContentLoaded', () => new MutationObserver(voir).observe(document.documentElement, { subtree: true, childList: true, attributes: true, characterData: true }));
    // les images : requestAnimationFrame en continu pendant une mesure
    window.__images = { t: [], marche: false };
    window.__compter = oui => { const I = window.__images; I.marche = oui; if (oui) { I.t = []; const f = t => { if (!I.marche) return; I.t.push(t); requestAnimationFrame(f); }; requestAnimationFrame(f); } return I.t; };
  });
  const cdp = await ctx.newCDPSession(page);
  await page.goto(BASE + '/', { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.RondeDuTemps && document.querySelector('#grandeRoue svg'));
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });

  const R = {};
  async function mesurer(nom, ms, pendant) {
    await nav.startTracing(page, { categories: ['devtools.timeline', 'disabled-by-default-devtools.timeline', 'toplevel'] });
    await page.evaluate(() => { window.__compter(true); });
    const t = Date.now(); if (pendant) await pendant(); const reste = ms - (Date.now() - t); if (reste > 0) await page.waitForTimeout(reste);
    const images = await page.evaluate(() => window.__compter(false));
    const trace = lireTrace(await nav.stopTracing());
    const ecarts = images.slice(1).map((x, i) => x - images[i]), duree = images.length > 1 ? images[images.length - 1] - images[0] : 0;
    const perdues = ecarts.reduce((a, e) => a + Math.max(0, Math.round(e / 16.667) - 1), 0);
    R[nom] = Object.assign({ fps: duree ? arr((images.length - 1) * 1000 / duree) : 0, images: images.length, perdues: perdues, pctPerdues: ecarts.length ? arr(100 * perdues / (ecarts.length + perdues)) : 0, ecartP95: arr(centile(ecarts, 0.95)), ecartMax: arr(Math.max.apply(null, [0].concat(ecarts))) }, trace);
    console.log(nom.padEnd(10) + JSON.stringify(R[nom]));
  }
  const toucher = async sel => { const b = await page.locator(sel).first().boundingBox(); if (!b) throw new Error('introuvable : ' + sel); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
  const delais = {}; const releve = async nom => { await page.waitForTimeout(350); const d = await page.evaluate(() => window.__delais.splice(0)); if (d.length) (delais[nom] = delais[nom] || []).push(d[d.length - 1]); };
  const pret = () => page.waitForFunction(() => { const e = window.RondeDuTemps.etat; return e.ecran !== 'jeu' || (!e.occupe && !document.querySelector('#plateau').classList.contains('attente') && performance.now() >= e.arme); }, null, { timeout: 30000 });
  const ecran = e => page.waitForFunction(x => window.RondeDuTemps.etat.ecran === x, e, { timeout: 30000 });

  /* 1. l'accueil */
  await page.waitForTimeout(2500);
  await mesurer('accueil', SECONDES * 1000);
  for (let k = 0; k < 4; k++) { await toucher('#son'); await releve('bouton'); }
  /* 2. en jeu, 4 ans, la chanson des jours */
  await toucher('.age[data-age="4"]'); await releve('ecran'); await ecran('carte');
  await toucher('.etape[data-i="4"]'); await releve('ecran'); await ecran('jeu');
  await pret(); await page.waitForTimeout(800);
  await mesurer('jeu', SECONDES * 1000);
  /* 3. les bonnes réponses (étoile, confettis, question suivante), puis l'écran bravo */
  const bonne = async () => { await pret(); const i = await page.evaluate(() => window.RondeDuTemps.etat.q.options.findIndex(o => o.ok)); await toucher('#reponses .option[data-i="' + i + '"]'); await releve('reponse'); };
  await mesurer('reponses', 0, async () => { for (let k = 0; k < 3; k++) await bonne(); await pret(); });
  await pret();
  await mesurer('fete', SECONDES * 1000, async () => { const i = await page.evaluate(() => window.RondeDuTemps.etat.q.options.findIndex(o => o.ok)); await toucher('#reponses .option[data-i="' + i + '"]'); await releve('reponse'); await ecran('bravo'); });
  await toucher('#suivant'); await releve('ecran'); await ecran('jeu');
  /* 4. 7 ans, la roue de l'année */
  await toucher('#maison'); await ecran('carte'); await toucher('#changer'); await ecran('accueil');
  await toucher('.age[data-age="7"]'); await ecran('carte'); await toucher('.etape[data-i="8"]'); await releve('ecran'); await ecran('jeu'); await pret(); await page.waitForTimeout(600);
  await mesurer('jeu7', SECONDES * 1000);

  const tous = [].concat.apply([], Object.keys(delais).map(k => delais[k]));
  R.toucher = { mediane: arr(mediane(tous)), max: arr(Math.max.apply(null, tous)), n: tous.length };
  Object.keys(delais).forEach(k => { R.toucher[k] = arr(mediane(delais[k])); });
  R.ralenti = RALENTI; R.erreurs = erreurs.length; R.url = BASE;
  await nav.close();
  console.log('RESULTAT ' + JSON.stringify(R));
})().catch(e => { console.error(e); console.log('RESULTAT ' + JSON.stringify({ erreur: String(e && e.message || e) })); process.exit(1); });
