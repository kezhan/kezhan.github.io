// Mesure la fluidité du « Jardin des énigmes » sur une tablette lente : processeur ralenti 4 fois, écran 1180x820.
//
//   node jeu-logique/outils/mesurer.js <url de base> [--passes=3] [--ralenti=4]
//     <url de base>   l'adresse qui sert la racine du site (ex. http://127.0.0.1:8204/) ou directement le dossier du jeu
//
// Le même parcours est rejoué à chaque passe, et marche aussi bien sur la version d'origine que sur la version corrigée :
//   accueil     l'écran d'accueil au repos, puis des touchers sur le bouton du son
//   jeu         une grille de 4 ans : on choisit des pièces (toucher → la pièce se soulève)
//   labyrinthe  le labyrinthe de 4 ans : le lapin avance case par case
//   fete        la dernière pièce du dernier parterre : pétales, puis carton « Bravo »
//   final       la fête finale (« Tout le jardin a fleuri »)
// Pour chaque écran : temps de script par image (ms, moyenne et p95), travail total du fil principal par image (script +
// style + mise en page + peinture), longues tâches (> 50 ms : nombre, durée totale, la plus longue), images par seconde et
// images perdues, délai entre le toucher et la réaction visible (médiane et maximum). La dernière ligne imprimée est
// « RESULTAT {json} » : la médiane des passes.
'use strict';
const { chromium } = require('playwright');
const args = process.argv.slice(2), libres = args.filter(a => !a.startsWith('--'));
function option(nom, defaut) { const a = args.find(x => x.startsWith('--' + nom + '=')); return a ? a.split('=')[1] : defaut; }
let BASE = libres[0] || 'http://127.0.0.1:8204/'; if (!/\/$/.test(BASE)) BASE += '/';
const JEU = /jeu-logique\/$/.test(BASE) ? BASE : BASE + 'jeu-logique/';
const PASSES = +option('passes', 3), RALENTI = +option('ralenti', 4), IMAGE = 1000 / 60;
const attendre = ms => new Promise(r => setTimeout(r, ms));
const arrondi = (x, n = 1) => Math.round(x * Math.pow(10, n)) / Math.pow(10, n);
function centile(t, q) { if (!t.length) return 0; const a = t.slice().sort((x, y) => x - y); return a[Math.min(a.length - 1, Math.floor(q * a.length))]; }
function mediane(t) { const a = t.filter(x => typeof x === 'number' && isFinite(x)).sort((x, y) => x - y); return a.length ? (a.length % 2 ? a[(a.length - 1) / 2] : (a[a.length / 2 - 1] + a[a.length / 2]) / 2) : null; }

// ---- la trace du navigateur : ce que fait le fil principal, image par image ----
const SCRIPT = { EvaluateScript: 1, FunctionCall: 1, EventDispatch: 1, TimerFire: 1, FireAnimationFrame: 1, RunMicrotasks: 1, 'v8.compile': 1, MinorGC: 1, MajorGC: 1, FireIdleCallback: 1, 'V8.GC_MC_BACKGROUND_MARKING': 0 };
function unir(l) { l.sort((a, b) => a[0] - b[0]); const r = []; l.forEach(x => { const d = r[r.length - 1]; if (d && x[0] <= d[1]) d[1] = Math.max(d[1], x[1]); else r.push([x[0], x[1]]); }); return r; }
function parImage(l, t0, t1) {
  const nb = Math.max(1, Math.round((t1 - t0) / IMAGE)), cases = new Array(nb).fill(0);
  l.forEach(x => { let a = Math.max(x[0], t0), b = Math.min(x[1], t1); while (a < b) { const k = Math.min(nb - 1, Math.floor((a - t0) / IMAGE)), fin = Math.min(b, t0 + (k + 1) * IMAGE); cases[k] += fin - a; a = fin > a ? fin : b; } });
  return cases;
}
function lireTrace(tampon, marque0, marque1) {
  const ev = JSON.parse(tampon.toString()).traceEvents, fils = {};
  ev.forEach(e => { if (e.ph === 'M' && e.name === 'thread_name' && e.args && e.args.name === 'CrRendererMain') fils[e.pid + ':' + e.tid] = 0; });
  // le fil principal de la page : celui où tombent nos deux marques
  let fil = null, t0 = null, t1 = null;
  ev.forEach(e => { if (e.name === marque0) { fil = e.pid + ':' + e.tid; t0 = e.ts / 1000; } if (e.name === marque1) t1 = e.ts / 1000; });
  if (fil === null || t1 === null) return null;
  const script = [], taches = [];
  ev.forEach(e => {
    if (e.ph !== 'X' || e.pid + ':' + e.tid !== fil || !e.dur) return; const a = e.ts / 1000, b = a + e.dur / 1000; if (b < t0 || a > t1) return;
    if (SCRIPT[e.name]) script.push([a, b]);
    if (e.name === 'RunTask' || e.name === 'ThreadControllerImpl::RunTask') taches.push([a, b]);
  });
  const s = parImage(unir(script), t0, t1), tout = unir(taches), p = parImage(tout, t0, t1), longues = tout.map(x => x[1] - x[0]).filter(d => d > 50);
  const moy = l => l.reduce((x, y) => x + y, 0) / l.length;
  return { scriptMoy: arrondi(moy(s), 2), scriptP95: arrondi(centile(s, 0.95), 2), principalMoy: arrondi(moy(p), 2), principalP95: arrondi(centile(p, 0.95), 2),
    longuesNb: longues.length, longuesTotal: arrondi(longues.reduce((x, y) => x + y, 0)), longueMax: arrondi(longues.reduce((x, y) => Math.max(x, y), 0)) };
}

// ---- dans la page : le compteur d'images et le chronomètre toucher → réaction ----
function outilsPage() {
  window.__m = {
    images: [], tourne: false,
    debut(nom) { this.images = []; this.tourne = true; performance.mark(nom); const pas = t => { if (!this.tourne) return; this.images.push(t); requestAnimationFrame(pas); }; requestAnimationFrame(pas); },
    fin(nom) { this.tourne = false; performance.mark(nom); return this.images; },
    // résout avec le délai entre le prochain toucher et l'image qui montre le premier changement de la page
    reaction() {
      return new Promise(res => {
        const h = e => {
          removeEventListener('pointerdown', h, true); const t0 = e.timeStamp;
          const mo = new MutationObserver(() => { mo.disconnect(); clearTimeout(garde); requestAnimationFrame(() => { const c = new MessageChannel(); c.port1.onmessage = () => res(performance.now() - t0); c.port2.postMessage(0); }); });
          mo.observe(document.body, { subtree: true, attributes: true, childList: true, characterData: true });
          const garde = setTimeout(() => { mo.disconnect(); res(-1); }, 3000);
        };
        addEventListener('pointerdown', h, true);
      });
    }
  };
}

async function ouvrir(navigateur, stockage) {
  const contexte = await navigateur.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true, deviceScaleFactor: 1, locale: 'fr-FR' });
  await contexte.route(u => !/^https?:\/\/(127\.0\.0\.1|localhost)/.test(u.href), r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));
  const page = await contexte.newPage();
  await page.addInitScript(outilsPage);
  if (stockage) await page.addInitScript(v => { try { localStorage.setItem('jardin-enigmes', v); } catch (e) { /* rien */ } }, stockage);
  await page.goto(JEU, { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.Jardin && document.body.dataset.ecran === 'accueil');
  const cdp = await contexte.newCDPSession(page);
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });
  page.cdp = cdp; await attendre(600); return page;   // le jeu ignore les touchers 380 ms après chaque changement d'écran
}
async function point(page, sel) { return page.evaluate(s => { const r = document.querySelector(s).getBoundingClientRect(); return { x: (r.left + r.right) / 2, y: (r.top + r.bottom) / 2 }; }, sel); }
async function toucher(page, sel) { await page.waitForSelector(sel, { state: 'visible', timeout: 15000 }); const c = await point(page, sel); await page.touchscreen.tap(c.x, c.y); }
async function toucherChrono(page, sel) {
  const c = await point(page, sel), attente = page.evaluate(() => window.__m.reaction());
  await attendre(30); await page.touchscreen.tap(c.x, c.y); return attente;
}
// une fenêtre de mesure : trace + compteur d'images pendant que « action » se déroule (elle renvoie les délais de réaction)
let numero = 0;
async function fenetre(navigateur, page, action) {
  const m0 = 'mesure-debut-' + (++numero), m1 = 'mesure-fin-' + numero;
  await navigateur.startTracing(page, { categories: ['devtools.timeline', 'disabled-by-default-devtools.timeline', 'blink.user_timing', 'v8', 'toplevel'] });
  await page.evaluate(n => window.__m.debut(n), m0);
  const reactions = (await action()) || [];
  const images = await page.evaluate(n => window.__m.fin(n), m1);
  const trace = lireTrace(await navigateur.stopTracing(), m0, m1) || {};
  const ecarts = []; for (let i = 1; i < images.length; i++) ecarts.push(images[i] - images[i - 1]);
  const duree = images.length > 1 ? images[images.length - 1] - images[0] : 0, bons = reactions.filter(x => x >= 0);
  return Object.assign(trace, { ips: arrondi(duree ? (images.length - 1) * 1000 / duree : 0), imagesPerdues: ecarts.reduce((s, d) => s + Math.max(0, Math.round(d / IMAGE) - 1), 0), imageP95: arrondi(centile(ecarts, 0.95)), imageMax: arrondi(centile(ecarts, 1)),
    reactionMed: arrondi(mediane(bons) || 0), reactionMax: arrondi(bons.reduce((x, y) => Math.max(x, y), 0)), reactionsRatees: reactions.length - bons.length });
}
const etatJeu = page => page.evaluate(() => { const m = window.Jardin.etat.mod; return { p: m.p, pos: m.etat ? m.etat().pos : null }; });
async function resoudreGrille(page, saufDerniere) {
  const e = await etatJeu(page), p = e.p, n = p.spec.n, coups = [];
  for (let v = 1; v <= n; v++) for (let r = 0; r < n; r++) for (let c = 0; c < n; c++) if (!p.grille[r][c] && p.sol[r][c] === v) coups.push([v, r, c]);
  const dernier = coups.pop();
  for (const [v, r, c] of coups) { await toucher(page, `.piece[data-v="${v}"]`); await attendre(120); await toucher(page, `.case[data-r="${r}"][data-c="${c}"]`); await attendre(160); }
  if (!saufDerniere) { await toucher(page, `.piece[data-v="${dernier[0]}"]`); await attendre(120); await toucher(page, `.case[data-r="${dernier[1]}"][data-c="${dernier[2]}"]`); }
  return dernier;
}

async function passe(navigateur) {
  const r = {};
  // --- accueil ---
  let page = await ouvrir(navigateur, '');
  await attendre(1200);
  r.accueil = await fenetre(navigateur, page, async () => { await attendre(1800); const t = []; for (let k = 0; k < 6; k++) { t.push(await toucherChrono(page, '#son')); await attendre(260); } return t; });
  await page.context().close();
  // --- en jeu : la première grille de 4 ans ---
  page = await ouvrir(navigateur, '');
  await toucher(page, '.age[data-age="4"]'); await attendre(900); await toucher(page, '.plant[data-i="0"]');
  await page.waitForFunction(() => document.body.dataset.ecran === 'jeu' && window.Jardin.etat.mod); await attendre(1500);
  r.jeu = await fenetre(navigateur, page, async () => { await attendre(1200); const t = [], vs = await page.evaluate(() => [...document.querySelectorAll('.piece')].map(e => e.dataset.v));   // les pièces encore proposées (le tirage change)
    for (let k = 0; k < 10; k++) { t.push(await toucherChrono(page, `.piece[data-v="${vs[k % Math.min(2, vs.length)]}"]`)); await attendre(240); } return t; });
  await page.context().close();
  // --- le labyrinthe de 4 ans ---
  page = await ouvrir(navigateur, JSON.stringify({ son: true, 4: { faits: [0, 1] }, 7: { faits: [] } }));
  await toucher(page, '.age[data-age="4"]'); await attendre(900); await toucher(page, '.plant[data-i="2"]');
  await page.waitForFunction(() => document.body.dataset.ecran === 'jeu' && window.Jardin.etat.niv === 2 && window.Jardin.etat.mod); await attendre(1500);
  r.labyrinthe = await fenetre(navigateur, page, async () => {
    const t = [], chemin = await page.evaluate(() => { const m = window.Jardin.etat.mod; return window.Logique.laby.resoudre(m.p, m.etat().pos, 0).chemin; });
    for (let k = 1; k < chemin.length - 1 && k <= 8; k++) { t.push(await toucherChrono(page, `.pas[data-i="${chemin[k]}"]`)); await attendre(260); }
    return t;
  });
  await page.context().close();
  // --- la fête : dernière pièce du dernier parterre de 4 ans, puis la fête finale ---
  page = await ouvrir(navigateur, JSON.stringify({ son: true, 4: { faits: [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10] }, 7: { faits: [] } }));
  await toucher(page, '.age[data-age="4"]'); await attendre(900); await toucher(page, '.plant[data-i="11"]');
  await page.waitForFunction(() => document.body.dataset.ecran === 'jeu' && window.Jardin.etat.niv === 11 && window.Jardin.etat.mod); await attendre(1200);
  const dernier = await resoudreGrille(page, true); await attendre(500);
  r.fete = await fenetre(navigateur, page, async () => {
    await toucher(page, `.piece[data-v="${dernier[0]}"]`); await attendre(150); await toucher(page, `.case[data-r="${dernier[1]}"][data-c="${dernier[2]}"]`);
    await page.waitForFunction(() => document.body.dataset.ecran === 'bravo', null, { timeout: 10000 });
    const t = []; await attendre(350); for (let k = 0; k < 4; k++) { t.push(await toucherChrono(page, '#son')); await attendre(330); }
    await attendre(600); return t;
  });
  await attendre(400);
  r.final = await fenetre(navigateur, page, async () => {
    await toucher(page, '#suivant'); await page.waitForFunction(() => document.body.dataset.ecran === 'final', null, { timeout: 10000 });
    const t = []; await attendre(700); for (let k = 0; k < 4; k++) { t.push(await toucherChrono(page, '#son')); await attendre(450); }
    await attendre(900); return t;
  });
  await page.context().close();
  return r;
}

(async () => {
  const navigateur = await chromium.launch();
  try {
    const passes = [];
    for (let k = 0; k < PASSES; k++) { const p = await passe(navigateur); passes.push(p); console.log('passe ' + (k + 1) + ' ' + JSON.stringify(p)); }
    const resultat = { url: JEU, ralenti: RALENTI, ecran: '1180x820', passes: PASSES };
    Object.keys(passes[0]).forEach(ecran => { resultat[ecran] = {}; Object.keys(passes[0][ecran]).forEach(k => { resultat[ecran][k] = mediane(passes.map(p => p[ecran][k])); }); });
    console.log('RESULTAT ' + JSON.stringify(resultat));
  } catch (e) { console.log('ECHEC ' + e.stack); process.exitCode = 1; }
  await navigateur.close();
})();
