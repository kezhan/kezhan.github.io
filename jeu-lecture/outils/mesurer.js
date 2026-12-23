#!/usr/bin/env node
// La fabrique des syllabes : mesure de fluidité, processeur ralenti 4 fois, à 1180x820.
//   node jeu-lecture/outils/mesurer.js <urlBase> [--repetitions=3] [--ralenti=4]
// Même parcours pour toutes les versions du jeu : l'accueil au repos, une pièce en jeu (attente, une erreur, la bonne réponse et ses
// étincelles), puis la fête de fin de machine (confettis). Pour chaque moment, à partir de la trace du navigateur :
//   scriptMoy / scriptP95       temps de JavaScript par image (ms)
//   principalMoy / principalP95 tout le travail du fil principal par image : script + styles + mise en page + peinture (ms)
//   longues, longuesMs, longueMax   tâches de plus de 50 ms : nombre, durée cumulée, la pire
//   fps, perdues                images réellement produites (requestAnimationFrame), images sautées
// et « toucher » : délai entre le doigt posé (touchstart) et la première image qui montre la réaction (ms).
// Dernière ligne : RESULTAT {json} (médiane des répétitions).
'use strict';
const { chromium } = require('playwright');
const args = process.argv.slice(2), libres = args.filter(a => !/^--/.test(a));
function opt(nom, d) { const a = args.find(x => x.indexOf('--' + nom + '=') === 0); return a ? a.slice(nom.length + 3) : d; }
if (!libres.length) { console.log('usage : node mesurer.js <urlBase> [--repetitions=3] [--ralenti=4]'); process.exit(2); }
const URL_JEU = libres[0].replace(/\/?$/, '/') + 'jeu-lecture/', REPETITIONS = +opt('repetitions', 3), RALENTI = +opt('ralenti', 4);
const IMAGE = 1000 / 60, CATEGORIES = ['devtools.timeline', 'disabled-by-default-devtools.timeline', 'blink.user_timing'];

function mediane(l) { const a = l.filter(x => typeof x === 'number' && isFinite(x)).sort((x, y) => x - y); return a.length ? (a.length % 2 ? a[(a.length - 1) / 2] : (a[a.length / 2 - 1] + a[a.length / 2]) / 2) : null; }
function arrondi(x) { return x === null ? null : Math.round(x * 100) / 100; }
function centile(l, p) { if (!l.length) return 0; const a = l.slice().sort((x, y) => x - y); return a[Math.min(a.length - 1, Math.floor(a.length * p))]; }

// dépouille une trace entre deux marques posées par la page
function depouiller(trace, nom) {
  const ev = trace.traceEvents || trace;
  const debut = ev.find(e => e.name === 'mesure-debut-' + nom && e.cat && e.cat.indexOf('blink.user_timing') >= 0), fin = ev.find(e => e.name === 'mesure-fin-' + nom && e.cat && e.cat.indexOf('blink.user_timing') >= 0);
  if (!debut || !fin) return null;
  const pid = debut.pid, tid = debut.tid, t0 = debut.ts, t1 = fin.ts;
  const duFil = ev.filter(e => e.pid === pid && e.tid === tid && e.ph === 'X' && e.ts + (e.dur || 0) > t0 && e.ts < t1);
  const taches = duFil.filter(e => e.name === 'RunTask' || e.name === 'ThreadControllerImpl::RunTask');
  const noms = { FunctionCall: 1, EvaluateScript: 1, FireAnimationFrame: 1, TimerFire: 1, EventDispatch: 1, 'v8.callFunction': 1, RunMicrotasks: 1 };
  const scripts = []; let bout = 0;
  duFil.filter(e => noms[e.name]).sort((a, b) => a.ts - b.ts).forEach(e => { if (e.ts >= bout) { scripts.push(e); bout = e.ts + (e.dur || 0); } });   // sans compter deux fois les appels emboîtés
  const n = Math.max(1, Math.round((t1 - t0) / 1000 / IMAGE));
  function parImage(liste) {
    const cases = new Array(n).fill(0);
    liste.forEach(e => {
      let a = Math.max(e.ts, t0); const b = Math.min(e.ts + (e.dur || 0), t1), pas = IMAGE * 1000;
      for (let k = Math.min(n - 1, Math.max(0, Math.floor((a - t0) / pas))); k < n && a < b; k++) { const f = k === n - 1 ? b : Math.min(b, t0 + (k + 1) * pas); if (f > a) { cases[k] += (f - a) / 1000; a = f; } }
    });
    return cases;
  }
  const s = parImage(scripts), p = parImage(taches), longues = taches.filter(e => (e.dur || 0) > 50000);
  const moy = l => l.reduce((x, y) => x + y, 0) / l.length;
  return { scriptMoy: moy(s), scriptP95: centile(s, 0.95), principalMoy: moy(p), principalP95: centile(p, 0.95), longues: longues.length, longuesMs: longues.reduce((x, e) => x + e.dur / 1000, 0), longueMax: longues.reduce((x, e) => Math.max(x, e.dur / 1000), 0) };
}

async function unePasse(nav) {
  const ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true, locale: 'fr-FR' });
  await ctx.route(u => !/^(127\.0\.0\.1|localhost)$/.test(new URL(u).hostname), r => /css/.test(r.request().url()) ? r.fulfill({ contentType: 'text/css', body: '' }) : r.abort());
  // dans la page : compteur d'images, et chronomètre toucher → première image après la réaction
  await ctx.addInitScript(() => {
    const M = window.__mesure = { images: null, touchers: [] };
    M.debut = nom => { M.images = []; performance.mark('mesure-debut-' + nom); const tour = t => { if (!M.images) return; M.images.push(t); requestAnimationFrame(tour); }; requestAnimationFrame(tour); };
    M.fin = nom => {
      performance.mark('mesure-fin-' + nom); const im = M.images || []; M.images = null;
      let perdues = 0; for (let i = 1; i < im.length; i++) perdues += Math.max(0, Math.round((im[i] - im[i - 1]) / (1000 / 60)) - 1);
      const duree = im.length > 1 ? im[im.length - 1] - im[0] : 0;
      return { fps: duree ? (im.length - 1) * 1000 / duree : 0, perdues: perdues, images: im.length };
    };
    let t0 = 0, attend = false;
    document.addEventListener('touchstart', e => { t0 = e.timeStamp; attend = true; }, { capture: true, passive: true });
    const guetter = () => new MutationObserver(() => {
      if (!attend) return; attend = false; const depart = t0;
      requestAnimationFrame(() => requestAnimationFrame(t => M.touchers.push(t - depart)));   // l'image d'après est celle qui montre le changement
    }).observe(document.documentElement, { subtree: true, childList: true, attributes: true, characterData: true });
    if (document.documentElement) guetter(); else document.addEventListener('DOMContentLoaded', guetter);
  });
  const page = await ctx.newPage(), cdp = await ctx.newCDPSession(page);
  await page.goto(URL_JEU, { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => !!window.Fabrique, null, { timeout: 20000 });
  await page.waitForTimeout(800);
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });
  const res = { toucher: {} };
  const q = (f, a) => page.evaluate(f, a);
  const journal = t => { if (process.env.MESURER_BAVARD) console.log('  … ' + t); };
  async function tracer(nom, action) {
    journal(nom);
    await nav.startTracing(page, { categories: CATEGORIES });
    journal('trace lancée'); await q(n => window.__mesure.debut(n), nom);
    journal('début'); await action();
    journal('action faite'); const im = await q(n => window.__mesure.fin(n), nom);
    journal('fin'); const trace = JSON.parse((await nav.stopTracing()).toString());
    journal('trace lue');
    res[nom] = Object.assign(depouiller(trace, nom) || {}, { fps: im.fps, perdues: im.perdues });
  }
  async function taper(sel, cle) {
    const b = await q(s => { const el = document.querySelector(s); if (!el) return null; if (el.closest('#machines')) el.scrollIntoView({ block: 'nearest' }); const r = el.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, sel);
    if (!b) throw new Error('cible introuvable : ' + sel);
    const avant = await q(() => window.__mesure.touchers.length);
    await page.touchscreen.tap(b.x, b.y);
    if (cle) {
      await page.waitForFunction(n => window.__mesure.touchers.length > n, avant, { timeout: 5000 }).catch(() => {});
      const l = await q(() => window.__mesure.touchers); if (l.length > avant) (res.toucher[cle] = res.toucher[cle] || []).push(l[l.length - 1]);
    }
  }
  const etat = () => q(() => { const F = window.Fabrique.etat, e = F.exo; return { gele: !!F.gele, fin: !document.querySelector('#fin').hidden, score: F.score, but: F.but, tour: F.tour || 0, ok: e && e.options ? e.options.findIndex(o => o.ok) : -1, nopt: e && e.options ? e.options.length : 0 }; });
  const pret = t => page.waitForFunction(t => { const F = window.Fabrique.etat; return !document.querySelector('#fin').hidden || (!!F.exo && !F.gele && (F.tour || 0) > t); }, t, { timeout: 60000, polling: 50 });

  // 1. l'accueil au repos
  await tracer('accueil', () => page.waitForTimeout(4000));
  // 2. vers la machine 1 des 4 ans
  await taper('.age[data-age="4"]', 'ecran'); await page.waitForTimeout(900);
  await taper('.machine[data-etape="0"]', 'ecran'); await page.waitForTimeout(900);
  await taper('#partir', 'ecran'); await pret(0); await page.waitForTimeout(900);
  // 3. en jeu : deux secondes d'attente, une erreur, puis la bonne réponse et ses étincelles
  let s = await etat();
  await tracer('jeu', async () => {
    await page.waitForTimeout(2000);
    await taper('[data-opt="' + (s.ok + 1) % s.nopt + '"]', 'reponse');
    await page.waitForFunction(() => !window.Fabrique.etat.gele, null, { timeout: 20000, polling: 50 }); await page.waitForTimeout(300);
    await taper('[data-opt="' + s.ok + '"]', 'reponse');
    await page.waitForTimeout(1500);
  });
  // 4. les pièces suivantes, sans faute, jusqu'à l'avant-dernière
  for (let g = 0; g < 30; g++) {
    await pret(s.tour); s = await etat(); if (s.fin) break;
    await page.waitForTimeout(700);
    if (s.score >= s.but - 1) break;
    await taper('[data-opt="' + s.ok + '"]', 'reponse');
  }
  // 5. la fête : de la dernière bonne réponse au carton de fin, puis trois secondes de confettis
  if (!s.fin) {
    await nav.startTracing(page, { categories: CATEGORIES });
    await q(() => { const f = document.querySelector('#fin'); new MutationObserver((m, o) => { if (!f.hidden) { o.disconnect(); window.__mesure.debut('fete'); } }).observe(f, { attributes: true }); });
    await taper('[data-opt="' + s.ok + '"]', 'reponse');
    await page.waitForFunction(() => !document.querySelector('#fin').hidden, null, { timeout: 60000, polling: 30 });
    await page.waitForTimeout(3000);
    const im = await q(() => window.__mesure.fin('fete'));
    const trace = JSON.parse((await nav.stopTracing()).toString());
    res.fete = Object.assign(depouiller(trace, 'fete') || {}, { fps: im.fps, perdues: im.perdues });
    await page.waitForTimeout(400);
    await taper('#versPlan', 'ecran'); await page.waitForTimeout(600);
  }
  await ctx.close();
  return res;
}

(async () => {
  const nav = await chromium.launch();
  const passes = [];
  for (let i = 0; i < REPETITIONS; i++) {
    try { const r = await unePasse(nav); passes.push(r); console.log('passe ' + (i + 1) + ' ' + JSON.stringify(r, (k, v) => typeof v === 'number' ? arrondi(v) : v)); }
    catch (e) { console.log('passe ' + (i + 1) + ' ratée : ' + (e && e.message || e).toString().split('\n')[0]); }
  }
  await nav.close();
  if (!passes.length) { console.log('RESULTAT ' + JSON.stringify({ erreur: 'aucune passe réussie' })); process.exit(1); }
  const out = { url: URL_JEU, ralenti: RALENTI, taille: '1180x820', passes: passes.length };
  ['accueil', 'jeu', 'fete'].forEach(m => {
    out[m] = {};
    ['scriptMoy', 'scriptP95', 'principalMoy', 'principalP95', 'longues', 'longuesMs', 'longueMax', 'fps', 'perdues'].forEach(c => { out[m][c] = arrondi(mediane(passes.map(p => p[m] && p[m][c]))); });
  });
  out.toucher = {};
  ['ecran', 'reponse'].forEach(c => { const tous = [].concat.apply([], passes.map(p => p.toucher[c] || [])); out.toucher[c + 'Mediane'] = arrondi(mediane(tous)); out.toucher[c + 'Max'] = arrondi(tous.length ? Math.max.apply(null, tous) : null); out.toucher[c + 'N'] = tous.length; });
  console.log('RESULTAT ' + JSON.stringify(out));
})().catch(e => { console.log('RESULTAT ' + JSON.stringify({ erreur: String(e && e.message || e) })); process.exit(1); });
