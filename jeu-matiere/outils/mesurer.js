#!/usr/bin/env node
// Le labo des petits savants : mesure de fluidité, processeur ralenti 4 fois, à 1180x820, avec de vrais événements tactiles.
// Trois moments : l'accueil, en jeu (un objet tombe dans l'eau, 4 ans, première expérience) et la fête (carton de réussite + bulles).
// Pour chacun : temps de script par image (moyenne et p95, mesuré dans les rappels requestAnimationFrame, plus le total vu par CDP),
// longues tâches (> 50 ms), images perdues et images par seconde, et délai toucher → réaction visible.
//
//   node jeu-matiere/outils/mesurer.js http://127.0.0.1:8205/            (dernière ligne : RESULTAT {...})
//   options : --ralenti=4   --duree=3000
'use strict';
const { chromium } = require('playwright');
const args = process.argv.slice(2), opt = {};
const libres = args.filter(a => { const m = /^--([a-z-]+)(?:=(.*))?$/.exec(a); if (m) opt[m[1]] = m[2] === undefined ? true : m[2]; return !m; });
const BASE = (libres[0] || 'http://127.0.0.1:8205/').replace(/\/?$/, '/'), RALENTI = +(opt.ralenti || 4), DUREE = +(opt.duree || 3000);
const pause = ms => new Promise(r => setTimeout(r, ms));

function sonde() { // dans la page, avant tout le reste
  const M = window.__mesure = { on: false, images: [], script: [], longues: [], reactions: [], t0: 0 };
  const raf = window.requestAnimationFrame.bind(window); let cumul = 0;
  window.requestAnimationFrame = cb => raf(t => { const a = performance.now(); try { cb(t); } finally { cumul += performance.now() - a; } });
  let avant = 0; (function boucle(t) { if (M.on && avant) { M.images.push(t - avant); M.script.push(cumul); } cumul = 0; avant = t; raf(boucle); })(0);
  try { new PerformanceObserver(l => l.getEntries().forEach(e => { if (M.on) M.longues.push(e.duration); })).observe({ entryTypes: ['longtask'] }); } catch (e) { /* pas de mesure des longues tâches */ }
  // délai toucher → réaction : du pointerdown à l'image qui suit le premier changement (DOM, ou image suivante du canvas)
  let attente = null;
  const vu = () => { if (!attente) return; const t = attente; attente = null; raf(() => raf(() => M.reactions.push(performance.now() - t))); };
  addEventListener('pointerdown', e => { attente = e.timeStamp; if (e.target && e.target.tagName === 'CANVAS') vu(); }, true);
  addEventListener('DOMContentLoaded', () => new MutationObserver(vu).observe(document.body, { subtree: true, childList: true, attributes: true, characterData: true }));
  M.debut = () => { M.images = []; M.script = []; M.longues = []; M.on = true; M.t0 = performance.now(); };
  M.fin = () => { M.on = false; const d = performance.now() - M.t0, tri = a => a.slice().sort((x, y) => x - y), p = (a, q) => a.length ? tri(a)[Math.min(a.length - 1, Math.floor(a.length * q))] : 0, moy = a => a.length ? a.reduce((x, y) => x + y, 0) / a.length : 0, r = x => Math.round(x * 100) / 100;
    return { duree_ms: Math.round(d), images: M.images.length, ips: r(M.images.length / d * 1000), image_moy_ms: r(moy(M.images)), image_p95_ms: r(p(M.images, 0.95)), images_perdues: M.images.reduce((n, x) => n + Math.max(0, Math.round(x / 16.667) - 1), 0),
      script_moy_ms: r(moy(M.script)), script_p95_ms: r(p(M.script, 0.95)), longues_taches: M.longues.length, longues_taches_ms: Math.round(M.longues.reduce((x, y) => x + y, 0)), longue_max_ms: Math.round(Math.max(0, ...M.longues)) }; };
}

(async () => {
  const nav = await chromium.launch();
  const ctx = await nav.newContext({ viewport: { width: 1180, height: 820 }, hasTouch: true, deviceScaleFactor: 1, locale: 'fr-FR' });
  const page = await ctx.newPage(); await page.addInitScript(sonde);
  await page.route(u => !u.href.startsWith(BASE), r => r.abort());
  const cdp = await ctx.newCDPSession(page); await cdp.send('Performance.enable');
  const scriptCDP = async () => { const m = (await cdp.send('Performance.getMetrics')).metrics, v = n => (m.find(x => x.name === n) || {}).value || 0; return { s: v('ScriptDuration'), l: v('LayoutDuration'), r: v('RecalcStyleDuration'), t: v('TaskDuration') }; };
  const toucher = async (x, y) => { await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x, y, id: 1 }] }); await pause(40); await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); };
  const toucherEl = async sel => { const el = page.locator(sel).first(); await el.waitFor({ state: 'visible', timeout: 20000 }); const b = await el.boundingBox(); await toucher(b.x + b.width / 2, b.y + b.height / 2); };
  const etat = () => page.evaluate(() => window.__labo.etat());
  async function glisser(de, a, ms) {
    const p = await page.evaluate(q => q.map(x => window.__labo.ecran(x)), [de, a]), n = 24;
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: p[0][0], y: p[0][1], id: 1 }] }); await pause(40);
    for (let i = 1; i <= n; i++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: p[0][0] + (p[1][0] - p[0][0]) * i / n, y: p[0][1] + (p[1][1] - p[0][1]) * i / n, id: 1 }] }); await pause((ms || 500) / n); }
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  }
  async function mesurer(action, duree) { // lance la mesure, fait l'action, attend, rend les chiffres
    const a = await scriptCDP(); await page.evaluate(() => window.__mesure.debut());
    if (action) await action(); await pause(duree || DUREE);
    const r = await page.evaluate(() => window.__mesure.fin()), b = await scriptCDP(), n = Math.max(1, r.images), q = x => Math.round(x * 1000 / n * 100) / 100;
    r.cdp_script_par_image_ms = q(b.s - a.s); r.cdp_style_et_mise_en_page_par_image_ms = q(b.l - a.l + b.r - a.r); r.cdp_occupation_pct = Math.round((b.t - a.t) * 1000 / r.duree_ms * 100);
    return r;
  }
  const reaction = async () => { const l = await page.evaluate(() => window.__mesure.reactions.splice(0)); return l.length ? Math.round(l[l.length - 1] * 10) / 10 : null; };

  await page.goto(BASE + 'jeu-matiere/', { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.__labo && document.querySelector('#pipoA svg'));
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: RALENTI });
  await pause(1200);
  const R = { ralenti: RALENTI, taille: '1180x820', reactions_ms: {} };

  R.accueil = await mesurer(null);
  await page.evaluate(() => window.__mesure.reactions.splice(0));
  await toucherEl('.age[data-age="4"]'); await pause(700); R.reactions_ms.choix_de_l_age = await reaction();
  await toucherEl('.exp[data-i="0"]'); await pause(900); R.reactions_ms.ouvrir_une_experience = await reaction();
  await toucherEl('#choix .choix'); await pause(700); R.reactions_ms.prevision = await reaction();

  // en jeu : on lâche l'objet au-dessus de l'eau, et on mesure le plongeon et les vagues
  const jouerEssai = async () => { for (let i = 0; i < 40; i++) { const e = await etat(); if (e.phase !== 'essayer') return; const g = (await page.evaluate(() => window.__labo.geste()))[0]; if (g && g.de) await glisser(g.de, g.a, 400); await pause(400); } };
  let g = (await page.evaluate(() => window.__labo.geste()))[0];
  R.en_jeu = await mesurer(async () => { await glisser(g.de, g.a, 450); });
  R.reactions_ms.doigt_sur_la_paillasse = await reaction();
  await jouerEssai();

  // on termine l'expérience pour arriver à la fête
  for (let k = 0; k < 6; k++) {
    await page.waitForFunction(() => /expliquer|fin/.test(window.__labo.etat().phase), null, { timeout: 30000 });
    if ((await etat()).phase === 'fin') break;
    await pause(300);
    const dernier = (await etat()).essai >= (await page.evaluate(() => document.querySelectorAll('#progres li').length)) - 1;
    if (dernier) { await page.evaluate(() => window.__mesure.reactions.splice(0)); R.fete = await mesurer(async () => { await toucherEl('#suite'); }); R.reactions_ms.bouton_suite_vers_la_fete = await reaction(); break; }
    await toucherEl('#suite'); await pause(500);
    if ((await etat()).phase === 'prevoir') { await toucherEl('#choix .choix'); await pause(400); }
    await jouerEssai();
  }
  if (!R.fete) throw new Error('la fête n’a pas été atteinte');
  if (await page.evaluate(() => document.querySelector('#bravo').hidden)) throw new Error('le carton de réussite ne s’est pas affiché');
  await nav.close();
  console.log('RESULTAT ' + JSON.stringify(R));
})().catch(e => { console.error(e); process.exit(1); });
