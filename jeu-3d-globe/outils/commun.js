/* Ce que partagent les essais du globe : ouvrir Chromium (rendu logiciel), toucher, glisser et pincer avec de
 * vrais événements tactiles (CDP Input.dispatchTouchEvent), surveiller la console et le réseau. */
const { chromium } = require('playwright');

const BASE = process.env.GLOBE_URL || 'http://localhost:8801/jeu-3d-globe/';
const ARGS = ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'];
const pause = ms => new Promise(r => setTimeout(r, ms));

async function ouvrir(L, H, o = {}) {
  const nav = await chromium.launch({ args: ARGS.concat(o.args || []) });
  const ctx = await nav.newContext({
    viewport: { width: L, height: H }, hasTouch: o.toucher !== false, isMobile: false,
    deviceScaleFactor: o.dpr || 1, reducedMotion: o.calme ? 'reduce' : 'no-preference', locale: 'fr-FR'
  });
  if (o.avant) await ctx.addInitScript(o.avant);
  const page = await ctx.newPage();
  const soucis = [];
  page.on('console', m => { if ((m.type() === 'error' || m.type() === 'warning') && !/GPU stall due to ReadPixels|AudioContext was not allowed/.test(m.text())) soucis.push('console ' + m.type() + ' : ' + m.text()); });
  page.on('pageerror', e => soucis.push('erreur : ' + e.message));
  page.on('requestfailed', r => { if (!/fonts\.g/.test(r.url()) && !(o.tolere && o.tolere.test(r.url()))) soucis.push('requête ratée : ' + r.url()); });
  page.on('request', r => { const u = r.url(); if (!u.startsWith('http://localhost') && !u.startsWith('data:') && !u.startsWith('blob:') && !/fonts\.(googleapis|gstatic)\.com/.test(u)) soucis.push('requête externe : ' + u); });
  page.on('response', r => { if (r.status() >= 400 && !/fonts\.g/.test(r.url()) && !(o.tolere && o.tolere.test(r.url()))) soucis.push('réponse ' + r.status() + ' : ' + r.url()); });
  const cdp = await ctx.newCDPSession(page);
  const doigts = {
    async poser(pts) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pts.map((p, i) => ({ x: p[0], y: p[1], id: p[2] || i + 1, radiusX: 12, radiusY: 12, force: 1 })) }); },
    async bouger(pts) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pts.map((p, i) => ({ x: p[0], y: p[1], id: p[2] || i + 1, radiusX: 12, radiusY: 12, force: 1 })) }); },
    /** Lever tous les doigts ; ou seulement ceux qu'on nomme ([x, y, id]) : les autres restent posés. */
    async lever(leves) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: (leves || []).map(p => ({ x: p[0], y: p[1], id: p[2] })) }); },
    /** Un toucher bref ; tremble : le doigt bouge de quelques points pendant l'appui, comme celui d'un petit. */
    async toucher(x, y, o2 = {}) {
      await this.poser([[x, y]]);
      if (o2.tremble) for (let i = 0; i < 4; i++) { await pause(15); await this.bouger([[x + (i % 2 ? o2.tremble : -o2.tremble), y + (i % 2 ? -1 : 1)]]); }
      await pause(o2.duree || 60);
      await this.lever();
    },
    async glisser(x0, y0, x1, y1, pas = 8, attente = 16) {
      await this.poser([[x0, y0]]);
      for (let i = 1; i <= pas; i++) { await pause(attente); await this.bouger([[x0 + (x1 - x0) * i / pas, y0 + (y1 - y0) * i / pas]]); }
      await pause(attente); await this.lever();
    },
    /** Deux doigts qui s'écartent (ou se rapprochent) autour d'un point. */
    async pincer(cx, cy, d0, d1, pas = 10) {
      const pts = d => [[cx - d / 2, cy], [cx + d / 2, cy]];
      await this.poser(pts(d0));
      for (let i = 1; i <= pas; i++) { await pause(20); await this.bouger(pts(d0 + (d1 - d0) * i / pas)); }
      await pause(20); await this.lever();
    }
  };
  return { nav, ctx, page, cdp, doigts, soucis };
}

/** Attendre l'accueil (le globe est chargé). */
async function accueil(page, suffixe = '') {
  await page.goto(BASE + suffixe);
  await page.waitForFunction(() => window.__globe && /accueil|jeu/.test(document.body.dataset.ecran), null, { timeout: 90000 });
}

module.exports = { BASE, ARGS, pause, ouvrir, accueil };
