// Ce que partagent les scripts d'essai : un petit serveur, Chromium (Playwright), et les gestes d'un enfant sur le jeu.
const http = require('http'), fs = require('fs'), path = require('path');
let pw; try { pw = require('playwright'); } catch (e) { pw = require('/opt/node22/lib/node_modules/playwright'); }
const racine = process.env.RACINE || path.resolve(__dirname, '..', '..');      // RACINE : pour jouer une autre version du site
const TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
const types = { '.html': 'text/html', '.js': 'text/javascript', '.css': 'text/css', '.glb': 'model/gltf-binary', '.jpg': 'image/jpeg', '.png': 'image/png' };

function serveur() {
  const srv = http.createServer((q, r) => {
    let f = path.join(racine, decodeURIComponent(q.url.split('?')[0])); if (f.endsWith('/')) f += 'index.html';
    fs.readFile(f, (e, d) => { r.writeHead(e ? 404 : 200, { 'content-type': types[path.extname(f)] || 'text/plain' }); r.end(e ? '' : d); });
  });
  return new Promise(ok => srv.listen(0, () => ok({ base: `http://localhost:${srv.address().port}/jeu-3d-corps/`, ferme: () => srv.close() })));
}
const navigateur = () => pw.chromium.launch({ args: ['--use-gl=angle', '--use-angle=swiftshader', '--enable-unsafe-swiftshader', '--ignore-gpu-blocklist'] });

// une page de jeu ; soucis reçoit toute erreur de console ou de page
async function page(nav, W, H, soucis, o = {}) {
  const ctx = await nav.newContext({ viewport: { width: W, height: H }, hasTouch: true, isMobile: Math.min(W, H) < 500, reducedMotion: o.calme ? 'reduce' : 'no-preference', deviceScaleFactor: o.dpr || 1 });
  const p = await ctx.newPage(); p.setDefaultTimeout(90000);
  if (o.avant) await p.addInitScript(o.avant);
  if (o.sansPaquet) await p.route('**/cartes/paquet.js', r => r.fulfill({ status: 404, body: '' }));
  await p.route('**fonts.g*/**', r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));
  p.on('console', m => {
    if (o.sansPaquet && /404|Failed to load resource/.test(m.text())) return;
    if (m.type() === 'error' || (m.type() === 'warning' && !/ReadPixels|GPU stall|swiftshader|software/i.test(m.text()))) soucis.push('console : ' + m.text());
  });
  p.on('pageerror', e => soucis.push('erreur de page : ' + e.message));
  return p;
}
const pret = p => p.waitForFunction(() => window.__jeu && window.__jeu.etat.ecran !== 'charge');
const vite = (p, n = 6) => p.evaluate(n => { window.__jeu.vite = n; }, n);
const aide = p => p.evaluate(() => { const a = document.getElementById('aide'); return a.hidden ? '' : a.textContent.replace(/\u00a0/g, ' '); });
// où toucher une cible : on attend que la caméra soit posée (deux réponses proches)
async function ou(p, id) {
  let v = null;
  for (let i = 0; i < 80; i++) {
    const q = await p.evaluate(id => window.__jeu.ou(id), id);
    if (q && v && Math.hypot(q.x - v.x, q.y - v.y) < 5) return q;
    v = q; await p.waitForTimeout(120);
  }
  return null;
}

// la série difficile : curseurs, cartes à enchaîner, chronomètre, rond du temps de réaction (gestes d'un doigt, rien n'est forcé)
async function panneau(p, faux, aides, dit) {
  const tape = async sel => { const b = await p.locator(sel).first().boundingBox().catch(() => null); if (b) await p.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); await p.waitForTimeout(90); };
  const o = await p.evaluate(() => ({ curseur: !!document.getElementById('reglage'), feu: (document.getElementById('feu') || {}).className, cartes: document.querySelectorAll('.carte').length, bon: __jeu.etat.bon, n: document.querySelectorAll('.carte.oui').length, bouton: !!document.getElementById('valide') }));
  if (o.curseur) {
    const lit = () => p.evaluate(() => +(document.getElementById('reglage') || {}).value);
    if (faux) { await tape('#valide'); const a = await aide(p); aides.push(a); if (!a) dit('✗ mauvais réglage sans aide'); await p.waitForFunction(() => document.getElementById('valide'), null, { timeout: 60000 }); if (!await p.locator('#reglage').count()) return; }
    for (let i = 0; i < 40; i++) { const v = await lit(); if (!(v < o.bon[0] || v > o.bon[0])) break; await tape(v < o.bon[0] ? '#plus' : '#moins'); }
    if (await lit() !== o.bon[0]) dit('✗ les boutons − et + ne mènent pas à ' + o.bon[0]);
    await tape('#valide');
  } else if (o.cartes) {
    if (o.n >= o.cartes) return;
    if (faux) { await tape(`.carte[data-rang="${o.cartes - 1}"]`); const a = await aide(p); aides.push(a); if (!a) dit('✗ mauvaise carte sans aide'); }
    await tape(`.carte[data-rang="${o.n}"]`); if (await p.locator('.carte').count() && await p.locator('.carte.oui').count() !== o.n + 1) dit('✗ carte juste refusée : ' + o.n);
  } else if (o.feu !== undefined) { if (faux) { await tape('#feu'); await p.waitForTimeout(150); await tape('#feu'); aides.push(await aide(p)); } else if (o.feu === 'vert' || !o.feu) await tape('#feu'); }
  else if (o.bouton) await tape('#valide');
}

// joue la mission ouverte jusqu'au « À retenir » ; rend { ok, erreurs vues, journal }
async function jouer(p, { faux = true, dit = () => {}, surEtape = null, limite = 240000 } = {}) {
  const t0 = Date.now(), aides = []; let cle = '', fait = new Set(), doigt = false;
  const lache = async () => { if (doigt) { await p.mouse.up(); doigt = false; } };
  while (Date.now() - t0 < limite) {
    const s = await p.evaluate(() => { const e = window.__jeu.etat; return { type: e.type, etape: e.etape, att: e.attendu, parmi: e.parmi, choix: !document.getElementById('choix').hidden, fait: !document.getElementById('fait').hidden, txt: document.getElementById('texte').textContent, tunnel: e.type === 'tunnel' && e.attendu ? window.__jeu.tunnel() : null }; });
    if (s.fait) { await lache(); return { ok: true, aides, fait: await p.evaluate(() => document.getElementById('faitTxt').textContent.replace(/\u00a0/g, ' ')) }; }
    const k = s.etape + s.txt;
    if (k !== cle && (s.att || s.choix)) { cle = k; if (surEtape) await surEtape(s, p); }
    if (s.choix && await p.locator('#choix.panneau').count()) { await panneau(p, faux && !fait.has(k) && (fait.add(k), true), aides, dit); await p.waitForTimeout(150); continue; }
    if (s.choix && await p.locator('#choix .option').count()) {
      if (faux && !fait.has(k)) { fait.add(k); const n = p.locator('#choix:not(:has(.oui)) .option:not([data-ok])').first(); if (await n.count()) { await n.tap(); await p.waitForTimeout(100); const a = await aide(p); aides.push(a); if (!a) dit('✗ mauvaise réponse sans aide : ' + s.txt); } }
      const b = p.locator('.option[data-ok]:not(.oui)'); if (await b.count()) await b.tap().catch(() => {});
      await p.waitForTimeout(250);
    } else if (s.type === 'tunnel' && s.tunnel) {
      if (s.tunnel.mode === 'microbes') {
        const l = s.tunnel.leurres[0];
        if (faux && l && !fait.has(k)) { fait.add(k); await p.touchscreen.tap(l.x, l.y); await p.waitForTimeout(60); const a = await aide(p); if (a) aides.push(a); }
        const m = s.tunnel.microbes[0]; if (m) await p.touchscreen.tap(m.x, m.y); await p.waitForTimeout(60);
      } else {
        const b = s.tunnel.items.filter(i => i.type === 'o2' && i.q > 6.5).sort((a, b) => a.q - b.q)[0];
        if (b) { const v = await p.evaluate(b => window.__jeu.versEcran(b.lx, b.ly), b); await p.mouse.move(v.x, v.y); if (!doigt) { await p.mouse.down(); doigt = true; } }
        await p.waitForTimeout(40);
      }
    } else if (s.att && s.att.length) {
      if (faux && !fait.has(k) && s.parmi) {
        fait.add(k); const autre = s.parmi.find(i => !s.att.includes(i)), q = autre && await ou(p, autre);
        if (q) { await p.touchscreen.tap(q.x, q.y); await p.waitForTimeout(80); const a = await aide(p); aides.push(a); if (!a) dit('✗ erreur sans aide : ' + s.txt); }
      }
      let q = null; for (const id of s.att) if ((q = await ou(p, id))) break;
      if (!q) { const now = await p.evaluate(() => window.__jeu.etat.attendu); if (now && now[0] === s.att[0]) return { ok: false, aides, pourquoi: 'cible introuvable : ' + s.att + ' — ' + s.txt }; continue; }
      await p.touchscreen.tap(q.x, q.y); await p.waitForTimeout(150);
    } else { await lache(); await p.waitForTimeout(120); }
  }
  return { ok: false, aides, pourquoi: 'temps écoulé : ' + cle };
}
module.exports = { serveur, navigateur, page, pret, vite, aide, ou, jouer, TAILLES, racine };
