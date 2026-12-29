#!/usr/bin/env node
// Le labo des petits savants : joue TOUT le jeu comme un enfant, avec de vrais événements tactiles (CDP Input.dispatchTouchEvent),
// aux trois séries et aux cinq tailles d'écran, et vérifie les invariants à chaque écran. Sort en code 1 au premier souci.
//
//   node jeu-matiere/outils/jouer.js http://127.0.0.1:8205/ /tmp/captures
//   options : --tailles=1180x820,390x844   --ages=4,7   --paralleles=2   --sans-captures   --verbeux
//
// L'URL de base est celle de la racine du site (le jeu est dans <base>jeu-matiere/).
// Le script lit window.__labo (état du jeu et geste attendu, prévus pour cela dans jeu.js), mais n'agit que par l'écran :
// il touche les boutons et fait glisser le doigt sur la paillasse, jamais d'appel aux fonctions du jeu.
'use strict';
const { chromium } = require('playwright');
const fs = require('fs'), path = require('path');

const args = process.argv.slice(2), opt = {};
const libres = args.filter(a => { const m = /^--([a-z-]+)(?:=(.*))?$/.exec(a); if (m) opt[m[1]] = m[2] === undefined ? true : m[2]; return !m; });
const BASE = (libres[0] || 'http://127.0.0.1:8205/').replace(/\/?$/, '/'), DOSSIER = libres[1] || path.join(require('os').tmpdir(), 'jeu-matiere-captures');
const TAILLES = (opt.tailles || '1180x820,820x1180,1024x768,844x390,390x844').split(',').map(t => t.split('x').map(Number));
const AGES = (opt.ages || '4,7,9').split(',').map(Number), PARALLELES = +(opt.paralleles || 2), CAPTURES = !opt['sans-captures'];
const pause = ms => new Promise(r => setTimeout(r, ms));
class Souci extends Error {}

// ───────── ce qui doit être vrai sur chaque écran ─────────
function invariants() {
  const W = innerWidth, H = innerHeight, pb = [];
  const vu = el => { if (el.closest('[hidden]')) return false; const s = getComputedStyle(el), r = el.getBoundingClientRect(); return s.visibility !== 'hidden' && s.display !== 'none' && r.width > 0 && r.height > 0; };
  const nom = el => el.tagName.toLowerCase() + (el.id ? '#' + el.id : '') + (el.className && typeof el.className === 'string' ? '.' + el.className.trim().replace(/\s+/g, '.') : '') + ' « ' + (el.textContent || el.getAttribute('aria-label') || '').trim().slice(0, 30) + ' »';
  if (document.documentElement.scrollWidth > W + 1 || document.body.scrollWidth > W + 1) pb.push('la page déborde en largeur');
  const modal = ['#bravo', '#carnet'].map(s => document.querySelector(s)).find(e => e && !e.hidden), racine = modal || document.body;
  racine.querySelectorAll('button, a[href], #toile, #bulle, #titreExp, h1, h2, #bravoNote').forEach(el => {
    if (!vu(el) || (!modal && el.closest('#bravo, #carnet'))) return;
    const r = el.getBoundingClientRect(), cible = /^(BUTTON|A)$/.test(el.tagName), defile = el.closest('#liste, #pages');
    if (cible && (r.width < 43.5 || r.height < 43.5)) pb.push('cible de moins de 44 px (' + Math.round(r.width) + '×' + Math.round(r.height) + ') : ' + nom(el));
    if (!defile && (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1)) pb.push('hors écran (' + [r.left, r.top, r.right, r.bottom].map(Math.round) + ') : ' + nom(el));
    if (el.id !== 'toile' && (el.scrollWidth > el.clientWidth + 2 || (cible && el.scrollHeight > el.clientHeight + 2))) pb.push('texte coupé : ' + nom(el));
  });
  // dans le panneau de l'expérience, tout doit se voir sans faire défiler
  const pan = document.querySelector('#panneau');
  if (pan && vu(pan) && !modal) {
    if (pan.scrollHeight > pan.clientHeight + 3) pb.push('le panneau de l’expérience doit défiler (' + pan.scrollHeight + ' > ' + pan.clientHeight + ')');
    const pr = pan.getBoundingClientRect();
    pan.querySelectorAll('button, #bulle').forEach(el => { if (!vu(el)) return; const r = el.getBoundingClientRect(); if (r.bottom > pr.bottom + 2 || r.right > pr.right + 6) pb.push('coupé par le panneau : ' + nom(el)); });
    // deux cibles ne se recouvrent pas, et Pipo ne cache aucune réponse
    const bs = [].filter.call(pan.querySelectorAll('button, #pipo'), vu).map(el => [el, el.getBoundingClientRect()]);
    for (let i = 0; i < bs.length; i++) for (let j = i + 1; j < bs.length; j++) { const a = bs[i][1], b = bs[j][1]; if (a.left < b.right - 2 && b.left < a.right - 2 && a.top < b.bottom - 2 && b.top < a.bottom - 2) pb.push('se recouvrent : ' + nom(bs[i][0]) + ' et ' + nom(bs[j][0])); }
  }
  const carton = modal && modal.querySelector('.carton');
  if (carton && modal.id === 'bravo' && carton.scrollHeight > carton.clientHeight + 3) pb.push('le carton de fin doit défiler');
  return pb;
}

async function partie(nav, larg, haut, age) {
  const tag = larg + 'x' + haut + '-' + age + 'ans', journal = [], t0 = Date.now();
  const dire = m => { journal.push(m); if (opt.verbeux) console.log('[' + tag + '] ' + m); };
  const ctx = await nav.newContext({ viewport: { width: larg, height: haut }, hasTouch: true, isMobile: larg < 900 || haut < 500, deviceScaleFactor: 1, locale: 'fr-FR' });
  const page = await ctx.newPage(), erreurs = [];
  await page.route(u => !u.href.startsWith(BASE), r => r.abort());
  page.on('pageerror', e => erreurs.push('erreur : ' + e.message));
  page.on('console', m => { if (m.type() === 'error' && !/net::ERR|Failed to load resource/.test(m.text())) erreurs.push('console : ' + m.text()); });
  const cdp = await ctx.newCDPSession(page);
  let nCap = 0;
  const etat = () => page.evaluate(() => window.__labo.etat());
  async function controle(quoi, capture) {
    if (erreurs.length) throw new Souci(tag + ' · ' + quoi + ' · ' + erreurs[0]);
    const pb = await page.evaluate(invariants);
    if (CAPTURES && (capture || pb.length)) await page.screenshot({ path: path.join(DOSSIER, tag + '-' + String(++nCap).padStart(3, '0') + '-' + quoi.replace(/[^a-z0-9]+/gi, '_') + '.png') });
    if (pb.length) throw new Souci(tag + ' · ' + quoi + ' · ' + pb.join(' ; '));
  }
  // le doigt : toucher, glisser le long d'un chemin (points en pixels d'écran)
  async function toucher(x, y) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x, y, id: 1 }] }); await pause(40); await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); }
  async function toucherEl(sel) {
    const el = page.locator(sel).first(); await el.waitFor({ state: 'visible', timeout: 8000 });
    await page.waitForFunction(() => !window.__labo || !window.__labo.pret || window.__labo.pret(), null, { timeout: 8000 }).catch(() => {}); // un enfant posé : on attend la fin de la garde anti double-toucher
    const b = await el.boundingBox(); if (!b) throw new Souci(tag + ' · introuvable : ' + sel);
    // la cible doit vraiment recevoir le doigt (rien par-dessus)
    const dessus = await page.evaluate(([s, x, y]) => { const e = document.querySelector(s), t = document.elementFromPoint(x, y); return !!t && (e === t || e.contains(t)); }, [sel, b.x + b.width / 2, b.y + b.height / 2]);
    if (!dessus) throw new Souci(tag + ' · quelque chose recouvre ' + sel);
    await toucher(b.x + b.width / 2, b.y + b.height / 2);
  }
  async function glisser(pts, vitesse, tenir) {
    vitesse = vitesse || 900; // pixels de scène (1000 de large) par seconde
    const toile = await page.locator('#toile').boundingBox(), k = toile.width / 1000, pas = Math.max(4, 14 * k);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: pts[0][0], y: pts[0][1], id: 1 }] }); await pause(50);
    for (let i = 1; i < pts.length; i++) {
      const d = Math.hypot(pts[i][0] - pts[i - 1][0], pts[i][1] - pts[i - 1][1]), n = Math.max(1, Math.ceil(d / pas));
      for (let j = 1; j <= n; j++) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: pts[i - 1][0] + (pts[i][0] - pts[i - 1][0]) * j / n, y: pts[i - 1][1] + (pts[i][1] - pts[i - 1][1]) * j / n, id: 1 }] }); await pause(Math.max(8, d / n / k / vitesse * 1000)); }
    }
    const f = pts[pts.length - 1];
    for (let t = 0; t < (tenir || 0); t += 60) { await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: f[0] + (t / 60 % 2 ? 0.6 : -0.6), y: f[1], id: 1 }] }); await pause(60); } // un doigt posé tremble toujours un peu
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  }
  const ecran = pts => page.evaluate(p => p.map(q => window.__labo.ecran(q)), pts);

  // une étape « j'essaie » : on suit le geste que le jeu attend, jusqu'à ce que l'expérience ait parlé
  async function essayer(quoi) {
    const fin = Date.now() + 300000; let gestes = 0; // délai large : la machine d'essai peut être très chargée let gestes = 0;
    for (;;) {
      const e = await etat(); if (e.phase !== 'essayer') return gestes;
      if (Date.now() > fin) throw new Souci(tag + ' · ' + quoi + ' · l’essai ne se termine pas (geste attendu : ' + JSON.stringify(await page.evaluate(() => window.__labo.geste())).slice(0, 200) + ')');
      if (e.fini) { await pause(120); continue; }
      const g = (await page.evaluate(() => window.__labo.geste()))[0];
      if (!g) { await pause(250); continue; }
      gestes++;
      if (g.bouton !== undefined) { await toucherEl('#actions button:nth-child(' + (g.bouton + 1) + ')'); await pause(300); continue; }
      if (g.tap) { const p = await ecran([g.tap]); await toucher(p[0][0], p[0][1]); await pause(260); continue; }
      const pts = await ecran(g.chemin || [g.de, g.a]);
      await glisser(pts, g.chemin ? (g.lent ? 420 : 700) : 900, e.exp === 'gaz' ? 700 : 0);
      await pause(350);
    }
  }

  try {
    await page.goto(BASE + 'jeu-matiere/', { waitUntil: 'domcontentloaded' });
    await page.waitForFunction(() => window.__labo && document.querySelector('#pipoA svg'));
    await pause(400); await controle('accueil', true);
    if (age === 9) { // la troisième série s'ouvre quand la deuxième est finie
      await page.evaluate(() => { const f = {}; EXPERIENCES[7].forEach(e => { f[e.id] = 1; }); localStorage.setItem('labo-matiere', JSON.stringify({ faits: { 7: f } })); });
      await page.reload({ waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => window.__labo && document.querySelector('#pipoA svg')); await pause(400);
    }
    await toucherEl('.age[data-age="' + (age === 9 ? 7 : age) + '"]'); await pause(500);
    if (age === 9) { await controle('menu-7-fini', true); await toucherEl('#plusDifficile'); await pause(500); }
    const EXP = await page.evaluate(a => window.EXPERIENCES[a].map(e => ({ id: e.id, titre: e.titre, essais: e.essais.length, juste: e.conclusion ? e.conclusion.choix.filter(c => c[1])[0][0] : null })), age);
    await controle('menu', true);
    for (let i = 0; i < EXP.length; i++) {
      const X = EXP[i];
      if ((await page.evaluate(() => document.body.dataset.ecran)) !== 'jeu') { // depuis le menu (la première fois), sinon par « Expérience suivante »
        const b = page.locator('.exp[data-i="' + i + '"]'); if (await b.isDisabled()) throw new Souci(tag + ' · expérience ' + X.id + ' encore verrouillée');
        await b.scrollIntoViewIfNeeded(); await pause(120); await toucherEl('.exp[data-i="' + i + '"]');
      }
      await pause(480);
      let e = await etat(); if (e.exp !== X.id) throw new Souci(tag + ' · on attendait l’expérience ' + X.id + ', on a ' + e.exp);
      for (let k = 0; k < X.essais; k++) {
        e = await etat(); const quoi = X.id + '-' + (k + 1);
        if (e.essai !== k) throw new Souci(tag + ' · ' + quoi + ' · essai ' + e.essai + ' au lieu de ' + k);
        if (e.phase === 'prevoir') {
          await controle(quoi + '-prevoir', k === 0);
          const n = await page.locator('#choix .choix').count(); await toucherEl('#choix .choix:nth-child(' + (1 + (i + k) % n) + ')'); await pause(250);
          e = await etat(); if (e.phase !== 'essayer') throw new Souci(tag + ' · ' + quoi + ' · la prévision n’a pas lancé l’essai');
        }
        await controle(quoi + '-essayer', false);
        const gestes = await essayer(quoi);
        await page.waitForFunction(() => window.__labo.etat().phase === 'expliquer', null, { timeout: 8000 }).catch(() => { throw new Souci(tag + ' · ' + quoi + ' · pas d’explication après l’essai'); });
        await pause(450); await controle(quoi + '-expliquer', true);
        dire(quoi + ' : ' + gestes + ' geste(s), résultat ' + (await etat()).resultat);
        await toucherEl('#suite'); await pause(480);
      }
      if (X.juste) {
        e = await etat(); if (e.phase !== 'conclure') throw new Souci(tag + ' · ' + X.id + ' · pas de conclusion (phase ' + e.phase + ')');
        await pause(200); await controle(X.id + '-conclure', true);
        const textes = await page.evaluate(() => [...document.querySelectorAll('#choix .choix')].map(e => e.textContent)), norm = s => s.replace(/\u00a0/g, ' ').trim(), bon = textes.findIndex(t => norm(t) === norm(X.juste));
        if (bon < 0) throw new Souci(tag + ' · ' + X.id + ' · la bonne conclusion n’est pas proposée');
        const faux = (bon + 1 + i % 2) % textes.length, bulle = () => page.evaluate(() => document.querySelector('#bulle').textContent), avant = await bulle();
        await toucherEl('#choix .choix:nth-child(' + (faux + 1) + ')'); await pause(350);
        const aide = await bulle();
        if ((await etat()).phase !== 'conclure' || aide === avant || aide.length < 40) throw new Souci(tag + ' · ' + X.id + ' · une conclusion fausse doit être expliquée');
        await controle(X.id + '-conclure-aide', i < 2);
        await toucherEl('#choix .choix:nth-child(' + (bon + 1) + ')'); await pause(450);
        if ((await etat()).phase !== 'conclu') throw new Souci(tag + ' · ' + X.id + ' · la bonne conclusion n’est pas acceptée');
        await controle(X.id + '-conclu', true);
        await toucherEl('#suite');
      }
      await page.waitForFunction(() => !document.querySelector('#bravo').hidden, null, { timeout: 5000 }).catch(() => { throw new Souci(tag + ' · ' + X.id + ' · pas de fête à la fin'); });
      await pause(800); // le carton arrive avec un rebond : on mesure une fois posé, même sur une machine lente
      await page.waitForFunction(() => { const c = document.querySelector('#bravo .carton'); return !c.getAnimations().some(a => a.playState === 'running'); }, null, { timeout: 8000 }).catch(() => {});
      await controle(X.id + '-bravo', i === 0 || i === EXP.length - 1);
      const mem = await page.evaluate(() => JSON.parse(localStorage.getItem('labo-matiere')));
      if (!mem || !mem.faits[age][X.id]) throw new Souci(tag + ' · ' + X.id + ' · la réussite n’est pas gardée');
      if (i < EXP.length - 1) await toucherEl('#suivante');
      else {
        if (!/Carnet complet/.test(await page.evaluate(() => document.querySelector('#bravoSur').textContent))) throw new Souci(tag + ' · fin : pas de « Carnet complet »');
        await toucherEl('#versCarnet'); await pause(500); await page.waitForFunction(() => !document.querySelector('#carnet .carton').getAnimations().some(a => a.playState === 'running'), null, { timeout: 8000 }).catch(() => {}); await controle('carnet-complet', true);
        const pages = await page.locator('#pages li.ecrite').count(); if (pages !== EXP.length) throw new Souci(tag + ' · carnet : ' + pages + ' pages écrites sur ' + EXP.length);
        await toucherEl('#fermer'); await pause(250); await controle('menu-complet', true);
        if ((await page.locator('.exp.fait').count()) !== EXP.length) throw new Souci(tag + ' · menu : toutes les expériences devraient être tamponnées');
      }
    }
    if (erreurs.length) throw new Souci(tag + ' · ' + erreurs[0]);
    return { tag, ok: true, s: Math.round((Date.now() - t0) / 1000), journal };
  } catch (x) {
    if (CAPTURES) await page.screenshot({ path: path.join(DOSSIER, tag + '-SOUCI.png') }).catch(() => {});
    return { tag, ok: false, s: Math.round((Date.now() - t0) / 1000), souci: x instanceof Souci ? x.message : tag + ' · ' + (x && x.stack || x), journal };
  } finally { await ctx.close(); }
}

(async () => {
  if (CAPTURES) fs.mkdirSync(DOSSIER, { recursive: true });
  const nav = await chromium.launch(), file = [];
  TAILLES.forEach(t => AGES.forEach(a => file.push([t[0], t[1], a])));
  let echec = null; const faits = [];
  await Promise.all(Array.from({ length: Math.min(PARALLELES, file.length) }, async () => {
    while (file.length && !echec) { const j = file.shift(), r = await partie(nav, j[0], j[1], j[2]); faits.push(r); console.log((r.ok ? 'OK    ' : 'SOUCI ') + r.tag + ' (' + r.s + ' s)' + (r.ok ? '' : '\n      ' + r.souci)); if (!r.ok) echec = r; }
  }));
  await nav.close();
  if (echec) { console.log('ÉCHEC : ' + echec.souci); process.exit(1); }
  console.log('TOUT EST BON : ' + faits.length + ' parties jouées jusqu’au carnet complet' + (CAPTURES ? ', captures dans ' + DOSSIER : ''));
})().catch(e => { console.error(e); process.exit(1); });
