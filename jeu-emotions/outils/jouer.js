/* Rejoue « Le pays des émotions » en entier, aux deux âges et à plusieurs tailles d'écran, au doigt.
 *   python3 -m http.server 8123 &      (depuis la racine du site)
 *   node jeu-emotions/outils/jouer.js [--captures dossier] [--tailles 1180x820,390x844] [--ages 4,7]
 * Le joueur automatique ne connaît pas les réponses : il essaie les choix dans l'ordre. Il passe donc aussi par les
 * mauvaises réponses, et vérifie que chacune ouvre une explication. Code de sortie 1 au moindre souci. */
const { chromium } = require('playwright');
const fs = require('fs');
const arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : (process.argv[i + 1] || true); };
const URL0 = arg('url', 'http://localhost:8123/jeu-emotions/');
const TAILLES = String(arg('tailles', '1180x820,820x1180,1024x768,844x390,390x844')).split(',').map(t => t.split('x').map(Number));
const AGES = String(arg('ages', '4,7')).split(',');
const CAPT = arg('captures', '');
const soucis = [];
const note = (ou, quoi) => { const s = ou + ' : ' + quoi; if (soucis.indexOf(s) < 0) { soucis.push(s); console.log('  ! ' + s); } };

const AUDIT = () => {
  const W = innerWidth, H = innerHeight, r = [];
  const vu = el => { for (let e = el; e && e.nodeType === 1; e = e.parentElement) { const s = getComputedStyle(e); if (s.visibility === 'hidden' || s.display === 'none' || +s.opacity === 0) return false; } const b = el.getBoundingClientRect(); return b.width > 0 && b.height > 0; };
  const nom = el => (el.id ? '#' + el.id : '') + '.' + String(el.className && el.className.baseVal !== undefined ? el.className.baseVal : el.className).trim().split(/\s+/).join('.');
  const voile = [].find.call(document.querySelectorAll('.voile'), v => !v.hidden);
  if (document.documentElement.scrollWidth > W + 1) r.push('page plus large que l’écran');
  (voile || document).querySelectorAll('button, a').forEach(el => {
    if (!vu(el) || el.disabled) return;
    const b = el.getBoundingClientRect();
    if (b.left < -1 || b.top < -1 || b.right > W + 1 || b.bottom > H + 1) { let sc = el.parentElement; while (sc && !(sc.scrollHeight > sc.clientHeight + 1 && /auto|scroll/.test(getComputedStyle(sc).overflowY))) sc = sc.parentElement; if (!sc) r.push('hors écran ' + nom(el) + ' ' + [b.left, b.top, b.right, b.bottom].map(Math.round)); }
    if (b.width < 43.5 || b.height < 43.5) r.push('cible ' + Math.round(b.width) + '×' + Math.round(b.height) + ' ' + nom(el));
  });
  (voile || document.body).querySelectorAll('p, b, h1, h2, span, em').forEach(el => {
    if (!vu(el) || !el.textContent.trim() || el.closest('svg')) return;
    const s = getComputedStyle(el), b = el.getBoundingClientRect();
    if ((s.overflow !== 'visible' || s.textOverflow === 'ellipsis') && (el.scrollWidth > el.clientWidth + 1 || el.scrollHeight > el.clientHeight + 5)) r.push('texte coupé ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' »');
    if (b.right > W + 2 || b.left < -2 || b.bottom > H + 2) { let sc = el.parentElement; while (sc && !(sc.scrollHeight > sc.clientHeight + 1 && /auto|scroll/.test(getComputedStyle(sc).overflowY))) sc = sc.parentElement; if (!sc) r.push('texte hors écran ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' »'); }
  });
  // deux boutons qui se chevauchent
  const bs = [].filter.call((voile || document).querySelectorAll('button, a'), vu).map(el => [el, el.getBoundingClientRect()]).filter(x => !x[0].closest('main') || x[1].top >= document.querySelector('main').getBoundingClientRect().top - 1);   // ce qui a défilé sous la barre est caché
  for (let i = 0; i < bs.length; i++) for (let j = i + 1; j < bs.length; j++) { const a = bs[i][1], b = bs[j][1]; if (bs[i][0].contains(bs[j][0]) || bs[j][0].contains(bs[i][0])) continue; const ox = Math.min(a.right, b.right) - Math.max(a.left, b.left), oy = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top); if (ox > 6 && oy > 6) r.push('chevauchement ' + nom(bs[i][0]) + ' / ' + nom(bs[j][0])); }
  return r;
};

async function jouerTaille(nav, [w, h]) {
  const ctx = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: true, isMobile: true, deviceScaleFactor: 1, locale: 'fr-FR' });
  const page = await ctx.newPage(); page.setDefaultTimeout(10000);
  const ou = w + 'x' + h;
  page.on('console', m => { if (m.type() === 'error' || m.type() === 'warning') note(ou, 'console ' + m.type() + ' : ' + m.text()); });
  page.on('pageerror', e => note(ou, 'erreur JS : ' + e.message));
  page.on('requestfailed', r => { if (!/googletagmanager|fonts\.g/.test(r.url())) note(ou, 'ressource manquante : ' + r.url()); });
  let nCapt = 0;
  const audit = async nomEcran => {
    await page.waitForTimeout(500);
    (await page.evaluate(AUDIT)).forEach(s => note(ou + ' ' + nomEcran, s));
    if (CAPT) { fs.mkdirSync(CAPT, { recursive: true }); await page.screenshot({ path: CAPT + '/' + ou + '-' + String(++nCapt).padStart(3, '0') + '-' + nomEcran.replace(/[^a-z0-9]+/gi, '_') + '.png' }); }
  };
  const tap = async sel => { if (/^\.mission/.test(sel)) await page.waitForTimeout(520); const el = typeof sel === 'string' ? page.locator(sel).first() : sel; await el.evaluate(n => { const b = n.getBoundingClientRect(); if (b.top < 0 || b.bottom > innerHeight) n.scrollIntoView({ block: 'nearest' }); }); const b = await el.boundingBox(); if (!b) throw new Error('introuvable : ' + sel); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
  const visible = sel => page.evaluate(s => { const e = document.querySelector(s); if (!e || e.hidden || e.disabled) return false; for (let x = e; x && x.nodeType === 1; x = x.parentElement) { const st = getComputedStyle(x); if (x.hidden || st.display === 'none' || st.visibility === 'hidden') return false; } return true; }, sel);

  await page.goto(URL0); await page.evaluate(() => localStorage.clear()); await page.reload();
  await page.waitForSelector('#accueil:not([hidden])'); await audit('accueil');
  for (const age of AGES) {
    await tap('.age[data-age="' + age + '"]'); await page.waitForSelector('#carte:not([hidden])'); await audit(age + '-carte');
    const defs = await page.evaluate(a => Missions.M[a].map(m => ({ id: m.id, jeu: m.jeu })), +age);
    for (let i = 0; i < defs.length; i++) {
      const lieu = age + '-' + String(i + 1).padStart(2, '0') + '-' + defs[i].id;
      await tap('.mission[data-i="' + i + '"]'); await page.waitForSelector('#jeu:not([hidden])');
      let vues = 0, tour = 0, dernierTexte = '', essais = {};
      for (let garde = 0; garde < 400; garde++) {
        if (await visible('#bravo')) break;
        const txt = await page.evaluate(() => document.querySelector('#texte').textContent + '|' + document.querySelectorAll('#etapes i.ok').length);
        if (txt !== dernierTexte) { dernierTexte = txt; tour = 0; essais = {}; if (vues++ < 40) await audit(lieu + '-' + vues); }
        if (await visible('#bulleSuite')) { if (vues++ < 60) await audit(lieu + '-' + vues + '-bulle'); await page.waitForTimeout(250); await tap('#bulleSuite'); await page.waitForTimeout(350); continue; }
        if (await visible('.fleur')) {   // un simple toucher : la fleur fait le tour toute seule
          const avant = await page.locator('#etapes i.ok').count(); await tap('.fleur');
          await page.waitForFunction(n => document.querySelectorAll('#etapes i.ok').length > n, avant, { timeout: 15000 }).catch(() => note(ou + ' ' + lieu, 'la respiration ne compte pas'));
          await page.waitForTimeout(200); continue;
        }
        if (await visible('.rangees:not(.fini) .piece')) {   // l'atelier : on suit l'indice « regarde les sourcils »
          const etat = await page.evaluate(() => ({ manque: [].map.call(document.querySelectorAll('.rangee'), r => r.querySelector('.choisie') ? '' : r.dataset.r).filter(Boolean), regarde: (document.querySelector('.rangee.regarde') || { dataset: {} }).dataset.r || '' }));
          const r = etat.manque[0] || etat.regarde;
          if (!r) { note(ou + ' ' + lieu, 'atelier : visage faux mais aucune rangée désignée'); break; }
          essais[r] = (essais[r] || 0) + (etat.manque[0] ? 0 : 1);
          await tap(page.locator('.rangee[data-r="' + r + '"] .piece').nth(essais[r] % 3)); await page.waitForTimeout(200);
          if (!etat.manque[0] || etat.manque.length === 1) { await page.waitForTimeout(150); if (!(await page.evaluate(() => document.querySelector('#bulle').classList.contains('ouverte')))) note(ou + ' ' + lieu, 'atelier : pas d’explication après un visage complet'); }
          continue;
        }
        if (await visible('.cran:not([disabled])')) {
          const n = 3 - (tour++ % 3); await tap('.cran[data-n="' + n + '"]'); await page.waitForTimeout(250);
          if (!(await page.evaluate(() => document.querySelector('#bulle').classList.contains('ouverte')))) note(ou + ' ' + lieu, 'thermomètre : pas d’explication');
          continue;
        }
        const opts = page.locator('.options:not(.fini) .opt:not(.bon)'); const k = await opts.count();
        if (k) {
          const b = opts.nth(tour++ % k); await tap(b); await page.waitForTimeout(250);
          const e = await page.evaluate(() => { const bu = document.querySelector('#bulle'); return { ouverte: bu.classList.contains('ouverte') || !!document.querySelector('.phrase .t1.plein:not(.dite)'), texte: document.querySelector('#bulleTexte').textContent || (document.querySelector('.phrase .t1.plein') ? 'la phrase se remplit' : '') }; });
          if (!e.ouverte || e.texte.length < 12 || /\b(undefined|null|NaN)\b/.test(e.texte)) note(ou + ' ' + lieu, 'réponse sans explication correcte : « ' + e.texte + ' »');
          continue;
        }
        await page.waitForTimeout(200);
      }
      if (!(await visible('#bravo'))) throw new Error(lieu + ' : la mission ne se termine pas (blocage)');
      await audit(lieu + '-bravo');
      await tap('#versCarte'); await page.waitForTimeout(300);
      if (await visible('#cadeau')) { await audit(lieu + '-cadeau'); await tap('#continuer'); }
      await page.waitForSelector('#carte:not([hidden])');
    }
    await audit(age + '-carte-finie');
    const fait = await page.evaluate(a => JSON.parse(localStorage.getItem('jeu-emotions')).fait[a].length, age);
    if (fait !== defs.length) note(ou, 'sauvegarde incomplète à ' + age + ' ans : ' + fait + '/' + defs.length);
    await tap('#changer'); await page.waitForSelector('#accueil:not([hidden])');
  }
  await ctx.close();
}

(async () => {
  const nav = await chromium.launch();
  for (const t of TAILLES) { console.log('— ' + t.join('x')); try { await jouerTaille(nav, t); } catch (e) { note(t.join('x'), 'ARRÊT : ' + e.message.split('\n')[0]); } }
  await nav.close();
  console.log(soucis.length ? '\n' + soucis.length + ' souci(s)' : '\nTout est joué jusqu’au bout, sans souci.');
  process.exit(soucis.length ? 1 : 0);
})();
