/* Rejoue « Les gardiens de la planète » en entier, aux deux âges et à plusieurs tailles d'écran, comme un enfant au doigt.
 * Usage (depuis la racine du site, servie en local) :
 *   python3 -m http.server 8123 &
 *   node jeu-gardiens/outils/jouer.js [--captures dossier] [--tailles 1180x820,390x844] [--ages 4,7] [--erreurs]
 * --erreurs : se trompe exprès une fois par étape pour vérifier que chaque erreur déclenche une aide.
 * Le script s'arrête avec un code 1 s'il trouve un blocage, une erreur console, un débordement ou une cible trop petite. */
const { chromium } = require('playwright');
const fs = require('fs');
const arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : (process.argv[i + 1] || true); };
const URL0 = arg('url', 'http://localhost:8123/jeu-gardiens/');
const TAILLES = String(arg('tailles', '1180x820,820x1180,1024x768,844x390,390x844')).split(',').map(t => t.split('x').map(Number));
const AGES = String(arg('ages', '4,7,9')).split(',');
const CAPT = arg('captures', ''), FAUTES = process.argv.includes('--erreurs');
const soucis = [];
const note = (ou, quoi) => { soucis.push(ou + ' : ' + quoi); console.log('  ! ' + ou + ' : ' + quoi); };

// Ce qu'on vérifie sur chaque écran : rien hors de l'écran, pas de cible de moins de 44 px, pas de texte coupé.
const AUDIT = () => {
  const W = innerWidth, H = innerHeight, r = [];
  const vu = el => { const s = getComputedStyle(el); if (s.visibility === 'hidden' || s.display === 'none' || +s.opacity === 0) return false; const b = el.getBoundingClientRect(); return b.width > 0 && b.height > 0; };
  const nom = el => (el.id ? '#' + el.id : '') + '.' + String(el.className && el.className.baseVal !== undefined ? el.className.baseVal : el.className).trim().split(/\s+/).join('.') + (el.dataset && el.dataset.id ? '[' + el.dataset.id + ']' : '');
  if (document.documentElement.scrollWidth > W + 1) r.push('page plus large que l’écran (' + document.documentElement.scrollWidth + ' > ' + W + ')');
  document.querySelectorAll('button, a, [role="button"]').forEach(el => {
    if (!vu(el) || el.closest('[hidden]') || el.closest('[aria-hidden="true"]')) return;
    const z = el.querySelector(':scope > .zone') || el, b = z.getBoundingClientRect();
    const defile = el.closest('.defile');   // un tableau qui se fait glisser : ses cibles peuvent attendre hors champ
    if (!defile && (b.left < -1 || b.top < -1 || b.right > W + 1 || b.bottom > H + 1)) {
      const sc = el.closest('.scene, #missions, #fin'); // zones qui défilent : acceptable si l'élément peut être atteint
      if (!sc || sc.scrollHeight <= sc.clientHeight + 1) r.push('hors écran ' + nom(el) + ' ' + [b.left, b.top, b.right, b.bottom].map(Math.round));
    }
    if (b.width < 43.5 || b.height < 43.5) r.push('cible ' + Math.round(b.width) + '×' + Math.round(b.height) + ' ' + nom(el));
  });
  document.querySelectorAll('#app p, #app b, #app span, #app small, #fin p, #fin h2, #fin b, h1').forEach(el => {
    if (!vu(el) || el.closest('[hidden]') || !el.textContent.trim()) return;
    const s = getComputedStyle(el);
    if ((s.overflow !== 'visible' || s.textOverflow === 'ellipsis') && (el.scrollWidth > el.clientWidth + 1 || el.scrollHeight > el.clientHeight + 5)) r.push('texte coupé ' + nom(el) + ' « ' + el.textContent.trim().slice(0, 30) + ' »');
    const b = el.getBoundingClientRect(); if (!el.closest('.defile') && (b.right > W + 2 || b.left < -2)) r.push('texte hors écran ' + nom(el));
  });
  return r;
};

async function jouerTaille(nav, [w, h]) {
  const ctx = await nav.newContext({ viewport: { width: w, height: h }, hasTouch: true, isMobile: true, deviceScaleFactor: 1, locale: 'fr-FR' });
  const page = await ctx.newPage(); page.setDefaultTimeout(10000);
  const ou = () => w + 'x' + h;
  page.on('console', m => { if ((m.type() === 'error' || m.type() === 'warning') && !/GL Driver Message/.test(m.text())) note(ou(), 'console ' + m.type() + ' : ' + m.text()); });
  page.on('pageerror', e => note(ou(), 'erreur JS : ' + e.message));
  page.on('requestfailed', r => { if (!/googletagmanager|fonts\.g/.test(r.url())) note(ou(), 'ressource manquante : ' + r.url()); });
  let nCapt = 0;
  const audit = async nomEcran => {
    await page.waitForTimeout(450);
    (await page.evaluate(AUDIT)).forEach(s => note(ou() + ' ' + nomEcran, s));
    if (CAPT) { fs.mkdirSync(CAPT, { recursive: true }); await page.screenshot({ path: CAPT + '/' + ou() + '-' + String(++nCapt).padStart(2, '0') + '-' + nomEcran.replace(/[^a-z0-9]+/gi, '_') + '.png' }); }
  };
  const tap = async sel => { if (/^\.mission/.test(sel)) await page.waitForTimeout(520); const el = typeof sel === 'string' ? page.locator(sel).first() : sel; await el.evaluate(n => { const b = n.getBoundingClientRect(); if (b.left < 0 || b.top < 0 || b.right > innerWidth || b.bottom > innerHeight) n.scrollIntoView({ block: 'nearest', inline: 'center' }); }); const b = await el.boundingBox(); if (!b) throw new Error('introuvable : ' + sel); await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2); };
  const aideVue = () => page.evaluate(() => { const a = document.querySelector('#aide'); return a.hidden ? '' : a.className + ' : ' + a.querySelector('p').textContent; });
  const attendreAide = async quoi => { await page.waitForTimeout(120); const a = await aideVue(); if (!/^astuce/.test(a)) note(ou() + ' ' + quoi, 'une erreur n’a pas déclenché d’aide'); };

  await page.goto(URL0); await page.evaluate(() => localStorage.clear()); await page.reload();
  await page.waitForSelector('html.pret');
  await audit('accueil');

  for (const age of AGES) {
    if (age === '9') await page.evaluate(() => { const m = JSON.parse(localStorage.getItem('gardiens-planete') || '{}'); m.fait = m.fait || {}; m.fait[7] = {}; MISSIONS[7].forEach(x => { m.fait[7][x.id] = 3; }); localStorage.setItem('gardiens-planete', JSON.stringify(m)); location.reload(); });
    if (age === '9') { await page.waitForTimeout(1200); await page.waitForSelector('html.pret'); }
    await tap('.age[data-age="' + (age === '9' ? '7' : age) + '"]');
    if (age === '9') { await page.waitForSelector('#plusDifficile:not([hidden])'); await audit('7-carte-finie'); await tap('#plusDifficile'); }
    await page.waitForSelector('#carte:not([hidden])');
    await audit(age + '-carte-grise');
    const ids = await page.evaluate(a => MISSIONS[a].map(m => m.id), age);
    for (const id of ids) {
      const lieu = age + '-' + id;
      // une mission fermée ne s'ouvre pas, et le dit
      await page.waitForFunction(i => { const b = document.querySelector('.mission[data-id="' + i + '"]'); return b && !b.classList.contains('fermee'); }, id, { timeout: 5000 }).catch(() => note(ou() + ' ' + lieu, 'la mission ne s’ouvre pas'));
      await tap('.mission[data-id="' + id + '"]');
      await page.waitForSelector('#jeu:not([hidden])');
      const nEtapes = await page.evaluate(({ a, i }) => MISSIONS[a].find(m => m.id === i).etapes.length, { a: age, i: id });
      for (let k = 0; k < nEtapes; k++) {
        await page.waitForFunction(k2 => { const p = document.querySelectorAll('#pas i'); return !p.length || p[k2].classList.contains('ici'); }, k, { timeout: 8000 });
        const type = await page.evaluate(() => document.querySelector('#scene').className.replace('scene m-', ''));
        await audit(lieu + '-' + k + '-' + type);
        await JOUE[type](page, { tap, attendreAide, lieu: ou() + ' ' + lieu, audit, age });
      }
      await page.waitForSelector('#fin:not([hidden])', { timeout: 9000 }).catch(() => { throw new Error(ou() + ' ' + lieu + ' : la mission ne se termine pas (blocage)'); });
      await audit(lieu + '-fin');
      await tap('#fin-suite');
      await page.waitForSelector('#carte:not([hidden])');
    }
    await audit(age + '-carte-verte');
    const fait = await page.evaluate(a => Object.keys(JSON.parse(localStorage.getItem('gardiens-planete')).fait[a]).length, age);
    if (fait !== ids.length) note(ou(), 'sauvegarde incomplète à ' + age + ' ans : ' + fait + '/' + ids.length);
    await tap('#btn-retour'); await page.waitForSelector('#accueil:not([hidden])');
  }
  await ctx.close();
}

// Comment un enfant résout chaque mécanique (la bonne réponse est lue dans la page, comme le ferait un adulte qui sait).
const JOUE = {
  async classer(page, o) {
    const seul = o.age === '4'; let premier = true;
    for (;;) {
      const reste = await page.locator('.plateau .objet').count(); if (!reste) break;
      const obj = page.locator('.plateau .objet').first(), bac = await obj.getAttribute('data-bac');
      if (FAUTES && premier) {
        if (!seul) await o.tap(obj);
        await o.tap('.bac:not([data-bac="' + bac + '"])'); await o.attendreAide(o.lieu + ' classer');
        if (!seul) { await o.tap(obj); }   // l'erreur garde la carte choisie : on la repose puis on la reprend plus bas
      }
      if (premier && !seul) {   // un vrai glisser-déposer pour le premier objet
        const a = await obj.boundingBox(), b = await page.locator('.bac[data-bac="' + bac + '"] .bac-img').boundingBox();
        const cdp = await page.context().newCDPSession(page);
        const pt = (x, y) => [{ x, y, id: 1 }];
        await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pt(a.x + a.width / 2, a.y + a.height / 2) });
        for (let i = 1; i <= 8; i++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: pt(a.x + a.width / 2 + (b.x + b.width / 2 - a.x - a.width / 2) * i / 8, a.y + a.height / 2 + (b.y + b.height / 2 - a.y - a.height / 2) * i / 8) });
        await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
        await page.waitForTimeout(500);
        if (await page.locator('.plateau .objet').count() !== reste - 1) note(o.lieu, 'le glisser-déposer ne range pas l’objet');
      } else {
        if (!seul) await o.tap(obj);
        await o.tap('.bac[data-bac="' + bac + '"]');
        await page.waitForTimeout(seul ? 520 : 420);
      }
      premier = false;
    }
  },
  async ordonner(page, o) {
    const n = await page.locator('.reserve .carte').count();
    if (FAUTES) {   // on pose tout dans l'ordre affiché (mélangé, donc faux), on vérifie : aide attendue
      for (let i = 0; i < n; i++) { await o.tap('.reserve .carte'); await page.waitForTimeout(360); }   // le jeu ignore exprès un double toucher au même endroit
      await o.tap('.verifier'); await o.attendreAide(o.lieu + ' ordonner');
    }
    for (let i = 0; i < n; i++) { if (await page.locator('.reserve .carte[data-rang="' + i + '"]').count()) { await o.tap('.reserve .carte[data-rang="' + i + '"]'); await page.waitForTimeout(360); } }
    await o.tap('.verifier');
    await page.waitForSelector('.gros.suite'); await o.audit(o.lieu.split(' ')[1] + '-ordre-juste'); await page.waitForTimeout(500); await o.tap('.gros.suite');
  },
  async quiz(page, o) {
    const n = await page.evaluate(() => document.querySelectorAll('.q-num').length ? +document.querySelector('.q-num').textContent.split('sur ')[1] : 1);
    for (let k = 0; k < n; k++) {
      await page.waitForFunction(() => !document.querySelector('.gros.suite'));
      if (FAUTES) { await o.tap('.reponse[data-ok="0"]:not(:disabled)'); await o.attendreAide(o.lieu + ' quiz ' + k); }
      await o.tap('.reponse[data-ok="1"]');
      await page.waitForSelector('.gros.suite'); if (k === 0) await o.audit(o.lieu.split(' ')[1] + '-quiz-reponse'); await page.waitForTimeout(500); await o.tap('.gros.suite');
    }
  },
  async calcul(page, o) {
    const n = await page.evaluate(() => { const q = document.querySelector('.q-num'); return q ? +q.textContent.split('sur ')[1] : 1; });
    for (let k = 0; k < n; k++) {
      await page.waitForFunction(() => !document.querySelector('.gros.suite'));
      const r = await page.locator('.calcul').getAttribute('data-r'), tape = async t => { for (const c of t) await o.tap('.pave [data-t="' + c + '"]'); await o.tap('.pave [data-t="ok"]'); };
      await o.audit(o.lieu.split(' ')[1] + '-calcul-' + k);
      if (FAUTES) for (let f = 1; f <= 3; f++) { await tape(String(+r + f)); await o.attendreAide(o.lieu + ' calcul ' + k); if (f > 1) await o.audit(o.lieu.split(' ')[1] + '-aide-' + k + '-' + f); if (f === 2 && !/=\s\?$/.test(await page.locator('#aide p').textContent())) note(o.lieu, 'la deuxième aide donne déjà la réponse'); }
      await tape(r); await page.waitForSelector('.gros.suite'); await o.audit(o.lieu.split(' ')[1] + '-juste-' + k); await page.waitForTimeout(500); await o.tap('.gros.suite');
    }
  },
  async budget(page, o) {
    const e = await page.evaluate(() => ({ l: [...document.querySelectorAll('.offre')].map(b => [+b.dataset.cout, +b.dataset.gain]), max: parseInt(document.querySelector('.tirelire b').textContent, 10) }));
    let best = 0, choix = 0; for (let m = 1; m < 1 << e.l.length; m++) { let c = 0, g = 0; e.l.forEach((x, i) => { if (m >> i & 1) { c += x[0]; g += x[1]; } }); if (c <= e.max && g > best) { best = g; choix = m; } }
    const bascule = async m => { for (let i = 0; i < e.l.length; i++) if (m >> i & 1) await o.tap('.offre[data-i="' + i + '"]'); };
    if (FAUTES) { const tout = (1 << e.l.length) - 1; await bascule(tout); await o.tap('.valider'); await o.attendreAide(o.lieu + ' trop cher'); await o.audit(o.lieu.split(' ')[1] + '-trop-cher'); await bascule(tout); await bascule(1); await o.tap('.valider'); await o.attendreAide(o.lieu + ' pas assez'); await o.audit(o.lieu.split(' ')[1] + '-pas-assez'); await bascule(1); }
    await bascule(choix); await o.tap('.valider'); await page.waitForSelector('.gros.suite'); await o.audit(o.lieu.split(' ')[1] + '-budget-juste'); await page.waitForTimeout(500); await o.tap('.gros.suite');
  },
  async maison(page, o) {
    if (FAUTES && await page.locator('.cible[data-type="garde"]').count()) { await o.tap('.cible[data-type="garde"] .zone'); await o.attendreAide(o.lieu + ' maison'); }
    for (;;) { const c = page.locator('.cible.marche:not([data-type="garde"]) .zone'); if (!await c.count()) break; await o.tap(c.first()); await page.waitForTimeout(120); }
  },
  async plage(page, o) {
    if (FAUTES && await page.locator('.cible.animal').count()) { await o.tap('.cible.animal .zone'); await o.attendreAide(o.lieu + ' plage'); }
    for (;;) { const c = page.locator('.cible.dechet:not(.pris) .zone'); if (!await c.count()) break; await o.tap(c.first()); await page.waitForTimeout(120); }
  },
  async planter(page, o) {
    const outils = await page.locator('.outil').count();
    if (FAUTES && outils) { await o.tap('.outil[data-outil="2"]'); await o.tap('.coin[data-etat="0"] .zone'); await o.attendreAide(o.lieu + ' planter'); }
    for (;;) {
      const c = page.locator('.coin:not([data-etat="3"])'); if (!await c.count()) break;
      const etat = await c.first().getAttribute('data-etat');
      if (outils) await o.tap('.outil[data-outil="' + etat + '"]');
      await o.tap(c.first().locator('.zone')); await page.waitForTimeout(150);
    }
  },
  async mix(page, o) {
    const plus = async (s, n) => { for (let i = 0; i < n; i++) await o.tap('.source[data-s="' + s + '"] .plus'); };
    const moins = async (s, n) => { for (let i = 0; i < n; i++) await o.tap('.source[data-s="' + s + '"] .moins'); };
    const cls = await page.locator('.mix').getAttribute('class'), eco = await page.locator('.eco').count();
    if (FAUTES) { await o.tap('.lancer'); await o.attendreAide(o.lieu + ' mix vide'); await plus('charbon', 2); await o.tap('.lancer'); await o.attendreAide(o.lieu + ' mix charbon'); await moins('charbon', 2); }
    if (eco) { await plus('eau', 2); await o.tap('.eco'); }
    else if (/jour/.test(cls)) { await plus('soleil', 2); await plus('eau', 1); }
    else { await plus('vent', 3); }
    await o.tap('.lancer'); await page.waitForSelector('.gros.suite'); await o.audit(o.lieu.split(' ')[1] + '-mix-juste'); await page.waitForTimeout(500); await o.tap('.gros.suite');
  }
};

// À 4 ans, on ne lit pas : consigne, objet, erreur, bravo et bouton à toucher doivent être dits, sans couper la phrase d'avant.
async function voix(nav) {
  const ctx = await nav.newContext({ viewport: { width: 1024, height: 768 }, hasTouch: true, isMobile: true, locale: 'fr-FR' });
  await ctx.addInitScript(() => { window.__dit = []; Object.defineProperty(window, 'speechSynthesis', { value: { getVoices: () => [], cancel: () => window.__dit.push('STOP'), speak: u => window.__dit.push(u.text), addEventListener() {} } }); });
  const page = await ctx.newPage(); page.setDefaultTimeout(8000); page.on('pageerror', e => note('voix', e.message));
  const lu = () => page.evaluate(() => { const t = window.__dit; window.__dit = []; return t; });
  const tape = sel => page.locator(sel).first().tap({ force: true });   // sans attendre la fin des animations qui font signe
  const veut = (t, re, quoi) => { if (!t.some(x => re.test(x))) note('voix', quoi + ' (' + t.join(' | ') + ')'); };
  await page.goto(URL0); await page.evaluate(() => localStorage.clear()); await page.reload(); await page.waitForSelector('html.pret');
  await tape('.age[data-age="4"]'); await page.waitForTimeout(600); veut(await lu(), /Touche la case jaune.*numéro 1/, 'la carte ne dit pas où toucher');
  await tape('#jauge .ecoute'); veut(await lu(), /Touche la case jaune/, 'la carte ne se réécoute pas');
  await tape('.mission.suivante'); await page.waitForTimeout(700); veut(await lu(), /Touche la bonne poubelle.*Où va /, 'la consigne ne nomme pas le premier objet');
  for (let k = 0; ; k++) {
    const o = page.locator('.plateau .objet'); if (!await o.count()) break;
    const bac = await o.first().getAttribute('data-bac');
    if (k === 0) {
      await tape('.bac:not([data-bac="' + bac + '"])'); veut(await lu(), /bac/, 'l’erreur n’est pas expliquée');
      if (!await page.locator('.bac.indice').count()) note('voix', 'la bonne poubelle ne fait pas signe');
    }
    await tape('.bac[data-bac="' + bac + '"]'); await page.waitForTimeout(560);
    if (await page.locator('.bac.indice').count()) note('voix', 'l’indice reste allumé après une bonne réponse : il désigne une poubelle fausse pour l’objet suivant');
    const t = await lu(); veut(t, /^Oui, /, 'pas de bravo parlé');
    const i = t.findIndex(x => /^Oui, /.test(x)); if (t.slice(i + 1).includes('STOP')) note('voix', 'le bravo est coupé (' + t.join(' | ') + ')');
  }
  await page.waitForSelector('#fin:not([hidden])'); await page.waitForTimeout(800);
  const t = await lu(); veut(t, /bac du verre.*Touche le cadre jaune.*bouton vert/, 'la fin ne nomme pas les boutons'); if (t.includes('STOP')) note('voix', 'le dernier bravo est coupé');
  await tape('#fin .ecoute'); veut(await lu(), /Mission réussie/, 'la fin ne se réécoute pas');
  await tape('#fin-suite'); await page.waitForTimeout(600); veut(await lu(), /numéro 2/, 'la mission suivante n’est pas annoncée');
  await tape('#btn-son'); if (!(await lu()).includes('STOP')) note('voix', 'couper le son ne fait pas taire la voix');
  await tape('#jauge .ecoute'); if ((await lu()).some(x => x !== 'STOP')) note('voix', 'son coupé, la voix parle encore');
  await ctx.close();
}

(async () => {
  const nav = await chromium.launch();
  if (AGES.includes('4')) { console.log('— la voix à 4 ans'); try { await voix(nav); } catch (e) { note('voix', 'ARRÊT : ' + e.message.split('\n')[0]); } }
  if (process.argv.includes('--voix')) TAILLES.length = 0;
  for (const t of TAILLES) {
    console.log('— ' + t.join('x') + (FAUTES ? ' (avec erreurs)' : ''));
    try { await jouerTaille(nav, t); } catch (e) { note(t.join('x'), 'ARRÊT : ' + e.message.split('\n')[0]); }
  }
  await nav.close();
  console.log(soucis.length ? '\n' + soucis.length + ' souci(s)' : '\nTout est joué jusqu’au bout, sans souci.');
  process.exit(soucis.length ? 1 : 0);
})();
