/* Rejoue « Les gardiens de la planète » en entier, aux six étapes et à plusieurs tailles d'écran, comme un enfant au doigt.
 * Usage (depuis la racine du site, servie en local) :
 *   python3 -m http.server 8123 &
 *   node jeu-gardiens/outils/jouer.js [--captures dossier] [--tailles 1180x820,390x844] [--etapes 0,1,5] [--erreurs] [--url adresse]
 * --erreurs : se trompe exprès une fois par étape pour vérifier que chaque erreur déclenche une aide.
 * Le script s'arrête avec un code 1 s'il trouve un blocage, une erreur console, un débordement ou une cible trop petite. */
const { chromium } = require('playwright');
const fs = require('fs');
const arg = (n, d) => { const i = process.argv.indexOf('--' + n); return i < 0 ? d : (process.argv[i + 1] || true); };
const URL0 = arg('url', 'http://localhost:8123/jeu-gardiens/');
const TAILLES = String(arg('tailles', '1180x820,820x1180,1024x768,844x390,390x844')).split(',').map(t => t.split('x').map(Number));
const ETAPES = String(arg('etapes', '0,1,2,3,4,5')).split(',').map(Number);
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
  document.querySelectorAll('.geste text').forEach(el => { const b = el.getBoundingClientRect(), c = el.ownerSVGElement.getBoundingClientRect(); if (!b.width) return; if (el.textContent.trim() && (b.left < c.left - 1 || b.right > c.right + 1 || b.bottom > c.bottom + 2)) r.push('texte du dessin coupé « ' + el.textContent.trim() + ' »'); if (el.textContent.trim().length > 2 && b.height && b.height < 12) r.push('texte du dessin trop petit (' + Math.round(b.height) + ' px) « ' + el.textContent.trim() + ' »'); });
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

  for (const marche of ETAPES) {
    const age = ['4', '4', '7', '7', '9', '9'][marche], ecrans = 'e' + marche;
    await tap('.age[data-age="' + (age === '9' ? '7' : age) + '"]'); await page.waitForSelector('#carte:not([hidden])'); await page.waitForTimeout(300);
    await tap('.marche[data-e="' + marche + '"]'); if (!await page.locator('.marche.ici[data-e="' + marche + '"]').count()) note(ou(), 'l’étape ' + marche + ' ne s’ouvre pas');
    await audit(ecrans + '-carte-grise');
    const ids = await page.evaluate(m => MISSIONS.ETAPES[m].missions.map(x => x.id), marche);
    for (const id of ids) {
      const lieu = ecrans + '-' + id;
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
    if (await page.evaluate(() => MISSIONS.ORDRE.some(k => !document.body.classList.contains('f-' + k)))) note(ou(), 'étape ' + marche + ' finie, la ville n’est pas toute verte');
    await audit(ecrans + '-carte-verte');
    const fait = await page.evaluate(([a, l]) => l.filter(i => JSON.parse(localStorage.getItem('gardiens-planete')).fait[a][i] >= 1).length, [age, ids]);
    if (fait !== ids.length) note(ou(), 'sauvegarde incomplète, étape ' + marche + ' : ' + fait + '/' + ids.length);
    await tap('#btn-retour'); await page.waitForSelector('#accueil:not([hidden])');
  }
  await ctx.close();
}

// Comment un enfant résout chaque mécanique (la bonne réponse est lue dans la page, comme le ferait un adulte qui sait).
// un doigt qui glisse, en points de l'écran ; il s'arrête un peu avant de se lever, comme un vrai
const DOIGT = async (page, pts, o) => {
  o = o || {}; const cdp = page.__cdp = page.__cdp || await page.context().newCDPSession(page), t = (type, p) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: p ? [{ x: p.x, y: p.y, id: 1 }] : [] });
  await t('touchStart', pts[0]); for (let k = 1; k < pts.length; k++) for (let i = 1; i <= 8; i++) { await t('touchMove', { x: pts[k - 1].x + (pts[k].x - pts[k - 1].x) * i / 8, y: pts[k - 1].y + (pts[k].y - pts[k - 1].y) * i / 8 }); if (o.pas) await page.waitForTimeout(o.pas); }
  await page.waitForTimeout(o.tenir || 90); await t('touchEnd');
};
const LIRE = page => page.evaluate(() => Gardiens.lire()), PT = (page, x, y) => page.evaluate(p => Gardiens.ecran(p[0], p[1]), [x, y]);
const TIRE = async (page, a, b, o) => DOIGT(page, [await PT(page, a[0], a[1]), await PT(page, b[0], b[1])], o);
const SUITE = async (page, o, nom) => { await page.waitForSelector('.gros.suite'); await o.audit(o.lieu.split(' ')[1] + '-' + nom); await page.waitForTimeout(500); await o.tap('.gros.suite'); };
const SANS_AIDE = async (page, o, quoi) => { if (await page.evaluate(() => { const a = document.querySelector('#aide'); return !a.hidden && a.className.startsWith('astuce'); })) note(o.lieu, 'un bon geste donne une aide : ' + quoi); };

const JOUE = {
  async arroser(page, o) {
    const l = await LIRE(page), y = l.ici[1]; let ici = l.ici;
    for (const [i, f] of l.fleurs.entries()) {      // la dernière fleur : on la touche, l'arrosoir y va tout seul
      if (i === l.fleurs.length - 1) { for (let k = 0; k < 4 && (await LIRE(page)).fleurs[i].bu < 1; k++) { const p = await page.locator('.fleur').nth(i).boundingBox(); await page.touchscreen.tap(p.x + p.width / 2, p.y + p.height * 0.9); await page.waitForTimeout(1100); } break; }
      await TIRE(page, ici, [f.x - l.bec, y], { tenir: 1100 }); ici = [f.x - l.bec, y]; if ((await LIRE(page)).fleurs[i].bu < 1) note(o.lieu, 'la fleur ' + (i + 1) + ' n’a pas bu'); if (!i) await o.audit(o.lieu.split(' ')[1] + '-une-fleur');
    }
    if ((await LIRE(page)).fleurs.some(f => f.bu < 1)) note(o.lieu, 'une fleur a encore soif');
  },
  async poser(page, o) {
    const n = (await LIRE(page)).choses.length;
    for (let i = 0; i < n; i++) {
      let c = (await LIRE(page)).choses[i];
      if (FAUTES && c.faux && i < 2) { await TIRE(page, [c.x, c.y], c.faux); await o.attendreAide(o.lieu + ' poser'); const d = (await LIRE(page)).choses[i]; if (d.fait || Math.hypot(d.x - c.x, d.y - c.y) > 1) note(o.lieu, 'une chose mal posée ne revient pas'); if (!i) await o.audit(o.lieu.split(' ')[1] + '-mal-pose'); }
      if (i === 1) { const a = await PT(page, c.x, c.y), b = await PT(page, c.va[0], c.va[1]); await page.touchscreen.tap(a.x, a.y); await page.waitForTimeout(150); if (!i) await o.audit('touche'); await page.touchscreen.tap(b.x, b.y); await page.waitForTimeout(150); }      // toucher l'une, puis l'autre
      else await TIRE(page, [c.x, c.y], c.va);
      if (!(await LIRE(page)).choses[i].fait) note(o.lieu, 'la chose ' + (i + 1) + ' n’est pas posée'); if (i === 1) await o.audit(o.lieu.split(' ')[1] + '-a-moitie');
    }
    if (o.age !== '4') await SUITE(page, o, 'pose');
  },
  async compter(page, o) {
    let l = await LIRE(page); const p = await PT(page, l.papillon[0], l.papillon[1]); await page.touchscreen.tap(p.x, p.y); if (!await page.locator('.papillon.coche').count()) note(o.lieu, 'on ne peut pas marquer un papillon');
    for (let k = 0; k < 3; k++) await TIRE(page, [l.cols[k].x, l.cols[k].y], [l.cols[k].x, FAUTES && k === 1 ? l.cols[k].faux : l.cols[k].va]);
    if (FAUTES) { await o.tap('.gros.valider'); await o.attendreAide(o.lieu + ' compter'); await o.audit(o.lieu.split(' ')[1] + '-mal-compte'); l = await LIRE(page); await TIRE(page, [l.cols[1].x, l.cols[1].y], [l.cols[1].x, l.cols[1].va]); }
    l = await LIRE(page); if (l.val.join() !== l.bons.join()) note(o.lieu, 'les colonnes ne suivent pas le doigt : ' + l.val + ' au lieu de ' + l.bons); await o.tap('.gros.valider');
  },
  async compost(page, o) {
    let l = await LIRE(page); const tas = id => l.tas.find(t => t.id === id), met = async (id, touche) => { const t = tas(id); if (touche) { const p = await PT(page, t.x, t.y); await page.touchscreen.tap(p.x, p.y); await page.waitForTimeout(120); } else await TIRE(page, [t.x, t.y], l.bac); };
    if (FAUTES) { await met('vert'); await o.attendreAide(o.lieu + ' compost : vert au fond'); }
    for (let k = 0; k < 6; k++) { await met(k % 2 ? 'vert' : 'brun', k > 2); const m = await LIRE(page); if (m.pile.length !== k + 1) note(o.lieu, 'la couche ' + (k + 1) + ' n’est pas posée'); if (k < 5) await SANS_AIDE(page, o, 'couche'); if (FAUTES && k === 1) { await met('vert'); await o.attendreAide(o.lieu + ' compost : trop vert'); } if (FAUTES && k === 2) { await met('brun'); await o.attendreAide(o.lieu + ' compost : trop brun'); } if (k === 2) await o.audit(o.lieu.split(' ')[1] + '-trois-couches'); }
    l = await LIRE(page); if (l.phase !== 1) { note(o.lieu, 'la fourche n’arrive pas'); return; } await o.audit(o.lieu.split(' ')[1] + '-fourche');
    const pts = []; for (let a = 0; a <= 26; a++) { const w = -Math.PI / 2 + a * 0.8; pts.push(await PT(page, l.bac[0] + Math.cos(w) * l.ray, l.bac[1] + Math.sin(w) * l.ray)); } await DOIGT(page, pts); await SUITE(page, o, 'terre');
  },
  async filtrer(page, o) {
    const range = async ordre => { for (const [k, id] of ordre.entries()) { const l = await LIRE(page), dans = l.lieu.indexOf(id), b = l.bac.find(x => x.id === id); if (dans === k) continue; await TIRE(page, dans >= 0 ? l.fentes[dans] : [b.x, b.y], l.fentes[k]); } const l = await LIRE(page); if (l.lieu.join() !== ordre.join()) note(o.lieu, 'les couches ne se rangent pas : ' + l.lieu + ' au lieu de ' + ordre); };
    const verse = async () => { const l = await LIRE(page), p = await PT(page, l.cruche[0], l.cruche[1]); await page.touchscreen.tap(p.x, p.y); await page.waitForTimeout(1000); };
    if (FAUTES) { await verse(); await o.attendreAide(o.lieu + ' bouteille vide'); await range(['gravier', 'coton', 'sable']); await verse(); await o.audit(o.lieu.split(' ')[1] + '-verse'); await page.waitForTimeout(700); await o.attendreAide(o.lieu + ' sable sans coton'); await range(['sable', 'coton', 'gravier']); await verse(); await page.waitForTimeout(900); await o.attendreAide(o.lieu + ' sable en haut'); await o.audit(o.lieu.split(' ')[1] + '-bouche'); }
    await range(['gravier', 'sable', 'coton']); await verse(); await SUITE(page, o, 'claire');
  },
  async panneau(page, o) {
    const va = async but => { const l = await LIRE(page), P = a => [l.pivot[0] + Math.cos(a * Math.PI / 180) * l.L, l.pivot[1] + Math.sin(a * Math.PI / 180) * l.L], pts = []; for (let k = 0; k <= 6; k++) { const q = P(l.face + (but - l.face) * k / 6); pts.push(await PT(page, q[0], q[1])); } await DOIGT(page, pts); await page.waitForTimeout(120); };
    if (FAUTES) { const f = (await LIRE(page)).but > 0 ? -70 : 70; for (const d of [0, 14, 0]) await va(f - d); await o.attendreAide(o.lieu + ' panneau'); await o.audit(o.lieu.split(' ')[1] + '-de-travers'); }
    await va((await LIRE(page)).but); await SUITE(page, o, 'face');
  },
  async reserve(page, o) {
    const met = async q => { const l = await LIRE(page); await TIRE(page, [l.x, l.y], [l.x, l[q]]); };
    if (FAUTES) { await met('peu'); await o.tap('.gros.valider'); await o.attendreAide(o.lieu + ' pas assez'); await o.audit(o.lieu.split(' ')[1] + '-pas-assez'); const l = await LIRE(page); if (l.bon < 12) { await met('faux'); await o.tap('.gros.valider'); await o.attendreAide(o.lieu + ' trop'); } }
    await met('va'); const l = await LIRE(page); if (l.mis !== l.bon) note(o.lieu, 'la réserve ne suit pas le doigt : ' + l.mis + ' au lieu de ' + l.bon); await o.tap('.gros.valider'); await SUITE(page, o, 'soir');
  },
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
  await page.waitForTimeout(500); await tape('.mission.suivante'); await page.waitForTimeout(700); veut(await lu(), /Promène l.arrosoir/, 'la première consigne n’est pas dite'); await tape('#btn-retour'); await page.waitForTimeout(700); await lu();
  await tape('.mission[data-id="tri1"]'); await page.waitForTimeout(700); veut(await lu(), /Touche la bonne poubelle.*Où va /, 'la consigne ne nomme pas le premier objet');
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
  await tape('#fin-suite'); await page.waitForTimeout(600); veut(await lu(), /numéro 1/, 'la mission suivante n’est pas annoncée');
  await tape('#btn-son'); if (!(await lu()).includes('STOP')) note('voix', 'couper le son ne fait pas taire la voix');
  await tape('#jauge .ecoute'); if ((await lu()).some(x => x !== 'STOP')) note('voix', 'son coupé, la voix parle encore');
  await ctx.close();
}

(async () => {
  const nav = await chromium.launch();
  if (ETAPES.includes(0)) { console.log('— la voix à 4 ans'); try { await voix(nav); } catch (e) { note('voix', 'ARRÊT : ' + e.message.split('\n')[0]); } }
  if (process.argv.includes('--voix')) TAILLES.length = 0;
  for (const t of TAILLES) {
    console.log('— ' + t.join('x') + (FAUTES ? ' (avec erreurs)' : ''));
    try { await jouerTaille(nav, t); } catch (e) { note(t.join('x'), 'ARRÊT : ' + e.message.split('\n')[0]); }
  }
  await nav.close();
  console.log(soucis.length ? '\n' + soucis.length + ' souci(s)' : '\nTout est joué jusqu’au bout, sans souci.');
  process.exit(soucis.length ? 1 : 0);
})();
