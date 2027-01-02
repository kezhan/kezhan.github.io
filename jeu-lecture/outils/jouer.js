#!/usr/bin/env node
// La fabrique des syllabes : un enfant automatique. Joue TOUT le jeu en touchant l'écran (souris ou vrai toucher),
// aux six marches et aux cinq tailles, vérifie les invariants à chaque écran, puis passe les scénarios d'accident
// (double toucher, deux doigts, sauvegarde abîmée, localStorage interdit, rechargement, mouvement réduit, son coupé,
// pas de voix, voix muette, paquet de cartes absent, tapotage au hasard, variété des tirages).
//
//   node jeu-lecture/outils/jouer.js <urlBase> <dossierCaptures> [options]
//     urlBase            l'adresse où la racine du site est servie, ex. http://127.0.0.1:8202/
//     dossierCaptures    où ranger les PNG (créé au besoin)
//     --lent             joue à la vraie vitesse (sans ?rapide ni animations accélérées) : très long, à limiter avec --tailles/--ages/--etapes
//     --tailles=1180x820,390x844     --marches=0,1,2,3,4,5   --etapes=1,7,12   (pour ne rejouer qu'une partie)
//     --cours=fr         page en anglais (outils-jeux/langues.js jouer) : joue quand même le cours de lecture français ; sans cette option, le cours anglais
//     --sans-scenarios   seulement la grande partie      --scenarios-seuls   seulement les accidents
//     --tout             ne s'arrête pas au premier souci : les liste tous (le code de sortie reste 1)
//     --polices=dossier  dossier contenant baloo.css + ses .woff2, servis à la place de Google Fonts (sinon : police de repli)
//     --paralleles=2     nombre de tailles jouées en même temps
// Sort en code 1 au premier souci (capture SOUCI-*.png dans le dossier), 0 si tout est bon.
'use strict';
const { chromium } = require('playwright');
const fs = require('fs'), path = require('path');

const args = process.argv.slice(2), libres = args.filter(a => !/^--/.test(a));
function opt(nom, defaut) { const a = args.find(x => x === '--' + nom || x.indexOf('--' + nom + '=') === 0); return a ? (a.indexOf('=') > 0 ? a.slice(a.indexOf('=') + 1) : true) : defaut; }
if (libres.length < 2) { console.log('usage : node jouer.js <urlBase> <dossierCaptures> [--lent] [--tailles=…] [--marches=0,5] [--cours=fr] [--etapes=…] [--sans-scenarios] [--scenarios-seuls] [--tout]'); process.exit(2); }
const BASE = libres[0].replace(/\/?$/, '/') + 'jeu-lecture/', DOSSIER = path.resolve(libres[1]);
const LENT = !!opt('lent'), TOUT = !!opt('tout'), POLICES = opt('polices', process.env.JOUER_POLICES || '');
const TAILLES = String(opt('tailles', '1180x820,820x1180,1024x768,844x390,390x844')).split(',').map(t => t.split('x').map(Number));
const MARCHES = String(opt('marches', '0,1,2,3,4,5')).split(',').map(Number), COURS = opt('cours', '');
const ETAPES = opt('etapes') ? String(opt('etapes')).split(',').map(n => n - 1) : null;
const PARALLELES = +opt('paralleles', 2);
const ADRESSE = BASE + (LENT ? '' : '?rapide');
fs.mkdirSync(DOSSIER, { recursive: true });

let soucis = 0;
const rates = {};
async function souci(page, ou, quoi) {
  soucis++; Object.keys(scenarios).forEach(n => { if (ou.indexOf(n) === 0 || ou.split(' ')[0] === n.split(' ')[0]) rates[n] = true; });
  const f = path.join(DOSSIER, 'SOUCI-' + soucis + '-' + ou.replace(/[^a-z0-9]+/gi, '_').slice(0, 60) + '.png');
  try { if (page) await page.screenshot({ path: f }); } catch (e) { /* tant pis */ }
  console.log('SOUCI [' + ou + '] ' + quoi + (page ? '  → ' + f : ''));
  if (!TOUT) process.exit(1);
}

/* ───────── un navigateur d'enfant ───────── */
async function ouvrir(nav, taille, o) {
  o = o || {};
  const ctx = await nav.newContext({ viewport: { width: taille[0], height: taille[1] }, hasTouch: !!o.tactile, reducedMotion: o.calme ? 'reduce' : 'no-preference', locale: 'fr-FR' });
  await ctx.route(u => !/^(127\.0\.0\.1|localhost)$/.test(new URL(u).hostname), r => {
    const u = r.request().url();
    try {
      if (POLICES && /fonts\.googleapis\.com/.test(u)) return r.fulfill({ contentType: 'text/css', body: fs.readFileSync(path.join(POLICES, 'baloo.css')) });
      if (POLICES && /fonts\.gstatic\.com/.test(u)) return r.fulfill({ contentType: 'font/woff2', body: fs.readFileSync(path.join(POLICES, u.split('/').pop())) });
    } catch (e) { /* police absente : repli */ }
    return /\.css|css2/.test(u) ? r.fulfill({ contentType: 'text/css', body: '' }) : r.abort();
  });
  if (o.sansPaquet) await ctx.route('**/cartes/paquet.js', r => r.fulfill({ status: 404, body: 'absent' }));
  if (o.avant) await ctx.addInitScript(o.avant);
  // en mode rapide, le jeu enchaîne en un clin d'œil : ce frein laisse le temps de contrôler et de photographier l'écran de réussite
  await ctx.addInitScript('(function () { window.__touches = []; document.addEventListener("click", function (e) { var t = e.target; window.__touches.push((t.id || (t.closest && t.closest("[id]") || {}).id || t.tagName) + "@" + Math.round(e.clientX) + "," + Math.round(e.clientY)); if (window.__touches.length > 6) window.__touches.shift(); }, true); })();');
  await ctx.addInitScript('(function () { var st = window.setTimeout; window.__frein = 1; window.setTimeout = function (f, ms) { return st(f, (ms || 0) * window.__frein); }; })();');
  const page = await ctx.newPage();
  page.erreurs = [];
  page.on('console', m => { if (m.type() === 'error' && !(o.sansPaquet && /404|Failed to load resource/.test(m.text()))) page.erreurs.push('console : ' + m.text()); });
  page.on('pageerror', e => page.erreurs.push('exception : ' + e.message));
  page.tactile = !!o.tactile; page.nom = o.nom || (taille.join('x'));
  if (!LENT && !o.calme && !o.reel) { page.cdp = await ctx.newCDPSession(page); try { await page.cdp.send('Animation.enable'); await page.cdp.send('Animation.setPlaybackRate', { playbackRate: 5 }); } catch (e) { /* tant pis */ } }
  await page.goto(o.reel ? BASE : ADRESSE, { waitUntil: 'domcontentloaded' });   // reel : à la vraie vitesse, pour les garde-fous qui comptent en millisecondes
  await page.waitForFunction(() => !!window.Fabrique, null, { timeout: 15000 }).catch(() => {});
  if (!(await page.evaluate(() => !!window.Fabrique))) await souci(page, page.nom, 'le jeu ne démarre pas (' + page.erreurs.join(' | ') + ')');
  await page.evaluate(() => document.fonts && document.fonts.ready).catch(() => {});
  return page;
}
async function pasDErreur(page, ou) { if (page.erreurs.length) { const e = page.erreurs.splice(0).join(' | '); await souci(page, ou, e); } }

// toucher comme un enfant : au milieu de la cible, qui doit être visible et pas recouverte
async function toucher(page, sel, ou, o) {
  o = o || {};
  if (/machine|partir|versPlan|suivante|rejouer|maison|\.age|plusHaut|marche/.test(sel) && !o.double) await page.waitForTimeout(LENT ? 450 : 80);   // un enfant ne tape pas dans les 80 ms qui suivent un changement d'écran
  const b = await page.evaluate(async s => {
    const el = document.querySelector(s); if (!el) return null;
    if (el.closest('#machines') || el.closest('.carton')) el.scrollIntoView({ block: 'nearest' });
    // on ne vise pas une cible qui bouge encore (carton qui arrive en grossissant) : on attend qu'elle se pose, comme le ferait un doigt
    const boite = () => { const r = el.getBoundingClientRect(); return [r.left, r.top, r.width, r.height].map(v => Math.round(v * 2)).join(); };
    const enVol = () => document.getAnimations().some(a => { const t = a.effect && a.effect.target, d = a.effect && a.effect.getComputedTiming(); return a.playState === 'running' && d && isFinite(d.endTime) && t && t.contains(el); });
    for (let k = 0, avant = ''; k < 80; k++) { const c = boite(); if (c === avant && !enVol()) break; avant = c; await new Promise(f => requestAnimationFrame(() => setTimeout(f, 30))); }
    const r = el.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, t = document.elementFromPoint(x, y);
    return { x: x, y: y, l: r.width, h: r.height, dessus: !!t && (t === el || el.contains(t)), coupe: !!el.disabled };
  }, sel);
  if (!b) { await souci(page, ou, 'cible introuvable : ' + sel); return false; }
  if (!b.dessus && !o.force) { await souci(page, ou, 'cible recouverte ou hors écran : ' + sel); return false; }
  if (page.tactile) await page.touchscreen.tap(b.x, b.y); else await page.mouse.click(b.x, b.y);
  if (o.double) { await page.waitForTimeout(o.double === true ? 70 : o.double); if (page.tactile) await page.touchscreen.tap(b.x, b.y); else await page.mouse.click(b.x, b.y); }
  return true;
}
function lire(page) {
  return page.evaluate(() => {
    const F = window.Fabrique.etat, e = F.exo, q = s => document.querySelector(s);
    return { fin: !q('#fin').hidden, lecon: !q('#lecon').hidden, ecran: F.ecran, gele: !!F.gele, score: F.score, but: F.but, tour: F.tour || 0, age: F.age, n: F.n, premier: F.premier, essai: F.essai,
      ton: q('#bulle').dataset.ton, texte: q('#texte').textContent, voix: document.body.dataset.voix,
      exo: e && { id: e.id, k: e.k, genre: e.genre || '', n: e.n, rang: e.rang, mot: e.mot || '', ok: e.options ? e.options.findIndex(o => o.ok) : -1, nopt: e.options ? e.options.length : 0,
        valeurs: e.options ? e.options.map(o => typeof o.v === 'string' ? o.v : '') : [], tuiles: e.tuiles, solution: e.solution, bacs: e.cartes && e.cartes.map(c => c.bac), cles: e.bacs ? e.bacs.map(b => b[0]) : ['s', 'z'] } };
  });
}
async function attendre(page, f, arg, ou, ms) {
  try { await page.waitForFunction(f, arg, { timeout: ms || 40000, polling: 40 }); return true; }
  catch (e) { await souci(page, ou, 'attente dépassée : le jeu reste bloqué'); return false; }
}
function animationsFinies(page) {
  return page.evaluate(() => Promise.race([new Promise(r => setTimeout(r, 2500)), Promise.all(document.getAnimations().filter(a => {
    const t = a.effect && a.effect.target; if (!t || !t.closest || !t.closest('#atelier, .voile, #progres')) return false;
    return a.effect.getComputedTiming().iterations !== Infinity;
  }).map(a => a.finished.catch(() => {})))]));
}

/* ───────── les invariants d'un écran : rien ne déborde, rien n'est coupé, tout se touche ───────── */
async function invariants(page, ou) {
  const pbs = await page.evaluate(() => {
    const W = innerWidth, H = innerHeight, out = [], de = document.documentElement;
    if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1 || document.body.scrollWidth > W + 1) out.push('le document déborde : ' + de.scrollWidth + 'x' + de.scrollHeight + ' pour ' + W + 'x' + H);
    const dlg = ['#lecon', '#fin'].map(s => document.querySelector(s)).find(d => d && !d.hidden);
    const zones = dlg ? [dlg] : [document.querySelector('#' + document.body.dataset.ecran), document.querySelector('#barre')];
    const visible = el => {
      if (el.closest('[hidden]')) return false;
      for (let e = el; e && e.nodeType === 1; e = e.parentElement) { const s = getComputedStyle(e); if (s.display === 'none' || s.visibility === 'hidden' || +s.opacity < 0.05) return false; }
      const r = el.getBoundingClientRect(); return r.width > 0.5 && r.height > 0.5;
    };
    const nom = el => (el.id ? '#' + el.id : el.tagName.toLowerCase() + (typeof el.className === 'string' && el.className ? '.' + el.className.trim().split(/\s+/).join('.') : '')) + ' « ' + (el.textContent || '').trim().slice(0, 24) + ' »';
    const dim = r => Math.round(r.left) + ',' + Math.round(r.top) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height);
    const dansVue = r => r.left >= -1 && r.top >= -1 && r.right <= W + 1 && r.bottom <= H + 1;
    // une caisse encore en train d'arriver sur le tapis part du bord de l'écran : on ne la juge qu'une fois posée
    const mobiles = document.getAnimations().filter(a => { const d = a.effect && a.effect.getComputedTiming(); return a.playState === 'running' && d && isFinite(d.endTime) && a.effect.target; }).map(a => a.effect.target);
    const enVol = el => mobiles.some(t => t.contains(el));
    const liste = document.querySelector('#machines'), lr = liste.getBoundingClientRect();
    const horsListe = (el, r) => el.closest('#machines') && (r.bottom > lr.bottom + 1 || r.top < lr.top - 1);
    const carton = dlg && dlg.querySelector('.carton');
    if (carton && carton.scrollHeight > carton.clientHeight + 1) out.push('le carton défile : ' + carton.scrollHeight + ' pour ' + carton.clientHeight);
    zones.forEach(z => {
      z.querySelectorAll('button, a').forEach(el => {
        if (!visible(el)) return;
        const r = el.getBoundingClientRect(); if (horsListe(el, r)) return;
        if (r.width < 43.5 || r.height < 43.5) out.push('cible de moins de 44 px : ' + nom(el) + ' ' + dim(r));
        if (!dansVue(r) && !enVol(el)) out.push('cible hors écran : ' + nom(el) + ' ' + dim(r));
      });
      z.querySelectorAll('#texte, #bulle, #etiquette, #vitrine *, .casier, .caisse, .caisse *, #ecrous, .carte, .carte *, .machine, .machine span, .carton > *, .choix > *, h1, h2, .sur, .histoire, .age span, #sansVoix, #progres, #progres li, #consigne, #poste, #tapis, #rivette').forEach(el => {
        if (!visible(el)) return;
        const r = el.getBoundingClientRect(); if (horsListe(el, r)) return;
        if (!dansVue(r)) { if (!enVol(el)) out.push('hors écran : ' + nom(el) + ' ' + dim(r)); return; }
        const s = getComputedStyle(el);
        if (s.display !== 'inline' && !(el instanceof SVGElement) && !el.classList.contains('v-mot') && el.scrollWidth > el.clientWidth + 1 && (s.overflowX !== 'visible' || s.whiteSpace === 'nowrap') && el.id !== 'machines') out.push('texte coupé en largeur : ' + nom(el) + ' ' + el.scrollWidth + ' > ' + el.clientWidth);
        for (let p = el.parentElement; p && p !== document.body; p = p.parentElement) {
          const ps = getComputedStyle(p); if (ps.overflowX === 'visible' && ps.overflowY === 'visible') continue;
          if (p.id === 'machines' || p.classList.contains('carton')) break;
          if (el instanceof SVGElement && el.ownerSVGElement) break;   // l'intérieur d'un dessin : c'est le cadre du dessin qui compte
          const pr = p.getBoundingClientRect();
          if (r.left < pr.left - 2 || r.right > pr.right + 2 || r.top < pr.top - 2 || r.bottom > pr.bottom + 2) { out.push('coupé par ' + nom(p).split(' ')[0] + ' : ' + nom(el) + ' ' + dim(r) + ' dans ' + dim(pr)); break; }
        }
      });
    });
    if (!dlg && document.body.dataset.ecran === 'atelier') {
      const R = s => { const e = document.querySelector(s); return e && visible(e) ? e.getBoundingClientRect() : null; };
      const croise = (a, b) => a && b && Math.min(a.right, b.right) - Math.max(a.left, b.left) > 2 && Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top) > 2;
      const poste = R('#poste'), consigne = R('#consigne');
      if (croise(poste, consigne)) out.push('la consigne recouvre la machine');
      const cs = [...document.querySelectorAll('#caisses .caisse, #caisses .action, #tambour, #ecrous, .carte, #casiers:not(.soude) .casier, .ecoute')].filter(visible).filter(el => !enVol(el));
      cs.forEach((a, i) => {
        const ra = a.getBoundingClientRect();
        if (a.closest('#caisses') && croise(ra, poste)) out.push('une caisse recouvre la machine : ' + nom(a));
        if (croise(ra, consigne)) out.push('recouvre la consigne : ' + nom(a));
        cs.slice(i + 1).forEach(b => { if (!a.contains(b) && !b.contains(a) && croise(ra, b.getBoundingClientRect())) out.push('deux éléments se chevauchent : ' + nom(a) + ' / ' + nom(b)); });
      });
      const barre = [...document.querySelectorAll('#barre > *')].filter(visible).map(e => e.getBoundingClientRect());
      if (barre.some(b => croise(b, consigne))) out.push('la barre recouvre la consigne');
      // sans voix, tout ce qu'il faut pour répondre doit être écrit ou dessiné
      const F = window.Fabrique.etat, v = document.querySelector('#vitrine');
      if (F.exo && document.body.dataset.voix === 'non' && !v.classList.contains('fin')) {
        const appui = [...v.querySelectorAll('.v-image svg, .repli, .legende, .v-mot, .v-phrase, .v-recit, .pancarte, .indice, .carte')].filter(visible);
        if (!appui.length) out.push('sans voix, la vitrine ne montre rien pour répondre (' + F.exo.id + ')');
        if (!document.querySelector('#texte').textContent.trim()) out.push('sans voix, la bulle est vide');
      }
    }
    return out;
  });
  for (const p of pbs) await souci(page, ou, p);
  await pasDErreur(page, ou);
}

/* ───────── répondre ───────── */
async function repondre(page, e, juste, ou) {
  if (e.k === 'choix') {
    let i = e.ok; if (!juste) i = (e.ok + 1) % e.nopt;
    await toucher(page, '[data-opt="' + i + '"]', ou);
  } else if (e.k === 'muette') {
    await toucher(page, '[data-lettre="' + (juste ? e.rang : (e.rang + 1) % e.mot.length) + '"]', ou);
  } else if (e.k === 'compte') {
    const n = juste ? e.n : e.n + 1;
    for (let i = 0; i < n; i++) { await toucher(page, '#tambour', ou); await page.waitForTimeout(LENT ? 350 : 40); }
    await toucher(page, '#ok', ou);
  } else if (e.k === 'assemble') {
    const pris = [], ordre = e.solution.map(s => { const i = e.tuiles.findIndex((t, j) => t === s && pris.indexOf(j) < 0); pris.push(i); return i; });
    if (!juste) { const libre = e.tuiles.findIndex((t, j) => pris.indexOf(j) < 0); if (libre >= 0) ordre[ordre.length - 1] = libre; else ordre.push(ordre.shift()); }
    const posees = await page.evaluate(() => window.Fabrique.etat.places.slice());
    for (let k = 0; k < ordre.length; k++) { if (posees[k] >= 0) continue; await toucher(page, '[data-tuile="' + ordre[k] + '"]', ou); await page.waitForTimeout(LENT ? 400 : 50); }
  } else if (e.k === 'tri') {
    for (let k = 0; k < e.bacs.length; k++) {
      const deja = await page.evaluate(k => document.querySelector('[data-carte="' + k + '"]').classList.contains('juste'), k); if (deja) continue;
      const b = juste || k > 0 ? e.bacs[k] : e.cles[1 - e.cles.indexOf(e.bacs[k])];
      await toucher(page, '[data-carte="' + k + '"] [data-bac="' + b + '"]', ou);
    }
    await toucher(page, '#ok', ou);
  }
}
const pret = t => { const F = window.Fabrique.etat, q = s => document.querySelector(s); return !q('#fin').hidden || !q('#lecon').hidden || (!!F.exo && !F.gele && (F.tour || 0) > t); };
const degele = () => { const F = window.Fabrique.etat, q = s => document.querySelector(s); return !q('#fin').hidden || !q('#lecon').hidden || !F.gele; };

// une machine se désigne par sa marche (m0 … m5) et son rang, ou par sa série de sauvegarde (4, 7, 9) et son rang dans cette série : on va sur la bonne marche, et on rend le rang
function lieu(page, age, n) {
  return page.evaluate(([a, k]) => {
    if (/^m/.test(a)) return [+String(a).slice(1), k];
    const e = window.Lecture.ETAPES[a][k]; let r = null;
    window.Fabrique.MARCHES.forEach((m, i) => { if (!r && m.indexOf(e) >= 0) r = [i, m.indexOf(e)]; });
    return r;
  }, [age, n]);
}
async function aller(page, age, n, ou, toujours) {
  const l = await lieu(page, age, n), ici = await page.evaluate(() => window.Fabrique.etat.marche);
  if (toujours || ici !== l[0]) { await toucher(page, '.marche[data-m="' + l[0] + '"]', ou + ' marche'); await page.waitForTimeout(LENT ? 500 : 450); }
  return l[1];
}
// joue une machine jusqu'à sa fête ; rend la liste des exercices vus
async function jouerMachine(page, age, n, o) {
  o = o || {};
  if (!o.dejaOuverte) n = await aller(page, age, n, page.nom);
  const ou = page.nom + ' ' + age + ' machine ' + (n + 1), cap = o.captures ? (nom => page.screenshot({ path: path.join(o.captures, 'a' + age + '-m' + String(n + 1).padStart(2, '0') + '-' + nom + '.png') })) : (() => Promise.resolve());
  const vus = [], genres = {}; let fautes = 0, tour = (await lire(page)).tour, dernierRate = false, tours = 0;
  if (!o.dejaOuverte) {
    await toucher(page, '.machine[data-etape="' + n + '"]', ou + ' plan');
    if (!(await attendre(page, () => !document.querySelector('#lecon').hidden, null, ou + ' leçon'))) return vus;
    await animationsFinies(page); await invariants(page, ou + ' leçon'); await cap('1-lecon');
  }
  await toucher(page, '#partir', ou + ' leçon');
  if (!(await attendre(page, () => document.querySelector('#lecon').hidden, null, ou + ' : « C’est parti » ne lance pas la machine'))) { console.log('      derniers touchers reçus par la page : ' + (await page.evaluate(() => window.__touches.join(' | ')))); return vus; }
  for (;;) {
    if (++tours > 80) { await souci(page, ou, 'plus de 80 pièces : la machine ne finit jamais'); break; }
    if (!(await attendre(page, pret, tour, ou))) break;
    let s = await lire(page);
    if (s.fin) break;
    if (s.lecon) { await souci(page, ou, 'surchauffe inattendue'); await toucher(page, '#partir', ou); tour = s.tour; continue; }
    const e = s.exo, sorte = e.id.split('-')[0] + (e.genre ? '-' + e.genre : ''); tour = s.tour;
    await animationsFinies(page);
    await invariants(page, ou + ' ' + e.id);
    if (s.ton !== 'consigne' || s.texte.trim().length < 8) await souci(page, ou + ' ' + e.id, 'pas de consigne écrite : « ' + s.texte + ' »');
    vus.push({ id: e.id, ok: e.ok, nopt: e.nopt, valeurs: e.valeurs, premier: s.premier });
    const nouveau = !genres[sorte]; genres[sorte] = 1;
    if (nouveau) await cap('2-' + sorte + '-a-consigne');
    // une erreur exprès sur la première pièce de chaque sorte : l'aide doit expliquer
    if (nouveau && !o.sansFaute && fautes < 2 && !dernierRate) {
      fautes++;
      await repondre(page, e, false, ou + ' ' + e.id + ' (faute exprès)');
      if (!(await attendre(page, () => document.querySelector('#bulle').dataset.ton === 'aide', null, ou + ' ' + e.id + ' aide'))) break;
      const a = await lire(page);
      if (a.texte.trim().length < 25 || a.texte === s.texte) await souci(page, ou + ' ' + e.id, 'l’aide n’explique rien : « ' + a.texte + ' »');
      if (/undefined|NaN|\[|\]|\{|\}/.test(a.texte)) await souci(page, ou + ' ' + e.id, 'aide mal formée : « ' + a.texte + ' »');
      if (/ [!?:;»]|« /.test(a.texte)) await souci(page, ou + ' ' + e.id, 'espace sécable dans l’aide : « ' + a.texte + ' »');
      await attendre(page, degele, null, ou + ' ' + e.id + ' dégel'); await animationsFinies(page);
      await invariants(page, ou + ' ' + e.id + ' aide'); await cap('2-' + sorte + '-b-aide');
      if (e.k === 'muette' || (e.k === 'assemble' && e.genre !== 'lettre')) {   // la deuxième aide, plus précise
        await repondre(page, e, false, ou + ' ' + e.id + ' (2e faute)');
        await page.waitForTimeout(LENT ? 900 : 150); await attendre(page, degele, null, ou + ' ' + e.id + ' dégel 2');
        const a2 = await lire(page);
        if (a2.texte === a.texte) await souci(page, ou + ' ' + e.id, 'la deuxième aide répète la première');
        await animationsFinies(page); await invariants(page, ou + ' ' + e.id + ' aide 2'); await cap('2-' + sorte + '-c-aide2');
      }
      dernierRate = true;
    } else dernierRate = false;
    if (/ [!?:;»]|« /.test(s.texte)) await souci(page, ou + ' ' + e.id, 'espace sécable dans la consigne : « ' + s.texte + ' »');
    if (nouveau && !LENT) await page.evaluate(() => { window.__frein = 6; });
    await repondre(page, e, true, ou + ' ' + e.id);
    if (!(await attendre(page, t => document.querySelector('#bulle').dataset.ton === 'bravo' || !document.querySelector('#fin').hidden || (window.Fabrique.etat.tour || 0) > t, tour, ou + ' ' + e.id + ' : la bonne réponse n’est pas acceptée'))) break;
    if (nouveau) {
      await animationsFinies(page); const r = await lire(page);
      if (!r.fin && r.tour === tour) { await invariants(page, ou + ' ' + e.id + ' réussite'); await cap('2-' + sorte + '-d-reussi'); }
      await page.evaluate(() => { window.__frein = 1; });
    }
  }
  const f = await lire(page);
  if (!f.fin) { await souci(page, ou, 'la fête de fin n’arrive pas'); return vus; }
  await page.waitForTimeout(LENT ? 500 : 120); await cap('3-fete');
  await animationsFinies(page); await invariants(page, ou + ' fin'); await cap('3-fin');
  const m = await page.evaluate(() => { try { return JSON.parse(localStorage.getItem('fabrique-syllabes')); } catch (e) { return 'interdit'; } });
  const memo = await page.evaluate(([a, k]) => { const e = window.Fabrique.MARCHES[window.Fabrique.etat.marche][k]; return [e.serie, e.memo]; }, [age, n]);   // la case de la machine dans la sauvegarde
  if (m !== 'interdit' && !(m && m.fait && m.fait[memo[0]] && m.fait[memo[0]][memo[1]])) await souci(page, ou, 'la réussite n’est pas gardée en mémoire');
  const txt = await page.evaluate(() => document.querySelector('#fin .carton').innerText);
  if (/ [!?:;»]|« /.test(txt)) await souci(page, ou, 'espace sécable sur le carton de fin : ' + JSON.stringify(txt));
  return vus;
}

/* ───────── la grande partie : tout le jeu, à une taille ───────── */
async function grandePartie(nav, taille, i) {
  const nomT = taille.join('x'), dossier = path.join(DOSSIER, nomT); fs.mkdirSync(dossier, { recursive: true });
  const page = await ouvrir(nav, taille, { tactile: i % 2 === 1 || taille[0] < 900 });
  const t0 = Date.now();
  await invariants(page, nomT + ' accueil'); await page.screenshot({ path: path.join(dossier, 'accueil.png') });
  for (const m of MARCHES) {
    const age = 'm' + m;
    await page.evaluate(c => { try { if (c) localStorage.setItem('fabrique-syllabes', JSON.stringify({ cours: c })); else localStorage.removeItem('fabrique-syllabes'); } catch (e) { /* rien */ } }, COURS);
    await page.goto(ADRESSE, { waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => !!window.Fabrique);
    await toucher(page, '.age[data-age="' + (m ? 7 : 4) + '"]', nomT + ' accueil');
    await attendre(page, () => !document.querySelector('#plan').hidden, null, nomT + ' plan');
    if ((await page.evaluate(() => window.Fabrique.etat.marche)) !== (m ? 1 : 0)) await souci(page, nomT, 'sans joueur, une porte ouvre sur la mauvaise marche');
    await aller(page, age, 0, nomT, m > 0);
    await page.waitForTimeout(150); await invariants(page, nomT + ' plan ' + age); await page.screenshot({ path: path.join(dossier, 'a' + age + '-plan-debut.png') });
    const nb = await page.evaluate(() => document.querySelectorAll('.machine').length), liste = ETAPES ? ETAPES.filter(k => k < nb) : Array.from({ length: nb }, (x, k) => k);
    for (let k = 0; k < liste.length; k++) {
      const n = liste[k], suite = k > 0 && liste[k - 1] === n - 1;
      await jouerMachine(page, age, n, { captures: dossier, dejaOuverte: false, parSuite: suite });
      const derniere = n === nb - 1;
      if (derniere) {
        const titre = await page.evaluate(() => document.querySelector('#finTitre').textContent);
        if (!ETAPES && !/Toute la fabrique tourne|The whole factory is running/.test(titre)) await souci(page, nomT + ' ' + age, 'pas de grand bravo à la dernière machine : ' + titre);
      }
      if (derniere && !ETAPES) {      // à la fin d'une marche, on propose celle d'au-dessus
        if ((await page.evaluate(() => !document.querySelector('#plusHaut').hidden)) !== m < 5) await souci(page, nomT + ' ' + age, 'le bouton « étape suivante » ' + (m < 5 ? 'manque' : 'mène nulle part'));
        if (m < 5) { await toucher(page, '#plusHaut', nomT + ' fin'); await page.waitForTimeout(450); if ((await page.evaluate(() => window.Fabrique.etat.marche)) !== m + 1) await souci(page, nomT, '« étape suivante » ne monte pas d’une marche'); await invariants(page, nomT + ' marche du dessus'); await aller(page, age, 0, nomT); continue; }
      }
      await toucher(page, '#versPlan', nomT + ' fin');
      await attendre(page, () => document.querySelector('#fin').hidden && !document.querySelector('#plan').hidden, null, nomT + ' retour au plan');
    }
    await page.waitForTimeout(150); await invariants(page, nomT + ' plan fini ' + age); await page.screenshot({ path: path.join(dossier, 'a' + age + '-plan-fin.png') });
    if (!ETAPES) { const faites = await page.evaluate(() => document.querySelectorAll('.machine.faite').length); if (faites !== nb) await souci(page, nomT + ' ' + age, faites + ' machines étoilées sur ' + nb); }
    // « machine suivante » : la leçon d'après s'ouvre toute seule
    if (!ETAPES) {
      await jouerMachine(page, age, 0, { sansFaute: true });
      await toucher(page, '#suivante', nomT + ' fin'); await attendre(page, () => !document.querySelector('#lecon').hidden && document.querySelector('#fin').hidden, null, nomT + ' machine suivante');
      if ((await lire(page)).n !== 1) await souci(page, nomT, '« machine suivante » n’ouvre pas la machine 2');
      await jouerMachine(page, age, 1, { sansFaute: true, dejaOuverte: true });
      await toucher(page, '#rejouer', nomT + ' rejouer'); await attendre(page, () => document.querySelector('#fin').hidden && !!window.Fabrique.etat.exo, null, nomT + ' rejouer');
      await toucher(page, '#maison', nomT + ' maison'); await attendre(page, () => !document.querySelector('#plan').hidden, null, nomT + ' maison → plan');
    }
    await toucher(page, '#maison', nomT + ' maison'); await attendre(page, () => !document.querySelector('#accueil').hidden, null, nomT + ' maison → accueil');
  }
  await pasDErreur(page, nomT);
  console.log('ok  ' + nomT + (page.tactile ? ' (toucher)' : ' (souris)') + ' : tout le jeu joué, marches ' + MARCHES.join(', ') + ', en ' + Math.round((Date.now() - t0) / 1000) + ' s');
  await page.context().close();
}

/* ───────── les accidents ───────── */
const T = [1180, 820];
async function versMachine(page, age, n, ou) {
  await toucher(page, '.age[data-age="' + age + '"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou);
  await page.waitForTimeout(LENT ? 500 : 450); n = await aller(page, age, n, ou);
  await toucher(page, '.machine[data-etape="' + n + '"]', ou); await attendre(page, () => !document.querySelector('#lecon').hidden, null, ou);
  await page.waitForTimeout(LENT ? 500 : 450);
}
const scenarios = {
  async 'double toucher'(nav) {
    const page = await ouvrir(nav, T, { tactile: true, nom: 'double toucher', reel: true }), ou = 'double toucher';
    await toucher(page, '.age[data-age="4"]', ou, { double: true }); await page.waitForTimeout(400);
    let s = await lire(page);
    if (s.ecran !== 'plan' || s.lecon) await souci(page, ou, 'deux tapes sur l’âge ouvrent autre chose que le plan (écran ' + s.ecran + ', leçon ' + s.lecon + ')');
    await page.waitForTimeout(300);
    await toucher(page, '.machine[data-etape="0"]', ou, { double: true }); await page.waitForTimeout(400);
    s = await lire(page);
    if (!s.lecon || s.ecran !== 'plan') await souci(page, ou, 'deux tapes sur une machine sautent la leçon (écran ' + s.ecran + ')');
    await page.waitForTimeout(300);
    await toucher(page, '#partir', ou, { double: true });
    await attendre(page, pret, 0, ou); await animationsFinies(page);
    s = await lire(page);
    await toucher(page, '[data-opt="' + s.exo.ok + '"]', ou, { double: 60 });
    await page.waitForTimeout(200);
    let s2 = await lire(page);
    if (s2.score !== 1) await souci(page, ou, 'deux tapes sur la bonne caisse : score ' + s2.score + ' au lieu de 1');
    // jusqu'à la fête, puis deux tapes sur « machine suivante »
    for (let g = 0; g < 40; g++) {
      await attendre(page, pret, s2.tour, ou); s2 = await lire(page); if (s2.fin) break;
      await animationsFinies(page); await toucher(page, '[data-opt="' + s2.exo.ok + '"]', ou, { double: 60 });
      await attendre(page, () => document.querySelector('#bulle').dataset.ton === 'bravo' || !document.querySelector('#fin').hidden, null, ou);
    }
    s2 = await lire(page);
    if (!s2.fin || s2.score !== s2.but || s2.but !== 6) await souci(page, ou, 'fin inattendue après doubles tapes : score ' + s2.score + '/' + s2.but);
    await page.waitForTimeout(900);
    await toucher(page, '#suivante', ou, { double: true }); await page.waitForTimeout(500);
    s2 = await lire(page);
    if (!s2.lecon || s2.ecran !== 'plan' || s2.n !== 1) await souci(page, ou, 'deux tapes sur « machine suivante » sautent la leçon (écran ' + s2.ecran + ', machine ' + (s2.n + 1) + ')');
    // la dernière bonne réponse tapée deux fois ne doit pas déclencher un bouton du carton de fin
    // (la deuxième machine se joue au tambour, sans caisses : on la répare, et l'épreuve se fait sur la troisième)
    await page.waitForTimeout(400); await toucher(page, '#partir', ou);
    let t = 0;
    for (let g = 0; g < 40; g++) {
      await attendre(page, pret, t, ou); s2 = await lire(page); if (s2.fin) break; t = s2.tour;
      await animationsFinies(page); await repondre(page, s2.exo, true, ou);
    }
    await page.waitForTimeout(900); await toucher(page, '#suivante', ou); await page.waitForTimeout(500);
    s2 = await lire(page); if (!s2.lecon || s2.n !== 2 || s2.fin) await souci(page, ou, 'la troisième machine ne s’ouvre pas');
    await toucher(page, '#partir', ou);
    t = 0;
    for (let g = 0; g < 40; g++) {
      await attendre(page, pret, t, ou); s2 = await lire(page); if (s2.fin) break; t = s2.tour;
      await animationsFinies(page); await toucher(page, '[data-opt="' + s2.exo.ok + '"]', ou, { double: 60 });
      await attendre(page, () => document.querySelector('#bulle').dataset.ton === 'bravo' || !document.querySelector('#fin').hidden, null, ou);
      // l'enfant continue de tapoter au même endroit pendant que Rivette parle
      for (let x = 0; x < 6; x++) { await toucher(page, '#poste', ou, { force: true }); await page.waitForTimeout(40); }
    }
    await page.waitForTimeout(300); s2 = await lire(page);
    if (!s2.fin) await souci(page, ou, 'le carton de fin a disparu sous les tapes');
    await pasDErreur(page, ou); await page.context().close();
  },
  async 'deux doigts'(nav) {
    const page = await ouvrir(nav, T, { tactile: true, nom: 'deux doigts' }), ou = 'deux doigts';
    await versMachine(page, 4, 0, ou); await toucher(page, '#partir', ou); await attendre(page, pret, 0, ou); await animationsFinies(page);
    const cdp = page.cdp || await page.context().newCDPSession(page);
    const milieu = sel => page.evaluate(s => { const r = document.querySelector(s).getBoundingClientRect(); return { x: Math.round(r.left + r.width / 2), y: Math.round(r.top + r.height / 2) }; }, sel);
    async function deuxDoigts(a, b) {
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }, { x: b.x, y: b.y, id: 2 }] });
      await page.waitForTimeout(40);
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
      await page.waitForTimeout(250);
    }
    let s = await lire(page);
    await deuxDoigts(await milieu('[data-opt="' + s.exo.ok + '"]'), await milieu('[data-opt="' + (s.exo.ok + 1) % s.exo.nopt + '"]'));
    let s2 = await lire(page);
    const bons = await page.evaluate(() => document.querySelectorAll('.caisse.bon').length), faux = await page.evaluate(() => document.querySelectorAll('.caisse.non').length);
    if (bons + faux > 1) await souci(page, ou, 'deux doigts : deux réponses comptées à la fois (' + bons + ' bonne, ' + faux + ' fausse)');
    if (s2.score > 1) await souci(page, ou, 'deux doigts : score ' + s2.score);
    // deux doigts sur deux lettres à souder (machine 8) : au plus une caisse par casier, pas de plantage
    await page.evaluate(() => { const F = window.Fabrique; for (let k = 0; k < 12; k++) F.mem.fait[4][k] = true; });
    await toucher(page, '#maison', ou); await page.waitForTimeout(450);
    await toucher(page, '.machine[data-etape="' + (await aller(page, 4, 7, ou)) + '"]', ou); await attendre(page, () => !document.querySelector('#lecon').hidden, null, ou); await page.waitForTimeout(450);
    await toucher(page, '#partir', ou); await attendre(page, pret, s2.tour, ou); await animationsFinies(page);
    await deuxDoigts(await milieu('[data-tuile="0"]'), await milieu('[data-tuile="1"]'));
    const places = await page.evaluate(() => window.Fabrique.etat.places.slice());
    if (places[0] >= 0 && places[0] === places[1]) await souci(page, ou, 'la même caisse posée deux fois');
    // un glisser du doigt à travers les caisses ne doit rien casser
    const a = await milieu('#caisses'), b = await milieu('#poste');
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }] });
    for (let k = 1; k <= 6; k++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: Math.round(a.x + (b.x - a.x) * k / 6), y: Math.round(a.y + (b.y - a.y) * k / 6), id: 1 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await page.waitForTimeout(200);
    const d = await page.evaluate(() => ({ x: scrollX, y: scrollY, l: document.documentElement.scrollWidth, v: window.visualViewport ? window.visualViewport.scale : 1 }));
    if (d.x || d.y || d.v !== 1) await souci(page, ou, 'la page a bougé ou zoomé sous le doigt');
    await invariants(page, ou); await page.context().close();
  },
  async 'sauvegarde abîmée'(nav) {
    const valeurs = ['{', 'null', '[]', '"bonjour"', '12', '{"fait":{"4":"oui","7":5}}', '{"son":"x","fait":{"4":[1,1,1],"7":[]},"vus":{"4-0":7,"4-1":"abc"}}',
      '{"fait":{"4":{"length":99999999},"7":[]},"vus":[]}', '{"fait":{"4":[true,null,"x",{},-1,1e99],"7":[false]},"vus":{"4-0":[1,2,null,{"a":1}]},"son":0}', '{"son":true,"fait":{"4":[],"7":[]},"vus":null}'];
    for (const v of valeurs) {
      const ou = 'sauvegarde abîmée ' + v.slice(0, 30);
      const page = await ouvrir(nav, T, { nom: ou, avant: 'try { localStorage.setItem("fabrique-syllabes", ' + JSON.stringify(v) + '); } catch (e) {}' });
      await toucher(page, '.age[data-age="4"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(450);
      const etatPlan = await page.evaluate(() => ({ ouvertes: document.querySelectorAll('.machine:not([disabled])').length, faites: document.querySelectorAll('.machine.faite').length }));
      if (etatPlan.ouvertes < 1) await souci(page, ou, 'aucune machine ouverte');
      if (/oui|length|"x"/.test(v) && etatPlan.faites > 3) await souci(page, ou, 'une sauvegarde absurde débloque ' + etatPlan.faites + ' machines');
      await invariants(page, ou + ' plan');
      await jouerMachine(page, 4, 0, { sansFaute: true });
      const m = await page.evaluate(() => { try { return JSON.parse(localStorage.getItem('fabrique-syllabes')); } catch (e) { return null; } });
      if (!m || !Array.isArray(m.fait[4]) || !Array.isArray(m.fait[7]) || m.fait[4][0] !== true || typeof m.son !== 'boolean' || !m.vus || Array.isArray(m.vus)) await souci(page, ou, 'la sauvegarde n’est pas réparée : ' + JSON.stringify(m).slice(0, 200));
      await pasDErreur(page, ou); await page.context().close();
    }
  },
  async 'localStorage interdit'(nav) {
    for (const mode of ['methodes', 'objet']) {
      const ou = 'localStorage interdit (' + mode + ')';
      const avant = mode === 'methodes' ? 'Storage.prototype.getItem = Storage.prototype.setItem = Storage.prototype.removeItem = function () { throw new DOMException("interdit", "SecurityError"); };'
        : 'Object.defineProperty(window, "localStorage", { get: function () { throw new DOMException("interdit", "SecurityError"); } });';
      const page = await ouvrir(nav, T, { nom: ou, avant: avant });
      await toucher(page, '.age[data-age="7"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(450);
      await jouerMachine(page, 7, 0, { sansFaute: true });
      await toucher(page, '#son', ou, { force: true }); await page.waitForTimeout(100);
      await toucher(page, '#versPlan', ou); await page.waitForTimeout(450);
      if ((await page.evaluate(() => document.querySelectorAll('.machine.faite').length)) !== 1) await souci(page, ou, 'sans mémoire, la machine réussie n’est pas étoilée pendant la partie');
      await pasDErreur(page, ou); await page.context().close();
    }
  },
  async 'retour et rechargement'(nav) {
    const page = await ouvrir(nav, T, { nom: 'rechargement' }), ou = 'retour et rechargement';
    const href = await page.evaluate(() => document.querySelector('#retour').getAttribute('href'));
    if (href !== '../jeux/') await souci(page, ou, 'le lien retour a changé : ' + href);
    await versMachine(page, 7, 0, ou); await toucher(page, '#partir', ou); await attendre(page, pret, 0, ou); await animationsFinies(page);
    let s = await lire(page); await repondre(page, s.exo, true, ou);
    await page.reload({ waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => !!window.Fabrique);
    await page.waitForTimeout(300); await invariants(page, ou + ' après rechargement');
    s = await lire(page); if (s.ecran !== 'accueil' && s.ecran !== 'plan') await souci(page, ou, 'après rechargement : écran ' + s.ecran);
    if (s.ecran === 'accueil') { await toucher(page, '.age[data-age="7"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); }
    await page.waitForTimeout(450);
    await toucher(page, '.machine[data-etape="0"]', ou); await attendre(page, () => !document.querySelector('#lecon').hidden, null, ou); await page.waitForTimeout(450);
    await toucher(page, '#partir', ou); await attendre(page, pret, 0, ou);
    // la maison en pleine réponse, pendant que Rivette parle, puis on revient : rien ne doit traîner
    s = await lire(page); await animationsFinies(page); await repondre(page, s.exo, false, ou);
    await toucher(page, '#maison', ou); await page.waitForTimeout(500);
    s = await lire(page); if (s.ecran !== 'plan') await souci(page, ou, 'la maison ne ramène pas au plan');
    await page.waitForTimeout(LENT ? 6000 : 900);
    s = await lire(page); if (s.ecran !== 'plan' || s.fin || s.lecon) await souci(page, ou, 'une minuterie de l’atelier a continué après le retour au plan');
    await toucher(page, '.machine[data-etape="0"]', ou); await attendre(page, () => !document.querySelector('#lecon').hidden, null, ou); await page.waitForTimeout(450);
    await toucher(page, '#partir', ou); await attendre(page, pret, s.tour, ou);
    s = await lire(page); if (s.score !== 0 || !s.exo) await souci(page, ou, 'la machine ne repart pas de zéro');
    // la page de la liste des jeux puis « précédent » du navigateur
    await page.goto(BASE.replace(/jeu-lecture\/$/, '') + 'jeu-lecture/apercu.jpg').catch(() => {});
    await page.goBack({ waitUntil: 'domcontentloaded' }).catch(() => {}); await page.waitForFunction(() => !!window.Fabrique).catch(() => {});
    await page.waitForTimeout(300); await invariants(page, ou + ' après précédent');
    await toucher(page, '.age[data-age="4"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou);
    await pasDErreur(page, ou); await page.context().close();
  },
  async 'mouvement réduit'(nav) {
    for (const taille of [[1180, 820], [390, 844]]) {
      const ou = 'mouvement réduit ' + taille.join('x'), page = await ouvrir(nav, taille, { nom: ou, calme: true, tactile: true });
      await invariants(page, ou + ' accueil');
      const anime = await page.evaluate(() => document.getAnimations().filter(a => a.playState === 'running' && a.effect.getComputedTiming().iterations === Infinity).length);
      if (anime) await souci(page, ou, anime + ' animation(s) sans fin malgré le mouvement réduit');
      await toucher(page, '.age[data-age="4"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(200);
     
      await jouerMachine(page, 4, 6, {}); await toucher(page, '#versPlan', ou); await page.waitForTimeout(450);
      await jouerMachine(page, 4, 10, {});
      await pasDErreur(page, ou); await page.context().close();
    }
  },
  async 'son coupé'(nav) {
    const page = await ouvrir(nav, T, { nom: 'son coupé' }), ou = 'son coupé';
    await toucher(page, '#son', ou); await page.waitForTimeout(100);
    let a = await page.evaluate(() => ({ p: document.querySelector('#son').getAttribute('aria-pressed'), v: document.body.dataset.voix, note: !document.querySelector('#sansVoix').hidden, ctx: 0 }));
    if (a.p !== 'true' || a.v !== 'non' || !a.note) await souci(page, ou, 'le bouton son ne coupe pas tout : ' + JSON.stringify(a));
    await invariants(page, ou + ' accueil');
    await page.reload({ waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => !!window.Fabrique);
    if ((await page.evaluate(() => document.querySelector('#son').getAttribute('aria-pressed'))) !== 'true') await souci(page, ou, 'le son coupé n’est pas retenu');
    await toucher(page, '.age[data-age="4"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(450);
    await jouerMachine(page, 4, 0, {});
    await pasDErreur(page, ou); await page.context().close();
  },
  async 'pas de voix'(nav) {
    // trois appareils : pas de synthèse du tout ; une synthèse sans voix française ; une synthèse qui plante
    const cas = { 'absente': 'Object.defineProperty(window, "speechSynthesis", { value: undefined, configurable: true }); window.SpeechSynthesisUtterance = undefined;',
      'sans voix française': 'Object.defineProperty(window, "speechSynthesis", { configurable: true, value: { getVoices: function () { return [{ lang: "en-US", name: "Samantha" }, { lang: "de-DE", name: "Anna" }]; }, speak: function () {}, cancel: function () {}, addEventListener: function () {} } });',
      'qui plante': 'Object.defineProperty(window, "speechSynthesis", { configurable: true, value: { getVoices: function () { throw new Error("getVoices"); }, speak: function () { throw new Error("speak"); }, cancel: function () { throw new Error("cancel"); } } });' };
    for (const nom of Object.keys(cas)) {
      const ou = 'voix ' + nom, page = await ouvrir(nav, T, { nom: ou, avant: cas[nom], tactile: true });
      const a = await page.evaluate(() => ({ v: document.body.dataset.voix, note: !document.querySelector('#sansVoix').hidden }));
      if (a.v !== 'non' || !a.note) await souci(page, ou, 'le jeu se croit parlant : ' + JSON.stringify(a));
      await invariants(page, ou + ' accueil');
      await toucher(page, '.age[data-age="4"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(450);
      const nb = nom === 'absente' ? 12 : 2;   // tout le parcours des 4 ans sans aucune voix : chaque pièce doit montrer de quoi répondre (voir invariants)
      for (let n = 0; n < nb; n++) { await jouerMachine(page, 4, n, { sansFaute: n % 3 !== 0 }); await toucher(page, '#versPlan', ou); await page.waitForTimeout(450); }
      await pasDErreur(page, ou); await page.context().close();
    }
  },
  async 'voix française'(nav) {
    // une fausse voix française qui « parle » : l'écran passe en mode parlant, et tout doit rester jouable et bien rangé
    const voix = muette => '(function () { var dits = []; window.__dits = dits; window.SpeechSynthesisUtterance = function (t) { this.text = t; };' +
      'Object.defineProperty(window, "speechSynthesis", { configurable: true, value: { getVoices: function () { return [{ lang: "fr-FR", name: "Amélie" }]; }, cancel: function () {}, addEventListener: function () {},' +
      'speak: function (u) { dits.push(u.text); ' + (muette ? '' : 'setTimeout(function () { if (u.onstart) u.onstart({}); }, 5); setTimeout(function () { if (u.onend) u.onend({}); }, 60);') + ' } } }); })();';
    let ou = 'voix française', page = await ouvrir(nav, T, { nom: ou, avant: voix(false) });
    if ((await page.evaluate(() => document.body.dataset.voix)) !== 'oui') await souci(page, ou, 'la voix française n’est pas reconnue');
    await toucher(page, '.age[data-age="4"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(450);
    for (const n of [0, 2, 7, 8]) {
      if (n) { }
      await jouerMachine(page, 4, n, { captures: fs.mkdirSync(path.join(DOSSIER, 'voix'), { recursive: true }) || path.join(DOSSIER, 'voix') });
      await toucher(page, '#versPlan', ou); await page.waitForTimeout(450);
    }
    const dits = await page.evaluate(() => window.__dits);
    const louches = dits.filter(t => /[\[\]{}«»]|undefined|NaN/.test(t));
    if (louches.length) await souci(page, ou, 'texte mal préparé pour la voix : ' + louches.slice(0, 3).join(' | '));
    if (dits.length < 20) await souci(page, ou, 'la voix n’a presque rien dit (' + dits.length + ')');
    await pasDErreur(page, ou); await page.context().close();
    // une voix annoncée mais qui ne sort jamais (synthèse en panne) : le jeu doit s'en apercevoir et tout écrire
    ou = 'voix muette'; page = await ouvrir(nav, T, { nom: ou, avant: voix(true) });
    await toucher(page, '.age[data-age="4"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(450);
   
    await toucher(page, '.machine[data-etape="' + (await aller(page, 4, 8, ou)) + '"]', ou); await attendre(page, () => !document.querySelector('#lecon').hidden, null, ou); await page.waitForTimeout(LENT ? 9000 : 1500);
    await toucher(page, '#partir', ou); await attendre(page, pret, 0, ou); await page.waitForTimeout(LENT ? 9000 : 1500);
    const v = await page.evaluate(() => ({ v: document.body.dataset.voix, repli: [...document.querySelectorAll('#vitrine .repli')].some(e => e.getBoundingClientRect().width > 0) }));
    if (v.v !== 'non' || !v.repli) await souci(page, ou, 'la voix ne sort pas et rien n’est écrit à la place : ' + JSON.stringify(v));
    await page.context().close();
  },
  async 'paquet de cartes absent'(nav) {
    const ou = 'paquet absent', page = await ouvrir(nav, T, { nom: ou, sansPaquet: true });
    if (await page.evaluate(() => !!window.Paquet)) await souci(page, ou, 'le paquet devait manquer');
    await toucher(page, '.age[data-age="7"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(450);
    await jouerMachine(page, 7, 0, { sansFaute: true });
    if (await page.evaluate(() => !document.querySelector('#paquet').hidden)) await souci(page, ou, 'un paquet est annoncé alors qu’il n’existe pas');
    await pasDErreur(page, ou); await page.context().close();
    // et quand il est là : le lien mène à l'album, une seule fois par machine
    const p2 = await ouvrir(nav, T, { nom: 'paquet présent' });
    await toucher(p2, '.age[data-age="7"]', ou); await attendre(p2, () => !document.querySelector('#plan').hidden, null, ou); await p2.waitForTimeout(450);
    await jouerMachine(p2, 7, 0, { sansFaute: true });
    const lien = await p2.evaluate(() => ({ cache: document.querySelector('#paquet').hidden, href: document.querySelector('#paquet').getAttribute('href'), album: localStorage.getItem('cartes-album-7') }));
    if (lien.cache || !/cartes\/index\.html\?age=7$/.test(lien.href) || !/fabrique-syllabes-7-1/.test(lien.album || '')) await souci(p2, 'paquet présent', 'le paquet de cartes n’est pas donné : ' + JSON.stringify(lien));
    await p2.context().close();
  },
  async 'tapotage au hasard'(nav) {
    // un enfant qui tape sur tout, de gauche à droite, sans regarder, ne doit pas finir la machine : trois essais par machine (trois tirages
    // différents) ; la chance peut en laisser passer un, pas deux
    for (const cas of [[4, 0], [4, 1], [7, 8], [7, 9]]) {
      const ou = 'tapotage ' + cas[0] + ' ans machine ' + (cas[1] + 1); let finies = 0, arrets = 0;
      for (const graine of [12345, 777, 20240]) {
        const page = await ouvrir(nav, T, { nom: ou, avant: '(function () { var a = ' + graine + '; Math.random = function () { a = (a + 0x6D2B79F5) >>> 0; var t = Math.imul(a ^ (a >>> 15), 1 | a); t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t; return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }; })();' });
        await toucher(page, '.age[data-age="' + cas[0] + '"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(450);
        await toucher(page, '.machine[data-etape="' + (await aller(page, cas[0], cas[1], ou)) + '"]', ou); await attendre(page, () => !document.querySelector('#lecon').hidden, null, ou); await page.waitForTimeout(450);
        await toucher(page, '#partir', ou);
        let pause = false, fini = false; const pieces = new Set();
        for (let g = 0; g < 200 && !fini && !pause; g++) {
          const cibles = await page.evaluate(() => {
            if (!document.querySelector('#fin').hidden) return 'fin';
            if (!document.querySelector('#lecon').hidden) return 'lecon';
            return [...document.querySelectorAll('#atelier button:not([disabled])')].filter(b => !b.hasAttribute('data-redire') && b.id !== 'rivette' && b.id !== 'efface' && getComputedStyle(b).pointerEvents !== 'none' && +getComputedStyle(b).opacity > 0.3)
              .map(b => { const r = b.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }).filter(c => c.x > 0 && c.x < innerWidth && c.y > 0 && c.y < innerHeight);
          });
          if (cibles === 'fin') { fini = true; break; }
          if (cibles === 'lecon') { pause = true; break; }
          pieces.add(await page.evaluate(() => (window.Fabrique.etat.exo || {}).id));
          for (const c of cibles) { await page.mouse.click(c.x, c.y); await page.waitForTimeout(15); }
          await page.waitForTimeout(90);
        }
        if (fini) finies++;
        if (pause || (!fini && pieces.size <= 3)) arrets++;   // la pause « la machine a chauffé », ou le tambour qui garde la même pièce tant que le compte est faux
        await pasDErreur(page, ou); await page.context().close();
      }
      if (finies > 1) await souci(null, ou, 'la machine se finit en tapant partout sans regarder (' + finies + ' essais sur 3)');
      if (!arrets) await souci(null, ou, 'ni pause « la machine a chauffé » ni pièce retenue malgré le tapotage');
    }
  },
  async 'la machine chauffe'(nav) {
    const ou = 'surchauffe', page = await ouvrir(nav, [844, 390], { nom: ou, tactile: true });
    await versMachine(page, 4, 0, ou); await toucher(page, '#partir', ou);
    let t = 0, s;
    for (let g = 0; g < 3; g++) {
      await attendre(page, pret, t, ou); s = await lire(page); t = s.tour; await animationsFinies(page);
      await repondre(page, s.exo, false, ou); await attendre(page, () => document.querySelector('#bulle').dataset.ton === 'aide', null, ou); await attendre(page, degele, null, ou);
      await repondre(page, s.exo, true, ou);
    }
    await attendre(page, () => !document.querySelector('#lecon').hidden, null, ou + ' : pas de pause après trois pièces ratées');
    await animationsFinies(page); await invariants(page, ou + ' carton'); await page.screenshot({ path: path.join(DOSSIER, 'surchauffe-844x390.png') });
    const txt = await page.evaluate(() => document.querySelector('#lecon .carton').innerText);
    if (!/chauff/.test(txt) || / [!?:;»]|« /.test(txt)) await souci(page, ou, 'carton de pause : ' + JSON.stringify(txt));
    await toucher(page, '#partir', ou); await attendre(page, pret, t, ou);
    s = await lire(page); if (s.score !== 0) await souci(page, ou, 'après la pause, la machine ne repart pas de zéro');
    await pasDErreur(page, ou); await page.context().close();
  },
  async 'variété des parties'(nav) {
    // trois enfants différents, puis le même enfant trois fois : ni la même suite de pièces, ni la bonne réponse toujours à la même place
    const ou = 'variété', suites = [], places = {};
    for (let p = 0; p < 3; p++) {
      const page = await ouvrir(nav, T, { nom: ou });
      await toucher(page, '.age[data-age="4"]', ou); await attendre(page, () => !document.querySelector('#plan').hidden, null, ou); await page.waitForTimeout(450);
      for (let r = 0; r < (p === 2 ? 3 : 1); r++) {
        const vus = await jouerMachine(page, 4, 0, { sansFaute: true });
        suites.push(vus.map(v => v.id).join(' ')); vus.forEach(v => { places[v.ok] = (places[v.ok] || 0) + 1; });
        await toucher(page, '#versPlan', ou); await page.waitForTimeout(450);
      }
      await page.context().close();
    }
    if (new Set(suites).size < suites.length) await souci(null, ou, 'deux parties identiques : ' + suites.join(' / '));
    const memeEnfant = suites.slice(2).map(s => s.split(' '));
    if (memeEnfant[1].filter(id => memeEnfant[0].indexOf(id) >= 0).length > 2) await souci(null, ou, 'la deuxième partie du même enfant reprend les mêmes pièces : ' + memeEnfant[0] + ' puis ' + memeEnfant[1]);
    if (Object.keys(places).length < 3) await souci(null, ou, 'la bonne réponse est presque toujours à la même place : ' + JSON.stringify(places));
    // à grande échelle, pour chaque machine : la place de la bonne réponse est bien répartie
    const page = await ouvrir(nav, T, { nom: ou });
    const stats = await page.evaluate(() => {
      const out = [];
      [0, 1, 2, 3, 4, 5].forEach(age => window.Fabrique.MARCHES[age].forEach((et, n) => {
        const c = {}, attendu = {}; let total = 0, max = 0;   // attendu : une chance sur le nombre de choix, question par question (certaines ont trois choix, d'autres quatre)
        for (let g = 0; g < 60; g++) et.reserve(Math.random).forEach(e => { if (!e.options) return; const i = e.options.findIndex(o => o.ok); c[i] = (c[i] || 0) + 1; total++; max = Math.max(max, e.options.length); e.options.forEach((o, j) => { attendu[j] = (attendu[j] || 0) + 1 / e.options.length; }); });
        if (total) for (let i = 0; i < max; i++) if (!((c[i] || 0) > 0.5 * attendu[i])) out.push('marche ' + age + ' machine ' + (n + 1) + ' : place ' + (i + 1) + ' = ' + (c[i] || 0) + '/' + total);
      }));
      return out;
    });
    if (stats.length) await souci(page, ou, 'place de la bonne réponse mal répartie : ' + stats.join(' ; '));
    await page.context().close();
  }
};

(async () => {
  const nav = await chromium.launch();
  const t0 = Date.now();
  if (!opt('scenarios-seuls')) {
    const file = TAILLES.map((t, i) => [t, i]);
    await Promise.all(Array.from({ length: Math.max(1, PARALLELES) }, async () => { while (file.length) { const x = file.shift(); await grandePartie(nav, x[0], x[1]); } }));
  }
  if (!opt('sans-scenarios')) {
    const seuls = opt('scenario') ? String(opt('scenario')).split(',') : null;
    const noms = Object.keys(scenarios).filter(nom => !seuls || seuls.some(s => nom.indexOf(s) >= 0));
    await Promise.all(Array.from({ length: Math.max(1, PARALLELES) }, async () => {
      while (noms.length) {
        const nom = noms.shift(), t = Date.now(); let ko = false;
        try { await scenarios[nom](nav); } catch (e) { ko = true; await souci(null, nom, 'le scénario plante : ' + (e && e.message || e).toString().split('\n')[0]); }
        console.log((ko || rates[nom] ? 'KO  ' : 'ok  ') + 'scénario « ' + nom + ' » (' + Math.round((Date.now() - t) / 1000) + ' s)');
      }
    }));
  }
  await nav.close();
  console.log(soucis ? soucis + ' souci(s)' : 'Tout est bon : jeu joué en entier, ' + Math.round((Date.now() - t0) / 1000) + ' s');
  process.exit(soucis ? 1 : 0);
})().catch(e => { console.log('SOUCI [script] ' + (e && e.stack || e)); process.exit(1); });
