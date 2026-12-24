// node jeu-pixel/outils/jouer.js [adresse] [dossier-captures] [tailles] : joue vraiment le jeu dans Chromium (Playwright), par de vrais clics et touchers.
//   adresse  : http://localhost:8765/jeu-pixel/ par défaut (le site doit être servi depuis sa racine : python3 -m http.server 8765)
//   captures : un dossier où ranger une image de chaque écran ('' = aucune capture)
//   tailles  : liste séparée par des virgules, parmi 1180x820,820x1180,1024x768,844x390,390x844 (toutes par défaut ; les deux dernières sont tactiles)
//              suivie de « tout » pour jouer aussi le robot et les cas tordus (faits d'office quand aucune taille n'est donnée) ; « aucune tout » : seulement eux
// À chaque taille : les 12 étapes des 4 ans et les 15 des 7 ans jusqu'au bout, une erreur volontaire à chaque étape (l'aide doit s'ouvrir et expliquer,
// l'étape ne doit pas être gagnée), un trait glissé (souris ou doigt, sans que la page défile), l'écran de fin, l'atelier libre et la galerie,
// la mémoire après rechargement. Partout : erreurs de console, page qui défile, bouton hors écran, cible de moins de 44 px, texte coupé, taille des cases.
// Puis, une fois : un robot qui tape au hasard (ne doit rien gagner), double toucher, deux doigts, sauvegarde abîmée, localStorage interdit,
// pas de voix, pas de paquet.js, mouvement réduit, son coupé, rechargement et bouton retour en cours de partie, tirages différents d'une partie à l'autre.
// Code de sortie 1 au moindre souci.
'use strict';
const { chromium } = require('playwright');
const ADR = process.argv[2] || 'http://localhost:8765/jeu-pixel/';
const CAP = process.argv[3] || '';
const TOUTES = ['1180x820', '820x1180', '1024x768', '844x390', '390x844'];
const TAILLES = (process.argv[4] ? process.argv[4].split(',').filter(t => TOUTES.indexOf(t) >= 0) : TOUTES).map(t => { const m = t.split('x'); return { nom: t, w: +m[0], h: +m[1], tactile: t === '844x390' || t === '390x844' }; });
const soucis = [], remarques = [], casesMin = {};
const dit = (ok, t) => { if (!ok) soucis.push(t); console.log((ok ? '  ok    ' : '  ECHEC ') + t); };
const souci = t => { if (soucis.indexOf(t) < 0) { soucis.push(t); console.log('  ECHEC ' + t); } };
const pause = (p, ms) => p.waitForTimeout(ms);

async function ouvrir(nav, t, opts = {}) {
  const ctx = await nav.newContext({ viewport: { width: t.w, height: t.h }, hasTouch: !!t.tactile, isMobile: !!t.tactile, reducedMotion: opts.calme ? 'reduce' : 'no-preference' });
  const p = await ctx.newPage();
  p.tactile = !!t.tactile; p.erreurs = []; p.ctx = ctx;
  p.on('console', m => { if (m.type() === 'error' && !(opts.sansPaquet && /paquet\.js|Failed to load resource/.test(m.text() + m.location().url))) p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  if (opts.sansPaquet) await p.route('**/cartes/paquet.js', r => r.abort());
  await p.route('**/fonts.g*/**', r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));       // pas de réseau extérieur pendant l'essai
  if (opts.avant) await p.addInitScript(opts.avant, opts.arg);
  await p.goto(ADR); await p.waitForSelector('.age');
  return p;
}
const etat = p => p.evaluate(() => {
  const e = __pixel.etat(), g = id => { const x = document.getElementById(id); return !!x && !x.hidden; };
  e.bravo = g('bravo'); e.aide = g('aide'); e.texteAide = document.getElementById('aide').textContent; e.consigne = document.getElementById('consigne').textContent;
  e.etape = e.etape || (window.Modeles.ETAPES[e.age] || [])[e.i] || {};
  return e;
});
const xy = (p, i) => p.evaluate(i => __pixel.xy(i), i);
async function toucherXY(p, x, y) { if (p.tactile) await p.touchscreen.tap(x, y); else await p.mouse.click(x, y); }
async function toucher(p, i) { const q = await xy(p, i); await toucherXY(p, q.x, q.y); }
async function bouton(p, sel) { const l = p.locator(sel).first(); if (p.tactile) await l.tap(); else await l.click(); }
async function capture(p, nom) { if (CAP) await p.screenshot({ path: CAP + '/' + nom.replace(/[^a-z0-9-]+/gi, '_') + '.png' }); }
// un trait glissé d'une case à l'autre : à la souris, ou au doigt (événements tactiles bruts, comme sur une tablette)
async function glisser(p, a, b) {
  const A = await xy(p, a), B = await xy(p, b), n = 10;
  if (!p.tactile) { await p.mouse.move(A.x, A.y); await p.mouse.down(); await p.mouse.move(B.x, B.y, { steps: n }); await p.mouse.up(); return; }
  const cdp = p.cdp || (p.cdp = await p.ctx.newCDPSession(p));
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: A.x, y: A.y, id: 1 }] });
  // un doigt met du temps à glisser : sans ces 20 ms entre deux positions, Chromium voit un « lancer » à vitesse infinie et avale le toucher suivant
  for (let k = 1; k <= n; k++) { await pause(p, 20); await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: A.x + (B.x - A.x) * k / n, y: A.y + (B.y - A.y) * k / n, id: 1 }] }); }
  await pause(p, 20); await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
}

// rien ne dépasse, rien ne défile, les cibles font 44 px, les textes ne sont pas coupés
async function controler(p, ou, opts = {}) {
  const r = await p.evaluate(opts => {
    const W = innerWidth, H = innerHeight, out = [], notes = [];
    const vu = el => { if (!el || el.hidden) return null; const q = el.getBoundingClientRect(), s = getComputedStyle(el); return (q.width && q.height && s.visibility !== 'hidden' && s.display !== 'none') ? q : null; };
    const nom = el => el.id ? '#' + el.id : el.tagName.toLowerCase() + '.' + String(el.className).replace(/ /g, '.');
    if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1 || scrollX || scrollY) out.push('la page défile');
    const sec = document.querySelector('main > section:not([hidden])'), modal = ['bravo', 'galerie'].map(i => document.getElementById(i)).filter(x => !x.hidden)[0];
    const zone = modal || document.body;
    zone.querySelectorAll('button, a').forEach(b => {
      const q = vu(b); if (!q || (b.closest('[hidden]'))) return;
      const zd = b.closest('#cadres, #oeuvres, #panneau');                       // une zone qui défile : ce qui en dépasse s'atteint en la faisant glisser
      if (zd) { const h = zd.getBoundingClientRect(); if (q.bottom < h.top + 4 || q.top > h.bottom - 4) return; }
      else if (q.left < -1 || q.top < -1 || q.right > W + 1 || q.bottom > H + 1) out.push('hors écran : ' + nom(b));
      const m = Math.min(q.width, q.height);
      if (m < 43.5) out.push('cible de ' + Math.round(m * 10) / 10 + ' px : ' + nom(b));
    });
    ['consigne', 'numero', 'aide', 'mot', 'bravoTexte', 'bravoMot', 'murTitre', 'finTexte'].forEach(id => {
      const el = document.getElementById(id), q = vu(el); if (!q || el.closest('[hidden]')) return;
      if (el.scrollWidth > el.clientWidth + 1) out.push('texte coupé : #' + id);
      if (q.left < -1 || q.right > W + 1 || q.top < -1 || q.bottom > H + 1) out.push('hors écran : #' + id);
    });
    if (sec && sec.id === 'jeu' && !modal) {
      const pn = document.getElementById('panneau'); if (pn.scrollHeight > pn.clientHeight + 2) (opts.age === '4' ? out : notes).push('le panneau défile (' + pn.scrollHeight + ' > ' + pn.clientHeight + ')');
      if (pn.scrollWidth > pn.clientWidth + 2) out.push('le panneau déborde en largeur');
      const pl = vu(document.getElementById('plateau')), ca = document.getElementById('cadre').getBoundingClientRect();
      if (!pl) out.push('plateau invisible'); else if (pl.left < -1 || pl.top < 60 || pl.right > W + 1 || pl.bottom > H + 1) out.push('plateau hors écran');
      else if (pl.width > ca.width + 2 || pl.height > ca.height + 2) out.push('plateau plus grand que son cadre');
      const ou2 = vu(document.getElementById('outils')); if (ou2 && (ou2.right > W + 1 || ou2.bottom > H + 1)) out.push('outils hors écran');
      const ai = vu(document.getElementById('aide'));
      if (ai && opts.caseAide != null) { const c = __pixel.xy(opts.caseAide); if (c.x > ai.left && c.x < ai.right && c.y > ai.top && c.y < ai.bottom) out.push('l’aide cache la case dont elle parle'); }
    }
    if (sec && (sec.id === 'accueil' || sec.id === 'fin') && sec.scrollHeight > sec.clientHeight + 2) notes.push('l’écran « ' + sec.id + ' » défile (' + sec.scrollHeight + ' > ' + sec.clientHeight + ')');
    if (modal) { const c = modal.querySelector('.carton').getBoundingClientRect(); if (c.top < -1 || c.bottom > H + 1 || c.left < -1 || c.right > W + 1) out.push('carton « ' + modal.id + ' » hors écran'); }
    return { out: [...new Set(out)], notes: [...new Set(notes)] };
  }, opts);
  r.out.forEach(x => souci(ou + ' : ' + x));
  r.notes.forEach(x => { const t = ou + ' : ' + x; if (remarques.indexOf(t) < 0) remarques.push(t); });
}
async function attendre(p, f, quoi, ms) { try { await p.waitForFunction(f, null, { timeout: ms || 6000 }); return true; } catch (e) { souci(quoi); return false; } }

// colorier ce qui manque (ou ce qui est faux), couleur par couleur
async function colorier(p, sauf) {
  let e = await etat(p);
  const fixes = new Set(e.fixes), couleurs = [...new Set(e.cible.split(''))].filter(k => k !== '.');
  for (const k of couleurs) {
    const cases = []; for (let i = 0; i < e.cible.length; i++) if (e.cible[i] === k && e.cases[i] !== k && !fixes.has(i) && i !== sauf) cases.push(i);
    if (!cases.length) continue;
    await bouton(p, '#palette .pot[data-c="' + k + '"]');
    for (const i of cases) await toucher(p, i);
  }
  e = await etat(p);
  const trop = []; for (let i = 0; i < e.cible.length; i++) if (e.cible[i] === '.' && e.cases[i] !== '.' && !fixes.has(i)) trop.push(i);
  if (trop.length && !e.fini) { await bouton(p, '#gomme'); for (const i of trop) await toucher(p, i); await bouton(p, '#gomme'); }
}

// Jouer l'étape affichée jusqu'au carton « Bravo ». Une erreur volontaire d'abord : l'aide doit s'ouvrir, expliquer, et l'étape ne pas être gagnée.
async function jouerEtape(p, ou, voir) {
  let e = await etat(p);
  const t = e.type, age = e.age;
  casesMin[p.taille] = casesMin[p.taille] || {}; casesMin[p.taille][age + ' ans, ' + (e.i + 1) + ' ' + t + ' ' + e.cols + '×' + e.rows] = e.cellule;
  if (e.cellule < 44 && age === '4') souci(ou + ' : cases de ' + e.cellule + ' px à 4 ans');
  await controler(p, ou, { age });
  if (voir) await capture(p, ou);
  const aideOuverte = async (quoi, i, motif) => {
    await pause(p, age === '4' ? 500 : 150);
    const a = await etat(p);
    if (!a.aide) souci(ou + ' : pas d’aide après une erreur (' + quoi + ')');
    else if (a.texteAide.length < 25 || (motif && !motif.test(a.texteAide)) || /exemple : [a-p]\d/.test(a.texteAide.replace(/\u00a0/g, ' '))) souci(ou + ' : l’aide n’explique pas (' + quoi + ') : « ' + a.texteAide + ' »');
    if (a.fini || a.bravo) souci(ou + ' : gagné malgré une erreur (' + quoi + ')');
    await controler(p, ou + ' aide ' + quoi, { age, caseAide: i });
    if (voir) await capture(p, ou + '-aide-' + quoi);
    return a;
  };
  if (['copie', 'suite', 'sym', 'codeCases', 'codeLignes', 'agrandir', 'translation'].indexOf(t) >= 0) {
    const fixes = new Set(e.fixes), couleurs = [...new Set(e.cible.split(''))].filter(k => k !== '.');
    // l'erreur : une case pleine dans une mauvaise couleur s'il y en a deux, sinon une case qui doit rester vide
    let faux = -1, kFaux = '';
    for (let i = 0; i < e.cible.length && faux < 0; i++) if (e.cible[i] !== '.' && !fixes.has(i) && couleurs.length > 1) { faux = i; kFaux = couleurs.filter(k => k !== e.cible[i])[0]; }
    if (faux < 0) { faux = e.cible.indexOf('.'); kFaux = couleurs[0]; }
    await bouton(p, '#palette .pot[data-c="' + kFaux + '"]'); await toucher(p, faux);
    if (age === '7') {
      await bouton(p, '#verifier'); await aideOuverte('faute', faux);
      // et « Vérifier » sur un dessin sans faute mais pas fini
      const k0 = e.cible[faux]; if (k0 === '.') { await bouton(p, '#gomme'); await toucher(p, faux); await bouton(p, '#gomme'); } else { await bouton(p, '#palette .pot[data-c="' + k0 + '"]'); await toucher(p, faux); }
      await bouton(p, '#verifier'); await aideOuverte('pas-fini', null, /manque/);
    } else {
      await aideOuverte('faute', faux);
      await bouton(p, '#coup'); await pause(p, 200);
      const a = await etat(p); if (!a.aide) souci(ou + ' : le coup de pouce ne dit rien');
    }
    // un trait glissé sur la plus longue suite de cases de même couleur encore à faire
    e = await etat(p);
    let mieux = null;
    for (let r = 0; r < e.rows; r++) for (let c = 0; c < e.cols; c++) {
      const i = r * e.cols + c, k = e.cible[i]; if (k === '.' || fixes.has(i) || e.cases[i] !== '.') continue;
      let d = c; while (d + 1 < e.cols && e.cible[r * e.cols + d + 1] === k && e.cases[r * e.cols + d + 1] === '.' && !fixes.has(r * e.cols + d + 1)) d++;
      if (d > c && (!mieux || d - c > mieux.n)) mieux = { a: i, b: r * e.cols + d, n: d - c, k };
    }
    if (mieux && (mieux.n < e.cible.replace(/\./g, '').length - 1)) {
      await bouton(p, '#palette .pot[data-c="' + mieux.k + '"]'); await glisser(p, mieux.a, mieux.b); await pause(p, 60);
      const a = await etat(p); let bon = true; for (let i = mieux.a; i <= mieux.b; i++) if (a.cases[i] !== mieux.k) bon = false;
      if (!bon) souci(ou + ' : le trait glissé n’a pas colorié toutes les cases (' + (p.tactile ? 'doigt' : 'souris') + ')');
      if (await p.evaluate(() => scrollX || scrollY || document.scrollingElement.scrollTop)) souci(ou + ' : la page a défilé pendant le trait');
    }
    await colorier(p);
    e = await etat(p);
    if (age === '7') { if (e.cases !== e.cible) souci(ou + ' : coloriage incomplet par le script'); await bouton(p, '#verifier'); }
  } else if (t === 'compter') {
    const k = e.etape.couleur, compterTout = async () => { const x = await etat(p); for (let i = 0; i < x.cible.length; i++) if (x.cible[i] === k) await toucher(p, i); return x.cible.split(k).length - 1; };
    await toucher(p, e.cible.split('').findIndex(x => x !== k)); await aideOuverte('mauvaise-case', null, /compte/);
    await bouton(p, '#contenu .nombre >> text="5"'); await aideOuverte('pas-compte', null, /Compte d’abord/);       // répondre sans avoir compté : refusé
    let bon = await compterTout();
    e = await etat(p); if (e.n !== bon) souci(ou + ' : ' + bon + ' cases touchées, ' + e.n + ' comptées');
    await toucher(p, e.cible.indexOf(k)); e = await etat(p); if (e.n !== bon || !/déjà/.test(e.texteAide)) souci(ou + ' : une case touchée deux fois est comptée deux fois');
    if (voir) await capture(p, ou + '-compte');
    await bouton(p, '#contenu .nombre >> text="' + (bon % 9 + 1) + '"'); await aideOuverte('mauvais-nombre', null, /Comptons/);
    await pause(p, 300); await attendre(p, () => !__pixel.etat().recompte, ou + ' : le recomptage ne finit pas', 15000);
    const e2 = await etat(p);
    if (e2.fini) souci(ou + ' : gagné après un mauvais nombre');
    if (e2.cible === e.cible || e2.n !== 0) souci(ou + ' : après un mauvais nombre, on ne recommence pas avec d’autres cases');
    await controler(p, ou + ' encore', { age });
    bon = await compterTout();
    await bouton(p, '#contenu .nombre >> text="' + bon + '"');
  } else if (t === 'chasse') {
    let erreurs = 2, tours = 0;
    while (tours++ < 20) {
      e = await etat(p); if (e.fini) break;
      const q = e.question || e.etape.questions[e.q], c = q.c.charCodeAt(0) - 65, r = +q.c.slice(1) - 1, idx = r * e.cols + c;
      if (q.t === 'touche') {
        if (erreurs > 0) { erreurs--; await toucher(p, c * e.cols + r); const a = await aideOuverte('mauvaise-case', c * e.cols + r, /lettre/); if (a.texteAide.indexOf(q.c) < 0) souci(ou + ' : l’aide ne redit pas la case demandée'); }
        await toucher(p, idx);
      } else {
        if (erreurs > 0) { erreurs--; await bouton(p, '#contenu .nombre >> text="' + 'ABCDEFGHIJKLMNOP'[r] + (c + 1) + '"'); await aideOuverte('mauvais-nom', null, /lettre/); }
        if (voir && tours < 4) await capture(p, ou + '-nom');
        await bouton(p, '#contenu .nombre >> text="' + q.c + '"');
      }
      await attendre(p, () => !__pixel.etat().attend, ou + ' : la question suivante ne vient pas', 4000);
    }
  } else if (t === 'dictee') {
    let erreur = true, tours = 0;
    while (tours++ < 80) {
      e = await etat(p); if (e.fini) break;
      const it = e.items[e.k];
      if (erreur) {
        erreur = false;
        const ailleurs = e.cible.split('').findIndex((x, i) => it.cases.indexOf(i) < 0 && e.cases[i] === '.');
        await bouton(p, '#palette .pot[data-c="' + it.c + '"]'); await toucher(p, ailleurs); await aideOuverte('mauvaise-case', ailleurs, /colonne|ligne/);
        await pause(p, 1000);
        const autre = [...new Set(e.cible.split(''))].filter(k => k !== '.' && k !== it.c)[0];
        await bouton(p, '#palette .pot[data-c="' + autre + '"]'); await toucher(p, it.cases[0]); await aideOuverte('mauvaise-couleur', it.cases[0], /consigne/);
        await pause(p, 1000);
      }
      await bouton(p, '#palette .pot[data-c="' + it.c + '"]');
      if (it.cases.length > 1) await glisser(p, it.cases[0], it.cases[it.cases.length - 1]); else await toucher(p, it.cases[0]);
      await pause(p, 40);
      const a = await etat(p); if (!a.fini && a.k === e.k) { souci(ou + ' : consigne « ' + it.texte + ' » suivie mais refusée'); break; }
    }
  }
  if (!await attendre(p, () => !document.getElementById('bravo').hidden, ou + ' : le carton « Bravo » ne vient pas (' + t + ')', 7000)) return false;
  await pause(p, 500);
  await controler(p, ou + ' bravo', { age });
  if (voir) await capture(p, ou + '-bravo');
  return true;
}

async function jouerAge(p, age, t, voirTout) {
  await bouton(p, '.age[data-age="' + age + '"]'); await pause(p, 250);
  const ou0 = t.nom + ' ' + age + ' ans';
  await controler(p, ou0 + ' mur'); await capture(p, ou0 + '-mur-debut');
  const n = await p.locator('#cadres .cadre').count();
  const fermes = await p.locator('#cadres .cadre:disabled').count();
  dit(fermes === n - 1, ou0 + ' : au départ une seule étape ouverte (' + (n - fermes) + ' sur ' + n + ')');
  await bouton(p, '#cadres .cadre');
  for (let i = 0; i < n; i++) {
    await pause(p, 250);
    const e = await etat(p);
    if (e.ecran !== 'jeu' || e.i !== i) { souci(ou0 + ' : étape ' + (i + 1) + ' pas affichée (écran ' + e.ecran + ', étape ' + (e.i + 1) + ')'); return false; }
    const ou = ou0 + ' ' + String(i + 1).padStart(2, '0') + '-' + e.type;
    if (!await jouerEtape(p, ou, true)) return false;
    await bouton(p, '#suivant');
  }
  await pause(p, 600);
  const e = await etat(p);
  dit(e.ecran === 'fin', ou0 + ' : ' + n + ' étapes jouées jusqu’à l’écran de fin');
  await controler(p, ou0 + ' fin'); await pause(p, 2800); await capture(p, ou0 + '-fin');
  await bouton(p, '#finMurBtn'); await pause(p, 250);
  dit(await p.locator('#cadres .cadre.fait').count() === n, ou0 + ' : tout le mur est accroché');
  await controler(p, ou0 + ' mur plein'); await capture(p, ou0 + '-mur-plein');
  await bouton(p, '#maison'); await pause(p, 200);
  return true;
}

async function atelier(p, t) {
  const ou = t.nom + ' atelier';
  await bouton(p, '#versAtelier'); await pause(p, 300);
  await controler(p, ou);
  const L = () => p.evaluate(() => __pixel.libre());
  const xl = async i => { const q = await p.evaluate(i => __pixel.xyLibre(i), i); await toucherXY(p, q.x, q.y); };
  let l = await L();
  remarques.push(ou + ' : cases de ' + l.cellule + ' px en ' + l.t + '×' + l.t);
  await xl(0); await xl(13); l = await L();
  dit(l.cases[0] !== '.' && l.cases[13] !== '.', ou + ' : deux carreaux posés');
  await bouton(p, '#miroir'); await xl(2 * l.t + 1); l = await L();
  dit(l.cases[2 * l.t + 1] !== '.' && l.cases[2 * l.t + l.t - 2] === l.cases[2 * l.t + 1], ou + ' : le miroir pose le reflet à la même distance de l’axe');
  await bouton(p, '#miroir');
  await bouton(p, '#paletteLibre .pot[data-c="B"]'); await bouton(p, '#pot'); await xl(l.t * l.t - 1); l = await L();
  dit(l.cases.split('B').length - 1 > 100, ou + ' : le pot remplit le fond');
  await bouton(p, '#pot');
  await bouton(p, '#annuler'); l = await L(); dit(l.cases.split('B').length - 1 === 0, ou + ' : annuler défait le remplissage');
  await capture(p, ou);
  const avant = l.galerie;
  await bouton(p, '#garder'); await pause(p, 200); l = await L(); dit(l.galerie === avant + 1, ou + ' : la mosaïque est gardée');
  await controler(p, ou + ' gardée');
  for (const tt of ['16', '8']) {
    await bouton(p, '#tailles button[data-t="' + tt + '"]'); await pause(p, 100); await bouton(p, '#tailles button[data-t="' + tt + '"]'); await pause(p, 250);
    l = await L(); dit(l.t === +tt, ou + ' : grille de ' + tt + ' (cases de ' + l.cellule + ' px)');
    await controler(p, ou + ' ' + tt); if (tt === '16') await capture(p, ou + '-16');
  }
  await bouton(p, '#voir'); await pause(p, 300);
  await controler(p, ou + ' galerie'); await capture(p, ou + '-galerie');
  dit(await p.locator('#oeuvres li').count() === avant + 1, ou + ' : la galerie montre la mosaïque');
  await bouton(p, '#fermer'); await bouton(p, '#maison'); await pause(p, 200);
}

async function uneTaille(nav, t, premier) {
  console.log('\n— ' + t.nom + (t.tactile ? ' (tactile)' : '') + ' —');
  const p = await ouvrir(nav, t); p.taille = t.nom;
  await pause(p, 3200);
  await controler(p, t.nom + ' accueil'); await capture(p, t.nom + '-accueil');
  for (const age of ['4', '7']) if (!await jouerAge(p, age, t, premier)) { await capture(p, t.nom + '-' + age + '-panne'); await p.goto(ADR); await p.waitForSelector('.age'); }
  await atelier(p, t);
  // la mémoire : après rechargement, les murs sont toujours pleins et la galerie garnie
  await p.reload(); await p.waitForSelector('.age');
  await bouton(p, '.age[data-age="7"]'); await pause(p, 200);
  dit(await p.locator('#cadres .cadre.fait').count() === 15, t.nom + ' : après rechargement, le mur des 7 ans est toujours plein');
  await bouton(p, '#maison'); await bouton(p, '#versAtelier'); await pause(p, 200);
  dit((await p.evaluate(() => __pixel.libre())).galerie === 1, t.nom + ' : après rechargement, la galerie est toujours là');
  dit(p.erreurs.length === 0, t.nom + ' : aucune erreur de console' + (p.erreurs.length ? ' → ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  await p.ctx.close();
}

// ---------- les cas tordus (une seule taille) ----------
const TOUT_FAIT = () => { const f = { 4: {}, 7: {} }; ['soleil', 'maison', 'frise1', 'fleur', 'pommier', 'papillon1', 'frise2', 'poisson', 'nuit', 'papillon2', 'fusee', 'frise3'].forEach(k => { f[4][k] = 1; });
  ['chasse', 'cerises', 'champignon', 'matou', 'reflet', 'barque', 'glisse1', 'poussin', 'voilier', 'fuseeG', 'rosace', 'arbre', 'glisse2', 'gateau', 'village'].forEach(k => { f[7][k] = 1; });
  try { if (!localStorage.getItem('pixel-atelier')) localStorage.setItem('pixel-atelier', JSON.stringify({ son: true, fait: f, galerie: [] })); } catch (e) { /* rien */ } };
async function allerA(p, age, i) {
  const e = await etat(p);
  if (e.ecran !== 'accueil') { await p.click('#maison'); if ((await etat(p)).ecran !== 'accueil') await p.click('#maison'); }
  await p.click('.age[data-age="' + age + '"]'); await pause(p, 150); await p.locator('#cadres .cadre').nth(i).click(); await pause(p, 300);
}

async function robot(nav) {
  console.log('\n— un robot qui tape au hasard —');
  const t = { nom: 'robot', w: 1024, h: 768 }, p = await ouvrir(nav, t, { avant: TOUT_FAIT });
  await p.addInitScript(() => { let g = 2024; Math.random = () => { g = (g * 1103515245 + 12345) & 0x7fffffff; return g / 0x7fffffff; }; });   // le hasard du jeu aussi est fixé : l'essai est rejouable
  await p.reload(); await p.waitForSelector('.age');
  let g = 12345; const h = () => { g = (g * 1103515245 + 12345) & 0x7fffffff; return g / 0x7fffffff; };
  for (const [age, n] of [['4', 12], ['7', 15]]) for (let i = 0; i < n; i++) {
    await allerA(p, age, i);
    const e0 = await etat(p);
    // il tape partout sous la barre du haut : plateau, panneau, couleurs, boutons
    for (let k = 0; k < 220; k++) { await p.mouse.click(8 + h() * (t.w - 16), 70 + h() * (t.h - 78)); if (k % 20 === 19 && (await etat(p)).fini) break; }
    const e = await etat(p);
    dit(!e.fini && !e.bravo, 'robot : ' + age + ' ans, étape ' + (i + 1) + ' (' + e0.type + ') pas gagnée en 220 touchers au hasard');
    if (e.bravo) await p.click('#suivant');
  }
  dit(p.erreurs.length === 0, 'robot : aucune erreur de console' + (p.erreurs.length ? ' → ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  await p.ctx.close();
}

async function tordus(nav) {
  console.log('\n— les cas tordus —');
  const T = { nom: 'tordu', w: 1024, h: 768 }, TT = { nom: 'tordu-tactile', w: 844, h: 390, tactile: true };
  let p, e;

  // double toucher rapide : le carreau reste posé ; deux « suivant » d'affilée n'en sautent pas une
  p = await ouvrir(nav, T); await allerA(p, '4', 0);
  e = await etat(p); let i0 = e.cible.indexOf('J'); await p.click('#palette .pot[data-c="J"]');
  let q = await xy(p, i0); await p.mouse.click(q.x, q.y, { clickCount: 1 }); await p.mouse.click(q.x, q.y); await pause(p, 80);
  e = await etat(p); dit(e.cases[i0] === 'J', 'double toucher rapide sur une case : le carreau reste posé');
  await pause(p, 600); await p.mouse.click(q.x, q.y); e = await etat(p); dit(e.cases[i0] === '.', 'retoucher plus tard le même carreau l’enlève');
  await colorier(p); await attendre(p, () => !document.getElementById('bravo').hidden, 'double toucher : pas de bravo', 7000);
  await p.locator('#suivant').dblclick(); await pause(p, 400);
  e = await etat(p); dit(e.ecran === 'jeu' && e.i === 1, 'double toucher sur « suivant » : on arrive à l’étape 2, pas plus loin (étape ' + (e.i + 1) + ')');
  // rechargement en cours de partie, puis bouton retour du navigateur
  await p.reload(); await p.waitForSelector('.age'); await p.click('.age[data-age="4"]'); await pause(p, 200);
  dit(await p.locator('#cadres .cadre.fait').count() === 1 && await p.locator('#cadres .cadre:not(:disabled)').count() === 2, 'rechargement en cours de partie : l’étape réussie est gardée, la suivante est ouverte');
  await p.locator('#cadres .cadre').nth(1).click(); await pause(p, 200);
  await p.goBack().catch(() => null); await pause(p, 300);
  await p.goto(ADR); await p.waitForSelector('.age'); await p.click('.age[data-age="4"]'); await pause(p, 200);
  dit(await p.locator('#cadres .cadre.fait').count() === 1, 'bouton retour puis retour au jeu : la progression est intacte');
  dit(p.erreurs.length === 0, 'double toucher, rechargement, retour : aucune erreur de console' + (p.erreurs.length ? ' → ' + p.erreurs.join(' | ') : ''));
  await p.ctx.close();

  // deux doigts en même temps : le second ne casse rien, le premier continue son trait ; la page ne bouge pas
  p = await ouvrir(nav, TT, { avant: TOUT_FAIT }); await allerA(p, '7', 14);
  e = await etat(p);
  const cdp = await p.ctx.newCDPSession(p), A = await xy(p, 10 * e.cols), B = await xy(p, 10 * e.cols + 7), C = await xy(p, 3);
  await p.tap('#palette .pot[data-c="V"]');
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: A.x, y: A.y, id: 1 }] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: A.x, y: A.y, id: 1 }, { x: C.x, y: C.y, id: 2 }] });
  for (let k = 1; k <= 8; k++) { await pause(p, 20); await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: A.x + (B.x - A.x) * k / 8, y: A.y, id: 1 }, { x: C.x, y: C.y + k * 3, id: 2 }] }); }
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [{ x: C.x, y: C.y + 24, id: 2 }] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await pause(p, 100); e = await etat(p);
  dit(e.cases.slice(10 * e.cols, 10 * e.cols + 8) === 'VVVVVVVV' && e.cases[3] === '.', 'deux doigts : le premier trace son trait, le second ne pose rien');
  dit(!(await p.evaluate(() => scrollX || scrollY || (window.visualViewport && visualViewport.scale !== 1))), 'deux doigts : la page ne défile pas et ne zoome pas');
  await p.tap('#palette .pot[data-c="C"]'); await toucher(p, 0); e = await etat(p); dit(e.cases[0] === 'C', 'après deux doigts, on peut toujours poser un carreau');
  // deux boutons de réponse touchés en même temps (4 ans, compter)
  await allerA(p, '4', 4);
  const bs = await p.locator('#contenu .nombre').evaluateAll(l => l.map(b => { const r = b.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }));
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: bs.map((b, k) => ({ x: b.x, y: b.y, id: k + 1 })) });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await pause(p, 400); e = await etat(p);
  dit(p.erreurs.length === 0, 'deux doigts : aucune erreur de console' + (p.erreurs.length ? ' → ' + p.erreurs.join(' | ') : ''));
  await p.ctx.close();

  // sauvegardes abîmées
  const abimes = ['{pas du json', '42', '"texte"', '[]', '{"fait":"oui"}', '{"fait":{"4":"abc","7":17},"galerie":"x","son":"peut-être"}', '{"fait":{"4":null,"7":[1,2]},"galerie":[{"t":8,"g":"zz"},null,7]}', '{"son":false,"fait":{"4":{"soleil":"x","inconnue":999},"7":{"__proto__":1}},"galerie":[{"t":99,"g":""}]}'];
  for (const v of abimes) {
    p = await ouvrir(nav, T, { avant: v => { try { if (!sessionStorage.getItem('vu')) { localStorage.setItem('pixel-atelier', v); sessionStorage.setItem('vu', '1'); } } catch (e) { /* rien */ } }, arg: v });
    await p.click('.age[data-age="4"]'); await pause(p, 150);
    const n = await p.locator('#cadres .cadre').count();
    await p.locator('#cadres .cadre').first().click(); await pause(p, 250);
    await colorier(p);
    const ok = await attendre(p, () => !document.getElementById('bravo').hidden, 'sauvegarde abîmée ' + v + ' : pas de bravo', 7000);
    const garde = await p.evaluate(() => { try { const m = JSON.parse(localStorage.getItem('pixel-atelier')); return !!(m && m.fait && m.fait[4] && m.fait[4].soleil && typeof m.fait[7] === 'object' && Array.isArray(m.galerie)); } catch (e) { return false; } });
    if (ok) { await p.click('#suivant'); await p.click('#maison'); await p.click('#maison'); await p.click('#versAtelier'); await p.click('#voir'); await pause(p, 150); }
    dit(n === 12 && ok && garde && p.erreurs.length === 0, 'sauvegarde abîmée ' + v.slice(0, 44) + ' : le jeu repart, se joue et réécrit une mémoire saine' + (p.erreurs.length ? ' → ' + p.erreurs.join(' | ') : ''));
    await p.ctx.close();
  }

  // localStorage interdit
  p = await ouvrir(nav, T, { avant: () => { const refus = () => { throw new DOMException('interdit', 'SecurityError'); }; Storage.prototype.getItem = refus; Storage.prototype.setItem = refus; Storage.prototype.removeItem = refus; } });
  await p.click('.age[data-age="4"]'); await p.locator('#cadres .cadre').first().click(); await pause(p, 250); await colorier(p);
  let ok = await attendre(p, () => !document.getElementById('bravo').hidden, 'localStorage interdit : pas de bravo', 7000);
  if (ok) { await p.click('#suivant'); await pause(p, 300); e = await etat(p); ok = e.i === 1 && e.ecran === 'jeu'; await p.click('#maison'); await p.click('#maison'); await p.click('#versAtelier'); await pause(p, 200);
    const ql = await p.evaluate(() => __pixel.xyLibre(5)); await p.mouse.click(ql.x, ql.y); await p.click('#garder'); await pause(p, 150);
    ok = ok && /mpossible|pas pu/.test(await p.locator('#mot').textContent()); }
  dit(ok && p.erreurs.length === 0, 'localStorage interdit : on joue quand même, l’étape suivante s’ouvre, « Garder » prévient' + (p.erreurs.length ? ' → ' + p.erreurs.join(' | ') : ''));
  await p.ctx.close();

  // pas de voix du tout, puis des voix mais aucune française ; pas d'AudioContext
  for (const cas of ['absente', 'sans-francais']) {
    p = await ouvrir(nav, T, { avant: cas => {
      try { delete window.AudioContext; delete window.webkitAudioContext; } catch (e) { /* rien */ }
      if (cas === 'absente') { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); delete window.SpeechSynthesisUtterance; window.SpeechSynthesisUtterance = undefined; } catch (e) { /* rien */ } }
      else { window.__dits = []; const faux = { getVoices: () => [{ lang: 'en-US', name: 'x' }], cancel() {}, speak(u) { window.__dits.push(u.text); }, addEventListener() {} }; try { Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true }); } catch (e) { /* rien */ } }
    }, arg: cas });
    await p.click('.age[data-age="4"]'); await p.locator('#cadres .cadre').first().click(); await pause(p, 250);
    const redire = await p.locator('#redire').isVisible();
    await colorier(p);
    ok = await attendre(p, () => !document.getElementById('bravo').hidden, 'voix ' + cas + ' : pas de bravo', 7000);
    const dits = await p.evaluate(() => window.__dits || []);
    dit(ok && p.erreurs.length === 0 && (cas === 'absente' ? !redire : (redire && dits.length > 1)), 'voix ' + cas + ' et pas de son : le jeu se joue' + (cas === 'absente' ? ', le bouton « réécouter » est caché' : ', les consignes sont quand même dites (' + dits.length + ' phrases)') + (p.erreurs.length ? ' → ' + p.erreurs.join(' | ') : ''));
    await p.ctx.close();
  }

  // à 4 ans, tout est dit : consigne, couleur, aide, bravo ; et le son coupé fait taire la voix
  p = await ouvrir(nav, T, { avant: () => { window.__dits = []; const faux = { getVoices: () => [], cancel() {}, speak(u) { window.__dits.push(u.text); }, addEventListener() {} }; try { Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true }); } catch (e) { /* rien */ } } });
  await p.click('.age[data-age="4"]'); await pause(p, 100); await p.locator('#cadres .cadre').first().click(); await pause(p, 250);
  e = await etat(p); const autreK = [...new Set(e.cible.split(''))].filter(k => k !== 'J')[0], autreNom = { B: 'bleu', C: 'turquoise', T: 'violet' }[autreK];
  await p.click('#palette .pot[data-c="' + autreK + '"]'); await toucher(p, e.cible.indexOf('J')); await pause(p, 1200);   // l'aide est dite un peu plus d'une demi-seconde après le toucher
  await colorier(p); await attendre(p, () => !document.getElementById('bravo').hidden, 'voix : pas de bravo', 7000); await pause(p, 200);
  let dits = await p.evaluate(() => window.__dits);
  dit(dits.length >= 5 && dits.some(d => /modèle/.test(d)) && dits.some(d => /Touche le cadre/.test(d)) && dits.some(d => d === autreNom) && dits.some(d => /cette case est jaune/.test(d)), 'à 4 ans la voix dit le mur, la consigne, la couleur choisie, l’aide et le bravo (' + dits.length + ' phrases)');
  dit(dits.every(d => !/[«»]|undefined|NaN|null/.test(d)), 'aucune phrase dite ne contient de guillemet ni de valeur vide');
  await p.click('#suivant'); await pause(p, 200); await p.click('#son'); await p.evaluate(() => { window.__dits.length = 0; }); await p.click('#maison'); await p.locator('#cadres .cadre').nth(1).click(); await pause(p, 300);
  dits = await p.evaluate(() => window.__dits); dit(dits.length === 0 && await p.locator('#son').getAttribute('aria-pressed') === 'true', 'son coupé : plus aucune phrase dite, le bouton le montre');
  await p.reload(); await p.waitForSelector('.age'); dit(await p.locator('#son').getAttribute('aria-pressed') === 'true', 'son coupé : le choix est gardé après rechargement');
  await p.ctx.close();

  // sans paquet.js, puis avec : le lien du paquet de cartes
  p = await ouvrir(nav, T, { sansPaquet: true });
  await p.click('.age[data-age="4"]'); await p.locator('#cadres .cadre').first().click(); await pause(p, 250); await colorier(p);
  ok = await attendre(p, () => !document.getElementById('bravo').hidden, 'sans paquet.js : pas de bravo', 7000);
  dit(ok && !(await p.locator('#paquet').isVisible()) && p.erreurs.length === 0, 'sans paquet.js : l’étape se gagne, pas de lien vers un paquet absent' + (p.erreurs.length ? ' → ' + p.erreurs.join(' | ') : ''));
  await p.ctx.close();
  p = await ouvrir(nav, T);
  await p.click('.age[data-age="4"]'); await p.locator('#cadres .cadre').first().click(); await pause(p, 250); await colorier(p);
  await attendre(p, () => !document.getElementById('bravo').hidden, 'avec paquet.js : pas de bravo', 7000);
  const lien = await p.locator('#paquet').isVisible() ? await p.locator('#paquet').getAttribute('href') : '';
  dit(typeof (await p.evaluate(() => window.Paquet && typeof Paquet.donner)) === 'string', 'paquet.js chargé : Paquet.donner existe' + (lien ? ' (lien proposé : ' + lien + ')' : ' (pas de carte cette fois)'));
  await p.ctx.close();

  // mouvement réduit : on joue pareil, sans pluie de carreaux
  p = await ouvrir(nav, T, { calme: true });
  await p.click('.age[data-age="4"]'); await p.locator('#cadres .cadre').first().click(); await pause(p, 250); await colorier(p);
  ok = await attendre(p, () => !document.getElementById('bravo').hidden, 'mouvement réduit : pas de bravo', 4000);
  const anim = await p.evaluate(() => document.getAnimations().filter(a => a.playState === 'running').length + (getComputedStyle(document.getElementById('fete')).display !== 'none' ? 100 : 0));
  dit(ok && anim === 0 && p.erreurs.length === 0, 'mouvement réduit : l’étape se gagne, aucune animation ne tourne (' + anim + ')');
  await p.ctx.close();

  // les tirages changent : la même étape relancée n'est jamais deux fois de suite la même, et une nouvelle partie n'est pas la copie de la précédente
  const debuts = [];
  for (let k = 0; k < 2; k++) {
    p = await ouvrir(nav, T, { avant: TOUT_FAIT });
    const sig = async () => { const x = await etat(p); return JSON.stringify([x.cible, x.fixes, x.question, x.consigne, x.items && x.items.map(y => y.texte), x.etape.de, x.etape.dx, x.etape.dy]); };
    let tout = '';
    for (const [age, n] of [['4', 12], ['7', 15]]) for (let i = 0; i < n; i++) {
      await allerA(p, age, i); const a = await sig(); e = await etat(p);
      await p.click('#maison'); await p.locator('#cadres .cadre').nth(i).click(); await pause(p, 200); const b = await sig();
      await p.click('#maison'); await p.locator('#cadres .cadre').nth(i).click(); await pause(p, 200); const c = await sig();
      tout += a;
      if (k === 0) dit(a !== b && b !== c, 'tirage au sort : ' + age + ' ans, étape ' + (i + 1) + ' (' + e.type + ') change quand on la rejoue');
    }
    debuts.push(tout); await p.ctx.close();
  }
  dit(debuts[0] !== debuts[1], 'tirage au sort : deux parties neuves ne se ressemblent pas');
}

(async () => {
  const nav = await chromium.launch();
  try {
    let premier = true;
    for (const t of TAILLES) { await uneTaille(nav, t, premier); premier = false; }
    if (!process.argv[4] || process.argv[5] === 'tout') { await robot(nav); await tordus(nav); }
  } catch (e) { souci('le script s’est arrêté : ' + (e && e.stack || e)); }
  await nav.close();
  console.log('\nTaille des cases (px) par étape :');
  const lignes = {}; Object.keys(casesMin).forEach(t => Object.keys(casesMin[t]).forEach(k => { (lignes[k] = lignes[k] || {})[t] = casesMin[t][k]; }));
  console.table(lignes);
  if (remarques.length) { console.log('Remarques (sans échec) :'); remarques.forEach(r => console.log('  · ' + r)); }
  console.log(soucis.length ? '\n' + soucis.length + ' souci(s) :\n  - ' + soucis.join('\n  - ') : '\nTout est bon.');
  process.exit(soucis.length ? 1 : 0);
})();
