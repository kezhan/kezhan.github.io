// node outils/jouer.js [adresse] [dossier-captures] [tailles] : joue vraiment le jeu dans Chromium (Playwright), par des clics.
// Chaque étape des deux âges jusqu'au bout, une erreur volontaire par type d'exercice (l'aide doit s'ouvrir, l'étoile ne doit pas venir),
// le tableau magique, la mémoire après rechargement, les paquets de cartes, un robot qui tape au hasard, le jeu sans paquet.js,
// trois tailles d'écran, débordements et tailles des cibles, erreurs de console. Code 1 au moindre souci.
// Le jeu doit être servi depuis la racine du site : python3 -m http.server 8765, puis node jeu-tables/outils/jouer.js
'use strict';
const { chromium } = require('playwright');
const ADR = process.argv[2] || 'http://localhost:8765/jeu-tables/';
const CAP = process.argv[3] || '';
const soucis = [];
const dit = (ok, t) => { if (!ok) soucis.push(t); console.log((ok ? '  ok    ' : '  ECHEC ') + t); };
const TAILLES = [{ nom: 'tablette', w: 1180, h: 820 }, { nom: 'telephone', w: 390, h: 844, tactile: true }, { nom: 'telephone-couche', w: 844, h: 390, tactile: true }];

async function ouvrir(nav, t, opts = {}) {
  const ctx = await nav.newContext({ viewport: { width: t.w, height: t.h }, hasTouch: !!t.tactile, isMobile: !!t.tactile, reducedMotion: opts.calme ? 'reduce' : 'no-preference' });
  const p = await ctx.newPage();
  p.erreurs = [];
  p.on('console', m => { if (m.type() === 'error' && !(opts.sansPaquet && /paquet\.js|Failed to load resource/.test(m.text() + m.location().url))) p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  if (opts.sansPaquet) await p.route('**/cartes/paquet.js', r => r.abort());
  await p.route('**/fonts.g*/**', r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));       // pas de réseau extérieur pendant l'essai
  await p.goto(ADR); await p.waitForSelector('.age');
  await p.evaluate(() => __tables.rythme(0.12));
  return p;
}
const etat = p => p.evaluate(() => { const J = __tables.etat; return { ex: J.ex, gen: J.gen, etoiles: J.etoiles, but: J.but, bloque: J.bloque, fini: J.fini, phase: J.phase, etape: J.etape, bravo: !document.getElementById('bravo').hidden, aide: !document.getElementById('aide').hidden }; });
const libre = p => p.waitForFunction(() => !__tables.etat.bloque || __tables.etat.fini, null, { timeout: 8000 });
const clic = async (p, sel, n = 0) => { await p.locator(sel).nth(n).click(); };
async function taper(p, v) { for (const c of String(v)) await clic(p, '.touche[data-k="' + c + '"]'); await clic(p, '.touche[data-k="ok"]'); }

// mesures : rien ne dépasse de l'écran ni de la scène, et les cibles font au moins 44 px
async function mesurer(p, ou) {
  const r = await p.evaluate(() => {
    const W = innerWidth, H = innerHeight, out = [], sc = document.getElementById('scene').getBoundingClientRect();
    if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1) out.push('la page défile');
    const scene = document.getElementById('scene');
    if (scene.scrollHeight > scene.clientHeight + 2) out.push('la scène est trop pleine (' + scene.scrollHeight + ' > ' + scene.clientHeight + ')');
    if (scene.scrollWidth > scene.clientWidth + 2) out.push('la scène déborde en largeur (' + scene.scrollWidth + ' > ' + scene.clientWidth + ')');
    let petit = 99;
    document.querySelectorAll('#jeu button, #barre button, #barre a').forEach(b => {
      const q = b.getBoundingClientRect(); if (!q.width || getComputedStyle(b).visibility === 'hidden') return;
      if (q.left < -1 || q.top < -1 || q.right > W + 1 || q.bottom > H + 1) out.push('hors écran : ' + (b.className || b.id));
      if (scene.contains(b) && (q.top < sc.top - 1 || q.bottom > sc.bottom + 1)) out.push('coupé par la scène : ' + b.className);
      petit = Math.min(petit, q.width, q.height);
      if (Math.min(q.width, q.height) < 43.5) out.push('cible de ' + Math.round(Math.min(q.width, q.height)) + ' px : ' + (b.className || b.id));
    });
    const ai = document.getElementById('aide').getBoundingClientRect(); if (ai.width && (ai.left < 0 || ai.right > W + 1 || ai.bottom > H + 1)) out.push('aide hors écran');
    const c = document.getElementById('consigne'); if (c.scrollWidth > c.clientWidth + 1) out.push('consigne coupée');
    return [...new Set(out)];
  });
  r.forEach(x => soucis.push(ou + ' : ' + x));
  return r;
}

// Résoudre l'exercice affiché, par des clics. erreur = true : se tromper d'abord, exprès, et vérifier que l'aide s'ouvre.
async function resoudre(p, erreur, ou) {
  const e = await etat(p), ex = e.ex, t = ex.t;
  const aideOuverte = async quoi => { const a = await etat(p); if (!a.aide) soucis.push(ou + ' : pas d’aide après une erreur (' + quoi + ')'); if (CAP && ou) { await p.waitForTimeout(450); await p.screenshot({ path: CAP + '/' + ou + '-aide-' + quoi + '.png' }); } await libre(p); };
  if (t === 'mettre' || t === 'autant') {
    for (let i = 0; i < ex.n + (erreur ? 1 : 0); i++) await clic(p, '.etagere .ing');
    await clic(p, '.gros');
    if (erreur) { await aideOuverte(t); await clic(p, '.dedans .ing'); await clic(p, '.gros'); }
  } else if (t === 'combien' || t === 'plusun' || t === 'double') {
    await p.waitForTimeout(80);
    if (t === 'combien' && !erreur) await clic(p, '.bocal .ing');       // toucher pour compter ne casse rien
    if (erreur) { await clic(p, '.nombre:not([data-v="' + ex.rep + '"])'); await aideOuverte(t); }
    await clic(p, '.nombre[data-v="' + ex.rep + '"]');
  } else if (t === 'paires') {
    if (erreur) { await clic(p, '.tas .chauss[data-m="0"]'); await clic(p, '.tas .chauss[data-m="1"]'); }   // deux chaussettes différentes : rien ne se passe
    for (let m = 0; m < ex.p; m++) { await clic(p, '.tas .chauss[data-m="' + m + '"]'); await clic(p, '.tas .chauss[data-m="' + m + '"]:not(.pris)'); }
    await p.waitForSelector('.nombre'); await p.waitForTimeout(80);
    if (erreur) { await clic(p, '.nombre:not([data-v="' + ex.rep + '"])'); await aideOuverte(t); }
    await clic(p, '.nombre[data-v="' + ex.rep + '"]');
  } else if (t === 'sauts') {
    if (erreur) { await clic(p, '.nenu', 0); await aideOuverte(t); }
    for (const v of ex.rep) { await clic(p, '.nenu', v - 1); }
  } else if (t === 'partage') {
    if (erreur) {
      for (let i = 0; i < ex.total; i++) await clic(p, '.donner', 0);
      await clic(p, '.gros'); await aideOuverte(t);
      for (let k = 1; k < ex.parts; k++) for (let i = 0; i < ex.rep; i++) { await clic(p, '.reprendre', 0); await clic(p, '.donner', k); }
    } else for (let i = 0; i < ex.total; i++) await clic(p, '.donner', i % ex.parts);
    await clic(p, '.gros'); await p.waitForSelector('.nombre'); await p.waitForTimeout(80);
    await clic(p, '.nombre[data-v="' + ex.rep + '"]');
  } else if (t === 'rect') {
    if (erreur) { await clic(p, '.case', (ex.b - 1) * 6 + (ex.a - 1)); await clic(p, '.gros'); await aideOuverte(t); }   // b rangées de a : le piège
    await clic(p, '.case', (ex.a - 1) * 6 + (ex.b - 1)); await clic(p, '.gros');
    await p.waitForSelector('.touche');
    if (erreur) { await taper(p, ex.rep + 1); await aideOuverte(t + '-produit'); }
    await taper(p, ex.rep);
  } else if (t === 'doigts') {
    if (erreur) { await clic(p, '.doigt', ex.k === 10 ? 0 : ex.k); await aideOuverte(t); }
    await clic(p, '.doigt', ex.k - 1); await p.waitForSelector('.touche');
    if (erreur) { await taper(p, ex.rep + 9); await aideOuverte(t + '-produit'); }
    await taper(p, ex.rep);
  } else {   // groupes, fois, horloge, tourne, egal, trou, division : le clavier
    if (t === 'fois' && !ex.vue && !erreur && ex.rep % 2) await clic(p, '.indice');   // l'indice, de temps en temps
    if (erreur) { await taper(p, ex.rep + 1); await aideOuverte(t); }
    await taper(p, ex.rep);
  }
  return e;
}
async function exerciceSuivant(p, gen) { await p.waitForFunction(g => __tables.etat.gen !== g || !document.getElementById('bravo').hidden, gen, { timeout: 15000 }); }

async function jouerAge(p, age, taille, types) {
  await clic(p, '.age[data-age="' + age + '"]');
  const n = await p.evaluate(a => Tables.ETAPES[a].length, age);
  if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-carte' + age + '-debut.png' });
  for (let i = 0; i < n; i++) {
    if (i + 1 < n) dit(await p.locator('.potion').nth(i + 1).isDisabled(), age + ' ans, potion ' + (i + 2) + ' fermée tant que la ' + (i + 1) + ' n’est pas réussie');
    await clic(p, '.potion[data-i="' + i + '"]');
    let tours = 0, aides = 0, premiereVue = {}, dette = false;
    for (;;) {
      await p.waitForFunction(() => __tables.etat.ex && document.getElementById('vue').children.length > 0);
      const avant = await etat(p), t = avant.ex.t, ou = taille.nom + '-' + age + '-' + (i + 1);
      const erreur = !types[t];           // la première fois qu'on rencontre un type d'exercice : on se trompe exprès
      types[t] = 1;
      if (!premiereVue[t]) { premiereVue[t] = 1; await p.waitForTimeout(260); const m = await mesurer(p, ou + '-' + t); if (CAP) await p.screenshot({ path: CAP + '/' + ou + '-' + t + '.png' }); }
      await resoudre(p, erreur, ou);
      if (erreur) { aides++; await p.waitForTimeout(150); const m2 = await mesurer(p, ou + '-' + t + ' (avec l’aide)'); }
      await p.waitForFunction(() => __tables.etat.fini, null, { timeout: 8000 });
      const apres = await etat(p);
      if (erreur && apres.etoiles !== avant.etoiles) soucis.push(ou + ' : une étoile malgré l’erreur (' + t + ')');
      if (!erreur && dette && apres.etoiles !== avant.etoiles) soucis.push(ou + ' : une étoile juste après une erreur, à 4 ans (' + t + ')');
      if (!erreur && !dette && apres.etoiles !== avant.etoiles + 1) soucis.push(ou + ' : pas d’étoile pour une réussite du premier coup (' + t + ')');
      if (!erreur && dette) aides++;      // l'exercice de rattrapage, sans étoile
      dette = age === '4' && erreur;
      tours++;
      await exerciceSuivant(p, apres.gen);
      if ((await etat(p)).bravo) break;
      if (tours > 40) { soucis.push(ou + ' : étape sans fin'); break; }
    }
    const but = await p.evaluate(a => Tables.ETAPES[a[0]][a[1]].nb, [age, i]);
    const paquets = await p.evaluate(a => (JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}').paquets || 0), age);
    const lien = await p.locator('#paquet').isVisible();
    dit(tours === but + aides && paquets === i + 1 && lien, age + ' ans, potion ' + (i + 1) + ' : ' + tours + ' exercices (' + aides + ' sans étoile : erreur volontaire, rattrapage) pour ' + but + ' étoiles, paquet n° ' + paquets + (lien ? ' offert' : ' NON offert'));
    if (CAP && (i === 0 || i === n - 1)) { await p.waitForTimeout(300); await p.screenshot({ path: CAP + '/' + taille.nom + '-' + age + '-bravo' + (i + 1) + '.png' }); }
    if (i % 2 === 0 && i + 1 < n) { await clic(p, '#suite'); await clic(p, '#maison'); } else await clic(p, '#versCarte');
  }
  dit(await p.locator('.potion.fait').count() === n, age + ' ans : les ' + n + ' potions sont marquées réussies');
  if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-carte' + age + '-fin.png' });
}

(async () => {
  const nav = await chromium.launch();
  for (const taille of TAILLES.filter(x => !process.argv[4] || process.argv[4].split(',').indexOf(x.nom) >= 0)) {
    console.log(taille.nom + ' ' + taille.w + ' × ' + taille.h);
    const p = await ouvrir(nav, taille), avant = soucis.length;
    if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-accueil.png' });
    const types = {};
    await jouerAge(p, '4', taille, types);
    await clic(p, '#changer');
    await jouerAge(p, '7', taille, types);
    dit(Object.keys(types).length === 17, Object.keys(types).length + ' types d’exercices joués, chacun avec une erreur volontaire puis son aide');

    // rejouer une potion déjà réussie : pas de deuxième paquet
    await clic(p, '.potion[data-i="0"]');
    for (;;) { const e = await resoudre(p, false, ''); await p.waitForFunction(() => __tables.etat.fini); await exerciceSuivant(p, e.gen); if ((await etat(p)).bravo) break; }
    dit(await p.evaluate(() => JSON.parse(localStorage.getItem('cartes-album-7')).paquets) === 12 && !(await p.locator('#paquet').isVisible()), 'potion rejouée : toujours 12 paquets, pas de nouveau paquet annoncé');
    await clic(p, '#versCarte');

    // le tableau magique : dix questions, une erreur volontaire à la deuxième, qui doit revenir
    await clic(p, '#versTableau');
    let rate = '', revenu = false, q = 0;
    for (;;) {
      await p.waitForFunction(() => document.querySelector('#vue .equation'));
      const e = await etat(p);
      if (q === 0) { await p.waitForTimeout(450); await mesurer(p, taille.nom + '-tableau'); if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-tableau.png' }); }
      if (e.ex.revient && e.ex.fait === rate) revenu = true;
      if (q === 1) rate = e.ex.fait;
      await resoudre(p, q === 1, q === 1 ? taille.nom + '-tableau' : '');
      await p.waitForFunction(() => __tables.etat.fini); q++;
      await exerciceSuivant(p, e.gen);
      if ((await etat(p)).bravo) break;
      if (q > 20) { soucis.push('tableau sans fin'); break; }
    }
    const m = await p.evaluate(() => JSON.parse(localStorage.getItem('tables-progres')));
    dit(revenu && q >= 10 && q <= 14 && m.srs[rate] && m.srs[rate].r >= 0, 'tableau magique : ' + q + ' questions, ' + rate.replace('x', ' × ') + ' raté exprès puis reposé dans la même série');
    if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-tableau-fin.png' });
    // la mémoire survit au rechargement
    await p.reload(); await p.waitForSelector('.age'); await clic(p, '.age[data-age="7"]');
    const colories = await p.evaluate(() => { __tables.tableau(); return document.querySelectorAll('#cote .p:not(.b0)').length; });
    dit(await p.evaluate(() => __tables.memoire().fait['7'].filter(Boolean).length) === 12 && colories >= 8, 'après rechargement : 12 potions gardées, ' + colories + ' cases du tableau coloriées');
    dit(soucis.length === avant, 'aucun débordement, aucune cible de moins de 44 px, aucune aide manquante');
    dit(!p.erreurs.length, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
    await p.context().close();
  }

  // un robot qui tape au hasard ne doit pas réussir
  console.log('au hasard');
  for (const [age, etape] of [['4', 1], ['4', 6], ['4', 8], ['7', 2], ['7', 7]]) {
    const p = await ouvrir(nav, TAILLES[0]);
    await clic(p, '.age[data-age="' + age + '"]'); await p.evaluate(e => __tables.etape(e), etape);
    let taps = 0;
    for (let i = 0; i < 150 && !(await etat(p)).bravo; i++) {
      const b = p.locator('#jeu button:visible:not(:disabled)'), n = await b.count();
      if (n) { await b.nth(Math.floor(Math.random() * n)).click({ timeout: 800 }).catch(() => {}); taps++; }
      await p.waitForTimeout(25);
    }
    const e = await etat(p);
    dit(!e.bravo && e.etoiles < e.but, age + ' ans, potion ' + (etape + 1) + ' : ' + taps + ' touches au hasard, ' + e.etoiles + ' étoile(s) sur ' + e.but + ', étape non réussie');
    await p.context().close();
  }

  // sans paquet.js (jeu ouvert seul), et avec « moins d'animations »
  console.log('sans paquet.js, mouvements réduits');
  const p = await ouvrir(nav, TAILLES[0], { sansPaquet: true, calme: true });
  await clic(p, '.age[data-age="4"]'); await clic(p, '.potion[data-i="0"]');
  for (;;) { const e = await resoudre(p, false, ''); await p.waitForFunction(() => __tables.etat.fini); await exerciceSuivant(p, e.gen); if ((await etat(p)).bravo) break; }
  dit(!(await p.locator('#paquet').isVisible()) && await p.evaluate(() => typeof Paquet === 'undefined' && __tables.memoire().fait['4'][0] === true), 'sans paquet.js : la potion se termine, aucun paquet annoncé');
  const anim = await p.evaluate(() => { __tables.etape(7); return getComputedStyle(document.querySelector('.sauteuse')).transitionDuration; });
  dit(parseFloat(anim) < 0.01 && !p.erreurs.length, 'mouvements réduits : transitions à ' + anim + ', aucune erreur');
  await nav.close();

  console.log('\n' + (soucis.length ? soucis.length + ' souci(s) :\n  ' + [...new Set(soucis)].join('\n  ') : 'Tout est bon.'));
  process.exit(soucis.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(1); });
