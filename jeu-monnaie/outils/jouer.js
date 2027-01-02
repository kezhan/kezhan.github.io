// node jeu-monnaie/outils/jouer.js [adresse] [dossier-captures] [tailles] : joue vraiment le jeu dans Chromium (Playwright),
// par de vrais clics (souris) ou touchers (écrans tactiles), aux cinq tailles : tablette 1180 × 820, tablette-debout 820 × 1180,
// tablette-4-3 1024 × 768, telephone-couche 844 × 390 et telephone 390 × 844 (les deux dernières au doigt),
// ou une autre taille : 320x568.
//   – les six marches (★ puis 1 à 5) et toutes leurs étapes jusqu'au bout, une erreur volontaire par type d'exercice : l'aide doit s'ouvrir et expliquer,
//     l'étoile ne doit pas venir ; jusqu'à la marche 2 la consigne et l'aide doivent être dites à voix haute ;
//   – débordements, éléments hors écran, cibles de moins de 44 px, texte coupé, typographie française, erreurs de console ;
//   – paquets de cartes, mémoire après rechargement, bouton retour, double toucher, deux doigts à la fois,
//     sauvegarde abîmée, localStorage interdit, son coupé, pas de voix, mouvement réduit, paquet.js absent ;
//   – un robot qui tape au hasard ne doit finir aucune étape ; les tirages doivent varier d'une partie à l'autre.
// Code de sortie 1 au moindre souci. Le site doit être servi depuis sa racine :
//   python3 -m http.server 8765      puis      node jeu-monnaie/outils/jouer.js
//   node jeu-monnaie/outils/jouer.js http://localhost:8765/jeu-monnaie/ /tmp/captures tablette,telephone
// Le troisième argument peut aussi contenir « divers » (les essais hors parcours, ou l'un d'eux : hasard, doigts, pannes) et des marches (m0 à m5) : tablette,m1,m2 ; sans lui, tout est joué.
// LANGUE=en dans l'environnement : le même parcours en anglais.
'use strict';
const { chromium } = require('playwright');
const ADR = process.argv[2] || 'http://localhost:8765/jeu-monnaie/';
const CAP = process.argv[3] || '';
const MOTS = process.argv[4] ? process.argv[4].split(',') : [];
const MARCHES = MOTS.filter(c => /^m[0-5]$/.test(c)).map(c => +c[1]);
const CHOIX = MOTS.some(c => !/^m[0-5]$/.test(c)) ? MOTS : null;
const soucis = [];
const journal = [];
const TAILLES = [
  { nom: 'tablette', w: 1180, h: 820 }, { nom: 'tablette-debout', w: 820, h: 1180 }, { nom: 'tablette-4-3', w: 1024, h: 768 },
  { nom: 'telephone-couche', w: 844, h: 390, tactile: true }, { nom: 'telephone', w: 390, h: 844, tactile: true }
];
const TYPES = ['compte', 'donne', 'plus', 'tri', 'un', 'partage', 'touche', 'vaut', 'total', 'paye', 'facons', 'compare', 'addition', 'soustraction', 'rends', 'double', 'moitie', 'probleme', 'prix', 'lots', 'bourses', 'apeupres'];
const sorte = ex => ex.t + (ex.genre ? '-' + ex.genre : '');

function Rapport(nom) {
  const lignes = [];
  return { dit(ok, t) { if (!ok) soucis.push(nom + ' : ' + t); lignes.push((ok ? '  ok    ' : '  ECHEC ') + t); }, souci(t) { soucis.push(nom + ' : ' + t); lignes.push('  ECHEC ' + t); }, fin() { journal.push(nom + '\n' + lignes.join('\n')); console.log(nom + '\n' + lignes.join('\n')); } };
}

async function ouvrir(nav, t, opts = {}) {
  const ctx = await nav.newContext({ viewport: { width: t.w, height: t.h }, hasTouch: !!t.tactile, isMobile: !!t.tactile, reducedMotion: opts.calme ? 'reduce' : 'no-preference' });
  const p = await ctx.newPage();
  p.tactile = !!t.tactile; p.erreurs = [];
  p.on('console', m => { if (m.type() === 'error' && !(opts.sansPaquet && /paquet\.js|Failed to load resource/.test(m.text() + m.location().url))) p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  if (opts.sansPaquet) await p.route('**/cartes/paquet.js', r => r.abort());
  await p.route(/fonts\.g/, r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));       // pas de réseau extérieur pendant l'essai
  // la voix et les sons sont écoutés : ce qui est dit, combien de notes sont jouées
  if (process.env.LANGUE) await p.addInitScript(l => { try { localStorage.setItem('joueurs-langue', JSON.stringify({ l })); } catch (e) { } }, process.env.LANGUE);
  await p.addInitScript(o => {
    if (o.vite) { const st = window.setTimeout; window.setTimeout = (f, ms, ...a) => st(f, ms > 600 ? ms / 4 : ms, ...a); }      // le parcours : les attentes du jeu sont raccourcies
    window.__dit = []; window.__notes = 0;
    if (o.sansVoix === 'absente') { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); } catch (e) { } try { delete window.SpeechSynthesisUtterance; } catch (e) { } }
    else if (window.speechSynthesis) {
      const S = Object.getPrototypeOf(speechSynthesis);
      S.speak = function (u) { window.__dit.push(u.text); };
      if (o.sansVoix === 'muette') S.getVoices = function () { return []; };
      if (o.sansVoix === 'anglaise') S.getVoices = function () { return [{ lang: 'en-US', name: 'Samantha' }]; };
    }
    const AC = window.AudioContext || window.webkitAudioContext;
    if (AC) { const co = AC.prototype.createOscillator; AC.prototype.createOscillator = function () { window.__notes++; return co.apply(this, arguments); }; }
    if (o.sansStockage) {
      const non = function () { throw new DOMException('interdit', 'SecurityError'); };
      Storage.prototype.getItem = non; Storage.prototype.setItem = non; Storage.prototype.removeItem = non;
      if (o.sansStockage === 'total') Object.defineProperty(window, 'localStorage', { get: non, configurable: true });
    }
    if (o.stockage && !sessionStorage.getItem('__pose')) { sessionStorage.setItem('__pose', '1'); for (const k in o.stockage) localStorage.setItem(k, o.stockage[k]); }
  }, { sansVoix: opts.sansVoix || '', sansStockage: opts.sansStockage || '', stockage: opts.stockage || null, vite: !!opts.vite });
  await p.goto(ADR + (opts.requete || '')); await p.waitForSelector('.age');
  return p;
}
const etat = p => p.evaluate(() => {
  const e = JeuMonnaie.etat(), x = JeuMonnaie.exercice();
  return Object.assign(e, { ex: x, dette: e.dette === undefined ? (e.repare ? 1 : 0) : e.dette, bravo: !document.getElementById('bravo').hidden, aide: !document.getElementById('aide').hidden, mot: !document.getElementById('mot').hidden });
});
async function clic(p, sel, n = 0) { const l = p.locator(sel).nth(n); if (p.tactile) await l.tap(); else await l.click(); if (sel.startsWith('.age')) await p.waitForTimeout(400); }   // la carte des étapes ignore les touchers pendant 0,35 s
// aller à une étape : la porte, puis la marche où elle se trouve
async function vers(p, age, k) {
  await clic(p, '.age[data-age="' + age + '"]');
  const m = await p.evaluate(a => a[0] === 4 ? 0 : Monnaie.MARCHES.findIndex((l, i) => i && l.indexOf(a[1]) >= 0), [age, k]);
  if ((await p.evaluate(() => JeuMonnaie.etat().marche)) !== m) { await p.waitForTimeout(400); await clic(p, '.marche[data-m="' + m + '"]'); }
  if (k !== undefined) await clic(p, '.etape[data-k="' + k + '"]');
}
const marquer = p => p.evaluate(() => { window.__vu = JeuMonnaie.exercice(); });
const suivant = p => p.waitForFunction(() => (JeuMonnaie.exercice() !== window.__vu && !JeuMonnaie.etat().occupe) || !document.getElementById('bravo').hidden, null, { timeout: 12000 });
const issue = p => p.waitForFunction(() => !document.getElementById('aide').hidden || !document.getElementById('mot').hidden || !document.getElementById('bravo').hidden, null, { timeout: 6000 });

// rien ne dépasse de l'écran, rien n'est coupé, les cibles font au moins 44 px, la typographie est française
async function mesurer(p, R, ou) {
  const r = await p.evaluate(() => {
    const W = innerWidth, H = innerHeight, out = [];
    const vu = el => { const q = el.getBoundingClientRect(), s = getComputedStyle(el); return q.width > 0 && q.height > 0 && s.visibility !== 'hidden' && !el.closest('[hidden]') ? q : null; };
    const nom = el => el.id ? '#' + el.id : '.' + String(el.className.baseVal === undefined ? el.className : el.className.baseVal).trim().split(/\s+/).join('.');
    if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1) out.push('la page défile');
    const bravo = !document.getElementById('bravo').hidden;
    // cibles : taille et place
    document.querySelectorAll('button, a, .plateau[role=button]').forEach(b => {
      const q = vu(b); if (!q) return;
      if (q.left < -1 || q.top < -1 || q.right > W + 1 || q.bottom > H + 1) out.push('hors écran : ' + nom(b) + ' (' + [q.left, q.top, q.right, q.bottom].map(Math.round) + ')');
      if (Math.min(q.width, q.height) < 43.5) out.push('cible de ' + Math.round(q.width) + ' × ' + Math.round(q.height) + ' px : ' + nom(b));
    });
    // dessins et textes du jeu : entièrement à l'écran
    document.querySelectorAll('#consigne, #mot, #aide, #scene .sou, #scene .objet, #scene .etiq, #scene .marchand, #scene .tirelire, #scene .operation, #scene .bourse-vue, #marches, #reponse .sou, #reponse .objet, #reponse .etiq, #reponse .compteur, .carton, .carton *, #accueil h1, #accueil .histoire, #heros, #etapes .nom, #carteTitre').forEach(el => {
      const q = vu(el); if (!q) return;
      if (el.closest('.carton') && el.closest('#bravoDessin')) return;
      if (el.closest('#etapes')) { const li = document.getElementById('etapes').getBoundingClientRect(); if (q.bottom > li.bottom + 1 || q.top < li.top - 1) return; }   // la liste des étapes peut défiler sur un téléphone
      if (q.left < -1.5 || q.top < -1.5 || q.right > W + 1.5 || q.bottom > H + 1.5) out.push('dépasse de l’écran : ' + nom(el) + ' (' + [q.left, q.top, q.right, q.bottom].map(Math.round) + ')');
    });
    // texte coupé
    document.querySelectorAll('#consigne, #ardoise, #mot, #aideTexte, #aide, .etape .nom, .mots .carte, .etiq b, .age span, #bravoTitre, .operation, .compteur, .bourse-vue b, .num, .ecran').forEach(el => {
      if (!vu(el)) return;
      if (el.scrollWidth > el.clientWidth + 1 || el.scrollHeight > el.clientHeight + 2) out.push('texte coupé : ' + nom(el) + ' « ' + el.textContent.slice(0, 30) + ' »');
    });
    // les éléments d'une même scène ne se montent pas dessus : l'ardoise, la scène et la zone de réponse
    if (!document.getElementById('jeu').hidden && !bravo) {
      const sc = document.getElementById('scene').getBoundingClientRect(), re = document.getElementById('reponse').getBoundingClientRect(), ha = document.getElementById('ardoise').getBoundingClientRect();
      document.querySelectorAll('#scene .sou, #scene .article, #scene .cagette, #scene .coffre, #scene .tapis, #scene .etals, #scene .tas-commun, #scene .client, #scene .operation, #scene .bourse-vue').forEach(el => {
        const q = vu(el); if (!q) return;
        if (q.top < sc.top - 3 || q.bottom > sc.bottom + 3 || q.left < sc.left - 3 || q.right > sc.right + 3) out.push('sort de la scène : ' + nom(el) + ' (' + [q.left - sc.left, q.top - sc.top, q.right - sc.right, q.bottom - sc.bottom].map(Math.round) + ')');
        if (q.top < ha.bottom - 3 && q.bottom > ha.top && q.left < ha.right && q.right > ha.left) out.push('passe sous l’ardoise : ' + nom(el));
      });
      document.querySelectorAll('#reponse button, #reponse .plateau').forEach(el => {
        const q = vu(el); if (!q) return;
        if (q.top < re.top - 3 || q.bottom > re.bottom + 3 || q.left < re.left - 3 || q.right > re.right + 3) out.push('sort de la zone de réponse : ' + nom(el));
      });
      // l'aide ouverte : entière à l'écran, son bouton visible
      const ai = document.getElementById('aide');
      if (!ai.hidden) { const q = ai.getBoundingClientRect(), c = document.getElementById('compris').getBoundingClientRect(); if (q.left < 0 || q.right > W + 1 || q.bottom > H + 1 || c.bottom > H) out.push('aide hors écran'); }
    }
    // une bourse reste dans sa carte
    document.querySelectorAll('.bourses .sou').forEach(el => { const q = vu(el), c = el.closest('.carte').getBoundingClientRect(); if (q && (q.left < c.left || q.right > c.right || q.top < c.top || q.bottom > c.bottom + 2)) out.push('une pièce sort de sa bourse'); });
    // typographie française dans tout ce qui est écrit à l'écran
    const texte = [...document.querySelectorAll('#barre, main > section:not([hidden]), #bravo:not([hidden])')].map(e => e.innerText).join('\n') + '\n' + [...document.querySelectorAll('[aria-label]')].map(e => e.getAttribute('aria-label')).join('\n');
    let m; const fr = !window.Langues || Langues.langue === 'fr';      // dans une autre langue, sa typographie à elle
    if (fr && (m = texte.match(/.{0,12}[^\s\u00a0\u202f][ ]?[?!;](?!\S)/))) { if (/[^\u00a0\u202f][?!;]$/.test(m[0])) out.push('espace insécable manquante : « ' + m[0] + ' »'); }
    if (fr && (m = texte.match(/.{0,12}[^\u00a0\u202f\n] ?:(?=\s|$)/))) out.push('espace insécable manquante avant « : » : « ' + m[0] + ' »');
    if (fr && (m = texte.match(/.{0,8}\d[ ]?€/))) out.push('espace insécable manquante avant € : « ' + m[0] + ' »');
    if (fr && (m = texte.match(/.{0,12}[a-zéèêàùç]'[a-zéèêàœ].{0,6}/i))) out.push('apostrophe droite : « ' + m[0] + ' »');
    if (fr && (m = texte.match(/.{0,10}\d[.]\d\d? ?€/))) out.push('point décimal : « ' + m[0] + ' »');
    if ((m = texte.match(/.{0,10}(undefined|NaN|null|\[object).{0,10}/))) out.push('texte abîmé : « ' + m[0] + ' »');
    if (fr && (m = texte.match(/\b1 (centimes|euros|pièces)\b|\b[2-9]\d* (centime|euro|pièce)\b(?!s)/))) out.push('accord : « ' + m[0] + ' »');
    return [...new Set(out)];
  });
  r.forEach(x => R.souci(ou + ' : ' + x));
  return r;
}

/* ───────────── résoudre l'exercice affiché, par des clics ───────────── */
const TAPE = async (p, n, v) => { for (const c of v ? Math.floor(n / 100) + (n % 100 ? ',' + ('0' + n % 100).slice(-2) : '') : String(n)) await clic(p, '.clavier [data-n="' + c + '"]'); await clic(p, '.clavier [data-n="ok"]'); };
async function poseTas(p, m, z) { for (const v of Object.keys(m)) for (let i = 0; i < m[v]; i++) await clic(p, '.bourse .tas[data-v="' + v + '"]:not(.pris)'); }
// rend true si l'exercice est fini (réussi), false s'il a été remplacé après une erreur
async function repondre(p, ex, faux) {
  const t = ex.t;
  if (ex.mode === 'bande') { await clic(p, '.num[data-n="' + (faux ? (ex.solution % ex.bande) + 1 : ex.solution) + '"]'); return !faux; }
  if (ex.mode === 'choix') { await clic(p, '.carte[data-i="' + (faux ? (ex.solution + 1) % (ex.paniers || ex.valeurs || ex.prix).length : ex.solution) + '"]'); return !faux; }
  if (ex.mode === 'clavier') { await TAPE(p, faux ? ex.solution + 1 : ex.solution, ex.unite === 'v'); return !faux; }
  if (ex.mode === 'tri') {
    if (faux) { const f = (await etat(p)).file[0]; await clic(p, '.boite:not(.' + f.cat + ')'); return false; }
    for (let i = 0; i < 12; i++) { const f = (await etat(p)).file; if (!f.length) break; await clic(p, '.boite.' + f[0].cat); await p.waitForTimeout(60); }
    return true;
  }
  if (t === 'partage') {
    if (faux) { for (let i = 0; i < ex.total; i++) await clic(p, '.plateau[data-z="0"] .ami'); await clic(p, '#valider'); return false; }
    const pose = await p.evaluate(() => [...document.querySelectorAll('.plateau')].map(x => x.querySelectorAll('.pris-b').length));
    for (let i = pose[0]; i > ex.total / 2; i--) await clic(p, '.plateau[data-z="0"] .pris-b');
    for (let z = 0; z < 2; z++) for (let i = Math.min(pose[z], ex.total / 2); i < ex.total / 2; i++) await clic(p, '.plateau[data-z="' + z + '"] .ami');
    await clic(p, '#valider'); return true;
  }
  if (t === 'facons') {
    const pose = await p.evaluate(() => [...document.querySelectorAll('.plateau')].map(x => x.querySelectorAll('.pris-b').length));
    if (!pose[0]) await poseTas(p, ex.solution[0]);
    if (faux) { await clic(p, '#valider'); return false; }       // le deuxième plateau est resté vide
    await clic(p, '.plateau[data-z="1"] .lab'); await poseTas(p, ex.solution[1]);
    await clic(p, '#valider'); return true;
  }
  // donne, paye, rends : le compte juste ; l'erreur : une pièce de moins
  const sol = Object.assign({}, ex.solution[0]), v0 = Object.keys(sol)[0];
  const deja = await p.locator('.plateau .pris-b').count();
  if (faux) { sol[v0]--; await poseTas(p, sol); await clic(p, '#valider'); return false; }
  if (deja) await clic(p, '.bourse .tas[data-v="' + v0 + '"]:not(.pris)'); else await poseTas(p, sol);
  await clic(p, '#valider'); return true;
}

async function jouerEtape(p, R, age, k, taille, types, opts = {}) {
  const ou0 = taille.nom + '-' + age + '-' + (k + 1);
  let tours = 0, sansEtoile = 0, vus = {};
  await p.waitForTimeout(450);      // le jeu ignore les touchers pendant 0,4 s à l'ouverture d'une étape (double toucher)
  for (;;) {
    await p.waitForFunction(() => JeuMonnaie.exercice() && document.getElementById('reponse').children.length > 0 && !JeuMonnaie.etat().occupe);
    const avant = await etat(p), ex = avant.ex, t = sorte(ex), ou = ou0 + '-' + t;
    const erreur = !opts.sansErreur && !types[t];        // la première fois qu'on rencontre un type d'exercice : on se trompe exprès
    types[t] = (types[t] || 0) + 1;
    if (avant.marche < 3 && !opts.muet) { const d = await p.evaluate(() => window.__dit.slice(-1)[0] || ''); if (!d || /[€<>]/.test(d) || d.length < 8) R.souci(ou + ' : consigne non dite à voix haute (« ' + d + ' »)'); }
    if (!vus[t] && !opts.sansMesure) { vus[t] = 1; await p.waitForTimeout(520); await mesurer(p, R, ou); if (CAP) await p.screenshot({ path: CAP + '/' + ou + '.png' }); }
    await marquer(p);
    let etoileAttendue = !erreur && !avant.dette;
    if (erreur) {
      const nDit = await p.evaluate(() => window.__dit.length);
      await repondre(p, ex, true);
      await issue(p);
      const a = await etat(p);
      if (!a.aide) R.souci(ou + ' : pas d’aide après une erreur');
      else {
        const txt = await p.evaluate(() => document.getElementById('aideTexte').textContent);
        if (txt.replace(/\s/g, '').length < 12 || !/\d|orange|jaune|rouge|petite|grande/.test(txt)) R.souci(ou + ' : l’aide n’explique rien (« ' + txt + ' »)');
        if (avant.marche < 3) { const d = await p.evaluate(n => window.__dit.slice(n).join(' | '), nDit); if (d.length < 10) R.souci(ou + ' : aide non dite à voix haute'); }
        await p.waitForTimeout(650); await mesurer(p, R, ou + ' (aide)');
        if (CAP) await p.screenshot({ path: CAP + '/' + ou + '-aide.png' });
      }
      if (a.etoiles !== avant.etoiles) R.souci(ou + ' : une étoile malgré l’erreur');
      await clic(p, '#compris');
      const reste = ex.mode === 'monnaie' || ex.mode === 'tri';
      if (reste) { await p.waitForFunction(() => !JeuMonnaie.etat().occupe); await repondre(p, ex, false); await issue(p); }
      else { await suivant(p); sansEtoile++; tours++; continue; }
    } else { await repondre(p, ex, false); await issue(p); }
    const apres = await etat(p);
    if (apres.aide) { R.souci(ou + ' : la bonne réponse est refusée'); await clic(p, '#compris'); if (++tours > 40) break; continue; }
    if (etoileAttendue && apres.etoiles !== avant.etoiles + 1) R.souci(ou + ' : pas d’étoile pour une réussite du premier coup');
    if (!etoileAttendue && apres.etoiles !== avant.etoiles) R.souci(ou + ' : une étoile alors qu’il y a eu une erreur (' + (erreur ? 'dans cet exercice' : 'juste avant') + ')');
    if (!etoileAttendue) sansEtoile++;
    if (opts.captureMot && CAP && !vus.mot) { vus.mot = 1; await p.waitForTimeout(300); await p.screenshot({ path: CAP + '/' + ou + '-reussi.png' }); }
    tours++;
    await suivant(p);
    if ((await etat(p)).bravo) break;
    if (tours > 40) { R.souci(ou0 + ' : étape sans fin'); break; }
  }
  return { tours, sansEtoile, vus };
}

async function jouerMarche(p, R, m, taille, types) {
  const age = m ? 7 : 4, nom = m ? 'marche ' + m : 'marche ★';
  await clic(p, '.age[data-age="' + age + '"]'); await p.waitForTimeout(400); await clic(p, '.marche[data-m="' + m + '"]');
  await p.waitForTimeout(700); await mesurer(p, R, taille.nom + '-carte' + m);
  if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-carte' + m + '-debut.png' });
  const liste = await p.evaluate(m => Monnaie.MARCHES[m], m), lot = a => JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}').paquets || 0;
  R.dit(await p.locator('.etape').count() === liste.length && await p.locator('.marche').count() === 6 && await p.locator('.marche.ici').getAttribute('data-m') === String(m), nom + ' : ' + liste.length + ' étapes, toutes ouvertes, et les six marches au-dessus');
  for (let i = 0; i < liste.length; i++) {
    const k = liste[i], avant = await p.evaluate(lot, age);
    await clic(p, '.etape[data-k="' + k + '"]');
    const r = await jouerEtape(p, R, age, k, taille, types, { captureMot: i === 0 });
    const nb = await p.evaluate(a => Monnaie.etape(a[0], a[1]).nb, [age, k]), paquets = await p.evaluate(lot, age);
    const lien = await p.locator('#paquet').isVisible(), href = await p.locator('#paquet').getAttribute('href');
    R.dit(r.tours === nb + r.sansEtoile && paquets === avant + 1 && lien && /cartes\/index\.html\?age=/.test(href), nom + ', étape ' + (i + 1) + ' (' + Object.keys(r.vus).join(', ') + ') : ' + r.tours + ' exercices (' + r.sansEtoile + ' sans étoile) pour ' + nb + ' étoiles, un paquet' + (lien ? ' offert' : ' NON offert'));
    await p.waitForTimeout(500); await mesurer(p, R, taille.nom + '-' + m + '-bravo' + (i + 1));
    if (CAP && (i === 0 || i === liste.length - 1)) await p.screenshot({ path: CAP + '/' + taille.nom + '-' + m + '-bravo' + (i + 1) + '.png' });
    if (i === liste.length - 1 && m < 5) {
      await clic(p, '#suite'); await p.waitForTimeout(450); let e = await etat(p); R.dit(e.ecran === 'carte' && e.marche === m + 1, nom + ' finie : le bouton mène à la marche ' + (m + 1));
      await clic(p, '.marche[data-m="' + m + '"]'); e = await etat(p); R.dit(e.marche === m, 'et l’on redescend d’un toucher');
    } else if (i % 2 === 0 && i + 1 < liste.length) { await clic(p, '#suite'); await p.waitForFunction(k => JeuMonnaie.etat().ecran === 'jeu' && JeuMonnaie.etat().etape === k, liste[i + 1]); await clic(p, '#maison'); } else await clic(p, '#versCarte');
    await p.waitForFunction(() => JeuMonnaie.etat().ecran === 'carte');
  }
  R.dit(await p.locator('.etape.fait').count() === liste.length && await p.locator('.marche.ici.faite').count() === 1, nom + ' : toutes les étapes et la marche sont marquées réussies');
  await p.waitForTimeout(600);
  if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-carte' + m + '-fin.png' });
}

const joues = {};
async function parcours(nav, taille, marches) {
  const R = Rapport(taille.nom + ' ' + taille.w + ' × ' + taille.h + (taille.tactile ? ' (au doigt)' : '') + ', marches ' + marches.map(m => m || '★').join(' '));
  const p = await ouvrir(nav, taille, { vite: true });
  try {
    await p.waitForTimeout(400); await mesurer(p, R, taille.nom + '-accueil');
    if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-accueil.png' });
    const types = {};
    for (const m of marches) { await jouerMarche(p, R, m, taille, types); await clic(p, '#maison'); await p.waitForFunction(() => JeuMonnaie.etat().ecran === 'accueil'); }
    for (const t in types) joues[t] = 1;
    // rejouer une étape déjà réussie : pas de deuxième paquet
    const d = marches[marches.length - 1], age = d ? 7 : 4, k = await p.evaluate(m => Monnaie.MARCHES[m][0], d), lot = a => JSON.parse(localStorage.getItem('cartes-album-' + a)).paquets, n = await p.evaluate(lot, age);
    await vers(p, age, k);
    await jouerEtape(p, R, age, k, taille, types, { sansErreur: true, sansMesure: true });
    R.dit(await p.evaluate(lot, age) === n && !(await p.locator('#paquet').isVisible()), 'étape rejouée : toujours ' + n + ' paquets, pas de nouveau paquet annoncé');
    // la mémoire survit au rechargement, en pleine partie ; et la porte propose alors une marche qui n'est pas finie
    await clic(p, '#suite'); await p.waitForFunction(() => JeuMonnaie.etat().ecran === 'jeu');
    await p.reload(); await p.waitForSelector('.age');
    R.dit((await etat(p)).ecran === 'accueil', 'rechargement en pleine partie : retour à l’accueil');
    await clic(p, '.age[data-age="7"]'); await p.waitForTimeout(400);
    const ici = (await etat(p)).marche, attendue = [1, 2, 3, 4, 5].find(m => marches.indexOf(m) < 0) || 5;
    R.dit(ici === attendue, 'la porte 7 propose la marche ' + ici);
    for (const m of marches) { await clic(p, '.marche[data-m="' + m + '"]'); R.dit(await p.locator('.etape:not(.fait)').count() === 0, 'après rechargement : les étapes réussies de la marche ' + (m || '★') + ' sont gardées'); }
    R.dit(!p.erreurs.length, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  } catch (e) { R.souci('le parcours s’est arrêté : ' + String(e.message).split('\n')[0] + ' — ' + JSON.stringify(await etat(p).catch(() => ({}))).slice(0, 300)); if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-ARRET.png' }).catch(() => {}); }
  await p.context().close();
  R.fin();
}

/* ───────────── les essais hors parcours ───────────── */
async function finirEtape(p, R, age, k, opts) {
  await vers(p, age, k);
  return jouerEtape(p, R, age, k, { nom: 'divers' }, {}, Object.assign({ sansErreur: true, sansMesure: true }, opts || {}));
}
// les essais hors parcours, en trois morceaux joués de front (divers) ou à part (hasard, doigts, pannes)
async function hasard(nav) {
  const T = TAILLES[0], R = Rapport('un robot qui tape au hasard');

  // Tomber juste trois ou quatre fois de suite par pure chance reste possible (1 fois sur 81 quand il y a trois cartes et quatre étoiles) :
  // une étape n'est en échec que si le robot la finit deux fois sur deux.
  const LISTE = [[4, 0], [4, 1], [4, 2], [4, 3], [4, 4], [4, 7], [4, 8], [7, 0], [7, 2], [7, 5], [7, 6], [7, 21], [7, 27]];
  const essayer = async ([age, k]) => {
    let p;
    const essais = [];
    for (let essai = 0; essai < 2; essai++) {
      p = await ouvrir(nav, T, { requete: '?tout' });
      await vers(p, age, k);
      let taps = 0;
      for (let i = 0; i < 200 && !(await etat(p)).bravo; i++) {
        await p.waitForFunction(() => !JeuMonnaie.etat().occupe || !document.getElementById('aide').hidden || !document.getElementById('bravo').hidden, null, { timeout: 5000 }).catch(() => {});
        const b = p.locator('#jeu button:visible:not(:disabled), #jeu .plateau[role=button]:visible'), n = await b.count();
        if (n) { await b.nth(Math.floor(Math.random() * n)).click({ timeout: 600, force: true }).catch(() => {}); taps++; }
      }
      const e = await etat(p);
      essais.push({ fini: e.bravo, texte: taps + ' touches, ' + e.etoiles + ' étoile(s)' + (e.bravo ? ', FINIE' : '') });
      if (p.erreurs.length) R.souci('erreur de console pendant le hasard : ' + p.erreurs[0]);
      await p.context().close();
      if (!e.bravo) break;
    }
    const nb = await (async () => { const q = await ouvrir(nav, T); const n = await q.evaluate(a => Monnaie.etape(a[0], a[1]).nb, [age, k]); await q.context().close(); return n; })();
    R.dit(!essais.every(x => x.fini), age + ' ans, étape ' + (k + 1) + ' (' + nb + ' étoiles à gagner), au hasard : ' + essais.map(x => x.texte).join(' ; puis ') + ' → étape non réussie');
  };
  for (let i = 0; i < LISTE.length; i += 4) await Promise.all(LISTE.slice(i, i + 4).map(essayer));
  R.fin();
}
async function doigts(nav) {
  const T = TAILLES[0], TEL = TAILLES[4];
  let R, p;

  R = Rapport('double toucher, deux doigts');
  for (const taille of [T, TEL]) {
    p = await ouvrir(nav, taille);
    // deux touchers rapprochés sur un âge, une étape, une bonne réponse, « Étape suivante »
    const deux = async sel => { const q = await p.locator(sel).first().boundingBox(), x = q.x + q.width / 2, y = q.y + q.height / 2; if (p.tactile) { await p.touchscreen.tap(x, y); await p.touchscreen.tap(x, y); } else { await p.mouse.click(x, y); await p.mouse.click(x, y); } };
    await deux('.age[data-age="4"]'); await p.waitForTimeout(450);
    R.dit((await etat(p)).ecran === 'carte', taille.nom + ' : double toucher sur « 4 ans » → la carte des étapes, sans entrer dans une étape');
    await deux('.etape[data-k="0"]'); await p.waitForTimeout(500);
    let e = await etat(p);
    R.dit(e.ecran === 'jeu' && e.etoiles === 0 && !e.aide, taille.nom + ' : double toucher sur l’étape 1 → un exercice posé, rien de répondu à la place de l’enfant');
    await deux('.num[data-n="' + e.ex.solution + '"]'); await p.waitForTimeout(300);
    R.dit((await etat(p)).etoiles === 1, taille.nom + ' : double toucher sur la bonne réponse → une seule étoile');
    await marquer(p); await suivant(p);
    for (let i = 0; i < 2; i++) { e = await etat(p); await marquer(p); await clic(p, '.num[data-n="' + e.ex.solution + '"]'); await suivant(p); }
    await p.waitForTimeout(400);
    await deux('#suite'); await p.waitForTimeout(600);
    e = await etat(p);
    R.dit(e.ecran === 'jeu' && e.etape === 1 && e.etoiles === 0 && !e.aide && !e.bravo && await p.locator('.plateau .pris-b').count() === 0, taille.nom + ' : double toucher sur « Étape suivante » → étape 2, plateau vide, rien de répondu');
    // payer : double toucher sur une pièce → deux pièces au plus, jamais plus que la bourse ; double « Voilà ! »
    const n = e.ex.n;
    await p.waitForTimeout(450);
    await deux('.bourse .tas:not(.pris)'); await p.waitForTimeout(450);
    const poses = await p.locator('.plateau .pris-b').count(), restes = await p.locator('.bourse .tas:not(.pris)').count();
    R.dit(poses <= 2 && poses + restes === e.ex.bourse[100], taille.nom + ' : double toucher sur une pièce → ' + poses + ' posée(s), ' + restes + ' restante(s) sur ' + e.ex.bourse[100]);
    for (let i = poses; i < n; i++) await clic(p, '.bourse .tas:not(.pris)');
    for (let i = poses; i > n; i--) await clic(p, '.plateau .pris-b');
    await deux('#valider'); await p.waitForTimeout(300);
    e = await etat(p);
    R.dit(e.etoiles === 1 && !e.aide, taille.nom + ' : double toucher sur « Voilà ! » → une seule étoile, pas d’aide');
    R.dit(!p.erreurs.length, taille.nom + ' : aucune erreur' + (p.erreurs.length ? ' : ' + p.erreurs[0] : ''));
    await p.context().close();
  }
  // deux doigts posés en même temps sur la bonne et sur une mauvaise réponse : une seule issue
  p = await ouvrir(nav, TEL, { requete: '?tout' });
  const cdp = await p.context().newCDPSession(p);
  await clic(p, '.age[data-age="4"]'); await clic(p, '.etape[data-k="2"]'); await p.waitForTimeout(600);
  let e = await etat(p);
  const centre = async sel => { const q = await p.locator(sel).first().boundingBox(); return { x: Math.round(q.x + q.width / 2), y: Math.round(q.y + q.height / 2) }; };
  const a = await centre('.carte[data-i="' + e.ex.solution + '"]'), b = await centre('.carte[data-i="' + (e.ex.solution + 1) % 3 + '"]');
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [Object.assign({ id: 1 }, a), Object.assign({ id: 2 }, b)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await p.waitForTimeout(500);
  e = await etat(p);
  R.dit(!(e.aide && e.etoiles > 0) && !(e.aide && e.mot), 'deux doigts à la fois sur la bonne et une mauvaise carte → une seule issue (' + (e.aide ? 'aide' : e.etoiles ? 'étoile' : 'rien') + ')');
  if (e.aide) await clic(p, '#compris');
  await clic(p, '#maison'); await clic(p, '.etape[data-k="1"]'); await p.waitForTimeout(600);
  e = await etat(p);
  const c1 = await centre('.bourse .tas:not(.pris)'), c2 = await centre('#valider');
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [Object.assign({ id: 1 }, c1), Object.assign({ id: 2 }, c2)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await p.waitForTimeout(500);
  const e2 = await etat(p), pose = await p.locator('.plateau .pris-b').count(), dispo = await p.locator('.bourse .tas:not(.pris)').count();
  R.dit(pose + dispo === e.ex.bourse[100] && e2.ecran === 'jeu', 'deux doigts à la fois sur une pièce et sur « Voilà ! » → compte des pièces intact (' + pose + ' + ' + dispo + ' = ' + e.ex.bourse[100] + ')');
  R.dit(!p.erreurs.length, 'aucune erreur' + (p.erreurs.length ? ' : ' + p.erreurs[0] : ''));
  await p.context().close();
  R.fin();

}
async function pannes(nav) {
  const T = TAILLES[0], TEL = TAILLES[4];
  let R, p;
  R = Rapport('sauvegarde abîmée, localStorage interdit');
  const ABIMES = ['{oups', 'null', '42', '"texte"', '[]', '{"fait":"x","son":3}', '{"fait":{"4":"oui","7":12}}', '{"fait":{"4":[1,"a",null,{},-5,9e99,true,1,1,1,1,1,1,1,1,1,1,1,1,1],"7":{"length":4}},"son":"non"}', '{"fait":{"4":[true,true],"7":[false,false,true]},"son":false}', '{"son":false}'];
  for (const s of ABIMES) {
    p = await ouvrir(nav, T, { stockage: { 'jeu-monnaie': s, 'cartes-album-4': '{pas du json' } });
    await clic(p, '.age[data-age="4"]'); const n4 = await p.locator('.etape').count(), o4 = await p.locator('.etape:not(.ferme)').count();
    await clic(p, '#maison'); await clic(p, '.age[data-age="7"]'); const n7 = await p.locator('.etape').count();
    await clic(p, '.etape'); await p.waitForTimeout(200);
    const ok = n4 === 10 && n7 === 6 && o4 >= 1 && (await etat(p)).ecran === 'jeu' && !p.erreurs.length;
    R.dit(ok, 'sauvegarde ' + s.slice(0, 44) + (s.length > 44 ? '…' : '') + ' → le jeu s’ouvre, dix étapes à ★ et six à la marche 1, ' + o4 + ' ouverte(s) à 4 ans' + (p.erreurs.length ? ', ERREUR ' + p.erreurs[0] : ''));
    await p.context().close();
  }
  p = await ouvrir(nav, T, { stockage: { 'jeu-monnaie': '{"fait":{"4":[true,true],"7":[false,false,true]},"son":false}' } });
  await clic(p, '.age[data-age="7"]');
  R.dit(await p.locator('.etape.fait').count() === 1 && await p.locator('.etape').count() === 6 && await p.locator('#son').getAttribute('aria-pressed') === 'true', 'sauvegarde à trous : étape 3 réussie gardée, tout est ouvert, son coupé gardé');
  await p.context().close();
  for (const mode of ['methodes', 'total']) {
    p = await ouvrir(nav, T, { sansStockage: mode });
    await finirEtape(p, R, 4, 0);
    const lien = await p.locator('#paquet').isVisible(), txt = await p.evaluate(() => document.getElementById('bravoTexte').textContent);
    await clic(p, '#suite'); await p.waitForTimeout(300);
    R.dit(!lien && /étoile/.test(txt) && (await etat(p)).etape === 1 && !p.erreurs.length, 'localStorage interdit (' + mode + ') : l’étape 1 se joue, se termine, pas de paquet annoncé, l’étape 2 s’ouvre' + (p.erreurs.length ? ', ERREUR ' + p.erreurs[0] : ''));
    await p.context().close();
  }
  R.fin();

  R = Rapport('son coupé, pas de voix');
  p = await ouvrir(nav, T);
  await clic(p, '#son');
  const n0 = await p.evaluate(() => [window.__notes, window.__dit.length]);
  await finirEtape(p, R, 4, 0, { muet: true });
  const n1 = await p.evaluate(() => [window.__notes, window.__dit.length]);
  R.dit(n1[0] === n0[0] && n1[1] === n0[1] && await p.locator('#son').getAttribute('aria-pressed') === 'true', 'son coupé : aucune note, aucune parole pendant toute une étape (' + (n1[0] - n0[0]) + ' note(s), ' + (n1[1] - n0[1]) + ' parole(s))');
  await p.reload(); await p.waitForSelector('.age');
  R.dit(await p.locator('#son').getAttribute('aria-pressed') === 'true', 'son coupé : le réglage est gardé après rechargement');
  await clic(p, '.age[data-age="4"]'); await clic(p, '.etape[data-k="1"]'); await p.waitForTimeout(300);
  await clic(p, '#redire'); await p.waitForTimeout(100);
  const redit = await p.evaluate(() => window.__dit.slice(-1)[0] || '');
  R.dit(/coûte/.test(redit) && !/€/.test(redit) && await p.locator('#son').getAttribute('aria-pressed') === 'false', 'bouton « réécouter » : remet le son et redit la consigne (« ' + redit + ' »)');
  R.dit(!p.erreurs.length, 'aucune erreur' + (p.erreurs.length ? ' : ' + p.erreurs[0] : ''));
  await p.context().close();
  p = await ouvrir(nav, T);
  await finirEtape(p, R, 4, 0);
  const n2 = await p.evaluate(() => [window.__notes, window.__dit.length]);
  R.dit(n2[0] > 5 && n2[1] >= 6, 'son allumé : ' + n2[0] + ' notes et ' + n2[1] + ' paroles pendant l’étape 1 des 4 ans (consignes, bravos, fin)');
  await p.context().close();
  for (const v of ['absente', 'muette', 'anglaise']) {
    p = await ouvrir(nav, T, { sansVoix: v, requete: '?tout' });
    await finirEtape(p, R, 4, 3, { muet: true });
    await clic(p, '#suite'); await p.waitForTimeout(300); await clic(p, '#redire');
    R.dit((await etat(p)).etape === 4 && !p.erreurs.length, 'voix ' + v + ' : l’étape 4 des 4 ans (tri) se joue jusqu’au bout, sans erreur' + (p.erreurs.length ? ' — ' + p.erreurs[0] : ''));
    await p.context().close();
  }
  R.fin();

  R = Rapport('mouvement réduit, paquet.js absent, bouton retour, variété');
  p = await ouvrir(nav, T, { calme: true, requete: '?tout' });
  for (const [age, k] of [[4, 3], [4, 7], [4, 8], [7, 4], [7, 7]]) { await finirEtape(p, R, age, k); await clic(p, '#versCarte'); await clic(p, '#maison'); }
  const anim = await p.evaluate(() => { const v = document.getElementById('fete'); const d = v.getContext('2d').getImageData(0, 0, v.width, v.height).data; let n = 0; for (let i = 3; i < d.length; i += 4) if (d[i]) n++; return n + document.getAnimations().filter(a => a.playState === 'running').length; });
  R.dit(anim === 0 && !p.erreurs.length, 'mouvement réduit : cinq étapes jouées (tri, un de plus, partage, deux façons, rendre la monnaie), aucune animation en cours, aucune pluie de pièces' + (p.erreurs.length ? ' — ' + p.erreurs[0] : ''));
  await p.context().close();
  for (const taille of [T, TEL]) {
    p = await ouvrir(nav, taille, { sansPaquet: true });
    await finirEtape(p, R, 7, 0);
    R.dit(!(await p.locator('#paquet').isVisible()) && await p.evaluate(() => typeof Paquet === 'undefined' && JSON.parse(localStorage.getItem('jeu-monnaie')).fait[7][0] === true) && !p.erreurs.length, taille.nom + ' sans paquet.js : l’étape se termine, elle est notée, aucun paquet annoncé');
    await mesurer(p, R, taille.nom + '-bravo-sans-paquet');
    if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-bravo-sans-paquet.png' });
    await p.context().close();
  }
  // bouton retour du navigateur : on vient de la page des jeux, on y retourne, on revient
  p = await ouvrir(nav, T);
  R.dit(await p.locator('#retour').getAttribute('href') === '../jeux/', 'le lien « ← Jeux » mène à ../jeux/');
  await p.goto(ADR.replace(/jeu-monnaie\/.*$/, 'jeux/')).catch(() => {}); await p.goto(ADR); await p.waitForSelector('.age');
  await vers(p, 7, 0); await p.waitForTimeout(300);
  await p.goBack(); await p.waitForTimeout(300);
  const parti = !/jeu-monnaie/.test(p.url());
  await p.goForward(); await p.waitForSelector('.age', { state: 'attached' }); await p.waitForTimeout(300);
  let eb = await etat(p);
  if (eb.ecran === 'accueil') { await vers(p, 7, 0); await p.waitForTimeout(500); eb = await etat(p); }
  await marquer(p); await repondre(p, eb.ex, false); await issue(p);
  R.dit(parti && (await etat(p)).etoiles === eb.etoiles + 1 && !p.erreurs.length, 'bouton retour en pleine partie puis « suivant » : on quitte le jeu, on y revient, il répond toujours');
  // variété : deux parties ne posent pas les mêmes exercices
  const varie = await p.evaluate(() => {
    const out = [];
    [4, 7].forEach(a => Monnaie.ETAPES[a].concat(a === 7 ? Monnaie.GRANDS : []).forEach((e, k) => {
      const vus = {}, suites = {};
      for (let n = 0; n < 40; n++) { let s = []; for (let i = 0; i < e.nb; i++) { const x = Monnaie.tirer(a, k, i); vus[x.cle + (x.objet || '')] = 1; s.push(x.cle); } suites[s.join('|')] = 1; }
      if (Object.keys(suites).length < 8 || Object.keys(vus).length < 6) out.push(a + ' ans, étape ' + (k + 1) + ' : ' + Object.keys(suites).length + ' parties différentes sur 40, ' + Object.keys(vus).length + ' exercices différents');
    }));
    return out;
  });
  R.dit(!varie.length, 'variété : sur 40 parties de chaque étape, au moins 8 suites différentes et 6 exercices différents' + (varie.length ? ' — SAUF ' + varie.join(' ; ') : ''));
  await p.context().close();
  R.fin();
}

(async () => {
  const nav = await chromium.launch();
  const autres = (CHOIX || []).filter(c => /^\d+x\d+$/.test(c)).map(c => { const d = c.split('x').map(Number); return { nom: c, w: d[0], h: d[1], tactile: true }; });
  const tailles = TAILLES.filter(x => !CHOIX || CHOIX.indexOf(x.nom) >= 0).concat(autres);
  const taches = [];
  tailles.forEach(t => (MARCHES.length ? [MARCHES] : [[0], [1, 2], [3], [4, 5]]).forEach(l => taches.push(parcours(nav, t, l))));
  [hasard, doigts, pannes].forEach(f => { if (!CHOIX || CHOIX.indexOf('divers') >= 0 || CHOIX.indexOf(f.name) >= 0) taches.push(f(nav).catch(e => { soucis.push('les essais divers se sont arrêtés : ' + String(e.message).split('\n')[0]); console.error(e); })); });
  await Promise.all(taches);
  await nav.close();
  if (!CHOIX && !MARCHES.length) TYPES.forEach(t => { if (!Object.keys(joues).some(x => x.split('-')[0] === t)) soucis.push('type jamais joué : ' + t); });
  console.log('\n' + (soucis.length ? soucis.length + ' souci(s) :\n  ' + [...new Set(soucis)].join('\n  ') : 'Tout est bon.'));
  process.exit(soucis.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(1); });
