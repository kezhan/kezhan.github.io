// node outils/jouer.js [adresse] [dossier-captures] [quoi] : joue vraiment le jeu dans Chromium (Playwright), par des clics et des touchers.
//   adresse : http://localhost:8765/jeu-tables/ par défaut (le jeu doit être servi depuis la racine du site : python3 -m http.server 8765)
//   dossier-captures : s'il est donné (et existe), une image de chaque écran y est rangée, et tous les textes lus ou dits dans textes-<taille>.txt
//   quoi : rien (tout), ou une liste séparée par des virgules parmi
//          tablette (1180 × 820), tablette-debout (820 × 1180), tablette-ancienne (1024 × 768), telephone-couche (844 × 390, tactile),
//          telephone (390 × 844, tactile) et cas (tous les cas à part, voir plus bas), ou un seul cas : double, doigts, abimees, navigation.
//          et les marches à jouer à ces tailles : m0 (★) à m5 (toutes si l'on n'en nomme aucune) ; hasard0 à hasard5 : le robot qui tape n'importe où, marche par marche.
//          Tout d'un coup dure très longtemps : lancer une taille et une ou deux marches à la fois, deux robots côte à côte.
//   LANGUE=en : en anglais (textContent rend toujours le français : ce qui n'est pas traduit se cherche avec langues.js jouer)
//   exemples : node jeu-tables/outils/jouer.js
//              node jeu-tables/outils/jouer.js http://localhost:8765/jeu-tables/ /tmp/captures tablette,cas
// À chaque taille : chaque étape de chaque marche jusqu'au bout, une erreur volontaire par type d'exercice (l'aide doit s'ouvrir, l'étoile ne doit
// pas venir, et à 4 ans le mot doux « on refait ensemble » puis « la prochaine étoile est pour toi » doit être dit et montré), le tableau magique,
// la mémoire après rechargement, les paquets de cartes ; débordements, éléments hors écran, cibles de moins de 44 px, textes coupés, typographie
// (espaces insécables, apostrophes, élisions), consignes dites à voix haute à 4 ans, erreurs de console.
// Les cas à part : un robot qui tape au hasard sur chaque étape, double toucher rapide, deux doigts en même temps, sauvegarde abîmée,
// localStorage interdit, rechargement et bouton retour en cours de partie, son coupé, pas de voix, voix sans français, sans ../cartes/paquet.js,
// mouvements réduits, onglet caché. Code de sortie 1 au moindre souci.
'use strict';
const { chromium } = require('playwright');
const fs = require('fs');
const ADR = process.argv[2] || 'http://localhost:8765/jeu-tables/';
const CAP = process.argv[3] || '';
const QUOI = process.argv[4] ? process.argv[4].split(',') : null;
const soucis = [];
const dit = (ok, t) => { if (!ok) soucis.push(t); console.log((ok ? '  ok    ' : '  ECHEC ') + t); };
const TAILLES = [{ nom: 'tablette', w: 1180, h: 820 }, { nom: 'tablette-debout', w: 820, h: 1180 }, { nom: 'tablette-ancienne', w: 1024, h: 768 },
  { nom: 'telephone-couche', w: 844, h: 390, tactile: true }, { nom: 'telephone', w: 390, h: 844, tactile: true }];
const veut = nom => !QUOI || QUOI.indexOf(nom) >= 0;
const MAR = QUOI && QUOI.filter(x => /^m\d$/.test(x)).map(x => +x[1]) || [], MARCHES = MAR.length ? MAR : [0, 1, 2, 3, 4, 5], EN = process.env.LANGUE === 'en';

// Ce qu'on glisse dans la page avant le jeu : une fausse voix qui note tout ce qui est dit, et un journal de ce que Mirette écrit.
function espion(voix) {
  window.__dit = [];
  if (voix !== 'vraie') {
    const v = { speaking: false, pending: false, speak(u) { window.__dit.push(u.text); v.speaking = true; setTimeout(() => { v.speaking = false; }, 30); }, cancel() { v.speaking = false; },
      getVoices() { return voix === 'anglaise' ? [{ lang: 'en-US', name: 'Anglaise' }] : []; }, addEventListener() {} };
    try { Object.defineProperty(window, 'speechSynthesis', { value: voix === 'aucune' ? undefined : v, configurable: true }); } catch (e) { /* tant pis */ }
  }
  window.__journal = [];
  addEventListener('DOMContentLoaded', () => {
    const c = document.getElementById('consigne'), a = () => document.getElementById('aide');
    if (!c) return;                                        // une autre page (about:blank pendant l'essai du bouton retour)
    const note = () => window.__journal.push({ c: c.innerHTML, t: c.textContent, e: [...document.querySelectorAll('#etoiles li')].map(l => l.className).join(','), m: document.getElementById('etiquette').dataset.mot || '',
      et: document.getElementById('etiquette').textContent, fini: !!(window.__tables && window.__tables.etat.fini), aide: a() && !a().hidden ? a().textContent : '' });
    new MutationObserver(note).observe(c, { childList: true, characterData: true, subtree: true });
    new MutationObserver(() => { if (a() && !a().hidden) window.__journal.push({ t: '', c: '', e: '', m: '', et: '', fini: false, aide: a().textContent }); }).observe(document.getElementById('jeu'), { childList: true, subtree: true, attributes: true, attributeFilter: ['hidden'] });
  });
}

async function ouvrir(nav, t, opts = {}) {
  const ctx = await nav.newContext({ viewport: { width: t.w, height: t.h }, hasTouch: !!t.tactile || !!opts.tactile, isMobile: !!t.tactile, reducedMotion: opts.calme ? 'reduce' : 'no-preference' });
  const p = await ctx.newPage();
  p.erreurs = [];
  p.on('console', m => { if (m.type() === 'error' && !(opts.sansPaquet && /paquet\.js|Failed to load resource/.test(m.text() + m.location().url))) p.erreurs.push(m.text()); });
  p.on('pageerror', e => p.erreurs.push('exception : ' + e.message));
  if (opts.sansPaquet) await p.route('**/cartes/paquet.js', r => r.abort());
  await p.route('**/fonts.g*/**', r => r.fulfill({ status: 200, contentType: 'text/css', body: '' }));       // pas de réseau extérieur pendant l'essai
  await p.addInitScript(espion, opts.voix || 'essai');
  if (EN) await p.addInitScript(() => { try { localStorage.setItem('joueurs-langue', '{"l":"en"}'); } catch (e) { /* rien */ } });
  if (opts.avant) await p.addInitScript(opts.avant, opts.avantArg);
  await p.goto(ADR); await p.waitForSelector('.age');
  await p.evaluate(r => __tables.rythme(r), opts.rythme || 0.12);
  return p;
}
const etat = p => p.evaluate(() => { const J = __tables.etat; return { ex: J.ex, gen: J.gen, i: J.i, etoiles: J.etoiles, but: J.but, bloque: J.bloque, fini: J.fini, phase: J.phase, etape: J.etape, dette: J.dette, bravo: !document.getElementById('bravo').hidden, aide: !document.getElementById('aide').hidden }; });
const libre = p => p.waitForFunction(() => !__tables.etat.bloque || __tables.etat.fini, null, { timeout: 8000 });
const clic = async (p, sel, n = 0) => { await p.locator(sel).nth(n).click(); };
async function taper(p, v) { for (const c of String(v).replace('.', ',')) await clic(p, '.touche[data-k="' + c + '"]'); await clic(p, '.touche[data-k="ok"]'); }
// l'exercice est fini (ou déjà remplacé par le suivant, si la machine est lente)
const fini = (p, gen) => p.waitForFunction(g => __tables.etat.fini || __tables.etat.gen !== g || !document.getElementById('bravo').hidden, gen, { timeout: 10000 });
const suivantOuBravo = (p, gen) => p.waitForFunction(g => __tables.etat.gen !== g || !document.getElementById('bravo').hidden, gen, { timeout: 20000 });

// ---------- ce qu'on vérifie sur chaque écran ----------
// la typographie et le français d'un texte affiché ou dit
function fautes(t, dit) {
  const f = [];
  if (EN) { if (/undefined|NaN|null|\[object/.test(t)) f.push('valeur absente'); return f; }
  if (!dit && (/[^\s\u00a0=×+] [?!;:»](?! =)/.test(t.replace(/^\? [×+=]/, '')) || /« /.test(t))) f.push('espace sécable avant ? ! : ; ou dans les guillemets');
  if (/'/.test(t)) f.push('apostrophe droite');
  if (/undefined|NaN|null|\[object/.test(t)) f.push('valeur absente');
  if (/\b(de|que|le|la|ce) [aeiouéèêh][a-zéèê]/i.test(t.replace(/\bde (un|une|haut|en)\b|\b(le|ce|de) hibou/gi, ''))) f.push('élision oubliée');
  if (/\b[Uu]n (étoile|baie|plume|luciole|feuille)|\b[Uu]ne (champignon|cristal|biscuit)/.test(t)) f.push('genre faux');
  if (/[<>]/.test(t)) f.push('balise dans le texte');
  return f;
}
const textesVus = new Set();
function lireTexte(ou, t, quoi) {
  t = (t || '').trim(); if (!t) return;
  textesVus.add(quoi + ' | ' + t.replace(/\u00a0/g, '~'));
  fautes(t, quoi === 'dit').forEach(x => soucis.push(ou + ' : ' + x + ' dans « ' + t + ' » (' + quoi + ')'));
}
// rien ne dépasse de l'écran ni de la scène, les cibles font au moins 44 px, aucun texte n'est coupé
async function ecran(p, ou) {
  const r = await p.evaluate(() => {
    const W = innerWidth, H = innerHeight, out = [], textes = [], nom = document.body.dataset.ecran, bravo = !document.getElementById('bravo').hidden;
    const vu = e => { const q = e.getBoundingClientRect(); return q.width > 0 && q.height > 0 && getComputedStyle(e).visibility !== 'hidden'; };
    if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1) out.push('la page défile');
    const scene = document.getElementById('scene'), sc = scene.getBoundingClientRect();
    if (nom === 'jeu') {
      if (scene.scrollHeight > scene.clientHeight + 2) out.push('la scène est trop pleine (' + scene.scrollHeight + ' > ' + scene.clientHeight + ')');
      if (scene.scrollWidth > scene.clientWidth + 2) out.push('la scène déborde en largeur (' + scene.scrollWidth + ' > ' + scene.clientWidth + ')');
      // rien de ce qui est dessiné dans la scène ne doit être rogné par son bord
      document.querySelectorAll('#vue > *, #vue .marmite > *, #vue .equation, #vue .rectangle, #vue .horloge, #vue .gen, #vue .paquet, #vue .cadre10, #vue .barre, #vue .glisse, #vue .chaine, #vue .jeton, #vue .dalle').forEach(e => {
        const q = e.getBoundingClientRect(); if (!q.width) return;
        if (q.top < sc.top - 2 || q.bottom > sc.bottom + 2 || q.left < sc.left - 2 || q.right > sc.right + 2) out.push('rogné par la scène : ' + (e.className.baseVal !== undefined ? e.className.baseVal : e.className));
      });
      const pieces = [...document.querySelectorAll('#vue > *')].filter(vu).map(e => [e, e.getBoundingClientRect()]);
      pieces.forEach((a, i) => pieces.slice(i + 1).forEach(b => { if (Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left) > 3 && Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top) > 3 && !/mirette|sauteuse/.test(a[0].className + b[0].className)) out.push('deux choses se recouvrent : ' + a[0].className + ' et ' + b[0].className); }));
      const ai = document.getElementById('aide').getBoundingClientRect(); if (ai.width && (ai.left < 0 || ai.right > W + 1 || ai.bottom > H + 1)) out.push('aide hors écran');
      ['consigne', 'aide', 'etiquette'].forEach(id => { const e = document.getElementById(id); if (vu(e)) textes.push([id, e.textContent]); });
      document.querySelectorAll('#vue .sous, #vue .su, #vue em, #reponse .gros, #vue .indice, #vue .equation').forEach(e => { if (vu(e)) textes.push(['scène', e.textContent]); });
    }
    if (nom === 'carte' && H >= 1e9) { const c = document.getElementById('carte'); if (c.scrollHeight > c.clientHeight + 2) out.push('la carte des potions ne tient pas dans l’écran (' + c.scrollHeight + ' > ' + c.clientHeight + ')'); }
    const zone = bravo ? '#bravo' : '#' + nom;
    if (bravo) { const q = document.querySelector('.panneau').getBoundingClientRect(), pn = document.querySelector('.panneau'); if (q.top < 0 || q.bottom > H + 1 || q.left < 0 || q.right > W + 1) out.push('le bravo dépasse de l’écran'); if (pn.scrollHeight > pn.clientHeight + 2) out.push('le bravo doit défiler'); }
    document.querySelectorAll(zone + ' button, ' + zone + ' a, #barre button, #barre a').forEach(b => {
      if (!vu(b)) return;
      const q = b.getBoundingClientRect(), qui = (b.className || b.id) + '';
      if (nom === 'carte' && !bravo && document.getElementById('carte').contains(b)) { const k = document.getElementById('carte').getBoundingClientRect(); if (q.left < -1 || q.right > W + 1) out.push('hors écran en largeur : ' + qui); if (Math.min(q.width, q.height) < 43.5) out.push('cible trop petite : ' + qui); if (b.classList.contains('marche') && (q.top < k.top - 1 || q.bottom > k.bottom + 1)) out.push('marche hors de vue'); return; }
      if (q.left < -1 || q.top < -1 || q.right > W + 1 || q.bottom > H + 1) out.push('hors écran : ' + qui);
      if (scene.contains(b) && (q.top < sc.top - 1 || q.bottom > sc.bottom + 1)) out.push('coupé par la scène : ' + qui);
      if (Math.min(q.width, q.height) < 43.5) out.push('cible de ' + Math.round(Math.min(q.width, q.height)) + ' px : ' + qui);
      if (b.scrollWidth > b.clientWidth + 1 && !scene.contains(b) && !b.classList.contains('potion')) out.push('texte coupé dans ' + qui);
    });
    document.querySelectorAll('#consigne, .potion .nom, .age span, .choix span, #bravoTitre, #bravoTexte, #carteTitre, h1, .histoire, #versTableau .txt *').forEach(e => { if (vu(e) && e.scrollWidth > e.clientWidth + 1) out.push('texte coupé : ' + (e.id || e.className) + ' « ' + e.textContent + ' »'); });
    document.querySelectorAll(zone + ' h1, ' + zone + ' h2, ' + zone + ' p, ' + zone + ' .nom, ' + zone + ' .age span, ' + zone + ' .choix span, ' + zone + ' .txt *, ' + zone + ' #changer').forEach(e => { if (vu(e) && nom !== 'jeu' || bravo && vu(e)) textes.push([zone, e.textContent]); });
    return { out: [...new Set(out)], textes };
  });
  r.out.forEach(x => soucis.push(ou + ' : ' + x));
  r.textes.forEach(x => lireTexte(ou, x[1], x[0]));
  return r.out;
}
// le journal de la page : tout ce que Mirette a écrit et dit depuis la dernière lecture
async function journal(p, ou) {
  const j = await p.evaluate(() => { const r = { j: window.__journal, d: window.__dit }; window.__journal = []; window.__dit = []; return r; });
  j.j.forEach(x => { lireTexte(ou, x.t, 'consigne'); lireTexte(ou, x.aide, 'aide'); lireTexte(ou, x.et, 'étiquette'); });
  j.d.forEach(x => lireTexte(ou, x, 'dit'));
  return j;
}

// Résoudre l'exercice affiché, par des clics. erreur = true : se tromper d'abord, exprès, et vérifier que l'aide s'ouvre.
async function resoudre(p, erreur, ou) {
  const e = await etat(p), ex = e.ex, t = ex.t;
  const aideOuverte = async quoi => {
    const a = await etat(p); if (!a.aide) soucis.push(ou + ' : pas d’aide après une erreur (' + quoi + ')');
    if (ou) { await p.waitForTimeout(450); await ecran(p, ou + '-' + quoi + ' (avec l’aide)'); if (CAP) await p.screenshot({ path: CAP + '/' + ou + '-aide-' + quoi + '.png' }); }
    await libre(p);
  };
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
  } else if (t === 'signe') {
    await p.waitForTimeout(80);
    if (erreur) { await clic(p, '.ecriture[data-bon="0"]'); await aideOuverte(t); }
    await clic(p, '.ecriture[data-bon="1"]'); await p.waitForSelector('.touche');
    if (erreur) { await taper(p, ex.rep + 1); await aideOuverte(t + '-compte'); }
    await taper(p, ex.rep);
  } else if (t === 'multi') {
    const faux = ex.l.find(n => n % ex.d);
    if (erreur) {      // un nombre de trop, puis un nombre oublié : deux aides différentes
      await clic(p, '.jeton[data-v="' + faux + '"]'); await clic(p, '.gros'); await aideOuverte(t);
      await clic(p, '.jeton[data-v="' + ex.rep[0] + '"]'); await clic(p, '.gros'); await aideOuverte(t + '-manque');
      for (const n of ex.rep.slice(1)) await clic(p, '.jeton[data-v="' + n + '"]');
    } else for (const n of ex.rep) await clic(p, '.jeton[data-v="' + n + '"]');
    await clic(p, '.gros');
  } else {   // groupes, fois, horloge, tourne, egal, trou, division : le clavier
    if (t === 'fois' && !ex.vue && !erreur && ex.rep % 2) await clic(p, '.indice');   // l'indice, de temps en temps
    if (/^(part|paquets)$/.test(t) && !erreur && ex.rep > 2) { await clic(p, '.tour'); await clic(p, '.tour'); }      // on distribue un peu, avant de répondre
    if (erreur) { await taper(p, Math.floor(ex.rep) + 1); await aideOuverte(t + (ex.g ? '-' + ex.g : '')); }
    await taper(p, ex.rep);
  }
  return e;
}
// jouer l'étape en cours jusqu'au bravo, sans se tromper
async function finirEtape(p) {
  for (let n = 0; n < 40; n++) { const e = await resoudre(p, false, ''); await fini(p, e.gen); await suivantOuBravo(p, e.gen); if ((await etat(p)).bravo) return true; }
  return false;
}

async function jouerMarche(p, m, taille, types) {
  const age = m ? '7' : '4', l = await p.evaluate(m => Tables.MARCHES[m], m), n = l.length;
  await clic(p, '.age[data-age="' + age + '"]'); await p.waitForTimeout(520); await clic(p, '.marche[data-m="' + m + '"]');
  taille = Object.assign({}, taille, { nom: taille.nom + '-m' + m }); let paq0 = await p.evaluate(a => (JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}').paquets || 0), age);
  await p.waitForTimeout(250); await ecran(p, taille.nom + '-carte');
  if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-carte' + '-debut.png' });
  if (m < 3) dit((await journal(p, taille.nom + '-carte')).d.some(x => /Choisis une potion|Choose a potion/.test(x)), 'marche ' + m + ' : la carte des potions est annoncée à voix haute');
  for (let i = 0; i < n; i++) {
    const k = l[i];
    // règle de l'auteur : rien n'est fermé. La potion d'après s'ouvre même si celle-ci n'est pas réussie.
    if (i + 1 < n) dit(await p.locator('.potion').nth(i + 1).isEnabled() && !(await p.evaluate(a => !!__tables.memoire().fait[a[0]][Tables.memo(a[0], a[1])], [age, k])), 'marche ' + m + ', potion ' + (i + 2) + ' ouverte, avant même que la ' + (i + 1) + ' soit réussie');
    await clic(p, '.potion[data-i="' + k + '"]'); await p.waitForTimeout(520);      // le temps de lire : un second toucher au même endroit, avant une demi-seconde, est avalé exprès (jeu.js, « bascule ») ; sur téléphone, la touche 2 est sous la potion 11
    let tours = 0, aides = 0, premiereVue = {}, dette = false, muets = 0, doux = 0, promis = 0, reste = { j: [], d: [] };
    for (;;) {
      await p.waitForFunction(() => __tables.etat.ex && document.getElementById('vue').children.length > 0 && !__tables.etat.fini);
      const avant = await etat(p), t = avant.ex.t + (avant.ex.g ? '-' + avant.ex.g : '') + (avant.ex.t === 'ruse' ? '-' + avant.ex.b : '') + (avant.ex.moitie ? '-moitie' : ''), ou = taille.nom + '-' + (i + 1);
      const erreur = !types[t];           // la première fois qu'on rencontre un type d'exercice : on se trompe exprès
      types[t] = 1;
      if (!premiereVue[t]) { premiereVue[t] = 1; await p.waitForTimeout(260); await ecran(p, ou + '-' + t); if (CAP) await p.screenshot({ path: CAP + '/' + ou + '-' + t + '.png' }); }
      const lu = await journal(p, ou + '-' + t), pose = { j: reste.j.concat(lu.j), d: reste.d.concat(lu.d) };
      if (m < 3 && !pose.d.length) muets++;             // à 4 ans, chaque consigne doit être dite
      if (!EN && age === '4' && dette && !pose.j.some(x => x.m === 'ensemble' && /ensemble/.test(x.e))) soucis.push(ou + ' : l’exercice refait ensemble n’est pas signalé (cœur, étiquette)');
      await resoudre(p, erreur, ou);
      await fini(p, avant.gen);
      const apres = await etat(p), j = await journal(p, ou + '-' + t), fin = j.j.filter(x => x.fini).pop() || { c: '', e: '', t: '' };
      // machine lente : l'exercice suivant est peut-être déjà posé, et sa consigne déjà dans ce journal
      const der = j.j.map(x => x.fini).lastIndexOf(true); reste = { j: j.j.slice(der + 1), d: (await etat(p)).gen !== avant.gen ? j.d.slice(-1) : [] };
      if (erreur && apres.etoiles !== avant.etoiles) soucis.push(ou + ' : une étoile malgré l’erreur (' + t + ')');
      if (!erreur && dette && apres.etoiles !== avant.etoiles) soucis.push(ou + ' : une étoile juste après une erreur, à 4 ans (' + t + ')');
      if (!erreur && !dette && apres.etoiles !== avant.etoiles + 1) soucis.push(ou + ' : pas d’étoile pour une réussite du premier coup (' + t + ')');
      if (!fin.t) soucis.push(ou + ' : rien à retenir n’est affiché après la réussite (' + t + ')');
      // la réussite sans étoile doit être expliquée gentiment : écrite, montrée (cœur ou étoile qui attend) et, à 4 ans, dite
      if (erreur) {
        if (!/class="mot ensemble"/.test(fin.c)) soucis.push(ou + ' : réussite après erreur sans mot d’explication (' + t + ')');
        if (age === '4' && !EN) { if (/ensemble/.test(fin.e) && j.d.some(x => /On en refait une ensemble/.test(x))) doux++; else soucis.push(ou + ' : « on en refait une ensemble » ni dit ni montré (' + t + ')'); }
      }
      if (!erreur && dette && EN) aides++;
      if (!erreur && dette && !EN) {
        aides++;                          // l'exercice de rattrapage, sans étoile
        if (/promise/.test(fin.e) && /class="mot promesse"/.test(fin.c) && j.d.some(x => /La prochaine étoile est pour toi/.test(x))) promis++; else soucis.push(ou + ' : « la prochaine étoile est pour toi » ni dit ni montré (' + t + ')');
      }
      if (erreur) aides++;
      dette = age === '4' && erreur;
      tours++;
      await suivantOuBravo(p, avant.gen);
      if ((await etat(p)).bravo) break;
      if (tours > 40) { soucis.push(ou + ' : étape sans fin'); break; }
    }
    const but = await p.evaluate(a => Tables.ETAPES[a[0]][a[1]].nb, [age, k]);
    const paquets = await p.evaluate(a => (JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}').paquets || 0), age);
    const lien = await p.locator('#paquet').isVisible();
    await p.waitForTimeout(420); await ecran(p, taille.nom + '-bravo' + (i + 1));
    const jb = await journal(p, taille.nom + '-bravo');
    if (muets) soucis.push(taille.nom + '-' + (i + 1) + ' : ' + muets + ' consigne(s) non dite(s) à voix haute');
    if (m < 3 && !jb.d.some(x => /Bravo|Well done/.test(x))) soucis.push(taille.nom + '-4-' + (i + 1) + ' : le bravo n’est pas dit');
    dit(tours === but + aides && paquets === paq0 + i + 1 && lien, 'marche ' + m + ', potion ' + (i + 1) + ' : ' + tours + ' exercices (' + aides + ' sans étoile : erreur volontaire, rattrapage' + (doux ? ' annoncé gentiment' : '') + ') pour ' + but + ' étoiles, paquet n° ' + paquets + (lien ? ' offert' : ' NON offert'));
    if (CAP && (i === 0 || i === n - 1)) await p.screenshot({ path: CAP + '/' + taille.nom + '-bravo' + (i + 1) + '.png' });
    if (i % 2 === 0 && i + 1 < n) { await clic(p, '#suite'); dit(await p.evaluate(() => __tables.etat.etape) === l[i + 1], 'le bouton « Potion suivante » mène à la potion ' + (i + 2)); await clic(p, '#maison'); }
    else if (i === n - 1 && m < 5) { await clic(p, '#suite'); dit(await p.evaluate(() => __tables.etat.m) === m + 1, 'marche ' + m + ' finie : « Un cran plus loin » mène à la marche ' + (m + 1)); await p.waitForTimeout(520); await clic(p, '.marche[data-m="' + m + '"]'); }
    else await clic(p, '#versCarte');
    dit(await p.locator('#fete i').count() === 0, 'marche ' + m + ', potion ' + (i + 1) + ' : plus de confettis une fois le bravo fermé');
  }
  dit(await p.locator('.potion.fait').count() === n, 'marche ' + m + ' : les ' + n + ' potions sont marquées réussies');
  await p.waitForTimeout(250); await ecran(p, taille.nom + '-carte' + '-fin');
  if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-carte' + '-fin.png' });
}

async function jouerTaille(nav, taille) {
  console.log(taille.nom + ' ' + taille.w + ' × ' + taille.h);
  const p = await ouvrir(nav, taille), avant = soucis.length;
  await p.waitForTimeout(300); await ecran(p, taille.nom + '-accueil');
  if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-accueil.png' });
  for (const m of MARCHES) { await jouerMarche(p, m, taille, {}); await clic(p, '#changer'); await p.waitForTimeout(520); }
  if (MARCHES.indexOf(2) >= 0) await rejouer(p, taille);
  await journal(p, taille.nom + '-fin');
  const neufs = [...new Set(soucis.slice(avant))];
  dit(!neufs.length, 'aucun débordement, aucune cible de moins de 44 px, aucun texte coupé ni mal écrit, aucune aide manquante' + (neufs.length ? ' : ' + neufs.length + ' souci(s)' : ''));
  dit(!p.erreurs.length, 'aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs.slice(0, 3).join(' | ') : ''));
  if (CAP) fs.writeFileSync(CAP + '/textes-' + taille.nom + '-' + MARCHES.join('') + '.txt', [...textesVus].sort().join('\n') + '\n');
  await p.context().close();
}
// la marche 2 est finie : une potion rejouée, le tableau magique, puis la mémoire après rechargement
async function rejouer(p, taille) {
  await clic(p, '.age[data-age="7"]'); await p.waitForTimeout(520); await clic(p, '.marche[data-m="2"]');
  const combien = await p.evaluate(() => JSON.parse(localStorage.getItem('cartes-album-7')).paquets);
  // rejouer une potion déjà réussie : pas de deuxième paquet
  await clic(p, '.potion[data-i="2"]');
  await finirEtape(p);
  dit(await p.evaluate(() => JSON.parse(localStorage.getItem('cartes-album-7')).paquets) === combien && !(await p.locator('#paquet').isVisible()), 'potion rejouée : toujours ' + combien + ' paquets, pas de nouveau paquet annoncé');
  await clic(p, '#versCarte');

  // le tableau magique : dix questions, une erreur volontaire à la deuxième, qui doit revenir
  await clic(p, '#versTableau');
  let rate = '', revenu = false, q = 0;
  for (;;) {
    await p.waitForFunction(() => document.querySelector('#vue .equation') && !__tables.etat.fini);
    const e = await etat(p);
    if (q === 0) { await p.waitForTimeout(450); await ecran(p, taille.nom + '-tableau'); if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-tableau.png' }); }
    if (await p.evaluate(r => [...document.querySelectorAll('#cote .ici')].some(c => c.textContent.trim() === String(r)), e.ex.rep)) soucis.push(taille.nom + ' : le tableau magique montre la réponse de la question posée');
    if (e.ex.revient && e.ex.fait === rate) revenu = true;
    if (q === 1) rate = e.ex.fait;
    await resoudre(p, q === 1, q === 1 ? taille.nom + '-tableau' : '');
    await fini(p, e.gen); q++;
    await suivantOuBravo(p, e.gen);
    if ((await etat(p)).bravo) break;
    if (q > 20) { soucis.push('tableau sans fin'); break; }
  }
  const m = await p.evaluate(() => JSON.parse(localStorage.getItem('tables-progres')));
  dit(revenu && q >= 10 && q <= 14 && m.srs[rate] && m.srs[rate].r >= 0, 'tableau magique : ' + q + ' questions, ' + rate.replace('x', ' × ') + ' raté exprès puis reposé dans la même série');
  await p.waitForTimeout(450); await ecran(p, taille.nom + '-tableau-fin');
  if (CAP) await p.screenshot({ path: CAP + '/' + taille.nom + '-tableau-fin.png' });
  // la mémoire survit au rechargement
  await p.reload(); await p.waitForSelector('.age'); await clic(p, '.age[data-age="7"]');
  const colories = await p.evaluate(() => { __tables.tableau(); return document.querySelectorAll('#cote .p:not(.b0)').length; });
  dit(await p.evaluate(() => __tables.memoire().fait['7'].filter(Boolean).length) >= 10 && colories >= 8, 'après rechargement : les potions gardées, ' + colories + ' cases du tableau coloriées');
}

// ---------- les cas à part ----------
const TAB = TAILLES[0];
async function hasard(nav, m) {
  const age = m ? '7' : '4', L = require('../exercices.js').MARCHES[m];
  console.log('au hasard : un robot tape partout, sur chaque étape');
  const liste = [];
  L.forEach(e => liste.push([age, e]));
  // 120 touches au hasard sur tout ce qui se touche. Le hasard peut avoir de la chance une fois : on ne compte un souci que s'il finit l'étape deux fois de suite.
  const un = async ([age, etape]) => {
    let e, taps, erreurs = [], essais = 0;
    do {
      const p = await ouvrir(nav, TAB);
      await clic(p, '.age[data-age="' + age + '"]'); await p.evaluate(e => __tables.etape(e), etape);
      taps = 0; essais++;
      for (let i = 0; i < 120 && !(await etat(p)).bravo; i++) {
        const b = p.locator('#jeu button:visible:not(:disabled)'), n = await b.count();
        if (n) { await b.nth(Math.floor(Math.random() * n)).click({ timeout: 800 }).catch(() => {}); taps++; }
        await p.waitForTimeout(25);
      }
      e = await etat(p); erreurs = erreurs.concat(p.erreurs);
      await p.context().close();
    } while (e.bravo && essais < 2);
    dit(!e.bravo && e.etoiles < e.but && !erreurs.length, 'marche ' + m + ', potion ' + (etape + 1) + ' : ' + taps + ' touches au hasard, ' + e.etoiles + ' étoile(s) sur ' + e.but + ', étape non réussie' + (essais > 1 ? ' (au deuxième essai)' : '') + (erreurs.length ? ', ERREUR ' + erreurs[0] : ''));
  };
  for (let i = 0; i < liste.length; i += 4) await Promise.all(liste.slice(i, i + 4).map(un));
}

async function doubleToucher(nav) {
  console.log('double toucher rapide');
  const p = await ouvrir(nav, TAB, { tactile: true });
  const deuxFois = async sel => { const b = await p.locator(sel).first().boundingBox(), x = b.x + b.width / 2, y = b.y + b.height / 2; await p.touchscreen.tap(x, y); await p.touchscreen.tap(x, y); };
  // les deux âges : le second toucher tombe sur la carte des potions qui vient d'arriver, il ne doit rien y lancer
  for (const age of ['7', '4']) {
    await deuxFois('.age[data-age="' + age + '"]'); await p.waitForTimeout(150);
    const ou = await p.evaluate(() => document.body.dataset.ecran); dit(ou === 'carte', 'deux touchers sur l’âge (' + age + ') : la carte des potions, et rien de lancé (' + ou + ')');
    if (age === '7') { if (ou !== 'carte') await clic(p, '#maison'); await p.waitForTimeout(520); await clic(p, '#changer'); await p.waitForTimeout(520); }
  }
  if (await p.evaluate(() => document.body.dataset.ecran) !== 'carte') await clic(p, '#maison');
  await p.waitForTimeout(520);
  await deuxFois('.potion[data-i="0"]'); await p.waitForSelector('.etagere .ing');
  let e = await etat(p);
  dit(e.i === 1 && e.etoiles === 0, 'deux touchers sur l’âge puis sur une potion : un seul exercice posé');
  for (let i = 0; i < e.ex.n; i++) await clic(p, '.etagere .ing');
  await deuxFois('.gros'); await fini(p, e.gen); await suivantOuBravo(p, e.gen);
  let f = await etat(p);
  dit(f.etoiles === 1 && f.i === 2, 'deux touchers sur « Ça y est ! » : une seule étoile, un seul exercice suivant');
  await p.evaluate(() => __tables.etape(1)); await p.waitForSelector('.nombre'); await p.waitForTimeout(120);
  e = await etat(p);
  await deuxFois('.nombre[data-v="' + e.ex.rep + '"]'); await fini(p, e.gen); await suivantOuBravo(p, e.gen); await p.waitForSelector('.nombre'); await p.waitForTimeout(120);
  f = await etat(p);
  dit(f.etoiles === 1 && f.i === 2, 'deux touchers sur le bon nombre : une seule étoile, la question suivante n’est pas sautée');
  // le toucher qui finit un exercice ne doit pas répondre à la question suivante (même endroit de l'écran)
  await p.evaluate(() => { __tables.etape(0); }); await finirEtape(p);
  await deuxFois('#suite'); await p.waitForSelector('.nombre');
  f = await etat(p);
  dit(f.etape === 1 && f.i === 1 && f.etoiles === 0 && !f.bravo, 'deux touchers sur « Potion suivante » : la potion 2 commence, une seule fois');
  dit(!p.erreurs.length, 'double toucher : aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs[0] : ''));
  await p.context().close();
}

async function deuxDoigts(nav) {
  console.log('deux doigts en même temps');
  const p = await ouvrir(nav, TAB, { tactile: true });
  const cdp = await p.context().newCDPSession(p);
  const milieu = async sel => { const b = await p.locator(sel).first().boundingBox(); return { x: Math.round(b.x + b.width / 2), y: Math.round(b.y + b.height / 2) }; };
  // des doigts posés ensemble, puis levés ensemble
  const poser = async pts => {
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [Object.assign({ id: 0 }, pts[0])] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: pts.map((q, i) => Object.assign({ id: i }, q)) });
    await p.waitForTimeout(60);
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    await p.waitForTimeout(120);
  };
  await p.touchscreen.tap(...Object.values(await milieu('.age[data-age="4"]'))); await p.waitForSelector('.potion');
  await p.evaluate(() => __tables.etape(1)); await p.waitForSelector('.nombre'); await p.waitForTimeout(150);
  let e = await etat(p);
  // 1. le pouce qui tient la tablette (posé sur le décor) et un doigt sur la bonne réponse : la réponse doit compter
  await poser([{ x: 30, y: 400 }, await milieu('.nombre[data-v="' + e.ex.rep + '"]')]);
  await fini(p, e.gen).catch(() => {});
  let f = await etat(p);
  dit(f.etoiles === 1, 'un pouce posé sur le décor + un doigt sur la bonne réponse : la réponse compte (une étoile)');
  await suivantOuBravo(p, e.gen); await p.waitForSelector('.nombre'); await p.waitForTimeout(150);
  // 2. deux doigts sur deux réponses à la fois (la bonne et une fausse) : ce n'est pas une réponse, rien ne casse
  e = await etat(p);
  await poser([await milieu('.nombre[data-v="' + e.ex.rep + '"]'), await milieu('.nombre:not([data-v="' + e.ex.rep + '"])')]);
  f = await etat(p);
  dit(f.etoiles === 1 && !f.fini && f.gen === e.gen, 'deux doigts sur deux réponses à la fois : aucune étoile, la question attend toujours');
  await p.touchscreen.tap(...Object.values(await milieu('.nombre[data-v="' + e.ex.rep + '"]'))); await fini(p, e.gen);
  f = await etat(p);
  dit(f.etoiles === 2, 'puis un seul doigt sur la bonne réponse : l’étoile arrive, le jeu n’est pas bloqué');
  // 3. toute la main posée sur les nombres : pas d'étoile
  await suivantOuBravo(p, e.gen); await p.waitForSelector('.nombre'); await p.waitForTimeout(150);
  e = await etat(p);
  const tous = []; for (let i = 0; i < await p.locator('.nombre').count(); i++) { const b = await p.locator('.nombre').nth(i).boundingBox(); tous.push({ x: Math.round(b.x + b.width / 2), y: Math.round(b.y + b.height / 2) }); }
  await poser(tous);
  f = await etat(p);
  dit(f.etoiles === 2 && !f.fini, 'toute la main posée sur les nombres : aucune étoile');
  dit(!p.erreurs.length, 'deux doigts : aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs[0] : ''));
  await p.context().close();
}

async function sauvegardes(nav) {
  console.log('sauvegarde abîmée, localStorage interdit');
  const abimees = ['{', '"abc"', '[]', '12', 'null', '{"fait":{"4":"oui","7":7},"srs":"x","tour":"y","son":"non"}',
    '{"son":true,"fait":{"4":[1,null,"x",true],"7":{"0":true}},"srs":{"7x8":{"b":99,"r":-5,"v":"z"},"zz":3,"2x3":null,"2x2":{"b":2,"r":1,"v":1e12}},"tour":-4}',
    '{"fait":{"4":[true,true],"7":[true]},"srs":{"2x5":{"b":"NaN","r":null},"5x5":[1,2]},"tour":1e400}'];
  for (const [n, texte] of abimees.entries()) {
    const p = await ouvrir(nav, TAB, { avant: t => { try { if (!sessionStorage.getItem('pose')) { localStorage.setItem('tables-progres', t); localStorage.setItem('cartes-album-4', '{{'); sessionStorage.setItem('pose', '1'); } } catch (e) { /* rien */ } }, avantArg: texte });
    await clic(p, '.age[data-age="4"]'); await clic(p, '.potion[data-i="0"]');
    const ok4 = await finirEtape(p);
    await clic(p, '#versCarte'); await clic(p, '#changer'); await clic(p, '.age[data-age="7"]'); await p.waitForTimeout(520); await clic(p, '.marche[data-m="2"]'); await clic(p, '#versTableau');
    for (let q = 0; q < 3; q++) { await p.waitForFunction(() => document.querySelector('#vue .equation') && !__tables.etat.fini); const e = await resoudre(p, q === 1, ''); await fini(p, e.gen); await suivantOuBravo(p, e.gen); }
    const m = await p.evaluate(() => { const m = JSON.parse(localStorage.getItem('tables-progres')); return { sain: Array.isArray(m.fait['4']) && Array.isArray(m.fait['7']) && m.fait['4'][0] === true && typeof m.son === 'boolean' && Number.isFinite(m.tour) && m.tour >= 3 && m.tour < 1e9 + 10 &&
      Object.keys(m.srs).every(k => /^\d+x\d+$/.test(k) && m.srs[k].b >= 0 && m.srs[k].b <= 5 && m.srs[k].r >= 0 && m.srs[k].r <= 3 && Number.isFinite(m.srs[k].v)), classes: [...document.querySelectorAll('#cote .p')].every(c => /\bb[0-5]\b/.test(c.className)) }; });
    dit(ok4 && m.sain && m.classes && !p.erreurs.length, 'sauvegarde abîmée n° ' + (n + 1) + ' (' + texte.slice(0, 44) + (texte.length > 44 ? '…' : '') + ') : on joue, la mémoire est réparée' + (p.erreurs.length ? ', ERREUR ' + p.erreurs[0] : ''));
    await p.context().close();
  }
  const interdits = { 'localStorage inaccessible (SecurityError)': () => { Object.defineProperty(window, 'localStorage', { get() { throw new DOMException('interdit', 'SecurityError'); }, configurable: true }); },
    'getItem et setItem qui lèvent': () => { Storage.prototype.getItem = Storage.prototype.setItem = Storage.prototype.removeItem = () => { throw new DOMException('plein', 'QuotaExceededError'); }; } };
  for (const nom of Object.keys(interdits)) {
    const p = await ouvrir(nav, TAB, { avant: interdits[nom] });
    await clic(p, '.age[data-age="4"]'); await clic(p, '.potion[data-i="0"]');
    const ok = await finirEtape(p);
    const lien = await p.locator('#paquet').isVisible(), texte = await p.locator('#bravoTexte').evaluate(e => e.textContent);
    await clic(p, '#suite'); await p.waitForSelector('.nombre');
    const suite = await etat(p);
    await clic(p, '#son');
    dit(ok && !lien && suite.etape === 1 && !p.erreurs.length, nom + ' : la potion se joue, aucun paquet annoncé (« ' + texte + ' »), la suivante s’ouvre' + (p.erreurs.length ? ', ERREUR ' + p.erreurs[0] : ''));
    await p.context().close();
  }
}

async function navigation(nav) {
  console.log('rechargement et bouton retour en cours de partie, son coupé, voix, paquet, mouvements réduits, onglet caché');
  let p = await ouvrir(nav, TAB);
  await clic(p, '.age[data-age="4"]'); await clic(p, '.potion[data-i="0"]'); await finirEtape(p); await clic(p, '#suite'); await p.waitForSelector('.nombre');
  let e = await resoudre(p, false, ''); await fini(p, e.gen);
  await p.reload(); await p.waitForSelector('.age');
  let acc = await p.evaluate(() => document.body.dataset.ecran);
  await clic(p, '.age[data-age="4"]');
  dit(acc === 'accueil' && await p.locator('.potion.fait').count() === 1 && await p.locator('.potion:disabled').count() === 0 && await p.locator('.potion.ouvert').getAttribute('data-i') === '1', 'rechargement au milieu de la potion 2 : retour à l’accueil, potion 1 gardée, toutes ouvertes, la 2 brille');
  await clic(p, '.potion[data-i="1"]'); await p.waitForSelector('.nombre');
  await p.goto('about:blank'); await p.goBack(); await p.waitForSelector('.age'); await p.evaluate(() => __tables.rythme(0.12));
  await clic(p, '.age[data-age="4"]'); await clic(p, '.potion[data-i="1"]'); const okRetour = await finirEtape(p);
  dit(okRetour && await p.evaluate(() => __tables.memoire().fait['4'][1] === true), 'quitter la page en pleine partie puis bouton retour : le jeu repart, la potion 2 se termine');
  dit((await p.getAttribute('#retour', 'href')) === '../jeux/', 'le lien « Jeux » mène toujours à ../jeux/');
  // son coupé : plus un mot, et le réglage est gardé
  await clic(p, '#versCarte'); await clic(p, '#son'); await p.evaluate(() => { window.__dit = []; });
  await clic(p, '.potion[data-i="0"]'); await finirEtape(p);
  const mots = await p.evaluate(() => window.__dit.length);
  await p.reload(); await p.waitForSelector('.age');
  dit(mots === 0 && await p.getAttribute('#son', 'aria-pressed') === 'true', 'son coupé : la potion se joue sans un mot, et le son reste coupé après rechargement');
  dit(!p.erreurs.length, 'rechargement, retour, son coupé : aucune erreur dans la console' + (p.erreurs.length ? ' : ' + p.erreurs[0] : ''));
  await p.context().close();

  for (const voix of ['aucune', 'anglaise', 'vraie']) {
    p = await ouvrir(nav, TAB, { voix });
    await clic(p, '.age[data-age="4"]'); await clic(p, '.potion[data-i="0"]');
    const redire = await p.locator('#redire').isVisible(), ok = await finirEtape(p), d = await p.evaluate(() => window.__dit.length);
    const nom = { aucune: 'speechSynthesis absent', anglaise: 'aucune voix française installée', vraie: 'la voix du navigateur d’essai (sans doute muette)' }[voix];
    dit(ok && !p.erreurs.length && (voix === 'aucune' ? !redire : redire) && (voix !== 'anglaise' || d > 4), nom + ' : la potion 1 des 4 ans se joue jusqu’au bravo' + (voix === 'aucune' ? ', bouton « réécouter » retiré' : voix === 'anglaise' ? ', les consignes sont quand même dites (' + d + ')' : '') + (p.erreurs.length ? ', ERREUR ' + p.erreurs[0] : ''));
    await p.context().close();
  }

  // sans paquet.js (jeu ouvert seul), et avec « moins d'animations »
  p = await ouvrir(nav, TAB, { sansPaquet: true, calme: true });
  await clic(p, '.age[data-age="4"]'); await clic(p, '.potion[data-i="0"]'); await finirEtape(p);
  dit(!(await p.locator('#paquet').isVisible()) && await p.evaluate(() => typeof Paquet === 'undefined' && __tables.memoire().fait['4'][0] === true), 'sans paquet.js : la potion se termine, aucun paquet annoncé');
  dit(await p.locator('#fete i').count() === 0, 'mouvements réduits : pas de confettis');
  const anim = await p.evaluate(() => { __tables.etape(8); return getComputedStyle(document.querySelector('.sauteuse')).transitionDuration; });
  dit(parseFloat(anim) < 0.01 && !p.erreurs.length, 'mouvements réduits : transitions à ' + anim + ', aucune erreur');
  await p.context().close();

  // onglet caché : tout s'arrête, Mirette se tait
  p = await ouvrir(nav, TAB);
  const cache = await p.evaluate(() => {
    const voir = c => { Object.defineProperty(document, 'hidden', { value: c, configurable: true }); document.dispatchEvent(new Event('visibilitychange')); };
    let tu = false; const v = speechSynthesis.cancel; speechSynthesis.cancel = () => { tu = true; v(); };
    voir(true); const a = getComputedStyle(document.querySelector('#ciel i')).animationPlayState, b = getComputedStyle(document.querySelector('.flammes path')).animationPlayState;
    voir(false); return { a, b, tu, c: getComputedStyle(document.querySelector('#ciel i')).animationPlayState };
  });
  dit(cache.a === 'paused' && cache.b === 'paused' && cache.tu && cache.c === 'running', 'onglet caché : animations en pause (' + cache.a + '), voix coupée ; elles reprennent au retour (' + cache.c + ')');
  await p.context().close();
}

(async () => {
  if (CAP && !fs.existsSync(CAP)) fs.mkdirSync(CAP, { recursive: true });
  const nav = await chromium.launch();
  for (const taille of TAILLES) if (veut(taille.nom)) await jouerTaille(nav, taille);
  const CAS = { hasard0: () => hasard(nav, 0), hasard1: () => hasard(nav, 1), hasard2: () => hasard(nav, 2), hasard3: () => hasard(nav, 3), hasard4: () => hasard(nav, 4), hasard5: () => hasard(nav, 5), double: () => doubleToucher(nav), doigts: () => deuxDoigts(nav), abimees: () => sauvegardes(nav), navigation: () => navigation(nav) };
  // un cas qui se bloque est un souci, il n'empêche plus les suivants de parler
  for (const c of Object.keys(CAS)) if (veut('cas') || QUOI.indexOf(c) >= 0) try { await CAS[c](); } catch (e) { dit(false, c + ' : PANNE ' + e.message.split('\n').slice(0, 3).join(' ')); }
  await nav.close();
  const uniques = [...new Set(soucis)];
  console.log('\n' + (uniques.length ? uniques.length + ' souci(s) :\n  ' + uniques.join('\n  ') : 'Tout est bon.'));
  process.exit(uniques.length ? 1 : 0);
})().catch(e => { console.error(e); process.exit(1); });
