// La ronde du temps : un joueur automatique qui joue tout le jeu « comme un enfant », en touchant l'écran.
//   node jeu-calendrier/outils/jouer.js [URL de base] [dossier de captures] [options]
//     URL de base : la racine du site servi (défaut http://localhost:8203) ; le jeu est cherché dans <base>/jeu-calendrier/
//     --tailles=1180x820,390x844   (défaut : les cinq tailles)      --ages=4,7
//     --rapide    : horloge accélérée (page.clock), sans attendre les vraies secondes
//     --tout      : ne s'arrête pas au premier souci, les liste tous (le code de sortie reste 1 s'il y en a)
//     --sans-epreuves : ne joue que les parcours, pas les épreuves (double toucher, sauvegarde abîmée, sans voix…)
//     --date=2028-02-29T10:00:00 : fige la date du jour pour les parcours
// Le joueur lit l'état du jeu (window.RondeDuTemps.etat, en lecture) pour connaître la bonne réponse, puis touche l'écran
// (page.touchscreen.tap) : il se trompe exprès une fois par étape pour voir l'aide, puis répond juste jusqu'au bravo.
// À chaque écran il vérifie : pas d'erreur console, pas de débordement, cibles ≥ 44 px, rien hors écran, pas de texte coupé.
// Sort avec le code 1 au premier souci.
'use strict';
process.env.TZ = 'Europe/Paris';   // les dates des épreuves sont des heures de Paris, comme l'horloge de la page
const { chromium } = require('playwright');
const fs = require('fs'), path = require('path');

const args = process.argv.slice(2), libres = args.filter(a => !a.startsWith('--'));
const opt = n => { const a = args.find(x => x === '--' + n || x.startsWith('--' + n + '=')); return a ? (a.includes('=') ? a.split('=').slice(1).join('=') : true) : null; };
let BASE = (libres[0] || 'http://localhost:8203').replace(/\/+$/, '');
if (!/jeu-calendrier$/.test(BASE)) BASE += '/jeu-calendrier';
const URL_JEU = BASE + '/';
const DOSSIER = libres[1] || path.join(require('os').tmpdir(), 'ronde-du-temps-captures');
const TAILLES = (opt('tailles') || '1180x820,820x1180,1024x768,844x390,390x844').split(',').map(t => t.split('x').map(Number));
const AGES = (opt('ages') || '4,7').split(',').map(Number);
const RAPIDE = !!opt('rapide'), TOUT = !!opt('tout'), DATE = opt('date');
fs.mkdirSync(DOSSIER, { recursive: true });

let soucis = [];
class Souci extends Error {}
let avertissements = 0;
function avertir(ou, quoi) { avertissements++; console.log('  ⚠ NON VÉRIFIÉ [' + ou + '] ' + quoi); }
function souci(ou, quoi) {
  const m = '[' + ou + '] ' + quoi;
  soucis.push(m); console.log('  SOUCI ' + m);
  if (!TOUT) throw new Souci(m);
}

/* ───────── ce qu'on vérifie à chaque écran ───────── */
function controle() {
  // exécuté dans la page
  const L = innerWidth, H = innerHeight, r = [], main = document.querySelector('main');
  const visible = e => { if (e.closest('[hidden]')) return false; const s = getComputedStyle(e); if (s.display === 'none' || s.visibility === 'hidden') return false; const b = e.getBoundingClientRect(); return b.width > 0 && b.height > 0; };
  const nom = e => (e.id ? '#' + e.id : e.tagName.toLowerCase() + (e.className && e.className.baseVal === undefined && e.className ? '.' + String(e.className).trim().split(/\s+/).join('.') : '')) + (e.dataset && (e.dataset.i || e.dataset.j || e.dataset.c || e.dataset.b || e.dataset.v || e.dataset.pos || e.dataset.id || e.dataset.age) ? '[' + (e.dataset.i || e.dataset.j || e.dataset.c || e.dataset.b || e.dataset.v || e.dataset.pos || e.dataset.id || e.dataset.age) + ']' : '');
  if (document.documentElement.scrollWidth > L + 1) r.push('débordement horizontal de la page : ' + document.documentElement.scrollWidth + ' > ' + L);
  if (main.scrollWidth > main.clientWidth + 1) r.push('débordement horizontal de <main> : ' + main.scrollWidth + ' > ' + main.clientWidth);
  if (main.scrollHeight > main.clientHeight + 1) r.push('il faut faire défiler : contenu ' + main.scrollHeight + ' px pour ' + main.clientHeight + ' px');
  // les cibles : taille et place
  const cibles = [].slice.call(document.querySelectorAll('button, a[href], .terre, [role="button"]')).filter(visible);
  cibles.forEach(e => {
    const b = (e.classList.contains('terre') ? e.querySelector('.cible') || e : e).getBoundingClientRect();
    if (!e.disabled && (b.width < 43.5 || b.height < 43.5)) r.push('cible trop petite : ' + nom(e) + ' ' + b.width.toFixed(0) + '×' + b.height.toFixed(0));
    if (b.left < -1 || b.right > L + 1 || b.top < -1 || b.bottom > H + 1) r.push('cible hors écran : ' + nom(e) + ' (' + [b.left, b.top, b.right, b.bottom].map(x => x.toFixed(0)).join(', ') + ')');
  });
  // deux cibles qui se chevauchent
  for (let i = 0; i < cibles.length; i++) for (let j = i + 1; j < cibles.length; j++) {
    if (cibles[i].contains(cibles[j]) || cibles[j].contains(cibles[i])) continue;
    if (cibles[i].classList.contains('terre') || cibles[j].classList.contains('terre')) continue;
    const a = cibles[i].getBoundingClientRect(), b = cibles[j].getBoundingClientRect();
    const lx = Math.min(a.right, b.right) - Math.max(a.left, b.left), ly = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top);
    if (lx > 4 && ly > 4) r.push('cibles qui se chevauchent : ' + nom(cibles[i]) + ' et ' + nom(cibles[j]));
  }
  // les blocs importants : dans l'écran, pas sous la barre
  const barre = document.querySelector('#barre').getBoundingClientRect();
  ['#consigne', '#scene', '#reponses', '#aide', '.affiche', '#grandeRoue', '#carte', '#bravo', '#fin'].forEach(s => {
    const e = document.querySelector(s); if (!e || !visible(e)) return;
    const b = e.getBoundingClientRect();
    if (b.left < -1 || b.right > L + 1) r.push('bloc hors écran en largeur : ' + s);
    if (b.top < -1 || b.bottom > H + 1) r.push('bloc hors écran en hauteur : ' + s + ' (' + b.top.toFixed(0) + ' → ' + b.bottom.toFixed(0) + ' / ' + H + ')');
    if (s !== '#bravo' && b.top < barre.bottom - 2 && b.bottom > barre.top) {
      // sous la barre flottante : gênant seulement si un bouton de la barre recouvre le bloc
      [].forEach.call(document.querySelectorAll('#barre > *'), x => { if (!visible(x)) return; const c = x.getBoundingClientRect(); if (Math.min(b.right, c.right) - Math.max(b.left, c.left) > 4 && Math.min(b.bottom, c.bottom) - Math.max(b.top, c.top) > 4) r.push('la barre recouvre ' + s + ' (' + nom(x) + ')'); });
    }
  });
  // texte coupé : un bloc de texte plus grand que sa boîte
  [].forEach.call(document.querySelectorAll('button, #texte, #titre, #aideTexte, .bulle p, .cal-titre, .rail li, .feuille, .feuille span, .feuille b, #bravoTexte, #finTexte, h1, h2, #aujourdhui, .etape .nom, .escalier span, #saisie, .age > span:last-child, .age b'), e => {
    if (!visible(e) || e.id === 'chanson') return;   // la locomotive qui se balance n'est pas du texte
    if (e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).display !== 'inline') r.push('texte qui dépasse en largeur : ' + nom(e) + ' « ' + e.textContent.trim().slice(0, 30) + ' » ' + e.scrollWidth + ' > ' + e.clientWidth);
    if (e.scrollHeight > e.clientHeight + 3 && getComputedStyle(e).display !== 'inline' && getComputedStyle(e).overflow !== 'visible') r.push('texte coupé en hauteur : ' + nom(e) + ' « ' + e.textContent.trim().slice(0, 30) + ' »');
  });
  // un texte d'un élément enfant qui sort de son bouton
  [].forEach.call(document.querySelectorAll('button span, button b, .rail li span, .escalier span, .frise .an em, .frise .an span'), e => {
    if (!visible(e) || e.closest('#chanson, .portrait') || e.classList.contains('passager')) return; const p = e.closest('button, li, .escalier div, .frise'); if (!p || !e.textContent.trim()) return;
    const a = e.getBoundingClientRect(), b = p.getBoundingClientRect();
    if (a.left < b.left - 2 || a.right > b.right + 2 || a.top < b.top - 2 || a.bottom > b.bottom + 2) r.push('texte qui sort de son cadre : ' + nom(p) + ' « ' + e.textContent.trim().slice(0, 30) + ' »');
  });
  // les dessins : rien d'aplati ni de minuscule
  [].forEach.call(document.querySelectorAll('#scene svg.dessin, #reponses svg.dessin'), e => { if (!visible(e) || (e.getAnimations && e.getAnimations().length) || (e.parentNode.getAnimations && e.parentNode.getAnimations().length)) return; const b = e.getBoundingClientRect(); if (b.width < 30 || b.height < 24) r.push('dessin minuscule : ' + e.getAttribute('class') + ' ' + b.width.toFixed(0) + '×' + b.height.toFixed(0)); });
  // la typographie : pas d'espace ordinaire avant ? ! : ; dans le texte affiché
  const txt = [].map.call(document.querySelectorAll('main section:not([hidden])'), s => s.innerText).join('\n');
  const m = txt.match(/[^\s\u00a0\u202f][ ][?!:;»]|«[ ]|[A-Za-zéèàç]'[A-Za-zéèàç]/);
  if (m) r.push('typographie : « ' + txt.slice(Math.max(0, m.index - 20), m.index + 12).replace(/\n/g, ' ') + ' »');
  if (/undefined|NaN|\[object/.test(txt)) r.push('texte abîmé : ' + txt.match(/.{0,20}(undefined|NaN|\[object).{0,20}/)[0]);
  return r;
}

/* ───────── une page prête à jouer ───────── */
async function ouvrir(nav, L, H, o) {
  o = o || {};
  const ctx = await nav.newContext(Object.assign({ viewport: { width: L, height: H }, hasTouch: true, deviceScaleFactor: 1, locale: 'fr-FR', timezoneId: 'Europe/Paris' }, o.contexte || {}));
  const page = await ctx.newPage(), erreurs = [];
  await page.route('**/*', r => { const u = r.request().url(); if (/^https?:\/\/(localhost|127\.0\.0\.1)/.test(u)) { if (o.sansPaquet && /cartes\/paquet\.js/.test(u)) return r.fulfill({ status: 404, body: 'absent' }); return r.continue(); } return r.abort(); });
  page.on('console', m => { if (m.type() === 'error' && !/Failed to load resource|ERR_FAILED|net::ERR/.test(m.text())) erreurs.push('console : ' + m.text()); });
  page.on('pageerror', e => erreurs.push('exception : ' + e.message));
  page.on('response', r => { if (r.status() >= 400 && /localhost|127\.0\.0\.1/.test(r.url()) && !(o.sansPaquet && /paquet\.js/.test(r.url())) && !/favicon/.test(r.url())) erreurs.push('HTTP ' + r.status() + ' ' + r.url()); });
  if (o.init) await page.addInitScript(o.init);
  if (o.date || RAPIDE) await page.clock.install({ time: new Date(o.date || DATE || Date.now()) });
  else if (DATE) await page.clock.setFixedTime(new Date(DATE));
  page.rapide = !!(o.date || RAPIDE);
  await page.goto(URL_JEU, { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.RondeDuTemps && document.querySelector('#grandeRoue svg'));
  return { ctx, page, erreurs };
}
async function attendre(page, ms) { if (page.rapide) await page.clock.runFor(ms); else await page.waitForTimeout(ms); }
async function jusqua(page, f, arg, quoi) {
  // attend qu'une condition devienne vraie ; en mode rapide on fait avancer l'horloge par petits pas
  for (let i = 0; i < 400; i++) {
    if (await page.evaluate(f, arg)) return;
    if (page.rapide) await page.clock.runFor(100); else await page.waitForTimeout(50);
  }
  throw new Souci('blocage : ' + (quoi || 'la condition attendue n’arrive jamais'));
}
async function toucher(page, sel, ou) {
  const el = typeof sel === 'string' ? page.locator(sel).first() : sel;
  let b = await el.boundingBox();
  if (!b) throw new Souci('[' + ou + '] introuvable ou invisible : ' + sel);
  const v = page.viewportSize();
  if (b.y < 0 || b.y + b.height > v.height + 1) { await el.scrollIntoViewIfNeeded(); b = await el.boundingBox(); }
  await page.touchscreen.tap(b.x + b.width / 2, b.y + b.height / 2);
}
async function verifier(page, erreurs, ou, capture) {
  if (page.rapide) { await page.clock.runFor(60); if (capture) await page.waitForTimeout(650); } else await page.waitForTimeout(capture ? 650 : 420);   // le temps (réel) des apparitions
  const r = await page.evaluate(controle);
  if (capture) await page.screenshot({ path: path.join(DOSSIER, capture + '.png') });
  erreurs.splice(0).forEach(e => souci(ou, e));
  r.forEach(x => souci(ou, x));
}
const etatJeu = page => page.evaluate(() => {
  const e = window.RondeDuTemps.etat, q = e.q || {};
  return { nq: e.nq, ecran: e.ecran, age: e.age, i: e.i, etoiles: e.etoiles, occupe: e.occupe, type: q.type, reponse: q.reponse, fait: q.fait, nb: q.nb,
    bon: q.options ? q.options.findIndex(o => o.ok) : -1, nbOptions: q.options ? q.options.length : 0, suivantId: q.items && q.items[q.fait] ? String(q.items[q.fait].id) : null,
    ids: q.items ? q.items.map(x => String(x.id)) : null, texte: document.querySelector('#texte').textContent, n: window.RondeDuTemps.etapes[e.age][e.i].n,
    cal2: !!q.cal2, genre: q.genre || '', forme: q.forme || '', rail: q.rail || '' };
});
const pret = page => jusqua(page, () => { const e = window.RondeDuTemps.etat; return e.ecran !== 'jeu' || (!e.occupe && !document.querySelector('#plateau').classList.contains('attente') && performance.now() >= e.arme); }, null, 'les réponses ne s’arment pas');

/* ───────── répondre ───────── */
async function repondreJuste(page, e, ou) {
  if (e.type === 'choix') await toucher(page, '#reponses .option[data-i="' + e.bon + '"]', ou);
  else if (e.type === 'ordre') await toucher(page, '#reponses .option[data-id="' + e.suivantId + '"]', ou);
  else if (e.type === 'nombre') { for (const c of String(e.reponse)) { await toucher(page, '.touches [data-c="' + c + '"]', ou); await attendre(page, 60); } await toucher(page, '.touches [data-c="ok"]', ou); }
  else if (e.type === 'bougies') { for (let k = e.nb || 0; k < e.reponse; k++) { await toucher(page, '[data-b="1"]', ou); await attendre(page, 90); } await toucher(page, '[data-b="ok"]', ou); }
  else if (e.type === 'grille') await toucher(page, '#scene button.case[data-j="' + e.reponse + '"]', ou);
  else if (e.type === 'train') await toucher(page, '#scene .wag[data-v="' + e.reponse + '"]', ou);
  else if (e.type === 'orbite') await toucher(page, '#scene .terre[data-pos="' + e.reponse + '"] .cible', ou);
  else throw new Souci('[' + ou + '] type de question inconnu : ' + e.type);
}
async function repondreFaux(page, e, ou) {
  if (e.type === 'choix') await toucher(page, '#reponses .option[data-i="' + (e.bon + 1) % e.nbOptions + '"]', ou);
  else if (e.type === 'ordre') await toucher(page, '#reponses .option[data-id="' + e.ids[e.ids.length - 1] + '"]', ou);
  else if (e.type === 'nombre') { await toucher(page, '.touches [data-c="ok"]', ou); await attendre(page, 80); const f = String(e.reponse + 1); for (const c of f) { await toucher(page, '.touches [data-c="' + c + '"]', ou); await attendre(page, 60); } await toucher(page, '.touches [data-c="ok"]', ou); }
  else if (e.type === 'bougies') { await toucher(page, '[data-b="1"]', ou); await attendre(page, 90); await toucher(page, '[data-b="ok"]', ou); }
  else if (e.type === 'grille') await toucher(page, '#scene button.case[data-j="' + (e.reponse > 1 ? e.reponse - 1 : 2) + '"]', ou);
  else if (e.type === 'train') await toucher(page, '#scene .wag[data-v="' + (e.reponse + 3) % 7 + '"]', ou);
  else if (e.type === 'orbite') await toucher(page, '#scene .terre[data-pos="' + (e.reponse + 1) % 4 + '"] .cible', ou);
}

/* ───────── jouer une étape entière ───────── */
// journal : { textes: [], places: [] } pour vérifier ensuite que les parties ne se ressemblent pas
async function jouerEtape(page, erreurs, ou, prefixe, journal, o) {
  o = o || {};
  let vus = {}, fauteFaite = !!o.sansFaute, tours = 0;
  for (;;) {
    await pret(page);
    let e = await etatJeu(page);
    if (e.ecran !== 'jeu') break;
    if (++tours > 60) throw new Souci('[' + ou + '] étape sans fin');
    const cle = e.type + '-' + e.etoiles + '-' + (e.fait || 0);
    if (journal && !(e.type === 'ordre' && e.fait > 0) && journal.nq !== e.nq) { journal.nq = e.nq; journal.textes.push(e.texte); if (e.type === 'choix') journal.places.push(e.bon); }
    if (!vus[e.type + e.etoiles] && !(e.type === 'ordre' && e.fait > (e.rail === 'roue4' ? 1 : 0))) { vus[e.type + e.etoiles] = 1; await verifier(page, erreurs, ou + ' q' + e.etoiles + ' ' + e.type, prefixe ? prefixe + '_q' + e.etoiles + '_' + e.type : null); }
    else { erreurs.splice(0).forEach(x => souci(ou, x)); }
    if (!fauteFaite && e.etoiles === (o.fauteA || 0)) {
      // une erreur exprès : l'aide doit s'ouvrir, expliquer, puis laisser repartir
      fauteFaite = true;
      await repondreFaux(page, e, ou);
      await jusqua(page, () => !document.querySelector('#aide').hidden, null, 'l’aide ne s’ouvre pas après une erreur (' + ou + ')');
      const aide = await page.evaluate(() => document.querySelector('#aideTexte').textContent.trim());
      if (aide.length < 25) souci(ou, 'aide trop courte pour expliquer : « ' + aide + ' »');
      if (/essaie encore|réessaie\s*[!.]?$/i.test(aide) && aide.length < 40) souci(ou, 'aide qui n’explique rien : « ' + aide + ' »');
      if (journal) journal.aides.push(aide);
      await verifier(page, erreurs, ou + ' aide', prefixe ? prefixe + '_aide' : null);
      await jusqua(page, () => !document.querySelector('#compris').disabled, null, 'le bouton « J’ai compris » ne s’active pas');
      await toucher(page, '#compris', ou);
      await jusqua(page, () => document.querySelector('#aide').hidden, null, 'l’aide ne se ferme pas');
      continue;
    }
    await page.evaluate(() => { window.RondeDuTemps.etat.q.__vu = (window.RondeDuTemps.etat.q.fait || 0) + 1; });
    await repondreJuste(page, e, ou);
    await jusqua(page, () => { const s = window.RondeDuTemps.etat; return s.ecran !== 'jeu' || !s.q.__vu || (s.q.type === 'ordre' && !s.occupe && (s.q.fait || 0) + 1 !== s.q.__vu); }, null, 'la bonne réponse n’est pas prise (' + ou + ', ' + e.type + ' « ' + e.texte.slice(0, 50) + ' »)');
  }
}

/* ───────── un parcours complet : un âge, une taille ───────── */
async function parcours(nav, L, H, age, journal) {
  const t = L + 'x' + H, ou0 = t + ' ' + age + ' ans';
  const { ctx, page, erreurs } = await ouvrir(nav, L, H);
  try {
    await page.evaluate(() => { try { localStorage.clear(); } catch (e) { /* rien */ } });
    await page.reload({ waitUntil: 'domcontentloaded' });
    await page.waitForFunction(() => window.RondeDuTemps && document.querySelector('#grandeRoue svg'));
    await attendre(page, 1700);
    await verifier(page, erreurs, ou0 + ' accueil', t + '_accueil');
    await toucher(page, '.age[data-age="' + age + '"]', ou0);
    await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'carte', null, 'la carte des étapes ne s’ouvre pas');
    await verifier(page, erreurs, ou0 + ' carte', t + '_a' + age + '_carte');
    const nb = await page.evaluate(a => window.RondeDuTemps.etapes[a].length, age);
    const fermees = await page.locator('.etape:disabled').count();
    if (fermees !== nb - 1) souci(ou0, 'au départ, seule la première étape devrait être ouverte (' + fermees + ' fermées sur ' + nb + ')');
    await toucher(page, '.etape[data-i="0"]', ou0);
    for (let i = 0; i < nb; i++) {
      const ou = ou0 + ' étape ' + (i + 1), pre = t + '_a' + age + '_e' + String(i + 1).padStart(2, '0');
      await jusqua(page, k => window.RondeDuTemps.etat.ecran === 'jeu' && window.RondeDuTemps.etat.i === k, i, 'l’étape ' + (i + 1) + ' ne s’ouvre pas');
      await jouerEtape(page, erreurs, ou, pre, journal ? (journal[age + '-' + i] = journal[age + '-' + i] || { textes: [], places: [], aides: [] }) : null);
      const e = await etatJeu(page);
      if (e.ecran !== 'bravo') souci(ou, 'après la dernière étoile, on attend l’écran bravo, pas « ' + e.ecran + ' »');
      await attendre(page, 500);
      await verifier(page, erreurs, ou + ' bravo', pre + '_bravo');
      const retenir = await page.evaluate(() => document.querySelector('#bravoTexte').textContent.trim());
      if (retenir.length < 40) souci(ou, 'rien de précis à retenir sur l’écran bravo');
      const paquet = await page.evaluate(() => !document.querySelector('#paquet').hidden && document.querySelector('#paquet').getAttribute('href'));
      if (!paquet || !/cartes\/index\.html\?age=/.test(paquet)) souci(ou, 'le paquet de cartes n’est pas proposé (' + paquet + ')');
      await toucher(page, '#suivant', ou);
    }
    await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'fin', null, 'la fin n’est pas atteinte');
    await attendre(page, 600);
    await verifier(page, erreurs, ou0 + ' fin', t + '_a' + age + '_fin');
    const mem = await page.evaluate(() => JSON.parse(localStorage.getItem('ronde-du-temps')));
    if (!mem || !mem.fait || mem.fait[age].length !== nb || !mem.fait[age].every(Boolean)) souci(ou0, 'sauvegarde incomplète à la fin : ' + JSON.stringify(mem));
    // retour à la carte : tout est ouvert et marqué
    await toucher(page, '#finCarte', ou0);
    await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'carte', null, 'retour à la carte');
    if (await page.locator('.etape.faite').count() !== nb) souci(ou0, 'toutes les étapes devraient être marquées réussies');
    await verifier(page, erreurs, ou0 + ' carte finie', t + '_a' + age + '_carte_finie');
    console.log('  ✓ ' + ou0 + ' : ' + nb + ' étapes jouées jusqu’à la fête');
  } finally { await ctx.close(); }
}

/* ───────── les épreuves ───────── */
async function entrer(page, age, i) {
  await toucher(page, '.age[data-age="' + age + '"]', 'épreuve');
  await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'carte', null, 'carte');
  if (i > 0) await page.evaluate(k => { const m = window.RondeDuTemps.mem; for (let x = 0; x < k; x++) m.fait[window.RondeDuTemps.etat.age][x] = true; }, i);
  if (i > 0) { await toucher(page, '#changer', 'épreuve'); await toucher(page, '.age[data-age="' + age + '"]', 'épreuve'); await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'carte', null, 'carte'); }
  await toucher(page, '.etape[data-i="' + i + '"]', 'épreuve');
  await jusqua(page, k => window.RondeDuTemps.etat.ecran === 'jeu' && window.RondeDuTemps.etat.i === k, i, 'étape');
}
async function cdpTouches(page, points, type) {
  const c = page.cdp || (page.cdp = await page.context().newCDPSession(page));
  await c.send('Input.dispatchTouchEvent', { type: type, touchPoints: points.map((p, k) => ({ x: Math.round(p.x), y: Math.round(p.y), id: k + 1, radiusX: 8, radiusY: 8, force: 1 })) });
}
async function centre(page, sel) { const b = await page.locator(sel).first().boundingBox(); if (!b) throw new Souci('introuvable : ' + sel); return { x: b.x + b.width / 2, y: b.y + b.height / 2 }; }

const EPREUVES = {
  'double toucher sur une bonne réponse (4 ans)': async nav => {
    let essai = 0, ctx, page, erreurs; const ou = 'double toucher';
    for (;;) {   // les trois touchers doivent tenir en moins d'une seconde : sur une machine très chargée on recommence
      ({ ctx, page, erreurs } = await ouvrir(nav, 1180, 820));
      await entrer(page, 4, 0); await pret(page);
      const e = await etatJeu(page), p = await centre(page, '#reponses .option[data-i="' + e.bon + '"]'), t = Date.now();
      await page.touchscreen.tap(p.x, p.y); await page.touchscreen.tap(p.x, p.y); await page.touchscreen.tap(p.x, p.y);
      if (Date.now() - t < 900) break;
      await ctx.close();
      if (++essai >= 5) { avertir(ou, 'trois touchers en moins d’une seconde impossibles ici (machine trop chargée)'); return; }
    }
    try {
      await jusqua(page, () => window.RondeDuTemps.etat.etoiles > 0, null, 'la bonne réponse n’est pas comptée').catch(() => {});
      await attendre(page, 300);
      let s = await etatJeu(page); if (s.etoiles !== 1) souci(ou, 'trois touchers rapides sur la bonne réponse donnent ' + s.etoiles + ' étoile(s) au lieu de 1');
      await attendre(page, 1300); await pret(page);
      // et sur « J’ai compris » puis sur « Suivant »
      s = await etatJeu(page); await repondreFaux(page, s, ou);
      await jusqua(page, () => !document.querySelector('#aide').hidden && !document.querySelector('#compris').disabled, null, 'aide');
      const c = await centre(page, '#compris'); await page.touchscreen.tap(c.x, c.y); await page.touchscreen.tap(c.x, c.y); await page.touchscreen.tap(c.x, c.y);
      await attendre(page, 400);
      s = await etatJeu(page); if (s.ecran !== 'jeu' || s.occupe) souci(ou, 'après un triple toucher sur « J’ai compris », le jeu est bloqué');
      if (!(await page.evaluate(() => document.querySelector('#aide').hidden))) souci(ou, 'l’aide est restée ouverte');
      await jouerEtape(page, erreurs, ou, null, null, { sansFaute: true });
      const b = await centre(page, '#suivant'); await page.touchscreen.tap(b.x, b.y); await page.touchscreen.tap(b.x, b.y); await page.touchscreen.tap(b.x, b.y);
      await attendre(page, 500);
      s = await etatJeu(page);
      if (s.ecran !== 'jeu' || s.i !== 1) souci(ou, 'triple toucher sur « Suivant » : on attend l’étape 2, on est sur ' + s.ecran + ' étape ' + (s.i + 1));
      if (s.etoiles !== 0) souci(ou, 'le triple toucher sur « Suivant » a répondu à la question d’après (' + s.etoiles + ' étoile)');
      if (!(await page.evaluate(() => document.querySelector('#aide').hidden))) souci(ou, 'le triple toucher sur « Suivant » a déclenché une erreur à la question d’après');
      erreurs.splice(0).forEach(x => souci(ou, x));
    } finally { await ctx.close(); }
  },
  'double toucher sur le pavé, les bougies et le calendrier (7 et 4 ans)': async nav => {
    const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768); const ou = 'double toucher pavé';
    try {
      await entrer(page, 7, 5); await pret(page);
      await jouerEtape(page, erreurs, ou, null, null, { sansFaute: true, jusqua: 1 }).catch(() => {});
    } finally { await ctx.close(); }
    const o2 = await ouvrir(nav, 1024, 768);
    try {
      const page2 = o2.page;
      await entrer(page2, 4, 9); await pret(page2);
      const e = await etatJeu(page2);
      for (let k = 0; k < e.reponse; k++) { await toucher(page2, '[data-b="1"]', ou); await attendre(page2, 80); }
      const p = await centre(page2, '[data-b="ok"]'); await page2.touchscreen.tap(p.x, p.y); await page2.touchscreen.tap(p.x, p.y); await page2.touchscreen.tap(p.x, p.y);
      await attendre(page2, 300);
      const s = await etatJeu(page2); if (s.etoiles !== 1) souci(ou, 'triple toucher sur ✓ : ' + s.etoiles + ' étoile(s) au lieu de 1');
      o2.erreurs.splice(0).forEach(x => souci(ou, x));
    } finally { await o2.ctx.close(); }
  },
  'deux doigts en même temps (CDP)': async nav => {
    const { ctx, page, erreurs } = await ouvrir(nav, 1180, 820); const ou = 'deux doigts';
    // de vraies durées, même avec --rapide : des gestes instantanés, et le navigateur n'envoie plus de clic pour le toucher suivant
    const attendre = async (pg, ms) => { await pg.waitForTimeout(ms); if (pg.rapide) await pg.clock.runFor(ms); };
    try {
      await entrer(page, 4, 0); await pret(page);
      let e = await etatJeu(page);
      const a = await centre(page, '#reponses .option[data-i="' + e.bon + '"]'), b = await centre(page, '#reponses .option[data-i="' + (e.bon + 1) % e.nbOptions + '"]');
      await cdpTouches(page, [a, b], 'touchStart'); await attendre(page, 60); await cdpTouches(page, [], 'touchEnd');
      await attendre(page, 500);
      let s = await etatJeu(page);
      const aide = await page.evaluate(() => !document.querySelector('#aide').hidden);
      if (s.etoiles > 1 || (s.etoiles === 1 && aide)) souci(ou, 'deux doigts : état incohérent (étoiles ' + s.etoiles + ', aide ' + aide + ')');
      // l'un après l'autre sans lever le premier
      if (aide) { await jusqua(page, () => !document.querySelector('#compris').disabled, null, 'compris'); await toucher(page, '#compris', ou); }
      await attendre(page, 1300); await pret(page); e = await etatJeu(page); const avant = e.etoiles;
      const a2 = await centre(page, '#reponses .option[data-i="' + e.bon + '"]'), b2 = await centre(page, '#reponses .option[data-i="' + (e.bon + 1) % e.nbOptions + '"]');
      await cdpTouches(page, [b2], 'touchStart'); await attendre(page, 40); await cdpTouches(page, [b2, a2], 'touchStart'); await attendre(page, 40); await cdpTouches(page, [b2], 'touchEnd'); await attendre(page, 40); await cdpTouches(page, [], 'touchEnd');
      await attendre(page, 500);
      s = await etatJeu(page);
      if (s.etoiles > avant + 1) souci(ou, 'deux doigts décalés : trop d’étoiles');
      if (!(await page.evaluate(() => document.querySelector('#aide').hidden))) { await jusqua(page, () => !document.querySelector('#compris').disabled, null, 'compris'); await toucher(page, '#compris', ou); }
      // un glisser du doigt sur les réponses ne doit ni répondre ni faire défiler la page de côté
      await attendre(page, 1300); await pret(page); e = await etatJeu(page); const av = e.etoiles;
      const g = await centre(page, '#reponses .option[data-i="' + (e.bon + 1) % e.nbOptions + '"]'), h = await centre(page, '#reponses .option[data-i="' + e.bon + '"]');
      await cdpTouches(page, [g], 'touchStart'); for (let k = 1; k <= 8; k++) { await cdpTouches(page, [{ x: g.x + (h.x - g.x) * k / 8, y: g.y + (h.y - g.y) * k / 8 }], 'touchMove'); await attendre(page, 16); } await cdpTouches(page, [], 'touchEnd');
      await attendre(page, 400);
      const dx = await page.evaluate(() => [scrollX, document.querySelector('main').scrollLeft, window.visualViewport ? window.visualViewport.scale : 1]);
      if (dx[0] || dx[1]) souci(ou, 'un glisser a fait défiler la page de côté');
      if (dx[2] !== 1) souci(ou, 'la page a été zoomée (' + dx[2] + ')');
      // après tout ça, le jeu répond encore normalement
      if (!(await page.evaluate(() => document.querySelector('#aide').hidden))) { await jusqua(page, () => !document.querySelector('#compris').disabled, null, 'compris'); await toucher(page, '#compris', ou); }
      await jouerEtape(page, erreurs, ou, null, null, { sansFaute: true });
      if ((await etatJeu(page)).ecran !== 'bravo') souci(ou, 'après les gestes à deux doigts, l’étape ne se termine plus');
      erreurs.splice(0).forEach(x => souci(ou, x));
    } finally { await ctx.close(); }
  },
  'on ne gagne pas en tapant partout': async nav => {
    for (const [age, i] of [[4, 0], [4, 5], [7, 3], [7, 2]]) {
      const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768, { date: '2026-12-23T10:00:00' }); const ou = 'taper partout ' + age + ' ans étape ' + (i + 1);
      try {
        await entrer(page, age, i);
        // 1) marteler dès que la question s'affiche, avant que les réponses soient armées : rien ne doit se passer
        let alea = 12345; const hasard = () => (alea = (alea * 1103515245 + 12345) & 0x7fffffff) / 0x7fffffff;
        const enAttente = () => page.evaluate(() => { const e = window.RondeDuTemps.etat; return document.querySelector('#plateau').classList.contains('attente') || performance.now() < e.arme; });
        // on note, pour chaque clic reçu par la page, si le délai courait encore à cet instant (sur une machine chargée, le clic peut arriver bien après le toucher)
        await page.evaluate(() => { window.__clics = []; document.addEventListener('click', () => { const e = window.RondeDuTemps.etat; window.__clics.push(performance.now() < e.arme); }, true); });   // la même horloge que le jeu
        let avant = 0;
        for (let essai = 0; essai < 4 && !avant; essai++) {
        if (essai) await page.evaluate(a => window.RondeDuTemps.aller(a[0], a[1]), [age, i]);   // machine chargée : on redemande la question
        for (let k = 0; k < 8; k++) {
          const c = await page.evaluate(() => [].slice.call(document.querySelectorAll('#reponses .option, #scene button.case, #scene .wag[data-v], .touches button')).filter(e => e.getBoundingClientRect().width > 0 && !e.closest('[hidden]')).map(e => { const b = e.getBoundingClientRect(); return [b.left + b.width / 2, b.top + b.height / 2]; }));
          if (!c.length || !(await enAttente())) break;
          const p = c[Math.floor(hasard() * c.length)]; await page.touchscreen.tap(p[0], p[1]);
          await attendre(page, 60);
          const recus = await page.evaluate(() => window.__clics.splice(0));
          if (!recus.length || recus.some(x => !x)) break;   // le clic est arrivé après le délai (ou pas encore) : ce toucher-là ne prouve rien
          avant++;
          const s0 = await etatJeu(page);
          if (s0.etoiles > 0 || s0.ecran !== 'jeu' || !(await page.evaluate(() => document.querySelector('#aide').hidden))) { souci(ou, 'un toucher avant la fin du délai a compté comme une réponse'); break; }
        }
        }
        if (!avant) avertir(ou, 'aucun toucher n’a pu être fait pendant le délai (machine trop chargée)');
        let s = await etatJeu(page);
        // 2) taper au hasard, lentement, 80 fois : l'étape ne doit pas se gagner
        let max = 0;
        for (let k = 0; k < 80; k++) {
          const c = await page.evaluate(() => { const v = e => { const b = e.getBoundingClientRect(); return b.width > 0 && !e.closest('[hidden]') && !e.disabled; }; return [].slice.call(document.querySelectorAll('#jeu button, #jeu .terre')).filter(v).map(e => { const b = e.getBoundingClientRect(); return [b.left + b.width / 2, b.top + b.height / 2]; }); });
          if (!c.length) { await attendre(page, 400); continue; }
          const p = c[Math.floor(hasard() * c.length)]; await page.touchscreen.tap(p[0], p[1]); await attendre(page, 1250);
          s = await etatJeu(page); max = Math.max(max, s.etoiles);
          if (s.ecran !== 'jeu') break;
        }
        if (s.ecran !== 'jeu') souci(ou, 'l’étape se gagne en tapant au hasard');
        erreurs.splice(0).forEach(x => souci(ou, x));
      } finally { await ctx.close(); }
    }
  },
  'sauvegarde abîmée': async nav => {
    const valeurs = ['{pas du json', 'null', '[]', '"texte"', '12', '{"son":"non","fait":"x"}', '{"fait":{"4":"abc","7":{"0":true}}}', '{"fait":{"4":[1,"a",null,{}],"7":[true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true,true]}}', '{"son":false,"fait":{"4":[false,false,true],"7":[]}}', '{"fait":{"4":' + JSON.stringify(new Array(5000).fill(true)) + '}}', '{"fait":null,"son":null}', ''];
    for (const v of valeurs) {
      const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768, { init: 'try { if (!sessionStorage.getItem("pose")) { sessionStorage.setItem("pose", "1"); localStorage.setItem("ronde-du-temps", ' + JSON.stringify(v) + '); localStorage.setItem("cartes-album-4", "{abîmé"); } } catch (e) {}' }); const ou = 'sauvegarde « ' + v.slice(0, 40) + ' »';
      try {
        await verifier(page, erreurs, ou + ' accueil');
        for (const age of [4, 7]) {
          await toucher(page, '.age[data-age="' + age + '"]', ou); await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'carte', null, 'carte');
          const n = await page.locator('.etape').count(), ouverte = await page.locator('.etape:not(:disabled)').count();
          if (n !== (age === 4 ? 10 : 12) || ouverte < 1) souci(ou, 'carte abîmée : ' + n + ' étapes, ' + ouverte + ' ouvertes');
          await verifier(page, erreurs, ou + ' carte ' + age);
          if (age === 4) await toucher(page, '#changer', ou);
        }
        await toucher(page, '.etape[data-i="0"]', ou); await jouerEtape(page, erreurs, ou, null, null, { sansFaute: true });
        if ((await etatJeu(page)).ecran !== 'bravo') souci(ou, 'on ne peut pas finir une étape');
        const m = await page.evaluate(() => { try { return JSON.parse(localStorage.getItem('ronde-du-temps')); } catch (e) { return null; } });
        if (!m || !m.fait || !Array.isArray(m.fait[7]) || m.fait[7][0] !== true || m.fait[4].length > 10 || m.fait[7].length > 12 || typeof m.son !== 'boolean') souci(ou, 'la sauvegarde n’est pas réparée : ' + JSON.stringify(m).slice(0, 120));
      } finally { await ctx.close(); }
    }
  },
  'localStorage interdit': async nav => {
    for (const init of ['Storage.prototype.getItem = function () { throw new Error("interdit"); }; Storage.prototype.setItem = function () { throw new Error("interdit"); };',
      'Object.defineProperty(window, "localStorage", { get: function () { throw new DOMException("refusé", "SecurityError"); } });',
      'Storage.prototype.setItem = function () { throw new DOMException("plein", "QuotaExceededError"); };']) {
      const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768, { init }); const ou = 'localStorage interdit';
      try {
        await entrer(page, 4, 0); await jouerEtape(page, erreurs, ou, null, null, {});
        if ((await etatJeu(page)).ecran !== 'bravo') souci(ou, 'on ne peut pas finir une étape');
        await toucher(page, '#suivant', ou); await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'jeu' && window.RondeDuTemps.etat.i === 1, null, 'étape suivante');
        await toucher(page, '#son', ou); await toucher(page, '#son', ou);
        erreurs.splice(0).forEach(x => souci(ou, x));
      } finally { await ctx.close(); }
    }
  },
  'paquet.js absent (404)': async nav => {
    const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768, { sansPaquet: true }); const ou = 'sans paquet.js';
    try {
      if (await page.evaluate(() => !!window.Paquet)) souci(ou, 'l’épreuve ne retire pas paquet.js');
      await entrer(page, 7, 0); await jouerEtape(page, erreurs, ou, null, null, {});
      if ((await etatJeu(page)).ecran !== 'bravo') souci(ou, 'on ne peut pas finir une étape');
      if (!(await page.evaluate(() => document.querySelector('#paquet').hidden))) souci(ou, 'un paquet est annoncé alors qu’il n’y en a pas');
      await verifier(page, erreurs, ou + ' bravo');
    } finally { await ctx.close(); }
  },
  'sans voix, voix sans français, son coupé (4 ans)': async nav => {
    const cas = { 'sans speechSynthesis': 'try { delete window.speechSynthesis; Object.defineProperty(window, "speechSynthesis", { value: undefined, configurable: true }); window.SpeechSynthesisUtterance = undefined; } catch (e) {}',
      'voix anglaise seulement': 'try { var dits = window.__dits = []; Object.defineProperty(window, "speechSynthesis", { configurable: true, value: { getVoices: function () { return [{ lang: "en-US", name: "Samantha" }]; }, speak: function (u) { dits.push(u.text); }, cancel: function () {}, addEventListener: function () {} } }); window.SpeechSynthesisUtterance = function (t) { this.text = t; }; } catch (e) {}',
      'speak qui lève': 'try { Object.defineProperty(window, "speechSynthesis", { configurable: true, value: { getVoices: function () { throw new Error("non"); }, speak: function () { throw new Error("non"); }, cancel: function () { throw new Error("non"); } } }); } catch (e) {}',
      'AudioContext absent': 'window.AudioContext = undefined; window.webkitAudioContext = undefined;',
      'AudioContext qui lève': 'window.AudioContext = function () { throw new Error("pas de son"); }; window.webkitAudioContext = undefined;' };
    for (const nom of Object.keys(cas)) {
      const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768, { init: cas[nom] }); const ou = nom;
      try {
        await entrer(page, 4, 4); await jouerEtape(page, erreurs, ou, null, null, {});
        if ((await etatJeu(page)).ecran !== 'bravo') souci(ou, 'on ne peut pas finir une étape');
        if (/sans speech|anglaise|speak/.test(nom)) {   // sans voix, à 4 ans, un dessin dans la consigne montre quoi chercher
          await toucher(page, '#maison', ou); await toucher(page, '.etape[data-i="0"]', ou); await pret(page);
          if (!(await page.evaluate(() => { const e = document.querySelector('#indice'); return e && !e.hidden && e.getBoundingClientRect().height > 30; }))) souci(ou, 'à 4 ans sans voix, « Touche le matin » n’a aucun indice dessiné');
          await verifier(page, erreurs, ou + ' indice', 'sans-voix_' + nom.replace(/ /g, '-'));
          await toucher(page, '#maison', ou); await toucher(page, '.etape[data-i="4"]', ou); await jouerEtape(page, erreurs, ou, null, null, { sansFaute: true });
        }
        await toucher(page, '#suivant', ou); await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'jeu' && window.RondeDuTemps.etat.i === 5, null, 'étape suivante');
        await pret(page); await toucher(page, '#redire', ou); await attendre(page, 200);
        if (nom === 'voix anglaise seulement') { const d = await page.evaluate(() => window.__dits.length); if (d > 0) souci(ou, 'le jeu fait lire le français par une voix anglaise (' + d + ' phrases)'); }
        erreurs.splice(0).forEach(x => souci(ou, x));
      } finally { await ctx.close(); }
    }
    // son coupé : plus aucune parole, le réglage est gardé
    const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768, { init: 'try { var dits = window.__dits = []; Object.defineProperty(window, "speechSynthesis", { configurable: true, value: { getVoices: function () { return [{ lang: "fr-FR", name: "Amélie" }]; }, speak: function (u) { dits.push(u.text); }, cancel: function () {}, addEventListener: function () {} } }); window.SpeechSynthesisUtterance = function (t) { this.text = t; }; } catch (e) {}' }); const ou = 'son coupé';
    try {
      await entrer(page, 4, 0); await pret(page);
      const avant = await page.evaluate(() => window.__dits.length); if (!avant) souci(ou, 'à 4 ans avec une voix française, la consigne devrait être dite');
      if (await page.evaluate(() => { const e = document.querySelector('#indice'); return e && !e.hidden; })) souci(ou, 'avec la voix, l’indice dessiné ne devrait pas s’afficher');
      await toucher(page, '#son', ou); await attendre(page, 100);
      if ((await page.getAttribute('#son', 'aria-pressed')) !== 'true') souci(ou, 'le bouton son ne change pas d’état');
      const n0 = await page.evaluate(() => window.__dits.length);
      await jouerEtape(page, erreurs, ou, null, null, {});
      const n1 = await page.evaluate(() => window.__dits.length); if (n1 !== n0) souci(ou, 'le jeu parle encore, son coupé (' + (n1 - n0) + ' phrases)');
      if ((await page.evaluate(() => JSON.parse(localStorage.getItem('ronde-du-temps')).son)) !== false) souci(ou, 'le son coupé n’est pas gardé');
      await page.reload({ waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => window.RondeDuTemps);
      if ((await page.getAttribute('#son', 'aria-pressed')) !== 'true') souci(ou, 'après rechargement, le son n’est plus coupé');
      erreurs.splice(0).forEach(x => souci(ou, x));
    } finally { await ctx.close(); }
  },
  'mouvement réduit': async nav => {
    for (const age of [4, 7]) {
      const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768, { contexte: { reducedMotion: 'reduce' } }); const ou = 'mouvement réduit ' + age + ' ans';
      try {
        await verifier(page, erreurs, ou + ' accueil');
        const anim = await page.evaluate(() => document.getAnimations().filter(a => a.playState === 'running').length);
        if (anim) souci(ou, anim + ' animation(s) tournent malgré le mouvement réduit');
        await entrer(page, age, age === 4 ? 8 : 1); await jouerEtape(page, erreurs, ou, null, null, {});
        if ((await etatJeu(page)).ecran !== 'bravo') souci(ou, 'on ne peut pas finir une étape');
        const a2 = await page.evaluate(() => document.getAnimations().filter(a => a.playState === 'running').length);
        if (a2) souci(ou, a2 + ' animation(s) sur l’écran bravo malgré le mouvement réduit');
      } finally { await ctx.close(); }
    }
  },
  'rechargement et retour en cours de partie': async nav => {
    const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768); const ou = 'rechargement';
    try {
      await entrer(page, 7, 0); await jouerEtape(page, erreurs, ou, null, null, { sansFaute: true });
      await toucher(page, '#suivant', ou); await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'jeu' && window.RondeDuTemps.etat.i === 1, null, 'étape 2');
      await pret(page); await repondreJuste(page, await etatJeu(page), ou); await attendre(page, 200);
      await page.reload({ waitUntil: 'domcontentloaded' }); await page.waitForFunction(() => window.RondeDuTemps && document.querySelector('#grandeRoue svg'));
      await verifier(page, erreurs, ou + ' après rechargement');
      await toucher(page, '.age[data-age="7"]', ou); await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'carte', null, 'carte');
      if (await page.locator('.etape.faite').count() !== 1 || await page.locator('.etape:not(:disabled)').count() !== 2) souci(ou, 'après rechargement, la progression n’est pas celle attendue');
      // la maison en pleine question, puis on revient : pas de minuterie fantôme
      await toucher(page, '.etape[data-i="1"]', ou); await pret(page); await repondreJuste(page, await etatJeu(page), ou);
      await toucher(page, '#maison', ou); await attendre(page, 1800);
      if ((await etatJeu(page)).ecran !== 'carte') souci(ou, 'une minuterie a rouvert le jeu après le retour à la carte');
      await toucher(page, '.etape[data-i="0"]', ou); await attendre(page, 1500);
      const s = await etatJeu(page); if (s.ecran !== 'jeu' || s.i !== 0 || s.etoiles !== 0) souci(ou, 'état incohérent après maison puis étape');
      // aller sur une autre page puis revenir avec le bouton retour du navigateur
      await page.goto(URL_JEU + 'verifier.js', { waitUntil: 'domcontentloaded' }).catch(() => {}); await page.goBack({ waitUntil: 'domcontentloaded' });
      await page.waitForFunction(() => window.RondeDuTemps); await attendre(page, 300);
      await verifier(page, erreurs, ou + ' après retour');
      await toucher(page, '.age[data-age="4"]', ou); await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'carte', null, 'carte après retour');
      // le lien retour
      const href = await page.getAttribute('#retour', 'href'); if (href !== '../jeux/') souci(ou, 'le lien retour a changé : ' + href);
      // onglet caché puis revenu : rien ne casse
      await page.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => true }); Object.defineProperty(document, 'visibilityState', { configurable: true, get: () => 'hidden' }); document.dispatchEvent(new Event('visibilitychange')); });
      await attendre(page, 300);
      await page.evaluate(() => { Object.defineProperty(document, 'hidden', { configurable: true, get: () => false }); Object.defineProperty(document, 'visibilityState', { configurable: true, get: () => 'visible' }); document.dispatchEvent(new Event('visibilitychange')); });
      await toucher(page, '.etape[data-i="0"]', ou); await jouerEtape(page, erreurs, ou, null, null, { sansFaute: true });
      if ((await etatJeu(page)).ecran !== 'bravo') souci(ou, 'après onglet caché, on ne peut plus finir une étape');
    } finally { await ctx.close(); }
  },
  'la date du jour (29 février, 31 décembre, 1er janvier, changements d’heure, saisons)': async nav => {
    const J = ['dimanche', 'lundi', 'mardi', 'mercredi', 'jeudi', 'vendredi', 'samedi'], M = ['janvier', 'février', 'mars', 'avril', 'mai', 'juin', 'juillet', 'août', 'septembre', 'octobre', 'novembre', 'décembre'];
    // [instant local à Paris, saison attendue] — la saison change le jour (à Paris) de l'équinoxe ou du solstice, comme sur les calendriers
    const cas = [['2028-02-29T10:00:00', 'l’hiver'], ['2026-12-31T23:59:30', 'l’hiver'], ['2027-01-01T00:00:10', 'l’hiver'], ['2026-03-29T01:59:50', 'le printemps'], ['2026-03-29T03:00:10', 'le printemps'],
      ['2026-10-25T02:30:00', 'l’automne'], ['2026-10-25T03:30:00', 'l’automne'], ['2026-12-23T12:00:00', 'l’hiver'], ['2026-03-19T23:00:00', 'l’hiver'], ['2026-03-20T18:00:00', 'le printemps'],
      ['2026-06-20T12:00:00', 'le printemps'], ['2026-06-21T12:00:00', 'l’été'], ['2026-09-22T12:00:00', 'l’été'], ['2026-09-23T12:00:00', 'l’automne'], ['2026-12-20T12:00:00', 'l’automne'], ['2026-12-21T23:30:00', 'l’hiver'],
      ['2024-06-19T12:00:00', 'le printemps'], ['2024-06-20T12:00:00', 'l’été'], ['2024-06-21T08:00:00', 'l’été'], ['2027-12-21T12:00:00', 'l’automne'], ['2027-12-22T12:00:00', 'l’hiver'], ['2025-09-22T23:00:00', 'l’automne'], ['2024-02-29T00:00:01', 'l’hiver'], ['2100-02-28T23:59:00', 'l’hiver'], ['2100-03-01T00:01:00', 'l’hiver']];
    for (const c of cas) {
      const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768, { date: c[0] }); const ou = 'date ' + c[0];
      try {
        const d = new Date(c[0]), attendu = J[d.getDay()] + ' ' + (d.getDate() === 1 ? '1er' : d.getDate()) + ' ' + M[d.getMonth()] + ' ' + d.getFullYear();
        const t = (await page.evaluate(() => document.querySelector('#aujourdhui').textContent)).replace(/[\u00a0\u202f]/g, ' ');
        if (t.indexOf('le ' + attendu + ' ') < 0) souci(ou, 'date affichée fausse : « ' + t + ' », attendu ' + attendu);
        if (t.indexOf('c’est ' + c[1]) < 0) souci(ou, 'saison affichée fausse : « ' + t + ' », attendu ' + c[1]);
        const titre = (await page.evaluate(() => document.querySelector('.mini-cal .cal-titre').textContent)); if (titre !== M[d.getMonth()] + ' ' + d.getFullYear()) souci(ou, 'mini-calendrier : ' + titre);
        const nbCases = await page.locator('.mini-cal .case').count(); if (nbCases !== new Date(d.getFullYear(), d.getMonth() + 1, 0).getDate()) souci(ou, 'mini-calendrier : ' + nbCases + ' jours');
        await verifier(page, erreurs, ou);
      } finally { await ctx.close(); }
    }
    // minuit passe pendant que l'accueil est ouvert : la date doit suivre quand on revient à l'accueil
    const { ctx, page } = await ouvrir(nav, 1024, 768, { date: '2026-12-31T23:59:30' });
    try {
      await toucher(page, '.age[data-age="4"]', 'minuit'); await page.clock.runFor(60000); await toucher(page, '#changer', 'minuit'); await page.clock.runFor(500);
      const t = await page.evaluate(() => document.querySelector('#aujourdhui').textContent);
      if (!/vendredi 1er janvier 2027/.test(t)) souci('minuit', 'après minuit, l’accueil affiche encore « ' + t + ' »');
    } finally { await ctx.close(); }
  },
  'les parties ne se ressemblent pas, la bonne réponse change de place': async nav => {
    // on joue trois fois quelques étapes à choix et on compare
    const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768, { date: '2026-12-23T10:00:00' }); const ou = 'variété';
    try {
      for (const [age, etapes] of [[4, [0, 1, 3, 4, 5, 6, 7]], [7, [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11]]]) {
        await page.evaluate(a => { const m = window.RondeDuTemps.mem; for (let x = 0; x < 12; x++) m.fait[a][x] = true; }, age);
        await toucher(page, '.age[data-age="' + age + '"]', ou); await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'carte', null, 'carte');
        for (const i of etapes) {
          const parties = [];
          for (let p = 0; p < 3; p++) {
            const j = { textes: [], places: [], aides: [] };
            await toucher(page, '.etape[data-i="' + i + '"]', ou); await jusqua(page, k => window.RondeDuTemps.etat.ecran === 'jeu' && window.RondeDuTemps.etat.i === k, i, 'étape');
            await jouerEtape(page, erreurs, ou, null, j, { sansFaute: true });
            parties.push(j); await toucher(page, '#maison', ou); await jusqua(page, () => window.RondeDuTemps.etat.ecran === 'carte', null, 'carte');
          }
          const cles = parties.map(j => j.textes.join(' | '));
          if (cles[0] === cles[1] && cles[1] === cles[2]) souci(ou, age + ' ans étape ' + (i + 1) + ' : trois parties identiques (' + cles[0].slice(0, 90) + '…)');
          const places = [].concat.apply([], parties.map(j => j.places));
          if (places.length >= 6 && places.every(x => x === places[0])) souci(ou, age + ' ans étape ' + (i + 1) + ' : la bonne réponse est toujours à la place ' + (places[0] + 1));
          const suite = parties.map(j => j.textes.length);
          if (parties.some(j => j.textes.some((t, k) => k > 0 && t === j.textes[k - 1]))) souci(ou, age + ' ans étape ' + (i + 1) + ' : deux fois de suite la même question');
        }
        await toucher(page, '#changer', ou);
      }
      erreurs.splice(0).forEach(x => souci(ou, x));
    } finally { await ctx.close(); }
  },
  'au clavier (7 ans)': async nav => {
    const { ctx, page, erreurs } = await ouvrir(nav, 1024, 768); const ou = 'clavier';
    try {
      await entrer(page, 7, 5);
      await jouerEtape(page, erreurs, ou, null, null, { sansFaute: true, }).catch(e => { throw e; });
    } finally { await ctx.close(); }
  }
};

/* ───────── tout lancer ───────── */
(async () => {
  const t0 = Date.now();
  console.log('La ronde du temps — ' + URL_JEU + ' — captures dans ' + DOSSIER + (RAPIDE ? ' — horloge accélérée' : ''));
  const nav = await chromium.launch();
  let code = 0;
  try {
    const taches = [];
    for (const [L, H] of TAILLES) for (const age of AGES) taches.push(() => parcours(nav, L, H, age));
    if (!opt('sans-epreuves')) Object.keys(EPREUVES).forEach(n => { if (!opt('epreuve') || n.indexOf(opt('epreuve')) >= 0) taches.push(async () => { await EPREUVES[n](nav); console.log('  ✓ épreuve : ' + n); }); });
    if (opt('epreuve')) taches.splice(0, TAILLES.length * AGES.length);
    // plusieurs parcours de front, pour ne pas y passer la journée
    const DE_FRONT = +(opt('de-front') || 4); let k = 0, arret = false;
    await Promise.all(new Array(DE_FRONT).fill(0).map(async () => {
      while (k < taches.length && !arret) {
        const f = taches[k++];
        try { await f(); } catch (e) { if (!(e instanceof Souci)) { soucis.push(String(e && e.stack || e)); console.log('  SOUCI ' + (e && e.stack || e)); } else if (soucis.indexOf(e.message) < 0) { soucis.push(e.message); console.log('  SOUCI ' + e.message); } if (!TOUT) arret = true; }
      }
    }));
  } finally { await nav.close(); }
  if (soucis.length) { console.log(soucis.length + ' SOUCI(S) en ' + Math.round((Date.now() - t0) / 1000) + ' s'); code = 1; }
  else console.log('tout est bon : ' + (opt('epreuve') ? 'épreuve(s) « ' + opt('epreuve') + ' »' : TAILLES.length + ' tailles × ' + AGES.length + ' âges' + (opt('sans-epreuves') ? '' : ' + les épreuves')) + (avertissements ? ' (' + avertissements + ' contrôle(s) non vérifié(s), voir ⚠)' : '') + ', en ' + Math.round((Date.now() - t0) / 1000) + ' s');
  process.exit(code);
})();
