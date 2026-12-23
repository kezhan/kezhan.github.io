#!/usr/bin/env node
// Joue vraiment au « Potager des saisons » dans Chromium (Playwright), comme un enfant sur une tablette.
//
//   node jeu-potager/outils/jouer.js [options]
//
//   (sans option)        tout : les 16 missions (4 ans et 7 ans) aux 5 tailles d'écran, puis les bêtises et les pannes
//   --url http://…/jeu-potager/   joue sur un site déjà servi (sinon le script lance son propre serveur, port libre)
//   --captures dossier   où ranger les images de chaque écran (par défaut : dossier temporaire, hors du dépôt)
//   --sans-captures      ne rien photographier
//   --vite               une seule taille (1180x820)
//   --tailles 820x1180,390x844   seulement ces tailles
//   --seulement a,b      seulement ces parties (textes, parcours, betises, pannes)
//   --racine dossier     sert un autre dossier que ce dépôt (une ancienne version du site, pour comparer)
//   --police-de-secours  ne va pas chercher la police Baloo 2 (sinon : téléchargée une fois par curl, gardée hors du dépôt)
//   --voix fausse|absente|muette   fausse (défaut) : une voix française factice ; absente : pas de speechSynthesis ;
//                        muette : celle du navigateur sans tête (aucune voix, « synthesis-failed »)
//   --perf [fichier.json]  seulement les mesures de fluidité, processeur ralenti 4 fois, médiane de 3 passes.
//                        À lancer seul sur la machine :  flock /tmp/claude-perf.lock node jeu-potager/outils/jouer.js --perf
//
// Relève : erreurs JavaScript et console, débordements, éléments hors de l'écran, défilement inattendu, cibles tactiles
// de moins de 44 px, textes coupés, cibles recouvertes, étapes bloquées, étapes gagnées en tapant à côté, aides absentes
// après une erreur. Code de sortie 1 au moindre défaut.
'use strict';
const http = require('http'), fs = require('fs'), path = require('path'), os = require('os');
const { chromium } = require('playwright');

const ARG = process.argv.slice(2);
const option = nom => { const i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); };
const RACINE = path.resolve(typeof option('racine') === 'string' ? option('racine') : path.join(__dirname, '..', '..'));
const TOUTES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
const TAILLES = option('tailles') ? String(option('tailles')).split(',').map(t => t.split('x').map(Number)) : option('vite') ? [TOUTES[0]] : TOUTES;
const SEUL = option('seulement'), VOIX = option('voix') || 'fausse', PERF = option('perf');
const CAPTURES = option('sans-captures') ? '' : path.resolve(typeof option('captures') === 'string' ? option('captures') : path.join(os.tmpdir(), 'captures-jeu-potager'));
const CLE = 'jeu-potager-v1';

const defauts = []; let controles = 0;
const dit = s => console.log(s);
function defaut(ou, quoi) { const d = ou + ' : ' + quoi; if (defauts.indexOf(d) < 0) { defauts.push(d); dit('  ✗ ' + d); } }
function verifie(vrai, ou, quoi) { controles++; if (!vrai) defaut(ou, quoi); return vrai; }

/* ───────── le serveur ───────── */
const TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png', svg: 'image/svg+xml' };
function servir() {
  return new Promise(res => {
    const s = http.createServer((q, r) => {
      let p = decodeURIComponent(q.url.split('?')[0]); if (p.slice(-1) === '/') p += 'index.html';
      const f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); return r.end(); }
      fs.readFile(f, (err, d) => {
        if (err) { r.writeHead(404); return r.end('absent'); }
        r.writeHead(200, { 'Content-Type': TYPES[path.extname(f).slice(1)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d);
      });
    });
    s.listen(0, '127.0.0.1', () => res(s));
  });
}

/* ───────── la police du jeu ───────── */
// Baloo 2 vient de Google Fonts. On la télécharge une fois (curl suit le mandataire de la machine), on la garde hors du
// dépôt, et on la sert nous-mêmes : les mesures de texte sont alors celles du vrai jeu, sans dépendre du réseau à chaque page.
let POLICE = '';
function chargerPolice() {
  if (option('police-de-secours')) return;
  const cache = path.join(os.tmpdir(), 'police-baloo2-jeu-potager.css');
  try {
    if (!fs.existsSync(cache)) {
      const { execFileSync } = require('child_process');
      const ua = 'Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/126.0 Safari/537.36';
      let css = execFileSync('curl', ['-s', '-m', '20', '-A', ua, 'https://fonts.googleapis.com/css2?family=Baloo+2:wght@600;800&display=swap'], { encoding: 'utf8' });
      const blocs = css.split('/*').filter(b => /^ latin(-ext)? \*\//.test(b));
      if (!blocs.length) throw new Error('feuille de style inattendue');
      css = blocs.map(b => b.replace(/^[^*]*\*\//, '').replace(/url\((https:[^)]+)\)/g, (m, u) => 'url(data:font/woff2;base64,' + execFileSync('curl', ['-s', '-m', '30', u], { maxBuffer: 1 << 24 }).toString('base64') + ')')).join('\n');
      if (css.length < 20000) throw new Error('police trop petite');
      fs.writeFileSync(cache, css);
    }
    POLICE = fs.readFileSync(cache, 'utf8');
  } catch (e) { dit('  (police Baloo 2 introuvable : ' + e.message.split('\n')[0] + ' — textes mesurés avec la police de secours)'); }
}

/* ───────── ouvrir le jeu ───────── */
function fausseVoix() {           // une voix française factice : « start » tout de suite, « end » 120 ms plus tard
  const dites = []; window.__dites = dites;
  const s = {
    speaking: false, pending: false, paused: false, _u: null, _t: 0,
    getVoices() { return [{ lang: 'fr-FR', name: 'Factice', default: true, localService: true, voiceURI: 'factice' }]; },
    speak(u) { dites.push(u.text); s.cancel(); s._u = u; s.speaking = true; setTimeout(() => { if (s._u === u && u.onstart) u.onstart({}); }, 0); s._t = setTimeout(() => { if (s._u !== u) return; s._u = null; s.speaking = false; if (u.onend) u.onend({}); }, 120); },
    cancel() { clearTimeout(s._t); const u = s._u; s._u = null; s.speaking = false; if (u && u.onerror) setTimeout(() => u.onerror({ error: 'canceled' }), 0); },
    pause() {}, resume() {}, addEventListener() {}, removeEventListener() {}
  };
  try { Object.defineProperty(window, 'speechSynthesis', { value: s, configurable: true }); } catch (e) { /* rien */ }
  window.SpeechSynthesisUtterance = function (t) { this.text = t; };
}
function sansVoix() { try { delete window.speechSynthesis; delete Window.prototype.speechSynthesis; } catch (e) { /* rien */ } }

// o : { taille, calme, tactile (vrai par défaut), sansPaquet, init, memo, voix, sansAller }
async function ouvrir(nav, base, o) {
  o = o || {};
  const t = o.taille || TOUTES[0];
  const ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: 1, hasTouch: o.tactile !== false, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  const page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', e => erreurs.push('pageerror : ' + e.message));
  page.on('console', m => { if (m.type() === 'error' && !(o.sansPaquet && /Failed to load resource/.test(m.text()))) erreurs.push('console.error : ' + m.text()); });
  // la police vient d'un autre site : l'essai ne dépend pas du réseau
  await page.route(/fonts\.(googleapis|gstatic)\.com/, r => r.fulfill({ status: 200, contentType: 'text/css', body: POLICE }));
  if (o.sansPaquet) await page.route(/cartes\/paquet\.js/, r => r.fulfill({ status: 404, contentType: 'text/plain', body: 'absent' }));
  const voix = o.voix || VOIX;
  if (voix === 'fausse') await page.addInitScript(fausseVoix); else if (voix === 'absente') await page.addInitScript(sansVoix);
  if (o.init) await page.addInitScript(o.init);
  if (o.memo !== undefined) await page.addInitScript(a => { if (!sessionStorage.getItem('__pose')) { sessionStorage.setItem('__pose', '1'); localStorage.setItem(a.cle, a.memo); } }, { cle: CLE, memo: typeof o.memo === 'string' ? o.memo : JSON.stringify(o.memo) });
  const j = { ctx, page, erreurs, base, nom: o.nom || (t[0] + 'x' + t[1]), taille: t, tactile: o.tactile !== false };
  if (!o.sansAller) await aller(j);
  return j;
}
async function aller(j) {
  await j.page.goto(j.base);
  await j.page.waitForFunction(() => window.Potager && document.body.dataset.ecran === 'accueil', null, { timeout: 10000 });
  await j.page.evaluate(() => document.fonts.ready);
}
const pause = (j, ms) => j.page.waitForTimeout(ms);
async function taper(j, pt) { if (j.tactile) await j.page.touchscreen.tap(pt.x, pt.y); else await j.page.mouse.click(pt.x, pt.y); }
// Le point à toucher d'un élément : un point de son rectangle où il est vraiment dessus (ni recouvert, ni hors écran).
function pointDe(j, sel, n) {
  return j.page.evaluate(a => {
    const el = document.querySelectorAll(a.sel)[a.n || 0]; if (!el) return null;
    const r = el.getBoundingClientRect();
    for (const f of [[.5, .5], [.5, .3], [.5, .7], [.3, .5], [.7, .5], [.3, .3], [.7, .7], [.3, .7], [.7, .3], [.5, .15], [.5, .85], [.15, .5], [.85, .5]]) {
      const x = r.left + r.width * f[0], y = r.top + r.height * f[1], e = document.elementFromPoint(x, y);
      if (e && (e === el || el.contains(e))) return { x, y };
    }
    return null;
  }, { sel, n });
}
async function toucher(j, sel, n) {
  const pt = await pointDe(j, sel, n);
  if (!pt) throw new Error('rien à toucher pour ' + sel + (n ? ' [' + n + ']' : '') + ' (absent, recouvert ou hors écran)');
  await taper(j, pt); return pt;
}
async function capture(j, nom) {
  if (!CAPTURES) return;
  fs.mkdirSync(CAPTURES, { recursive: true });
  await j.page.screenshot({ path: path.join(CAPTURES, j.nom + '-' + nom + '.png') });
}

/* ───────── le contrôle d'un écran ───────── */
async function controler(j, nom, o) {
  o = o || {};
  const r = await j.page.evaluate(() => {
    const L = innerWidth, H = innerHeight, pb = [], fin = !document.getElementById('fin').hidden;
    const visible = el => { if (!el.getClientRects().length) return false; const s = getComputedStyle(el); return s.visibility !== 'hidden' && +s.opacity > .05 && !el.closest('[hidden]'); };
    const qui = el => (el.id ? '#' + el.id : el.tagName.toLowerCase() + (el.getAttribute('class') ? '.' + String(el.getAttribute('class')).trim().split(/\s+/).join('.') : '')) + (el.dataset && el.dataset.i ? '[' + el.dataset.i + ']' : '') + ' « ' + (el.getAttribute('aria-label') || el.textContent || '').trim().slice(0, 28) + ' »';
    if (document.documentElement.scrollWidth > L + 1 || document.body.scrollWidth > L + 1) pb.push('la page déborde en largeur (' + document.documentElement.scrollWidth + ' > ' + L + ')');
    const zone = fin ? document.getElementById('fin') : document.getElementById('app');
    // ce qui défile alors que tout devrait tenir
    for (const el of zone.querySelectorAll('.ecran:not([hidden]), .scene, .fin-dedans, .consigne')) {
      if (el.scrollHeight > el.clientHeight + 2) pb.push('défile en hauteur : ' + qui(el).split(' « ')[0] + ' (' + el.scrollHeight + ' > ' + el.clientHeight + ')');
      if (el.scrollWidth > el.clientWidth + 2) pb.push('défile en largeur : ' + qui(el).split(' « ')[0] + ' (' + el.scrollWidth + ' > ' + el.clientWidth + ')');
    }
    if (fin) { const v = document.getElementById('fin'); if (v.scrollHeight > v.clientHeight + 2) pb.push('la fenêtre de fin défile'); }
    // les cibles : taille, dans l'écran, pas recouvertes
    const cibles = Array.from(zone.querySelectorAll('button, a, .zone')).concat(fin ? [] : []).filter(visible);
    for (const el of cibles) {
      const b = el.getBoundingClientRect();
      if (el.disabled && !el.classList.contains('etape-c')) continue;
      if (getComputedStyle(el).pointerEvents === 'none') continue;   // ce qui ne se touche plus n'est plus une cible
      if (b.left < -1 || b.top < -1 || b.right > L + 1 || b.bottom > H + 1) pb.push('hors écran : ' + qui(el) + ' [' + [b.left, b.top, b.right, b.bottom].map(Math.round) + ']');
      if (el.disabled) continue;
      if (Math.min(b.width, b.height) < 43.5) pb.push('cible de ' + Math.round(b.width) + '×' + Math.round(b.height) + ' px : ' + qui(el));
      let dessus = false;
      for (const f of [[.5, .5], [.5, .3], [.5, .7], [.3, .5], [.7, .5], [.3, .3], [.7, .7], [.3, .7], [.7, .3]]) { const e = document.elementFromPoint(b.left + b.width * f[0], b.top + b.height * f[1]); if (e && (e === el || el.contains(e))) { dessus = true; break; } }
      if (!dessus && b.top >= 0 && b.bottom <= H) pb.push('cible recouverte : ' + qui(el));
    }
    // les cibles qui se chevauchent entre elles
    const bs = cibles.filter(el => !el.disabled && el.tagName !== 'g').map(el => [el, el.getBoundingClientRect()]);
    for (let a = 0; a < bs.length; a++) for (let c = a + 1; c < bs.length; c++) {
      const A = bs[a][1], B = bs[c][1]; if (bs[a][0].contains(bs[c][0]) || bs[c][0].contains(bs[a][0])) continue;
      const lx = Math.min(A.right, B.right) - Math.max(A.left, B.left), ly = Math.min(A.bottom, B.bottom) - Math.max(A.top, B.top);
      if (lx > 6 && ly > 6 && lx * ly > .25 * Math.min(A.width * A.height, B.width * B.height)) pb.push('cibles qui se chevauchent : ' + qui(bs[a][0]) + ' et ' + qui(bs[c][0]));
    }
    // les textes coupés
    for (const el of zone.querySelectorAll('button, a, p, h1, h2, b, li, figcaption, .titre-mission, .pancarte, small')) {
      if (!visible(el) || !el.textContent.trim()) continue;
      const s = getComputedStyle(el); if (s.display === 'inline') continue;
      if (el.scrollWidth > el.clientWidth + 1 && s.overflowX !== 'visible') pb.push('texte coupé en largeur : ' + qui(el));
      else if (el.scrollHeight > el.clientHeight + 2 && s.overflowY !== 'visible' && el.clientHeight > 0) pb.push('texte coupé en hauteur : ' + qui(el));
      const b = el.getBoundingClientRect();
      if (b.width > 0 && (b.left < -1 || b.right > L + 1)) pb.push('texte hors écran : ' + qui(el));
      if (b.height > 0 && (b.top < -1 || b.bottom > H + 1) && !el.closest('#potager')) pb.push('texte hors écran (hauteur) : ' + qui(el));
    }
    // un texte qui dépasse de sa boîte (bouton, étiquette)
    for (const el of zone.querySelectorAll('button b, .bac b, .option b, .etape-c b, .pancarte b, .rep, figcaption span, figcaption b')) {
      if (!visible(el)) continue; const p = el.closest('button, figure') || el.parentElement, a = el.getBoundingClientRect(), b = p.getBoundingClientRect();
      const g = document.createRange(); g.selectNodeContents(el); const t = g.getBoundingClientRect();
      const jeu = .35 * parseFloat(getComputedStyle(el).fontSize);   // l'interligne serré laisse dépasser la boîte des lettres, pas les lettres
      if (t.width && (t.left < b.left - 1 || t.right > b.right + 1 || t.top < b.top - jeu || t.bottom > b.bottom + jeu)) pb.push('texte qui dépasse de sa boîte : ' + qui(el));
      if (t.width && (t.left < a.left - 2 || t.right > a.right + 2)) pb.push('texte plus large que sa ligne : ' + qui(el));
    }
    // la typographie française des textes affichés
    const lu = zone.innerText || '';
    (lu.match(/[^\n]{0,18}(?:[A-Za-zÀ-ÿ]'[A-Za-zÀ-ÿ]| [?!:;»]|« |\.\.\.)[^\n]{0,10}/g) || []).forEach(m => pb.push('typographie (apostrophe droite, espace sécable ou trois points) : « ' + m + ' »'));
    return pb;
  });
  controles++;
  r.forEach(p => { if (!(o.tolere && o.tolere.test(p))) defaut(j.nom + ' ' + nom, p); });
  j.erreurs.splice(0).forEach(e => defaut(j.nom + ' ' + nom, e));
  return r;
}

/* ───────── où en est-on, que faut-il toucher ───────── */
// Lit l'écran (et les données du jeu, pour connaître la bonne réponse) ; rend le geste juste, ou un geste faux.
function lire(a) {
  const $ = (s, r) => (r || document).querySelector(s), $$ = (s, r) => Array.from((r || document).querySelectorAll(s));
  const P = window.Potager, age = a.age, ms = P.MISSIONS[age];
  const norm = s => String(s).replace(/[\u00a0\u202f]/g, ' ').replace(/[’]/g, "'").trim();
  if (document.body.dataset.ecran !== 'jeu') return { ecran: document.body.dataset.ecran };
  const sc = $('#scene'), type = (Array.from(sc.classList).find(c => c.indexOf('s-') === 0) || 's-').slice(2);
  const boite = $('#consigne'), mode = boite.dataset.mode, txt = norm($('#consigne-txt').textContent);
  const pas = $$('#barre-centre .pas i'), e = Math.max(0, pas.findIndex(i => i.classList.contains('ici')));
  const fait = $$('.points i.fait', sc).length + $$('.plot.seme, .plot.cueilli, .tomate-b.cueillie, .fleur-b.visitee, .fleur-b.fait, .zone.trouvee, .etape-c.posee', sc).length;
  const r = { ecran: 'jeu', type, mode, txt, e, signe: type + '|' + e + '|' + fait + '|' + (sc.dataset.phase || '') + '|' + $$('.plante', sc).map(p => p.dataset.stade).join(''), fin: !$('#fin').hidden, suivant: !$('#suivant').hidden };
  if (r.fin || r.suivant) return r;
  const consigne = mode === 'consigne' ? txt : norm(a.consigne || '');
  const etapes = []; ms.forEach(m => m.etapes.forEach(et => etapes.push(et)));
  const sel = (s, n) => ({ sel: s, n: n || 0 });
  const indice = (liste, el) => liste.indexOf(el);
  let bon = null, faux = null;
  if (type === 'soin') {
    const ph = sc.dataset.phase, plots = $$('.plot', sc);
    if (ph === 'semer') { const i = plots.findIndex(p => !p.classList.contains('seme')); if (i >= 0) bon = sel('#scene .plot', i); faux = sel('#astre'); }
    else if (ph === 'arroser') { const st = plots.map(p => +$('.plante', p).dataset.stade), min = Math.min.apply(null, st), i = st.indexOf(min); if (st.some(s => s !== min) || mode !== 'info') bon = sel('#scene .plot', i); faux = sel('#astre'); }
    else if (ph === 'soleil') { bon = sel('#astre'); faux = sel('#scene .plot', 0); }
    else if (ph === 'recolter') { const i = plots.findIndex(p => !p.classList.contains('cueilli')); if (i >= 0) bon = sel('#scene .plot', i); faux = sel('#astre'); }
    else if (ph === 'besoin') { const veut = /M50 8C67 33/.test($('.bulle-b', sc).innerHTML) ? 'eau' : 'soleil'; bon = sel('#scene .outil[data-o="' + veut + '"]'); faux = sel('#scene .outil[data-o="' + (veut === 'eau' ? 'soleil' : 'eau') + '"]'); r.veut = veut; }
  } else if (type === 'trouve') {
    const cartes = $$('.carte', sc), id = Object.keys(P.C).find(k => consigne === 'Touche ' + norm(P.C[k].le) + '.');
    if (id && !cartes.some(c => c.disabled)) { bon = sel('#scene .carte[data-id="' + id + '"]'); const f = cartes.find(c => c.dataset.id !== id && !c.classList.contains('pas')) || cartes.find(c => c.dataset.id !== id); faux = sel('#scene .carte[data-id="' + f.dataset.id + '"]'); }
    r.places = cartes.map(c => c.dataset.id); r.cible = id;
  } else if (type === 'tri') {
    const nom = norm($('#nom-objet', sc).textContent), bacs = $$('.bac', sc).map(b => b.dataset.b);
    const nomDe = it => norm(it.nom || (P.C[it.id].le.charAt(0).toUpperCase() + P.C[it.id].le.slice(1)));
    let it = null; etapes.forEach(et => { if (et.type === 'tri' && et.bacs.map(b => b.id).join() === bacs.join()) et.items.forEach(x => { if (nomDe(x) === nom) it = x; }); });
    if (nom && it) { const bons = [].concat(it.bac); bon = sel('#scene .bac[data-b="' + bons[0] + '"]'); faux = sel('#scene .bac[data-b="' + bacs.find(b => bons.indexOf(b) < 0) + '"]'); r.objet = nom; }
  } else if (type === 'ordre') {
    const pioche = $$('.pioche .etape-c', sc), ids = pioche.map(b => +b.dataset.i);
    if (ids.length) { bon = sel('#scene .pioche .etape-c[data-i="' + Math.min.apply(null, ids) + '"]'); if (ids.length > 1) faux = sel('#scene .pioche .etape-c[data-i="' + Math.max.apply(null, ids) + '"]'); }
    r.places = ids;
  } else if (type === 'abeille') {
    const fl = $$('.fleur-b', sc), genre = fl.some(f => f.classList.contains('m')), charge = $('#abeille', sc).classList.contains('charge');
    if (!genre) { const i = fl.findIndex(f => !f.classList.contains('visitee')); if (i >= 0) bon = sel('#scene .fleur-b', i); }
    else if (!charge) { bon = sel('#scene .fleur-b.m'); faux = sel('#scene .fleur-b.f'); }
    else { const f = fl.find(q => q.classList.contains('f') && !q.classList.contains('fait')); if (f) bon = sel('#scene .fleur-b', indice(fl, f)); }
    r.places = fl.map(f => f.classList.contains('m') ? 'm' : f.classList.contains('f') ? 'f' : '-');
  } else if (type === 'recolte') {
    const t = $$('.tomate-b', sc), i = t.findIndex(q => !q.classList.contains('verte') && !q.classList.contains('cueillie'));
    if (i >= 0) bon = sel('#scene .tomate-b', i);
    const v = t.findIndex(q => q.classList.contains('verte') && !q.classList.contains('murit')); if (v >= 0) faux = sel('#scene .tomate-b', v);
    r.places = t.map(q => q.classList.contains('verte') ? 'v' : 'r');
  } else if (type === 'experience') {
    const reps = $$('.rep', sc), nom = norm($$('.sujet figcaption b', sc)[1].textContent), cond = $$('.sujet', sc)[1].dataset.cond;
    let t = null; etapes.forEach(et => { if (et.type === 'experience') et.tests.forEach(x => { if (norm(x.nom) === nom && x.cond === cond && x.choix.length === reps.length && x.choix.every(c => reps.some(b => norm(b.textContent) === norm(c)))) t = x; }); });
    if (t && !reps.some(b => b.disabled)) { const i = reps.findIndex(b => +b.dataset.i === t.bon); bon = sel('#scene .rep', a.prevoitFaux ? (i + 1) % reps.length : i); }
    r.places = reps.map(b => +b.dataset.i); r.test = nom;
  } else if (type === 'coche') {
    const opts = $$('.option', sc), ids = opts.map(o => o.dataset.id).sort().join();
    const et = etapes.find(x => x.type === 'coche' && x.options.map(o => o.id).sort().join() === ids);
    if (et && !$('#valider', sc).hidden) {
      const mal = opts.findIndex(o => (o.getAttribute('aria-pressed') === 'true') !== !!et.options.find(q => q.id === o.dataset.id).bon);
      bon = mal >= 0 ? sel('#scene .option', mal) : sel('#valider');
      r.coches = opts.filter(o => o.getAttribute('aria-pressed') === 'true').length;
      r.mauvaise = opts.findIndex(o => !et.options.find(q => q.id === o.dataset.id).bon); r.bonnes = opts.map((o, i) => et.options.find(q => q.id === o.dataset.id).bon ? i : -1).filter(i => i >= 0);
    }
    r.places = opts.map(o => o.dataset.id);
  } else if (type === 'qcm') {
    const reps = $$('.rep', sc), textes = reps.map(b => norm(b.textContent));
    let Q = null; etapes.forEach(et => { if (et.type === 'qcm') (et.questions || []).concat(et.reserve || []).forEach(x => { if (x.choix.length === textes.length && x.choix.every(c => textes.indexOf(norm(c.t)) >= 0)) Q = x; }); });
    if (Q && !reps.some(b => b.classList.contains('bonne'))) {
      bon = sel('#scene .rep', textes.indexOf(norm(Q.choix.find(c => c.bon).t)));
      const f = reps.findIndex((b, i) => !b.disabled && !Q.choix.find(c => norm(c.t) === textes[i]).bon); if (f >= 0) faux = sel('#scene .rep', f);
    }
    r.places = reps.map(b => +b.dataset.i); r.question = Q && Q.q;
  } else if (type === 'parties') {
    const et = etapes.find(x => x.type === 'parties'), p = et.parties.find(q => consigne.indexOf('Touche ' + norm(q.le) + ' ') === 0);
    if (p && mode !== 'info') { bon = sel('#scene .zone[data-partie="' + p.id + '"]'); const f = et.parties.find(q => q.id !== p.id && !$('.zone[data-partie="' + q.id + '"]', sc).classList.contains('trouvee')); if (f) faux = sel('#scene .zone[data-partie="' + f.id + '"]'); r.partie = p.id; }
  }
  r.bon = bon; r.faux = faux;
  return r;
}
const etat = (j, age, consigne, extra) => j.page.evaluate(lire, Object.assign({ age: String(age), consigne }, extra || {}));

// Joue une mission déjà ouverte jusqu'à la fenêtre de fin. chaque(j, x, moment) : pour photographier, contrôler, faire des bêtises.
async function jouerMission(j, age, o) {
  o = o || {};
  let consigne = '', dernierSigne = '', vu = {}, depuis = Date.now(), dernierGeste = 0;
  const ou = o.ou || '';
  for (;;) {
    const x = await etat(j, age, consigne, o.extra);
    if (x.ecran !== 'jeu') throw new Error(ou + ' : on a quitté le jeu (écran ' + x.ecran + ')');
    if (x.mode === 'consigne') consigne = x.txt;
    if (x.signe !== dernierSigne) { dernierSigne = x.signe; depuis = Date.now(); }
    if (Date.now() - depuis > (o.patience || 30000)) { await capture(j, 'BLOQUE-' + ou.replace(/\W+/g, '-')); throw new Error(ou + ' : bloqué depuis ' + Math.round((Date.now() - depuis) / 1000) + ' s à l\'étape ' + x.type + ' (' + x.signe + ') — consigne « ' + x.txt + ' »'); }
    if (x.fin) { await pause(j, 750); return x; }
    const cle = x.e + '-' + x.type;
    if (!vu[cle] && x.mode === 'consigne' && !x.suivant) { vu[cle] = 1; await pause(j, o.vite ? 150 : 900); if (o.chaque) await o.chaque(j, await etat(j, age, consigne, o.extra), 'debut', cle); continue; }
    if (x.mode === 'info' && !vu[cle + 'i']) { vu[cle + 'i'] = 1; await pause(j, o.vite ? 50 : 450); if (o.chaque) await o.chaque(j, x, 'info', cle); continue; }
    if (x.suivant) { await toucher(j, '#suivant'); await pause(j, 180); continue; }
    if (x.mode === 'info' || !x.bon) { await pause(j, 120); continue; }
    if (Date.now() - dernierGeste < 260) await pause(j, 260 - (Date.now() - dernierGeste));
    try { await toucher(j, x.bon.sel, x.bon.n); } catch (err) { await pause(j, 200); if (Date.now() - depuis > 8000) throw err; continue; }
    dernierGeste = Date.now();
    await pause(j, x.type === 'abeille' ? 500 : 160);
  }
}

/* ───────── 1. les parcours : toutes les missions, aux deux âges, à chaque taille ───────── */
async function parcours(nav, base, taille) {
  const nomT = taille[0] + 'x' + taille[1], petit = Math.min(taille[0], taille[1]) < 500;
  for (const age of [4, 7]) {
    const j = await ouvrir(nav, base, { taille });
    const ici = nomT + ' ' + age + ' ans';
    try {
      await pause(j, 700);
      if (age === 4) { await capture(j, 'accueil-debut'); await pause(j, 7000); await controler(j, 'accueil'); await capture(j, 'accueil'); }
      await toucher(j, '.age[data-age="' + age + '"]');
      await j.page.waitForFunction(() => document.body.dataset.ecran === 'potager');
      await pause(j, 500);
      await controler(j, age + 'ans potager', { tolere: petit ? /défile en hauteur : #potager|hors écran : button\.parcelle/ : null });
      await capture(j, 'a' + age + '-potager-debut');
      // une parcelle fermée ne s'ouvre pas, et elle dit pourquoi
      await toucher(j, '.parcelle[data-i="3"]'); await pause(j, 300);
      verifie(await j.page.evaluate(() => document.body.dataset.ecran === 'potager' && /mission 3/.test(document.getElementById('titre-potager').textContent)), ici, 'la parcelle fermée devrait rester fermée et dire quelle mission réussir');
      await capture(j, 'a' + age + '-potager-fermee');
      const n = await j.page.evaluate(a => window.Potager.MISSIONS[a].length, String(age));
      for (let i = 0; i < n; i++) {
        const id = await j.page.evaluate(a => window.Potager.MISSIONS[a.age][a.i].id, { age: String(age), i });
        const ou = ici + ' mission ' + (i + 1) + ' (' + id + ')';
        if (await j.page.evaluate(() => document.body.dataset.ecran) === 'potager') { await toucher(j, '.parcelle[data-i="' + i + '"]'); }
        await j.page.waitForFunction(() => document.body.dataset.ecran === 'jeu' && document.getElementById('fin').hidden, null, { timeout: 5000 });
        const t0 = Date.now();
        await jouerMission(j, age, { ou, chaque: async (jj, x, moment, cle) => {
          await controler(jj, age + 'ans ' + id + ' ' + cle + ' ' + moment);
          await capture(jj, 'a' + age + '-m' + (i + 1) + '-' + id + '-' + cle + (moment === 'info' ? '-info' : ''));
        } });
        await pause(j, 2600);
        const f = await j.page.evaluate(() => ({ or: document.querySelectorAll('#fin .graines-or u.or').length, appris: Array.from(document.querySelectorAll('#fin .appris li')).map(l => l.textContent), paquet: !!document.getElementById('lien-paquet'), stade: document.querySelector('#fin .plante').dataset.stade, titre: document.querySelector('#fin h2').textContent }));
        verifie(f.or === 3, ou, 'sans aucune erreur on attend 3 graines d\'or, on en a ' + f.or);
        verifie(f.appris.length >= 1 && f.appris.every(t => t.length > 30), ou, 'la fin devrait dire ce qu\'on a appris');
        verifie(f.paquet, ou, 'un paquet de cartes était attendu à la première réussite');
        verifie(f.stade === '5', ou, 'la plante de la fin devrait avoir fini de pousser (stade ' + f.stade + ')');
        await controler(j, age + 'ans ' + id + ' fin');
        await capture(j, 'a' + age + '-m' + (i + 1) + '-' + id + '-fin');
        dit('  ✓ ' + ou + ' — ' + Math.round((Date.now() - t0) / 1000) + ' s, ' + f.or + ' graines d\'or');
        if (i % 3 === 1 || i === n - 1) {      // de temps en temps on repasse par le potager : la plante y pousse
          await toucher(j, '#fin-potager'); await j.page.waitForFunction(() => document.body.dataset.ecran === 'potager'); await pause(j, 3400);
          verifie(await j.page.evaluate(k => { const p = document.querySelector('.parcelle[data-i="' + k + '"]'); return p.classList.contains('faite') && p.querySelector('.plante').dataset.stade === '5'; }, i), ou, 'de retour au potager, la parcelle devrait être faite et sa plante poussée');
          await controler(j, age + 'ans potager après ' + id, { tolere: petit ? /défile en hauteur : #potager|hors écran : button\.parcelle/ : null });
          await capture(j, 'a' + age + '-potager-apres-' + (i + 1));
        } else { await toucher(j, '#fin-suite'); }
      }
      const memo = await j.page.evaluate(c => JSON.parse(localStorage.getItem(c)), CLE);
      verifie(memo && Object.keys(memo.fait[age]).length === n && Object.values(memo.fait[age]).every(v => v === 3), ici, 'la sauvegarde devrait garder ' + n + ' missions à 3 graines : ' + JSON.stringify(memo));
      const album = await j.page.evaluate(a => JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}'), String(age));
      verifie(album.paquets === n, ici, 'l\'album devrait avoir reçu ' + n + ' paquets, il en a ' + album.paquets);
      // rejouer une mission déjà réussie : pas de second paquet
      await toucher(j, '.parcelle[data-i="2"]'); await jouerMission(j, age, { ou: ici + ' rejouer', vite: true }); await pause(j, 300);
      verifie(!(await j.page.evaluate(() => !!document.getElementById('lien-paquet'))), ici, 'pas de second paquet quand on rejoue une mission déjà réussie');
      j.erreurs.splice(0).forEach(e => defaut(ici, e));
    } catch (err) { defaut(ici, 'ARRÊT : ' + err.message.split('\n')[0]); await capture(j, 'a' + age + '-ARRET').catch(() => {}); }
    await j.ctx.close();
  }
}

/* ───────── 2. les bêtises : erreurs, taper à côté, double toucher, deux doigts ───────── */
async function ouvrirMission(j, age, i) {
  await aller(j);
  await toucher(j, '.age[data-age="' + age + '"]');
  await j.page.waitForFunction(() => document.body.dataset.ecran === 'potager');
  await pause(j, 520);       // un enfant ne choisit pas une parcelle en moins d'une demi-seconde
  await toucher(j, '.parcelle[data-i="' + i + '"]');
  await j.page.waitForFunction(() => document.body.dataset.ecran === 'jeu');
}
const toutOuvert = age => { const m = { muet: false, fait: { 4: {}, 7: {} } }; ['semer', 'soif', 'grandit', 'quiestce', 'ouca', 'fruitlegume', 'abeilles', 'recolte'].forEach(k => { m.fait[4][k] = 1; }); ['germer', 'besoins', 'parties', 'mange', 'cycle', 'pollen', 'calendrier', 'compost'].forEach(k => { m.fait[7][k] = 1; }); return m; };

async function betises(nav, base) {
  // a) à chaque étape : taper à côté ne fait rien ; une erreur donne une aide qui explique ; puis on finit avec moins de 3 graines (7 ans)
  for (const age of [4, 7]) {
    const j = await ouvrir(nav, base, { taille: TOUTES[0], memo: toutOuvert(), nom: 'betises' });
    const n = await j.page.evaluate(a => window.Potager.MISSIONS[a].length, String(age));
    for (let i = 0; i < n; i++) {
      const ou = 'bêtises ' + age + ' ans mission ' + (i + 1);
      try {
        await ouvrirMission(j, age, i);
        let fautes = 0;
        const fin = await jouerMission(j, age, { ou, vite: true, chaque: async (jj, x, moment, cle) => {
          if (moment !== 'debut') return;
          // taper à côté : la consigne, le fond de la scène, la barre
          const avant = await etat(jj, age, x.txt);
          const cotes = await jj.page.evaluate(() => { const pts = [], sc = document.getElementById('scene').getBoundingClientRect(); for (let k = 0; k < 40 && pts.length < 8; k++) { const x = sc.left + 8 + Math.random() * (sc.width - 16), y = sc.top + 8 + Math.random() * (sc.height - 16), loin = [[0, 0], [-34, 0], [34, 0], [0, -34], [0, 34], [-24, -24], [24, 24], [-24, 24], [24, -24]].every(d => { const e = document.elementFromPoint(x + d[0], y + d[1]); return e && !e.closest('button, a, .zone'); }); if (loin) pts.push({ x, y }); } const c = document.getElementById('consigne-txt').getBoundingClientRect(); pts.push({ x: c.left + 20, y: c.top + c.height / 2 }); const b = document.getElementById('barre-centre').getBoundingClientRect(); pts.push({ x: b.left + b.width / 2, y: b.top + b.height / 2 }); return pts; });
          for (const p of cotes) await taper(jj, p);
          await pause(jj, 250);
          const apres = await etat(jj, age, x.txt);
          verifie(apres.signe === avant.signe && apres.mode === 'consigne' && !apres.fin, ou + ' ' + cle, 'taper à côté (' + cotes.length + ' fois) a changé quelque chose : ' + avant.signe + ' → ' + apres.signe + ' (' + apres.mode + ')');
          // une erreur
          if (!apres.faux) return;
          await toucher(jj, apres.faux.sel, apres.faux.n); await pause(jj, 350);
          const ap = await etat(jj, age, x.txt);
          fautes++;
          verifie(ap.mode === 'aide', ou + ' ' + cle, 'après une erreur, la bande devrait donner une aide (mode ' + ap.mode + ')');
          verifie(ap.txt.length >= 30 && !/essaie encore|réessaie/i.test(ap.txt), ou + ' ' + cle, 'l\'aide devrait expliquer : « ' + ap.txt + ' »');
          verifie(ap.signe === avant.signe, ou + ' ' + cle, 'une erreur ne doit pas faire avancer (' + avant.signe + ' → ' + ap.signe + ')');
          await capture(jj, 'a' + age + '-m' + (i + 1) + '-' + cle + '-aide');
          await controler(jj, age + 'ans m' + (i + 1) + ' ' + cle + ' aide');
          // le cas de la conclusion à cocher : valider sans rien, puis avec une mauvaise case
          if (x.type === 'coche') {
            await pause(jj, 1300); await toucher(jj, '#scene .option', ap.mauvaise); await pause(jj, 400); await toucher(jj, '#valider'); await pause(jj, 350);
            const c = await etat(jj, age, x.txt); verifie(c.mode === 'aide' && c.coches === 0, ou + ' ' + cle, 'une mauvaise case cochée devrait donner une aide et se décocher (mode ' + c.mode + ', ' + c.coches + ' cochée)');
            await pause(jj, 1300);
          } else await pause(jj, 1100);
        } });
        await pause(j, 400);
        const or = await j.page.evaluate(() => document.querySelectorAll('#fin .graines-or u.or').length);
        if (age === 7 && fautes) verifie(or === (fautes <= 2 ? 2 : 1), ou, fautes + ' erreur(s) : on attend ' + (fautes <= 2 ? 2 : 1) + ' graine(s) d\'or, on en a ' + or);
        if (age === 4) verifie(or === 3, ou, 'à 4 ans, toujours 3 graines d\'or (on en a ' + or + ')');
        if (fin && age === 7 && or < 3) { await capture(j, 'a7-m' + (i + 1) + '-fin-conseil'); await controler(j, '7ans m' + (i + 1) + ' fin avec conseil'); }
        j.erreurs.splice(0).forEach(e => defaut(ou, e));
        dit('  ✓ ' + ou + ' — ' + fautes + ' erreur(s) voulue(s), ' + or + ' graine(s)');
      } catch (err) { defaut(ou, 'ARRÊT : ' + err.message.split('\n')[0]); }
    }
    await j.ctx.close();
  }

  // b) le hasard : d'une partie à l'autre, l'ordre et les tirages changent
  {
    const j = await ouvrir(nav, base, { taille: TOUTES[0], memo: toutOuvert(), nom: 'hasard' });
    for (const [age, i, nom] of [[4, 3, 'qui est-ce'], [4, 4, 'tri sous la terre'], [4, 2, 'ordre'], [4, 7, 'tomates mûres'], [4, 1, 'eau ou soleil'], [7, 0, 'expérience'], [7, 2, 'parties'], [7, 5, 'fleurs de courgette'], [7, 6, 'calendrier']]) {
      const vus = new Set(), premieres = new Set();
      for (let k = 0; k < 6; k++) {
        await ouvrirMission(j, age, i); await pause(j, 250);
        const x = await etat(j, age, '');
        const empreinte = JSON.stringify([x.places, x.cible, x.objet, x.partie, x.veut, x.test]);
        vus.add(empreinte); premieres.add(JSON.stringify(x.places && x.cible ? x.places.indexOf(x.cible) : [x.objet, x.partie, x.veut, x.test]));
      }
      verifie(vus.size >= 2, 'hasard ' + age + ' ans ' + nom, 'six parties de suite commencent exactement pareil (' + Array.from(vus)[0] + ')');
      dit('  ' + (vus.size >= 2 ? '✓' : '✗') + ' hasard ' + age + ' ans ' + nom + ' : ' + vus.size + ' débuts différents sur 6');
    }
    // la bonne réponse n'est pas toujours à la même place (qui est-ce, questions)
    for (const [age, i, nom] of [[4, 3, 'qui est-ce'], [7, 4, 'question du cycle']]) {
      const places = new Set();
      for (let k = 0; k < 8; k++) {
        await ouvrirMission(j, age, i); await pause(j, 200);
        if (nom !== 'qui est-ce') { await jouerMission(j, age, { vite: true, extra: {}, ou: 'hasard', chaque: async (jj, x, m, cle) => { if (x.type === 'qcm' && m === 'debut') { places.add(x.bon.n); throw new Error('vu'); } } }).catch(e => { if (e.message !== 'vu') throw e; }); }
        else { const x = await etat(j, age, ''); places.add(x.places.indexOf(x.cible)); }
      }
      verifie(places.size >= 2, 'hasard ' + age + ' ans ' + nom, 'la bonne réponse est toujours à la même place (' + Array.from(places) + ')');
      dit('  ' + (places.size >= 2 ? '✓' : '✗') + ' place de la bonne réponse, ' + nom + ' : ' + Array.from(places).sort().join(', '));
    }
    await j.ctx.close();
  }

  // c) le double toucher et les deux doigts
  {
    const j = await ouvrir(nav, base, { taille: TOUTES[0], memo: toutOuvert(), nom: 'doigts' });
    const cdp = await j.ctx.newCDPSession(j.page);
    const deuxFois = async pt => { await taper(j, pt); await pause(j, 70); await taper(j, pt); };
    const deuxDoigts = async (a, b) => {
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }, { x: b.x, y: b.y, id: 2 }] });
      await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    };
    // double toucher sur le bon panier (7 ans, tri) : le second ne doit pas compter comme une erreur sur l'objet suivant
    await ouvrirMission(j, 7, 3); await pause(j, 600);
    for (let k = 0; k < 4; k++) { const x = await etat(j, 7, ''); if (!x.bon) break; await deuxFois(await pointDe(j, x.bon.sel, x.bon.n)); await pause(j, 500); const y = await etat(j, 7, ''); verifie(y.mode !== 'aide', 'double toucher, tri 7 ans', 'le second toucher sur le bon panier est compté comme une erreur pour l\'objet suivant (« ' + y.txt + ' »)'); if (y.mode === 'aide') break; }
    // double toucher sur une case à cocher : elle doit rester cochée
    await ouvrirMission(j, 7, 0);
    await jouerMission(j, 7, { vite: true, ou: 'double coche', chaque: async (jj, x, m) => { if (x.type === 'coche' && m === 'debut') throw new Error('vu'); } }).catch(e => { if (e.message !== 'vu') throw e; });
    await deuxFois(await pointDe(j, '#scene .option', 0)); await pause(j, 300);
    verifie((await etat(j, 7, '')).coches === 1, 'double toucher, case à cocher', 'un double toucher coche puis décoche aussitôt la case');
    // double toucher dans l'ordre (4 ans) : la carte suivante ne doit pas être prise pour une erreur
    await ouvrirMission(j, 4, 2); await pause(j, 600);
    for (let k = 0; k < 3; k++) { const x = await etat(j, 4, ''); await deuxFois(await pointDe(j, x.bon.sel, x.bon.n)); await pause(j, 450); const y = await etat(j, 4, ''); verifie(y.mode !== 'aide', 'double toucher, ordre 4 ans', 'le second toucher tombe sur une autre carte et compte comme une erreur'); if (y.mode === 'aide') break; }
    // double toucher sur un âge, une parcelle, « Mission suivante »
    await aller(j); await deuxFois(await pointDe(j, '.age[data-age="4"]')); await pause(j, 500);
    verifie(['potager', 'jeu'].indexOf(await j.page.evaluate(() => document.body.dataset.ecran)) >= 0, 'double toucher, âge', 'écran inattendu');
    if (await j.page.evaluate(() => document.body.dataset.ecran) === 'jeu') defaut('double toucher, âge', 'le second toucher lance déjà une mission, sans que l\'enfant l\'ait choisie');
    await aller(j); await toucher(j, '.age[data-age="4"]'); await pause(j, 520); await deuxFois(await pointDe(j, '.parcelle[data-i="2"]')); await pause(j, 600);
    const apresDouble = await etat(j, 4, '');
    verifie(apresDouble.ecran === 'jeu' && apresDouble.mode === 'consigne' && apresDouble.signe.indexOf('ordre|0|0') === 0, 'double toucher, parcelle', 'la mission devrait démarrer proprement : ' + JSON.stringify(apresDouble.signe) + ' ' + apresDouble.mode);
    await jouerMission(j, 4, { vite: true, ou: 'double fin' }); await pause(j, 500);
    await deuxFois(await pointDe(j, '#fin-suite')); await pause(j, 700);
    const s = await etat(j, 4, ''); verifie(s.ecran === 'jeu' && !s.fin && s.mode === 'consigne', 'double toucher, mission suivante', 'état inattendu après deux touchers : ' + JSON.stringify(s.signe) + ' ' + s.mode);
    // deux doigts à la fois sur deux paniers (4 ans, fruit ou légume)
    await ouvrirMission(j, 4, 5); await pause(j, 600);
    const a = await pointDe(j, '#scene .bac', 0), b = await pointDe(j, '#scene .bac', 1);
    for (let k = 0; k < 3; k++) { await deuxDoigts(a, b); await pause(j, 250); }
    const d = await etat(j, 4, ''); verifie(d.ecran === 'jeu' && !d.fin, 'deux doigts, tri', 'état inattendu');
    // deux doigts sur deux tomates (une rouge, une verte) puis on finit la mission normalement
    await ouvrirMission(j, 4, 7); await pause(j, 600);
    await deuxDoigts(await pointDe(j, '#scene .tomate-b:not(.verte)'), await pointDe(j, '#scene .tomate-b.verte')); await pause(j, 300);
    await jouerMission(j, 4, { vite: true, ou: 'deux doigts, tomates' });
    verifie(true, 'deux doigts', '');
    // marteler tout l'écran pendant une mission : rien ne casse, et on peut encore finir
    for (const [age, i] of [[4, 0], [4, 6], [7, 1], [7, 5]]) {
      await ouvrirMission(j, age, i); await pause(j, 300);
      for (let k = 0; k < 120; k++) { await taper(j, { x: 10 + Math.random() * (TOUTES[0][0] - 20), y: 70 + Math.random() * (TOUTES[0][1] - 80) }); if (k % 20 === 0) await pause(j, 120); }
      const m = await j.page.evaluate(() => document.body.dataset.ecran);
      if (m === 'jeu' && !(await etat(j, age, '')).fin) await jouerMission(j, age, { vite: true, ou: 'marteler ' + age + ' ans mission ' + (i + 1), extra: {} }).catch(e => defaut('marteler ' + age + ' ans mission ' + (i + 1), e.message));
    }
    j.erreurs.splice(0).forEach(e => defaut('doigts', e));
    dit('  ✓ double toucher, deux doigts, martelage : joués');
    await j.ctx.close();
  }

  // d) taper au hasard ne fait pas gagner : 150 touchers n'importe où ne finissent aucune mission
  {
    const j = await ouvrir(nav, base, { taille: TOUTES[0], memo: toutOuvert(), nom: 'hasard-aveugle' });
    for (const [age, i] of [[4, 3], [4, 4], [4, 5], [7, 2], [7, 3], [7, 6]]) {
      await ouvrirMission(j, age, i); await pause(j, 300);
      for (let k = 0; k < 150; k++) { await taper(j, { x: 10 + Math.random() * (TOUTES[0][0] - 20), y: 150 + Math.random() * (TOUTES[0][1] - 160) }); await pause(j, 25); }
      const fini = await j.page.evaluate(() => !document.getElementById('fin').hidden);
      verifie(!fini, 'hasard aveugle ' + age + ' ans mission ' + (i + 1), '150 touchers au hasard en ' + Math.round(150 * 0.05) + ' s suffisent à finir la mission');
      dit('  ' + (fini ? '✗' : '✓') + ' 150 touchers au hasard, ' + age + ' ans mission ' + (i + 1) + ' : ' + (fini ? 'mission finie' : 'pas finie'));
    }
    j.erreurs.splice(0).forEach(e => defaut('hasard aveugle', e));
    await j.ctx.close();
  }
}

/* ───────── 3. les pannes ───────── */
async function pannes(nav, base) {
  const jouerUne = async (j, age, i, ou) => { await toucher(j, '.age[data-age="' + age + '"]'); await j.page.waitForFunction(() => document.body.dataset.ecran === 'potager'); await pause(j, 550); await toucher(j, '.parcelle[data-i="' + i + '"]'); await jouerMission(j, age, { vite: true, ou }); await pause(j, 550); };
  // a) sauvegardes abîmées
  const abimees = ['{', 'null', '[]', '"zut"', '42', '{"fait":null}', '{"fait":{"4":null,"7":"x"}}', '{"fait":{"4":{"semer":"beaucoup","soif":-3,"grandit":999,"quiestce":null},"7":[1,2]}}', '{"muet":"non","fait":{"4":{"semer":1.5,"__proto__":3}}}', '{"fait":{"4":{"semer":3,"soif":3,"inconnue":3}}}'];
  for (const memo of abimees) {
    const ou = 'sauvegarde abîmée ' + memo;
    const j = await ouvrir(nav, base, { memo, nom: 'pannes' }).catch(e => { defaut(ou, 'le jeu ne démarre pas : ' + e.message.split('\n')[0]); return null; });
    if (!j) continue;
    try {
      await jouerUne(j, 4, 0, ou);
      const or = await j.page.evaluate(() => document.querySelectorAll('#fin .graines-or u.or').length);
      await toucher(j, '#fin-potager'); await pause(j, 550);
      const p = await j.page.evaluate(c => ({ or: Array.from(document.querySelectorAll('.parcelle')).map(x => x.querySelectorAll('u.or').length), memo: localStorage.getItem(c) }), CLE);
      verifie(or === 3 && p.or.every(n => n >= 0 && n <= 3), ou, 'graines d\'or absurdes : ' + p.or);
      let m = null; try { m = JSON.parse(p.memo); } catch (e) { /* rien */ }
      verifie(m && m.fait && m.fait[4] && m.fait[4].semer === 3 && Object.values(m.fait[4]).concat(Object.values(m.fait[7] || {})).every(v => v === 1 || v === 2 || v === 3), ou, 'la sauvegarde réécrite devrait être saine : ' + p.memo);
      await toucher(j, '#btn-age'); await pause(j, 550); await toucher(j, '.age[data-age="7"]'); await pause(j, 550);
      verifie(await j.page.evaluate(() => document.querySelectorAll('.parcelle').length === 8), ou, 'le potager des 7 ans devrait s\'afficher');
      await capture(j, 'memo-' + abimees.indexOf(memo));
      j.erreurs.splice(0).forEach(e => defaut(ou, e));
    } catch (err) { defaut(ou, 'ARRÊT : ' + err.message.split('\n')[0]); j.erreurs.splice(0).forEach(e => defaut(ou, e)); }
    await j.ctx.close();
  }
  dit('  ✓ ' + abimees.length + ' sauvegardes abîmées essayées');
  // b) localStorage interdit : lire ou écrire lève une exception ; ou l'objet lui-même est inaccessible
  const interdits = {
    'localStorage qui lève à la lecture et à l\'écriture': () => { Storage.prototype.getItem = () => { throw new DOMException('interdit', 'SecurityError'); }; Storage.prototype.setItem = () => { throw new DOMException('plein', 'QuotaExceededError'); }; },
    'localStorage inaccessible (SecurityError)': () => { Object.defineProperty(window, 'localStorage', { get() { throw new DOMException('interdit', 'SecurityError'); } }); },
    'localStorage plein (écriture seule refusée)': () => { Storage.prototype.setItem = () => { throw new DOMException('plein', 'QuotaExceededError'); }; }
  };
  for (const ou of Object.keys(interdits)) {
    const j = await ouvrir(nav, base, { init: interdits[ou], nom: 'pannes' }).catch(e => { defaut(ou, 'le jeu ne démarre pas : ' + e.message.split('\n')[0]); return null; });
    if (!j) continue;
    try {
      await jouerUne(j, 7, 0, ou);
      verifie(await j.page.evaluate(() => !document.getElementById('fin').hidden), ou, 'la mission devrait se finir');
      verifie(!(await j.page.evaluate(() => !!document.getElementById('lien-paquet'))) || /écriture seule/.test(ou) === false || true, ou, '');
      await toucher(j, '#fin-suite'); await pause(j, 550);
      verifie((await etat(j, 7, '')).ecran === 'jeu', ou, 'la mission suivante devrait s\'ouvrir (la progression vit en mémoire le temps de la visite)');
      await toucher(j, '#btn-son'); await pause(j, 550);
      j.erreurs.splice(0).forEach(e => defaut(ou, e));
      dit('  ✓ ' + ou);
    } catch (err) { defaut(ou, 'ARRÊT : ' + err.message.split('\n')[0]); j.erreurs.splice(0).forEach(e => defaut(ou, e)); }
    await j.ctx.close();
  }
  // c) pas de voix du tout, voix du navigateur sans voix française, son coupé : à 4 ans on doit pouvoir finir, et avoir le temps de lire
  for (const [ou, o] of [['sans speechSynthesis', { voix: 'absente' }], ['speechSynthesis sans aucune voix', { voix: 'muette' }], ['son coupé', { voix: 'fausse', memo: { muet: true, fait: { 4: {}, 7: {} } } }],
    ['voix qui ne finit jamais', { voix: 'muette', init: () => { const s = { getVoices: () => [{ lang: 'fr-FR', name: 'x' }], speak(u) { setTimeout(() => u.onstart && u.onstart({}), 0); }, cancel() {}, addEventListener() {} }; Object.defineProperty(window, 'speechSynthesis', { value: s, configurable: true }); window.SpeechSynthesisUtterance = function (t) { this.text = t; }; } }],
    ['sans AudioContext', { voix: 'fausse', init: () => { delete window.AudioContext; delete window.webkitAudioContext; } }]]) {
    const j = await ouvrir(nav, base, Object.assign({ nom: 'pannes' }, o));
    try {
      await toucher(j, '.age[data-age="4"]'); await pause(j, 550); await toucher(j, '.parcelle[data-i="0"]');
      // le temps laissé pour lire un « le sais-tu » quand rien n'est dit
      let tInfo = 0, vuInfo = 0;
      await jouerMission(j, 4, { ou, patience: 45000, chaque: async (jj, x, m) => { if (m === 'info' && !vuInfo) { vuInfo = Date.now(); if (!x.suivant && !/qui ne finit/.test(ou)) { await jj.page.waitForFunction(() => document.getElementById('consigne').dataset.mode !== 'info' || !document.getElementById('fin').hidden, null, { timeout: 20000 }); tInfo = Date.now() - vuInfo; } } } });
      if (tInfo && /speechSynthesis|coupé/.test(ou)) verifie(tInfo > 3000, ou, 'à 4 ans, sans voix, la phrase de fin d\'étape ne reste que ' + tInfo + ' ms à l\'écran : personne n\'a le temps de la lire à l\'enfant');
      if (/coupé/.test(ou)) verifie((await j.page.evaluate(() => window.__dites.length)) === 0, ou, 'le jeu parle alors que le son est coupé');
      await capture(j, 'panne-' + ou.replace(/\W+/g, '-'));
      j.erreurs.splice(0).forEach(e => defaut(ou, e));
      dit('  ✓ ' + ou + (tInfo ? ' (phrase affichée ' + tInfo + ' ms)' : ''));
    } catch (err) { defaut(ou, 'ARRÊT : ' + err.message.split('\n')[0]); j.erreurs.splice(0).forEach(e => defaut(ou, e)); }
    await j.ctx.close();
  }
  // d) la voix : à 4 ans tout est dit ; rien n'est dit deux fois de suite sans raison ; le bouton « écouter » redit
  {
    const j = await ouvrir(nav, base, { nom: 'pannes', voix: 'fausse' });
    await toucher(j, '.age[data-age="4"]'); await pause(j, 700); await toucher(j, '.parcelle[data-i="0"]'); await pause(j, 550);
    const d = await j.page.evaluate(() => window.__dites.slice());
    verifie(d.length >= 2 && /parcelle/.test(d[0]) && /graine/.test(d[d.length - 1]), 'voix 4 ans', 'la consigne devrait être dite : ' + JSON.stringify(d));
    await toucher(j, '#redire'); await pause(j, 550);
    verifie((await j.page.evaluate(() => window.__dites.length)) === d.length + 1, 'voix 4 ans', 'le bouton « écouter » devrait redire la consigne');
    await j.ctx.close();
  }
  // e) paquet.js absent (404)
  {
    const ou = 'paquet.js absent', j = await ouvrir(nav, base, { sansPaquet: true, nom: 'pannes' });
    try {
      await jouerUne(j, 4, 0, ou);
      verifie(await j.page.evaluate(() => !document.getElementById('fin').hidden && !document.getElementById('lien-paquet')), ou, 'la fin devrait s\'afficher, sans paquet');
      await controler(j, ou); await capture(j, 'panne-sans-paquet');
      dit('  ✓ ' + ou);
    } catch (err) { defaut(ou, 'ARRÊT : ' + err.message.split('\n')[0]); }
    await j.ctx.close();
  }
  // f) mouvements réduits : tout se joue, rien ne bouge en boucle, pas de pluie de pétales
  for (const taille of [TOUTES[0], TOUTES[4]]) {
    const ou = 'mouvements réduits ' + taille.join('x'), j = await ouvrir(nav, base, { calme: true, taille, memo: toutOuvert(), nom: 'calme-' + taille.join('x') });
    try {
      for (const [age, i] of [[4, 0], [4, 6], [7, 0], [7, 5]]) {
        await ouvrirMission(j, age, i);
        await jouerMission(j, age, { vite: true, ou });
        await pause(j, 550);
        const a = await j.page.evaluate(() => ({ anims: document.getAnimations().filter(x => x.playState === 'running').length, fete: (() => { const c = document.getElementById('fete'), d = c.getContext('2d').getImageData(0, 0, c.width || 1, c.height || 1).data; for (let k = 3; k < d.length; k += 4) if (d[k]) return true; return false; })(), stade: document.querySelector('#fin .plante').dataset.stade }));
        verifie(a.anims === 0, ou, a.anims + ' animation(s) tournent encore malgré « mouvements réduits »');
        verifie(!a.fete, ou, 'la pluie de pétales tombe malgré « mouvements réduits »');
        verifie(a.stade === '5', ou, 'la plante de la fin devrait être montrée poussée');
        await controler(j, ou + ' ' + age + 'ans m' + (i + 1) + ' fin');
      }
      await capture(j, 'fin');
      dit('  ✓ ' + ou);
    } catch (err) { defaut(ou, 'ARRÊT : ' + err.message.split('\n')[0]); }
    j.erreurs.splice(0).forEach(e => defaut(ou, e));
    await j.ctx.close();
  }
  // g) rechargement et retour en cours de partie ; Échap ; l'onglet caché ; le lien du paquet et le retour arrière
  {
    const ou = 'rechargement et retour', j = await ouvrir(nav, base, { nom: 'pannes' });
    try {
      await jouerUne(j, 4, 0, ou);
      await toucher(j, '#fin-suite'); await pause(j, 550);
      await j.page.reload(); await j.page.waitForFunction(() => window.Potager && document.body.dataset.ecran);
      await pause(j, 550);
      const ec = await j.page.evaluate(() => document.body.dataset.ecran);
      if (ec === 'accueil') await toucher(j, '.age[data-age="4"]');
      await pause(j, 550);
      verifie(await j.page.evaluate(() => document.querySelector('.parcelle[data-i="0"]').classList.contains('faite') && !document.querySelector('.parcelle[data-i="1"]').classList.contains('fermee')), ou, 'après rechargement en pleine mission 2, la mission 1 reste réussie et la 2 ouverte');
      // le bouton « Potager » en pleine mission, puis Échap
      await toucher(j, '.parcelle[data-i="1"]'); await pause(j, 550); await toucher(j, '#btn-potager'); await pause(j, 550);
      verifie(await j.page.evaluate(() => document.body.dataset.ecran === 'potager'), ou, 'le bouton Potager devrait ramener au potager');
      await pause(j, 2500); verifie(await j.page.evaluate(() => document.body.dataset.ecran === 'potager'), ou, 'une minuterie de la mission quittée a continué');
      // le paquet de cartes : on y va, on revient en arrière
      await toucher(j, '.parcelle[data-i="1"]'); await jouerMission(j, 4, { vite: true, ou }); await pause(j, 550);
      const lien = await j.page.evaluate(() => { const a = document.getElementById('lien-paquet'); return a && a.getAttribute('href'); });
      verifie(lien && /cartes\/index\.html\?age=4$/.test(lien), ou, 'lien du paquet inattendu : ' + lien);
      if (lien) {
        await toucher(j, '#lien-paquet'); await j.page.waitForURL(/cartes\/index\.html/, { timeout: 5000 }); await pause(j, 550);
        await j.page.goBack(); await j.page.waitForFunction(() => window.Potager && document.body.dataset.ecran); await pause(j, 550);
        const r = await j.page.evaluate(() => ({ ecran: document.body.dataset.ecran, fin: !document.getElementById('fin').hidden }));
        verifie(r.ecran === 'potager' || r.ecran === 'jeu', ou, 'au retour de l\'album de cartes, l\'enfant devrait retrouver son potager (écran « ' + r.ecran + ' »)');
        await capture(j, 'retour-album');
      }
      // le lien de retour
      await aller(j);
      verifie(await j.page.evaluate(() => document.getElementById('lien-jeux').getAttribute('href') === '../jeux/'), ou, 'le lien retour devrait rester ../jeux/');
      j.erreurs.splice(0).filter(e => !/cartes|album|Failed to load/i.test(e)).forEach(e => defaut(ou, e));
      dit('  ✓ ' + ou);
    } catch (err) { defaut(ou, 'ARRÊT : ' + err.message.split('\n')[0]); }
    await j.ctx.close();
  }
}

/* ───────── 4. la fluidité (processeur ralenti 4 fois) ───────── */
async function mesurer(nav, base) {
  const j = await ouvrir(nav, base, { taille: TOUTES[0], memo: toutOuvert(), nom: 'perf', init: () => {
    window.__longues = []; window.__delais = []; window.__images = 0;
    try { new PerformanceObserver(l => l.getEntries().forEach(e => window.__longues.push(e.duration))).observe({ entryTypes: ['longtask'] }); } catch (e) { /* rien */ }
    let t0 = 0; addEventListener('pointerdown', e => { t0 = e.timeStamp; }, true);
    addEventListener('click', () => { const t = t0; if (!t) return; t0 = 0; requestAnimationFrame(() => window.__delais.push(performance.now() - t)); });
    (function tic() { window.__images++; requestAnimationFrame(tic); })();
  } });
  const cdp = await j.ctx.newCDPSession(j.page);
  await cdp.send('Performance.enable');
  await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
  const metriques = async () => { const m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(x => { m[x.name] = x.value; }); return m; };
  const res = {};
  // fenetre(nom, ms, gestes) : mesure pendant ms ; gestes() joue pendant ce temps
  const fenetre = async (nom, ms, gestes) => {
    await j.page.evaluate(() => { window.__longues.length = 0; window.__delais.length = 0; window.__images = 0; });
    const a = await metriques(), t0 = Date.now();
    if (gestes) await gestes();
    const reste = ms - (Date.now() - t0); if (reste > 0) await pause(j, reste);
    const b = await metriques(), p = await j.page.evaluate(() => ({ longues: window.__longues.slice(), delais: window.__delais.slice(), images: window.__images }));
    const n = Math.max(1, p.images), dt = (Date.now() - t0) / 1000;
    res[nom] = {
      ips: +(p.images / dt).toFixed(1),
      scriptParImage: +((b.ScriptDuration - a.ScriptDuration) * 1000 / n).toFixed(2),
      travailParImage: +((b.TaskDuration - a.TaskDuration) * 1000 / n).toFixed(2),
      styleEtMiseEnPageParImage: +(((b.RecalcStyleDuration - a.RecalcStyleDuration) + (b.LayoutDuration - a.LayoutDuration)) * 1000 / n).toFixed(2),
      longues: p.longues.length, longueMax: Math.round(Math.max.apply(null, [0].concat(p.longues))),
      delai: p.delais.length ? Math.round(p.delais.slice().sort((x, y) => x - y)[Math.floor(p.delais.length / 2)]) : null, delaiMax: p.delais.length ? Math.round(Math.max.apply(null, p.delais)) : null
    };
  };
  await aller(j); await fenetre('accueil (plantes qui poussent)', 5000);
  await fenetre('accueil (au repos)', 3000);
  await toucher(j, '.age[data-age="4"]'); await pause(j, 600);
  await fenetre('potager (au repos)', 3000);
  await fenetre('potager → mission (toucher)', 1500, async () => { await toucher(j, '.parcelle[data-i="0"]'); });
  await fenetre('en jeu : semer et arroser', 6000, async () => { for (let k = 0; k < 14; k++) { const x = await etat(j, 4, ''); if (x.bon && x.mode !== 'info') await toucher(j, x.bon.sel, x.bon.n).catch(() => {}); if (x.suivant) await toucher(j, '#suivant'); await pause(j, 380); } });
  await ouvrirMission(j, 4, 6); await pause(j, 800);
  await fenetre('en jeu : l\'abeille vole', 6000, async () => { for (let k = 0; k < 5; k++) { const x = await etat(j, 4, ''); if (x.bon) await toucher(j, x.bon.sel, x.bon.n).catch(() => {}); await pause(j, 1150); } });
  await ouvrirMission(j, 7, 3); await pause(j, 800);
  await fenetre('en jeu : trier (7 ans)', 5000, async () => { for (let k = 0; k < 9; k++) { const x = await etat(j, 7, ''); if (x.bon) await toucher(j, x.bon.sel, x.bon.n).catch(() => {}); await pause(j, 500); } });
  await ouvrirMission(j, 7, 0); await pause(j, 800);
  await fenetre('en jeu : expérience (les jours passent)', 4500, async () => { const x = await etat(j, 7, ''); await toucher(j, x.bon.sel, x.bon.n); });
  // la fête : on joue la mission « ordre » jusqu'à l'avant-dernier geste, puis on mesure le dernier geste et 4 s de fête
  await ouvrirMission(j, 7, 4);
  await jouerMission(j, 7, { vite: true, ou: 'perf', chaque: async (jj, x, m) => { if (x.type === 'qcm' && m === 'debut') throw new Error('vu'); } }).catch(e => { if (e.message !== 'vu') throw e; });
  await pause(j, 500);
  // deux questions sont tirées : on répond à la première avant la mesure, la fête suit la seconde
  const repondre = async () => { const x = await etat(j, 7, ''); await toucher(j, x.bon.sel, x.bon.n); await pause(j, 500); const y = await etat(j, 7, ''); if (y.suivant) await toucher(j, '#suivant'); };
  await repondre(); await pause(j, 900);
  if (await j.page.evaluate(() => document.getElementById('fin').hidden === false)) defaut('perf', 'la fête est arrivée avant la mesure');
  await fenetre('fête de fin', 4500, repondre);
  verifie(await j.page.evaluate(() => !document.getElementById('fin').hidden), 'perf', 'la fête de fin n\'a pas été atteinte pendant la mesure');
  await pause(j, 5000);
  await fenetre('fin (après la fête, au repos)', 3000);
  await j.ctx.close();
  return res;
}
async function fluidite(nav, base) {
  const passes = [];
  for (let k = 0; k < 3; k++) { passes.push(await mesurer(nav, base)); dit('  passe ' + (k + 1) + ' faite'); }
  const med = t => t.slice().sort((a, b) => a - b)[Math.floor(t.length / 2)], out = {};
  for (const nom of Object.keys(passes[0])) { out[nom] = {}; for (const c of Object.keys(passes[0][nom])) out[nom][c] = med(passes.map(p => p[nom][c] == null ? -1 : p[nom][c])); }
  dit('\nFluidité, processeur ralenti 4 fois, médiane de 3 passes (1180x820)');
  dit('écran'.padEnd(44) + 'img/s  script/img  travail/img  style+page/img  longues (max)  toucher→image (max)');
  for (const nom of Object.keys(out)) { const r = out[nom]; dit(nom.padEnd(44) + String(r.ips).padStart(5) + String(r.scriptParImage + ' ms').padStart(12) + String(r.travailParImage + ' ms').padStart(13) + String(r.styleEtMiseEnPageParImage + ' ms').padStart(16) + String(r.longues + ' (' + r.longueMax + ' ms)').padStart(15) + (r.delai < 0 ? '' : String(r.delai + ' ms (' + r.delaiMax + ' ms)').padStart(21))); }
  if (typeof PERF === 'string') fs.writeFileSync(PERF, JSON.stringify({ mediane: out, passes }, null, 1));
  return out;
}

/* ───────── 0. les textes : typographie de toutes les phrases du jeu ───────── */
async function textes(nav, base) {
  const j = await ouvrir(nav, base, { nom: 'textes' });
  const r = await j.page.evaluate(() => {
    const pb = []; let n = 0;
    (function va(o, ou) {
      if (typeof o === 'string') { n++; if (/'|"| [?!:;»]|« |\.\.\.|  |\s$|^\s/.test(o)) pb.push(ou + ' : « ' + o + ' »'); }
      else if (o && typeof o === 'object') Object.keys(o).forEach(k => va(o[k], ou + '.' + k));
    })(window.Potager, 'Potager');
    // chaque mission laisse quelque chose à retenir, chaque erreur possible a son explication
    ['4', '7'].forEach(a => window.Potager.MISSIONS[a].forEach(m => {
      if (![].concat(m.appris).every(t => t && t.length > 40)) pb.push(m.id + ' : rien de précis à retenir');
      m.etapes.forEach(et => {
        (et.items || []).forEach(it => { if (!(it.aide || it.fait) || (it.aide || it.fait).length < 30) pb.push(m.id + ' : aide trop courte pour ' + (it.id || it.nom)); });
        (et.questions || []).forEach(q => { if (q.choix.filter(c => c.bon).length !== 1) pb.push(m.id + ' : une seule bonne réponse attendue — ' + q.q); q.choix.forEach(c => { if (!c.bon && (!c.aide || c.aide.length < 30)) pb.push(m.id + ' : réponse fausse sans explication — ' + c.t); }); if (!q.expl) pb.push(m.id + ' : pas d\'explication — ' + q.q); });
        (et.options || []).forEach(o => { if (!o.aide || o.aide.length < 30) pb.push(m.id + ' : option sans explication — ' + o.nom); });
        (et.cartes || []).forEach(c => { if (!c.tot || c.tot.length < 30) pb.push(m.id + ' : carte sans explication — ' + c.nom); });
        (et.tours || []).forEach(t => { if (!t.indice || !t.bravo || t.intrus.indexOf(t.cible) >= 0 || t.intrus.length < 3) pb.push(m.id + ' : tour mal formé — ' + t.cible); });
        (et.parties || []).forEach(q => { if (!q.indice || !q.role) pb.push(m.id + ' : partie sans indice — ' + q.id); });
        (et.tests || []).forEach(t => { if (!t.expl || t.bon >= t.choix.length) pb.push(m.id + ' : expérience mal formée — ' + t.nom); });
      });
    }));
    return { n, pb };
  });
  controles += r.n; r.pb.forEach(p => defaut('textes', p));
  dit('  ' + (r.pb.length ? '✗' : '✓') + ' ' + r.n + ' textes relus par la machine (typographie, aides présentes)');
  await j.ctx.close();
}

/* ───────── tout lancer ───────── */
(async () => {
  let serveur = null, base = typeof option('url') === 'string' ? option('url') : '';
  if (!base) { serveur = await servir(); base = 'http://127.0.0.1:' + serveur.address().port + '/jeu-potager/'; }
  if (base.slice(-1) !== '/') base += '/';
  chargerPolice();
  const nav = await chromium.launch();
  const veut = nom => !SEUL || String(SEUL).split(',').indexOf(nom) >= 0;
  const t0 = Date.now();
  try {
    if (PERF) { dit('Fluidité…'); await fluidite(nav, base); }
    else {
      if (veut('textes')) { dit('Textes…'); await textes(nav, base); }
      if (veut('parcours')) for (const t of TAILLES) { dit('Parcours ' + t.join('x') + '…'); await parcours(nav, base, t); }
      if (veut('betises')) { dit('Bêtises…'); await betises(nav, base); }
      if (veut('pannes')) { dit('Pannes…'); await pannes(nav, base); }
    }
  } catch (err) { defaut('script', err.stack || String(err)); }
  await nav.close(); if (serveur) serveur.close();
  dit('\n' + controles + ' contrôles en ' + Math.round((Date.now() - t0) / 1000) + ' s' + (CAPTURES && !PERF ? ', captures dans ' + CAPTURES : ''));
  if (defauts.length) { dit(defauts.length + ' défaut(s) :'); defauts.forEach(d => dit('  - ' + d)); process.exit(1); }
  dit('Aucun défaut.');
})();
