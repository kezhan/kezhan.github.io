#!/usr/bin/env node
// node outils/jouer.js [--partie 1/3] [--seul "4 ans"] [--taille 390x844d,1366x768] [--captures dossier] [--lent] [--vitesse 6]
// Fait vraiment le tour du monde dans Chromium (Playwright) : les huit animaux et le retour des 4 ans, les douze pays, les continents et les
// océans des 7 ans, aux quatre tailles d'écran (390x844, 844x390 et 1024x768 au doigt, 1366x768 à la souris). Selon les questions, le robot se
// trompe une fois, se trompe jusqu'à ce que le jeu montre la réponse, ou demande tous les indices ; puis il touche la bonne réponse sur le globe.
// Le voyage est repris après rechargement, l'album est relu, le paquet de cartes n'est donné qu'une fois par jour.
// À chaque étape : aucune erreur JavaScript, cibles d'au moins 44 px, rien hors de l'écran, rien de recouvert, aucun texte coupé, consigne dite.
//   for i in 1 2 3; do node outils/jouer.js --partie $i/3 & done; wait      (pas plus de trois à la fois : la charge fausserait l'essai)
// Lance son propre serveur sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var VITESSE = 8, LANCEMENT = [], REGLES = { fenetre: '.accueil, .voile, .final', saufCroise: '.pastille', saufChevauche: 'h1, .etiquette, .bulle, .geste', saufTexte: '#cachet, .source, .final-timbres', saufCible: '.source, .pastille.vu' };
var ALLEGER = '#neige, #feux, .aurore { display: none !important } *, ::before, ::after { filter: none !important; backdrop-filter: none !important; }';
var http = require('http'), fs = require('fs'), path = require('path'), chromium = require('playwright').chromium;
var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(__dirname, '..', '..'), DOSSIER = path.basename(path.resolve(__dirname, '..')), CAPTURES = option('captures'), F = option('lent') ? 1 : +(option('vitesse') || VITESSE), MIN = 44;
var TAILLES = String(option('taille') || '390x844d,844x390d,1024x768d,1366x768').split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var echecs = [], faits = 0, base = '', nav;
function ok(v, quoi) { faits++; if (!v) { echecs.push(quoi); console.log('  ✗ ' + String(quoi).slice(0, 400)); } return v; }
// une pastille par son nom français : dans une autre langue, joueurs/langues.js garde ce nom dans data-fr
function nomme(n) { return '.pastille:is([aria-label="' + n + '"], [data-fr="' + n + '"])'; }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', svg: 'image/svg+xml', jpg: 'image/jpeg', png: 'image/png', webp: 'image/webp', woff2: 'font/woff2', mp3: 'audio/mpeg' };
function servir() {
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]); if (p.slice(-1) === '/') p += 'index.html';
      var f = path.join(RACINE, p); if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      fs.readFile(f, function (e, d) { if (e) { r.writeHead(404); r.end(); return; } r.writeHead(200, { 'Content-Type': TYPES[path.extname(f).slice(1)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', function () { base = 'http://127.0.0.1:' + s.address().port; res(s); });
  });
}
// dans la page, avant le jeu : une horloge F fois plus rapide, une voix de théâtre (window.__dit garde ce qui est dit)
function truquer(F) {
  var st = window.setTimeout.bind(window), si = window.setInterval.bind(window), raf = window.requestAnimationFrame.bind(window), pn = performance.now.bind(performance), dn = Date.now, t0 = pn(), d0 = dn();
  if (F !== 1) {
    window.setTimeout = function (f, ms) { return st.apply(null, [f, (ms || 0) / F].concat([].slice.call(arguments, 2))); };
    window.setInterval = function (f, ms) { return si.apply(null, [f, (ms || 0) / F].concat([].slice.call(arguments, 2))); };
    performance.now = function () { return t0 + (pn() - t0) * F; };
    Date.now = function () { return Math.round(d0 + (dn() - d0) * F); };
    var ts = Object.getOwnPropertyDescriptor(Event.prototype, 'timeStamp').get; Object.defineProperty(Event.prototype, 'timeStamp', { get: function () { return t0 + (ts.call(this) - t0) * F; } });
    window.requestAnimationFrame = function (f) { return raf(function (t) { f(t0 + (t - t0) * F); }); };
  }
  // les animations sans fin (halos, balancements) sont figées : elles coûtent cher à peindre et ne changent rien à l'essai
  if (F !== 1) si(function () { document.getAnimations().forEach(function (a) { var t = a.effect && a.effect.getComputedTiming(); if (t && !isFinite(t.endTime) && a.playState === 'running') a.pause(); }); }, 60);
  window.__dit = [];
  var file = [], enCours = null;
  function suite() { if (enCours || !file.length) return; var u = enCours = file.shift(); window.__dit.push(u.text); if (u.onstart) u.onstart({}); st(function () { if (enCours !== u) return; enCours = null; if (u.onend) u.onend({}); (u.ec || []).forEach(function (f) { f({}); }); suite(); }, Math.max(20, u.text.length * 60 / F)); }
  window.SpeechSynthesisUtterance = function (t) { this.text = String(t === undefined ? '' : t); this.lang = ''; this.rate = this.pitch = this.volume = 1; this.addEventListener = function (n, f) { if (n === 'end') (this.ec = this.ec || []).push(f); }; };
  Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { getVoices: function () { return [{ name: 'Robot', lang: 'fr-FR', localService: true, default: true, voiceURI: 'robot' }]; }, speak: function (u) { file.push(u); suite(); }, cancel: function () { file = []; var u = enCours; enCours = null; if (u && u.onerror) u.onerror({ error: 'canceled' }); }, pause: function () {}, resume: function () {}, addEventListener: function () {}, removeEventListener: function () {}, get speaking() { return !!enCours; }, get pending() { return file.length > 0; } } });
}
async function ouvrir(o) {
  o = o || {}; var t = o.taille || [1024, 768, true];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, hasTouch: !!t[2], isMobile: !!t[2], reducedMotion: o.calme ? 'reduce' : 'no-preference' }), page = await ctx.newPage(), err = [];
  page.setDefaultTimeout(15000);
  // la police du site est servie depuis le dépôt : l'essai ne dépend pas du réseau et mesure les vraies largeurs
  await ctx.route(function (u) { return u.origin !== base && u.protocol !== 'data:' && u.protocol !== 'blob:'; }, function (r) {
    if (/fonts\.googleapis/.test(r.request().url())) return r.fulfill({ contentType: 'text/css', body: '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(' + base + '/jeu-3d-ocean/moteur/baloo2-latin.woff2) format("woff2")}' });
    return r.abort();
  });
  page.on('pageerror', function (e) { err.push('erreur : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !/ERR_|Failed to load/.test(m.text())) err.push('console : ' + m.text()); });
  page.on('response', function (r) { if (r.status() >= 400) err.push('fichier manquant : ' + r.url().replace(base, '')); });
  await page.addInitScript(truquer, F);
  if (o.memo) await page.addInitScript(function (m) { if (!sessionStorage.getItem('pose')) { Object.keys(m).forEach(function (k) { localStorage.setItem(k, m[k]); }); sessionStorage.setItem('pose', '1'); } }, o.memo);
  if (o.avant) await page.addInitScript(o.avant, o.arg);
  if (typeof ALLEGER === 'string') await page.addInitScript(function (css) { document.addEventListener('DOMContentLoaded', function () { var s = document.createElement('style'); s.textContent = css; document.head.appendChild(s); }); }, ALLEGER);   // le décor animé, coûteux à peindre sans carte graphique, ne change rien à l'essai
  if (F !== 1) { var cdp = await ctx.newCDPSession(page); await cdp.send('Animation.enable'); await cdp.send('Animation.setPlaybackRate', { playbackRate: F }); }
  await page.goto(base + '/' + DOSSIER + '/index.html' + (o.url || '')); await page.evaluate(function () { return document.fonts.ready.then(function () {}); });
  return { ctx: ctx, page: page, err: err, doigt: !!t[2] };
}
// ce qu'on contrôle à chaque étape, dans la page. R : { fenetre, defile, saufTexte, saufCible } (sélecteurs)
function controle(a) {
  var MIN = a[0], R = a[1], W = innerWidth, H = innerHeight, pb = [], de = document.documentElement;
  function vis(e) { return !!e.getClientRects().length && (!e.checkVisibility || e.checkVisibility({ opacityProperty: true, visibilityProperty: true })); }
  function nom(e) { return (e.id ? '#' + e.id : e.tagName.toLowerCase() + '.' + String(e.getAttribute('class') || '').split(' ').join('.')) + ' « ' + (e.textContent || e.getAttribute('aria-label') || '').trim().replace(/\s+/g, ' ').slice(0, 30) + ' »'; }
  function rouleau(e, axe) { for (var p = e.parentElement; p && p !== document.body && p !== de; p = p.parentElement) { var s = getComputedStyle(p); if (/auto|scroll/.test(axe === 'x' ? s.overflowX : s.overflowY) && (axe === 'x' ? p.scrollWidth > p.clientWidth + 1 : p.scrollHeight > p.clientHeight + 1)) return p; } return null; }
  var pageDefile = R.defile && document.querySelector(R.defile), racine = document.body;
  if (de.scrollWidth > W + 1) pb.push('la page déborde en largeur : ' + de.scrollWidth + ' > ' + W);
  if (de.scrollHeight > H + 1 && !pageDefile && getComputedStyle(document.body).overflowY !== 'hidden' && getComputedStyle(de).overflowY !== 'hidden') pb.push('la page déborde en hauteur : ' + de.scrollHeight + ' > ' + H);
  if (R.fenetre) { var fe = [].slice.call(document.querySelectorAll(R.fenetre)).filter(vis); if (fe.length) racine = fe[fe.length - 1]; }
  function dansVue(e, r) { return r.left >= -2 && r.right <= W + 2 && r.top >= -2 && r.bottom <= H + 2 || (r.left < -2 || r.right > W + 2) && rouleau(e, 'x') || (r.top < -2 || r.bottom > H + 2) && (pageDefile || rouleau(e, 'y')); }
  var cibles = [].slice.call(racine.querySelectorAll('button, a[href], input, select, summary, [role="button"], [role="slider"]')).filter(function (e) { return vis(e) && !(R.saufCible && e.closest(R.saufCible)); }), boites = [];
  cibles.forEach(function (e) {
    var r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, v = document.elementFromPoint(x, y);
    function touche(dx, dy) { var c = document.elementFromPoint(x + dx, y + dy); return !!c && e.contains(c); }
    if ((r.width < MIN - 0.6 && !(touche(-21, 0) && touche(21, 0))) || (r.height < MIN - 0.6 && !(touche(0, -21) && touche(0, 21)))) { if (!e.disabled) pb.push('cible trop petite ' + Math.round(r.width) + 'x' + Math.round(r.height) + ' : ' + nom(e)); }
    if (!(e.getAttribute('aria-label') || e.textContent.trim() || e.title || e.labels && e.labels.length || e.getAttribute('aria-labelledby') || e.getAttribute('aria-hidden') === 'true')) pb.push('bouton sans nom : ' + nom(e));
    if (!dansVue(e, r)) pb.push('cible hors écran : ' + nom(e) + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round));
    else if (v && !e.disabled && !e.contains(v) && !v.contains(e) && getComputedStyle(e).pointerEvents !== 'none' && !(rouleau(e, 'x') || rouleau(e, 'y'))) pb.push('cible recouverte : ' + nom(e) + ' par ' + nom(v).slice(0, 60));
    if (!(R.saufCroise && e.matches(R.saufCroise))) boites.push([e, r]);
  });
  boites.forEach(function (a, i) { boites.slice(i + 1).forEach(function (b) { if (a[0].contains(b[0]) || b[0].contains(a[0])) return; var x = Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left), y = Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top); if (x > 6 && y > 6 && !rouleau(a[0], 'y') && !rouleau(b[0], 'y')) pb.push('deux cibles se chevauchent (' + Math.round(x) + 'x' + Math.round(y) + ') : ' + nom(a[0]) + ' et ' + nom(b[0])); }); });
  var textes = [];
  [].slice.call(racine.querySelectorAll('*')).forEach(function (e) {
    if (/^(SCRIPT|STYLE|TITLE|DESC|OPTION|TEMPLATE)$/i.test(e.tagName) || e.closest('symbol, defs') || !vis(e) || R.saufTexte && e.closest(R.saufTexte)) return;
    if (![].some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.data.trim(); })) return;
    var s = getComputedStyle(e); if (s.clip !== 'auto' || s.clipPath !== 'none') return;
    var g = document.createRange(); g.selectNodeContents(e); var r = e instanceof SVGElement ? e.getBoundingClientRect() : g.getBoundingClientRect(); if (r.width < 2 || r.height < 2) return;
    for (var q = e; q && q !== document.body; q = q.parentElement) { var bq = q.getBoundingClientRect(); if (bq.width < 3 || bq.height < 3) return; }
    if (!dansVue(e, { left: r.left, right: r.right, top: r.top + 3, bottom: r.bottom - 3 })) { pb.push('texte hors écran : ' + nom(e) + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round)); return; }
    var m = Math.max(5, parseFloat(s.fontSize) * 0.4);
    if (s.textOverflow === 'ellipsis' && e.scrollWidth > e.clientWidth + 1) pb.push('texte abrégé : ' + nom(e));
    for (var p = e; p && p !== document.body; p = p.parentElement) {
      if (p instanceof SVGElement && p.tagName !== 'svg') continue;
      var c = getComputedStyle(p), b = p.getBoundingClientRect(); if (/auto|scroll/.test(c.overflowX + c.overflowY) && (p.scrollHeight > p.clientHeight + 1 || p.scrollWidth > p.clientWidth + 1)) break;
      if (c.overflowX !== 'visible' && (r.right > b.right + 2 || r.left < b.left - 2) || c.overflowY !== 'visible' && (r.bottom > b.bottom + m || r.top < b.top - m)) { pb.push('texte coupé : ' + nom(e)); break; }
    }
    var bt = e.closest('button, a, [role="button"]'), z = bt && bt.getBoundingClientRect(); if (z && (r.left < z.left - 3 || r.right > z.right + 3 || r.top < z.top - m || r.bottom > z.bottom + m) && !(R.saufSortie && e.matches(R.saufSortie))) pb.push('texte qui sort de son bouton : ' + nom(e) + ' dans ' + nom(bt));
    if (!(e instanceof SVGElement) && parseFloat(s.fontSize) < 11) pb.push('texte trop petit (' + s.fontSize + ') : ' + nom(e));
    if (e instanceof SVGElement && r.height < 10) pb.push('texte dessiné trop petit (' + r.height.toFixed(1) + ') : ' + nom(e));
    if (!rouleau(e, 'x') && !rouleau(e, 'y')) textes.push([e, r, m]);
  });
  textes.forEach(function (a, i) { textes.slice(i + 1).forEach(function (b) { if (a[0].contains(b[0]) || b[0].contains(a[0])) return; var x = Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left), y = Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top); if (x > 4 && y > Math.max(a[2], b[2]) + 2 && !(R.saufChevauche && (a[0].closest(R.saufChevauche) || b[0].closest(R.saufChevauche)))) pb.push('deux textes se chevauchent : ' + nom(a[0]) + ' et ' + nom(b[0])); }); });
  return pb;
}
async function calmer(S) {   // laisse finir les animations qui ont une fin
  for (var k = 0; k < 40; k++) { if (!await S.page.evaluate(function () { return document.getAnimations().some(function (a) { var t = a.effect && a.effect.getComputedTiming(); return a.playState === 'running' && t && isFinite(t.endTime); }); })) return; await pause(25); }
}
var DEJA = {};
async function verifier(S, ou, regles) {
  await calmer(S); var pb = await S.page.evaluate(controle, [MIN, Object.assign({}, REGLES, regles || {})]); faits++;
  pb.forEach(function (p) { var c = ou.split(' ')[0] + p; if (DEJA[c]) { DEJA[c]++; echecs.push(ou + ' : ' + p); return; } DEJA[c] = 1; ok(false, ou + ' : ' + p); });   // un même défaut n'est écrit qu'une fois par taille
  while (S.err.length) ok(false, ou + ' : ' + S.err.shift());
}
async function photo(S, nom) { if (CAPTURES) await S.page.screenshot({ path: path.join(CAPTURES, nom.replace(/[^a-z0-9]+/gi, '_') + '.png') }); }
async function agir(S, sel, ou, essais) {
  var p = await S.page.evaluate(async function (a) {
    var sel = a[0], e = [].slice.call(document.querySelectorAll(sel)).filter(function (x) { return x.getClientRects().length; })[0]; if (!e) return null;
    var r = e.getBoundingClientRect(); if (r.top < 0 || r.bottom > innerHeight || r.left < 0 || r.right > innerWidth || a[1]) { e.scrollIntoView({ block: 'center', inline: 'center' }); r = e.getBoundingClientRect(); }
    function bouge() { return document.getAnimations().some(function (x) { var t = x.effect && x.effect.getComputedTiming(), c = x.effect && x.effect.target; return x.playState === 'running' && t && isFinite(t.endTime) && c && c.contains(e); }); }
    for (var j = 0; j < 40 && bouge(); j++) await new Promise(function (f) { setTimeout(f, 200); });
    if (!e.isConnected) return null; r = e.getBoundingClientRect();
    for (var k = 0, a; k < 8; k++) { a = r; await new Promise(function (f) { setTimeout(f, 200); }); if (!e.isConnected) return null; r = e.getBoundingClientRect(); if (Math.abs(a.left + a.right - r.left - r.right) + Math.abs(a.top + a.bottom - r.top - r.bottom) < 4) break; }   // un bouton qui arrive : on attend qu'il se pose
    var x = r.left + r.width / 2, y = r.top + r.height / 2, v = document.elementFromPoint(x, y); return { x: x, y: y, libre: !!v && e.contains(v), inactif: !!e.disabled, qui: v ? v.id || String(v.getAttribute('class')) : 'rien' };
  }, [sel, (essais || 0) > 4]);
  if ((!p || !p.libre || p.inactif) && (essais || 0) < 30) { await pause(40); return agir(S, sel, ou, (essais || 0) + 1); }     // ce qui arrive encore
  if (!ok(p, ou + ' : introuvable ' + sel) || !ok(!p.inactif, ou + ' : bouton inactif ' + sel)) return false;
  ok(p.libre, ou + ' : ' + sel + ' est recouvert par ' + p.qui);
  if (S.doigt) await S.page.touchscreen.tap(p.x, p.y); else await S.page.mouse.click(p.x, p.y);
  return true;
}
async function attendre(S, f, arg, ou, ms) { var fin = Date.now() + (ms || 15000); while (Date.now() < fin) { if (await S.page.evaluate(f, arg)) return true; await pause(20); } return ok(false, ou); }
async function enFile(l, n) { var k = 0; async function un() { while (k < l.length) { var f = l[k++]; try { await f(); } catch (e) { ok(false, 'panne du robot : ' + (f.nom || '') + ' ' + e.message.split('\n')[0]); } } } var p = []; for (var i = 0; i < n; i++) p.push(un()); await Promise.all(p); }
// parties : [{ nom, taille, faire(S, ou) }] ; chacune a sa page neuve
async function lancer(parties) {
  var debut = Date.now(), s = await servir(), pt = /^(\d+)\/(\d+)$/.exec(option('partie') || '1/1'); if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  nav = await chromium.launch({ args: LANCEMENT });
  parties = parties.filter(function (p) { return !option('seul') || p.nom.indexOf(option('seul')) >= 0; }).filter(function (_, i) { return i % +pt[2] === +pt[1] - 1; });
  await enFile(parties.map(function (p) { var f = async function () { var S = await ouvrir(p), ou = p.taille[0] + 'x' + p.taille[1] + ' ' + p.nom; try { await p.faire(S, ou); while (S.err.length) ok(false, ou + ' : ' + S.err.shift()); } catch (e) { await photo(S, 'panne ' + ou); throw e; } finally { await S.ctx.close(); } }; f.nom = p.taille[0] + 'x' + p.taille[1] + ' ' + p.nom; return f; }), +(option('fils') || 1));
  await nav.close(); s.close();
  if (!parties.length) ok(false, 'aucune partie ne correspond');
  console.log((echecs.length ? echecs.length + ' problème(s)' : 'Tout va bien') + ' : ' + parties.length + ' parties, ' + faits + ' contrôles, ' + Math.round((Date.now() - debut) / 1000) + ' s'); process.exit(echecs.length ? 1 : 0);
}

/* ───────── le tour du monde ───────── */
function visible(sel) { var e = document.querySelector(sel); return !!e && e.getClientRects().length > 0; }
function dernier(S) { return S.page.evaluate(function () { return window.__dit.slice(-1)[0] || ''; }); }
function etat(S) { return S.page.evaluate(function () { var J = window.__jeu, e = J.etat, q = e.q; return { iq: e.iq, faits: e.faits, occupe: e.occupe, erreurs: e.erreurs, nb: e.questions.length, q: q && { type: q.type, code: q.code, nom: q.type === 'animal' ? q.s.le : q.s ? q.s.pays : '', lieu: J.lieuCible(q) }, mode: document.querySelector('#btn-aide').dataset.mode }; }); }
function pose(S, ou) { return attendre(S, function () { var v = window.__jeu.vue, c = v.lam + ',' + v.phi + ',' + v.zoom, m = window.__pose === c; window.__pose = c; return m; }, null, ou + ' : le globe ne s’arrête pas'); }
async function tournerVers(S, l) { await S.page.evaluate(function (l) { var v = window.__jeu.vue; v.lam = l.lon; v.phi = Math.max(-72, Math.min(72, l.lat)); window.__jeu.forcer(); }, l); await pause(40); }
// touche un lieu du globe, là où il est à l'écran ; un appui perdu (globe encore en mouvement) est refait
async function toucher(S, l, ou) {
  for (var k = 0; k < 6; k++) {
    var a = await etat(S), p = await S.page.evaluate(function (l) { var q = window.__jeu.projeter(l.lat, l.lon), r = document.querySelector('#globe').getBoundingClientRect(); return { x: q.x + r.left, y: q.y + r.top, z: q.z, dedans: q.x > 3 && q.y > 3 && q.x < r.width - 3 && q.y < r.height - 3 }; }, l);
    if (!p.dedans || p.z < 0.05) { await tournerVers(S, l); continue; }
    if (S.doigt) await S.page.touchscreen.tap(p.x, p.y); else await S.page.mouse.click(p.x, p.y);
    for (var j = 0; j < 10; j++) { var b = await etat(S); if (b.occupe || b.erreurs !== a.erreurs || b.iq !== a.iq) return true; await pause(20); }
  }
  return ok(false, ou + ' : le globe ne réagit pas au toucher');
}
var LOIN = { lat: -38, lon: 0 };   // au milieu de l'Atlantique sud : jamais la bonne réponse, sauf pour l'océan Atlantique (on touche alors la France)
async function trouverAnimal(S, g, ou) {
  var bon = nomme(g.q.type === 'maison' ? 'la maison' : g.q.nom), n;
  await pose(S, ou); ok(/Trouve/.test(await dernier(S)), ou + ' : la consigne n’est pas dite'); await verifier(S, ou); await photo(S, ou);
  if (g.iq % 3 !== 2) {       // une erreur : le jeu nomme l'animal touché, puis montre le bon
    var autre = await S.page.evaluate(function (bon) { var r = document.querySelector('#globe').getBoundingClientRect(), l = [].filter.call(document.querySelectorAll('.pastille'), function (b) { var c = b.getBoundingClientRect(); return !b.matches(bon) && b.style.opacity === '1' && document.elementFromPoint(c.left + c.width / 2, c.top + c.height / 2) && b.contains(document.elementFromPoint(c.left + c.width / 2, c.top + c.height / 2)); })[0]; return l && l.getAttribute('aria-label'); }, bon);
    if (autre) { await agir(S, nomme(autre), ou + ' erreur'); await attendre(S, function () { return window.__jeu.etat.erreurs === 1; }, 0, ou + ' : l’erreur n’est pas vue'); ok(/Ça, c'est .* Cherche/.test(await dernier(S)), ou + ' : l’erreur n’est pas expliquée à voix haute'); await verifier(S, ou + ' erreur'); await photo(S, ou + ' erreur'); }
    else await agir(S, '#btn-aide', ou);
  } else await agir(S, '#btn-aide', ou);
  if (!await attendre(S, function (b) { return document.querySelector(b).classList.contains('cible'); }, bon, ou + ' : la réponse n’est pas montrée')) return false;
  await pause(40); await pose(S, ou); await verifier(S, ou + ' montré'); await agir(S, bon, ou); return attendre(S, function () { return window.__jeu.etat.occupe || !window.__jeu.etat.q; }, 0, ou + ' : la bonne réponse est refusée');
}
async function trouverLieu(S, g, ou) {
  var faux = g.q.type === 'ocean' && g.q.code === 'ATL' ? { lat: 46.6, lon: 2.4 } : LOIN, k;
  await pose(S, ou); ok(/Touche|Trouve/.test(await dernier(S)), ou + ' : la consigne n’est pas dite'); await verifier(S, ou); await photo(S, ou);
  if (g.iq % 3 === 0) {       // on demande tous les indices
    for (k = 0; k < 6 && (await etat(S)).mode === 'indice'; k++) { await agir(S, '#btn-aide', ou); await verifier(S, ou + ' indice ' + (k + 1)); } await photo(S, ou + ' indices');
    await agir(S, '#btn-aide', ou); await pause(60); await pose(S, ou); await verifier(S, ou + ' montré'); await photo(S, ou + ' montre');
  } else {
    var fois = g.iq % 3 === 1 ? 1 : 5, montre = false;
    for (k = 0; k < fois && !montre; k++) { await tournerVers(S, faux); if (!await toucher(S, faux, ou + ' erreur')) return false; var mot = await dernier(S); ok(/^(Tu y es presque ! )?Ici, c/.test(mot), ou + ' : l’erreur n’est pas expliquée « ' + mot + ' »'); if (k === 0) { await verifier(S, ou + ' erreur ' + (k + 1)); await photo(S, ou + ' erreur ' + (k + 1)); } for (var j = 0; fois === 5 && k > 0 && j < 15 && !montre; j++) { await pause(25); montre = await S.page.evaluate(function (f) { var v = window.__jeu.vue; return Math.abs(v.lam - f.lon) + Math.abs(v.phi - f.lat) > 0.5; }, faux); } }
    if (fois === 5) { ok(montre, ou + ' : la réponse n’est pas montrée après cinq erreurs'); await pose(S, ou); await verifier(S, ou + ' montré'); await photo(S, ou + ' montre'); } await tournerVers(S, g.q.lieu);
  }
  if (!await toucher(S, g.q.lieu, ou)) return false; g = await etat(S); return ok(g.occupe || g.erreurs === 0, ou + ' : la bonne réponse est refusée « ' + await dernier(S) + ' »');
}
async function voyage(S, age, ou) {
  await verifier(S, ou + ' accueil'); await photo(S, ou + ' accueil'); if (age === 7) await agir(S, '.veh[data-veh="traineau"]', ou);
  await agir(S, '.choix-age[data-age="' + age + '"]', ou); if (age === 4) ok(/bouton rouge/.test(await dernier(S)), ou + ' : on ne dit pas comment partir'); await agir(S, '#btn-partir', ou); await pause(100); await pose(S, ou);
  // le doigt fait vraiment tourner le globe
  var b = await S.page.locator('#globe').boundingBox(), l0 = await S.page.evaluate(function () { return window.__jeu.vue.lam; }), y = b.y + b.height * .5, x = b.x + b.width * .7, k;
  if (S.doigt) { var cdp = await S.ctx.newCDPSession(S.page); await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: x, y: y }] }); for (k = 1; k < 8; k++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: x - k * 12, y: y }] }); await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] }); }
  else { await S.page.mouse.move(x, y); await S.page.mouse.down(); await S.page.mouse.move(x - 84, y, { steps: 7 }); await S.page.mouse.up(); }
  await pause(60); ok(await S.page.evaluate(function (l) { return Math.abs(window.__jeu.vue.lam - l) > 5; }, l0), ou + ' : le globe ne tourne pas sous le doigt');
  if (age === 7) { await agir(S, '#zoom-plus', ou); await agir(S, '#zoom-moins', ou); }
  var nb = (await etat(S)).nb, relu = false;
  for (var i = 0; i < nb; i++) {
    var g = await etat(S), la = ou + ' q' + (i + 1) + ' ' + g.q.type; ok(g.iq === i, la + ' : question inattendue ' + g.iq);
    if (!await (age === 4 ? trouverAnimal : trouverLieu)(S, g, la)) return;
    if (i === nb - 1) break;
    if (g.q.type === 'animal' || g.q.type === 'pays') {
      if (!await attendre(S, visible, '#voile-carte', la + ' : la carte de découverte ne vient pas')) return; await pause(40); await verifier(S, la + ' carte'); await photo(S, la + ' carte'); ok(/Voici|[Ee]n |[Aa]u|Le 13|L'/.test(await dernier(S)), la + ' : le récit n’est pas lu');
      await agir(S, '#carte-ok', la);
    }
    await attendre(S, function (i) { return window.__jeu.etat.iq === i && !window.__jeu.etat.occupe; }, i + 1, la + ' : la question suivante ne vient pas');
    if (!relu && i > nb / 2 && (g.q.type === 'animal' || g.q.type === 'pays')) {
      relu = true; var f = (await etat(S)).faits; await pause(120); await agir(S, '#btn-album', la); await pause(40); await verifier(S, la + ' album'); await photo(S, la + ' album'); await agir(S, '#album-timbres button[data-i="1"]', la); await pause(40); await verifier(S, la + ' relire'); await agir(S, '#carte-ok', la); await agir(S, '#album-fermer', la);
      await S.page.reload(); await agir(S, '.choix-age[data-age="' + age + '"]', la); ok(/Continuer/.test(await S.page.evaluate(function () { return document.getElementById('btn-partir').textContent; })), la + ' : le voyage n’est pas repris après rechargement'); await agir(S, '#btn-partir', la); await pause(100); ok((await etat(S)).faits === f, la + ' : des timbres sont perdus après rechargement'); i = (await etat(S)).iq - 1;
    }
  }
  if (!await attendre(S, visible, '#final', ou + ' : pas de fête à la fin')) return; await attendre(S, function () { return [].every.call(document.querySelectorAll('.final-timbres li'), function (l) { return +getComputedStyle(l).opacity === 1; }); }, 0, ou + ' : des timbres manquent'); await verifier(S, ou + ' final'); await photo(S, ou + ' final'); ok(await S.page.evaluate(visible, '#final-paquet'), ou + ' : pas de paquet de cartes');
  await agir(S, '#final-rejouer', ou); await pause(60); ok(await S.page.evaluate(visible, '#accueil'), ou + ' : on ne revient pas à l’accueil'); ok(await S.page.evaluate(function () { return JSON.stringify(window.__jeu.verifier()); }) === '[]', ou + ' : un lieu mal placé');
}
var parties = [];
[7, 4].forEach(function (a) { TAILLES.forEach(function (t) { parties.push({ nom: a + ' ans', taille: t, faire: function (S, ou) { return voyage(S, a, ou); } }); }); });
['{', '[]', '{"p4":"x","p7":-3,"veh":"fusée"}', '{"p4":99,"p7":2.5}'].forEach(function (m, i) { parties.push({ nom: 'mémoire abîmée ' + (i + 1), taille: TAILLES[0], memo: { 'noel-autour-du-monde': m }, faire: async function (S, ou) { await agir(S, '.choix-age[data-age="' + (i === 1 ? 7 : 4) + '"]', ou); await agir(S, '#btn-partir', ou); await pause(100); await pose(S, ou); await verifier(S, ou); if (i !== 1) await trouverAnimal(S, await etat(S), ou); } }); });
parties.push({ nom: 'mouvement réduit', taille: TAILLES[0], calme: true, faire: async function (S, ou) { await agir(S, '.choix-age[data-age="4"]', ou); await agir(S, '#btn-partir', ou); await pause(100); await trouverAnimal(S, await etat(S), ou); await attendre(S, visible, '#voile-carte', ou + ' : pas de carte'); await verifier(S, ou + ' carte'); } });
lancer(parties);
