#!/usr/bin/env node
// node outils/jouer.js [--partie 1/3] [--seul "4 ans"] [--taille 390x844d,1366x768] [--captures dossier] [--lent] [--vitesse 6]
// Joue vraiment à l'horloge du réveillon dans Chromium (Playwright) : les dix missions des 4 ans et les dix des 7 ans, aux quatre tailles d'écran
// (390x844, 844x390 et 1024x768 au doigt, 1366x768 à la souris). Les aiguilles sont mises à l'heure de trois façons : en touchant le cadran, en
// faisant tourner l'aiguille, avec les flèches. À chaque mission, une ou deux erreurs d'abord (les aides doivent venir et être dites), puis la
// bonne heure, jusqu'à minuit et au paquet de cartes. Le robot lit l'heure demandée sur la carte, comme un enfant, et l'heure affichée sur les aiguilles.
// À chaque étape : aucune erreur JavaScript, cibles d'au moins 44 px, rien hors de l'écran, rien de recouvert, aucun texte coupé, consigne dite.
//   for i in 1 2 3; do node outils/jouer.js --partie $i/3 & done; wait      (pas plus de trois à la fois : la charge fausserait l'essai)
// Lance son propre serveur sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var VITESSE = 8, LANCEMENT = [], REGLES = { saufCroise: '#zone', saufChevauche: 'h1, #scene', saufTexte: '#scene' };
var ALLEGER = '#neige, #feu, #eclats { display: none !important } *, ::before, ::after { filter: none !important; backdrop-filter: none !important; }';
var http = require('http'), fs = require('fs'), path = require('path'), chromium = require('playwright').chromium;
var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(__dirname, '..', '..'), DOSSIER = path.basename(path.resolve(__dirname, '..')), CAPTURES = option('captures'), F = option('lent') ? 1 : +(option('vitesse') || VITESSE), MIN = 44;
var TAILLES = String(option('taille') || '390x844d,844x390d,1024x768d,1366x768').split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var echecs = [], faits = 0, base = '', nav;
function ok(v, quoi) { faits++; if (!v) { echecs.push(quoi); console.log('  ✗ ' + String(quoi).slice(0, 400)); } return v; }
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
  await page.addInitScript(function () { window.PLAN_DIRECT = true; });      // le plan des missions a son robot : joueurs/outils/plan.js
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

/* ───────── l'horloge ───────── */
var JOURNEE = ['reveil', 'petitdej', 'neige', 'midi', 'gouter', 'reveillon', 'dodo', 'perenoel'];
function visible(sel) { var e = document.querySelector(sel); return !!e && e.getClientRects().length > 0; }
function dernier(S) { return S.page.evaluate(function () { return window.__dit.slice(-1)[0] || ''; }); }
function lire(S) { return S.page.evaluate(function () { function deg(id) { return parseFloat(/rotate\(([-\d.]+)/.exec(document.getElementById(id).getAttribute('transform'))[1]); } var b = document.querySelector('#images .badge'); return { t: Math.round(deg('aigH') * 2), m: Math.round(deg('aigM') / 6), type: document.body.dataset.type, badge: b ? b.textContent : '', num: document.querySelector('#num').textContent, titre: document.querySelector('#titre').textContent, consigne: document.querySelector('#consigne').textContent, bravo: document.querySelector('#carte').classList.contains('bravo') }; }); }
async function pose(S, ou) { var a = -1, i; for (i = 0; i < 200; i++) { var e = await lire(S); if (e.t === a) return e; a = e.t; await pause(60); } ok(false, ou + ' : les aiguilles ne s’arrêtent pas'); return e; }
function mod(a, n) { return (a % n + n) % n; }
// l'heure demandée, lue sur la carte (en minutes, sur douze heures)
function demandee(age, e) {
  var b = e.badge.replace(/\u00a0/g, ' '), r; if (age === 4) return +b % 12 * 60;
  if ((r = /^\+ (\d+) minutes/.exec(b))) return mod(e.t + +r[1], 720); if (/^\+ ½/.test(b)) return mod(e.t + 30, 720); if (/^\+ ¼/.test(b)) return mod(e.t + 15, 720);
  if ((r = /^(\d+) h moins (le quart|\d+)$/.exec(b))) return mod(r[1] * 60 - (r[2] === 'le quart' ? 15 : +r[2]), 720);
  if ((r = /^(\d+) h (\d+)$/.exec(b))) return mod(r[1] * 60 + +r[2], 720); return null;
}
async function doigt(S, pts) {
  if (!S.doigt) { await S.page.mouse.move(pts[0].x, pts[0].y); await S.page.mouse.down(); for (var i = 1; i < pts.length; i++) await S.page.mouse.move(pts[i].x, pts[i].y); await S.page.mouse.up(); return; }
  S.cdp = S.cdp || await S.ctx.newCDPSession(S.page); await S.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pts[0]] });
  for (var k = 1; k < pts.length; k++) await S.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [pts[k]] }); await S.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
}
async function mettre(S, age, cible, facon, ou) {
  var c = await S.page.locator('#zone').boundingBox(), R = c.width / 408, ox = c.x + c.width / 2, oy = c.y + c.height / 2;
  function pt(r, deg) { var a = deg * Math.PI / 180; return { x: ox + r * R * Math.sin(a), y: oy - r * R * Math.cos(a) }; }
  for (var essai = 0; essai < 3; essai++) {
    var e = await pose(S, ou), d = mod(cible - e.t + 360, 720) - 360, n, pts, k; if (!d) return true;
    if (facon === 'toucher') { if (age === 4) await doigt(S, [pt(128, cible / 2)]); else if (d % 60) { await doigt(S, [pt(150, cible % 60 * 6)]); e = await pose(S, ou); d = mod(cible - e.t + 360, 720) - 360; } }
    if (facon === 'fleches' && Math.abs(d) <= (age === 4 ? 360 : 40)) { for (n = Math.abs(d) / (age === 4 ? 60 : 5); n > 0; n--) { await agir(S, d > 0 ? '#btnPlus' : '#btnMoins', ou); await pose(S, ou); } }
    else if (facon !== 'toucher' || age === 7 && d) {   // l'aiguille suit le doigt : la rouge à 7 ans (un tour par heure), la verte à 4 ans
      var a0 = age === 4 ? e.t / 2 : e.t % 60 * 6, total = age === 4 ? d / 2 : d * 6; pts = [pt(150, a0)]; n = Math.max(4, Math.ceil(Math.abs(total) / 25)); for (k = 1; k <= n; k++) pts.push(pt(150, a0 + total * k / n)); await doigt(S, pts);
    }
    await pause(60); e = await pose(S, ou); if (e.t === cible) return true; if (e.t % (age === 4 ? 60 : 5)) ok(false, ou + ' : l’aiguille reste entre deux crans');
  }
  return ok(false, ou + ' : impossible de mettre ' + cible + ' (' + facon + '), l’horloge montre ' + e.t);
}
async function sonner(S, juste, age, ou) {   // la cloche ne répond pas tant que les aiguilles glissent encore : comme un enfant, on resonne
  var n = await S.page.evaluate(function () { return window.__dit.length; }), k, r = false;
  for (k = 0; k < 5 && !r; k++) { await agir(S, '#btnCloche', ou); for (var j = 0; j < 40 && !r; j++) { await pause(20); r = await S.page.evaluate(function (n) { return window.__dit.length > n || !document.querySelector('#final').hidden; }, n); } }
  if (!ok(r, ou + ' : la cloche ne répond pas')) return false;
  if (juste) { var e = await S.page.evaluate(function () { return document.querySelector('#aide').hidden; }); return ok(e, ou + ' : la bonne heure est refusée ' + JSON.stringify(await lire(S))); }
  var a = await S.page.evaluate(function () { var x = document.querySelector('#aide'); return x.hidden ? '' : x.textContent; }), dit = await dernier(S); ok(a, ou + ' : l’erreur n’est pas vue');
  return ok(dit.replace(/\s/g, ' ').slice(0, 20) === a.replace(/\s/g, ' ').slice(0, 20), ou + ' : l’aide n’est pas dite « ' + dit + ' »');
}
async function mission(S, age, i, ou) {
  if (!await attendre(S, function (n) { return document.querySelector('#num').textContent === 'Mission ' + n + ' / 10' && !document.querySelector('#carte').classList.contains('bravo'); }, i + 1, ou + ' : la mission ne vient pas')) return false;
  await pause(80); var e = await pose(S, ou), dit = (await dernier(S)).replace(/\s/g, ' '); ok(dit.indexOf(e.consigne.replace(/\s/g, ' ').slice(0, 25)) >= 0, ou + ' : la consigne n’est pas dite « ' + dit + ' »'); await verifier(S, ou + ' début'); await photo(S, ou + ' debut');
  if (e.type === 'ordre') {
    var cles = await S.page.evaluate(function () { return [].map.call(document.querySelectorAll('.tuile'), function (b) { return b.dataset.k; }); }); cles.sort(function (a, b) { return JOURNEE.indexOf(a) - JOURNEE.indexOf(b); });
    for (var k = 0; k < cles.length; k++) {
      if (k < cles.length - 1) { await agir(S, '.tuile[data-k="' + cles[cles.length - 1] + '"]', ou + ' erreur'); await attendre(S, function (c) { return document.querySelector('.tuile[data-k="' + c + '"]').classList.contains('indice'); }, cles[k], ou + ' : la bonne image ne brille pas'); ok(/Pas encore/.test(await dernier(S)), ou + ' : l’erreur n’est pas expliquée'); await verifier(S, ou + ' erreur'); if (!k) await photo(S, ou + ' erreur'); }
      await agir(S, '.tuile[data-k="' + cles[k] + '"]', ou); await attendre(S, function (c) { return document.querySelector('.tuile[data-k="' + c + '"]').disabled; }, cles[k], ou + ' : la bonne image est refusée');
    }
    if (!await attendre(S, function () { return document.querySelector('#carte').classList.contains('bravo'); }, 0, ou + ' : pas de bravo')) return false;
  } else {
    var cible = demandee(age, e), facon = ['fleches', 'toucher', 'tourner'][i % 3]; if (!ok(cible !== null, ou + ' : heure illisible « ' + e.badge + ' »')) return false;
    if (cible !== e.t) { await sonner(S, false, age, ou + ' erreur'); await verifier(S, ou + ' erreur 1'); await photo(S, ou + ' erreur 1'); }
    if (i % 2) { await mettre(S, age, mod(cible + 60, 720), facon, ou + ' à côté'); await sonner(S, false, age, ou + ' erreur 2'); await verifier(S, ou + ' erreur 2'); await photo(S, ou + ' erreur 2'); }
    if (!await mettre(S, age, cible, facon, ou) || !await sonner(S, true, age, ou)) return false;
  }
  if (i < 9) { await pause(40); if ((await lire(S)).bravo) { await verifier(S, ou + ' bravo'); await photo(S, ou + ' bravo'); } } return true;
}
async function journee(S, age, ou) {
  await pause(80); await verifier(S, ou + ' accueil'); await photo(S, ou + ' accueil'); await agir(S, '.age[data-age="' + age + '"]', ou);
  for (var i = 0; i < 10; i++) if (!await mission(S, age, i, ou + ' m' + (i + 1))) return;
  if (!await attendre(S, visible, '#final', ou + ' : minuit ne sonne pas')) return; await pause(100); await verifier(S, ou + ' final'); await photo(S, ou + ' final'); ok(await S.page.evaluate(visible, '#paquet'), ou + ' : pas de paquet de cartes');
  await agir(S, '#rejouer', ou); await pause(100); ok(await S.page.evaluate(visible, '#carte'), ou + ' : on ne peut pas rejouer'); await agir(S, '#maison', ou); await pause(60);
  await S.page.reload(); await pause(80); ok(await S.page.evaluate(visible, '.age[data-age="' + age + '"] .medaille'), ou + ' : la médaille est perdue après rechargement'); await verifier(S, ou + ' médaille');
}
var parties = [];
[7, 4].forEach(function (a) { TAILLES.forEach(function (t) { parties.push({ nom: a + ' ans', taille: t, faire: function (S, ou) { return journee(S, a, ou); } }); }); });
parties.push({ nom: '7 ans, deuxième journée', taille: TAILLES[0], memo: { 'horloge-reveillon-v1': '{"fini":{"4":0,"7":1}}' }, faire: function (S, ou) { return journee(S, 7, ou); } });   // le goûter et les lanternes en minutes
['{', 'null', '{"fini":"x","muet":3}', '{"fini":{"4":-2,"7":"abc"}}'].forEach(function (m, i) { parties.push({ nom: 'mémoire abîmée ' + (i + 1), taille: TAILLES[0], memo: { 'horloge-reveillon-v1': m }, faire: async function (S, ou) { await agir(S, '.age[data-age="4"]', ou); await mission(S, 4, 0, ou); } }); });
parties.push({ nom: 'mouvement réduit', taille: TAILLES[0], calme: true, faire: async function (S, ou) { await agir(S, '.age[data-age="7"]', ou); for (var i = 0; i < 2; i++) await mission(S, 7, i, ou + ' m' + (i + 1)); } });
// tous les tirages possibles : la carte doit toujours pouvoir être lue, et l'heure du départ n'est jamais déjà la bonne
parties.push({ nom: 'vingt départs', taille: [1024, 768, true], faire: async function (S, ou) { for (var k = 0; k < 20; k++) { var a = k % 2 ? 7 : 4; await agir(S, '.age[data-age="' + a + '"]', ou); await pause(150); var e = await pose(S, ou); if (e.type === 'heure') ok(demandee(a, e) !== null && demandee(a, e) !== e.t, ou + ' : départ déjà juste ' + JSON.stringify(e)); await agir(S, '#maison', ou); await pause(40); } } });
lancer(parties);
