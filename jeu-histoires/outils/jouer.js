#!/usr/bin/env node
// node outils/jouer.js [--partie 1/3] [--seul "4 ans"] [--taille 390x844d,1366x768] [--captures dossier] [--lent] [--vitesse 6]
// Joue vraiment à la fabrique d'histoires dans Chromium (Playwright) : les six livres des 4 ans et les six des 7 ans, étape par étape, aux quatre
// tailles d'écran (390x844, 844x390 et 1024x768 au doigt, 1366x768 à la souris). À chaque question, une mauvaise réponse d'abord (l'explication
// doit venir, et être dite à 4 ans), puis la bonne, jusqu'aux étoiles et aux paquets de cartes. Puis l'atelier : inventer, garder, relire, effacer.
// (verifier.js, à côté, contrôle les textes et les accords de toutes les histoires inventées.)
// À chaque étape : aucune erreur JavaScript, cibles d'au moins 44 px, rien hors de l'écran, rien de recouvert, aucun texte coupé.
//   for i in 1 2 3; do node outils/jouer.js --partie $i/3 & done; wait      (pas plus de trois à la fois : la charge fausserait l'essai)
// Lance son propre serveur sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var VITESSE = 12, LANCEMENT = [], REGLES = { saufCroise: '.effacer', fenetre: '.voile:not([hidden])', saufChevauche: 'h1, h1 *' };
var ALLEGER = '#fete, .astres { display: none !important } *, ::before, ::after { filter: none !important; backdrop-filter: none !important; }';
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

/* ───────── les histoires ───────── */
function net(t) { return String(t).replace(/\s+/g, ' ').replace(/['’]/g, '’').trim(); }
function dernier(S) { return S.page.evaluate(function () { return window.__dit.slice(-1)[0] || ''; }).then(net); }
function consigne(S) { return S.page.evaluate(function () { return document.querySelector('#consigne-txt').textContent; }).then(net); }     // lu dans la page : Playwright verrait la langue affichée
function pas(S) { return S.page.evaluate(function () { var p = [].slice.call(document.querySelectorAll('.points i')); return document.querySelector('#fin').hidden ? p.findIndex(function (i) { return i.className === 'ici'; }) : 99; }); }
// ce que l'enfant comprend de l'écran : quel bouton est juste, d'après l'histoire
function juste(S, age, id) {
  return S.page.evaluate(function (a) {
    var H = window.Histoires, D = window.Dessins, h = H.LIVRES[a[0]].find(function (x) { return x.id === a[1]; }), n = function (t) { return String(t).replace(/\s+/g, ' ').replace(/['’]/g, '’').trim(); };
    var sc = document.querySelector('#scene'), t = n(document.querySelector('#consigne-txt').textContent), o = [].slice.call(sc.querySelectorAll('.option')), txt = o.map(function (b) { return n(b.textContent); });
    function dessin(s) { var d = document.createElement('div'); d.innerHTML = D.scene(s); return d.textContent + d.querySelectorAll('*').length; }
    function image(b) { var s = b.querySelector('svg'); return s.outerHTML; }
    function net2(s) { var d = document.createElement('div'); d.innerHTML = D.scene(s); return d.querySelector('svg').outerHTML; }
    var q, k, i;
    if (sc.classList.contains('q-liaison')) { var trous = h.liaison.match(/\{[^}]+\}/g).map(function (x) { return x.slice(1, -1).split('|')[0]; }), fait = sc.querySelectorAll('.trou.plein').length; return txt.indexOf(n(trous[fait])); }
    if (sc.classList.contains('q-preuves')) { q = h.preuves.find(function (x) { return n(x.q) === t; }); return txt.findIndex(function (x) { return x.indexOf(n(q.r[0])) >= 0; }); }
    if (sc.classList.contains('q-mots')) { q = h.mots.find(function (x) { return t.indexOf('« ' + n(x[0]) + ' »') >= 0; }); return txt.indexOf(n(q[2])); }
    if (sc.classList.contains('q-pensees')) { q = h.pensees.find(function (x) { return n(sc.parentNode.textContent + document.querySelector('#consigne').textContent).indexOf(n(x.t)) >= 0; }); return txt.indexOf(n(H.PERSOS[q.bon].nom)); }
    if (sc.classList.contains('q-resume')) return txt.indexOf(n(h.resume[0]));
    if (sc.classList.contains('q-ponct')) { q = n(sc.querySelector('.papier').textContent); var p = h.ponct.find(function (x) { return n(x.qui) === q; }); return txt.findIndex(function (x) { return x.slice(-1) === p.bon; }); }
    if (sc.classList.contains('q-parties')) { q = n(sc.querySelector('.papier').textContent); i = h.pages.findIndex(function (x) { return n(x.t.replace(/\n/g, '')) === q || n(x.t).replace(/ /g, '') === q.replace(/ /g, ''); }); return txt.indexOf(i === 0 ? 'Début' : i === 3 ? 'Fin' : 'Milieu'); }
    if (sc.classList.contains('q-vf')) { q = n(sc.querySelector('.papier').textContent); return txt.indexOf(h.vf.find(function (x) { return n(x[0]) === q; })[1] ? 'Vrai' : 'Faux'); }
    if (sc.classList.contains('q-titre')) return txt.indexOf(n(h.titre));
    if (sc.classList.contains('q-persos')) return txt.indexOf(n(H.PERSOS[h.qui.bon].nom));
    if (sc.classList.contains('q-visages')) return txt.indexOf(n(H.HUMEURS[h.emotion.bon].mot[H.PERSOS[h.emotion.qui].g === 'f' ? 1 : 0]));
    if (sc.classList.contains('q-images')) { var images = /ne va pas avec/.test(t) ? net2(h.intrus) : net2(h.pages[h.pages.length - 1].s); return o.findIndex(function (b) { return image(b) === images; }); }
    q = h.questions && h.questions.find(function (x) { return n(x.q) === t; }); return q ? txt.indexOf(n(q.r[0])) : -1;
  }, [String(age), id]);
}
async function choisir(S, age, id, erreur, ou) {     // une question à choix
  await attendre(S, function () { return document.querySelectorAll('.option:not([disabled])').length > 1; }, 0, ou + ' : pas de choix');
  var t = await consigne(S), k = await juste(S, age, id); if (!ok(k >= 0, ou + ' : je ne trouve pas la bonne réponse à « ' + t + ' »')) return false;
  if (age === 4) ok(await dernier(S) === t, ou + ' : la question n’est pas dite « ' + await dernier(S) + ' »');
  await verifier(S, ou); await photo(S, ou);
  if (erreur) {
    var n = await S.page.locator('.option').count(), faux = (k + 1) % n; await agir(S, '.option:nth-of-type(' + (faux + 1) + ')', ou); await pause(30);
    var a = await consigne(S); ok(a !== t && await S.page.isDisabled('.option:nth-of-type(' + (faux + 1) + ')'), ou + ' : l’erreur n’est pas expliquée'); if (age === 4) ok(await dernier(S) === a, ou + ' : l’explication n’est pas dite'); await verifier(S, ou + ' erreur'); await photo(S, ou + ' erreur');
  }

  await S.page.evaluate(function (k) { document.querySelectorAll('.option').forEach(function (b, i) { b.toggleAttribute('data-choisi', i === k); }); }, k);
  return agir(S, '.option[data-choisi]', ou);
}
async function lire(S, ou, parle) {     // tourne une page ; rend faux à la dernière
  var fin = await S.page.evaluate(function () { return !/La suite/.test(document.querySelector('#l-apres').textContent); }); await pause(60); await verifier(S, ou); await photo(S, ou);
  if (parle) { await attendre(S, function () { var t = document.querySelector('.texte-page').textContent.replace(/[^a-zà-ÿ]/gi, '').slice(-20), d = (window.__dit.slice(-1)[0] || '').replace(/ Touche le gros bouton pour tourner la page\.$/, '').replace(/[^a-zà-ÿ]/gi, ''); return d.slice(-20) === t; }, 0, ou + ' : la page n’est pas lue à voix haute', 4000); }
  await agir(S, '#l-apres', ou); return !fin;
}
async function ranger(S, erreur, ou) {     // les cartes dans l'ordre ; deux fautes d'abord : la première carte doit se ranger toute seule
  await verifier(S, ou); await photo(S, ou); var n = await S.page.locator('.case').count(), t = await consigne(S);
  for (var e = 0; e < (erreur ? 2 : 0); e++) {
    var libres = await S.page.evaluate(function () { return [].slice.call(document.querySelectorAll('.case')).filter(function (c) { return !c.querySelector('.carte-o'); }).map(function (c) { return +c.dataset.k; }); });
    for (var i = 0; i < libres.length; i++) await agir(S, '.reserve .carte-o[data-v="' + libres[(i + 1) % libres.length] + '"]', ou + ' erreur');
    await attendre(S, function (t) { var c = document.querySelector('#consigne-txt').textContent.replace(/\s+/g, ' '); return !document.querySelector('.carte-o.faux') && document.querySelectorAll('.reserve .carte-o').length && c !== t; }, t, ou + ' : l’erreur n’est pas expliquée'); t = await S.page.evaluate(function () { return document.querySelector('#consigne-txt').textContent.replace(/\s+/g, ' '); }); await verifier(S, ou + ' erreur ' + (e + 1)); await photo(S, ou + ' erreur ' + (e + 1));
  }
  if (erreur) ok(await S.page.locator('.case[data-k="0"] .carte-o.juste').count() === 1, ou + ' : pas de coup de pouce après deux erreurs');
  // la première carte qui reste est glissée, les autres sont touchées
  var reste = await S.page.evaluate(function () { return [].slice.call(document.querySelectorAll('.case')).filter(function (c) { return !c.querySelector('.carte-o'); }).map(function (c) { return +c.dataset.k; }); });
  for (var k = 0; k < reste.length; k++) {
    if (!k && !S.doigt) { var a = await S.page.locator('.reserve .carte-o[data-v="' + reste[k] + '"]').boundingBox(), b = await S.page.locator('.case[data-k="' + reste[k] + '"]').boundingBox(); await S.page.mouse.move(a.x + a.width / 2, a.y + a.height / 2); await S.page.mouse.down(); await S.page.mouse.move(b.x + b.width / 2, b.y + b.height / 2, { steps: 5 }); await S.page.mouse.up(); await pause(30); if (await S.page.locator('.case[data-k="' + reste[k] + '"] .carte-o').count()) continue; ok(false, ou + ' : la carte ne se glisse pas'); }
    await agir(S, '.reserve .carte-o[data-v="' + reste[k] + '"]', ou);
  }
  return attendre(S, function () { return document.querySelectorAll('.case .carte-o.juste').length === document.querySelectorAll('.case').length; }, 0, ou + ' : le bon ordre est refusé');
}
async function livre(S, age, i, ou) {
  var id = await S.page.evaluate(function (a) { return window.Histoires.LIVRES[a[0]][a[1]].id; }, [age, i]), n = age === 4 ? 5 : 8, faute = i % 2 === 0;
  for (var e = 0; e < n; e++) {
    if (!await attendre(S, function (e) { return [].findIndex.call(document.querySelectorAll('.points i'), function (x) { return x.className === 'ici'; }) === e; }, e, ou + ' : l’étape ' + (e + 1) + ' ne vient pas')) return false;
    var la = ou + ' e' + (e + 1);
    if (e === 0) { for (var p = 1; p < 9; p++) { if (await S.page.locator('.option').count()) { await choisir(S, age, id, true, la + ' devine'); await attendre(S, function () { return document.querySelector('#l-apres'); }, 0, la + ' : la fin ne vient pas'); } if (!await lire(S, la + ' page ' + p, age === 4)) break; } continue; }
    if (await S.page.locator('.case').count()) { if (!await ranger(S, faute, la)) return false; }
    else {
      if (age !== 4 && e === 1) { await agir(S, '#btn-relire', la); await pause(30); await verifier(S, la + ' relire', { defile: '.feuille' }); await photo(S, la + ' relire'); await agir(S, '#fermer-relire', la); }
      for (var q = 0; q < 9; q++) {
        var avant = await S.page.evaluate(function () { return document.querySelector('#scene').textContent + document.querySelector('.sous-pas')?.textContent; }); if (!await choisir(S, age, id, q === 0 && (faute || e > 3), la + ' q' + (q + 1))) return false;
        await attendre(S, function (a) { var ici = [].findIndex.call(document.querySelectorAll('.points i'), function (x) { return x.className === 'ici'; }); return !document.querySelector('#fin').hidden || ici !== a[0] || document.querySelectorAll('.option:not([disabled])').length > 1 && document.querySelector('#scene').textContent + document.querySelector('.sous-pas')?.textContent !== a[1]; }, [e, avant], la + ' : la suite ne vient pas');
        if (await pas(S) !== e) break;
      }
    }
  }
  if (!await attendre(S, function () { return !document.querySelector('#fin').hidden; }, 0, ou + ' : pas de fête')) return false; await pause(150); await verifier(S, ou + ' fin', { defile: '.fin-carte' }); await photo(S, ou + ' fin'); ok(/Bravo|talent/.test(await dernier(S)), ou + ' : le bravo n’est pas dit');
  ok(await S.page.locator('#fin .etoiles .pleine').count() >= 1, ou + ' : aucune étoile'); return true;
}
async function entrer(S, age, ou) { await agir(S, '.age[data-age="' + (age === 9 ? 7 : age) + '"]', ou); if (age === 9) { await pause(60); await agir(S, '#plusDifficile', ou); } }
async function album(S, age, ou) {
  await pause(80); await verifier(S, ou + ' accueil'); await photo(S, ou + ' accueil'); await entrer(S, age, ou); await pause(40); await verifier(S, ou + ' rayon'); await photo(S, ou + ' rayon'); if (age === 4) ok(/Choisis/.test(await dernier(S)), ou + ' : la consigne n’est pas dite');
  await agir(S, '.livre[data-id]', ou);
  for (var i = 0; i < 6; i++) {
    if (!await livre(S, age, i, ou + ' l' + (i + 1))) return; ok(await S.page.locator('#fin .paquet').count() === (i === 2 || i === 5 ? 1 : 0), ou + ' l' + (i + 1) + ' : paquet de cartes inattendu ou absent');
    if (i === 3) { await S.page.reload(); await entrer(S, age, ou); ok(await S.page.locator('.livre.lu').count() === 4, ou + ' : des livres lus sont oubliés après rechargement'); await agir(S, '.livre.prochaine', ou); } else await agir(S, '#fin-suite', ou);
  }
  ok(await S.page.isVisible('.sc-atelier'), ou + ' : l’atelier ne s’ouvre pas à la fin'); await agir(S, '#btn-rayon', ou); await pause(40); await verifier(S, ou + ' rayon plein'); await photo(S, ou + ' rayon plein');
}
async function atelier(S, age, ou) {
  await agir(S, '.age[data-age="' + age + '"]', ou); await agir(S, '#tuile-biblio', ou); await pause(40); await verifier(S, ou + ' vide'); await photo(S, ou + ' vide'); await agir(S, '#b-inventer', ou);
  var tas = age === 4 ? 4 : 5;
  for (var h = 0; h < 6; h++) {      // six histoires : toutes les cartes sont prises au moins une fois
    for (var c = 0; c < tas; c++) {
      if (!await attendre(S, function (c) { var m = document.querySelector('.mini-carte.ici'); return m && +m.dataset.j === c && !document.querySelector('.carte-a[disabled]'); }, c, ou + ' : la carte ' + (c + 1) + ' ne vient pas')) return;
      if (h < 1) { await verifier(S, ou + ' tas ' + (c + 1)); await photo(S, ou + ' tas ' + (c + 1)); } if (age === 4) ok((await dernier(S)).indexOf(await consigne(S)) >= 0, ou + ' : le choix n’est pas dit');
      if (h === 1 && c === 2) { await agir(S, '.mini-carte[data-j="0"]', ou); await agir(S, '.carte-a:nth-child(4)', ou); await attendre(S, function () { return document.querySelector('.mini-carte.ici').dataset.j === '2' && !document.querySelector('.carte-a[disabled]'); }, 0, ou + ' : changer de carte se perd'); }
      await agir(S, '.carte-a:nth-child(' + (h + 1) + ')', ou);
    }
    if (!await attendre(S, function () { return document.querySelector('#l-apres'); }, 0, ou + ' : l’histoire ne vient pas')) return;
    for (var p = 1; p < 6; p++) if (!await lire(S, ou + ' h' + (h + 1) + ' page ' + p, true)) break;
    await attendre(S, function () { return !document.querySelector('#fin').hidden; }, 0, ou + ' : pas de fin'); await pause(120); if (!h) { await verifier(S, ou + ' garder', { defile: '.fin-carte' }); await photo(S, ou + ' garder'); }
    await agir(S, '#fin-garder', ou); ok(/rangée/.test(await S.page.evaluate(function () { return document.querySelector('#fin-mot').textContent; })), ou + ' : histoire non gardée'); await agir(S, '#fin-encore', ou);
  }
  await S.page.reload(); await agir(S, '.age[data-age="' + age + '"]', ou); await agir(S, '#tuile-biblio', ou); await pause(40); ok(await S.page.locator('.garde').count() === 6, ou + ' : des histoires gardées sont perdues'); await verifier(S, ou + ' bibliothèque', { defile: '.biblio' }); await photo(S, ou + ' biblio');
  await agir(S, '.garde:nth-child(2) .ouvrir', ou); for (var r = 1; r < 6; r++) if (!await lire(S, ou + ' relue ' + r, true)) break;
  await agir(S, '.garde:nth-child(1) .effacer', ou); await pause(40); await verifier(S, ou + ' effacer', { defile: '.biblio' }); await photo(S, ou + ' effacer'); ok(await S.page.locator('.garde').count() === 6, ou + ' : effacée sans confirmation'); await agir(S, '.garde:nth-child(1) .effacer', ou); await pause(40); ok(await S.page.locator('.garde').count() === 5, ou + ' : histoire non effacée');
}
var parties = [];
[7, 4].forEach(function (a) { TAILLES.forEach(function (t) { parties.push({ nom: a + ' ans livres', taille: t, faire: function (S, ou) { return album(S, a, ou); } }); }); });
TAILLES.forEach(function (t) { parties.push({ nom: '9 ans livres', taille: t, memo: { 'jeu-histoires-v1': '{"fait":{"7":{"piquenique":3,"parapluie":3,"grince":3,"soupe":3,"cle":3,"etoiles":3}}}' }, faire: function (S, ou) { return album(S, 9, ou); } }); });
[4, 7].forEach(function (a) { TAILLES.forEach(function (t) { parties.push({ nom: a + ' ans atelier', taille: t, faire: function (S, ou) { return atelier(S, a, ou); } }); }); });
['{', 'null', '{"fait":{"4":null,"7":5},"biblio":7}', '{"fait":{"4":{"gateau":"x"}},"biblio":[null,3,{"age":"4","h":"robot"}]}'].forEach(function (m, i) { parties.push({ nom: 'mémoire abîmée ' + (i + 1), taille: TAILLES[0], memo: { 'jeu-histoires-v1': m }, faire: async function (S, ou) { await agir(S, '.age[data-age="7"]', ou); await agir(S, '#btn-rayon', ou); await agir(S, '.age[data-age="4"]', ou); await agir(S, '.livre[data-id]', ou); await livre(S, 4, 0, ou); } }); });
parties.push({ nom: 'mouvement réduit', taille: TAILLES[0], calme: true, faire: async function (S, ou) { await agir(S, '.age[data-age="4"]', ou); await agir(S, '.livre[data-id]', ou); await livre(S, 4, 0, ou); } });
lancer(parties);
