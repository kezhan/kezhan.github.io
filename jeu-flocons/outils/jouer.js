#!/usr/bin/env node
// node outils/jouer.js [--partie 1/3] [--seul "4 ans"] [--taille 390x844d,1366x768] [--captures dossier] [--lent] [--vitesse 6]
// Joue vraiment à la fabrique de flocons dans Chromium (Playwright) : les dix miroirs des 4 ans, les dix défis des 7 ans, l'atelier libre
// (tous les outils, tous les pliages, les ciseaux) et la galerie, aux quatre tailles d'écran (390x844, 844x390 et 1024x768 au doigt,
// 1366x768 à la souris). À chaque défi : toutes les mauvaises réponses d'abord, puis la bonne ; la progression est relue après rechargement.
// À chaque étape : aucune erreur JavaScript, cibles d'au moins 44 px, rien hors de l'écran, rien de recouvert, aucun texte coupé.
//   for i in 1 2 3; do node outils/jouer.js --partie $i/3 & done; wait      (pas plus de trois à la fois : la charge fausserait l'essai)
// Lance son propre serveur sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var VITESSE = 8, LANCEMENT = [], REGLES = { fenetre: '#galerie', saufChevauche: '.age, h1' };
var ALLEGER = '#neige, #fete, #decor { display: none !important }';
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
    boites.push([e, r]);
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

/* ───────── la fabrique de flocons ───────── */
function dits(S) { return S.page.evaluate(function () { return window.__dit.length; }); }
function visible(sel) { var e = document.querySelector(sel); return !!e && e.getClientRects().length > 0 && !e.disabled; }
async function parle(S, avant, ou) { ok(await S.page.evaluate(function (n) { return window.__dit.length > n; }, avant), ou); }
async function defi(S, age, i, ou) {
  var zone = age === 4 ? '#miroir-choix .piece' : '#defi-choix .pliage', suivant = age === 4 ? '#miroir-suivant' : '#defi-suivant';
  await pause(60); await verifier(S, ou + ' début'); await photo(S, ou + ' debut');
  var os = await S.page.evaluate(function (z) { return [].map.call(document.querySelectorAll(z), function (b) { return +b.dataset.o; }); }, zone), n;
  ok(os.indexOf(0) >= 0 && os.length >= 2, ou + ' : pas de bonne réponse'); if (age === 4) ok(/morceau/.test(await S.page.evaluate(function () { return window.__dit.slice(-1)[0] || ''; })), ou + ' : la consigne n’est pas dite');
  os = os.filter(function (o) { return o !== 0; }).concat(0);
  for (var o of os) {
    n = await dits(S); await agir(S, zone + '[data-o="' + o + '"]', ou);
    if (o && age === 4) { await attendre(S, function (s) { var b = document.querySelector(s); return b && b.disabled; }, zone + '[data-o="' + o + '"]', ou + ' : le mauvais morceau n’est pas écarté'); await parle(S, n, ou + ' : l’erreur n’est pas expliquée à voix haute'); await verifier(S, ou + ' après erreur ' + o); }
    else if (o) { await attendre(S, visible, '#defi-encore', ou + ' : la mauvaise réponse n’est pas signalée'); await verifier(S, ou + ' erreur ' + o); await photo(S, ou + ' erreur ' + o); await agir(S, '#defi-encore', ou); await pause(60); await verifier(S, ou + ' réessayer'); }
  }
  if (!await attendre(S, visible, suivant, ou + ' : la bonne réponse est refusée')) return false;
  await verifier(S, ou + ' bravo'); await photo(S, ou + ' bravo'); if (age === 4) ok(/Bravo/.test(await S.page.evaluate(function () { return window.__dit.slice(-1)[0] || ''; })), ou + ' : le bravo n’est pas dit');
  await pause(60); await agir(S, suivant, ou); await pause(60); return true;
}
async function serie(S, age, ou) {
  await verifier(S, ou + ' accueil'); await photo(S, ou + ' accueil'); await agir(S, '.age[data-age="' + age + '"]', ou); await pause(60); await verifier(S, ou + ' choix'); await photo(S, ou + ' choix');
  await agir(S, '.boule[aria-label="Défi 1"]', ou);
  for (var i = 0; i < 10; i++) {
    if (!await defi(S, age, i, ou + ' d' + (i + 1))) return;
    if (i === 5) { await S.page.reload(); await agir(S, '.age[data-age="' + age + '"]', ou); await pause(60); ok(await S.page.locator('.boule.fait').count() === 6, ou + ' : la progression est perdue après rechargement'); await verifier(S, ou + ' rechargé'); await photo(S, ou + ' recharge'); await agir(S, '.boule[aria-label="Défi 7"]', ou); }
  }
  ok(await S.page.evaluate(visible, '#hub-paquet'), ou + ' : pas de paquet de cartes à la fin'); await verifier(S, ou + ' tout réussi'); await photo(S, ou + ' fini');
  await agir(S, '.boule[aria-label="Défi 3, réussi"]', ou); await defi(S, age, 2, ou + ' rejoué'); await agir(S, '#btn-retour', ou); await pause(60);
  ok(!await S.page.evaluate(visible, '#hub-paquet'), ou + ' : le paquet est donné deux fois');
}
async function couper(S, pts) {      // un geste sur le papier : la souris, ou un vrai doigt (CDP)
  var b = await S.page.locator('#atelier-scene').boundingBox(), q = pts.map(function (p) { return { x: b.x + b.width * p[0], y: b.y + b.height * p[1] }; }), i;
  if (!S.doigt) { await S.page.mouse.move(q[0].x, q[0].y); await S.page.mouse.down(); for (i = 1; i < q.length; i++) await S.page.mouse.move(q[i].x, q[i].y, { steps: 5 }); await S.page.mouse.up(); return; }
  S.cdp = S.cdp || await S.ctx.newCDPSession(S.page); await S.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [q[0]] });
  for (i = 1; i < q.length; i++) for (var k = 1; k <= 5; k++) await S.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: q[i - 1].x + (q[i].x - q[i - 1].x) * k / 5, y: q[i - 1].y + (q[i].y - q[i - 1].y) * k / 5 }] });
  await S.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
}
async function atelier(S, age, ou) {
  await agir(S, '.age[data-age="' + age + '"]', ou); await pause(60); await agir(S, '#hub-atelier', ou); await pause(60); await verifier(S, ou + ' vide'); await photo(S, ou + ' vide');
  if (age === 4) ok(/déplier/.test(await S.page.evaluate(function () { return window.__dit.slice(-1)[0] || ''; })), ou + ' : la consigne n’est pas dite');
  var plis = [1, 2, 4, 6], outils = await S.page.evaluate(function () { return [].map.call(document.querySelectorAll('.outil'), function (b) { return b.dataset.o; }); }), k, j, coupes;
  for (k = 0; k < 4; k++) {
    var la = ou + ' ' + plis[k] + ' plis'; await agir(S, '.pli[data-n="' + plis[k] + '"]', la); await agir(S, '.teinte:nth-child(' + (k + 1) + ')', la);
    for (j = 0; j < outils.length; j++) { await agir(S, '.outil[data-o="' + outils[j] + '"]', la); await couper(S, outils[j] === 'ciseaux' ? [[.3, .32], [.5, .42], [.75, .3]] : [[.5, [.3, .42, .52, .62, .7, .78][j % 6]]]); await pause(40); }
    ok(await S.page.evaluate(visible, '#at-annuler'), la + ' : rien n’a été découpé'); await agir(S, '#at-annuler', la); await verifier(S, la + ' découpé'); await photo(S, la + ' decoupe');
    await agir(S, '#at-deplier', la); if (!await attendre(S, visible, '#at-garder', la + ' : le flocon ne se déplie pas')) return; await verifier(S, la + ' ouvert'); await photo(S, la + ' ouvert');
    if (k === 0) { await agir(S, '#at-replier', la); await attendre(S, visible, '#at-deplier', la + ' : le flocon ne se replie pas'); await agir(S, '#at-deplier', la); await attendre(S, visible, '#at-garder', la + ' : le flocon ne se redéplie pas'); }
    if (k === 1) { await agir(S, '#at-nouveau', la); await pause(50); ok(!await S.page.evaluate(visible, '#at-annuler'), la + ' : le nouveau papier est déjà découpé'); continue; }
    await agir(S, '#at-garder', la); await attendre(S, visible, '#at-deplier', la + ' : pas de nouveau papier après avoir gardé'); await pause(60);
  }
  await S.page.reload(); await agir(S, '.age[data-age="' + age + '"]', ou); await pause(60); ok(await S.page.textContent('#hub-nb') === '3', ou + ' : les flocons gardés sont perdus après rechargement');
  await agir(S, '#hub-galerie', ou); await pause(60); await verifier(S, ou + ' galerie'); await photo(S, ou + ' galerie'); await agir(S, '#galerie-tri', ou); await verifier(S, ou + ' galerie tri');
  for (k = 0; k < 3; k++) await agir(S, '#galerie-grille .case button', ou); await verifier(S, ou + ' galerie vide'); await photo(S, ou + ' galerie vide'); await agir(S, '#galerie-fermer', ou);
  ok(await S.page.textContent('#hub-nb') === '0', ou + ' : les flocons jetés restent');
}
var parties = [];
TAILLES.forEach(function (t) { [4, 7].forEach(function (a) {
  parties.push({ nom: a + ' ans défis', taille: t, faire: function (S, ou) { return serie(S, a, ou); } });
  parties.push({ nom: a + ' ans atelier', taille: t, faire: function (S, ou) { return atelier(S, a, ou); } });
}); });
parties.push({ nom: 'une seule bonne réponse', taille: [1024, 768, true], faire: async function (S, ou) { (await S.page.evaluate(function () { return window.__flocons.verifier(); })).forEach(function (l) { ok(l.ok, ou + ' : défi ' + l.id + ' ambigu ' + JSON.stringify(l)); }); } });
['{', 'null', '{"fait":7,"flocons":[{"n":6,"cuts":[{"p":["a"]}]}]}', '{"fait":{"4":[0,99,"x"]},"flocons":[{"n":4,"cuts":[{"k":"rond"}]}]}'].forEach(function (m, i) { parties.push({ nom: 'mémoire abîmée ' + (i + 1), taille: TAILLES[0], memo: { 'fabrique-flocons-v1': m }, faire: async function (S, ou) { await agir(S, '.age[data-age="4"]', ou); await pause(60); await verifier(S, ou); await agir(S, '.boule', ou); await pause(60); await defi(S, 4, 0, ou); } }); });
parties.push({ nom: 'mouvement réduit', taille: TAILLES[0], calme: true, faire: async function (S, ou) { await agir(S, '.age[data-age="4"]', ou); await pause(60); await agir(S, '.boule', ou); await pause(60); await defi(S, 4, 0, ou); } });
lancer(parties);
