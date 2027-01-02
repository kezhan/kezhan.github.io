#!/usr/bin/env node
// node outils/jouer.js [--langue fr|en|livre] [--marche 0..5] [--partie 1/3] [--seul "étape 2"] [--taille 390x844d,1366x768] [--captures dossier] [--lent] [--vitesse 6]
// Joue vraiment à l'école des lettres dans Chromium (Playwright) : toutes les pages des six étapes, questions comprises, trait par trait,
// en français, en anglais (en), ou les lettres françaises sur la page en anglais (livre), aux quatre
// tailles d'écran (390x844, 844x390 et 1024x768 au doigt, 1366x768 à la souris), jusqu'au tampon et au paquet de cartes. Au premier modèle de chaque
// page, les fautes d'un enfant d'abord (trait à l'envers, puis parti d'ailleurs, puis levé trop tôt) : le conseil doit venir et être dit. Ensuite le
// prénom, l'entraînement depuis le cahier, le rechargement. (verifier.js, à côté, contrôle le sens des modèles et les navigateurs difficiles.)
// À chaque étape : aucune erreur JavaScript, cibles d'au moins 44 px, rien hors de l'écran, rien de recouvert, aucun texte coupé, modèle dans la feuille.
//   for i in 1 2 3; do node outils/jouer.js --partie $i/3 & done; wait      (pas plus de trois à la fois : la charge fausserait l'essai)
// Lance son propre serveur sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var VITESSE = 8, LANCEMENT = [], REGLES = { saufTexte: '#modele, #tampon, #titre', saufChevauche: '#mimi, #tampon, .fiche *, .age *', saufSortie: '.fiche em' };
var ALLEGER = '#confettis, #eclats { display: none !important } body { background: #c58d55 !important } * { filter: none !important; }';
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

/* ───────── les lettres ───────── */
var DEFILE = { defile: '#fiches, #feuillets, #fin:not([hidden]), #prenom:not([hidden])' };
function etat(S) { return S.page.evaluate(function () { return window.EcoleLettres.etat(); }); }
function dernier(S) { return S.page.evaluate(function () { return (window.__dit.slice(-1)[0] || '').replace(/\s/g, ' '); }); }
async function geste(S, pts) {
  if (!S.doigt) { await S.page.mouse.move(pts[0].x, pts[0].y); await S.page.mouse.down(); await Promise.all(pts.slice(1).map(function (p) { return S.page.mouse.move(p.x, p.y); })); await S.page.mouse.up(); return; }
  S.cdp = S.cdp || await S.ctx.newCDPSession(S.page); await S.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [pts[0]] });
  var envois = []; for (var k = 1; k < pts.length; k++) envois.push(S.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [pts[k]] })); await Promise.all(envois); await S.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
}
// le trait attendu, d'une main un peu tremblante ; mode : envers, ailleurs, court
async function tracer(S, mode, ou) {
  var pts = await S.page.evaluate(function () { return window.EcoleLettres.trait(); }); if (!pts) return false;
  var b = await S.page.locator('#feuille').boundingBox(); ok(pts.every(function (q) { return q.x > b.x + 4 && q.x < b.x + b.width - 4 && q.y > b.y + 4 && q.y < b.y + b.height - 4; }), ou + ' : le modèle sort de la feuille');
  if (mode === 'envers') pts.reverse();
  if (mode === 'ailleurs') pts = pts.map(function (q) { return { x: Math.min(b.x + b.width - 5, q.x + 110), y: Math.min(b.y + b.height - 5, q.y + 80) }; });
  if (mode === 'court') pts = pts.slice(0, Math.ceil(pts.length * 0.55));
  var pas = Math.max(2, Math.round(14 / Math.max(0.5, pts[1] ? Math.hypot(pts[1].x - pts[0].x, pts[1].y - pts[0].y) : 9))), l = [pts[0]]; for (var i = pas; i < pts.length - 1; i += pas) l.push({ x: pts[i].x + (i % 2 ? 1.5 : -1.5), y: pts[i].y + (i % 4 ? 1 : -1) }); l.push(pts[pts.length - 1]);
  await geste(S, l); return true;
}
async function conseil(S, motif, ou) {
  var a = await S.page.evaluate(function () { var c = document.querySelector('#conseil'); return c.hidden ? '' : c.innerText.replace(/\s/g, ' '); });
  if (!ok(LANGUE === 'fr' ? motif.test(a) : a && !(LANGUE === 'en' ? /[éèàç]| le | la / : / le | la /).test(a), ou + ' : conseil attendu ' + motif + ', lu « ' + a + ' »')) return; var d = await dernier(S); function m(x) { return x.replace(/[“”«»\s]/g, ''); } ok(d === a || LANGUE === 'livre' && d.length > 2 && m(a).indexOf(m(d)) >= 0, ou + ' : le conseil n’est pas dit, mais « ' + d + ' »');
}
// la question d'une page d'énigmes : une mauvaise réponse est expliquée et dite, la bonne donne la règle, puis on écrit
async function question(S, fautes, ou) {
  var e = await etat(S); ok(await S.page.evaluate(function () { return window.EcoleLettres.trait() === null; }), ou + ' : la réponse est montrée avant la question'); ok(await S.page.evaluate(function () { return document.querySelectorAll('.tuile').length; }) === e.ordre.length, ou + ' : il manque des réponses');
  async function regle(k) { var v = await S.page.evaluate(function (x) { return window.Langues && Langues.t ? Langues.t(x) : x; }, e.q[k]), l = await S.page.innerText('#qTxt'); function n(x) { return x.replace(/\s+/g, ' ').trim(); } ok(n(l) === n(v), ou + ' : lu « ' + n(l) + ' » au lieu de « ' + n(v) + ' »'); }
  await regle('texte');
  if (fautes) { for (var c of e.ordre.filter(function (x) { return x !== e.q.bon; })) { await agir(S, '.tuile[data-c="' + e.ordre.indexOf(c) + '"]', ou); await pause(40); await conseil(S, /./, ou + ' faute ' + c); await verifier(S, ou + ' aide'); } await photo(S, ou + ' aide'); }
  await agir(S, '.tuile[data-c="' + e.ordre.indexOf(e.q.bon) + '"]', ou); await pause(40); await regle('oui'); await verifier(S, ou + ' règle'); await photo(S, ou + ' règle');
  if (await S.page.isVisible('#qVa')) await agir(S, '#qVa', ou); await attendre(S, function () { return !window.EcoleLettres.etat().question; }, 0, ou + ' : le tracé ne vient pas après la question'); await verifier(S, ou + ' tracé'); await photo(S, ou + ' tracé');
}
async function modele(S, age, fautes, ou) {   // écrit le modèle affiché, de la première à la dernière trace
  if ((await etat(S)).question) await question(S, fautes, ou);
  var e = await etat(S), rang = e.rang, id = e.fiche;
  if (fautes) {
    var n = await S.page.evaluate(function () { return window.EcoleLettres.trait().length; });
    if (n > 8) {
      if (id !== 'g-ronds' && id !== 'M-O' && id !== 'n-0' ) { await tracer(S, 'envers', ou); await conseil(S, /autre sens|point vert|bon chemin|Presque|d’abord/, ou + ' à l’envers'); await verifier(S, ou + ' erreur'); await photo(S, ou + ' erreur'); }
      await tracer(S, 'court', ou); await conseil(S, /Continue/, ou + ' levé trop tôt');
    }
    ok((await etat(S)).ti === 0, ou + ' : une faute a été acceptée'); await agir(S, '#montre', ou); await pause(60); await agir(S, '#redire', ou); await agir(S, '#efface', ou); await pause(30);
    await tracer(S, 'ailleurs', ou); await conseil(S, /point vert|d’abord|Presque|petit point/, ou + ' ailleurs'); ok((await etat(S)).ti === 0, ou + ' : un trait parti d’ailleurs est accepté');
  }
  for (var k = 0; k < 40; k++) { e = await etat(S); if (e.fini || e.ecran !== 'ecrire') break; await tracer(S, '', ou); }
  return ok((await etat(S)).fini, ou + ' : « ' + id + ' » n’est pas accepté (' + JSON.stringify(e) + ')') && rang;
}
async function page(S, age, i, ou) {
  await agir(S, '.fiche[data-i="' + i + '"]', ou);
  if (await S.page.isVisible('#prenom')) {
    ok(/appelles-tu|your name/.test(await dernier(S)), ou + ' : la question du prénom n’est pas dite'); ok(await S.page.isDisabled('#prenomOk'), ou + ' : prénom vide accepté'); await verifier(S, ou + ' clavier', DEFILE); await photo(S, ou + ' clavier');
    for (var c of ['Z', 'O', 'L', 'eff', 'É', '-', 'Ç', 'Ï']) await agir(S, '.touche[data-c="' + c + '"]', ou); ok(await S.page.evaluate(function () { return document.querySelector('#prenomLu').textContent; }) === 'ZOÉ-ÇÏ', ou + ' : prénom mal écrit'); await verifier(S, ou + ' prénom', DEFILE); await agir(S, '#prenomOk', ou);
  }
  await pause(30); var total = (await etat(S)).total; ok(total >= (age ? 3 : 2), ou + ' : page presque vide');
  if (!age && !(await etat(S)).question) ok(/coccinelle avec ton doigt|ladybird with your finger/.test(await dernier(S)), ou + ' : la consigne n’est pas dite');
  for (var f = 0; f < total; f++) {
    if (!await attendre(S, function (r) { var e = window.EcoleLettres.etat(); return e.ecran === 'ecrire' && e.rang === r && !e.fini; }, f, ou + ' : le modèle ' + (f + 1) + ' ne vient pas')) return false;
    var nom = ou + ' ' + (f + 1); await verifier(S, nom); await photo(S, nom); if (await modele(S, age, !f, nom) === false) return false; ok(await S.page.locator('#etoiles .ok').count() >= 1, nom + ' : aucune étoile');
    if (!f) { await verifier(S, nom + ' bravo'); await photo(S, nom + ' bravo'); }
    if (await S.page.isEnabled('#suivant')) await S.page.evaluate(function () { var b = document.querySelector('#suivant'); if (!b.disabled) b.click(); });
  }
  if (!await attendre(S, function () { return document.querySelector('#fin').classList.contains('suiteVue') && window.EcoleLettres.etat().ecran === 'fin'; }, 0, ou + ' : la page ne finit pas', 20000)) return false;
  await pause(120); ok(/Bravo|Well done/.test(await dernier(S)), ou + ' : le bravo n’est pas dit'); ok(await S.page.isVisible('#cadeau') || await S.page.isVisible('#range'), ou + ' : ni cadeau ni cahier annoncé'); if (!i) ok(await S.page.isVisible('#cadeau'), ou + ' : pas de paquet de cartes');
  await verifier(S, ou + ' fin', DEFILE); await photo(S, ou + ' fin'); await agir(S, '#pageSuivante', ou); return true;
}
async function porte(S, marche, ou) { await agir(S, '.age[data-age="' + (marche ? 7 : 4) + '"]', ou); await pause(60); await agir(S, '.marche[data-m="' + marche + '"]', ou); await pause(40); var e = await etat(S); ok(e.marche === marche && e.anglais === (LANGUE === 'en'), ou + ' : mauvaise étape ou mauvaise langue ' + JSON.stringify([e.marche, e.anglais])); }
function enHaut(S) { return S.page.evaluate(function () { window.scrollTo(0, 0); }); }      // la liste s'ouvre déjà descendue jusqu'à la page « à toi »
async function classe(S, age, reste, ou) {
  await pause(60); await verifier(S, ou + ' accueil'); await photo(S, ou + ' accueil'); await porte(S, age, ou); await pause(60); await enHaut(S); await verifier(S, ou + ' pages', DEFILE); await photo(S, ou + ' pages');
  if (!reste) { await agir(S, '#versCahier', ou); await verifier(S, ou + ' cahier vide', DEFILE); await photo(S, ou + ' cahier vide'); await agir(S, '#maison', ou); }
  var n = await S.page.locator('.fiche').count(), faites = 0; for (var i = reste; i < n; i += 2) { if (!await page(S, age, i, ou + ' p' + (i + 1))) return; faites++; }
  var mf = await S.page.evaluate(function () { return { attendu: window.EcoleLettres.pages().every(function (p) { return p.prenom || p.s === '3' || window.EcoleLettres.garde().pages[p.s][p.id]; }), vu: !!document.querySelector('.marche.ici.faite') }; }); ok(mf.attendu === mf.vu, ou + ' : étape réussie mal montrée');
  await S.page.reload(); await porte(S, age, ou); await pause(40); ok(await S.page.locator('.fiche .fait').count() === faites, ou + ' : des pages finies sont perdues après rechargement'); await enHaut(S); await verifier(S, ou + ' pages cochées', DEFILE); await photo(S, ou + ' cochees');
  await agir(S, '#versCahier', ou); await pause(40); await verifier(S, ou + ' cahier', DEFILE); await photo(S, ou + ' cahier'); await agir(S, '.case.ecrit', ou); await pause(40); await modele(S, age, false, ou + ' entraînement'); await attendre(S, function () { return window.EcoleLettres.etat().ecran === 'cahier'; }, 0, ou + ' : l’entraînement ne revient pas au cahier');
}
var parties = [], LANGUE = option('langue') || 'fr', MEMO = LANGUE === 'fr' ? null : { 'joueurs-langue': '{"l":"en"}', 'ecole-des-lettres': LANGUE === 'livre' ? '{"cahier":{},"livre":"fr"}' : '{}' };
[0, 1, 2, 3, 4, 5].filter(function (m) { return option('marche') === null || +option('marche') === m; }).forEach(function (a) { TAILLES.forEach(function (t) { [0, 1].forEach(function (r) { parties.push({ nom: 'étape ' + a + ' ' + 'ab'[r], taille: t, memo: MEMO, faire: function (S, ou) { return classe(S, a, r, ou); } }); }); }); });
if (LANGUE === 'fr' && option('marche') === null) ['{', 'null', '[]', '{"cahier":7}', '{"cahier":{"4":{"M-I":{"t":5},"g-pluie":null,"n-0":{"t":[3]}}},"pages":{"4":"x"},"prenom":["A"]}'].forEach(function (m, i) { parties.push({ nom: 'mémoire abîmée ' + (i + 1), taille: TAILLES[0], memo: { 'ecole-des-lettres': m }, faire: async function (S, ou) { await agir(S, '.age[data-age="4"]', ou); await agir(S, '#versCahier', ou); await pause(40); await agir(S, '.case', ou); await pause(40); await modele(S, 0, false, ou); } }); });
if (LANGUE === 'fr' && option('marche') === null) parties.push({ nom: 'mouvement réduit', taille: TAILLES[0], calme: true, faire: async function (S, ou) { await agir(S, '.age[data-age="4"]', ou); await page(S, 0, 7, ou); } });
lancer(parties);
