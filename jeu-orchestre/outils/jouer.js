#!/usr/bin/env node
// node outils/jouer.js [--partie 1/3] [--seul "4 ans"] [--taille 390x844d,1366x768] [--captures dossier] [--lent] [--vitesse 6]
// Joue vraiment à l'orchestre des lutins dans Chromium (Playwright) : les six jeux, leurs trois niveaux et toutes leurs manches, avec des erreurs
// volontaires (jusqu'à trois de suite, pour voir les indices) puis la bonne réponse, le grand concert et tous ses airs, et l'atelier, pour les deux
// âges, aux quatre tailles d'écran (390x844, 844x390 et 1024x768 au doigt, 1366x768 à la souris). La progression et les chansons sont relues
// après rechargement. À chaque étape : aucune erreur JavaScript, cibles d'au moins 44 px, rien hors de l'écran, rien de recouvert, aucun texte coupé.
//   for i in 1 2 3; do node outils/jouer.js --partie $i/3 & done; wait      (pas plus de trois à la fois : la charge fausserait l'essai)
// Le son lui-même n'est pas écouté : le robot lit la question dans window.orchestre. Lance son propre serveur. Code de sortie 1 au moindre échec.
'use strict';
var VITESSE = 16, LANCEMENT = ['--autoplay-policy=no-user-gesture-required'], REGLES = { fenetre: '#cheer', saufChevauche: '.boule, h1', saufCible: '.elves.hide' };
// à 7 ans l'atelier a neuf lignes : sur un téléphone couché elles font 36 px de haut (mais 90 de large) ; sur tous les téléphones les têtes de ligne ne font que rejouer la note
var ALLEGER = '#fx, #bg { display: none !important } *, ::before, ::after { filter: none !important; }';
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

/* ───────── l'orchestre ───────── */
var JEUX = { 4: ['qui', 'haut', 'suite'], 7: ['melodie', 'rythme', 'sens'] };
function etat(S) { return S.page.evaluate(function () { var G = window.orchestre.jeu; return G && { id: G.id, niveau: G.level, manche: G.round, phase: G.phase, err: G.err, k: G.k, q: G.q }; }); }
function visible(sel) { var e = document.querySelector(sel); return !!e && e.getClientRects().length > 0; }
function dernier(S) { return S.page.evaluate(function () { return window.__dit.slice(-1)[0] || ''; }); }
function aToi(S, ou) { return attendre(S, function () { var G = window.orchestre.jeu; return G && G.phase === 'input'; }, null, ou + ' : le tour de l’enfant ne vient pas'); }
// tape le rythme sur le vrai tambour, à l'heure exacte (la page elle-même tient l'horloge)
function taper(S, on, facteur) { return S.page.evaluate(function (a) { var d = document.querySelector('#drum'), t0 = performance.now(); a[0].forEach(function (o) { while (performance.now() < t0 + (o - a[0][0]) * 520 * a[1]); d.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true, button: 0 })); }); }, [on, facteur]); }
async function erreur(S, g, ou) {
  if (g.id === 'qui') return agir(S, '#elves .elf:not([data-i="' + g.q.a + '"])', ou);
  if (g.id === 'haut' || g.id === 'sens') return agir(S, '.choix:not([data-v="' + g.q.a + '"])', ou);
  if (g.id === 'rythme') return taper(S, g.err ? g.q.on.slice(0, -1) : g.q.on.map(function (_, i) { return i * i; }), 1);
  await agir(S, '#elves .elf[data-i="' + g.q.seq[0] + '"]', ou); return agir(S, '#elves .elf:not([data-i="' + g.q.seq[1] + '"])', ou);
}
async function juste(S, g, ou) {
  if (g.id === 'qui') return agir(S, '#elves .elf[data-i="' + g.q.a + '"]', ou);
  if (g.id === 'haut' || g.id === 'sens') return agir(S, '.choix[data-v="' + g.q.a + '"]', ou);
  if (g.id === 'rythme') return taper(S, g.q.on, [1, 0.8, 1.3][g.manche % 3]);
  for (var i of g.q.seq) await agir(S, '#elves .elf[data-i="' + i + '"]', ou);
}
async function niveau(S, age, id, n, ou) {
  for (var m = 0; ; m++) {
    var la = ou + ' m' + (m + 1); if (m > 5) return ok(false, la + ' : trop de manches');
    if (m === 0) { await pause(110); await verifier(S, la + ' écoute'); await photo(S, la + ' ecoute'); if (age === 7) ok(/^Écoute/.test(await S.page.evaluate(function () { return document.querySelector('#ribbon').textContent; })), la + ' : la consigne n’est pas écrite'); }
    if (!await aToi(S, la)) return false; var g = await etat(S); ok(g.niveau === n && g.manche === m, la + ' : niveau ou manche inattendus ' + JSON.stringify(g));
    if (m === 0) { if (age === 4) ok(/touche/.test(await dernier(S)), la + ' : la consigne n’est pas dite'); await verifier(S, la + ' à toi'); await photo(S, la + ' a toi'); }
    for (var e = 0, nb = m === 0 ? (n === 0 ? 3 : S.premiere ? 2 : 0) : m === 1 ? 1 : 0; e < nb; e++) {
      await erreur(S, g, la + ' erreur'); if (!await attendre(S, function (e) { var G = window.orchestre.jeu; return G.err === e; }, e + 1, la + ' : l’erreur n’est pas vue')) return false;
      if (!await aToi(S, la + ' après erreur')) return false; if (age === 4) ok(/encore/.test(await dernier(S)), la + ' : l’erreur n’est pas expliquée à voix haute'); g = await etat(S);
      if (e >= 1 && id !== 'rythme') ok(await S.page.locator('.hint').count() === 1, la + ' : pas d’indice après deux erreurs'); if (m === 0) { await verifier(S, la + ' erreur ' + (e + 1)); if (e === nb - 1) await photo(S, la + ' erreur'); }
    }
    if (m === 2) { await agir(S, '#b-replay', la); await pause(60); await aToi(S, la + ' réécouté'); g = await etat(S); }
    await juste(S, g, la + ' juste'); if (!await attendre(S, function (m) { var G = window.orchestre.jeu; return !G || G.round === m; }, m + 1, la + ' : la bonne réponse est refusée ' + JSON.stringify(g))) return false;
    if (g.q.nom) { await verifier(S, la + ' nom de l’air'); await photo(S, la + ' air'); }
    if (m + 1 === { qui: 4, haut: 4, suite: 3, melodie: 3, rythme: 3, sens: 4 }[id]) break;
    await attendre(S, function (m) { var G = window.orchestre.jeu; return G.phase !== 'done'; }, 0, la + ' : la manche suivante ne vient pas');
  }
  if (!await attendre(S, visible, '#cheer', ou + ' : pas de récompense')) return false;
  await S.page.evaluate(function () { return new Promise(function (r) { setTimeout(r, 1000); }); }); if (await S.page.evaluate(visible, '#cheer')) { await verifier(S, ou + ' bravo'); await photo(S, ou + ' bravo'); }
  return attendre(S, function () { return document.querySelector('#cheer').hidden; }, 0, ou + ' : le bravo ne se referme pas');
}
async function jeux(S, age, ou) { S.premiere = ou.indexOf(TAILLES[0].slice(0, 2).join('x')) === 0;   // aux autres tailles, une seule erreur par niveau suffit après le premier
 
  await verifier(S, ou + ' accueil'); await photo(S, ou + ' accueil'); await agir(S, '.boule[data-age="' + age + '"]', ou); await pause(80); await verifier(S, ou + ' menu'); await photo(S, ou + ' menu');
  await agir(S, '.carte[data-go="concert"]', ou); await pause(60); ok(await S.page.evaluate(visible, '#menu'), ou + ' : le concert s’ouvre sans étoile'); if (age === 4) ok(/rideau/.test(await dernier(S)), ou + ' : le rideau fermé n’est pas expliqué');
  for (var id of JEUX[age]) for (var n = 0; n < 3; n++) {
    if (await S.page.evaluate(visible, '#menu')) await agir(S, '.carte[data-go="' + id + '"]', ou);
    if (!await niveau(S, age, id, n, ou + ' ' + id + ' n' + (n + 1))) return;
    if (n === 1) { await S.page.reload(); await pause(80); ok(await S.page.locator('.carte[data-go="' + id + '"] .ok').count() === 2, ou + ' : les étoiles sont perdues après rechargement'); }
  }
  await pause(80); ok(await S.page.locator('.carte.concert .ok').count() === 9, ou + ' : il manque des étoiles'); await verifier(S, ou + ' neuf étoiles'); await photo(S, ou + ' neuf etoiles');
}
function plein(age) { var s = { age: age, eye: true, stars: { 4: { qui: 0, haut: 0, suite: 0 }, 7: { melodie: 0, rythme: 0, sens: 0 } }, songs: { 4: [null, null, null], 7: [null, null, null] }, slot: { 4: 0, 7: 0 } }; Object.keys(s.stars[age]).forEach(function (k) { s.stars[age][k] = 1; }); return { 'orchestre-lutins-v1': JSON.stringify(s) }; }
async function concert(S, age, ou, court) { S.court = court;   // l'atelier d'abord, puis le concert avec la chanson composée
  await pause(80); await agir(S, '.carte[data-go="atelier"]', ou); await pause(60); var regle = { saufCible: '.tete' + (age === 7 && S.court ? ', .cell' : '') }; if (age === 7 && S.court) ok(await S.page.evaluate(function () { var r = document.querySelector('.cell').getBoundingClientRect(); return r.height >= 35.5 && r.width >= 80; }), ou + ' : les cases de l’atelier sont trop petites'); await verifier(S, ou + ' atelier', regle); await photo(S, ou + ' atelier'); if (age === 4) ok(/bouton jaune/.test(await dernier(S)), ou + ' : la consigne n’est pas dite');
  var nl = await S.page.locator('.tete').count(), nc = await S.page.locator('.cell').count() / nl, i;
  for (i = 0; i < nl; i++) { await agir(S, '.tete[data-r="' + i + '"]', ou); await agir(S, '.cell[data-r="' + i + '"][data-c="' + (i * 3 % nc) + '"]', ou); }
  await agir(S, '.cell[data-r="0"][data-c="0"]', ou); ok(await S.page.locator('.cell.on').count() === nl - 1, ou + ' : une note touchée deux fois ne s’enlève pas');
  for (i = 0; i < 3; i++) { await agir(S, '#at-timbre', ou); await agir(S, '#at-tempo', ou); }
  await agir(S, '#at-play', ou); ok(await attendre(S, function () { return document.querySelector('.cell.on.now'); }, 0, ou + ' : la chanson ne joue pas')); await photo(S, ou + ' atelier joue'); await agir(S, '#at-play', ou); await pause(60); await verifier(S, ou + ' joué', regle);
  await agir(S, '.cadeau[data-k="1"]', ou); ok(await S.page.locator('.cell.on').count() === 0, ou + ' : la chanson 2 n’est pas vide'); await agir(S, '.cell[data-r="1"][data-c="1"]', ou);
  await agir(S, '#at-efface', ou); ok(await S.page.locator('.cell.on').count() === 1, ou + ' : tout est effacé au premier appui'); await agir(S, '#at-efface', ou); ok(await S.page.locator('.cell.on').count() === 0, ou + ' : rien n’est effacé');
  await agir(S, '.cadeau[data-k="0"]', ou); await S.page.reload(); await pause(80); await agir(S, '.carte[data-go="atelier"]', ou); await pause(60); ok(await S.page.locator('.cell.on').count() === nl - 1, ou + ' : la chanson est perdue après rechargement'); await agir(S, '#at-menu', ou); await pause(60);
  await agir(S, '.carte[data-go="concert"]', ou); await pause(40); await photo(S, ou + ' rideau'); ok(await S.page.evaluate(visible, '#paquet'), ou + ' : pas de paquet de cartes');
  if (!await attendre(S, function () { return document.querySelector('.air[data-k="vent"][aria-pressed="true"]'); }, 0, ou + ' : le concert ne commence pas')) return; await verifier(S, ou + ' concert'); await photo(S, ou + ' concert');
  for (var k of ['sapin', 'nuit', 'moi', 'vent']) { await agir(S, '.air[data-k="' + k + '"]', ou); await agir(S, '#elves .elf[data-i="' + (k.length) + '"]', ou); if (!await attendre(S, function () { return !document.querySelector('.air[aria-pressed="true"]'); }, 0, ou + ' : « ' + k + ' » ne finit pas')) return; if (k === 'moi') { await verifier(S, ou + ' salut'); await photo(S, ou + ' salut'); } }
  await agir(S, '#b-menu', ou); await pause(60); await agir(S, '.carte[data-go="concert"]', ou); await pause(60); ok(!await S.page.evaluate(visible, '#paquet'), ou + ' : le paquet est donné deux fois');
}
async function muet(S, ou) {   // sans le son : aucune voix, et l'œil fermé
  await agir(S, '#h-son', ou); await agir(S, '.boule[data-age="4"]', ou); await pause(60); await agir(S, '.carte[data-go="qui"]', ou); await aToi(S, ou); await agir(S, '#b-eye', ou); await pause(60); await aToi(S, ou); var g = await etat(S); await juste(S, g, ou);
  await attendre(S, function () { return window.orchestre.jeu.round === 1; }, 0, ou + ' : la bonne réponse est refusée'); ok(await S.page.evaluate(function () { return window.__dit.length === 0; }), ou + ' : une voix parle alors que le son est coupé');
}
var parties = [];
TAILLES.forEach(function (t) { [4, 7].forEach(function (a) { parties.push({ nom: a + ' ans jeux', taille: t, faire: function (S, ou) { return jeux(S, a, ou); } }); }); });
TAILLES.forEach(function (t) { [4, 7].forEach(function (a) { parties.push({ nom: a + ' ans atelier et concert', taille: t, memo: plein(a), faire: function (S, ou) { return concert(S, a, ou, t[1] < 500); } }); }); });
parties.push({ nom: 'son coupé', taille: TAILLES[0], faire: muet });
['{', 'null', '{"age":4,"stars":{"4":{"qui":"x","haut":9,"suite":1}},"songs":{"4":[{"g":[1,2,3,4,5,6,7]},{"g":["01","1"]},5]},"slot":{"4":"a"}}', '{"age":4,"stars":{"4":{"qui":1,"haut":1,"suite":1}},"songs":{"4":[{"x":1}]}}'].forEach(function (m, i) { parties.push({ nom: 'mémoire abîmée ' + (i + 1), taille: TAILLES[0], memo: { 'orchestre-lutins-v1': m }, faire: async function (S, ou) {
  if (i < 2) await agir(S, '.boule[data-age="4"]', ou); await pause(60); await verifier(S, ou); await agir(S, '.carte[data-go="atelier"]', ou); await agir(S, '.cell', ou); await agir(S, '#at-menu', ou); await pause(60); if (i === 3) { await agir(S, '.carte[data-go="concert"]', ou); await pause(60); await verifier(S, ou + ' concert'); } else { await agir(S, '.carte[data-go="qui"]', ou); await aToi(S, ou); } } }); });
parties.push({ nom: 'mouvement réduit', taille: TAILLES[0], calme: true, faire: async function (S, ou) { await agir(S, '.boule[data-age="4"]', ou); await pause(60); await agir(S, '.carte[data-go="qui"]', ou); await niveau(S, 4, 'qui', 0, ou); } });
lancer(parties);
