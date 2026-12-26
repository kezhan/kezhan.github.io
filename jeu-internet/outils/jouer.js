#!/usr/bin/env node
// node outils/jouer.js [--seul mission] [--age 4] [--taille 390x844d,1180x820] [--graine 2] [--captures dossier] [--police baloo.woff2] [--lot 1/4] [--sans-betises | --betises]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les missions des trois séries, de la première à la dernière manche, au doigt
// (glisser et toucher), à la souris et au clavier, aux quatre tailles (1180x820, 820x1180, 844x390, 390x844).
// À chaque manche : une erreur exprès, qui doit être expliquée, puis la bonne réponse. À chaque étape : aucune erreur JavaScript, cibles
// d'au moins 44 px, rien hors de l'écran, aucun texte coupé. Puis les bêtises d'un enfant et les pannes.
// Son propre serveur, un port libre, rien ne sort de l'ordinateur. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), chromium = require('playwright').chromium;
var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(__dirname, '..', '..'), SEUL = option('seul'), AGE = option('age'), GRAINE = +option('graine') || 1, CAPTURES = option('captures'), POLICE = option('police');
// taille, doigt ?, façon de porter les pièces
var TOURS = [[1180, 820, true, 'glisser'], [820, 1180, true, 'toucher'], [844, 390, true, 'glisser'], [390, 844, true, 'toucher'], [1180, 820, false, 'glisser'], [1180, 820, false, 'clavier']];
if (option('taille')) TOURS = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3], 'glisser']; });
var echecs = [], faits = 0, manches = 0, vues = 0;
function ok(vrai, quoi) { faits++; if (!vrai) { quoi = String(quoi).slice(0, 500); echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function attendre(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png' };
function servir() { return new Promise(function (res) {
  var s = http.createServer(function (q, r) {
    var p = decodeURIComponent(q.url.split('?')[0]); if (p.slice(-1) === '/') p += 'index.html'; var f = path.join(RACINE, p);
    if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
    fs.readFile(f, function (err, d) { if (err) { r.writeHead(404); r.end('absent'); return; } r.writeHead(200, { 'Content-Type': TYPES[path.extname(f).slice(1)] || 'application/octet-stream' }); r.end(d); });
  }); s.listen(0, '127.0.0.1', function () { res(s); });
}); }
var nav, base;
// o : { taille, doigt, calme, sansPaquet, init, memo, requete, facon }
async function ouvrir(o) {
  o = o || {}; var t = o.taille || [1180, 820];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, hasTouch: !!o.doigt, reducedMotion: o.calme ? 'reduce' : 'no-preference' }), page = await ctx.newPage(), err = page.erreurs = [];
  page.setDefaultTimeout(8000);
  page.on('pageerror', function (e) { err.push('pageerror : ' + e.message); }); page.on('console', function (m) { if (m.type() === 'error' && !(o.sansPaquet && /Failed to load/.test(m.text()))) err.push('console : ' + m.text()); });
  page.on('request', function (r) { if (r.url().indexOf(base) !== 0 && !/^(data|blob):|fonts\.(googleapis|gstatic)\.com/.test(r.url())) err.push('requête extérieure : ' + r.url()); });
  await page.route(/fonts\.googleapis\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: POLICE ? '@font-face{font-family:"Baloo 2";font-weight:400 800;src:url(https://fonts.gstatic.com/b.woff2) format("woff2")}' : '' }); });
  await page.route(/fonts\.gstatic\.com/, function (r) { if (POLICE) r.fulfill({ status: 200, contentType: 'font/woff2', headers: { 'Access-Control-Allow-Origin': '*' }, body: fs.readFileSync(POLICE) }); else r.abort(); });
  if (o.sansPaquet) await page.route(/paquet\.js/, function (r) { r.abort(); });
  await page.addInitScript(function () { window.dits = []; window.SpeechSynthesisUtterance = function (t) { this.text = t; }; Object.defineProperty(window, 'speechSynthesis', { configurable: true, value: { getVoices: function () { return [{ lang: 'fr-FR' }]; }, cancel: function () {}, speak: function (u) { window.dits.push(u.text); }, addEventListener: function () {} } }); });
  if (o.memo !== undefined) await page.addInitScript(function (m) { if (!sessionStorage.getItem('pose')) { localStorage.setItem('internet-malin-v1', m); sessionStorage.setItem('pose', '1'); } }, o.memo);
  if (o.init) await page.addInitScript(o.init);
  await page.goto(base + '/jeu-internet/index.html?' + (o.requete === undefined ? 'tout&presse&graine=' + GRAINE : o.requete));
  await page.evaluate(function () { return document.fonts.ready.then(function () {}); });
  page.doigt = !!o.doigt; page.facon = o.facon || 'toucher'; page.nom = t[0] + 'x' + t[1] + (page.facon === 'clavier' ? ' clavier' : page.doigt ? ' doigt' : ' souris');
  if (page.doigt) page.cdp = await ctx.newCDPSession(page);
  return page;
}
async function centre(page, sel) {
  var b = await page.evaluate(function (s) { var e = document.querySelector(s); if (!e) return null; var r = e.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, sel);
  if (!b) throw new Error('introuvable : ' + sel); return b;
}
function tactile(page, type, pts) { return page.cdp.send('Input.dispatchTouchEvent', { type: type, touchPoints: pts.map(function (p, i) { return { x: p.x, y: p.y, id: p.id === undefined ? i : p.id }; }) }); }
async function appuyer(page, sel) {
  if (page.facon === 'clavier') { await page.evaluate(function (s) { document.querySelector(s).focus(); }, sel); await page.keyboard.press('Enter'); return; }
  var c = await centre(page, sel); if (page.doigt) await page.touchscreen.tap(c.x, c.y); else await page.mouse.click(c.x, c.y);
}
async function glisser(page, de, vers) {
  var a = await centre(page, de), b = await centre(page, vers), k, p;
  if (page.doigt) await tactile(page, 'touchStart', [a]); else { await page.mouse.move(a.x, a.y); await page.mouse.down(); }
  for (k = 1; k <= 5; k++) { p = { x: a.x + (b.x - a.x) * k / 5, y: a.y + (b.y - a.y) * k / 5 }; if (page.doigt) await tactile(page, 'touchMove', [p]); else await page.mouse.move(p.x, p.y); }
  if (page.doigt) await tactile(page, 'touchEnd', []); else await page.mouse.up();
}
async function porter(page, piece, cible) { if (page.facon === 'glisser') await glisser(page, piece, cible); else { await appuyer(page, piece); await appuyer(page, cible); } }
function etat(page) { return page.evaluate(function () { var j = window.Internet.jeu, t = document.getElementById('texte'); return { ecran: document.body.dataset.ecran, i: j.i, gagnee: j.gagnee, bloque: j.bloque, erreurs: j.erreurs, classe: t.className, texte: t.textContent }; }); }
function sol(page) { return page.evaluate(function () { return window.Internet.solution(); }); }
async function jusqua(page, f, quoi, ms) { var fin = Date.now() + (ms || 6000); while (Date.now() < fin) { if (await f()) return true; await attendre(25); } ok(false, page.nom + ' : attente trop longue, ' + quoi); return false; }

/* ───────── la mise en page, vue de l'intérieur ───────── */
function regarde() {
  var pb = [], W = innerWidth, H = innerHeight, de = document.documentElement, L = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  function visible(e) { if (e.closest('[hidden]')) return false; for (var x = e; x && x !== document.body; x = x.parentElement) { var s = getComputedStyle(x); if (s.visibility === 'hidden' || s.display === 'none' || +s.opacity === 0) return false; } var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; }
  function nom(e) { return (e.id ? '#' + e.id : '.' + (e.getAttribute('class') || e.tagName).split(' ')[0]) + ' « ' + (e.getAttribute('aria-label') || e.textContent || '').trim().slice(0, 34) + ' »'; }
  function dedans(r) { return r.left >= -1 && r.top >= -1 && r.right <= W + 1 && r.bottom <= H + 1; }
  if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) pb.push('la page déborde : ' + de.scrollWidth + 'x' + de.scrollHeight);
  var defile = document.querySelector('#coin:not([hidden]) .texte'), B = L('button, a').filter(function (e) { return visible(e) && !(document.querySelector('#coin:not([hidden])') && !e.closest('#coin')); });
  B.forEach(function (e) { var r = e.getBoundingClientRect(); if (!dedans(r)) pb.push('hors écran : ' + nom(e) + ' ' + [r.left, r.top, r.width, r.height].map(Math.round)); if (!e.disabled && (r.width < 43.5 || r.height < 43.5)) pb.push('trop petit : ' + nom(e) + ' ' + Math.round(r.width) + 'x' + Math.round(r.height)); });
  // deux boutons ne se chevauchent pas (la barre, la consigne, la scène)
  B.forEach(function (a, i) { var r = a.getBoundingClientRect(); B.slice(i + 1).forEach(function (b) { if (a.contains(b) || b.contains(a) || a.closest('.ecran') || b.closest('.ecran')) return; var q = b.getBoundingClientRect(), x = Math.min(r.right, q.right) - Math.max(r.left, q.left), y = Math.min(r.bottom, q.bottom) - Math.max(r.top, q.top); if (x > 3 && y > 3) pb.push(nom(a) + ' chevauche ' + nom(b)); }); });
  L('#texte, #titre, h1, h2, p, .mot, .nom, .option, .cible, .mobile, .boite, .article b, .article small, .article u, .preuve small, .btn, .fente, .dires em, .bilan span, .porte i, .porte em, .rang b, .pour, .numero').forEach(function (e) {
    if (!visible(e) || (defile && defile.contains(e))) return; var r = e.getBoundingClientRect(), f = parseFloat(getComputedStyle(e).fontSize); if (!e.textContent.trim() || (document.querySelector('#coin:not([hidden])') && !e.closest('#coin'))) return;
    var noeud = document.createTreeWalker(e, NodeFilter.SHOW_TEXT).nextNode(); if (noeud && noeud.parentElement.closest('svg') && !e.querySelector('.mot')) return;
    if (f < 11.9) pb.push('écrit trop petit (' + f + ' px) : ' + nom(e));
    if (e.clientWidth && getComputedStyle(e).display !== 'inline' && !(e.closest('.g-maisons, .g-besoins')) && !e.classList.contains('numero') && (e.scrollWidth > e.clientWidth + 2 || (e.scrollHeight > e.clientHeight + 2 && /hidden|auto/.test(getComputedStyle(e).overflowY)))) pb.push('texte coupé : ' + nom(e) + ' ' + e.scrollWidth + 'x' + e.scrollHeight + ' dans ' + e.clientWidth + 'x' + e.clientHeight);
    var g = document.createRange(); g.selectNodeContents(e); if (!dedans(r)) pb.push('texte hors écran : ' + nom(e)); var boite = e.closest('.option, .cible, .mobile, .boite, #texte, .btn, .carton'); if (boite) { var q = boite.getBoundingClientRect(), t = g.getBoundingClientRect(); if (t.width && !e.querySelector('svg') && (t.left < q.left - 1 || t.right > q.right + 1 || t.top < q.top - 3 || t.bottom > q.bottom + 3)) pb.push('texte plus grand que sa boîte : ' + nom(e)); }
  });
  if (document.body.dataset.ecran === 'jeu') {
    var s = document.getElementById('scene').getBoundingClientRect(), c = document.getElementById('consigne').getBoundingClientRect(), b = document.getElementById('barre').getBoundingClientRect();
    if (Math.min(s.right, c.right) - Math.max(s.left, c.left) > 2 && Math.min(s.bottom, c.bottom) - Math.max(s.top, c.top) > 2) pb.push('la consigne chevauche la scène'); if (c.top < b.bottom - 3) pb.push('la consigne passe sous la barre');
    L('#scene > *').forEach(function (e) { if (!visible(e) || e.classList.contains('porteur') || e.classList.contains('secours')) return; var r = e.getBoundingClientRect(); if (r.left < s.left - 9 || r.right > s.right + 9 || r.top < s.top - 9 || r.bottom > s.bottom + 9) pb.push(nom(e) + ' sort de la scène'); });
  }
  if (document.body.dataset.ecran === 'fete') { var k = document.querySelector('.carton'); if (k.scrollHeight > k.clientHeight + 2) pb.push('la fête déborde de ' + (k.scrollHeight - k.clientHeight) + ' px'); }
  return pb.filter(function (x, i) { return pb.indexOf(x) === i; });
}
async function controle(page, ou) {
  await page.evaluate(function () { document.getAnimations().forEach(function (a) { try { if (a.effect.getComputedTiming().iterations !== Infinity) a.finish(); } catch (e) { /* rien */ } }); return new Promise(function (r) { requestAnimationFrame(function () { setTimeout(r, 0); }); }); });
  var pb = await page.evaluate(regarde); ok(!pb.length, page.nom + ', ' + ou + ' : ' + pb.slice(0, 4).join(' | ')); ok(!page.erreurs.length, page.nom + ', ' + ou + ' : ' + page.erreurs.join(' | ')); page.erreurs.length = 0;
  if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); await page.screenshot({ path: path.join(CAPTURES, page.nom.replace(/ /g, '-') + '_' + String(++vues).padStart(4, '0') + '_' + ou.replace(/[^a-z0-9]+/gi, '-').slice(0, 50) + '.png') }); }
}

/* ───────── une manche : une erreur exprès, puis juste ───────── */
async function jouerManche(page, ou, sansErreur) {
  var trompe = !!sansErreur, avant = (await etat(page)).erreurs, tours = 0, s, x; manches++;
  while (tours++ < 90) {
    x = await etat(page); if (x.gagnee) break; if (x.bloque) { await attendre(25); continue; } s = await sol(page); if (s.sorte === 'attend') { await attendre(25); continue; }
    if (!trompe && s.faux && s.sorte !== 'ouvre') {
      trompe = true; if (s.sorte === 'tri' || s.sorte === 'poser') await porter(page, s.piece, s.faux); else await appuyer(page, s.faux);
      x = await etat(page); ok(x.erreurs === avant + 1 && x.classe === 'aide' && x.texte.length > 12 && !x.gagnee, page.nom + ', ' + ou + ' : l’erreur exprès n’est pas expliquée (' + JSON.stringify(x) + ')'); await controle(page, ou + ' erreur'); continue;
    }
    if (s.sorte === 'reseau') { ok(s.combien === 1, ou + ' : ' + s.combien + ' bonnes routes'); if (page.facon === 'glisser' && tours % 2) { var ici = await page.evaluate(function () { return '.noeud[data-n="' + window.Internet.jeu.S.ici + '"]'; }); await glisser(page, ici, s.bon); await attendre(60); } else await appuyer(page, s.bon); }
    else if (s.sorte === 'tri' || s.sorte === 'poser') await porter(page, s.piece, s.bon);
    else if (s.sorte === 'pieces' && page.facon === 'glisser') await glisser(page, s.bon, s.cible);
    else if (s.sorte === 'geste' && page.facon === 'glisser' && (await page.$('.volet'))) { var v = await centre(page, '.volet'); if (page.doigt) { await tactile(page, 'touchStart', [v]); await tactile(page, 'touchMove', [{ x: v.x + 30, y: v.y }]); await tactile(page, 'touchMove', [{ x: v.x + 70, y: v.y }]); await tactile(page, 'touchEnd', []); } else await appuyer(page, s.bon); }
    else await appuyer(page, s.bon);
    if (tours === 3 || s.sorte === 'fenetre' && tours === 5) await controle(page, ou + ' milieu');
  }
  x = await etat(page); ok(x.gagnee && x.classe === 'su' && x.texte.length > 8, page.nom + ', ' + ou + ' : la manche n’est pas gagnée'); await controle(page, ou + ' gagné');
}
async function jouerMission(page, age, i, ou) {
  await appuyer(page, '.mission[data-i="' + i + '"]'); var n = await page.evaluate(function (a) { return window.Internet.MISSIONS[a[0]][a[1]].manches.length; }, [age, i]);
  for (var k = 0; k < n; k++) { await jusqua(page, async function () { var x = await etat(page); return x.i === k && !x.gagnee; }, ou + ', manche ' + (k + 1)); await controle(page, ou + '.' + (k + 1) + ' début'); await jouerManche(page, ou + '.' + (k + 1)); await attendre(70); await appuyer(page, '#suite'); }
  await jusqua(page, async function () { return (await etat(page)).ecran === 'fete'; }, ou + ', la fête'); await controle(page, ou + ' fête');
}
async function tour(t, age) {
  var page = await ouvrir({ taille: t, doigt: t[2], facon: t[3] }), nom = page.nom;
  try {
    await controle(page, 'accueil'); await appuyer(page, '#age' + (age === 9 ? 7 : age)); if (age === 9) { await attendre(60); await appuyer(page, '#plusDifficile'); await attendre(60); } await controle(page, 'la ville, ' + age + ' ans');
    await page.evaluate(function () { window.dons = []; var f = window.Paquet && window.Paquet.donner; if (f) window.Paquet.donner = function (a, r) { window.dons.push([a, r]); return f.apply(window.Paquet, arguments); }; });
    var L = await page.evaluate(function (a) { return window.Internet.MISSIONS[a].map(function (m) { return m.id; }); }, age), joues = 0;
    for (var i = 0; i < L.length; i++) { if (SEUL && L[i] !== SEUL) continue; joues++; await jouerMission(page, age, i, age + ' ans ' + L[i]); await attendre(60); await appuyer(page, '#versCarte'); await jusqua(page, async function () { return (await etat(page)).ecran === 'carte'; }, 'retour à la ville'); }
    var d = await page.evaluate(function () { return window.dons; }); ok(d.length === joues && d.every(function (x, k) { return x[0] === (age === 4 ? '4' : '7') && d.filter(function (y) { return y[1] === x[1]; }).length === 1; }), nom + ' : un paquet et un seul par mission (' + d.length + ' pour ' + joues + ')');
    await controle(page, 'la ville finie'); await appuyer(page, '#parents'); await controle(page, 'le coin des parents'); await page.keyboard.press('Escape'); ok(await page.evaluate(function () { return document.getElementById('coin').hidden; }), nom + ' : Échap ferme le coin des parents');
  } catch (e) { ok(false, nom + ', ' + age + ' ans : ' + e.message.split('\n')[0]); }
  await page.context().close(); console.log('  ' + nom + ', ' + t[3] + ', ' + age + ' ans : fini');
}

/* ───────── les bêtises et les pannes ───────── */
var BETISES = {
  'mémoire abîmée': async function () {
    var l = ['{', 'null', '[]', '5', '{"fait":5,"or":"x"}', '{"fait":{"4":{"a":1},"7":[1,null,"paquets","paquets","zzz"]},"or":{"7":["reseau"]},"muet":"oui"}'];
    for (var k = 0; k < l.length; k++) { var p = await ouvrir({ memo: l[k] }); await appuyer(p, '#age7'); var n = await p.evaluate(function () { return document.querySelectorAll('.mission.fait').length; }); ok(n === (k === 5 ? 1 : 0), 'mémoire ' + l[k] + ' : ' + n + ' mission(s) faite(s)'); ok(!p.erreurs.length, 'mémoire ' + l[k] + ' : ' + p.erreurs); await p.context().close(); }
  },
  'mémoire interdite, ni paquets, ni voix, ni son': async function () {
    var p = await ouvrir({ sansPaquet: true, init: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); delete window.SpeechSynthesisUtterance; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); window.AudioContext = window.webkitAudioContext = undefined; } });
    await appuyer(p, '#age4'); await jouerMission(p, 4, 0, 'pannes'); ok(!(await p.$('.cadeau')), 'pas de paquet promis sans paquet.js'); await attendre(60); await appuyer(p, '#versCarte'); ok(await p.evaluate(function () { return document.querySelectorAll('.mission.fait').length === 1; }), 'la mission compte même sans mémoire'); await p.context().close();
  },
  'moins de mouvement, au vrai rythme': async function () {
    await Promise.all([['4', 6], ['4', 7], ['4', 3], ['7', 1]].map(async function (q) { var p = await ouvrir({ calme: true, requete: 'tout&graine=3', doigt: true, taille: [820, 1180] }); await appuyer(p, '#age' + q[0]); await appuyer(p, '.mission[data-i="' + q[1] + '"]');
      for (var k = 0; k < 3; k++) { await jusqua(p, async function () { var x = await etat(p); if (x.gagnee) return true; if (x.bloque) return false; var s = await sol(p); if (s.sorte === 'attend') return false; if (s.piece) await porter(p, s.piece, s.bon); else await appuyer(p, s.bon); return false; }, 'calme, mission ' + q, 45000); await attendre(500); await appuyer(p, '#suite'); }
      await attendre(100); ok((await etat(p)).ecran === 'fete' && !p.erreurs.length, 'calme, mission ' + q + ' : pas finie ' + p.erreurs); ok(await p.evaluate(function () { return document.getAnimations().length === 0; }), 'calme : rien ne bouge'); await p.context().close(); }));
  },
  'double toucher': async function () {
    var p = await ouvrir({ requete: 'tout&graine=1', doigt: true }); await appuyer(p, '#age7'); await appuyer(p, '.mission[data-i="7"]'); await jouerManche(p, 'double', true); await attendre(500); var c = await centre(p, '#suite'); await p.touchscreen.tap(c.x, c.y); await p.touchscreen.tap(c.x, c.y); await attendre(100); var x = await etat(p); ok(x.i === 1 && !x.gagnee, 'double toucher sur « continuer » : manche ' + x.i);
    var s = await sol(p); await appuyer(p, s.bon); await appuyer(p, '#suite'); ok((await etat(p)).i === 1, 'continuer aussitôt après la réponse ne saute rien'); await attendre(500); await appuyer(p, '#suite'); await attendre(80);
    s = await sol(p); c = await centre(p, s.bon); await p.touchscreen.tap(c.x, c.y); await p.touchscreen.tap(c.x, c.y); await attendre(500); x = await etat(p); ok(await p.evaluate(function () { return window.Internet.jeu.S.k; }) === 1, 'double toucher sur un bac : une seule carte rangée'); ok(x.erreurs === 0, 'double toucher : pas d’erreur comptée'); await p.context().close();
  },
  'deux doigts, doigt qui tremble, geste interrompu': async function () {
    var x0;
    var p = await ouvrir({ doigt: true }); await appuyer(p, '#age4'); await appuyer(p, '.mission[data-i="2"]'); await attendre(450); var a = await centre(p, '.mobile[data-k="0"]'), b = await centre(p, '.mobile[data-k="1"]');
    function tenus() { return p.evaluate(function () { return document.querySelectorAll('.tenu').length; }); } function bouge(k) { return p.evaluate(function (k) { return document.querySelector('.mobile[data-k="' + k + '"]').style.transform; }, k); }
    await tactile(p, 'touchStart', [{ x: a.x, y: a.y, id: 1 }]); await tactile(p, 'touchMove', [{ x: a.x + 40, y: a.y - 40, id: 1 }]); await tactile(p, 'touchStart', [{ x: a.x + 40, y: a.y - 40, id: 1 }, { x: b.x, y: b.y, id: 2 }]); await tactile(p, 'touchMove', [{ x: a.x + 60, y: a.y - 60, id: 1 }, { x: b.x + 50, y: b.y - 60, id: 2 }]);
    ok((await tenus()) === 1 && !(await bouge(1)), 'deux doigts : une seule pièce suit'); await tactile(p, 'touchEnd', [{ x: b.x + 50, y: b.y - 60, id: 2 }]); ok((await tenus()) === 1, 'le second doigt levé ne lâche pas la pièce'); await tactile(p, 'touchCancel', []); await attendre(280); ok((await tenus()) === 0 && !(await bouge(0)), 'geste interrompu : la pièce revient'); ok((await etat(p)).erreurs === 0, 'geste interrompu : pas d’erreur');
    a = await centre(p, '.mobile[data-k="0"]'); await tactile(p, 'touchStart', [a]); await tactile(p, 'touchMove', [{ x: a.x + 6, y: a.y + 5 }]); await tactile(p, 'touchMove', [{ x: a.x - 4, y: a.y + 7 }]); await tactile(p, 'touchEnd', []); await attendre(40); ok(await p.evaluate(function () { return document.querySelectorAll('.choisi').length === 1; }), 'doigt qui tremble : la pièce est choisie');
    a = await centre(p, '.mobile[data-k="1"]'); await tactile(p, 'touchStart', [a]); await tactile(p, 'touchMove', [{ x: a.x + 30, y: a.y }]); await tactile(p, 'touchMove', [{ x: 8, y: 812 }]); await tactile(p, 'touchEnd', []); await attendre(280); x0 = await etat(p); ok(x0.erreurs === 0 && !(await bouge(1)), 'lâchée à côté : elle revient, sans erreur ' + x0.texte + (await bouge(1)));
    await controle(p, 'après les bêtises'); await jouerManche(p, 'après les bêtises'); await p.context().close();
  },
  'souris qui sort de la scène': async function () {
    var p = await ouvrir({}); await appuyer(p, '#age4'); await appuyer(p, '.mission[data-i="1"]'); await attendre(100); var a = await centre(p, '.noeud[data-n="A"]'), s = await sol(p), b = await centre(p, s.bon); await p.mouse.move(a.x, a.y); await p.mouse.down(); await p.mouse.move(a.x, 20); await p.mouse.up(); await p.mouse.move(b.x, b.y, { steps: 4 });
    ok((await p.evaluate(function () { return window.Internet.jeu.S.ici; })) === 'A', 'la chouette ne suit pas une souris relâchée ailleurs'); await jouerManche(p, 'souris sortie'); await p.context().close();
  },
  'onglet caché, repos': async function () {
    var p = await ouvrir({ requete: 'tout&graine=1' }); function courent() { return p.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).map(function (a) { return (a.animationName || 'voyage') + ' ' + (a.effect.target.getAttribute('class') || a.effect.target.id); }); }); }
    function cache(v) { return p.evaluate(function (v) { Object.defineProperty(document, 'hidden', { configurable: true, get: function () { return v; } }); document.dispatchEvent(new Event('visibilitychange')); }, v); }
    await attendre(600); ok((await courent()).length > 0, 'l’accueil s’anime'); await cache(true); await attendre(60); var c = await courent(); ok(!c.length, 'onglet caché : ça bouge encore, ' + c.slice(0, 3)); await cache(false); ok((await courent()).length > 0, 'l’animation reprend');
    await attendre(17500); c = await courent(); ok(!c.length, 'accueil au repos : ça bouge encore, ' + c.slice(0, 3)); await appuyer(p, '#age4'); await attendre(9000); c = await courent(); ok(!c.length, 'ville au repos : ' + c.slice(0, 3)); await appuyer(p, '.mission[data-i="3"]'); await attendre(5000); c = await courent(); ok(!c.length, 'manche au repos : ' + c.slice(0, 3)); await p.context().close();
  },
  'progression, rechargement, son, voix': async function () {
    var p = await ouvrir({ requete: 'presse&graine=2' }); await appuyer(p, '#age4'); function libres() { return p.evaluate(function () { return document.querySelectorAll('.mission:not(:disabled)').length; }); } ok((await libres()) === 2, 'deux missions ouvertes au départ'); await jouerMission(p, 4, 0, 'progression'); ok((await p.evaluate(function () { return window.dits.length; })) > 3, 'la voix lit les consignes à 4 ans');
    await attendre(60); await appuyer(p, '#apres'); await attendre(80); ok((await etat(p)).ecran === 'jeu', '« Suite » lance la mission d’après'); await p.reload(); ok(/1 \/ 9/.test(await p.evaluate(function () { return document.querySelector('#age4 em').textContent; })), 'rechargement en pleine manche : la progression reste'); await appuyer(p, '#age4'); ok((await libres()) === 3, 'une réussite ouvre une mission');
    await p.evaluate(function () { window.dons = 0; var f = window.Paquet.donner; window.Paquet.donner = function () { window.dons++; return f.apply(this, arguments); }; }); await jouerMission(p, 4, 0, 'rejouée'); ok((await p.evaluate(function () { return window.dons; })) === 0, 'rejouer ne redonne pas de paquet');
    await appuyer(p, '#son'); await p.evaluate(function () { window.dits = []; }); await attendre(60); await appuyer(p, '#encore'); await attendre(80); ok((await p.evaluate(function () { return window.dits.length; })) === 0, 'son coupé : la voix se tait'); await p.reload(); ok((await p.evaluate(function () { return document.getElementById('son').getAttribute('aria-pressed'); })) === 'true', 'le son reste coupé'); await p.context().close();
  },
  'écran tourné, retour en pleine manche': async function () {
    var p = await ouvrir({ requete: 'tout&graine=2', taille: [844, 390], doigt: true }); await appuyer(p, '#age7'); for (var i = 0; i < 12; i++) { await appuyer(p, '.mission[data-i="' + i + '"]'); await attendre(50); await p.setViewportSize(i % 2 ? { width: 844, height: 390 } : { width: 390, height: 844 }); await attendre(120); await controle(p, 'tourné, mission ' + (i + 1)); var s = await sol(p); await appuyer(p, s.bon || '#tete'); await appuyer(p, '#maison'); await attendre(20); ok((await etat(p)).ecran === 'carte', 'retour à la ville'); await attendre(60); await controle(p, 'ville tournée'); } await attendre(3000); ok(!p.erreurs.length, 'après être parti : ' + p.erreurs); ok((await etat(p)).ecran === 'carte', 'aucune vieille minuterie'); await p.context().close();
  }
};
[4, 7].forEach(function (age) { [[1180, 820], [390, 844]].forEach(function (t) { BETISES['doigts fous, ' + age + ' ans, ' + t.join('x')] = async function () {
  var p = await ouvrir({ taille: t, doigt: true, requete: 'tout&graine=5', init: function () { document.addEventListener('click', function (e) { if (e.target.closest && e.target.closest('a')) e.preventDefault(); }, true); } }), g = age * 7919 + t[0], fin = Date.now() + 14000, n = 0; await appuyer(p, '#age' + age); function h() { g = (g * 1103515245 + 12345) % 2147483648; return g / 2147483648; }
  while (Date.now() < fin) { n++; if (h() < 0.3) { var a = { x: h() * t[0], y: h() * t[1] }; await tactile(p, 'touchStart', [a]); await tactile(p, 'touchMove', [{ x: h() * t[0], y: h() * t[1] }]); await tactile(p, h() < 0.2 ? 'touchCancel' : 'touchEnd', []); } else if (h() < 0.3) await appuyer(p, await p.evaluate(function () { return document.body.dataset.ecran === 'carte' ? '.mission[data-i="' + Math.floor(Math.random() * 9) + '"]' : document.body.dataset.ecran === 'accueil' ? '#age4' : document.getElementById('suite').hidden ? '#tete' : '#suite'; })).catch(function () {}); else { var y = Math.max(70, h() * t[1]); await p.touchscreen.tap(h() * t[0], y); } }
  ok(!p.erreurs.length, 'doigts fous : ' + p.erreurs.slice(0, 3)); ok(n > 100, 'doigts fous : seulement ' + n + ' gestes'); var x = await p.evaluate(function () { return document.querySelectorAll('main > section:not([hidden])').length; }); ok(x === 1, 'doigts fous : un seul écran affiché'); await p.context().close();
}; }); });

(async function () {
  var s = await servir(), t0 = Date.now(); base = 'http://127.0.0.1:' + s.address().port; nav = await chromium.launch(); var file = [];
  if (!option('betises')) TOURS.forEach(function (t) { (AGE ? [+AGE] : [4, 7, 9]).forEach(function (a) { file.push(function () { return tour(t, a); }); }); });
  if (!option('sans-betises') && !SEUL && !AGE && !option('taille')) Object.keys(BETISES).forEach(function (k) { file.push(function () { return BETISES[k]().then(function () { console.log('  ' + k + ' : fini'); }, function (e) { ok(false, k + ' : ' + e.message.split('\n')[0]); }); }); });
  var lot = /^(\d+)\/(\d+)$/.exec(option('lot') || ''); if (lot) file = file.filter(function (f, i) { return i % lot[2] === lot[1] - 1; });      // pour partager le travail
  await Promise.all([0, 1, 2, 3, 4, 5].map(async function () { while (file.length) await file.shift()(); }));
  await nav.close(); s.close(); console.log(manches + ' manches jouées, ' + faits + ' contrôles, ' + echecs.length + ' échec(s), ' + Math.round((Date.now() - t0) / 1000) + ' s'); process.exit(echecs.length ? 1 : 0);
})();
