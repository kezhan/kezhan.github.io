#!/usr/bin/env node
// node outils/jouer.js [--partie 1/4] [--age 4] [--seul echo] [--taille 390x844d,1366x768] [--graine 3] [--captures dossier] [--clavier] [--oreille] [--pannes]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les activités, aux deux âges, de la première à la dernière manche,
// aux quatre tailles d'écran (390x844, 844x390 et 1024x768 au doigt, 1366x768 à la souris). À chaque manche : une erreur volontaire
// d'abord (quand elle est possible), puis la bonne réponse, donnée par le jeu (JeuMelodies.indice()).
// À chaque étape : aucune erreur JavaScript, cibles d'au moins 44 px, rien hors de l'écran, rien de recouvert, aucun texte coupé.
//   --lent         à la vraie vitesse (long : à réserver à une activité, avec --seul et --taille)
//   --partie i/n   ne joue qu'une part des 60 parties : « for i in 1 2 3 4; do node outils/jouer.js --partie $i/4 & done; wait »
//   --pannes       le reste : mémoire abîmée, sans paquet.js, sons, glisser, atelier, tiroirs, écran qui tourne, moins de mouvement
// Lance son propre serveur sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), chromium = require('playwright').chromium, M = require('../grands.js');
var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(__dirname, '..', '..'), CAPTURES = option('captures'), CLAVIER = !!option('clavier'), LENT = !!option('lent'), F = LENT ? 14 : 1, OREILLE = !!option('oreille'), GRAINE = option('graine') || '1', MIN = 44;
var TAILLES = String(option('taille') || (CLAVIER ? '1366x768' : '390x844d,844x390d,1024x768d,1366x768')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var echecs = [], faits = 0, base = '', nav, polices = 0;
function ok(v, quoi) { faits++; if (!v) { echecs.push(quoi); console.log('  ✗ ' + String(quoi).slice(0, 400)); } return v; }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg' };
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
async function ouvrir(o) {
  o = o || {}; var t = o.taille || [1024, 768, true];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, hasTouch: !!t[2], reducedMotion: o.calme ? 'reduce' : 'no-preference' }), page = await ctx.newPage(), err = [];
  page.on('pageerror', function (e) { err.push('erreur : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !/fonts\.g|ERR_|Failed to load/.test(m.text())) err.push('console : ' + m.text()); });
  if (o.sansPaquet) await page.route(/paquet\.js/, function (r) { r.abort(); });
  if (o.memo !== undefined) await page.addInitScript(function (m) { if (!sessionStorage.getItem('pose')) { localStorage.setItem('melodies-v1', m); sessionStorage.setItem('pose', '1'); } }, o.memo);
  if (o.avant) await page.addInitScript(o.avant);
  await page.goto(base + '/jeu-melodies/index.html?graine=' + (o.graine || GRAINE) + (o.lent ? '' : '&presse'));
  await page.waitForFunction(function () { return window.JeuMelodies; });
  try { await page.waitForFunction(function () { return document.fonts.check('800 20px "Baloo 2"'); }, null, { timeout: 3000 }); polices++; } catch (e) { /* sans réseau : police du système */ }
  return { ctx: ctx, page: page, err: err, doigt: !!t[2] };
}
// ce qu'on contrôle à chaque étape, dans la page
function controle(MIN) {
  var W = innerWidth, H = innerHeight, pb = [], ecran = document.body.dataset.ecran, sec = document.getElementById(ecran), de = document.documentElement;
  function vis(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && +s.opacity > 0.05; }
  function nom(e) { return (e.id ? '#' + e.id : e.tagName.toLowerCase() + '.' + String(e.getAttribute('class')).split(' ').join('.')) + ' « ' + (e.textContent || e.getAttribute('aria-label') || '').trim().slice(0, 24) + ' »'; }
  if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) pb.push('la page déborde : ' + de.scrollWidth + 'x' + de.scrollHeight);
  var cibles = [].slice.call(document.querySelectorAll('#barre a, #barre button, main button, main a, main [role="slider"]')).filter(vis), boites = [];
  cibles.forEach(function (e) {
    var w = e.offsetWidth, h = e.offsetHeight, r = e.getBoundingClientRect(), defile = e.closest('#liste');
    if (w < MIN - 0.6 || h < MIN - 0.6) pb.push('cible trop petite ' + w + 'x' + h + ' : ' + nom(e));
    if (!e.getAttribute('aria-label') && !e.textContent.trim()) pb.push('bouton sans nom : ' + nom(e));
    if (defile) { if (r.left < -1 || r.right > W + 1) pb.push('carte hors écran : ' + nom(e)); return; }
    if (r.left < -7 || r.top < -7 || r.right > W + 7 || r.bottom > H + 7) pb.push('cible hors écran : ' + nom(e) + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round));
    boites.push([e, r]);
  });
  boites.forEach(function (a, i) { boites.slice(i + 1).forEach(function (b) { var x = Math.min(a[1].right, b[1].right) - Math.max(a[1].left, b[1].left), y = Math.min(a[1].bottom, b[1].bottom) - Math.max(a[1].top, b[1].top); if (x > 5 && y > 5 && !/\b(non|sonne)\b/.test(a[0].className + ' ' + b[0].className) && !a[0].contains(b[0]) && !b[0].contains(a[0]) && !b[0].classList.contains('jette')) pb.push('deux cibles se chevauchent (' + Math.round(x) + 'x' + Math.round(y) + ') : ' + nom(a[0]) + ' et ' + nom(b[0])); }); });
  [].slice.call(sec.querySelectorAll('*')).concat([].slice.call(document.querySelectorAll('#barre *'))).forEach(function (e) {
    if (!vis(e) || e instanceof SVGElement || e.closest('.eclat')) return;
    if (![].some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.textContent.trim(); })) return;
    var r = e.getBoundingClientRect();
    if (!e.closest('#liste') && (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1)) pb.push('texte hors écran : ' + nom(e));
    if (e.clientWidth > 0 && (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + 3) && getComputedStyle(e).overflow !== 'visible') pb.push('texte coupé : ' + nom(e));
    var b = e.closest('button, .mission'), q = b && b.getBoundingClientRect(); if (q && b !== e && (r.left < q.left - 3 || r.right > q.right + 3 || r.top < q.top - 3 || r.bottom > q.bottom + 3) && !b.closest('.tiroir') && !e.closest('.ruban')) pb.push('texte qui sort de son bouton : ' + nom(e) + ' dans ' + nom(b));
    if (parseFloat(getComputedStyle(e).fontSize) < 11 && !e.closest('.ruban')) pb.push('texte trop petit : ' + nom(e));
  });
  if (ecran === 'jeu') {
    var bl = ['consigne', 'scene', 'bas'].map(function (id) { return document.getElementById(id); }).filter(vis).map(function (e) { return [e.id, e.getBoundingClientRect(), e]; });
    bl.forEach(function (a, i) {
      bl.slice(i + 1).forEach(function (b) { if (a[1].left < b[1].right - 2 && b[1].left < a[1].right - 2 && a[1].top < b[1].bottom - 2 && b[1].top < a[1].bottom - 2) pb.push('#' + a[0] + ' et #' + b[0] + ' se chevauchent'); });
      if (a[0] !== 'consigne') [].slice.call(a[2].children).forEach(function (c) { var x = c.getBoundingClientRect(); if (x.width && (x.left < a[1].left - 6 || x.right > a[1].right + 6 || x.top < a[1].top - 6 || x.bottom > a[1].bottom + 6) && !c.classList.contains('non')) pb.push(nom(c).slice(0, 40) + ' déborde de #' + a[0] + ' : ' + Math.round(x.width) + 'x' + Math.round(x.height) + ' dans ' + Math.round(a[1].width) + 'x' + Math.round(a[1].height)); });
    });
    [].slice.call(document.querySelectorAll('#scene .ruban .b')).forEach(function (b) { var x = b.getBoundingClientRect(), y = b.closest('.ruban').getBoundingClientRect(); if (!b.classList.contains('on') && !b.classList.contains('trou') && !b.classList.contains('ici') && !b.classList.contains('arrive') && (x.left < y.left - 4 || x.right > y.right + 4 || x.top < y.top - 6 || x.bottom > y.bottom + 6)) pb.push('bulle hors du ruban : ' + nom(b)); });
  }
  return pb;
}
async function verifier(S, ou) {
  var pb = await S.page.evaluate(controle, MIN); pb.forEach(function (p) { ok(false, ou + ' : ' + p); }); if (!pb.length) faits++;
  while (S.err.length) ok(false, ou + ' : ' + S.err.shift());
}
async function photo(S, nom) { if (CAPTURES) await S.page.screenshot({ path: path.join(CAPTURES, nom.replace(/[^a-z0-9]+/gi, '_') + '.png') }); }
async function agir(S, sel, ou, encore) {
  var p = await S.page.evaluate(function (sel) { var e = document.querySelector(sel); if (!e) return null; if (e.closest('#liste')) e.scrollIntoView({ block: 'center' }); var r = e.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2, v = document.elementFromPoint(x, y); return { x: x, y: y, libre: !!v && e.contains(v), inactif: !!e.disabled, qui: v ? v.id || v.className : '' }; }, sel);
  if (p && !p.libre && !encore) { await pause(380); return agir(S, sel, ou, true); }     // une bulle qui arrive, une carte qui tremble
  if (!ok(p, ou + ' : introuvable ' + sel) || !ok(!p.inactif, ou + ' : bouton inactif ' + sel)) return false;
  if (CLAVIER) { await S.page.evaluate(function (s) { document.querySelector(s).focus(); }, sel); await S.page.keyboard.press('Enter'); return true; }
  ok(p.libre, ou + ' : ' + sel + ' est recouvert par ' + p.qui);
  if (S.doigt) await S.page.touchscreen.tap(p.x, p.y); else await S.page.mouse.click(p.x, p.y);
  return true;
}
function etat(S) { return S.page.evaluate(function () { var j = window.JeuMelodies.jeu; return { ecran: document.body.dataset.ecran, i: j.i, bloque: j.bloque, erreurs: j.erreurs, t: j.T ? document.body.dataset.t : '', n: j.manches.length }; }); }
async function libre(S, i) { var e; for (var k = 0; k < 200 * F; k++) { e = await etat(S); if (!e.bloque || e.ecran !== 'jeu' || e.i !== i) return e; await pause(25); } return e; }
async function jouer(S, age, id, ou) {
  var k = M.ACTIVITES[age].findIndex(function (x) { return x.id === id; });
  await agir(S, '.mission[data-i="' + k + '"]', ou); await pause(60);
  var e = await etat(S), i, garde, d, z, faute;
  if (id === 'atelier') return atelier(S, age, ou);
  for (i = 0; i < e.n; i++) {
    var la = ou + ' m' + (i + 1); garde = 0; faute = false; e = await libre(S, i);
    if (!ok(e.ecran === 'jeu' && e.i === i, la + ' : pas à la bonne manche (' + e.ecran + ' ' + e.i + ')')) return;
    la += ' ' + e.t; await verifier(S, la + ' début'); await photo(S, la);
    while (garde++ < 60) {
      e = await libre(S, i); if (e.ecran !== 'jeu' || e.i !== i) break;
      d = await S.page.evaluate(function () { return window.JeuMelodies.indice(); }); if (!ok(d && d.bon, la + ' : pas de solution')) return;
      if (d.faux && !faute && !OREILLE) {
        faute = true; var av = e.erreurs;
        for (z = 0; z < d.faux.length; z++) { await agir(S, d.faux[z], la + ' (erreur voulue)'); await pause(30); }
        for (z = 0; z < 60 * F; z++) { e = await etat(S); if (e.erreurs > av || d.doux) break; await pause(25); }
        ok(e.i === i && (d.doux || e.erreurs === av + 1), la + ' : l’erreur voulue n’est pas comptée'); await verifier(S, la + ' après erreur'); await pause(LENT ? (d.doux ? 2600 : 900) : d.doux ? 220 : 90); continue;
      }
      if (d.rythme) { for (z = 0; z < d.fois; z++) { e = await etat(S); if (e.bloque || e.i !== i) break; await agir(S, d.bon[0], la); await pause(d.rythme); } continue; }
      for (z = 0; z < d.bon.length; z++) { if (!await agir(S, d.bon[z], la)) return; await pause(20); e = await etat(S); if (e.i !== i || e.ecran !== 'jeu') break; }
      if (garde === 3) { await pause(400); await verifier(S, la + ' en route'); }      // la bulle qui arrive est posée
    }
    ok(garde < 60, la + ' : manche sans fin');
  }
  for (z = 0; z < 100 * F; z++) { e = await etat(S); if (e.ecran === 'fete') break; await pause(30); }
  ok(e.ecran === 'fete', ou + ' : pas de fête à la fin'); await pause(120); await verifier(S, ou + ' fête'); await photo(S, ou + ' fete');
  var m = await S.page.evaluate(function (x) { var y = JSON.parse(localStorage.getItem('melodies-v1')); return { fait: y.fait[x[0]].indexOf(x[1]) >= 0, or: !!y.or[x[0]][x[1]], e: y.etoiles[x[0]][x[1]] }; }, [age, id]);
  ok(m.fait && m.e >= 1, ou + ' : la réussite n’est pas retenue'); if (OREILLE && M.ACTIVITES[age][k].oreille) ok(m.or && m.e === 3, ou + ' : l’oreille d’or n’est pas gagnée');
}
async function atelier(S, age, ou) {
  await pause(60); await verifier(S, ou + ' vide');
  var c, r, k;
  for (k = 0; k < 6; k++) {
    if (CLAVIER) { await S.page.focus('.col[data-c="' + k + '"]'); for (r = 0; r <= k; r++) await S.page.keyboard.press('ArrowUp'); continue; }
    c = await S.page.locator('.col[data-c="' + k + '"]').boundingBox(); var x = c.x + c.width / 2, y = c.y + c.height * (0.9 - k * 0.14);
    if (S.doigt) await S.page.touchscreen.tap(x, y); else await S.page.mouse.click(x, y);
  }
  ok(await S.page.locator('.col .b').count() === 6, ou + ' : six bulles attendues'); await verifier(S, ou + ' six bulles'); await photo(S, ou + ' bulles');
  for (k = 0; k < 5; k++) await agir(S, '[data-o="timbre"][data-v="' + k + '"]', ou);
  await agir(S, '[data-o="tempo"][data-v="2"]', ou); await agir(S, '[data-o="accomp"][data-v="3"]', ou);
  if (age !== 4) { await agir(S, '[data-o="part"][data-v="1"]', ou); await agir(S, '#de', ou); for (k = 0; k < 5; k++) await agir(S, '[data-o="plus"]', ou); var pl = await S.page.locator('.plan-a').evaluate(e => e.textContent); ok(pl.indexOf('ABBBBB') >= 0, ou + ' : le plan devrait être ABBBBB, on lit ' + pl); await verifier(S, ou + ' plan de six'); await photo(S, ou + ' plan'); await agir(S, '[data-o="oter"][data-v="2"]', ou); await agir(S, '[data-o="gamme"]', ou); await verifier(S, ou + ' sept notes'); }
  if (age !== 4) {                         // après l'écoute de toute la chanson (A d'abord), on doit retrouver la partie B
    await agir(S, '#jouer', ou); await pause(100); await agir(S, '#jouer', ou);
    ok(await S.page.locator('.ruban-a.pB').count() === 1 && await S.page.locator('[data-o="part"][data-v="1"].choisie').count() === 1, ou + ' : l’écoute a changé la partie choisie');
  }
  await agir(S, '#jouer', ou); await pause(100); await agir(S, '#gomme', ou); await agir(S, '#gomme', ou); ok(await S.page.locator('.col .b').count() > 3, ou + ' : la gomme ne rend pas la mélodie');
  await agir(S, '#garder', ou); await pause(250);
  if (age !== 4) { var e = await etat(S); ok(e.ecran === 'fete', ou + ' : garder un air ne donne pas la pièce'); await verifier(S, ou + ' fête'); await agir(S, '#encore', ou); await pause(80); }
  await agir(S, '#tiroirs', ou); await pause(60); await verifier(S, ou + ' tiroirs'); await photo(S, ou + ' tiroirs'); ok(await S.page.locator('[data-o="ouvrir"]').count() === 1, ou + ' : l’air gardé n’est pas dans le tiroir');
  await agir(S, '[data-o="ouvrir"]', ou); await pause(60); await agir(S, '#dedans', ou); await pause(120); await agir(S, '#maison', ou); await pause(80); ok(await S.page.locator('[data-air="moi"]').count() === 1, ou + ' : mon air n’est pas dans la boîte'); await verifier(S, ou + ' établi'); await agir(S, '[data-air="moi"]', ou); await pause(60); await photo(S, ou + ' etabli');
  while (S.err.length) ok(false, ou + ' : ' + S.err.shift());
}

/* ───────── les pannes et les cas rares ───────── */
var PANNES = {
  'mémoire abîmée': async function (ou) {
    for (var m of ['{', '[]', 'null', '{"fait":{"4":"x","7":[1,"echo","zzz"]},"airs":{"4":[{"parts":[["a"]]},7],"7":{"a":1}},"boite":{"7":{"parts":[[0,1,2]],"ordre":[9]}},"etoiles":3,"or":null,"paquets":[]}']) { var S = await ouvrir({ memo: m }); await agir(S, '#age7', ou); await agir(S, '#laBoite', ou); await agir(S, '.mission[data-i="7"]', ou); await agir(S, '#tiroirs', ou); await verifier(S, ou); await S.ctx.close(); }
  },
  'sans mémoire ni paquet': async function (ou) { var S = await ouvrir({ sansPaquet: true, calme: true, avant: function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } }); await agir(S, '#age4', ou); await agir(S, '.mission[data-i="5"]', ou); await pause(80); for (var k = 0; k < 4; k++) await agir(S, '.bul[data-n="' + [72, 76, 79, 81][k] + '"]', ou); await agir(S, '#valider', ou); await pause(300); await verifier(S, ou); await S.ctx.close(); },
  'le son attend un toucher': async function (ou) {
    var S = await ouvrir({ lent: true }); ok(await S.page.evaluate(function () { return JeuMelodies.contexte(); }) === 'aucun', ou + ' : le son démarre tout seul');
    await agir(S, '#age4', ou); ok(await S.page.evaluate(function () { return JeuMelodies.contexte(); }) === 'running', ou + ' : pas de son après un toucher');
    await agir(S, '#laBoite', ou); await pause(200); ok(await S.page.evaluate(function () { return JeuMelodies.enLecture() && document.querySelector('#laBoite').classList.contains('marche'); }), ou + ' : la boîte ne joue pas'); await agir(S, '#laBoite', ou); ok(!await S.page.evaluate(function () { return JeuMelodies.enLecture(); }), ou + ' : la boîte ne s’arrête pas');
    await agir(S, '#laBoite', ou); await agir(S, '#maison', ou); ok(!await S.page.evaluate(function () { return JeuMelodies.enLecture(); }), ou + ' : la musique continue après avoir quitté');
    // sans aucune voix installée, la musique doit quand même partir après la consigne
    await agir(S, '#age4', ou); await agir(S, '.mission[data-i="0"]', ou); var joue = false; for (var k = 0; k < 80 && !joue; k++) { joue = await S.page.evaluate(function () { return JeuMelodies.enLecture(); }); await pause(50); } ok(joue, ou + ' : la musique ne part pas après la consigne'); await S.ctx.close();
  },
  'à vitesse réelle, son coupé': async function (ou) {     // l'image doit suffire : le repère est là, même à l'oreille seule
    var S = await ouvrir({ lent: true, memo: '{"muet":true,"aveugle":true}' }); await agir(S, '#age4', ou); await agir(S, '.mission[data-i="3"]', ou);
    ok(!await S.page.evaluate(function () { return document.querySelector('#corps').classList.contains('cache'); }), ou + ' : les hauteurs sont cachées alors que le son est coupé');
    var vu = 0; for (var k = 0; k < 60; k++) { vu = Math.max(vu, await S.page.locator('.b.on').count()); if (vu) break; await pause(50); } ok(vu > 0, ou + ' : les bulles ne s’allument pas'); await S.ctx.close();
  },
  'glisser': async function (ou) {
    var S = await ouvrir({ taille: [1366, 768, false], lent: true }), g = S.page; await agir(S, '#age4', ou); await agir(S, '.mission[data-i="0"]', ou); await pause(150);
    var bon = await g.evaluate(function () { return JeuMelodies.jeu.manches[0].bon; }), a = await g.locator('.bulle-son').boundingBox(), b = await g.locator('.etage.' + bon).boundingBox();
    await g.mouse.move(a.x + a.width / 2, a.y + a.height / 2); await g.mouse.down(); await g.mouse.move(b.x + b.width / 2, b.y + b.height / 2, { steps: 6 }); await g.mouse.up(); await pause(80); ok(await g.evaluate(function () { return JeuMelodies.jeu.bloque; }), ou + ' : la bulle glissée n’est pas acceptée');
    await S.ctx.close();
  },
  'la manivelle qui tourne': async function (ou) {
    for (var but of ['lent', 'vite']) {
      var S = await ouvrir({ taille: [1366, 768, false] }), g = S.page; await g.addInitScript(function () { /* rien */ });
      await g.evaluate(function (but) { var v = Melodies.manches; Melodies.manches = function (a, id, r) { return v(a, id, r).filter(function (m) { return m.but === but; }); }; }, but);
      await agir(S, '#age4', ou); await agir(S, '.mission[data-i="2"]', ou); await pause(80);
      var c = await g.locator('.roue-m').boundingBox(), x = c.x + c.width / 2, y = c.y + c.height / 2, R = c.width * 0.42, pas = but === 'lent' ? 11 : 28; await g.mouse.move(x + R, y); await g.mouse.down();
      for (var q = 1; q < 400; q++) { await g.mouse.move(x + R * Math.cos(q * pas * Math.PI / 180), y + R * Math.sin(q * pas * Math.PI / 180)); await pause(but === 'lent' ? 140 : 35); if ((await etat(S)).ecran !== 'jeu' || (await etat(S)).bloque) break; }
      ok(q < 400, ou + ' : tourner (' + but + ') ne gagne pas'); await g.mouse.up(); await pause(300); while (S.err.length) ok(false, ou + ' : ' + S.err.shift()); await S.ctx.close();
    }
  },
  'atelier : glisser, clavier, six tiroirs, rechargement': async function (ou) {
    var S = await ouvrir({ taille: [1366, 768, false] }), g = S.page, k; await agir(S, '#age4', ou); await agir(S, '.mission[data-i="6"]', ou); await pause(60);
    var c = await g.locator('.col[data-c="2"]').boundingBox(), x = c.x + c.width / 2; await g.mouse.move(x, c.y + c.height - 8); await g.mouse.down(); await g.mouse.move(x, c.y + 8, { steps: 8 }); await g.mouse.up();
    ok(await g.getAttribute('.col[data-c="2"]', 'aria-valuenow') === '6', ou + ' : la note glissée n’est pas tout en haut'); await g.mouse.click(x, c.y + 8); ok(await g.getAttribute('.col[data-c="2"]', 'aria-valuenow') === '0', ou + ' : retoucher n’enlève pas la note');
    for (k = 0; k < 7; k++) { await agir(S, '#de', ou); await agir(S, '#garder', ou); await pause(40); if (k < 6) { await agir(S, '#tiroirs', ou); await agir(S, '#nouveau', ou); } }
    ok(await g.locator('[data-o="ouvrir"]').count() === 6 && /pleins/.test(await g.locator('#texte').evaluate(function (e) { return e.textContent; })), ou + ' : les tiroirs pleins ne préviennent pas'); await verifier(S, ou); await photo(S, 'tiroirs pleins');
    await agir(S, '[data-o="jeter"][data-v="1"]', ou); ok(await g.locator('[data-o="ouvrir"]').count() === 6, ou + ' : un air jeté sans confirmation'); await agir(S, '[data-o="jeter"][data-v="1"]', ou); ok(await g.locator('[data-o="ouvrir"]').count() === 5, ou + ' : le tiroir n’est pas vidé');
    await g.reload(); await agir(S, '#age4', ou); await agir(S, '.mission[data-i="6"]', ou); await agir(S, '#tiroirs', ou); ok(await g.locator('[data-o="ouvrir"]').count() === 5, ou + ' : les airs ne reviennent pas après rechargement'); while (S.err.length) ok(false, ou + ' : ' + S.err.shift()); await S.ctx.close();
  },
  'la page passe derrière': async function (ou) {      // en pleine musique, la partie ne doit jamais rester bloquée
    var S = await ouvrir({ lent: true }), g = S.page; await agir(S, '#age7', ou);
    await g.evaluate(function () { var v = Melodies.manches; Melodies.manches = function (a, id, r) { return v(a, id, r).filter(function (m) { return m.t === 'basse'; }); }; }); await agir(S, '.mission[data-i="6"]', ou); await pause(100);
    var d = await g.evaluate(function () { return JeuMelodies.indice().bon[0]; }); await agir(S, d, ou); await pause(100); ok((await etat(S)).bloque, ou + ' : la mesure ne joue pas');
    await g.evaluate(function () { Object.defineProperty(document, 'hidden', { configurable: true, get: function () { return true; } }); document.dispatchEvent(new Event('visibilitychange')); }); await pause(100); ok(!(await etat(S)).bloque && !await g.evaluate(function () { return JeuMelodies.enLecture(); }), ou + ' : la partie reste bloquée'); while (S.err.length) ok(false, ou + ' : ' + S.err.shift()); await S.ctx.close();
  },
  'écran qui tourne': async function (ou) { var S = await ouvrir({ taille: [390, 844, true] }); await agir(S, '#age7', ou); for (var i of [0, 1, 4, 5, 7]) { await S.page.setViewportSize({ width: 390, height: 844 }); await agir(S, '.mission[data-i="' + i + '"]', ou); await pause(200); await S.page.setViewportSize({ width: 844, height: 390 }); await pause(300); await verifier(S, ou + ' ' + i); await agir(S, '#maison', ou); await pause(40); } await S.ctx.close(); },
  'la boîte entière et les cartes': async function (ou) {
    var S = await ouvrir({ memo: '{"fait":{"4":["aigu","fort","vite","monte","pareil"]}}' }); await agir(S, '#age4', ou); await jouerRetour(S, ou); var a = await S.page.evaluate(function () { return JSON.parse(localStorage.getItem('cartes-album-4')).paquets; }); ok(a === 1, ou + ' : un paquet attendu, ' + a);
    ok(await S.page.locator('.cadeau a').count() === 1 && await S.page.locator('#boiteFete .creux').count() === 0, ou + ' : boîte réparée et paquet'); await photo(S, 'boite reparee'); await agir(S, '#retourEtabli', ou); await verifier(S, ou); await jouerRetour(S, ou); a = await S.page.evaluate(function () { return JSON.parse(localStorage.getItem('cartes-album-4')).paquets; }); ok(a === 1, ou + ' : le paquet est donné deux fois'); await S.ctx.close();
  }
};
function jouerRetour(S, ou) { return jouer(S, 4, 'bulles', ou); }

function grand() { try { if (!localStorage.getItem('joueurs-v1')) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: '12' }] })); } catch (e) { /* rien */ } }
async function enFile(l, n) { var k = 0; async function un() { while (k < l.length) { var f = l[k++]; try { await f(); } catch (e) { ok(false, 'panne du robot : ' + e.message.split('\n')[0]); } } } var p = []; for (var i = 0; i < n; i++) p.push(un()); await Promise.all(p); }
(async function () {
  var debut = Date.now(), s = await servir(), l = [], pt = /^(\d+)\/(\d+)$/.exec(option('partie') || '1/1'); if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  nav = await chromium.launch({ args: ['--autoplay-policy=user-gesture-required'] });
  if (option('pannes')) Object.keys(PANNES).forEach(function (n) { l.push(function () { return PANNES[n](n); }); });
  else TAILLES.forEach(function (t) { [4, 7, 9].forEach(function (a) {
    if (option('age') && +option('age') !== a) return;
    M.ACTIVITES[a].forEach(function (x) { if (option('seul') && option('seul') !== x.id) return; if (OREILLE && !x.oreille) return;
      l.push(async function () { var S = await ouvrir({ taille: t, lent: LENT, memo: OREILLE ? '{"aveugle":true}' : '{}', avant: a === 9 ? grand : null }), ou = t[0] + 'x' + t[1] + ' ' + a + ' ans ' + x.id; await verifier(S, ou + ' accueil'); await agir(S, '#age' + (a === 9 ? 7 : a), ou); await pause(40); if (a === 9) ok(await S.page.evaluate(function () { return document.body.dataset.serie; }) === '9', ou + ' : la porte devrait ouvrir la série la plus difficile'); await verifier(S, ou + ' établi'); await jouer(S, a, x.id, ou); await S.ctx.close(); });
    });
  }); });
  l = l.filter(function (_, i) { return i % +pt[2] === +pt[1] - 1; });
  await enFile(l, +(option('fils') || 3)); await nav.close(); s.close();
  console.log((echecs.length ? echecs.length + ' problème(s)' : 'Tout va bien') + ' : ' + l.length + ' parties, ' + faits + ' contrôles, ' + Math.round((Date.now() - debut) / 1000) + ' s' + (polices ? '' : ' (sans la police Baloo 2)'));
  process.exit(echecs.length ? 1 : 0);
})();
