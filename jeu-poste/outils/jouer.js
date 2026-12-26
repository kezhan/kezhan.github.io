#!/usr/bin/env node
// node outils/jouer.js [--captures dossier] [--seul activité] [--age 4] [--taille 390x844d,1366x768] [--police dossier]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les activités, aux deux âges, de la première à la dernière manche,
// au doigt (toucher, et glisser) et à la souris (cliquer, et glisser), aux quatre tailles d'écran, puis au clavier.
// À chaque manche : une erreur volontaire d'abord, puis la bonne réponse. Et à chaque étape : aucune erreur JavaScript,
// cibles tactiles >= 44 px, rien hors de l'écran, rien qui se chevauche, aucun texte coupé. Puis les pannes
// (mémoire abîmée ou interdite, pas de paquet.js, pas de voix, moins de mouvement, écran qu'on tourne en pleine manche).
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), SEUL = option('seul'), AGE = option('age'), POLICE = option('police');
var TAILLES = [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false]];
if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (t) { var m = /^(\d+)x(\d+)(d?)$/.exec(t); return [+m[1], +m[2], !!m[3]]; });
if (option('pannes')) TAILLES = [];
var P = require(path.join(__dirname, '..', 'grands.js'));

var echecs = [], nbControles = 0;
function ok(c, msg) { nbControles++; if (!c) { if (echecs.indexOf(msg) < 0) { echecs.push(msg); console.log('   ✗ ' + msg); } } return !!c; }

var TYPES = { '.html': 'text/html; charset=utf-8', '.js': 'text/javascript; charset=utf-8', '.css': 'text/css; charset=utf-8', '.jpg': 'image/jpeg', '.png': 'image/png', '.svg': 'image/svg+xml' };
var serveur = http.createServer(function (req, res) {
  var u = decodeURIComponent(req.url.split('?')[0]); if (u.slice(-1) === '/') u += 'index.html';
  var f = path.join(RACINE, u);
  if (f.indexOf(RACINE) !== 0 || !fs.existsSync(f) || fs.statSync(f).isDirectory()) { res.writeHead(404); res.end(); return; }
  res.writeHead(200, { 'Content-Type': TYPES[path.extname(f)] || 'application/octet-stream' }); res.end(fs.readFileSync(f));
});

async function ouvrir(nav, base, t, o) {
  o = o || {};
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, hasTouch: t[2], isMobile: false, deviceScaleFactor: 1, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage();
  page.nom = t[0] + '×' + t[1] + (t[2] ? ' doigt' : ' souris');
  page.doigt = t[2];
  page.on('pageerror', function (e) { ok(false, page.nom + ' : erreur JavaScript : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error') ok(false, page.nom + ' : erreur console : ' + m.text()); });
  await page.route(/fonts\.googleapis\.com/, function (r) {
    r.fulfill({ status: 200, contentType: 'text/css', body: POLICE ? '@font-face{font-family:"Baloo 2";font-weight:500 800;src:url(https://fonts.gstatic.com/baloo.woff2) format("woff2");}' : '' });
  });
  await page.route(/fonts\.gstatic\.com/, function (r) { if (POLICE) r.fulfill({ status: 200, contentType: 'font/woff2', headers: { 'Access-Control-Allow-Origin': '*' }, body: fs.readFileSync(path.join(POLICE, 'baloo.woff2')) }); else r.abort(); });
  if (o.sansPaquet) await page.route(/paquet\.js/, function (r) { r.fulfill({ status: 200, contentType: 'text/javascript', body: '' }); });
  await page.addInitScript(function (o) {
    window.print = function () { window.__imprime = (window.__imprime || 0) + 1; };
    if (o.sansVoix) { try { delete window.speechSynthesis; Object.defineProperty(window, 'speechSynthesis', { value: undefined }); } catch (e) { /* rien */ } }
    if (o.sansMemoire) { try { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); } catch (e) { /* rien */ } }
    if (o.memoire !== undefined) { try { if (!sessionStorage.getItem('pose')) { localStorage.setItem('poste-v1', o.memoire); sessionStorage.setItem('pose', '1'); } } catch (e) { /* rien */ } }
  }, o);
  await page.goto(base + '/jeu-poste/index.html?presse&graine=' + (o.graine || 1) + (o.tout === false ? '' : '&tout'));
  if (POLICE) await page.evaluate(function () { return document.fonts.ready; });
  return page;
}

// tout ce qui doit être vrai à chaque instant du jeu
async function controler(page, ou) {
  await page.evaluate(function () { return Promise.all(document.getAnimations().filter(function (a) { var t = a.effect && a.effect.getComputedTiming(); return t && isFinite(t.endTime) && t.endTime < 3000; }).map(function (a) { return a.finished.catch(function () {}); })); });
  var soucis = await page.evaluate(function () {
    var r = [], W = innerWidth, H = innerHeight, ecran = document.body.dataset.ecran;
    function vu(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && s.opacity !== '0'; }
    function nom(e) { return e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') + (e.className && typeof e.className === 'string' ? '.' + e.className.trim().split(/\s+/).join('.') : '') + (e.dataset && e.dataset.i !== undefined ? '[' + e.dataset.i + ']' : ''); }
    function defile(e) { for (var p = e.parentElement; p; p = p.parentElement) { var o = getComputedStyle(p).overflowY; if ((o === 'auto' || o === 'scroll') && p.scrollHeight > p.clientHeight + 1) return p; } return null; }
    if (document.documentElement.scrollWidth > W + 1) r.push('la page déborde en largeur (' + document.documentElement.scrollWidth + ' > ' + W + ')');
    var section = document.querySelector('main > section:not([hidden])'), tous = [].slice.call(document.querySelectorAll('#barre *, #barre')).concat([].slice.call(section.querySelectorAll('*')));
    tous.forEach(function (e) {
      if (!vu(e) || e.closest('.eclat, .fantome, .part, svg') || e.tagName === 'BR') return;
      var b = e.getBoundingClientRect(); if (b.width < 1 || b.height < 1) return;
      var d = defile(e);
      if (b.left < -1 || b.right > W + 1) r.push('hors de l’écran en largeur : ' + nom(e) + ' (' + Math.round(b.left) + '…' + Math.round(b.right) + ')');
      if (!d && (b.top < -1 || b.bottom > H + 1)) r.push('hors de l’écran en hauteur : ' + nom(e) + ' (' + Math.round(b.top) + '…' + Math.round(b.bottom) + ')');
      // les cibles
      if ((e.tagName === 'BUTTON' || e.tagName === 'A' || e.tagName === 'INPUT' || e.tagName === 'TEXTAREA') && (b.width < 43.5 || b.height < 43.5)) r.push('cible trop petite : ' + nom(e) + ' ' + Math.round(b.width) + '×' + Math.round(b.height));
      // le texte coupé ou qui sort de sa boîte
      var aTexte = [].some.call(e.childNodes, function (n) { return n.nodeType === 3 && n.textContent.trim(); });
      if (aTexte) {
        if (e.scrollWidth > e.clientWidth + 1 && e.clientWidth > 0 && getComputedStyle(e).display !== 'inline') r.push('texte coupé en largeur : ' + nom(e) + ' « ' + e.textContent.trim().slice(0, 30) + ' »');
        var boite = e.parentElement && e.parentElement.closest('button, .env, .carton-lu, .bande, .carton, .calcul, .lecon, .ma-carte, .feuille, #consigne, .carte-ecrite');
        if (boite && boite !== e) {
          var c = boite.getBoundingClientRect(), g = document.createRange(); g.selectNodeContents(e); var t = g.getBoundingClientRect();
          if (t.width && (t.left < c.left - 2 || t.right > c.right + 2 || t.top < c.top - 2 || t.bottom > c.bottom + 2)) r.push('texte qui sort de sa boîte : ' + nom(e) + ' dans ' + nom(boite) + ' « ' + e.textContent.trim().slice(0, 30) + ' »');
        }
      }
    });
    if (ecran === 'jeu') {
      // la scène et le bas tiennent dans leur place, et les boutons ne se chevauchent pas
      ['#scene', '#bas'].forEach(function (s) {
        var z = document.querySelector(s); if (!vu(z)) return; var c = z.getBoundingClientRect();
        if (getComputedStyle(z).overflowY === 'auto') return;
        [].forEach.call(z.children, function (e) { var b = e.getBoundingClientRect(); if (b.left < c.left - 2 || b.right > c.right + 2 || b.top < c.top - 2 || b.bottom > c.bottom + 2) r.push(s + ' déborde : ' + nom(e) + ' ' + Math.round(b.width) + '×' + Math.round(b.height) + ' dans ' + Math.round(c.width) + '×' + Math.round(c.height)); });
      });
      var bs = [].filter.call(document.querySelectorAll('#corps button'), vu).map(function (e) { return { e: e, b: e.getBoundingClientRect() }; });
      bs.forEach(function (x, i) { bs.slice(i + 1).forEach(function (y) {
        if (x.e.contains(y.e) || y.e.contains(x.e)) return;
        var w = Math.min(x.b.right, y.b.right) - Math.max(x.b.left, y.b.left), h = Math.min(x.b.bottom, y.b.bottom) - Math.max(x.b.top, y.b.top);
        if (w > 3 && h > 3) r.push('boutons qui se chevauchent : ' + nom(x.e) + ' et ' + nom(y.e) + ' (' + Math.round(w) + '×' + Math.round(h) + ')');
      }); });
      var t = document.getElementById('texte'); if (!t.textContent.trim()) r.push('consigne vide');
      if (/undefined|NaN|\[object/.test(document.getElementById('jeu').textContent)) r.push('texte cassé à l’écran');
    }
    return r;
  });
  soucis.forEach(function (s) { ok(false, page.nom + ' · ' + ou + ' : ' + s); });
}

async function toucher(page, sel) {
  var e = page.locator(sel).first();
  ok(await e.count() > 0, page.nom + ' : introuvable ' + sel);
  if (!(await e.count())) return;
  if (page.doigt) await e.tap({ timeout: 4000 }); else await e.click({ timeout: 4000 });
}
async function centre(page, sel) { var b = await page.locator(sel).first().boundingBox(); return { x: b.x + b.width / 2, y: b.y + b.height / 2 }; }
async function glisser(page, de, vers) {
  var a = await centre(page, de), z = await centre(page, vers), i, n = 8;
  if (page.doigt) {
    var cdp = page.cdp || (page.cdp = await page.context().newCDPSession(page));
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: a.x, y: a.y, id: 1 }] });
    for (i = 1; i <= n; i++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: a.x + (z.x - a.x) * i / n, y: a.y + (z.y - a.y) * i / n, id: 1 }] });
    await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  } else {
    await page.mouse.move(a.x, a.y); await page.mouse.down();
    for (i = 1; i <= n; i++) await page.mouse.move(a.x + (z.x - a.x) * i / n, a.y + (z.y - a.y) * i / n);
    await page.mouse.up();
  }
}
async function faire(page, pas) {
  for (var i = 0; i < pas.length; i++) {
    if (typeof pas[i] === 'string') await toucher(page, pas[i]);
    else if (pas[i].ecrit) await page.fill(pas[i].ecrit[0], pas[i].ecrit[1]);
  }
}
function etat(page) { return page.evaluate(function () { return window.PosteEssai.etat(); }); }
async function indice(page) {
  for (var k = 0; k < 200; k++) {
    var x = await page.evaluate(function () { var e = window.PosteEssai.etat(); return e.ecran === 'jeu' ? window.PosteEssai.indice() : 'fini'; });
    if (x) return x; await page.waitForTimeout(30);
  }
  ok(false, page.nom + ' : le jeu reste bloqué'); return 'fini';
}

// une activité, de la première à la dernière manche : une erreur exprès, puis la bonne réponse
async function jouerActivite(page, age, k, glisse) {
  var m = P.ACTIVITES[age][k], ou = age + ' ans · ' + m.id, erreursFaites = 0, dejaFaux = {}, tours = 0, nGlisse = 0;
  await toucher(page, '.mission[data-i="' + k + '"]');
  ok((await etat(page)).ecran === 'jeu', page.nom + ' · ' + ou + ' : l’activité ne s’ouvre pas');
  await controler(page, ou + ' (début)');
  while (tours++ < 120) {
    var x = await indice(page); if (x === 'fini') break;
    var e = await etat(page), cle = e.i + ':' + (await page.evaluate(function () { return document.getElementById('corps').dataset.vue; }));
    if (CAPTURES && !dejaFaux[cle + 'c']) { dejaFaux[cle + 'c'] = 1; await page.screenshot({ path: path.join(CAPTURES, [page.nom.replace(/[× ]/g, '-'), age, (k < 10 ? '0' : '') + k + m.id, e.i, cle.split(':')[1] || 'x'].join('_') + '.png') }); }
    if (x.faux && !dejaFaux[cle]) {
      dejaFaux[cle] = 1; var avant = e.erreurs;
      await faire(page, x.faux); await page.waitForTimeout(60);
      var apres = await etat(page);
      if (apres.erreurs !== avant + 1 && process.env.DEBOGUE) { console.log(JSON.stringify(x), JSON.stringify(e), JSON.stringify(apres), await page.locator('#texte').textContent()); await page.screenshot({ path: process.env.DEBOGUE }); }
      ok(apres.erreurs === avant + 1, page.nom + ' · ' + ou + ' manche ' + e.i + ' : la mauvaise réponse n’est pas comptée');
      ok(apres.i === e.i && apres.ecran === 'jeu', page.nom + ' · ' + ou + ' manche ' + e.i + ' : la mauvaise réponse fait avancer');
      erreursFaites++;
      await controler(page, ou + ' manche ' + e.i + ' (après une erreur)');
      await page.waitForTimeout(140);
      continue;
    }
    if (glisse && x.glisse && (nGlisse++ % 2 === 0)) await glisser(page, x.glisse[0], x.glisse[1]); else await faire(page, x.bon);
    await page.waitForTimeout(40);
    await controler(page, ou + ' manche ' + e.i);
  }
  var fin = await etat(page);
  ok(fin.ecran === 'fete', page.nom + ' · ' + ou + ' : pas de fête à la fin (reste à la manche ' + fin.i + ')');
  ok(fin.erreurs === erreursFaites, page.nom + ' · ' + ou + ' : ' + fin.erreurs + ' erreurs comptées pour ' + erreursFaites + ' faites');
  await controler(page, ou + ' (fête)');
  if (CAPTURES) await page.screenshot({ path: path.join(CAPTURES, [page.nom.replace(/[× ]/g, '-'), age, (k < 10 ? '0' : '') + k + m.id, 'fete'].join('_') + '.png') });
  if (m.id === 'atelier') ok(await page.evaluate(function () { var g = null; try { g = localStorage.getItem('poste-v1'); } catch (e) { return window.__imprime === 1; } return window.__imprime === 1 && (/Merci pour le beau colis/.test(g) || !/"fait"/.test(g || '')); }), page.nom + ' : l’atelier garde et imprime la lettre');
  await toucher(page, '#versBureau');
}

async function partie(nav, base, t, o) {
  var page;
  for (var age of [4, 7, 9]) {
    if (AGE && +AGE !== age) continue;
    page = await ouvrir(nav, base, t, o);
    await controler(page, 'accueil');
    if (CAPTURES) await page.screenshot({ path: path.join(CAPTURES, page.nom.replace(/[× ]/g, '-') + '_accueil.png') });
    await toucher(page, '#age' + Math.min(age, 7));
    if (age === 9) await toucher(page, '#plusDifficile');   // ?tout : l'escalier est ouvert
    ok(await page.evaluate(function () { return +document.body.dataset.serie; }) === age, page.nom + ' : la série ouverte n’est pas ' + age);
    await controler(page, 'bureau ' + age);
    if (CAPTURES) await page.screenshot({ path: path.join(CAPTURES, page.nom.replace(/[× ]/g, '-') + '_bureau' + age + '.png') });
    for (var k = 0; k < P.ACTIVITES[age].length; k++) {
      if (SEUL && P.ACTIVITES[age][k].id !== SEUL) continue;
      await jouerActivite(page, age, k, true);
    }
    if (!SEUL) {
      ok(await page.evaluate(function (a) { var m = JSON.parse(localStorage.getItem('poste-v1')); return m.fait[a].length; }, age) === P.ACTIVITES[age].length, page.nom + ' : toutes les activités de ' + age + ' ans sont notées');
      ok(await page.evaluate(function (a) { var m = JSON.parse(localStorage.getItem('cartes-album-' + a) || '{}'); return m.paquets || 0; }, Math.min(age, 7)) === Math.floor(P.ACTIVITES[age].length / 3), page.nom + ' : les paquets de cartes de ' + age + ' ans');
      await controler(page, 'bureau ' + age + ' (tout fait)');
      if (CAPTURES) await page.screenshot({ path: path.join(CAPTURES, page.nom.replace(/[× ]/g, '-') + '_bureau' + age + '_fin.png') });
    }
    await page.context().close();
  }
}
// le clavier seul : Tab et Entrée, du choix de l'âge jusqu'à la fête
async function auClavier(nav, base) {
  var page = await ouvrir(nav, base, [1366, 768, false], {});
  page.nom = 'clavier';
  async function entrer(sel) { await page.focus(sel); await page.keyboard.press('Enter'); }
  await page.keyboard.press('Tab');
  await entrer('#age7');
  for (var id of ['codes', 'peser', 'tournee', 'cartepostale']) {
    var k = P.ACTIVITES[7].findIndex(function (m) { return m.id === id; });
    await entrer('.mission[data-i="' + k + '"]');
    for (var tours = 0; tours < 80; tours++) {
      var x = await indice(page); if (x === 'fini') break;
      for (var s of x.bon) { if (typeof s === 'string') { await page.focus(s); ok(await page.evaluate(function () { var a = document.activeElement; return a && a.matches(':focus-visible'); }), 'clavier : le bouton choisi se voit (' + s + ')'); await page.keyboard.press(tours % 2 ? ' ' : 'Enter'); } }
      await page.waitForTimeout(40);
    }
    ok((await etat(page)).ecran === 'fete', 'clavier : ' + id + ' se joue au clavier jusqu’à la fête');
    await page.keyboard.press('Escape');
    ok((await etat(page)).ecran === 'bureau', 'clavier : Échap ramène au bureau');
  }
  await page.context().close();
}

// les pannes : le jeu doit marcher quand même
async function pannes(nav, base) {
  var cas = [
    ['mémoire interdite', { sansMemoire: true }], ['mémoire abîmée', { memoire: '{"fait":{"4":"oui","7":[null,"zzz","codes","codes"]},"etoiles":7,"paquets":[1],"lettre":{"corps":42},"muet":"non"}' }], ['mémoire illisible', { memoire: '{{{' }],
    ['sans paquet.js', { sansPaquet: true }], ['sans voix', { sansVoix: true }], ['moins de mouvement', { calme: true }]
  ];
  for (var c of cas) {
    var page = await ouvrir(nav, base, [1024, 768, true], c[1]); page.nom = c[0];
    await toucher(page, '#age4');
    for (var k of [0, 1, 2]) await jouerActivite(page, 4, k, false);
    await page.context().close();
    page = await ouvrir(nav, base, [390, 844, true], c[1]); page.nom = c[0] + ' (7 ans)';
    await toucher(page, '#age7');
    await jouerActivite(page, 7, 9, false);
    await page.context().close();
  }
  // tourner l'écran en pleine manche : tout se redessine, rien ne se perd
  var p = await ouvrir(nav, base, [390, 844, true], {}); p.nom = 'écran qu’on tourne';
  for (var age of [4, 7]) {
    await toucher(p, '#age' + age);
    for (var k2 = 0; k2 < P.ACTIVITES[age].length; k2++) {
      await p.setViewportSize({ width: 390, height: 844 });
      await toucher(p, '.mission[data-i="' + k2 + '"]');
      var x = await indice(p); if (x !== 'fini' && x.bon.length > 1 && typeof x.bon[0] === 'string' && !/valider|effacer/.test(x.bon[0])) await toucher(p, x.bon[0]);
      await p.setViewportSize({ width: 844, height: 390 }); await p.waitForTimeout(160);
      await controler(p, age + ' ans · ' + P.ACTIVITES[age][k2].id + ' (couché)');
      await p.setViewportSize({ width: 600, height: 600 }); await p.waitForTimeout(160);
      await controler(p, age + ' ans · ' + P.ACTIVITES[age][k2].id + ' (carré)');
      await toucher(p, '#maison');
    }
    await toucher(p, '#maison');
  }
  await p.context().close();
  // sans ?tout : les cadenas s'ouvrent au fur et à mesure, et la mémoire tient d'une visite à l'autre
  var q = await ouvrir(nav, base, [1024, 768, true], { tout: false }); q.nom = 'progression';
  await toucher(q, '#age4');
  ok(await q.locator('.mission:disabled').count() === P.ACTIVITES[4].length - 2, 'progression : deux activités ouvertes au départ');
  await jouerActivite(q, 4, 1, false);
  ok(await q.locator('.mission:disabled').count() === P.ACTIVITES[4].length - 3, 'progression : une activité de plus s’ouvre');
  await q.reload();
  await toucher(q, '#age4');
  ok(await q.locator('.mission.faite').count() === 1, 'progression : l’activité réussie est retenue après rechargement');
  await q.context().close();
}

(async function () {
  await new Promise(function (r) { serveur.listen(0, '127.0.0.1', r); });
  var base = 'http://127.0.0.1:' + serveur.address().port, nav = await chromium.launch(), debut = Date.now();
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  for (var t of TAILLES) { console.log('· ' + t[0] + '×' + t[1] + (t[2] ? ' au doigt' : ' à la souris')); await partie(nav, base, t, {}); }
  if (!SEUL && (!option('taille') || option('pannes'))) { console.log('· au clavier'); await auClavier(nav, base); console.log('· les pannes'); await pannes(nav, base); }
  await nav.close(); serveur.close();
  console.log((echecs.length ? echecs.length + ' ÉCHEC(S)' : 'Tout est bon') + ' — ' + nbControles + ' contrôles en ' + Math.round((Date.now() - debut) / 1000) + ' s');
  process.exit(echecs.length ? 1 : 0);
})().catch(function (e) { console.error(e); process.exit(1); });
