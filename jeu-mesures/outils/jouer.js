#!/usr/bin/env node
// node outils/jouer.js [--vite] [--captures dossier] [--graines n] [--seul etabli]
// Joue vraiment au jeu dans Chromium (Playwright) : tous les établis des six étapes, du premier au dernier défi,
// à la souris et au doigt, aux quatre tailles d'écran (390x844, 844x390, 1024x768, 1366x768). Les gestes sont de vrais
// gestes : on fait glisser la règle, le mètre ruban, les masses, on garde le doigt sur le robinet…
// Puis les bêtises d'un enfant (mauvaises réponses, touches très rapides, retour en plein défi, rechargement), le clavier,
// les pannes (mémoire interdite, pas de paquet.js, pas de voix) et une sauvegarde abîmée.
// À chaque défi : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, aucun texte qui déborde.
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
//   --vite      une seule taille (1024x768, souris) et une seule graine
//   --captures  enregistre une image de chaque défi dans le dossier donné
//   --graines   nombre de tirages différents par taille d'écran (2 par défaut)
//   --seul      ne joue que les établis nommés (regle,masses…)
//   --etape     ne joue que ces étapes : 0,1,2 (0 : la maternelle)
//   --en        la page anglaise (ses établis, son ordre, ses unités)
//   --taille    seulement ces tailles : 390x844d,1366x768 (d : au doigt)
//   --presse    sans les attentes entre deux défis
//   --scenes    seulement les scènes « comme un enfant »
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), VITE = !!option('vite'), SEUL = option('seul'), ETAPE = option('etape'), EN = !!option('en'), GRAINES = +(option('graines') || 2);
// [largeur, hauteur, au doigt ?]
var TAILLES = VITE ? [[1024, 768, false]] : [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false], [1024, 768, false], [390, 844, false]];
if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });     // --taille 390x844d,1366x768 (d : au doigt)
var PRESSE = !!option('presse');                    // --presse : sans les attentes entre deux défis (le jeu est ouvert avec ?presse)
var MIN = 44;

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; quoi = String(quoi).slice(0, 330); if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function dit(s) { console.log(s); }

/* ───────── le serveur ───────── */
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png', svg: 'image/svg+xml', json: 'application/json' };
function servir() {
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]); if (p.slice(-1) === '/') p += 'index.html';
      var f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      fs.readFile(f, function (err, d) {
        if (err) { r.writeHead(404); r.end('absent'); return; }
        r.writeHead(200, { 'Content-Type': TYPES[path.extname(f).slice(1)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d);
      });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}

/* ───────── ouvrir une page ───────── */
// o : { taille, calme, sansPaquet, init (fonction lancée avant le jeu), memo (sauvegarde à poser), requete }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || [1024, 768, false];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: o.dpr || 1, hasTouch: !!t[2], reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error') erreurs.push('console.error : ' + m.text()); });
  // les polices viennent d'un autre site : on ne dépend pas du réseau pour l'essai
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });
  if (o.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.abort(); });
  if (EN) await page.addInitScript(function () { try { localStorage.setItem('joueurs-langue', '{"l":"en"}'); } catch (e) { /* mémoire interdite : la page reste en français */ } });
  if (o.init) await page.addInitScript(o.init);
  if (o.memo) await page.addInitScript(function (m) { if (!sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', '1'); localStorage.setItem('mesures-v1', m); } }, typeof o.memo === 'string' ? o.memo : JSON.stringify(o.memo));
  await page.goto(base + 'jeu-mesures/' + (o.requete || ''));
  await page.waitForFunction(function () { return window.Mesures && window.Mesures.jeu && document.body.dataset.ecran === 'accueil'; });
  var j = { ctx: ctx, page: page, erreurs: erreurs, tactile: !!t[2], taille: t, cdp: null,
    erreursJeu: function () { return erreurs.filter(function (e) { return !(o.sansPaquet && /Failed to load resource/.test(e)); }); } };
  if (j.tactile) j.cdp = await ctx.newCDPSession(page);
  return j;
}
function pause(page, ms) { return page.waitForTimeout(ms); }
function ecran(page) { return page.evaluate(function () { return document.body.dataset.ecran; }); }

/* ───────── les gestes ───────── */
async function touche(j, x, y) { if (j.tactile) await j.page.touchscreen.tap(x, y); else await j.page.mouse.click(x, y); }
async function appui(j, x, y) {
  if (j.tactile) await j.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: x, y: y, id: 1 }] });
  else { await j.page.mouse.move(x, y); await j.page.mouse.down(); }
}
async function bouge(j, x, y) {
  if (j.tactile) await j.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: x, y: y, id: 1 }] });
  else await j.page.mouse.move(x, y);
}
async function leve(j) {
  if (j.tactile) await j.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  else await j.page.mouse.up();
}
async function glisse(j, a, b, pas) {
  pas = pas || 8;
  await appui(j, a.x, a.y);
  for (var i = 1; i <= pas; i++) { await bouge(j, a.x + (b.x - a.x) * i / pas, a.y + (b.y - a.y) * i / pas); await pause(j.page, 12); }
  await pause(j.page, 30);
  await leve(j);
  await pause(j.page, 40);
}
async function clic(j, sel) { var l = j.page.locator(sel).first(); if (j.tactile) await l.tap({ force: true }); else await l.click({ force: true }); }     // force : un bouton qui palpite n'est jamais « stable »
// le milieu d'une zone de la scène (en pixels de la page), et l'origine de la scène
function milieu(page, id) {
  return page.evaluate(function (id) {
    var e = document.querySelector('#sv [data-id="' + id + '"] .zone'); if (!e) return null;
    var r = e.getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2, w: r.width, h: r.height };
  }, id);
}
function scene(page) { return page.evaluate(function () { var r = document.getElementById('sv').getBoundingClientRect(); return { x: r.left, y: r.top, w: r.width, h: r.height }; }); }
function etat(page) { return page.evaluate(function () { var e = window.Mesures.encours, J = window.Mesures.jeu; return { d: e.d, S: JSON.parse(JSON.stringify(e.S)), k: J.k, bloque: J.bloque, essais: J.essais, sol: window.Mesures.resoudre(e.d) }; }); }
async function toucheZone(j, id) { var m = await milieu(j.page, id); if (!m) throw new Error('zone absente : ' + id); await touche(j, m.x, m.y); await pause(j.page, 40); }
async function tenir(j, quoi, jusqua, max) {         // garder le doigt sur un bouton jusqu'à ce que la condition soit vraie
  var b = await j.page.locator('[data-tenir="' + quoi + '"]').boundingBox();
  await appui(j, b.x + b.width / 2, b.y + b.height / 2);
  try { await j.page.waitForFunction(jusqua.f, jusqua.a, { timeout: max || 9000, polling: 16 }); } finally { await leve(j); }
  await pause(j.page, 50);
}
async function bref(j, quoi, ms) {
  var b = await j.page.locator('[data-tenir="' + quoi + '"]').boundingBox();
  await appui(j, b.x + b.width / 2, b.y + b.height / 2); await pause(j.page, ms || 40); await leve(j); await pause(j.page, 60);
}
async function taper(j, sol) {                        // écrire la réponse sur le pavé de chiffres
  for (var c = 0; c < sol.rep.length; c++) {
    if (sol.rep.length > 1) await clic(j, '.champ[data-v="' + c + '"]');
    var t = String(sol.rep[c]);
    for (var i = 0; i < t.length; i++) await clic(j, '.pave [data-a="chiffre"][data-v="' + t[i] + '"]');
  }
  await clic(j, '.pave [data-a="ok"]');
}
async function accosterRegle(j) {                     // faire glisser la règle : le zéro au bout, juste sous l'objet
  var x = await etat(j.page), g = x.S.g, o = await scene(j.page);
  var de = { x: o.x + g.zx + g.b.gauche + g.b.largeur * 0.5, y: o.y + g.ry + g.b.haut * 0.6 };
  var vers = { x: de.x + (g.xo + g.accX * g.e - g.zx) + 2, y: de.y + (g.accY - g.ry) - 3 };      // un peu à côté : l'aimant doit finir le travail
  await glisse(j, de, vers, 10);
  x = await etat(j.page);
  ok(Math.abs(x.S.rx - x.S.g.accX) < 1e-6 && Math.abs(x.S.ry * x.S.g.h - x.S.g.accY) < 1e-6, 'la règle ne s’est pas posée au zéro (' + x.d.act + ' ' + x.d.k + ', rx=' + x.S.rx + ')');
}

/* ───────── jouer juste un défi ───────── */
async function faire(j, x) {
  var d = x.d, sol = x.sol, page = j.page, i, m, o, g, S;
  if (!sol) throw new Error('pas de solution pour ' + d.type);
  switch (d.type) {
    case 'touche': case 'bocaux': await toucheZone(j, 'o' + sol.choix); break;
    case 'vie': await clic(j, '.carte2[data-v="' + sol.choix + '"]'); break;
    case 'compare': await clic(j, '.choix[data-v="' + sol.choix + '"]'); break;
    case 'ranger':
      for (i = 0; i < sol.places.length; i++) {
        if ((i + d.k) % 2) await toucheZone(j, 'o' + sol.places[i]);
        else { m = await milieu(page, 'o' + sol.places[i]); o = await milieu(page, 'p' + i); await glisse(j, m, o); }
      }
      break;
    case 'cubes':
      m = await milieu(page, 'tas'); o = await milieu(page, 'rail');
      await glisse(j, m, o);
      for (i = 1; i < d.n; i++) await toucheZone(j, 'tas');
      await toucheZone(j, 'tas'); await toucheZone(j, 'moins');               // un de trop, on l'enlève
      S = (await etat(page)).S; ok(S.poses === d.n, 'cubes : ' + S.poses + ' posés au lieu de ' + d.n);
      await clic(j, '.nombres [data-v="' + d.n + '"]');
      break;
    case 'circuit':
      if (d.k % 2) await toucheZone(j, 'o' + sol.choix);
      else { m = await milieu(page, 'o' + sol.choix); o = await scene(page); S = (await etat(page)).S; await glisse(j, m, { x: o.x + S.g.xg + S.g.tr / 2, y: o.y + S.g.ty }); }
      break;
    case 'lourd':
      m = await milieu(page, 'o0'); o = await scene(page);
      await glisse(j, m, { x: o.x + o.w * 0.3, y: o.y + o.h * 0.35 });
      await toucheZone(j, 'o1');
      await page.waitForSelector('.choix.image');
      await pause(page, 500);
      await clic(j, '.choix[data-v="' + sol.choix + '"]');
      break;
    case 'billes':
      for (i = 0; i < d.n + 1; i++) await toucheZone(j, 'plus');
      await toucheZone(j, 'moins');
      break;
    case 'remplir':
      S = x.S;
      if (S.niv < d.cible - d.tol / 2) await tenir(j, 'robinet', { f: function (c) { return window.Mesures.encours.S.niv >= c; }, a: d.cible >= 1 ? 0.99 : d.cible - 0.01 });
      else if (S.niv > d.cible + d.tol / 2) await tenir(j, 'bonde', { f: function (c) { return window.Mesures.encours.S.niv <= c; }, a: d.cible <= 0 ? 0.01 : d.cible + 0.01 });
      await clic(j, '[data-a="valider"]');
      break;
    case 'sabliers':
      await toucheZone(j, 'o' + sol.choix);                                    // trop tôt : Bricole demande de retourner d'abord
      ok((await etat(page)).essais === 0, 'sabliers : toucher trop tôt ne doit pas compter comme une erreur');
      await clic(j, '[data-a="tourne"]');
      await page.waitForFunction(function () { return window.Mesures.encours.S.vus; }, null, { timeout: 9000 });
      await toucheZone(j, 'o' + sol.choix);
      break;
    case 'regle': await accosterRegle(j); await taper(j, sol); break;
    case 'tracer': case 'couper':
      await accosterRegle(j);
      S = (await etat(page)).S; g = S.g; o = await scene(page); m = await milieu(page, 'bout');
      await glisse(j, { x: m.x, y: m.y }, { x: m.x + (d.mm - S.mm) * g.e + 3, y: m.y + 4 }, 10);
      for (i = 0; i < 12; i++) { S = (await etat(page)).S; if (S.mm === d.mm) break; await clic(j, '[data-a="' + (S.mm < d.mm ? 'plus' : 'moins') + '"]'); }
      await clic(j, '[data-a="valider"]');
      break;
    case 'metre':
      await clic(j, '.choix[data-a="estime"][data-v="' + (d.k % 2 ? d.estime : (d.estime + 1) % 3) + '"]');
      await page.waitForSelector('.pave'); await page.waitForSelector('#sv [data-id="boitier"]');
      S = (await etat(page)).S; g = S.g; o = await scene(page); m = await milieu(page, 'boitier');
      await glisse(j, m, { x: m.x + (d.cm - S.pos) * g.e + 4, y: m.y - 3 }, 12);
      S = (await etat(page)).S;
      ok(S.pos === d.cm, 'mètre ruban : le boîtier s’arrête à ' + S.pos + ' cm au lieu de ' + d.cm);
      await toucheZone(j, 'plus'); await toucheZone(j, 'moins');
      await taper(j, sol);
      break;
    case 'peser': case 'doser':
      o = await scene(page);
      for (i = 0; i < sol.droite.length; i++) {
        if (i % 2) await toucheZone(j, 'm' + sol.droite[i]);
        else { m = await milieu(page, 'm' + sol.droite[i]); await glisse(j, m, { x: o.x + o.w * 0.72, y: o.y + o.h * 0.3 }); }
      }
      if (d.type === 'peser') { await page.waitForFunction(function () { return window.Mesures.encours.S.vu; }, null, { timeout: 6000 }); await taper(j, sol); break; }
      await tenir(j, 'plus', { f: function (c) { return window.Mesures.encours.S.g >= c; }, a: d.g - 40 }, 12000);
      for (i = 0; i < 30; i++) { S = (await etat(page)).S; if (S.g === d.g) break; await bref(j, S.g < d.g ? 'plus' : 'moins', 30); }
      break;
    case 'verser':
      await tenir(j, 'robinet', { f: function (c) { return window.Mesures.encours.S.niv >= c; }, a: d.cible - d.pas * 0.7 });
      for (i = 0; i < 40; i++) { S = (await etat(page)).S; if (Math.abs(S.niv - d.cible) < 1e-6) break; await bref(j, S.niv < d.cible ? 'robinet' : 'bonde', 50); }
      await clic(j, '[data-a="valider"]');
      break;
    case 'transvaser':
      for (i = 0; i < sol.coups.length; i++) { await toucheZone(j, sol.coups[i][0] + sol.coups[i][1]); await pause(page, 120); }
      break;
    case 'outil': await clic(j, '.outil[data-v="' + sol.instrument + '"]'); await page.waitForSelector('.unite'); await clic(j, '.unite[data-v="' + sol.unite + '"]'); break;
    case 'conv': case 'probleme': await taper(j, sol); break;
    case 'montage': await clic(j, '[data-a="assemble"]'); break;
    case 'ruban':
      o = await scene(page); S = x.S; g = S.g;
      if (d.dec) { m = await milieu(page, 'objet'); await glisse(j, m, { x: m.x - d.dec * g.U, y: m.y }, 10); S = (await etat(page)).S; ok(Math.abs(S.dec) <= 1, 'ruban : l’objet ne se cale pas au départ (' + S.dec + ')'); }
      m = await milieu(page, 'bout'); await glisse(j, m, { x: m.x + (sol.l - S.l) * g.U, y: m.y }, 10);
      await clic(j, '[data-a="valider"]'); break;
    case 'trois':
      await clic(j, '.choix[data-v="' + sol.choix + '"]'); ok((await etat(page)).essais === 0, 'trois : répondre sans peser ne compte pas comme une erreur');
      o = await scene(page); m = await milieu(page, 'o0'); await glisse(j, m, { x: o.x + o.w * 0.3, y: o.y + o.h * 0.3 });
      await toucheZone(j, 'o1'); await pause(page, 300); if (d.objets.length > 2) await toucheZone(j, 'o2');
      S = (await etat(page)).S; ok(S.pl[0] >= 0 && S.pl[1] >= 0, 'trois : les deux plateaux sont chargés'); await pause(page, 500);
      await clic(j, '.choix[data-v="' + sol.choix + '"]'); break;
    case 'serie': for (i = 0; i < sol.places.length; i++) await clic(j, '.tuile[data-a="pose"][data-v="' + sol.places[i] + '"]'), await pause(page, 70); await clic(j, '[data-a="valider"]'); break;
    case 'barres':
      o = await scene(page);
      for (i = 0; i < sol.poses.length; i++) { m = await milieu(page, 'b' + sol.poses[i]); if (i % 2) await touche(j, m.x, m.y); else await glisse(j, m, { x: m.x, y: o.y + x.S.g.limite - 40 }); await pause(page, 60); }
      break;
    case 'trier': for (i = 0; i < sol.mis.length; i++) { await clic(j, '.caisse[data-v="' + sol.mis[i] + '"]'); await pause(page, 60); } break;
    case 'pichet': for (i = d.depart; i < d.n; i++) await toucheZone(j, 'verse'); await pause(page, 500); await clic(j, '.nombres [data-v="' + d.n + '"]'); break;
    case 'thermo':
      if (d.mode === 'lire') { await taper(j, sol); break; }
      S = x.S; m = await milieu(page, 'bout'); await glisse(j, m, { x: m.x, y: m.y - (sol.t - S.t) * S.g.k }, 10);
      for (i = 0; i < 12; i++) { S = (await etat(page)).S; if (S.t === sol.t) break; await clic(j, '[data-a="' + (S.t < sol.t ? 'plus' : 'moins') + '"]'); }
      await clic(j, '[data-a="valider"]'); break;
    case 'tour': for (i = 0; i < d.cotes.length; i++) await toucheZone(j, 'c' + i); ok((await etat(page)).S.faits.length === d.cotes.length, 'tour : tous les côtés sont déroulés'); await taper(j, sol); break;
    case 'bonds': for (i = 0; i < sol.faits.length; i++) await clic(j, '[data-a="saut"][data-v="' + sol.faits[i] + '"]'); await page.waitForSelector('.pave'); await taper(j, sol); break;
    case 'carreler':
      m = await milieu(page, 'k0'); o = await milieu(page, 'k1'); await glisse(j, m, o, 8);
      for (i = 0; i < sol.faits.length; i++) if ((await etat(page)).S.faits.indexOf(i) < 0) await toucheZone(j, 'k' + i);
      ok((await etat(page)).S.faits.length === sol.faits.length, 'carreler : toutes les cases sont posées'); await taper(j, sol); break;
    case 'cadre': S = x.S; m = await milieu(page, 'coin'); await glisse(j, m, { x: m.x + (sol.a - S.a) * S.g.c, y: m.y + (sol.b - S.b) * S.g.c }, 12); await clic(j, '[data-a="valider"]'); break;
    case 'ouvrir':
      S = x.S; o = await scene(page); m = await milieu(page, 'bras'); g = Math.hypot(m.x - o.x - S.g.cx, m.y - o.y - S.g.cy);
      await appui(j, m.x, m.y); for (i = 1; i <= 12; i++) { var an = (S.a + (sol.a - S.a) * i / 12) * Math.PI / 180; await bouge(j, o.x + S.g.cx + g * Math.cos(an), o.y + S.g.cy - g * Math.sin(an)); await pause(page, 12); } await leve(j);
      for (i = 0; i < 6; i++) { S = (await etat(page)).S; if (S.a === sol.a) break; await clic(j, '[data-a="' + (S.a < sol.a ? 'plus' : 'moins') + '"]'); }
      await clic(j, '[data-a="valider"]'); break;
    default: throw new Error('sorte inconnue : ' + d.type);
  }
}

/* ───────── les contrôles de mise en page ───────── */
async function controler(j, ou) {
  // a sheet that has just popped up is a little larger than itself: measure it once it is still
  await j.page.evaluate(function () { var l = document.getElementById('page').getAnimations({ subtree: true }).filter(function (a) { return a.effect.getComputedTiming().iterations !== Infinity; }); return Promise.race([Promise.all(l.map(function (a) { return a.finished.catch(function () {}); })), new Promise(function (r) { setTimeout(r, 700); })]).then(function () {}); });
  var p = await j.page.evaluate(function (MIN) {
    var W = innerWidth, H = innerHeight, mal = [], vu = function (e) { var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0 && getComputedStyle(e).visibility !== 'hidden'; };
    if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1) mal.push('la page déborde');
    Array.prototype.forEach.call(document.querySelectorAll('button, a'), function (b) {
      if (!vu(b)) return;
      var r = b.getBoundingClientRect(), nom = (b.id || b.className || b.textContent).toString().slice(0, 30);
      if (b.offsetWidth) r = { left: r.left, top: r.top, right: r.right, bottom: r.bottom, width: b.offsetWidth, height: b.offsetHeight };     // la taille au repos : un bouton qui rebondit rétrécit un instant
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) mal.push('hors de l’écran : ' + nom + ' ' + Math.round(r.left) + ',' + Math.round(r.top) + ' ' + Math.round(r.right) + ',' + Math.round(r.bottom));
      if (r.width < MIN - 0.5 || r.height < MIN - 0.5) mal.push('cible trop petite : ' + nom + ' ' + Math.round(r.width) + 'x' + Math.round(r.height));
    });
    var sv = document.getElementById('sv'), t = document.getElementById('toile').getBoundingClientRect();
    if (document.body.dataset.ecran === 'jeu') {
      Array.prototype.forEach.call(sv.querySelectorAll('.zone'), function (z) {
        var r = z.getBoundingClientRect(), id = z.parentNode.getAttribute('data-id');
        if (r.width < MIN - 0.5 || r.height < MIN - 0.5) mal.push('zone trop petite : ' + id + ' ' + Math.round(r.width) + 'x' + Math.round(r.height));
        var cx = r.left + r.width / 2, cy = r.top + r.height / 2;
        if (cx < t.left || cx > t.right || cy < t.top || cy > t.bottom) mal.push('zone hors de la scène : ' + id);
        if (id !== 'regle' && (r.left < t.left - 30 || r.right > t.right + 30 || r.top < t.top - 30 || r.bottom > t.bottom + 30)) mal.push('zone qui dépasse de la scène : ' + id + ' ' + Math.round(r.left - t.left) + ',' + Math.round(r.top - t.top) + ' ' + Math.round(r.right - t.left) + ',' + Math.round(r.bottom - t.top) + ' / ' + Math.round(t.width) + 'x' + Math.round(t.height));
      });
      Array.prototype.forEach.call(sv.querySelectorAll('text'), function (x) {
        var r = x.getBoundingClientRect();
        if (r.width && (r.left < t.left - 2 || r.right > t.right + 2 || r.top < t.top - 2 || r.bottom > t.bottom + 2) && !x.closest('[data-id="regle"]')) mal.push('texte hors de la scène : « ' + x.textContent + ' »');
      });
      var pg = document.getElementById('page');
      if (!pg.hidden && !pg.querySelector('.fait') && (pg.scrollHeight > pg.clientHeight + 2 || pg.scrollWidth > pg.clientWidth + 2)) mal.push('la fiche déborde de la scène (' + pg.scrollWidth + 'x' + pg.scrollHeight + ' dans ' + pg.clientWidth + 'x' + pg.clientHeight + ')');
      Array.prototype.forEach.call(pg.querySelectorAll('*'), function (e) { if (!vu(e) || e.closest('.fait')) return;     /* le montage fini rebondit : on ne le mesure pas en plein élan */ var r = e.getBoundingClientRect(); if (r.left < t.left - 2 || r.right > t.right + 2 || r.top < t.top - 2 || r.bottom > t.bottom + 2) mal.push('élément de la fiche hors de la scène : ' + (e.className.baseVal != null ? e.className.baseVal : e.className) + ' ' + e.tagName + ' ' + [r.left, r.top, r.right, r.bottom].map(Math.round) + ' / ' + [t.left, t.top, t.right, t.bottom].map(Math.round)); });
      if (t.width < 200 || t.height < 150) mal.push('scène trop petite : ' + Math.round(t.width) + 'x' + Math.round(t.height));
      var tx = document.getElementById('texte'); if (tx.scrollHeight > tx.clientHeight + 3) mal.push('la consigne déborde de sa bulle');
    }
    Array.prototype.forEach.call(document.querySelectorAll('.etabli .nom, .choix, .touche, .btn, .porte .quoi, .carte2 span'), function (e) { if (vu(e) && (e.scrollWidth > e.clientWidth + 2)) mal.push('texte coupé : ' + e.textContent.slice(0, 30)); });
    return mal;
  }, MIN);
  p.forEach(function (m) { ok(false, ou + ' : ' + m); });
  ok(j.erreursJeu().length === 0, ou + ' : ' + j.erreursJeu().join(' | ')); j.erreurs.length = 0;
}
var prises = {};
async function capturer(j, nom) {
  if (!CAPTURES) return;
  fs.mkdirSync(CAPTURES, { recursive: true });
  await j.page.screenshot({ path: path.join(CAPTURES, nom + '.png') });
}

/* ───────── jouer un établi entier ───────── */
// la carte montre une étape à la fois : on passe par son rond, puis par l'établi
async function versEtabli(j, id) {
  var m = await j.page.evaluate(function (id) { var k = -1; window.Mesures.ETAPES().forEach(function (l, i) { l.forEach(function (a) { if (a.id === id) k = i; }); }); return k; }, id);
  await clic(j, '.marche[data-m="' + m + '"]'); await clic(j, '.etabli[data-id="' + id + '"]');
}
async function jouerEtabli(j, age, id, ou) {
  var page = j.page;
  await versEtabli(j, id);
  await page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; });
  for (var k = 0; k < 5; k++) {
    await pause(page, 120);
    var x = await etat(page);
    ok(x.k === k && x.d.act === id, ou + ' : défi attendu ' + id + ' ' + k + ', trouvé ' + x.d.act + ' ' + x.k);
    await controler(j, ou + ' ' + id + ' ' + k + ' (' + x.d.type + ')');
    var cle = age + '-' + id + '-' + k + '-' + j.taille[0] + 'x' + j.taille[1];
    if (!prises[cle]) { prises[cle] = 1; await capturer(j, cle); }
    try {
      await faire(j, x);
      await page.waitForFunction(function (k) { var J = window.Mesures.jeu; return J.bloque === 'fin' || J.k !== k || document.body.dataset.ecran === 'fete'; }, k, { timeout: 12000 });
    } catch (e) {
      ok(false, ou + ' ' + id + ' ' + k + ' (' + x.d.type + ') : ' + e.message.split('\n')[0]);
      await capturer(j, 'ECHEC-' + cle);
      await clic(j, '#maison'); return false;
    }
    if (d7(x.d)) await capturer(j, cle + '-fin');
    ok((await etat(page)).essais === 0 || x.d.type === 'x', ou + ' ' + id + ' ' + k + ' : une bonne réponse a été comptée fausse');
    await controler(j, ou + ' ' + id + ' ' + k + ' (réussi)');
    await page.waitForFunction(function (k) { return window.Mesures.jeu.k !== k || document.body.dataset.ecran === 'fete'; }, k, { timeout: 12000 });
  }
  await page.waitForFunction(function () { return document.body.dataset.ecran === 'fete'; }, null, { timeout: 12000 });
  await pause(page, 450);          // Chromium ignore un toucher qui suit de trop près le geste précédent (les essais vont plus vite qu'un enfant)
  await controler(j, ou + ' ' + id + ' (fête)');
  return true;
}
function d7(d) { return d.type === 'montage' || d.type === 'couper'; }

async function parcours(nav, base, taille, graine) {
  var nom = taille[0] + 'x' + taille[1] + (taille[2] ? ' doigt' : ' souris') + ' graine ' + graine;
  var j = await ouvrir(nav, base, { taille: taille, requete: '?graine=' + graine + (PRESSE ? '&presse' : '') + '' });
  var page = j.page, compte = { 4: 0, 7: 0 }, m, i;
  try {
  await controler(j, nom + ' accueil'); await capturer(j, 'accueil-' + taille[0] + 'x' + taille[1]);
  var etapes = await page.evaluate(function () { return window.Mesures.ETAPES().map(function (l) { return l.map(function (a) { return { id: a.id, g: a.g }; }); }); });
  await clic(j, '#age4'); await page.waitForFunction(function () { return document.body.dataset.ecran === 'atelier'; });
  for (m = 0; m < 6; m++) {
    if (ETAPE != null && String(ETAPE).split(',').indexOf(String(m)) < 0) continue;
    if (SEUL && !etapes[m].some(function (a) { return String(SEUL).split(',').indexOf(a.id) >= 0; })) continue;
    if (await ecran(page) === 'fete') { await clic(j, '#versAtelier'); await page.waitForFunction(function () { return document.body.dataset.ecran === 'atelier'; }); }
    await clic(j, '.marche[data-m="' + m + '"]'); await pause(page, 120);
    ok(await page.locator('.etabli').count() === etapes[m].length, nom + ' : l’étape ' + m + ' montre ses ' + etapes[m].length + ' établis');
    await controler(j, nom + ' carte ' + m); await capturer(j, 'carte-' + m + '-' + taille[0] + 'x' + taille[1]);
    for (i = 0; i < etapes[m].length; i++) {
      var id = etapes[m][i].id, g = etapes[m][i].g; if (SEUL && String(SEUL).split(',').indexOf(id) < 0) continue;
      if (await ecran(page) !== 'atelier') { await clic(j, (await ecran(page)) === 'fete' ? '#versAtelier' : '#maison'); await page.waitForFunction(function () { return document.body.dataset.ecran === 'atelier'; }); }
      if (!await jouerEtabli(j, g, id, nom + ' étape ' + m)) continue;
      compte[g]++;
      var f = await page.evaluate(function () { return { cadeau: !!document.querySelector('.cadeau'), lien: (document.querySelector('.cadeau a') || {}).href || '', fait: JSON.parse(localStorage.getItem('mesures-v1')).fait }; });
      ok(f.fait[g].indexOf(id) >= 0, nom + ' : ' + id + ' n’est pas noté comme réussi');
      ok(f.cadeau === (compte[g] % 3 === 0), nom + ' : paquet de cartes ' + (f.cadeau ? 'offert' : 'absent') + ' après ' + compte[g] + ' établis');
      if (f.cadeau) ok(/cartes\/index\.html\?age=/.test(f.lien), nom + ' : le lien du paquet est ' + f.lien);
    }
  }
  var album = await page.evaluate(function () { return [JSON.parse(localStorage.getItem('cartes-album-4') || '{}').paquets || 0, JSON.parse(localStorage.getItem('cartes-album-7') || '{}').paquets || 0]; }), du = [Math.floor(compte[4] / 3), Math.floor(compte[7] / 3)];
  ok(album[0] === du[0] && album[1] === du[1], nom + ' : paquets dans les albums ' + album.join(' et ') + ' (attendu ' + du.join(' et ') + ')');
  } catch (e) { ok(false, nom + ' : arrêt inattendu, ' + e.message.split('\n')[0]); await capturer(j, 'ARRET-' + taille[0] + 'x' + taille[1]); }
  await j.ctx.close();
  dit('  ' + nom + ' : joué');
}

/* ───────── comme un enfant : erreurs, impatience, clavier, pannes ───────── */
async function entrer(j, age, id) {
  await clic(j, '#age' + age); await j.page.waitForFunction(function () { return document.body.dataset.ecran === 'atelier'; });
  await versEtabli(j, id); await j.page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; });
  await pause(j.page, 150);
}
var SCENES = {
  'mauvaises réponses à 4 ans': async function (nav, base) {
    var j = await ouvrir(nav, base, { taille: [390, 844, true], requete: '?tout&graine=5' }), page = j.page, x;
    await entrer(j, 4, 'tailles'); x = await etat(page);
    await toucheZone(j, 'o' + (1 - x.sol.choix)); await pause(page, 200);
    x = await etat(page); ok(x.essais === 1 && x.k === 0, 'une mauvaise réponse doit compter un essai et rester sur le défi');
    ok(await page.evaluate(function () { return document.getElementById('texte').className === 'aide'; }), 'une aide doit s’afficher après une erreur');
    await toucheZone(j, 'o' + (1 - x.sol.choix)); await toucheZone(j, 'o' + (1 - x.sol.choix)); await pause(page, 100);
    ok(await page.evaluate(function () { return !!document.querySelector('#sv .indice'); }), 'après trois erreurs, la bonne réponse doit briller');
    await controler(j, 'erreurs 4 ans');
    await toucheZone(j, 'o' + x.sol.choix);
    await page.waitForFunction(function () { return window.Mesures.jeu.k === 1; }, null, { timeout: 8000 });
    // le circuit : une planche trop courte, puis trop longue
    await clic(j, '#maison'); await versEtabli(j, 'circuit'); await pause(page, 200);
    x = await etat(page);
    var tri = x.d.planches.map(function (t, i) { return i; }).filter(function (i) { return i !== x.d.rep; });
    for (var q = 0; q < tri.length; q++) { await toucheZone(j, 'o' + tri[q]); await pause(page, 1100); await controler(j, 'circuit, mauvaise planche'); }
    x = await etat(page); ok(x.essais === tri.length && x.k === 0, 'le circuit doit compter ' + tri.length + ' essais (' + x.essais + ')');
    // la balance : trop de billes, puis le bon nombre
    await clic(j, '#maison'); await versEtabli(j, 'balance'); await pause(page, 200);
    for (var s = 0; s < 3; s++) { x = await etat(page); await faire(j, x); await page.waitForFunction(function (k) { return window.Mesures.jeu.k !== k; }, x.k, { timeout: 12000 }); await pause(page, 150); }
    x = await etat(page); ok(x.d.type === 'billes', 'quatrième défi de la balance : des billes');
    for (var b = 0; b < 12; b++) await toucheZone(j, 'plus');
    x = await etat(page); ok(x.S.n === x.d.max, 'pas plus de ' + x.d.max + ' billes (' + x.S.n + ')');
    await pause(page, 900); ok((await etat(page)).S.th > 0.05, 'trop de billes : le plateau des billes doit descendre');
    await controler(j, 'billes en trop');
    await j.ctx.close();
  },
  'mauvaises réponses à 7 ans': async function (nav, base) {
    var j = await ouvrir(nav, base, { taille: [844, 390, true], requete: '?tout&graine=2' }), page = j.page, x, i;
    await entrer(j, 7, 'regle'); x = await etat(page);
    await clic(j, '.pave [data-a="ok"]'); ok((await etat(page)).essais === 0, 'valider sans rien écrire ne compte pas');
    for (i = 0; i < 3; i++) { await clic(j, '.pave [data-a="chiffre"][data-v="1"]'); await clic(j, '.pave [data-a="chiffre"][data-v="1"]'); await clic(j, '.pave [data-a="ok"]'); await pause(page, 150); await clic(j, '.pave [data-a="efface"]'); await clic(j, '.pave [data-a="efface"]'); }
    x = await etat(page); ok(x.essais === 3 && x.k === 0, 'trois mauvaises réponses à la règle : ' + x.essais);
    await controler(j, 'règle, erreurs');
    await clic(j, '.pave [data-a="chiffre"][data-v="1"]'); await clic(j, '.pave [data-a="chiffre"][data-v="1"]'); await clic(j, '.pave [data-a="ok"]');
    await pause(page, 300);
    ok(/La réponse était/.test(await page.textContent('#texte')), 'après quatre erreurs, Bricole donne la réponse');
    await page.waitForFunction(function () { return window.Mesures.jeu.k === 1; }, null, { timeout: 9000 });
    // la balance : trop lourd, le fléau penche de l'autre côté ; valider sans équilibre
    await clic(j, '#maison'); await versEtabli(j, 'masses'); await pause(page, 250);
    x = await etat(page);
    for (i = 0; i < x.d.masses.length; i++) await toucheZone(j, 'm' + i);
    await pause(page, 1200);
    x = await etat(page); ok(x.S.th > 0.1, 'toutes les masses : le plateau de droite descend (' + x.S.th + ')');
    await controler(j, 'balance surchargée');
    await clic(j, '.pave [data-a="chiffre"][data-v="5"]'); await clic(j, '.pave [data-a="ok"]'); await pause(page, 150);
    ok(/équilibre/.test(await page.textContent('#texte')), 'sans équilibre, la réponse est refusée avec une aide');
    // les pots : gestes sans effet, et cul-de-sac sans blocage
    await clic(j, '#maison'); await versEtabli(j, 'verres'); await pause(page, 250);
    for (i = 0; i < 4 && (x = await etat(page)).d.type !== 'transvaser'; i++) { await faire(j, x); await page.waitForFunction(function (k) { return window.Mesures.jeu.k !== k; }, x.k, { timeout: 15000 }); await pause(page, 150); }
    await toucheZone(j, 'v0'); await toucheZone(j, 't0'); x = await etat(page); ok(x.S.n === 0, 'vider un pot vide ne compte pas comme un geste');
    await toucheZone(j, 'r0'); await toucheZone(j, 'r1'); await toucheZone(j, 't0'); await pause(page, 500);
    await controler(j, 'pots pleins');
    // retour en plein défi, puis rechargement : rien de cassé, rien de noté
    await clic(j, '#maison'); ok(await ecran(page) === 'atelier', 'la maison ramène à l’atelier');
    await page.reload(); await page.waitForFunction(function () { return window.Mesures && document.body.dataset.ecran === 'accueil'; });
    ok(await page.evaluate(function () { return !localStorage.getItem('mesures-v1'); }), 'rien n’est noté tant qu’aucun établi n’est fini');
    await controler(j, 'après rechargement');
    await j.ctx.close();
  },
  'touches très rapides': async function (nav, base) {
    var j = await ouvrir(nav, base, { taille: [1024, 768, false], requete: '?tout&graine=4' }), page = j.page, x, i;
    await entrer(j, 4, 'tailles'); x = await etat(page);
    var m = await milieu(page, 'o' + x.sol.choix);
    for (i = 0; i < 6; i++) await page.mouse.click(m.x, m.y);                // six fois la bonne réponse : un seul défi passé
    await page.waitForFunction(function () { return window.Mesures.jeu.k >= 1; }, null, { timeout: 8000 });
    await pause(page, 400); ok((await etat(page)).k === 1, 'six touches rapides ne font passer qu’un défi');
    await clic(j, '#maison'); await clic(j, '#maison'); await clic(j, '#age7'); await versEtabli(j, 'convertir'); await pause(page, 200);
    for (i = 0; i < 30; i++) await page.keyboard.press(String(i % 10));
    await page.keyboard.press('Enter'); await pause(page, 200);
    ok((await page.textContent('.champ b')).length <= 4, 'pas plus de quatre chiffres dans une réponse');
    await controler(j, 'touches rapides');
    await j.ctx.close();
  },
  'tout au clavier': async function (nav, base) {
    var j = await ouvrir(nav, base, { taille: [1024, 768, false], requete: '?tout&graine=1' }), page = j.page, x, i;
    async function vers(sel) { await page.evaluate(function (s) { document.querySelector(s).focus(); }, sel); }
    await vers('#age7'); await page.keyboard.press('Enter');
    await vers('.marche[data-m="2"]'); await page.keyboard.press('Enter'); await vers('.etabli[data-id="tracer"]'); await page.keyboard.press('Enter'); await pause(page, 250);
    x = await etat(page); ok(x.d.type === 'tracer', 'clavier : établi tracer');
    await vers('#sv [data-id="regle"]');
    for (i = 0; i < 40 && Math.abs((await etat(page)).S.ry * x.S.g.h - x.S.g.accY) > 0.5; i++) await page.keyboard.press('ArrowUp');
    for (i = 0; i < 30 && (await etat(page)).S.rx !== 0; i++) await page.keyboard.press((await etat(page)).S.rx > 0 ? 'ArrowLeft' : 'ArrowRight');
    x = await etat(page); ok(x.S.rx === 0 && Math.abs(x.S.ry * x.S.g.h - x.S.g.accY) < 0.5, 'clavier : la règle se place au zéro avec les flèches');
    ok(await page.evaluate(function () { return document.activeElement.getAttribute('data-id') === 'regle'; }), 'clavier : la règle garde le focus pendant qu’on la déplace');
    await vers('#sv [data-id="bout"]');
    for (i = 0; i < x.d.mm; i++) await page.keyboard.press('ArrowRight');
    await vers('[data-a="valider"]'); await page.keyboard.press('Enter');
    await page.waitForFunction(function () { return window.Mesures.jeu.k === 1; }, null, { timeout: 9000 });
    // la balance au clavier, la réponse avec les vraies touches
    await page.keyboard.press('Escape'); ok(await ecran(page) === 'atelier', 'Échap ramène à l’atelier');
    await vers('.etabli[data-id="masses"]'); await page.keyboard.press('Enter'); await pause(page, 250);
    x = await etat(page);
    for (i = 0; i < x.sol.droite.length; i++) { await vers('#sv [data-id="m' + x.sol.droite[i] + '"]'); await page.keyboard.press(i % 2 ? ' ' : 'Enter'); }
    await page.waitForFunction(function () { return window.Mesures.encours.S.vu; }, null, { timeout: 6000 });
    await page.evaluate(function () { document.activeElement.blur(); });
    await page.keyboard.type(String(x.d.g)); await page.keyboard.press('Enter');
    await page.waitForFunction(function () { return window.Mesures.jeu.k === 1; }, null, { timeout: 9000 });
    // le robinet au clavier (4 ans)
    await page.keyboard.press('Escape'); await page.keyboard.press('Escape'); await vers('#age4'); await page.keyboard.press('Enter');
    await vers('.etabli[data-id="bocaux"]'); await page.keyboard.press('Enter'); await pause(page, 250);
    await vers('[data-tenir="robinet"]'); for (i = 0; i < 22; i++) await page.keyboard.press('Enter');
    await vers('[data-a="valider"]'); await page.keyboard.press('Enter');
    await page.waitForFunction(function () { return window.Mesures.jeu.k === 1; }, null, { timeout: 9000 });
    await controler(j, 'clavier');
    await j.ctx.close();
  },
  'mouvement réduit': async function (nav, base) {
    var j = await ouvrir(nav, base, { taille: [844, 390, true], calme: true, requete: '?tout&graine=6' }), page = j.page, a, i;
    for (a = 0; a < 2; a++) {
      var age = a ? 7 : 4, ids = a ? ['masses', 'verres', 'plan', 'pichet'] : ['circuit', 'balance', 'durees', 'trois'];
      await clic(j, '#age' + age); await page.waitForFunction(function () { return document.body.dataset.ecran === 'atelier'; });
      for (i = 0; i < ids.length; i++) {
        if (await ecran(page) !== 'atelier') await clic(j, '#versAtelier');
        await jouerEtabli(j, age, ids[i], 'mouvement réduit ' + age + ' ans');
      }
      await clic(j, '#versAtelier'); await clic(j, '#maison');
    }
    await j.ctx.close();
  },
  'pannes : pas de mémoire, pas de paquet, pas de voix, pas de son': async function (nav, base) {
    var j = await ouvrir(nav, base, { taille: [1024, 768, false], sansPaquet: true, requete: '?graine=3', init: function () {
      Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } });
      delete window.speechSynthesis; try { Object.defineProperty(window, 'speechSynthesis', { value: undefined }); } catch (e) {}
      window.AudioContext = undefined; window.webkitAudioContext = undefined;
    } }), page = j.page, i;
    await clic(j, '#age4'); await page.waitForFunction(function () { return document.body.dataset.ecran === 'atelier'; });
    for (i = 0; i < 3; i++) {
      if (await ecran(page) !== 'atelier') await clic(j, '#versAtelier');
      await jouerEtabli(j, 4, ['tailles', 'ruban', 'cubes'][i], 'pannes');
    }
    ok(await page.evaluate(function () { return !!document.querySelector('.cadeau') && !document.querySelector('.cadeau a'); }), 'sans paquet.js : la fête a lieu, sans lien vers l’album');
    await j.ctx.close();
  },
  'sauvegarde abîmée, puis sauvegarde d’avant': async function (nav, base) {
    var mauvaises = ['{', '[]', '"x"', '{"fait":7}', '{"fait":{"4":"oui","7":[null,3,"regle","regle","inconnu"]},"paquets":[1],"muet":"non"}'];
    for (var i = 0; i < mauvaises.length; i++) {
      var j = await ouvrir(nav, base, { taille: [1024, 768, false], memo: mauvaises[i] });
      await clic(j, '#age7'); await j.page.waitForFunction(function () { return document.body.dataset.ecran === 'atelier'; });
      await clic(j, '.marche[data-m="2"]');
      var nb = await j.page.locator('.etabli.fait').count();
      ok(nb === (i === 4 ? 1 : 0), 'sauvegarde abîmée ' + i + ' : ' + nb + ' établi(s) réussi(s)');
      await controler(j, 'sauvegarde abîmée ' + i);
      await j.ctx.close();
    }
    var k = await ouvrir(nav, base, { taille: [390, 844, true], memo: { fait: { 4: ['tailles', 'cubes'], 7: ['regle'] }, paquets: {}, muet: true } });
    ok(await k.page.getAttribute('#son', 'aria-pressed') === 'true', 'le son coupé est retenu');
    ok((await k.page.textContent('#age4 .ou')).trim() === '2 / 9', 'la porte des 4 ans annonce 2 / 9');
    await clic(k, '#age4'); await k.page.waitForFunction(function () { return document.body.dataset.ecran === 'atelier'; });
    ok(await k.page.locator('.etabli.fait').count() === 2 && await k.page.locator('.etabli.prochain').count() === 1 && await k.page.locator('.etabli.ferme').count() === 0, 'atelier repris : 2 réussis, 1 proposé, aucun fermé');
    // rejouer un établi déjà réussi ne redonne ni étoile ni paquet
    await jouerEtabli(k, 4, 'circuit', 'reprise');
    ok(await k.page.locator('.cadeau').count() === 1, 'troisième établi : un paquet');
    await clic(k, '#encore'); await k.page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; });
    await clic(k, '#maison'); await jouerEtabli(k, 4, 'circuit', 'reprise (rejoué)');
    ok(await k.page.locator('.cadeau').count() === 0, 'établi rejoué : pas de second paquet');
    ok(await k.page.evaluate(function () { return JSON.parse(localStorage.getItem('cartes-album-4')).paquets; }) === 1, 'un seul paquet dans l’album');
    await k.ctx.close();
  },
  'écran qui tourne en plein défi': async function (nav, base) {
    var j = await ouvrir(nav, base, { taille: [390, 844, true], requete: '?tout&graine=8' }), page = j.page, x;
    await entrer(j, 7, 'masses');
    await toucheZone(j, 'm0'); await toucheZone(j, 'm2'); await pause(page, 300);
    await page.setViewportSize({ width: 844, height: 390 }); await pause(page, 400);
    x = await etat(page); ok(x.S.droite.length === 2, 'après rotation, les masses posées sont toujours sur le plateau');
    await controler(j, 'rotation balance');
    await toucheZone(j, 'm0'); await toucheZone(j, 'm2');
    x = await etat(page); await faire(j, x);
    await page.waitForFunction(function () { return window.Mesures.jeu.k === 1; }, null, { timeout: 12000 });
    await page.setViewportSize({ width: 390, height: 844 }); await pause(page, 400);
    await controler(j, 'rotation retour');
    await j.ctx.close();
  }
};

(async function () {
  var s = await servir(), base = 'http://127.0.0.1:' + s.address().port + '/', nav = await chromium.launch(), t0 = Date.now();
  try {
    dit('Parcours complets');
    if (!option('scenes')) for (var t = 0; t < TAILLES.length; t++) for (var g = 0; g < (VITE ? 1 : GRAINES); g++) await parcours(nav, base, TAILLES[t], 1 + t * 7 + g * 3);
    if (!VITE && !SEUL && ETAPE == null && !EN && (!option('taille') || option('scenes'))) {
      dit('Comme un enfant');
      for (var nom in SCENES) {
        var avant = echecs.length;
        try { await SCENES[nom](nav, base); } catch (e) { ok(false, nom + ' : ' + e.message.split('\n')[0]); }
        dit('  ' + nom + (echecs.length === avant ? ' : bien' : ' : ÉCHEC'));
      }
    }
  } finally { await nav.close(); s.close(); }
  dit('\n' + faits + ' contrôles en ' + Math.round((Date.now() - t0) / 1000) + ' s, ' + echecs.length + ' échec(s).');
  if (echecs.length) { echecs.slice(0, 60).forEach(function (e) { dit('  - ' + e); }); process.exit(1); }
})().catch(function (e) { console.error(e); process.exit(1); });
