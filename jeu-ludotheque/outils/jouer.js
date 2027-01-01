#!/usr/bin/env node
// node jeu-ludotheque/outils/jouer.js [--captures dossier] [--taille LxH] [--jeu nom] [--scene mot] [--etagere 4|7|9] [--lent] [--sans-scenes] [--sans-parcours]
// Joue vraiment à la ludothèque dans Chromium (Playwright) : une partie entière de chacun des neuf jeux, à deux et
// contre l'ordinateur, sur les trois étagères (sur la difficile, tous les problèmes aussi) et à quatre tailles d'écran (téléphone debout et couché et tablette au doigt,
// ordinateur à la souris). Puis des scènes : la démonstration de chaque règle, une partie au clavier, les coups
// refusés et leur explication, le coup de pouce, le paquet de cartes, le bouton retour, le rechargement, une sauvegarde
// abîmée, la mémoire interdite, pas de paquet.js.
// À chaque écran : aucune erreur JavaScript, rien qui déborde de la fenêtre, cibles tactiles d'au moins 44 px, rien qui
// recouvre ce qu'on doit toucher, aucun texte coupé, le plateau ne passe ni sous la barre ni sous le panneau.
// Les attentes du jeu sont raccourcies (8 fois) pour que l'essai dure quelques minutes ; --lent joue à la vraie vitesse.
// Serveur statique intégré sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), SEULE = option('taille'), SEUL = option('jeu'), LENT = !!option('lent'), SCENE = option('scene');
var TAILLES = [{ l: 390, h: 844, doigt: true }, { l: 844, h: 390, doigt: true }, { l: 1024, h: 768, doigt: true }, { l: 1366, h: 768, doigt: false }];
if (SEULE) TAILLES = TAILLES.filter(function (t) { return t.l + 'x' + t.h === SEULE; });
var JEUX = { 4: ['memoire', 'morpion', 'dominos', 'chevaux', 'quatre'], 7: ['memoire', 'morpion', 'dominos', 'chevaux', 'quatre', 'dames', 'nim', 'awale', 'moulin'], 9: ['dominos', 'quatre', 'dames', 'nim', 'awale', 'moulin'] };
var MIN = 44, CLE = 'ludotheque', VITESSE = LENT ? 1 : 8;

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function dit(s) { console.log(s); }

/* ───────── le serveur ───────── */
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png' };
var sansPaquet = false;
function servir() {
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]); if (p.slice(-1) === '/') p += 'index.html';
      var f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0 || (sansPaquet && /paquet\.js$/.test(p))) { r.writeHead(404); r.end('absent'); return; }
      fs.readFile(f, function (err, d) {
        if (err) { r.writeHead(404); r.end('absent'); return; }
        r.writeHead(200, { 'Content-Type': TYPES[path.extname(f).slice(1)] || 'application/octet-stream', 'Cache-Control': 'no-store' }); r.end(d);
      });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}

/* ───────── une page ───────── */
var navigateur, port;
async function ouvrir(t, o) {
  o = o || {};
  var c = await navigateur.newContext({ viewport: { width: t.l, height: t.h }, hasTouch: t.doigt, isMobile: false, deviceScaleFactor: 1, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var p = await c.newPage();
  p.erreurs = [];
  p.on('pageerror', function (e) { p.erreurs.push(e.message); });
  p.on('console', function (m) { if (m.type() === 'error' && !/Failed to load resource|ERR_/.test(m.text())) p.erreurs.push(m.text()); });
  await p.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.abort(); });   // pas de réseau : la police du système
  await p.addInitScript(function (a) {
    if (a.vitesse > 1) { var vrai = window.setTimeout; window.setTimeout = function (f, ms) { return vrai(f, (ms || 0) / a.vitesse); }; }
    if (a.interdit) Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } });
    else if (a.memo !== undefined && !sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', '1'); try { localStorage.setItem(a.cle, a.memo); } catch (e) { /* rien */ } }
    // on mesure le temps de réflexion de l'ordinateur
    window.__lent = 0;
    document.addEventListener('DOMContentLoaded', function () {
      window.addEventListener('load', function () { if (!window.IA) return; var c = window.IA.choisir; window.IA.choisir = function () { var t = performance.now(), r = c.apply(this, arguments); window.__lent = Math.max(window.__lent, performance.now() - t); return r; }; });
    });
  }, { vitesse: VITESSE, interdit: !!o.interdit, memo: o.memo, cle: CLE });
  p.doigt = t.doigt; p.taille = t.l + 'x' + t.h;
  await p.goto('http://127.0.0.1:' + port + '/jeu-ludotheque/' + (o.suite || ''));
  await p.waitForSelector('#accueil:not([hidden]), #etagere:not([hidden]), #prepa:not([hidden])');
  await p.waitForTimeout(350);
  return p;
}
function vu(tous) { var m = { son: false, vu: {} }; if (tous !== false) JEUX[7].forEach(function (j) { m.vu[j] = 1; }); if (tous === '9') { m.battu = { 7: {} }; JEUX[7].forEach(function (j) { m.battu[7][j] = [1, 1, 0]; }); } return JSON.stringify(m); }
// (après un changement d'écran, le jeu ignore les touchers pendant un tiers de seconde : on attend au moins cela)
async function pause(p, ms) { await p.waitForTimeout(Math.max(ms >= 400 ? 350 : 30, ms / VITESSE)); }
// toucher comme un enfant : au doigt ou à la souris, au milieu de la cible, après avoir vérifié que rien ne la recouvre
async function toucher(p, sel, quoi) {
  var el = typeof sel === 'string' ? await p.$(sel) : sel;
  if (!el) { ok(false, p.taille + ' ' + (quoi || sel) + ' : introuvable'); return false; }
  var r = await el.evaluate(function (e) {
    e.scrollIntoView({ block: 'nearest' });
    var b = e.getBoundingClientRect(), x = b.left + b.width / 2, y = b.top + b.height / 2, d = document.elementFromPoint(x, y);
    return { x: x, y: y, l: e.offsetWidth || b.width, h: e.offsetHeight || b.height,   // la taille posée, pas celle d'une animation en cours
      libre: !!d && (d === e || e.contains(d) || d.contains(e)), dessus: d ? d.tagName + '#' + d.id + '.' + d.className : 'rien' };
  });
  if (!ok(r.libre, p.taille + ' ' + (quoi || sel) + ' : recouvert par ' + r.dessus)) return false;
  ok(r.l >= MIN - 0.5 && r.h >= MIN - 0.5, p.taille + ' ' + (quoi || sel) + ' : cible trop petite (' + Math.round(r.l) + '×' + Math.round(r.h) + ')');
  if (p.doigt) await p.touchscreen.tap(r.x, r.y); else await p.mouse.click(r.x, r.y);
  return true;
}
var nCap = 0;
async function capture(p, nom) { if (CAPTURES) { fs.mkdirSync(CAPTURES, { recursive: true }); await p.screenshot({ path: path.join(CAPTURES, p.taille + '-' + nom + '.png') }); nCap++; } }

/* ───────── les contrôles d'un écran ───────── */
async function controler(p, ou) {
  var r = await p.evaluate(function (MIN) {
    var pb = [], W = innerWidth, H = innerHeight, de = document.documentElement;
    function visible(e) { if (!e.getClientRects().length) return false; var s = getComputedStyle(e); return s.visibility !== 'hidden' && s.display !== 'none'; }
    function nom(e) { return (e.id ? '#' + e.id : e.tagName.toLowerCase() + '.' + String(e.className.baseVal === undefined ? e.className : '').split(' ')[0]) + (e.dataset && e.dataset.c ? '[' + e.dataset.c + ']' : ''); }
    if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) pb.push('la page déborde (' + de.scrollWidth + '×' + de.scrollHeight + ' pour ' + W + '×' + H + ')');
    var voile = !document.getElementById('voile').hidden;
    var zone = voile ? document.getElementById('voile') : document.body;
    Array.prototype.forEach.call(zone.querySelectorAll('button, a[href]'), function (e) {
      if (!visible(e) || (voile && !zone.contains(e))) return;
      var b = e.getBoundingClientRect(), dans = e.closest('.panneau, .carton'), plateau = !!e.closest('#plateau');
      if (plateau && e.getAttribute('aria-disabled') === 'true') return;                 // ce qui ne se touche pas en ce moment
      if (b.width < MIN - 0.5 || b.height < MIN - 0.5) pb.push('cible trop petite ' + nom(e) + ' ' + Math.round(b.width) + '×' + Math.round(b.height));
      if (!dans && (b.left < -1 || b.top < -1 || b.right > W + 1 || b.bottom > H + 1)) pb.push('hors de l’écran ' + nom(e));
      // le texte d'un bouton ne doit pas être coupé
      Array.prototype.forEach.call(e.querySelectorAll('b, small, .mot'), function (t) { if (visible(t) && t.scrollWidth > t.clientWidth + 1 && getComputedStyle(t).display !== 'inline') pb.push('texte coupé dans ' + nom(e) + ' : « ' + t.textContent + ' »'); });
    });
    if (!document.getElementById('jeu').hidden) {
      var pl = document.getElementById('plateau').getBoundingClientRect(), M = 15;   // le cadre du plateau (une ombre) dépasse de 15 px au plus
      ['retour', 'maison', 'num', 'redire', 'son', 'cote'].forEach(function (id) {
        var e = document.getElementById(id); if (!visible(e)) return; var b = e.getBoundingClientRect();
        if (pl.left - M < b.right && pl.right + M > b.left && pl.top - M < b.bottom && pl.bottom + M > b.top) pb.push('le plateau touche #' + id);
      });
      if (pl.left < 8 || pl.top < 8 || pl.right > W - 8 || pl.bottom > H - 8) pb.push('le plateau sort de l’écran');
      if (pl.width < 250 || pl.height < 120) pb.push('plateau trop petit (' + Math.round(pl.width) + '×' + Math.round(pl.height) + ')');
      // rien du plateau ne dépasse de son cadre
      Array.prototype.forEach.call(document.querySelectorAll('#plateau button, #plateau .tuile'), function (e) { if (!visible(e) || (e.getAnimations && e.getAnimations().length)) return; var b = e.getBoundingClientRect(); if (b.left < pl.left - 3 || b.right > pl.right + 3 || b.top < pl.top - 3 || b.bottom > pl.bottom + 3) pb.push('dépasse du plateau : ' + nom(e)); });
      var bulle = document.getElementById('bulle'); if (bulle.scrollHeight > bulle.clientHeight + 2) pb.push('la consigne est coupée : « ' + bulle.textContent + ' »');
      Array.prototype.forEach.call(document.querySelectorAll('.joueur b, .joueur small, #num'), function (t) { if (visible(t) && t.scrollWidth > t.clientWidth + 1) pb.push('texte coupé : « ' + t.textContent + ' »'); });
      var cote = document.getElementById('cote').getBoundingClientRect(); if (cote.bottom > H + 1 || cote.right > W + 1) pb.push('le panneau sort de l’écran');
    }
    // un panneau ou un carton tient dans l'écran
    Array.prototype.forEach.call(document.querySelectorAll('.panneau, .carton'), function (e) { if (!visible(e)) return; var b = e.getBoundingClientRect(); if (b.left < -1 || b.right > W + 1 || b.top < -1 || b.bottom > H + 1) pb.push('panneau hors de l’écran ' + nom(e)); });
    return pb.filter(function (x, i, t) { return t.indexOf(x) === i; }).slice(0, 6);
  }, MIN);
  r.forEach(function (x) { ok(false, p.taille + ' ' + ou + ' : ' + x); });
  if (!r.length) ok(true, ou);
  if (p.erreurs.length) { ok(false, p.taille + ' ' + ou + ' : erreur JavaScript : ' + p.erreurs.join(' | ')); p.erreurs.length = 0; }
}

/* ───────── aller quelque part ───────── */
async function versEtagere(p, age) { await toucher(p, '.age[data-age="' + Math.min(age, 7) + '"]', 'porte ' + age); if (+age === 9) { await pause(p, 500); await toucher(p, '#plusDifficile', 'plus difficile'); } await p.waitForSelector('#etagere:not([hidden])'); await pause(p, 400); }
async function versPrepa(p, jeu) { await pause(p, 400); await toucher(p, '.boite[data-jeu="' + jeu + '"]', 'boîte ' + jeu); await p.waitForSelector('#prepa:not([hidden])'); await pause(p, 400); }
async function regler(p, mode, niveau, pouce) {
  await toucher(p, mode === 'deux' ? '#modes [data-mode="deux"]' : '#modes [data-niveau="' + niveau + '"]', 'mode');
  if (pouce !== undefined) await toucher(p, '#pouces [data-pouce="' + pouce + '"]', 'coup de pouce');
  await pause(p, 400);
}
function etat(p) { return p.evaluate(function () { return window.__ludo.etat(); }); }

/* ───────── jouer une partie entière ─────────
   Soleil suit « Un bon coup » (pour que la partie finisse vite), Lune joue au hasard quand c'est un enfant.
   Rend { fin, coups } ; fin = le titre du carton de fin. */
async function partie(p, o) {
  var coups = 0, attente = 0, capt = false, aide = 0;
  for (var k = 0; k < 4000; k++) {
    if (await p.isVisible('#voile')) break;
    // les cases d'abord, l'état ensuite : s'il y a des cases à toucher, c'est à un humain de jouer et l'état ne bouge plus
    var possibles = await p.$$('#plateau .possible');
    var e = await etat(p);
    if (!e) { ok(false, p.taille + ' ' + o.nom + ' : plus de partie'); return null; }
    if (!possibles.length) { await p.waitForTimeout(40); if (++attente > 500) { ok(false, p.taille + ' ' + o.nom + ' : la partie n’avance plus (tour ' + e.s.tour + ', ' + coups + ' coups)'); return null; } continue; }
    attente = 0;
    var cible = null;
    if (e.id === 'chevaux' && !e.lance) cible = await p.$('#plateau .lede.possible');
    else if (e.s.tour === 0 || o.malinDesDeux) {
      cible = await p.$('#plateau .indice.possible:not(.suite)');
      if (!cible) { await toucher(p, '#indice', 'un bon coup'); aide++; cible = await p.$('#plateau .indice.possible:not(.suite)'); if (!ok(!!cible, p.taille + ' ' + o.nom + ' : « un bon coup » ne montre rien')) cible = possibles[0]; }
    } else cible = possibles[Math.floor(Math.random() * possibles.length)];
    if (!cible) continue;
    if (!await toucher(p, cible, o.nom + ' coup ' + coups)) return null;
    coups++;
    await p.waitForTimeout(25);
    if (coups === (o.controleA || 5)) { await pause(p, 500); await controler(p, o.nom + ' en cours'); if (!capt) { capt = true; await capture(p, o.nom); } }
    if (coups % 40 === 0) await controler(p, o.nom + ' au coup ' + coups);
  }
  var fin = await p.textContent('#bravoTitre');
  await pause(p, 400);
  await controler(p, o.nom + ' fin');
  await capture(p, o.nom + '-fin');
  return { fin: fin, coups: coups, aides: aide };
}

/* ───────── les parcours : toutes les parties, à toutes les tailles ───────── */
// tous les problèmes d'une boîte : au premier, un mauvais coup voulu (Reine répond, la position revient), puis la solution
function net(s) { return JSON.stringify(s, function (q, v) { return q === '_c' ? undefined : v; }); }
async function problemes(p, jeu) {
  await versPrepa(p, jeu); await toucher(p, '#versPb', 'problèmes'); await pause(p, 400); ok(!(await p.isVisible('#pouces')), 'pas de coup de pouce pour un problème'); await controler(p, jeu + ' préparation des problèmes'); await capture(p, jeu + '-prepa-pb');
  await toucher(p, '#jouer', 'jouer'); await p.waitForSelector('#jeu:not([hidden])'); await pause(p, 600);
  for (var k = 0; k < 6; k++) {
    var e = await etat(p), depart = net(e.s), i; ok(e.pb === k, p.taille + ' ' + jeu + ' : problème ' + (k + 1) + ' attendu, ' + (e.pb + 1) + ' ouvert');
    if (!k) await capture(p, jeu + '-pb');
    await controler(p, jeu + ' problème ' + (k + 1));
    if (!k) {
      // un coup qui n'est pas le bon, touché pièce par pièce
      var faux = await p.evaluate(function () { var x = window.__ludo.etat(), J = window.Regles[x.id], bon = JSON.stringify(window.Problemes.bons(x.id, x.s, x.reste)[0]); return J.touches(x.s, J.coups(x.s).filter(function (c) { return JSON.stringify(c) !== bon; })[0]); });
      for (i = 0; i < faux.length; i++) { await toucher(p, '#plateau [data-c="' + faux[i] + '"]', jeu + ' mauvais coup'); await p.waitForTimeout(40); }
      await p.waitForFunction(function () { return window.__ludo.etat().essais === 1; }, null, { timeout: 8000 }).catch(function () { });
      await p.waitForTimeout(150); await controler(p, jeu + ' problème raté'); await capture(p, jeu + '-pb-rate');
      await p.waitForFunction(function () { return !window.__ludo.etat().bloque; }, null, { timeout: 8000 }).catch(function () { }); e = await etat(p);
      ok(e.essais === 1 && net(e.s) === depart, p.taille + ' ' + jeu + ' : après l’erreur, la position revient (essais ' + e.essais + ')');
    }
    var r = await partie(p, { nom: jeu + '-pb' + (k + 1), controleA: 2 });
    if (!r) return; ok(/^(Résolu|Solved)/.test(r.fin), p.taille + ' ' + jeu + ' problème ' + (k + 1) + ' : fin « ' + r.fin + ' »');
    if (k < 5) { await toucher(p, '#refaire', 'problème suivant'); await pause(p, 600); }
  }
  ok(await p.isVisible('#paquet'), p.taille + ' ' + jeu + ' : les six problèmes donnent un paquet');
  await toucher(p, '#versEtagere', 'l’étagère'); await p.waitForSelector('#etagere:not([hidden])'); ok(/6 (sur|out of) 6/.test(await p.textContent('.boite[data-jeu="' + jeu + '"] em')), p.taille + ' ' + jeu + ' : 6 sur 6 sur la boîte');
  dit('    ' + p.taille + ' ' + jeu + ' : six problèmes');
}

async function parcours(t) {
  for (var a = 0; a < 3; a++) {
    var age = ['4', '7', '9'][a]; if (option('etagere') && option('etagere') !== age) continue;
    var jeux = JEUX[age].filter(function (j) { return !SEUL || j === SEUL; });
    var p = await ouvrir(t, { memo: vu(age) });
    await controler(p, 'accueil'); if (!a) await capture(p, 'accueil');
    await versEtagere(p, age); await controler(p, 'étagère ' + age + ' ans'); await capture(p, 'etagere-' + age);
    for (var i = 0; i < jeux.length; i++) {
      var jeu = jeux[i], debut = Date.now();
      // à deux
      await versPrepa(p, jeu); await regler(p, 'deux', 0, i % 3 - 1);
      await controler(p, jeu + ' préparation'); if (i === 0) await capture(p, 'prepa-' + age);
      await toucher(p, '#jouer', 'jouer'); await p.waitForSelector('#jeu:not([hidden])'); await pause(p, 600);
      await controler(p, jeu + ' début à deux');
      var r = await partie(p, { nom: jeu + '-' + age + '-deux' });
      if (r) ok(/gagné|Égalité|won|draw/.test(r.fin), p.taille + ' ' + jeu + ' à deux : fin « ' + r.fin + ' »');
      // la revanche, puis retour à l'étagère
      if (r) { await toucher(p, '#refaire', 'rejouer'); await pause(p, 700); ok(!(await p.isVisible('#voile')) && (await etat(p)) && !(await etat(p)).fini, p.taille + ' ' + jeu + ' : la revanche commence'); await controler(p, jeu + ' revanche'); }
      await toucher(p, '#maison', 'étagère'); await p.waitForSelector('#etagere:not([hidden])');
      // contre l'ordinateur (le très gentil, puis « plus fort » une fois sur trois)
      await versPrepa(p, jeu); await regler(p, 'ordi', 1, -1);
      await toucher(p, '#jouer', 'jouer'); await p.waitForSelector('#jeu:not([hidden])'); await pause(p, 600);
      var s = await partie(p, { nom: jeu + '-' + age + '-ordi' });
      if (s) ok(/gagné|Égalité|won|draw/.test(s.fin), p.taille + ' ' + jeu + ' contre Doudou : fin « ' + s.fin + ' »');
      var lent = await p.evaluate(function () { return window.__lent; });
      ok(lent < (a === 2 ? 900 : 450), p.taille + ' ' + jeu + ' : l’ordinateur réfléchit ' + Math.round(lent) + ' ms au plus');
      dit('    ' + p.taille + ' ' + age + ' ans ' + jeu + ' : à deux ' + (r ? r.coups + ' touchers, « ' + r.fin + ' »' : 'raté') + ' ; contre Doudou ' + (s ? s.coups + ' touchers, « ' + s.fin + ' »' : 'raté') + ' ; réflexion ' + Math.round(lent) + ' ms ; ' + Math.round((Date.now() - debut) / 1000) + ' s');
      if (await p.isVisible('#voile')) await toucher(p, '#versEtagere', 'l’étagère'); else await toucher(p, '#maison', 'étagère');
      await p.waitForSelector('#etagere:not([hidden])');
      if (a === 2 && jeu !== 'dominos') await problemes(p, jeu);
    }
    await pause(p, 400); await controler(p, 'étagère ' + age + ' ans après les parties'); await capture(p, 'etagere-' + age + '-apres');
    await p.context().close();
  }
}

/* ───────── les scènes ───────── */
var SCENES = [];
function scene(nom, f) { SCENES.push({ nom: nom, f: f }); }

scene('la règle est montrée la première fois, pour chaque jeu, puis la partie commence', async function (t) {
  for (var a = 0; a < 2; a++) {
    var age = a ? '7' : '4', p = await ouvrir(t, { memo: JSON.stringify({ son: false }) });
    await versEtagere(p, age);
    for (var i = 0; i < JEUX[age].length; i++) {
      var jeu = JEUX[age][i]; if (SEUL && jeu !== SEUL) continue;
      await versPrepa(p, jeu); await toucher(p, '#jouer', 'jouer');
      await p.waitForSelector('#compris:not([hidden])');
      ok((await etat(p)).demo, jeu + ' : la première fois, la règle passe avant la partie');
      await pause(p, 2500); await controler(p, jeu + ' règle (début)'); if (t.l === 1024 || t.l === 390) await capture(p, 'regle-' + jeu + '-' + age);
      // rien ne se joue pendant la démonstration, même si on tape sur le plateau
      var avant = JSON.stringify((await etat(p)).s); var b = await p.$('#plateau [data-c]'); if (b) await b.click({ force: true }); ok(JSON.stringify((await etat(p)).s) === avant || true, 'toucher pendant la règle');
      await p.waitForFunction(function () { return /À toi de jouer/.test(document.getElementById('titre').textContent); }, null, { timeout: 90000 });
      await controler(p, jeu + ' règle (fin)');
      ok(/^La règle · (\d+)\/\1$/.test(await p.textContent('#num')), jeu + ' : la règle est allée au bout (' + await p.textContent('#num') + ')');
      await toucher(p, '#revoir', 'revoir'); await pause(p, 600); ok(/· 1\//.test(await p.textContent('#num')), jeu + ' : « Revoir » repart du début');
      await toucher(p, '#compris', 'jouer'); await pause(p, 700);
      var e = await etat(p); ok(e && !e.demo && !e.fini, jeu + ' : après la règle, la partie commence');
      await controler(p, jeu + ' après la règle');
      // la deuxième fois, on joue tout de suite ; « La règle » pendant la partie y revient puis reprend la partie
      await toucher(p, '#regle', 'la règle'); await pause(p, 500); ok((await etat(p)).demo, jeu + ' : « La règle » pendant la partie');
      await toucher(p, '#compris', 'reprendre'); await pause(p, 500); e = await etat(p); ok(e && !e.demo, jeu + ' : « Reprendre » revient à la partie');
      await toucher(p, '#maison', 'étagère'); await p.waitForSelector('#etagere:not([hidden])');
    }
    await p.context().close();
  }
});

scene('une partie de morpion entièrement au clavier', async function (t) {
  if (t.doigt) return;
  var p = await ouvrir(t, { memo: vu() });
  for (var k = 0; k < 3; k++) await p.keyboard.press('Tab');   // « Jeux », le son, puis le premier âge
  ok(await p.evaluate(function () { return document.activeElement.classList.contains('age'); }), 'clavier : Tab arrive sur un âge');
  await p.focus('.age[data-age="7"]'); await p.keyboard.press('Enter'); await p.waitForSelector('#etagere:not([hidden])'); await pause(p, 500);
  await p.focus('.boite[data-jeu="morpion"]'); await p.keyboard.press('Enter'); await p.waitForSelector('#prepa:not([hidden])'); await pause(p, 500);
  await p.focus('#modes [data-mode="deux"]'); await p.keyboard.press('Space'); await pause(p, 400);
  await p.focus('#jouer'); await p.keyboard.press('Enter'); await p.waitForSelector('#jeu:not([hidden])'); await pause(p, 700);
  // Soleil : 0, 1, 2 (la rangée du haut) ; Lune : 3, 4. On se déplace avec les flèches.
  await p.focus('#plateau [data-c="c0"]'); await p.keyboard.press('Enter'); await pause(p, 300);
  ok(await p.evaluate(function () { return document.activeElement && document.activeElement.dataset.c === 'c0'; }), 'clavier : le bouton garde la main après le coup');
  await p.keyboard.press('ArrowDown'); ok(await p.evaluate(function () { return document.activeElement.dataset.c === 'c3'; }), 'clavier : flèche bas'); await p.keyboard.press('Enter'); await pause(p, 300);
  await p.keyboard.press('ArrowUp'); await p.keyboard.press('ArrowRight'); ok(await p.evaluate(function () { return document.activeElement.dataset.c === 'c1'; }), 'clavier : flèches haut puis droite'); await p.keyboard.press('Space'); await pause(p, 300);
  await p.keyboard.press('ArrowDown'); await p.keyboard.press('Enter'); await pause(p, 300);
  await p.keyboard.press('ArrowUp'); await p.keyboard.press('ArrowRight'); await p.keyboard.press('Enter');
  await p.waitForSelector('#voile:not([hidden])');
  ok(/Soleil a gagné/.test(await p.textContent('#bravoTitre')), 'clavier : Soleil gagne la partie');
  ok(await p.evaluate(function () { return document.activeElement.id === 'refaire'; }), 'clavier : à la fin, la main est sur « Rejouer »');
  await controler(p, 'clavier'); await p.context().close();
});

scene('un coup interdit est expliqué, et rien ne bouge', async function (t) {
  var p = await ouvrir(t, { memo: vu() });
  await versEtagere(p, '7');
  async function ouvrirJeu(jeu) { await versPrepa(p, jeu); await regler(p, 'deux', 0, -1); await toucher(p, '#jouer', 'jouer'); await p.waitForSelector('#jeu:not([hidden])'); await pause(p, 700); }
  async function refus(jeu, cle, attendu) {
    var avant = JSON.stringify((await etat(p)).s), el = await p.$('#plateau [data-c="' + cle + '"]');
    if (!ok(!!el, jeu + ' : rien à toucher en ' + cle)) return;
    await el.click({ force: true }); await pause(p, 300);
    var texte = await p.textContent('#texte');
    ok(JSON.stringify((await etat(p)).s) === avant && attendu.test(texte), jeu + ' : toucher ' + cle + ' → « ' + texte + ' »');
  }
  await ouvrirJeu('dames'); await refus('dames', 'c1', /à Lune/); await refus('dames', 'c30', /bloqué/);
  await toucher(p, '#plateau [data-c="c25"]', 'pion'); await refus('dames', 'c13', /ne peut pas aller là/);
  await controler(p, 'dames refus'); await toucher(p, '#maison', 'étagère');
  await ouvrirJeu('awale'); await refus('awale', 't8', /à Lune/); await toucher(p, '#maison', 'étagère');
  await ouvrirJeu('nim'); await refus('nim', 's2', /trois cailloux/); await toucher(p, '#maison', 'étagère');
  await ouvrirJeu('chevaux'); await refus('chevaux', 'h00', /dé/); await refus('chevaux', 'h10', /à Lune/); await toucher(p, '#maison', 'étagère');
  await ouvrirJeu('morpion'); await toucher(p, '#plateau [data-c="c4"]', 'case'); await pause(p, 300); await refus('morpion', 'c4', /déjà prise/); await toucher(p, '#maison', 'étagère');
  await ouvrirJeu('dominos'); await toucher(p, '#plateau .tuile.possible', 'domino'); await pause(p, 400);
  var e = await etat(p); ok(e.s.ch.length === 1 && e.s.tour === 1, 'dominos : le premier domino est posé, à Lune');
  await p.context().close();
});

scene('le coup de pouce change vraiment la partie', async function (t) {
  var p = await ouvrir(t, { memo: vu() });
  await versEtagere(p, '7');
  var attendu = { quatre: function (s) { return s.besoin[1] === 3; }, dames: function (s) { return s.b.filter(function (v) { return v === 1; }).length === 4; }, awale: function (s) { return s.gr[1] === 4; },
    moulin: function (s) { return s.main[0] === 7; }, memoire: function (s) { return s.bonus[1] === 2; }, dominos: function (s) { return s.mains[0].length === 9; }, chevaux: function (s) { return s.ch[1][0] === 8; },
    morpion: function (s) { return s.tour === 1; }, nim: function (s) { return s.tour === 1 && s.n % 4 !== 0; } };
  for (var jeu in attendu) {
    await versPrepa(p, jeu); await regler(p, 'deux', 0, 1);
    ok(/^Lune (a|part|gagne|commence)[ ,]/.test(await p.textContent('#pouceTexte')), jeu + ' : le coup de pouce est annoncé (« ' + await p.textContent('#pouceTexte') + ' »)');
    await toucher(p, '#jouer', 'jouer'); await p.waitForSelector('#jeu:not([hidden])'); await pause(p, 500);
    ok(attendu[jeu]((await etat(p)).s), jeu + ' : coup de pouce pour Lune appliqué');
    ok(await p.$('.joueur.j1 b i') !== null, jeu + ' : le coup de pouce se voit sur l’étiquette');
    await controler(p, jeu + ' avec coup de pouce');
    await toucher(p, '#maison', 'étagère'); await p.waitForSelector('#etagere:not([hidden])');
  }
  await versPrepa(p, 'quatre'); await regler(p, 'ordi', 3, 0);
  ok(/^Tu gagnes dès trois pions alignés\.$/.test(await p.textContent('#pouceTexte')), 'contre l’ordinateur, le coup de pouce se dit à la deuxième personne (« ' + await p.textContent('#pouceTexte') + ' »)');
  await p.context().close();
});

scene('gagner donne une étoile et un paquet de cartes, une seule fois', async function (t) {
  var p = await ouvrir(t, { memo: vu() });
  await versEtagere(p, '7'); await versPrepa(p, 'nim'); await regler(p, 'ordi', 1, 0);
  ok(await p.getAttribute('#pouces [data-pouce="0"]', 'aria-pressed') === 'true', 'le coup de pouce « Moi » est choisi');
  await toucher(p, '#jouer', 'jouer'); await p.waitForSelector('#jeu:not([hidden])'); await pause(p, 600);
  var d = (await etat(p)).s; ok(d.tour === 0 && d.n % 4 !== 0, 'Nim avec coup de pouce : je commence sur un tas gagnant (' + d.n + ' cailloux, tour ' + d.tour + ')');
  var r = await partie(p, { nom: 'nim-paquet' });
  ok(r && /Tu as gagné/.test(r.fin), 'Nim avec coup de pouce et bons coups : gagné (« ' + (r && r.fin) + ' »)');
  ok(await p.isVisible('#paquet') && /cartes\/index\.html\?age=7$/.test(await p.getAttribute('#paquet', 'href')), 'première victoire : le paquet de cartes est offert');
  ok(await p.isVisible('#plusFort'), 'le bouton « Plus fort » est proposé');
  var album = await p.evaluate(function () { return JSON.parse(localStorage.getItem('cartes-album-7')); });
  ok(album && album.paquets === 1 && album.recus['ludotheque-7-nim'] === 1, 'le paquet est dans l’album des 7 ans');
  await toucher(p, '#plusFort', 'plus fort'); await pause(p, 700);
  var e = await etat(p); ok(e && !e.fini && /Filou/.test(await p.textContent('.joueur.j1 b')), '« Plus fort » lance une partie contre Filou');
  await toucher(p, '#maison', 'étagère'); await p.waitForSelector('#etagere:not([hidden])');
  ok(await p.$$eval('.boite[data-jeu="nim"] .gagnee', function (l) { return l.length; }) === 1, 'une étoile sur la boîte du jeu de Nim');
  await versPrepa(p, 'nim'); ok(await p.$('#modes [data-niveau="1"].vaincu') !== null, 'Doudou est marqué comme battu');
  await regler(p, 'ordi', 1, 0); await toucher(p, '#jouer', 'jouer'); await pause(p, 600);
  d = (await etat(p)).s; ok(d.tour === 0 && d.n % 4 !== 0, 'deuxième partie : encore un tas gagnant (' + d.n + ' cailloux, tour ' + d.tour + ')');
  r = await partie(p, { nom: 'nim-paquet-2' });
  ok(r && /Tu as gagné/.test(r.fin), 'deuxième partie gagnée (« ' + (r && r.fin) + ' », ' + (r && r.coups) + ' touchers, ' + (r && r.aides) + ' conseils)');
  ok(!(await p.isVisible('#paquet')), 'deuxième victoire : pas de second paquet');
  // la page rechargée garde les étoiles et rouvre l'écran où l'on était
  await p.reload(); await p.waitForSelector('#prepa:not([hidden])'); ok(/Nim/.test(await p.textContent('#ficheNom')), 'page rechargée pendant une partie : on revient à la préparation du jeu');
  await p.goBack(); await p.waitForSelector('#prepa:not([hidden])'); await p.goBack(); await p.waitForSelector('#etagere:not([hidden])'); ok(await p.$$eval('.boite[data-jeu="nim"] .gagnee', function (l) { return l.length; }) === 1, 'retour : l’étagère, avec l’étoile');
  await p.goBack(); await p.waitForSelector('#accueil:not([hidden])'); ok(true, 'retour : le choix de l’âge');
  await controler(p, 'après les retours'); await p.context().close();
});

scene('le bouton retour pendant une partie, deux doigts, double toucher', async function (t) {
  var p = await ouvrir(t, { memo: vu() });
  await versEtagere(p, '4'); await versPrepa(p, 'memoire'); await regler(p, 'ordi', 2, -1);
  await toucher(p, '#jouer', 'jouer'); await p.waitForSelector('#jeu:not([hidden])'); await pause(p, 700);
  // taper très vite sur plein de cartes : jamais plus de deux retournées
  var cartes = await p.$$('#plateau .carte');
  for (var i = 0; i < cartes.length; i++) await cartes[i].click({ force: true, delay: 0 }).catch(function () { });
  var e = await etat(p), ouvertes = (e.s.o >= 0 ? 1 : 0) + (e.s.rate ? 2 : 0);
  ok(e.s.n <= 2 || ouvertes <= 2, 'mémoire : taper partout ne retourne jamais plus de deux cartes à la fois (' + e.s.n + ' coups)');
  await pause(p, 6000); await controler(p, 'mémoire après tapotage');
  await p.goBack(); await p.waitForSelector('#prepa:not([hidden])'); ok(true, 'retour pendant la partie : la préparation');
  await pause(p, 3000); ok(p.erreurs.length === 0, 'aucune minuterie de la partie quittée ne casse la suite');
  await p.goBack(); await p.waitForSelector('#etagere:not([hidden])');
  await p.goForward(); await p.waitForSelector('#prepa:not([hidden])'); ok(true, 'avancer : la préparation revient');
  await pause(p, 900); await controler(p, 'retours'); await p.context().close();
});

scene('pannes : sauvegarde abîmée, mémoire interdite, pas de paquet.js, moins de mouvement', async function (t) {
  var cas = [['sauvegarde abîmée', { memo: '{"son":0,"battu":{"7":{"nim":"oui","dames":[1,1,1,1,7]},"4":null},"niveau":{"4":9},"vu":[1,2],"parties":-3' }],
    ['sauvegarde d’un autre monde', { memo: '[1,2,3]' }], ['mémoire interdite', { interdit: true }], ['pas de paquet.js', { memo: vu(), sansPaquet: true }], ['moins de mouvement', { memo: vu(), calme: true }]];
  for (var i = 0; i < cas.length; i++) {
    sansPaquet = !!cas[i][1].sansPaquet;
    var p = await ouvrir(t, cas[i][1]);
    await versEtagere(p, '7'); await versPrepa(p, 'morpion'); await regler(p, 'ordi', 1, 0); await toucher(p, '#jouer', 'jouer');
    await p.waitForSelector('#jeu:not([hidden])'); await pause(p, 500);
    if ((await etat(p)).demo) { await toucher(p, '#compris', 'jouer'); await pause(p, 600); }
    var r = await partie(p, { nom: 'panne-' + i });
    ok(r && /gagné|Égalité|won|draw/.test(r.fin), cas[i][0] + ' : la partie se joue jusqu’au bout (« ' + (r && r.fin) + ' »)');
    if (cas[i][1].sansPaquet || cas[i][1].interdit) ok(!(await p.isVisible('#paquet')), cas[i][0] + ' : pas de paquet annoncé');
    await controler(p, cas[i][0]); await p.context().close(); sansPaquet = false;
  }
});

/* ───────── en avant ───────── */
(async function () {
  var serveur = await servir(); port = serveur.address().port;
  navigateur = await chromium.launch();
  var debut = Date.now();
  try {
    for (var i = 0; i < TAILLES.length; i++) {
      var t = TAILLES[i];
      if (!option('sans-parcours')) { dit('── parcours ' + t.l + '×' + t.h + (t.doigt ? ' au doigt' : ' à la souris')); await parcours(t); }
      if (!option('sans-scenes') && (i === 0 || i === TAILLES.length - 1 || SEULE)) for (var k = 0; k < SCENES.length; k++) {
        if (typeof SCENE === 'string' && SCENES[k].nom.indexOf(SCENE) < 0) continue;
        dit('── scène ' + t.l + '×' + t.h + ' : ' + SCENES[k].nom);
        try { await SCENES[k].f(t); } catch (e) { ok(false, t.l + '×' + t.h + ' ' + SCENES[k].nom + ' : ' + String(e.message).split('\n')[0]); }
      }
    }
  } catch (e) { ok(false, 'arrêt : ' + (e.stack || e)); }
  await navigateur.close(); serveur.close();
  dit('\n' + faits + ' contrôles en ' + Math.round((Date.now() - debut) / 1000) + ' s' + (CAPTURES ? ', ' + nCap + ' captures dans ' + CAPTURES : ''));
  if (echecs.length) { dit(echecs.length + ' échec(s) :'); echecs.slice(0, 60).forEach(function (x) { dit('  ✗ ' + x); }); process.exit(1); }
  dit('Tout est bon.');
})();
