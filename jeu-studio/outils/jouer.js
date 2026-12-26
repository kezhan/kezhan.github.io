#!/usr/bin/env node
// node outils/jouer.js [--captures dossier] [--graines n] [--seul activite] [--age 4] [--taille 390x844d,1366x768] [--scenes [seules]]
// Joue vraiment au jeu dans Chromium (Playwright) : toutes les activités, aux deux âges, du premier au dernier défi,
// au doigt (390x844, 844x390, 1024x768) et à la souris (1366x768). À chaque défi, une erreur volontaire d'abord
// (Grigri doit aider), puis la bonne réponse, calculée ici avec donnees.js (même graine que la page).
// Sur la table lumineuse : de vrais traits au doigt ou à la souris, des tampons, des images, la lecture, la boîte à films.
// Puis les scènes « comme un enfant » : progression sans ?tout, paquets de cartes, rechargement, clavier seul,
// moins d'animations (rien ne démarre tout seul), cadence réelle du lecteur.
// À chaque écran : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, aucun texte coupé.
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;
var F = require('../grands.js'), D = require('../dessins.js');

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(path.join(__dirname, '..', '..'));
var CAPTURES = option('captures'), SEUL = option('seul'), GRAINES = +(option('graines') || 2), AGE = option('age'), SCENES = option('scenes');
var TAILLES = [[390, 844, true], [844, 390, true], [1024, 768, true], [1366, 768, false]];
if (SCENES === 'seules') TAILLES = [];
else if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (x) { var m = /^(\d+)x(\d+)(d?)$/.exec(x); return [+m[1], +m[2], !!m[3]]; });
var MIN = 44;

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; quoi = String(quoi).slice(0, 500); if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return vrai; }
function dit(s) { console.log(s); }

/* ───────── le serveur ───────── */
var TYPES = { html: 'text/html; charset=utf-8', js: 'text/javascript; charset=utf-8', css: 'text/css; charset=utf-8', jpg: 'image/jpeg', png: 'image/png' };
function servir() {
  return new Promise(function (res) {
    var s = http.createServer(function (q, r) {
      var p = decodeURIComponent(q.url.split('?')[0]); if (p.slice(-1) === '/') p += 'index.html';
      var f = path.join(RACINE, p);
      if (f.indexOf(RACINE) !== 0) { r.writeHead(403); r.end(); return; }
      fs.readFile(f, function (e, d) { if (e) { r.writeHead(404); r.end('absent'); return; } r.writeHead(200, { 'Content-Type': TYPES[f.split('.').pop()] || 'application/octet-stream' }); r.end(d); });
    });
    s.listen(0, '127.0.0.1', function () { res(s); });
  });
}

/* ───────── gestes ───────── */
function Joueur(page, doigt, ou) { this.p = page; this.doigt = doigt; this.ou = ou; this.cdp = null; }
Joueur.prototype = {
  centre: async function (sel) {
    var r = await this.p.evaluate(function (s) { var e = typeof s === 'string' ? document.querySelector(s) : null; if (!e) return null; var b = e.getBoundingClientRect(); return { x: b.left + b.width / 2, y: b.top + b.height / 2, w: b.width, h: b.height, off: e.disabled }; }, sel);
    return r;
  },
  touche: async function (sel, quoi) {
    var c = await this.centre(sel);
    if (!ok(c && c.w > 0 && !c.off, this.ou + ' : impossible de toucher ' + sel + ' (' + (quoi || '') + ')')) return false;
    // la cible doit vraiment être dessous (rien ne la recouvre)
    var dessus = await this.p.evaluate(function (a) { var e = document.elementFromPoint(a.x, a.y), c = document.querySelector(a.s); return !!e && (e === c || c.contains(e)); }, { x: c.x, y: c.y, s: sel });
    ok(dessus, this.ou + ' : ' + sel + ' est recouvert');
    if (this.doigt) await this.p.touchscreen.tap(c.x, c.y); else await this.p.mouse.click(c.x, c.y);
    await this.p.waitForTimeout(25);
    return true;
  },
  trait: async function (pts) {                             // un vrai trait : doigt (CDP) ou souris
    var i;
    if (this.doigt) {
      if (!this.cdp) this.cdp = await this.p.context().newCDPSession(this.p);
      await this.cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: pts[0][0], y: pts[0][1] }] });
      for (i = 1; i < pts.length; i++) await this.cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: pts[i][0], y: pts[i][1] }] });
      await this.cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
    } else {
      await this.p.mouse.move(pts[0][0], pts[0][1]); await this.p.mouse.down();
      for (i = 1; i < pts.length; i++) await this.p.mouse.move(pts[i][0], pts[i][1], { steps: 2 });
      await this.p.mouse.up();
    }
    await this.p.waitForTimeout(25);
  },
  classeTexte: function () { return this.p.evaluate(function () { return document.querySelector('#texte').className; }); },
  attend: async function (cls, quoi) {
    try { await this.p.waitForFunction(function (c) { return document.querySelector('#texte').className === c; }, cls, { timeout: 4000 }); return true; }
    catch (e) { ok(false, this.ou + ' : on attendait « ' + cls + ' » (' + quoi + '), on a « ' + (await this.classeTexte()) + ' » : ' + (await this.p.evaluate(function () { return document.querySelector('#texte').textContent; }))); return false; }
  }
};

/* ───────── contrôles d'écran ───────── */
async function inspecter(page, ou, min) {
  if (!(await page.evaluate(function () { return 'ontouchstart' in window; }))) { await page.mouse.move(3, 3); await page.waitForTimeout(220); }   // la souris ne survole rien, les boutons sont revenus en place
  try { await page.waitForFunction(function () { return !document.querySelector('.pop, .non'); }, null, { timeout: 1500 }); } catch (e) { /* on contrôle quand même */ }
  var r = await page.evaluate(function (MIN) {
    var W = innerWidth, H = innerHeight, mal = [], ecran = document.body.dataset.ecran;
    function vu(e) { var s = getComputedStyle(e); if (s.visibility === 'hidden' || s.display === 'none') return false; var b = e.getBoundingClientRect(); return b.width > 0 && b.height > 0 && !e.closest('[hidden]'); }
    function nom(e) { return e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') + (e.className && e.className.baseVal === undefined ? '.' + String(e.className).trim().split(/\s+/).join('.') : '') + (e.getAttribute('data-a') ? '[' + e.getAttribute('data-a') + ' ' + e.getAttribute('data-i') + ']' : ''); }
    if (document.documentElement.scrollWidth > W + 1 || document.documentElement.scrollHeight > H + 1) mal.push('la page déborde (' + document.documentElement.scrollWidth + 'x' + document.documentElement.scrollHeight + ')');
    var sec = document.querySelector('main > section:not([hidden])');
    Array.prototype.forEach.call(document.querySelectorAll('#barre a, #barre button, main button, main a, main .img, #texte, .zone, .boite, .carton, .enseigne, .legende, .reglage .nom'), function (e) {
      if (!vu(e)) return;
      var b = e.getBoundingClientRect();
      if (b.left < -1 || b.top < -1 || b.right > W + 1 || b.bottom > H + 1) mal.push(nom(e) + ' sort de l\'écran (' + Math.round(b.left) + ',' + Math.round(b.top) + ' → ' + Math.round(b.right) + ',' + Math.round(b.bottom) + ')');
      if ((e.tagName === 'BUTTON' || e.tagName === 'A') && (b.width < MIN - 0.5 || b.height < MIN - 0.5)) mal.push(nom(e) + ' trop petit pour le doigt (' + Math.round(b.width) + 'x' + Math.round(b.height) + ')');
      // rien ne sort de la scène ni de sa zone
      var z = e.closest('.zone, #bas, #consigne');
      if (z && z !== e && sec && sec.id === 'jeu' && !e.closest('#panneau')) { var q = z.getBoundingClientRect(); if (b.left < q.left - 1.5 || b.right > q.right + 1.5 || b.top < q.top - 1.5 || b.bottom > q.bottom + 1.5) mal.push(nom(e) + ' sort de sa zone ' + nom(z)); }
    });
    // textes coupés : les lettres elles-mêmes (leurs boîtes de ligne) doivent tenir dans le bouton, la bulle ou le carton qui les porte
    Array.prototype.forEach.call(document.querySelectorAll('#texte, .btn, .opt.txt, .reglage .nom, .atelier > b, .porte b, .porte .quoi, .porte .ou, .enseigne h1, .enseigne p, .fronton h2, #compte, .carton h2, .carton p, .legende, .boite h3, .boite p, .cadence, #retour span'), function (e) {
      if (!vu(e) || !e.textContent.trim()) return;
      var g = document.createRange(); g.selectNodeContents(e);
      var t = g.getBoundingClientRect(), h = e.closest('button, a, #texte, .reglage, .legende, .carton, .enseigne, .boite, .fronton') || e, b = h.getBoundingClientRect();
      if (t.left < b.left - 1 || t.right > b.right + 1 || t.top < b.top - 3 || t.bottom > b.bottom + 3) mal.push(nom(e) + ' : texte qui dépasse de ' + nom(h) + ' « ' + e.textContent.slice(0, 40) + ' »');
      var s = getComputedStyle(e);
      if ((s.overflowX !== 'visible' || s.overflowY !== 'visible') && (e.scrollWidth > e.clientWidth + 1 || e.scrollHeight > e.clientHeight + 1)) mal.push(nom(e) + ' : texte coupé « ' + e.textContent.slice(0, 40) + ' »');
      if (t.left < -1 || t.right > W + 1 || t.top < -1 || t.bottom > H + 1) mal.push(nom(e) + ' : texte hors de l\'écran « ' + e.textContent.slice(0, 40) + ' »');
    });
    var ti = document.querySelector('#titre');
    if (ti && vu(ti) && ti.scrollWidth > ti.clientWidth + 1) mal.push('le titre de l\'atelier est coupé « ' + ti.textContent + ' »');
    // les blocs du jeu ne se chevauchent pas, et la scène garde de la place
    if (ecran === 'jeu') {
      var c = document.querySelector('#consigne').getBoundingClientRect(), s = document.querySelector('#scene').getBoundingClientRect(), bb = document.querySelector('#bas'), ba = bb.getBoundingClientRect(), barre = document.querySelector('#son').getBoundingClientRect();
      function croise(a, b) { return a.width > 0 && b.width > 0 && a.left < b.right - 1 && b.left < a.right - 1 && a.top < b.bottom - 1 && b.top < a.bottom - 1; }
      if (croise(c, s)) mal.push('la consigne chevauche la scène'); if (croise(ba, s)) mal.push('les boutons chevauchent la scène'); if (croise(c, ba)) mal.push('la consigne chevauche les boutons');
      if (c.top < barre.bottom - 1) mal.push('la consigne passe sous la barre');
      if (s.width < 150 || s.height < 150) mal.push('la scène est trop petite (' + Math.round(s.width) + 'x' + Math.round(s.height) + ')');
      Array.prototype.forEach.call(document.querySelectorAll('#scene button.img, #scene .img.fixe, #scene .img.sujet'), function (e) { if (!vu(e)) return; var b = e.getBoundingClientRect(); if (b.width < 56 || b.height < 44) mal.push(nom(e) + ' : image trop petite (' + Math.round(b.width) + 'x' + Math.round(b.height) + ')'); });
      // deux boutons de la scène ne se recouvrent pas
      var bs = Array.prototype.filter.call(document.querySelectorAll('#scene button, #bas button'), function (e) { return vu(e) && !e.closest('#panneau'); }), i, j;
      if (document.querySelector('#panneau:not([hidden])')) bs = Array.prototype.filter.call(document.querySelectorAll('#panneau button'), vu);
      for (i = 0; i < bs.length; i++) for (j = i + 1; j < bs.length; j++) if (!bs[i].contains(bs[j]) && !bs[j].contains(bs[i]) && croise(bs[i].getBoundingClientRect(), bs[j].getBoundingClientRect())) mal.push(nom(bs[i]) + ' et ' + nom(bs[j]) + ' se recouvrent');
    }
    return mal;
  }, min || MIN);
  r.forEach(function (m) { ok(false, ou + ' : ' + m); });
  faits++;
}

/* ───────── jouer un défi ───────── */
var compteur = 0;
async function capture(page, nom) { if (CAPTURES) { await page.screenshot({ path: path.join(CAPTURES, nom + '.png') }); } }
async function jouerDefi(J, d, k, nomCapture) {
  var p = J.p, S, X, i, j, ou = J.ou, pair = (compteur++) % 2 === 0, fx, libres;
  await inspecter(p, ou + ' (départ)');
  if (nomCapture && k === 0) await capture(p, nomCapture);
  if (d.type === 'suite') {
    S = F.resoudre(d); libres = S.cases.map(function (c, n) { return c === 'F' ? -1 : n; }).filter(function (n) { return n >= 0; });
    // erreur volontaire : un mauvais ordre complet
    fx = F.faux(d).filter(function (x) { return x.cases.indexOf(-1) < 0; })[0];
    ok(await p.evaluate(function () { return document.querySelector('#bas [data-a="ok"]').disabled; }), ou + ' : Vérifier devrait attendre que tout soit posé');
    if (fx) {
      for (i = 0; i < libres.length; i++) await J.touche('.reserve [data-a="pal"][data-i="' + fx.cases[libres[i]] + '"]', 'mauvaise image');
      await inspecter(p, ou + ' (rempli)');
      await J.touche('#bas [data-a="ok"]', 'vérifier faux'); await J.attend('aide', 'mauvais ordre');
      await inspecter(p, ou + ' (aide)');
      await p.waitForTimeout(120);
      // tout reprendre, puis poser la solution ; une fois sur deux en visant d'abord la case
      for (i = 0; i < 8; i++) { var reste = await p.evaluate(function () { var e = document.querySelector('.bande [data-a="ote"]'); return e ? e.getAttribute('data-i') : null; }); if (reste === null) break; await J.touche('.bande [data-a="ote"][data-i="' + reste + '"]', 'reprendre'); }
    }
    X = pair ? libres.slice().reverse() : libres;
    if (!pair && fx) await J.touche('.bande [data-a="case"][data-i="' + X[0] + '"]', 'viser la première case');
    for (i = 0; i < X.length; i++) { if (pair) await J.touche('.bande [data-a="case"][data-i="' + X[i] + '"]', 'viser la case'); await J.touche('.reserve [data-a="pal"][data-i="' + S.cases[X[i]] + '"]', 'bonne image'); if (!pair && i < X.length - 1) { /* la case suivante est visée toute seule */ } }
    await J.touche('#bas [data-a="ok"]', 'vérifier');
  } else if (d.type === 'choix') {
    j = d.options.map(function (o, n) { return n; }).filter(function (n) { return n !== d.bon; })[pair ? 0 : d.options.length - 2];
    if (d.valide) {
      await J.touche('#bas [data-a="ok"]', 'valider sans choisir'); await J.attend('aide', 'rien de choisi');
      await J.touche('#scene [data-a="opt"][data-i="' + j + '"]', 'mauvaise option');
      ok(await p.evaluate(function (n) { return document.querySelectorAll('#scene .opt')[n].getAttribute('aria-pressed') === 'true'; }, j), ou + ' : l\'option touchée n\'est pas marquée');
      await J.touche('#bas [data-a="ok"]', 'valider faux'); await J.attend('aide', 'mauvaise option');
      await inspecter(p, ou + ' (aide)');
      if (d.tourne) await p.waitForTimeout(150);
      await J.touche('#scene [data-a="opt"][data-i="' + d.bon + '"]', 'bonne option');
      await J.touche('#bas [data-a="ok"]', 'valider');
    } else {
      await J.touche('#scene [data-a="opt"][data-i="' + j + '"]', 'mauvaise option'); await J.attend('aide', 'mauvaise option');
      ok(await p.evaluate(function (n) { return document.querySelectorAll('#scene .opt')[n].disabled; }, j), ou + ' : la mauvaise option reste ouverte');
      await inspecter(p, ou + ' (aide)');
      await J.touche('#scene [data-a="opt"][data-i="' + d.bon + '"]', 'bonne option');
    }
  } else if (d.type === 'regle') {
    await J.touche('#bas [data-a="ok"]', 'vérifier le départ'); await J.attend('aide', 'réglage de départ');
    await inspecter(p, ou + ' (aide)');
    // on essaie toutes les options (l'aperçu doit suivre), puis les bonnes
    for (i = 0; i < d.reglages.length; i++) for (j = 0; j < d.reglages[i].options.length; j++) await J.touche('#scene [data-a="reg"][data-i="' + i + '-' + j + '"]', 'réglage');
    for (i = 0; i < d.reglages.length; i++) await J.touche('#scene [data-a="reg"][data-i="' + i + '-' + d.bon[i] + '"]', 'bon réglage');
    await J.touche('#bas [data-a="ok"]', 'vérifier');
  } else if (d.type === 'marque') {
    j = d.cases.map(function (c, n) { return n; }).filter(function (n) { return d.pistes[0].bon.indexOf(n) < 0; })[pair ? 0 : 1];
    await J.touche('#scene [data-a="cel"][data-i="' + j + '"]', 'mauvaise case');
    if (d.synchro) { await J.touche('#bas [data-a="ecoute"]', 'écouter'); await p.waitForTimeout(350); ok(await p.evaluate(function () { return document.querySelector('.film').classList.contains('joue'); }), ou + ' : Écouter ne lance pas le film'); await inspecter(p, ou + ' (lecture)'); }
    await J.touche('#bas [data-a="ok"]', 'vérifier faux'); await J.attend('aide', 'mauvaise case');
    await inspecter(p, ou + ' (aide)');
    await p.waitForTimeout(120);
    ok(await p.evaluate(function () { return document.querySelectorAll('#scene .marque').length === 0; }), ou + ' : la mauvaise marque n\'a pas été retirée');
    for (i = 0; i < d.pistes.length; i++) {
      if (d.pistes.length > 1) await J.touche('#bas [data-a="piste"][data-i="' + i + '"]', 'choisir la piste');
      for (j = 0; j < d.pistes[i].bon.length; j++) await J.touche('#scene [data-a="cel"][data-i="' + d.pistes[i].bon[j] + '"]', 'bonne case');
    }
    await inspecter(p, ou + ' (marqué)');
    await J.touche('#bas [data-a="ok"]', 'vérifier');
  } else if (d.type === 'place') {
    // le départ est faux ; on essaie le film, puis chaque image est tirée du doigt, un carreau à côté, et corrigée au bouton
    await J.touche('#bas [data-a="ok"]', 'vérifier le départ'); await J.attend('aide', 'départ');
    await inspecter(p, ou + ' (aide)');
    await J.touche('#bas [data-a="essai"]', 'essayer'); await p.waitForTimeout(300);
    ok(await p.evaluate(function () { return window.__studio.jeu.sujet && window.__studio.jeu.sujet.L.joue; }), ou + ' : Essayer ne lance pas le film');
    fx = await p.evaluate(function () { var b = document.querySelector('.quadrille').getBoundingClientRect(); return [b.left, b.top, b.width / 160, b.height / 120]; });
    async function lache(n, v) {                           // du haut du dessin posé jusqu'au carreau v, par petits pas
      var a = D.endroit(d.sens, d.max, d.bon.length, n, d.depart[n]), b = D.endroit(d.sens, d.max, d.bon.length, n, v), t = [], q;
      for (q = 0; q <= 5; q++) t.push([fx[0] + fx[2] * (a[0] + (b[0] - a[0]) * q / 5), fx[1] + fx[3] * (a[1] + (b[1] - a[1]) * q / 5)]);
      await J.trait(t);
    }
    for (i = 0; i < d.libres.length; i++) {
      X = d.libres[i]; j = d.bon[X] < d.max ? 1 : -1; await lache(X, d.bon[X] + j);
      ok(await p.evaluate(function (a) { return window.__studio.jeu.S.v[a[0]]; }, [X]) === d.bon[X] + j, ou + ' : le doigt ne pose pas le dessin ' + (X + 1) + ' au bon carreau');
      await J.touche('#bas [data-a="' + (j > 0 ? 'moins' : 'davantage') + '"]', 'un carreau');
    }
    X = await p.evaluate(function () { return window.__studio.jeu.S.v; }); ok(JSON.stringify(X) === JSON.stringify(d.bon), ou + ' : positions ' + X + ' au lieu de ' + d.bon);
    await inspecter(p, ou + ' (placé)');
    await J.touche('#bas [data-a="ok"]', 'vérifier');
  } else if (d.type === 'cine') {
    if (d.etape !== 'projection') {
      await J.touche('#bas [data-a="ok"]', 'valider sans choisir'); await J.attend('aide', 'rien de choisi');
      for (i = 0; i < 3; i++) await J.touche('#scene [data-a="opt"][data-i="' + i + '"]', 'regarder les choix');
      await J.touche('#scene [data-a="opt"][data-i="' + (compteur % 3) + '"]', 'choisir');
      await J.touche('#bas [data-a="ok"]', 'valider');
      return true;
    }
    await J.touche('#bas [data-a="ok"]', 'action');
  }
  if (!(await J.attend('bravo', 'bonne réponse'))) return false;
  await inspecter(p, ou + ' (bravo)');
  if (nomCapture && k === 1) await capture(p, nomCapture + '-bravo');
  await J.touche('#bas [data-a="suite"]', 'continuer');
  return true;
}

/* la table lumineuse */
async function jouerStudio(J, nomCapture) {
  var p = J.p, ou = J.ou, r, i, n;
  function A() { return p.evaluate(function () { var a = window.__studio.atelier(); return { n: a.images.length, i: a.i, traits: a.images.map(function (im) { return im.length; }), ips: a.ips, pelure: a.pelure, joue: !!a.joue, place: a.place, films: window.__studio.memo.films.length }; }); }
  await inspecter(p, ou + ' (départ)');
  await J.touche('#bas [data-a="fini"]', 'finir trop tôt'); await J.attend('aide', 'finir sans film');
  await J.touche('#scene [data-a="lit"]', 'lire une seule image'); await J.attend('aide', 'lire sans film');
  r = await J.centre('#feuille');
  function pt(fx, fy) { return [r.x + (fx - 0.5) * r.w, r.y + (fy - 0.5) * r.h]; }
  await J.trait([pt(0.2, 0.7), pt(0.3, 0.5), pt(0.4, 0.7), pt(0.5, 0.5), pt(0.6, 0.7)]);
  ok((await A()).traits[0] === 1, ou + ' : le trait n\'est pas dessiné');
  await J.touche('#scene [data-a="encre"][data-i="1"]', 'crayon rouge');
  await J.trait([pt(0.1, 0.2), pt(0.2, 0.3), pt(0.3, 0.2)]);
  await J.touche('#scene [data-a="annule"]', 'annuler'); ok((await A()).traits[0] === 1, ou + ' : annuler ne retire pas le trait');
  await J.touche('#scene [data-a="tampon"][data-i="grigri"]', 'tampon');
  await J.touche('#feuille', 'poser Grigri'); ok((await A()).traits[0] === 2, ou + ' : le tampon n\'est pas posé');
  for (i = 0; i < 3; i++) {                                // trois copies, chacune avec un tampon un peu plus loin
    await J.touche('#scene [data-a="copie"]', 'copier l\'image');
    await J.touche('#scene [data-a="tampon"][data-i="' + ['balle', 'etoile', 'coeur'][i] + '"]', 'tampon');
    await J.trait([pt(0.2 + i * 0.2, 0.25)]);
  }
  n = await A(); ok(n.n === 4 && n.i === 3 && n.traits.join() === '2,3,4,5', ou + ' : les copies ne vont pas (' + JSON.stringify(n) + ')');
  ok(await p.evaluate(function () { return document.querySelector('#feuille g[opacity]') !== null; }), ou + ' : pas de pelure d\'oignon');
  await J.touche('#scene [data-a="pelure"]', 'pelure'); ok(await p.evaluate(function () { return document.querySelector('#feuille g[opacity]') === null; }), ou + ' : la pelure ne s\'éteint pas');
  await J.touche('#scene [data-a="pelure"]', 'pelure');
  await J.touche('#scene [data-a="plus"]', 'image vide'); await J.touche('#scene [data-a="ote"]', 'retirer l\'image'); ok((await A()).n === 4, ou + ' : ajouter puis retirer une image');
  await J.touche('#scene [data-a="va"][data-i="1"]', 'aller à l\'image 2'); ok((await A()).i === 1, ou + ' : aller à une image');
  await inspecter(p, ou + ' (4 images)');
  if (nomCapture) await capture(p, nomCapture);
  await J.touche('#scene [data-a="ips"]', 'cadence'); ok((await A()).ips === 12, ou + ' : cadence');
  await J.touche('#scene [data-a="lit"]', 'lire'); await p.waitForTimeout(500);
  n = await A(); ok(n.joue, ou + ' : le film ne joue pas');
  ok(await p.evaluate(function () { return document.querySelector('.vuette.ici') !== null; }), ou + ' : pas d\'image courante pendant la lecture');
  await inspecter(p, ou + ' (lecture)');
  await J.touche('#scene [data-a="lit"]', 'arrêter'); ok(!(await A()).joue, ou + ' : le film ne s\'arrête pas');
  await J.touche('#bas [data-a="garde"]', 'garder'); await J.attend('bravo', 'film gardé');
  n = await A(); ok(n.films >= 1 && n.place >= 0, ou + ' : le film n\'est pas gardé');
  await J.touche('#bas [data-a="films"]', 'mes films'); await inspecter(p, ou + ' (mes films)');
  if (nomCapture) await capture(p, nomCapture + '-films');
  await J.touche('#panneau [data-a="neuf"]', 'nouveau film'); ok((await A()).n === 1, ou + ' : nouveau film');
  await J.touche('#bas [data-a="films"]', 'mes films'); await J.touche('#panneau [data-a="ouvre"][data-i="0"]', 'ouvrir le film'); ok((await A()).n === 4, ou + ' : le film gardé ne se rouvre pas');
  await J.touche('#scene [data-a="lit"]', 'lire'); await p.waitForTimeout(200);
  await J.touche('#bas [data-a="fini"]', 'fini');
  return true;
}

async function jouerActivite(page, base, age, i, g, doigt, taille) {
  var act = F.ACT[age][i], defis = F.defis(age, act.id, g), ou = taille + ' ' + age + ' ans ' + act.id + ' g' + g, J = new Joueur(page, doigt, ou), k, bien = true;
  await page.goto(base + 'style.css');                    // hors du jeu : en partant, il pourrait réécrire le niveau
  await page.evaluate(function (a) {                       // la série difficile s'ouvre à un joueur de 12 ans
    localStorage.clear(); if (a === 9) localStorage.setItem('joueurs-v1', JSON.stringify({ actif: 'essai1', liste: [{ id: 'essai1', nom: 'Essai', perso: 'chat', couleur: '#e2543b', age: '12' }] }));
  }, age);
  await page.goto(base + '?tout&presse&graine=' + g);
  await J.touche('#age' + (age === 4 ? 4 : 7), 'âge');
  if (age === 9 && await page.evaluate(function () { return document.body.dataset.serie; }) !== '9') await J.touche('#plusDifficile', 'plus difficile');
  if (i === 0 && g === 1) { await inspecter(page, ou + ' (ateliers)'); await capture(page, taille + '-' + age + '-ateliers'); }
  await J.touche('.atelier[data-i="' + i + '"]', 'atelier');
  await page.waitForTimeout(60);
  if (act.id === 'libre') bien = await jouerStudio(J, g === 1 ? taille + '-' + age + '-' + act.id : null);
  else for (k = 0; k < defis.length && bien; k++) { J.ou = ou + ' défi ' + (k + 1); bien = await jouerDefi(J, defis[k], k, g === 1 ? taille + '-' + age + '-' + act.id : null); }
  if (!bien) { await capture(page, 'ECHEC-' + taille + '-' + age + '-' + act.id + '-g' + g); return; }
  try { await page.waitForFunction(function () { return document.body.dataset.ecran === 'fete'; }, null, { timeout: 3000 }); } catch (e) { ok(false, ou + ' : pas de fête à la fin'); return; }
  await inspecter(page, ou + ' (fête)');
  if (i === 2 && g === 1) await capture(page, taille + '-' + age + '-fete');
  ok(await page.evaluate(function (a) { return JSON.parse(localStorage.getItem('studio-v1')).fait[a.age].indexOf(a.id) >= 0; }, { age: age, id: act.id }), ou + ' : l\'activité n\'est pas notée');
}

/* ───────── scènes « comme un enfant » ───────── */
async function scenes(nav, base) {
  var ctx, page, J, erreurs = [], d, i, k, n, t;
  function neuf(opts) { return nav.newContext(Object.assign({ viewport: { width: 1024, height: 768 }, hasTouch: false }, opts || {})).then(function (c) { ctx = c; return c.newPage(); }).then(function (p) { page = p; p.on('pageerror', function (e) { erreurs.push(String(e)); }); p.on('console', function (m) { if (m.type() === 'error') erreurs.push(m.text()); }); return p; }); }

  dit('Scène : progression, paquets de cartes, rechargement');
  await neuf(); J = new Joueur(page, false, 'progression');
  await page.goto(base + '?presse&graine=4'); await inspecter(page, 'accueil'); await capture(page, 'accueil-1024');
  await J.touche('#age4');
  ok(await page.evaluate(function () { var a = document.querySelectorAll('.atelier'); return !a[0].disabled && a[1].disabled && a[7].disabled; }), 'progression : seul le premier atelier devrait être ouvert');
  for (i = 0; i < 3; i++) {
    await J.touche('.atelier[data-i="' + i + '"]'); d = F.defis(4, F.ACT[4][i].id, 4);
    for (k = 0; k < d.length; k++) { J.ou = 'progression ' + F.ACT[4][i].id + ' ' + (k + 1); if (!(await jouerDefi(J, d[k], k))) return; }
    await page.waitForFunction(function () { return document.body.dataset.ecran === 'fete'; }, null, { timeout: 3000 });
    if (i < 2) { ok(await page.evaluate(function () { return !document.querySelector('.cadeau'); }), 'paquet offert trop tôt'); await J.touche('#versCarte'); ok(await page.evaluate(function (n) { var a = document.querySelectorAll('.atelier'); return a[n].classList.contains('fait') && !a[n + 1].disabled && a[n + 2].disabled; }, i), 'progression : l\'atelier suivant ne s\'ouvre pas'); }
  }
  ok(await page.evaluate(function () { var c = document.querySelector('.cadeau a'); return !!c && /cartes\/index\.html\?age=4$/.test(c.getAttribute('href')) && JSON.parse(localStorage.getItem('cartes-album-4')).paquets === 1; }), 'pas de paquet de cartes après trois ateliers');
  await inspecter(page, 'fête avec paquet'); await capture(page, 'fete-paquet');
  await page.reload();
  ok(await page.evaluate(function () { return document.querySelector('#age4 .ou').textContent === '3 / 8' && document.querySelector('#age7 .ou').textContent === '0 / 10'; }), 'le rechargement oublie la progression');
  await J.touche('#age7');
  ok(await page.evaluate(function () { var a = document.querySelectorAll('.atelier'); return !a[0].disabled && a[1].disabled && !a[9].disabled; }), '7 ans : le premier atelier et Mon studio devraient être ouverts');
  // le son coupé se retient, et les bruitages montrent alors leur image
  await J.touche('#son'); await page.reload();
  ok(await page.evaluate(function () { return document.querySelector('#son').getAttribute('aria-pressed') === 'true'; }), 'le son coupé n\'est pas retenu');
  await ctx.close();

  dit('Scène : le clavier seul');
  await neuf(); J = new Joueur(page, false, 'clavier');
  await page.goto(base + '?tout&presse&graine=6');
  async function va(sel) { for (var q = 0; q < 80; q++) { if (await page.evaluate(function (s) { return document.activeElement === document.querySelector(s); }, sel)) return true; await page.keyboard.press('Tab'); } ok(false, 'clavier : impossible d\'atteindre ' + sel); return false; }
  await va('#age4'); await page.keyboard.press('Enter');
  ok(await page.evaluate(function () { return document.body.dataset.ecran === 'carte' && document.activeElement.classList.contains('atelier'); }), 'clavier : pas de focus sur les ateliers');
  await page.keyboard.press('Enter');
  d = F.defis(4, 'ordre', 6)[0]; var sol = F.resoudre(d);
  for (i = 0; i < sol.cases.length; i++) if (sol.cases[i] !== 'F') { await va('.reserve [data-a="pal"][data-i="' + sol.cases[i] + '"]'); await page.keyboard.press(i % 2 ? ' ' : 'Enter'); }
  ok(await page.evaluate(function () { return document.activeElement.getAttribute('data-a') === 'ok'; }), 'clavier : le focus devrait arriver sur Vérifier');
  await page.keyboard.press('Enter'); await J.attend('bravo', 'clavier');
  ok(await page.evaluate(function () { return document.activeElement.getAttribute('data-a') === 'suite'; }), 'clavier : le focus devrait arriver sur Continuer');
  await page.keyboard.press('Escape'); ok(await page.evaluate(function () { return document.body.dataset.ecran === 'carte'; }), 'clavier : Échap ne revient pas aux ateliers');
  await page.keyboard.press('Escape'); await va('#age7'); await page.keyboard.press('Enter');
  await va('.atelier[data-i="9"]'); await page.keyboard.press('Enter');
  await va('#scene [data-a="tampon"][data-i="balle"]'); await page.keyboard.press('Enter');
  await va('#feuille'); await page.keyboard.press(' ');
  for (k = 0; k < 2; k++) { await va('#scene [data-a="copie"]'); await page.keyboard.press('Enter'); await va('#feuille'); for (i = 0; i < 4; i++) await page.keyboard.press('ArrowRight'); await page.keyboard.press('Enter'); }
  await va('#scene [data-a="encre"][data-i="2"]'); await page.keyboard.press('Enter'); await va('#feuille');
  await page.keyboard.press(' '); for (i = 0; i < 5; i++) await page.keyboard.press('ArrowDown'); await page.keyboard.press(' ');
  n = await page.evaluate(function () { var a = window.__studio.atelier(); return a.images.map(function (im) { return im.length; }).join() + '|' + a.images[2][im3()].p.length; function im3() { return a.images[2].length - 1; } });
  ok(n === '1,2,4|12', 'clavier : dessin sur la table lumineuse (' + n + ')');
  await va('#scene [data-a="lit"]'); await page.keyboard.press('Enter'); await page.waitForTimeout(300);
  ok(await page.evaluate(function () { return window.__studio.atelier().joue && document.activeElement.getAttribute('data-a') === 'lit'; }), 'clavier : lecture du film');
  await page.keyboard.press('Enter'); await va('#bas [data-a="films"]'); await page.keyboard.press('Enter');
  ok(await page.evaluate(function () { return document.activeElement.getAttribute('data-a') === 'ferme'; }), 'clavier : le focus devrait entrer dans Mes films');
  await page.keyboard.press('Escape'); ok(await page.evaluate(function () { return document.querySelector('#panneau').hidden && document.body.dataset.ecran === 'jeu'; }), 'clavier : Échap devrait fermer Mes films');
  await va('#bas [data-a="fini"]'); await page.keyboard.press('Enter');
  ok(await page.evaluate(function () { return document.body.dataset.ecran === 'fete' && JSON.parse(localStorage.getItem('studio-v1')).films.length === 1; }), 'clavier : fin du studio, film gardé');
  await page.reload(); ok(await page.evaluate(function () { return window.__studio.memo.films.length === 1 && window.__studio.memo.films[0].images.length === 3; }), 'le film gardé ne survit pas au rechargement');
  await ctx.close();

  dit('Scène : la cadence réelle du lecteur');
  await neuf(); J = new Joueur(page, false, 'cadence');
  await page.goto(base + '?tout&graine=3'); await J.touche('#age7'); await J.touche('.atelier[data-i="1"]'); await page.waitForTimeout(300);
  for (i = 0; i < 4; i++) {
    k = [2, 6, 12, 24][i];
    await J.touche('#scene [data-a="opt"][data-i="' + i + '"]');
    n = await page.evaluate(function () { return new Promise(function (res) { var c = 0, e = document.querySelector('.sujet .toile'), o = new MutationObserver(function () { c++; }); o.observe(e, { childList: true }); var t0 = performance.now(); setTimeout(function () { o.disconnect(); res(c * 1000 / (performance.now() - t0)); }, 2000); }); });
    ok(Math.abs(n - k) <= Math.max(1, k * 0.08), 'cadence : ' + n.toFixed(1) + ' images par seconde mesurées au lieu de ' + k);
    dit('  ' + k + ' images par seconde demandées, ' + n.toFixed(2) + ' mesurées');
  }
  await ctx.close();

  dit('Scène : moins d\'animations (rien ne démarre tout seul)');
  await neuf({ reducedMotion: 'reduce' }); J = new Joueur(page, false, 'calme');
  await page.goto(base + '?tout&graine=3'); await J.touche('#age7');
  for (i = 0; i < 9; i++) {
    await J.touche('.atelier[data-i="' + i + '"]'); await page.waitForTimeout(250);
    ok(await page.evaluate(function () { return document.querySelectorAll('.film.joue').length === 0; }), 'calme : un film démarre tout seul (' + F.ACT[7][i].id + ')');
    await J.touche('#maison');
  }
  await J.touche('.atelier[data-i="6"]'); d = F.defis(7, 'decor', 3)[0]; sol = F.resoudre(d);
  for (i = 0; i < 3; i++) await J.touche('.reserve [data-a="pal"][data-i="' + sol.cases[i] + '"]');
  await J.touche('#bas [data-a="ok"]'); await J.attend('bravo', 'calme'); await page.waitForTimeout(300);
  ok(await page.evaluate(function () { return document.querySelectorAll('.film.joue').length === 0 && !!document.querySelector('.film .lire'); }), 'calme : le film de récompense démarre tout seul');
  t = await page.evaluate(function () { return document.querySelector('.sujet .toile').innerHTML; });
  await J.touche('.film .lire'); await page.waitForTimeout(500);
  ok(await page.evaluate(function (a) { return document.querySelector('.film').classList.contains('joue') && document.querySelector('.sujet .toile').innerHTML !== a; }, t), 'calme : le film ne démarre pas quand l\'enfant touche Lire');
  await J.touche('.film .lire'); ok(await page.evaluate(function () { return !document.querySelector('.film').classList.contains('joue'); }), 'calme : pause');
  await J.touche('#maison'); await J.touche('#maison'); await J.touche('#age4');
  for (i = 0; i < 8; i++) { await J.touche('.atelier[data-i="' + i + '"]'); await page.waitForTimeout(200); ok(await page.evaluate(function () { return document.querySelectorAll('.film.joue').length === 0; }), 'calme : un film démarre tout seul (' + F.ACT[4][i].id + ')'); await inspecter(page, 'calme ' + F.ACT[4][i].id); await J.touche('#maison'); }
  await ctx.close();

  dit('Scène : stockage abîmé ou interdit');
  await neuf(); await page.goto(base + '?tout&graine=2');
  await page.evaluate(function () { localStorage.setItem('studio-v1', '{"fait":{"4":["ordre","ordre","xx",3],"7":"non"},"films":[{"images":[[{"p":["a"]}]]},{"ips":99,"images":[[{"c":0,"p":[1,2,3,4]}]]},7],"paquets":[1]}'); });
  await page.reload();
  ok(await page.evaluate(function () { return document.querySelector('#age4 .ou').textContent === '1 / 8' && window.__studio.memo.films.length === 1 && window.__studio.memo.films[0].ips === 6; }), 'un stockage abîmé devrait être nettoyé');
  await ctx.close();
  await neuf(); await page.addInitScript(function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new Error('interdit'); } }); });
  J = new Joueur(page, false, 'sans stockage'); await page.goto(base + '?tout&presse&graine=2'); await J.touche('#age4'); await J.touche('.atelier[data-i="1"]');
  d = F.defis(4, 'manque', 2); for (k = 0; k < d.length; k++) await jouerDefi(J, d[k], k);
  ok(await page.evaluate(function () { return document.body.dataset.ecran === 'fete'; }), 'sans stockage : le jeu devrait marcher quand même');
  await ctx.close();
  ok(erreurs.length === 0, 'scènes : erreurs JavaScript : ' + erreurs.join(' | '));
}

(async function () {
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port + '/jeu-studio/', nav = await chromium.launch(), t, a, i, g;
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  for (t = 0; t < TAILLES.length; t++) {
    var T = TAILLES[t], taille = T[0] + 'x' + T[1], erreurs = [];
    var ctx = await nav.newContext({ viewport: { width: T[0], height: T[1] }, hasTouch: T[2], isMobile: T[2] && T[0] < 900, deviceScaleFactor: 1 });
    var page = await ctx.newPage();
    page.on('pageerror', function (e) { erreurs.push(String(e)); }); page.on('console', function (m) { if (m.type() === 'error' || m.type() === 'warning') erreurs.push(m.text()); });
    page.on('response', function (r) { if (r.status() >= 400) erreurs.push(r.status() + ' ' + r.url()); });
    dit(taille + (T[2] ? ' (au doigt)' : ' (à la souris)'));
    await page.goto(base); await inspecter(page, taille + ' accueil'); await capture(page, taille + '-accueil');
    for (a = 0; a < 3; a++) {
      var age = [4, 7, 9][a]; if (AGE && +AGE !== age) continue;
      for (i = 0; i < F.ACT[age].length; i++) {
        if (SEUL && F.ACT[age][i].id !== SEUL) continue;
        for (g = 1; g <= (F.ACT[age][i].id === 'libre' ? 1 : GRAINES); g++) await jouerActivite(page, base, age, i, g, T[2], taille);
      }
    }
    ok(erreurs.length === 0, taille + ' : erreurs dans la console : ' + erreurs.slice(0, 5).join(' | '));
    await ctx.close();
  }
  if (SCENES) await scenes(nav, base);
  await nav.close(); srv.close();
  if (echecs.length) { console.log('\n' + echecs.length + ' échec(s) sur ' + faits + ' contrôles.'); process.exit(1); }
  console.log('\nTout va bien : ' + faits + ' contrôles.');
})().catch(function (e) { console.error(e); process.exit(1); });
