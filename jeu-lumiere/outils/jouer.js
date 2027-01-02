#!/usr/bin/env node
// Joue vraiment au jeu « Le phare et les ombres » dans Chromium (Playwright), avec de vrais touchers.
//
//   node jeu-lumiere/outils/jouer.js [options]
//     --url http://…/jeu-lumiere/   joue sur un site déjà servi (sinon le script lance son propre serveur, port au hasard)
//     --racine dossier              sert un autre dossier que ce dépôt (pour comparer avec une ancienne version)
//     --captures dossier            où ranger les images de chaque écran (par défaut : dossier temporaire hors du dépôt)
//     --tailles 1180x820,390x844    seulement ces tailles (par défaut les cinq : 1180x820 820x1180 1024x768 844x390 390x844)
//     --etapes 0,1,5              seulement ces étapes (0 : l'étoile)
//     --vite                        une seule taille (1180x820)
//     --sans-betises                seulement les parcours complets
//     --betises                     seulement les bêtises et les pannes
//     --perf [fichier.json]         mesure aussi la fluidité (processeur ralenti 4 fois, médiane de 3 passes)
//     --perf-seule [fichier.json]   rien que la fluidité ; à lancer sous « flock /tmp/claude-perf.lock » sur une machine partagée
//
// Ce qui est joué : tous les défis des six étapes (jeu-lumiere/annees.js), à chaque taille, jusqu'à l'écran de fin, en glissant les
// poignées du canvas (lampe, miroirs, Terre, Soleil, prisme, Lune) et en touchant les réponses ; à chaque défi une
// mauvaise réponse d'abord, pour voir l'aide. Puis les bêtises d'un enfant et les pannes : touchers au hasard, double
// toucher, deux doigts, toucher annulé, sauvegarde abîmée, localStorage interdit, pas de voix, paquet.js absent (404),
// animations réduites, son coupé, rechargement et retour en cours de partie, tablette qu'on tourne.
// Ce qui est relevé : erreurs JavaScript et de console, requêtes en échec, page ou élément qui déborde de l'écran,
// cibles tactiles de moins de 44 px, texte coupé, défi gagné sans rien faire de juste.
// Code de sortie : 0 si tout va bien, 1 au moindre défaut.
'use strict';
var http = require('http'), fs = require('fs'), path = require('path'), os = require('os');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
if (ARG.indexOf('--help') >= 0 || ARG.indexOf('-h') >= 0) { console.log(fs.readFileSync(__filename, 'utf8').split('\n').slice(1, 23).join('\n').replace(/^\/\/ ?/gm, '')); process.exit(0); }
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(option('racine') || path.join(__dirname, '..', '..'));
var URL0 = typeof option('url') === 'string' ? option('url') : '';
var CAPTURES = typeof option('captures') === 'string' ? path.resolve(option('captures')) : path.join(os.tmpdir(), 'jeu-lumiere-captures');
var TOUTES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
var TAILLES = option('vite') ? [TOUTES[0]] : typeof option('tailles') === 'string' ? option('tailles').split(',').map(function (t) { return t.split('x').map(Number); }) : TOUTES;
var PERF = option('perf') || option('perf-seule'), PERF_SEULE = !!option('perf-seule');
var MIN = 44;

var defauts = [], controles = 0;
function ok(vrai, quoi) { controles++; if (!vrai) { defauts.push(quoi); console.log('  ✗ ' + quoi); } return !!vrai; }
function dit(s) { console.log(s); }
function pause(ms) { return new Promise(function (r) { setTimeout(r, ms); }); }

/* ───────────────────────────── le serveur ───────────────────────────── */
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

/* ───────────────────────────── une page de jeu ───────────────────────────── */
// o : { w, h, age, avant (script d'initialisation), sansVoix, calme, sansPaquet, garde (état du stockage) }
async function ouvrir(nav, base, o) {
  var ctx = await nav.newContext({ viewport: { width: o.w, height: o.h }, deviceScaleFactor: 1, hasTouch: true, isMobile: false, reducedMotion: o.calme ? 'reduce' : 'no-preference', storageState: o.garde || undefined });
  var page = await ctx.newPage(), j = { ctx: ctx, page: page, erreurs: [], nom: o.nom || (o.w + 'x' + o.h), base: base };
  page.on('pageerror', function (e) { j.erreurs.push('erreur JavaScript : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error' && !(o.sansPaquet && /404/.test(m.text()))) j.erreurs.push('console : ' + m.text()); });
  page.on('requestfailed', function (r) { if (!/fonts\.g/.test(r.url()) && !(o.sansPaquet && /paquet\.js/.test(r.url()))) j.erreurs.push('requête en échec : ' + r.url()); });
  page.on('response', function (r) { if (r.status() >= 400 && !(o.sansPaquet && /paquet\.js/.test(r.url()))) j.erreurs.push('réponse ' + r.status() + ' : ' + r.url()); });
  if (o.sansPaquet) await page.route('**/cartes/paquet.js', function (r) { r.fulfill({ status: 404, body: 'absent' }); });
  await page.addInitScript(function () { window.PLAN_DIRECT = true; });      // le plan des défis a son robot : joueurs/outils/plan.js
  if (!o.sansVoix) await page.addInitScript(function () {     // une fausse voix française : Chromium sans écran n'en a aucune
    window.__dit = [];
    var faux = { getVoices: function () { return [{ lang: 'fr-FR', localService: true, name: 'essai' }, { lang: 'en-GB', localService: true, name: 'essai anglais' }]; }, speak: function (u) { window.__dit.push(u.text); }, cancel: function () {}, addEventListener: function () {}, removeEventListener: function () {} };
    try { Object.defineProperty(window, 'speechSynthesis', { value: faux, configurable: true }); } catch (x) { /* rien */ }
    window.SpeechSynthesisUtterance = function (t) { this.text = t; };
  });
  else if (o.sansVoix === 'absente') await page.addInitScript(function () { try { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); delete window.SpeechSynthesisUtterance; } catch (x) { /* rien */ } });
  if (o.avant) await page.addInitScript(o.avant, o.avantArg);
  j.cdp = await ctx.newCDPSession(page);
  await page.goto(base, { waitUntil: 'load' });
  await page.evaluate(function () { return document.fonts && document.fonts.ready; });
  await page.waitForTimeout(150);
  return j;
}
// va à un défi désigné par sa série et son numéro, comme dans annees.js
async function allerA(j, serie, n) { await j.page.evaluate(function (a) { Defis.ETAPES.forEach(function (e, m) { e.l.forEach(function (x, k) { if (x[0] === a[0] && x[1] === a[1]) Phare.aller(m, k); }); }); }, [serie, n]); await pause(450); }
async function fermer(j, quoi) {
  ok(j.erreurs.length === 0, (quoi || j.nom) + ' : ' + j.erreurs.length + ' erreur(s) : ' + j.erreurs.slice(0, 3).join(' | '));
  await j.ctx.close();
}
var nCapture = 0;
async function capture(j, nom) {
  if (!CAPTURES) return;
  nCapture++; await j.page.waitForTimeout(420);
  await j.page.screenshot({ path: path.join(CAPTURES, j.nom + '-' + nom + '.png') });
}

// tout ce qu'on peut reprocher à un écran : débordement, cible trop petite, élément hors écran, texte coupé, chevauchement
async function controle(j, nom) {
  await j.page.waitForTimeout(420);        // les bandeaux arrivent en glissant : on attend qu'ils soient posés
  var r = await j.page.evaluate(function (MIN) {
    var out = [], W = innerWidth, H = innerHeight, de = document.documentElement;
    function vu(el) { for (var e = el; e && e.nodeType === 1; e = e.parentElement) { var s = getComputedStyle(e); if (s.display === 'none' || s.visibility === 'hidden' || e.hidden) return false; } var r = el.getBoundingClientRect(); return r.width > 0 && r.height > 0; }
    function nomDe(el) { return el.tagName.toLowerCase() + (el.id ? '#' + el.id : '') + (el.className && typeof el.className === 'string' ? '.' + el.className.split(' ').join('.') : '') + ' « ' + (el.getAttribute('aria-label') || el.textContent || '').trim().slice(0, 30) + ' »'; }
    if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) out.push('la page déborde (' + de.scrollWidth + '×' + de.scrollHeight + ' pour ' + W + '×' + H + ')');
    Array.prototype.forEach.call(document.querySelectorAll('button, a[href]'), function (el) {
      if (!vu(el) || getComputedStyle(el).pointerEvents === 'none') return;
      var r = el.getBoundingClientRect();
      if (r.width < MIN - 0.5 || r.height < MIN - 0.5) { var c = 'cible de ' + Math.round(r.width) + '×' + Math.round(r.height) + ' px : ' + (el.classList.contains('pas') ? 'les lanternes du fil (button.pas)' : nomDe(el)); if (out.indexOf(c) < 0) out.push(c); }
    });
    Array.prototype.forEach.call(document.querySelectorAll('#barre > *, main button, main a, main p, main h1, main h2, main b, main span, main canvas, #fiche, #bandeau, .carte, #num'), function (el) {
      if (!vu(el)) return;
      var r = el.getBoundingClientRect();
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) out.push('hors écran (' + Math.round(r.left) + ',' + Math.round(r.top) + ' → ' + Math.round(r.right) + ',' + Math.round(r.bottom) + ') : ' + nomDe(el));
    });
    // texte coupé : une boîte qui rogne son contenu, ou un texte qui sort de sa carte ou de son bouton
    Array.prototype.forEach.call(document.querySelectorAll('main *, #barre *'), function (el) {
      if (!vu(el) || el.tagName === 'CANVAS' || el.closest('svg')) return;
      var s = getComputedStyle(el), rogne = s.overflowX !== 'visible' || s.overflowY !== 'visible';
      if (rogne && el.id !== 'accueil' && !el.classList.contains('voile') && el.id !== 'scene' && (el.scrollWidth > el.clientWidth + 1 || el.scrollHeight > el.clientHeight + 1)) out.push('contenu rogné (' + el.scrollWidth + '×' + el.scrollHeight + ' dans ' + el.clientWidth + '×' + el.clientHeight + ') : ' + nomDe(el));
      if (el.scrollWidth > el.clientWidth + 1 && s.display !== 'inline') out.push('texte plus large que sa boîte (' + el.scrollWidth + ' dans ' + el.clientWidth + ') : ' + nomDe(el));
    });
    Array.prototype.forEach.call(document.querySelectorAll('#fiche *, #bandeau *, .carte *, .age *, .rep *, .gros *, #choix > *'), function (el) {
      if (!vu(el) || el.closest('svg')) return;
      var boite = el.parentElement.closest('#fiche, #bandeau, .carte, .age, .rep, .gros, #bas'); if (!boite || el.closest('.outils') && getComputedStyle(el.closest('.outils')).position === 'fixed') return;   // téléphone couché : les outils sont dans la barre du haut
      var r = el.getBoundingClientRect(), b = boite.getBoundingClientRect();
      if (r.left < b.left - 1 || r.right > b.right + 1 || r.top < b.top - 1 || r.bottom > b.bottom + 1) out.push('sort de sa boîte ' + nomDe(boite).slice(0, 16) + ' : ' + nomDe(el));
    });
    Array.prototype.forEach.call(document.querySelectorAll('#accueil, .voile'), function (el) { if (vu(el) && el.scrollHeight > el.clientHeight + 1) out.push('il faut faire défiler ' + nomDe(el).slice(0, 20) + ' (' + el.scrollHeight + ' px pour ' + el.clientHeight + ')'); });
    // la barre (retour, maison, son) ne doit rien recouvrir, et les réponses ne doivent pas se chevaucher
    function croise(a, b) { var x = a.getBoundingClientRect(), y = b.getBoundingClientRect(); return x.left < y.right - 1 && y.left < x.right - 1 && x.top < y.bottom - 1 && y.top < x.bottom - 1; }
    var barre = Array.prototype.filter.call(document.querySelectorAll('#barre > *'), vu);
    Array.prototype.forEach.call(document.querySelectorAll('.pas, #fiche, .enseigne > *, .age, .carte'), function (el) { if (vu(el)) barre.forEach(function (b) { if (croise(b, el)) out.push('la barre recouvre ' + nomDe(el)); }); });
    var reps = Array.prototype.filter.call(document.querySelectorAll('#choix > *'), vu);
    reps.forEach(function (a, i) { reps.forEach(function (b, k) { if (k > i && croise(a, b)) out.push('réponses qui se chevauchent : ' + nomDe(a)); }); });
    // le canvas du laboratoire doit garder une taille jouable
    var t = document.querySelector('#toile');
    if (vu(t)) { var rt = t.getBoundingClientRect(); if (rt.height < 150 || rt.width < 250) out.push('scène trop petite : ' + Math.round(rt.width) + '×' + Math.round(rt.height)); }
    return out;
  }, MIN);
  r.forEach(function (d) { ok(false, j.nom + ' ' + nom + ' : ' + d); });
  if (!r.length) controles++;
  return r.length === 0;
}

/* ───────────────────────────── gestes ───────────────────────────── */
async function touche(j, type, pts) {
  await j.cdp.send('Input.dispatchTouchEvent', { type: type, touchPoints: pts.map(function (p, i) { return { x: Math.round(p.x * 10) / 10, y: Math.round(p.y * 10) / 10, id: p.id === undefined ? i : p.id, radiusX: 9, radiusY: 9, force: 1 }; }) });
}
async function taper(j, x, y) { await j.page.touchscreen.tap(x, y); }
async function centre(j, sel) {
  var b = await j.page.evaluate(function (s) { var e = document.querySelector(s); if (!e) return null; var r = e.getBoundingClientRect(); return r.width ? { x: r.left + r.width / 2, y: r.top + r.height / 2 } : null; }, sel);
  return b;
}
async function taperSur(j, sel) { var c = await centre(j, sel); if (!c) { ok(false, j.nom + ' : rien à toucher pour ' + sel); return false; } await taper(j, c.x, c.y); return true; }
// glisse un doigt le long d'un chemin [{x, y}…] ; rend false si un point sort de l'écran
async function glisser(j, pts, o) {
  o = o || {};
  var vp = j.page.viewportSize();
  pts = pts.map(function (p) { return { x: Math.max(2, Math.min(vp.width - 2, p.x)), y: Math.max(2, Math.min(vp.height - 2, p.y)) }; });
  await touche(j, 'touchStart', [pts[0]]);
  for (var k = 1; k < pts.length; k++) { await touche(j, 'touchMove', [pts[k]]); await pause(o.pas || 14); }
  await pause(o.tenir || 90);            // un doigt ralentit avant de se lever ; sans cela, Chromium croit à un lancer et avale le toucher suivant
  if (!o.garder) await touche(j, 'touchEnd', []);
}
function droite(a, b, n) { var out = []; n = n || 12; for (var k = 0; k <= n; k++) out.push({ x: a.x + (b.x - a.x) * k / n, y: a.y + (b.y - a.y) * k / n }); return out; }
function arc(c, R, a0, a1, n) { var out = []; n = n || Math.max(8, Math.ceil(Math.abs(a1 - a0) / 4)); for (var k = 0; k <= n; k++) { var a = (a0 + (a1 - a0) * k / n) * Math.PI / 180; out.push({ x: c.x + Math.cos(a) * R, y: c.y + Math.sin(a) * R }); } return out; }

/* ───────────────────────────── lire le jeu ───────────────────────────── */
function lire(j) {
  return j.page.evaluate(function () {
    var e = window.Phare.etat(), s = window.Phare.scene(), b = document.querySelector('#bandeau'), t = document.querySelector('#toile').getBoundingClientRect();
    var o0 = window.Phare.ecran(0, 0), o1 = window.Phare.ecran(1, 0);
    e.defi = window.Phare.defi ? window.Phare.defi() : window.Defis[e.age][e.num];
    e.lire = s && s.lire ? JSON.parse(JSON.stringify(s.lire())) : null;
    e.bandeau = b.hidden ? '' : b.className; e.texte = b.hidden ? '' : b.querySelector('p').textContent;
    e.consigne = document.querySelector('#consigne').textContent; e.titre = document.querySelector('#titre').textContent;
    e.poignees = window.Phare.poignees(); e.ech = o1.x - o0.x; e.o = o0; e.toile = { x: t.left, y: t.top, w: t.width, h: t.height };
    e.choix = Array.prototype.map.call(document.querySelectorAll('#choix [data-v]'), function (x) { return x.getAttribute('data-v'); });
    e.ecran = document.body.getAttribute('data-ecran'); e.dit = (window.__dit || []).length;
    return e;
  });
}
function versEcran(e, x, y) { return { x: e.o.x + x * e.ech, y: e.o.y + y * e.ech }; }
async function attendre(j, f, ms, quoi) {
  var fin = Date.now() + (ms || 2500), e;
  do { e = await lire(j); if (f(e)) return e; await pause(60); } while (Date.now() < fin);
  ok(false, j.nom + ' : ' + quoi + ' (état : défi ' + (e.num + 1) + ' étape ' + e.etape + ', fini ' + e.fini + ', attente ' + e.attente + ', bandeau « ' + e.bandeau + ' »)');
  return e;
}
async function fermerAide(j) { var e = await lire(j); if (e.bandeau === 'aide') { await pause(340); await taperSur(j, '#compris'); await pause(80); } }

/* ───────────────────────────── un joueur par sorte de défi ───────────────────────────── */
// Chaque joueur fait d'abord une erreur (pour voir l'aide), puis réussit par le vrai geste. o.capt : prendre les images.
async function mauvaisPuisBon(j, e, juste, o, nomEtape) {
  var faux = e.choix.filter(function (v) { return String(v) !== String(juste); })[0];
  if (faux !== undefined && !o.sansErreur) {
    await taperSur(j, '#choix [data-v="' + faux + '"]');
    var a = await attendre(j, function (x) { return x.bandeau === 'aide'; }, 1500, 'pas d’aide après une mauvaise réponse au défi ' + (e.num + 1));
    ok(!a.fini && !a.attente, j.nom + ' : une mauvaise réponse fait gagner le défi ' + (e.num + 1));
    ok(a.texte.length > 40 && !/essaie encore\s*[.!]?$/i.test(a.texte), j.nom + ' : aide trop courte au défi ' + (e.num + 1) + ' : « ' + a.texte + ' »');
    if (o.aides) o.aides.push({ age: e.age, defi: e.num + 1, texte: a.texte });
    if (o.capt) { await capture(j, o.capt + '-' + nomEtape + '-aide'); await controle(j, o.capt + ' aide'); }
    await pause(340); await taperSur(j, '#compris'); await pause(80);
  }
  await taperSur(j, '#choix [data-v="' + juste + '"]');
}
// deux touchers sur la poignée sans rien régler : la deuxième fois, une aide doit expliquer
async function deuxRates(j, e, o, nomEtape) {
  if (o.sansErreur || !e.poignees.length) return;
  var p = e.poignees[0];
  // (l'aide vient au 2e essai raté, puis tous les 4 : les touchers au hasard ont pu en compter quelques-uns)
  var a = null, k;
  for (k = 0; k < 5; k++) { await taper(j, p.x, p.y); await pause(140); a = await lire(j); if (a.bandeau === 'aide') break; }
  ok(a.bandeau === 'aide', j.nom + ' : pas d’aide après des essais ratés au défi ' + (e.num + 1));
  ok(!a.fini && !a.attente, j.nom + ' : toucher la poignée fait gagner le défi ' + (e.num + 1));
  ok(a.texte.length > 40, j.nom + ' : aide trop courte au défi ' + (e.num + 1) + ' : « ' + a.texte + ' »');
  if (o.aides) o.aides.push({ age: e.age, defi: e.num + 1, texte: a.texte });
  if (o.capt) { await capture(j, o.capt + '-' + nomEtape + '-aide'); await controle(j, o.capt + ' aide'); }
  await pause(340); await taperSur(j, '#compris'); await pause(80);
}

// une question posée par le jeu (troisième série) : une erreur, puis la bonne réponse
async function repondre(j, e, o) { await mauvaisPuisBon(j, e, e.defi.etapes[e.etape].quiz, o, 'q' + (e.etape + 1)); }
var JOUEURS = {
  couleurs: async function (j, e, o) { await mauvaisPuisBon(j, e, e.lire.juste, o, 'e' + (e.etape + 1)); },
  theatre: async function (j, e, o) {
    var juste = (e.lire && e.lire.juste) || e.defi.objet;
    await mauvaisPuisBon(j, e, juste, o, 'e1');
  },
  matiere: async function (j, e, o) {
    if (e.defi.mode === 'choisir') {
      var juste = await j.page.evaluate(function (a) { return a.choix.filter(function (v) { return window.Defis.regles.matiere(v) === a.but; })[0]; }, { choix: e.choix, but: e.defi.but });
      await mauvaisPuisBon(j, e, juste, o, 'e1'); return;
    }
    for (var k = 0; k < 8; k++) {
      var x = await lire(j); if (x.fini) return;
      await mauvaisPuisBon(j, x, x.lire.juste, { sansErreur: k !== 1 || o.sansErreur, capt: o.capt, aides: o.aides }, 'm' + (k + 1));
      await pause(120);
    }
  },
  piece: async function (j, e, o) {
    await deuxRates(j, e, o, 'e' + (e.etape + 1));
    var cible = await j.page.evaluate(function (a) {
      var s = window.Phare.scene(), l = s.lire(), d = a.defi, bons = [], p, q, pos;
      for (p = l.plage[0]; p <= l.plage[1]; p += 0.25) {
        q = d.mesure ? l.pos.lampe - Math.round((l.pos.lampe - p) / d.cm) * d.cm : p;
        pos = { lampe: d.bouge === 'lampe' ? q : l.pos.lampe, pose: d.bouge === 'lampe' ? l.pos.pose : q };
        if (window.Defis.regles.piece(d, a.etape, pos).gagne && (q >= l.plage[0] && q <= l.plage[1])) bons.push(q);
      }
      if (!bons.length) return null;
      var but = bons[Math.floor(bons.length / 2)], ici = d.bouge === 'lampe' ? l.pos.lampe : l.pos.pose, v0 = l.vers(ici), v1 = l.vers(but);
      return { dx: v1[0] - v0[0], dy: v1[1] - v0[1], n: bons.length };
    }, { defi: e.defi, etape: e.etape });
    if (!ok(cible, j.nom + ' : aucune position gagnante au défi ' + (e.num + 1))) return;
    var p = e.poignees[0], fin = { x: p.x + cible.dx * e.ech, y: p.y + cible.dy * e.ech };
    // d'abord trop loin, puis retour au bon endroit : le passage sur la bonne place ne doit pas suffire
    var trop = { x: p.x + cible.dx * e.ech * 1.5, y: p.y + cible.dy * e.ech * 1.5 };
    await glisser(j, droite(p, trop, 10).concat(droite(trop, fin, 6)), { pas: 16 });
  },
  banc: async function (j, e, o) {
    await deuxRates(j, e, o, 'e1');
    var vp = j.page.viewportSize();
    for (var k = 0; k < e.lire.miroirs.length; k++) {
      var x = await lire(j); if (x.fini) return;
      var m = x.lire.miroirs[k], sol = x.lire.solution[k], c = versEcran(x, m.x, m.y), d = ((sol - m.a + 90) % 180 + 180) % 180 - 90, R, a0, pts, dedans, essai;
      // on prend le miroir par un bout (du côté qui laisse la place de tourner), puis on tourne
      for (essai = 0; essai < 8; essai++) {
        R = [70, 55, 40, 28][essai >> 1] * x.ech; a0 = m.a + (essai % 2 ? 180 : 0);
        pts = arc(c, R, a0, a0 + d);
        dedans = pts.every(function (q) { return q.x > 4 && q.y > x.toile.y + 2 && q.x < vp.width - 4 && q.y < vp.height - 4; });
        if (dedans) break;
      }
      await glisser(j, pts, { pas: 14 });
      await pause(80);
      x = await lire(j); if (x.fini) return;
      if (x.age !== '4') {                 // le réglage fin, demi-degré par demi-degré
        var reste = ((sol - x.lire.miroirs[k].a + 90) % 180 + 180) % 180 - 90, n = Math.round(reste / 0.5), i;
        for (i = 0; i < Math.min(40, Math.abs(n)); i++) { await taperSur(j, '.fin[data-pousse="' + (n > 0 ? 1 : -1) + '"]'); await pause(25); }
      }
    }
  },
  terre: async function (j, e, o) {
    await deuxRates(j, e, o, 'e' + (e.etape + 1));
    var but = e.defi.etapes[e.etape].but === 'nuit' ? 0 : 180, l = e.lire, c = versEcran(e, l.cx, l.cy), d = ((but - l.a + 180) % 360 + 360) % 360 - 180;
    if (Math.abs(d) < 1) d = 180;
    var R = Math.min(l.r * 0.8 * e.ech, c.y - e.toile.y - 6, e.toile.y + e.toile.h - c.y - 6);
    await glisser(j, arc(c, R, -70, -70 + d, 24), { pas: 14 });
  },
  soleil: async function (j, e, o) {
    var et = e.defi.etapes[e.etape];
    if (et.question !== undefined) { await mauvaisPuisBon(j, e, et.question, o, 'e' + (e.etape + 1)); return; }
    await deuxRates(j, e, o, 'e' + (e.etape + 1));
    var pts = await j.page.evaluate(function (a) {
      var s = window.Phare.scene(), l = s.lire(), D = window.Defis, bons = [], h, k, out = [];
      for (h = D.heures(a.defi, a.etape)[0]; h <= D.heures(a.defi, a.etape)[1]; h += 0.02) if (D.regles.soleil(a.defi, a.etape, h).gagne) bons.push(h);
      if (!bons.length) return null;
      // la plage gagnante la plus proche de l'heure actuelle
      var plages = [[bons[0]]]; for (k = 1; k < bons.length; k++) { if (bons[k] - bons[k - 1] > 0.05) plages.push([]); plages[plages.length - 1].push(bons[k]); }
      var buts = plages.map(function (p) { return p[Math.floor(p.length / 2)]; }).sort(function (x, y) { return Math.abs(x - l.h) - Math.abs(y - l.h); }), but = buts[0];
      for (k = 0; k <= 24; k++) { var q = l.vers(l.h + (but - l.h) * k / 24), p = window.Phare.ecran(q[0], q[1]); out.push({ x: p.x, y: p.y }); }
      return out;
    }, { defi: e.defi, etape: e.etape });
    if (!ok(pts, j.nom + ' : aucune heure gagnante au défi ' + (e.num + 1))) return;
    await glisser(j, pts, { pas: 16 });
  },
  prisme: async function (j, e, o) {
    if (e.etape > 0) { await mauvaisPuisBon(j, e, e.defi.etapes[e.etape].question, o, 'e' + (e.etape + 1)); return; }
    await deuxRates(j, e, o, 'e1');
    var d = await j.page.evaluate(function (a) {
      var l = window.Phare.scene().lire(), D = window.Defis, k, x, bons = [], best = null;
      for (k = -240; k <= 240; k++) { x = l.a + k * 0.5; if (D.regles.prisme(a.defi, x).gagne) bons.push(k * 0.5); }
      // le milieu de la plage gagnante la plus proche
      var plages = []; bons.forEach(function (v, i) { if (!i || v - bons[i - 1] > 0.6) plages.push([]); plages[plages.length - 1].push(v); });
      plages.forEach(function (p) { var m = p[Math.floor(p.length / 2)]; if (best === null || Math.abs(m) < Math.abs(best)) best = m; });
      return best;
    }, { defi: e.defi });
    if (!ok(d !== null, j.nom + ' : aucun angle gagnant pour le prisme')) return;
    var c = versEcran(e, e.lire.x, e.lire.y);
    await glisser(j, arc(c, 70 * e.ech, 200, 200 + d), { pas: 14 });
  },
  chercher: async function (j, e, o) {
    await deuxRates(j, e, o, 'e1');
    // un seul long geste : on balaie, on passe sur chaque bête ; puis un deuxième s'il en reste
    for (var k = 0; k < 2; k++) {
      var x = await lire(j); if (x.fini) return; var s = x.lire.suite, ici = versEcran(x, x.lire.ici[0], x.lire.ici[1]), pts = [ici];
      (k ? s : s.slice(0, 2)).forEach(function (p) { var b = versEcran(x, p[0], p[1]); pts = pts.concat(droite(pts[pts.length - 1], b, 8)); });
      await glisser(j, pts, { pas: 12 }); await pause(100);
      if (!k) { var y = await lire(j); ok(!y.fini && y.lire.suite.length <= 2 && y.bandeau !== 'aide', j.nom + ' : deux bêtes trouvées, il en reste ' + y.lire.suite.length); if (o.capt) await capture(j, o.capt + '-deux-trouvees'); }
    }
  },
  caisses: async function (j, e, o) {
    await deuxRates(j, e, o, 'e1');
    for (var k = 0; k < e.lire.lieux.length; k++) {
      var x = await lire(j); if (x.fini) return; var p = x.lire.lieux[k], a = versEcran(x, p[0], p[1]), b = versEcran(x, p[0] + 12, x.lire.y + (k % 2 ? 1 : -1) * (x.lire.h / 2 + 50));
      await glisser(j, droite(a, b, 10)); await pause(80); x = await lire(j); ok(x.bandeau !== 'aide', j.nom + ' : une caisse bien poussée compte comme un essai raté');
      if (!k && o.capt) await capture(j, o.capt + '-une-caisse');
    }
  },
  ranger: async function (j, e, o) {
    await deuxRates(j, e, o, 'e1');
    for (var k = 0; k < e.lire.choses.length; k++) {
      var x = await lire(j); if (x.fini) return; var c = x.lire.choses[k], a = versEcran(x, c.x, c.y);
      if (!o.sansErreur && k < 2) {          // dans la mauvaise place : elle revient, et une aide explique
        await glisser(j, droite(a, versEcran(x, c.faux[0], c.faux[1]), 8)); var f = await attendre(j, function (q) { return q.bandeau === 'aide'; }, 1500, 'pas d’aide après une mauvaise place au défi ' + (e.num + 1));
        ok(!f.lire.choses[k].fait && f.lire.choses[k].x === c.x && f.texte.length > 40, j.nom + ' : une chose mal rangée ne revient pas, ou l’aide est trop courte (« ' + f.texte + ' »)'); if (o.aides) o.aides.push({ age: e.age, defi: e.num + 1, texte: f.texte });
        if (o.capt) { await capture(j, o.capt + '-mal-range-' + k); await controle(j, o.capt + ' mal rangé'); } await pause(340); await taperSur(j, '#compris'); await pause(80);
      }
      await glisser(j, droite(a, versEcran(x, c.va[0], c.va[1]), 8)); await pause(80); x = await lire(j); ok(x.lire.choses[k].fait && x.bandeau !== 'aide', j.nom + ' : la chose ' + (k + 1) + ' n’est pas rangée');
      if (k === 2 && o.capt) await capture(j, o.capt + '-a-moitie');
    }
  },
  trous: async function (j, e, o) {
    await deuxRates(j, e, o, 'e1');
    for (var k = 0; k < 3; k++) {
      var x = await lire(j); if (x.fini) return; var a = versEcran(x, x.lire.x[k], x.lire.prises[k]), d = (x.lire.buts[k] - x.lire.hauts[k]) * x.ech;
      await glisser(j, droite(a, { x: a.x, y: a.y + d }, 12)); await pause(80); x = await lire(j); ok(x.bandeau !== 'aide', j.nom + ' : une plaque bien mise compte comme un essai raté');
      if (!k && o.capt) await capture(j, o.capt + '-une-plaque');
    }
  },
  symetrie: async function (j, e, o) {
    await deuxRates(j, e, o, 'e' + (e.etape + 1)); var x = await lire(j); await glisser(j, droite(versEcran(x, x.lire.ici[0], x.lire.ici[1]), versEcran(x, x.lire.but[0], x.lire.but[1]), 14));
  },
  stenope: async function (j, e, o) {
    await deuxRates(j, e, o, 'e' + (e.etape + 1)); var x = await lire(j), b = versEcran(x, x.lire.but[0], x.lire.but[1]); await glisser(j, droite(versEcran(x, x.lire.ici[0], x.lire.ici[1]), b, 14), { garder: true, tenir: 700 });
    if (e.etape && o.capt) { await capture(j, o.capt + '-e' + (e.etape + 1) + '-cache'); ok(!(await lire(j)).attente, j.nom + ' : l’image cachée est montrée avant que l’on lâche'); } await touche(j, 'touchEnd', []);
    await pause(150); x = await lire(j); for (var k = 0; k < 4 && !x.fini && !x.attente && x.bandeau !== 'aide'; k++) { await taperSur(j, '.fin[data-pousse="' + (x.lire.but[0] > x.lire.ici[0] ? 1 : -1) + '"]'); await pause(120); x = await lire(j); }
  },
  lune: async function (j, e, o) {
    await deuxRates(j, e, o, 'e' + (e.etape + 1));
    var but = e.defi.etapes[e.etape].but, d = ((but - e.lire.e + 180) % 360 + 360) % 360 - 180;
    var pts = await j.page.evaluate(function (a) { var l = window.Phare.scene().lire(), out = [], k; for (k = 0; k <= 30; k++) { var q = l.vers(a.e + a.d * k / 30), p = window.Phare.ecran(q[0], q[1]); out.push({ x: p.x, y: p.y }); } return out; }, { e: e.lire.e, d: d });
    await glisser(j, pts, { pas: 14 });
  }
};

// touchers au hasard sur la scène : rien ne doit être gagné
async function auHasard(j, e, graine) {
  var s = graine * 7919 + 13, k;
  function h() { s = (s * 16807) % 2147483647; return s / 2147483647; }
  for (k = 0; k < 6; k++) { await taper(j, e.toile.x + 8 + h() * (e.toile.w - 16), e.toile.y + 8 + h() * (e.toile.h - 16)); await pause(25); }
  await pause(500);
  var a = await lire(j);
  ok(!a.fini && !a.attente && a.num === e.num && a.etape === e.etape, j.nom + ' : des touchers au hasard font avancer le défi ' + (e.num + 1) + ' (' + e.age + ' ans)');
  await fermerAide(j);
}

// joue le défi affiché jusqu'au bandeau « bravo » ; rend l'état final
async function jouerDefi(j, o) {
  o = o || {};
  await pause(420);                        // le jeu ignore les touchers juste après un changement d'écran
  var e = await lire(j), type = e.type, n = e.num, garde = 0, nom = o.capt;
  if (o.capt) { await capture(j, nom + '-debut'); await controle(j, nom + ' début'); }
  ok(!e.gagne && !e.fini, j.nom + ' : le défi ' + (n + 1) + ' (' + e.age + ' ans) est gagné d’avance');
  if (o.textes) o.textes.push({ age: e.age, defi: n + 1, titre: e.titre, consigne: e.consigne });
  if (!o.sansHasard) await auHasard(j, e, n + 1);
  while (garde++ < 12) {
    e = await lire(j);
    if (e.fini) break;
    if (e.attente) {                       // une étape est réussie : lire, puis continuer
      if (o.capt) { await capture(j, nom + '-e' + (e.etape + 1) + '-reussie'); await controle(j, nom + ' étape ' + (e.etape + 1) + ' réussie'); }
      if (o.textes) o.textes.push({ age: e.age, defi: n + 1, etape: e.etape + 1, bravo: e.texte });
      await taperSur(j, '#suite'); await pause(420);
      var e2 = await lire(j);
      if (o.textes) o.textes.push({ age: e.age, defi: n + 1, etape: e2.etape + 1, consigne: e2.consigne });
      if (o.capt) { await capture(j, nom + '-e' + (e2.etape + 1) + '-debut'); await controle(j, nom + ' étape ' + (e2.etape + 1)); }
      continue;
    }
    await fermerAide(j);
    e = await lire(j);
    var avant = e.etape;
    await (e.defi.etapes && e.defi.etapes[e.etape].quiz ? repondre : JOUEURS[type])(j, e, o);
    e = await attendre(j, function (x) { return x.fini || x.attente || (type === 'matiere' && x.num === n); }, 2500, 'le défi ' + (n + 1) + ' (' + type + ', ' + e.age + ' ans) étape ' + (avant + 1) + ' n’est pas réussi par le bon geste');
    if (!e.fini && !e.attente && type !== 'matiere') break;
  }
  e = await attendre(j, function (x) { return x.fini && x.bandeau === 'bravo'; }, 2500, 'pas de bravo à la fin du défi ' + (n + 1));
  if (o.textes) o.textes.push({ age: e.age, defi: n + 1, bravo: e.texte });
  await pause(o.capt ? 700 : 520);
  if (o.capt) { await capture(j, nom + '-bravo'); await controle(j, nom + ' bravo'); }
  return e;
}

/* ───────────────────────────── le parcours complet d'une étape ───────────────────────────── */
async function parcours(nav, base, w, h, m, extra) {
  extra = extra || {}; var petits = m < 2;
  var j = await ouvrir(nav, base, Object.assign({ w: w, h: h }, extra)), o = { textes: extra.textes, aides: extra.aides }, n, e;
  j.nom = (extra.nom ? extra.nom + '-' : '') + w + 'x' + h + '-etape' + m;
  await capture(j, 'accueil'); await controle(j, 'accueil');
  await taperSur(j, '.age[data-age="' + (petits ? '4' : '7') + '"]'); await pause(250);
  ok((await lire(j)).marche === (petits ? 0 : 2), j.nom + ' : la porte n’ouvre pas la bonne étape');
  if (m !== 0 && m !== 2) { await j.page.evaluate(function (m) { Phare.aller(m, 0); }, m); await pause(450); }
  var nb = await j.page.evaluate(function (m) { return Defis.ETAPES[m].l.length; }, m);
  e = await lire(j);
  ok(e.ecran === 'jeu' && e.marche === m && e.num === 0, j.nom + ' : le jeu ne commence pas au premier défi');
  if (petits && !extra.sansVoix && !extra.muet) ok(e.dit > 0, j.nom + ' : la consigne n’est pas dite à voix haute à 4 ans');
  for (n = 0; n < nb; n++) {
    e = await lire(j);
    if (!ok(e.num === n && !e.fini, j.nom + ' : on attendait le défi ' + (n + 1) + ', on est au ' + (e.num + 1))) break;
    o.capt = 'd' + (n < 9 ? '0' : '') + (n + 1) + '-' + e.type;
    e = await jouerDefi(j, o);
    if (!e.fini) break;
    await taperSur(j, '#suite'); await pause(200);
  }
  e = await lire(j);
  var fin = ok(e.ecran === 'final', j.nom + ' : l’écran de fin n’arrive pas après le dernier défi');
  if (fin) {
    await pause(900); await capture(j, 'final'); await controle(j, 'final');
    var f = await j.page.evaluate(function () { var p = document.querySelector('#paquet'); return { paquet: !p.hidden, adresse: p.getAttribute('href') || '', mot: document.querySelector('#mot-fin').textContent, garde: (function () { try { return localStorage.getItem('phare-lumiere'); } catch (x) { return 'interdit'; } })(), tous: Defis.ETAPES[Phare.etat().marche].l.every(function (x) { return PlanDuJeu.faits('jeu-lumiere', x[0], 0).indexOf(x[1]) >= 0; }) }; });
    if (extra.sansPaquet || extra.interdit) ok(!f.paquet, j.nom + ' : un paquet est annoncé alors qu’il ne peut pas être donné');
    else ok(f.paquet && /cartes\/index\.html\?age=/.test(f.adresse), j.nom + ' : pas de paquet de cartes à la fin (' + f.adresse + ')');
    if (!extra.interdit) ok(f.tous, j.nom + ' : la progression n’est pas gardée (' + f.garde + ')');
    if (extra.muet && !extra.sansVoix) ok((await lire(j)).dit === 0, j.nom + ' : le jeu parle alors que le son est coupé');
    // rejouer, puis revenir à l'accueil : la progression est affichée
    await pause(450);
    await taperSur(j, '#rejouer'); await pause(250);
    e = await lire(j); ok(e.ecran === 'jeu' && e.num === 0 && !e.fini, j.nom + ' : « Rejouer » ne relance pas le premier défi');
    await taperSur(j, '#maison'); await pause(200);
    var acc = await j.page.evaluate(function (a) { return { ecran: document.body.getAttribute('data-ecran'), fait: document.querySelector('[data-fait="' + a + '"]').textContent }; }, petits ? '4' : '7');
    ok(acc.ecran === 'accueil' && (m !== 0 && m !== 2 || /réussis/.test(acc.fait)), j.nom + ' : l’accueil n’affiche pas la réussite (« ' + acc.fait + ' »)');
    await capture(j, 'accueil-apres'); await controle(j, 'accueil après la fin');
  }
  await fermer(j, j.nom);
}

/* ───────────────────────────── bêtises et pannes ───────────────────────────── */
function avecMemo(v) { return function (val) { try { localStorage.setItem('phare-lumiere', val); } catch (x) { /* rien */ } }; }
async function betises(nav, base) {
  var j, e, k;
  dit('\n— sauvegarde abîmée —');
  var ABIMEES = ['{', 'null', '5', '"x"', '[]', '{"fait":{"4":-3,"7":99}}', '{"fait":{"4":2.5,"7":"abc"}}', '{"fait":{"4":1e999,"7":-1e999}}', '{"muet":"non","fait":null}', '{"fait":[7,7,7,7,7,7,7,7]}', '{"fait":{"4":"3","7":null}}'];
  for (k = 0; k < ABIMEES.length; k++) {
    for (var a = 0; a < 2; a++) {
      var age = a ? '7' : '4';
      j = await ouvrir(nav, base, { w: 1024, h: 768, avant: avecMemo(), avantArg: ABIMEES[k], nom: 'abimee' + k });
      var txt = await j.page.evaluate(function () { return Array.prototype.map.call(document.querySelectorAll('.ou'), function (x) { return x.textContent; }).join(' | '); });
      ok(!/NaN|Infinity|undefined|-\d|\d{2,} défis? sur|\d\.\d/.test(txt), 'sauvegarde ' + ABIMEES[k] + ' : l’accueil affiche « ' + txt + ' »');
      await taperSur(j, '.age[data-age="' + age + '"]'); await pause(200);
      e = await lire(j).catch(function (x) { return { ecran: 'erreur ' + x.message.split('\n')[0] }; });
      ok(e.ecran === 'jeu' && e.type && e.num >= 0 && e.num < 10 && e.titre.length > 3, 'sauvegarde ' + ABIMEES[k] + ' (' + age + ' ans) : le jeu ne démarre pas (' + e.ecran + ', défi ' + e.num + ')');
      if (e.ecran === 'jeu' && k === 5 && a === 0) { e = await jouerDefi(j, { sansHasard: true, sansErreur: true }); ok(e.fini, 'sauvegarde abîmée : le défi ne se joue pas'); }
      await fermer(j, 'sauvegarde ' + ABIMEES[k] + ' (' + age + ' ans)');
    }
  }

  dit('— localStorage interdit, pas de voix, paquet.js absent : parcours complet à 4 ans —');
  await parcours(nav, base, 1024, 768, 0, { nom: 'pannes', interdit: true, sansVoix: 'absente', sansPaquet: true, avant: function () {
    Object.defineProperty(window, 'localStorage', { configurable: true, get: function () { throw new DOMException('refusé', 'SecurityError'); } });
  } });
  dit('— animations réduites, son coupé, voix présente : parcours complet à 7 ans —');
  await parcours(nav, base, 1024, 768, 3, { nom: 'calme-muet', calme: true, muet: true, avant: avecMemo(), avantArg: '{"muet":true,"fait":{"4":0,"7":0}}' });
  dit('— aucune voix française (liste vide) : début à 4 ans —');
  j = await ouvrir(nav, base, { w: 820, h: 1180, sansVoix: true, nom: 'sans-voix' });
  await taperSur(j, '.age[data-age="4"]'); await pause(200);
  e = await jouerDefi(j, { sansHasard: true }); ok(e.fini, 'sans voix : le premier défi ne se joue pas');
  ok(await j.page.evaluate(function () { return document.querySelector('#redire').hidden; }), 'sans voix : le bouton « écouter » reste affiché alors qu’il ne peut rien dire');
  await capture(j, 'defi1-bravo'); await controle(j, 'défi 1 sans voix'); await fermer(j, 'sans voix');

  dit('— double toucher —');
  var double;
  for (var taille = 0; taille < 2; taille++) {
  j = await ouvrir(nav, base, { w: taille ? 390 : 1024, h: taille ? 844 : 768, avant: avecMemo(), avantArg: '{"fait":{"4":13,"7":12}}', nom: 'double' });
  double = async function (sel) { var c = await centre(j, sel); if (!c) { ok(false, 'double toucher : pas de ' + sel); return; } await taper(j, c.x, c.y); await pause(45); await taper(j, c.x, c.y); await pause(40); await taper(j, c.x, c.y); await pause(250); };
  await double('.age[data-age="4"]');
  e = await lire(j); ok(e.ecran === 'jeu' && e.num === 0 && !e.fini && e.bandeau === '', 'double toucher sur « 4 ans » : état inattendu (défi ' + (e.num + 1) + ', bandeau « ' + e.bandeau + ' »)');
  for (k = 0; k < 7; k++) {               // à chaque « Défi suivant » : trois touchers très rapides au même endroit
    e = await jouerDefi(j, { sansHasard: true, sansErreur: true, doubleSuite: true });
    var avantNum = e.num;
    await double('#suite');
    e = await lire(j);
    if (k < 6) ok(e.ecran === 'jeu' && e.num === avantNum + 1 && e.etape === 0 && !e.fini && !e.attente && e.bandeau === '', 'triple toucher sur « Défi suivant » après le défi ' + (avantNum + 1) + ' : défi ' + (e.num + 1) + ', étape ' + e.etape + ', bandeau « ' + e.bandeau + ' »');
    else ok(e.ecran === 'final' && /jeu-lumiere/.test(j.page.url()), 'triple toucher sur « Voir le phare » : on n’est plus sur l’écran de fin (' + e.ecran + ', ' + j.page.url() + ')');
  }
  await fermer(j, 'double toucher (4 ans)');
  }
  // à 7 ans : le triple toucher sur « Continuer » ne doit pas répondre à la question suivante
  j = await ouvrir(nav, base, { w: 1024, h: 768, avant: avecMemo(), avantArg: '{"fait":{"4":10,"7":10}}', nom: 'double7' });
  await taperSur(j, '.age[data-age="7"]'); await pause(450);
  for (var cas = 0; cas < 2; cas++) {
    await pause(450); await allerA(j, '7', cas ? 7 : 5);
    await pause(300); e = await lire(j);
    await JOUEURS[e.type](j, e, { sansErreur: true });
    e = await attendre(j, function (x) { return x.attente; }, 2500, 'étape 1 du défi ' + (e.num + 1) + ' non réussie');
    await pause(520); await double('#suite');
    e = await lire(j);
    ok(e.etape === 1 && !e.fini && !e.attente && e.bandeau === '', 'triple toucher sur « Continuer » (défi ' + (e.num + 1) + ') : la question suivante a reçu une réponse (bandeau « ' + e.bandeau + ' », fini ' + e.fini + ')');
  }
  await fermer(j, 'double toucher (7 ans)');

  dit('— deux doigts, toucher annulé —');
  j = await ouvrir(nav, base, { w: 1180, h: 820, avant: avecMemo(), avantArg: '{"fait":{"4":10,"7":10}}', nom: 'doigts' });
  await taperSur(j, '.age[data-age="7"]'); await pause(450);
  await allerA(j, '7', 2);   // deux miroirs
  e = await lire(j);
  var m0 = versEcran(e, e.lire.miroirs[0].x + 40, e.lire.miroirs[0].y), m1 = versEcran(e, e.lire.miroirs[1].x + 40, e.lire.miroirs[1].y);
  await touche(j, 'touchStart', [{ x: m0.x, y: m0.y, id: 1 }]);
  await touche(j, 'touchStart', [{ x: m0.x, y: m0.y, id: 1 }, { x: m1.x, y: m1.y, id: 2 }]);
  for (k = 1; k <= 8; k++) { await touche(j, 'touchMove', [{ x: m0.x, y: m0.y + k * 5, id: 1 }, { x: m1.x, y: m1.y + k * 6, id: 2 }]); await pause(16); }
  var x1 = await lire(j);
  ok(Math.abs(x1.lire.miroirs[0].a - e.lire.miroirs[0].a) > 3 && Math.abs(x1.lire.miroirs[1].a - e.lire.miroirs[1].a) < 0.01, 'deux doigts : le second doigt déplace un autre miroir ou bloque le premier');
  await touche(j, 'touchEnd', [{ x: m1.x, y: m1.y + 48, id: 2 }]); await pause(30);
  await touche(j, 'touchEnd', []); await pause(60);
  await touche(j, 'touchStart', [{ x: m1.x, y: m1.y, id: 3 }]); await touche(j, 'touchMove', [{ x: m1.x, y: m1.y + 30, id: 3 }]); await pause(30);
  await touche(j, 'touchCancel', []); await pause(60);
  await fermerAide(j);
  e = await jouerDefi(j, { sansHasard: true, sansErreur: true });
  ok(e.fini, 'après deux doigts et un toucher annulé, le défi ne se joue plus');
  // un doigt sur la poignée, un autre sur les boutons
  await pause(450); await allerA(j, '7', 9);
  e = await lire(j);
  var pl = e.poignees[0], br = await centre(j, '#refaire');
  await touche(j, 'touchStart', [{ x: pl.x, y: pl.y, id: 1 }]);
  await touche(j, 'touchMove', [{ x: pl.x + 20, y: pl.y + 20, id: 1 }]);
  await touche(j, 'touchStart', [{ x: pl.x + 20, y: pl.y + 20, id: 1 }, { x: br.x, y: br.y, id: 2 }]);
  await touche(j, 'touchEnd', [{ x: pl.x + 20, y: pl.y + 20, id: 1 }]); await pause(60);
  await touche(j, 'touchMove', [{ x: pl.x + 60, y: pl.y + 60, id: 1 }]); await pause(30);
  await touche(j, 'touchEnd', []); await pause(120);
  await fermerAide(j);
  e = await jouerDefi(j, { sansHasard: true, sansErreur: true });
  ok(e.fini, 'après « recommencer » pendant un glisser, le défi ne se joue plus');
  await fermer(j, 'deux doigts');

  dit('— une partie d’avant les étapes —');
  j = await ouvrir(nav, base, { w: 1024, h: 768, avant: function (v) { try { if (!localStorage.getItem('phare-lumiere')) localStorage.setItem('phare-lumiere', v); } catch (x) { /* rien */ } }, avantArg: '{"muet":false,"fait":{"4":10,"7":4,"9":1}}', nom: 'ancienne' });
  var compte = function () { return j.page.evaluate(function () { return Defis.ETAPES.map(function (e) { return e.l.filter(function (x) { return PlanDuJeu.faits('jeu-lumiere', x[0], JSON.parse(localStorage.getItem('phare-lumiere')).fait[x[0]]).indexOf(x[1]) >= 0; }).length; }).join(); }); };
  ok(await compte() === '5,5,4,0,1,0', 'une ancienne partie garde ses défis réussis : ' + await compte());
  await taperSur(j, '.age[data-age="4"]'); await pause(450); e = await lire(j); ok(e.type === 'chercher', 'ancienne partie : on propose le premier défi qui manque, pas ' + e.type);
  e = await jouerDefi(j, { sansHasard: true, sansErreur: true }); ok(await compte() === '6,5,4,0,1,0', 'un nouveau défi s’ajoute sans rien effacer : ' + await compte());
  await j.page.reload({ waitUntil: 'load' }); await pause(300); ok(/^6 défis sur 7$/.test(await j.page.evaluate(function () { return document.querySelector('[data-fait="4"]').textContent; })), 'ancienne partie rechargée : 6 défis sur 7');
  await fermer(j, 'ancienne partie');

  dit('— rechargement, retour, tablette qu’on tourne —');
  j = await ouvrir(nav, base, { w: 1180, h: 820, nom: 'retour' });
  await taperSur(j, '.age[data-age="4"]'); await pause(200);
  for (k = 0; k < 2; k++) { e = await jouerDefi(j, { sansHasard: true, sansErreur: true }); await taperSur(j, '#suite'); await pause(200); }
  e = await lire(j);
  var p3 = e.poignees[0];
  await touche(j, 'touchStart', [{ x: p3.x, y: p3.y }]); await touche(j, 'touchMove', [{ x: p3.x - 20, y: p3.y + 12 }]);   // on recharge en plein glisser
  await j.page.reload({ waitUntil: 'load' }); await pause(300);
  await touche(j, 'touchCancel', []); await pause(50);
  var acc = await j.page.evaluate(function () { return { ecran: document.body.getAttribute('data-ecran'), fait: document.querySelector('[data-fait="4"]').textContent }; });
  ok(acc.ecran === 'accueil' && /^2 défis sur 7$/.test(acc.fait), 'après rechargement : accueil « ' + acc.fait + ' » (attendu : 2 défis sur 7)');
  await capture(j, 'accueil-2-sur-7');
  await taperSur(j, '.age[data-age="4"]'); await pause(200);
  e = await lire(j); ok(e.num === 2 && !e.fini, 'après rechargement, on ne reprend pas au défi 3 (défi ' + (e.num + 1) + ')');
  // on tourne la tablette en cours de défi, puis on le réussit
  await j.page.setViewportSize({ width: 820, height: 1180 }); await pause(350);
  j.nom = 'tourne-820x1180'; await capture(j, 'defi3'); await controle(j, 'défi 3 après rotation');
  e = await jouerDefi(j, { sansHasard: true, sansErreur: true }); ok(e.fini, 'après rotation de la tablette, le défi 3 ne se joue pas');
  await j.page.setViewportSize({ width: 1180, height: 820 }); await pause(350);
  j.nom = 'tourne-1180x820'; await capture(j, 'defi3-bravo'); await controle(j, 'défi 3 bravo après rotation');
  await taperSur(j, '#suite'); await pause(200);
  // la maison en plein défi, puis le lien retour et le bouton « précédent » du navigateur
  await taperSur(j, '#maison'); await pause(200);
  acc = await j.page.evaluate(function () { return document.body.getAttribute('data-ecran') + ' ' + document.querySelector('[data-fait="4"]').textContent; });
  ok(/^accueil 3 défis sur 7$/.test(acc), 'bouton maison : « ' + acc + ' »');
  var lien = await j.page.evaluate(function () { return document.querySelector('#retour').getAttribute('href'); });
  ok(lien === '../jeux/', 'le lien retour a changé : ' + lien);
  await taperSur(j, '#retour'); await j.page.waitForLoadState('load'); await pause(200);
  ok(/\/jeux\/(index\.html)?$/.test(j.page.url()), 'le lien retour ne mène pas à la liste des jeux : ' + j.page.url());
  j.erreurs = j.erreurs.filter(function (x) { return /jeu-lumiere/.test(x); });     // la page des jeux n'est pas la nôtre
  await j.page.goBack({ waitUntil: 'load' }); await pause(300);
  await taperSur(j, '.age[data-age="4"]'); await pause(200);
  e = await lire(j); ok(e.ecran === 'jeu' && e.num === 3, 'après « précédent », le jeu ne reprend pas au défi 4');
  j.erreurs = j.erreurs.filter(function (x) { return /jeu-lumiere/.test(x); });
  await fermer(j, 'rechargement et retour');
}

/* ───────────────────────────── fluidité ───────────────────────────── */
// Processeur ralenti 4 fois. Pour chaque écran : temps de script et temps total du fil principal par image, longues
// tâches (> 50 ms), délai entre un toucher et la fin de l'image qui lui répond.
function sonde() {
  var P = window.__perf = { on: false, n: 0, longs: [], delais: [], att: null };
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (x) { if (P.on) P.longs.push(Math.round(x.duration)); }); }).observe({ entryTypes: ['longtask'] }); } catch (x) { /* rien */ }
  var canal = new MessageChannel(), file = [];
  canal.port1.onmessage = function () { var t = file.shift(); if (P.on && t) P.delais.push(performance.now() - t); };
  function boucle() {
    if (P.on) { P.n++; if (P.att !== null) { file.push(P.att); P.att = null; canal.port2.postMessage(0); } }
    requestAnimationFrame(boucle);
  }
  requestAnimationFrame(boucle);
  ['pointerdown', 'pointermove', 'pointerup'].forEach(function (n) { addEventListener(n, function (ev) { if (P.on && P.att === null) P.att = performance.now(); }, true); });
}
function mediane(t) { if (!t.length) return 0; var s = t.slice().sort(function (a, b) { return a - b; }); return s.length % 2 ? s[(s.length - 1) / 2] : (s[s.length / 2 - 1] + s[s.length / 2]) / 2; }
async function metriques(j) { var m = await j.cdp.send('Performance.getMetrics'), o = {}; m.metrics.forEach(function (x) { o[x.name] = x.value; }); return o; }
async function mesurer(j, ms, action) {
  await j.page.evaluate(function () { var P = window.__perf; P.n = 0; P.longs = []; P.delais = []; P.att = null; P.on = true; });
  var m0 = await metriques(j), t0 = Date.now();
  if (action) await action();
  var reste = ms - (Date.now() - t0); if (reste > 0) await pause(reste);
  var m1 = await metriques(j), p = await j.page.evaluate(function () { var P = window.__perf; P.on = false; return { n: P.n, longs: P.longs, delais: P.delais }; });
  var s = (Date.now() - t0) / 1000;
  return { images: p.n, ips: p.n / s, script: (m1.ScriptDuration - m0.ScriptDuration) * 1000 / Math.max(1, p.n), fil: (m1.TaskDuration - m0.TaskDuration) * 1000 / Math.max(1, p.n),
    longues: p.longs.length, longueMax: p.longs.length ? Math.max.apply(null, p.longs) : 0, delai: mediane(p.delais), delaiMax: p.delais.length ? Math.max.apply(null, p.delais) : 0 };
}
async function unePasse(nav, base) {
  var res = {}, e, k;
  var j = await ouvrir(nav, base, { w: 1180, h: 820, avant: function (v) { try { localStorage.setItem('phare-lumiere', v); } catch (x) { /* rien */ } }, avantArg: '{"muet":true,"fait":{"4":10,"7":10}}', nom: 'perf' });
  await j.page.evaluate('(' + sonde.toString() + ')()');
  await j.cdp.send('Performance.enable');
  await j.cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
  await pause(600);
  res['accueil (au repos, 4 s)'] = await mesurer(j, 4000);
  var c = await centre(j, '.age[data-age="4"]');
  res['accueil → premier défi (toucher)'] = await mesurer(j, 1200, async function () { await taper(j, c.x, c.y); });
  async function aller(age, n) {
    var ec = await j.page.evaluate(function () { return document.body.getAttribute('data-ecran'); });
    if (ec !== 'accueil') { await j.page.evaluate(function () { document.querySelector('#maison').click(); }); await pause(430); }
    await j.page.evaluate(function (a) { document.querySelector('.age[data-age="' + a + '"]').click(); }, age); await pause(430);
    await allerA(j, age, n);
    return lire(j);
  }
  async function vaEtVient(pts, tours) { var tout = []; for (var t = 0; t < tours; t++) tout = tout.concat(pts, pts.slice().reverse()); await glisser(j, tout, { pas: 16 }); }
  // 4 ans, défi 2 : la lampe glisse, l'ombre douce est recalculée (13 ombres additionnées)
  e = await aller('4', 1);
  var p = e.poignees[0];
  res['jeu au repos (ombre, 2 s)'] = await mesurer(j, 2000);
  res['glisser la lampe (ombre douce)'] = await mesurer(j, 3200, async function () { await vaEtVient(droite(p, { x: p.x + 70 * e.ech, y: p.y - 45 * e.ech }, 30), 2); });
  // 7 ans, défi 9 : trois miroirs, on en tourne un
  e = await aller('7', 8);
  var m = e.lire.miroirs[1], cm = versEcran(e, m.x, m.y);
  res['tourner un miroir (3 miroirs)'] = await mesurer(j, 3200, async function () { await vaEtVient(arc(cm, 60 * e.ech, m.a, m.a + 80, 30), 2); });
  // 7 ans, défi 8 : le prisme
  e = await aller('7', 7);
  var cp = versEcran(e, e.lire.x, e.lire.y);
  var mp = await mesurer(j, 3200, async function () { await vaEtVient(arc(cp, 70 * e.ech, 200, 250, 30), 2); });
  if ((await lire(j)).fini) {                // l'angle de départ est tiré au hasard : si ce geste a gagné en route, on mesure dans l'autre sens
    e = await aller('7', 7);
    mp = await mesurer(j, 3200, async function () { await vaEtVient(arc(cp, 70 * e.ech, 250, 200, 30), 2); });
    ok(!(await lire(j)).fini, 'fluidité : le prisme a gagné pendant la mesure, chiffre non valable');
  }
  res['tourner le prisme'] = mp;
  // 7 ans, défi 5 : le Soleil et le bâton
  e = await aller('7', 4);
  var ps = await j.page.evaluate(function () { var l = window.Phare.scene().lire(), out = [], k; for (k = 0; k <= 30; k++) { var q = l.vers(8 + k * 0.25), p = window.Phare.ecran(q[0], q[1]); out.push({ x: p.x, y: p.y }); } return out; });
  res['déplacer le Soleil'] = await mesurer(j, 3200, async function () { await vaEtVient([e.poignees[0]].concat(ps), 2); });
  // 7 ans, défi 10 : la Lune
  e = await aller('7', 9);
  var pl = await j.page.evaluate(function () { var l = window.Phare.scene().lire(), out = [], k; for (k = 0; k <= 30; k++) { var q = l.vers(40 + k * 3), p = window.Phare.ecran(q[0], q[1]); out.push({ x: p.x, y: p.y }); } return out; });
  res['déplacer la Lune'] = await mesurer(j, 3200, async function () { await vaEtVient([e.poignees[0]].concat(pl), 2); });
  // une réponse touchée (théâtre d'ombres) : délai jusqu'à l'aide
  e = await aller('4', 0);
  var cr = await centre(j, '#choix [data-v]:not([data-v="' + ((e.lire && e.lire.juste) || e.defi.objet) + '"])');
  res['toucher une réponse (aide)'] = await mesurer(j, 1200, async function () { await taper(j, cr.x, cr.y); });
  // la réussite du dernier défi (étincelles), puis la fête de fin
  e = await aller('4', 9);
  res['réussite (bravo et étincelles)'] = await mesurer(j, 3000, async function () { await JOUEURS.piece(j, e, { sansErreur: true }); });
  var cs = await centre(j, '#suite');
  res['fête de fin (6 s)'] = await mesurer(j, 6000, async function () { await taper(j, cs.x, cs.y); });
  await j.cdp.send('Emulation.setCPUThrottlingRate', { rate: 1 });
  await fermer(j, 'fluidité');
  return res;
}
async function fluidite(nav, base) {
  dit('\n— fluidité (processeur ralenti 4 fois, médiane de 3 passes) —');
  var passes = [], k;
  for (k = 0; k < 3; k++) passes.push(await unePasse(nav, base));
  var out = {};
  Object.keys(passes[0]).forEach(function (nom) {
    var o = {}; Object.keys(passes[0][nom]).forEach(function (c) { o[c] = Math.round(mediane(passes.map(function (p) { return p[nom][c]; })) * 10) / 10; });
    out[nom] = o;
  });
  dit('écran'.padEnd(36) + 'img/s  script/img  fil/img  longues (max)  délai toucher (max)');
  Object.keys(out).forEach(function (nom) {
    var o = out[nom];
    dit(nom.padEnd(36) + String(o.ips).padStart(5) + String(o.script + ' ms').padStart(12) + String(o.fil + ' ms').padStart(9) + String(o.longues + ' (' + o.longueMax + ' ms)').padStart(15) + String(o.delai + ' ms (' + o.delaiMax + ' ms)').padStart(21));
  });
  if (typeof PERF === 'string') fs.writeFileSync(PERF, JSON.stringify({ mediane: out, passes: passes }, null, 1));
  return out;
}

/* ───────────────────────────── tout lancer ───────────────────────────── */
(async function () {
  var serveur = null, base = URL0;
  if (!base) { serveur = await servir(); base = 'http://127.0.0.1:' + serveur.address().port + '/jeu-lumiere/'; }
  if (base.slice(-1) !== '/') base += '/';
  if (CAPTURES) fs.mkdirSync(CAPTURES, { recursive: true });
  var nav = await chromium.launch(), textes = [], aides = [];
  dit('Jeu : ' + base + (CAPTURES ? '   captures : ' + CAPTURES : ''));
  try {
    if (!PERF_SEULE) {
      if (!option('betises')) {
        var taches = [];
        TAILLES.forEach(function (t, i) { [0, 1, 2, 3, 4, 5].forEach(function (age) { if (typeof option('etapes') === 'string' && option('etapes').split(',').indexOf(String(age)) < 0) return; taches.push(function () { dit('— parcours ' + t[0] + '×' + t[1] + ', étape ' + age + ' —'); return parcours(nav, base, t[0], t[1], age, i === 0 ? { textes: textes, aides: aides } : {}); }); }); });
        // trois parcours à la fois
        var suivant = 0;
        await Promise.all([0, 1, 2].map(async function () { while (suivant < taches.length) { var f = taches[suivant++]; try { await f(); } catch (x) { ok(false, 'parcours interrompu : ' + x.message.split('\n')[0]); } } }));
        if (CAPTURES && textes.length) fs.writeFileSync(path.join(CAPTURES, 'textes.json'), JSON.stringify({ textes: textes, aides: aides }, null, 1));
      }
      if (!option('sans-betises')) { try { await betises(nav, base); } catch (x) { ok(false, 'bêtises interrompues : ' + x.message.split('\n')[0]); } }
    }
    if (PERF) await fluidite(nav, base);
  } finally {
    await nav.close();
    if (serveur) serveur.close();
  }
  dit('\n' + controles + ' contrôles, ' + nCapture + ' captures, ' + defauts.length + ' défaut(s).');
  if (defauts.length) {
    dit('Défauts (regroupés) :');
    var vus = {};
    defauts.forEach(function (d) { var c = d.replace(/^\S+ /, '').replace(/^d\d\d-/, '').replace(/\(\d+[^)]*\)/g, '(…)'); vus[c] = vus[c] || { n: 0, ex: d }; vus[c].n++; });
    Object.keys(vus).forEach(function (c) { dit('  - [' + vus[c].n + '×] ' + vus[c].ex); });
  }
  process.exit(defauts.length ? 1 : 0);
})().catch(function (x) { console.error(x); process.exit(2); });
