#!/usr/bin/env node
// node jeu-robot/outils/jouer.js [--perf] [--captures dossier] [--racine dossier] [--vite] [--scene mot] [--perf-seule [fichier.json]]
// Joue vraiment au robot explorateur dans Chromium (Playwright), avec de vrais touchers sur l'interface :
// toutes les missions aux deux âges, aux 5 tailles d'écran, puis les bêtises d'un enfant (erreurs, double toucher,
// deux doigts, toucher pendant que Boulon roule, retour du navigateur, rechargement) et les pannes (sauvegarde
// abîmée, mémoire interdite, pas de paquet.js, pas de voix, son coupé, animations réduites).
// Vérifie à chaque écran : aucune erreur JavaScript, cibles tactiles >= 44 px, rien hors de l'écran, pas de texte coupé.
// Lance son propre serveur statique sur un port libre. Code de sortie 1 au moindre échec.
//   --perf        mesure aussi la fluidité, processeur ralenti 4 fois (script par image, longues tâches, délai toucher → réaction)
//   --perf-seule  rien que ces mesures (et les écrit en JSON si un fichier est donné)
//   --captures    enregistre une image de chaque écran dans le dossier donné
//   --racine      sert un autre dossier que le site (pour comparer avec une ancienne version)
//   --vite        une seule taille d'écran (1180x820) ; --taille 844x390,390x844 : seulement ces tailles
//   --scene mot   seulement les scènes « comme un enfant » dont le nom contient ce mot (sans les parcours)
'use strict';
var http = require('http'), fs = require('fs'), path = require('path');
var chromium = require('playwright').chromium;

var ARG = process.argv.slice(2);
function option(nom) { var i = ARG.indexOf('--' + nom); return i < 0 ? null : (ARG[i + 1] && ARG[i + 1].slice(0, 2) !== '--' ? ARG[i + 1] : true); }
var RACINE = path.resolve(option('racine') || path.join(__dirname, '..', '..'));
var SCENE = option('scene'), CAPTURES = option('captures'), VITE = !!option('vite');
var SEUL = !!option('perf-seule'), PERF = !!option('perf') || SEUL;
var TAILLES = [[1180, 820], [820, 1180], [1024, 768], [844, 390], [390, 844]];
if (option('taille')) TAILLES = String(option('taille')).split(',').map(function (t) { return t.split('x').map(Number); });
var MIN = 44, CLE = 'robot-progres';
var R = require(path.join(RACINE, 'jeu-robot', 'niveaux.js'));      // la règle du jeu, pour lire les solutions annoncées

var echecs = [], faits = 0;
function ok(vrai, quoi) { faits++; if (!vrai) { echecs.push(quoi); console.log('  ✗ ' + quoi); } return !!vrai; }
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
// o : { taille, calme, souris, sansPaquet, init (fonction lancée avant le jeu), memo (sauvegarde à poser), sansAller }
async function ouvrir(nav, base, o) {
  o = o || {};
  var t = o.taille || TAILLES[0];
  var ctx = await nav.newContext({ viewport: { width: t[0], height: t[1] }, deviceScaleFactor: 1, hasTouch: !o.souris, reducedMotion: o.calme ? 'reduce' : 'no-preference' });
  var page = await ctx.newPage(), erreurs = [];
  page.on('pageerror', function (e) { erreurs.push('pageerror : ' + e.message); });
  page.on('console', function (m) { if (m.type() === 'error') erreurs.push('console.error : ' + m.text()); });
  // les polices viennent d'un autre site : on ne dépend pas du réseau pour l'essai
  await page.route(/fonts\.(googleapis|gstatic)\.com/, function (r) { r.fulfill({ status: 200, contentType: 'text/css', body: '' }); });
  if (o.sansPaquet) await page.route(/cartes\/paquet\.js/, function (r) { r.fulfill({ status: 404, body: 'absent' }); });
  if (o.init) await page.addInitScript(o.init, o.initArg);
  if (o.memo !== undefined) await page.addInitScript(function (a) { if (!sessionStorage.getItem('pose')) { sessionStorage.setItem('pose', '1'); localStorage.setItem(a.cle, a.m); } }, { cle: CLE, m: typeof o.memo === 'string' ? o.memo : JSON.stringify(o.memo) });
  var j = { ctx: ctx, page: page, erreurs: erreurs, tactile: !o.souris, calme: !!o.calme, taille: t, base: base,
    nom: t[0] + 'x' + t[1],
    // sansPaquet : le navigateur signale lui-même la ressource absente, ce n'est pas une erreur du jeu
    erreursJeu: function () { return erreurs.filter(function (e) { return !(o.sansPaquet && /Failed to load resource/.test(e)); }); } };
  if (!o.sansAller) await aller(j);
  return j;
}
async function aller(j) {
  await j.page.goto(j.base + 'jeu-robot/');
  await j.page.waitForFunction(function () { return window.Robot && document.body.dataset.ecran === 'accueil'; });
  await pause(j.page, j.calme ? 50 : 560);      // le panneau finit d'arriver
}
function pause(page, ms) { return page.waitForTimeout(ms); }
function ecran(page) { return page.evaluate(function () { return document.body.dataset.ecran; }); }
async function attendreEcran(page, nom) {
  await page.waitForFunction(function (n) { return document.body.dataset.ecran === n; }, nom, { timeout: 8000 });
}

/* ───────── toucher ───────── */
async function toucherXY(j, x, y) { if (j.tactile) await j.page.touchscreen.tap(x, y); else await j.page.mouse.click(x, y); }
// Un vrai toucher au milieu de l'élément : il doit être à l'écran et rien ne doit le recouvrir.
// dessous : l'élément laisse passer le doigt (case « + » en pointillé), c'est ce qu'il y a dessous qui reçoit.
async function toucher(j, sel, o) {
  o = o || {};
  var p = await j.page.evaluate(function (a) {
    var els = Array.prototype.filter.call(document.querySelectorAll(a.sel), function (e) { var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; });
    var el = els[a.n || 0]; if (!el) return { err: 'introuvable' };
    // un bloc plus bas dans un programme qui défile : l'enfant fait défiler d'abord (ici, d'un coup)
    var z = el.closest('.racine'), r = el.getBoundingClientRect();
    if (z && z !== el && z.scrollHeight > z.clientHeight + 1) { var q = z.getBoundingClientRect(), c = r.top + r.height / 2; if (c > q.bottom - 6 || c < q.top + 6) el.scrollIntoView({ block: 'center' }); }
    r = el.getBoundingClientRect(); var x = r.left + r.width / 2, y = r.top + r.height / 2;
    if (x < 0 || y < 0 || x > innerWidth || y > innerHeight) return { err: 'hors de l’écran (' + Math.round(x) + ',' + Math.round(y) + ')' };
    var h = document.elementFromPoint(x, y);
    if (!a.dessous && !(h && (h === el || el.contains(h)))) return { err: 'recouvert par ' + (h ? h.tagName + '#' + h.id + '.' + h.className : 'rien') };
    return { x: x, y: y };
  }, { sel: sel, n: o.n, dessous: !!o.dessous });
  if (p.err) { ok(false, j.nom + ' : toucher « ' + sel + ' » impossible, ' + p.err); throw new Error('toucher ' + sel + ' : ' + p.err); }
  for (var i = 0; i < (o.fois || 1); i++) await toucherXY(j, p.x, p.y);
  return p;
}
function existe(page, sel) {
  return page.evaluate(function (s) { return Array.prototype.some.call(document.querySelectorAll(s), function (e) { var r = e.getBoundingClientRect(); return r.width > 0 && r.height > 0; }); }, sel);
}

/* ───────── où en est-on ───────── */
function etat(page) {
  return page.evaluate(function () {
    var $ = function (i) { return document.getElementById(i); }, b = document.body, R = window.Robot;
    var num = ($('num').textContent || '').split('/'), i = parseInt(num[0], 10) - 1, age = b.dataset.age || '';
    var niv = (R.courant && b.dataset.ecran === 'jeu') ? R.courant : (R.NIVEAUX[age] || [])[i] || null;
    return { ecran: b.dataset.ecran, age: age, i: i, n: parseInt(num[1], 10),
      niv: niv ? { g: niv.g, sol: niv.sol, fn: niv.fn || '', bogue: niv.bogue || '', max: niv.max, cmd: niv.cmd, titre: niv.titre, dit: niv.dit || '', mot: niv.mot || '', aide: niv.aide || '', retenir: niv.retenir || '' } : null,
      marche: !!b.dataset.marche, bravo: !$('bravo').hidden, alerte: $('consigne').classList.contains('alerte'),
      titre: $('titre').textContent, texte: $('texte').textContent, compte: $('compte').textContent,
      blocs: document.querySelectorAll('#feuille [data-id]').length,
      etoiles: document.querySelectorAll('#bravo .etoiles i.on').length, bravoTexte: $('bravoTexte').textContent,
      memo: (function () { try { return localStorage.getItem('robot-progres'); } catch (e) { return 'interdit'; } })() };
  });
}

/* ───────── les contrôles de chaque écran ───────── */
async function controler(j, nom, o) {
  o = o || {};
  var r = await j.page.evaluate(function (MIN) {
    var W = innerWidth, H = innerHeight, pb = [], de = document.documentElement;
    function vu(e) {
      if (!e.getClientRects().length) return false;
      var s = getComputedStyle(e); if (s.visibility === 'hidden' || +s.opacity === 0) return false;
      for (var p = e; p; p = p.parentElement) if (p.hidden) return false;
      return true;
    }
    function nomDe(e) { return e.tagName.toLowerCase() + (e.id ? '#' + e.id : '') + (e.className && typeof e.className === 'string' ? '.' + e.className.trim().split(/\s+/).join('.') : '') + (e.dataset && e.dataset.t ? '[' + e.dataset.t + ']' : ''); }
    function defile(e) { for (var p = e.parentElement; p; p = p.parentElement) { var s = getComputedStyle(p); if (/(auto|scroll)/.test(s.overflowY) && p.scrollHeight > p.clientHeight + 1) return p; } return null; }
    if (de.scrollWidth > W + 1 || de.scrollHeight > H + 1) pb.push('la page déborde (' + de.scrollWidth + '×' + de.scrollHeight + ' pour ' + W + '×' + H + ')');
    // les cibles : assez grandes, à l'écran, pas l'une sur l'autre
    // mission gagnée : le carton « bravo » est posé sur l'atelier, qui ne sert plus (ses blocs ne répondent plus)
    var gagne = !document.getElementById('bravo').hidden, atelier = document.getElementById('atelier');
    var cibles = Array.prototype.filter.call(document.querySelectorAll('button, a[href], [role="button"]'), function (e) { return vu(e) && !e.disabled && !(gagne && atelier.contains(e)); });
    var rects = [];
    cibles.forEach(function (e) {
      var r = e.getBoundingClientRect(), n = nomDe(e), d = defile(e);
      if (e.classList.contains('boite')) {      // une boîte : on touche sa tête, ses boutons, ses blocs ; seule sa partie visible compte
        var z = e.closest('.racine').getBoundingClientRect(), v = { left: r.left, right: r.right, top: Math.max(r.top, z.top), bottom: Math.min(r.bottom, z.bottom) };
        if (v.bottom > v.top) rects.push({ e: e, r: v, n: n }); return;
      }     // une boîte : on touche sa tête, ses boutons, ses blocs
      if (r.width < MIN - 0.5 || r.height < MIN - 0.5) pb.push('cible trop petite : ' + n + ' ' + Math.round(r.width) + '×' + Math.round(r.height));
      if (d) { var q = d.getBoundingClientRect(); if (r.bottom > q.bottom + 1 || r.top < q.top - 1) return; }      // plus bas dans la feuille qui défile : le jeu y amène tout seul (contrôlé à part)
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('hors écran : ' + n + ' [' + [r.left, r.top, r.right, r.bottom].map(Math.round) + ']');
      var x = r.left + r.width / 2, y = r.top + r.height / 2, h = document.elementFromPoint(x, y);
      if (h && h !== e && !e.contains(h) && !h.contains(e)) pb.push('cible recouverte : ' + n + ' par ' + nomDe(h));
      rects.push({ e: e, r: r, n: n });
    });
    for (var a = 0; a < rects.length; a++) for (var b = a + 1; b < rects.length; b++) {
      var A = rects[a], B = rects[b]; if (A.e.contains(B.e) || B.e.contains(A.e)) continue;
      var lx = Math.min(A.r.right, B.r.right) - Math.max(A.r.left, B.r.left), ly = Math.min(A.r.bottom, B.r.bottom) - Math.max(A.r.top, B.r.top);
      if (lx > 3 && ly > 3) pb.push('cibles qui se chevauchent : ' + A.n + ' et ' + B.n + ' (' + Math.round(lx) + '×' + Math.round(ly) + ')');
    }
    // les textes : à l'écran, pas coupés
    Array.prototype.forEach.call(document.querySelectorAll('h1, h2, p, #consigne, #titre, #texte, #num, #compte, .age b, .age span, .tete, .mot, #paquet, .choix > *, #balises b, #balises em, .retenir, #bravoTexte'), function (e) {
      if (!vu(e) || !e.textContent.trim()) return;
      var r = e.getBoundingClientRect(), n = nomDe(e), d = defile(e);
      if (d) { var q = d.getBoundingClientRect(); if (r.bottom > q.bottom + 1 || r.top < q.top - 1) { if (!d.classList.contains('racine')) pb.push('texte à faire défiler : ' + n + ' dans ' + nomDe(d)); return; } }
      if (r.left < -1 || r.top < -1 || r.right > W + 1 || r.bottom > H + 1) pb.push('texte hors écran : ' + n + ' [' + [r.left, r.top, r.right, r.bottom].map(Math.round) + ']');
      if (e.scrollWidth > e.clientWidth + 2 && getComputedStyle(e).display !== 'inline') pb.push('texte trop large : ' + n + ' (' + e.scrollWidth + ' pour ' + e.clientWidth + ')');
      for (var p = e.parentElement; p && p !== document.body; p = p.parentElement) {
        var s = getComputedStyle(p); if (s.overflow === 'visible') continue;
        var c = p.getBoundingClientRect();
        if (/(hidden|clip)/.test(s.overflowX) && (r.left < c.left - 1 || r.right > c.right + 1)) pb.push('texte coupé : ' + n + ' par ' + nomDe(p));
      }
    });
    // un panneau qui ne tient pas dans l'écran
    // la typographie française de tout ce qui est écrit à l'écran : espace insécable avant ! ? : ; », après «, apostrophe courbe
    var w = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT), nt;
    while ((nt = w.nextNode())) {
      var pe = nt.parentElement, tx = nt.nodeValue;
      if (!pe || /^(SCRIPT|STYLE)$/.test(pe.tagName) || !vu(pe) || !tx.trim()) continue;
      if (/[^\u00a0\u202f\s][!?;»]|[^\u00a0\u202f\s:\d]:(\s|$)| [!?:;»]|«[^\u00a0\u202f]|'|"|\.\.\./.test(tx)) pb.push('typographie : « ' + tx.trim().slice(0, 60) + ' »');
    }
    Array.prototype.forEach.call(document.querySelectorAll('.panneau, .carton'), function (e) { if (vu(e) && e.scrollHeight > e.clientHeight + 1) pb.push('panneau trop haut : ' + nomDe(e) + ' (' + e.scrollHeight + ' pour ' + e.clientHeight + ')'); });
    // la barre : rien l'un sur l'autre, la consigne ne mord pas sur l'atelier
    var at = document.getElementById('atelier'), co = document.getElementById('consigne');
    if (vu(at) && vu(co)) { var ra = at.getBoundingClientRect(), rc = co.getBoundingClientRect(); if (rc.bottom > ra.top + 1 && rc.right > ra.left + 1 && rc.left < ra.right - 1 && rc.top < ra.bottom) pb.push('la consigne recouvre l’atelier (' + Math.round(rc.bottom - ra.top) + ' px)'); }
    var zo = document.getElementById('zone');
    if (vu(zo)) { var rz = zo.getBoundingClientRect(); if (rz.width < 150 || rz.height < 110) pb.push('la planète n’a presque plus de place : ' + Math.round(rz.width) + '×' + Math.round(rz.height)); }
    // les palettes et les boutons d'action doivent toujours être visibles sans défiler
    Array.prototype.forEach.call(document.querySelectorAll('#palette .bloc, #actions button'), function (e) { if (vu(e)) { var r = e.getBoundingClientRect(); if (r.bottom > H + 1 || r.top < 0) pb.push('bouton de l’atelier hors écran : ' + nomDe(e)); } });
    return pb;
  }, MIN);
  r = r.filter(function (x) { return !(o.sauf && o.sauf.test(x)); });
  ok(!r.length, j.nom + ' ' + nom + ' : ' + r.filter(function (x, i) { return r.indexOf(x) === i; }).slice(0, 6).join(' ; '));
  var e = j.erreursJeu(); ok(!e.length, j.nom + ' ' + nom + ' : erreur ' + e.join(' | ')); j.erreurs.length = 0;
  if (CAPTURES && !o.sansImage) { fs.mkdirSync(CAPTURES, { recursive: true }); await j.page.screenshot({ path: path.join(CAPTURES, j.nom + '-' + nom.replace(/[^a-z0-9]+/gi, '-') + '.png') }); }
}

/* ───────── écrire un programme, bloc après bloc ───────── */
function dernierBloc(page) { return page.evaluate(function () { var m = 0; Array.prototype.forEach.call(document.querySelectorAll('#feuille [data-id]'), function (e) { m = Math.max(m, +e.dataset.id); }); return m; }); }
async function finDe(j, suiteSel) {            // remettre le curseur au bout de cette suite, en touchant sa case « + »
  if (await existe(j.page, suiteSel + ' > .fin')) await toucher(j, suiteSel + ' > .fin', { dessous: true });
  else if (!(await existe(j.page, suiteSel + ' > .curseur'))) await toucher(j, suiteSel, { dessous: true });
}
async function poserSuite(j, seq, suiteSel) {
  for (var k = 0; k < seq.length; k++) {
    var n = seq[k];
    await toucher(j, '#palette .bloc[data-t="' + n.t + '"]');
    if (n.c) {
      var id = await dernierBloc(j.page), moi = '#feuille [data-id="' + id + '"]';
      if (n.t === 'R' && n.n > 2) await toucher(j, moi + ' > .tete .pm[data-d="1"]', { fois: n.n - 2 });
      await poserSuite(j, n.c, moi + ' > .suite');
      if (k < seq.length - 1) await finDe(j, suiteSel);
    }
  }
}
async function vider(j) {                     // enlever tout ce qui est posé, comme un enfant : un toucher par bloc, la croix des boîtes
  for (var garde = 0; garde < 40; garde++) {
    var quoi = await j.page.evaluate(function () { var e = document.querySelector('#prog > [data-id], #fn > [data-id]'); return e ? { id: e.dataset.id, boite: e.classList.contains('boite') } : null; });
    if (!quoi) return;
    await toucher(j, '#feuille [data-id="' + quoi.id + '"]' + (quoi.boite ? ' > .tete .ote' : ''));
  }
}
async function ecrire(j, sol, fn) {
  await vider(j);
  await finDe(j, '#prog');
  await poserSuite(j, R.analyser(sol), '#prog');
  if (fn) { await finDe(j, '#fn'); await poserSuite(j, R.analyser(fn), '#fn'); }
}
function programme(page) {                    // ce qui est vraiment posé, relu dans la page
  return page.evaluate(function () {
    function lire(s) {
      return Array.prototype.filter.call(s.children, function (e) { return e.dataset && e.dataset.id; }).map(function (e) {
        var t = e.dataset.t; if (!e.classList.contains('boite')) return t;
        var dedans = lire(e.querySelector(':scope > .suite'));
        return t === 'R' ? parseInt(e.querySelector(':scope > .tete .fois').textContent, 10) + '(' + dedans + ')' : (t === 'T' ? 'T(' : '?(') + dedans + ')';
      }).join('');
    }
    return { main: lire(document.getElementById('prog')), fn: lire(document.getElementById('fn')) };
  });
}
async function partir(j) { await toucher(j, '#partir'); }
function finCourse(page, delai) {             // la course est finie : bravo affiché, ou Boulon arrêté sur une erreur
  return page.waitForFunction(function () { return !document.getElementById('bravo').hidden || (!document.body.dataset.marche && document.getElementById('consigne').classList.contains('alerte')) || document.body.dataset.ecran !== 'jeu'; }, null, { timeout: delai || 45000 });
}

/* ───────── un parcours entier : toutes les missions d'un âge ───────── */
async function parcours(j, age, o) {
  o = o || {};
  var page = j.page, n = R.NIVEAUX[age].length;
  if ((await ecran(page)) !== 'accueil') throw new Error('pas à l’accueil');
  if (!o.sansControle) await controler(j, 'accueil');
  await toucher(j, '.age[data-age="' + age + '"]');
  await attendreEcran(page, 'carte'); await pause(page, 550);
  if (!o.sansControle) await controler(j, age + 'ans-carte-debut');
  await toucher(j, '#balises button', { n: 0 });
  for (var i = 0; i < n; i++) {
    await page.waitForFunction(function (k) { return document.body.dataset.ecran === 'jeu' && parseInt(document.getElementById('num').textContent, 10) === k + 1 && document.getElementById('bravo').hidden; }, i, { timeout: 8000 });
    var e = await etat(page), nom = age + 'ans-' + ('0' + (i + 1)).slice(-2);
    ok(e.niv && e.titre === e.niv.titre && e.texte.length > 10, j.nom + ' ' + nom + ' : la consigne est affichée (« ' + e.titre + ' »)');
    await pause(page, 420);      // un enfant regarde l'île avant de toucher ; le jeu ignore d'ailleurs un toucher dans les 350 ms
    if (!o.sansControle) await controler(j, nom + '-debut');
    if (o.avant) await o.avant(i, e);
    await ecrire(j, e.niv.sol, e.niv.fn);
    var p = await programme(page);
    ok(p.main === e.niv.sol && p.fn === e.niv.fn, j.nom + ' ' + nom + ' : le programme posé est bien ' + e.niv.sol + (e.niv.fn ? ' / ' + e.niv.fn : '') + ' (lu : ' + p.main + (p.fn ? ' / ' + p.fn : '') + ')');
    if (!o.sansControle) await controler(j, nom + '-pose');
    await partir(j);
    if (o.pendant) await o.pendant(i, e);
    await finCourse(page);
    var f = await etat(page);
    ok(f.bravo, j.nom + ' ' + nom + ' : la solution annoncée gagne (' + (f.bravo ? 'oui' : 'non : ' + f.titre + ' — ' + f.texte) + ')');
    ok(f.etoiles === 3, j.nom + ' ' + nom + ' : 3 étoiles pour la solution idéale (' + f.etoiles + ')');
    await pause(page, j.calme ? 60 : 900);
    if (!o.sansControle) await controler(j, nom + '-bravo');
    if (o.apres) await o.apres(i, f);
    await toucher(j, '#suivant');
  }
  await attendreEcran(page, 'final'); await pause(page, 600);
  if (!o.sansControle) await controler(j, age + 'ans-final');
  var fin = await page.evaluate(function () { var a = document.getElementById('paquet'); return { paquet: !a.hidden, href: a.getAttribute('href') || '', texte: document.getElementById('finalTexte').textContent, memo: localStorage.getItem('robot-progres'), album: localStorage.getItem('cartes-album-' + document.body.dataset.age) }; });
  return fin;
}

/* ───────── les parcours complets, à chaque taille ───────── */
async function tousLesParcours(nav, base) {
  var tailles = VITE ? [TAILLES[0]] : TAILLES;
  for (var k = 0; k < tailles.length; k++) {
    for (var a = 0; a < 2; a++) {
      var age = a ? '7' : '4', j = await ouvrir(nav, base, { taille: tailles[k] }), t0 = Date.now();
      try {
        var fin = await parcours(j, age);
        var memo = JSON.parse(fin.memo || '{}');
        ok(memo[age] && memo[age].length === R.NIVEAUX[age].length && memo[age].every(function (x) { return x === 3; }), j.nom + ' ' + age + ' ans : la sauvegarde garde 3 étoiles partout (' + fin.memo + ')');
        ok(fin.paquet && /cartes\/index\.html\?age=/.test(fin.href), j.nom + ' ' + age + ' ans : le paquet de cartes est offert à la fin (' + fin.href + ')');
        ok(fin.album && JSON.parse(fin.album).paquets === 1, j.nom + ' ' + age + ' ans : un paquet est posé dans l’album (' + fin.album + ')');
        dit('  ' + j.nom + ' ' + age + ' ans : ' + R.NIVEAUX[age].length + ' missions jouées jusqu’au bout en ' + Math.round((Date.now() - t0) / 1000) + ' s');
      } catch (err) { ok(false, j.nom + ' ' + age + ' ans : parcours interrompu — ' + String(err.message).split('\n')[0] + (j.erreurs.length ? ' — ' + j.erreurs.join(' | ') : '')); if (CAPTURES) { try { await j.page.screenshot({ path: path.join(CAPTURES, j.nom + '-' + age + 'ans-PANNE.png') }); } catch (e2) { /* rien */ } } }
      await j.ctx.close();
    }
  }
}

/* ───────── les scènes « comme un enfant » ───────── */
var SCENES = [];
function scene(nom, f) { SCENES.push({ nom: nom, f: f }); }
function tout(muet) { var m = { 4: [], 7: [], muet: !!muet }; R.NIVEAUX[4].forEach(function () { m[4].push(3); }); R.NIVEAUX[7].forEach(function () { m[7].push(3); }); return m; }
// une fausse voix, pour savoir ce que le jeu dit à voix haute (langues : celles des voix installées)
function fausseVoix(langues) {
  window.__dit = [];
  var synth = { getVoices: function () { return langues.map(function (l) { return { lang: l, name: 'voix ' + l }; }); }, speak: function (u) { window.__dit.push(u.text); }, cancel: function () {}, addEventListener: function () {} };
  Object.defineProperty(window, 'speechSynthesis', { value: synth, configurable: true });
  window.SpeechSynthesisUtterance = function (t) { this.text = t; };
}
function compteImages() {            // combien d'images le jeu demande-t-il ? (pour vérifier que la boucle s'arrête)
  window.__images = 0;
  var raf = window.requestAnimationFrame.bind(window);
  window.requestAnimationFrame = function (f) { window.__images++; return raf(f); };
}
// la mission est désignée par sa case d'origine (memo), pas par sa place : ces scènes restent justes quand l'ordre change
async function versMission(j, age, memo) {
  var i = R.NIVEAUX[age].findIndex(function (n) { return n.memo === memo; });
  if ((await ecran(j.page)) === 'accueil') { await toucher(j, '.age[data-age="' + age + '"]'); await attendreEcran(j.page, 'carte'); await pause(j.page, 450); }
  await toucher(j, '#balises button', { n: i });
  await j.page.waitForFunction(function (k) { return document.body.dataset.ecran === 'jeu' && parseInt(document.getElementById('num').textContent, 10) === k + 1; }, i, { timeout: 8000 });
  await pause(j.page, 430);
  return etat(j.page);
}
function fin(niv, prog, fn) { return R.executer({ g: niv.g }, R.analyser(prog), R.analyser(fn || '')).fin; }
function premier(niv, essais, voulu) { for (var k = 0; k < essais.length; k++) if (fin(niv, essais[k]) === voulu) return essais[k]; return null; }
async function lancer(j, prog, fn) { await ecrire(j, prog, fn); await partir(j); await finCourse(j.page); await pause(j.page, 80); return etat(j.page); }
function plat(t) { return String(t).replace(/\u00a0/g, ' '); }
function dits(page) { return page.evaluate(function () { var d = window.__dit || []; window.__dit = []; return d; }); }
var COGNE = ['A', 'AA', 'AAA', 'AAAA', 'GA', 'DA', 'AGA', 'ADA', 'AAGA', 'AADA', 'GAA', 'DAA', 'AGAA', 'ADAA', 'DAGA', 'GADA', 'DADA', 'GAGA'];

scene('erreurs à 4 ans : chaque erreur est expliquée, à l’écran et à voix haute', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout(), init: fausseVoix, initArg: ['fr-FR', 'en-US'] }), page = j.page, e, f, d;
  e = await versMission(j, '4', 0);
  d = await dits(page); ok(d[d.length - 1] === e.niv.dit && e.niv.dit === e.texte, 'à 4 ans la consigne est dite à l’ouverture (' + JSON.stringify(d) + ')');
  ok(await existe(page, '#palette .bloc.invite'), 'mission 1 : le bloc à toucher bat pour inviter (sans avoir à lire)');
  await partir(j); await pause(page, 100); f = await etat(page);
  ok(f.alerte && /Pose d’abord des flèches/.test(f.texte), 'programme vide : « pose d’abord des flèches » (' + f.texte + ')');
  d = await dits(page); ok(d.length && /Pose d’abord/.test(d[d.length - 1]), 'programme vide : c’est dit à voix haute');
  await toucher(j, '#palette .bloc[data-t="A"]');
  ok(await existe(page, '#partir.invite') && !(await existe(page, '#palette .bloc.invite')), 'un bloc posé : c’est le bouton vert qui bat');
  f = await lancer(j, 'A');
  ok(!f.bravo && f.alerte && /avant la fusée/.test(f.texte) && /flèches/.test(f.texte), 'trop court : Boulon s’arrête avant la fusée, il manque des flèches (' + f.texte + ')');
  d = await dits(page); ok(d.map(plat).indexOf(plat(f.texte)) >= 0, 'l’explication est dite à voix haute');
  // tout remplir : plus de place, puis gagné avec une flèche de trop : 2 étoiles et une invitation à faire plus court
  await ecrire(j, 'AAA'); await toucher(j, '#palette .bloc[data-t="A"]'); f = await etat(page);
  ok(f.alerte && /plus de place/.test(f.texte) && f.blocs === 3, 'atelier plein : « il n’y a plus de place », rien n’est ajouté (' + f.texte + ')');
  await partir(j); await finCourse(page); await pause(page, 100); f = await etat(page);
  ok(f.bravo && f.etoiles === 2 && /avec 2 blocs/.test(f.bravoTexte), 'gagné en remplissant tout : 2 étoiles seulement, « on peut réussir avec 2 blocs » (' + f.etoiles + ' — ' + f.bravoTexte + ')');
  await toucher(j, '#refaire'); await pause(page, 450);
  var g1 = (await etat(page)).niv.g.join('|'); ok(g1 === e.niv.g.join('|'), '« Refaire » rejoue la même île');
  await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  // le cristal : oublié, ou ramassé trop tôt
  e = await versMission(j, '4', 2);
  f = await lancer(j, e.niv.sol.replace(/P$/, ''));
  ok(f.alerte && /sur le cristal/.test(f.texte) && /bloc cristal/.test(f.texte), 'cristal oublié : « Boulon est sur le cristal… il manque le bloc cristal » (' + f.texte + ')');
  f = await lancer(j, 'AP');
  ok(f.alerte && /case vide/.test(f.texte) && (await existe(page, '#prog .bloc.fautif[data-t="P"]')), 'ramassé trop tôt : « sur une case vide », le bloc fautif est entouré (' + f.texte + ')');
  ok(await existe(page, '#indice.appel'), 'après deux erreurs, le bouton d’indice appelle');
  await toucher(j, '#indice'); await pause(page, 80); f = await etat(page);
  ok(/points blancs/.test(f.texte) && !f.alerte, 'l’indice montre le chemin (' + f.texte + ')');
  d = await dits(page); ok(d.length && /points blancs/.test(d[d.length - 1]), 'l’indice est dit à voix haute');
  await controler(j, 'scene-4ans-indice');
  f = await lancer(j, e.niv.sol); ok(f.bravo && f.etoiles === 3, 'puis la bonne réponse gagne');
  d = await dits(page); ok(d.length && /Bravo/.test(d[d.length - 1]) && e.niv.retenir && d[d.length - 1].indexOf(e.niv.retenir) >= 0, 'le bravo et la phrase à retenir sont dits (' + d[d.length - 1] + ')');
  await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  // le rocher, le trou, le bord de l'île
  var cas = [[7, 'bute', /rocher/], [9, 'vide', /trou|bord de l’île/]];
  for (var k = 0; k < cas.length; k++) {
    e = await versMission(j, '4', cas[k][0]);
    var p = premier(e.niv, COGNE, cas[k][1]);
    ok(!!p, 'mission ' + (cas[k][0] + 1) + ' : un programme qui finit en « ' + cas[k][1] + ' » existe');
    if (p) {
      f = await lancer(j, p);
      ok(f.alerte && cas[k][2].test(f.texte) && /entourée de rouge/.test(f.texte) && /(pas de trop|mauvais côté)/.test(f.texte), 'mission ' + (cas[k][0] + 1) + ', ' + p + ' : l’erreur dit où et pourquoi (' + f.texte + ')');
      ok(await existe(page, '#prog .bloc.fautif'), 'mission ' + (cas[k][0] + 1) + ' : la flèche fautive est entourée');
      await controler(j, 'scene-4ans-erreur-' + cas[k][1]);
      await toucher(j, '#prog .bloc.fautif'); await pause(page, 60); f = await etat(page);
      ok(!f.alerte && f.titre === e.niv.titre, 'dès qu’on corrige, la consigne revient');
    }
    await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  }
  ok(!j.erreursJeu().length, 'erreurs à 4 ans : aucune erreur JavaScript ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('erreurs à 7 ans : bogues, boîtes, fonction, programme sans fin', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout(), init: fausseVoix, initArg: ['fr-FR'] }), page = j.page, e, f, d;
  e = await versMission(j, '7', 0);
  d = await dits(page); ok(!d.length, 'à 7 ans la consigne n’est pas lue d’office');
  await toucher(j, '#redire'); d = await dits(page); ok(d.length === 1 && d[0] === e.texte, 'le bouton « écouter » lit la consigne');
  var long = e.niv.sol === 'ADAPAGA' ? 'ADAPGADA' : 'AGAPDAGA';
  ok(fin(e.niv, long) === 'gagne', 'mission 1 : un programme de 8 blocs gagne aussi');
  f = await lancer(j, long);
  ok(f.bravo && f.etoiles === 2 && /en 7/.test(f.bravoTexte), 'plus long que la solution : 2 étoiles, « on peut y arriver en 7 » (' + f.bravoTexte + ')');
  await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  // la chasse au bogue : regarder, comprendre, réparer avec un seul toucher
  e = await versMission(j, '7', 4);
  var p0 = await programme(page); ok(p0.main === e.niv.bogue, 'chasse au bogue : le programme fautif est déjà posé (' + p0.main + ')');
  await partir(j); await finCourse(page); f = await etat(page);
  ok(f.alerte && /case vide/.test(f.texte) && (await existe(page, '#prog .bloc.fautif[data-t="P"]')), 'le bogue est montré : Boulon ramasse sur une case vide (' + f.texte + ')');
  await toucher(j, '#indice'); f = await etat(page); ok(/première boucle/.test(f.texte), 'l’indice parle de la première boucle');
  await toucher(j, '#prog > .boite > .tete .pm[data-d="1"]', { n: 0 });
  p0 = await programme(page); ok(p0.main === e.niv.sol, 'un toucher sur + répare (' + p0.main + ')');
  await partir(j); await finCourse(page); f = await etat(page);
  ok(f.bravo && f.etoiles === 3 && /Bogue réparé/.test(f.bravoTexte) && !/Impossible/.test(f.bravoTexte), 'bogue réparé : 3 étoiles, sans prétendre que c’est le plus court (' + f.bravoTexte + ')');
  await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  // le bogue de l'escalier : enlever le mauvais bloc, le bon prend sa place
  e = await versMission(j, '7', 9);
  await partir(j); await finCourse(page); f = await etat(page);
  ok(f.alerte && /(rocher|trou|bord)/.test(f.texte) && /mauvais côté/.test(f.texte), 'bogue de l’escalier : Boulon a tourné du mauvais côté (' + f.texte + ')');
  var mauvais = e.niv.bogue.slice(-2, -1), bon = e.niv.sol.slice(-2, -1);
  await toucher(j, '#prog .boite > .suite > .bloc[data-t="' + mauvais + '"]', { n: 1 });
  await toucher(j, '#palette .bloc[data-t="' + bon + '"]');
  p0 = await programme(page); ok(p0.main === e.niv.sol, 'le bon bloc prend la place du mauvais (' + p0.main + ')');
  await partir(j); await finCourse(page); f = await etat(page);
  ok(f.bravo && /Impossible de faire plus court/.test(f.bravoTexte), 'réparé : gagné (' + f.bravoTexte + ')');
  await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  // les boîtes : pas plus de deux l'une dans l'autre ; un programme sans fin est arrêté et expliqué
  e = await versMission(j, '7', 3);
  await toucher(j, '#palette .bloc[data-t="R"]', { fois: 3 }); f = await etat(page);
  ok(f.alerte && /deux boîtes/.test(f.texte) && f.blocs === 2, 'trois boîtes l’une dans l’autre : refusé et expliqué (' + f.texte + ')');
  await controler(j, 'scene-7ans-boites');
  f = await lancer(j, '12(12(GGG))');
  ok(!f.bravo && f.alerte && /trop longtemps/.test(f.texte), 'un programme interminable est arrêté et expliqué (' + f.texte + ')');
  await ecrire(j, e.niv.sol); await toucher(j, '#palette .bloc[data-t="A"]'); f = await etat(page);
  ok(f.alerte && /Tu n’as que 5 blocs/.test(f.texte), 'limite de blocs : expliquée (' + f.texte + ')');
  await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  // « si obstacle » : la boîte dit oui ou non pendant la course
  e = await versMission(j, '7', 6);
  await ecrire(j, e.niv.sol); await partir(j);
  await page.waitForFunction(function () { return !!document.querySelector('.boite.vrai, .boite.faux'); }, null, { timeout: 8000 });
  ok(true, '« si obstacle » affiche oui ou non pendant la course');
  await finCourse(page);
  await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  // la fonction ne peut pas s'appeler elle-même
  e = await versMission(j, '7', 8);
  await finDe(j, '#fn'); await toucher(j, '#palette .bloc[data-t="F"]'); f = await etat(page);
  ok(f.alerte && /s’appeler elle-même/.test(f.texte) && f.blocs === 0, 'la fonction ne peut pas s’appeler elle-même (' + f.texte + ')');
  f = await lancer(j, 'FGF');
  ok(!f.bravo && f.alerte, 'appeler une fonction vide ne gagne pas (' + f.texte + ')');
  // mission 12 : la solution attendue n'est pas dite « la plus courte »
  await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  e = await versMission(j, '7', 11);
  f = await lancer(j, e.niv.sol, e.niv.fn);
  ok(f.bravo && f.etoiles === 3 && /solution attendue/.test(f.bravoTexte) && !/Impossible/.test(f.bravoTexte), 'grande expédition : 3 étoiles, « c’est la solution attendue » (' + f.bravoTexte + ')');
  ok(!j.erreursJeu().length, 'erreurs à 7 ans : aucune erreur JavaScript ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('double toucher : rien ne part tout seul', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout() }), page = j.page, f;
  await toucher(j, '.age[data-age="4"]', { fois: 2 }); await pause(page, 500);
  ok((await ecran(page)) === 'carte', 'double toucher sur « 4 ans » : on reste sur la carte (' + (await ecran(page)) + ')');
  await toucher(j, '#balises button', { n: 0, fois: 2 }); await pause(page, 500); f = await etat(page);
  ok(f.ecran === 'jeu' && f.blocs === 0 && !f.alerte && !f.marche, 'double toucher sur une mission : elle s’ouvre, rien n’est posé ni lancé');
  await toucher(j, '#palette .bloc[data-t="A"]', { fois: 2 }); f = await etat(page);
  ok(f.blocs === 2, 'deux touchers sur une flèche : deux flèches (' + f.blocs + ')');
  await toucher(j, '#partir', { fois: 2 }); await pause(page, 250); f = await etat(page);
  ok(f.marche || f.bravo, 'double toucher sur « Partir » : Boulon part et ne s’arrête pas aussitôt');
  await finCourse(page); await pause(page, 500);
  await toucher(j, '#suivant', { fois: 2 }); await pause(page, 500); f = await etat(page);
  ok(f.ecran === 'jeu' && f.i === 1 && f.blocs === 0 && !f.alerte && !f.marche, 'double toucher sur « Suivant » : la mission 2 s’ouvre, intacte (' + f.i + ', ' + f.blocs + ' bloc, alerte ' + f.alerte + ')');
  await toucher(j, '#effacer', { fois: 2 }); await toucher(j, '#indice', { fois: 2 });
  ok(!j.erreursJeu().length, 'double toucher : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('deux doigts à la fois', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout() }), page = j.page, f;
  await versMission(j, '7', 3);
  var cdp = await j.ctx.newCDPSession(page);
  var pts = await page.evaluate(function () { return ['A', 'G', 'P'].map(function (t) { var r = document.querySelector('#palette .bloc[data-t="' + t + '"]').getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }).concat((function () { var r = document.getElementById('partir').getBoundingClientRect(); return [{ x: r.left + r.width / 2, y: r.top + r.height / 2 }]; })()); });
  function doigt(p, id) { return { x: Math.round(p.x), y: Math.round(p.y), id: id, radiusX: 8, radiusY: 8, force: 1 }; }
  // deux doigts posés en même temps sur deux blocs, levés ensemble
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [doigt(pts[0], 1), doigt(pts[1], 2)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await pause(page, 100); f = await etat(page);
  ok(f.blocs >= 1 && f.blocs <= 2, 'deux doigts sur deux blocs : un ou deux blocs posés, pas plus (' + f.blocs + ')');
  // trois doigts qui glissent dans tous les sens
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [doigt(pts[0], 1), doigt(pts[1], 2), doigt(pts[2], 3)] });
  for (var k = 1; k <= 6; k++) await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [doigt({ x: pts[0].x - 20 * k, y: pts[0].y - 40 * k }, 1), doigt({ x: pts[1].x + 10 * k, y: pts[1].y - 30 * k }, 2), doigt({ x: pts[2].x, y: pts[2].y - 20 * k }, 3)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await pause(page, 100);
  ok(!(await existe(page, '.fantome')) && !(await existe(page, '.souleve')), 'après trois doigts qui glissent, aucun bloc ne reste en l’air');
  // un doigt tient un bloc, l'autre appuie sur Partir
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [doigt(pts[0], 1)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [doigt(pts[0], 1), doigt(pts[3], 2)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [doigt(pts[0], 1)] });
  await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] });
  await pause(page, 300); f = await etat(page);
  ok(true, 'un doigt tient un bloc, un autre touche « Partir » : ' + (f.marche ? 'Boulon part' : 'rien ne part') + ', ' + f.blocs + ' bloc(s)');
  if (f.marche) { await finCourse(page); await pause(page, 100); }
  // le jeu répond toujours ensuite
  if ((await etat(page)).bravo) await toucher(j, '#refaire'); await pause(page, 450);
  await vider(j); await toucher(j, '#palette .bloc[data-t="A"]'); f = await etat(page);
  ok(f.blocs === 1 && !f.marche, 'après tout ça, un toucher simple pose encore un bloc (' + f.blocs + ')');
  ok(!j.erreursJeu().length, 'deux doigts : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('toucher pendant que Boulon roule', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout() }), page = j.page, e, f;
  e = await versMission(j, '7', 10);
  await ecrire(j, e.niv.sol); await partir(j); await pause(page, 700);
  var p0 = await programme(page);
  await toucher(j, '#palette .bloc[data-t="A"]', { fois: 2 });
  await toucher(j, '#prog .boite > .tete .pm[data-d="1"]', { n: 0 });
  await toucher(j, '#prog .boite > .tete .ote', { n: 0 });
  await toucher(j, '#prog .boite .bloc[data-t="P"]');
  var p1 = await programme(page); f = await etat(page);
  ok(p1.main === p0.main && f.marche, 'pendant la course, le programme ne change pas (' + p1.main + ')');
  ok(await page.evaluate(function () { return document.getElementById('effacer').disabled && document.getElementById('indice').disabled; }), 'pendant la course, « effacer » et « indice » sont éteints');
  await controler(j, 'scene-course');
  await toucher(j, '#partir'); await pause(page, 150); f = await etat(page);
  ok(!f.marche && !f.bravo, '« Stop » arrête Boulon');
  await partir(j); await pause(page, 900);
  await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 1500);
  ok((await ecran(page)) === 'carte' && !(await etat(page)).bravo, 'quitter pendant la course : pas de bravo fantôme sur la carte');
  e = await versMission(j, '7', 10); f = await etat(page);
  ok(f.blocs === 0 && !f.marche, 'la mission rouverte repart de zéro');
  ok(!j.erreursJeu().length, 'pendant la course : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('glisser les blocs (souris)', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout(), souris: true }), page = j.page, p;
  await versMission(j, '7', 3);
  async function centre(sel, n) { return page.evaluate(function (a) { var r = document.querySelectorAll(a.sel)[a.n || 0].getBoundingClientRect(); return { x: r.left + r.width / 2, y: r.top + r.height / 2 }; }, { sel: sel, n: n }); }
  async function glisser(de, a) { await page.mouse.move(de.x, de.y); await page.mouse.down(); for (var k = 1; k <= 8; k++) await page.mouse.move(de.x + (a.x - de.x) * k / 8, de.y + (a.y - de.y) * k / 8); await page.mouse.up(); await pause(page, 60); }
  await toucher(j, '#palette .bloc[data-t="A"]'); await toucher(j, '#palette .bloc[data-t="G"]');
  p = await programme(page); ok(p.main === 'AG', 'au clic, les blocs se posent (' + p.main + ')');
  var prog = await centre('#prog'), a = await centre('#prog .bloc', 0);
  await glisser(await centre('#palette .bloc[data-t="D"]'), { x: a.x - 20, y: a.y });
  p = await programme(page); ok(p.main === 'DAG', 'un bloc glissé au début s’insère au début (' + p.main + ')');
  await glisser(await centre('#prog .bloc', 0), { x: (await centre('#prog .bloc', 2)).x + 40, y: a.y });
  p = await programme(page); ok(p.main === 'AGD', 'un bloc posé se déplace en le glissant (' + p.main + ')');
  await glisser(await centre('#prog .bloc', 1), await centre('#zone'));
  p = await programme(page); ok(p.main === 'AD', 'un bloc glissé hors de la feuille est enlevé (' + p.main + ')');
  ok(!(await existe(page, '.fantome')), 'aucun bloc ne reste accroché à la souris');
  // au clavier aussi
  await page.focus('#palette .bloc[data-t="P"]'); await page.keyboard.press('Enter');
  p = await programme(page); ok(p.main.indexOf('P') >= 0, 'au clavier, Entrée pose le bloc (' + p.main + ')');
  ok(!j.erreursJeu().length, 'glisser : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('sauvegarde abîmée', async function (nav, base) {
  var cas = ['pas du json{', '"texte"', '[]', 'null', '42', '{"4":"abc","7":{"length":5}}', '{"4":[99,-1,"x",null,3.5,3],"7":[' + Array(31).join('3,') + '3],"muet":"oui"}', '{"4":[3,3,3,3,3,3,3,3,3,3,3,3]}', '{"4":{"0":3},"7":[[3]],"muet":1}'];
  for (var k = 0; k < cas.length; k++) {
    var j = await ouvrir(nav, base, { memo: cas[k] }), page = j.page;
    await toucher(j, '.age[data-age="4"]'); await attendreEcran(page, 'carte'); await pause(page, 450);
    var c = await page.evaluate(function () { return { n: document.querySelectorAll('#balises button').length, ouverts: document.querySelectorAll('#balises button:not(:disabled)').length, etoiles: document.querySelectorAll('#balises i.on').length, muet: document.getElementById('son').getAttribute('aria-pressed') }; });
    ok(c.n === 12 && c.ouverts >= 1 && c.ouverts <= 12 && c.etoiles <= 36 && c.muet === 'false', 'sauvegarde « ' + cas[k].slice(0, 30) + ' » : la carte est saine (' + JSON.stringify(c) + ')');
    await controler(j, 'scene-sauvegarde-' + k, { sansImage: k > 0 });
    var e = await versMission(j, '4', 0), f = await lancer(j, e.niv.sol);
    ok(f.bravo, 'sauvegarde « ' + cas[k].slice(0, 30) + ' » : on joue et on gagne');
    var m = null; try { m = JSON.parse(f.memo); } catch (err) { /* rien */ }
    ok(m && Array.isArray(m[4]) && Array.isArray(m[7]) && m[4].length <= 12 && m[7].length <= R.NIVEAUX[7].length + R.GRANDES.length && m[4][0] === 3 && m[4].concat(m[7]).every(function (x) { return x === 0 || x === 1 || x === 2 || x === 3; }) && typeof m.muet === 'boolean', 'sauvegarde « ' + cas[k].slice(0, 30) + ' » : réécrite proprement (' + f.memo + ')');
    ok(!j.erreursJeu().length, 'sauvegarde « ' + cas[k].slice(0, 30) + ' » : aucune erreur ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
});

scene('mémoire interdite ou pleine', async function (nav, base) {
  var pannes = [function () { Object.defineProperty(window, 'localStorage', { get: function () { throw new DOMException('interdit', 'SecurityError'); } }); },
    function () { Storage.prototype.setItem = function () { throw new DOMException('plein', 'QuotaExceededError'); }; },
    function () { Storage.prototype.getItem = function () { throw new Error('cassé'); }; Storage.prototype.setItem = function () { throw new Error('cassé'); }; }];
  for (var k = 0; k < pannes.length; k++) {
    var j = await ouvrir(nav, base, { init: pannes[k] }), page = j.page;
    var e = await versMission(j, '4', 0), f = await lancer(j, e.niv.sol);
    ok(f.bravo, 'mémoire en panne (' + (k + 1) + ') : on joue et on gagne quand même');
    await pause(page, 450); await toucher(j, '#suivant'); await pause(page, 500); f = await etat(page);
    ok(f.ecran === 'jeu' && f.i === 1, 'mémoire en panne (' + (k + 1) + ') : la mission suivante s’ouvre');
    await toucher(j, '#son'); await toucher(j, '#son');
    ok(!j.erreursJeu().length, 'mémoire en panne (' + (k + 1) + ') : aucune erreur ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
});

scene('bouton retour du navigateur et rechargement', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout(), sansAller: true }), page = j.page, f;
  await page.goto(base + 'jeux/'); await aller(j);
  ok(await page.evaluate(function () { return document.getElementById('retour').getAttribute('href') === '../jeux/'; }), 'le lien « Jeux » mène à ../jeux/');
  await versMission(j, '7', 2);
  await toucher(j, '#palette .bloc[data-t="A"]');
  await page.goBack(); await pause(page, 500);
  ok((await ecran(page)) === 'carte', '« retour » pendant une mission : on revient à la carte (' + (await ecran(page)) + ')');
  await page.goBack(); await pause(page, 500);
  ok((await ecran(page)) === 'accueil' && /jeu-robot/.test(page.url()), '« retour » sur la carte : on revient à l’accueil du jeu');
  await page.goForward(); await pause(page, 500);
  ok((await ecran(page)) === 'carte' && (await page.evaluate(function () { return document.body.dataset.age; })) === '7', '« suivant » du navigateur : la carte des 7 ans revient');
  await page.goForward(); await pause(page, 600); f = await etat(page);
  ok(f.ecran === 'jeu' && f.i === 2 && f.blocs === 0, '« suivant » encore : la mission 3 se rouvre, vide');
  await controler(j, 'scene-retour-mission');
  // recharger en pleine course
  await ecrire(j, f.niv.sol); await partir(j); await pause(page, 500);
  await page.reload(); await page.waitForFunction(function () { return window.Robot && document.body.dataset.ecran; }); await pause(page, 600); f = await etat(page);
  ok(f.ecran === 'jeu' && f.i === 2 && f.blocs === 0 && !f.marche && f.texte.length > 10, 'rechargement en pleine course : la même mission se rouvre, prête (' + f.ecran + ' ' + f.i + ')');
  await controler(j, 'scene-recharge');
  f = await lancer(j, f.niv.sol); ok(f.bravo, 'après rechargement, on peut finir la mission');
  await pause(page, 450); await toucher(j, '#suivant'); await pause(page, 500);
  await toucher(j, '#maison'); await pause(page, 500);
  ok((await ecran(page)) === 'carte', 'le bouton des missions ramène à la carte');
  await page.goBack(); await pause(page, 500);
  ok((await ecran(page)) === 'accueil', 'puis « retour » ramène à l’accueil, pas dans une mission');
  await page.goBack(); await pause(page, 500);
  ok(/\/jeux\//.test(page.url()), 'et « retour » à l’accueil quitte le jeu vers la page d’avant (' + page.url() + ')');
  // la fin : rejouer, changer d'âge, et retour
  await aller(j);
  await versMission(j, '4', 11); f = await lancer(j, (await etat(page)).niv.sol); await pause(page, 450);
  await toucher(j, '#suivant'); await attendreEcran(page, 'final'); await pause(page, 500);
  await page.reload(); await page.waitForFunction(function () { return window.Robot && document.body.dataset.ecran; }); await pause(page, 600);
  ok((await ecran(page)) === 'carte', 'recharger sur l’écran final : la carte (' + (await ecran(page)) + ')');
  await page.goBack(); await pause(page, 500);
  ok((await ecran(page)) === 'accueil', 'retour depuis la carte : l’accueil');
  ok(!j.erreursJeu().length, 'retour et rechargement : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('animations réduites', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout(), calme: true, init: compteImages, taille: TAILLES[2] }), page = j.page, e, f;
  await controler(j, 'scene-calme-accueil');
  e = await versMission(j, '7', 5);
  var anim = await page.evaluate(function () { return document.getAnimations().filter(function (a) { return a.playState === 'running'; }).length; });
  ok(anim === 0, 'animations réduites : aucune animation CSS ne tourne (' + anim + ')');
  await pause(page, 600);
  var n = await page.evaluate(function () { var a = window.__images; return new Promise(function (r) { setTimeout(function () { r(window.__images - a); }, 1000); }); });
  ok(n === 0, 'animations réduites : au repos, le canvas n’est plus redessiné (' + n + ' images en 1 s)');
  f = await lancer(j, e.niv.sol); ok(f.bravo && f.etoiles === 3, 'animations réduites : la mission se joue et se gagne');
  await controler(j, 'scene-calme-bravo');
  ok(!j.erreursJeu().length, 'animations réduites : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('la boucle d’images s’arrête quand rien ne bouge', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout(), init: compteImages }), page = j.page;
  function images(ms) { return page.evaluate(function (d) { var a = window.__images; return new Promise(function (r) { setTimeout(function () { r(window.__images - a); }, d); }); }, ms); }
  await pause(page, 800);
  var n = await images(1000); ok(n === 0, 'accueil : aucune image demandée au repos (' + n + ' en 1 s)');
  await toucher(j, '.age[data-age="4"]'); await attendreEcran(page, 'carte'); await pause(page, 900);
  n = await images(1000); ok(n === 0, 'carte : aucune image demandée au repos (' + n + ' en 1 s)');
  await versMission(j, '4', 4); await pause(page, 500);
  n = await images(1000); ok(n > 20 && n < 70, 'en jeu : la planète vit (cristaux, flèche), une seule boucle (' + n + ' images demandées en 1 s)');
  // onglet caché : plus rien
  await page.evaluate(function () { Object.defineProperty(document, 'hidden', { configurable: true, get: function () { return true; } }); document.dispatchEvent(new Event('visibilitychange')); });
  await pause(page, 200); n = await images(800); ok(n === 0, 'onglet caché : la boucle s’arrête (' + n + ')');
  await page.evaluate(function () { Object.defineProperty(document, 'hidden', { configurable: true, get: function () { return false; } }); document.dispatchEvent(new Event('visibilitychange')); });
  await pause(page, 200); n = await images(800); ok(n > 15, 'onglet revenu : la boucle repart (' + n + ')');
  ok(!j.erreursJeu().length, 'boucle d’images : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('son coupé', async function (nav, base) {
  function init(l) {
    window.__sons = 0; window.__dit = [];
    var A = window.AudioContext; if (A) { var co = A.prototype.createOscillator; A.prototype.createOscillator = function () { window.__sons++; return co.call(this); }; }
    var synth = { getVoices: function () { return [{ lang: 'fr-FR', name: 'fr' }]; }, speak: function (u) { window.__dit.push(u.text); }, cancel: function () {}, addEventListener: function () {} };
    Object.defineProperty(window, 'speechSynthesis', { value: synth, configurable: true }); window.SpeechSynthesisUtterance = function (t) { this.text = t; };
  }
  var j = await ouvrir(nav, base, { memo: tout(), init: init }), page = j.page, e, f;
  await toucher(j, '#son');
  var s = await page.evaluate(function () { return { p: document.getElementById('son').getAttribute('aria-pressed'), l: document.getElementById('son').getAttribute('aria-label'), m: JSON.parse(localStorage.getItem('robot-progres')).muet, croix: getComputedStyle(document.querySelector('#son .croix')).display }; });
  ok(s.p === 'true' && s.m === true && /Remettre/.test(s.l) && s.croix !== 'none', 'le bouton coupe le son, le dessin change, c’est gardé (' + JSON.stringify(s) + ')');
  await page.evaluate(function () { window.__sons = 0; window.__dit = []; });
  e = await versMission(j, '4', 0); f = await lancer(j, e.niv.sol);
  s = await page.evaluate(function () { return { sons: window.__sons, dit: window.__dit.length }; });
  ok(f.bravo && s.sons === 0 && s.dit === 0, 'son coupé : une mission entière sans un son ni une parole (' + JSON.stringify(s) + ')');
  await controler(j, 'scene-muet');
  await page.reload(); await page.waitForFunction(function () { return window.Robot && document.body.dataset.ecran; }); await pause(page, 500);
  ok((await page.evaluate(function () { return document.getElementById('son').getAttribute('aria-pressed'); })) === 'true', 'après rechargement, le son reste coupé');
  await toucher(j, '#son'); await toucher(j, '#redire'); await pause(page, 100);
  s = await page.evaluate(function () { return { sons: window.__sons, dit: window.__dit.length }; });
  ok(s.sons > 0 && s.dit === 1, 'son remis : on entend de nouveau (' + JSON.stringify(s) + ')');
  ok(!j.erreursJeu().length, 'son coupé : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('pas de voix, ou pas de voix française', async function (nav, base) {
  var cas = [['pas de synthèse vocale', function () { Object.defineProperty(window, 'speechSynthesis', { value: undefined, configurable: true }); try { delete window.SpeechSynthesisUtterance; } catch (e) { /* rien */ } }, null],
    ['seulement des voix anglaises', fausseVoix, ['en-US', 'en-GB']],
    ['synthèse qui lève une exception', function () { var s = { getVoices: function () { throw new Error('panne'); }, speak: function () { throw new Error('panne'); }, cancel: function () { throw new Error('panne'); } }; Object.defineProperty(window, 'speechSynthesis', { value: s, configurable: true }); }, null]];
  for (var k = 0; k < cas.length; k++) {
    var j = await ouvrir(nav, base, { init: cas[k][1], initArg: cas[k][2] }), page = j.page;
    var e = await versMission(j, '4', 0);
    ok(!(await existe(page, '#redire')), cas[k][0] + ' : le bouton « écouter » n’est pas proposé');
    ok(await existe(page, '#palette .bloc.invite'), cas[k][0] + ' : le bloc à toucher bat, on comprend sans lire ni entendre');
    await controler(j, 'scene-sans-voix-' + k, { sansImage: k > 0 });
    await toucher(j, '#palette .bloc[data-t="A"]'); ok(await existe(page, '#partir.invite'), cas[k][0] + ' : puis le bouton vert bat');
    var f = await lancer(j, e.niv.sol);
    ok(f.bravo, cas[k][0] + ' : on joue et on gagne');
    var d = await page.evaluate(function () { return (window.__dit || []).length; });
    ok(d === 0, cas[k][0] + ' : rien n’est lu avec une mauvaise voix (' + d + ')');
    ok(!j.erreursJeu().length, cas[k][0] + ' : aucune erreur ' + j.erreursJeu().join(' | '));
    await j.ctx.close();
  }
});

scene('paquet de cartes : absent (404), puis une seule fois par jour', async function (nav, base) {
  var m = tout(); m[4][11] = 0;
  var j = await ouvrir(nav, base, { memo: m, sansPaquet: true }), page = j.page, e, f;
  ok(await page.evaluate(function () { return typeof window.Paquet === 'undefined'; }), 'paquet.js absent : pas de Paquet');
  e = await versMission(j, '4', 11); f = await lancer(j, e.niv.sol); await pause(page, 450);
  await toucher(j, '#suivant'); await attendreEcran(page, 'final'); await pause(page, 600);
  ok(!(await existe(page, '#paquet')), 'paquet.js absent : la fin s’affiche sans paquet');
  await controler(j, 'scene-final-sans-paquet');
  ok(!j.erreursJeu().length, 'paquet.js absent : aucune erreur du jeu ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
  j = await ouvrir(nav, base, { memo: m }); page = j.page;
  for (var k = 0; k < 2; k++) {
    e = await versMission(j, '4', 11); f = await lancer(j, e.niv.sol); await pause(page, 450);
    await toucher(j, '#suivant'); await attendreEcran(page, 'final'); await pause(page, 600);
    var a = await page.evaluate(function () { return { vu: !document.getElementById('paquet').hidden, href: document.getElementById('paquet').getAttribute('href'), album: localStorage.getItem('cartes-album-4') }; });
    if (!k) ok(a.vu && /\/cartes\/index\.html\?age=4$/.test(a.href) && JSON.parse(a.album).paquets === 1, 'la première fois : un paquet, et le lien vers l’album des 4 ans (' + a.href + ')');
    else ok(!a.vu && JSON.parse(a.album).paquets === 1, 'la deuxième fois le même jour : pas de second paquet (' + a.album + ')');
    await toucher(j, '#finCarte'); await attendreEcran(page, 'carte'); await pause(page, 450);
  }
  ok(!j.erreursJeu().length, 'paquet de cartes : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

scene('variété : la même mission n’est pas toujours la même île', async function (nav, base) {
  var j = await ouvrir(nav, base, { memo: tout() }), page = j.page, vues = {}, sols = {}, e;
  for (var k = 0; k < 6; k++) {
    e = await versMission(j, '4', 1); vues[e.niv.g.join('|')] = 1; sols[e.niv.sol] = 1;
    ok(fin(e.niv, e.niv.sol) === 'gagne', 'variété : l’île « ' + e.niv.g.join('|') + ' » se gagne avec ' + e.niv.sol);
    if (k === 2) await controler(j, 'scene-variete');
    await toucher(j, '#maison'); await attendreEcran(page, 'carte'); await pause(page, 450);
  }
  ok(Object.keys(vues).length >= 3, 'mission 2 ouverte 6 fois : ' + Object.keys(vues).length + ' îles différentes');
  var graines = {};
  for (k = 0; k < 4; k++) {
    await page.goto(base + 'jeux/'); await aller(j); e = await versMission(j, '7', 3); graines[e.niv.g.join('|') + e.niv.sol] = 1;
  }
  ok(Object.keys(graines).length >= 2, 'd’une partie à l’autre (4 rechargements), l’escalier change : ' + Object.keys(graines).length + ' versions');
  ok(!j.erreursJeu().length, 'variété : aucune erreur ' + j.erreursJeu().join(' | '));
  await j.ctx.close();
});

/* ───────── la fluidité, processeur ralenti 4 fois ───────── */
// Dans la page : chaque image (requestAnimationFrame) est notée avec le temps de script que le jeu y passe,
// les longues tâches (> 50 ms) sont relevées, et chaque toucher est daté pour mesurer le délai jusqu'à l'image qui le montre.
function sonde() {
  var M = window.__m = { images: [], script: [], longues: [], toucher: 0, bravo: 0 };
  var raf = window.requestAnimationFrame.bind(window);
  window.requestAnimationFrame = function (f) { return raf(function (t) { var a = performance.now(); try { f(t); } finally { M.script.push([t, performance.now() - a]); } }); };
  (function boucle(t) { M.images.push(t); raf(boucle); })(0);
  try { new PerformanceObserver(function (l) { l.getEntries().forEach(function (e) { M.longues.push([e.startTime, e.duration]); }); }).observe({ entryTypes: ['longtask'] }); } catch (e) { /* rien */ }
  ['pointerdown', 'touchstart', 'mousedown'].forEach(function (n) { addEventListener(n, function (e) { if (!M.toucher) M.toucher = e.timeStamp; }, true); });
  // attendre(test) : promet le délai entre le prochain toucher et la première image produite après que test() est vrai
  window.__attendre = function (test) {
    M.toucher = 0;
    window.__p = new Promise(function (fin) {
      var f = new Function('return (' + test + ')();'), o = new MutationObserver(voir), fait = false;
      function voir() { if (fait || !M.toucher || !f()) return; fait = true; o.disconnect(); raf(function () { setTimeout(function () { fin(performance.now() - M.toucher); }, 0); }); }
      o.observe(document.documentElement, { attributes: true, childList: true, subtree: true, characterData: true });
    });
  };
  document.addEventListener('DOMContentLoaded', function () {
    new MutationObserver(function () { if (!document.getElementById('bravo').hidden && !M.bravo) M.bravo = performance.now(); }).observe(document.getElementById('bravo'), { attributes: true });
  });
}
function mediane(v) { v = v.slice().sort(function (a, b) { return a - b; }); return v.length ? (v.length % 2 ? v[(v.length - 1) / 2] : (v[v.length / 2 - 1] + v[v.length / 2]) / 2) : NaN; }
function centile(v, p) { v = v.slice().sort(function (a, b) { return a - b; }); return v.length ? v[Math.min(v.length - 1, Math.floor(v.length * p))] : 0; }
function tranche(page, de, a) {            // les chiffres d'une fenêtre de temps (ms, horloge de la page)
  return page.evaluate(function (f) {
    var M = window.__m, im = M.images.filter(function (t) { return t >= f.de && t <= f.a; }), par = {}, ecarts = [];
    M.script.forEach(function (s) { if (s[0] >= f.de && s[0] <= f.a) par[s[0]] = (par[s[0]] || 0) + s[1]; });
    for (var i = 1; i < im.length; i++) ecarts.push(im[i] - im[i - 1]);
    var sc = im.map(function (t) { return par[t] || 0; }), lg = M.longues.filter(function (l) { return l[0] + l[1] >= f.de && l[0] <= f.a; });
    return { images: im.length, duree: f.a - f.de, script: sc, ecarts: ecarts, longues: lg.length, longuesMs: lg.reduce(function (s, l) { return s + l[1]; }, 0) };
  }, { de: de, a: a }).then(function (r) {
    var tot = r.script.reduce(function (s, x) { return s + x; }, 0);
    return { ips: r.images / (r.duree / 1000), scriptParImage: r.images ? tot / r.images : 0, scriptP95: centile(r.script, 0.95), scriptParSeconde: tot / (r.duree / 1000),
      ecartP95: centile(r.ecarts, 0.95), ecartMax: r.ecarts.length ? Math.max.apply(null, r.ecarts) : 0, longues: r.longues, longuesMs: r.longuesMs };
  });
}
function horloge(page) { return page.evaluate(function () { return performance.now(); }); }
async function mesures(cdp) { var m = {}; (await cdp.send('Performance.getMetrics')).metrics.forEach(function (x) { m[x.name] = x.value; }); return m; }
// une fenêtre de temps : le rythme des images vu de la page, et le travail du fil principal compté par le navigateur
// (script, style, mise en page, tracé du canvas : TaskDuration), ramené à une image
async function fenetre(page, ms, cdp) {
  var a = await mesures(cdp), t = await horloge(page); await pause(page, ms);
  var t2 = await horloge(page), b = await mesures(cdp), r = await tranche(page, t, t2);
  r.travailParImage = r.ips ? (b.TaskDuration - a.TaskDuration) * 1000 / (r.ips * (t2 - t) / 1000) : 0;
  r.travailParSeconde = (b.TaskDuration - a.TaskDuration) * 1000 / ((t2 - t) / 1000);
  r.scriptNavParSeconde = (b.ScriptDuration - a.ScriptDuration) * 1000 / ((t2 - t) / 1000);
  return r;
}
async function delai(j, test, sel, o) {      // toucher sel, rendre le délai jusqu'à l'image qui montre le changement
  await j.page.evaluate(function (t) { window.__attendre(t); }, test.toString());
  await toucher(j, sel, o);
  return j.page.evaluate(function () { return window.__p; });
}
async function unePasse(nav, base, taille) {
  var tout = { 4: [], 7: [], muet: true }; R.NIVEAUX[4].forEach(function () { tout[4].push(3); }); R.NIVEAUX[7].forEach(function () { tout[7].push(3); });
  var j = await ouvrir(nav, base, { taille: taille, init: sonde, memo: tout, sansAller: true }), page = j.page, r = {};
  var cdp = await j.ctx.newCDPSession(page);
  await cdp.send('Performance.enable'); await cdp.send('Emulation.setCPUThrottlingRate', { rate: 4 });
  await aller(j); await pause(page, 1500);
  // l'accueil
  r.accueil = await fenetre(page, 3000, cdp);
  r.accueil.toucher = await delai(j, function () { return document.body.dataset.ecran === 'carte'; }, '.age[data-age="7"]');
  await pause(page, 700);
  // en jeu : la plus grande île, d'abord sans rien faire, puis en posant un bloc, puis pendant que Boulon roule
  await toucher(j, '#balises button', { n: 10 });
  await page.waitForFunction(function () { return document.body.dataset.ecran === 'jeu'; }); await pause(page, 800);
  var e = await etat(page);
  r.jeu = await fenetre(page, 3000, cdp);
  r.jeu.toucher = await delai(j, function () { return document.querySelectorAll('#prog [data-id]').length > 0; }, '#palette .bloc[data-t="A"]');
  await ecrire(j, e.niv.sol, e.niv.fn);
  var tp = await delai(j, function () { return !!document.body.dataset.marche; }, '#partir');
  await pause(page, 600);
  r.course = await fenetre(page, 3000, cdp);
  r.course.toucher = tp;
  r.course.stop = await delai(j, function () { return !document.body.dataset.marche; }, '#partir');
  // la fête : la fin d'une mission (les confettis, Boulon qui saute, le carton qui arrive)
  await partir(j);
  await page.waitForFunction(function () { return document.getElementById('partir').disabled; }, null, { timeout: 45000 });      // gagné : la fête commence
  r.fete = await fenetre(page, 2200, cdp);
  await finCourse(page);
  r.fete.toucher = await delai(j, function () { return document.getElementById('bravo').hidden && document.getElementById('num').textContent.indexOf('12') === 0; }, '#suivant');
  ok(!j.erreursJeu().length, 'fluidité : aucune erreur (' + j.erreursJeu().join(' | ') + ')');
  await j.ctx.close();
  return r;
}
async function fluidite(nav, base) {
  dit('— Fluidité, processeur ralenti 4 fois (médiane de 3 passes) —');
  var tailles = VITE || SEUL ? [TAILLES[0]] : [TAILLES[0], [390, 844]], sortie = {};
  for (var k = 0; k < tailles.length; k++) {
    var passes = [];
    for (var n = 0; n < 3; n++) passes.push(await unePasse(nav, base, tailles[k]));
    var nom = tailles[k].join('x'), res = sortie[nom] = {};
    ['accueil', 'jeu', 'course', 'fete'].forEach(function (ecran) {
      var m = res[ecran] = {};
      Object.keys(passes[0][ecran]).forEach(function (c) { m[c] = Math.round(mediane(passes.map(function (p) { return p[ecran][c]; })) * 10) / 10; });
      dit('  ' + nom + ' ' + (ecran + '       ').slice(0, 8) + ': ' + m.ips + ' images/s ; fil principal ' + m.travailParImage + ' ms par image (' + m.travailParSeconde + ' ms par seconde, dont script ' + m.scriptNavParSeconde + ') ; boucle du jeu ' + m.scriptParImage + ' ms par image ; écart entre images p95 ' + m.ecartP95 + ' ms, max ' + m.ecartMax +
        ' ; longues tâches ' + m.longues + ' (' + m.longuesMs + ' ms) ; toucher → image ' + m.toucher + ' ms' + (m.stop !== undefined ? ' (stop ' + m.stop + ' ms)' : ''));
      // les seuils : une tablette lente doit rester fluide et répondre vite
      ok(m.longues <= (ecran === 'fete' ? 2 : 1), nom + ' ' + ecran + ' : pas de longues tâches à répétition (' + m.longues + ')');
      ok(m.toucher <= 250, nom + ' ' + ecran + ' : le toucher répond en moins de 250 ms (' + m.toucher + ' ms)');
      ok(m.travailParImage <= 16.7 || m.travailParSeconde <= 500, nom + ' ' + ecran + ' : le fil principal travaille moins d’une image sur deux (' + m.travailParImage + ' ms par image, ' + m.travailParSeconde + ' ms par seconde)');
    });
  }
  if (typeof option('perf-seule') === 'string') fs.writeFileSync(option('perf-seule'), JSON.stringify(sortie, null, 1));
}

async function principal() {
  var srv = await servir(), base = 'http://127.0.0.1:' + srv.address().port + '/';
  var nav = await chromium.launch();
  try {
    if (!SEUL && !SCENE) { dit('— Les parcours complets —'); await tousLesParcours(nav, base); }
    if (!SEUL) {
      dit('— Comme un enfant —');
      for (var s = 0; s < SCENES.length; s++) {
        if (SCENE && SCENES[s].nom.indexOf(SCENE) < 0) continue;
        var avant = echecs.length;
        try { await SCENES[s].f(nav, base); } catch (err) { ok(false, SCENES[s].nom + ' : interrompu — ' + String(err.message).split('\n')[0] + ' ' + String(err.stack).split('\n').filter(function (l) { return /jouer\.js/.test(l); }).slice(0, 2).join(' ').replace(/\s+/g, ' ')); }
        dit((echecs.length === avant ? '  ✓ ' : '  ✗ ') + SCENES[s].nom);
      }
    }
    if (PERF) await fluidite(nav, base);
  } finally { await nav.close(); srv.close(); }
  dit('\n' + faits + ' contrôles, ' + echecs.length + ' échec(s).');
  if (echecs.length) { dit(echecs.map(function (e) { return ' - ' + e; }).join('\n')); process.exit(1); }
}
principal().catch(function (e) { console.error(e); process.exit(1); });
